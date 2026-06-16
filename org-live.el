;;; org-live.el --- Live HTML preview for Org buffers with pluggable themes -*- lexical-binding: t -*-

;; Copyright (C) 2026 Aaron Cooley

;; Author: Aaron Cooley <249181753+apcooley@users.noreply.github.com>
;; Maintainer: Aaron Cooley <249181753+apcooley@users.noreply.github.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1") (impatient-mode "1.1") (simple-httpd "1.5"))
;; Keywords: convenience, hypermedia, outlines
;; URL: https://github.com/apcooley/org-live

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; org-live provides two flavors of live HTML preview for Org buffers:
;;
;; * `org-live-preview-mode' -- buffer-local minor mode that exports the
;;   buffer to a sibling .html on every save and opens it in the system
;;   browser.  The HTML embeds a meta-refresh tag for auto-reload.
;;
;; * `org-live-keystroke-preview' -- toggle command for keystroke-level
;;   live preview via impatient-mode + simple-httpd.
;;
;; Both flavors share a pluggable theme registry.  Built-in themes:
;; readtheorg, bigblow, plain, bare.  External packages can register
;; additional themes via `org-live-register-theme'.
;;
;; Note: built-in themes (other than `plain' and `bare') load CSS and
;; JS assets from third-party CDNs over HTTPS at preview time.  No
;; integrity hashes are pinned; previewing requires network access and
;; trust in those CDNs.

;;; Code:

(require 'org)
(require 'ox-html)
(require 'browse-url)
(require 'url-util)
(require 'seq)
;; Hard-require here so byte-compilation sees the symbols and Package-Requires
;; resolution is honest.  Users who only use `org-live-preview-mode' still pay
;; the load cost; acceptable trade-off.
(require 'impatient-mode)
(require 'simple-httpd)

(declare-function impatient-mode "impatient-mode" (&optional arg))
(declare-function imp-set-user-filter "impatient-mode" (filter))
(declare-function imp--on-change "impatient-mode" (begin end length))
(declare-function httpd-start "simple-httpd" ())
(defvar impatient-mode)
(defvar httpd-port)


;;; --- Customization -------------------------------------------------------

(defgroup org-live nil
  "Live HTML preview for Org buffers."
  :group 'org
  :prefix "org-live-")

(defcustom org-live-default-theme 'readtheorg
  "Default theme for org-live previews.
Must be a symbol naming a theme registered via
`org-live-register-theme'.

This value seeds the buffer-local `org-live-current-theme' at
`defvar-local' time, but it is also re-read on every export by
`org-live--effective-theme': if the buffer-local theme is nil or
unregistered, the effective theme falls back to this value, and
if that too is unregistered, to the first registered theme.  In
other words, this is effectively dynamic — changes take effect
on the next preview render without restarting Emacs.

Because resolution happens at preview time, it is safe to set
this customization before the providing theme package has been
loaded; resolution will succeed once the theme registers.

Theme packages can take ownership of the workspace default by
calling `(setq org-live-default-theme \\='their-theme)' after
their `org-live-register-theme' call."
  :type '(symbol :tag "Theme name")
  :group 'org-live)

(defcustom org-live-meta-refresh-interval 2
  "Meta-refresh interval in seconds for `org-live-preview-mode'.
Controls the `content' attribute of the `<meta http-equiv=\"refresh\">'
tag injected into the exported HTML so the browser auto-reloads.
Must be a positive number; fractional seconds are allowed."
  :type '(number :tag "Seconds (positive)")
  :group 'org-live
  :set (lambda (sym val)
         (unless (and (numberp val) (> val 0))
           (user-error
            "`org-live-meta-refresh-interval' must be a positive number, got: %S"
            val))
         (set-default sym val)))

(defcustom org-live-theme-change-hook nil
  "Hook run after the active org-live theme changes.
Each function is called with one argument, the new theme symbol.
Run by `org-live-cycle-theme' after it updates
`org-live-current-theme'.  Hooks added here run buffer-locally
when set buffer-locally, or globally otherwise."
  :type 'hook
  :group 'org-live)


;;; --- Theme registry ------------------------------------------------------

(defvar org-live--themes-alist nil
  "Alist of registered themes.
Each entry is (NAME . PLIST), where PLIST is the registration
plist accepted by `org-live-register-theme'.  The order of this
alist is the cycle order used by `org-live-cycle-theme' and
returned by `org-live-list-themes'.

This variable is global, not buffer-local: registrations affect
every buffer in the Emacs session.  See `org-live-current-theme'
for the buffer-local active selection.")

(defun org-live-theme-registered-p (name)
  "Return non-nil if a theme called NAME is registered."
  (and (assq name org-live--themes-alist) t))

(defun org-live--theme-plist (name)
  "Return the registration plist for NAME, or signal a `user-error'."
  (or (cdr (assq name org-live--themes-alist))
      (user-error "Unknown org-live theme: %s" name)))

(defun org-live-theme-uses-default-style-p (name)
  "Return non-nil if NAME was registered with `:default t'.
Such themes signal that Org's built-in stylesheet and scripts
should be used (i.e. `org-html-head-include-default-style' and
`org-html-head-include-scripts' should remain enabled)."
  (and (plist-get (org-live--theme-plist name) :default) t))

(defun org-live-theme-head (name)
  "Return the `<head>' HTML string registered for theme NAME.
For themes registered with `:default t', returns the empty string
— this is a quiet contract: the empty return value does NOT mean
\"no head HTML configured,\" it means \"this theme defers to Org's
built-in stylesheet and scripts.\"  Use
`org-live-theme-uses-default-style-p' to detect default-style
themes when the distinction matters.

Signals a `user-error' if NAME is not registered."
  (let ((plist (org-live--theme-plist name)))
    (cond
     ((plist-get plist :default) "")
     (t (or (plist-get plist :head-string) "")))))

(defun org-live-list-themes ()
  "Return the list of registered theme names in cycle order."
  (mapcar #'car org-live--themes-alist))

;;;###autoload
(defun org-live-register-theme (name &rest plist)
  "Register a theme called NAME with properties PLIST.

PLIST keys:
  :head-string     STRING   HTML to inject into `<head>'.
  :default         BOOL     If non-nil, use Org's built-in stylesheet
                            and scripts; do not inject any head HTML.
  :description     STRING   Optional human-readable description.
  :export-options  PLIST    Optional plist of Org export options that
                            override the org-live defaults
                            (`:with-toc t :html-self-link-headlines nil').
                            Merged on top of defaults via
                            `org-live--merge-plists'.  The merge is
                            shallow: if both sides supply the same key,
                            the override value replaces the default
                            entirely (list-valued keys are not extended).

Either `:head-string' or `:default' must be provided; otherwise a
`user-error' is signaled.  Specifying both `:default' (truthy) and
`:head-string' is an error.  Registering an already-registered
NAME silently replaces the previous entry, preserving its position
in the cycle order.

Caveat for `:default' themes: when such a theme is active,
`org-live--with-theme' overrides `org-html-head' to the empty
string, so any user customization of `org-html-head' is silently
stripped under default-style themes.  Themes whose head HTML is
managed by org-live (i.e. registered with `:head-string') are
not affected.

Cycle order is registration order: the first theme registered
appears first in the list returned by `org-live-list-themes' and
is the first theme visited by `org-live-cycle-theme'.  Theme
packages that ship multiple themes can override this by calling
`org-live-set-cycle-order' after registration:

  (org-live-register-theme \\='cohere-light ...)
  (org-live-register-theme \\='cohere-dark  ...)
  (org-live-set-cycle-order \\='(cohere-light cohere-dark))

The theme registry is global to the Emacs session; there is no
buffer-local registration.  Two different buffers cannot have
different definitions of the same theme symbol.

External packages registering themes should namespace their theme
names (e.g. \\='cohere-light, \\='my-package-dark) to avoid
collisions with built-in or other third-party themes."
  (when (and (plist-get plist :default)
             (plist-member plist :head-string))
    (user-error "Theme `%s' cannot have both `:default' and `:head-string'"
                name))
  (unless (or (plist-member plist :head-string)
              (plist-get plist :default))
    (user-error "Theme `%s' must specify :head-string or :default" name))
  ;; Convention: replacement uses destructive `setcdr' to preserve
  ;; cycle-order position; new entries are appended via reassignment.
  (let ((existing (assq name org-live--themes-alist)))
    (if existing
        (setcdr existing plist)
      (setq org-live--themes-alist
            (append org-live--themes-alist (list (cons name plist))))))
  name)

;;;###autoload
(defun org-live-unregister-theme (name)
  "Remove the theme NAME from the registry.
Returns non-nil if a theme was removed, nil otherwise."
  (let ((existing (assq name org-live--themes-alist)))
    (when existing
      (setq org-live--themes-alist (delq existing org-live--themes-alist))
      t)))

(defun org-live-theme-property (name key)
  "Return the value of plist KEY for registered theme NAME.
Returns nil in two cases — the caller cannot distinguish between
them from this function's return value alone:

  1. NAME is not registered (use `org-live-theme-registered-p'
     to check first).
  2. NAME is registered but KEY is not present in its plist, or
     is present with value nil.

Useful for introspecting theme metadata: `:description',
`:head-string', `:default', `:export-options', etc."
  (plist-get (cdr (assq name org-live--themes-alist)) key))

;;;###autoload
(defun org-live-set-cycle-order (theme-symbols)
  "Reorder registered themes so cycling visits them in THEME-SYMBOLS order.
THEME-SYMBOLS is a list of registered theme names.  All themes in
THEME-SYMBOLS must be registered.  Themes not mentioned remain in
their existing positions, after the listed themes.  Signals a
`user-error' if any theme in THEME-SYMBOLS is not registered."
  (dolist (sym theme-symbols)
    (unless (org-live-theme-registered-p sym)
      (user-error "Cannot reorder: theme `%s' is not registered" sym)))
  (let ((others (seq-remove (lambda (entry) (memq (car entry) theme-symbols))
                            org-live--themes-alist)))
    (setq org-live--themes-alist
          (append
           (mapcar (lambda (sym) (assq sym org-live--themes-alist))
                   theme-symbols)
           others)))
  org-live--themes-alist)

(defun org-live--merge-plists (defaults overrides)
  "Return a plist of DEFAULTS with OVERRIDES merged on top.
Keys present in OVERRIDES win.  Both arguments are plists; either
may be nil."
  (let ((result (copy-sequence defaults)))
    (while overrides
      (setq result (plist-put result (car overrides) (cadr overrides)))
      (setq overrides (cddr overrides)))
    result))


;;; --- Buffer-local state --------------------------------------------------

(defvar-local org-live-current-theme org-live-default-theme
  "Active org-live theme for this buffer.
Must be a symbol naming a theme registered via
`org-live-register-theme'.  Initial value is taken from
`org-live-default-theme' at load time.

Read via `org-live--effective-theme', which validates that the
chosen theme is currently registered and falls back to
`org-live-default-theme' (and ultimately to the first registered
theme) when it is not.")

(defun org-live--effective-theme ()
  "Return the effective theme symbol for the current buffer.

Resolution order:

1. Buffer-local `org-live-current-theme', if non-nil and registered.
2. `org-live-default-theme', if registered.
3. First registered theme, with a one-shot `display-warning' that
   `org-live-default-theme' was unregistered.  The warning fires at
   most once per Emacs session per `org-live-default-theme' value
   (tracked via the `org-live--warned' symbol property) so
   keystroke-level previews don't spam.
4. Signal `user-error' if no themes are registered."
  (let* ((buffer-local (and org-live-current-theme
                            (org-live-theme-registered-p org-live-current-theme)
                            org-live-current-theme))
         (default-registered (and (org-live-theme-registered-p org-live-default-theme)
                                  org-live-default-theme))
         (first (car (org-live-list-themes))))
    (cond
     (buffer-local buffer-local)
     (default-registered default-registered)
     (first
      (unless (eq (get 'org-live-default-theme 'org-live--warned)
                  org-live-default-theme)
        (display-warning
         'org-live
         (format
          "`org-live-default-theme' (`%s') is not registered; falling back to `%s'"
          org-live-default-theme first)
         :warning)
        (put 'org-live-default-theme 'org-live--warned
             org-live-default-theme))
      first)
     (t (user-error "No org-live themes registered")))))


;;; --- Export pipeline -----------------------------------------------------

(defmacro org-live--with-theme (theme &rest body)
  "Run BODY with `org-html-head' and friends bound for THEME.
THEME is evaluated exactly once.  No intermediate names leak into
BODY's scope."
  (declare (indent 1) (debug t))
  (let ((sym (make-symbol "theme"))
        (use-default (make-symbol "use-default")))
    `(let* ((,sym ,theme)
            (,use-default (org-live-theme-uses-default-style-p ,sym))
            (org-html-head-include-default-style ,use-default)
            (org-html-head-include-scripts ,use-default)
            (org-html-head (if ,use-default
                               ""
                             (org-live-theme-head ,sym))))
       ,@body)))

(defconst org-live--default-export-options
  '(:with-toc t :html-self-link-headlines nil)
  "Default Org export options used by `org-live--export-to-string'.
Themes may override individual keys via their `:export-options'
plist.")

(defun org-live--export-to-string ()
  "Export the current Org buffer to an HTML string.
Respects the buffer-local `org-live-current-theme' and merges any
`:export-options' plist from the active theme on top of
`org-live--default-export-options'.

`org-mode-hook' is suppressed during export because Org's
exporter activates `org-mode' in a temp copy of the buffer, and
heavy hooks (notably an agenda-files menu installer with hundreds
of entries) trip an Emacs 30 menu bug:
\(wrong-type-argument listp `menu-bar-open-mouse')."
  (let* ((theme (org-live--effective-theme))
         (theme-options (org-live-theme-property theme :export-options))
         (merged (org-live--merge-plists org-live--default-export-options
                                         theme-options))
         (org-mode-hook nil)
         (org-export-show-temporary-export-buffer nil))
    (org-live--with-theme theme
      (org-export-as 'html nil nil nil merged))))


;;; --- Save-triggered system-browser preview -------------------------------

(defvar-local org-live--html-file nil
  "Path to the HTML file backing the current buffer's preview.")

(defun org-live--meta-refresh-tag ()
  "Return the meta-refresh tag string honoring the configured interval.
The tag carries a `data-org-live=\"1\"' sentinel attribute so that
`org-live--meta-refresh-regexp' can replace prior org-live tags
without disturbing user-authored `<meta http-equiv=\"refresh\">'
tags (e.g. ones inserted via `#+HTML:').

Signals a `user-error' if `org-live-meta-refresh-interval' is not
a positive number."
  (unless (and (numberp org-live-meta-refresh-interval)
               (> org-live-meta-refresh-interval 0))
    (user-error "`org-live-meta-refresh-interval' must be a positive number"))
  (format "<meta http-equiv=\"refresh\" content=\"%s\" data-org-live=\"1\">"
          org-live-meta-refresh-interval))

(defconst org-live--meta-refresh-regexp
  "<meta[[:space:]]+http-equiv=\"refresh\"[^>]*data-org-live=\"1\"[^>]*>"
  "Regexp matching a previously-injected org-live meta-refresh tag.
Only matches tags carrying the `data-org-live=\"1\"' sentinel
attribute, so user-authored meta-refresh tags are left alone.
Used to replace stale tags so changes to
`org-live-meta-refresh-interval' take effect on the next save.")

(defun org-live--export-to-file ()
  "Export the current buffer to its sibling HTML file with meta-refresh.
Exports to a string in memory, injects (or refreshes) the
meta-refresh tag, and writes the result with a single
`write-region' — no temp-file read-back round-trip."
  (cond
   ((not org-live--html-file) nil)
   ((not (derived-mode-p 'org-mode))
    ;; Self-heal: a non-Org buffer can't be exported.  Disable the
    ;; preview mode and clear state so the user isn't spammed with
    ;; warnings on every subsequent save.  Disabling the mode runs
    ;; the disable branch, which already removes the after-save hook
    ;; and clears `org-live--html-file'.
    (display-warning
     'org-live
     (format "Buffer is not in org-mode (%s); disabling org-live-preview-mode"
             major-mode)
     :warning)
    (when (bound-and-true-p org-live-preview-mode)
      (org-live-preview-mode -1))
    nil)
   (t
    (let* ((html-file org-live--html-file)
           (meta (org-live--meta-refresh-tag))
           (raw (org-live--export-to-string))
           (out
            (cond
             ((string-match-p org-live--meta-refresh-regexp raw)
              (replace-regexp-in-string
               org-live--meta-refresh-regexp meta raw t t))
             ((string-match-p "<head>" raw)
              (replace-regexp-in-string
               "<head>" (concat "<head>\n" meta) raw t t))
             (t raw))))
      (let ((coding-system-for-write 'utf-8))
        (write-region out nil html-file nil 'silent))))))

(defun org-live--after-save-hook ()
  "After-save hook for `org-live-preview-mode'."
  (org-live--export-to-file))

;;;###autoload
(define-minor-mode org-live-preview-mode
  "Buffer-local live HTML preview of the current Org buffer.
On enable, exports the buffer to a sibling .html file, opens that
file in the system browser, and registers an `after-save-hook'
that re-exports on every save.  The exported HTML embeds a
meta-refresh tag honoring `org-live-meta-refresh-interval' so the
browser auto-reloads.

On disable, removes the hook and clears internal state."
  :lighter " OrgLive"
  :group 'org-live
  (cond
   (org-live-preview-mode
    ;; Validation first.  If the buffer isn't visiting a file we
    ;; un-toggle the mode and abort before any export, hook
    ;; registration, or browser launch.  Note: `define-minor-mode'
    ;; has already flipped the lighter to ` OrgLive' before this
    ;; body runs, so it may flash briefly until the `user-error'
    ;; below unwinds.  This is acceptable.
    (unless buffer-file-name
      (setq org-live-preview-mode nil)
      (user-error "Buffer must be visiting a file"))
    (setq org-live--html-file
          (concat (file-name-sans-extension buffer-file-name) ".html"))
    (org-live--export-to-file)
    ;; Use `browse-url-of-file' rather than constructing a file:// URL
    ;; ourselves; it handles URL-escaping of `?#&' and non-ASCII paths.
    (browse-url-of-file org-live--html-file)
    (add-hook 'after-save-hook #'org-live--after-save-hook nil t)
    (message "org-live preview ON: %s" org-live--html-file))
   (t
    (remove-hook 'after-save-hook #'org-live--after-save-hook t)
    (setq org-live--html-file nil)
    (message "org-live preview OFF"))))


;;; --- Keystroke-level live preview via impatient-mode --------------------

(defun org-live--impatient-filter (buffer)
  "Render Org BUFFER to HTML for `impatient-mode' to serve.
Captures BUFFER's contents and active theme into local values and
runs the export inside a fresh temp buffer.  This avoids
re-entering the user's source buffer during fast typing, which
could confuse the export pipeline if it ran concurrently with
edits.

Note (perf): this runs `org-mode' inside the temp buffer on every
keystroke that triggers an impatient-mode push, which is
intentionally heavy — `org-mode' activation is required so
`org-export-as' sees a valid Org parse state.  We suppress
`org-mode-hook' to skip user hooks, which keeps activation cheap
in practice (sub-50ms on typical buffers), but enabling expensive
modes via the global `change-major-mode-hook' or other indirect
paths will still slow this down.  If preview latency becomes an
issue, profile this function first."
  (let ((src (with-current-buffer buffer
               (buffer-substring-no-properties (point-min) (point-max))))
        (theme (with-current-buffer buffer
                 (org-live--effective-theme))))
    (princ
     (with-temp-buffer
       (insert src)
       (let ((org-mode-hook nil))
         (org-mode))
       (setq-local org-live-current-theme theme)
       (org-live--export-to-string))
     (current-buffer))))

;;;###autoload
(defun org-live-keystroke-preview ()
  "Toggle keystroke-level live HTML preview of the current Org buffer.
Starts `simple-httpd' if needed, enables `impatient-mode' with an
Org-export filter, and opens the live URL in the default browser.
Toggling off clears the user filter and emits a confirmation
message.

The preview URL is constructed from `httpd-port' as observed at
toggle-on time.  If `simple-httpd' is already running on a
different port (e.g. set by another consumer after this command
captured the value), edit the URL manually.

Toggling off leaves `simple-httpd' running for other consumers;
call `httpd-stop' to halt it explicitly.

If installing the filter or launching the browser fails (for
example, no browser is configured), this rolls back: the user
filter is cleared and `impatient-mode' is toggled back off so the
caller is left in a clean state and a re-invocation can try
again."
  (interactive)
  (unless (process-status "httpd")
    (httpd-start))
  (impatient-mode 'toggle)
  (cond
   (impatient-mode
    (condition-case err
        (progn
          (imp-set-user-filter #'org-live--impatient-filter)
          (let ((url (format "http://localhost:%d/imp/live/%s/"
                             httpd-port
                             (url-hexify-string (buffer-name)))))
            (browse-url url)
            (message "org-live keystroke preview at %s" url)))
      (error
       ;; Roll back: clear filter, turn impatient-mode back off, and
       ;; surface the original error so the user knows why.
       (ignore-errors (imp-set-user-filter nil))
       (ignore-errors (impatient-mode -1))
       (signal (car err) (cdr err)))))
   (t
    (imp-set-user-filter nil)
    (message "org-live keystroke preview OFF"))))


;;; --- Theme cycling -------------------------------------------------------

;;;###autoload
(defun org-live-cycle-theme ()
  "Advance the buffer-local `org-live-current-theme' to the next theme.
Wraps from the last registered theme to the first.  If the current
theme is not registered, resets to the first theme.  Forces a
re-render of any active preview.

Runs `org-live-theme-change-hook' with one argument, the new
theme symbol, after updating `org-live-current-theme' and before
the message line is emitted.  If a re-export of an active preview
fails, the theme variable is still updated and the hook still
runs; the export error is surfaced via `message' rather than
propagated, so cycling never leaves the user mid-error.

Returns the new theme symbol."
  (interactive)
  (let* ((themes (org-live-list-themes))
         (tail (memq (org-live--effective-theme) themes))
         (next (cond
                ((null themes)
                 (user-error "No org-live themes registered"))
                ;; Current theme not in registry: restart at first.
                ((null tail) (car themes))
                ;; Current theme has a successor: use it.
                ((cdr tail) (cadr tail))
                ;; Current theme is the last in the list: wrap to first.
                (t (car themes)))))
    (setq org-live-current-theme next)
    (run-hook-with-args 'org-live-theme-change-hook next)
    (when (bound-and-true-p org-live-preview-mode)
      (condition-case err
          (org-live--export-to-file)
        (error
         (message "org-live: theme set to %s but re-export failed: %s"
                  next (error-message-string err)))))
    (when (and (bound-and-true-p impatient-mode)
               (fboundp 'imp--on-change))
      ;; ponytail: deliberate coupling to impatient-mode internal API.
      ;; If renamed/removed upstream, theme-cycle keystroke push silently
      ;; no-ops; check upstream for a public force-push entry point and
      ;; migrate.
      (condition-case err
          (imp--on-change (point-min) (point-max) 0)
        (error
         (message "org-live: theme set to %s but impatient push failed: %s"
                  next (error-message-string err)))))
    (message "org-live theme: %s" next)
    next))


;;; --- Predicates ----------------------------------------------------------

(defun org-live-preview-active-p ()
  "Return non-nil if any org-live preview is active in the current buffer.

True when `org-live-preview-mode' is enabled in this buffer, or
when `impatient-mode' is enabled in this buffer.

Limitation: `impatient-mode' does not expose the currently
installed user filter, so when the result is non-nil due to
`impatient-mode' alone, it is best-effort — a buffer using
`impatient-mode' with a non-org-live filter will still cause this
predicate to return non-nil.  Buffers that toggled their
keystroke preview on via `org-live-keystroke-preview' will
satisfy this contract correctly so long as nothing else swapped
the filter out from under us."
  (or (bound-and-true-p org-live-preview-mode)
      (bound-and-true-p impatient-mode)))


(provide 'org-live)

;; Load bundled built-in themes so `(require 'org-live)' yields a
;; usable preview out of the box.  Convention follows magit/projectile:
;; the entry-point file pulls in its bundled defaults.  Placed after
;; `provide' so the back-`require' from `org-live-themes' resolves
;; against the already-provided feature instead of recursing.
(require 'org-live-themes)

;;; org-live.el ends here

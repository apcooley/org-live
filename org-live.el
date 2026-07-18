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
;; Evil compatibility: optional dependency, accessed only when present.
(defvar evil-mode)
(defvar evil-state)
(defvar evil-visual-beginning)
(defvar evil-visual-end)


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

(defcustom org-live-follow-window t
  "If non-nil, the keystroke preview scrolls to follow the Emacs window.
When enabled, the rendered HTML in the browser scrolls so that
the line at `window-start' of the source Org buffer maps to the
top of the rendered output.  The mapping is linear over total
line count, so it is approximate near content with non-uniform
visual density (e.g. large source blocks).

Implemented by injecting a small JavaScript shim into the
exported HTML head and wrapping the export body in a
`<div data-org-live-percent=\"N\">' envelope.  The shim is a
no-op when this variable is nil; an active browser tab
opened during a previous on-state will continue to receive
percent values from any cached prior render until the next
content push, so disabling this variable does not retroactively
clear browser state."
  :type 'boolean
  :group 'org-live)

(defcustom org-live-follow-idle-delay 0.5
  "Idle delay in seconds for the viewport-follow push.
Controls how long Emacs waits before re-pushing the rendered
HTML when `window-start' has changed.  Lower values feel snappier
but trigger more re-exports during typing or scrolling; higher
values feel laggier but cheaper.  Must be a positive number;
fractional seconds are allowed.

Independent of `window-scroll-functions': scrolling that changes
`window-start' triggers an immediate push, debounced internally
by impatient-mode's own idle-timer machinery.  This variable
governs only the steady-state polling cadence.

A re-export only fires when the top visible line has actually
changed since the last push, so sitting still on the same line
does not generate work."
  :type '(number :tag "Seconds (positive)")
  :group 'org-live
  :set (lambda (sym val)
         (unless (and (numberp val) (> val 0))
           (user-error
            "`org-live-follow-idle-delay' must be a positive number, got: %S"
            val))
         (set-default sym val)))

(defcustom org-live-highlight-selection t
  "If non-nil, highlight the active region or visual selection in the preview.
When enabled, the keystroke preview wraps the selected character
range in `<span class=\"org-live-selection\">' so the rendered
HTML in the browser shows a translucent background over the
selected text.  Detects both vanilla `transient-mark-mode'
regions and Evil visual-state selections (char, line, block).

Independent of `org-live-follow-window'.  Disabling viewport
follow does not disable selection highlight, so users who only
want highlighting (no auto-scroll) can have that.

Selections fully inside `src-block', `example-block',
`verse-block', or `comment-block' contexts are skipped — those
contexts render `@@html:...@@' export snippets as literal text,
which would corrupt the rendered code.  Cross-element selections
\(e.g. starting in a paragraph, ending in a heading) are wrapped
anyway; the resulting HTML uses HTML5's overlapping-inline-tag
rules and renders correctly in modern browsers, though the visual
result may look slightly odd.

Visual-block selections highlight the bounding character range,
not the rectangle, because rectangular HTML highlighting is not
expressible inline.  This is a deliberate degradation."
  :type 'boolean
  :group 'org-live)

(defcustom org-live-selection-background nil
  "Override the highlight CSS background color for the selection span.
When non-nil, must be a CSS color string (e.g. \"#ffe066\",
\"rgba(255, 230, 100, 0.4)\", or \"yellow\") used as the
`background' value of the `.org-live-selection' rule.

Resolution order, highest precedence first:

  1. This variable, when non-nil.
  2. The active org-live theme's `:selection-color' plist key,
     when registered.
  3. CSS fallback `color-mix(in srgb, currentColor 15%%, transparent)',
     which produces a translucent shade of the theme's text color.
     The fallback is theme-agnostic and works on light, dark, or
     custom-styled rendered output.

To match Emacs's region face exactly, set this to the value of
\(face-attribute \\='region :background) evaluated in your active
theme.  This is a one-shot capture; if you change Emacs themes,
re-evaluate.  ponytail: a future `\\='auto' value could read the
face dynamically on every export; not implemented because users
who want this can override manually with the same one-liner."
  :type '(choice (const :tag "Theme/CSS fallback" nil)
                 (string :tag "CSS color"))
  :group 'org-live)

(defcustom org-live-selection-table-mode 'whole-cell-on-multi
  "How table-cell selections render in the preview.

- `whole-cell-on-multi' (default): single-cell selections highlight
  the exact sub-range; multi-cell selections highlight each touched
  cell's whole text content.
- `sub-range': always highlight only the exact selected sub-range,
  even across multiple cells.
- `whole-cell': always highlight the whole cell text, even for
  single-cell selections."
  :type '(choice (const :tag "Whole cell on multi" whole-cell-on-multi)
                 (const :tag "Sub-range" sub-range)
                 (const :tag "Whole cell" whole-cell))
  :group 'org-live)

(defcustom org-live-selection-element-mode 'sub-range
  "How non-table multi-element selections render in the preview.

- `sub-range' (default): each touched element is wrapped only for
  the part overlapping the selection.
- `whole-element-on-multi': single-element selections highlight
  the exact sub-range; multi-element selections highlight each
  touched element's whole text content.
- `whole-element': always highlight the whole element text."
  :type '(choice (const :tag "Sub-range" sub-range)
                 (const :tag "Whole element on multi" whole-element-on-multi)
                 (const :tag "Whole element" whole-element))
  :group 'org-live)


;;; --- Backtick-to-verbatim pre-export filter ------------------------------

(defcustom org-live-convert-backticks t
  "If non-nil, convert markdown-style backtick code to =verbatim= before export.
Org parser hardcodes emphasis markers and does not recognize
backticks as verbatim delimiters.  Without this, backtick-wrapped
text renders as literal text and underscores trigger subscript
formatting.  Skips src, example, verse, and comment blocks."
  :type 'boolean
  :group 'org-live)

(defun org-live--convert-backticks (&optional _backend)
  "Convert markdown backtick text to =verbatim= before org export.
Runs as an org-export-before-processing hook on the buffer copy.
Skips src, example, verse, and comment blocks."
  (save-excursion
    (goto-char (point-min))
    (let ((block-depth 0))
      (while (re-search-forward
              (concat "`\\([^`\n]+\\)`"
                      "\\|"
                      "#\\+\\(begin\\|end\\)_\\(src\\|example\\|verse\\|comment\\)")
              nil t)
        (cond
         ((not (match-beginning 1))
          (if (string= (match-string 2) "begin")
              (setq block-depth (1+ block-depth))
            (setq block-depth (1- block-depth))))
         ((and (<= block-depth 0)
               (not (org-in-src-block-p)))
          (let ((mb (match-beginning 0))
                (me (match-end 0))
                (txt (match-string 1)))
            (goto-char mb)
            (delete-region mb me)
            (insert (format "=%s=" txt))
            (goto-char (+ mb 2 (length txt))))))))))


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

(defvar-local org-live--follow-idle-timer nil
  "Idle timer object that polls for `window-start' changes.
Set by `org-live-keystroke-preview' on enable, cancelled and
cleared on disable.  nil when no preview is active in this
buffer.  Buffer-local to avoid cross-talk between buffers each
running their own preview.")

(defvar-local org-live--follow-last-top-line nil
  "Line number of the last `window-start' that triggered a push.
Tracked per-buffer so the idle timer and `window-scroll-functions'
hook can no-op when nothing has changed.  Reset to nil when the
preview is toggled off so the first push after re-enabling always
fires.")

(defvar-local org-live--last-selection nil
  "Cache of the last selection range pushed to clients.
Either nil (no active selection at last push) or a cons cell
\(BEG . END) of buffer positions.  Used by `org-live--maybe-push'
to gate re-exports — when the current selection equals this
value, no work happens.

Cleared to nil when the preview is toggled off so the first push
after re-enabling always fires.")

(defvar-local org-live--parse-tree-cache nil
  "Buffer-local cache of the most recent org-element parse tree.
Either nil or a cons (TICK . TREE) where TICK is the value of
`buffer-chars-modified-tick' at parse time and TREE is the
result of `org-element-parse-buffer'.

Read and refreshed by `org-live--selection-text-runs'.
Invalidation is automatic: any buffer modification bumps
`buffer-chars-modified-tick', so a tick mismatch on next entry
forces a fresh parse without manual hook bookkeeping.

The keystroke-preview hot path (`org-live--impatient-filter')
computes runs in the *source* buffer, so the cache lives across
calls on the same buffer at the same modification tick.  Repeated
filter invocations on an unmodified source buffer reuse the parse
tree; the temp buffer used for marker injection is throwaway and
no longer parses.")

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


;;; --- Viewport follow -----------------------------------------------------

(defconst org-live--cursor-anchor-id "org-live-cursor"
  "DOM `id' attribute used to mark the current heading in the rendered HTML.
A `<span>' carrying this id is injected into the export source
just before the heading that contains (or precedes) the source
buffer's `window-start'.  The viewport-follow JS shim reads this
id from the envelope's `data-org-live-anchor' attribute and calls
`scrollIntoView' on the matching element.

The id is fixed (not derived from heading content) because there
is exactly one cursor marker per render — the position in the
source moves, the id stays the same, no need for deterministic
heading-to-anchor mapping.")

(defun org-live--cursor-heading-position (&optional buffer)
  "Return the buffer position of the heading at or above `window-start' in BUFFER.
BUFFER defaults to the current buffer.  Returns nil when BUFFER
is empty, when BUFFER is not displayed in any window, or when no
heading exists at or before `window-start'.

The position returned is the start of the heading line (the `*'),
suitable for inserting an HTML anchor span immediately before it
in a copy of the buffer.

Walks up from `window-start' looking for the nearest heading at
the same position or earlier in the buffer.  Uses
`outline-back-to-heading' which is heading-aware regardless of
folding state."
  (with-current-buffer (or buffer (current-buffer))
    (let ((win (get-buffer-window (current-buffer) t)))
      (when (and win (> (point-max) (point-min)))
        (save-excursion
          (goto-char (window-start win))
          (condition-case _
              (progn (outline-back-to-heading t) (point))
            (error nil)))))))

(defun org-live--inject-cursor-anchor (heading-position)
  "Insert an `org-live--cursor-anchor-id' span before HEADING-POSITION.
HEADING-POSITION is a buffer position in the *current* (temp)
buffer pointing at the start of a heading line.  Inserts a
`#+HTML:' line immediately before the heading so that the
exported HTML contains a `<span>' with the cursor anchor id.

`#+HTML:' is preferred over inserting a `:CUSTOM_ID:' property
into the heading's drawer because:

  1. It does not modify the heading's existing property drawer,
     which may already have an `:ID:' or `:CUSTOM_ID:' that the
     export pipeline relies on for cross-references.
  2. It is invisible to org-element parsing — the heading
     structure is unchanged, so all subsequent export logic
     (TOC numbering, sibling traversal, link resolution) sees
     the same tree as the unmarked source.
  3. The injected span is placed *before* the heading in the
     output, so `scrollIntoView' lands the heading at the very
     top of the viewport (the natural reading position).

A no-op when HEADING-POSITION is nil — this is the documented
contract for `org-live--cursor-heading-position' returning nil
when there is no displayed window or no heading."
  (when heading-position
    (save-excursion
      (goto-char heading-position)
      (beginning-of-line)
      (insert (format "#+HTML: <span id=\"%s\"></span>\n"
                      org-live--cursor-anchor-id)))))

(defconst org-live--selection-class "org-live-selection"
  "CSS class applied to the selection-highlight `<span>' in the rendered HTML.
Theme authors may target this class via `:head-string' or
external stylesheets to customize highlight appearance beyond the
default `background' override controlled by
`org-live-selection-background'.")

(defconst org-live--no-html-blocks
  '(src-block example-block verse-block comment-block)
  "Org element types where `@@html:...@@' export snippets render as literal text.
Selections fully inside one of these contexts are skipped — the
markers would corrupt the rendered code/example/verse content
rather than producing a highlight.")

(defun org-live--in-no-html-block-p (position)
  "Non-nil when POSITION is inside an Org element that ignore HTML snippets.
Element types treated as no-html: see `org-live--no-html-blocks'.
Uses `org-element-context' which is fast and does not require a
full document parse."
  (let ((el (save-excursion (goto-char position) (org-element-context))))
    (and el (memq (org-element-type el) org-live--no-html-blocks))))

(defun org-live--active-selection (&optional buffer)
  "Return the active selection range in BUFFER as (BEG . END), or nil.
BUFFER defaults to the current buffer.

Detects:
- Vanilla `transient-mark-mode' regions via `use-region-p'.
- Evil visual-state selections via `evil-visual-beginning' and
  `evil-visual-end' when the buffer is in `visual' state.

Returns nil when:
- No selection is active.
- Selection is empty (BEG == END).
- Both endpoints are inside the same `src-block', `example-block',
  `verse-block', or `comment-block', because `@@html:...@@'
  snippets render as literal text in those contexts.

Endpoints are clamped to the buffer's `point-min'/`point-max' to
defend against `marker-position' oddities at buffer edges.

Visual-block selections degrade to a character range from corner
to corner — the rectangular highlight is not expressible inline
in HTML.  This is documented as a deliberate degradation."
  (with-current-buffer (or buffer (current-buffer))
    (let ((range
           (cond
            ;; Evil visual state takes precedence: when active, vanilla
            ;; transient-mark-mode is also typically reporting a region,
            ;; so check evil first to get the visual-line/block-aware
            ;; bounds rather than character-only.
            ((and (bound-and-true-p evil-mode)
                  (eq (and (boundp 'evil-state) evil-state) 'visual)
                  (boundp 'evil-visual-beginning)
                  (boundp 'evil-visual-end)
                  evil-visual-beginning
                  evil-visual-end)
             (cons (marker-position evil-visual-beginning)
                   (marker-position evil-visual-end)))
            ((use-region-p)
             (cons (region-beginning) (region-end))))))
      (when range
        (let* ((beg (max (point-min) (min (point-max) (car range))))
               (end (max (point-min) (min (point-max) (cdr range))))
               (lo (min beg end))
               (hi (max beg end)))
          (cond
           ((= lo hi) nil)
           ;; Skip if the entire selection sits in a no-html context.
           ;; A selection that spans into and out of such a block is
           ;; allowed; the markers will land on the boundary characters
           ;; which do export.  This is "best-effort, no broken output."
           ((and (org-live--in-no-html-block-p lo)
                 (org-live--in-no-html-block-p hi))
            nil)
           (t (cons lo hi))))))))

(defun org-live--selection-text-runs (range)
  "Return sorted, disjoint (BEG . END) sub-ranges to wrap for RANGE.
RANGE is a cons (BEG . END) of buffer positions in the *current*
buffer.  Positions outside `point-min'/`point-max' are clamped to
the buffer bounds before any work is done; callers therefore do
not need to pre-validate, though `org-live--active-selection'
already does.  Walks the org-element tree of the buffer and
emits one run per leaf element that overlaps the selection, with
the run's extent decided by `org-live-selection-table-mode'
\(for cells in tables) or `org-live-selection-element-mode'
\(for everything else).

Leaf elements considered:
- `paragraph' (including those nested under `quote-block', list
  `item', `section', etc.).  Trailing newlines are trimmed from
  the paragraph's content range.
- `headline': only the heading text (after the leading stars and
  space, up to the end of the heading line) is wrapped.  The body
  section is reached transitively through paragraph descendants.
- `table-cell': cells in `standard' rows.  `rule' rows have no
  cells and contribute nothing.

Element types listed in `org-live--no-html-blocks' (`src-block',
`example-block', `verse-block', `comment-block') are skipped:
their bodies render as literal text in the export so injecting
HTML markers would corrupt the rendered code/example/verse.
`keyword' elements (e.g. standalone `#+CAPTION:' lines) and
affiliated keywords on a parent paragraph are skipped because
they do not contribute renderable text.

Mode rules:
- For `paragraph' / `headline': computed via
  `org-live-selection-element-mode' across all touched non-table
  leaves.
- For `table-cell': computed via `org-live-selection-table-mode'
  across all touched cells in the document.

The org-element parse is cached buffer-locally in
`org-live--parse-tree-cache' keyed on `buffer-chars-modified-tick',
so repeat calls within the same edit generation reuse the tree.

Returns nil if RANGE is nil, malformed, empty (after clamping),
or if `org-element-parse-buffer' signals an error.  The
parse-error fallback is silent on purpose: a render with no
highlight is preferable to a broken export, and the JS shim for
selection highlighting is not load-bearing.  ponytail: bubble up
the error if silent failures become hard to diagnose."
  (when (and (consp range)
             (numberp (car range))
             (numberp (cdr range)))
    (let* ((raw-beg (car range))
           (raw-end (cdr range))
           (sel-beg (max (point-min) (min (point-max) raw-beg)))
           (sel-end (max (point-min) (min (point-max) raw-end))))
      (when (< sel-beg sel-end)
        (let* ((tick (buffer-chars-modified-tick))
               (cached org-live--parse-tree-cache)
               (tree (cond
                      ((and (consp cached) (eq (car cached) tick))
                       (cdr cached))
                      (t
                       (let ((parsed
                              (condition-case _ (org-element-parse-buffer)
                                (error nil))))
                         (when parsed
                           (setq org-live--parse-tree-cache
                                 (cons tick parsed)))
                         parsed)))))
          (when tree
            (let* ((non-table-leaves
                    (org-live--collect-leaves
                     tree sel-beg sel-end '(headline paragraph)))
                   (cell-leaves
                    (org-live--collect-leaves
                     tree sel-beg sel-end 'table-cell))
                   (element-mode org-live-selection-element-mode)
                   (table-mode org-live-selection-table-mode)
                   (multi-element-p (> (length non-table-leaves) 1))
                   (multi-cell-p (> (length cell-leaves) 1))
                   (element-modes
                    '((whole . whole-element)
                      (whole-on-multi . whole-element-on-multi)))
                   (cell-modes
                    '((whole . whole-cell)
                      (whole-on-multi . whole-cell-on-multi)))
                   runs)
              (dolist (leaf non-table-leaves)
                (let ((run (org-live--apply-mode
                            (car leaf) (cdr leaf) sel-beg sel-end
                            element-mode multi-element-p element-modes)))
                  (when run (push run runs))))
              (dolist (leaf cell-leaves)
                (let ((run (org-live--apply-mode
                            (car leaf) (cdr leaf) sel-beg sel-end
                            table-mode multi-cell-p cell-modes)))
                  (when run (push run runs))))
              (sort runs (lambda (a b) (< (car a) (car b)))))))))))

(defun org-live--trim-trailing-newline (end)
  "Return END moved back over a single trailing newline if present.
END is a buffer position; if the character immediately before END
is a newline, return (1- END), otherwise return END unchanged.
Used to drop the trailing newline that org-element commonly
includes in a paragraph's content range."
  (if (and (> end 1) (eq (char-before end) ?\n))
      (1- end)
    end))

(defun org-live--headline-text-range (el)
  "Return the (BEG . END) text range for a headline EL.
BEG is the buffer position immediately after the leading stars
and the single trailing space — i.e. `:begin' + level + 1.  END
is the end of the heading line, i.e. the position of the newline
that terminates the heading.  Returns nil if the headline lacks a
`:begin' position or the position cannot be resolved.

The returned range is intentionally inclusive of any TODO
keyword, priority cookie, and trailing `:tag:' markup on the
heading line.  This is fine for ox-html: the exporter renders
TODO/priority/tag tokens as inner spans inside the `<h1>'..`<h6>'
heading element, so the wrap span produced from this range
remains well-nested with all of them.  Visually the highlight
covers the whole heading line including those tokens, which is
the desired behavior — they are part of the heading text."
  (let* ((begin (org-element-property :begin el))
         (level (or (org-element-property :level el) 1)))
    (when begin
      (let ((text-begin (+ begin level 1)))
        (save-excursion
          (goto-char begin)
          (let ((eol (line-end-position)))
            (when (<= text-begin eol)
              (cons text-begin eol))))))))

(defun org-live--paragraph-content-range (el)
  "Return the (BEG . END) content range for paragraph EL, or nil.
Trims a single trailing newline from `:contents-end' so the wrap
does not extend past the prose."
  (let ((cb (org-element-property :contents-begin el))
        (ce (org-element-property :contents-end el)))
    (when (and cb ce (< cb ce))
      (let ((ce-trim (org-live--trim-trailing-newline ce)))
        (when (< cb ce-trim)
          (cons cb ce-trim))))))

(defun org-live--cell-content-range (el)
  "Return the (BEG . END) content range for a table-cell EL, or nil."
  (let ((cb (org-element-property :contents-begin el))
        (ce (org-element-property :contents-end el)))
    (when (and cb ce (< cb ce))
      (cons cb ce))))

(defun org-live--leaf-overlaps-p (cb ce sel-beg sel-end)
  "Non-nil if leaf range (CB . CE) overlaps selection (SEL-BEG . SEL-END)."
  (and (< sel-beg ce) (> sel-end cb)))

(defun org-live--in-no-html-ancestor-p (el)
  "Non-nil if EL or any ancestor is a no-html element type.
See `org-live--no-html-blocks'."
  (let ((cur el)
        (hit nil))
    (while (and cur (not hit))
      (when (memq (org-element-type cur) org-live--no-html-blocks)
        (setq hit t))
      (setq cur (org-element-property :parent cur)))
    hit))

(defun org-live--collect-leaves (tree sel-beg sel-end types)
  "Walk TREE and return leaf ranges of TYPES overlapping the selection.
TYPES is a single org-element type symbol or a list of symbols
suitable for `org-element-map'.  Each result is a (BEG . END)
cons in document order; ranges that do not intersect SEL-BEG /
SEL-END or that sit inside an `org-live--no-html-blocks'
ancestor are omitted.

The leaf range is computed by element type:
- `headline' uses `org-live--headline-text-range'.
- `paragraph' uses `org-live--paragraph-content-range'.
- `table-cell' uses `org-live--cell-content-range'.

Other types passed in TYPES are silently skipped (no range
helper).  ponytail: full-tree walk; add early-exit (skip
subtrees whose `:end' <= SEL-BEG or `:begin' >= SEL-END) when
profiling shows it matters."
  (let (acc)
    (org-element-map tree types
      (lambda (el)
        (unless (org-live--in-no-html-ancestor-p el)
          (let ((range
                 (pcase (org-element-type el)
                   ('headline   (org-live--headline-text-range el))
                   ('paragraph  (org-live--paragraph-content-range el))
                   ('table-cell (org-live--cell-content-range el)))))
            (when (and range
                       (org-live--leaf-overlaps-p
                        (car range) (cdr range) sel-beg sel-end))
              (push range acc))))))
    (nreverse acc)))

(defun org-live--apply-mode (cb ce sel-beg sel-end mode multi-p mode-map)
  "Compute the run for a leaf at (CB . CE) under MODE.
SEL-BEG and SEL-END are the selection bounds.  MULTI-P is non-nil
when more than one leaf in MODE's universe overlaps the
selection.  MODE-MAP is an alist mapping the abstract keys
`whole' and `whole-on-multi' to the concrete mode symbols
expected for the current leaf class (element vs table cell).
Returns nil if the resulting run is empty.

Signals a `error' if MODE is not `sub-range' and is not one of
the values in MODE-MAP — catches typos in
`org-live-selection-element-mode' or
`org-live-selection-table-mode' at first export rather than
producing silently-wrong highlights."
  (let* ((whole-sym       (cdr (assq 'whole mode-map)))
         (whole-multi-sym (cdr (assq 'whole-on-multi mode-map))))
    (unless (or (eq mode 'sub-range)
                (eq mode whole-sym)
                (eq mode whole-multi-sym))
      (error "Unknown org-live selection mode: %S" mode))
    (let ((run (cond
                ((eq mode whole-sym)
                 (cons cb ce))
                ((and (eq mode whole-multi-sym) multi-p)
                 (cons cb ce))
                (t
                 (cons (max sel-beg cb) (min sel-end ce))))))
      (when (< (car run) (cdr run))
        run))))

(defun org-live--inject-runs (runs)
  "Insert HTML selection-highlight markers around each pre-computed sub-range.
RUNS is a list of (BEG . END) sub-ranges, typically the return
value of `org-live--selection-text-runs'.  Sorted ascending by
BEG.  No-op when RUNS is nil.

Iterates the runs in *reverse* document order so earlier runs'
positions are not disturbed by later insertions.  For each run,
the closing marker is inserted before the opening marker for the
same reason — the close goes in first so the open's position
remains stable.

The wrapping HTML uses Org's `@@html:...@@' export snippet syntax
so markers survive ox-html unchanged regardless of surrounding org
context (paragraph, list, heading, table cell).

Returns nil; effects are entirely on the current buffer."
  (dolist (run (nreverse (copy-sequence runs)))
    (let ((beg (car run))
          (end (cdr run)))
      (when (< beg end)
        (save-excursion
          (goto-char end)
          (insert "@@html:</span>@@")
          (goto-char beg)
          (insert (format "@@html:<span class=\"%s\">@@"
                          org-live--selection-class)))))))

(defun org-live--inject-selection-markers (range)
  "Wrap the buffer text in RANGE with HTML selection-highlight markers.
RANGE is a cons (BEG . END) of buffer positions in the *current*
buffer.  No-op when RANGE is nil.

Computes one run per touched leaf element via
`org-live--selection-text-runs', then injects the markers via
`org-live--inject-runs'.  See those functions for details on run
selection and marker placement.

Returns nil; effects are entirely on the current buffer."
  (org-live--inject-runs (org-live--selection-text-runs range)))

(defun org-live--selection-color ()
  "Return the CSS color string for `.org-live-selection' rule.
Resolution, highest precedence first:

  1. `org-live-selection-background', when non-nil.
  2. The active org-live theme's `:selection-color' plist key,
     when registered.
  3. The CSS function string
     `color-mix(in srgb, currentColor 15%, transparent)' which
     produces a translucent shade of the rendered theme's text
     color.  Theme-agnostic and works on light, dark, or
     custom-styled output."
  (or org-live-selection-background
      (let ((theme (org-live--effective-theme)))
        (org-live-theme-property theme :selection-color))
      "color-mix(in srgb, currentColor 15%, transparent)"))

(defun org-live--style-block ()
  "Return a `<style>' element string for the selection-highlight CSS rule.
Used by `org-live--with-theme' to inject theme-aware highlight
CSS into the exported HTML's head, alongside the JS shim.

The rule sets only `background' (driven by
`org-live--selection-color') plus a small set of layout-friendly
defaults (`border-radius', `padding', `box-decoration-break').
The latter ensures multi-line highlights render with rounded
corners at every line break, not just at the start and end."
  (format
   "<style>
.%s {
  background: %s;
  border-radius: 2px;
  padding: 0 2px;
  box-decoration-break: clone;
  -webkit-box-decoration-break: clone;
}
</style>"
   org-live--selection-class
   (org-live--selection-color)))

(defun org-live--top-visible-percent (&optional buffer)
  "Return the percent (0..100, integer) of `window-start' in BUFFER.
BUFFER defaults to the current buffer.  The percent is computed
as the line number of `window-start' divided by the total line
count, scaled and truncated.

Returns 0 for empty buffers and for buffers not currently
displayed in any window (no `window-start' available).  Single-line
buffers return 0 — there's no meaningful position to scroll to.

The mapping is linear over line count.  Visual density is
ignored, so a buffer with a large source block followed by short
prose will land slightly off; this is acceptable per the
reference implementation in `markdown-preview-mode'."
  (with-current-buffer (or buffer (current-buffer))
    (let ((total (count-lines (point-min) (point-max)))
          (win (get-buffer-window (current-buffer) t)))
      (cond
       ((zerop total) 0)
       ((null win) 0)
       (t
        (let ((top (line-number-at-pos (window-start win))))
          (truncate (* 100.0 (/ (float top) total)))))))))

(defconst org-live--follow-script
  "<script>
(function() {
  var lastAnchor = null, suspendUntil = 0;
  function log(msg) {
    if (window.console && console.log) {
      console.log('[org-live] ' + msg);
    }
  }
  function readAnchor() {
    var el = document.querySelector('[data-org-live-anchor]');
    return el ? el.dataset.orgLiveAnchor : null;
  }
  function applyScroll(anchor) {
    if (Date.now() < suspendUntil) return;
    if (!anchor) return;
    var el = document.getElementById(anchor);
    if (!el) { log('no element for anchor: ' + anchor); return; }
    el.scrollIntoView({ behavior: 'smooth', block: 'start' });
    log('scrolled to anchor: ' + anchor);
  }
  function go() {
    var a = readAnchor();
    if (a !== lastAnchor) {
      lastAnchor = a;
      log('target anchor: ' + a);
    }
    applyScroll(a);
  }
  ['wheel','touchstart','keydown'].forEach(function(ev) {
    document.addEventListener(ev, function() {
      suspendUntil = Date.now() + 5000;
    });
  });
  // Multiple entry points for impatient-mode's iframe doc.write reloads
  // and CDN-CSS reflows.  applyScroll is idempotent.
  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', go);
  } else {
    go();
  }
  window.addEventListener('load', go);
  // Re-apply when content reflows: fonts, CDN CSS, images all change
  // element offsets after the initial scroll.  Without this, the first
  // scroll lands at unstyled coordinates and the user is left at the
  // wrong place once the page settles.
  if (window.ResizeObserver) {
    var obs = new ResizeObserver(function() {
      if (lastAnchor) applyScroll(lastAnchor);
    });
    if (document.body) {
      obs.observe(document.body);
    } else {
      document.addEventListener('DOMContentLoaded', function() {
        obs.observe(document.body);
      });
    }
  }
  [50, 250, 1000, 2000].forEach(function(ms) {
    setTimeout(function() {
      if (lastAnchor) applyScroll(lastAnchor);
    }, ms);
  });
  log('shim installed');
})();
</script>"
  "Inline script injected into preview HTML when viewport-follow is on.
Reads the `data-org-live-anchor' attribute from the body envelope
and calls `scrollIntoView' on the element with that DOM id.

Multi-stage scroll application handles browser quirks under
`impatient-mode''s `doc.write'-based iframe refresh:

- Initial attempt on `DOMContentLoaded' or immediately if
  document is past parsing.
- Re-attempt on `load' (after stylesheets settle).
- `ResizeObserver' watches body for height changes (CDN CSS,
  fonts, images) and re-scrolls when reflow occurs.
- Fallback timeouts at 50ms, 250ms, 1s, 2s catch any quirk-mode
  cases not covered above.

Suspends auto-scroll for 5 seconds after any user wheel, touch,
or key event so the user is not yanked back while interacting
with the preview directly.

A no-op when no envelope element is present, so toggling
`org-live-follow-window' off mid-session is safe.  Console logs
prefixed with `[org-live]' are emitted at each decision point to
aid debugging in the browser DevTools console.

ponytail: vanilla JS only, no jQuery; if a future theme requires
jQuery to be present anyway, refactoring to use `$(...)' would be
a one-liner.  No need to pre-empt.")




(defmacro org-live--with-theme (theme &rest body)
  "Run BODY with `org-html-head' and friends bound for THEME.
THEME is evaluated exactly once.  No intermediate names leak into
BODY's scope.

When `org-live-follow-window' is non-nil, the viewport-follow
script is appended to `org-html-head-extra' so the rendered
preview can scroll to mirror the source buffer's `window-start'.

When `org-live-highlight-selection' is non-nil, a `<style>' block
defining the `.org-live-selection' rule is also appended.

The append preserves any user customization of
`org-html-head-extra' and any additions made by theme packages —
they compose."
  (declare (indent 1) (debug t))
  (let ((sym (make-symbol "theme"))
        (use-default (make-symbol "use-default"))
        (extra (make-symbol "extra")))
    `(let* ((,sym ,theme)
            (,use-default (org-live-theme-uses-default-style-p ,sym))
            (,extra (concat (or org-html-head-extra "")
                            (when org-live-follow-window
                              (concat "\n" org-live--follow-script))
                            (when org-live-highlight-selection
                              (concat "\n" (org-live--style-block)))))
            (org-html-head-include-default-style ,use-default)
            (org-html-head-include-scripts ,use-default)
            (org-html-head (if ,use-default
                               ""
                             (org-live-theme-head ,sym)))
            (org-html-head-extra ,extra))
       ,@body)))

(defconst org-live--default-export-options
  '(:with-toc t :html-self-link-headlines nil)
  "Default Org export options used by `org-live--export-to-string'.
Themes may override individual keys via their `:export-options'
plist.")

(defconst org-live--body-tag-regexp
  "<body[^>]*>"
  "Regexp matching the opening `<body>' tag of an exported HTML page.
Used to inject the viewport-follow envelope immediately after the
opening body tag so the anchor attribute is queryable from the
DOM regardless of theme structure.")

(defun org-live--inject-anchor-envelope (html anchor-id)
  "Wrap HTML's body content in a `data-org-live-anchor' envelope.
HTML is the full exported HTML string from `org-export-as'.
ANCHOR-ID is a string naming a DOM `id' that the JS shim will
target with `scrollIntoView'.  Normally `org-live--cursor-anchor-id'.

Returns HTML with `<div data-org-live-anchor=\"ANCHOR\"
style=\"display: contents;\">' inserted directly after the opening
`<body>' tag and a closing `</div>' inserted before the final
`</body>' tag.  `display: contents' makes the wrapper
layout-transparent so existing theme CSS that targets
`body > foo' selectors keeps working.

If HTML contains no `<body>' tag (a malformed or partial export),
returns HTML unchanged.  Likewise if no closing `</body>' is
found, returns HTML unchanged — the envelope must be balanced or
not present at all."
  (if (and anchor-id
           (string-match org-live--body-tag-regexp html)
           (string-match-p "</body>" html))
      (let* ((body-tag-end (match-end 0))
             (open (concat (substring html 0 body-tag-end)
                           (format
                            "\n<div data-org-live-anchor=\"%s\" style=\"display: contents;\">"
                            anchor-id)
                           (substring html body-tag-end))))
        (replace-regexp-in-string "</body>" "</div>\n</body>" open t t))
    html))

(defun org-live--export-to-string (&optional cursor-position selection selection-runs)
  "Export the current Org buffer to an HTML string.
Respects the buffer-local `org-live-current-theme' and merges any
`:export-options' plist from the active theme on top of
`org-live--default-export-options'.

If CURSOR-POSITION is non-nil and `org-live-follow-window' is
non-nil, an HTML anchor span (`org-live--cursor-anchor-id') is
injected into the source just before the heading at or above
CURSOR-POSITION, and the exported body is wrapped in a
`data-org-live-anchor=\"...\"' envelope so the viewport-follow
script can call `scrollIntoView' on the marker.

If SELECTION-RUNS is non-nil and `org-live-highlight-selection'
is non-nil, SELECTION-RUNS is a list of (BEG . END) sub-ranges
\(typically pre-computed by `org-live--selection-text-runs' in
the source buffer) that are injected directly via
`org-live--inject-runs'.  This is the keystroke-preview hot path:
parse-and-runs ran in the source buffer (where the parse cache
lives) and the export runs in a temp buffer with the runs handed
across as plain integer positions.

Otherwise, if SELECTION is non-nil and
`org-live-highlight-selection' is non-nil, SELECTION is a cons
\(BEG . END) of buffer positions in the *current* buffer; runs
are computed in the current buffer and the contained text is
wrapped in
`@@html:<span class=\"org-live-selection\">@@...@@html:</span>@@'
markers before export so the rendered HTML highlights the
selection.

CURSOR-POSITION, SELECTION, and SELECTION-RUNS are buffer
positions in the *current* buffer (the one being exported), not
the user's source buffer — the caller must transfer positions
when running export from a temp buffer.  All default to nil; any
combination is permitted, but SELECTION-RUNS takes precedence
over SELECTION.

Selection markers are inserted before cursor-anchor injection so
that the cursor anchor's added line does not shift the selection
endpoints.  Within the selection injection itself, the closing
marker is inserted before the opening one for the same reason.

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
         (org-export-show-temporary-export-buffer nil)
         (org-export-before-processing-functions
          (if org-live-convert-backticks
              (cons #'org-live--convert-backticks
                    (or org-export-before-processing-functions nil))
            org-export-before-processing-functions)))
    ;; Inject selection markers first so cursor-anchor's added newline
    ;; does not shift the selection range.  Selection markers are
    ;; inline (no new lines), so they don't shift anything else.
    (when org-live-highlight-selection
      (cond
       (selection-runs (org-live--inject-runs selection-runs))
       (selection (org-live--inject-selection-markers selection))))
    (when (and cursor-position org-live-follow-window)
      (org-live--inject-cursor-anchor cursor-position))
    (let ((raw (org-live--with-theme theme
                 (org-export-as 'html nil nil nil merged))))
      (if (and cursor-position org-live-follow-window)
          (org-live--inject-anchor-envelope raw org-live--cursor-anchor-id)
        raw))))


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

When `org-live-follow-window' is non-nil, the buffer position of
the heading at or above `window-start' (computed from the
*source* BUFFER) is passed to `org-live--export-to-string'.

When `org-live-highlight-selection' is non-nil and BUFFER has an
active region or visual selection, the selection runs are
computed in the *source* BUFFER (so the org-element parse cache
on `org-live--parse-tree-cache' is reused across calls on an
unmodified buffer) and the resulting (BEG . END) sub-ranges are
passed to the export.  Buffer positions are valid in the temp
buffer because `buffer-substring-no-properties' on a buffer-wide
range copies all content with offsets preserved — position N in
the source maps to position N in the temp buffer.

Note (perf): this runs `org-mode' inside the temp buffer on every
keystroke that triggers an impatient-mode push, which is
intentionally heavy — `org-mode' activation is required so
`org-export-as' sees a valid Org parse state.  We suppress
`org-mode-hook' to skip user hooks, which keeps activation cheap
in practice (sub-50ms on typical buffers), but enabling expensive
modes via the global `change-major-mode-hook' or other indirect
paths will still slow this down.  If preview latency becomes an
issue, profile this function first."
  (let (src theme cursor-pos runs)
    (with-current-buffer buffer
      (setq src (buffer-substring-no-properties (point-min) (point-max))
            theme (org-live--effective-theme)
            cursor-pos (and org-live-follow-window
                            (org-live--cursor-heading-position buffer)))
      ;; Compute runs in the source buffer so the parse-tree cache on
      ;; `org-live--parse-tree-cache' (keyed on
      ;; `buffer-chars-modified-tick') is reused across calls.  The
      ;; resulting positions are valid in the temp buffer below because
      ;; the temp buffer is a verbatim character-for-character copy.
      (when org-live-highlight-selection
        (let ((selection (org-live--active-selection buffer)))
          (when selection
            (setq runs (org-live--selection-text-runs selection))))))
    (princ
     (with-temp-buffer
       (insert src)
       (let ((org-mode-hook nil))
         (org-mode))
       (setq-local org-live-current-theme theme)
       (org-live--export-to-string cursor-pos nil runs))
     (current-buffer))))

(defun org-live--maybe-push-viewport (&rest _)
  "Push a fresh render to `impatient-mode' clients if state has changed.
No-op when `impatient-mode' is off in the current buffer, or when
neither the top visible line nor the active selection has changed
since the last push.

Tracks two pieces of state:

  - `org-live--follow-last-top-line': line of `window-start' in the
    buffer's window.  Triggers a push when the user scrolls or
    moves point such that the viewport advances.
  - `org-live--last-selection': cons of (BEG . END) of the active
    region or evil visual range, or nil when there is no
    selection.  Triggers a push when the user starts, extends, or
    drops a selection.

A push fires when *either* piece of state has changed.  Sitting
still on the same line with the same (or no) selection is a
no-op, even when the function is invoked many times per second
from `post-command-hook'.

Used as the body of the viewport-follow idle timer, the
`window-scroll-functions' hook, and `org-live--post-command-hook'.
Accepts and discards arbitrary arguments so it can serve all
call sites — `window-scroll-functions' passes `(window start-pos)'
which we ignore and re-derive from the buffer's window instead,
since the hook may fire for a window whose buffer differs from
`current-buffer' transiently.

Uses `get-buffer-window' with the t frame argument so a buffer
displayed on a different frame still gets tracked.  When the
buffer is displayed in multiple windows, the first matching
window is used; this is not configurable but is a deliberately
simple choice — multi-window-per-buffer setups are rare for
preview workflows.

ponytail: `imp--on-change' is impatient-mode internal API; same
coupling caveat as `org-live-cycle-theme'.  If renamed upstream,
viewport-follow silently degrades and the user will notice
because the preview stops scrolling.  Acceptable failure mode."
  (when (and (bound-and-true-p impatient-mode)
             (fboundp 'imp--on-change))
    (let* ((win (get-buffer-window (current-buffer) t))
           (top (and win (line-number-at-pos (window-start win))))
           (sel (and org-live-highlight-selection
                     (org-live--active-selection)))
           (top-changed (and top
                             org-live-follow-window
                             (not (eq top org-live--follow-last-top-line))))
           (sel-changed (and org-live-highlight-selection
                             (not (equal sel org-live--last-selection)))))
      (when (or top-changed sel-changed)
        (when top-changed (setq org-live--follow-last-top-line top))
        (when sel-changed (setq org-live--last-selection sel))
        (condition-case _ (imp--on-change (point-min) (point-max) 0)
          (error nil))))))

(defun org-live--post-command-hook ()
  "`post-command-hook' wrapper around `org-live--maybe-push-viewport'.
Provides snappy selection updates: every command (cursor move,
visual-state change, region activation/deactivation) triggers an
immediate push attempt.  The push itself is gated on actual state
change inside `org-live--maybe-push-viewport', so commands that
don't move the viewport or selection are essentially free.

Wrapped in `condition-case' so a failure here cannot wedge
post-command processing in the source buffer."
  (condition-case _ (org-live--maybe-push-viewport)
    (error nil)))

(defun org-live--install-follow-hooks ()
  "Install the viewport-follow idle timer, scroll hook, and post-command hook."
  (when (null org-live--follow-idle-timer)
    (let ((buf (current-buffer)))
      (setq org-live--follow-idle-timer
            (run-with-idle-timer
             org-live-follow-idle-delay :repeat
             (lambda ()
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (org-live--maybe-push-viewport))))))))
  (add-hook 'window-scroll-functions
            #'org-live--maybe-push-viewport nil t)
  (add-hook 'post-command-hook
            #'org-live--post-command-hook nil t))

(defun org-live--remove-follow-hooks ()
  "Remove the viewport-follow idle timer, scroll hook, and post-command hook."
  (when (timerp org-live--follow-idle-timer)
    (cancel-timer org-live--follow-idle-timer))
  (setq org-live--follow-idle-timer nil
        org-live--follow-last-top-line nil
        org-live--last-selection nil)
  (remove-hook 'window-scroll-functions
               #'org-live--maybe-push-viewport t)
  (remove-hook 'post-command-hook
               #'org-live--post-command-hook t))

(defun org-live--disable-other-previews ()
  "Disable `impatient-mode' in every other buffer, returning their names.
Mirrors the toggle-off branch of `org-live-keystroke-preview':
removes follow hooks, clears the user filter, turns
`impatient-mode' off.  Skips the current buffer.

ponytail: targets any buffer with `impatient-mode' on, not just
ones org-live turned on.  If a non-org-live consumer of
`impatient-mode' shows up, gate this on a buffer-local marker
set in `org-live-keystroke-preview'."
  (let ((self (current-buffer))
        (killed nil))
    (dolist (buf (buffer-list))
      (when (and (not (eq buf self))
                 (buffer-live-p buf)
                 (buffer-local-value 'impatient-mode buf))
        (with-current-buffer buf
          (ignore-errors (org-live--remove-follow-hooks))
          (ignore-errors (imp-set-user-filter nil))
          (ignore-errors (impatient-mode -1)))
        (push (buffer-name buf) killed)))
    (nreverse killed)))

;;;###autoload
(defun org-live-keystroke-preview ()
  "Toggle keystroke-level live HTML preview of the current Org buffer.
Starts `simple-httpd' if needed, enables `impatient-mode' with an
Org-export filter, and opens the live URL in the default browser.
Toggling off clears the user filter and emits a confirmation
message.

Only one keystroke preview can be active at a time.  Enabling the
preview in a buffer first disables `impatient-mode' (and clears
the org-live filter and follow hooks) in every other buffer where
it is currently on, so that the new preview is the sole live
page.  The number of displaced previews is included in the
confirmation message.

When `org-live-follow-window' is non-nil (the default), enabling
the preview also installs a buffer-local idle timer at
`org-live-follow-idle-delay' and a `window-scroll-functions' hook
that together push a fresh render whenever the top visible line
of the source buffer changes.  The browser scrolls to a
proportional position via the JavaScript shim defined in
`org-live--follow-script'.  Both hooks are removed on disable.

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
        (let ((displaced (org-live--disable-other-previews)))
          (imp-set-user-filter #'org-live--impatient-filter)
          (org-live--install-follow-hooks)
          (let ((url (format "http://localhost:%d/imp/live/%s/"
                             httpd-port
                             (url-hexify-string (buffer-name)))))
            (browse-url url)
            (cond
             ((null displaced)
              (message "org-live keystroke preview at %s" url))
             ((= 1 (length displaced))
              (message "org-live keystroke preview at %s (replaced %s)"
                       url (car displaced)))
             (t
              (message "org-live keystroke preview at %s (replaced %d previews)"
                       url (length displaced))))))
      (error
       ;; Roll back: clear filter, turn impatient-mode back off, and
       ;; surface the original error so the user knows why.
       (ignore-errors (org-live--remove-follow-hooks))
       (ignore-errors (imp-set-user-filter nil))
       (ignore-errors (impatient-mode -1))
       (signal (car err) (cdr err)))))
   (t
    (org-live--remove-follow-hooks)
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

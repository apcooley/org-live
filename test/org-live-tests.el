;;; org-live-tests.el --- Tests for org-live  -*- lexical-binding: t -*-

;; Copyright (C) 2026 Aaron Cooley

;; Author: Aaron Cooley <aaron@example.com>

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;;; Commentary:

;; ERT tests for org-live.  Three layers:
;;
;; 1. Unit tests for the public API: theme registration, lookup,
;;    plist parsing, error handling.
;; 2. State-machine tests for `org-live-cycle-theme': advancement,
;;    wrap-around, buffer-locality.
;; 3. Integration tests that export the showcase fixture with each
;;    registered theme and assert on the rendered HTML.
;;
;; All tests use `with-temp-buffer'.  No `find-file' against fixture
;; paths.  The fixture is read via `insert-file-contents' into a temp
;; buffer, then `org-mode' is activated, then the export pipeline runs.

;;; Code:

(require 'ert)
(require 'org)
(require 'org-live)
(require 'org-live-themes)

(defvar org-live-tests--fixture
  (expand-file-name "fixtures/showcase.org"
                    (file-name-directory
                     (or load-file-name buffer-file-name)))
  "Path to the showcase.org fixture used by integration tests.")

(defun org-live-tests--with-fixture-buffer (theme thunk)
  "Open the fixture in a temp buffer with THEME active, run THUNK.
THUNK is called with no arguments inside the buffer.  Returns
THUNK's return value.  Buffer is killed on exit."
  (let ((buf (generate-new-buffer "*org-live-test*")))
    (unwind-protect
        (with-current-buffer buf
          (insert-file-contents org-live-tests--fixture)
          (let ((org-mode-hook nil))
            (org-mode))
          (setq-local org-live-current-theme theme)
          (funcall thunk))
      (kill-buffer buf))))

(defun org-live-tests--export-to-string (theme)
  "Export the fixture with THEME active and return the HTML as a string.
This is the integration-test workhorse."
  (org-live-tests--with-fixture-buffer
   theme
   (lambda ()
     (let ((org-export-show-temporary-export-buffer nil)
           (org-mode-hook nil))
       (org-live--export-to-string)))))


;;; --- Layer 1: unit tests -------------------------------------------------

(ert-deftest org-live-test-builtin-themes-registered ()
  "Built-in themes (readtheorg, bigblow, plain, bare) are registered."
  (dolist (theme '(readtheorg bigblow plain bare))
    (should (org-live-theme-registered-p theme))))

(ert-deftest org-live-test-theme-head-returns-string ()
  "`org-live-theme-head' returns a string for each non-default theme."
  (should (stringp (org-live-theme-head 'readtheorg)))
  (should (stringp (org-live-theme-head 'bigblow)))
  (should (stringp (org-live-theme-head 'bare))))

(ert-deftest org-live-test-bare-theme-is-empty ()
  "The `bare' theme produces an empty head string."
  (should (string-empty-p (org-live-theme-head 'bare))))

(ert-deftest org-live-test-readtheorg-head-content ()
  "The `readtheorg' theme head includes its known signature CSS link."
  (should (string-match-p "readtheorg.css"
                          (org-live-theme-head 'readtheorg))))

(ert-deftest org-live-test-bigblow-head-content ()
  "The `bigblow' theme head includes its known signature CSS link."
  (should (string-match-p "bigblow.css"
                          (org-live-theme-head 'bigblow))))

(ert-deftest org-live-test-plain-theme-uses-org-default ()
  "The `plain' theme signals \"use Org's built-in stylesheet\"."
  ;; The contract: `plain' resolves to the special value `:default'.
  ;; Implementation may expose this via a separate predicate; here we
  ;; assert behavior through `org-live-theme-uses-default-style-p'.
  (should (org-live-theme-uses-default-style-p 'plain))
  (should-not (org-live-theme-uses-default-style-p 'readtheorg))
  (should-not (org-live-theme-uses-default-style-p 'bare)))

(ert-deftest org-live-test-unknown-theme-errors ()
  "Looking up an unregistered theme signals a clear error."
  (let ((err (should-error (org-live-theme-head 'totally-fake-theme-xyz)
                           :type 'user-error)))
    (should (string-match-p "totally-fake-theme-xyz" (cadr err)))))

(ert-deftest org-live-test-register-theme-adds-entry ()
  "`org-live-register-theme' adds new themes to the registry."
  (unwind-protect
      (progn
        (org-live-register-theme 'test-temp-theme
                                 :head-string "<style>/* test */</style>"
                                 :description "Temporary test theme")
        (should (org-live-theme-registered-p 'test-temp-theme))
        (should (string-match-p "test"
                                (org-live-theme-head 'test-temp-theme))))
    (org-live-unregister-theme 'test-temp-theme))
  (should-not (org-live-theme-registered-p 'test-temp-theme)))

(ert-deftest org-live-test-register-theme-replaces-existing ()
  "Registering an existing theme name replaces the previous entry."
  (unwind-protect
      (progn
        (org-live-register-theme 'test-replace-theme
                                 :head-string "<!-- v1 -->")
        (org-live-register-theme 'test-replace-theme
                                 :head-string "<!-- v2 -->")
        (should (string-match-p "v2"
                                (org-live-theme-head 'test-replace-theme)))
        (should-not (string-match-p "v1"
                                    (org-live-theme-head 'test-replace-theme))))
    (org-live-unregister-theme 'test-replace-theme)))

(ert-deftest org-live-test-register-theme-requires-head-or-default ()
  "Registering a theme without head-string or default flag errors."
  (should-error (org-live-register-theme 'incomplete-theme)
                :type 'user-error))

(ert-deftest org-live-test-list-themes-includes-builtins ()
  "`org-live-list-themes' returns at least all built-in themes."
  (let ((themes (org-live-list-themes)))
    (dolist (builtin '(readtheorg bigblow plain bare))
      (should (memq builtin themes)))))


;;; --- Layer 2: state-machine tests ----------------------------------------

(ert-deftest org-live-test-cycle-advances-through-themes ()
  "`org-live-cycle-theme' advances through registered themes in order."
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (setq-local org-live-current-theme 'readtheorg)
    (let ((seen '()))
      (dotimes (_ (length (org-live-list-themes)))
        (org-live-cycle-theme)
        (push org-live-current-theme seen))
      ;; After N cycles where N is the number of themes, we should have
      ;; visited every theme exactly once.
      (should (equal (sort (copy-sequence seen) #'string<)
                     (sort (copy-sequence (org-live-list-themes))
                           #'string<))))))

(ert-deftest org-live-test-cycle-wraps-around ()
  "Cycling past the last theme wraps to the first."
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (let* ((themes (org-live-list-themes))
           (last (car (last themes)))
           (first (car themes)))
      (setq-local org-live-current-theme last)
      (org-live-cycle-theme)
      (should (eq org-live-current-theme first)))))

(ert-deftest org-live-test-current-theme-is-buffer-local ()
  "`org-live-current-theme' is buffer-local: changing it in one buffer
doesn't affect another."
  (let ((buf-a (generate-new-buffer "*org-live-a*"))
        (buf-b (generate-new-buffer "*org-live-b*")))
    (unwind-protect
        (progn
          (with-current-buffer buf-a
            (let ((org-mode-hook nil)) (org-mode))
            (setq-local org-live-current-theme 'bigblow))
          (with-current-buffer buf-b
            (let ((org-mode-hook nil)) (org-mode))
            (setq-local org-live-current-theme 'plain))
          (with-current-buffer buf-a
            (should (eq org-live-current-theme 'bigblow)))
          (with-current-buffer buf-b
            (should (eq org-live-current-theme 'plain))))
      (kill-buffer buf-a)
      (kill-buffer buf-b))))

(ert-deftest org-live-test-cycle-from-unknown-theme ()
  "Cycling when current theme is not in the registry resets to first."
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (setq-local org-live-current-theme 'totally-not-real)
    (org-live-cycle-theme)
    (should (memq org-live-current-theme (org-live-list-themes)))))


;;; --- Layer 3: integration tests ------------------------------------------

(ert-deftest org-live-test-export-readtheorg ()
  "Exporting fixture with readtheorg includes the readtheorg.css link."
  (let ((html (org-live-tests--export-to-string 'readtheorg)))
    (should (stringp html))
    (should (string-match-p "readtheorg.css" html))))

(ert-deftest org-live-test-export-bigblow ()
  "Exporting fixture with bigblow includes the bigblow.js script tag."
  (let ((html (org-live-tests--export-to-string 'bigblow)))
    (should (string-match-p "bigblow.js" html))))

(ert-deftest org-live-test-export-plain-uses-org-default-style ()
  "Exporting fixture with plain uses Org's built-in stylesheet."
  (let ((html (org-live-tests--export-to-string 'plain)))
    ;; Org's default style emits a <style> block with hardcoded selectors;
    ;; check for one we know it includes.
    (should (string-match-p "color:" html))))

(ert-deftest org-live-test-export-bare-has-no-theme-injection ()
  "Exporting fixture with bare contains no theme-injected stylesheet links."
  (let ((html (org-live-tests--export-to-string 'bare)))
    (should-not (string-match-p "readtheorg.css" html))
    (should-not (string-match-p "bigblow.css" html))))

(ert-deftest org-live-test-export-html-well-formed ()
  "Exported HTML has exactly one <head> and one </head> regardless of theme."
  (dolist (theme (org-live-list-themes))
    (let* ((html (org-live-tests--export-to-string theme))
           (heads (with-temp-buffer
                    (insert html)
                    (goto-char (point-min))
                    (let ((n 0))
                      (while (re-search-forward "<head>" nil t)
                        (setq n (1+ n)))
                      n))))
      (should (= 1 heads)))))

(ert-deftest org-live-test-export-respects-buffer-local-theme ()
  "Two different buffers can export with different themes simultaneously."
  (let ((html-a (org-live-tests--export-to-string 'readtheorg))
        (html-b (org-live-tests--export-to-string 'bigblow)))
    (should (string-match-p "readtheorg.css" html-a))
    (should (string-match-p "bigblow.js" html-b))
    ;; Cross-check: bigblow theme should NOT include readtheorg's signature.
    (should-not (string-match-p "readtheorg.css" html-b))))


;;; --- Public API surface assertions ---------------------------------------
;; These are smoke tests that the public API surface exists.  If the
;; sub-agent forgets to define a public symbol, these fail loudly.

(ert-deftest org-live-test-public-symbols-defined ()
  "All public API symbols are bound after load."
  (dolist (sym '(org-live-preview-mode
                 org-live-keystroke-preview
                 org-live-cycle-theme
                 org-live-register-theme
                 org-live-unregister-theme
                 org-live-list-themes
                 org-live-theme-head
                 org-live-theme-registered-p
                 org-live-theme-uses-default-style-p
                 org-live--export-to-string))
    (should (or (fboundp sym) (boundp sym)))))

(ert-deftest org-live-test-current-theme-default ()
  "`org-live-current-theme' has a sensible default."
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (should (memq org-live-current-theme (org-live-list-themes)))))


;;; --- Viewport follow -----------------------------------------------------
;; Cursor/viewport-following preview, modeled after markdown-preview-mode.
;; The percent calculation is the only piece worth unit-testing; the JS
;; shim and idle-timer wiring are exercised via manual smoke testing
;; documented in the README.

(defun org-live-tests--with-window-on-line (n thunk)
  "Display the current buffer, scroll to line N, then call THUNK.
Uses a fresh frame-less window via `set-window-buffer' on the
selected window so `window-start' is well-defined.  Restores the
selected window's previous buffer on exit."
  (let* ((win (selected-window))
         (prev (window-buffer win)))
    (unwind-protect
        (progn
          (set-window-buffer win (current-buffer))
          (goto-char (point-min))
          (forward-line (1- n))
          (set-window-start win (point))
          (funcall thunk))
      (set-window-buffer win prev))))

(ert-deftest org-live-test-top-visible-percent-empty-buffer ()
  "Empty buffer returns 0; no division-by-zero."
  (with-temp-buffer
    (org-live-tests--with-window-on-line
     1 (lambda () (should (= 0 (org-live--top-visible-percent)))))))

(ert-deftest org-live-test-top-visible-percent-no-window ()
  "Buffer not displayed in any window returns 0."
  (with-temp-buffer
    (insert (mapconcat #'number-to-string (number-sequence 1 100) "\n"))
    ;; This buffer is never set on a window — `get-buffer-window' returns nil.
    (should (= 0 (org-live--top-visible-percent)))))

(ert-deftest org-live-test-top-visible-percent-line-1 ()
  "Top-of-buffer position returns 1 (or 0 for very small buffers)."
  (with-temp-buffer
    (insert (mapconcat #'number-to-string (number-sequence 1 100) "\n"))
    (org-live-tests--with-window-on-line
     1
     (lambda ()
       (let ((p (org-live--top-visible-percent)))
         (should (and (>= p 0) (<= p 2))))))))

(ert-deftest org-live-test-top-visible-percent-line-50 ()
  "Mid-buffer returns ~50."
  (with-temp-buffer
    (insert (mapconcat #'number-to-string (number-sequence 1 100) "\n"))
    (org-live-tests--with-window-on-line
     50
     (lambda ()
       (let ((p (org-live--top-visible-percent)))
         (should (and (>= p 47) (<= p 53))))))))

(ert-deftest org-live-test-top-visible-percent-last-line ()
  "Last line returns close to 100."
  (with-temp-buffer
    (insert (mapconcat #'number-to-string (number-sequence 1 100) "\n"))
    (org-live-tests--with-window-on-line
     100
     (lambda ()
       (let ((p (org-live--top-visible-percent)))
         (should (and (>= p 95) (<= p 100))))))))

(ert-deftest org-live-test-anchor-envelope-injection ()
  "Envelope is injected after `<body>' and closed before `</body>'."
  (let ((html "<html><head></head><body>\n<p>hi</p>\n</body></html>"))
    (let ((wrapped (org-live--inject-anchor-envelope html "org-live-cursor")))
      (should (string-match-p
               "<body>\n<div data-org-live-anchor=\"org-live-cursor\""
               wrapped))
      (should (string-match-p "</div>\n</body>" wrapped))
      ;; Original content survives.
      (should (string-match-p "<p>hi</p>" wrapped)))))

(ert-deftest org-live-test-anchor-envelope-no-body-tag ()
  "Malformed HTML without `<body>' is returned unchanged."
  (let ((html "<html><head></head>no body here</html>"))
    (should (equal html (org-live--inject-anchor-envelope html "x")))))

(ert-deftest org-live-test-anchor-envelope-nil-anchor ()
  "Nil ANCHOR-ID returns HTML unchanged."
  (let ((html "<html><body>x</body></html>"))
    (should (equal html (org-live--inject-anchor-envelope html nil)))))

(ert-deftest org-live-test-export-includes-follow-script ()
  "When `org-live-follow-window' is non-nil, exported HTML head includes the script."
  (let ((org-live-follow-window t))
    (let ((html (org-live-tests--export-to-string 'plain)))
      ;; Script (in head) is always injected when follow-window is on.
      (should (string-match-p "scrollIntoView" html))
      (should (string-match-p "data-org-live-anchor" html)))))

(ert-deftest org-live-test-export-omits-script-when-disabled ()
  "When `org-live-follow-window' is nil, no script is injected."
  (let ((org-live-follow-window nil))
    (let ((html (org-live-tests--export-to-string 'plain)))
      (should-not (string-match-p "data-org-live-anchor" html))
      (should-not (string-match-p "scrollIntoView" html)))))

(ert-deftest org-live-test-export-with-cursor-injects-anchor ()
  "Calling `org-live--export-to-string' with a cursor position injects the anchor span."
  (let ((org-live-follow-window t))
    (org-live-tests--with-fixture-buffer
     'plain
     (lambda ()
       (goto-char (point-min))
       ;; Find the first heading and pass its position.
       (when (re-search-forward "^\\* " nil t)
         (let* ((heading-pos (match-beginning 0))
                (html (org-live--export-to-string heading-pos)))
           (should (string-match-p "id=\"org-live-cursor\"" html))
           (should (string-match-p
                    "data-org-live-anchor=\"org-live-cursor\""
                    html))))))))

(ert-deftest org-live-test-cursor-heading-position-no-window ()
  "`org-live--cursor-heading-position' returns nil when buffer has no window."
  (with-temp-buffer
    (insert "* Heading 1\nSome content\n* Heading 2\n")
    (let ((org-mode-hook nil)) (org-mode))
    ;; This buffer is never displayed.
    (should (null (org-live--cursor-heading-position)))))


;;; --- Selection highlighting ----------------------------------------------

(ert-deftest org-live-test-active-selection-no-region ()
  "`org-live--active-selection' returns nil with no active region."
  (with-temp-buffer
    (insert "Some text here.")
    (let ((org-mode-hook nil)) (org-mode))
    (should (null (org-live--active-selection)))))

(ert-deftest org-live-test-active-selection-vanilla-region ()
  "`org-live--active-selection' returns (BEG . END) for a vanilla region."
  (with-temp-buffer
    (insert "Hello world.")
    (let ((org-mode-hook nil)) (org-mode))
    ;; transient-mark-mode + active mark is the standard vanilla setup
    ;; that `use-region-p' checks for.
    (transient-mark-mode 1)
    (goto-char 1)
    (push-mark (point) t t)
    (goto-char 6)
    (activate-mark)
    (let ((sel (org-live--active-selection)))
      (should (consp sel))
      (should (= (car sel) 1))
      (should (= (cdr sel) 6)))))

(ert-deftest org-live-test-active-selection-empty-range-nil ()
  "Empty selection (mark = point) returns nil."
  (with-temp-buffer
    (insert "Hello.")
    (let ((org-mode-hook nil)) (org-mode))
    (transient-mark-mode 1)
    (goto-char 3)
    (push-mark (point) t t)
    (activate-mark)
    ;; Mark and point at same position.
    (should (null (org-live--active-selection)))))

(ert-deftest org-live-test-active-selection-skips-code-block ()
  "Selection fully inside a #+BEGIN_SRC block returns nil."
  (with-temp-buffer
    (insert "Before.\n#+BEGIN_SRC emacs-lisp\n(message \"hi\")\n#+END_SRC\nAfter.\n")
    (let ((org-mode-hook nil)) (org-mode))
    (transient-mark-mode 1)
    ;; Place region inside the source block content.
    (goto-char (point-min))
    (search-forward "(message")
    (let ((src-beg (match-beginning 0)))
      (push-mark src-beg t t)
      (search-forward "\"hi\"")
      (activate-mark)
      ;; Both endpoints are inside the src-block body.
      (should (null (org-live--active-selection))))))

(ert-deftest org-live-test-active-selection-spanning-into-block ()
  "Selection that spans from outside into a code block is allowed."
  (with-temp-buffer
    (insert "Before text.\n#+BEGIN_SRC emacs-lisp\n(message \"hi\")\n#+END_SRC\n")
    (let ((org-mode-hook nil)) (org-mode))
    (transient-mark-mode 1)
    (goto-char (point-min))
    (push-mark (point) t t)
    (search-forward "(message")
    (activate-mark)
    ;; Beginning is in prose, end is in src-block: not skipped.
    (let ((sel (org-live--active-selection)))
      (should (consp sel)))))

(ert-deftest org-live-test-inject-selection-markers ()
  "Markers wrap the selected range correctly."
  (with-temp-buffer
    (insert "Hello world.")
    ;; Wrap "world" (positions 7..12).
    (org-live--inject-selection-markers (cons 7 12))
    (let ((s (buffer-string)))
      (should (string-match-p
               "^Hello @@html:<span class=\"org-live-selection\">@@world@@html:</span>@@\\.$"
               s)))))

(ert-deftest org-live-test-inject-selection-markers-nil-noop ()
  "Nil RANGE is a no-op."
  (with-temp-buffer
    (insert "untouched")
    (org-live--inject-selection-markers nil)
    (should (string= (buffer-string) "untouched"))))

(ert-deftest org-live-test-inject-selection-markers-skips-heading-stars ()
  "Markers landing on a heading's leading stars advance past them.
Without this guard, inserting at column 0 of a heading line breaks
the heading because the line no longer begins with `*'."
  (with-temp-buffer
    (insert "* Heading One\nbody.\n")
    (let ((org-mode-hook nil)) (org-mode))
    ;; Range covers the entire heading line including the asterisk.
    ;; Without the fix, the opening @@html:<span>@@ at position 1 makes
    ;; the line no longer start with '*' and ox-html parses it as a
    ;; paragraph.  With the fix, both endpoints are advanced past `* '
    ;; so the heading marker is preserved.
    (org-live--inject-selection-markers (cons 1 14))
    (let ((s (buffer-string)))
      ;; The line still starts with "* " — heading parser will accept it.
      (should (string-match-p "\\`\\* @@html:<span" s))
      ;; The closing marker is somewhere in/after the heading text.
      (should (string-match-p "@@html:</span>@@" s)))))

(ert-deftest org-live-test-export-with-heading-selection-preserves-h2 ()
  "Selecting a heading line (including stars) still renders as <h2>."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "* Heading One\nBody.\n* Heading Two\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      (let ((html (org-live--export-to-string nil (cons 1 14))))
        ;; Heading One should still render as <h2> with the highlight span.
        (should (string-match-p
                 "<h2[^>]*>.*<span class=\"org-live-selection\">Heading One</span>"
                 html))
        ;; Heading Two should be unaffected (no highlight class on it).
        (should (string-match-p "Heading Two</h2>" html))))))

(ert-deftest org-live-test-selection-color-user-override ()
  "User-set `org-live-selection-background' takes precedence."
  (let ((org-live-selection-background "#deadbeef"))
    (should (string= (org-live--selection-color) "#deadbeef"))))

(ert-deftest org-live-test-selection-color-theme-fallback ()
  "Theme `:selection-color' is used when user has not overridden."
  ;; Register a temporary theme with a selection-color, run with it active,
  ;; then unregister.
  (let ((org-live-selection-background nil))
    (unwind-protect
        (progn
          (org-live-register-theme 'org-live-test-sel
                                   :head-string ""
                                   :selection-color "rebeccapurple")
          (with-temp-buffer
            (let ((org-mode-hook nil)) (org-mode))
            (setq-local org-live-current-theme 'org-live-test-sel)
            (should (string= (org-live--selection-color) "rebeccapurple"))))
      (org-live-unregister-theme 'org-live-test-sel))))

(ert-deftest org-live-test-selection-color-css-fallback ()
  "Falls back to color-mix(currentColor) when neither user nor theme specifies."
  (let ((org-live-selection-background nil))
    (with-temp-buffer
      (let ((org-mode-hook nil)) (org-mode))
      ;; Active theme is whatever default is registered; built-ins don't
      ;; declare :selection-color, so fallback applies.
      (let ((c (org-live--selection-color)))
        (should (string-match-p "color-mix" c))
        (should (string-match-p "currentColor" c))))))

(ert-deftest org-live-test-style-block-contains-rule ()
  "`org-live--style-block' returns a <style> element with the selection rule."
  (let ((s (org-live--style-block)))
    (should (string-match-p "<style>" s))
    (should (string-match-p "\\.org-live-selection" s))
    (should (string-match-p "background:" s))
    (should (string-match-p "</style>" s))))

(ert-deftest org-live-test-export-with-selection-injects-class ()
  "Exporting with a SELECTION arg produces HTML containing the highlight class."
  (let ((org-live-highlight-selection t))
    (org-live-tests--with-fixture-buffer
     'plain
     (lambda ()
       ;; Find a word in actual paragraph prose, past the title/property
       ;; keywords (which don't render export snippets).  The fixture has
       ;; "fixture exercises" early in body prose.
       (goto-char (point-min))
       (when (search-forward "fixture exercises" nil t)
         (let* ((beg (match-beginning 0))
                (end (match-end 0))
                (html (org-live--export-to-string nil (cons beg end))))
           (should (string-match-p "class=\"org-live-selection\"" html))))))))

(ert-deftest org-live-test-export-omits-selection-class-when-disabled ()
  "When `org-live-highlight-selection' is nil, no markers are injected."
  (let ((org-live-highlight-selection nil))
    (org-live-tests--with-fixture-buffer
     'plain
     (lambda ()
       (let ((html (org-live--export-to-string nil (cons 1 10))))
         (should-not (string-match-p "class=\"org-live-selection\"" html)))))))

(ert-deftest org-live-test-export-includes-style-when-highlight-on ()
  "Exporting with highlight on injects the .org-live-selection CSS rule."
  (let ((org-live-highlight-selection t))
    (let ((html (org-live-tests--export-to-string 'plain)))
      (should (string-match-p "\\.org-live-selection" html))
      (should (string-match-p "background:" html)))))

(ert-deftest org-live-test-export-omits-style-when-highlight-off ()
  "Exporting with highlight off does not inject the CSS rule."
  (let ((org-live-highlight-selection nil)
        ;; Also disable follow-window so head-extra is empty for a clean assert.
        (org-live-follow-window nil))
    (let ((html (org-live-tests--export-to-string 'plain)))
      (should-not (string-match-p "\\.org-live-selection" html)))))


(provide 'org-live-tests)

;;; org-live-tests.el ends here

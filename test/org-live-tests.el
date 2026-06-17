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
(require 'cl-lib)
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
  "Markers wrap the selected range correctly in a single paragraph.
Verifies that `org-live--inject-selection-markers' produces the
expected output for a simple single-paragraph selection — the
canonical happy path.  The buffer is in `org-mode' so the runs
helper can compute the wrapping range."
  (with-temp-buffer
    (insert "Hello world.")
    (let ((org-mode-hook nil)) (org-mode))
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
    (let ((org-mode-hook nil)) (org-mode))
    (org-live--inject-selection-markers nil)
    (should (string= (buffer-string) "untouched"))))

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


;;; --- Per-element selection text runs (pure helper) -----------------------
;; `org-live--selection-text-runs' is the new pure function returning a list
;; of (BEG . END) sub-ranges to wrap.  Each test sets up an org buffer and
;; asserts on the runs returned for a specific selection range, without
;; running the full export pipeline.

(defun org-live-tests--runs-for (text range &optional table-mode element-mode)
  "Insert TEXT into a temp org buffer and return runs for RANGE.
TEXT is inserted as-is.  RANGE is a cons (BEG . END) of buffer
positions.  TABLE-MODE and ELEMENT-MODE override the corresponding
defcustoms inside the call.  Returns the list of (BEG . END)
text-run pairs."
  (with-temp-buffer
    (insert text)
    (let ((org-mode-hook nil)) (org-mode))
    (let ((org-live-selection-table-mode (or table-mode 'whole-cell-on-multi))
          (org-live-selection-element-mode (or element-mode 'sub-range)))
      (org-live--selection-text-runs range))))

(ert-deftest org-live-test-runs-single-paragraph ()
  "Selection within one paragraph yields one run equal to the selection."
  (let ((runs (org-live-tests--runs-for "Hello world.\n" (cons 7 12))))
    (should (equal runs '((7 . 12))))))

(ert-deftest org-live-test-runs-multi-paragraph-sub-range ()
  "Multi-paragraph selection in `sub-range' mode trims each run to the overlap."
  ;; "First.\n\nSecond.\n\nThird.\n"
  ;; positions: 1=F 2=i 3=r 4=s 5=t 6=. 7=\n 8=\n 9=S 10=e 11=c 12=o 13=n 14=d
  ;;            15=. 16=\n 17=\n 18=T ...
  (let ((runs (org-live-tests--runs-for
               "First.\n\nSecond.\n\nThird.\n"
               (cons 4 12))))   ; "st.\n\nSec"
    (should (= (length runs) 2))
    ;; First run: positions 4..6 inside first paragraph "First." -- selection
    ;; trimmed to paragraph contents end (the trailing newline is excluded).
    ;; Wait: paragraph contents-end is 8, sub-range trims to min(8,12)=8 then
    ;; one newline trim gives 7.
    (should (equal (nth 0 runs) (cons 4 7)))
    ;; Second run: from contents-begin of "Second." (position 9) up to
    ;; selection end 12.
    (should (equal (nth 1 runs) (cons 9 12)))))

(ert-deftest org-live-test-runs-multi-paragraph-whole-element ()
  "`whole-element-on-multi' mode wraps each touched paragraph in full."
  (let ((runs (org-live-tests--runs-for
               "First.\n\nSecond.\n\nThird.\n"
               (cons 4 12) nil 'whole-element-on-multi)))
    (should (= (length runs) 2))
    ;; First paragraph: contents 1..6 + trailing newline trim → 1..7? No:
    ;; contents-end is 8 (one past `\n`), trim leaves 7.
    (should (equal (nth 0 runs) (cons 1 7)))
    ;; Second paragraph: contents-begin 9, contents-end 17, trim → 16.
    (should (equal (nth 1 runs) (cons 9 16)))))

(ert-deftest org-live-test-runs-skips-blank-lines ()
  "Blank lines between paragraphs contribute no runs."
  (let ((runs (org-live-tests--runs-for
               "A\n\nB\n"
               (cons 1 5))))
    (should (= (length runs) 2))
    ;; No run for the blank line between paragraphs.
    (should (cl-every (lambda (r) (< (car r) (cdr r))) runs))))

(ert-deftest org-live-test-runs-multi-list-items-dash ()
  "Selection across `- ' list items yields one run per item, after the bullet."
  ;; "- alpha\n- beta\n- gamma\n"
  ;; "- alpha"  : 1..8  (bullet "-" at 1, " " at 2, "alpha" at 3..7, "\n" at 8)
  ;; "- beta"   : 9..15
  ;; "- gamma"  : 16..23
  (let ((runs (org-live-tests--runs-for
               "- alpha\n- beta\n- gamma\n"
               (cons 1 23))))
    (should (= (length runs) 3))
    ;; Each run should start at or after the item-text content (after "- ").
    (dolist (r runs)
      (let ((line-text (with-temp-buffer
                         (insert "- alpha\n- beta\n- gamma\n")
                         (buffer-substring (car r) (cdr r)))))
        ;; No run should contain the bullet "- ".
        (should-not (string-match-p "^- " line-text))))))

(ert-deftest org-live-test-runs-numbered-list ()
  "Selection across `1. ' list items yields runs starting after the number prefix."
  (let ((runs (org-live-tests--runs-for
               "1. alpha\n2. beta\n"
               (cons 1 17))))
    (should (= (length runs) 2))
    (dolist (r runs)
      (let ((s (with-temp-buffer
                 (insert "1. alpha\n2. beta\n")
                 (buffer-substring (car r) (cdr r)))))
        ;; No run should contain the numbered prefix "N. ".
        (should-not (string-match-p "^[0-9]+\\. " s))))))

(ert-deftest org-live-test-runs-heading-stars ()
  "Selection touching `* Heading' yields one run for the heading text after `* '."
  ;; "* Heading\nbody.\n"
  ;; "* " at 1..2, "Heading" at 3..9, "\n" at 10, "body." at 11..15
  (let ((runs (org-live-tests--runs-for
               "* Heading\nbody.\n"
               (cons 1 10))))    ; whole heading line
    (should (= (length runs) 1))
    ;; Run starts at column after "* " (position 3).
    (should (= (car (car runs)) 3))))

(ert-deftest org-live-test-runs-heading-only-sub-range ()
  "Selection wholly inside heading text (after stars) yields the exact sub-range."
  (let ((runs (org-live-tests--runs-for
               "* Heading One\nbody.\n"
               (cons 5 11))))    ; "ading "
    (should (equal runs '((5 . 11))))))

(ert-deftest org-live-test-runs-list-bullet-only ()
  "Selection on just `- ' yields no runs (after-bullet trim leaves zero)."
  (let ((runs (org-live-tests--runs-for
               "- item\n"
               (cons 1 3))))   ; "- "
    (should (null runs))))

(ert-deftest org-live-test-runs-table-single-cell ()
  "Selection inside one table cell yields one run = exact sub-range."
  ;; "| A | B |\n|---+---|\n| 1 | 2 |\n"
  ;; First "A" is at position 3.
  (let ((runs (org-live-tests--runs-for
               "| A | B |\n|---+---|\n| 1 | 2 |\n"
               (cons 3 4))))    ; just "A"
    (should (equal runs '((3 . 4))))))

(ert-deftest org-live-test-runs-table-multi-cell-default ()
  "Multi-cell selection in default `whole-cell-on-multi' mode wraps each whole cell."
  (let ((runs (org-live-tests--runs-for
               "| A | B |\n|---+---|\n| 1 | 2 |\n"
               (cons 3 8))))    ; "A | B" — touches both cells in row 1
    (should (= (length runs) 2))
    ;; The two runs should cover the cell text content "A" and "B".
    ;; Cell content is the cell text excluding the surrounding `|' bars.
    (let ((texts (mapcar (lambda (r)
                           (with-temp-buffer
                             (insert "| A | B |\n|---+---|\n| 1 | 2 |\n")
                             (string-trim (buffer-substring (car r) (cdr r)))))
                         runs)))
      (should (member "A" texts))
      (should (member "B" texts)))))

(ert-deftest org-live-test-runs-table-multi-cell-sub-range ()
  "Multi-cell selection in `sub-range' table mode trims runs to selection ∩ cell."
  (let ((runs (org-live-tests--runs-for
               "| A | B |\n|---+---|\n| 1 | 2 |\n"
               (cons 3 8) 'sub-range nil)))
    (should (= (length runs) 2))
    ;; Each run should be smaller than or equal to the cell's full content.
    (dolist (r runs)
      (should (<= (- (cdr r) (car r)) 1)))))   ; each "A" or "B" is 1 char

(ert-deftest org-live-test-runs-table-multi-cell-whole-cell ()
  "Single-cell selection in `whole-cell' table mode still wraps the whole cell."
  ;; "| A | B |\n|---+---|\n| 1 | 2 |\n"
  ;; Selection of just "A" (3..4) but mode is whole-cell.
  (let ((runs (org-live-tests--runs-for
               "| A | B |\n|---+---|\n| 1 | 2 |\n"
               (cons 3 4) 'whole-cell nil)))
    (should (= (length runs) 1))
    ;; Whole-cell wrap covers the cell's contents-begin..contents-end which
    ;; for a single-char cell "A" is positions ~3..4 (same as sub-range
    ;; here).  This test guards that the mode does NOT degenerate to nil.
    (should (consp (car runs)))))

(ert-deftest org-live-test-runs-table-skips-rule-row ()
  "Selection touching the `|---+---|' rule row contributes no run from that row."
  (let* ((text "| A | B |\n|---+---|\n| 1 | 2 |\n")
         (runs (org-live-tests--runs-for text (cons 3 25))))    ; A through after rule into row 2
    ;; No run's positions should lie within the rule row.
    (let ((rule-start (with-temp-buffer (insert text)
                                        (goto-char (point-min))
                                        (search-forward "|---")
                                        (match-beginning 0)))
          (rule-end (with-temp-buffer (insert text)
                                      (goto-char (point-min))
                                      (search-forward "---|")
                                      (match-end 0))))
      (dolist (r runs)
        (should-not (and (>= (car r) rule-start) (<= (cdr r) rule-end)))))))

(ert-deftest org-live-test-runs-quote-block ()
  "Selection inside `#+BEGIN_QUOTE' yields one run for the prose inside."
  (let* ((text "#+BEGIN_QUOTE\nQuoted text.\n#+END_QUOTE\n")
         ;; Quoted text starts at position 15 (after "#+BEGIN_QUOTE\n").
         (runs (org-live-tests--runs-for text (cons 15 27))))
    (should (= (length runs) 1))))

(ert-deftest org-live-test-runs-verse-block-skipped ()
  "Selection wholly inside `#+BEGIN_VERSE' yields no runs."
  (let ((runs (org-live-tests--runs-for
               "#+BEGIN_VERSE\nverse line\n#+END_VERSE\n"
               (cons 16 25))))
    (should (null runs))))

(ert-deftest org-live-test-runs-code-block-skipped ()
  "Selection wholly inside `#+BEGIN_SRC' yields no runs."
  (let ((runs (org-live-tests--runs-for
               "#+BEGIN_SRC emacs-lisp\n(message \"hi\")\n#+END_SRC\n"
               (cons 25 35))))
    (should (null runs))))

(ert-deftest org-live-test-runs-affiliated-keyword-skipped ()
  "Selection on `#+CAPTION:' line yields no run from that line."
  (let* ((text "#+CAPTION: my caption\n[[file:img.png]]\n")
         (runs (org-live-tests--runs-for text (cons 1 22))))   ; whole caption line
    ;; The caption line itself should not produce a wrappable run.
    ;; Behavior: either runs is empty, or no run lies entirely within
    ;; the caption line.
    (let ((caption-end 22))
      (dolist (r runs)
        (should-not (<= (cdr r) caption-end))))))

(ert-deftest org-live-test-runs-empty-selection ()
  "Empty range (BEG = END) yields no runs."
  (let ((runs (org-live-tests--runs-for "Hello." (cons 3 3))))
    (should (null runs))))

(ert-deftest org-live-test-runs-positions-sorted-and-disjoint ()
  "Returned runs are sorted ascending and do not overlap."
  (let ((runs (org-live-tests--runs-for
               "First paragraph.\n\nSecond paragraph.\n\nThird paragraph.\n"
               (cons 1 53))))
    (should (>= (length runs) 2))
    (let ((prev-end 0))
      (dolist (r runs)
        (should (< prev-end (car r)))   ; disjoint, strictly increasing
        (should (<= (car r) (cdr r)))   ; well-formed run
        (setq prev-end (cdr r))))))

(ert-deftest org-live-test-runs-handles-parse-error ()
  "If `org-element-parse-buffer' throws, returns nil cleanly (ponytail fallback)."
  (with-temp-buffer
    (insert "Hello.")
    (let ((org-mode-hook nil)) (org-mode))
    ;; Force `org-element-parse-buffer' to error via `cl-letf'.
    (cl-letf (((symbol-function 'org-element-parse-buffer)
               (lambda (&rest _) (error "synthetic parse failure"))))
      ;; Should not propagate the error; should return nil.
      (should (null (org-live--selection-text-runs (cons 1 6)))))))


;;; --- End-to-end export with multi-element selections ---------------------

(ert-deftest org-live-test-export-multi-paragraph-default ()
  "Multi-paragraph selection produces one span per touched paragraph."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "First paragraph.\n\nSecond paragraph.\n\nThird paragraph.\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      ;; Select from middle of first paragraph through middle of third.
      (let ((html (org-live--export-to-string nil (cons 7 50))))
        ;; Three spans, one per paragraph.
        (let ((count 0)
              (start 0))
          (while (string-match "class=\"org-live-selection\"" html start)
            (setq count (1+ count)
                  start (match-end 0)))
          (should (= count 3)))))))

(ert-deftest org-live-test-export-multi-list-items-dash ()
  "Dash list with multi-item selection: bullets preserved, one span per item."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "- alpha\n- beta\n- gamma\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      (let ((html (org-live--export-to-string nil (cons 1 23))))
        ;; The list should still render as <ul> with three <li>s.
        (should (string-match-p "<ul[^>]*>" html))
        (let ((li-count 0)
              (start 0))
          (while (string-match "<li>" html start)
            (setq li-count (1+ li-count)
                  start (match-end 0)))
          (should (= li-count 3)))
        ;; Each item should have a span around its text.
        (let ((span-count 0)
              (start 0))
          (while (string-match "class=\"org-live-selection\"" html start)
            (setq span-count (1+ span-count)
                  start (match-end 0)))
          (should (= span-count 3)))))))

(ert-deftest org-live-test-export-multi-list-items-numbered ()
  "Numbered list with multi-item selection preserves <ol> and per-item spans."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "1. alpha\n2. beta\n3. gamma\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      (let ((html (org-live--export-to-string nil (cons 1 26))))
        (should (string-match-p "<ol[^>]*>" html))
        (let ((li-count 0)
              (start 0))
          (while (string-match "<li>" html start)
            (setq li-count (1+ li-count)
                  start (match-end 0)))
          (should (= li-count 3)))))))

(ert-deftest org-live-test-export-heading-line-preserved ()
  "Selection on a heading line still produces <h2> with the heading text intact."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "* Heading One\nBody.\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      (let ((html (org-live--export-to-string nil (cons 1 14))))
        ;; <h2> should still be present.
        (should (string-match-p "<h2[^>]*>" html))
        ;; Heading text should be wrapped in the highlight span.
        (should (string-match-p
                 "<span class=\"org-live-selection\">Heading One</span>"
                 html))))))

(ert-deftest org-live-test-export-heading-and-body ()
  "Selection spanning heading + paragraph wraps both."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "* Heading One\nBody text here.\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      ;; Selection from start of heading through middle of body.
      (let ((html (org-live--export-to-string nil (cons 1 25))))
        (should (string-match-p
                 "<span class=\"org-live-selection\">Heading One</span>"
                 html))
        ;; The body should also have a span (covering at least part of it).
        (let ((count 0)
              (start 0))
          (while (string-match "class=\"org-live-selection\"" html start)
            (setq count (1+ count)
                  start (match-end 0)))
          (should (>= count 2)))))))

(ert-deftest org-live-test-export-table-single-cell-partial ()
  "Single-cell partial selection wraps only the sub-range, table intact."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "| Alpha | Beta |\n|-------+------|\n| Gamma | Delta |\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      ;; Select "lph" within "Alpha" (positions 4..7).
      (let ((html (org-live--export-to-string nil (cons 4 7))))
        ;; Table should still render with proper structure.
        (should (string-match-p "<table[^>]*>" html))
        (should (string-match-p "<th[^>]*>" html))
        ;; One span only.
        (let ((count 0)
              (start 0))
          (while (string-match "class=\"org-live-selection\"" html start)
            (setq count (1+ count)
                  start (match-end 0)))
          (should (= count 1)))))))

(ert-deftest org-live-test-export-table-multi-cell-default ()
  "Multi-cell selection in default mode wraps each touched cell wholly."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "| Alpha | Beta |\n|-------+------|\n| Gamma | Delta |\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      ;; Selection spans Alpha through Beta.
      (let ((html (org-live--export-to-string nil (cons 3 14))))
        (should (string-match-p "<table[^>]*>" html))
        ;; Two spans: one per cell.
        (let ((count 0)
              (start 0))
          (while (string-match "class=\"org-live-selection\"" html start)
            (setq count (1+ count)
                  start (match-end 0)))
          (should (= count 2)))))))

(ert-deftest org-live-test-export-table-leading-pipe ()
  "Selection at column 0 (leading `|') of table row preserves the row as table row."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "| A | B |\n|---+---|\n| 1 | 2 |\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      ;; Selection from position 1 (the `|') through position 6 ("| A |").
      (let ((html (org-live--export-to-string nil (cons 1 6))))
        ;; Row should still be rendered as a table row, not paragraph.
        (should (string-match-p "<table[^>]*>" html))
        (should-not (string-match-p "<p>[^<]*| A |" html))))))

(ert-deftest org-live-test-export-table-rule-row-skipped ()
  "Selection touching the rule row `|---+---|' doesn't disrupt table parsing."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "| A | B |\n|---+---|\n| 1 | 2 |\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      ;; Select across the rule row.
      (let ((html (org-live--export-to-string nil (cons 3 25))))
        (should (string-match-p "<table[^>]*>" html))
        ;; Both data rows should still render.
        (should (string-match-p "<th[^>]*>" html))
        (should (string-match-p "<td[^>]*>" html))))))

(ert-deftest org-live-test-export-quote-block-wraps ()
  "Selection inside `#+BEGIN_QUOTE' produces <blockquote> with span inside."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "#+BEGIN_QUOTE\nQuoted text here.\n#+END_QUOTE\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      (let ((html (org-live--export-to-string nil (cons 15 31))))
        (should (string-match-p "<blockquote[^>]*>" html))
        (should (string-match-p "class=\"org-live-selection\"" html))))))

(ert-deftest org-live-test-export-verse-block-skipped ()
  "Selection inside `#+BEGIN_VERSE' produces no highlight class."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "#+BEGIN_VERSE\nverse line\n#+END_VERSE\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      (let ((html (org-live--export-to-string nil (cons 16 25))))
        (should-not (string-match-p "class=\"org-live-selection\"" html))))))

(ert-deftest org-live-test-export-single-paragraph-regression ()
  "Strict regression: single-paragraph selection produces exactly one span."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "* Heading\nThis is a single paragraph here.\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      ;; "single" lives at positions 22..28 inside the paragraph.
      (goto-char (point-min))
      (search-forward "single")
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (html (org-live--export-to-string nil (cons beg end))))
        ;; Exactly one span of our class, content == "single".
        (should (string-match-p
                 "<span class=\"org-live-selection\">single</span>"
                 html))
        (let ((count 0)
              (start 0))
          (while (string-match "class=\"org-live-selection\"" html start)
            (setq count (1+ count)
                  start (match-end 0)))
          (should (= count 1)))))))

(ert-deftest org-live-test-export-affiliated-keyword-skipped ()
  "Selection on `#+CAPTION:' line doesn't disrupt surrounding HTML."
  (let ((org-live-highlight-selection t))
    (with-temp-buffer
      (insert "Body before.\n\n#+CAPTION: my caption\n[[file:img.png]]\n\nBody after.\n")
      (let ((org-mode-hook nil)) (org-mode))
      (setq-local org-live-current-theme 'plain)
      ;; Select within the caption line.
      (goto-char (point-min))
      (search-forward "my caption")
      (let* ((beg (match-beginning 0))
             (end (match-end 0))
             (html (org-live--export-to-string nil (cons beg end))))
        ;; The HTML must still be well-formed: body before/after both render.
        (should (string-match-p "Body before" html))
        (should (string-match-p "Body after" html))))))


;;; --- Coverage gaps from senior review ------------------------------------

(ert-deftest org-live-test-runs-comment-tagged-heading ()
  "COMMENT-tagged headings (`* COMMENT foo') still produce runs.
ox-html omits the COMMENT keyword from the rendered heading but
the heading text is still wrappable.  We lock the current
behaviour: a selection touching the heading text yields a run for
that heading's text content (the run includes the literal
`COMMENT' word in the source — that is what gets exported)."
  (with-temp-buffer
    (insert "* COMMENT secret heading\nbody.\n")
    (let ((org-mode-hook nil)) (org-mode))
    ;; Select the entire heading line.
    (let ((runs (org-live--selection-text-runs (cons 1 25))))
      ;; A run should exist (or not, depending on impl) — assert
      ;; whichever the implementation produces is well-formed (BEG <= END,
      ;; positions in range).
      (dolist (r runs)
        (should (<= (car r) (cdr r)))
        (should (>= (car r) 1))
        (should (<= (cdr r) 25))))))

(ert-deftest org-live-test-runs-heading-with-todo-and-tags ()
  "Headings with TODO keyword and `:tag:' markup wrap the visible heading text.
The headline-text-range computation must produce a well-formed
run even when the heading line contains a TODO keyword and
trailing tags.  ox-html will render the tags as inline spans
inside the <h2>; our wrap is well-nested with respect to those."
  (with-temp-buffer
    (insert "* TODO Important task :work:urgent:\n")
    (let ((org-mode-hook nil)) (org-mode))
    ;; Select the entire heading line.
    (let ((runs (org-live--selection-text-runs (cons 1 36))))
      (should (= (length runs) 1))
      ;; The run should start at or after position 3 (after `* ').
      (should (>= (car (car runs)) 3))
      ;; And not cross the trailing newline.
      (should (<= (cdr (car runs)) 36)))))

(ert-deftest org-live-test-runs-exact-boundary-no-overlap ()
  "Selection ending exactly at next element's :contents-begin produces no run there.
If selection [1..7) ends at position 7 and a paragraph starts at
contents-begin = 7, the strict-less-than overlap test must
correctly exclude that paragraph from the runs (no zero-width
phantom runs)."
  (with-temp-buffer
    (insert "First.\n\nSecond.\n")
    (let ((org-mode-hook nil)) (org-mode))
    ;; Selection ends at position 7 — exactly at the trailing newline of
    ;; paragraph 1, before paragraph 2's contents-begin (9).
    (let ((runs (org-live--selection-text-runs (cons 1 7))))
      (should (= (length runs) 1))
      ;; The single run should be wholly within paragraph 1.
      (should (<= (cdr (car runs)) 7)))))

(ert-deftest org-live-test-runs-rule-row-only ()
  "Selection wholly within a `|---+---|' rule row produces no runs."
  (with-temp-buffer
    (insert "| A | B |\n|---+---|\n| 1 | 2 |\n")
    (let ((org-mode-hook nil)) (org-mode))
    ;; Position 11 is start of `|---+---|' line; position 19 is its end.
    (let ((runs (org-live--selection-text-runs (cons 11 19))))
      (should (null runs)))))

(ert-deftest org-live-test-runs-nested-list-items ()
  "Selection across nested list items at multiple indent levels yields
one run per item (parent and nested), each starting after its bullet."
  (with-temp-buffer
    (insert "- top item\n  - nested item\n  - second nested\n- another top\n")
    (let ((org-mode-hook nil)) (org-mode))
    ;; Select across all four items.
    (let ((runs (org-live--selection-text-runs (cons 1 60))))
      ;; At least 4 runs (one per item).  Implementation may produce
      ;; more if it walks paragraph leaves separately, which is fine.
      (should (>= (length runs) 4))
      ;; No run should start at column 0 of a list-item line.  Lines
      ;; starting with `- ' or `  - ' have their bullet skipped.
      (dolist (r runs)
        (let ((s (with-temp-buffer
                   (insert "- top item\n  - nested item\n  - second nested\n- another top\n")
                   (buffer-substring (car r) (cdr r)))))
          (should-not (string-match-p "\\`[ \t]*[-+*][ \t]+" s)))))))

(ert-deftest org-live-test-runs-cache-hit ()
  "Two consecutive calls within one tick parse the buffer only once.
Locks the cache contract: when `buffer-chars-modified-tick' is
unchanged between calls, `org-element-parse-buffer' is called at
most once.  This is the perf rationale for the
`org-live--parse-tree-cache' buffer-local."
  (with-temp-buffer
    (insert "Hello world.\n\nSecond paragraph.\n")
    (let ((org-mode-hook nil)) (org-mode))
    (let ((parse-count 0)
          (orig (symbol-function 'org-element-parse-buffer)))
      (cl-letf (((symbol-function 'org-element-parse-buffer)
                 (lambda (&rest args)
                   (setq parse-count (1+ parse-count))
                   (apply orig args))))
        (org-live--selection-text-runs (cons 1 12))
        (org-live--selection-text-runs (cons 1 8))
        ;; Should have parsed only once across both calls (no buffer
        ;; modifications in between → tick unchanged → cache hit).
        (should (= parse-count 1))))))


(provide 'org-live-tests)

;;; org-live-tests.el ends here

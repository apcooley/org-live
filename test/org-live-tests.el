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


(provide 'org-live-tests)

;;; org-live-tests.el ends here

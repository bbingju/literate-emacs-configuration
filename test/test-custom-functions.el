;;; test-custom-functions.el --- ERT tests for custom utility functions -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Tests for custom functions and macros defined in README.org.
;; These are pure or near-pure functions that can be tested without
;; a graphical display or network access.

;;; Code:

(require 'test-helper)

;; ---------- Define functions under test ----------
;; Evaluated out of README.org so the tests run without loading the full config.

(defvar my/dropbox-path nil)

(dolist (name '(when-linux when-windows when-mac my/shell-quote unfill-region
                my/dropbox-expand my/org-expand))
  (test-readme-eval-defun name))

;; ============================================================
;; Tests: my/shell-quote
;; ============================================================

(ert-deftest test-custom/shell-quote-simple ()
  "Simple string is wrapped in single quotes."
  (should (equal (my/shell-quote "hello") "'hello'")))

(ert-deftest test-custom/shell-quote-empty ()
  "Empty string produces empty single-quoted string."
  (should (equal (my/shell-quote "") "''")))

(ert-deftest test-custom/shell-quote-with-spaces ()
  "Spaces are preserved inside quotes."
  (should (equal (my/shell-quote "hello world") "'hello world'")))

(ert-deftest test-custom/shell-quote-with-single-quote ()
  "Embedded single quote is properly escaped."
  (should (equal (my/shell-quote "it's") "'it'\"'\"'s'")))

(ert-deftest test-custom/shell-quote-multiple-single-quotes ()
  "Multiple single quotes are each escaped."
  (let ((result (my/shell-quote "a'b'c")))
    (should (equal result "'a'\"'\"'b'\"'\"'c'"))))

(ert-deftest test-custom/shell-quote-double-quotes-unchanged ()
  "Double quotes need no escaping in single-quoted context."
  (should (equal (my/shell-quote "say \"hi\"") "'say \"hi\"'")))

(ert-deftest test-custom/shell-quote-special-chars ()
  "Shell special characters are safely quoted."
  (should (equal (my/shell-quote "$(rm -rf /)") "'$(rm -rf /)'")))

;; ============================================================
;; Tests: unfill-region
;; ============================================================

(ert-deftest test-custom/unfill-region-joins-lines ()
  "Multi-line paragraph is joined into one line."
  (with-temp-buffer
    (insert "This is a long sentence\nthat spans multiple\nlines.")
    (unfill-region (point-min) (point-max))
    (should (equal (buffer-string)
                   "This is a long sentence that spans multiple lines."))))

(ert-deftest test-custom/unfill-region-preserves-paragraphs ()
  "Separate paragraphs remain separate after unfilling."
  (with-temp-buffer
    (insert "First paragraph\nstill first.\n\nSecond paragraph\nstill second.")
    (unfill-region (point-min) (point-max))
    (let ((content (buffer-string)))
      (should (string-match-p "First paragraph still first\\." content))
      (should (string-match-p "Second paragraph still second\\." content))
      ;; Blank line between paragraphs is preserved
      (should (string-match-p "\n\n" content)))))

(ert-deftest test-custom/unfill-region-empty ()
  "Empty region produces no error."
  (with-temp-buffer
    (unfill-region (point-min) (point-max))
    (should (equal (buffer-string) ""))))

;; ============================================================
;; Tests: platform macros (runtime behavior)
;; ============================================================

(ert-deftest test-custom/when-linux-expands-correctly ()
  "when-linux macro expands to check gnu/linux."
  (let ((expanded (macroexpand-1 '(when-linux (foo) (bar)))))
    (should (equal expanded
                   '(when (eq system-type 'gnu/linux) (foo) (bar))))))

(ert-deftest test-custom/when-windows-expands-correctly ()
  "when-windows macro expands to check windows-nt."
  (let ((expanded (macroexpand-1 '(when-windows (foo)))))
    (should (equal expanded
                   '(when (eq system-type 'windows-nt) (foo))))))

(ert-deftest test-custom/when-mac-expands-correctly ()
  "when-mac macro expands to check darwin."
  (let ((expanded (macroexpand-1 '(when-mac (foo)))))
    (should (equal expanded
                   '(when (eq system-type 'darwin) (foo))))))

(ert-deftest test-custom/when-linux-executes-on-linux ()
  "when-linux body runs when system-type is gnu/linux."
  (let ((system-type 'gnu/linux))
    (should (equal (eval '(when-linux 42) t) 42))))

(ert-deftest test-custom/when-linux-skips-on-other ()
  "when-linux body does NOT run on non-linux systems."
  (let ((system-type 'windows-nt))
    (should-not (eval '(when-linux 42) t))))

(ert-deftest test-custom/when-windows-executes-on-windows ()
  "when-windows body runs when system-type is windows-nt."
  (let ((system-type 'windows-nt))
    (should (equal (eval '(when-windows 42) t) 42))))

(ert-deftest test-custom/when-mac-executes-on-mac ()
  "when-mac body runs when system-type is darwin."
  (let ((system-type 'darwin))
    (should (equal (eval '(when-mac 42) t) 42))))

;; ============================================================
;; Tests: my/dropbox-expand
;; ============================================================

(ert-deftest test-custom/dropbox-expand-relative ()
  "Relative path is expanded under dropbox directory."
  (let ((my/dropbox-path "/home/user/Dropbox"))
    (should (equal (my/dropbox-expand "notes")
                   "/home/user/Dropbox/notes"))))

(ert-deftest test-custom/dropbox-expand-nested ()
  "Nested relative path is expanded correctly."
  (let ((my/dropbox-path "/home/user/Dropbox"))
    (should (equal (my/dropbox-expand "a/b/c.txt")
                   "/home/user/Dropbox/a/b/c.txt"))))

(ert-deftest test-custom/dropbox-expand-absolute-unchanged ()
  "Absolute path overrides the base directory."
  (let ((my/dropbox-path "/home/user/Dropbox"))
    (should (equal (my/dropbox-expand "/tmp/file.txt")
                   "/tmp/file.txt"))))

;; ============================================================
;; Tests: my/org-expand
;; ============================================================

(ert-deftest test-custom/org-expand-relative ()
  "Relative path is expanded under org-directory."
  (let ((org-directory "/home/user/org"))
    (should (equal (my/org-expand "inbox.org")
                   "/home/user/org/inbox.org"))))

(ert-deftest test-custom/org-expand-nested ()
  "Nested path is expanded correctly."
  (let ((org-directory "/home/user/org"))
    (should (equal (my/org-expand "archive/2024.org")
                   "/home/user/org/archive/2024.org"))))

(ert-deftest test-custom/org-expand-absolute-unchanged ()
  "Absolute path overrides org-directory."
  (let ((org-directory "/home/user/org"))
    (should (equal (my/org-expand "/tmp/notes.org")
                   "/tmp/notes.org"))))

(provide 'test-custom-functions)
;;; test-custom-functions.el ends here

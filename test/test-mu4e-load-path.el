;;; test-mu4e-load-path.el --- ERT tests for my/find-mu4e-load-path -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Tests for the mu4e load-path auto-detection function.
;; Uses cl-letf to mock executable-find and file-expand-wildcards.

;;; Code:

(require 'test-helper)
(require 'cl-lib)

;; ---------- Define function under test ----------
;; Evaluated out of README.org.

(test-readme-eval-defun 'my/find-mu4e-load-path)

;; ============================================================
;; Tests: my/find-mu4e-load-path
;; ============================================================

(ert-deftest test-mu4e/load-path-mu-not-installed ()
  "Return nil when mu binary is not found."
  (cl-letf (((symbol-function 'executable-find)
             (lambda (_cmd) nil)))
    (should-not (my/find-mu4e-load-path))))

(ert-deftest test-mu4e/load-path-mu4e-dir-found ()
  "Return mu4e path when mu is installed and mu4e directory exists."
  (cl-letf (((symbol-function 'executable-find)
             (lambda (_cmd) "/usr/bin/mu"))
            ((symbol-function 'file-expand-wildcards)
             (lambda (_pattern)
               '("/usr/share/emacs/site-lisp/elpa-src/mu4e-1.12.0"))))
    (should (equal (my/find-mu4e-load-path)
                   "/usr/share/emacs/site-lisp/elpa-src/mu4e-1.12.0"))))

(ert-deftest test-mu4e/load-path-mu4e-dir-not-found ()
  "Return nil when mu is installed but mu4e elisp directory is missing."
  (cl-letf (((symbol-function 'executable-find)
             (lambda (_cmd) "/usr/local/bin/mu"))
            ((symbol-function 'file-expand-wildcards)
             (lambda (_pattern) nil)))
    (should-not (my/find-mu4e-load-path))))

(provide 'test-mu4e-load-path)
;;; test-mu4e-load-path.el ends here

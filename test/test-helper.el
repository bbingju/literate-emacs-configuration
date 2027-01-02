;;; test-helper.el --- Common test setup -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Shared setup for all ERT test files.
;; Provides path variables and common requires.

;;; Code:

(require 'ert)
(require 'org)
(require 'org-element)

(defvar test-readme-file
  (expand-file-name "README.org"
                    (file-name-directory
                     (directory-file-name
                      (file-name-directory
                       (or load-file-name buffer-file-name default-directory)))))
  "Path to README.org (one level up from test/).")

(defvar test-project-root
  (file-name-directory test-readme-file)
  "Project root directory.")

(defun test-readme-eval-defun (name)
  "Find and evaluate the defun, defmacro or defconst named NAME in README.org."
  (catch 'found
    (with-temp-buffer
      (insert-file-contents test-readme-file)
      (org-mode)
      (org-element-map (org-element-parse-buffer) 'src-block
        (lambda (block)
          (when (member (org-element-property :language block)
                        '("emacs-lisp" "elisp"))
            (with-temp-buffer
              (insert (org-element-property :value block))
              (goto-char (point-min))
              (condition-case nil
                  (while t
                    (let ((form (read (current-buffer))))
                      (when (and (consp form)
                                 (memq (car form) '(defun defmacro defconst))
                                 (eq (cadr form) name))
                        (eval form t)
                        (throw 'found t))))
                (end-of-file nil)))))))
    (ert-fail (format "Cannot find definition %S in README.org" name))))

(provide 'test-helper)
;;; test-helper.el ends here

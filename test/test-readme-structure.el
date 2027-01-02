;;; test-readme-structure.el --- ERT tests for README.org structure -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Tests that README.org is well-formed and its elisp code blocks are
;; syntactically valid.  Does NOT evaluate the blocks (which would
;; require network access and a graphical display), only checks
;; structure and syntax.

;;; Code:

(require 'test-helper)

(defvar my/flutter-bin-dir nil)
(defvar ghostel-environment)
(defvar server-name)

(defun test-readme--walk-form (form predicate)
  "Throw `found' with the first cons in FORM that satisfies PREDICATE."
  (when (consp form)
    (when (funcall predicate form)
      (throw 'found form))
    (while (consp form)
      (test-readme--walk-form (car form) predicate)
      (setq form (cdr form)))))

(defun test-readme-find-form (predicate)
  "Return the first form in README.org's elisp blocks satisfying PREDICATE.
Nested forms are searched too.  Return nil when nothing matches."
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
                    (test-readme--walk-form (read (current-buffer)) predicate))
                (end-of-file nil)))))))
    nil))

(ert-deftest test-readme/file-exists ()
  "README.org exists."
  (should (file-exists-p test-readme-file)))

(ert-deftest test-readme/org-parses ()
  "README.org parses as valid org-mode."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (org-mode)
    (let ((tree (org-element-parse-buffer)))
      (should tree)
      (should (> (length (org-element-contents tree)) 0)))))

(ert-deftest test-readme/has-expected-headings ()
  "README.org contains expected top-level headings."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (org-mode)
    (let ((headings '()))
      (org-element-map (org-element-parse-buffer) 'headline
        (lambda (hl)
          (when (= 1 (org-element-property :level hl))
            (push (org-element-property :raw-value hl) headings))))
      (setq headings (nreverse headings))
      (dolist (expected '("First of All" "Appearance" "Org Mode" "Programming" "Tools"))
        (should (member expected headings))))))

(ert-deftest test-readme/source-blocks-exist ()
  "README.org has a reasonable number of elisp source blocks."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (org-mode)
    (let ((blocks '()))
      (org-element-map (org-element-parse-buffer) 'src-block
        (lambda (blk)
          (when (member (org-element-property :language blk)
                        '("emacs-lisp" "elisp"))
            (push blk blocks))))
      (should (> (length blocks) 0))
      (should (> (length blocks) 30)))))

(ert-deftest test-readme/source-blocks-syntax ()
  "Every elisp source block is syntactically valid."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (org-mode)
    (org-element-map (org-element-parse-buffer) 'src-block
      (lambda (blk)
        (let ((lang (org-element-property :language blk))
              (value (org-element-property :value blk))
              (line (org-element-property :begin blk)))
          (when (member lang '("emacs-lisp" "elisp"))
            ;; Skip blocks under COMMENT headings
            (let ((parent (org-element-property :parent blk))
                  (in-comment nil))
              (while parent
                (when (and (eq (org-element-type parent) 'headline)
                           (org-element-property :commentedp parent))
                  (setq in-comment t))
                (setq parent (org-element-property :parent parent)))
              (unless in-comment
                (condition-case err
                    (with-temp-buffer
                      (insert value)
                      (goto-char (point-min))
                      (while (not (eobp))
                        (read (current-buffer))
                        (skip-chars-forward " \t\n\r")))
                  (end-of-file nil)  ; trailing whitespace is OK
                  (error
                   (ert-fail (format "Syntax error in block at line %d: %s"
                                     line err))))))))))))

(ert-deftest test-readme/source-blocks-macroexpand ()
  "Macroexpand every active elisp block, including use-package declarations."
  (require 'use-package)
  (require 'macroexp)
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (org-mode)
    (org-element-map (org-element-parse-buffer) 'src-block
      (lambda (blk)
        (when (member (org-element-property :language blk)
                      '("emacs-lisp" "elisp"))
          (let ((parent (org-element-property :parent blk))
                (in-comment nil)
                (line (line-number-at-pos
                       (org-element-property :begin blk))))
            (while parent
              (when (and (eq (org-element-type parent) 'headline)
                         (org-element-property :commentedp parent))
                (setq in-comment t))
              (setq parent (org-element-property :parent parent)))
            (unless in-comment
              (with-temp-buffer
                (insert (org-element-property :value blk))
                (goto-char (point-min))
                (condition-case err
                    (while t
                      (macroexpand-all (read (current-buffer))))
                  (end-of-file nil)
                  (error
                   (ert-fail
                    (format "Macroexpansion failed near README.org:%d: %s"
                            line err))))))))))))

(ert-deftest test-readme/no-broken-use-package ()
  "use-package declarations have a valid package name."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (org-mode)
    (let ((count 0))
      (org-element-map (org-element-parse-buffer) 'src-block
        (lambda (blk)
          (let ((lang (org-element-property :language blk))
                (value (org-element-property :value blk))
                (line (org-element-property :begin blk)))
            (when (and (member lang '("emacs-lisp" "elisp"))
                       (string-match-p "(use-package " value))
              (setq count (1+ count))
              (should (string-match-p "(use-package [a-zA-Z]" value))))))
      (should (> count 0)))))

(ert-deftest test-readme/init-el-loads-readme ()
  "init.el properly references README.org."
  (let ((init-file (expand-file-name "init.el" test-project-root)))
    (should (file-exists-p init-file))
    (with-temp-buffer
      (insert-file-contents init-file)
      (let ((content (buffer-string)))
        (should (string-match-p "org-babel-load-file" content))
        (should (string-match-p "README.org" content))))))

(ert-deftest test-readme/init-defines-warning-options-before-updating-them ()
  "init.el defines warning options and inhibits startup warning queuing."
  (let ((init-file (expand-file-name "init.el" test-project-root)))
    (with-temp-buffer
      (insert-file-contents init-file)
      (let ((require-pos (progn
                           (goto-char (point-min))
                           (search-forward "(require 'warnings)" nil t)))
            (update-pos (progn
                          (goto-char (point-min))
                          (search-forward "(add-to-list 'warning-suppress-log-types"
                                          nil t)))
            (inhibit-pos (progn
                           (goto-char (point-min))
                           (search-forward "(let ((warning-inhibit-types"
                                           nil t)))
            (org-pos (progn
                       (goto-char (point-min))
                       (search-forward "(require 'org)" nil t))))
        (should require-pos)
        (should update-pos)
        (should inhibit-pos)
        (should org-pos)
        (should (< require-pos update-pos inhibit-pos org-pos))))))

(ert-deftest test-readme/startup-warning-inhibition-prevents-delay ()
  "The startup inhibition rule prevents lexical warnings from being queued."
  (require 'warnings)
  (let ((after-init-time nil)
        (noninteractive nil)
        (delayed-warnings-list nil)
        (warning-inhibit-types '((files missing-lexbind-cookie))))
    (display-warning
     '(files missing-lexbind-cookie "/tmp/third-party.el")
     "Suppression probe")
    (should-not delayed-warnings-list)))

(ert-deftest test-readme/custom-file-preserves-warning-suppression ()
  "README.org restores the general warning rule after loading Custom."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((load-pos (progn
                      (goto-char (point-min))
                      (search-forward "(load custom-file)" nil t)))
          (update-pos (progn
                        (goto-char (point-min))
                        (search-forward
                         "(add-to-list 'warning-suppress-log-types '(files missing-lexbind-cookie))"
                         nil t))))
      (should load-pos)
      (should update-pos)
      (should (< load-pos update-pos)))))

(ert-deftest test-readme/platform-macros ()
  "Platform macros are defined in source blocks."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((content (buffer-string)))
      (dolist (macro '("when-linux" "when-windows" "when-mac"))
        (should (string-match-p (format "(defmacro %s " macro) content))))))

(ert-deftest test-readme/custom-elisp-modules ()
  "Referenced elisp modules in lisp/ exist."
  (let ((lisp-dir (expand-file-name "lisp" test-project-root)))
    (should (file-directory-p lisp-dir))
    (dolist (module '("fontutil.el" "my-c-ts-mode.el"))
      (should (file-exists-p (expand-file-name module lisp-dir))))))

(ert-deftest test-readme/no-unclosed-blocks ()
  "All source blocks are properly closed (matched begin/end_src)."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((opens 0) (closes 0))
      (goto-char (point-min))
      (while (re-search-forward
              "^[ \t]*#\\+[Bb][Ee][Gg][Ii][Nn]_[Ss][Rr][Cc]" nil t)
        (setq opens (1+ opens)))
      (goto-char (point-min))
      (while (re-search-forward
              "^[ \t]*#\\+[Ee][Nn][Dd]_[Ss][Rr][Cc]" nil t)
        (setq closes (1+ closes)))
      (should (= opens closes)))))

(ert-deftest test-readme/lowercase-block-markers ()
  "All source block markers use lowercase (no #+BEGIN_SRC or #+END_SRC).
Blocks under COMMENT headings are excluded."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (org-mode)
    (org-element-map (org-element-parse-buffer) 'src-block
      (lambda (blk)
        (let ((parent (org-element-property :parent blk))
              (in-comment nil))
          (while parent
            (when (and (eq (org-element-type parent) 'headline)
                       (org-element-property :commentedp parent))
              (setq in-comment t))
            (setq parent (org-element-property :parent parent)))
          (unless in-comment
            (save-excursion
              (goto-char (org-element-property :begin blk))
              (let ((case-fold-search nil))
                (when (looking-at "^[ \t]*#\\+\\(BEGIN_SRC\\|END_SRC\\)")
                  (ert-fail
                   (format "Uppercase block marker at line %d: %s"
                           (line-number-at-pos) (match-string 0))))))))))))

(ert-deftest test-readme/no-duplicate-use-package ()
  "No package is declared via use-package more than once (outside COMMENT headings)."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (org-mode)
    (let ((packages '()))
      (org-element-map (org-element-parse-buffer) 'src-block
        (lambda (blk)
          (let ((lang (org-element-property :language blk))
                (value (org-element-property :value blk)))
            ;; Skip blocks under COMMENT headings
            (let ((parent (org-element-property :parent blk))
                  (in-comment nil))
              (while parent
                (when (and (eq (org-element-type parent) 'headline)
                           (org-element-property :commentedp parent))
                  (setq in-comment t))
                (setq parent (org-element-property :parent parent)))
              (unless in-comment
                (when (member lang '("emacs-lisp" "elisp"))
                  (with-temp-buffer
                    (insert value)
                    (goto-char (point-min))
                    (while (re-search-forward
                            "(use-package \\([a-zA-Z][a-zA-Z0-9_-]*\\)" nil t)
                      (push (match-string 1) packages)))))))))
      (let ((seen '()))
        (dolist (pkg packages)
          (when (member pkg seen)
            (ert-fail (format "Duplicate use-package declaration: %s" pkg)))
          (push pkg seen))))))

(ert-deftest test-readme/no-hardcoded-emacs-d-path ()
  "No elisp block contains hardcoded ~/.emacs.d/ path (use user-emacs-directory)."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (org-mode)
    (org-element-map (org-element-parse-buffer) 'src-block
      (lambda (blk)
        (let ((lang (org-element-property :language blk))
              (value (org-element-property :value blk))
              (line (org-element-property :begin blk)))
          ;; Skip blocks under COMMENT headings
          (let ((parent (org-element-property :parent blk))
                (in-comment nil))
            (while parent
              (when (and (eq (org-element-type parent) 'headline)
                         (org-element-property :commentedp parent))
                (setq in-comment t))
              (setq parent (org-element-property :parent parent)))
            (unless in-comment
              (when (and (member lang '("emacs-lisp" "elisp"))
                         (string-match-p "\"~/\\.emacs\\.d/" value))
                (ert-fail
                 (format "Hardcoded ~/.emacs.d/ path in block at line %d; use user-emacs-directory"
                         line))))))))))

(ert-deftest test-readme/redmine-agenda-uses-custom-file ()
  "Redmine agenda uses its custom file and hides completed planning items."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((content (buffer-string)))
      (should-not
       (string-match-p "(my/org-expand \"redmine\\.org\")" content))
      (should
       (string-match-p "(file-exists-p redmine-org-file)" content))
      (should
       (string-match-p "(list redmine-org-file)" content))
      (dolist (setting '("org-agenda-skip-deadline-if-done t"
                         "org-agenda-skip-scheduled-if-done t"
                         "org-agenda-skip-timestamp-if-done t"))
        (should (string-match-p setting content))))))

(ert-deftest test-readme/agenda-separates-work-and-personal-files ()
  "Work and personal agenda commands use separate file lists."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((content (buffer-string)))
      (dolist (expected
               '("my/org-work-agenda-files"
                 "my/org-personal-agenda-files"
                 "(my/org-expand \"personal-projects.org\")"
                 "(setq org-agenda-files (copy-sequence my/org-work-agenda-files))"
                 "(\"p\" \"Personal agenda\""
                 "(org-agenda-files my/org-personal-agenda-files)"))
        (should (string-match-p (regexp-quote expected) content))))))

(ert-deftest test-readme/remote-development-avoids-local-only-settings ()
  "Remote development does not inherit costly or local-only settings."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((content (buffer-string)))
      (dolist (expected
               '("auto-revert-check-vc-info nil"
                 "auto-revert-remote-files nil"
                 "global-auto-revert-non-file-buffers nil"
                 "diff-hl-disable-on-remote t"
                 "tramp-own-remote-path"
                 "my/eglot-jdtls-contact"
                 "my/eglot-dart-contact"
                 "my/eglot-rust-analyzer-contact"))
        (should (string-match-p (regexp-quote expected) content)))
      (should-not
       (string-match-p (regexp-quote "(setq auto-revert-interval 1") content))
      (should-not
       (string-match-p (regexp-quote "tramp-remote-shell-executable") content)))))

(ert-deftest test-readme/eglot-contacts-select-the-project-host ()
  "Eglot contacts use command names remotely and local paths locally."
  (dolist (function '(my/eglot-remote-project-p
                      my/eglot-jdtls-contact
                      my/eglot-dart-contact
                      my/eglot-rust-analyzer-contact))
    (test-readme-eval-defun function))
  (cl-letf (((symbol-function 'project-root) #'identity)
            ((symbol-function 'file-remote-p)
             (lambda (file &rest _args)
               (and (string-prefix-p "/ssh:" file) "/ssh:host:")))
            ((symbol-function 'my/find-jdtls-installation)
             (lambda () '("java" "-jar" "/local/jdtls.jar")))
            ((symbol-function 'executable-find)
             (lambda (&rest _args) "/local/bin/rust-analyzer")))
    (let ((remote "/ssh:host:/repo/")
          (local "/local/repo/")
          (my/flutter-bin-dir "/local/flutter/bin"))
      (should (equal (my/eglot-jdtls-contact nil remote) '("jdtls")))
      (should (equal (my/eglot-jdtls-contact nil local)
                     '("java" "-jar" "/local/jdtls.jar")))
      (should (equal (car (my/eglot-dart-contact nil remote)) "dart"))
      (should (equal (car (my/eglot-dart-contact nil local))
                     "/local/flutter/bin/dart"))
      (should (equal (car (my/eglot-rust-analyzer-contact nil remote))
                     "rust-analyzer"))
      (should (equal (car (my/eglot-rust-analyzer-contact nil local))
                     "/local/bin/rust-analyzer")))))

(ert-deftest test-readme/rust-format-hook-waits-for-eglot ()
  "Rust save formatting is installed by eglot-managed-mode-hook."
  (test-readme-eval-defun 'my/rust-eglot-managed-setup)
  (with-temp-buffer
    (setq major-mode 'rust-ts-mode)
    (my/rust-eglot-managed-setup)
    (should (memq #'my/rust-format-buffer-if-managed before-save-hook))))

(ert-deftest test-readme/compat-31-missing-installs-legacy-fallback ()
  "A missing compat-31 library leaves old Emacs time formatting usable."
  (dolist (function '(my/seconds-to-string-filter-legacy-args
                      my/ensure-compat-31))
    (test-readme-eval-defun function))
  (let (advice required)
    (cl-letf (((symbol-function 'require)
               (lambda (feature &optional _filename _noerror)
                 (push feature required)
                 (not (eq feature 'compat-31))))
              ((symbol-function 'seconds-to-string)
               (lambda (_delay) "legacy"))
              ((symbol-function 'advice-add)
               (lambda (symbol where function &rest _properties)
                 (setq advice (list symbol where function)))))
      (my/ensure-compat-31))
    (should (equal (nreverse required) '(compat-31 time-date)))
    (should (equal advice
                   '(seconds-to-string
                     :filter-args
                     my/seconds-to-string-filter-legacy-args)))
    (should (equal
             (funcall (nth 2 advice) '(1 expanded abbrev))
             '(1)))))

(ert-deftest test-readme/markdown-xwidget-previews-are-wired ()
  "README.org wires every preview entry point to its my-markdown helper."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((content (buffer-string)))
      (dolist (expected
               '("markdown-live-preview-window-function #'my/markdown-live-preview-window"
                 "(dolist (fn '(markdown-preview markdown-export-and-preview))"
                 "(advice-add fn :around #'my/markdown-xwidget-advice)"
                 "(advice-add 'markdown-preview--open-browser-preview\n                :around #'my/markdown-xwidget-live-advice)"
                 "(advice-add 'markdown-preview--read-preview-template\n                :around #'my/markdown-preview-quote-template)"
                 "(my/markdown-preview-apply-style (my/markdown-current-style))"
                 "mdMermaidRender(document.getElementById('markdown-body'));"
                 "(add-hook 'markdown-preview-mode-hook #'my/markdown-preview-close-xwidget)"))
        (should (string-match-p (regexp-quote expected) content))))))

(ert-deftest test-readme/vterm-escape-sends-one-key ()
  "Forward Escape without passing through Emacs's Meta prefix."
  (test-readme-eval-defun 'my/vterm-send-escape)
  (let (sent)
    (cl-letf (((symbol-function 'vterm-send-key)
               (lambda (&rest args) (push args sent))))
      (call-interactively #'my/vterm-send-escape)
      (should (equal sent '(("<escape>")))))))

(ert-deftest test-readme/claude-code-ide-uses-ghostel-backend ()
  "Run claude-code-ide sessions in ghostel, and declare the ghostel package."
  (let ((ide (test-readme-find-form
              (lambda (form)
                (and (eq (car form) 'use-package)
                     (eq (cadr form) 'claude-code-ide))))))
    (should ide)
    (should (member '(claude-code-ide-terminal-backend 'ghostel)
                    (cdr (memq :custom ide)))))
  (should (test-readme-find-form
           (lambda (form)
             (and (eq (car form) 'use-package)
                  (eq (cadr form) 'ghostel))))))

(ert-deftest test-readme/ghostel-sessions-edit-prompts-in-this-emacs ()
  "Point ghostel sessions at emacsclient and this instance's server socket."
  (let ((form (test-readme-find-form
               (lambda (form)
                 (and (eq (car form) 'with-eval-after-load)
                      (equal (cadr form) ''ghostel)))))
        (ghostel-environment nil)
        (server-name "emacs-test"))
    (should form)
    (eval (cons 'progn (cddr form)) t)
    (should (member "EDITOR=emacsclient" ghostel-environment))
    (should (member "EMACS_SOCKET_NAME=emacs-test" ghostel-environment))))

(ert-deftest test-readme/graphical-font-priority-and-hangul-fallback ()
  "Prefer Astigmo, then Atkinson, without changing Hangul or older fallbacks."
  (test-readme-eval-defun 'my/first-available-font-family)
  (test-readme-eval-defun 'my/setup-fonts)
  (dolist (preferred '("Astigmo" "Atkinson Hyperlegible Mono" nil))
    (let (default-face frame-font hangul-fonts)
      (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _) t))
                ((symbol-function 'font-spec) (lambda (&rest spec) spec))
                ((symbol-function 'find-font)
                 (lambda (spec &optional _)
                   (let ((family (plist-get spec :family)))
                     (or (equal family preferred)
                         ;; Atkinson is also installed in the Astigmo case,
                         ;; so that case proves the order.
                         (and preferred (equal family "Atkinson Hyperlegible Mono"))
                         (member family '("Cascadia Code PL" "D2Coding" "Noto Sans CJK KR"))))))
                ((symbol-function 'set-face-attribute)
                 (lambda (face _frame &rest attrs)
                   (when (eq face 'default) (setq default-face attrs))))
                ((symbol-function 'set-frame-font)
                 (lambda (spec keep-size frames inhibit-customize)
                   (setq frame-font (list spec keep-size frames inhibit-customize))))
                ((symbol-function 'set-fontset-font)
                 (lambda (_fontset _range spec)
                   (push (plist-get spec :family) hangul-fonts))))
        (let ((original-spacing (default-value 'line-spacing)))
          (unwind-protect (my/setup-fonts)
            (setq-default line-spacing original-spacing))))
      (if preferred
          (progn
            (should (equal frame-font
                           `((:family ,preferred :size 12.0 :width normal :weight normal)
                             t nil t)))
            (should-not default-face))
        (should-not frame-font)
        (should (equal default-face
                       '(:family "Cascadia Code PL" :width condensed :weight semi-light
                         :height 120))))
      (should (member "D2Coding" hangul-fonts))
      (should (member "Noto Sans CJK KR" hangul-fonts)))))

(provide 'test-readme-structure)
;;; test-readme-structure.el ends here

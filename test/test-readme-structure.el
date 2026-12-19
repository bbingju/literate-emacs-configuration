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
(defvar markdown-preview-file-name nil)
(defvar markdown-css-paths nil)
(defvar markdown-xhtml-header-content nil)
(defvar my/markdown-styles nil)
(defvar my/markdown-style-directory nil)
(defvar my/markdown-style nil)
(defvar my/markdown-layout-css nil)
(defvar my/markdown-mermaid-css nil)
(defvar my/markdown-mermaid-js-url nil)
(defvar my/markdown-mermaid-js-integrity nil)
(defvar my/markdown-mermaid-js nil)
(defvar my/markdown-preview-uuid-js nil)
(defvar markdown-preview-stylesheets nil)
(defvar markdown-preview-script-oninit nil)
(defvar markdown-preview-script-onupdate nil)
(defvar markdown-preview--preview-buffers nil)

(defun test-readme-eval-defun (name)
  "Find and evaluate the defun or defconst named NAME in README.org."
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
                                 (memq (car form) '(defun defconst))
                                 (eq (cadr form) name))
                        (eval form t)
                        (throw 'found t))))
                (end-of-file nil)))))))
    (ert-fail (format "Cannot find definition %S in README.org" name))))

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

(defmacro test-readme-with-markdown-styles (&rest body)
  "Run BODY with two built-in Markdown styles and an empty style directory.
The directory is bound to `style-dir' and deleted afterwards."
  (declare (indent 0))
  `(let* ((style-dir (file-name-as-directory
                      (make-temp-file "test-markdown-styles-" t)))
          (my/markdown-style-directory style-dir)
          (my/markdown-style "github")
          (my/markdown-layout-css ".markdown-body{max-width:980px}")
          (my/markdown-mermaid-css ".mermaid-diagram{}")
          (my/markdown-styles
           '(("github" :css "https://cdn.example/github.css"
              :layout t :scheme auto :page-css "body{}")
             ("water" :css "https://cdn.example/water.css" :scheme light))))
     (dolist (name '(my/markdown-style-alist my/markdown-current-style
                     my/markdown-page-css my/markdown-scheme-js))
       (test-readme-eval-defun name))
     (unwind-protect (progn ,@body)
       (delete-directory style-dir t))))

(ert-deftest test-readme/markdown-local-css-extends-styles ()
  "Local CSS replaces the same-named built-in style and adds new ones."
  (test-readme-with-markdown-styles
    (should (equal (mapcar #'car (my/markdown-style-alist)) '("github" "water")))
    (dolist (name '("github" "paper"))
      (write-region "body{}" nil (expand-file-name (concat name ".css") style-dir)))
    (let ((styles (my/markdown-style-alist)))
      (should (equal (mapcar #'car styles) '("github" "water" "paper")))
      (should (equal (cdr (assoc "github" styles))
                     (list :css (expand-file-name "github.css" style-dir)
                           :layout t :scheme 'auto :page-css "body{}")))
      (should (equal (cdr (assoc "paper" styles))
                     (list :css (expand-file-name "paper.css" style-dir)
                           :layout t :scheme 'auto)))
      ;; The built-in definition itself is left untouched.
      (should (equal (plist-get (cdr (assoc "github" my/markdown-styles)) :css)
                     "https://cdn.example/github.css")))))

(ert-deftest test-readme/markdown-style-falls-back-to-first ()
  "An unknown saved style name falls back to the first style."
  (test-readme-with-markdown-styles
    (let ((my/markdown-style "water"))
      (should (equal (plist-get (my/markdown-current-style) :css)
                     "https://cdn.example/water.css")))
    (let ((my/markdown-style "removed-local-style"))
      (should (equal (plist-get (my/markdown-current-style) :css)
                     "https://cdn.example/github.css")))))

(ert-deftest test-readme/markdown-page-css-follows-style ()
  "Only layout styles get the GitHub layout; the scheme reaches Mermaid."
  (test-readme-with-markdown-styles
    (let ((github (cdr (assoc "github" my/markdown-styles)))
          (water (cdr (assoc "water" my/markdown-styles))))
      (should (equal (my/markdown-page-css github)
                     "<style>.markdown-body{max-width:980px}body{}.mermaid-diagram{}</style>"))
      (should (equal (my/markdown-page-css water)
                     "<style>.mermaid-diagram{}</style>"))
      (should (equal (my/markdown-scheme-js water)
                     "var mdColorScheme = 'light';")))))

(ert-deftest test-readme/markdown-apply-style-sets-export ()
  "Applying a style updates the stylesheet and head of exported HTML."
  (test-readme-with-markdown-styles
    (dolist (name '(my/markdown-xhtml-header-content my/markdown-apply-style))
      (test-readme-eval-defun name))
    (let ((my/markdown-style "water")
          (my/markdown-mermaid-js "")
          (markdown-css-paths nil)
          (markdown-xhtml-header-content nil))
      (cl-letf (((symbol-function 'featurep)
                 (lambda (feature &rest _)
                   (not (eq feature 'markdown-preview-mode)))))
        (should-not (my/markdown-apply-style)))
      (should (equal markdown-css-paths '("https://cdn.example/water.css")))
      (should (string-prefix-p "<style>.mermaid-diagram{}</style>"
                               markdown-xhtml-header-content))
      (should (string-match-p (regexp-quote "var mdColorScheme = 'light';")
                              markdown-xhtml-header-content)))))

(ert-deftest test-readme/markdown-preview-inlines-local-css ()
  "Live preview links remote stylesheets but inlines local ones."
  (test-readme-eval-defun 'my/markdown-preview-stylesheet)
  (should (equal (my/markdown-preview-stylesheet '(:css "https://cdn.example/a.css"))
                 "https://cdn.example/a.css"))
  (let ((file (make-temp-file "test-markdown-style-" nil ".css" "h1{color:red}")))
    (unwind-protect
        (should (equal (my/markdown-preview-stylesheet (list :css file))
                       "<style>\nh1{color:red}\n</style>"))
      (delete-file file))))

(ert-deftest test-readme/markdown-preview-embeds-css-resources ()
  "Inlined local CSS carries its relative fonts, images and imports."
  (dolist (name '(my/markdown-css-resource-types my/markdown-css-reference-regexp
                  my/markdown-css-data-url my/markdown-css-embed))
    (test-readme-eval-defun name))
  (let ((dir (file-name-as-directory (make-temp-file "test-markdown-css-" t)))
        (png (unibyte-string #x89 ?P ?N ?G 0)))
    (unwind-protect
        (let ((coding-system-for-write 'utf-8-unix))
          (make-directory (expand-file-name "fonts" dir))
          (write-region "FONT" nil (expand-file-name "fonts/a.woff2" dir))
          (let ((coding-system-for-write 'no-conversion))
            (write-region png nil (expand-file-name "b.png" dir)))
          (write-region "/* 제목 */h2{background:url(b.png)}" nil
                        (expand-file-name "theme.css" dir))
          (write-region
           (concat "@import \"theme.css\";\n"
                   "@font-face{src:url( 'fonts/a.woff2?v=1#f' )}\n"
                   "a{background:url(https://cdn.example/x.png)}\n"
                   "b{mask:url(#m)}c{background:url(/abs.png)}\n"
                   "d{background:url(missing.png)}\n"
                   "e{background:url(data:image/png;base64,AA==)}\n"
                   ;; An import cycle is left alone.
                   "@import 'main.css';\n")
           nil (expand-file-name "main.css" dir))
          (should
           (equal
            (my/markdown-css-embed (expand-file-name "main.css" dir))
            (concat
             "@import \"data:text/css;charset=utf-8;base64,"
             (base64-encode-string
              (encode-coding-string
               (concat "/* 제목 */h2{background:url(data:image/png;base64,"
                       (base64-encode-string png t) ")}")
               'utf-8)
              t)
             "\";\n"
             "@font-face{src:url( 'data:font/woff2;base64,"
             (base64-encode-string "FONT" t) "#f' )}\n"
             "a{background:url(https://cdn.example/x.png)}\n"
             "b{mask:url(#m)}c{background:url(/abs.png)}\n"
             "d{background:url(missing.png)}\n"
             "e{background:url(data:image/png;base64,AA==)}\n"
             "@import 'main.css';\n"))))
      (delete-directory dir t))))

(ert-deftest test-readme/markdown-preview-embeds-quoted-css-paths ()
  "Quoted CSS URLs may contain spaces, parentheses and the other quote."
  (dolist (name '(my/markdown-css-resource-types my/markdown-css-reference-regexp
                  my/markdown-css-data-url my/markdown-css-embed))
    (test-readme-eval-defun name))
  (let* ((dir (file-name-as-directory (make-temp-file "test-markdown-css-" t)))
         (file (expand-file-name "main.css" dir))
         (data (concat "data:image/svg+xml;base64," (base64-encode-string "SVG" t))))
    (unwind-protect
        (progn
          (dolist (name '("my icon.svg" "my (icon).svg" "my 'icon'.svg"))
            (write-region "SVG" nil (expand-file-name name dir)))
          (dolist (reference '("\"my icon.svg\"" "'my icon.svg'"
                               "\"my (icon).svg\"" "\"my 'icon'.svg\""))
            (write-region (concat "a{background:url( " reference " )}") nil file)
            (let ((quote (substring reference 0 1)))
              (should (equal (my/markdown-css-embed file)
                             (concat "a{background:url( " quote data quote " )}"))))))
      (delete-directory dir t))))

(ert-deftest test-readme/markdown-preview-decodes-css-resource-paths ()
  "Decode URL paths as UTF-8, keeping query delimiters and fragments separate."
  (dolist (name '(my/markdown-css-resource-types my/markdown-css-reference-regexp
                  my/markdown-css-data-url my/markdown-css-embed))
    (test-readme-eval-defun name))
  (let* ((dir (file-name-as-directory (make-temp-file "test-markdown-css-" t)))
         (file (expand-file-name "main.css" dir))
         (data (concat "data:image/svg+xml;base64," (base64-encode-string "SVG" t))))
    (unwind-protect
        (progn
          (dolist (entry '(("my%20icon.svg" . "my icon.svg")
                           ("%ED%95%9C%EA%B8%80.svg" . "한글.svg")
                           ("한글%20icon.svg" . "한글 icon.svg")
                           ("icon%23dark.svg" . "icon#dark.svg")
                           ("icon+dark.svg" . "icon+dark.svg")))
            (write-region "SVG" nil (expand-file-name (cdr entry) dir))
            (write-region (concat "a{background:url(" (car entry) "?v=1#part)}")
                          nil file)
            (should (equal (my/markdown-css-embed file)
                           (concat "a{background:url(" data "#part)}"))))
          (write-region "h1{color:red}" nil (expand-file-name "my theme.css" dir))
          (write-region "@import \"my%20theme.css\";" nil file)
          (should (equal (my/markdown-css-embed file)
                         (concat "@import \"data:text/css;charset=utf-8;base64,"
                                 (base64-encode-string "h1{color:red}" t) "\";"))))
      (delete-directory dir t))))

(ert-deftest test-readme/markdown-preview-preserves-css-strings-and-comments ()
  "Only CSS references are embedded, not lookalikes in strings or comments."
  (dolist (name '(my/markdown-css-resource-types my/markdown-css-reference-regexp
                  my/markdown-css-data-url my/markdown-css-embed))
    (test-readme-eval-defun name))
  (let* ((dir (file-name-as-directory (make-temp-file "test-markdown-css-" t)))
         (file (expand-file-name "main.css" dir))
         (literal (concat ".label::before{content:\"url(icon.svg)\"}\n"
                          ".single::before{content:'url(icon.svg)'}\n"
                          ".escaped::before{content:\"\\\" url(icon.svg)\"}\n"
                          ".import::before{content:'@import \"theme.css\";'}\n"
                          "/* url(icon.svg)\n@import \"theme.css\"; */\n")))
    (unwind-protect
        (progn
          (write-region "SVG" nil (expand-file-name "icon.svg" dir))
          (write-region "h1{color:red}" nil (expand-file-name "theme.css" dir))
          (write-region (concat literal "a{background:url(icon.svg)}") nil file)
          (should (equal (my/markdown-css-embed file)
                         (concat literal "a{background:url(data:image/svg+xml;base64,"
                                 (base64-encode-string "SVG" t) ")}"))))
      (delete-directory dir t))))

(ert-deftest test-readme/markdown-preview-keeps-css-escapes ()
  "CSS and JavaScript backslashes survive the preview template expansion."
  (test-readme-with-markdown-styles
    (dolist (name '(my/markdown-css-resource-types my/markdown-css-reference-regexp
                    my/markdown-css-data-url my/markdown-css-embed
                    my/markdown-preview-stylesheet my/markdown-preview-quote-template
                    my/markdown-preview-apply-style))
      (test-readme-eval-defun name))
    (let ((css ".hover\\:red{color:red}h1::before{content:\"\\2192\"}")
          (file (expand-file-name "paper.css" style-dir))
          (markdown-preview--preview-buffers (make-hash-table :test 'equal))
          (my/markdown-preview-uuid-js "")
          (my/markdown-mermaid-js "s.replace(/\\s+/g, ' ');")
          (markdown-preview-stylesheets nil)
          (markdown-preview-script-oninit nil)
          (markdown-preview-script-onupdate "a.split('\\n');"))
      (write-region css nil file)
      (should-not (my/markdown-preview-apply-style (list :css file)))
      (cl-flet ((fill ()
                  ;; Like `markdown-preview--read-preview-template', fill
                  ;; each placeholder with a non-literal `replace-match'.
                  (mapcar (lambda (value)
                            (with-temp-buffer
                              (insert "${MD_STYLE}")
                              (goto-char (point-min))
                              (search-forward "${MD_STYLE}")
                              (replace-match value t)
                              (buffer-string)))
                          (append (list markdown-preview-script-oninit
                                        markdown-preview-script-onupdate)
                                  markdown-preview-stylesheets))))
        (let ((filled (my/markdown-preview-quote-template #'fill)))
          (should (string-suffix-p "s.replace(/\\s+/g, ' ');" (nth 0 filled)))
          (should (equal (nth 1 filled) "a.split('\\n');"))
          (should (equal (nth 2 filled) (concat "<style>\n" css "\n</style>"))))))
    (with-temp-buffer
      (insert-file-contents test-readme-file)
      (should (re-search-forward
               (concat (regexp-quote "(advice-add 'markdown-preview--read-preview-template")
                       "\\s-+"
                       (regexp-quote ":around #'my/markdown-preview-quote-template)"))
               nil t)))))

(ert-deftest test-readme/markdown-preview-deletes-only-temp-page ()
  "The exit hook deletes an absolute preview page but not a relative one."
  (test-readme-eval-defun 'my/markdown-preview-delete-page)
  (let ((markdown-preview-file-name
         (make-temp-file "test-markdown-preview-" nil ".html")))
    (unwind-protect
        (progn
          (my/markdown-preview-delete-page)
          (should-not (file-exists-p markdown-preview-file-name)))
      (ignore-errors (delete-file markdown-preview-file-name))))
  (let ((default-directory
         (file-name-as-directory
          (make-temp-file "test-markdown-preview-dir-" t))))
    (unwind-protect
        (let ((markdown-preview-file-name ".markdown-preview.html"))
          (write-region "" nil markdown-preview-file-name)
          (my/markdown-preview-delete-page)
          (should (file-exists-p markdown-preview-file-name)))
      (delete-directory default-directory t))))

(ert-deftest test-readme/markdown-export-renders-mermaid ()
  "Exported HTML renders Mermaid on page load, fetching the pinned build lazily."
  (dolist (name '(my/markdown-page-css my/markdown-scheme-js
                  my/markdown-xhtml-header-content))
    (test-readme-eval-defun name))
  (let ((my/markdown-layout-css "")
        (my/markdown-mermaid-css "")
        (my/markdown-mermaid-js-url "https://cdn.example/mermaid.min.js")
        (my/markdown-mermaid-js-integrity "sha384-test")
        (my/markdown-mermaid-js nil))
    (test-readme-eval-defun 'my/markdown-mermaid-js)
    (let ((header (my/markdown-xhtml-header-content '(:scheme dark))))
      (should (string-prefix-p
               (concat "<style></style><script>var mdColorScheme = 'dark';"
                       "var mdMermaidSrc = 'https://cdn.example/mermaid.min.js';"
                       "var mdMermaidIntegrity = 'sha384-test';")
               header))
      ;; No blocking <script src>: pages without diagrams skip Mermaid.
      (should-not (string-match-p "<script src=" header))
      (should (string-match-p
               (regexp-quote "mdMermaidRender(document.body)") header)))))

(ert-deftest test-readme/markdown-live-preview-renders-mermaid ()
  "The live browser preview loads Mermaid and renders after each update."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((content (buffer-string)))
      (dolist (expected
               '("mermaid@12.2.0/dist/mermaid.min.js"
                 "my/markdown-preview-uuid-js my/markdown-mermaid-js))"
                 "(my/markdown-preview-apply-style (my/markdown-current-style))"
                 "mdMermaidRender(document.getElementById('markdown-body'));"))
        (should (string-match-p (regexp-quote expected) content))))))

(ert-deftest test-readme/markdown-preview-tabs-register-own-uuid ()
  "Preview tabs register with the UUID in their URL, not the shared page's."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((content (buffer-string)))
      (dolist (expected
               '("new URLSearchParams(location.search).get('uuid')"
                 "var prefix = 'MDPM-Register-UUID: ';"))
        (should (string-match-p (regexp-quote expected) content))))))

(defvar my/markdown-xwidget-slot 'my/markdown-xwidget-buffer)
(defvar my/markdown-xwidget-buffer nil)
(defvar my/markdown-preview-xwidget-buffer nil)
(defvar my/markdown-xwidget-display-action nil)
(defvar markdown-live-preview-buffer nil)
(defvar markdown-preview-mode nil)
(defvar markdown-preview--uuid nil)
(defvar markdown-preview--idle-timer nil)
(defvar markdown-preview--local-client nil)
(defvar markdown-preview-delay-time 2.0)
(defvar my/markdown-preview-starting nil)
(defvar xwidget-webkit-last-session-buffer nil)

(defun test-readme-eval-xwidget-defuns ()
  "Evaluate the xwidget preview helpers and defaults from README.org."
  (dolist (name '(my/markdown-xwidget-p my/markdown-xwidget-buffer-p
                  my/markdown-xwidget-show my/markdown-xwidget-browse-url
                  my/markdown-xwidget-advice my/markdown-xwidget-live-advice
                  my/markdown-preview-start-advice my/markdown-preview-refresh
                  my/markdown-preview-stop-on-buffer-exit
                  my/markdown-preview-close-xwidget
                  my/markdown-live-preview-window
                  my/markdown-xwidget-display-action))
    (test-readme-eval-defun name))
  (setq my/markdown-use-xwidget t))

(defvar my/markdown-use-xwidget t)

(defmacro test-readme-with-xwidget-buffer (var &rest body)
  "Run BODY with VAR bound to a buffer that looks like an xwidget session."
  (declare (indent 1))
  `(let ((,var (generate-new-buffer " *test-xwidget*")))
     (unwind-protect
         (progn
           (with-current-buffer ,var (setq major-mode 'xwidget-webkit-mode))
           (cl-letf (((symbol-function 'xwidget-at) (lambda (_) 'session)))
             ,@body))
       (kill-buffer ,var))))

(ert-deftest test-readme/markdown-xwidget-advice-routes-browse-url ()
  "Previews use xwidget-webkit only when it is available."
  (test-readme-eval-xwidget-defuns)
  (let ((browse-url-browser-function 'browse-url-default-browser))
    (cl-letf (((symbol-function 'my/markdown-xwidget-p) (lambda () t)))
      (should (eq (my/markdown-xwidget-advice (lambda () browse-url-browser-function))
                  'my/markdown-xwidget-browse-url))
      (should (eq (my/markdown-xwidget-advice (lambda () my/markdown-xwidget-slot))
                  'my/markdown-xwidget-buffer)))
    (cl-letf (((symbol-function 'my/markdown-xwidget-p) (lambda () nil)))
      (should (eq (my/markdown-xwidget-advice (lambda () browse-url-browser-function))
                  'browse-url-default-browser)))))

(ert-deftest test-readme/markdown-xwidget-p-checks-every-requirement ()
  "xwidget previews need the option, xwidgets and a graphical display."
  (test-readme-eval-xwidget-defuns)
  (cl-letf (((symbol-function 'featurep)
             (lambda (feature &rest _) (eq feature 'xwidget-internal)))
            ((symbol-function 'display-graphic-p) (lambda (&rest _) t))
            ((symbol-function 'require) (lambda (&rest _) 'xwidget)))
    (let ((my/markdown-use-xwidget t))
      (should (eq (my/markdown-xwidget-p) t)))
    (let ((my/markdown-use-xwidget nil))
      (should-not (my/markdown-xwidget-p)))
    (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
      (should-not (my/markdown-xwidget-p)))
    (cl-letf (((symbol-function 'featurep) (lambda (&rest _) nil)))
      (should-not (my/markdown-xwidget-p)))))

(ert-deftest test-readme/markdown-xwidget-show-reuses-session ()
  "A live preview buffer is reloaded or navigated, not recreated."
  (test-readme-eval-xwidget-defuns)
  (let ((uri "file:///a.html") calls)
    (test-readme-with-xwidget-buffer buffer
      (cl-letf (((symbol-function 'xwidget-webkit-uri) (lambda (_) uri))
                ((symbol-function 'xwidget-webkit-reload)
                 (lambda () (push 'reload calls)))
                ((symbol-function 'xwidget-webkit-goto-uri)
                 (lambda (_session url) (push (list 'goto url) calls)))
                ((symbol-function 'xwidget-webkit-new-session)
                 (lambda (_url) (push 'new calls))))
        (should (eq (my/markdown-xwidget-show "file:///a.html" buffer) buffer))
        (should (eq (my/markdown-xwidget-show "file:///b.html" buffer) buffer))
        ;; An in-page link adds a fragment; that is still the same page.
        (setq uri "file:///a.html#section")
        (my/markdown-xwidget-show "file:///a.html" buffer)
        ;; The page has not reported its URI yet.
        (setq uri nil)
        (my/markdown-xwidget-show "file:///a.html" buffer)
        (should (equal (nreverse calls)
                       '(reload (goto "file:///b.html") reload
                                (goto "file:///a.html"))))))))

(ert-deftest test-readme/markdown-xwidget-show-ignores-other-buffers ()
  "A live buffer that is not an xwidget session, such as eww, is not reused."
  (test-readme-eval-xwidget-defuns)
  (let ((eww (generate-new-buffer " *test-eww*")) created)
    (unwind-protect
        (cl-letf (((symbol-function 'xwidget-webkit-new-session)
                   (lambda (url)
                     (setq created url)
                     (switch-to-buffer (get-buffer-create " *test-xwidget-new*"))))
                  ((symbol-function 'xwidget-at) (lambda (_) 'session))
                  ((symbol-function 'set-xwidget-query-on-exit-flag) #'ignore))
          (let ((buffer (my/markdown-xwidget-show "file:///a.html" eww)))
            (should (equal created "file:///a.html"))
            (should-not (eq buffer eww))))
      (kill-buffer eww)
      (when (get-buffer " *test-xwidget-new*")
        (kill-buffer " *test-xwidget-new*")))))

(ert-deftest test-readme/markdown-xwidget-show-creates-quietly ()
  "A new session keeps the selected window, the last-session variable and
the kill prompt out of the user's way."
  (test-readme-eval-xwidget-defuns)
  (let ((origin (window-buffer))
        (xwidget-webkit-last-session-buffer 'user-session)
        flag)
    (cl-letf (((symbol-function 'xwidget-webkit-new-session)
               (lambda (_url)
                 (setq xwidget-webkit-last-session-buffer 'preview)
                 (switch-to-buffer (get-buffer-create " *test-xwidget-new*"))))
              ((symbol-function 'xwidget-at) (lambda (_) 'session))
              ((symbol-function 'set-xwidget-query-on-exit-flag)
               (lambda (xwidget value) (setq flag (list xwidget value)))))
      (unwind-protect
          (let ((buffer (my/markdown-xwidget-show "file:///a.html" nil)))
            (should (equal (buffer-name buffer) " *test-xwidget-new*"))
            (should (eq (window-buffer) origin))
            (should (eq xwidget-webkit-last-session-buffer 'user-session))
            (should (equal flag '(session nil))))
        (when (get-buffer " *test-xwidget-new*")
          (kill-buffer " *test-xwidget-new*"))))))

(ert-deftest test-readme/markdown-xwidget-browse-url-keeps-separate-buffers ()
  "One-shot and live previews keep their own buffers and never open a frame."
  (test-readme-eval-xwidget-defuns)
  (let (shown displayed)
    (cl-letf (((symbol-function 'my/markdown-xwidget-show)
               (lambda (url buffer)
                 (push (list url buffer) shown)
                 'new-buffer))
              ((symbol-function 'display-buffer)
               (lambda (buffer action) (setq displayed (list buffer action)))))
      (let ((my/markdown-xwidget-buffer 'oneshot)
            (my/markdown-preview-xwidget-buffer 'live)
            (my/markdown-xwidget-slot 'my/markdown-preview-xwidget-buffer))
        (my/markdown-xwidget-browse-url "http://localhost:9000/?uuid=1")
        (should (equal (car shown) '("http://localhost:9000/?uuid=1" live)))
        (should (eq my/markdown-preview-xwidget-buffer 'new-buffer))
        (should (eq my/markdown-xwidget-buffer 'oneshot))
        (should (eq (car displayed) 'new-buffer))
        (should (equal (cadr displayed) my/markdown-xwidget-display-action)))
      (should-not (memq 'display-buffer-pop-up-frame
                        (car my/markdown-xwidget-display-action)))
      (should (equal (alist-get 'inhibit-same-window
                                (cdr my/markdown-xwidget-display-action))
                     t)))))

(ert-deftest test-readme/markdown-xwidget-browse-url-converts-paths ()
  "A bare file name, as `markdown-preview-auto-open' file gives, becomes a URL."
  (test-readme-eval-xwidget-defuns)
  (let (urls)
    (cl-letf (((symbol-function 'my/markdown-xwidget-show)
               (lambda (url _buffer) (push url urls) nil))
              ((symbol-function 'display-buffer) #'ignore))
      (let ((my/markdown-xwidget-slot 'my/markdown-xwidget-buffer))
        (my/markdown-xwidget-browse-url "/tmp/a b.html")
        (my/markdown-xwidget-browse-url "https://example.org/")))
    (should (equal (nreverse urls)
                   '("file:///tmp/a%20b.html" "https://example.org/")))))

(ert-deftest test-readme/markdown-xwidget-live-opens-once-after-start ()
  "Open only after startup, without a callback that can reopen a closed preview."
  (test-readme-eval-xwidget-defuns)
  (with-temp-buffer
    (let (events)
      (cl-letf (((symbol-function 'my/markdown-xwidget-p) (lambda () t))
                ((symbol-function 'markdown-preview--stop-idle-timer) #'ignore)
                ((symbol-function 'run-with-idle-timer) #'ignore)
                ((symbol-function 'markdown-preview--open-browser-preview)
                 (lambda ()
                   (my/markdown-xwidget-live-advice
                    (lambda ()
                      (push (list my/markdown-xwidget-slot browse-url-browser-function)
                            events))))))
        (my/markdown-preview-start-advice
         (lambda ()
           (markdown-preview--open-browser-preview)
           (push 'servers-ready events)))
        (should (equal (nreverse events)
                       '(servers-ready
                         (my/markdown-preview-xwidget-buffer
                          my/markdown-xwidget-browse-url)))))))
  (cl-letf (((symbol-function 'my/markdown-xwidget-p) (lambda () nil)))
    (should (equal (my/markdown-xwidget-live-advice (lambda (&rest args) args) 1)
                   '(1)))))

(ert-deftest test-readme/markdown-preview-timers-belong-to-source-buffers ()
  "Stopping one document cancels only its timer; the other still sends its UUID."
  (test-readme-eval-xwidget-defuns)
  (let ((a (generate-new-buffer " *test-md-a*"))
        (b (generate-new-buffer " *test-md-b*"))
        timer-a timer-b sent canceled)
    (unwind-protect
        (cl-letf (((symbol-function 'markdown-preview--stop-idle-timer)
                   (lambda ()
                     (when markdown-preview--idle-timer
                       (push markdown-preview--idle-timer canceled))))
                  ((symbol-function 'markdown-preview--open-browser-preview) #'ignore)
                  ((symbol-function 'run-with-idle-timer)
                   (lambda (_delay _repeat fn source) (cons fn source)))
                  ((symbol-function 'websocket-openp) (lambda (_) t))
                  ((symbol-function 'markdown-preview--send-preview)
                   (lambda (uuid) (push (cons (current-buffer) uuid) sent)))
                  ((symbol-function 'markdown-preview-mode)
                   (lambda (_disable)
                     (setq markdown-preview-mode nil)
                     (markdown-preview--stop-idle-timer))))
          (dolist (buffer (list a b))
            (with-current-buffer buffer
              (insert "# Preview")
              (setq-local markdown-preview-mode t)
              (setq-local markdown-preview--uuid (buffer-name))
              (my/markdown-preview-start-advice #'ignore)))
          (setq timer-a (buffer-local-value 'markdown-preview--idle-timer a)
                timer-b (buffer-local-value 'markdown-preview--idle-timer b))
          (with-current-buffer a
            (my/markdown-preview-stop-on-buffer-exit))
          (should (equal canceled (list timer-a)))
          (funcall (car timer-a) (cdr timer-a))
          (funcall (car timer-b) (cdr timer-b))
          (should (equal sent (list (cons b (buffer-name b)))))
          (with-current-buffer b (my/markdown-preview-stop-on-buffer-exit)))
      (kill-buffer a)
      (kill-buffer b))))

(ert-deftest test-readme/markdown-preview-closes-xwidget-when-off ()
  "Turning `markdown-preview-mode' off kills its xwidget preview."
  (test-readme-eval-xwidget-defuns)
  (let ((preview (generate-new-buffer " *test-preview*")))
    (with-temp-buffer
      (setq-local my/markdown-preview-xwidget-buffer preview)
      (let ((markdown-preview-mode t))
        (my/markdown-preview-close-xwidget)
        (should (buffer-live-p preview)))
      (let ((markdown-preview-mode nil))
        (my/markdown-preview-close-xwidget)
        (should-not (buffer-live-p preview))
        (should-not my/markdown-preview-xwidget-buffer)))))

(ert-deftest test-readme/markdown-live-preview-window-falls-back-to-eww ()
  "Without xwidgets, live preview keeps using eww; with them it uses a file URL."
  (test-readme-eval-xwidget-defuns)
  (let (shown)
    (cl-letf (((symbol-function 'markdown-live-preview-window-eww)
               (lambda (file) (list 'eww file)))
              ((symbol-function 'my/markdown-xwidget-show)
               (lambda (url buffer) (setq shown (list url buffer)) 'xw)))
      (cl-letf (((symbol-function 'my/markdown-xwidget-p) (lambda () nil)))
        (should (equal (my/markdown-live-preview-window "/tmp/a.html")
                       '(eww "/tmp/a.html"))))
      (cl-letf (((symbol-function 'my/markdown-xwidget-p) (lambda () t)))
        (let ((markdown-live-preview-buffer 'old))
          (should (eq (my/markdown-live-preview-window "/tmp/a b.html") 'xw))
          (should (equal shown '("file:///tmp/a%20b.html" old))))))))

(ert-deftest test-readme/markdown-xwidget-previews-are-wired ()
  "Every preview entry point is routed through the xwidget helpers."
  (with-temp-buffer
    (insert-file-contents test-readme-file)
    (let ((content (buffer-string)))
      (dolist (expected
               '("markdown-live-preview-window-function #'my/markdown-live-preview-window"
                 "(dolist (fn '(markdown-preview markdown-export-and-preview))"
                 "(advice-add fn :around #'my/markdown-xwidget-advice)"
                 "(advice-add 'markdown-preview--open-browser-preview\n                :around #'my/markdown-xwidget-live-advice)"
                 "(add-hook 'markdown-preview-mode-hook #'my/markdown-preview-close-xwidget)"))
        (should (string-match-p (regexp-quote expected) content))))))

(provide 'test-readme-structure)
;;; test-readme-structure.el ends here

;;; test-markdown.el --- ERT tests for my-markdown.el -*- lexical-binding: t -*-

;;; Commentary:
;;
;; Tests the Markdown style and preview helpers in lisp/my-markdown.el.
;; markdown-mode, markdown-preview-mode and xwidget are not loaded: the
;; variables they own are declared here and their functions are stubbed in
;; each test.

;;; Code:

(require 'test-helper)
(require 'cl-lib)

(defvar markdown-css-paths nil)
(defvar markdown-xhtml-header-content nil)
(defvar markdown-live-preview-buffer nil)
(defvar markdown-preview-file-name nil)
(defvar markdown-preview-stylesheets nil)
(defvar markdown-preview-script-oninit nil)
(defvar markdown-preview-script-onupdate nil)
(defvar markdown-preview--preview-buffers nil)
(defvar markdown-preview-mode nil)
(defvar markdown-preview--uuid nil)
(defvar markdown-preview--idle-timer nil)
(defvar markdown-preview--local-client nil)
(defvar markdown-preview-delay-time 2.0)
(defvar xwidget-webkit-last-session-buffer nil)

(load (expand-file-name "lisp/my-markdown.el" test-project-root) nil t)

(defmacro test-markdown-with-styles (&rest body)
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
     (unwind-protect (progn ,@body)
       (delete-directory style-dir t))))

(ert-deftest test-markdown/local-css-extends-styles ()
  "Local CSS replaces the same-named built-in style and adds new ones."
  (test-markdown-with-styles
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

(ert-deftest test-markdown/style-falls-back-to-first ()
  "An unknown saved style name falls back to the first style."
  (test-markdown-with-styles
    (let ((my/markdown-style "water"))
      (should (equal (plist-get (my/markdown-current-style) :css)
                     "https://cdn.example/water.css")))
    (let ((my/markdown-style "removed-local-style"))
      (should (equal (plist-get (my/markdown-current-style) :css)
                     "https://cdn.example/github.css")))))

(ert-deftest test-markdown/page-css-follows-style ()
  "Only layout styles get the GitHub layout; the scheme reaches Mermaid."
  (test-markdown-with-styles
    (let ((github (cdr (assoc "github" my/markdown-styles)))
          (water (cdr (assoc "water" my/markdown-styles))))
      (should (equal (my/markdown-page-css github)
                     "<style>.markdown-body{max-width:980px}body{}.mermaid-diagram{}</style>"))
      (should (equal (my/markdown-page-css water)
                     "<style>.mermaid-diagram{}</style>"))
      (should (equal (my/markdown-scheme-js water)
                     "var mdColorScheme = 'light';")))))

(ert-deftest test-markdown/apply-style-sets-export ()
  "Applying a style updates the stylesheet and head of exported HTML."
  (test-markdown-with-styles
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

(ert-deftest test-markdown/preview-inlines-local-css ()
  "Live preview links remote stylesheets but inlines local ones."
  (should (equal (my/markdown-preview-stylesheet '(:css "https://cdn.example/a.css"))
                 "https://cdn.example/a.css"))
  (let ((file (make-temp-file "test-markdown-style-" nil ".css" "h1{color:red}")))
    (unwind-protect
        (should (equal (my/markdown-preview-stylesheet (list :css file))
                       "<style>\nh1{color:red}\n</style>"))
      (delete-file file))))

(ert-deftest test-markdown/preview-embeds-css-resources ()
  "Inlined local CSS carries its relative fonts, images and imports."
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

(ert-deftest test-markdown/preview-embeds-quoted-css-paths ()
  "Quoted CSS URLs may contain spaces, parentheses and the other quote."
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

(ert-deftest test-markdown/preview-decodes-css-resource-paths ()
  "Decode URL paths as UTF-8, keeping query delimiters and fragments separate."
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

(ert-deftest test-markdown/preview-preserves-css-strings-and-comments ()
  "Only CSS references are embedded, not lookalikes in strings or comments."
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

(ert-deftest test-markdown/preview-keeps-css-escapes ()
  "CSS and JavaScript backslashes survive the preview template expansion."
  (test-markdown-with-styles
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
          (should (equal (nth 2 filled) (concat "<style>\n" css "\n</style>"))))))))

(ert-deftest test-markdown/preview-deletes-only-temp-page ()
  "The exit hook deletes an absolute preview page but not a relative one."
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

(ert-deftest test-markdown/export-renders-mermaid ()
  "Exported HTML renders Mermaid on page load, fetching the pinned build lazily."
  (let ((my/markdown-layout-css "")
        (my/markdown-mermaid-css ""))
    (let ((header (my/markdown-xhtml-header-content '(:scheme dark))))
      (should (string-prefix-p
               (concat "<style></style><script>var mdColorScheme = 'dark';"
                       "var mdMermaidSrc = '" my/markdown-mermaid-js-url "';"
                       "var mdMermaidIntegrity = '" my/markdown-mermaid-js-integrity "';")
               header))
      ;; No blocking <script src>: pages without diagrams skip Mermaid.
      (should-not (string-match-p "<script src=" header))
      (should (string-match-p
               (regexp-quote "mdMermaidRender(document.body)") header)))))

(ert-deftest test-markdown/live-preview-renders-mermaid ()
  "The live browser preview page loads the pinned Mermaid build."
  (should (string-suffix-p "mermaid@12.2.0/dist/mermaid.min.js"
                           my/markdown-mermaid-js-url))
  (let ((markdown-preview--preview-buffers (make-hash-table :test 'equal))
        (markdown-preview-stylesheets nil)
        (markdown-preview-script-oninit nil))
    (my/markdown-preview-apply-style '(:css "https://cdn.example/a.css"))
    (should (string-suffix-p
             (concat my/markdown-preview-uuid-js my/markdown-mermaid-js)
             markdown-preview-script-oninit))))

(ert-deftest test-markdown/preview-tabs-register-own-uuid ()
  "Preview tabs register with the UUID in their URL, not the shared page's."
  (dolist (expected
           '("new URLSearchParams(location.search).get('uuid')"
             "var prefix = 'MDPM-Register-UUID: ';"))
    (should (string-match-p (regexp-quote expected) my/markdown-preview-uuid-js))))

(defmacro test-markdown-with-xwidget-buffer (var &rest body)
  "Run BODY with VAR bound to a buffer that looks like an xwidget session."
  (declare (indent 1))
  `(let ((,var (generate-new-buffer " *test-xwidget*")))
     (unwind-protect
         (progn
           (with-current-buffer ,var (setq major-mode 'xwidget-webkit-mode))
           (cl-letf (((symbol-function 'xwidget-at) (lambda (_) 'session)))
             ,@body))
       (kill-buffer ,var))))

(ert-deftest test-markdown/xwidget-advice-routes-browse-url ()
  "Previews use xwidget-webkit only when it is available."
  (let ((browse-url-browser-function 'browse-url-default-browser))
    (cl-letf (((symbol-function 'my/markdown-xwidget-p) (lambda () t)))
      (should (eq (my/markdown-xwidget-advice (lambda () browse-url-browser-function))
                  'my/markdown-xwidget-browse-url))
      (should (eq (my/markdown-xwidget-advice (lambda () my/markdown-xwidget-slot))
                  'my/markdown-xwidget-buffer)))
    (cl-letf (((symbol-function 'my/markdown-xwidget-p) (lambda () nil)))
      (should (eq (my/markdown-xwidget-advice (lambda () browse-url-browser-function))
                  'browse-url-default-browser)))))

(ert-deftest test-markdown/xwidget-p-checks-every-requirement ()
  "xwidget previews need the option, xwidgets and a graphical display."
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

(ert-deftest test-markdown/xwidget-show-reuses-session ()
  "A live preview buffer is reloaded or navigated, not recreated."
  (let ((uri "file:///a.html") calls)
    (test-markdown-with-xwidget-buffer buffer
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

(ert-deftest test-markdown/xwidget-show-ignores-other-buffers ()
  "A live buffer that is not an xwidget session, such as eww, is not reused."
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

(ert-deftest test-markdown/xwidget-show-creates-quietly ()
  "A new session keeps the selected window, the last-session variable and
the kill prompt out of the user's way."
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

(ert-deftest test-markdown/xwidget-browse-url-keeps-separate-buffers ()
  "One-shot and live previews keep their own buffers and never open a frame."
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

(ert-deftest test-markdown/xwidget-browse-url-converts-paths ()
  "A bare file name, as `markdown-preview-auto-open' file gives, becomes a URL."
  (let (urls)
    (cl-letf (((symbol-function 'my/markdown-xwidget-show)
               (lambda (url _buffer) (push url urls) nil))
              ((symbol-function 'display-buffer) #'ignore))
      (let ((my/markdown-xwidget-slot 'my/markdown-xwidget-buffer))
        (my/markdown-xwidget-browse-url "/tmp/a b.html")
        (my/markdown-xwidget-browse-url "https://example.org/")))
    (should (equal (nreverse urls)
                   '("file:///tmp/a%20b.html" "https://example.org/")))))

(ert-deftest test-markdown/xwidget-live-opens-once-after-start ()
  "Open only after startup, without a callback that can reopen a closed preview."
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

(ert-deftest test-markdown/preview-timers-belong-to-source-buffers ()
  "Stopping one document cancels only its timer; the other still sends its UUID."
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

(ert-deftest test-markdown/preview-closes-xwidget-when-off ()
  "Turning `markdown-preview-mode' off kills its xwidget preview."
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

(ert-deftest test-markdown/live-preview-window-falls-back-to-eww ()
  "Without xwidgets, live preview keeps using eww; with them it uses a file URL."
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

(provide 'test-markdown)
;;; test-markdown.el ends here

;;; my-markdown.el --- Markdown HTML styles and in-Emacs previews -*- lexical-binding: t; -*-

;;; Commentary:
;; Helpers behind the Markdown section of README.org.  README.org declares
;; the packages and installs the key bindings, advice and hooks; this file
;; holds what they call:
;;
;; - selectable HTML styles for export and preview (`my/markdown-select-style')
;; - Mermaid diagrams in exported and previewed pages
;; - previews in an xwidget-webkit window beside the editor
;; - `markdown-preview-mode' pages that follow their own buffer and inline
;;   local CSS

;;; Code:

;; Let-bound below, but defined by libraries that load later.
(defvar markdown-preview-stylesheets)
(defvar markdown-preview-script-oninit)
(defvar markdown-preview-script-onupdate)
(defvar xwidget-webkit-last-session-buffer)

(defconst my/markdown-styles
  '(("github"
     :css "https://cdn.jsdelivr.net/npm/github-markdown-css@5.9.0/github-markdown.min.css"
     :layout t :scheme auto
     :page-css "@media (prefers-color-scheme:dark){body{background:#0d1117}}")
    ("github-light"
     :css "https://cdn.jsdelivr.net/npm/github-markdown-css@5.9.0/github-markdown-light.min.css"
     :layout t :scheme light)
    ("github-dark"
     :css "https://cdn.jsdelivr.net/npm/github-markdown-css@5.9.0/github-markdown-dark.min.css"
     :layout t :scheme dark :page-css "body{background:#0d1117}")
    ("water"
     :css "https://cdn.jsdelivr.net/npm/water.css@2.1.1/out/water.min.css"
     :scheme auto)
    ("simple"
     :css "https://cdn.jsdelivr.net/npm/simpledotcss@2.3.7/simple.min.css"
     :scheme auto
     ;; Simple.css draws <article> as a card; the content wrapper is one.
     :page-css "article.markdown-body{border:0;padding:0;margin:0}")
    ("sakura"
     :css "https://cdn.jsdelivr.net/npm/sakura.css@1.5.1/css/sakura.css"
     :scheme light)
    ("latex"
     :css "https://cdn.jsdelivr.net/npm/latex.css@1.14.0/style.min.css"
     :scheme light))
  "Built-in Markdown HTML styles as (NAME . PLIST).
:css is the stylesheet, :layout applies the GitHub page layout to
.markdown-body, :scheme is the Mermaid color scheme (auto, light or
dark), and :page-css adds rules for the surrounding page.")

(defvar my/markdown-style-directory (expand-file-name "~/.config/markdown/")
  "Directory whose *.css files are offered as extra Markdown styles.
A file named after a built-in style, such as github.css, replaces it.")

(defcustom my/markdown-style "github"
  "Name of the style used for Markdown HTML.
See `my/markdown-styles' and `my/markdown-style-directory'."
  :type 'string
  :group 'markdown)

(defconst my/markdown-layout-css
  (concat ".markdown-body{box-sizing:border-box;min-width:200px;"
          "max-width:980px;margin:0 auto;padding:45px}"
          "@media (max-width:767px){.markdown-body{padding:15px}}")
  "Page layout recommended by github-markdown-css.")

(defconst my/markdown-mermaid-css
  (concat ".mermaid-diagram{margin:0 0 16px;text-align:center}"
          ".mermaid-diagram pre{text-align:left}"
          ".mermaid-error{color:#cf222e;text-align:left;white-space:pre-wrap;"
          "font-family:ui-monospace,monospace;font-size:85%}")
  "Styles for rendered Mermaid diagrams and their error messages.")

(defconst my/markdown-mermaid-js-url
  "https://cdn.jsdelivr.net/npm/mermaid@12.2.0/dist/mermaid.min.js"
  "Pinned Mermaid build loaded by the browser previews.")

(defconst my/markdown-mermaid-js-integrity
  "sha384-8xUhuLNMjW/cI2Dacg3DR4WliYznvIg0LVG1stctThKD/YVrJFI9TNCFxft5NYgp"
  "Subresource Integrity hash of `my/markdown-mermaid-js-url'.")

(defconst my/markdown-mermaid-js
  (concat
   "var mdMermaidSrc = '" my/markdown-mermaid-js-url "';"
   "var mdMermaidIntegrity = '" my/markdown-mermaid-js-integrity "';"
   "
var mdMermaidCache = {}, mdMermaidSeq = 0, mdMermaidLoad = null;
// Load Mermaid on first use, so pages without diagrams never fetch it.
function mdMermaidReady() {
  if (!mdMermaidLoad) {
    mdMermaidLoad = new Promise(function (resolve, reject) {
      var script = document.createElement('script');
      script.src = mdMermaidSrc;
      script.integrity = mdMermaidIntegrity;
      script.crossOrigin = 'anonymous';
      script.onload = function () {
        // mdColorScheme comes from the selected style: auto, light or dark.
        var dark = mdColorScheme === 'dark' || (mdColorScheme === 'auto' &&
          window.matchMedia('(prefers-color-scheme: dark)').matches);
        mermaid.initialize({ startOnLoad: false, securityLevel: 'strict',
                             theme: dark ? 'dark' : 'default' });
        resolve();
      };
      script.onerror = function () {
        reject(new Error('Cannot load ' + mdMermaidSrc));
      };
      document.head.appendChild(script);
    });
  }
  return mdMermaidLoad;
}
// Replace each <pre><code class=\"language-mermaid\"> under ROOT with an
// SVG.  SVGs of the current diagrams are cached by source, so live
// updates do not flicker.
function mdMermaidRender(root) {
  if (!root || !root.querySelector('pre > code.language-mermaid')) return;
  mdMermaidReady().then(function () {
    var codes = root.querySelectorAll('pre > code.language-mermaid');
    if (!codes.length) return;
    var cache = {};
    codes.forEach(function (code) {
      var source = code.textContent;
      var box = document.createElement('div');
      box.className = 'mermaid-diagram';
      code.parentNode.replaceWith(box);
      if (mdMermaidCache[source]) {
        box.innerHTML = cache[source] = mdMermaidCache[source];
        return;
      }
      var id = 'md-mermaid-' + (++mdMermaidSeq);
      mermaid.render(id, source).then(function (result) {
        cache[source] = result.svg;
        box.innerHTML = result.svg;
      }, function (error) {
        // Mermaid may leave its temporary container behind on errors.
        var stray = document.getElementById('d' + id);
        if (stray) stray.remove();
        var message = document.createElement('div');
        message.className = 'mermaid-error';
        message.textContent = 'Mermaid: ' + ((error && error.message) || error);
        var pre = document.createElement('pre');
        pre.textContent = source;
        box.appendChild(message);
        box.appendChild(pre);
      });
    });
    mdMermaidCache = cache;
  }, function (error) { console.error(error); });
}
")
  "JavaScript that renders Mermaid code blocks in Markdown previews.
It expects mdColorScheme to be defined before it.")

(defun my/markdown-style-alist ()
  "Return the available Markdown styles as (NAME . PLIST).
CSS files in `my/markdown-style-directory' replace built-in styles of
the same name and are appended after them otherwise."
  (let ((styles (mapcar #'copy-sequence my/markdown-styles))
        extra)
    (dolist (file (and (file-directory-p my/markdown-style-directory)
                       (directory-files my/markdown-style-directory t "\\.css\\'")))
      (let ((style (assoc (file-name-base file) styles)))
        (if style
            (setcdr style (plist-put (cdr style) :css file))
          (push (list (file-name-base file) :css file :layout t :scheme 'auto)
                extra))))
    (nconc styles (nreverse extra))))

(defun my/markdown-current-style ()
  "Return the plist of `my/markdown-style', or of the first style if unknown."
  (let ((styles (my/markdown-style-alist)))
    (cdr (or (assoc my/markdown-style styles) (car styles)))))

(defun my/markdown-page-css (style)
  "Return the <style> element that frames the page for STYLE."
  (concat "<style>"
          (and (plist-get style :layout) my/markdown-layout-css)
          (plist-get style :page-css)
          my/markdown-mermaid-css
          "</style>"))

(defun my/markdown-scheme-js (style)
  "Return JavaScript that tells Mermaid the color scheme of STYLE."
  (format "var mdColorScheme = '%s';" (or (plist-get style :scheme) 'auto)))

(defun my/markdown-xhtml-header-content (style)
  "Return the <head> additions for HTML exported with STYLE."
  (concat (my/markdown-page-css style)
          "<script>" (my/markdown-scheme-js style) my/markdown-mermaid-js
          "document.addEventListener('DOMContentLoaded', function () {"
          " mdMermaidRender(document.body); });"
          "</script>"))

(defun my/markdown-apply-style ()
  "Apply `my/markdown-style' to Markdown HTML export and live preview.
Return non-nil when a running live preview page was rewritten."
  (let ((style (my/markdown-current-style)))
    (setq markdown-css-paths (list (plist-get style :css))
          markdown-xhtml-header-content (my/markdown-xhtml-header-content style))
    (and (featurep 'markdown-preview-mode)
         (my/markdown-preview-apply-style style))))

(defun my/markdown-select-style (name)
  "Use the Markdown HTML style NAME and save it for later sessions."
  (interactive
   (let* ((styles (my/markdown-style-alist))
          (completion-extra-properties
           (list :annotation-function
                 (lambda (candidate)
                   (let ((css (plist-get (cdr (assoc candidate styles)) :css)))
                     (when (file-name-absolute-p css)
                       (concat "  " (abbreviate-file-name css))))))))
     (list (completing-read
            (format "Markdown style (default %s): " my/markdown-style)
            styles nil t nil nil my/markdown-style))))
  (customize-save-variable 'my/markdown-style name)
  (message "Markdown style: %s%s" name
           (if (my/markdown-apply-style) " (reload the open preview)" "")))

(defcustom my/markdown-use-xwidget t
  "Non-nil means Markdown previews open in an xwidget-webkit window.
This needs an Emacs built with xwidgets and a graphical frame; otherwise
previews fall back to the external browser (or eww for `C-c P')."
  :type 'boolean
  :group 'markdown)

(defvar my/markdown-xwidget-buffer nil
  "The xwidget-webkit buffer reused by one-shot Markdown previews.")

(defvar-local my/markdown-preview-xwidget-buffer nil
  "The xwidget-webkit buffer showing this buffer's `markdown-preview-mode'.")

(defvar my/markdown-xwidget-slot 'my/markdown-xwidget-buffer
  "Variable that holds the preview buffer `my/markdown-xwidget-browse-url' reuses.")

(defconst my/markdown-xwidget-display-action
  '((display-buffer-reuse-window display-buffer-pop-up-window
     display-buffer-use-some-window display-buffer-in-direction)
    (direction . right) (inhibit-same-window . t))
  "Show previews beside the editor, splitting the frame if needed.
Unlike the default action this never creates a new frame.")

(defun my/markdown-xwidget-p ()
  "Return non-nil when Markdown previews should use xwidget-webkit."
  (and my/markdown-use-xwidget
       (featurep 'xwidget-internal)
       (display-graphic-p)
       (require 'xwidget nil t)
       t))

(defun my/markdown-xwidget-buffer-p (buffer)
  "Return non-nil when BUFFER is a live xwidget-webkit session buffer."
  (and (buffer-live-p buffer)
       (eq (buffer-local-value 'major-mode buffer) 'xwidget-webkit-mode)
       (with-current-buffer buffer (xwidget-at (point-min)))
       t))

(defun my/markdown-xwidget-show (url &optional buffer)
  "Load URL in the xwidget-webkit BUFFER, creating a session if needed.
Reloading the same page keeps the scroll position.  Return the buffer
without displaying or selecting it."
  (if (my/markdown-xwidget-buffer-p buffer)
      (with-current-buffer buffer
        (let* ((session (xwidget-at (point-min)))
               (current (xwidget-webkit-uri session)))
          ;; Compare without the fragment, which in-page links add.
          (if (and current
                   (equal (car (split-string current "#"))
                          (car (split-string url "#"))))
              (xwidget-webkit-reload)
            (xwidget-webkit-goto-uri session url))))
    ;; `xwidget-webkit-new-session' takes over the selected window, so
    ;; undo that and let `display-buffer' decide where the preview goes.
    ;; It also records itself as the last session; keep that for the
    ;; user's own xwidget browsing.
    (let ((xwidget-webkit-last-session-buffer xwidget-webkit-last-session-buffer))
      (setq buffer (save-window-excursion
                     (xwidget-webkit-new-session url)
                     (current-buffer))))
    (bury-buffer buffer)
    ;; Killing the preview should not ask for confirmation.
    (set-xwidget-query-on-exit-flag
     (with-current-buffer buffer (xwidget-at (point-min))) nil))
  buffer)

(defun my/markdown-xwidget-browse-url (url &rest _)
  "Show URL in a window beside the current one, keeping focus on the editor.
Suitable for `browse-url-browser-function'.  The preview buffer is kept in
the variable named by `my/markdown-xwidget-slot'."
  (unless (string-match-p "\\`[A-Za-z][-A-Za-z0-9+.]*:" url)
    (setq url (browse-url-file-url (expand-file-name url))))
  (let ((buffer (my/markdown-xwidget-show url (symbol-value my/markdown-xwidget-slot))))
    (set my/markdown-xwidget-slot buffer)
    (display-buffer buffer my/markdown-xwidget-display-action)))

(defun my/markdown-xwidget-advice (orig-fun &rest args)
  "Call ORIG-FUN with `browse-url' routed to xwidget-webkit when possible."
  (let ((browse-url-browser-function
         (if (my/markdown-xwidget-p)
             #'my/markdown-xwidget-browse-url
           browse-url-browser-function))
        (my/markdown-xwidget-slot 'my/markdown-xwidget-buffer))
    (apply orig-fun args)))

(defvar my/markdown-preview-starting nil
  "Non-nil while the preview package is starting its servers.")

(defun my/markdown-xwidget-live-advice (orig-fun &rest args)
  "Open ORIG-FUN in this document's xwidget, or use the usual browser."
  ;; The package asks to open the page before its HTTP server starts.
  ;; The start advice opens it once both listeners are ready instead.
  (unless my/markdown-preview-starting
    (if (my/markdown-xwidget-p)
        (let ((browse-url-browser-function #'my/markdown-xwidget-browse-url)
              (my/markdown-xwidget-slot 'my/markdown-preview-xwidget-buffer))
          (apply orig-fun args))
      (apply orig-fun args))))

(defun my/markdown-preview-refresh (source)
  "Send the current SOURCE document to its live preview."
  (when (buffer-live-p source)
    (with-current-buffer source
      (when (and (bound-and-true-p markdown-preview-mode)
                 markdown-preview--uuid
                 (< (point-min) (point-max))
                 (websocket-openp markdown-preview--local-client))
        (if-let* ((window (get-buffer-window source t)))
            (with-selected-window window
              (markdown-preview--send-preview markdown-preview--uuid))
          ;; The package computes a scroll offset from the selected
          ;; window.  For a hidden source use a neutral scroll position.
          (cl-letf (((symbol-function 'window-start)
                     (lambda (&optional _) (point-min))))
            (save-excursion
              (goto-char (point-min))
              (markdown-preview--send-preview markdown-preview--uuid))))))))

(defun my/markdown-preview-stop-on-buffer-exit ()
  "Disable the live preview before its source buffer exits."
  (when (bound-and-true-p markdown-preview-mode)
    (markdown-preview-mode -1)))

(defun my/markdown-preview-start-advice (orig-fun &rest args)
  "Start ORIG-FUN with private refresh state, then open its preview."
  (make-local-variable 'markdown-preview--idle-timer)
  (markdown-preview--stop-idle-timer)
  (let ((my/markdown-preview-starting t))
    (apply orig-fun args))
  ;; Replace the package's timer, which reads whichever buffer happens
  ;; to be current when idle, with one tied to this source document.
  (markdown-preview--stop-idle-timer)
  (setq markdown-preview--idle-timer
        (run-with-idle-timer markdown-preview-delay-time t
                             #'my/markdown-preview-refresh (current-buffer)))
  (add-hook 'kill-buffer-hook #'my/markdown-preview-stop-on-buffer-exit nil t)
  (add-hook 'change-major-mode-hook #'my/markdown-preview-stop-on-buffer-exit nil t)
  (markdown-preview--open-browser-preview))

(defun my/markdown-preview-close-xwidget ()
  "Close the xwidget preview when `markdown-preview-mode' is turned off."
  (unless (bound-and-true-p markdown-preview-mode)
    (when (buffer-live-p my/markdown-preview-xwidget-buffer)
      (kill-buffer my/markdown-preview-xwidget-buffer))
    (setq my/markdown-preview-xwidget-buffer nil)))

(defun my/markdown-live-preview-window (file)
  "Preview FILE for `markdown-live-preview-mode' with xwidget-webkit.
Fall back to eww when xwidgets are unavailable."
  (if (my/markdown-xwidget-p)
      ;; Each source buffer keeps its own preview buffer.
      (my/markdown-xwidget-show (browse-url-file-url file)
                                markdown-live-preview-buffer)
    (markdown-live-preview-window-eww file)))

(defun my/markdown-follow-link-advice (orig-fun &rest args)
  "Open PDF files in browser instead of Emacs."
  (let ((url (markdown-link-url)))
    (if (and url (string-match-p "\\.pdf\\'" url))
        (browse-url (expand-file-name url))
      (apply orig-fun args))))

(defun my/markdown-preview-delete-page ()
  "Delete the generated `markdown-preview-mode' page."
  (when (file-name-absolute-p markdown-preview-file-name)
    (ignore-errors (delete-file markdown-preview-file-name))))

(defconst my/markdown-preview-uuid-js
  "
// Every preview shares one generated page, and the package bakes the UUID
// of the last started buffer into it.  Register with the UUID from this
// tab's URL instead, so each tab keeps showing its own buffer.
(function () {
  var uuid = new URLSearchParams(location.search).get('uuid');
  if (!uuid || !window.WebSocket) return;
  var prefix = 'MDPM-Register-UUID: ';
  var send = WebSocket.prototype.send;
  WebSocket.prototype.send = function (data) {
    if (typeof data === 'string' && data.indexOf(prefix) === 0) {
      data = prefix + uuid;
    }
    return send.call(this, data);
  };
})();
"
  "JavaScript that registers a preview tab with the UUID in its URL.")

(defconst my/markdown-css-resource-types
  '(("css" . "text/css;charset=utf-8")
    ("woff2" . "font/woff2") ("woff" . "font/woff")
    ("ttf" . "font/ttf") ("otf" . "font/otf")
    ("svg" . "image/svg+xml") ("png" . "image/png")
    ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg")
    ("gif" . "image/gif") ("webp" . "image/webp") ("avif" . "image/avif"))
  "Media types of the local files an inlined stylesheet may embed.")

(defconst my/markdown-css-reference-regexp
  (let ((quoted
         (rx (or (seq "\"" (group-n 1 (* (not (any "\"\\\n\r\f")))) "\"")
                 (seq "'" (group-n 2 (* (not (any "'\\\n\r\f")))) "'")))))
    (concat "\\_<url([ \t\r\n\f]*\\(?:" quoted
            "\\|\\(?3:[^\"'()\\\\ \t\r\n\f]+\\)\\)[ \t\r\n\f]*)"
            "\\|\\_<@import[ \t\r\n\f]+" quoted))
  "Regexp matching CSS url() and @import references.
Group 1, 2 or 3 holds a double-quoted, single-quoted or unquoted URL.")

(defun my/markdown-css-data-url (ref dir seen)
  "Return REF, relative to DIR, as a data: URL, or nil to keep REF.
Only relative references to existing files of a type listed in
`my/markdown-css-resource-types' are embedded.  Stylesheets are
embedded recursively, except those in SEEN, which would loop."
  (require 'url-util)
  (unless (string-match-p "\\`\\(?:[a-zA-Z][-+.a-zA-Z0-9]*:\\|[/#]\\)" ref)
    (let* ((query (string-match "[?#]" ref))
           (fragment (and (string-match "#.*" ref) (match-string 0 ref)))
           ;; Split before decoding so %23 remains part of the filename.
           (path (decode-coding-string
                  (url-unhex-string
                   (encode-coding-string (substring ref 0 query) 'utf-8))
                  'utf-8))
           (file (expand-file-name path dir))
           (type (cdr (assoc-string (or (file-name-extension file) "")
                                    my/markdown-css-resource-types t))))
      (when (and type (file-regular-p file)
                 (not (member (file-truename file) seen)))
        (concat "data:" type ";base64,"
                (base64-encode-string
                 (if (string-prefix-p "text/css" type)
                     (encode-coding-string
                      (my/markdown-css-embed file seen) 'utf-8)
                   (with-temp-buffer
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally file)
                     (buffer-string)))
                 t)
                fragment)))))

(defun my/markdown-css-embed (file &optional seen)
  "Return the CSS in FILE with its relative references embedded.
Inlined CSS resolves url() and @import against the page, not FILE, so
local fonts, images and imported stylesheets become data: URLs.  SEEN
lists the stylesheets already being embedded."
  (require 'css-mode)
  (let ((seen (cons (file-truename file) seen))
        (dir (file-name-directory (expand-file-name file))))
    (with-temp-buffer
      ;; Use CSS string/comment syntax without running major-mode hooks.
      (set-syntax-table css-mode-syntax-table)
      ;; CSS defaults to UTF-8; locale detection could pick e.g. CP949.
      (let ((coding-system-for-read 'utf-8-auto))
        (insert-file-contents file))
      (while (re-search-forward my/markdown-css-reference-regexp nil t)
        (unless (save-excursion
                  (save-match-data
                    (nth 8 (syntax-ppss (match-beginning 0)))))
          (let* ((group (cond ((match-beginning 1) 1)
                              ((match-beginning 2) 2)
                              (t 3)))
                 (url (save-match-data
                        (my/markdown-css-data-url (match-string group) dir seen))))
            (when url
              (replace-match url t t nil group)))))
      (buffer-string))))

(defun my/markdown-preview-stylesheet (style)
  "Return the `markdown-preview-stylesheets' entry for STYLE.
The preview page is served over HTTP and cannot link to local files,
so local stylesheets are inlined."
  (let ((css (plist-get style :css)))
    (if (file-name-absolute-p css)
        (concat "<style>\n" (my/markdown-css-embed css) "\n</style>")
      css)))

(defun my/markdown-preview-quote-template (fill &rest args)
  "Call FILL with the page's stylesheets and scripts quoted.
`markdown-preview--read-preview-template' inserts them with non-literal
`replace-match', which would eat backslashes such as CSS escapes."
  (let ((markdown-preview-stylesheets
         (mapcar #'replace-quote markdown-preview-stylesheets))
        (markdown-preview-script-oninit
         (replace-quote markdown-preview-script-oninit))
        (markdown-preview-script-onupdate
         (replace-quote markdown-preview-script-onupdate)))
    (apply fill args)))

(defun my/markdown-preview-apply-style (style)
  "Use STYLE in `markdown-preview-mode' pages.
When previews are running, rewrite the shared page so that reloading a
tab picks up STYLE, and return non-nil."
  (setq markdown-preview-stylesheets
        (list (my/markdown-preview-stylesheet style) (my/markdown-page-css style))
        markdown-preview-script-oninit
        (concat (my/markdown-scheme-js style)
                my/markdown-preview-uuid-js my/markdown-mermaid-js))
  (let ((uuid (catch 'found
                (maphash (lambda (uuid _buffer) (throw 'found uuid))
                         markdown-preview--preview-buffers))))
    (when uuid
      ;; The page does not depend on the buffer, so any running UUID works.
      (markdown-preview--read-preview-template uuid markdown-preview-file-name)
      t)))

(provide 'my-markdown)
;;; my-markdown.el ends here

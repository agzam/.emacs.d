;;; tests/lsp/lsp-tests.el --- lsp/autoload/lsp.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)

(load-module-file "modules/lsp/autoload/lsp.el")

(defvar lsp-mode nil)

(describe "lsp!"
  (it "defers lsp startup when lsp-mode is off"
    (let (called)
      (cl-letf (((symbol-function 'lsp-deferred) (lambda () (setq called t))))
        (with-temp-buffer
          (lsp!)
          (expect called :to-be t)))))

  (it "no-ops when lsp-mode is already on"
    (let (called)
      (cl-letf (((symbol-function 'lsp-deferred) (lambda () (setq called t))))
        (with-temp-buffer
          (setq-local lsp-mode t)
          (lsp!)
          (expect called :to-be nil))))))

(describe "lsp-completion-at-point-maybe"
  (it "returns nil outside lsp buffers without touching lsp"
    (let (called)
      (cl-letf (((symbol-function 'lsp-completion-at-point)
                 (lambda () (setq called t) 'capf)))
        (with-temp-buffer
          (expect (lsp-completion-at-point-maybe) :to-be nil)
          (expect called :to-be nil)))))

  (it "delegates in lsp buffers"
    (cl-letf (((symbol-function 'lsp-completion-at-point) (lambda () 'capf)))
      (with-temp-buffer
        (setq-local lsp-mode t)
        (expect (lsp-completion-at-point-maybe) :to-equal 'capf)))))

(describe "lsp lookup handlers"
  (it "definition handler shows xrefs and reports 'deferred"
    (let (shown req)
      (cl-letf (((symbol-function 'lsp-request)
                 (lambda (&rest args) (setq req args) '(loc)))
                ((symbol-function 'lsp--text-document-position-params)
                 (lambda () '(:pos t)))
                ((symbol-function 'lsp--locations-to-xref-items)
                 (lambda (loc) (cons 'xrefs loc)))
                ((symbol-function 'lsp-show-xrefs)
                 (lambda (&rest args) (setq shown args))))
        (expect (lsp-lookup-definition-handler) :to-equal 'deferred)
        (expect req :to-equal '("textDocument/definition" (:pos t)))
        (expect shown :to-equal '((xrefs loc) nil nil)))))

  (it "references handler asks for references and lists them as references"
    (let (shown method)
      (cl-letf (((symbol-function 'lsp-request)
                 (lambda (m _params) (setq method m) '(loc)))
                ((symbol-function 'lsp--text-document-position-params)
                 (lambda () '(:pos t)))
                ((symbol-function 'lsp-json-bool) (lambda (x) (if x t :json-false)))
                ((symbol-function 'lsp--locations-to-xref-items)
                 (lambda (loc) (cons 'xrefs loc)))
                ((symbol-function 'lsp-show-xrefs)
                 (lambda (&rest args) (setq shown args))))
        (lsp-lookup-references-handler)
        (expect method :to-equal "textDocument/references")
        (expect shown :to-equal '((xrefs loc) nil t)))))

  (it "definition handler returns nil when the server finds nothing"
    (cl-letf (((symbol-function 'lsp-request) (lambda (&rest _) nil))
              ((symbol-function 'lsp--text-document-position-params)
               (lambda () '(:pos t))))
      (expect (lsp-lookup-definition-handler) :to-be nil)))

  (it "references handler passes includeDeclaration through"
    (let (req)
      (cl-letf (((symbol-function 'lsp-request)
                 (lambda (_method params) (setq req params) '(loc)))
                ((symbol-function 'lsp--text-document-position-params)
                 (lambda () '(:pos t)))
                ((symbol-function 'lsp-json-bool) (lambda (x) (if x t :json-false)))
                ((symbol-function 'lsp--locations-to-xref-items) #'identity)
                ((symbol-function 'lsp-show-xrefs) #'ignore))
        (expect (lsp-lookup-references-handler t) :to-equal 'deferred)
        (expect (plist-get req :context) :to-equal '(:includeDeclaration t))))))

(describe "lsp-lookup-documentation"
  (it "shows the analyzer hover when lsp is live"
    (let (hover dash)
      (cl-letf (((symbol-function 'lsp-describe-thing-at-point) (lambda () (setq hover t)))
                ((symbol-function 'consult-dash-doc) (lambda (_) (setq dash t))))
        (let ((lsp-mode t))
          (expect (lsp-lookup-documentation "sym") :to-be 'deferred))
        (expect hover :to-be t)
        (expect dash :to-be nil))))

  (it "falls back to the offline docset search when there is no hover"
    (let (dash)
      (cl-letf (((symbol-function 'lsp-describe-thing-at-point)
                 (lambda () (user-error "No content at point.")))
                ((symbol-function 'consult-dash-doc) (lambda (id) (setq dash id))))
        (let ((lsp-mode t))
          (lsp-lookup-documentation "sym"))
        (expect dash :to-equal "sym"))))

  (it "uses the docset search when lsp is off in the buffer"
    (let (dash)
      (cl-letf (((symbol-function 'consult-dash-doc) (lambda (id) (setq dash id))))
        (with-temp-buffer
          (setq-local lsp-mode nil)
          (lsp-lookup-documentation "sym"))
        (expect dash :to-equal "sym")))))

(describe "lsp-command-map-dispatch"
  (it "loads lsp-mode and installs the transient map"
    (let (armed required)
      (defvar lsp-command-map)
      (let ((lsp-command-map (make-sparse-keymap)))
        (cl-letf (((symbol-function 'require)
                   (lambda (f &rest _) (push f required) t))
                  ((symbol-function 'set-transient-map)
                   (lambda (map &rest _) (setq armed map))))
          (lsp-command-map-dispatch))
        (expect required :to-equal '(lsp-mode))
        (expect armed :to-be lsp-command-map)))))

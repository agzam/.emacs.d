;;; tests/ai/gptel-copilot-tests.el --- ai/autoload/gptel-copilot.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'spec-test)

;; gptel is absent from the batch tier; stub the parts the module touches.
(cl-defstruct (gptel-backend (:constructor gptel--make-backend))
  name host header protocol stream endpoint key models url request-params curl-args)
(cl-defstruct (gptel-openai (:include gptel-backend)
                            (:constructor gptel--make-openai)))
(cl-defstruct (gptel--gh (:include gptel-openai)
                         (:constructor gptel--make-gh))
  token github-token sessionid machineid responses-backend)
;; Special, so the module binds it dynamically, yet unbound: other suites
;; read a bound `gptel-backend' as a loaded gptel.
(defvar gptel-backend nil)
(makunbound 'gptel-backend)
(defvar gptel--known-backends nil)
(defvar gptel-gh-github-token-file "/nonexistent/github-token")
(defvar gptel--gh-models
  '((copilot-test-known :description "Bundled description"
                        :capabilities (url responses-api)
                        :input-cost 5 :output-cost 30 :cutoff-date "2026-02")))
(defun gptel-oauth--read-token (_file) nil)
(defun gptel--gh-auth () nil)
(defun gptel--process-models (models)
  ;; Mirrors upstream: a (NAME . PLIST) pair overwrites NAME's whole plist.
  (mapcar (lambda (model)
            (if (consp model)
                (progn (setf (symbol-plist (car model)) (cdr model))
                       (car model))
              model))
          models))
(provide 'gptel)
(provide 'gptel-gh)
(load-module-file "modules/ai/autoload/gptel-copilot.el")

(defun copilot-tests--entry (id &rest props)
  "A Copilot catalog entry for ID; PROPS override its default fields."
  (append props
          (list :id id :name (upcase id)
                :model_picker_enabled t
                :supported_endpoints '("/chat/completions")
                :capabilities '(:limits (:max_context_window_tokens 200000
                                         :vision (:supported_media_types ("image/png")))
                                :supports (:tool_calls t :vision t)))))

(defun copilot-tests--response (status body)
  "A buffer shaped like the one `url-retrieve-synchronously' returns."
  (with-current-buffer (generate-new-buffer " *copilot-tests-response*")
    (insert (format "HTTP/1.1 %d X\n\n" status))
    (setq-local url-http-end-of-headers (point-marker))
    (setq-local url-http-response-status status)
    (insert body)
    (current-buffer)))

(describe "gptel-copilot--model-specs"
  (it "drops the entries Copilot's own picker hides"
    (expect (mapcar #'car
                    (gptel-copilot--model-specs
                     (list :data
                           (list (copilot-tests--entry "shown")
                                 (copilot-tests--entry "internal"
                                                       :model_picker_enabled :json-false)
                                 (copilot-tests--entry "off-plan"
                                                       :policy '(:state "disabled"))))))
            :to-equal '(shown)))

  (it "keeps an entry waiting for consent or without a picker flag"
    ;; an unconfigured policy works once the terms are accepted
    (expect (mapcar #'car
                    (gptel-copilot--model-specs
                     (list :data
                           (list (copilot-tests--entry "consent"
                                                       :policy '(:state "unconfigured"))
                                 (copilot-tests--entry "unflagged"
                                                       :model_picker_enabled nil)))))
            :to-equal '(consent unflagged))))

(describe "gptel-copilot--model-spec"
  (it "routes a model served only on /responses through the responses API"
    (expect (plist-get (cdr (gptel-copilot--model-spec
                             (copilot-tests--entry
                              "resp" :supported_endpoints '("/responses" "ws:/responses"))))
                       :capabilities)
            :to-contain 'responses-api))

  (it "keeps a /chat/completions model off the responses API"
    (expect (plist-get (cdr (gptel-copilot--model-spec
                             (copilot-tests--entry
                              "chat" :supported_endpoints '("/v1/messages" "/chat/completions"))))
                       :capabilities)
            :not :to-contain 'responses-api))

  (it "reads media, tools and structured output from the supports flags"
    (let ((spec (cdr (gptel-copilot--model-spec
                      (copilot-tests--entry
                       "full" :capabilities
                       '(:limits (:max_context_window_tokens 400000
                                  :vision (:supported_media_types
                                           ("image/png" "application/pdf")))
                         :supports (:tool_calls t :vision t :structured_outputs t)))))))
      (expect (plist-get spec :capabilities) :to-equal '(media tool-use json))
      (expect (plist-get spec :mime-types) :to-equal '("image/png" "application/pdf"))
      (expect (plist-get spec :context-window) :to-be 400)))

  (it "claims nothing a false flag denies"
    ;; JSON false parses to :json-false, which is non-nil
    (let ((spec (cdr (gptel-copilot--model-spec
                      (copilot-tests--entry
                       "bare" :capabilities
                       '(:supports (:tool_calls :json-false :vision :json-false)))))))
      (expect (plist-get spec :capabilities) :to-be nil)
      (expect (plist-get spec :context-window) :to-be nil)))

  (it "describes an unknown model by its catalog name"
    (let ((spec (cdr (gptel-copilot--model-spec (copilot-tests--entry "gpt-new")))))
      (expect (plist-get spec :description) :to-equal "GPT-NEW")
      (expect (plist-get spec :input-cost) :to-be nil)))

  (it "lends a known model gptel's description and prices, not its capabilities"
    (let ((spec (cdr (gptel-copilot--model-spec
                      (copilot-tests--entry "copilot-test-known")))))
      (expect (plist-get spec :description) :to-equal "Bundled description")
      (expect (plist-get spec :input-cost) :to-be 5)
      (expect (plist-get spec :cutoff-date) :to-equal "2026-02")
      (expect (plist-get spec :capabilities) :to-equal '(media tool-use)))))

(describe "gptel-copilot-update-models"
  (let (copilot other)
    (before-each
      (setq copilot (gptel--make-gh :name "Copilot-test" :models '(copilot-test-old))
            other (gptel--make-backend :name "Other-test" :models '(copilot-test-shared)))
      (setf (symbol-plist 'copilot-test-shared) '(:request-params (:thinking t)))
      (push (cons "Copilot-test" copilot) gptel--known-backends)
      (push (cons "Other-test" other) gptel--known-backends))

    (after-each
      (dolist (model '(copilot-test-shared copilot-test-new))
        (setf (symbol-plist model) nil))
      (setq gptel--known-backends
            (cl-remove-if (lambda (entry)
                            (member (car entry) '("Copilot-test" "Other-test")))
                          gptel--known-backends)))

    (it "replaces the backend's models with the catalog's"
      (spy-on 'gptel-copilot--fetch-models
              :and-return-value '((copilot-test-new :description "new")))
      (gptel-copilot-update-models copilot)
      (expect (gptel-backend-models copilot) :to-equal '(copilot-test-new))
      (expect (get 'copilot-test-new :description) :to-equal "new"))

    (it "leaves the metadata of a model another backend lists"
      ;; the plist lives on the shared symbol; replacing it would strip the
      ;; other backend's request params
      (spy-on 'gptel-copilot--fetch-models
              :and-return-value '((copilot-test-shared :description "copilot")))
      (gptel-copilot-update-models copilot)
      (expect (gptel-backend-models copilot) :to-equal '(copilot-test-shared))
      (expect (symbol-plist 'copilot-test-shared)
              :to-equal '(:request-params (:thinking t))))

    (it "keeps the current models when the catalog is out of reach"
      (spy-on 'gptel-copilot--fetch-models :and-return-value nil)
      (expect (gptel-copilot-update-models copilot) :to-be nil)
      (expect (gptel-backend-models copilot) :to-equal '(copilot-test-old)))))

(describe "gptel-copilot--fetch-models"
  :var (backend)
  ;; fresh each spec: a session token left on a shared backend would answer
  ;; for a mutant that skips `gptel--gh-auth'
  (before-each
    (setq backend (gptel--make-gh :name "Copilot-test"
                                  :protocol "https" :host "copilot.test")))
  (progn
    (it "never starts a login"
      (spy-on 'gptel--gh-auth)
      (spy-on 'url-retrieve-synchronously)
      (expect (gptel-copilot--fetch-models backend) :to-be nil)
      (expect 'gptel--gh-auth :not :to-have-been-called)
      (expect 'url-retrieve-synchronously :not :to-have-been-called))

    (it "asks the backend's host with the session token and integration id"
      ;; Copilot answers 400 to a bearer token without an integration id
      (let (seen-args seen-method seen-headers)
        (spy-on 'gptel-oauth--read-token :and-return-value "github-token")
        (spy-on 'gptel--gh-auth :and-call-fake
                (lambda ()
                  (setf (gptel--gh-token gptel-backend) '(:token "session"))))
        (spy-on 'url-retrieve-synchronously :and-call-fake
                (lambda (&rest args)
                  (setq seen-args args
                        seen-method url-request-method
                        seen-headers url-request-extra-headers)
                  (copilot-tests--response
                   200 "{\"data\":[{\"id\":\"gpt-new\",\"name\":\"GPT New\"}]}")))
        (expect (mapcar #'car (gptel-copilot--fetch-models backend))
                :to-equal '(gpt-new))
        (expect seen-args :to-equal '("https://copilot.test/models" t nil 10))
        (expect seen-method :to-equal "GET")
        (expect (alist-get "authorization" seen-headers nil nil #'equal)
                :to-equal "Bearer session")
        (expect (alist-get "copilot-integration-id" seen-headers nil nil #'equal)
                :to-equal "vscode-chat")))

    (it "reads a JSON null as nil"
      (spy-on 'gptel-oauth--read-token :and-return-value "github-token")
      (spy-on 'gptel--gh-auth)
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (&rest _)
                (copilot-tests--response 200 "{\"data\":[{\"id\":\"gpt-new\",\"name\":null}]}")))
      (expect (gptel-copilot--fetch-models backend)
              :to-equal '((gpt-new :description nil :capabilities nil :mime-types nil
                                   :context-window nil :input-cost nil :output-cost nil
                                   :cutoff-date nil))))

    (it "warns and returns nil on an HTTP error"
      (spy-on 'gptel-oauth--read-token :and-return-value "github-token")
      (spy-on 'gptel--gh-auth)
      (spy-on 'display-warning :and-return-value 'warned)
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (&rest _) (copilot-tests--response 401 "{}")))
      (expect (gptel-copilot--fetch-models backend) :to-be nil)
      (expect (spy-calls-args-for 'display-warning 0)
              :to-equal '(gptel-copilot "Could not refresh Copilot models: HTTP 401"
                                        :warning)))))

(s/def :copilot/id stringp)
(s/def :copilot/name stringp)
(s/def :copilot/model_picker_enabled '(t :json-false))
(s/def :copilot.policy/state '("enabled" "disabled" "unconfigured"))
(s/def :copilot/policy (s/keys :req-un [:copilot.policy/state]))
(s/def :copilot/supported_endpoints
  (s/coll-of '("/chat/completions" "/responses" "ws:/responses" "/v1/messages") :kind listp))
(s/def :copilot.supports/vision '(t :json-false))
(s/def :copilot.supports/tool_calls '(t :json-false))
(s/def :copilot.supports/structured_outputs '(t :json-false))
(s/def :copilot/supports
  (s/keys :opt-un [:copilot.supports/vision :copilot.supports/tool_calls
                   :copilot.supports/structured_outputs]))
(s/def :copilot.vision/supported_media_types (s/coll-of stringp :kind listp))
(s/def :copilot.limits/vision (s/keys :opt-un [:copilot.vision/supported_media_types]))
(s/def :copilot.limits/max_context_window_tokens natnump)
(s/def :copilot/limits
  (s/keys :opt-un [:copilot.limits/max_context_window_tokens :copilot.limits/vision]))
(s/def :copilot/capabilities (s/keys :opt-un [:copilot/limits :copilot/supports]))
(s/def :copilot/entry
  (s/keys :req-un [:copilot/id]
          :opt-un [:copilot/name :copilot/model_picker_enabled :copilot/policy
                   :copilot/supported_endpoints :copilot/capabilities]))

(s/def :gptel.model/capabilities
  (s/coll-of '(media tool-use json responses-api) :kind listp :distinct t))
(s/def :gptel.model/context-window (s/nilable natnump))
(s/def :gptel.model/props
  (s/keys :opt-un [:gptel.model/capabilities :gptel.model/context-window]))
(s/def :gptel/model-spec
  (s/and consp
         (lambda (%) (symbolp (car %)))
         (lambda (%) (s/valid? :gptel.model/props (cdr %)))))

(s/fdef gptel-copilot--model-spec
  :args (s/cat :entry :copilot/entry)
  :ret :gptel/model-spec
  :fn (lambda (%)
        (eq (car (plist-get % :ret))
            (intern (plist-get (map-nested-elt % '(:args :entry)) :id)))))

(describe "gptel-copilot catalog contract"
  (it "builds the test fixtures to the catalog spec"
    (expect (copilot-tests--entry "x" :policy '(:state "disabled"))
            :to-conform-to :copilot/entry))

  (it "turns any catalog entry into a model spec"
    (stest/checking 'gptel-copilot--model-spec
                    '(:spec-test-check/opts (:num-tests 100))))

  (it "keeps exactly the entries neither switched off nor disabled by policy"
    (tc/checking "visible entries" (:num-tests 100 :max-size 10)
      [flags (gen/list (gen/tuple (gen/elements '(t nil :json-false))
                                  (gen/elements '(nil "enabled" "disabled" "unconfigured"))))]
      (let* ((entries (seq-map-indexed
                       (lambda (flag i)
                         (append (list :id (format "m%d" i) :model_picker_enabled (seq-elt flag 0))
                                 (and (seq-elt flag 1) (list :policy (list :state (seq-elt flag 1))))))
                       flags))
             (shown (seq-filter (lambda (entry)
                                  (not (or (eq :json-false (plist-get entry :model_picker_enabled))
                                           (equal "disabled"
                                                  (plist-get (plist-get entry :policy) :state)))))
                                entries)))
        (expect (mapcar #'car (gptel-copilot--model-specs (list :data entries)))
                :to-equal (mapcar (lambda (entry) (intern (plist-get entry :id))) shown))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

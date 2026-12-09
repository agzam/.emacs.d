;;; tests/ai/gptel-anthropic-oauth-tests.el --- OAuth gptel specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'spec-test)

;; Keep these tests independent of the asynchronously installed gptel package.
(cl-defstruct (gptel-backend (:constructor gptel--make-backend))
  name host header protocol stream endpoint key models url request-params curl-args)
(cl-defstruct (gptel-anthropic (:include gptel-backend)
                               (:constructor gptel--make-anthropic)))
(cl-defgeneric gptel--request-data (backend prompts))
(defvar gptel--known-backends nil)
(defconst gptel--anthropic-models
  (let ((model 'claude-sonnet-5))
    (setf (symbol-plist model)
          '(:description "The best combination of speed and intelligence"))
    (list model)))
(defun gptel--process-models (models)
  ;; Mirrors upstream: a (NAME . PLIST) pair overwrites NAME's whole plist.
  (mapcar (lambda (model)
            (if (consp model)
                (progn (setf (symbol-plist (car model)) (cdr model))
                       (car model))
              model))
          models))
(provide 'gptel)
(provide 'gptel-anthropic)
(load-module-file "modules/ai/gptel-anthropic-oauth/gptel-anthropic-oauth.el")

(defun oauth-tests--response (status body)
  "A buffer shaped like the one `url-retrieve-synchronously' returns.
Point stays at its end, where the code under test must not read from."
  (with-current-buffer (generate-new-buffer " *oauth-tests-response*")
    (insert (format "HTTP/1.1 %d X\nContent-Type: application/json\n\n%s" status body))
    (setq-local url-http-response-status status)
    (current-buffer)))

(defun oauth-tests--kill-responses ()
  "Kill the response buffers a spec left behind."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p " *oauth-tests-response*" (buffer-name buffer))
      (kill-buffer buffer))))

(defmacro oauth-tests--with-cache (&rest body)
  "Run BODY with an empty token cache over a fresh cache dir."
  (declare (indent 0))
  `(let* ((gptel-anthropic-oauth-cache-dir
           (file-name-as-directory (file-truename (make-temp-file "oauth-tests" t))))
          (gptel-anthropic-oauth--token-cache nil)
          (dir gptel-anthropic-oauth-cache-dir))
     (unwind-protect (progn ,@body)
       (delete-directory dir t))))

(defun oauth-tests--seconds-left (time)
  "Whole seconds from now until TIME."
  (round (float-time (time-subtract time nil))))

(defconst oauth-tests--token-answer
  "{\"access_token\":\"new-access\",\"refresh_token\":\"new-refresh\",\"expires_in\":7200,\"token_type\":\"Bearer\"}"
  "A token endpoint answer, as Anthropic sends it.")

;; challenge from: printf %s VERIFIER | openssl dgst -sha256 -binary | base64,
;; then + to -, / to _ and the = dropped
(defconst oauth-tests--rfc-verifier "dBjftJeZ4CVP-mB92K27uhbUJU1p1r_wW1gFWFRf2Z1")
(defconst oauth-tests--rfc-challenge "9nBNNq6CQlHBuOMX8J5p1065zSvGtRnp8IQIFeRkq6g")

(s/def :anthropic.token/access_token stringp)
(s/def :anthropic.token/refresh_token stringp)
(s/def :anthropic.token/expires_in natnump)
(s/def :anthropic.token/answer
  (s/keys :req-un [:anthropic.token/access_token :anthropic.token/expires_in]
          :opt-un [:anthropic.token/refresh_token]))
(s/def :anthropic.token/time
  (lambda (%) (and (consp %) (integerp (ignore-errors (time-convert % 'integer))))))
(s/def :anthropic.token/cache
  (s/cat :access stringp :refresh (s/nilable stringp)
         :expiry (s/nilable :anthropic.token/time)))

(s/def :anthropic.model/description stringp)
(s/def :anthropic.model/capabilities (s/coll-of symbolp))
(s/def :anthropic.model/mime-types (s/coll-of stringp))
(s/def :anthropic.model/context-window natnump)
(s/def :anthropic.model/props
  (s/keys :req-un [:anthropic.model/description]
          :opt-un [:anthropic.model/capabilities :anthropic.model/mime-types
                   :anthropic.model/context-window]))
(s/def :anthropic/model-spec
  (s/and consp
         (lambda (%) (symbolp (car %)))
         (lambda (%) (s/valid? :anthropic.model/props (cdr %)))))

(s/fdef gptel-anthropic-oauth--model-version
  :args (s/cat :model (s/or :symbol symbolp :string stringp))
  :ret (s/nilable (s/and consp
                         (lambda (%) (natnump (car %)))
                         (lambda (%) (natnump (cdr %))))))

(describe "gptel-anthropic-oauth model discovery"
  (it "converts API models and preserves known metadata"
    (let ((models
           (gptel-anthropic-oauth--model-specs
            '((data . [((id . "claude-sonnet-5")
                        (display_name . "Claude Sonnet 5"))
                       ((id . "claude-new-20260807")
                        (display_name . "Claude New"))])))))
      (expect (mapcar #'car models)
              :to-equal '(claude-sonnet-5 claude-new-20260807))
      (expect (plist-get (cdr (car models)) :description)
              :to-equal "The best combination of speed and intelligence")
      (expect (plist-get (cdr (cadr models)) :description)
              :to-equal "Claude New")))

  (it "accepts unprocessed bundled model metadata"
    (let* ((gptel--anthropic-models
            '((claude-opus-4-8 :description "Most capable model")))
           (models
            (gptel-anthropic-oauth--model-specs
             '((data . [((id . "claude-opus-4-8"))])))))
      (expect (plist-get (cdr (car models)) :description)
              :to-equal "Most capable model")))

  (it "asks for every model in one page with the OAuth headers"
    ;; the endpoint pages at 20 models by default and reports has_more
    (let (seen response)
      (spy-on 'gptel-anthropic-oauth--cached-token :and-return-value "token")
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (&rest args)
                (setq seen (list args url-request-method url-request-extra-headers)
                      response (oauth-tests--response
                                200 "{\"data\":[{\"id\":\"claude-x-9\"}]}"))))
      (expect (mapcar #'car (gptel-anthropic-oauth--fetch-models))
              :to-equal '(claude-x-9))
      (pcase-let ((`(,args ,method ,headers) seen))
        (expect (car args) :to-match "[?&]limit=1000\\'")
        (expect args :to-equal (list gptel-anthropic-oauth--models-url nil nil 10))
        (expect method :to-equal "GET")
        (expect headers :to-equal '(("Authorization" . "Bearer token")
                                    ("anthropic-version" . "2023-06-01")
                                    ("anthropic-beta" . "oauth-2025-04-20"))))
      (expect (buffer-live-p response) :to-be nil)))

  (it "accepts any 2xx status"
    (spy-on 'gptel-anthropic-oauth--cached-token :and-return-value "token")
    (spy-on 'url-retrieve-synchronously :and-call-fake
            (lambda (&rest _)
              (oauth-tests--response 299 "{\"data\":[{\"id\":\"claude-x-9\"}]}")))
    (expect (mapcar #'car (gptel-anthropic-oauth--fetch-models))
            :to-equal '(claude-x-9)))

  (it "warns and returns nil on a status of 300 and up"
    (spy-on 'gptel-anthropic-oauth--cached-token :and-return-value "token")
    (spy-on 'display-warning :and-return-value 'warned)
    (spy-on 'url-retrieve-synchronously :and-call-fake
            (lambda (&rest _)
              (oauth-tests--response 300 "{\"data\":[{\"id\":\"claude-x-9\"}]}")))
    (expect (gptel-anthropic-oauth--fetch-models) :to-be nil)
    (expect (spy-calls-args-for 'display-warning 0)
            :to-equal '(gptel-anthropic-oauth
                        "Could not refresh Claude models: HTTP 300" :warning)))

  (it "warns about an answer without a header terminator"
    (spy-on 'gptel-anthropic-oauth--cached-token :and-return-value "token")
    (spy-on 'display-warning :and-return-value 'warned)
    (spy-on 'url-retrieve-synchronously :and-call-fake
            (lambda (&rest _)
              (with-current-buffer (generate-new-buffer " *oauth-tests-response*")
                (insert "HTTP/1.1 200 X\n{\"data\":[{\"id\":\"claude-x-9\"}]}")
                (setq-local url-http-response-status 200)
                (current-buffer))))
    (expect (gptel-anthropic-oauth--fetch-models) :to-be nil)
    (expect (cadr (spy-calls-args-for 'display-warning 0))
            :to-equal "Could not refresh Claude models: Malformed response headers"))

  (it "asks nothing without a cached token"
    (spy-on 'gptel-anthropic-oauth--cached-token :and-return-value nil)
    (spy-on 'url-retrieve-synchronously)
    (expect (gptel-anthropic-oauth--fetch-models) :to-be nil)
    (expect 'url-retrieve-synchronously :not :to-have-been-called))

  (it "describes an unknown model with Claude's shared capabilities"
    (let ((spec (cdr (car (gptel-anthropic-oauth--model-specs
                           '((data . [((id . "claude-new-1"))])))))))
      (expect spec :to-equal
              '(:description "claude-new-1"
                :capabilities (media tool-use cache)
                :mime-types ("image/jpeg" "image/png" "image/gif" "image/webp"
                             "application/pdf")
                :context-window 200))))

  (it "sorts any answer newest name first, one entry per id"
    (tc/checking "model specs" (:num-tests 50 :max-size 10)
      [ids (gen/list (gen/not-empty gen/string-alphanumeric))
       string-keys gen/boolean]
      (let* ((key (lambda (k) (if string-keys (symbol-name k) k)))
             (response
              (list (cons (funcall key 'data)
                          (vconcat (mapcar (lambda (id) (list (cons (funcall key 'id) id)))
                                           ids)))))
             (specs (gptel-anthropic-oauth--model-specs response))
             (names (mapcar (lambda (spec) (symbol-name (car spec))) specs)))
        (expect (sort (copy-sequence names) #'string<)
                :to-equal (sort (copy-sequence ids) #'string<))
        (expect (cl-loop for (a b) on names while b thereis (string< a b))
                :to-be nil)
        (dolist (spec specs)
          (expect spec :to-conform-to :anthropic/model-spec)))))

  (it "replaces a backend's models with the discovered ones"
    (let ((backend (gptel-make-anthropic-oauth
                    "OAuth-test" :models '(claude-old))))
      (unwind-protect
          (progn
            (spy-on 'gptel-anthropic-oauth--fetch-models
                    :and-return-value '((claude-new :description "new")))
            (expect (gptel-anthropic-oauth-update-models backend)
                    :to-equal '(claude-new))
            (expect (gptel-backend-models backend)
                    :to-equal '(claude-new)))
        (setf (symbol-plist 'claude-new) nil)
        (setq gptel--known-backends
              (cl-remove-if
               (lambda (entry) (equal (car entry) "OAuth-test"))
               gptel--known-backends)))))

  (it "keeps a backend's models when discovery fails"
    (let ((backend (gptel-make-anthropic-oauth
                    "OAuth-test" :models '(claude-old))))
      (unwind-protect
          (progn
            (spy-on 'gptel-anthropic-oauth--fetch-models :and-return-value nil)
            (expect (gptel-anthropic-oauth-update-models backend) :to-be nil)
            (expect (gptel-backend-models backend)
                    :to-equal '(claude-old)))
        (setq gptel--known-backends
              (cl-remove-if
               (lambda (entry) (equal (car entry) "OAuth-test"))
               gptel--known-backends))))))

(describe "gptel-anthropic-oauth--model-version"
  (it "reads major and minor"
    (expect (gptel-anthropic-oauth--model-version 'claude-opus-4-7)
            :to-equal '(4 . 7)))

  (it "defaults a bare major version to minor zero"
    (expect (gptel-anthropic-oauth--model-version 'claude-opus-5)
            :to-equal '(5 . 0)))

  (it "ignores a trailing release date"
    (expect (gptel-anthropic-oauth--model-version 'claude-opus-4-5-20251101)
            :to-equal '(4 . 5)))

  (it "accepts a string as well as a symbol"
    (expect (gptel-anthropic-oauth--model-version "claude-sonnet-4-6")
            :to-equal '(4 . 6)))

  (it "returns nil for an unrecognized name"
    (expect (gptel-anthropic-oauth--model-version 'gpt-5) :to-be nil)))

(describe "gptel-anthropic-oauth--adaptive-thinking-p"
  ;; Every expectation here was measured against api.anthropic.com: the
  ;; rejected models answer `adaptive' with "adaptive thinking is not
  ;; supported on this model".
  (it "accepts models from 4.6 up"
    (dolist (model '(claude-opus-5 claude-sonnet-5 claude-opus-4-8
                     claude-opus-4-7 claude-opus-4-6 claude-sonnet-4-6))
      (expect (gptel-anthropic-oauth--adaptive-thinking-p model)
              :to-be-truthy)))

  (it "rejects models below 4.6"
    (dolist (model '(claude-opus-4-5-20251101 claude-sonnet-4-5-20250929
                     claude-haiku-4-5-20251001 claude-opus-4-20250514))
      (expect (gptel-anthropic-oauth--adaptive-thinking-p model) :to-be nil)))

  (it "rejects an unparsable model name"
    (expect (gptel-anthropic-oauth--adaptive-thinking-p 'mystery-model)
            :to-be nil)))

(describe "gptel-anthropic-oauth--annotate-thinking"
  (it "adds thinking params to an eligible model"
    (let ((models (gptel-anthropic-oauth--annotate-thinking
                   '((claude-opus-5 :description "new")))))
      (expect (plist-get (cdr (car models)) :request-params)
              :to-equal '(:thinking (:type "adaptive" :display "summarized")))))

  (it "keeps the other properties of an annotated model"
    ;; `gptel--process-models' overwrites the whole symbol plist, so dropping
    ;; them here would silently strip every capability.
    (let ((models (gptel-anthropic-oauth--annotate-thinking
                   '((claude-opus-5 :description "new"
                                    :capabilities (media tool-use cache))))))
      (expect (plist-get (cdr (car models)) :description) :to-equal "new")
      (expect (plist-get (cdr (car models)) :capabilities)
              :to-equal '(media tool-use cache))))

  (it "leaves an ineligible model untouched"
    (expect (gptel-anthropic-oauth--annotate-thinking
             '((claude-sonnet-4-5-20250929 :description "old")))
            :to-equal '((claude-sonnet-4-5-20250929 :description "old"))))

  (it "annotates a bare symbol, carrying its existing plist"
    (let* ((model 'claude-opus-4-7-test)
           (_ (setf (symbol-plist model) '(:description "kept")))
           (models (gptel-anthropic-oauth--annotate-thinking (list model))))
      (expect (plist-get (cdr (car models)) :description) :to-equal "kept")
      (expect (plist-get (cdr (car models)) :request-params) :to-be-truthy)))

  (it "does not mutate the plist it was given"
    (let* ((spec (list (cons 'claude-opus-5 (list :description "new"))))
           (_ (gptel-anthropic-oauth--annotate-thinking spec)))
      (expect (plist-get (cdr (car spec)) :request-params) :to-be nil)))

  (it "accepts every slot the gptel-backend setter passes when rebuilding"
    (let ((backend (gptel-make-anthropic-oauth
                    "OAuth-rebuild-test"
                    :protocol "https" :host "api.anthropic.com"
                    :endpoint "/v1/messages" :header #'ignore :key nil
                    :models '(claude-sonnet-4-5-20250929) :stream t
                    :curl-args nil :request-params nil)))
      (unwind-protect
          (progn
            (expect (gptel-backend-stream backend) :to-be t)
            (expect (gptel-backend-models backend)
                    :to-equal '(claude-sonnet-4-5-20250929)))
        (setq gptel--known-backends
              (cl-remove-if
               (lambda (entry) (equal (car entry) "OAuth-rebuild-test"))
               gptel--known-backends)))))

  (it "reaches the models of a newly built backend"
    (let ((backend (gptel-make-anthropic-oauth
                    "OAuth-thinking-test"
                    :models '((claude-opus-5 :description "new")
                              (claude-sonnet-4-5-20250929 :description "old")))))
      (unwind-protect
          (progn
            (expect (get 'claude-opus-5 :request-params)
                    :to-equal '(:thinking (:type "adaptive" :display "summarized")))
            (expect (get 'claude-sonnet-4-5-20250929 :request-params) :to-be nil)
            (expect (gptel-backend-models backend)
                    :to-equal '(claude-opus-5 claude-sonnet-4-5-20250929)))
        (setf (symbol-plist 'claude-opus-5) nil)
        (setf (symbol-plist 'claude-sonnet-4-5-20250929) nil)
        (setq gptel--known-backends
              (cl-remove-if
               (lambda (entry) (equal (car entry) "OAuth-thinking-test"))
               gptel--known-backends))))))

(describe "gptel-anthropic-oauth model version contract"
  (it "parses a name built from family, version and date"
    (tc/checking "version round trip" (:num-tests 100 :max-size 20)
      [family (gen/elements '("opus" "sonnet" "haiku" "fable"))
       major (gen/choose 0 99)
       minor (gen/one-of [(gen/return nil) (gen/choose 0 99)])
       date (gen/elements '(nil "20251101"))]
      (let ((name (string-join
                   (delq nil (list "claude" family (number-to-string major)
                                   (and minor (number-to-string minor)) date))
                   "-")))
        (expect (gptel-anthropic-oauth--model-version name)
                :to-equal (cons major (or minor 0))))))

  (it "gates adaptive thinking like a version-list comparison with 4.6"
    (tc/checking "adaptive gate" (:num-tests 100 :max-size 20)
      [major (gen/choose 0 9) minor (gen/choose 0 12)]
      (expect (and (gptel-anthropic-oauth--adaptive-thinking-p
                    (format "claude-opus-%d-%d" major minor))
                   t)
              :to-equal (not (version-list-< (list major minor) '(4 6))))))

  (it "meets its fdef on any symbol or string"
    (stest/checking 'gptel-anthropic-oauth--model-version
                    '(:spec-test-check/opts (:num-tests 100)))))

(describe "gptel-anthropic-oauth--json-value"
  (it "reads a symbol key"
    (expect (gptel-anthropic-oauth--json-value 'id '((id . "a"))) :to-equal "a"))

  (it "reads a string key"
    (expect (gptel-anthropic-oauth--json-value 'id '(("id" . "a"))) :to-equal "a"))

  (it "is nil for a missing key"
    (expect (gptel-anthropic-oauth--json-value 'id '(("name" . "a"))) :to-be nil)))

(describe "gptel-anthropic-oauth PKCE"
  (it "base64url-encodes any bytes reversibly into the URL-safe alphabet"
    (tc/checking "base64url" (:num-tests 100 :max-size 20)
      [bytes (gen/list (gen/choose 0 255))]
      (let* ((input (apply #'unibyte-string bytes))
             (encoded (gptel-anthropic-oauth--base64url-encode input)))
        (expect encoded :to-match "\\`[A-Za-z0-9_-]*\\'")
        (expect (base64-decode-string encoded t) :to-equal input))))

  (it "swaps the two non-URL characters and drops the padding"
    ;; standard base64 of these bytes is "+/8="
    (expect (gptel-anthropic-oauth--base64url-encode (unibyte-string #xfb #xff))
            :to-equal "-_8"))

  (it "keeps a long encoding on one line"
    (expect (gptel-anthropic-oauth--base64url-encode (make-string 64 ?a))
            :to-match "\\`[A-Za-z0-9_-]+\\'"))

  (it "derives the challenge openssl derives"
    (expect (gptel-anthropic-oauth--generate-challenge oauth-tests--rfc-verifier)
            :to-equal oauth-tests--rfc-challenge))

  (it "makes a fresh 128-character verifier of unreserved characters"
    (let ((one (gptel-anthropic-oauth--generate-verifier))
          (two (gptel-anthropic-oauth--generate-verifier)))
      (expect (length one) :to-be 128)
      (expect one :to-match "\\`[A-Za-z0-9._~-]+\\'")
      (expect one :not :to-equal two))))

(describe "gptel-anthropic-oauth token storage"
  (it "creates the cache dir private to the user"
    (oauth-tests--with-cache
      (let ((gptel-anthropic-oauth-cache-dir (expand-file-name "a/b/" dir)))
        (gptel-anthropic-oauth--ensure-cache-dir)
        (expect (file-directory-p gptel-anthropic-oauth-cache-dir) :to-be t)
        (expect (file-modes gptel-anthropic-oauth-cache-dir) :to-be #o700))))

  (it "leaves the modes of an existing cache dir"
    (oauth-tests--with-cache
      (set-file-modes dir #o755)
      (gptel-anthropic-oauth--ensure-cache-dir)
      (expect (file-modes dir) :to-be #o755)))

  (it "saves tokens to a file only the user reads, and into memory"
    (oauth-tests--with-cache
      (let ((gptel-anthropic-oauth-cache-dir (expand-file-name "sub/" dir)))
        (gptel-anthropic-oauth--save-tokens "acc" "ref" '(0 1000))
        (let ((file (expand-file-name "tokens.el" gptel-anthropic-oauth-cache-dir)))
          (expect (file-modes file) :to-be #o600)
          (expect (with-temp-buffer (insert-file-contents file) (read (current-buffer)))
                  :to-equal '("acc" "ref" 1000.0)))
        (expect gptel-anthropic-oauth--token-cache :to-equal '("acc" "ref" (0 1000)))
        (expect gptel-anthropic-oauth--token-cache :to-conform-to :anthropic.token/cache))))

  (it "loads back any saved ASCII tokens"
    ;; tokens are ASCII; a CR or non-ASCII byte would meet coding detection
    (tc/checking "token file round trip" (:num-tests 50 :max-size 20)
      [access gen/string-ascii
       refresh (gen/one-of [(gen/return nil) gen/string-ascii])
       expiry (gen/one-of [(gen/return nil) (gen/choose 0 4000000000)])]
      (oauth-tests--with-cache
        (gptel-anthropic-oauth--save-tokens access refresh
                                            (and expiry (seconds-to-time expiry)))
        (setq gptel-anthropic-oauth--token-cache nil)
        (gptel-anthropic-oauth--load-tokens)
        (pcase-let ((`(,a ,r ,e) gptel-anthropic-oauth--token-cache))
          (expect a :to-equal access)
          (expect r :to-equal refresh)
          (expect (and e (round (float-time e))) :to-equal expiry)))))

  (it "overwrites the token file on a second save"
    (oauth-tests--with-cache
      (gptel-anthropic-oauth--save-tokens "a" "b" nil)
      (gptel-anthropic-oauth--save-tokens "c" "d" nil)
      (setq gptel-anthropic-oauth--token-cache nil)
      (gptel-anthropic-oauth--load-tokens)
      (expect gptel-anthropic-oauth--token-cache :to-equal '("c" "d" nil))))

  (it "loads a token without expiry as one"
    (oauth-tests--with-cache
      (write-region "(\"a\" \"b\" nil)" nil (expand-file-name "tokens.el" dir) nil 'silent)
      (gptel-anthropic-oauth--load-tokens)
      (expect gptel-anthropic-oauth--token-cache :to-equal '("a" "b" nil))))

  (it "ignores a token file of any other shape"
    (oauth-tests--with-cache
      (dolist (text '("42" "(\"a\" \"b\")" "(\"a\" \"b\" nil nil)"))
        (write-region text nil (expand-file-name "tokens.el" dir) nil 'silent)
        (gptel-anthropic-oauth--load-tokens)
        (expect gptel-anthropic-oauth--token-cache :to-be nil))))

  (it "loads nothing without a token file"
    (oauth-tests--with-cache
      (expect (gptel-anthropic-oauth--load-tokens) :to-be nil)
      (expect gptel-anthropic-oauth--token-cache :to-be nil)))

  (it "judges a token by its expiry"
    (let ((now (current-time)))
      (cl-letf (((symbol-function 'current-time) (lambda () now)))
        (let ((gptel-anthropic-oauth--token-cache nil))
          (expect (gptel-anthropic-oauth--token-valid-p) :to-be nil))
        (let ((gptel-anthropic-oauth--token-cache '("a" "b" nil)))
          (expect (gptel-anthropic-oauth--token-valid-p) :to-be t))
        (let ((gptel-anthropic-oauth--token-cache (list "a" "b" (time-add now 1))))
          (expect (gptel-anthropic-oauth--token-valid-p) :to-be t))
        (let ((gptel-anthropic-oauth--token-cache (list "a" "b" now)))
          (expect (gptel-anthropic-oauth--token-valid-p) :to-be nil)))))

  (it "logs out by forgetting the tokens and deleting their file"
    (oauth-tests--with-cache
      (let ((real-delete (symbol-function 'delete-file)))
        (cl-letf (((symbol-function 'delete-file)
                   (lambda (file &rest args)
                     (unless (string-prefix-p dir (expand-file-name file))
                       (error "Deleting outside the test dir: %s" file))
                     (when (equal (file-name-as-directory (expand-file-name file)) dir)
                       (error "Deleting the test dir itself"))
                     (apply real-delete file args))))
          (spy-on 'message)
          (gptel-anthropic-oauth--save-tokens "a" "b" nil)
          (gptel-anthropic-oauth-logout)
          (expect gptel-anthropic-oauth--token-cache :to-be nil)
          (expect (file-exists-p (expand-file-name "tokens.el" dir)) :to-be nil)
          (expect 'message :to-have-been-called-with "Logged out from Claude OAuth"))))))

(describe "gptel-anthropic-oauth-status"
  (before-each
    (spy-on 'message :and-call-fake (lambda (fmt &rest args) (apply #'format fmt args))))

  (it "reports the expiry of a valid token, read from the file"
    (oauth-tests--with-cache
      (let ((expiry (encode-time '(0 0 0 1 1 2999 nil nil nil))))
        (write-region (format "(\"a\" \"b\" %S)" (float-time expiry)) nil
                      (expand-file-name "tokens.el" dir) nil 'silent)
        (expect (gptel-anthropic-oauth-status)
                :to-equal "Claude OAuth: Authenticated (expires 2999-01-01 00:00:00)"))))

  (it "reports an expired token that can refresh"
    (oauth-tests--with-cache
      (setq gptel-anthropic-oauth--token-cache '("a" "b" (0 1)))
      (expect (gptel-anthropic-oauth-status)
              :to-equal "Claude OAuth: Token expired, refresh token available")))

  (it "reports an expired token without a refresh token as no login"
    (oauth-tests--with-cache
      (setq gptel-anthropic-oauth--token-cache '("a" nil (0 1)))
      (expect (gptel-anthropic-oauth-status) :to-equal "Claude OAuth: Not authenticated")))

  (it "reports no login"
    (oauth-tests--with-cache
      (expect (gptel-anthropic-oauth-status) :to-equal "Claude OAuth: Not authenticated"))))

(describe "gptel-anthropic-oauth--exchange-code"
  (after-each (oauth-tests--kill-responses))

  (it "posts the code, its state and the verifier, and returns the answer"
    (expect (json-parse-string oauth-tests--token-answer :object-type 'plist)
            :to-conform-to :anthropic.token/answer)
    (let (seen)
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (url &rest _)
                (setq seen (list url url-request-method url-request-extra-headers
                                 url-request-data))
                (oauth-tests--response 200 oauth-tests--token-answer)))
      (let ((answer (gptel-anthropic-oauth--exchange-code "the-code#the-state" "ver")))
        (expect (alist-get 'access_token answer) :to-equal "new-access")
        (expect (alist-get 'expires_in answer) :to-be 7200))
      (pcase-let ((`(,url ,method ,headers ,data) seen))
        (expect url :to-equal gptel-anthropic-oauth--token-url)
        (expect method :to-equal "POST")
        (expect headers :to-equal '(("Content-Type" . "application/json")))
        (expect (json-read-from-string data)
                :to-equal `((code . "the-code") (state . "the-state")
                            (grant_type . "authorization_code")
                            (client_id . ,gptel-anthropic-oauth--client-id)
                            (redirect_uri . ,gptel-anthropic-oauth--redirect-uri)
                            (code_verifier . "ver"))))))

  (it "sends no state for a code without one"
    (let (data)
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (&rest _)
                (setq data url-request-data)
                (oauth-tests--response 200 oauth-tests--token-answer)))
      (gptel-anthropic-oauth--exchange-code "the-code" "ver")
      (expect (alist-get 'code (json-read-from-string data)) :to-equal "the-code")
      (expect (assq 'state (json-read-from-string data)) :to-be nil)))

  (it "returns nil for an answer without a header terminator"
    (spy-on 'url-retrieve-synchronously :and-call-fake
            (lambda (&rest _)
              (with-current-buffer (generate-new-buffer " *oauth-tests-response*")
                (insert "HTTP/1.1 200 X\n{}")
                (current-buffer))))
    (spy-on 'message)
    (expect (gptel-anthropic-oauth--exchange-code "c" "v") :to-be nil)
    (expect 'message :not :to-have-been-called))

  (it "reports a failed request and returns nil"
    (spy-on 'message :and-return-value 'reported)
    (spy-on 'url-retrieve-synchronously :and-throw-error 'error)
    (expect (gptel-anthropic-oauth--exchange-code "c" "v") :to-be nil)
    (expect (car (spy-calls-args-for 'message 0)) :to-equal "Error exchanging code: %s")))

(describe "gptel-anthropic-oauth--refresh-token"
  (after-each (oauth-tests--kill-responses))

  (it "asks nothing without a refresh token"
    (oauth-tests--with-cache
      (setq gptel-anthropic-oauth--token-cache '("old" nil (0 1)))
      (spy-on 'url-retrieve-synchronously)
      (expect (gptel-anthropic-oauth--refresh-token) :to-be nil)
      (expect 'url-retrieve-synchronously :not :to-have-been-called)))

  (it "stores the refreshed tokens and their expiry"
    (oauth-tests--with-cache
      (setq gptel-anthropic-oauth--token-cache '("old" "old-refresh" (0 1)))
      (let (seen)
        (spy-on 'url-retrieve-synchronously :and-call-fake
                (lambda (url &rest _)
                  (setq seen (list url url-request-method url-request-extra-headers
                                   url-request-data))
                  (oauth-tests--response 200 oauth-tests--token-answer)))
        (expect (gptel-anthropic-oauth--refresh-token) :to-be t)
        (pcase-let ((`(,url ,method ,headers ,data) seen))
          (expect url :to-equal gptel-anthropic-oauth--token-url)
          (expect method :to-equal "POST")
          (expect headers :to-equal '(("Content-Type" . "application/json")))
          (expect (json-read-from-string data)
                  :to-equal `((grant_type . "refresh_token")
                              (refresh_token . "old-refresh")
                              (client_id . ,gptel-anthropic-oauth--client-id)))))
      (pcase-let ((`(,access ,refresh ,expiry) gptel-anthropic-oauth--token-cache))
        (expect access :to-equal "new-access")
        (expect refresh :to-equal "new-refresh")
        (expect (oauth-tests--seconds-left expiry) :to-be-weakly-greater-than 7140)
        (expect (oauth-tests--seconds-left expiry) :to-be-weakly-less-than 7200))
      (expect (file-exists-p (expand-file-name "tokens.el" dir)) :to-be t)))

  (it "keeps the old refresh token and an hour's expiry when the answer omits them"
    (oauth-tests--with-cache
      (setq gptel-anthropic-oauth--token-cache '("old" "old-refresh" (0 1)))
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (&rest _)
                (oauth-tests--response 200 "{\"access_token\":\"new-access\"}")))
      (expect (gptel-anthropic-oauth--refresh-token) :to-be t)
      (pcase-let ((`(,access ,refresh ,expiry) gptel-anthropic-oauth--token-cache))
        (expect access :to-equal "new-access")
        (expect refresh :to-equal "old-refresh")
        (expect (oauth-tests--seconds-left expiry) :to-be-weakly-greater-than 3540)
        (expect (oauth-tests--seconds-left expiry) :to-be-weakly-less-than 3600))))

  (it "changes nothing when the answer holds no access token"
    (oauth-tests--with-cache
      (setq gptel-anthropic-oauth--token-cache '("old" "old-refresh" (0 1)))
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (&rest _) (oauth-tests--response 400 "{\"error\":\"invalid_grant\"}")))
      (expect (gptel-anthropic-oauth--refresh-token) :to-be nil)
      (expect gptel-anthropic-oauth--token-cache :to-equal '("old" "old-refresh" (0 1)))))

  (it "returns nil for an answer without a header terminator"
    (oauth-tests--with-cache
      (setq gptel-anthropic-oauth--token-cache '("old" "old-refresh" (0 1)))
      (spy-on 'url-retrieve-synchronously :and-call-fake
              (lambda (&rest _)
                (with-current-buffer (generate-new-buffer " *oauth-tests-response*")
                  (insert "HTTP/1.1 200 X\n{\"access_token\":\"new-access\"}")
                  (current-buffer))))
      (expect (gptel-anthropic-oauth--refresh-token) :to-be nil)
      (expect (car gptel-anthropic-oauth--token-cache) :to-equal "old")))

  (it "returns nil when the request fails"
    (oauth-tests--with-cache
      (setq gptel-anthropic-oauth--token-cache '("old" "old-refresh" (0 1)))
      (spy-on 'url-retrieve-synchronously :and-throw-error 'error)
      (expect (gptel-anthropic-oauth--refresh-token) :to-be nil))))

(describe "gptel-anthropic-oauth-login"
  (before-each
    (spy-on 'browse-url)
    (spy-on 'message)
    (spy-on 'gptel-anthropic-oauth--generate-verifier
            :and-return-value oauth-tests--rfc-verifier))

  (it "opens the PKCE authorize URL"
    (oauth-tests--with-cache
      (spy-on 'read-passwd :and-return-value "the-code")
      (spy-on 'gptel-anthropic-oauth--exchange-code
              :and-return-value '((access_token . "acc")))
      (gptel-anthropic-oauth-login)
      (let* ((url (url-generic-parse-url (car (spy-calls-args-for 'browse-url 0))))
             (path (url-path-and-query url))
             (query (url-parse-query-string (cdr path))))
        (expect (concat (url-type url) "://" (url-host url) (car path))
                :to-equal gptel-anthropic-oauth--auth-url)
        (expect query :to-have-same-items-as
                `(("code" "true")
                  ("client_id" ,gptel-anthropic-oauth--client-id)
                  ("response_type" "code")
                  ("redirect_uri" ,gptel-anthropic-oauth--redirect-uri)
                  ("scope" "org:create_api_key user:profile user:inference")
                  ("code_challenge" ,oauth-tests--rfc-challenge)
                  ("code_challenge_method" "S256")
                  ("state" ,oauth-tests--rfc-verifier))))))

  (it "stores the tokens the pasted code earns"
    (oauth-tests--with-cache
      (spy-on 'read-passwd :and-return-value "the-code#the-state")
      (spy-on 'gptel-anthropic-oauth--exchange-code
              :and-return-value '((access_token . "acc") (refresh_token . "ref")
                                  (expires_in . 7200)))
      (gptel-anthropic-oauth-login)
      (expect 'gptel-anthropic-oauth--exchange-code
              :to-have-been-called-with "the-code#the-state" oauth-tests--rfc-verifier)
      (pcase-let ((`(,access ,refresh ,expiry) gptel-anthropic-oauth--token-cache))
        (expect access :to-equal "acc")
        (expect refresh :to-equal "ref")
        (expect (oauth-tests--seconds-left expiry) :to-be-weakly-greater-than 7140)
        (expect (oauth-tests--seconds-left expiry) :to-be-weakly-less-than 7200))
      (expect (file-exists-p (expand-file-name "tokens.el" dir)) :to-be t)
      (expect 'message :to-have-been-called-with "Successfully authenticated with Claude!")))

  (it "gives a token without expires_in an hour"
    (oauth-tests--with-cache
      (spy-on 'read-passwd :and-return-value "c")
      (spy-on 'gptel-anthropic-oauth--exchange-code
              :and-return-value '((access_token . "acc")))
      (gptel-anthropic-oauth-login)
      (expect 'message :to-have-been-called-with "Opening browser for authentication...")
      (expect 'read-passwd :to-have-been-called-with
              "Paste the authorization code from browser: ")
      (let ((left (oauth-tests--seconds-left (nth 2 gptel-anthropic-oauth--token-cache))))
        (expect left :to-be-weakly-greater-than 3540)
        (expect left :to-be-weakly-less-than 3600))))

  (it "refuses an empty code without asking for tokens"
    (spy-on 'read-passwd :and-return-value "")
    (spy-on 'gptel-anthropic-oauth--exchange-code)
    (expect (gptel-anthropic-oauth-login)
            :to-throw 'user-error '("No authorization code provided"))
    (expect 'gptel-anthropic-oauth--exchange-code :not :to-have-been-called))

  (it "fails on an answer without an access token"
    (spy-on 'read-passwd :and-return-value "c")
    (dolist (answer '(nil ((error . "invalid_grant"))))
      (spy-on 'gptel-anthropic-oauth--exchange-code :and-return-value answer)
      (expect (gptel-anthropic-oauth-login)
              :to-throw 'user-error '("Failed to authenticate")))))

(describe "gptel-anthropic-oauth token access"
  (it "hands out a valid cached token as is"
    (let ((gptel-anthropic-oauth--token-cache '("tok" "ref" nil)))
      (spy-on 'gptel-anthropic-oauth--load-tokens)
      (spy-on 'gptel-anthropic-oauth--refresh-token)
      (spy-on 'gptel-anthropic-oauth-login)
      (expect (gptel-anthropic-oauth--get-token) :to-equal "tok")
      (expect (gptel-anthropic-oauth--cached-token) :to-equal "tok")
      (expect 'gptel-anthropic-oauth--load-tokens :not :to-have-been-called)
      (expect 'gptel-anthropic-oauth--refresh-token :not :to-have-been-called)
      (expect 'gptel-anthropic-oauth-login :not :to-have-been-called)))

  (it "reads the token file when memory holds no token"
    (let ((gptel-anthropic-oauth--token-cache nil))
      (spy-on 'gptel-anthropic-oauth--load-tokens :and-call-fake
              (lambda () (setq gptel-anthropic-oauth--token-cache '("filed" "r" nil))))
      (expect (gptel-anthropic-oauth--get-token) :to-equal "filed")
      (setq gptel-anthropic-oauth--token-cache nil)
      (expect (gptel-anthropic-oauth--cached-token) :to-equal "filed")
      (expect 'gptel-anthropic-oauth--load-tokens :to-have-been-called-times 2)))

  (it "refreshes an expired token"
    (dolist (getter '(gptel-anthropic-oauth--get-token gptel-anthropic-oauth--cached-token))
      (let ((gptel-anthropic-oauth--token-cache '("old" "ref" (0 1))))
        (spy-on 'gptel-anthropic-oauth-login)
        (spy-on 'gptel-anthropic-oauth--refresh-token :and-call-fake
                (lambda () (setq gptel-anthropic-oauth--token-cache '("fresh" "ref" nil)) t))
        (expect (funcall getter) :to-equal "fresh")
        (expect 'gptel-anthropic-oauth-login :not :to-have-been-called))))

  (it "logs in when the refresh fails, for a request only"
    (let ((gptel-anthropic-oauth--token-cache '("old" "ref" (0 1))))
      (spy-on 'gptel-anthropic-oauth--refresh-token :and-return-value nil)
      (spy-on 'gptel-anthropic-oauth-login :and-call-fake
              (lambda () (setq gptel-anthropic-oauth--token-cache '("new" "ref" nil))))
      (expect (gptel-anthropic-oauth--cached-token) :to-be nil)
      (expect 'gptel-anthropic-oauth-login :not :to-have-been-called)
      (expect (gptel-anthropic-oauth--get-token) :to-equal "new")
      (expect 'gptel-anthropic-oauth-login :to-have-been-called))))

(describe "gptel-make-anthropic-oauth"
  (it "builds a messages backend that sends the OAuth token"
    (let ((backend (gptel-make-anthropic-oauth "OAuth-slots-test"
                     :stream t :models '(claude-sonnet-4-5-20250929))))
      (unwind-protect
          (progn
            (expect (gptel-backend-host backend) :to-equal "api.anthropic.com")
            (expect (gptel-backend-protocol backend) :to-equal "https")
            (expect (gptel-backend-endpoint backend) :to-equal "/v1/messages")
            (expect (gptel-backend-url backend)
                    :to-equal "https://api.anthropic.com/v1/messages")
            (expect (gptel-backend-stream backend) :to-be t)
            (spy-on 'gptel-anthropic-oauth--get-token :and-return-value "tok")
            (let ((headers (funcall (gptel-backend-header backend))))
              (expect (alist-get "authorization" headers nil nil #'equal)
                      :to-equal "Bearer tok")
              (expect (alist-get "anthropic-version" headers nil nil #'equal)
                      :to-equal "2023-06-01"))
            (expect (alist-get "OAuth-slots-test" gptel--known-backends nil nil #'equal)
                    :to-be backend))
        (setq gptel--known-backends
              (cl-remove-if (lambda (entry) (equal (car entry) "OAuth-slots-test"))
                            gptel--known-backends)))))

  (it "falls back to the bundled models, saying so, when discovery fails"
    (let ((plist (symbol-plist 'claude-sonnet-5)))
      (spy-on 'gptel-anthropic-oauth--fetch-models :and-return-value nil)
      (spy-on 'message)
      (unwind-protect
          (let ((backend (gptel-make-anthropic-oauth "OAuth-bundled-test")))
            (expect (gptel-backend-models backend) :to-equal '(claude-sonnet-5))
            (expect 'message :to-have-been-called-with
                    "Claude OAuth: using bundled model metadata"))
        (setf (symbol-plist 'claude-sonnet-5) plist)
        (setq gptel--known-backends
              (cl-remove-if (lambda (entry) (equal (car entry) "OAuth-bundled-test"))
                            gptel--known-backends))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

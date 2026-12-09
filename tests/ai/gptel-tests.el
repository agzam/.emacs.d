;;; tests/ai/gptel-tests.el --- ai/autoload/gptel.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

;; let-plist is a lab macro (elisp module); load it first so eager
;; macroexpansion of gptel-improve-text resolves cleanly.
(load-module-file "modules/elisp/autoload/let-plist.el")
;; The same stub as the other gptel suites, whichever loads first.  Its
;; accessors inline into the module as it loads, so no spy reaches them.
(unless (fboundp 'gptel--make-backend)
  (cl-defstruct (gptel-backend (:constructor gptel--make-backend))
    name host header protocol stream endpoint key models url request-params curl-args))
(load-module-file "modules/ai/autoload/gptel.el")

;; Owned by mcp-hub and gptel, neither installed here; declared so the specs
;; can bind them dynamically for the functions that read them.  The feature
;; is provided so `ensure-mcp-server' does not try to load it.
(defvar mcp-hub-servers)
(defvar mcp-server-connections)
(defvar gptel-tools)
;; valued, unlike the others: the rewrite specs `let'-bind it, and a
;; value-less defvar marks a variable special only inside its own file
(defvar gptel--rewrite-overlays nil)
;; valued for the same reason: the model refresh specs `let'-bind it
(defvar gptel--known-backends nil)
;; valued for the same reason: the tool selection specs `let'-bind it
(defvar gptel--known-tools nil)
;; valued for the same reason: the menu model specs `let'-bind it.  Not
;; gptel-backend: bound at all, it makes the merge label call a backend
;; accessor on it, so those specs bind it with `cl-progv' instead.
(defvar gptel-model nil)
;; valued: a quoted exchange ends on the prompt prefix of the Org chat
(defvar gptel-prompt-prefix-alist '((org-mode . "* ")))
(defvar gptel-default-mode nil)
(defvar consult-ripgrep-args)
(defvar consult-async-min-input)
(provide 'mcp-hub)

(defun gptel-tests--schema-containers (inner)
  "Generate vectors and plists of values from INNER, as tool schemas nest."
  (gen/one-of
   [(gen/fmap #'vconcat (gen/list inner))
    (gen/bind (gen/set (gen/elements '(:type :items :enum :description)))
              (lambda (keys)
                (gen/fmap (lambda (vals) (cl-mapcan #'list keys (append vals nil)))
                          (gen/vector inner (length keys) (length keys)))))]))

(defconst gptel-tests--schema-gen
  (gen/recursive-gen #'gptel-tests--schema-containers
                     (gen/one-of [gen/small-integer gen/string-alphanumeric]))
  "Schema-shaped plists, the way gptel serializes tool args.")

(defconst gptel-tests--call-tree-gen
  (gen/recursive-gen #'gptel-tests--schema-containers
                     (gen/one-of [gen/small-integer gen/small-integer
                                  (gen/elements '((str "a") (fmt 1)))]))
  "Schema-shaped plists that may hold calls nothing evaluated.")

(defun gptel-tests--plist->hash (node)
  "Return plist NODE in parseedn's shape: every plist a hash table."
  (cond ((vectorp node) (vconcat (mapcar #'gptel-tests--plist->hash node)))
        ((listp node)
         (let ((table (make-hash-table :test 'equal)))
           (cl-loop for (k v) on node by #'cddr
                    do (puthash k (gptel-tests--plist->hash v) table))
           table))
        (t node)))

(s/def :mcp-server/command stringp)
(s/def :mcp-server/timeout numberp)
(s/def :mcp-server/env (s/and listp (lambda (%) (cl-evenp (length %)))
                              (lambda (%) (cl-every #'keywordp
                                                    (mapcar #'car (seq-partition % 2))))))
(s/def :mcp-server/props (s/keys :req-un [:mcp-server/command :mcp-server/timeout]
                                 :opt-un [:mcp-server/env]))

(s/def :mcp-schema/type stringp)
(s/def :mcp-schema/properties listp)
(s/def :mcp-schema/required vectorp)
(s/def :mcp-tool/name stringp)
(s/def :mcp-tool/description stringp)
(s/def :mcp-tool/inputSchema (s/keys :req-un [:mcp-schema/type]
                                     :opt-un [:mcp-schema/properties
                                              :mcp-schema/required]))
(s/def :mcp/tool (s/keys :req-un [:mcp-tool/name]
                         :opt-un [:mcp-tool/description :mcp-tool/inputSchema]))

(s/def :gptel-arg/name stringp)
(s/def :gptel-arg/type '("string" "integer" "number" "boolean" "array" "object"))
(s/def :gptel-arg/description stringp)
(s/def :gptel-arg/optional '(t))
(s/def :gptel-arg/enum vectorp)
(s/def :gptel-arg/items listp)
(s/def :gptel/arg (s/keys :req-un [:gptel-arg/name :gptel-arg/type
                                   :gptel-arg/description]
                          :opt-un [:gptel-arg/optional :gptel-arg/enum
                                   :gptel-arg/items]))

(describe "mcp-servers-from-eca-config"
  :var (config-file)
  (before-all
    (setq config-file (make-temp-file "eca-config" nil ".json"))
    (with-temp-file config-file
      (insert "{\"mcpServers\": {"
              "\"slack\": {\"command\": \"/x/slack.bb\"},"
              "\"dead\": {\"command\": \"/x/dead.bb\", \"disabled\": true},"
              "\"envy\": {\"command\": \"/x/envy.bb\", \"env\": {\"FOO\": \"bar\"}}}}")))
  (after-all
    (delete-file config-file))

  (it "converts enabled servers to the mcp-hub-servers shape"
    (let* ((mcp-tool-call-timeout 90)
           (servers (mcp-servers-from-eca-config config-file)))
      (expect (length servers) :to-equal 2)
      (expect (assoc "slack" servers)
              :to-equal '("slack" :command "/x/slack.bb" :timeout 90))))

  (it "skips disabled servers"
    (expect (assoc "dead" (mcp-servers-from-eca-config config-file))
            :to-be nil))

  (it "carries env entries over as keyword plists"
    (let ((envy (assoc "envy" (mcp-servers-from-eca-config config-file))))
      (expect (plist-get (cdr envy) :env) :to-equal '(:FOO "bar"))))

  (it "returns nil when the config file is missing"
    (expect (mcp-servers-from-eca-config "/nonexistent/eca/config.json")
            :to-be nil))

  (it "returns server entries in the mcp-hub-servers shape"
    (dolist (server (mcp-servers-from-eca-config config-file))
      (expect (stringp (car server)) :to-be t)
      (expect (cdr server) :to-conform-to :mcp-server/props)))

  (it "reads ~/.config/eca/config.json by default"
    (let* ((home (make-temp-file "eca-home" t))
           (process-environment (cons (concat "HOME=" home) process-environment)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name ".config/eca" home) t)
            (copy-file config-file (expand-file-name ".config/eca/config.json" home))
            (expect (mapcar #'car (mcp-servers-from-eca-config))
                    :to-equal '("slack" "envy")))
        (delete-directory home t)))))

(describe "eca-agents-md-content"
  (it "returns file content as a string"
    (let ((f (make-temp-file "agents" nil ".md")))
      (unwind-protect
          (progn
            (with-temp-file f (insert "# AGENTS\nbe nice\n"))
            (expect (eca-agents-md-content f) :to-equal "# AGENTS\nbe nice\n"))
        (delete-file f))))

  (it "returns nil when the file does not exist"
    (expect (eca-agents-md-content "/nonexistent/AGENTS.md") :to-be nil))

  (it "reads ~/.config/eca/AGENTS.md by default"
    (let* ((home (make-temp-file "eca-home" t))
           (process-environment (cons (concat "HOME=" home) process-environment)))
      (unwind-protect
          (progn
            (make-directory (expand-file-name ".config/eca" home) t)
            (with-temp-file (expand-file-name ".config/eca/AGENTS.md" home)
              (insert "# home rules\n"))
            (expect (eca-agents-md-content) :to-equal "# home rules\n"))
        (delete-directory home t)))))

(describe "mcp-schema->gptel-args"
  :var (schema)
  (before-all
    (let ((props (make-hash-table :test 'equal))
          (q (make-hash-table :test 'equal))
          (n (make-hash-table :test 'equal))
          (tags (make-hash-table :test 'equal))
          (items (make-hash-table :test 'equal))
          (mode (make-hash-table :test 'equal)))
      (puthash :type "string" q)
      (puthash :description "the query" q)
      (puthash :type "integer" n)
      (puthash :type "string" items)
      (puthash :type "array" tags)
      (puthash :items items tags)
      (puthash :type "string" mode)
      (puthash :enum ["fast" "slow"] mode)
      (puthash :query q props)
      (puthash :count n props)
      (puthash :tags tags props)
      (puthash :mode mode props)
      (setq schema (make-hash-table :test 'equal))
      (puthash :properties props schema)
      (puthash :required ["query"] schema)))

  ;; gptel drops a tool whose array argument does not describe its items,
  ;; which used to silently lose every org-roam-mcp tool.
  (it "carries :items through for array arguments"
    (let* ((args (mcp-schema->gptel-args schema))
           (tags (seq-find (lambda (a) (equal (plist-get a :name) "tags")) args)))
      (expect (plist-get tags :type) :to-equal "array")
      (expect (plist-get tags :items) :to-equal '(:type "string"))))

  (it "carries :enum through as a vector"
    (let* ((args (mcp-schema->gptel-args schema))
           (mode (seq-find (lambda (a) (equal (plist-get a :name) "mode")) args)))
      (expect (plist-get mode :enum) :to-equal ["fast" "slow"])))

  (it "leaves :items and :enum off arguments that have neither"
    (let* ((args (mcp-schema->gptel-args schema))
           (q (seq-find (lambda (a) (equal (plist-get a :name) "query")) args)))
      (expect (plist-member q :items) :to-be nil)
      (expect (plist-member q :enum) :to-be nil)))

  (it "converts properties into gptel arg plists"
    (let* ((args (mcp-schema->gptel-args schema))
           (q (seq-find (lambda (a) (equal (plist-get a :name) "query")) args)))
      (expect (length args) :to-equal 4)
      (expect (plist-get q :type) :to-equal "string")
      (expect (plist-get q :description) :to-equal "the query")))

  (it "marks non-required args :optional and defaults missing descriptions"
    (let* ((args (mcp-schema->gptel-args schema))
           (q (seq-find (lambda (a) (equal (plist-get a :name) "query")) args))
           (n (seq-find (lambda (a) (equal (plist-get a :name) "count")) args)))
      (expect (plist-get n :optional) :to-be t)
      (expect (plist-get n :description) :to-equal "")
      (expect (plist-member q :optional) :to-be nil)))

  (it "returns args gptel can take"
    (dolist (arg (mcp-schema->gptel-args schema))
      (expect arg :to-conform-to :gptel/arg)))

  (it "types an argument without a type as a string"
    (let ((props (make-hash-table :test 'equal))
          (bare (make-hash-table :test 'equal))
          (untyped (make-hash-table :test 'equal)))
      (puthash :bare bare props)
      (puthash :properties props untyped)
      (expect (plist-get (car (mcp-schema->gptel-args untyped)) :type)
              :to-equal "string"))))

(describe "mcp-tool-source-file"
  :var (dir launcher)
  (before-each
    (setq dir (make-temp-file "mcp-server" t))
    (setq launcher (expand-file-name "start.sh" dir))
    (make-directory (expand-file-name "src/my_srv" dir) t)
    (with-temp-file (expand-file-name "src/my_srv/core.clj" dir)
      (insert "(ns my-srv.core)\n")))
  (after-each
    (delete-directory dir t))

  (it "returns a Clojure or Babashka command unchanged"
    (let ((f (expand-file-name "server.bb" dir)))
      (with-temp-file f (insert "#!/usr/bin/env bb\n"))
      (expect (mcp-tool-source-file f) :to-equal f)))

  ;; org-roam-mcp needs JVM flags, so its command is a shell script and the
  ;; tool definitions live in the namespace it launches.
  (it "follows a launcher script's -m namespace to its source"
    (with-temp-file launcher
      (insert "#!/usr/bin/env bash\n"
              "exec clojure -J-Xmx512m -J--add-modules -Jjdk.incubator.vector \\\n"
              "     -M -m my-srv.core config.edn\n"))
    (expect (mcp-tool-source-file launcher)
            :to-equal (expand-file-name "src/my_srv/core.clj" dir)))

  (it "returns nil when the launched namespace has no source"
    (with-temp-file launcher
      (insert "#!/usr/bin/env bash\nexec clojure -M -m absent.core\n"))
    (expect (mcp-tool-source-file launcher) :to-be nil))

  (it "returns nil for a launcher that names no namespace"
    (with-temp-file launcher
      (insert "#!/usr/bin/env bash\nexec ./server --port 3000\n"))
    (expect (mcp-tool-source-file launcher) :to-be nil))

  (it "returns nil for unreadable or non-string commands"
    (expect (mcp-tool-source-file "/nonexistent/server.bb") :to-be nil)
    (expect (mcp-tool-source-file nil) :to-be nil)))

(describe "mcp-tool-defs-from-source"
  (it "parses a collected (def tools [...]) vector"
    (let ((f (make-temp-file "server" nil ".bb")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def tools\n"
                      "  [{:name \"do-thing\" :description \"Does it\"\n"
                      "    :inputSchema {:type \"object\"\n"
                      "                  :properties {:query {:type \"string\"}}\n"
                      "                  :required [\"query\"]}}\n"
                      "   {:name \"other-thing\"}])\n"))
            (let ((defs (mcp-tool-defs-from-source f)))
              (expect (length defs) :to-equal 2)
              (expect (gethash :name (car defs)) :to-equal "do-thing")
              (expect (hash-table-p (gethash :inputSchema (car defs))) :to-be t)))
        (delete-file f))))

  ;; org-roam-mcp writes (def ^:private tools ...); the metadata used to make
  ;; the whole server register zero tools.
  (it "sees through reader metadata on the def"
    (let ((f (make-temp-file "server" nil ".clj")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def ^:private tools [{:name \"do-thing\"}])\n"))
            (expect (mapcar (lambda (d) (gethash :name d))
                            (mcp-tool-defs-from-source f))
                    :to-equal '("do-thing")))
        (delete-file f))))

  (it "falls back to individual (def x-tool {...}) forms"
    (let ((f (make-temp-file "server" nil ".bb")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def ping-tool {:name \"ping\"})\n"
                      "(def ^:private pong-tool {:name \"pong\"})\n"))
            (let ((defs (mcp-tool-defs-from-source f)))
              (expect (mapcar (lambda (d) (gethash :name d)) defs)
                      :to-equal '("ping" "pong"))))
        (delete-file f))))

  ;; jxa-browser factors the tab_id schema into its own def and references it
  ;; by name; the reader used to hand gptel that bare symbol, and the gethash
  ;; on it aborted registration for every server behind jxa-browser.
  (it "resolves a schema fragment shared through a separate def"
    (let ((f (make-temp-file "server" nil ".bb")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def tab-id-prop\n"
                      "  \"Shared schema for the tab_id override.\"\n"
                      "  {:type \"string\" :description \"Tab id\"})\n"
                      "(def tools\n"
                      "  [{:name \"click\"\n"
                      "    :inputSchema {:type \"object\"\n"
                      "                  :properties {:tab_id tab-id-prop}}}])\n"))
            (let* ((defs (mcp-tool-defs-from-source f))
                   (props (gethash :properties
                                   (gethash :inputSchema (car defs))))
                   (tab-id (gethash :tab_id props)))
              (expect (hash-table-p tab-id) :to-be t)
              (expect (gethash :type tab-id) :to-equal "string")
              (expect (mapcar (lambda (a) (plist-get a :name))
                              (mcp-schema->gptel-args
                               (gethash :inputSchema (car defs))))
                      :to-equal '("tab_id"))))
        (delete-file f))))

  (it "resolves a shared def that references another shared def"
    (let ((f (make-temp-file "server" nil ".bb")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def leaf {:type \"string\"})\n"
                      "(def wrapper {:type \"array\" :items leaf})\n"
                      "(def tools\n"
                      "  [{:name \"tag\"\n"
                      "    :inputSchema {:type \"object\"\n"
                      "                  :properties {:tags wrapper}}}])\n"))
            (let* ((defs (mcp-tool-defs-from-source f))
                   (tags (gethash :tags
                                  (gethash :properties
                                           (gethash :inputSchema (car defs))))))
              (expect (gethash :type (gethash :items tags)) :to-equal "string")))
        (delete-file f))))

  ;; a def reaching itself would otherwise spin the substitution forever,
  ;; hanging Emacs during startup rather than raising
  (it "leaves a self-referential def alone instead of looping"
    (let ((f (make-temp-file "server" nil ".bb")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def loopy {:type \"object\" :properties {:self loopy}})\n"
                      "(def tools\n"
                      "  [{:name \"spin\"\n"
                      "    :inputSchema {:type \"object\"\n"
                      "                  :properties {:arg loopy}}}])\n"))
            (let* ((defs (mcp-tool-defs-from-source f))
                   (arg (gethash :arg
                                 (gethash :properties
                                          (gethash :inputSchema (car defs))))))
              (expect (gethash :type arg) :to-equal "object")
              (expect (gethash :self (gethash :properties arg))
                      :to-equal 'loopy)))
        (delete-file f))))

  ;; kibana composes its descriptions with (str ...); the reader used to hand
  ;; gptel that list, which registered fine and then broke every request
  (it "concatenates the parts of a (str ...) description"
    (let ((f (make-temp-file "server" nil ".bb")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def tools\n"
                      "  [{:name \"look\"\n"
                      "    :description (str \"Lists indices - \"\n"
                      "                      \"the retention check. \"\n"
                      "                      \"Requires VPN.\")}])\n"))
            (expect (gethash :description (car (mcp-tool-defs-from-source f)))
                    :to-equal "Lists indices - the retention check. Requires VPN."))
        (delete-file f))))

  (it "resolves a def-bound string inside a (str ...)"
    (let ((f (make-temp-file "server" nil ".bb")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def default-index \"logstash-*\")\n"
                      "(def tools\n"
                      "  [{:name \"search\"\n"
                      "    :inputSchema\n"
                      "    {:type \"object\"\n"
                      "     :properties {:index {:type \"string\"\n"
                      "                          :description (str \"default '\"\n"
                      "                                            default-index \"'\")}}}}])\n"))
            (expect (plist-get (car (mcp-schema->gptel-args
                                     (gethash :inputSchema
                                              (car (mcp-tool-defs-from-source f)))))
                               :description)
                    :to-equal "default 'logstash-*'"))
        (delete-file f))))

  ;; a docstring sits where a bound string does, so telling them apart is the
  ;; only way both shapes resolve
  (it "keeps a def's docstring out of the value it binds"
    (let ((f (make-temp-file "server" nil ".bb")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def host \"Where the cluster answers.\" \"es.example\")\n"
                      "(def tools [{:name \"ping\" :description (str \"at \" host)}])\n"))
            (expect (gethash :description (car (mcp-tool-defs-from-source f)))
                    :to-equal "at es.example"))
        (delete-file f))))

  (it "leaves a (str ...) whose parts do not all resolve"
    (let ((f (make-temp-file "server" nil ".bb")))
      (unwind-protect
          (progn
            (with-temp-file f
              (insert "(ns server)\n"
                      "(def tools [{:name \"look\" :description (str \"at \" (host))}])\n"))
            (expect (gethash :description (car (mcp-tool-defs-from-source f)))
                    :to-equal '(str "at " (host))))
        (delete-file f))))

  (it "returns nil for unreadable or non-string commands"
    (expect (mcp-tool-defs-from-source "/nonexistent/server.bb") :to-be nil)
    (expect (mcp-tool-defs-from-source nil) :to-be nil))

  (cl-flet ((defs-of (source)
              (let ((f (make-temp-file "server" nil ".bb")))
                (unwind-protect
                    (progn
                      (with-temp-file f (insert "(ns server)\n" source))
                      (mcp-tool-defs-from-source f))
                  (delete-file f)))))

    (it "takes a collected (def tool-def {...}) map as the only tool"
      (expect (mapcar (lambda (d) (gethash :name d))
                      (defs-of "(def tool-def {:name \"solo\"})\n"))
              :to-equal '("solo")))

    (it "returns nil when the collected def holds no literal"
      (expect (defs-of "(def tools)\n") :to-be nil))

    (it "returns nil when an individual tool def holds no map"
      (expect (defs-of "(def ping-tool shared)\n") :to-be nil))

    (it "reads tool defs that conform to the MCP tool shape"
      (dolist (def (defs-of (concat "(def tools\n"
                                    "  [{:name \"do-thing\" :description \"Does it\"\n"
                                    "    :inputSchema {:type \"object\"\n"
                                    "                  :properties {:q {:type \"string\"}}\n"
                                    "                  :required [\"q\"]}}\n"
                                    "   {:name \"other-thing\"}])\n")))
        (expect (mcp-schema-node->plist def) :to-conform-to :mcp/tool)))

    (it "reads a description nothing evaluated as no MCP tool"
      (expect (mcp-schema-node->plist
               (car (defs-of "(def tools [{:name \"x\" :description (str (host))}])\n")))
              :not :to-conform-to :mcp/tool))))

(describe "mcp-read-form-at-point"
  (before-all (require 'parseedn))

  (it "reads any printed EDN value back, leaving point after it"
    (tc/checking "edn round trip" (:num-tests 60 :max-size 12)
        [value (gen/recursive-gen
                (lambda (inner) (gen/fmap #'vconcat (gen/list inner)))
                (gen/one-of [gen/small-integer gen/string-alphanumeric
                             (gen/elements '(:name :type :description))]))
         pad (gen/elements '("" " " "\n" " \t\n "))]
      (with-temp-buffer
        (insert pad (parseedn-print-str value) " )")
        (goto-char (point-min))
        (expect (mcp-read-form-at-point) :to-equal value)
        (expect (buffer-substring (point) (point-max)) :to-equal " )"))))

  (it "yields nil at the paren that closes the def"
    (with-temp-buffer
      (insert " \n)")
      (goto-char (point-min))
      (expect (mcp-read-form-at-point) :to-be nil)))

  (it "yields nil for a form it cannot read"
    (with-temp-buffer
      (insert "(unclosed {:a 1}")
      (goto-char (point-min))
      (expect (mcp-read-form-at-point) :to-be nil))))

(describe "mcp-def-value-at-point"
  (before-all (require 'parseedn))

  (it "takes a lone string as the value when the paren closes on its own line"
    (with-temp-buffer
      (insert " \"es.example\"\n  )")
      (goto-char (point-min))
      (expect (mcp-def-value-at-point) :to-equal "es.example")))

  (it "takes the form after a docstring as the value"
    (with-temp-buffer
      (insert " \"The host.\"\n  \"es.example\")")
      (goto-char (point-min))
      (expect (mcp-def-value-at-point) :to-equal "es.example"))))

(describe "mcp-tool-def-bindings"
  (before-all (require 'parseedn))

  (it "collects the maps and strings of every top-level def, wherever point is"
    (with-temp-buffer
      (insert "(def host \"es.example\")\n"
              "(def schema {:type \"string\"})\n"
              "(def n 3)\n")
      (let ((bindings (mcp-tool-def-bindings)))
        (expect (gethash 'host bindings) :to-equal "es.example")
        (expect (gethash :type (gethash 'schema bindings)) :to-equal "string")
        (expect (gethash 'n bindings) :to-be nil)
        (expect (point) :to-equal (point-max))))))

(describe "mcp-resolve-source-forms"
  :var (bindings)
  (before-each
    (setq bindings (make-hash-table :test 'eq))
    (puthash 'host "es" bindings)
    (puthash 'port "9200" bindings))

  (it "substitutes bound names inside vectors"
    (expect (mcp-resolve-source-forms ["at" host other] bindings)
            :to-equal ["at" "es" other]))

  (it "agrees with a textual substitution of the bound names"
    (tc/checking "substitution" (:num-tests 60 :max-size 12)
        [tree (gen/recursive-gen
               (lambda (inner) (gen/fmap #'vconcat (gen/list inner)))
               (gen/one-of [(gen/elements '(host port other))
                            (gen/fmap #'number-to-string gen/nat)]))]
      (expect (mcp-resolve-source-forms tree bindings)
              :to-equal (thread-last
                          (prin1-to-string tree)
                          (replace-regexp-in-string "\\_<host\\_>" "\"es\"")
                          (replace-regexp-in-string "\\_<port\\_>" "\"9200\"")
                          (read))))))

(describe "mcp-schema-node->plist"
  (it "turns a vector of maps into a vector of plists"
    (let ((item (make-hash-table :test 'equal)))
      (puthash :type "string" item)
      (expect (mcp-schema-node->plist (vector item)) :to-equal [(:type "string")])))

  (it "turns the parseedn shape of any schema back into its plist"
    (tc/checking "schema round trip" (:num-tests 80 :max-size 12)
        [schema gptel-tests--schema-gen]
      (expect (mcp-schema-node->plist (gptel-tests--plist->hash schema))
              :to-equal schema))))

(describe "mcp-unevaluated-form"
  (it "finds the first call nothing evaluated, and nothing in pure data"
    (tc/checking "first call" (:num-tests 100 :max-size 12)
        [tree gptel-tests--call-tree-gen]
      (let ((printed (prin1-to-string tree)))
        (expect (car-safe (mcp-unevaluated-form tree))
                :to-be (and (string-match "(\\(str\\|fmt\\) " printed)
                            (intern (match-string 1 printed))))))))

(describe "ensure-mcp-server"
  :var (got)
  (before-each
    (setq got 'unset
          mcp-server-connections (make-hash-table :test 'equal)
          mcp-hub-servers '(("srv" :command "/x/srv.bb" :timeout 90)))
    (clrhash ensure-mcp-server--pending-callbacks)
    (spy-on 'message))

  ;; a fake mcp-connect-server: registers the connection like the real one,
  ;; then hands the plist to REPORT so a spec can fire the callback it wants
  (cl-defun stub-mcp-connect-server (&optional (report #'ignore))
    (spy-on 'mcp-connect-server :and-call-fake
            (lambda (name &rest plist)
              (puthash name 'conn mcp-server-connections)
              (funcall report plist))))

  (it "hands the callback a live connection"
    (puthash "srv" 'conn mcp-server-connections)
    (spy-on 'mcp--status :and-return-value 'connected)
    (spy-on 'jsonrpc-running-p :and-return-value t)
    (ensure-mcp-server "srv" (lambda (conn) (setq got conn)))
    (expect got :to-be 'conn))

  ;; mcp.el registers the connection before `initialize' completes; a call
  ;; sent in that window reaches the server before its handshake ends
  (it "queues behind a start that is still initializing"
    (puthash "srv" 'conn mcp-server-connections)
    (puthash "srv" (list #'ignore) ensure-mcp-server--pending-callbacks)
    (spy-on 'mcp--status :and-return-value 'init)
    (spy-on 'mcp--server-running-p :and-return-value t)
    (stub-mcp-connect-server)
    (ensure-mcp-server "srv" (lambda (conn) (setq got conn)))
    (expect got :to-be 'unset)
    (expect (length (gethash "srv" ensure-mcp-server--pending-callbacks))
            :to-equal 2)
    (expect 'mcp-connect-server :not :to-have-been-called))

  (it "starts the server from its configured spec with its own callbacks"
    (stub-mcp-connect-server)
    (ensure-mcp-server "srv" #'ignore)
    (let ((args (spy-calls-args-for 'mcp-connect-server 0)))
      (expect (car args) :to-equal "srv")
      (expect (plist-get (cdr args) :command) :to-equal "/x/srv.bb")
      (expect (plist-get (cdr args) :timeout) :to-equal 90)
      (expect (functionp (plist-get (cdr args) :initial-callback)) :to-be-truthy)
      (expect (functionp (plist-get (cdr args) :error-callback)) :to-be-truthy)))

  (it "hands the callback the connection once initialize completes"
    (stub-mcp-connect-server
     (lambda (plist) (funcall (plist-get plist :initial-callback) 'conn)))
    (ensure-mcp-server "srv" (lambda (conn) (setq got conn)))
    (expect got :to-be 'conn)
    (expect (gethash "srv" ensure-mcp-server--pending-callbacks) :to-be nil))

  ;; mcp.el reports a process that dies, or fails initialize, through the
  ;; error callback within seconds; a waiter that never hears leaves the
  ;; tool call, and the request behind it, pending for the whole timeout
  (it "hands the callback nil as soon as the start fails"
    (stub-mcp-connect-server
     (lambda (plist)
       (funcall (plist-get plist :error-callback) -1 "Process start error")))
    (ensure-mcp-server "srv" (lambda (conn) (setq got conn)))
    (expect got :to-be nil)
    (expect (gethash "srv" ensure-mcp-server--pending-callbacks) :to-be nil))

  (it "hands the callback nil when the process cannot be created"
    (spy-on 'mcp-connect-server :and-call-fake
            (lambda (&rest _)
              (signal 'file-missing '("Searching for program" "No such file or directory"))))
    (ensure-mcp-server "srv" (lambda (conn) (setq got conn)))
    (expect got :to-be nil))

  ;; mcp-connect-server returns without registering anything for a server
  ;; it cannot describe - no command, an unparsable url
  (it "hands the callback nil when nothing was started"
    (setq mcp-hub-servers nil)
    (spy-on 'mcp-connect-server)
    (ensure-mcp-server "srv" (lambda (conn) (setq got conn)))
    (expect got :to-be nil))

  (it "settles a start once when it is reported twice"
    (stub-mcp-connect-server
     (lambda (plist)
       (funcall (plist-get plist :error-callback) -1 "first")
       (funcall (plist-get plist :error-callback) -1 "second")))
    (let ((reports 0))
      (ensure-mcp-server "srv" (lambda (_) (cl-incf reports)))
      (expect reports :to-equal 1)))

  (it "hands every queued callback the connection the start produced"
    (let (ready seen)
      (stub-mcp-connect-server
       (lambda (plist) (setq ready (plist-get plist :initial-callback))))
      (ensure-mcp-server "srv" (lambda (conn) (push (list 1 conn) seen)))
      ;; second call while initialize is in flight
      (spy-on 'mcp--status :and-return-value 'init)
      (spy-on 'mcp--server-running-p :and-return-value t)
      (ensure-mcp-server "srv" (lambda (conn) (push (list 2 conn) seen)))
      (expect seen :to-be nil)
      (funcall ready 'conn)
      (expect seen :to-have-same-items-as '((1 conn) (2 conn)))))

  ;; a start that ends without any report - mcp.el stops a server whose
  ;; protocol version it rejects and tells nobody - leaves the connection
  ;; in error state; the next call must not queue behind it forever
  (it "answers the waiters of an unreported failed start nil and starts over"
    (puthash "srv" 'dead mcp-server-connections)
    (puthash "srv" (list (lambda (conn) (setq got conn)))
             ensure-mcp-server--pending-callbacks)
    (spy-on 'mcp--status :and-return-value 'error)
    (spy-on 'mcp--server-running-p :and-return-value nil)
    (spy-on 'mcp-stop-server)
    (stub-mcp-connect-server)
    (ensure-mcp-server "srv" #'ignore)
    (expect got :to-be nil)
    (expect 'mcp-stop-server :to-have-been-called-with "srv")
    (expect 'mcp-connect-server :to-have-been-called)
    (expect (gethash "srv" ensure-mcp-server--pending-callbacks)
            :to-equal (list #'ignore)))

  (it "purges the connection of an unreported failed start before restarting"
    (puthash "srv" 'dead mcp-server-connections)
    (spy-on 'mcp--status :and-return-value 'error)
    (spy-on 'mcp--server-running-p :and-return-value nil)
    (spy-on 'mcp-stop-server)
    ;; this start registers nothing, so only the purge lets it settle
    (spy-on 'mcp-connect-server)
    (ensure-mcp-server "srv" (lambda (conn) (setq got conn)))
    (expect got :to-be nil)
    (expect (gethash "srv" mcp-server-connections) :to-be nil))

  (it "reports the start and a ready server in the echo area"
    (stub-mcp-connect-server
     (lambda (plist) (funcall (plist-get plist :initial-callback) 'conn)))
    (ensure-mcp-server "srv" #'ignore)
    (expect 'message :to-have-been-called-with "Starting MCP server %s..." "srv")
    (expect 'message :to-have-been-called-with "MCP server %s ready" "srv"))

  (it "reports a failed start in the echo area"
    (stub-mcp-connect-server
     (lambda (plist) (funcall (plist-get plist :error-callback) -1 "boom")))
    (ensure-mcp-server "srv" #'ignore)
    (expect 'message :to-have-been-called-with
            "MCP server %s failed to start" "srv")))

(describe "lazy-mcp-tool-fn"
  :var (answers call-args)
  (before-each
    (setq answers nil call-args nil)
    ;; mcp.el is absent here; stand in for the pieces the tool fn drives
    (spy-on 'mcp--parse-tool-call-result :and-call-fake #'identity)
    (spy-on 'ensure-mcp-server :and-call-fake
            (lambda (_name callback) (funcall callback 'conn)))
    (spy-on 'mcp-async-call-tool :and-call-fake
            (lambda (_conn _tool args success-fn _error-fn)
              (setq call-args args)
              (funcall success-fn "result"))))

  (it "answers with the tool result"
    (funcall (lazy-mcp-tool-fn "srv" "tool" '("query"))
             (lambda (r) (push r answers)) "hi")
    (expect answers :to-equal '("result"))
    (expect call-args :to-equal '(:query "hi")))

  ;; nil serializes to {} in JSON-RPC, which servers reject
  (it "drops the arguments gptel left out"
    (funcall (lazy-mcp-tool-fn "srv" "tool" '("query" "limit"))
             #'ignore nil 20)
    (expect call-args :to-equal '(:limit 20)))

  (it "answers with the server's error"
    (spy-on 'mcp-async-call-tool :and-call-fake
            (lambda (_conn _tool _args _success-fn error-fn)
              (funcall error-fn 42 "boom")))
    (funcall (lazy-mcp-tool-fn "srv" "tool" nil) (lambda (r) (push r answers)))
    (expect (car answers) :to-match "\\[42\\] boom"))

  (it "answers when the server never starts"
    (spy-on 'ensure-mcp-server :and-call-fake
            (lambda (_name callback) (funcall callback nil)))
    (funcall (lazy-mcp-tool-fn "srv" "tool" nil) (lambda (r) (push r answers)))
    (expect (car answers) :to-match "did not start"))

  ;; jsonrpc drops a timed-out request's continuation and calls nothing
  ;; back, so an unanswered call would leave gptel waiting forever
  (it "answers a call the server never responds to"
    (spy-on 'mcp-async-call-tool)
    (let ((mcp-tool-call-timeout 0.01))
      (funcall (lazy-mcp-tool-fn "srv" "tool" nil) (lambda (r) (push r answers)))
      (expect answers :to-be nil)
      (sleep-for 0.1)
      (expect (car answers) :to-match "did not answer")))

  (it "answers once when the result lands after the timeout"
    (let (late-success)
      (spy-on 'mcp-async-call-tool :and-call-fake
              (lambda (_conn _tool _args success-fn _error-fn)
                (setq late-success success-fn)))
      (let ((mcp-tool-call-timeout 0.01))
        (funcall (lazy-mcp-tool-fn "srv" "tool" nil)
                 (lambda (r) (push r answers))))
      (sleep-for 0.1)
      (funcall late-success "late")
      (expect (length answers) :to-equal 1)
      (expect (car answers) :to-match "did not answer")))

  (it "leaves no timer behind once it answers"
    (let ((before (length timer-list)))
      (funcall (lazy-mcp-tool-fn "srv" "tool" nil) (lambda (r) (push r answers)))
      (expect (length timer-list) :to-equal before))))

(describe "register-mcp-tools-lazy"
  :var (dir registered descriptions server)
  (before-each
    (setq dir (make-temp-file "mcp-servers" t)
          registered nil
          descriptions nil
          server (lambda (name body)
                   (let ((f (expand-file-name (concat name ".bb") dir)))
                     (with-temp-file f (insert "(ns server)\n" body))
                     (list name :command f))))
    ;; gptel is absent here; record what would have been registered
    (spy-on 'gptel-make-tool :and-call-fake
            (lambda (&rest args)
              (push (cons (plist-get args :category) (plist-get args :name))
                    registered)
              (push (cons (plist-get args :name) (plist-get args :description))
                    descriptions)))
    (spy-on 'lazy-mcp-tool-fn :and-return-value #'ignore)
    (spy-on 'display-warning))
  (after-each
    (delete-directory dir t))

  ;; the servers are walked in one pass, so an unguarded error used to drop
  ;; every server behind the one carrying the offending definition
  (it "skips a tool gptel rejects and keeps going"
    (let ((mcp-hub-servers
           (list (funcall server "first" "(def tools [{:name \"a\"}])\n")
                 (funcall server "broken"
                          (concat "(def tools\n"
                                  "  [{:name \"ok\"}\n"
                                  "   {:name \"bad\"\n"
                                  "    :inputSchema {:type \"object\"\n"
                                  "                  :properties {:x unresolved}}}])\n"))
                 (funcall server "last" "(def tools [{:name \"z\"}])\n"))))
      (register-mcp-tools-lazy))
    (expect (reverse registered)
            :to-equal '(("first" . "a") ("broken" . "ok") ("last" . "z")))
    (expect 'display-warning :to-have-been-called))

  (it "names the skipped tool and its server in the warning"
    (let ((mcp-hub-servers
           (list (funcall server "broken"
                          (concat "(def tools\n"
                                  "  [{:name \"bad\"\n"
                                  "    :inputSchema {:type \"object\"\n"
                                  "                  :properties {:x unresolved}}}])\n")))))
      (register-mcp-tools-lazy))
    (let ((msg (nth 1 (spy-calls-args-for 'display-warning 0))))
      (expect msg :to-match "broken")
      (expect msg :to-match "bad")))

  ;; gptel-make-tool accepts a description of any type and gptel serializes it
  ;; per request, so such a tool takes down every request instead of itself
  (it "skips a tool whose description stayed an unevaluated form"
    (let ((mcp-hub-servers
           (list (funcall server "broken"
                          (concat "(def tools\n"
                                  "  [{:name \"bad\" :description (str \"at \" (host))}\n"
                                  "   {:name \"ok\" :description \"fine\"}])\n")))))
      (register-mcp-tools-lazy))
    (expect (reverse registered) :to-equal '(("broken" . "ok")))
    (expect (nth 1 (spy-calls-args-for 'display-warning 0)) :to-match "bad"))

  (it "skips a tool whose arg description stayed an unevaluated form"
    (let ((mcp-hub-servers
           (list (funcall server "broken"
                          (concat "(def tools\n"
                                  "  [{:name \"bad\"\n"
                                  "    :inputSchema\n"
                                  "    {:type \"object\"\n"
                                  "     :properties {:q {:type \"string\"\n"
                                  "                      :description (str (fmt))}}}}])\n")))))
      (register-mcp-tools-lazy))
    (expect registered :to-be nil)
    (expect (nth 1 (spy-calls-args-for 'display-warning 0)) :to-match "bad"))

  (it "registers every tool when nothing is malformed"
    (let ((mcp-hub-servers
           (list (funcall server "fine" "(def tools [{:name \"a\"} {:name \"b\"}])\n"))))
      (register-mcp-tools-lazy))
    (expect (reverse registered) :to-equal '(("fine" . "a") ("fine" . "b")))
    (expect 'display-warning :not :to-have-been-called))

  (it "registers a (str ...) description as one string"
    (let ((mcp-hub-servers
           (list (funcall server "fine"
                          "(def tools [{:name \"a\" :description (str \"one \" \"two\")}])\n"))))
      (register-mcp-tools-lazy))
    (expect (cdr (assoc "a" descriptions)) :to-equal "one two")
    (expect 'display-warning :not :to-have-been-called))

  (it "skips a server whose source cannot be read and keeps going"
    ;; the skip must not hang on what display-warning returns
    (spy-on 'display-warning :and-return-value "warned")
    (let ((mcp-hub-servers
           (list (funcall server "broken" "(def tools [{:name \"a\"}\n")
                 (funcall server "fine" "(def tools [{:name \"b\"}])\n"))))
      (register-mcp-tools-lazy))
    (expect (reverse registered) :to-equal '(("fine" . "b")))
    (expect (nth 1 (spy-calls-args-for 'display-warning 0))
            :to-match "\\`broken: skipped all tools - "))

  (it "registers an async tool, its description empty when the source has none"
    (let ((mcp-hub-servers
           (list (funcall server "fine" "(def tools [{:name \"a\"}])\n"))))
      (register-mcp-tools-lazy))
    (let ((args (spy-calls-args-for 'gptel-make-tool 0)))
      (expect (plist-get args :description) :to-equal "")
      (expect (plist-get args :async) :to-be t)
      (expect (plist-get args :function) :to-be #'ignore))))

(describe "gptel-chat-directive"
  (before-each
    (spy-on 'eca-agents-md-content :and-call-fake
            (lambda (&rest _) "# AGENTS\nbe nice\n")))

  ;; the OAuth backend asserts "You are Claude Code", so a toolless request
  ;; carrying a file path draws a textual tool call instead of an answer
  (it "appends the no-tools note while gptel carries no tools"
    (let ((gptel-tools nil))
      (expect (gptel-chat-directive)
              :to-equal (concat "# AGENTS\nbe nice\n" gptel-toolless-directive))))

  (it "leaves the note off once tools are active"
    (let ((gptel-tools '(some-tool)))
      (expect (gptel-chat-directive) :to-equal "# AGENTS\nbe nice\n"))))

(describe "gptel-all-tools"
  :var (dir)
  (before-each
    ;; stands in for gptel-agent, which registers its tools as it loads
    (setq dir (make-temp-file "gptel-agent-stub" t))
    (with-temp-file (expand-file-name "gptel-agent.el" dir)
      (insert ";;; gptel-agent.el -*- lexical-binding: t; -*-\n"
              "(push '(\"gptel-agent\" (\"Bash\" . bash-tool)) gptel--known-tools)\n"
              "(provide 'gptel-agent)\n")))
  (after-each
    (delete-directory dir t))

  (it "returns the tools of every category"
    (let ((gptel--known-tools '(("slack" ("search" . search-tool)
                                         ("fetch" . fetch-tool))
                                ("k8s" ("pods" . pods-tool))))
          (features (cons 'gptel-agent features)))
      (expect (gptel-all-tools) :to-equal '(search-tool fetch-tool pods-tool))))

  ;; gptel-agent is deferred, so a chat opened before any agent session
  ;; would otherwise start without its tools
  (it "loads gptel-agent so its tools are among them"
    (let ((gptel--known-tools '(("slack" ("search" . search-tool))))
          (load-path (cons dir load-path))
          (features (remq 'gptel-agent features)))
      (expect (gptel-all-tools) :to-equal '(bash-tool search-tool)))))

(describe "gptel-rewrite-without-tools-a"
  ;; gptel is absent here; `cl-progv' stands in for its global switch
  (it "calls the function with its arguments while tools are off"
    (cl-progv '(gptel-use-tools) '(t)
      (expect (gptel-rewrite-without-tools-a
               (lambda (&rest args) (list args (symbol-value 'gptel-use-tools)))
               'msg 'dry)
              :to-equal '((msg dry) nil))))

  (it "turns the tools back on once the function returns"
    (cl-progv '(gptel-use-tools) '(t)
      (gptel-rewrite-without-tools-a #'ignore)
      (expect (symbol-value 'gptel-use-tools) :to-be t))))

(describe "gptel-send-show-model-a"
  :var (shown)
  (before-each
    (setq shown nil)
    (spy-on 'message :and-call-fake
            (lambda (format-string &rest args)
              (push (apply #'format format-string args) shown))))

  ;; the stand-in request is its own info plist
  (it "names the model of the request the send fired, not the buffer's"
    (with-temp-buffer
      (setq-local gptel--fsm-last '(:model qwen3.5:4b))
      (let ((gptel-model 'claude-opus-5-5))
        (cl-letf (((symbol-function 'gptel--fsm-live-p) (lambda (&rest _) t))
                  ((symbol-function 'gptel-fsm-info) #'identity))
          (gptel-send-show-model-a
           (lambda () (message "Querying %s..." "Ollama"))))))
    (expect shown :to-equal '("Querying Ollama:qwen3.5:4b...")))

  (it "falls back to the buffer's model before the request fires"
    (with-temp-buffer
      (setq-local gptel--fsm-last '(:model previous-model))
      (let ((gptel-model 'claude-opus-5-5))
        (cl-letf (((symbol-function 'gptel--fsm-live-p) #'ignore)
                  ((symbol-function 'gptel-fsm-info) #'identity))
          (gptel-send-show-model-a
           (lambda () (message "Querying %s..." "Claude-OAuth"))))))
    (expect shown :to-equal '("Querying Claude-OAuth:claude-opus-5-5...")))

  (it "passes other messages through and returns what the send returns"
    (expect (gptel-send-show-model-a
             (lambda (what) (message "Steering message %s" what) 'sent)
             "canceled")
            :to-be 'sent)
    (expect shown :to-equal '("Steering message canceled"))))

(describe "gptel-improve-text-handle-response"
  (it "ignores reasoning and tool chunks"
    ;; current gptel forwards (reasoning . TEXT) & friends to custom callbacks
    (spy-on 'switch-to-buffer-other-window)
    (expect (gptel-improve-text-handle-response '(reasoning . "") nil) :to-be nil)
    (expect (gptel-improve-text-handle-response '(tool-call . nil) nil) :to-be nil)
    (expect 'switch-to-buffer-other-window :not :to-have-been-called))

  (it "surfaces request failures from the info plist"
    (spy-on 'message)
    (gptel-improve-text-handle-response nil '(:status "429 Too Many Requests"))
    (expect 'message :to-have-been-called-with
            "gptel-improve-text failed: %s" "429 Too Many Requests"))

  (it "reports aborted requests"
    (spy-on 'message)
    (gptel-improve-text-handle-response 'abort '(:status "abort"))
    (expect 'message :to-have-been-called-with
            "gptel-improve-text: request aborted"))

  (it "shows string responses in a markdown side buffer"
    (spy-on 'markdown-mode)
    (spy-on 'switch-to-buffer-other-window)
    (gptel-improve-text-handle-response
     "variant 1\n\n---\n\nvariant 2" '(:data (:model "claude-x")))
    (let ((shown (car (spy-calls-args-for 'switch-to-buffer-other-window 0))))
      (expect (buffer-live-p shown) :to-be t)
      (expect (with-current-buffer shown (buffer-string))
              :to-equal "variant 1\n\n---\n\nvariant 2")
      (kill-buffer shown))
    (expect 'markdown-mode :to-have-been-called))

  (it "names the side buffer after the request's model, else gptel's"
    (spy-on 'markdown-mode)
    (spy-on 'switch-to-buffer-other-window)
    (let ((gptel-model 'buffer-model))
      (gptel-improve-text-handle-response "a" '(:data (:model "req-model")))
      (gptel-improve-text-handle-response "b" '(:status "200")))
    (expect (mapcar (lambda (call)
                      (let ((buf (car (spy-context-args call))))
                        (prog1 (buffer-name buf) (kill-buffer buf))))
                    (spy-calls-all 'switch-to-buffer-other-window))
            :to-equal '("* req-model *" "* buffer-model *")))

  (it "routes a response with an origin region into the variant picker"
    (spy-on 'switch-to-buffer-other-window)
    (let (shown)
      (cl-letf (((symbol-function 'gptel-improve-text-show-variants)
                 (lambda (variants region) (setq shown (list variants region)))))
        (gptel-improve-text-handle-response
         "v one\n\n---\n\nv two" '(:context (:improve-region (1 . 5)))))
      (expect shown :to-equal '(("v one" "v two") (1 . 5)))
      (expect 'switch-to-buffer-other-window :not :to-have-been-called)))

  (it "falls back to the side buffer when nothing parses as a variant"
    (spy-on 'markdown-mode)
    (spy-on 'switch-to-buffer-other-window)
    (let (shown)
      (cl-letf (((symbol-function 'gptel-improve-text-show-variants)
                 (lambda (&rest args) (setq shown args))))
        (gptel-improve-text-handle-response
         " \n " '(:context (:improve-region (1 . 5)) :data (:model "m"))))
      (expect shown :to-be nil))
    (let ((side (car (spy-calls-args-for 'switch-to-buffer-other-window 0))))
      (expect (buffer-live-p side) :to-be t)
      (kill-buffer side))))

(describe "gptel-improve-text-parse-variants"
  (it "splits on --- separator lines and trims each variant"
    (expect (gptel-improve-text-parse-variants
             "One is fine.\n\n---\n\nTwo is fine.\n\n---\n\nThree is fine.")
            :to-equal '("One is fine." "Two is fine." "Three is fine.")))

  (it "tolerates ragged separators"
    (expect (gptel-improve-text-parse-variants "One.\n ----- \nTwo.")
            :to-equal '("One." "Two.")))

  (it "keeps hyphen runs inside a line together"
    (expect (gptel-improve-text-parse-variants "keep --- this together")
            :to-equal '("keep --- this together")))

  (it "drops empty chunks from leading or trailing separators"
    (expect (gptel-improve-text-parse-variants "---\n\nOnly one.\n\n---")
            :to-equal '("Only one.")))

  (it "returns nil for blank text"
    (expect (gptel-improve-text-parse-variants "  \n ") :to-be nil))

  (it "returns trimmed, non-empty variants for any text"
    (stest/checking 'gptel-improve-text-parse-variants
                    '(:spec-test-check/opts (:num-tests 100))))

  (it "gives back the variants a model joined with ragged separators"
    (tc/checking "variants round trip" (:num-tests 60 :max-size 10)
        [[variants seps]
         (gen/bind
          (gen/not-empty
           (gen/list (gen/fmap (lambda (words) (string-join words " - "))
                               (gen/not-empty
                                (gen/list (gen/not-empty gen/string-alphanumeric))))))
          (lambda (vs)
            (gen/tuple (gen/return vs)
                       (gen/vector (gen/elements '("\n---\n" "\n\n---\n\n"
                                                   "\n ----- \n" "\n---\t\n"))
                                   (1- (length vs)) (1- (length vs))))))]
      (expect (gptel-improve-text-parse-variants
               (apply #'concat (car variants)
                      (seq-mapn #'concat seps (cdr variants))))
              :to-equal variants))))

(s/fdef gptel-improve-text-parse-variants
  :args (s/cat :text stringp)
  :ret (s/coll-of stringp)
  :fn (lambda (%)
        (cl-every (lambda (v) (and (not (string-empty-p v)) (equal v (string-trim v))))
                  (plist-get % :ret))))

(describe "gptel-improve-text-transient"
  ;; The model selector is gptel's suffix, keyed "-m" in its own definition.
  ;; A suffix's key is per-prefix, so `gptel-menu' taking it to "m" (in
  ;; modules/ai/config.el) says nothing about this prefix: it keeps the
  ;; inherited key unless its own layout names one.
  (it "keys the model selector on m, the key gptel-menu shows it on"
    (expect (plist-get (cdr (transient-get-suffix 'gptel-improve-text-transient
                                                  'gptel--infix-provider))
                       :key)
            :to-equal "m"))

  ;; Return arrives as <return>, which only falls back to RET while no
  ;; active map binds <return>; evil's org maps do, so both are keyed.
  (it "runs gptel-improve-text from RET and from <return>"
    (dolist (key '("RET" "<return>"))
      (expect (plist-get (cdr (transient-get-suffix
                               'gptel-improve-text-transient key))
                         :command)
              :to-be 'gptel-improve-text)))

  (it "drops the old C-<return> key"
    (expect (transient-get-suffix 'gptel-improve-text-transient "C-<return>")
            :to-throw 'error))

  (it "runs the summary from e"
    (expect (plist-get (cdr (transient-get-suffix
                             'gptel-improve-text-transient "e"))
                       :command)
            :to-be 'gptel-summarize))

  ;; transient clones the picker with these args, so a pick in this menu
  ;; writes its own variables and never gptel-model
  (it "points the model picker at the menu's own variables"
    (let ((spec (cdr (transient-get-suffix 'gptel-improve-text-transient
                                           'gptel--infix-provider))))
      (expect (plist-get spec :variable) :to-be 'gptel-improve-text-model)
      (expect (plist-get spec :backend) :to-be 'gptel-improve-text-backend)
      (expect (plist-get spec :set-value) :to-be 'gptel-improve-text-set-model)
      (expect (plist-get spec :init-value) :to-be 'gptel-improve-text-init-model))))

(describe "gptel-improve-text-set-model"
  (it "sets the global value even when gptel-menu asks for buffer scope"
    (let ((gptel-improve-text-model 'before))
      (with-temp-buffer
        (gptel-improve-text-set-model 'gptel-improve-text-model 'picked t)
        (expect (local-variable-p 'gptel-improve-text-model) :to-be nil)
        (expect (default-value 'gptel-improve-text-model) :to-be 'picked)))))

(describe "gptel-improve-text-init-model"
  (it "starts the menu's model as a copy of gptel's and keeps it after"
    (cl-progv '(gptel-backend) '(chat-backend)
      (let ((gptel-model 'chat-model)
            (gptel-improve-text-backend nil)
            (gptel-improve-text-model nil)
            (obj (transient-lisp-variable)))
        (gptel-improve-text-init-model obj)
        (expect (list gptel-improve-text-backend gptel-improve-text-model)
                :to-equal '(chat-backend chat-model))
        (expect (oref obj value) :to-be 'chat-model)
        ;; a later change of gptel's model leaves the menu's copy alone
        (setq gptel-model 'other-model)
        (gptel-improve-text-init-model obj)
        (expect gptel-improve-text-model :to-be 'chat-model)))))

(describe "gptel-improve-text variant picker"
  :var (origin picker region opened)
  (before-each
    (setq opened nil)
    (setq origin (generate-new-buffer " *variants-origin*"))
    (with-current-buffer origin (insert "Aa bad. Bb fine."))
    (setq region (with-current-buffer origin
                   (cons (copy-marker (point-min))
                         (copy-marker (point-max) t))))
    (spy-on 'switch-to-buffer-other-window)
    (gptel-improve-text-show-variants
     '("Aa one. Bb fine." "Aa two. Bb fine." "Aa  bad. Bb fine.")
     region)
    (setq picker (car (spy-calls-args-for 'switch-to-buffer-other-window 0))))
  (after-each
    (when (buffer-live-p picker) (kill-buffer picker))
    (when (buffer-live-p origin) (kill-buffer origin)))

  (cl-macrolet ((with-pick-stubs (&rest body)
                  ;; batch has no picker window; land review buffer
                  ;; switches on set-buffer and observe the transient
                  `(cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer)
                             ((symbol-function 'smerge-transient)
                              (lambda () (setq opened t))))
                     ,@body)))

    (it "renders numbered sections carrying their variant index"
      (with-current-buffer picker
        (expect (point) :to-equal (point-min))
        (expect (buffer-substring-no-properties (point-min) (point-max))
                :to-equal (concat " 1 \nAa one. Bb fine.\n\n"
                                  " 2 \nAa two. Bb fine.\n\n"
                                  " 3 \nAa  bad. Bb fine.\n\n"))
        (expect visual-line-mode :to-be t)
        (expect (length gptel-improve-text-variants) :to-equal 3)
        (expect buffer-read-only :to-be t)
        (expect gptel-improve-text-origin :to-be region)
        (goto-char (point-min))
        (search-forward "Aa two")
        (expect (get-text-property (match-beginning 0)
                                   'gptel-improve-text-variant)
                :to-equal 2)))

    (it "covers the whole content with the picker keymap"
      (with-current-buffer picker
        (expect (get-text-property (point-min) 'keymap)
                :to-be gptel-improve-text-variants-map)
        (expect (get-text-property (1- (point-max)) 'keymap)
                :to-be gptel-improve-text-variants-map)))

    (it "advertises the keys in the header line"
      (with-current-buffer picker
        (let ((legend (substring-no-properties header-line-format)))
          (dolist (chunk '("RET pick this" "1 pick nth" "q dismiss"))
            (expect legend :to-match (regexp-quote chunk))))))

    (it "lands the variant at point as sentence conflicts in the origin"
      (with-current-buffer picker
        (goto-char (text-property-any (point-min) (point-max)
                                      'gptel-improve-text-variant 2))
        (with-pick-stubs (gptel-improve-text-pick-variant)))
      (expect (buffer-live-p picker) :to-be nil)
      (with-current-buffer origin
        (expect (buffer-string) :to-equal
                (concat "<<<<<<< original\nAa bad. \n=======\n"
                        "Aa two. \n>>>>>>> variant 2\nBb fine."))
        (expect smerge-mode :to-be-truthy)
        ;; point sits inside the first conflict, ready for u/l
        (expect (looking-at-p "Aa bad") :to-be-truthy))
      (expect opened :to-be t)
      (expect (marker-buffer (car region)) :to-be nil)
      (expect (marker-buffer (cdr region)) :to-be nil))

    (it "dismissing kills the picker"
      (save-window-excursion
        (switch-to-buffer picker)
        (gptel-improve-text-dismiss-variants))
      (expect (buffer-live-p picker) :to-be nil))

    (it "dispatches on the digit that invoked pick-nth, not on point"
      (with-current-buffer picker
        (goto-char (text-property-any (point-min) (point-max)
                                      'gptel-improve-text-variant 2))
        (with-pick-stubs
         (let ((last-command-event ?1))
           (gptel-improve-text-pick-nth-variant))))
      (with-current-buffer origin
        (expect (buffer-string) :to-match ">>>>>>> variant 1$")))

    (it "keeps the picker open when the variant only differs in whitespace"
      (with-current-buffer picker
        (with-pick-stubs
         (let ((last-command-event ?3))
           (gptel-improve-text-pick-nth-variant))))
      (expect (buffer-live-p picker) :to-be t)
      (with-current-buffer origin
        (expect (buffer-string) :to-equal "Aa bad. Bb fine.")
        (expect (bound-and-true-p smerge-mode) :to-be nil))
      (expect opened :to-be nil))

    (it "resolving the review rejoins the text and records last-region"
      (with-current-buffer picker
        (with-pick-stubs
         (let ((last-command-event ?2))
           (gptel-improve-text-pick-nth-variant))))
      (with-current-buffer origin
        (goto-char (point-min))
        (re-search-forward "^<<<<<<< " nil t)
        (smerge-keep-lower)
        (run-hooks 'post-command-hook)
        (expect (buffer-string) :to-equal "Aa two. Bb fine.")
        (expect (buffer-substring-no-properties
                 (car gptel-improve-text-last-region)
                 (cdr gptel-improve-text-last-region))
                :to-equal "Aa two. Bb fine.")))

    (it "refuses to pick when the origin buffer is gone"
      (kill-buffer origin)
      (with-current-buffer picker
        (goto-char (point-min))
        (expect (gptel-improve-text-pick-variant) :to-throw 'user-error))
      (expect (buffer-live-p picker) :to-be t))

    (it "refuses when point is past every variant"
      (with-current-buffer picker
        (goto-char (point-max))
        (expect (gptel-improve-text-pick-variant) :to-throw 'user-error)))))

;; No evil here, so the comma keys are out of reach; they live in
;; tests/e2e/rewrite-pending-keys.el.

(defun gptel-tests--rewrite-overlay (beg end &optional text)
  "A stand-in for the overlay gptel's rewrite callback leaves behind."
  (let ((ov (make-overlay beg end)))
    (overlay-put ov 'gptel-rewrite (or text "improved"))
    (overlay-put ov 'status (list " Ready" "" "" ""))
    ov))

(describe "gptel-rewrite-pending-overlays"
  (it "keeps only overlays still holding a region to resolve"
    (with-temp-buffer
      (insert "one two three four")
      (let* ((live (gptel-tests--rewrite-overlay 1 4))
             (accepted (gptel-tests--rewrite-overlay 5 5))  ;collapsed
             (rejected (gptel-tests--rewrite-overlay 9 14))
             (foreign (make-overlay 15 18))
             (gptel--rewrite-overlays (list live accepted rejected foreign)))
        (delete-overlay rejected)
        (expect (gptel-rewrite-pending-overlays) :to-equal (list live))))))

(describe "gptel-rewrite-overlay-anywhere-a"
  (it "falls back to the only pending rewrite when point is outside it"
    (with-temp-buffer
      (insert "prefix REGION suffix")
      (let* ((ov (gptel-tests--rewrite-overlay 8 14))
             (gptel--rewrite-overlays (list ov)))
        (goto-char (point-min))
        (expect (gptel-rewrite-overlay-anywhere-a
                 (lambda (&rest _) (user-error "not at point")))
                :to-be ov))))

  (it "refuses to guess between several, naming the count and the nav keys"
    (with-temp-buffer
      (insert "prefix ONE middle TWO suffix")
      ;; whatever the config binds navigation to, the message must say it
      (let* ((gptel-rewrite-pending-mode-map
              (define-keymap "M-]" 'gptel--rewrite-next
                             "M-[" 'gptel--rewrite-previous))
             (gptel--rewrite-overlays
              (list (gptel-tests--rewrite-overlay 8 11)
                    (gptel-tests--rewrite-overlay 19 22))))
        (goto-char (point-min))
        (expect (gptel-rewrite-overlay-anywhere-a
                 (lambda (&rest _) (user-error "not at point")))
                :to-throw 'user-error
                '("2 rewrites pending - move onto one with M-] / M-[")))))

  (it "defers to the overlay at point even when several are pending"
    (with-temp-buffer
      (insert "prefix ONE middle TWO suffix")
      (let* ((wanted (gptel-tests--rewrite-overlay 19 22))
             (gptel--rewrite-overlays
              (list (gptel-tests--rewrite-overlay 8 11) wanted)))
        (expect (gptel-rewrite-overlay-anywhere-a (lambda (&rest _) wanted))
                :to-be wanted))))

  (it "reports unbound navigation rather than naming a key that is not there"
    (with-temp-buffer
      (insert "prefix ONE middle TWO suffix")
      (let* ((gptel-rewrite-pending-mode-map (make-sparse-keymap))
             (gptel--rewrite-overlays
              (list (gptel-tests--rewrite-overlay 8 11)
                    (gptel-tests--rewrite-overlay 19 22))))
        (goto-char (point-min))
        (expect (gptel-rewrite-overlay-anywhere-a
                 (lambda (&rest _) (user-error "not at point")))
                :to-throw 'user-error
                '("2 rewrites pending - move onto one with ? / ?")))))

  (it "says so when nothing is waiting"
    (with-temp-buffer
      (let ((gptel--rewrite-overlays nil))
        (expect (gptel-rewrite-overlay-anywhere-a
                 (lambda (&rest _) (user-error "not at point")))
                :to-throw 'user-error
                '("No rewrite is waiting for a verdict"))))))

(describe "gptel-rewrite-sync-pending-mode"
  (it "turns the mode off once the last rewrite is resolved"
    (with-temp-buffer
      (insert "prefix REGION suffix")
      (let* ((ov (gptel-tests--rewrite-overlay 8 14))
             (gptel--rewrite-overlays (list ov)))
        (gptel-rewrite-sync-pending-mode)
        (expect gptel-rewrite-pending-mode :to-be t)
        (expect (memq #'gptel-rewrite-sync-pending-mode post-command-hook)
                :to-be-truthy)
        ;; a rewrite can also end by the region going away under it
        (delete-overlay ov)
        (gptel-rewrite-sync-pending-mode)
        (expect gptel-rewrite-pending-mode :to-be nil)
        (expect (memq #'gptel-rewrite-sync-pending-mode post-command-hook)
                :to-be nil)))))

(describe "gptel-rewrite-ready-banner"
  :var (captured)
  (before-each
    (setq captured nil)
    (defvar gptel-rewrite-actions-map nil)
    (setq gptel-rewrite-actions-map
          (define-keymap
            "<mouse-1>" 'gptel--rewrite-accept
            "C-c C-a" 'gptel--rewrite-accept
            "C-c C-m" 'gptel-rewrite-merge-sentences
            "C-c C-d" 'gptel--rewrite-diff
            "C-c C-e" 'gptel--rewrite-ediff
            "C-c C-r" 'gptel--rewrite-iterate))
    (setq gptel-rewrite-pending-mode-map
          (define-keymap "C-c C-k" 'gptel--rewrite-reject)))
  (after-each
    (setq gptel-rewrite-pending-mode-map (make-sparse-keymap)))

  (it "renders every action with its key, skipping mouse bindings"
    (with-temp-buffer
      (cl-letf (((symbol-function 'gptel--rewrite-update-status)
                 (lambda (_ov msg &rest _) (setq captured msg))))
        (gptel-rewrite-ready-banner 'fake-ov)
        (expect captured :to-match "\\` C-c C-a accept")
        ;; C-c C-m canonicalizes to C-c RET (C-m = RET)
        (dolist (chunk '("C-c C-a accept" "C-c RET merge" "C-c C-d diff"
                         "C-c C-e ediff" "C-c C-r iterate" "C-c C-k reject"))
          (expect captured :to-match (regexp-quote chunk)))
        (expect captured :not :to-match "mouse"))))

  (it "arms the pending mode so the keys answer across the buffer"
    (with-temp-buffer
      (cl-letf (((symbol-function 'gptel--rewrite-update-status) #'ignore))
        (gptel-rewrite-ready-banner 'fake-ov)
        (expect gptel-rewrite-pending-mode :to-be t))))

  (it "falls back to ? for unbound actions"
    (with-temp-buffer
      (setq gptel-rewrite-actions-map (define-keymap))
      (cl-letf (((symbol-function 'gptel--rewrite-update-status)
                 (lambda (_ov msg &rest _) (setq captured msg))))
        (gptel-rewrite-ready-banner 'fake-ov)
        (expect captured :to-match (regexp-quote "? accept"))))))

(describe "keymap-hint-segment"
  (it "prefers the shortest key, squeezing single-char evil sequences"
    (let ((map (make-sparse-keymap)))
      (keymap-set map "C-c ^ n" 'fake-next)
      (keymap-set map "<normal-state> ] ]" 'fake-next)
      (expect (substring-no-properties
               (keymap-hint-segment map 'fake-next "next" 'success))
              :to-equal "]] next")))

  (it "searches every map it is handed, squeezing the winner"
    (let ((overlay-map (define-keymap "C-c C-a" 'fake-accept))
          (pending-map (define-keymap ", ," 'fake-accept)))
      (expect (substring-no-properties
               (keymap-hint-segment (list pending-map overlay-map)
                                    'fake-accept "accept" 'success))
              :to-equal ",, accept")))

  (it "keeps separator spaces between multi-char tokens"
    (let ((map (make-sparse-keymap)))
      (keymap-set map "C-c ^ n" 'fake-next)
      (expect (substring-no-properties
               (keymap-hint-segment map 'fake-next "next" 'success))
              :to-equal "C-c ^ n next")))

  (it "ignores non-normal evil state bindings"
    (let ((map (make-sparse-keymap)))
      (keymap-set map "<visual-state> x" 'fake-cmd)
      (expect (substring-no-properties
               (keymap-hint-segment map 'fake-cmd "cmd" 'success))
              :to-equal "? cmd")))

  (it "breaks length ties toward the lowest key, so a digit run reads as 1"
    (let ((map (make-sparse-keymap)))
      (dotimes (i 9)
        (keymap-set map (number-to-string (1+ i)) 'fake-pick))
      (expect (substring-no-properties
               (keymap-hint-segment map 'fake-pick "pick" 'success))
              :to-equal "1 pick")))

  (it "breaks the tie the same way whichever key was bound first"
    (dolist (order '(("1" "2") ("2" "1")))
      (let ((map (make-sparse-keymap)))
        (dolist (key order) (keymap-set map key 'fake-pick))
        (expect (substring-no-properties
                 (keymap-hint-segment map 'fake-pick "pick" 'success))
                :to-equal "1 pick"))))

  (it "shows a bound key no other binding beats on length, then on order"
    (tc/checking "shortest key" (:num-tests 60)
        [keys (gen/not-empty
               (gen/set (gen/elements '("a" "b" "1" "2" "C-c x" "C-c y"
                                        "] ]" "] [" "<f5>"))))]
      (let ((map (make-sparse-keymap)))
        (dolist (key keys) (keymap-set map key 'fake-cmd))
        (let* ((shown (substring-no-properties
                       (keymap-hint-segment map 'fake-cmd "go" 'success)))
               (desc (key-description (kbd (string-remove-suffix " go" shown)))))
          (expect (lookup-key map (kbd desc)) :to-be 'fake-cmd)
          (expect (seq-filter (lambda (key)
                                (or (< (length key) (length desc))
                                    (and (= (length key) (length desc))
                                         (string< key desc))))
                              keys)
                  :to-be nil))))))

(describe "keymap-hint-line"
  (it "joins the segments with a │ separator"
    (let ((map (define-keymap "a" 'fake-a "b" 'fake-b)))
      (expect (substring-no-properties
               (keymap-hint-line map '((fake-a "one" success) (fake-b "two" error))))
              :to-equal "a one │ b two"))))

(describe "gptel-rewrite-pending-mode"
  (it "renormalizes evil's keymaps as it toggles"
    (spy-on 'evil-normalize-keymaps)
    (with-temp-buffer
      (gptel-rewrite-pending-mode 1)
      (gptel-rewrite-pending-mode -1))
    (expect (spy-calls-count 'evil-normalize-keymaps) :to-equal 2)))

(describe "gptel-rewrite-pending-key"
  :var (map)
  (before-each (setq map (make-sparse-keymap)))

  (it "drops evil's normal-state pseudo-key"
    (define-key map [normal-state ?,] 'fake-cmd)
    (let ((gptel-rewrite-pending-mode-map map))
      (expect (gptel-rewrite-pending-key 'fake-cmd) :to-equal [?,])))

  (it "skips keys bound only in a state other than normal"
    (define-key map [insert-state ?,] 'fake-cmd)
    (let ((gptel-rewrite-pending-mode-map map))
      (expect (gptel-rewrite-pending-key 'fake-cmd) :to-be nil)))

  (it "prefers the shortest key"
    (define-key map [?\C-c ?\C-k] 'fake-cmd)
    (define-key map [normal-state ?k] 'fake-cmd)
    (let ((gptel-rewrite-pending-mode-map map))
      (expect (gptel-rewrite-pending-key 'fake-cmd) :to-equal [?k]))))

(describe "gptel-rewrite-sentence-split"
  (it "concatenates back to the exact input"
    (dolist (text '("One. Two. Three."
                    "Single line paragraph. With two sentences.\n\nSecond paragraph here. Also two sentences."
                    "A sentence\nhard-wrapped across lines. Another one."
                    "No trailing newline at all"
                    "* Org heading\nBody sentence one. Body sentence two.\n"
                    "Double  spaced.  Sentences  here."))
      (expect (apply #'concat (gptel-rewrite-sentence-split text))
              :to-equal text)))

  (it "keeps inter-sentence whitespace on the preceding chunk"
    (expect (gptel-rewrite-sentence-split "One. Two.")
            :to-equal '("One. " "Two.")))

  (it "splits any string into chunks that concatenate back to it"
    (stest/checking 'gptel-rewrite-sentence-split
                    '(:spec-test-check/opts (:num-tests 100))))

  (it "splits prose into non-empty chunks that concatenate back to it"
    (tc/checking "sentence split" (:num-tests 80 :max-size 20)
        [pieces (gen/list (gen/elements '("Aa" "bb" "." "?" "!" " " "  " "\n"
                                          "\n\n" "\"" ")" "e.g." "Dr." "\t")))]
      (let* ((text (apply #'concat pieces))
             (chunks (gptel-rewrite-sentence-split text)))
        (expect (apply #'concat chunks) :to-equal text)
        (expect (seq-filter #'string-empty-p chunks) :to-be nil)))))

(s/fdef gptel-rewrite-sentence-split
  :args (s/cat :text stringp)
  :ret (s/coll-of stringp)
  :fn (lambda (%)
        (equal (apply #'concat (plist-get % :ret))
               (map-nested-elt % '(:args :text)))))

(defun gptel-tests--apply-hunks (old new hunks)
  "Patch OLD with HUNKS, taking each hunk's replacement lines from NEW."
  (seq-reduce (pcase-lambda (lines `(,ob ,oe ,nb ,ne))
                (append (seq-take lines (1- ob))
                        (seq-subseq new (1- nb) ne)
                        (seq-drop lines oe)))
              (reverse hunks)
              old))

(describe "gptel-rewrite-sentence-hunks"
  (it "returns nil for identical lists"
    (expect (gptel-rewrite-sentence-hunks '("a" "b") '("a" "b")) :to-be nil))

  (it "reports a change hunk"
    (expect (gptel-rewrite-sentence-hunks '("a" "b" "c") '("a" "x" "c"))
            :to-equal '((2 2 2 2))))

  (it "reports a deletion as an empty new side"
    (expect (gptel-rewrite-sentence-hunks '("a" "b" "c") '("a" "c"))
            :to-equal '((2 2 2 1))))

  (it "reports an insertion as an empty old side"
    (expect (gptel-rewrite-sentence-hunks '("a" "c") '("a" "b" "c"))
            :to-equal '((2 1 2 2))))

  (it "reports a change that spans several new lines"
    (expect (gptel-rewrite-sentence-hunks '("a") '("b" "c"))
            :to-equal '((1 1 1 2))))

  (it "gives hunks that patch the old lines into the new ones"
    (tc/checking "patch" (:num-tests 25 :max-size 8)
        [old (gen/list (gen/elements '("a" "b" "c")))
         new (gen/list (gen/elements '("a" "b" "c")))]
      (let ((hunks (gptel-rewrite-sentence-hunks old new)))
        (expect (gptel-tests--apply-hunks old new hunks) :to-equal new)
        (expect (null hunks) :to-be (equal old new)))))

  (it "covers everything in one hunk when diff is in trouble"
    (spy-on 'call-process :and-return-value 2)
    (expect (gptel-rewrite-sentence-hunks '("a" "b") '("c" "d" "e"))
            :to-equal '((1 2 1 3))))

  (it "leaves no temp file behind"
    (let ((temporary-file-directory
           (file-name-as-directory (make-temp-file "hunks" t))))
      (unwind-protect
          (progn
            (gptel-rewrite-sentence-hunks '("a") '("b"))
            (expect (directory-files temporary-file-directory nil "\\`[^.]")
                    :to-be nil))
        (delete-directory temporary-file-directory t)))))

(describe "gptel-rewrite-sentence-conflicts"
  (it "returns nil when only whitespace differs"
    (expect (gptel-rewrite-sentence-conflicts "A.  B." "A. B." "M") :to-be nil))

  (it "sees a space the rewrite drops inside a sentence"
    (expect (gptel-rewrite-sentence-conflicts "I am here." "Iam here." "M")
            :to-be-truthy))

  (it "conflicts only the changed sentences, equal runs verbatim"
    (let ((merged (gptel-rewrite-sentence-conflicts
                   "One is fine. Twoo bad. Three is fine. Fourr bad."
                   "One is fine. Two bad. Three is fine. Four bad."
                   "M")))
      (expect (substring-no-properties merged) :to-equal
              (concat "One is fine. \n"
                      "<<<<<<< original\nTwoo bad. \n=======\nTwo bad. \n>>>>>>> M\n"
                      "Three is fine. \n"
                      "<<<<<<< original\nFourr bad.\n=======\nFour bad.\n>>>>>>> M\n"))))

  (it "marks every injected newline with the glue property"
    (let ((merged (gptel-rewrite-sentence-conflicts "Aa. Bb." "Aa. Xx." "M")))
      (dotimes (i (length merged))
        (when (eq (aref merged i) ?\n)
          (expect (get-text-property i 'gptel-rewrite-glue merged) :to-be t)))))

  (it "renders deletions with an empty lower side"
    (let ((merged (gptel-rewrite-sentence-conflicts "Keep. Drop me. End." "Keep. End." "M")))
      (expect (substring-no-properties merged)
              :to-match "<<<<<<< original\nDrop me. \n=======\n>>>>>>> M")))

  (it "renders insertions with an empty upper side"
    (let ((merged (gptel-rewrite-sentence-conflicts "Keep. End." "Keep. Add me. End." "M")))
      (expect (substring-no-properties merged)
              :to-match "<<<<<<< original\n=======\nAdd me. \n>>>>>>> M")))

  (it "starts with a marker when the first sentence changed"
    (expect (substring-no-properties
             (gptel-rewrite-sentence-conflicts "Bad start. Fine." "Good start. Fine." "M"))
            :to-match "\\`<<<<<<< original\n")))

(describe "sentence merge smerge roundtrips"
  :var (buf)
  (before-all (require 'smerge-mode))
  (before-each (setq buf (generate-new-buffer " *roundtrip*")))
  (after-each (when (buffer-live-p buf) (kill-buffer buf)))

  (cl-flet ((resolve-all (original improved keeps)
              ;; KEEPS: list of smerge commands, one per conflict in order
              (with-current-buffer buf
                (insert (gptel-rewrite-sentence-conflicts original improved "M"))
                (smerge-mode 1)
                (gptel-rewrite-arm-review-cleanup (point-min) (point-max))
                (dolist (keep keeps)
                  ;; land inside the first remaining conflict; smerge-next
                  ;; would skip a conflict sitting at point
                  (goto-char (point-min))
                  (re-search-forward "^<<<<<<< " nil t)
                  (funcall keep)
                  (run-hooks 'post-command-hook))
                (buffer-string))))

    (it "keep-lower everywhere reproduces the improved text"
      (expect (resolve-all "Aa bad. Bb fine. Cc bad."
                           "Aa good. Bb fine. Cc good."
                           (list #'smerge-keep-lower #'smerge-keep-lower))
              :to-equal "Aa good. Bb fine. Cc good."))

    (it "keep-upper everywhere reproduces the original exactly"
      (expect (resolve-all "Aa bad. Bb fine. Cc bad."
                           "Aa good. Bb fine. Cc good."
                           (list #'smerge-keep-upper #'smerge-keep-upper))
              :to-equal "Aa bad. Bb fine. Cc bad."))

    (it "cherry-picks per sentence"
      (expect (resolve-all "Aa bad. Bb fine. Cc bad."
                           "Aa good. Bb fine. Cc good."
                           (list #'smerge-keep-lower #'smerge-keep-upper))
              :to-equal "Aa good. Bb fine. Cc bad."))

    (it "rejoins a multi-paragraph region preserving paragraph breaks"
      (expect (resolve-all "Para one baad.\n\nPara two fine. Tail baad."
                           "Para one good.\n\nPara two fine. Tail good."
                           (list #'smerge-keep-lower #'smerge-keep-lower))
              :to-equal "Para one good.\n\nPara two fine. Tail good."))

    (it "keeps the space before a sentence the rewrite appends"
      (expect (resolve-all "Aa." "Aa. Bb." (list #'smerge-keep-lower))
              :to-equal "Aa. Bb.")))

  (it "leaves the buffer alone until the last conflict resolves"
    (with-current-buffer buf
      (insert (gptel-rewrite-sentence-conflicts
               "Aa bad. Bb fine. Cc bad." "Aa good. Bb fine. Cc good." "M"))
      (smerge-mode 1)
      (gptel-rewrite-arm-review-cleanup (point-min) (point-max))
      (goto-char (point-min))
      (re-search-forward "^<<<<<<< " nil t)
      (smerge-keep-lower)
      (run-hooks 'post-command-hook)
      (expect (buffer-string) :to-match "^<<<<<<< original")
      (expect smerge-mode :to-be-truthy)
      (expect (car-safe header-line-format) :to-equal " REVIEW ")))

  (it "resolves to the original side by side, and to the rewrite's words"
    (cl-flet ((resolve (merged keep)
                (with-temp-buffer
                  (insert merged)
                  (smerge-mode 1)
                  (gptel-rewrite-arm-review-cleanup (point-min) (point-max))
                  (while (progn (goto-char (point-min))
                                (re-search-forward "^<<<<<<< " nil t))
                    (funcall keep)
                    (run-hooks 'post-command-hook))
                  (buffer-substring-no-properties (point-min) (point-max)))))
      (tc/checking "merge round trip" (:num-tests 15 :max-size 4)
          [old (gen/not-empty (gen/list (gen/elements '("Aa bad. " "Bb fine. " "Cc ok? "
                                                        "Dd now!\n\n" "Ee here.\n"))))
           new (gen/not-empty (gen/list (gen/elements '("Aa good. " "Bb fine. " "Cc ok? "
                                                        "Dd now!\n\n" "Ff new.\n"))))]
        (let* ((original (string-trim-right (apply #'concat old)))
               (improved (string-trim-right (apply #'concat new)))
               (merged (gptel-rewrite-sentence-conflicts original improved "M")))
          (if merged
              (progn
                (expect (resolve merged #'smerge-keep-upper) :to-equal original)
                (expect (split-string (resolve merged #'smerge-keep-lower))
                        :to-equal (split-string improved)))
            (expect (split-string original) :to-equal (split-string improved))))))))

(describe "gptel-rewrite-arm-review-cleanup"
  :var (buf)
  (before-all (require 'smerge-mode))
  (before-each
    (setq buf (generate-new-buffer " *review*"))
    (spy-on 'message))
  (after-each (kill-buffer buf))

  (cl-flet ((conflict ()
              (mapconcat (lambda (line) (concat line gptel-rewrite-glue-newline))
                         '("<<<<<<< original" "A" "=======" "B" ">>>>>>> M")
                         ""))
            (review-hooks ()
              (and (local-variable-p 'post-command-hook)
                   (seq-remove #'symbolp post-command-hook))))

    (it "waits while a conflict remains in the region, wherever point is"
      (with-current-buffer buf
        (insert (conflict))
        (let ((end (point)))
          (insert "tail")
          (smerge-mode 1)
          (setq header-line-format "saved")
          (gptel-rewrite-arm-review-cleanup (point-min) end))
        (goto-char (point-max))
        (run-hooks 'post-command-hook)
        (expect (car-safe header-line-format) :to-equal " REVIEW ")
        (expect smerge-mode :to-be-truthy)
        (expect (review-hooks) :to-be-truthy)))

    (it "finishes once the last conflict goes, glue out, header back, smerge off"
      (with-current-buffer buf
        (insert (conflict))
        (smerge-mode 1)
        (setq header-line-format "saved")
        (gptel-rewrite-arm-review-cleanup (point-min) (point-max))
        ;; the resolution lands where the whole region was
        (delete-region (point-min) (point-max))
        (insert "B" gptel-rewrite-glue-newline)
        (run-hooks 'post-command-hook)
        (expect (buffer-string) :to-equal "B")
        (expect header-line-format :to-equal "saved")
        (expect smerge-mode :to-be nil)
        (expect (review-hooks) :to-be nil)
        (expect 'message :to-have-been-called-with "improve-text: review complete")
        (expect (buffer-substring (car gptel-improve-text-last-region)
                                  (cdr gptel-improve-text-last-region))
                :to-equal "B")
        (expect (marker-insertion-type (cdr gptel-improve-text-last-region))
                :to-be t)))

    (it "keeps smerge on while a conflict remains elsewhere"
      (with-current-buffer buf
        (insert "<<<<<<< a\nx\n=======\ny\n>>>>>>> b\n")
        (let ((beg (point)))
          (insert (conflict))
          (smerge-mode 1)
          (setq header-line-format "saved")
          (gptel-rewrite-arm-review-cleanup beg (point-max))
          (delete-region beg (point-max))
          (goto-char beg)
          (insert "B"))
        (run-hooks 'post-command-hook)
        (expect header-line-format :to-equal "saved")
        (expect smerge-mode :to-be-truthy)))))

(describe "gptel-rewrite-review-header"
  (before-all (require 'smerge-mode))

  (it "opens with the REVIEW badge and a separator before the keys"
    (expect (mapconcat #'substring-no-properties
                       (seq-take (gptel-rewrite-review-header) 2) "")
            :to-equal " REVIEW │ ")))

(describe "gptel-rewrite-review-go"
  (before-each (spy-on 'smerge-transient))

  (it "lands inside the first conflict after text that precedes it"
    (with-temp-buffer
      (insert "pre text\n<<<<<<< original\nA\n=======\nB\n>>>>>>> M\n")
      (gptel-rewrite-review-go (point-min))
      (expect (looking-at-p "A$") :to-be-truthy)))

  (it "lands inside a conflict that starts at the position"
    (with-temp-buffer
      (insert "pre\n<<<<<<< original\nA\n=======\nB\n>>>>>>> M\n")
      (gptel-rewrite-review-go 5)
      (expect (looking-at-p "A$") :to-be-truthy)))

  (it "moves on a line when no conflict follows"
    (with-temp-buffer
      (insert "abc\ndef\n")
      (gptel-rewrite-review-go (point-min))
      (expect (looking-at-p "def") :to-be-truthy))))

(describe "gptel-rewrite-merge-sentences"
  :var (buf ov rejected)
  (before-each
    (setq rejected nil)
    (setq buf (generate-new-buffer " *merge-cmd*")))
  (after-each
    (when (buffer-live-p buf) (kill-buffer buf)))

  (it "replaces the region with conflicts and enables smerge"
    (with-current-buffer buf
      (insert "prefix line\nAa bad. Bb fine.\nsuffix line")
      (setq ov (make-overlay 13 29))    ;the middle line
      (overlay-put ov 'gptel-rewrite "Aa good. Bb fine.")
      (cl-letf (((symbol-function 'gptel--rewrite-reject)
                 (lambda (ovs) (setq rejected ovs))))
        (gptel-rewrite-merge-sentences (list ov)))
      (expect (buffer-string) :to-match "^<<<<<<< original\nAa bad. \n")
      (expect (buffer-string) :to-match "^Aa good. \n")
      ;; no gptel backend here to name the rewrite after
      (expect (buffer-string) :to-match "^>>>>>>> rewrite$")
      (expect smerge-mode :to-be-truthy)
      (expect rejected :to-equal (list ov))
      ;; surrounding lines untouched
      (expect (buffer-string) :to-match "\\`prefix line\n")
      (expect (buffer-string) :to-match "suffix line\\'")))

  (it "survives duplicate and evaporated overlay entries"
    ;; iterating re-pushes the same overlay; the first merge evaporates it
    (with-current-buffer buf
      (insert "Aa bad. Bb fine.")
      (setq ov (make-overlay (point-min) (point-max)))
      (overlay-put ov 'evaporate t)
      (overlay-put ov 'gptel-rewrite "Aa good. Bb fine.")
      (cl-letf (((symbol-function 'gptel--rewrite-reject) #'ignore))
        (gptel-rewrite-merge-sentences (list ov ov)))
      (expect (count-matches "^<<<<<<<" (point-min) (point-max)) :to-equal 1)))

  (it "leaves point inside the first conflict, ready for u/l"
    (with-current-buffer buf
      (insert "Aa bad. Bb fine.")
      (setq ov (make-overlay (point-min) (point-max)))
      (overlay-put ov 'gptel-rewrite "Aa good. Bb fine.")
      (cl-letf (((symbol-function 'gptel--rewrite-reject) #'ignore))
        (gptel-rewrite-merge-sentences (list ov)))
      (expect (looking-at-p "Aa bad") :to-be-truthy)
      (expect (save-excursion (smerge-match-conflict) t) :to-be t)))

  (it "opens the smerge transient after inserting conflicts"
    (with-current-buffer buf
      (insert "Aa bad. Bb fine.")
      (setq ov (make-overlay (point-min) (point-max)))
      (overlay-put ov 'gptel-rewrite "Aa good. Bb fine.")
      (let (opened)
        (cl-letf (((symbol-function 'gptel--rewrite-reject) #'ignore)
                  ((symbol-function 'smerge-transient)
                   (lambda () (setq opened t))))
          (gptel-rewrite-merge-sentences (list ov)))
        (expect opened :to-be t))))

  (it "keeps the transient closed on whitespace-only rewrites"
    (with-current-buffer buf
      (insert "Aa fine.  Bb fine.")
      (setq ov (make-overlay (point-min) (point-max)))
      (overlay-put ov 'gptel-rewrite "Aa fine. Bb fine.")
      (let (opened)
        (cl-letf (((symbol-function 'gptel--rewrite-reject) #'ignore)
                  ((symbol-function 'smerge-transient)
                   (lambda () (setq opened t))))
          (gptel-rewrite-merge-sentences (list ov)))
        (expect opened :to-be nil))))

  (it "keeps the original on whitespace-only rewrites"
    (with-current-buffer buf
      (insert "Aa fine.  Bb fine.")
      (setq ov (make-overlay (point-min) (point-max)))
      (overlay-put ov 'gptel-rewrite "Aa fine. Bb fine.")
      (cl-letf (((symbol-function 'gptel--rewrite-reject)
                 (lambda (ovs) (setq rejected ovs))))
        (gptel-rewrite-merge-sentences (list ov)))
      (expect (buffer-string) :to-equal "Aa fine.  Bb fine.")
      (expect rejected :to-equal (list ov))))

  (it "pushes a mid-line leading conflict onto its own line"
    (with-current-buffer buf
      (insert "head: Aa bad. Bb fine.")
      (setq ov (make-overlay 7 (point-max))) ;region starts mid-line
      (overlay-put ov 'gptel-rewrite "Aa good. Bb fine.")
      (cl-letf (((symbol-function 'gptel--rewrite-reject) #'ignore))
        (gptel-rewrite-merge-sentences (list ov)))
      (expect (buffer-string) :to-match "\\`head: \n<<<<<<< original\n")
      ;; resolving rejoins the head fragment
      (goto-char (point-min))
      (re-search-forward "^<<<<<<< " nil t)
      (smerge-keep-lower)
      (run-hooks 'post-command-hook)
      (expect (buffer-string) :to-equal "head: Aa good. Bb fine.")
      ;; the finished review is remembered for a no-selection re-run
      (expect (buffer-substring-no-properties
               (car gptel-improve-text-last-region)
               (cdr gptel-improve-text-last-region))
              :to-equal "Aa good. Bb fine."))))

(describe "gptel-improve-text"
  :var (buf)
  (before-each
    (defvar gptel-model nil)
    (defvar gptel--rewrite-directive nil)
    ;; a menu model of its own keeps the fallback off the unbound gptel-backend
    (setq gptel-improve-text-backend 'menu-backend
          gptel-improve-text-model 'menu-model)
    (setq buf (generate-new-buffer "improve-src")))
  (after-each
    (setq gptel-improve-text-prompt nil
          gptel-improve-text-backend nil
          gptel-improve-text-model nil)
    (when (buffer-live-p buf) (kill-buffer buf)))

  (it "routes in-place prompts through gptel-rewrite with the prompt as directive"
    (with-current-buffer buf
      (insert "sum txt to fix")
      (let (rewrite-args seen-directive requested)
        (cl-letf (((symbol-function 'gptel--suffix-rewrite)
                   (lambda (&rest args)
                     (setq rewrite-args args
                           seen-directive gptel--rewrite-directive)))
                  ((symbol-function 'gptel-request)
                   (lambda (&rest _) (setq requested t))))
          (let ((transient-mark-mode t))
            (push-mark (point-min) t t)
            (goto-char (point-max))
            (gptel-improve-text)))
        ;; default prompt says "Correct mistakes" -> in-place -> rewrite
        (expect rewrite-args :to-be-truthy)
        (expect seen-directive :to-equal (car gptel-improve-text-prompts-history))
        ;; iterate resends the buffer-local instruction; nil would 400
        (expect (buffer-local-value 'gptel--rewrite-message buf)
                :to-equal (car rewrite-args))
        (expect requested :to-be nil))))

  (it "reuses the last reviewed region when no selection is active"
    (with-current-buffer buf
      (insert "Aa bad. Bb fine.")
      (setq-local gptel-improve-text-last-region
                  (cons (copy-marker 1) (copy-marker 9 t)))
      (let (seen-region)
        (cl-letf (((symbol-function 'gptel--suffix-rewrite)
                   (lambda (&rest _)
                     (setq seen-region (cons (region-beginning) (region-end))))))
          (let ((transient-mark-mode t))
            (deactivate-mark)
            (gptel-improve-text)))
        (expect seen-region :to-equal '(1 . 9)))))

  (it "routes aside prompts through gptel-request onto the side-buffer handler"
    (with-current-buffer buf
      (insert "sum txt to riff on")
      (let (rewrite-called request-args)
        (cl-letf (((symbol-function 'gptel--suffix-rewrite)
                   (lambda (&rest _) (setq rewrite-called t)))
                  ((symbol-function 'gptel-request)
                   (lambda (text &rest args) (setq request-args (cons text args)))))
          (setq gptel-improve-text-prompt
                (nth 2 gptel-improve-text-prompts-history)) ;variants
          (let ((transient-mark-mode t))
            (push-mark (point-min) t t)
            (goto-char (point-max))
            (gptel-improve-text)))
        (expect (car request-args) :to-equal "sum txt to riff on")
        (expect (plist-get (cdr request-args) :system)
                :to-equal (nth 2 gptel-improve-text-prompts-history))
        (expect (plist-get (cdr request-args) :callback)
                :to-be #'gptel-improve-text-handle-response)
        (expect rewrite-called :to-be nil))))

  (it "captures the origin region as markers for the variants prompt"
    (with-current-buffer buf
      (insert "sum txt to riff on")
      (let (request-args)
        (cl-letf (((symbol-function 'gptel-request)
                   (lambda (text &rest args) (setq request-args (cons text args)))))
          (setq gptel-improve-text-prompt
                (nth 2 gptel-improve-text-prompts-history)) ;variants
          (let ((transient-mark-mode t))
            (push-mark (point-min) t t)
            (goto-char (point-max))
            (gptel-improve-text)))
        (pcase-let ((`(,beg . ,end)
                     (plist-get (plist-get (cdr request-args) :context)
                                :improve-region)))
          (expect (marker-buffer beg) :to-be buf)
          (expect (marker-position beg) :to-equal (point-min))
          (expect (marker-position end) :to-equal (point-max))
          ;; the end marker must chase text inserted at the boundary
          (expect (marker-insertion-type end) :to-be t)))))

  (it "sends no origin region for the other aside prompts"
    (with-current-buffer buf
      (insert "(defun riddle ())")
      (let (request-args)
        (cl-letf (((symbol-function 'gptel-request)
                   (lambda (text &rest args) (setq request-args (cons text args)))))
          (setq gptel-improve-text-prompt
                (nth 3 gptel-improve-text-prompts-history)) ;explain code
          (let ((transient-mark-mode t))
            (push-mark (point-min) t t)
            (goto-char (point-max))
            (gptel-improve-text)))
        (expect (plist-member (cdr request-args) :context) :to-be-truthy)
        (expect (plist-get (cdr request-args) :context) :to-be nil))))

  (it "refuses to run without a selection"
    (with-current-buffer buf
      (insert "no region here")
      (let ((transient-mark-mode t))
        (deactivate-mark)
        (expect (gptel-improve-text) :to-throw 'user-error))))

  (it "sends aside prompts with the menu's model and leaves gptel's alone"
    (with-current-buffer buf
      (insert "(defun riddle ())")
      (let ((gptel-model 'chat-model)
            (gptel-improve-text-model 'menu-model)
            (gptel-improve-text-backend 'menu-backend)
            seen)
        (cl-letf (((symbol-function 'gptel-request)
                   (lambda (&rest _) (setq seen (list gptel-backend gptel-model)))))
          (setq gptel-improve-text-prompt
                (nth 3 gptel-improve-text-prompts-history)) ;explain code
          (let ((transient-mark-mode t))
            (push-mark (point-min) t t)
            (goto-char (point-max))
            (gptel-improve-text)))
        (expect seen :to-equal '(menu-backend menu-model))
        (expect gptel-model :to-be 'chat-model))))

  (it "rewrites in place with the menu's model"
    (with-current-buffer buf
      (insert "sum txt to fix")
      (let ((gptel-model 'chat-model)
            (gptel-improve-text-model 'menu-model)
            (gptel-improve-text-backend 'menu-backend)
            seen)
        (cl-letf (((symbol-function 'gptel--suffix-rewrite)
                   (lambda (&rest _) (setq seen (list gptel-backend gptel-model)))))
          (let ((transient-mark-mode t))
            (push-mark (point-min) t t)
            (goto-char (point-max))
            (gptel-improve-text)))
        (expect seen :to-equal '(menu-backend menu-model))
        (expect gptel-model :to-be 'chat-model))))

  (it "uses gptel's model while the menu has none of its own"
    (with-current-buffer buf
      (insert "sum txt to fix")
      (cl-progv '(gptel-backend) '(chat-backend)
        (let ((gptel-model 'chat-model)
              (gptel-improve-text-model nil)
              (gptel-improve-text-backend nil)
              seen)
          (cl-letf (((symbol-function 'gptel--suffix-rewrite)
                     (lambda (&rest _) (setq seen (list gptel-backend gptel-model)))))
            (let ((transient-mark-mode t))
              (push-mark (point-min) t t)
              (goto-char (point-max))
              (gptel-improve-text)))
          (expect seen :to-equal '(chat-backend chat-model))))))

  ;; gptel selects every tool globally; a rewrite has no use for them
  (it "rewrites in place without tools"
    (with-current-buffer buf
      (insert "sum txt to fix")
      (cl-progv '(gptel-use-tools) '(t)
        (let (seen)
          (cl-letf (((symbol-function 'gptel--suffix-rewrite)
                     (lambda (&rest _)
                       (setq seen (list (symbol-value 'gptel-use-tools))))))
            (let ((transient-mark-mode t))
              (push-mark (point-min) t t)
              (goto-char (point-max))
              (gptel-improve-text)))
          (expect seen :to-equal '(nil))
          (expect (symbol-value 'gptel-use-tools) :to-be t)))))

  (it "sends aside prompts without tools"
    (with-current-buffer buf
      (insert "(defun riddle ())")
      (cl-progv '(gptel-use-tools) '(t)
        (let (seen)
          (cl-letf (((symbol-function 'gptel-request)
                     (lambda (&rest _)
                       (setq seen (list (symbol-value 'gptel-use-tools))))))
            (setq gptel-improve-text-prompt
                  (nth 3 gptel-improve-text-prompts-history)) ;explain code
            (let ((transient-mark-mode t))
              (push-mark (point-min) t t)
              (goto-char (point-max))
              (gptel-improve-text)))
          (expect seen :to-equal '(nil)))))))

(describe "gptel-summary-bounds"
  :var (buf)
  (before-each (setq buf (generate-new-buffer "summary-src")))
  (after-each (kill-buffer buf))

  (it "takes the active region first"
    (with-current-buffer buf
      (org-mode)
      (insert "* Head\nbody words\n")
      (let ((transient-mark-mode t))
        (push-mark 8 t t)
        (goto-char 12)
        (expect (gptel-summary-bounds) :to-equal '(8 12 "summary-src")))))

  (it "takes the org subtree at point, named by its bare heading"
    (with-current-buffer buf
      (org-mode)
      (insert "* Parent\nparent text\n"
              "** TODO Child [[https://x.y][link]] :tag:\nchild text\n"
              "* Sibling\nsibling text\n")
      (goto-char (point-min))
      (search-forward "child text")
      (pcase-let ((`(,beg ,end ,label) (gptel-summary-bounds)))
        (expect (buffer-substring-no-properties beg end)
                :to-equal "** TODO Child [[https://x.y][link]] :tag:\nchild text\n")
        ;; the label comes from the subtree's own heading, not the next one
        (expect label :to-equal "Child link")
        (expect (text-properties-at 0 label) :to-be nil))))

  (it "names the subtree without its priority or COMMENT keyword"
    (with-current-buffer buf
      (org-mode)
      (insert "* TODO [#A] COMMENT Child :tag:\nchild text\n* Next\n")
      (goto-char (point-min))
      (search-forward "child text")
      (expect (nth 2 (gptel-summary-bounds)) :to-equal "Child")))

  (it "takes the subtree point is in even when it is folded away"
    (with-current-buffer buf
      (org-mode)
      (insert "* Parent\n** Child\nchild text\n* Next\n")
      (goto-char (point-min))
      (org-fold-hide-subtree)
      (search-forward "child text")
      (pcase-let ((`(,beg ,end ,label) (gptel-summary-bounds)))
        (expect label :to-equal "Child")
        (expect (buffer-substring-no-properties beg end)
                :to-equal "** Child\nchild text\n"))))

  (it "takes the whole buffer before the first org heading"
    (with-current-buffer buf
      (org-mode)
      (insert "preamble\n* Head\nbody\n")
      (goto-char (point-min))
      (expect (gptel-summary-bounds)
              :to-equal (list (point-min) (point-max) "summary-src"))))

  (it "takes the whole buffer outside org"
    (with-current-buffer buf
      (text-mode)
      (insert "plain words\n")
      (goto-char 3)
      (expect (gptel-summary-bounds)
              :to-equal (list (point-min) (point-max) "summary-src")))))

(describe "gptel-summarize"
  :var (src shown request)
  (before-each
    (defvar gptel-model nil)
    (setq shown nil request nil
          src (generate-new-buffer "summary-src")
          gptel-improve-text-backend 'menu-backend
          gptel-improve-text-model 'menu-model)
    (spy-on 'pop-to-buffer :and-call-fake (lambda (b &rest _) (setq shown b)))
    (spy-on 'pulse-momentary-highlight-region))
  (after-each
    (setq gptel-improve-text-backend nil
          gptel-improve-text-model nil)
    (kill-buffer src)
    (when (buffer-live-p shown)
      (cl-letf (((symbol-function 'gptel-abort) #'ignore))
        (kill-buffer shown))))

  (it "asks for the subtree from a fresh summary buffer"
    (with-current-buffer src
      (org-mode)
      (insert "* Head\nbody words\n* Next\n")
      (goto-char (point-min))
      (search-forward "body")
      (cl-letf (((symbol-function 'gptel-request)
                 (lambda (prompt &rest args)
                   (setq request (list prompt (current-buffer) args)))))
        (let ((gptel-model 'chat-model)
              (gptel-improve-text-model 'menu-model)
              (gptel-improve-text-backend 'menu-backend))
          (gptel-summarize)
          (expect gptel-model :to-be 'chat-model))))
    (pcase-let ((`(,prompt ,from ,args) request))
      (expect prompt :to-equal "* Head\nbody words\n")
      (expect from :to-be shown)
      (expect (plist-get args :system)
              :to-equal (concat gptel-summary-prompt gptel-toolless-directive))
      (expect (plist-get args :callback) :to-be #'gptel-summary-handle-response))
    (with-current-buffer shown
      (expect major-mode :to-be 'gptel-summary-mode)
      (expect (buffer-string) :to-equal "#+title: Head")
      ;; the request reads the model from this buffer: the menu's
      (expect gptel-model :to-be 'menu-model)
      (expect gptel-backend :to-be 'menu-backend)
      (expect header-line-format :to-equal " Waiting for menu-model...")
      ;; gptel's own org conversion would leak a hook entry per request
      (expect gptel-org-convert-response :to-be nil)
      (expect gptel-use-tools :to-be nil)
      (expect gptel-use-context :to-be nil)
      (expect gptel-include-reasoning :to-be nil)))

  (it "gives the summary buffer gptel's model while the menu has none"
    (with-current-buffer src
      (text-mode)
      (insert "words")
      (cl-letf (((symbol-function 'gptel-request) #'ignore))
        (cl-progv '(gptel-backend) '(chat-backend)
          (let ((gptel-model 'chat-model)
                (gptel-improve-text-model nil)
                (gptel-improve-text-backend nil))
            (gptel-summarize)))))
    (expect (buffer-local-value 'gptel-model shown) :to-be 'chat-model)
    (expect (buffer-local-value 'gptel-backend shown) :to-be 'chat-backend))

  (it "sends the selection and drops it"
    (with-current-buffer src
      (text-mode)
      (insert "pick these words")
      (cl-letf (((symbol-function 'gptel-request)
                 (lambda (prompt &rest _) (setq request prompt))))
        (let ((transient-mark-mode t))
          (push-mark 6 t t)
          (goto-char 11)
          (gptel-summarize)
          (expect (region-active-p) :to-be nil))))
    (expect request :to-equal "these")
    (expect 'pulse-momentary-highlight-region :to-have-been-called-with 6 11)))

(describe "gptel-summary-handle-response"
  :var (buf)
  (before-each
    (setq buf (generate-new-buffer "summary"))
    (with-current-buffer buf
      (insert "#+title: Head")
      (setq header-line-format " Waiting for m...")))
  (after-each
    (when (buffer-live-p buf) (kill-buffer buf)))

  (it "appends the converted answer after a blank line and clears the header"
    ;; the leading newlines also let the converter see an opening **
    (cl-letf (((symbol-function 'gptel--convert-markdown->org)
               (lambda (s) (concat "<" s ">"))))
      (gptel-summary-handle-response "**Gist:** hi" (list :buffer buf)))
    (with-current-buffer buf
      (expect (buffer-string) :to-equal "#+title: Head<\n\n**Gist:** hi>")
      (expect header-line-format :to-be nil)))

  (it "appends at the end wherever point is"
    (with-current-buffer buf (goto-char (point-min)))
    (cl-letf (((symbol-function 'gptel--convert-markdown->org) #'identity))
      (gptel-summary-handle-response "hi" (list :buffer buf)))
    (with-current-buffer buf
      (expect (buffer-string) :to-equal "#+title: Head\n\nhi")
      (expect (point) :to-equal (point-min))))

  (it "shows a failure in the header and leaves the text alone"
    (gptel-summary-handle-response nil (list :buffer buf :status "429 Too Many"))
    (with-current-buffer buf
      (expect (buffer-string) :to-equal "#+title: Head")
      (expect header-line-format :to-equal " Summary failed: 429 Too Many")))

  (it "marks an aborted request"
    (gptel-summary-handle-response 'abort (list :buffer buf))
    (expect (buffer-local-value 'header-line-format buf)
            :to-equal " Summary aborted"))

  (it "skips reasoning and tool chunks"
    (gptel-summary-handle-response '(reasoning . "hmm") (list :buffer buf))
    (with-current-buffer buf
      (expect (buffer-string) :to-equal "#+title: Head")
      (expect header-line-format :to-equal " Waiting for m...")))

  (it "drops an answer whose buffer is gone"
    (kill-buffer buf)
    (expect (gptel-summary-handle-response "late" (list :buffer buf))
            :to-be nil)))

(describe "gptel-summary-mode"
  (it "derives from org-mode"
    (expect (provided-mode-derived-p 'gptel-summary-mode 'org-mode)
            :to-be-truthy))

  (it "stops its request when the buffer is killed"
    (let ((buf (generate-new-buffer "summary"))
          aborted)
      (cl-letf (((symbol-function 'gptel-abort) (lambda (b) (setq aborted b))))
        (with-current-buffer buf (gptel-summary-mode))
        (kill-buffer buf))
      (expect aborted :to-be buf))))

(describe "gptel-clear-buffer"
  (before-each (spy-on 'evil-insert-state))

  (it "keeps only the last prompt, whatever follows it on its lines"
    (with-temp-buffer
      (let ((gptel-default-mode 'org-mode))
        (insert "* q1\nanswer\n* q2\nreply * not a prompt\n")
        (gptel-clear-buffer)
        (expect (buffer-string) :to-equal "* q2\nreply * not a prompt\n")
        (expect 'evil-insert-state :to-have-been-called))))

  (it "keeps a buffer holding a single prompt whole"
    (with-temp-buffer
      (let ((gptel-default-mode 'org-mode))
        (insert "* only\nreply\n")
        (gptel-clear-buffer)
        (expect (buffer-string) :to-equal "* only\nreply\n")))))

(defun gptel-tests--open-gptel (&optional arg)
  "Run `open-gptel' with ARG; return the buffer it switched to, or `agent'."
  (let (result)
    (cl-letf (((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'switch-to-buffer)
               (lambda (b &rest _) (setq result b)))
              ((symbol-function 'gptel-agent)
               (lambda () (interactive) (setq result 'agent))))
      (open-gptel arg))
    result))

(describe "open-gptel"
  :var (old new quick unsaved)
  (before-each
    ;; simulate gptel loaded: the minor-mode var exists with a nil default
    (defvar gptel-mode nil)
    (setq old (generate-new-buffer "gptel-2026-01-01.org")
          new (generate-new-buffer "gptel-2026-02-02.org")
          quick (generate-new-buffer "quick.org")
          unsaved (generate-new-buffer "*Claude-OAuth*"))
    (pcase-dolist (`(,buf . ,file) `((,old . "/tmp/gptel-2026-01-01.org")
                                     (,new . "/tmp/gptel-2026-02-02.org")
                                     (,quick . "/tmp/quick.org")
                                     (,unsaved)))
      (with-current-buffer buf
        (setq-local gptel-mode t)
        (setq buffer-file-name file))))
  (after-each
    (dolist (b (list old new quick unsaved))
      (with-current-buffer b
        (setq buffer-file-name nil)
        (set-buffer-modified-p nil))
      (kill-buffer b)))

  ;; buried in turn, buffers line up in the buffer list in that order,
  ;; the first one as the most recently used

  (it "switches to the chat used last, though it has no file yet"
    (mapc #'bury-buffer-internal (list unsaved new old))
    (expect (gptel-tests--open-gptel) :to-be unsaved))

  (it "prefers the chat used last over a newer one"
    (mapc #'bury-buffer-internal (list old unsaved new))
    (expect (gptel-tests--open-gptel) :to-be old))

  (it "skips quick.org, hidden buffers and indirect clones"
    (let ((hidden (generate-new-buffer " *gptel-prompt*"))
          (clone (make-indirect-buffer new "gptel-tests-clone")))
      (unwind-protect
          (progn
            (dolist (b (list hidden clone))
              (with-current-buffer b (setq-local gptel-mode t)))
            (mapc #'bury-buffer-internal (list quick hidden clone new old unsaved))
            (expect (gptel-tests--open-gptel) :to-be new))
        (kill-buffer clone)
        (kill-buffer hidden))))

  (it "displays the chat before switching to it"
    (mapc #'bury-buffer-internal (list unsaved new old))
    (let (displayed)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (b &rest _) (setq displayed b)))
                ((symbol-function 'switch-to-buffer) #'ignore))
        (open-gptel))
      (expect displayed :to-be unsaved)))

  (it "starts a gptel-agent session with a prefix arg"
    (expect (gptel-tests--open-gptel t) :to-be 'agent))

  (it "starts a gptel-agent session when no chat exists"
    (dolist (b (list old new unsaved))
      (with-current-buffer b (setq-local gptel-mode nil)))
    (expect (gptel-tests--open-gptel) :to-be 'agent))

  (it "starts a chat from the active region instead of switching"
    (spy-on 'gptel-chat-from-region)
    (expect (with-temp-buffer
              (insert "pick these words")
              (let ((transient-mark-mode t))
                (push-mark 6 t t)
                (goto-char 11)
                (gptel-tests--open-gptel t)))
            :to-be nil)
    (expect 'gptel-chat-from-region :to-have-been-called-with 6 11)))

;; markdown-mode is absent here; a mode that claims it as parent stands in
(put 'gptel-tests-markdown-mode 'derived-mode-parent 'markdown-mode)

(describe "gptel-region-language"
  (it "names code after its major mode, tree-sitter or not"
    (with-temp-buffer
      (emacs-lisp-mode)
      (expect (gptel-region-language) :to-equal "emacs-lisp"))
    (require 'python)
    (with-temp-buffer
      ;; set, not run: the mode wants a grammar this machine may lack
      (setq major-mode 'python-ts-mode)
      (expect (gptel-region-language) :to-equal "python")))

  (it "gives prose, Org, Markdown and other non-code buffers no language"
    (dolist (mode '(text-mode fundamental-mode special-mode org-mode))
      (with-temp-buffer
        (funcall mode)
        (expect (gptel-region-language) :to-be nil)))
    (with-temp-buffer
      (setq major-mode 'gptel-tests-markdown-mode)
      (expect (gptel-region-language) :to-be nil))))

(describe "gptel-region-org"
  (it "passes Org text through"
    (with-temp-buffer
      (org-mode)
      (expect (gptel-region-org "* Head\nbody") :to-equal "* Head\nbody")))

  (it "converts Markdown text to Org through prisma"
    (spy-on 'prisma-parse :and-return-value 'ast)
    (spy-on 'prisma-render :and-return-value "* Title")
    (with-temp-buffer
      (setq major-mode 'gptel-tests-markdown-mode)
      (with-fake-feature 'prisma
        (expect (gptel-region-org "# Title") :to-equal "* Title")))
    (expect 'prisma-parse :to-have-been-called-with 'markdown "# Title")
    (expect 'prisma-render :to-have-been-called-with 'org 'ast))

  (it "gives up on Markdown prisma fails to convert, saying why"
    (spy-on 'prisma-parse :and-call-fake
            (lambda (&rest _) (error "Prisma: missing tree-sitter grammar(s)")))
    ;; the interpreter looks up the outer call's function before its args
    (spy-on 'prisma-render)
    ;; message returns its text, which must not become the conversion
    (spy-on 'message :and-call-fake #'format)
    (with-temp-buffer
      (setq major-mode 'gptel-tests-markdown-mode)
      (with-fake-feature 'prisma
        (expect (gptel-region-org "# Title") :to-be nil)))
    (expect 'message :to-have-been-called-with
            "prisma: quoting as-is, conversion failed (%s)"
            "Prisma: missing tree-sitter grammar(s)"))

  (it "gives code and prose nil"
    (dolist (mode '(emacs-lisp-mode text-mode))
      (with-temp-buffer
        (funcall mode)
        (expect (gptel-region-org "words") :to-be nil)))))

(describe "gptel-region-excerpt"
  :var (file-buf)
  (after-each
    (when (buffer-live-p file-buf)
      (with-current-buffer file-buf
        (setq buffer-file-name nil)
        (set-buffer-modified-p nil))
      (kill-buffer file-buf)))

  (it "puts code in a src block, escaped for Org"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f ()\n* not a heading\n#+end_src\n  1)\n\n\n")
      (expect (gptel-region-excerpt (point-min) (point-max))
              :to-equal (concat "#+begin_src emacs-lisp\n"
                                "(defun f ()\n,* not a heading\n,#+end_src\n  1)\n"
                                "#+end_src\n\n"))))

  (it "puts other text in an example block"
    (with-temp-buffer
      (text-mode)
      (insert "plain words")
      (expect (gptel-region-excerpt (point-min) (point-max))
              :to-equal "#+begin_example\nplain words\n#+end_example\n\n")))

  (it "puts Org text in as it is, headings at their own level"
    (with-temp-buffer
      (org-mode)
      (insert "* Head\nbody\n#+begin_src sh\n,* escaped\n#+end_src\n")
      (expect (gptel-region-excerpt (point-min) (point-max))
              :to-equal "* Head\nbody\n#+begin_src sh\n,* escaped\n#+end_src\n\n")))

  (it "puts Markdown text in as Org"
    (spy-on 'prisma-parse :and-return-value 'ast)
    (spy-on 'prisma-render :and-return-value "* Title\n\nSome /words/.")
    (with-temp-buffer
      (setq major-mode 'gptel-tests-markdown-mode)
      (insert "# Title\n\nSome _words_.\n")
      (with-fake-feature 'prisma
        (expect (gptel-region-excerpt (point-min) (point-max))
                :to-equal "* Title\n\nSome /words/.\n\n")))
    (expect 'prisma-parse :to-have-been-called-with
            'markdown "# Title\n\nSome _words_."))

  (it "names neither the buffer nor the file it quotes"
    ;; spacehammer's edit buffers visit a temp file named after the buffer
    (setq file-buf (generate-new-buffer "* spacehammer-edit Brave [s-1] *"))
    (with-current-buffer file-buf
      (text-mode)
      (insert "reply text\n")
      (setq buffer-file-name "/tmp/* spacehammer-edit Brave [s-1] *_1_Brave")
      (expect (gptel-region-excerpt (point-min) (point-max))
              :to-equal "#+begin_example\nreply text\n#+end_example\n\n")))

  (it "carries a Markdown exchange over as Org, each part in its role"
    (spy-on 'prisma-parse :and-call-fake (lambda (_ text) text))
    (spy-on 'prisma-render :and-call-fake
            (lambda (_ text) (string-replace "**" "*" text)))
    (with-temp-buffer
      (setq major-mode 'gptel-tests-markdown-mode)
      ;; laid out as gptel writes its reply into a buffer that is not Org
      (insert "Why **blue**?\n\n"
              (propertize "``` reasoning\nLight scatters.\n```" 'gptel 'ignore)
              "\n\n"
              (propertize "``` tool (Search :q \"sky\")" 'gptel 'ignore)
              (propertize "\n(:name \"Search\" :args (:q \"sky\"))\n\n* Rayleigh"
                          'gptel '(tool . "id1"))
              (propertize "\n```\n" 'gptel 'ignore)
              "\n"
              (propertize "It is **Rayleigh** scattering." 'gptel 'response)
              "\n")
      (with-fake-feature 'prisma
        (let ((excerpt (gptel-region-excerpt (point-min) (point-max))))
          (expect (substring-no-properties excerpt)
                  :to-equal (concat "Why *blue*?\n\n"
                                    "#+begin_reasoning\nLight scatters.\n#+end_reasoning\n\n"
                                    "#+begin_tool (Search :q \"sky\")\n"
                                    "(:name \"Search\" :args (:q \"sky\"))\n\n,* Rayleigh\n"
                                    "#+end_tool\n\n"
                                    "It is *Rayleigh* scattering.\n\n* "))
          (expect (with-temp-buffer
                    (insert excerpt)
                    (mapcar #'car (gptel-region-runs (point-min) (point-max))))
                  :to-equal '(nil ignore nil ignore (tool . "id1") ignore nil
                                  response nil))))))

  (it "copies an Org exchange as it is, roles kept"
    (with-temp-buffer
      (org-mode)
      (insert "Why?\n\n#+begin_reasoning\n"
              (propertize "Light scatters." 'gptel 'ignore)
              "\n#+end_reasoning\n\n"
              (propertize "Rayleigh." 'gptel 'response)
              "\n")
      (let ((excerpt (gptel-region-excerpt (point-min) (point-max))))
        (expect (substring-no-properties excerpt)
                :to-equal (concat "Why?\n\n#+begin_reasoning\nLight scatters.\n"
                                  "#+end_reasoning\n\nRayleigh.\n\n* "))
        (expect (mapcar (lambda (word)
                          (get-text-property (string-search word excerpt) 'gptel excerpt))
                        '("Why" "Light" "Rayleigh"))
                :to-equal '(nil ignore response)))))

  (it "opens no prompt after an exchange that ends on the user's text"
    (with-temp-buffer
      (org-mode)
      (insert "Why?\n\n" (propertize "Rayleigh." 'gptel 'response) "\n\nAnd red?\n")
      (expect (substring-no-properties (gptel-region-excerpt (point-min) (point-max)))
              :to-equal "Why?\n\nRayleigh.\n\nAnd red?\n\n")))

  (it "quotes a selection that opens with a reply, its roles dropped"
    (with-temp-buffer
      (text-mode)
      (insert (propertize "Rayleigh." 'gptel 'response) "\n\nAnd red?\n")
      (let ((excerpt (gptel-region-excerpt (point-min) (point-max))))
        (expect (substring-no-properties excerpt)
                :to-equal "#+begin_example\nRayleigh.\n\nAnd red?\n#+end_example\n\n")
        (expect (text-property-not-all 0 (length excerpt) 'gptel nil excerpt)
                :to-be nil)))))

(describe "gptel-region-runs"
  (it "splits the text where its gptel property changes"
    (with-temp-buffer
      (insert "ask" (propertize "think" 'gptel 'ignore 'face 'bold)
              (propertize "ing" 'gptel 'ignore) (propertize "say" 'gptel 'response)
              "\n")
      (expect (gptel-region-runs (point-min) (point-max))
              :to-equal '((nil . "ask") (ignore . "thinking") (response . "say")
                          (nil . "\n")))))

  (it "gives text without properties a single run"
    (with-temp-buffer
      (insert "plain")
      (expect (gptel-region-runs (point-min) (point-max))
              :to-equal '((nil . "plain")))))

  (it "splits any text into maximal runs of one role that rebuild it"
    (tc/checking "runs" (:num-tests 60 :max-size 10)
        [segments (gen/list (gen/tuple (gen/elements '(nil ignore response (tool . "id")))
                                       (gen/not-empty gen/string-alphanumeric)))]
      (with-temp-buffer
        (dolist (segment segments)
          (insert (propertize (aref segment 1) 'gptel (aref segment 0))))
        (let ((runs (gptel-region-runs (point-min) (point-max))))
          (expect (apply #'concat (mapcar #'cdr runs))
                  :to-equal (buffer-substring-no-properties (point-min) (point-max)))
          (expect (cl-loop for (a b) on runs
                           thereis (and b (equal (car a) (car b))))
                  :to-be nil)
          (expect (cl-loop for (role . text) in runs
                           for start = (point-min) then end
                           for end = (+ start (length text))
                           always (cl-loop for pos from start below end
                                           always (equal role (get-text-property pos 'gptel))))
                  :to-be t))))))

(describe "gptel-markdown-run-org"
  (before-each
    (spy-on 'gptel-markdown-to-org :and-call-fake (lambda (s) (concat "<" s ">"))))

  (it "converts the text between the blank lines, keeping those lines"
    (tc/checking "run framing" (:num-tests 60 :max-size 10)
        [before (gen/elements '("" "\n" "\n\n"))
         core (gen/fmap (lambda (words) (string-join words "\n"))
                        (gen/not-empty (gen/list (gen/not-empty gen/string-alphanumeric))))
         after (gen/elements '("" "\n" "\n\n"))]
      (expect (gptel-markdown-run-org (concat before core after))
              :to-equal (concat before "<" core ">" after))))

  (it "returns blank text as it is"
    (expect (gptel-markdown-run-org "\n \n") :to-equal "\n \n")
    (expect 'gptel-markdown-to-org :not :to-have-been-called))

  (it "keeps the text when the conversion fails"
    (spy-on 'gptel-markdown-to-org)
    (expect (gptel-markdown-run-org "\nsome *md*\n") :to-equal "\nsome *md*\n")))

(describe "gptel-org-fences"
  (it "turns the fences of a reasoning block into Org ones"
    (expect (gptel-org-fences "``` reasoning\nhmm\n```" nil)
            :to-equal '("#+begin_reasoning\nhmm\n#+end_reasoning" . nil)))

  (it "closes the tool block an earlier run opened, then opens the next"
    (expect (gptel-org-fences "``` tool (Read :path \"a\")" nil)
            :to-equal '("#+begin_tool (Read :path \"a\")" . tool))
    (expect (gptel-org-fences "\n```\n``` tool (Read :path \"b\")" 'tool)
            :to-equal '("\n#+end_tool\n#+begin_tool (Read :path \"b\")" . tool)))

  (it "converts text split at a line break as it converts it whole"
    (tc/checking "fences split" (:num-tests 80 :max-size 10)
        [as (gen/list (gen/elements '("``` reasoning" "``` tool (Read)" "```" "text" "")))
         bs (gen/list (gen/elements '("``` reasoning" "``` tool (Read)" "```" "text" "")))
         open (gen/elements '(nil reasoning tool))]
      (let ((a (string-join as "\n"))
            (b (string-join bs "\n")))
        (pcase-let* ((`(,x . ,mid) (gptel-org-fences a open))
                     (`(,y . ,last) (gptel-org-fences b mid))
                     (`(,whole . ,whole-open) (gptel-org-fences (concat a "\n" b) open)))
          (expect (cons whole whole-open) :to-equal (cons (concat x "\n" y) last))
          (expect whole :not :to-match "^```"))))))

(describe "gptel-fold-blocks"
  (it "folds the reasoning and tool blocks, not the rest"
    (with-temp-buffer
      (org-mode)
      (insert "Q?\n\n#+begin_reasoning\nthinking\n#+end_reasoning\n\n"
              "#+begin_tool (Search :q \"x\")\n(:name \"Search\")\n\nfound\n#+end_tool\n\n"
              "#+begin_src emacs-lisp\n(+ 1 2)\n#+end_src\n")
      (gptel-fold-blocks)
      (expect (mapcar (lambda (text)
                        (goto-char (point-min))
                        (search-forward text)
                        (and (invisible-p (1- (point))) t))
                      '("thinking" "found" "(+ 1 2)" "Q?"))
              :to-equal '(t t nil nil))))

  (it "keeps a folded block folded when run again"
    (with-temp-buffer
      (org-mode)
      (insert "Q?\n\n#+begin_reasoning\nthinking\n#+end_reasoning\n")
      (gptel-fold-blocks)
      (gptel-fold-blocks)
      (goto-char (point-min))
      (search-forward "thinking")
      (expect (invisible-p (1- (point))) :to-be-truthy))))

(describe "gptel-chat-from-region"
  :var (src chat named shown insert-in backend)
  (before-each
    (setq chat nil named nil shown nil insert-in nil
          backend (gptel--make-backend :name "Claude-OAuth")
          src (generate-new-buffer "chat-src"))
    (with-current-buffer src
      (emacs-lisp-mode)
      (insert "(one)\n(two)\n"))
    (spy-on 'pulse-momentary-highlight-region)
    (spy-on 'pop-to-buffer :and-call-fake
            (lambda (b &rest _) (setq shown b) (set-buffer b)))
    (spy-on 'evil-insert-state :and-call-fake
            (lambda () (setq insert-in (current-buffer))))
    ;; gptel opens the named buffer in Org with INITIAL typed in, else its
    ;; prompt prefix
    (spy-on 'gptel :and-call-fake
            (lambda (name &optional _key initial &rest _)
              (setq named name
                    chat (get-buffer-create name))
              (with-current-buffer chat
                (org-mode)
                (insert (or initial "* "))
                ;; the command, not gptel, puts point below the quote
                (goto-char (point-min)))
              chat)))
  (after-each
    (kill-buffer src)
    (when (buffer-live-p chat) (kill-buffer chat)))

  (it "quotes the region in a new chat, no heading over it, point below it"
    (with-current-buffer src
      (let ((transient-mark-mode t))
        (push-mark 1 t t)
        (goto-char 7)
        (with-fake-feature 'gptel
          (cl-progv '(gptel-backend) (list backend)
            (call-interactively #'gptel-chat-from-region)))))
    (expect named :to-equal "*Claude-OAuth*")
    (expect shown :to-be chat)
    (expect insert-in :to-be chat)
    (expect 'pulse-momentary-highlight-region :to-have-been-called-with 1 7)
    (expect (buffer-local-value 'mark-active src) :to-be nil)
    (with-current-buffer chat
      (expect (buffer-string)
              :to-equal "#+begin_src emacs-lisp\n(one)\n#+end_src\n\n")
      (expect (point) :to-equal (point-max))))

  (it "picks a fresh name while a chat of that name exists"
    (let ((old (get-buffer-create "*Claude-OAuth*")))
      (unwind-protect
          (with-current-buffer src
            (with-fake-feature 'gptel
              (cl-progv '(gptel-backend) (list backend)
                (gptel-chat-from-region 1 7))))
        (kill-buffer old)))
    (expect named :to-equal "*Claude-OAuth*<2>"))

  (it "folds the quoted exchange's blocks in the new chat"
    (let (folded-in)
      (spy-on 'gptel-fold-blocks :and-call-fake
              (lambda () (setq folded-in (current-buffer))))
      (with-current-buffer src
        (with-fake-feature 'gptel
          (cl-progv '(gptel-backend) (list backend)
            (gptel-chat-from-region 1 7))))
      (expect folded-in :to-be chat)))

  (it "refuses to start without a region"
    (with-current-buffer src
      (let ((transient-mark-mode t))
        (deactivate-mark)
        (expect (call-interactively #'gptel-chat-from-region)
                :to-throw 'user-error)))
    (expect 'gptel :not :to-have-been-called)))

(describe "gptel-inline-visit-last-chat"
  :var (chat popped)
  (before-each
    (defvar gptel-inline--last nil)
    (setq popped nil))

  (it "pops to the remembered session"
    (setq chat (generate-new-buffer "*gptel:proj*"))
    (unwind-protect
        (with-temp-buffer
          (setq-local gptel-inline--last chat)
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (b &rest _) (setq popped b))))
            (gptel-inline-visit-last-chat))
          (expect popped :to-be chat))
      (kill-buffer chat)))

  (it "errors when there is no session for the buffer"
    (with-temp-buffer
      (expect (gptel-inline-visit-last-chat) :to-throw 'user-error)))

  (it "errors when the remembered session is dead"
    (setq chat (generate-new-buffer "doomed"))
    (kill-buffer chat)
    (with-temp-buffer
      (setq-local gptel-inline--last chat)
      (expect (gptel-inline-visit-last-chat) :to-throw 'user-error))))

(describe "gptel-inline-dismiss-overlay-h"
  :var (buf ov)
  (before-each
    (defvar gptel-inline--response-overlay-mode nil)
    (setq buf (generate-new-buffer "dismiss-src"))
    (with-current-buffer buf
      (insert "some buffer text here")
      (setq ov (make-overlay 5 10))
      (overlay-put ov 'gptel-inline '(:marker nil))))
  (after-each
    (when (buffer-live-p buf) (kill-buffer buf)))

  (it "stays inert while the overlay mode is off"
    (with-current-buffer buf
      (expect (gptel-inline-dismiss-overlay-h) :to-be nil)))

  (it "detaches the overlay into the stash and claims the key"
    (with-current-buffer buf
      (setq-local gptel-inline--response-overlay-mode t)
      (let (mode-args)
        (cl-letf (((symbol-function 'gptel-inline--response-overlay-at-point)
                   (lambda () ov))
                  ((symbol-function 'gptel-inline--response-overlay-mode)
                   (lambda (arg) (push arg mode-args))))
          (expect (gptel-inline-dismiss-overlay-h) :to-be t))
        (expect (length mode-args) :to-equal 1)
        (expect (<= (car mode-args) 0) :to-be t))
      (expect (overlay-buffer ov) :to-be nil)
      (pcase-let ((`(,sov ,beg ,end) gptel-inline-stashed-overlay))
        (expect sov :to-be ov)
        (expect (marker-position beg) :to-equal 5)
        (expect (marker-position end) :to-equal 10))))

  (it "falls through when no overlay is in view"
    (with-current-buffer buf
      (setq-local gptel-inline--response-overlay-mode t)
      (cl-letf (((symbol-function 'gptel-inline--response-overlay-at-point)
                 (lambda () nil)))
        (expect (gptel-inline-dismiss-overlay-h) :to-be nil)))))

(describe "gptel-inline-restore-overlay"
  :var (buf ov rearmed)
  (before-each
    (setq rearmed nil)
    (setq buf (generate-new-buffer "restore-src"))
    (with-current-buffer buf (insert "0123456789abcdefghij")))
  (after-each
    (when (buffer-live-p buf) (kill-buffer buf)))

  (it "re-attaches the stash at its markers and re-arms the UI"
    (with-current-buffer buf
      (setq ov (make-overlay 4 9))
      (delete-overlay ov)
      (setq-local gptel-inline-stashed-overlay
                  (list ov (copy-marker 4) (copy-marker 9)))
      (cl-letf (((symbol-function 'gptel-inline--setup-response-overlay-keymap)
                 (lambda (_) (push 'keymap rearmed)))
                ((symbol-function 'gptel-inline--response-overlay-mode)
                 (lambda (arg) (push (list 'mode arg) rearmed)))
                ((symbol-function 'gptel-inline--response-overlay-render)
                 (lambda (_) (push 'render rearmed)))
                ((symbol-function 'evil-set-jump) (lambda (&rest _)))
                ((symbol-function 'recenter) (lambda (&rest _))))
        (gptel-inline-restore-overlay))
      (expect (overlay-buffer ov) :to-be buf)
      (expect (overlay-start ov) :to-equal 4)
      (expect (overlay-end ov) :to-equal 9)
      (expect gptel-inline-stashed-overlay :to-be nil)
      (expect (memq 'render rearmed) :to-be-truthy)
      (expect (memq 'keymap rearmed) :to-be-truthy)
      (expect (member '(mode 1) rearmed) :to-be-truthy)))

  (cl-flet ((restore (visible)
              ;; returns (JUMPED RECENTERED POINT) and detaches the markers
              (with-current-buffer buf
                (let ((beg (copy-marker 12)) (end (copy-marker 16)) jumped recentered)
                  (setq ov (make-overlay 12 16))
                  (delete-overlay ov)
                  (setq-local gptel-inline-stashed-overlay (list ov beg end))
                  (goto-char (point-min))
                  (cl-letf (((symbol-function 'gptel-inline--setup-response-overlay-keymap) #'ignore)
                            ((symbol-function 'gptel-inline--response-overlay-mode) #'ignore)
                            ((symbol-function 'gptel-inline--response-overlay-render) #'ignore)
                            ((symbol-function 'pos-visible-in-window-p) (lambda (&rest _) visible))
                            ((symbol-function 'evil-set-jump) (lambda (&rest _) (setq jumped t)))
                            ((symbol-function 'recenter) (lambda (&rest _) (setq recentered t))))
                    (gptel-inline-restore-overlay))
                  (list jumped recentered (point) (marker-buffer beg) (marker-buffer end))))))

    (it "jumps to an overlay that lands outside the window"
      (expect (restore nil) :to-equal '(t t 12 nil nil)))

    (it "stays put when the overlay is in view"
      (expect (restore t) :to-equal '(nil nil 1 nil nil))))

  (it "errors when nothing is stashed"
    (with-temp-buffer
      (expect (gptel-inline-restore-overlay) :to-throw 'user-error))))

(describe "gptel-inline-dwim"
  :var (calls)
  (before-each (setq calls nil))

  (it "restores the stash first"
    (with-temp-buffer
      (setq-local gptel-inline-stashed-overlay '(fake-ov nil nil))
      (cl-letf (((symbol-function 'gptel-inline-restore-overlay)
                 (lambda () (push 'restore calls))))
        (gptel-inline-dwim))
      (expect calls :to-equal '(restore))))

  (it "opens the action menu on a visible overlay"
    (with-temp-buffer
      (cl-letf (((symbol-function 'gptel-inline--response-overlay-at-point)
                 (lambda () 'the-ov))
                ((symbol-function 'gptel-inline--response-overlay-dispatch)
                 (lambda (ov) (push (list 'menu ov) calls))))
        (gptel-inline-dwim))
      (expect calls :to-equal '((menu the-ov)))))

  (it "opens the prompt strip otherwise"
    (with-temp-buffer
      (cl-letf (((symbol-function 'gptel-inline--response-overlay-at-point)
                 (lambda () nil))
                ((symbol-function 'gptel-inline)
                 (lambda (&optional ov) (push (list 'inline ov) calls))))
        (gptel-inline-dwim))
      (expect calls :to-equal '((inline nil))))))

(describe "gptel-inline-project-chat-buffer"
  :var (root origin chat clone)
  (before-each
    (defvar gptel-mode nil)
    (setq root (file-name-as-directory (make-temp-file "gi-proj" t)))
    (setq origin (generate-new-buffer "origin"))
    (with-current-buffer origin (setq default-directory root)))
  (after-each
    (dolist (b (list clone chat origin))
      (when (buffer-live-p b) (kill-buffer b)))
    (setq chat nil clone nil)
    (delete-directory root t))

  (it "returns the project's live chat buffer"
    (setq chat (generate-new-buffer "*gptel:proj*"))
    (with-current-buffer chat
      (setq-local gptel-mode t)
      (setq default-directory root))
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) 'proj))
              ((symbol-function 'project-root) (lambda (_) root)))
      (expect (gptel-inline-project-chat-buffer origin)
              :to-equal (buffer-name chat))))

  (it "never matches an abandoned indirect prompt clone"
    (setq chat (generate-new-buffer "*gptel:proj*"))
    (with-current-buffer chat (setq-local gptel-mode t)) ;base lives elsewhere
    (setq clone (make-indirect-buffer chat "*gptel:proj*<2>"))
    (with-current-buffer clone
      (setq-local gptel-mode t)
      (setq default-directory root))
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) 'proj))
              ((symbol-function 'project-root) (lambda (_) root)))
      (expect (gptel-inline-project-chat-buffer origin)
              :to-equal (list (format "*gptel:%s*"
                                      (file-name-nondirectory (substring root nil -1)))
                              root))))

  (it "never matches a hidden buffer, whose name starts with a space"
    (setq chat (generate-new-buffer " *gptel:proj*"))
    (with-current-buffer chat
      (setq-local gptel-mode t)
      (setq default-directory root))
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) 'proj))
              ((symbol-function 'project-root) (lambda (_) root)))
      (expect (stringp (gptel-inline-project-chat-buffer origin)) :to-be nil)))

  (it "proposes a fresh name when the project has no chat"
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) 'proj))
              ((symbol-function 'project-root) (lambda (_) root)))
      (expect (gptel-inline-project-chat-buffer origin)
              :to-equal (list (format "*gptel:%s*"
                                      (file-name-nondirectory (substring root nil -1)))
                              root)))))

(describe "gptel-chat-quadrant-buffer-p"
  :var (chat clone plain)
  (before-each
    (setq chat (generate-new-buffer "*Claude-test*"))
    (setq clone (make-indirect-buffer
                 chat (generate-new-buffer-name (buffer-name chat))))
    (setq plain (generate-new-buffer "irrelevant")))
  (after-each
    (dolist (b (list clone chat plain))
      (when (buffer-live-p b) (kill-buffer b))))

  (it "matches chat buffers by name"
    (expect (gptel-chat-quadrant-buffer-p chat nil) :to-be-truthy)
    (expect (gptel-chat-quadrant-buffer-p (buffer-name chat) nil)
            :to-be-truthy))

  (it "rejects indirect clones sharing the chat's name"
    (expect (gptel-chat-quadrant-buffer-p clone nil) :to-be nil))

  (it "rejects unrelated buffer names"
    (expect (gptel-chat-quadrant-buffer-p plain nil) :to-be nil)))

(describe "gptel-persist-history"
  :var (chat-root start-dir buf)
  (before-each
    (defvar gptel-mode nil)
    (defvar org-default-folder nil)
    (defvar gptel-default-mode nil)
    (setq chat-root (make-temp-file "gptel-chats" t))
    (setq start-dir (file-name-as-directory (make-temp-file "gptel-project" t)))
    (setq buf (generate-new-buffer "*gptel:project*"))
    (with-current-buffer buf
      (setq-local gptel-mode t)
      (setq default-directory start-dir)
      (insert "* prompt\nresponse\n")))
  (after-each
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq buffer-file-name nil)
        (set-buffer-modified-p nil))
      (kill-buffer buf))
    (delete-directory chat-root t)
    (delete-directory start-dir t))

  (it "writes the chat under org-default-folder/gptel"
    (let ((org-default-folder chat-root)
          (gptel-default-mode 'org-mode))
      (with-current-buffer buf (gptel-persist-history 0 0))
      (expect (directory-files (expand-file-name "gptel" chat-root) nil "\\`[^.]")
              :to-have-same-items-as
              (directory-files (expand-file-name "gptel" chat-root) nil
                               "\\`gptel-[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]-[0-9:]+\\.org\\'"))
      (expect (length (directory-files (expand-file-name "gptel" chat-root)
                                       nil "\\`gptel-.*\\.org\\'"))
              :to-equal 1)))

  (it "preserves default-directory across the save"
    (let ((org-default-folder chat-root)
          (gptel-default-mode 'org-mode))
      (with-current-buffer buf (gptel-persist-history 0 0))
      (expect (buffer-local-value 'default-directory buf) :to-equal start-dir)))

  (it "skips buffers already visiting a file"
    (let ((org-default-folder chat-root)
          (gptel-default-mode 'org-mode))
      (with-current-buffer buf
        (setq buffer-file-name "/tmp/existing.org")
        (gptel-persist-history 0 0))
      (expect (file-directory-p (expand-file-name "gptel" chat-root))
              :to-be nil))))

(describe "gptel-quick-question-buffer"
  :var (root quick)
  (before-each
    (defvar org-default-folder nil)
    (setq root (make-temp-file "gptel-quick" t)
          quick (expand-file-name "gptel/quick.org" root))
    (make-directory (file-name-directory quick))
    (with-temp-file quick (insert "* one\n* two\n"))
    (spy-on 'org-goto-bottommost-heading)
    (spy-on 'org-narrow-to-subtree)
    (spy-on 'gptel-mode))
  (after-each
    (when-let* ((buf (find-buffer-visiting quick)))
      (with-current-buffer buf (set-buffer-modified-p nil))
      (kill-buffer buf))
    (delete-directory root t))

  (cl-flet ((open ()
              (let ((org-default-folder root))
                (save-current-buffer
                  (save-window-excursion (gptel-quick-question-buffer))))))

    (it "opens the inbox chat at its last heading in gptel-mode"
      (open)
      (expect (find-buffer-visiting quick) :to-be-truthy)
      (expect 'org-goto-bottommost-heading :to-have-been-called)
      (expect 'org-narrow-to-subtree :to-have-been-called)
      (expect 'gptel-mode :to-have-been-called-with 1))

    (it "leaves an inbox with unsaved edits where it is"
      (open)
      (with-current-buffer (find-buffer-visiting quick) (insert "draft"))
      (spy-calls-reset 'org-goto-bottommost-heading)
      (spy-calls-reset 'gptel-mode)
      (open)
      (expect 'org-goto-bottommost-heading :not :to-have-been-called)
      (expect 'gptel-mode :not :to-have-been-called))))

(describe "gptel-log-find"
  :var (seen)
  (before-each
    (defvar org-default-folder nil)
    ;; consult's defcustoms, special once consult loads, as the command expects
    (defvar consult-ripgrep-args "rg")
    (defvar consult-async-min-input 3)
    (setq seen nil)
    (spy-on 'consult-ripgrep :and-call-fake
            (lambda (dir initial)
              (setq seen (list dir initial consult-ripgrep-args consult-async-min-input)))))

  (cl-flet ((find-from (text pos &optional mark)
              (with-temp-buffer
                (insert text)
                (goto-char pos)
                (let ((org-default-folder "/notes")
                      (consult-ripgrep-args "rg --null")
                      (consult-async-min-input 3)
                      (transient-mark-mode t))
                  (when mark (push-mark mark t t))
                  (with-fake-feature 'consult (gptel-log-find))))
              seen))

    (it "greps the chat folder, newest first, for the symbol at point"
      (expect (find-from "some-symbol" 3)
              :to-equal '("/notes/gptel" "some-symbol" "rg --null --sortr=modified" 0)))

    (it "greps for the active region"
      (expect (cadr (find-from "pick these words" 11 6)) :to-equal "these"))

    (it "matches every line when nothing is at point"
      (expect (cadr (find-from "" 1)) :to-equal "^"))))

(describe "gptel-refresh-models"
  :var (claude copilot)
  (before-each
    ;; dispatch reads only the struct type, so a bare record stands in
    (setq claude (record 'gptel-anthropic-oauth)
          copilot (record 'gptel--gh))
    (spy-on 'gptel-anthropic-oauth-update-models :and-return-value '(a b))
    (spy-on 'gptel-copilot-update-models :and-return-value '(c d e)))

  (it "reloads every backend that fetches its own list, in one call"
    (let ((inhibit-message t)
          (gptel--known-backends `(("Claude-OAuth" . ,claude)
                                   ("Copilot" . ,copilot)
                                   ("Ollama" . ,(record 'gptel-ollama)))))
      (with-fake-feature 'gptel
        (expect (gptel-refresh-models)
                :to-equal "Models: Claude-OAuth 2, Copilot 3"))
      (expect 'gptel-anthropic-oauth-update-models :to-have-been-called-with claude)
      (expect 'gptel-copilot-update-models :to-have-been-called-with copilot)))

  (it "reports a backend whose fetch failed and still reloads the rest"
    (spy-on 'gptel-copilot-update-models :and-return-value nil)
    (let ((inhibit-message t)
          (gptel--known-backends `(("Copilot" . ,copilot)
                                   ("Claude-OAuth" . ,claude))))
      (with-fake-feature 'gptel
        (expect (gptel-refresh-models)
                :to-equal "Models: Copilot failed, Claude-OAuth 2")))))
;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

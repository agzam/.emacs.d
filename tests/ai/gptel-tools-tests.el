;;; tests/ai/gptel-tools-tests.el --- ai/gptel-tools/gptel-tools.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)
(require 'spec-test)

;; gptel is absent from the batch tier; record the tools the file registers.
(defvar gptel-tools-tests--registered nil)
(unless (fboundp 'gptel-make-tool)
  (defun gptel-make-tool (&rest props)
    (push props gptel-tools-tests--registered)))
(unless (featurep 'gptel) (provide 'gptel))
(load-module-file "modules/ai/gptel-tools/gptel-tools.el")

(defconst gptel-tools-tests--brave-answer
  "{\"type\":\"search\",\"web\":{\"type\":\"search\",\"results\":[{\"title\":\"Emacs\",\"url\":\"https://www.gnu.org/software/emacs/\",\"description\":\"An extensible editor\",\"age\":\"1 day\"},{\"title\":\"No desc\",\"url\":\"https://example.com/\"}]}}"
  "A Brave web search answer, trimmed to the fields the tool reads.")

(s/def :brave/title stringp)
(s/def :brave/url stringp)
(s/def :brave/description (s/nilable stringp))
(s/def :brave/raw-result (s/keys :req-un [:brave/title :brave/url] :opt-un [:brave/description]))
(s/def :brave.web/results (s/coll-of :brave/raw-result :kind vectorp))
(s/def :brave/web (s/keys :req-un [:brave.web/results]))
(s/def :brave/answer (s/keys :req-un [:brave/web]))
(s/def :brave/result (s/keys :req-un [:brave/url :brave/title :brave/description]))

(defun gptel-tools-tests--search (query &optional count)
  "Run the Brave search tool on QUERY and COUNT with the network stubbed.
Return (URL HEADERS METHOD ARGS), ARGS being the rest of `url-retrieve's."
  (let (seen)
    (cl-letf (((symbol-function 'auth-source-pick-first-password)
               (lambda (&rest spec)
                 (and (equal (plist-get spec :host) "api.search.brave.com") "KEY")))
              ((symbol-function 'url-retrieve)
               (lambda (url &rest args)
                 (setq seen (list url url-request-extra-headers url-request-method args)))))
      (my/gptel-brave-search #'ignore query count))
    seen))

(defun gptel-tools-tests--answer (callback body)
  "Hand BODY to the url-retrieve CALLBACK as a response buffer; return what it reports."
  (let (reported)
    (with-temp-buffer
      (insert "HTTP/1.1 200 OK\nContent-Type: application/json\n\n")
      (setq-local url-http-end-of-headers (point-marker))
      (insert body)
      (cl-letf (((symbol-function 'auth-source-pick-first-password) #'ignore)
                ((symbol-function 'url-retrieve)
                 (lambda (_url cb &rest _) (setq callback cb))))
        (my/gptel-brave-search (lambda (results) (setq reported (list results))) "q"))
      (funcall callback nil))
    reported))

(describe "gptel-tools registration"
  (it "registers the web tools"
    (expect (mapcar (lambda (tool) (plist-get tool :name)) gptel-tools-tests--registered)
            :to-have-same-items-as '("search_web" "read_url" "get_youtube_meta"))))

(describe "my/gptel-brave-search"
  (it "asks Brave for five results of the first page, with the API key"
    (pcase-let* ((`(,url ,headers ,method ,args) (gptel-tools-tests--search "emacs"))
                 (parsed (url-generic-parse-url url))
                 (query (url-parse-query-string (cdr (url-path-and-query parsed)))))
      (expect (concat (url-type parsed) "://" (url-host parsed) (car (url-path-and-query parsed)))
              :to-equal "https://api.search.brave.com/res/v1/web/search")
      (expect query :to-have-same-items-as '(("q" "emacs") ("count" "5") ("page" "0")))
      (expect method :to-equal "GET")
      (expect (alist-get "X-Subscription-Token" headers nil nil #'equal) :to-equal "KEY")
      (expect (alist-get "Accept" headers nil nil #'equal) :to-equal "application/json")
      (expect (cdr args) :to-equal '(nil silent))))

  (it "asks for the count it is given"
    (pcase-let ((`(,url . ,_) (gptel-tools-tests--search "emacs" 3)))
      (expect (url-parse-query-string (cdr (url-path-and-query (url-generic-parse-url url))))
              :to-contain '("count" "3"))))

  (it "sends a query with a space as that query"
    (pcase-let ((`(,url . ,_) (gptel-tools-tests--search "a b")))
      (expect (url-parse-query-string (cdr (url-path-and-query (url-generic-parse-url url))))
              :to-contain '("q" "a b"))))

  (it "sends any query so that Brave decodes it back"
    (tc/checking "query encoding" (:num-tests 50 :max-size 20)
      [query (gen/not-empty gen/string-ascii)]
      (pcase-let ((`(,url . ,_) (gptel-tools-tests--search query)))
        (expect (assoc-default "q" (url-parse-query-string
                                    (cdr (url-path-and-query (url-generic-parse-url url)))))
                :to-equal (list query)))))

  (it "reports each result's url, title and description"
    (expect (json-parse-string gptel-tools-tests--brave-answer :object-type 'plist)
            :to-conform-to :brave/answer)
    (let ((results (car (gptel-tools-tests--answer
                         nil gptel-tools-tests--brave-answer))))
      (expect results
              :to-equal [(:url "https://www.gnu.org/software/emacs/" :title "Emacs"
                               :description "An extensible editor")
                         (:url "https://example.com/" :title "No desc" :description nil)])
      (seq-doseq (result results)
        (expect result :to-conform-to :brave/result))))

  (it "reports nothing for an unreadable answer or one without results"
    (expect (gptel-tools-tests--answer nil "<html>rate limited</html>") :to-be nil)
    (expect (gptel-tools-tests--answer nil "{\"web\":{}}") :to-be nil)))

(defmacro gptel-tools-tests--with-yt (&rest body)
  "Run BODY over a fresh `temporary-file-directory' bound to `tmp'.
`make-process' records its arguments in `processes'.  `delete-directory'
signals for any path that is not strictly inside `tmp'."
  (declare (indent 0))
  `(let* ((tmp (file-name-as-directory (file-truename (make-temp-file "yt-tests" t))))
          (temporary-file-directory tmp)
          (real-delete (symbol-function 'delete-directory))
          processes)
     (unwind-protect
         (cl-letf (((symbol-function 'make-process)
                    (lambda (&rest props) (setq processes (append processes (list props)))))
                   ((symbol-function 'delete-directory)
                    (lambda (dir &rest args)
                      (let ((dir (file-name-as-directory (expand-file-name dir))))
                        (unless (and (string-prefix-p tmp dir) (not (equal dir tmp)))
                          (error "Deleting outside the test dir: %s" dir))
                        (apply real-delete dir args)))))
           ,@body)
       (funcall real-delete tmp t))))

(describe "my/gptel-youtube-metadata"
  (it "runs yt-dlp twice in a fresh dir named after the video"
    (gptel-tools-tests--with-yt
      (let ((dir (expand-file-name "yt-dlp/abc_1-Z/" tmp)))
        (make-directory dir t)
        (write-region "old" nil (expand-file-name "stale" dir) nil 'silent)
        (my/gptel-youtube-metadata #'ignore "https://www.youtube.com/watch?v=abc_1-Z&t=5")
        (expect (file-directory-p dir) :to-be t)
        (expect (directory-files dir nil "stale") :to-be nil)
        (expect (mapcar (lambda (p) (plist-get p :name)) processes)
                :to-equal '("yt-dlp" "yt-dlp"))
        (expect (mapcar (lambda (p) (plist-get p :command)) processes)
                :to-equal
                '(("yt-dlp" "--write-description" "--skip-download" "--output" "video"
                   "https://www.youtube.com/watch?v=abc_1-Z&t=5")
                  ("yt-dlp" "--skip-download" "--write-auto-subs" "--sub-langs"
                   "en,-live_chat" "--convert-subs" "srt" "--output" "video"
                   "https://www.youtube.com/watch?v=abc_1-Z&t=5"))))))

  (it "names the dir after the video id of any URL form"
    (tc/checking "video id" (:num-tests 50 :max-size 20)
      [id (gen/not-empty (gen/fmap (lambda (cs) (apply #'string cs))
                                   (gen/list (gen/elements (string-to-list "aZ09_-")))))
       form (gen/elements '("https://www.youtube.com/watch?v=%s" "http://youtube.com/watch?v=%s"
                            "youtube.com/watch?v=%s&t=1" "https://youtu.be/%s?si=x"
                            "www.youtu.be/%s"))]
      (gptel-tools-tests--with-yt
        (my/gptel-youtube-metadata #'ignore (format form id))
        (expect (directory-files (expand-file-name "yt-dlp" tmp) nil "\\`[^.]")
                :to-equal (list id)))))

  (it "reports description and transcript once both runs end, then cleans up"
    (gptel-tools-tests--with-yt
      (let ((dir (expand-file-name "yt-dlp/vid/" tmp))
            reports)
        (my/gptel-youtube-metadata (lambda (data) (push (copy-sequence data) reports))
                                   "https://youtu.be/vid")
        (write-region "A description" nil (expand-file-name "video.description" dir) nil 'silent)
        (write-region "1\n00:00 --> 00:01\nhi\n" nil (expand-file-name "video.en.srt" dir)
                      nil 'silent)
        (funcall (plist-get (nth 0 processes) :sentinel) 'proc "finished\n")
        (expect reports :to-be nil)
        (expect (file-directory-p dir) :to-be t)
        (funcall (plist-get (nth 1 processes) :sentinel) 'proc "finished\n")
        (expect reports :to-equal '((:description "A description"
                                     :transcript "1\n00:00 --> 00:01\nhi\n")))
        (expect (file-directory-p dir) :to-be nil))))

  (it "reports nil for the files yt-dlp did not write, whichever run ends first"
    (gptel-tools-tests--with-yt
      (let ((dir (expand-file-name "yt-dlp/none/" tmp))
            reports)
        (my/gptel-youtube-metadata (lambda (data) (push data reports)) "https://youtu.be/none")
        (write-region "" nil (expand-file-name "video.part" dir) nil 'silent)
        (funcall (plist-get (nth 1 processes) :sentinel) 'proc "exited abnormally\n")
        (funcall (plist-get (nth 0 processes) :sentinel) 'proc "exited abnormally\n")
        (expect reports :to-equal '((:description nil :transcript nil)))
        (expect (file-directory-p dir) :to-be nil)))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

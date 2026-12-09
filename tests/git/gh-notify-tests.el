;;; tests/git/gh-notify-tests.el --- git/autoload/gh-notify.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'eieio)
(require 'map)
(require 'url-parse)
(require 'test-check)
(require 'spec-test)

;; gh-notify and forge are not installed in the test sandbox: stand-ins for
;; the notification struct, the forge object, and gh-notify's redraw flag.
;; The struct comes first: the module's `cl-struct-slot-value' setf expands
;; against it when the module loads.
(unless (fboundp 'gh-notify-notification-create)
  (cl-defstruct (gh-notify-notification
                 (:constructor gh-notify-notification-create)
                 (:copier nil))
    forge-obj topic-obj id type topic number repo-id repo unread status
    updated ts date reason url title state is-marked line))

(load-module-file "modules/git/autoload/gh-notify.el")

(defclass gh-notify-tests-forge-obj ()
  ((unread-p :initarg :unread-p))
  "Stand-in for the forge object behind a notification.")

(defvar gh-notify-redraw-on-visit t)
(defvar magit-post-display-buffer-hook nil)

(defun gh-notify-tests--browsed (url)
  "URL the browse command opens for a notification whose url is URL."
  (let (browsed)
    (cl-letf (((symbol-function 'gh-notify-current-notification)
               (lambda () (gh-notify-notification-create :url url)))
              ((symbol-function 'browse-url)
               (lambda (u &rest _) (setq browsed u))))
      (gh-notify-forge-browse-topic-at-point))
    browsed))

(describe "gh-notify-forge-browse-topic-at-point"
  (it "opens the github.com page of a pull request api url"
    (expect (gh-notify-tests--browsed
             "https://api.github.com/repos/advthreat/tenzin/pulls/2030")
            :to-equal "https://github.com/advthreat/tenzin/pull/2030"))
  (it "opens the github.com page of an issue api url"
    (expect (gh-notify-tests--browsed "https://api.github.com/repos/o/r/issues/7")
            :to-equal "https://github.com/o/r/issues/7"))
  (it "keeps api., repos and pulls inside owner and repo names"
    (expect (gh-notify-tests--browsed
             "https://api.github.com/repos/a/api.b/pulls/1")
            :to-equal "https://github.com/a/api.b/pull/1")
    (expect (gh-notify-tests--browsed
             "https://api.github.com/repos/pulls/repos/pulls/1")
            :to-equal "https://github.com/pulls/repos/pull/1")))

;; GitHub's notification thread JSON (REST /notifications), parsed as plists.
;; Its subject url is what the notification's url field carries.

(defconst gh-notify-tests--name-gen
  (gen/fmap (lambda (parts) (apply #'concat "x" parts))
            (gen/list (gen/elements '("a" "1" "-" "." "_" "api." "repos" "pulls")))))

(defconst gh-notify-tests--thread-gen
  (gen/let [owner gh-notify-tests--name-gen
            repo gh-notify-tests--name-gen
            n (gen/fmap #'1+ gen/nat)
            type (gen/elements '("PullRequest" "Issue"))
            unread gen/boolean
            title gen/string-ascii]
    (let ((full (concat owner "/" repo)))
      (list :id (number-to-string n)
            :unread (if unread t :false)
            :reason "review_requested"
            :updated_at "2026-12-08T10:00:00Z"
            :subject (list :title title
                           :type type
                           :url (format "https://api.github.com/repos/%s/%s/%d"
                                        full
                                        (if (equal type "Issue") "issues" "pulls")
                                        n))
            :repository (list :full_name full)
            :url (format "https://api.github.com/notifications/threads/%d" n)))))

(defun gh-notify-tests--api-url-p (s)
  "Non-nil when S is an api.github.com issue or pull request url."
  (and (stringp s)
       (string-match-p
        "\\`https://api\\.github\\.com/repos/[^/]+/[^/]+/\\(issues\\|pulls\\)/[0-9]+\\'"
        s)))

(s/def :gh-notify-tests/id stringp)
(s/def :gh-notify-tests/unread '(t :false))
(s/def :gh-notify-tests/reason stringp)
(s/def :gh-notify-tests/updated_at stringp)
(s/def :gh-notify-tests/title stringp)
(s/def :gh-notify-tests/type '("PullRequest" "Issue"))
(s/def :gh-notify-tests.subject/url
       (s/with-gen #'gh-notify-tests--api-url-p
                   (lambda ()
                     (gen/fmap (lambda (th) (plist-get (plist-get th :subject) :url))
                               gh-notify-tests--thread-gen))))
(s/def :gh-notify-tests/subject
       (s/keys :req-un [:gh-notify-tests/title :gh-notify-tests/type
                        :gh-notify-tests.subject/url]))
(s/def :gh-notify-tests/full_name stringp)
(s/def :gh-notify-tests/repository (s/keys :req-un [:gh-notify-tests/full_name]))
(s/def :gh-notify-tests.thread/url stringp)
(s/def :gh-notify-tests/thread
       (s/keys :req-un [:gh-notify-tests/id :gh-notify-tests/unread
                        :gh-notify-tests/reason :gh-notify-tests/updated_at
                        :gh-notify-tests/subject :gh-notify-tests/repository
                        :gh-notify-tests.thread/url]))

(defconst gh-notify-tests--recorded-thread
  "{\"id\":\"1\",\"unread\":true,\"reason\":\"review_requested\",
    \"updated_at\":\"2026-12-08T10:00:00Z\",
    \"subject\":{\"title\":\"Fix it\",
                 \"url\":\"https://api.github.com/repos/octocat/Hello-World/pulls/1347\",
                 \"latest_comment_url\":\"https://api.github.com/repos/octocat/Hello-World/issues/comments/1\",
                 \"type\":\"PullRequest\"},
    \"repository\":{\"id\":1296269,\"full_name\":\"octocat/Hello-World\"},
    \"url\":\"https://api.github.com/notifications/threads/1\"}"
  "A notification thread in the shape GitHub's REST docs show.")

(defun gh-notify-tests--segments (url)
  "Path segments of URL."
  (split-string (url-filename (url-generic-parse-url url)) "/" t))

(s/fdef gh-notify-html-url
        :args (s/cat :url :gh-notify-tests.subject/url)
        :ret stringp
        :fn (lambda (%)
              (pcase-let ((`(,_repos ,owner ,repo ,kind ,n)
                           (gh-notify-tests--segments
                            (map-nested-elt % '(:args :url))))
                          (ret (plist-get % :ret)))
                (and (equal (url-host (url-generic-parse-url ret)) "github.com")
                     (equal (gh-notify-tests--segments ret)
                            (list owner repo
                                  (if (equal kind "pulls") "pull" kind) n))))))

(describe "GitHub notification thread"
  (it "conforms in the recorded shape"
    (expect (json-parse-string gh-notify-tests--recorded-thread
                               :object-type 'plist)
            :to-conform-to :gh-notify-tests/thread))
  (it "has generated threads that conform"
    (tc/checking "thread gen" (:num-tests 50 :max-size 8)
        [thread gh-notify-tests--thread-gen]
      (expect thread :to-conform-to :gh-notify-tests/thread))))

(describe "gh-notify-html-url"
  (it "meets its fdef"
    (stest/checking 'gh-notify-html-url
                    '(:spec-test-check/opts (:num-tests 100 :max-size 8))))
  (it "maps a thread's subject url to the page of its repository and number"
    (tc/checking "thread -> page" (:num-tests 100 :max-size 8)
        [thread gh-notify-tests--thread-gen]
      (let* ((subject (plist-get thread :subject))
             (page (gh-notify-html-url (plist-get subject :url))))
        (expect page :to-equal
                (format "https://github.com/%s/%s/%s"
                        (plist-get (plist-get thread :repository) :full_name)
                        (if (equal (plist-get subject :type) "Issue") "issues" "pull")
                        (plist-get thread :id)))))))

(describe "gh-notify-notification-read-p"
  (it "is nil for an unread notification and non-nil for a read one"
    (let ((unread (gh-notify-notification-create
                   :forge-obj (gh-notify-tests-forge-obj :unread-p t)))
          (read (gh-notify-notification-create
                 :forge-obj (gh-notify-tests-forge-obj :unread-p nil))))
      (expect (gh-notify-notification-read-p unread) :to-be nil)
      (expect (gh-notify-notification-read-p read) :to-be t)))
  (it "reads the notification at point when given none"
    (cl-letf (((symbol-function 'gh-notify-current-notification)
               (lambda ()
                 (gh-notify-notification-create
                  :forge-obj (gh-notify-tests-forge-obj :unread-p nil)))))
      (expect (gh-notify-notification-read-p) :to-be t)))
  (it "is nil when the notification has no forge object"
    (expect (gh-notify-notification-read-p (gh-notify-notification-create))
            :to-be nil)))

(defun gh-notify-tests--mark (&optional prev)
  "Mark the middle of three lines read; PREV moves back.
Return (TEXT LINE READ-ONLY UNREAD STATUS-CALLS)."
  (let* ((obj (gh-notify-tests-forge-obj :unread-p t))
         (n (gh-notify-notification-create :forge-obj obj :topic 'tp :unread t))
         (calls nil)
         (kill-ring nil)
         (kill-ring-yank-pointer nil)
         (interprogram-cut-function nil))
    (cl-letf (((symbol-function 'gh-notify-current-notification) (lambda () n))
              ((symbol-function 'forge-get-repository)
               (lambda (o) (and (eq o obj) 'repo)))
              ((symbol-function 'forge-get-topic)
               (lambda (repo topic) (list repo topic)))
              ((symbol-function 'gh-notify-set-notification-status)
               (lambda (notification status)
                 (push (list (eq notification n) status gh-notify-redraw-on-visit)
                       calls)))
              ((symbol-function 'gh-notify-render-notification)
               (lambda (notification)
                 (format "rendered unread=%s" (gh-notify-notification-unread
                                               notification)))))
      (with-temp-buffer
        (insert "one\ntwo\nthree\n")
        (goto-char (point-min))
        (forward-line 1)
        (setq buffer-read-only t)
        (if prev
            (gh-notify-mark-read-and-move-prev)
          (gh-notify-mark-read-and-move-next))
        (list (buffer-string) (line-number-at-pos) (bolp) buffer-read-only
              (gh-notify-notification-unread n) calls)))))

(describe "gh-notify-mark-read-and-move-next"
  (it "marks done, redraws the line read, and moves to the next line"
    (expect (gh-notify-tests--mark) :to-equal
            '("one\nrendered unread=nil\nthree\n" 3 t t nil ((t done nil))))))

(describe "gh-notify-mark-read-and-move-prev"
  (it "marks done, redraws the line read, and moves to the previous line"
    (expect (gh-notify-tests--mark :prev) :to-equal
            '("one\nrendered unread=nil\nthree\n" 1 t t nil ((t done nil))))))

(describe "gh-notify-code-review-forge-pr-at-point"
  (it "visits the topic with the code-review hook on, then removes the hook"
    (let ((magit-post-display-buffer-hook nil)
          (obj (gh-notify-tests-forge-obj :unread-p nil))
          seen)
      (cl-letf (((symbol-function 'gh-notify-current-notification)
                 (lambda () (gh-notify-notification-create :forge-obj obj)))
                ((symbol-function 'forge-visit-topic)
                 (lambda (o)
                   (setq seen (list (eq o obj)
                                    (memq 'code-review-forge-pr-at-point
                                          magit-post-display-buffer-hook))))))
        (gh-notify-code-review-forge-pr-at-point))
      (expect seen :to-equal '(t (code-review-forge-pr-at-point)))
      (expect magit-post-display-buffer-hook :to-be nil)))
  (it "removes the hook when the visit fails"
    (let ((magit-post-display-buffer-hook nil))
      (cl-letf (((symbol-function 'gh-notify-current-notification)
                 (lambda () (gh-notify-notification-create)))
                ((symbol-function 'forge-visit-topic)
                 (lambda (_) (error "No topic"))))
        (expect (gh-notify-code-review-forge-pr-at-point) :to-throw 'error))
      (expect magit-post-display-buffer-hook :to-be nil))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

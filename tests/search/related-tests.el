;;; tests/search/related-tests.el --- search/autoload/related.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'cl-lib)
(require 'test-check)

;; slacko is absent from the batch tier; seed reading needs only its mode.
(unless (fboundp 'slacko-thread-mode)
  (define-derived-mode slacko-thread-mode text-mode "Slack-Thread"))

(load-module-file "modules/search/autoload/related.el")

(defconst related-tests--slack-url "https://x.slack.com/archives/C2/p1700000000000002")

(defconst related-tests--items
  (list (list :id "jira:SAC-2" :source "jira" :label "SAC-2" :title "Tap fails again"
              :url "https://qlik-dev.atlassian.net/browse/SAC-2" :status "Open" :score 0.6
              :depth 1 :via '("SAC-1") :how "link" :relation "relates to")
        (list :id "gh:o/r#4" :source "github" :label "o/r#4" :title "Follow-up"
              :url "https://github.com/o/r/pull/4" :status "open" :score 0.7
              :depth 1 :via '("SAC-1") :how "mention")
        (list :id "slack:C2/1700000000.000002" :source "slack" :label "#reviews"
              :title "review\nplease" :url related-tests--slack-url :status "2026-11-02"
              :score 0.8 :depth 2 :via '("SAC-1" "o/r#3") :how "mention")
        (list :id "gh:o/r#3" :source "github" :label "o/r#3" :title "SAC-1: fix the tap"
              :url "https://github.com/o/r/pull/3" :status "merged" :score 0.95
              :depth 1 :via '("SAC-1") :how "mention"))
  "Finds of a walk from SAC-1, in the order they arrived.")

(defconst related-tests--events
  (append (list (list :event "start" :depth 2
                      :seed (list :label "SAC-1" :title "Tap fails" :source "jira"))
                (list :event "hop" :depth 1 :candidates 5))
          (mapcar (lambda (item) (list :event "item" :item item)) related-tests--items)
          (list (list :event "warning" :message "slack: call limit of 40 reached")
                (list :event "progress" :depth 1 :checked 5 :kept 4)
                (list :event "done" :checked 7 :kept 4 :ms 6100)))
  "The events of that walk.")

(defun related-tests--arrays (value)
  "VALUE with each list of strings made a vector, as `json-serialize' needs."
  (cond ((and (consp value) (stringp (car value))) (vconcat value))
        ((consp value) (mapcar #'related-tests--arrays value))
        (t value)))

(defun related-tests--json (event)
  "EVENT as one line of JSON text, decoded as the walk's output is."
  (decode-coding-string (json-serialize (related-tests--arrays event)) 'utf-8))

(defun related-tests--state (&optional events)
  "The state after EVENTS, the fixture walk's events by default."
  (seq-reduce #'related-items--reduce (or events related-tests--events)
              (list :seed-arg "SAC-1" :phase 'running)))

(defun related-tests--targets (text)
  "(STRING DISPLAY) of each embark target in TEXT, in order."
  (mapcar (lambda (start)
            (list (substring-no-properties
                   text start (next-single-property-change start 'related-items-target text (length text)))
                  (when-let* ((display (get-text-property start 'display text)))
                    (substring-no-properties display))))
          (seq-filter (lambda (pos)
                        (and (get-text-property pos 'related-items-target text)
                             (not (and (< 0 pos) (get-text-property (1- pos) 'related-items-target text)))))
                      (number-sequence 0 (1- (length text))))))

(defun related-tests--target-at (text label)
  "The target in TEXT whose label shows as LABEL: (STRING DISPLAY)."
  (seq-find (lambda (target) (equal label (or (cadr target) (car target))))
            (related-tests--targets text)))

(defun related-tests--script (body)
  "A shell script running BODY, in a temp file that is deleted after the spec."
  (let ((file (make-temp-file "related-walk" nil ".sh" body)))
    (push file related-tests--scripts)
    file))

(defvar related-tests--scripts nil
  "Scripts the specs wrote.")

(defvar related-tests--marker nil
  "Set in a results buffer to tell whether a later walk kept the buffer's mode.")

(defmacro related-tests--with-walk (script-body &rest body)
  "Run BODY in a buffer whose walk is the shell SCRIPT-BODY, with it finished."
  (declare (indent 1))
  `(let* ((related-items-program "sh")
          (related-items-script (related-tests--script ,script-body))
          (buffer (generate-new-buffer "*related-test*")))
     (unwind-protect
         (with-current-buffer buffer
           (related-items-mode)
           (related-items--start "SAC-1")
           (accept-process-output-until
            (lambda () (not (eq 'running (plist-get related-items--state :phase))))
            10)
           ,@body)
       (kill-buffer buffer))))

(describe "related-items--split-lines"
  (it "keeps the text after the last newline for the next chunk"
    (expect (related-items--split-lines "" "a\nb") :to-equal '(("a") . "b"))
    (expect (related-items--split-lines "x" "y\n") :to-equal '(("xy") . ""))
    (expect (related-items--split-lines "" "\n\na\n") :to-equal '(("a") . "")))

  (it "parses the same events however the output is cut into chunks"
    (tc/checking "chunks" (:num-tests 100 :max-size 20)
        [events (gen/list (gen/let [event (gen/elements '("hop" "item" "warning" "note"))
                                    message (gen/fmap (lambda (parts) (apply #'concat parts))
                                                      (gen/list (gen/elements '("a" "ü" "\"" "{" "}" "\n" " " "–"))))
                                    n gen/nat]
                            (list :event event :message message :n n)))
         cuts (gen/list gen/nat)]
      (let* ((text (mapconcat (lambda (event) (concat (related-tests--json event) "\n")) events ""))
             (positions (sort (seq-uniq (mapcar (lambda (cut) (% cut (1+ (length text)))) cuts)) #'<))
             (chunks (cl-mapcar (lambda (from to) (substring text from to))
                                (cons 0 positions) (append positions (list (length text)))))
             (parsed (car (seq-reduce
                           (pcase-lambda (`(,acc . ,pending) chunk)
                             (pcase-let ((`(,lines . ,rest) (related-items--split-lines pending chunk)))
                               (cons (append acc (mapcar #'related-items--parse-line lines)) rest)))
                           chunks (cons nil "")))))
        (expect parsed :to-equal events)))))

(describe "related-items--parse-line"
  (it "reads a line that is not JSON as a note"
    (expect (related-items--parse-line "autopilot: cannot read \"x\"")
            :to-equal '(:event "note" :message "autopilot: cannot read \"x\"")))

  (it "reads JSON null and false as nil"
    (expect (related-items--parse-line "{\"event\":\"item\",\"item\":{\"relation\":null,\"seen\":false}}")
            :to-equal '(:event "item" :item (:relation nil :seen nil)))))

(describe "related-items--reduce"
  (it "collects the seed, the finds in order, the warnings and the counts"
    (let ((state (related-tests--state)))
      (expect (plist-get (plist-get state :seed) :label) :to-equal "SAC-1")
      (expect (plist-get state :hops) :to-be 2)
      (expect (plist-get state :depth) :to-be 1)
      (expect (mapcar (lambda (item) (plist-get item :id)) (plist-get state :items))
              :to-equal (mapcar (lambda (item) (plist-get item :id)) related-tests--items))
      (expect (plist-get state :warnings) :to-equal '("slack: call limit of 40 reached"))
      (expect (list (plist-get state :phase) (plist-get state :checked) (plist-get state :kept)
                    (plist-get state :ms))
              :to-equal '(done 7 4 6100))))

  (it "counts what a hop checked and kept before the walk is done"
    (let ((state (related-tests--state (seq-take-while (lambda (event)
                                                         (not (equal "done" (plist-get event :event))))
                                                       related-tests--events))))
      (expect (list (plist-get state :phase) (plist-get state :checked) (plist-get state :kept))
              :to-equal '(running 5 4))))

  (it "leaves the state it was given as it was"
    (let ((state (list :seed-arg "SAC-1" :phase 'running)))
      (related-items--reduce state '(:event "done" :checked 1 :kept 0 :ms 5))
      (expect state :to-equal '(:seed-arg "SAC-1" :phase running))))

  (it "keeps an error's message and the notes"
    (let ((state (related-tests--state '((:event "note" :message "noise")
                                         (:event "error" :message "cannot fetch SAC-1: gone")))))
      (expect (list (plist-get state :phase) (plist-get state :message) (plist-get state :notes))
              :to-equal '(error "cannot fetch SAC-1: gone" ("noise"))))))

(describe "related-items--text"
  (it "shows the seed, then Slack, GitHub and Jira, the most related first"
    (let* ((plain (substring-no-properties (related-items--text (related-tests--state))))
           (at (lambda (section) (string-match-p (regexp-quote section) plain)))
           (sections (mapcar at '("Slack (1)" "GitHub (2)" "Jira (1)" "Warnings"))))
      (expect (string-prefix-p "Related to SAC-1: Tap fails\n\n" plain) :to-be t)
      (expect (seq-every-p #'numberp sections) :to-be t)
      (expect sections :to-equal (sort (copy-sequence sections) #'<))
      (expect (< (funcall at "o/r/pull/3") (funcall at "o/r/pull/4")) :to-be t)
      (expect plain :to-match "  https://github.com/o/r/pull/3  SAC-1: fix the tap\n")
      (expect plain :to-match "review please")
      (expect plain :to-match "  - slack: call limit of 40 reached\n")))

  (it "keeps a link's URL as text, shown as its label, and a Jira key as itself"
    (let ((text (related-items--text (related-tests--state))))
      (expect (related-tests--targets text)
              :to-equal (list (list related-tests--slack-url "#reviews")
                              '("https://github.com/o/r/pull/3" "o/r#3")
                              '("https://github.com/o/r/pull/4" "o/r#4")
                              '("SAC-2" nil)))
      (expect (related-tests--target-at text "o/r#3") :to-equal '("https://github.com/o/r/pull/3" "o/r#3"))))

  (it "says how each find was found"
    (let ((plain (substring-no-properties (related-items--text (related-tests--state)))))
      (expect plain :to-match "Open, linked from SAC-1 (relates to)\n")
      (expect plain :to-match "2026-11-02, mentions o/r#3, via SAC-1 > o/r#3\n")
      (expect plain :to-match "merged, mentions SAC-1\n")
      (expect plain :not :to-match "mentions SAC-1, via")))

  (it "puts an unjudged find among the judged ones as a 0.5"
    (let* ((items (list (list :source "jira" :label "SAC-3" :score 0.4 :via '("SAC-1") :how "link")
                        (list :source "jira" :label "SAC-4" :via '("SAC-1") :how "link")
                        (list :source "jira" :label "SAC-5" :score 0.6 :via '("SAC-1") :how "link")))
           (plain (substring-no-properties
                   (related-items--text (list :seed-arg "SAC-1" :phase 'done :items items)))))
      (expect (mapcar (lambda (key) (string-match-p key plain)) '("SAC-5" "SAC-4" "SAC-3"))
              :to-equal (sort (mapcar (lambda (key) (string-match-p key plain)) '("SAC-5" "SAC-4" "SAC-3")) #'<))
      (expect plain :to-match "\n  SAC-4  \n")))

  (it "lays out the sections, entries and warnings exactly so"
    (expect (substring-no-properties (related-items--text (related-tests--state)))
            :to-equal
            (concat "Related to SAC-1: Tap fails\n\n"
                    "Slack (1)\n"
                    "  " related-tests--slack-url "  review please\n"
                    "    2026-11-02, mentions o/r#3, via SAC-1 > o/r#3\n"
                    "\n"
                    "GitHub (2)\n"
                    "  https://github.com/o/r/pull/3  SAC-1: fix the tap\n"
                    "    merged, mentions SAC-1\n"
                    "  https://github.com/o/r/pull/4  Follow-up\n"
                    "    open, mentions SAC-1\n"
                    "\n"
                    "Jira (1)\n"
                    "  SAC-2  Tap fails again\n"
                    "    Open, linked from SAC-1 (relates to)\n"
                    "\n"
                    "Warnings\n"
                    "  - slack: call limit of 40 reached\n")))

  (it "dims the label and title of a weak find, and only of a weak one"
    (let* ((items (list (list :source "jira" :label "SAC-3" :title "Support epic" :score 0.2 :weak t
                              :via '("SAC-1") :how "link")
                        (list :source "github" :label "o/r#5" :title "Fix" :score 0.3 :weak t
                              :url "https://github.com/o/r/pull/5" :via '("SAC-1") :how "mention")
                        (list :source "jira" :label "SAC-4" :title "Same bug" :score 0.9
                              :via '("SAC-1") :how "link")))
           (text (related-items--text (list :seed-arg "SAC-1" :phase 'done :items items)))
           (face-at (lambda (string) (get-text-property (string-match (regexp-quote string) text) 'face text))))
      (expect (funcall face-at "Support epic") :to-be 'shadow)
      (expect (funcall face-at "SAC-3") :to-equal '(shadow link))
      (expect (get-text-property 0 'face (get-text-property (string-match "https://github.com/o/r/pull/5" text)
                                                            'display text))
              :to-equal '(shadow link))
      (expect (funcall face-at "Same bug") :to-be nil)
      (expect (funcall face-at "SAC-4") :to-be 'link)
      (expect (substring-no-properties text) :not :to-match "[0-9]\\.[0-9]")))

  (it "lists each warning on a line of its own"
    (expect (substring-no-properties
             (related-items--text '(:seed-arg "SAC-1" :phase done :warnings ("slack: down" "jira: slow"))))
            :to-equal "Related to SAC-1\n\nNothing related found.\n\nWarnings\n  - slack: down\n  - jira: slow\n"))

  (it "names the seed by its label once the walk knows it, by the seed it was given before"
    (expect (substring-no-properties
             (related-items--text (list :seed-arg related-tests--slack-url :phase 'running)))
            :to-equal (concat "Related to " related-tests--slack-url "\n\nWalking...\n"))
    (expect (substring-no-properties
             (related-items--text (list :seed-arg related-tests--slack-url :phase 'done
                                        :seed '(:label "#reviews" :title "review please"))))
            :to-equal "Related to #reviews: review please\n\nNothing related found.\n")
    (expect (substring-no-properties (related-items--text '(:seed-arg "SAC-1" :phase error :message "gone")))
            :to-equal "Related to SAC-1\n\nFailed: gone\n\n"))

  (it "cuts a long title to 100 characters and shows a missing one as nothing"
    (let ((plain (substring-no-properties
                  (related-items--text
                   (list :seed-arg "SAC-1" :phase 'done
                         :items (list (list :source "jira" :label "SAC-3" :score 0.9 :title (make-string 150 ?a)
                                            :via '("SAC-1") :how "link")
                                      (list :source "jira" :label "SAC-4" :score 0.8
                                            :via '("SAC-1") :how "link")))))))
      (expect plain :to-match (concat "  SAC-3  " (make-string 97 ?a) "\\.\\.\\.\n"))
      (expect plain :to-match "\n  SAC-4  \n")))

  (it "orders the finds the same way whatever order they arrived in"
    (let* ((items (list (list :source "jira" :label "SAC-3" :score 0.4 :via '("SAC-1") :how "link")
                        (list :source "jira" :label "SAC-4" :via '("SAC-1") :how "link")
                        (list :source "jira" :label "SAC-5" :score 0.6 :via '("SAC-1") :how "link")
                        (list :source "jira" :label "SAC-6" :score 0.6 :via '("SAC-1") :how "link")))
           (order (lambda (arrived)
                    (mapcar (lambda (item) (plist-get item :label)) (related-items--sorted arrived))))
           (permutations (lambda (self list)
                           (if (null list)
                               '(nil)
                             (seq-mapcat (lambda (x)
                                           (mapcar (lambda (rest) (cons x rest))
                                                   (funcall self self (remove x list))))
                                         list)))))
      (expect (seq-uniq (mapcar order (funcall permutations permutations items)))
              :to-equal '(("SAC-5" "SAC-6" "SAC-4" "SAC-3")))))

  (it "tells a walk that runs, found nothing, or failed"
    (expect (related-items--text '(:seed-arg "SAC-1" :phase running)) :to-match "Walking\\.\\.\\.")
    (expect (related-items--text '(:seed-arg "SAC-1" :phase done)) :to-match "Nothing related found")
    (expect (related-items--text '(:seed-arg "SAC-1" :phase error :message "gone"))
            :to-match "Failed: gone")
    (expect (related-items--text '(:seed-arg "SAC-1" :phase error :message "gone"))
            :not :to-match "Walking")))

(describe "related-items--entry"
  (it "shows the target, the title cut to 100 and how it was found, dimmed exactly when weak"
    (tc/checking "entry" (:num-tests 100 :max-size 30)
        [source (gen/elements '("jira" "github" "slack" "notes"))
         weak gen/boolean
         title (gen/fmap (lambda (parts) (apply #'concat parts))
                         (gen/list (gen/elements '("fix" " " "\n" "a b" "\t" "longword-0123456789"))))
         status (gen/elements '(nil "Open" "merged"))]
      (let* ((jira (equal source "jira"))
             (note (equal source "notes"))
             (item (list :source source :label (if jira "SAC-7" "o/r#7")
                         :url (if jira "https://qlik-dev.atlassian.net/browse/SAC-7"
                                "https://github.com/o/r/pull/7")
                         :path "/n/daily/2026-12.org" :line 12
                         :title title :status status :weak weak :via '("SAC-1") :how "link"))
             (entry (related-items--entry item))
             (lines (split-string entry "\n"))
             (target-end (next-single-property-change 2 'related-items-target entry))
             (shown (replace-regexp-in-string "[ \t\n]+" " " title))
             (want-title (if (<= (length shown) 100) shown (concat (substring shown 0 97) "...")))
             (label-face (if jira
                             (get-text-property 2 'face entry)
                           (get-text-property 0 'face (get-text-property 2 'display entry)))))
        (expect (list (length lines) (car (last lines))) :to-equal '(3 ""))
        (expect (substring-no-properties entry 0 2) :to-equal "  ")
        (expect (substring-no-properties entry 2 target-end)
                :to-equal (cond (jira "SAC-7")
                                (note "/n/daily/2026-12.org")
                                (t "https://github.com/o/r/pull/7")))
        (expect (get-text-property 2 'help-echo entry)
                :to-equal (cond (jira nil)
                                (note "/n/daily/2026-12.org:12")
                                (t "https://github.com/o/r/pull/7")))
        (expect (substring-no-properties entry target-end (length (car lines)))
                :to-equal (concat "  " want-title))
        (expect label-face :to-equal (if weak '(shadow link) 'link))
        (unless (string-empty-p want-title)
          (expect (get-text-property (+ target-end 2) 'face entry) :to-equal (and weak 'shadow)))
        (expect (nth 1 lines) :to-equal (concat "    " (when status (concat status ", ")) "linked from SAC-1"))
        (expect (get-text-property (+ (length (car lines)) 5) 'face entry) :to-be 'shadow)
        (expect (seq-every-p (lambda (i) (eq item (get-text-property i 'related-items-item entry)))
                             (number-sequence 0 (1- (length entry))))
                :to-be t)))))

(describe "related-items--sorted"
  (it "keeps every find, orders them by score with an unjudged one as 0.5 and ties by label, whatever the arrival order"
    (tc/checking "sorted" (:num-tests 100 :max-size 12)
        [scores (gen/list (gen/one-of [(gen/return nil) (gen/elements '(0.1 0.4 0.5 0.6 0.9))]))]
      (let* ((items (seq-map-indexed (lambda (score i) (list :label (format "SAC-%03d" i) :score score))
                                     scores))
             (sorted (related-items--sorted items))
             (rank (lambda (item) (or (plist-get item :score) 0.5)))
             (label (lambda (item) (plist-get item :label))))
        (expect (sort (mapcar label sorted) #'string<) :to-equal (mapcar label items))
        (expect (seq-remove (pcase-lambda (`(,a . ,b))
                              (or (< (funcall rank b) (funcall rank a))
                                  (and (= (funcall rank a) (funcall rank b))
                                       (string< (funcall label a) (funcall label b)))))
                            (cl-mapcar #'cons sorted (cdr sorted)))
                :to-equal nil)
        (expect (related-items--sorted (reverse items)) :to-equal sorted)))))

(describe "related-items--target-position"
  (it "finds an entry's own key or link from every position of its two lines"
    (tc/checking "target" (:num-tests 40 :max-size 8)
        [specs (gen/not-empty
                (gen/list (gen/tuple (gen/elements '("jira" "github" "slack" "notes"))
                                     (gen/choose 0 9)
                                     (gen/elements '("fix" "two\nlines" "" "a b")))))]
      (let ((items (seq-map-indexed
                    (pcase-lambda (`[,source ,score ,title] i)
                      (list :source source :score (/ score 10.0) :title title
                            :via '("SAC-1") :how "link" :path (format "/n/%d.org" i) :line 1
                            :label (pcase source
                                     ("jira" (format "SAC-%d" (+ 100 i)))
                                     ("github" (format "o/r#%d" i))
                                     (_ "#c"))
                            :url (pcase source
                                   ("jira" (format "https://qlik-dev.atlassian.net/browse/SAC-%d" (+ 100 i)))
                                   ("github" (format "https://github.com/o/r/pull/%d" i))
                                   (_ (format "https://x.slack.com/archives/C1/p17000000%08d" i)))))
                    specs)))
        (with-temp-buffer
          (related-items-mode)
          (setq related-items--state (list :seed-arg "SAC-1" :phase 'done :items items))
          (related-items--render)
          (expect (seq-remove
                   (lambda (position)
                     (let* ((item (get-text-property position 'related-items-item))
                            (target (progn (goto-char position) (related-items--target-position)))
                            (end (and target (next-single-property-change
                                              target 'related-items-target nil (point-max)))))
                       (and target
                            (equal (buffer-substring-no-properties target end)
                                   (pcase (plist-get item :source)
                                     ("jira" (plist-get item :label))
                                     ("notes" (plist-get item :path))
                                     (_ (plist-get item :url)))))))
                   (seq-filter (lambda (position) (get-text-property position 'related-items-item))
                               (number-sequence (point-min) (1- (point-max)))))
                  :to-equal nil))))))

(describe "related-items--status"
  (it "tells where the walk is"
    (expect (related-items--status '(:phase running)) :to-equal "starting")
    (expect (related-items--status '(:phase running :depth 1 :hops 2 :checked 3 :kept 1))
            :to-equal "hop 1 of 2 - checked 3, kept 1")
    (expect (related-items--status (related-tests--state)) :to-equal "done in 6 s - checked 7, kept 4")
    (expect (related-items--status '(:phase done)) :to-equal "done in 0 s - checked 0, kept 0")
    (expect (related-items--status '(:phase done :ms 1000)) :to-equal "done in 1 s - checked 0, kept 0")
    (expect (substring-no-properties (related-items--status '(:phase error :message "gone")))
            :to-equal "failed: gone")))

(describe "related-items--header-line"
  (it "shows where the walk is and the keys, a percent sign of a failure escaped"
    (with-temp-buffer
      (setq related-items--state '(:phase error :message "100% gone"))
      (expect (substring-no-properties (related-items--header-line))
              :to-equal " failed: 100%% gone  RET open  gr rerun  q quit"))))

(describe "related-items--command"
  (it "runs the related subcommand with JSON lines out"
    (let ((related-items-program "bb")
          (related-items-script "/x/autopilot.bb"))
      (expect (related-items--command "SAC-1")
              :to-equal '("bb" "/x/autopilot.bb" "related" "SAC-1" "--format" "jsonl")))))

(describe "seeds"
  (it "takes the Jira key at point, also from a branch name"
    (with-temp-buffer
      (insert "see SAC-12 now, and SAC-30707___fix")
      (goto-char (point-min))
      (search-forward "SAC-1")
      (expect (related-items--seed-at-point) :to-equal "SAC-12")
      (search-forward "SAC-307")
      (expect (related-items--seed-at-point) :to-equal "SAC-30707")))

  (it "takes no lowercase word for a key"
    (with-temp-buffer
      (insert "see sac-12 now")
      (goto-char 6)
      (expect (related-items--seed-at-point) :to-be nil)))

  (it "takes the key from any position inside it, and the same word in lowercase never"
    (tc/checking "key at point" (:num-tests 100 :max-size 10)
        [project (gen/fmap (lambda (chars) (concat "S" chars))
                           (gen/vector (gen/elements '(?A ?Q ?C ?1 ?_)) 1 4))
         number (gen/choose 1 99999)
         before (gen/elements '("" "see " "(" "x, " "\n"))
         after (gen/elements '("" " now" ")" "___fix" ", y" "\n"))
         offset gen/nat]
      (let* ((key (format "%s-%d" project number))
             (position (+ 1 (length before) (% offset (length key)))))
        (with-temp-buffer
          (insert before key after)
          (goto-char position)
          (expect (related-items--seed-at-point) :to-equal key)
          (erase-buffer)
          (insert before (downcase key) after)
          (goto-char position)
          (expect (related-items--seed-at-point) :to-be nil)))))

  (it "gives the key as plain text, whatever faces the buffer puts on it"
    (with-temp-buffer
      (insert "see " (propertize "SAC-12" 'face 'bold) " now")
      (goto-char 6)
      (expect (related-items--seed-at-point) :to-equal "SAC-12")
      (expect (text-properties-at 0 (related-items--seed-at-point)) :to-be nil)))

  (it "takes a GitHub or Slack URL at point, and no other URL"
    (with-temp-buffer
      (insert "https://github.com/o/r/pull/3 " related-tests--slack-url " https://example.com/a")
      (goto-char (point-min))
      (expect (related-items--seed-at-point) :to-equal "https://github.com/o/r/pull/3")
      (search-forward "x.slack")
      (expect (related-items--seed-at-point) :to-equal related-tests--slack-url)
      (search-forward "example")
      (expect (related-items--seed-at-point) :to-be nil)))

  (it "takes the thread of a Slack thread buffer from its #+SOURCE line"
    (with-temp-buffer
      (insert "#+TITLE: #reviews\n#+SOURCE: " related-tests--slack-url "\n\n* @al\nhi\n")
      (expect (related-items--thread-seed) :to-be nil)
      (slacko-thread-mode)
      (expect (related-items--thread-seed) :to-equal related-tests--slack-url))
    (with-temp-buffer
      (insert "#+TITLE: #reviews\n\n* @al\nhi\n")
      (slacko-thread-mode)
      (expect (related-items--thread-seed) :to-be nil)))

  (it "offers the seed at point first, then the thread, and reads one without either"
    (let (calls)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (prompt initial history default)
                   (push (list prompt initial history) calls)
                   (or default "SAC-9"))))
        (with-temp-buffer
          (insert "#+SOURCE: " related-tests--slack-url "\nabout SAC-5\n")
          (slacko-thread-mode)
          (goto-char (point-max))
          (search-backward "SAC-5")
          (expect (related-items--read-seed) :to-equal "SAC-5")
          (goto-char (point-max))
          (expect (related-items--read-seed) :to-equal related-tests--slack-url))
        (with-temp-buffer
          (expect (related-items--read-seed) :to-equal "SAC-9")))
      ;; embark puts its target into an empty prompt, so nothing may be there first
      (expect (car (last calls)) :to-equal '("Find related to (default SAC-5): " nil nil))
      (expect (car calls) :to-equal '("Find related to: " nil nil))))

  (it "has no thread to walk from outside a Slack thread"
    (with-temp-buffer
      (expect (find-related-items-for-thread) :to-throw 'user-error)))

  (it "takes a Jira browse URL as its key, and a GitHub or Slack URL or no URL as it is"
    (tc/checking "seed" (:num-tests 100 :max-size 10)
        [project (gen/fmap (lambda (chars) (concat "S" chars))
                           (gen/vector (gen/elements '(?A ?Q ?C ?1 ?_)) 1 4))
         number (gen/choose 1 99999)
         host (gen/elements '("qlik-dev.atlassian.net" "jira.example.com"))
         scheme (gen/elements '("https://" "http://"))
         tail (gen/elements '("" "?focusedCommentId=9" "#comment" "/"))]
      (let ((key (format "%s-%d" project number)))
        (expect (related-items--seed (concat scheme host "/browse/" key tail)) :to-equal key)
        (dolist (seed (list key
                            (format "o/r#%d" number)
                            (format "https://github.com/o/r/pull/%d" number)
                            (format "https://x.slack.com/archives/C1/p17%d" number)))
          (expect (related-items--seed seed) :to-equal seed)))))

  (it "refuses a URL that no walk reads"
    (dolist (url '("https://example.com/a" "https://www.youtube.com/watch?v=1" "file:///n/x.org"
                   "https://github.com/o/r" "https://qlik-dev.atlassian.net/browse/sac-1"))
      (expect (related-items--seed url) :to-throw 'user-error))))

(describe "related-items--render"
  (it "shows the state once, however often it renders, and keeps point's line and column"
    (with-temp-buffer
      (related-items-mode)
      (setq related-items--state (related-tests--state (seq-take related-tests--events 3)))
      (related-items--render)
      (goto-char (point-min))
      (forward-line 4)
      (move-to-column 6)
      (setq related-items--state (related-tests--state))
      (related-items--render)
      (expect (list (line-number-at-pos) (current-column)) :to-equal '(5 6))
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-equal (substring-no-properties (related-items--text (related-tests--state)))))))

(describe "related-items-visit"
  (it "acts on the item whose first character point is on"
    (let (seen)
      (cl-letf (((symbol-function 'embark-dwim) (lambda () (push (thing-at-point 'url t) seen))))
        (with-temp-buffer
          (related-items-mode)
          (setq related-items--state (related-tests--state))
          (related-items--render)
          (goto-char (point-min))
          (search-forward "Follow-up")
          (goto-char (line-beginning-position))
          (related-items-visit)
          (expect seen :to-equal '("https://github.com/o/r/pull/4"))))))

  (it "acts on the key or link of the item at point, from either of its lines"
    (let (seen)
      (cl-letf (((symbol-function 'embark-dwim)
                 (lambda () (push (or (thing-at-point 'url t) (thing-at-point 'symbol t)) seen))))
        (with-temp-buffer
          (related-items-mode)
          (setq related-items--state (related-tests--state))
          (related-items--render)
          (goto-char (point-min))
          (search-forward "via SAC-1 > o/r#3")
          (related-items-visit)
          (goto-char (point-min))
          (search-forward "Tap fails again")
          (related-items-visit)
          (expect (nreverse seen) :to-equal (list related-tests--slack-url "SAC-2"))
          (goto-char (point-min))
          (search-forward "GitHub (")
          (expect (related-items-visit) :to-throw 'user-error)))))

  (it "keeps point where it was"
    (cl-letf (((symbol-function 'embark-dwim) #'ignore))
      (with-temp-buffer
        (related-items-mode)
        (setq related-items--state (related-tests--state))
        (related-items--render)
        (goto-char (point-min))
        (search-forward "via SAC-1 > o/r#3")
        (let ((before (point)))
          (related-items-visit)
          (expect (point) :to-be before))))))

(describe "notes in the results"
  :var (note)
  (before-each
    (setq note (list :id "note:daily/2026-12.org:2" :source "notes" :kind "note" :label "2026-12"
                     :title "Lewis asking about the driver" :url "file:///n/daily/2026-12.org"
                     :path "/n/daily/2026-12.org" :line 2 :status "2026-12-14 Monday" :score 0.9
                     :depth 1 :via '("SAC-1") :how "mention")))

  (it "come last, a note's file as text shown as its label, under the headings above it"
    (let ((text (related-items--text (list :seed-arg "SAC-1" :phase 'done
                                           :items (list note (car related-tests--items))))))
      (expect (substring-no-properties text)
              :to-equal (concat "Related to SAC-1\n\n"
                                "Jira (1)\n"
                                "  SAC-2  Tap fails again\n"
                                "    Open, linked from SAC-1 (relates to)\n"
                                "\n"
                                "Notes (1)\n"
                                "  /n/daily/2026-12.org  Lewis asking about the driver\n"
                                "    2026-12-14 Monday, mentions SAC-1\n"))
      (expect (related-tests--target-at text "2026-12") :to-equal '("/n/daily/2026-12.org" "2026-12"))))

  (it "show a file under the home directory from ~"
    (expect (substring-no-properties
             (related-items--target (plist-put (copy-sequence note) :path (expand-file-name "~/org/x.org"))))
            :to-equal "~/org/x.org"))

  (it "open at their heading on RET, without embark"
    (let* ((file (make-temp-file "related-note" nil ".org" "* 2026-12-14 Monday\n** Lewis\nSAC-1\n* Later\n"))
           (item (plist-put (copy-sequence note) :path file))
           visited)
      (unwind-protect
          (cl-letf (((symbol-function 'embark-dwim) (lambda () (error "Embark acted on a note"))))
            (with-temp-buffer
              (related-items-mode)
              (setq related-items--state (list :seed-arg "SAC-1" :phase 'done :items (list item)))
              (related-items--render)
              (goto-char (point-min))
              (search-forward "mentions SAC-1")
              (save-window-excursion
                (related-items-visit)
                ;; /tmp is a symlink on macOS, and a test may visit truenames
                (setq visited (list (file-truename (buffer-file-name)) (line-number-at-pos)
                                    (buffer-substring-no-properties (line-beginning-position)
                                                                    (line-end-position)))))))
        (when-let* ((buffer (find-buffer-visiting file))) (kill-buffer buffer))
        (delete-file file))
      (expect visited :to-equal (list (file-truename file) 2 "** Lewis"))))

  (it "open a note that is already visited and folded at its heading, unfolded"
    (let* ((file (make-temp-file "related-note" nil ".org" "* 2026-12-14 Monday\n** Lewis\nSAC-1\n* Later\nmore\n"))
           (item (plist-put (copy-sequence note) :path file))
           (visiting (find-file-noselect file))
           seen)
      (unwind-protect
          (progn
            (with-current-buffer visiting
              (org-overview)
              (goto-char (point-max)))
            (with-temp-buffer
              (related-items-mode)
              (setq related-items--state (list :seed-arg "SAC-1" :phase 'done :items (list item)))
              (related-items--render)
              (goto-char (point-min))
              (search-forward "mentions SAC-1")
              (save-window-excursion
                (related-items-visit)
                (setq seen (list (eq (current-buffer) visiting) (line-number-at-pos)
                                 (invisible-p (point)))))))
        (kill-buffer visiting)
        (delete-file file))
      (expect seen :to-equal '(t 2 nil)))))

(describe "the walk process"
  (after-all
    (mapc #'delete-file related-tests--scripts)
    (setq related-tests--scripts nil))

  (it "streams the events into the buffer"
    (related-tests--with-walk
        (concat "printf '%s\\n' "
                (mapconcat (lambda (event) (shell-quote-argument (related-tests--json event)))
                           related-tests--events " "))
      (expect (plist-get related-items--state :phase) :to-be 'done)
      (expect (buffer-string) :to-match "o/r#3\\|github.com/o/r/pull/3")
      (expect (substring-no-properties (buffer-string)) :to-match "Slack (1)")))

  (it "fails with the last line the walk printed when it exits without a verdict"
    (related-tests--with-walk "echo 'autopilot: cannot read \"x\"' >&2; exit 1"
      (expect (plist-get related-items--state :phase) :to-be 'error)
      (expect (plist-get related-items--state :message) :to-equal "autopilot: cannot read \"x\"")
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-match "Failed: autopilot: cannot read")))

  (it "reads a last line that has no newline"
    (related-tests--with-walk "printf '{\"event\":\"done\",\"checked\":2,\"kept\":0,\"ms\":10}'"
      (expect (plist-get related-items--state :phase) :to-be 'done)
      (expect (plist-get related-items--state :checked) :to-be 2)))

  (it "names a walk that exits silently by its exit code"
    (related-tests--with-walk "exit 3"
      (expect (plist-get related-items--state :message) :to-equal "the walk exited with 3")))

  (it "stops the running walk when it walks again"
    (let* ((related-items-program "sh")
           (related-items-script (related-tests--script "sleep 30"))
           (buffer (generate-new-buffer "*related-test*")))
      (unwind-protect
          (with-current-buffer buffer
            (related-items-mode)
            (related-items--start "SAC-1")
            (let ((first (get-buffer-process buffer)))
              (related-items-rerun)
              (expect (process-live-p first) :to-be nil)
              (expect (process-live-p (get-buffer-process buffer)) :to-be-truthy)
              (expect (plist-get related-items--state :seed-arg) :to-equal "SAC-1")
              ;; the stopped walk's end must not read as the new walk's failure
              (accept-process-output nil 0.2)
              (expect (plist-get related-items--state :phase) :to-be 'running)
              (expect (buffer-substring-no-properties (point-min) (point-max))
                      :to-equal "Related to SAC-1\n\nWalking...\n")))
        (kill-buffer buffer))))

  (it "stops the walk when q kills the buffer"
    (let* ((related-items-program "sh")
           (related-items-script (related-tests--script "sleep 30"))
           (buffer (get-buffer-create "*related-test-quit*")))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (related-items-mode)
            (related-items--start "SAC-1")
            (let ((process (get-buffer-process buffer)))
              (related-items-quit)
              (expect (buffer-live-p buffer) :to-be nil)
              (accept-process-output-until (lambda () (not (process-live-p process))) 5)
              (expect (process-live-p process) :to-be nil)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(describe "find-related-items"
  (it "walks in a buffer named after the seed, without its scheme or query"
    (expect (related-items--buffer-name "https://q.slack.com/archives/C1/p17?thread_ts=1.2")
            :to-equal "*related: q.slack.com/archives/C1/p17*")
    (expect (related-items--buffer-name "https://github.com/o/r/pull/3#issuecomment-9")
            :to-equal "*related: github.com/o/r/pull/3*")
    (expect (related-items--buffer-name "SAC-1") :to-equal "*related: SAC-1*")
    (expect (related-items--buffer-name "singer-io/tap-workday-raas#40")
            :to-equal "*related: singer-io/tap-workday-raas#40*"))

  (it "keeps a seed that is no URL whole, and drops a URL's scheme, query and fragment"
    (tc/checking "buffer name" 100
        [repo (gen/elements '("o/r" "singer-io/tap-workday-raas"))
         n (gen/choose 1 99999)
         scheme (gen/elements '("https://" "http://"))
         tail (gen/elements '("" "?thread_ts=1.2" "#issuecomment-9" "?a=b#c"))]
      (let ((short (format "%s#%d" repo n))
            (path (format "github.com/%s/pull/%d" repo n)))
        (expect (related-items--buffer-name short) :to-equal (concat "*related: " short "*"))
        (expect (related-items--buffer-name (concat scheme path tail))
                :to-equal (concat "*related: " path "*")))))

  (it "starts no walk from a URL that no walk reads"
    (expect (find-related-items "https://example.com/a") :to-throw 'user-error)
    (expect (get-buffer "*related: example.com/a*") :to-be nil))

  (it "walks from the key of a Jira browse URL, in the key's buffer"
    (let (seeds)
      (cl-letf (((symbol-function 'related-items--start) (lambda (seed) (push seed seeds))))
        (unwind-protect
            (progn
              (find-related-items "https://qlik-dev.atlassian.net/browse/SAC-5?x=1")
              (expect seeds :to-equal '("SAC-5"))
              (expect (get-buffer "*related: SAC-5*") :to-be-truthy))
          (when-let* ((buffer (get-buffer "*related: SAC-5*")))
            (kill-buffer buffer))))))

  (it "shows the walk in its own buffer, and walks there again when asked again"
    (let ((related-items-program "sh")
          (related-items-script
           (related-tests--script "printf '%s\\n' '{\"event\":\"done\",\"checked\":0,\"kept\":0,\"ms\":5}'")))
      (unwind-protect
          (progn
            (find-related-items "SAC-1")
            (let ((buffer (get-buffer "*related: SAC-1*")))
              (expect (window-buffer (selected-window)) :to-be buffer)
              (expect (buffer-local-value 'major-mode buffer) :to-be 'related-items-mode)
              (accept-process-output-until
               (lambda () (eq 'done (plist-get (buffer-local-value 'related-items--state buffer) :phase))))
              (with-current-buffer buffer (setq-local related-tests--marker t))
              (find-related-items "SAC-1")
              (expect (buffer-local-value 'related-tests--marker buffer) :to-be t)
              (expect (plist-get (buffer-local-value 'related-items--state buffer) :phase) :to-be 'running)))
        (when-let* ((buffer (get-buffer "*related: SAC-1*")))
          (kill-buffer buffer))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

;;; tests/search/related-tests.el ends here

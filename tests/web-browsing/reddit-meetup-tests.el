;;; tests/web-browsing/reddit-meetup-tests.el --- web-browsing/autoload/reddit-meetup.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'calendar)
(require 'test-check)
(require 'spec-test)

(load-module-file "modules/web-browsing/autoload/reddit-meetup.el")

;; POSIX rules, so no tzdata lookup: noon UTC is the next day at +14, and
;; Chicago keeps daylight saving, which a DST flag of 0 would ignore.
(defconst reddit-meetup-tests--far-east "<+14>-14")
(defconst reddit-meetup-tests--chicago "CST6CDT,M3.2.0,M11.1.0")

(defmacro reddit-meetup-tests--in-zone (zone &rest body)
  "Run BODY with the local time zone set to ZONE."
  (declare (indent 1))
  `(let ((saved (getenv "TZ")))
     (unwind-protect
         (progn (set-time-zone-rule ,zone) ,@body)
       (set-time-zone-rule saved))))

(defun reddit-meetup-tests--gregorian (time)
  "Local date of TIME as calendar.el's (MONTH DAY YEAR)."
  (let ((parts (decode-time time)))
    (list (nth 4 parts) (nth 3 parts) (nth 5 parts))))

(defun reddit-meetup-tests--first-thursday-p (date)
  "Whether calendar.el's DATE is the first Thursday of its month."
  (and (= 4 (calendar-day-of-week date)) (<= (cadr date) 7)))

(defun reddit-meetup-tests--noon (date)
  "Noon of calendar.el's DATE."
  (pcase-let ((`(,month ,day ,year) date))
    (encode-time (list 0 0 12 day month year nil -1 nil))))

(defconst reddit-meetup-tests--day-zero
  (calendar-absolute-from-gregorian '(1 1 2000))
  "Absolute day the generated dates count from.")

(defconst reddit-meetup-tests--prose-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/one-of [gen/string-alphanumeric
                                   (gen/elements '(" " "\n" ". " "\n\n"))])))
  "Text with words, sentences and blank lines, and no reminder sentence.")

(defconst reddit-meetup-tests--body-lines-gen
  (gen/list (gen/elements '("Prose one.\n" "Prose two, https://x.example/\n" "\n"
                            "---\n" "----\n" "--- \n"
                            "[Notes + video](https://www.reddit.com/r/emacs/comments/a/b/c/).\n"
                            "[Notes and Video](https://www.reddit.com/r/emacs/comments/d/)\n")))
  "Announcement body lines: prose, rules and notes links.")

(defun reddit-meetup-tests--time (year month day)
  "Noon of YEAR-MONTH-DAY, the hour the date math normalises to."
  (encode-time (list 0 0 12 day month year nil -1 nil)))

(defun reddit-meetup-tests--posted (year month day)
  "The created_utc of a post that went up at noon of YEAR-MONTH-DAY."
  (float-time (reddit-meetup-tests--time year month day)))

(defun reddit-meetup-tests--ht (&rest pairs)
  "Hash table of PAIRS, the shape reddit JSON parses into."
  (let ((table (make-hash-table :test 'equal)))
    (while pairs
      (puthash (pop pairs) (pop pairs) table))
    table))

(defun reddit-meetup-tests--post-data (&rest pairs)
  "Post of PAIRS, as it sits under a listing child's data key."
  (apply #'reddit-meetup-tests--ht pairs))

(defun reddit-meetup-tests--listing (&rest posts)
  "Submitted listing wrapping POSTS, each a plain list of key/value pairs."
  (reddit-meetup-tests--ht
   "data" (reddit-meetup-tests--ht
           "children"
           (vconcat (mapcar (lambda (post)
                              (reddit-meetup-tests--ht
                               "data" (apply #'reddit-meetup-tests--post-data post)))
                            posts)))))

;; reddit's answers as reddigg parses them: hash tables, null and false as nil
(s/def :reddit.post/id stringp)
(s/def :reddit.post/subreddit stringp)
(s/def :reddit.post/created_utc numberp)
(s/def :reddit.post/selftext stringp)
(s/def :reddit.post/title stringp)
(s/def :reddit.post/url stringp)
(s/def :reddit.post/link_flair_template_id (s/nilable stringp))
(s/def :reddit.post/link_flair_text (s/nilable stringp))
(s/def :reddit/post
  (s/keys :req-un [:reddit.post/id :reddit.post/subreddit :reddit.post/created_utc
                   :reddit.post/selftext :reddit.post/url]
          :opt-un [:reddit.post/title :reddit.post/link_flair_template_id
                   :reddit.post/link_flair_text]))
(s/def :reddit.child/data :reddit/post)
(s/def :reddit/child (s/keys :req-un [:reddit.child/data]))
(s/def :reddit.listing-data/children (s/coll-of :reddit/child :kind vectorp))
(s/def :reddit.listing/data (s/keys :req-un [:reddit.listing-data/children]))
(s/def :reddit/listing (s/keys :req-un [:reddit.listing/data]))

(s/def :reddit.account/name stringp)
(s/def :reddit.account/modhash stringp)
(s/def :reddit.me/data (s/keys :req-un [:reddit.account/name :reddit.account/modhash]))
(s/def :reddit/me (s/keys :req-un [:reddit.me/data]))

(s/def :reddit.submit/errors
  (s/coll-of (s/coll-of stringp :kind vectorp :min-count 2) :kind vectorp))
(s/def :reddit.submit/url stringp)
(s/def :reddit.submit/data (s/keys :req-un [:reddit.submit/url]))
(s/def :reddit.submit/json (s/keys :req-un [:reddit.submit/errors] :opt-un [:reddit.submit/data]))
(s/def :reddit/submit-response (s/keys :req-un [:reddit.submit/json]))

;; what a draft remembers of the announcement it came from
(s/def :reddit-meetup.source/subreddit stringp)
(s/def :reddit-meetup.source/flair-id (s/nilable stringp))
(s/def :reddit-meetup.source/flair-text (s/nilable stringp))
(s/def :reddit-meetup.source/previous (s/nilable stringp))
(s/def :reddit-meetup.source/announced (s/nilable stringp))
(s/def :reddit-meetup.source/meeting
  (lambda (%) (and (or (integerp %) (consp %)) (ignore-errors (time-convert % 'integer)) t)))
(s/def :reddit-meetup/source
  (s/keys :req-un [:reddit-meetup.source/subreddit]
          :opt-un [:reddit-meetup.source/flair-id :reddit-meetup.source/flair-text
                   :reddit-meetup.source/previous :reddit-meetup.source/announced
                   :reddit-meetup.source/meeting]))

(s/def :reddit-meetup.params/title stringp)
(s/def :reddit-meetup.params/body stringp)
(s/def :reddit-meetup.params/modhash stringp)
(s/def :reddit-meetup.params/source
  (s/keys :req-un [:reddit-meetup.source/subreddit]
          :opt-un [:reddit-meetup.source/flair-id :reddit-meetup.source/flair-text]))
(s/def :reddit-meetup/form-params
  (lambda (%) (and (listp %)
                   (seq-every-p (lambda (pair) (and (consp pair) (stringp (car pair))
                                                    (stringp (cdr pair))))
                                %))))

(s/fdef reddit-meetup--submit-params
  :args (s/cat :title :reddit-meetup.params/title
               :body :reddit-meetup.params/body
               :modhash :reddit-meetup.params/modhash
               :source :reddit-meetup.params/source)
  :ret :reddit-meetup/form-params
  :fn (lambda (%)
        (let* ((args (plist-get % :args))
               (params (plist-get % :ret))
               (flair (plist-get (plist-get args :source) :flair-id))
               (value (lambda (key) (cdr (assoc key params)))))
          (and (equal (funcall value "title") (plist-get args :title))
               (equal (funcall value "text") (plist-get args :body))
               (equal (funcall value "uh") (plist-get args :modhash))
               (equal (funcall value "sr")
                      (plist-get (plist-get args :source) :subreddit))
               (equal (funcall value "kind") "self")
               (equal (funcall value "flair_id") flair)
               (eq (null flair) (null (assoc "flair_text" params)))))))

;; Trimmed from a real api.reddit.com answer: a link post, then announcements.
(defconst reddit-meetup-tests--recorded-listing-json
  "{\"kind\": \"Listing\", \"data\": {\"after\": null, \"children\": [
 {\"kind\": \"t3\", \"data\": {\"id\": \"1uzzzzz\", \"subreddit\": \"emacs\",
  \"title\": \"Tiny package, may come handy\", \"selftext\": \"\",
  \"created_utc\": 1785000000.0, \"is_self\": false,
  \"link_flair_template_id\": null, \"link_flair_text\": null,
  \"url\": \"https://github.com/someone/tiny\"}},
 {\"kind\": \"t3\", \"data\": {\"id\": \"1ukwx8l\", \"subreddit\": \"emacs\",
  \"title\": \"Emacs ATX meetup tomorrow, July 2nd\",
  \"selftext\": \"This time is on July 2nd.\\n\\nhttps://www.meetup.com/emacsatx/events/\",
  \"created_utc\": 1782900000.0, \"is_self\": true,
  \"link_flair_template_id\": \"e6cc\", \"link_flair_text\": \"Announcement\",
  \"url\": \"https://www.reddit.com/r/emacs/comments/1ukwx8l/emacs_atx_meetup_tomorrow_july_2nd/\"}}]}}"
  "Two posts of a submitted listing, as JSON.")

(defun reddit-meetup-tests--recorded-listing ()
  "The recorded listing, parsed the way reddigg parses it."
  (json-parse-string reddit-meetup-tests--recorded-listing-json
                     :null-object nil :false-object nil))

(describe "reddit JSON specs"
  (it "accept the recorded listing"
    (expect (reddit-meetup-tests--recorded-listing) :to-conform-to :reddit/listing))

  (it "accept the listings the specs below build"
    (expect (reddit-meetup-tests--listing
             `("id" "a" "subreddit" "emacs" "created_utc" 1.0 "selftext" "" "url" "u"))
            :to-conform-to :reddit/listing)
    (expect (reddit-meetup-tests--listing) :to-conform-to :reddit/listing))

  (it "reject a post without its body"
    (expect (reddit-meetup-tests--post-data "id" "a" "subreddit" "emacs"
                                            "created_utc" 1.0 "url" "u")
            :not :to-conform-to :reddit/post))

  (it "accept the account and the submit answers the submit specs stub"
    (expect (reddit-meetup-tests--ht "data" (reddit-meetup-tests--ht "name" "someone"
                                                                     "modhash" "mh"))
            :to-conform-to :reddit/me)
    (expect (reddit-meetup-tests--ht
             "json" (reddit-meetup-tests--ht
                     "errors" []
                     "data" (reddit-meetup-tests--ht "url" "https://reddit/new")))
            :to-conform-to :reddit/submit-response)
    (expect (reddit-meetup-tests--ht
             "json" (reddit-meetup-tests--ht
                     "errors" (vector ["RATELIMIT" "you are doing that too much" "ratelimit"])))
            :to-conform-to :reddit/submit-response))

  (it "lead the recorded listing to its newest announcement"
    (expect (gethash "id" (reddit-meetup--find-announcement
                           (reddit-meetup-tests--recorded-listing)))
            :to-equal "1ukwx8l")))

;; Verbatim bodies of two real announcements: the July one carries a notes
;; link fenced by its own rule, the May one a notes link without it.
(defconst reddit-meetup-tests--july-body
  "This is a monthly reminder. Every first Thursday of the month we meet without a specific agenda to blabber about Emacs stuff and anyone is welcome to join. This time is on July 2nd.

*I understand that it's not the most convenient time for many (6 PM CST - UTC−6; 01:00 CET; 4PM PST), please don't sacrifice your sleep.*

https://www.meetup.com/emacsatx/events/

**DM me if you'd like to join without going through meetup.com curse and I'll send you a direct link to the meeting.**

---

[Notes + video](https://www.reddit.com/r/emacs/comments/1ukwx8l/emacs_atx_meetup_tomorrow_july_2nd/ov8nv8b/).

----
Previous meetings and notes:

https://www.reddit.com/r/emacs/comments/1tvcwd8/emacs_monthly_thursday_meetup/

https://www.reddit.com/r/emacs/comments/1t4mpn3/emacs_atx_meetup_this_thursday/")

(defconst reddit-meetup-tests--may-body
  "Just a monthly reminder. This time is on May 7.

https://www.meetup.com/emacsatx/events/314341747/

----

[Notes and Video](https://www.reddit.com/r/emacs/comments/1t4mpn3/emacs_atx_meetup_this_thursday/okkd3ez/)

Previous meeting notes:

https://www.reddit.com/r/emacs/comments/1sa0jmd/emacs_atx_meetup_tomorrow_thursday/")

(describe "reddit-meetup--first-thursday"
  (it "matches every meeting of the 2026 season"
    (expect (mapcar (lambda (month) (reddit-meetup--first-thursday 2026 month))
                    (number-sequence 1 12))
            :to-equal '(1 5 5 2 7 4 2 6 3 1 5 3)))

  (it "carries into the next year"
    (expect (reddit-meetup--first-thursday 2027 1) :to-equal 7))

  (it "lands on the first Thursday by the calendar, whatever the month"
    (tc/checking "first thursday" (:num-tests 100)
        [year (gen/choose 1971 2099) month (gen/choose 1 12)]
      (expect (reddit-meetup-tests--first-thursday-p
               (list month (reddit-meetup--first-thursday year month) year))
              :to-be-truthy)))

  (it "reads the weekday in local time where noon UTC is the next day"
    (reddit-meetup-tests--in-zone reddit-meetup-tests--far-east
      (expect (mapcar (lambda (month) (reddit-meetup--first-thursday 2026 month))
                      (number-sequence 1 12))
              :to-equal '(1 5 5 2 7 4 2 6 3 1 5 3)))))

(describe "reddit-meetup--next-meeting"
  (it "keeps this month's meeting while it is still ahead"
    (expect (format-time-string
             "%Y-%m-%d"
             (reddit-meetup--next-meeting (reddit-meetup-tests--time 2026 8 4)))
            :to-equal "2026-08-06"))

  (it "keeps the meeting on the day itself"
    (expect (format-time-string
             "%Y-%m-%d"
             (reddit-meetup--next-meeting (reddit-meetup-tests--time 2026 8 6)))
            :to-equal "2026-08-06"))

  (it "moves on once the meeting has passed"
    (expect (format-time-string
             "%Y-%m-%d"
             (reddit-meetup--next-meeting (reddit-meetup-tests--time 2026 8 7)))
            :to-equal "2026-09-03"))

  (it "rolls over into the next year"
    (expect (format-time-string
             "%Y-%m-%d"
             (reddit-meetup--next-meeting (reddit-meetup-tests--time 2026 12 4)))
            :to-equal "2027-01-07"))

  (it "moves from November into December of the same year"
    (expect (format-time-string
             "%Y-%m-%d"
             (reddit-meetup--next-meeting (reddit-meetup-tests--time 2026 11 10)))
            :to-equal "2026-12-03"))

  (it "is the first first-Thursday on or after the day, at local noon"
    (reddit-meetup-tests--in-zone reddit-meetup-tests--chicago
      (tc/checking "next meeting" (:num-tests 100)
          [offset (gen/choose 0 30000) hour (gen/choose 0 23)]
        (let* ((today (+ reddit-meetup-tests--day-zero offset))
               (date (calendar-gregorian-from-absolute today))
               (now (encode-time (list 0 30 hour (cadr date) (car date) (nth 2 date)
                                       nil -1 nil)))
               (meeting (reddit-meetup--next-meeting now))
               (target (calendar-absolute-from-gregorian
                        (reddit-meetup-tests--gregorian meeting))))
          (expect (format-time-string "%T" meeting) :to-equal "12:00:00")
          (expect (<= today target) :to-be-truthy)
          (expect (reddit-meetup-tests--first-thursday-p
                   (calendar-gregorian-from-absolute target))
                  :to-be-truthy)
          (expect (seq-find (lambda (day)
                              (reddit-meetup-tests--first-thursday-p
                               (calendar-gregorian-from-absolute day)))
                            (number-sequence today (1- target)))
                  :to-be nil))))))

(describe "reddit-meetup--ordinal"
  (it "suffixes by the last digit"
    (expect (mapcar #'reddit-meetup--ordinal '(1 2 3 4 6 21 22 23))
            :to-equal '("1st" "2nd" "3rd" "4th" "6th" "21st" "22nd" "23rd")))

  (it "keeps the teens on th"
    (expect (mapcar #'reddit-meetup--ordinal '(11 12 13))
            :to-equal '("11th" "12th" "13th")))

  (it "keeps the teens of the next hundred on th"
    (expect (mapcar #'reddit-meetup--ordinal '(101 111 112 113))
            :to-equal '("101st" "111th" "112th" "113th"))))

(describe "reddit-meetup--month-day"
  (it "gives back the month and day a local time was made of"
    (tc/checking "month-day round trip" (:num-tests 100)
        [year (gen/choose 1971 2099) month (gen/choose 1 12)
         day (gen/choose 1 28) hour (gen/choose 0 23)]
      (expect (reddit-meetup--month-day
               (encode-time (list 0 0 hour day month year nil -1 nil)))
              :to-equal (cons month day)))))

(describe "reddit-meetup--title"
  (let ((meeting (reddit-meetup-tests--time 2026 8 6)))
    (it "says today on the day"
      (expect (reddit-meetup--title meeting (reddit-meetup-tests--time 2026 8 6))
              :to-equal "Emacs Central meetup today, in a few hours"))

    (it "says tomorrow on the eve"
      (expect (reddit-meetup--title meeting (reddit-meetup-tests--time 2026 8 5))
              :to-equal "Emacs Central meetup tomorrow, August 6th"))

    (it "says this Thursday within the week"
      (expect (reddit-meetup--title meeting (reddit-meetup-tests--time 2026 8 4))
              :to-equal "Emacs Central meetup this Thursday, August 6th"))

    (it "says this Thursday six days out, and names the date a week out"
      (expect (reddit-meetup--title meeting (reddit-meetup-tests--time 2026 7 31))
              :to-equal "Emacs Central meetup this Thursday, August 6th")
      (expect (reddit-meetup--title meeting (reddit-meetup-tests--time 2026 7 30))
              :to-equal "Emacs Central meetup on August 6th"))

    (it "names the date when it is further out"
      (expect (reddit-meetup--title meeting (reddit-meetup-tests--time 2026 7 25))
              :to-equal "Emacs Central meetup on August 6th"))))

(describe "reddit-meetup--meeting-day"
  (it "takes the day the post states, in the year it went up"
    (expect (format-time-string
             "%Y-%m-%d"
             (reddit-meetup--meeting-day
              (reddit-meetup-tests--post-data
               "created_utc" (reddit-meetup-tests--posted 2026 7 1)
               "selftext" "This time is on July 2nd.")))
            :to-equal "2026-07-02"))

  (it "puts a January meeting announced in December into the next year"
    (expect (format-time-string
             "%Y-%m-%d"
             (reddit-meetup--meeting-day
              (reddit-meetup-tests--post-data
               "created_utc" (reddit-meetup-tests--posted 2026 12 30)
               "selftext" "This time is on January 7th.")))
            :to-equal "2027-01-07"))

  ;; the earliest announcement is a link post, with no body at all
  (it "takes the meeting due when the post went up, if it states no date"
    (expect (format-time-string
             "%Y-%m-%d"
             (reddit-meetup--meeting-day
              (reddit-meetup-tests--post-data
               "created_utc" (reddit-meetup-tests--posted 2026 2 5)
               "selftext" "")))
            :to-equal "2026-02-05"))

  (it "takes a stated day that is not the first Thursday"
    (expect (format-time-string
             "%Y-%m-%d"
             (reddit-meetup--meeting-day
              (reddit-meetup-tests--post-data
               "created_utc" (reddit-meetup-tests--posted 2026 7 1)
               "selftext" "This time is on July 9th.")))
            :to-equal "2026-07-09"))

  (it "is local noon of the day the post states, up to 40 days ahead"
    (reddit-meetup-tests--in-zone reddit-meetup-tests--chicago
      (tc/checking "meeting day" (:num-tests 100)
          [offset (gen/choose 0 20000) gap (gen/choose 0 40) hour (gen/choose 0 23)
           abbreviate gen/boolean suffix (gen/elements '("" "th" "st"))]
        (let* ((posted (calendar-gregorian-from-absolute
                        (+ reddit-meetup-tests--day-zero offset)))
               (meeting (calendar-gregorian-from-absolute
                         (+ reddit-meetup-tests--day-zero offset gap)))
               (name (calendar-month-name (car meeting)))
               (body (format "Reminder.\nThis time is on %s %d%s.\n"
                             (if abbreviate (substring name 0 3) name)
                             (cadr meeting) suffix))
               (created (float-time
                         (encode-time (list 0 0 hour (cadr posted) (car posted)
                                            (nth 2 posted) nil -1 nil))))
               (day (reddit-meetup--meeting-day
                     (reddit-meetup-tests--post-data "created_utc" created
                                                     "selftext" body))))
          (expect (reddit-meetup-tests--gregorian day) :to-equal meeting)
          (expect (format-time-string "%T" day) :to-equal "12:00:00"))))))

(describe "reddit-meetup--set-date"
  (it "rewrites the ordinal phrasing"
    (expect (reddit-meetup--set-date "This time is on July 2nd. Bring tea."
                                     "August 6th")
            :to-equal "This time is on August 6th. Bring tea."))

  (it "rewrites the bare phrasing"
    (expect (reddit-meetup--set-date "This time is on May 7." "August 6th")
            :to-equal "This time is on August 6th."))

  (it "leaves a body without the sentence alone"
    (expect (reddit-meetup--set-date "No date here." "August 6th")
            :to-equal "No date here."))

  (it "writes a date that reddit-meetup--stated-date reads back"
    (tc/checking "set-date round trip" (:num-tests 100)
        [month (gen/choose 1 12) day (gen/choose 1 28)
         old (gen/elements '("July 2nd" "May 7" "Aug 6" "December 31st"))
         before reddit-meetup-tests--prose-gen after reddit-meetup-tests--prose-gen]
      (let ((meeting (encode-time (list 0 0 12 day month 2026 nil -1 nil)))
            (body (concat before "This time is on " old "." after)))
        (expect (reddit-meetup--stated-date
                 (reddit-meetup--set-date body (reddit-meetup--date-string meeting)))
                :to-equal (cons month day))))))

(describe "reddit-meetup--strip-notes-link"
  (it "drops the link and the rule that fenced it"
    (let ((body (reddit-meetup--strip-notes-link reddit-meetup-tests--july-body)))
      (expect body :not :to-match "\\[Notes \\+ video\\]")
      (expect body :not :to-match "ov8nv8b")
      ;; the two adjacent rules collapse into the one the list still needs
      (expect body :not :to-match "^---[ \t]*\n+----")
      (expect body :to-match "^----\nPrevious meetings and notes:")))

  (it "keeps a rule that still separates sections"
    (let ((body (reddit-meetup--strip-notes-link reddit-meetup-tests--may-body)))
      (expect body :not :to-match "Notes and Video")
      (expect body :to-match "----\n\nPrevious meeting notes:")))

  (it "leaves a body with no notes link alone"
    (expect (reddit-meetup--strip-notes-link "Plain body.\n")
            :to-equal "Plain body.\n"))

  (it "collapses three rules in a row into one"
    (expect (reddit-meetup--strip-notes-link "---\n---\n---\n")
            :to-equal "---\n"))

  (it "collapses the rules left by two fenced notes links into one"
    (expect (reddit-meetup--strip-notes-link
             (concat "Intro.\n---\n[Notes A](https://a/)\n---\n"
                     "[Notes B](https://b/)\n----\nPrevious meetings:\n"))
            :to-equal "Intro.\n----\nPrevious meetings:\n"))

  (it "leaves no notes link, no doubled rule, no run of blank lines, and every prose line"
    (tc/checking "strip-notes-link" (:num-tests 100)
        [lines reddit-meetup-tests--body-lines-gen]
      (let* ((body (apply #'concat lines))
             (text (reddit-meetup--strip-notes-link body))
             (prose (lambda (s) (seq-filter (lambda (line) (string-prefix-p "Prose" line))
                                            (split-string s "\n")))))
        (expect text :not :to-match "^\\[Notes")
        (expect text :not :to-match "\n\n\n")
        (expect text :not :to-match "^-\\{3,\\}[ \t]*\n+-\\{3,\\}")
        (expect (funcall prose text) :to-equal (funcall prose body))))))

(describe "reddit-meetup--add-previous"
  (it "puts the url at the head of the list"
    (expect (reddit-meetup--add-previous
             "Previous meetings and notes:\n\nhttps://old/one\n"
             "https://new/two")
            :to-equal
            "Previous meetings and notes:\n\nhttps://new/two\n\nhttps://old/one\n"))

  (it "does not list the same url twice"
    (let ((body "Previous meetings and notes:\n\nhttps://new/two\n"))
      (expect (reddit-meetup--add-previous body "https://new/two")
              :to-equal body)))

  (it "starts a list when the body has none"
    (expect (reddit-meetup--add-previous "Body.\n" "https://new/two")
            :to-equal
            "Body.\n\n----\nPrevious meetings and notes:\n\nhttps://new/two\n"))

  (it "lists the url once, first under the heading, and keeps the rest of the body"
    (tc/checking "add-previous" (:num-tests 100)
        [ids (gen/list-distinct (gen/not-empty gen/string-alphanumeric))
         listed gen/boolean head gen/string-alphanumeric]
      (let* ((urls (mapcar (lambda (id) (format "https://www.reddit.com/r/emacs/comments/%s/x/" id))
                           ids))
             (url (or (car urls) "https://www.reddit.com/r/emacs/comments/new/x/"))
             (older (cdr urls))
             (body (concat head ".\n"
                           (when listed
                             (concat "\n----\nPrevious meetings and notes:\n"
                                     (mapconcat (lambda (u) (concat "\n" u "\n")) older "")))))
             (added (reddit-meetup--add-previous body url)))
        (expect (length (split-string added (regexp-quote url))) :to-equal 2)
        (expect (reddit-meetup--add-previous added url) :to-equal added)
        (expect (string-prefix-p (concat head ".\n") added) :to-be-truthy)
        (expect (cadr (split-string (substring added (string-match "^Previous" added))
                                    "\n" t))
                :to-equal url)
        (when listed
          (dolist (u older)
            (expect added :to-match (regexp-quote u))))))))

(describe "reddit-meetup--post-id"
  (it "reads the id off a post url"
    (expect (reddit-meetup--post-id
             "https://www.reddit.com/r/emacs/comments/1ukwx8l/emacs_atx_meetup_tomorrow_july_2nd/")
            :to-equal "1ukwx8l"))

  (it "returns nil for a url that is not a post"
    (expect (reddit-meetup--post-id "https://www.meetup.com/emacsatx/events/")
            :to-be nil)))

(describe "reddit-meetup--date-previous"
  (let ((listing (reddit-meetup-tests--listing
                  `("id" "aaa111" "created_utc" ,(reddit-meetup-tests--posted 2026 10 1)
                    "selftext" "This time is on October 1st.")
                  `("id" "bbb222" "created_utc" ,(reddit-meetup-tests--posted 2026 2 5)
                    "selftext" ""))))
    (it "names each listed link by the meeting its post announced"
      (expect (reddit-meetup--date-previous
               (concat "https://www.meetup.com/emacsatx/events/\n\n"
                       "----\nPrevious meetings and notes:\n\n"
                       "https://www.reddit.com/r/emacs/comments/aaa111/x/\n\n"
                       "https://www.reddit.com/r/emacs/comments/bbb222/y/\n")
               listing)
              :to-equal
              (concat "https://www.meetup.com/emacsatx/events/\n\n"
                      "----\nPrevious meetings and notes:\n\n"
                      "[October 1, 2026](https://www.reddit.com/r/emacs/comments/aaa111/x/)\n\n"
                      "[February 5, 2026](https://www.reddit.com/r/emacs/comments/bbb222/y/)\n")))

    (it "leaves a link alone when the listing lacks its post"
      (let ((body "Previous meetings:\n\nhttps://www.reddit.com/r/emacs/comments/zzz999/z/\n"))
        (expect (reddit-meetup--date-previous body listing) :to-equal body)))

    (it "leaves an already named link alone"
      (let ((body "Previous meetings:\n\n[Oct 1](https://www.reddit.com/r/emacs/comments/aaa111/x/)\n"))
        (expect (reddit-meetup--date-previous body listing) :to-equal body)))

    (it "leaves a body without the list alone"
      (let ((body "Body.\n\nhttps://www.reddit.com/r/emacs/comments/aaa111/x/\n"))
        (expect (reddit-meetup--date-previous body listing) :to-equal body)))

    ;; reddit's markdown escapes the underscores of a slug
    (it "keeps the backslashes of an escaped slug"
      (expect (reddit-meetup--date-previous
               "Previous meetings:\n\nhttps://www.reddit.com/r/emacs/comments/aaa111/emacs\\_atx/\n"
               listing)
              :to-equal
              "Previous meetings:\n\n[October 1, 2026](https://www.reddit.com/r/emacs/comments/aaa111/emacs\\_atx/)\n")))

  (it "keeps the case of the date when the link is in capitals"
    (let ((case-fold-search t))
      (expect (reddit-meetup--date-previous
               "Previous meetings:\n\nHTTPS://WWW.REDDIT.COM/R/EMACS/COMMENTS/AAA111/X/\n"
               (reddit-meetup-tests--listing
                `("id" "AAA111" "created_utc" ,(reddit-meetup-tests--posted 2026 10 1)
                  "selftext" "This time is on October 1st.")))
              :to-equal
              "Previous meetings:\n\n[October 1, 2026](HTTPS://WWW.REDDIT.COM/R/EMACS/COMMENTS/AAA111/X/)\n")))

  (it "names exactly the listed links, and unnaming them gives the body back"
    (tc/checking "date-previous round trip" (:num-tests 60)
        [posts (gen/list (gen/tuple (gen/choose 0 3000) gen/boolean
                                    (gen/elements '("x" "emacs\\_atx" "a\\_b\\_c"))))]
      (let* ((entries (seq-map-indexed
                       (lambda (post i)
                         (pcase-let ((`[,offset ,listed ,slug] post))
                           (list (format "id%d" i) offset listed
                                 (format "https://www.reddit.com/r/emacs/comments/id%d/%s/" i slug))))
                       posts))
             (listing (apply #'reddit-meetup-tests--listing
                             (seq-keep (pcase-lambda (`(,id ,offset ,listed ,_))
                                         (when listed
                                           (list "id" id "selftext" ""
                                                 "created_utc"
                                                 (float-time
                                                  (reddit-meetup-tests--noon
                                                   (calendar-gregorian-from-absolute
                                                    (+ reddit-meetup-tests--day-zero offset)))))))
                                       entries)))
             (body (concat "Head.\n\n----\nPrevious meetings and notes:\n\n"
                           (mapconcat #'cadddr entries "\n\n") "\n"))
             (named (reddit-meetup--date-previous body listing)))
        (expect (replace-regexp-in-string "^\\[[^]\n]*\\](\\([^)\n]*\\))$" "\\1" named)
                :to-equal body)
        (expect (cl-count-if (lambda (line)
                               (string-match-p "^\\[[A-Z][a-z]+ [0-9]+, [0-9]\\{4\\}\\](" line))
                             (split-string named "\n"))
                :to-equal (seq-count #'caddr entries))))))

(describe "reddit-meetup--compose-body"
  (let ((body (reddit-meetup--compose-body
               reddit-meetup-tests--july-body
               "August 6th"
               "https://www.reddit.com/r/emacs/comments/1ukwx8l/emacs_atx_meetup_tomorrow_july_2nd/"
               (reddit-meetup-tests--listing
                `("id" "1ukwx8l" "created_utc" ,(reddit-meetup-tests--posted 2026 7 1)
                  "selftext" ,reddit-meetup-tests--july-body)
                `("id" "1tvcwd8" "created_utc" ,(reddit-meetup-tests--posted 2026 6 2)
                  "selftext" "This time is on June 4.")
                `("id" "1t4mpn3" "created_utc" ,(reddit-meetup-tests--posted 2026 5 5)
                  "selftext" ,reddit-meetup-tests--may-body)))))
    (it "announces the new date"
      (expect body :to-match "This time is on August 6th\\."))

    (it "carries the boilerplate over untouched"
      (expect body :to-match "^https://www\\.meetup\\.com/emacsatx/events/$")
      (expect body :to-match "DM me if you'd like to join"))

    (it "names every previous meeting by its day, the last one first"
      (expect (substring body (string-match "^Previous" body))
              :to-equal
              (concat "Previous meetings and notes:\n\n"
                      "[July 2, 2026](https://www.reddit.com/r/emacs/comments/1ukwx8l/emacs_atx_meetup_tomorrow_july_2nd/)\n\n"
                      "[June 4, 2026](https://www.reddit.com/r/emacs/comments/1tvcwd8/emacs_monthly_thursday_meetup/)\n\n"
                      "[May 7, 2026](https://www.reddit.com/r/emacs/comments/1t4mpn3/emacs_atx_meetup_this_thursday/)")))

    (it "drops the notes link of the meeting that already happened"
      (expect body :not :to-match "Notes \\+ video"))))

(describe "reddit-meetup--stated-date"
  (it "reads the ordinal phrasing"
    (expect (reddit-meetup--stated-date "This time is on July 2nd. See you.")
            :to-equal '(7 . 2)))

  (it "reads the bare phrasing"
    (expect (reddit-meetup--stated-date "This time is on May 7.")
            :to-equal '(5 . 7)))

  (it "reads an abbreviated month"
    (expect (reddit-meetup--stated-date "This time is on Aug 6.")
            :to-equal '(8 . 6)))

  (it "returns nil without the sentence"
    (expect (reddit-meetup--stated-date "We meet every first Thursday.")
            :to-be nil))

  (it "returns nil on a month it cannot resolve"
    (expect (reddit-meetup--stated-date "This time is on Smarch 4.")
            :to-be nil)))

(describe "reddit-meetup--announcement-p"
  (it "takes a body carrying the meetup link"
    (expect (reddit-meetup--announcement-p
             (reddit-meetup-tests--post-data
              "subreddit" "emacs"
              "title" "Anything at all"
              "selftext" "https://www.meetup.com/emacsatx/events/"))
            :to-be t))

  (it "takes a body that only names the date"
    (expect (reddit-meetup--announcement-p
             (reddit-meetup-tests--post-data
              "subreddit" "emacs"
              "title" "Anything at all"
              "selftext" "This time is on August 6th."))
            :to-be t))

  (it "passes over an unrelated post"
    (expect (reddit-meetup--announcement-p
             (reddit-meetup-tests--post-data
              "subreddit" "emacs"
              "title" "Emacs meetup videos I liked"
              "selftext" "A list of talks."))
            :to-be nil))

  (it "takes the meetup link in any letter case"
    (expect (reddit-meetup--announcement-p
             (reddit-meetup-tests--post-data
              "subreddit" "emacs"
              "title" "Anything at all"
              "selftext" "https://www.Meetup.com/EmacsATX/events/"))
            :to-be t))

  (it "passes over a link post, which has no body"
    (expect (reddit-meetup--announcement-p
             (reddit-meetup-tests--post-data "subreddit" "emacs" "title" "A link"))
            :to-be nil))

  (it "passes over another subreddit"
    (expect (reddit-meetup--announcement-p
             (reddit-meetup-tests--post-data
              "subreddit" "clojure"
              "title" "Meetup"
              "selftext" "https://www.meetup.com/emacsatx/events/"))
            :to-be nil)))

(describe "reddit-meetup--find-announcement"
  (it "takes the newest announcement, whatever the newer posts are titled"
    (expect (gethash "id"
                     (reddit-meetup--find-announcement
                      (reddit-meetup-tests--listing
                       '("id" "package" "subreddit" "emacs"
                         "title" "Tiny package, may come handy"
                         "selftext" "Nothing to do with meetups.")
                       '("id" "wanted" "subreddit" "emacs"
                         "title" "Something completely different"
                         "selftext" "This time is on July 2nd.\nhttps://www.meetup.com/emacsatx/events/")
                       '("id" "older" "subreddit" "emacs"
                         "title" "Emacs ATX meetup"
                         "selftext" "This time is on June 4."))))
            :to-equal "wanted"))

  (it "returns nil when there is no announcement to work from"
    (expect (reddit-meetup--find-announcement
             (reddit-meetup-tests--listing
              '("subreddit" "emacs" "title" "Something else"
                "selftext" "A post about nothing.")))
            :to-be nil)))

(describe "reddit-meetup--announced-for"
  (it "finds the announcement already covering the date"
    (expect (gethash "id"
                     (reddit-meetup--announced-for
                      (reddit-meetup-tests--listing
                       '("id" "august" "subreddit" "emacs" "title" "Whatever"
                         "selftext" "This time is on August 6th.")
                       '("id" "july" "subreddit" "emacs" "title" "Whatever"
                         "selftext" "This time is on July 2nd."))
                      '(8 . 6)))
            :to-equal "august"))

  (it "clears the date when every announcement covers another one"
    (expect (reddit-meetup--announced-for
             (reddit-meetup-tests--listing
              '("id" "july" "subreddit" "emacs" "title" "Whatever"
                "selftext" "This time is on July 2nd.\nhttps://www.meetup.com/emacsatx/events/"))
             '(8 . 6))
            :to-be nil))

  (it "clears a date no announcement at all has been posted for"
    (expect (reddit-meetup--announced-for (reddit-meetup-tests--listing) '(8 . 6))
            :to-be nil))

  (it "refuses to vouch for a newest announcement whose date it cannot read"
    (expect (gethash "id"
                     (reddit-meetup--announced-for
                      (reddit-meetup-tests--listing
                       '("id" "unreadable" "subreddit" "emacs" "title" "Whatever"
                         "selftext" "We meet on Thursday, https://www.meetup.com/emacsatx/events/"))
                      '(8 . 6)))
            :to-equal "unreadable"))

  (it "still clears the date when only an older announcement is unreadable"
    (expect (reddit-meetup--announced-for
             (reddit-meetup-tests--listing
              '("id" "july" "subreddit" "emacs" "title" "Whatever"
                "selftext" "This time is on July 2nd.")
              '("id" "unreadable" "subreddit" "emacs" "title" "Whatever"
                "selftext" "We meet on Thursday, https://www.meetup.com/emacsatx/events/"))
             '(8 . 6))
            :to-be nil)))

(describe "reddit-meetup--split-draft"
  (it "takes the first line as the title and the rest as the body"
    (expect (reddit-meetup--split-draft "The title\n\nFirst line.\n\nLast line.\n")
            :to-equal '("The title" . "First line.\n\nLast line.")))

  (it "reports an empty title when the draft starts blank"
    (expect (car (reddit-meetup--split-draft "\nbody\n")) :to-equal ""))

  (it "gives back the title and body a draft was written from"
    (tc/checking "split-draft round trip" (:num-tests 100)
        [title (gen/fmap (lambda (words) (mapconcat #'identity words " "))
                         (gen/not-empty (gen/list (gen/not-empty gen/string-alphanumeric))))
         body (gen/fmap (lambda (lines) (mapconcat #'identity lines "\n"))
                        (gen/not-empty (gen/list (gen/one-of [(gen/not-empty gen/string-alphanumeric)
                                                              (gen/return "")]))))
         gap (gen/elements '("" "\n" "\n\n")) tail (gen/elements '("" "\n" "\n\n"))]
      (let ((body (string-trim body)))
        (expect (reddit-meetup--split-draft (concat title "\n" gap body tail))
                :to-equal (cons title body))))))

(defconst reddit-meetup-tests--july-url
  "https://www.reddit.com/r/emacs/comments/1ukwx8l/emacs_atx_meetup_tomorrow_july_2nd/")

(defun reddit-meetup-tests--draft (listing)
  "Open the draft for LISTING in a buffer holding stale text; report on it."
  (let ((reddit-meetup-buffer-name " *reddit-meetup-tests*")
        (popped nil))
    (unwind-protect
        (progn
          (with-current-buffer (get-buffer-create reddit-meetup-buffer-name)
            (insert "stale text"))
          (cl-letf (((symbol-function 'pop-to-buffer)
                     (lambda (buffer &rest _) (setq popped buffer))))
            (reddit-meetup--draft listing))
          (with-current-buffer reddit-meetup-buffer-name
            (list :text (buffer-string)
                  :point (point)
                  :modified (buffer-modified-p)
                  :text-mode (and (derived-mode-p 'text-mode) t)
                  :meetup-mode reddit-meetup-mode
                  :source reddit-meetup--source
                  :popped (eq popped (current-buffer)))))
      (when-let* ((buffer (get-buffer reddit-meetup-buffer-name)))
        (kill-buffer buffer)))))

(describe "reddit-meetup--draft"
  (let ((listing (reddit-meetup-tests--listing
                  `("id" "1ukwx8l" "subreddit" "emacs"
                    "url" ,reddit-meetup-tests--july-url
                    "link_flair_template_id" "e6cc" "link_flair_text" "Announcement"
                    "created_utc" ,(reddit-meetup-tests--posted 2026 7 1)
                    "selftext" ,reddit-meetup-tests--july-body))))
    (it "names the announcement it was worked out of by its meeting day"
      (let ((text (plist-get (reddit-meetup-tests--draft listing) :text)))
        (expect text :to-match "\\`Emacs Central meetup ")
        (expect text :to-match
                (concat "^Previous meetings and notes:\n\n"
                        "\\[July 2, 2026\\](https://www\\.reddit\\.com/r/emacs/comments/1ukwx8l/"
                        "[^)\n]*)\n\n"
                        "https://www\\.reddit\\.com/r/emacs/comments/1tvcwd8/"))))

    (it "replaces what the buffer held with title, blank line, body and a final newline"
      (let ((text (plist-get (reddit-meetup-tests--draft listing) :text)))
        (expect text :not :to-match "stale text")
        (expect text :to-match "\\`Emacs Central meetup [^\n]+\n\nThis is a monthly reminder")
        (expect text :to-match "this_thursday/\n\\'")))

    (it "leaves an unmodified buffer in a text mode with the draft mode on, at the top"
      (let ((draft (reddit-meetup-tests--draft listing)))
        (expect (plist-get draft :point) :to-equal 1)
        (expect (plist-get draft :modified) :to-be nil)
        (expect (plist-get draft :text-mode) :to-be t)
        (expect (plist-get draft :meetup-mode) :to-be t)
        (expect (plist-get draft :popped) :to-be t)))

    (it "remembers subreddit, flair, previous post and the meeting"
      (let ((source (plist-get (reddit-meetup-tests--draft listing) :source)))
        (expect source :to-conform-to :reddit-meetup/source)
        (expect (plist-get source :subreddit) :to-equal "emacs")
        (expect (plist-get source :flair-id) :to-equal "e6cc")
        (expect (plist-get source :flair-text) :to-equal "Announcement")
        (expect (plist-get source :previous) :to-equal reddit-meetup-tests--july-url)
        (expect (format-time-string "%a %T" (plist-get source :meeting))
                :to-equal "Thu 12:00:00")
        (expect (plist-get source :announced) :to-be nil))))

  (it "remembers the post that already announces the next meeting"
    (let* ((date (reddit-meetup--date-string (reddit-meetup--next-meeting)))
           (source (plist-get (reddit-meetup-tests--draft
                               (reddit-meetup-tests--listing
                                `("id" "next" "subreddit" "emacs" "url" "https://reddit/next"
                                  "created_utc" ,(float-time)
                                  "selftext" ,(format "This time is on %s." date))))
                              :source)))
      (expect (plist-get source :announced) :to-equal "https://reddit/next"))))

(defun reddit-meetup-tests--header (source)
  "Text of the header line a draft from SOURCE shows."
  (with-temp-buffer
    (setq reddit-meetup--source source)
    (apply #'concat (delq nil (reddit-meetup--header-line)))))

(describe "reddit-meetup--header-line"
  (it "names the subreddit and the keys"
    (expect (reddit-meetup-tests--header '(:subreddit "emacs"))
            :to-equal " r/emacs │ line 1 = title │ C-c C-c submit │ C-c C-k cancel"))

  (it "shows the flair the post will carry"
    (expect (reddit-meetup-tests--header '(:subreddit "emacs" :flair-text "Announcement"))
            :to-equal
            " r/emacs [Announcement] │ line 1 = title │ C-c C-c submit │ C-c C-k cancel"))

  (it "warns when the meeting already has an announcement"
    (expect (reddit-meetup-tests--header '(:subreddit "emacs" :announced "https://reddit/a"))
            :to-equal
            (concat " r/emacs │ line 1 = title │ C-c C-c submit │ C-c C-k cancel"
                    "  ! this meeting already has an announcement"))))

(describe "reddit-meetup-mode"
  (it "shows the header line while on and drops it when turned off"
    (with-temp-buffer
      (setq reddit-meetup--source '(:subreddit "emacs"))
      (reddit-meetup-mode 1)
      (expect (apply #'concat (delq nil (copy-sequence header-line-format)))
              :to-match "\\` r/emacs ")
      (reddit-meetup-mode -1)
      (expect header-line-format :to-be nil))))

(defun reddit-meetup-tests--cancel (modified answer)
  "Cancel a draft that is MODIFIED, answering ANSWER to the question."
  (let (asked quit)
    (with-temp-buffer
      (insert "draft")
      (set-buffer-modified-p modified)
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (prompt) (setq asked prompt) answer))
                ((symbol-function 'quit-window)
                 (lambda (&rest args) (setq quit (cons :called args)))))
        (reddit-meetup-cancel)
        (list :asked asked :quit quit :modified (buffer-modified-p))))))

(describe "reddit-meetup-cancel"
  (it "kills an untouched draft without asking"
    (expect (reddit-meetup-tests--cancel nil nil)
            :to-equal '(:asked nil :quit (:called :kill) :modified nil)))

  (it "asks before discarding edits, and discards them on yes"
    (expect (reddit-meetup-tests--cancel t t)
            :to-equal '(:asked "Discard the draft? " :quit (:called :kill) :modified nil)))

  (it "keeps the edited draft on no"
    (expect (reddit-meetup-tests--cancel t nil)
            :to-equal '(:asked "Discard the draft? " :quit nil :modified t))))

(describe "reddit-meetup--submit-params"
  (it "builds a self post carrying the modhash"
    (let ((params (reddit-meetup--submit-params
                   "Title" "Body" "mh" '(:subreddit "emacs"))))
      (expect (cdr (assoc "kind" params)) :to-equal "self")
      (expect (cdr (assoc "sr" params)) :to-equal "emacs")
      (expect (cdr (assoc "title" params)) :to-equal "Title")
      (expect (cdr (assoc "text" params)) :to-equal "Body")
      (expect (cdr (assoc "uh" params)) :to-equal "mh")
      (expect (assoc "flair_id" params) :to-be nil)))

  (it "carries the flair of the previous announcement over"
    (let ((params (reddit-meetup--submit-params
                   "Title" "Body" "mh"
                   '(:subreddit "emacs" :flair-id "e6cc" :flair-text "Announcement"))))
      (expect (cdr (assoc "flair_id" params)) :to-equal "e6cc")
      (expect (cdr (assoc "flair_text" params)) :to-equal "Announcement")))

  (it "meets its contract on any title, body, modhash and source"
    (stest/checking 'reddit-meetup--submit-params
                    '(:spec-test-check/opts (:num-tests 100 :max-size 20)))))

(defun reddit-meetup-tests--promise-then (value resolve &rest _)
  "Synchronous `promise-then': a rejection passes on, an error rejects."
  (if (eq (car-safe value) 'reddit-meetup-tests--rejected)
      value
    (condition-case err
        (funcall resolve value)
      (error (list 'reddit-meetup-tests--rejected err)))))

(defun reddit-meetup-tests--promise-catch (value handler)
  "Synchronous `promise-catch': HANDLER gets the reason VALUE was rejected for."
  (if (eq (car-safe value) 'reddit-meetup-tests--rejected)
      (funcall handler (cadr value))
    value))

(defmacro reddit-meetup-tests--with-reddit (fetch &rest body)
  "Run BODY with reddigg faked, FETCH answering its reads, the rest recorded.
Binds `read', `posted', `required' and `messages' around BODY; neither
reddigg nor promise live in the test sandbox."
  (declare (indent 1))
  `(let (read posted required messages kill-ring kill-ring-yank-pointer)
     (with-fake-feature 'reddigg
       (let ((fake-require (symbol-function 'require)))
         (cl-letf (((symbol-function 'require)
                    (lambda (feature &rest args)
                      (push feature required)
                      (apply fake-require feature args)))
                   ((symbol-function 'message)
                    (lambda (fmt &rest args)
                      (when fmt (push (apply #'format-message fmt args) messages))))
                   ((symbol-function 'promise-then) #'reddit-meetup-tests--promise-then)
                   ((symbol-function 'promise-catch) #'reddit-meetup-tests--promise-catch)
                   ((symbol-function 'reddigg-fetch-json)
                    (lambda (url) (push url read) (funcall ,fetch url)))
                   ((symbol-function 'reddigg-post-form)
                    (lambda (_url params)
                      (setq posted (list :params params
                                         :submitting reddit-meetup--submitting))
                      (reddit-meetup-tests--ht
                       "json" (reddit-meetup-tests--ht
                               "errors" []
                               "data" (reddit-meetup-tests--ht "url" "https://reddit/new"))))))
           ,@body)))))

(defun reddit-meetup-tests--fetch (listing)
  "Answer reads with the account someone, or with LISTING."
  (lambda (url)
    (if (string-match-p "me\\.json" url)
        (reddit-meetup-tests--ht
         "data" (reddit-meetup-tests--ht "name" "someone" "modhash" "mh"))
      listing)))

(cl-defun reddit-meetup-tests--submit
    (body listing &key force submitting
          (source (list :subreddit "emacs"
                        :meeting (reddit-meetup-tests--time 2026 8 6))))
  "Submit BODY, a draft from SOURCE, against LISTING; report what happened.
FORCE is the prefix argument, SUBMITTING the state of the draft before."
  (reddit-meetup-tests--with-reddit (reddit-meetup-tests--fetch listing)
    (let (refused live after)
      (with-temp-buffer
        (let ((buffer (current-buffer)))
          (insert body)
          (setq reddit-meetup--source source
                reddit-meetup--submitting submitting)
          (condition-case err
              (reddit-meetup-submit force)
            (user-error (setq refused (error-message-string err))))
          (setq live (buffer-live-p buffer)
                after (and live (buffer-local-value 'reddit-meetup--submitting buffer)))))
      (list :posted (plist-get posted :params)
            :submitting-at-post (plist-get posted :submitting)
            :refused refused
            :failure (seq-find (lambda (m) (string-prefix-p "reddit: " m)) messages)
            :messages (reverse messages)
            :copied (car kill-ring)
            :read (reverse read)
            :required required
            :live live
            :submitting-after after))))

(describe "reddit-meetup-submit"
  (let ((august (reddit-meetup-tests--listing
                 '("subreddit" "emacs" "title" "Emacs ATX meetup, August 6th"
                   "url" "https://reddit/august"
                   "selftext" "This time is on August 6th.")))
        (july (reddit-meetup-tests--listing
               '("subreddit" "emacs" "title" "Emacs ATX meetup, July 2nd"
                 "url" "https://reddit/july"
                 "selftext" "This time is on July 2nd."))))

    (it "refuses a meeting that already has an announcement"
      (let ((result (reddit-meetup-tests--submit
                     "A title\n\nThis time is on August 6th.\n" august)))
        (expect (plist-get result :posted) :to-be nil)
        (expect (plist-get result :failure) :to-match "Already announced")
        (expect (plist-get result :failure) :to-match "Emacs ATX meetup, August 6th")
        (expect (plist-get result :failure) :to-match "https://reddit/august")))

    (it "lets a refused draft be submitted again"
      (let ((result (reddit-meetup-tests--submit
                     "A title\n\nThis time is on August 6th.\n" august)))
        (expect (plist-get result :live) :to-be t)
        (expect (plist-get result :submitting-after) :to-be nil)))

    (it "posts anyway under a prefix argument"
      (expect (plist-get (reddit-meetup-tests--submit
                          "A title\n\nThis time is on August 6th.\n" august :force t)
                         :posted)
              :not :to-be nil))

    (it "falls back to the meeting it was opened for when the draft states no date"
      (expect (plist-get (reddit-meetup-tests--submit "A title\n\nNo date here.\n" august)
                         :failure)
              :to-match "Already announced"))

    (it "goes ahead when no announcement covers the meeting yet"
      (let* ((result (reddit-meetup-tests--submit
                      "A title\n\nThis time is on August 6th.\n" july))
             (posted (plist-get result :posted)))
        (expect (plist-get result :refused) :to-be nil)
        (expect (plist-get result :failure) :to-be nil)
        (expect (cdr (assoc "title" posted)) :to-equal "A title")
        (expect (cdr (assoc "text" posted)) :to-match "This time is on August 6th\\.")
        (expect (cdr (assoc "uh" posted)) :to-equal "mh")
        (expect (cdr (assoc "sr" posted)) :to-equal "emacs")
        (expect (plist-get result :copied) :to-equal "https://reddit/new")))

    (it "marks the draft as in flight while it posts, then retires it"
      (let ((result (reddit-meetup-tests--submit
                     "A title\n\nThis time is on August 6th.\n" july)))
        (expect (plist-get result :submitting-at-post) :to-be t)
        (expect (plist-get result :live) :to-be nil)
        (expect (plist-get result :required) :to-contain 'reddigg)
        (expect (plist-get result :messages)
                :to-equal '("Posting to r/emacs..."
                            "Posted, url copied: https://reddit/new")))))

  ;; www.reddit.com refuses several listings even to a login
  (it "reads the account and its posts from api.reddit.com"
    (expect (plist-get (reddit-meetup-tests--submit
                        "A title\n\nThis time is on August 6th.\n"
                        (reddit-meetup-tests--listing))
                       :read)
            :to-equal '("https://api.reddit.com/api/me.json"
                        "https://api.reddit.com/user/someone/submitted?limit=100&sort=new&raw_json=1")))

  (it "reads the date off the draft, not off the meeting it was opened for"
    ;; the draft was hand-edited to September, which nothing announces yet
    (let ((result (reddit-meetup-tests--submit
                   "A title\n\nThis time is on September 3rd.\n"
                   (reddit-meetup-tests--listing
                    '("subreddit" "emacs" "title" "Emacs ATX meetup, August 6th"
                      "url" "https://reddit/august"
                      "selftext" "This time is on August 6th.")))))
      (expect (plist-get result :failure) :to-be nil)
      (expect (plist-get result :posted) :not :to-be nil)))

  (it "refuses a buffer that is not a draft"
    (let ((result (reddit-meetup-tests--submit "A title\n\nBody.\n" (reddit-meetup-tests--listing)
                                               :source nil)))
      (expect (plist-get result :refused) :to-equal "Not a meetup draft")
      (expect (plist-get result :read) :to-be nil)))

  (it "refuses a second submission while one is in flight"
    (let ((result (reddit-meetup-tests--submit "A title\n\nBody.\n" (reddit-meetup-tests--listing)
                                               :submitting t)))
      (expect (plist-get result :refused) :to-equal "Already submitting")
      (expect (plist-get result :read) :to-be nil)))

  (it "refuses a draft whose first line is blank"
    (let ((result (reddit-meetup-tests--submit "\nBody.\n" (reddit-meetup-tests--listing))))
      (expect (plist-get result :refused) :to-equal "The first line has to be the title")
      (expect (plist-get result :read) :to-be nil)))

  (it "refuses a draft without a body"
    (let ((result (reddit-meetup-tests--submit "A title\n\n" (reddit-meetup-tests--listing))))
      (expect (plist-get result :refused) :to-equal "The post has no body")
      (expect (plist-get result :read) :to-be nil))))

(defun reddit-meetup-tests--announce (fetch)
  "Run `reddit-meetup-announce' with FETCH answering reads; report what happened."
  (reddit-meetup-tests--with-reddit fetch
    (let (drafted)
      (cl-letf (((symbol-function 'reddit-meetup--draft)
                 (lambda (listing) (setq drafted (list listing)))))
        (reddit-meetup-announce))
      (list :drafted drafted :read (reverse read) :messages (reverse messages)
            :required required))))

(describe "reddit-meetup-announce"
  (it "drafts out of the account's posts when they hold an announcement"
    (let* ((listing (reddit-meetup-tests--listing
                     '("subreddit" "emacs" "selftext" "This time is on July 2nd.")))
           (result (reddit-meetup-tests--announce (reddit-meetup-tests--fetch listing))))
      (expect (plist-get result :drafted) :to-equal (list listing))
      (expect (plist-get result :required) :to-contain 'reddigg)
      (expect (plist-get result :read)
              :to-equal '("https://api.reddit.com/api/me.json"
                          "https://api.reddit.com/user/someone/submitted?limit=100&sort=new&raw_json=1"))
      (expect (plist-get result :messages) :to-equal '("Looking up the last announcement..."))))

  (it "says so when no post is an announcement"
    (let ((result (reddit-meetup-tests--announce
                   (reddit-meetup-tests--fetch
                    (reddit-meetup-tests--listing
                     '("subreddit" "emacs" "selftext" "Nothing here."))))))
      (expect (plist-get result :drafted) :to-be nil)
      (expect (cadr (plist-get result :messages))
              :to-equal "No r/emacs post matching \"meetup\\\\.com/emacsatx\" to work from")))

  (it "reports a failed request"
    (let ((result (reddit-meetup-tests--announce
                   (lambda (_url)
                     (list 'reddit-meetup-tests--rejected "reddit request failed (HTTP 403)")))))
      (expect (plist-get result :drafted) :to-be nil)
      (expect (cadr (plist-get result :messages))
              :to-equal "reddit: reddit request failed (HTTP 403)"))))

(describe "reddit-meetup--report-failure"
  ;; a refusal signalled inside a promise handler comes back as an error object
  (it "renders the error object a rejected promise carries"
    (expect (reddit-meetup--report-failure '(user-error "Reddit refused the post: RATELIMIT"))
            :to-equal "reddit: Reddit refused the post: RATELIMIT"))

  (it "passes a transport failure string through"
    (expect (reddit-meetup--report-failure "reddit request failed (HTTP 403)")
            :to-equal "reddit: reddit request failed (HTTP 403)")))

(defun reddit-meetup-tests--response (errors)
  "Submit answer carrying ERRORS, a list of [CODE MESSAGE FIELD] vectors."
  (reddit-meetup-tests--ht
   "json" (if errors
              (reddit-meetup-tests--ht "errors" (vconcat errors))
            (reddit-meetup-tests--ht
             "errors" [] "data" (reddit-meetup-tests--ht "url" "https://reddit/new")))))

(describe "reddit-meetup--posted-url"
  (it "returns the url of the new post"
    (expect (reddit-meetup--posted-url (reddit-meetup-tests--response nil))
            :to-equal "https://reddit/new"))

  (it "surfaces the refusal reddit hides in a 200"
    (expect (reddit-meetup--posted-url
             (reddit-meetup-tests--response
              (list ["RATELIMIT" "you are doing that too much" "ratelimit"])))
            :to-throw 'user-error))

  (it "names every refusal by its code and message"
    (expect (condition-case err
                (reddit-meetup--posted-url
                 (reddit-meetup-tests--response
                  (list ["RATELIMIT" "you are doing that too much" "ratelimit"]
                        ["SUBREDDIT_NOEXIST" "that subreddit does not exist" "sr"])))
              (user-error (error-message-string err)))
            :to-equal (concat "Reddit refused the post: "
                              "RATELIMIT you are doing that too much; "
                              "SUBREDDIT_NOEXIST that subreddit does not exist")))

  (it "returns the url when reddit refuses nothing, and names each refusal otherwise"
    (tc/checking "posted-url" (:num-tests 60 :max-size 10)
        [errors (gen/list (gen/tuple (gen/not-empty gen/string-alphanumeric)
                                     (gen/not-empty gen/string-alphanumeric)
                                     gen/string-alphanumeric))]
      (let ((response (reddit-meetup-tests--response errors)))
        (expect response :to-conform-to :reddit/submit-response)
        (if (null errors)
            (expect (reddit-meetup--posted-url response) :to-equal "https://reddit/new")
          (let ((text (condition-case err
                          (progn (reddit-meetup--posted-url response) nil)
                        (user-error (error-message-string err)))))
            (expect (length (split-string text "; ")) :to-equal (length errors))
            (dolist (e errors)
              (expect text :to-match (regexp-quote (format "%s %s" (aref e 0) (aref e 1)))))))))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

;;; tests/search/slack-visible-tests.el --- search/autoload/slack-visible.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

;; the file's top-level (require 'consult) must no-op in the batch tier -
;; everything under test is package-independent
(provide 'consult)

(load-module-file "modules/search/autoload/slack-visible.el")

(defconst slack-visible-tests--json
  (concat
   "[{\"sender\":\"ag\",\"text\":\"older message\",\"time\":\"9:54\","
   "\"url\":\"https://x.slack.com/archives/C1/p1\","
   "\"frame\":{\"x\":680.0,\"y\":-1231.0,\"w\":1611.0,\"h\":52.0}},"
   "{\"sender\":\"ericdallo\",\"text\":\"newer message\",\"time\":\"10:12\","
   "\"url\":\"https://x.slack.com/archives/C1/p2\","
   "\"frame\":{\"x\":680.0,\"y\":-404.0,\"w\":1611.0,\"h\":79.0}}]"))

(defun slack-visible-tests--b64 (json)
  "Wrap JSON the way jeejah serializes a base64 string value."
  (format "\"%s\"\n" (base64-encode-string (encode-coding-string json 'utf-8) t)))

(defconst slack-visible-tests--text-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/elements (list "word" " " "  " "\n" "\n\n" "é" "stacktrace"
                                          (make-string 120 ?x)))))
  "Message text: words, runs of spaces and newlines, one unbreakable word.")

(s/def :slack/sender stringp)
(s/def :slack/text (s/with-gen stringp (lambda () slack-visible-tests--text-gen)))
(s/def :slack/time stringp)
(s/def :slack/url stringp)
(s/def :slack/x numberp)
(s/def :slack/y numberp)
(s/def :slack/w numberp)
(s/def :slack/h numberp)
(s/def :slack/frame (s/keys :req-un [:slack/x :slack/y :slack/w :slack/h]))
(s/def :slack/message
  (s/keys :req-un [:slack/sender :slack/text :slack/time :slack/url]
          :opt-un [:slack/frame]))
(s/def :slack/messages (s/coll-of :slack/message :kind listp))

(s/fdef slack-visible--candidates
  :args (s/cat :messages :slack/messages)
  :ret (s/coll-of stringp :kind listp)
  :fn (lambda (%)
        (= (length (plist-get % :ret))
           (length (map-nested-elt % '(:args :messages))))))

(describe "slack-visible--messages"
  (it "decodes the base64 JSON payload, newest message first"
    (cl-letf (((symbol-function 'hammerspoon-monroe-eval-sync)
               (lambda (form)
                 (expect form :to-equal
                         (concat "(let [ms (require :my-slack)] "
                                 "(hs.base64.encode (ms.visible-messages-json)))"))
                 (list :value (slack-visible-tests--b64 slack-visible-tests--json)))))
      (let ((msgs (slack-visible--messages)))
        (expect msgs :to-conform-to :slack/messages)
        (expect (length msgs) :to-equal 2)
        (expect (plist-get (car msgs) :sender) :to-equal "ericdallo")
        (expect (plist-get (plist-get (car msgs) :frame) :h) :to-equal 79.0))))

  (it "user-errors on an empty message list"
    (cl-letf (((symbol-function 'hammerspoon-monroe-eval-sync)
               (lambda (&rest _) (list :value (slack-visible-tests--b64 "[]")))))
      (expect (slack-visible--messages) :to-throw 'user-error)))

  (it "user-errors when no payload arrives at all"
    (cl-letf (((symbol-function 'hammerspoon-monroe-eval-sync)
               (lambda (&rest _) (list :value nil :out nil))))
      (expect (slack-visible--messages) :to-throw 'user-error))))

(describe "slack-visible--candidates"
  (it "shows the first wrapped line; full text and permalink ride invisibly"
    (let* ((slack-visible-max-text-length 20)
           (msg '(:sender "ag" :time "10:04" :url "https://u1" :frame nil
                  :text "one two  three\nfour five six seven eight nine ten"))
           (cand (car (slack-visible--candidates (list msg))))
           (inv-start (text-property-any 0 (length cand) 'invisible t cand))
           (url-pos (string-match "https://u1" cand)))
      ;; visible head: display-trimmed with an ellipsis, single line
      (expect (substring-no-properties cand 0 inv-start)
              :to-match "\\`one two three four…")
      (expect (substring-no-properties cand 0 inv-start) :not :to-match "seven")
      ;; the hidden tail carries the full flattened text for filtering
      (expect (substring-no-properties cand) :to-match "seven eight nine ten")
      (expect (substring-no-properties cand) :not :to-match "10:04")
      (expect (get-text-property url-pos 'invisible cand) :to-be t)
      (expect (get-text-property 0 'slack-visible-message cand) :to-be msg)))

  (it "hands longer messages a wrapped continuation for the annotation"
    (let* ((long (mapconcat #'identity (make-list 40 "word") " "))
           (msg (list :sender "ag" :time "1:00 PM" :url "https://u1"
                      :frame nil :text long))
           (cand (car (slack-visible--candidates (list msg))))
           (rest (get-text-property 0 'slack-visible-rest cand)))
      ;; 40 x "word " wraps past one 100-column line
      (expect rest :to-be-truthy)
      (expect rest :to-match "\\`  word")
      (expect (slack-visible--annotate cand)
              :to-match "\n  ag  1:00 PM\\'")))

  (it "keeps identical one-liners distinct via the hidden permalink"
    (let* ((mk (lambda (url) (list :sender "ag" :text "yes" :url url :frame nil)))
           (cands (slack-visible--candidates
                   (list (funcall mk "https://u1") (funcall mk "https://u2")))))
      (expect (length (delete-dups (mapcar #'substring-no-properties cands)))
              :to-equal 2)))

  (it "hides the text, the author and the permalink after the head, space-separated"
    (expect (substring-no-properties
             (car (slack-visible--candidates
                   '((:sender "ag" :text "hi" :url "https://u1")))))
            :to-equal "hi hi ag https://u1"))

  (it "takes a message without text, author or permalink"
    (expect (substring-no-properties (car (slack-visible--candidates '((:frame nil)))))
            :to-equal "   "))

  ;; 50 + 1 + 50 columns: one past the wrap width
  (it "wraps at 100 columns"
    (let* ((half (make-string 50 ?a))
           (cand (car (slack-visible--candidates
                       (list (list :sender "ag" :text (concat half " " half)))))))
      (expect (get-text-property 0 'slack-visible-rest cand) :to-equal (concat "  " half))))

  (it "puts each continuation line on its own line"
    (let* ((text (mapconcat #'identity (make-list 60 "word") " "))
           (cand (car (slack-visible--candidates (list (list :text text)))))
           (rest (get-text-property 0 'slack-visible-rest cand)))
      (expect (length (split-string rest "\n")) :to-equal 2)
      (expect (seq-every-p (lambda (line) (string-prefix-p "  word" line))
                           (split-string rest "\n"))
              :to-be t)))

  (it "keeps the whole text in a one-line candidate, wrapped lines within the width"
    (tc/checking "candidate" (:num-tests 100 :max-size 30)
        [msg (s/gen :slack/message)]
      (let* ((cand (car (slack-visible--candidates (list msg))))
             (inv (or (text-property-any 0 (length cand) 'invisible t cand) (length cand)))
             (rest (get-text-property 0 'slack-visible-rest cand)))
        (expect cand :not :to-match "\n")
        (dolist (word (split-string (plist-get msg :text)))
          (expect (string-search word (substring cand inv)) :to-be-truthy))
        (expect (string-search (plist-get msg :sender) (substring cand inv))
                :to-be-truthy)
        (expect (string-search (plist-get msg :url) (substring cand inv)) :to-be-truthy)
        (expect (get-text-property 0 'slack-visible-message cand) :to-be msg)
        (dolist (line (cons (substring cand 0 inv) (and rest (split-string rest "\n"))))
          (expect (or (<= (string-width line) 103)
                      (not (string-search " " (string-trim line))))
                  :to-be t)))))

  (it "returns one string per message"
    (stest/checking 'slack-visible--candidates
                    '(:spec-test-check/opts (:num-tests 50 :max-size 10))))

  (it "makes the author filterable through the invisible tail"
    (let* ((msg '(:sender "ericdallo" :time "10:04" :url "https://u1" :frame nil
                  :text "plain words only"))
           (cand (car (slack-visible--candidates (list msg))))
           (author-pos (string-match "ericdallo" cand)))
      (expect author-pos :to-be-truthy)
      (expect (get-text-property author-pos 'invisible cand) :to-be t))))

(describe "slack-visible--hl-input"
  (it "passes through unchanged outside the minibuffer"
    (expect (slack-visible--hl-input "plain") :to-equal "plain"))

  (it "delegates highlighting to orderless against the live input"
    (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t))
              ((symbol-function 'minibuffer-contents-no-properties)
               (lambda () "there"))
              ((symbol-function 'orderless-highlight-matches)
               (lambda (input strs)
                 (list (propertize (car strs) 'hl input)))))
      (let ((res (slack-visible--hl-input "hello there")))
        (expect (get-text-property 0 'hl res) :to-equal "there")))))

(describe "slack-visible--annotate"
  (it "renders dim author and time on the line below"
    (let* ((msg '(:sender "ag" :time "10:04" :url "https://u1" :frame nil
                  :text "hi"))
           (cand (car (slack-visible--candidates (list msg))))
           (ann (slack-visible--annotate cand)))
      (expect ann :to-equal "\n  ag  10:04")
      (expect (get-text-property 1 'face ann) :to-be 'completions-annotations)))

  (it "renders the continuation lines above the author line"
    (let* ((text (mapconcat #'identity (make-list 40 "word") " "))
           (cand (car (slack-visible--candidates
                       (list (list :sender "ag" :time "1:00 PM" :text text)))))
           (rest (get-text-property 0 'slack-visible-rest cand)))
      (expect (slack-visible--annotate cand)
              :to-equal (concat "\n" rest "\n  ag  1:00 PM"))))

  (it "renders an empty author line for a message without author or time"
    (expect (slack-visible--annotate (car (slack-visible--candidates '((:text "hi")))))
            :to-equal "\n"))

  (it "annotates a string that is no candidate with nothing"
    (expect (slack-visible--annotate "plain") :to-equal ""))

  (it "drops a trailing blank when the message carries no time"
    (let* ((msg '(:sender "ag" :time "" :url "https://u1" :frame nil
                  :text "hi"))
           (cand (car (slack-visible--candidates (list msg))))
           (ann (slack-visible--annotate cand)))
      (expect ann :to-equal "\n  ag"))))

(describe "slack-visible--highlight"
  (it "ships the frame as a fennel table to show-indicator"
    (let (sent)
      (cl-letf (((symbol-function 'hammerspoon-monroe-eval-async)
                 (lambda (form) (setq sent form))))
        (slack-visible--highlight '(:x 680.0 :y -1231.0 :w 1611.0 :h 52.0))
        (expect sent :to-match "ms.show-indicator")
        (expect sent :to-match ":x 680.0")
        (expect sent :to-match ":y -1231.0"))))

  (it "does nothing without a frame"
    (let (sent)
      (cl-letf (((symbol-function 'hammerspoon-monroe-eval-async)
                 (lambda (form) (setq sent form))))
        (slack-visible--highlight nil)
        (expect sent :to-be nil)))))

(describe "slack-visible--unhighlight"
  (it "asks my-slack to hide its indicator"
    (let (sent)
      (cl-letf (((symbol-function 'hammerspoon-monroe-eval-async)
                 (lambda (form) (setq sent form))))
        (slack-visible--unhighlight)
        (expect sent :to-equal "(let [ms (require :my-slack)] (ms.hide-indicator))")))))

(describe "slack-visible--pick"
  :var* ((msgs '((:sender "ag" :text "newer" :time "10:12" :url "https://u2"
                  :frame (:x 1 :y 2 :w 3 :h 4))
                 (:sender "ag" :text "older" :time "9:54" :url "https://u1"))))

  (cl-flet ((pick (choose)
              (let (opts sent)
                (cl-letf (((symbol-function 'slack-visible--messages) (lambda () msgs))
                          ((symbol-function 'hammerspoon-monroe-eval-async)
                           (lambda (form) (push form sent)))
                          ((symbol-function 'consult--read)
                           (lambda (cands &rest options)
                             (setq opts options)
                             (funcall choose cands (plist-get options :state)))))
                  (list (slack-visible--pick "Pick: ") opts (reverse sent))))))

    (it "reads the candidates as their own category, unsorted, matching required"
      (pcase-let ((`(,url ,opts ,_) (pick (lambda (cands _) (car cands)))))
        (expect url :to-equal "https://u2")
        (expect (plist-get opts :prompt) :to-equal "Pick: ")
        (expect (plist-get opts :require-match) :to-be t)
        (expect (plist-member opts :sort) :to-be-truthy)
        (expect (plist-get opts :sort) :to-be nil)
        (expect (plist-get opts :category) :to-be 'slack-visible-message)
        (expect (plist-get opts :annotate) :to-be #'slack-visible--annotate)
        (expect (plist-get opts :lookup) :to-be #'consult--lookup-member)
        (expect (plist-get opts :preview-key) :to-be 'any)))

    (it "lights up the previewed message, and clears the light on exit"
      (pcase-let ((`(,url ,_ ,sent)
                   (pick (lambda (cands state)
                           (funcall state 'preview (car cands))
                           (funcall state 'preview (cadr cands))
                           (funcall state 'preview nil)
                           (funcall state 'exit nil)
                           (cadr cands)))))
        (expect url :to-equal "https://u1")
        ;; the older message has no frame to light up
        (expect (mapcar (lambda (form)
                          (if (string-search "show-indicator" form) 'show 'hide))
                        sent)
                :to-equal '(show hide hide))
        (expect (car sent) :to-match "show-indicator {:x 1 :y 2 :w 3 :h 4}")))

    (it "refuses a pick without a message behind it"
      (expect (pick (lambda (_cands _state) "typed text")) :to-throw 'user-error)
      (expect (pick (lambda (_cands _state) nil)) :to-throw 'user-error))))

(describe "slack-visible-capture"
  (it "hands the picked URL to slacko"
    (let (captured prompt)
      (cl-letf (((symbol-function 'slack-visible--pick)
                 (lambda (p) (setq prompt p) "https://x.slack.com/archives/C1/p2"))
                ((symbol-function 'slacko-thread-capture)
                 (lambda (url) (setq captured url))))
        (slack-visible-capture)
        (expect prompt :to-equal "Slack message: ")
        (expect captured :to-equal "https://x.slack.com/archives/C1/p2")))))

(describe "slack-visible-yank"
  (it "puts the picked URL on the kill ring and says so"
    (let (killed prompt said)
      (cl-letf (((symbol-function 'slack-visible--pick)
                 (lambda (p) (setq prompt p) "https://x.slack.com/archives/C1/p1"))
                ((symbol-function 'kill-new)
                 (lambda (s) (setq killed s)))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
        (slack-visible-yank)
        (expect prompt :to-equal "Yank Slack link: ")
        (expect killed :to-equal "https://x.slack.com/archives/C1/p1")
        (expect said :to-equal "Copied https://x.slack.com/archives/C1/p1")))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

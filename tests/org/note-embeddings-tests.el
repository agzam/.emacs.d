;;; tests/org/note-embeddings-tests.el --- org/autoload/note-embeddings.el specs -*- lexical-binding: t; -*-
;; Note texts come from Org text in temporary buffers; Ollama and the
;; note database are stubbed.

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(load-module-file "modules/org/autoload/note-embeddings.el")

;;; Outlines

(defconst note-embeddings-tests--outline-gen
  (gen/fmap (lambda (outline)
              (list (aref outline 0) (mapcar (lambda (heading) (append heading nil))
                                             (aref outline 1))))
            (gen/tuple gen/boolean
                       (gen/list (gen/tuple (gen/choose 1 4) gen/boolean))))
  "Generator of outlines: whether the file is a note, then (LEVEL ID-P) per heading.")

(defconst note-embeddings-tests--text-gen
  (gen/fmap (lambda (parts) (apply #'concat parts))
            (gen/list (gen/one-of (list gen/string
                                        (gen/elements '("\"" "\\" "\n" "é" "ж" "日本" "🙂" " "))))))
  "Generator of text with quotes, backslashes, newlines and characters past ASCII.")

(defconst note-embeddings-tests--words-gen
  (gen/fmap (lambda (words) (string-join words " "))
            (gen/not-empty (gen/list (gen/elements '("alpha" "beta" "gamma" "omega")))))
  "Generator of text made of a few words, each likely to repeat.")

(defun note-embeddings-tests--org (outline)
  "Return (TEXT . NOTES) for OUTLINE, a value of the outline generator.
Heading K has the title titleK and the body bodyK; a heading with an id
has the id idK.  NOTES are the rows the note database would hold."
  (pcase-let* ((`(,file-note ,headings) outline)
               (preamble (concat (if file-note ":PROPERTIES:\n:ID: file\n:END:\n" "")
                                 "#+title: File\nbody0\n"))
               (`(,text . ,notes)
                (seq-reduce
                 (pcase-lambda (`(,text . ,notes) `(,k ,level ,id-p))
                   (cons (concat text (make-string level ?*) (format " title%d\n" k)
                                 (if id-p (format ":PROPERTIES:\n:ID: id%d\n:END:\n" k) "")
                                 (format "body%d\n" k))
                         (if id-p
                             (cons (list (format "id%d" k) "/notes/a.org" level
                                         (1+ (length text)) (format "title%d" k)
                                         "File" nil nil nil)
                                   notes)
                           notes)))
                 (seq-map-indexed (pcase-lambda (`(,level ,id-p) i) (list (1+ i) level id-p))
                                  headings)
                 (cons preamble nil))))
    (cons text (append (and file-note
                            (list (list "file" "/notes/a.org" 0 1 "File" "File" nil nil nil)))
                       (reverse notes)))))

(defun note-embeddings-tests--owner (outline k)
  "Return the id of the note whose text holds body K of OUTLINE, if any.
That is the nearest heading at or above heading K with an id, else the
file when it is a note.  Body 0 is the preamble."
  (pcase-let ((`(,file-note ,headings) outline))
    (or (and (< 0 k)
             (cdr (seq-reduce
                   (pcase-lambda (`(,level . ,owner) `(,j ,head-level ,id-p))
                     (if (and (not owner) (< head-level level))
                         (cons head-level (and id-p (format "id%d" j)))
                       (cons level owner)))
                   (reverse (seq-take (seq-map-indexed (pcase-lambda (`(,level ,id-p) i)
                                                         (list (1+ i) level id-p))
                                                       headings)
                                      (1- k)))
                   (pcase-let ((`(,level ,id-p) (nth (1- k) headings)))
                     (cons level (and id-p (format "id%d" k)))))))
        (and file-note "file"))))

(defun note-embeddings-tests--texts (outline)
  "Return the (ID TITLE . TEXT) of the notes of OUTLINE."
  (pcase-let ((`(,text . ,notes) (note-embeddings-tests--org outline)))
    (with-temp-buffer
      (insert text)
      (note-embeddings--texts notes))))

(describe "note-embeddings--sections"
  (it "gives each heading's own text to the note that holds it, and the top to the file note"
    (with-temp-buffer
      (insert ":PROPERTIES:\n:ID: f\n:END:\n#+title: File\nintro words\n"
              "* Day\n:PROPERTIES:\n:ID: day\n:END:\nday words\n"
              "** Replied to [[id:x][Shai]] :tag:\nrepro attempt missed things\n"
              "* Other\nother words\n")
      (let* ((at (lambda (heading) (save-excursion (goto-char (point-min))
                                                   (search-forward heading)
                                                   (match-beginning 0))))
             (notes (list (list "f" "/n/f.org" 0 1 "File" "File" nil nil nil)
                          (list "day" "/n/f.org" 1 (funcall at "* Day") "Day" "File" nil nil nil))))
        (expect (note-embeddings--sections notes)
                :to-equal `(("f" 1 "" "File\nintro words")
                            ("day" ,(funcall at "* Day") "Day" "Day\nday words")
                            ("day" ,(funcall at "** Replied") "Replied to Shai"
                             "Replied to Shai\nrepro attempt missed things")
                            ("f" ,(funcall at "* Other") "Other" "Other\nother words"))))))

  (it "starts the top with the file note's own title"
    (with-temp-buffer
      (insert ":PROPERTIES:\n:ID: f\n:END:\nintro\n")
      (expect (note-embeddings--sections (list (list "f" "/n/f.org" 0 1 "Own title" "File title" nil nil nil)))
              :to-equal '(("f" 1 "" "Own title\nintro")))))

  (it "leaves out the top and the headings that no note holds"
    (with-temp-buffer
      (insert "#+title: F\ntop words\n* Loose\nloose words\n* Kept\n:PROPERTIES:\n:ID: k\n:END:\nkept words\n")
      (let ((kept (save-excursion (goto-char (point-min)) (search-forward "* Kept") (match-beginning 0))))
        (expect (note-embeddings--sections (list (list "k" "/n/f.org" 1 kept "Kept" "F" nil nil nil)))
                :to-equal `(("k" ,kept "Kept" "Kept\nkept words"))))))

  (it "starts with the first heading when the file has no top"
    (with-temp-buffer
      (insert "* A\n:PROPERTIES:\n:ID: a\n:END:\nwords\n")
      (expect (note-embeddings--sections (list (list "a" "/n/a.org" 1 1 "A" "F" nil nil nil)))
              :to-equal '(("a" 1 "A" "A\nwords")))))

  (it "puts each body in a section of its own, which the note that holds it owns"
    (tc/checking "sections" 150
        [outline note-embeddings-tests--outline-gen]
      (pcase-let ((`(,text . ,notes) (note-embeddings-tests--org outline)))
        (with-temp-buffer
          (insert text)
          (expect (mapcar (pcase-lambda (`(,id ,_ ,_ ,section))
                            (list id (seq-filter (lambda (word) (string-prefix-p "body" word))
                                                 (split-string section "[^[:alnum:]]+" t))))
                          (note-embeddings--sections notes))
                  :to-equal
                  (seq-keep (lambda (k)
                              (when-let* ((owner (note-embeddings-tests--owner outline k)))
                                (list owner (list (format "body%d" k)))))
                            (number-sequence 0 (length (cadr outline))))))))))

(describe "note-embeddings--outside"
  (it "returns the parts around and between the inner ranges"
    (expect (note-embeddings--outside 1 100 '((10 . 50) (20 . 30) (60 . 70)))
            :to-equal '((1 . 10) (50 . 60) (70 . 100))))

  (it "returns nothing when the inner ranges cover it all"
    (expect (note-embeddings--outside 5 10 '((5 . 10))) :to-equal nil)
    (expect (note-embeddings--outside 5 10 nil) :to-equal '((5 . 10))))

  (it "covers each position the inner ranges miss, once"
    (tc/checking "parts" (:num-tests 150 :max-size 25)
        [outline note-embeddings-tests--outline-gen]
      (pcase-let* ((`(,text . ,notes) (note-embeddings-tests--org outline)))
        (with-temp-buffer
          (insert text)
          (let* ((inner (mapcar (pcase-lambda (`(,_ ,beg ,end)) (cons beg end))
                                (note-embeddings--spans
                                 (seq-remove (lambda (note) (zerop (nth 2 note))) notes))))
                 (parts (note-embeddings--outside (point-min) (point-max) inner))
                 (inside (lambda (pos ranges)
                           (seq-count (pcase-lambda (`(,from . ,to)) (and (<= from pos) (< pos to)))
                                      ranges))))
            (expect (seq-every-p (pcase-lambda (`(,from . ,to)) (< from to)) parts) :to-be t)
            (expect (seq-remove (lambda (pos)
                                  (= (funcall inside pos parts)
                                     (if (< 0 (funcall inside pos inner)) 0 1)))
                                (number-sequence (point-min) (1- (point-max))))
                    :to-equal nil)))))))

(describe "note-embeddings--subtree-end"
  (it "ends a heading's subtree at the next heading of its level or above"
    (with-temp-buffer
      (insert "* a\n** b\n*bold* text\n*** c\n** d\n* e\n")
      (expect (note-embeddings--subtree-end 1 1) :to-equal (- (point-max) 4))
      (expect (note-embeddings--subtree-end 5 2) :to-equal (+ 5 (length "** b\n*bold* text\n*** c\n")))
      (expect (note-embeddings--subtree-end (- (point-max) 4) 1) :to-equal (point-max))
      (expect (note-embeddings--subtree-end 1 0) :to-equal (point-max)))))

(describe "note-embeddings--texts"
  (it "gives each body to the nearest note at or above it"
    (tc/checking "owners" 150
        [outline note-embeddings-tests--outline-gen]
      (let ((texts (note-embeddings-tests--texts outline)))
        (expect (seq-keep (lambda (k)
                            (let* ((word (format "body%d" k))
                                   (holders (mapcar #'car
                                                    (seq-filter (lambda (text)
                                                                  (string-match-p
                                                                   (concat "\\_<" word "\\_>")
                                                                   (cddr text)))
                                                                texts)))
                                   (owner (ensure-list (note-embeddings-tests--owner outline k))))
                              (unless (equal holders owner)
                                (list word holders owner))))
                          (number-sequence 0 (length (cadr outline))))
                :to-equal nil))))

  (it "keeps a file note of a file emptied since, by its title alone"
    (with-temp-buffer
      (expect (note-embeddings--texts (list (list "f" "/n/f.org" 0 1 "F" "F" nil nil nil)))
              :to-equal '(("f" "F" . "")))))

  (it "keeps markup out: drawers, keywords and the note's own heading"
    (let ((texts (note-embeddings-tests--texts '(t ((1 t) (2 nil) (2 t))))))
      (expect (assoc "file" texts) :to-equal '("file" "File" . "body0"))
      (expect (assoc "id1" texts) :to-equal '("id1" "File > title1" . "body1\ntitle2\nbody2"))
      (expect (assoc "id3" texts) :to-equal '("id3" "File > title3" . "body3")))))

(describe "note-embeddings--clean"
  (it "drops drawers, keywords, comments, planning and clock lines"
    (expect (note-embeddings--clean
             (concat ":PROPERTIES:\n:ID: x\n:END:\n#+title: T\n# a comment\n"
                     "SCHEDULED: <2026-12-16 Wed>\nCLOCK: [2026-12-16 Wed 10:00]\n"
                     ":LOGBOOK:\n- State \"DONE\"\n:END:\nkept\n#+begin_src elisp\n(code)\n#+end_src\n"))
            :to-equal "kept\n(code)"))

  (it "keeps a drawer that never closes"
    (expect (note-embeddings--clean ":NOTES:\nstill here") :to-equal ":NOTES:\nstill here"))

  (it "reads links as their words, and drops bare id links"
    (expect (note-embeddings--clean "see [[id:abc][Rosalyn]] and [[https://x.org]] [[id:abc]] or [[file:a.org][A]]")
            :to-equal "see Rosalyn and https://x.org or A"))

  (it "keeps backslashes of a link's words as they are"
    (expect (note-embeddings--plain-links "in [[file:x][C:\\1temp]] now")
            :to-equal "in C:\\1temp now"))

  (it "reads a link as its words in their own case"
    (tc/checking "link case" 200
        [target (gen/fmap (lambda (parts) (apply #'concat parts))
                          (gen/not-empty (gen/list (gen/elements '("A" "b" "ǅ" "É" "1" ":" "/")))))
         words (gen/fmap (lambda (parts) (apply #'concat parts))
                         (gen/not-empty (gen/list (gen/elements '("A" "b" "ǅ" "É" "é" "1" " " "-")))))]
      (expect (note-embeddings--plain-links (format "[[%s][%s]]" target words)) :to-equal words)
      (expect (note-embeddings--plain-links (format "[[%s]]" target))
              :to-equal (if (string-prefix-p "id:" target) "" target))))

  (it "leaves a title-case letter in an all-capital link as it is"
    (expect (note-embeddings--plain-links "[[ǅA][ǅA]]") :to-equal "ǅA"))

  (it "joins the lines around a drawer with no blank line"
    (expect (note-embeddings--clean "before\n:PROPERTIES:\n:ID: x\n:END:\nafter")
            :to-equal "before\nafter"))

  (it "strips heading stars, tags and runs of blanks"
    (expect (note-embeddings--clean "** TODO Plan   it :work:x:\n\n\n\n| a  |\t b |\n  indented")
            :to-equal "TODO Plan it\n\n| a | b |\nindented"))

  (it "keeps every plain word and leaves no markup behind"
    (tc/checking "markup" 150
        [parts (gen/list (gen/elements '(" word " " " "\t" "\n" "\n\n\n" "\n* " "\n** h :t:\n"
                                         "[[id:x][Desc]]" "[[id:y]]" "[[https://u.v]]"
                                         "\n:PROPERTIES:\n:ID: z\n:END:\n" "\n#+title: k\n"
                                         "\nSCHEDULED: <2026-12-16>\n")))]
      (let* ((text (apply #'concat parts))
             (clean (note-embeddings--clean text)))
        (expect (cl-count "word" (split-string clean "[^[:alnum:]]+") :test #'equal)
                :to-equal (cl-count "word" (split-string text "[^[:alnum:]]+") :test #'equal))
        (expect (string-match-p "\\[\\[\\|:PROPERTIES:\\|#\\+\\|SCHEDULED\\|^\\*+ \\|[ \t][ \t]\\|\n\n\n" clean)
                :to-be nil)))))

(describe "note-embeddings--own-text"
  (it "reads at most four times the character limit of raw text"
    (let ((note-embeddings-max-chars 5))
      (with-temp-buffer
        (insert (make-string 100 ?a))
        (expect (length (note-embeddings--own-text 1 101 nil)) :to-equal 20))))

  (it "stops reading at the part that fills the limit"
    (let ((note-embeddings-max-chars 5))
      (with-temp-buffer
        (insert (make-string 20 ?a) (make-string 10 ?x) "bbbb")
        (expect (note-embeddings--own-text 1 (point-max) '((21 . 31)))
                :to-equal (make-string 20 ?a))))))

(describe "note-embeddings--lead"
  (it "takes the first lines that hold text, at most so many"
    (let ((note-embeddings-lines 2))
      (expect (note-embeddings--lead "\none\n  \ntwo\nthree") :to-equal "one\ntwo")
      (expect (note-embeddings--lead "") :to-equal "")))

  (it "keeps the first lines with text, in their order and trimmed, and no other"
    (tc/checking "lead" 100
        [lines (gen/list (gen/elements '("" " " "\t" "a" "b c" " d " "é\t")))
         count (gen/choose 0 4)]
      (let ((note-embeddings-lines count))
        (expect (note-embeddings--lead (string-join lines "\n"))
                :to-equal (string-join (take count (seq-remove #'string-empty-p
                                                               (mapcar #'string-trim lines)))
                                       "\n"))))))

(describe "note-embeddings--title"
  (it "puts the file title and the headings above a heading note first"
    (expect (note-embeddings--title '("i" "/n/car.org" 2 9 "Discount Tire" "Car" ("tire")))
            :to-equal "Car > tire > Discount Tire")
    (expect (note-embeddings--title '("i" "/n/car.org" 1 9 "Tires" nil nil))
            :to-equal "Tires")
    (expect (note-embeddings--title '("i" "/n/car.org" 0 1 "Car" "Car" nil))
            :to-equal "Car"))

  (it "reads links in headings as their words"
    (expect (note-embeddings--title '("i" "/n/d.org" 2 9 "Quote" "Days" ("[[id:x][Discount Tire]] at noon")))
            :to-equal "Days > Discount Tire at noon > Quote")))

(describe "note-embeddings--document"
  (it "fills the model's format with the title, aliases, tags and body"
    (let ((note-embeddings-models '(("m" :query "q: %s" :document "t: %s | x: %s"))))
      (expect (note-embeddings--document "m" '("i" "/n" 0 1 "T" "T" nil ("work" "car") ("Alias A" "B")
                                               "2021-03-06")
                                         '("T" . "body"))
              :to-equal "t: T | x: Alias A, B\nwork, car\nbody")
      (expect (note-embeddings--document "m" '("i" "/n" 0 1 "T" "T" nil nil nil) '("T" . ""))
              :to-equal "t: T | x: ")
      (expect (note-embeddings--query "m" "tires") :to-equal "q: tires")))

  (it "cuts a document at the character limit"
    (let ((note-embeddings-models '(("m" :document "%s %s")))
          (note-embeddings-max-chars 10))
      (expect (note-embeddings--document "m" '("i" "/n" 0 1 "T" "T" nil nil nil)
                                         '("T" . "abcdefghijklmnop"))
              :to-equal "T abcdefgh"))))

(defconst note-embeddings-tests--date-gen
  (gen/fmap (lambda (ymd) (apply #'format "%04d-%02d-%02d" (append ymd nil)))
            (gen/tuple (gen/choose 1990 2039) (gen/choose 1 12) (gen/choose 1 31)))
  "Generator of YYYY-MM-DD dates.")

(defconst note-embeddings-tests--dated-gen
  (gen/tuple (gen/elements '("" "Meeting " "SAC-32 " "[" "1999-13-01 "))
             (gen/one-of (list (gen/return nil) note-embeddings-tests--date-gen))
             (gen/elements '("" " Wednesday" " Wed]" " 12-16" " 2026-00-12")))
  "Generator of [PREFIX DATE SUFFIX], a text with DATE in it; DATE nil for none.
The prefixes and suffixes hold no date, some only a near miss.")

(defun note-embeddings-tests--dated (dated)
  "Return the text of DATED, a value of the dated generator."
  (concat (aref dated 0) (or (aref dated 1) "") (aref dated 2)))

(describe "note-embeddings--date"
  (it "takes CREATED first, then the title's date, then the nearest dated heading, then a daily file's month"
    (let ((note (lambda (path title outline &optional created)
                  (list "i" path 2 9 title "F" outline nil nil created))))
      (expect (note-embeddings--date (funcall note "/n/daily/2026-12-work-notes.org" "2026-12-16 Wednesday"
                                              '("2026-12-15 Tuesday") "2021-03-06"))
              :to-equal "2021-03-06")
      (expect (note-embeddings--date (funcall note "/n/daily/2026-12-work-notes.org" "Meeting [2024-12-11 Wed]"
                                              '("2024-12-10 Tuesday")))
              :to-equal "2024-12-11")
      (expect (note-embeddings--date (funcall note "/n/daily/2026-12-work-notes.org" "SAC-32723"
                                              '("2026-11-30 Monday" "Tickets" "2026-12-02 follow-up" "Notes")))
              :to-equal "2026-12-02")
      (expect (note-embeddings--date (funcall note "/n/daily/2026-12-work-notes.org" "December 2026 work notes" nil))
              :to-equal "2026-12-01")))

  (it "dates a file by its month only under daily/, and no note without a date"
    (let ((note (lambda (path) (list "i" path 0 1 "Notes" "Notes" nil nil nil nil))))
      (expect (mapcar (lambda (path) (note-embeddings--date (funcall note path)))
                      '("/n/daily/2021-03-journal.org" "/n/2021-03-journal.org" "/n/daily/sub/2021-03-journal.org"
                        "/n/daily/journal.org" "/n/daily/2021-13-journal.org" "/n/people.org"))
              :to-equal '("2021-03-01" nil nil nil nil nil))))

  (it "takes no near miss for a date"
    (expect (note-embeddings--date (list "i" "/n/a.org" 1 1 "Order 2026-13-01, 2026-00-12 and 12-16" "F"
                                         '("1999-02-32") nil nil nil))
            :to-be nil))

  (it "takes the date of the first source that holds one, the nearest dated heading of the outline"
    (tc/checking "dates" 200
        [created (gen/one-of (list (gen/return nil) note-embeddings-tests--date-gen))
         title note-embeddings-tests--dated-gen
         outline (gen/list note-embeddings-tests--dated-gen)
         month (gen/one-of (list (gen/return nil) (gen/tuple (gen/choose 1990 2039) (gen/choose 1 12))))
         dir (gen/elements '("/n/daily/" "/n/" "/n/daily/sub/"))]
      (let ((path (concat dir (if month
                                  (format "%04d-%02d-work-notes.org" (aref month 0) (aref month 1))
                                "notes.org"))))
        (expect (note-embeddings--date
                 (list "i" path 1 1 (note-embeddings-tests--dated title) "F"
                       (mapcar #'note-embeddings-tests--dated outline) nil nil created))
                :to-equal (or created
                              (aref title 1)
                              (seq-some (lambda (dated) (aref dated 1)) (reverse outline))
                              (and month (equal dir "/n/daily/")
                                   (format "%04d-%02d-01" (aref month 0) (aref month 1)))))))))

(defun note-embeddings-tests--http (body)
  "Return a buffer holding an HTTP response with BODY, as url.el leaves it."
  (let ((buffer (generate-new-buffer " *http*")))
    (with-current-buffer buffer
      (insert "HTTP/1.1 200 OK\nContent-Type: application/json\n\n")
      (setq-local url-http-end-of-headers (point-marker))
      (insert body))
    buffer))

(describe "note-embeddings--embed"
  (it "posts the model, the inputs, the dimensions, a keep-alive and num_ctx to Ollama"
    (let ((note-embeddings-model "m")
          (note-embeddings-dimensions 4)
          (note-embeddings-num-ctx 64)
          seen)
      (cl-letf (((symbol-function 'url-retrieve)
                 (lambda (url callback cbargs &rest flags)
                   (setq seen (list url callback cbargs flags url-request-method
                                    (json-parse-string url-request-data :object-type 'plist
                                                       :array-type 'list))))))
        (note-embeddings--embed '("a" "b") #'ignore))
      (expect seen :to-equal
              (list "http://localhost:11434/api/embed" #'note-embeddings--embedded
                    (list #'ignore) '(t t) "POST"
                    '(:model "m" :input ("a" "b") :dimensions 4 :keep_alive "5m"
                      :options (:num_ctx 64))))))

  (it "sends any inputs, dimensions and num_ctx as they are"
    (tc/checking "request round trip" 100
        [inputs (gen/list note-embeddings-tests--text-gen)
         dimensions (gen/choose 1 4096)
         num-ctx (gen/choose 1 131072)]
      (let* ((note-embeddings-model "m")
             (note-embeddings-dimensions dimensions)
             (note-embeddings-num-ctx num-ctx)
             (sent (json-parse-string (note-embeddings--request inputs)
                                      :object-type 'plist :array-type 'list)))
        (expect (plist-get sent :input) :to-equal inputs)
        (expect (plist-get sent :dimensions) :to-equal dimensions)
        (expect (plist-get (plist-get sent :options) :num_ctx) :to-equal num-ctx)))))

(defun note-embeddings-tests--respond (status body)
  "Run `note-embeddings--embedded' on a response holding BODY, with STATUS.
Return what its callback got."
  (let ((buffer (note-embeddings-tests--http body))
        (got 'never-called))
    (with-current-buffer buffer
      (note-embeddings--embedded status (lambda (&rest args) (setq got args))))
    (expect (buffer-live-p buffer) :to-be nil)
    got))

(describe "note-embeddings--embedded"
  (it "hands the vectors to the callback and kills the response"
    (expect (note-embeddings-tests--respond nil "{\"embeddings\":[[0.5,-0.5],[1,0]]}")
            :to-equal '([[0.5 -0.5] [1 0]])))

  (it "hands over Ollama's error"
    (expect (note-embeddings-tests--respond nil "{\"error\":\"model not found\"}")
            :to-equal '(nil (error "Ollama: model not found"))))

  (it "says so when the answer holds no vectors"
    (expect (note-embeddings-tests--respond nil "{}")
            :to-equal '(nil (error "Ollama: no embeddings"))))

  (it "hands over a failed request"
    (expect (note-embeddings-tests--respond '(:error (error connection-failed)) "")
            :to-equal '(nil (error connection-failed))))

  (it "lets an error of the callback through"
    (let ((buffer (note-embeddings-tests--http "{\"embeddings\":[[1]]}")))
      (expect (with-current-buffer buffer
                (note-embeddings--embedded nil (lambda (&rest _) (error "Callback broke"))))
              :to-throw 'error '("Callback broke")))))

(describe "note-embeddings--embed-now"
  (it "posts to Ollama and returns the vectors it answers with"
    (let ((seen nil))
      (cl-letf (((symbol-function 'url-retrieve-synchronously)
                 (lambda (&rest args)
                   (setq seen (cons url-request-method args))
                   (note-embeddings-tests--http "{\"embeddings\":[[1,2]]}"))))
        (expect (note-embeddings--embed-now '("a")) :to-equal [[1 2]]))
      (expect seen :to-equal '("POST" "http://localhost:11434/api/embed" t t 600))))

  (it "signals when Ollama does not answer"
    (cl-letf (((symbol-function 'url-retrieve-synchronously) #'ignore))
      (expect (note-embeddings--embed-now '("a")) :to-throw 'error '("Ollama did not answer")))))

;;; Vectors

(defconst note-embeddings-tests--vector-gen
  (gen/fmap (lambda (parts) (vconcat (mapcar (lambda (n) (/ n 1000.0)) parts)))
            (gen/not-empty (gen/list (gen/choose -1000 1000))))
  "Generator of float vectors with parts from -1 to 1.")

(defun note-embeddings-tests--sum-abs (vector)
  "Return the sum of the absolute parts of VECTOR."
  (seq-reduce (lambda (sum x) (+ sum (abs x))) vector 0.0))

(describe "note-embeddings--quantize"
  (it "stores each part as a byte over the largest part's 127th"
    (pcase-let ((`(,bytes . ,scale) (note-embeddings--quantize [0.5 -0.5 0.25 0.0])))
      (expect (append bytes nil) :to-equal '(255 1 192 128))
      (expect scale :to-equal (/ 0.5 127))
      (expect (multibyte-string-p bytes) :to-be nil)))

  (it "keeps a zero vector at the offset, with a unit step"
    (expect (append (car (note-embeddings--quantize [0.0 0.0])) nil) :to-equal '(128 128))
    (expect (cdr (note-embeddings--quantize [0.0 0.0])) :to-equal 1.0))

  (it "comes back from SQLite byte for byte"
    (let ((db (sqlite-open)))
      (unwind-protect
          (progn
            (sqlite-execute db "CREATE TABLE t (v BLOB)")
            (tc/checking "blob round trip" 100
                [vector note-embeddings-tests--vector-gen]
              (let ((bytes (car (note-embeddings--quantize vector))))
                (sqlite-execute db "DELETE FROM t")
                (sqlite-execute db "INSERT INTO t VALUES (?)" (list bytes))
                (let ((back (caar (sqlite-select db "SELECT v FROM t"))))
                  (expect (multibyte-string-p back) :to-be nil)
                  (expect (append back nil) :to-equal (append bytes nil))))))
        (sqlite-close db)))))

(describe "note-embeddings--score"
  (it "scores a query against stored vectors as their dot product"
    (expect (note-embeddings--score
             (note-embeddings--query-vector [1.0 0.0])
             (list (list 7 (cdr (note-embeddings--quantize [0.5 0.5]))
                         (car (note-embeddings--quantize [0.5 0.5])))))
            :to-equal '((0.5 . 7))))

  (it "leaves out a vector of another length"
    (expect (note-embeddings--score (note-embeddings--query-vector [1.0 0.0])
                                    (list (list 1 1.0 (unibyte-string 128 128 128))))
            :to-equal nil))

  (it "stays within the rounding of both vectors of the dot product"
    (tc/checking "dot product" 200
        [[a b] (gen/bind note-embeddings-tests--vector-gen
                         (lambda (a)
                           (gen/fmap (lambda (b) (list a b))
                                     (gen/fmap (lambda (parts)
                                                 (vconcat (mapcar (lambda (n) (/ n 1000.0)) parts)))
                                               (gen/vector (gen/choose -1000 1000)
                                                           (length a) (length a))))))]
      (let* ((stored (note-embeddings--quantize b))
             (score (car (car (note-embeddings--score (note-embeddings--query-vector a)
                                                     (list (list 1 (cdr stored) (car stored)))))))
             (step-a (/ (seq-reduce (lambda (top x) (max top (abs x))) a 0.0) 127))
             (step-b (/ (seq-reduce (lambda (top x) (max top (abs x))) b 0.0) 127))
             (bound (+ (* step-b 0.5 (note-embeddings-tests--sum-abs a))
                       (* step-a 0.5 (note-embeddings-tests--sum-abs b))
                       (* (length a) step-a step-b 0.25)
                       1e-9)))
        (expect (<= (abs (- score (cl-reduce #'+ (cl-mapcar #'* a b)))) bound) :to-be t)))))

;;; Database

(defvar note-embeddings-tests--dir nil
  "Directory of the files of the running spec.")

(defun note-embeddings-tests--vulpea-db (rows)
  "Return a Vulpea database file holding ROWS, as emacsql prints them.
ROWS are (ID PATH LEVEL POS TITLE FILE-TITLE OUTLINE TAGS ALIASES CREATED)
with TAGS and ALIASES as lists; CREATED may be left out."
  (let* ((file (expand-file-name "vulpea.db" note-embeddings-tests--dir))
         (db (sqlite-open file)))
    (unwind-protect
        (progn
          (sqlite-execute db "DROP TABLE IF EXISTS notes")
          (sqlite-execute db (concat "CREATE TABLE notes (id NOT NULL PRIMARY KEY, path NOT NULL,"
                                     " level NOT NULL, pos NOT NULL, title NOT NULL,"
                                     " file_title, outline_path, tags, aliases, created_at)"))
          (dolist (row rows file)
            (pcase-let ((`(,id ,path ,level ,pos ,title ,file-title ,outline ,tags ,aliases ,created) row))
              (sqlite-execute
               db "INSERT INTO notes VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
               (list (prin1-to-string id) (prin1-to-string path) level pos
                     (prin1-to-string title)
                     (and file-title (prin1-to-string file-title))
                     (and outline (prin1-to-string outline))
                     (prin1-to-string (if tags (json-serialize (vconcat tags)) "null"))
                     (prin1-to-string (if aliases (json-serialize (vconcat aliases)) "null"))
                     (and created (prin1-to-string created)))))))
      (sqlite-close db))))

(defun note-embeddings-tests--write (name text)
  "Write TEXT into the file NAME of the spec's directory; return its path."
  (let ((file (expand-file-name name note-embeddings-tests--dir)))
    (with-temp-file file (insert text))
    file))

(defun note-embeddings-tests--fake-embed (calls)
  "Return an embed function that records its documents in the symbol CALLS.
A document's vector is its length and its count of the letter e."
  (lambda (documents)
    (set calls (append (symbol-value calls) documents))
    (vconcat (mapcar (lambda (document)
                       (vector (float (length document))
                               (float (cl-count ?e document))))
                     documents))))

(defun note-embeddings-tests--select (query)
  "Return the rows QUERY selects from the spec's index.
They are read through a connection of their own, which sees only what was
committed."
  (let ((db (sqlite-open (expand-file-name "index.db" note-embeddings-tests--dir))))
    (unwind-protect
        (sqlite-select db query)
      (sqlite-close db))))

(defun note-embeddings-tests--rows (_db)
  "Return (ID PATH POS TITLE CONTEXT BYTES) of each committed note in the index."
  (mapcar (lambda (row) (append (butlast row) (list (length (car (last row))))))
          (note-embeddings-tests--select
           "SELECT id, path, pos, title, context, vec FROM notes ORDER BY id")))

(defun note-embeddings-tests--meta ()
  "Return the committed (KEY VALUE) rows of the index's meta table, by key."
  (note-embeddings-tests--select "SELECT key, value FROM meta ORDER BY key"))

(defun note-embeddings-tests--headings (name count)
  "Write a file NAME of COUNT heading notes; return their Vulpea rows."
  (let ((file (note-embeddings-tests--write
               name (mapconcat (lambda (k) (format "* H%d\n:PROPERTIES:\n:ID: h%d\n:END:\nbody %d\n" k k k))
                               (number-sequence 1 count) ""))))
    (with-temp-buffer
      (insert-file-contents file)
      (mapcar (lambda (k)
                (goto-char (point-min))
                (search-forward (format "* H%d\n" k))
                (list (format "h%d" k) file 1 (match-beginning 0) (format "H%d" k) "F" nil nil nil))
              (number-sequence 1 count)))))

(describe "note-embeddings index"
  :var (db)
  (before-each
    (setq note-embeddings-tests--dir (file-name-as-directory (make-temp-file "ne-specs" t))
          db (note-embeddings--open (expand-file-name "index.db" note-embeddings-tests--dir))))
  (after-each
    (sqlite-close db)
    (delete-directory note-embeddings-tests--dir t))

  (describe "note-embeddings--open"
    (it "makes the directory, and reads alongside the worker's writes"
      (let ((nested (note-embeddings--open (expand-file-name "a/b/index.db" note-embeddings-tests--dir))))
        (unwind-protect
            (expect (list (sqlite-select nested "PRAGMA journal_mode")
                          (sqlite-select nested "PRAGMA busy_timeout"))
                    :to-equal '((("wal")) ((10000))))
          (sqlite-close nested))))

    (it "adds the meta table, the sections table, and the tags, lead and date columns to an index that lacks them"
      (let* ((file (expand-file-name "old.db" note-embeddings-tests--dir))
             (old (sqlite-open file)))
        (sqlite-execute old (concat "CREATE TABLE notes (id TEXT PRIMARY KEY, path TEXT NOT NULL,"
                                    " pos INTEGER NOT NULL, title TEXT NOT NULL,"
                                    " context TEXT NOT NULL, hash TEXT NOT NULL,"
                                    " scale REAL NOT NULL, vec BLOB NOT NULL)"))
        (sqlite-execute old "INSERT INTO notes VALUES ('a', '/n/a.org', 1, 'A', '', 'h', 1.0, x'80')")
        (sqlite-close old)
        (dolist (_ '(1 2))
          (let ((reopened (note-embeddings--open file)))
            (unwind-protect
                (expect (list (sqlite-select reopened "SELECT id, tags, lead, date FROM notes")
                              (sqlite-select reopened "SELECT count(*) FROM meta")
                              (sqlite-select reopened "SELECT count(*) FROM sections"))
                        :to-equal '((("a" "[]" "" nil)) ((0)) ((0))))
              (sqlite-close reopened))))))

    (it "adds the lead and date columns to an index that has tags already, and the date to one with a lead"
      (let* ((file (expand-file-name "tagged.db" note-embeddings-tests--dir))
             (old (sqlite-open file)))
        (sqlite-execute old (concat "CREATE TABLE notes (id TEXT PRIMARY KEY, path TEXT NOT NULL,"
                                    " pos INTEGER NOT NULL, title TEXT NOT NULL,"
                                    " context TEXT NOT NULL, hash TEXT NOT NULL,"
                                    " scale REAL NOT NULL, vec BLOB NOT NULL,"
                                    " tags TEXT NOT NULL DEFAULT '[]')"))
        (sqlite-execute old "INSERT INTO notes VALUES ('a', '/n/a.org', 1, 'A', '', 'h', 1.0, x'80', '[\"x\"]')")
        (sqlite-close old)
        (let ((reopened (note-embeddings--open file)))
          (unwind-protect
              (expect (sqlite-select reopened "SELECT id, tags, lead, date FROM notes")
                      :to-equal '(("a" "[\"x\"]" "" nil)))
            (sqlite-close reopened)))
        (let ((led (sqlite-open file)))
          (sqlite-execute led "ALTER TABLE notes DROP COLUMN date")
          (sqlite-execute led "UPDATE notes SET lead = 'first'")
          (sqlite-close led))
        (let ((reopened (note-embeddings--open file)))
          (unwind-protect
              (expect (sqlite-select reopened "SELECT id, lead, date FROM notes")
                      :to-equal '(("a" "first" nil)))
            (sqlite-close reopened))))))

  (describe "note-embeddings--tags"
    (it "writes the tags of a note as a JSON array, none as an empty one"
      (expect (note-embeddings--tags '("a" "/n/a.org" 0 1 "A" "A" nil ("work" "q_a") nil))
              :to-equal "[\"work\",\"q_a\"]")
      (expect (note-embeddings--tags '("a" "/n/a.org" 0 1 "A" "A" nil nil nil)) :to-equal "[]"))

    (it "keeps any tags through JSON"
      (tc/checking "tags round trip" 100
          [tags (gen/list gen/string)]
        (expect (json-parse-string (note-embeddings--tags (list "a" "/n/a.org" 0 1 "A" "A" nil tags))
                                   :array-type 'list)
                :to-equal tags))))

  (describe "note-embeddings--write-meta"
    (it "records any model, dimensions, num_ctx and url, each with its type"
      (tc/checking "meta round trip" 100
          [model (gen/one-of (list gen/string-alphanumeric (gen/fmap #'number-to-string gen/nat)))
           dimensions (gen/choose 1 4096)
           num-ctx (gen/choose 1 131072)
           url (gen/fmap (lambda (host) (concat "http://" host ":11434")) gen/string-alphanumeric)]
        (let ((note-embeddings-model model)
              (note-embeddings-dimensions dimensions)
              (note-embeddings-num-ctx num-ctx)
              (note-embeddings-ollama-url url)
              (note-embeddings-models (list (list model :query "q:%s" :document "%s\n%s"))))
          (note-embeddings--write-meta db)
          (expect (sqlite-select db "SELECT key, value FROM meta ORDER BY key")
                  :to-equal `(("dimensions" ,dimensions) ("model" ,model) ("num_ctx" ,num-ctx)
                              ("query" "q:%s") ("url" ,url)))))))

  (describe "note-embeddings--store"
    (it "keeps the note's tags as a JSON array, its first lines and its date"
      (let ((note-embeddings-dimensions 2))
        (note-embeddings--store db (list (list "s" "/n/a.org" 1 10 "S" "A" nil '("work")) "" "h" "one\ntwo")
                                [1.0 0.0])
        (note-embeddings--store db (list (list "t" "/n/a.org" 1 20 "T" "A" '("2024-05-06 Monday") nil)
                                         "" "h" "")
                                [1.0 0.0])
        (expect (sqlite-select db "SELECT id, tags, lead, date FROM notes ORDER BY id")
                :to-equal '(("s" "[\"work\"]" "one\ntwo" nil) ("t" "[]" "" "2024-05-06")))))

    (it "replaces what it holds for a note"
      (let ((note-embeddings-dimensions 2))
        (note-embeddings--store db (list (list "s" "/n/a.org" 1 10 "Old 2020-01-02" "A" nil) "" "h1" "old")
                                [1.0 0.0])
        (note-embeddings--store db (list (list "s" "/n/b.org" 2 20 "New" "B" '("Top")) "" "h2" "new")
                                [0.0 1.0])
        (expect (sqlite-select db "SELECT id, path, pos, title, context, lead, date, hash, scale FROM notes")
                :to-equal `(("s" "/n/b.org" 20 "New" "B > Top" "new" nil "h2" ,(/ 1.0 127))))
        (expect (append (caar (sqlite-select db "SELECT vec FROM notes")) nil)
                :to-equal '(128 255)))))

  (describe "note-embeddings--vulpea-notes"
    (it "waits for Vulpea's write to end instead of failing on its lock"
      (let* ((file (note-embeddings-tests--vulpea-db
                    '(("a" "/n/x.org" 0 1 "X" "X" nil nil nil))))
             (writer (make-process
                      :name "ne-spec-writer" :buffer (generate-new-buffer " *ne-spec-writer*")
                      :connection-type 'pipe :sentinel #'ignore
                      :command (list (expand-file-name invocation-name invocation-directory)
                                     "-Q" "--batch" "--init-directory" note-embeddings-tests--dir
                                     "--eval"
                                     (format "%S" `(let ((db (sqlite-open ,file)))
                                                     (sqlite-execute db "BEGIN EXCLUSIVE")
                                                     (message "locked")
                                                     (sleep-for 0.4)
                                                     (sqlite-execute db "COMMIT")))))))
        (unwind-protect
            (progn
              (accept-process-output-until
               (lambda () (with-current-buffer (process-buffer writer)
                            (string-search "locked" (buffer-string)))))
              (expect (mapcar #'car (note-embeddings--vulpea-notes file)) :to-equal '("a")))
          (accept-process-output-until (lambda () (not (process-live-p writer))))
          (kill-buffer (process-buffer writer)))))

    (it "never makes a database where Vulpea has none"
      (let ((missing (expand-file-name "missing.db" note-embeddings-tests--dir)))
        (expect (note-embeddings--vulpea-notes missing)
                :to-throw 'error (list (concat "Cannot read the Vulpea database " missing)))
        (expect (file-exists-p missing) :to-be nil)))

    (it "reads the printed values, the outline, the JSON tags and aliases, and the CREATED date"
      (expect (note-embeddings--vulpea-notes
               (note-embeddings-tests--vulpea-db
                '(("a" "/n/x.org" 0 1 "X" "X" nil ("work") ("Ex" "Why \"so\"") "2021-02-12")
                  ("b" "/n/x.org" 2 40 "B" "X" ("Top") nil nil))))
              :to-equal '(("a" "/n/x.org" 0 1 "X" "X" nil ("work") ("Ex" "Why \"so\"") "2021-02-12")
                          ("b" "/n/x.org" 2 40 "B" "X" ("Top") nil nil nil)))))

  (describe "note-embeddings--sync"
    :var (file notes calls)
    (before-each
      (setq file (note-embeddings-tests--write
                  "x.org" ":PROPERTIES:\n:ID: a\n:END:\n#+title: X\nintro\n* Top\n:PROPERTIES:\n:ID: b\n:END:\nbee text\n")
            notes (list (list "a" file 0 1 "X" "X" nil nil nil)
                        (list "b" file 1 (with-temp-buffer
                                           (insert-file-contents file)
                                           (search-forward "* Top")
                                           (match-beginning 0))
                              "Top" "X" nil '("work") nil))
            calls (make-symbol "calls"))
      (set calls nil))

    (it "embeds every note, then only the notes whose text changed"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s"))))
        (expect (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
                :to-equal 2)
        (expect (note-embeddings-tests--rows db)
                :to-equal `(("a" ,file 1 "X" "" 2) ("b" ,file ,(nth 3 (cadr notes)) "Top" "X" 2)))
        (set calls nil)
        (expect (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
                :to-equal 0)
        (expect (symbol-value calls) :to-equal nil)
        (note-embeddings-tests--write
         "x.org" ":PROPERTIES:\n:ID: a\n:END:\n#+title: X\nintro\n* Top\n:PROPERTIES:\n:ID: b\n:END:\nbee text, more\n")
        (expect (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
                :to-equal 1)
        (expect (symbol-value calls) :to-equal '("X > Top\nwork\nbee text, more"))
        (expect (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
                :to-equal 0)))

    (it "embeds only the changed notes of the files it is given"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s")))
            (other (note-embeddings-tests--write "y.org" ":PROPERTIES:\n:ID: c\n:END:\n#+title: Y\nsea\n")))
        (note-embeddings--sync db (append notes (list (list "c" other 0 1 "Y" "Y" nil nil nil)))
                               nil (note-embeddings-tests--fake-embed calls))
        (set calls nil)
        (note-embeddings-tests--write
         "x.org" ":PROPERTIES:\n:ID: a\n:END:\n#+title: X\nintro\n* Top\n:PROPERTIES:\n:ID: b\n:END:\nbee text, more\n")
        (note-embeddings-tests--write "y.org" ":PROPERTIES:\n:ID: c\n:END:\n#+title: Y\nsea, more\n")
        (expect (note-embeddings--sync db (append notes (list (list "c" other 0 1 "Y" "Y" nil nil nil)))
                                       (list other) (note-embeddings-tests--fake-embed calls))
                :to-equal 1)
        (expect (symbol-value calls) :to-equal '("Y\nsea, more"))))

    (it "keeps each note's sections, and rewrites only those of the files it is given"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s")))
            (other (note-embeddings-tests--write "y.org" ":PROPERTIES:\n:ID: c\n:END:\n#+title: Y\nsea\n"))
            (sections "SELECT id, path, pos, heading, text FROM sections ORDER BY path, pos"))
        (note-embeddings--sync db (append notes (list (list "c" other 0 1 "Y" "Y" nil nil nil)))
                               nil (note-embeddings-tests--fake-embed calls))
        (expect (note-embeddings-tests--select sections)
                :to-equal `(("a" ,file 1 "" "X\nintro") ("b" ,file ,(nth 3 (cadr notes)) "Top" "Top\nbee text")
                            ("c" ,other 1 "" "Y\nsea")))
        (note-embeddings-tests--write
         "x.org" ":PROPERTIES:\n:ID: a\n:END:\n#+title: X\nintro\n* Top\n:PROPERTIES:\n:ID: b\n:END:\nbee text, more\n")
        (note-embeddings-tests--write "y.org" ":PROPERTIES:\n:ID: c\n:END:\n#+title: Y\nsea, more\n")
        (note-embeddings--sync db (append notes (list (list "c" other 0 1 "Y" "Y" nil nil nil)))
                               (list other) (note-embeddings-tests--fake-embed calls))
        (expect (note-embeddings-tests--select "SELECT id, text FROM sections WHERE sections MATCH 'more'")
                :to-equal '(("c" "Y\nsea, more")))))

    (it "drops the sections of a file whose notes are gone, on a file sync and a full one"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s")))
            (other (note-embeddings-tests--write "y.org" ":PROPERTIES:\n:ID: c\n:END:\n#+title: Y\nsea\n")))
        (note-embeddings--sync db (append notes (list (list "c" other 0 1 "Y" "Y" nil nil nil)))
                               nil (note-embeddings-tests--fake-embed calls))
        (note-embeddings--sync db notes (list other) (note-embeddings-tests--fake-embed calls))
        (expect (note-embeddings-tests--select "SELECT DISTINCT id FROM sections ORDER BY id")
                :to-equal '(("a") ("b")))
        (note-embeddings--sync db (list (car notes)) nil (note-embeddings-tests--fake-embed calls))
        (expect (note-embeddings-tests--select "SELECT DISTINCT id FROM sections ORDER BY id")
                :to-equal '(("a")))))

    (it "embeds sixteen notes a call and reports each call's progress"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s")))
            (sizes nil)
            (progress nil))
        (spy-on 'message :and-call-fake (lambda (format &rest args)
                                          (push (apply #'format format args) progress)))
        (expect (note-embeddings--sync db (note-embeddings-tests--headings "many.org" 20) nil
                                       (lambda (documents)
                                         (push (length documents) sizes)
                                         (vconcat (mapcar (lambda (_) [1.0 0.0]) documents))))
                :to-equal 20)
        (expect (reverse sizes) :to-equal '(16 4))
        (expect (reverse progress)
                :to-equal '("note-embeddings: 16 of 20 notes embedded"
                            "note-embeddings: 20 of 20 notes embedded"))))

    (it "leaves the index as it was when an update fails midway"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s")
                                      ("n" :query "r:%s" :document "%s\n%s"))))
        (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
        ;; b with no title breaks its update, after the new model's record and a's removal
        (let ((note-embeddings-model "n"))
          (expect (note-embeddings--sync db (list (append (seq-take (cadr notes) 4) '(nil)
                                                          (nthcdr 5 (cadr notes))))
                                         nil (note-embeddings-tests--fake-embed calls))
                  :to-throw 'sqlite-error))
        (expect (mapcar #'car (note-embeddings-tests--rows db)) :to-equal '("a" "b"))
        (expect (assoc "model" (note-embeddings-tests--meta)) :to-equal '("model" "m"))))

    (it "records how its vectors are made, and records it again for another model"
      (let ((note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s")
                                      ("n" :query "r:%s" :document "%s\n%s")))
            (note-embeddings-dimensions 2)
            (note-embeddings-num-ctx 64)
            (note-embeddings-ollama-url "http://ollama.test"))
        (let ((note-embeddings-model "m"))
          (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls)))
        (expect (note-embeddings-tests--meta)
                :to-equal '(("dimensions" 2) ("model" "m") ("num_ctx" 64) ("query" "q:%s")
                            ("url" "http://ollama.test")))
        (let ((note-embeddings-model "n") (note-embeddings-dimensions 3) (note-embeddings-num-ctx 128))
          (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls)))
        (expect (note-embeddings-tests--meta)
                :to-equal '(("dimensions" 3) ("model" "n") ("num_ctx" 128) ("query" "r:%s")
                            ("url" "http://ollama.test")))))

    (it "fails without a record for a model that has no query format"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :document "%s\n%s"))))
        (expect (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
                :to-throw 'sqlite-error)
        (expect (note-embeddings-tests--select "SELECT count(*) FROM meta") :to-equal '((0)))))

    (it "keeps the tags and the first lines of each note, and fills missing ones without embedding"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s"))))
        (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
        (expect (note-embeddings-tests--select "SELECT id, tags, lead FROM notes ORDER BY id")
                :to-equal '(("a" "[]" "intro") ("b" "[\"work\"]" "bee text")))
        (sqlite-execute db "UPDATE notes SET tags = '[]', lead = ''")
        (set calls nil)
        (expect (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
                :to-equal 0)
        (expect (symbol-value calls) :to-equal nil)
        (expect (note-embeddings-tests--select "SELECT id, tags, lead FROM notes ORDER BY id")
                :to-equal '(("a" "[]" "intro") ("b" "[\"work\"]" "bee text")))))

    (it "keeps each note's date, and fills missing ones without embedding"
      (make-directory (expand-file-name "daily" note-embeddings-tests--dir))
      (let* ((note-embeddings-model "m") (note-embeddings-dimensions 2)
             (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s")))
             (daily (note-embeddings-tests--write
                     "daily/2021-03-journal.org"
                     (concat ":PROPERTIES:\n:ID: m\n:END:\n#+title: March 2021 journal\n"
                             "* 2021-03-04 Thursday\n:PROPERTIES:\n:ID: d\n:CREATED: [2021-03-05]\n:END:\nshop\n"
                             "** Tire shop\n:PROPERTIES:\n:ID: t\n:END:\nquote\n")))
             (pos (lambda (heading)
                    (with-temp-buffer
                      (insert-file-contents daily)
                      (search-forward heading)
                      (match-beginning 0))))
             (all (append notes
                          (list (list "m" daily 0 1 "March 2021 journal" "March 2021 journal" nil nil nil)
                                (list "d" daily 1 (funcall pos "* 2021") "2021-03-04 Thursday"
                                      "March 2021 journal" nil nil nil "2021-03-05")
                                (list "t" daily 2 (funcall pos "** Tire") "Tire shop"
                                      "March 2021 journal" '("2021-03-04 Thursday") nil nil))))
             (dates '(("a" nil) ("b" nil) ("d" "2021-03-05") ("m" "2021-03-01") ("t" "2021-03-04"))))
        (note-embeddings--sync db all nil (note-embeddings-tests--fake-embed calls))
        (expect (note-embeddings-tests--select "SELECT id, date FROM notes ORDER BY id") :to-equal dates)
        (sqlite-execute db "UPDATE notes SET date = NULL")
        (set calls nil)
        (expect (note-embeddings--sync db all nil (note-embeddings-tests--fake-embed calls)) :to-equal 0)
        (expect (symbol-value calls) :to-equal nil)
        (expect (note-embeddings-tests--select "SELECT id, date FROM notes ORDER BY id") :to-equal dates)))

    (it "keeps a batch whole or not at all"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s"))))
        (expect (note-embeddings--sync db notes nil (lambda (_) [[1.0 0.0] ["bad" 0.0]]))
                :to-throw 'wrong-type-argument)
        (expect (note-embeddings-tests--rows db) :to-equal nil)))

    (it "moves a note whose position changed without embedding it again"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s"))))
        (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
        (set calls nil)
        (note-embeddings-tests--write
         "x.org" ":PROPERTIES:\n:ID: a\n:END:\n#+title: X\nintro\n# a comment\n* Top\n:PROPERTIES:\n:ID: b\n:END:\nbee text\n")
        (expect (note-embeddings--sync db (list (car notes)
                                                (append (seq-take (cadr notes) 3)
                                                        (list (+ 12 (nth 3 (cadr notes))))
                                                        (nthcdr 4 (cadr notes))))
                                       nil (note-embeddings-tests--fake-embed calls))
                :to-equal 0)
        (expect (nth 2 (cadr (note-embeddings-tests--rows db)))
                :to-equal (+ 12 (nth 3 (cadr notes))))))

    (it "embeds everything again for another model"
      (let ((note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s") ("n" :query "r:%s" :document "%s\n%s")))
            (note-embeddings-dimensions 2))
        (let ((note-embeddings-model "m"))
          (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls)))
        (let ((note-embeddings-model "n"))
          (expect (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
                  :to-equal 2))))

    (it "drops notes gone from Vulpea, within the files it is given"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s")))
            (other (note-embeddings-tests--write "y.org" ":PROPERTIES:\n:ID: c\n:END:\n#+title: Y\n")))
        (note-embeddings--sync db (append notes (list (list "c" other 0 1 "Y" "Y" nil nil nil)))
                               nil (note-embeddings-tests--fake-embed calls))
        (note-embeddings--sync db (list (car notes)) (list other)
                               (note-embeddings-tests--fake-embed calls))
        (expect (mapcar #'car (note-embeddings-tests--rows db)) :to-equal '("a" "b"))
        (note-embeddings--sync db (list (car notes)) nil (note-embeddings-tests--fake-embed calls))
        (expect (mapcar #'car (note-embeddings-tests--rows db)) :to-equal '("a"))))

    (it "leaves out the notes of a file it cannot read"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s"))))
        (expect (note-embeddings--sync db (list (list "z" "/no/such.org" 0 1 "Z" "Z" nil nil nil))
                                       nil (note-embeddings-tests--fake-embed calls))
                :to-equal 0))))

  (describe "note-embeddings-worker"
    (it "syncs the index the job names and says how many notes it embedded"
      (let* ((file (note-embeddings-tests--write "w.org" ":PROPERTIES:\n:ID: w\n:END:\n#+title: W\nwords\n"))
             (vulpea (note-embeddings-tests--vulpea-db (list (list "w" file 0 1 "W" "W" nil nil nil))))
             (index (expand-file-name "worker.db" note-embeddings-tests--dir))
             (command-line-args-left
              (list (prin1-to-string (list :database index :vulpea vulpea :files nil
                                           :model "qwen3-embedding:0.6b" :dimensions 2
                                           :num-ctx 64 :url "http://ollama.test"))))
             (seen nil))
        (cl-letf (((symbol-function 'note-embeddings--embed-now)
                   (lambda (documents)
                     (setq seen (list note-embeddings-ollama-url note-embeddings-dimensions
                                      note-embeddings-num-ctx documents))
                     (vconcat (mapcar (lambda (_) [1.0 0.0]) documents)))))
          (expect (with-output-to-string (note-embeddings-worker)) :to-equal "embedded 1 notes\n"))
        (expect seen :to-equal '("http://ollama.test" 2 64 ("W\nwords")))
        (expect command-line-args-left :to-equal nil)
        (let ((index-db (sqlite-open index)))
          (unwind-protect
              (progn
                (expect (sqlite-select index-db "SELECT id, title FROM notes") :to-equal '(("w" "W")))
                (expect (sqlite-select index-db "SELECT key, value FROM meta ORDER BY key")
                        :to-equal `(("dimensions" 2) ("model" "qwen3-embedding:0.6b") ("num_ctx" 64)
                                    ("query" ,(plist-get (cdr (assoc "qwen3-embedding:0.6b"
                                                                     note-embeddings-models))
                                                         :query))
                                    ("url" "http://ollama.test"))))
            (sqlite-close index-db)))))))

;;; Index upkeep

(describe "note-embeddings--queue"
  :var (timers)
  (before-each
    (setq timers nil)
    (spy-on 'run-with-idle-timer :and-call-fake (lambda (&rest args) (push args timers) 'timer)))

  (it "gathers files, lets t stand for all, and arms one idle timer"
    (let ((note-embeddings--pending nil)
          (note-embeddings--timer nil)
          (note-embeddings--worker nil))
      (note-embeddings--queue '("/a.org"))
      (note-embeddings--queue '("/b.org" "/a.org"))
      (expect (sort (copy-sequence note-embeddings--pending) #'string<) :to-equal '("/a.org" "/b.org"))
      (note-embeddings--queue t)
      (note-embeddings--queue '("/c.org"))
      (expect note-embeddings--pending :to-be t)
      (expect timers :to-equal '((1 nil note-embeddings--start)))))

  (it "arms no timer while a worker runs"
    (let ((note-embeddings--pending nil)
          (note-embeddings--timer nil)
          (note-embeddings--worker 'running))
      (spy-on 'process-live-p :and-return-value t)
      (note-embeddings--queue '("/a.org"))
      (expect timers :to-equal nil))))

;; owned by vulpea, which the batch tier does not install
(defvar vulpea-db-location)

(describe "note-embeddings--vulpea-db"
  (it "loads Vulpea and returns where its database lives"
    (let ((vulpea-db-location "/v/vulpea.db"))
      (spy-on 'require)
      (expect (note-embeddings--vulpea-db) :to-equal "/v/vulpea.db")
      (expect 'require :to-have-been-called-with 'vulpea))))

(describe "note-embeddings--command"
  (it "runs this file's worker in a batch Emacs sandboxed beside the index"
    (let ((note-embeddings-database "/cache/note-embeddings.db")
          (note-embeddings-model "m")
          (note-embeddings-dimensions 8)
          (note-embeddings-num-ctx 16)
          (note-embeddings-ollama-url "http://o"))
      (cl-letf (((symbol-function 'note-embeddings--vulpea-db) (lambda () "/v.db")))
        (let ((command (note-embeddings--command '("/a.org"))))
          (expect (seq-take (cdr command) 8)
                  :to-equal (list "-Q" "--batch" "--init-directory" "/cache/note-embeddings/"
                                  "-l" note-embeddings--file "-f" "note-embeddings-worker"))
          (expect (read (car (last command)))
                  :to-equal '(:database "/cache/note-embeddings.db" :vulpea "/v.db"
                              :files ("/a.org") :model "m" :dimensions 8 :num-ctx 16
                              :url "http://o"))
          (expect (plist-get (read (car (last (note-embeddings--command t)))) :files)
                  :to-equal nil)))))

  (it "prints a job the worker reads back as it was, whatever the file names"
    (tc/checking "job round trip" 100
        [files (gen/list note-embeddings-tests--text-gen)
         num-ctx (gen/choose 1 131072)]
      (let ((note-embeddings-database "/cache/note-embeddings.db")
            (note-embeddings-num-ctx num-ctx))
        (cl-letf (((symbol-function 'note-embeddings--vulpea-db) (lambda () "/v.db")))
          (let ((job (read (car (last (note-embeddings--command files))))))
            (expect (plist-get job :files) :to-equal files)
            (expect (plist-get job :num-ctx) :to-equal num-ctx))))))

  (it "prints the whole job whatever the print limits are"
    (let ((note-embeddings-database "/cache/note-embeddings.db")
          (print-length 1)
          (print-level 1))
      (cl-letf (((symbol-function 'note-embeddings--vulpea-db) (lambda () "/v.db")))
        (expect (plist-get (read (car (last (note-embeddings--command '("/a.org" "/b.org"))))) :files)
                :to-equal '("/a.org" "/b.org"))))))

(describe "note-embeddings--start"
  (it "hands the pending files to a new worker"
    (let ((note-embeddings--pending '("/a.org"))
          (note-embeddings--timer 'timer)
          (note-embeddings--worker nil)
          (made nil))
      (cl-letf (((symbol-function 'note-embeddings--command) (lambda (files) (list "emacs" files)))
                ((symbol-function 'make-process)
                 (lambda (&rest args) (setq made args) 'process)))
        (note-embeddings--start)
        (expect (plist-get made :command) :to-equal '("emacs" ("/a.org")))
        (expect (plist-get made :name) :to-equal "note-embeddings")
        (expect (plist-get made :noquery) :to-be t)
        (expect (plist-get made :sentinel) :to-be #'note-embeddings--worker-done)
        (kill-buffer (plist-get made :buffer))
        (expect note-embeddings--worker :to-be 'process)
        (expect note-embeddings--pending :to-be nil)
        (expect note-embeddings--timer :to-be nil)))))

(defun note-embeddings-tests--finished (script)
  "Return a process that ran the shell SCRIPT to its end."
  (let ((process (make-process :name "ne-spec" :buffer (generate-new-buffer " *ne-spec*")
                               :command (list "sh" "-c" script)
                               :sentinel #'ignore)))
    (accept-process-output-until (lambda () (not (process-live-p process))))
    process))

(describe "note-embeddings--worker-done"
  (it "reports a failed worker with the end of its output, then runs what queued"
    (let* ((process (note-embeddings-tests--finished "echo boom; exit 3"))
           (note-embeddings--worker process)
           (note-embeddings--pending '("/b.org")))
      (spy-on 'message)
      (spy-on 'note-embeddings--start)
      (note-embeddings--worker-done process "exited abnormally with code 3\n")
      (expect 'message :to-have-been-called-with "Note index update failed: %s" "boom")
      (expect 'note-embeddings--start :to-have-been-called)
      (expect note-embeddings--worker :to-be nil)
      (expect (buffer-live-p (process-buffer process)) :to-be nil)))

  (it "quotes the last 400 characters of a long output"
    (let ((process (note-embeddings-tests--finished
                    "printf 'x%.0s' $(seq 1 500); echo; echo boom; exit 1"))
          (note-embeddings--pending nil))
      (spy-on 'message)
      (note-embeddings--worker-done process "exited abnormally\n")
      (expect (length (cadr (spy-calls-args-for 'message 0))) :to-equal 399)))

  (it "stays quiet about a worker that succeeded"
    (let ((process (note-embeddings-tests--finished "echo embedded 3 notes"))
          (note-embeddings--pending nil))
      (spy-on 'message)
      (note-embeddings--worker-done process "finished\n")
      (expect 'message :not :to-have-been-called))))

(describe "note-embeddings-db-updated-h"
  (it "queues a file only once the index exists"
    (let ((note-embeddings-database (make-temp-file "ne-index" nil ".db")))
      (unwind-protect
          (progn
            (spy-on 'note-embeddings--queue)
            (note-embeddings-db-updated-h "/a.org" 3)
            (expect 'note-embeddings--queue :to-have-been-called-with '("/a.org"))
            (delete-file note-embeddings-database)
            (note-embeddings-db-updated-h "/b.org" 1)
            (expect (spy-calls-count 'note-embeddings--queue) :to-equal 1))
        (ignore-errors (delete-file note-embeddings-database))))))

;;; Search

(defun note-embeddings-tests--index (notes)
  "Return an index database file holding NOTES, (ID TITLE VECTOR) lists."
  (let* ((file (make-temp-file "ne-search" nil ".db"))
         (db (note-embeddings--open file)))
    (unwind-protect
        (progn
          (seq-do-indexed (pcase-lambda (`(,id ,title ,vector) i)
                            (note-embeddings--store
                             db (list (list id (format "/n/%s.org" id) 0 (1+ i) title title nil)
                                      "" "hash" (format "%s lead" title))
                             vector))
                          notes)
          file)
      (sqlite-close db))))

(defmacro note-embeddings-tests--with-index (notes &rest body)
  "Run BODY against an index of NOTES, searches run to their end at once."
  (declare (indent 1))
  `(let* ((note-embeddings-database (note-embeddings-tests--index ,notes))
          (note-embeddings--db nil)
          (note-embeddings--search nil)
          (note-embeddings--generation 0))
     (unwind-protect
         (cl-letf (((symbol-function 'run-at-time)
                    (lambda (_time _repeat fn &rest args) (apply fn args) nil)))
           ,@body)
       (when note-embeddings--db (sqlite-close note-embeddings--db))
       (delete-file note-embeddings-database))))

(defvar note-embeddings-tests--steps nil
  "Timers of the search steps queued and not run yet, the oldest first.")

(defmacro note-embeddings-tests--with-steps (&rest body)
  "Run BODY with each search step queued until `note-embeddings-tests--run-steps'.
No step runs on its own, so no machine load can run two between checks."
  (declare (indent 0))
  `(let ((note-embeddings-tests--steps nil))
     ;; the queue stands in for `timer-list', which Emacs changes in place too
     (cl-letf (((symbol-function 'run-at-time)
                (lambda (_time _repeat fn &rest args)
                  (let ((timer (timer-create)))
                    (timer-set-function timer fn args)
                    (setq note-embeddings-tests--steps
                          (append note-embeddings-tests--steps (list timer)))
                    timer)))
               ((symbol-function 'cancel-timer)
                (lambda (timer)
                  (setq note-embeddings-tests--steps
                        (delq timer note-embeddings-tests--steps)))))
       ,@body)))

(defun note-embeddings-tests--run-steps (&optional predicate)
  "Run the queued steps in order until PREDICATE holds or none is left.
Return PREDICATE's value; without PREDICATE, run them all."
  ;; a step can queue the next one, so there is no sequence to map over
  (while (and (not (and predicate (funcall predicate)))
              note-embeddings-tests--steps)
    (let ((timer (pop note-embeddings-tests--steps)))
      (apply (timer--function timer) (timer--args timer))))
  (and predicate (funcall predicate)))

(defun note-embeddings-tests--add-sections (sections)
  "Write SECTIONS, (ID PATH POS HEADING TEXT) lists, into the spec's index."
  (let ((db (sqlite-open note-embeddings-database)))
    (unwind-protect
        (pcase-dolist (`(,id ,path ,pos ,heading ,text) sections)
          (sqlite-execute db (concat "INSERT INTO sections (text, id, path, pos, heading)"
                                     " VALUES (?, ?, ?, ?, ?)")
                          (list text id path pos heading)))
      (sqlite-close db))))

(defconst note-embeddings-tests--notes
  '(("tire" "Discount Tire" [0.9 0.1 0.0])
    ("car" "Car" [0.6 0.6 0.0])
    ("work" "Work" [0.1 0.2 0.9])
    ("dog" "Dog" [0.0 0.9 0.1]))
  "Notes of the search specs: id, title and vector.")

(describe "note-embeddings--db"
  (it "opens the index read-only, waiting at most 200 ms for a lock"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (expect (sqlite-select (note-embeddings--db) "PRAGMA busy_timeout") :to-equal '((200)))
      (expect (sqlite-execute (note-embeddings--db) "CREATE TABLE other (a)")
              :to-throw 'sqlite-error)
      (expect (note-embeddings--db) :to-be note-embeddings--db))))

(describe "note-embeddings--ready-p"
  (it "is true once the index holds a note"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (expect (note-embeddings--ready-p) :to-be-truthy)))

  (it "is false for an index without notes"
    (note-embeddings-tests--with-index nil
      (expect (note-embeddings--ready-p) :to-be nil)))

  (it "lets go of the database whose file is gone"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((db (note-embeddings--db)))
        (delete-file note-embeddings-database)
        (expect (note-embeddings--ready-p) :to-be nil)
        (expect note-embeddings--db :to-be nil)
        (expect (sqlite-select db "SELECT 1") :to-throw 'sqlite-error '("Database closed"))
        (with-temp-file note-embeddings-database)))))

(describe "note-embeddings--cancel"
  (it "stops the running search step"
    (let* ((timer (run-at-time 60 nil #'ignore))
           (note-embeddings--search timer))
      (note-embeddings--cancel)
      (expect (memq timer timer-list) :to-be nil)
      (expect note-embeddings--search :to-be nil))))

(describe "note-embeddings--terms"
  (it "quotes the longest words that are not common, each once"
    (expect (note-embeddings--terms "repro attempt has missed things")
            :to-equal '("\"attempt\"" "\"missed\"" "\"things\"" "\"repro\""))
    (expect (note-embeddings--terms "Tire tire TIRE") :to-equal '("\"tire\"")))

  (it "gives nothing for text without a word worth ranking by"
    (expect (note-embeddings--terms "the and of a") :to-be nil)
    (expect (note-embeddings--terms "?! --") :to-be nil)
    (expect (note-embeddings--terms "") :to-be nil))

  (it "keeps at most so many words, the longest"
    (let ((note-embeddings-words 2))
      (expect (note-embeddings--terms "bb ccc dddd e") :to-equal '("\"dddd\"" "\"ccc\""))))

  (it "quotes only words of the text, none common, each once and at most so many"
    (tc/checking "terms" 200
        [text note-embeddings-tests--text-gen]
      (let ((words (split-string (downcase text) "[^[:alnum:]]+" t))
            (quoted (mapcar (lambda (term) (string-trim term "\"" "\""))
                            (note-embeddings--terms text))))
        (expect (seq-remove (lambda (word) (and (member word words)
                                                (not (member word note-embeddings--stop-words))))
                            quoted)
                :to-equal nil)
        (expect (seq-uniq quoted) :to-equal quoted)
        (expect (<= (length quoted) note-embeddings-words) :to-be t))))

  (it "gives FTS5 a query it accepts for each word, whatever the text"
    (let ((db (sqlite-open)))
      (unwind-protect
          (progn
            (sqlite-execute db (concat "CREATE VIRTUAL TABLE t USING fts5(text,"
                                       " tokenize = 'porter unicode61 remove_diacritics 2')"))
            (sqlite-execute db "INSERT INTO t (text) VALUES ('some words')")
            (tc/checking "fts5 accepts" 200
                [text note-embeddings-tests--text-gen]
              (dolist (term (note-embeddings--terms text))
                (expect (length (sqlite-select db "SELECT count(*) FROM t WHERE t MATCH ?"
                                               (list term)))
                        :to-equal 1))))
        (sqlite-close db)))))

(defun note-embeddings-tests--word-hits (text excluded)
  "Run the word steps of TEXT at once; return `note-embeddings--word-hits' of EXCLUDED."
  (note-embeddings--clear-words)
  (mapc #'note-embeddings--add-scores (note-embeddings--terms text))
  (note-embeddings--word-hits excluded))

(describe "note-embeddings--word-hits"
  (it "ranks the notes by their best section, each once, and leaves out the excluded one"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections
       '(("dog" "/n/dog.org" 4 "" "Dog\nwalks")
         ("dog" "/n/dog.org" 40 "Vet" "Vet\nthe dog limps, a vet visit for the limping dog")
         ("car" "/n/car.org" 2 "" "Car\nthe dog rides in the car")
         ("work" "/n/work.org" 3 "" "Work\nnothing")))
      (let ((hits (note-embeddings-tests--word-hits "dog vet limping" nil)))
        (expect (mapcar (lambda (hit) (take 3 hit)) hits) :to-equal '(("dog" 40 "Vet") ("car" 2 "")))
        (expect (< (nth 3 (car hits)) (nth 3 (cadr hits)) 0) :to-be t))
      (expect (mapcar (lambda (hit) (take 3 hit))
                      (note-embeddings-tests--word-hits "dog vet limping" "dog"))
              :to-equal '(("car" 2 "")))))

  (it "hands every matching note over, more than the results show"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections
       '(("dog" "/n/dog.org" 4 "" "dog") ("car" "/n/car.org" 2 "" "dog dog")))
      (let ((note-embeddings-results 1))
        (expect (mapcar #'car (note-embeddings-tests--word-hits "dog" nil)) :to-equal '("car" "dog")))))

  (it "counts the 200 best sections only"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections
       (mapcar (lambda (i) (list (format "n%d" i) "/n/n.org" i "" "dog")) (number-sequence 1 201)))
      (expect (length (note-embeddings-tests--word-hits "dog" nil)) :to-equal 200)))

  (it "agrees with one query of all the words: each note once, at its best section, best first"
    (tc/checking "word hits" 60
        [sections (gen/list (gen/tuple (gen/elements '("tire" "car" "work" "dog"))
                                       note-embeddings-tests--words-gen))
         query note-embeddings-tests--words-gen
         excluded (gen/elements '(nil "tire" "car" "work" "dog"))]
      (note-embeddings-tests--with-index note-embeddings-tests--notes
        (note-embeddings-tests--add-sections
         (seq-map-indexed (pcase-lambda (`(,id ,text) i) (list id "/n/n.org" i (format "H%d" i) text))
                          sections))
        (let* ((rows (seq-remove (lambda (row) (equal (car row) excluded))
                                 (sqlite-select (note-embeddings--db)
                                                (concat "SELECT id, pos, heading, bm25(sections)"
                                                        " FROM sections WHERE sections MATCH ?")
                                                (list (string-join (note-embeddings--terms query)
                                                                   " OR ")))))
               ;; a sum of the words' ranks may differ from the query's in the last bits
               (near (lambda (a b) (< (abs (- a b)) 1e-9)))
               (best (lambda (id)
                       (apply #'min (mapcar #'cadddr (seq-filter (lambda (row) (equal (car row) id))
                                                                 rows)))))
               (hits (note-embeddings-tests--word-hits query excluded))
               (scores (mapcar #'cadddr hits)))
          (expect (sort (mapcar #'car hits)) :to-equal (sort (seq-uniq (mapcar #'car rows))))
          (expect (seq-remove (pcase-lambda (`(,id ,pos ,heading ,score))
                                (and (funcall near score (funcall best id))
                                     (seq-find (pcase-lambda (`(,row-id ,row-pos ,row-heading ,row-score))
                                                 (and (equal (list row-id row-pos row-heading)
                                                             (list id pos heading))
                                                      (funcall near row-score score)))
                                               rows)))
                              hits)
                  :to-equal nil)
          (expect (seq-every-p #'identity (cl-mapcar (lambda (a b) (<= a (+ b 1e-9)))
                                                     scores (cdr scores)))
                  :to-be t)))))

  (it "counts only the words of the search since the scores were last cleared"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 4 "" "dog")
                                             ("car" "/n/car.org" 2 "" "car")))
      (expect (mapcar #'car (note-embeddings-tests--word-hits "dog" nil)) :to-equal '("dog"))
      (expect (mapcar #'car (note-embeddings-tests--word-hits "car" nil)) :to-equal '("car"))))

  (it "gives none without words worth ranking by, and none from an index without sections"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 4 "" "the dog")))
      (expect (note-embeddings-tests--word-hits "the and" nil) :to-be nil)
      (let ((db (sqlite-open note-embeddings-database)))
        (sqlite-execute db "DROP TABLE sections")
        (sqlite-close db))
      (expect (note-embeddings-tests--word-hits "dog" nil) :to-be nil))))

(describe "note-embeddings--words-in"
  (it "adds the scores of a term per step, then calls DONE in a step of its own"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections
       '(("dog" "/n/dog.org" 4 "" "dog") ("car" "/n/car.org" 2 "" "car dog")))
      (let ((step nil)
            (done 0)
            (count (lambda () (caar (sqlite-select (note-embeddings--db)
                                                   "SELECT count(*) FROM temp.word_scores")))))
        (note-embeddings--clear-words)
        ;; each scheduled step: the call, then the timer and what was in when it was set
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (time repeat fn &rest args)
                     (setq step (list (cons fn args) (list time repeat (funcall count) done)))
                     nil)))
          (note-embeddings--words-in '("\"dog\"" "\"car\"") 0 (lambda () (cl-incf done)))
          (expect (cadr step) :to-equal '(0 nil 2 0))
          (let ((next (car step)))
            (setq step nil)
            (apply next))
          (expect (cadr step) :to-equal '(0 nil 3 0))
          (let ((next (car step)))
            (setq step nil)
            (apply next))
          (expect step :to-be nil)
          (expect done :to-equal 1)))))

  (it "adds each term's matches once, a step per term, and calls DONE once after the last"
    (tc/checking "word steps" 60
        [texts (gen/list note-embeddings-tests--words-gen)
         terms (gen/list (gen/elements '("\"alpha\"" "\"beta\"" "\"gamma\"" "\"omega\"" "\"none\"")))]
      (note-embeddings-tests--with-index note-embeddings-tests--notes
        (note-embeddings-tests--add-sections
         (seq-map-indexed (lambda (text i) (list "dog" "/n/dog.org" i "" text)) texts))
        (let ((steps 0)
              (done 0)
              (matches (lambda (term)
                         (caar (sqlite-select (note-embeddings--db)
                                              "SELECT count(*) FROM sections WHERE sections MATCH ?"
                                              (list term))))))
          (note-embeddings--clear-words)
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (_time _repeat fn &rest args)
                       (cl-incf steps)
                       (expect done :to-equal 0)
                       (apply fn args))))
            (note-embeddings--words-in terms 0 (lambda () (cl-incf done))))
          (expect (list done steps) :to-equal (list 1 (length terms)))
          (expect (caar (sqlite-select (note-embeddings--db) "SELECT count(*) FROM temp.word_scores"))
                  :to-equal (apply #'+ (mapcar matches terms)))))))

  (it "stops once a newer search started"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 4 "" "dog")))
      (let ((done nil))
        (note-embeddings--clear-words)
        (note-embeddings--words-in '("\"dog\"") 1 (lambda () (setq done t)))
        (expect done :to-be nil)
        (expect (sqlite-select (note-embeddings--db) "SELECT count(*) FROM temp.word_scores")
                :to-equal '((0))))))

  (it "ends at once when the index has no sections"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((db (sqlite-open note-embeddings-database))
            (done 0))
        (sqlite-execute db "DROP TABLE sections")
        (sqlite-close db)
        (note-embeddings--clear-words)
        (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) (error "No step"))))
          (note-embeddings--words-in '("\"dog\"" "\"car\"") 0 (lambda () (cl-incf done))))
        (expect done :to-equal 1)))))

(describe "note-embeddings--fused"
  (it "weighs the meaning against the words, each scaled to its best"
    (let ((note-embeddings-word-weight 0.3))
      (expect (note-embeddings--fused 0.9 0.1 0.9 1.0) :to-be-close-to 1.0 6)
      (expect (note-embeddings--fused 0.5 0.1 0.9 nil) :to-be-close-to 0.35 6)
      (expect (note-embeddings--fused 0.1 0.1 0.9 0.5) :to-be-close-to 0.15 6)
      (expect (note-embeddings--fused nil nil nil 1.0) :to-be-close-to 0.3 6)
      (expect (note-embeddings--fused 0.4 0.4 0.4 nil) :to-equal 0.0)))

  (it "stays between 0 and 1, and never drops when the meaning or the words gain"
    (tc/checking "fused" 200
        [low (gen/choose 0 50)
         span (gen/choose 1 50)
         at (gen/tuple (gen/choose 0 100) (gen/choose 0 100))
         strengths (gen/tuple (gen/choose 0 100) (gen/choose 0 100))]
      (let* ((low (/ low 100.0))
             (high (+ low (/ span 100.0)))
             (scores (mapcar (lambda (p) (+ low (* (- high low) (/ p 100.0)))) (sort at #'<)))
             (words (mapcar (lambda (s) (/ s 100.0)) (sort strengths #'<)))
             (fused (lambda (score strength) (note-embeddings--fused score low high strength))))
        (expect (seq-every-p (lambda (value) (<= -1e-9 value (+ 1 1e-9)))
                             (list (funcall fused (car scores) (car words))
                                   (funcall fused (cadr scores) (cadr words))))
                :to-be t)
        (expect (<= (funcall fused (car scores) (car words))
                    (+ 1e-12 (funcall fused (cadr scores) (car words)))
                    (+ 2e-12 (funcall fused (cadr scores) (cadr words))))
                :to-be t)))))

(describe "note-embeddings--gain"
  (it "gives a note of today or later the whole weight, halved every half-life, and an undated one none"
    (let ((note-embeddings-recency-weight 0.1)
          (note-embeddings-recency-half-life 90))
      (expect (note-embeddings--gain 0) :to-be-close-to 0.1 9)
      (expect (note-embeddings--gain -30.0) :to-be-close-to 0.1 9)
      (expect (note-embeddings--gain 90.0) :to-be-close-to 0.05 9)
      (expect (note-embeddings--gain 270) :to-be-close-to 0.0125 9)
      (expect (note-embeddings--gain nil) :to-equal 0.0)))

  (it "stays within the weight, halves every half-life, and never rises with age"
    (tc/checking "gain" 200
        [ages (gen/tuple (gen/choose -100 4000) (gen/choose -100 4000))
         weight (gen/choose 1 100)
         half-life (gen/choose 1 400)]
      (let* ((note-embeddings-recency-weight (/ weight 100.0))
             (note-embeddings-recency-half-life half-life)
             (younger (min (aref ages 0) (aref ages 1)))
             (older (max (aref ages 0) (aref ages 1))))
        (expect (<= 0 (note-embeddings--gain older) (note-embeddings--gain younger)
                    note-embeddings-recency-weight)
                :to-be t)
        (expect (* 2 (note-embeddings--gain (+ (max 0 older) half-life)))
                :to-be-close-to (note-embeddings--gain (max 0 older)) 12)))))

(defun note-embeddings-tests--days-ago (days)
  "Return the YYYY-MM-DD date DAYS days before today."
  (pcase-let ((`(,_ ,_ ,_ ,day ,month ,year . ,_) (decode-time)))
    (format-time-string "%F" (encode-time (list 0 0 12 (- day days) month year)))))

(defun note-embeddings-tests--set-dates (dates)
  "Give the notes of the spec's index the DATES, (ID . DATE) pairs."
  (let ((db (sqlite-open note-embeddings-database)))
    (unwind-protect
        (pcase-dolist (`(,id . ,date) dates)
          (sqlite-execute db "UPDATE notes SET date = ? WHERE id = ?" (list date id)))
      (sqlite-close db))))

(describe "note-embeddings--ages"
  (it "reads the age in days of each dated note asked for"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--set-dates `(("tire" . ,(note-embeddings-tests--days-ago 0))
                                          ("car" . ,(note-embeddings-tests--days-ago 400))
                                          ("dog" . ,(note-embeddings-tests--days-ago -3))))
      (expect (sort (note-embeddings--ages '(1 2 3)) :key #'car)
              :to-equal '((1 0.0) (2 400.0)))
      (expect (note-embeddings--ages '(4)) :to-equal '((4 -3.0)))
      (expect (note-embeddings--ages nil) :to-be nil)))

  (it "gives none from an index without dates"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((db (sqlite-open note-embeddings-database)))
        (sqlite-execute db "ALTER TABLE notes DROP COLUMN date")
        (sqlite-close db))
      (expect (note-embeddings--ages '(1 2 3 4)) :to-be nil)
      (expect (mapcar #'cadr (note-embeddings--top '((0.9 . 1) (0.6 . 2) (0.1 . 3) (0.0 . 4)) nil nil))
              :to-equal '("tire" "car" "work" "dog")))))

(describe "note-embeddings--top"
  (it "puts a note that means as much, matches as well and is as recent ahead of one that falls short in any"
    (tc/checking "top" 100
        [scores (gen/vector (gen/frequency [[4 (gen/choose 0 100)] [1 (gen/return nil)]]) 4 4)
         matches (gen/vector (gen/frequency [[1 (gen/choose 1 50)] [1 (gen/return nil)]]) 4 4)
         ages (gen/vector (gen/frequency [[2 (gen/choose -5 2000)] [1 (gen/return nil)]]) 4 4)
         excluded (gen/elements '(nil "tire" "car" "work" "dog"))
         results (gen/choose 1 4)]
      (note-embeddings-tests--with-index note-embeddings-tests--notes
        (let* ((ids ["tire" "car" "work" "dog"])
               (score (lambda (i) (and (aref scores i) (/ (aref scores i) 100.0))))
               (bm25 (lambda (i) (and (aref matches i) (- (/ (aref matches i) 10.0)))))
               (scored (seq-keep (lambda (i) (and (aref scores i) (cons (funcall score i) (1+ i))))
                                 '(0 1 2 3)))
               (words (sort (seq-keep (lambda (i)
                                        (and (aref matches i)
                                             (list (aref ids i) (+ 100 i) (format "H%d" i)
                                                   (funcall bm25 i))))
                                      '(0 1 2 3))
                            :key #'cadddr))
               ;; an unscored note means as little as the worst scored one
               (low (if scored (apply #'min (mapcar #'car scored)) 0))
               (meaning (lambda (i) (or (funcall score i) low)))
               (match (lambda (i) (or (funcall bm25 i) 0)))
               ;; an undated note counts as older than any dated one; dates of tomorrow on, as today
               (age (lambda (i) (if (aref ages i) (max 0 (aref ages i)) 1.0e9)))
               (got (progn
                      (note-embeddings-tests--set-dates
                       (seq-keep (lambda (i) (and (aref ages i)
                                                  (cons (aref ids i)
                                                        (note-embeddings-tests--days-ago (aref ages i)))))
                                 '(0 1 2 3)))
                      (let ((note-embeddings-results results))
                        (note-embeddings--top scored excluded words))))
               (place (lambda (i) (seq-position (mapcar #'cadr got) (aref ids i)))))
          (expect (length got) :to-be-less-than (1+ results))
          (expect (seq-uniq (mapcar #'cadr got)) :to-equal (mapcar #'cadr got))
          (expect (member excluded (mapcar #'cadr got)) :to-be nil)
          (expect (mapcar (lambda (row) (list (car row) (nth 3 row) (nth 6 row))) got)
                  :to-equal (mapcar (lambda (row)
                                      (let ((i (seq-position ids (cadr row))))
                                        (list (funcall score i)
                                              (if (aref matches i) (+ 100 i) (1+ i))
                                              (and (aref matches i) (format "H%d" i)))))
                                    got))
          (dolist (a '(0 1 2 3))
            (dolist (b '(0 1 2 3))
              ;; a note neither among the best by meaning nor found by words is no candidate
              (when (and (not (equal (aref ids a) excluded))
                         (or (aref scores a) (aref matches a))
                         (funcall place b)
                         (<= (funcall meaning b) (funcall meaning a))
                         (<= (funcall match a) (funcall match b))
                         (<= (funcall age a) (funcall age b))
                         (or (< (funcall meaning b) (funcall meaning a))
                             (< (funcall match a) (funcall match b))
                             (< (funcall age a) (funcall age b))))
                (expect (and (funcall place a) (< (funcall place a) (funcall place b)))
                        :to-be t))))))))

  (it "keeps the order of notes of one date as their meaning and words give it"
    (tc/checking "same date" 100
        [scores (gen/vector (gen/choose 0 100) 4 4)
         ;; ages whose gain could reorder the notes, were it not the same for all
         age (gen/frequency [[1 (gen/return nil)] [4 (gen/choose -5 200)]])]
      (note-embeddings-tests--with-index note-embeddings-tests--notes
        (let ((scored (seq-map-indexed (lambda (score i) (cons (/ score 100.0) (1+ i))) scores)))
          (let ((undated (mapcar #'cadr (note-embeddings--top (copy-tree scored) nil nil))))
            (when age
              (note-embeddings-tests--set-dates
               (mapcar (lambda (id) (cons id (note-embeddings-tests--days-ago age)))
                       '("tire" "car" "work" "dog"))))
            (expect (mapcar #'cadr (note-embeddings--top (copy-tree scored) nil nil))
                    :to-equal undated))))))

  (it "lifts a recent note over an older or undated one that means a little more"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--set-dates `(("car" . ,(note-embeddings-tests--days-ago 3))
                                          ("work" . ,(note-embeddings-tests--days-ago 2000))))
      (expect (mapcar #'cadr (note-embeddings--top '((0.9 . 1) (0.85 . 2) (0.88 . 3) (0.0 . 4)) nil nil))
              :to-equal '("car" "tire" "work" "dog"))))

  (it "keeps a note that means far more ahead of a recent one"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--set-dates `(("car" . ,(note-embeddings-tests--days-ago 0))))
      (expect (mapcar #'cadr (note-embeddings--top '((0.9 . 1) (0.5 . 2) (0.1 . 3) (0.0 . 4)) nil nil))
              :to-equal '("tire" "car" "work" "dog")))))

(defconst note-embeddings-tests--prose-gen
  (gen/fmap (lambda (pairs) (mapconcat (lambda (pair) (concat (aref pair 0) (aref pair 1))) pairs ""))
            (gen/not-empty
             (gen/list (gen/tuple (gen/elements '("dog" "Dogs" "DOG" "limping" "limps" "limp" "walked"
                                                  "Walk" "cat" "the" "é" "x1"))
                                  (gen/elements '(" " ", " "\n" ". " "-"))))))
  "Generator of prose whose words often share a stem and differ in case.")

(defun note-embeddings-tests--brackets (line)
  "Return LINE with each span shown as a match put in brackets."
  (let ((marked-p (lambda (i) (and (< -1 i (length line))
                                   (eq (get-text-property i 'face line) 'consult-highlight-match)))))
    (mapconcat (lambda (i)
                 (concat (and (funcall marked-p i) (not (funcall marked-p (1- i))) "[")
                         (string (aref line i))
                         (and (funcall marked-p i) (not (funcall marked-p (1+ i))) "]")))
               (number-sequence 0 (1- (length line)))
               "")))

(defun note-embeddings-tests--marks (line)
  "Return (MARKED . WORDS): the spans of LINE shown as matches, and its other words.
LINE holds no brackets of its own."
  (let ((parts (seq-map-indexed #'cons (split-string (note-embeddings-tests--brackets line) "[][]"))))
    (cons (seq-keep (pcase-lambda (`(,part . ,i)) (and (cl-oddp i) part)) parts)
          (mapcan (pcase-lambda (`(,part . ,i)) (and (cl-evenp i) (split-string part "[^[:alnum:]]+" t)))
                  parts))))

(defun note-embeddings-tests--matching (words terms)
  "Return the WORDS that match one of TERMS, as the sections' tokenizer reads them."
  (let ((db (sqlite-open)))
    (unwind-protect
        (progn
          (sqlite-execute db (concat "CREATE VIRTUAL TABLE w USING fts5(word,"
                                     " tokenize = 'porter unicode61 remove_diacritics 2')"))
          (seq-do-indexed (lambda (word i)
                            (sqlite-execute db "INSERT INTO w (rowid, word) VALUES (?, ?)" (list (1+ i) word)))
                          words)
          (and words terms
               (mapcar (lambda (row) (nth (1- (car row)) words))
                       (sqlite-select db "SELECT rowid FROM w WHERE w MATCH ? ORDER BY rowid"
                                      (list (string-join terms " OR "))))))
      (sqlite-close db))))

(defun note-embeddings-tests--rowids ()
  "Return the rowid of every section of the spec's index."
  (mapcar #'car (sqlite-select (note-embeddings--db) "SELECT rowid FROM sections ORDER BY rowid")))

(describe "note-embeddings--unmark"
  (it "shows each span FTS5 marked as a match, and drops the marks"
    (let ((line (note-embeddings--unmark "\001Dogs\002 and a \001dog\002, limping")))
      (expect line :to-equal "Dogs and a dog, limping")
      (expect (note-embeddings-tests--brackets line) :to-equal "[Dogs] and a [dog], limping")))

  (it "leaves a line without marks as it is"
    (expect (note-embeddings-tests--brackets (note-embeddings--unmark "plain")) :to-equal "plain")
    (expect (note-embeddings--unmark "") :to-equal "")))

(describe "note-embeddings--marked-lines"
  (it "keeps the lines that hold a mark, in their order"
    (expect (mapcar #'note-embeddings-tests--brackets
                    (note-embeddings--marked-lines "Vet\nthe \001dog\002 limps\n\nno\n\001dogs\002"))
            :to-equal '("the [dog] limps" "[dogs]"))))

(describe "note-embeddings--marked"
  (it "gives each section its lines that hold a term, the words marked"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 4 "" "Vet\nthe dog limps\nnothing")
                                             ("car" "/n/car.org" 2 "" "Limping cars, a dog")
                                             ("work" "/n/work.org" 3 "" "no match")))
      (expect (mapcar (lambda (pair) (cons (car pair) (mapcar #'note-embeddings-tests--brackets (cdr pair))))
                      (sort (note-embeddings--marked "\"limping\" OR \"dog\"" '(1 2 3)) :key #'car))
              :to-equal '((1 "the [dog] [limps]") (2 "[Limping] cars, a [dog]")))))

  (it "gives none for no sections, and none from an index without sections"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (expect (note-embeddings--marked "\"dog\"" nil) :to-be nil)
      (let ((db (sqlite-open note-embeddings-database)))
        (sqlite-execute db "DROP TABLE sections")
        (sqlite-close db))
      (expect (note-embeddings--marked "\"dog\"" '(1)) :to-be nil)))

  (it "marks each word that matches a term, and no other"
    (tc/checking "marks" 60
        [texts (gen/list note-embeddings-tests--prose-gen)
         query note-embeddings-tests--prose-gen]
      (note-embeddings-tests--with-index note-embeddings-tests--notes
        (note-embeddings-tests--add-sections
         (seq-map-indexed (lambda (text i) (list "dog" "/n/dog.org" i "" text)) texts))
        (let* ((terms (note-embeddings--terms query))
               (lines (mapcan #'cdr (note-embeddings--marked (string-join terms " OR ")
                                                             (note-embeddings-tests--rowids)))))
          (dolist (line lines)
            (pcase-let ((`(,marked . ,words) (note-embeddings-tests--marks line)))
              (expect marked :not :to-be nil)
              (expect (note-embeddings-tests--matching marked terms) :to-equal marked)
              (expect (note-embeddings-tests--matching words terms) :to-be nil))))))))

(describe "note-embeddings--mark"
  (it "marks a slice of the sections per step, then hands them all to DONE in a step of its own"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 1 "" "dog") ("dog" "/n/dog.org" 2 "" "dog")
                                             ("dog" "/n/dog.org" 3 "" "dog")))
      (let ((note-embeddings-mark-slice 2)
            (pending nil)
            (marked nil)
            (got nil))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (time repeat fn &rest args)
                     (expect (list time repeat) :to-equal '(0 nil))
                     (setq pending (cons fn args))
                     'timer))
                  ((symbol-function 'note-embeddings--marked)
                   (lambda (_match sids) (push sids marked) (mapcar #'list sids))))
          (note-embeddings--mark "\"dog\"" '(1 2 3) nil (lambda (all) (setq got all)))
          ;; fires the timers one at a time: no sequence to map over
          (while pending
            (expect note-embeddings--search :to-be 'timer)
            (expect got :to-be nil)
            (let ((next pending))
              (setq pending nil)
              (apply next))))
        (expect (reverse marked) :to-equal '((1 2) (3)))
        (expect (sort (mapcar #'car got)) :to-equal '(1 2 3))
        (expect note-embeddings--search :to-be nil))))

  (it "marks in slices what one pass marks, and calls DONE once"
    (tc/checking "mark slices" 60
        [texts (gen/list note-embeddings-tests--prose-gen)
         query note-embeddings-tests--prose-gen
         slice (gen/choose 1 4)]
      (note-embeddings-tests--with-index note-embeddings-tests--notes
        (note-embeddings-tests--add-sections
         (seq-map-indexed (lambda (text i) (list "dog" "/n/dog.org" i "" text)) texts))
        (let* ((match (string-join (note-embeddings--terms query) " OR "))
               (shown (lambda (marked)
                        (mapcar (lambda (pair) (cons (car pair) (mapcar #'note-embeddings-tests--brackets (cdr pair))))
                                (sort marked :key #'car))))
               (note-embeddings-mark-slice slice)
               (calls nil))
          (note-embeddings--mark match (note-embeddings-tests--rowids) nil (lambda (all) (push all calls)))
          (expect (length calls) :to-equal 1)
          (expect (funcall shown (car calls))
                  :to-equal (funcall shown (note-embeddings--marked match (note-embeddings-tests--rowids)))))))))

(describe "note-embeddings--line-sections"
  (it "keeps the best sections of the notes asked for, at most so many each, best first"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      ;; four words each, so more of "dog" ranks better
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 10 "" "dog cat cat cat")
                                             ("dog" "/n/dog.org" 20 "" "dog dog cat cat")
                                             ("dog" "/n/dog.org" 30 "" "dog dog dog cat")
                                             ("car" "/n/car.org" 40 "" "dog dog cat cat")
                                             ("work" "/n/work.org" 50 "" "dog cat cat cat")))
      (note-embeddings-tests--word-hits "dog" nil)
      (let ((note-embeddings-lines 2))
        (expect (note-embeddings--line-sections '("dog" "car"))
                :to-equal '((3 "dog" 30) (2 "dog" 20) (4 "car" 40))))
      (let ((note-embeddings-lines 1))
        (expect (note-embeddings--line-sections '("work" "dog"))
                :to-equal '((3 "dog" 30) (5 "work" 50))))))

  (it "gives none for no notes, and none from an index without sections"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (expect (note-embeddings--line-sections nil) :to-be nil)
      (let ((db (sqlite-open note-embeddings-database)))
        (sqlite-execute db "DROP TABLE sections")
        (sqlite-close db))
      (expect (note-embeddings--line-sections '("dog")) :to-be nil))))

(describe "note-embeddings--leads"
  (it "reads the first lines of the notes asked for"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (expect (sort (note-embeddings--leads '("tire" "dog")) :key #'car)
              :to-equal '(("dog" "Dog lead") ("tire" "Discount Tire lead")))
      (expect (note-embeddings--leads nil) :to-be nil)))

  (it "gives none from an index without them"
    ;; dropped before the first read: a connection that read before keeps
    ;; the old columns, and its select of a dropped one returns nil unasked
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((db (sqlite-open note-embeddings-database)))
        (sqlite-execute db "ALTER TABLE notes DROP COLUMN lead")
        (sqlite-close db))
      (expect (note-embeddings--leads '("dog")) :to-be nil))))

(describe "note-embeddings--with-lines"
  (it "gives a note its marked lines by section rank, else its lead, else its title"
    (let ((note-embeddings-lines 3))
      (expect (note-embeddings--with-lines
               '((0.5 "a" "/n/a.org" 10 "A" "" "H") (0.4 "b" "/n/b.org" 20 "B" "" nil)
                 (0.3 "c" "/n/c.org" 30 "C" "" nil) (0.2 "d" "/n/d.org" 40 "D" "" "x"))
               '((7 "a" 50) (3 "a" 10) (9 "d" 60))
               '((3 "one" "two") (7 "first" "second") (9))
               '(("a" "lead a") ("b" "lead b\nmore b") ("c" "")))
              :to-equal '((0.5 "a" "/n/a.org" 10 "A" "" "H" ((50 . "first") (50 . "second") (10 . "one")))
                          (0.4 "b" "/n/b.org" 20 "B" "" nil ((20 . "lead b") (20 . "more b")))
                          (0.3 "c" "/n/c.org" 30 "C" "" nil ((30 . "C")))
                          (0.2 "d" "/n/d.org" 40 "D" "" "x" ((40 . "D")))))))

  (it "keeps to the line count for the lead too"
    (let ((note-embeddings-lines 1))
      (expect (note-embeddings--with-lines '((0.4 "b" "/n/b.org" 20 "B" "" nil)) nil nil
                                           '(("b" "lead b\nmore b")))
              :to-equal '((0.4 "b" "/n/b.org" 20 "B" "" nil ((20 . "lead b"))))))))

(describe "note-embeddings--lines"
  (it "finds the sections in a step, marks them in steps of their own, then hands the lines over"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 40 "Vet" "Vet\nthe limping dog")))
      (note-embeddings-tests--word-hits "limping" nil)
      (let ((steps nil)
            (times nil)
            (got nil))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (time repeat fn &rest args)
                     (push (list time repeat) times)
                     (setq steps (append steps (list (cons fn args))))
                     'step)))
          (note-embeddings--lines '((nil "dog" "/n/dog.org" 40 "Dog" "" "Vet") (0.5 "tire" "/n/tire.org" 1 "Discount Tire" "" nil))
                                  '("\"limping\"")
                                  (lambda (results) (setq got results)))
          (expect (mapcar #'car steps) :to-equal '(note-embeddings--mark))
          (expect note-embeddings--search :to-be 'step)
          ;; fires the steps one at a time: no sequence to map over
          (while steps
            (let ((next (car steps)))
              (setq steps (cdr steps))
              (apply next))))
        (expect (seq-uniq times) :to-equal '((0 nil)))
        (expect got :to-equal '((nil "dog" "/n/dog.org" 40 "Dog" "" "Vet" ((40 . "the limping dog")))
                                (0.5 "tire" "/n/tire.org" 1 "Discount Tire" "" nil ((1 . "Discount Tire lead")))))
        (expect note-embeddings--search :to-be nil))))

  (it "shows the lead of a note whose sections no longer hold the words"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 40 "Vet" "Vet\nthe limping dog")))
      (note-embeddings-tests--word-hits "limping" nil)
      (let ((got nil))
        ;; as when the worker rewrites the section between the word steps and the marks
        (note-embeddings--lines '((nil "dog" "/n/dog.org" 40 "Dog" "" "Vet")) '("\"cat\"")
                                (lambda (results) (setq got results)))
        (expect got :to-equal '((nil "dog" "/n/dog.org" 40 "Dog" "" "Vet" ((40 . "Dog lead")))))))))

(describe "note-embeddings--scan"
  (it "hands each next slice, then the scored notes, to a timer that fires at once"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((note-embeddings-slice 2)
            (pending nil)
            (timers nil)
            (got nil))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (time repeat fn &rest args)
                     (push (list time repeat) timers)
                     (setq pending (cons fn args))
                     (list 'timer (length timers)))))
          (note-embeddings--scan (note-embeddings--query-vector [1.0 0.0 0.0]) 0 nil
                                 (lambda (scored) (setq got (length scored))))
          ;; fires the timers one at a time: no sequence to map over
          (while pending
            (expect note-embeddings--search :to-equal (list 'timer (length timers)))
            (expect got :to-be nil)
            (let ((next pending))
              (setq pending nil)
              (apply next))))
        (expect timers :to-equal '((0 nil) (0 nil) (0 nil)))
        (expect got :to-equal 4)
        (expect note-embeddings--search :to-be nil))))

  (it "hands every note to DONE once, whatever the slice and the note count"
    (tc/checking "slices" 60
        [count (gen/choose 0 12)
         slice (gen/choose 1 5)]
      (note-embeddings-tests--with-index
          (mapcar (lambda (i) (list (format "n%d" i) (format "N%d" i) [1.0 0.0 0.0]))
                  (number-sequence 1 count))
        (let ((note-embeddings-slice slice)
              (calls nil))
          (note-embeddings--scan (note-embeddings--query-vector [1.0 0.0 0.0]) 0 nil
                                 (lambda (scored) (push scored calls)))
          (expect (length calls) :to-equal 1)
          (expect (sort (mapcar #'cdr (car calls))) :to-equal (number-sequence 1 count)))))))

(describe "note-embeddings--search"
  (it "ranks the notes by their score against the query, slice by slice"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((note-embeddings-slice 1)
            (got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
          (note-embeddings--search "tires" nil (lambda (results &rest _) (setq got results))))
        (expect (mapcar (lambda (result) (nth 1 result)) got) :to-equal '("tire" "car" "work" "dog"))
        (expect (seq-take (cdar got) 5) :to-equal '("tire" "/n/tire.org" 1 "Discount Tire" ""))
        (expect (car (car got)) :to-be-close-to 0.9 2))))

  (it "asks for the embedding at once, leaves the words to a step, and scores nothing in the url callback"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((steps nil)
            (scored nil)
            (embedded nil))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (time repeat fn &rest args)
                     (setq steps (append steps (list (append (list time repeat fn) args))))
                     'step))
                  ((symbol-function 'note-embeddings--score)
                   (lambda (_query rows) (push rows scored) nil))
                  ((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (setq embedded callback))))
          (note-embeddings--search "tires" nil #'ignore)
          (expect (functionp embedded) :to-be t)
          (expect (mapcar (lambda (step) (seq-take step 3)) steps)
                  :to-equal '((0 nil note-embeddings--words-in)))
          (funcall embedded [[1.0 0.0 0.0]])
          (expect scored :to-be nil)
          (expect (length steps) :to-equal 1)))))

  (it "starts the scan once both the meaning and the words are in, whichever comes last"
    (dolist (meaning-first '(t nil))
      (note-embeddings-tests--with-index note-embeddings-tests--notes
        (let ((steps nil)
              (embedded nil))
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (time _repeat fn &rest args)
                       (setq steps (append steps (list (cons time (cons fn args)))))
                       'step))
                    ((symbol-function 'note-embeddings--embed)
                     (lambda (_inputs callback) (setq embedded callback))))
            (note-embeddings--search "tires" nil #'ignore)
            (when meaning-first
              (funcall embedded [[1.0 0.0 0.0]]))
            ;; the word steps: one for "tires", then the one that ends them
            (dotimes (_ 2)
              (let ((next (cdr (car steps))))
                (setq steps (cdr steps))
                (apply next)))
            (expect (mapcar (lambda (step) (seq-take step 2)) steps)
                    :to-equal (and meaning-first '((0 note-embeddings--scan))))
            (unless meaning-first
              (funcall embedded [[1.0 0.0 0.0]])
              (expect (mapcar (lambda (step) (seq-take step 2)) steps)
                      :to-equal '((0 note-embeddings--scan)))))))))

  (it "goes on once, after both the meaning and the words, wherever the url callback falls"
    (tc/checking "join" 60
        [query note-embeddings-tests--words-gen
         at gen/nat
         fails gen/boolean]
      (note-embeddings-tests--with-index note-embeddings-tests--notes
        (let* ((total (1+ (length (note-embeddings--terms query))))
               (at (min at total))
               (steps nil)
               (times nil)
               (embedded nil)
               (calls nil)
               (reply (lambda ()
                        (if fails
                            (funcall embedded nil '(error "Down"))
                          (funcall embedded [[1.0 0.0 0.0]])))))
          (cl-letf (((symbol-function 'run-at-time)
                     (lambda (time repeat fn &rest args)
                       (push (list time repeat) times)
                       (setq steps (append steps (list (cons fn args))))
                       'step))
                    ((symbol-function 'note-embeddings--embed)
                     (lambda (_inputs callback) (setq embedded callback))))
            (note-embeddings--search query nil (lambda (&rest args) (push args calls)))
            ;; the word steps, with the url callback before step AT, or after the last
            (dotimes (i total)
              (when (= i at)
                (funcall reply))
              (expect (list (car (car steps)) calls) :to-equal '(note-embeddings--words-in nil))
              (let ((next (car steps)))
                (setq steps (cdr steps))
                (apply next)))
            (when (= at total)
              (funcall reply))
            (expect (mapcar #'car steps)
                    :to-equal (if fails '(note-embeddings--lines) '(note-embeddings--scan)))
            (expect calls :to-equal nil)
            ;; the rest: the slices or the lines, to the callback
            (while steps
              (let ((next (car steps)))
                (setq steps (cdr steps))
                (apply next)))
            (expect (mapcar #'cdr calls) :to-equal (if fails '(((error "Down"))) '(nil)))
            (expect (seq-uniq times) :to-equal '((0 nil))))))))

  (it "lifts a note whose words match over one that means a little more, and opens it at its section"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("car" "/n/car.org" 50 "Wheels" "Wheels\nthe limping wheel")))
      (let ((got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
          (note-embeddings--search "limping" nil (lambda (results &rest _) (setq got results))))
        (expect (mapcar #'cadr got) :to-equal '("car" "tire" "work" "dog"))
        (expect (cdar got) :to-equal '("car" "/n/car.org" 50 "Car" "" "Wheels" ((50 . "the limping wheel"))))
        (expect (mapcar #'note-embeddings-tests--brackets (mapcar #'cdr (nth 7 (car got))))
                :to-equal '("the [limping] wheel"))
        (expect (car (car got)) :to-be-close-to 0.6 2)
        (expect (nthcdr 6 (cadr got)) :to-equal '(nil ((1 . "Discount Tire lead")))))))

  (it "lifts a note that words rank past the result count, when it means more"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections
       '(("dog" "/n/dog.org" 40 "Vet" "Vet\nlimping dog")
         ("car" "/n/car.org" 50 "Wheels" "Wheels\nlimping wheel tires")))
      (let ((note-embeddings-results 1)
            (got nil))
        (expect (caar (note-embeddings-tests--word-hits "limping" nil)) :to-equal "dog")
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
          (note-embeddings--search "limping" nil (lambda (results &rest _) (setq got results))))
        (expect (mapcar #'cadr got) :to-equal '("car")))))

  (it "keeps a note whose words match below ones that mean far more"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("tire" "/n/tire.org" 40 "Shop" "Shop\nthe limping tire")))
      (let ((got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[0.0 1.0 0.0]]))))
          (note-embeddings--search "limping" nil (lambda (results &rest _) (setq got results))))
        (expect (mapcar #'cadr got) :to-equal '("dog" "car" "tire" "work")))))

  (it "weighs each note that words find by how well its words match"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections
       '(("dog" "/n/dog.org" 40 "Vet" "limping limping limping")
         ("work" "/n/work.org" 30 "Gym"
          "Gym\nthe colleague walked to the gym after work and was limping a bit after the long session there")))
      (let ((got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
          (note-embeddings--search "limping" nil (lambda (results &rest _) (setq got results))))
        (expect (mapcar #'cadr got) :to-equal '("tire" "car" "dog" "work")))))

  (it "counts every word hit as a full match when the index cannot tell them apart"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (expect (mapcar #'cadr (note-embeddings--top '((0.9 . 1) (0.6 . 2) (0.1 . 3) (0.0 . 4)) nil
                                                   '(("dog" 40 "Vet" 0.0))))
              :to-equal '("tire" "car" "dog" "work"))))

  (it "ranks by meaning whatever order the notes were stored in"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[0.0 1.0 0.0]]))))
          (note-embeddings--search "dogs" nil (lambda (results &rest _) (setq got results))))
        (expect (mapcar #'cadr got) :to-equal '("dog" "car" "work" "tire")))))

  (it "lifts a recent note over an undated one that means a little more"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((ranks (lambda ()
                     (let ((got nil))
                       (cl-letf (((symbol-function 'note-embeddings--embed)
                                  (lambda (_inputs callback) (funcall callback [[1.0 0.5 0.0]]))))
                         (note-embeddings--search "wheels" nil (lambda (results &rest _) (setq got results))))
                       (mapcar #'cadr got)))))
        (expect (funcall ranks) :to-equal '("tire" "car" "dog" "work"))
        (note-embeddings-tests--set-dates `(("car" . ,(note-embeddings-tests--days-ago 1))))
        (expect (funcall ranks) :to-equal '("car" "tire" "dog" "work")))))

  (it "opens each note that words find at its own section"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 40 "Vet" "Vet\nthe limping dog")
                                             ("work" "/n/work.org" 30 "Gym" "Gym\na limping colleague")))
      (let ((got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
          (note-embeddings--search "limping" nil (lambda (results &rest _) (setq got results))))
        (expect (sort (seq-keep (pcase-lambda (`(,_ ,id ,_ ,pos ,_ ,_ ,heading))
                                  (and heading (list id pos heading)))
                                got)
                      :key #'car)
                :to-equal '(("dog" 40 "Vet") ("work" 30 "Gym"))))))

  (it "shows each note's own lines: marked ones of its sections, or else its lead, at most so many"
    (tc/checking "shown lines" 60
        [sections (gen/list (gen/tuple (gen/elements '("tire" "car" "work" "dog"))
                                       note-embeddings-tests--prose-gen))
         query note-embeddings-tests--prose-gen
         lines (gen/choose 1 3)
         slice (gen/choose 1 3)]
      (note-embeddings-tests--with-index note-embeddings-tests--notes
        (note-embeddings-tests--add-sections
         (seq-map-indexed (lambda (section i)
                            (list (aref section 0) (format "/n/%s.org" (aref section 0)) (* 10 (1+ i)) ""
                                  (aref section 1)))
                          sections))
        (let ((note-embeddings-lines lines)
              (note-embeddings-mark-slice slice)
              (got nil))
          (cl-letf (((symbol-function 'note-embeddings--embed)
                     (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
            (note-embeddings--search query nil (lambda (results &rest _) (setq got results))))
          (expect (length got) :to-equal 4)
          (pcase-dolist (`(,_ ,id ,_ ,pos ,title ,_ ,heading ,shown) got)
            (let* ((own (seq-keep (lambda (section)
                                    (and (equal (aref section 0) id) section))
                                  sections))
                   (starts (seq-keep (lambda (i)
                                       (and (equal (aref (nth i sections) 0) id) (* 10 (1+ i))))
                                     (number-sequence 0 (1- (length sections)))))
                   (texts (mapcan (lambda (section) (split-string (aref section 1) "\n")) own)))
              (expect (<= 1 (length shown) lines) :to-be t)
              (pcase-dolist (`(,start . ,line) shown)
                (if heading
                    (progn
                      (expect (member line texts) :to-be-truthy)
                      (expect (memq start starts) :to-be-truthy)
                      (expect (string-search "[" (note-embeddings-tests--brackets line)) :to-be-truthy))
                  (expect (list start line) :to-equal (list pos (format "%s lead" title)))))))))))

  (it "shows each note's first lines from an index without sections"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((db (sqlite-open note-embeddings-database)))
        (sqlite-execute db "DROP TABLE sections")
        (sqlite-close db))
      (let ((got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
          (note-embeddings--search "limping" nil (lambda (results &rest _) (setq got results))))
        (expect (mapcar (lambda (result) (nth 7 result)) got)
                :to-equal '(((1 . "Discount Tire lead")) ((2 . "Car lead")) ((3 . "Work lead"))
                            ((4 . "Dog lead")))))))

  (it "ranks by words alone when the embedding fails, and hands the error over"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (note-embeddings-tests--add-sections '(("dog" "/n/dog.org" 40 "Vet" "Vet\nthe limping dog")))
      (let ((got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback nil '(error "Down")))))
          (note-embeddings--search "limping" nil (lambda (&rest args) (setq got args))))
        (expect got :to-equal '(((nil "dog" "/n/dog.org" 40 "Dog" "" "Vet" ((40 . "the limping dog"))))
                                (error "Down"))))))

  (it "leaves out the excluded note and keeps to the result count"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((note-embeddings-results 2)
            (got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
          (note-embeddings--search "tires" "tire" (lambda (results &rest _) (setq got results))))
        (expect (mapcar (lambda (result) (nth 1 result)) got) :to-equal '("car" "work")))))

  (it "drops the results of a search a newer one overtook"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((callbacks nil)
            (got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (push callback callbacks))))
          (note-embeddings--search "old" nil (lambda (&rest _) (push 'old got)))
          (note-embeddings--search "new" nil (lambda (&rest _) (push 'new got))))
        (funcall (cadr callbacks) [[1.0 0.0 0.0]])
        (funcall (car callbacks) [[1.0 0.0 0.0]])
        (expect got :to-equal '(new)))))

  (it "hands a failed embedding over"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((got nil))
        (cl-letf (((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback nil '(error "Down")))))
          (note-embeddings--search "x" nil (lambda (&rest args) (setq got args))))
        (expect got :to-equal '(nil (error "Down"))))))

  (it "stops the slices of the search it overtakes"
    (let* ((note-embeddings-database (note-embeddings-tests--index note-embeddings-tests--notes))
           (note-embeddings--db nil)
           (note-embeddings--search nil)
           (note-embeddings-slice 1)
           (asked nil)
           (got nil))
      (unwind-protect
          (note-embeddings-tests--with-steps
            (cl-letf (((symbol-function 'note-embeddings--embed)
                       (lambda (_inputs callback)
                         (setq asked t)
                         (funcall callback [[1.0 0.0 0.0]]))))
              (note-embeddings--search "old" nil (lambda (&rest _) (push 'old got)))
              ;; a slice is scored and the next one waits
              (expect (note-embeddings-tests--run-steps
                       (lambda () (and (timerp note-embeddings--search)
                                       (eq (timer--function note-embeddings--search)
                                           #'note-embeddings--scan)
                                       (nth 2 (timer--args note-embeddings--search)))))
                      :to-be-truthy)
              (expect asked :to-be t)
              (note-embeddings--search "new" nil (lambda (&rest _) (push 'new got)))
              (note-embeddings-tests--run-steps)
              (expect got :to-equal '(new))))
        (note-embeddings--cancel)
        (sqlite-close note-embeddings--db)
        (delete-file note-embeddings-database))))

  (it "stops the marking of the search it overtakes"
    (let* ((note-embeddings-database (note-embeddings-tests--index note-embeddings-tests--notes))
           (note-embeddings--db nil)
           (note-embeddings--search nil)
           (note-embeddings-mark-slice 1)
           (got nil))
      (unwind-protect
          (note-embeddings-tests--with-steps
            (cl-letf (((symbol-function 'note-embeddings--embed)
                       (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
              (note-embeddings-tests--add-sections
               (mapcar (lambda (i) (list "dog" "/n/dog.org" i "" "a limping dog")) '(1 2 3)))
              (note-embeddings--search "limping" nil (lambda (&rest _) (push 'old got)))
              ;; a slice is marked and the next one waits
              (expect (note-embeddings-tests--run-steps
                       (lambda () (and (timerp note-embeddings--search)
                                       (eq (timer--function note-embeddings--search)
                                           #'note-embeddings--mark)
                                       (nth 2 (timer--args note-embeddings--search)))))
                      :to-be-truthy)
              (note-embeddings--search "new" nil (lambda (&rest _) (push 'new got)))
              (note-embeddings-tests--run-steps)
              (expect got :to-equal '(new))))
        (note-embeddings--cancel)
        (sqlite-close note-embeddings--db)
        (delete-file note-embeddings-database)))))

(describe "note-embeddings--async"
  (it "turns the input into a search and hands its notes to the sink"
    (let ((actions nil)
          (left-out nil))
      (cl-letf (((symbol-function 'note-embeddings--search)
                 (lambda (query excluded callback)
                   (setq left-out excluded)
                   (funcall callback (list (list 0.75 "id" "/n/a.org" 3 query "File" nil
                                                 '((3 . "first line") (8 . "second"))))))))
        (let ((async (funcall (note-embeddings--async "ex") (lambda (action) (push action actions) nil))))
          (funcall async "tires")
          (funcall async "tires")))
      (expect left-out :to-equal "ex")
      (let ((candidates (seq-find #'consp actions)))
        (expect (mapcar #'note-embeddings-tests--visible candidates) :to-equal '("first line" "second"))
        (expect (get-text-property 0 'consult--group (car candidates)) :to-equal "tires  File  0.75")
        (expect (get-text-property 0 'consult--candidate (cadr candidates)) :to-equal '("/n/a.org" 8 . "second")))
      (expect (seq-remove #'consp (reverse actions))
              :to-equal '([indicator running] flush [indicator finished] refresh))))

  (it "searches again for the same input after a cancel"
    (let ((count 0))
      (cl-letf (((symbol-function 'note-embeddings--search)
                 (lambda (&rest _) (cl-incf count))))
        (let ((async (funcall (note-embeddings--async nil) #'ignore)))
          (funcall async "tires")
          (funcall async 'cancel)
          (funcall async "tires")))
      (expect count :to-equal 2)))

  (it "stops the running search on a cancel and passes the cancel on"
    (let ((note-embeddings--generation 5)
          (actions nil))
      (spy-on 'note-embeddings--cancel)
      (let ((async (funcall (note-embeddings--async nil) (lambda (action) (push action actions) nil))))
        (funcall async 'cancel))
      (expect 'note-embeddings--cancel :to-have-been-called)
      (expect note-embeddings--generation :to-equal 6)
      (expect actions :to-equal '(cancel))))

  (it "passes every other action on to the sink"
    (let ((actions nil))
      (let ((async (funcall (note-embeddings--async nil)
                            (lambda (action) (push action actions) 'from-sink))))
        (expect (funcall async 'setup) :to-be 'from-sink)
        (expect (funcall async nil) :to-be 'from-sink))
      (expect actions :to-equal '(nil setup))))

  (it "says why a search failed, and shows no notes"
    (let ((actions nil))
      (spy-on 'message)
      (cl-letf (((symbol-function 'note-embeddings--search)
                 (lambda (_query _excluded callback) (funcall callback nil '(error "Ollama down")))))
        (funcall (funcall (note-embeddings--async nil) (lambda (action) (push action actions) nil))
                 "tires"))
      (expect 'message :to-have-been-called-with "Note search failed: %s" "Ollama down")
      (expect (reverse actions) :to-equal '([indicator running] flush [indicator failed] refresh))))

  (it "is quiet about a search that worked"
    (spy-on 'message)
    (cl-letf (((symbol-function 'note-embeddings--search)
               (lambda (_query _excluded callback) (funcall callback nil))))
      (funcall (funcall (note-embeddings--async nil) #'ignore) "tires"))
    (expect 'message :not :to-have-been-called)))

(defun note-embeddings-tests--visible (string)
  "Return the text of STRING that shows, without its properties."
  (mapconcat (lambda (i) (if (get-text-property i 'invisible string) "" (string (aref string i))))
             (number-sequence 0 (1- (length string)))
             ""))

(defun note-embeddings-tests--faces (string)
  "Return (FACE TEXT) for each run of STRING with a face."
  (seq-keep (lambda (i)
              (when-let* ((face (get-text-property i 'face string))
                          ((or (zerop i) (not (eq face (get-text-property (1- i) 'face string))))))
                (list face (substring-no-properties
                            string i (next-single-property-change i 'face string (length string))))))
            (number-sequence 0 (1- (length string)))))

(describe "note-embeddings--note-line"
  (it "names the note by its title, then its context and score in shadow"
    (let ((line (note-embeddings--note-line '(0.5 "i" "/n/a.org" 9 "Tires" "Car > Notes" nil))))
      (expect line :to-equal "Tires  Car > Notes  0.50")
      (expect (note-embeddings-tests--faces line) :to-equal '((shadow "  Car > Notes  0.50"))))
    (expect (note-embeddings--note-line '(0.25 "i" "/n/x.org" 1 "X" "" nil)) :to-equal "X  0.25"))

  (it "shows no score for a note found by words alone"
    (expect (note-embeddings--note-line '(nil "i" "/n/a.org" 9 "Day" "Notes" "x")) :to-equal "Day  Notes")
    (expect (note-embeddings--note-line '(nil "i" "/n/a.org" 1 "File" "" "")) :to-equal "File")))

(describe "note-embeddings--excerpt"
  (it "keeps a line whose first match shows early, up to 300 characters"
    (let ((line (concat "the " (propertize "dog" 'face 'consult-highlight-match) " limps")))
      (expect (note-embeddings--excerpt line) :to-equal "the dog limps")
      (expect (note-embeddings-tests--faces (note-embeddings--excerpt line))
              :to-equal '((consult-highlight-match "dog"))))
    (expect (note-embeddings--excerpt (make-string 300 ?a)) :to-equal (make-string 300 ?a))
    (expect (note-embeddings--excerpt (make-string 301 ?a)) :to-equal (concat (make-string 300 ?a) "…")))

  (it "starts a word or so before a match that lies far in"
    (let* ((line (concat (mapconcat #'identity (make-list 20 "word") " ") " "
                         (propertize "dog" 'face 'consult-highlight-match) " limps"))
           (excerpt (note-embeddings--excerpt line)))
      (expect excerpt :to-equal "…word word word word word word dog limps")
      (expect (note-embeddings-tests--faces excerpt)
              :to-equal '((shadow "…") (consult-highlight-match "dog")))))

  (it "cuts the start for a first match at column 60 or past it, at the first word 30 before it"
    (let ((match (lambda (word) (propertize word 'face 'consult-highlight-match))))
      (expect (note-embeddings--excerpt (concat (make-string 58 ?a) " " (funcall match "dog")))
              :to-equal (concat (make-string 58 ?a) " dog"))
      ;; a word starts at 29 and at 31, the match at 60
      (expect (note-embeddings--excerpt (concat (make-string 28 ?a) " z " (make-string 29 ?b)
                                                (funcall match "dog")))
              :to-equal (concat "…" (make-string 29 ?b) "dog"))
      ;; the first match decides, though it is one letter at the start
      (expect (note-embeddings--excerpt (concat (funcall match "a") " " (make-string 100 ?x) " "
                                                (funcall match "dog")))
              :to-equal (concat "a " (make-string 100 ?x) " dog"))))

  (it "keeps the first match and cuts nothing but the ends, whatever the line"
    (tc/checking "excerpt" 100
        [before (gen/choose 0 400)
         after (gen/choose 0 400)
         words (gen/elements '("a" "bb" "ccc "))]
      (let* ((pad (lambda (n) (substring (apply #'concat (make-list (1+ n) words)) 0 n)))
             (line (concat (funcall pad before) (propertize "dog" 'face 'consult-highlight-match)
                           (funcall pad after)))
             (excerpt (note-embeddings--excerpt line))
             (body (string-remove-suffix "…" (string-remove-prefix "…" excerpt))))
        (expect (string-search body line) :to-be-truthy)
        (expect (<= (length body) 300) :to-be t)
        (expect (string-prefix-p "…" excerpt) :to-be (< 0 (string-search body line)))
        (expect (string-suffix-p "…" excerpt) :to-be (< (+ (string-search body line) (length body))
                                                         (length line)))
        (expect (car (note-embeddings-tests--faces body)) :to-equal '(consult-highlight-match "dog"))))))

(describe "note-embeddings--candidates"
  (it "gives each line of a note a candidate, the note's line its group"
    (let ((candidates (note-embeddings--candidates
                       (list (list 0.5 "a" "/n/a.org" 9 "Tires" "Car" nil
                                   (list (cons 9 (concat "new " (propertize "tires" 'face 'consult-highlight-match)))
                                         (cons 40 "more")))
                             '(nil "b" "/n/b.org" 3 "Day" "" "" ((3 . "more")))))))
      (expect (mapcar #'note-embeddings-tests--visible candidates) :to-equal '("new tires" "more" "more"))
      (expect (seq-uniq candidates) :to-equal candidates)
      (expect (mapcar (lambda (candidate) (get-text-property 0 'consult--candidate candidate)) candidates)
              :to-equal '(("/n/a.org" 9 . "new tires") ("/n/a.org" 40 . "more") ("/n/b.org" 3 . "more")))
      (expect (mapcar (lambda (candidate) (get-text-property 0 'consult--group candidate)) candidates)
              :to-equal '("Tires  Car  0.50" "Tires  Car  0.50" "Day"))
      (expect (note-embeddings-tests--faces (car candidates)) :to-equal '((consult-highlight-match "tires")))))

  (it "opens a line that reads as the note's title at the note's start"
    (expect (mapcar (lambda (candidate) (get-text-property 0 'consult--candidate candidate))
                    (note-embeddings--candidates
                     (list (list nil "a" "/n/a.org" 1 "December notes" "" ""
                                 (list (cons 1 (concat (propertize "December" 'face 'consult-highlight-match)
                                                       " notes"))
                                       (cons 1 "December notes, more"))))))
            :to-equal '(("/n/a.org" 1) ("/n/a.org" 1 . "December notes, more"))))

  (it "gives none for no results"
    (expect (note-embeddings--candidates nil) :to-be nil)))

(defmacro note-embeddings-tests--with-state (&rest body)
  "Run BODY with `state', `file', `opened', `jumps' and `visited' bound.
`state' comes from `note-embeddings--state' over stand-ins for consult,
which the batch tier does not install; `file' is a folded Org file."
  (declare (indent 0))
  `(let* ((file (make-temp-file "ne-state" nil ".org"
                                "* A\n** B\n:PROPERTIES:\n:ID: b\n:END:\nbody\n"))
          (opened nil)
          (jumps nil)
          (visited nil))
     (unwind-protect
         (cl-letf (((symbol-function 'consult--temporary-files)
                    (lambda ()
                      (lambda (&optional name)
                        (push name opened)
                        (and name (find-file-noselect name)))))
                   ((symbol-function 'consult--jump-state)
                    (lambda ()
                      (lambda (action marker)
                        (push (list action (and marker (marker-position marker))) jumps))))
                   ((symbol-function 'consult--file-action)
                    (lambda (name) (push name visited) (find-file-noselect name))))
           (with-current-buffer (find-file-noselect file)
             (org-mode)
             (org-overview))
           (let ((state (note-embeddings--state)))
             ,@body))
       (kill-buffer (find-buffer-visiting file))
       (delete-file file))))

(defun note-embeddings-tests--body-shown-p (file)
  "Return non-nil when the body line of FILE's buffer shows."
  (with-current-buffer (find-buffer-visiting file)
    (goto-char (point-min))
    (search-forward "body")
    (not (invisible-p (point)))))

(describe "note-embeddings--state"
  (it "previews a note through a temporary buffer, its entry unfolded"
    (note-embeddings-tests--with-state
      (funcall state 'preview (list file 5))
      (expect opened :to-equal (list file))
      (expect jumps :to-equal '((preview 5)))
      (expect (note-embeddings-tests--body-shown-p file) :to-be t)))

  (it "previews and visits the chosen line, its entry unfolded"
    (note-embeddings-tests--with-state
      (funcall state 'preview (cons file (cons 5 "body")))
      (expect jumps :to-equal '((preview 36)))
      (expect (note-embeddings-tests--body-shown-p file) :to-be t)
      (with-current-buffer (find-buffer-visiting file) (org-overview))
      (funcall state 'return (cons file (cons 5 "body")))
      (expect (car jumps) :to-equal '(return 36))
      (expect (note-embeddings-tests--body-shown-p file) :to-be t)))

  (it "lets the temporary buffers go with no note to show"
    (note-embeddings-tests--with-state
      (funcall state 'exit nil)
      (funcall state 'preview nil)
      (expect opened :to-equal '(nil nil))
      (expect jumps :to-equal '((preview nil) (exit nil)))
      (expect (note-embeddings-tests--body-shown-p file) :to-be nil)))

  (it "visits the chosen note in a buffer of its own, its entry unfolded"
    (note-embeddings-tests--with-state
      (funcall state 'return (list file 5))
      (expect opened :to-equal nil)
      (expect visited :to-equal (list file))
      (expect jumps :to-equal '((return 5)))
      (expect (note-embeddings-tests--body-shown-p file) :to-be t)))

  (it "leaves a buffer outside Org as it is"
    (note-embeddings-tests--with-state
      (with-current-buffer (find-buffer-visiting file) (fundamental-mode))
      (funcall state 'preview (list file 5))
      (expect jumps :to-equal '((preview 5))))))

(describe "note-embeddings--location-marker"
  (it "marks the position in the file, kept inside the buffer"
    (let ((file (make-temp-file "ne-loc" nil ".org" "* one\n* two\n")))
      (unwind-protect
          (progn
            (expect (marker-position (note-embeddings--location-marker (list file 7) #'find-file-noselect))
                    :to-equal 7)
            (expect (marker-position (note-embeddings--location-marker (list file 999) #'find-file-noselect))
                    :to-equal 13))
        (kill-buffer (find-buffer-visiting file))
        (delete-file file))))

  (it "marks the line past the position that reads as the line, else the position"
    (let ((file (make-temp-file "ne-loc" nil ".org" "* one\n* two\nsome text\n")))
      (unwind-protect
          (progn
            (expect (marker-position (note-embeddings--location-marker (cons file (cons 1 "two"))
                                                                       #'find-file-noselect))
                    :to-equal 7)
            (expect (marker-position (note-embeddings--location-marker
                                      (cons file (cons 1 (concat "some " (propertize "text" 'face 'consult-highlight-match))))
                                      #'find-file-noselect))
                    :to-equal 18)
            (expect (marker-position (note-embeddings--location-marker (cons file (cons 7 "one"))
                                                                       #'find-file-noselect))
                    :to-equal 7))
        (kill-buffer (find-buffer-visiting file))
        (delete-file file)))))

(defconst note-embeddings-tests--org-word-gen
  (gen/elements '("dog" "Dog" "limping" "vet" "x1" "é" "the"))
  "Generator of the words of Org lines.")

(defconst note-embeddings-tests--org-line-gen
  (gen/one-of
   (list (gen/fmap (lambda (parts) (apply #'concat parts))
                   (gen/not-empty
                    (gen/list (gen/one-of
                               (list note-embeddings-tests--org-word-gen
                                     (gen/fmap (lambda (word) (format "[[id:x][%s]]" word))
                                               note-embeddings-tests--org-word-gen)
                                     (gen/return "[[https://e.x]]")
                                     (gen/elements '(" " "  " "\t" ", ")))))))
         (gen/fmap (lambda (word) (concat "* " word)) note-embeddings-tests--org-word-gen)
         (gen/fmap (lambda (word) (concat "** " word " :tag:")) note-embeddings-tests--org-word-gen)
         (gen/return ":PROPERTIES:\n:ID: x\n:END:")
         (gen/return "#+title: T")
         (gen/return "")))
  "Generator of Org lines: words with links and runs of blanks, headings, drawers, keywords.")

(describe "note-embeddings--find-line"
  (it "finds the line past point that reads as the one shown, at its first match"
    (with-temp-buffer
      (insert "* Top :tag:\nthe dog\n** Vet\nsee [[id:x][the  vet]] for the   limping dog\n")
      (goto-char (point-min))
      (expect (note-embeddings--find-line
               (concat "see the vet for the " (propertize "limping" 'face 'consult-highlight-match) " dog"))
              :to-equal (save-excursion (search-forward "limping") (match-beginning 0)))
      (expect (note-embeddings--find-line "Top") :to-equal 1)
      (expect (note-embeddings--find-line "Vet")
              :to-equal (save-excursion (search-forward "** Vet") (match-beginning 0)))
      (expect (point) :to-equal 1)
      (expect (note-embeddings--find-line "missing words") :to-be nil)
      (expect (note-embeddings--find-line "...") :to-be nil)))

  (it "puts point on the match as a word, not inside another word"
    (with-temp-buffer
      (insert "hotdog and dog\ndogma and dog\n")
      (goto-char (point-min))
      (expect (note-embeddings--find-line
               (concat "hotdog and " (propertize "dog" 'face 'consult-highlight-match)))
              :to-equal 12)
      (expect (note-embeddings--find-line
               (concat "dogma and " (propertize "dog" 'face 'consult-highlight-match)))
              :to-equal 26)))

  (it "puts point on the first match, in its own case, past link targets the line hides"
    (with-temp-buffer
      (insert "a b dog\nsee [[https://dog.example][the site]] about Dog\n")
      (goto-char (point-min))
      (expect (note-embeddings--find-line
               (concat (propertize "a" 'face 'consult-highlight-match) " b "
                       (propertize "dog" 'face 'consult-highlight-match)))
              :to-equal 1)
      (expect (note-embeddings--find-line
               (concat "see the site about " (propertize "Dog" 'face 'consult-highlight-match)))
              :to-equal (save-excursion (search-forward "about ") (point)))))

  (it "stays at the line's start for a match it cannot find as a word"
    (with-temp-buffer
      (insert "xyz\n")
      (goto-char (point-min))
      (expect (note-embeddings--find-line (concat "x" (propertize "y" 'face 'consult-highlight-match) "z"))
              :to-equal 1)))

  (it "starts at the start of the line point is on"
    (with-temp-buffer
      (insert "the dog\n")
      (goto-char 5)
      (expect (note-embeddings--find-line "the dog") :to-equal 1)))

  (it "starts at point"
    (with-temp-buffer
      (insert "the dog\n* Two\nthe dog\n")
      (goto-char (point-min))
      (search-forward "* Two")
      (expect (note-embeddings--find-line "the dog")
              :to-equal (save-excursion (search-forward "the dog") (match-beginning 0)))))

  (it "finds each line of a section past its start, on a line that reads as it"
    (tc/checking "find line" 100
        [lines (gen/list note-embeddings-tests--org-line-gen)]
      (with-temp-buffer
        (insert (string-join lines "\n") "\n")
        (pcase-dolist (`(,_ ,pos ,_ ,text)
                       (note-embeddings--sections (list (list "f" "/n/f.org" 0 1 "File" "File" nil nil nil))))
          ;; the top of a file note starts with its title, which no line of the file reads as
          (dolist (line (if (= pos (point-min)) (cdr (split-string text "\n")) (split-string text "\n")))
            (when (string-match-p "[[:alnum:]]" line)
              (goto-char pos)
              (let ((found (note-embeddings--find-line line)))
                (expect found :to-be-truthy)
                (goto-char found)
                (expect (note-embeddings--clean (buffer-substring-no-properties (pos-bol) (pos-eol)))
                        :to-equal line)))))))))

(describe "note-embeddings--note-id-at-point"
  (it "takes the id of the nearest note above point in Org"
    (with-temp-buffer
      (org-mode)
      (insert "* A\n:PROPERTIES:\n:ID: a-id\n:END:\n** B\ntext")
      (expect (note-embeddings--note-id-at-point) :to-equal "a-id")
      (fundamental-mode)
      (expect (note-embeddings--note-id-at-point) :to-equal nil))))

(defmacro note-embeddings-tests--with-consult (&rest body)
  "Run BODY with stand-ins for consult that record the read in `read'.
`read' holds the table, then the keyword options; each async step reads
as a list of its name and arguments."
  (declare (indent 0))
  `(let ((read nil))
     (with-fake-feature 'consult
       (cl-letf (((symbol-function 'consult--read)
                  (lambda (table &rest options) (setq read (cons table options)) nil))
                 ((symbol-function 'consult--async-pipeline)
                  (lambda (&rest steps) (cons 'pipeline steps)))
                 ((symbol-function 'consult--async-min-input)
                  (lambda (&rest args) (cons 'min-input args)))
                 ((symbol-function 'consult--async-throttle)
                  (lambda (&rest args) (cons 'throttle args)))
                 ((symbol-function 'consult--async-split)
                  (lambda (&rest args) (cons 'split args)))
                 ((symbol-function 'consult--async-indicator)
                  (lambda (&rest args) (cons 'indicator args)))
                 ((symbol-function 'consult--async-refresh)
                  (lambda (&rest args) (cons 'refresh args)))
                 ((symbol-function 'note-embeddings--async)
                  (lambda (excluded) (list 'search excluded)))
                 ((symbol-function 'note-embeddings--state) (lambda () 'state))
                 ((symbol-function 'note-embeddings--ready-p) (lambda () t)))
         ,@body))))

(describe "search-notes-by-meaning"
  (it "loads consult, which it may run before anything else does"
    (note-embeddings-tests--with-consult
      (let* ((note-embeddings--synced t)
             (required nil)
             (fake (symbol-function 'require)))
        (cl-letf (((symbol-function 'require)
                   (lambda (feature &rest args) (push feature required) (apply fake feature args))))
          (search-notes-by-meaning))
        (expect (memq 'consult required) :to-be-truthy))))

  (it "reads the query with an async search, three characters at least"
    (note-embeddings-tests--with-consult
      (let ((note-embeddings--synced t))
        (search-notes-by-meaning)
        (pcase-let ((`(,table . ,options) read))
          (expect table :to-equal '(pipeline (min-input 3) (throttle) (search nil)))
          (expect (funcall (plist-get options :async-wrap) 'inner)
                  :to-equal '(pipeline (split none) inner (indicator) (refresh)))
          (expect (list (plist-get options :prompt) (plist-get options :initial)
                        (plist-get options :history) (plist-get options :sort)
                        (plist-get options :require-match) (plist-get options :lookup)
                        (plist-get options :group) (plist-get options :state)
                        (plist-member options :annotate))
                  :to-equal (list "Notes by meaning: " nil 'note-embeddings--history nil
                                  t #'consult--lookup-candidate #'consult--group-prop
                                  'state nil))))))

  (it "brings the whole index up to date on the first search of a session"
    (note-embeddings-tests--with-consult
      (let ((note-embeddings--synced nil))
        (spy-on 'note-embeddings--queue)
        (search-notes-by-meaning)
        (search-notes-by-meaning)
        (expect (spy-calls-all-args 'note-embeddings--queue) :to-equal '((t)))
        (expect note-embeddings--synced :to-be t))))

  (it "starts from a region's words and leaves out the note that holds them"
    (note-embeddings-tests--with-consult
      (let ((note-embeddings--synced t))
        (with-temp-buffer
          (org-mode)
          (insert "* A\n:PROPERTIES:\n:ID: a-id\n:END:\nsome words\n")
          (search-backward "some")
          (set-mark (point))
          (end-of-line)
          (activate-mark)
          (call-interactively #'search-notes-by-meaning))
        (expect (car read) :to-equal '(pipeline (min-input 3) (throttle) (search "a-id")))
        (expect (plist-get (cdr read) :initial) :to-equal "some words"))))

  (it "starts the index and says so while it holds no note"
    (let ((note-embeddings-database "/no/such/index.db"))
      (spy-on 'require)
      (spy-on 'note-embeddings--queue)
      (spy-on 'message)
      (search-notes-by-meaning)
      (expect 'note-embeddings--queue :to-have-been-called-with t)
      (expect 'message :to-have-been-called))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

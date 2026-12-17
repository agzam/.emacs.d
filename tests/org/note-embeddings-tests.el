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
      (expect (note-embeddings--document "m" '("i" "/n" 0 1 "T" "T" nil ("work" "car") ("Alias A" "B"))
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
ROWS are (ID PATH LEVEL POS TITLE FILE-TITLE OUTLINE TAGS ALIASES) with
TAGS and ALIASES as lists."
  (let* ((file (expand-file-name "vulpea.db" note-embeddings-tests--dir))
         (db (sqlite-open file)))
    (unwind-protect
        (progn
          (sqlite-execute db "DROP TABLE IF EXISTS notes")
          (sqlite-execute db (concat "CREATE TABLE notes (id NOT NULL PRIMARY KEY, path NOT NULL,"
                                     " level NOT NULL, pos NOT NULL, title NOT NULL,"
                                     " file_title, outline_path, tags, aliases)"))
          (dolist (row rows file)
            (pcase-let ((`(,id ,path ,level ,pos ,title ,file-title ,outline ,tags ,aliases) row))
              (sqlite-execute
               db "INSERT INTO notes VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
               (list (prin1-to-string id) (prin1-to-string path) level pos
                     (prin1-to-string title)
                     (and file-title (prin1-to-string file-title))
                     (and outline (prin1-to-string outline))
                     (prin1-to-string (if tags (json-serialize (vconcat tags)) "null"))
                     (prin1-to-string (if aliases (json-serialize (vconcat aliases)) "null")))))))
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

    (it "adds the meta table and the tags column to an index that lacks them"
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
                (expect (list (sqlite-select reopened "SELECT id, tags FROM notes")
                              (sqlite-select reopened "SELECT count(*) FROM meta"))
                        :to-equal '((("a" "[]")) ((0))))
              (sqlite-close reopened)))))))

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
    (it "keeps the note's tags as a JSON array"
      (let ((note-embeddings-dimensions 2))
        (note-embeddings--store db (list (list "s" "/n/a.org" 1 10 "S" "A" nil '("work")) "" "h") [1.0 0.0])
        (note-embeddings--store db (list (list "t" "/n/a.org" 1 20 "T" "A" nil nil) "" "h") [1.0 0.0])
        (expect (sqlite-select db "SELECT id, tags FROM notes ORDER BY id")
                :to-equal '(("s" "[\"work\"]") ("t" "[]")))))

    (it "replaces what it holds for a note"
      (let ((note-embeddings-dimensions 2))
        (note-embeddings--store db (list (list "s" "/n/a.org" 1 10 "Old" "A" nil) "" "h1") [1.0 0.0])
        (note-embeddings--store db (list (list "s" "/n/b.org" 2 20 "New" "B" '("Top")) "" "h2") [0.0 1.0])
        (expect (sqlite-select db "SELECT id, path, pos, title, context, hash, scale FROM notes")
                :to-equal `(("s" "/n/b.org" 20 "New" "B > Top" "h2" ,(/ 1.0 127))))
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

    (it "reads the printed values, the outline and the JSON tags and aliases"
      (expect (note-embeddings--vulpea-notes
               (note-embeddings-tests--vulpea-db
                '(("a" "/n/x.org" 0 1 "X" "X" nil ("work") ("Ex" "Why \"so\""))
                  ("b" "/n/x.org" 2 40 "B" "X" ("Top") nil nil))))
              :to-equal '(("a" "/n/x.org" 0 1 "X" "X" nil ("work") ("Ex" "Why \"so\""))
                          ("b" "/n/x.org" 2 40 "B" "X" ("Top") nil nil)))))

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

    (it "keeps the tags of each note, and fills missing ones without embedding"
      (let ((note-embeddings-model "m") (note-embeddings-dimensions 2)
            (note-embeddings-models '(("m" :query "q:%s" :document "%s\n%s"))))
        (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
        (expect (note-embeddings-tests--select "SELECT id, tags FROM notes ORDER BY id")
                :to-equal '(("a" "[]") ("b" "[\"work\"]")))
        (sqlite-execute db "UPDATE notes SET tags = '[]'")
        (set calls nil)
        (expect (note-embeddings--sync db notes nil (note-embeddings-tests--fake-embed calls))
                :to-equal 0)
        (expect (symbol-value calls) :to-equal nil)
        (expect (note-embeddings-tests--select "SELECT id, tags FROM notes ORDER BY id")
                :to-equal '(("a" "[]") ("b" "[\"work\"]")))))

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
                                      "" "hash")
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
                    (lambda (_time _repeat fn &rest args) (apply fn args) 'timer)))
           ,@body)
       (when note-embeddings--db (sqlite-close note-embeddings--db))
       (delete-file note-embeddings-database))))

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

  (it "scores nothing in the url callback: the first slice gets a step of its own"
    (note-embeddings-tests--with-index note-embeddings-tests--notes
      (let ((pending nil)
            (scored nil))
        (cl-letf (((symbol-function 'run-at-time)
                   (lambda (time repeat fn &rest args)
                     (setq pending (cons (list time repeat) (cons fn args)))
                     'first-slice))
                  ((symbol-function 'note-embeddings--score)
                   (lambda (_query rows) (push rows scored) nil))
                  ((symbol-function 'note-embeddings--embed)
                   (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
          (note-embeddings--search "tires" nil #'ignore))
        (expect scored :to-be nil)
        (expect note-embeddings--search :to-be 'first-slice)
        (expect (seq-take pending 2) :to-equal '((0 nil) note-embeddings--scan)))))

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
           (got nil))
      (unwind-protect
          (cl-letf (((symbol-function 'note-embeddings--embed)
                     (lambda (_inputs callback) (funcall callback [[1.0 0.0 0.0]]))))
            (note-embeddings--search "old" nil (lambda (&rest _) (push 'old got)))
            (note-embeddings--search "new" nil (lambda (&rest _) (push 'new got)))
            (accept-process-output-until (lambda () got) 2)
            (accept-process-output nil 0.1)
            (expect got :to-equal '(new)))
        (note-embeddings--cancel)
        (sqlite-close note-embeddings--db)
        (delete-file note-embeddings-database)))))

(describe "note-embeddings--async"
  (it "turns the input into a search and hands its notes to the sink"
    (let ((actions nil))
      (cl-letf (((symbol-function 'note-embeddings--search)
                 (lambda (query excluded callback)
                   (funcall callback (list (list 0.75 "id" "/n/a.org" 3 query "File > " excluded))))))
        (let ((async (funcall (note-embeddings--async "ex") (lambda (action) (push action actions) nil))))
          (funcall async "tires")
          (funcall async "tires")))
      (let ((candidates (seq-find #'consp actions)))
        (expect (substring-no-properties (car candidates)) :to-equal "tires  File > ")
        (expect (get-text-property 0 'consult--candidate (car candidates)) :to-equal '("/n/a.org" . 3)))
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

(describe "note-embeddings--candidate"
  (it "shows the title with its context, and the score beside it"
    (let ((candidate (note-embeddings--candidate '(0.5 "i" "/n/a.org" 9 "Tires" "Car > Notes"))))
      (expect (substring-no-properties candidate) :to-equal "Tires  Car > Notes")
      (expect (note-embeddings--annotate candidate) :to-equal "  0.50")
      (expect (substring-no-properties (note-embeddings--candidate '(0.5 "i" "/n/a.org" 1 "Car" "")))
              :to-equal "Car")))

  (it "scores a one-letter title too"
    (expect (note-embeddings--annotate (note-embeddings--candidate '(0.25 "i" "/n/x.org" 1 "X" "")))
            :to-equal "  0.25")))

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
      (funcall state 'preview (cons file 5))
      (expect opened :to-equal (list file))
      (expect jumps :to-equal '((preview 5)))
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
      (funcall state 'return (cons file 5))
      (expect opened :to-equal nil)
      (expect visited :to-equal (list file))
      (expect jumps :to-equal '((return 5)))
      (expect (note-embeddings-tests--body-shown-p file) :to-be t)))

  (it "leaves a buffer outside Org as it is"
    (note-embeddings-tests--with-state
      (with-current-buffer (find-buffer-visiting file) (fundamental-mode))
      (funcall state 'preview (cons file 5))
      (expect jumps :to-equal '((preview 5))))))

(describe "note-embeddings--location-marker"
  (it "marks the position in the file, kept inside the buffer"
    (let ((file (make-temp-file "ne-loc" nil ".org" "* one\n* two\n")))
      (unwind-protect
          (progn
            (expect (marker-position (note-embeddings--location-marker (cons file 7) #'find-file-noselect))
                    :to-equal 7)
            (expect (marker-position (note-embeddings--location-marker (cons file 999) #'find-file-noselect))
                    :to-equal 13))
        (kill-buffer (find-buffer-visiting file))
        (delete-file file)))))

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
                        (plist-get options :annotate) (plist-get options :state))
                  :to-equal (list "Notes by meaning: " nil 'note-embeddings--history nil
                                  t #'consult--lookup-candidate #'note-embeddings--annotate
                                  'state))))))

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

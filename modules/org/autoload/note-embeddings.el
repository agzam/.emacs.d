;;; modules/org/autoload/note-embeddings.el -*- lexical-binding: t; -*-
;; Search of Vulpea notes by meaning.  A batch Emacs keeps a SQLite index
;; of note vectors from a local Ollama model; a search embeds its query the
;; same way and ranks the notes by cosine similarity, a slice per timer.

(require 'cl-lib)
(require 'subr-x)
(require 'url-http)

;; url-http declares it without a value, so the declaration stays there
(defvar url-http-end-of-headers)

(defconst note-embeddings--file (or load-file-name buffer-file-name)
  "This file, which the index worker loads.")

(defvar note-embeddings-model "qwen3-embedding:0.6b"
  "The Ollama model that embeds notes and queries.")

(defvar note-embeddings-dimensions 512
  "Parts of each vector to keep; the model must be trained for such cuts.")

(defvar note-embeddings-ollama-url "http://localhost:11434"
  "Where Ollama listens.")

(defvar note-embeddings-database
  (and (boundp 'doom-cache-dir) (expand-file-name "note-embeddings.db" doom-cache-dir))
  "The SQLite file that holds the note vectors.")

(defvar note-embeddings-max-chars 8000
  "Characters of a note's text the model gets, about 2000 tokens.")

(defvar note-embeddings-num-ctx 8192
  "Tokens of context Ollama loads the model with; the longest document must fit.")

(defvar note-embeddings-lines 3
  "Lines of its text a note shows in the search results.")

(defvar note-embeddings-models
  '(("embeddinggemma"
     :query "task: search result | query: %s"
     :document "title: none | text: %s\n%s")
    ("qwen3-embedding:0.6b"
     :query "Instruct: Given a search query or a passage from personal notes, retrieve the notes on the same subject\nQuery:%s"
     :document "%s\n%s")
    ("nomic-embed-text"
     :query "search_query: %s"
     :document "search_document: %s\n%s")
    ("bge-m3" :query "%s" :document "%s\n%s"))
  "Ollama embedding models with the formats their training expects.
A :document format takes the title of a note, then the rest of its text.")

;;; Note text

(defconst note-embeddings--drawer-start-re "^[ \t]*:[[:alnum:]_-]+:[ \t]*$"
  "A line that opens an Org drawer.")

(defconst note-embeddings--drawer-end-re "^[ \t]*:END:[ \t]*$"
  "A line that closes an Org drawer.")

(defconst note-embeddings--noise-line-re
  (rx bol (* blank)
      (or (seq "#+" (* nonl))
          (seq "#" (or blank eol) (* nonl))
          (seq (or "SCHEDULED:" "DEADLINE:" "CLOSED:" "CLOCK:") (* nonl)))
      eol)
  "A line with no words for the model: keyword, comment, planning, clock.")

(defconst note-embeddings--link-re
  "\\[\\[\\([^]]+\\)\\]\\(?:\\[\\([^]]*\\)\\]\\)?\\]"
  "An Org bracket link; group 1 is the target, group 2 the description.")

(defconst note-embeddings--heading-re
  "^\\*+[ \t]+\\(.*?\\)\\(?:[ \t]+:\\(?:[[:alnum:]_@#%]+:\\)+\\)?[ \t]*$"
  "An Org heading; group 1 is its text without tags.")

(defun note-embeddings--link-text (target description)
  "Return the words a link to TARGET with DESCRIPTION reads as."
  (cond ((and description (not (string-empty-p description))) description)
        ((string-prefix-p "id:" target) "")
        (t target)))

(defun note-embeddings--plain-links (string)
  "Return STRING with each Org link replaced by the words it reads as."
  ;; the match data the function gets is that of the link it is passed
  (replace-regexp-in-string
   note-embeddings--link-re
   (lambda (link)
     (note-embeddings--link-text (match-string 1 link) (match-string 2 link)))
   string t t))

(defun note-embeddings--subtree-end (pos level)
  "Return where the subtree of the LEVEL heading at POS ends.
Level 0 stands for the file, whose subtree is the whole buffer."
  (if (zerop level)
      (point-max)
    (save-excursion
      (goto-char pos)
      (end-of-line)
      (if (re-search-forward (format "^\\*\\{1,%d\\} " level) nil t)
          (match-beginning 0)
        (point-max)))))

(defun note-embeddings--outside (beg end inner)
  "Return the (FROM . TO) parts of BEG to END that no range of INNER covers.
INNER holds (FROM . TO) ranges inside BEG to END, sorted by FROM."
  (pcase-let ((`(,from . ,parts)
               (seq-reduce (pcase-lambda (`(,from . ,parts) `(,start . ,stop))
                             (cons (max from stop)
                                   (if (< from start)
                                       (cons (cons from start) parts)
                                     parts)))
                           inner
                           (list beg))))
    (reverse (if (< from end) (cons (cons from end) parts) parts))))

(defun note-embeddings--clean (text)
  "Return TEXT without the Org markup that carries no words.
Drawers, keywords, comments, planning and clock lines go, links read as
their descriptions, headings lose their stars and tags."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    ;; walks buffer text: there is no sequence to map over
    (while (not (eobp))
      (cond ((and (looking-at-p note-embeddings--drawer-start-re)
                  (not (looking-at-p note-embeddings--drawer-end-re))
                  (save-excursion
                    (re-search-forward note-embeddings--drawer-end-re nil t)))
             (delete-region (point)
                            (progn (re-search-forward note-embeddings--drawer-end-re)
                                   (min (point-max) (1+ (point))))))
            ((looking-at-p note-embeddings--noise-line-re)
             (delete-region (point) (min (point-max) (1+ (line-end-position)))))
            (t (forward-line 1))))
    (thread-last
      (buffer-string)
      (note-embeddings--plain-links)
      (replace-regexp-in-string note-embeddings--heading-re "\\1")
      (replace-regexp-in-string "[ \t]+" " ")
      (replace-regexp-in-string "^ \\| $" "")
      (replace-regexp-in-string "\n\n\n+" "\n\n")
      (string-trim))))

(defun note-embeddings--own-text (beg end inner)
  "Return the text from BEG to END outside the INNER ranges, cleaned.
Only so much raw text is read as can fill `note-embeddings-max-chars'."
  (let ((budget (* 4 note-embeddings-max-chars)))
    (note-embeddings--clean
     (seq-reduce (pcase-lambda (text `(,from . ,to))
                   (if (< (length text) budget)
                       (concat text (buffer-substring-no-properties
                                     from (min to (+ from budget))))
                     text))
                 (note-embeddings--outside beg end inner)
                 ""))))

(defun note-embeddings--context (note)
  "Return the file title and the headings above NOTE, joined by >."
  (pcase-let ((`(,_id ,_path ,level ,_pos ,_title ,file-title ,outline . ,_) note))
    (if (zerop level)
        ""
      (string-join (mapcar #'note-embeddings--plain-links
                           (delq nil (cons file-title outline)))
                   " > "))))

(defun note-embeddings--title (note)
  "Return the title of NOTE after the file title and headings above it."
  (string-join (seq-remove #'string-empty-p
                           (list (note-embeddings--context note) (nth 4 note)))
               " > "))

(defun note-embeddings--spans (notes)
  "Return (NOTE BEG END) for the subtree of each of NOTES, sorted by BEG.
Notes past the end of the buffer are left out."
  (thread-last
    notes
    (mapcar (pcase-lambda ((and note `(,_id ,_path ,level ,pos . ,_)))
              (list note (if (zerop level) (point-min) pos)
                    (note-embeddings--subtree-end pos level))))
    (seq-filter (pcase-lambda (`(,_note ,beg ,_end)) (<= beg (point-max))))
    (seq-sort-by #'cadr #'<)))

(defun note-embeddings--texts (notes)
  "Return (ID TITLE . TEXT) for each of NOTES in the current buffer.
NOTES are rows of `note-embeddings--vulpea-notes' for the file the buffer
holds.  The text of a note is its subtree without the notes inside it."
  (cl-maplist
   (lambda (tail)
     (pcase-let* ((`(,note ,beg ,end) (car tail))
                  (body-beg (if (zerop (nth 2 note))
                                beg
                              (save-excursion (goto-char beg)
                                              (min (point-max) (1+ (line-end-position))))))
                  (inner (thread-last
                           (cdr tail)
                           (seq-take-while (pcase-lambda (`(,_ ,start ,_)) (< start end)))
                           (mapcar (pcase-lambda (`(,_ ,start ,stop)) (cons start stop))))))
       (cons (car note)
             (cons (note-embeddings--title note)
                   (note-embeddings--own-text body-beg end inner)))))
   (note-embeddings--spans notes)))

(defun note-embeddings--file-texts (file notes)
  "Return the texts of NOTES, the rows of FILE, as `note-embeddings--texts'."
  (with-temp-buffer
    (insert-file-contents file)
    (note-embeddings--texts notes)))

(defun note-embeddings--lead (body)
  "Return the first `note-embeddings-lines' lines of BODY that hold any text."
  (string-join (take note-embeddings-lines (split-string body "\n" t "[ \t]+")) "\n"))

(defun note-embeddings--section-starts ()
  "Return where each section of the current buffer starts: its top, then each heading."
  (thread-last
    (seq-reduce (pcase-lambda (`(,pos . ,starts) line)
                  (cons (+ pos (length line) 1)
                        (if (string-match-p "\\`\\*+ " line) (cons pos starts) starts)))
                (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n")
                (list (point-min) (point-min)))
    (cdr)
    (reverse)
    (delete-dups)))

(defun note-embeddings--sections (notes)
  "Return (ID POS HEADING TEXT) for each section of the current buffer.
A section is the top of the file or a heading's own text, up to the next
heading; it belongs to the note of NOTES whose text holds it.  A section
no note holds is left out, and a file note's top starts with its title."
  (let* ((spans (reverse (note-embeddings--spans notes)))
         (starts (note-embeddings--section-starts)))
    (seq-keep
     (pcase-lambda (`(,beg . ,end))
       (when-let* ((owner (car (seq-find (pcase-lambda (`(,_ ,from ,to)) (and (<= from beg) (< beg to)))
                                         spans)))
                   (heading (save-excursion
                              (goto-char beg)
                              (if (looking-at note-embeddings--heading-re)
                                  (note-embeddings--plain-links (match-string-no-properties 1))
                                "")))
                   (text (string-trim
                          (concat (if (and (= beg (point-min)) (zerop (nth 2 owner))) (nth 4 owner) "")
                                  "\n"
                                  (note-embeddings--clean (buffer-substring-no-properties beg end)))))
                   ((not (string-empty-p text))))
         (list (car owner) beg heading text)))
     (cl-mapcar #'cons starts (append (cdr starts) (list (point-max)))))))

(defun note-embeddings--file-sections (file notes)
  "Return the sections of NOTES, the rows of FILE, as `note-embeddings--sections'."
  (with-temp-buffer
    (insert-file-contents file)
    (note-embeddings--sections notes)))

(defun note-embeddings--json-list (json)
  "Return the list JSON holds, nil for an absent or null one."
  (unless (member json '(nil "null"))
    (json-parse-string json :array-type 'list)))

(defun note-embeddings--value (value)
  "Return the Lisp value emacsql printed into the database cell VALUE."
  (if (stringp value) (car (read-from-string value)) value))

(defun note-embeddings--vulpea-notes (file)
  "Return the notes in FILE, Vulpea's database, read without Vulpea.
Each is (ID PATH LEVEL POS TITLE FILE-TITLE OUTLINE TAGS ALIASES CREATED):
emacsql prints each value into its cell, tags and aliases are JSON, and
CREATED is the date of the CREATED property."
  (let ((db (or (sqlite-open file t)
                (error "Cannot read the Vulpea database %s" file))))
    (unwind-protect
        (progn
          (sqlite-pragma db "busy_timeout = 10000")
          (mapcar (lambda (row)
                    (pcase-let ((`(,id ,path ,level ,pos ,title ,file-title ,outline ,tags ,aliases ,created)
                                 (mapcar #'note-embeddings--value row)))
                      (list id path level pos title file-title outline
                            (note-embeddings--json-list tags)
                            (note-embeddings--json-list aliases)
                            created)))
                  (sqlite-select db (concat "SELECT id, path, level, pos, title, file_title,"
                                            " outline_path, tags, aliases, created_at FROM notes"))))
      (sqlite-close db))))

(defconst note-embeddings--date-re
  (rx (= 4 digit) "-" (or (seq "0" (any "1-9")) (seq "1" (any "0-2")))
      "-" (or (seq "0" (any "1-9")) (seq (any "12") digit) (seq "3" (any "01"))))
  "A YYYY-MM-DD date.")

(defun note-embeddings--date (note)
  "Return the YYYY-MM-DD date of NOTE, a row of Vulpea's database, or nil.
Its CREATED date comes first, then the first date in its title, then the
nearest heading above it with a date, then the month of a daily/ file."
  (pcase-let ((`(,_id ,path ,_level ,_pos ,title ,_file-title ,outline ,_tags ,_aliases ,created) note))
    (or (seq-some (lambda (text)
                    (and text (string-match note-embeddings--date-re text) (match-string 0 text)))
                  (cons created (cons title (reverse outline))))
        (and (string-match "/daily/\\([0-9]\\{4\\}-\\(?:0[1-9]\\|1[0-2]\\)\\)-[^/]*\\'" path)
             (concat (match-string 1 path) "-01")))))

(defun note-embeddings--document (model note text)
  "Return what MODEL embeds for NOTE, whose (TITLE . BODY) is TEXT.
The aliases and tags of NOTE go before BODY."
  (pcase-let* ((`(,_id ,_path ,_level ,_pos ,_title ,_file-title ,_outline ,tags ,aliases . ,_)
                note)
               (`(,title . ,body) text)
               (document (format (plist-get (cdr (assoc model note-embeddings-models))
                                            :document)
                                 title
                                 (string-join (seq-remove #'string-empty-p
                                                          (list (string-join aliases ", ")
                                                                (string-join tags ", ")
                                                                body))
                                              "\n"))))
    (substring document 0 (min (length document) note-embeddings-max-chars))))

(defun note-embeddings--query (model text)
  "Return what MODEL embeds for the query TEXT."
  (format (plist-get (cdr (assoc model note-embeddings-models)) :query) text))

;;; Ollama

(defun note-embeddings--request (inputs)
  "Return the JSON body of a request that embeds INPUTS, a list of strings."
  (json-serialize (list :model note-embeddings-model :input (vconcat inputs)
                        :dimensions note-embeddings-dimensions :keep_alive "5m"
                        :options (list :num_ctx note-embeddings-num-ctx))))

(defun note-embeddings--response ()
  "Return the vectors in the Ollama response in the current buffer.
Signal an error when it holds none."
  (goto-char url-http-end-of-headers)
  (let ((json (json-parse-buffer :object-type 'plist)))
    (or (plist-get json :embeddings)
        (error "Ollama: %s" (or (plist-get json :error) "no embeddings")))))

(defun note-embeddings--embed (inputs callback)
  "Embed INPUTS, a list of strings, in the background.
CALLBACK gets the vector of their vectors, or nil and the error."
  (let ((url-request-method "POST")
        (url-request-extra-headers '(("Content-Type" . "application/json")))
        (url-request-data (note-embeddings--request inputs)))
    (url-retrieve (concat note-embeddings-ollama-url "/api/embed")
                  #'note-embeddings--embedded (list callback) t t)))

(defun note-embeddings--embedded (status callback)
  "Hand CALLBACK the vectors in the current response buffer, then kill it.
STATUS is what `url-retrieve' passes."
  (let ((result (condition-case err
                    (if-let* ((failure (plist-get status :error)))
                        (list nil failure)
                      (list (note-embeddings--response)))
                  (error (list nil err)))))
    (kill-buffer (current-buffer))
    (apply callback result)))

(defun note-embeddings--embed-now (inputs)
  "Return the vectors of INPUTS, a list of strings, waiting for Ollama."
  (let* ((url-request-method "POST")
         (url-request-extra-headers '(("Content-Type" . "application/json")))
         (url-request-data (note-embeddings--request inputs))
         (buffer (or (url-retrieve-synchronously
                      (concat note-embeddings-ollama-url "/api/embed") t t 600)
                     (error "Ollama did not answer"))))
    (unwind-protect
        (with-current-buffer buffer
          (note-embeddings--response))
      (kill-buffer buffer))))

;;; Vectors

(defun note-embeddings--scale (vector)
  "Return the step of the 255 levels that cover the parts of VECTOR."
  (let ((top (seq-reduce (lambda (top x) (max top (abs x))) vector 0.0)))
    (if (zerop top) 1.0 (/ top 127.0))))

(defun note-embeddings--quantize (vector)
  "Return (BYTES . SCALE) for VECTOR: each part over SCALE, plus 128.
BYTES carries the coding system `binary', which makes SQLite keep it
as a blob instead of text."
  (let ((scale (note-embeddings--scale vector)))
    (cons (propertize (apply #'unibyte-string
                             (mapcar (lambda (x) (+ 128 (round x scale))) vector))
                      'coding-system 'binary)
          scale)))

(defun note-embeddings--query-vector (vector)
  "Return (PARTS SUM SCALE) for the query VECTOR, quantized as documents are.
PARTS are fixnums; their SUM takes the 128 added to each byte of a
document back out of a dot product."
  (let* ((scale (note-embeddings--scale vector))
         (parts (cl-map 'vector (lambda (x) (round x scale)) vector)))
    (list parts (seq-reduce #'+ parts 0) scale)))

(defun note-embeddings--dot (bytes parts)
  "Return the dot product of the unibyte string BYTES and the vector PARTS."
  ;; a while loop: `seq-reduce' over the bytes runs five times slower
  (let ((sum 0) (i 0) (n (length parts)))
    (while (< i n)
      (setq sum (+ sum (* (aref bytes i) (aref parts i)))
            i (1+ i)))
    sum))

(defun note-embeddings--score (query rows)
  "Return (SCORE . ROWID) for each of ROWS, (ROWID SCALE BYTES), against QUERY.
QUERY comes from `note-embeddings--query-vector'.  A row of another
length, from another model, is left out."
  (pcase-let ((`(,parts ,sum ,scale) query))
    (seq-keep (pcase-lambda (`(,rowid ,row-scale ,bytes))
                (when (= (length bytes) (length parts))
                  (cons (* (- (note-embeddings--dot bytes parts) (* 128 sum))
                           row-scale scale)
                        rowid)))
              rows)))

;;; Database

(defun note-embeddings--open (file)
  "Open the index database FILE, making the tables and columns it lacks."
  (make-directory (file-name-directory file) t)
  (let ((db (sqlite-open file)))
    (sqlite-pragma db "journal_mode = WAL")
    (sqlite-pragma db "busy_timeout = 10000")
    (sqlite-execute db (concat "CREATE TABLE IF NOT EXISTS notes ("
                               "id TEXT PRIMARY KEY, path TEXT NOT NULL,"
                               " pos INTEGER NOT NULL, title TEXT NOT NULL,"
                               " context TEXT NOT NULL, hash TEXT NOT NULL,"
                               " scale REAL NOT NULL, vec BLOB NOT NULL,"
                               " tags TEXT NOT NULL DEFAULT '[]', lead TEXT NOT NULL DEFAULT '',"
                               " date TEXT)"))
    (dolist (column '("tags TEXT NOT NULL DEFAULT '[]'" "lead TEXT NOT NULL DEFAULT ''" "date TEXT"))
      (unless (sqlite-select db "SELECT 1 FROM pragma_table_info('notes') WHERE name = ?"
                             (list (car (split-string column))))
        (sqlite-execute db (concat "ALTER TABLE notes ADD COLUMN " column))))
    (sqlite-execute db "CREATE TABLE IF NOT EXISTS meta (key TEXT PRIMARY KEY, value NOT NULL)")
    (sqlite-execute db (concat "CREATE VIRTUAL TABLE IF NOT EXISTS sections USING fts5("
                               "text, id UNINDEXED, path UNINDEXED, pos UNINDEXED, heading UNINDEXED,"
                               " tokenize = 'porter unicode61 remove_diacritics 2')"))
    db))

(defun note-embeddings--tags (note)
  "Return the tags of NOTE, a row of Vulpea's database, as a JSON array."
  (json-serialize (vconcat (nth 7 note))))

(defun note-embeddings--write-meta (db)
  "Record in DB the model, dimensions, query format and Ollama of its vectors.
Readers outside Emacs embed their queries the same way, and load the model
with the same num_ctx, so Ollama keeps it loaded between their calls."
  (dolist (pair `(("model" . ,note-embeddings-model)
                  ("dimensions" . ,note-embeddings-dimensions)
                  ("query" . ,(plist-get (cdr (assoc note-embeddings-model note-embeddings-models))
                                         :query))
                  ("num_ctx" . ,note-embeddings-num-ctx)
                  ("url" . ,note-embeddings-ollama-url)))
    (sqlite-execute db (concat "INSERT INTO meta (key, value) VALUES (?, ?)"
                               " ON CONFLICT (key) DO UPDATE SET value = excluded.value")
                    (list (car pair) (cdr pair)))))

(defun note-embeddings--hash (document)
  "Return what tells DOCUMENT, and the model that embeds it, from others."
  (secure-hash 'sha1 (format "%s %s\n%s" note-embeddings-model
                             note-embeddings-dimensions document)))

(defun note-embeddings--documents (notes)
  "Return (NOTE DOCUMENT HASH LEAD) for NOTES, rows of Vulpea's database.
LEAD is the first lines of the note's text.  Notes in a file that cannot
be read are left out."
  (mapcan (pcase-lambda (`(,file . ,group))
            (when (file-readable-p file)
              (mapcar (pcase-lambda (`(,id . ,text))
                        (let ((document (note-embeddings--document
                                         note-embeddings-model (assoc id group) text)))
                          (list (assoc id group) document (note-embeddings--hash document)
                                (note-embeddings--lead (cdr text)))))
                      (note-embeddings--file-texts file group))))
          (seq-group-by #'cadr notes)))

(defun note-embeddings--table (rows)
  "Return a hash table from the first value of each of ROWS to its second."
  (let ((table (make-hash-table :test #'equal :size (length rows))))
    (dolist (row rows table)
      (puthash (car row) (cadr row) table))))

(defun note-embeddings--store (db document vector)
  "Write DOCUMENT, a (NOTE DOCUMENT HASH LEAD) list, and its VECTOR into DB."
  (pcase-let ((`((,id ,path ,_level ,pos ,title . ,_) ,_ ,hash ,lead) document)
              (`(,bytes . ,scale) (note-embeddings--quantize vector)))
    (sqlite-execute
     db (concat "INSERT INTO notes (id, path, pos, title, context, tags, lead, date, hash, scale, vec)"
                " VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) ON CONFLICT (id) DO UPDATE SET"
                " path = excluded.path, pos = excluded.pos, title = excluded.title,"
                " context = excluded.context, tags = excluded.tags, lead = excluded.lead,"
                " date = excluded.date, hash = excluded.hash, scale = excluded.scale,"
                " vec = excluded.vec")
     (list id path pos title (note-embeddings--context (car document))
           (note-embeddings--tags (car document)) lead (note-embeddings--date (car document))
           hash scale bytes))))

(defun note-embeddings--all-sections (notes)
  "Return (PATH . SECTIONS) for each readable file that NOTES name."
  (seq-keep (pcase-lambda (`(,file . ,group))
              (when (file-readable-p file)
                (cons file (note-embeddings--file-sections file group))))
            (seq-group-by #'cadr notes)))

(defun note-embeddings--write-sections (db files sections)
  "Replace in DB the sections of FILES, or of every file when FILES is nil.
SECTIONS holds (PATH . SECTIONS) per file, as `note-embeddings--all-sections'
gives them."
  (if files
      (dolist (file files)
        (sqlite-execute db "DELETE FROM sections WHERE path = ?" (list file)))
    (sqlite-execute db "DELETE FROM sections"))
  (pcase-dolist (`(,path . ,file-sections) sections)
    (pcase-dolist (`(,id ,pos ,heading ,text) file-sections)
      (sqlite-execute db (concat "INSERT INTO sections (text, id, path, pos, heading)"
                                 " VALUES (?, ?, ?, ?, ?)")
                      (list text id path pos heading)))))

(defun note-embeddings--sync (db notes files embed)
  "Bring the index DB up to date with NOTES, the rows of Vulpea's database.
FILES limits the work to the notes in them; nil means all notes.  EMBED
takes a list of documents and returns their vectors.  Return the count
of notes embedded."
  (let* ((stored (sqlite-select db "SELECT id, hash, path FROM notes"))
         (hashes (note-embeddings--table stored))
         (alive (note-embeddings--table (mapcar (lambda (note) (list (car note) t)) notes)))
         (gone (seq-keep (pcase-lambda (`(,id ,_ ,path))
                           (and (or (null files) (member path files))
                                (not (gethash id alive))
                                id))
                         stored))
         (scope (if files
                    (seq-filter (lambda (note) (member (nth 1 note) files)) notes)
                  notes))
         (documents (note-embeddings--documents scope))
         (sections (note-embeddings--all-sections scope))
         (fresh (seq-remove (pcase-lambda (`(,note ,_ ,hash))
                              (equal hash (gethash (car note) hashes)))
                            documents)))
    (sqlite-transaction db)
    (note-embeddings--write-meta db)
    (dolist (id gone)
      (sqlite-execute db "DELETE FROM notes WHERE id = ?" (list id)))
    (dolist (document documents)
      (pcase-let ((`((,id ,path ,_level ,pos ,title . ,_) ,_ ,_ ,lead) document))
        (sqlite-execute db (concat "UPDATE notes SET path = ?, pos = ?, title = ?,"
                                   " context = ?, tags = ?, lead = ?, date = ? WHERE id = ?")
                        (list path pos title (note-embeddings--context (car document))
                              (note-embeddings--tags (car document)) lead
                              (note-embeddings--date (car document)) id))))
    (note-embeddings--write-sections db files sections)
    (sqlite-commit db)
    (seq-do-indexed
     (lambda (batch i)
       (let ((vectors (funcall embed (mapcar #'cadr batch))))
         (sqlite-transaction db)
         (cl-mapc (lambda (document vector) (note-embeddings--store db document vector))
                  batch vectors)
         (sqlite-commit db)
         (message "note-embeddings: %d of %d notes embedded"
                  (min (length fresh) (* 16 (1+ i))) (length fresh))))
     (seq-partition fresh 16))
    (length fresh)))

;;;###autoload
(defun note-embeddings-worker ()
  "Update the note index as the job in the next command-line argument says.
A batch Emacs runs this; `note-embeddings--command' builds its job."
  (let* ((job (read (pop command-line-args-left)))
         (note-embeddings-model (plist-get job :model))
         (note-embeddings-dimensions (plist-get job :dimensions))
         (note-embeddings-num-ctx (plist-get job :num-ctx))
         (note-embeddings-ollama-url (plist-get job :url))
         (db (note-embeddings--open (plist-get job :database))))
    (unwind-protect
        (princ (format "embedded %d notes\n"
                       (note-embeddings--sync
                        db (note-embeddings--vulpea-notes (plist-get job :vulpea))
                        (plist-get job :files) #'note-embeddings--embed-now)))
      (sqlite-close db))))

;;; Index upkeep

(defvar note-embeddings--worker nil
  "The running index worker process.")

(defvar note-embeddings--pending nil
  "Files whose notes the next worker indexes, or t for every note.")

(defvar note-embeddings--timer nil
  "Idle timer that starts the index worker.")

(defun note-embeddings--vulpea-db ()
  "Return the file of Vulpea's database."
  (require 'vulpea)
  (symbol-value 'vulpea-db-location))

(defun note-embeddings--command (files)
  "Return the command of a batch Emacs that indexes FILES, or all when t."
  (let ((print-length nil)
        (print-level nil))
    (list (expand-file-name invocation-name invocation-directory)
          "-Q" "--batch"
          "--init-directory" (expand-file-name "note-embeddings/"
                                               (file-name-directory note-embeddings-database))
          "-l" note-embeddings--file
          "-f" "note-embeddings-worker"
          (prin1-to-string (list :database note-embeddings-database
                                 :vulpea (note-embeddings--vulpea-db)
                                 :files (unless (eq files t) files)
                                 :model note-embeddings-model
                                 :dimensions note-embeddings-dimensions
                                 :num-ctx note-embeddings-num-ctx
                                 :url note-embeddings-ollama-url)))))

(defun note-embeddings--queue (files)
  "Index the notes of FILES, or every note when FILES is t, once Emacs idles."
  (setq note-embeddings--pending
        (if (or (eq files t) (eq note-embeddings--pending t))
            t
          (seq-union note-embeddings--pending files)))
  (unless (or note-embeddings--timer (process-live-p note-embeddings--worker))
    (setq note-embeddings--timer (run-with-idle-timer 1 nil #'note-embeddings--start))))

(defun note-embeddings--start ()
  "Start the index worker on the pending files."
  (setq note-embeddings--timer nil)
  (when-let* ((files note-embeddings--pending)
              ((not (process-live-p note-embeddings--worker))))
    (setq note-embeddings--pending nil
          note-embeddings--worker
          (make-process :name "note-embeddings"
                        :buffer (generate-new-buffer " *note-embeddings*")
                        :command (note-embeddings--command files)
                        :connection-type 'pipe
                        :noquery t
                        :sentinel #'note-embeddings--worker-done))))

(defun note-embeddings--worker-done (process _event)
  "Report a failed run of PROCESS, the index worker; start the next run."
  (unless (process-live-p process)
    (let ((buffer (process-buffer process)))
      (unless (zerop (process-exit-status process))
        (message "Note index update failed: %s"
                 (with-current-buffer buffer
                   (string-trim (buffer-substring (max (point-min) (- (point-max) 400))
                                                  (point-max))))))
      (kill-buffer buffer))
    (setq note-embeddings--worker nil)
    (when note-embeddings--pending
      (note-embeddings--start))))

;;;###autoload
(defun note-embeddings-db-updated-h (file _count)
  "Queue FILE, whose notes changed in Vulpea's database, for the index.
Until the first search builds the index, nothing is queued."
  (when (file-exists-p note-embeddings-database)
    (note-embeddings--queue (list file))))

;;; Search

(defvar note-embeddings-slice 100
  "Notes a search step scores before Emacs handles input again.")

(defvar note-embeddings-results 50
  "Notes a search shows.")

(defvar note-embeddings-mark-slice 25
  "Sections a search step marks the words of before Emacs handles input again.")

(defvar note-embeddings--db nil
  "The index database this session reads.")

(defvar note-embeddings--synced nil
  "Non-nil once this session queued every note for the index.")

(defvar note-embeddings--search nil
  "Timer of the running search step.")

(defvar note-embeddings--generation 0
  "Count of the searches started; a search drops results of older ones.")

(defvar note-embeddings--history nil
  "Queries of past note searches.")

(defun note-embeddings--db ()
  "Return the index database, opened read-only on first use.
A read waits at most 200 ms for the worker's lock."
  (or note-embeddings--db
      (let ((db (or (sqlite-open note-embeddings-database t)
                    (error "Cannot read the note index %s" note-embeddings-database))))
        (sqlite-pragma db "busy_timeout = 200")
        (setq note-embeddings--db db))))

(defun note-embeddings--ready-p ()
  "Return non-nil when the index holds a note.
Without the index file, the database this session opened is let go."
  (if (file-exists-p note-embeddings-database)
      (ignore-error sqlite-error
        (sqlite-select (note-embeddings--db) "SELECT 1 FROM notes LIMIT 1"))
    (when note-embeddings--db
      (sqlite-close note-embeddings--db)
      (setq note-embeddings--db nil))))

(defun note-embeddings--cancel ()
  "Stop the running search step, if any."
  (when note-embeddings--search
    (cancel-timer note-embeddings--search)
    (setq note-embeddings--search nil)))

(defun note-embeddings--scan (query after scored done)
  "Score the notes past rowid AFTER against QUERY, a slice per timer.
SCORED holds the (SCORE . ROWID) of the notes scored before; DONE gets
them all in a step of its own once the last slice is in."
  (let* ((rows (sqlite-select (note-embeddings--db)
                              (concat "SELECT rowid, scale, vec FROM notes"
                                      " WHERE rowid > ? ORDER BY rowid LIMIT ?")
                              (list after note-embeddings-slice)))
         (all (append (note-embeddings--score query rows) scored)))
    (setq note-embeddings--search
          (if (< (length rows) note-embeddings-slice)
              (run-at-time 0 nil (lambda ()
                                   (setq note-embeddings--search nil)
                                   (funcall done all)))
            (run-at-time 0 nil #'note-embeddings--scan
                         query (car (car (last rows))) all done)))))

(defvar note-embeddings-words 8
  "Words of a query the word index ranks by, the longest first.")

(defconst note-embeddings--stop-words
  '("a" "an" "and" "are" "as" "at" "be" "been" "but" "by" "can" "did" "do" "does" "for"
    "from" "had" "has" "have" "he" "her" "his" "i" "if" "in" "into" "is" "it" "its" "me"
    "my" "no" "not" "of" "on" "or" "our" "she" "so" "than" "that" "the" "their" "them"
    "then" "there" "these" "they" "this" "to" "too" "us" "was" "we" "were" "what" "when"
    "which" "who" "will" "with" "would" "you" "your")
  "Words too common to rank notes by.")

(defvar note-embeddings-word-weight 0.3
  "Share of the word match in a note's rank; its meaning has the rest.")

(defvar note-embeddings-recency-weight 0.1
  "Rank a note dated today gains over an undated one.")

(defvar note-embeddings-recency-half-life 90
  "Days in which the rank a dated note gains halves.")

(defun note-embeddings--terms (text)
  "Return an FTS5 query for each word of TEXT worth ranking by, the longest first.
Common words go and only the longest few stay, which keeps a search fast."
  (thread-last
    (split-string (downcase text) "[^[:alnum:]]+" t)
    (seq-remove (lambda (word) (member word note-embeddings--stop-words)))
    (seq-uniq)
    (seq-sort-by #'length #'>)
    (take note-embeddings-words)
    (mapcar (lambda (word) (format "\"%s\"" word)))))

(defun note-embeddings--clear-words ()
  "Empty word_scores, the temp table the word steps of a search fill."
  (let ((db (note-embeddings--db)))
    (sqlite-execute db "CREATE TEMP TABLE IF NOT EXISTS word_scores (sid INTEGER, score REAL)")
    (sqlite-execute db "DELETE FROM temp.word_scores")))

(defun note-embeddings--add-scores (term)
  "Add the bm25 of each section that matches TERM to word_scores.
Return nil when the index has no sections."
  (condition-case nil
      (sqlite-execute (note-embeddings--db)
                      (concat "INSERT INTO temp.word_scores"
                              " SELECT rowid, rank FROM sections WHERE sections MATCH ?")
                      (list term))
    (sqlite-error nil)))

(defun note-embeddings--words-in (terms generation done)
  "Add the scores of TERMS, a term per timer step, then call DONE in a step.
A search newer than GENERATION stops the steps; an index without
sections ends them early."
  (when (= generation note-embeddings--generation)
    (if (and terms (note-embeddings--add-scores (car terms)))
        (run-at-time 0 nil #'note-embeddings--words-in (cdr terms) generation done)
      (funcall done))))

(defun note-embeddings--word-hits (excluded)
  "Return (ID POS HEADING BM25) of the notes whose sections the word steps found.
A section scores the sum of its words, as one query of them all would,
and the 200 best count; the best note comes first, each note once with
its best section, and the note with the id EXCLUDED is left out."
  (condition-case nil
      (sqlite-select (note-embeddings--db)
                     ;; SQLite takes the bare columns from the row that holds the min
                     (concat "SELECT s.id, s.pos, s.heading, min(t.score) FROM"
                             " (SELECT sid, sum(score) AS score FROM temp.word_scores"
                             " GROUP BY sid ORDER BY score LIMIT 200) AS t"
                             " JOIN sections AS s ON s.rowid = t.sid WHERE s.id IS NOT ?"
                             " GROUP BY s.id ORDER BY min(t.score)")
                     (list excluded))
    (sqlite-error nil)))

(defun note-embeddings--fused (score low high strength)
  "Return the rank of a note whose meaning gives SCORE and whose words STRENGTH.
SCORE counts between LOW and HIGH, the worst and best of the search, and
STRENGTH is its word match against the best one, from 0 to 1; either may
be nil for none."
  (+ (* (- 1 note-embeddings-word-weight)
        (if (and score (< low high)) (/ (- score low) (- high low)) 0.0))
     (* note-embeddings-word-weight (or strength 0.0))))

(defun note-embeddings--gain (age)
  "Return the rank a note AGE days old gains, none for an undated one (AGE nil).
A note of today or later gains `note-embeddings-recency-weight', and the
gain halves every `note-embeddings-recency-half-life' days."
  (if age
      (* note-embeddings-recency-weight
         (expt 2.0 (/ (- (max 0 age)) (float note-embeddings-recency-half-life))))
    0.0))

(defun note-embeddings--ages (rowids)
  "Return (ROWID AGE) of the notes with ROWIDS that have a date, AGE in days.
None from an index without dates."
  (when rowids
    (condition-case nil
        (sqlite-select (note-embeddings--db)
                       (format (concat "SELECT rowid, julianday(?) - julianday(date) FROM notes"
                                       " WHERE rowid IN (%s) AND date IS NOT NULL")
                               (mapconcat #'number-to-string rowids ","))
                       (list (format-time-string "%F")))
      (sqlite-error nil))))

(defun note-embeddings--top (scored excluded words)
  "Return (SCORE ID PATH POS TITLE CONTEXT HEADING) for the best notes.
SCORED holds the (SCORE . ROWID) of the notes by meaning, WORDS the
`note-embeddings--word-hits'; `note-embeddings--fused' weighs the two, and
recent notes gain `note-embeddings--gain'.  The note with the id EXCLUDED
is left out; one found by words opens at its section."
  (let* ((ranked (sort scored :key #'car :reverse t))
         (high (car (car ranked)))
         (low (car (car (last ranked))))
         (scores (note-embeddings--table (mapcar (pcase-lambda (`(,score . ,rowid)) (list rowid score))
                                                 ranked)))
         (hits (note-embeddings--table (mapcar (lambda (hit) (list (car hit) hit)) words)))
         (best (nth 3 (car words)))
         (rows (sqlite-select (note-embeddings--db)
                              (format (concat "SELECT rowid, id, path, pos, title, context"
                                              " FROM notes WHERE rowid IN (%s) OR id IN (%s)")
                                      (mapconcat (lambda (pair) (number-to-string (cdr pair)))
                                                 (take (1+ note-embeddings-results) ranked) ",")
                                      (mapconcat (lambda (_) "?") words ","))
                              (mapcar #'car words)))
         (ages (note-embeddings--table (note-embeddings--ages (mapcar #'car rows))))
         (best-first (sort (seq-remove (lambda (row) (equal (nth 1 row) excluded)) rows)
                           :key (pcase-lambda (`(,rowid ,id . ,_))
                                  (+ (note-embeddings--fused
                                      (gethash rowid scores) low high
                                      (when-let* ((hit (gethash id hits)))
                                        (if (< best 0) (/ (nth 3 hit) best) 1.0)))
                                     (note-embeddings--gain (gethash rowid ages))))
                           :reverse t)))
    (mapcar (pcase-lambda (`(,rowid ,id ,path ,pos ,title ,context))
              (let ((hit (gethash id hits)))
                (list (gethash rowid scores) id path (if hit (nth 1 hit) pos)
                      title context (nth 2 hit))))
            (take note-embeddings-results best-first))))

(defun note-embeddings--line-sections (ids)
  "Return (SID ID POS) of the best sections of the notes with IDS, best first.
Of the 200 sections the word steps rank best, a note keeps at most
`note-embeddings-lines': each of them holds a line with a word."
  (when ids
    (condition-case nil
        (sqlite-select (note-embeddings--db)
                       (format (concat "SELECT sid, id, pos FROM (SELECT t.sid, s.id, s.pos, t.score,"
                                       " row_number() OVER (PARTITION BY s.id ORDER BY t.score, t.sid) AS n"
                                       " FROM (SELECT sid, sum(score) AS score FROM temp.word_scores"
                                       " GROUP BY sid ORDER BY score LIMIT 200) AS t"
                                       " JOIN sections AS s ON s.rowid = t.sid WHERE s.id IN (%s))"
                                       " WHERE n <= ? ORDER BY score, sid")
                               (mapconcat (lambda (_) "?") ids ","))
                       (append ids (list note-embeddings-lines)))
      (sqlite-error nil))))

(defun note-embeddings--unmark (line)
  "Return LINE with each span FTS5 wrapped in \\1 and \\2 shown as a match."
  (apply #'concat (seq-map-indexed (lambda (part i)
                                     (if (cl-oddp i)
                                         (propertize part 'face 'consult-highlight-match)
                                       part))
                                   (split-string line "[\x01\x02]"))))

(defun note-embeddings--marked-lines (text)
  "Return the lines of TEXT that hold a span FTS5 marked, the marks shown."
  (mapcar #'note-embeddings--unmark
          (seq-filter (lambda (line) (string-search "\x01" line)) (split-string text "\n"))))

(defun note-embeddings--marked (match sids)
  "Return (SID . LINES) for the sections SIDS, LINES those that hold MATCH.
An index without sections gives none."
  (when sids
    (condition-case nil
        (mapcar (pcase-lambda (`(,sid ,text)) (cons sid (note-embeddings--marked-lines text)))
                (sqlite-select (note-embeddings--db)
                               ;; the + keeps the rowids from FTS5, which would open
                               ;; every term again for each of them
                               (format (concat "SELECT rowid, highlight(sections, 0, char(1), char(2))"
                                               " FROM sections WHERE sections MATCH ? AND +rowid IN (%s)")
                                       (mapconcat #'number-to-string sids ","))
                               (list match)))
      (sqlite-error nil))))

(defun note-embeddings--mark (match sids marked done)
  "Mark MATCH in the sections SIDS, a slice per timer step.
MARKED holds the (SID . LINES) of the sections marked before; DONE gets
them all in a step of its own."
  (let ((all (append (note-embeddings--marked match (take note-embeddings-mark-slice sids)) marked)))
    (setq note-embeddings--search
          (if-let* ((rest (nthcdr note-embeddings-mark-slice sids)))
              (run-at-time 0 nil #'note-embeddings--mark match rest all done)
            (run-at-time 0 nil (lambda ()
                                 (setq note-embeddings--search nil)
                                 (funcall done all)))))))

(defun note-embeddings--leads (ids)
  "Return (ID LEAD) of the notes with IDS; none from an index without leads."
  (when ids
    (condition-case nil
        (sqlite-select (note-embeddings--db)
                       (format "SELECT id, lead FROM notes WHERE id IN (%s)"
                               (mapconcat (lambda (_) "?") ids ","))
                       ids)
      (sqlite-error nil))))

(defun note-embeddings--with-lines (results sections marked leads)
  "Return RESULTS, each with the (POS . LINE) list of the lines it shows last.
SECTIONS holds the (SID ID POS) whose lines MARKED gives as (SID . LINES).
A note with none of them shows its lead from LEADS, or else its title;
POS is where the search for the line in the file starts."
  (let ((by-note (seq-group-by #'cadr sections)))
    (mapcar (pcase-lambda ((and result `(,_ ,id ,_ ,pos ,title . ,_)))
              (append result
                      (list (or (take note-embeddings-lines
                                      (mapcan (pcase-lambda (`(,sid ,_ ,start))
                                                (mapcar (lambda (line) (cons start line))
                                                        (cdr (assq sid marked))))
                                              (cdr (assoc id by-note))))
                                (mapcar (lambda (line) (cons pos line))
                                        (take note-embeddings-lines
                                              (split-string (or (cadr (assoc id leads)) "") "\n" t)))
                                (list (cons pos title))))))
            results)))

(defun note-embeddings--lines (results terms done)
  "Find the sections whose lines RESULTS show, then mark TERMS in them in steps.
DONE gets RESULTS with their lines, as `note-embeddings--with-lines' gives them."
  (let ((sections (note-embeddings--line-sections
                   (seq-keep (lambda (result) (and (nth 6 result) (nth 1 result))) results))))
    (setq note-embeddings--search
          (run-at-time 0 nil #'note-embeddings--mark (string-join terms " OR ")
                       (mapcar #'car sections) nil
                       (lambda (marked)
                         (funcall done (note-embeddings--with-lines
                                        results sections marked
                                        (note-embeddings--leads (mapcar #'cadr results)))))))))

(defun note-embeddings--search (query excluded callback)
  "Rank the notes against QUERY in the background, by words and by meaning.
CALLBACK gets the best as `note-embeddings--top' returns them, each with
its lines last, leaving out the note with the id EXCLUDED; when the
meaning fails, the words alone rank and the error comes second.  A newer
search drops this one."
  (let* ((generation (cl-incf note-embeddings--generation))
         (terms (note-embeddings--terms query))
         ;; the url callback and the last word step set these, in either order
         (vector nil)
         (failure nil)
         (words 'pending)
         (show (lambda (results &optional err)
                 (setq note-embeddings--search
                       (run-at-time 0 nil #'note-embeddings--lines results terms
                                    (lambda (shown)
                                      (apply callback shown (and err (list err))))))))
         (finish
          (lambda ()
            (unless (eq words 'pending)
              (cond (failure (funcall show (note-embeddings--top nil excluded words) failure))
                    (vector
                     (setq note-embeddings--search
                           (run-at-time 0 nil #'note-embeddings--scan vector 0 nil
                                        (lambda (scored)
                                          (funcall show (note-embeddings--top scored excluded words)))))))))))
    (note-embeddings--cancel)
    (note-embeddings--clear-words)
    (note-embeddings--embed
     (list (note-embeddings--query note-embeddings-model query))
     (lambda (vectors &optional err)
       (when (= generation note-embeddings--generation)
         (if err
             (setq failure err)
           (setq vector (note-embeddings--query-vector (aref vectors 0))))
         (funcall finish))))
    (run-at-time 0 nil #'note-embeddings--words-in terms generation
                 (lambda ()
                   (setq words (note-embeddings--word-hits excluded))
                   (funcall finish)))))

(defun note-embeddings--note-line (result)
  "Return the line that names the note of RESULT: its title, context and score.
A note found by words alone has no score."
  (pcase-let ((`(,score ,_id ,_path ,_pos ,title ,context . ,_) result))
    (concat title
            (unless (string-empty-p context)
              (propertize (concat "  " context) 'face 'shadow))
            (and score (propertize (format "  %.2f" score) 'face 'shadow)))))

(defun note-embeddings--excerpt (line)
  "Return LINE cut to at most 300 characters, its first match near the start.
An ellipsis stands for each cut end."
  (let* ((start (if-let* ((mark (text-property-any 0 (length line) 'face 'consult-highlight-match line))
                          ((<= 60 mark)))
                    (min mark (or (string-match-p "\\<" line (- mark 30)) mark))
                  0))
         (end (min (length line) (+ start 300))))
    (concat (and (< 0 start) (propertize "…" 'face 'shadow))
            (substring line start end)
            (and (< end (length line)) (propertize "…" 'face 'shadow)))))

(defun note-embeddings--candidates (results)
  "Return a candidate for each line of RESULTS, the line of its note its group.
Each ends in an invisible character of its own: vertico drops a candidate
that repeats the one before it, and consult finds them by their text."
  (seq-map-indexed
   (pcase-lambda (`(,group ,location ,line) i)
     (propertize (concat (note-embeddings--excerpt line)
                         (propertize (char-to-string (+ #x100000 i)) 'invisible t))
                 'consult--candidate location
                 'consult--group group))
   (mapcan (pcase-lambda ((and result `(,_ ,_ ,path ,_ ,title . ,_)))
             (let ((group (note-embeddings--note-line result)))
               (mapcar (pcase-lambda (`(,start . ,line))
                         ;; the title opens at the note's start: a file note's is no line of its file
                         (list group (cons path (cons start (unless (equal line title) line))) line))
                       (nth 7 result))))
           results)))

(defun note-embeddings--async (excluded)
  "Return a consult async step that searches the notes for the input.
It leaves out the note with the id EXCLUDED."
  (lambda (sink)
    (let ((current nil))
      (lambda (action)
        (pcase action
          ((pred stringp)
           (unless (or (equal action current) (string-blank-p action))
             (setq current action)
             (funcall sink [indicator running])
             (note-embeddings--search
              action excluded
              (lambda (results &optional err)
                (when (equal action current)
                  (funcall sink 'flush)
                  (when err
                    (message "Note search failed: %s" (error-message-string err)))
                  (when results
                    (funcall sink (note-embeddings--candidates results)))
                  (funcall sink (if err [indicator failed] [indicator finished]))
                  (funcall sink 'refresh)))))
           nil)
          ((or 'cancel 'destroy)
           (setq current nil)
           (note-embeddings--cancel)
           (cl-incf note-embeddings--generation)
           (funcall sink action))
          (_ (funcall sink action)))))))

(defun note-embeddings--find-line (line)
  "Return LINE's first match on the first line from point that reads as LINE.
A line reads as LINE once `note-embeddings--clean' cleans it; for a LINE
without a match, the start of that line counts."
  (let ((text (substring-no-properties line)))
    (save-excursion
      (forward-line 0)
      (catch 'found
        ;; walks buffer lines: there is no sequence to map over
        (while (not (eobp))
          (when (equal (note-embeddings--clean (buffer-substring-no-properties (point) (pos-eol))) text)
            (throw 'found
                   (if-let* ((mark (text-property-any 0 (length line) 'face 'consult-highlight-match line))
                             (word (substring text mark (next-single-property-change
                                                         mark 'face line (length line))))
                             ((let ((case-fold-search nil))
                                (re-search-forward (concat "\\<" (regexp-quote word) "\\>") (pos-eol) t))))
                       (match-beginning 0)
                     (point))))
          (forward-line 1))))))

(defun note-embeddings--location-marker (location find-file)
  "Return a marker at LOCATION, a (FILE POS . LINE) list.
The marker goes to LINE's first match on the first line past POS that
reads as LINE, else to POS.  FIND-FILE opens FILE; nil means
`consult--file-action'."
  (pcase-let ((`(,file ,pos . ,line) location))
    (when-let* ((buffer (funcall (or find-file #'consult--file-action) file)))
      (with-current-buffer buffer
        (save-excursion
          (goto-char (max (point-min) (min pos (point-max))))
          (copy-marker (or (and line (note-embeddings--find-line line)) (point))))))))

(defun note-embeddings--state ()
  "Return a consult state function that previews and visits notes.
A note in an Org buffer gets its entry unfolded first."
  (let ((open (consult--temporary-files))
        (jump (consult--jump-state)))
    (lambda (action location)
      (unless location
        (funcall open))
      (let ((marker (and location
                         (note-embeddings--location-marker
                          location (and (not (eq action 'return)) open)))))
        (when (and marker (memq action '(preview return)))
          (with-current-buffer (marker-buffer marker)
            (when (derived-mode-p 'org-mode)
              (save-excursion
                (goto-char marker)
                (org-fold-show-entry)))))
        (funcall jump action marker)))))

(defun note-embeddings--note-id-at-point ()
  "Return the id of the note at point in an Org buffer, if any."
  (and (derived-mode-p 'org-mode)
       (org-entry-get nil "ID" t)))

;;;###autoload
(defun search-notes-by-meaning (&optional initial)
  "Search the notes by meaning; the minibuffer input is the query.
INITIAL, the active region when called interactively, is the first
query, and then the note that holds the region is left out."
  (interactive (list (when (use-region-p)
                       (string-clean-whitespace
                        (buffer-substring-no-properties (region-beginning) (region-end))))))
  (require 'consult)
  (if (not (note-embeddings--ready-p))
      (progn (note-embeddings--queue t)
             (message "Indexing the notes in the background; search again when it ends"))
    (unless note-embeddings--synced
      (setq note-embeddings--synced t)
      (note-embeddings--queue t))
    (let ((excluded (and initial (note-embeddings--note-id-at-point))))
      (consult--read
       (consult--async-pipeline
        (consult--async-min-input 3)
        (consult--async-throttle)
        (note-embeddings--async excluded))
       ;; the whole input is the query: no split
       :async-wrap (lambda (async)
                     (consult--async-pipeline (consult--async-split 'none) async
                                              (consult--async-indicator)
                                              (consult--async-refresh)))
       :prompt "Notes by meaning: "
       :initial initial
       :history 'note-embeddings--history
       :sort nil
       :require-match t
       :lookup #'consult--lookup-candidate
       :group #'consult--group-prop
       :state (note-embeddings--state)))))

;; Autoload files load as source.  These run for every note and byte of a
;; search and every note the worker reads, and interpreted they run several
;; times slower.
(require 'bytecomp)
(let ((byte-compile-warnings nil))
  (mapc #'byte-compile
        '(note-embeddings--dot note-embeddings--score note-embeddings--quantize
          note-embeddings--scale note-embeddings--clean note-embeddings--own-text
          note-embeddings--outside note-embeddings--texts note-embeddings--spans
          note-embeddings--subtree-end note-embeddings--plain-links
          note-embeddings--link-text note-embeddings--sections
          note-embeddings--section-starts note-embeddings--top note-embeddings--fused
          note-embeddings--gain
          note-embeddings--unmark note-embeddings--marked-lines note-embeddings--marked
          note-embeddings--with-lines note-embeddings--excerpt note-embeddings--candidates)))

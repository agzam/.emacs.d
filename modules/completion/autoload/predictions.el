;;; modules/completion/autoload/predictions.el -*- lexical-binding: t; -*-

;; What completion-preview and hintsight's bar offer first: candidates
;; accepted before, then words near point, then words by frequency.
;; Wiring (sort function, advice, capf list) lives in ../config.el.

(require 'completion-preview)
(require 'subr-x)

;;; Frequency dictionary

(defvar frequent-words-file (file-name-concat doom-data-dir "frequent-words.txt")
  "Words one per line, most frequent first, written by `fetch-frequent-words'.")

(defvar frequent-words-fallback "/usr/share/dict/words"
  "Word list read while `frequent-words-file' does not exist.")

(defconst frequent-words-source "https://norvig.com/ngrams/count_1w.txt"
  "Peter Norvig's counts of the most frequent words on the web.")

(defconst frequent-words-blocklist
  (rx bos (or "porn" "fuck" "shit" "cunt" "nigg" "whore" "slut" "bitch"
              "pussy" "asshole"))
  "What `fetch-frequent-words' drops, so the preview never offers a slur.")

(defvar frequent-words--cache nil
  "Cons of the dictionary file read and its index.")

;;;###autoload
(defun frequent-words-index ()
  "Hash from lowercase 3-letter prefix to dictionary words, in file order.
The words come from `frequent-words-file', else from `frequent-words-fallback'."
  (let ((file (seq-find #'file-readable-p
                        (list frequent-words-file frequent-words-fallback))))
    (if (and file (equal file (car frequent-words--cache)))
        (cdr frequent-words--cache)
      ;; The preview's `while-no-input' would abort a half-read list on every key.
      (let ((index (make-hash-table :test #'equal))
            (throw-on-input nil))
        (when file
          (with-temp-buffer
            (insert-file-contents file)
            (dolist (word (nreverse (split-string (buffer-string) "\n" t)))
              (when (<= 3 (length word))
                (push word (gethash (downcase (substring word 0 3)) index))))))
        (setq frequent-words--cache (cons file index))
        index))))

;;;###autoload
(defun frequent-words (prefix)
  "Dictionary words that start with PREFIX, most frequent first.
Each keeps PREFIX as typed; after an all-caps PREFIX the rest is upcased."
  (when (<= 3 (length prefix))
    (let ((len (length prefix))
          (tail-case (if (and (string= prefix (upcase prefix))
                              (not (string= prefix (downcase prefix))))
                         #'upcase
                       #'identity)))
      (thread-last (gethash (downcase (substring prefix 0 3)) (frequent-words-index))
                   (seq-filter (lambda (word)
                                 (and (< len (length word))
                                      (string-prefix-p prefix word t))))
                   (mapcar (lambda (word)
                             (concat prefix (funcall tail-case (substring word len)))))
                   (seq-uniq)))))

(defun frequent-words--misspelled (words)
  "Hash set of the WORDS that aspell rejects."
  (with-temp-buffer
    (insert (string-join words "\n"))
    (call-process-region (point-min) (point-max) "aspell" t t nil "--lang=en" "list")
    (let ((set (make-hash-table :test #'equal)))
      (dolist (word (split-string (buffer-string) "\n" t) set)
        (puthash word t set)))))

;;;###autoload
(defun fetch-frequent-words ()
  "Write `frequent-words-file' from the 100,000 most frequent web words.
With aspell installed, keep only what it accepts, as is or capitalized."
  (interactive)
  (let* ((words (with-temp-buffer
                  (url-insert-file-contents frequent-words-source)
                  (thread-last (split-string (buffer-string) "\n" t)
                               (take 100000)
                               (mapcar (lambda (line) (car (split-string line "\t"))))
                               (seq-remove (lambda (word)
                                             (or (< (length word) 3)
                                                 (string-match-p frequent-words-blocklist
                                                                 word)))))))
         (kept (if-let* (((executable-find "aspell"))
                         (bad (frequent-words--misspelled words))
                         (bad-capitalized (frequent-words--misspelled
                                           (mapcar #'capitalize (hash-table-keys bad)))))
                   (seq-keep (lambda (word)
                               (cond ((not (gethash word bad)) word)
                                     ((not (gethash (capitalize word) bad-capitalized))
                                      (capitalize word))))
                             words)
                 words)))
    (make-directory (file-name-directory frequent-words-file) t)
    (with-temp-file frequent-words-file
      (insert (string-join kept "\n") "\n"))
    (setq frequent-words--cache nil)
    (message "Wrote %d words to %s" (length kept) frequent-words-file)))

;;; Distance from point

(defconst near-point-chars 4000
  "How far `near-point-words' looks each way from point, about a screenful.")

(defun near-point-words (prefix)
  "Symbols near point that start with PREFIX, nearest first.
Symbols above point come before those below, as `dabbrev-expand' finds them."
  (let* ((pos (point))
         (from (max (point-min) (- pos near-point-chars)))
         (to (min (point-max) (+ pos near-point-chars)))
         (regexp (concat "\\_<" (regexp-quote prefix) "\\(?:\\sw\\|\\s_\\)*"))
         (case-fold-search nil)
         (hits (save-excursion
                 (goto-char from)
                 (let (found)
                   ;; A buffer search yields no sequence to map over.
                   (while (re-search-forward regexp to t)
                     (unless (<= (match-beginning 0) pos (match-end 0))
                       ;; A hit below point weighs more than any hit above it.
                       (push (cons (match-string-no-properties 0)
                                   (if (< (match-end 0) pos)
                                       (- pos (match-end 0))
                                     (- (match-beginning 0) from)))
                             found)))
                   found))))
    (thread-last (sort hits :key #'cdr)
                 (mapcar #'car)
                 (seq-uniq))))

;;;###autoload
(defun sort-by-proximity (cands)
  "Put the CANDS that occur near point first, nearest first."
  (if-let* (((cdr cands))
            (prefix (try-completion "" cands))
            ((stringp prefix))
            ((< 0 (length prefix)))
            (near (near-point-words prefix)))
      (let ((ranks (make-hash-table :test #'equal)))
        (seq-do-indexed (lambda (word i) (puthash word i ranks)) near)
        (sort cands :key (lambda (cand) (gethash cand ranks most-positive-fixnum))))
    cands))

;;; Accepted candidates

(defvar accepted-completions nil
  "Candidates accepted from the completion preview, newest first.")

(defvar accepted-completions--ranks nil
  "Cons of the `accepted-completions' list last ranked and its ranks.")

(defun accepted-completions--ranks ()
  "Hash from accepted candidate to rank, lowest first, as corfu-history ranks.
The newest stays first; each repeat lifts a candidate about ten places."
  (if (and accepted-completions--ranks
           (eq (car accepted-completions--ranks) accepted-completions))
      (cdr accepted-completions--ranks)
    (let ((ranks (seq-reduce
                  (lambda (table entry)
                    (pcase-let ((`(,cand . ,idx) entry))
                      (puthash cand
                               (if-let* ((rank (gethash cand table)))
                                   (- rank (round (* 10 (exp (/ idx -100.0)))))
                                 (if (= idx 0) (/ most-negative-fixnum 2) idx))
                               table)
                      table))
                  (seq-map-indexed #'cons accepted-completions)
                  (make-hash-table :test #'equal))))
      (setq accepted-completions--ranks (cons accepted-completions ranks))
      ranks)))

;;;###autoload
(defun sort-by-accepted (cands)
  "Put the CANDS accepted before first, newest and most repeated first."
  (if accepted-completions
      (let ((ranks (accepted-completions--ranks)))
        (sort cands :key (lambda (cand) (gethash cand ranks most-positive-fixnum))))
    cands))

;;;###autoload
(defun record-accepted-completion-a (&rest _)
  "Add the candidate the completion preview shows to `accepted-completions'."
  (when-let* (((bound-and-true-p completion-preview-active-mode))
              (overlay completion-preview--overlay)
              ;; A model's guess is a phrase, never a word the sorts rank.
              ((not (eq (plist-get (overlay-get overlay 'completion-preview-props)
                                   :category)
                        'hintsight-llm)))
              (suffixes (overlay-get overlay 'completion-preview-suffixes)))
    (add-to-history 'accepted-completions
                    (substring-no-properties
                     (concat (overlay-get overlay 'completion-preview-common)
                             (nth (overlay-get overlay 'completion-preview-index)
                                  suffixes))))))

;;; Ranking and the merged capf

;;;###autoload
(defun rank-completions (cands)
  "Sort CANDS for the preview: accepted before, then near point, then short."
  (thread-first cands
                minibuffer--sort-by-length-alpha
                sort-by-proximity
                sort-by-accepted))

;;;###autoload
(defun dabbrev-dict-capf ()
  "Complete the word at point from buffer words, then from `frequent-words'.
Buffer words come nearest first; dictionary words only follow a plain word."
  (pcase (cape-dabbrev)
    (`(,beg ,end ,table . ,_)
     (let* ((prefix (buffer-substring-no-properties beg end))
            (buffer-words (sort-by-proximity
                           (minibuffer--sort-by-length-alpha
                            (all-completions prefix table))))
            (in-buffer (let ((set (make-hash-table :test #'equal)))
                         (dolist (word buffer-words set) (puthash word t set))))
            (dict-words (and (string-match-p "\\`[[:alpha:]]+\\'" prefix)
                             (seq-remove (lambda (word) (gethash word in-buffer))
                                         (frequent-words prefix))))
            (cands (append buffer-words dict-words)))
       ;; Emacs 30's preview reads the sort from table metadata, never the plist.
       `(,beg ,end
         ,(lambda (string pred action)
            (if (eq action 'metadata)
                '(metadata (category . dabbrev-dict)
                           (cycle-sort-function . sort-by-accepted))
              (complete-with-action action cands string pred)))
         :exclusive no
         :category dabbrev-dict
         :annotation-function
         ,(lambda (cand) (if (gethash cand in-buffer) " Dabbrev" " Dict")))))))

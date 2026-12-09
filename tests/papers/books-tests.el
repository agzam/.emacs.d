;;; tests/papers/books-tests.el --- book corpus import specs -*- lexical-binding: t; -*-

;; Every filename fixture below is copied verbatim out of ~/SyncMobile/Books.
;; Invented names are what shipped the round-1 note-title defect: a fixture
;; that no real file resembles cannot fail the way real data does.

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

;; config.el owns these; the autoload files only read them at runtime.
(defvar papers-bibliography "/tmp/papers/references.bib")
(defvar books-directory "/tmp/books/")
(defvar books-bibliography "/tmp/books/books.bib")

(load-module-file "modules/papers/autoload/import.el")
(load-module-file "modules/papers/autoload/books.el")

(defmacro books-tests--confined (dir &rest body)
  "Run BODY with writes and deletions outside DIR signaling instead of running."
  (declare (indent 1))
  `(let ((root (file-name-as-directory (file-truename ,dir)))
         (trampolines (file-truename (expand-file-name "emacs-int-comp-"
                                                       temporary-file-directory))))
     (cl-flet ((inside (path)
                 (let ((full (file-truename (expand-file-name path))))
                   (unless (or (and (string-prefix-p root full) (not (equal root full)))
                               (string-prefix-p trampolines full))
                     (error "File operation outside %s: %s" root full)))))
       (cl-letf* ((real-write (symbol-function 'write-region))
                  ((symbol-function 'write-region)
                   (lambda (start end file &rest args)
                     (inside file) (apply real-write start end file args)))
                  (real-delete (symbol-function 'delete-file))
                  ((symbol-function 'delete-file)
                   (lambda (file &rest args) (inside file) (apply real-delete file args)))
                  (real-rename (symbol-function 'rename-file))
                  ((symbol-function 'rename-file)
                   (lambda (file new &rest args)
                     (inside file) (inside new) (apply real-rename file new args))))
         ,@body))))

(describe "book-clean-name"
  (it "turns underscores into spaces"
    (expect (book-clean-name "ANAYA_Gramatica_B1") :to-equal "ANAYA Gramatica B1"))

  (it "drops the release tags filenames carry"
    (expect (book-clean-name
             "O'REILLY - Functional JavaScript [June 2013] [masum2444]")
            :to-equal "O'REILLY - Functional JavaScript")))

(describe "book-year"
  (it "reads a year in parentheses"
    (expect (book-year "A new reference grammar of modern Spanish (2019)")
            :to-equal "2019"))

  (it "takes the last year, since an edition number comes first"
    (expect (book-year "Rosen K  Discrete Mathematics and Its Applications 7ed  2012")
            :to-equal "2012"))

  (it "ignores digits inside a longer run"
    ;; an ISBN fragment is not a year
    (expect (book-year "148GTM Joseph Rotman 9781461241768") :to-be nil))

  (it "returns nil when no year is printed"
    (expect (book-year "Bash Quick Reference") :to-be nil)))

(describe "book-name-like-p"
  (it "accepts initials and particles"
    (expect (book-name-like-p "Halloway S., Bedra A.") :to-be-truthy)
    (expect (book-name-like-p "van de Meent") :to-be-truthy))

  (it "rejects a title, even one that is all capitalised words"
    ;; `case-fold-search' defaults to t, which made [[:upper:]] match
    ;; lowercase and let `Node.js Recipes' pass as an author
    (expect (book-name-like-p "Programming Clojure, 2nd edition") :to-be nil)
    (expect (book-name-like-p "A Mind for Numbers") :to-be nil)))

(describe "book-metadata"
  (it "reads author, title and year from the fullest spelling"
    (let ((meta (book-metadata
                 "Halloway S., Bedra A. - Programming Clojure, 2nd edition - 2012")))
      (expect (plist-get meta :author) :to-equal "Halloway S., Bedra A.")
      (expect (plist-get meta :title) :to-equal "Programming Clojure, 2nd edition")
      (expect (plist-get meta :year) :to-equal "2012")))

  (it "keeps the period that ends an initial"
    (expect (plist-get (book-metadata
                        "Knuth D.E. - The Art of Computer Programming - 1997")
                       :author)
            :to-equal "Knuth D.E."))

  (it "reads the trailing `by AUTHOR' spelling"
    (let ((meta (book-metadata "A Short History of Nearly Everything by Bill Bryson")))
      (expect (plist-get meta :author) :to-equal "Bill Bryson")
      (expect (plist-get meta :title) :to-equal "A Short History of Nearly Everything")))

  (it "drops the year an uploader ran into the author"
    (expect (plist-get (book-metadata
                        "Data Visualization with D3.js Cookbook by Nick Qi Zhu.2013")
                       :author)
            :to-equal "Nick Qi Zhu"))

  (it "refuses to read a subtitle as an author"
    ;; This has the same shape as `Alex Xu - System Design Interview';
    ;; a dash cannot tell them apart, so neither is credited an author
    (let ((meta (book-metadata "A Mind for Numbers - How to Excel at Math and Science")))
      (expect (plist-get meta :author) :to-be nil)
      (expect (plist-get meta :title)
              :to-equal "A Mind for Numbers - How to Excel at Math and Science")))

  (it "leaves a title-first name uncredited rather than guessing"
    (let ((meta (book-metadata "Node.js Recipes - Cory Gackenheimer")))
      (expect (plist-get meta :author) :to-be nil)
      (expect (plist-get meta :title) :to-equal "Node.js Recipes - Cory Gackenheimer")))

  (it "keeps a parenthesised year inside the title where it is not trailing"
    ;; Stripping any trailing year truncated this to `...(Addison-Wesley,'
    (expect (plist-get (book-metadata
                        "Haskell - The Craft of Functional Programming, 2ed (Addison-Wesley, 1999) by Tantanoid")
                       :title)
            :to-equal "Haskell - The Craft of Functional Programming, 2ed (Addison-Wesley, 1999)"))

  (it "strips a trailing parenthesised year from the title"
    (expect (plist-get (book-metadata "A new reference grammar of modern Spanish (2019)")
                       :title)
            :to-equal "A new reference grammar of modern Spanish")))

(describe "book-citekey"
  (it "keys family-first names on the first word"
    (expect (book-citekey (book-metadata
                           "Halloway S., Bedra A. - Programming Clojure, 2nd edition - 2012"))
            :to-equal "halloway_2012")
    (expect (book-citekey (book-metadata
                           "White R. T., Ray A. T. - Practical Discrete Mathematics - 2021"))
            :to-equal "white_2021"))

  (it "drops initials before choosing, so a key never lands on one"
    ;; `Knuth D.E.' keyed on the last word would give `de'
    (expect (book-citekey (book-metadata
                           "Knuth D.E. - The Art of Computer Programming - 1997"))
            :to-equal "knuth_1997"))

  (it "keys given-name-first names on the last word"
    (expect (book-citekey (book-metadata
                           "Robert M. Sapolsky - Why Zebras Don't Get Ulcers - 2004"))
            :to-equal "sapolsky_2004")
    (expect (book-citekey (book-metadata
                           "A Short History of Nearly Everything by Bill Bryson"))
            :to-equal "bryson"))

  (it "falls back to a slug of the title when no author is credited"
    (expect (book-citekey (book-metadata "ANAYA_Gramatica_B1"))
            :to-equal "anaya_gramatica_b1"))

  (it "keeps a slug legal and bounded"
    (let ((key (book-citekey (book-metadata
                              "A Mind for Numbers - How to Excel at Math and Science"))))
      (expect key :to-match "\\`[a-z0-9_]+\\'")
      (expect (length key) :to-be-less-than 41))))

(describe "book-works"
  (let (root)
    (before-each
      (setq root (file-truename (make-temp-file "books" t)))
      ;; A shelf directory of loose books, a book directory shipping two
      ;; formats plus code samples, and a solutions dump below the walk
      (make-directory (expand-file-name "Rust/Abhishek Chanda - Network Programming with Rust - 2018/code" root) t)
      (make-directory (expand-file-name "Math/Rosen/Full Solutions/Chapter 5.1" root) t)
      (dolist (path '("A Mind for Numbers - How to Excel at Math and Science.pdf"
                      "Rust/Blandy J., Orendorff J. - Programming Rust - 2018.pdf"
                      "Rust/Abhishek Chanda - Network Programming with Rust - 2018/Abhishek Chanda - Network Programming with Rust - 2018.pdf"
                      "Rust/Abhishek Chanda - Network Programming with Rust - 2018/Abhishek Chanda - Network Programming with Rust - 2018.epub"
                      "Rust/Abhishek Chanda - Network Programming with Rust - 2018/code/main.rs"
                      "Math/Rosen/Full Solutions/Chapter 5.1/exercise-1.pdf"))
        (let ((full (expand-file-name path root)))
          (make-directory (file-name-directory full) t)
          (write-region "" nil full nil 'silent))))
    (after-each (delete-directory root t))

    (it "collapses a work's formats into one entry"
      (let ((works (book-works root)))
        (expect (length works) :to-equal 3)
        (expect (seq-count (lambda (w)
                             (string-match-p "Network Programming" (plist-get w :name)))
                           works)
                :to-equal 1)))

    (it "prefers the PDF, which pdf-tools restores a position in"
      (let ((work (seq-find (lambda (w)
                              (string-match-p "Network Programming" (plist-get w :name)))
                            (book-works root))))
        (expect (plist-get work :file) :to-match "\\.pdf\\'")))

    (it "ignores code shipped beside a book"
      (expect (seq-find (lambda (w) (equal "main" (plist-get w :name)))
                        (book-works root))
              :to-be nil))

    (it "stays out of a solutions dump nested below the walk"
      ;; One textbook contributes 4764 PDFs five levels down; unbounded,
      ;; the walk would read every exercise as its own book
      (expect (seq-find (lambda (w) (string-match-p "exercise" (plist-get w :name)))
                        (book-works root))
              :to-be nil))))

(describe "book-bibtex-entry"
  (it "renders every field the picker shows"
    (let ((entry (book-bibtex-entry
                  '(:name "Halloway S., Bedra A. - Programming Clojure, 2nd edition - 2012"
                    :file "/tmp/books/Clojure/programming-clojure.pdf")
                  "halloway_2012")))
      (expect entry :to-match "\\`@book{halloway_2012,")
      (expect (bibtex-entry-field entry "title")
              :to-equal "Programming Clojure, 2nd edition")
      (expect (bibtex-entry-field entry "author") :to-equal "Halloway S., Bedra A.")
      (expect (bibtex-entry-field entry "year") :to-equal "2012")
      (expect (bibtex-entry-field entry "file")
              :to-equal "/tmp/books/Clojure/programming-clojure.pdf")))

  (it "omits the fields the filename does not carry"
    (let ((entry (book-bibtex-entry '(:name "Bash Quick Reference"
                                      :file "/tmp/books/bash.pdf")
                                    "bash_quick_reference")))
      (expect (bibtex-entry-field entry "author") :to-be nil)
      (expect (bibtex-entry-field entry "year") :to-be nil)
      (expect (bibtex-entry-field entry "title") :to-equal "Bash Quick Reference")))

  (it "drops braces that would unbalance the entry"
    (let ((entry (book-bibtex-entry
                  '(:name "144715486X Logic Programming with Prolog {8EDB06BF}"
                    :file "/tmp/books/prolog.pdf")
                  "prolog")))
      (expect (bibtex-entry-field entry "title") :not :to-match "[{}]")
      (expect (bibtex-entry-field entry "file") :to-equal "/tmp/books/prolog.pdf"))))

(describe "import-books"
  (let (root bib)
    (before-each
      (setq root (file-truename (make-temp-file "books" t))
            bib (expand-file-name "books.bib" root))
      (dolist (path '("Halloway S., Bedra A. - Programming Clojure, 2nd edition - 2012.pdf"
                      "A Mind for Numbers - How to Excel at Math and Science.pdf"))
        (write-region "" nil (expand-file-name path root) nil 'silent)))
    (after-each
      (when-let* ((buffer (get-file-buffer bib))) (kill-buffer buffer))
      (delete-directory root t))

    (it "writes one entry per work"
      (let ((books-bibliography bib) (books-directory root))
        (books-tests--confined root (import-books root))
        (expect (sort (bibliography-keys bib) #'string<)
                :to-equal '("a_mind_for_numbers_how_to_excel_at_math" "halloway_2012"))))

    (it "adds nothing on a second run"
      ;; The run is repeatable because a recorded file is passed over
      (let ((books-bibliography bib) (books-directory root))
        (books-tests--confined root
          (import-books root)
          (import-books root))
        (expect (length (bibliography-keys bib)) :to-equal 2)))

    (it "leaves the paper bibliography alone"
      (let ((books-bibliography bib)
            (books-directory root)
            (papers-bibliography (expand-file-name "references.bib" root)))
        (books-tests--confined root (import-books root))
        (expect (file-exists-p papers-bibliography) :to-be nil)))))

(describe "book-documents dot directories"
  (it "skips a directory whose name starts with a dot"
    (let ((root (file-truename (make-temp-file "books" t))))
      (unwind-protect
          (progn
            (make-directory (expand-file-name ".sync" root))
            (write-region "" nil (expand-file-name ".sync/hidden.pdf" root) nil 'silent)
            (write-region "" nil (expand-file-name "shown.pdf" root) nil 'silent)
            (expect (mapcar #'file-name-nondirectory (book-documents root))
                    :to-equal '("shown.pdf")))
        (delete-directory root t)))))

(describe "book-extension-rank"
  (it "ranks the extensions in order of preference, in any case"
    (expect (mapcar #'book-extension-rank '("a.PDF" "a.epub" "a.Mobi" "a.fb2" "a.djvu"))
            :to-equal '(0 1 2 3 4)))

  (it "ranks an unknown or missing extension last"
    (expect (book-extension-rank "a.txt") :to-equal 5)
    (expect (book-extension-rank "README") :to-equal 5)))

(describe "book-preferred-file ties"
  (it "keeps the first of two equally preferred files"
    (expect (book-preferred-file '("/b/x.pdf" "/a/x.pdf")) :to-equal "/b/x.pdf")))

(describe "book-clean-name spacing"
  (it "leaves one space where a tag stood between words"
    (expect (book-clean-name "Functional [June 2013] JavaScript") :to-equal "Functional JavaScript")
    (expect (book-clean-name "Functional[June 2013]JavaScript") :to-equal "Functional JavaScript")))

(defun books-tests--standalone-years (name)
  "Return the positions in NAME of every 19xx or 20xx run no digit touches."
  (seq-filter
   (lambda (i)
     (and (string-match-p "\\`\\(?:19\\|20\\)[0-9][0-9]" (substring name i))
          (not (and (< 0 i) (<= ?0 (aref name (1- i)) ?9)))
          (not (and (< (+ i 4) (length name)) (<= ?0 (aref name (+ i 4)) ?9)))))
   (number-sequence 0 (1- (length name)))))

(describe "book-year properties"
  (it "returns the last year no digit touches"
    (tc/checking "last standalone year" (:num-tests 100 :max-size 20)
        [parts (gen/list (gen/elements '("19" "20" "12" "7" "0" "9" " " "(" ")" "a" "-" ":" "/")))]
      (let* ((name (apply #'concat parts))
             (positions (books-tests--standalone-years name)))
        (expect (book-year name)
                :to-equal (when-let* ((i (car (last positions))))
                            (substring name i (+ i 4)))))))

  (it "reads a year at the very start"
    (expect (book-year "2012 Discrete Mathematics") :to-equal "2012"))

  (it "rejects a year that a 0 or a 9 touches"
    (dolist (name '("02012" "92012" "20120" "20129"))
      (expect (book-year name) :to-be nil)))

  (it "accepts a year between the characters around the digits"
    (expect (book-year "a/2012:b") :to-equal "2012")
    (expect (book-year ":2012/") :to-equal "2012")))

(describe "book-name-like-p bounds"
  (it "accepts six names and refuses seven"
    (expect (book-name-like-p "Aa Bb Cc Dd Ee Ff") :to-be-truthy)
    (expect (book-name-like-p "Aa Bb Cc Dd Ee Ff Gg") :to-be nil))

  (it "ignores the blanks around the names"
    (expect (book-name-like-p " Halloway S., Bedra A. ") :to-be-truthy)))

(describe "book-clean-author punctuation"
  (it "drops the punctuation that ends the segment"
    (expect (book-clean-author "Halloway S., Bedra A.;") :to-equal "Halloway S., Bedra A.")
    (expect (book-clean-author "Bill Bryson -") :to-equal "Bill Bryson")))

(describe "book-strip-year edges"
  (it "strips the year only where it ends the title"
    (expect (book-strip-year "Clojure - 2012 Edition" "2012") :to-equal "Clojure - 2012 Edition"))

  (it "strips a year after a one-letter title"
    (expect (book-strip-year "A (2019)" "2019") :to-equal "A"))

  (it "keeps a title that is nothing but the year"
    (expect (book-strip-year " (2019)" "2019") :to-equal " (2019)")))

(describe "book-author-family spelling"
  (it "splits at a comma with no space after it"
    (expect (book-author-family "Halloway,Stuart") :to-equal "halloway"))

  (it "ignores a leading blank"
    (expect (book-author-family " Bedra, A.") :to-equal "bedra"))

  (it "keeps only letters and digits of the name"
    (expect (book-author-family "O'Reilly, Tim") :to-equal "oreilly")))

(describe "book-citekey without ASCII"
  (it "keys a work with no author and no ASCII title as `book'"
    (expect (book-citekey '(:title "на производстве")) :to-equal "book")))

(defconst books-tests--word-gen
  (gen/fmap (lambda (chars) (concat "W" (apply #'string chars)))
            (gen/list (gen/elements (string-to-list "abcdefgh"))))
  "A capitalised word of letters that no reader takes for a year or a particle.")

(s/def :book.metadata/title stringp)
(s/def :book.metadata/author (s/nilable stringp))
(s/def :book.metadata/year (s/nilable (lambda (%) (string-match-p "\\`\\(?:19\\|20\\)[0-9][0-9]\\'" %))))
(s/def :book/metadata
       (s/keys :req-un [:book.metadata/title :book.metadata/author :book.metadata/year]))
(s/fdef book-metadata
  :args (s/cat :name stringp)
  :ret :book/metadata
  :fn (lambda (%)
        (let ((name (map-nested-elt % '(:args :name)))
              (title (map-nested-elt % '(:ret :title))))
          (eq (string-empty-p title) (string-empty-p (book-clean-name name))))))

(describe "book-metadata properties"
  (it "reads author, title and year back from the dash spelling"
    (tc/checking "dash round trip" (:num-tests 100 :max-size 8)
        [authors (gen/vector (gen/tuple books-tests--word-gen
                                        (gen/elements (string-to-list "ABCDEFGH")))
                             1 2)
         title (gen/vector books-tests--word-gen 1 5)
         year (gen/choose 1900 2099)]
      (let* ((author (mapconcat (lambda (a) (format "%s %c." (aref a 0) (aref a 1))) authors ", "))
             (title (string-join (append title nil) " "))
             (year (number-to-string year)))
        (expect (book-metadata (format "%s - %s - %s" author title year))
                :to-equal (list :title title :author author :year year)))))

  (it "returns well-formed metadata for any filename"
    (stest/checking 'book-metadata '(:spec-test-check/opts (:num-tests 100)))))

(describe "book-citekey properties"
  (it "keys any filename with a legal citekey"
    (tc/checking "legal key" (:num-tests 100 :max-size 30)
        [name gen/string]
      (expect (book-citekey (book-metadata name)) :to-match "\\`[a-z0-9_]+\\'"))))

(describe "book-bibtex-entry properties"
  (it "writes an entry the bibliography reader reads back"
    (tc/checking "entry round trip" (:num-tests 100 :max-size 20)
        [name (gen/not-empty gen/string-ascii)
         file books-tests--word-gen]
      (let* ((path (format "/tmp/books/%s.pdf" file))
             (metadata (book-metadata name))
             (entry (book-bibtex-entry (list :name name :file path) "key_1")))
        (expect (bibtex-entry-key entry) :to-equal "key_1")
        (expect (bibtex-entry-field entry "title")
                :to-equal (bibtex-safe-value (plist-get metadata :title)))
        (expect (bibtex-entry-field entry "year") :to-equal (plist-get metadata :year))
        (expect (bibtex-entry-field entry "file") :to-equal path)))))

(describe "import-books runs"
  (let (root bib)
    (before-each
      (setq root (file-truename (make-temp-file "books" t))
            bib (expand-file-name "books.bib" root)))
    (after-each (delete-directory root t))

    (it "keys two works of one author and year apart within a run"
      (dolist (path '("Halloway S. - Programming Clojure - 2012.pdf"
                      "Halloway S. - Clojure Again - 2012.pdf"))
        (write-region "" nil (expand-file-name path root) nil 'silent))
      (let ((books-bibliography bib) (books-directory root) reported)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (setq reported (apply #'format fmt args)))))
          (books-tests--confined root (import-books root)))
        (when-let* ((buffer (get-file-buffer bib))) (kill-buffer buffer))
        (expect (sort (bibliography-keys bib) #'string<)
                :to-equal '("halloway_2012" "halloway_2012a"))
        (expect reported :to-equal "Added 2 books to books.bib")))

    (it "counts a single work in the singular"
      (write-region "" nil (expand-file-name "Bash Quick Reference.pdf" root) nil 'silent)
      (let ((books-bibliography bib) (books-directory root) reported)
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (setq reported (apply #'format fmt args)))))
          (books-tests--confined root (import-books root)))
        (when-let* ((buffer (get-file-buffer bib))) (kill-buffer buffer))
        (expect reported :to-equal "Added 1 book to books.bib")))))

;;; books-tests.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

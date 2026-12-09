;;; tests/papers/identify-tests.el --- paper identification specs -*- lexical-binding: t; -*-

;; Every fixture here is real: page text captured from the corpus with
;; `mutool draw -F txt', filenames copied out of ~/SyncMobile/Papers, and
;; author fields in the form an entry actually carries.  A fixture no real
;; input resembles cannot fail the way real data does - that is how the
;; round-1 note-title defect shipped, on an author field reading "Hoare".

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
(defvar papers-directory "/tmp/papers/")

(load-module-file "modules/papers/autoload/import.el")
(load-module-file "modules/papers/autoload/identify.el")

(defconst identify-tests--hoare-text
  "Programming \nTeclmiques \n\n\n\nS. L. Graham, R. L. Rivest \nEditors \nCommunicating \nSequential Processes \n\nC.A.R. Hoare \nThe Queen's University \nBelfast, Northern Ireland \n"
  "Page one of Hoare78.pdf, where the banner and the editors print above the title.")

(defconst identify-tests--wadler-text
  "\uFFFD\n\uFFFD\n\uFFFD\n\uFFFD\uFFFD\uFFFD\uFFFD !#\"%$'&\uFFFD\uFFFD\n()&&*+\n,-/.102.13547698:02;=<6?>@8BA!CD;=3/-/;=>FEG02H9CIC\n"
  "Page one of `wadler88-adhoc polymorphism.pdf', whose text layer is broken.")

(describe "paper-prompt-text"
  (it "collapses the blank runs a page-text extract is full of"
    (expect (paper-prompt-text identify-tests--hoare-text)
            :not :to-match "\n\n\n"))

  (it "sends the title page and stops"
    (let ((paper-identification-text-limit 40))
      (expect (length (paper-prompt-text identify-tests--hoare-text))
              :to-equal 40)))

  (it "survives a paper with no text layer at all"
    (expect (paper-prompt-text nil) :to-equal "")))

(describe "paper-identification-prompt"
  (it "sends the filename beside the text"
    ;; The only signal wadler88 carries: its text extracts as glyphs, and
    ;; the name identifies Wadler and Blott to a model on its own
    (let ((prompt (paper-identification-prompt
                   "/Users/ryl/SyncMobile/Papers/wadler88-adhoc polymorphism.pdf"
                   identify-tests--wadler-text)))
      (expect prompt :to-match "wadler88-adhoc polymorphism\\.pdf")
      (expect prompt :not :to-match "/Users/ryl"))))

(describe "paper-identification-parse"
  (it "reads the five lines of a well-formed answer"
    (let ((metadata (paper-identification-parse
                     (concat "title: Communicating Sequential Processes\n"
                             "authors: Hoare, C. A. R.\n"
                             "year: 1978\n"
                             "venue: Communications of the ACM\n"
                             "identified: yes\n"))))
      (expect (plist-get metadata :title)
              :to-equal "Communicating Sequential Processes")
      (expect (plist-get metadata :author) :to-equal "Hoare, C. A. R.")
      (expect (plist-get metadata :year) :to-equal "1978")
      (expect (plist-get metadata :venue) :to-equal "Communications of the ACM")
      (expect (plist-get metadata :identified) :to-be-truthy)))

  (it "reads lines a model wrapped in markdown or reordered"
    (let ((metadata (paper-identification-parse
                     (concat "**identified**: yes\n"
                             "- title: How Do Committees Invent?\n"
                             "  authors: Conway, Melvin E.\n"
                             "year: 1968\n"))))
      (expect (plist-get metadata :title) :to-equal "How Do Committees Invent?")
      (expect (plist-get metadata :author) :to-equal "Conway, Melvin E.")
      (expect (plist-get metadata :year) :to-equal "1968")))

  (it "takes the year out of a value carrying more than one"
    (expect (plist-get (paper-identification-parse "year: 1978 (August issue)")
                       :year)
            :to-equal "1978"))

  (it "treats an empty or evasive value as no value"
    (let ((metadata (paper-identification-parse
                     "title: The Emperor's Old Clothes\nvenue:\nyear: unknown\n")))
      (expect (plist-get metadata :venue) :to-be nil)
      (expect (plist-get metadata :year) :to-be nil)))

  (it "keeps a title the model read while refusing to name the paper"
    ;; Reading a title off page one is the easier half; the review buffer
    ;; marks these rather than throwing the title away
    (let ((metadata (paper-identification-parse
                     "title: Report on a Knowledge-Based Software Assistant\nidentified: no\n")))
      (expect (plist-get metadata :title) :to-be-truthy)
      (expect (plist-get metadata :identified) :to-be nil)))

  (it "is not identified when it names nothing, whatever it claims"
    (expect (plist-get (paper-identification-parse "title:\nidentified: yes\n")
                       :identified)
            :to-be nil))

  (it "returns nothing for a failed request"
    (expect (paper-identification-parse nil) :to-be nil)))

(describe "paper-fallback-title"
  (it "reads a filename that carries words"
    (expect (paper-fallback-title
             "/Users/ryl/SyncMobile/Papers/Out-of-the-tar-pit_Ben-Moseley_2006.pdf")
            :to-equal "Out of the tar pit Ben Moseley 2006"))

  (it "keeps a filename that carries none, which is still findable"
    ;; A submission id and a tech report number: no title to recover
    (expect (paper-fallback-title
             "/Users/ryl/SyncMobile/Papers/83-Article Text-110-1-10-20191031.pdf")
            :to-equal "83 Article Text 110 1 10 20191031")
    (expect (paper-fallback-title "/Users/ryl/SyncMobile/Papers/CMU-CS-95-113.pdf")
            :to-equal "CMU CS 95 113")))

(describe "paper-bibtex-entry"
  (it "writes an article when the venue is known"
    (let ((entry (paper-bibtex-entry
                  '(:title "Communicating Sequential Processes"
                    :author "Hoare, C. A. R." :year "1978"
                    :venue "Communications of the ACM"))))
      (expect entry :to-match "\\`@article{paper,")
      (expect entry :to-match "journal = {Communications of the ACM}")))

  (it "writes a misc when it is not, rather than inventing one"
    (let ((entry (paper-bibtex-entry '(:title "How Do Committees Invent?"))))
      (expect entry :to-match "\\`@misc{paper,")
      (expect entry :not :to-match "journal")
      (expect entry :not :to-match "author")
      (expect entry :not :to-match "year")))

  (it "strips what would unbalance the entry"
    ;; Models hand back TeX: a stray brace ends the entry early and takes
    ;; every later one with it
    (expect (paper-bibtex-entry
             '(:title "Fast and Loose Reasoning is Morally Correct \\emph{again} {sic}"))
            :to-match "title = {Fast and Loose Reasoning is Morally Correct emphagain sic}")))

(describe "paper-identification-entry"
  (it "keys the entry on the family name and year, and records the file"
    (let ((entry (paper-identification-entry
                  '(:title "An Introduction to Probabilistic Programming"
                    :author "van de Meent, Jan-Willem and Paige, Brooks and Yang, Hongseok and Wood, Frank"
                    :year "2018" :identified t)
                  "/Users/ryl/SyncMobile/Papers/probabilistic_programming.pdf"
                  '(:files nil :dois nil :keys nil))))
      (expect entry :to-match "@misc{vandemeent_2018,")
      (expect entry :to-match
              "file = {/Users/ryl/SyncMobile/Papers/probabilistic_programming\\.pdf}")))

  (it "steps around a key the run already took"
    (let ((entry (paper-identification-entry
                  '(:title "The Emperor's Old Clothes" :author "Hoare, C. A. R."
                    :year "1981" :identified t)
                  "/Users/ryl/SyncMobile/Papers/hoare81emperor.pdf"
                  '(:files nil :dois nil :keys ("hoare_1981")))))
      (expect entry :to-match "@misc{hoare_1981a,")))

  (it "keys on the title when the model credits no author"
    (let ((entry (paper-identification-entry
                  '(:title "Out of the Tar Pit" :identified t)
                  "/Users/ryl/SyncMobile/Papers/Out-of-the-tar-pit_Ben-Moseley_2006.pdf"
                  '(:files nil :dois nil :keys nil))))
      (expect entry :to-match "@misc{out_of_the_tar_pit,")))

  (it "falls back to the filename when the request brings nothing back"
    ;; The one outcome this pass exists to prevent is a paper the picker
    ;; cannot see, so a failed request still writes an entry
    (let ((entry (paper-identification-entry
                  nil "/Users/ryl/SyncMobile/Papers/CMU-CS-95-113.pdf"
                  '(:files nil :dois nil :keys nil))))
      (expect entry :to-match "title = {CMU CS 95 113}")
      (expect entry :to-match "file = {/Users/ryl/SyncMobile/Papers/CMU-CS-95-113\\.pdf}"))))

(describe "paper-identification-request"
  (after-each
    (when-let* ((buffer (get-buffer " *paper identification*")))
      (kill-buffer buffer)))

  (it "answers once, whatever else the backend sends"
    ;; A run over the corpus produced 51 proposals covering 26 papers: one
    ;; request called back twice, each call continued the walk, and the two
    ;; walks then shared the list of proposals
    (let (answers)
      (cl-letf (((symbol-function 'paper-text) (lambda (&rest _) ""))
                ((symbol-function 'gptel-request)
                 (lambda (_prompt &rest args)
                   (let ((callback (plist-get args :callback)))
                     (funcall callback '(reasoning . "which paper is this") nil)
                     (funcall callback "title: How Do Committees Invent?\nidentified: yes" nil)
                     (funcall callback t nil)))))
        (paper-identification-request "/tmp/papers/committees.pdf"
                                      (lambda (metadata) (push metadata answers))))
      (expect (length answers) :to-equal 1)
      (expect (plist-get (car answers) :title) :to-equal "How Do Committees Invent?")))

  (it "answers with nothing when the request fails"
    (let (answers)
      (cl-letf (((symbol-function 'paper-text) (lambda (&rest _) ""))
                ((symbol-function 'gptel-request)
                 (lambda (_prompt &rest args)
                   (funcall (plist-get args :callback) nil '(:status "404")))))
        (paper-identification-request "/tmp/papers/committees.pdf"
                                      (lambda (metadata) (push metadata answers))))
      (expect answers :to-equal '(nil))))

  (it "does not stream, so a string response is a whole one"
    (let (sent)
      (cl-letf (((symbol-function 'paper-text) (lambda (&rest _) ""))
                ((symbol-function 'gptel-request)
                 (lambda (_prompt &rest args) (setq sent args))))
        (paper-identification-request "/tmp/papers/committees.pdf" #'ignore))
      (expect (plist-get sent :stream) :to-be nil)
      (expect (buffer-local-value 'gptel-stream (get-buffer " *paper identification*"))
              :to-be nil))))

(describe "identify-papers-step"
  (it "asks one paper at a time and keeps the answers in that order"
    (let (shown)
      (cl-letf (((symbol-function 'paper-identification-request)
                 (lambda (file callback)
                   (funcall callback (list :title (file-name-base file) :identified t))))
                ((symbol-function 'paper-review-show)
                 (lambda (proposals) (setq shown proposals))))
        (identify-papers-step '("/tmp/papers/Hoare78.pdf"
                                "/tmp/papers/committees.pdf"
                                "/tmp/papers/huet-zipper.pdf")
                              '(:files nil :dois nil :keys nil) nil 3))
      (expect (mapcar (lambda (p) (file-name-nondirectory (plist-get p :file))) shown)
              :to-equal '("Hoare78.pdf" "committees.pdf" "huet-zipper.pdf"))))

  (it "keys each entry against the ones the run has already proposed"
    ;; The index is threaded through the walk rather than re-read: two
    ;; papers by the same author and year would otherwise share a key
    (let (shown)
      (cl-letf (((symbol-function 'paper-identification-request)
                 (lambda (_file callback)
                   (funcall callback '(:title "Communicating Sequential Processes"
                                       :author "Hoare, C. A. R." :year "1978"
                                       :identified t))))
                ((symbol-function 'paper-review-show)
                 (lambda (proposals) (setq shown proposals))))
        (identify-papers-step '("/tmp/papers/Hoare78.pdf" "/tmp/papers/hoare81emperor.pdf")
                              '(:files nil :dois nil :keys nil) nil 2))
      (expect (plist-get (nth 0 shown) :entry) :to-match "@misc{hoare_1978,")
      (expect (plist-get (nth 1 shown) :entry) :to-match "@misc{hoare_1978a,"))))

(describe "papers-without-entry"
  (let (root bib)
    (before-each
      (setq root (file-name-as-directory (file-truename (make-temp-file "papers" t)))
            bib (expand-file-name "references.bib" root))
      (dolist (name '("Hoare78.pdf" "committees.pdf" "huet-zipper.pdf"))
        (write-region "" nil (expand-file-name name root) nil 'silent))
      (with-temp-file bib
        (insert "@article{hoare_1978,\n  title = {Communicating Sequential Processes},\n"
                (format "  file = {%s}\n}\n" (expand-file-name "Hoare78.pdf" root)))))
    (after-each (delete-directory root t))

    (it "leaves out the papers an entry already points at"
      (let* ((papers-bibliography bib)
             (names (mapcar #'file-name-nondirectory (papers-without-entry root))))
        (expect (sort names #'string<)
                :to-equal '("committees.pdf" "huet-zipper.pdf"))))))

(describe "paper-review-entries"
  (it "reads back what the buffer holds, comments and all"
    (with-temp-buffer
      (insert "% 2 entries proposed\n\n"
              "% Hoare78.pdf\n"
              "@article{hoare_1978,\n  title = {Communicating Sequential Processes},\n"
              "  journal = {Communications of the ACM}\n}\n\n"
              "% committees.pdf   <- unsure, check the title\n"
              "@misc{conway_1968,\n  title = {How Do Committees Invent?}\n}\n")
      (let ((entries (paper-review-entries)))
        (expect (length entries) :to-equal 2)
        (expect (car entries) :to-match "\\`@article{hoare_1978,")
        (expect (car entries) :to-match "}\\'")
        (expect (nth 1 entries) :to-match "How Do Committees Invent"))))

  (it "reads an entry whose title carries an apostrophe or a quote"
    ;; A quote opening a string in the buffer's own syntax table would
    ;; swallow every entry after this one
    (with-temp-buffer
      (insert "@misc{hoare_1981,\n  title = {The Emperor's \"Old\" Clothes}\n}\n\n"
              "@misc{moggi_1991,\n  title = {Notions of Computation and Monads}\n}\n")
      (expect (length (paper-review-entries)) :to-equal 2)))

  (it "returns only what is left after a deletion"
    (with-temp-buffer
      (insert "% committees.pdf\n@misc{conway_1968,\n  title = {How Do Committees Invent?}\n}\n")
      (expect (length (paper-review-entries)) :to-equal 1)
      (erase-buffer)
      (insert "% committees.pdf\n")
      (expect (paper-review-entries) :to-be nil))))

(describe "paper-prompt-text properties"
  (it "sends no blank runs, no trailing blanks and nothing past the limit"
    (tc/checking "squeezed" (:num-tests 100 :max-size 30)
        [parts (gen/list (gen/elements '("Title" " " "\t" "\n" "\n\n\n" "  \n" "x")))
         limit (gen/choose 1 40)]
      (let* ((paper-identification-text-limit limit)
             (text (paper-prompt-text (apply #'concat parts))))
        (expect (<= (length text) limit) :to-be t)
        (expect text :not :to-match "\n\n\n")
        (expect text :not :to-match "[ \t]\n"))))

  (it "collapses a blank run to one empty line"
    (expect (paper-prompt-text "Title\n\n\n\nAuthor") :to-equal "Title\n\nAuthor"))

  (it "drops the blanks that end a line"
    (expect (paper-prompt-text "Title  \t\nAuthor") :to-equal "Title\nAuthor")))

(describe "paper-field-value"
  (it "strips the markdown a model wraps a value in"
    (expect (paper-field-value "**How Do _Committees_ Invent?**")
            :to-equal "How Do Committees Invent?")
    (expect (paper-field-value "`1968`") :to-equal "1968"))

  (it "reads an evasive answer in any case as no value"
    (let ((case-fold-search nil))
      (expect (paper-field-value "Unknown") :to-be nil)
      (expect (paper-field-value "N/A") :to-be nil)
      (expect (paper-field-value "None") :to-be nil))))

(defconst identify-tests--word-gen
  (gen/fmap (lambda (s) (concat "W" s)) gen/string-alphanumeric)
  "A word no model answer would read as evasive.")

(defconst identify-tests--value-gen
  (gen/fmap (lambda (words) (string-join (append words nil) " "))
            (gen/vector identify-tests--word-gen 1 4))
  "A field value of plain words.")

(s/def :paper.metadata/title (s/nilable stringp))
(s/def :paper.metadata/author (s/nilable stringp))
(s/def :paper.metadata/year (s/nilable (lambda (%) (string-match-p "\\`[0-9]\\{4\\}\\'" %))))
(s/def :paper.metadata/venue (s/nilable stringp))
(s/def :paper.metadata/identified booleanp)
(s/def :paper/metadata
       (s/keys :req-un [:paper.metadata/title :paper.metadata/author :paper.metadata/year
                        :paper.metadata/venue :paper.metadata/identified]))
(s/fdef paper-identification-parse
  :args (s/cat :response (s/nilable stringp))
  :ret (s/nilable :paper/metadata)
  :fn (lambda (%)
        (let ((ret (plist-get % :ret)))
          (and (eq (null ret) (null (map-nested-elt % '(:args :response))))
               (or (not (plist-get ret :identified)) (plist-get ret :title))))))

(describe "paper-identification-parse properties"
  (it "reads back every field of an answer, in any order and decoration"
    (tc/checking "answer round trip" (:num-tests 100 :max-size 10)
        [title identify-tests--value-gen
         author identify-tests--value-gen
         venue identify-tests--value-gen
         year (gen/choose 1900 2099)
         ranks (gen/vector gen/nat 5 5)
         decoration (gen/elements '("%s: %s" "- %s: %s" "**%s**: %s" "> %s:%s" "# %s : %s"
                                    "  %s:\t%s"))
         key-case (gen/elements '(identity upcase capitalize))]
      (let* ((lines (list (list "title" title) (list "authors" author)
                          (list "year" (number-to-string year)) (list "venue" venue)
                          (list "identified" "yes")))
             (answer (mapconcat (lambda (i)
                                  (pcase-let ((`(,key ,value) (nth i lines)))
                                    (format decoration (funcall key-case key) value)))
                                (sort (list 0 1 2 3 4)
                                      (lambda (a b) (< (aref ranks a) (aref ranks b))))
                                "\n")))
        (expect (paper-identification-parse answer)
                :to-equal (list :title title :author author :year (number-to-string year)
                                :venue venue :identified t)))))

  (it "returns metadata of the right shape for any response"
    (stest/checking 'paper-identification-parse '(:spec-test-check/opts (:num-tests 100))))

  (it "reads keys in any case"
    (let ((case-fold-search nil))
      (expect (paper-identification-parse "Title: Notions of Computation and Monads\nYEAR: 1991")
              :to-equal '(:title "Notions of Computation and Monads" :author nil
                          :year "1991" :venue nil :identified nil)))))

(describe "paper-fallback-title tags"
  (it "replaces a bracketed tag with a space between words"
    (expect (paper-fallback-title "/tmp/papers/committees[draft]final.pdf")
            :to-equal "committees final")))

(describe "paper-bibtex-entry exact"
  (it "writes an empty title when it has none"
    (expect (paper-bibtex-entry nil) :to-equal "@misc{paper,\n  title = {}\n}")))

(describe "paper-identification-request settings"
  (after-each
    (when-let* ((buffer (get-buffer " *paper identification*")))
      (kill-buffer buffer)))

  (it "refuses to run without gptel"
    (cl-letf (((symbol-function 'gptel-request) nil))
      (expect (paper-identification-request "/tmp/papers/a.pdf" #'ignore)
              :to-throw 'user-error)))

  (it "sends with the identification model and no tools"
    (cl-letf (((symbol-function 'paper-text) (lambda (&rest _) ""))
              ((symbol-function 'gptel-request) #'ignore))
      (paper-identification-request "/tmp/papers/a.pdf" #'ignore)
      (let ((buffer (get-buffer " *paper identification*")))
        (expect (buffer-local-value 'gptel-model buffer) :to-be paper-identification-model)
        (expect (local-variable-p 'gptel-use-tools buffer) :to-be t)
        (expect (buffer-local-value 'gptel-use-tools buffer) :to-be nil))))

  (it "answers once when a failure follows a response"
    (let (answers)
      (cl-letf (((symbol-function 'paper-text) (lambda (&rest _) ""))
                ((symbol-function 'gptel-request)
                 (lambda (_prompt &rest args)
                   (let ((callback (plist-get args :callback)))
                     (funcall callback "title: How Do Committees Invent?" nil)
                     (funcall callback nil nil)
                     (funcall callback 'abort nil)))))
        (paper-identification-request "/tmp/papers/committees.pdf"
                                      (lambda (metadata) (push metadata answers))))
      (expect (length answers) :to-equal 1))))

(describe "identify-papers-step progress"
  (it "reports which paper of how many it is asking about"
    (let (messages)
      (cl-letf (((symbol-function 'paper-identification-request)
                 (lambda (_file callback) (funcall callback nil)))
                ((symbol-function 'paper-review-show) #'ignore)
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
        (identify-papers-step '("/tmp/papers/Hoare78.pdf" "/tmp/papers/committees.pdf")
                              '(:files nil :dois nil :keys nil) nil 2))
      (expect (reverse messages)
              :to-equal '("Identifying 1/2: Hoare78.pdf" "Identifying 2/2: committees.pdf")))))

(describe "identify-papers"
  (it "refuses to run when every paper has an entry"
    (cl-letf (((symbol-function 'papers-without-entry) (lambda (&rest _) nil))
              ((symbol-function 'identify-papers-step) (lambda (&rest _) (error "Must not walk"))))
      (expect (identify-papers "/tmp/papers/") :to-throw 'user-error)))

  (it "walks the papers without an entry from a fresh index"
    (let (walked reported)
      (cl-letf (((symbol-function 'papers-without-entry)
                 (lambda (dir) (list (concat dir "a.pdf") (concat dir "b.pdf"))))
                ((symbol-function 'bibliography-index) (lambda (&rest _) '(:keys ("k"))))
                ((symbol-function 'identify-papers-step)
                 (lambda (&rest args) (setq walked args)))
                ((symbol-function 'message)
                 (lambda (fmt &rest args) (setq reported (apply #'format fmt args)))))
        (let ((paper-identification-model 'model-x))
          (identify-papers "/tmp/papers/")))
      (expect walked :to-equal '(("/tmp/papers/a.pdf" "/tmp/papers/b.pdf") (:keys ("k")) nil 2))
      (expect reported :to-equal "Identifying 2 papers with model-x"))))

(describe "paper-review-entries unbalanced"
  (it "stops at an entry left open"
    (with-temp-buffer
      (insert "@misc{a,\n  title = {A}\n}\n\n@misc{b,\n  title = {unclosed\n")
      (expect (paper-review-entries) :to-equal '("@misc{a,\n  title = {A}\n}")))))

(defmacro identify-tests--in-review (contents &rest body)
  "Run BODY in a live review buffer holding CONTENTS, killing it afterwards."
  (declare (indent 1))
  `(let ((buffer (generate-new-buffer " *review test*")))
     (unwind-protect
         (with-current-buffer buffer
           (insert ,contents)
           ,@body)
       (when (buffer-live-p buffer) (kill-buffer buffer)))))

(describe "paper-review-apply"
  (it "appends every entry left and closes the buffer"
    (let (appended reported)
      (identify-tests--in-review "@misc{a,\n}\n@misc{b,\n}\n"
        (cl-letf (((symbol-function 'append-bibliography-entries)
                   (lambda (entries) (setq appended entries)))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args) (setq reported (apply #'format fmt args)))))
          (let ((papers-bibliography "/tmp/papers/references.bib"))
            (paper-review-apply))
          (expect (buffer-live-p buffer) :to-be nil)))
      (expect appended :to-equal '("@misc{a,\n}" "@misc{b,\n}"))
      (expect reported :to-equal "Added 2 entries to references.bib")))

  (it "counts a single entry in the singular"
    (let (reported)
      (identify-tests--in-review "@misc{a,\n}\n"
        (cl-letf (((symbol-function 'append-bibliography-entries) #'ignore)
                  ((symbol-function 'message)
                   (lambda (fmt &rest args) (setq reported (apply #'format fmt args)))))
          (let ((papers-bibliography "/tmp/papers/references.bib"))
            (paper-review-apply))))
      (expect reported :to-equal "Added 1 entry to references.bib")))

  (it "writes nothing when every entry was deleted"
    (let (reported)
      (identify-tests--in-review "% all gone\n"
        (cl-letf (((symbol-function 'append-bibliography-entries)
                   (lambda (&rest _) (error "Must not write")))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args) (setq reported (apply #'format fmt args)))))
          (paper-review-apply)
          (expect (buffer-live-p buffer) :to-be nil)))
      (expect reported :to-equal "Nothing left to add"))))

(describe "paper-review-abort"
  (it "closes the buffer and says so"
    (let (reported)
      (identify-tests--in-review "@misc{a,\n}\n"
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args) (setq reported (apply #'format fmt args)))))
          (paper-review-abort)
          (expect (buffer-live-p buffer) :to-be nil)))
      (expect reported :to-equal "Proposals dropped"))))

(describe "paper-review-show"
  (it "lists the proposals, marks the unsure ones and opens at the top"
    (let (popped)
      (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (setq popped b))))
        (let ((buffer (paper-review-show
                       '((:file "/tmp/papers/Hoare78.pdf" :entry "@article{hoare_1978,\n}"
                          :identified t)
                         (:file "/tmp/papers/committees.pdf" :entry "@misc{conway_1968,\n}"
                          :identified nil)))))
          (unwind-protect
              (with-current-buffer buffer
                (expect (buffer-name) :to-equal "*paper identification*")
                (expect popped :to-be buffer)
                (expect major-mode :to-be 'paper-review-mode)
                (expect (point) :to-equal 1)
                (expect (buffer-string) :to-equal
                        (concat "% 2 entries proposed, 1 of them unsure and marked below.\n"
                                "% Edit or delete freely: what is left here is what gets written.\n"
                                "\n% Hoare78.pdf\n@article{hoare_1978,\n}\n"
                                "\n% committees.pdf   <- unsure, check the title\n"
                                "@misc{conway_1968,\n}\n")))
            (kill-buffer buffer))))))

  (it "counts only the unsure proposals as unsure"
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (let ((buffer (paper-review-show
                     '((:file "/tmp/papers/a.pdf" :entry "@misc{a,\n}" :identified nil)))))
        (unwind-protect
            (expect (with-current-buffer buffer
                      (buffer-substring (point-min) (line-end-position)))
                    :to-equal "% 1 entries proposed, 1 of them unsure and marked below.")
          (kill-buffer buffer)))))

  (it "replaces what an earlier run left in the buffer"
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (let ((buffer (paper-review-show nil)))
        (unwind-protect
            (progn
              (paper-review-show nil)
              (expect (with-current-buffer buffer (buffer-string)) :to-equal
                      (concat "% 0 entries proposed, 0 of them unsure and marked below.\n"
                              "% Edit or delete freely: what is left here is what gets written.\n")))
          (kill-buffer buffer))))))

;;; identify-tests.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

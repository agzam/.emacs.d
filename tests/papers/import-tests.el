;;; tests/papers/import-tests.el --- paper import specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'spec-test)

;; config.el owns these; the autoload file only reads them at runtime.
(defvar papers-directory "/tmp/papers/")
(defvar papers-bibliography "/tmp/papers/references.bib")

(load-module-file "modules/papers/autoload/import.el")

(defmacro import-tests--confined (dir &rest body)
  "Run BODY with file writes, moves and deletions confined to DIR.
Any such operation on a path outside DIR signals instead of running."
  (declare (indent 1))
  `(let ((root (file-name-as-directory (file-truename ,dir)))
         ;; Native compilation writes a trampoline per stubbed primitive here.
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
                     (inside file)
                     (apply real-write start end file args)))
                  (real-delete (symbol-function 'delete-file))
                  ((symbol-function 'delete-file)
                   (lambda (file &rest args) (inside file) (apply real-delete file args)))
                  (real-delete-directory (symbol-function 'delete-directory))
                  ((symbol-function 'delete-directory)
                   (lambda (file &rest args)
                     (inside file) (apply real-delete-directory file args)))
                  (real-rename (symbol-function 'rename-file))
                  ((symbol-function 'rename-file)
                   (lambda (file new &rest args)
                     (inside file) (inside new) (apply real-rename file new args)))
                  (real-copy (symbol-function 'copy-file))
                  ((symbol-function 'copy-file)
                   (lambda (file new &rest args)
                     (inside file) (inside new) (apply real-copy file new args))))
         ,@body))))

(defconst import-tests--crossref-answer
  " @inproceedings{Haas_2017, title={Bringing the web up to speed with WebAssembly}, url={http://dx.doi.org/10.1145/3062341.3062363}, DOI={10.1145/3062341.3062363}, booktitle={Proceedings of the 38th ACM SIGPLAN Conference on Programming Language Design and Implementation}, publisher={ACM}, author={Haas, Andreas and Rossberg, Andreas and Schuff, Derek L. and Titzer, Ben L. and Holman, Michael and Gohman, Dan and Wagner, Luke and Zakai, Alon and Bastien, JF}, year={2017}, month=jun, pages={185–200}, collection={PLDI ’17} }"
  "A Crossref answer in its usual one-line shape, bare month and leading space included.")

(defconst import-tests--datacite-answer
  "@misc{https://doi.org/10.48550/arxiv.1809.10756,
  doi = {10.48550/ARXIV.1809.10756},
  url = {https://arxiv.org/abs/1809.10756},
  author = {van de Meent, Jan-Willem and Paige, Brooks and Yang, Hongseok and Wood, Frank},
  keywords = {Machine Learning (stat.ML), Artificial Intelligence (cs.AI), FOS: Computer and information sciences},
  title = {An Introduction to Probabilistic Programming},
  publisher = {arXiv},
  year = {2018},
  copyright = {arXiv.org perpetual, non-exclusive license}
}"
  "A DataCite answer for an arXiv id, keyed by its DOI URL as DataCite keys it.")

(defun import-tests--answer-fields (entry)
  "Return the fields of ENTRY the import reads, as a plist."
  (list :key (bibtex-entry-key entry)
        :title (bibtex-entry-field entry "title")
        :author (bibtex-entry-field entry "author")
        :year (bibtex-entry-field entry "year")
        :doi (or (bibtex-entry-field entry "DOI") (bibtex-entry-field entry "doi"))))

(s/def :bibtex.answer/key stringp)
(s/def :bibtex.answer/title (lambda (%) (and (stringp %) (not (string-empty-p %)))))
(s/def :bibtex.answer/author (lambda (%) (and (stringp %) (string-match-p "," %))))
(s/def :bibtex.answer/year (lambda (%) (and (stringp %) (string-match-p "\\`[0-9]\\{4\\}\\'" %))))
(s/def :bibtex.answer/doi (lambda (%) (and (stringp %) (string-match-p "\\`10\\.[0-9]\\{4,\\}/" %))))
(s/def :bibtex/answer
       (s/keys :req-un [:bibtex.answer/key :bibtex.answer/title :bibtex.answer/year
                        :bibtex.answer/doi]
               :opt-un [:bibtex.answer/author]))

(s/fdef paper-identifier
  :args (s/cat :text stringp)
  :ret (s/nilable consp)
  :fn (lambda (%)
        (let ((ret (plist-get % :ret)))
          (or (null ret)
              (and (memq (car ret) '(doi arxiv))
                   (string-search (cdr ret) (map-nested-elt % '(:args :text))))))))

(defconst import-tests--word-gen
  (gen/fmap (lambda (s) (concat "w" s)) gen/string-alphanumeric)
  "A word that holds no digit run a DOI or arXiv reader could take.")

(defconst import-tests--letters-gen
  (gen/fmap (lambda (chars) (concat "W" (apply #'string chars)))
            (gen/list (gen/elements (string-to-list "abcdefgh"))))
  "A capitalised word of letters, never `and'.")

(describe "paper-identifier"
  (it "finds a plain DOI"
    (expect (paper-identifier "we cite 10.1145/3062341.3062363 here")
            :to-equal '(doi . "10.1145/3062341.3062363")))

  (it "strips sentence punctuation trailing the DOI"
    ;; Academia Letters prints the DOI at the end of a sentence
    (expect (paper-identifier "see 10.20935/AL498.")
            :to-equal '(doi . "10.20935/AL498")))

  (it "rejects the dummy DOI publisher LaTeX templates leave behind"
    ;; hopl-4-emacs-lisp.pdf ships with the ACM template placeholder;
    ;; resolving it returns an unrelated paper
    (expect (paper-identifier "DOI: 10.1145/nnnnnnn.nnnnnnn") :to-be nil)
    (expect (paper-identifier "DOI: 10.1145/XXXXXXX.XXXXXXX") :to-be nil))

  (it "finds an arXiv id in the usual spellings"
    (expect (paper-identifier "arXiv:1809.10756") :to-equal '(arxiv . "1809.10756"))
    (expect (paper-identifier "arXiv: 0903.0340v3") :to-equal '(arxiv . "0903.0340")))

  (it "returns nil for pre-DOI papers that print no identifier"
    (expect (paper-identifier "Communicating Sequential Processes\nC. A. R. Hoare")
            :to-be nil)))

(describe "bibtex-entry-with-file"
  (it "inserts a file field before the closing brace"
    (expect (bibtex-entry-with-file "@misc{k, title={T}\n}" "/tmp/a.pdf")
            :to-equal "@misc{k, title={T},\n  file = {/tmp/a.pdf}\n}"))

  (it "refuses anything that is not an entry"
    (expect (bibtex-entry-with-file "not an entry" "/tmp/a.pdf") :to-throw 'error)))

(describe "bibtex-author-family"
  ;; Every fixture here is an author field copied out of references.bib.
  (it "keeps a multi-word family name whole"
    ;; Taking the first whitespace token keyed this paper `van_2018'
    (expect (bibtex-author-family
             "van de Meent, Jan-Willem and Paige, Brooks and Yang, Hongseok and Wood, Frank")
            :to-equal "van de Meent"))

  (it "reads the family name before the comma of the first author"
    (expect (bibtex-author-family "Fong, Brendan and Spivak, David I")
            :to-equal "Fong")
    (expect (bibtex-author-family "Baez, John C. and Stay, Mike") :to-equal "Baez"))

  (it "reads the last word when the first author is written given-name first"
    ;; The hand-written 2021 entry spells its authors this way
    (expect (bibtex-author-family
             "Andreas Haas and Andreas Rossberg and Derek L. Schuff and Ben Titzer")
            :to-equal "Haas"))

  (it "reads a single author"
    (expect (bibtex-author-family "McPherson, Guy") :to-equal "McPherson"))

  (it "unwraps a brace-protected family name"
    (expect (bibtex-author-family "{van de Meent}, Jan-Willem")
            :to-equal "van de Meent"))

  (it "returns nil for a missing or empty field"
    (expect (bibtex-author-family nil) :to-be nil)
    (expect (bibtex-author-family "   ") :to-be nil)))

(describe "bibtex-citekey"
  (it "normalises the key Crossref supplies, so the bib keeps one scheme"
    ;; Crossref answers `McPherson_2021' and DataCite answers a DOI URL;
    ;; passing both through left the bibliography in two styles
    (expect (bibtex-citekey
             "@article{McPherson_2021, title={Rapid Loss of Habitat for Homo sapiens},
  author={McPherson, Guy}, year={2021}}")
            :to-equal "mcpherson_2021"))

  (it "rebuilds the DOI URL DataCite hands back as a key"
    ;; arXiv entries come back keyed by their own URL, which BibTeX rejects
    (expect (bibtex-citekey
             "@article{https://doi.org/10.48550/arxiv.0903.0340,
  author = {Baez, John C. and Stay, Mike},
  year = {2009}}")
            :to-equal "baez_2009"))

  (it "keys a multi-word family name on the whole name"
    (expect (bibtex-citekey
             "@misc{https://doi.org/10.48550/arxiv.1809.10756,
  author = {van de Meent, Jan-Willem and Paige, Brooks and Yang, Hongseok and Wood, Frank},
  title = {An Introduction to Probabilistic Programming},
  year = {2018}}")
            :to-equal "vandemeent_2018"))

  (it "falls back to the author alone when no year is present"
    (expect (bibtex-citekey "@misc{https://x/y, author = {Hoare, C. A. R.}}")
            :to-equal "hoare"))

  (it "falls back to the DOI when there is no author either"
    (expect (bibtex-citekey "@misc{https://x/y, doi = {10.5/ab}}")
            :to-equal "10_5_ab"))

  (it "falls back to the title when there is no DOI either"
    ;; The identification pass writes entries with neither: a model that
    ;; reads a title off page one but credits nobody would otherwise key
    ;; every one of them `paper'
    (expect (bibtex-citekey "@misc{paper, title = {Out of the Tar Pit}}")
            :to-equal "out_of_the_tar_pit")))

(describe "bibtex-title-key"
  (it "joins the words of a title"
    (expect (bibtex-title-key "Out of the Tar Pit") :to-equal "out_of_the_tar_pit"))

  (it "cuts a long title at a word, keeping the key bounded"
    (let ((key (bibtex-title-key
                "Physics, Topology, Logic and Computation: A Rosetta Stone")))
      (expect key :to-equal "physics_topology_logic_and_computation")
      (expect (length key) :to-be-less-than 41)))

  (it "shrinks a title to whatever ASCII it carries"
    (expect (bibtex-title-key "Clojure_на_производстве") :to-equal "clojure"))

  (it "returns nil when it carries none, leaving the caller its own default"
    (expect (bibtex-title-key "на производстве") :to-be nil)
    (expect (bibtex-title-key nil) :to-be nil)))

(describe "bibtex-safe-value"
  (it "removes what would unbalance an entry"
    (expect (bibtex-safe-value "Fast and Loose Reasoning is {Morally} Correct")
            :to-equal "Fast and Loose Reasoning is Morally Correct")))

(describe "bibtex-entry-key"
  (it "reads the key as written, without rebuilding it"
    ;; The index records the unique key an entry carries, suffix and all
    (expect (bibtex-entry-key "@article{hoare_1978a, title={T}}")
            :to-equal "hoare_1978a"))

  (it "returns nil when there is no key"
    (expect (bibtex-entry-key "@article{, title={T}}") :to-be nil)))

(describe "bibtex-entry-field"
  (it "keeps a braced value containing commas whole"
    ;; rosetta-stone.pdf reported its title as "Physics" while the reader
    ;; stopped at the first comma
    (expect (bibtex-entry-field
             "@article{k, title = {Physics, Topology, Logic and Computation}, year = {2009}}"
             "title")
            :to-equal "Physics, Topology, Logic and Computation"))

  (it "handles nested braces"
    (expect (bibtex-entry-field "@misc{k, title = {A {B, C} D}}" "title")
            :to-equal "A {B, C} D"))

  (it "reads a quoted value"
    (expect (bibtex-entry-field "@misc{k, title = \"Plain, quoted\"}" "title")
            :to-equal "Plain, quoted"))

  (it "reads a bare value"
    (expect (bibtex-entry-field "@misc{k, year = 2017, title = {T}}" "year")
            :to-equal "2017"))

  (it "returns nil for an absent field"
    (expect (bibtex-entry-field "@misc{k, title = {T}}" "doi") :to-be nil)))

(describe "bibliography-index"
  (let (bib index)
    (before-each
      (setq bib (make-temp-file "refs" nil ".bib"))
      (with-temp-file bib
        ;; The oldest entry here records no file field at all
        (insert "@inproceedings{haas17_bring_webas,\n"
                "  DOI = {10.1145/3062341.3062363}\n}\n\n"
                "@article{baez_2009,\n  file = {/tmp/papers/rosetta.pdf}\n}\n"))
      (setq index (let ((papers-bibliography bib)) (bibliography-index))))
    (after-each (delete-file bib))

    (it "reads files, DOIs and citekeys in one pass"
      ;; An import run holds this instead of re-parsing the bib per paper
      (expect (plist-get index :files) :to-equal '("/tmp/papers/rosetta.pdf"))
      (expect (plist-get index :dois) :to-equal '("10.1145/3062341.3062363"))
      (expect (sort (plist-get index :keys) #'string<)
              :to-equal '("baez_2009" "haas17_bring_webas")))

    (it "sees a paper recorded by its file field"
      (expect (bibliography-index-holds-p index "/tmp/papers/rosetta.pdf" nil)
              :to-be-truthy))

    (it "sees a paper whose entry records no file, by matching the DOI"
      ;; haas17_bring_webas.pdf was re-proposed for import because the
      ;; file-only check could not see the 2021 hand-written entry
      (expect (bibliography-index-holds-p
               index "/tmp/papers/haas17_bring_webas.pdf"
               "@inproceedings{X, DOI = {10.1145/3062341.3062363}}")
              :to-be-truthy))

    (it "matches the DOI case-insensitively"
      (expect (bibliography-index-holds-p
               index "/tmp/papers/other.pdf"
               "@misc{X, doi = {10.1145/3062341.3062363}}")
              :to-be-truthy))

    (it "catches a paper that scraped a cited work's DOI"
      ;; WebAssembly-spec-Draft.pdf prints the PLDI paper's DOI in its
      ;; references, and resolved to that paper's entry
      (expect (bibliography-index-holds-p
               index "/tmp/papers/WebAssembly-spec-Draft.pdf"
               "@inproceedings{Haas_2017, DOI = {10.1145/3062341.3062363}}")
              :to-be-truthy))

    (it "passes a genuinely new paper through"
      (expect (bibliography-index-holds-p
               index "/tmp/papers/new.pdf" "@misc{X, doi = {10.9999/new}}")
              :to-be nil))

    (it "holds a paper appended earlier in the same run, without re-reading"
      ;; The bib on disk is left untouched here: only the index may answer
      (let* ((entry (concat "@misc{vandemeent_2018,\n"
                            "  author = {van de Meent, Jan-Willem and Paige, Brooks},\n"
                            "  doi = {10.48550/ARXIV.1809.10756},\n"
                            "  file = {/tmp/papers/probabilistic_programming.pdf}\n}"))
             (extended (bibliography-index-add index entry)))
        (expect (bibliography-index-holds-p
                 extended "/tmp/papers/probabilistic_programming.pdf" nil)
                :to-be-truthy)
        (expect (bibliography-index-holds-p
                 extended "/tmp/papers/other.pdf"
                 "@misc{X, doi = {10.48550/arxiv.1809.10756}}")
                :to-be-truthy)
        (expect (member "vandemeent_2018" (plist-get extended :keys))
                :to-be-truthy)))

    (it "keeps the unique suffix the appended entry carries"
      ;; Recomputing the key here would drop the collision suffix
      (let ((extended (bibliography-index-add
                       index "@misc{baez_2009a, author = {Baez, John C.}, year = {2009}}")))
        (expect (member "baez_2009a" (plist-get extended :keys)) :to-be-truthy)))))

(describe "prepared-bibliography-entry"
  (it "takes the citekeys already used from the index it is handed"
    (let ((index '(:files nil :dois nil :keys ("vandemeent_2018"))))
      (expect (prepared-bibliography-entry
               "@misc{https://doi.org/10.48550/arxiv.1809.10756,
  author = {van de Meent, Jan-Willem and Paige, Brooks and Yang, Hongseok and Wood, Frank},
  year = {2018}}"
               "/tmp/papers/probabilistic_programming.pdf" index)
              :to-match "@misc{vandemeent_2018a,"))))

(describe "bibtex-entry-with-key"
  (it "replaces the key and leaves the rest untouched"
    (expect (bibtex-entry-with-key "@article{old, title={T}}" "new")
            :to-equal "@article{new, title={T}}")))

(describe "unique-citekey"
  (it "returns the key when it is free"
    (expect (unique-citekey "hoare_1978" '("wadler_1989")) :to-equal "hoare_1978"))

  (it "suffixes a letter on collision"
    (expect (unique-citekey "hoare_1978" '("hoare_1978")) :to-equal "hoare_1978a")
    (expect (unique-citekey "hoare_1978" '("hoare_1978" "hoare_1978a"))
            :to-equal "hoare_1978b")))

(describe "bibliography readers"
  (let (bib)
    (before-each
      (setq bib (make-temp-file "refs" nil ".bib"))
      (with-temp-file bib
        (insert "@inproceedings{haas17_bring_webas,\n"
                "  title = {Bringing the web up to speed},\n"
                "  file = {/tmp/papers/haas.pdf}\n}\n\n"
                "@article{baez_2009,\n  file = {/tmp/papers/rosetta.pdf}\n}\n")))
    (after-each (delete-file bib))

    (it "reads every citekey"
      (let ((papers-bibliography bib))
        (expect (sort (bibliography-keys) #'string<)
                :to-equal '("baez_2009" "haas17_bring_webas"))))

    (it "reads every recorded PDF path"
      (let ((papers-bibliography bib))
        (expect (sort (bibliography-files) #'string<)
                :to-equal '("/tmp/papers/haas.pdf" "/tmp/papers/rosetta.pdf"))))

    (it "reads a path whose filename carries braces"
      ;; A path cut at the first `}' matches nothing, so its work was
      ;; proposed for import again on every run
      (let ((braced (make-temp-file "refs" nil ".bib")))
        (unwind-protect
            (progn
              (with-temp-file braced
                (insert "@book{prolog,\n"
                        "  file = {/tmp/books/Logic Programming {8EDB06BF}.1.pdf}\n}\n"))
              (expect (bibliography-files braced)
                      :to-equal '("/tmp/books/Logic Programming {8EDB06BF}.1.pdf")))
          (delete-file braced))))

    (it "reads nothing from a bib that does not exist"
      (let ((papers-bibliography "/tmp/definitely-absent.bib"))
        (expect (bibliography-keys) :to-be nil)
        (expect (bibliography-files) :to-be nil)))))

(describe "bibtex-entry-for-identifier"
  (it "maps an arXiv id onto its DataCite DOI"
    (let (requested)
      (cl-letf (((symbol-function 'url-retrieve-synchronously)
                 (lambda (url &rest _) (setq requested url) nil)))
        (bibtex-entry-for-identifier '(arxiv . "1809.10756"))
        (expect requested :to-match "10\\.48550%2FarXiv\\.1809\\.10756"))))

  (it "returns the entry body of a successful response"
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _)
                 (let ((buffer (generate-new-buffer " *stub*")))
                   (with-current-buffer buffer
                     (insert "HTTP/1.1 200 OK\nContent-Type: application/x-bibtex\n\n"
                             "@misc{k, title={T}}\n"))
                   buffer))))
      (expect (bibtex-entry-for-identifier '(doi . "10.5/ab"))
              :to-equal "@misc{k, title={T}}")))

  (it "returns nil when the DOI does not resolve"
    (cl-letf (((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest _)
                 (let ((buffer (generate-new-buffer " *stub*")))
                   (with-current-buffer buffer
                     (insert "HTTP/1.1 404 Not Found\n\nnope"))
                   buffer))))
      (expect (bibtex-entry-for-identifier '(doi . "10.5/nope")) :to-be nil)))

  (it "rejects an identifier of an unknown kind"
    (expect (bibtex-entry-for-identifier '(isbn . "123")) :to-throw 'error)))

(describe "paper-identifier properties"
  (it "finds a DOI printed anywhere in the text"
    (tc/checking "doi found" (:num-tests 100 :max-size 15)
        [before (gen/list import-tests--word-gen)
         after (gen/list import-tests--word-gen)
         registrant (gen/choose 1000 99999)
         suffix (gen/not-empty
                 (gen/list (gen/elements '("a" "b" "h" "1" "9" "/" "." "_" "-" "(85)"))))
         stop (gen/elements '("" "." "," ";"))
         wrapped gen/boolean]
      (let ((doi (format "10.%d/%sk" registrant (apply #'concat suffix))))
        (expect (paper-identifier
                 (string-join (append before
                                      (list (if wrapped
                                                (concat "(" doi ")" stop)
                                              (concat doi stop)))
                                      after)
                              " "))
                :to-equal (cons 'doi doi)))))

  (it "finds an arXiv id in any of its spellings"
    (tc/checking "arxiv found" (:num-tests 100 :max-size 15)
        [before (gen/list import-tests--word-gen)
         yymm (gen/choose 1000 9999)
         number (gen/choose 1000 99999)
         spelling (gen/elements '("arXiv:%s" "arXiv: %s" "arxiv %s" "ARXIV:%s"))
         version (gen/elements '("" "v1" "v12"))]
      (let ((id (format "%d.%d" yymm number)))
        (expect (paper-identifier
                 (string-join (append before (list (concat (format spelling id) version))) " "))
                :to-equal (cons 'arxiv id)))))

  (it "keeps the parentheses inside an old Elsevier DOI"
    (expect (paper-identifier "doi:10.1016/0004-3702(85)90063-3")
            :to-equal '(doi . "10.1016/0004-3702(85)90063-3")))

  (it "drops the parenthesis that closes a citation around the DOI"
    (expect (paper-identifier "(doi:10.1145/3062341.3062363).")
            :to-equal '(doi . "10.1145/3062341.3062363"))
    (expect (paper-identifier "(see 10.1016/0004-3702(85)90063-3)")
            :to-equal '(doi . "10.1016/0004-3702(85)90063-3")))

  (it "keeps a closing parenthesis that its DOI opened"
    (expect (paper-identifier "10.1234/ab(12)") :to-equal '(doi . "10.1234/ab(12)"))
    (expect (paper-identifier "10.1234/a)b") :to-equal '(doi . "10.1234/a)b")))

  (it "drops the punctuation before the parenthesis that closes a citation"
    (expect (paper-identifier "(doi 10.1234/ab.)") :to-equal '(doi . "10.1234/ab")))

  (it "answers nil or an identifier the text carries"
    (stest/checking 'paper-identifier '(:spec-test-check/opts (:num-tests 100)))))

(describe "paper-text"
  (it "asks mutool for the text of the first two pages"
    (let (args)
      (cl-letf (((symbol-function 'executable-find) (lambda (name) (equal name "mutool")))
                ((symbol-function 'call-process)
                 (lambda (&rest a) (setq args a) (insert "page text") 0)))
        (expect (paper-text "/tmp/papers/a.pdf") :to-equal "page text")
        (expect args :to-equal '("mutool" nil t nil "draw" "-F" "txt" "-o" "-"
                                 "/tmp/papers/a.pdf" "1-2")))))

  (it "passes the pages it is given"
    (let (args)
      (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                ((symbol-function 'call-process) (lambda (&rest a) (setq args a) 0)))
        (paper-text "/tmp/papers/a.pdf" "3")
        (expect (car (last args)) :to-equal "3"))))

  (it "refuses to run without mutool"
    (cl-letf (((symbol-function 'executable-find) (lambda (_) nil))
              ((symbol-function 'call-process) (lambda (&rest _) (error "Must not run"))))
      (expect (paper-text "/tmp/papers/a.pdf") :to-throw 'user-error))))

(describe "bibtex-entry-for-identifier request"
  (defun import-tests--fetch (identifier response)
    "Fetch IDENTIFIER from a stub answering RESPONSE; return what was asked and got."
    (let (asked headers accept buffer)
      (cl-letf (((symbol-function 'url-retrieve-synchronously)
                 (lambda (&rest args)
                   (setq asked args
                         headers url-request-extra-headers
                         accept url-mime-accept-string
                         buffer (generate-new-buffer " *stub*"))
                   (with-current-buffer buffer (insert response))
                   buffer)))
        (let ((entry (bibtex-entry-for-identifier identifier)))
          (list :entry entry :asked asked :headers headers :accept accept
                :live (buffer-live-p buffer))))))

  (it "asks doi.org for BibTeX, silently, with a timeout"
    (let ((run (import-tests--fetch '(doi . "10.5/ab") "HTTP/1.1 200 OK\n\n@misc{k}")))
      (expect (plist-get run :asked) :to-equal '("https://doi.org/10.5%2Fab" t nil 30))
      (expect (plist-get run :headers) :to-equal '(("Accept" . "application/x-bibtex")))
      (expect (plist-get run :accept) :to-equal "application/x-bibtex")))

  (it "kills the response buffer"
    (expect (plist-get (import-tests--fetch '(doi . "10.5/ab") "HTTP/1.1 200 OK\n\n@misc{k}")
                       :live)
            :to-be nil))

  (it "returns nil for a success that carries no body"
    (expect (plist-get (import-tests--fetch '(doi . "10.5/ab") "HTTP/1.1 200 OK\nX: y")
                       :entry)
            :to-be nil))

  (it "decodes the UTF-8 body"
    (expect (plist-get (import-tests--fetch
                        '(doi . "10.5/ab")
                        (concat "HTTP/1.1 200 OK\n\n"
                                (encode-coding-string "@misc{k, pages={185–200}}" 'utf-8)))
                       :entry)
            :to-equal "@misc{k, pages={185–200}}")))

(describe "recorded doi.org answers"
  (it "carry the fields the import reads"
    (expect (import-tests--answer-fields import-tests--crossref-answer)
            :to-conform-to :bibtex/answer)
    (expect (import-tests--answer-fields import-tests--datacite-answer)
            :to-conform-to :bibtex/answer))

  (it "key the way the bibliography keys them"
    (expect (bibtex-citekey import-tests--crossref-answer) :to-equal "haas_2017")
    (expect (bibtex-citekey import-tests--datacite-answer) :to-equal "vandemeent_2018"))

  (it "read a bare value up to its comma"
    (expect (bibtex-entry-field import-tests--crossref-answer "month") :to-equal "jun")))

(describe "bibtex-entry-field properties"
  (it "reads back every field an entry is written with"
    (tc/checking "field round trip" (:num-tests 100 :max-size 10)
        [values (gen/vector
                 (gen/one-of
                  [(gen/fmap (lambda (parts) (list 'braced (apply #'concat parts)))
                             (gen/list (gen/elements '("Ab" " " ", " "{Cd}" "{E, F}" "-" "\"q\""))))
                   (gen/fmap (lambda (parts) (list 'quoted (apply #'concat parts)))
                             (gen/list (gen/elements '("Ab" " " ", " "{Cd}" "-"))))
                   (gen/fmap (lambda (n) (list 'bare (number-to-string n))) gen/nat)])
                 5 5)]
      (let* ((names '("title" "author" "year" "journal" "note"))
             (entry (concat "@misc{key,\n"
                            (string-join
                             (seq-map-indexed
                              (lambda (v i)
                                (format "  %s = %s" (nth i names)
                                        (pcase v
                                          (`(braced ,s) (format "{%s}" s))
                                          (`(quoted ,s) (format "\"%s\"" s))
                                          (`(bare ,s) s))))
                              (append values nil))
                             ",\n")
                            "\n}")))
        (seq-do-indexed
         (lambda (v i)
           (expect (bibtex-entry-field entry (nth i names))
                   :to-equal (string-trim (cadr v))))
         (append values nil)))))

  (it "reads an unterminated braced value without signaling"
    (expect (bibtex-entry-field "@misc{k, title = {ab" "title") :to-be-truthy)))

(describe "bibtex-author-family properties"
  (it "names the first author's family in either spelling"
    (tc/checking "first family" (:num-tests 100 :max-size 8)
        [authors (gen/not-empty
                  (gen/list (gen/fmap (lambda (v) (append v nil))
                                      (gen/tuple (gen/fmap (lambda (v) (append v nil))
                                                           (gen/vector import-tests--letters-gen 1 3))
                                                 import-tests--letters-gen))))
         family-first gen/boolean]
      (let ((field (string-join
                    (mapcar (pcase-lambda (`(,family ,given))
                              (if family-first
                                  (format "%s, %s" (string-join family " ") given)
                                (format "%s %s" given (car (last family)))))
                            authors)
                    " and ")))
        (expect (bibtex-author-family field)
                :to-equal (if family-first
                              (string-join (car (car authors)) " ")
                            (car (last (car (car authors)))))))))

  (it "skips an empty author before the first `and'"
    (expect (bibtex-author-family " and Hoare, C. A. R.") :to-equal "Hoare")))

(describe "bibtex-title-key properties"
  (it "joins whole ASCII words of the title, within 40 characters"
    (tc/checking "legal key" (:num-tests 100 :max-size 30)
        [title gen/string]
      (let ((key (bibtex-title-key title))
            (words (split-string (downcase title) "[^a-z0-9]+" t)))
        (if (null words)
            (expect key :to-be nil)
          (expect key :to-match "\\`[a-z0-9]+\\(?:_[a-z0-9]+\\)*\\'")
          (expect (<= (length key) 40) :to-be t)
          (if (string-match-p "_" key)
              (expect (seq-every-p (lambda (w) (member w words)) (split-string key "_"))
                      :to-be t)
            (expect (seq-some (lambda (w) (string-prefix-p key w)) words) :to-be-truthy))))))

  (it "keeps a key of exactly 40 characters whole"
    (let ((title (concat (make-string 19 ?a) " " (make-string 20 ?b))))
      (expect (bibtex-title-key title)
              :to-equal (concat (make-string 19 ?a) "_" (make-string 20 ?b)))))

  (it "cuts a key of 41 characters at a word"
    (expect (bibtex-title-key (concat (make-string 19 ?a) " " (make-string 21 ?b)))
            :to-equal (make-string 19 ?a))))

(describe "bibtex-citekey fallbacks"
  (it "takes the year from a date field"
    (expect (bibtex-citekey "@misc{x, author = {Hoare, C.}, date = {1978-08-01}}")
            :to-equal "hoare_1978"))

  (it "takes a date shorter than a year whole"
    (expect (bibtex-citekey "@misc{x, author = {Hoare, C.}, date = {78}}")
            :to-equal "hoare_78"))

  (it "keys an entry that carries nothing as `paper'"
    (expect (bibtex-citekey "@misc{x, note = {n}}") :to-equal "paper")))

(describe "bibtex-entry-with-key properties"
  (it "writes any key so that it reads back as written"
    (tc/checking "key round trip" (:num-tests 100 :max-size 10)
        [old (gen/elements '("old" "OLD" "Old" "https://doi.org/10.5/x"))
         key (gen/not-empty
              (gen/fmap (lambda (chars) (apply #'string chars))
                        (gen/list (gen/elements (string-to-list "abXY09_:\\&")))))]
      (expect (bibtex-entry-key
               (bibtex-entry-with-key (format "@article{%s, title={T}}" old) key))
              :to-equal key)))

  (it "keeps the case of the new key over an upper-case old one"
    (expect (bibtex-entry-with-key "@article{OLD, title={T}}" "new")
            :to-equal "@article{new, title={T}}"))

  (it "writes a backslash in the key literally"
    (expect (bibtex-entry-with-key "@article{old, title={T}}" "a\\&b")
            :to-equal "@article{a\\&b, title={T}}")))

(describe "unique-citekey properties"
  (it "returns a key starting with KEY that EXISTING does not hold"
    (tc/checking "unique" (:num-tests 100 :max-size 30)
        [taken (gen/list (gen/elements (cons "" (mapcar #'char-to-string
                                                       (string-to-list "abcdefghijklmnopqrstuvwxyz")))))]
      (let* ((existing (mapcar (lambda (s) (concat "k" s)) taken))
             (key (unique-citekey "k" existing)))
        (expect (string-prefix-p "k" key) :to-be t)
        (expect (member key existing) :to-be nil))))

  (it "falls back to a timestamp once every letter is taken"
    (let* ((existing (cons "k" (mapcar (lambda (c) (concat "k" (char-to-string c)))
                                       (string-to-list "abcdefghijklmnopqrstuvwxyz"))))
           (key (unique-citekey "k" existing)))
      (expect key :to-match "\\`k[0-9]+\\'")
      (expect (member key existing) :to-be nil))))

(describe "bibtex-entry-with-file errors"
  (it "quotes the first 60 characters of what it could not parse"
    (let ((text (make-string 70 ?x)))
      (expect (condition-case err (bibtex-entry-with-file text "/tmp/a.pdf")
                (error (cadr err)))
              :to-equal (concat "Not a parseable BibTeX entry: " (make-string 60 ?x))))))

(describe "bibliography-index-add properties"
  (it "makes the index hold the file and DOI of the entry it adds"
    (tc/checking "index holds" (:num-tests 50 :max-size 10)
        [name import-tests--letters-gen
         doi-suffix import-tests--letters-gen
         has-doi gen/boolean]
      (let* ((file (format "/tmp/papers/%s.pdf" name))
             (doi (format "10.5555/%s" doi-suffix))
             (entry (concat "@misc{" (downcase name) ",\n  title = {T}"
                            (when has-doi (format ",\n  doi = {%s}" doi))
                            (format ",\n  file = {%s}\n}" file)))
             (index (bibliography-index-add '(:files nil :dois nil :keys nil) entry)))
        (expect (bibliography-index-holds-p index file nil) :to-be-truthy)
        (expect (member (downcase name) (plist-get index :keys)) :to-be-truthy)
        (when has-doi
          (expect (bibliography-index-holds-p
                   index "/tmp/papers/other.pdf"
                   (format "@misc{x, doi = {%s}}" (upcase doi)))
                  :to-be-truthy))))))

(describe "append-bibliography-entries"
  (defun import-tests--append (contents entries)
    "Append ENTRIES to a temp bib holding CONTENTS; return the bib's text."
    (let* ((dir (file-truename (make-temp-file "papers-bib" t)))
           (bib (expand-file-name "references.bib" dir)))
      (unwind-protect
          (import-tests--confined dir
            (write-region contents nil bib nil 'silent)
            (append-bibliography-entries entries bib)
            (when-let* ((buffer (get-file-buffer bib))) (kill-buffer buffer))
            (with-temp-buffer (insert-file-contents bib) (buffer-string)))
        (delete-directory dir t))))

  (it "appends after the last line, starting a line first when needed"
    (expect (import-tests--append "@misc{a,\n}" '("@misc{b,\n}" "@misc{c,\n}"))
            :to-equal "@misc{a,\n}\n\n@misc{b,\n}\n\n@misc{c,\n}\n"))

  (it "adds no blank line of its own after a final newline"
    (expect (import-tests--append "@misc{a,\n}\n" '("@misc{b,\n}"))
            :to-equal "@misc{a,\n}\n\n@misc{b,\n}\n"))

  (it "appends one entry through append-bibliography-entry"
    (let* ((dir (file-truename (make-temp-file "papers-bib" t)))
           (bib (expand-file-name "references.bib" dir)))
      (unwind-protect
          (import-tests--confined dir
            (write-region "" nil bib nil 'silent)
            (append-bibliography-entry "@misc{b,\n}" bib)
            (when-let* ((buffer (get-file-buffer bib))) (kill-buffer buffer))
            (expect (with-temp-buffer (insert-file-contents bib) (buffer-string))
                    :to-equal "\n@misc{b,\n}\n"))
        (delete-directory dir t)))))

(describe "confirm-bibliography-entry"
  (it "shows the entry, asks about the file and cleans up"
    (let (prompt shown point)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _)
                   (with-current-buffer buffer
                     (setq shown (buffer-string) point (point)))))
                ((symbol-function 'yes-or-no-p) (lambda (p) (setq prompt p) t)))
        (expect (confirm-bibliography-entry "@misc{k}" "/tmp/papers/a.pdf") :to-be t)
        (expect shown :to-equal ";; proposed entry for a.pdf\n\n@misc{k}\n")
        (expect point :to-equal 1)
        (expect prompt :to-equal "Entry describes a.pdf? ")
        (expect (get-buffer "*paper entry*") :to-be nil))))

  (it "replaces what a read-only leftover buffer holds"
    (let (shown)
      (with-current-buffer (get-buffer-create "*paper entry*")
        (insert "stale")
        (setq buffer-read-only t))
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _)
                   (setq shown (with-current-buffer buffer (buffer-string)))))
                ((symbol-function 'yes-or-no-p) (lambda (_) t)))
        (confirm-bibliography-entry "@misc{k}" "/tmp/papers/a.pdf"))
      (expect shown :to-equal ";; proposed entry for a.pdf\n\n@misc{k}\n")))

  (it "answers nil when the entry is declined"
    (cl-letf (((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'yes-or-no-p) (lambda (_) nil)))
      (expect (confirm-bibliography-entry "@misc{k}" "/tmp/papers/a.pdf") :to-be nil))))

(defun import-tests--import (file &rest answers)
  "Run `import-paper' on FILE with stubs answering from the plist ANSWERS.
Return a plist of what the stubs saw, :error holding a signaled error."
  (let (seen)
    (cl-letf (((symbol-function 'bibliography-index)
               (lambda (&rest _) (plist-get answers :index)))
              ((symbol-function 'paper-text) (lambda (_) "text"))
              ((symbol-function 'paper-identifier)
               (lambda (_) (plist-get answers :identifier)))
              ((symbol-function 'bibtex-entry-for-identifier)
               (lambda (id) (setq seen (plist-put seen :fetched id)) (plist-get answers :entry)))
              ((symbol-function 'confirm-bibliography-entry)
               (lambda (entry f) (setq seen (plist-put seen :confirmed (list entry f)))
                 (plist-get answers :yes)))
              ((symbol-function 'append-bibliography-entry)
               (lambda (entry) (setq seen (plist-put seen :appended entry))))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq seen (plist-put seen :message (apply #'format fmt args))))))
      (condition-case err
          (import-paper file)
        (user-error (setq seen (plist-put seen :error (cadr err))))))
    seen))

(describe "import-paper"
  (let ((index '(:files ("/tmp/papers/held.pdf") :dois ("10.5/held") :keys ("hoare_1978")))
        (entry "@article{X, author = {Hoare, C. A. R.}, year = {1978}, doi = {10.5/csp}\n}"))
    (it "appends the confirmed entry, keyed and filed"
      (let ((seen (import-tests--import "/tmp/papers/csp.pdf" :index index
                                        :identifier '(doi . "10.5/csp") :entry entry :yes t)))
        (expect (plist-get seen :fetched) :to-equal '(doi . "10.5/csp"))
        (expect (plist-get seen :confirmed) :to-equal (list entry "/tmp/papers/csp.pdf"))
        (expect (plist-get seen :appended) :to-match "\\`@article{hoare_1978a,")
        (expect (plist-get seen :appended) :to-match "file = {/tmp/papers/csp\\.pdf}")
        (expect (plist-get seen :message) :to-equal "Added 10.5/csp")))

    (it "writes nothing when the entry is declined"
      (let ((seen (import-tests--import "/tmp/papers/csp.pdf" :index index
                                        :identifier '(doi . "10.5/csp") :entry entry :yes nil)))
        (expect (plist-get seen :appended) :to-be nil)
        (expect (plist-get seen :message) :to-equal "Skipped csp.pdf")))

    (it "refuses a file the bibliography already holds"
      (let ((seen (import-tests--import "/tmp/papers/held.pdf" :index index
                                        :identifier '(doi . "10.5/csp") :entry entry)))
        (expect (plist-get seen :error) :to-equal "held.pdf already has an entry")
        (expect (plist-get seen :fetched) :to-be nil)))

    (it "refuses a paper that prints no identifier"
      (expect (plist-get (import-tests--import "/tmp/papers/csp.pdf" :index index) :error)
              :to-equal "No DOI or arXiv id in csp.pdf"))

    (it "refuses an identifier that does not resolve"
      (expect (plist-get (import-tests--import "/tmp/papers/csp.pdf" :index index
                                               :identifier '(doi . "10.5/csp"))
                         :error)
              :to-equal "10.5/csp did not resolve"))

    (it "refuses an entry whose DOI the bibliography already holds"
      (let ((seen (import-tests--import
                   "/tmp/papers/csp.pdf" :index index :identifier '(doi . "10.5/held")
                   :entry "@misc{X, doi = {10.5/HELD}}" :yes t)))
        (expect (plist-get seen :error)
                :to-equal "csp.pdf resolves to 10.5/held, which the bibliography already holds")
        (expect (plist-get seen :confirmed) :to-be nil)))))

(describe "import-papers-in-folder"
  (it "imports, declines, skips and reports each PDF once"
    (let* ((dir (file-truename (make-temp-file "papers" t)))
           (appended nil) (asked nil) (reported nil))
      (unwind-protect
          (import-tests--confined dir
            (dolist (name '("held.pdf" "new.pdf" "zdup.pdf" "declined.pdf" "noid.pdf" "notes.txt"))
              (write-region "" nil (expand-file-name name dir) nil 'silent))
            (cl-letf (((symbol-function 'bibliography-index)
                       (lambda (&rest _)
                         (list :files (list (expand-file-name "held.pdf" dir))
                               :dois nil :keys '("hoare_1978"))))
                      ((symbol-function 'paper-text) #'file-name-base)
                      ((symbol-function 'paper-identifier)
                       (lambda (text) (unless (equal text "noid") (cons 'doi text))))
                      ((symbol-function 'bibtex-entry-for-identifier)
                       (lambda (id)
                         (format "@misc{X, author = {Hoare, C.}, year = {1978}, doi = {10.5/%s}\n}"
                                 (if (equal (cdr id) "zdup") "new" (cdr id)))))
                      ((symbol-function 'confirm-bibliography-entry)
                       (lambda (_entry pdf)
                         (push (file-name-nondirectory pdf) asked)
                         (not (string-match-p "declined" pdf))))
                      ((symbol-function 'append-bibliography-entry)
                       (lambda (entry) (push entry appended)))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args) (setq reported (apply #'format fmt args)))))
              (import-papers-in-folder dir)))
        (delete-directory dir t))
      (expect (sort asked #'string<) :to-equal '("declined.pdf" "new.pdf"))
      (expect (length appended) :to-equal 1)
      (expect (car appended) :to-match "\\`@misc{hoare_1978a,")
      (expect reported :to-equal
              "Imported 1, declined 1, already held 1, no identifier 1, of 4"))))

;;; import-tests.el ends here

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

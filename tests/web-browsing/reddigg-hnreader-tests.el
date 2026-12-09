;;; tests/web-browsing/reddigg-hnreader-tests.el --- web-browsing/autoload/reddigg-hnreader.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)
(require 'org)

(load-module-file "modules/web-browsing/autoload/reddigg-hnreader.el")

(defun reddigg-hnreader-tests-copy (fn text &optional point)
  "Call FN in a buffer holding TEXT with point at POINT (default end).
Return (RESULT KILLED MESSAGE)."
  (with-temp-buffer
    (insert text)
    (goto-char (or point (point-max)))
    (let (kill-ring kill-ring-yank-pointer msg)
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest args) (setq msg (apply #'format-message args)))))
        (list (funcall fn) (car kill-ring) msg)))))

(defun reddigg-hnreader-tests-comments-page (url permalink)
  "Head of a reddigg comments buffer for post URL with PERMALINK."
  (concat "#+startup: overview indent\n"
          "#+title: comments for 'a post'\n"
          url "\n"
          "author: someone\n"
          (format "[[elisp:(reddigg--view-comments \"%s\" t)][refresh]]\n" permalink)
          "post body\n"))

(defconst reddigg-hnreader-tests-word-gen
  (gen/not-empty gen/string-alphanumeric)
  "A non-empty path segment.")

(describe "reddigg-copy-current-sub-url"
  (it "kills the comments url of a link post without its link's closing quote"
    (expect (reddigg-hnreader-tests-copy
             #'reddigg-copy-current-sub-url
             (reddigg-hnreader-tests-comments-page
              "https://github.com/foo/bar" "/r/emacs/comments/abc/title/"))
            :to-equal '("https://old.reddit.com/r/emacs/comments/abc/title/"
                        "https://old.reddit.com/r/emacs/comments/abc/title/"
                        "https://old.reddit.com/r/emacs/comments/abc/title/")))

  (it "drops the quote from the smallest relative link"
    (expect (car (reddigg-hnreader-tests-copy #'reddigg-copy-current-sub-url
                                              "/r/a/comments/\""))
            :to-equal "https://old.reddit.com/r/a/comments/"))

  (it "copies a url holding a percent sign"
    (expect (reddigg-hnreader-tests-copy #'reddigg-copy-current-sub-url
                                         "https://reddit.com/%")
            :to-equal '("https://reddit.com/%" "https://reddit.com/%"
                        "https://reddit.com/%")))

  (it "searches from the top wherever point is"
    (expect (car (reddigg-hnreader-tests-copy
                  #'reddigg-copy-current-sub-url
                  "https://reddit.com/r/a\nb\nc\n"))
            :to-equal "https://reddit.com/r/a"))

  (it "looks at the first seven lines only"
    (expect (car (reddigg-hnreader-tests-copy
                  #'reddigg-copy-current-sub-url
                  (concat (make-string 6 ?\n) "https://reddit.com/r/a\n")))
            :to-equal "https://reddit.com/r/a")
    (expect (car (reddigg-hnreader-tests-copy
                  #'reddigg-copy-current-sub-url
                  (concat (make-string 7 ?\n) "https://reddit.com/r/a\n")))
            :to-be nil))

  (it "copies the old.reddit comments url of any link post"
    (tc/checking "permalink" (:num-tests 50 :max-size 10)
        [sub reddigg-hnreader-tests-word-gen
         id reddigg-hnreader-tests-word-gen
         slug reddigg-hnreader-tests-word-gen
         host reddigg-hnreader-tests-word-gen]
      (let ((permalink (format "/r/%s/comments/%s/%s/" sub id slug)))
        (expect (car (reddigg-hnreader-tests-copy
                      #'reddigg-copy-current-sub-url
                      (reddigg-hnreader-tests-comments-page
                       (format "https://%s.example/x" host) permalink)))
                :to-equal (concat "https://old.reddit.com" permalink)))))

  (it "kills the absolute reddit url found near the top of the buffer"
    (with-temp-buffer
      (insert "#+TITLE: r/emacs\n"
              "some intro\n"
              "https://reddit.com/r/emacs/comments/abc/cool_post/\n"
              "body text\n")
      (let (kill-ring kill-ring-yank-pointer)
        (expect (reddigg-copy-current-sub-url)
                :to-equal "https://reddit.com/r/emacs/comments/abc/cool_post/")
        (expect (car kill-ring)
                :to-equal "https://reddit.com/r/emacs/comments/abc/cool_post/"))))

  (it "returns nil when the top of the buffer has no reddit url"
    (with-temp-buffer
      (insert "nothing to see\nhere\n")
      (let (kill-ring kill-ring-yank-pointer)
        (expect (reddigg-copy-current-sub-url) :to-be nil)))))

(describe "reddigg-browse-current-sub-url"
  (it "browses the url it copies"
    (let (browsed)
      (cl-letf (((symbol-function 'reddigg-copy-current-sub-url) (lambda () "https://r.example"))
                ((symbol-function 'browse-url) (lambda (u) (setq browsed u))))
        (reddigg-browse-current-sub-url))
      (expect browsed :to-equal "https://r.example"))))

(defconst reddigg-hnreader-tests-url-gen
  (gen/fmap (lambda (parts) (apply #'concat "https://news.ycombinator.com/" parts))
            (gen/list (gen/elements '("item" "?id=" "42" "%" "%20" "&" "/" "a-b" "."))))
  "HN urls, percent signs included.")

(defun reddigg-hnreader-tests-hn-page (url)
  "Tail of an hnreader comments buffer reloading URL."
  (concat "* HN comments\nsome thread\n"
          "[[elisp:(hnreader-comment \"https://news.ycombinator.com/item?id=1\")][parent]]\n"
          (format "* [[elisp:(hnreader-comment \"%s\")][Reload]]" url)))

(describe "hnreader-copy-hn-story-url"
  (it "copies and echoes the url of the last line's link from anywhere"
    (expect (reddigg-hnreader-tests-copy
             #'hnreader-copy-hn-story-url
             (reddigg-hnreader-tests-hn-page "https://news.ycombinator.com/item?id=7")
             1)
            :to-equal (make-list 3 "https://news.ycombinator.com/item?id=7")))

  (it "copies a url holding a percent sign"
    (expect (car (reddigg-hnreader-tests-copy
                  #'hnreader-copy-hn-story-url
                  "[[elisp:(hnreader-comment \"%\")]"))
            :to-equal "%"))

  (it "ignores links above the last line"
    (expect (car (reddigg-hnreader-tests-copy
                  #'hnreader-copy-hn-story-url
                  "[[elisp:(hnreader-comment \"https://x\")][a]]\nlast line"))
            :to-be nil))

  (it "copies the url of any reload link"
    (tc/checking "hn url" (:num-tests 50 :max-size 10)
        [url reddigg-hnreader-tests-url-gen]
      (expect (seq-take (reddigg-hnreader-tests-copy
                         #'hnreader-copy-hn-story-url
                         (reddigg-hnreader-tests-hn-page url))
                        2)
              :to-equal (list url url))))

  (it "kills the story url from the trailing elisp link"
    (with-temp-buffer
      (insert "* HN comments\nsome thread\n"
              "[[elisp:(hnreader-comment \"https://news.ycombinator.com/item?id=42\")][View story in eww]]")
      (let (kill-ring kill-ring-yank-pointer)
        (expect (hnreader-copy-hn-story-url)
                :to-equal "https://news.ycombinator.com/item?id=42")
        (expect (car kill-ring)
                :to-equal "https://news.ycombinator.com/item?id=42")))))

(describe "hnreader-browse-nh-story-url"
  (it "browses the url it copies"
    (let (browsed)
      (cl-letf (((symbol-function 'hnreader-copy-hn-story-url) (lambda () "https://h.example"))
                ((symbol-function 'browse-url) (lambda (u) (setq browsed u))))
        (hnreader-browse-nh-story-url))
      (expect browsed :to-equal "https://h.example"))))

(describe "reddigg-hnreader-show-all-h"
  (it "starts at the top, turns jinx off, trusts elisp links and defers unfolding"
    (let (timer jinx)
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (&rest args) (setq timer args) nil))
                ((symbol-function 'jinx-mode) (lambda (arg) (setq jinx arg))))
        (with-temp-buffer
          (org-mode)
          (insert "* one\n** two\n")
          (reddigg-hnreader-show-all-h)
          (expect (point) :to-equal (point-min))
          (expect (local-variable-p 'org-link-elisp-confirm-function) :to-be t)
          (expect org-link-elisp-confirm-function :to-be nil)
          (expect (seq-take timer 2) :to-equal '(0.3 nil))
          (expect (nth 3 timer) :to-be (current-buffer))))
      (expect jinx :to-equal -1)))

  (it "unfolds from the first heading"
    (let (timer-fn timer-arg at)
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (_secs _rep fn arg) (setq timer-fn fn timer-arg arg) nil)))
        (let ((buf (get-buffer-create "*HNComments-heading*")))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (erase-buffer)
                  (org-mode)
                  (insert "#+title: t\nintro\n* one\n** two\n")
                  (reddigg-hnreader-show-all-h))
                (cl-letf (((symbol-function 'org-fold-show-all)
                           (lambda (&rest _) (setq at (point)))))
                  (funcall timer-fn timer-arg))
                (expect at :to-equal (with-current-buffer buf
                                       (save-excursion
                                         (goto-char (point-min))
                                         (search-forward "* one")
                                         (match-beginning 0)))))
            (kill-buffer buf))))))

  ;; the hook defers the unfolding by a timer, and the buffer can be killed
  ;; in between - reading a HN item and closing it at once does exactly that
  (it "does not error when the buffer dies before the timer runs"
    (let (timer-fn timer-arg)
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (_secs _rep fn arg) (setq timer-fn fn timer-arg arg) nil)))
        (let ((buf (get-buffer-create " *hn-hook-spec*")))
          (with-current-buffer buf
            (org-mode)
            (insert "* one\n** two\n")
            (reddigg-hnreader-show-all-h))
          (kill-buffer buf)))
      (expect timer-fn :to-be-truthy)
      (expect (funcall timer-fn timer-arg) :not :to-throw)))

  (it "unfolds a comments buffer once the timer runs"
    (let (timer-fn timer-arg)
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (_secs _rep fn arg) (setq timer-fn fn timer-arg arg) nil)))
        (let ((buf (get-buffer-create "*HNComments*")))
          (unwind-protect
              (progn
                (with-current-buffer buf
                  (erase-buffer)
                  (org-mode)
                  (insert "* one\n** two\n")
                  (org-overview)
                  (reddigg-hnreader-show-all-h))
                (funcall timer-fn timer-arg)
                (expect (with-current-buffer buf
                          (seq-some (lambda (o) (overlay-get o 'invisible))
                                    (with-current-buffer buf (overlays-in (point-min) (point-max)))))
                        :to-be nil))
            (kill-buffer buf))))))

  (it "leaves the front page folded"
    (let (timer-fn timer-arg)
      (cl-letf (((symbol-function 'run-with-timer)
                 (lambda (_secs _rep fn arg) (setq timer-fn fn timer-arg arg) nil)))
        (let ((buf (get-buffer-create "*HN*")))
          (unwind-protect
              (let (unfolded)
                (with-current-buffer buf
                  (erase-buffer)
                  (org-mode)
                  (insert "* one\n** two\n")
                  (reddigg-hnreader-show-all-h))
                (cl-letf (((symbol-function 'org-fold-show-all)
                           (lambda (&rest _) (setq unfolded t))))
                  (funcall timer-fn timer-arg))
                (expect unfolded :to-be nil))
            (kill-buffer buf)))))))

(defun reddigg-hnreader-tests--use-package (package)
  "Arguments of the `use-package' PACKAGE form in web-browsing/config.el."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "modules/web-browsing/config.el" test-config-root))
    (let (form)
      (while (and (setq form (ignore-errors (read (current-buffer))))
                  (not (and (eq (car-safe form) 'use-package)
                            (eq (cadr form) package)))))
      (expect form :to-be-truthy)
      (cddr form))))

(defun reddigg-hnreader-tests--hooks (package)
  "Hook pairs `use-package' PACKAGE declares in web-browsing/config.el."
  (let ((spec (car (use-package-body-forms
                    (reddigg-hnreader-tests--use-package package) :hook))))
    (if (consp (car spec)) spec (list spec))))

(describe "the hnreader and reddigg reading buffers"
  (it "render prose in a variable-pitch face"
    (expect (reddigg-hnreader-tests--hooks 'hnreader)
            :to-contain '(hnreader-mode . variable-pitch-mode))
    (expect (reddigg-hnreader-tests--hooks 'reddigg)
            :to-contain '(reddigg-mode . variable-pitch-mode)))

  (it "still unfold themselves on arrival"
    (expect (reddigg-hnreader-tests--hooks 'hnreader)
            :to-contain '(hnreader-mode . reddigg-hnreader-show-all-h))
    (expect (reddigg-hnreader-tests--hooks 'reddigg)
            :to-contain '(reddigg-mode . reddigg-hnreader-show-all-h))))

(describe "hnreader fetching"
  ;; a fetch inside a browser tab raises the browser over Emacs
  (it "goes direct, logged in with the session from the browser's cookies"
    (let ((config (flatten-tree
                   (use-package-body-forms
                    (reddigg-hnreader-tests--use-package 'hnreader) :config))))
      (expect (memq 'hnreader--browser-session config) :to-be-truthy)
      (expect (memq 'hnreader--fetch-via-browser config) :to-be nil))))

(describe "reddigg fetching"
  ;; reddit refuses most JSON reads in a www.reddit.com tab
  (it "goes direct, logged in with the session from the browser's cookies"
    (let ((config (flatten-tree
                   (use-package-body-forms
                    (reddigg-hnreader-tests--use-package 'reddigg) :config))))
      (expect (memq 'reddigg--browser-session config) :to-be-truthy)
      (expect (memq 'reddigg--fetch-via-browser config) :to-be nil))))

(describe "hnreader-frontpage-item-no-rank-a"
  (it "strips ranking numbers and non-breaking spaces"
    (with-temp-buffer
      (hnreader-frontpage-item-no-rank-a
       (lambda (_thing _subtext)
         (insert "* 12. A Story Title\n  50\u00A0points\n"))
       'thing 'subtext)
      (expect (buffer-string)
              :to-equal "* A Story Title\n  50 points\n"))))



(describe "hnreader-frontpage-item-no-rank-a"
  (it "drops the rank of any front page item"
    (tc/checking "rank" (:num-tests 100 :max-size 20)
        [rank gen/nat
         title (gen/fmap (lambda (s) (concat "T" s)) gen/string-ascii)]
      (with-temp-buffer
        (hnreader-frontpage-item-no-rank-a
         (lambda (_thing _subtext) (insert (format "* %d. %s\n" rank title)))
         'thing 'subtext)
        (expect (buffer-string) :to-equal (format "* %s\n" title))))))

(defun reddigg-hnreader-tests-goto-parent (line)
  "Run `hnreader-goto-parent' from LINE of a comments buffer.
Return the parent url it opens, or the message it shows."
  (with-temp-buffer
    (insert "* story\n"
            "[[elisp:(hnreader-comment \"https://h/up\")][parent]]\n"
            "a\nb\nc\nd\n"
            "[[elisp:(hnreader-comment \"https://h/down\")][parent]]\n"
            "e\n")
    (goto-char (point-min))
    (forward-line (1- line))
    (let (result)
      (cl-letf (((symbol-function 'org-open-at-point)
                 (lambda (&rest _)
                   (setq result (and (looking-at "\\[\\[elisp:(hnreader-comment \"\\([^\"]+\\)\")")
                                     (match-string 1)))))
                ((symbol-function 'message)
                 (lambda (&rest args) (setq result (apply #'format args)))))
        (hnreader-goto-parent))
      result)))

(describe "hnreader-goto-parent"
  (it "follows the next parent link near the top of the buffer"
    (expect (reddigg-hnreader-tests-goto-parent 4) :to-equal "https://h/down"))

  (it "follows the previous parent link further down"
    (expect (reddigg-hnreader-tests-goto-parent 5) :to-equal "https://h/up"))

  (it "says so when there is no parent link"
    (with-temp-buffer
      (insert "no links\n")
      (let (msg)
        (cl-letf (((symbol-function 'message)
                   (lambda (&rest args) (setq msg (apply #'format args)))))
          (hnreader-goto-parent))
        (expect msg :to-equal "Parent link not found")))))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

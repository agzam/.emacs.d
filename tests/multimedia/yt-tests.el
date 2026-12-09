;;; tests/multimedia/yt-tests.el --- multimedia/autoload/yt.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(load-module-file "modules/multimedia/autoload/yt.el")

(defun yt-tests--last-shell-word (command)
  "The last word sh makes of COMMAND."
  (with-temp-buffer
    (call-process "sh" nil t nil "-c"
                  (concat "f() { for a; do :; done; printf %s \"$a\"; }; f "
                          command))
    (buffer-string)))

(describe "yt-dlp-command"
  (it "names the gnome keyring and impersonates a browser on Linux"
    ;; yt-dlp's keyring auto-detection knows only GNOME/KDE sessions;
    ;; under other DEs it falls back to plaintext and decrypts zero
    ;; Brave cookies, so every authenticated extractor breaks.  And
    ;; without impersonation, Reddit's edge rejects the system python's
    ;; TLS fingerprint no matter which request handler carries it.
    (let ((system-type 'gnu/linux))
      (expect (yt-dlp-command "https://youtu.be/xyz")
              :to-equal
              (concat "yt-dlp --verbose --restrict-filenames"
                      " --cookies-from-browser brave+gnomekeyring"
                      " --impersonate chrome"
                      " 'https://youtu.be/xyz'"))))

  (it "keeps the pre-keyring command byte-identical on macOS"
    ;; macOS reads the key from the Keychain and its yt-dlp lacks the
    ;; curl_cffi extra: an --impersonate flag there would hard-error
    (let ((system-type 'darwin))
      (expect (yt-dlp-command "https://youtu.be/xyz")
              :to-equal
              (concat "yt-dlp --verbose --restrict-filenames"
                      " --cookies-from-browser brave"
                      " 'https://youtu.be/xyz'"))))

  (it "hands the shell a URL holding a single quote as one word"
    (expect (yt-tests--last-shell-word (yt-dlp-command "'")) :to-equal "'"))

  (it "hands the shell any printable URL unchanged"
    (tc/checking "url survives the shell" (:num-tests 50 :max-size 20)
        [url (gen/not-empty gen/string-ascii)
         linux gen/boolean]
      (let ((system-type (if linux 'gnu/linux 'darwin)))
        (expect (yt-tests--last-shell-word (yt-dlp-command url))
                :to-equal url)))))

(defmacro yt-tests--with-download (dir output &rest body)
  "Run BODY with the yt-dlp buffer in DIR holding OUTPUT; `sentinel' is bound.
Point in that buffer sits at its start, where the sentinel must not search."
  (declare (indent 2))
  `(let ((pbuf (get-buffer-create "*yt-dlp*"))
         sentinel)
     (unwind-protect
         (progn
           (with-current-buffer pbuf
             (setq default-directory (file-name-as-directory ,dir))
             (erase-buffer)
             (insert ,output)
             (goto-char (point-min)))
           (spy-on 'async-shell-command)
           (spy-on 'get-buffer-process :and-return-value 'yt-dlp-process)
           (spy-on 'set-process-sentinel
                   :and-call-fake (lambda (_ fn) (setq sentinel fn)))
           ,@body)
       ;; the kill query would take the spy's symbol for a process: native
       ;; code calls the spy once any cl-letf gave get-buffer-process a trampoline
       (let ((kill-buffer-query-functions nil))
         (kill-buffer pbuf)))))

(describe "yt-extract-video-y-entonces"
  :var (dir)
  (before-each
    (setq dir (file-truename (make-temp-file "yt-tests" t)))
    (dolist (name '("AClip.mkv" "Clip-x.mkv" "Clip.mkv" "Other.webm"))
      (write-region "" nil (expand-file-name name dir) nil 'silent)))
  (after-each (delete-directory dir t))

  (it "shells out with the platform-aware command from ~/Downloads"
    (let (cwd)
      (spy-on 'async-shell-command
              :and-call-fake (lambda (&rest _) (setq cwd default-directory)))
      (spy-on 'get-buffer-process)
      (spy-on 'set-process-sentinel)
      (yt-extract-video-y-entonces "https://youtu.be/xyz")
      (expect 'async-shell-command :to-have-been-called-with
              (yt-dlp-command "https://youtu.be/xyz") "*yt-dlp*")
      (expect cwd :to-equal "~/Downloads/")
      (expect 'set-process-sentinel :to-have-been-called)))

  (it "hands the file named on the last download line to the callback"
    (yt-tests--with-download dir
        (concat "[download] Other.webm has already been downloaded\n"
                "[Merger] Merging formats into \"Clip.mkv\"\n"
                "Deleting original file Clip.f137.mp4 (pass -k to keep)\n")
      (let ((yt-extracted-vids nil) got)
        (yt-extract-video-y-entonces "https://youtu.be/c" (lambda (f) (setq got f)))
        (funcall sentinel 'yt-dlp-process "finished\n")
        (expect got :to-equal (expand-file-name "Clip.mkv" dir))
        (expect yt-extracted-vids
                :to-equal (list "https://youtu.be/c" (expand-file-name "Clip.mkv" dir))))))

  (it "records the file without a callback"
    (yt-tests--with-download dir "[download] Clip.mkv has already been downloaded\n"
      (let ((yt-extracted-vids nil))
        (yt-extract-video-y-entonces "https://youtu.be/c")
        (funcall sentinel 'yt-dlp-process "finished\n")
        (expect yt-extracted-vids
                :to-equal (list "https://youtu.be/c" (expand-file-name "Clip.mkv" dir))))))

  (it "calls nothing back when the output names no file"
    (yt-tests--with-download dir "ERROR: Unsupported URL\n"
      (let ((yt-extracted-vids nil) got)
        (yt-extract-video-y-entonces "https://youtu.be/c" (lambda (f) (setq got f)))
        (funcall sentinel 'yt-dlp-process "finished\n")
        (expect got :to-be nil)
        (expect yt-extracted-vids :to-be nil))))

  (it "only reports progress on other events"
    (spy-on 'message)
    (yt-tests--with-download dir "[download] Clip.mkv has already been downloaded\n"
      (let ((yt-extracted-vids nil) got)
        (yt-extract-video-y-entonces "https://youtu.be/c" (lambda (f) (setq got f)))
        (funcall sentinel 'yt-dlp-process "exited abnormally with code 1\n")
        (expect got :to-be nil)
        (expect 'message :to-have-been-called-with "downloading %s" "https://youtu.be/c")))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

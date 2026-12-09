;;; tests/multimedia/subed-tests.el --- multimedia/autoload/subed.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'test-check)

(load-module-file "modules/multimedia/autoload/mpv.el")
(load-module-file "modules/multimedia/autoload/subed.el")

(defvar subed-tests--srt
  "1\n00:00:01,000 --> 00:00:02,000\nHello world\n\n2\n00:00:03,000 --> 00:00:04,000\nSecond line\n\n")

(defvar subed-tests--vtt
  "WEBVTT\nKind: captions\nLanguage: en\n\n00:00:01.000 --> 00:00:02.000\nHola mundo\n\n00:00:03.000 --> 00:00:04.000\nSegunda linea\n\n")

(defun subed-tests--metadata-overlays ()
  (seq-filter (lambda (ov) (overlay-get ov 'subtitle-metadata))
              (overlays-in (point-min) (point-max))))

(defconst subed-tests--entries-gen
  (gen/not-empty
   (gen/list (gen/vector (gen/not-empty gen/string-alphanumeric) 1 3)))
  "Subtitle entries, each a vector of 1-3 non-empty text lines.")

(defun subed-tests--subtitles (entries format)
  "Subtitle file text holding ENTRIES in FORMAT: srt, vtt or vtt-ids."
  (concat
   (unless (eq format 'srt) "WEBVTT\nKind: captions\nLanguage: en\n\n")
   (mapconcat
    (lambda (pair)
      (pcase-let ((`(,n . ,lines) pair))
        (concat (unless (eq format 'vtt) (format "%d\n" n))
                (if (eq format 'srt)
                    (format "00:00:%02d,000 --> 00:00:%02d,500\n" n n)
                  (format "00:00:%02d.000 --> 00:00:%02d.500 align:start\n" n n))
                (string-join (append lines nil) "\n")
                "\n\n")))
    (seq-map-indexed (lambda (lines i) (cons (1+ i) lines)) entries)
    "")))

(defun subed-tests--visible-text ()
  "The buffer text that redisplay would show."
  (apply #'string
         (seq-remove #'null
                     (mapcar (lambda (pos) (unless (invisible-p pos) (char-after pos)))
                             (number-sequence (point-min) (1- (point-max)))))))

(defun subed-tests--plain-text (text)
  "What `subed-view-plain-text' shows for subtitle TEXT."
  (let (shown)
    (cl-letf (((symbol-function 'switch-to-buffer-other-window)
               (lambda (buf) (setq shown buf))))
      (with-temp-buffer
        (insert text)
        (subed-view-plain-text)))
    (with-current-buffer shown
      (list (buffer-string) (point)))))

(defun subed-tests--here ()
  "Point's line, and whether point sits on hidden text."
  (list (buffer-substring-no-properties
         (line-beginning-position) (line-end-position))
        (and (invisible-p (point)) t)))

(describe "subed-toggle-srt-metadata"
  (before-all (require 'subed-srt))
  (it "hides SRT metadata behind invisible overlays and toggles back"
    (with-temp-buffer
      (insert subed-tests--srt)
      (subed-toggle-srt-metadata)
      (let ((ovs (subed-tests--metadata-overlays)))
        ;; 2 per entry: the id+timestamp block and the trailing newline
        (expect (length ovs) :to-equal 4)
        (expect (seq-every-p (lambda (ov) (overlay-get ov 'invisible)) ovs)
                :to-be-truthy))
      (expect subed--subtitle-metadata-hidden :to-be-truthy)
      (subed-toggle-srt-metadata)
      (expect (subed-tests--metadata-overlays) :to-equal nil)
      (expect subed--subtitle-metadata-hidden :to-be nil)))

  (it "skips the WEBVTT header and covers id-less VTT entries"
    (with-temp-buffer
      (insert subed-tests--vtt)
      (subed-toggle-srt-metadata)
      (let ((ovs (subed-tests--metadata-overlays)))
        (expect (length ovs) :to-equal 4)
        ;; header must not be hidden
        (expect (seq-every-p (lambda (ov) (> (overlay-start ov) (length "WEBVTT")))
                             ovs)
                :to-be-truthy))))

  (it "hides all but the text and one newline of every entry"
    (spy-on 'redraw-display)
    (tc/checking "visible text" (:num-tests 60 :max-size 10)
        [entries subed-tests--entries-gen
         format (gen/elements '(srt vtt vtt-ids))]
      (with-temp-buffer
        (insert (subed-tests--subtitles entries format))
        (subed-toggle-srt-metadata)
        (expect (subed-tests--visible-text)
                :to-equal
                (concat (unless (eq format 'srt) "WEBVTT\nKind: captions\nLanguage: en\n\n")
                        (mapconcat (lambda (lines) (concat (string-join (append lines nil) "\n") "\n"))
                                   entries ""))))))

  (it "redraws so the hidden metadata leaves the screen"
    (spy-on 'redraw-display)
    (with-temp-buffer
      (insert subed-tests--srt)
      (subed-toggle-srt-metadata)
      (expect 'redraw-display :to-have-been-called)))

  ;; ]] and [[ run subed's own motions, so hidden metadata must not strand
  ;; point on an invisible line
  (it "leaves subed's subtitle motions landing on visible text"
    (with-temp-buffer
      (insert subed-tests--srt)
      (let ((subed-auto-play-media nil) subed-mode-hook)
        (subed-srt-mode))
      (subed-toggle-srt-metadata)
      (goto-char (point-min))
      (subed-jump-to-subtitle-text)
      (expect (subed-tests--here) :to-equal '("Hello world" nil))
      (expect (subed-forward-subtitle-text) :to-be-truthy)
      (expect (subed-tests--here) :to-equal '("Second line" nil))
      (expect (subed-backward-subtitle-text) :to-be-truthy)
      (expect (subed-tests--here) :to-equal '("Hello world" nil)))))

(describe "subed-view-plain-text"
  :var (shown)

  (before-each (setq shown nil))
  (after-each (when (get-buffer "*Subtitle Text Only*")
                (kill-buffer "*Subtitle Text Only*")))

  (it "extracts only the subtitle text from SRT"
    (cl-letf (((symbol-function 'switch-to-buffer-other-window)
               (lambda (buf) (setq shown buf))))
      (with-temp-buffer
        (insert subed-tests--srt)
        (subed-view-plain-text)))
    (expect (buffer-name shown) :to-equal "*Subtitle Text Only*")
    (expect (with-current-buffer shown (buffer-string))
            :to-equal "Hello world\nSecond line"))

  (it "extracts only the subtitle text from VTT"
    (cl-letf (((symbol-function 'switch-to-buffer-other-window)
               (lambda (buf) (setq shown buf))))
      (with-temp-buffer
        (insert subed-tests--vtt)
        (subed-view-plain-text)))
    (expect (with-current-buffer shown (buffer-string))
            :to-equal "Hola mundo\nSegunda linea"))

  (it "shows the text of every entry, one entry per line, from the top"
    (tc/checking "plain text" (:num-tests 60 :max-size 10)
        [entries subed-tests--entries-gen
         format (gen/elements '(srt vtt vtt-ids))]
      (expect (subed-tests--plain-text (subed-tests--subtitles entries format))
              :to-equal
              (list (mapconcat (lambda (lines) (string-join (append lines nil) "\n"))
                               entries "\n")
                    1))))

  (it "separates a one-character first entry from the next"
    (expect (car (subed-tests--plain-text (subed-tests--subtitles '(["a"] ["b"]) 'srt)))
            :to-equal "a\nb"))

  (it "keeps at most one blank line where entries have no text"
    (expect (subed-tests--plain-text
             (concat "1\n00:00:01,000 --> 00:00:02,000\na\n\n"
                     "2\n00:00:03,000 --> 00:00:04,000\n\n\n"
                     "3\n00:00:05,000 --> 00:00:06,000\n\n\n"
                     "4\n00:00:07,000 --> 00:00:08,000\nb\n\n"))
            :to-equal '("a\n\nb" 1)))

  (it "replaces what an earlier call showed"
    (subed-tests--plain-text subed-tests--vtt)
    (expect (car (subed-tests--plain-text subed-tests--srt))
            :to-equal "Hello world\nSecond line")))

(defmacro subed-tests--with-player (file-name existing guess &rest body)
  "Run BODY with the player stubbed: the buffer visits FILE-NAME, EXISTING
files exist, subed guesses GUESS.  Every call lands in `calls'."
  (declare (indent 3))
  `(cl-letf (((symbol-function 'subed-mpv-play-from-file)
              (lambda (f) (push (list 'play f) calls)))
             ((symbol-function 'call-interactively)
              (lambda (cmd &rest _) (push (list 'prompt cmd) calls)))
             ((symbol-function 'subed-mpv-unpause)
              (lambda () (push '(unpause) calls)))
             ((symbol-function 'subed-guess-media-file)
              (lambda (&rest _) ,guess))
             ((symbol-function 'buffer-file-name)
              (lambda (&optional _) ,file-name))
             ((symbol-function 'file-exists-p)
              (lambda (f) (member f ,existing))))
     ,@body))

(describe "subed-mpv-play-media"
  :var (calls)

  (before-each (setq calls nil))

  (it "plays an explicit file as given"
    (subed-tests--with-player "/tmp/talk.srt" '("/tmp/talk.mp3") "/tmp/talk.mkv"
      (subed-mpv-play-media "/tmp/other.mp4"))
    (expect (reverse calls)
            :to-equal '((play "/tmp/other.mp4") (unpause))))

  (it "prefers the sibling mp3 of an srt over the video"
    (subed-tests--with-player "/tmp/talk.srt" '("/tmp/talk.mp3") "/tmp/talk.mkv"
      (subed-mpv-play-media))
    (expect (reverse calls)
            :to-equal '((play "/tmp/talk.mp3") (unpause))))

  (it "plays the media subed guesses when no mp3 sits next to the file"
    (subed-tests--with-player "/tmp/talk.vtt" '("/tmp/talk.mp3") "/tmp/talk.mkv"
      (subed-mpv-play-media))
    (expect (reverse calls)
            :to-equal '((play "/tmp/talk.mkv") (unpause))))

  (it "prompts instead of throwing when nothing is next to the file"
    (subed-tests--with-player "/tmp/talk.srt" nil nil
      (subed-mpv-play-media))
    (expect (reverse calls)
            :to-equal '((prompt subed-mpv-play-from-file) (unpause)))))

;;; One player for subed and mpv.el

(defun subed-tests--fake-player (socket)
  "A live process whose command line names SOCKET, like an mpv would."
  (make-process :name "fake-mpv" :noquery t
                :command (list "sh" "-c" "sleep 30" "sh"
                               (concat "--input-ipc-server=" socket))))

(defmacro subed-tests--with-mpv-el-player (socket received &rest body)
  "Run BODY with mpv.el attached to a fake IPC server at SOCKET.
Everything the server receives lands in RECEIVED."
  (declare (indent 2))
  `(let ((server (make-network-process
                  :name "fake-mpv-ipc" :server t :family 'local :service ,socket
                  :noquery t
                  :filter (lambda (_ s) (setq ,received (concat ,received s))))))
     (unwind-protect
         (progn (mpv-connect (subed-tests--fake-player ,socket)) ,@body)
       (ignore-errors (mpv-kill))
       (dolist (p (process-list))
         (when (string-prefix-p "fake-mpv" (process-name p))
           (delete-process p)))
       (delete-process server)
       (ignore-errors (delete-file ,socket)))))

(describe "subed-mpv-attach"
  :var (socket received plays real-socket-dir)

  (before-all (require 'subed) (require 'mpv))
  (before-each
    ;; unix socket paths cap at 104 bytes on macOS; the sandbox path plus
    ;; subed's 38-char socket name would overflow it.  subed is not loaded
    ;; when this file is, so a :var binding of its option is lexical and
    ;; never reaches subed: the default value is what subed reads.
    (setq real-socket-dir (default-value 'subed-mpv-socket-dir)
          socket (expand-file-name "mpv-el.sock" test-sandbox-dir)
          received ""
          plays nil)
    (set-default 'subed-mpv-socket-dir (make-temp-file "/tmp/subed-sk" t))
    (ignore-errors (delete-file socket)))
  (after-each
    (dolist (b (buffer-list))
      (when (string-match-p "subed-mpv-buffer" (buffer-name b))
        (kill-buffer b)))
    (delete-directory (default-value 'subed-mpv-socket-dir) t)
    (set-default 'subed-mpv-socket-dir real-socket-dir))

  (defun subed-tests--attach (playing)
    "Attach a talk.srt buffer while mpv.el's player reports PLAYING; return the buffer."
    (let ((buf (generate-new-buffer "talk.srt")))
      (with-current-buffer buf
        (setq buffer-file-name "/tmp/talk.srt")
        (cl-letf (((symbol-function 'mpv-get-property)
                   (lambda (prop) (pcase prop ("path" playing) ("pause" :json-false))))
                  ((symbol-function 'mpv-play)
                   (lambda (f) (push f plays))))
          (subed-mpv-attach "/tmp/talk.mkv")))
      buf))

  (it "joins mpv.el's player through a link at subed's own socket path"
    (subed-tests--with-mpv-el-player socket received
      (let ((buf (subed-tests--attach "/tmp/talk.mkv")))
        (unwind-protect
            (with-current-buffer buf
              (expect (file-symlink-p (subed-mpv--socket t)) :to-equal socket)
              (expect (subed-mpv--client-connected-p) :to-be-truthy)
              (expect subed-mpv--server-proc :to-be nil)
              (expect subed-mpv-media-file :to-equal "/tmp/talk.mkv")
              (expect subed-mpv-is-playing :to-be t)
              (expect plays :to-be nil)
              (accept-process-output-until
               (lambda () (and (string-match-p "\"sub-add\"" received)
                               (string-match-p "\"observe_property\"" received))))
              (expect received :to-match "\"sub-add\",\"/tmp/talk.srt\",\"select\"")
              (expect received :to-match "\"observe_property\",1,\"time-pos\"")
              ;; subed's cleanup drops the link and its client, never mpv.el's side
              (subed-mpv-kill)
              (expect (file-exists-p (subed-mpv--socket t)) :to-be nil)
              (expect (file-exists-p socket) :to-be-truthy)
              (expect (mpv-live-p) :to-be-truthy))
          (kill-buffer buf)))))

  (it "loads the file into the running player when it plays something else"
    (subed-tests--with-mpv-el-player socket received
      (let ((buf (subed-tests--attach "/tmp/other.mp4")))
        (unwind-protect
            (expect plays :to-equal '("/tmp/talk.mkv"))
          (with-current-buffer buf (subed-mpv-kill))
          (kill-buffer buf))))))

(describe "subed-mpv-attach steps"
  :var (calls)
  (before-all (require 'subed) (require 'mpv))
  (before-each (setq calls nil))

  (it "drops subed's own player first and replaces a stale link"
    (cl-letf (((symbol-function 'subed-mpv-kill) (lambda () (push '(kill) calls)))
              ((symbol-function 'subed-clear-file-duration-ms-cache)
               (lambda () (push '(clear-cache) calls)))
              ((symbol-function 'mpv-get-property)
               (lambda (prop) (pcase prop ("path" "/tmp/talk.mkv") ("pause" t))))
              ((symbol-function 'mpv-play) (lambda (f) (push (list 'play f) calls)))
              ((symbol-function 'mpv-ipc-socket) (lambda (_) "/tmp/mpv.sock"))
              ((symbol-function 'subed-mpv--socket) (lambda (&rest _) "/tmp/subed.sock"))
              ((symbol-function 'make-symbolic-link)
               (lambda (&rest args) (push (cons 'link args) calls)))
              ((symbol-function 'subed-mpv--client-connect) #'ignore)
              ((symbol-function 'subed-mpv-add-subtitles) #'ignore)
              ((symbol-function 'subed-mpv--client-send) #'ignore))
      (with-temp-buffer
        (let ((mpv--process 'player))
          (subed-mpv-attach "/tmp/talk.mkv")
          (expect subed-mpv-is-playing :to-be nil))))
    (expect (reverse calls)
            :to-equal '((kill) (clear-cache) (link "/tmp/mpv.sock" "/tmp/subed.sock" t)))))

(describe "subed-mpv-share-player-a"
  :var (calls)

  (before-all (require 'subed) (require 'mpv))
  (before-each (setq calls nil))

  (defmacro subed-tests--with-play-stubs (&rest body)
    "Run BODY with the player start, the attach and the adoption recorded in `calls'."
    `(cl-letf (((symbol-function 'subed-mpv--play)
                (lambda (f) (push (list 'start f) calls)))
               ((symbol-function 'subed-mpv-attach)
                (lambda (f) (push (list 'attach f) calls)))
               ((symbol-function 'mpv-connect)
                (lambda (proc) (push (list 'adopt proc) calls))))
       ,@body))

  (it "is around subed-mpv-play-from-file, the hook subed offers being dead"
    (expect (advice-member-p 'subed-mpv-share-player-a 'subed-mpv-play-from-file)
            :to-be-truthy))

  (it "joins mpv.el's player instead of starting a second one"
    (let ((mpv--process 'their-player))
      (cl-letf (((symbol-function 'mpv-live-p) (lambda () t)))
        (subed-tests--with-play-stubs
         (with-temp-buffer
           (setq buffer-file-name "/tmp/talk.srt")
           (subed-mpv-play-from-file "/tmp/talk.mkv")
           (setq buffer-file-name nil)))))
    (expect calls :to-equal '((attach "/tmp/talk.mkv"))))

  (it "starts subed's player and lets mpv.el adopt it when mpv.el has none"
    (cl-letf (((symbol-function 'mpv-live-p) (lambda () nil)))
      (subed-tests--with-play-stubs
       (with-temp-buffer
         (setq buffer-file-name "/tmp/talk.srt")
         (setq-local subed-mpv--server-proc 'own-player)
         (subed-mpv-play-from-file "/tmp/talk.mkv")
         (setq buffer-file-name nil))))
    (expect (reverse calls) :to-equal '((start "/tmp/talk.mkv") (adopt own-player))))

  (it "restarts the buffer's own player the subed way when mpv.el runs that one"
    (let ((mpv--process 'own-player))
      (cl-letf (((symbol-function 'mpv-live-p) (lambda () t)))
        (subed-tests--with-play-stubs
         (with-temp-buffer
           (setq buffer-file-name "/tmp/talk.srt")
           (setq-local subed-mpv--server-proc 'own-player)
           (subed-mpv-play-from-file "/tmp/talk.mkv")
           (setq buffer-file-name nil)))))
    (expect (reverse calls) :to-equal '((start "/tmp/talk.mkv") (adopt own-player)))))

(defun subed-tests--use-package-forms (keyword)
  "The KEYWORD forms of the `use-package subed' block in multimedia/config.el."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "modules/multimedia/config.el" test-config-root))
    (goto-char (point-min))
    (let (form)
      (while (and (setq form (ignore-errors (read (current-buffer))))
                  (not (and (eq (car-safe form) 'use-package)
                            (eq (cadr form) 'subed)))))
      (expect form :to-be-truthy)
      (use-package-body-forms (cddr form) keyword))))

(describe "subed bindings"
  :var* ((config (subed-tests--use-package-forms :config)))

  (it "walks subtitle to subtitle on ]] and [[ in normal state"
    (let ((pairs (mapcan #'map-form-key-pairs
                         (map-form-groups config 'subed-mode-map))))
      (expect (cdr (assoc "]]" pairs))
              :to-equal '(function subed-forward-subtitle-text))
      (expect (cdr (assoc "[[" pairs))
              :to-equal '(function subed-backward-subtitle-text))))

  (it "toggles the metadata and both player syncs under the localleader t prefix"
    (expect (car (map-form-prefix-keys config 'subed-mode-map "t")) :to-be nil)
    (expect (map-form-prefix-pairs config 'subed-mode-map "t")
            :to-have-same-items-as
            '(("t" function subed-toggle-srt-metadata)
              ("s" function subed-toggle-sync-player-to-point)
              ("f" function subed-toggle-sync-point-to-player)))))

(describe "subed :init"
  (before-all (require 'doom-defaults) (require 'so-long))

  (it "keeps subtitle files out of the so-long line count"
    (let ((doom-file-lines-threshold-alist '(("." . 5)))
          (buf (get-buffer-create "subed-tests-lines-probe")))
      (eval `(progn ,@(subed-tests--use-package-forms :init)) t)
      (unwind-protect
          (with-current-buffer buf
            (insert (make-string 10 ?\n))
            (dolist (name '("/tmp/talk.srt" "/tmp/talk.en.vtt" "/tmp/talk.ass"))
              (setq buffer-file-name name)
              (expect (doom-so-long-p) :to-be nil))
            (setq buffer-file-name "/tmp/talk.txt")
            (expect (doom-so-long-p) :to-be-truthy))
        (with-current-buffer buf (setq buffer-file-name nil))
        (kill-buffer buf)))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

;;; tests/multimedia/mpv-tests.el --- multimedia/autoload/mpv.el specs -*- lexical-binding: t; -*-

(require 'test-helper
         (expand-file-name
          "helper.el"
          (locate-dominating-file (or load-file-name buffer-file-name)
                                  "helper.el")))
(require 'buttercup)
(require 'transient)
(require 'test-check)
(require 'spec-test)
(require 'json)

;; Loading registers advice against not-yet-defined mpv functions; that is
;; the boot-time behavior too (advice takes effect when mpv loads).
(load-module-file "modules/multimedia/autoload/mpv.el")

;; mpv's JSON IPC: requests mpv.el writes, events mpv sends back
(s/def :mpv/command (s/coll-of (lambda (x) (or (stringp x) (numberp x)))
                               :kind vectorp :min-count 1))
(s/def :mpv/request (s/keys :req-un [:mpv/command]))
(s/def :mpv/event '("file-loaded" "end-file" "playback-restart" "seek"))
(s/def :mpv/reason '("eof" "stop" "quit" "error" "redirect"))
(s/def :mpv/file_error stringp)
(s/def :mpv/event-message (s/keys :req-un [:mpv/event] :opt-un [:mpv/reason :mpv/file_error]))

(defun mpv-tests--as-read (message)
  "MESSAGE, a plist, in the alist shape mpv.el's `json-read' gives it."
  (json-read-from-string (json-encode message)))

(defun mpv-tests--requests (received)
  "The JSON lines in RECEIVED, parsed as plists."
  (mapcar (lambda (line) (json-parse-string line :object-type 'plist))
          (split-string received "\n" t)))

(describe "mpv.el after the transient moved to media.el"
  (it "no longer defines mpv-transient"
    ;; the playback transient is media-transient (media-tests.el); a
    ;; resurrected local prefix here would shadow it silently
    (expect (get 'mpv-transient 'transient--layout) :to-be nil)
    (expect (fboundp 'mpv-transient) :to-be nil))

  (it "keeps the mpv-side helpers the unified transient binds"
    (expect (fboundp 'mpv-mute-toggle) :to-be-truthy)
    (expect (fboundp 'mpv-fullscreen-toggle) :to-be-truthy)
    (expect (fboundp 'mpv-speed-reset) :to-be-truthy)))

(describe "mpv commands for the transient"
  (before-all (require 'mpv))
  (before-each (spy-on 'mpv-run-command :and-return-value "https://youtu.be/p"))

  (it "resets the speed to 1"
    (spy-on 'mpv-speed-set)
    (mpv-speed-reset)
    (expect 'mpv-speed-set :to-have-been-called-with 1))

  (it "cycles mute, fullscreen and uosc's interface"
    (mpv-mute-toggle)
    (mpv-fullscreen-toggle)
    (mpv-toggle-osc)
    (expect (spy-calls-all-args 'mpv-run-command)
            :to-equal '(("cycle" "mute") ("cycle" "fullscreen")
                        ("script-message-to" "uosc" "toggle-ui"))))

  (it "copies and shows the path mpv plays"
    (spy-on 'message)
    (let ((kill-ring nil))
      (mpv-get-path)
      (expect (car kill-ring) :to-equal "https://youtu.be/p"))
    (expect 'mpv-run-command :to-have-been-called-with "get_property" "path")
    (expect 'message :to-have-been-called-with "https://youtu.be/p"))

  (it "hides subtitles that show, and shows them again"
    (let ((mpv--subtitle-visible "auto"))
      (mpv-toggle-subtitles)
      (mpv-toggle-subtitles)
      (expect mpv--subtitle-visible :to-equal "yes"))
    (expect (spy-calls-all-args 'mpv-run-command)
            :to-equal '(("set" "sub-visibility" "no") ("set" "sub-visibility" "yes")))))

(describe "mpv-connected-sentinel"
  (before-all (require 'mpv))
  (before-each (spy-on 'mpv-kill))

  (it "forgets the player it drives once that player exits"
    (let ((player (make-process :name "fake-mpv-gone" :command '("true") :noquery t))
          (exits 0))
      (accept-process-output-until (lambda () (memq (process-status player) '(exit signal))))
      (let ((mpv--process player)
            (mpv-on-exit-hook (list (lambda () (cl-incf exits)))))
        (mpv-connected-sentinel player "finished\n"))
      (expect 'mpv-kill :to-have-been-called)
      (expect exits :to-equal 1)))

  (it "ignores a player it does not drive, and a live one"
    (let ((gone (make-process :name "fake-mpv-gone" :command '("true") :noquery t))
          (live (make-process :name "fake-mpv-live" :command '("sleep" "30") :noquery t)))
      (unwind-protect
          (progn
            (accept-process-output-until (lambda () (memq (process-status gone) '(exit signal))))
            (let ((mpv--process live))
              (mpv-connected-sentinel gone "finished\n")
              (mpv-connected-sentinel live "stopped\n"))
            (expect 'mpv-kill :not :to-have-been-called))
        (delete-process live)))))

(defun mpv-tests--fake-player (socket)
  "A live process whose command line names SOCKET, like an mpv would."
  (make-process :name "fake-mpv" :noquery t
                :command (list "sh" "-c" "sleep 30" "sh"
                               (concat "--input-ipc-server=" socket))))

(defmacro mpv-tests--with-ipc-server (socket received &rest body)
  "Run BODY with a local socket server at SOCKET collecting input in RECEIVED."
  (declare (indent 2))
  `(let ((server (make-network-process
                  :name "fake-mpv-ipc" :server t :family 'local :service ,socket
                  :noquery t
                  :filter (lambda (_ s) (setq ,received (concat ,received s))))))
     (unwind-protect (progn ,@body)
       (delete-process server)
       (ignore-errors (delete-file ,socket)))))

(describe "mpv-connect"
  :var (socket received exits)

  (before-all (require 'mpv))
  (before-each
    (setq socket (expand-file-name "mpv-connect.sock" test-sandbox-dir)
          received ""
          exits 0)
    (ignore-errors (delete-file socket)))
  (after-each
    (ignore-errors (mpv-kill))
    (dolist (p (process-list))
      (when (string-prefix-p "fake-mpv" (process-name p))
        (delete-process p))))

  (it "reads the ipc socket off the player's command line"
    (let ((player (mpv-tests--fake-player "/tmp/some.sock"))
          (plain (make-process :name "fake-mpv-plain" :command '("sleep" "30") :noquery t)))
      (expect (mpv-ipc-socket player) :to-equal "/tmp/some.sock")
      (expect (mpv-ipc-socket plain) :to-be nil)
      (expect (mpv-connect plain)
              :to-throw 'error '("fake-mpv-plain runs without --input-ipc-server"))))

  (it "adopts the player: its commands reach the socket, and it counts as live"
    (mpv-tests--with-ipc-server socket received
      (let ((player (mpv-tests--fake-player socket))
            (mpv-on-start-hook (list (lambda (arg) (setq exits (list 'started arg))))))
        (expect (mpv-connect player) :to-be-truthy)
        (expect mpv--process :to-be player)
        (expect (mpv-live-p) :to-be-truthy)
        (expect exits :to-equal '(started nil))
        (expect (process-name (tq-process mpv--queue)) :to-match "\\`mpv-socket")
        (mpv-pause)
        (accept-process-output-until
         (lambda () (string-match-p "\"cycle\",\"pause\"" received)))
        (expect received :to-match "\"cycle\",\"pause\"")
        (dolist (request (mpv-tests--requests received))
          (expect request :to-conform-to :mpv/request)))))

  (it "lets Emacs exit without asking about the adopted player"
    (mpv-tests--with-ipc-server socket received
      (let ((player (make-process :name "fake-mpv-asks" :noquery nil
                                  :command (list "sh" "-c" "sleep 30" "sh"
                                                 (concat "--input-ipc-server=" socket)))))
        (mpv-connect player)
        (expect (process-query-on-exit-flag player) :to-be nil))))

  (it "passes the events the player sends to mpv-on-event-hook"
    (let* (client
           events
           (server (make-network-process
                    :name "fake-mpv-ipc" :server t :family 'local :service socket
                    :noquery t :log (lambda (_server conn _msg) (setq client conn)))))
      (unwind-protect
          (let ((mpv-on-event-hook (list (lambda (event) (push event events)))))
            (mpv-connect (mpv-tests--fake-player socket))
            (accept-process-output-until (lambda () client))
            (process-send-string client "{\"event\":\"file-loaded\"}\n")
            (accept-process-output-until (lambda () events))
            (expect events :to-equal '(((event . "file-loaded")))))
        (delete-process server)
        (ignore-errors (delete-file socket)))))

  (it "leaves the socket to the starter and waits for it to appear"
    (let ((player (mpv-tests--fake-player socket))
          (mpv-start-timeout 0.2))
      ;; no server yet: nothing to connect to, and mpv.el stays detached
      (expect (mpv-connect player) :to-throw 'error)
      (expect mpv--process :to-be nil)
      (expect (process-live-p player) :to-be-truthy)))

  (it "kills the player mpv.el started itself, once"
    (mpv-tests--with-ipc-server socket received
      (let ((own (make-process :name "fake-mpv-own" :command '("sleep" "30") :noquery t))
            (player (mpv-tests--fake-player socket)))
        (setq mpv--process own)
        (mpv-connect player)
        (expect (process-live-p own) :to-be nil)
        (expect mpv--process :to-be player)
        ;; a second connect to the same player is a no-op
        (let ((queue mpv--queue))
          (expect (mpv-connect player) :to-be nil)
          (expect mpv--queue :to-be queue)))))

  (it "asks the player to quit before killing it"
    ;; mpv.el kills with SIGKILL; only a quit request lets mpv's own
    ;; scripts run their shutdown handlers (the window-frame save)
    (mpv-tests--with-ipc-server socket received
      (let ((player (mpv-tests--fake-player socket)))
        (mpv-connect player)
        (mpv-kill)
        (expect received :to-match "\"quit\"")
        (expect (process-live-p player) :to-be nil)
        (expect (mpv-live-p) :to-be nil))))

  (it "detaches when the player exits, running the exit hook"
    (mpv-tests--with-ipc-server socket received
      (let ((player (mpv-tests--fake-player socket))
            (mpv-on-exit-hook (list (lambda () (cl-incf exits)))))
        (mpv-connect player)
        (kill-process player)
        (with-timeout (2 (error "player did not exit"))
          (while mpv--process (accept-process-output nil 0.05)))
        (expect mpv--process :to-be nil)
        (expect mpv--queue :to-be nil)
        (expect exits :to-equal 1)))))

(describe "mpv-open"
  :var (calls)

  (before-each (setq calls nil))

  (it "plays an explicit path directly"
    (cl-letf (((symbol-function 'mpv-play-url)
               (lambda (url) (push (list 'play-url url) calls)))
              ((symbol-function 'transient-setup)
               (lambda (&rest args) (push (cons 'setup args) calls))))
      (let ((transient-current-command nil))
        (mpv-open "https://vid.example/1")))
    (expect (reverse calls)
            :to-equal '((setup media-transient) (play-url "https://vid.example/1"))))

  (it "resolves a url from the kill-ring"
    (cl-letf (((symbol-function 'mpv-play-url)
               (lambda (url) (push (list 'play-url url) calls)))
              ((symbol-function 'transient-setup)
               (lambda (&rest args) (push (cons 'setup args) calls))))
      (with-temp-buffer
        (let ((kill-ring '("https://youtu.be/xyz"))
              (transient-current-command nil))
          (mpv-open))))
    (expect calls :to-contain '(play-url "https://youtu.be/xyz")))

  (it "plays the file at point in dired and skips the transient"
    (cl-letf (((symbol-function 'mpv-play)
               (lambda (f) (push (list 'play f) calls)))
              ((symbol-function 'mpv-play-url)
               (lambda (url) (push (list 'play-url url) calls)))
              ((symbol-function 'transient-setup)
               (lambda (&rest args) (push (cons 'setup args) calls)))
              ((symbol-function 'dired-get-file-for-visit)
               (lambda () "/tmp/vid.mp4")))
      (with-temp-buffer
        (setq major-mode 'dired-mode)
        (let ((transient-current-command nil))
          (expect (mpv-open) :to-be nil))))
    (expect calls :to-equal '((play "/tmp/vid.mp4"))))

  (it "plays the URL at point outside org when the kill-ring holds none"
    (cl-letf (((symbol-function 'mpv-play-url)
               (lambda (url) (push (list 'play-url url) calls)))
              ((symbol-function 'transient-setup) #'ignore))
      (with-temp-buffer
        (insert "see https://youtu.be/abc here")
        (search-backward "youtu")
        (let ((kill-ring nil)
              (transient-current-command nil))
          (mpv-open))))
    (expect calls :to-equal '((play-url "https://youtu.be/abc"))))

  (it "plays a URL org reads as no link, such as verbatim text"
    (cl-letf (((symbol-function 'mpv-play-url)
               (lambda (url) (push (list 'play-url url) calls)))
              ((symbol-function 'transient-setup) #'ignore))
      (with-temp-buffer
        (delay-mode-hooks (org-mode))
        (insert "=see https://youtu.be/v here=")
        (search-backward "youtu")
        (let ((kill-ring nil)
              (transient-current-command 'media-transient))
          (mpv-open))))
    (expect calls :to-equal '((play-url "https://youtu.be/v"))))

  (it "takes an org link from its description, where no URL sits at point"
    (cl-letf (((symbol-function 'mpv-play-url)
               (lambda (url) (push (list 'play-url url) calls)))
              ((symbol-function 'transient-setup) #'ignore))
      (with-temp-buffer
        (delay-mode-hooks (org-mode))
        (insert "[[yt://www.youtube.com/watch?v=q][vid]]")
        (search-backward "vid]")
        (let ((kill-ring nil)
              (transient-current-command 'media-transient))
          (mpv-open))))
    (expect calls :to-equal '((play-url "https://www.youtube.com/watch?v=q"))))

  (it "resolves org yt: links at point"
    (cl-letf (((symbol-function 'mpv-play-url)
               (lambda (url) (push (list 'play-url url) calls)))
              ((symbol-function 'transient-setup)
               (lambda (&rest args) (push (cons 'setup args) calls))))
      (with-temp-buffer
        (delay-mode-hooks (org-mode))
        (insert "[[yt://www.youtube.com/watch?v=q][vid]]")
        (goto-char 3)
        (let ((kill-ring '("not a url"))
              (transient-current-command nil))
          (mpv-open))))
    (expect calls :to-contain
            '(play-url "https://www.youtube.com/watch?v=q"))))

(describe "mpv-play-next-without-stopping-a"
  :var (dir)
  (before-all (require 'mpv))
  (before-each
    (setq dir (make-temp-file "mpv-folder" t))
    (spy-on 'message)
    (spy-on 'mpv-start)
    (spy-on 'mpv-run-command))
  (after-each (delete-directory dir t))

  (it "starts mpv when none runs"
    (spy-on 'mpv-live-p :and-return-value nil)
    (mpv-play dir)
    (expect 'mpv-start :to-have-been-called-with dir)
    (expect 'mpv-run-command :not :to-have-been-called))

  (it "replaces the playlist with a folder"
    (spy-on 'mpv-live-p :and-return-value t)
    (mpv-play dir)
    (expect (spy-calls-all-args 'mpv-run-command)
            :to-equal `(("loadfile" ,dir "replace")))
    (expect 'mpv-start :not :to-have-been-called))

  (it "plays a file at once and keeps the rest of the playlist"
    (spy-on 'mpv-live-p :and-return-value t)
    (let ((file (expand-file-name "clip.mkv" dir)))
      (write-region "" nil file)
      (mpv-play file)
      ;; append plus playlist-next played the old playlist's next entry
      (expect (spy-calls-all-args 'mpv-run-command)
              :to-equal `(("loadfile" ,file "insert-next") ("playlist-next")))))

  (it "plays a url the same way"
    (spy-on 'mpv-live-p :and-return-value t)
    (mpv-play-url "https://youtu.be/x")
    (expect (spy-calls-all-args 'mpv-run-command)
            :to-equal '(("loadfile" "https://youtu.be/x" "insert-next")
                        ("playlist-next")))))

(describe "mpv-report-load-failure"
  :var (saved-event saved-exit)
  (before-all (require 'mpv))
  (before-each
    (setq saved-event mpv-on-event-hook
          saved-exit mpv-on-exit-hook)
    (spy-on 'message))
  (after-each
    (setq mpv-on-event-hook saved-event
          mpv-on-exit-hook saved-exit))

  (it "says why mpv could not load the url, once"
    (mpv-report-load-failure "https://youtu.be/x")
    (run-hook-with-args 'mpv-on-event-hook
                        '((event . "end-file") (reason . "error")
                          (file_error . "loading failed")))
    (run-hooks 'mpv-on-exit-hook)
    (expect 'message :to-have-been-called-with
            "mpv could not play %s: %s" "https://youtu.be/x" "loading failed")
    (expect (spy-calls-count 'message) :to-equal 1)
    (expect mpv-on-event-hook :to-equal saved-event)
    (expect mpv-on-exit-hook :to-equal saved-exit))

  (it "says so when mpv quits before playing, once"
    (mpv-report-load-failure "https://youtu.be/x")
    (run-hooks 'mpv-on-exit-hook)
    (expect 'message :to-have-been-called-with
            "mpv quit before it played %s" "https://youtu.be/x")
    (expect mpv-on-event-hook :to-equal saved-event)
    (expect mpv-on-exit-hook :to-equal saved-exit))

  (it "says error when mpv names no reason for the failure"
    (mpv-report-load-failure "https://youtu.be/x")
    (run-hook-with-args 'mpv-on-event-hook
                        (mpv-tests--as-read '(:event "end-file" :reason "error")))
    (expect 'message :to-have-been-called-with
            "mpv could not play %s: %s" "https://youtu.be/x" "error"))

  (it "reads events recorded from mpv"
    (dolist (line '("{\"event\":\"end-file\",\"reason\":\"error\",\"playlist_entry_id\":1,\"file_error\":\"loading failed\"}"
                    "{\"event\":\"file-loaded\"}"
                    "{\"event\":\"end-file\",\"reason\":\"eof\",\"playlist_entry_id\":1}"))
      (expect (json-parse-string line :object-type 'plist) :to-conform-to :mpv/event-message)))

  (it "reports the first failure before a load, else a quit before one"
    (tc/checking "one report at most" (:num-tests 60 :max-size 8)
        [events (gen/list (s/gen :mpv/event-message))
         quits gen/boolean]
      (setq mpv-on-event-hook saved-event
            mpv-on-exit-hook saved-exit)
      (spy-calls-reset 'message)
      (mpv-report-load-failure "u")
      (dolist (event events)
        (run-hook-with-args 'mpv-on-event-hook (mpv-tests--as-read event)))
      (when quits (run-hooks 'mpv-on-exit-hook))
      (let* ((decisive (seq-find (lambda (e)
                                   (or (equal (plist-get e :event) "file-loaded")
                                       (and (equal (plist-get e :event) "end-file")
                                            (equal (plist-get e :reason) "error"))))
                                 events))
             (expected
              (cond
               ((equal (plist-get decisive :event) "end-file")
                `(("mpv could not play %s: %s" "u"
                   ,(or (plist-get decisive :file_error) "error"))))
               (decisive nil)
               (quits '(("mpv quit before it played %s" "u"))))))
        (expect (spy-calls-all-args 'message) :to-equal expected)
        (when (or decisive quits)
          (expect mpv-on-event-hook :to-equal saved-event)
          (expect mpv-on-exit-hook :to-equal saved-exit)))))

  (it "stays quiet once the file loads, and through the files after it"
    (mpv-report-load-failure "https://youtu.be/x")
    (run-hook-with-args 'mpv-on-event-hook '((event . "end-file") (reason . "stop")))
    (run-hook-with-args 'mpv-on-event-hook '((event . "file-loaded")))
    (run-hook-with-args 'mpv-on-event-hook '((event . "end-file") (reason . "error")))
    (run-hooks 'mpv-on-exit-hook)
    (expect 'message :not :to-have-been-called)
    (expect mpv-on-event-hook :to-equal saved-event)))

(describe "mpv-play-url-at"
  (before-all (require 'mpv))
  (before-each (spy-on 'mpv-report-load-failure))

  (it "starts mpv at the position and speed"
    (spy-on 'mpv-live-p :and-return-value nil)
    (spy-on 'mpv-start)
    (mpv-play-url-at "https://youtu.be/x" 754.3 1.5)
    (expect 'mpv-start :to-have-been-called-with
            "--start=754.300" "--speed=1.5" "https://youtu.be/x")
    (expect 'mpv-report-load-failure :to-have-been-called-with "https://youtu.be/x"))

  (it "hands mpv a start that reads back as the position, to the millisecond"
    (spy-on 'mpv-live-p :and-return-value nil)
    (spy-on 'mpv-start)
    (tc/checking "start round-trips" (:num-tests 100 :max-size 50)
        [ms (gen/one-of [gen/nat gen/large-integer])
         whole gen/boolean]
      (let ((start (if whole (abs ms) (/ (abs ms) 1000.0))))
        (spy-calls-reset 'mpv-start)
        (mpv-play-url-at "u" start)
        (let ((arg (car (spy-calls-args-for 'mpv-start 0))))
          (expect arg :to-match "\\`--start=[0-9]+\\.[0-9]\\{3\\}\\'")
          (expect (abs (- (string-to-number (substring arg 8)) start))
                  :to-be-weakly-less-than 0.0005)))))

  (it "plays at normal speed when none is given"
    (spy-on 'mpv-live-p :and-return-value nil)
    (spy-on 'mpv-start)
    (mpv-play-url-at "https://youtu.be/x" 0)
    (expect 'mpv-start :to-have-been-called-with
            "--start=0.000" "--speed=1" "https://youtu.be/x"))

  (it "plays next in a running mpv and keeps its playlist"
    (spy-on 'mpv-live-p :and-return-value t)
    (spy-on 'mpv-start)
    (spy-on 'mpv-run-command)
    (spy-on 'mpv-set-property)
    (mpv-play-url-at "https://youtu.be/x" 12 1.25)
    ;; insert-next-play would start only an idle player
    (expect (spy-calls-all-args 'mpv-run-command)
            :to-equal '(("loadfile" "https://youtu.be/x" "insert-next" "-1" "start=12.000")
                        ("playlist-next")))
    (expect 'mpv-set-property :to-have-been-called-with "speed" 1.25)
    (expect 'mpv-report-load-failure :to-have-been-called-with "https://youtu.be/x")
    (expect 'mpv-start :not :to-have-been-called)))

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:

;;; eca-process-test.el --- Tests for eca-process -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:
(require 'buttercup)
(require 'eca-process)

;; Defined by `tramp-sh', which the specs load before reading them.
(defvar tramp-ssh-controlmaster-options)
(defvar tramp-use-ssh-controlmaster-options)

(defun eca-process-test--kill-stderr-buffers ()
  "Kill the stderr buffers the specs created."
  (dolist (buffer (buffer-list))
    (when (string-prefix-p "<eca:stderr" (buffer-name buffer))
      (kill-buffer buffer))))

(describe "eca-process--server-command"
  (before-each
    (setq eca-custom-command nil)
    (spy-on 'executable-find :and-return-value nil))

  (after-each
    (setq eca-custom-command nil))

  (it "uses eca-custom-command when set"
    (setq eca-custom-command '("my-eca" "server"))
    (expect (plist-get (eca-process--server-command) :decision)
            :to-be 'custom))

  (it "uses eca from PATH when available"
    (spy-on 'executable-find :and-return-value "/usr/bin/eca")
    (expect (plist-get (eca-process--server-command) :decision)
            :to-be 'system))

  (describe "with a downloaded server binary"
    (before-each
      (spy-on 'f-exists? :and-call-fake
              (lambda (path) (string= path eca-server-install-path))))

    (it "keeps installed binary when up to date"
      (spy-on 'eca-process--get-current-server-version :and-return-value "0.2.0")
      (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0")
      (expect (plist-get (eca-process--server-command) :decision)
              :to-be 'already-installed))

    (it "keeps installed binary when newer than latest"
      (spy-on 'eca-process--get-current-server-version :and-return-value "0.3.0")
      (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0")
      (expect (plist-get (eca-process--server-command) :decision)
              :to-be 'already-installed))

    (it "downloads when outdated"
      (spy-on 'eca-process--get-current-server-version :and-return-value "0.1.0")
      (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0")
      (let ((result (eca-process--server-command)))
        (expect (plist-get result :decision) :to-be 'download)
        (expect (plist-get result :latest-version) :to-equal "0.2.0")))

    (it "downloads when version file is missing (interrupted update)"
      (spy-on 'eca-process--get-current-server-version :and-return-value nil)
      (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0")
      (let ((result (eca-process--server-command)))
        (expect (plist-get result :decision) :to-be 'download)
        (expect (plist-get result :latest-version) :to-equal "0.2.0")))

    (it "keeps installed binary when latest version cannot be fetched"
      (spy-on 'eca-process--get-current-server-version :and-return-value "0.1.0")
      (spy-on 'eca-process--get-latest-server-version :and-return-value nil)
      (expect (plist-get (eca-process--server-command) :decision)
              :to-be 'already-installed))

    (it "keeps installed binary when both versions are unknown"
      (spy-on 'eca-process--get-current-server-version :and-return-value nil)
      (spy-on 'eca-process--get-latest-server-version :and-return-value nil)
      (expect (plist-get (eca-process--server-command) :decision)
              :to-be 'already-installed)))

  (describe "without a downloaded server binary"
    (before-each
      (spy-on 'f-exists? :and-return-value nil))

    (it "errors when latest version cannot be fetched"
      (spy-on 'eca-process--get-latest-server-version :and-return-value nil)
      (expect (plist-get (eca-process--server-command) :decision)
              :to-be 'error-download))

    (it "downloads the latest version"
      (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0")
      (let ((result (eca-process--server-command)))
        (expect (plist-get result :decision) :to-be 'download)
        (expect (plist-get result :latest-version) :to-equal "0.2.0")))))

(describe "eca--curl-download-string"
  (before-each
    (spy-on 'executable-find :and-return-value "/usr/bin/curl"))

  (it "returns the output when curl succeeds"
    (spy-on 'call-process :and-call-fake
            (lambda (&rest _) (insert "[{\"tag_name\": \"0.2.0\"}]") 0))
    (expect (eca--curl-download-string "https://example.com")
            :to-equal "[{\"tag_name\": \"0.2.0\"}]"))

  (it "errors when curl exits non-zero"
    (spy-on 'call-process :and-return-value 7)
    (expect (eca--curl-download-string "https://example.com") :to-throw 'error))

  (it "errors when curl returns an empty response"
    (spy-on 'call-process :and-return-value 0)
    (expect (eca--curl-download-string "https://example.com") :to-throw 'error)))

(describe "eca-process--fetch-releases"
  (before-each
    (setq eca-process--releases-cache nil
          eca-process--releases-fetch-failed-at nil)
    (spy-on 'eca-warn))

  (after-each
    (setq eca-process--releases-cache nil
          eca-process--releases-fetch-failed-at nil))

  (it "fetches, caches and returns the releases list"
    (spy-on 'eca--curl-download-string
            :and-return-value "[{\"tag_name\": \"0.2.0\"}]")
    (expect (eca-process--get-latest-server-version) :to-equal "0.2.0")
    (expect (consp eca-process--releases-cache) :to-be-truthy))

  (it "returns stale cache and starts cooldown when the fetch fails"
    (let ((eca-server-releases-cache-ttl 0))
      (setq eca-process--releases-cache
            (cons (float-time) (vector '(:tag_name "0.1.0"))))
      (spy-on 'eca--curl-download-string
              :and-call-fake (lambda (_) (error "GitHub down")))
      (expect (eca-process--get-latest-server-version) :to-equal "0.1.0")
      (expect 'eca-warn :to-have-been-called)
      (expect eca-process--releases-fetch-failed-at :not :to-be nil)))

  (it "does not refetch while within the failure cooldown"
    (spy-on 'eca--curl-download-string
            :and-call-fake (lambda (_) (error "GitHub down")))
    (expect (eca-process--fetch-releases) :to-be nil)
    (expect (eca-process--fetch-releases) :to-be nil)
    (expect (spy-calls-count 'eca--curl-download-string) :to-equal 1))

  (it "refetches after the cooldown has passed"
    (spy-on 'eca--curl-download-string
            :and-call-fake (lambda (_) (error "GitHub down")))
    (eca-process--fetch-releases)
    (setq eca-process--releases-fetch-failed-at
          (- (float-time) (1+ eca-process--releases-failure-cooldown)))
    (eca-process--fetch-releases)
    (expect (spy-calls-count 'eca--curl-download-string) :to-equal 2))

  (it "does not cache unexpected payloads like rate-limit errors"
    (spy-on 'eca--curl-download-string
            :and-return-value "{\"message\": \"rate limited\"}")
    (expect (eca-process--fetch-releases) :to-be nil)
    (expect eca-process--releases-cache :to-be nil)
    (expect 'eca-warn :to-have-been-called)))

(describe "eca-process--download-server"
  (before-each
    (spy-on 'eca-info)
    (spy-on 'eca-error)
    (spy-on 'eca-process--cleanup-old-server)
    (spy-on 'f-exists? :and-return-value nil)
    (spy-on 'mkdir)
    (spy-on 'eca-process--download-url
            :and-return-value "https://example.com/eca.zip"))

  (it "calls on-error instead of signaling when the download fails"
    (let ((eca-server-download-method 'curl)
          (on-error-err nil)
          (downloaded nil))
      (spy-on 'eca--curl-download-file
              :and-call-fake (lambda (&rest _) (error "Boom")))
      (eca-process--download-server (lambda () (setq downloaded t))
                                    "0.2.0"
                                    (lambda (err) (setq on-error-err err)))
      (expect downloaded :to-be nil)
      (expect on-error-err :not :to-be nil)))

  (it "reports the error when no on-error is given"
    (let ((eca-server-download-method 'curl))
      (spy-on 'eca--curl-download-file
              :and-call-fake (lambda (&rest _) (error "Boom")))
      (eca-process--download-server (lambda ()) "0.2.0")
      (expect 'eca-error :to-have-been-called))))

(describe "eca-process-start"
  (it "falls back to the installed server when the update download fails"
    (let ((session (make-eca--session))
          (started nil))
      (spy-on 'eca-info)
      (spy-on 'eca-warn)
      (spy-on 'eca-process--cleanup-old-server)
      (spy-on 'f-exists? :and-return-value t)
      (spy-on 'eca-process--server-command
              :and-return-value (list :decision 'download
                                      :latest-version "9.9.9"
                                      :command (list "eca" "server")))
      (spy-on 'eca-process--download-server
              :and-call-fake (lambda (_on-done _version on-error)
                               (funcall on-error "github down")))
      (spy-on 'make-process :and-return-value 'fake-process)
      (eca-process-start session (lambda () (setq started t)) #'ignore)
      (expect 'make-process :to-have-been-called)
      (expect 'eca-warn :to-have-been-called)
      (expect started :to-be t)))

  (it "starts the server through eca-process--make-process"
    (let ((session (make-eca--session)))
      (spy-on 'eca-info)
      (spy-on 'eca-process--cleanup-old-server)
      (spy-on 'eca-process--server-command
              :and-return-value (list :decision 'custom
                                      :command (list "eca" "server")))
      (spy-on 'eca-process--make-process :and-return-value 'fake-process)
      (eca-process-start session #'ignore #'ignore)
      (expect (eca--session-process session) :to-be 'fake-process)
      (let ((args (spy-calls-args-for 'eca-process--make-process 0)))
        (expect (plist-get args :command) :to-equal '("eca" "server"))
        (expect (plist-get args :file-handler) :to-be t))))

  (describe "when the server exits"
    (before-each
      (spy-on 'eca-info)
      (spy-on 'eca-delete-session)
      (spy-on 'eca-process--cleanup-old-server)
      (spy-on 'eca-process--server-command
              :and-return-value (list :decision 'custom
                                      :command (list "eca" "server")))
      (spy-on 'eca-process--make-process :and-return-value 'fake-process))

    (after-each
      (eca-process-test--kill-stderr-buffers))

    (it "closes its stderr buffer, killing the one closed before"
      (let ((older (eca-process--stderr-buffer (make-eca--session :id 1)))
            (session (make-eca--session :id 2)))
        (eca-process--close-stderr-buffer older)
        (eca-process-start session #'ignore #'ignore)
        (let* ((args (spy-calls-args-for 'eca-process--make-process 0))
               (stderr (plist-get args :stderr)))
          (funcall (plist-get args :sentinel) 'fake-process "finished\n")
          (expect (buffer-name stderr)
                  :to-equal "<eca:stderr[unknown]:2>:closed")
          (expect (buffer-live-p older) :to-be nil)
          (expect 'eca-delete-session :to-have-been-called-with session))))

    (it "leaves alone a later stderr buffer with the same name"
      (let ((session (make-eca--session :id 1)))
        (eca-process-start session #'ignore #'ignore)
        (let* ((args (spy-calls-args-for 'eca-process--make-process 0))
               (stderr (plist-get args :stderr))
               later)
          ;; Stopped first, as `eca-process-stop' does, before its
          ;; sentinel runs.
          (eca-process--close-stderr-buffer stderr)
          (setq later (eca-process--stderr-buffer session))
          (funcall (plist-get args :sentinel) 'fake-process "killed\n")
          (expect (buffer-name later) :to-equal "<eca:stderr[unknown]:1>")
          (expect (buffer-local-value 'eca-process--stderr-closed later)
                  :to-be nil)
          (expect (buffer-live-p stderr) :to-be t))))))

(describe "eca-process--stderr-buffer"
  (after-each
    (eca-process-test--kill-stderr-buffers))

  (it "has no undo, so dropping lines doesn't copy them"
    (let ((buffer (eca-process--stderr-buffer (make-eca--session :id 1))))
      (expect (buffer-name buffer) :to-equal "<eca:stderr[unknown]:1>")
      (expect (buffer-local-value 'buffer-undo-list buffer) :to-be t)))

  (it "schedules one trim once past eca-process-stderr-max-size"
    (let ((eca-process-stderr-max-size 100)
          (buffer (eca-process--stderr-buffer (make-eca--session :id 1))))
      (spy-on 'run-at-time :and-return-value 'fake-timer)
      (with-current-buffer buffer
        (insert (make-string 100 ?x))
        (expect 'run-at-time :not :to-have-been-called)
        (insert "x")
        (insert "x")
        (expect (spy-calls-count 'run-at-time) :to-equal 1)
        (expect (spy-calls-args-for 'run-at-time 0)
                :to-equal (list 0 nil #'eca-process--trim-stderr buffer)))))

  (it "keeps trimming after a major mode change"
    (let ((buffer (eca-process--stderr-buffer (make-eca--session :id 1))))
      (with-current-buffer buffer
        (fundamental-mode)
        (expect (memq #'eca-process--stderr-after-change after-change-functions)
                :to-be-truthy)))))

(describe "eca-process--trim-stderr"
  (it "drops the oldest lines, keeping four fifths of the limit"
    (let ((eca-process-stderr-max-size 103))
      (with-temp-buffer
        (dotimes (i 30)
          (insert (format "line %02d\n" i)))
        (eca-process--trim-stderr (current-buffer))
        (expect (buffer-string)
                :to-equal (mapconcat (lambda (i) (format "line %02d\n" i))
                                     (number-sequence 20 29) "")))))

  (it "keeps the end of a line longer than that"
    (let ((eca-process-stderr-max-size 100))
      (with-temp-buffer
        (insert (make-string 300 ?x) "\n")
        (eca-process--trim-stderr (current-buffer))
        (expect (buffer-string) :to-equal (concat (make-string 79 ?x) "\n")))))

  (it "does nothing within the limit, or without one"
    (with-temp-buffer
      (insert (make-string 300 ?x))
      (let ((eca-process-stderr-max-size 300))
        (eca-process--trim-stderr (current-buffer)))
      (let ((eca-process-stderr-max-size nil))
        (eca-process--trim-stderr (current-buffer)))
      (expect (buffer-size) :to-equal 300)))

  (it "remembers the nREPL port of the lines it drops"
    (let ((eca-process-stderr-max-size 100))
      (with-temp-buffer
        (insert "10:00:00.000 INFO  nrepl server started on port 41234\n")
        (expect (eca-process--stderr-nrepl-port) :to-equal 41234)
        (dotimes (_ 20)
          (insert "10:00:01.000 DEBUG some line\n"))
        (eca-process--trim-stderr (current-buffer))
        (expect (buffer-string) :not :to-match "started on port")
        (expect (eca-process--stderr-nrepl-port) :to-equal 41234))))

  (it "finds no nREPL port when none was logged"
    (with-temp-buffer
      (insert "10:00:00.000 INFO  started\n")
      (expect (eca-process--stderr-nrepl-port) :to-be nil))))

(describe "eca-process--close-stderr-buffer"
  (after-each
    (eca-process-test--kill-stderr-buffers))

  (it "keeps only the stderr closed last, never a live one"
    (let ((live (eca-process--stderr-buffer (make-eca--session :id 1)))
          (older (eca-process--stderr-buffer (make-eca--session :id 2)))
          (newer (eca-process--stderr-buffer (make-eca--session :id 3))))
      (eca-process--close-stderr-buffer older)
      (expect (buffer-name older) :to-equal "<eca:stderr[unknown]:2>:closed")
      (eca-process--close-stderr-buffer newer)
      (expect (buffer-live-p older) :to-be nil)
      (expect (buffer-name newer) :to-equal "<eca:stderr[unknown]:3>:closed")
      (expect (buffer-name live) :to-equal "<eca:stderr[unknown]:1>")))

  (it "does nothing to a buffer closed already"
    (let ((buffer (eca-process--stderr-buffer (make-eca--session :id 1))))
      (eca-process--close-stderr-buffer buffer)
      (eca-process--close-stderr-buffer buffer)
      (expect (buffer-name buffer)
              :to-equal "<eca:stderr[unknown]:1>:closed"))))

(describe "eca-process-stop"
  (after-each
    (eca-process-test--kill-stderr-buffers))

  (it "closes the stderr buffer, killing the one closed before"
    (let* ((older (eca-process--stderr-buffer (make-eca--session :id 1)))
           (session (make-eca--session :id 2 :process 'fake-process))
           (stderr (eca-process--stderr-buffer session)))
      (eca-process--close-stderr-buffer older)
      (get-buffer-create (eca-process--buffer-name session))
      (spy-on 'kill-process)
      (eca-process-stop session)
      (expect 'kill-process :to-have-been-called-with 'fake-process)
      (expect (get-buffer (eca-process--buffer-name session)) :to-be nil)
      (expect (buffer-live-p older) :to-be nil)
      (expect (buffer-name stderr)
              :to-equal "<eca:stderr[unknown]:2>:closed"))))

(describe "eca-process--make-process"
  (before-all
    ;; Load TRAMP while `default-directory' is still local.
    (require 'tramp-sh))

  (it "starts local servers as is"
    (let ((default-directory temporary-file-directory)
          (options-before tramp-ssh-controlmaster-options)
          options-during)
      (spy-on 'make-process :and-call-fake
              (lambda (&rest _)
                (setq options-during tramp-ssh-controlmaster-options)
                'fake-process))
      (expect (eca-process--make-process :name "eca" :command '("eca"))
              :to-be 'fake-process)
      (expect 'make-process
              :to-have-been-called-with :name "eca" :command '("eca"))
      (expect options-during :to-equal options-before)))

  (it "disables ssh connection sharing for remote servers (bug#61350)"
    (let ((default-directory "/ssh:host:/proj/")
          (options-before tramp-ssh-controlmaster-options)
          share-during options-during)
      (spy-on 'make-process :and-call-fake
              (lambda (&rest _)
                (setq share-during tramp-use-ssh-controlmaster-options
                      options-during tramp-ssh-controlmaster-options)
                'fake-process))
      (expect (eca-process--make-process :name "eca" :file-handler t)
              :to-be 'fake-process)
      (expect 'make-process
              :to-have-been-called-with :name "eca" :file-handler t)
      (expect share-during :to-be 'suppress)
      (expect options-during
              :to-equal "-o ControlMaster=no -o ControlPath=none")
      (expect tramp-ssh-controlmaster-options :to-equal options-before))))

(describe "eca-server-check-updates"
  (before-each
    (spy-on 'eca-info)
    (spy-on 'eca-warn))

  (it "warns when the update check fails"
    (spy-on 'eca-process--get-latest-server-version :and-return-value nil)
    (spy-on 'eca-process--get-current-server-version :and-return-value nil)
    (eca-server-check-updates)
    (expect 'eca-warn :to-have-been-called))

  (it "reports not installed when binary is absent"
    (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0")
    (spy-on 'eca-process--get-current-server-version :and-return-value nil)
    (spy-on 'f-exists? :and-return-value nil)
    (eca-server-check-updates)
    (expect (car (spy-calls-args-for 'eca-info 0))
            :to-match "No eca server installed"))

  (it "reports unknown version when binary exists without version file"
    (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0")
    (spy-on 'eca-process--get-current-server-version :and-return-value nil)
    (spy-on 'f-exists? :and-call-fake
            (lambda (path) (string= path eca-server-install-path)))
    (eca-server-check-updates)
    (expect (car (spy-calls-args-for 'eca-info 0))
            :to-match "version is unknown"))

  (it "reports available upgrade when outdated"
    (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0")
    (spy-on 'eca-process--get-current-server-version :and-return-value "0.1.0")
    (spy-on 'f-exists? :and-return-value t)
    (eca-server-check-updates)
    (expect (car (spy-calls-args-for 'eca-info 0))
            :to-match "is available"))

  (it "reports up to date when current matches latest"
    (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0")
    (spy-on 'eca-process--get-current-server-version :and-return-value "0.2.0")
    (spy-on 'f-exists? :and-return-value t)
    (eca-server-check-updates)
    (expect (car (spy-calls-args-for 'eca-info 0))
            :to-match "up to date")))

(provide 'eca-process-test)
;;; eca-process-test.el ends here

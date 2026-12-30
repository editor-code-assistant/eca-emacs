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

(defmacro eca-process-test--with-install-dir (&rest body)
  "Run BODY with the eca servers installed in a fresh directory.
Its name has spaces, which GNU/Linux escapes in command lines."
  (declare (indent 0) (debug t))
  `(let* ((eca-process-test--root (make-temp-file "eca process test " t))
          (eca-server-install-path
           (expand-file-name "eca/eca" eca-process-test--root))
          (eca-server-version-file-path
           (expand-file-name "eca/eca-version" eca-process-test--root)))
     (make-directory (file-name-directory eca-server-install-path) t)
     (unwind-protect
         (progn ,@body)
       (delete-directory eca-process-test--root t))))

(defun eca-process-test--install (version &optional content)
  "Make eca VERSION look installed, with CONTENT, returning its binary."
  (let ((binary (eca-process--server-path version)))
    (make-directory (file-name-directory binary) t)
    (write-region (or content version) nil binary nil 'silent)
    binary))

(defun eca-process-test--set-current (version)
  "Record VERSION as the installed eca version."
  (write-region version nil eca-server-version-file-path nil 'silent))

(defun eca-process-test--linux-escape (path)
  "Return PATH escaped as GNU/Linux writes command lines."
  (replace-regexp-in-string "[[:space:]\\]" "\\\\\\&" path))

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
    (it "starts the installed version from its own directory"
      (eca-process-test--with-install-dir
        (let ((binary (eca-process-test--install "0.2.0")))
          (eca-process-test--set-current "0.2.0")
          (spy-on 'eca-process--get-latest-server-version
                  :and-return-value "0.2.0")
          (let ((result (eca-process--server-command)))
            (expect (plist-get result :decision) :to-be 'already-installed)
            (expect (plist-get result :command)
                    :to-equal (list binary "server"))))))

    (it "keeps installed binary when newer than latest"
      (eca-process-test--with-install-dir
        (eca-process-test--install "0.3.0")
        (eca-process-test--set-current "0.3.0")
        (spy-on 'eca-process--get-latest-server-version
                :and-return-value "0.2.0")
        (expect (plist-get (eca-process--server-command) :decision)
                :to-be 'already-installed)))

    (it "starts a binary installed before versions had a directory"
      (eca-process-test--with-install-dir
        (write-region "" nil eca-server-install-path nil 'silent)
        (eca-process-test--set-current "0.2.0")
        (spy-on 'eca-process--get-latest-server-version
                :and-return-value "0.2.0")
        (let ((result (eca-process--server-command)))
          (expect (plist-get result :decision) :to-be 'already-installed)
          (expect (plist-get result :command)
                  :to-equal (list eca-server-install-path "server")))))

    (it "downloads the latest version to its own directory when outdated"
      (eca-process-test--with-install-dir
        (let ((binary (eca-process-test--install "0.1.0")))
          (eca-process-test--set-current "0.1.0")
          (spy-on 'eca-process--get-latest-server-version
                  :and-return-value "0.2.0")
          (let ((result (eca-process--server-command)))
            (expect (plist-get result :decision) :to-be 'download)
            (expect (plist-get result :latest-version) :to-equal "0.2.0")
            (expect (plist-get result :command)
                    :to-equal (list (eca-process--server-path "0.2.0")
                                    "server"))
            ;; Started if the download fails.
            (expect (plist-get result :fallback-command)
                    :to-equal (list binary "server"))))))

    (it "downloads when version file is missing (interrupted update)"
      (eca-process-test--with-install-dir
        (write-region "" nil eca-server-install-path nil 'silent)
        (spy-on 'eca-process--get-latest-server-version
                :and-return-value "0.2.0")
        (let ((result (eca-process--server-command)))
          (expect (plist-get result :decision) :to-be 'download)
          (expect (plist-get result :latest-version) :to-equal "0.2.0")
          (expect (plist-get result :fallback-command)
                  :to-equal (list eca-server-install-path "server")))))

    (it "keeps installed binary when latest version cannot be fetched"
      (eca-process-test--with-install-dir
        (let ((binary (eca-process-test--install "0.1.0")))
          (eca-process-test--set-current "0.1.0")
          (spy-on 'eca-process--get-latest-server-version
                  :and-return-value nil)
          (let ((result (eca-process--server-command)))
            (expect (plist-get result :decision) :to-be 'already-installed)
            (expect (plist-get result :command)
                    :to-equal (list binary "server"))))))

    (it "keeps installed binary when both versions are unknown"
      (eca-process-test--with-install-dir
        (write-region "" nil eca-server-install-path nil 'silent)
        (spy-on 'eca-process--get-latest-server-version :and-return-value nil)
        (expect (plist-get (eca-process--server-command) :decision)
                :to-be 'already-installed))))

  (describe "without a downloaded server binary"
    (it "errors when latest version cannot be fetched"
      (eca-process-test--with-install-dir
        (spy-on 'eca-process--get-latest-server-version :and-return-value nil)
        (expect (plist-get (eca-process--server-command) :decision)
                :to-be 'error-download)))

    (it "downloads the latest version, with nothing to fall back to"
      (eca-process-test--with-install-dir
        (spy-on 'eca-process--get-latest-server-version
                :and-return-value "0.2.0")
        (let ((result (eca-process--server-command)))
          (expect (plist-get result :decision) :to-be 'download)
          (expect (plist-get result :latest-version) :to-equal "0.2.0")
          (expect (plist-get result :fallback-command) :to-be nil))))))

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

(defun eca-process-test--fake-download (&rest args)
  "Write a dummy archive to the :path of ARGS, then call its :on-done."
  (write-region "zip" nil (plist-get args :path) nil 'silent)
  (funcall (plist-get args :on-done)))

(defun eca-process-test--fake-unzip (content)
  "Return a fake `shell-command' extracting an eca binary with CONTENT.
For the commands of `eca-process-test--unzip-script'."
  (lambda (command &rest _)
    (let ((dest (nth 2 (split-string command "\n"))))
      (make-directory dest t)
      (write-region content nil (expand-file-name "eca" dest) nil 'silent))
    0))

(defun eca-process-test--unzip-script ()
  "Return a template of unzip command, for `eca-unzip-script'."
  "fake-unzip\n%s\n%s")

(defun eca-process-test--stages ()
  "Return the stage directories of the downloads."
  (directory-files (file-name-directory eca-server-install-path) nil
                   "\\`\\.download-"))

(describe "eca-process--download-server"
  (before-each
    (spy-on 'eca-info)
    (spy-on 'eca-error)
    (spy-on 'eca-process--check-sha256)
    (spy-on 'eca-process--cleanup-old-server)
    (spy-on 'eca-process--download-url
            :and-return-value "https://example.com/eca.zip"))

  (it "installs the version in its own directory, leaving the others"
    (eca-process-test--with-install-dir
      (let ((eca-server-download-method 'curl)
            (eca-unzip-script #'eca-process-test--unzip-script)
            (old (eca-process-test--install "0.1.0" "old"))
            (downloaded nil))
        (eca-process-test--set-current "0.1.0")
        (spy-on 'eca--curl-download-file
                :and-call-fake #'eca-process-test--fake-download)
        (spy-on 'shell-command
                :and-call-fake (eca-process-test--fake-unzip "new"))
        (eca-process--download-server (lambda () (setq downloaded t)) "0.2.0")
        (expect downloaded :to-be t)
        (expect (f-read (eca-process--server-path "0.2.0")) :to-equal "new")
        ;; MS-Windows tells executables by their extension.
        (unless (eq system-type 'windows-nt)
          (expect (file-executable-p (eca-process--server-path "0.2.0"))
                  :to-be-truthy))
        (expect (f-read old) :to-equal "old")
        (expect (eca-process--get-current-server-version) :to-equal "0.2.0")
        (expect 'eca-process--cleanup-old-server :to-have-been-called)
        (expect (eca-process-test--stages) :to-be nil))))

  (it "keeps a version installed already, as a server may run it"
    (eca-process-test--with-install-dir
      (let ((eca-server-download-method 'curl)
            (eca-unzip-script #'eca-process-test--unzip-script)
            (binary (eca-process-test--install "0.2.0" "running"))
            (downloaded nil))
        (spy-on 'eca--curl-download-file
                :and-call-fake #'eca-process-test--fake-download)
        (spy-on 'shell-command
                :and-call-fake (eca-process-test--fake-unzip "new"))
        (eca-process--download-server (lambda () (setq downloaded t)) "0.2.0")
        (expect downloaded :to-be t)
        (expect (f-read binary) :to-equal "running")
        (expect (eca-process--get-current-server-version) :to-equal "0.2.0")
        (expect (eca-process-test--stages) :to-be nil))))

  (it "calls on-error instead of signaling when the download fails"
    (eca-process-test--with-install-dir
      (let ((eca-server-download-method 'curl)
            (on-error-err nil)
            (downloaded nil))
        (spy-on 'eca--curl-download-file
                :and-call-fake (lambda (&rest _) (error "Boom")))
        (eca-process--download-server (lambda () (setq downloaded t))
                                      "0.2.0"
                                      (lambda (err) (setq on-error-err err)))
        (expect downloaded :to-be nil)
        (expect on-error-err :to-equal '(error "Boom"))
        (expect (eca-process-test--stages) :to-be nil)
        (expect (eca-process--get-current-server-version) :to-be nil))))

  (it "reports the error when no on-error is given"
    (eca-process-test--with-install-dir
      (let ((eca-server-download-method 'curl))
        (spy-on 'eca--curl-download-file
                :and-call-fake (lambda (&rest _) (error "Boom")))
        (eca-process--download-server (lambda ()) "0.2.0")
        (expect 'eca-error :to-have-been-called))))

  (it "reports an error starting the server, not as a download error"
    (eca-process-test--with-install-dir
      (let ((eca-server-download-method 'curl)
            (eca-unzip-script #'eca-process-test--unzip-script)
            (on-error-err nil))
        (spy-on 'eca--curl-download-file
                :and-call-fake #'eca-process-test--fake-download)
        (spy-on 'shell-command
                :and-call-fake (eca-process-test--fake-unzip "new"))
        (eca-process--download-server (lambda () (error "Cannot start"))
                                      "0.2.0"
                                      (lambda (err) (setq on-error-err err)))
        (expect on-error-err :to-be nil)
        (expect 'eca-error :to-have-been-called-with "%s" "Cannot start")))))

(describe "eca-process--install-server"
  (before-each
    (spy-on 'eca-info)
    (spy-on 'eca-process--check-sha256)
    (spy-on 'eca-process--cleanup-old-server))

  (it "extracts with unzip or ark under paths with spaces and quotes"
    (assume (and (not (eq system-type 'windows-nt))
                 (executable-find "bash")
                 (executable-find "zip")
                 (executable-find "unzip"))
            "Needs bash, zip and unzip")
    (eca-process-test--with-install-dir
      (let* ((dir (file-name-directory eca-server-install-path))
             (source (make-temp-file (expand-file-name "src " dir) t))
             (bin (make-temp-file (expand-file-name "bin " dir) t))
             (zip (expand-file-name "eca.zip" source))
             (ark (expand-file-name "ark" bin)))
        (write-region "new" nil (expand-file-name "eca" source) nil 'silent)
        (let ((default-directory (file-name-as-directory source)))
          (call-process "zip" nil nil nil "-q" zip "eca"))
        ;; An ark doing what unzip does, if it gets the right arguments.
        (write-region (concat "#!/bin/sh\n"
                              "[ \"$1\" = -b ] && [ \"$2\" = -o ] &&"
                              " unzip -qq -o \"$4\" -d \"$3\"\n")
                      nil ark nil 'silent)
        (set-file-modes ark #o755)
        (dolist (case (list (cons "0.2.0" eca-ext-unzip-script)
                            (cons "0.3.0" eca-ext-ark-script)))
          (let ((eca-unzip-script (lambda () (cdr case)))
                (process-environment
                 (cons (concat "PATH=" bin path-separator (getenv "PATH"))
                       process-environment))
                (stage (make-temp-file
                        (expand-file-name "stage it's $HOME " dir) t)))
            (eca-process--install-server zip "https://example.com/eca.zip"
                                         (car case) stage)
            (expect (f-read (eca-process--server-path (car case)))
                    :to-equal "new")))))))

(describe "eca-process--make-filter"
  (it "delivers a batch in order wherever the read splits, even within UTF-8"
    (let* ((messages '((:id 1) (:id 2 :text "café") (:id 3)))
           (bytes (encode-coding-string (mapconcat #'eca-api--make-message messages "")
                                        'utf-8-unix)))
      (dotimes (split (length bytes))
        (let* (received
               (filter (eca-process--make-filter (lambda (msg) (push msg received)))))
          (funcall filter nil (substring bytes 0 split))
          (funcall filter nil (substring bytes split))
          (expect (nreverse received) :to-equal messages)))))

  (it "parses single- and multi-chunk messages without creating buffers"
    (let* ((msg1 '(:id 1 :text "one"))
           (msg2 '(:id 2 :text "café"))
           (bytes1 (encode-coding-string (eca-api--make-message msg1) 'utf-8-unix))
           (bytes2 (encode-coding-string (eca-api--make-message msg2) 'utf-8-unix))
           (body-start (+ 4 (string-match-p "\r\n\r\n" bytes2)))
           received
           (filter (eca-process--make-filter (lambda (msg) (push msg received)))))
      (spy-on 'generate-new-buffer :and-call-through)
      ;; Single-chunk message, then a message whose body spans three chunks.
      (funcall filter nil bytes1)
      (funcall filter nil (substring bytes2 0 (+ body-start 4)))
      (funcall filter nil (substring bytes2 (+ body-start 4) (+ body-start 10)))
      (funcall filter nil (substring bytes2 (+ body-start 10)))
      ;; Before any other `expect', whose matchers may make buffers.
      (expect 'generate-new-buffer :not :to-have-been-called)
      (expect (nreverse received) :to-equal (list msg1 msg2)))))

(describe "eca-process-start"
  (before-each
    (spy-on 'eca-process--schedule-cleanup))

  (it "falls back to the installed server when the update download fails"
    (let ((session (make-eca--session))
          (started nil))
      (spy-on 'eca-info)
      (spy-on 'eca-warn)
      (spy-on 'eca-process--server-command
              :and-return-value (list :decision 'download
                                      :latest-version "9.9.9"
                                      :command (list "new-eca" "server")
                                      :fallback-command
                                      (list "installed-eca" "server")))
      (spy-on 'eca-process--download-server
              :and-call-fake (lambda (_on-done _version on-error)
                               (funcall on-error "github down")))
      (spy-on 'make-process :and-return-value 'fake-process)
      (eca-process-start session (lambda () (setq started t)) #'ignore)
      (expect (plist-get (spy-calls-args-for 'make-process 0) :command)
              :to-equal '("installed-eca" "server"))
      (expect 'eca-warn :to-have-been-called)
      (expect started :to-be t)))

  (it "reports a failed download when nothing is installed"
    (let ((session (make-eca--session)))
      (spy-on 'eca-info)
      (spy-on 'eca-process--server-command
              :and-return-value (list :decision 'download
                                      :latest-version "9.9.9"
                                      :command (list "new-eca" "server")))
      (spy-on 'eca-process--download-server)
      (eca-process-start session #'ignore #'ignore)
      (expect (nth 2 (spy-calls-args-for 'eca-process--download-server 0))
              :to-be nil)))

  (it "starts the server through eca-process--make-process"
    (let ((session (make-eca--session)))
      (spy-on 'eca-info)
      (spy-on 'eca-process--server-command
              :and-return-value (list :decision 'custom
                                      :command (list "eca" "server")))
      (spy-on 'eca-process--make-process :and-return-value 'fake-process)
      (eca-process-start session #'ignore #'ignore)
      (expect (eca--session-process session) :to-be 'fake-process)
      (expect 'eca-process--schedule-cleanup :to-have-been-called)
      (let ((args (spy-calls-args-for 'eca-process--make-process 0)))
        (expect (plist-get args :command) :to-equal '("eca" "server"))
        (expect (plist-get args :file-handler) :to-be t))))

  (describe "when the server exits"
    (before-each
      (spy-on 'eca-info)
      (spy-on 'eca-delete-session)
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

    (it "schedules deleting the old versions it may have been the last to run"
      (let ((session (make-eca--session :id 1)))
        (eca-process-start session #'ignore #'ignore)
        (spy-calls-reset 'eca-process--schedule-cleanup)
        (funcall (plist-get (spy-calls-args-for 'eca-process--make-process 0)
                            :sentinel)
                 'fake-process "finished\n")
        (expect 'eca-process--schedule-cleanup :to-have-been-called)))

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
      (spy-on 'process-live-p :and-return-value t)
      (spy-on 'kill-process)
      (eca-process-stop session)
      (expect 'kill-process :to-have-been-called-with 'fake-process)
      (expect (get-buffer (eca-process--buffer-name session)) :to-be nil)
      (expect (buffer-live-p older) :to-be nil)
      (expect (buffer-name stderr)
              :to-equal "<eca:stderr[unknown]:2>:closed")))

  (it "cleans up a process that exited already, which can't be killed"
    (let* ((session (make-eca--session :id 1 :process 'fake-process))
           (stderr (eca-process--stderr-buffer session)))
      (get-buffer-create (eca-process--buffer-name session))
      (spy-on 'process-live-p :and-return-value nil)
      (spy-on 'kill-process :and-call-fake
              (lambda (&rest _) (error "Process eca is not active")))
      (eca-process-stop session)
      (expect 'kill-process :not :to-have-been-called)
      (expect (get-buffer (eca-process--buffer-name session)) :to-be nil)
      (expect (buffer-name stderr)
              :to-equal "<eca:stderr[unknown]:1>:closed"))))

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

(describe "eca-process--running-commands"
  (it "tells the command line of a process this Emacs runs"
    (let* ((marker (format "eca-process-test-%s" (random 1000000)))
           (process (make-process
                     :name "eca-process-test"
                     :command (list (expand-file-name invocation-name
                                                      invocation-directory)
                                    "-Q" "--batch" "--eval"
                                    (format "(sleep-for 30) ; %s" marker))
                     :connection-type 'pipe
                     :noquery t)))
      (unwind-protect
          (expect (seq-some (lambda (command) (string-search marker command))
                            (eca-process--running-commands))
                  :to-be-truthy)
        (delete-process process)))))

(describe "eca-process--runs-p"
  (it "matches a binary under a directory, as macOS writes command lines"
    (expect (eca-process--runs-p '("/a b/versions/0.1.0/eca server")
                                 "/a b/versions/0.1.0/")
            :to-be-truthy))

  (it "matches it escaped as GNU/Linux writes command lines"
    (expect (eca-process--runs-p '("/a\\ b/versions/0.1.0/eca server")
                                 "/a b/versions/0.1.0/")
            :to-be-truthy))

  (it "doesn't match another version starting the same"
    (expect (eca-process--runs-p '("/a/versions/0.1.01/eca server")
                                 "/a/versions/0.1.0/")
            :to-be nil)))

(describe "eca-process--cleanup-old-server"
  (before-each
    (spy-on 'eca-process--running-commands :and-return-value nil))

  (it "deletes the older versions no process runs"
    (eca-process-test--with-install-dir
      (let ((old (eca-process-test--install "0.1.0"))
            (binary (eca-process-test--install "0.2.0")))
        (eca-process-test--set-current "0.2.0")
        (eca-process--cleanup-old-server)
        (expect (file-exists-p (file-name-directory old)) :to-be nil)
        (expect (file-exists-p binary) :to-be t))))

  (it "keeps an older version a process runs, as GNU/Linux tells it"
    (eca-process-test--with-install-dir
      (let ((old (eca-process-test--install "0.1.0")))
        (eca-process-test--install "0.2.0")
        (eca-process-test--set-current "0.2.0")
        (spy-on 'eca-process--running-commands
                :and-return-value
                (list (concat (eca-process-test--linux-escape old) " server")))
        (eca-process--cleanup-old-server)
        (expect (file-exists-p old) :to-be t))))

  (it "keeps an older version a process runs, as macOS tells it"
    (eca-process-test--with-install-dir
      (let ((old (eca-process-test--install "0.1.0")))
        (eca-process-test--install "0.2.0")
        (eca-process-test--set-current "0.2.0")
        (spy-on 'eca-process--running-commands
                :and-return-value (list (concat old " server")))
        (eca-process--cleanup-old-server)
        (expect (file-exists-p old) :to-be t))))

  (it "keeps every version while a process runs the install path"
    (eca-process-test--with-install-dir
      (let ((old (eca-process-test--install "0.1.0")))
        (eca-process-test--install "0.2.0")
        (eca-process-test--set-current "0.2.0")
        (spy-on 'eca-process--running-commands
                :and-return-value
                (list (concat eca-server-install-path " server")))
        (eca-process--cleanup-old-server)
        (expect (file-exists-p old) :to-be t))))

  (it "keeps the versions newer than the installed one"
    (eca-process-test--with-install-dir
      (let ((newer (eca-process-test--install "0.3.0")))
        (eca-process-test--install "0.2.0")
        (eca-process-test--set-current "0.2.0")
        (eca-process--cleanup-old-server)
        (expect (file-exists-p newer) :to-be t))))

  (it "keeps the older versions until the installed one has its binary"
    (eca-process-test--with-install-dir
      (let ((old (eca-process-test--install "0.1.0")))
        (eca-process-test--set-current "0.2.0")
        (eca-process--cleanup-old-server)
        (expect (file-exists-p old) :to-be t))))

  (it "deletes the .old binary of former updates no process runs"
    (eca-process-test--with-install-dir
      (let ((legacy-old (concat eca-server-install-path ".old")))
        (write-region "" nil legacy-old nil 'silent)
        (eca-process--cleanup-old-server)
        (expect (file-exists-p legacy-old) :to-be nil))))

  (it "keeps the .old binary while a process runs the install path"
    (eca-process-test--with-install-dir
      (let ((legacy-old (concat eca-server-install-path ".old")))
        (write-region "" nil legacy-old nil 'silent)
        ;; It ran the install path, before an update renamed it.
        (spy-on 'eca-process--running-commands
                :and-return-value
                (list (concat eca-server-install-path " server")))
        (eca-process--cleanup-old-server)
        (expect (file-exists-p legacy-old) :to-be t))))

  (it "points the install path at the installed version"
    (assume (eca-process--link-server-p) "No link on MS-Windows")
    (eca-process-test--with-install-dir
      (let ((binary (eca-process-test--install "0.2.0")))
        (eca-process-test--set-current "0.2.0")
        (write-region "legacy" nil eca-server-install-path nil 'silent)
        (eca-process--cleanup-old-server)
        (expect (eca-process--same-file-p eca-server-install-path binary)
                :to-be-truthy)
        (expect (f-read eca-server-install-path) :to-equal "0.2.0"))))

  (it "leaves the install path and the installed version alone without links"
    ;; As on MS-Windows, where renaming the temporary link moved the
    ;; binary it pointed to over the install path.
    (spy-on 'eca-process--link-server-p :and-return-value nil)
    (eca-process-test--with-install-dir
      (let ((old (eca-process-test--install "0.1.0"))
            (binary (eca-process-test--install "0.2.0")))
        (eca-process-test--set-current "0.2.0")
        (write-region "legacy" nil eca-server-install-path nil 'silent)
        (eca-process--cleanup-old-server)
        (expect (file-exists-p (file-name-directory old)) :to-be nil)
        (expect (f-read binary) :to-equal "0.2.0")
        (expect (f-read eca-server-install-path) :to-equal "legacy")
        (expect (file-symlink-p eca-server-install-path) :to-be nil)
        (spy-calls-reset 'eca-process--running-commands)
        (eca-process--cleanup-old-server)
        (expect 'eca-process--running-commands :not :to-have-been-called))))

  (it "keeps a binary at the install path that a process runs"
    (eca-process-test--with-install-dir
      (eca-process-test--install "0.2.0")
      (eca-process-test--set-current "0.2.0")
      (write-region "legacy" nil eca-server-install-path nil 'silent)
      (spy-on 'eca-process--running-commands
              :and-return-value
              (list (concat eca-server-install-path " server")))
      (eca-process--cleanup-old-server)
      (expect (file-symlink-p eca-server-install-path) :to-be nil)
      (expect (f-read eca-server-install-path) :to-equal "legacy")))

  (it "lists no process when there is nothing to delete"
    (eca-process-test--with-install-dir
      (eca-process-test--install "0.2.0")
      (eca-process-test--set-current "0.2.0")
      (eca-process--cleanup-old-server)
      (spy-calls-reset 'eca-process--running-commands)
      (eca-process--cleanup-old-server)
      (expect 'eca-process--running-commands :not :to-have-been-called)))

  (it "deletes the files of downloads abandoned over an hour ago"
    (eca-process-test--with-install-dir
      (let* ((dir (file-name-directory eca-server-install-path))
             (stale (expand-file-name ".download-stale" dir))
             (recent (expand-file-name ".download-recent" dir))
             (legacy-zip (concat eca-server-install-path ".zip")))
        (make-directory stale)
        (make-directory recent)
        (write-region "" nil legacy-zip nil 'silent)
        (dolist (file (list stale legacy-zip))
          (set-file-times file (time-subtract nil 7200)))
        (eca-process--cleanup-old-server)
        (expect (file-exists-p stale) :to-be nil)
        (expect (file-exists-p legacy-zip) :to-be nil)
        (expect (file-exists-p recent) :to-be t)))))

(describe "eca-process--schedule-cleanup"
  (before-each
    (setq eca-process--cleanup-timer nil)
    (spy-on 'eca-process--cleanup-old-server)
    (spy-on 'run-with-idle-timer
            :and-call-fake (lambda (&rest _) (timer-create))))

  (after-each
    (setq eca-process--cleanup-timer nil))

  (it "cleans up once idle, once for the requests until then"
    (eca-process--schedule-cleanup)
    (eca-process--schedule-cleanup)
    (expect (spy-calls-count 'run-with-idle-timer) :to-equal 1)
    (funcall (nth 2 (spy-calls-args-for 'run-with-idle-timer 0)))
    (expect 'eca-process--cleanup-old-server :to-have-been-called)
    (eca-process--schedule-cleanup)
    (expect (spy-calls-count 'run-with-idle-timer) :to-equal 2)))

(describe "eca-process--uninstall-server"
  (it "removes the versions, the link, former files and the version file"
    (eca-process-test--with-install-dir
      (spy-on 'eca-process--running-commands :and-return-value nil)
      (let ((binary (eca-process-test--install "0.2.0")))
        (eca-process-test--set-current "0.2.0")
        (eca-process--link-server binary nil)
        (write-region "" nil (concat eca-server-install-path ".old") nil 'silent)
        (eca-process--uninstall-server)
        (expect (file-exists-p (eca-process--server-versions-dir)) :to-be nil)
        (expect (or (file-exists-p eca-server-install-path)
                    (file-symlink-p eca-server-install-path))
                :to-be nil)
        (expect (file-exists-p (concat eca-server-install-path ".old"))
                :to-be nil)
        (expect (file-exists-p eca-server-version-file-path) :to-be nil))))

  (it "removes nothing while a process runs one of its binaries"
    (eca-process-test--with-install-dir
      (let ((binary (eca-process-test--install "0.2.0")))
        (eca-process-test--set-current "0.2.0")
        (spy-on 'eca-process--running-commands
                :and-return-value (list (concat binary " server")))
        (expect (eca-process--uninstall-server) :to-throw 'user-error)
        (expect (file-exists-p binary) :to-be t)
        (expect (file-exists-p eca-server-version-file-path) :to-be t)))))

(describe "eca-install-server"
  (before-each
    (spy-on 'eca-process--download-server)
    (spy-on 'eca-process--get-latest-server-version :and-return-value "0.2.0"))

  (it "installs again a version no process runs"
    (eca-process-test--with-install-dir
      (spy-on 'eca-process--running-commands :and-return-value nil)
      (let ((binary (eca-process-test--install "0.2.0")))
        (eca-install-server)
        (expect (file-exists-p binary) :to-be nil)
        (expect (nth 1 (spy-calls-args-for 'eca-process--download-server 0))
                :to-equal "0.2.0"))))

  (it "refuses to install again a version a process runs"
    (eca-process-test--with-install-dir
      (let ((binary (eca-process-test--install "0.2.0")))
        (spy-on 'eca-process--running-commands
                :and-return-value (list (concat binary " server")))
        (expect (eca-install-server) :to-throw 'user-error)
        (expect (file-exists-p binary) :to-be t)
        (expect 'eca-process--download-server :not :to-have-been-called)))))

(provide 'eca-process-test)
;;; eca-process-test.el ends here

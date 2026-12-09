;;; eca-process.el --- ECA (Editor Code Assistant) process -*- lexical-binding: t; -*-
;; Copyright (C) 2025 Eric Dallo
;;
;; SPDX-License-Identifier: Apache-2.0
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  The ECA (Editor Code Assistant) process.
;;
;;; Code:

(require 's)
(require 'f)

(require 'eca-util)
(require 'eca-api)

(defvar tramp-use-ssh-controlmaster-options)
(defvar tramp-ssh-controlmaster-options)

(defcustom eca-custom-command nil
  "The eca server command.
If not provided, download and start eca automatically."
  :group 'eca
  :risky t
  :type '(repeat string))

(defcustom eca-extra-args '()
  "The extra args to pass to eca server command."
  :group 'eca
  :risky t
  :type '(repeat string))

(defcustom eca-process-wrapper-function nil
  "Optional function to wrap the eca server command before launch.
When non-nil, called with two arguments: COMMAND (list of strings,
already including `eca-extra-args') and ROOTS (list of absolute
workspace folder paths).  Must return a list of strings to be
passed to `make-process'.

Useful for running ECA inside a sandbox like firejail, bubblewrap,
or jai, optionally whitelisting workspace roots at startup.  See
the README's \"Sandboxing\" section for examples."
  :group 'eca
  :risky t
  :type '(choice (const nil) function))

(defcustom eca-server-download-method 'url-retrieve
  "The method to use to download eca server binary.
Some Emacs versions / distributions have issues with
curl blocking Emacs, but `url-retrieve' should be always async.
Test different options if facing issues."
  :group 'eca
  :type '(choice
          (const :tag "Async url-retrieve" url-retrieve)
          (const :tag "Curl" curl)))

(defcustom eca-server-download-url nil
  "The custom URL to download eca server."
  :group 'eca
  :type 'string)

(defcustom eca-server-fetch-timeout 20
  "Seconds before a GitHub fetch is considered stuck.
Used as curl `--max-time' when fetching the releases list and as
curl `--connect-timeout' when downloading the server binary, so an
unreachable GitHub (e.g. an outage) cannot block Emacs for long."
  :group 'eca
  :type 'integer)

(defcustom eca-server-fetch-retries 2
  "How many times curl retries transient GitHub failures.
Applied via curl `--retry' to the releases list fetch and to server
binary downloads when `eca-server-download-method' is `curl'.  When
all attempts fail, eca falls back to the already installed server
binary if available."
  :group 'eca
  :type 'integer)

(defcustom eca-server-install-path
  (f-join (expand-file-name
           (locate-user-emacs-file "eca"))
          (if (eq system-type 'windows-nt)
              "eca.exe"
            "eca"))
  "Path to the eca server binary.
Each downloaded version gets its own directory, `versions/VERSION/'
next to this path, which ECA starts it from and deletes once no
process runs it anymore.  This path then links to the binary of the
version installed last, where the file system allows it, except on
MS-Windows."
  :risky t
  :type 'file
  :group 'eca)

(defcustom eca-server-version-file-path
  (f-join (expand-file-name
           (locate-user-emacs-file "eca"))
          "eca-version")
  "File in which eca version will be."
  :risky t
  :type 'string
  :group 'eca)

(defconst eca-ext-pwsh-script "pwsh -noprofile -noninteractive \
-nologo -ex bypass -c Expand-Archive -Path '%s' -DestinationPath '%s'"
  "Pwsh script to unzip file.")

(defconst eca-ext-powershell-script "powershell -noprofile -noninteractive \
-nologo -ex bypass -command Expand-Archive -path '%s' -dest '%s'"
  "Powershell script to unzip file.")

(defconst eca-ext-unzip-script "bash -c 'mkdir -p \"$ECA_UNZIP_DEST\" && unzip -qq -o \"$ECA_UNZIP_ARCHIVE\" -d \"$ECA_UNZIP_DEST\"'"
  "Unzip script to unzip file.
Reads the paths from the environment, so that any character in them
is safe, see `eca-unzip-script'.")

(defconst eca-ext-ark-script "bash -c 'mkdir -p \"$ECA_UNZIP_DEST\" && ark -b -o \"$ECA_UNZIP_DEST\" \"$ECA_UNZIP_ARCHIVE\"'"
  "Ark script to unzip file.
Reads the paths from the environment, so that any character in them
is safe, see `eca-unzip-script'.")

(defcustom eca-unzip-script (lambda ()
                              (cond ((and (eq system-type 'windows-nt)
                                          (executable-find "pwsh"))
                                     eca-ext-pwsh-script)
                                    ((and (eq system-type 'windows-nt)
                                          (executable-find "powershell"))
                                     eca-ext-powershell-script)
                                    ((executable-find "unzip") eca-ext-unzip-script)
                                    ((executable-find "pwsh") eca-ext-pwsh-script)
                                    ((executable-find "ark") eca-ext-ark-script)
                                    (t nil)))
  "The script to unzip downloaded eca server.
A function returning a shell command, formatted with the archive and
the directory to extract it to, unquoted.  The command can also read
them from the environment variables ECA_UNZIP_ARCHIVE and
ECA_UNZIP_DEST, and quote them there, as the built-in ones do."
  :group 'eca
  :type 'string)

(defcustom eca-min-gc-cons-threshold (* 100 1024 1024)
  "Temporarily increase GC threshold during heavy message processing.
If current `gc-cons-threshold` is lower use that on filter server messages.'"
  :type 'integer
  :group 'eca)

(defcustom eca-process-stderr-max-size (* 10 1024 1024)
  "Maximum size, in characters, of the eca server stderr buffer.
Past it, the oldest lines of the log are dropped.  A server logging
at debug level, e.g. with \"--log-level debug\" in `eca-extra-args',
writes there each request it sends, which can add up to gigabytes
over a long session.  nil keeps the whole log."
  :group 'eca
  :type '(choice (const :tag "Unlimited" nil)
                 (integer :tag "Characters")))

(defun eca-process--buffer-name (session)
  "Return the process buffer name for SESSION."
  (format "<eca[%s]:%s>"
          (eca--session-project-name session)
          (eca--session-id session)))

(defun eca-process--stderr-buffer-name (session)
  "Return the stderr buffer name for SESSION."
  (format "<eca:stderr[%s]:%s>"
          (eca--session-project-name session)
          (eca--session-id session)))

(defconst eca-process--nrepl-port-regexp "started on port \\([0-9]+\\)"
  "Matches the line where the server logs the port of its nREPL.")

(defvar-local eca-process--stderr-closed nil
  "Non-nil in the stderr buffer of a closed session.")
(put 'eca-process--stderr-closed 'permanent-local t)

(defvar-local eca-process--stderr-trimmed-nrepl-port nil
  "The nREPL port logged in lines since trimmed from this buffer.")
(put 'eca-process--stderr-trimmed-nrepl-port 'permanent-local t)

(defvar-local eca-process--stderr-trim-timer nil
  "The timer that trims this stderr buffer, while one is pending.")

(defun eca-process--stderr-buffer (session)
  "Return the buffer logging the stderr of SESSION's server.
It has no undo: a log only grows, and recording its changes would
copy each line dropped or erased into the undo list.  It keeps
within `eca-process-stderr-max-size'."
  (let ((buffer (get-buffer-create (eca-process--stderr-buffer-name session))))
    (with-current-buffer buffer
      (buffer-disable-undo)
      (add-hook 'after-change-functions
                #'eca-process--stderr-after-change nil t))
    buffer))

(defun eca-process--stderr-after-change (&rest _)
  "Schedule trimming the current stderr buffer once it gets too big.
From a timer: the process filter inserting the output expects the
text before it to stay put until it's done."
  (when (and eca-process-stderr-max-size
             (> (buffer-size) eca-process-stderr-max-size)
             (not eca-process--stderr-trim-timer))
    (setq eca-process--stderr-trim-timer
          (run-at-time 0 nil #'eca-process--trim-stderr (current-buffer)))))
(put 'eca-process--stderr-after-change 'permanent-local-hook t)

(defun eca-process--trim-stderr (buffer)
  "Drop the oldest lines of stderr BUFFER once past its maximum size.
Keeps the newest four fifths of `eca-process-stderr-max-size', from
a line start, so that it trims once per fifth of the limit logged
rather than at each line.  Remembers the nREPL port the dropped
lines log, for `eca-debug-nrepl-connect'."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq eca-process--stderr-trim-timer nil)
      (when (and eca-process-stderr-max-size
                 (> (buffer-size) eca-process-stderr-max-size))
        (save-excursion
          (save-restriction
            (widen)
            (let* ((keep (max 0 (/ (* eca-process-stderr-max-size 4) 5)))
                   (cut (max (point-min) (- (point-max) keep)))
                   (inhibit-read-only t))
              (goto-char cut)
              ;; From a line start, unless the last line alone is longer.
              (when (and (not (bolp))
                         (search-forward "\n" nil t)
                         (< (point) (point-max)))
                (setq cut (point)))
              (unless eca-process--stderr-trimmed-nrepl-port
                (goto-char (point-min))
                (when (re-search-forward eca-process--nrepl-port-regexp cut t)
                  (setq eca-process--stderr-trimmed-nrepl-port
                        (string-to-number (match-string 1)))))
              (delete-region (point-min) cut))))))))

(defun eca-process--stderr-nrepl-port ()
  "Return the nREPL port the current stderr buffer logged, or nil.
The first one logged: in lines since trimmed, if any, else in the
buffer."
  (or eca-process--stderr-trimmed-nrepl-port
      (save-excursion
        (goto-char (point-min))
        (when (re-search-forward eca-process--nrepl-port-regexp nil t)
          (string-to-number (match-string 1))))))

(defun eca-process--close-stderr-buffer (buffer)
  "Keep the stderr BUFFER of a closed session, killing older ones.
Renames it with a :closed suffix.  Only the stderr of the session
closed last is kept: this kills the stderr buffers of the sessions
closed before.  Does nothing when BUFFER is already closed."
  (when (and (buffer-live-p buffer)
             (not (buffer-local-value 'eca-process--stderr-closed buffer)))
    (with-current-buffer buffer
      (rename-buffer (concat (buffer-name) ":closed") t)
      (setq-local mode-line-format '("*Closed session*"))
      (setq eca-process--stderr-closed t))
    (dolist (other (buffer-list))
      (when (and (not (eq other buffer))
                 (buffer-local-value 'eca-process--stderr-closed other))
        (kill-buffer other)))))

(defcustom eca-server-releases-cache-ttl 3600
  "Time-to-live (seconds) for the cached eca server releases list.
Once expired, the next call that needs the releases list will refetch
from the GitHub API.  Set to nil to disable expiry (legacy behavior:
cache lives until Emacs is restarted).  Set to 0 to always refetch.
This affects update detection at session start and on `eca-restart',
so longer-running Emacs sessions can still pick up newer eca releases.
See also `eca-server-check-updates'."
  :type '(choice (const :tag "Never expire" nil)
                 (integer :tag "Seconds"))
  :group 'eca)

(defvar eca-process--releases-cache nil
  "Cached parsed releases list from GitHub API.
When non-nil, a cons cell of (FETCH-TIME . RELEASES) where FETCH-TIME
is the value of `float-time' when RELEASES was last fetched.  Honored
together with `eca-server-releases-cache-ttl' by
`eca-process--fetch-releases'.")

(defconst eca-process--releases-failure-cooldown 60
  "Seconds to wait before retrying a failed releases fetch.")

(defvar eca-process--releases-fetch-failed-at nil
  "Value of `float-time' when the last releases fetch failed, or nil.
While within `eca-process--releases-failure-cooldown' seconds of it,
`eca-process--fetch-releases' skips the network and returns any stale
cached value, so repeated eca starts during a GitHub outage stay
fast.")

(cl-defun eca--curl-download-file (&key url path on-done on-error)
  "Downloads a file from URL to PATH shelling out to system with curl.
Retries transient failures `eca-server-fetch-retries' times, bounding
the connection phase by `eca-server-fetch-timeout' seconds.
Calls ON-DONE when done.  On failure calls ON-ERROR with the error
when provided, otherwise signals it."
  (condition-case err
      (let ((curl-cmd (or (executable-find "curl")
                          (executable-find "curl.exe"))))
        (unless curl-cmd
          (error "Curl not found.  Please install curl or customize eca-custom-command"))
        (let ((exit-code (shell-command (format "%s -L -s -S -f --connect-timeout %d --retry %d -o %s %s"
                                                (shell-quote-argument curl-cmd)
                                                eca-server-fetch-timeout
                                                eca-server-fetch-retries
                                                (shell-quote-argument path)
                                                (shell-quote-argument url)))))
          (unless (= exit-code 0)
            (error "Curl failed with exit code %d" exit-code)))
        (funcall on-done))
    (error (if on-error
               (funcall on-error err)
             (signal (car err) (cdr err))))))

(cl-defun eca--url-retrieve-download-file (&key url path on-done on-error)
  "Downloads async a file from URL to PATH via `url-retrieve'.
Calls ON-DONE when done.  On failure calls ON-ERROR with the error
when provided, otherwise signals it.
Workaround for `url-copy-file` that has issues with macos async threads.
https://github.com/emacs-lsp/lsp-mode/issues/4746#issuecomment-2957183423"
  (url-retrieve
   url
   (lambda (status)
     (let ((resp-buf (current-buffer)))
       (unwind-protect
           (condition-case err
               (progn
                 (when-let* ((error-data (plist-get status :error)))
                   (error "%s" error-data))
                 (let ((coding-system-for-write 'binary)
                       (buffer-file-coding-system 'binary))
                   (goto-char (point-min))
                   (unless (re-search-forward "\r?\n\r?\n" nil t)
                     (error "Failed to parse HTTP response for download"))
                   (write-region (point) (point-max) path nil 'silent)
                   (funcall on-done)))
             (error (if on-error
                        (funcall on-error err)
                      (signal (car err) (cdr err)))))
         (ignore-errors (kill-buffer resp-buf)))))
   nil
   t))

(defun eca--curl-download-string (url)
  "Download content from URL as a string, shelling out to curl.
Bounded by `eca-server-fetch-timeout' seconds and retried up to
`eca-server-fetch-retries' times so an unreachable GitHub cannot
hang Emacs.  Signals an error when the download fails."
  (let ((curl-cmd (or (executable-find "curl")
                      (executable-find "curl.exe"))))
    (unless curl-cmd
      (error "Curl not found.  Please install curl or customize eca-custom-command"))
    (with-temp-buffer
      (let ((exit-code (call-process curl-cmd nil (list (current-buffer) nil) nil
                                     "-L" "-s" "-f"
                                     "--max-time" (number-to-string eca-server-fetch-timeout)
                                     "--retry" (number-to-string eca-server-fetch-retries)
                                     url)))
        (unless (and (numberp exit-code) (zerop exit-code))
          (error "Curl failed to download from %s (exit %s)" url exit-code))
        (when (zerop (buffer-size))
          (error "Curl returned an empty response from %s" url))
        (buffer-string)))))

(defconst eca-process--releases-url "https://api.github.com/repos/editor-code-assistant/eca/releases"
  "Github url for retrieving json files with infos about release binaries.")

(defun eca-process--releases-cache-valid-p ()
  "Return non-nil if `eca-process--releases-cache' is fresh enough.
Honors `eca-server-releases-cache-ttl': when nil any cached entry is
considered valid; when 0 the cache is always considered stale."
  (when (consp eca-process--releases-cache)
    (let ((ttl eca-server-releases-cache-ttl)
          (fetched-at (car eca-process--releases-cache)))
      (cond
       ((null ttl) t)
       ((and (numberp ttl) (<= ttl 0)) nil)
       ((numberp fetched-at)
        (< (- (float-time) fetched-at) ttl))
       (t nil)))))

(defun eca-process--fetch-releases ()
  "Return cached releases list, fetching from GitHub if needed.
Refetches when the cache is empty or has expired per
`eca-server-releases-cache-ttl'.  On fetch failure, any previously
cached value is preserved and returned, and further fetch attempts
are skipped for `eca-process--releases-failure-cooldown' seconds."
  (cond
   ((eca-process--releases-cache-valid-p)
    (cdr eca-process--releases-cache))
   ((and eca-process--releases-fetch-failed-at
         (< (- (float-time) eca-process--releases-fetch-failed-at)
            eca-process--releases-failure-cooldown))
    (cdr-safe eca-process--releases-cache))
   (t
    (condition-case err
        (let* ((coding-system-for-read 'utf-8)
               (json-string
                (eca--curl-download-string
                 eca-process--releases-url))
               (releases (with-temp-buffer
                           (insert json-string)
                           (goto-char (point-min))
                           (eca-api--json-read-buffer))))
          ;; Guard against non-release payloads (e.g. a rate-limit
          ;; JSON object) poisoning the cache.
          (unless (and (or (vectorp releases) (proper-list-p releases))
                       (> (length releases) 0)
                       (plist-get (elt releases 0) :tag_name))
            (error "Unexpected releases payload"))
          (setq eca-process--releases-fetch-failed-at nil)
          (setq eca-process--releases-cache
                (cons (float-time) releases))
          releases)
      (error
       (setq eca-process--releases-fetch-failed-at (float-time))
       (eca-warn "Failed to fetch releases: %s" err)
       (cdr-safe eca-process--releases-cache))))))

(defun eca-process--get-latest-server-version ()
  "Return the latest server version."
  (when-let* ((releases (eca-process--fetch-releases)))
    (plist-get (elt releases 0) :tag_name)))

(defun eca-process--get-property (property &optional version)
  "Retrieve PROPERTY for server binary VERSION.
When VERSION is nil, returns PROPERTY from the latest release."
  (when-let* ((releases (eca-process--fetch-releases)))
    (let ((props (if version
                     (seq-find (lambda (ver)
                                 (string-equal
                                  (plist-get ver :tag_name)
                                  version))
                               releases)
                   (elt releases 0))))
      (plist-get props property))))

(defun eca-process--get-current-server-version ()
  "Return the current version of installed server if available."
  (when (f-exists? eca-server-version-file-path)
    (let ((version (string-trim (f-read eca-server-version-file-path))))
      (unless (string-empty-p version)
        version))))

(defun eca-process--server-versions-dir ()
  "Return the directory with a subdirectory per installed eca version."
  (f-join (f-parent eca-server-install-path) "versions"))

(defun eca-process--server-path (version)
  "Return where the eca server binary of VERSION gets installed.
In its own directory, so that installing another version never moves
nor deletes the binary that servers of this one run."
  (f-join (eca-process--server-versions-dir) version
          (f-filename eca-server-install-path)))

(defun eca-process--link-target (link)
  "Return the file the symbolic LINK points to, or nil if not a link."
  (when-let* ((target (file-symlink-p link)))
    (expand-file-name target (file-name-directory link))))

(defun eca-process--installed-server-path ()
  "Return the path of the installed eca server binary, or nil.
That of the version in `eca-server-version-file-path', else the one
at `eca-server-install-path', where servers got installed before each
version had its own directory."
  (let ((binary (-some-> (eca-process--get-current-server-version)
                  (eca-process--server-path))))
    (cond
     ((and binary (f-exists? binary)) binary)
     ((f-exists? eca-server-install-path)
      (or (eca-process--link-target eca-server-install-path)
          eca-server-install-path)))))

(defun eca-process--running-commands ()
  "Return the command lines of the running processes.
Those this Emacs started, and the others the system tells, as on
GNU/Linux and macOS but not MS-Windows, which refuses to delete a
running binary anyway."
  ;; A remote `default-directory' would list the remote processes.
  (let ((default-directory temporary-file-directory))
    (append
     (delq nil (mapcar (lambda (process)
                         (let ((command (process-command process)))
                           (when (and (consp command)
                                      (process-live-p process))
                             (string-join command " "))))
                       (process-list)))
     (delq nil (mapcar (lambda (pid)
                         (alist-get 'args
                                    (ignore-errors (process-attributes pid))))
                       (ignore-errors (list-system-processes)))))))

(defun eca-process--runs-p (commands path)
  "Non-nil when one of COMMANDS runs PATH, a file or a directory name.
Matches PATH as written, as its true name, and escaped as GNU/Linux
writes the arguments of processes, whitespace and backslashes after a
backslash.  Matching more than needed only keeps a binary longer."
  (let* ((true (file-truename path))
         (names (delete-dups
                 (list path (if (directory-name-p path)
                                (file-name-as-directory true)
                              true))))
         (names (delete-dups
                 (append names
                         (mapcar (lambda (name)
                                   (replace-regexp-in-string
                                    "[[:space:]\\]" "\\\\\\&" name))
                                 names)))))
    (seq-some (lambda (command)
                (seq-some (lambda (name) (string-search name command))
                          names))
              commands)))

(defun eca-process--same-file-p (file other)
  "Non-nil when FILE and OTHER are the same file, as linked files are."
  (let ((attrs (file-attributes (file-truename file)))
        (other-attrs (file-attributes (file-truename other))))
    (and attrs other-attrs
         (equal (file-attribute-inode-number attrs)
                (file-attribute-inode-number other-attrs))
         (equal (file-attribute-device-number attrs)
                (file-attribute-device-number other-attrs)))))

(defun eca-process--link-server-p ()
  "Non-nil when `eca-server-install-path' links to the installed version.
Not on MS-Windows, where renaming a symbolic link moves its target,
and which refuses to delete a running binary anyway."
  (not (eq system-type 'windows-nt)))

(defun eca-process--link-server (binary commands)
  "Point `eca-server-install-path' at BINARY, when it can.
A symbolic link, else a hard link, so that what runs that path still
runs the installed server.  Keeps a binary there, as installed before
each version had its own directory, while one of COMMANDS runs it.
Does nothing unless `eca-process--link-server-p'."
  (let ((link eca-server-install-path))
    (unless (or (not (eca-process--link-server-p))
                (and (file-regular-p link)
                     (not (file-symlink-p link))
                     (eca-process--runs-p commands link)))
      (let ((temp (make-temp-name (concat link ".link-"))))
        (condition-case nil
            (progn
              (condition-case nil
                  (make-symbolic-link
                   (file-relative-name binary (f-parent link)) temp)
                (file-error (add-name-to-file binary temp)))
              (rename-file temp link t))
          (file-error (ignore-errors (delete-file temp))))))))

(defun eca-process--old-version-dirs (current)
  "Return the directories of the installed versions older than CURRENT.
Not the newer ones: another Emacs may be installing them."
  (let ((dir (eca-process--server-versions-dir)))
    (when (and current (file-directory-p dir))
      (seq-filter (lambda (version-dir)
                    (and (file-directory-p version-dir)
                         (string-version-lessp (f-filename version-dir)
                                               current)))
                  (directory-files dir t directory-files-no-dot-files-regexp
                                   t)))))

(defconst eca-process--stage-prefix ".download-"
  "Prefix of the directories servers download and extract in.")

(defconst eca-process--stale-download-seconds 3600
  "Seconds after which the files of a download count as abandoned.")

(defun eca-process--delete-stale-downloads ()
  "Delete what downloads left behind over an hour ago.
Their stage directories, and the archive and extraction directory of
downloads from before each version had its own directory.  Recent ones
may belong to a download still running in another Emacs."
  (let* ((dir (f-parent eca-server-install-path))
         (leftovers (append
                     (when (file-directory-p dir)
                       (directory-files
                        dir t (concat "\\`"
                                      (regexp-quote eca-process--stage-prefix))
                        t))
                     (list (concat eca-server-install-path ".zip")
                           (concat dir "-temp")))))
    (dolist (file leftovers)
      (when-let* ((attrs (file-attributes file)))
        (when (time-less-p (time-add (file-attribute-modification-time attrs)
                                     eca-process--stale-download-seconds)
                           nil)
          (ignore-errors
            (if (eq t (file-attribute-type attrs))
                (delete-directory file t)
              (delete-file file))))))))

(defun eca-process--find-extracted-binary (temp-dir name)
  "Find extracted binary NAME in TEMP-DIR.
On Windows, handle .exe extension mismatch:
try alternate name with or without .exe."
  (let ((primary (f-join temp-dir name)))
    (if (f-exists? primary)
        primary
      (when (eq system-type 'windows-nt)
        (let ((alt (if (string-suffix-p ".exe" name)
                       (f-join temp-dir
                               (file-name-sans-extension name))
                     (f-join temp-dir
                             (concat name ".exe")))))
          (when (f-exists? alt) alt))))))

(defun eca-process--cleanup-old-server ()
  "Delete the eca server binaries no process runs anymore.
Those of the versions older than the installed one, once it is.
Each version has its own directory, which stays while a process runs
its binary: on macOS, a process running a deleted binary can lose
access to files, see #355.  Also the binary updates left as `.old'
before each version had its own directory, and stale downloads.
Points `eca-server-install-path' at the installed version, too.

Lists the processes only when there is something to delete, as it
takes a tenth of a second, see `eca-process--running-commands'."
  (let* ((current (eca-process--get-current-server-version))
         (binary (and current (eca-process--server-path current)))
         (binary (and binary (f-exists? binary) binary))
         ;; Never the binaries of the only version installed.
         (old-dirs (and binary (eca-process--old-version-dirs current)))
         (legacy-old (concat eca-server-install-path ".old"))
         (relink (and binary
                      (eca-process--link-server-p)
                      (not (eca-process--same-file-p eca-server-install-path
                                                     binary)))))
    (when (or old-dirs relink (file-exists-p legacy-old))
      (let ((commands (eca-process--running-commands)))
        (when relink
          (eca-process--link-server binary commands))
        ;; What runs `eca-server-install-path' may run any version.
        (unless (eca-process--runs-p commands eca-server-install-path)
          (when (file-exists-p legacy-old)
            (ignore-errors (delete-file legacy-old)))
          (let ((linked (eca-process--link-target eca-server-install-path)))
            (dolist (dir old-dirs)
              (unless (or (eca-process--runs-p commands
                                               (file-name-as-directory dir))
                          (and linked (file-in-directory-p linked dir)))
                ;; MS-Windows refuses while a process runs it.
                (ignore-errors (delete-directory dir t))))))))
    (eca-process--delete-stale-downloads)))

(defvar eca-process--cleanup-timer nil
  "Idle timer of the pending `eca-process--cleanup-old-server', if any.")

(defun eca-process--schedule-cleanup ()
  "Run `eca-process--cleanup-old-server' once Emacs is idle.
Starting and stopping servers, which may leave old versions unused,
don't have to wait for it to list the processes."
  (unless (timerp eca-process--cleanup-timer)
    (setq eca-process--cleanup-timer
          (run-with-idle-timer
           1 nil
           (lambda ()
             (setq eca-process--cleanup-timer nil)
             (with-demoted-errors "ECA :: Failed to delete old servers: %S"
               (eca-process--cleanup-old-server)))))))

(defun eca-process--uninstall-server ()
  "Remove downloaded server.
Signals an error, removing nothing, while a process runs it: on macOS
a process running a deleted binary loses access to files."
  (let ((commands (eca-process--running-commands)))
    ;; What runs the `.old' binary ran `eca-server-install-path'.
    (when (or (eca-process--runs-p
               commands
               (file-name-as-directory (eca-process--server-versions-dir)))
              (eca-process--runs-p commands eca-server-install-path))
      (user-error "ECA servers installed in %s still run, stop them first"
                  (f-parent eca-server-install-path)))
    (dolist (file (list (eca-process--server-versions-dir)
                        eca-server-install-path
                        (concat eca-server-install-path ".old")
                        (concat eca-server-install-path ".zip")
                        eca-server-version-file-path))
      (when (or (file-exists-p file) (file-symlink-p file))
        (f-delete file t)))))

(defun eca-process--download-url (version)
  "Return the server download url for VERSION."
  (or eca-server-download-url
      (format "https://github.com/editor-code-assistant/eca/releases/download/%s/eca-native-%s.zip"
              version
              (let ((arch (car (split-string system-configuration "-"))))
                (pcase system-type
                  ('gnu/linux (cond
                               ((string= "x86_64" arch) "static-linux-amd64")
                               (t (concat "linux-" arch))))
                  ('darwin (concat "macos-"
                                   (cond
                                    ((string= "x86_64" arch) "amd64")
                                    (t arch))))
                  ('windows-nt "windows-amd64"))))))

(defun eca-process--get-file-sha256 (file)
  "Compute and return the SHA256 hash of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (secure-hash 'sha256 (current-buffer))))

(defun eca-process--check-sha256 (download-path url version)
  "Check sha256 checksum of archive at DOWNLOAD-PATH.
The archive should be retrieved from URL and have
the given VERSION."
  (if-let* ((asset (seq-find
                    (lambda (asset)
                      (let ((asset-url (plist-get asset :browser_download_url)))
                        (and (stringp asset-url)
                             (string-equal url asset-url))))
                    (eca-process--get-property :assets version)))
            (digest (plist-get asset :digest))
            (sha256 (and (stringp digest)
                         (string-match "sha256:" digest)
                         (substring digest (match-end 0)))))
      (unless (string-equal
               sha256
               (eca-process--get-file-sha256 download-path))
        (error "The downloaded archive for the eca binary is corrupted"))
    (eca-warn "Cannot retrieve sha256 for the eca binary archive, skipping checksum verification")))

(defun eca-process--download-server (on-downloaded version &optional on-error)
  "Download eca server of VERSION calling ON-DOWNLOADED when success.
On failure calls ON-ERROR with the error when provided (at most
once, even for errors in async download callbacks), otherwise just
reports the error.  An error of ON-DOWNLOADED gets reported, not
passed to ON-ERROR, as it's no download error.

VERSION goes in its own directory, see `eca-process--server-path',
which leaves the binaries of the other versions in place for the
servers running them.  Downloads and extracts in a directory of its
own, so that downloads running at once don't mix up their files.
Keeps VERSION as is when installed already, e.g. by such a download:
a server may run it."
  (let* ((url (eca-process--download-url version))
         (dir (f-parent eca-server-install-path))
         (stage nil)
         (done nil)
         (fail-fn (lambda (err)
                    (unless done
                      (setq done t)
                      (when stage
                        (ignore-errors (delete-directory stage t)))
                      (if on-error
                          (funcall on-error err)
                        (eca-error "Failed to download eca server %s" err))))))
    (condition-case err
        (let ((download-fn (pcase eca-server-download-method
                             ('url-retrieve #'eca--url-retrieve-download-file)
                             ('curl #'eca--curl-download-file)
                             (_ (error "Unknown download method '%s' for eca-server-download-method"
                                       eca-server-download-method)))))
          (mkdir dir t)
          (setq stage (make-temp-file (f-join dir eca-process--stage-prefix) t))
          (let ((zip (f-join stage "eca.zip")))
            (eca-info "Downloading eca server from %s to %s..." url zip)
            (funcall
             download-fn
             :url url
             :path zip
             :on-error fail-fn
             :on-done
             (lambda ()
               (if-let* ((err (condition-case err
                                  (ignore (eca-process--install-server
                                           zip url version stage))
                                (error err))))
                   (funcall fail-fn err)
                 (setq done t)
                 (ignore-errors (delete-directory stage t))
                 ;; Not a download error, and the download functions
                 ;; would pass it to `fail-fn'.
                 (condition-case err
                     (funcall on-downloaded)
                   (error (eca-error "%s" (error-message-string err)))))))))
      (error (funcall fail-fn err)))))

(defun eca-process--install-server (zip url version stage)
  "Install eca server VERSION from archive ZIP, downloaded from URL.
Extracts it in STAGE, on the file system of the installed versions,
so that it moves to the directory of VERSION in one step: nothing
ever sees a partial binary there."
  (eca-info "Downloaded eca. Checking sha256...")
  (eca-process--check-sha256 zip url version)
  (eca-info "Unzipping eca...")
  (unless (and eca-unzip-script (funcall eca-unzip-script))
    (error "Unable to find `unzip' or `powershell' on the path, please customize `eca-unzip-script'"))
  (let ((extract-dir (f-join stage "extract"))
        (binary (eca-process--server-path version)))
    (mkdir extract-dir t)
    (let ((process-environment
           (append (list (concat "ECA_UNZIP_ARCHIVE=" zip)
                         (concat "ECA_UNZIP_DEST=" extract-dir))
                   process-environment))
          ;; Local, even when installing from a remote buffer.
          (default-directory (file-name-as-directory stage)))
      (shell-command (format (funcall eca-unzip-script) zip extract-dir)))
    (let ((new-binary (eca-process--find-extracted-binary
                       extract-dir (f-filename binary))))
      (unless new-binary
        (error "Expected binary not found after extraction: %s"
               (f-join extract-dir (f-filename binary))))
      (set-file-modes new-binary #o0700)
      (mkdir (f-parent binary) t)
      ;; Never replace an installed binary: a server may run it.
      (condition-case nil
          (rename-file new-binary binary)
        (file-already-exists
         (eca-info "eca %s was installed already, keeping it" version))))
    (f-write-text version 'utf-8 eca-server-version-file-path)
    (with-demoted-errors "ECA :: Failed to delete old servers: %S"
      (eca-process--cleanup-old-server))
    (eca-info "Installed eca successfully!")))

(defun eca-process--server-command ()
  "Return the command to start server."
  (let ((system-command (executable-find "eca" (file-remote-p default-directory))))
    (cond
     (eca-custom-command (list :decision 'custom
                               :command eca-custom-command))

     (system-command
      (list :decision 'system
            :command (list system-command "server")))

     ((file-remote-p default-directory)
      (list :decision 'error-download
            :message "ECA not found on remote host. Install `eca` on the remote PATH or set `eca-custom-command` to the remote binary path. ECA does not auto-install over TRAMP."))

     (t
      (let ((installed (eca-process--installed-server-path))
            (current (eca-process--get-current-server-version))
            (latest (eca-process--get-latest-server-version)))
        (cond
         ((and (not installed) (not latest))
          (list :decision 'error-download
                :message "Could not fetch latest version of eca. Please check your internet connection and try again. You can also download eca manually and set the path via eca-custom-command variable"))

         ((and installed
               (or (null latest) ;; cannot check for updates, use installed binary.
                   (and current (not (string-version-lessp current latest)))))
          (list :decision 'already-installed
                :command (list installed "server")))

         ;; Outdated, or version file missing (e.g. interrupted
         ;; update): install the latest version, to get back to a
         ;; known one, or start the installed one if that fails.
         (t (list :decision 'download
                  :latest-version latest
                  :command (list (eca-process--server-path latest) "server")
                  :fallback-command (and installed
                                         (list installed "server"))))))))))

(defun eca-process--parse-header (s)
  "Parse string S as a ECA (KEY . VAL) header."
  (let ((pos (string-match "\:" s))
        key val)
    (unless pos
      (signal 'eca-invalid-header-name (list s)))
    (setq key (substring s 0 pos)
          val (s-trim-left (substring s (+ 1 pos))))
    (when (equal key "Content-Length")
      (cl-assert (cl-loop for c across val
                          when (or (> c ?9) (< c ?0)) return nil
                          finally return t)
                 nil (format "Invalid Content-Length value: %s" val)))
    (cons key val)))

(defun eca-process--make-filter (handle-msg)
  "Return a process filter function that parse JSON-RPC from stdout.
HANDLE-MSG is called for each complete message parsed.

The returned closure captures parsing state across invocations so that
messages larger than a single OS pipe read (e.g. large `write_file'
tool calls with full diffs) are reassembled correctly."
  (let (;; Persistent state across filter invocations:
        (leftovers nil)
        (body-length nil)
        (body-received 0)
        (body nil))
    (lambda (_proc raw-output)
      (let ((gc-cons-threshold (max gc-cons-threshold eca-min-gc-cons-threshold))
            chunk)
        (setf chunk (if (s-blank? leftovers)
                        (encode-coding-string raw-output 'utf-8-unix t)
                      (concat leftovers (encode-coding-string raw-output 'utf-8-unix t))))
        (setf leftovers nil)
        (let (messages)
          (while (not (s-blank? chunk))
            (if (not body-length)
                ;; Read headers
                (if-let* ((body-sep-pos (string-match-p "\r\n\r\n" chunk)))
                    ;; We've got all the headers, handle them all at once:
                    (setf body-length (let* ((headers (mapcar #'eca-process--parse-header
                                                              (split-string
                                                               (substring-no-properties chunk
                                                                                        (or (string-match-p "Content-Length" chunk)
                                                                                            (error "Unable to find Content-Length header"))
                                                                                        body-sep-pos)
                                                               "\r\n")))
                                             (content-length (cdr (assoc "Content-Length" headers))))
                                        (if content-length
                                            (string-to-number content-length)
                                          ;; This usually means either the server or our parser is
                                          ;; screwed up with a previous Content-Length
                                          (error "No Content-Length header")))
                          body-received 0
                          body nil
                          chunk (substring-no-properties chunk (+ body-sep-pos 4)))

                  ;; Haven't found the end of the headers yet. Save everything
                  ;; for when the next chunk arrives and await further input.
                  (setf leftovers chunk
                        chunk nil))
              (let* ((chunk-length (string-bytes chunk))
                     (left-to-receive (- body-length body-received))
                     (this-body (if (< left-to-receive chunk-length)
                                    (prog1 (substring-no-properties chunk 0 left-to-receive)
                                      (setf chunk (substring-no-properties chunk left-to-receive)))
                                  (prog1 chunk
                                    (setf chunk nil))))
                     (body-bytes (string-bytes this-body)))
                (push this-body body)
                (setf body-received (+ body-received body-bytes))
                (when (>= chunk-length left-to-receive)
                  (condition-case err
                      (with-temp-buffer
                        (apply #'insert
                               (nreverse
                                (prog1 body
                                  (setf body-length nil
                                        body-received 0
                                        body nil))))
                        (decode-coding-region (point-min)
                                              (point-max)
                                              'utf-8)
                        (goto-char (point-min))
                        (push (eca-api--json-read-buffer) messages))

                    (error
                     (setf body-length nil
                           body-received 0
                           body nil)
                     (eca-warn "Failed to parse the following chunk:\n'''\n%s\n'''\nwith message %s"
                               (concat leftovers raw-output)
                               err)))))))
          (mapc handle-msg
                (nreverse messages)))))))

(defun eca-process--make-process (&rest args)
  "Call `make-process' with ARGS, disabling ssh connection sharing.
When `default-directory' is remote, the server gets its own ssh
connection instead of sharing TRAMP's ControlMaster one.  A shared
connection may hang Emacs: a TRAMP command run while the server
output isn't read, e.g. from the process filter, can wait forever
for a reply stuck behind that output, see bug#61350.  Eglot does
the same for its language servers."
  (if (not (file-remote-p default-directory))
      (apply #'make-process args)
    ;; Load it before binding its variables: since Emacs 30 it makes
    ;; `tramp-use-ssh-controlmaster-options' an alias, which fails
    ;; while the variable is let-bound.
    (require 'tramp-sh)
    ;; Emacs 29.2+ turns `suppress' into these options (and -noshare
    ;; for plink), older ones only use the options string.
    (with-suppressed-warnings ((obsolete tramp-use-ssh-controlmaster-options))
      (let ((tramp-use-ssh-controlmaster-options 'suppress)
            (tramp-ssh-controlmaster-options
             "-o ControlMaster=no -o ControlPath=none"))
        (apply #'make-process args)))))

;; Public

(defun eca-process-start (session on-start handle-msg)
  "Start the eca process for SESSION calling ON-START after.
Call HANDLE-MSG for new msgs processed."
  (unless (process-live-p (eca--session-process session))
    ;; Delete the old versions no process runs anymore, e.g. since
    ;; another Emacs stopped its servers.
    (eca-process--schedule-cleanup)
    (-let* (((result &as &plist :decision decision :command command) (eca-process--server-command))
            (start-process-fn (lambda (command)
                                (let ((command (append command eca-extra-args))
                                      (stderr-buffer (eca-process--stderr-buffer session)))
                                  (when eca-process-wrapper-function
                                    (setq command
                                          (funcall eca-process-wrapper-function
                                                   command
                                                   (eca--session-workspace-folders session))))
                                  (eca-info "Starting process '%s'" (string-join command " "))
                                  (setf (eca--session-process session)
                                        (eca-process--make-process
                                         :coding 'no-conversion
                                         :connection-type 'pipe
                                         :name "eca"
                                         :command command
                                         :buffer (eca-process--buffer-name session)
                                         :stderr stderr-buffer
                                         :filter (eca-process--make-filter handle-msg)
                                         :sentinel (lambda (process exit-str)
                                                     (unless (process-live-p process)
                                                       ;; Its own buffer: by then, its name may
                                                       ;; be another session's.
                                                       (eca-process--close-stderr-buffer stderr-buffer)
                                                       (eca-delete-session session)
                                                       ;; It may have been the last process
                                                       ;; running an old version.
                                                       (eca-process--schedule-cleanup)
                                                       (eca-info "process has exited (%s)" (s-trim exit-str))))
                                         :file-handler t
                                         :noquery t)))
                                (funcall on-start))))
      (pcase decision
        ('custom (funcall start-process-fn command))

        ('system (funcall start-process-fn command))

        ('error-download (user-error (eca-error (plist-get result :message))))

        ('already-installed (funcall start-process-fn command))

        ('download (eca-process--download-server
                    (lambda () (funcall start-process-fn command))
                    (plist-get result :latest-version)
                    ;; When updating an already installed server, a
                    ;; failed download (e.g. GitHub outage) falls back
                    ;; to starting the installed binary.
                    (when-let* ((fallback (plist-get result :fallback-command)))
                      (lambda (err)
                        (eca-warn "Failed to download eca server (%s), starting installed version instead" err)
                        (funcall start-process-fn fallback)))))))))

(defun eca-process-running-p (session)
  "Return non nil if eca process for SESSION is running."
  (and session
       (process-live-p (eca--session-process session))))

(defun eca-process-stop (session)
  "Stop the eca process for SESSION if running."
  (when session
    ;; It may have exited already, e.g. while waiting for its answer
    ;; to the shutdown request, and killing it then signals.
    (when (process-live-p (eca--session-process session))
      (kill-process (eca--session-process session)))
    (kill-buffer (eca-process--buffer-name session))
    (when-let* ((stderr-buffer
                 (get-buffer (eca-process--stderr-buffer-name session))))
      (when-let* ((win (get-buffer-window stderr-buffer)))
        (quit-window nil win))
      (eca-process--close-stderr-buffer stderr-buffer))))

(defun eca-process-show-stderr (session)
  "Open the eca process stderr buffer for SESSION."
  (if-let* ((buf (get-buffer (eca-process--stderr-buffer-name session))))
      (if (window-live-p (get-buffer-window buf))
          (select-window (get-buffer-window buf))
        (display-buffer buf))
    (message "No stderr buffer for session %d"
             (eca--session-id session))))

(defun eca-process--server-version ()
  "Return the server version by running the eca binary with --version.
Anchors at the session's first workspace folder when a session
exists, so remote (TRAMP) sessions report the remote binary
version regardless of the buffer this is called from."
  (when-let* ((default-directory (or (-some-> (eca-session)
                                       (eca--session-workspace-folders)
                                       (car))
                                     default-directory))
              (binary (or (car eca-custom-command)
                          (executable-find "eca" (file-remote-p default-directory))
                          (eca-process--installed-server-path)))
              (output (ignore-errors
                        (string-trim
                         (if (file-remote-p binary)
                             (let ((default-directory (file-name-directory binary)))
                               (shell-command-to-string
                                (format "%s --version 2>/dev/null"
                                        (shell-quote-argument
                                         (file-local-name binary)))))
                           (shell-command-to-string
                            (format "%s --version 2>/dev/null"
                                    (shell-quote-argument
                                     (expand-file-name binary)))))))))
    (unless (string-empty-p output)
      output)))

;;;###autoload
(defun eca-show-stderr ()
  "Open the eca process stderr buffer if running."
  (interactive)
  (eca-process-show-stderr (eca-session)))

;;;###autoload
(defun eca-install-server ()
  "Force download the latest eca server.
Clears `eca-process--releases-cache' and the fetch failure cooldown
first so the latest version is re-checked against GitHub even within
a long-running Emacs session.  Installs it again when installed
already, unless a process runs it."
  (interactive)
  (setq eca-process--releases-cache nil
        eca-process--releases-fetch-failed-at nil)
  (let* ((version (or (eca-process--get-latest-server-version)
                      (user-error "Could not fetch the latest eca server version")))
         (dir (file-name-directory (eca-process--server-path version))))
    (when (file-directory-p dir)
      (when (eca-process--runs-p (eca-process--running-commands) dir)
        (user-error "The eca server %s is installed and runs, stop it to reinstall it"
                    version))
      (delete-directory dir t))
    (eca-process--download-server (lambda ()) version)))

;;;###autoload
(defun eca-server-check-updates ()
  "Check GitHub for a newer eca server release.
Bypasses `eca-process--releases-cache' (and thus
`eca-server-releases-cache-ttl') so the answer is always fresh.
Reports via the echo area whether the installed server is up to date,
whether a newer version is available, or whether the check failed."
  (interactive)
  (setq eca-process--releases-cache nil
        eca-process--releases-fetch-failed-at nil)
  (let ((latest (eca-process--get-latest-server-version))
        (current (eca-process--get-current-server-version)))
    (cond
     ((null latest)
      (eca-warn "Could not check for eca server updates."))
     ((not (eca-process--installed-server-path))
      (eca-info
       (concat "No eca server installed; latest available is %s. "
               "Run M-x eca-install-server to install.")
       latest))
     ((null current)
      (eca-info
       (concat "eca server is installed but its version is unknown; "
               "it will be reinstalled (%s) on next start. "
               "Run M-x eca-install-server to reinstall now.")
       latest))
     ((string-version-lessp current latest)
      (eca-info
       (concat "eca server %s is available (installed: %s). "
               "Run M-x eca-install-server to upgrade.")
       latest current))
     (t
      (eca-info "eca server is up to date (%s)." current)))))

;;;###autoload
(defun eca-uninstall-server ()
  "Remove downloaded eca server if present."
  (interactive)
  (eca-process--uninstall-server)
  (eca-info "Server uninstalled!"))

(provide 'eca-process)
;;; eca-process.el ends here

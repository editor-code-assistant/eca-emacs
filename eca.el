;;; eca.el --- AI pair programming via ECA (Editor Code Assistant) -*- lexical-binding: t; -*-
;; Copyright (C) 2025 Eric Dallo
;; Author: Eric Dallo <ercdll1337@gmail.com>
;; Maintainer: Eric Dallo <ercdll1337@gmail.com>
;; Version: 0.0.1
;; Package-Requires: ((emacs "28.1") (dash "2.18.0") (s "1.12.0") (f "0.20.0") (markdown-mode "2.3") (compat "30.1"))
;; Keywords: tools
;; Homepage: https://github.com/editor-code-assistant/eca-emacs
;;
;; SPDX-License-Identifier: Apache-2.0
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  The ECA (Editor Code Assistant) client for Emacs to
;;  add AI code assistant tools.  Heavily insipired on
;;  lsp-mode for parsing and handling jsonrpc messages.
;;
;;; Code:

(when (version< emacs-version "28.1")
  (error "ECA requires Emacs 28.1 or later, but you are running %s"
         emacs-version))

(require 'cl-lib)
(require 'backtrace)
(require 'smerge-mode)

(require 'eca-util)
(require 'eca-process)
(require 'eca-api)
(require 'eca-settings)
(require 'eca-chat)
(require 'eca-chat-compose)
(require 'eca-chat-inline)
(require 'eca-workspaces)
(require 'eca-mcp)
(require 'eca-providers)
(require 'eca-config)
(require 'eca-jobs)
(require 'eca-editor)
(require 'eca-completion)
(require 'eca-rewrite)
(require 'eca-doom)

(declare-function package-desc-version "package" (pkg-desc))
(declare-function package-version-join "package" (vlist))
(declare-function eca-chat--doctor-section "eca-chat")

(defun eca--client-version ()
  "Return the eca-emacs client version string.
Tries git info first, then package.el version, then file modification date."
  (let ((lib-file (or load-file-name (locate-library "eca"))))
    (when lib-file
      (let ((lib-dir (file-name-directory lib-file)))
        (or
         ;; Try git: SHA + date
         (when-let* ((git-dir (locate-dominating-file lib-dir ".git"))
                     (default-directory git-dir)
                     (sha (ignore-errors
                            (string-trim
                             (shell-command-to-string "git rev-parse --short HEAD 2>/dev/null"))))
                     (date (ignore-errors
                             (string-trim
                              (shell-command-to-string "git log -1 --format=%cd --date=short 2>/dev/null")))))
           (when (and (not (string-empty-p sha))
                      (not (string-empty-p date))
                      (not (string-match-p "fatal" sha)))
             (format "%s (%s)" sha date)))
         ;; Try package.el version
         (when (bound-and-true-p package-alist)
           (when-let* ((pkg-desc (cadr (assq 'eca package-alist))))
             (package-version-join (package-desc-version pkg-desc))))
         ;; Fallback: file modification date
         (when-let* ((attrs (file-attributes lib-file))
                     (mtime (file-attribute-modification-time attrs)))
           (format "unknown (modified %s)" (format-time-string "%Y-%m-%d" mtime))))))))

(defgroup eca nil
  "ECA group."
  :group 'eca)

;; Variables

(defcustom eca-before-initialize-hook nil
  "List of functions to be called before ECA has been initialized."
  :type 'hook
  :group 'eca)

(defcustom eca-after-initialize-hook nil
  "List of functions to be called after ECA has been initialized."
  :type 'hook
  :group 'eca)

(defcustom eca-send-process-id t
  "Whether to send the Emacs process ID to the ECA server.
When non-nil, the server uses it to detect when Emacs exits and
shut down automatically.  Set to nil to omit it, e.g. when running
the server independently of Emacs.

Set to nil when running the server inside a sandbox that hides or
remaps the host PID (firejail, bubblewrap, jai, containers); in
those setups the server's parent-process watchdog would otherwise
see an invalid PID and shut down right after startup.  Pair this
with `eca-process-wrapper-function' for a fully sandboxed setup."
  :type 'boolean
  :group 'eca)

;; Internal

(defun eca--emacs-errors-buffer-name (session)
  "Return the Emacs errors buffer name for SESSION."
  (format "<eca:emacs-errors[%s]:%s>"
          (eca--session-project-name session)
          (eca--session-id session)))

(defun eca--log-error (session err &optional context backtrace)
  "Log error ERR to the Emacs errors buffer for SESSION.
Optional CONTEXT is a string describing what was happening
when the error occurred.  Optional BACKTRACE is a list of
frames captured via `backtrace-get-frames'."
  (let ((buffer (get-buffer-create (eca--emacs-errors-buffer-name session))))
    (with-current-buffer buffer
      (goto-char (point-max))
      (insert (format "[%s] %s%s\n"
                      (format-time-string "%Y-%m-%d %H:%M:%S")
                      (if context (format "%s: " context) "")
                      (error-message-string err)))
      (when backtrace
        (dolist (frame backtrace)
          (let ((fun (backtrace-frame-fun frame)))
            (when fun
              (insert (format "  at %s\n" fun)))))
        (insert "\n")))))

(defun eca-show-emacs-errors (session)
  "Open the Emacs errors buffer for SESSION."
  (let ((buffer (get-buffer (eca--emacs-errors-buffer-name session))))
    (if buffer
        (with-current-buffer buffer
          (if (window-live-p (get-buffer-window (buffer-name)))
              (select-window (get-buffer-window (buffer-name)))
            (display-buffer (current-buffer))))
      (eca-info "No emacs errors logged for this session"))))

;;;###autoload
(defun eca-show-errors ()
  "Open the eca Emacs errors buffer if running."
  (interactive)
  (eca-show-emacs-errors (eca-session)))

(defun eca--emacs-errors-exit (session)
  "Clean up the Emacs errors buffer for SESSION on stop."
  (let ((buffer (get-buffer (eca--emacs-errors-buffer-name session))))
    (when buffer
      (with-current-buffer buffer
        (rename-buffer (concat (buffer-name) ":closed") t)
        (setq-local mode-line-format '("*Closed session*"))
        (when-let* ((win (get-buffer-window (current-buffer))))
          (quit-window nil win))
        ;; Keep only the most recently closed errors buffer; kill older ones.
        (let ((current (current-buffer)))
          (dolist (b (buffer-list))
            (when (and (not (eq b current))
                       (or
                        (string-match-p "^<eca:emacs-errors:.*>:closed$" (buffer-name b))
                        (string-match-p "^<eca:emacs-errors:.*>$" (buffer-name b))))
              (kill-buffer b))))))))

(defun eca--get-message-type (json-data)
  "Get the message type from JSON-DATA."
  (if (plist-member json-data :id)
      (if (plist-member json-data :error)
          'response-error
        (if (plist-member json-data :method)
            'request
          'response))
    'notification))

(defun eca--handle-show-message (params)
  "Handle the show-message notification with PARAMS."
  (let ((type (plist-get params :type))
        (msg (plist-get params :message)))
    (pcase type
      ("error" (eca-error msg))
      ("warning" (eca-warn msg))
      ("info" (eca-info msg)))))

(defun eca-config-updated (session config)
  "Handle CONFIG updated notification for SESSION."
  (when-let* ((chat (plist-get config :chat)))
    (eca-chat-config-updated session chat (plist-get config :chatId))))

(defun eca--tool-server-updated (session server)
  "Handle tool server updated message with SERVER for SESSION."
  (setf (eca--session-tool-servers session)
        (eca-assoc (eca--session-tool-servers session)
                   (plist-get server :name)
                   server))
  (eca-chat--handle-mcp-server-updated session server)
  (eca-mcp--handle-mcp-server-updated session server)
  (eca-settings-refresh-tab "mcps" session))

(defun eca--tool-server-removed (session params)
  "Handle tool server removed notification PARAMS for SESSION."
  (let ((name (plist-get params :name)))
    (setf (eca--session-tool-servers session)
          (eca-dissoc (eca--session-tool-servers session) name))
    (eca-chat--handle-mcp-server-updated session params)
    (eca-mcp--handle-mcp-server-updated session params)
    (eca-settings-refresh-tab "mcps" session)))

(defun eca--handle-progress (session params)
  "Handle $/progress notification with PARAMS for SESSION."
  (let ((task-id (plist-get params :taskId))
        (type (plist-get params :type))
        (title (plist-get params :title)))
    (setf (eca--session-init-tasks session)
          (eca-assoc (eca--session-init-tasks session)
                     task-id
                     (list :title title :type type)))
    (eca-chat--handle-init-progress session)))

(defun eca--handle-server-notification (session notification)
  "Handle NOTIFICATION sent by server for SESSION."
  (let ((method (plist-get notification :method))
        (params (plist-get notification :params)))
    (pcase method
      ("config/updated" (eca-config-updated session params))
      ("chat/contentReceived" (eca-chat-content-received session params))
      ("chat/cleared" (eca-chat-cleared session params))
      ("chat/truncated" (eca-chat-truncated session params))
      ("chat/deleted" (eca-chat-deleted session params))
      ("chat/opened" (eca-chat-opened session params))
      ("chat/statusChanged" (eca-chat-status-changed session params))
      ("rewrite/contentReceived" (eca-rewrite-content-received session params))
      ("tool/serverUpdated" (eca--tool-server-updated session params))
      ("tool/serverRemoved" (eca--tool-server-removed session params))
      ("providers/updated" (eca-providers--handle-provider-updated session params))
      ("jobs/updated" (eca-jobs--handle-jobs-updated session params))
      ("$/showMessage" (eca--handle-show-message params))
      ("$/progress" (eca--handle-progress session params))
      (_ 'ignore))))

(defun eca--handle-server-request (session request)
  "Handle REQUEST sent by server for SESSION."
  (let ((method (plist-get request :method))
        (params (plist-get request :params)))
    (pcase method
      ("editor/getDiagnostics" (eca-editor-get-diagnostics session params))
      ("editor/getDefinition" (eca-editor-get-definition session request params))
      ("editor/getReferences" (eca-editor-get-references session request params))
      ("chat/askQuestion" (eca-chat-handle-ask-question session request params))
      (_ (eca-warn "Unknown server request %s" method)))))

(defmacro eca--with-backtrace (var &rest body)
  "Execute BODY, capturing backtrace into VAR on error.
On Emacs 30+ uses `handler-bind' to capture a pre-unwind
backtrace.  On older Emacs, runs BODY without capture."
  (declare (indent 1))
  (if (fboundp 'handler-bind)
      `(handler-bind
           ((error (lambda (_err)
                     (setq ,var
                           (backtrace-get-frames
                            'handler-bind)))))
         ,@body)
    `(progn ,@body)))

(defun eca--handle-message (session json-data)
  "Handle raw message JSON-DATA for SESSION."
  (let ((id (plist-get json-data :id))
        (result (plist-get json-data :result))
        (backtrace nil)
        (eca--path-session session))
    (eca--with-backtrace backtrace
      (condition-case err
          (pcase (eca--get-message-type json-data)
            ('response (-let [(success-callback) (plist-get (eca--session-response-handlers session) id)]
                         (when success-callback
                           (cl-remf (eca--session-response-handlers session) id)
                           (funcall success-callback result))))
            ('response-error (-let [(_ error-callback) (plist-get (eca--session-response-handlers session) id)]
                               (when error-callback
                                 (cl-remf (eca--session-response-handlers session) id)
                                 (funcall error-callback (plist-get json-data :error)))))
            ('notification (eca--handle-server-notification session json-data))
            ;; Handler errors must not escape into the process filter:
            ;; answer the server with an error status instead of leaving
            ;; the request pending until it times out server-side.
            ('request (let ((response (condition-case req-err
                                          (eca--handle-server-request session json-data)
                                        (error
                                         (eca--log-error session req-err "handle-server-request" backtrace)
                                         (eca-warn "Error handling server request %s: %s"
                                                   (plist-get json-data :method)
                                                   (error-message-string req-err))
                                         (list :status "error"
                                               :message (error-message-string req-err))))))
                        (unless (eq response :async)
                          (eca-api-send-request-response session json-data response)))))
        (error
         (eca--log-error session err "handle-message" backtrace)
         (signal (car err) (cdr err)))))))

(defun eca--initialize (session &optional on-ready)
  "Send the initialize request for SESSION.
ON-READY is called with SESSION once the server answered and the
first chat is open, for callers that must act on a session which
is only usable asynchronously."
  (run-hooks 'eca-before-initialize-hook)
  (setf (eca--session-status session) 'starting)
  (eca-api-request-async
   session
   :method "initialize"
   :params (append (when-let* ((pid (and eca-send-process-id
                                        (unless (-some-> (buffer-file-name)
                                                  (file-remote-p))
                                          (emacs-pid)))))
                     (list :processId pid))
                   (list :clientInfo (list :name "emacs"
                                          :version (emacs-version))
                         :capabilities (list :codeAssistant (list :chat t
                                                                  :chatCapabilities (list :askQuestion t
                                                                                          :incrementalUpdates (eca-chat--incremental-updates-capability))
                                                                  :editor (list :diagnostics t
                                                                                :definition t
                                                                                :references t)))
                         :workspaceFolders (vconcat (-map (lambda (folder)
                                                           (list :uri (eca--path-to-uri folder)
                                                                 :name (file-name-nondirectory (directory-file-name folder))))
                                                         (eca--session-workspace-folders session)))))
   :success-callback (-lambda (res)
                       (setf (eca--session-status session) 'started)
                       (setf (eca--session-chat-welcome-message session) (plist-get res :chatWelcomeMessage))
                       (setf (eca--session-global-config-path session) (plist-get res :globalConfigPath))
                       (eca-api-notify session :method "initialized")
                       (eca-info "Started with workspaces: %s" (string-join (eca--session-workspace-folders session) ","))
                       (eca-chat-open session)
                       (run-hooks 'eca-after-initialize-hook)
                       (when on-ready (funcall on-ready session)))
   :error-callback (lambda (e) (eca-error e))))

(defun eca--discover-workspaces ()
  "Ask user for workspaces."
  (let ((root (funcall eca-find-root-for-buffer-function))
        (add-workspace? "yes")
        (workspaces '()))
    (while (string= "yes" add-workspace?)
      (let ((new-workspace (read-directory-name "Select the workspace root:" root)))
        (push new-workspace workspaces)
        (setq add-workspace? (completing-read "Add more workspaces?"
                                              (lambda (string pred action)
                                                (if (eq action 'metadata)
                                                    `(metadata (display-sort-function . identity))
                                                  (complete-with-action action '("no" "yes") string pred)))))))
    workspaces))

;; Public

;;;###autoload
(defun eca-debug-nrepl-connect ()
  "Connect in eca nrepl port for development."
  (interactive)
  (eca-assert-session-running (eca-session))
  (with-current-buffer (eca-process--stderr-buffer-name (eca-session))
    (when-let* ((nrepl-port (eca-process--stderr-nrepl-port)))
      (when (functionp 'cider-connect-clj)
        (cider-connect-clj `(:host "localhost"
                             :port ,nrepl-port))))))

;;;###autoload
(defun eca-version ()
  "Show ECA version information for debugging.
Displays eca-emacs client version, server version, and Emacs version."
  (interactive)
  (let* ((client-version (or (eca--client-version) "unknown"))
         (server-version
          (or (eca-process--server-version)
              "not found")))
    (message "eca-emacs: %s | server: %s | emacs: %s"
             client-version server-version (emacs-version))))

;;;###autoload
(defun eca-doctor ()
  "Print ECA diagnostic info to `*eca-doctor*' for bug reports.
The report contains the same data as `eca-version' followed by a
chat section automatically sourced from the active session's
chat buffer.  See `eca-chat--doctor-section'."
  (interactive)
  (let* ((out-buf (get-buffer-create "*eca-doctor*"))
         (client-ver (or (eca--client-version) "unknown"))
         (server-ver (or (eca-process--server-version) "not found"))
         (chat-section (eca-chat--doctor-section)))
    (with-current-buffer out-buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert "# eca-doctor\n\n")
        (insert "Paste this buffer into your bug report.\n\n")
        (insert "## Versions\n\n")
        (insert (format "- eca-emacs:   %s\n" client-ver))
        (insert (format "- eca server:  %s\n" server-ver))
        (insert (format "- emacs:       %s\n" (emacs-version)))
        (insert (format "- system-type: %s\n\n" system-type))
        (insert "## Chat\n\n")
        (insert chat-section)
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer out-buf)))

(defun eca-start-session (session &optional on-ready)
  "Start SESSION, opening its chat when the server is ready.
Already started sessions just get their chat opened.  ON-READY is
called with SESSION once it is usable, see `eca--initialize'."
  (pcase (eca--session-status session)
    ('stopped (eca-process-start session
                                 (lambda ()
                                   (eca--initialize session on-ready))
                                 (-partial #'eca--handle-message session)))
    ('started (eca-chat-open session)
              (when on-ready (funcall on-ready session)))
    ('starting (eca-info "eca server is already starting")))
  session)

;;;###autoload
(defun eca (&optional workspaces)
  "Start or switch to a eca session.
When called with prefix argument (C-u), ask for workspace roots to use.
If optional parameter WORKSPACES is supplied as a list of paths, eca 
will start with those workspace roots."
  (interactive "P")
  (let* ((workspaces
          (cond ((equal current-prefix-arg '(4)) (eca--discover-workspaces)
                 (workspaces workspaces)
                 (t (list (funcall eca-find-root-for-buffer-function))))))
         (session (or (eca-session)
                      (eca-create-session workspaces))))
    (eca-start-session session)))

(defun eca-stop-session (session)
  "Stop SESSION if running.
Stops its server even when it fails to answer the shutdown request,
e.g. when it can't read its config."
  (when (eca-process-running-p session)
    (eca-info "Shutting down...")
    (condition-case err
        (eca-api-request-sync session :method "shutdown")
      (error (eca-warn "Server failed to shut down (%s), killing it"
                       (error-message-string err))))
    (when (eca-process-running-p session)
      (eca-api-notify session :method "exit"))
    (eca-process-stop session)
    (eca-chat-exit session)
    (eca-settings-exit session)
    (eca--emacs-errors-exit session)
    (eca-delete-session session)))

;;;###autoload
(defun eca-stop ()
  "Stop eca if running."
  (interactive)
  (eca-stop-session (eca-session)))

;;;###autoload
(defun eca-restart ()
  "Restart eca, if not running just start.
The session restarts with the same workspace folders, then reopens
the chats that were open, see `eca-chat-restore-on-restart'."
  (interactive)
  (let ((session (eca-session)))
    (if (not (eca-process-running-p session))
        (eca)
      (let ((initial-folders (eca--session-initial-workspace-folders session))
            (folders (eca--session-workspace-folders session))
            (chats (eca-chat-restorable-chats session)))
        (eca-stop-session session)
        ;; Start with the folders the session started with: they key
        ;; its chats storage on the server, so the chats can reopen.
        (eca-start-session
         (eca-create-session (or initial-folders folders))
         (lambda (new-session)
           (eca--session-sync-workspace-folders new-session folders)
           (eca-chat-restore-chats new-session chats)))))))

(defun eca--chat-buffer-candidates-for-session (session seen)
  "Return completion candidates for SESSION.

SEEN is a hash table tracking previously used candidate names.
Returns a list of (NAME . PLIST) entries."
  (cl-loop
   for chat-by-id in (eca--session-chats session)
   for buf = (cdr chat-by-id)
   when (buffer-live-p buf)
   collect
   (with-current-buffer buf
     (let* ((title (substring-no-properties (eca-chat-title)))
            (project (eca--session-project-name session))
            (base (format "%s: %s" project title))
            (n (gethash base seen 0))
            (name (if (zerop n)
                      base
                    (format "%s (%s)" base (buffer-name buf)))))
       (puthash base (1+ n) seen)
       (cons name
             (list :buffer buf
                   :session session))))))

(defun eca--chat-buffer-candidates ()
  "Return an alist of chat completion candidates.

Each element is (NAME . PLIST).  PLIST includes:
  :buffer  the chat buffer
  :session the owning session.

Candidate names are made unique when multiple chats share the same title."
  (let ((seen (make-hash-table :test #'equal)))
    (cl-loop
     for session in (eca-vals eca--sessions)
     append (eca--chat-buffer-candidates-for-session session seen))))

(defun eca--chat-buffer-completion-table (candidates)
  "Build a completion table for CANDIDATES."
  (lambda (string pred action)
    (if (eq action 'metadata)
        `(metadata
          (category . eca-chat))
      (complete-with-action action (mapcar #'car candidates) string pred))))

(defun eca--switch-to-chat-candidate (prompt candidates empty-message)
  "Switch to a chat selected from CANDIDATES using PROMPT.

Signal EMPTY-MESSAGE as a `user-error' when CANDIDATES is nil."
  (unless candidates
    (user-error empty-message))
  (let* ((info (if (= 1 (length candidates))
                   (cdar candidates)
                 (let* ((table (eca--chat-buffer-completion-table candidates))
                        (choice (completing-read prompt table nil t)))
                   (cdr (assoc choice candidates)))))
         (buffer (plist-get info :buffer))
         (session (plist-get info :session)))
    (eca-chat--switch-to-buffer buffer session)))

;;;###autoload
(defun eca-switch-to-chat ()
  "Prompt for an active ECA chat buffer and switch to it."
  (interactive)
  (eca--switch-to-chat-candidate
   "Switch to ECA chat: "
   (eca--chat-buffer-candidates)
   "No active ECA chats"))

;;;###autoload
(defun eca-switch-to-project-chat ()
  "Switch to an ECA chat buffer for the current project."
  (interactive)
  (let ((session (eca-session))
        (seen (make-hash-table :test #'equal)))
    (eca--switch-to-chat-candidate
     "Switch to project ECA chat: "
     (and session
          (eca--chat-buffer-candidates-for-session session seen))
     "No active ECA chats for this project")))

;;;###autoload
(defun eca-open-global-config ()
  "Open the global config tab in eca-settings."
  (interactive)
  (eca-settings "global-config"))

(provide 'eca)
;;; eca.el ends here

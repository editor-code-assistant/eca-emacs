;;; eca-mcp.el --- ECA (Editor Code Assistant) mcp -*- lexical-binding: t; -*-
;; Copyright (C) 2025 Eric Dallo
;;
;; SPDX-License-Identifier: Apache-2.0
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  The ECA (Editor Code Assistant) mcp: the MCPs tab of the settings
;;  panel, listing the MCP servers with their state and actions, and
;;  the commands managing them.
;;
;;; Code:

(require 'compat)
(require 'subr-x)

(require 'eca-api)
(require 'eca-util)
(require 'eca-process)
(require 'eca-settings)

(defface eca-mcp-details-tool-face
  '((t (:inherit default)))
  "Face for the tools, prompts and resources in the MCPs tab."
  :group 'eca)

(defface eca-mcp-details-tool-disabled-face
  '((t (:inherit shadow :strike-through t)))
  "Face for the tools the agent config disables, in the MCPs tab."
  :group 'eca)

(defface eca-mcp-details-requires-auth-face
  '((t (:inherit warning :weight bold)))
  "Face for the requires-auth status of the servers to toggle.
See `eca-mcp-toggle-server'."
  :group 'eca)

(defface eca-mcp-details-button-face
  '((t (:inherit success :underline t)))
  "Face for the buttons starting things in the MCPs tab.
Like Start, Retry and Add server."
  :group 'eca)

(defface eca-mcp-details-button-stop-face
  '((t (:inherit shadow)))
  "Face for the Stop buttons in the MCPs tab."
  :group 'eca)

(defface eca-mcp-details-button-connect-face
  '((t (:inherit warning)))
  "Face for the Connect buttons in the MCPs tab."
  :group 'eca)

(defface eca-mcp-details-button-logout-face
  '((t (:inherit shadow)))
  "Face for the Logout buttons in the MCPs tab."
  :group 'eca)

(defface eca-mcp-details-button-disable-face
  '((t (:inherit shadow)))
  "Face for the Disable buttons in the MCPs tab."
  :group 'eca)

(defface eca-mcp-details-button-enable-face
  '((t (:inherit shadow)))
  "Face for the Enable buttons in the MCPs tab."
  :group 'eca)

(defface eca-mcp-details-button-remove-face
  '((t (:inherit error)))
  "Face for the Remove buttons in the MCPs tab."
  :group 'eca)

(defface eca-mcp-details-button-secondary-face
  '((t (:inherit shadow)))
  "Face for the other buttons of the MCPs tab.
Like Start once, Edit and Cancel."
  :group 'eca)

(defface eca-mcp-details-command-value-face
  '((t (:inherit font-lock-doc-face :height 0.9)))
  "Face for the URL or command of a server in the MCPs tab."
  :group 'eca)

(defface eca-mcp-add-form-field-face
  '((t nil))
  "Face for the input fields of the form adding an MCP server.
Unless it sets a background, the fields get one lightly tinted by
the color of the text."
  :group 'eca)

;; Internal

(defalias 'eca-mcp-open-menu #'eca-settings-open-menu)

(defun eca-mcp--status-face (status)
  "Return the face used to display MCP STATUS."
  (pcase status
    ("running" 'success)
    ("starting" 'warning)
    ("failed" 'error)
    ((or "stopped" "stopping" "disabled") 'shadow)
    ("requires-auth" 'eca-mcp-details-requires-auth-face)
    (_ 'shadow)))

(defun eca-mcp--server-state-label (server)
  "Return the operational state label for MCP SERVER."
  (pcase (plist-get server :status)
    ("running" "Running")
    ("starting" "Starting")
    ("stopping" "Stopping")
    ((or "stopped" "disabled") "Stopped")
    ("failed" "Failed")
    ("requires-auth" "Needs auth")
    (_ "Unknown")))

(defun eca-mcp--server-runtime-action (server)
  "Return the runtime action available for MCP SERVER."
  (pcase (plist-get server :status)
    ((or "running" "starting") 'stop)
    ((or "stopped" "failed" "disabled") 'start)
    ("requires-auth" 'connect)
    (_ nil)))

(defun eca-mcp--server-action-label (server)
  "Return the user-facing runtime action label for MCP SERVER."
  (pcase (plist-get server :status)
    ("failed" "Retry")
    ("stopping" "Wait")
    (_ (or (pcase (eca-mcp--server-runtime-action server)
             ('start "Start")
             ('stop "Stop")
             ('connect "Connect"))
           "Unavailable"))))

(defun eca-mcp--pad-right (string width)
  "Pad STRING with spaces to display WIDTH columns."
  (concat string
          (make-string (max 0 (- width (string-width string))) ?\s)))

(defun eca-mcp--server-candidate (server name-width state-width)
  "Describe MCP SERVER using aligned NAME-WIDTH and STATE-WIDTH columns."
  (let* ((status (plist-get server :status))
         (state (eca-mcp--server-state-label server))
         (colored-state (propertize state
                                    'face
                                    (eca-mcp--status-face status))))
    (concat (eca-mcp--pad-right (plist-get server :name) name-width)
            "  "
            (eca-mcp--pad-right colored-state state-width)
            "  "
            (eca-mcp--server-action-label server))))

(defun eca-mcp--server-candidates (servers)
  "Return aligned completion candidates for MCP SERVERS."
  (when servers
    (let ((name-width
           (apply #'max
                  (mapcar (lambda (server)
                            (string-width (plist-get server :name)))
                          servers)))
          (state-width
           (apply #'max
                  (mapcar (lambda (server)
                            (string-width
                             (eca-mcp--server-state-label server)))
                          servers))))
      (mapcar (lambda (server)
                (cons (eca-mcp--server-candidate
                       server name-width state-width)
                      (plist-get server :name)))
              servers))))

(defun eca-mcp--notify-server-action (session server action)
  "Notify SESSION to perform ACTION for MCP SERVER.
ACTION is `start', `stop', `connect', `enable', `disable' or
`logout'."
  (let ((method (pcase action
                  ('start "mcp/startServer")
                  ('stop "mcp/stopServer")
                  ('connect "mcp/connectServer")
                  ('enable "mcp/enableServer")
                  ('disable "mcp/disableServer")
                  ('logout "mcp/logoutServer")
                  (_ (error "Unsupported MCP server action: %S" action)))))
    (eca-api-notify session
                    :method method
                    :params (list :name (plist-get server :name)))))

;; Buffer-local UI state for the MCPs settings tab.

(defvar-local eca-mcp--add-form-state nil
  "Buffer-local plist describing the in-progress add-server form.
nil when the form is closed.")

(defvar-local eca-mcp--confirming-remove nil
  "Buffer-local name of the MCP server currently in remove-confirmation, or nil.")

(defvar-local eca-mcp--expanded nil
  "Names of the servers whose details the MCPs tab shows.")

(defvar-local eca-mcp--laid-out-for nil
  "What the MCPs tab was last laid out for, (WIDTH . GRAPHIC).
WIDTH in columns, GRAPHIC non-nil for a graphic frame.")

;; Keymaps

(defvar eca-mcp--row-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'eca-mcp--toggle-details-at-point)
    (define-key map (kbd "<return>") #'eca-mcp--toggle-details-at-point)
    (define-key map (kbd "TAB") #'eca-mcp--toggle-details-at-point)
    (define-key map (kbd "<tab>") #'eca-mcp--toggle-details-at-point)
    (define-key map (kbd "s") #'eca-mcp--runtime-action-at-point)
    (define-key map (kbd "e") #'eca-mcp--config-action-at-point)
    (define-key map (kbd "E") #'eca-mcp--edit-at-point)
    (define-key map (kbd "D") #'eca-mcp--remove-at-point)
    (define-key map (kbd "L") #'eca-mcp--logout-at-point)
    (define-key map (kbd "+") #'eca-mcp--add-server)
    map)
  "Keymap of the rows of the MCPs tab and of their details.
It is on their text, so that its keys take precedence over keymaps
like Evil's, which would otherwise shadow them.")

(defvar eca-mcp-mode-map
  (let ((map (make-composed-keymap eca-mcp--row-map eca-settings-mode-map)))
    (define-key map (kbd "n") #'eca-mcp--next-server)
    (define-key map (kbd "p") #'eca-mcp--previous-server)
    map)
  "Keymap for the MCPs settings tab.")

;; Add server form

(defun eca-mcp--add-form-default ()
  "Return the initial plist for a fresh add-server form."
  (list :name ""
        :transport "stdio"
        :command ""
        :args ""
        :env nil
        :url ""
        :headers nil
        :scope "global"))

(defun eca-mcp--parse-args-string (s)
  "Split args string S into a list of args.
Whitespace separates them and double quotes group them, as
`combine-and-quote-strings' writes them."
  (when (and s (not (string-empty-p (string-trim s))))
    (condition-case nil
        (split-string-and-unquote (string-trim s))
      (error (user-error "Unbalanced quotes in args: %s" s)))))

(defun eca-mcp--parse-env-lines (lines)
  "Parse LINES (each \"KEY=VALUE\") into a plist for JSON encoding."
  (let (out)
    (dolist (l lines)
      (when-let* ((pos (string-match "=" l)))
        (let ((k (substring l 0 pos))
              (v (substring l (1+ pos))))
          (push (intern (concat ":" k)) out)
          (push v out))))
    (nreverse out)))

(defun eca-mcp--parse-header-lines (lines)
  "Parse LINES (each \"Header: value\") into a plist for JSON encoding."
  (let (out)
    (dolist (l lines)
      (when-let* ((pos (string-match ":" l)))
        (let ((k (string-trim (substring l 0 pos)))
              (v (string-trim (substring l (1+ pos)))))
          (push (intern (concat ":" k)) out)
          (push v out))))
    (nreverse out)))

(defun eca-mcp--add-form-set (field value session)
  "Set FIELD to VALUE in the add-server form state and refresh SESSION's tab."
  (setq eca-mcp--add-form-state
        (plist-put eca-mcp--add-form-state field value))
  (eca-settings-refresh-tab "mcps" session))

(defun eca-mcp--add-form-edit-field (field prompt session)
  "Read a single-line value for FIELD from minibuffer using PROMPT.
Store it in the add-server form and refresh SESSION's MCPs tab."
  (let ((cur (or (plist-get eca-mcp--add-form-state field) "")))
    (eca-mcp--add-form-set field (read-string prompt cur) session)))

(defun eca-mcp--add-form-add-entry (field prompt separator session)
  "Read an entry of the list FIELD of the add form with PROMPT.
The entry is a name, SEPARATOR, then a value.  Store it in the form
and refresh SESSION's MCPs tab."
  (let* ((entry (string-trim (read-string prompt)))
         (at (string-match (regexp-quote separator) entry)))
    (unless (string-empty-p entry)
      (unless (and at (not (string-empty-p (string-trim (substring entry 0 at)))))
        (user-error "Expected NAME%sVALUE, got: %s" separator entry))
      (eca-mcp--add-form-set field
                             (append (plist-get eca-mcp--add-form-state field)
                                     (list entry))
                             session))))

(defun eca-mcp--add-form-remove-entry (field index session)
  "Remove the INDEXth entry of the list FIELD of the add form.
Then refresh SESSION's MCPs tab."
  (let ((entries (plist-get eca-mcp--add-form-state field)))
    (eca-mcp--add-form-set field
                           (append (seq-take entries index)
                                   (seq-drop entries (1+ index)))
                           session)))

(defun eca-mcp--open-add-form (session)
  "Open the inline add-server form in SESSION's MCPs tab."
  (setq eca-mcp--add-form-state (eca-mcp--add-form-default))
  (eca-settings-refresh-tab "mcps" session)
  (eca-mcp--move-to (eca-mcp--property-start 'eca-mcp-form-field :name)))

(defun eca-mcp--cancel-add-form (session)
  "Close the add-server form in SESSION's MCPs tab without submitting."
  (setq eca-mcp--add-form-state nil)
  (eca-settings-refresh-tab "mcps" session))

(defun eca-mcp--submit-add-server (session)
  "Validate current form state and send `mcp/addServer' to the server.
The request goes through SESSION, whose MCPs tab is refreshed on
success."
  (let* ((st eca-mcp--add-form-state)
         (name (string-trim (or (plist-get st :name) "")))
         (transport (plist-get st :transport))
         (scope (plist-get st :scope)))
    (cond
     ((string-empty-p name)
      (eca-error "MCP server name is required"))
     ((eca-get (eca--session-tool-servers session) name)
      (eca-error "An MCP server named %s already exists" name))
     ((and (string= transport "stdio")
           (string-empty-p (string-trim (or (plist-get st :command) ""))))
      (eca-error "Command is required for stdio transport"))
     ((and (string= transport "remote")
           (string-empty-p (string-trim (or (plist-get st :url) ""))))
      (eca-error "URL is required for remote transport"))
     ((and (string= scope "workspace")
           (null (eca--session-workspace-folders session)))
      (eca-error "No workspace folder available for workspace scope"))
     (t
      (let ((params (list :name name :scope scope))
            (buf (current-buffer)))
        (if (string= transport "stdio")
            (let ((cmd (string-trim (plist-get st :command)))
                  (args (eca-mcp--parse-args-string (plist-get st :args)))
                  (env (eca-mcp--parse-env-lines (plist-get st :env))))
              (setq params (plist-put params :command cmd))
              (when args (setq params (plist-put params :args (vconcat args))))
              (when env (setq params (plist-put params :env env))))
          (let ((url (string-trim (plist-get st :url)))
                (headers (eca-mcp--parse-header-lines (plist-get st :headers))))
            (setq params (plist-put params :url url))
            (when headers (setq params (plist-put params :headers headers)))))
        (when (string= scope "workspace")
          (when-let* ((folder (car (eca--session-workspace-folders session))))
            (setq params (plist-put params :workspaceUri (eca--path-to-uri folder)))))
        (eca-api-request-async
         session
         :method "mcp/addServer"
         :params params
         :success-callback
         (lambda (resp)
           (let ((err (plist-get resp :error)))
             (if err
                 (eca-error "Add MCP failed: %s"
                            (or (plist-get err :message) (format "%S" err)))
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (setq eca-mcp--add-form-state nil)))
               (eca-settings-refresh-tab "mcps" session))))
         :error-callback
         (lambda (err)
           (eca-error "Add MCP failed: %s"
                      (or (plist-get err :message) (format "%S" err))))))))))

;; Removing and editing servers

(defun eca-mcp--request-confirm-remove (session name)
  "Start two-step remove-confirmation in SESSION's MCPs tab for NAME.
The row of NAME then asks to confirm, its Remove button at point."
  (setq eca-mcp--confirming-remove name)
  (eca-settings-refresh-tab "mcps" session)
  (when-let* ((row (eca-mcp--property-start 'eca-mcp-row name)))
    (eca-mcp--move-to (text-property-any row
                                         (save-excursion (goto-char row)
                                                         (line-end-position))
                                         'eca-mcp-action 'confirm-remove))))

(defun eca-mcp--cancel-confirm-remove (session)
  "Cancel remove confirmation in SESSION's MCPs tab."
  (setq eca-mcp--confirming-remove nil)
  (eca-settings-refresh-tab "mcps" session))

(defun eca-mcp--submit-remove-server (session name)
  "Send `mcp/removeServer' to SESSION's server for server NAME."
  (let ((buf (current-buffer)))
    (eca-api-request-async
     session
     :method "mcp/removeServer"
     :params (list :name name)
     :success-callback
     (lambda (resp)
       (let ((err (plist-get resp :error)))
         (when (buffer-live-p buf)
           (with-current-buffer buf
             (setq eca-mcp--confirming-remove nil)))
         (when err
           (eca-error "Remove MCP %s failed: %s" name
                      (or (plist-get err :message) (format "%S" err)))
           (eca-settings-refresh-tab "mcps" session))))
     :error-callback
     (lambda (err)
       (eca-error "Remove MCP %s failed: %s" name
                  (or (plist-get err :message) (format "%S" err)))
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (setq eca-mcp--confirming-remove nil)))
       (eca-settings-refresh-tab "mcps" session)))))

(defun eca-mcp--read-update (server)
  "Read a new URL or command for SERVER in the minibuffer.
Return the params of `mcp/updateServer' changing it, or nil when
nothing changed.  Args are quoted when they have spaces, as
`combine-and-quote-strings' does."
  (let ((name (plist-get server :name)))
    (if-let* ((url (plist-get server :url)))
        (let ((new-url (string-trim
                        (read-string (format "URL of %s: " name) url))))
          (when (string-empty-p new-url)
            (user-error "The URL of %s can't be empty" name))
          (unless (equal new-url url)
            (list :name name :url new-url)))
      (let* ((command (or (plist-get server :command) ""))
             (args (append (plist-get server :args) nil))
             (new-command (string-trim
                           (read-string (format "Command of %s: " name)
                                        command)))
             (new-args (eca-mcp--parse-args-string
                        (read-string (format "Args of %s: " name)
                                     (combine-and-quote-strings args)))))
        (when (string-empty-p new-command)
          (user-error "The command of %s can't be empty" name))
        (unless (and (equal new-command command) (equal new-args args))
          (list :name name :command new-command :args (vconcat new-args)))))))

(defun eca-mcp--edit-server (session name)
  "Edit the URL or the command of the MCP server NAME of SESSION.
Read the new one in the minibuffer.  The ECA server then saves it
in the config and restarts the MCP server, see `mcp/updateServer'."
  (let ((server (eca-get (eca--session-tool-servers session) name)))
    (unless server
      (user-error "MCP server %s is no longer available" name))
    (if-let* ((params (eca-mcp--read-update server)))
        (eca-api-request-async
         session
         :method "mcp/updateServer"
         :params params
         :success-callback
         (lambda (_result) (eca-info "Updated MCP server %s" name))
         :error-callback
         (lambda (err)
           (eca-error "Update MCP %s failed: %s" name
                      (or (plist-get err :message) (format "%S" err)))))
      (message "MCP server %s unchanged" name))))

;; The MCPs tab

(defconst eca-mcp--docs-url "https://eca.dev/config/tools/#mcp"
  "Where the docs tell how to configure MCP servers.")

(defconst eca-mcp--default-width 100
  "Columns to lay the MCPs tab out in, when no window shows it.")

(defconst eca-mcp--guide "    │ "
  "What the lines of the details of a server start with.")

(defconst eca-mcp--label-width 13
  "Columns of the labels in the details of a server.")

(defconst eca-mcp--config-width 7
  "Columns of the labels of the config buttons, Enable and Disable.")

(defconst eca-mcp--row-spacing 0.3
  "Extra `line-spacing' after rows containing buttons in graphic frames.
Combined with `eca-mcp--pill-gap-face' (a vertical box matching the
default background), this separates stacked button pills cleanly
without inserting a scaled-font spacer line that would open a tiny
font and bloat display-wide glyph matrices.")

(defface eca-mcp--pill-gap-face
  '((t nil))
  "Internal face adding a vertical background-colored border to MCP pills."
  :group 'eca)

(defvar eca-mcp--pill-gap-registered nil
  "Non-nil once theme hooks refresh `eca-mcp--pill-gap-face'.")

(defun eca-mcp--refresh-pill-gap-face (&rest _)
  "Sync `eca-mcp--pill-gap-face' with the current default background."
  (let ((bg (face-background 'default nil t)))
    (set-face-attribute
     'eca-mcp--pill-gap-face nil
     :box (when (and (stringp bg)
                     (not (string-prefix-p "unspecified" bg)))
            (list :line-width (cons -1 -4) :color bg)))))

(defun eca-mcp--ensure-pill-gap-face ()
  "Ensure `eca-mcp--pill-gap-face' is initialized and tracks theme changes."
  (unless eca-mcp--pill-gap-registered
    (setq eca-mcp--pill-gap-registered t)
    (if (>= emacs-major-version 29)
        (progn
          (add-hook 'enable-theme-functions #'eca-mcp--refresh-pill-gap-face)
          (add-hook 'disable-theme-functions #'eca-mcp--refresh-pill-gap-face))
      (advice-add 'enable-theme :after #'eca-mcp--refresh-pill-gap-face)
      (advice-add 'disable-theme :after #'eca-mcp--refresh-pill-gap-face)))
  (eca-mcp--refresh-pill-gap-face))

(defun eca-mcp--apply-pill-spacing ()
  "Add `eca-mcp--row-spacing' to the newline of every line with a button pill."
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (let ((bol (line-beginning-position))
            (eol (line-end-position)))
        (when (and (< eol (point-max))
                   (text-property-not-all bol eol 'eca-button-pill nil))
          (put-text-property eol (1+ eol) 'line-spacing eca-mcp--row-spacing)))
      (forward-line 1))))

(defun eca-mcp--face (text face)
  "Return TEXT in FACE, shown with or without `font-lock-mode'."
  (propertize text 'face face 'font-lock-face face))

(defun eca-mcp--dim (text)
  "Return TEXT dimmed."
  (eca-mcp--face text 'shadow))

(defun eca-mcp--align-to (column)
  "Return blank space up to COLUMN, like 30 or (- right 10)."
  (propertize " " 'display `(space :align-to ,column)))

(defun eca-mcp--button-gap (column)
  "Return blank space up to COLUMN where a button starts.
At least one column wide, so that the button never touches the
text before it."
  (concat " " (eca-mcp--align-to column)))

(defun eca-mcp--center (label width)
  "Return LABEL centered in WIDTH columns."
  (let* ((pad (max 0 (- width (string-width label))))
         (left (/ pad 2)))
    (concat (make-string left ?\s) label (make-string (- pad left) ?\s))))

(defun eca-mcp--pill (keymap label face callback &optional width help action)
  "Return a button LABEL in FACE calling CALLBACK, drawn as a pill.
LABEL is centered in WIDTH columns, `eca-mcp--config-width' by
default.  HELP shows on hover.  ACTION names it, in its
`eca-mcp-action' property.  Its keymap inherits KEYMAP."
  (eca-mcp--ensure-pill-gap-face)
  (let* ((button (eca-buttonize
                  keymap
                  (propertize (eca-mcp--center label
                                               (or width eca-mcp--config-width))
                              'font-lock-face face)
                  callback))
         (pill-face (get-text-property 0 'face button))
         (merged-face (list 'eca-mcp--pill-gap-face pill-face)))
    (add-text-properties 0 (length button)
                         (append (list 'face merged-face
                                       'font-lock-face merged-face)
                                 (when help (list 'help-echo help))
                                 (when action (list 'eca-mcp-action action)))
                         button)
    button))

(defun eca-mcp--link (keymap text callback &optional face help)
  "Return TEXT in FACE, `link' by default, calling CALLBACK.
HELP shows on hover.  Its keymap inherits KEYMAP."
  (let ((link (eca-buttonize-link keymap
                                  (eca-mcp--face text (or face 'link))
                                  callback)))
    (if help (propertize link 'help-echo help) link)))

(defun eca-mcp--move-to (pos)
  "Move point to POS, also in the windows showing the buffer.
Do nothing when POS is nil."
  (when pos
    (goto-char pos)
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (set-window-point window pos))))

(defun eca-mcp--property-start (property value)
  "Return where the first text whose PROPERTY is VALUE starts, or nil.
PROPERTY is compared to VALUE with `equal'."
  (let ((pos (point-min))
        found)
    (while (and pos (not found) (< pos (point-max)))
      (if (equal (get-text-property pos property) value)
          (setq found pos)
        (setq pos (next-single-property-change pos property))))
    found))

;; Servers and their actions

(defun eca-mcp--builtin-p (server)
  "Return non-nil when SERVER is a built-in tool server, not an MCP one.
That is ECA's own tools and those of modules: the MCP actions,
which change the MCP servers of the config, don't apply to them."
  (or (member (plist-get server :type) '("native" "module"))
      (equal (plist-get server :name) "ECA")))

(defun eca-mcp--view-state (server)
  "Return the state the MCPs tab shows for SERVER.
That is its status and whether the config disables it, in one: a
disabled server is `disabled' whether it never ran, which the ECA
server tells as `disabled', or it ran, which it tells as `stopped'."
  (let ((status (plist-get server :status)))
    (pcase status
      ("running" 'running)
      ("starting" 'starting)
      ("stopping" 'stopping)
      ("requires-auth" 'needs-auth)
      ("failed" 'failed)
      ((or "stopped" "disabled" 'nil)
       (if (or (plist-get server :disabled) (equal status "disabled"))
           'disabled
         'stopped))
      (_ 'unknown))))

(defun eca-mcp--view-state-look (state)
  "Return (DOT LABEL FACE), how the MCPs tab shows STATE."
  (pcase state
    ('running '("●" "running" success))
    ('starting '("●" "starting…" warning))
    ('stopping '("●" "stopping…" shadow))
    ('needs-auth '("●" "needs auth" warning))
    ('failed '("●" "failed" error))
    ('stopped '("○" "stopped" shadow))
    ('disabled '("○" "disabled" shadow))
    (_ '("○" "unknown" shadow))))

(defun eca-mcp--row-runtime-action (server)
  "Return the action of the runtime button of MCP SERVER's row, or nil.
A plist of its :id, :label, :action, :face and :help.  It acts for
this session only: Stop, Start, Retry, Connect, or Start once for a
disabled server, which stays disabled.  A stopping server has none."
  (pcase (eca-mcp--view-state server)
    ((or 'running 'starting)
     (list :id 'stop :label "Stop" :action 'stop
           :face 'eca-mcp-details-button-stop-face
           :help "Stop it for this session"))
    ('failed
     (list :id 'retry :label "Retry" :action 'start
           :face 'eca-mcp-details-button-face
           :help "Start it again"))
    ('stopped
     (list :id 'start :label "Start" :action 'start
           :face 'eca-mcp-details-button-face
           :help "Start it for this session"))
    ('needs-auth
     (list :id 'connect :label "Connect" :action 'connect
           :face 'eca-mcp-details-button-connect-face
           :help "Sign in to it, in the browser"))
    ('disabled
     (list :id 'start-once :label "Start once" :action 'start
           :face 'eca-mcp-details-button-secondary-face
           :help "Start it for this session, keeping it disabled"))))

(defun eca-mcp--row-config-action (server)
  "Return the action of the config button of MCP SERVER's row.
A plist of its :id, :label, :action, :face and :help.  Every MCP
server has one, whatever its state: Enable when the config disables
it, else Disable."
  (if (plist-get server :disabled)
      (list :id 'enable :label "Enable" :action 'enable
            :face 'eca-mcp-details-button-enable-face
            :help "Enable it in the config, and start it")
    (list :id 'disable :label "Disable" :action 'disable
          :face 'eca-mcp-details-button-disable-face
          :help "Disable it in the config, and stop it")))

(defun eca-mcp--action-pill (session server action keymap &optional width)
  "Return the button doing ACTION on SERVER of SESSION.
ACTION is from `eca-mcp--row-runtime-action' or
`eca-mcp--row-config-action'.  Its label is centered in WIDTH
columns.  Its keymap inherits KEYMAP."
  (eca-mcp--pill keymap (plist-get action :label) (plist-get action :face)
                 (lambda ()
                   (eca-mcp--notify-server-action session server
                                                  (plist-get action :action)))
                 width (plist-get action :help) (plist-get action :id)))

(defun eca-mcp--endpoint (server)
  "Return the URL or the command line of SERVER, or nil.
The command line is for reading: its args are joined as they are,
unquoted."
  (or (plist-get server :url)
      (when-let* ((command (plist-get server :command)))
        (unless (string-empty-p command)
          (string-join (cons command (append (plist-get server :args) nil))
                       " ")))))

(defun eca-mcp--endpoint-short (server)
  "Return where SERVER is, short: the host of its URL, or its command."
  (let ((url (plist-get server :url)))
    (if (and url (string-match "\\`[a-z]+://\\([^/]+\\)\\(/.*\\)?\\'" url))
        (let ((host (match-string 1 url))
              (path (string-remove-suffix "/" (or (match-string 2 url) ""))))
          (if (or (string-empty-p path) (> (length path) 12))
              host
            (concat host path)))
      (eca-mcp--endpoint server))))

(defun eca-mcp--abbreviate-middle (string width)
  "Return STRING cut in its middle to WIDTH columns, when longer."
  (if (or (<= (string-width string) width) (< width 12))
      string
    (let* ((keep (1- width))
           (head (/ (* keep 2) 3)))
      (concat (substring string 0 head) "…"
              (substring string (- (length string) (- keep head)))))))

(defun eca-mcp--count (n noun)
  "Return N NOUNs, the noun dimmed."
  (concat (number-to-string n)
          (eca-mcp--dim (concat " " noun (if (= n 1) "" "s")))))

(defun eca-mcp--capabilities (server)
  "Return how many tools, prompts and resources SERVER has."
  (let ((prompts (length (plist-get server :prompts)))
        (resources (length (plist-get server :resources))))
    (mapconcat #'identity
               (delq nil
                     (list (eca-mcp--count (length (plist-get server :tools))
                                           "tool")
                           (when (> prompts 0)
                             (eca-mcp--count prompts "prompt"))
                           (when (> resources 0)
                             (eca-mcp--count resources "resource"))))
               (eca-mcp--dim " · "))))

(defun eca-mcp--summary (session server state keymap)
  "Return what the row of SERVER, in STATE, tells after its state.
What it brings while it runs, else what to do or where it is, never
the tools of its last run.  Links inherit KEYMAP; the one to the
stderr buffer shows SESSION's."
  (if (eca-mcp--builtin-p server)
      (string-join
       (delq nil (list (plist-get server :module)
                       (when (eq state 'running)
                         (eca-mcp--capabilities server))))
       (eca-mcp--dim " · "))
    (pcase state
      ('running (eca-mcp--capabilities server))
      ('needs-auth (eca-mcp--face "sign in to load its tools" 'warning))
      ('failed (concat (eca-mcp--face "couldn't start · " 'error)
                       (eca-mcp--link keymap "stderr"
                                      (lambda ()
                                        (eca-process-show-stderr session))
                                      nil "Show the stderr of the ECA server")))
      (_ (eca-mcp--dim (or (eca-mcp--endpoint-short server) ""))))))

;; Layout

(defun eca-mcp--layout-width (buffer)
  "Return the columns to lay the MCPs tab of BUFFER out in."
  (if-let* ((window (get-buffer-window buffer t)))
      (window-max-chars-per-line window)
    eca-mcp--default-width))

(defun eca-mcp--graphic-p (buffer)
  "Return non-nil when BUFFER shows in a graphic frame, or would."
  (if-let* ((window (get-buffer-window buffer t)))
      (display-graphic-p (window-frame window))
    (display-graphic-p)))

(defun eca-mcp--layout (servers width)
  "Return the columns of the rows of SERVERS in WIDTH columns.
A plist of :width, :name-width, :state-col, :summary-col, the label
width of the runtime buttons :runtime-width, and how far from the
right edge they start, :runtime-from-right.  The config buttons
start 10 columns from it.  `eca-mcp--insert-tab' adds :graphic,
whether it's for a graphic frame.  In a narrow window, names are
cut so that the buttons fit after the state."
  (let* ((runtime-width
          (apply #'max 7
                 (mapcar (lambda (server)
                           (if-let* ((action (and (not (eca-mcp--builtin-p server))
                                                  (eca-mcp--row-runtime-action server))))
                               (string-width (plist-get action :label))
                             0))
                         servers)))
         (runtime-from-right (+ runtime-width 13))
         (state-width
          (apply #'max 0 (mapcar (lambda (server)
                                   (min 10 (string-width
                                            (nth 1 (eca-mcp--view-state-look
                                                    (eca-mcp--view-state server))))))
                                 servers)))
         (name-width
          (max 8 (min 24
                      (apply #'max 4 (mapcar (lambda (server)
                                               (string-width (plist-get server :name)))
                                             servers))
                      (- width 5 2 state-width 1 runtime-from-right))))
         (state-col (+ 5 name-width 2)))
    (list :width width
          :name-width name-width
          :state-col state-col
          :summary-col (+ state-col 12)
          :runtime-width runtime-width
          :runtime-from-right runtime-from-right)))

;; Rows

(defun eca-mcp--fill-keymap (start end keymap)
  "Give KEYMAP to the text from START to END that has no keymap."
  (let ((pos start))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'keymap nil end)))
        (unless (get-text-property pos 'keymap)
          (put-text-property pos next 'keymap keymap))
        (setq pos next)))))

(defun eca-mcp--render-row (session server layout keymap)
  "Insert the row of SERVER of SESSION, and its details when expanded.
LAYOUT tells the columns, see `eca-mcp--layout'.  Buttons and links
inherit KEYMAP.  When asked to, see `eca-mcp--request-confirm-remove',
the row asks to confirm removing SERVER instead of telling its
summary."
  (let* ((name (plist-get server :name))
         (builtin (eca-mcp--builtin-p server))
         (state (eca-mcp--view-state server))
         (look (eca-mcp--view-state-look state))
         (expanded (member name eca-mcp--expanded))
         (summary-col (plist-get layout :summary-col))
         (runtime-col `(- right ,(plist-get layout :runtime-from-right)))
         (available (- (plist-get layout :width) summary-col
                       (plist-get layout :runtime-from-right) 2))
         (toggle (lambda () (eca-mcp--toggle-details session name)))
         (toggle-help (format "Show or hide the details of %s" name))
         (start (point)))
    (insert " "
            (eca-mcp--link keymap (if expanded "▾" "▸") toggle 'shadow toggle-help)
            " "
            (eca-mcp--face (nth 0 look) (nth 2 look))
            " "
            (propertize (eca-mcp--link keymap
                                       (truncate-string-to-width
                                        name (plist-get layout :name-width)
                                        nil nil "…")
                                       toggle 'bold toggle-help)
                        'eca-mcp-name t)
            (eca-mcp--align-to (plist-get layout :state-col))
            (eca-mcp--face (truncate-string-to-width
                            (if (eq state 'unknown)
                                (format "%s" (plist-get server :status))
                              (nth 1 look))
                            10 nil nil "…")
                           (nth 2 look)))
    (if (and (not builtin) (equal name eca-mcp--confirming-remove))
        (progn
          (when (>= available 10)
            (insert (eca-mcp--align-to summary-col)
                    (truncate-string-to-width
                     (eca-mcp--face (if (plist-get server :hasAuth)
                                        "Remove from config and sign out?"
                                      "Remove from config?")
                                    'warning)
                     available nil nil "…")))
          (insert (eca-mcp--button-gap runtime-col)
                  (eca-mcp--pill keymap "Remove" 'eca-mcp-details-button-remove-face
                                 (lambda () (eca-mcp--submit-remove-server session name))
                                 (plist-get layout :runtime-width)
                                 (format "Remove %s from the config" name)
                                 'confirm-remove)
                  (eca-mcp--button-gap '(- right 10))
                  (eca-mcp--pill keymap "Cancel" 'eca-mcp-details-button-secondary-face
                                 (lambda () (eca-mcp--cancel-confirm-remove session))
                                 nil "Keep it" 'cancel-remove)))
      (when (>= available 10)
        (let ((summary (eca-mcp--summary session server state keymap)))
          (unless (string-empty-p summary)
            (insert (eca-mcp--align-to summary-col)
                    (truncate-string-to-width summary available nil nil "…")))))
      (if builtin
          (insert (eca-mcp--button-gap '(- right 10))
                  (eca-mcp--dim (eca-mcp--center
                                 (if (equal (plist-get server :type) "module")
                                     "module"
                                   "built-in")
                                 9)))
        (when-let* ((action (eca-mcp--row-runtime-action server)))
          (insert (eca-mcp--button-gap runtime-col)
                  (eca-mcp--action-pill session server action keymap
                                        (plist-get layout :runtime-width))))
        (insert (eca-mcp--button-gap '(- right 10))
                (eca-mcp--action-pill session server
                                      (eca-mcp--row-config-action server)
                                      keymap))))
    (insert "\n")
    (put-text-property start (point) 'eca-mcp-row name)
    (when expanded
      (eca-mcp--render-details session server state layout keymap))
    (put-text-property start (point) 'eca-mcp-server name)
    (eca-mcp--fill-keymap start (point) eca-mcp--row-map)))

;; Details

(defun eca-mcp--insert-detail (label value &optional button)
  "Insert a line of the details of a server: LABEL, then VALUE.
VALUE wraps under itself.  BUTTON goes in the column of the config
buttons."
  (insert (propertize (concat (eca-mcp--dim eca-mcp--guide)
                              (eca-mcp--dim (string-pad label eca-mcp--label-width))
                              value
                              (when button
                                (concat (eca-mcp--button-gap '(- right 10)) button)))
                      'wrap-prefix (concat (eca-mcp--dim eca-mcp--guide)
                                           (make-string eca-mcp--label-width ?\s)))
          "\n"))

(defun eca-mcp--insert-detail-list (label items property)
  "Insert a line of the details listing the names of ITEMS, if any.
LABEL tells what they are, followed by how many.  Each name has its
item in PROPERTY, for `eca-mcp--eldoc-function', and its
description on hover."
  (unless (seq-empty-p items)
    (eca-mcp--insert-detail
     (format "%s %d" label (length items))
     (mapconcat (lambda (item)
                  (propertize (eca-mcp--face (plist-get item :name)
                                             (if (plist-get item :disabled)
                                                 'eca-mcp-details-tool-disabled-face
                                               'eca-mcp-details-tool-face))
                              property item
                              'help-echo (plist-get item :description)))
                items "  "))))

(defun eca-mcp--render-details (session server state layout keymap)
  "Insert the details of SERVER, in STATE, of SESSION.
Where it is, its login, why it doesn't run, what it brings, and the
rarer actions, Edit and Remove.  LAYOUT tells the columns, see
`eca-mcp--layout'.  Buttons and links inherit KEYMAP."
  (let ((builtin (eca-mcp--builtin-p server))
        (value-width (- (plist-get layout :width)
                        (length eca-mcp--guide) eca-mcp--label-width 1)))
    (when-let* ((module (plist-get server :module)))
      (eca-mcp--insert-detail "Module" module))
    (cond
     ((plist-get server :url)
      (let ((url (plist-get server :url)))
        (eca-mcp--insert-detail
         "URL" (propertize (eca-mcp--face (eca-mcp--abbreviate-middle url value-width)
                                          'eca-mcp-details-command-value-face)
                           'help-echo url))))
     ((eca-mcp--endpoint server)
      (eca-mcp--insert-detail
       "Command" (eca-mcp--face (eca-mcp--endpoint server)
                                'eca-mcp-details-command-value-face))))
    (cond
     ((eq state 'needs-auth)
      (eca-mcp--insert-detail "Auth" (eca-mcp--face "not signed in" 'warning)))
     ((plist-get server :hasAuth)
      (eca-mcp--insert-detail
       "Auth" (concat (eca-mcp--face "✓ " 'success)
                      ;; Leaving room for the button in a narrow window.
                      (if (>= value-width 34) "signed in with OAuth" "signed in"))
       (eca-mcp--pill keymap "Logout" 'eca-mcp-details-button-logout-face
                      (lambda () (eca-mcp--notify-server-action session server 'logout))
                      nil "Forget its login, then start it again" 'logout))))
    (pcase state
      ('failed
       (eca-mcp--insert-detail
        "Error" (concat (eca-mcp--face "Failed to start, details in the " 'error)
                        (eca-mcp--link keymap "stderr buffer"
                                       (lambda () (eca-process-show-stderr session))))))
      ('disabled
       (unless builtin
         (eca-mcp--insert-detail
          "Note" (eca-mcp--dim "Disabled in the config: ECA doesn't start it."))))
      ((guard (and (not builtin) (plist-get server :disabled)))
       (eca-mcp--insert-detail
        "Note" (eca-mcp--dim
                "Disabled in the config: ECA won't start it next time."))))
    (let ((tools (plist-get server :tools))
          (prompts (plist-get server :prompts))
          (resources (plist-get server :resources)))
      (cond
       ((not (eq state 'running))
        (eca-mcp--insert-detail
         "Tools" (eca-mcp--dim (pcase state
                                 ('disabled "start it once, or enable it, to list them")
                                 ('needs-auth "sign in to list them")
                                 ((or 'starting 'stopping) "listed while it runs")
                                 (_ "start it to list them")))))
       ((and (seq-empty-p tools) (seq-empty-p prompts) (seq-empty-p resources))
        (eca-mcp--insert-detail "Tools" (eca-mcp--dim "none")))
       (t
        (eca-mcp--insert-detail-list "Tools" tools 'eca-mcp-tool)
        (eca-mcp--insert-detail-list "Prompts" prompts 'eca-mcp-prompt)
        (eca-mcp--insert-detail-list "Resources" resources 'eca-mcp-resource))))
    (unless builtin
      (let ((name (plist-get server :name)))
        (insert (eca-mcp--dim eca-mcp--guide)
                (eca-mcp--align-to `(- right ,(plist-get layout :runtime-from-right)))
                (eca-mcp--pill keymap "Edit" 'eca-mcp-details-button-secondary-face
                               (lambda () (eca-mcp--edit-server session name))
                               (plist-get layout :runtime-width)
                               "Edit its URL or command" 'edit)
                (eca-mcp--button-gap '(- right 10))
                (eca-mcp--pill keymap "Remove" 'eca-mcp-details-button-remove-face
                               (lambda () (eca-mcp--request-confirm-remove session name))
                               nil "Remove it from the config" 'remove)
                "\n")))
    (insert "\n")))

;; Add server form rendering

(defun eca-mcp--field-face ()
  "Return the face of the input fields of the add form.
`eca-mcp-add-form-field-face' on a background lightly tinted by the
color of the text, unless that face sets one, or underlined where
the colors aren't known, as on some terminals."
  (if-let* ((tint (eca--tint-color 'default 0.08)))
      (list 'eca-mcp-add-form-field-face (list :background tint))
    '(eca-mcp-add-form-field-face (:underline t))))

(defun eca-mcp--form-line (label &rest parts)
  "Insert a line of the add form: LABEL, then PARTS."
  (insert (eca-mcp--dim " │ ")
          (eca-mcp--dim (string-pad (or label "") 11))
          (apply #'concat parts)
          "\n"))

(defun eca-mcp--form-field (keymap field value placeholder width callback)
  "Return the input box of the add form FIELD, WIDTH columns wide.
It shows VALUE, or PLACEHOLDER when VALUE is empty.  Actioning it
calls CALLBACK.  Its keymap inherits KEYMAP."
  (let* ((face (eca-mcp--field-face))
         (empty (string-empty-p (or value "")))
         (shown (truncate-string-to-width (if empty placeholder value)
                                          (- width 2) nil nil "…")))
    (propertize
     (eca-buttonize-link
      keymap
      (concat (eca-mcp--face " " face)
              (eca-mcp--face shown (if empty
                                       (append '(shadow (:slant italic)) face)
                                     face))
              (propertize " " 'face face 'font-lock-face face
                          'display `(space :width ,(max 1 (- width 1 (string-width shown))))))
      callback)
     'eca-mcp-form-field field)))

(defun eca-mcp--segmented (keymap options selected callback)
  "Return a choice among OPTIONS, the SELECTED one drawn as a button.
Choosing an option calls CALLBACK with it.  Buttons and links
inherit KEYMAP."
  (mapconcat (lambda (option)
               (if (equal option selected)
                   (eca-mcp--pill keymap option 'eca-mcp-details-button-face
                                  (lambda () (funcall callback option))
                                  (+ 2 (string-width option)))
                 (eca-mcp--link keymap
                                (eca-mcp--center option (+ 4 (string-width option)))
                                (lambda () (funcall callback option))
                                'shadow (format "Choose %s" option))))
             options " "))

(defun eca-mcp--scope-file (session scope)
  "Return the config file of SESSION the add form writes to for SCOPE."
  (if (equal scope "workspace")
      (if-let* ((folder (car (eca--session-workspace-folders session))))
          (abbreviate-file-name (expand-file-name ".eca/config.json" folder))
        "no workspace folder")
    (abbreviate-file-name (or (eca--session-global-config-path session)
                              "~/.config/eca/config.json"))))

(defun eca-mcp--render-form-list (session keymap label field separator add prompt)
  "Insert the entries of the add form list FIELD, and a link adding one.
LABEL names the list.  An entry is a name, SEPARATOR, then a value,
masked as it often is a secret.  The link ADD reads an entry with
PROMPT.  Links inherit KEYMAP; editing refreshes SESSION's tab."
  (let ((entries (plist-get eca-mcp--add-form-state field))
        (index 0))
    (dolist (entry entries)
      (let* ((at (string-match (regexp-quote separator) entry))
             (name (string-trim (substring entry 0 (or at (length entry)))))
             (i index))
        (eca-mcp--form-line (when (= i 0) label)
                            name
                            (eca-mcp--dim (if (equal separator "=") "=" ": "))
                            (eca-mcp--dim "••••••••")
                            "  "
                            (eca-mcp--link keymap "×"
                                           (lambda ()
                                             (eca-mcp--add-form-remove-entry field i session))
                                           nil (format "Remove %s" name))))
      (setq index (1+ index)))
    (eca-mcp--form-line (unless entries label)
                        (eca-mcp--link keymap add
                                       (lambda ()
                                         (eca-mcp--add-form-add-entry
                                          field prompt separator session))))))

(defun eca-mcp--render-add-form (session keymap layout)
  "Insert the form adding an MCP server to the config of SESSION.
LAYOUT tells the columns, see `eca-mcp--layout'.  Buttons and links
inherit KEYMAP."
  (let* ((state eca-mcp--add-form-state)
         (width (plist-get layout :width))
         (field-width (max 20 (min 56 (- width 18))))
         (edit (lambda (field prompt)
                 (lambda () (eca-mcp--add-form-edit-field field prompt session))))
         (choose (lambda (field)
                   (lambda (value) (eca-mcp--add-form-set field value session)))))
    (insert (eca-mcp--dim " ╭─ ")
            (eca-mcp--face "New MCP server" 'bold)
            (eca-mcp--dim (concat " " (make-string (max 0 (- width 21)) ?─)))
            "\n")
    (eca-mcp--form-line "Name" (eca-mcp--form-field
                                keymap :name (plist-get state :name) "e.g. github"
                                field-width (funcall edit :name "Server name: ")))
    (eca-mcp--form-line nil)
    (eca-mcp--form-line "Transport" (eca-mcp--segmented
                                     keymap '("stdio" "remote")
                                     (plist-get state :transport)
                                     (funcall choose :transport)))
    (eca-mcp--form-line nil)
    (if (equal (plist-get state :transport) "stdio")
        (progn
          (eca-mcp--form-line "Command" (eca-mcp--form-field
                                         keymap :command (plist-get state :command)
                                         "e.g. npx" field-width
                                         (funcall edit :command "Command: ")))
          (eca-mcp--form-line nil)
          (eca-mcp--form-line "Args" (eca-mcp--form-field
                                      keymap :args (plist-get state :args)
                                      "e.g. -y @modelcontextprotocol/server-github"
                                      field-width
                                      (funcall edit :args
                                               "Args, quoted when they have spaces: ")))
          (eca-mcp--form-line nil)
          (eca-mcp--render-form-list session keymap "Env" :env "="
                                     "+ add variable" "Env variable, KEY=VALUE: "))
      (eca-mcp--form-line "URL" (eca-mcp--form-field
                                 keymap :url (plist-get state :url)
                                 "e.g. https://example.com/mcp" field-width
                                 (funcall edit :url "URL: ")))
      (eca-mcp--form-line nil)
      (eca-mcp--render-form-list session keymap "Headers" :headers ":"
                                 "+ add header" "Header, Name: value: "))
    (eca-mcp--form-line nil)
    (eca-mcp--form-line "Scope"
                        (eca-mcp--segmented keymap '("global" "workspace")
                                            (plist-get state :scope)
                                            (funcall choose :scope))
                        (eca-mcp--dim (concat "   → "
                                              (eca-mcp--scope-file
                                               session (plist-get state :scope)))))
    (eca-mcp--form-line nil)
    (insert (eca-mcp--dim " │ ")
            (eca-mcp--align-to `(- right ,(plist-get layout :runtime-from-right)))
            (eca-mcp--pill keymap "Cancel" 'eca-mcp-details-button-secondary-face
                           (lambda () (eca-mcp--cancel-add-form session))
                           (plist-get layout :runtime-width) "Close the form" 'cancel-add)
            (eca-mcp--button-gap '(- right 10))
            (eca-mcp--pill keymap "Add" 'eca-mcp-details-button-face
                           (lambda () (eca-mcp--submit-add-server session))
                           nil "Add it to the config, and start it" 'submit-add)
            "\n")
    (insert (eca-mcp--dim (concat " ╰" (make-string (max 0 (- width 3)) ?─)))
            "\n\n")))

;; Header and footer

(defun eca-mcp--state-counts (servers width)
  "Return how many of SERVERS are in each state, in WIDTH columns.
With how many servers there are in front, when that fits."
  (let ((counts nil))
    (dolist (server servers)
      (let ((state (eca-mcp--view-state server)))
        (setf (alist-get state counts) (1+ (alist-get state counts 0)))))
    (let ((states
           (mapconcat
            (lambda (state)
              (let ((look (eca-mcp--view-state-look state)))
                (concat (eca-mcp--face (nth 0 look) (nth 2 look)) " "
                        (eca-mcp--face (number-to-string (alist-get state counts))
                                       'bold)
                        " "
                        (eca-mcp--dim (string-remove-suffix "…" (nth 1 look))))))
            (seq-filter (lambda (state) (alist-get state counts))
                        '(running starting needs-auth failed stopping stopped
                                  disabled unknown))
            "  "))
          (total (eca-mcp--dim (format "%d server%s   " (length servers)
                                       (if (= (length servers) 1) "" "s")))))
      (if (< (+ (string-width total) (string-width states)) (- width 2))
          (concat total states)
        states))))

(defun eca-mcp--render-header (session servers keymap layout)
  "Insert the header of the MCPs tab of SESSION.
The title, the Add server button unless its form is open, a link
to the docs and how many SERVERS are in each state.  LAYOUT tells
the columns, see `eca-mcp--layout'.  Buttons and links inherit
KEYMAP."
  (insert "\n " (eca-mcp--face "MCP servers" 'eca-settings-heading))
  (unless eca-mcp--add-form-state
    ;; Ending with the config buttons, whose text is smaller in
    ;; graphic frames, see `eca--button-face-attributes'.
    (insert (eca-mcp--align-to (if (plist-get layout :graphic)
                                   '(- right 14.5)
                                 '(- right 15)))
            (eca-mcp--pill keymap "+ Add server" 'eca-mcp-details-button-face
                           (lambda () (eca-mcp--open-add-form session))
                           12 "Add an MCP server to the config" 'add)))
  (let ((width (plist-get layout :width)))
    (insert "\n "
            (eca-mcp--dim (if (>= width 80)
                              "Tools, prompts and resources from MCP servers · "
                            "Tools from MCP servers · "))
            (eca-mcp--link keymap (if (>= width 80) "eca.dev/config/tools" "docs")
                           (lambda () (browse-url eca-mcp--docs-url))
                           nil eca-mcp--docs-url)
            "\n\n")
    (when servers
      (insert " " (eca-mcp--state-counts servers width) "\n\n"))))

(defun eca-mcp--render-empty (keymap)
  "Insert what the MCPs tab tells when no MCP server is configured.
Links inherit KEYMAP."
  (insert "   " (eca-mcp--face "No MCP servers yet." 'bold) "\n"
          "   " (eca-mcp--dim "Add one above, or see ")
          (eca-mcp--link keymap "eca.dev/config/tools"
                         (lambda () (browse-url eca-mcp--docs-url))
                         nil eca-mcp--docs-url)
          (eca-mcp--dim " for examples.")
          "\n"))

(defun eca-mcp--render-footer (width)
  "Insert the keys of the MCPs tab, wrapped between keys in WIDTH columns."
  (let ((column 1)
        (first t))
    (insert "\n ")
    (pcase-dolist (`(,key . ,description)
                   '(("RET" . "details") ("s" . "start/stop")
                     ("e" . "enable/disable") ("E" . "edit") ("D" . "remove")
                     ("+" . "add") ("g" . "refresh")))
      (let* ((hint (concat (eca-mcp--face key 'help-key-binding) " "
                           (eca-mcp--dim description)))
             (hint-width (string-width hint)))
        (cond
         (first (setq first nil))
         ((> (+ column 2 hint-width) (1- width))
          (insert "\n ")
          (setq column 1))
         (t (insert "  ")
            (setq column (+ column 2))))
        (insert hint)
        (setq column (+ column hint-width))))
    (insert "\n")))

;; Rendering

(defun eca-mcp--position-spec (pos)
  "Return where POS is, to find it again once the tab is rendered.
A list of the server at POS, the line of POS in it, the line of POS
in the buffer and its column."
  (save-excursion
    (goto-char pos)
    (let* ((name (get-text-property pos 'eca-mcp-server))
           (start (and name (eca-mcp--property-start 'eca-mcp-server name))))
      (list name
            (if start (count-lines start (line-beginning-position)) 0)
            (line-number-at-pos)
            (current-column)))))

(defun eca-mcp--spec-position (spec)
  "Return the position SPEC tells, see `eca-mcp--position-spec'.
On the same line of the same server when it's still there, else on
the same line of the buffer."
  (pcase-let ((`(,name ,server-line ,line ,column) spec))
    (save-excursion
      (let ((start (and name (eca-mcp--property-start 'eca-mcp-server name))))
        (if start
            (let ((end (or (next-single-property-change start 'eca-mcp-server)
                           (point-max))))
              (goto-char start)
              (forward-line server-line)
              (when (>= (point) end)
                (goto-char start)))
          (goto-char (point-min))
          (forward-line (1- line))))
      (move-to-column column)
      (point))))

(defun eca-mcp--forget-gone (servers)
  "Forget the details shown and the removal asked of gone servers.
That is of the servers not in SERVERS."
  (let ((names (mapcar (lambda (server) (plist-get server :name)) servers)))
    (setq eca-mcp--expanded
          (seq-filter (lambda (name) (member name names)) eca-mcp--expanded))
    (unless (member eca-mcp--confirming-remove names)
      (setq eca-mcp--confirming-remove nil))))

(defun eca-mcp--insert-tab (session buffer)
  "Insert the MCPs tab of SESSION, laid out for the window of BUFFER.
MCP servers first, then the built-in ones, in the order of their
names."
  (let* ((keymap (or (current-local-map) eca-settings-mode-map))
         (width (eca-mcp--layout-width buffer))
         (graphic (eca-mcp--graphic-p buffer))
         (servers (sort (copy-sequence (eca-vals (eca--session-tool-servers session)))
                        (lambda (a b)
                          (string-lessp (downcase (plist-get a :name))
                                        (downcase (plist-get b :name))))))
         (mcps (seq-remove #'eca-mcp--builtin-p servers))
         (builtins (seq-filter #'eca-mcp--builtin-p servers))
         (layout (append (list :graphic graphic)
                         (eca-mcp--layout servers width))))
    (setq eca-mcp--laid-out-for (cons width graphic))
    (eca-mcp--forget-gone servers)
    (eca-mcp--render-header session mcps keymap layout)
    (when eca-mcp--add-form-state
      (eca-mcp--render-add-form session keymap layout))
    (if mcps
        (dolist (server mcps)
          (eca-mcp--render-row session server layout keymap))
      (eca-mcp--render-empty keymap))
    (when builtins
      (insert "\n"
              (eca-mcp--dim (concat " ── built-in "
                                    (make-string (max 0 (- width 14)) ?─)))
              "\n")
      (dolist (server builtins)
        (eca-mcp--render-row session server layout keymap)))
    (eca-mcp--render-footer width)
    (when graphic
      (eca-mcp--apply-pill-spacing))))

(defun eca-mcp--render-server-details (session buffer)
  "Render the MCPs tab of SESSION into BUFFER.
Rendered again at each change of a server, the tab keeps point and
the scroll of its windows on the same server."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((inhibit-read-only t)
             (point-spec (eca-mcp--position-spec (point)))
             (window-specs
              (mapcar (lambda (window)
                        (list window
                              (eca-mcp--position-spec (window-start window))
                              (eca-mcp--position-spec (window-point window))))
                      (get-buffer-window-list buffer nil t))))
        (erase-buffer)
        (eca-mcp--insert-tab session buffer)
        (goto-char (eca-mcp--spec-position point-spec))
        (pcase-dolist (`(,window ,start-spec ,window-point-spec) window-specs)
          (set-window-start window (eca-mcp--spec-position start-spec) t)
          (set-window-point window (eca-mcp--spec-position window-point-spec)))))))

(defun eca-mcp--on-window-change (window)
  "Render the MCPs tab in WINDOW again when its layout would change.
That is when the width of WINDOW, or whether its frame is graphic,
differs from what the tab was laid out for."
  (when (and (window-live-p window)
             (eq (current-buffer) (window-buffer window)))
    (with-current-buffer (window-buffer window)
      (unless (equal eca-mcp--laid-out-for
                     (cons (window-max-chars-per-line window)
                           (display-graphic-p (window-frame window))))
        (with-demoted-errors "Error rendering the MCPs tab: %S"
          (when-let* ((session (eca-session)))
            (eca-mcp--render-server-details session (current-buffer))))))))

(defun eca-mcp--toggle-details (session name)
  "Show or hide the details of the server NAME in SESSION's MCPs tab."
  (setq eca-mcp--expanded
        (if (member name eca-mcp--expanded)
            (delete name eca-mcp--expanded)
          (cons name eca-mcp--expanded)))
  (eca-settings-refresh-tab "mcps" session))

;; Commands of the MCPs tab

(defun eca-mcp--server-at-point (&optional mcp-only)
  "Return the server at point and its session, as (SESSION . SERVER).
Signal a user error when there's none, or with MCP-ONLY when it's
built in."
  (let* ((session (eca-session))
         (name (get-text-property (point) 'eca-mcp-server))
         (server (and session name
                      (eca-get (eca--session-tool-servers session) name))))
    (eca-assert-session-running session)
    (unless server
      (user-error "No MCP server at point"))
    (when (and mcp-only (eca-mcp--builtin-p server))
      (user-error "%s is built in, not an MCP server of the config" name))
    (cons session server)))

(defun eca-mcp--toggle-details-at-point ()
  "Show or hide the details of the server at point."
  (interactive)
  (pcase-let ((`(,session . ,server) (eca-mcp--server-at-point)))
    (eca-mcp--toggle-details session (plist-get server :name))))

(defun eca-mcp--runtime-action-at-point ()
  "Do the runtime action of the MCP server at point, for this session.
That of the first button of its row: start, stop, retry or connect
it, or start a disabled one once, which keeps it disabled."
  (interactive)
  (pcase-let ((`(,session . ,server) (eca-mcp--server-at-point t)))
    (if-let* ((action (eca-mcp--row-runtime-action server)))
        (eca-mcp--notify-server-action session server (plist-get action :action))
      (user-error "MCP server %s is %s; try again shortly"
                  (plist-get server :name)
                  (or (plist-get server :status) "unknown")))))

(defun eca-mcp--config-action-at-point ()
  "Enable or disable the MCP server at point, in the config."
  (interactive)
  (pcase-let ((`(,session . ,server) (eca-mcp--server-at-point t)))
    (eca-mcp--notify-server-action
     session server (plist-get (eca-mcp--row-config-action server) :action))))

(defun eca-mcp--edit-at-point ()
  "Edit the URL or the command of the MCP server at point."
  (interactive)
  (pcase-let ((`(,session . ,server) (eca-mcp--server-at-point t)))
    (eca-mcp--edit-server session (plist-get server :name))))

(defun eca-mcp--remove-at-point ()
  "Remove the MCP server at point from the config, once confirmed."
  (interactive)
  (pcase-let ((`(,session . ,server) (eca-mcp--server-at-point t)))
    (let ((name (plist-get server :name)))
      (when (y-or-n-p (format "Remove MCP server %s from the config%s? "
                              name
                              (if (plist-get server :hasAuth)
                                  " and sign out"
                                "")))
        (eca-mcp--submit-remove-server session name)))))

(defun eca-mcp--logout-at-point ()
  "Sign out of the MCP server at point, forgetting its login."
  (interactive)
  (pcase-let ((`(,session . ,server) (eca-mcp--server-at-point t)))
    (unless (plist-get server :hasAuth)
      (user-error "MCP server %s has no login" (plist-get server :name)))
    (eca-mcp--notify-server-action session server 'logout)))

(defun eca-mcp--add-server ()
  "Open the form adding an MCP server to the config."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (eca-mcp--open-add-form session)))

(defun eca-mcp--row-starts ()
  "Return where the rows of the servers start, in order."
  (let ((pos (point-min))
        starts)
    (while (setq pos (text-property-not-all pos (point-max) 'eca-mcp-row nil))
      (push pos starts)
      (setq pos (next-single-property-change pos 'eca-mcp-row nil (point-max))))
    (nreverse starts)))

(defun eca-mcp--goto-row (start)
  "Move to the name in the row starting at START."
  (goto-char start)
  (when-let* ((name (text-property-any start (line-end-position) 'eca-mcp-name t)))
    (goto-char name)))

(defun eca-mcp--next-server (&optional n)
  "Move to the Nth next server of the MCPs tab, or previous if negative."
  (interactive "p")
  (let* ((n (or n 1))
         (starts (eca-mcp--row-starts))
         (current (1- (seq-count (lambda (start) (<= start (point))) starts)))
         (target (if (and (< current 0) (> n 0))
                     (1- n)
                   (+ current n))))
    (cond
     ((null starts) (user-error "No servers"))
     ((< target 0) (user-error "No previous server"))
     ((>= target (length starts)) (user-error "No next server"))
     (t (eca-mcp--goto-row (nth target starts))))))

(defun eca-mcp--previous-server (&optional n)
  "Move to the Nth previous server of the MCPs tab."
  (interactive "p")
  (eca-mcp--next-server (- (or n 1))))

;; Eldoc

(defun eca-mcp--format-input-schema-args (input-schema)
  "Format INPUT-SCHEMA properties into a list of readable arg description strings."
  (when-let* ((properties (plist-get input-schema :properties)))
    (let ((required (append (plist-get input-schema :required) nil))
          (args '()))
      (cl-loop for (key val) on properties by #'cddr
               do (let* ((name (substring (symbol-name key) 1))
                         (type (plist-get val :type))
                         (description (plist-get val :description))
                         (required? (member name required)))
                    (push (concat (propertize name 'face (if required? 'bold 'italic))
                                  (when type
                                    (concat " (" (propertize type 'face 'font-lock-type-face) ")"))
                                  (unless required?
                                    (propertize " [optional]" 'face 'shadow))
                                  (when description
                                    (concat ": " description)))
                          args)))
      (nreverse args))))

(defun eca-mcp--doc (name description args &rest extra)
  "Return the eldoc documentation of NAME, with DESCRIPTION.
ARGS, a list of argument descriptions, and EXTRA lines follow."
  (concat (propertize name 'face 'bold)
          (when description
            (concat ": " description))
          (when args
            (concat "\n"
                    (propertize "Args:" 'face 'font-lock-keyword-face)
                    "\n  "
                    (string-join args "\n  ")))
          (when-let* ((extra (delq nil extra)))
            (concat "\n" (string-join extra "\n")))))

(defun eca-mcp--prompt-args (prompt)
  "Return the descriptions of the arguments of the MCP PROMPT."
  (seq-map (lambda (arg)
             (let ((required (plist-get arg :required)))
               (concat (propertize (plist-get arg :name)
                                   'face (if required 'bold 'italic))
                       (unless required
                         (propertize " [optional]" 'face 'shadow))
                       (when-let* ((description (plist-get arg :description)))
                         (concat ": " description)))))
           (plist-get prompt :arguments)))

(defun eca-mcp--eldoc-function (cb &rest _ignored)
  "Eldoc function for the MCPs tab.
When point is on a tool, prompt or resource, call CB with its docs."
  (let ((tool (get-text-property (point) 'eca-mcp-tool))
        (prompt (get-text-property (point) 'eca-mcp-prompt))
        (resource (get-text-property (point) 'eca-mcp-resource)))
    (cond
     (tool
      (funcall cb (eca-mcp--doc
                   (plist-get tool :name)
                   (plist-get tool :description)
                   (eca-mcp--format-input-schema-args
                    (or (plist-get tool :parameters)
                        (plist-get tool :inputSchema)))))
      t)
     (prompt
      (funcall cb (eca-mcp--doc (plist-get prompt :name)
                                (plist-get prompt :description)
                                (eca-mcp--prompt-args prompt)))
      t)
     (resource
      (funcall cb (eca-mcp--doc
                   (plist-get resource :name)
                   (plist-get resource :description)
                   nil
                   (when-let* ((uri (plist-get resource :uri)))
                     (concat (propertize "URI: " 'face 'shadow) uri))
                   (when-let* ((type (plist-get resource :mimeType)))
                     (concat (propertize "Type: " 'face 'shadow) type))))
      t))))

;; Public

(defun eca-mcp-servers (session)
  "Return all servers that are not from eca server SESSION, the MCP servers."
  (eca-vals (eca-dissoc (eca--session-tool-servers session) "ECA")))

;;;###autoload
(defun eca-mcp-toggle-server ()
  "Select an MCP server and toggle its runtime state.
Running servers are stopped, stopped servers are started, and servers
requiring authentication are connected.  Persistent enablement is unchanged."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (let ((servers (sort (copy-sequence (eca-mcp-servers session))
                         (lambda (a b)
                           (string-lessp (plist-get a :name)
                                         (plist-get b :name))))))
      (unless servers
        (user-error "No MCP servers are configured"))
      (let* ((candidates (eca-mcp--server-candidates servers))
             (choice (completing-read "Toggle MCP server: "
                                      candidates nil t))
             (name (cdr (assoc choice candidates)))
             (server (eca-get (eca--session-tool-servers session) name)))
        (unless server
          (user-error "MCP server %s is no longer available" name))
        (let ((action (eca-mcp--server-runtime-action server)))
          (cond
           (action
            (eca-mcp--notify-server-action session server action))
           ((string= (plist-get server :status) "stopping")
            (user-error "MCP server %s is stopping; try again shortly"
                        name))
           (t
            (user-error "MCP server %s has unsupported status: %s"
                        name
                        (or (plist-get server :status) "unknown")))))))))

(defun eca-mcp--handle-mcp-server-updated (session _server)
  "Handle mcp SERVER updated for SESSION."
  (eca-settings-refresh-tab "mcps" session))

;;;###autoload
(defun eca-mcp-details ()
  "List MCP servers with their status and options.
Opens the settings panel focused on the MCPs tab."
  (interactive)
  (eca-settings "mcps"))

;; Settings tab

(defun eca-mcp--create-settings-buffer (session)
  "Create the MCP settings tab buffer for SESSION."
  (let ((buf (eca-settings--create-buffer "mcps" session)))
    (with-current-buffer buf
      (eca-settings-mode)
      (use-local-map eca-mcp-mode-map)
      (visual-line-mode)
      (add-hook 'eldoc-documentation-functions
                #'eca-mcp--eldoc-function nil t)
      (eldoc-mode 1)
      ;; Laid out for the width of its window, see
      ;; `eca-mcp--on-window-change'.
      (add-hook 'window-size-change-functions
                #'eca-mcp--on-window-change nil t)
      (add-hook 'window-buffer-change-functions
                #'eca-mcp--on-window-change nil t)
      (eca-settings--setup-tab-line "mcps" session)
      (eca-mcp--render-server-details session buf))
    buf))

(eca-settings-register-tab
 "mcps" "🔌 MCPs"
 #'eca-mcp--create-settings-buffer
 #'eca-mcp--render-server-details)

(provide 'eca-mcp)
;;; eca-mcp.el ends here

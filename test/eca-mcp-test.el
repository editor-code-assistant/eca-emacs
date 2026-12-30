;;; eca-mcp-test.el --- Tests for eca-mcp -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:
(require 'buttercup)
(require 'eca-mcp)

(defun eca-mcp-test--make-session (&rest servers)
  "Create a session containing SERVERS."
  (let ((session (make-eca--session)))
    (setf (eca--session-tool-servers session)
          (mapcar (lambda (server)
                    (cons (plist-get server :name) server))
                  servers))
    session))

(defun eca-mcp-test--plain (string)
  "Return STRING without text properties."
  (substring-no-properties string))

(describe "eca-mcp--server-runtime-action"
  (it "maps server states to immediate runtime actions"
    (expect (eca-mcp--server-runtime-action '(:status "running"))
            :to-equal 'stop)
    (expect (eca-mcp--server-runtime-action '(:status "starting"))
            :to-equal 'stop)
    (expect (eca-mcp--server-runtime-action '(:status "stopped"))
            :to-equal 'start)
    (expect (eca-mcp--server-runtime-action '(:status "failed"))
            :to-equal 'start)
    (expect (eca-mcp--server-runtime-action '(:status "disabled"))
            :to-equal 'start)
    (expect (eca-mcp--server-runtime-action '(:status "requires-auth"))
            :to-equal 'connect)
    (expect (eca-mcp--server-runtime-action '(:status "stopping"))
            :to-be nil)
    (expect (eca-mcp--server-runtime-action '(:status "unknown"))
            :to-be nil)))

(describe "eca-mcp--server-state-label"
  (it "uses human-readable operational states"
    (expect (eca-mcp--server-state-label '(:status "running"))
            :to-equal "Running")
    (expect (eca-mcp--server-state-label '(:status "starting"))
            :to-equal "Starting")
    (expect (eca-mcp--server-state-label '(:status "stopping"))
            :to-equal "Stopping")
    (expect (eca-mcp--server-state-label '(:status "stopped"))
            :to-equal "Stopped")
    (expect (eca-mcp--server-state-label '(:status "disabled"))
            :to-equal "Stopped")
    (expect (eca-mcp--server-state-label '(:status "failed"))
            :to-equal "Failed")
    (expect (eca-mcp--server-state-label '(:status "requires-auth"))
            :to-equal "Needs auth")
    (expect (eca-mcp--server-state-label '(:status "unknown"))
            :to-equal "Unknown")))

(describe "eca-mcp--server-action-label"
  (it "uses concise action labels"
    (expect (eca-mcp--server-action-label '(:status "running"))
            :to-equal "Stop")
    (expect (eca-mcp--server-action-label '(:status "stopped"))
            :to-equal "Start")
    (expect (eca-mcp--server-action-label '(:status "failed"))
            :to-equal "Retry")
    (expect (eca-mcp--server-action-label '(:status "requires-auth"))
            :to-equal "Connect")
    (expect (eca-mcp--server-action-label '(:status "stopping"))
            :to-equal "Wait")
    (expect (eca-mcp--server-action-label '(:status "unknown"))
            :to-equal "Unavailable")))

(describe "eca-mcp--status-face"
  (it "matches the settings status color semantics"
    (expect (eca-mcp--status-face "running") :to-equal 'success)
    (expect (eca-mcp--status-face "starting") :to-equal 'warning)
    (expect (eca-mcp--status-face "failed") :to-equal 'error)
    (expect (eca-mcp--status-face "stopped") :to-equal 'shadow)
    (expect (eca-mcp--status-face "stopping") :to-equal 'shadow)
    (expect (eca-mcp--status-face "disabled") :to-equal 'shadow)
    (expect (eca-mcp--status-face "requires-auth")
            :to-equal 'eca-mcp-details-requires-auth-face)))

(describe "eca-mcp--server-candidates"
  (it "aligns names and states using display widths"
    (let* ((servers '((:name "界" :status "running")
                      (:name "abc" :status "requires-auth")))
           (candidates (eca-mcp--server-candidates servers))
           (running (eca-mcp-test--plain (caar candidates)))
           (auth (eca-mcp-test--plain (caadr candidates))))
      (expect (string-width
               (substring running 0 (string-match "Running" running)))
              :to-equal 5)
      (expect (string-width
               (substring auth 0 (string-match "Needs auth" auth)))
              :to-equal 5)
      (expect (string-width
               (substring running 0 (string-match "Stop" running)))
              :to-equal 17)
      (expect (string-width
               (substring auth 0 (string-match "Connect" auth)))
              :to-equal 17)))

  (it "colors only the state and omits disabled configuration"
    (let* ((server '(:name "database" :status "disabled" :disabled t))
           (candidate (eca-mcp--server-candidate server 8 7))
           (state-position (string-match "Stopped" candidate))
           (action-position (string-match "Start" candidate)))
      (expect (eca-mcp-test--plain candidate)
              :to-equal "database  Stopped  Start")
      (expect (get-text-property 0 'face candidate) :to-be nil)
      (expect (get-text-property 8 'face candidate) :to-be nil)
      (expect (get-text-property state-position 'face candidate)
              :to-equal 'shadow)
      (expect (get-text-property (+ state-position 7) 'face candidate)
              :to-be nil)
      (expect (get-text-property action-position 'face candidate)
              :to-be nil))))

(describe "eca-mcp-servers"
  (it "excludes the built-in ECA server"
    (let* ((eca '(:name "ECA" :status "running"))
           (github '(:name "github" :status "stopped"))
           (session (eca-mcp-test--make-session eca github)))
      (expect (eca-mcp-servers session) :to-equal (list github)))))

(describe "eca-mcp--notify-server-action"
  (it "sends the existing start, stop, and connect notifications"
    (let ((session (make-eca--session))
          (server '(:name "github")))
      (spy-on 'eca-api-notify)
      (eca-mcp--notify-server-action session server 'start)
      (eca-mcp--notify-server-action session server 'stop)
      (eca-mcp--notify-server-action session server 'connect)
      (expect 'eca-api-notify :to-have-been-called-with
              session
              :method "mcp/startServer"
              :params '(:name "github"))
      (expect 'eca-api-notify :to-have-been-called-with
              session
              :method "mcp/stopServer"
              :params '(:name "github"))
      (expect 'eca-api-notify :to-have-been-called-with
              session
              :method "mcp/connectServer"
              :params '(:name "github")))))

(describe "eca-mcp-toggle-server"
  (it "sorts filterable candidates and performs the selected action"
    (let* ((eca '(:name "ECA" :status "running"))
           (zeta '(:name "zeta" :status "running"))
           (alpha '(:name "alpha" :status "stopped"))
           (session (eca-mcp-test--make-session eca zeta alpha))
           seen-candidates
           seen-predicate
           seen-require-match)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-api-notify)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt collection predicate require-match &rest _)
                (setq seen-candidates
                      (mapcar (lambda (candidate)
                                (eca-mcp-test--plain (car candidate)))
                              collection)
                      seen-predicate predicate
                      seen-require-match require-match)
                (substring-no-properties (caar collection))))
      (eca-mcp-toggle-server)
      (expect seen-candidates
              :to-equal '("alpha  Stopped  Start"
                          "zeta   Running  Stop"))
      (expect seen-predicate :to-be nil)
      (expect seen-require-match :to-be-truthy)
      (expect 'eca-api-notify :to-have-been-called-with
              session
              :method "mcp/startServer"
              :params '(:name "alpha"))))

  (it "uses the latest server state after completion"
    (let* ((server '(:name "alpha" :status "stopped"))
           (session (eca-mcp-test--make-session server)))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-api-notify)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt collection &rest _)
                (setf (eca--session-tool-servers session)
                      (eca-assoc (eca--session-tool-servers session)
                                 "alpha"
                                 '(:name "alpha" :status "running")))
                (caar collection)))
      (eca-mcp-toggle-server)
      (expect 'eca-api-notify :to-have-been-called-with
              session
              :method "mcp/stopServer"
              :params '(:name "alpha"))))

  (it "reports when the selected server was removed"
    (let* ((server '(:name "alpha" :status "stopped"))
           (session (eca-mcp-test--make-session server)))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-api-notify)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt collection &rest _)
                (setf (eca--session-tool-servers session)
                      (eca-dissoc (eca--session-tool-servers session)
                                  "alpha"))
                (caar collection)))
      (expect (eca-mcp-toggle-server) :to-throw 'user-error)
      (expect 'eca-api-notify :not :to-have-been-called)))

  (it "does not act while the selected server is stopping"
    (let* ((server '(:name "browser" :status "stopping"))
           (session (eca-mcp-test--make-session server)))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-api-notify)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt collection &rest _)
                (caar collection)))
      (expect (eca-mcp-toggle-server) :to-throw 'user-error)
      (expect 'eca-api-notify :not :to-have-been-called)))

  (it "rejects an unsupported server status"
    (let* ((server '(:name "custom" :status "unknown"))
           (session (eca-mcp-test--make-session server)))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-api-notify)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt collection &rest _)
                (caar collection)))
      (expect (eca-mcp-toggle-server) :to-throw 'user-error)
      (expect 'eca-api-notify :not :to-have-been-called)))

  (it "reports when no configured MCP servers are available"
    (let ((session
           (eca-mcp-test--make-session
            '(:name "ECA" :status "running"))))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'completing-read)
      (expect (eca-mcp-toggle-server) :to-throw 'user-error)
      (expect 'completing-read :not :to-have-been-called))))

;;; The MCPs tab

(defvar eca-mcp-test--session-id 1000
  "Last id of the sessions of the tab tests, unique like their buffers.")

(defun eca-mcp-test--with-tab (servers fn &optional prepare)
  "Call FN with the session of SERVERS, in its MCPs tab.
PREPARE gets the session before the tab exists.  The tab is killed
afterwards."
  (let ((session (apply #'eca-mcp-test--make-session servers))
        buffer)
    (setf (eca--session-id session) (cl-incf eca-mcp-test--session-id))
    (when prepare
      (funcall prepare session))
    (spy-on 'eca-session :and-return-value session)
    (unwind-protect
        (progn
          (setq buffer (eca-mcp--create-settings-buffer session))
          (with-current-buffer buffer
            (funcall fn session)))
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun eca-mcp-test--bounds (name &optional row-only)
  "Return (START . END) of the server NAME in the tab.
With ROW-ONLY, of its row only."
  (let ((start (eca-mcp--property-start 'eca-mcp-server name)))
    (cons start
          (if row-only
              (save-excursion (goto-char start) (line-end-position))
            (or (next-single-property-change start 'eca-mcp-server)
                (point-max))))))

(defun eca-mcp-test--actions (name &optional row-only)
  "Return the actions of the buttons of the server NAME.
With ROW-ONLY, of its row only."
  (pcase-let ((`(,start . ,end) (eca-mcp-test--bounds name row-only)))
    (let ((pos start)
          actions)
      (while (< pos end)
        (when-let* ((action (get-text-property pos 'eca-mcp-action)))
          (push action actions))
        (setq pos (next-single-property-change pos 'eca-mcp-action nil end)))
      (nreverse actions))))

(defun eca-mcp-test--text (name &optional row-only)
  "Return the text of the server NAME in the tab.
With ROW-ONLY, of its row only."
  (pcase-let ((`(,start . ,end) (eca-mcp-test--bounds name row-only)))
    (buffer-substring-no-properties start end)))

(defun eca-mcp-test--goto (name)
  "Move to the row of the server NAME."
  (goto-char (eca-mcp--property-start 'eca-mcp-row name)))

(defun eca-mcp-test--press (action &optional name)
  "Press the button ACTION, of the server NAME when given."
  (let* ((start (if name
                    (eca-mcp--property-start 'eca-mcp-server name)
                  (point-min)))
         (pos (text-property-any start (point-max) 'eca-mcp-action action)))
    (unless pos
      (error "No %s button" action))
    (goto-char pos)
    (funcall (get-text-property pos 'eca-button-on-action))))

(defun eca-mcp-test--request (method)
  "Return the params of the request METHOD sent, or nil."
  (when-let* ((args (seq-find (lambda (args)
                                (equal (plist-get (cdr args) :method) method))
                              (spy-calls-all-args 'eca-api-request-async))))
    (plist-get (cdr args) :params)))

(defun eca-mcp-test--states ()
  "Return an MCP server in each state the ECA server tells."
  (list '(:type "mcp" :name "a-running" :status "running"
                :tools [(:name "search" :description "Searches.")])
        '(:type "mcp" :name "b-starting" :status "starting")
        '(:type "mcp" :name "c-stopping" :status "stopping")
        '(:type "mcp" :name "d-needs-auth" :status "requires-auth")
        '(:type "mcp" :name "e-failed" :status "failed")
        '(:type "mcp" :name "f-stopped" :status "stopped"
                :tools [(:name "stale_tool")])
        '(:type "mcp" :name "g-disabled" :status "disabled" :disabled t)
        '(:type "mcp" :name "h-disabled-ran" :status "stopped" :disabled t
                :tools [(:name "old_tool")])
        '(:type "mcp" :name "i-disabled-running" :status "running"
                :disabled t)))

(describe "eca-mcp--view-state"
  (it "merges the status and the disabled flag of a server"
    (expect (eca-mcp--view-state '(:status "running")) :to-be 'running)
    (expect (eca-mcp--view-state '(:status "starting")) :to-be 'starting)
    (expect (eca-mcp--view-state '(:status "stopping")) :to-be 'stopping)
    (expect (eca-mcp--view-state '(:status "requires-auth"))
            :to-be 'needs-auth)
    (expect (eca-mcp--view-state '(:status "failed")) :to-be 'failed)
    (expect (eca-mcp--view-state '(:status "stopped")) :to-be 'stopped)
    (expect (eca-mcp--view-state '(:status "running" :disabled t))
            :to-be 'running)
    (expect (eca-mcp--view-state '(:status "foo")) :to-be 'unknown))

  (it "tells a disabled server disabled, whether it ran or not"
    (expect (eca-mcp--view-state '(:status "disabled" :disabled t))
            :to-be 'disabled)
    (expect (eca-mcp--view-state '(:status "stopped" :disabled t))
            :to-be 'disabled)
    (expect (eca-mcp--view-state '(:status "disabled")) :to-be 'disabled)))

(describe "the MCPs tab"
  (it "gives every MCP server its config button, and a runtime one per state"
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (_session)
       (expect (mapcar (lambda (server)
                         (let ((name (plist-get server :name)))
                           (cons name (eca-mcp-test--actions name t))))
                       (eca-mcp-test--states))
               :to-equal
               '(("a-running" stop disable)
                 ("b-starting" stop disable)
                 ("c-stopping" disable)
                 ("d-needs-auth" connect disable)
                 ("e-failed" retry disable)
                 ("f-stopped" start disable)
                 ("g-disabled" start-once enable)
                 ("h-disabled-ran" start-once enable)
                 ("i-disabled-running" stop enable))))))

  (it "shows a disabled server the same, whether it ran or not"
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (_session)
       (expect (eca-mcp-test--text "g-disabled" t)
               :to-match "○ g-disabled disabled")
       (expect (eca-mcp-test--text "h-disabled-ran" t)
               :to-match "○ h-disabled-ran disabled"))))

  (it "counts the tools of running servers, never those of a last run"
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (_session)
       (expect (eca-mcp-test--text "a-running" t) :to-match "1 tool\\b")
       (setq eca-mcp--expanded '("f-stopped" "h-disabled-ran"))
       (eca-settings-refresh-tab "mcps" (eca-session))
       (expect (eca-mcp-test--text "f-stopped") :not :to-match "tool\\b")
       (expect (eca-mcp-test--text "f-stopped") :not :to-match "stale_tool")
       (expect (eca-mcp-test--text "f-stopped")
               :to-match "start it to list them")
       (expect (eca-mcp-test--text "h-disabled-ran")
               :not :to-match "old_tool")
       (expect (eca-mcp-test--text "h-disabled-ran")
               :to-match "start it once, or enable it, to list them"))))

  (it "lists the tools of a running server in its details, for eldoc"
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (session)
       (expect (eca-mcp-test--text "a-running") :not :to-match "search")
       (eca-mcp--toggle-details session "a-running")
       (expect (eca-mcp-test--text "a-running") :to-match "Tools 1 +search")
       (let ((pos (text-property-not-all (point-min) (point-max)
                                         'eca-mcp-tool nil))
             doc)
         (expect (plist-get (get-text-property pos 'eca-mcp-tool) :name)
                 :to-equal "search")
         (goto-char pos)
         (eca-mcp--eldoc-function (lambda (d &rest _) (setq doc d)))
         (expect (substring-no-properties doc)
                 :to-equal "search: Searches.")))))

  (it "puts built-in servers last, without MCP buttons"
    (eca-mcp-test--with-tab
     (list '(:type "native" :name "ECA" :status "running"
                   :tools [(:name "read_file")])
           '(:type "module" :name "jira" :module "acme/jira" :status "running"
                   :tools [(:name "jira__issue")])
           '(:type "mcp" :name "zeta" :status "running"))
     (lambda (_session)
       (expect (eca-mcp-test--actions "ECA") :to-be nil)
       (expect (eca-mcp-test--actions "jira") :to-be nil)
       (expect (eca-mcp-test--text "ECA" t) :to-match "built-in")
       (expect (eca-mcp-test--text "jira" t) :to-match "acme/jira · 1 tool")
       (expect (eca-mcp-test--text "jira" t) :to-match "module")
       (let ((separator (save-excursion
                          (goto-char (point-min))
                          (search-forward "── built-in"))))
         (expect (eca-mcp--property-start 'eca-mcp-row "zeta")
                 :to-be-less-than separator)
         (expect (eca-mcp--property-start 'eca-mcp-row "ECA")
                 :to-be-greater-than separator)))))

  (it "keeps Logout in the details of a failed server with a login"
    (eca-mcp-test--with-tab
     (list '(:type "mcp" :name "slack" :status "failed" :hasAuth t
                   :url "https://example.com/mcp"))
     (lambda (session)
       (eca-mcp--toggle-details session "slack")
       (expect (eca-mcp-test--actions "slack")
               :to-equal '(retry disable logout edit remove))
       (expect (eca-mcp-test--text "slack") :to-match "Failed to start"))))

  (it "drops the summary in a narrow window, never the buttons"
    (spy-on 'eca-mcp--layout-width :and-return-value 50)
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (_session)
       (expect (eca-mcp-test--text "a-running" t) :not :to-match "tool")
       (expect (eca-mcp-test--actions "a-running" t)
               :to-equal '(stop disable)))))

  (it "spaces button rows via line-spacing in graphic frames without scaled-font spacers"
    (eca-mcp-test--with-tab
     (list '(:type "mcp" :name "a" :status "running")
           '(:type "mcp" :name "b" :status "stopped"))
     (lambda (session)
       (expect (text-property-any (point-min) (point-max) 'line-spacing eca-mcp--row-spacing)
               :to-be nil)
       (spy-on 'eca-mcp--graphic-p :and-return-value t)
       (eca-settings-refresh-tab "mcps" session)
       (expect (text-property-any (point-min) (point-max) 'line-spacing eca-mcp--row-spacing)
               :to-be-truthy)
       (expect (text-property-any (point-min) (point-max) 'face '(:height 0.3))
               :to-be nil)
       (let ((pos (text-property-not-all (point-min) (point-max) 'eca-button-pill nil)))
         (expect pos :to-be-truthy)
         (expect (memq 'eca-mcp--pill-gap-face (get-text-property pos 'face))
                 :to-be-truthy)))))

  (it "counts the servers in each state"
    (eca-mcp-test--with-tab
     (list '(:type "mcp" :name "a" :status "running")
           '(:type "mcp" :name "b" :status "disabled" :disabled t)
           '(:type "mcp" :name "c" :status "stopped" :disabled t))
     (lambda (_session)
       (expect (buffer-string)
               :to-match "3 servers +● 1 running +○ 2 disabled"))))

  (it "lays itself out again when the width of its window changes"
    (eca-mcp-test--with-tab
     (list '(:type "mcp" :name "a" :status "running"))
     (lambda (_session)
       (expect eca-mcp--laid-out-for
               :to-equal (cons eca-mcp--default-width (display-graphic-p)))
       (set-window-buffer (selected-window) (current-buffer))
       (eca-mcp--on-window-change (selected-window))
       (expect eca-mcp--laid-out-for
               :to-equal (cons (window-max-chars-per-line (selected-window))
                               (display-graphic-p))))))

  (it "keeps point on the same server when the tab renders again"
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (session)
       (eca-mcp-test--goto "f-stopped")
       (forward-char 6)
       (setf (eca--session-tool-servers session)
             (eca-assoc (eca--session-tool-servers session)
                        "aa-new" '(:type "mcp" :name "aa-new"
                                         :status "running")))
       (eca-settings-refresh-tab "mcps" session)
       (expect (get-text-property (point) 'eca-mcp-server)
               :to-equal "f-stopped")))))

(describe "the buttons of the MCPs tab"
  (it "send the action of each button"
    (spy-on 'eca-api-notify)
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (session)
       (eca-mcp-test--press 'stop "a-running")
       (eca-mcp-test--press 'connect "d-needs-auth")
       (eca-mcp-test--press 'retry "e-failed")
       (eca-mcp-test--press 'start-once "g-disabled")
       (eca-mcp-test--press 'enable "g-disabled")
       (eca-mcp-test--press 'disable "f-stopped")
       (expect (mapcar (lambda (args)
                         (list (plist-get (cdr args) :method)
                               (plist-get (plist-get (cdr args) :params)
                                          :name)))
                       (spy-calls-all-args 'eca-api-notify))
               :to-equal '(("mcp/stopServer" "a-running")
                           ("mcp/connectServer" "d-needs-auth")
                           ("mcp/startServer" "e-failed")
                           ("mcp/startServer" "g-disabled")
                           ("mcp/enableServer" "g-disabled")
                           ("mcp/disableServer" "f-stopped")))
       (expect 'eca-api-notify :to-have-been-called-with
               session :method "mcp/stopServer" :params '(:name "a-running")))))

  (it "send Logout from the details"
    (spy-on 'eca-api-notify)
    (eca-mcp-test--with-tab
     (list '(:type "mcp" :name "glean" :status "running" :hasAuth t
                   :url "https://example.com/mcp"))
     (lambda (session)
       (eca-mcp--toggle-details session "glean")
       (eca-mcp-test--press 'logout "glean")
       (expect 'eca-api-notify :to-have-been-called-with
               session :method "mcp/logoutServer" :params '(:name "glean"))))))

(describe "the keys of the MCPs tab"
  (it "act on the server at point, also over other keymaps"
    (spy-on 'eca-api-notify)
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (session)
       (eca-mcp-test--goto "a-running")
       (expect (key-binding (kbd "s")) :to-be 'eca-mcp--runtime-action-at-point)
       (expect (get-text-property (point) 'keymap) :to-be eca-mcp--row-map)
       (eca-mcp--runtime-action-at-point)
       (expect 'eca-api-notify :to-have-been-called-with
               session :method "mcp/stopServer" :params '(:name "a-running"))
       (eca-mcp-test--goto "g-disabled")
       (eca-mcp--runtime-action-at-point)
       (expect 'eca-api-notify :to-have-been-called-with
               session :method "mcp/startServer" :params '(:name "g-disabled"))
       (eca-mcp--config-action-at-point)
       (expect 'eca-api-notify :to-have-been-called-with
               session :method "mcp/enableServer" :params '(:name "g-disabled")))))

  (it "have nothing to start or stop while a server is stopping"
    (spy-on 'eca-api-notify)
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (_session)
       (eca-mcp-test--goto "c-stopping")
       (expect (eca-mcp--runtime-action-at-point) :to-throw 'user-error)
       (expect 'eca-api-notify :not :to-have-been-called))))

  (it "do no MCP action on built-in servers, nor logout without a login"
    (spy-on 'eca-api-notify)
    (eca-mcp-test--with-tab
     (list '(:type "native" :name "ECA" :status "running")
           '(:type "mcp" :name "a" :status "running"))
     (lambda (_session)
       (eca-mcp-test--goto "ECA")
       (expect (eca-mcp--runtime-action-at-point) :to-throw 'user-error)
       (expect (eca-mcp--config-action-at-point) :to-throw 'user-error)
       (eca-mcp-test--goto "a")
       (expect (eca-mcp--logout-at-point) :to-throw 'user-error)
       (expect 'eca-api-notify :not :to-have-been-called))))

  (it "show and hide the details of the server at point, staying on it"
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (_session)
       (eca-mcp-test--goto "a-running")
       (eca-mcp--toggle-details-at-point)
       (expect (eca-mcp-test--text "a-running") :to-match "search")
       (expect (get-text-property (point) 'eca-mcp-server)
               :to-equal "a-running")
       (eca-mcp--toggle-details-at-point)
       (expect (eca-mcp-test--text "a-running") :not :to-match "search"))))

  (it "move between servers with n and p"
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (_session)
       (goto-char (point-min))
       (eca-mcp--next-server)
       (expect (get-text-property (point) 'eca-mcp-server)
               :to-equal "a-running")
       (expect (get-text-property (point) 'eca-mcp-name) :to-be t)
       (eca-mcp--next-server 2)
       (expect (get-text-property (point) 'eca-mcp-server)
               :to-equal "c-stopping")
       (eca-mcp--previous-server)
       (expect (get-text-property (point) 'eca-mcp-server)
               :to-equal "b-starting")
       (eca-mcp--previous-server)
       (expect (eca-mcp--previous-server) :to-throw 'user-error)))))

(describe "editing an MCP server"
  (it "sends its new URL"
    (spy-on 'eca-api-request-async)
    (spy-on 'read-string :and-return-value " https://new.example.com/mcp ")
    (eca-mcp-test--with-tab
     (list '(:type "mcp" :name "remote" :status "running"
                   :url "https://old.example.com/mcp"))
     (lambda (_session)
       (eca-mcp-test--goto "remote")
       (eca-mcp--edit-at-point)
       (expect 'read-string :to-have-been-called-with
               "URL of remote: " "https://old.example.com/mcp")
       (expect (eca-mcp-test--request "mcp/updateServer")
               :to-equal '(:name "remote"
                                 :url "https://new.example.com/mcp")))))

  (it "sends its new command and args, quoted ones round-tripping"
    (let (args-shown)
      (spy-on 'eca-api-request-async)
      (spy-on 'read-string :and-call-fake
              (lambda (prompt &optional initial &rest _)
                (if (string-prefix-p "Command" prompt)
                    initial
                  (setq args-shown initial)
                  "-c \"echo hi && exec npx\" --flag")))
      (eca-mcp-test--with-tab
       (list '(:type "mcp" :name "chrome" :status "stopped" :command "sh"
                     :args ["-c" "mkdir -p \"$x\" && exec npx"]))
       (lambda (session)
         (eca-mcp--toggle-details session "chrome")
         (eca-mcp-test--press 'edit "chrome")
         (expect args-shown :to-equal "-c \"mkdir -p \\\"$x\\\" && exec npx\"")
         (expect (eca-mcp-test--request "mcp/updateServer")
                 :to-equal '(:name "chrome" :command "sh"
                                   :args ["-c" "echo hi && exec npx"
                                          "--flag"]))))))

  (it "sends nothing when nothing changed"
    (spy-on 'eca-api-request-async)
    (spy-on 'read-string :and-call-fake
            (lambda (_prompt &optional initial &rest _) initial))
    (eca-mcp-test--with-tab
     (list '(:type "mcp" :name "chrome" :status "stopped" :command "sh"
                   :args ["-c" "mkdir -p \"$x\" && exec npx"]))
     (lambda (_session)
       (eca-mcp-test--goto "chrome")
       (eca-mcp--edit-at-point)
       (expect 'eca-api-request-async :not :to-have-been-called)))))

(describe "removing an MCP server"
  (it "asks in its row, Remove at point, then removes it"
    (spy-on 'eca-api-request-async)
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (session)
       (eca-mcp--toggle-details session "f-stopped")
       (eca-mcp-test--press 'remove "f-stopped")
       (expect (eca-mcp-test--actions "f-stopped" t)
               :to-equal '(confirm-remove cancel-remove))
       (expect (eca-mcp-test--text "f-stopped" t)
               :to-match "Remove from config\\?")
       (expect (get-text-property (point) 'eca-mcp-action)
               :to-be 'confirm-remove)
       (expect (eca-mcp-test--request "mcp/removeServer") :to-be nil)
       (eca-mcp-test--press 'confirm-remove "f-stopped")
       (expect (eca-mcp-test--request "mcp/removeServer")
               :to-equal '(:name "f-stopped")))))

  (it "tells it also signs out of a server with a login"
    (eca-mcp-test--with-tab
     (list '(:type "mcp" :name "glean" :status "running" :hasAuth t))
     (lambda (session)
       (eca-mcp--request-confirm-remove session "glean")
       (expect (eca-mcp-test--text "glean" t)
               :to-match "Remove from config and sign out\\?"))))

  (it "keeps it when cancelled"
    (spy-on 'eca-api-request-async)
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (session)
       (eca-mcp--request-confirm-remove session "a-running")
       (eca-mcp-test--press 'cancel-remove "a-running")
       (expect (eca-mcp-test--actions "a-running" t)
               :to-equal '(stop disable))
       (expect 'eca-api-request-async :not :to-have-been-called))))

  (it "asks in the minibuffer with D"
    (spy-on 'eca-api-request-async)
    (spy-on 'y-or-n-p :and-return-value t)
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (_session)
       (eca-mcp-test--goto "a-running")
       (eca-mcp--remove-at-point)
       (expect (eca-mcp-test--request "mcp/removeServer")
               :to-equal '(:name "a-running"))))))

(defun eca-mcp-test--submit-form (session form)
  "Submit the add form of SESSION's tab filled with FORM, by its button."
  (setq eca-mcp--add-form-state (append form nil))
  (eca-settings-refresh-tab "mcps" session)
  (eca-mcp-test--press 'submit-add))

(describe "the form adding an MCP server"
  (it "opens from the header, its name field at point"
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (_session)
       (eca-mcp-test--press 'add)
       (expect (buffer-string) :to-match "New MCP server")
       (expect (get-text-property (point) 'eca-mcp-form-field) :to-be :name)
       (expect (text-property-any (point-min) (point-max) 'eca-mcp-action 'add)
               :to-be nil))))

  (it "sends the params of a stdio server, its env as a plist"
    (spy-on 'eca-api-request-async)
    (eca-mcp-test--with-tab
     nil
     (lambda (session)
       (eca-mcp-test--submit-form
        session '(:name " github " :transport "stdio" :command "npx"
                        :args "-y @modelcontextprotocol/server-github"
                        :env ("GITHUB_TOKEN=ghp_123") :url "" :headers nil
                        :scope "global"))
       (expect (eca-mcp-test--request "mcp/addServer")
               :to-equal '(:name "github" :scope "global" :command "npx"
                                 :args ["-y" "@modelcontextprotocol/server-github"]
                                 :env (:GITHUB_TOKEN "ghp_123"))))))

  (it "sends the params of a remote server, its headers as a plist"
    (spy-on 'eca-api-request-async)
    (eca-mcp-test--with-tab
     nil
     (lambda (session)
       (eca-mcp-test--submit-form
        session '(:name "remote" :transport "remote" :command "" :args ""
                        :env nil :url "https://example.com/mcp"
                        :headers ("Authorization: Bearer abc")
                        :scope "global"))
       (expect (eca-mcp-test--request "mcp/addServer")
               :to-equal '(:name "remote" :scope "global"
                                 :url "https://example.com/mcp"
                                 :headers (:Authorization "Bearer abc"))))))

  (it "groups the args in double quotes"
    (spy-on 'eca-api-request-async)
    (eca-mcp-test--with-tab
     nil
     (lambda (session)
       (eca-mcp-test--submit-form
        session '(:name "sh" :transport "stdio" :command "sh"
                        :args "-c \"mkdir -p x && exec npx\" --flag"
                        :env nil :url "" :headers nil :scope "global"))
       (expect (plist-get (eca-mcp-test--request "mcp/addServer") :args)
               :to-equal ["-c" "mkdir -p x && exec npx" "--flag"]))))

  (it "refuses the name of a server it has already"
    (spy-on 'eca-api-request-async)
    (spy-on 'eca-error)
    (eca-mcp-test--with-tab
     (eca-mcp-test--states)
     (lambda (session)
       (eca-mcp-test--submit-form
        session '(:name "a-running" :transport "stdio" :command "npx"
                        :args "" :env nil :url "" :headers nil
                        :scope "global"))
       (expect 'eca-error :to-have-been-called-with
               "An MCP server named %s already exists" "a-running")
       (expect 'eca-api-request-async :not :to-have-been-called))))

  (it "masks the values of env variables and headers"
    (eca-mcp-test--with-tab
     nil
     (lambda (session)
       (setq eca-mcp--add-form-state
             (list :name "x" :transport "stdio" :command "" :args ""
                   :env '("GITHUB_TOKEN=ghp_123") :url "" :headers nil
                   :scope "global"))
       (eca-settings-refresh-tab "mcps" session)
       (expect (buffer-string) :to-match "GITHUB_TOKEN=••••••••")
       (expect (buffer-string) :not :to-match "ghp_123")
       (eca-mcp--add-form-set :transport "remote" session)
       (eca-mcp--add-form-set :headers '("Authorization: Bearer abc") session)
       (expect (buffer-string) :to-match "Authorization: ••••••••")
       (expect (buffer-string) :not :to-match "Bearer abc"))))

  (it "adds and removes the entries of its lists"
    (let ((answers '("A=1" "B=2" "NOVALUE")))
      (spy-on 'read-string :and-call-fake (lambda (&rest _) (pop answers)))
      (eca-mcp-test--with-tab
       nil
       (lambda (session)
         (eca-mcp--open-add-form session)
         (eca-mcp--add-form-add-entry :env "Env: " "=" session)
         (eca-mcp--add-form-add-entry :env "Env: " "=" session)
         (expect (plist-get eca-mcp--add-form-state :env)
                 :to-equal '("A=1" "B=2"))
         (eca-mcp--add-form-remove-entry :env 0 session)
         (expect (plist-get eca-mcp--add-form-state :env) :to-equal '("B=2"))
         (expect (eca-mcp--add-form-add-entry :env "Env: " "=" session)
                 :to-throw 'user-error)
         (expect (plist-get eca-mcp--add-form-state :env)
                 :to-equal '("B=2"))))))

  (it "tells the file each scope writes to"
    (eca-mcp-test--with-tab
     nil
     (lambda (session)
       (eca-mcp--open-add-form session)
       (expect (buffer-string) :to-match "→ ~/\\.config/eca/config\\.json")
       (eca-mcp--add-form-set :scope "workspace" session)
       (expect (buffer-string)
               :to-match "→ .*/tmp/project/\\.eca/config\\.json"))
     (lambda (session)
       (setf (eca--session-workspace-folders session) '("/tmp/project"))))))

(describe "eca-mcp--parse-args-string"
  (it "splits on whitespace, double quotes grouping"
    (expect (eca-mcp--parse-args-string "  -y   @x/y ") :to-equal '("-y" "@x/y"))
    (expect (eca-mcp--parse-args-string "-c \"a b\" 'c'")
            :to-equal '("-c" "a b" "'c'"))
    (expect (eca-mcp--parse-args-string "") :to-be nil)
    (expect (eca-mcp--parse-args-string "   ") :to-be nil))

  (it "rejects unbalanced quotes"
    (expect (eca-mcp--parse-args-string "-c \"oops") :to-throw 'user-error)))

(describe "eca-mcp--notify-server-action for the config"
  (it "sends the enable, disable and logout notifications"
    (let ((session (make-eca--session))
          (server '(:name "github")))
      (spy-on 'eca-api-notify)
      (eca-mcp--notify-server-action session server 'enable)
      (eca-mcp--notify-server-action session server 'disable)
      (eca-mcp--notify-server-action session server 'logout)
      (expect 'eca-api-notify :to-have-been-called-with
              session :method "mcp/enableServer" :params '(:name "github"))
      (expect 'eca-api-notify :to-have-been-called-with
              session :method "mcp/disableServer" :params '(:name "github"))
      (expect 'eca-api-notify :to-have-been-called-with
              session :method "mcp/logoutServer" :params '(:name "github")))))

(provide 'eca-mcp-test)
;;; eca-mcp-test.el ends here

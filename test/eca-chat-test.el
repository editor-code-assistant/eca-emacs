;;; eca-chat-test.el --- Tests for eca-chat -*- lexical-binding: t; -*-
;;; Commentary:
;; Tests for `eca-chat--key-pressed-deletion' prompt boundary logic.
;;; Code:
(require 'buttercup)
(require 'eca-chat)
(require 'eca-chat-test-helpers
         (expand-file-name "eca-chat-test-helpers" (file-name-directory load-file-name)))

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(defun eca-chat-test--make-prompt-buffer (prompt-text)
  "Create a test buffer with PROMPT-TEXT in a simulated prompt.
Mirrors the real prompt-block layout: history, then the
separator, task, progress and context areas, then the prompt
field.  Returns the buffer.  Caller must kill it."
  (let ((buf (generate-new-buffer " *test-chat-deletion*")))
    (with-current-buffer buf
      ;; History (read-only region).
      (insert "header\n\n")
      ;; Prompt area starts at the separator.
      (let ((area-start (point)))
        (insert "---")
        (let ((task-start (point)))       ; task area (a space)
          (insert " \n")
          (let ((progress-start (point))) ; progress area (empty)
            (let ((context-start (point))) ; context area ("@")
              (insert "@\n")
              (let ((prompt-start (point)))
                (insert prompt-text)
                ;; Overlays matching the real layout.
                (overlay-put (make-overlay area-start (1+ area-start) nil t)
                             'eca-chat-prompt-area t)
                (overlay-put (make-overlay task-start task-start)
                             'eca-chat-task-area t)
                (overlay-put (make-overlay progress-start progress-start)
                             'eca-chat-progress-area t)
                (overlay-put (make-overlay context-start (1+ context-start))
                             'eca-chat-context-area t)
                (overlay-put (make-overlay prompt-start (1+ prompt-start))
                             'eca-chat-prompt-field t))))))
      (setq major-mode 'eca-chat-mode))
    buf))

(defun eca-chat-test--prompt-text (buf)
  "Return the prompt field text from BUF."
  (with-current-buffer buf
    (buffer-substring-no-properties
     (eca-chat--prompt-field-start-point) (point-max))))

(defun eca-chat-test--context-text (buf)
  "Return the context line text from BUF."
  (with-current-buffer buf
    (buffer-substring-no-properties
     (overlay-start (eca-chat--prompt-context-field-ov))
     (1- (eca-chat--prompt-field-start-point)))))

(defun eca-chat-test--type-context-query (query)
  "Insert QUERY after the trailing @ of the context line, leaving point there."
  (goto-char (1- (eca-chat--prompt-field-start-point)))
  (insert query))

(defun eca-chat-test--call-on (text marker fn)
  "Fontify TEXT in a gfm buffer, move point onto MARKER, then call FN.
TEXT is inserted on the third line (after a heading) so markdown
does not treat the first line as metadata.  Returns FN's value."
  (with-temp-buffer
    (insert "# Title\n\n" text)
    (delay-mode-hooks (gfm-mode))
    (font-lock-ensure)
    (goto-char (point-min))
    (search-forward marker)
    (goto-char (match-beginning 0))
    (funcall fn)))

(defmacro eca-chat-test--with-display-buffers (buffers &rest body)
  "Create BUFFERS and evaluate BODY in an isolated display setup."
  (declare (indent 1) (debug (sexp body)))
  `(let (,@(mapcar (lambda (buffer)
                     `(,buffer
                       (generate-new-buffer
                        ,(format " *test-chat-display-%s*" buffer))))
                   buffers)
         (display-buffer-alist nil)
         (display-buffer-overriding-action nil)
         (display-buffer-base-action nil)
         (display-buffer-fallback-action nil)
         (pop-up-frames nil)
         (pop-up-windows t))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           ,@body)
       (dolist (buffer (list ,@buffers))
         (when (buffer-live-p buffer)
           (kill-buffer buffer))))))

(defun eca-chat-test--make-render-buffer ()
  "Create a minimal chat buffer suitable for render-content tests."
  (let ((buf (eca-chat-test--make-prompt-buffer "")))
    (with-current-buffer buf
      (setq-local eca-chat--id "chat-1")
      (setq-local eca-chat-expandable--id->ov
                  (make-hash-table :test 'equal))
      (setq-local eca-chat--tool-call-prepare-counters
                  (make-hash-table :test 'equal))
      (setq-local eca-chat--tool-call-prepare-content-cache
                  (make-hash-table :test 'equal))
      (setq-local eca-chat--tool-call-elapsed-times
                  (make-hash-table :test 'equal))
      (setq-local eca-chat--subagent-chat-id->tool-call-id
                  (make-hash-table :test 'equal))
      (setq-local eca-chat--subagent-usage
                  (make-hash-table :test 'equal)))
    buf))

(defun eca-chat-test--tool-call-content (type id &optional manual)
  "Build a generic tool-call content plist of TYPE and ID.
When MANUAL is non-nil the tool call requires manual approval."
  (list :type type
        :id id
        :name "testTool"
        :server "testServer"
        :arguments "{}"
        :manualApproval manual
        :details (list :type "generic")))

(defun eca-chat-test--make-tab-chat (session id &optional title)
  "Create and register a chat buffer with ID for SESSION.
When TITLE is non-nil, use it as the chat title."
  (let ((buffer (eca-chat-test--make-render-buffer)))
    (with-current-buffer buffer
      (setq-local eca-chat--id id)
      (setq-local eca-chat--closed nil)
      (setq-local eca-chat--title title))
    (setf (eca--session-chats session)
          (eca-assoc (eca--session-chats session) id buffer))
    buffer))

(defun eca-chat-test--tab-for-buffer (tabs buffer)
  "Return the tab descriptor in TABS for BUFFER."
  (-first (lambda (tab) (eq (cdr (assq 'buffer tab)) buffer)) tabs))

(defun eca-chat-test--tab-selected-p (tabs buffer)
  "Return non-nil when BUFFER's tab in TABS is selected."
  (cdr (assq 'selected (eca-chat-test--tab-for-buffer tabs buffer))))

(defun eca-chat-test--tab-name (tabs buffer)
  "Return BUFFER's tab name in TABS."
  (cdr (assq 'name (eca-chat-test--tab-for-buffer tabs buffer))))

(defun eca-chat-test--tab-active-p (tabs buffer)
  "Return BUFFER's tab active value in TABS."
  (cdr (assq 'active (eca-chat-test--tab-for-buffer tabs buffer))))

(defun eca-chat-test--render-assistant-text (session buf text)
  "Render assistant TEXT into BUF for SESSION."
  (eca-chat--render-content
   session buf "assistant" (list :type "text" :text text) nil))

(defun eca-chat-test--history-text (buf)
  "Return BUF text before the prompt area."
  (with-current-buffer buf
    (buffer-substring-no-properties
     (point-min) (eca-chat--prompt-area-start-point))))

(defun eca-chat-test--history-index (buf text)
  "Return the first index of TEXT in BUF history, or nil."
  (string-match-p (regexp-quote text)
                  (eca-chat-test--history-text buf)))

(defun eca-chat-test--stream-flush (buf)
  "Flush pending stream text in BUF."
  (with-current-buffer buf
    (eca-chat--stream-flush)))

(defun eca-chat-test--capture-timers (fn)
  "Call FN, capturing the timers it schedules with `run-with-timer'.
Return a list of (SECS FUNCTION ARGS TIMER), in scheduling order.
The returned timers are never activated."
  (let (scheduled)
    (cl-letf (((symbol-function 'run-with-timer)
               (lambda (secs _repeat function &rest args)
                 (let ((timer (timer-create)))
                   (timer-set-function timer #'ignore)
                   (push (list secs function args timer) scheduled)
                   timer))))
      (funcall fn))
    (nreverse scheduled)))

(defun eca-chat-test--run-timer (captured)
  "Run the function of the CAPTURED timer with its arguments."
  (apply (nth 1 captured) (nth 2 captured)))

;; ---------------------------------------------------------------------------
;; Tests
;; ---------------------------------------------------------------------------

(describe "eca-chat-rename"

  (it "uses the current title as editable initial input"
    (let ((session (make-eca--session))
          (read-args nil)
          chat)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-api-request-sync)
      (unwind-protect
          (progn
            (setq chat (eca-chat-test--make-tab-chat session "chat-1" "Old title"))
            (setf (eca--session-last-chat-buffer session) chat)
            (with-current-buffer chat
              (cl-letf (((symbol-function 'read-string)
                         (lambda (&rest args)
                           (setq read-args args)
                           "New title")))
                (eca-chat-rename))
              (expect read-args
                      :to-equal '("Inform the new chat title: " "Old title"))
              (expect eca-chat--title :to-equal "New title")
              (expect eca-chat--custom-title :to-be nil)
              (expect 'eca-api-request-sync :to-have-been-called-with
                      session
                      :method "chat/update"
                      :params '(:chatId "chat-1" :title "New title"))))
        (when (buffer-live-p chat)
          (kill-buffer chat)))))

  (it "does not update the title when the input is empty"
    (let ((session (make-eca--session))
          chat)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-api-request-sync)
      (unwind-protect
          (progn
            (setq chat (eca-chat-test--make-tab-chat session "chat-1" "Old title"))
            (setf (eca--session-last-chat-buffer session) chat)
            (with-current-buffer chat
              (cl-letf (((symbol-function 'read-string)
                         (lambda (&rest _) "")))
                (eca-chat-rename))
              (expect eca-chat--title :to-equal "Old title")
              (expect 'eca-api-request-sync :not :to-have-been-called)))
        (when (buffer-live-p chat)
          (kill-buffer chat))))))

(describe "eca-chat tab-line cache"

  (it "reuses stable tab labels between redisplay calls"
    (let ((session (make-eca--session)) a b)
      (spy-on 'eca-session :and-return-value session)
      (unwind-protect
          (progn
            (setq a (eca-chat-test--make-tab-chat session "A" "Alpha")
                  b (eca-chat-test--make-tab-chat session "B" "Beta"))
            (with-current-buffer a
              (eca-chat--tab-line-tabs)
              (spy-on 'eca-chat--tab-line-tab-name)
              (eca-chat--tab-line-tabs)
              (expect 'eca-chat--tab-line-tab-name
                      :not :to-have-been-called)))
        (dolist (buffer (list a b))
          (when (buffer-live-p buffer)
            (kill-buffer buffer))))))

  (it "keeps selected state out of the stable cache"
    (let ((session (make-eca--session)) a b)
      (spy-on 'eca-session :and-return-value session)
      (unwind-protect
          (progn
            (setq a (eca-chat-test--make-tab-chat session "A" "Alpha")
                  b (eca-chat-test--make-tab-chat session "B" "Beta"))
            (let ((tabs-from-a (with-current-buffer a
                                 (eca-chat--tab-line-tabs)))
                  (tabs-from-b (with-current-buffer b
                                 (eca-chat--tab-line-tabs))))
              (expect (eca-chat-test--tab-selected-p tabs-from-a a)
                      :to-be-truthy)
              (expect (eca-chat-test--tab-selected-p tabs-from-a b)
                      :to-be nil)
              (expect (eca-chat-test--tab-selected-p tabs-from-b a)
                      :to-be nil)
              (expect (eca-chat-test--tab-selected-p tabs-from-b b)
                      :to-be-truthy)))
        (dolist (buffer (list a b))
          (when (buffer-live-p buffer)
            (kill-buffer buffer))))))

  (it "updates a cached tab label after metadata changes"
    (let ((session (make-eca--session)) chat)
      (spy-on 'eca-session :and-return-value session)
      (unwind-protect
          (progn
            (setq chat (eca-chat-test--make-tab-chat session "A" "Old title"))
            (with-current-buffer chat
              (eca-chat--tab-line-tabs)
              (eca-chat--render-content
               session chat "assistant"
               '(:type "metadata" :title "New title")
               nil)
              (expect (eca-chat-test--tab-name
                       (eca-chat--tab-line-tabs) chat)
                      :to-equal
                      (concat " "
                              (propertize "New title"
                                          'font-lock-face 'eca-chat-title-face)
                              " "))))
        (when (buffer-live-p chat)
          (kill-buffer chat)))))

  (it "updates pending approval prefix and active state"
    (let ((session (make-eca--session)) chat)
      (spy-on 'eca-session :and-return-value session)
      (unwind-protect
          (progn
            (setq chat (eca-chat-test--make-tab-chat session "A" "Needs approval"))
            (with-current-buffer chat
              (eca-chat--tab-line-tabs)
              (eca-chat--render-content
               session chat "assistant"
               (eca-chat-test--tool-call-content "toolCallRun" "tool-1" t)
               nil)
              (let ((tabs (eca-chat--tab-line-tabs)))
                (expect (eca-chat-test--tab-name tabs chat)
                        :to-equal
                        (concat " 🚧 "
                                (propertize "Needs approval"
                                            'font-lock-face 'eca-chat-title-face)
                                " "))
                (expect (eca-chat-test--tab-active-p tabs chat)
                        :to-be-truthy))
              (let ((inhibit-read-only t))
                (eca-chat--render-content
                 session chat "assistant"
                 (eca-chat-test--tool-call-content "toolCalled" "tool-1")
                 nil))
              (let ((tabs (eca-chat--tab-line-tabs)))
                (expect (eca-chat-test--tab-name tabs chat)
                        :to-equal
                        (concat " "
                                (propertize "Needs approval"
                                            'font-lock-face 'eca-chat-title-face)
                                " "))
                (expect (eca-chat-test--tab-active-p tabs chat)
                        :to-be nil))))
        (when (buffer-live-p chat)
          (kill-buffer chat)))))

  (it "updates active state after loading transitions"
    (let ((session (make-eca--session)) chat)
      (spy-on 'eca-session :and-return-value session)
      (unwind-protect
          (progn
            (setq chat (eca-chat-test--make-tab-chat session "A" "Loading"))
            (with-current-buffer chat
              (eca-chat--tab-line-tabs)
              (eca-chat--set-chat-loading session t)
              (expect (eca-chat-test--tab-active-p
                       (eca-chat--tab-line-tabs) chat)
                      :to-be-truthy)
              (eca-chat--set-chat-loading session nil)
              (expect (eca-chat-test--tab-active-p
                       (eca-chat--tab-line-tabs) chat)
                      :to-be nil)))
        (when (and (buffer-live-p chat)
                   (buffer-local-value 'eca-chat--modeline-timer chat))
          (cancel-timer (buffer-local-value 'eca-chat--modeline-timer chat)))
        (when (buffer-live-p chat)
          (kill-buffer chat)))))

  (it "updates the cached tab list after registration and removal"
    (let ((session (make-eca--session)) a b)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-chat--force-tab-line-update)
      (unwind-protect
          (progn
            (setq a (eca-chat-test--make-tab-chat session "A" "Alpha"))
            (with-current-buffer a
              (expect (length (eca-chat--tab-line-tabs)) :to-equal 1)
              (eca-chat-opened session '(:chatId "B" :title "Beta"))
              (setq b (eca-get (eca--session-chats session) "B"))
              (expect (length (eca-chat--tab-line-tabs)) :to-equal 2)
              (eca-chat-deleted session '(:chatId "B"))
              (expect (length (eca-chat--tab-line-tabs)) :to-equal 1)))
        (dolist (buffer (list a b))
          (when (buffer-live-p buffer)
            (kill-buffer buffer)))
        ;; `eca-chat-opened' activates a real `eca-chat-mode' buffer,
        ;; which installs global command advices.  Remove them so later
        ;; specs see raw editing commands.
        (dolist (fn '(delete-char delete-backward-char
                      backward-delete-char
                      backward-delete-char-untabify
                      backward-kill-word))
          (advice-remove fn #'eca-chat--key-pressed-deletion))
        (dolist (fn eca-chat--kill-guarded-commands)
          (advice-remove fn #'eca-chat--key-pressed-kill))
        (advice-remove 'yank #'eca-chat--yank-considering-image))))

  (it "clears the cached tab list on chat exit"
    (let ((session (make-eca--session)) chat)
      (spy-on 'eca-session :and-return-value session)
      (unwind-protect
          (progn
            (setq chat (eca-chat-test--make-tab-chat session "A" "Alpha"))
            (with-current-buffer chat
              (eca-chat--tab-line-tabs))
            (expect (gethash session eca-chat--tab-line-cache-by-session)
                    :to-be-truthy)
            (eca-chat-exit session)
            (expect (gethash session eca-chat--tab-line-cache-by-session)
                    :to-be nil))
        (when (buffer-live-p chat)
          (kill-buffer chat)))))

  (it "clears the cached tab list when deleting a session"
    (let ((eca--sessions '())
          (eca-chat--tab-line-cache-by-session
           (make-hash-table :test 'eq :weakness 'key))
          (session (make-eca--session))
          chat)
      (setf (eca--session-id session) 1)
      (setq eca--sessions (eca-assoc eca--sessions 1 session))
      (spy-on 'eca-session :and-return-value session)
      (unwind-protect
          (progn
            (setq chat (eca-chat-test--make-tab-chat session "A" "Alpha"))
            (with-current-buffer chat
              (eca-chat--tab-line-tabs))
            (expect (gethash session eca-chat--tab-line-cache-by-session)
                    :to-be-truthy)
            (eca-delete-session session)
            (expect (gethash session eca-chat--tab-line-cache-by-session)
                    :to-be nil))
        (when (buffer-live-p chat)
          (kill-buffer chat))))))

(describe "eca-chat tab switching"

  (it "binds C-x <left>/<right> in chat buffers"
    (expect (lookup-key eca-chat-mode-map (kbd "C-x <left>"))
            :to-be 'eca-chat-previous-tab)
    (expect (lookup-key eca-chat-mode-map (kbd "C-x <right>"))
            :to-be 'eca-chat-next-tab)
    (expect (lookup-key eca-chat-mode-map (kbd "C-x C-<left>"))
            :to-be 'eca-chat-previous-tab)
    (expect (lookup-key eca-chat-mode-map (kbd "C-x C-<right>"))
            :to-be 'eca-chat-next-tab))

  (it "cycles through chat tabs with wrap-around"
    (let ((session (make-eca--session)) a b c)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'switch-to-buffer :and-call-fake #'set-buffer)
      (unwind-protect
          (progn
            (setq a (eca-chat-test--make-tab-chat session "A" "Alpha")
                  b (eca-chat-test--make-tab-chat session "B" "Beta")
                  c (eca-chat-test--make-tab-chat session "C" "Gamma"))
            (dolist (buffer (list a b c))
              (with-current-buffer buffer
                (setq-local tab-line-mode t)))
            (with-current-buffer a
              (eca-chat-next-tab)
              (expect (current-buffer) :to-be b)
              (eca-chat-next-tab 2)
              (expect (current-buffer) :to-be a)
              (eca-chat-previous-tab)
              (expect (current-buffer) :to-be c)))
        (dolist (buffer (list a b c))
          (when (buffer-live-p buffer)
            (kill-buffer buffer))))))

  (it "falls back to previous/next-buffer without the tab-line"
    (spy-on 'previous-buffer)
    (spy-on 'next-buffer)
    (with-temp-buffer
      (setq-local tab-line-mode nil)
      (eca-chat-previous-tab 1)
      (eca-chat-next-tab 2)
      (expect 'previous-buffer :to-have-been-called-with 1)
      (expect 'next-buffer :to-have-been-called-with 2))))

(describe "eca-chat--has-pending-approvals-p"

  (it "caches the buffer scan between calls"
    (with-temp-buffer
      (insert (propertize "[accept]"
                          'eca-tool-call-pending-approval-accept t))
      (expect (eca-chat--has-pending-approvals-p) :to-be-truthy)
      (spy-on 'text-property-search-forward)
      (expect (eca-chat--has-pending-approvals-p) :to-be-truthy)
      (expect 'text-property-search-forward :not :to-have-been-called)))

  (it "rescans only after the cache is invalidated"
    (with-temp-buffer
      (insert (propertize "[accept]"
                          'eca-tool-call-pending-approval-accept t))
      (expect (eca-chat--has-pending-approvals-p) :to-be-truthy)
      (erase-buffer)
      ;; Stale until invalidated: redisplay code must never rescan.
      (expect (eca-chat--has-pending-approvals-p) :to-be-truthy)
      (eca-chat--invalidate-pending-approvals-cache)
      (expect (eca-chat--has-pending-approvals-p) :to-be nil)))

  (it "tracks approvals through the tool call lifecycle rendering"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (expect (eca-chat--has-pending-approvals-p) :to-be nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCallRun" "tool-1" t)
             nil)
            (expect (eca-chat--has-pending-approvals-p) :to-be-truthy)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCalled" "tool-1")
             nil)
            (expect (eca-chat--has-pending-approvals-p) :to-be nil))
        (kill-buffer buf))))

  (it "resets the cache when clearing the chat"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCallRun" "tool-1" t)
             nil)
            (expect (eca-chat--has-pending-approvals-p) :to-be-truthy)
            (eca-chat--clear)
            (expect (eca-chat--has-pending-approvals-p) :to-be nil))
        (kill-buffer buf))))

  (it "does not resurrect completed approvals from older history"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (spy-on 'font-lock-ensure)
            (spy-on 'eca-chat--align-tables)
            (spy-on 'eca-chat--beautify-tables)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCalled" "tool-1")
             nil)
            ;; The run event of an already-finished tool call arrives
            ;; later from an older history page.
            (eca-chat--render-history-contents
             session buf
             (list (list :role "assistant"
                         :content (eca-chat-test--tool-call-content
                                   "toolCallRun" "tool-1" t))))
            (expect (eca-chat--has-pending-approvals-p) :to-be nil)
            (goto-char (point-min))
            (expect (text-property-search-forward
                     'eca-tool-call-pending-approval-accept t t)
                    :to-be nil))
        (kill-buffer buf))))

  (it "keeps a subagent parent pending while a sibling child is pending"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--tool-call-subagent-details
             "parent-1" (list :agent "test-agent" :task "task")
             "Calling subagent" nil nil
             eca-chat-mcp-tool-call-loading-symbol nil
             (list :type "subagent" :model "test-model"))
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCallRun" "tool-1" t)
             nil "parent-1" "child-chat")
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCallRun" "tool-2" t)
             nil "parent-1" "child-chat")
            (expect (overlay-get (eca-chat--get-expandable-content "parent-1")
                                 'eca-chat--tool-call-status)
                    :to-equal eca-chat-mcp-tool-call-pending-approval-symbol)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCalled" "tool-1")
             nil "parent-1" "child-chat")
            (expect (overlay-get (eca-chat--get-expandable-content "parent-1")
                                 'eca-chat--tool-call-status)
                    :to-equal eca-chat-mcp-tool-call-pending-approval-symbol)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCalled" "tool-2")
             nil "parent-1" "child-chat")
            (expect (overlay-get (eca-chat--get-expandable-content "parent-1")
                                 'eca-chat--tool-call-status)
                    :to-equal eca-chat-mcp-tool-call-loading-symbol))
        (kill-buffer buf))))

  (it "shows the subagent variant row when details carry one"
    (let ((buf (eca-chat-test--make-render-buffer)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--tool-call-subagent-details
             "sub-1" (list :agent "test-agent" :task "task")
             "Calling subagent" nil nil
             eca-chat-mcp-tool-call-loading-symbol nil
             (list :type "subagent" :model "test-model" :variant "high"))
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (expect (buffer-string) :to-match "Variant")
            (expect (buffer-string) :to-match "high"))
        (kill-buffer buf))))

  (it "omits the subagent variant row when details have none"
    (let ((buf (eca-chat-test--make-render-buffer)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--tool-call-subagent-details
             "sub-2" (list :agent "test-agent" :task "task")
             "Calling subagent" nil nil
             eca-chat-mcp-tool-call-loading-symbol nil
             (list :type "subagent" :model "test-model"))
            (eca-chat--expandable-content-toggle "sub-2" t nil)
            (expect (buffer-string) :not :to-match "Variant"))
        (kill-buffer buf)))))

(defun eca-chat-test--tall-tool-call-content (type id &optional lines)
  "Build a tool-call content plist of TYPE and ID with tall arguments.
The arguments span LINES lines (default 60) so the expanded block
is taller than the batch-mode test window."
  (plist-put (eca-chat-test--tool-call-content type id)
             :arguments (mapconcat (lambda (i) (format "arg %d" i))
                                   (number-sequence 1 (or lines 60))
                                   "\n")))

(defun eca-chat-test--tall-approval-content (id &optional lines)
  "Build a manual approval toolCallRun content for ID.
Its arguments span LINES lines (default 60) so the expanded block
is taller than the batch-mode test window."
  (plist-put (eca-chat-test--tall-tool-call-content "toolCallRun" id lines)
             :manualApproval t))

(defun eca-chat-test--label-start (id)
  "Return the label start position of the expandable block ID."
  (overlay-start (eca-chat--get-expandable-content id)))

(defun eca-chat-test--on-accept-button-p (id)
  "Return non-nil when point is on the Accept button of tool call ID."
  (and (get-text-property (point) 'eca-tool-call-pending-approval-accept)
       (equal id (get-text-property (point) 'eca-tool-call-id))))

(defun eca-chat-test--receive (session buf content)
  "Deliver CONTENT for SESSION to BUF like the server notification does.
Goes through `eca-chat-content-received' so the point preservation
around rendering applies, as when the chat window is selected."
  (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
  (spy-on 'eca--session-workspace-folders :and-return-value nil)
  (eca-chat-content-received
   session (list :chatId "chat-1" :role "assistant" :content content)))

(describe "eca-chat--tool-call-progress-info"
  (it "shows progress over total and the message"
    (expect (eca-chat--tool-call-progress-info
             '(:progress 3 :total 10 :message "Indexing"))
            :to-equal " (3/10 · Indexing)"))

  (it "shows only the message when total is unknown"
    (expect (eca-chat--tool-call-progress-info
             '(:progress 3 :message "Indexing"))
            :to-equal " (Indexing)"))

  (it "falls back to the bare progress value"
    (expect (eca-chat--tool-call-progress-info '(:progress 3))
            :to-equal " (3)"))

  (it "drops a zero fraction from float values"
    (expect (eca-chat--tool-call-progress-info '(:progress 2.0 :total 4.0))
            :to-equal " (2/4)")
    (expect (eca-chat--tool-call-progress-info '(:progress 0.5 :total 1))
            :to-equal " (0.5/1)"))

  (it "is empty without progress"
    (expect (eca-chat--tool-call-progress-info nil) :to-equal "")))

(describe "tool call progress rendering"
  (it "shows the latest progress on the running tool call label"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--receive
             session buf (eca-chat-test--tool-call-content "toolCallRunning" "tool-1"))
            (eca-chat-test--receive
             session buf (append (eca-chat-test--tool-call-content "toolCallRunning" "tool-1")
                                 '(:progress (:progress 1 :total 4 :message "Indexing"))))
            (expect (buffer-string) :to-match "(1/4 · Indexing)")
            (eca-chat-test--receive
             session buf (append (eca-chat-test--tool-call-content "toolCallRunning" "tool-1")
                                 '(:progress (:progress 3 :total 4 :message "Writing"))))
            (expect (buffer-string) :to-match "(3/4 · Writing)")
            (expect (buffer-string) :not :to-match "Indexing")
            (expect (how-many "Running tool: testServer__testTool"
                              (point-min) (point-max))
                    :to-equal 1))
        (eca-chat--tool-call-elapsed-stop-all)
        (kill-buffer buf)))))

(describe "eca-chat--on-window-size-change"
  (it "lays the tables out again only when the chat window width changes"
    (let ((buf (eca-chat-test--make-render-buffer))
          (eca-chat-table-beautify t)
          (scheduled 0))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (with-current-buffer buf
              (cl-letf (((symbol-function 'run-with-idle-timer)
                         (lambda (&rest _) (cl-incf scheduled) (timer-create)))
                        ((symbol-function 'eca-table-beautify) #'ignore))
                (eca-chat--beautify-tables)
                (expect eca-chat--table-layout-width
                        :to-equal (window-body-width (selected-window)))
                ;; E.g. the minibuffer growing: the width the tables
                ;; were laid out for is the same, nothing to redo.
                (eca-chat--on-window-size-change (selected-frame))
                (expect scheduled :to-equal 0)
                (setq-local eca-chat--table-layout-width
                            (1+ eca-chat--table-layout-width))
                (eca-chat--on-window-size-change (selected-frame))
                (expect scheduled :to-equal 1))))
        (kill-buffer buf)))))

(describe "toolCallPrepare argument streaming"
  (it "shows the arguments accumulated across chunks"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-tool-call-prepare-throttle 'smart)
          (eca-chat-tool-call-prepare-update-interval 5))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (dotimes (i 6)
              (eca-chat-test--receive
               session buf (append (eca-chat-test--tool-call-content
                                    "toolCallPrepare" "tool-1")
                                   (list :argumentsText (format "c%d," i)))))
            ;; The 1st and 6th chunks update the block, each time with
            ;; all the arguments received so far.
            (expect (eca-chat--expandable-text-string
                     (eca-chat-test--block-text "tool-1"))
                    :to-equal "c0,c1,c2,c3,c4,c5,")
            (eca-chat-test--receive
             session buf (eca-chat-test--tool-call-content "toolCalled" "tool-1"))
            (expect (gethash "tool-1" eca-chat--tool-call-prepare-content-cache)
                    :to-be nil))
        (eca-chat--tool-call-elapsed-stop-all)
        (kill-buffer buf))))

  (it "shows a waiting call at once, with its label and all its arguments"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-tool-call-prepare-throttle 'smart))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (pcase-dolist (`(,summary ,text) '(("Preparing" "c0,")
                                               ("Preparing" "c1,")
                                               ("Git commit: fix typo" "")))
              (eca-chat-test--receive
               session buf (append (eca-chat-test--tool-call-content
                                    "toolCallPrepare" "tool-1")
                                   (list :summary summary :argumentsText text))))
            (expect (eca-chat--expandable-text-string
                     (eca-chat-test--block-text "tool-1"))
                    :to-equal "c0,c1,")
            (goto-char (eca-chat-test--label-start "tool-1"))
            (expect (thing-at-point 'line t) :to-match "Git commit: fix typo"))
        (kill-buffer buf)))))

(describe "eca-chat--with-point-preserved"
  (it "restores point moved by the body"
    (with-temp-buffer
      (insert "abc")
      (eca-chat--with-point-preserved t
        (goto-char (point-min)))
      (expect (point) :to-equal (point-max))))

  (it "keeps point when the body moved it on purpose"
    (with-temp-buffer
      (insert "abc")
      (eca-chat--with-point-preserved t
        (goto-char (point-min))
        (setq eca-chat--keep-point t))
      (expect (point) :to-equal (point-min)))))

(defmacro eca-chat-test--with-streaming-prompt (visible &rest body)
  "Run BODY in a shown render buffer, point on a two-line prompt.
VISIBLE is the value `pos-visible-in-window-p' returns."
  (declare (indent 1) (debug t))
  `(let ((buf (eca-chat-test--make-render-buffer)))
     (unwind-protect
         (save-window-excursion
           (set-window-buffer (selected-window) buf)
           (with-current-buffer buf
             (goto-char (point-max))
             (insert "first line\nsecond line")
             (goto-char (eca-chat--prompt-field-start-point))
             (spy-on 'eca-chat--viewing-bottom-p :and-return-value t)
             (spy-on 'pos-visible-in-window-p :and-return-value ,visible)
             (spy-on 'recenter)
             ,@body))
       (kill-buffer buf))))

(defun eca-chat-test--stream-output (text)
  "Render TEXT above the prompt the way streaming does."
  (eca-chat--with-point-preserved t
    (save-excursion
      (goto-char (eca-chat--content-insertion-point))
      (eca-chat--insert text))))

(describe "eca-chat prompt visibility while streaming"
  (it "scrolls a hidden prompt end into view, keeping point"
    (eca-chat-test--with-streaming-prompt nil
      (let ((cursor (point)))
        (eca-chat-test--stream-output "output\n")
        (expect 'recenter :to-have-been-called-with -1)
        (expect (point) :to-equal (+ cursor 7)))))

  (it "scrolls one more line when recenter leaves the end clipped"
    (eca-chat-test--with-streaming-prompt nil
      (set-window-start (selected-window) (point-min))
      (eca-chat-test--stream-output "output\n")
      (expect 'recenter :to-have-been-called-with -1)
      (expect (window-start) :to-equal
              (save-excursion
                (goto-char (point-min))
                (vertical-motion 1)
                (point)))))

  (it "does not scroll when the prompt end stays visible"
    (eca-chat-test--with-streaming-prompt t
      (eca-chat-test--stream-output "output\n")
      (expect 'recenter :not :to-have-been-called)))

  (it "does not scroll when point is outside the prompt"
    (eca-chat-test--with-streaming-prompt nil
      (goto-char (point-min))
      (eca-chat-test--stream-output "output\n")
      (expect 'recenter :not :to-have-been-called)))

  (it "does not scroll while the user reads earlier content"
    (eca-chat-test--with-streaming-prompt nil
      (spy-on 'eca-chat--viewing-bottom-p :and-return-value nil)
      (eca-chat-test--stream-output "output\n")
      (expect 'recenter :not :to-have-been-called)))

  (it "scrolls after a timer flush of streamed text"
    (eca-chat-test--with-streaming-prompt nil
      (setq-local eca-chat--stream-pending-chunks (list "output\n"))
      (spy-on 'eca-chat--schedule-fontify)
      (eca-chat--stream-flush)
      (expect 'recenter :to-have-been-called-with -1))))

(describe "eca-chat queued receiver visibility"
  (it "queues distinct chunks without bottom or end checks"
    (eca-chat-test--with-streaming-prompt nil
      (let ((session (make-eca--session))
            (eca-chat-stream-flush-interval 1)
            (before (buffer-string)) (cursor (point))
            (chunks (mapcar (lambda (n) (format "chunk-%d\n" n))
                            (number-sequence 1 40))))
        (spy-on 'eca-chat--ensure-prompt-end-visible)
        (unwind-protect
            (progn
              (eca-chat-test--capture-timers
               (lambda ()
                 (dolist (text chunks)
                   (eca-chat-test--receive
                    session buf (list :type "text" :text text)))))
              (expect eca-chat--stream-pending-chunks
                      :to-equal (reverse chunks))
              (expect (buffer-string) :to-equal before)
              (expect (point) :to-equal cursor)
              (expect 'eca-chat--viewing-bottom-p :not :to-have-been-called)
              (expect 'eca-chat--ensure-prompt-end-visible
                      :not :to-have-been-called)
              (expect 'pos-visible-in-window-p :not :to-have-been-called))
          (eca-chat--stream-cancel)))))

  (it "runs one maintenance pass in the captured real flush"
    (eca-chat-test--with-streaming-prompt t
      (let* ((session (make-eca--session))
             (eca-chat-stream-flush-interval 1)
             (before (buffer-substring-no-properties (point-min) (point-max)))
             (at (1- (eca-chat--content-insertion-point)))
             (cursor (copy-marker (point))) timers)
        (spy-on 'eca-chat--schedule-fontify)
        (unwind-protect
            (progn
              (setq timers
                    (eca-chat-test--capture-timers
                     (lambda ()
                       (dolist (text '("one\n" "two\n" "three"))
                         (eca-chat-test--receive
                          session buf (list :type "text" :text text))))))
              (eca-chat-test--run-timer (car (last timers)))
              (expect (buffer-substring-no-properties (point-min) (point-max))
                      :to-equal (concat (substring before 0 at)
                                        "one\ntwo\nthree\n\n" (substring before at)))
              (expect (point) :to-equal (marker-position cursor))
              (expect (point) :to-equal (eca-chat--prompt-field-start-point))
              (expect (length (spy-calls-all 'eca-chat--viewing-bottom-p))
                      :to-equal 1)
              (expect (length (spy-calls-all 'pos-visible-in-window-p))
                      :to-equal 1)
              (expect eca-chat--stream-pending-chunks :to-be nil)
              (expect eca-chat--stream-flush-timer :to-be nil))
          (set-marker cursor nil)
          (eca-chat--stream-cancel)))))

  (it "keeps receiver callbacks in order and restores moved point"
    (eca-chat-test--with-streaming-prompt t
      (let* ((session (make-eca--session))
             (eca-chat-stream-flush-interval 1)
             (cursor (point)) events
             (eca-chat-content-received-functions
              (list (lambda (&rest _) (push 'callback events)))))
        (spy-on 'eca-chat--protect-non-prompt :and-call-fake
                (lambda (&rest _) (push 'protect events)))
        (spy-on 'eca-chat--maybe-notify-status-changed :and-call-fake
                (lambda (&rest _) (push 'status events) (goto-char (point-min))))
        (spy-on 'eca-chat--maybe-revert-changed-file :and-call-fake
                (lambda (&rest _) (push 'revert events)))
        (spy-on 'eca-chat--maybe-run-tool-call-functions :and-call-fake
                (lambda (&rest _) (push 'tool events)))
        (spy-on 'eca-chat--track-tool-call :and-call-fake
                (lambda (&rest _) (push 'track events)))
        (unwind-protect
            (progn
              (eca-chat-test--capture-timers
               (lambda ()
                 (eca-chat-test--receive session buf '(:type "text" :text "x"))))
              ;; Queued text inserts nothing, so there is nothing new to
              ;; protect: the flush protects it once rendered.
              (expect (reverse events)
                      :to-equal '(callback status revert tool track))
              (expect eca-chat--stream-pending-chunks :to-equal '("x"))
              (expect (point) :to-equal cursor))
          (eca-chat--stream-cancel)))))

  (it "rechecks history navigation and point location at flush time"
    (dolist (navigation '(history outside))
      (eca-chat-test--with-streaming-prompt nil
        (let ((session (make-eca--session))
              (eca-chat-stream-flush-interval 1) timers)
          (spy-on 'eca-chat--schedule-fontify)
          (unwind-protect
              (progn
                (setq timers
                      (eca-chat-test--capture-timers
                       (lambda ()
                         (eca-chat-test--receive
                          session buf '(:type "text" :text "later")))))
                (if (eq navigation 'history)
                    (spy-on 'eca-chat--viewing-bottom-p :and-return-value nil)
                  (goto-char (point-min)))
                (spy-on 'recenter)
                (spy-on 'eca-chat--ensure-prompt-end-visible)
                (eca-chat-test--run-timer (car timers))
                (expect (eca-chat-test--history-text buf) :to-match "later")
                (expect 'recenter :not :to-have-been-called)
                (expect 'eca-chat--ensure-prompt-end-visible
                        :not :to-have-been-called)
                (expect (point) :to-equal
                        (if (eq navigation 'history)
                            (eca-chat--prompt-field-start-point) (point-min))))
            (eca-chat--stream-cancel))))))

  (it "maintains visibility for disabled buffering and other roles"
    (dolist (case '((nil "assistant") (-1 "assistant")
                    (1 "user") (1 "system")))
      (eca-chat-test--with-streaming-prompt t
        (let ((session (make-eca--session))
              (eca-chat-stream-flush-interval (car case)))
          (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
          (spy-on 'eca--session-workspace-folders :and-return-value nil)
          (spy-on 'eca-chat--schedule-fontify)
          (spy-on 'font-lock-ensure)
          (unwind-protect
              (progn
                (eca-chat-content-received
                 session (list :chatId "chat-1" :role (cadr case)
                               :content '(:type "text" :text "immediate")))
                (expect 'eca-chat--viewing-bottom-p :to-have-been-called)
                (expect eca-chat--stream-pending-chunks :to-be nil)
                (expect eca-chat--stream-flush-timer :to-be nil)
                (expect (eca-chat-test--history-text buf) :to-match "immediate"))
            (eca-chat--stream-cancel))))))

  (it "maintains visibility for nested subagent text"
    (eca-chat-test--with-streaming-prompt t
      (let ((session (make-eca--session)) (eca-chat-stream-flush-interval 1))
        (setf (eca--session-chats session) (list (cons "chat-1" buf)))
        (puthash "child" "parent" eca-chat--subagent-chat-id->tool-call-id)
        (eca-chat--tool-call-subagent-details
         "parent" '(:agent "agent" :task "task") "Calling" nil nil
         eca-chat-mcp-tool-call-loading-symbol nil '(:type "subagent"))
        ;; Expanded, so the nested text lands in the buffer.
        (let ((inhibit-read-only t))
          (eca-chat--expandable-content-toggle "parent" t nil))
        (spy-on 'eca--session-workspace-folders :and-return-value nil)
        (spy-on 'eca-chat--viewing-bottom-p :and-return-value t)
        (unwind-protect
            (progn
              (eca-chat-content-received
               session '(:chatId "child" :parentChatId "chat-1"
                         :role "assistant" :content (:type "text" :text "nested")))
              (expect 'eca-chat--viewing-bottom-p :to-have-been-called)
              (expect 'pos-visible-in-window-p :to-have-been-called)
              (expect eca-chat--stream-pending-chunks :to-be nil)
              (expect (buffer-string) :to-match "nested"))
          (eca-chat--stream-cancel)))))

  (it "skips the end check and protection for a collapsed thinking chunk"
    (eca-chat-test--with-streaming-prompt nil
      (let ((session (make-eca--session)))
        (eca-chat-test--receive session buf '(:type "reasonStarted" :id "r1"))
        (eca-chat-test--receive
         session buf '(:type "reasonText" :id "r1" :text "First "))
        (spy-on 'eca-chat--ensure-prompt-end-visible)
        (spy-on 'eca-chat--protect-non-prompt)
        (let ((tick (buffer-chars-modified-tick)))
          (dotimes (_ 5)
            (eca-chat-test--receive
             session buf '(:type "reasonText" :id "r1" :text "more ")))
          (expect (buffer-chars-modified-tick) :to-equal tick)
          (expect 'eca-chat--ensure-prompt-end-visible :not :to-have-been-called)
          (expect 'eca-chat--protect-non-prompt :not :to-have-been-called)))))

  (it "skips the end check for nested text in a collapsed block"
    (eca-chat-test--with-streaming-prompt nil
      (let ((session (make-eca--session)) (eca-chat-stream-flush-interval 1))
        (setf (eca--session-chats session) (list (cons "chat-1" buf)))
        (puthash "child" "parent" eca-chat--subagent-chat-id->tool-call-id)
        (eca-chat--tool-call-subagent-details
         "parent" '(:agent "agent" :task "task") "Calling" nil nil
         eca-chat-mcp-tool-call-loading-symbol nil '(:type "subagent"))
        (spy-on 'eca--session-workspace-folders :and-return-value nil)
        (spy-on 'eca-chat--protect-non-prompt)
        (unwind-protect
            (let ((tick (buffer-chars-modified-tick)))
              (eca-chat-content-received
               session '(:chatId "child" :parentChatId "chat-1"
                         :role "assistant" :content (:type "text" :text "nested")))
              ;; The collapsed parent keeps the text out of the buffer:
              ;; nothing to scroll to, nor to protect.
              (expect (buffer-chars-modified-tick) :to-equal tick)
              (expect 'pos-visible-in-window-p :not :to-have-been-called)
              (expect 'recenter :not :to-have-been-called)
              (expect 'eca-chat--protect-non-prompt :not :to-have-been-called)
              (let ((inhibit-read-only t))
                (eca-chat--expandable-content-toggle "parent" t nil))
              (expect (buffer-string) :to-match "nested"))
          (eca-chat--stream-cancel)))))

  (it "flushes pending text before applying a non-text state update"
    (eca-chat-test--with-streaming-prompt t
      (let ((session (make-eca--session)) (eca-chat-stream-flush-interval 1))
        (spy-on 'eca-chat--schedule-fontify)
        (unwind-protect
            (progn
              (eca-chat-test--capture-timers
               (lambda ()
                 (eca-chat-test--receive session buf '(:type "text" :text "before\n"))))
              (spy-on 'eca-chat--maybe-notify-status-changed :and-call-fake
                      (lambda (&rest _)
                        (expect (eca-chat-test--history-text buf) :to-match "before\n")
                        (expect eca-chat--title :to-equal "Updated")))
              (eca-chat-test--receive session buf '(:type "metadata" :title "Updated"))
              (expect eca-chat--title :to-equal "Updated")
              (expect 'eca-chat--maybe-notify-status-changed :to-have-been-called)
              (expect eca-chat--stream-pending-chunks :to-be nil)
              (expect eca-chat--stream-flush-timer :to-be nil))
          (eca-chat--stream-cancel)))))

  (it "keeps Accept accessible after queued text and a tall approval"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)) (eca-chat-stream-flush-interval 1))
      (spy-on 'eca-chat--schedule-fontify)
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (with-current-buffer buf
              (eca-chat-test--capture-timers
               (lambda ()
                 (eca-chat-test--receive session buf '(:type "text" :text "before\n"))))
              (eca-chat-test--receive
               session buf (eca-chat-test--tall-approval-content "queued-tool"))
              (expect (eca-chat-test--history-index buf "before\n")
                      :to-be-less-than (eca-chat-test--label-start "queued-tool"))
              (expect (window-start) :to-equal
                      (eca-chat-test--label-start "queued-tool"))
              (expect (eca-chat-test--on-accept-button-p "queued-tool") :to-be-truthy)
              (expect eca-chat--stream-pending-chunks :to-be nil)))
        (with-current-buffer buf (eca-chat--stream-cancel))
        (kill-buffer buf))))

  (it "releases the saved marker and restores point on queue-only errors"
    (with-temp-buffer
      (insert "abc")
      (let ((original (symbol-function 'point-marker)) markers)
        (cl-letf (((symbol-function 'point-marker)
                   (lambda () (let ((marker (funcall original)))
                                (push marker markers) marker))))
          (expect (eca-chat--with-point-preserved nil
                    (goto-char (point-min))
                    (error "Receiver failed"))
                  :to-throw 'error))
        (expect (point) :to-equal (point-max))
        (expect (length markers) :to-equal 1)
        (expect (marker-buffer (car markers)) :to-be nil))))

  (it "queues and flushes a hidden chat without visibility work"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)) (eca-chat-stream-flush-interval 1))
      (unwind-protect
          (with-current-buffer buf
            (spy-on 'eca-chat--viewing-bottom-p)
            (spy-on 'eca-chat--ensure-prompt-end-visible)
            (spy-on 'eca-chat--schedule-fontify)
            (let ((timers (eca-chat-test--capture-timers
                           (lambda ()
                             (eca-chat-test--receive
                              session buf '(:type "text" :text "hidden"))))))
              (eca-chat-test--run-timer (car timers)))
            (expect (eca-chat-test--history-text buf) :to-match "hidden")
            (expect 'eca-chat--viewing-bottom-p :not :to-have-been-called)
            (expect 'eca-chat--ensure-prompt-end-visible :not :to-have-been-called))
        (with-current-buffer buf (eca-chat--stream-cancel))
        (kill-buffer buf)))))

(describe "eca-chat--ensure-tool-call-approval-visible"
  ;; Issue #308: a tool call awaiting approval whose expanded body is
  ;; taller than the window must keep its label and buttons in view
  ;; instead of scrolling them above the window to show the prompt.
  (it "anchors the window on the label and focuses Accept when the block overflows"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (eca-chat--with-current-buffer buf
              (eca-chat-test--receive
               session buf (eca-chat-test--tall-approval-content "tool-1"))
              (expect (window-start) :to-equal (eca-chat-test--label-start "tool-1"))
              (expect (eca-chat-test--on-accept-button-p "tool-1") :to-be-truthy)))
        (kill-buffer buf))))

  (it "keeps the prompt at the bottom when the block fits in the window"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (eca-chat--with-current-buffer buf
              (eca-chat-test--receive
               session buf (eca-chat-test--tall-approval-content "tool-1" 3))
              (expect (point) :to-equal (point-max))
              (expect (window-start) :not :to-be-greater-than
                      (eca-chat-test--label-start "tool-1"))))
        (kill-buffer buf))))

  (it "does not scroll when the user is reading earlier content"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (eca-chat--with-current-buffer buf
              (spy-on 'eca-chat--viewing-bottom-p :and-return-value nil)
              (spy-on 'eca-chat--ensure-tool-call-approval-visible)
              (eca-chat--render-content
               session buf "assistant"
               (eca-chat-test--tall-approval-content "tool-1")
               nil)
              (expect 'eca-chat--ensure-tool-call-approval-visible
                      :not :to-have-been-called)))
        (kill-buffer buf))))

  (it "decides whether the user is at the bottom before expanding the block"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (eca-chat--with-current-buffer buf
              (spy-on 'eca-chat--viewing-bottom-p :and-call-fake
                      (lambda (_win)
                        ;; The block must still be collapsed when checked.
                        (not (overlay-get (eca-chat--get-expandable-content "tool-1")
                                          'eca-chat--expandable-content-toggle))))
              (eca-chat--render-content
               session buf "assistant"
               (eca-chat-test--tool-call-content "toolCallPrepare" "tool-1")
               nil)
              (eca-chat--render-content
               session buf "assistant"
               (eca-chat-test--tall-approval-content "tool-1")
               nil)
              (expect 'eca-chat--viewing-bottom-p :to-have-been-called)
              (expect (eca-chat-test--on-accept-button-p "tool-1") :to-be-truthy)))
        (kill-buffer buf)))))

(describe "eca-chat--move-on-from-approval"
  ;; Acting on an approval leaves point inside the tool call block
  ;; (mouse click, RET, or the anchoring above), which turns off
  ;; following the chat, so resolving it must bring point back.
  (it "returns to the prompt when the anchored approval is rejected"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (eca-chat--with-current-buffer buf
              (eca-chat-test--receive
               session buf (eca-chat-test--tall-approval-content "tool-1"))
              (expect (eca-chat-test--on-accept-button-p "tool-1") :to-be-truthy)
              (eca-chat-test--receive
               session buf (eca-chat-test--tall-tool-call-content "toolCallRejected" "tool-1"))
              (expect (point) :to-equal (point-max))
              ;; The block stays expanded, so showing the prompt again
              ;; means scrolling past its label.
              (expect (window-start) :to-be-greater-than
                      (eca-chat-test--label-start "tool-1"))))
        (kill-buffer buf))))

  (it "returns to the prompt after accepting with the mouse on a block that fits"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (eca-chat--with-current-buffer buf
              (eca-chat-test--receive
               session buf (eca-chat-test--tall-approval-content "tool-1" 3))
              (expect (point) :to-equal (point-max))
              ;; A mouse click moves point onto the button before running it.
              (goto-char (eca-chat--tool-call-accept-button-pos "tool-1"))
              (eca-chat-test--receive
               session buf (eca-chat-test--tool-call-content "toolCallRunning" "tool-1"))
              (expect (point) :to-equal (point-max))))
        (kill-buffer buf))))

  (it "anchors on the next pending approval when the acted-on one runs"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (eca-chat--with-current-buffer buf
              ;; Both arrive while the buffer is not displayed, so
              ;; neither anchors on its own.
              (eca-chat--render-content
               session buf "assistant"
               (eca-chat-test--tall-approval-content "tool-1")
               nil)
              (eca-chat--render-content
               session buf "assistant"
               (eca-chat-test--tall-approval-content "tool-2")
               nil)
              (set-window-buffer (selected-window) buf)
              (eca-chat--ensure-tool-call-approval-visible "tool-1")
              (expect (eca-chat-test--on-accept-button-p "tool-1") :to-be-truthy)
              (eca-chat-test--receive
               session buf (eca-chat-test--tool-call-content "toolCallRunning" "tool-1"))
              (expect (window-start) :to-equal (eca-chat-test--label-start "tool-2"))
              (expect (eca-chat-test--on-accept-button-p "tool-2") :to-be-truthy)))
        (kill-buffer buf))))

  (it "leaves point alone when the user is reading elsewhere"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (eca-chat--with-current-buffer buf
              (eca-chat-test--receive
               session buf (eca-chat-test--tall-approval-content "tool-1"))
              (goto-char (point-min))
              (eca-chat-test--receive
               session buf (eca-chat-test--tool-call-content "toolCallRunning" "tool-1"))
              (expect (point) :to-equal (point-min))))
        (kill-buffer buf))))

  (it "leaves point alone inside a tool call that needed no approval"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (set-window-buffer (selected-window) buf)
            (eca-chat--with-current-buffer buf
              (eca-chat-test--receive
               session buf (eca-chat-test--tall-tool-call-content "toolCallRunning" "tool-1"))
              ;; The user expands the running tool call to peek at it.
              (eca-chat--expandable-content-toggle "tool-1" t nil)
              (goto-char (eca-chat-test--label-start "tool-1"))
              (eca-chat-test--receive
               session buf (eca-chat-test--tall-tool-call-content "toolCalled" "tool-1"))
              (expect (point) :to-equal (eca-chat-test--label-start "tool-1"))))
        (kill-buffer buf)))))

(describe "eca-chat--apply-markdown-markup-visibility"
  (it "keeps the historical hidden-markup default"
    (with-temp-buffer
      (let ((eca-chat-hide-markdown-markup t))
        (eca-chat--apply-markdown-markup-visibility)
        (expect (memq 'markdown-markup buffer-invisibility-spec)
                :to-be-truthy))))

  (it "allows markdown markup to stay visible"
    (with-temp-buffer
      (add-to-invisibility-spec 'markdown-markup)
      (let ((eca-chat-hide-markdown-markup nil))
        (eca-chat--apply-markdown-markup-visibility)
        (expect (memq 'markdown-markup buffer-invisibility-spec)
                :to-be nil)))))

(describe "eca-chat--key-pressed-deletion"

  (describe "multi-line prompt"

    (it "deletes newline at beginning of second line"
      (let ((buf (eca-chat-test--make-prompt-buffer "hello\nfooo")))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (eca-chat--prompt-field-start-point))
              (forward-line 1)
              (let ((this-command 'backward-delete-char))
                (eca-chat--key-pressed-deletion
                 (lambda (n &optional _) (delete-char (- n)))
                 1))
              (expect (eca-chat-test--prompt-text buf)
                      :to-equal "hellofooo"))
          (kill-buffer buf))))

    (it "deletes newline even with non-prompt overlays on line"
      (let ((buf (eca-chat-test--make-prompt-buffer "hello\nfooo")))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (eca-chat--prompt-field-start-point))
              (forward-line 1)
              ;; Simulate an hl-line-like overlay on this line
              (make-overlay (line-beginning-position)
                            (line-end-position))
              (let ((this-command 'backward-delete-char))
                (eca-chat--key-pressed-deletion
                 (lambda (n &optional _) (delete-char (- n)))
                 1))
              (expect (eca-chat-test--prompt-text buf)
                      :to-equal "hellofooo"))
          (kill-buffer buf)))))

  (describe "prompt boundary"

    (it "blocks deletion at prompt field start"
      (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (eca-chat--prompt-field-start-point))
              (let ((this-command 'backward-delete-char)
                    (side-effect-called nil))
                (cl-letf (((symbol-function 'ding) #'ignore))
                  (eca-chat--key-pressed-deletion
                   (lambda (&rest _) (setq side-effect-called t))
                   1))
                (expect side-effect-called :to-be nil)
                (expect (eca-chat-test--prompt-text buf)
                        :to-equal "hello")))
          (kill-buffer buf))))

    (it "allows forward deletion at prompt field start"
      ;; Regression: a forward `delete-char' at the prompt start - plain C-d
      ;; and, under evil, `evil-invert-char' (~), `evil-replace' (r),
      ;; `evil-delete-char' (x) and `evil-substitute' (s) - must remove the
      ;; first prompt char.  The boundary guard used to block it too, so ~
      ;; prepended the inverted char instead of replacing it in place.
      (dolist (cmd '(delete-char evil-invert-char evil-replace
                     evil-delete-char evil-substitute))
        (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
          (unwind-protect
              (with-current-buffer buf
                (goto-char (eca-chat--prompt-field-start-point))
                (let ((this-command cmd)
                      (side-effect-called nil))
                  (eca-chat--key-pressed-deletion
                   (lambda (n &optional _)
                     (setq side-effect-called t)
                     (delete-char n))
                   1)
                  (expect side-effect-called :to-be t)
                  (expect (eca-chat-test--prompt-text buf)
                          :to-equal "ello")))
            (kill-buffer buf))))))

  (describe "context line"

    (it "deletes characters of the typed query"
      ;; Regression #306: the prompt boundary guard dinged everywhere above
      ;; the prompt field, context line included, so a typo in `@foo' could
      ;; only be discarded by completing something.
      (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
        (spy-on 'ding)
        (unwind-protect
            (with-current-buffer buf
              (eca-chat-test--type-context-query "foo")
              (let ((this-command 'delete-backward-char))
                (eca-chat--key-pressed-deletion
                 (lambda (n &optional _) (delete-char (- n)))
                 1))
              (expect 'ding :not :to-have-been-called)
              (expect (eca-chat-test--context-text buf) :to-equal "@fo")
              (expect (eca-chat-test--prompt-text buf) :to-equal "hello")
              (expect (eca-chat--prompt-block-broken-p) :to-be nil))
          (kill-buffer buf))))

    (it "deletes query characters through a wrapper of delete-backward-char"
      ;; evil's insert-state backspace calls `delete-backward-char' with a
      ;; positive count under its own `this-command', so the direction of
      ;; the deletion cannot be told from the advice arguments.
      (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
        (spy-on 'ding)
        (unwind-protect
            (with-current-buffer buf
              (eca-chat-test--type-context-query "foo")
              (let ((this-command 'evil-delete-backward-char-and-join))
                (eca-chat--key-pressed-deletion
                 (lambda (n &optional _)
                   ;; Interactive-only, but it is what evil calls.
                   (with-no-warnings (delete-backward-char n)))
                 1))
              (expect 'ding :not :to-have-been-called)
              (expect (eca-chat-test--context-text buf) :to-equal "@fo"))
          (kill-buffer buf))))

    (it "deletes a query character with an evil region deletion"
      (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
        (spy-on 'ding)
        (unwind-protect
            (with-current-buffer buf
              (eca-chat-test--type-context-query "foo")
              (backward-char 1)
              (let ((this-command 'evil-delete-char))
                (eca-chat--key-pressed-deletion
                 (lambda (beg end &rest _) (delete-region beg end))
                 (point) (1+ (point)) 'inclusive nil))
              (expect 'ding :not :to-have-been-called)
              (expect (eca-chat-test--context-text buf) :to-equal "@fo"))
          (kill-buffer buf))))

    (it "keeps the @ prefix of the typed query"
      ;; Backspace right after the `@' used to drop the last context and
      ;; wipe the query; the prefix is protected like the separators.
      (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
        (spy-on 'ding)
        (spy-on 'eca-chat--refresh-context)
        (unwind-protect
            (with-current-buffer buf
              (setq-local eca-chat--context '((:type "file" :path "/x/a.el")))
              (eca-chat-test--type-context-query "foo")
              (backward-char 3)
              (let ((this-command 'delete-backward-char)
                    (side-effect-called nil))
                (eca-chat--key-pressed-deletion
                 (lambda (&rest _) (setq side-effect-called t))
                 1)
                (expect side-effect-called :to-be nil))
              (expect 'ding :not :to-have-been-called)
              (expect 'eca-chat--refresh-context :not :to-have-been-called)
              (expect eca-chat--context :to-equal '((:type "file" :path "/x/a.el")))
              (expect (eca-chat-test--context-text buf) :to-equal "@foo"))
          (kill-buffer buf))))

    (it "removes the last context when backspacing over the trailing @"
      (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
        (spy-on 'eca-chat--refresh-context)
        (unwind-protect
            (with-current-buffer buf
              (setq-local eca-chat--context (list (list :type "file" :path "/x/a.el")
                                                  (list :type "file" :path "/x/b.el")))
              (goto-char (1- (eca-chat--prompt-field-start-point)))
              (let ((this-command 'delete-backward-char)
                    (side-effect-called nil))
                (eca-chat--key-pressed-deletion
                 (lambda (&rest _) (setq side-effect-called t))
                 1)
                (expect side-effect-called :to-be nil))
              (expect eca-chat--context :to-equal '((:type "file" :path "/x/a.el")))
              (expect 'eca-chat--refresh-context :to-have-been-called))
          (kill-buffer buf))))

    (it "drops a context whose item a region deletion cut into"
      ;; A region deletion (evil `d0', `C-u' in insert state...) can take
      ;; part of an item with the query; the list must follow the line.
      (let ((buf (eca-chat-test--make-prompt-buffer "hello"))
            (a (list :type "file" :path "/x/a.el"))
            (b (list :type "file" :path "/x/b.el")))
        (spy-on 'ding)
        (spy-on 'eca-chat--refresh-context)
        (spy-on 'eca-chat--context-presentable-path
                :and-call-fake #'file-name-nondirectory)
        (unwind-protect
            (with-current-buffer buf
              (setq-local eca-chat--context (list a b))
              (let ((start (overlay-start (eca-chat--prompt-context-field-ov))))
                (goto-char start)
                (delete-char 1)
                (insert (eca-chat--context->str a 'static) " "
                        (eca-chat--context->str b 'static) " @foo")
                (expect (eca-chat-test--context-text buf)
                        :to-equal "@a.el @b.el @foo")
                ;; Cut from inside @b.el into the query, leaving @a.el whole.
                (let ((beg (+ start 8))
                      (end (+ start 15)))
                  (goto-char end)
                  (let ((this-command 'evil-delete))
                    (eca-chat--key-pressed-deletion
                     (lambda (beg end &rest _) (delete-region beg end))
                     beg end 'exclusive nil))))
              (expect 'ding :not :to-have-been-called)
              (expect eca-chat--context :to-equal (list a))
              (expect 'eca-chat--refresh-context :to-have-been-called))
          (kill-buffer buf))))

    (it "blocks deletions at the context line start"
      (dolist (cmd '(delete-backward-char delete-char))
        (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
          (spy-on 'ding)
          (unwind-protect
              (with-current-buffer buf
                (eca-chat-test--type-context-query "foo")
                (goto-char (overlay-start (eca-chat--prompt-context-field-ov)))
                (let ((this-command cmd)
                      (side-effect-called nil))
                  (eca-chat--key-pressed-deletion
                   (lambda (&rest _) (setq side-effect-called t))
                   1)
                  (expect side-effect-called :to-be nil))
                (expect 'ding :to-have-been-called)
                (expect (eca-chat-test--context-text buf) :to-equal "@foo")
                (expect (eca-chat--prompt-block-broken-p) :to-be nil))
            (kill-buffer buf)))))

    (it "blocks a forward deletion at the context line end"
      ;; C-d there would take the newline and merge the context line with
      ;; the prompt field.
      (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
        (spy-on 'ding)
        (unwind-protect
            (with-current-buffer buf
              (eca-chat-test--type-context-query "foo")
              (let ((this-command 'delete-char))
                (eca-chat--key-pressed-deletion
                 (lambda (n &optional _) (delete-char n))
                 1))
              (expect 'ding :to-have-been-called)
              (expect (eca-chat-test--context-text buf) :to-equal "@foo")
              (expect (eca-chat-test--prompt-text buf) :to-equal "hello")
              (expect (eca-chat--prompt-block-broken-p) :to-be nil)
              ;; The temporary protection is gone.
              (expect (get-text-property (1- (eca-chat--prompt-field-start-point))
                                         'read-only)
                      :to-be nil))
          (kill-buffer buf))))

    (it "blocks an evil line-wise deletion of the context line"
      (let ((buf (eca-chat-test--make-prompt-buffer "hello")))
        (spy-on 'ding)
        (unwind-protect
            (with-current-buffer buf
              (eca-chat-test--type-context-query "foo")
              (backward-char 2)
              (let* ((this-command 'evil-delete)
                     (start (overlay-start (eca-chat--prompt-context-field-ov)))
                     (end (eca-chat--prompt-field-start-point)))
                (eca-chat--key-pressed-deletion
                 (lambda (beg end &rest _) (delete-region beg end))
                 start end 'line nil))
              (expect 'ding :to-have-been-called)
              (expect (eca-chat-test--context-text buf) :to-equal "@foo")
              (expect (eca-chat-test--prompt-text buf) :to-equal "hello")
              (expect (eca-chat--prompt-block-broken-p) :to-be nil)
              (expect (get-text-property (1- (eca-chat--prompt-field-start-point))
                                         'read-only)
                      :to-be nil))
          (kill-buffer buf)))))

  (describe "prompt items"
    (before-each
      (spy-on 'eca-chat--context-presentable-path :and-call-fake #'identity))

    (it "deletes an item whole with point right after it"
      (let ((buf (eca-chat-test--make-prompt-buffer "see ")))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-max))
              (insert (eca-chat--context->str (list :type "file" :path "/x/a.png") 'static)
                      " now")
              (search-backward " now")
              (let ((this-command 'backward-delete-char))
                (eca-chat--key-pressed-deletion
                 (lambda (n &optional _) (delete-char (- n)))
                 1))
              (expect (eca-chat-test--prompt-text buf) :to-equal "see  now"))
          (kill-buffer buf))))

    (it "deletes the text typed right after an item, not the item"
      (let ((buf (eca-chat-test--make-prompt-buffer "see ")))
        (unwind-protect
            (with-current-buffer buf
              (eca-chat--setup-item-stickiness)
              (goto-char (point-max))
              (insert (eca-chat--context->str (list :type "file" :path "/x/a.png") 'static))
              (insert-and-inherit "and")
              (let ((this-command 'backward-delete-char))
                (eca-chat--key-pressed-deletion
                 (lambda (n &optional _) (delete-char (- n)))
                 1))
              (expect (eca-chat-test--prompt-text buf) :to-equal "see @/x/a.pngan"))
          (kill-buffer buf))))

    (it "never deletes past the prompt start"
      ;; A partial deletion leaves an item shorter than its
      ;; `eca-chat-item-str-length': deleting the rest used to eat the
      ;; context line, pulling the prompt prefix up there.
      (let ((buf (eca-chat-test--make-prompt-buffer "")))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-max))
              (insert (eca-chat--context->str
                       (list :type "file" :path "/some/long/path/a.png") 'static))
              (delete-region (+ 4 (eca-chat--prompt-field-start-point)) (point-max))
              (let ((this-command 'backward-delete-char))
                (eca-chat--key-pressed-deletion
                 (lambda (n &optional _) (delete-char (- n)))
                 1))
              (expect (eca-chat-test--prompt-text buf) :to-equal "")
              (expect (eca-chat-test--context-text buf) :to-equal "@")
              (expect (eca-chat--prompt-block-broken-p) :to-be nil))
          (kill-buffer buf))))))

(describe "eca-chat--insert-prompt"
  (it "pads text glued to the word before it and returns its end"
    (let ((buf (eca-chat-test--make-prompt-buffer "look")))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-max))
            (let ((end (eca-chat--insert-prompt "@a.el ")))
              (expect (eca-chat-test--prompt-text buf) :to-equal "look @a.el ")
              (expect end :to-equal (point-max))))
        (kill-buffer buf))))

  (it "does not pad text inserted after a space"
    (let ((buf (eca-chat-test--make-prompt-buffer "look ")))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-max))
            (eca-chat--insert-prompt "@a.el ")
            (expect (eca-chat-test--prompt-text buf) :to-equal "look @a.el "))
        (kill-buffer buf))))

  (it "appends to the prompt first line when point is elsewhere"
    (let ((buf (eca-chat-test--make-prompt-buffer "look")))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-min))
            (let ((end (eca-chat--insert-prompt "@a.el ")))
              (expect (eca-chat-test--prompt-text buf) :to-equal "look @a.el ")
              (expect end :to-equal (point-max))
              (expect (point) :to-equal (point-min))))
        (kill-buffer buf)))))

(describe "eca-chat--key-pressed-kill"

  (it "clamps backward-kill-sentence to the prompt field start"
    ;; Regression #305: the sentence motion crossed the context area
    ;; and the separator, collapsing the prompt block overlays.
    (let ((buf (eca-chat-test--make-prompt-buffer "foo"))
          (kill-ring nil))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-max))
            (eca-chat--key-pressed-kill #'backward-kill-sentence)
            (expect (eca-chat-test--prompt-text buf) :to-equal "")
            (expect (eca-chat--prompt-block-broken-p) :to-be nil)
            (expect (buffer-substring-no-properties
                     (point-min) (eca-chat--prompt-field-start-point))
                    :to-equal "header\n\n--- \n@\n"))
        (kill-buffer buf))))

  (it "keeps backward-kill-sexp inside the prompt field"
    ;; An unbalanced sexp would scan above the prompt field; narrowed
    ;; to the field it signals instead of corrupting the block.
    (let ((buf (eca-chat-test--make-prompt-buffer "foo)"))
          (kill-ring nil))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-max))
            (expect (eca-chat--key-pressed-kill #'backward-kill-sexp)
                    :to-throw 'scan-error)
            (expect (eca-chat-test--prompt-text buf) :to-equal "foo)")
            (expect (eca-chat--prompt-block-broken-p) :to-be nil))
        (kill-buffer buf))))

  (it "still kills normally within the prompt field"
    (let ((buf (eca-chat-test--make-prompt-buffer "hello world"))
          (kill-ring nil))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-max))
            (eca-chat--key-pressed-kill #'backward-kill-sexp)
            (expect (eca-chat-test--prompt-text buf) :to-equal "hello "))
        (kill-buffer buf))))

  (it "blocks kills above the prompt field"
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (overlay-start (eca-chat--prompt-context-field-ov)))
            (let ((killed nil)
                  (before (buffer-string)))
              (cl-letf (((symbol-function 'ding) #'ignore))
                (eca-chat--key-pressed-kill
                 (lambda (&rest _) (setq killed t))))
              (expect killed :to-be nil)
              (expect (buffer-string) :to-equal before)))
        (kill-buffer buf))))

  (it "passes through in non-chat buffers"
    (with-temp-buffer
      (let ((killed nil))
        (eca-chat--key-pressed-kill (lambda (&rest _) (setq killed t)))
        (expect killed :to-be t)))))

(defun eca-chat-test--transient-text ()
  "Return the text between the progress area and the context line."
  (buffer-substring-no-properties
   (overlay-end (eca-chat--prompt-progress-field-ov))
   (overlay-start (eca-chat--prompt-context-field-ov))))

(describe "eca-chat--refresh-transient-area"

  (it "renders segments between the progress area and the context line"
    ;; #322: rendered right above the prompt field, the stop line split
    ;; the context line from the prompt it belongs to.
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--chat-loading t)
            (eca-chat--refresh-transient-area)
            ;; The stop button is a pill, padded with spaces.
            (expect (eca-chat-test--transient-text)
                    :to-equal "  stop \n\n")
            (expect (eca-chat-test--context-text buf) :to-equal "@")
            (expect (eca-chat-test--prompt-text buf) :to-equal "foo")
            (expect (eca-chat--prompt-block-broken-p) :to-be nil))
        (kill-buffer buf))))

  (it "lists the stop line first, then the steered and queued prompts"
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--chat-loading t)
            (setq-local eca-chat--steered-prompt "steer me")
            (setq-local eca-chat--queued-prompt "queue me")
            (eca-chat--refresh-transient-area)
            (expect (eca-chat-test--transient-text)
                    ;; Pills drop the brackets of [-].
                    :to-equal (concat "  stop \n"
                                      "Steering: steer me  - \n"
                                      "Queued: queue me  - \n\n"))
            (expect (eca-chat-test--context-text buf) :to-equal "@"))
        (kill-buffer buf))))

  (it "re-renders in place and leaves no line behind once idle"
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--chat-loading t)
            (setq-local eca-chat--queued-prompt "queue me")
            (eca-chat--refresh-transient-area)
            (eca-chat--refresh-transient-area)
            (expect (eca-chat-test--transient-text)
                    :to-equal "  stop \nQueued: queue me  - \n\n")
            (setq-local eca-chat--chat-loading nil)
            (setq-local eca-chat--queued-prompt nil)
            (eca-chat--refresh-transient-area)
            (expect (buffer-substring-no-properties
                     (point-min) (eca-chat--prompt-field-start-point))
                    :to-equal "header\n\n--- \n@\n")
            (expect (eca-chat-test--prompt-text buf) :to-equal "foo"))
        (kill-buffer buf))))

  (it "keeps point on the context line"
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (unwind-protect
          (with-current-buffer buf
            (goto-char (overlay-start (eca-chat--prompt-context-field-ov)))
            (setq-local eca-chat--chat-loading t)
            (eca-chat--refresh-transient-area)
            (expect (point)
                    :to-equal (overlay-start (eca-chat--prompt-context-field-ov))))
        (kill-buffer buf))))

  (it "moves the context line down whole in a real prompt block"
    ;; Overlays starting the line, like the thumbnail of an image chip,
    ;; must not grow over the lines inserted above it.
    (let ((buf (eca-chat-test--make-live-render-buffer "answer")))
      (unwind-protect
          (with-current-buffer buf
            (let* ((context-start (overlay-start (eca-chat--prompt-context-field-ov)))
                   (chip-ov (make-overlay context-start (1+ context-start))))
              (setq-local eca-chat--chat-loading t)
              (eca-chat--refresh-transient-area)
              (expect (buffer-substring-no-properties
                       (eca-chat--prompt-area-start-point) (point-max))
                      :to-equal "--- \n  stop \n\n@\n")
              (expect (buffer-substring-no-properties
                       (overlay-start chip-ov) (overlay-end chip-ov))
                      :to-equal "@")
              (expect (eca-chat--prompt-block-broken-p) :to-be nil)))
        (kill-buffer buf))))

  (it "does not signal when the prompt block is corrupted"
    ;; Regression #305: an unguarded kill that ate a newline of the
    ;; prompt block markup inverted the area bounds, making every
    ;; refresh fail with args-out-of-range.  The block must then be
    ;; reported broken so `eca-chat-clear-prompt' rebuilds it.
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (unwind-protect
          (with-current-buffer buf
            (let ((context-start (overlay-start (eca-chat--prompt-context-field-ov))))
              (delete-region (1- context-start) context-start))
            (expect (eca-chat--refresh-transient-area) :not :to-throw)
            (expect (eca-chat--prompt-block-broken-p) :to-be-truthy))
        (kill-buffer buf)))))

(describe "eca-chat--rebuild-prompt-area"

  (it "restores the prompt block markup after corruption"
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (unwind-protect
          (with-current-buffer buf
            (let ((prompt-start (eca-chat--prompt-field-start-point)))
              (delete-region (1- prompt-start) prompt-start))
            (expect (eca-chat--prompt-block-broken-p) :to-be-truthy)
            (eca-chat--rebuild-prompt-area)
            (expect (eca-chat--prompt-block-broken-p) :to-be nil)
            (expect (eca-chat-test--prompt-text buf) :to-equal "")
            (expect (eca-chat--refresh-transient-area) :not :to-throw))
        (kill-buffer buf))))

  (it "restores the given prompt text"
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (unwind-protect
          (with-current-buffer buf
            (let ((prompt-start (eca-chat--prompt-field-start-point)))
              (delete-region (1- prompt-start) prompt-start))
            (eca-chat--rebuild-prompt-area "draft")
            (expect (eca-chat--prompt-block-broken-p) :to-be nil)
            (expect (eca-chat-test--prompt-text buf) :to-equal "draft"))
        (kill-buffer buf)))))

(describe "eca-chat-clear-prompt"

  (it "clears the prompt without rebuilding when healthy"
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (spy-on 'eca-session)
      (spy-on 'eca-chat--get-last-buffer :and-return-value buf)
      (unwind-protect
          (progn
            (eca-chat-clear-prompt)
            (with-current-buffer buf
              (expect (eca-chat-test--prompt-text buf) :to-equal "")
              ;; Structure untouched: no rebuild happened.
              (expect (buffer-substring-no-properties
                       (point-min) (eca-chat--prompt-field-start-point))
                      :to-equal "header\n\n--- \n@\n")))
        (kill-buffer buf))))

  (it "rebuilds the prompt block markup when corrupted"
    (let ((buf (eca-chat-test--make-prompt-buffer "foo")))
      (spy-on 'eca-session)
      (spy-on 'eca-chat--get-last-buffer :and-return-value buf)
      (unwind-protect
          (progn
            (with-current-buffer buf
              (let ((prompt-start (eca-chat--prompt-field-start-point)))
                (delete-region (1- prompt-start) prompt-start)))
            (eca-chat-clear-prompt)
            (with-current-buffer buf
              (expect (eca-chat--prompt-block-broken-p) :to-be nil)
              (expect (eca-chat-test--prompt-text buf) :to-equal "")))
        (kill-buffer buf)))))

(describe "eca-chat--protect-non-prompt"

  (it "blocks editing inside the history area"
    (let ((buf (eca-chat-test--make-prompt-buffer "hello"))
          (eca-chat-read-only-history t))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat--protect-non-prompt)
            (goto-char (+ (point-min) 3))
            (expect (insert "x") :to-throw 'text-read-only)
            (goto-char (+ (point-min) 3))
            (expect (delete-char 1) :to-throw 'text-read-only))
        (kill-buffer buf))))

  (it "blocks inserting at the very top of the buffer"
    (let ((buf (eca-chat-test--make-prompt-buffer "hello"))
          (eca-chat-read-only-history t))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat--protect-non-prompt)
            (goto-char (point-min))
            (expect (insert "x") :to-throw 'text-read-only))
        (kill-buffer buf))))

  (it "keeps the prompt editable"
    (let ((buf (eca-chat-test--make-prompt-buffer "hello"))
          (eca-chat-read-only-history t))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat--protect-non-prompt)
            (goto-char (point-max))
            (insert " world")
            (expect (eca-chat-test--prompt-text buf) :to-equal "hello world"))
        (kill-buffer buf))))

  (it "marks newly inserted (streamed) content read-only"
    (let ((buf (eca-chat-test--make-prompt-buffer "hello"))
          (eca-chat-read-only-history t))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat--protect-non-prompt)
            (let ((inhibit-read-only t))
              (goto-char (eca-chat--content-insertion-point))
              (insert "streamed text"))
            (eca-chat--protect-non-prompt)
            (expect (get-text-property (+ (point-min) 8) 'read-only) :to-be t))
        (kill-buffer buf))))

  (it "does nothing when eca-chat-read-only-history is nil"
    (let ((buf (eca-chat-test--make-prompt-buffer "hello"))
          (eca-chat-read-only-history nil))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat--protect-non-prompt)
            (goto-char (point-min))
            (insert "x")
            (expect (char-after (point-min)) :to-equal ?x))
        (kill-buffer buf))))

  (it "locks the separator and task area but keeps context/prompt editable"
    (let ((buf (eca-chat-test--make-prompt-buffer "hi"))
          (eca-chat-read-only-history t))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat--protect-non-prompt)
            (let ((sep (eca-chat--prompt-area-start-point))
                  (prog (overlay-start (eca-chat--prompt-progress-field-ov)))
                  (ctx (overlay-start (eca-chat--prompt-context-field-ov))))
              ;; The separator is read-only.
              (goto-char sep)
              (expect (insert "x") :to-throw 'text-read-only)
              ;; The task area, up to the newline before the progress, is read-only.
              (goto-char (- prog 2))
              (expect (insert "x") :to-throw 'text-read-only)
              ;; The progress area start stays editable.
              (goto-char prog)
              (insert "p")
              ;; The context area stays editable.
              (goto-char ctx)
              (insert "c")
              ;; The prompt stays editable.
              (goto-char (point-max))
              (insert "!")
              (expect (eca-chat-test--prompt-text buf) :to-equal "hi!")))
        (kill-buffer buf))))

  (it "stops at TO, leaving the rest of the history alone"
    (let ((buf (eca-chat-test--make-prompt-buffer "hello"))
          (eca-chat-read-only-history t))
      (unwind-protect
          (with-current-buffer buf
            ;; The history is "header": protect its first 3 chars only.
            (eca-chat--protect-non-prompt (point-min) (+ (point-min) 3))
            (expect (get-text-property (+ (point-min) 2) 'read-only) :to-be t)
            (expect (get-text-property (+ (point-min) 3) 'read-only) :to-be nil)
            ;; The boundary before the editable areas is not reached.
            (expect (get-text-property (+ (point-min) 2) 'rear-nonsticky)
                    :to-be nil))
        (kill-buffer buf))))

  (it "re-protects only the toggled block"
    (let ((buf (eca-chat-test--make-render-buffer))
          (eca-chat-read-only-history t))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--add-expandable-content
             "b1" (propertize "Block" 'font-lock-face 'error) "inside the block")
            (spy-on 'eca-chat--protect-non-prompt :and-call-through)
            (eca-chat--expandable-content-toggle "b1" t nil)
            (let* ((ov-label (eca-chat--get-expandable-content "b1"))
                   (ov-content (overlay-get ov-label
                                            'eca-chat--expandable-content-ov-content)))
              (expect 'eca-chat--protect-non-prompt
                      :to-have-been-called-with
                      (overlay-start ov-label) (overlay-end ov-content))
              (expect (get-text-property (overlay-start ov-content) 'read-only)
                      :to-be t)))
        (kill-buffer buf))))

  ;; Issue #337: the change hooks got the whole protected range on each
  ;; streamed chunk, e.g. rescanning the turn for markdown checkboxes.
  (it "protects without running the change hooks nor recording undo"
    (let ((buf (eca-chat-test--make-prompt-buffer "hello"))
          (eca-chat-read-only-history t)
          (changes nil))
      (unwind-protect
          (with-current-buffer buf
            (buffer-enable-undo)
            (setq buffer-undo-list nil)
            (add-hook 'after-change-functions
                      (lambda (beg end _len) (push (cons beg end) changes))
                      nil t)
            (eca-chat--protect-non-prompt)
            (expect (get-text-property (point-min) 'read-only) :to-be t)
            (expect changes :to-be nil)
            (expect buffer-undo-list :to-be nil))
        (kill-buffer buf)))))

(defun eca-chat-test--shown-prompt-block ()
  "Return the lines shown from the last line of the chat to the context line."
  (let ((pos (save-excursion
               (goto-char (eca-chat--content-insertion-point))
               (skip-chars-backward "\n")
               (line-beginning-position)))
        (status-ov (eca-chat--prompt-progress-field-ov))
        (shown ""))
    (while (< pos (eca-chat--prompt-field-start-point))
      (when (= pos (overlay-start status-ov))
        (setq shown (concat shown (overlay-get status-ov 'before-string))))
      (unless (invisible-p pos)
        (setq shown (concat shown
                            (when (eq (char-before pos) ?\n)
                              (get-text-property pos 'line-prefix))
                            (string (char-after pos)))))
      (cl-incf pos))
    (mapcar #'string-trim (split-string (substring-no-properties shown) "\n"))))

(describe "Prompt block layout"
  (it "shows one empty line above the separator while an answer grows"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode))
      (eca-chat--allow-write
       (eca-chat--add-text-content "text")
       (expect (eca-chat-test--shown-prompt-block)
               :to-equal '("text" "" "---" "@" ""))
       (eca-chat--add-text-content "\n\nmore")
       (expect (eca-chat-test--history-text (current-buffer))
               :to-equal "text\n\nmore\n\n"))))

  (it "adds below the chat whatever the separator"
    (dolist (case '(("" . "") ("\n" . "") ("\n---" . "---")))
      (let* ((eca-chat-prompt-separator (car case))
             (buf (eca-chat-test--make-live-render-buffer "One")))
        (unwind-protect
            (eca-chat--with-current-buffer buf
              (eca-chat--add-paragraph "Two")
              (expect (eca-chat-test--history-text buf) :to-equal "One\n\nTwo\n\n")
              (expect (eca-chat-test--shown-prompt-block)
                      :to-equal (list "Two" "" (cdr case) "@" "")))
          (kill-buffer buf)))))

  (it "shows one empty line above the separator under an open block"
    (with-temp-buffer
      (let ((shown '("▍ › ▍ Reading" "▍" "" "---" "@" ""))
            (eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)
        (eca-chat--allow-write
         (eca-chat--add-expandable-content "agent" "explorer" "")
         (eca-chat--add-expandable-content "tool" "Reading" "output" "agent")
         (eca-chat--expandable-content-toggle "agent")
         (expect (eca-chat-test--shown-prompt-block) :to-equal shown)))))

  (it "starts a new text after a tool call that shows no block"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant-text session buf "Before")
            (dolist (type '("toolCallPrepare" "toolCalled"))
              (eca-chat-test--render-assistant
               session buf
               (list :type type :id "t1" :name "task" :server "eca"
                     :arguments '(:op "plan")
                     :details (eca-chat-test--task-details "Do it"))))
            (eca-chat-test--render-assistant-text session buf "After")
            (eca-chat--stream-flush)
            (expect (eca-chat-test--history-text buf)
                    :to-equal "Before\n\nAfter\n\n")
            (eca-chat--refresh-copy-scopes)
            (eca-chat-copy-at-point t)
            (expect (current-kill 0) :to-equal "After"))
        (kill-buffer buf))))

  (it "goes on with a text after an update of a block above it"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (hook (list :type "hookActionStarted" :actionType "shell" :id "h1" :name "lint")))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant session buf hook)
            (eca-chat-test--render-assistant-text session buf "One")
            (eca-chat-test--render-assistant
             session buf (append (list :type "hookActionFinished" :status 0) hook))
            (eca-chat-test--render-assistant-text session buf " two")
            (eca-chat--stream-flush)
            (expect (eca-chat-test--history-text buf) :to-match "\n\nOne two\n\n\\'"))
        (kill-buffer buf))))

  (it "starts a new text with a new turn, not with a new request of it"
    ;; A follow-up of a hook shows no user message between the turns,
    ;; and not all providers report the usage of a turn.
    (let* ((buf (eca-chat-test--make-live-render-buffer ""))
           (session (make-eca--session :chats (list (cons "chat-1" buf)))))
      (cl-flet ((status (status)
                  (eca-chat-status-changed
                   session (list :chatId "chat-1" :status status))))
        (unwind-protect
            (eca-chat--with-current-buffer buf
              (status "running")
              (eca-chat-test--render-assistant-text session buf "One")
              (status "running")
              (eca-chat-test--render-assistant-text session buf " two")
              (status "idle")
              (status "running")
              (eca-chat-test--render-assistant-text session buf "Three")
              (status "idle")
              (expect (eca-chat-test--history-text buf)
                      :to-equal "One two\n\nThree\n\n"))
          (kill-buffer buf)))))

  (it "goes on with a text after the prompt block was rebuilt"
    (let ((buf (eca-chat-test--make-live-render-buffer "One")))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--rebuild-prompt-area)
            (eca-chat--add-text-content " two")
            (expect (eca-chat-test--history-text buf) :to-equal "One two\n\n"))
        (kill-buffer buf))))

  (it "keeps the tasks below the separator after the prompt block was rebuilt"
    (let* ((buf (eca-chat-test--make-live-render-buffer "One"))
           (session (make-eca--session))
           (finish-task (lambda (&rest subjects)
                          (eca-chat--render-content
                           session buf "assistant"
                           (eca-chat-test--task-tool-call-content
                            "toolCalled" "task-1" nil
                            (apply #'eca-chat-test--task-details subjects))
                           nil))))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (funcall finish-task "First")
            (eca-chat--rebuild-prompt-area)
            (expect (eca-chat-test--shown-prompt-block)
                    :to-equal '("One" "" "---" "▍ Tasks  (0/1)" "" "@" ""))
            (funcall finish-task "First" "Second")
            (expect (eca-chat-test--history-text buf) :to-equal "One\n\n")
            (expect (eca-chat-test--shown-prompt-block)
                    :to-equal '("One" "" "---" "▍ Tasks  (0/2)" "" "@" "")))
        (kill-buffer buf))))

  (it "shows the status, stop and the task between single empty lines"
    (let ((buf (eca-chat-test--make-live-render-buffer "text"))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            ;; The status is not known yet right after sending a prompt.
            (eca-chat--set-chat-loading session t)
            (expect (eca-chat-test--shown-prompt-block)
                    :to-equal '("text" "" "---" "⏳   stop" "" "@" ""))
            ;; Its button works from the keyboard too.
            (spy-on 'eca-chat--stop-prompt)
            (goto-char (point-min))
            (search-forward "stop")
            (backward-char)
            (call-interactively (key-binding (kbd "RET")))
            (expect 'eca-chat--stop-prompt :to-have-been-called)
            (setq-local eca-chat--progress-text "Calling tool")
            (setq-local eca-chat--task-state
                        (eca-chat-test--task-details "Do it"))
            (eca-chat--render-task-widget)
            ;; Undo in the prompt must not change the task area.
            (expect buffer-undo-list :to-be nil)
            (setq-local eca-chat--queued-prompt "queue me")
            (eca-chat--refresh-transient-area)
            (expect (eca-chat-test--shown-prompt-block)
                    :to-equal '("text" "" "---" "▍ Tasks  (0/1)" ""
                                "⏳ Calling tool      stop"
                                "Queued: queue me  -" "" "@" ""))
            ;; Nothing left to stop, but the turn goes on until it ends.
            (eca-chat--set-chat-loading session 'stopping)
            (expect (nth 5 (eca-chat-test--shown-prompt-block))
                    :to-equal "⏳ Calling tool")
            (setq-local eca-chat--queued-prompt nil)
            (eca-chat--spinner-stop)
            (eca-chat--set-chat-loading session nil)
            (expect (eca-chat-test--shown-prompt-block)
                    :to-equal '("text" "" "---" "▍ Tasks  (0/1)" "" "@" ""))
            (expect (eca-chat--prompt-block-broken-p) :to-be nil))
        (with-current-buffer buf
          (when (timerp eca-chat--stopping-safety-timer)
            (cancel-timer eca-chat--stopping-safety-timer))
          (when (timerp eca-chat--modeline-timer)
            (cancel-timer eca-chat--modeline-timer)))
        (kill-buffer buf))))

  (it "can be stopped once the chat is fontified"
    ;; Font-lock drops what keeps the text after the read-only chat and
    ;; separator editable.
    (with-temp-buffer
      (let* ((session (make-eca--session))
             (eca--chat-init-session session)
             (eca--chat-init-skip-welcome t))
        (spy-on 'eca-api-notify)
        (eca-chat-mode)
        (eca-chat--allow-write
         (eca-chat--add-text-content "text")
         (eca-chat--set-chat-loading session t)
         (eca-chat--protect-non-prompt))
        (font-lock-ensure (point-min) (point-max))
        (eca-chat--stop-prompt session)
        (expect (eca-chat-test--shown-prompt-block)
                :to-equal '("text" "" "---" "⏳" "" "@" ""))
        ;; Like the timer for a server that never confirms the stop.
        (eca-chat--set-chat-loading session nil)
        (expect (eca-chat-test--shown-prompt-block)
                :to-equal '("text" "" "---" "@" "")))))

  (it "shows an added segment under the status, even when it is the first"
    (let ((buf (eca-chat-test--make-live-render-buffer "text"))
          (eca-chat-transient-area-segments
           (cons (lambda () "mine\n") eca-chat-transient-area-segments)))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--chat-loading t)
            (eca-chat--refresh-transient-area)
            (expect (eca-chat-test--shown-prompt-block)
                    :to-equal '("text" "" "---" "⏳   stop" "mine" "" "@" "")))
        (kill-buffer buf))))

  (it "shows a status without a running prompt on its own line"
    (let ((buf (eca-chat-test--make-live-render-buffer "text")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--progress-text "Logging in")
            (setq-local eca-chat--progress-start-time (current-time))
            (eca-chat--refresh-progress buf)
            (expect (eca-chat-test--shown-prompt-block)
                    :to-equal '("text" "" "---" "⏳ Logging in    0s" "" "@" ""))
            ;; Without a face, the empty line takes the one of the context
            ;; after it, like the underline of a file.
            (let ((shown (overlay-get (eca-chat--prompt-progress-field-ov)
                                      'before-string)))
              (expect (get-text-property (1- (length shown)) 'face shown)
                      :to-be 'default)
              (expect (get-text-property (string-match "0s" shown)
                                         'font-lock-face shown)
                      :to-be 'eca-chat-time-face)
              (expect (get-text-property (string-match "0s" shown) 'face shown)
                      :to-be nil)))
        (kill-buffer buf))))

  (it "shows one hourglass when the status has its own"
    (let ((buf (eca-chat-test--make-live-render-buffer "text")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--progress-text "⏳ Rate limited. Retrying in 20s")
            (eca-chat--refresh-progress buf)
            (expect (eca-chat-test--shown-prompt-block)
                    :to-equal '("text" "" "---" "⏳ Rate limited. Retrying in 20s"
                                "" "@" "")))
        (kill-buffer buf)))))

(describe "eca-chat completion trigger detection"
  (it "triggers context completion when a char like ( precedes @"
    (let ((eca-chat--id "chat-123")
          (eca-chat--context '())
          (session (make-eca--session)))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca--session-workspace-folders :and-return-value '("/local/path"))
      (spy-on 'eca-api-request-while-no-input :and-return-value '(:contexts []))
      (spy-on 'eca-chat--find-typed-query :and-return-value "")
      (spy-on 'eca-chat--point-at-new-context-p :and-return-value nil)
      (with-temp-buffer
        (insert "(@")
        (let* ((capf-res (eca-chat-completion-at-point))
               (completion-fn (nth 2 capf-res)))
          (funcall completion-fn "" nil t)
          (expect 'eca-chat--find-typed-query :to-have-been-called-with eca-chat-context-prefix)))))

  (it "triggers file completion when a char like ( precedes #"
    (let ((eca-chat--id "chat-123")
          (session (make-eca--session)))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca--session-workspace-folders :and-return-value '("/local/path"))
      (spy-on 'eca-api-request-while-no-input :and-return-value '(:files []))
      (spy-on 'eca-chat--find-typed-query :and-return-value "")
      (spy-on 'eca-chat--point-at-new-context-p :and-return-value nil)
      (with-temp-buffer
        (insert "(#")
        (let* ((capf-res (eca-chat-completion-at-point))
               (completion-fn (nth 2 capf-res)))
          (funcall completion-fn "" nil t)
          (expect 'eca-chat--find-typed-query :to-have-been-called-with eca-chat-filepath-prefix)))))

  (it "does not trigger when @ is preceded by a word char"
    (spy-on 'eca-api-request-while-no-input :and-return-value '(:contexts []))
    (spy-on 'eca-chat--point-at-new-context-p :and-return-value nil)
    (spy-on 'eca-chat--point-at-prompt-field-p :and-return-value nil)
    (with-temp-buffer
      (insert "foo@bar")
      (expect (eca-chat-completion-at-point) :to-be nil)
      (expect 'eca-api-request-while-no-input :not :to-have-been-called)))

  (it "spans the completion region from just after @ to point"
    (let ((eca-chat--id "chat-123")
          (eca-chat--context '())
          (session (make-eca--session)))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca--session-workspace-folders :and-return-value '("/ws"))
      (spy-on 'eca-chat--point-at-new-context-p :and-return-value nil)
      (with-temp-buffer
        (insert "see @src/ec")
        (let ((capf-res (eca-chat-completion-at-point)))
          (expect (nth 0 capf-res)
                  :to-equal (+ (point-min) (length "see @")))
          (expect (nth 1 capf-res) :to-equal (point)))))))

(describe "eca-chat--completion-path-label"
  (it "keeps the typed directory part as the label prefix"
    (expect (eca-chat--completion-path-label "src/e" '("/ws") "/ws/src/eca/chat.el" nil)
            :to-equal "src/eca/chat.el"))

  (it "appends a slash to directory labels"
    (expect (eca-chat--completion-path-label "src/e" '("/ws") "/ws/src/eca" t)
            :to-equal "src/eca/"))

  (it "relativizes against a workspace root for plain queries"
    (expect (eca-chat--completion-path-label "chat" '("/ws") "/ws/src/eca/chat.el" nil)
            :to-equal "src/eca/chat.el"))

  (it "keeps ~ prefixed queries as typed"
    (expect (eca-chat--completion-path-label "~/dev/fo" '("/ws")
                                             (expand-file-name "~/dev/foo") nil)
            :to-equal "~/dev/foo"))

  (it "falls back to the absolute path outside any root"
    (expect (eca-chat--completion-path-label "x" '("/ws") "/other/x.el" nil)
            :to-equal "/other/x.el")))

(describe "eca-chat completion directory drill-in"
  (it "keeps completing instead of finalizing a directory item"
    (spy-on 'eca-chat--completion-retrigger)
    (with-temp-buffer
      (let ((item (propertize "src/eca/"
                              'eca-chat-completion-item
                              '(:type "directory" :path "/ws/src/eca")
                              'face 'eca-chat-context-file-face)))
        (insert "@" item)
        (eca-chat--completion-context-from-prompt-exit-function item 'finished))
      (expect (buffer-string) :to-equal "@src/eca/")
      (expect (get-text-property 2 'eca-chat-completion-item) :to-be nil)
      (expect 'eca-chat--completion-retrigger :to-have-been-called)))

  (it "finalizes a file item into a chip with trailing space"
    (let ((session (make-eca--session :workspace-folders '("/ws"))))
      (spy-on 'eca-session :and-return-value session)
      (with-temp-buffer
        (let ((item (propertize "src/eca/chat.el"
                                'eca-chat-completion-item
                                '(:type "file" :path "/ws/src/eca/chat.el"))))
          (insert "@" item)
          (eca-chat--completion-context-from-prompt-exit-function item 'finished))
        (expect (buffer-string) :to-equal "@chat.el "))))

  (it "keeps completing for directories from the # prompt"
    (spy-on 'eca-chat--completion-retrigger)
    (with-temp-buffer
      (let ((item (propertize "src/eca/"
                              'eca-chat-completion-item
                              '(:type "directory" :path "/ws/src/eca"))))
        (insert "#" item)
        (eca-chat--completion-file-from-prompt-exit-function item 'finished))
      (expect (buffer-string) :to-equal "#src/eca/")
      (expect 'eca-chat--completion-retrigger :to-have-been-called))))

(describe "eca-chat--completion-cached-items"
  (it "does not cache interrupted (nil) responses"
    (with-temp-buffer
      (let* ((calls 0)
             (fetch (lambda () (setq calls (1+ calls)) nil)))
        (expect (eca-chat--completion-cached-items
                 'eca-chat--context-completion-cache "q" fetch :contexts #'identity)
                :to-be nil)
        (eca-chat--completion-cached-items
         'eca-chat--context-completion-cache "q" fetch :contexts #'identity)
        (expect calls :to-equal 2))))

  (it "caches successful responses including empty ones"
    (with-temp-buffer
      (let* ((calls 0)
             (fetch (lambda () (setq calls (1+ calls)) '(:contexts []))))
        (eca-chat--completion-cached-items
         'eca-chat--context-completion-cache "q" fetch :contexts #'identity)
        (expect (eca-chat--completion-cached-items
                 'eca-chat--context-completion-cache "q" fetch :contexts #'identity)
                :to-equal nil)
        (expect calls :to-equal 1))))

  (it "caches per query"
    (with-temp-buffer
      (expect (eca-chat--completion-cached-items
               'eca-chat--context-completion-cache "a"
               (lambda () '(:contexts ["a"])) :contexts #'identity)
              :to-equal '("a"))
      (expect (eca-chat--completion-cached-items
               'eca-chat--context-completion-cache "b"
               (lambda () '(:contexts ["b"])) :contexts #'identity)
              :to-equal '("b"))
      (expect (eca-chat--completion-cached-items
               'eca-chat--context-completion-cache "a"
               (lambda () (error "Should not fetch")) :contexts #'identity)
              :to-equal '("a")))))

(describe "eca-chat--raw-prompt-contexts"
  (it "resolves workspace-relative raw tokens into contexts"
    (let* ((root (make-temp-file "eca-test-ws" t))
           (file (expand-file-name "foo.el" root))
           (dir (expand-file-name "sub" root))
           (session (make-eca--session)))
      (unwind-protect
          (progn
            (write-region "" nil file)
            (make-directory dir)
            (setf (eca--session-workspace-folders session) (list root))
            (spy-on 'eca-session :and-return-value session)
            (let ((buf (eca-chat-test--make-prompt-buffer
                        "check @foo.el and @sub/ and @missing.el")))
              (unwind-protect
                  (with-current-buffer buf
                    ;; Built outside `expect': on Emacs 29 buttercup's
                    ;; interpreted oclosure thunks shadow the `:type'
                    ;; keyword inside expect args.
                    (let ((expected (list (list :type "file" :path file)
                                          (list :type "directory" :path dir))))
                      (expect (eca-chat--raw-prompt-contexts)
                              :to-equal expected)))
                (kill-buffer buf))))
        (delete-directory root t))))

  (it "skips chip tokens and absolute or ~ mentions"
    (let ((session (make-eca--session))
          (buf (eca-chat-test--make-prompt-buffer "")))
      (spy-on 'eca-session :and-return-value session)
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-max))
            (insert (propertize "@chip.el" 'eca-chat-context-item
                                '(:type "file" :path "/x/chip.el")))
            (insert " @/absolute/path @~/thing")
            (expect (eca-chat--raw-prompt-contexts) :to-be nil))
        (kill-buffer buf)))))

(describe "eca-chat--maybe-finalize-context-token"
  (it "turns a raw @dir token into a context chip after a space"
    (let* ((root (make-temp-file "eca-test-ws" t))
           (dir (expand-file-name "sub" root))
           (session (make-eca--session)))
      (unwind-protect
          (progn
            (make-directory dir)
            (setf (eca--session-workspace-folders session) (list root))
            (spy-on 'eca-session :and-return-value session)
            (spy-on 'eca-chat--point-at-new-context-p :and-return-value nil)
            (let ((buf (eca-chat-test--make-prompt-buffer "@sub/ ")))
              (unwind-protect
                  (with-current-buffer buf
                    (goto-char (point-max))
                    (eca-chat--maybe-finalize-context-token)
                    (expect (eca-chat-test--prompt-text buf) :to-equal "@sub ")
                    ;; Built outside `expect', see eca-chat--raw-prompt-contexts
                    ;; test above.
                    (let ((expected (list :type "directory" :path dir)))
                      (expect (get-text-property
                               (eca-chat--prompt-field-start-point)
                               'eca-chat-context-item)
                              :to-equal expected)))
                (kill-buffer buf))))
        (delete-directory root t))))

  (it "leaves non-path tokens alone"
    (let ((session (make-eca--session))
          (buf (eca-chat-test--make-prompt-buffer "hello @nope ")))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-chat--point-at-new-context-p :and-return-value nil)
      (unwind-protect
          (with-current-buffer buf
            (goto-char (point-max))
            (eca-chat--maybe-finalize-context-token)
            (expect (eca-chat-test--prompt-text buf) :to-equal "hello @nope "))
        (kill-buffer buf)))))

(describe "eca-chat path mapping"
  (describe "chat/queryContext"
    (it "maps paths in :contexts to remote"
      (let ((eca-chat--id "chat-123")
            (eca-chat--context '((:type "file" :path "/local/path/file.txt")))
            (session (make-eca--session)))
        (spy-on 'eca-session :and-return-value session)
        (spy-on 'eca--session-workspace-folders :and-return-value '("/local/path"))
        (spy-on 'eca--path-local-to-remote :and-return-value "/remote/path/file.txt")
        (spy-on 'eca-api-request-while-no-input :and-return-value '(:contexts []))
        (spy-on 'eca-chat--find-typed-query :and-return-value "")
        (spy-on 'eca-chat--point-at-new-context-p :and-return-value nil)
        (with-temp-buffer
          (insert "@")
          (let* ((capf-res (eca-chat-completion-at-point))
                 (completion-fn (nth 2 capf-res)))
            (funcall completion-fn "" nil t)
            (expect 'eca--path-local-to-remote :to-have-been-called-with "/local/path/file.txt")
            (expect 'eca-api-request-while-no-input :to-have-been-called-with
                    session
                    :method "chat/queryContext"
                    :params (list :chatId "chat-123"
                                  :query ""
                                  :contexts [(:type "file" :path "/remote/path/file.txt")])))))))

  (describe "chat/promptSteer"
    (it "normalizes the message prompt"
      (let ((eca-chat--id "chat-456")
            (session (make-eca--session)))
        (spy-on 'eca-api-notify)
        (spy-on 'eca--path-local-to-remote :and-return-value "/remote/path/file.txt")
        (let ((prompt (propertize "@file.txt"
                                  'eca-chat-expanded-item-str "@file.txt"
                                  'eca-chat-item-type 'context)))
          (eca-chat--steer-prompt session prompt)
          (expect 'eca--path-local-to-remote :to-have-been-called-with "file.txt")
          (expect 'eca-api-notify :to-have-been-called-with
                  session
                  :method "chat/promptSteer"
                  :params (list :chatId "chat-456"
                                :message "@/remote/path/file.txt"))))))

  (describe "eca-chat--normalize-prompt"
    (it "handles relative paths in expansions"
      (let ((default-directory "/local/path/"))
        (spy-on 'eca--path-local-to-remote :and-return-value "/remote/path/file.txt")
        (let ((prompt (propertize "@file.txt"
                                  'eca-chat-expanded-item-str "@file.txt"
                                  'eca-chat-item-type 'context)))
          (expect (eca-chat--normalize-prompt prompt)
                  :to-equal "@/remote/path/file.txt")
          (expect 'eca--path-local-to-remote :to-have-been-called-with "file.txt"))))))

(defun eca-chat-test--button-at (text str)
  "Return the button action of the first STR in TEXT, or nil."
  (when-let* ((pos (string-search str text)))
    (get-text-property pos 'eca-button-on-action text)))

(describe "eca-chat--relativize-filename-for-workspace-root"
  (before-all
    ;; Loading TRAMP checks files itself, so load it before spying.
    (file-remote-p "/ssh:host:/proj/a.el"))

  (it "relativizes remote files against their root without touching them"
    (spy-on 'file-truename)
    (spy-on 'file-exists-p)
    (expect (eca-chat--relativize-filename-for-workspace-root
             "/ssh:host:/proj/src/a.el" '("/ssh:host:/other" "/ssh:host:/proj/"))
            :to-equal "src/a.el")
    (expect 'file-truename :not :to-have-been-called)
    (expect 'file-exists-p :not :to-have-been-called))

  (it "keeps remote files outside every root as they are"
    (dolist (path '("/ssh:host:/project/a.el" "/ssh:host:/proj" "/ssh:host:/proj/"
                    "/ssh:other:/proj/a.el"))
      (expect (eca-chat--relativize-filename-for-workspace-root
               path '("/ssh:host:/proj"))
              :to-equal path))))

(describe "eca-chat--file-change-diff"
  (before-all
    ;; Loading TRAMP checks files itself, so load it before spying.
    (file-remote-p "/ssh:host:/proj/a.el"))

  (it "links an existing local file relative to its workspace root"
    (let* ((root (make-temp-file "eca-chat-test" t))
           (path (expand-file-name "a.el" root)))
      (unwind-protect
          (progn
            (write-region "" nil path nil 'silent)
            (let ((text (eca-chat--file-change-diff path "+x" (list root))))
              (expect (eca-chat-test--button-at text "a.el") :to-be-truthy)
              (expect (string-search root text) :to-be nil)))
        (delete-directory root t))))

  (it "does not link a missing local file"
    (let ((text (eca-chat--file-change-diff "/nonexistent/eca/a.el" "+x" nil)))
      (expect (string-search "/nonexistent/eca/a.el" text) :to-be-truthy)
      (expect (eca-chat-test--button-at text "/nonexistent/eca/a.el") :to-be nil)))

  (it "links remote files without checking them, which would block Emacs"
    (spy-on 'file-exists-p)
    (spy-on 'file-truename)
    (let ((text (eca-chat--file-change-diff
                 "/ssh:host:/proj/src/a.el" "+x" '("/ssh:host:/proj"))))
      (expect (eca-chat-test--button-at text "src/a.el") :to-be-truthy)
      (expect (string-search "/ssh:host:" text) :to-be nil)
      (expect 'file-exists-p :not :to-have-been-called)
      (expect 'file-truename :not :to-have-been-called))))

(defun eca-chat-test--file-change-label-face (path roots)
  "Return the face of the file name in the file change label of PATH.
ROOTS are the workspace roots."
  (get-text-property 0 'font-lock-face
                     (eca-chat--file-change-details-label
                      (list :path path :linesAdded 1 :linesRemoved 0)
                      roots)))

(defun eca-chat-test--label-face (id string)
  "Return the `font-lock-face' of STRING in the label of block ID."
  (save-excursion
    (goto-char (overlay-start (eca-chat--get-expandable-content id)))
    (search-forward string)
    (get-text-property (match-beginning 0) 'font-lock-face)))

(describe "eca-chat--file-change-details-label"
  (before-all
    ;; Loading TRAMP checks files itself, so load it before spying.
    (file-remote-p "/ssh:host:/proj/a.el"))

  (it "keeps the file change label face for files inside the workspace"
    (let ((other (make-temp-file "eca-chat-test" t))
          (root (make-temp-file "eca-chat-test" t)))
      (unwind-protect
          ;; New files don't exist yet while their change awaits approval.
          (expect (eca-chat-test--file-change-label-face
                   (expand-file-name "src/new.el" root) (list other root))
                  :to-be 'eca-chat-file-change-label-face)
        (delete-directory other t)
        (delete-directory root t))))

  (it "shows files outside every workspace root with the outside face"
    (let ((root (make-temp-file "eca-chat-test" t))
          (scratch (make-temp-file "eca-chat-test" t)))
      (unwind-protect
          (progn
            (expect (eca-chat-test--file-change-label-face
                     (expand-file-name "foo.py" scratch) (list root))
                    :to-be 'eca-chat-file-change-label-outside-workspace-face)
            (expect (eca-chat-test--file-change-label-face
                     (expand-file-name "foo.py" scratch) nil)
                    :to-be 'eca-chat-file-change-label-outside-workspace-face))
        (delete-directory root t)
        (delete-directory scratch t))))

  (it "tells remote files apart without touching them, which would block Emacs"
    (spy-on 'file-truename)
    (spy-on 'file-exists-p)
    (expect (eca-chat-test--file-change-label-face
             "/ssh:host:/proj/src/a.el" '("/ssh:host:/proj"))
            :to-be 'eca-chat-file-change-label-face)
    (expect (eca-chat-test--file-change-label-face
             "/ssh:host:/tmp/foo.py" '("/ssh:host:/proj"))
            :to-be 'eca-chat-file-change-label-outside-workspace-face)
    (expect 'file-truename :not :to-have-been-called)
    (expect 'file-exists-p :not :to-have-been-called))

  (it "never checks remote roots for local files, which would block Emacs"
    ;; Server paths outside its TRAMP roots, like its /tmp, aren't
    ;; translated to TRAMP names, so they look local.
    (spy-on 'file-truename)
    (expect (eca-chat-test--file-change-label-face
             "/tmp/foo.py" '("/ssh:host:/proj"))
            :to-be 'eca-chat-file-change-label-outside-workspace-face)
    (expect 'file-truename :not :to-have-been-called))

  (it "colors the file name of rendered file change tool calls"
    (let* ((buf (eca-chat-test--make-render-buffer))
           (root (make-temp-file "eca-chat-test" t))
           (session (make-eca--session :workspace-folders (list root)))
           ;; Resolve path mappings from SESSION, as the server
           ;; message handling does, instead of from the buffer.
           (eca--path-session session)
           (eca-chat-shrink-called-tools nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (pcase-dolist (`(,id . ,path)
                           `(("tool-1" . ,(expand-file-name "inside.el" root))
                             ("tool-2" . "/nonexistent/eca/outside.el")))
              (eca-chat--render-content
               session buf "assistant"
               (list :type "toolCalled" :id id :name "edit_file"
                     :server "eca" :summary "Editing file"
                     :details (list :type "fileChange" :path path :diff "+x"
                                    :linesAdded 1 :linesRemoved 0))
               (eca--session-workspace-folders session)))
            (expect (eca-chat-test--label-face "tool-1" "inside.el")
                    :to-be 'eca-chat-file-change-label-face)
            (expect (eca-chat-test--label-face "tool-2" "outside.el")
                    :to-be 'eca-chat-file-change-label-outside-workspace-face))
        (kill-buffer buf)
        (delete-directory root t))))

  (it "ends the label with a diff button"
    (let ((buf (eca-chat-test--make-render-buffer)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--render-content
             (make-eca--session) buf "assistant"
             (list :type "toolCalled" :id "tool-1" :name "write_file"
                   :server "eca" :summary "Creating"
                   :details (list :type "fileChange" :path "/tmp/a.el" :diff "+x"
                                  :linesAdded 1 :linesRemoved 0))
             nil)
            (goto-char (eca-chat-test--label-start "tool-1"))
            (let ((label (buffer-substring-no-properties (point) (line-end-position))))
              ;; A pill, padded with spaces.
              (expect label :to-match " diff \\'")
              (expect label :not :to-match "view diff"))
            (expect (eca-chat-test--label-face "tool-1" "diff")
                    :to-be (eca--button-face 'eca-chat-diff-view-face)))
        (kill-buffer buf)))))

(describe "eca-chat copy command"
  (it "copies fenced code block content"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "```elisp\n(+ 1 2)\n```\n")
        (eca-chat--refresh-code-copy-scopes (point-min) (point-max))
        (goto-char (point-min))
        (search-forward "(+ 1 2)")
        (eca-chat-copy-at-point)
        (expect (current-kill 0 t) :to-equal "(+ 1 2)"))))

  (it "keeps no markers in code block scopes, following edits before them"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "```elisp\n(+ 1 2)\n```\n")
        (eca-chat--refresh-code-copy-scopes (point-min) (point-max))
        (let ((scope (-first (lambda (ov) (overlay-get ov 'eca-chat--code-copy-scope))
                             (overlays-in (point-min) (point-max)))))
          ;; Every edit of the buffer has to update each marker.
          (expect (seq-filter #'markerp (overlay-properties scope)) :to-be nil)
          (goto-char (point-min))
          (insert "Intro\n")
          (expect (eca-chat--copy-scope-range scope)
                  :to-equal (cons (save-excursion
                                    (goto-char (point-min))
                                    (search-forward "(+ 1 2)")
                                    (match-beginning 0))
                                  (save-excursion
                                    (goto-char (point-max))
                                    (search-backward "```")))))
        (goto-char (point-min))
        (search-forward "(+ 1 2)")
        (eca-chat-copy-at-point)
        (expect (current-kill 0 t) :to-equal "(+ 1 2)"))))

  (it "copies two-backtick fenced code block content"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "``bash\naz login\n``\n")
        (eca-chat--refresh-code-copy-scopes (point-min) (point-max))
        (goto-char (point-min))
        (search-forward "az login")
        (eca-chat-copy-at-point)
        (expect (current-kill 0 t) :to-equal "az login"))))

  (it "copies the whole assistant response"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "Answer\n")
        (eca-chat--refresh-response-copy-scope (point-min) (point-max))
        (goto-char (point-min))
        (eca-chat-copy-at-point)
        (expect (current-kill 0 t) :to-equal "Answer"))))

  (it "does not insert visible copy controls"
    (with-temp-buffer
      (setq major-mode 'eca-chat-mode)
      (insert "Answer\n```elisp\n(+ 1 2)\n```\n")
      (let ((original (buffer-string)))
        (eca-chat--refresh-response-copy-scope (point-min) (point-max))
        (eca-chat--refresh-code-copy-scopes (point-min) (point-max))
        (expect (buffer-string) :to-equal original)
        (expect (-first (lambda (overlay)
                          (overlay-get overlay 'eca-chat--response-copy-scope))
                        (overlays-in (point-min) (point-max)))
                :not :to-be nil)
        (expect (-first (lambda (overlay)
                          (overlay-get overlay 'eca-chat--code-copy-scope))
                        (overlays-in (point-min) (point-max)))
                :not :to-be nil))))

  (it "adds copy scopes to each fenced code block"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "```bash\naz webapp list-runtimes --os linux -o table\n```\n\n")
        (insert "```bash\naz webapp show --name <APP_NAME> --resource-group <RG> ")
        (insert "--query \"siteConfig.linuxFxVersion\" -o tsv\n```\n")
        (eca-chat--refresh-code-copy-scopes (point-min) (point-max))
        (let ((overlays (seq-filter
                         (lambda (overlay)
                           (overlay-get overlay 'eca-chat--code-copy-scope))
                         (overlays-in (point-min) (point-max)))))
          (expect (length overlays) :to-be 2))
        (goto-char (point-min))
        (search-forward "az webapp list-runtimes")
        (eca-chat-copy-at-point)
        (search-forward "az webapp show")
        (eca-chat-copy-at-point)
        (expect (car kill-ring)
                :to-equal
                "az webapp show --name <APP_NAME> --resource-group <RG> --query \"siteConfig.linuxFxVersion\" -o tsv")
        (expect (cadr kill-ring)
                :to-equal
                "az webapp list-runtimes --os linux -o table"))))

  (it "does not add copy scopes to rendered user messages"
    (with-temp-buffer
      (setq major-mode 'eca-chat-mode)
      (insert "User says:\n```elisp\n(+ 1 2)\n```\n")
      (setq-local eca-chat--last-user-message-pos (point-max))
      (let ((ov (make-overlay (point-max) (point-max))))
        (overlay-put ov 'eca-chat-prompt-area t))
      (eca-chat--refresh-copy-scopes)
      (expect (-first (lambda (overlay)
                        (overlay-get overlay 'eca-chat--code-copy-scope))
                      (overlays-in (point-min) (point-max)))
              :to-be nil)
      (expect (-first (lambda (overlay)
                        (overlay-get overlay 'eca-chat--response-copy-scope))
                      (overlays-in (point-min) (point-max)))
              :to-be nil)))

  (it "copies only assistant text after a tool interruption"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "Intro\n")
        (eca-chat--mark-response-copy-break "toolCalled" nil)
        (let ((final-start (point)))
          (insert "Final answer\n")
          (let ((ov (make-overlay (point) (point))))
            (overlay-put ov 'eca-chat-prompt-area t))
          (setq-local eca-chat--last-response-copy-start final-start)
          (eca-chat--refresh-copy-scopes)
          (goto-char final-start)
          (eca-chat-copy-at-point)
          (expect (current-kill 0 t) :to-equal "Final answer")))))

  (it "copies response text including fenced code"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "Answer\n```elisp\n(+ 1 2)\n```\n")
        (let ((ov (make-overlay (point) (point))))
          (overlay-put ov 'eca-chat-prompt-area t))
        (setq-local eca-chat--last-response-copy-start (point-min))
        (eca-chat--refresh-copy-scopes)
        (goto-char (point-min))
        (eca-chat-copy-at-point)
        (expect (current-kill 0 t)
                :to-equal "Answer\n```elisp\n(+ 1 2)\n```"))))

  (it "prefers code block scopes over response scopes"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "Answer\n```elisp\n(+ 1 2)\n```\n")
        (let ((ov (make-overlay (point) (point))))
          (overlay-put ov 'eca-chat-prompt-area t))
        (setq-local eca-chat--last-response-copy-start (point-min))
        (eca-chat--refresh-copy-scopes)
        (goto-char (point-min))
        (search-forward "(+ 1 2)")
        (eca-chat-copy-at-point)
        (expect (current-kill 0 t) :to-equal "(+ 1 2)"))))

  (it "falls back to the latest response"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "Previous assistant response\n")
        (insert "User question that should not be copied\n")
        (setq-local eca-chat--last-response-copy-start nil)
        (let ((latest-start (point)))
          (insert "Latest answer only\n")
          (let ((ov (make-overlay (point) (point))))
            (overlay-put ov 'eca-chat-prompt-area t))
          (setq-local eca-chat--last-response-copy-start latest-start)
          (eca-chat--refresh-copy-scopes)
          (goto-char (point-min))
          (eca-chat-copy-at-point)
          (expect (current-kill 0 t)
                  :to-equal "Latest answer only")))))

  (it "keeps an older response scoped to that response"
    (let (kill-ring
          kill-ring-yank-pointer)
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (insert "Previous assistant response\n")
        (let ((ov (make-overlay (point) (point))))
          (overlay-put ov 'eca-chat-prompt-area t))
        (setq-local eca-chat--last-response-copy-start (point-min))
        (eca-chat--refresh-copy-scopes)
        (save-excursion
          (goto-char (eca-chat--content-insertion-point))
          (insert "User question that should not be copied\n")
          (insert "Latest answer only\n"))
        (goto-char (point-min))
        (eca-chat-copy-at-point)
        (expect (current-kill 0 t)
                :to-equal "Previous assistant response")))))

(describe "eca-chat--font-lock-ensure"
  (it "fontifies and requests a redisplay update"
    (with-temp-buffer
      (spy-on 'font-lock-ensure :and-return-value 'fontified)
      (spy-on 'force-window-update)
      (expect (eca-chat--font-lock-ensure 1 1) :to-equal 'fontified)
      (expect 'font-lock-ensure :to-have-been-called-with 1 1)
      (expect 'force-window-update
              :to-have-been-called-with (current-buffer)))))

(describe "eca-chat--schedule-fontify"
  (it "uses stable fontification from the current turn"
    (with-temp-buffer
      (insert "abc")
      (setq-local eca-chat--last-user-message-pos 2)
      (setq-local eca-chat-fontify-debounce-interval 0.15)
      (let (scheduled)
        (cl-letf (((symbol-function 'run-with-idle-timer)
                   (lambda (_secs _repeat fn &rest args)
                     (setq scheduled (lambda () (apply fn args)))
                     'test-timer)))
          (spy-on 'eca-chat--font-lock-ensure)
          (eca-chat--schedule-fontify)
          (expect scheduled :to-be-truthy)
          (save-window-excursion
            (set-window-buffer (selected-window) (current-buffer))
            (funcall scheduled))
          (expect 'eca-chat--font-lock-ensure
                  :to-have-been-called-with 2 (point-max))
          (expect eca-chat--fontify-timer :to-be nil)))))

  (it "leaves a chat shown in no window to jit-lock"
    (with-temp-buffer
      (insert "abc")
      (setq-local eca-chat-fontify-debounce-interval 0.15)
      (let (scheduled)
        (cl-letf (((symbol-function 'run-with-idle-timer)
                   (lambda (_secs _repeat fn &rest args)
                     (setq scheduled (lambda () (apply fn args)))
                     'test-timer)))
          (spy-on 'eca-chat--font-lock-ensure)
          (eca-chat--schedule-fontify)
          (expect (get-buffer-window (current-buffer) t) :to-be nil)
          (funcall scheduled)
          (expect 'eca-chat--font-lock-ensure :not :to-have-been-called)
          (expect eca-chat--fontify-timer :to-be nil))))))

(describe "markdown lists in chat"

  (it "show their markers in a quiet face, whatever the theme colors them"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)
        (expect (memq 'eca-chat-list-marker-face
                      (flatten-tree (cdr (assq 'markdown-list-face face-remapping-alist))))
                :to-be-truthy)
        (expect (face-attribute 'eca-chat-list-marker-face :inherit) :to-be 'shadow))))

  (it "show lighter bullets, unless told to keep those of markdown"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)
        (expect markdown-list-item-bullets :to-equal '("•" "◦" "▪" "▫"))))
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            (eca-chat-list-bullets nil))
        (eca-chat-mode)
        (expect (local-variable-p 'markdown-list-item-bullets) :to-be nil)))))

(defun eca-chat-test--insert-history (&rest texts)
  "Insert TEXTS before the prompt; a cons (header . TEXT) is a header."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (eca-chat--content-insertion-point))
      (dolist (text texts)
        (if (consp text)
            (insert (propertize (cdr text)
                                'eca-chat-user-message-header t))
          (insert text))))))

(defun eca-chat-test--code-p (needle)
  "Non-nil when the first NEEDLE in the buffer is in a fenced code block."
  (save-excursion
    (goto-char (point-min))
    (search-forward needle)
    (get-text-property (match-beginning 0) 'markdown-gfm-code)))

(describe "eca-chat code fence scan"
  (it "finds the start of the turn before a position"
    (with-temp-buffer
      (insert "before\n")
      (let ((header (point)))
        (insert (propertize "You  12:00\n" 'eca-chat-user-message-header t)
                "reply\n")
        (expect (eca-chat--turn-start (point-max)) :to-be header)
        (expect (eca-chat--turn-start (1+ header)) :to-be header)
        (expect (eca-chat--turn-start 3) :to-be nil))))

  (it "finds the end of the turn after a position"
    (with-temp-buffer
      (insert "before\n")
      (let ((first (point)))
        (insert (propertize "You  12:00\n" 'eca-chat-user-message-header t)
                "reply\n")
        (let ((second (point)))
          (insert (propertize "You  12:01\n" 'eca-chat-user-message-header t)
                  "reply\n")
          (expect (eca-chat--turn-end (point-min) (point-max)) :to-be first)
          (expect (eca-chat--turn-end first (point-max)) :to-be second)
          (expect (eca-chat--turn-end (+ first 3) (point-max)) :to-be second)
          (expect (eca-chat--turn-end first (1- second)) :to-be (1- second))
          (expect (eca-chat--turn-end second (point-max)) :to-be (point-max))))))

  (it "tells the current turn as messages come, go and move"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (let ((block (lambda (id) (eca-chat-test--block-start buf id)))
                  (turn (lambda ()
                          (eca-chat--turn-start
                           (eca-chat--content-insertion-point)))))
              (eca-chat-test--render-user-message buf "first" "u1")
              (expect (funcall turn) :to-equal (funcall block "u1"))
              ;; An older page, right at the header of the turn.
              (let ((eca-chat--insertion-point-override
                     (copy-marker (funcall block "u1") t)))
                (eca-chat--with-overlays-pushed-past (funcall block "u1")
                  (eca-chat-test--render-user-message buf "older" "u0")))
              (expect (funcall block "u0") :to-be-less-than (funcall block "u1"))
              (expect (funcall turn) :to-equal (funcall block "u1"))
              (eca-chat-test--render-user-message buf "second" "u2")
              (expect (funcall turn) :to-equal (funcall block "u2"))
              (expect (eca-chat--turn-start (1- (funcall block "u2")))
                      :to-equal (funcall block "u1"))
              ;; A rollback.
              (eca-chat--truncate-from "u2")
              (expect (funcall turn) :to-equal (funcall block "u1"))
              (eca-chat-test--render-user-message buf "third" "u3")
              (expect (funcall turn) :to-equal (funcall block "u3"))))
        (kill-buffer buf))))

  (it "doesn't scan the current turn for its header"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "question" "u1")
            (spy-on 'previous-single-property-change :and-call-through)
            (expect (eca-chat--turn-start (point-max))
                    :to-equal (eca-chat-test--block-start buf "u1"))
            (expect 'previous-single-property-change
                    :not :to-have-been-called))
        (kill-buffer buf))))

  (it "only narrows the look for an open fence to the turn"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            fence-scans other-scans)
        (eca-chat-mode)
        (eca-chat-test--insert-history "old turn\n"
                                       '(header . "You  12:00\n")
                                       "new reply\n")
        (let ((header (save-excursion
                        (goto-char (point-min))
                        (search-forward "You  12:00")
                        (line-beginning-position)))
              (beg (save-excursion
                     (goto-char (point-min))
                     (search-forward "new reply")
                     (match-beginning 0))))
          ;; The history is propertized already, as it is when a reply
          ;; streams in: else `syntax-ppss' would propertize the old
          ;; turn, before any header, while it propertizes the new one.
          (syntax-propertize (point-max))
          (spy-on 'markdown-find-previous-prop :and-call-fake
                  (lambda (&rest _)
                    (push (point-min) fence-scans)
                    nil))
          ;; It calls `syntax-ppss', whose cache for narrowed buffers is
          ;; the one of `eca-chat--fontify-region'.
          (spy-on 'markdown-syntax-propertize-comments :and-call-fake
                  (lambda (&rest _) (push (point-min) other-scans)))
          (funcall syntax-propertize-function beg (point-max))
          (expect (delete-dups fence-scans) :to-equal (list header))
          (expect other-scans :to-equal (list 1))
          ;; Markdown calls it directly on edits at the end of the
          ;; buffer, as when typing in the prompt (#333).
          (setq fence-scans nil)
          (markdown-syntax-propertize beg (point-max))
          (expect (delete-dups fence-scans) :to-equal (list header))
          (expect (point-min) :to-be 1)))))

  (it "leaves other markdown buffers alone"
    (with-temp-buffer
      (gfm-mode)
      (insert "```\nopen\n"
              (propertize "You  12:00\n" 'eca-chat-user-message-header t))
      (syntax-propertize (point-max))
      (goto-char (point-max))
      (expect (markdown-find-previous-block) :to-be-truthy)))

  (it "keeps a fence of an earlier turn out of the later turns"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)
        (eca-chat-test--insert-history "```\nunclosed\n")
        (funcall syntax-propertize-function (point-min)
                 (eca-chat--content-insertion-point))
        (let ((beg (eca-chat--content-insertion-point)))
          ;; The fence below opens a block of its own: closing the
          ;; earlier one would make this turn's text code.
          (eca-chat-test--insert-history '(header . "You  12:00\n")
                                         "plain answer\n```\n")
          (funcall syntax-propertize-function beg
                   (eca-chat--content-insertion-point)))
        (expect (eca-chat-test--code-p "plain answer") :to-be nil))))

  (it "keeps it out of a user message, propertized from the line above it"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)
        (eca-chat-test--insert-history "```\nunclosed\n")
        (funcall syntax-propertize-function (point-min)
                 (eca-chat--content-insertion-point))
        (let ((beg (eca-chat--content-insertion-point)))
          ;; The blank line comes with the message.
          (eca-chat-test--insert-history "\n" '(header . "You  12:00\n")
                                         "question\n```\npasted\n```\nthanks\n")
          (funcall syntax-propertize-function beg
                   (eca-chat--content-insertion-point)))
        (expect (eca-chat-test--code-p "question") :to-be nil)
        (expect (eca-chat-test--code-p "pasted") :to-be-truthy)
        (expect (eca-chat-test--code-p "thanks") :to-be nil))))

  (it "keeps it out of the later turns propertized along with it"
    ;; As after expanding a block above them.
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)
        (eca-chat-test--insert-history
         "```\nunclosed\n\n"
         '(header . "You  12:00\n") "answer\n```\nblock\n```\nafter\n\n"
         '(header . "You  12:01\n") "next answer\n")
        (funcall syntax-propertize-function (point-min) (point-max))
        (expect (eca-chat-test--code-p "answer") :to-be nil)
        (expect (eca-chat-test--code-p "block") :to-be-truthy)
        (expect (eca-chat-test--code-p "after") :to-be nil)
        (expect (eca-chat-test--code-p "next answer") :to-be nil))))

  (it "still continues a fence streamed in chunks within a turn"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)
        (eca-chat-test--insert-history '(header . "You  12:00\n")
                                       "```\nfirst chunk\n")
        (funcall syntax-propertize-function (point-min)
                 (eca-chat--content-insertion-point))
        (let ((beg (eca-chat--content-insertion-point)))
          (eca-chat-test--insert-history "second chunk\n```\nafter\n")
          (funcall syntax-propertize-function beg
                   (eca-chat--content-insertion-point)))
        (expect (eca-chat-test--code-p "first chunk") :to-be-truthy)
        (expect (eca-chat-test--code-p "second chunk") :to-be-truthy)
        (expect (eca-chat-test--code-p "after") :to-be nil)))))

(describe "eca-chat prompt fontification guard"
  (it "keeps prompt markdown after-change extension enabled by default"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            markdown-called)
        (eca-chat-mode)
        (goto-char (eca-chat--prompt-field-start-point))
        (expect eca-chat-fontify-prompt :to-be-truthy)
        (cl-letf (((symbol-function 'markdown-font-lock-extend-region-function)
                   (lambda (&rest _args)
                     (setq markdown-called t))))
          (run-hook-with-args 'jit-lock-after-change-extend-region-functions
                              (point) (point) 0))
        (expect markdown-called :to-be-truthy))))

  (it "keeps prompt syntax propertize enabled by default"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            calls)
        (eca-chat-mode)
        (let ((prompt-start (eca-chat--prompt-field-start-point)))
          (goto-char prompt-start)
          (insert "prompt")
          (expect eca-chat-fontify-prompt :to-be-truthy)
          (setq-local eca-chat--syntax-propertize-function
                      (lambda (beg end)
                        (push (list beg end) calls)))
          (funcall syntax-propertize-function prompt-start (point-max))
          (expect (nreverse calls)
                  :to-equal (list (list prompt-start (point-max))))))))

  (it "wraps markdown syntax region extension in chat buffers"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)
        (expect (memq #'eca-chat--syntax-propertize-extend-region-function
                      syntax-propertize-extend-region-functions)
                :to-be-truthy)
        (expect (memq #'markdown-syntax-propertize-extend-region
                      syntax-propertize-extend-region-functions)
                :to-be nil))))

  (it "keeps prompt syntax region extension enabled by default"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            calls)
        (eca-chat-mode)
        (goto-char (eca-chat--prompt-field-start-point))
        (insert "prompt")
        (expect eca-chat-fontify-prompt :to-be-truthy)
        (cl-letf (((symbol-function 'markdown-syntax-propertize-extend-region)
                   (lambda (beg end)
                     (push (list beg end) calls)
                     nil)))
          (run-hook-wrapped 'syntax-propertize-extend-region-functions
                            (lambda (fn)
                              (funcall fn (point) (point-max))
                              nil)))
        (expect calls :to-be-truthy))))

  (it "can skip markdown syntax extension for prompt syntax queries"
    (with-temp-buffer
      (let ((eca-chat-fontify-prompt nil)
            (eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            calls)
        (eca-chat-mode)
        (save-excursion
          (goto-char (eca-chat--content-insertion-point))
          (eca-chat--insert (make-string 1000 ?x))
          (eca-chat--insert "\n"))
        (goto-char (eca-chat--prompt-field-start-point))
        (insert "```\nprompt\n")
        (cl-letf (((symbol-function 'markdown-syntax-propertize-extend-region)
                   (lambda (beg end)
                     (push (list beg end) calls)
                     nil)))
          (syntax-ppss-flush-cache (point-min))
          (syntax-ppss (point)))
        (expect calls :to-be nil))))

  (it "still uses markdown syntax extension for history queries"
    (with-temp-buffer
      (let ((eca-chat-fontify-prompt nil)
            (eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            calls)
        (eca-chat-mode)
        (save-excursion
          (goto-char (eca-chat--content-insertion-point))
          (eca-chat--insert (make-string 1000 ?x))
          (eca-chat--insert "\n"))
        (goto-char (point-min))
        (forward-char 10)
        (let ((prompt-start (eca-chat--prompt-area-start-point)))
          (cl-letf (((symbol-function 'markdown-syntax-propertize-extend-region)
                     (lambda (beg end)
                       (push (list beg end (point-max)) calls)
                       nil)))
            (syntax-ppss-flush-cache (point-min))
            (syntax-ppss (point)))
          (expect calls :to-be-truthy)
          (expect (< (caar calls) prompt-start) :to-be-truthy)
          (expect (cl-third (car calls)) :to-equal prompt-start)))))

  (it "fontifies through the prompt area by default"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            calls)
        (eca-chat-mode)
        (save-excursion
          (goto-char (eca-chat--content-insertion-point))
          (eca-chat--insert "history\n"))
        (expect eca-chat-fontify-prompt :to-be-truthy)
        (cl-letf (((symbol-function 'font-lock-default-fontify-region)
                   (lambda (beg end loudly)
                     (push (list beg end loudly) calls))))
          (eca-chat--fontify-region (point-min) (point-max))
          (expect (nreverse calls)
                  :to-equal (list (list (point-min) (point-max) nil)))))))

  (it "can skip markdown after-change extension for prompt edits"
    (with-temp-buffer
      (let ((eca-chat-fontify-prompt nil)
            (eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            markdown-called)
        (eca-chat-mode)
        (goto-char (eca-chat--prompt-field-start-point))
        (cl-letf (((symbol-function 'markdown-font-lock-extend-region-function)
                   (lambda (&rest _args)
                     (setq markdown-called t))))
          (run-hook-with-args 'jit-lock-after-change-extend-region-functions
                              (point) (point) 0))
        (expect markdown-called :to-be nil))))

  (it "can skip syntax propertize for prompt-only regions"
    (with-temp-buffer
      (let ((eca-chat-fontify-prompt nil)
            (eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            calls)
        (eca-chat-mode)
        (goto-char (eca-chat--prompt-field-start-point))
        (insert "prompt")
        (setq-local eca-chat--syntax-propertize-function
                    (lambda (beg end)
                      (push (list beg end) calls)))
        (funcall syntax-propertize-function
                 (eca-chat--prompt-field-start-point)
                 (point-max))
        (expect calls :to-be nil))))

  (it "still runs syntax propertize for history regions"
    (with-temp-buffer
      (let ((eca-chat-fontify-prompt nil)
            (eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            calls)
        (eca-chat-mode)
        (save-excursion
          (goto-char (eca-chat--content-insertion-point))
          (eca-chat--insert "history\n"))
        (let ((prompt-start (eca-chat--prompt-area-start-point)))
          (setq-local eca-chat--syntax-propertize-function
                      (lambda (beg end)
                        (push (list beg end) calls)))
          (funcall syntax-propertize-function (point-min) prompt-start)
          (expect (nreverse calls)
                  :to-equal (list (list (point-min) prompt-start)))))))

  (it "clips chat fontification before the prompt area when disabled"
    (with-temp-buffer
      (let ((eca-chat-fontify-prompt nil)
            (eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            calls)
        (eca-chat-mode)
        (save-excursion
          (goto-char (eca-chat--content-insertion-point))
          (eca-chat--insert "history\n"))
        (let ((prompt-start (eca-chat--prompt-area-start-point)))
          (cl-letf (((symbol-function 'font-lock-default-fontify-region)
                     (lambda (beg end loudly)
                       (push (list beg end loudly) calls))))
            (eca-chat--fontify-region (point-min) (point-max))
            (expect (nreverse calls)
                    :to-equal (list (list (point-min) prompt-start nil)))))))))

(defun eca-chat-test--logo-roles (line)
  "Return LINE of the welcome logo with each cell replaced by its role.
Cubes cells become c, prompt cells p and blank cells a space."
  (mapconcat (lambda (i)
               (pcase (get-text-property i 'face line)
                 ('eca-chat-welcome-logo-face "c")
                 ('eca-chat-welcome-logo-prompt-face "p")
                 (_ " ")))
             (number-sequence 0 (1- (length line)))
             ""))

(defun eca-chat-test--logo-lines ()
  "Return the braille lines of the welcome logo, with their faces."
  (mapcar #'eca-chat--welcome-logo-line
          (number-sequence 0 (1- (length eca-chat--welcome-logo-rows)))))

(defun eca-chat-test--logo-display (ov)
  "Return the display spec of the logo line shown by OV."
  (get-text-property 0 'display (overlay-get ov 'before-string)))

(defun eca-chat-test--svg-data (display)
  "Return the SVG source of the image in logo DISPLAY spec."
  (plist-get (cdr (if (eq (car-safe display) 'image) display (cadr display)))
             :data))

(defmacro eca-chat-test--with-welcome-chat (logo &rest body)
  "Run BODY in a new chat showing the welcome, with LOGO or not."
  (declare (indent 1) (debug (form body)))
  `(with-temp-buffer
     (let ((eca--chat-init-session
            (make-eca--session :chat-welcome-message "# Welcome to ECA!"))
           (eca-chat-welcome-logo ,logo))
       (eca-chat-mode)
       ,@body)))

(defmacro eca-chat-test--with-graphic-display (colors &rest body)
  "Run BODY as on a graphic display of SVG images with 18px lines.
COLORS is a list of the cubes and prompt colors of the logo."
  (declare (indent 1) (debug (form body)))
  `(let ((colors ,colors))
     (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) t))
               ((symbol-function 'image-type-available-p) (lambda (&rest _) t))
               ;; Builds without librsvg reject SVG images, as on CI.
               ((symbol-function 'create-image)
                (lambda (data type _data-p &rest props)
                  `(image :type ,type :data ,data ,@props)))
               ((symbol-function 'default-font-height) (lambda (&rest _) 18))
               ((symbol-function 'face-foreground)
                (lambda (face &rest _)
                  (if (eq face 'eca-chat-welcome-logo-face)
                      (car colors)
                    (cadr colors)))))
       ,@body)))

(describe "eca-chat welcome logo"
  (it "draws the logo in braille as eca-cli, for displays without images"
    (expect (mapcar #'substring-no-properties (eca-chat-test--logo-lines))
            :to-equal '("⠀⠀⠀⠀⠀⢀⣠⣴⠟⠻⣦⣄⡀⠀⠀⠀⠀⠀"
                        "⠀⠀⠀⠀⠀⣿⠿⣦⣄⣠⣴⠿⣿⠀⠀⠀⠀⠀"
                        "⠀⠀⠀⠀⣀⣿⠀⠀⠉⠉⠀⠀⣿⣀⠀⠀⠀⠀"
                        "⠀⠀⠀⣿⠋⠀⠀⠛⠶⣦⡄⠀⠀⠙⣿⠀⠀⠀"
                        "⣀⣤⠾⠻⢶⣄⡀⠶⠛⠋⠁⢀⣠⡶⠟⠷⣤⣀"
                        "⣿⠷⣦⣠⣴⠿⣿⠀⠀⠀⠀⣿⠿⣦⣄⣴⠾⣿"
                        "⣿⡀⠈⣿⠀⣀⣿⠀⠀⠀⠀⣿⣀⠀⣿⠁⢀⣿"
                        "⠈⠛⠷⡿⠞⠋⠙⠳⣦⣴⠞⠋⠙⠳⢿⠾⠛⠁")))

  (it "paints the braille cubes and prompt with their own faces"
    (expect (mapcar #'eca-chat-test--logo-roles (eca-chat-test--logo-lines))
            :to-equal '("     cccccccc     "
                        "     cccccccc     "
                        "    cc  cc  cc    "
                        "   cc  pppp  cc   "
                        "cccccccppppccccccc"
                        "ccccccc    ccccccc"
                        "cccc cc    cc cccc"
                        "cccccccccccccccccc")))

  (it "shows the logo above the welcome message of a new chat"
    (eca-chat-test--with-welcome-chat t
      (let ((ovs (eca-chat--welcome-logo-overlays)))
        ;; A line each, after the empty first line.
        (expect (mapcar #'overlay-start ovs)
                :to-equal (number-sequence (+ (point-min) 1) (+ (point-min) 8)))
        (expect (mapcar (lambda (ov)
                          (eca-chat-test--logo-roles
                           (overlay-get ov 'before-string)))
                        ovs)
                :to-equal (mapcar #'eca-chat-test--logo-roles
                                  (eca-chat-test--logo-lines)))
        (expect (mapcar (lambda (ov) (overlay-get ov 'before-string)) ovs)
                :to-equal (eca-chat-test--logo-lines))
        ;; Lines as tall as the logo alone, so that slices join.
        (expect (mapcar (lambda (ov)
                          (get-text-property (overlay-start ov) 'line-height))
                        ovs)
                :to-equal (make-list 8 t))
        ;; Then a blank line before the message.
        (expect (buffer-substring-no-properties (point-min) (+ (point-min) 27))
                :to-equal (concat (make-string 10 ?\n) "# Welcome to ECA!")))))

  (it "keeps the logo out of the buffer text"
    (eca-chat-test--with-welcome-chat t
      (expect (string-match-p "[\u2800-\u28ff]" (buffer-string)) :to-be nil)))

  (it "draws the logo as an SVG image in the colors of its faces"
    (eca-chat-test--with-graphic-display '("#007a95" "#123456")
      (let ((data (plist-get (cdr (eca-chat--welcome-logo-svg 144)) :data)))
        (expect (length (split-string data "<polyline")) :to-equal 11)
        (expect (length (split-string data "<polygon")) :to-equal 2)
        (expect data :to-match "width=\"159\"")
        (expect data :to-match "height=\"144\"")
        (expect data :to-match "stroke=\"#007a95\"")
        (expect data :to-match "fill=\"#123456\""))))

  (it "cuts the image in slices a line tall on graphic displays"
    (eca-chat-test--with-graphic-display '("#007a95" "#123456")
      (let* ((strings (eca-chat--welcome-logo-strings))
             (displays (mapcar (lambda (s) (get-text-property 0 'display s))
                               strings))
             (image (cadr (car displays)))
             ;; Out of `expect': on Emacs 29, `:type' evaluates to
             ;; `buttercup--thunk' in the closures it wraps args in.
             (type (plist-get (cdr image) :type)))
        (expect (length strings) :to-equal 8)
        (expect (mapcar #'car displays)
                :to-equal (mapcar (lambda (row) `(slice 0 ,(* 18 row) 159 18))
                                  (number-sequence 0 7)))
        (expect type :to-be 'svg)
        ;; All slices of the same image.
        (expect (seq-every-p (lambda (d) (eq (cadr d) image)) displays)
                :to-be-truthy))))

  (it "shows the image whole when lines are spaced"
    ;; Line spacing would split slices apart.
    (eca-chat-test--with-graphic-display '("#007a95" "#123456")
      (let* ((line-spacing 0.2)
             (strings (eca-chat--welcome-logo-strings))
             (display (get-text-property 0 'display (car strings))))
        (expect (length strings) :to-equal 1)
        (expect (car display) :to-be 'image))))

  (it "redraws the logo image in the colors of a new theme"
    (eca-chat-test--with-graphic-display '("#007a95" "#123456")
      (with-temp-buffer
        (setq major-mode 'eca-chat-mode)
        (let ((eca-chat-welcome-logo t))
          (eca-chat--insert-welcome-logo))
        (setq colors '("#35b7d4" "#fafafa"))
        (eca-chat--refresh-welcome-logos)
        (let ((ovs (eca-chat--welcome-logo-overlays)))
          (expect (length ovs) :to-equal 8)
          (expect (eca-chat-test--svg-data
                   (eca-chat-test--logo-display (car ovs)))
                  :to-match "stroke=\"#35b7d4\"")))))

  (it "removes the logo along with the welcome message"
    (eca-chat-test--with-welcome-chat t
      (expect (eca-chat--welcome-logo-overlays) :not :to-be nil)
      (eca-chat--clear)
      (expect (eca-chat--welcome-logo-overlays) :to-be nil)))

  (it "shows no logo when `eca-chat-welcome-logo' is nil"
    (eca-chat-test--with-welcome-chat nil
      (expect (eca-chat--welcome-logo-overlays) :to-be nil)
      (expect (buffer-substring-no-properties (point-min) (+ (point-min) 18))
              :to-equal "\n# Welcome to ECA!")))

  (it "shows no logo in chats opened without the welcome message"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            (eca-chat-welcome-logo t))
        (eca-chat-mode)
        (expect (eca-chat--welcome-logo-overlays) :to-be nil)))))

(describe "eca-chat--render-content"
  (describe "progress finished"
    (it "clears progress text and spinner when chat-loading is nil"
      ;; Regression: a `progress' / `finished' notification that arrives
      ;; while `eca-chat--chat-loading' is nil (e.g. after the 10s
      ;; stopping safety-timer reset the flag, or for server-driven
      ;; progress not initiated by `eca-chat--send-prompt') must still
      ;; clear the visible spinner and progress text.  Previously the
      ;; wildcard `pcase' arm silently dropped the event.
      (let ((buf (generate-new-buffer " *test-chat-progress*"))
            (session (make-eca--session)))
        (unwind-protect
            (with-current-buffer buf
              (setq-local eca-chat--progress-text "thinking...")
              (setq-local eca-chat--chat-loading nil)
              (setq-local eca-chat--spinner-timer
                          (run-with-timer 100 100 #'ignore))
              (spy-on 'eca-chat--refresh-progress)
              (spy-on 'eca-chat--tool-call-elapsed-stop-all)
              (eca-chat--render-content
               session buf "system"
               (list :type "progress" :state "finished")
               nil)
              (expect eca-chat--progress-text :to-equal "")
              (expect eca-chat--spinner-timer :to-be nil)
              (expect 'eca-chat--refresh-progress :to-have-been-called)
              (expect 'eca-chat--tool-call-elapsed-stop-all
                      :to-have-been-called))
          (when (timerp eca-chat--spinner-timer)
            (cancel-timer eca-chat--spinner-timer))
          (kill-buffer buf))))

    (it "uses stable fontification for normal completion"
      (let ((buf (eca-chat-test--make-prompt-buffer ""))
            (session (make-eca--session)))
        (unwind-protect
            (with-current-buffer buf
              (setq-local eca-chat--progress-text "thinking...")
              (setq-local eca-chat--chat-loading t)
              (setq-local eca-chat--last-user-message-pos (point-min))
              (spy-on 'eca-chat--font-lock-ensure)
              (spy-on 'eca-chat--align-tables)
              (spy-on 'eca-chat--beautify-tables)
              (spy-on 'eca-chat--refresh-progress)
              (spy-on 'eca-chat--set-chat-loading)
              (spy-on 'eca-chat--send-steered-prompt)
              (spy-on 'eca-chat--send-queued-prompt)
              (eca-chat--render-content
               session buf "system"
               (list :type "progress" :state "finished")
               nil)
              (expect 'eca-chat--font-lock-ensure
                      :to-have-been-called-with (point-min) (point-max))
              (expect 'eca-chat--align-tables :to-have-been-called)
              (expect 'eca-chat--beautify-tables :to-have-been-called))
          (kill-buffer buf))))

    (it "does not error when the prompt area overlay is missing"
      ;; Regression for #283: a `chat/statusChanged' idle notification
      ;; synthesizes a `progress' / `finished' event; when the buffer
      ;; lost its prompt-block overlays, `eca-chat--add-text-content',
      ;; `eca-chat--align-tables', `eca-chat--beautify-tables' and
      ;; `eca-chat--refresh-progress' all crashed on a nil position or
      ;; overlay.  They run unspied here on a bare buffer.
      (let ((buf (generate-new-buffer " *test-chat-progress*"))
            (session (make-eca--session)))
        (unwind-protect
            (with-current-buffer buf
              (insert "content")
              (setq-local eca-chat--progress-text "thinking...")
              (setq-local eca-chat--chat-loading t)
              (spy-on 'eca-chat--font-lock-ensure)
              (spy-on 'eca-chat--set-chat-loading)
              (spy-on 'eca-chat--send-steered-prompt)
              (spy-on 'eca-chat--send-queued-prompt)
              ;; Built outside `expect', see eca-chat--raw-prompt-contexts
              ;; test above.
              (let ((content (list :type "progress" :state "finished")))
                (expect
                 (eca-chat--render-content session buf "system" content nil)
                 :not :to-throw))
              (expect (buffer-string) :to-equal "content"))
          (kill-buffer buf))))))

(describe "eca-chat-content-received"
  ;; Regression: streaming content into the chat must not move the user's
  ;; cursor.  The render runs from the async process filter, so without a
  ;; `save-excursion' guard a block/label rewrite above the prompt would drag
  ;; point up (the "cursor bounces to the middle while thinking" bug).
  (it "keeps point where the user left it while streaming"
    (let ((buf (eca-chat-test--make-prompt-buffer "hi"))
          (session (make-eca--session)))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--last-user-message-pos nil)
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'eca--session-workspace-folders :and-return-value nil)
            (spy-on 'eca-chat--protect-non-prompt)
            (spy-on 'eca-chat--maybe-notify-status-changed)
            ;; Simulate a streamed render that moves point up into the
            ;; history, like a mid-stream block/label rewrite does.
            (spy-on 'eca-chat--render-content :and-call-fake
                    (lambda (&rest _) (goto-char (point-min))))
            (goto-char (point-max))
            (let ((before (point)))
              (eca-chat-content-received
               session (list :chatId "chat-1" :role "assistant"
                             :content (list :type "text" :text "x")))
              (expect (point) :to-equal before)))
        (kill-buffer buf))))

  (it "runs eca-chat-tool-call-functions after rendering live content"
    (let ((buf (eca-chat-test--make-prompt-buffer "hi"))
          (session (make-eca--session))
          (content (list :type "toolCalled" :id "tool-1" :name "edit_file"
                         :details (list :type "fileChange" :path "/tmp/a.el")))
          (calls nil))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--last-user-message-pos nil)
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'eca--session-workspace-folders :and-return-value nil)
            (spy-on 'eca-chat--protect-non-prompt)
            (spy-on 'eca-chat--render-content)
            (let ((eca-chat-tool-call-functions
                   (list (lambda (s c) (push (list s c (current-buffer)) calls)))))
              (eca-chat-content-received
               session (list :chatId "chat-1" :role "assistant" :content content))
              (expect (spy-calls-count 'eca-chat--render-content) :to-equal 1)
              (expect calls :to-equal (list (list session content buf)))))
        (kill-buffer buf))))

  (it "reverts changed file buffers before running eca-chat-tool-call-functions"
    ;; Subscribers like a magit refresh must observe already refreshed
    ;; file buffers, so the revert runs first.
    (let ((buf (eca-chat-test--make-prompt-buffer "hi"))
          (session (make-eca--session))
          (content (list :type "toolCalled" :id "tool-1" :name "edit_file"
                         :details (list :type "fileChange" :path "/tmp/a.el")))
          (reverts-seen-by-hook nil))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--last-user-message-pos nil)
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'eca--session-workspace-folders :and-return-value nil)
            (spy-on 'eca-chat--protect-non-prompt)
            (spy-on 'eca-chat--render-content)
            (spy-on 'eca-chat--maybe-revert-changed-file)
            (let ((eca-chat-tool-call-functions
                   (list (lambda (_s _c)
                           (setq reverts-seen-by-hook
                                 (spy-calls-count 'eca-chat--maybe-revert-changed-file))))))
              (eca-chat-content-received
               session (list :chatId "chat-1" :role "assistant" :content content))
              (expect 'eca-chat--maybe-revert-changed-file
                      :to-have-been-called-with content)
              (expect reverts-seen-by-hook :to-equal 1)))
        (kill-buffer buf)))))

(defun eca-chat-test--call-with-visited-file (content fn)
  "Call FN with a buffer visiting a temp file holding CONTENT and its path.
Lock files are disabled so edits made to the buffer or to the file
behind its back never prompt.  The buffer and the file are removed
afterwards, discarding any unsaved change."
  (let* ((create-lockfiles nil)
         (inhibit-message t)
         (path (make-temp-file "eca-chat-test" nil nil content))
         (buf (find-file-noselect path)))
    (unwind-protect
        (funcall fn buf path)
      (with-current-buffer buf
        (set-buffer-modified-p nil))
      (kill-buffer buf)
      (delete-file path))))

(defun eca-chat-test--change-file-on-disk (buf path content)
  "Write CONTENT to PATH behind BUF's back.
BUF's recorded modtime is then made stale explicitly, so the change is
detected even on filesystems with a coarse modtime resolution."
  (with-temp-file path (insert content))
  (with-current-buffer buf
    (set-visited-file-modtime '(1 0))))

(defun eca-chat-test--file-change (path &optional type)
  "Return a TYPE (default toolCalled) tool call content changing PATH."
  (list :type (or type "toolCalled") :id "tool-1" :name "edit_file"
        :details (list :type "fileChange" :path path :diff "")))

(describe "eca-chat--maybe-revert-changed-file"
  (it "reverts an unmodified buffer whose file changed on disk"
    (eca-chat-test--call-with-visited-file
     "old"
     (lambda (buf path)
       (eca-chat-test--change-file-on-disk buf path "new")
       (let ((eca-chat-auto-revert-changed-files t))
         (eca-chat--maybe-revert-changed-file (eca-chat-test--file-change path)))
       (with-current-buffer buf
         (expect (buffer-string) :to-equal "new")
         (expect (buffer-modified-p) :to-be nil)
         (expect (verify-visited-file-modtime buf) :to-be t)))))

  (it "reverts the way auto-revert-mode does, in the visiting buffer"
    (eca-chat-test--call-with-visited-file
     "old"
     (lambda (buf path)
       (eca-chat-test--change-file-on-disk buf path "new")
       (let ((reverted-in nil)
             (eca-chat-auto-revert-changed-files t))
         (spy-on 'revert-buffer :and-call-fake
                 (lambda (&rest _) (setq reverted-in (current-buffer))))
         (with-temp-buffer
           (eca-chat--maybe-revert-changed-file (eca-chat-test--file-change path)))
         (expect 'revert-buffer :to-have-been-called-with
                 'ignore-auto 'dont-ask 'preserve-modes)
         (expect reverted-in :to-be buf)))))

  (it "never reverts a buffer with unsaved changes"
    (eca-chat-test--call-with-visited-file
     "old"
     (lambda (buf path)
       (with-current-buffer buf
         (goto-char (point-max))
         (insert " edited"))
       (eca-chat-test--change-file-on-disk buf path "new")
       (let ((eca-chat-auto-revert-changed-files t))
         (eca-chat--maybe-revert-changed-file (eca-chat-test--file-change path)))
       (with-current-buffer buf
         (expect (buffer-string) :to-equal "old edited")
         (expect (buffer-modified-p) :to-be t)))))

  (it "leaves the buffer alone when the file did not change on disk"
    ;; preview_file_change reports a fileChange without writing anything,
    ;; and a failed edit_file may not have touched the file either.
    (eca-chat-test--call-with-visited-file
     "old"
     (lambda (_buf path)
       (spy-on 'revert-buffer)
       (let ((eca-chat-auto-revert-changed-files t))
         (eca-chat--maybe-revert-changed-file (eca-chat-test--file-change path)))
       (expect 'revert-buffer :not :to-have-been-called))))

  (it "does nothing when no buffer visits the changed file"
    (spy-on 'revert-buffer)
    (let ((eca-chat-auto-revert-changed-files t))
      (eca-chat--maybe-revert-changed-file
       (eca-chat-test--file-change "/nonexistent/eca-chat-test.el")))
    (expect 'revert-buffer :not :to-have-been-called))

  (it "only acts on finished fileChange tool calls"
    (eca-chat-test--call-with-visited-file
     "old"
     (lambda (buf path)
       (eca-chat-test--change-file-on-disk buf path "new")
       (spy-on 'revert-buffer)
       (let ((eca-chat-auto-revert-changed-files t))
         (dolist (type '("toolCallPrepare" "toolCallRun" "toolCallRunning" "toolCallRejected"))
           (eca-chat--maybe-revert-changed-file (eca-chat-test--file-change path type)))
         (eca-chat--maybe-revert-changed-file
          (list :type "toolCalled" :id "tool-2" :name "shell_command"
                :details (list :type "shellCommand" :path path)))
         (eca-chat--maybe-revert-changed-file
          (list :type "toolCalled" :id "tool-3" :name "read_file")))
       (expect 'revert-buffer :not :to-have-been-called))))

  (it "is disabled by eca-chat-auto-revert-changed-files nil"
    (eca-chat-test--call-with-visited-file
     "old"
     (lambda (buf path)
       (eca-chat-test--change-file-on-disk buf path "new")
       (spy-on 'revert-buffer)
       (let ((eca-chat-auto-revert-changed-files nil))
         (eca-chat--maybe-revert-changed-file (eca-chat-test--file-change path)))
       (expect 'revert-buffer :not :to-have-been-called)
       (expect (with-current-buffer buf (buffer-string)) :to-equal "old"))))

  (it "translates the server path to the local one before looking up the buffer"
    (eca-chat-test--call-with-visited-file
     "old"
     (lambda (buf path)
       (eca-chat-test--change-file-on-disk buf path "new")
       (spy-on 'eca--path-remote-to-local :and-return-value path)
       (let ((eca-chat-auto-revert-changed-files t))
         (eca-chat--maybe-revert-changed-file
          (eca-chat-test--file-change "/workspace/project/file.el")))
       (expect 'eca--path-remote-to-local
               :to-have-been-called-with "/workspace/project/file.el")
       (expect (with-current-buffer buf (buffer-string)) :to-equal "new"))))

  (it "demotes errors so chat rendering is never broken"
    (eca-chat-test--call-with-visited-file
     "old"
     (lambda (buf path)
       (eca-chat-test--change-file-on-disk buf path "new")
       (spy-on 'revert-buffer :and-throw-error 'error)
       (let ((debug-on-error nil)
             (inhibit-message t)
             (eca-chat-auto-revert-changed-files t))
         (expect (eca-chat--maybe-revert-changed-file (eca-chat-test--file-change path))
                 :not :to-throw))
       (expect (with-current-buffer buf (buffer-string)) :to-equal "old")))))

(describe "eca-chat stream coalescing"
  (it "immediate mode renders two assistant chunks immediately"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant-text session buf "hello ")
            (eca-chat-test--render-assistant-text session buf "world")
            (expect (eca-chat-test--history-text buf)
                    :to-match (regexp-quote "hello world")))
        (kill-buffer buf))))

  (it "buffered mode hides assistant chunks before flush"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant-text session buf "hidden ")
            (eca-chat-test--render-assistant-text session buf "chunks")
            (let ((history (eca-chat-test--history-text buf)))
              (expect history :not :to-match (regexp-quote "hidden"))
              (expect history :not :to-match (regexp-quote "chunks"))))
        (when (buffer-live-p buf)
          (when (fboundp 'eca-chat--stream-flush)
            (ignore-errors (eca-chat-test--stream-flush buf)))
          (kill-buffer buf)))))

  (it "buffered mode flushes chunks in order"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant-text session buf "first ")
            (eca-chat-test--render-assistant-text session buf "second")
            (eca-chat-test--stream-flush buf)
            (expect (eca-chat-test--history-text buf)
                    :to-match (regexp-quote "first second"))
            (expect (eca-chat-test--history-index buf "first ")
                    :to-be-less-than
                    (eca-chat-test--history-index buf "second")))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))

  (it "flushes pending text before non-text content"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60)
          (eca-chat-expand-pending-approval-tools t))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant-text session buf "before tool")
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCallRun" "tool-1" t)
             nil)
            (let* ((text-index (eca-chat-test--history-index buf "before tool"))
                   (tool-index (or (eca-chat-test--history-index buf "testTool")
                                   (eca-chat-test--history-index buf "Accept"))))
              (expect text-index :not :to-be nil)
              (expect tool-index :not :to-be nil)
              (expect text-index :to-be-less-than tool-index)))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))

  (it "flushes pending text before progress finished finalization"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60)
          events)
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (setq-local eca-chat--progress-text "thinking...")
            (setq-local eca-chat--chat-loading t)
            (setq-local eca-chat--last-user-message-pos (point-min))
            (spy-on 'eca-chat--align-tables)
            (spy-on 'eca-chat--beautify-tables)
            (spy-on 'eca-chat--refresh-progress)
            (spy-on 'eca-chat--set-chat-loading)
            (spy-on 'eca-chat--send-steered-prompt)
            (spy-on 'eca-chat--send-queued-prompt)
            (cl-letf (((symbol-function 'eca-chat--stream-flush)
                       (lambda (&rest _)
                         (push 'flush events)))
                      ((symbol-function 'eca-chat--font-lock-ensure)
                       (lambda (&rest _)
                         (push 'finalize events))))
              (eca-chat-test--render-assistant-text session buf "finish text")
              (eca-chat--render-content
               session buf "system" (list :type "progress" :state "finished") nil))
            (setq events (nreverse events))
            (expect (cl-position 'flush events) :not :to-be nil)
            (expect (cl-position 'finalize events) :not :to-be nil)
            (expect (cl-position 'flush events)
                    :to-be-less-than (cl-position 'finalize events)))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))

  (it "clear cancels pending stream state before a later callback"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60)
          captured-callback
          captured-args)
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (cl-letf (((symbol-function 'run-with-timer)
                       (lambda (_secs _repeat function &rest args)
                         (setq captured-callback function
                               captured-args args)
                         (let ((timer (timer-create)))
                           (timer-set-function timer #'ignore)
                           timer))))
              (eca-chat-test--render-assistant-text session buf "stale clear"))
            (expect captured-callback :not :to-be nil)
            (eca-chat--clear)
            (expect (eca-chat-test--history-text buf)
                    :not :to-match (regexp-quote "stale clear"))
            (expect (apply captured-callback captured-args) :not :to-throw)
            (expect (eca-chat-test--history-text buf)
                    :not :to-match (regexp-quote "stale clear"))
            (expect (eca-chat-test--prompt-text buf) :to-equal ""))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))

  (it "stop prompt flushes before server notification"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60)
          notify-session
          notify-args
          notify-history)
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (setq-local eca-chat--id "chat-1")
            (setq-local eca-chat--chat-loading t)
            (spy-on 'eca-chat--set-chat-loading)
            (spy-on 'eca-api-notify :and-call-fake
                    (lambda (session &rest args)
                      (setq notify-session session
                            notify-args args
                            notify-history (eca-chat-test--history-text buf))))
            (eca-chat-test--render-assistant-text session buf "before stop")
            (eca-chat--stop-prompt session)
            (expect notify-session :to-be session)
            (expect notify-args
                    :to-equal
                    (list :method "chat/promptStop"
                          :params (list :chatId "chat-1")))
            (expect notify-history
                    :to-match (regexp-quote "before stop")))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))

  (it "defers a flush whose timer runs during redisplay (#335)"
    ;; emojify calls `sit-for' from `jit-lock-functions', which runs the
    ;; due timers while redisplay is in progress.
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant-text session buf "deferred text")
            (let ((retries (eca-chat-test--capture-timers
                            (lambda ()
                              (let ((inhibit-redisplay t))
                                (eca-chat--stream-flush-callback buf))))))
              (expect (eca-chat-test--history-text buf)
                      :not :to-match (regexp-quote "deferred text"))
              (expect eca-chat--stream-pending-chunks
                      :to-equal '("deferred text"))
              (expect (length retries) :to-equal 1)
              (expect (nth 0 (car retries))
                      :to-equal eca-chat--stream-deferred-flush-delay)
              ;; Tracked, so clearing or flushing the chat cancels it.
              (expect eca-chat--stream-flush-timer
                      :to-be (nth 3 (car retries)))
              ;; The retry runs from the command loop: the text renders.
              (eca-chat-test--run-timer (car retries))
              (expect (eca-chat-test--history-text buf)
                      :to-match (regexp-quote "deferred text"))
              (expect eca-chat--stream-pending-chunks :to-be nil)
              (expect eca-chat--stream-flush-timer :to-be nil)))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))

  (it "defers a flush whose timer runs while text is changed silently"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant-text session buf "silent text")
            (let ((retries (eca-chat-test--capture-timers
                            (lambda ()
                              (with-silent-modifications
                                (eca-chat--stream-flush-callback buf))))))
              (expect (eca-chat-test--history-text buf)
                      :not :to-match (regexp-quote "silent text"))
              (expect (length retries) :to-equal 1)
              (eca-chat-test--run-timer (car retries))
              (expect (eca-chat-test--history-text buf)
                      :to-match (regexp-quote "silent text"))))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))

  (it "schedules no retry when a deferred run has nothing to flush"
    (let ((buf (eca-chat-test--make-render-buffer))
          (eca-chat-stream-flush-interval 60))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (expect (eca-chat-test--capture-timers
                     (lambda ()
                       (let ((inhibit-redisplay t))
                         (eca-chat--stream-flush-callback buf))))
                    :to-be nil)
            (expect eca-chat--stream-flush-timer :to-be nil))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))

  (it "keeps the first flush timer while a steady stream continues"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (spy-on 'eca-chat--schedule-fontify)
            (let ((timers (eca-chat-test--capture-timers
                           (lambda ()
                             (dolist (text '("one " "two " "three"))
                               (eca-chat-test--render-assistant-text
                                session buf text))))))
              ;; Re-arming the timer on each chunk would postpone the
              ;; flush as long as chunks come closer than the interval.
              (expect (length timers) :to-equal 1)
              (expect eca-chat--stream-flush-timer :to-be (nth 3 (car timers)))
              (eca-chat-test--run-timer (car timers))
              (expect (eca-chat-test--history-text buf)
                      :to-match (regexp-quote "one two three"))
              (expect eca-chat--stream-flush-timer :to-be nil)
              ;; Once flushed, the next chunk arms a new timer.
              (expect (length (eca-chat-test--capture-timers
                               (lambda ()
                                 (eca-chat-test--render-assistant-text
                                  session buf " four"))))
                      :to-equal 1)))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (eca-chat--stream-cancel))
          (kill-buffer buf))))))

(describe "Chat progress time"
  (it "ticks in its own buffer and resets only when the status changes"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (now 100))
      (unwind-protect
          (with-current-buffer buf
            (cl-letf (((symbol-function 'current-time) (lambda () (seconds-to-time now))))
              (cl-flet ((status (text)
                          (eca-chat--render-content session buf "system"
                                                    (list :type "progress" :state "running" :text text) nil))
                        (label ()
                          (overlay-get (eca-chat--prompt-progress-field-ov) 'before-string)))
                (let ((tick (car (eca-chat-test--capture-timers (lambda () (status "Generating"))))))
                  (setq now 110)
                  (status "Generating")
                  (goto-char (point-max))
                  (buffer-enable-undo)
                  (insert "draft")
                  (undo-boundary)
                  (setq now 123)
                  (with-temp-buffer (eca-chat-test--run-timer tick))
                  (expect (label) :to-match "Generating[.] +23s")
                  (undo-only 1)
                  (expect (eca-chat-test--prompt-text buf) :to-equal "")
                  (status "Calling tool")
                  (expect (label) :to-match "Calling tool[.] +0s")
                  (eca-chat--render-content session buf "system" '(:type "progress" :state "finished") nil)
                  (expect (label) :to-be nil)))))
        (with-current-buffer buf (eca-chat--spinner-stop))
        (kill-buffer buf)))))

(describe "eca-chat periodic timers during redisplay (#335)"
  (it "skips the spinner ticks run during redisplay"
    (with-temp-buffer
      (let* ((calls 0)
             (tick (car (eca-chat-test--capture-timers
                         (lambda ()
                           (eca-chat--spinner-start
                            (lambda () (cl-incf calls))))))))
        (unwind-protect
            (progn
              (let ((inhibit-redisplay t))
                (eca-chat-test--run-timer tick))
              (expect calls :to-equal 0)
              (expect eca-chat--spinner-string :to-equal "")
              (eca-chat-test--run-timer tick)
              (expect calls :to-equal 1)
              (expect eca-chat--spinner-string :to-equal "."))
          (eca-chat--spinner-stop)))))

  (it "skips the tool call elapsed time ticks run during redisplay"
    (let ((buf (eca-chat-test--make-render-buffer)))
      (unwind-protect
          (with-current-buffer buf
            (spy-on 'eca-chat--tool-call-elapsed-tick)
            (let ((tick (car (eca-chat-test--capture-timers
                              (lambda ()
                                (eca-chat--tool-call-elapsed-start "tool-1"))))))
              (let ((inhibit-redisplay t))
                (eca-chat-test--run-timer tick))
              (expect 'eca-chat--tool-call-elapsed-tick
                      :not :to-have-been-called)
              (eca-chat-test--run-timer tick)
              (expect 'eca-chat--tool-call-elapsed-tick
                      :to-have-been-called-times 1)))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (eca-chat--tool-call-elapsed-stop-all))
          (kill-buffer buf))))))

(describe "eca-chat--maybe-run-tool-call-functions"
  (it "runs subscribers with the session and content for lifecycle events"
    (let* ((session (make-eca--session))
           (calls nil)
           (eca-chat-tool-call-functions
            (list (lambda (s c) (push (list s c) calls)))))
      (dolist (type '("toolCallRun" "toolCallRunning" "toolCalled" "toolCallRejected"))
        (let ((content (list :type type :id "tool-1" :name "testTool")))
          (eca-chat--maybe-run-tool-call-functions session content)
          (expect (car calls) :to-equal (list session content))))
      (expect (length calls) :to-equal 4)))

  (it "ignores content that is not a tool call event"
    (let* ((session (make-eca--session))
           (count 0)
           (eca-chat-tool-call-functions
            (list (lambda (_s _c) (cl-incf count)))))
      (dolist (type '("text" "reasoning" "toolCallPrepare" "progress" "usage" "metadata"))
        (eca-chat--maybe-run-tool-call-functions session (list :type type)))
      (expect count :to-equal 0)))

  (it "demotes errors raised by subscribers"
    (let* ((session (make-eca--session))
           (debug-on-error nil)
           (inhibit-message t)
           (eca-chat-tool-call-functions
            (list (lambda (_s _c) (error "Boom")))))
      (expect (eca-chat--maybe-run-tool-call-functions
               session '(:type "toolCalled" :id "tool-1"))
              :not :to-throw))))

(describe "eca-chat--transient-segment-loading"
  (it "shows the stop button while a question is pending even when idle"
    ;; A pending question keeps the turn active server-side, so the stop
    ;; affordance must stay available even though `eca-chat--chat-loading'
    ;; is nil (the chat reports idle while awaiting the answer).
    (with-temp-buffer
      (setq-local eca-chat--chat-loading nil)
      (setq-local eca-chat--pending-questions
                  (list (list :session (make-eca--session) :request 1)))
      (let ((seg (eca-chat--transient-segment-loading)))
        (expect seg :to-be-truthy)
        (expect (string-match-p "stop" seg) :to-be-truthy))))

  (it "returns nil when idle and no question is pending"
    (with-temp-buffer
      (setq-local eca-chat--chat-loading nil)
      (setq-local eca-chat--pending-questions nil)
      (expect (eca-chat--transient-segment-loading) :to-be nil))))

(describe "eca-chat--stop-prompt"
  (it "cancels every pending question and notifies the server when idle"
    ;; Regression: stopping must work while a question is pending even if
    ;; `eca-chat--chat-loading' is nil, since the question blocks the turn.
    (with-temp-buffer
      (let ((session (make-eca--session))
            (q1 (list :session (make-eca--session) :request 1))
            (q2 (list :session (make-eca--session) :request 2)))
        (setq-local eca-chat--id "chat-1")
        (setq-local eca-chat--chat-loading nil)
        (setq-local eca-chat--pending-questions (list q1 q2))
        (spy-on 'eca-chat--cancel-question)
        (spy-on 'eca-api-notify)
        (spy-on 'eca-chat--set-chat-loading)
        (eca-chat--stop-prompt session)
        (expect 'eca-chat--cancel-question :to-have-been-called-with q1)
        (expect 'eca-chat--cancel-question :to-have-been-called-with q2)
        (expect 'eca-api-notify :to-have-been-called-with
                session
                :method "chat/promptStop"
                :params (list :chatId "chat-1"))
        (expect 'eca-chat--set-chat-loading :to-have-been-called-with
                session 'stopping)))))

(describe "eca-chat--dismiss-pending-question-for-tool-call"
  ;; When another client answers/cancels the same `ask_user' question first,
  ;; the server resolves the tool call and we receive a `toolCalled' /
  ;; `toolCallRejected' for that id. This client must then drop its now-stale
  ;; pending-question state so the prompt leaves answer mode.
  (it "clears the pending question when the tool-call id matches"
    (with-temp-buffer
      (setq-local eca-chat--pending-questions
                  (list (list :session (make-eca--session) :request 1
                              :tool-call-id "tc-1" :allow-freeform t)))
      (spy-on 'eca-chat--set-question-prompt-prefix)
      (spy-on 'eca-chat--refresh-transient-area)
      (eca-chat--dismiss-pending-question-for-tool-call "tc-1")
      (expect eca-chat--pending-questions :to-be nil)
      (expect 'eca-chat--set-question-prompt-prefix
              :to-have-been-called-with nil)
      (expect 'eca-chat--refresh-transient-area :to-have-been-called)))

  (it "leaves the pending question intact when the id does not match"
    (with-temp-buffer
      (let ((pending (list (list :session (make-eca--session) :request 1
                                 :tool-call-id "tc-1" :allow-freeform t))))
        (setq-local eca-chat--pending-questions pending)
        (spy-on 'eca-chat--set-question-prompt-prefix)
        (spy-on 'eca-chat--refresh-transient-area)
        (eca-chat--dismiss-pending-question-for-tool-call "tc-2")
        (expect eca-chat--pending-questions :to-equal pending)
        (expect 'eca-chat--set-question-prompt-prefix
                :not :to-have-been-called))))

  (it "keeps the other pending questions and answer mode"
    (with-temp-buffer
      (let ((q1 (list :session (make-eca--session) :request 1
                      :tool-call-id "tc-1" :allow-freeform t))
            (q2 (list :session (make-eca--session) :request 2
                      :tool-call-id "tc-2" :allow-freeform t)))
        (setq-local eca-chat--pending-questions (list q1 q2))
        (spy-on 'eca-chat--set-question-prompt-prefix)
        (spy-on 'eca-chat--refresh-transient-area)
        (eca-chat--dismiss-pending-question-for-tool-call "tc-1")
        (expect eca-chat--pending-questions :to-equal (list q2))
        (expect 'eca-chat--set-question-prompt-prefix
                :to-have-been-called-with t))))

  (it "does nothing when there is no pending question"
    (with-temp-buffer
      (setq-local eca-chat--pending-questions nil)
      (spy-on 'eca-chat--refresh-transient-area)
      (eca-chat--dismiss-pending-question-for-tool-call "tc-1")
      (expect eca-chat--pending-questions :to-be nil)
      (expect 'eca-chat--refresh-transient-area :not :to-have-been-called))))

(defun eca-chat-test--add-tool-calls (session &rest ids)
  "Render running tool call blocks for IDS in the current buffer of SESSION."
  (dolist (id ids)
    (eca-chat--render-content
     session (current-buffer) "assistant"
     (eca-chat-test--tool-call-content "toolCallRun" id) nil)))

(defun eca-chat-test--ask (session tool-call-id request-id labels &optional freeform)
  "Ask question REQUEST-ID of TOOL-CALL-ID for SESSION like the server.
LABELS are the option labels; FREEFORM allows typed answers.  Without
TOOL-CALL-ID the question renders as a standalone block."
  (eca-chat-handle-ask-question
   session
   (list :id request-id :method "chat/askQuestion")
   (list :chatId "chat-1"
         :question (format "Question %s?" request-id)
         :toolCallId tool-call-id
         :allowFreeform freeform
         :options (vconcat (mapcar (lambda (label) (list :label label))
                                   labels)))))

(defun eca-chat-test--press (question label)
  "Move point onto button LABEL of QUESTION and press it like RET.
QUESTION is a pending question plist, or (:tool-call-id ID)."
  (let ((bounds (eca-chat--question-bounds question))
        (case-fold-search nil))
    (goto-char (car bounds))
    (search-forward label (cdr bounds))
    (goto-char (match-beginning 0))
    (funcall (get-text-property (point) 'eca-button-on-action))))

(defun eca-chat-test--responses ()
  "Return (REQUEST-ID RESPONSE) for each question response sent so far."
  (mapcar (lambda (args) (list (plist-get (nth 1 args) :id) (nth 2 args)))
          (spy-calls-all-args 'eca-api-send-request-response)))

(defconst eca-chat-test--markdown-question
  (concat "Pick a fix for `ask_user`.\n\n"
          "- **Client**: render Markdown.\n"
          "- **Prompt**: add breaks.")
  "A multi-line Markdown question, like long `ask_user' questions.")

(defun eca-chat-test--question-face-at (string)
  "Return the `font-lock-face' at the first occurrence of STRING."
  (save-excursion
    (goto-char (point-min))
    (search-forward string)
    (get-text-property (match-beginning 0) 'font-lock-face)))

(defun eca-chat-test--prefix-at (string prop)
  "Return the PROP prefix, without properties, at the line of STRING."
  (save-excursion
    (goto-char (point-min))
    (search-forward string)
    (when-let* ((prefix (get-text-property (line-beginning-position) prop)))
      (substring-no-properties prefix))))

(describe "ask_user question rendering"
  ;; Regression: the whole question was painted with the bold
  ;; `eca-chat-question-face', which hid its Markdown emphasis, and only
  ;; its first line had the prefix of the block, so the other lines and
  ;; the wrapped ones started at the left edge, out of the block.
  :var (buf session)
  (before-each
    (setq buf (eca-chat-test--make-render-buffer)
          session (make-eca--session))
    (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
    (spy-on 'eca-api-send-request-response)
    (spy-on 'eca-chat--notify-status-changed))

  (after-each
    (kill-buffer buf))

  (it "paints only the Q: marker with the question face"
    (let* ((label (eca-chat--question-label "Use **this**?\nOr that?" "> "))
           (body-start (length "Q:")))
      (expect (get-text-property 0 'font-lock-face label)
              :to-be 'eca-chat-question-face)
      (expect (text-property-any body-start (length label) 'font-lock-face
                                 'eca-chat-question-face label)
              :to-be nil)
      (expect (get-text-property (string-search "Or" label) 'line-prefix label)
              :to-equal "> ")
      (expect (get-text-property body-start 'wrap-prefix label)
              :to-equal "> ")))

  (it "keeps every line of the question in the bar of its tool call"
    (eca-chat--with-current-buffer buf
      (eca-chat-test--add-tool-calls session "tc-1")
      (eca-chat-handle-ask-question
       session (list :id 1 :method "chat/askQuestion")
       (list :chatId "chat-1" :question eca-chat-test--markdown-question
             :toolCallId "tc-1" :options (vector (list :label "A"))))
      (let ((bar-prefix (substring-no-properties
                         (eca-chat--expandable-label-next-line-prefix
                          nil 'eca-chat-question-face))))
        (expect bar-prefix :to-match eca-chat--expandable-bar-symbol)
        (expect (eca-chat-test--question-face-at "Q:")
                :to-be 'eca-chat-question-face)
        (dolist (line '("Pick a fix" "**Client**" "**Prompt**"))
          (expect (eca-chat-test--question-face-at line) :to-be nil)
          (expect (eca-chat-test--prefix-at line 'wrap-prefix)
                  :to-equal bar-prefix))
        (dolist (line '("**Client**" "**Prompt**"))
          (expect (eca-chat-test--prefix-at line 'line-prefix)
                  :to-equal bar-prefix)))))

  (it "leaves the standalone question text unpainted"
    (eca-chat--with-current-buffer buf
      (eca-chat-handle-ask-question
       session (list :id 1 :method "chat/askQuestion")
       (list :chatId "chat-1" :question eca-chat-test--markdown-question
             :options (vector (list :label "A"))))
      (expect (eca-chat-test--question-face-at "Q:")
              :to-be 'eca-chat-question-face)
      (expect (eca-chat-test--question-face-at "Pick a fix") :to-be nil)
      (expect (eca-chat-test--question-face-at "**Client**") :to-be nil))))

(describe "concurrent ask_user questions"
  ;; Regression: parallel `ask_user' tool calls send several
  ;; `chat/askQuestion' requests at once.  Only the last one was tracked,
  ;; so any option answered that last request, the other questions stopped
  ;; reacting to RET and their requests were left hanging.
  :var (buf session)
  (before-each
    (setq buf (eca-chat-test--make-render-buffer)
          session (make-eca--session))
    (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
    (spy-on 'eca-api-send-request-response)
    (spy-on 'eca-chat--notify-status-changed))

  (after-each
    (kill-buffer buf))

  (it "sends each answer to the request of its own question"
    (eca-chat--with-current-buffer buf
      (eca-chat-test--add-tool-calls session "tc-1" "tc-2")
      (eca-chat-test--ask session "tc-1" 1 '("A1" "B1"))
      (eca-chat-test--ask session "tc-2" 2 '("A2" "B2"))
      (eca-chat-test--press '(:tool-call-id "tc-1") "B1")
      (expect (eca-chat-test--responses)
              :to-equal '((1 (:answer "B1" :cancelled :json-false))))
      (expect (buffer-string) :to-match "→ B1")
      (expect (length eca-chat--pending-questions) :to-equal 1)
      (eca-chat-test--press '(:tool-call-id "tc-2") "A2")
      (expect (eca-chat-test--responses)
              :to-equal '((1 (:answer "B1" :cancelled :json-false))
                          (2 (:answer "A2" :cancelled :json-false))))
      (expect eca-chat--pending-questions :to-be nil)))

  (it "keeps the other questions answerable after answering the last one"
    (eca-chat--with-current-buffer buf
      (eca-chat-test--add-tool-calls session "tc-1" "tc-2" "tc-3")
      (eca-chat-test--ask session "tc-1" 1 '("A1"))
      (eca-chat-test--ask session "tc-2" 2 '("A2"))
      (eca-chat-test--ask session "tc-3" 3 '("A3"))
      (eca-chat-test--press '(:tool-call-id "tc-3") "A3")
      (eca-chat-test--press '(:tool-call-id "tc-1") "A1")
      (eca-chat-test--press '(:tool-call-id "tc-2") "A2")
      (expect (mapcar (lambda (r) (list (car r) (plist-get (cadr r) :answer)))
                      (eca-chat-test--responses))
              :to-equal '((3 "A3") (1 "A1") (2 "A2")))
      (expect eca-chat--pending-questions :to-be nil)))

  (it "answers a question only once"
    (eca-chat--with-current-buffer buf
      (eca-chat-test--add-tool-calls session "tc-1" "tc-2")
      (eca-chat-test--ask session "tc-1" 1 '("A1"))
      (eca-chat-test--ask session "tc-2" 2 '("A2"))
      (let ((question (car eca-chat--pending-questions)))
        (expect (eca-chat--answer-question question "A1") :to-be-truthy)
        (expect (eca-chat--answer-question question "A1") :to-be nil)
        (expect (eca-chat--cancel-question question) :to-be nil))
      (expect 'eca-api-send-request-response :to-have-been-called-times 1)))

  (it "moves point to the next pending question, then to the prompt"
    (eca-chat--with-current-buffer buf
      (eca-chat-test--add-tool-calls session "tc-1" "tc-2")
      (eca-chat-test--ask session "tc-1" 1 '("A1"))
      (eca-chat-test--ask session "tc-2" 2 '("A2"))
      (eca-chat-test--press '(:tool-call-id "tc-1") "A1")
      ;; On the pill of the option, at its padding.
      (expect (buffer-substring-no-properties (point) (+ (point) 3))
              :to-equal " A2")
      (expect (get-text-property (point) 'eca-button-on-action) :to-be-truthy)
      (eca-chat-test--press '(:tool-call-id "tc-2") "A2")
      (expect (point) :to-equal (eca-chat--prompt-field-start-point))))

  (it "answers the topmost freeform question with the prompt text"
    (eca-chat--with-current-buffer buf
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-chat--send-prompt)
      (spy-on 'eca-chat--steer-prompt)
      (eca-chat-test--add-tool-calls session "tc-1" "tc-2" "tc-3")
      ;; Questions arrive in another order than their blocks show in.
      (eca-chat-test--ask session "tc-3" 3 '("A3") t)
      (eca-chat-test--ask session "tc-1" 1 '("A1"))
      (eca-chat-test--ask session "tc-2" 2 '("A2") t)
      (eca-chat--set-prompt "typed")
      (eca-chat--key-pressed-return)
      (expect (eca-chat-test--responses)
              :to-equal '((2 (:answer "typed" :cancelled :json-false))))
      (expect (eca-chat--prompt-content) :to-equal "")
      (expect (overlay-get (eca-chat--prompt-field-ov) 'before-string)
              :to-equal eca-chat-prompt-prefix-question)
      (eca-chat--set-prompt "again")
      (eca-chat--key-pressed-return)
      (expect (cadr (eca-chat-test--responses))
              :to-equal '(3 (:answer "again" :cancelled :json-false)))
      ;; Only question 1 is left, which accepts no typed answer.
      (expect (overlay-get (eca-chat--prompt-field-ov) 'before-string)
              :to-equal eca-chat-prompt-prefix)
      (eca-chat--set-prompt "ignored")
      (eca-chat--key-pressed-return)
      (expect 'eca-api-send-request-response :to-have-been-called-times 2)
      (expect 'eca-chat--send-prompt :not :to-have-been-called)
      (expect 'eca-chat--steer-prompt :not :to-have-been-called)
      (expect (eca-chat--prompt-content) :to-equal "ignored")))

  (it "cancels every pending question when the prompt is stopped"
    (eca-chat--with-current-buffer buf
      (spy-on 'eca-api-notify)
      (spy-on 'eca-chat--set-chat-loading)
      (eca-chat-test--add-tool-calls session "tc-1" "tc-2")
      (eca-chat-test--ask session "tc-1" 1 '("A1"))
      (eca-chat-test--ask session "tc-2" 2 '("A2"))
      (eca-chat--stop-prompt session)
      (expect (eca-chat-test--responses)
              :to-equal '((1 (:answer nil :cancelled t))
                          (2 (:answer nil :cancelled t))))
      (expect eca-chat--pending-questions :to-be nil)))

  (it "keeps the other questions answerable when another client answers one"
    (eca-chat--with-current-buffer buf
      (eca-chat-test--add-tool-calls session "tc-1" "tc-2")
      (eca-chat-test--ask session "tc-1" 1 '("A1"))
      (eca-chat-test--ask session "tc-2" 2 '("A2"))
      (eca-chat--render-content
       session buf "assistant"
       (eca-chat-test--tool-call-content "toolCalled" "tc-1") nil)
      (expect 'eca-api-send-request-response :not :to-have-been-called)
      (eca-chat-test--press '(:tool-call-id "tc-2") "A2")
      (expect (eca-chat-test--responses)
              :to-equal '((2 (:answer "A2" :cancelled :json-false))))))

  (it "answers standalone questions on their own"
    (eca-chat--with-current-buffer buf
      (eca-chat-test--ask session nil 1 '("A1"))
      (eca-chat-test--ask session nil 2 '("A2"))
      (let ((q1 (nth 0 eca-chat--pending-questions))
            (q2 (nth 1 eca-chat--pending-questions)))
        (eca-chat-test--press q2 "A2")
        (expect (buffer-string) :to-match "→ A2")
        (let ((bounds (eca-chat--question-bounds q1)))
          (expect (text-property-not-all (car bounds) (cdr bounds)
                                         'eca-button-on-action nil)
                  :to-be-truthy))
        (eca-chat-test--press q1 "A1")
        (expect (buffer-string) :to-match "→ A1"))
      (expect (mapcar #'car (eca-chat-test--responses)) :to-equal '(2 1))
      (expect (text-property-not-all (point-min) (point-max)
                                     'eca-button-on-action nil)
              :to-be nil)))

  ;; Regression: the answer became part of the block right below the
  ;; question, and went with it.
  (it "keeps the answer when rolling back to the message below the question"
    (eca-chat-test--ask session nil 1 '("A1"))
    (eca-chat-test--render-user-message buf "next" "u1")
    (eca-chat--with-current-buffer buf
      (eca-chat-test--press (car eca-chat--pending-questions) "A1")
      (eca-chat-truncated session (list :chatId "chat-1" :contentId "u1")))
    (expect (eca-chat-test--history-text buf)
            :to-match "Question 1\\?\n→ A1\n\n")
    (expect (eca-chat-test--history-text buf) :not :to-match "next"))

  (it "keeps the answer when the tool call below the question goes on"
    (eca-chat--with-current-buffer buf
      (eca-chat-test--ask session nil 1 '("A1"))
      (eca-chat-test--add-tool-calls session "tc-1")
      (eca-chat-test--press (car eca-chat--pending-questions) "A1")
      (eca-chat--render-content
       session buf "assistant"
       (eca-chat-test--tool-call-content "toolCalled" "tc-1") nil)
      (expect (eca-chat-test--history-text buf)
              :to-match "Question 1\\?\n→ A1\n\nCalled tool: testServer__testTool"))))

(describe "eca-chat--normalize-question-option"
  ;; Regression: a `chat/askQuestion' option that is a plain string or a
  ;; plist without `:label' must not crash rendering with
  ;; `(wrong-type-argument stringp nil)'.
  (it "returns label and description from a plist option"
    (expect (eca-chat--normalize-question-option '(:label "Yes" :description "do it"))
            :to-equal '("Yes" . "do it")))

  (it "treats a plain string as the label with no description"
    (expect (eca-chat--normalize-question-option "Yes")
            :to-equal '("Yes" . nil)))

  (it "always returns a non-nil string label when :label is missing"
    (let ((res (eca-chat--normalize-question-option '(:description "no label"))))
      (expect (stringp (car res)) :to-be-truthy)
      (expect (cdr res) :to-equal "no label"))))

(describe "eca-chat--face-at-point-member-p"
  ;; A bare URL wrapped in emphasis (**url**, _url_) gets a list-valued
  ;; `face' property, so detection must not rely on `eq' to a symbol.
  (it "matches when the face is a single symbol"
    (with-temp-buffer
      (insert (propertize "x" 'face 'markdown-plain-url-face))
      (goto-char (point-min))
      (expect (eca-chat--face-at-point-member-p '(markdown-plain-url-face))
              :to-be-truthy)))

  (it "matches when the face is a list (emphasized URL)"
    (with-temp-buffer
      (insert (propertize "x" 'face '(markdown-plain-url-face markdown-bold-face)))
      (goto-char (point-min))
      (expect (eca-chat--face-at-point-member-p '(markdown-plain-url-face))
              :to-be-truthy)))

  (it "returns nil when no listed face is present"
    (with-temp-buffer
      (insert (propertize "x" 'face 'font-lock-comment-face))
      (goto-char (point-min))
      (expect (eca-chat--face-at-point-member-p '(markdown-plain-url-face))
              :to-be nil)))

  (it "returns nil when there is no face at point"
    (with-temp-buffer
      (insert "x")
      (goto-char (point-min))
      (expect (eca-chat--face-at-point-member-p '(markdown-plain-url-face))
              :to-be nil))))

(describe "eca-chat--follow-link-at-point"

  (it "opens a bare URL"
    (eca-chat-test--call-on
     "see https://github.com/nubank/nucli/pull/10063 here" "github.com"
     (lambda ()
       (spy-on 'browse-url)
       (spy-on 'markdown-follow-thing-at-point)
       (eca-chat--follow-link-at-point)
       (expect 'browse-url :to-have-been-called-with
               "https://github.com/nubank/nucli/pull/10063")
       (expect 'markdown-follow-thing-at-point :not :to-have-been-called))))

  (it "opens a bold URL without the trailing ** markers"
    ;; Regression: **https://...** fontifies the URL with a list face and
    ;; `thing-at-point' captures the trailing "**"; both used to break RET.
    (eca-chat-test--call-on
     "see **https://github.com/nubank/nucli/pull/10063** here" "github.com"
     (lambda ()
       (spy-on 'browse-url)
       (spy-on 'markdown-follow-thing-at-point)
       (eca-chat--follow-link-at-point)
       (expect 'browse-url :to-have-been-called-with
               "https://github.com/nubank/nucli/pull/10063")
       (expect 'markdown-follow-thing-at-point :not :to-have-been-called))))

  (it "opens an italic URL without the trailing _ marker"
    (eca-chat-test--call-on
     "see _https://github.com/nubank/nucli/pull/10063_ here" "github.com"
     (lambda ()
       (spy-on 'browse-url)
       (eca-chat--follow-link-at-point)
       (expect 'browse-url :to-have-been-called-with
               "https://github.com/nubank/nucli/pull/10063"))))

  (it "defers a proper [text](url) link to markdown-follow-thing-at-point"
    (eca-chat-test--call-on
     "see [PR](https://github.com/nubank/nucli/pull/10063) here" "github.com"
     (lambda ()
       (spy-on 'browse-url)
       (spy-on 'markdown-follow-thing-at-point)
       (eca-chat--follow-link-at-point)
       (expect 'markdown-follow-thing-at-point :to-have-been-called)
       (expect 'browse-url :not :to-have-been-called)))))

(describe "eca-chat--apply-history-meta"
  (it "sets buffer-local pagination cursors from a meta plist"
    (with-temp-buffer
      (eca-chat--apply-history-meta
       '(:total 412 :returned 50 :beforeCursor "b" :afterCursor "a" :compactionCursor "c"))
      (expect eca-chat--history-total :to-equal 412)
      (expect eca-chat--history-before-cursor :to-equal "b")
      (expect eca-chat--history-after-cursor :to-equal "a")
      (expect eca-chat--history-compaction-cursor :to-equal "c")))

  (it "stores nil cursors at the ends (nil-punning)"
    (with-temp-buffer
      (eca-chat--apply-history-meta
       '(:total 3 :returned 3 :beforeCursor nil :afterCursor nil :compactionCursor nil))
      (expect eca-chat--history-before-cursor :to-be nil)
      (expect eca-chat--history-after-cursor :to-be nil))))

(describe "eca-chat--refresh-load-older-control"
  (it "inserts the control at the top when an older page is available"
    (let ((buf (eca-chat-test--make-prompt-buffer "hi")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--history-before-cursor "cursor")
            (eca-chat--refresh-load-older-control)
            (expect (eca-chat--load-older-control-region) :not :to-be nil)
            (expect (buffer-substring-no-properties
                     (point-min) (cdr (eca-chat--load-older-control-region)))
                    :to-match "Load older messages"))
        (kill-buffer buf))))

  (it "removes the control when there is no older page"
    (let ((buf (eca-chat-test--make-prompt-buffer "hi")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--history-before-cursor "cursor")
            (eca-chat--refresh-load-older-control)
            (setq-local eca-chat--history-before-cursor nil)
            (eca-chat--refresh-load-older-control)
            (expect (eca-chat--load-older-control-region) :to-be nil))
        (kill-buffer buf))))

  (it "keeps the chat below it in place while it comes and goes"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (spy-on 'eca-session :and-return-value session)
            (spy-on 'eca--session-workspace-folders :and-return-value nil)
            (spy-on 'eca-chat--align-tables)
            (spy-on 'eca-chat--beautify-tables)
            (eca-chat-test--render-user-message buf "new question" "u9")
            (eca-chat-test--render-assistant-text session buf "new answer")
            (expect eca-chat--last-user-message-pos
                    :to-equal (eca-chat--expandable-block-end "u9"))
            ;; Shown when the opened chat has older pages.
            (eca-chat--hydrate-opened-chat session buf '(:meta (:beforeCursor "b1")))
            (expect (eca-chat-test--block-start buf "u9")
                    :to-equal (cdr (eca-chat--load-older-control-region)))
            (expect eca-chat--last-user-message-pos
                    :to-equal (eca-chat--expandable-block-end "u9"))
            ;; Gone with the last of them.
            (spy-on 'eca-api-request-async :and-call-fake
                    (lambda (_session &rest args)
                      (funcall (plist-get args :success-callback)
                               (list :contents
                                     (list '(:role "user" :content (:type "text" :text "old question"
                                                                          :contentId "u0"))
                                           '(:role "assistant" :content (:type "text" :text "old answer")))
                                     :meta '(:beforeCursor nil)))))
            (eca-chat-load-older-history)
            (expect (eca-chat--load-older-control-region) :to-be nil)
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`You[^\n]*\nold question\n\nold answer\n\n"
                                      "You[^\n]*\nnew question\n\nnew answer\n\n\\'"))
            (expect eca-chat--last-user-message-pos
                    :to-equal (eca-chat--expandable-block-end "u9")))
        (kill-buffer buf)))))

(describe "eca-chat--incremental-updates-capability"

  (it "declares the configured history page size"
    (let ((eca-chat-history-page-size 30))
      (expect (eca-chat--incremental-updates-capability)
              :to-equal '(:historyPageSize 30))))

  (it "asks for an unbounded page when pagination is disabled"
    (let ((eca-chat-history-page-size nil))
      (expect (eca-chat--incremental-updates-capability)
              :to-equal (list :historyPageSize most-positive-fixnum))))

  (it "serializes to a JSON object, keeping the capability enabled"
    (let ((eca-chat-history-page-size nil))
      (expect (eca-api--json-serialize
               (list :incrementalUpdates
                     (eca-chat--incremental-updates-capability)))
              :to-match "\"incrementalUpdates\":{\"historyPageSize\":[0-9]+}"))))

(describe "eca-chat--content-insertion-point"
  (it "returns the override marker position when bound"
    (let ((buf (eca-chat-test--make-prompt-buffer "hi")))
      (unwind-protect
          (with-current-buffer buf
            (let ((eca-chat--insertion-point-override (copy-marker (point-min))))
              (expect (eca-chat--content-insertion-point) :to-equal (point-min))))
        (kill-buffer buf))))

  (it "falls back to the prompt area when override is nil"
    (let ((buf (eca-chat-test--make-prompt-buffer "hi")))
      (unwind-protect
          (with-current-buffer buf
            (expect (eca-chat--content-insertion-point)
                    :to-equal (eca-chat--prompt-area-start-point)))
        (kill-buffer buf))))

  (it "falls back to point-max when the prompt area overlay is missing"
    ;; Regression for #283: `(1- nil)' signaled wrong-type-argument when
    ;; the buffer lost its prompt-area overlay (inconsistent state).
    (with-temp-buffer
      (insert "content")
      (expect (eca-chat--content-insertion-point) :to-equal (point-max)))))

(describe "eca-chat--render-history-contents"
  ;; A plain buffer is enough: the insertion-point override short-circuits the
  ;; prompt-area layout, and the table/fontify helpers are stubbed.
  (it "prepends items in chronological order, separated from existing content"
    (with-temp-buffer
      (insert "EXISTING")
      (let ((session (make-eca--session)))
        (spy-on 'eca--session-workspace-folders :and-return-value nil)
        (spy-on 'font-lock-ensure)
        (spy-on 'eca-chat--align-tables)
        (spy-on 'eca-chat--beautify-tables)
        ;; Stub the renderer to insert the item text at the (overridable)
        ;; insertion point, mirroring how the real renderer appends text.
        (spy-on 'eca-chat--render-content :and-call-fake
                (lambda (_session _buf _role content _roots &rest _)
                  (goto-char (eca-chat--content-insertion-point))
                  (insert (plist-get content :text))))
        (eca-chat--render-history-contents
         session (current-buffer)
         (list '(:role "user" :content (:type "text" :text "m0"))
               '(:role "assistant" :content (:type "text" :text "m1"))))
        ;; Older page on top, in order, with an empty line before the
        ;; existing content.
        (expect (buffer-string) :to-equal "m0m1\n\nEXISTING"))))

  (it "only adds the missing newline when the older page already ends with one"
    (with-temp-buffer
      (insert "EXISTING")
      (let ((session (make-eca--session)))
        (spy-on 'eca--session-workspace-folders :and-return-value nil)
        (spy-on 'font-lock-ensure)
        (spy-on 'eca-chat--align-tables)
        (spy-on 'eca-chat--beautify-tables)
        (spy-on 'eca-chat--render-content :and-call-fake
                (lambda (_session _buf _role content _roots &rest _)
                  (goto-char (eca-chat--content-insertion-point))
                  (insert (plist-get content :text))))
        (eca-chat--render-history-contents
         session (current-buffer)
         (list '(:role "assistant" :content (:type "text" :text "m0\n"))))
        (expect (buffer-string) :to-equal "m0\n\nEXISTING"))))

  (it "leaves an empty line before an existing user message (issue #265)"
    (with-temp-buffer
      (insert (propertize "EXISTING" 'font-lock-face 'eca-chat-user-messages-face))
      (let ((session (make-eca--session)))
        (spy-on 'eca--session-workspace-folders :and-return-value nil)
        (spy-on 'font-lock-ensure)
        (spy-on 'eca-chat--align-tables)
        (spy-on 'eca-chat--beautify-tables)
        (spy-on 'eca-chat--render-content :and-call-fake
                (lambda (_session _buf _role content _roots &rest _)
                  (goto-char (eca-chat--content-insertion-point))
                  (insert (plist-get content :text))))
        (eca-chat--render-history-contents
         session (current-buffer)
         (list '(:role "assistant" :content (:type "text" :text "m0"))))
        (expect (buffer-string) :to-equal "m0\n\nEXISTING"))))

  (it "leaves an empty line before the header of an existing user message"
    (with-temp-buffer
      (insert (propertize "You" 'eca-chat-user-message-header t) "\nEXISTING")
      (let ((session (make-eca--session)))
        (spy-on 'eca--session-workspace-folders :and-return-value nil)
        (spy-on 'font-lock-ensure)
        (spy-on 'eca-chat--align-tables)
        (spy-on 'eca-chat--beautify-tables)
        (spy-on 'eca-chat--render-content :and-call-fake
                (lambda (_session _buf _role content _roots &rest _)
                  (goto-char (eca-chat--content-insertion-point))
                  (insert (plist-get content :text))))
        (eca-chat--render-history-contents
         session (current-buffer)
         (list '(:role "assistant" :content (:type "text" :text "m0"))))
        (expect (buffer-string) :to-equal "m0\n\nYou\nEXISTING"))))

  (it "joins an older page to a block, a notice, a prompt or text with an empty line"
    (dolist (case '(("user" (:type "text" :text "new question" :contentId "u9")
                     "\n\nYou[^\n]*\nnew question\n\n")
                    ("system" (:type "text" :text "Compacted chat")
                     "\n\nCompacted chat\n\n")
                    ("assistant" (:type "reasonStarted" :id "r9")
                     "\n\nThinking\\.\\.\\.\n\n")
                    ("assistant" (:type "text" :text "new text")
                     "\n\nnew text\n\n")))
      (let ((buf (eca-chat-test--make-live-render-buffer ""))
            (session (make-eca--session))
            (eca-chat-stream-flush-interval nil))
        (unwind-protect
            (eca-chat--with-current-buffer buf
              (spy-on 'eca--session-workspace-folders :and-return-value nil)
              (spy-on 'font-lock-ensure)
              (spy-on 'eca-chat--ensure-prompt-visible)
              (spy-on 'eca-chat--align-tables)
              (spy-on 'eca-chat--beautify-tables)
              (eca-chat--render-content session buf (nth 0 case) (nth 1 case) nil)
              ;; Where the live turn would go on, which the page moves.
              (setq-local eca-chat--last-user-message-pos (eca-chat--content-insertion-point))
              (setq-local eca-chat--last-response-copy-start eca-chat--last-user-message-pos)
              (eca-chat--render-history-contents
               session buf
               (list '(:role "user" :content (:type "text" :text "old question" :contentId "u0"))
                     '(:role "assistant" :content (:type "text" :text "old answer"))))
              (expect (eca-chat-test--history-text buf)
                      :to-match (concat "\\`You[^\n]*\nold question\n\nold answer"
                                        (nth 2 case) "\\'"))
              (expect eca-chat--last-user-message-pos
                      :to-equal (eca-chat--content-insertion-point))
              (expect eca-chat--last-response-copy-start
                      :to-equal (eca-chat--content-insertion-point))
              ;; The block below still starts with its label.
              (when-let* ((id (or (plist-get (nth 1 case) :contentId)
                                  (plist-get (nth 1 case) :id)))
                          (ov (eca-chat--get-expandable-content id)))
                (expect (buffer-substring-no-properties (overlay-start ov)
                                                        (+ 3 (overlay-start ov)))
                        :to-match "\\`\\(You\\|Thi\\)")))
          (kill-buffer buf)))))

  (it "keeps completed tools when their prepares arrive on older pages"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (setq-local eca-chat--history-before-cursor "older")
            (cl-labels ((tool (type id)
                          (list :role "assistant" :content (eca-chat-test--tool-call-content type id)))
                        (page (&rest items)
                          (eca-chat--render-history-contents session buf items)
                          (eca-chat--refresh-load-older-control)))
              (page (tool "toolCalled" "b"))
              (page (tool "toolCalled" "a") (tool "toolCallPrepare" "b"))
              (page '(:role "assistant" :content (:type "text" :text "before"))
                    (tool "toolCallPrepare" "a")))
            (expect (eca-chat-test--history-text buf) :to-match "^before$")
            (expect (eca-chat-test--expandable-ids buf) :to-equal '("a" "b"))
            (dolist (id '("a" "b"))
              (goto-char (eca-chat-test--block-start buf id))
              (expect (looking-at-p "Called tool:") :to-be-truthy)))
        (kill-buffer buf))))

  (it "keeps the start of the live answer when it aligns a table of the page"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (spy-on 'eca--session-workspace-folders :and-return-value nil)
            (eca-chat-test--render-assistant-text session buf "new answer")
            (eca-chat--render-history-contents
             session buf
             (list '(:role "assistant"
                     :content (:type "text" :text "| a | b |\n|---|---|\n| long cell | c |"))))
            (expect (eca-chat-test--history-text buf) :to-match "^| a         | b |$")
            (goto-char eca-chat--last-response-copy-start)
            (expect (looking-at-p "new answer\n") :to-be-truthy))
        (kill-buffer buf))))

  (it "restores eca-chat--last-user-message-pos after prepending"
    (with-temp-buffer
      (insert "EXISTING")
      (setq-local eca-chat--last-user-message-pos 42)
      (let ((session (make-eca--session)))
        (spy-on 'eca--session-workspace-folders :and-return-value nil)
        (spy-on 'font-lock-ensure)
        (spy-on 'eca-chat--align-tables)
        (spy-on 'eca-chat--beautify-tables)
        (spy-on 'eca-chat--render-content :and-call-fake
                (lambda (_session _buf _role _content _roots &rest _)
                  (setq-local eca-chat--last-user-message-pos 999)))
        (eca-chat--render-history-contents
         session (current-buffer) (list '(:role "user" :content (:type "text" :text "m0"))))
        (expect eca-chat--last-user-message-pos :to-equal 42)))))

(describe "eca-chat--render-content user message scrolling"
  ;; Issue #279: after sending a long message the prompt is pushed
  ;; below the window end, so the scroll must be forced.
  (it "forces the prompt visible after rendering a sent user message"
    (let ((buf (eca-chat-test--make-prompt-buffer "hi")))
      (unwind-protect
          (with-current-buffer buf
            (let ((session (make-eca--session)))
              (spy-on 'font-lock-ensure)
              (spy-on 'eca-chat--ensure-prompt-visible)
              (eca-chat--render-content
               session buf "user"
               '(:type "text" :text "a sent message" :contentId "issue-279-live")
               nil)
              (expect 'eca-chat--ensure-prompt-visible
                      :to-have-been-called-with t)))
        (kill-buffer buf))))

  (it "does not scroll when prepending an older history page"
    (let ((buf (eca-chat-test--make-prompt-buffer "hi")))
      (unwind-protect
          (with-current-buffer buf
            (let ((session (make-eca--session))
                  (eca-chat--insertion-point-override (copy-marker (point-min) t)))
              (spy-on 'font-lock-ensure)
              (spy-on 'eca-chat--ensure-prompt-visible)
              (eca-chat--render-content
               session buf "user"
               '(:type "text" :text "an old message" :contentId "issue-279-prepend")
               nil)
              (expect 'eca-chat--ensure-prompt-visible
                      :not :to-have-been-called)))
        (kill-buffer buf)))))

(defun eca-chat-test--user-face-overlay (buf)
  "Return the overlay painting a user message in BUF, if any."
  (with-current-buffer buf
    (-first (lambda (ov) (eq 'eca-chat-user-messages-face (overlay-get ov 'face)))
            (overlays-in (point-min) (point-max)))))

(defun eca-chat-test--user-bar-overlay (buf)
  "Return the overlay drawing the bar along a user message in BUF."
  (with-current-buffer buf
    (-first (lambda (ov) (overlay-get ov 'eca-chat--user-message-bar))
            (overlays-in (point-min) (point-max)))))

(defconst eca-chat-test--header-re "You[^\n]*\n"
  "Regexp matching the header line of a user message.")

(defconst eca-chat-test--turn-usage
  (list :type "turnUsage" :model "anthropic/claude-sonnet-4-5" :totalTimeMs 9800
        :outputTokens 412 :outputTps 87 :inputTokens 45200 :cost "0.03")
  "A `turnUsage' content, as the server ends a turn with.")

(defconst eca-chat-test--turn-usage-re
  (regexp-quote "claude-sonnet-4-5 · 9.8s · 412 output tokens · 87 tok/s · $0.03")
  "Regexp matching the line of `eca-chat-test--turn-usage'.")

(defun eca-chat-test--turn-usage-text (content)
  "Return the text of the turn usage line of CONTENT, or nil."
  (-some-> (eca-chat--turn-usage-line content) (substring-no-properties)))

(defun eca-chat-test--finish-turn (buf &optional loading)
  "Render into BUF the `finished' progress ending a live turn.
LOADING is the state of the chat then: t by default, `stopping' once
stopped."
  (eca-chat--with-current-buffer buf
    (setq-local eca-chat--chat-loading (or loading t))
    (spy-on 'eca-chat--font-lock-ensure)
    (spy-on 'eca-chat--align-tables)
    (spy-on 'eca-chat--beautify-tables)
    (spy-on 'eca-chat--refresh-progress)
    (spy-on 'eca-chat--set-chat-loading)
    (spy-on 'eca-chat--send-steered-prompt)
    (spy-on 'eca-chat--send-queued-prompt)
    (eca-chat--render-content
     (make-eca--session) buf "system" (list :type "progress" :state "finished") nil)))

(defun eca-chat-test--render-turn (buf answer &optional finish?)
  "Render into BUF the ANSWER of a turn, then its `turnUsage' content.
When FINISH? is non-nil, then its `finished' progress, as live."
  (let ((session (make-eca--session)))
    (eca-chat--with-current-buffer buf
      (eca-chat-test--render-assistant-text session buf answer)
      (eca-chat--render-content session buf "system" eca-chat-test--turn-usage nil)
      (when finish?
        (eca-chat-test--finish-turn buf)))))

(describe "eca-chat--turn-usage-line"
  (it "tells the model, the time, the output tokens, their speed and the cost"
    (expect (eca-chat-test--turn-usage-text eca-chat-test--turn-usage)
            :to-equal "claude-sonnet-4-5 · 9.8s · 412 output tokens · 87 tok/s · $0.03"))

  (it "tells long turns in minutes and many tokens in thousands"
    (expect (eca-chat-test--turn-usage-text
             (list :model "openrouter/anthropic/claude-opus-4-5" :totalTimeMs 72400
                   :outputTokens 2400 :cost "1.20"))
            :to-equal "claude-opus-4-5 · 1m 12s · 2.4K output tokens · $1.20")
    (expect (eca-chat-test--turn-usage-text (list :totalTimeMs 59960))
            :to-equal "1m"))

  (it "leaves out what the turn has no value for, like a subscription's cost"
    ;; nor the speed, which servers up to 0.175.0 don't tell
    (expect (eca-chat-test--turn-usage-text
             (list :model "openai/gpt-5.2" :totalTimeMs 400 :outputTokens 1))
            :to-equal "gpt-5.2 · 0.4s · 1 output token"))

  (it "tells the segments of eca-chat-turn-usage-format, nothing without any"
    (let ((eca-chat-turn-usage-format '(:input-tokens :time)))
      (expect (eca-chat-test--turn-usage-text eca-chat-test--turn-usage)
              :to-equal "45.2K input tokens · 9.8s"))
    (let ((eca-chat-turn-usage-format '(:tps)))
      (expect (eca-chat-test--turn-usage-text eca-chat-test--turn-usage)
              :to-equal "87 tok/s"))
    (let ((eca-chat-turn-usage-format nil))
      (expect (eca-chat--turn-usage-line eca-chat-test--turn-usage) :to-be nil))
    (let ((eca-chat-turn-usage-format '(:cost)))
      (expect (eca-chat--turn-usage-line (list :model "openai/gpt-5.2")) :to-be nil)))

  (it "is grey, not fontified as markdown, and tells it all on hover"
    (let* ((line (eca-chat--turn-usage-line eca-chat-test--turn-usage))
           (help (get-text-property 0 'help-echo line)))
      (expect (get-text-property 0 'font-lock-face line) :to-be 'eca-chat-turn-usage-face)
      (expect (get-text-property 0 'eca-no-fontify line) :to-be t)
      (expect help :to-match "^Model: anthropic/claude-sonnet-4-5$")
      (expect help :to-match "^Time: 9\\.8s")
      (expect help :to-match "^Output tokens: 412, ")
      (expect help :to-match "^Output speed: 87 tokens/s, on average while the model generated")
      (expect help :to-match "^Input tokens: 45200, ")
      (expect help :to-match "^Cost: \\$0\\.03$"))))

(describe "eca-chat--render-content turn usage"
  (it "goes under the answer, on the line after it"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (progn
            (eca-chat-test--render-turn buf "Done." t)
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`Done\\.\n" eca-chat-test--turn-usage-re "\n")))
        (kill-buffer buf))))

  (it "ends the answer, so that the next one starts a new text"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (progn
            (eca-chat-test--render-turn buf "One")
            (eca-chat-test--render-turn buf "Two")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`One\n" eca-chat-test--turn-usage-re "\n\n"
                                      "Two\n" eca-chat-test--turn-usage-re "\n\n\\'")))
        (kill-buffer buf))))

  (it "goes after the answer still streaming"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (eca-chat-stream-flush-interval 60))
      (unwind-protect
          (progn
            (eca-chat-test--render-turn buf "Done.")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`Done\\.\n" eca-chat-test--turn-usage-re "\n")))
        (when (buffer-live-p buf)
          (eca-chat-test--stream-flush buf)
          (kill-buffer buf)))))

  (it "goes under the answers of a chat opened again"
    ;; Replayed, a turn has no `finished' progress: the empty line
    ;; before the next message separates it.
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "question" "u1")
            (eca-chat-test--render-turn buf "Answer.")
            (eca-chat--with-current-buffer buf
              (eca-chat--render-content (make-eca--session) buf "user"
                                        (list :type "text" :text "next question" :contentId "u2")
                                        nil))
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "Answer\\.\n" eca-chat-test--turn-usage-re "\n\n"
                                      eca-chat-test--header-re "next question\n")))
        (kill-buffer buf))))

  (it "keeps the copy of the answer to the answer"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (eca-chat-stream-flush-interval nil)
          kill-ring
          kill-ring-yank-pointer)
      (unwind-protect
          (progn
            (eca-chat-test--render-turn buf "Done." t)
            (with-current-buffer buf
              (goto-char (point-min))
              (search-forward "Done")
              (eca-chat-copy-at-point)
              (expect (current-kill 0 t) :to-equal "Done.")))
        (kill-buffer buf))))

  (it "keeps a table ending the answer in its copy, aligned when the turn finished"
    (dolist (usage? '(t nil))
      (let ((buf (eca-chat-test--make-live-render-buffer ""))
            (session (make-eca--session))
            (eca-chat-stream-flush-interval nil)
            kill-ring
            kill-ring-yank-pointer)
        (unwind-protect
            (eca-chat--with-current-buffer buf
              (eca-chat-test--render-user-message buf "Wind?" "u1")
              (eca-chat-test--render-assistant-text
               session buf "Wind:\n\n| Day | Speed |\n|---|---|\n| Mon | 5 |")
              ;; Older servers tell no usage.
              (when usage?
                (eca-chat--render-content session buf "system" eca-chat-test--turn-usage nil))
              ;; The alignment of the table inserts it again.
              (setq-local eca-chat--chat-loading t)
              (dolist (fn '(eca-chat--refresh-progress eca-chat--set-chat-loading
                            eca-chat--send-steered-prompt eca-chat--send-queued-prompt))
                (spy-on fn))
              (eca-chat--render-content
               session buf "system" (list :type "progress" :state "finished") nil)
              (goto-char (point-min))
              (search-forward "Wind:")
              (let ((answer (buffer-substring-no-properties
                             (match-beginning 0)
                             (progn (search-forward "Mon") (line-end-position)))))
                (expect answer :not :to-match "|---|")
                (eca-chat-copy-at-point)
                (expect (current-kill 0 t) :to-equal answer)))
          (kill-buffer buf)))))

  (it "is not drawn for the turns of subagents"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (let ((before (eca-chat-test--history-text buf)))
              (eca-chat--render-content (make-eca--session) buf "system"
                                        eca-chat-test--turn-usage nil "sa1")
              (expect (eca-chat-test--history-text buf) :to-equal before)))
        (kill-buffer buf))))

  (it "is not drawn when eca-chat-turn-usage-format is nil"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (eca-chat-stream-flush-interval nil)
          (eca-chat-turn-usage-format nil))
      (unwind-protect
          (progn
            (eca-chat-test--render-turn buf "Done.")
            (expect (eca-chat-test--history-text buf) :to-equal "Done.\n\n"))
        (kill-buffer buf))))

  (it "leaves one empty line before the next prompt, with or without the usage line"
    (dolist (usage-format (list eca-chat-turn-usage-format nil))
      (let ((buf (eca-chat-test--make-live-render-buffer ""))
            (eca-chat-stream-flush-interval nil))
        (unwind-protect
            (let ((eca-chat-turn-usage-format nil))
              (eca-chat-test--render-turn buf "Done." t)
              ;; Told after the turn ended, like the server does.
              (setq eca-chat-turn-usage-format usage-format)
              (eca-chat--with-current-buffer buf
                (eca-chat--render-content (make-eca--session) buf "system"
                                          eca-chat-test--turn-usage nil))
              (eca-chat-test--render-user-message buf "next question" "u2")
              (expect (eca-chat-test--history-text buf)
                      :to-match (concat "\\`Done\\.\n"
                                        (when usage-format
                                          (concat eca-chat-test--turn-usage-re "\n"))
                                        "\n" eca-chat-test--header-re "next question\n")))
          (kill-buffer buf)))))

  (it "leaves one empty line before the next prompt after an answer ending in a block"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil)
          (eca-chat-turn-usage-format nil))
      (unwind-protect
          (progn
            (eca-chat--with-current-buffer buf
              (eca-chat-test--stream-reasoning session buf "r1" '("hmm")))
            (eca-chat-test--render-turn buf "" t)
            (eca-chat-test--render-user-message buf "next question" "u2")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`Thinking\\.\\.\\.\n\n"
                                      eca-chat-test--header-re "next question\n")))
        (kill-buffer buf))))

  (it "keeps a compaction label an empty line apart from it"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (progn
            (let ((eca-chat-turn-usage-format nil))
              (eca-chat-test--render-turn buf "Done." t))
            (eca-chat--with-current-buffer buf
              (eca-chat--render-content (make-eca--session) buf "system"
                                        eca-chat-test--turn-usage nil)
              (eca-chat--render-content (make-eca--session) buf "system"
                                        (list :type "text" :text "Compacted chat") nil))
            (eca-chat-test--render-user-message buf "next question" "u2")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`Done\\.\n" eca-chat-test--turn-usage-re
                                      "\n\nCompacted chat\n\n"
                                      eca-chat-test--header-re "next question\n")))
        (kill-buffer buf)))))

(describe "eca-chat--render-content user message layout (issue #265)"
  (it "leaves an empty line between the previous answer and the message"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "next question" "u1")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`Final answer\\.\n\n"
                                      eca-chat-test--header-re "next question\n")))
        (kill-buffer buf))))

  (it "starts a fresh chat with the message header on the first line"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`" eca-chat-test--header-re
                                      "first question\n")))
        (kill-buffer buf))))

  (it "paints the message and its line end with the user face overlay"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "fix **this** please" "u1")
            (let ((ov (eca-chat-test--user-face-overlay buf)))
              (expect ov :not :to-be nil)
              (goto-char (point-min))
              (search-forward "fix **this** please")
              (expect (overlay-start ov) :to-equal (match-beginning 0))
              ;; Includes the newline so `:extend' covers the last line.
              (expect (overlay-end ov) :to-equal (1+ (match-end 0)))
              (expect (char-before (overlay-end ov)) :to-equal ?\n)))
        (kill-buffer buf))))

  (it "keeps the face over spans fontified by markdown"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "fix **this** please" "u1")
            (goto-char (point-min))
            (search-forward "this")
            ;; Markdown sets `face' on the span, which would hide a
            ;; `font-lock-face' there; the overlay face still wins.
            (let ((inhibit-read-only t))
              (put-text-property (match-beginning 0) (match-end 0)
                                 'face 'markdown-bold-face))
            (expect (get-char-property (match-beginning 0) 'face)
                    :to-be 'eca-chat-user-messages-face))
        (kill-buffer buf))))

  (it "excludes text inserted at its start, as when prepending history"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "first question" "u1")
            (let ((inhibit-read-only t))
              (goto-char (overlay-start (eca-chat--get-expandable-content "u1")))
              (insert "older answer\n")
              (expect (char-after (overlay-start (eca-chat-test--user-face-overlay buf)))
                      :to-equal ?f)
              (expect (char-after (overlay-start (eca-chat-test--user-bar-overlay buf)))
                      :to-equal ?Y)
              (expect (get-char-property (point-min) 'face) :to-be nil)
              (expect (get-char-property (point-min) 'line-prefix) :to-be nil)))
        (kill-buffer buf)))))

(describe "eca-chat--render-content block gaps"
  (it "draws notices as blocks, without the padding of older servers"
    (dolist (notices '(("\nPrompt stopped\n" "\n\n  step 1\n  step 2\n\n")
                       ("Prompt stopped" "  step 1\n  step 2")))
      (let ((buf (eca-chat-test--make-live-render-buffer ""))
            (session (make-eca--session))
            (eca-chat-stream-flush-interval nil))
        (unwind-protect
            (eca-chat--with-current-buffer buf
              (eca-chat-test--render-assistant-text session buf "Answer")
              (dolist (notice notices)
                (eca-chat--render-content session buf "system"
                                          (list :type "text" :text notice) nil))
              (eca-chat-test--render-assistant-text session buf "More")
              ;; Adjacent notices share one empty line.
              (expect (eca-chat-test--history-text buf)
                      :to-equal "Answer\n\nPrompt stopped\n\n  step 1\n  step 2\n\nMore\n\n")
              (goto-char (point-min))
              (search-forward "Prompt")
              (expect (get-text-property (point) 'font-lock-face)
                      :to-be 'eca-chat-system-messages-face))
          (kill-buffer buf)))))

  (it "puts a notice after the answer still in the stream buffer"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval 60))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant-text session buf "Answer")
            (dolist (notice '("\nPrompt stopped\n" "Other"))
              (eca-chat--render-content session buf "system"
                                        (list :type "text" :text notice) nil))
            (eca-chat-test--render-assistant-text session buf "More")
            (eca-chat-test--stream-flush buf)
            (expect (eca-chat-test--history-text buf)
                    :to-equal "Answer\n\nPrompt stopped\n\nOther\n\nMore\n\n"))
        (when (buffer-live-p buf)
          (eca-chat-test--stream-flush buf)
          (kill-buffer buf)))))

  (it "puts a notice of a subagent in its block, apart from its text"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (dolist (content '(("assistant" "Working.")
                               ("system" "\nPrompt stopped\n")
                               ("assistant" "Resumed.")))
              (eca-chat--render-content session buf (car content)
                                        (list :type "text" :text (cadr content))
                                        nil "sub-1" "chat-2"))
            (expect (eca-chat-test--history-text buf) :not :to-match "Prompt stopped")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (let ((ov (eca-chat-test--block-ov-content "sub-1")))
              (expect (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))
                      :to-match "Working\\.\n\nPrompt stopped\n\nResumed\\.\n\\'")
              (goto-char (overlay-start ov))
              (search-forward "Prompt")
              (expect (get-text-property (point) 'font-lock-face)
                      :to-be 'eca-chat-system-messages-face)))
        (kill-buffer buf)))))

(defun eca-chat-test--visible-history-text (buf)
  "Return BUF text before the prompt area as shown, without hidden text."
  (with-current-buffer buf
    (cl-loop with end = (eca-chat--prompt-area-start-point)
             for pos = (point-min) then next
             while (< pos end)
             for next = (next-single-char-property-change pos 'invisible nil end)
             unless (invisible-p pos)
             concat (buffer-substring-no-properties pos next))))

(defun eca-chat-test--hidden-gaps (buf)
  "Return how many empty lines between blocks BUF hides."
  (with-current-buffer buf
    (length (-filter (lambda (ov) (overlay-get ov 'eca-chat--expandable-stacked))
                     (overlays-in (point-min) (point-max))))))

(defun eca-chat-test--render-tool-calls (session buf ids &optional parent-id)
  "Render in BUF of SESSION a tool call for each of IDS, under PARENT-ID."
  (dolist (id ids)
    (eca-chat-test--render-assistant
     session buf (eca-chat-test--tool-call-content "toolCallRun" id) parent-id)))

(describe "eca-chat tight stacking"
  (it "stacks closed tool calls and thoughts, their empty lines only hidden"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant-text session buf "Let me check both files.")
            (eca-chat-test--render-tool-calls session buf '("t1" "t2"))
            (eca-chat-test--stream-reasoning session buf "r1" '("hmm"))
            (eca-chat-test--render-assistant
             session buf (list :type "reasonFinished" :id "r1" :totalTimeMs 3000))
            (eca-chat-test--render-assistant-text session buf "The bug is in foo.clj.")
            (expect (eca-chat-test--visible-history-text buf)
                    :to-match (concat "\\`Let me check both files\\.\n\n"
                                      "Calling tool: [^\n]*\n"
                                      "Calling tool: [^\n]*\n"
                                      "Thought 3s\n\n"
                                      "The bug is in foo\\.clj\\.\n\n\\'"))
            ;; A visible newline ends the line before each label, so
            ;; that its line starts with the label, whose `line-prefix'
            ;; draws the bar and chevron.
            (expect (invisible-p (1- (eca-chat-test--block-start buf "t2"))) :to-be nil)
            ;; Copied, they keep them.
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`Let me check both files\\.\n\n"
                                      "Calling tool: [^\n]*\n\n"
                                      "Calling tool: [^\n]*\n\n"
                                      "Thought 3s\n\n")))
        (kill-buffer buf))))

  (it "opens and closes a block in a stack"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-calls session buf '("t1" "t2" "t3"))
            (let ((stacked (eca-chat-test--visible-history-text buf)))
              (eca-chat--expandable-content-toggle "t2" t nil)
              ;; Still right under t1, its own empty line ends it.
              (expect (eca-chat-test--visible-history-text buf)
                      :to-match "\\`Calling tool: [^\n]*\nCalling tool: [^\n]*\n")
              (expect (eca-chat-test--visible-history-text buf)
                      :to-match "[^\n]\n\nCalling tool: [^\n]*\n\n\\'")
              (expect (eca-chat-test--block-shown "t2") :to-match "Tool: testTool")
              (eca-chat--expandable-content-toggle "t2" t t)
              (expect (eca-chat-test--visible-history-text buf) :to-equal stacked)))
        (kill-buffer buf))))

  (it "toggles a stacked block from the end of its line"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-calls session buf '("t1" "t2"))
            (goto-char (eca-chat-test--block-start buf "t1"))
            (move-end-of-line 1)
            ;; Past the hidden newline, still on the line of t1 as shown.
            (expect (invisible-p (1- (point))) :to-be-truthy)
            (expect (overlay-get (eca-chat--expandable-content-at-point-dwim)
                                 'eca-chat--expandable-content-id)
                    :to-equal "t1")
            ;; TAB or RET there opens it, then closes it, the prompt
            ;; staying unsent.
            (spy-on 'eca-session :and-return-value session)
            (spy-on 'eca-chat--send-prompt)
            (eca-chat--set-prompt "Not yet")
            (dolist (key '(eca-chat--key-pressed-tab eca-chat--key-pressed-return))
              (goto-char (eca-chat-test--block-start buf "t1"))
              (move-end-of-line 1)
              (dolist (open? '(t nil))
                (call-interactively key)
                (expect (overlay-get (eca-chat--get-expandable-content "t1")
                                     'eca-chat--expandable-content-toggle)
                        :to-be open?)))
            (expect 'eca-chat--send-prompt :not :to-have-been-called))
        (kill-buffer buf))))

  (it "keeps the empty line after a tool call waiting for approval, then stacks it"
    (dolist (expand '(t nil))
      (let ((buf (eca-chat-test--make-render-buffer))
            (session (make-eca--session))
            ;; Not expanded, its approval buttons are under its label.
            (eca-chat-expand-pending-approval-tools expand))
        (unwind-protect
            (eca-chat--with-current-buffer buf
              (eca-chat-test--render-tool-calls session buf '("t1"))
              (eca-chat-test--render-assistant
               session buf (eca-chat-test--tool-call-content "toolCallRun" "t2" t))
              (eca-chat-test--render-tool-calls session buf '("t3"))
              (expect (eca-chat-test--hidden-gaps buf) :to-equal 1)
              (eca-chat-test--render-assistant
               session buf (eca-chat-test--tool-call-content "toolCallRunning" "t2"))
              (eca-chat-test--render-assistant
               session buf (eca-chat-test--tool-call-content "toolCalled" "t2"))
              (expect (eca-chat-test--hidden-gaps buf) :to-equal 2))
          (kill-buffer buf)))))

  (it "keeps user messages, flags and text apart from the blocks around them"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-calls session buf '("t1"))
            (eca-chat-test--render-user-message buf "next question" "u1")
            (eca-chat-test--render-tool-calls session buf '("t2"))
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (eca-chat-test--render-tool-calls session buf '("t3"))
            (eca-chat-test--render-assistant-text session buf "Done.")
            (eca-chat-test--render-tool-calls session buf '("t4"))
            (expect (eca-chat-test--hidden-gaps buf) :to-equal 0))
        (kill-buffer buf))))

  (it "shows the empty lines around a flag placed in a stack, until it goes"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-calls session buf '("t1" "t2"))
            (eca-chat-test--render-flag buf "checkpoint" "f1" "t1")
            (expect (eca-chat-test--expandable-ids buf) :to-equal '("t1" "f1" "t2"))
            (expect (eca-chat-test--hidden-gaps buf) :to-equal 0)
            (eca-chat--delete-flag "f1")
            (expect (eca-chat-test--visible-history-text buf)
                    :to-match "\\`Calling tool: [^\n]*\nCalling tool: [^\n]*\n\n"))
        (kill-buffer buf))))

  (it "stacks the blocks of an open subagent among themselves"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat-test--render-tool-calls session buf '("t1"))
            (eca-chat-test--stream-reasoning session buf "r1" '("Nested") "sub-1")
            (eca-chat-test--render-tool-calls session buf '("c1") "sub-1")
            ;; The closed subagent stacks with the tool call after it.
            (expect (eca-chat-test--hidden-gaps buf) :to-equal 1)
            ;; The open one ends with its empty line, its thought and tool
            ;; call stack.
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (expect (eca-chat-test--hidden-gaps buf) :to-equal 1)
            (expect (eca-chat-test--visible-history-text buf)
                    :to-match "Thinking\\.\\.\\.\nCalling tool: [^\n]*\n\n")
            (expect (eca-chat-test--visible-history-text buf)
                    :to-match "\n\nCalling tool: [^\n]*\n\n\\'"))
        (kill-buffer buf))))

  (it "stacks the last block of an older page with the first one below"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (spy-on 'eca--session-workspace-folders :and-return-value nil)
            (spy-on 'font-lock-ensure)
            (spy-on 'eca-chat--align-tables)
            (spy-on 'eca-chat--beautify-tables)
            (eca-chat-test--render-tool-calls session buf '("t2"))
            (eca-chat--render-history-contents
             session buf
             (list (list :role "assistant"
                         :content (eca-chat-test--tool-call-content "toolCallRun" "t1"))))
            (expect (eca-chat-test--expandable-ids buf) :to-equal '("t1" "t2"))
            (expect (eca-chat-test--visible-history-text buf)
                    :to-match "\\`Calling tool: [^\n]*\nCalling tool: [^\n]*\n\n"))
        (kill-buffer buf)))))

(defun eca-chat-test--expandable-ids (buf)
  "Return the ids of the expandable blocks in BUF, in buffer order."
  (with-current-buffer buf
    (mapcar (lambda (ov) (overlay-get ov 'eca-chat--expandable-content-id))
            (sort (-filter (lambda (ov)
                             (overlay-get ov 'eca-chat--expandable-content-id))
                           (overlays-in (point-min) (point-max)))
                  (lambda (a b) (< (overlay-start a) (overlay-start b)))))))

(defconst eca-chat-test--header-actions " ↶ rollback    ⑂ fork    ⚑ flag "
  "The actions of a user message header: buttons padded as pills.")

(describe "eca-chat--render-content user message without a content id"
  ;; A compaction summary has no content id: offering a rollback to it
  ;; sent a null contentId, which older servers took as a rollback to
  ;; the first message without an id (editor-code-assistant/eca#669).
  (it "offers no rollback to it"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "a compaction summary" nil)
            (let ((id (car (eca-chat-test--expandable-ids buf))))
              (expect id :to-be-truthy)
              (eca-chat--expandable-content-toggle id t nil))
            ;; Its header has no actions.
            (expect (eca-chat-test--history-text buf)
                    :to-match "\\`You\na compaction summary\n")
            (expect (eca-chat-test--history-text buf)
                    :not :to-match "rollback")
            (expect (eca-chat-test--user-face-overlay buf) :to-be-truthy))
        (kill-buffer buf))))

  (it "still offers it to a message with a content id"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "first question" "u1")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`" (regexp-quote
                                             (concat "You   " eca-chat-test--header-actions))
                                      "\nfirst question\n")))
        (kill-buffer buf))))

  (it "gives each of them a block of its own"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "first summary" nil)
            (eca-chat-test--render-user-message buf "second summary" nil)
            (let ((ids (eca-chat-test--expandable-ids buf)))
              (expect (length ids) :to-equal 2)
              (expect (car ids) :not :to-equal (cadr ids))
              (goto-char (overlay-start (eca-chat--get-expandable-content (car ids))))
              (expect (looking-at-p "You\nfirst summary") :to-be-truthy)))
        (kill-buffer buf)))))

(defun eca-chat-test--header-line (buf id)
  "Return the header line of the user message block ID in BUF."
  (with-current-buffer buf
    (save-excursion
      (goto-char (overlay-start (eca-chat--get-expandable-content id)))
      (buffer-substring (point) (line-end-position)))))

(defun eca-chat-test--action-ret (buf action)
  "Return what RET runs on the ACTION of the first user message in BUF."
  (with-current-buffer buf
    (save-excursion
      (goto-char (point-min))
      (search-forward action)
      (lookup-key (get-text-property (match-beginning 0) 'keymap) (kbd "RET")))))

(describe "eca-chat--render-content user message header"

  (it "shows who sent the message and its actions above it"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "next question" "u1")
            (expect (substring-no-properties (eca-chat-test--header-line buf "u1"))
                    :to-equal (concat "You   " eca-chat-test--header-actions))
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\n" (regexp-quote
                                            (concat "You   " eca-chat-test--header-actions))
                                      "\nnext question\n")))
        (kill-buffer buf))))

  (it "shows when a message just sent was sent"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (setq-local eca-chat--chat-loading t))
            (eca-chat-test--render-user-message buf "next question" "u1")
            (let* ((header (eca-chat-test--header-line buf "u1"))
                   (pos (text-property-any 0 (length header) 'font-lock-face
                                           'eca-chat-user-message-time-face header)))
              (expect (substring header pos (+ pos 5))
                      :to-match "\\`[0-9][0-9]:[0-9][0-9]\\'")
              (expect (overlay-get (with-current-buffer buf
                                     (eca-chat--get-expandable-content "u1"))
                                   'eca-chat--timestamp)
                      :to-be-truthy)))
        (kill-buffer buf))))

  (it "shows the time as hours and minutes, the date on hover"
    (let* ((time (float-time (encode-time (list 0 2 9 24 11 2026 nil -1 nil))))
           (header (eca-chat--user-message-header (make-eca--session) "u1" "q" time)))
      (expect (substring-no-properties header)
              :to-equal (concat "You  09:02   " eca-chat-test--header-actions))
      (expect (get-text-property (string-search "09:02" header) 'help-echo header)
              :to-equal "Sent on 2026-11-24 at 09:02:00")))

  (it "leaves the time out of messages from the history"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "old question" "u1")
            (expect (substring-no-properties (eca-chat-test--header-line buf "u1"))
                    :to-equal (concat "You   " eca-chat-test--header-actions))
            (expect (overlay-get (with-current-buffer buf
                                   (eca-chat--get-expandable-content "u1"))
                                 'eca-chat--timestamp)
                    :to-be nil))
        (kill-buffer buf))))

  (it "leaves the time out of older pages loaded while a prompt runs"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--chat-loading t)
            (let ((eca-chat--insertion-point-override (copy-marker (point-min) t)))
              (eca-chat-test--render-user-message buf "old question" "u1"))
            (expect (substring-no-properties (eca-chat-test--header-line buf "u1"))
                    :to-equal (concat "You   " eca-chat-test--header-actions)))
        (kill-buffer buf))))

  (it "runs the actions on the message with RET"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (spy-on 'eca-chat--rollback)
            (spy-on 'eca-chat--fork-from-flag)
            (spy-on 'eca-chat--add-flag)
            (eca-chat-test--render-user-message buf "  first question\n" "u1")
            (with-current-buffer buf
              (funcall (eca-chat-test--action-ret buf "rollback"))
              (funcall (eca-chat-test--action-ret buf "fork"))
              (funcall (eca-chat-test--action-ret buf "flag")))
            (expect (cdr (spy-calls-args-for 'eca-chat--rollback 0))
                    :to-equal '("u1" "first question"))
            (expect (cdr (spy-calls-args-for 'eca-chat--fork-from-flag 0))
                    :to-equal '("u1"))
            (expect (cdr (spy-calls-args-for 'eca-chat--add-flag 0))
                    :to-equal '("u1")))
        (kill-buffer buf))))

  (it "draws the actions as buttons, highlighted under the mouse"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "first question" "u1")
            (goto-char (point-min))
            (search-forward "fork")
            ;; Pills in the color of the action face.
            (let ((face (get-text-property (match-beginning 0) 'font-lock-face)))
              (expect face :to-be (eca--button-face 'eca-chat-user-message-action-face))
              (expect (face-attribute face :inherit) :to-be 'eca-chat-user-message-action-face))
            (expect (get-text-property (match-beginning 0) 'mouse-face)
                    :to-be 'highlight)
            (expect (get-text-property (match-beginning 0) 'help-echo)
                    :to-match "Fork a new chat"))
        (kill-buffer buf))))

  (it "no longer expands the message"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "first question" "u1")
            (goto-char (point-min))
            (search-forward "first question")
            (expect (get-text-property (match-beginning 0) 'keymap) :to-be nil)
            (expect (get-text-property (match-beginning 0) 'help-echo) :to-be nil)
            (expect (eca-chat-test--block-shown "u1") :to-equal ""))
        (kill-buffer buf))))

  (it "draws a bar along the header and the message lines"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "first line\nsecond line" "u1")
            (goto-char (point-min))
            (expect (substring-no-properties (get-char-property (point) 'line-prefix))
                    :to-equal "▍ ")
            (search-forward "second line")
            (goto-char (match-beginning 0))
            (expect (substring-no-properties (get-char-property (point) 'line-prefix))
                    :to-equal "▍ ")
            (expect (substring-no-properties (get-char-property (point) 'wrap-prefix))
                    :to-equal "▍ ")
            (expect (eca-chat-test--bar-face (get-char-property (point) 'line-prefix))
                    :to-be 'eca-chat-user-message-bar-face)
            ;; As high as the line, like the bar of blocks.
            (expect (eca-chat-test--bar-filled-p (get-char-property (point) 'line-prefix))
                    :to-be-truthy)
            ;; The empty line after the message has no bar.
            (forward-line 1)
            (expect (get-char-property (point) 'line-prefix) :to-be nil))
        (kill-buffer buf))))

  (it "keeps the header out of the text of the message in the timeline"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first line\nsecond line" "u1")
            (spy-on 'eca-session :and-return-value (make-eca--session))
            (let ((messages (eca-chat--get-user-messages buf)))
              (expect (length messages) :to-equal 1)
              (expect (plist-get (car messages) :text)
                      :to-equal "first line\nsecond line")
              (expect (plist-get (car messages) :id) :to-equal "u1")))
        (kill-buffer buf))))

  (it "flags the message nearest to point with eca-chat-add-flag"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "first question" "u1")
            (spy-on 'eca-session :and-return-value 'session)
            (spy-on 'eca-assert-session-running)
            (spy-on 'eca-chat--add-flag)
            (goto-char (point-min))
            (search-forward "first question")
            (eca-chat-add-flag)
            (expect 'eca-chat--add-flag :to-have-been-called-with 'session "u1"))
        (kill-buffer buf)))))

(describe "eca-chat--add-flag"

  (it "rejects a flag target without prompting or sending a request"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "question" "u1")
            (eca-chat-test--render-flag buf "checkpoint" "f1" "u1")
            (spy-on 'eca-session :and-return-value 'session)
            (spy-on 'eca-assert-session-running)
            (spy-on 'read-string :and-return-value "nested")
            (spy-on 'eca-api-request-sync)
            (goto-char (eca-chat-test--block-start buf "f1"))
            (expect (eca-chat-add-flag) :to-throw 'user-error)
            (goto-char (point-min))
            (expect (eca-chat--add-flag 'session "f1") :to-throw 'user-error)
            (expect 'read-string :not :to-have-been-called)
            (expect 'eca-api-request-sync :not :to-have-been-called))
        (kill-buffer buf))))

  (it "asks for the flag name and adds it after the block"
    (with-temp-buffer
      (setq-local eca-chat--id "chat-1")
      (spy-on 'read-string :and-return-value "checkpoint")
      (spy-on 'eca-api-request-sync)
      (eca-chat--add-flag 'session "u1")
      (expect 'eca-api-request-sync
              :to-have-been-called-with
              'session :method "chat/addFlag"
              :params '(:chatId "chat-1" :contentId "u1" :text "checkpoint"))))

  (it "adds no flag without a name"
    (with-temp-buffer
      (setq-local eca-chat--id "chat-1")
      (spy-on 'read-string :and-return-value "")
      (spy-on 'eca-api-request-sync)
      (eca-chat--add-flag 'session "u1")
      (expect 'eca-api-request-sync :not :to-have-been-called))))

(describe "eca-chat--create-buffer"
  ;; Regression (#323): the buffer used to inherit `default-directory'
  ;; from whatever buffer was current, which for a new session is
  ;; the async `initialize' callback, not the caller of `eca'.
  (it "roots the buffer at the session's first workspace folder"
    (let ((session (make-eca--session :workspace-folders '("/ws" "/other")))
          buf)
      (unwind-protect
          (with-temp-buffer
            (setq default-directory "/elsewhere/")
            (setq buf (eca-chat--create-buffer session))
            (expect (buffer-local-value 'default-directory buf)
                    :to-equal "/ws/"))
        (when (buffer-live-p buf)
          (kill-buffer buf)))))

  (it "inherits default-directory when the session has no workspace folder"
    (let ((session (make-eca--session))
          buf)
      (unwind-protect
          (with-temp-buffer
            (setq default-directory "/elsewhere/")
            (setq buf (eca-chat--create-buffer session))
            (expect (buffer-local-value 'default-directory buf)
                    :to-equal "/elsewhere/"))
        (when (buffer-live-p buf)
          (kill-buffer buf))))))

(describe "eca-chat-opened"
  (it "keeps the workspace default-directory after enabling eca-chat-mode"
    (spy-on 'eca-chat--force-tab-line-update)
    (let ((session (make-eca--session :workspace-folders '("/ws")))
          registered)
      (unwind-protect
          (with-temp-buffer
            (setq default-directory "/elsewhere/")
            (eca-chat-opened session (list :chatId "chat-DIR" :title "Dir"))
            (setq registered (eca-get (eca--session-chats session) "chat-DIR"))
            (expect (buffer-local-value 'default-directory registered)
                    :to-equal "/ws/"))
        (when (buffer-live-p registered)
          (kill-buffer registered)))))

  (it "shows the load-older control for a paged server-created chat"
    (spy-on 'eca-chat--force-tab-line-update)
    (let ((session (make-eca--session))
          registered)
      (unwind-protect
          (progn
            (eca-chat-opened session
                             (list :chatId "chat-FORK" :title "Fork"
                                   :history (list :beforeCursor "cur"
                                                  :total 80)))
            (setq registered (eca-get (eca--session-chats session) "chat-FORK"))
            (with-current-buffer registered
              (expect eca-chat--history-before-cursor :to-equal "cur")
              (expect eca-chat--history-total :to-equal 80)
              (expect (eca-chat--load-older-control-region)
                      :not :to-be nil)))
        (when (buffer-live-p registered)
          (kill-buffer registered)))))

  (it "shows no load-older control without history"
    (spy-on 'eca-chat--force-tab-line-update)
    (let ((session (make-eca--session))
          registered)
      (unwind-protect
          (progn
            (eca-chat-opened session (list :chatId "chat-FULL" :title "Full"))
            (setq registered (eca-get (eca--session-chats session) "chat-FULL"))
            (with-current-buffer registered
              (expect (eca-chat--load-older-control-region) :to-be nil)))
        (when (buffer-live-p registered)
          (kill-buffer registered)))))

  ;; Regression: resuming after a restart must not replay into a stale
  ;; closed buffer left in the registry by `eca-chat-exit'.
  (it "creates a fresh buffer when the registered chat buffer is closed"
    (spy-on 'eca-chat--force-tab-line-update)
    (let* ((session (make-eca--session))
           (closed-buf (generate-new-buffer " *test-closed-chat*")))
      (unwind-protect
          (progn
            (with-current-buffer closed-buf
              (setq major-mode 'eca-chat-mode)
              (setq-local eca-chat--id "chat-AAA")
              (setq-local eca-chat--closed t))
            (setf (eca--session-chats session)
                  (eca-assoc (eca--session-chats session) "chat-AAA" closed-buf))
            (eca-chat-opened session (list :chatId "chat-AAA" :title "My chat"))
            (let ((registered (eca-get (eca--session-chats session) "chat-AAA")))
              ;; The registry now points at a brand new, live, writable buffer.
              (expect (buffer-live-p registered) :to-be-truthy)
              (expect registered :not :to-be closed-buf)
              (expect (buffer-local-value 'eca-chat--closed registered) :to-be nil)
              (expect (buffer-local-value 'eca-chat--id registered)
                      :to-equal "chat-AAA")
              ;; The stale closed buffer is cleaned up, not left lingering.
              (expect (buffer-live-p closed-buf) :to-be nil)
              (when (and (buffer-live-p registered)
                         (not (eq registered closed-buf)))
                (kill-buffer registered))))
        (when (buffer-live-p closed-buf)
          (kill-buffer closed-buf)))))

  (it "reuses the existing buffer when it is live and not closed"
    (spy-on 'eca-chat--force-tab-line-update)
    (let* ((session (make-eca--session))
           (live-buf (generate-new-buffer " *test-open-chat*")))
      (unwind-protect
          (progn
            (with-current-buffer live-buf
              (setq major-mode 'eca-chat-mode)
              (setq-local eca-chat--id "chat-BBB")
              (setq-local eca-chat--closed nil)
              (setq-local eca-chat--title "old title"))
            (setf (eca--session-chats session)
                  (eca-assoc (eca--session-chats session) "chat-BBB" live-buf))
            (eca-chat-opened session (list :chatId "chat-BBB" :title "new title"))
            (let ((registered (eca-get (eca--session-chats session) "chat-BBB")))
              ;; No duplicate buffer; the title is propagated in place.
              (expect registered :to-be live-buf)
              (expect (buffer-local-value 'eca-chat--title live-buf)
                      :to-equal "new title")))
        (when (buffer-live-p live-buf)
          (kill-buffer live-buf))))))

(describe "eca-chat--context-category-face"
  (it "maps known categories to their faces"
    (expect (eca-chat--context-category-face "System prompt")
            :to-be 'eca-chat-context-system-prompt-face)
    (expect (eca-chat--context-category-face "Rules")
            :to-be 'eca-chat-context-rules-face)
    (expect (eca-chat--context-category-face "Skills")
            :to-be 'eca-chat-context-skills-face)
    (expect (eca-chat--context-category-face "AGENTS.md")
            :to-be 'eca-chat-context-agents-face)
    (expect (eca-chat--context-category-face "Tool definitions")
            :to-be 'eca-chat-context-tool-definitions-face)
    (expect (eca-chat--context-category-face "Tool calls")
            :to-be 'eca-chat-context-tool-calls-face)
    (expect (eca-chat--context-category-face "Conversation")
            :to-be 'eca-chat-context-conversation-face))
  (it "falls back to the conversation face for unknown categories"
    (expect (eca-chat--context-category-face "Something else")
            :to-be 'eca-chat-context-conversation-face)))

(describe "eca-chat--context-bar-allocate"
  (it "gives the single cell to the largest category when tight"
    (let ((alloc (eca-chat--context-bar-allocate '(50 50) 1)))
      (expect (apply #'+ alloc) :to-equal 1)
      (expect (length alloc) :to-equal 2)))
  (it "guarantees one cell per positive category then shares the rest"
    (expect (eca-chat--context-bar-allocate '(80 20) 10) :to-equal '(7 3)))
  (it "puts every cell in the single category"
    (expect (eca-chat--context-bar-allocate '(100) 8) :to-equal '(8)))
  (it "returns all zeros when there are no tokens"
    (expect (eca-chat--context-bar-allocate '(0 0) 5) :to-equal '(0 0)))
  (it "covers the largest categories when cells < categories"
    (let ((alloc (eca-chat--context-bar-allocate '(50 50 50) 2)))
      (expect (apply #'+ alloc) :to-equal 2)
      (expect (seq-count (lambda (n) (> n 0)) alloc) :to-equal 2))))

(describe "eca-chat--context-bar"
  (it "returns nil when there is no breakdown"
    (let ((eca-chat--context-breakdown nil))
      (expect (eca-chat--context-bar) :to-be nil)))

  (it "returns nil when the breakdown has no categories"
    (let ((eca-chat--context-breakdown (list :categories [] :usedTokens 0)))
      (expect (eca-chat--context-bar) :to-be nil)))

  (it "renders a bar that totals the configured width, with no label"
    (let ((eca-chat-context-bar-width 10)
          (eca-chat--context-breakdown
           (list :categories (vector (list :name "System prompt" :tokens 50)
                                     (list :name "Conversation" :tokens 50))
                 :usedTokens 100
                 :freeTokens 900
                 :contextLimit 1000)))
      (let ((bar (eca-chat--context-bar)))
        (expect (stringp bar) :to-be t)
        ;; colored + edge + free cells always total the configured width
        (expect (length bar) :to-equal 10)
        ;; the visible bar carries no percentage/number, only blocks
        (expect (string-match-p "[0-9%]" bar) :to-be nil))))

  (it "uses a fractional block at the used/free edge for sub-cell precision"
    (let ((eca-chat-context-bar-width 10)
          (eca-chat--context-breakdown
           (list :categories (vector (list :name "System prompt" :tokens 250))
                 :usedTokens 250 :freeTokens 750 :contextLimit 1000)))
      (let ((bar (eca-chat--context-bar)))
        (expect (length bar) :to-equal 10)
        ;; 25% of 10 cells = 2.5 -> 2 full cells plus a half block
        (expect (string-match-p "[▏▎▍▌▋▊▉]" bar) :to-be-truthy))))

  (it "renders a full-width bar when the context window is unknown"
    (let ((eca-chat-context-bar-width 8)
          (eca-chat--context-breakdown
           (list :categories (vector (list :name "Conversation" :tokens 4000))
                 :usedTokens 4000)))
      (let ((bar (eca-chat--context-bar)))
        (expect (length bar) :to-equal 8)
        (expect (string-match-p "[0-9%]" bar) :to-be nil))))

  (it "colors segments with the server-provided color"
    (let ((eca-chat-context-bar-width 4)
          (eca-chat--context-breakdown
           (list :categories (vector (list :name "System prompt" :tokens 100 :color "#ff0000"))
                 :usedTokens 100 :freeTokens 0 :contextLimit 100 :freeColor "#222222")))
      (let ((bar (eca-chat--context-bar)))
        (expect (length bar) :to-equal 4)
        (expect (get-text-property 0 'face bar) :to-equal '(:foreground "#ff0000"))))))

(describe "eca-chat--context-bar-help"
  (it "lists categories with server emoji swatches, free space and the hint"
    (let* ((breakdown (list :categories (vector (list :name "System prompt" :tokens 5300 :emoji "🟦")
                                                (list :name "Conversation" :tokens 1600 :emoji "🟩"))
                            :usedTokens 6900 :freeTokens 193100 :freeEmoji "⬜" :contextLimit 200000))
           (help (eca-chat--context-bar-help breakdown 6900 193100 200000)))
      (expect help :to-match "System prompt")
      (expect help :to-match "Conversation")
      (expect help :to-match "Free space")
      (expect help :to-match "/context")
      ;; server emoji swatches correlate colors to categories
      (expect help :to-match "🟦")
      (expect help :to-match "🟩")
      (expect help :to-match "⬜")))

  (it "falls back to a colored block swatch when no emoji is provided"
    (let* ((breakdown (list :categories (vector (list :name "System prompt" :tokens 5300))
                            :usedTokens 5300 :freeTokens 194700 :contextLimit 200000))
           (help (eca-chat--context-bar-help breakdown 5300 194700 200000)))
      (expect help :to-match "█"))))

(describe "eca-chat--context-category-color"
  (it "prefers the server-provided color"
    (expect (eca-chat--context-category-color (list :name "Rules" :color "#abcdef"))
            :to-equal "#abcdef"))
  (it "falls back to a string color when the server sent none"
    (expect (stringp (eca-chat--context-category-color (list :name "Conversation")))
            :to-be t)))

(describe "eca-chat--context-bar-pixels"
  (it "renders pixel-width background-colored segments"
    (let ((bar (eca-chat--context-bar-pixels
                (list (list :name "System prompt" :tokens 100 :color "#ff0000"))
                (list :freeColor "#222222")
                16 0.5)))
      (expect (stringp bar) :to-be t)
      ;; the first segment is a pixel-width space colored via :background
      (expect (car (get-text-property 0 'display bar)) :to-be 'space)
      (expect (get-text-property 0 'face bar) :to-equal '(:background "#ff0000")))))

(describe "eca-chat--string-pixel-width"
  (it "returns 0 for the empty string"
    (expect (eca-chat--string-pixel-width "") :to-equal 0))

  (it "honors pixel-width display specs instead of counting chars"
    (unless (fboundp 'string-pixel-width)
      (buttercup-skip "string-pixel-width not available"))
    ;; A single space carrying a 40px display width must measure ~40, not
    ;; 1 (its `length').  Counting it as 1 char is what pushed the :usage
    ;; and :trust mode-line segments off the right edge once the context
    ;; bar started emitting pixel-width spaces.
    (let ((s (propertize " " 'display (list 'space :width (list 40)))))
      (expect (length s) :to-equal 1)
      (expect (eca-chat--string-pixel-width s) :to-equal 40)))

  (it "measures a pixel context-bar wider than its char length"
    (unless (fboundp 'string-pixel-width)
      (buttercup-skip "string-pixel-width not available"))
    (let ((bar (eca-chat--context-bar-pixels
                (list (list :name "System prompt" :tokens 100 :color "#ff0000"))
                (list :freeColor "#222222")
                16 0.5)))
      (expect (> (eca-chat--string-pixel-width bar) (length bar)) :to-be t))))

(describe "eca-chat context-bar compaction marker"
  (it "keeps the pixel-bar total width when the marker is overlaid"
    (unless (fboundp 'string-pixel-width)
      (buttercup-skip "string-pixel-width not available"))
    (let* ((cats (list (list :name "System prompt" :tokens 100 :color "#ff0000")))
           (bd (list :freeColor "#222222"))
           (plain (eca-chat--context-bar-pixels cats bd 16 0.5))
           (marked (eca-chat--context-bar-pixels cats bd 16 0.5 0.75)))
      (expect (eca-chat--string-pixel-width marked)
              :to-equal (eca-chat--string-pixel-width plain))))

  (it "draws the marker glyph on the terminal bar without changing length"
    (let* ((cats (list (list :name "System prompt" :tokens 100 :color "#ff0000")))
           (bd (list :freeColor "#222222"))
           (plain (eca-chat--context-bar-chars cats bd 8 1.0))
           (marked (eca-chat--context-bar-chars cats bd 8 1.0 0.5)))
      (expect (length marked) :to-equal (length plain))
      (expect (string-match-p "│" marked) :to-be-truthy)))

  (it "notes the auto-compaction threshold in the tooltip"
    (let* ((breakdown (list :categories (vector (list :name "System prompt" :tokens 5300 :emoji "🟦"))
                            :usedTokens 5300 :freeTokens 194700 :contextLimit 200000))
           (help (eca-chat--context-bar-help breakdown 5300 194700 200000 75)))
      (expect help :to-match "Auto-compaction at 75%"))))

;; ---------------------------------------------------------------------------
;; Mode-line layout in narrow windows (#341)
;; ---------------------------------------------------------------------------

(describe "eca-chat--mode-line-elide-start"
  (before-each
    ;; One pixel per column, as on terminals.
    (spy-on 'eca-chat--mode-line-pixel-width :and-call-fake #'string-width))

  (it "keeps a string that fits"
    (expect (eca-chat--mode-line-elide-start "abcdef" 6) :to-equal 0))

  (it "elides the fewest first chars, keeping the end"
    (expect (eca-chat--mode-line-elided
             "abcdefghij" (eca-chat--mode-line-elide-start "abcdefghij" 5))
            :to-equal "…ghij"))

  (it "keeps the properties of the kept end, e.g. a button keymap"
    (let* ((string (concat "abcdef" (propertize "[+]" 'local-map 'map)))
           (elided (eca-chat--mode-line-elided
                    string (eca-chat--mode-line-elide-start string 5))))
      (expect elided :to-equal "…f[+]")
      (expect (get-text-property 4 'local-map elided) :to-be 'map)))

  (it "drops the whole string when not even the ellipsis fits"
    (expect (eca-chat--mode-line-elided
             "abc" (eca-chat--mode-line-elide-start "abc" 0))
            :to-equal "")))

(describe "eca-chat--mode-line-string in narrow windows"
  :var (session width)
  (before-each
    ;; Outside the home dir, as projects on Windows, where Emacs
    ;; defaults HOME to %APPDATA%, so it isn't abbreviated to ~.
    (setq session (make-eca--session
                   :workspace-folders (list "/srv/source/repos/my-project"))
          width 30)
    ;; One pixel per column, as on terminals.
    (spy-on 'eca-chat--mode-line-pixel-width :and-call-fake #'string-width)
    (spy-on 'eca-chat--mode-line-available-width
            :and-call-fake (lambda () width)))

  (cl-flet ((mode-line (right)
              (with-temp-buffer
                (setq-local eca-chat--selected-trust nil)
                (let ((eca-chat-trust-off-symbol "T")
                      (eca-chat-trust-off-symbol-tty "T")
                      (eca-chat-mode-line-format
                       `(:workspace-folders :add-workspace-button
                         :spacer ,right :trust)))
                  (eca-chat--mode-line-string session)))))

    (it "elides the start of the workspace folders to keep :trust visible"
      (unless (fboundp 'string-pixel-width)
        (buttercup-skip "string-pixel-width not available"))
      (let ((line (mode-line "usage ")))
        (expect (substring-no-properties line)
                :to-equal "…/repos/my-project [+] usage T")
        ;; The right side stays flush right.
        (expect (get-text-property 22 'display line)
                :to-equal '((space :align-to (- right (7)))))))

    (it "elides the start of the right side when it does not fit alone"
      (unless (fboundp 'string-pixel-width)
        (buttercup-skip "string-pixel-width not available"))
      (setq width 10)
      (let ((line (mode-line "tokens 45.2K ")))
        (expect (substring-no-properties line) :to-equal " …s 45.2K T")
        (expect (get-text-property 0 'display line)
                :to-equal '((space :align-to (- right (10)))))))

    (it "keeps both sides whole when they fit"
      (unless (fboundp 'string-pixel-width)
        (buttercup-skip "string-pixel-width not available"))
      (setq width 80)
      (expect (substring-no-properties (mode-line "usage "))
              :to-equal "/srv/source/repos/my-project [+] usage T"))

    (it "reuses the layout until the window width or the theme changes"
      (unless (fboundp 'string-pixel-width)
        (buttercup-skip "string-pixel-width not available"))
      (with-temp-buffer
        (setq-local eca-chat--selected-trust nil)
        (let ((eca-chat-trust-off-symbol "T")
              (eca-chat-trust-off-symbol-tty "T")
              (eca-chat-mode-line-format
               '(:workspace-folders :add-workspace-button
                 :spacer "usage " :trust)))
          (eca-chat--mode-line-string session)
          (let ((measures (spy-calls-count 'eca-chat--mode-line-pixel-width)))
            (eca-chat--mode-line-string session)
            (expect (spy-calls-count 'eca-chat--mode-line-pixel-width)
                    :to-equal measures)
            (setq width 80)
            (expect (substring-no-properties
                     (eca-chat--mode-line-string session))
                    :to-equal "/srv/source/repos/my-project [+] usage T")
            (setq measures (spy-calls-count 'eca-chat--mode-line-pixel-width))
            (expect measures :to-be-greater-than 0)
            (spy-on 'eca-chat--update-expandable-block-faces)
            (spy-on 'eca-table-update-faces)
            (spy-on 'eca-chat--refresh-welcome-logos)
            (eca-chat--refresh-theme-faces)
            (eca-chat--mode-line-string session)
            (expect (spy-calls-count 'eca-chat--mode-line-pixel-width)
                    :to-be-greater-than measures)))))))

;; ---------------------------------------------------------------------------
;; eca-chat--display-buffer
;; ---------------------------------------------------------------------------

(describe "eca-chat--display-buffer"

  (it "uses the selected window when no side is configured"
    (eca-chat-test--with-display-buffers (source chat)
      (let ((window (selected-window))
            (eca-chat-window-side nil)
            (eca-chat-use-side-window t)
            (eca-chat-focus-on-open t))
        (set-window-buffer window source)
        (expect (eca-chat--display-buffer chat) :to-be window)
        (expect (window-buffer window) :to-be chat)
        (expect (length (window-list)) :to-equal 1)
        (expect (window-dedicated-p window) :to-be nil)
        (expect (window-parameter window 'window-side) :to-be nil))))

  (it "overrides display rules that would create another window"
    (eca-chat-test--with-display-buffers (source chat)
      (let* ((window (selected-window))
             (display-buffer-alist
              `((,(regexp-quote (buffer-name chat))
                 (display-buffer-pop-up-window)
                 (inhibit-same-window . t))))
             (display-buffer-overriding-action
              '((display-buffer-pop-up-window)
                (inhibit-same-window . t)))
             (eca-chat-window-side nil)
             (eca-chat-focus-on-open nil))
        (set-window-buffer window source)
        (expect (eca-chat--display-buffer chat) :to-be window)
        (expect (window-buffer window) :to-be chat)
        (expect (length (window-list)) :to-equal 1))))

  (it "does not split when the selected window is dedicated"
    (eca-chat-test--with-display-buffers (source chat)
      (let ((window (selected-window))
            (eca-chat-window-side nil))
        (set-window-buffer window source)
        (set-window-dedicated-p window 'side)
        (unwind-protect
            (progn
              (expect (eca-chat--display-buffer chat)
                      :to-throw 'user-error)
              (expect (window-buffer window) :to-be source)
              (expect (length (window-list)) :to-equal 1))
          (set-window-dedicated-p window nil)))))

  (it "does not split when the selected window is a minibuffer"
    (eca-chat-test--with-display-buffers (source chat)
      (let ((window (selected-window))
            (eca-chat-window-side nil))
        (set-window-buffer window source)
        (spy-on 'window-minibuffer-p :and-return-value t)
        (expect (eca-chat--display-buffer chat) :to-throw 'user-error)
        (expect (window-buffer window) :to-be source)
        (expect (length (window-list)) :to-equal 1))))

  (it "opens a new chat in the selected window instead of another chat window"
    (eca-chat-test--with-display-buffers (source visible-chat new-chat)
      (let* ((selected (selected-window))
             (chat-window (split-window selected nil 'below))
             (eca-chat-window-side nil)
             (eca-chat-use-side-window nil)
             (eca-chat-focus-on-open t))
        (set-window-buffer selected source)
        (set-window-buffer chat-window visible-chat)
        (with-current-buffer visible-chat
          (setq-local eca-chat--id "visible-chat"))
        (select-window selected)
        (expect (eca-chat--display-buffer new-chat) :to-be selected)
        (expect (window-buffer selected) :to-be new-chat)
        (expect (window-buffer chat-window) :to-be visible-chat)
        (expect (length (window-list)) :to-equal 2))))

  (it "keeps an already visible chat in its existing window"
    (eca-chat-test--with-display-buffers (source chat)
      (let* ((selected (selected-window))
             (chat-window (split-window selected nil 'below))
             (eca-chat-window-side nil)
             (eca-chat-focus-on-open nil))
        (set-window-buffer selected source)
        (set-window-buffer chat-window chat)
        (select-window selected)
        (expect (eca-chat--display-buffer chat) :to-be chat-window)
        (expect (selected-window) :to-be selected)
        (setq eca-chat-focus-on-open t)
        (expect (eca-chat--display-buffer chat) :to-be chat-window)
        (expect (selected-window) :to-be chat-window))))

  (it "restores the previous buffer when the chat is toggled"
    (eca-chat-test--with-display-buffers (source chat)
      (let ((window (selected-window))
            (eca-chat-window-side nil)
            (eca-chat-focus-on-open t))
        (set-window-buffer window source)
        (spy-on 'eca-session :and-return-value 'session)
        (spy-on 'eca-assert-session-running)
        (spy-on 'eca-chat--get-last-buffer :and-return-value chat)
        (eca-chat--display-buffer chat)
        (expect (window-buffer window) :to-be chat)
        (eca-chat-toggle-window)
        (expect (window-buffer window) :to-be source)
        (eca-chat-toggle-window)
        (expect (window-buffer window) :to-be chat)
        (expect (length (window-list)) :to-equal 1))))

  (it "uses a dedicated side window when a side is configured"
    (eca-chat-test--with-display-buffers (source chat)
      (set-window-buffer (selected-window) source)
      (let ((eca-chat-window-side 'right)
            (eca-chat-use-side-window t)
            (eca-chat-focus-on-open nil))
        (let ((window (eca-chat--display-buffer chat)))
          (expect (window-buffer window) :to-be chat)
          (expect (window-parameter window 'window-side) :to-be 'right)
          (expect (window-dedicated-p window) :to-be 'side)))))

  (it "reuses the selected chat window when the chat is visible twice"
    (eca-chat-test--with-display-buffers (visible-chat new-chat)
      (let* ((selected (selected-window))
             (other-window (split-window selected nil 'below))
             (eca-chat-window-side 'right)
             (eca-chat-use-side-window t)
             (eca-chat-focus-on-open nil))
        (set-window-buffer selected visible-chat)
        (set-window-buffer other-window visible-chat)
        (with-current-buffer visible-chat
          (setq-local eca-chat--id "visible-chat"))
        (select-window selected)
        (expect (eca-chat--display-buffer new-chat) :to-be selected)
        (expect (selected-window) :to-be selected)
        (expect (window-buffer selected) :to-be new-chat)
        (expect (window-buffer other-window) :to-be visible-chat)
        (expect (length (window-list)) :to-equal 2))))

  (it "reuses another visible chat window in side-based modes"
    (eca-chat-test--with-display-buffers (source visible-chat new-chat)
      (let* ((selected (selected-window))
             (chat-window (split-window selected nil 'below))
             (eca-chat-window-side 'right)
             (eca-chat-use-side-window t)
             (eca-chat-focus-on-open nil))
        (set-window-buffer selected source)
        (set-window-buffer chat-window visible-chat)
        (with-current-buffer visible-chat
          (setq-local eca-chat--id "visible-chat"))
        (expect (eca-chat--display-buffer new-chat) :to-be chat-window)
        (expect (window-buffer chat-window) :to-be new-chat)
        (expect (length (window-list)) :to-equal 2))))

  (it "uses a regular directional window when side windows are disabled"
    (eca-chat-test--with-display-buffers (source chat)
      (let ((selected (selected-window))
            (eca-chat-window-side 'right)
            (eca-chat-use-side-window nil)
            (eca-chat-focus-on-open nil))
        (set-window-buffer selected source)
        (let ((window (eca-chat--display-buffer chat)))
          (expect window :not :to-be selected)
          (expect (window-buffer window) :to-be chat)
          (expect (window-parameter window 'window-side) :to-be nil)
          (expect (window-dedicated-p window) :to-be nil)
          (expect (length (window-list)) :to-equal 2))))))

;; ---------------------------------------------------------------------------
;; eca-chat--select-window
;; ---------------------------------------------------------------------------

(describe "eca-chat--select-window"

  (it "selects the window already showing the chat buffer"
    (let ((buf (generate-new-buffer " *test-chat-select-window*")))
      (unwind-protect
          (progn
            (set-window-buffer (selected-window) buf)
            (with-current-buffer buf
              (eca-chat--select-window))
            (expect (window-buffer (selected-window)) :to-be buf))
        (kill-buffer buf))))

  (it "displays and selects the chat buffer when not visible (#266)"
    (let ((buf (generate-new-buffer " *test-chat-select-window*")))
      (unwind-protect
          (progn
            (delete-other-windows)
            (expect (get-buffer-window buf) :to-be nil)
            (with-current-buffer buf
              (eca-chat--select-window))
            (expect (window-buffer (selected-window)) :to-be buf))
        (progn
          (when-let* ((win (get-buffer-window buf)))
            (when (window-parent win)
              (delete-window win)))
          (kill-buffer buf))))))

(describe "eca-chat subagent elapsed time"
  (it "keeps elapsed tracking isolated when another chat finishes"
    (spy-on 'eca-chat--force-tab-line-update)
    (let ((session (make-eca--session))
          chat-a chat-b)
      (unwind-protect
          (progn
            (eca-chat-opened session '(:chatId "chat-A" :title "A"))
            (eca-chat-opened session '(:chatId "chat-B" :title "B"))
            (setq chat-a (eca-get (eca--session-chats session) "chat-A")
                  chat-b (eca-get (eca--session-chats session) "chat-B"))
            (with-current-buffer chat-a
              (puthash "subagent-tool-call" (current-time)
                       eca-chat--tool-call-elapsed-times))
            (with-current-buffer chat-b
              (eca-chat--tool-call-elapsed-stop-all))
            (with-current-buffer chat-a
              (expect (gethash "subagent-tool-call"
                               eca-chat--tool-call-elapsed-times)
                      :to-be-truthy)))
        (dolist (buffer (list chat-a chat-b))
          (when (buffer-live-p buffer)
            (with-current-buffer buffer
              (setq-local eca-chat--closed t))
            (kill-buffer buffer)))))))

;; ---------------------------------------------------------------------------
;; eca-chat-mode-map TAB bindings
;; ---------------------------------------------------------------------------

(describe "eca-chat-mode-map TAB bindings"

  (it "binds TAB to eca-chat--key-pressed-tab"
    (expect (lookup-key eca-chat-mode-map (kbd "TAB"))
            :to-be #'eca-chat--key-pressed-tab))

  ;; Binding raw <tab> would block the <tab> -> TAB key translation in
  ;; GUI frames and shadow completion UIs' TAB bindings (corfu-map).
  ;; lookup-key follows the parent map, so this also catches a future
  ;; <tab> binding inherited from markdown-mode-map.  See #281.
  (it "does not bind the raw <tab> event (#281)"
    (expect (lookup-key eca-chat-mode-map (kbd "<tab>")) :to-be nil)))

;; ---------------------------------------------------------------------------
;; eca-chat-mode-map RET bindings
;; ---------------------------------------------------------------------------

(describe "eca-chat-mode-map RET bindings"

  (it "binds RET to eca-chat--key-pressed-return"
    (expect (lookup-key eca-chat-mode-map (kbd "RET"))
            :to-be #'eca-chat--key-pressed-return))

  ;; Binding raw <return> would block the <return> -> RET key translation
  ;; in GUI frames, so transient/overriding keymaps binding only "RET"
  ;; (e.g. embark-file-map) would never receive Enter.  lookup-key follows
  ;; the parent map, so this also catches a future <return> binding
  ;; inherited from markdown-mode-map.
  (it "does not bind the raw <return> event"
    (expect (lookup-key eca-chat-mode-map (kbd "<return>")) :to-be nil))

  ;; Modified Enter chords are unaffected: they are distinct events with
  ;; no ASCII equivalent, so they must stay bound as function keys.
  (it "still binds the modified <return> chords"
    (expect (lookup-key eca-chat-mode-map (kbd "S-<return>"))
            :to-be #'eca-chat--key-pressed-newline)
    (expect (lookup-key eca-chat-mode-map (kbd "C-<return>"))
            :to-be #'eca-chat--key-pressed-queue))

  ;; Under evil, state bindings beat the mode map and `eca-chat-mode-map'
  ;; inherits the ones evil-collection sets on `markdown-mode-map', so RET
  ;; in normal state ran `markdown-do', which inserts a GFM checkbox when
  ;; point is not on a link (e.g. next to a question option).  Remapping
  ;; catches it whichever keymap resolved RET; evil is not available in
  ;; CI, so the state map is simulated with an emulation map.
  (it "remaps markdown-do to eca-chat--key-pressed-return"
    (expect (lookup-key eca-chat-mode-map [remap markdown-do])
            :to-be #'eca-chat--key-pressed-return))

  (it "redirects RET bound to markdown-do by a higher precedence keymap"
    (with-temp-buffer
      (use-local-map eca-chat-mode-map)
      (let* ((state-map (make-sparse-keymap))
             (emulation-mode-map-alists
              (cons (list (cons t state-map)) emulation-mode-map-alists)))
        (define-key state-map (kbd "RET") #'markdown-do)
        (expect (key-binding (kbd "RET") nil t) :to-be #'markdown-do)
        (expect (key-binding (kbd "RET")) :to-be #'eca-chat--key-pressed-return)))))

;; ---------------------------------------------------------------------------
;; Expandable block label keymap
;; ---------------------------------------------------------------------------

(defun eca-chat-test--expandable-label-keymap ()
  "Render an expandable block and return the label's `keymap' property."
  (with-temp-buffer
    (let ((eca-chat-expandable--id->ov (make-hash-table :test 'equal)))
      (eca-chat--insert-expandable-block "test-id" "Label" "content" "" "" ""))
    (get-text-property (point-min) 'keymap)))

(describe "expandable block label keymap"

  (it "binds TAB and RET to the toggle"
    (let ((km (eca-chat-test--expandable-label-keymap)))
      (expect (functionp (lookup-key km (kbd "TAB"))) :to-be t)
      (expect (functionp (lookup-key km (kbd "RET"))) :to-be t)))

  ;; The label keymap comes from a `keymap' text property, which outranks
  ;; the mode map, so binding the raw events here would block the
  ;; <tab> -> TAB and <return> -> RET translations while point is on a
  ;; label and shadow any layered keymap binding only TAB/RET.
  (it "does not bind the raw <tab> or <return> events"
    (let ((km (eca-chat-test--expandable-label-keymap)))
      (expect (lookup-key km (kbd "<tab>")) :to-be nil)
      (expect (lookup-key km (kbd "<return>")) :to-be nil))))

;; ---------------------------------------------------------------------------
;; Streaming expandable block content (#337)
;; ---------------------------------------------------------------------------

(defun eca-chat-test--render-assistant (session buf content &optional parent-id)
  "Render assistant CONTENT of SESSION in BUF, nested under PARENT-ID."
  (eca-chat--render-content session buf "assistant" content nil parent-id))

(defun eca-chat-test--stream-reasoning (session buf id chunks &optional parent-id)
  "Stream reasoning block ID of SESSION in BUF as CHUNKS under PARENT-ID."
  (eca-chat-test--render-assistant
   session buf (list :type "reasonStarted" :id id) parent-id)
  (dolist (chunk chunks)
    (eca-chat-test--render-assistant
     session buf (list :type "reasonText" :id id :text chunk) parent-id)))

(defun eca-chat-test--subagent-block (id)
  "Render the collapsed subagent tool call block ID in the current buffer."
  (eca-chat--tool-call-subagent-details
   id (list :agent "test-agent" :task "task")
   "Calling subagent" nil nil
   eca-chat-mcp-tool-call-loading-symbol nil
   (list :type "subagent" :model "test-model")))

(defun eca-chat-test--block-ov-content (id)
  "Return the content overlay of the expandable block ID."
  (overlay-get (eca-chat--get-expandable-content id)
               'eca-chat--expandable-content-ov-content))

(defun eca-chat-test--block-text (id)
  "Return the `eca-chat--expandable-text' of the expandable block ID."
  (overlay-get (eca-chat-test--block-ov-content id)
               'eca-chat--expandable-content-content))

(defun eca-chat-test--block-shown (id)
  "Return the text shown in the content area of the expandable block ID."
  (let ((ov (eca-chat-test--block-ov-content id)))
    (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))))

(defun eca-chat-test--block-line-prefix (id string)
  "Return the `line-prefix' of STRING in the content of block ID.
The prefix is returned without its text properties."
  (let* ((ov (eca-chat-test--block-ov-content id))
         (pos (+ (overlay-start ov)
                 (string-search string (eca-chat-test--block-shown id)))))
    (substring-no-properties (get-text-property pos 'line-prefix))))

(describe "eca-chat--expandable-text"

  (it "starts empty"
    (let ((text (eca-chat--expandable-text-create)))
      (expect (eca-chat--expandable-text-empty-p text) :to-be-truthy)
      (expect (eca-chat--expandable-text-string text) :to-equal "")))

  (it "joins the appended chunks once, when the string is needed"
    (let ((text (eca-chat--expandable-text-create "a")))
      (dolist (chunk '("b" "" nil "c"))
        (eca-chat--expandable-text-append text chunk))
      ;; Appending only queues the non-empty chunks.
      (expect (eca-chat--expandable-text-joined text) :to-equal "a")
      (expect (eca-chat--expandable-text-pending text) :to-equal '("c" "b"))
      (expect (eca-chat--expandable-text-empty-p text) :not :to-be-truthy)
      (expect (eca-chat--expandable-text-string text) :to-equal "abc")
      (expect (eca-chat--expandable-text-pending text) :to-be nil)
      (expect (eca-chat--expandable-text-string text) :to-equal "abc")))

  (it "keeps the whole text length without joining the chunks"
    (let ((text (eca-chat--expandable-text-create "abc")))
      (expect (eca-chat--expandable-text-length text) :to-equal 3)
      (dolist (chunk '("de" "" nil "fgh"))
        (eca-chat--expandable-text-append text chunk))
      (expect (eca-chat--expandable-text-length text) :to-equal 8)
      (expect (eca-chat--expandable-text-joined text) :to-equal "abc")
      (eca-chat--expandable-text-replace text "z")
      (expect (eca-chat--expandable-text-length text) :to-equal 1)
      (eca-chat--expandable-text-replace text nil)
      (expect (eca-chat--expandable-text-length text) :to-equal 0)
      (expect (eca-chat--expandable-text-length (eca-chat--expandable-text-create))
              :to-equal 0)))

  (it "drops the queued chunks on replace"
    (let ((text (eca-chat--expandable-text-create "a")))
      (eca-chat--expandable-text-append text "b")
      (eca-chat--expandable-text-replace text "z")
      (expect (eca-chat--expandable-text-string text) :to-equal "z")
      (eca-chat--expandable-text-replace text nil)
      (expect (eca-chat--expandable-text-empty-p text) :to-be-truthy))))

(describe "streaming expandable block content (#337)"

  (it "removes the rendered children of a block through the id table"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat-test--stream-reasoning session buf "r1" '("Nested") "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (let ((child (eca-chat--get-expandable-content "r1")))
              (expect child :to-be-truthy)
              ;; A scan of the buffer overlays, which grow with the
              ;; chat, would find nothing to remove here.
              (spy-on 'overlays-in :and-return-value nil)
              (eca-chat--destroy-nested-blocks "sub-1")
              (expect (overlay-buffer child) :to-be nil)
              (expect (gethash "r1" eca-chat-expandable--id->ov) :to-be nil)))
        (kill-buffer buf))))

  (it "renders the children again when their collapsed parent reopens"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat-test--stream-reasoning session buf "r1" '("Nested") "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat--expandable-content-toggle "sub-1" t t)
            (expect (gethash "r1" eca-chat-expandable--id->ov) :to-be nil)
            (expect (buffer-string) :not :to-match "Thinking")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (expect (eca-chat--get-expandable-content "r1") :to-be-truthy)
            (expect (buffer-string) :to-match "Thinking"))
        (kill-buffer buf))))

  (it "keeps the stored icons while the label face stays the same"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Let me "))
            (let* ((ov (eca-chat--get-expandable-content "r1"))
                   (icon (overlay-get ov 'eca-chat--expandable-content-open-icon)))
              (eca-chat-test--render-assistant
               session buf (list :type "reasonText" :id "r1" :text "think."))
              ;; Storing a new, equal icon on each chunk would be an
              ;; overlay change, making redisplay redo the layout.
              (expect (overlay-get ov 'eca-chat--expandable-content-open-icon)
                      :to-be icon)
              (eca-chat--update-expandable-content
               "r1" (propertize "Failed" 'font-lock-face 'error) "" t)
              (let ((new-icon (overlay-get ov 'eca-chat--expandable-content-open-icon)))
                (expect new-icon :not :to-be icon)
                (expect (eca-chat-test--bar-face new-icon) :to-be 'error))))
        (kill-buffer buf))))

  (it "queues the chunks of a collapsed block, leaving the buffer alone"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (chunks (mapcar (lambda (i) (format "step %d. " i))
                          (number-sequence 1 50))))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Let me "))
            (let ((tick (buffer-chars-modified-tick)))
              (dolist (chunk chunks)
                (eca-chat-test--render-assistant
                 session buf (list :type "reasonText" :id "r1" :text chunk)))
              ;; The label is up to date and the collapsed text is not
              ;; in the buffer, so streaming does not modify it.
              (expect (buffer-chars-modified-tick) :to-equal tick))
            ;; Each chunk was queued instead of concatenated to the
            ;; whole content, which made long thinking quadratic.
            (let ((text (eca-chat-test--block-text "r1")))
              (expect (length (eca-chat--expandable-text-pending text))
                      :to-equal 51)
              (expect (eca-chat--expandable-text-joined text) :to-equal ""))
            (eca-chat-test--render-assistant
             session buf (list :type "reasonFinished" :id "r1" :totalTimeMs 1200))
            (expect (buffer-string) :to-match "Thought")
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--block-shown "r1")
                    :to-equal (concat (apply #'concat "Let me " chunks) "\n"))
            ;; Joined once into a plain string: the indent only goes on
            ;; the copy inserted in the buffer.
            (let ((text (eca-chat-test--block-text "r1")))
              (expect (eca-chat--expandable-text-pending text) :to-be nil)
              (expect (object-intervals (eca-chat--expandable-text-joined text))
                      :to-be nil))
            (expect (eca-chat-test--block-line-prefix "r1" "step 50.")
                    :to-equal "▍  "))
        (kill-buffer buf))))

  (it "inserts the chunks of an expanded block as they stream"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Hmm."))
            (eca-chat--expandable-content-toggle "r1" t nil)
            (dolist (chunk '(" Let me" " check" " the specs."))
              (eca-chat-test--render-assistant
               session buf (list :type "reasonText" :id "r1" :text chunk)))
            ;; Inside the body, not after the line closing it.
            (expect (eca-chat-test--block-shown "r1")
                    :to-equal "Hmm. Let me check the specs.\n")
            ;; Streamed text is indented, the indent painted with the
            ;; block face.
            (let* ((ov (eca-chat-test--block-ov-content "r1"))
                   (pos (+ (overlay-start ov)
                           (string-search "check" (eca-chat-test--block-shown "r1"))))
                   (prefix (get-text-property pos 'line-prefix)))
              (expect (substring-no-properties prefix) :to-equal "▍  ")
              (expect (overlay-get ov 'face)
                      :to-be (eca-chat--expandable-tint-face 'eca-chat-reason-label-face))
              (expect (memq (overlay-get ov 'face)
                            (ensure-list (get-text-property 0 'face prefix)))
                      :to-be-truthy))
            ;; Collapsing and expanding again shows the same text.
            (eca-chat--expandable-content-toggle "r1" t t)
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--block-shown "r1")
                    :to-equal "Hmm. Let me check the specs.\n"))
        (kill-buffer buf))))

  (it "keeps the line breaks of content streamed in an open block"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Zero."))
            (eca-chat--expandable-content-toggle "r1" t nil)
            (dolist (chunk '(" First line\n" "Second line"))
              (eca-chat-test--render-assistant
               session buf (list :type "reasonText" :id "r1" :text chunk)))
            (expect (eca-chat-test--block-shown "r1")
                    :to-equal "Zero. First line\nSecond line\n")
            (eca-chat--expandable-content-toggle "r1" t t)
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--block-shown "r1")
                    :to-equal "Zero. First line\nSecond line\n")
            ;; Content ending in newlines shows them, without a closing line.
            (eca-chat-test--render-assistant
             session buf (list :type "reasonText" :id "r1" :text "\n\n"))
            (expect (eca-chat-test--block-shown "r1")
                    :to-equal "Zero. First line\nSecond line\n\n")
            (eca-chat-test--render-assistant-text session buf "After.")
            (expect (eca-chat-test--history-text buf)
                    :to-equal "Thinking...\nZero. First line\nSecond line\n\n\nAfter.\n\n")
            (eca-chat--expandable-content-toggle "r1" t t)
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--history-text buf)
                    :to-equal "Thinking...\nZero. First line\nSecond line\n\n\nAfter.\n\n"))
        (kill-buffer buf))))

  (it "renders nested blocks an empty line apart, the first one under the label"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (label (lambda (text)
                   (propertize text 'font-lock-face 'eca-chat-reason-label-face))))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--add-expandable-content "p" (funcall label "Parent") "")
            (eca-chat--add-expandable-content "c1" (funcall label "One") "body" "p")
            (eca-chat--add-expandable-content "c2" (funcall label "Two") "" "p")
            (eca-chat--expandable-content-toggle "p" t nil)
            (expect (eca-chat-test--block-shown "p") :to-equal "One\n\nTwo\n\n")
            ;; Rendered in the open parent, and after its text.
            (eca-chat--update-expandable-content "p" nil "Done" t)
            (eca-chat--add-expandable-content "c3" (funcall label "Three") "" "p")
            (expect (eca-chat-test--block-shown "p")
                    :to-equal "One\n\nTwo\n\nDone\n\nThree\n\n")
            ;; Opening a child keeps the empty line closing it.
            (eca-chat--expandable-content-toggle "c1" t nil)
            (expect (eca-chat-test--block-shown "p")
                    :to-equal "One\nbody\n\nTwo\n\nDone\n\nThree\n\n")
            (eca-chat--expandable-content-toggle "p" t t)
            (eca-chat--expandable-content-toggle "p" t nil)
            (expect (eca-chat-test--block-shown "p")
                    :to-equal "One\n\nTwo\n\nDone\n\nThree\n\n")
            (expect (eca-chat-test--history-text buf)
                    :to-equal "Parent\nOne\n\nTwo\n\nDone\n\nThree\n\n\n"))
        (kill-buffer buf))))

  (it "replaces the queued chunks when updated without appending"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("old " "text"))
            (eca-chat--update-expandable-content "r1" nil "new text")
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--block-shown "r1") :to-equal "new text\n"))
        (kill-buffer buf))))

  (it "queues nested reasoning while its subagent block is collapsed"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat-test--stream-reasoning
             session buf "r1" '("alpha " "beta " "gamma") "sub-1")
            ;; The child is only a spec of the collapsed parent so far.
            (expect (eca-chat--get-expandable-content "r1") :to-be nil)
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--block-shown "r1")
                    :to-equal "alpha beta gamma\n")
            ;; Its lines start with the bar of the subagent, then its own.
            (expect (eca-chat-test--block-line-prefix "r1" "gamma")
                    :to-equal "▍  ▍  "))
        (kill-buffer buf))))

  (it "keeps the text streamed in a nested block across parent toggles"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            ;; Rendered in the expanded parent: streamed to the block.
            (eca-chat-test--stream-reasoning
             session buf "r1" '("one " "two") "sub-1")
            ;; Collapsing the parent drops the block, keeping its spec.
            (eca-chat--expandable-content-toggle "sub-1" t t)
            (expect (eca-chat--get-expandable-content "r1") :to-be nil)
            (eca-chat-test--render-assistant
             session buf (list :type "reasonText" :id "r1" :text " three") "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--block-shown "r1")
                    :to-equal "one two three\n"))
        (kill-buffer buf))))

  (it "keeps subagent text around nested blocks in order"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (dolist (chunk '("Looking " "around."))
              (eca-chat-test--render-assistant
               session buf (list :type "text" :text chunk) "sub-1"))
            (eca-chat-test--stream-reasoning
             session buf "r1" '("hidden thought") "sub-1")
            (eca-chat-test--render-assistant
             session buf (list :type "text" :text "Done looking.") "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (let* ((shown (eca-chat-test--block-shown "sub-1"))
                   (before (string-search "Looking around." shown))
                   (child (string-search "Thinking..." shown))
                   (after (string-search "Done looking." shown)))
              (expect (and before child after (< before child after))
                      :to-be-truthy)
              ;; The nested block stays collapsed.
              (expect (string-search "hidden thought" shown) :to-be nil))
            ;; An empty line, along the bar of the subagent, on each side.
            (expect (eca-chat-test--block-shown "sub-1")
                    :to-match "Looking around\\.\n\nThinking\\.\\.\\.\n\nDone looking\\.\n\\'")
            (expect (eca-chat-test--block-line-prefix "sub-1" "\nThinking")
                    :to-equal "▍  ")
            (expect (eca-chat-test--block-line-prefix "sub-1" "Looking around.")
                    :to-equal "▍  ")
            (expect (eca-chat-test--block-line-prefix "sub-1" "Done looking.")
                    :to-equal "▍  "))
        (kill-buffer buf)))))

(defun eca-chat-test--block-no-fontify-p (id string)
  "Return the `eca-no-fontify' property of STRING in block ID."
  (let ((ov (eca-chat-test--block-ov-content id)))
    (get-text-property (+ (overlay-start ov)
                          (string-search string (eca-chat-test--block-shown id)))
                       'eca-no-fontify)))

(describe "eca-chat-expandable-block-fontify-max-length"

  (it "fontifies all block content when nil"
    (let ((buf (eca-chat-test--make-render-buffer))
          (eca-chat-expandable-block-fontify-max-length nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--add-expandable-content "t1" "Tool" (make-string 100 ?x))
            (eca-chat--expandable-content-toggle "t1" t nil)
            (expect (eca-chat-test--block-no-fontify-p "t1" "xxx") :to-be nil))
        (kill-buffer buf))))

  (it "skips fontification of content longer than the max on toggle"
    (let ((buf (eca-chat-test--make-render-buffer))
          (eca-chat-expandable-block-fontify-max-length 10))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--add-expandable-content "short" "Tool" "tiny")
            (eca-chat--add-expandable-content "long" "Tool" (make-string 50 ?x))
            (eca-chat--expandable-content-toggle "short" t nil)
            (eca-chat--expandable-content-toggle "long" t nil)
            (expect (eca-chat-test--block-no-fontify-p "short" "tiny") :to-be nil)
            (expect (eca-chat-test--block-no-fontify-p "long" "xxx") :to-be t)
            ;; Nor its closing line, which streamed chunks go before.
            (expect (eca-chat-test--block-no-fontify-p "long" "\n") :to-be t))
        (kill-buffer buf))))

  (it "skips fontification when an open block is updated past the max"
    (let ((buf (eca-chat-test--make-render-buffer))
          (eca-chat-expandable-block-fontify-max-length 10))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--add-expandable-content "t1" "Tool" "tiny")
            (eca-chat--expandable-content-toggle "t1" t nil)
            (eca-chat--update-expandable-content "t1" nil "small")
            (expect (eca-chat-test--block-no-fontify-p "t1" "small") :to-be nil)
            (eca-chat--update-expandable-content "t1" nil (make-string 50 ?y))
            (expect (eca-chat-test--block-no-fontify-p "t1" "yyy") :to-be t))
        (kill-buffer buf))))

  (it "skips fontification of chunks appended past the max"
    (let ((buf (eca-chat-test--make-render-buffer))
          (eca-chat-expandable-block-fontify-max-length 10))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--add-expandable-content "t1" "Tool" "abc")
            (eca-chat--expandable-content-toggle "t1" t nil)
            (eca-chat--update-expandable-content "t1" nil "def" t)
            (expect (eca-chat-test--block-no-fontify-p "t1" "def") :to-be nil)
            (eca-chat--update-expandable-content "t1" nil "ghijklmnop" t)
            (expect (eca-chat-test--block-no-fontify-p "t1" "ghij") :to-be t))
        (kill-buffer buf))))

  (it "does not count open nested blocks in a parent's length"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-expandable-block-fontify-max-length 100))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat-test--stream-reasoning
             session buf "r1" (list (make-string 300 ?x)) "sub-1")
            (eca-chat--expandable-content-toggle "r1" t nil)
            (eca-chat-test--render-assistant
             session buf (list :type "text" :text "short subagent text") "sub-1")
            (expect (eca-chat-test--block-no-fontify-p "sub-1" "short subagent")
                    :to-be nil)
            (expect (eca-chat-test--block-no-fontify-p "r1" "xxx") :to-be t))
        (kill-buffer buf)))))

(defun eca-chat-test--fontify-around-tagged (before tagged after)
  "Fontify BEFORE, TAGGED and AFTER inserted in a chat buffer.
TAGGED is inserted with `eca-no-fontify'.  Fontifies from the end of
TAGGED to the end of AFTER, as jit-lock does when redisplay reaches
the line after a block.  Returns a plist with the :calls to
`font-lock-fontify-keywords-region' and whether the tagged text got
a :tagged-face."
  (with-temp-buffer
    (let ((eca--chat-init-session (make-eca--session))
          (eca--chat-init-skip-welcome t)
          calls tag-start tag-end end)
      (eca-chat-mode)
      (font-lock-set-defaults)
      (save-excursion
        (goto-char (eca-chat--content-insertion-point))
        (eca-chat--insert before)
        (setq tag-start (point))
        (eca-chat--insert (propertize tagged 'eca-no-fontify t))
        (setq tag-end (point))
        (eca-chat--insert after)
        (setq end (point)))
      (let ((orig (symbol-function 'font-lock-fontify-keywords-region)))
        (cl-letf (((symbol-function 'font-lock-fontify-keywords-region)
                   (lambda (beg fend &rest args)
                     (push (cons beg fend) calls)
                     (apply orig beg fend args))))
          (eca-chat--fontify-region tag-end end)))
      (list :calls calls
            :tag-start tag-start
            :tag-end tag-end
            :tagged-face (text-property-not-all tag-start tag-end 'face nil)))))

(describe "eca-chat--fontify-region"

  (it "keeps fontification out of a tagged line it is adjacent to"
    ;; A one-line tagged body (e.g. JSON tool arguments) followed by
    ;; untagged text: whole-line extension used to pull it back in.
    (let ((res (eca-chat-test--fontify-around-tagged
                "intro\n"
                (apply #'concat (make-list 200 "**bold** `code` "))
                "\nafter **x**\n")))
      (expect (plist-get res :calls) :to-be-truthy)
      (dolist (call (plist-get res :calls))
        (expect (car call) :not :to-be-less-than (plist-get res :tag-end)))
      (expect (plist-get res :tagged-face) :to-be nil)))

  (it "keeps fontification out of a tagged multi-line block"
    (let ((res (eca-chat-test--fontify-around-tagged
                "intro\n"
                (mapconcat (lambda (i) (format "line %d **bold** `code`" i))
                           (number-sequence 1 200) "\n")
                "\nafter **x**\n")))
      (dolist (call (plist-get res :calls))
        (expect (car call) :not :to-be-less-than (plist-get res :tag-end)))
      (expect (plist-get res :tagged-face) :to-be nil)))

  (it "tolerates a region ending past the buffer end"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            start)
        (eca-chat-mode)
        (font-lock-set-defaults)
        (goto-char (point-max))
        (let ((inhibit-read-only t))
          (insert (propertize "tagged\n" 'eca-no-fontify t))
          (setq start (point))
          (insert "after\n"))
        (expect (eca-chat--fontify-region start (+ (point-max) 100))
                :not :to-throw))))

  (it "still fontifies untagged text next to a tagged run"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            start end)
        (eca-chat-mode)
        (font-lock-set-defaults)
        (save-excursion
          (goto-char (eca-chat--content-insertion-point))
          (eca-chat--insert (propertize "tagged\n" 'eca-no-fontify t))
          (setq start (point))
          (eca-chat--insert "some **bold** text\n")
          (setq end (point)))
        (eca-chat--fontify-region start end)
        (expect (text-property-not-all start end 'face nil) :to-be-truthy))))

  (it "fontifies around a code block crossing the edge of a tagged run"
    ;; The fence opens before the tagged run (e.g. streaming tool call
    ;; arguments) and closes after it: the code block match data
    ;; markdown-mode stores reaches out of the narrowed untagged text.
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            tag-start tag-end end)
        (eca-chat-mode)
        (font-lock-set-defaults)
        (save-excursion
          (goto-char (eca-chat--content-insertion-point))
          (eca-chat--insert "Running:\n\n```elisp\n(setq x 1)\n")
          (setq tag-start (point))
          (eca-chat--insert (propertize "{\"path\": \"init.el\"}\n"
                                        'eca-no-fontify t))
          (setq tag-end (point))
          (eca-chat--insert "\n```\n\nDone with **bold**.\n")
          (setq end (point)))
        (expect (eca-chat--fontify-region (point-min) tag-start)
                :not :to-throw)
        (expect (eca-chat--fontify-region tag-end end) :not :to-throw)
        (expect (text-property-not-all tag-end end 'face nil)
                :to-be-truthy))))

  (it "fontifies a block streamed past the max length mid code block"
    ;; The chunks past `eca-chat-expandable-block-fontify-max-length'
    ;; are tagged while the code block is open: the end of stream
    ;; `font-lock-ensure' used to signal, leaving the chat loading.
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            (eca-chat-expandable-block-fontify-max-length 100))
        (eca-chat-mode)
        (font-lock-set-defaults)
        (eca-chat--add-expandable-content "r1" "Thinking" "Let me think.\n")
        (eca-chat--expandable-content-toggle "r1" t nil)
        (dolist (chunk (list "A sketch:\n\n```elisp\n(defun f (x)\n"
                             (make-string 100 ?z)
                             "\n  x)\n```\n\nThat works.\n"))
          (eca-chat--update-expandable-content "r1" nil chunk t))
        (expect (text-property-any (point-min) (point-max) 'eca-no-fontify t)
                :to-be-truthy)
        (expect (font-lock-ensure (point-min) (point-max)) :not :to-throw)))))

(defun eca-chat-test--with-jit-locked (text fn)
  "Return what FN returns, called with the bounds of TEXT in a chat.
The chat uses jit-lock, which batch sessions don't enable."
  (with-temp-buffer
    (let ((eca--chat-init-session (make-eca--session))
          (eca--chat-init-skip-welcome t))
      (eca-chat-mode)
      (let ((start (eca-chat--content-insertion-point)))
        (save-excursion
          (goto-char start)
          (eca-chat--insert text "\n"))
        (jit-lock-register #'font-lock-fontify-region)
        (funcall fn start (+ start (length text)))))))

(defun eca-chat-test--display (start end)
  "Fontify START..END the way redisplay asks for it.
Return how many times font-lock ran, giving up after 20: hundreds of
them take minutes."
  (let ((passes 0)
        (pos start))
    (cl-letf* ((orig (symbol-function 'font-lock-default-fontify-region))
               ((symbol-function 'font-lock-default-fontify-region)
                (lambda (&rest args)
                  (setq passes (1+ passes))
                  (apply orig args))))
      (while (and (< passes 20)
                  (setq pos (text-property-any pos end 'fontified nil)))
        (run-hook-with-args 'fontification-functions pos)
        (unless (get-text-property pos 'fontified)
          (error "Position %d didn't get fontified" pos))))
    passes))

(defun eca-chat-test--markup-line (items)
  "Return a line of ITEMS words in bold, each before a code span."
  (mapconcat (lambda (i) (format "**bold%d** `code%d`" i i))
             (number-sequence 1 items) " "))

(defun eca-chat-test--rendering (text)
  "Return the face, display and invisibility of each character of TEXT."
  (eca-chat-test--with-jit-locked
   text
   (lambda (start end)
     (font-lock-fontify-region start end)
     (mapcar (lambda (pos)
               (list (char-after pos)
                     (get-text-property pos 'face)
                     (get-text-property pos 'display)
                     (get-text-property pos 'invisible)))
             (number-sequence start (1- end))))))

(describe "fontifying long paragraphs (#357)"

  (it "runs font-lock once, however much markup the paragraph hides"
    ;; jit-lock was told that only the chunk it asked for was done, so
    ;; font-lock ran on the whole paragraph again at each hidden markup.
    (eca-chat-test--with-jit-locked
     (eca-chat-test--markup-line 100)
     (lambda (start end)
       (expect (- end start) :to-be-greater-than jit-lock-chunk-size)
       (expect (eca-chat-test--display start end) :to-be 1)
       (expect (text-property-any start end 'invisible 'markdown-markup)
               :to-be-truthy))))

  (it "asks for whole chunks when others don't tell what they fontified"
    ;; Like the functions of `goto-address-mode' and emojify.
    (eca-chat-test--with-jit-locked
     (eca-chat-test--markup-line 100)
     (lambda (start end)
       (jit-lock-register #'ignore)
       (expect (eca-chat-test--display start end)
               :not :to-be-greater-than
               (ceiling (- end start) jit-lock-chunk-size)))))

  (it "leaves deferred fontification to jit-lock"
    (eca-chat-test--with-jit-locked
     "Some **bold** text"
     (lambda (start end)
       (let ((jit-lock-defer-timer t)
             (jit-lock-defer-time 1)
             (jit-lock-defer-buffers nil))
         (expect (eca-chat-test--display start end) :to-be 0)
         (expect (get-text-property start 'fontified) :to-be 'defer)))))

  (it "looks for the code spans of the paragraph once"
    ;; Each bold word looked for them from the start of the paragraph:
    ;; twice the words took four times the searches.
    (let ((searches
           (lambda (items)
             (eca-chat-test--with-jit-locked
              (eca-chat-test--markup-line items)
              (lambda (start end)
                (let ((count 0))
                  (cl-letf* ((orig (symbol-function 'markdown-match-code))
                             ((symbol-function 'markdown-match-code)
                              (lambda (last)
                                (setq count (1+ count))
                                (funcall orig last))))
                    (font-lock-fontify-region start end))
                  count))))))
      (expect (funcall searches 100)
              :to-be-less-than (* 3 (funcall searches 50)))))

  (it "tells code spans apart like markdown-mode does"
    (dolist (text '("Spans `a *b*`, ``c ` *d*``, `over\nlines *e*`, **f `g`**"
                    ;; Emphasis ending on the last character of a span.
                    "Some **bold `code**` and *it* `more`"
                    ;; Emphasis doesn't run into a code block.
                    "Uses `b` here*\n```clojure\n(def *x* 1)\n```\nand *it*"
                    ;; A stray backtick in a code block.
                    "`a **b**` then\n```\nx ` y\n```\nthen **c ` d** e"
                    ;; A backtick in a comment, only known as one once
                    ;; the pass sets the syntax properties.
                    "Before <!-- a ` b --> then **bold** and `code` *it*"
                    ;; A code block fontified in another buffer meanwhile.
                    "**Bold** `code *no*`:\n```markdown\n`a *b*` **c** *d* `e`\n```\n*it* `f`"))
      (expect (eca-chat-test--rendering text)
              :to-equal
              (cl-letf (((symbol-function 'eca-chat--inline-code-at-pos-a)
                         (lambda (orig pos &optional from)
                           (apply orig pos (and from (list from))))))
                (eca-chat-test--rendering text))))))

(defun eca-chat-test--approval-block-open-p (max-length lines)
  "Return whether an approval with LINES args opens under MAX-LENGTH."
  (let ((buf (eca-chat-test--make-render-buffer))
        (session (make-eca--session))
        (eca-chat-expand-pending-approval-tools t)
        (eca-chat-tool-call-auto-expansion-max-length max-length))
    (unwind-protect
        (eca-chat--with-current-buffer buf
          (eca-chat--render-content
           session buf "assistant"
           (eca-chat-test--tall-approval-content "tool-1" lines)
           nil)
          (overlay-get (eca-chat--get-expandable-content "tool-1")
                       'eca-chat--expandable-content-toggle))
      (kill-buffer buf))))

(describe "eca-chat-tool-call-auto-expansion-max-length"

  (it "auto expands any pending approval when nil"
    (expect (eca-chat-test--approval-block-open-p nil 500) :to-be-truthy))

  (it "auto expands pending approvals within the max"
    (expect (eca-chat-test--approval-block-open-p 10000 3) :to-be-truthy))

  (it "keeps pending approvals longer than the max collapsed"
    (expect (eca-chat-test--approval-block-open-p 100 500) :not :to-be-truthy)))

(defun eca-chat-test--called-tool-block-no-fontify-p (fontify-markdown)
  "Return the `eca-no-fontify' of a called tool's shown body.
The tool call is rendered with `eca-chat-tool-call-fontify-markdown'
bound to FONTIFY-MARKDOWN."
  (let ((buf (eca-chat-test--make-render-buffer))
        (session (make-eca--session))
        (eca-chat-tool-call-fontify-markdown fontify-markdown)
        (eca-chat-shrink-called-tools nil))
    (unwind-protect
        (eca-chat--with-current-buffer buf
          (eca-chat--render-content
           session buf "assistant"
           (plist-put (eca-chat-test--tool-call-content "toolCalled" "tool-1")
                      :outputs (list (list :type "text" :text "some **output**")))
           nil)
          (eca-chat--expandable-content-toggle "tool-1" t nil)
          (eca-chat-test--block-no-fontify-p "tool-1" "**output**"))
      (kill-buffer buf))))

(describe "eca-chat-tool-call-fontify-markdown"

  (it "fontifies tool call bodies as markdown by default"
    (expect (eca-chat-test--called-tool-block-no-fontify-p t) :to-be nil)
    (let ((text (eca-chat--file-change-diff nil "+added" nil)))
      (expect text :to-match (regexp-quote "```diff\n+added\n```"))))

  (it "shows tool call bodies without markdown fontification when nil"
    (expect (eca-chat-test--called-tool-block-no-fontify-p nil) :to-be t))

  (it "colors diffs with diff-mode instead of a markdown code block"
    (let* ((eca-chat-tool-call-fontify-markdown nil)
           (text (eca-chat--file-change-diff nil "-removed\n+added" nil))
           (added (string-search "+added" text)))
      (expect (string-search "```" text) :to-be nil)
      (expect (get-text-property added 'font-lock-face text) :to-be-truthy)
      (expect (text-property-not-all 0 (length text) 'face nil text) :to-be nil)))

  (it "shows the tool name of file changes as plain inline code"
    (let ((eca-chat-tool-call-fontify-markdown nil))
      (expect (eca-chat--tool-call-inline-code "edit_file")
              :to-equal "edit_file")
      (expect (get-text-property 0 'font-lock-face
                                 (eca-chat--tool-call-inline-code "edit_file"))
              :to-be 'markdown-inline-code-face)))

  (it "falls back to plain code when the mode is unavailable"
    (let ((eca-chat-tool-call-fontify-markdown nil))
      (expect (eca-chat--tool-call-code "x" "nope" 'eca-chat-test--no-such-mode)
              :to-equal "x"))))

;; ---------------------------------------------------------------------------
;; Tool call status symbols
;; ---------------------------------------------------------------------------

(defun eca-chat-test--status-symbol-face (content symbol)
  "Render tool call CONTENT and return the face of SYMBOL in its label.
Return `:missing' when its label line has no SYMBOL.  Use arrows."
  (let ((buf (eca-chat-test--make-render-buffer))
        (eca-chat-shrink-called-tools nil)
        (eca-chat-expandable-block-arrows t))
    (unwind-protect
        (eca-chat--with-current-buffer buf
          (eca-chat--render-content (make-eca--session) buf "assistant" content nil)
          (save-excursion
            (goto-char (overlay-start (eca-chat--get-expandable-content
                                       (plist-get content :id))))
            (if (search-forward symbol (line-end-position) t)
                (get-text-property (match-beginning 0) 'font-lock-face)
              :missing)))
      (kill-buffer buf))))

(describe "tool call status symbols"

  (it "shows a succeeded tool call with a check in the success face"
    (expect (eca-chat-test--status-symbol-face
             (eca-chat-test--tool-call-content "toolCalled" "tool-1") "✔")
            :to-be 'eca-chat-tool-call-success-face))

  (it "shows a failed tool call with a cross in the error face"
    (expect (eca-chat-test--status-symbol-face
             (plist-put (eca-chat-test--tool-call-content "toolCalled" "tool-1")
                        :error t)
             "✕")
            :to-be 'eca-chat-tool-call-error-face))

  (it "shows a rejected tool call with a cross in the error face"
    (expect (eca-chat-test--status-symbol-face
             (eca-chat-test--tool-call-content "toolCallRejected" "tool-1") "✕")
            :to-be 'eca-chat-tool-call-error-face))

  (it "keeps the face in labels built from the tool call details"
    (expect (eca-chat-test--status-symbol-face
             (plist-put (eca-chat-test--tool-call-content "toolCalled" "tool-1")
                        :details (list :type "fileChange" :path "/tmp/a.el"
                                       :diff "+x" :linesAdded 1 :linesRemoved 0))
             "✔")
            :to-be 'eca-chat-tool-call-success-face))

  (it "no longer shows the emoji"
    (expect (eca-chat-test--status-symbol-face
             (eca-chat-test--tool-call-content "toolCalled" "tool-1") "✅")
            :to-be :missing)
    (expect (eca-chat-test--status-symbol-face
             (plist-put (eca-chat-test--tool-call-content "toolCalled" "tool-1")
                        :error t)
             "❌")
            :to-be :missing))

  (it "paints customized symbols too"
    (let ((eca-chat-mcp-tool-call-success-symbol "OK")
          (eca-chat-mcp-tool-call-error-symbol "KO"))
      (expect (eca-chat-test--status-symbol-face
               (eca-chat-test--tool-call-content "toolCalled" "tool-1") "OK")
              :to-be 'eca-chat-tool-call-success-face)
      (expect (eca-chat-test--status-symbol-face
               (eca-chat-test--tool-call-content "toolCallRejected" "tool-1") "KO")
              :to-be 'eca-chat-tool-call-error-face))))

;; ---------------------------------------------------------------------------
;; Expandable block bars and eca-chat-expandable-block-arrows
;; ---------------------------------------------------------------------------

(defun eca-chat-test--label-prefix (id)
  "Return the `line-prefix' of the label line of the block ID."
  (get-text-property (eca-chat-test--label-start id) 'line-prefix))

(defun eca-chat-test--line-prefix-at (string)
  "Return the `line-prefix' of the first line starting with STRING."
  (save-excursion
    (goto-char (point-min))
    (re-search-forward (concat "^" (regexp-quote string)))
    (get-text-property (match-beginning 0) 'line-prefix)))

(defun eca-chat-test--approval-line-prefix ()
  "Return the `line-prefix' of the first line of approval buttons."
  (save-excursion
    (goto-char (text-property-any (point-min) (point-max)
                                  'eca-tool-call-pending-approval-accept t))
    (get-text-property (line-beginning-position) 'line-prefix)))

(defun eca-chat-test--next-line-prefix (id)
  "Return the `line-prefix' of the line after the label of block ID."
  (save-excursion
    (goto-char (eca-chat-test--label-start id))
    (forward-line 1)
    (get-text-property (point) 'line-prefix)))

(defun eca-chat-test--bar-index (prefix &optional nth)
  "Return where the NTH bar of PREFIX is, the first by default, or nil.
The lines of a nested block start with the bar of its parent, then
its own one, the second.  Labels have their chevron before their bar."
  (let ((start 0)
        (index nil))
    (dotimes (_ (1+ (or nth 0)))
      (setq index (and start (string-search eca-chat--expandable-bar-symbol
                                            prefix start))
            start (and index (1+ index))))
    index))

(defun eca-chat-test--background-face-p (face)
  "Return non-nil when FACE paints the background of a block."
  (or (memq face '(eca-chat-expandable-block-1-face eca-chat-expandable-block-2-face))
      (and (symbolp face) (get face 'eca-chat-expandable-tint))))

(defun eca-chat-test--bar-face (prefix &optional nth)
  "Return the face of the NTH bar of PREFIX, the first by default.
The background of the block painted on it is left out, and so is the
face filling it in graphic frames."
  (when-let* ((index (eca-chat-test--bar-index prefix nth)))
    (let ((face (get-text-property index 'face prefix)))
      (if (consp face)
          (car (seq-remove (lambda (f)
                             (or (eq f 'eca-chat--expandable-bar-fill-face)
                                 (eca-chat-test--background-face-p f)))
                           face))
        face))))

(defun eca-chat-test--bar-filled-p (prefix &optional nth)
  "Return non-nil when the NTH bar of PREFIX fills its line.
That is in graphic frames: it shows as a space whose background is the
color of the bar, see `eca-chat--expandable-bar-display'."
  (when-let* ((index (eca-chat-test--bar-index prefix nth)))
    (and (eq 'space (car (eca-chat-test--display-at prefix index t)))
         (memq 'eca-chat--expandable-bar-fill-face
               (ensure-list (get-text-property index 'face prefix))))))

(defun eca-chat-test--chevron (prefix)
  "Return the chevron PREFIX, the prefix of a label, shows, or nil.
Top-level labels show it in the left margin, followed by a space,
nested ones before their bar."
  (cl-loop for i below (length prefix)
           for display = (get-text-property i 'display prefix)
           when (equal (car-safe display) '(margin left-margin))
           return (string-trim-right (substring-no-properties (cadr display)))
           when (memq 'eca-chat-expandable-block-chevron-face
                      (ensure-list (get-text-property i 'face prefix)))
           return (substring-no-properties prefix i (1+ i))))

(defun eca-chat-test--display-at (string pos graphic?)
  "Return the display of STRING at POS, in a graphic frame when GRAPHIC?.
That is nil when the text shows as is.  A `when' display applies when
its condition holds, which redisplay evaluates."
  (let ((spec (get-text-property pos 'display string)))
    (if (eq 'when (car-safe spec))
        (cl-letf (((symbol-function 'display-graphic-p)
                   (lambda (&optional _display) graphic?)))
          (when (eval (cadr spec) t)
            (cddr spec)))
      spec)))

(defun eca-chat-test--relative-width-p (display)
  "Return non-nil when DISPLAY sizes a space relative to its text.
That is a `:relative-width' space spec, conditional or not, alone or
in a list of specs."
  (and (consp display)
       (or (and (eq 'space (car display))
                (plist-member (cdr display) :relative-width))
           (eca-chat-test--relative-width-p (car display))
           (eca-chat-test--relative-width-p (cdr display)))))

(defun eca-chat-test--relative-width-glyphs (string)
  "Return the characters of STRING not ASCII sized by `:relative-width'.
Emacs looks up the font drawing them at a buffer position in STRING,
see `eca-chat--expandable-bar-display'."
  (let (glyphs)
    (dotimes (pos (length string))
      (when (and (>= (aref string pos) 128)
                 (eca-chat-test--relative-width-p
                  (get-text-property pos 'display string)))
        (push (aref string pos) glyphs)))
    glyphs))

(defun eca-chat-test--prefixes ()
  "Return the line and wrap prefixes of the current buffer.
That is the ones its text and its overlays have."
  (let (prefixes)
    (dolist (prop '(line-prefix wrap-prefix))
      (let ((pos (point-min)))
        (while (< pos (point-max))
          (push (get-text-property pos prop) prefixes)
          (setq pos (next-single-property-change pos prop nil (point-max)))))
      (dolist (ov (overlays-in (point-min) (point-max)))
        (push (overlay-get ov prop) prefixes)))
    (seq-filter #'stringp prefixes)))

(defun eca-chat-test--render-tool-call (session buf type id &rest props)
  "Render in BUF for SESSION the tool call TYPE of ID, with PROPS.
PROPS override the ones of `eca-chat-test--tool-call-content'."
  (eca-chat--render-content
   session buf "assistant"
   (append props (eca-chat-test--tool-call-content type id))
   nil))

(defconst eca-chat-test--subagent-props
  (list :arguments (list :agent "test-agent" :task "task")
        :details (list :type "subagent" :model "test-model"
                       :subagentChatId "chat-2"))
  "Properties making a test tool call a subagent.")

(describe "expandable block bars"

  (it "shows the configured symbols alongside the bar when requested"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-show-tool-call-status-symbols t)
          (eca-chat-mcp-tool-call-pending-approval-symbol "ASK")
          (eca-chat-mcp-tool-call-success-symbol "OK"))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-call session buf "toolCallRun" "t1"
                                             :summary "Read" :manualApproval t)
            (expect (eca-chat-test--label-line "t1") :to-equal "Read ASK")
            (eca-chat-test--render-tool-call session buf "toolCalled" "t1" :summary "Read")
            (expect (eca-chat-test--label-line "t1") :to-equal "Read OK")
            (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "t1"))
                    :to-be 'eca-chat-tool-call-success-face))
        (kill-buffer buf))))

  (it "runs along the label and the content of a block"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Let me think."))
            (let ((prefix (eca-chat-test--label-prefix "r1")))
              ;; After the chevron, in the margin.
              (expect (substring-no-properties prefix) :to-equal " ▍ ")
              ;; Blocks other than tool calls get the color of the label.
              (expect (eca-chat-test--bar-face prefix)
                      :to-be 'eca-chat-reason-label-face))
            (eca-chat--expandable-content-toggle "r1" t nil)
            ;; Only the chevron tells an open block from a closed one.
            (expect (substring-no-properties (eca-chat-test--label-prefix "r1"))
                    :to-equal " ▍ ")
            (let* ((ov (eca-chat-test--block-ov-content "r1"))
                   (prefix (get-text-property (overlay-start ov) 'line-prefix)))
              (expect (substring-no-properties prefix) :to-equal "▍  ")
              (expect (eca-chat-test--bar-face prefix)
                      :to-be 'eca-chat-reason-label-face)
              ;; Wrapped lines keep it.
              (expect (substring-no-properties
                       (get-text-property (overlay-start ov) 'wrap-prefix))
                      :to-equal "▍  ")
              ;; So does the newline closing the content, an empty line
              ;; of its own after content ending with a newline.
              (expect (substring-no-properties
                       (get-text-property (1- (overlay-end ov)) 'line-prefix))
                      :to-equal "▍  ")
              ;; Not the empty line after the block.
              (expect (get-text-property (overlay-end ov) 'line-prefix)
                      :to-be nil)))
        (kill-buffer buf))))

  (it "fills the whole height of the lines with the bar in graphic frames"
    ;; Fonts draw the glyph only as high as their text, leaving gaps
    ;; between the bars of taller lines.  Graphic frames show a space
    ;; instead, whose background covers the whole line.
    (let* ((bar (eca-chat--expandable-bar 'eca-chat-reason-label-face))
           (bar-display (eca-chat-test--display-at bar 0 t))
           (gap-display (eca-chat-test--display-at bar 1 t)))
      (expect (substring-no-properties bar) :to-equal "▍ ")
      (expect (car bar-display) :to-be 'space)
      (expect (car gap-display) :to-be 'space)
      ;; As wide as the part of its column the glyph covers, in columns
      ;; of the font of its face, the space after it taking the rest:
      ;; two columns, as the glyph and the space take.
      (expect (plist-get (cdr bar-display) :width) :to-equal '(0.375 . width))
      (expect (+ (eca-chat-test--display-width bar 0 t)
                 (eca-chat-test--display-width bar 1 t))
              :to-equal 2.0)
      ;; Terminals show the glyph and the space as they are.
      (expect (eca-chat-test--display-at bar 0 nil) :to-be nil)
      (expect (eca-chat-test--display-at bar 1 nil) :to-be nil)
      ;; Filled with the color of the bar, the foreground of its face,
      ;; through inverse video in graphic frames only: terminals draw
      ;; the glyph in that foreground.
      (expect (get-text-property 0 'face bar)
              :to-equal '(eca-chat--expandable-bar-fill-face
                          eca-chat-reason-label-face))
      (let ((spec (get 'eca-chat--expandable-bar-fill-face 'face-defface-spec)))
        (expect (face-spec-choose spec) :to-be nil)
        ;; Read from the spec: making `face-spec-choose' see a graphic
        ;; frame means redefining `window-system', which code compiled
        ;; natively, as on Windows builds, calls without the redefinition.
        (expect (cdr (assoc '((type graphic)) spec)) :to-equal '(:inverse-video t)))
      ;; The bar of a block without face is filled in the text color.
      (expect (get-text-property 0 'face (eca-chat--expandable-bar nil))
              :to-equal '(eca-chat--expandable-bar-fill-face))))

  (it "sizes no glyph that is not ASCII relative to its width"
    ;; Emacs looks up the font drawing such a glyph at the buffer
    ;; position in the prefix holding it: when the font lacks the glyph,
    ;; redisplay signals `args-out-of-range', which froze graphic chats
    ;; from their first message on.
    (let ((chat (eca-chat-test--make-live-render-buffer "Final answer."))
          (blocks (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (prefixes nil))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message chat "first line\nsecond line" "u1")
            (eca-chat-test--render-flag chat "checkpoint" "f1")
            (with-current-buffer chat
              (setq prefixes (eca-chat-test--prefixes)))
            (eca-chat--with-current-buffer blocks
              (eca-chat-test--stream-reasoning session blocks "r1" '("Let me think."))
              (eca-chat--expandable-content-toggle "r1" t nil)
              (eca-chat-test--subagent-block "sub-1")
              (eca-chat--expandable-content-toggle "sub-1" t nil)
              (eca-chat-test--stream-reasoning session blocks "r2" '("Nested") "sub-1")
              (eca-chat--expandable-content-toggle "r2" t nil)
              (eca-chat-test--capture-timers
               (lambda ()
                 (eca-chat-test--render-tool-call session blocks "toolCallPrepare" "t1")
                 (eca-chat-test--render-tool-call session blocks "toolCallRun" "t1"
                                                  :manualApproval t)))
              (setq prefixes (append prefixes (eca-chat-test--prefixes))))
            ;; The bars of user messages, flags, labels with their
            ;; chevrons, contents, nested blocks and approval lines.
            (expect (seq-count (lambda (prefix)
                                 (string-search eca-chat--expandable-bar-symbol prefix))
                               prefixes)
                    :to-be-greater-than 10)
            (dolist (prefix prefixes)
              (expect (eca-chat-test--relative-width-glyphs prefix) :to-be nil)))
        (kill-buffer chat)
        (kill-buffer blocks))))

  (it "fills the bar along the label, the content and the nested blocks"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat-test--stream-reasoning session buf "r1" '("Nested") "sub-1")
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--bar-filled-p (eca-chat-test--label-prefix "sub-1"))
                    :to-be-truthy)
            (expect (eca-chat-test--bar-filled-p (eca-chat-test--line-prefix-at "Agent:"))
                    :to-be-truthy)
            (let ((prefix (eca-chat-test--line-prefix-at "Nested")))
              (expect (substring-no-properties prefix) :to-equal "▍  ▍  ")
              (expect (eca-chat-test--bar-filled-p prefix) :to-be-truthy)
              (expect (eca-chat-test--bar-filled-p prefix 1) :to-be-truthy)
              ;; Only the bars: the spaces after them show as they are.
              (expect (eca-chat-test--display-at prefix 2 t) :to-be nil)
              (expect (eca-chat-test--display-at prefix 5 t) :to-be nil)))
        (kill-buffer buf))))

  (it "repaints a bar in its new color, still filled"
    (let ((block 'eca-chat-expandable-block-1-face)
          (fill 'eca-chat--expandable-bar-fill-face)
          (old 'eca-chat-tool-call-pending-face)
          (new 'eca-chat-tool-call-success-face))
      ;; The background of the block painted on it stays.
      (expect (eca-chat--expandable-recolor-bar (list block fill old) old new)
              :to-equal (list block fill new))
      ;; A bar drawn without face gets one.
      (expect (eca-chat--expandable-recolor-bar (list fill) nil new)
              :to-equal (list fill new))
      ;; What is not a bar stays as it is.
      (expect (eca-chat--expandable-recolor-bar old old new) :to-be old)
      (expect (eca-chat--expandable-recolor-bar nil nil new) :to-be nil)))

  (it "colors the bar of tool calls by their state"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-shrink-called-tools nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (cl-flet ((render (type id &rest props)
                        (eca-chat-test--capture-timers
                         (lambda ()
                           (apply #'eca-chat-test--render-tool-call
                                  session buf type id props))))
                      (bar (id)
                        (eca-chat-test--bar-face (eca-chat-test--label-prefix id))))
              (render "toolCallPrepare" "t1")
              (expect (bar "t1") :to-be 'eca-chat-tool-call-running-face)
              (render "toolCallRun" "t1" :manualApproval t)
              (expect (bar "t1") :to-be 'eca-chat-tool-call-pending-face)
              ;; Along its line of approval buttons, right under the
              ;; label, and its content, opened for the approval.
              (dolist (prefix (list (eca-chat-test--next-line-prefix "t1")
                                    (eca-chat-test--approval-line-prefix)
                                    (eca-chat-test--line-prefix-at "Tool:")))
                (expect (eca-chat-test--bar-face prefix)
                        :to-be 'eca-chat-tool-call-pending-face))
              (render "toolCallRunning" "t1")
              (expect (bar "t1") :to-be 'eca-chat-tool-call-running-face)
              (render "toolCalled" "t1")
              (expect (bar "t1") :to-be 'eca-chat-tool-call-success-face)
              (expect (eca-chat-test--bar-face (eca-chat-test--line-prefix-at "Tool:"))
                      :to-be 'eca-chat-tool-call-success-face)
              (render "toolCalled" "t2" :error t)
              (expect (bar "t2") :to-be 'eca-chat-tool-call-error-face)
              (render "toolCallRejected" "t3")
              (expect (bar "t3") :to-be 'eca-chat-tool-call-error-face)
              ;; Then the job it started, see "background job tool calls".
              (setf (eca--session-jobs session)
                    (list (eca-chat-test--job "running" :toolCallId "t4")))
              (render "toolCalled" "t4" :details (list :type "generic" :background t))
              (expect (bar "t4") :to-be 'eca-chat-tool-call-job-running-face)))
        (eca-chat--tool-call-elapsed-stop-all)
        (kill-buffer buf))))

  (it "leaves out the symbols of tool calls that succeeded or failed"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (cl-flet ((render (type id &rest props)
                        (apply #'eca-chat-test--render-tool-call
                               session buf type id props))
                      (label (id)
                        (save-excursion
                          (goto-char (eca-chat-test--label-start id))
                          (buffer-substring-no-properties (point) (line-end-position)))))
              (render "toolCalled" "t1" :totalTimeMs 2000)
              ;; Too fast to show its time.
              (render "toolCalled" "t2" :error t :totalTimeMs 999)
              (render "toolCallRejected" "t3")
              ;; Without a double space where they were.
              (expect (label "t1") :to-equal
                      (concat "Called tool: testServer__testTool "
                              (eca-chat--time->presentable-time 2000)))
              (expect (label "t2") :to-equal "Called tool: testServer__testTool")
              (expect (label "t3") :to-equal "Rejected tool: testServer__testTool")
              ;; The bar tells them instead.
              (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "t1"))
                      :to-be 'eca-chat-tool-call-success-face)
              (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "t2"))
                      :to-be 'eca-chat-tool-call-error-face)
              (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "t3"))
                      :to-be 'eca-chat-tool-call-error-face)))
        (kill-buffer buf))))

  (it "leaves out the symbol of a finished subagent, keeping its color"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (apply #'eca-chat-test--render-tool-call session buf "toolCalled" "sub-1"
                   eca-chat-test--subagent-props)
            (expect (buffer-substring-no-properties
                     (eca-chat-test--label-start "sub-1")
                     (save-excursion (goto-char (eca-chat-test--label-start "sub-1"))
                                     (line-end-position)))
                    :to-equal "Called tool: testServer__testTool")
            (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "sub-1"))
                    :to-be 'eca-chat-subagent-tool-call-bar-face))
        (kill-buffer buf))))

  (it "keeps the bar of subagents in their own color until they fail"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-shrink-called-tools nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat-test--stream-reasoning session buf "r1" '("Nested") "sub-1")
            (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "sub-1"))
                    :to-be 'eca-chat-subagent-tool-call-bar-face)
            ;; Not even while a tool call it runs waits for approval.
            (eca-chat--update-parent-subagent-status
             "sub-1" (eca-chat--tool-call-status-symbol 'pending))
            (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "sub-1"))
                    :to-be 'eca-chat-subagent-tool-call-bar-face)
            (apply #'eca-chat-test--render-tool-call session buf "toolCalled" "sub-1"
                   :error t eca-chat-test--subagent-props)
            ;; Failing turns it red along all its lines, the nested
            ;; blocks keeping their own bar after it.
            (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "sub-1"))
                    :to-be 'eca-chat-tool-call-error-face)
            (expect (eca-chat-test--bar-face (eca-chat-test--line-prefix-at "Agent:"))
                    :to-be 'eca-chat-tool-call-error-face)
            (let ((prefix (eca-chat-test--label-prefix "r1")))
              ;; Its chevron between the bars.
              (expect (substring-no-properties prefix) :to-equal "▍ › ▍ ")
              (expect (eca-chat-test--bar-face prefix)
                      :to-be 'eca-chat-tool-call-error-face)
              (expect (eca-chat-test--bar-face prefix 1)
                      :to-be 'eca-chat-reason-label-face)
              ;; Repainted in place of its former color, still filled.
              (expect (memq 'eca-chat-subagent-tool-call-bar-face
                            (get-text-property 0 'face prefix))
                      :to-be nil)
              (expect (eca-chat-test--bar-filled-p prefix) :to-be-truthy)))
        (eca-chat--tool-call-elapsed-stop-all)
        (kill-buffer buf))))

  (it "draws the approval lines of a subagent with its bar"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (apply #'eca-chat-test--render-tool-call session buf "toolCallRun" "sub-1"
                   :manualApproval t eca-chat-test--subagent-props)
            (dolist (prefix (list (eca-chat-test--label-prefix "sub-1")
                                  (eca-chat-test--next-line-prefix "sub-1")
                                  (eca-chat-test--approval-line-prefix)))
              (expect (eca-chat-test--bar-face prefix)
                      :to-be 'eca-chat-subagent-tool-call-bar-face)))
        (kill-buffer buf))))

  (it "paints the approval lines of a nested tool call like its label"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCallRun" "t1" t) nil "sub-1")
            (let ((prefix (eca-chat-test--approval-line-prefix)))
              ;; The bar of the subagent, then the one of the tool call.
              (expect (substring-no-properties prefix) :to-equal "▍  ▍  ")
              (expect (eca-chat-test--bar-face prefix)
                      :to-be 'eca-chat-subagent-tool-call-bar-face)
              (expect (eca-chat-test--bar-face prefix 1)
                      :to-be 'eca-chat-tool-call-pending-face)
              ;; On the background of the subagent block.
              (expect (memq (overlay-get (eca-chat-test--block-ov-content "sub-1") 'face)
                            (ensure-list (get-text-property 0 'face prefix)))
                      :to-be-truthy)))
        (kill-buffer buf))))

  (it "keeps the bar of blocks without content to expand, without a chevron"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (dolist (case '(("r1" nil 0) ("r2" "sub-1" 1)))
              (pcase-let ((`(,id ,parent-id ,nth) case))
                (eca-chat-test--render-assistant
                 session buf (list :type "reasonStarted" :id id) parent-id)
                (let ((empty (eca-chat-test--label-prefix id)))
                  (expect (eca-chat-test--chevron empty) :to-be nil)
                  (expect (eca-chat-test--bar-face empty nth)
                          :to-be 'eca-chat-reason-label-face)
                  (eca-chat-test--render-assistant
                   session buf (list :type "reasonText" :id id :text "Hmm.") parent-id)
                  (let ((filled (eca-chat-test--label-prefix id)))
                    (expect (eca-chat-test--chevron filled) :to-equal "›")
                    ;; The label stays in its column.
                    (expect (eca-chat-test--prefix-width empty (length empty) t)
                            :to-equal (eca-chat-test--prefix-width
                                       filled (length filled) t)))))))
        (kill-buffer buf))))

  (it "leaves out the bar of blocks without content to expand without chevrons"
    ;; The bar is then what tells which blocks expand.
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-expandable-block-chevrons nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant
             session buf (list :type "reasonStarted" :id "r1"))
            ;; At the start of the line, like the answer around it.
            (expect (eca-chat-test--label-prefix "r1") :to-be nil)
            (eca-chat-test--render-assistant
             session buf (list :type "reasonText" :id "r1" :text "Hmm."))
            (expect (eca-chat-test--bar-index (eca-chat-test--label-prefix "r1"))
                    :to-equal 0))
        (kill-buffer buf)))))

;; ---------------------------------------------------------------------------
;; Expandable block chevrons and backgrounds
;; ---------------------------------------------------------------------------

(defun eca-chat-test--display-width (string pos graphic?)
  "Return the columns the character at POS of STRING takes.
In a graphic frame when GRAPHIC?, else in a terminal."
  (let* ((spec (get-text-property pos 'display string))
         (spec (if (eq 'when (car-safe (car-safe spec)))
                   ;; Conditional specs, the one whose condition holds.
                   (seq-some (lambda (s)
                               (eca-chat-test--display-at
                                (propertize " " 'display s) 0 graphic?))
                             spec)
                 (eca-chat-test--display-at string pos graphic?))))
    (cond ((null spec) (string-width (substring string pos (1+ pos))))
          ((equal (car-safe spec) '(margin left-margin)) 0)
          ((eq 'space (car-safe spec))
           (let ((width (plist-get (cdr spec) :width)))
             (or (plist-get (cdr spec) :relative-width)
                 ;; (COLUMNS . width): columns of the font of the face.
                 (if (eq 'width (cdr-safe width)) (car width) width)))))))

(defun eca-chat-test--prefix-width (prefix end graphic?)
  "Return the columns the first END characters of PREFIX take.
In a graphic frame when GRAPHIC?, else in a terminal."
  (apply #'+ (mapcar (lambda (pos) (eca-chat-test--display-width prefix pos graphic?))
                     (number-sequence 0 (1- end)))))

(defun eca-chat-test--faces-at (prefix pos)
  "Return the faces of the character at POS of PREFIX, as a list."
  (ensure-list (get-text-property pos 'face prefix)))

(defun eca-chat-test--label-background (id)
  "Return the overlay painting the label of the block ID, or nil."
  (when-let* ((ov (overlay-get (eca-chat--get-expandable-content id)
                               'eca-chat--expandable-label-background))
              ((overlay-buffer ov)))
    ov))

(defun eca-chat-test--open-p (id)
  "Return non-nil when the block ID is expanded."
  (overlay-get (eca-chat--get-expandable-content id) 'eca-chat--expandable-content-toggle))

(describe "expandable block chevrons"

  (it "show before the bar of top-level blocks, in the margin"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Let me think."))
            (let ((prefix (eca-chat-test--label-prefix "r1")))
              (expect (eca-chat-test--chevron prefix) :to-equal "›")
              ;; The fringe keeps it apart from the bar, first in the
              ;; text of the line.
              (expect (get-text-property 0 'display prefix)
                      :to-equal '((margin left-margin) "›"))
              (expect (get-text-property 0 'face (cadr (get-text-property 0 'display prefix)))
                      :to-be 'eca-chat-expandable-block-chevron-face)
              (expect (eca-chat-test--prefix-width prefix 1 t) :to-equal 0)
              (expect (eca-chat-test--bar-index prefix) :to-equal 1))
            ;; Pointing down while the block is expanded.
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--chevron (eca-chat-test--label-prefix "r1"))
                    :to-equal "⌄")
            ;; Its content lines start with the bar.
            (expect (eca-chat-test--chevron (eca-chat-test--line-prefix-at "Let me think."))
                    :to-be nil)
            (eca-chat--expandable-content-toggle "r1" t t)
            (expect (eca-chat-test--chevron (eca-chat-test--label-prefix "r1"))
                    :to-equal "›"))
        (kill-buffer buf))))

  (it "show in the indent of the parent of nested blocks, before their bar"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat-test--stream-reasoning session buf "r1" '("Nested") "sub-1")
            (let ((prefix (eca-chat-test--label-prefix "r1")))
              ;; The bar of the parent, a gap, the chevron and a space.
              (expect (substring-no-properties prefix) :to-equal "▍ › ▍ ")
              (expect (eca-chat-test--chevron prefix) :to-equal "›")
              (expect (get-text-property 1 'display prefix)
                      :to-be eca-chat--expandable-chevron-gap-display))
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--chevron (eca-chat-test--label-prefix "r1"))
                    :to-equal "⌄"))
        (kill-buffer buf))))

  (it "keep the bar of nested blocks where their other lines have it"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat-test--stream-reasoning session buf "r1" '("Nested") "sub-1")
            (eca-chat--expandable-content-toggle "r1" t nil)
            (let ((label (eca-chat-test--label-prefix "r1"))
                  (content (eca-chat-test--line-prefix-at "Nested")))
              (dolist (graphic? '(t nil))
                (expect (eca-chat-test--prefix-width
                         label (eca-chat-test--bar-index label 1) graphic?)
                        :to-equal (eca-chat-test--prefix-width
                                   content (eca-chat-test--bar-index content 1) graphic?)))
              ;; Graphic frames shorten the gap after the bar of the
              ;; parent, terminals leave it out, as their bar takes a
              ;; whole column.
              (expect (eca-chat-test--display-width label 1 t) :to-equal 1.25)
              (expect (eca-chat-test--display-width label 1 nil) :to-equal 0)
              ;; After the chevron, a gap as wide as the bar, like the
              ;; fringe after the ones in the margin, a column on
              ;; terminals.
              (expect (substring-no-properties label 3 4) :to-equal " ")
              (expect (eca-chat-test--display-width label 3 t)
                      :to-equal eca-chat--expandable-chevron-gap)
              (expect (eca-chat-test--display-width label 3 nil) :to-equal 1)))
        (kill-buffer buf))))

  (it "leave out the blocks without content to expand"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant
             session buf (list :type "reasonStarted" :id "r1"))
            (expect (eca-chat-test--chevron (eca-chat-test--label-prefix "r1"))
                    :to-be nil)
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat-test--render-assistant
             session buf (list :type "reasonStarted" :id "r2") "sub-1")
            (expect (eca-chat-test--chevron (eca-chat-test--label-prefix "r2"))
                    :to-be nil))
        (kill-buffer buf))))

  (it "take one column of the chevrons of the options"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-expandable-block-collapsed-chevron "▸")
          (eca-chat-expandable-block-expanded-chevron "▾▾"))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Let me think."))
            (expect (eca-chat-test--chevron (eca-chat-test--label-prefix "r1"))
                    :to-equal "▸")
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (eca-chat-test--chevron (eca-chat-test--label-prefix "r1"))
                    :to-equal "▾"))
        (kill-buffer buf))))

  (it "can be left out, and are with arrows"
    (dolist (options '((eca-chat-expandable-block-chevrons . nil)
                       (eca-chat-expandable-block-arrows . t)))
      (let ((buf (eca-chat-test--make-render-buffer))
            (session (make-eca--session)))
        (unwind-protect
            (cl-progv (list (car options)) (list (cdr options))
              (eca-chat--with-current-buffer buf
                (eca-chat-test--stream-reasoning session buf "r1" '("Let me think."))
                (eca-chat--expandable-content-toggle "r1" t nil)
                (expect (eca-chat-test--chevron (eca-chat-test--label-prefix "r1"))
                        :to-be nil)))
          (kill-buffer buf)))))

  (it "get a margin of one column in chats, the fringe after it"
    ;; Not a `let': making a variable local within a `let' of it doesn't
    ;; work reliably, as on Emacs 28.
    (let ((outside (default-value 'fringes-outside-margins)))
      (unwind-protect
          (progn
            ;; Like Doom, whose fringes go outside the margins elsewhere.
            (setq-default fringes-outside-margins t)
            (with-temp-buffer
              (let ((eca--chat-init-session (make-eca--session))
                    (eca--chat-init-skip-welcome t))
                (eca-chat-mode)
                (expect left-margin-width :to-equal 1)
                ;; It keeps the chevrons apart from the bars, as wide as
                ;; the gap between them.
                (expect fringes-outside-margins :to-be nil)
                (expect left-fringe-width
                        :to-equal (eca-chat--expandable-chevron-fringe-width
                                   (frame-char-width))))))
        (setq-default fringes-outside-margins outside)))
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t)
            (eca-chat-expandable-block-chevrons nil))
        (eca-chat-mode)
        (expect left-margin-width :to-equal 0))))

  (it "stand as far from the bars as the bars are wide"
    ;; 11 pixels wide columns, as with Hack 18.
    (expect (eca-chat--expandable-chevron-fringe-width 11) :to-equal 4)
    (expect (eca-chat--expandable-chevron-fringe-width 20) :to-equal 8)
    ;; Terminals have no fringe.
    (expect (eca-chat--expandable-chevron-fringe-width 1) :to-equal 0))

  (it "toggle their block when clicked in the margin"
    (expect (lookup-key eca-chat-mode-map [left-margin mouse-1])
            :to-be #'eca-chat-expandable-toggle-at-margin)
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer buf)
            (eca-chat--with-current-buffer buf
              (eca-chat-test--stream-reasoning session buf "r1" '("Let me think."))
              (cl-flet ((click (pos)
                          (eca-chat-expandable-toggle-at-margin
                           (list 'mouse-1 (list (selected-window) 'left-margin
                                                '(0 . 0) 0 nil pos)))))
                (click (eca-chat-test--label-start "r1"))
                (expect (eca-chat-test--open-p "r1") :to-be-truthy)
                ;; On a line without chevron, it sets point.
                (let ((pos (overlay-start (eca-chat-test--block-ov-content "r1"))))
                  (click pos)
                  (expect (point) :to-equal pos)
                  (expect (eca-chat-test--open-p "r1") :to-be-truthy))
                (click (eca-chat-test--label-start "r1"))
                (expect (eca-chat-test--open-p "r1") :to-be nil))))
        (kill-buffer buf)))))

(describe "expandable block backgrounds"

  (it "tint an open block with the color of its bar, its label too"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Let me think."))
            (expect (eca-chat-test--label-background "r1") :to-be nil)
            (eca-chat--expandable-content-toggle "r1" t nil)
            (let* ((tint (eca-chat--expandable-tint-face 'eca-chat-reason-label-face))
                   (ov-content (eca-chat-test--block-ov-content "r1"))
                   (label (eca-chat-test--label-background "r1"))
                   (prefix (eca-chat-test--label-prefix "r1"))
                   (content (get-text-property (overlay-start ov-content) 'line-prefix)))
              (expect (overlay-get ov-content 'face) :to-be tint)
              ;; The label line up to its newline, which extends it to
              ;; the window edge.
              (expect (overlay-get label 'face) :to-be tint)
              (expect (overlay-start label) :to-equal (eca-chat-test--label-start "r1"))
              (expect (overlay-end label) :to-equal (overlay-start ov-content))
              ;; From the bar on: the chevron hangs out of it, in the
              ;; margin.
              (expect (memq tint (eca-chat-test--faces-at prefix 0)) :to-be nil)
              (expect (memq tint (eca-chat-test--faces-at prefix 1)) :to-be-truthy)
              (expect (memq tint (eca-chat-test--faces-at prefix 2)) :to-be-truthy)
              (dotimes (pos (length content))
                (expect (memq tint (eca-chat-test--faces-at content pos)) :to-be-truthy))
              ;; Collapsed, it is on the background of the chat again.
              (eca-chat--expandable-content-toggle "r1" t t)
              (expect (overlay-get ov-content 'face) :to-be nil)
              (expect (eca-chat-test--label-background "r1") :to-be nil)
              (let ((prefix (eca-chat-test--label-prefix "r1")))
                (dotimes (pos (length prefix))
                  (expect (memq tint (eca-chat-test--faces-at prefix pos)) :to-be nil)))))
        (kill-buffer buf))))

  (it "tint the approval lines of a tool call like its label"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            ;; Open for its approval.
            (eca-chat-test--render-tool-call session buf "toolCallRun" "t1" :manualApproval t)
            (let ((tint (eca-chat--expandable-tint-face 'eca-chat-tool-call-pending-face))
                  (prefix (eca-chat-test--approval-line-prefix)))
              (expect (overlay-get (eca-chat-test--label-background "t1") 'face) :to-be tint)
              (expect (memq tint (eca-chat-test--faces-at prefix 0)) :to-be-truthy)
              ;; Collapsed, the approval lines lose it.
              (eca-chat--expandable-content-toggle "t1" t t)
              (expect (memq tint (eca-chat-test--faces-at
                                  (eca-chat-test--approval-line-prefix) 0))
                      :to-be nil)))
        (kill-buffer buf))))

  (it "follow the state of an open tool call"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-shrink-called-tools nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (cl-flet ((render (type &rest props)
                        (eca-chat-test--capture-timers
                         (lambda ()
                           (apply #'eca-chat-test--render-tool-call
                                  session buf type "t1" props))))
                      (tinted-p (face)
                        (let ((ov-content (eca-chat-test--block-ov-content "t1")))
                          (and (eq face (overlay-get ov-content 'face))
                               (eq face (overlay-get (eca-chat-test--label-background "t1")
                                                     'face))
                               (memq face (eca-chat-test--faces-at
                                           (eca-chat-test--line-prefix-at "Tool:") 0))))))
              (render "toolCallRun" :manualApproval t)
              (expect (tinted-p (eca-chat--expandable-tint-face 'eca-chat-tool-call-pending-face))
                      :to-be-truthy)
              (render "toolCallRunning")
              (expect (tinted-p (eca-chat--expandable-tint-face 'eca-chat-tool-call-running-face))
                      :to-be-truthy)
              (render "toolCalled" :error t)
              (expect (tinted-p (eca-chat--expandable-tint-face 'eca-chat-tool-call-error-face))
                      :to-be-truthy)
              ;; No trace of the former states.
              (dolist (face (list 'eca-chat-tool-call-pending-face
                                  'eca-chat-tool-call-running-face))
                (expect (memq (eca-chat--expandable-tint-face face)
                              (eca-chat-test--faces-at (eca-chat-test--line-prefix-at "Tool:") 0))
                        :to-be nil))))
        (eca-chat--tool-call-elapsed-stop-all)
        (kill-buffer buf))))

  (it "keep the label of an open block on its background as it changes"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Let me think."))
            (eca-chat--expandable-content-toggle "r1" t nil)
            ;; The label is inserted anew.
            (eca-chat-test--render-assistant
             session buf (list :type "reasonFinished" :id "r1" :totalTimeMs 1000))
            (let ((label (eca-chat-test--label-background "r1")))
              (expect (overlay-start label) :to-equal (eca-chat-test--label-start "r1"))
              (expect (buffer-substring-no-properties (overlay-start label) (overlay-end label))
                      :to-match "\\`Thought .*\n\\'")
              (expect (memq (overlay-get label 'face)
                            (eca-chat-test--faces-at (eca-chat-test--label-prefix "r1") 1))
                      :to-be-truthy)))
        (kill-buffer buf))))

  (it "tint a nested block from its own bar, the parent's background before"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat-test--stream-reasoning session buf "r1" '("Nested") "sub-1")
            (eca-chat--expandable-content-toggle "r1" t nil)
            (let* ((parent (overlay-get (eca-chat-test--block-ov-content "sub-1") 'face))
                   (tint (overlay-get (eca-chat-test--block-ov-content "r1") 'face))
                   (label (eca-chat-test--label-prefix "r1"))
                   (content (eca-chat-test--line-prefix-at "Nested")))
              (expect parent :to-be (eca-chat--expandable-tint-face
                                     'eca-chat-subagent-tool-call-bar-face))
              ;; Of the color of its bar, but a face of its own.
              (expect tint :to-be (eca-chat--expandable-tint-face 'eca-chat-reason-label-face t))
              (expect tint :not :to-be (eca-chat--expandable-tint-face 'eca-chat-reason-label-face))
              (dolist (prefix (list label content))
                (let ((bar (eca-chat-test--bar-index prefix 1)))
                  (dotimes (pos (length prefix))
                    (let ((faces (eca-chat-test--faces-at prefix pos)))
                      (if (< pos bar)
                          (progn
                            (expect (memq tint faces) :to-be nil)
                            (expect (memq parent faces) :to-be-truthy))
                        ;; Its own one first, over the one of the parent.
                        (expect (memq tint faces) :to-be-truthy)
                        (expect (length (memq tint faces))
                                :to-be-greater-than (length (memq parent faces))))))))
              ;; Its label over the background of the parent.
              (expect (overlay-get (eca-chat-test--label-background "r1") 'priority)
                      :to-be-greater-than
                      (overlay-get (eca-chat-test--block-ov-content "sub-1") 'priority))))
        (kill-buffer buf))))

  (it "repaint the start of the nested lines when their parent fails"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-shrink-called-tools nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat-test--stream-reasoning session buf "r1" '("Nested") "sub-1")
            (eca-chat--expandable-content-toggle "r1" t nil)
            (apply #'eca-chat-test--render-tool-call session buf "toolCalled" "sub-1"
                   :error t eca-chat-test--subagent-props)
            (let ((failed (eca-chat--expandable-tint-face 'eca-chat-tool-call-error-face))
                  (subagent (eca-chat--expandable-tint-face
                             'eca-chat-subagent-tool-call-bar-face))
                  (tint (eca-chat--expandable-tint-face 'eca-chat-reason-label-face t))
                  (prefix (eca-chat-test--line-prefix-at "Nested")))
              (expect (overlay-get (eca-chat-test--block-ov-content "sub-1") 'face)
                      :to-be failed)
              (expect (memq failed (eca-chat-test--faces-at prefix 0)) :to-be-truthy)
              (expect (memq subagent (eca-chat-test--faces-at prefix 0)) :to-be nil)
              ;; The nested block keeps its own.
              (expect (car (eca-chat-test--faces-at prefix 4)) :to-be tint)))
        (eca-chat--tool-call-elapsed-stop-all)
        (kill-buffer buf))))

  (it "tint user messages with the color of their bar, their header too"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "first line\nsecond line" "u1")
            (let* ((tint (eca-chat--expandable-tint-face 'eca-chat-user-message-bar-face))
                   (ov-label (eca-chat--get-expandable-content "u1"))
                   (end (overlay-start (overlay-get ov-label
                                                    'eca-chat--expandable-content-ov-content)))
                   (background (seq-find (lambda (ov) (eq tint (overlay-get ov 'face)))
                                         (overlays-in (point-min) (point-max))))
                   (prefix (get-char-property (overlay-start ov-label) 'line-prefix)))
              (expect (overlay-start background) :to-equal (overlay-start ov-label))
              (expect (overlay-end background) :to-equal end)
              (expect (memq tint (eca-chat-test--faces-at prefix 1)) :to-be-truthy)
              ;; Its actions keep the background of their pill.
              (goto-char (point-min))
              (search-forward "rollback")
              (expect (-some (lambda (ov) (overlay-get ov 'eca-button-pill))
                             (overlays-at (match-beginning 0)))
                      :to-be-truthy)))
        (kill-buffer buf))))

  (it "tint the pills of the actions of user messages with the color of their bar"
    ;; Like the background of the header they sit on, which pills of
    ;; another color stood out of.  Flags and images have no background
    ;; to match, their actions keep their color.
    (let ((color (face-attribute 'eca-chat-user-message-bar-face :foreground)))
      (spy-on 'eca-safe-face-background :and-return-value "#000000")
      (unwind-protect
          (progn
            (set-face-attribute 'eca-chat-user-message-bar-face nil :foreground "#ff0000")
            ;; 20% of the red of the bar over the black background.
            (expect (plist-get (eca--button-face-attributes
                                'eca-chat-user-message-action-face)
                               :background)
                    :to-equal "#330000")
            (dolist (face '(eca-chat-flag-action-face eca-chat-image-action-face))
              (expect (face-foreground face nil t) :not :to-equal "#ff0000")))
        (set-face-attribute 'eca-chat-user-message-bar-face nil :foreground color)))))

;; ---------------------------------------------------------------------------
;; Background job tool calls
;; ---------------------------------------------------------------------------

(defun eca-chat-test--job (status &rest props)
  "Return a job of STATUS that the tool call bg-1 started, with PROPS.
PROPS override its defaults, as `jobs/updated' tells them."
  (append props
          (list :id "job-1" :type "shell" :status status
                :label "npm run dev" :summary "dev-server"
                :startedAt "2026-01-01T00:00:00.000Z" :elapsed "1m12s"
                :exitCode nil :chatId "chat-1" :chatLabel "Chat"
                :toolCallId "bg-1")))

(defun eca-chat-test--background-tool-call (&rest props)
  "Return the toolCalled content of bg-1, which started a job, with PROPS."
  (append props
          (list :arguments (list :command "npm run dev" :background "dev-server")
                :details (list :type "generic" :background t))
          (eca-chat-test--tool-call-content "toolCalled" "bg-1")))

(defun eca-chat-test--tell-jobs (session &rest jobs)
  "Make the server of SESSION tell JOBS, like `jobs/updated'."
  (eca-jobs--handle-jobs-updated session (list :jobs (vconcat jobs))))

(defun eca-chat-test--job-duration-overlay ()
  "Return the overlay showing how long a job has run, or nil."
  (seq-find (lambda (ov) (overlay-get ov 'eca-chat--job-duration))
            (overlays-in (point-min) (point-max))))

(defvar eca-chat-test--job-elapsed nil
  "Seconds the running jobs have run, in `eca-chat-test--with-job-chat'.")

(defmacro eca-chat-test--with-job-chat (&rest body)
  "Run BODY in the chat buffer `buf' of `session', chat-1.
Its timers are never activated, see `eca-chat-test--capture-timers',
and its running jobs have run `eca-chat-test--job-elapsed' seconds,
72 unless BODY sets it."
  (declare (indent 0) (debug t))
  `(let* ((session (make-eca--session))
          (buf (eca-chat-test--make-tab-chat session "chat-1"))
          (eca-chat-test--job-elapsed 72))
     (spy-on 'eca-jobs--elapsed-seconds
             :and-call-fake (lambda (_started-at) eca-chat-test--job-elapsed))
     (unwind-protect
         (eca-chat--with-current-buffer buf
           (eca-chat-test--capture-timers (lambda () ,@body)))
       (with-current-buffer buf
         (eca-chat--background-job-timer-stop))
       (kill-buffer buf))))

(describe "background job tool calls"

  (it "shows the job's symbol instead of the launch result when requested"
    (eca-chat-test--with-job-chat
      (let ((eca-chat-show-tool-call-status-symbols t)
            (eca-chat-mcp-tool-call-loading-symbol "RUN")
            (eca-chat-mcp-tool-call-error-symbol "FAIL"))
        (setf (eca--session-jobs session) (list (eca-chat-test--job "running")))
        (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
        (expect (eca-chat-test--label-line "bg-1") :to-match "RUN dev-server")
        (eca-chat-test--tell-jobs session (eca-chat-test--job "failed" :exitCode 1))
        (expect (eca-chat-test--label-line "bg-1") :to-match "FAIL dev-server  exit 1"))))

  (it "tell a running job in a button, with how long it has run"
    (eca-chat-test--with-job-chat
      (setf (eca--session-jobs session) (list (eca-chat-test--job "running")))
      (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
      ;; Without the time of the tool call, nor an icon.
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  dev-server  1m 12s   kill ")
      (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "bg-1"))
              :to-be 'eca-chat-tool-call-job-running-face)
      (expect (eca-chat-test--property-at "dev-server" 'face)
              :to-be (eca--button-face 'eca-chat-tool-call-job-running-face))
      (expect (eca-chat-test--property-at "dev-server" 'help-echo)
              :to-equal "Show the output of job job-1 (dev-server)")
      (expect (eca-chat-test--property-at "kill" 'help-echo)
              :to-equal "Kill job job-1 (dev-server)")))

  (it "show the output of the job and kill it, once confirmed, from its buttons"
    (eca-chat-test--with-job-chat
      (let ((confirmed nil))
        (spy-on 'eca-jobs--view-output-by-id)
        (spy-on 'eca-jobs--kill)
        (spy-on 'y-or-n-p :and-call-fake (lambda (&rest _) confirmed))
        (setf (eca--session-jobs session) (list (eca-chat-test--job "running")))
        (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
        (funcall (eca-chat-test--property-at "dev-server" 'eca-button-on-action))
        (expect 'eca-jobs--view-output-by-id :to-have-been-called-with session "job-1")
        (funcall (eca-chat-test--property-at "kill" 'eca-button-on-action))
        (expect 'y-or-n-p :to-have-been-called-with "Kill job job-1 (dev-server)? ")
        (expect 'eca-jobs--kill :not :to-have-been-called)
        (setq confirmed t)
        (funcall (eca-chat-test--property-at "kill" 'eca-button-on-action))
        (expect 'eca-jobs--kill :to-have-been-called-with session "job-1"))))

  (it "tell how their job ended and how long it ran, in its color"
    (dolist (case (list (list (eca-chat-test--job "completed" :exitCode 0 :elapsed "2m31s")
                              "dev-server  2m 31s" 'eca-chat-tool-call-success-face)
                        (list (eca-chat-test--job "failed" :exitCode 1 :elapsed "48s")
                              "dev-server  exit 1 · 48s" 'eca-chat-tool-call-error-face)
                        (list (eca-chat-test--job "killed" :elapsed "1h3m")
                              "dev-server  killed · 1h 3m" 'eca-chat-tool-call-job-killed-face)))
      (eca-chat-test--with-job-chat
        (setf (eca--session-jobs session) (list (car case)))
        (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
        ;; Nothing left to kill.
        (expect (eca-chat-test--label-line "bg-1")
                :to-equal (format "Called tool: testServer__testTool  %s " (nth 1 case)))
        (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "bg-1"))
                :to-be (nth 2 case))
        (expect (eca-chat-test--property-at "dev-server" 'face)
                :to-be (eca--button-face (nth 2 case)))
        (expect (eca-chat-test--property-at "dev-server" 'eca-button-on-action)
                :to-be-truthy))))

  (it "name their job by its description, else by its id"
    (eca-chat-test--with-job-chat
      (setf (eca--session-jobs session)
            (list (eca-chat-test--job "completed" :summary (make-string 40 ?a))))
      (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
      ;; Long ones are cut.
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal (format "Called tool: testServer__testTool  %s…  1m 12s "
                                (make-string 29 ?a)))
      (setf (eca--session-jobs session)
            (list (eca-chat-test--job "completed" :summary nil)))
      (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  dev-server  1m 12s ")
      (eca-chat-test--render-assistant
       session buf (eca-chat-test--background-tool-call :arguments (list :background t)))
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  job-1  1m 12s ")))

  (it "redraw the tool call, and its bar, as the server tells of its job"
    (eca-chat-test--with-job-chat
      (let ((eca-chat-shrink-called-tools nil))
        (eca-chat-test--tell-jobs session (eca-chat-test--job "running"))
        (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
        (eca-chat--expandable-content-toggle "bg-1" t nil)
        (eca-chat-test--tell-jobs session (eca-chat-test--job "failed" :exitCode 2 :elapsed "3m"))
        (expect (eca-chat-test--label-line "bg-1")
                :to-equal "Called tool: testServer__testTool  dev-server  exit 2 · 3m ")
        (dolist (prefix (list (eca-chat-test--label-prefix "bg-1")
                              (eca-chat-test--line-prefix-at "Tool:")))
          (expect (eca-chat-test--bar-face prefix) :to-be 'eca-chat-tool-call-error-face))
        ;; Still open.
        (expect (eca-chat-test--block-shown "bg-1") :to-match "Tool:")
        ;; Once the model learned how it ended, the server no longer
        ;; tells it: it keeps its last state.
        (eca-chat-test--tell-jobs session)
        (expect (eca-chat-test--label-line "bg-1")
                :to-equal "Called tool: testServer__testTool  dev-server  exit 2 · 3m "))))

  (it "tell a job the chat doesn't know by its name only, until it does"
    (eca-chat-test--with-job-chat
      ;; Like those of a chat resumed after ECA restarted.
      (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  dev-server ")
      (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "bg-1"))
              :to-be 'eca-chat-tool-call-job-killed-face)
      ;; With nothing to do, nor to count.
      (expect (eca-chat-test--property-at "dev-server" 'eca-button-on-action) :to-be nil)
      (expect eca-chat--background-job-timer :to-be nil)
      (eca-chat-test--tell-jobs session (eca-chat-test--job "running"))
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  dev-server  1m 12s   kill ")
      (expect (eca-chat-test--property-at "dev-server" 'eca-button-on-action)
              :to-be-truthy)))

  (it "look like any failed tool call when they failed to start a job"
    (eca-chat-test--with-job-chat
      (eca-chat-test--render-assistant
       session buf (eca-chat-test--background-tool-call :error t))
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool")
      (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "bg-1"))
              :to-be 'eca-chat-tool-call-error-face)
      ;; A job that failed right away is told, though.
      (setf (eca--session-jobs session)
            (list (eca-chat-test--job "failed" :exitCode 127 :elapsed "0s")))
      (eca-chat-test--render-assistant
       session buf (eca-chat-test--background-tool-call :error t))
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  dev-server  exit 127 · 0s ")))

  (it "count how long their job has run without changing the text"
    (eca-chat-test--with-job-chat
      (setf (eca--session-jobs session) (list (eca-chat-test--job "running")))
      (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
      (let ((text (buffer-string))
            (modified (buffer-chars-modified-tick))
            (undo buffer-undo-list))
        (setq eca-chat-test--job-elapsed 75)
        (eca-chat--background-job-tick)
        (let ((ov (eca-chat-test--job-duration-overlay)))
          ;; Over the time, in the look of its button.
          (expect (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))
                  :to-equal "1m 12s")
          (expect (overlay-get ov 'display) :to-equal "1m 15s")
          (expect (get-text-property 0 'face (overlay-get ov 'display))
                  :to-be (eca--button-face 'eca-chat-tool-call-job-running-face)))
        ;; So the undo of the prompt keeps working.
        (expect (buffer-chars-modified-tick) :to-equal modified)
        (expect buffer-undo-list :to-be undo)
        (expect (buffer-string) :to-equal text))
      ;; Gone with the job.
      (eca-chat-test--tell-jobs session (eca-chat-test--job "completed" :exitCode 0 :elapsed "2m"))
      (expect (eca-chat-test--job-duration-overlay) :to-be nil)
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  dev-server  2m ")))

  (it "count every second while a job runs and the chat shows, across turns"
    (eca-chat-test--with-job-chat
      (spy-on 'eca-chat--background-job-tick)
      (let ((timer (car (eca-chat-test--capture-timers
                         (lambda ()
                           (eca-chat-test--tell-jobs session (eca-chat-test--job "running"))
                           (eca-chat-test--render-assistant
                            session buf (eca-chat-test--background-tool-call)))))))
        (expect (car timer) :to-equal 1)
        (expect eca-chat--background-job-timer :to-be (nth 3 timer))
        ;; Not while the chat doesn't show.
        (eca-chat-test--run-timer timer)
        (expect 'eca-chat--background-job-tick :not :to-have-been-called)
        (save-window-excursion
          (switch-to-buffer buf)
          ;; Nor during redisplay (#335).
          (let ((inhibit-redisplay t))
            (eca-chat-test--run-timer timer))
          (expect 'eca-chat--background-job-tick :not :to-have-been-called)
          (eca-chat-test--run-timer timer)
          (expect 'eca-chat--background-job-tick :to-have-been-called-times 1))
        ;; The end of a turn leaves it on, the end of the job stops it.
        (eca-chat--tool-call-elapsed-stop-all)
        (expect eca-chat--background-job-timer :to-be (nth 3 timer))
        (eca-chat-test--tell-jobs session (eca-chat-test--job "completed" :exitCode 0
                                                              :elapsed "2m"))
        (expect eca-chat--background-job-timer :to-be nil))))

  (it "forget their jobs when the chat is cleared"
    (eca-chat-test--with-job-chat
      (eca-chat-test--tell-jobs session (eca-chat-test--job "running"))
      (eca-chat-test--render-assistant session buf (eca-chat-test--background-tool-call))
      (expect eca-chat--background-job-timer :to-be-truthy)
      (eca-chat--clear)
      (expect eca-chat--background-job-timer :to-be nil)
      (expect eca-chat--background-jobs :to-be nil)))

  (it "redraw the jobs of the tool calls nested in a subagent"
    (eca-chat-test--with-job-chat
      ;; A subagent tells its own chat, shown in the chat of its parent.
      (eca-chat-test--subagent-block "sub-1")
      (eca-chat--expandable-content-toggle "sub-1" t nil)
      (eca-chat-test--tell-jobs session (eca-chat-test--job "running" :chatId "chat-2"))
      (eca-chat--render-content session buf "assistant"
                                (eca-chat-test--background-tool-call) nil "sub-1" "chat-2")
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  dev-server  1m 12s   kill ")
      (eca-chat-test--tell-jobs session (eca-chat-test--job "completed" :chatId "chat-2"
                                                            :exitCode 0 :elapsed "5s"))
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  dev-server  5s ")
      (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "bg-1") 1)
              :to-be 'eca-chat-tool-call-success-face)
      ;; Collapsed, the subagent keeps it for when it opens again.
      (eca-chat--expandable-content-toggle "sub-1" t t)
      (eca-chat-test--tell-jobs session (eca-chat-test--job "killed" :chatId "chat-2"
                                                            :elapsed "6s"))
      (eca-chat--expandable-content-toggle "sub-1" t nil)
      (expect (eca-chat-test--label-line "bg-1")
              :to-equal "Called tool: testServer__testTool  dev-server  killed · 6s "))))

(describe "eca-chat--format-duration"

  (it "tells seconds, then minutes, then hours"
    (expect (eca-chat--format-duration 0) :to-equal "0s")
    (expect (eca-chat--format-duration 59) :to-equal "59s")
    (expect (eca-chat--format-duration 60) :to-equal "1m")
    (expect (eca-chat--format-duration 151) :to-equal "2m 31s")
    (expect (eca-chat--format-duration 3599) :to-equal "59m 59s")
    (expect (eca-chat--format-duration 3600) :to-equal "1h")
    (expect (eca-chat--format-duration 7980) :to-equal "2h 13m")
    ;; Seconds no longer matter then.
    (expect (eca-chat--format-duration 7999) :to-equal "2h 13m")))

(describe "eca-chat-expandable-block-arrows"

  (it "marks blocks with arrows instead of a bar"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-expandable-block-arrows t))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--stream-reasoning session buf "r1" '("Let me think."))
            (let ((prefix (eca-chat-test--label-prefix "r1")))
              (expect (substring-no-properties prefix)
                      :to-equal eca-chat-expandable-block-open-symbol)
              (expect (get-text-property 0 'face prefix)
                      :to-be 'eca-chat-reason-label-face))
            (eca-chat--expandable-content-toggle "r1" t nil)
            (expect (substring-no-properties (eca-chat-test--label-prefix "r1"))
                    :to-equal eca-chat-expandable-block-close-symbol)
            (let ((ov (eca-chat-test--block-ov-content "r1")))
              (expect (eca-chat-test--block-line-prefix "r1" "think")
                      :to-equal "   ")
              (expect (substring-no-properties
                       (get-text-property (overlay-start ov) 'wrap-prefix))
                      :to-equal "   ")
              (expect (get-text-property (1- (overlay-end ov)) 'line-prefix)
                      :to-be nil)))
        (kill-buffer buf))))

  (it "shows the arrows of tool calls in the color of their label"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-expandable-block-arrows t))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-call session buf "toolCallRun" "t1"
                                             :manualApproval t)
            ;; On the background of the block, open for the approval.
            (expect (memq 'eca-chat-mcp-tool-call-label-face
                          (ensure-list (get-text-property
                                        0 'face (eca-chat-test--label-prefix "t1"))))
                    :to-be-truthy)
            (expect (eca-chat-test--approval-line-prefix) :to-equal "   ")
            (eca-chat-test--render-tool-call session buf "toolCalled" "t1" :error t)
            (expect (get-text-property 0 'face (eca-chat-test--label-prefix "t1"))
                    :to-be 'eca-chat-mcp-tool-call-label-face)
            ;; Which don't tell the state, unlike the bar: the symbol does.
            (expect (buffer-substring-no-properties
                     (eca-chat-test--label-start "t1")
                     (save-excursion (goto-char (eca-chat-test--label-start "t1"))
                                     (line-end-position)))
                    :to-equal (concat "Called tool: testServer__testTool "
                                      eca-chat-mcp-tool-call-error-symbol)))
        (kill-buffer buf))))

  (it "indents nested blocks under the arrow of their parent"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-expandable-block-arrows t)
          (no-arrow (make-string (length eca-chat-expandable-block-open-symbol) ?\s)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-assistant
             session buf (list :type "reasonStarted" :id "r1"))
            (expect (eca-chat-test--label-prefix "r1") :to-be nil)
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat-test--render-assistant
             session buf (list :type "reasonStarted" :id "r2") "sub-1")
            ;; Spaces in place of the arrow line it up with the labels
            ;; of the blocks around it.
            (expect (substring-no-properties (eca-chat-test--label-prefix "r2"))
                    :to-equal (concat "   " no-arrow))
            (eca-chat-test--render-assistant
             session buf (list :type "reasonText" :id "r2" :text "Nested.") "sub-1")
            (expect (substring-no-properties (eca-chat-test--label-prefix "r2"))
                    :to-equal (concat "   " eca-chat-expandable-block-open-symbol))
            (eca-chat--expandable-content-toggle "r2" t nil)
            (expect (eca-chat-test--block-line-prefix "r2" "Nested.")
                    :to-equal "      "))
        (kill-buffer buf))))

  (it "keeps the bar of user messages"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (eca-chat-expandable-block-arrows t))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-user-message buf "a question" "u1")
            (expect (eca-chat-test--user-bar-overlay buf) :to-be-truthy)
            (goto-char (point-min))
            (search-forward "a question")
            (expect (substring-no-properties
                     (get-char-property (match-beginning 0) 'line-prefix))
                    :to-equal "▍ "))
        (kill-buffer buf))))

  (it "keeps the bar of flags, which have nothing to expand"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (eca-chat-expandable-block-arrows t))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (goto-char (point-min))
            (search-forward "checkpoint")
            (expect (substring-no-properties
                     (get-char-property (match-beginning 0) 'line-prefix))
                    :to-equal "▍ "))
        (kill-buffer buf)))))

;; ---------------------------------------------------------------------------
;; Approval buttons and buttons drawn as pills
;; ---------------------------------------------------------------------------

(defun eca-chat-test--line-after-label (id)
  "Return the text of the line after the label of block ID."
  (save-excursion
    (goto-char (eca-chat-test--label-start id))
    (forward-line 1)
    (buffer-substring-no-properties (point) (line-end-position))))

(defun eca-chat-test--label-line (id)
  "Return the text of the label line of block ID."
  (save-excursion
    (goto-char (eca-chat-test--label-start id))
    (buffer-substring-no-properties (point) (line-end-position))))

(defun eca-chat-test--property-at (string prop)
  "Return PROP of the first STRING of the buffer."
  (save-excursion
    (goto-char (point-min))
    (search-forward string)
    (get-text-property (match-beginning 0) prop)))

(defconst eca-chat-test--shell-props
  (list :arguments (list :command "git status && ls")
        :details (list :type "shellCommand"
                       :commands (vector (list :command "git" :args ["status"]
                                               :approvalKey "git")
                                         (list :command "ls" :args []
                                               :approvalKey "ls"))))
  "Properties making a test tool call a shell command of two commands.")

(defun eca-chat-test--approvals ()
  "Return the params of each `chat/toolCallApprove' notified so far."
  (mapcar (lambda (args) (plist-get (cdr args) :params))
          (seq-filter (lambda (args)
                        (equal (plist-get (cdr args) :method)
                               "chat/toolCallApprove"))
                      (spy-calls-all-args 'eca-api-notify))))

(defun eca-chat-test--receive-params (session params)
  "Deliver PARAMS for SESSION like the server notification does."
  (eca-chat-content-received
   session (append params (list :role "assistant"))))

(defun eca-chat-test--receive-all (session chat-params contents)
  "Deliver each content of CONTENTS for SESSION with CHAT-PARAMS."
  (dolist (content contents)
    (eca-chat-test--receive-params
     session (append chat-params (list :content content)))))

(defun eca-chat-test--prepare-batch (session ids &optional chat-params)
  "Prepare tool calls IDS for SESSION and ask approval for the first.
CHAT-PARAMS default to the top-level chat \"chat-1\"."
  (let ((chat-params (or chat-params (list :chatId "chat-1"))))
    (eca-chat-test--receive-all
     session chat-params
     (append (mapcar (lambda (id)
                       (eca-chat-test--tool-call-content "toolCallPrepare" id))
                     ids)
             (list (eca-chat-test--tool-call-content
                    "toolCallRun" (car ids) t))))))

(defmacro eca-chat-test--with-accept-batch-chat (bindings &rest body)
  "Run BODY with a live chat buffer of an ECA session.
BINDINGS is (SESSION BUF): the symbols bound to them.  BUF may be
named `_buf' when BODY does not use it."
  (declare (indent 1) (debug (sexp body)))
  (let ((session (car bindings))
        (buf (cadr bindings))
        (chat-buf (make-symbol "chat-buf")))
    `(let* ((,chat-buf (eca-chat-test--make-render-buffer))
            (,buf ,chat-buf)
            (,session (make-eca--session))
            (inhibit-message t))
       (unwind-protect
           (eca-chat--with-current-buffer ,chat-buf
             (setf (eca--session-chats ,session)
                   (list (cons "chat-1" ,chat-buf)))
             (spy-on 'eca-session :and-return-value ,session)
             (spy-on 'eca-assert-session-running)
             (spy-on 'eca-chat--get-active-buffer :and-return-value ,chat-buf)
             (spy-on 'eca-chat--get-chat-buffer :and-return-value ,chat-buf)
             (spy-on 'eca--session-workspace-folders :and-return-value nil)
             (spy-on 'eca-api-notify)
             ,@body)
         (kill-buffer ,chat-buf)))))

(describe "specialized tool call arguments"

  (it "marks a continued agent, not a new one with a subagent chat id"
    (eca-chat-test--with-accept-batch-chat (session buf)
      (let ((props '(:summary "explorer: checking tests"
                     :details (:type "subagent" :subagentChatId "subagent-one"
                               :model "model" :variant "high" :step 3))))
        (apply #'eca-chat-test--render-tool-call session buf "toolCalled" "one"
               :arguments '(:agent "explorer" :task "Check tests") props)
        (expect (eca-chat-test--label-line "one") :not :to-match "resume")
        (apply #'eca-chat-test--render-tool-call session buf "toolCalled" "two"
               :arguments '(:agent "explorer" :activity "checking tests"
                            :task "Check again" :chat_id "subagent-one"
                            :model "model" :variant "high" :budget 7)
               :outputs [(:text "Subagent chat_id: subagent-one\n\nReport")] props)
        (eca-chat--refresh-subagent-usage-label "two")
        (expect (eca-chat-test--label-line "two")
                :to-match "explorer (resumed): checking tests (3 steps)")
        (eca-chat--expandable-content-toggle "two" t nil)
        (let ((body (eca-chat-test--block-shown "two")))
          (expect body :to-match "budget: 7")
          (expect body :to-match "Report")
          (expect body :not :to-match "subagent-one\\|chat_id\\|activity:\\|  model:")))))

  (it "does not claim a pending or rejected continuation succeeded"
    (eca-chat-test--with-accept-batch-chat (session buf)
      (dolist (type '("toolCallRun" "toolCallRejected"))
        (eca-chat-test--render-tool-call
         session buf type "one" :manualApproval (equal type "toolCallRun")
         :summary "explorer" :arguments '(:agent "explorer" :chat_id "previous")
         :details '(:type "subagent" :subagentChatId "previous"))
        (expect (eca-chat-test--label-line "one") :to-match "explorer (resume)"))))

  (it "shows the replacement scope and extra options alongside the diff"
    (eca-chat-test--with-accept-batch-chat (session buf)
      (dolist (name '("edit_file" "preview_file_change"))
        (eca-chat-test--render-tool-call
         session buf "toolCallRun" name :name name :manualApproval t
         :arguments '(:path "/a.el" :original_content "old" :new_content "new"
                      :all_occurrences t :strict nil)
         :details '(:type "fileChange" :path "/a.el" :diff "-old\n+new"))
        (let ((body (eca-chat-test--block-shown name)))
          (expect body :to-match "All occurrences: yes")
          (expect body :to-match "strict: nil")
          (expect body :to-match (regexp-quote "-old\n+new"))
          (expect body :not :to-match "_content:\\|path:\\|all_occurrences:")))))

  (it "shows MCP options but not the file content already in the diff"
    (eca-chat-test--with-accept-batch-chat (session buf)
      (eca-chat-test--render-tool-call
       session buf "toolCalled" "edit" :name "clojure_edit"
       :arguments '(:file_path "/a.clj" :content "new" :operation "replace")
       :details '(:type "fileChange" :path "/a.clj" :diff "+new"))
      (eca-chat--expandable-content-toggle "edit" t nil)
      (let ((body (eca-chat-test--block-shown "edit")))
        (expect body :to-match "operation: \"replace\"")
        (expect body :not :to-match "file_path:\\|content:\\|All occurrences:"))))

  (it "keeps shell argument values unchanged across updates"
    (eca-chat-test--with-accept-batch-chat (session buf)
      (dolist (type '("toolCallRun" "toolCallRunning" "toolCalled"))
        (eca-chat-test--render-tool-call
         session buf type "shell" :name "shell_command" :summary "$ make"
         :arguments '(:command "make" :working_directory "/work" :timeout 1250
                      :env (:FOO "bar") :retries 0)
         :details '(:type "shellCommand"))
        (eca-chat--expandable-content-toggle "shell" t nil)
        (let ((body (eca-chat-test--block-shown "shell")))
          (expect body :to-match "in /work")
          (expect body :to-match "timeout: 1250\n  env: (:FOO \"bar\")\n  retries: 0")
          (expect body :not :to-match "command:\\|working_directory:")))))

  (it "does not repeat the Git summary"
    (eca-chat-test--with-accept-batch-chat (session buf)
      (eca-chat-test--render-tool-call
       session buf "toolCalled" "git" :name "git" :summary "Git status: files"
       :arguments '(:command "git status" :operation "status" :summary "files")
       :details '(:type "shellCommand"))
      (eca-chat--expandable-content-toggle "git" t nil)
      (let ((body (eca-chat-test--block-shown "git")))
        (expect body :to-match "\\$ git status")
        (expect body :not :to-match "[Aa]rguments:")))))

(describe "tool call approval buttons"

  (it "puts Accept, Always and Reject on one line right under the label"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-call session buf "toolCallRun" "t1"
                                             :manualApproval t)
            (expect (eca-chat-test--line-after-label "t1")
                    :to-equal (concat " Accept  C-c C-a    Always  C-c C-y"
                                      "    Reject  C-c C-r"))
            ;; The long explanations show on hover.
            (expect (eca-chat-test--property-at "Accept" 'help-echo)
                    :to-equal "Accept this tool call")
            (expect (eca-chat-test--property-at "Always" 'help-echo)
                    :to-equal "Accept and remember for this session")
            (expect (eca-chat-test--property-at "Reject" 'help-echo)
                    :to-equal "Reject and tell ECA what to do differently")
            (expect (eca-chat-test--property-at "Accept" 'font-lock-face)
                    :to-be (eca--button-face 'eca-chat-tool-call-accept-face))
            (expect (eca-chat-test--property-at "Reject" 'font-lock-face)
                    :to-be (eca--button-face 'eca-chat-tool-call-reject-face)))
        (kill-buffer buf))))

  (it "names after Always the commands it would remember"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (apply #'eca-chat-test--render-tool-call session buf "toolCallRun" "t1"
                   :manualApproval t eca-chat-test--shell-props)
            (expect (eca-chat-test--line-after-label "t1")
                    :to-match "Always  git, ls C-c C-y")
            (expect (eca-chat-test--property-at "Always" 'help-echo)
                    :to-equal "Accept, remembering git, ls for this session"))
        (kill-buffer buf))))

  (it "leaves Always out when it would remember nothing"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-call
             session buf "toolCallRun" "t1" :manualApproval t
             :arguments (list :command "ls")
             :details (list :type "shellCommand"
                            :commands (vector (list :command "ls" :args []
                                                    :approvalKey "ls" :remembered t))))
            (expect (eca-chat-test--line-after-label "t1")
                    :to-equal " Accept  C-c C-a    Reject  C-c C-r")
            (expect (text-property-any (point-min) (point-max)
                                       'eca-tool-call-pending-approval-accept-and-remember t)
                    :to-be nil))
        (kill-buffer buf))))

  (it "leaves the pending symbol out of the label, the bar telling it"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-call session buf "toolCallRun" "t1"
                                             :manualApproval t)
            (expect (eca-chat-test--label-line "t1")
                    :to-equal "Calling tool: testServer__testTool")
            (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "t1"))
                    :to-be 'eca-chat-tool-call-pending-face))
        (kill-buffer buf))))

  (it "keeps the pending symbol with arrows"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-expandable-block-arrows t))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-call session buf "toolCallRun" "t1"
                                             :manualApproval t)
            (expect (eca-chat-test--label-line "t1")
                    :to-equal (concat "Calling tool: testServer__testTool "
                                      eca-chat-mcp-tool-call-pending-approval-symbol)))
        (kill-buffer buf))))

  (it "leaves the pending symbol out of a subagent waiting on a tool call"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCallRun" "t1" t) nil "sub-1")
            (expect (eca-chat-test--label-line "sub-1")
                    :not :to-match (regexp-quote
                                    eca-chat-mcp-tool-call-pending-approval-symbol))
            (expect (eca-chat-test--bar-face (eca-chat-test--label-prefix "sub-1"))
                    :to-be 'eca-chat-subagent-tool-call-bar-face))
        (kill-buffer buf))))

  (it "runs a button with RET on the padding of its pill"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (eca-chat-test--prepare-batch session '("tool-1"))
      (goto-char (text-property-any (point-min) (point-max)
                                    'eca-tool-call-pending-approval-accept t))
      (expect (char-after) :to-equal ?\s)
      (eca-chat--key-pressed-return)
      (expect (eca-chat-test--approvals)
              :to-equal '((:chatId "chat-1" :toolCallId "tool-1"))))))

(describe "eca-chat-tool-call-accept-next"
  (it "accepts the first tool call waiting for approval"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (eca-chat-test--prepare-batch session '("tool-1"))
      (eca-chat-tool-call-accept-next)
      (expect (eca-chat-test--approvals)
              :to-equal '((:chatId "chat-1" :toolCallId "tool-1"))))))

(describe "eca-chat-tool-call-reject-next"
  (it "rejects the first tool call waiting for approval"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (eca-chat-test--prepare-batch session '("tool-1"))
      (eca-chat-tool-call-reject-next)
      (expect (mapcar (lambda (args) (plist-get (cdr args) :params))
                      (seq-filter (lambda (args)
                                    (equal (plist-get (cdr args) :method)
                                           "chat/toolCallReject"))
                                  (spy-calls-all-args 'eca-api-notify)))
              :to-equal '((:chatId "chat-1" :toolCallId "tool-1"))))))

(defun eca-chat-test--pill-overlays ()
  "Return the overlays drawing pills in the current buffer."
  (seq-filter (lambda (ov) (overlay-get ov 'eca-button-pill))
              (overlays-in (point-min) (point-max))))

(describe "buttons inside open blocks"

  (it "draw their pill with an overlay over the background of the block"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'eca-chat--notify-status-changed)
            (eca-chat-test--add-tool-calls session "tc-1")
            (expect (eca-chat-test--pill-overlays) :to-be nil)
            ;; The question opens the block of its tool call.
            (eca-chat-test--ask session "tc-1" 1 '("A1" "B1"))
            (let ((ovs (eca-chat-test--pill-overlays)))
              ;; Its options and Cancel.
              (expect (length ovs) :to-equal 3)
              (dolist (ov ovs)
                (let* ((pill (get-text-property (overlay-start ov) 'font-lock-face))
                       (fill (overlay-get ov 'face)))
                  (expect (overlay-get ov 'priority) :to-be-greater-than 1)
                  ;; The background and the edge of the pill, without the
                  ;; height of its text: drawn again, it would shrink it.
                  (expect fill :to-be (eca--button-fill-face pill))
                  (expect (face-attribute fill :background)
                          :to-equal (face-attribute pill :background))
                  (expect (face-attribute fill :box) :to-equal (face-attribute pill :box))
                  (expect (face-attribute pill :height) :to-equal 0.9)
                  (expect (face-attribute fill :height) :to-be 'unspecified))))
            ;; They go away with their buttons, and come back once.
            (eca-chat--expandable-content-toggle "tc-1" t t)
            (expect (eca-chat-test--pill-overlays) :to-be nil)
            (eca-chat--expandable-content-toggle "tc-1" t nil)
            (let ((ov-content (eca-chat-test--block-ov-content "tc-1")))
              (eca-chat--overlay-buttons (overlay-start ov-content)
                                         (overlay-end ov-content)))
            (expect (length (eca-chat-test--pill-overlays)) :to-equal 3))
        (kill-buffer buf))))

  (it "covers the approval buttons of a tool call nested in a subagent"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--subagent-block "sub-1")
            (eca-chat--expandable-content-toggle "sub-1" t nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--tool-call-content "toolCallRun" "t1" t) nil "sub-1")
            (let ((accept (text-property-any (point-min) (point-max)
                                             'eca-tool-call-pending-approval-accept t)))
              (expect (-some (lambda (ov) (overlay-get ov 'eca-button-pill))
                             (overlays-at accept))
                      :to-be-truthy)))
        (kill-buffer buf))))

  (it "are not needed by the labels of closed top-level blocks"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-expand-pending-approval-tools nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat-test--render-tool-call session buf "toolCallRun" "t1"
                                             :manualApproval t)
            (expect (eca-chat-test--pill-overlays) :to-be nil))
        (kill-buffer buf))))

  (it "cover the buttons of the label of an open block, on its background"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            ;; Open for its approval.
            (eca-chat-test--render-tool-call session buf "toolCallRun" "t1"
                                             :manualApproval t)
            (let ((accept (text-property-any (point-min) (point-max)
                                             'eca-tool-call-pending-approval-accept t)))
              (expect (-some (lambda (ov) (overlay-get ov 'eca-button-pill))
                             (overlays-at accept))
                      :to-be-truthy)))
        (kill-buffer buf)))))

(describe "links"

  (it "keep the file path of a diff a link rather than a pill"
    (let ((buf (eca-chat-test--make-render-buffer))
          (file (make-temp-file "eca-chat-test" nil ".el"))
          (eca-chat-shrink-called-tools nil))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--render-content
             (make-eca--session) buf "assistant"
             (list :type "toolCalled" :id "tool-1" :name "write_file" :server "eca"
                   :summary "Creating"
                   :details (list :type "fileChange" :path file :diff "+x"
                                  :linesAdded 1 :linesRemoved 0))
             nil)
            (eca-chat--expandable-content-toggle "tool-1" t nil)
            (let ((name (file-name-nondirectory file)))
              (expect (eca-chat-test--property-at (concat "/" name) 'eca-button-on-action)
                      :to-be-truthy)
              (expect (eca-chat-test--property-at (concat "/" name) 'eca-button-pill)
                      :to-be nil)))
        (kill-buffer buf)
        (delete-file file)))))

(defun eca-chat-test--render-url (buf title url)
  "Render into BUF the `url' content of a source at URL named TITLE."
  (with-current-buffer buf
    (eca-chat--render-content (make-eca--session) buf "assistant"
                              (list :type "url" :title title :url url) nil)))

(defun eca-chat-test--render-cited-turn (buf)
  "Render into BUF a turn whose answer cites three sources, one twice.
One of them has no title.  Return the text of BUF before its prompt,
the turn not finished yet."
  (let ((session (make-eca--session))
        (eca-chat-stream-flush-interval nil))
    (eca-chat-test--render-user-message buf "Weather in Kladno?" "u1")
    (with-current-buffer buf
      (eca-chat-test--render-assistant-text session buf "Sunny")
      (eca-chat-test--render-url buf "Forecast" "https://forecast.example")
      (eca-chat-test--render-assistant-text session buf ", windy later.")
      (eca-chat-test--render-url buf "Wind map" "https://wind.example")
      (eca-chat-test--render-url buf nil "https://radar.example")
      (eca-chat-test--render-url buf "Forecast" "https://forecast.example"))
    (eca-chat-test--history-text buf)))

(defconst eca-chat-test--sources-re
  "\n\n🌐 Forecast\n🌐 Wind map\n🌐 https://radar\\.example\n"
  "Regexp matching the sources listed for `eca-chat-test--render-cited-turn'.")

(describe "sources cited by an answer"
  (it "are listed once each under the answer when the turn finishes"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (expect (eca-chat-test--render-cited-turn buf) :not :to-match "🌐")
            (eca-chat-test--finish-turn buf)
            (eca-chat-test--render-user-message buf "And tomorrow?" "u2")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "Sunny, windy later\\." eca-chat-test--sources-re "\n"
                                      eca-chat-test--header-re "And tomorrow\\?\n")))
        (kill-buffer buf))))

  (it "are listed under the answer of a stopped turn too"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-cited-turn buf)
            (eca-chat--render-content (make-eca--session) buf "system"
                                      '(:type "text" :text "\nPrompt stopped\n") nil)
            (eca-chat-test--finish-turn buf 'stopping)
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "Sunny, windy later\\.\n+Prompt stopped"
                                      eca-chat-test--sources-re "\n\\'")))
        (kill-buffer buf))))

  (it "are dropped when the next turn starts before theirs finished"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-cited-turn buf)
            (spy-on 'run-with-timer)
            (eca-chat--set-chat-loading (make-eca--session) t)
            (eca-chat-test--finish-turn buf)
            (expect (eca-chat-test--history-text buf) :not :to-match "🌐"))
        (kill-buffer buf))))

  (it "open on RET or a click anywhere on their line"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-cited-turn buf)
            (eca-chat-test--finish-turn buf)
            (spy-on 'browse-url)
            (goto-char (point-min))
            (search-forward "🌐 Wind map")
            (dolist (pos (list (match-beginning 0) (1- (match-end 0))))
              (goto-char pos)
              (expect (get-text-property pos 'help-echo) :to-equal "https://wind.example")
              ;; A short `mouse-1' click is then a `mouse-2' one.
              (expect (mouse-on-link-p pos) :to-be-truthy)
              (dolist (key (list (kbd "RET") [mouse-2]))
                (expect (key-binding key) :to-be 'push-button)
                (push-button)))
            (expect (spy-calls-all-args 'browse-url)
                    :to-equal (make-list 4 '("https://wind.example"))))
        (kill-buffer buf))))

  (it "stay out of the copy of the answer"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          kill-ring
          kill-ring-yank-pointer)
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-cited-turn buf)
            (eca-chat-test--finish-turn buf)
            (goto-char (point-min))
            (search-forward "Sunny")
            (eca-chat-copy-at-point)
            (expect (current-kill 0 t) :to-equal "Sunny, windy later."))
        (kill-buffer buf))))

  (it "keep their title as sent, not as markdown"
    (with-temp-buffer
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)
        (eca-chat-test--render-url (current-buffer) "**Big** news" "https://news.example")
        (eca-chat--insert-turn-sources)
        (font-lock-ensure)
        (goto-char (point-min))
        (search-forward "**Big** news")
        (expect (text-property-not-all (match-beginning 0) (match-end 0) 'invisible nil)
                :to-be nil)))))

;; ---------------------------------------------------------------------------
;; eca-chat--shell-command-state-face
;; ---------------------------------------------------------------------------

(describe "eca-chat--shell-command-state-face"

  (it "uses the plain face for commands that always ask"
    (expect (eca-chat--shell-command-state-face '(:command "rm"))
            :to-be 'eca-chat-shell-command-face)
    (expect (eca-chat--shell-command-state-face '(:command "rm") t)
            :to-be 'eca-chat-shell-command-face))

  (it "uses the approved face for remembered commands"
    (expect (eca-chat--shell-command-state-face
             '(:command "ls" :approvalKey "ls" :remembered t))
            :to-be 'eca-chat-shell-command-remembered-face))

  (it "uses the pending face while waiting for manual approval"
    (expect (eca-chat--shell-command-state-face
             '(:command "ls" :approvalKey "ls"))
            :to-be 'eca-chat-shell-command-not-remembered-face))

  (it "uses the approved face when the tool call is already approved"
    (expect (eca-chat--shell-command-state-face
             '(:command "ls" :approvalKey "ls") t)
            :to-be 'eca-chat-shell-command-remembered-face))

  (it "propagates the approved state to breakdown lines"
    (let ((line (eca-chat--shell-command-breakdown-line
                 '(:command "ls" :args ["-la"] :approvalKey "ls") "$ " nil t)))
      (expect (get-text-property 2 'font-lock-face line)
              :to-be 'eca-chat-shell-command-remembered-face))))

(defvar eca-chat-test--ws-session nil
  "Session the workspace-root command specs operate on.")

(defun eca-chat-test--add-root (picked)
  "Run `eca-chat-add-workspace-root' as if the user picked PICKED."
  (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) picked)))
    (call-interactively #'eca-chat-add-workspace-root)))

(defun eca-chat-test--remove-root (choose)
  "Run `eca-chat-remove-workspace-root' picking via CHOOSE.
CHOOSE receives the candidate list the command offers."
  (cl-letf (((symbol-function 'completing-read)
             (lambda (_prompt collection &rest _) (funcall choose collection))))
    (call-interactively #'eca-chat-remove-workspace-root)))

(describe "workspace root commands end to end"
  (before-each
    (spy-on 'eca-api-notify)
    (spy-on 'eca-info)
    (spy-on 'eca-warn)
    (spy-on 'force-mode-line-update)
    (setq eca-chat-test--ws-session (make-eca--session))
    ;; Read the variable at call time: specs that rebuild it via
    ;; `eca-create-session' must be seen by the commands under test.
    (spy-on 'eca-session :and-call-fake (lambda () eca-chat-test--ws-session)))

  (after-each
    (setq eca-chat-test--ws-session nil))

  ;; The bug: the dir was added and shown in the mode line, but removing
  ;; it reported "Workspace folder not found".
  (it "removes a dir the user just added"
    (setf (eca--session-workspace-folders eca-chat-test--ws-session)
          (list (expand-file-name "/tmp/root")))
    (eca-chat-test--add-root "/tmp/added/")
    (expect (eca--session-workspace-folders eca-chat-test--ws-session)
            :to-equal (list (expand-file-name "/tmp/root")
                            (expand-file-name "/tmp/added")))
    (eca-chat-test--remove-root #'cadr)
    (expect (eca--session-workspace-folders eca-chat-test--ws-session)
            :to-equal (list (expand-file-name "/tmp/root"))))

  (it "removes a dir added in ~ form"
    (setf (eca--session-workspace-folders eca-chat-test--ws-session)
          (list (expand-file-name "/tmp/root")))
    (eca-chat-test--add-root "~/added/")
    (eca-chat-test--remove-root #'cadr)
    (expect (eca--session-workspace-folders eca-chat-test--ws-session)
            :to-equal (list (expand-file-name "/tmp/root"))))

  (it "removes an original session root stored in ~ form"
    (let ((eca--sessions '()))
      (setq eca-chat-test--ws-session (eca-create-session (list "~/root/" "/tmp/other/")))
      (eca-chat-test--add-root "/tmp/added")
      (eca-chat-test--remove-root #'car)
      (expect (eca--session-workspace-folders eca-chat-test--ws-session)
              :to-equal (list (expand-file-name "/tmp/other")
                              (expand-file-name "/tmp/added")))))

  (it "offers no candidate that cannot be removed"
    (dolist (dir '("~/root" "/tmp/other" "/tmp/added"))
      (let ((eca--sessions '()))
        (setq eca-chat-test--ws-session (eca-create-session (list "~/root/" "/tmp/other/")))
        (eca-chat-test--add-root "/tmp/added/")
        (let ((stored (directory-file-name (expand-file-name dir)))
              (before (eca--session-workspace-folders eca-chat-test--ws-session)))
          (eca-chat-test--remove-root
           (lambda (candidates) (--first (string= it stored) candidates)))
          (expect (eca--session-workspace-folders eca-chat-test--ws-session)
                  :to-equal (remove stored before))))))

  (it "keeps the mode line in sync with what can be removed"
    (setf (eca--session-workspace-folders eca-chat-test--ws-session)
          (list (expand-file-name "/tmp/root")))
    (expect (eca-chat--mode-line-module eca-chat-test--ws-session :remove-workspace-button)
            :to-be nil)
    (eca-chat-test--add-root "/tmp/added/")
    (expect (eca-chat--mode-line-module eca-chat-test--ws-session :remove-workspace-button)
            :not :to-be nil)
    (eca-chat-test--remove-root #'cadr)
    (expect (eca-chat--mode-line-module eca-chat-test--ws-session :remove-workspace-button)
            :to-be nil)))

(describe "eca-chat--rollback-prompt-text"

  (it "returns the rolled-back text when there is no draft"
    (with-temp-buffer
      (expect (eca-chat--rollback-prompt-text "redo this") :to-equal "redo this")))

  (it "returns nil when both text and draft are empty"
    (with-temp-buffer
      (expect (eca-chat--rollback-prompt-text nil) :to-be nil)
      (expect (eca-chat--rollback-prompt-text "   ") :to-be nil)))

  (it "appends the draft after the rolled-back text"
    (let ((buf (eca-chat-test--make-prompt-buffer "draft edit")))
      (unwind-protect
          (with-current-buffer buf
            (expect (eca-chat--rollback-prompt-text "old msg")
                    :to-equal "old msg\n\ndraft edit"))
        (kill-buffer buf))))

  (it "keeps a lone draft when there is no rolled-back text"
    (let ((buf (eca-chat-test--make-prompt-buffer "draft edit")))
      (unwind-protect
          (with-current-buffer buf
            (expect (eca-chat--rollback-prompt-text nil) :to-equal "draft edit"))
        (kill-buffer buf))))

  (it "ignores a whitespace-only draft"
    (let ((buf (eca-chat-test--make-prompt-buffer "   ")))
      (unwind-protect
          (with-current-buffer buf
            (expect (eca-chat--rollback-prompt-text "old msg") :to-equal "old msg"))
        (kill-buffer buf)))))

(describe "eca-chat--rollback"

  (it "refuses to rollback while a prompt runs"
    (with-temp-buffer
      (setq-local eca-chat--chat-loading t)
      (spy-on 'completing-read)
      (spy-on 'eca-api-request-sync)
      (expect (eca-chat--rollback (make-eca--session) "content-1" "old msg")
              :to-throw 'user-error)
      (expect 'completing-read :not :to-have-been-called)
      (expect 'eca-api-request-sync :not :to-have-been-called)))

  (it "stashes restored text plus draft for a messages rollback"
    (let ((buf (eca-chat-test--make-prompt-buffer "draft edit"))
          (session (make-eca--session))
          (captured 'unset))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--id "chat-1")
            (spy-on 'completing-read
                    :and-return-value "2. Rollback only messages")
            ;; Capture the stash as the server request sees it: the
            ;; `chat/cleared' notification consumes it during the sync wait.
            (spy-on 'eca-api-request-sync :and-call-fake
                    (lambda (&rest _)
                      (setq captured eca-chat--prompt-after-clear)))
            (eca-chat--rollback session "content-1" "old msg")
            (expect captured :to-equal "old msg\n\ndraft edit")
            (expect 'eca-api-request-sync :to-have-been-called)
            ;; The unwind reset drops any unconsumed leftover.
            (expect eca-chat--prompt-after-clear :to-be nil))
        (kill-buffer buf))))

  (it "does not stash for a tools-only rollback"
    (let ((buf (eca-chat-test--make-prompt-buffer "draft edit"))
          (session (make-eca--session))
          (captured 'unset))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--id "chat-1")
            (spy-on 'completing-read
                    :and-return-value "3. Rollback only changes done by tool calls")
            (spy-on 'eca-api-request-sync :and-call-fake
                    (lambda (&rest _)
                      (setq captured eca-chat--prompt-after-clear)))
            (eca-chat--rollback session "content-1" "old msg")
            (expect captured :to-be nil)
            (expect 'eca-api-request-sync :to-have-been-called))
        (kill-buffer buf))))

  (it "rolls back to a flag, keeping the draft"
    (let ((buf (eca-chat-test--make-prompt-buffer "draft edit"))
          (session (make-eca--session))
          (captured 'unset))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--id "chat-1")
            (spy-on 'completing-read
                    :and-return-value "1. Rollback messages and changes done by tool calls")
            (spy-on 'eca-api-request-sync :and-call-fake
                    (lambda (&rest _)
                      (setq captured eca-chat--prompt-after-clear)))
            (eca-chat--rollback session "f1")
            ;; No message text to restore: the flag stays.
            (expect captured :to-equal "draft edit")
            (expect 'eca-api-request-sync
                    :to-have-been-called-with
                    session :method "chat/rollback"
                    :params '(:chatId "chat-1" :contentId "f1"
                              :include ["messages" "tools"])))
        (kill-buffer buf))))

  (it "rolls the chat back to a flag from its rollback action"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer."))
          (session (make-eca--session)))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (eca-chat-test--render-user-message buf "second question" "u2")
            (with-current-buffer buf
              (eca-chat--set-prompt "draft edit"))
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'completing-read :and-return-value "2. Rollback only messages")
            ;; Answered like a server supporting rollbacks to flags.
            (spy-on 'eca-api-request-sync :and-call-fake
                    (lambda (_session &rest args)
                      (let ((params (plist-get args :params)))
                        (expect (plist-get params :include) :to-equal ["messages"])
                        (eca-chat-truncated session
                                            (list :chatId (plist-get params :chatId)
                                                  :afterContentId (plist-get params :contentId))))))
            (with-current-buffer buf
              (funcall (eca-chat-test--flag-action-ret buf "rollback")))
            (expect (eca-chat-test--history-text buf)
                    :to-match "first question\n\n🚩️️ checkpoint")
            (expect (eca-chat-test--history-text buf) :not :to-match "second question")
            (expect (eca-chat-test--prompt-text buf) :to-equal "draft edit"))
        (kill-buffer buf)))))

(describe "eca-chat--usage-str"
  (let ((eca-chat-usage-string-format
         '(:session-tokens " / " :context-limit " (" :session-cost :quota ")")))
    (it "returns nil without usage"
      (with-temp-buffer
        (expect (eca-chat--usage-str) :to-be nil)))

    (it "shows costs for api key logins"
      (with-temp-buffer
        (setq-local eca-chat--session-tokens 12345
                    eca-chat--session-limit-context 200000
                    eca-chat--message-cost "0.01"
                    eca-chat--session-cost "0.12")
        (let ((str (eca-chat--usage-str)))
          (expect (substring-no-properties str) :to-equal "12.3K / 200K ($0.12)")
          (expect (get-text-property 0 'help-echo str)
                  :to-equal "Session tokens: 12.3K / 200K\nLast message cost: $0.01\nSession cost: $0.12"))))

    (it "shows the quota for subscription logins, escaped for the mode line"
      (with-temp-buffer
        (setq-local eca-chat--session-tokens 12345
                    eca-chat--session-limit-context 200000
                    eca-chat--quota (list :updatedAt (float-time)
                                          :windows (vector (list :id "5h" :label "5h" :usedPercent 96))))
        (let ((str (eca-chat--usage-str)))
          (expect (substring-no-properties str) :to-equal "12.3K / 200K (5h 96%%)")
          (expect (get-text-property (- (length str) 3) 'face str) :to-be 'eca-quota-critical-face)
          (expect (get-text-property 0 'help-echo str)
                  :to-equal "Session tokens: 12.3K / 200K\n\nSubscription quota (updated just now)\n 5h: 96% used"))))

    (it "drops empty parens and unknown segments"
      (with-temp-buffer
        (setq-local eca-chat--session-tokens 1000)
        (let ((eca-chat-usage-string-format
               '(:session-tokens " (" :last-message-cost ") " :session-tokens-percentage :bogus)))
          (expect (substring-no-properties (eca-chat--usage-str)) :to-equal "1K"))))))

(defun eca-chat-test--standard-value (symbol)
  "Return the default value of the user option SYMBOL."
  (eval (car (get symbol 'standard-value)) t))

(describe "eca-chat--tps-str"
  (it "returns nil until the server measured a response"
    (with-temp-buffer
      (expect (eca-chat--tps-str) :to-be nil)))

  (it "joins the speed of the last response to what precedes it"
    (with-temp-buffer
      (setq-local eca-chat--message-output-tps 87)
      (let* ((eca-chat-tps-format
              (eca-chat-test--standard-value 'eca-chat-tps-format))
             (str (eca-chat--tps-str)))
        (expect (substring-no-properties str) :to-equal " · 87 tok/s")
        (expect (get-text-property 1 'face str) :to-be 'eca-chat-tps-face)
        (expect (get-text-property 1 'help-echo str)
                :to-match "\\`Output speed of the last response: 87 tokens/s\n"))))

  (it "follows `eca-chat-tps-format', escaped for the mode line"
    (with-temp-buffer
      (setq-local eca-chat--message-output-tps 87)
      (let ((eca-chat-tps-format "%d t/s (100%%)"))
        (expect (substring-no-properties (eca-chat--tps-str))
                :to-equal "87 t/s (100%%)")))))

(describe "eca-chat :tps mode-line module"
  (it "renders the speed of the last response"
    (with-temp-buffer
      (setq-local eca-chat--message-output-tps 87)
      (expect (substring-no-properties
               (eca-chat--mode-line-module (make-eca--session) :tps))
              :to-equal (substring-no-properties (eca-chat--tps-str)))))

  (it "follows the elapsed time in the default mode line"
    (with-temp-buffer
      (setq-local eca-chat--turn-duration-secs 42)
      (setq-local eca-chat--message-output-tps 87)
      (setq-local eca-chat--selected-trust nil)
      (let ((eca-chat-mode-line-format
             (eca-chat-test--standard-value 'eca-chat-mode-line-format))
            (eca-chat-tps-format
             (eca-chat-test--standard-value 'eca-chat-tps-format)))
        (expect (substring-no-properties
                 (eca-chat--mode-line-string (make-eca--session)))
                :to-match (regexp-quote "⏱ 42s · 87 tok/s")))))

  (it "shows only the elapsed time while the speed is unknown"
    (with-temp-buffer
      (setq-local eca-chat--turn-duration-secs 42)
      (setq-local eca-chat--selected-trust nil)
      (let ((eca-chat-mode-line-format
             (eca-chat-test--standard-value 'eca-chat-mode-line-format)))
        (expect (substring-no-properties
                 (eca-chat--mode-line-string (make-eca--session)))
                :not :to-match "tok/s")))))

(defun eca-chat-test--mode-line-text ()
  "Return the text of the default mode line of the current chat buffer."
  (let ((eca-chat-mode-line-format
         (eca-chat-test--standard-value 'eca-chat-mode-line-format))
        (eca-chat-tps-format
         (eca-chat-test--standard-value 'eca-chat-tps-format)))
    (substring-no-properties (eca-chat--mode-line-string (make-eca--session)))))

(defun eca-chat-test--make-ended-turn-buffer ()
  "Create a live chat buffer whose last turn took 42s, at 87 tok/s.
Its mode line tells them, as before the server tells what the turn
used.  Caller must kill the buffer."
  (let ((buf (eca-chat-test--make-live-render-buffer "Done.")))
    (with-current-buffer buf
      (setq-local eca-chat--turn-duration-secs 42)
      (setq-local eca-chat--message-output-tps 87)
      (setq-local eca-chat--selected-trust nil))
    buf))

(defun eca-chat-test--register-chat (session buf)
  "Register BUF in SESSION under its chat id."
  (setf (eca--session-chats session)
        (eca-assoc (eca--session-chats session)
                   (buffer-local-value 'eca-chat--id buf) buf)))

(defun eca-chat-test--cancel-loading-timers (buf)
  "Cancel the timers `eca-chat--set-chat-loading' started in BUF."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (dolist (timer (list eca-chat--modeline-timer
                           eca-chat--stopping-safety-timer))
        (when (timerp timer)
          (cancel-timer timer))))))

(describe "eca-chat mode line once a turn ended"
  (it "leaves the time and speed of the turn to the line under its answer"
    (let ((buf (eca-chat-test--make-ended-turn-buffer))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (with-current-buffer buf
            (expect (eca-chat-test--mode-line-text)
                    :to-match (regexp-quote "⏱ 42s · 87 tok/s"))
            (eca-chat--render-content (make-eca--session) buf "system"
                                      eca-chat-test--turn-usage nil)
            (expect (eca-chat-test--history-text buf)
                    :to-match eca-chat-test--turn-usage-re)
            (expect (eca-chat-test--mode-line-text) :not :to-match "⏱")
            (expect (eca-chat-test--mode-line-text) :not :to-match "tok/s")
            ;; Unlike the mode line, the workspaces dashboard and
            ;; `eca-chat-select' don't show the line.
            (expect (eca-chat-elapsed-str buf) :to-equal "42s"))
        (kill-buffer buf))))

  (it "does so in the order the server tells that a turn ended"
    ;; `chat/statusChanged' idle, which finishes the turn, then what the
    ;; turn used, then the `finished' progress.
    (let ((buf (eca-chat-test--make-ended-turn-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--register-chat session buf)
            (setq-local eca-chat--chat-loading t)
            (setq-local eca-chat--prompt-start-time (current-time))
            (spy-on 'eca-chat--font-lock-ensure)
            (spy-on 'eca-chat--align-tables)
            (spy-on 'eca-chat--beautify-tables)
            (eca-chat-status-changed session (list :chatId "chat-1" :status "idle"))
            (eca-chat-content-received
             session (list :chatId "chat-1" :role "system"
                           :content eca-chat-test--turn-usage))
            (eca-chat-content-received
             session (list :chatId "chat-1" :role "system"
                           :content (list :type "progress" :state "finished")))
            (expect eca-chat--chat-loading :to-be nil)
            (expect (eca-chat-test--history-text buf)
                    :to-match eca-chat-test--turn-usage-re)
            (expect (eca-chat-test--mode-line-text) :not :to-match "⏱")
            (expect (eca-chat-test--mode-line-text) :not :to-match "tok/s"))
        (eca-chat-test--cancel-loading-timers buf)
        (kill-buffer buf))))

  (it "keeps telling those of the turn a queued prompt started meanwhile"
    ;; The queued prompt is sent as soon as `chat/statusChanged' idle
    ;; finishes the turn, before what the turn used comes.
    (let ((buf (eca-chat-test--make-ended-turn-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--register-chat session buf)
            (setq-local eca-chat--chat-loading t)
            (setq-local eca-chat--prompt-start-time (current-time))
            (setq-local eca-chat--queued-prompt "And now?")
            (spy-on 'eca-api-request-async)
            (spy-on 'eca-chat--font-lock-ensure)
            (spy-on 'eca-chat--align-tables)
            (spy-on 'eca-chat--beautify-tables)
            (eca-chat-status-changed session (list :chatId "chat-1" :status "idle"))
            (expect 'eca-api-request-async :to-have-been-called)
            (expect eca-chat--chat-loading :to-be t)
            (eca-chat-content-received
             session (list :chatId "chat-1" :role "system"
                           :content eca-chat-test--turn-usage))
            (expect (eca-chat-test--history-text buf)
                    :to-match eca-chat-test--turn-usage-re)
            (expect (eca-chat-test--mode-line-text) :to-match "⏱ [0-9]+s…")
            (expect (eca-chat-test--mode-line-text)
                    :not :to-match "87 tok/s"))
        (eca-chat-test--cancel-loading-timers buf)
        (kill-buffer buf))))

  (it "tells them again from the next turn on, not the previous speed"
    (let ((buf (eca-chat-test--make-ended-turn-buffer))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat--render-content session buf "system"
                                      eca-chat-test--turn-usage nil)
            (eca-chat--set-chat-loading session t)
            (expect (eca-chat-test--mode-line-text) :to-match "⏱ [0-9]+s…")
            (expect (eca-chat-test--mode-line-text) :not :to-match "tok/s")
            (eca-chat--render-content
             session buf "system"
             (list :type "usage" :sessionTokens 1000 :messageOutputTps 90) nil)
            (expect (eca-chat-test--mode-line-text)
                    :to-match "⏱ [0-9]+s… · 90 tok/s"))
        (eca-chat-test--cancel-loading-timers buf)
        (kill-buffer buf))))

  (it "keeps them when the line under the answer tells neither"
    (dolist (format '(nil (:model :output-tokens :cost)))
      (let ((buf (eca-chat-test--make-ended-turn-buffer))
            (eca-chat-stream-flush-interval nil)
            (eca-chat-turn-usage-format format))
        (unwind-protect
            (with-current-buffer buf
              (eca-chat--render-content (make-eca--session) buf "system"
                                        eca-chat-test--turn-usage nil)
              (expect (eca-chat-test--mode-line-text)
                      :to-match (regexp-quote "⏱ 42s · 87 tok/s")))
          (kill-buffer buf)))))

  (it "leaves both out when the line tells one, like the time alone"
    ;; Servers up to 0.175.0 don't tell the speed of a turn.
    (let ((buf (eca-chat-test--make-ended-turn-buffer))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat--render-content
             (make-eca--session) buf "system"
             (list :type "turnUsage" :model "openai/gpt-5.2" :totalTimeMs 9800
                   :outputTokens 412 :inputTokens 45200)
             nil)
            (expect (eca-chat-test--history-text buf)
                    :to-match (regexp-quote "gpt-5.2 · 9.8s · 412 output tokens\n"))
            (expect (eca-chat-test--mode-line-text) :not :to-match "⏱")
            (expect (eca-chat-test--mode-line-text) :not :to-match "tok/s"))
        (kill-buffer buf))))

  (it "is not changed by the turns of older history pages"
    (let ((buf (eca-chat-test--make-ended-turn-buffer))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (with-current-buffer buf
            (spy-on 'eca--session-workspace-folders :and-return-value nil)
            (spy-on 'font-lock-ensure)
            (spy-on 'eca-chat--align-tables)
            (spy-on 'eca-chat--beautify-tables)
            (eca-chat--render-history-contents
             (make-eca--session) buf
             (list (list :role "assistant"
                         :content (list :type "text" :text "Older answer."))
                   (list :role "system" :content eca-chat-test--turn-usage)))
            (expect (eca-chat-test--history-text buf)
                    :to-match eca-chat-test--turn-usage-re)
            (expect (eca-chat-test--mode-line-text)
                    :to-match (regexp-quote "⏱ 42s · 87 tok/s")))
        (kill-buffer buf)))))

(describe "eca-chat--render-content usage"
  (it "keeps the output speed of the last response"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (measured (list :type "usage" :sessionTokens 1000 :messageOutputTps 87))
          ;; Absent when unknown, e.g. non-streamed or after compaction.
          (unmeasured (list :type "usage" :sessionTokens 1200)))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat--render-content session buf "system" measured nil)
            (expect eca-chat--message-output-tps :to-equal 87)
            (eca-chat--render-content session buf "system" unmeasured nil)
            (expect eca-chat--message-output-tps :to-be nil))
        (kill-buffer buf))))

  (it "ignores the output speed of subagents"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (subagent (list :type "usage" :sessionTokens 500 :messageOutputTps 12)))
      (unwind-protect
          (with-current-buffer buf
            (spy-on 'eca-chat--refresh-subagent-usage-label)
            (setq-local eca-chat--message-output-tps 87)
            (eca-chat--render-content session buf "system" subagent nil "tool-1")
            (expect eca-chat--message-output-tps :to-equal 87)
            (expect 'eca-chat--refresh-subagent-usage-label
                    :to-have-been-called-with "tool-1"))
        (kill-buffer buf)))))

(describe "eca-chat-truncated"

  (it "removes the message and everything after it, keeping earlier ones"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-user-message buf "second question" "u2")
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (eca-chat-truncated (make-eca--session)
                                (list :chatId "chat-1" :contentId "u2"))
            (with-current-buffer buf
              (expect (eca-chat-test--history-text buf)
                      :to-match (concat "\\`Final answer\\.\n\n"
                                        eca-chat-test--header-re "first question\n"))
              (expect (eca-chat-test--history-text buf)
                      :not :to-match "second question")
              ;; Its header goes with it.
              (expect (s-count-matches "^You" (eca-chat-test--history-text buf))
                      :to-equal 1)
              (expect (eca-chat--get-expandable-content "u2") :to-be nil)
              (expect (eca-chat--get-expandable-content "u1") :not :to-be nil)
              ;; Same position `eca-chat--mark-header' set for u1.
              (expect eca-chat--last-user-message-pos
                      :to-equal (eca-chat--expandable-block-end "u1"))))
        (kill-buffer buf))))

  (it "keeps a single empty line before the next user message"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (eca-chat-truncated (make-eca--session)
                                (list :chatId "chat-1" :contentId "u1"))
            (eca-chat-test--render-user-message buf "retry" "u3")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "\\`Final answer\\.\n\n"
                                      eca-chat-test--header-re "retry\n")))
        (kill-buffer buf))))

  (it "restores the stashed prompt"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (with-current-buffer buf
              (setq-local eca-chat--prompt-after-clear "first question"))
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (eca-chat-truncated (make-eca--session)
                                (list :chatId "chat-1" :contentId "u1"))
            (expect (eca-chat-test--prompt-text buf)
                    :to-equal "first question")
            (expect (buffer-local-value 'eca-chat--prompt-after-clear buf)
                    :to-be nil))
        (kill-buffer buf))))

  (it "re-opens the chat when the message is not rendered"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer."))
          (session (make-eca--session)))
      (unwind-protect
          (progn
            (with-current-buffer buf
              (setq-local eca-chat--prompt-after-clear "old msg"))
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'eca-chat--reopen)
            (eca-chat-truncated session
                                (list :chatId "chat-1" :contentId "missing"))
            (expect 'eca-chat--reopen
                    :to-have-been-called-with session "chat-1" "old msg")
            (expect (eca-chat-test--history-text buf)
                    :to-match "\\`Final answer\\."))
        (kill-buffer buf))))

  (it "removes what came after the flag the chat was rolled back to, keeping it"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer."))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            ;; Text has no id: only the flag tells where to cut.
            (eca-chat-test--render-assistant-text session buf "the answer")
            (eca-chat-test--render-user-message buf "second question" "u2")
            (with-current-buffer buf
              (setq-local eca-chat--prompt-after-clear "draft edit"))
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (eca-chat-truncated session (list :chatId "chat-1" :afterContentId "f1"))
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat eca-chat-test--header-re
                                      "first question\n\n🚩️️ checkpoint [^\n]*\n\n"))
            (expect (eca-chat-test--history-text buf) :not :to-match "the answer")
            (expect (eca-chat-test--history-text buf) :not :to-match "second question")
            (expect (eca-chat-test--prompt-text buf) :to-equal "draft edit")
            (with-current-buffer buf
              (expect (eca-chat--get-expandable-content "f1") :not :to-be nil)
              (expect (eca-chat--get-expandable-content "u2") :to-be nil)
              (expect eca-chat--last-user-message-pos
                      :to-equal (eca-chat--expandable-block-end "u1")))
            ;; The next message reuses the empty line after the flag.
            (eca-chat-test--render-user-message buf "retry" "u3")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "🚩️️ checkpoint [^\n]*\n\n"
                                      eca-chat-test--header-re "retry\n")))
        (kill-buffer buf))))

  (it "re-opens the chat when the flag is not rendered"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer."))
          (session (make-eca--session)))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'eca-chat--reopen)
            (eca-chat-truncated session (list :chatId "chat-1" :afterContentId "missing"))
            (expect 'eca-chat--reopen :to-have-been-called-with session "chat-1" nil)
            (expect (eca-chat-test--history-text buf) :to-match "first question"))
        (kill-buffer buf))))

  (it "re-opens the chat when no message is told, without removing any"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer."))
          (session (make-eca--session)))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (let ((before (eca-chat-test--history-text buf)))
              (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
              (spy-on 'eca-chat--reopen)
              (eca-chat-truncated session (list :chatId "chat-1"))
              (expect 'eca-chat--reopen :to-have-been-called-with session "chat-1" nil)
              (expect (eca-chat-test--history-text buf) :to-equal before)))
        (kill-buffer buf)))))

(describe "eca-chat--render-content flag afterContentId"

  (it "inserts the flag right after its anchor block"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-user-message buf "second question" "u2")
            (eca-chat-test--render-flag buf "checkpoint" "f1" "u1")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "first question\n\n🚩️️ checkpoint [^\n]*\n\n"
                                      eca-chat-test--header-re "second question"))
            (expect (< (eca-chat-test--block-start buf "u1")
                       (eca-chat-test--block-start buf "f1")
                       (eca-chat-test--block-start buf "u2"))
                    :to-be t)
            (with-current-buffer buf
              (expect (overlay-get (eca-chat--get-expandable-content "f1")
                                   'eca-chat--flag-text)
                      :to-equal "checkpoint"))
            ;; Rolling back the next message must keep the flag.
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (eca-chat-truncated (make-eca--session)
                                (list :chatId "chat-1" :contentId "u2"))
            (expect (eca-chat-test--history-text buf)
                    :to-match "first question\n\n🚩️️ checkpoint")
            (expect (eca-chat-test--history-text buf)
                    :not :to-match "second question"))
        (kill-buffer buf))))

  (it "keeps the saved turn positions on the text they pointed at"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-user-message buf "second question" "u2")
            (with-current-buffer buf
              (setq-local eca-chat--last-response-copy-start
                          eca-chat--last-user-message-pos)
              (expect eca-chat--last-user-message-pos
                      :to-equal (eca-chat--expandable-block-end "u2")))
            (eca-chat-test--render-flag buf "checkpoint" "f1" "u1")
            (with-current-buffer buf
              (expect eca-chat--last-user-message-pos
                      :to-equal (eca-chat--expandable-block-end "u2"))
              (expect eca-chat--last-response-copy-start
                      :to-equal (eca-chat--expandable-block-end "u2"))))
        (kill-buffer buf))))

  (it "skips the flag when its anchor is not rendered"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-flag buf "checkpoint" "f1" "missing")
            (expect (eca-chat-test--block-start buf "f1") :to-be nil)
            (expect (eca-chat-test--history-text buf)
                    :not :to-match "checkpoint"))
        (kill-buffer buf))))

  (it "keeps a flag after an answer an empty line apart, also on rollback"
    (let ((buf (eca-chat-test--make-live-render-buffer ""))
          (session (make-eca--session))
          (eca-chat-stream-flush-interval nil))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat--with-current-buffer buf
              (eca-chat-test--render-assistant-text session buf "First answer."))
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (eca-chat--with-current-buffer buf
              (eca-chat-test--render-assistant-text session buf "More."))
            (eca-chat-test--render-user-message buf "second question" "u2")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "First answer\\.\n\n🚩️️ checkpoint [^\n]*\n\n"
                                      "More\\.\n\n" eca-chat-test--header-re))
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (eca-chat-truncated session (list :chatId "chat-1" :afterContentId "f1"))
            (eca-chat-test--render-user-message buf "third question" "u3")
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat "First answer\\.\n\n🚩️️ checkpoint [^\n]*\n\n"
                                      eca-chat-test--header-re "third question\n")))
        (kill-buffer buf))))

  (it "appends the flag at the end without afterContentId"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-user-message buf "second question" "u2")
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (expect (< (eca-chat-test--block-start buf "u2")
                       (eca-chat-test--block-start buf "f1"))
                    :to-be t))
        (kill-buffer buf)))))

(defconst eca-chat-test--flag-actions " ↶ rollback    ⑂ fork    ✕ remove "
  "The actions of the line of a flag: buttons padded as pills.")

(defun eca-chat-test--flag-line (buf id)
  "Return the line of the flag ID in BUF."
  (with-current-buffer buf
    (save-excursion
      (goto-char (overlay-start (eca-chat--get-expandable-content id)))
      (buffer-substring (point) (line-end-position)))))

(defun eca-chat-test--flag-action-pos (buf action)
  "Return where the ACTION of the first flag of BUF starts."
  (with-current-buffer buf
    (save-excursion
      (goto-char (point-min))
      (search-forward "🚩")
      (search-forward action)
      (match-beginning 0))))

(defun eca-chat-test--flag-action-ret (buf action)
  "Return what RET runs on the ACTION of the first flag of BUF."
  (with-current-buffer buf
    (lookup-key (get-text-property (eca-chat-test--flag-action-pos buf action)
                                   'keymap)
                (kbd "RET"))))

(describe "eca-chat--render-content flag line"

  (it "shows the flag then its actions on one line"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (expect (substring-no-properties (eca-chat-test--flag-line buf "f1"))
                    :to-equal (concat "🚩️️ checkpoint   " eca-chat-test--flag-actions))
            ;; An empty line before and after it.
            (expect (eca-chat-test--history-text buf)
                    :to-match (concat eca-chat-test--header-re "first question\n\n"
                                      (regexp-quote (concat "🚩️️ checkpoint   "
                                                            eca-chat-test--flag-actions))
                                      "\n\n")))
        (kill-buffer buf))))

  (it "runs the actions on the flag with RET"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (spy-on 'eca-chat--rollback)
            (spy-on 'eca-chat--fork-from-flag)
            (spy-on 'eca-chat--remove-flag)
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (with-current-buffer buf
              (funcall (eca-chat-test--flag-action-ret buf "rollback"))
              (funcall (eca-chat-test--flag-action-ret buf "fork"))
              (funcall (eca-chat-test--flag-action-ret buf "remove")))
            ;; Nothing to restore in the prompt: the flag stays.
            (expect (cdr (spy-calls-args-for 'eca-chat--rollback 0))
                    :to-equal '("f1"))
            (expect (cdr (spy-calls-args-for 'eca-chat--fork-from-flag 0))
                    :to-equal '("f1"))
            (expect (cdr (spy-calls-args-for 'eca-chat--remove-flag 0))
                    :to-equal '("f1")))
        (kill-buffer buf))))

  (it "draws the actions as buttons, highlighted under the mouse"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (with-current-buffer buf
              (let* ((pos (eca-chat-test--flag-action-pos buf "rollback"))
                     (face (get-text-property pos 'font-lock-face)))
                ;; Pills in the color of the flag action face, the one
                ;; of comments: unlike the header of user messages, the
                ;; line has no background for them to match.
                (expect face :to-be (eca--button-face 'eca-chat-flag-action-face))
                (expect (face-attribute face :inherit) :to-be 'eca-chat-flag-action-face)
                (expect (face-attribute 'eca-chat-flag-action-face :inherit)
                        :to-be 'font-lock-comment-face)
                (expect (get-text-property pos 'mouse-face) :to-be 'highlight)
                (expect (get-text-property pos 'help-echo)
                        :to-match "Rollback the chat to this flag"))))
        (kill-buffer buf))))

  (it "no longer expands the flag"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (goto-char (point-min))
            (search-forward "checkpoint")
            (expect (get-text-property (match-beginning 0) 'keymap) :to-be nil)
            (expect (get-text-property (match-beginning 0) 'help-echo) :to-be nil)
            (expect (eca-chat-test--block-shown "f1") :to-equal "")
            ;; Expanding it shows nothing more.
            (eca-chat--expandable-content-toggle "f1" t nil)
            (expect (eca-chat-test--block-shown "f1") :to-equal ""))
        (kill-buffer buf))))

  (it "draws a bar along the flag line"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (with-current-buffer buf
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (goto-char (overlay-start (eca-chat--get-expandable-content "f1")))
            (let ((prefix (get-char-property (point) 'line-prefix)))
              (expect (substring-no-properties prefix) :to-equal "▍ ")
              (expect (eca-chat-test--bar-face prefix) :to-be 'eca-chat-flag-bar-face)
              (expect (eca-chat-test--bar-filled-p prefix) :to-be-truthy))
            (expect (substring-no-properties (get-char-property (point) 'wrap-prefix))
                    :to-equal "▍ ")
            (expect (face-attribute 'eca-chat-flag-bar-face :inherit)
                    :to-be 'eca-chat-flag-face)
            ;; The empty line after the flag has no bar.
            (forward-line 1)
            (expect (get-char-property (point) 'line-prefix) :to-be nil))
        (kill-buffer buf))))

  (it "leaves the line of the flag out of markdown fontification"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (eca-chat-test--render-flag buf "*not emphasis*" "f1")
            (with-current-buffer buf
              (goto-char (overlay-start (eca-chat--get-expandable-content "f1")))
              (expect (text-property-not-all (point) (line-end-position) 'eca-no-fontify t)
                      :to-be nil)))
        (kill-buffer buf))))

  (it "keeps the obsolete eca-chat-rollback-face as an alias of the action face"
    (expect (get 'eca-chat-rollback-face 'face-alias)
            :to-be 'eca-chat-flag-action-face)))

(describe "eca-chat--remove-flag"

  (it "removes the flag on the server, then its lines from the chat"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (eca-chat-test--render-user-message buf "second question" "u2")
            (let ((before (eca-chat-test--history-text buf))
                  (pos (buffer-local-value 'eca-chat--last-user-message-pos buf)))
              (eca-chat-test--render-flag buf "checkpoint" "f1" "u1")
              (spy-on 'eca-api-request-sync)
              (with-current-buffer buf
                (eca-chat--remove-flag 'session "f1"))
              (expect 'eca-api-request-sync
                      :to-have-been-called-with
                      'session :method "chat/removeFlag"
                      :params '(:chatId "chat-1" :contentId "f1"))
              ;; As if it was never added: the empty line closing the
              ;; message before it is kept.
              (expect (eca-chat-test--history-text buf) :to-equal before)
              (expect (buffer-local-value 'eca-chat--last-user-message-pos buf)
                      :to-equal pos)
              (with-current-buffer buf
                (expect (eca-chat--get-expandable-content "f1") :to-be nil)
                (expect (-some (lambda (ov) (overlay-get ov 'eca-chat--flag-bar))
                               (overlays-in (point-min) (point-max)))
                        :to-be nil))))
        (kill-buffer buf))))

  (it "removes a flag appended at the end of the chat"
    (let ((buf (eca-chat-test--make-live-render-buffer "Final answer.")))
      (unwind-protect
          (progn
            (eca-chat-test--render-user-message buf "first question" "u1")
            (let ((before (eca-chat-test--history-text buf)))
              (eca-chat-test--render-flag buf "checkpoint" "f1")
              (expect (eca-chat-test--history-text buf) :to-match "checkpoint")
              (with-current-buffer buf
                (eca-chat--delete-flag "f1"))
              (expect (eca-chat-test--history-text buf) :to-equal before)))
        (kill-buffer buf)))))

(describe "eca-chat--doctor-self-check"

  (it "skips flags, whose line holds actions instead of toggling"
    (let ((buf (eca-chat-test--make-live-render-buffer "")))
      (unwind-protect
          (progn
            (eca-chat-test--render-flag buf "checkpoint" "f1")
            (expect (plist-get (eca-chat--doctor-self-check buf) :has-label)
                    :to-be nil))
        (kill-buffer buf)))))

(describe "eca-chat-cleared"

  (it "restores the stashed prompt into the rebuilt prompt field"
    (let ((buf (eca-chat-test--make-prompt-buffer "draft edit"))
          (session (make-eca--session)))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--id "chat-1")
            (setq-local eca-chat--prompt-after-clear "old msg\n\ndraft edit")
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'eca-chat--refresh-context)
            (eca-chat-cleared session (list :chatId "chat-1" :messages t))
            (expect (eca-chat-test--prompt-text buf)
                    :to-equal "old msg\n\ndraft edit")
            (expect eca-chat--prompt-after-clear :to-be nil))
        (kill-buffer buf))))

  (it "leaves the prompt empty when nothing is stashed"
    (let ((buf (eca-chat-test--make-prompt-buffer "leftover")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--id "chat-1")
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'eca-chat--refresh-context)
            (eca-chat-cleared (make-eca--session)
                              (list :chatId "chat-1" :messages t))
            (expect (eca-chat-test--prompt-text buf) :to-equal ""))
        (kill-buffer buf))))

  (it "does not clear nor consume the stash when messages is nil"
    (let ((buf (eca-chat-test--make-prompt-buffer "draft edit")))
      (unwind-protect
          (with-current-buffer buf
            (setq-local eca-chat--id "chat-1")
            (setq-local eca-chat--prompt-after-clear "old msg")
            (spy-on 'eca-chat--get-chat-buffer :and-return-value buf)
            (spy-on 'eca-chat--clear)
            (eca-chat-cleared (make-eca--session)
                              (list :chatId "chat-1" :messages nil))
            (expect 'eca-chat--clear :not :to-have-been-called)
            (expect eca-chat--prompt-after-clear :to-equal "old msg"))
        (kill-buffer buf)))))

(defun eca-chat-test--task-tool-call-content (type id &optional manual details)
  "Build a task tool-call content plist of TYPE and ID.
When MANUAL is non-nil the tool call requires manual approval.
DETAILS is the task state details plist sent with toolCalled."
  (append (list :type type
                :id id
                :name "task"
                :server "eca"
                :arguments (list :op "plan"
                                 :tasks (vector (list :subject "Fix the bug"
                                                      :description "Details")))
                :manualApproval manual)
          (when details (list :details details))))

(defun eca-chat-test--task-details (&rest subjects)
  "Build a task state details plist with one pending task per SUBJECTS."
  (list :type "task"
        :tasks (apply #'vector
                      (seq-map-indexed (lambda (subject i)
                                         (list :id (1+ i) :subject subject :status "pending"))
                                       subjects))
        :summary (list :done 0 :in-progress 0 :pending (length subjects)
                       :total (length subjects))))

(defun eca-chat-test--task-widget-text ()
  "Return the text of the task widget label and body, or nil without one."
  (when-let* ((ov-label (eca-chat--get-expandable-content eca-chat--task-block-id))
              (ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content)))
    (buffer-substring-no-properties (overlay-start ov-label) (overlay-end ov-content))))

(describe "task tool call approval"
  ;; The task tool renders as the task area widget instead of a regular
  ;; tool call block, so an agent configured to ask before running it
  ;; used to hang on "Waiting for tool call approval" with nothing to
  ;; accept or reject (editor-code-assistant/eca#584).
  (it "shows the approval prompt with the tool arguments in the task widget"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session))
          (eca-chat-expand-pending-approval-tools t))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallPrepare" "task-1")
             nil)
            (expect (eca-chat--has-pending-approvals-p) :to-be nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRun" "task-1" t)
             nil)
            (expect (eca-chat--has-pending-approvals-p) :to-be-truthy)
            (let ((text (eca-chat-test--task-widget-text)))
              (expect text :to-match "Calling tool: eca__task")
              (expect text :to-match "Accept")
              (expect text :to-match "Reject")
              (expect text :to-match "Fix the bug"))
            (goto-char (point-min))
            (let ((match (text-property-search-forward
                          'eca-tool-call-pending-approval-accept t t)))
              (expect match :to-be-truthy)
              (expect (get-text-property (prop-match-beginning match) 'eca-tool-call-id)
                      :to-equal "task-1")))
        (kill-buffer buf))))

  (it "approves the real tool call id from the task widget button"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (spy-on 'eca-api-notify)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRun" "task-1" t)
             nil)
            (goto-char (point-min))
            (let ((match (text-property-search-forward
                          'eca-tool-call-pending-approval-accept t t)))
              (funcall (get-text-property (prop-match-beginning match)
                                          'eca-button-on-action)))
            (expect 'eca-api-notify :to-have-been-called-with
                    session
                    :method "chat/toolCallApprove"
                    :params (list :chatId "chat-1" :toolCallId "task-1")))
        (kill-buffer buf))))

  (it "replaces the prompt with the task list once the call finishes"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRun" "task-1" t)
             nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRunning" "task-1")
             nil)
            ;; Approved (maybe from another client): no buttons while running.
            (expect (eca-chat--has-pending-approvals-p) :to-be nil)
            (expect (eca-chat-test--task-widget-text) :to-match "Creating tasks")
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content
              "toolCalled" "task-1" nil (eca-chat-test--task-details "Fix the bug"))
             nil)
            (expect (eca-chat--has-pending-approvals-p) :to-be nil)
            (let ((text (eca-chat-test--task-widget-text)))
              (expect text :to-match "Tasks")
              (expect text :not :to-match "Accept")))
        (kill-buffer buf))))

  (it "removes the prompt when the call is rejected and no tasks exist"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRun" "task-1" t)
             nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRejected" "task-1")
             nil)
            (expect (eca-chat--has-pending-approvals-p) :to-be nil)
            (expect (eca-chat--get-expandable-content eca-chat--task-block-id)
                    :to-be nil))
        (kill-buffer buf))))

  (it "restores the known task list when the call is rejected"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content
              "toolCalled" "task-1" nil (eca-chat-test--task-details "Fix the bug"))
             nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRun" "task-2" t)
             nil)
            (expect (eca-chat-test--task-widget-text) :to-match "Accept")
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRejected" "task-2")
             nil)
            (expect (eca-chat--has-pending-approvals-p) :to-be nil)
            (let ((text (eca-chat-test--task-widget-text)))
              (expect text :to-match "Tasks")
              (expect text :not :to-match "Accept")))
        (kill-buffer buf))))

  (it "keeps the next call's prompt when the approved call finishes late"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRun" "task-1" t)
             nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRunning" "task-1")
             nil)
            ;; The server asks for the next call while task-1 still runs.
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRun" "task-2" t)
             nil)
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content
              "toolCalled" "task-1" nil (eca-chat-test--task-details "Fix the bug"))
             nil)
            (expect (eca-chat--has-pending-approvals-p) :to-be-truthy)
            (goto-char (point-min))
            (let ((match (text-property-search-forward
                          'eca-tool-call-pending-approval-accept t t)))
              (expect (get-text-property (prop-match-beginning match) 'eca-tool-call-id)
                      :to-equal "task-2"))
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallRunning" "task-2")
             nil)
            ;; Once task-2 is approved the state stored from task-1 shows.
            (expect (eca-chat--has-pending-approvals-p) :to-be nil)
            (expect (eca-chat-test--task-widget-text) :to-match "Tasks  (0/1)"))
        (kill-buffer buf))))

  (it "drops the placeholder when the call fails without task details"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content "toolCallPrepare" "task-1")
             nil)
            (expect (eca-chat-test--task-widget-text) :to-match "Creating tasks")
            (eca-chat--render-content
             session buf "assistant"
             (plist-put (eca-chat-test--task-tool-call-content "toolCalled" "task-1")
                        :error t)
             nil)
            (expect (eca-chat--get-expandable-content eca-chat--task-block-id)
                    :to-be nil))
        (kill-buffer buf))))

  (it "keeps rendering auto-approved task calls without any prompt"
    (let ((buf (eca-chat-test--make-render-buffer))
          (session (make-eca--session)))
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (dolist (type '("toolCallPrepare" "toolCallRun" "toolCallRunning"))
              (eca-chat--render-content
               session buf "assistant"
               (eca-chat-test--task-tool-call-content type "task-1")
               nil))
            (expect (eca-chat--has-pending-approvals-p) :to-be nil)
            (expect (eca-chat-test--task-widget-text) :to-match "Creating tasks")
            (eca-chat--render-content
             session buf "assistant"
             (eca-chat-test--task-tool-call-content
              "toolCalled" "task-1" nil (eca-chat-test--task-details "Fix the bug"))
             nil)
            (expect (eca-chat-test--task-widget-text) :to-match "Tasks  (0/1)")
            (eca-chat--expandable-content-toggle eca-chat--task-block-id t nil)
            (expect (eca-chat-test--task-widget-text) :to-match "Fix the bug"))
        (kill-buffer buf))))

  (it "leaves the buffer as it was when the widget comes and goes"
    ;; The widget is in the task area of the prompt, not a chat block
    ;; that needs an empty line before it.
    (let ((buf (eca-chat-test--make-live-render-buffer "Answer"))
          (tasks (plist-get (eca-chat-test--task-details "Do it") :tasks))
          shown)
      (unwind-protect
          (eca-chat--with-current-buffer buf
            (let ((empty (buffer-string)))
              (dotimes (_ 4)
                (setq-local eca-chat--task-state (list :tasks tasks))
                (eca-chat--render-task-widget)
                (expect (buffer-string) :to-equal (or shown (setq shown (buffer-string))))
                (setq-local eca-chat--task-state nil)
                (eca-chat--render-task-widget)
                (expect (buffer-string) :to-equal empty))
              (expect shown :to-match "^---[^\n]*\nTasks  (0/1)\n \n@")))
        (kill-buffer buf)))))

;; ---------------------------------------------------------------------------
;; Accept all pending tool calls of a batch
;; ---------------------------------------------------------------------------

(describe "eca-chat-tool-call-accept-all"
  (it "accepts the visible call and auto-accepts the rest of the batch"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (eca-chat-test--prepare-batch session '("tool-1" "tool-2" "tool-3"))
      (eca-chat-tool-call-accept-all)
      (expect (eca-chat-test--approvals)
              :to-equal '((:chatId "chat-1" :toolCallId "tool-1")))
      (eca-chat-test--receive-all
       session '(:chatId "chat-1")
       (list (eca-chat-test--tool-call-content "toolCallRunning" "tool-1")
             (eca-chat-test--tool-call-content "toolCalled" "tool-1")
             (eca-chat-test--tool-call-content "toolCallRun" "tool-3" t)))
      (expect (eca-chat-test--approvals)
              :to-equal '((:chatId "chat-1" :toolCallId "tool-1")
                          (:chatId "chat-1" :toolCallId "tool-3")))
      (expect eca-chat--accept-batch
              :to-equal '(:save nil :ids ("tool-2")))))

  (it "stops once every call of the batch is approved or finished"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (eca-chat-test--prepare-batch session '("tool-1" "tool-2" "tool-3"))
      (eca-chat-tool-call-accept-all)
      (eca-chat-test--receive-all
       session '(:chatId "chat-1")
       (list (eca-chat-test--tool-call-content "toolCallRun" "tool-2" t)
             (eca-chat-test--tool-call-content "toolCallRejected" "tool-3")))
      (expect eca-chat--accept-batch :to-be nil)
      (expect (length (eca-chat-test--approvals)) :to-equal 2)))

  (it "does not auto-accept calls prepared after it"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (eca-chat-test--prepare-batch session '("tool-1" "tool-2"))
      (eca-chat-tool-call-accept-all)
      (eca-chat-test--receive-all
       session '(:chatId "chat-1")
       (list (eca-chat-test--tool-call-content "toolCallPrepare" "tool-9")
             (eca-chat-test--tool-call-content "toolCallRun" "tool-9" t)))
      (expect (eca-chat-test--approvals)
              :to-equal '((:chatId "chat-1" :toolCallId "tool-1")))))

  (it "remembers queued calls for the session with accept-and-remember"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (eca-chat-test--prepare-batch session '("tool-1" "tool-2"))
      (eca-chat-tool-call-accept-all-and-remember)
      (eca-chat-test--receive-params
       session (list :chatId "chat-1"
                     :content (eca-chat-test--tool-call-content
                               "toolCallRun" "tool-2" t)))
      (expect (eca-chat-test--approvals)
              :to-equal '((:chatId "chat-1" :save "session"
                                   :toolCallId "tool-1")
                          (:chatId "chat-1" :toolCallId "tool-2"
                                   :save "session")))))

  (it "never auto-accepts ask_user questions of the batch"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (eca-chat-test--prepare-batch session '("tool-1" "ask-1"))
      (eca-chat-tool-call-accept-all)
      (eca-chat-test--receive-params
       session (list :chatId "chat-1"
                     :content (plist-put (eca-chat-test--tool-call-content
                                          "toolCallRun" "ask-1" t)
                                         :name "ask_user")))
      (expect (eca-chat-test--approvals)
              :to-equal '((:chatId "chat-1" :toolCallId "tool-1")))))

  (it "forgets the batch when the chat goes idle"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (spy-on 'eca-chat--invalidate-tab-line-cache)
      (spy-on 'eca-chat--force-tab-line-update)
      (spy-on 'eca-chat--refresh-transient-area)
      (setq-local eca-chat--chat-loading t)
      (eca-chat-test--prepare-batch session '("tool-1" "tool-2"))
      (eca-chat-tool-call-accept-all)
      (eca-chat--set-chat-loading session nil)
      (expect eca-chat--accept-batch :to-be nil)
      (expect eca-chat--awaiting-tool-call-ids :to-be nil)
      (eca-chat-test--receive-params
       session (list :chatId "chat-1"
                     :content (eca-chat-test--tool-call-content
                               "toolCallRun" "tool-2" t)))
      (expect (length (eca-chat-test--approvals)) :to-equal 1)))

  (it "approves subagent tool calls with the subagent chat id"
    (eca-chat-test--with-accept-batch-chat (session _buf)
      (eca-chat--tool-call-subagent-details
       "parent-1" (list :agent "test-agent" :task "task")
       "Calling subagent" nil nil
       eca-chat-mcp-tool-call-loading-symbol nil
       (list :type "subagent" :model "test-model"))
      (puthash "sub-chat" "parent-1" eca-chat--subagent-chat-id->tool-call-id)
      (eca-chat-test--prepare-batch
       session '("tool-1" "tool-2")
       (list :chatId "sub-chat" :parentChatId "chat-1"))
      (eca-chat-tool-call-accept-all)
      (eca-chat-test--receive-params
       session (list :chatId "sub-chat" :parentChatId "chat-1"
                     :content (eca-chat-test--tool-call-content
                               "toolCallRun" "tool-2" t)))
      (expect (eca-chat-test--approvals)
              :to-equal '((:chatId "sub-chat" :toolCallId "tool-1")
                          (:chatId "sub-chat" :toolCallId "tool-2"))))))

(describe "eca-chat--awaiting-tool-call-ids-update"
  (it "adds prepared calls once and drops started or finished ones"
    (let ((step (lambda (ids type)
                  (eca-chat--awaiting-tool-call-ids-update
                   ids (list :type type :id "tool-1")))))
      (expect (funcall step nil "toolCallPrepare") :to-equal '("tool-1"))
      (expect (funcall step '("tool-1") "toolCallPrepare") :to-equal '("tool-1"))
      (dolist (type '("toolCallRunning" "toolCalled" "toolCallRejected"))
        (expect (funcall step '("tool-1" "tool-2") type) :to-equal '("tool-2")))
      (expect (funcall step '("tool-2") "text") :to-equal '("tool-2")))))

;;; eca-chat-test.el ends here

;;; eca-chat-resume-test.el --- Tests for resuming chats -*- lexical-binding: t; -*-
;;; Commentary:
;; Tests for `eca-chat-resume', the picker of the chats to resume, and
;; the /resume command, which the client runs with it instead of
;; sending it to the server.
;;; Code:

(require 'buttercup)
(require 'eca)
(require 'eca-chat)

;; ---------------------------------------------------------------------------
;; Helpers
;; ---------------------------------------------------------------------------

(defvar eca-chat-resume-test--buffers nil
  "Chat buffers created by the current spec, killed after it.")

(defun eca-chat-resume-test--make-chat (session id &rest props)
  "Create a chat buffer with ID and a prompt, registered in SESSION.
PROPS can hold :prompt for the text typed in its prompt, :welcome for
a new chat still showing the welcome message, :loading for a chat
running a prompt and :closed for a chat a restart closed."
  (let ((buffer (generate-new-buffer
                 (format " *eca-chat-resume-test:%s*" id))))
    (push buffer eca-chat-resume-test--buffers)
    (with-current-buffer buffer
      (insert "\n")
      (eca-chat--insert-prompt-string)
      (setq major-mode 'eca-chat-mode)
      (setq-local eca-chat--id id)
      (setq-local eca-chat-expandable--id->ov (make-hash-table :test 'equal))
      (setq-local eca-chat--closed (plist-get props :closed))
      (setq-local eca-chat--welcome-shown (plist-get props :welcome))
      (setq-local eca-chat--chat-loading (plist-get props :loading))
      (goto-char (point-max))
      (insert (or (plist-get props :prompt) "")))
    (setf (eca--session-chats session)
          (eca-assoc (eca--session-chats session) id buffer))
    buffer))

(defun eca-chat-resume-test--kill-buffers ()
  "Kill the chat buffers created by the current spec."
  (dolist (buffer eca-chat-resume-test--buffers)
    (when (buffer-live-p buffer)
      (kill-buffer buffer)))
  (setq eca-chat-resume-test--buffers nil))

(defun eca-chat-resume-test--list (&rest chats)
  "Make the server answer chat/list with CHATS, its entries."
  (spy-on 'eca-api-request-sync :and-return-value
          (list :chats (vconcat chats))))

(defun eca-chat-resume-test--ago (seconds)
  "Return the epoch milliseconds of SECONDS ago."
  (round (* 1000 (- (float-time) seconds))))

(defun eca-chat-resume-test--open-request ()
  "Return the keyword arguments of the chat/open request sent."
  (cdr (spy-calls-args-for 'eca-api-request-async 0)))

(defun eca-chat-resume-test--offered (args)
  "Return the candidates of the `completing-read' call of ARGS."
  (all-completions "" (nth 1 args)))

(defun eca-chat-resume-test--annotations (rows)
  "Return the annotations of the resume picker ROWS, without properties."
  (mapcar (lambda (row) (substring-no-properties (nth 1 row))) rows))

;; ---------------------------------------------------------------------------
;; The /resume command
;; ---------------------------------------------------------------------------

(describe "the /resume command"
  :var (session)
  (before-each
    (setq session (make-eca--session))
    (spy-on 'eca-session :and-return-value session)
    (spy-on 'eca-chat-resume)
    (spy-on 'eca-api-request-async))

  (after-each
    (eca-chat-resume-test--kill-buffers))

  (it "opens the resume picker instead of sending /resume to the server"
    (with-current-buffer (eca-chat-resume-test--make-chat
                          session "A" :prompt "/resume")
      (eca-chat--key-pressed-return)
      (expect 'eca-chat-resume :to-have-been-called-with nil)
      (expect 'eca-api-request-async :not :to-have-been-called)
      (expect (eca-chat--prompt-content) :to-equal "")
      (expect (car eca-chat--history) :to-equal "/resume")))

  (it "filters the chats with the text typed after it"
    (with-current-buffer (eca-chat-resume-test--make-chat
                          session "A" :prompt "/resume   fix the login ")
      (eca-chat--key-pressed-return)
      (expect 'eca-chat-resume :to-have-been-called-with "fix the login")))

  (it "opens the picker while a prompt runs, instead of steering into it"
    (spy-on 'eca-chat--steer-prompt)
    (with-current-buffer (eca-chat-resume-test--make-chat
                          session "A" :prompt "/resume" :loading t)
      (eca-chat--key-pressed-return)
      (expect 'eca-chat-resume :to-have-been-called-with nil)
      (expect 'eca-chat--steer-prompt :not :to-have-been-called)))

  (it "opens the picker right away instead of queuing /resume"
    (with-current-buffer (eca-chat-resume-test--make-chat
                          session "A" :prompt "/resume" :loading t)
      (eca-chat--key-pressed-queue)
      (expect 'eca-chat-resume :to-have-been-called-with nil)
      (expect eca-chat--queued-prompt :to-be nil)))

  (it "opens the picker for /resume sent from elsewhere, like compose"
    (with-current-buffer (eca-chat-resume-test--make-chat session "A")
      (eca-chat--send-prompt session "/resume")
      (expect 'eca-chat-resume :to-have-been-called-with nil)
      (expect 'eca-api-request-async :not :to-have-been-called)))

  (it "keeps the welcome message, to close the new chat once resumed"
    (with-current-buffer (eca-chat-resume-test--make-chat
                          session "new" :prompt "/resume" :welcome t)
      (eca-chat--key-pressed-return)
      (expect 'eca-chat-resume :to-have-been-called)
      (expect eca-chat--welcome-shown :to-be-truthy)))

  (it "leaves other prompts to the server"
    (spy-on 'eca-chat--send-prompt)
    (dolist (prompt '("/resumes" "/eca:resume" "please /resume"
                      "/resume\nand more"))
      (with-current-buffer (eca-chat-resume-test--make-chat
                            session prompt :prompt prompt)
        (eca-chat--key-pressed-return)))
    (expect 'eca-chat-resume :not :to-have-been-called)
    (expect 'eca-chat--send-prompt :to-have-been-called-times 4)))

(describe "completing /resume"
  (it "offers it without the server's arguments, with the client's description"
    (let* ((command (list :name "resume"
                          :description "Resume the specified chat-id."
                          :arguments (vector (list :name "chat-id"))))
           (item (get-text-property 0 'eca-chat-completion-item
                                    (eca-chat--command-to-completion command)))
           (arguments (plist-get item :arguments))
           (description (plist-get item :description)))
      (expect arguments :to-equal [])
      (expect description :to-equal eca-chat--resume-command-description)
      ;; The server's command is left as it was.
      (expect (length (plist-get command :arguments)) :to-equal 1)))

  (it "doesn't ask for the server's chat-id argument"
    (spy-on 'read-string)
    (with-temp-buffer
      (let ((label (eca-chat--command-to-completion
                    (list :name "resume"
                          :arguments (vector (list :name "chat-id"))))))
        (insert label)
        (eca-chat--completion-prompt-exit-function label 'finished)
        (expect 'read-string :not :to-have-been-called)
        (expect (buffer-string) :to-equal "resume"))))

  (it "keeps the other commands as the server tells them"
    (let* ((command (list :name "compact"
                          :description "Compact the chat"
                          :arguments (vector (list :name "prompt"))))
           (item (get-text-property 0 'eca-chat-completion-item
                                    (eca-chat--command-to-completion command))))
      (expect item :to-be command))))

;; ---------------------------------------------------------------------------
;; The chats offered and how they're told apart
;; ---------------------------------------------------------------------------

(describe "eca-chat--resumable-chats"
  :var (session)
  (before-each
    (setq session (make-eca--session)))

  (after-each
    (eca-chat-resume-test--kill-buffers))

  (it "leaves out the open chats and those the server can't open"
    (eca-chat-resume-test--make-chat session "open")
    (eca-chat-resume-test--make-chat session "closed-by-restart" :closed t)
    (expect (mapcar (lambda (chat) (plist-get chat :id))
                    (eca-chat--resumable-chats
                     session
                     (list (list :id "open" :title "Open")
                           (list :id "kept" :title "Kept")
                           (list :id nil :title "Legacy row")
                           (list :id "closed-by-restart" :title "Closed"))))
            :to-equal '("kept" "closed-by-restart"))))

(describe "eca-chat--resume-labels"
  (it "takes the titles, Untitled for chats without one"
    (expect (eca-chat--resume-labels
             (list (list :id "1" :title "Fix the login")
                   (list :id "2")
                   (list :id "3" :title "  ")))
            :to-equal '("Fix the login" "Untitled" "Untitled (2)")))

  (it "tells chats sharing a title apart by their date, not their id"
    (let* ((first-ms (eca-chat-resume-test--ago (* 3 86400)))
           (second-ms (eca-chat-resume-test--ago 3600))
           (date (lambda (ms)
                   (format-time-string "%Y-%m-%d %H:%M" (/ ms 1000.0))))
           (labels (eca-chat--resume-labels
                    (list (list :id "chat-id-1" :title "Fix bug"
                                :createdAt first-ms)
                          (list :id "chat-id-2" :title "Other")
                          (list :id "chat-id-3" :title "Fix bug"
                                :updatedAt second-ms)))))
      (expect labels
              :to-equal (list (format "Fix bug (%s)" (funcall date first-ms))
                              "Other"
                              (format "Fix bug (%s)" (funcall date second-ms))))
      (expect (seq-filter (lambda (label) (string-match-p "chat-id" label))
                          labels)
              :to-be nil)))

  (it "numbers the labels their date can't tell apart"
    (let ((ms (eca-chat-resume-test--ago 60)))
      (expect (eca-chat--resume-labels
               (list (list :id "1" :title "Same" :createdAt ms)
                     (list :id "2" :title "Same" :createdAt ms)
                     (list :id "3" :title "Untitled")
                     (list :id "4")))
              :to-equal (list (format "Same (%s)"
                                      (format-time-string "%Y-%m-%d %H:%M"
                                                          (/ ms 1000.0)))
                              (format "Same (%s) (2)"
                                      (format-time-string "%Y-%m-%d %H:%M"
                                                          (/ ms 1000.0)))
                              "Untitled"
                              "Untitled (2)")))))

(describe "eca-chat--resume-rows"
  (it "lines up when chats were last active, prompts, agent, model and notes"
    (let* ((rows (eca-chat--resume-rows
                  (list (list :id "1" :title "Fix the login bug"
                              :updatedAt (eca-chat-resume-test--ago
                                          (+ (* 3 3600) 10))
                              :status "idle" :messageCount 40
                              :userMessageCount 5 :agent "code"
                              :model "anthropic/claude-sonnet-4-5")
                        (list :id "2" :title "Plan"
                              :updatedAt (eca-chat-resume-test--ago
                                          (+ (* 12 86400) 10))
                              :status "running" :kind "inline"
                              :messageCount 3 :userMessageCount 1
                              :agent "plan" :model "openai/gpt-5"
                              :flags ["before refactor" "wip"])))))
      (expect (mapcar #'car rows) :to-equal '("Fix the login bug" "Plan"))
      (expect (eca-chat-resume-test--annotations rows)
              :to-equal
              (list (concat "   3h ago  5 prompts  code  "
                            "anthropic/claude-sonnet-4-5")
                    (concat (make-string 15 ?\s)
                            "12d ago   1 prompt  plan  openai/gpt-5"
                            (make-string 15 ?\s)
                            "  running inline ⚑ before refactor, wip")))
      (let ((notes (nth 1 (nth 1 rows))))
        (expect (get-text-property (string-match "running" notes) 'face notes)
                :to-be 'warning)
        (expect (get-text-property (string-match "⚑" notes) 'face notes)
                :to-be 'eca-chat-flag-face))
      (expect (mapcar (lambda (row) (plist-get (nth 2 row) :id)) rows)
              :to-equal '("1" "2"))))

  (it "tells the messages of chats from servers not telling their prompts"
    (let ((rows (eca-chat--resume-rows
                 (list (list :id "1" :title "Old server chat"
                             :updatedAt (eca-chat-resume-test--ago 30)
                             :status "idle" :messageCount 12
                             :model "openai/gpt-5")
                       (list :id "2" :title "Another one"
                             :status "idle" :messageCount 1)))))
      ;; No agent nor notes column, and the count right-aligned under
      ;; that of the first chat, past its empty time column.
      (expect (eca-chat-resume-test--annotations rows)
              :to-equal
              (list "  just now  12 messages  openai/gpt-5"
                    (concat (make-string 18 ?\s) "1 message")))))

  (it "lines up the columns after a long label only for that label"
    (let ((rows (eca-chat--resume-rows
                 (list (list :id "1" :title (make-string 70 ?x)
                             :messageCount 2)
                       (list :id "2" :title "Short" :messageCount 3)))))
      (expect (eca-chat-resume-test--annotations rows)
              :to-equal
              (list "  2 messages"
                    (concat (make-string
                             (- (+ eca-chat--resume-label-max-width 2)
                                (length "Short"))
                             ?\s)
                            "3 messages"))))))

;; ---------------------------------------------------------------------------
;; eca-chat-resume
;; ---------------------------------------------------------------------------

(describe "eca-chat-resume"
  :var (session)
  (before-each
    (setq session (make-eca--session))
    (spy-on 'eca-session :and-return-value session)
    (spy-on 'eca-api-request-async))

  (after-each
    (eca-chat-resume-test--kill-buffers))

  (it "offers the chats that aren't open, the first being the default"
    (let ((current (eca-chat-resume-test--make-chat session "current")))
      (eca-chat-resume-test--list (list :id "current" :title "Current")
                                  (list :id "recent" :title "Recent")
                                  (list :id "older" :title "Older"))
      (spy-on 'completing-read :and-return-value "Older")
      (with-current-buffer current
        (eca-chat-resume))
      (let ((args (spy-calls-args-for 'completing-read 0)))
        (expect (eca-chat-resume-test--offered args)
                :to-equal '("Recent" "Older"))
        ;; Must match, no initial input, the most recent chat as default.
        (expect (nth 3 args) :to-be t)
        (expect (nth 4 args) :to-be nil)
        (expect (nth 6 args) :to-equal "Recent"))
      (let* ((request (eca-chat-resume-test--open-request))
             (params (plist-get request :params)))
        (expect (plist-get request :method) :to-equal "chat/open")
        (expect (plist-get params :chatId) :to-equal "older")
        (expect (plist-get params :limit)
                :to-equal eca-chat-history-page-size))))

  (it "starts the picker with the text given to filter the chats"
    (eca-chat-resume-test--list (list :id "a" :title "Fix the login"))
    (spy-on 'completing-read :and-return-value "")
    (with-current-buffer (eca-chat-resume-test--make-chat session "current")
      (eca-chat-resume "login"))
    (expect (nth 4 (spy-calls-args-for 'completing-read 0)) :to-equal "login")
    (expect 'eca-api-request-async :not :to-have-been-called))

  (it "resumes the most recent chat that isn't open with latest"
    (eca-chat-resume-test--list (list :id "current" :title "Current")
                                (list :id "recent" :title "Recent")
                                (list :id "older" :title "Older"))
    (spy-on 'completing-read)
    (with-current-buffer (eca-chat-resume-test--make-chat
                          session "current" :prompt "/resume latest")
      (eca-chat--key-pressed-return))
    (expect 'completing-read :not :to-have-been-called)
    (expect (plist-get (plist-get (eca-chat-resume-test--open-request) :params)
                       :chatId)
            :to-equal "recent"))

  (it "lets the minibuffer protect its prompt even from RET on the resume link"
    (let (inhibit-read-only-seen)
      (eca-chat-resume-test--list (list :id "a" :title "A chat"))
      (spy-on 'completing-read :and-call-fake
              (lambda (&rest _)
                (setq inhibit-read-only-seen (list inhibit-read-only))
                ""))
      (with-current-buffer (eca-chat-resume-test--make-chat session "current")
        ;; As RET binds it, see `eca-chat--key-pressed-return'.
        (let ((inhibit-read-only t))
          (eca-chat-resume)))
      (expect inhibit-read-only-seen :to-equal '(nil))))

  (it "tells when the server keeps no chat"
    (spy-on 'message)
    (spy-on 'completing-read)
    (eca-chat-resume-test--list)
    (with-current-buffer (eca-chat-resume-test--make-chat session "current")
      (eca-chat-resume))
    (expect 'message :to-have-been-called-with "No previous chats to resume.")
    (expect 'completing-read :not :to-have-been-called))

  (it "tells when every chat the server keeps is open"
    (spy-on 'message)
    (spy-on 'completing-read)
    (eca-chat-resume-test--list (list :id "current" :title "Current"))
    (with-current-buffer (eca-chat-resume-test--make-chat session "current")
      (eca-chat-resume))
    (expect 'message :to-have-been-called-with
            "No previous chats to resume: they're all open.")
    (expect 'completing-read :not :to-have-been-called))

  (it "closes the new chat where /resume was typed once the chat is resumed"
    (spy-on 'completing-read :and-return-value "Old chat")
    (spy-on 'eca-chat-open)
    (spy-on 'eca-chat--refresh-load-older-control)
    (spy-on 'eca-chat--protect-non-prompt)
    (spy-on 'eca-chat--notify-status-changed)
    (eca-chat-resume-test--list (list :id "old" :title "Old chat"))
    (let ((new-chat (eca-chat-resume-test--make-chat
                     session "new" :prompt "/resume" :welcome t)))
      (with-current-buffer new-chat
        (eca-chat--key-pressed-return))
      (expect (buffer-live-p new-chat) :to-be-truthy)
      ;; The server makes the buffer of the resumed chat, then answers.
      (let ((resumed (eca-chat-resume-test--make-chat session "old")))
        (funcall (plist-get (eca-chat-resume-test--open-request)
                            :success-callback)
                 (list :found t :chatId "old" :title "Old chat"))
        (expect (buffer-live-p new-chat) :to-be nil)
        (expect (eca-get (eca--session-chats session) "new") :to-be nil)
        (expect (eca--session-last-chat-buffer session) :to-be resumed)
        (expect 'eca-chat-open :to-have-been-called-with session)))))

(provide 'eca-chat-resume-test)
;;; eca-chat-resume-test.el ends here

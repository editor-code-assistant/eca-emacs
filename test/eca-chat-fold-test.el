;;; eca-chat-fold-test.el --- Tests for eca-chat-fold -*- lexical-binding: t; -*-

(require 'buttercup)
(require 'cl-lib)
(require 'eca-chat)
(require 'eca-chat-test-helpers
         (expand-file-name "eca-chat-test-helpers"
                           (file-name-directory (or load-file-name byte-compile-current-file
                                                    buffer-file-name))))

(defvar eca-fold-test--session nil)

(defmacro eca-fold-test--with-chat (&rest body)
  "Run BODY in a live-laid-out chat buffer with folding enabled."
  (declare (indent 0) (debug t))
  `(let* ((eca-chat-fold-tool-calls t) (eca-chat-stream-flush-interval nil)
          (eca-fold-test--session (make-eca--session))
          (buf (eca-chat-test--make-live-render-buffer "")))
     (unwind-protect
         (eca-chat--with-current-buffer buf
           (setf (eca--session-chats eca-fold-test--session) (list (cons "chat-1" buf)))
           (dolist (tbl '(eca-chat--tool-call-prepare-counters eca-chat--tool-call-prepare-content-cache
                          eca-chat--tool-call-elapsed-times eca-chat--subagent-chat-id->tool-call-id
                          eca-chat--subagent-usage))
             (set (make-local-variable tbl) (make-hash-table :test 'equal)))
           ,@body)
       (when (buffer-live-p buf)
         (with-current-buffer buf (eca-chat--tool-call-elapsed-stop-all))
         (kill-buffer buf)))))

(defun eca-fold-test--emit (&rest events)
  "Render compact event DSL forms EVENTS into the current chat buffer."
  (cl-labels ((make (ev)
                (pcase ev
                  (`(text ,s) (list :type "text" :text s))
                  (`(reason ,type ,id . ,r) (append (list :type type :id id) r))
                  (`(hook ,type ,id ,name . ,r) (append (list :type type :id id :name name) r))
                  (`(tool ,type ,id . ,r)
                   (append (list :type type :id id :name "tool" :server "srv"
                                 :summary id :arguments "{}" :details '(:type "generic")) r))))
              (send (c &optional p)
                (eca-chat--render-content eca-fold-test--session (current-buffer) "assistant" c nil p)))
    (dolist (ev events)
      (pcase ev
        (`(run . ,ids) (dolist (id ids) (send (make `(tool "toolCallRun" ,id)))))
        (`(think ,id) (dolist (c `((reason "reasonStarted" ,id) (reason "reasonText" ,id :text "hmm")
                                   (reason "reasonFinished" ,id))) (send (make c))))
        (`(sub ,p ,type ,id . ,r) (send (make `(tool ,type ,id ,@r)) p))
        (`(ask ,id) (eca-chat-handle-ask-question eca-fold-test--session '(:id 1)
                      (list :chatId "chat-1" :toolCallId id :question "Which?" :options '("A" "B"))))
        (`(user ,s ,id) (eca-chat-test--render-user-message (current-buffer) s id))
        (`(flag ,s ,id ,after) (eca-chat-test--render-flag (current-buffer) s id after))
        (`(history . ,evs) (eca-chat--render-history-contents eca-fold-test--session (current-buffer)
                             (mapcar (lambda (e) (list :role "assistant" :content (make e))) evs)))
        (_ (send (make ev)))))))

(defun eca-fold-test--shown ()
  "Return visible chat lines before the prompt, folds as `[LABEL]'."
  (let ((pos (point-min)) (end (eca-chat--prompt-area-start-point)) (shown ""))
    (while (< pos end)
      (let ((next (min (next-single-char-property-change pos 'invisible nil end)
                       (next-single-char-property-change pos 'display nil end)))
            (head (get-char-property pos 'eca-chat--fold-head)))
        (unless (invisible-p (get-char-property pos 'invisible))
          (setq shown (concat shown (if (and head (= pos (overlay-start head)))
                                        (format "[%s]" (overlay-get head 'display))
                                      (buffer-substring-no-properties pos next)))))
        (setq pos next)))
    (mapcar (lambda (l) (string-remove-suffix (concat " " eca-chat-mcp-tool-call-loading-symbol) l))
            (split-string (string-trim shown) "\n"))))

(describe "eca-chat-fold-tool-calls"
  (before-each
    (spy-on 'eca-api-send-request-response)
    (spy-on 'eca--session-workspace-folders)
    (spy-on 'eca-session :and-call-fake (lambda (&rest _) eca-fold-test--session)))

  (it "folds runs with summary labels, hooks, subagents, mid-chat toggle, and history"
    (expect (default-value 'eca-chat-fold-tool-calls) :to-be nil)
    (eca-fold-test--with-chat
      (let ((eca-chat-fold-tool-calls nil))
        (eca-fold-test--emit '(think "r1") '(run "t1" "t2"))
        (expect (eca-fold-test--shown) :to-equal '("Thought" "t1" "t2"))))
    (eca-fold-test--with-chat
      (eca-fold-test--emit '(text "Hi.") '(reason "reasonStarted" "r1") '(reason "reasonText" "r1" :text "a"))
      (expect (eca-fold-test--shown) :to-equal '("Hi." "" "[Thinking…]"))
      (eca-fold-test--emit '(reason "reasonFinished" "r1") '(run "t1" "t2") '(text "Mid.")
                           '(hook "hookActionFinished" "h1" "lint" :status 0) '(run "t3")
                           '(sub "t3" "toolCallPrepare" "c1" :argumentsText "{") '(sub "t3" "toolCallRun" "c1")
                           '(sub "t3" "toolCalled" "c1" :error t) '(tool "toolCallRejected" "t2") '(text "End."))
      (expect (eca-fold-test--shown)
              :to-equal '("Hi." "" "[Thought · 2 tool calls · 1 failed]" "" "Mid." ""
                          "Executed hook 'lint'" "[2 tool calls · 1 failed]" "" "End."))
      (setq eca-chat-fold-tool-calls nil)
      (eca-fold-test--emit '(run "t4") '(tool "toolCalled" "t1" :error t))
      (expect (nth 2 (eca-fold-test--shown)) :to-equal "[Thought · 2 tool calls · 2 failed]")
      (expect (car (last (eca-fold-test--shown))) :to-equal "t4"))
    (eca-fold-test--with-chat
      (eca-fold-test--emit
       '(run "t3")
       '(history (reason "reasonStarted" "r1") (reason "reasonFinished" "r1")
                 (tool "toolCallRun" "t1") (tool "toolCalled" "t1") (text "Older.") (tool "toolCalled" "t2"))
       '(history (tool "toolCalled" "t0")))
      (expect (seq-remove #'string-empty-p (eca-fold-test--shown))
              :to-equal '("[1 tool call]" "[Thought · 1 tool call]" "Older." "[1 tool call]" "[1 tool call]"))))

  (it "toggles via RET, TAB, unfocused-window mouse-1, and commands preserving undo/prompt"
    (eca-fold-test--with-chat
      (spy-on 'eca-chat--send-prompt)
      (spy-on 'eca-assert-session-running)
      (spy-on 'eca-chat--get-last-buffer :and-return-value (current-buffer))
      (eca-fold-test--emit '(run "t1" "t2") '(text "Done."))
      (eca-chat--set-prompt "draft")
      (let* ((buf (current-buffer))
             (hpos (overlay-start (get-char-property (- (eca-chat-test--block-start buf "t1") 2)
                                                     'eca-chat--fold-head)))
             (text (buffer-string)) (undo (list '(1 . 2))))
        (dolist (key '("RET" "TAB"))
          (dolist (move (list #'ignore #'end-of-visible-line))
            (goto-char hpos) (funcall move)
            (call-interactively (lookup-key eca-chat-mode-map (kbd key)))
            (expect (eca-fold-test--shown) :to-equal '("[2 tool calls]" "t1" "t2" "" "Done."))
            (goto-char hpos) (call-interactively (lookup-key eca-chat-mode-map (kbd key)))
            (expect (eca-fold-test--shown) :to-equal '("[2 tool calls]" "" "Done."))))
        (setq buffer-undo-list undo)
        (save-window-excursion
          (let* ((win (selected-window)) (ev (list 'mouse-1 (list win hpos '(0 . 0) 0)))
                 (click (lookup-key (get-char-property hpos 'keymap) (kbd "<mouse-1>"))))
            (set-window-buffer win buf)
            (with-temp-buffer
              (funcall click ev)
              (expect (with-current-buffer buf (eca-fold-test--shown)) :to-equal '("[2 tool calls]" "t1" "t2" "" "Done."))
              (eca-chat-expandable-toggle-at-margin ev)
              (expect (with-current-buffer buf (eca-fold-test--shown)) :to-equal '("[2 tool calls]" "" "Done.")))))
        (expect buffer-undo-list :to-be undo)
        (goto-char (point-max)) (eca-chat-toggle-expandable-block)
        (expect (eca-fold-test--shown) :to-equal '("[2 tool calls]" "t1" "t2" "" "Done."))
        (eca-chat-expand-all-blocks) (eca-chat-collapse-all-blocks)
        (expect (eca-fold-test--shown) :to-equal '("[2 tool calls]" "" "Done."))
        (expect (eca-chat--prompt-content) :to-equal "draft")
        (expect (buffer-string) :to-equal text)
        (expect 'eca-chat--send-prompt :not :to-have-been-called))))

  (it "unfolds for approvals including subagents, shrink-off, and manual-open restore"
    (dolist (case '((t 10000) (nil 10000) (t 1)))
      (eca-fold-test--with-chat
        (let ((eca-chat-expand-pending-approval-tools (car case))
              (eca-chat-tool-call-auto-expansion-max-length (cadr case)))
          (eca-fold-test--emit '(run "t1") '(tool "toolCallPrepare" "t2" :argumentsText "{}")
                               '(tool "toolCallRun" "t2" :manualApproval t))
          (expect (car (eca-fold-test--shown)) :to-equal "[2 tool calls · approval required]")
          (expect (invisible-p (get-char-property (eca-chat--tool-call-accept-button-pos "t2") 'invisible)) :to-be nil)
          (eca-chat--fold-toggle (get-char-property (point-min) 'eca-chat--fold-head))
          (expect (invisible-p (get-char-property (eca-chat-test--block-start (current-buffer) "t2") 'invisible)) :to-be nil)
          (eca-fold-test--emit '(tool "toolCallRunning" "t2") '(tool "toolCalled" "t2"))
          (expect (eca-fold-test--shown) :to-equal '("[2 tool calls]")))))
    (eca-fold-test--with-chat
      (let ((eca-chat-shrink-called-tools nil))
        (eca-fold-test--emit '(tool "toolCallRun" "t1" :manualApproval t) '(tool "toolCalled" "t1"))
        (expect (eca-fold-test--shown) :to-equal '("[1 tool call]"))))
    (eca-fold-test--with-chat
      (eca-fold-test--emit '(run "t1"))
      (eca-chat--fold-toggle (get-char-property (point-min) 'eca-chat--fold-head))
      (eca-fold-test--emit '(tool "toolCallRun" "t2" :manualApproval t) '(tool "toolCalled" "t2"))
      (expect (eca-fold-test--shown) :to-equal '("[2 tool calls]" "t1" "t2")))
    (eca-fold-test--with-chat
      (eca-fold-test--emit '(run "t1") '(sub "t1" "toolCallRun" "c1" :manualApproval t))
      (expect (invisible-p (get-char-property (eca-chat--tool-call-accept-button-pos "c1") 'invisible)) :to-be nil)
      (eca-fold-test--emit '(sub "t1" "toolCallRejected" "c1"))
      (expect (eca-fold-test--shown) :to-equal '("[2 tool calls · 1 failed]"))))

  (it "unfolds for top-level and nested subagent pending questions until all settle"
    (eca-fold-test--with-chat
      (eca-fold-test--emit '(run "q1" "q2") '(ask "q1") '(ask "q2"))
      (expect (car (eca-fold-test--shown)) :to-equal "[2 tool calls · answer required]")
      (eca-chat--answer-question (car eca-chat--pending-questions) "A")
      (expect (invisible-p (get-char-property (eca-chat-test--block-start (current-buffer) "q2") 'invisible)) :to-be nil)
      (eca-fold-test--emit '(tool "toolCalled" "q2"))
      (expect (eca-fold-test--shown) :to-equal '("[2 tool calls]")))
    (eca-fold-test--with-chat
      (eca-fold-test--emit '(run "t1") '(sub "t1" "toolCallRun" "c1"))
      (eca-chat--expandable-content-toggle "t1" t nil)
      (eca-fold-test--emit '(ask "c1"))
      (expect (car (eca-fold-test--shown)) :to-equal "[2 tool calls · answer required]")
      (eca-chat--answer-question (car eca-chat--pending-questions) "A")
      (expect (eca-fold-test--shown) :to-equal '("[2 tool calls]"))))

  (it "splits both collapsed and open folds around an inserted flag"
    (eca-fold-test--with-chat
      (eca-fold-test--emit '(run "t1" "t2" "t3") '(flag "checkpoint" "f1" "t1"))
      (let ((ls (seq-remove #'string-empty-p (eca-fold-test--shown))))
        (expect (nth 0 ls) :to-equal "[1 tool call]")
        (expect (nth 1 ls) :to-match "checkpoint")
        (expect (nth 2 ls) :to-equal "[2 tool calls]")))
    (eca-fold-test--with-chat
      (eca-fold-test--emit '(run "t1" "t2" "t3"))
      (eca-chat--fold-set-all t)
      (eca-fold-test--emit '(flag "checkpoint" "f1" "t1"))
      (expect (seq-filter (lambda (l) (member l '("t1" "t2" "t3"))) (eca-fold-test--shown))
              :to-equal '("t1" "t2" "t3"))
      (eca-chat--truncate-from "t3")
      (expect (seq-filter (lambda (l) (string-prefix-p "[" l)) (eca-fold-test--shown))
              :to-equal '("[1 tool call]" "[1 tool call]"))))

  (it "handles rollback truncation, turn positions, and restacking preceding blocks"
    (eca-fold-test--with-chat
      (eca-fold-test--emit '(user "one" "u1"))
      (let ((pos eca-chat--last-user-message-pos))
        (eca-fold-test--emit '(hook "hookActionFinished" "h1" "lint" :status 0)
                             '(run "t1" "t2") '(user "two" "u2") '(run "t3"))
        (expect eca-chat--last-user-message-pos :not :to-be-less-than pos))
      (eca-chat--set-prompt "draft")
      (eca-chat--truncate-from "u2")
      (expect (car (last (eca-fold-test--shown))) :to-equal "[2 tool calls]")
      (eca-chat--truncate-from "t2")
      (expect (car (last (eca-fold-test--shown))) :to-equal "[1 tool call]")
      (eca-chat--truncate-from "t1")
      (expect (buffer-string) :not :to-match "›")
      (expect (eca-chat--prompt-content) :to-equal "draft")
      (eca-fold-test--emit '(text "After."))
      (expect (last (eca-fold-test--shown) 3) :to-equal '("Executed hook 'lint'" "" "After."))))

  (it "skips closed folds during prev and next expandable block navigation"
    (eca-fold-test--with-chat
      (spy-on 'eca-assert-session-running)
      (eca-fold-test--emit '(hook "hookActionFinished" "h1" "lint" :status 0)
                           '(run "t1" "t2") '(hook "hookActionFinished" "h2" "fmt" :status 0))
      (let ((h1 (eca-chat-test--block-start (current-buffer) "h1"))
            (h2 (eca-chat-test--block-start (current-buffer) "h2"))
            (t1 (eca-chat-test--block-start (current-buffer) "t1")))
        (goto-char h2) (eca-chat-go-to-prev-expandable-block) (expect (point) :to-equal h1)
        (eca-chat-go-to-next-expandable-block) (expect (point) :to-equal h2)
        (eca-chat--fold-set-all t) (goto-char h1) (eca-chat-go-to-next-expandable-block)
        (expect (point) :to-equal t1)))))

;;; eca-chat-fold-test.el ends here

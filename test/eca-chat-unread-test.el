;;; eca-chat-unread-test.el --- Tests for unread chats -*- lexical-binding: t; -*-
;;; Commentary:
;; Verify unread lifecycle, tab caches, rendered faces and display hooks.
;;; Code:
(require 'buttercup)
(require 'cl-lib)
(require 'tab-line)
(require 'eca-chat)

(describe "eca-chat unread responses"
  (let (session chat sibling)
    (before-each
      (setq chat (generate-new-buffer " *test-unread-chat*"))
      (setq sibling (generate-new-buffer " *test-unread-sibling*"))
      (setq session (make-eca--session
                     :chats (list (cons "B" sibling) (cons "A" chat))))
      (dolist (buffer (list chat sibling))
        (with-current-buffer buffer
          (setq-local major-mode 'eca-chat-mode)
          (setq-local eca-chat--title "Response")
          (setq-local eca-chat--pending-approvals-cache nil)))
      (spy-on 'eca-session :and-return-value session)
      ;; No prompt area is needed to exercise the loading state machine.
      (spy-on 'eca-chat--refresh-transient-area))

    (after-each
      (eca-chat--invalidate-tab-line-cache session)
      (dolist (buffer (list chat sibling))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (dolist (timer (list eca-chat--modeline-timer
                                 eca-chat--stopping-safety-timer))
              (when (timerp timer)
                (cancel-timer timer))))
          (kill-buffer buffer))))

    (it "starts read and rejects nil or killed buffers"
      (expect (eca-chat-unread-p chat) :to-be nil)
      (expect (eca-chat-unread-p nil) :to-be nil)
      (kill-buffer sibling)
      (expect (eca-chat-unread-p sibling) :to-be nil))

    (it "marks a hidden finished turn unread and refreshes a cached tab"
      (with-current-buffer chat
        (eca-chat--set-chat-loading session t))
      (with-current-buffer sibling
        (let ((before (eca-chat--tab-line-stable-tabs session)))
          (expect (cdr (assq 'name (car before))) :not :to-match "●")
          (with-current-buffer chat
            (eca-chat--set-chat-loading session nil))
          (expect (eca-chat-unread-p chat) :to-be-truthy)
          (expect (eca-chat-unread-p sibling) :to-be nil)
          (let* ((after (eca-chat--tab-line-stable-tabs session))
                 (tab (car after)))
            (expect after :not :to-be before)
            (expect (cdr (assq 'buffer tab)) :to-be chat)
            (expect (cdr (assq 'name tab)) :to-match "● Response")
            (expect (cdr (assq 'active tab)) :to-be nil)))))

    (it "notifies integrations when a hidden turn finishes"
      (with-current-buffer chat
        (eca-chat--set-chat-loading session t)
        (spy-on 'eca-chat--notify-status-changed)
        (eca-chat--set-chat-loading session nil)
        (expect 'eca-chat--notify-status-changed
                :to-have-been-called-with session)))

    (it "does not mark a turn unread when shown in an unselected window"
      (save-window-excursion
        (delete-other-windows)
        (set-window-buffer (selected-window) sibling)
        (let ((window (split-window-below)))
          (set-window-buffer window chat)
          (with-current-buffer chat
            (eca-chat--set-chat-loading session t)
            (eca-chat--set-chat-loading session nil))
          (expect (eca-chat-unread-p chat) :to-be nil))))

    (it "ignores windows in hidden or iconified frames on completion"
      (with-current-buffer chat
        (eca-chat--set-chat-loading session t)
        ;; Simulate a window returned for all frames but not visible ones.
        (cl-letf (((symbol-function 'get-buffer-window)
                   (lambda (_buffer &optional frames)
                     (unless (eq frames 'visible) (selected-window)))))
          (eca-chat--set-chat-loading session nil))
        (expect (eca-chat-unread-p chat) :to-be-truthy)))

    (it "does not mark a turn unread when its response shows elsewhere"
      (let* ((calls nil)
             (eca-chat-response-seen-functions
              (list (lambda (s) (push (cons s (current-buffer)) calls) nil)
                    (lambda (_s) t))))
        (with-current-buffer chat
          (eca-chat--set-chat-loading session t)
          (eca-chat--set-chat-loading session nil))
        (expect (eca-chat-unread-p chat) :to-be nil)
        ;; Called with the session, in the chat buffer that finished.
        (expect calls :to-equal (list (cons session chat)))))

    (it "marks a turn unread when no seen function claims its response"
      (let ((eca-chat-response-seen-functions (list #'ignore)))
        (with-current-buffer chat
          (eca-chat--set-chat-loading session t)
          (eca-chat--set-chat-loading session nil))
        (expect (eca-chat-unread-p chat) :to-be-truthy)))

    (it "does not ask seen functions about a displayed chat"
      (save-window-excursion
        (set-window-buffer (selected-window) chat)
        (let ((eca-chat-response-seen-functions
               (list (lambda (_s) (error "Should not be called")))))
          (with-current-buffer chat
            (eca-chat--set-chat-loading session t)
            (eca-chat--set-chat-loading session nil))
          (expect (eca-chat-unread-p chat) :to-be nil))))

    (it "counts a failing seen function as unseen and still ends the turn"
      (let ((debug-on-error nil)
            (inhibit-message t)
            (eca-chat-response-seen-functions
             (list (lambda (_s) (error "Boom")))))
        (with-current-buffer chat
          (eca-chat--set-chat-loading session t)
          (expect (eca-chat--set-chat-loading session nil) :not :to-throw)
          (expect eca-chat--unread :to-be-truthy)
          (expect eca-chat--chat-loading :to-be nil)
          (expect eca-chat--modeline-timer :to-be nil))))

    (it "counts the live unread chats of a session"
      (expect (eca-chat-session-unread-count session) :to-equal 0)
      (dolist (buffer (list chat sibling))
        (with-current-buffer buffer
          (setq-local eca-chat--unread t)))
      (expect (eca-chat-session-unread-count session) :to-equal 2)
      (kill-buffer sibling)
      (expect (eca-chat-session-unread-count session) :to-equal 1))

    (it "does not invent an unread response for an idle or untimed stop"
      (with-current-buffer chat
        (eca-chat--set-chat-loading session nil)
        (expect eca-chat--unread :to-be nil)
        (setq-local eca-chat--chat-loading t)
        (eca-chat--set-chat-loading session nil)
        (expect eca-chat--unread :to-be nil)))

    (it "does not mark a response unread again on a duplicate stop"
      (with-current-buffer chat
        (eca-chat--set-chat-loading session t)
        (eca-chat--set-chat-loading session nil)
        (eca-chat--clear-unread session)
        (eca-chat--set-chat-loading session nil)
        (expect eca-chat--unread :to-be nil)))

    (it "does not mark a stopping turn unread until it finishes"
      (with-current-buffer chat
        (eca-chat--set-chat-loading session t)
        (eca-chat--set-chat-loading session 'stopping)
        (expect eca-chat--unread :to-be nil)
        (eca-chat--set-chat-loading session nil)
        (expect eca-chat--unread :to-be-truthy)))

    (it "clears both tab caches and notifies once when marked read"
      (save-window-excursion
        (set-window-buffer (selected-window) sibling)
        (with-current-buffer chat
          (setq-local eca-chat--unread t)
          (eca-chat--tab-line-stable-tabs session)
          (set-window-parameter (selected-window) 'tab-line-cache 'stale)
          (spy-on 'eca-chat--notify-status-changed)
          (eca-chat--clear-unread)
          (expect (gethash session eca-chat--tab-line-cache-by-session)
                  :to-be nil)
          (expect (window-parameter (selected-window) 'tab-line-cache)
                  :to-be nil)
          (expect (eca-chat--tab-line-tab-name chat) :not :to-match "●")
          (expect 'eca-chat--notify-status-changed
                  :to-have-been-called-with session)
          (eca-chat--clear-unread)
          (expect 'eca-chat--notify-status-changed
                  :to-have-been-called-times 1))))

    (it "does no cache or redraw work when already read"
      (with-current-buffer chat
        (spy-on 'eca-chat--invalidate-tab-line-cache)
        (spy-on 'eca-chat--force-tab-line-update)
        (spy-on 'eca-chat--notify-status-changed)
        (eca-chat--clear-unread session)
        (expect 'eca-chat--invalidate-tab-line-cache
                :not :to-have-been-called)
        (expect 'eca-chat--force-tab-line-update :not :to-have-been-called)
        (expect 'eca-chat--notify-status-changed :not :to-have-been-called)))

    (it "clears unread when ECA switches to the chat"
      (save-window-excursion
        (set-window-buffer (selected-window) chat)
        (with-current-buffer chat
          (setq-local eca-chat--unread t))
        (eca-chat--switch-to-buffer chat session)
        (expect (eca-chat-unread-p chat) :to-be nil)
        (expect (eca--session-last-chat-buffer session) :to-be chat)))

    (it "clears unread through the post-command fallback"
      (with-current-buffer chat
        (setq-local eca-chat--unread t)
        (eca-chat--sync-last-buffer)
        (expect eca-chat--unread :to-be nil)
        (expect (eca--session-last-chat-buffer session) :to-be chat)))

    (it "registers the display hook locally even with tabs disabled"
      (with-current-buffer chat
        (let ((eca--chat-init-session session)
              (eca--chat-init-skip-welcome t)
              (eca-chat-tab-line nil))
          (spy-on 'run-with-timer)
          (eca-chat-mode)
          (expect (local-variable-p 'pre-redisplay-functions)
                  :to-be-truthy)
          (expect (memq #'eca-chat--clear-unread-when-visible
                        pre-redisplay-functions)
                  :to-be-truthy)
          (expect (memq #'eca-chat--clear-unread-when-visible
                        (default-value 'pre-redisplay-functions))
                  :to-be nil))))

    (it "resets unread state and notifies when the chat is cleared"
      (with-current-buffer chat
        (let ((eca--chat-init-session session)
              (eca--chat-init-skip-welcome t))
          (spy-on 'run-with-timer)
          (eca-chat-mode)
          (setq-local eca-chat--unread t)
          (eca-chat--tab-line-stable-tabs session)
          (spy-on 'eca-chat--notify-status-changed)
          (eca-chat--clear)
          (expect eca-chat--unread :to-be nil)
          (expect (gethash session eca-chat--tab-line-cache-by-session)
                  :to-be nil)
          (expect 'eca-chat--notify-status-changed
                  :to-have-been-called-with session))))

    (it "clears unread on redisplay of a newly shown unselected chat"
      (save-window-excursion
        (delete-other-windows)
        (set-window-buffer (selected-window) sibling)
        (let ((window (split-window-below)))
          (set-window-buffer window chat)
          (with-current-buffer chat
            (setq-local eca-chat--unread t))
          ;; Do not rely on the caller making the chat buffer current.
          (with-current-buffer sibling
            (eca-chat--clear-unread-when-visible window))
          (expect (eca-chat-unread-p chat) :to-be nil)
          ;; Merely displaying a chat must not make it the selected chat.
          (expect (eca--session-last-chat-buffer session) :to-be nil))))

    (it "does not clear a hidden chat when another window redisplays"
      (with-current-buffer chat
        (setq-local eca-chat--unread t)
        (eca-chat--clear-unread-when-visible (selected-window))
        (expect eca-chat--unread :to-be-truthy)))

    (it "clears unread once when an unchanged frame becomes visible"
      (save-window-excursion
        (set-window-buffer (selected-window) chat)
        (with-current-buffer chat
          (setq-local eca-chat--unread t)
          (setq-local pre-redisplay-functions
                      '(eca-chat--clear-unread-when-visible))
          (spy-on 'eca-chat--notify-status-changed)
          ;; Use Emacs's dispatcher, as redisplay does even without a
          ;; buffer, size or selection change.  Frames are simulated so
          ;; this also runs in batch mode and on all CI platforms.
          (dolist (visibility '(nil icon t t))
            (cl-letf (((symbol-function 'frame-visible-p)
                       (lambda (&optional _frame) visibility)))
              (funcall pre-redisplay-function (list (selected-window))))
            (expect eca-chat--unread :to-be (not (eq t visibility))))
          (expect 'eca-chat--notify-status-changed
                  :to-have-been-called-times 1))))

    (it "renders a visible marker and the unread face on an inactive tab"
      (with-current-buffer chat
        (setq-local eca-chat--unread t))
      (with-current-buffer sibling
        (let* ((tabs (eca-chat--tab-line-tabs))
               (tab (car tabs))
               (tab-line-tab-face-functions '(eca-chat--tab-line-face))
               (rendered (tab-line-tab-name-format-default tab tabs)))
          (expect rendered :to-match "● Response")
          ;; String equality ignores properties: inspect actual rendering.
          (dolist (pos (list (string-match "●" rendered)
                             (string-match "Response" rendered)))
            (expect (get-text-property pos 'face rendered)
                    :to-equal
                    '(:inherit (eca-chat-tab-unread-face
                                tab-line-tab-inactive)))))))

    (it "retains idle selected and unselected faces after reading"
      (with-current-buffer chat
        (setq-local eca-chat--unread t)
        (eca-chat--clear-unread session)
        (let ((tab (eca-chat--tab-line-tab-data chat)))
          (expect (eca-chat--tab-line-face tab nil 'tab-line-tab nil nil)
                  :to-equal '(:inherit (eca-tab-inactive-face tab-line-tab)))
          (expect (eca-chat--tab-line-face
                   (append tab '((selected . t))) nil 'tab-line-tab nil nil)
                  :to-be 'tab-line-tab))))

    (it "keeps loading and approval faces ahead of unread styling"
      (with-current-buffer chat
        (setq-local eca-chat--unread t)
        (dolist (state '(loading approval))
          (setq-local eca-chat--chat-loading (eq state 'loading))
          (setq-local eca-chat--pending-approvals-cache (eq state 'approval))
          (let ((tab (eca-chat--tab-line-tab-data chat)))
            (expect (eca-chat--tab-line-face tab nil 'tab-line-tab nil nil)
                    :to-equal
                    '(:inherit (eca-chat-tab-inactive-active-face
                                tab-line-tab)))
            (expect (eca-chat--tab-line-face
                     (append tab '((selected . t))) nil 'tab-line-tab nil nil)
                    :to-equal
                    '(:inherit (eca-chat-tab-active-face tab-line-tab)))
            (expect (cdr (assq 'name tab)) :to-match "●")
            (when (eq state 'approval)
              (expect (cdr (assq 'name tab)) :to-match "🚧"))))))))

(provide 'eca-chat-unread-test)
;;; eca-chat-unread-test.el ends here

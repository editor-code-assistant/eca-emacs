;;; eca-chat-test-helpers.el --- Render chat fixtures -*- lexical-binding: t; -*-

(require 'buttercup)
(require 'eca-chat)

(defun eca-chat-test--make-live-render-buffer (content)
  "Create a render buffer laid out like a real chat: CONTENT then prompt block.
Mirrors `eca-chat--clear' followed by `eca-chat--insert-prompt-string',
so the content insertion point sits right before the newline that
precedes the prompt separator.  Caller must kill the buffer."
  (let ((buf (generate-new-buffer " *test-chat-live*")))
    (with-current-buffer buf
      (insert content "\n")
      (eca-chat--insert-prompt-string)
      (setq major-mode 'eca-chat-mode)
      (setq-local eca-chat--id "chat-1")
      (setq-local eca-chat-expandable--id->ov (make-hash-table :test 'equal)))
    buf))

(defun eca-chat-test--render-user-message (buf text id)
  "Render TEXT as a user message with content id ID into BUF."
  (with-current-buffer buf
    (spy-on 'font-lock-ensure)
    (spy-on 'eca-chat--ensure-prompt-visible)
    (eca-chat--render-content (make-eca--session) buf "user"
                              (list :type "text" :text text :contentId id)
                              nil)))

(defun eca-chat-test--render-flag (buf text id &optional after-id)
  "Render a flag TEXT with ID into BUF, optionally after AFTER-ID."
  (with-current-buffer buf
    (eca-chat--render-content (make-eca--session) buf "system"
                              (append (list :type "flag" :text text
                                            :contentId id)
                                      (when after-id
                                        (list :afterContentId after-id)))
                              nil)))

(defun eca-chat-test--block-start (buf id)
  "Return the start of the expandable block ID in BUF, or nil."
  (with-current-buffer buf
    (-some-> (eca-chat--get-expandable-content id) (overlay-start))))

(provide 'eca-chat-test-helpers)
;;; eca-chat-test-helpers.el ends here

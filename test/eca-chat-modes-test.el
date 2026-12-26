;;; eca-chat-modes-test.el --- Minor modes kept out of chats -*- lexical-binding: t; -*-

(require 'buttercup)
(require 'eca-chat)

(defvar flycheck-mode)
(defvar flycheck-global-modes)
(declare-function global-flycheck-mode "ext:flycheck" (&optional arg))

(defun eca-chat-modes-test--chat ()
  "Return a new chat buffer, its name not hiding it from global modes."
  (let ((buf (generate-new-buffer "eca-chat-modes-test")))
    (with-current-buffer buf
      (let ((eca--chat-init-session (make-eca--session))
            (eca--chat-init-skip-welcome t))
        (eca-chat-mode)))
    buf))

(describe "eca-chat-mode and flycheck"
  :var (buf)
  (after-each
    (when (buffer-live-p buf) (kill-buffer buf))
    (when (fboundp 'global-flycheck-mode) (global-flycheck-mode -1)))

  (it "keeps global flycheck out of chats"
    (setq buf (eca-chat-modes-test--chat))
    (with-current-buffer buf
      (expect (local-variable-p 'flycheck-global-modes) :to-be-truthy)
      (expect flycheck-global-modes :to-be nil)))

  (it "keeps a global flycheck on before the chat opens off it"
    (unless (require 'flycheck nil t)
      (buttercup-skip "flycheck not installed"))
    (global-flycheck-mode 1)
    (setq buf (eca-chat-modes-test--chat))
    (with-current-buffer buf
      (expect (bound-and-true-p flycheck-mode) :to-be nil)
      (expect (memq 'flycheck-perform-deferred-syntax-check post-command-hook)
              :to-be nil))
    ;; While other buffers get it.
    (with-temp-buffer
      (rename-buffer "eca-chat-modes-test-other" t)
      (emacs-lisp-mode)
      (expect (bound-and-true-p flycheck-mode) :to-be-truthy)))

  (it "keeps a global flycheck turned on later off chats"
    (unless (require 'flycheck nil t)
      (buttercup-skip "flycheck not installed"))
    (setq buf (eca-chat-modes-test--chat))
    (global-flycheck-mode 1)
    (with-current-buffer buf
      (expect (bound-and-true-p flycheck-mode) :to-be nil)))

  (it "keeps eldoc on for the hints about tasks and context"
    (setq buf (eca-chat-modes-test--chat))
    (with-current-buffer buf
      (expect (bound-and-true-p eldoc-mode) :to-be-truthy)
      (expect (memq 'eca-chat-eldoc-function eldoc-documentation-functions)
              :to-be-truthy))))

;;; eca-chat-modes-test.el ends here

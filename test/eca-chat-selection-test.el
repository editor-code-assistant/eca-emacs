;;; eca-chat-selection-test.el --- Chat selection state tests -*- lexical-binding: t; -*-
;;; Commentary:
;; Verify that model, variant, and agent state is routed to the active chat.
;;; Code:

(require 'buttercup)
(require 'eca)
(require 'eca-chat)

(defun eca-selection-test--make-chat (session id)
  "Create and register a chat buffer with ID for SESSION."
  (let ((buffer (generate-new-buffer
                 (format " *eca-selection-test:%s*" id))))
    (with-current-buffer buffer
      (setq major-mode 'eca-chat-mode)
      (setq-local eca-chat--id id)
      (setq-local eca-chat--closed nil))
    (setf (eca--session-chats session)
          (eca-assoc (eca--session-chats session) id buffer))
    buffer))

(defun eca-selection-test--kill-buffers (&rest buffers)
  "Kill live BUFFERS without running chat hooks."
  (let ((kill-buffer-hook nil))
    (dolist (buffer buffers)
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(describe "eca config transcription"
  (it "keeps the providers that transcribe, session-wide, until told others"
    (let ((session (make-eca--session)))
      (eca-config-updated
       session '(:chat (:transcription (:providers ["openai" "anthropic"]))))
      (expect (eca--session-transcription-providers session)
              :to-equal '("openai" "anthropic"))
      (eca-config-updated session '(:chat (:selectVariant "high")))
      (expect (eca--session-transcription-providers session)
              :to-equal '("openai" "anthropic"))
      (eca-config-updated session '(:chat (:transcription (:providers []))))
      (expect (eca--session-transcription-providers session) :to-be nil)))

  (it "lets each chat dictate when its own model's provider transcribes"
    (let ((session (make-eca--session :transcription-providers '("openai")))
          a b)
      (unwind-protect
          (cl-letf (((symbol-function 'eca-chat--selection-session)
                     (lambda () session)))
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B"))
            (with-current-buffer a
              (setq-local eca-chat--selected-model "openai/gpt-5"))
            (with-current-buffer b
              (setq-local eca-chat--selected-model "github-copilot/gpt-5"))
            (expect (with-current-buffer a (eca-chat--transcription-available-p))
                    :to-be t)
            (expect (with-current-buffer b (eca-chat--transcription-available-p))
                    :to-be nil)
            ;; A session-wide update, e.g. after B picks a model before its
            ;; first prompt, leaves each chat on its own model.
            (eca-config-updated
             session '(:chat (:variants [] :transcription (:providers ["openai"]))))
            (expect (with-current-buffer a (eca-chat--transcription-available-p))
                    :to-be t)
            (expect (with-current-buffer b (eca-chat--transcription-available-p))
                    :to-be nil)
            (eca-config-updated session '(:chatId "B" :chat (:selectModel "openai/o3")))
            (expect (with-current-buffer b (eca-chat--transcription-available-p))
                    :to-be t))
        (eca-selection-test--kill-buffers a b))))

  (it "starts new chats on the session's model, its provider deciding"
    (let ((session (make-eca--session
                    :transcription-providers '("openai")
                    :chat-default-model "github-copilot/gpt-5")))
      (with-temp-buffer
        (cl-letf (((symbol-function 'eca-chat--selection-session)
                   (lambda () session)))
          (eca-chat--initialize-selection-state session)
          (expect (eca-chat--transcription-available-p) :to-be nil)
          (setf (eca--session-chat-default-model session) "openai/gpt-5")
          (eca-chat--initialize-selection-state session)
          (expect (eca-chat--transcription-available-p) :to-be t)))))

  (it "follows `eca-chat-custom-model'"
    (let ((session (make-eca--session :transcription-providers '("openai")))
          (eca-chat-custom-model "openai/gpt-5"))
      (with-temp-buffer
        (cl-letf (((symbol-function 'eca-chat--selection-session)
                   (lambda () session)))
          (setq-local eca-chat--selected-model "github-copilot/gpt-5")
          (expect (eca-chat--transcription-available-p) :to-be t)))))

  (it "reads the provider of provider/model ids only"
    (expect (eca-chat--model-provider "openrouter/openai/gpt-4o")
            :to-equal "openrouter")
    (expect (eca-chat--model-provider "gpt-5") :to-be nil)
    (expect (eca-chat--model-provider "/gpt-5") :to-be nil)
    (expect (eca-chat--model-provider nil) :to-be nil))

  (it "updates every chat's button when the providers change, a chat's when its model does"
    (let ((session (make-eca--session))
          (updated nil)
          a b)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B"))
            (spy-on 'eca-chat--refresh-prompt-prefix
                    :and-call-fake (lambda () (push (current-buffer) updated)))
            (eca-config-updated
             session '(:chat (:transcription (:providers ["openai"]))))
            (expect updated :to-have-same-items-as (list a b))
            (setq updated nil)
            (eca-config-updated session '(:chatId "A" :chat (:selectModel "openai/o3")))
            (expect updated :to-equal (list a)))
        (eca-selection-test--kill-buffers a b)))))

(describe "eca config chat scoping"
  (it "applies a top-level chatId update only to its chat"
    (let ((session
           (make-eca--session
            :chat-default-model "default-model"
            :chat-default-agent "default-agent"
            :chat-default-variant "default-variant"
            :chat-default-trust nil))
          a b)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B"))
            (with-current-buffer a
              (setq-local eca-chat--selected-model "model-a")
              (setq-local eca-chat--selected-agent "agent-a")
              (setq-local eca-chat--selected-variant "low")
              (setq-local eca-chat--selected-trust nil))
            (with-current-buffer b
              (setq-local eca-chat--selected-model "model-b")
              (setq-local eca-chat--selected-agent "agent-b")
              (setq-local eca-chat--selected-variant "medium")
              (setq-local eca-chat--selected-trust nil))
            (eca-config-updated
             session
             '(:chatId "A"
               :chat (:selectModel "model-new"
                      :selectAgent "agent-new"
                      :selectVariant "high"
                      :selectTrust t)))
            (expect (buffer-local-value 'eca-chat--selected-model a)
                    :to-equal "model-new")
            (expect (buffer-local-value 'eca-chat--selected-agent a)
                    :to-equal "agent-new")
            (expect (buffer-local-value 'eca-chat--selected-variant a)
                    :to-equal "high")
            (expect (buffer-local-value 'eca-chat--selected-trust a)
                    :to-be-truthy)
            (expect (buffer-local-value 'eca-chat--selected-model b)
                    :to-equal "model-b")
            (expect (buffer-local-value 'eca-chat--selected-agent b)
                    :to-equal "agent-b")
            (expect (buffer-local-value 'eca-chat--selected-variant b)
                    :to-equal "medium")
            (expect (buffer-local-value 'eca-chat--selected-trust b)
                    :to-be nil)
            (expect (eca--session-chat-default-model session)
                    :to-equal "default-model")
            (expect (eca--session-chat-default-agent session)
                    :to-equal "default-agent")
            (expect (eca--session-chat-default-variant session)
                    :to-equal "default-variant")
            (expect (eca--session-chat-default-trust session)
                    :to-be nil))
        (eca-selection-test--kill-buffers a b))))

  (it "keeps legacy unscoped updates session-wide"
    (let ((session (make-eca--session))
          a b)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B"))
            (eca-config-updated
             session
             '(:chat (:selectModel "model-default"
                      :selectAgent "agent-default"
                      :selectVariant "variant-default"
                      :selectTrust t)))
            (dolist (buffer (list a b))
              (expect (buffer-local-value 'eca-chat--selected-model buffer)
                      :to-equal "model-default")
              (expect (buffer-local-value 'eca-chat--selected-agent buffer)
                      :to-equal "agent-default")
              (expect (buffer-local-value 'eca-chat--selected-variant buffer)
                      :to-equal "variant-default")
              (expect (buffer-local-value 'eca-chat--selected-trust buffer)
                      :to-be-truthy))
            (expect (eca--session-chat-default-model session)
                    :to-equal "model-default")
            (expect (eca--session-chat-default-agent session)
                    :to-equal "agent-default")
            (expect (eca--session-chat-default-variant session)
                    :to-equal "variant-default")
            (expect (eca--session-chat-default-trust session)
                    :to-be-truthy))
        (eca-selection-test--kill-buffers a b)))))

(describe "chat open selection hydration"
  (it "hydrates an atomic selection without changing other chats"
    (let ((session
           (make-eca--session
            :opening-chat-id "A"
            :chat-default-model "default-model"
            :chat-default-agent "default-agent"
            :chat-default-variant "default-variant"
            :chat-default-trust nil))
          a b source)
      (spy-on 'eca-chat-open)
      (spy-on 'eca-chat--kill-empty-welcome-buffer)
      (spy-on 'eca-chat--refresh-load-older-control)
      (spy-on 'eca-chat--protect-non-prompt)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B")
                  source (generate-new-buffer " *eca-selection-source*"))
            (with-current-buffer a
              (setq-local eca-chat--selected-model "old-model")
              (setq-local eca-chat--selected-agent "old-agent")
              (setq-local eca-chat--selected-variant "old-variant")
              (setq-local eca-chat--available-variants '("old-variant"))
              (setq-local eca-chat--selected-trust nil))
            (with-current-buffer b
              (setq-local eca-chat--selected-model "model-b")
              (setq-local eca-chat--selected-agent "agent-b")
              (setq-local eca-chat--selected-variant "variant-b")
              (setq-local eca-chat--available-variants '("variant-b"))
              (setq-local eca-chat--selected-trust nil))
            (eca-chat--handle-open-response
             session source "A"
             '(:found t
               :title "Restored chat"
               :selection (:model "restored-model"
                           :agent "plan"
                           :variant "low"
                           :variants ["high" "low"]
                           :trust t)
               :meta (:total 42 :beforeCursor "older")))
            (expect (eca--session-opening-chat-id session) :to-be nil)
            (expect (eca--session-last-chat-buffer session) :to-be a)
            (expect (buffer-local-value 'eca-chat--selected-model a)
                    :to-equal "restored-model")
            (expect (buffer-local-value 'eca-chat--selected-agent a)
                    :to-equal "plan")
            (expect (buffer-local-value 'eca-chat--selected-variant a)
                    :to-equal "low")
            (expect (buffer-local-value 'eca-chat--available-variants a)
                    :to-equal '("high" "low"))
            (expect (buffer-local-value 'eca-chat--selected-trust a)
                    :to-be-truthy)
            (expect (buffer-local-value 'eca-chat--title a)
                    :to-equal "Restored chat")
            (expect (buffer-local-value 'eca-chat--history-total a)
                    :to-equal 42)
            (expect (buffer-local-value 'eca-chat--selected-model b)
                    :to-equal "model-b")
            (expect (buffer-local-value 'eca-chat--selected-agent b)
                    :to-equal "agent-b")
            (expect (buffer-local-value 'eca-chat--selected-variant b)
                    :to-equal "variant-b")
            (expect (buffer-local-value 'eca-chat--available-variants b)
                    :to-equal '("variant-b"))
            (expect (buffer-local-value 'eca-chat--selected-trust b)
                    :to-be nil)
            (expect (eca--session-chat-default-model session)
                    :to-equal "default-model")
            (expect (eca--session-chat-default-agent session)
                    :to-equal "default-agent")
            (expect (eca--session-chat-default-variant session)
                    :to-equal "default-variant")
            (expect (eca--session-chat-default-trust session)
                    :to-be nil))
        (eca-selection-test--kill-buffers a b source))))

  (it "refreshes a cached tab title after chat/open returns"
    (let ((session (make-eca--session :opening-chat-id "A"))
          a source)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-chat-open)
      (spy-on 'eca-chat--kill-empty-welcome-buffer)
      (spy-on 'eca-chat--refresh-load-older-control)
      (spy-on 'eca-chat--protect-non-prompt)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  source (generate-new-buffer " *eca-selection-source*"))
            (with-current-buffer a
              (setq-local eca-chat--title "Old title")
              (eca-chat--tab-line-tabs)
              (eca-chat--handle-open-response
               session source "A"
               '(:found t :title "Restored chat"))
              (expect (cdr (assq 'name (car (eca-chat--tab-line-tabs))))
                      :to-equal
                      (concat " "
                              (propertize "Restored chat"
                                          'font-lock-face 'eca-chat-title-face)
                              " "))))
        (eca-selection-test--kill-buffers a source))))

  (it "applies nullable and partial atomic selection fields"
    (let ((session (make-eca--session))
          chat)
      (unwind-protect
          (progn
            (setq chat (eca-selection-test--make-chat session "A"))
            (with-current-buffer chat
              (setq-local eca-chat--selected-model "model")
              (setq-local eca-chat--selected-agent "agent")
              (setq-local eca-chat--selected-variant "variant")
              (setq-local eca-chat--available-variants '("variant"))
              (setq-local eca-chat--selected-trust t))
            (eca-chat--apply-selection-snapshot
             '(:model nil :variant nil :trust nil)
             chat)
            (expect (buffer-local-value 'eca-chat--selected-model chat)
                    :to-be nil)
            (expect (buffer-local-value 'eca-chat--selected-agent chat)
                    :to-equal "agent")
            (expect (buffer-local-value 'eca-chat--selected-variant chat)
                    :to-be nil)
            (expect (buffer-local-value 'eca-chat--available-variants chat)
                    :to-equal '("variant"))
            (expect (buffer-local-value 'eca-chat--selected-trust chat)
                    :to-be nil))
        (eca-selection-test--kill-buffers chat))))

  (it "scopes legacy restore notifications to the opening chat"
    (let ((session
           (make-eca--session
            :opening-chat-id "A"
            :chat-default-model "default-model"
            :chat-default-variant "default-variant"
            :chat-default-trust nil))
          a b source)
      (spy-on 'eca-chat-open)
      (spy-on 'eca-chat--kill-empty-welcome-buffer)
      (spy-on 'eca-chat--refresh-load-older-control)
      (spy-on 'eca-chat--protect-non-prompt)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B")
                  source (generate-new-buffer " *eca-selection-source*"))
            (with-current-buffer a
              (setq-local eca-chat--selected-model "model-a")
              (setq-local eca-chat--selected-variant "variant-a")
              (setq-local eca-chat--selected-trust nil))
            (with-current-buffer b
              (setq-local eca-chat--selected-model "model-b")
              (setq-local eca-chat--selected-variant "variant-b")
              (setq-local eca-chat--selected-trust nil))
            (eca-config-updated
             session
             '(:chat (:selectModel "restored-model"
                      :variants ["low"]
                      :selectVariant "low")))
            (eca-config-updated session '(:chat (:selectTrust t)))
            (expect (buffer-local-value 'eca-chat--selected-model a)
                    :to-equal "restored-model")
            (expect (buffer-local-value 'eca-chat--selected-variant a)
                    :to-equal "low")
            (expect (buffer-local-value 'eca-chat--selected-trust a)
                    :to-be-truthy)
            (expect (buffer-local-value 'eca-chat--selected-model b)
                    :to-equal "model-b")
            (expect (buffer-local-value 'eca-chat--selected-variant b)
                    :to-equal "variant-b")
            (expect (buffer-local-value 'eca-chat--selected-trust b)
                    :to-be nil)
            (expect (eca--session-chat-default-model session)
                    :to-equal "default-model")
            (expect (eca--session-chat-default-variant session)
                    :to-equal "default-variant")
            (expect (eca--session-chat-default-trust session)
                    :to-be nil)
            (eca-chat--handle-open-response
             session source "A" '(:found? t))
            (expect (eca--session-opening-chat-id session) :to-be nil))
        (eca-selection-test--kill-buffers a b source))))

  (it "keeps catalog-bearing legacy updates session-wide"
    (let ((session (make-eca--session :opening-chat-id "A"))
          a b)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B"))
            (eca-config-updated
             session
             '(:chat (:models ["model-default"]
                      :selectModel "model-default")))
            (expect (buffer-local-value 'eca-chat--selected-model a)
                    :to-equal "model-default")
            (expect (buffer-local-value 'eca-chat--selected-model b)
                    :to-equal "model-default")
            (expect (eca--session-chat-default-model session)
                    :to-equal "model-default"))
        (eca-selection-test--kill-buffers a b))))

  (it "accepts both current and legacy found response fields"
    (expect (eca-chat--open-response-found-p '(:found t))
            :to-be-truthy)
    (expect (eca-chat--open-response-found-p '(:found? t))
            :to-be-truthy)
    (expect (eca-chat--open-response-found-p '(:found nil))
            :to-be nil)
    (expect (eca-chat--open-response-found-p '(:found? nil))
            :to-be nil)))

(describe "chat variant isolation"
  (it "scopes available variants without changing session defaults"
    (let ((session (make-eca--session :chat-variants '("default")))
          a b)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B"))
            (with-current-buffer a
              (setq-local eca-chat--available-variants '("old-a")))
            (with-current-buffer b
              (setq-local eca-chat--available-variants '("old-b")))
            (eca-config-updated
             session
             '(:chatId "A" :chat (:variants ["focused" "fast"])))
            (expect (buffer-local-value 'eca-chat--available-variants a)
                    :to-equal '("focused" "fast"))
            (expect (buffer-local-value 'eca-chat--available-variants b)
                    :to-equal '("old-b"))
            (expect (eca--session-chat-variants session)
                    :to-equal '("default")))
        (eca-selection-test--kill-buffers a b))))

  (it "applies unscoped variants as the default for all chats"
    (let ((session (make-eca--session :chat-variants '("old")))
          a b)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B"))
            (with-current-buffer a
              (setq-local eca-chat--available-variants '("old-a")))
            (with-current-buffer b
              (setq-local eca-chat--available-variants '("old-b")))
            (eca-config-updated
             session
             '(:chat (:variants ["new-low" "new-high"])))
            (expect (eca--session-chat-variants session)
                    :to-equal '("new-low" "new-high"))
            (expect (buffer-local-value 'eca-chat--available-variants a)
                    :to-equal '("new-low" "new-high"))
            (expect (buffer-local-value 'eca-chat--available-variants b)
                    :to-equal '("new-low" "new-high")))
        (eca-selection-test--kill-buffers a b))))

  (it "uses the last chat local variants from a source buffer"
    (let ((session (make-eca--session
                    :chat-variants '("session-only")))
          chat source seen-candidates)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt collection &rest _)
                (setq seen-candidates (all-completions "" collection))
                "zeta"))
      (unwind-protect
          (progn
            (setq chat (eca-selection-test--make-chat session "A")
                  source (generate-new-buffer " *eca-selection-source*"))
            (with-current-buffer chat
              (setq-local eca-chat--available-variants '("zeta" "alpha")))
            (setf (eca--session-last-chat-buffer session) chat)
            (with-current-buffer source
              (eca-chat-select-variant))
            (expect seen-candidates :to-equal '("-" "alpha" "zeta"))
            (expect (buffer-local-value 'eca-chat--selected-variant chat)
                    :to-equal "zeta"))
        (eca-selection-test--kill-buffers chat source))))

  (it "stores the no-variant UI choice as nil"
    (let ((session (make-eca--session
                    :chat-variants '("high")
                    :chat-default-variant "old"))
          chat)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'completing-read :and-return-value "-")
      (unwind-protect
          (progn
            (setq chat (eca-selection-test--make-chat session "A"))
            (with-current-buffer chat
              (setq-local eca-chat--available-variants '("high"))
              (setq-local eca-chat--selected-variant "high"))
            (setf (eca--session-last-chat-buffer session) chat)
            (with-current-buffer chat
              (eca-chat-select-variant))
            (expect (buffer-local-value 'eca-chat--selected-variant chat)
                    :to-be nil)
            (expect (eca--session-chat-default-variant session)
                    :to-be nil))
        (eca-selection-test--kill-buffers chat))))

  (it "omits a legacy no-variant sentinel from model notifications"
    (let ((session (make-eca--session :models '("new-model")))
          chat)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'completing-read :and-return-value "new-model")
      (spy-on 'eca-api-notify)
      (unwind-protect
          (progn
            (setq chat (eca-selection-test--make-chat session "A"))
            (with-current-buffer chat
              (setq-local eca-chat--selected-variant "-"))
            (setf (eca--session-last-chat-buffer session) chat)
            (with-current-buffer chat
              (eca-chat-select-model))
            (expect (eca--session-chat-default-model session)
                    :to-equal "new-model")
            (expect 'eca-api-notify :to-have-been-called-with
                    session
                    :method "chat/selectedModelChanged"
                    :params '(:model "new-model" :chatId "A")))
        (eca-selection-test--kill-buffers chat)))))

(describe "session-scoped selection defaults"
  (it "keeps user selections within their session for new chats"
    (let ((session-a
           (make-eca--session
            :models '("a-model-new")
            :chat-agents '("a-agent-new")
            :chat-variants '("a-variant-new")
            :chat-default-model "a-model-old"
            :chat-default-agent "a-agent-old"
            :chat-default-variant "a-variant-old"
            :chat-default-trust nil))
          (session-b
           (make-eca--session
            :chat-default-model "b-model"
            :chat-default-agent "b-agent"
            :chat-default-variant "b-variant"
            :chat-default-trust nil))
          chat-a new-a new-b)
      (spy-on 'eca-session :and-return-value session-a)
      (spy-on 'completing-read :and-call-fake
              (lambda (prompt &rest _)
                (pcase prompt
                  ("Select a model: " "a-model-new")
                  ("Select a variant: " "a-variant-new")
                  ("Select an agent: " "a-agent-new"))))
      (spy-on 'eca-api-notify)
      (spy-on 'eca-api-request-sync)
      (unwind-protect
          (progn
            (setq chat-a (eca-selection-test--make-chat session-a "A"))
            (with-current-buffer chat-a
              (setq-local eca-chat--selected-model "a-model-old")
              (setq-local eca-chat--selected-agent "a-agent-old")
              (setq-local eca-chat--selected-variant "a-variant-old")
              (setq-local eca-chat--available-variants
                          '("a-variant-new"))
              (setq-local eca-chat--selected-trust nil))
            (setf (eca--session-last-chat-buffer session-a) chat-a)
            (with-current-buffer chat-a
              (eca-chat-select-model)
              (eca-chat-select-variant)
              (eca-chat-select-agent)
              (eca-chat-toggle-trust))
            (expect (eca--session-chat-default-model session-a)
                    :to-equal "a-model-new")
            (expect (eca--session-chat-default-agent session-a)
                    :to-equal "a-agent-new")
            (expect (eca--session-chat-default-variant session-a)
                    :to-equal "a-variant-new")
            (expect (eca--session-chat-default-trust session-a)
                    :to-be-truthy)
            (setq new-a (generate-new-buffer " *eca-selection-new-a*")
                  new-b (generate-new-buffer " *eca-selection-new-b*"))
            (with-current-buffer new-a
              (eca-chat--initialize-selection-state session-a))
            (with-current-buffer new-b
              (eca-chat--initialize-selection-state session-b))
            (expect (buffer-local-value 'eca-chat--selected-model new-a)
                    :to-equal "a-model-new")
            (expect (buffer-local-value 'eca-chat--selected-agent new-a)
                    :to-equal "a-agent-new")
            (expect (buffer-local-value 'eca-chat--selected-variant new-a)
                    :to-equal "a-variant-new")
            (expect (buffer-local-value 'eca-chat--selected-trust new-a)
                    :to-be-truthy)
            (expect (buffer-local-value 'eca-chat--selected-model new-b)
                    :to-equal "b-model")
            (expect (buffer-local-value 'eca-chat--selected-agent new-b)
                    :to-equal "b-agent")
            (expect (buffer-local-value 'eca-chat--selected-variant new-b)
                    :to-equal "b-variant")
            (expect (buffer-local-value 'eca-chat--selected-trust new-b)
                    :to-be nil))
        (eca-selection-test--kill-buffers chat-a new-a new-b))))

  (it "preserves explicit local clears over session defaults"
    (let ((session
           (make-eca--session
            :chat-default-model "model"
            :chat-default-agent "agent"
            :chat-default-variant "variant"
            :chat-default-trust t)))
      (let ((eca--chat-init-session session))
        (with-temp-buffer
          (expect (eca-chat--model) :to-equal "model")
          (expect (eca-chat--agent) :to-equal "agent")
          (expect (eca-chat--variant) :to-equal "variant")
          (expect (eca-chat--trust) :to-be-truthy)
          (setq-local eca-chat--selected-variant nil)
          (setq-local eca-chat--selected-trust nil)
          (expect (eca-chat--variant) :to-be nil)
          (expect (eca-chat--trust) :to-be nil)))))

  (it "seeds a created session from the trust user option"
    (let ((eca-chat-trust-enable t)
          (eca--sessions nil)
          (eca--session-ids 0))
      (let ((session (eca-create-session '("/tmp/project"))))
        (expect (eca--session-chat-default-trust session)
                :to-be-truthy)))))

(describe "eca-chat--get-active-buffer"
  (it "prefers the current registered chat over last-chat-buffer"
    (let ((session (make-eca--session)) a b)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B"))
            (setf (eca--session-last-chat-buffer session) b)
            (with-current-buffer a
              (expect (eca-chat--get-active-buffer session) :to-be a)))
        (eca-selection-test--kill-buffers a b))))

  (it "uses last-chat-buffer outside a registered chat"
    (let ((session (make-eca--session)) chat source)
      (unwind-protect
          (progn
            (setq chat (eca-selection-test--make-chat session "A")
                  source (generate-new-buffer " *eca-selection-source*"))
            (setf (eca--session-last-chat-buffer session) chat)
            (with-current-buffer source
              (expect (eca-chat--get-active-buffer session) :to-be chat)))
        (eca-selection-test--kill-buffers chat source)))))

(describe "chat agent selection routing"
  (it "targets last-chat-buffer when invoked from a source buffer"
    (let ((session (make-eca--session :chat-agents '("old" "new")))
          chat source)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'completing-read :and-return-value "new")
      (spy-on 'eca-api-notify)
      (unwind-protect
          (progn
            (setq chat (eca-selection-test--make-chat session "A")
                  source (generate-new-buffer " *eca-selection-source*"))
            (with-current-buffer chat
              (setq-local eca-chat--selected-agent "old"))
            (setf (eca--session-last-chat-buffer session) chat)
            (with-current-buffer source
              (eca-chat-select-agent))
            (expect (buffer-local-value 'eca-chat--selected-agent chat)
                    :to-equal "new")
            (expect (buffer-local-value 'eca-chat--selected-agent source)
                    :to-be nil)
            (expect (eca--session-chat-default-agent session)
                    :to-equal "new")
            (expect 'eca-api-notify :to-have-been-called-with
                    session
                    :method "chat/selectedAgentChanged"
                    :params '(:agent "new" :chatId "A")))
        (eca-selection-test--kill-buffers chat source))))

  (it "starts at the first agent when the selected agent is stale"
    (let ((session (make-eca--session :chat-agents '("one" "two")))
          chat)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-chat--set-agent)
      (unwind-protect
          (progn
            (setq chat (eca-selection-test--make-chat session "A"))
            (with-current-buffer chat
              (setq-local eca-chat--selected-agent "removed"))
            (setf (eca--session-last-chat-buffer session) chat)
            (with-current-buffer chat
              (eca-chat-cycle-agent))
            (expect 'eca-chat--set-agent :to-have-been-called-with
                    session "one" chat))
        (eca-selection-test--kill-buffers chat))))

  (it "reports an empty agent list"
    (let ((session (make-eca--session :chat-agents nil))
          chat)
      (spy-on 'eca-session :and-return-value session)
      (unwind-protect
          (progn
            (setq chat (eca-selection-test--make-chat session "A"))
            (setf (eca--session-last-chat-buffer session) chat)
            (with-current-buffer chat
              (expect (eca-chat-cycle-agent) :to-throw 'user-error)))
        (eca-selection-test--kill-buffers chat)))))

(describe "eca-chat-delete active chat routing"
  (it "deletes the current registered chat instead of a stale last chat"
    (let ((session (make-eca--session)) a b)
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-api-request-sync)
      (spy-on 'eca-chat--force-tab-line-update)
      (unwind-protect
          (progn
            (setq a (eca-selection-test--make-chat session "A")
                  b (eca-selection-test--make-chat session "B"))
            (setf (eca--session-last-chat-buffer session) b)
            (with-current-buffer a
              (eca-chat-delete))
            (expect (buffer-live-p a) :to-be nil)
            (expect (buffer-live-p b) :to-be-truthy)
            (expect (eca-get (eca--session-chats session) "A") :to-be nil)
            (expect 'eca-api-request-sync :to-have-been-called-with
                    session
                    :method "chat/delete"
                    :params '(:chatId "A")))
        (eca-selection-test--kill-buffers a b)))))

(provide 'eca-chat-selection-test)
;;; eca-chat-selection-test.el ends here

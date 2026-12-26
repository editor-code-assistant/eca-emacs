;;; eca-chat-line-cache-test.el --- Chat header and mode line cache tests -*- lexical-binding: t; -*-

(require 'buttercup)
(require 'eca-chat)
(require 'eca-chat-test-helpers
         (expand-file-name "eca-chat-test-helpers" (file-name-directory load-file-name)))

(defun eca-chat-line-cache-test--same-line-p (a b)
  "Return non-nil when the strings A and B have the same text and properties.
Unlike `equal-including-properties' before Emacs 29, compare the
property values with `equal': each build makes new keymaps and faces."
  (and (equal a b)
       (equal (object-intervals a) (object-intervals b))))

(describe "eca-chat header line cache"
  :var (buf session)
  (before-each
    (setq buf (eca-chat-test--make-live-render-buffer "")
          session (make-eca--session :chat-default-model "openai/gpt-5")))
  (after-each (kill-buffer buf))

  (it "returns the same object while nothing it shows changes"
    (with-current-buffer buf
      (spy-on 'eca-chat--header-line-build :and-call-through)
      (let ((header (eca-chat--header-line-string session)))
        (expect (eca-chat--header-line-string session) :to-be header)
        (expect (eca-chat--header-line-string session) :to-be header)
        (expect (spy-calls-count 'eca-chat--header-line-build) :to-equal 1))))

  (it "is the line it would build"
    (with-current-buffer buf
      (let ((header (eca-chat--header-line-string session)))
        (expect (eca-chat-line-cache-test--same-line-p
                 (apply #'concat header)
                 (apply #'concat (eca-chat--header-line-build session)))
                :to-be-truthy))))

  (it "is built again when the model, agent, variant or MCPs change"
    (with-current-buffer buf
      (spy-on 'eca-chat--header-line-build :and-call-through)
      (let ((header (eca-chat--header-line-string session)))
        (setq-local eca-chat--selected-model "anthropic/claude")
        (let ((new (eca-chat--header-line-string session)))
          (expect new :not :to-be header)
          (expect (substring-no-properties (apply #'concat new))
                  :to-match "model:anthropic/claude"))
        (setq-local eca-chat--selected-agent "plan")
        (eca-chat--header-line-string session)
        (setq-local eca-chat--selected-variant "high")
        (eca-chat--header-line-string session)
        (setf (eca--session-tool-servers session)
              (eca-assoc nil "github" (list :name "github" :status "running")))
        (eca-chat--header-line-string session)
        (expect (spy-calls-count 'eca-chat--header-line-build) :to-equal 5))))

  (it "is built again when the window width or the font changes"
    (with-current-buffer buf
      (let ((width 800)
            (char-width 8))
        (spy-on 'window-body-width :and-call-fake (lambda (&rest _) width))
        (spy-on 'frame-char-width :and-call-fake (lambda (&rest _) char-width))
        (spy-on 'eca-chat--header-line-build :and-call-through)
        (eca-chat--header-line-string session)
        (setq width 400)
        (eca-chat--header-line-string session)
        (setq char-width 10)
        (eca-chat--header-line-string session)
        (eca-chat--header-line-string session)
        (expect (spy-calls-count 'eca-chat--header-line-build) :to-equal 3))))

  (it "is built again when the timeline gets entries"
    (with-current-buffer buf
      (spy-on 'eca-chat--header-line-build :and-call-through)
      (eca-chat--header-line-string session)
      (eca-chat-test--render-user-message buf "question" "u1")
      (eca-chat--header-line-string session)
      (expect (spy-calls-count 'eca-chat--header-line-build) :to-equal 2)))

  (it "keeps a line per window"
    (with-current-buffer buf
      (spy-on 'eca-chat--header-line-build :and-call-through)
      (let ((other (split-window)))
        (unwind-protect
            (let ((a (eca-chat--header-line-string session))
                  (b (with-selected-window other
                       (eca-chat--header-line-string session))))
              (expect (eca-chat--header-line-string session) :to-be a)
              (expect (with-selected-window other
                        (eca-chat--header-line-string session))
                      :to-be b)
              (expect (spy-calls-count 'eca-chat--header-line-build) :to-equal 2))
          (delete-window other))))))

(describe "eca-chat mode line cache"
  :var (buf session)
  (before-each
    (setq buf (eca-chat-test--make-live-render-buffer "")
          session (make-eca--session :workspace-folders (list "/srv/project")))
    (spy-on 'eca-chat--mode-line-build :and-call-through))
  (after-each (kill-buffer buf))

  (it "returns the same object while nothing it shows changes"
    (with-current-buffer buf
      (setq-local eca-chat--session-tokens 1000)
      (let ((line (eca-chat--mode-line-string session)))
        (dotimes (_ 10)
          (expect (eca-chat--mode-line-string session) :to-be line))
        (expect (spy-calls-count 'eca-chat--mode-line-build) :to-equal 1))))

  (it "is the line it would build"
    (with-current-buffer buf
      (setq-local eca-chat--session-tokens 1000)
      (setq-local eca-chat--session-limit-context 200000)
      (expect (eca-chat-line-cache-test--same-line-p
               (eca-chat--mode-line-string session)
               (eca-chat--mode-line-build session))
              :to-be-truthy)))

  (it "is built again when what it shows changes"
    (with-current-buffer buf
      (let ((builds 1))
        (eca-chat--mode-line-string session)
        (dolist (change (list (lambda () (setq-local eca-chat--session-tokens 2000))
                              (lambda () (setq-local eca-chat--session-cost "0.12"))
                              (lambda () (setq-local eca-chat--message-output-tps 50))
                              (lambda () (setq-local eca-chat--title "A title"))
                              (lambda () (setq-local eca-chat--selected-trust t))
                              (lambda () (setq-local eca-chat--closed t))
                              (lambda ()
                                (setf (eca--session-workspace-folders session)
                                      (list "/srv/project" "/srv/other")))
                              (lambda ()
                                (setf (eca--session-jobs session)
                                      (list (list :status "running"))))
                              (lambda () (setq-local eca-chat--pending-approvals-cache t))))
          (funcall change)
          (eca-chat--mode-line-string session)
          (eca-chat--mode-line-string session)
          (cl-incf builds)
          (expect (spy-calls-count 'eca-chat--mode-line-build) :to-equal builds)))))

  (it "shows a new usage at once"
    (with-current-buffer buf
      (setq-local eca-chat--session-tokens 1000)
      (eca-chat--mode-line-string session)
      (setq-local eca-chat--session-tokens 45200)
      (expect (substring-no-properties (eca-chat--mode-line-string session))
              :to-match "45.2K")))

  (it "is built again when the window width changes"
    (with-current-buffer buf
      (let ((width 600))
        (spy-on 'eca-chat--mode-line-available-width
                :and-call-fake (lambda () width))
        (eca-chat--mode-line-string session)
        (setq width 300)
        (eca-chat--mode-line-string session)
        (eca-chat--mode-line-string session)
        (expect (spy-calls-count 'eca-chat--mode-line-build) :to-equal 2))))

  (it "updates the time of a running turn at most once a second"
    (with-current-buffer buf
      ;; Half a second before the next whole second of the turn.
      (setq-local eca-chat--prompt-start-time (time-subtract nil 10.5))
      (let ((line (eca-chat--mode-line-string session)))
        (expect (substring-no-properties line) :to-match "10s…")
        (dotimes (_ 100)
          (eca-chat--mode-line-string session))
        (expect (spy-calls-count 'eca-chat--mode-line-build) :to-equal 1)
        ;; A second later.
        (setq-local eca-chat--prompt-start-time
                    (time-subtract eca-chat--prompt-start-time 1))
        (expect (substring-no-properties (eca-chat--mode-line-string session))
                :to-match "11s…")
        (expect (spy-calls-count 'eca-chat--mode-line-build) :to-equal 2))))

  (it "updates the ages of the quota at most once a second"
    (with-current-buffer buf
      (let ((now 1000.25))
        (spy-on 'float-time :and-call-fake (lambda (&rest _) now))
        (setq-local eca-chat--quota (list :updatedAt 900 :windows []))
        (eca-chat--mode-line-string session)
        (setq now 1000.75)
        (eca-chat--mode-line-string session)
        (expect (spy-calls-count 'eca-chat--mode-line-build) :to-equal 1)
        (setq now 1001.25)
        (eca-chat--mode-line-string session)
        (expect (spy-calls-count 'eca-chat--mode-line-build) :to-equal 2)))))

;;; eca-chat-line-cache-test.el ends here

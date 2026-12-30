;;; eca-chat-line-cache-test.el --- Chat header and mode line cache tests -*- lexical-binding: t; -*-

(require 'buttercup)
(require 'eca-chat)
(require 'eca-chat-test-helpers
         (and load-file-name
              (expand-file-name "eca-chat-test-helpers" (file-name-directory load-file-name))))

(defun eca-chat-line-cache-test--expect-line (actual expected)
  "Compare ACTUAL and EXPECTED text and properties (Emacs 28-safe)."
  (expect actual :to-equal expected)
  ;; Before Emacs 29 `equal-including-properties' compares property values with `eq'.
  (expect (object-intervals actual) :to-equal (object-intervals expected)))

(describe "eca-chat line cache"
  :var (buf session)
  (before-each
    (setq buf (eca-chat-test--make-live-render-buffer "")
          session (make-eca--session :chat-default-model "openai/gpt-5"
                                     :workspace-folders (list "/srv/project")))
    (spy-on 'eca-chat--header-line-build :and-call-through)
    (spy-on 'eca-chat--mode-line-build :and-call-through))
  (after-each (kill-buffer buf))

  (it "hits the cache, matches a fresh build, and ignores equal list rebuilds"
    (with-current-buffer buf
      (setq-local eca-chat--session-tokens 1000 eca-chat--session-limit-context 200000)
      (let ((header (eca-chat--header-line-string session))
            (mode (eca-chat--mode-line-string session)))
        (setf (eca--session-workspace-folders session) (list "/srv/project"))
        (expect (eca-chat--header-line-string session) :to-be header)
        (expect (eca-chat--mode-line-string session) :to-be mode)
        (expect (spy-calls-count 'eca-chat--header-line-build) :to-equal 1)
        (expect (spy-calls-count 'eca-chat--mode-line-build) :to-equal 1)
        (eca-chat-line-cache-test--expect-line
         (apply #'concat header) (apply #'concat (eca-chat--header-line-build session)))
        (eca-chat-line-cache-test--expect-line mode (eca-chat--mode-line-build session)))))

  (it "invalidates header and mode lines on state, display and list changes"
    (with-current-buffer buf
      (let ((width 800) (char-width 8) (remaps (list (list 'header-line :height 1.0)))
            (folders (list "/srv/project"))
            (quota (list :updatedAt 900 :windows (vector (list :percent 10)))))
        (setq-local face-remapping-alist remaps eca-chat--quota quota)
        (setf (eca--session-workspace-folders session) folders)
        (spy-on 'window-body-width :and-call-fake (lambda (&rest _) width))
        (spy-on 'frame-char-width :and-call-fake (lambda (&rest _) char-width))
        (spy-on 'eca-chat--mode-line-available-width :and-call-fake (lambda () width))
        (spy-on 'float-time :and-return-value 1000.0)
        (cl-flet ((verify (line-fn build-spy steps)
                    (let ((n 1))
                      (funcall line-fn session)
                      (dolist (step steps)
                        (if (functionp step) (funcall step)
                          (set (make-local-variable (car step)) (cdr step)))
                        (let ((new (funcall line-fn session)))
                          (expect (funcall line-fn session) :to-be new)
                          (expect (spy-calls-count build-spy) :to-equal (cl-incf n)))))))
          (verify #'eca-chat--header-line-string 'eca-chat--header-line-build
                  (list '(eca-chat--selected-model . "anthropic/claude")
                        '(eca-chat--selected-agent . "plan") '(eca-chat--selected-variant . "high")
                        (lambda () (setf (eca--session-tool-servers session)
                                         (eca-assoc nil "gh" '(:name "gh" :status "running"))))
                        (lambda () (eca-chat-test--render-flag buf "mark" "f1"))
                        (lambda () (eca-chat--delete-flag "f1"))
                        (lambda () (setq width 400)) (lambda () (setq char-width 10))
                        (lambda () (setcdr (car remaps) '(:height 1.5)))))
          (verify #'eca-chat--mode-line-string 'eca-chat--mode-line-build
                  (list '(eca-chat--session-tokens . 45200) '(eca-chat--session-cost . "0.12")
                        '(eca-chat--message-output-tps . 50) '(eca-chat--title . "A title")
                        '(eca-chat--selected-trust . t) '(eca-chat--pending-approvals-cache . t)
                        '(eca-chat--closed . t) (lambda () (setq width 300))
                        (lambda () (setcar folders "/srv/renamed"))
                        (lambda () (setf (eca--session-jobs session) '((:status "running"))))
                        (lambda () (plist-put (aref (plist-get quota :windows) 0) :percent 80))))))))

  (it "caches header and mode lines independently per window"
    (with-current-buffer buf
      (save-window-excursion
        (set-window-buffer (selected-window) buf)
        (let ((other (split-window)))
          (dolist (pair '((eca-chat--header-line-string . eca-chat--header-line-build)
                          (eca-chat--mode-line-string . eca-chat--mode-line-build)))
            (let* ((fn (car pair)) (a (funcall fn session))
                   (b (with-selected-window other (funcall fn session))))
              (expect b :not :to-be a)
              (expect (funcall fn session) :to-be a)
              (expect (with-selected-window other (funcall fn session)) :to-be b)
              (expect (spy-calls-count (cdr pair)) :to-equal 2)))))))

  (it "ticks running turn duration and quota age at 1-second boundaries"
    (with-current-buffer buf
      (let ((now 1000.75) (real-float-time (symbol-function 'float-time)))
        (spy-on 'float-time :and-call-fake
                (lambda (&optional time) (if time (funcall real-float-time time) now)))
        (spy-on 'current-time :and-call-fake (lambda () now))
        (setq-local eca-chat--prompt-start-time 990.5)
        (let ((line (eca-chat--mode-line-string session)))
          (expect (substring-no-properties line) :to-match "10s…")
          (setq now 1001.25) (expect (eca-chat--mode-line-string session) :to-be line)
          (setq now 1001.5)
          (expect (substring-no-properties (eca-chat--mode-line-string session)) :to-match "11s…"))
        (setq-local eca-chat--prompt-start-time nil eca-chat--quota (list :updatedAt 900 :windows []))
        (let ((qline (eca-chat--mode-line-string session)))
          (setq now 1001.9) (expect (eca-chat--mode-line-string session) :to-be qline)
          (setq now 1002.1) (expect (eca-chat--mode-line-string session) :not :to-be qline))
        (expect (spy-calls-count 'eca-chat--mode-line-build) :to-equal 4)))))

;;; eca-chat-line-cache-test.el ends here

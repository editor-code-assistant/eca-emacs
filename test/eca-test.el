;;; eca-test.el --- Tests for eca -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'buttercup)
(require 'eca)

(describe "eca--handle-message"
  (it "answers an error response when a request handler signals"
    (let ((session (make-eca--session))
          (request (list :id 7 :method "editor/getReferences" :params '())))
      (spy-on 'eca-warn)
      (spy-on 'eca--log-error)
      (spy-on 'eca-editor-get-references
              :and-call-fake (lambda (&rest _) (error "Boom")))
      (spy-on 'eca-api-send-request-response)
      (eca--handle-message session request)
      (expect 'eca-api-send-request-response
              :to-have-been-called-with
              session request (list :status "error" :message "Boom"))
      (expect 'eca-warn :to-have-been-called)))

  (it "does not respond for async request handlers"
    (let ((session (make-eca--session))
          (request (list :id 8 :method "editor/getReferences" :params '())))
      (spy-on 'eca-editor-get-references :and-return-value :async)
      (spy-on 'eca-api-send-request-response)
      (eca--handle-message session request)
      (expect 'eca-api-send-request-response :not :to-have-been-called))))

(describe "eca-stop-session"
  (before-each
    (spy-on 'eca-info)
    (spy-on 'eca-warn)
    (spy-on 'eca-api-notify)
    (spy-on 'eca-process-stop)
    (spy-on 'eca-chat-exit)
    (spy-on 'eca-settings-exit)
    (spy-on 'eca--emacs-errors-exit)
    (spy-on 'eca-delete-session))

  (it "stops the server and cleans up the session"
    (let ((session (make-eca--session)))
      (spy-on 'eca-process-running-p :and-return-value t)
      (spy-on 'eca-api-request-sync)
      (eca-stop-session session)
      (expect 'eca-api-notify
              :to-have-been-called-with session :method "exit")
      (expect 'eca-process-stop :to-have-been-called-with session)
      (expect 'eca-chat-exit :to-have-been-called-with session)
      (expect 'eca-delete-session :to-have-been-called-with session)
      (expect 'eca-warn :not :to-have-been-called)))

  (it "kills a server answering the shutdown request with an error (#355)"
    (let ((session (make-eca--session)))
      (spy-on 'eca-process-running-p :and-return-value t)
      (spy-on 'eca-api-request-sync :and-call-fake
              (lambda (&rest _)
                (error "%s" '(:code -32603 :message "Internal error"))))
      (eca-stop-session session)
      (expect 'eca-warn :to-have-been-called)
      (expect 'eca-process-stop :to-have-been-called-with session)
      (expect 'eca-chat-exit :to-have-been-called-with session)
      (expect 'eca-delete-session :to-have-been-called-with session)))

  (it "cleans up a server that exited while shutting down"
    (let ((session (make-eca--session))
          (running t))
      (spy-on 'eca-process-running-p :and-call-fake (lambda (_) running))
      (spy-on 'eca-api-request-sync :and-call-fake
              (lambda (&rest _) (setq running nil)))
      (eca-stop-session session)
      (expect 'eca-api-notify :not :to-have-been-called)
      (expect 'eca-process-stop :to-have-been-called-with session)
      (expect 'eca-delete-session :to-have-been-called-with session))))

(provide 'eca-test)
;;; eca-test.el ends here

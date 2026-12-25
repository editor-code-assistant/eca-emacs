;;; eca-config-test.el --- Tests for eca-config -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(require 'buttercup)
(require 'f)
(require 'eca-util)
(require 'eca-config)

(defvar eca-local-to-remote-prefix-map)

(defun eca-config-test--env (&rest vars)
  "Return `process-environment' with VARS prepended.
A VAR of the form \"NAME=VALUE\" sets NAME, a bare \"NAME\" unsets it."
  (append vars process-environment))

(describe "eca-config--global-path"
  (describe "with the path reported by the server"
    (it "uses it over the local resolution"
      (let ((session (make-eca--session
                      :global-config-path "/srv/home/.config/eca/config.json"
                      :workspace-folders '("/srv/project")))
            (eca-local-to-remote-prefix-map nil)
            (process-environment (eca-config-test--env "XDG_CONFIG_HOME=/tmp/xdg")))
        (expect (eca-config--global-path session)
                :to-equal "/srv/home/.config/eca/config.json")))

    (it "applies the explicit prefix map"
      (let ((session (make-eca--session
                      :global-config-path "/root/.config/eca/config.json"
                      :workspace-folders '("/Users/me/dev/project")))
            (eca-local-to-remote-prefix-map
             '(("/Users/me/eca-home" . "/root/.config/eca"))))
        (expect (eca-config--global-path session)
                :to-equal (expand-file-name "/Users/me/eca-home/config.json"))))

    (it "reuses the TRAMP prefix of remote workspace folders"
      (let ((session (make-eca--session
                      :global-config-path "/home/me/.config/eca/config.json"
                      :workspace-folders '("/docker:container:/workspace/project")))
            (eca-local-to-remote-prefix-map nil))
        (expect (eca-config--global-path session)
                :to-equal "/docker:container:/home/me/.config/eca/config.json")))

    (it "does not prefix a path already translated from a TRAMP folder"
      (let ((session (make-eca--session
                      :global-config-path "/workspace/project/eca/config.json"
                      :workspace-folders '("/docker:container:/workspace/project")))
            (eca-local-to-remote-prefix-map nil))
        (expect (eca-config--global-path session)
                :to-equal "/docker:container:/workspace/project/eca/config.json")))

    (it "does not query the remote host"
      (spy-on 'process-file)
      (let ((session (make-eca--session
                      :global-config-path "/home/me/.config/eca/config.json"
                      :workspace-folders '("/ssh:vm:/home/me/project")))
            (eca-local-to-remote-prefix-map nil))
        (expect (eca-config--global-path session)
                :to-equal "/ssh:vm:/home/me/.config/eca/config.json")
        (expect 'process-file :not :to-have-been-called))))

  (describe "without a path from the server"
    (it "falls back to XDG_CONFIG_HOME when set"
      (let ((process-environment (eca-config-test--env "XDG_CONFIG_HOME=/tmp/xdg")))
        (expect (eca-config--global-path (make-eca--session))
                :to-equal (f-join "/tmp/xdg" "eca" "config.json"))))

    (it "falls back to ~/.config/eca/config.json"
      (let ((system-type 'gnu/linux)
            (process-environment (eca-config-test--env "XDG_CONFIG_HOME"
                                                       "USERPROFILE=/Users/other")))
        (expect (eca-config--global-path)
                :to-equal (f-join (f-expand "~") ".config" "eca" "config.json"))))

    (it "uses USERPROFILE on Windows like the server's user.home"
      (let ((system-type 'windows-nt)
            (process-environment (eca-config-test--env "XDG_CONFIG_HOME"
                                                       "USERPROFILE=/Users/me")))
        (expect (eca-config--global-path)
                :to-equal (f-join "/Users/me" ".config" "eca" "config.json"))))

    (it "does not query any host for local sessions"
      (spy-on 'process-file)
      (let ((process-environment (eca-config-test--env "XDG_CONFIG_HOME=/tmp/xdg")))
        (expect (eca-config--global-path
                 (make-eca--session :workspace-folders '("/home/me/project")))
                :to-equal (f-join "/tmp/xdg" "eca" "config.json")))
      (expect 'process-file :not :to-have-been-called))

    (describe "on a remote host"
      :var (session)
      (before-each
        (setq session (make-eca--session
                       :workspace-folders '("/ssh:vm:/home/me/project"))))

      (it "uses its XDG_CONFIG_HOME, not the local one"
        (let ((lookup-directory nil)
              (process-environment (eca-config-test--env "XDG_CONFIG_HOME=/tmp/xdg")))
          (spy-on 'process-file :and-call-fake
                  (lambda (&rest _)
                    (setq lookup-directory default-directory)
                    (insert "/home/me/.xdg\n")
                    0))
          (expect (eca-config--global-path session)
                  :to-equal "/ssh:vm:/home/me/.xdg/eca/config.json")
          (expect 'process-file :to-have-been-called-with
                  "printenv" nil '(t nil) nil "XDG_CONFIG_HOME")
          (expect lookup-directory :to-equal "/ssh:vm:/home/me/project/")))

      (it "falls back to ~/.config of the remote user"
        (spy-on 'process-file :and-return-value 1)
        (let ((process-environment (eca-config-test--env "XDG_CONFIG_HOME=/tmp/xdg")))
          (expect (eca-config--global-path session)
                  :to-equal "/ssh:vm:~/.config/eca/config.json")))

      (it "treats an empty XDG_CONFIG_HOME as unset"
        (spy-on 'process-file :and-call-fake
                (lambda (&rest _) (insert "\n") 0))
        (expect (eca-config--global-path session)
                :to-equal "/ssh:vm:~/.config/eca/config.json"))

      (it "falls back to ~/.config of the remote user when the lookup fails"
        (spy-on 'process-file :and-throw-error 'file-error)
        (expect (eca-config--global-path session)
                :to-equal "/ssh:vm:~/.config/eca/config.json")))))

(defun eca-config-test--call-with-buffer (fn)
  "Call FN with a config buffer visiting a file in a missing directory.
FN gets the buffer, its session and the path of the file."
  (let* ((dir (make-temp-file "eca-config-test" t))
         (path (expand-file-name "eca/config.json" dir))
         (session (make-eca--session :id 1 :workspace-folders (list dir)))
         (buffer (eca-config--create-buffer "global-config" session path)))
    (unwind-protect
        (funcall fn buffer session path)
      (with-current-buffer buffer
        (set-buffer-modified-p nil))
      (kill-buffer buffer)
      (delete-directory dir t))))

(defun eca-config-test--edit-and-save (buffer)
  "Modify BUFFER and save it."
  (with-current-buffer buffer
    (goto-char (point-max))
    (insert " ")
    (let ((inhibit-message t))
      (save-buffer))))

(describe "eca-config--create-buffer"
  (before-each
    ;; Answer like a user would, so a prompt fails the expectation
    ;; below instead of aborting the save.
    (spy-on 'y-or-n-p :and-return-value t))

  (it "creates the missing config directory on save without asking"
    (eca-config-test--call-with-buffer
     (lambda (buffer _session path)
       (eca-config-test--edit-and-save buffer)
       (expect (file-exists-p path) :to-be-truthy)
       (expect 'y-or-n-p :not :to-have-been-called))))

  (it "keeps creating it once a refresh re-enabled the major mode"
    (eca-config-test--call-with-buffer
     (lambda (buffer session path)
       (eca-config-test--edit-and-save buffer)
       (eca-config--refresh session buffer)
       (delete-directory (file-name-directory path) t)
       (eca-config-test--edit-and-save buffer)
       (expect (file-exists-p path) :to-be-truthy)
       (expect 'y-or-n-p :not :to-have-been-called))))

  (it "keeps the keys switching tabs once a refresh re-enabled the major mode"
    (eca-config-test--call-with-buffer
     (lambda (buffer session _path)
       (with-current-buffer buffer
         (expect (memq eca-settings-tabs-map (current-active-maps))
                 :to-be-truthy))
       (eca-config-test--edit-and-save buffer)
       (eca-config--refresh session buffer)
       (with-current-buffer buffer
         (expect (memq eca-settings-tabs-map (current-active-maps))
                 :to-be-truthy))))))

(describe "Settings with Global Config"
  (it "keeps an edited config for the next visit, even without the tab line"
    (let ((eca-settings-tab-line nil)
          (eca-settings-display-params '((display-buffer-same-window))))
      (eca-config-test--call-with-buffer
       (lambda (buffer session path)
         (spy-on 'eca-session :and-return-value session)
         (save-window-excursion
           (eca-settings "global-config")
           (expect (key-binding (kbd "q")) :to-be #'self-insert-command)
           (insert "draft")
           (execute-kbd-macro (kbd "C-c C-,"))
           (expect (get-buffer-window buffer) :to-be nil)
           (expect (file-exists-p path) :to-be nil)
           (eca-settings "global-config")
           (expect (current-buffer) :to-be buffer)
           (expect (buffer-string) :to-match "draft")
           (expect (buffer-modified-p) :to-be-truthy))))))

  (it "protects a draft even when quitting normally kills the buffer"
    (eca-config-test--call-with-buffer
     (lambda (buffer session path)
       (spy-on 'eca-session :and-return-value session)
       (save-window-excursion
         (eca-settings "global-config")
         (insert "draft")
         (cl-progv '(quit-window-kill-buffer) '(t) (eca-settings-close))
         (expect (current-buffer) :to-be (window-buffer))
         (expect (buffer-live-p buffer) :to-be-truthy)
         (eca-settings-exit session)
         (expect (buffer-modified-p buffer) :to-be-truthy)
         (expect (file-exists-p path) :to-be nil)))))

  (it "keeps a draft when closing an inactive panel with a local kill option"
    (eca-config-test--call-with-buffer
     (lambda (buffer session _path)
       (spy-on 'eca-session :and-return-value session)
       (save-window-excursion
         (let ((editor (selected-window)))
           (eca-settings "global-config")
           (insert "draft")
           (setq-local quit-window-kill-buffer t)
           (let ((panel (selected-window)))
             (select-window editor)
             (eca-settings-close `(mouse-1 (,panel tab-line (0 . 0) 0)))
             (expect (buffer-live-p buffer) :to-be-truthy)
             (expect (buffer-modified-p buffer) :to-be-truthy)
             (expect (get-buffer-window buffer) :to-be nil)))))))

  (it "recovers only a detached draft when the same workspace restarts"
    (eca-config-test--call-with-buffer
     (lambda (buffer session path)
       (let ((replacement (make-eca--session
                           :id 2 :global-config-path path
                           :workspace-folders (eca--session-workspace-folders session))))
         (unwind-protect
             (progn
               (with-current-buffer buffer (insert "draft"))
               (expect (eca-settings--get-or-create-tab-buffer "global-config" replacement)
                       :not :to-be buffer)
               (eca-settings-exit replacement)
               ;; Explicit shutdown and the process sentinel can both run cleanup.
               (eca-settings-exit session)
               (eca-settings-exit session)
               (let ((other (make-eca--session :id 3 :global-config-path path
                                               :workspace-folders '("/other"))))
                 (unwind-protect
                     (expect (eca-settings--get-or-create-tab-buffer "global-config" other)
                             :not :to-be buffer)
                   (eca-settings-exit other)))
               (expect (eca-settings--get-or-create-tab-buffer "global-config" replacement)
                       :to-be buffer)
               (with-current-buffer buffer
                 (expect (buffer-string) :to-match "draft")
                 (expect (buffer-modified-p) :to-be-truthy)
                 (expect eca-settings--owner :to-be replacement)
                 (expect eca--session-id-cache :to-equal 2)))
           (eca-settings-exit replacement))))))

  (it "does not install panel keys in unrelated JSON buffers"
    (eca-config-test--call-with-buffer
     (lambda (buffer _session _path)
       (with-temp-buffer
         (funcall (buffer-local-value 'major-mode buffer))
         (expect (key-binding (kbd "C-c .")) :not :to-be #'eca-transient-menu)
         (expect (key-binding (kbd "C-c C-,")) :not :to-be #'eca-settings-close))))))

(provide 'eca-config-test)
;;; eca-config-test.el ends here

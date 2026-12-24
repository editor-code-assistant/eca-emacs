;;; eca-settings-test.el --- Tests for eca-settings -*- lexical-binding: t; -*-
;;; Commentary:
;; Tests for switching between the tabs of the settings panel.
;;; Code:

(require 'buttercup)
(require 'eca-settings)

(defun eca-settings-test--call-with-tabs (tabs fn)
  "Call FN with the buffers of settings TABS, in tab order.
TABS are (KEY . MAJOR-MODE) pairs, the only tabs registered while FN
runs.  Like the real tabs, each buffer enables its major mode, then
its tab-line.  The buffers are killed afterwards, and the selected
window shows back its previous buffer."
  (let ((eca-settings--tabs
         (mapcar (lambda (tab) (list :key (car tab) :label (car tab)))
                 tabs))
        (session (make-eca--session :id 1
                                    :workspace-folders '("/tmp/project")))
        (prev (window-buffer (selected-window)))
        (buffers '()))
    (spy-on 'eca-session :and-return-value session)
    (unwind-protect
        (progn
          (dolist (tab tabs)
            (with-current-buffer (eca-settings--create-buffer (car tab)
                                                              session)
              (setq buffers (append buffers (list (current-buffer))))
              (funcall (cdr tab))
              (eca-settings--setup-tab-line (car tab) session)))
          (funcall fn buffers))
      (when (buffer-live-p prev)
        (set-window-buffer (selected-window) prev))
      (mapc #'kill-buffer buffers))))

(defun eca-settings-test--press (keys buffers)
  "Press KEYS, then return the index in BUFFERS of the buffer shown."
  (execute-kbd-macro (kbd keys))
  (-elem-index (window-buffer (selected-window)) buffers))

(describe "eca-settings-open-menu"
  (it "opens Jobs for the clicked chat, not the selected one"
    (require 'eca-jobs)
    (let* ((a (make-eca--session :id 1))
           (b (make-eca--session :id 2))
           (eca--sessions `((1 . ,a) (2 . ,b)))
           (eca-settings-display-params '((display-buffer-same-window)))
           (chat-a (generate-new-buffer " *chat-a*"))
           (chat-b (generate-new-buffer " *chat-b*")))
      (spy-on 'display-popup-menus-p :and-return-value t)
      (spy-on 'x-popup-menu :and-call-fake
              (lambda (_event menu) (cdr (assoc "⚡ Jobs" (cdadr menu)))))
      (spy-on 'eca-api-request-async)
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer chat-a)
            (setq-local eca--session-id-cache 1)
            (with-current-buffer chat-b (setq-local eca--session-id-cache 2))
            (let ((win (split-window-below)))
              (set-window-buffer win chat-b)
              (eca-settings-open-menu `(mouse-1 (,win header-line (0 . 0) 0)))
              (expect (selected-window) :to-be win)
              (expect (eca-session) :to-be b)
              (expect (current-buffer) :to-be (eca-settings--get-buffer "jobs" b))))
        (eca-settings-exit a)
        (eca-settings-exit b)
        (kill-buffer chat-a)
        (kill-buffer chat-b))))

  (it "finds a newly registered tab without typing its icon"
    (spy-on 'eca-session :and-return-value (make-eca--session :id 1))
    (spy-on 'eca-settings)
    (let ((eca-settings--tabs nil)
          (completion-styles '(basic partial-completion emacs22)))
      (eca-settings-register-tab "extra" "⚡ Extra settings" nil nil)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt choices &rest _)
                (car (completion-all-completions "Extra" choices nil 5))))
      (eca-settings-open-menu)
      (expect 'eca-settings :to-have-been-called-with "extra")))

  (it "leaves the selected window alone when the popup is dismissed"
    (spy-on 'eca-session :and-return-value (make-eca--session :id 1))
    (spy-on 'eca-settings)
    (spy-on 'display-popup-menus-p :and-return-value t)
    (spy-on 'x-popup-menu :and-return-value nil)
    (save-window-excursion
      (let ((editor (selected-window))
            (win (split-window-below)))
        (eca-settings-open-menu `(mouse-1 (,win header-line (0 . 0) 0)))
        (expect (selected-window) :to-be editor)
        (expect 'eca-settings :not :to-have-been-called)))))

(describe "eca-settings tab switching"

  (it "binds C-x <left>/<right> in settings buffers"
    (expect (lookup-key eca-settings-tabs-map (kbd "C-x <left>"))
            :to-be 'eca-settings-previous-tab)
    (expect (lookup-key eca-settings-tabs-map (kbd "C-x <right>"))
            :to-be 'eca-settings-next-tab)
    (expect (lookup-key eca-settings-tabs-map (kbd "C-x C-<left>"))
            :to-be 'eca-settings-previous-tab)
    (expect (lookup-key eca-settings-tabs-map (kbd "C-x C-<right>"))
            :to-be 'eca-settings-next-tab))

  (it "cycles through the tabs with C-x <left>/<right>, wrapping around"
    ;; Exercise command remapping too, including in the editable JSON tab.
    (eca-settings-test--call-with-tabs
     '(("mcps" . eca-settings-mode)
       ("global-config" . js-mode)
       ("jobs" . eca-settings-mode))
     (lambda (buffers)
       (set-window-buffer (selected-window) (car buffers))
       (expect (eca-settings-test--press "C-x <right>" buffers) :to-equal 1)
       (expect (eca-settings-test--press "C-x <right>" buffers) :to-equal 2)
       (expect (eca-settings-test--press "C-x <right>" buffers) :to-equal 0)
       (expect (eca-settings-test--press "C-x <left>" buffers) :to-equal 2)
       (expect (eca-settings-test--press "C-x C-<left>" buffers) :to-equal 1)
       (expect (eca-settings-test--press "C-x C-<right>" buffers)
               :to-equal 2))))

  (it "falls back to previous/next-buffer without the tab-line"
    (spy-on 'previous-buffer)
    (spy-on 'next-buffer)
    (with-temp-buffer
      (setq-local tab-line-mode nil)
      (eca-settings-previous-tab 1)
      (eca-settings-next-tab 2)
      (expect 'previous-buffer :to-have-been-called-with 1)
      (expect 'next-buffer :to-have-been-called-with 2)))

  (it "leaves C-x <left>/<right> alone with eca-settings-tab-line off"
    (let ((eca-settings-tab-line nil))
      (eca-settings-test--call-with-tabs
       '(("mcps" . eca-settings-mode))
       (lambda (buffers)
         (with-current-buffer (car buffers)
           (expect (key-binding (kbd "C-x <left>"))
                   :to-be (global-key-binding (kbd "C-x <left>"))))))))

  (it "does not bind them in other buffers of the major mode of a tab"
    ;; Binding them with `local-set-key' would, as it modifies the
    ;; keymap shared by all the buffers of the major mode.
    (eca-settings-test--call-with-tabs
     '(("global-config" . js-mode))
     (lambda (_buffers)
       (with-temp-buffer
         (js-mode)
         (expect (key-binding (kbd "C-x <left>"))
                 :to-be (global-key-binding (kbd "C-x <left>"))))))))

(defmacro eca-settings-test--with-panel (&rest body)
  "Run BODY with a chat and three tabs that record when they open."
  (declare (indent 0))
  `(let ((eca-settings--tabs nil)
         (eca-settings-display-params '((display-buffer-same-window)))
         (session (make-eca--session :id 42 :workspace-folders '("/tmp/panel")))
         (chat (generate-new-buffer " *eca-settings-origin*"))
         opened)
     (spy-on 'eca-session :and-return-value session)
     (dolist (name '("one" "two" "three"))
       (let ((key name))
         (eca-settings-register-tab
          key key
          (lambda (s)
            (push key opened)
            (with-current-buffer (eca-settings--create-buffer key s)
              (eca-settings-mode)
              (eca-settings--setup-tab-line key s)
              (current-buffer)))
          nil)))
     (save-window-excursion
       (unwind-protect (progn ,@body)
         (eca-settings-exit session)
         (kill-buffer chat)))))

(describe "Settings panel"
  (it "shows every tab but opens only the ones selected, once each"
    (eca-settings-test--with-panel
      (eca-settings "two")
      (let ((tabs (eca-settings--tab-line-tabs)))
        (expect (length tabs) :to-equal 3)
        (expect opened :to-equal '("two"))
        (funcall (alist-get 'select (car tabs)))
        (expect eca-settings--tab-key :to-equal "one")
        (execute-kbd-macro (kbd "C-x <left>"))
        (expect eca-settings--tab-key :to-equal "three")
        (eca-settings-next-tab)
        (expect opened :to-equal '("three" "one" "two")))))

  (it "does not let native tab closing kill the panel or another buffer"
    (eca-settings-test--with-panel
      (require 'tab-line)
      (switch-to-buffer chat)
      (let* ((tab-line-close-tab-function #'kill-buffer)
             (panel (eca-settings "one"))
             (tab (cadr (eca-settings--tab-line-tabs)))
             (label (propertize " two " 'tab tab))
             (event `(mouse-2 (,(selected-window) tab-line (0 . 0) 0 (,label . 1)))))
        (tab-line-close-tab event)
        (expect (window-buffer) :to-be panel)
        (when (fboundp 'tab-line-close-other-tabs)
          (tab-line-close-other-tabs event)
          (expect (window-buffer) :to-be panel)
          (expect (buffer-live-p chat) :to-be-truthy)))))

  (it "cleans up only the original session, even after a restart"
    (eca-settings-test--with-panel
      (let* ((original (eca-settings "one"))
             (replacement (make-eca--session :id 43 :workspace-folders '("/tmp/panel")))
             (other (eca-settings--get-or-create-tab-buffer "two" replacement)))
        (unwind-protect
            (cl-letf (((symbol-function 'eca-session) (lambda () replacement)))
              (eca-settings-close)
              (expect (buffer-live-p original) :to-be nil)
              (expect (buffer-live-p other) :to-be-truthy))
          (when (buffer-live-p other) (kill-buffer other))))))

  (it "restores the original window when the server goes away"
    (eca-settings-test--with-panel
      (let ((eca-settings-display-params '((display-buffer-pop-up-window)))
            (origin (selected-window)))
        (switch-to-buffer chat)
        (eca-settings "one")
        (let ((panel (selected-window)))
          (expect panel :not :to-be origin)
          (run-hook-with-args 'eca-session-deleting-functions session)
          (expect (window-live-p panel) :to-be nil)
          (expect (selected-window) :to-be origin)
          (expect (window-buffer) :to-be chat)))))

  (it "does not select the chat when an inactive panel's session ends"
    (eca-settings-test--with-panel
      (let* ((editor (selected-window))
             (eca-settings-display-params '((display-buffer-in-side-window) (side . right)))
             (win (display-buffer chat eca-settings-display-params)))
        (select-window win)
        (eca-settings "one")
        (select-window editor)
        (run-hook-with-args 'eca-session-deleting-functions session)
        (expect (window-buffer win) :to-be chat)
        (expect (selected-window) :to-be editor))))

  (it "reuses and releases tabs after the first workspace folder is removed"
    (eca-settings-test--with-panel
      (setf (eca--session-initial-workspace-folders session) '("/tmp/a" "/tmp/b")
            (eca--session-workspace-folders session) '("/tmp/a" "/tmp/b"))
      (let ((panel (eca-settings "one")))
        (setf (eca--session-workspace-folders session) '("/tmp/b"))
        (expect (eca-settings "one") :to-be panel)
        (eca-settings-close)
        (expect (buffer-live-p panel) :to-be nil))))

  (it "quits to the original buffer with a user's key, leaving q alone"
    (eca-settings-test--with-panel
      (switch-to-buffer chat)
      (eca-settings "one")
      (eca-settings-next-tab)
      (let ((map (make-sparse-keymap)))
        (set-keymap-parent map (current-local-map))
        (define-key map (kbd "q") #'ignore)
        (define-key map (kbd "z") #'quit-window)
        (use-local-map map)
        (expect (key-binding (kbd "q")) :to-be #'ignore)
        (execute-kbd-macro (kbd "z")))
      (expect (window-buffer) :to-be chat)
      (expect (eca-settings--get-buffer "one" session) :to-be nil)
      (expect (eca-settings--get-buffer "two" session) :to-be nil)))

  (it "restores the same side window regardless of the last tab"
    (eca-settings-test--with-panel
      (let* ((eca-settings-display-params
              '((display-buffer-in-side-window) (side . right)))
             (win (display-buffer chat eca-settings-display-params))
             (dedicated (window-dedicated-p win)))
        (select-window win)
        (eca-settings "one")
        (eca-settings "two")
        (expect (window-dedicated-p win) :to-be dedicated)
        (execute-kbd-macro (kbd "C-c C-,"))
        (expect (selected-window) :to-be win)
        (expect (window-dedicated-p win) :to-be dedicated)
        (expect (window-buffer win) :to-be chat))))

  (it "returns a dedicated panel to the chat even with skip-first"
    (eca-settings-test--with-panel
      (let* ((eca-settings-display-params
              '((display-buffer-in-side-window) (side . right)))
             (win (display-buffer chat eca-settings-display-params)))
        (select-window win)
        (eca-settings "one")
        (set-window-dedicated-p win t)
        (cl-progv '(quit-restore-window-no-switch) '(skip-first)
          (eca-settings-close))
        (expect (window-buffer win) :to-be chat))))

  (it "switches tabs under the wheel without changing the selected editor"
    (eca-settings-test--with-panel
      (let ((eca-settings-display-params '((display-buffer-pop-up-window)))
            (origin (selected-window)))
        (switch-to-buffer chat)
        (eca-settings "one")
        (let ((panel (selected-window)))
          (select-window origin)
          (eca-settings-next-tab 1 `(S-wheel-down (,panel tab-line (0 . 0) 0)))
          (expect (window-buffer panel) :to-be (eca-settings--get-buffer "two" session))
          (expect (selected-window) :to-be origin)
          (expect (window-buffer) :to-be chat)))))

  (it "closes a separate panel without replacing the original window"
    (eca-settings-test--with-panel
      (let ((eca-settings-display-params
             '((display-buffer-in-side-window) (side . right)))
            (origin (selected-window)))
        (switch-to-buffer chat)
        (eca-settings "one")
        (eca-settings-next-tab)
        (let ((panel (selected-window)))
          (funcall (lookup-key eca-settings--close-keymap [tab-line mouse-1]))
          (expect (window-live-p panel) :to-be nil)
          (expect (selected-window) :to-be origin)
          (expect (window-buffer origin) :to-be chat))))))

(describe "Reopening settings tabs"
  (it "ignores list responses that belong to a closed panel"
    (require 'eca-jobs)
    (require 'eca-providers)
    (let ((session (make-eca--session :id 44))
          callbacks)
      (spy-on 'eca-api-request-async :and-call-fake
              (lambda (_session &rest args)
                (push (plist-get args :success-callback) callbacks)))
      (unwind-protect
          (progn
            (dotimes (_ 2)
              (eca-settings-exit session)
              (eca-settings--get-or-create-tab-buffer "jobs" session)
              (eca-settings--get-or-create-tab-buffer "providers" session))
            ;; Deliver the second pair first, then the obsolete results.
            (funcall (pop callbacks) '(:providers ((:id "new" :name "New"))))
            (funcall (pop callbacks) '(:jobs ((:id "new" :status "completed"
                                               :label "build" :elapsed "3s"))))
            (funcall (pop callbacks) '(:providers nil))
            (funcall (pop callbacks) '(:jobs nil))
            (expect (plist-get (car (eca--session-jobs session)) :id) :to-equal "new")
            (expect (plist-get (car (eca--session-providers session)) :id) :to-equal "new"))
        (eca-settings-exit session)))))

(provide 'eca-settings-test)
;;; eca-settings-test.el ends here

;;; eca-settings.el --- ECA centralized settings panel -*- lexical-binding: t; -*-
;; Copyright (C) 2025 Eric Dallo
;;
;; SPDX-License-Identifier: Apache-2.0
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Centralized settings panel for ECA with tab-line
;;  navigation across management features (MCP servers,
;;  jobs, login, etc).
;;
;;; Code:

(require 'compat)

(require 'eca-util)

(declare-function tab-line-format "tab-line")

;; Bound locally when dismissing a panel on Emacs 31 and later.
(defvar quit-window-kill-buffer)
(defvar quit-restore-window-no-switch)

;; Faces

(defface eca-settings-heading
  '((t :inherit bold :height 1.2))
  "Face for headings in ECA settings buffers."
  :group 'eca)

;; Customization

(defcustom eca-settings-tab-line t
  "Whether to show a tab line in settings buffers.
When non-nil, enables `tab-line-mode' in settings
buffers with tabs for each registered settings panel."
  :type 'boolean
  :group 'eca)

(defcustom eca-settings-display-params
  '((display-buffer-in-side-window)
    (side . right)
    (window-width . 0.35))
  "Display parameters for the settings panel."
  :type 'alist
  :group 'eca)

;; Tab registry

(defvar eca-settings--tabs '()
  "Registered settings tabs.
Ordered list of plists with :key :label :create-fn :refresh-fn.")

(defun eca-settings-register-tab (key label create-fn refresh-fn)
  "Register a settings tab identified by KEY.
LABEL is the display name shown in the tab-line.
CREATE-FN is called with (session) to create the buffer.
REFRESH-FN is called with (session buffer) to re-render.
Re-registering an existing KEY updates it in place,
preserving tab order."
  (let ((new-tab (list :key key
                       :label label
                       :create-fn create-fn
                       :refresh-fn refresh-fn))
        (pos (cl-position key eca-settings--tabs
                          :test #'string=
                          :key (lambda (tab)
                                 (plist-get tab :key)))))
    (if pos
        (setf (nth pos eca-settings--tabs) new-tab)
      (setq eca-settings--tabs
            (append eca-settings--tabs
                    (list new-tab))))))

(defun eca-settings--find-tab (key)
  "Find the registered tab plist for KEY, or nil."
  (cl-find-if (lambda (tab)
                (string= (plist-get tab :key) key))
              eca-settings--tabs))

;; Buffer management

(defvar-local eca-settings--tab-key nil
  "The tab key for this settings buffer.")

(defvar-local eca-settings--owner nil
  "Session that opened this tab, independent of directory lookup.")

(defvar-local eca-settings--draft-workspace nil
  "Original workspace folders of an unsaved file left by a closed session.")

(defun eca-settings--workspace (session)
  "Return the folders that identify SESSION across workspace edits and restarts."
  (or (eca--session-initial-workspace-folders session)
      (eca--session-workspace-folders session)))

(defun eca-settings--buffer-name (tab-key session)
  "Return a stable buffer name for TAB-KEY in SESSION."
  (format "<eca-settings[%s]:%s:%s>"
          (if-let* ((root (car (eca-settings--workspace session))))
              (file-name-nondirectory (directory-file-name root))
            "unknown")
          tab-key
          (eca--session-id session)))

(defun eca-settings--get-buffer (tab-key session)
  "Get existing settings buffer for TAB-KEY in SESSION."
  (get-buffer (eca-settings--buffer-name tab-key session)))

(defun eca-settings--create-buffer (tab-key session)
  "Create a new settings buffer for TAB-KEY in SESSION."
  (get-buffer-create
   (generate-new-buffer-name
    (eca-settings--buffer-name tab-key session))))

(defun eca-settings--get-or-create-tab-buffer (key session)
  "Return the buffer for KEY in SESSION, creating it on first visit."
  (or (eca-settings--get-buffer key session)
      (when-let* ((tab (eca-settings--find-tab key)))
        (funcall (plist-get tab :create-fn) session))
      (user-error "Unknown settings tab: %s" key)))

;; Tab-line

(defun eca-settings--tab-line-tabs ()
  "List all tabs without opening their buffers during redisplay."
  (mapcar (lambda (tab)
            (let ((key (plist-get tab :key)))
              `(tab (name . ,(format " %s " (plist-get tab :label)))
                    (select . ,(lambda () (eca-settings key)))
                    (selected . ,(equal key eca-settings--tab-key)))))
          eca-settings--tabs))

(defun eca-settings--tab-line-face (_tab _tabs face _buffer-p selected-p)
  "Dim FACE unless SELECTED-P."
  (if selected-p
      face
    `(:inherit (eca-tab-inactive-face ,face))))

(defvar eca-settings--close-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map [tab-line mouse-1] #'eca-settings-close)
    map)
  "Keymap for the close button in the tab-line.")

(defun eca-settings--tab-line-with-close ()
  "Render tab-line with an appended close button."
  (list (tab-line-format)
        (propertize " × "
                    'face '(:inherit (shadow tab-line))
                    'mouse-face 'highlight
                    'pointer 'hand
                    'help-echo "Close settings"
                    'keymap eca-settings--close-keymap)))

(defun eca-settings--switch-tab (offset &optional event)
  "Move OFFSET tabs in the window targeted by EVENT, wrapping around."
  (cond
   ((consp event)
    (with-selected-window (posn-window (event-start event))
      (eca-settings--switch-tab offset)))
   ((not (bound-and-true-p tab-line-mode))
    (if (< offset 0) (previous-buffer (- offset)) (next-buffer offset)))
   (t
    (let* ((keys (mapcar (lambda (tab) (plist-get tab :key)) eca-settings--tabs))
           (pos (-elem-index eca-settings--tab-key keys)))
      (when (and pos (cdr keys))
        (eca-settings (nth (mod (+ pos offset) (length keys)) keys)))))))

(defun eca-settings-previous-tab (&optional arg event)
  "Select the ARGth previous settings tab at EVENT, wrapping around."
  (interactive (list (prefix-numeric-value current-prefix-arg) last-nonmenu-event))
  (eca-settings--switch-tab (- (or arg 1)) event))

(defun eca-settings-next-tab (&optional arg event)
  "Select the ARGth next settings tab at EVENT, wrapping around."
  (interactive (list (prefix-numeric-value current-prefix-arg) last-nonmenu-event))
  (eca-settings--switch-tab (or arg 1) event))

(defvar eca-settings-tabs-map
  (let ((map (make-sparse-keymap)))
    ;; Emacs 30 binds these commands in `tab-line-mode-map'.  They only
    ;; count tabs with buffers, skipping the ones we haven't visited.
    (define-key map [remap tab-line-switch-to-prev-tab] #'eca-settings-previous-tab)
    (define-key map [remap tab-line-switch-to-next-tab] #'eca-settings-next-tab)
    (define-key map (kbd "C-x <left>") #'eca-settings-previous-tab)
    (define-key map (kbd "C-x <right>") #'eca-settings-next-tab)
    (define-key map (kbd "C-x C-<left>") #'eca-settings-previous-tab)
    (define-key map (kbd "C-x C-<right>") #'eca-settings-next-tab)
    map)
  "Keymap switching between settings tabs.
Active in settings buffers through `eca-settings--tabs-mode'.")

(define-minor-mode eca-settings--tabs-mode
  "Keys switching between the tabs of ECA settings buffers.
Internal; enabled by `eca-settings--setup-tab-line' with the
tab-line.  A minor mode, so the keys also work in tabs running their
own major mode, like the JSON one of the global config tab."
  :keymap eca-settings-tabs-map
  :lighter nil)

(defvar eca-settings--panel-map
  (let ((map (make-sparse-keymap)))
    (define-key map [remap quit-window] #'eca-settings-close)
    (define-key map (kbd "C-c C-,") #'eca-settings-close)
    (define-key map (kbd "C-c .") #'eca-transient-menu)
    map)
  "Commands shared by settings buffers, including editable tabs.")

(defun eca-settings--set-owner (session)
  "Associate the current tab with SESSION, or detach a draft if nil."
  (setq eca-settings--draft-workspace (unless session
                                        (eca-settings--workspace eca-settings--owner))
        eca-settings--owner session
        eca--session-id-cache (and session (eca--session-id session))))

(defun eca-settings--setup-tab-line (tab-key &optional session)
  "Set up the settings panel for TAB-KEY in SESSION."
  (setq-local eca-settings--tab-key tab-key)
  ;; Keep the major mode's bindings and never modify its shared map.
  (use-local-map (make-composed-keymap (current-local-map) eca-settings--panel-map))
  (when session (eca-settings--set-owner session))
  (when eca-settings-tab-line
    (require 'tab-line)
    ;; Virtual tabs have no buffer.  Native Close Other Tabs would pass
    ;; nil to `kill-buffer', killing whichever buffer is current instead.
    (setq-local tab-line-close-tab-function #'ignore)
    (setq-local tab-line-tabs-function #'eca-settings--tab-line-tabs)
    (setq-local tab-line-tab-face-functions
                '(eca-settings--tab-line-face))
    (setq-local tab-line-new-button-show nil)
    (setq-local tab-line-close-button-show nil)
    (setq-local tab-line-separator "")
    (face-remap-add-relative 'tab-line :height 0.9)
    (tab-line-mode 1)
    (eca-settings--tabs-mode 1)
    (setq-local tab-line-format
                '(:eval (eca-settings--tab-line-with-close)))))

;; Refresh

(defun eca-settings-refresh-tab (tab-key session)
  "Refresh TAB-KEY in SESSION if it has been opened."
  (when-let* ((buf (eca-settings--get-buffer tab-key session))
              (tab (eca-settings--find-tab tab-key))
              (refresh-fn (plist-get tab :refresh-fn)))
    (funcall refresh-fn session buf)))

(defun eca-settings--refresh-current ()
  "Refresh the currently displayed settings tab."
  (interactive)
  (when eca-settings--owner
    (eca-settings-refresh-tab eca-settings--tab-key eca-settings--owner)))

;; Mode

(defvar eca-settings-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g")
                #'eca-settings--refresh-current)
    map)
  "Keymap for `eca-settings-mode'.")

(define-derived-mode eca-settings-mode special-mode
  "eca-settings"
  "Major mode for ECA settings panels.
\\{eca-settings-mode-map}"
  :group 'eca)

;; Entry point

(defun eca-settings--find-window (session)
  "Find SESSION's settings panel on the selected frame."
  (get-window-with-predicate
   (lambda (win)
     (eq session (buffer-local-value 'eca-settings--owner (window-buffer win))))))

(defun eca-settings--show-tab (window buffer)
  "Show BUFFER in WINDOW without adding tabs to its return history."
  (let ((old (window-buffer window))
        (dedicated (window-dedicated-p window)))
    (unless (eq buffer old)
      ;; `switch-to-buffer' records another return point on Emacs 31.
      (set-window-dedicated-p window nil)
      (unwind-protect (set-window-buffer window buffer)
        (set-window-dedicated-p window dedicated))
      (unrecord-window-buffer window old)
      ;; Keep the panel's original destination.  `quit-window' only uses
      ;; a return point if its fourth element is the displayed buffer.
      (dolist (param '(quit-restore quit-restore-prev))
        (let ((restore (copy-sequence (window-parameter window param))))
          (when (eq (nth 3 restore) old)
            (setf (nth 3 restore) buffer)
            (set-window-parameter window param restore))))))
  (select-window window))

;;;###autoload
(defun eca-settings (&optional tab-key)
  "Open the ECA settings panel, optionally selecting TAB-KEY."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (unless eca-settings--tabs
      (user-error "No settings tabs registered"))
    (let* ((key (or tab-key (plist-get (car eca-settings--tabs) :key)))
           (buf (eca-settings--get-or-create-tab-buffer key session))
           (win (or (get-buffer-window buf) (eca-settings--find-window session))))
      (if win
          (eca-settings--show-tab win buf)
        (select-window (display-buffer buf eca-settings-display-params)))
      buf)))

(defun eca-settings-open-menu (&optional event)
  "Choose a settings tab from the chat header menu.
With mouse EVENT, use a popup when available, else the minibuffer."
  (interactive (list (when (mouse-event-p last-input-event)
                       last-input-event)))
  (unless event (eca-assert-session-running (eca-session)))
  (let* ((items (mapcar (lambda (tab)
                          (cons (plist-get tab :label) (plist-get tab :key)))
                        eca-settings--tabs))
         (key (if (and event (display-popup-menus-p))
                  (x-popup-menu event (list "Settings" (cons "Settings" items)))
                ;; Let plain names match after the icon, even with basic completion.
                (let* ((completion-styles (append completion-styles '(substring)))
                       (completion-ignore-case t)
                       (label (completing-read "Open settings: " items nil t)))
                  (cdr (assoc-string label items t))))))
    (when key
      ;; Header clicks don't select the chat whose session we need.
      (when event (select-window (posn-window (event-start event))))
      (eca-settings key))))

(defun eca-settings--quit-window (window)
  "Restore WINDOW without discarding a draft or stealing focus."
  ;; Bind the options in the panel itself, even from a process sentinel.
  ;; For an active panel let `quit-window' restore the original selection.
  (if (and (eq window (selected-window)) (eq (current-buffer) (window-buffer window)))
      (let ((quit-window-kill-buffer nil)
            (quit-restore-window-no-switch nil))
        ;; Strong dedication would delete even a window borrowed from the chat.
        (when (eq (window-dedicated-p window) t)
          (set-window-dedicated-p window (and (window-parameter window 'window-side) 'side)))
        (quit-window))
    (with-selected-window window (eca-settings--quit-window window))))

(defun eca-settings-close (&optional event)
  "Close the settings panel at EVENT or in the selected window.
Keep unsaved edits for the next visit."
  (interactive (list (when (mouse-event-p last-input-event) last-input-event)))
  (let* ((win (if event (posn-window (event-start event)) (selected-window)))
         (buf (window-buffer win))
         (session (buffer-local-value 'eca-settings--owner buf)))
    (unless (buffer-local-value 'eca-settings--tab-key buf)
      (user-error "Not in an ECA settings panel"))
    (eca-settings--quit-window win)
    (when session (eca-settings-exit session t))))

(defun eca-settings-exit (session &optional hidden-only)
  "Release SESSION's settings buffers except unsaved files.
With HIDDEN-ONLY, leave other visible panels alone."
  (dolist (tab eca-settings--tabs)
    (when-let* ((buf (eca-settings--get-buffer (plist-get tab :key) session))
                ((eq (buffer-local-value 'eca-settings--owner buf) session)))
      (unless hidden-only
        (dolist (win (get-buffer-window-list buf nil t))
          (eca-settings--quit-window win)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (cond
           ((and buffer-file-name (buffer-modified-p))
            (unless hidden-only (eca-settings--set-owner nil)))
           ((not (get-buffer-window buf t)) (kill-buffer buf))))))))

(add-hook 'eca-session-deleting-functions #'eca-settings-exit)

(provide 'eca-settings)
;;; eca-settings.el ends here

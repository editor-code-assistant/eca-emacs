;;; eca-chat-fold.el --- ECA chat tool call folding -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: Apache-2.0
;;; Commentary:
;; Fold runs of tool calls and thoughts under one summary line, see
;; `eca-chat-fold-tool-calls'.
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'eca-chat-expandable)

(defvar eca-chat--pending-questions)
(declare-function eca-chat--ensure-prompt-visible "eca-chat")
(declare-function eca-chat--insert-before-block "eca-chat")
(declare-function eca-chat--tool-call-approval-resolved-p "eca-chat")

(defcustom eca-chat-fold-tool-calls nil
  "Whether to fold tool calls and thoughts under one line.
When non-nil, each run of tool calls and thoughts shows as one line,
like `Thought · 3 tool calls · 1 failed'.  RET, TAB or a click toggles
its blocks; blocks waiting on the user stay shown."
  :type 'boolean
  :group 'eca)

(defface eca-chat-fold-label-face
  '((t :inherit eca-chat-reason-label-face))
  "Face for the summary line of folded tool calls and thoughts."
  :group 'eca)

(defconst eca-chat--fold-keymap
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "<mouse-1>")
                (lambda (event)
                  (interactive "e")
                  (when-let* ((posn (event-start event))
                              (win (posn-window posn)) ((windowp win))
                              (pos (posn-point posn)))
                    (with-current-buffer (window-buffer win)
                      (when-let* ((head (get-char-property pos 'eca-chat--fold-head)))
                        (eca-chat--fold-toggle head))))))
    map)
  "Keymap on fold headers for mouse toggling.")

(defun eca-chat--fold-at-point ()
  "Return the header of the fold whose line, as shown, point is on."
  (or (get-char-property (eca-chat--expandable-line-start) 'eca-chat--fold-head)
      (and (> (point) (point-min))
           (get-char-property (1- (point)) 'eca-chat--fold-head))))

(defun eca-chat--fold-block (pos)
  "Return the foldable label starting at POS."
  (seq-find (lambda (ov) (and (= pos (overlay-start ov))
                              (overlay-get ov 'eca-chat--fold-tools)))
            (overlays-in pos pos)))

(defun eca-chat--fold-refresh (head)
  "Render the consecutive foldable blocks immediately following HEAD."
  (when-let* ((first (eca-chat--fold-block (1+ (overlay-end head)))))
    (let ((pending (delq nil (mapcar (lambda (q) (plist-get q :tool-call-id))
                                     eca-chat--pending-questions)))
          (block first) last statuses answer? end)
      (while block
        (dolist (tool (overlay-get block 'eca-chat--fold-tools))
          (push (cdr tool) statuses)
          (when (member (car tool) pending) (setq answer? t)))
        (setq last block
              end (overlay-end (overlay-get block 'eca-chat--expandable-content-ov-content))
              block (eca-chat--fold-block (1+ end))))
      (let* ((waiting (or (memq 'approval statuses) answer?))
             (show? (or waiting (overlay-get head 'eca-chat--fold-open)))
             (count (cl-count-if-not (lambda (s) (memq s '(thinking thought))) statuses))
             (failed (cl-count 'failed statuses))
             (label (string-join
                     (delq nil
                           (list (cond ((memq 'thinking statuses) "Thinking…")
                                       ((memq 'thought statuses) "Thought"))
                                 (when (> count 0)
                                   (format "%d tool call%s" count (if (= count 1) "" "s")))
                                 (when (> failed 0) (format "%d failed" failed))
                                 (when (memq 'approval statuses) "approval required")
                                 (when answer? "answer required")))
                     " · "))
             (icons (eca-chat--make-expandable-icons
                     'eca-chat-fold-label-face nil
                     (overlay-get first 'eca-chat--expandable-content-bar-face)))
             (prefix (if show? (cdr icons) (car icons)))
             (hidden (overlay-get head 'eca-chat--fold-hidden)))
        (overlay-put head 'eca-chat--fold-waiting waiting)
        (unless (equal label (overlay-get head 'display)) (overlay-put head 'display label))
        (unless (equal prefix (overlay-get head 'line-prefix)) (overlay-put head 'line-prefix prefix))
        ;; Hide header newline so first label won't draw its `line-prefix';
        ;; keep last label's newline to end the visible line.
        (move-overlay hidden (overlay-end head)
                      (if (overlay-get last 'eca-chat--expandable-content-toggle) end (1- end)))
        (overlay-put hidden 'invisible (not show?))
        (overlay-put hidden 'eca-chat--fold-head (unless show? head))))))

(defun eca-chat--fold-toggle (head &optional force-open?)
  "Show or hide the blocks of HEAD; always show when FORCE-OPEN?."
  (when (or force-open? (not (overlay-get head 'eca-chat--fold-waiting)))
    (overlay-put head 'eca-chat--fold-open
                 (or force-open? (not (overlay-get head 'eca-chat--fold-open))))
    (eca-chat--fold-refresh head)))

(defun eca-chat--fold-set-all (open?)
  "Show all folds in the chat when OPEN?, else hide them."
  (dolist (ov (overlays-in (point-min) (point-max)))
    (when (eq ov (overlay-get ov 'eca-chat--fold-head))
      (overlay-put ov 'eca-chat--fold-open open?)
      (eca-chat--fold-refresh ov))))

(defun eca-chat--fold-refresh-questions ()
  "Refresh folds affected by pending questions."
  (let (refolded?)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (and (eq ov (overlay-get ov 'eca-chat--fold-head))
                 (or eca-chat--pending-questions (overlay-get ov 'eca-chat--fold-waiting)))
        (let ((was (overlay-get ov 'eca-chat--fold-waiting)))
          (eca-chat--fold-refresh ov)
          (when (and was (not (overlay-get ov 'eca-chat--fold-waiting)))
            (setq refolded? t)))))
    (when refolded? (eca-chat--ensure-prompt-visible))))

(defun eca-chat--fold-make (pos &optional open?)
  "Insert a fold header at POS, open initially when OPEN? is non-nil."
  (eca-chat--insert-before-block
   pos (propertize "›\n" 'font-lock-face 'eca-chat-fold-label-face))
  (let ((head (make-overlay pos (1+ pos) nil t nil))
        (hidden (make-overlay (1+ pos) (+ 2 pos) nil t t)))
    (dolist (kv `((eca-chat--fold-head . ,head) (eca-chat--fold-hidden . ,hidden)
                  (eca-chat--fold-open . ,open?) (keymap . ,eca-chat--fold-keymap)
                  (help-echo . "mouse-1 / tab / RET: expand/collapse") (evaporate . t)))
      (overlay-put head (car kv) (cdr kv)))
    (overlay-put hidden 'eca-chat--fold head)
    (overlay-put hidden 'evaporate t)
    (overlay-put hidden 'isearch-open-invisible (lambda (_) (eca-chat--fold-toggle head t)))
    (eca-chat--expandable-restack-before pos)
    (eca-chat--fold-refresh head)
    head))

(defun eca-chat--fold-update (content parent-id)
  "Fold the block of CONTENT, or refresh its fold, under optional PARENT-ID."
  (when-let* ((type (plist-get content :type))
              (id (plist-get content :id))
              ((or (string-prefix-p "toolCall" type)
                   (and (not parent-id) (string-prefix-p "reason" type))))
              (block (gethash (or parent-id id) eca-chat-expandable--id->ov))
              ((overlay-buffer block)))
    (let* ((pos (overlay-start block))
           (owner (get-char-property pos 'eca-chat--fold))
           (tools (overlay-get block 'eca-chat--fold-tools))
           (tool (assoc id tools))
           (old (cdr tool))
           (status (pcase type
                     ("reasonFinished" 'thought)
                     ((or "reasonStarted" "reasonText") (if (eq old 'thought) old 'thinking))
                     ("toolCalled" (if (plist-get content :error) 'failed 'done))
                     ("toolCallRejected" 'failed)
                     ((guard (memq old '(failed done))) old)
                     ("toolCallRun"
                      (if (and (plist-get content :manualApproval)
                               (not (eca-chat--tool-call-approval-resolved-p id)))
                          'approval 'running))
                     ("toolCallRunning" 'running)
                     (_ (or old 'running)))))
      (when (and (or eca-chat-fold-tool-calls owner) (not (eq status old)))
        (if tool (setcdr tool status)
          (overlay-put block 'eca-chat--fold-tools (cons (cons id status) tools)))
        (if-let* ((head (or owner
                            (when-let* ((u (eca-chat--expandable-block-before pos)))
                              (get-char-property (overlay-start u) 'eca-chat--fold)))))
            (eca-chat--fold-refresh head)
          (eca-chat--fold-make pos))
        (when (eq old 'approval) (eca-chat--ensure-prompt-visible))))))

(defun eca-chat--fold-split-after (pos)
  "Re-render both sides of a flag ending at POS inside a fold."
  (when-let* ((block (eca-chat--fold-block pos))
              (head (get-char-property (overlay-start block) 'eca-chat--fold)))
    (eca-chat--fold-refresh head)
    (eca-chat--fold-make pos (overlay-get head 'eca-chat--fold-open))))

(defun eca-chat--fold-truncate (start)
  "Refresh the surviving run or remove its empty header at START."
  (when-let* ((head (or (get-char-property (max (point-min) (- start 2)) 'eca-chat--fold-head)
                        (when-let* ((prev (eca-chat--expandable-block-before start)))
                          (get-char-property (overlay-start prev) 'eca-chat--fold)))))
    (if (eca-chat--fold-block (1+ (overlay-end head)))
        (progn (eca-chat--expandable-restack-before start)
               (eca-chat--fold-refresh head))
      (let ((pos (overlay-start head)))
        (delete-region pos start)
        (eca-chat--expandable-restack-before pos)))))

(provide 'eca-chat-fold)
;;; eca-chat-fold.el ends here

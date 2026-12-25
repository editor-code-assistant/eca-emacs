;;; eca-chat-timeline.el --- Navigate chat flags and messages -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: Apache-2.0

;;; Commentary:

;; The timeline reads loaded blocks and jumps to their live overlays.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'time-date)
(require 'eca-chat)

(defun eca-chat--timeline-label (ov)
  "Return the one-line label of OV without the user header or block body."
  (let ((start (eca-chat--user-message-text-start (overlay-start ov)))
        (body (overlay-get ov 'eca-chat--expandable-content-ov-content)))
    (string-clean-whitespace
     (buffer-substring-no-properties start (overlay-start body)))))

(defun eca-chat--timeline-flag-preview (flag previous)
  "Return the label marked by FLAG, if known, given PREVIOUS block's id."
  ;; Replayed flags can lack an id for the anchor.  Do not look past an answer.
  (when-let* ((id (or (overlay-get flag 'eca-chat--flag-after-id)
                      (and previous
                           (equal (overlay-start flag) (eca-chat--expandable-block-end previous))
                           previous)))
              (anchor (eca-chat--get-expandable-content id))
              ((not (overlay-get anchor 'eca-chat--flag-text))))
    (eca-chat--timeline-label anchor)))

(defun eca-chat--timeline-stamp (time today)
  "Format TIME relative to TODAY, the local day number from `time-to-days'."
  (when time
    (let ((days (- today (time-to-days time))))
      (concat (cond ((<= days 0) nil)
                    ((< days 7) (format "%dd " days))
                    ((< days 30) (format "%dw " (/ days 7)))
                    ((< days 365) (format "%dmo " (/ days 30)))
                    (t (format "%dy " (/ days 365))))
              (format-time-string "%H:%M" time)))))

(defun eca-chat--timeline-entries ()
  "Collect loaded flags then user messages, newest first in each group."
  (let ((blocks (seq-filter (lambda (ov) (overlay-get ov 'eca-chat--expandable-content-id))
                            (overlays-in (point-min) (point-max))))
        (today (time-to-days nil))
        flags messages previous)
    (dolist (ov (sort blocks (lambda (a b) (< (overlay-start a) (overlay-start b)))))
      (let ((stamp (eca-chat--timeline-stamp (overlay-get ov 'eca-chat--timestamp) today)))
        (if-let* ((name (overlay-get ov 'eca-chat--flag-text)))
            (push (list :text name :ov ov :stamp stamp :flag t
                        :preview (eca-chat--timeline-flag-preview ov previous)) flags)
          (setq previous (overlay-get ov 'eca-chat--expandable-content-id))
          (when (overlay-get ov 'eca-chat--user-message-id)
            (push (list :text (eca-chat--timeline-label ov) :ov ov :stamp stamp) messages)))))
    (append flags messages)))

(defun eca-chat--timeline-excerpt (text width)
  "Fit TEXT in WIDTH columns, keeping highlighted matches in view."
  (let ((total (string-width text)))
    (if (<= total width) text
      ;; Labels have no faces of their own.  Ignore the character *after* a hit.
      (let (first first-end last)
        (pcase-dolist (`(,start ,end ,props) (object-intervals text))
          (when-let* ((face (plist-get props 'face))
                      ((not (eq face 'completions-first-difference))))
            (unless first (setq first start first-end end))
            (setq last end)))
        (let* ((start (if first (string-width text 0 first) 0))
               (end (if last (string-width text 0 last) 0))
               (room (- width 2))) ; An ellipsis on each side.
          (when (and first (> (- end start) room))
            (setq end (string-width text 0 first-end)))
          (if (or (< end width) (zerop start) (< width 3))
              (truncate-string-to-width text width nil nil "…")
            (let* ((context (max 0 (/ (- room (- end start)) 2)))
                   (left (min (- start context) (1+ (- total width)))))
              (concat "…" (truncate-string-to-width text (+ left (1- width))
                                                    left nil "…")))))))))

(defun eca-chat--timeline-time-offset (entry)
  "Columns for ENTRY's timestamp and two columns of right margin."
  (if-let* ((stamp (plist-get entry :stamp)))
      (+ 2 (string-width stamp))
    0))

(defun eca-chat--timeline-width (entry)
  "Columns for the label and preview of ENTRY in the completion window."
  (max 1 (- (window-body-width (get-buffer-window))
            (if (plist-get entry :flag) (string-width "⚑ ") 2)
            2 ; Gap before the time or the right edge.
            (eca-chat--timeline-time-offset entry))))

(defun eca-chat--timeline-display-name (name entry)
  "Shorten NAME for display only, preserving the duplicate suffix of ENTRY."
  (let* ((len (length (plist-get entry :text)))
         (suffix (substring name len))
         (width (eca-chat--timeline-width entry)))
    (if (>= (string-width suffix) width)
        (truncate-string-to-width suffix width)
      (concat (eca-chat--timeline-excerpt (substring name 0 len)
                                         (- width (string-width suffix)))
              suffix))))

(defun eca-chat--timeline-preview (name entry)
  "Fit the preview of ENTRY after NAME, aligning short names at column 24."
  (when-let* ((preview (plist-get entry :preview))
              (width (eca-chat--timeline-width entry))
              (used (string-width name))
              (column (max (+ used 2) (min 24 (/ width 2))))
              ((< column width)))
    (concat (make-string (- column used) ?\s)
            (truncate-string-to-width preview (- width column) nil nil "…"))))

(defun eca-chat--timeline-affix (name entry)
  "Decorate NAME with the flag, preview and time of ENTRY, outside matching."
  (let* ((flag (plist-get entry :flag))
         (stamp (plist-get entry :stamp))
         (gap (when stamp
                (propertize " " 'display
                            `(space :align-to (- right ,(eca-chat--timeline-time-offset entry)))))))
    (list name (if flag (propertize "⚑ " 'face 'eca-chat-flag-face) "  ")
          (propertize (concat (eca-chat--timeline-preview name entry) gap stamp) 'face 'shadow))))

(defun eca-chat--read-timeline (entries)
  "Read one of ENTRIES and return its overlay in the current chat."
  (let ((by-name (make-hash-table :test 'equal))
        (counts (make-hash-table :test 'equal))
        (completions-format 'one-column)
        ;; A prefix hit would prevent a later substring style from running.
        ;; Leave custom styles such as Orderless alone.
        (completion-styles (if (equal completion-styles '(basic partial-completion emacs22))
                               (cons 'substring completion-styles)
                             completion-styles))
        names)
    (dolist (entry entries)
      (let* ((base (plist-get entry :text)) (name base) (n (gethash base counts 1)))
        ;; A literal name can itself end in a suffix like <2>.
        (while (gethash name by-name)
          (setq name (format "%s <%d>" base (cl-incf n))))
        (puthash base n counts)
        (puthash name entry by-name)
        (push name names)))
    (setq names (nreverse names))
    (let* ((group (lambda (name transform)
                    (let ((entry (gethash name by-name)))
                      (cond (transform (eca-chat--timeline-display-name name entry))
                            ((plist-get entry :flag) "Flags")
                            (t "Your messages")))))
           (affix (lambda (candidates)
                    (mapcar (lambda (name)
                              (eca-chat--timeline-affix name (gethash name by-name)))
                            candidates)))
           (table (lambda (string pred action)
                    (if (eq action 'metadata)
                        `(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity)
                                   (group-function . ,group)
                                   (affixation-function . ,affix))
                      (complete-with-action action names string pred))))
           (prompt (if (or eca-chat--history-before-cursor eca-chat--history-after-cursor)
                       "Timeline (loaded history only): "
                     "Timeline: ")))
      ;; Do not copy prompts into the shared minibuffer history.
      (plist-get (gethash (completing-read prompt table nil t nil t) by-name) :ov))))

;;;###autoload
(defun eca-chat-timeline ()
  "Jump to a loaded flag or user message in the active chat."
  (interactive "@")
  (if-let* ((session (eca-session))
            (buffer (eca-chat--get-active-buffer session))
            (entries (with-current-buffer buffer (eca-chat--timeline-entries))))
      (when-let* ((ov (with-current-buffer buffer (eca-chat--read-timeline entries)))
                  (start (overlay-start ov))
                  (window (eca-chat--display-buffer buffer)))
        (with-selected-window window
          (goto-char (eca-chat--user-message-text-start start))
          (recenter)))
    (message "No user messages or flags found")))

(provide 'eca-chat-timeline)
;;; eca-chat-timeline.el ends here

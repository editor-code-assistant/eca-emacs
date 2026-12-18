;;; eca-chat-timeline-test.el --- Chat navigation tests -*- lexical-binding: t; -*-

(require 'buttercup)
(require 'eca-chat-timeline)
(require 'eca-chat-test-helpers
         (expand-file-name "eca-chat-test-helpers" (file-name-directory load-file-name)))

(describe "eca-chat-timeline"
  (let (buf)
    (before-each
      (setq buf (eca-chat-test--make-live-render-buffer "")))
    (after-each (kill-buffer buf))

    (it "offers search only when there are entries and room beside settings"
      (with-current-buffer buf
        (let ((width (* 8 (+ 5 (string-width "⌕") 6)))
              (click (kbd "<header-line> <mouse-1>")))
          (spy-on 'eca-chat--header-line-options :and-return-value '("model"))
          (spy-on 'window-body-width :and-call-fake (lambda (&rest _) width))
          (expect (member "⌕" (eca-chat--header-line-string 'session)) :to-be nil)
          (eca-chat-test--render-user-message buf "question" "u1")
          ;; Simulate an eight-pixel column without `string-pixel-width'.
          (cl-letf (((symbol-function 'string-pixel-width) nil)
                    ((symbol-function 'frame-char-width) (lambda (&rest _) 8)))
            (let* ((header (eca-chat--header-line-string 'session))
                   (button (car (member "⌕" header)))
                   (gear (car (last header))))
              (expect (lookup-key (get-text-property 0 'keymap button) click) :to-be 'eca-chat-timeline)
              (expect (get-text-property 0 'mouse-face button) :to-be nil)
              (expect (lookup-key (get-text-property 0 'keymap gear) click) :to-be 'eca-settings-open-menu)
              (cl-decf width)
              (expect (eca-chat--header-line-string 'session) :to-equal '("model" " " "⚙")))))))

    (it "groups live entries newest first, keeping previews and times out of search"
      (with-current-buffer buf
        (setq-local eca-chat--chat-loading t)
        (eca-chat-test--render-user-message buf "first\nquestion" "u1")
        (eca-chat-test--render-user-message buf "another" "u2")
        (eca-chat-test--render-flag buf "B" "f2" "u2")
        (eca-chat-test--render-flag buf "A" "f1" "u1")
        (setq-local eca-chat--history-before-cursor "older")
        (let ((completion-styles '(flex basic))
              (completing-read-function
               (lambda (prompt table &rest _)
                 (let* ((names (all-completions "" table))
                        (meta (completion-metadata "" table nil))
                        (group (completion-metadata-get meta 'group-function))
                        (rows (funcall (completion-metadata-get meta 'affixation-function) names)))
                   (expect completion-styles :to-equal '(flex basic))
                   (expect prompt :to-match "loaded history only")
                   (expect names :to-equal '("B" "A" "another" "first question"))
                   (expect (funcall group "A" nil) :to-equal "Flags")
                   (expect (funcall group "another" nil) :to-equal "Your messages")
                   (expect (funcall group "A" t) :to-equal "A")
                   (expect (nth 2 (cadr rows)) :to-match "first question")
                   (dolist (row rows)
                     (expect (nth 2 row) :to-match "[0-9][0-9]:[0-9][0-9]$"))
                   (expect (all-completions "first" table) :to-equal '("first question"))
                   "A"))))
          (expect (eca-chat--read-timeline (eca-chat--timeline-entries))
                  :to-be (eca-chat--get-expandable-content "f1")))))

    (it "finds a late match even with a prefix hit and keeps prompts out of history"
      (let ((text (concat (make-string 200 ?x) " find pagination here")))
        (eca-chat-test--render-user-message buf text "u1")
        (eca-chat-test--render-user-message buf "pagination tests" "u2")
        (with-current-buffer buf
          (let* ((completion-styles '(basic partial-completion emacs22))
                 (ov (eca-chat--get-expandable-content "u1"))
                 (completing-read-function
                  (lambda (_prompt table _pred _require _initial history &rest _)
                    (let* ((meta (completion-metadata "pagination" table nil))
                           (group (completion-metadata-get meta 'group-function))
                           (hits (completion-all-completions "pagination" table nil 10))
                           (candidate (cadr hits)))
                      (expect history :to-be t)
                      (expect (car hits) :to-equal "pagination tests")
                      (expect candidate :to-equal text)
                      (expect (funcall group candidate t) :to-match "….*pagination here$")
                      candidate))))
            (spy-on 'eca-chat--timeline-width :and-return-value 30)
            (expect (eca-chat--read-timeline (eca-chat--timeline-entries)) :to-be ov)))))

    (it "keeps nearby matches together and prioritizes the first when far apart"
      (let* ((hit (propertize "hit" 'face 'completions-common-part))
             (tail (propertize "end" 'face 'bold))
             (text (concat (make-string 20 ?x) hit " and " tail (make-string 20 ?y)))
             (excerpt (eca-chat--timeline-excerpt text 17)))
        (expect excerpt :to-match "^….*hit and end.*…$")
        (expect (get-text-property (string-match "hit" excerpt) 'face excerpt)
                :to-be 'completions-common-part)
        (expect (eca-chat--timeline-excerpt text 9) :to-match "hit")))

    (it "uses the beginning without highlights and counts display columns"
      (let ((text (concat "abcde" (propertize "f" 'face 'completions-first-difference)
                          "ghijklmnop")))
        (expect (eca-chat--timeline-excerpt text 5) :to-equal "abcd…")
        (expect (eca-chat--timeline-excerpt text 1) :to-equal "…")
        (expect (eca-chat--timeline-excerpt text 16) :to-equal text))
      (let* ((text (concat (make-string 25 ?界) (propertize "match" 'face 'bold)))
             (excerpt (eca-chat--timeline-excerpt text 12)))
        (expect (<= (string-width excerpt) 12) :to-be t)
        (expect excerpt :to-match "match$")))

    (it "shows compact ages based on local calendar days, even across New Year"
      (let* ((midnight (encode-time 0 0 0 1 1 2026))
             (day (time-to-days midnight)))
        (expect (eca-chat--timeline-stamp nil day) :to-be nil)
        (expect (eca-chat--timeline-stamp (encode-time 0 59 23 31 12 2025) day)
                :to-equal "1d 23:59")
        (pcase-dolist (`(,age ,expected) '((-1 "00:00") (0 "00:00") (3 "3d 00:00")
                                           (7 "1w 00:00") (14 "2w 00:00") (30 "1mo 00:00")
                                           (90 "3mo 00:00") (365 "1y 00:00")))
          (expect (eca-chat--timeline-stamp midnight (+ day age)) :to-equal expected))))

    (it "reserves only the displayed time and keeps a long flag's duplicate suffix"
      (let ((name (make-string 100 ?a)))
        (spy-on 'window-body-width :and-return-value 60)
        (pcase-dolist (`(,stamp ,offset) '(("14:32" 7) ("1d 14:32" 10) ("10mo 14:32" 12)))
          (let* ((entry (list :text name :flag t :stamp stamp :preview (make-string 120 ?b)))
                 (label (eca-chat--timeline-display-name (concat name " <2>") entry))
                 (suffix (nth 2 (eca-chat--timeline-affix name entry))))
            (expect label :to-match "… <2>$")
            (expect (string-width label) :to-equal (- 60 (string-width "⚑ ") 2 offset))
            (expect (substring suffix 1) :to-equal stamp)
            (expect (get-text-property 0 'display suffix)
                    :to-equal `(space :align-to (- right ,offset)))))
        (expect (eca-chat--timeline-width '(:text "no time")) :to-equal 56)))

    (it "jumps to duplicate flags and messages without stealing focus"
      (eca-chat-test--render-user-message buf "again" "u1")
      (eca-chat-test--render-user-message buf "again" "u2")
      (eca-chat-test--render-flag buf "mark" "f1" "u1")
      (eca-chat-test--render-flag buf "mark" "f2" "u2")
      (spy-on 'eca-session :and-return-value (make-eca--session :last-chat-buffer buf))
      (save-window-excursion
        (let ((origin (selected-window))
              (chat (split-window-below))
              (eca-chat-focus-on-open nil))
          (set-window-buffer chat buf)
          (with-selected-window chat
            (let ((completing-read-function
                   (lambda (prompt table &rest _)
                     (expect prompt :to-equal "Timeline: ")
                     (expect (all-completions "" table)
                             :to-equal '("mark" "mark <2>" "again" "again <2>"))
                     "mark <2>")))
              (eca-chat-timeline)
              (expect (point) :to-equal (eca-chat-test--block-start buf "f1"))))
          (let ((completing-read-function (lambda (&rest _) "again <2>")))
            (eca-chat-timeline))
          (expect (selected-window) :to-be origin)
          (with-current-buffer buf
            (goto-char (eca-chat-test--block-start buf "u1"))
            (forward-line 1)
            (expect (window-point chat) :to-equal (point))
            (expect (looking-at "again") :to-be-truthy)))))

    (it "keeps a legacy flag on a flag selectable without previewing buttons"
      (eca-chat-test--render-user-message buf "question" "u1")
      (eca-chat-test--render-flag buf "first" "f1" "u1")
      (eca-chat-test--render-flag buf "second" "f2" "f1")
      (with-current-buffer buf
        (let ((entries (eca-chat--timeline-entries)))
          (expect (plist-get (car entries) :text) :to-equal "second")
          (expect (plist-get (car entries) :preview) :to-be nil)
          (expect (plist-get (cadr entries) :preview) :to-equal "question"))))

    (it "previews adjacent history without inventing timestamps or skipping answers"
      (eca-chat-test--render-user-message buf "old prompt" "u1")
      (eca-chat-test--render-flag buf "first" "f1")
      (with-current-buffer buf
        (eca-chat--add-text-content "An intervening answer.\n")
        (eca-chat-test--render-flag buf "later" "f2")
        (let ((entries (eca-chat--timeline-entries)))
          (expect (plist-get (car entries) :preview) :to-be nil)
          (expect (plist-get (cadr entries) :preview) :to-equal "old prompt")
          (expect (nth 2 (eca-chat--timeline-affix "later" (car entries)))
                  :to-equal ""))))))

(provide 'eca-chat-timeline-test)
;;; eca-chat-timeline-test.el ends here

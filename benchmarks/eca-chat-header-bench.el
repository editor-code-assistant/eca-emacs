;;; eca-chat-header-bench.el --- Benchmark chat header and mode lines -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Eric Dallo
;;
;; SPDX-License-Identifier: Apache-2.0
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Measures what a chat costs Emacs on each redisplay and keystroke:
;;
;;  - `header-line' and `mode-line': microseconds and bytes consed per
;;    `format-mode-line' of the chat's `header-line-format' and
;;    `mode-line-format', with a model, MCP servers, usage, quota, a
;;    context bar and a running turn.
;;  - `streaming': how often redisplay builds the header and mode line
;;    of the chat while a reply streams into it, and the time it spends.
;;  - `keystroke': the time of `pre-command-hook', the insertion itself
;;    and `post-command-hook' per character typed in the prompt, with
;;    `global-flycheck-mode' and `global-eldoc-mode' on, like in Doom
;;    Emacs.
;;
;;  It needs a graphical frame, as the lines measure pixel widths, so
;;  run it through eca-chat-header-bench.sh, which starts Emacs on a
;;  virtual display and can compare against another git revision:
;;
;;    benchmarks/eca-chat-header-bench.sh            # this tree
;;    benchmarks/eca-chat-header-bench.sh master     # master vs tree
;;
;;; Code:

(require 'benchmark)
(require 'cl-lib)
(require 'subr-x)
;; Optional so that the report needs no package on the load path.
(require 'eca-chat nil t)

(declare-function global-flycheck-mode "ext:flycheck")

(defvar eca-chat-header-bench-iters 2000
  "Calls of `format-mode-line' timed per line.")

(defvar eca-chat-header-bench-stream-seconds 5
  "Seconds a reply streams into the chat for the `streaming' rows.")

(defvar eca-chat-header-bench-chunks-per-second 20
  "Text chunks per second streamed for the `streaming' rows.")

(defvar eca-chat-header-bench-keys 500
  "Characters typed for the `keystroke' rows.")

;;;; Fixture

(defun eca-chat-header-bench--session ()
  "Return a session like a running one: a model, MCPs, jobs."
  (let ((session (eca-create-session (list default-directory))))
    (setf (eca--session-status session) 'started
          (eca--session-chat-default-model session) "anthropic/claude-sonnet-4-5"
          (eca--session-chat-default-agent session) "code"
          (eca--session-chat-default-variant session) "high"
          (eca--session-tool-servers session)
          (list (cons "ECA" (list :name "ECA" :status "running"))
                (cons "github" (list :name "github" :status "running"))
                (cons "clojure" (list :name "clojure" :status "running"))
                (cons "browser" (list :name "browser" :status "starting"))
                (cons "broken" (list :name "broken" :status "failed")))
          (eca--session-jobs session)
          (list (list :id "1" :status "running" :label "npm run dev")))
    session))

(defun eca-chat-header-bench--breakdown ()
  "Return a context breakdown like the server sends."
  (list :usedTokens 80000
        :freeTokens 120000
        :contextLimit 200000
        :freeColor "#5c6370"
        :freeEmoji "⬚"
        :categories
        (vector (list :name "System" :tokens 12000 :color "#61afef" :emoji "🟦")
                (list :name "Tools" :tokens 18000 :color "#98c379" :emoji "🟩")
                (list :name "Messages" :tokens 50000 :color "#e5c07b" :emoji "🟨"))))

(defun eca-chat-header-bench--set-state (&optional now)
  "Give the current chat the state of one in the middle of a turn.
NOW is the time in seconds, the current time by default."
  (setq now (or now (float-time)))
  (setq-local eca-chat--title "Benchmark the chat header")
  (setq-local eca-chat--message-input-tokens 1234)
  (setq-local eca-chat--message-output-tokens 5678)
  (setq-local eca-chat--session-tokens 80000)
  (setq-local eca-chat--session-limit-context 200000)
  (setq-local eca-chat--session-limit-output 16000)
  (setq-local eca-chat--message-cost "0.0123")
  (setq-local eca-chat--session-cost "0.4567")
  (setq-local eca-chat--message-output-tps 87)
  (setq-local eca-chat--session-auto-compact-percentage 70)
  (setq-local eca-chat--context-breakdown (eca-chat-header-bench--breakdown))
  (setq-local eca-chat--quota
              (list :updatedAt now
                    :windows (vector (list :label "5h" :usedPercent 42
                                           :resetsAt (+ now 7200))
                                     (list :label "7d" :usedPercent 13
                                           :resetsAt (+ now 400000)))))
  (setq-local eca-chat--prompt-start-time (time-convert (- now 75) 'list)))

(defun eca-chat-header-bench--make-chat (session)
  "Return a chat of SESSION shown in the selected window, with 5 turns."
  (let ((buf (generate-new-buffer "<eca-chat:bench>")))
    (switch-to-buffer buf)
    (with-current-buffer buf
      (let ((eca--chat-init-session session))
        (eca-chat-mode))
      (setq-local eca-chat--id "bench")
      (let ((inhibit-read-only t))
        (dotimes (i 5)
          (eca-chat--render-content
           session buf "user"
           (list :type "text" :text (format "Question %d about the header" i)
                 :contentId (format "user-%d" i))
           nil)
          (eca-chat--render-content
           session buf "assistant"
           (list :type "text"
                 :text (format "Answer %d with `code` and **bold** text.\n" i))
           nil)))
      (eca-chat-header-bench--set-state))
    ;; The mode line is set up by a timer.
    (sit-for 0.3)
    (redisplay t)
    buf))

;;;; Measures

(defun eca-chat-header-bench--bytes (before after)
  "Return the bytes consed between BEFORE and AFTER `memory-use-counts'.
Approximate, with the object sizes of a 64-bit build."
  (cl-loop for size in '(16 16 8 48 1 56 32)
           for b in before
           for a in after
           sum (* size (- a b))))

(defun eca-chat-header-bench--format-line (buf line)
  "Time `format-mode-line' of LINE, a format variable, in BUF.
Return (MICROSECONDS-PER-CALL BYTES-PER-CALL)."
  (let* ((win (get-buffer-window buf))
         (format (buffer-local-value line buf))
         (face (if (eq line 'header-line-format) 'header-line 'mode-line))
         (n eca-chat-header-bench-iters)
         (gc-cons-threshold most-positive-fixnum))
    (with-selected-window win
      (format-mode-line format face win buf)
      (garbage-collect)
      (let* ((mem (memory-use-counts))
             (start (float-time)))
        (dotimes (_ n)
          (format-mode-line format face win buf))
        (let ((secs (- (float-time) start))
              (mem2 (memory-use-counts)))
          (list (/ (* 1e6 secs) n)
                (/ (float (eca-chat-header-bench--bytes mem mem2)) n)))))))

(defun eca-chat-header-bench--segment (buf fn)
  "Time calling FN, the `:eval' form of a line, in the window of BUF.
That's the work of the chat on each redisplay of the line, without
the copy into a new string `format-mode-line' makes.  Return
\(MICROSECONDS-PER-CALL BYTES-PER-CALL)."
  (let ((n eca-chat-header-bench-iters)
        (gc-cons-threshold most-positive-fixnum))
    (with-selected-window (get-buffer-window buf)
      (funcall fn)
      (garbage-collect)
      (let* ((mem (memory-use-counts))
             (start (float-time)))
        (dotimes (_ n)
          (funcall fn))
        (let ((secs (- (float-time) start))
              (mem2 (memory-use-counts)))
          (list (/ (* 1e6 secs) n)
                (/ (float (eca-chat-header-bench--bytes mem mem2)) n)))))))

(defvar eca-chat-header-bench--calls nil
  "Alist of a function to (CALLS . SECONDS) while counting.")

(defun eca-chat-header-bench--counter (fn)
  "Return an advice counting the calls of FN and their time."
  (lambda (orig &rest args)
    (let ((start (float-time)))
      (prog1 (apply orig args)
        (let ((cell (or (assq fn eca-chat-header-bench--calls)
                        (car (push (list fn 0 0.0)
                                   eca-chat-header-bench--calls)))))
          (cl-incf (nth 1 cell))
          (cl-incf (nth 2 cell) (- (float-time) start)))))))

(defconst eca-chat-header-bench--counted
  '(eca-chat--header-line-string
    eca-chat--mode-line-string
    eca-chat--header-line-build
    eca-chat--mode-line-build)
  "Functions counted while streaming, when defined.
The two builders exist once the lines are cached: they run on a cache
miss.")

(defun eca-chat-header-bench--stream (session buf)
  "Stream a reply into BUF of SESSION, counting the line builds.
Return an alist of a counted function to (CALLS-PER-SECOND
MICROSECONDS-PER-SECOND)."
  (setq eca-chat-header-bench--calls nil)
  (let* ((fns (seq-filter #'fboundp eca-chat-header-bench--counted))
         (advices (mapcar (lambda (fn)
                            (cons fn (eca-chat-header-bench--counter fn)))
                          fns))
         (secs eca-chat-header-bench-stream-seconds)
         (timer (run-with-timer
                 0 (/ 1.0 eca-chat-header-bench-chunks-per-second)
                 (lambda ()
                   (let ((inhibit-read-only t))
                     (eca-chat--render-content
                      session buf "assistant"
                      (list :type "text"
                            :text "streamed words with `code`, ")
                      nil))))))
    (dolist (a advices)
      (advice-add (car a) :around (cdr a)))
    (unwind-protect
        (let ((end (+ (float-time) secs)))
          (while (< (float-time) end)
            (sit-for 0.01)))
      (cancel-timer timer)
      (dolist (a advices)
        (advice-remove (car a) (cdr a))))
    (mapcar (lambda (fn)
              (let ((cell (alist-get fn eca-chat-header-bench--calls)))
                (list fn
                      (/ (float (or (car cell) 0)) secs)
                      (/ (* 1e6 (or (cadr cell) 0.0)) secs))))
            fns)))

(defun eca-chat-header-bench--hook-functions (hook)
  "Return the functions of HOOK in the current buffer, global ones last."
  (cl-loop for f in (symbol-value hook)
           if (eq f t) append (default-value hook)
           else collect f))

(defun eca-chat-header-bench--run-hook (hook times)
  "Run the functions of HOOK like `run-hooks', timing each one.
Add the seconds of each function to its entry in TIMES, an alist, and
return the updated alist."
  (dolist (f (eca-chat-header-bench--hook-functions hook))
    (let ((start (float-time)))
      (funcall f)
      (let ((cell (or (assoc f times)
                      (car (push (cons f 0.0) times)))))
        (cl-incf (cdr cell) (- (float-time) start)))))
  times)

(defun eca-chat-header-bench--top (times n keys)
  "Return the slowest functions of TIMES as (FUNCTION . µs-per-key).
TIMES is from `eca-chat-header-bench--run-hook' over KEYS keys; keep N."
  (seq-take (sort (mapcar (lambda (c) (cons (car c) (/ (* 1e6 (cdr c)) keys)))
                          times)
                  (lambda (a b) (> (cdr a) (cdr b))))
            n))

(defun eca-chat-header-bench--keystrokes (buf)
  "Type characters at the end of the prompt of BUF like a user.
Return a plist of the microseconds per key of `pre-command-hook', the
insertion and `post-command-hook', and the state of the modes."
  (with-selected-window (get-buffer-window buf)
    (goto-char (point-max))
    (let ((pre 0.0) (insert 0.0) (post 0.0)
          (pre-times nil) (post-times nil)
          (n eca-chat-header-bench-keys))
      (dotimes (i n)
        (let ((this-command 'self-insert-command)
              (last-command-event (if (zerop (% i 7)) ?\s ?a))
              (t0 (float-time)))
          (setq pre-times (eca-chat-header-bench--run-hook
                           'pre-command-hook pre-times))
          (let ((t1 (float-time)))
            (call-interactively #'self-insert-command)
            (let ((t2 (float-time)))
              (setq post-times (eca-chat-header-bench--run-hook
                                'post-command-hook post-times))
              (let ((t3 (float-time)))
                (cl-incf pre (- t1 t0))
                (cl-incf insert (- t2 t1))
                (cl-incf post (- t3 t2)))))
          (setq last-command this-command)))
      (list :pre (/ (* 1e6 pre) n)
            :insert (/ (* 1e6 insert) n)
            :post (/ (* 1e6 post) n)
            :pre-top (eca-chat-header-bench--top pre-times 3 n)
            :post-top (eca-chat-header-bench--top post-times 5 n)
            :flycheck (and (bound-and-true-p flycheck-mode) t)
            :eldoc (and (bound-and-true-p eldoc-mode) t)
            :pre-hook (eca-chat-header-bench--hook-functions 'pre-command-hook)
            :post-hook (eca-chat-header-bench--hook-functions 'post-command-hook)))))

;;;; Entry points

(defun eca-chat-header-bench-run ()
  "Run the benchmark, write its result to $ECA_BENCH_OUT and exit.
The result is a plist, see `eca-chat-header-bench-report'."
  (let ((out (getenv "ECA_BENCH_OUT"))
        (result nil))
    (condition-case err
        (progn
          (set-frame-size nil 160 50)
          (require 'eca-chat)
          ;; Like Doom: both modes on before any chat opens.
          (when (require 'flycheck nil t)
            (global-flycheck-mode 1))
          (global-eldoc-mode 1)
          (let* ((session (eca-chat-header-bench--session))
                 (buf (eca-chat-header-bench--make-chat session)))
            (setq result
                  (list :header (eca-chat-header-bench--format-line
                                 buf 'header-line-format)
                        :mode (eca-chat-header-bench--format-line
                               buf 'mode-line-format)
                        :header-eval (eca-chat-header-bench--segment
                                      buf (lambda ()
                                            (eca-chat--header-line-string
                                             (eca-session))))
                        :mode-eval (eca-chat-header-bench--segment
                                    buf (lambda ()
                                          (eca-chat--mode-line-string
                                           session)))
                        :stream (eca-chat-header-bench--stream session buf)
                        :keys (eca-chat-header-bench--keystrokes buf)))
            ;; The texts, at a fixed time, to compare them across
            ;; revisions.
            (with-selected-window (get-buffer-window buf)
              (let ((now 1.8e9)
                    (float-time (symbol-function 'float-time)))
                (cl-letf (((symbol-function 'float-time)
                           (lambda (&optional time)
                             (if time (funcall float-time time) now)))
                          ((symbol-function 'current-time)
                           (lambda () (time-convert now 'list))))
                  (eca-chat-header-bench--set-state now)
                  (setq result
                        (append result
                                (list :header-text (format-mode-line
                                                    header-line-format
                                                    'header-line)
                                      :mode-text (format-mode-line
                                                  mode-line-format
                                                  'mode-line)))))))))
      (error (setq result (list :error (error-message-string err)))))
    (when out
      (with-temp-file out
        (let ((print-length nil) (print-level nil))
          (prin1 result (current-buffer)))))
    (kill-emacs (if (plist-get result :error) 1 0))))

(defun eca-chat-header-bench--read (file)
  "Return the result plist written to FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (read (current-buffer))))

(defun eca-chat-header-bench--rows (result)
  "Return the table rows of RESULT: (LABEL VALUE) pairs."
  (let ((keys (plist-get result :keys))
        (stream (plist-get result :stream)))
    (append
     (list (list "header :eval µs/call" (nth 0 (plist-get result :header-eval)))
           (list "header :eval bytes/call" (nth 1 (plist-get result :header-eval)))
           (list "mode-line :eval µs/call" (nth 0 (plist-get result :mode-eval)))
           (list "mode-line :eval bytes/call" (nth 1 (plist-get result :mode-eval)))
           (list "header format-mode-line µs" (nth 0 (plist-get result :header)))
           (list "header format-mode-line bytes" (nth 1 (plist-get result :header)))
           (list "mode format-mode-line µs" (nth 0 (plist-get result :mode)))
           (list "mode format-mode-line bytes" (nth 1 (plist-get result :mode))))
     (mapcan (lambda (row)
               (let ((name (string-remove-prefix "eca-chat--"
                                                 (symbol-name (car row)))))
                 (list (list (concat name " calls/s") (nth 1 row))
                       (list (concat name " µs/s") (nth 2 row)))))
             stream)
     (list (list "key pre-command-hook µs" (plist-get keys :pre))
           (list "key insertion µs" (plist-get keys :insert))
           (list "key post-command-hook µs" (plist-get keys :post))
           (list "key total µs" (when keys
                                  (+ (plist-get keys :pre)
                                     (plist-get keys :insert)
                                     (plist-get keys :post))))
           (list "flycheck-mode on" (if (plist-get keys :flycheck) 1 0))
           (list "eldoc-mode on" (if (plist-get keys :eldoc) 1 0))))))

(defun eca-chat-header-bench--format-number (n)
  "Return N, a number or nil, for the table."
  (cond ((null n) "-")
        ((>= (abs n) 100) (format "%.0f" n))
        (t (format "%.1f" n))))

(defun eca-chat-header-bench--median (values)
  "Return the median of VALUES, numbers or nil, ignoring nils."
  (when-let* ((vs (sort (delq nil (copy-sequence values)) #'<)))
    (nth (/ (length vs) 2) vs)))

(defun eca-chat-header-bench--median-rows (rows-list)
  "Return rows with the median of each measure of ROWS-LIST."
  (mapcar (lambda (row)
            (list (car row)
                  (eca-chat-header-bench--median
                   (mapcar (lambda (rows) (cadr (assoc (car row) rows)))
                           rows-list))))
          (car rows-list)))

(defun eca-chat-header-bench-report ()
  "Print a table of the result files given on the command line.
The files are the runs of one tree, or those of the tree before a
change, \"::\", then those after it.  Each measure is the median of
the runs."
  (let* ((args command-line-args-left)
         (split (seq-position args "::"))
         (groups (if split
                     (list (seq-take args split) (seq-drop args (1+ split)))
                   (list args)))
         (runs (mapcar (lambda (files)
                         (mapcar #'eca-chat-header-bench--read files))
                       groups))
         ;; The details come from the first run of each tree.
         (results (mapcar #'car runs))
         (rows (mapcar (lambda (rs)
                         (eca-chat-header-bench--median-rows
                          (mapcar #'eca-chat-header-bench--rows rs)))
                       runs))
         (labels (delete-dups
                  (mapcan (lambda (r) (mapcar #'car r)) (copy-tree rows))))
         (compare (= (length results) 2)))
    (setq command-line-args-left nil)
    (dolist (r (apply #'append runs))
      (when (plist-get r :error)
        (princ (format "error: %s\n" (plist-get r :error)))))
    (princ (format "Medians of %d run(s) per tree.\n\n" (length (car runs))))
    (princ (format "| %-34s |%s\n" "measure"
                   (if compare " before | after | change |" " value |")))
    (princ (format "|%s|%s\n" (make-string 36 ?-)
                   (if compare "--------|-------|--------|" "-------|")))
    (dolist (label labels)
      (let ((vals (mapcar (lambda (r) (cadr (assoc label r))) rows)))
        (princ
         (if compare
             (let ((b (nth 0 vals)) (a (nth 1 vals)))
               (format "| %-34s | %s | %s | %s |\n" label
                       (eca-chat-header-bench--format-number b)
                       (eca-chat-header-bench--format-number a)
                       (if (and b a (> b 0) (not (string-suffix-p " on" label)))
                           (format "%+.0f%%" (* 100 (/ (- a b) (float b))))
                         "")))
           (format "| %-34s | %s |\n" label
                   (eca-chat-header-bench--format-number (car vals)))))))
    (let ((last (car (last results))))
      (cl-loop for r in results
               for name in (if compare '("before" "after") '("chat"))
               do (dolist (hook '(:pre-top :post-top))
                    (princ (format "\nSlowest of %s, %s (µs/key):\n"
                                   (if (eq hook :pre-top)
                                       "pre-command-hook"
                                     "post-command-hook")
                                   name))
                    (dolist (c (plist-get (plist-get r :keys) hook))
                      (princ (format "  %6.1f %s\n" (cdr c) (car c))))))
      (dolist (hook '(:pre-hook :post-hook))
        (princ (format "\n%s in the chat%s: %S\n"
                       (if (eq hook :pre-hook) "pre-command-hook" "post-command-hook")
                       (if compare " (after)" "")
                       (plist-get (plist-get last :keys) hook))))
      (when compare
        (princ (format "\nSame header text: %s\nSame mode-line text: %s\n"
                       (equal-including-properties
                        (plist-get (car results) :header-text)
                        (plist-get last :header-text))
                       (equal-including-properties
                        (plist-get (car results) :mode-text)
                        (plist-get last :mode-text))))))))

(provide 'eca-chat-header-bench)
;;; eca-chat-header-bench.el ends here

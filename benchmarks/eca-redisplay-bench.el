;;; eca-redisplay-bench.el --- Redisplay load of streaming chats -*- lexical-binding: t; -*-
;; Copyright (C) 2025 Eric Dallo
;;
;; SPDX-License-Identifier: Apache-2.0
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Measures what many chats streaming at once cost a graphical Emacs:
;;  how often it redisplays and why, and the buffer and window
;;  parameter churn behind it.  Unlike `eca-chat-bench.el', it needs a
;;  real redisplay, so it runs in a child `emacs -Q' on a frame, never
;;  in batch mode nor in the Emacs you work in.
;;
;;  Usage (from the repository root, with Xvfb installed):
;;
;;    benchmarks/eca-redisplay-bench.sh
;;
;;  The script starts a virtual X display, then runs
;;  `eca-redisplay-bench-run' in a child Emacs `ECA_BENCH_RUNS' times
;;  and prints `eca-redisplay-bench-report' over the runs.  See the
;;  script for its settings.
;;
;;  Each run opens `ECA_BENCH_CHATS' chats, shows the first three of
;;  them in the frame's windows and starts a fake server, this file
;;  run as `eca-redisplay-bench-serve' in a batch Emacs, through
;;  `eca-process-start'.  So server output goes through the real
;;  stdout filter of the `eca' process, from pipe reads of the sizes
;;  the fake server writes.  The server streams agentic turns
;;  (thinking, text, tool calls, usage) to the first `ECA_BENCH_BUSY'
;;  chats, `ECA_BENCH_RATE' notifications a second in
;;  `ECA_BENCH_WRITES' writes a second, each write split in pieces so
;;  messages straddle reads.  After a warm-up, the run measures for
;;  `ECA_BENCH_SECONDS' seconds:
;;
;;  - redisplay cycles a second, counted from `pre-redisplay-function'
;;    and put down to the last timer (`timer-event-handler'), process
;;    filter or command that ran before each;
;;  - calls a second of `generate-new-buffer', `get-buffer-create',
;;    `kill-buffer' and `set-window-parameter', with the callers of a
;;    sample of the `set-window-parameter' calls;
;;  - process filter runs and notifications handled a second, and
;;    the CPU time and garbage collections over the run.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'eca)
(require 'eca-chat)

;;;; Settings

(defun eca-redisplay-bench--env (name default)
  "Return the number in environment variable NAME, or DEFAULT."
  (let ((value (getenv name)))
    (if (and value (not (string-empty-p value)))
        (string-to-number value)
      default)))

(defvar eca-redisplay-bench-chats (eca-redisplay-bench--env "ECA_BENCH_CHATS" 30)
  "Number of chats open.")

(defvar eca-redisplay-bench-busy (eca-redisplay-bench--env "ECA_BENCH_BUSY" 10)
  "Number of chats the fake server streams to; the first three are shown.")

(defvar eca-redisplay-bench-rate (eca-redisplay-bench--env "ECA_BENCH_RATE" 60)
  "Notifications the fake server sends a second, over all chats.")

(defvar eca-redisplay-bench-writes (eca-redisplay-bench--env "ECA_BENCH_WRITES" 15)
  "Writes to its stdout the fake server makes a second.")

(defvar eca-redisplay-bench-seconds (eca-redisplay-bench--env "ECA_BENCH_SECONDS" 20)
  "Seconds measured.")

(defvar eca-redisplay-bench-warmup (eca-redisplay-bench--env "ECA_BENCH_WARMUP" 3)
  "Seconds streamed before measuring.")

(defvar eca-redisplay-bench-visible 3
  "Number of chats shown in windows.")

(defvar eca-redisplay-bench-other-windows
  (eca-redisplay-bench--env "ECA_BENCH_OTHER_WINDOWS" 0)
  "Number of windows showing other buffers, below the chats.
Their mode lines are the default one, not the chat's, so a global
mode line package shows in them.")

(defvar eca-redisplay-bench-swp-sample 10
  "Record the callers of one `set-window-parameter' call in this many.")

(defconst eca-redisplay-bench--file (or load-file-name buffer-file-name)
  "This file.")

;;;; Fake server

(defconst eca-redisplay-bench--words
  ["the" "chat" "buffer" "streams" "a" "reply" "while" "Emacs" "redisplays"
   "each" "window" "with" "text" "from" "server" "notification" "and" "then"
   "renders" "markdown" "code" "of" "function" "returns" "value" "list"]
  "Words the fake replies are made of.")

(defun eca-redisplay-bench--chat-id (i)
  "Return the id of chat I, counting from 1."
  (format "bench-chat-%d" i))

(defun eca-redisplay-bench--text (n)
  "Return about N chars of fake reply, sometimes ending a line."
  (let ((parts nil) (len 0))
    (while (< len n)
      (let ((word (aref eca-redisplay-bench--words
                        (random (length eca-redisplay-bench--words)))))
        (push word parts)
        (setq len (+ len 1 (length word)))))
    (concat (string-join parts " ")
            (if (zerop (random 6)) "\n\n" " "))))

(defun eca-redisplay-bench--turn (turn)
  "Return the notification contents of fake TURN, as (ROLE . CONTENT)."
  (let* ((reason (format "reason-%d" turn))
         (tool (format "tool-%d" turn))
         (args (format "{\"path\": \"src/bench/file_%d.clj\"}" turn))
         (tool-content (lambda (type &rest props)
                         (cons "assistant"
                               (append (list :type type :id tool
                                             :name "read_file" :server "eca"
                                             :details (list :type "generic"))
                                       props)))))
    (append
     (list (cons "user" (list :type "text" :contentId (format "content-%d" turn)
                              :text (format "Prompt %d: explain the code." turn)))
           (cons "system" (list :type "progress" :state "running"
                                :text "Generating"))
           (cons "assistant" (list :type "reasonStarted" :id reason)))
     (cl-loop repeat 15
              collect (cons "assistant"
                            (list :type "reasonText" :id reason
                                  :text (eca-redisplay-bench--text 20))))
     (list (cons "assistant" (list :type "reasonFinished" :id reason
                                   :totalTimeMs 1200)))
     (cl-loop repeat 60
              collect (cons "assistant"
                            (list :type "text"
                                  :text (eca-redisplay-bench--text 24))))
     (list (cons "assistant" (list :type "text"
                                   :text "\n```elisp\n(defun f (x)\n  (1+ x))\n```\n")))
     (cl-loop for i from 0 below (length args) by 8
              collect (funcall tool-content "toolCallPrepare"
                               :argumentsText
                               (substring args i (min (length args) (+ i 8)))))
     (list (funcall tool-content "toolCallRun" :arguments args)
           (funcall tool-content "toolCallRunning" :arguments args)
           (funcall tool-content "toolCalled" :arguments args :totalTimeMs 35
                    :outputs (vector (list :type "text" :text "(ns bench.file)"))))
     (cl-loop repeat 40
              collect (cons "assistant"
                            (list :type "text"
                                  :text (eca-redisplay-bench--text 24))))
     (list (cons "system" (list :type "usage"
                                :sessionTokens 12000 :limit (list :context 200000)
                                :messageInputTokens 100 :messageOutputTokens 300))
           (cons "system" (list :type "progress" :state "finished"))))))

(defun eca-redisplay-bench--frame (chat-id role content)
  "Return the JSON-RPC message of a `chat/contentReceived' notification.
It goes to CHAT-ID from ROLE with CONTENT, as unibyte UTF-8."
  (let ((body (encode-coding-string
               (json-serialize
                (list :jsonrpc "2.0"
                      :method "chat/contentReceived"
                      :params (list :chatId chat-id :role role
                                    :content content)))
               'utf-8 t)))
    (concat (format "Content-Length: %d\r\n\r\n" (length body)) body)))

(defun eca-redisplay-bench-serve ()
  "Be the fake server: stream turns to the busy chats on stdout.
Run in batch mode.  Waits for the file in `ECA_BENCH_GO' before
streaming, and streams until killed."
  (random "eca-redisplay-bench")
  (let* ((go (getenv "ECA_BENCH_GO"))
         (busy eca-redisplay-bench-busy)
         (per-write (max 1 (/ eca-redisplay-bench-rate
                              eca-redisplay-bench-writes)))
         (interval (/ 1.0 eca-redisplay-bench-writes))
         (queues (make-vector (1+ busy) nil))
         (turns (make-vector (1+ busy) 0))
         (next 0))
    (while (and go (not (file-exists-p go)))
      (sleep-for 0.1))
    (while t
      (let ((start (float-time))
            (out nil))
        (dotimes (_ per-write)
          ;; Round-robin over the busy chats, a new turn when one ends.
          (let ((i (1+ (% next busy))))
            (setq next (1+ next))
            (unless (aref queues i)
              (aset queues i (eca-redisplay-bench--turn (aref turns i)))
              (aset turns i (1+ (aref turns i))))
            (let ((event (pop (aref queues i))))
              (push (eca-redisplay-bench--frame
                     (eca-redisplay-bench--chat-id i) (car event) (cdr event))
                    out))))
        (let* ((data (apply #'concat (nreverse out)))
               (cut (1+ (random (max 1 (1- (length data)))))))
          ;; Two pieces, so a message straddles two reads.
          (send-string-to-terminal (substring data 0 cut))
          (sleep-for 0.002)
          (send-string-to-terminal (substring data cut)))
        (sleep-for (max 0 (- interval (- (float-time) start))))))))

;;;; Measurement

(defvar eca-redisplay-bench--cause nil
  "What ran last before the next redisplay: a string, or nil.")

(defvar eca-redisplay-bench--measuring nil
  "Non-nil while the run is measuring.")

(defvar eca-redisplay-bench--redisplays nil
  "Hash table of cause -> redisplay cycles.")

(defvar eca-redisplay-bench--calls nil
  "Hash table of counted function -> calls.")

(defvar eca-redisplay-bench--swp-callers nil
  "Hash table of caller chain -> sampled `set-window-parameter' calls.")

(defvar eca-redisplay-bench--swp-params nil
  "Hash table of window parameter -> `set-window-parameter' calls.")

(defconst eca-redisplay-bench--counted
  '(generate-new-buffer get-buffer-create kill-buffer set-window-parameter)
  "Functions whose calls are counted.")

(defun eca-redisplay-bench--count (key &optional table)
  "Add one to KEY in TABLE, by default `eca-redisplay-bench--calls'."
  (let ((table (or table eca-redisplay-bench--calls)))
    (puthash key (1+ (gethash key table 0)) table)))

(defvar eca-redisplay-bench--timer-origins
  (make-hash-table :test #'eq :weakness 'key)
  "Hash table of timer running a lambda -> the function that made it.")

(defconst eca-redisplay-bench--skipped-frames
  '(set-window-parameter apply funcall run-at-time run-with-timer
    run-with-idle-timer timer-activate timer-activate-when-idle
    timer--activate eca-redisplay-bench--caller-chain
    eca-redisplay-bench--note-timer-origin eca-redisplay-bench--note-timer
    eca-redisplay-bench--note-idle-timer)
  "Functions left out of the caller chains.")

(defun eca-redisplay-bench--caller-chain (base depth)
  "Return the DEPTH first named callers of BASE in the backtrace.
Return a string of them separated by \" < \"."
  (let ((names nil))
    (mapbacktrace
     (lambda (_evald fn _args _flags)
       (when (and (symbolp fn) fn
                  (< (length names) depth)
                  (not (special-form-p fn))
                  (not (macrop fn))
                  (not (memq fn eca-redisplay-bench--skipped-frames))
                  (not (string-prefix-p "advice--" (symbol-name fn)))
                  (not (string-prefix-p "eca-redisplay-bench--count"
                                        (symbol-name fn))))
         (push (symbol-name fn) names)))
     base)
    (string-join (nreverse names) " < ")))

(defun eca-redisplay-bench--note-timer-origin (base timer)
  "Remember which function made TIMER, when it runs a lambda.
BASE is the function activating it."
  (unless (or (symbolp (timer--function timer))
              (gethash timer eca-redisplay-bench--timer-origins))
    (puthash timer
             (eca-redisplay-bench--caller-chain base 1)
             eca-redisplay-bench--timer-origins)))

(defun eca-redisplay-bench--note-timer (timer &rest _)
  "Remember which function made TIMER, from `timer-activate'."
  (eca-redisplay-bench--note-timer-origin 'timer-activate timer))

(defun eca-redisplay-bench--note-idle-timer (timer &rest _)
  "Remember which function made TIMER, from `timer-activate-when-idle'."
  (eca-redisplay-bench--note-timer-origin 'timer-activate-when-idle timer))

(defun eca-redisplay-bench--timer-name (timer)
  "Return a short name for what TIMER runs."
  (let ((fn (timer--function timer)))
    (if (symbolp fn)
        (symbol-name fn)
      (format "lambda in %s"
              (gethash timer eca-redisplay-bench--timer-origins "?")))))

(defun eca-redisplay-bench--timer-advice (orig timer)
  "Note TIMER as the cause of the next redisplay, then call ORIG."
  (when eca-redisplay-bench--measuring
    (setq eca-redisplay-bench--cause
          (concat "timer:" (eca-redisplay-bench--timer-name timer))))
  (funcall orig timer))

(defun eca-redisplay-bench--wrap-filter (proc)
  "Make PROC's filter note it as the cause of the next redisplay."
  (let ((cause (concat "proc:" (replace-regexp-in-string
                                "<[0-9]+>\\'" "" (process-name proc)))))
    (add-function :before (process-filter proc)
                  (lambda (&rest _)
                    (when eca-redisplay-bench--measuring
                      (eca-redisplay-bench--count (concat cause " (filter runs)"))
                      (setq eca-redisplay-bench--cause cause)))
                  '((name . eca-redisplay-bench)))))

(defun eca-redisplay-bench--command ()
  "Note a command as the cause of the next redisplay."
  (setq eca-redisplay-bench--cause "command"))

(defun eca-redisplay-bench--pre-redisplay (&rest _)
  "Count a redisplay cycle under its cause."
  (when eca-redisplay-bench--measuring
    (eca-redisplay-bench--count (or eca-redisplay-bench--cause "other")
                                eca-redisplay-bench--redisplays)
    (setq eca-redisplay-bench--cause nil)))

(defun eca-redisplay-bench--counter (fn)
  "Return advice counting the calls of FN."
  (if (eq fn 'set-window-parameter)
      (lambda (_window parameter &rest _)
        (when eca-redisplay-bench--measuring
          (let ((n (eca-redisplay-bench--count fn)))
            (eca-redisplay-bench--count parameter eca-redisplay-bench--swp-params)
            (when (zerop (% n eca-redisplay-bench-swp-sample))
              (eca-redisplay-bench--count
               (eca-redisplay-bench--caller-chain 'set-window-parameter 4)
               eca-redisplay-bench--swp-callers)))))
    (lambda (&rest _)
      (when eca-redisplay-bench--measuring
        (eca-redisplay-bench--count fn)))))

(defun eca-redisplay-bench--instrument ()
  "Install the counters."
  (setq eca-redisplay-bench--redisplays (make-hash-table :test #'equal)
        eca-redisplay-bench--calls (make-hash-table :test #'equal)
        eca-redisplay-bench--swp-callers (make-hash-table :test #'equal)
        eca-redisplay-bench--swp-params (make-hash-table :test #'equal))
  (advice-add 'timer-event-handler :around #'eca-redisplay-bench--timer-advice)
  (advice-add 'timer-activate :before #'eca-redisplay-bench--note-timer)
  (advice-add 'timer-activate-when-idle :before
              #'eca-redisplay-bench--note-idle-timer)
  (add-hook 'pre-command-hook #'eca-redisplay-bench--command)
  (add-function :before pre-redisplay-function #'eca-redisplay-bench--pre-redisplay)
  (dolist (fn eca-redisplay-bench--counted)
    (advice-add fn :before (eca-redisplay-bench--counter fn)
                '((name . eca-redisplay-bench))))
  (mapc #'eca-redisplay-bench--wrap-filter (process-list)))

(defun eca-redisplay-bench--sorted (table)
  "Return TABLE's entries as (KEY . COUNT), the biggest first."
  (let ((entries nil))
    (maphash (lambda (k v) (push (cons k v) entries)) table)
    (sort entries (lambda (a b) (> (cdr a) (cdr b))))))

;;;; Child Emacs run

(defun eca-redisplay-bench--load-extra ()
  "Load the files in `ECA_BENCH_LOAD', e.g. a user's patches to compare.
It is a list of files and directories separated by colons; a
directory stands for its .el files not starting with \"test-\".
Returns the names of the files loaded."
  (cl-loop
   for entry in (split-string (or (getenv "ECA_BENCH_LOAD") "") ":" t)
   append (if (file-directory-p entry)
              (cl-remove-if (lambda (f)
                              (string-prefix-p "test-" (file-name-nondirectory f)))
                            (directory-files entry t "\\`[^.].*\\.el\\'"))
            (list entry))
   into files
   finally return
   (cl-loop for file in files
            do (load file nil t)
            collect (file-name-base file))))

(defun eca-redisplay-bench--open-chats (session)
  "Open the benchmark chats of SESSION; return their buffers."
  (cl-loop
   for i from 1 to eca-redisplay-bench-chats
   collect
   (progn
     (eca-chat--new-chat session)
     (let ((buffer (eca-chat--get-last-buffer session))
           (id (eca-redisplay-bench--chat-id i)))
       ;; The fake server knows the chats by these ids.
       (setf (eca--session-chats session)
             (eca-assoc (eca-dissoc (eca--session-chats session)
                                    (buffer-local-value 'eca-chat--id buffer))
                        id buffer))
       (with-current-buffer buffer
         (setq-local eca-chat--id id))
       buffer))))

(defun eca-redisplay-bench--show (buffers)
  "Show the first `eca-redisplay-bench-visible' BUFFERS side by side."
  (let ((ignore-window-parameters t))
    (delete-other-windows))
  (set-window-dedicated-p nil nil)
  (switch-to-buffer (car buffers))
  (dolist (buffer (cdr (seq-take buffers eca-redisplay-bench-visible)))
    (let ((window (split-window-right)))
      (set-window-dedicated-p window nil)
      (set-window-buffer window buffer)))
  (let ((others (cl-loop for i from 1 to eca-redisplay-bench-other-windows
                         collect (with-current-buffer
                                     (get-buffer-create (format "*bench-other-%d*" i))
                                   (insert "A buffer that isn't a chat.\n")
                                   (current-buffer)))))
    (when others
      (let ((window (split-window (frame-root-window) nil 'below)))
        (set-window-buffer window (car others))
        (dolist (buffer (cdr others))
          (set-window-buffer (split-window-right nil window) buffer)))))
  (balance-windows)
  (dolist (window (window-list))
    (with-selected-window window
      (goto-char (point-max)))))

(defun eca-redisplay-bench--start-turn (session params)
  "Mark a chat loading when SESSION gets the user message in PARAMS.
Sending a prompt does that in a real chat."
  (when (equal (plist-get params :role) "user")
    (when-let* ((buffer (eca-chat--get-chat-buffer
                         session (plist-get params :chatId))))
      (with-current-buffer buffer
        (eca-chat--set-chat-loading session t)))))

(defun eca-redisplay-bench--notification-counter (&rest _)
  "Count a notification handled."
  (when eca-redisplay-bench--measuring
    (eca-redisplay-bench--count "notifications")))

(defun eca-redisplay-bench--result (cpu gcs loaded)
  "Return the results of the run as a plist.
CPU is the CPU seconds and GCS the collections during the run;
LOADED the extra files loaded."
  (let ((secs (float eca-redisplay-bench-seconds)))
    (cl-flet ((rates (table) (mapcar (lambda (e) (cons (car e) (/ (cdr e) secs)))
                                     (eca-redisplay-bench--sorted table))))
      (list :settings (list :chats eca-redisplay-bench-chats
                            :busy eca-redisplay-bench-busy
                            :other-windows eca-redisplay-bench-other-windows
                            :rate eca-redisplay-bench-rate
                            :writes eca-redisplay-bench-writes
                            :seconds eca-redisplay-bench-seconds
                            :loaded loaded
                            :compiled (and (string-suffix-p
                                            ".elc" (or (symbol-file 'eca-chat-mode) ""))
                                           t))
            :redisplays (rates eca-redisplay-bench--redisplays)
            :calls (rates eca-redisplay-bench--calls)
            :swp-params (rates eca-redisplay-bench--swp-params)
            :swp-callers (eca-redisplay-bench--sorted eca-redisplay-bench--swp-callers)
            :cpu (/ cpu secs)
            :gcs gcs))))

(defmacro eca-redisplay-bench--or-die (&rest body)
  "Run BODY; on an error, print it and kill Emacs with status 1."
  (declare (indent 0))
  `(condition-case err
       (progn ,@body)
     (error
      (send-string-to-terminal (format "eca-redisplay-bench: %S\n" err))
      (kill-emacs 1))))

(defun eca-redisplay-bench-run ()
  "Run the benchmark in this Emacs, write the results and exit.
Meant for a child `emacs -Q' on a graphical frame: it streams fake
output for `eca-redisplay-bench-warmup' plus
`eca-redisplay-bench-seconds' seconds, writes the result plist to the
file in `ECA_BENCH_OUT' and kills Emacs."
  (when noninteractive
    (error "Needs a graphical frame: batch mode doesn't redisplay"))
  (eca-redisplay-bench--or-die
    (eca-redisplay-bench--run)))

(defun eca-redisplay-bench--run ()
  "Do the work of `eca-redisplay-bench-run'."
  (setq inhibit-message t
        eca-chat-window-side nil
        eca-chat-focus-on-open nil
        eca-chat-auto-add-cursor nil
        eca-chat-auto-add-repomap nil)
  (set-frame-size nil 240 60)
  (let* ((work (make-temp-file "eca-redisplay-bench" t))
         (go (expand-file-name "go" work))
         (out (or (getenv "ECA_BENCH_OUT")
                  (expand-file-name "result.eld" work)))
         (loaded (eca-redisplay-bench--load-extra))
         (default-directory (file-name-as-directory work))
         (session (eca-create-session (list work)))
         (eca-custom-command
          (list (expand-file-name invocation-name invocation-directory)
                "-Q" "--batch"
                "-L" (file-name-directory (locate-library "eca"))
                "-l" eca-redisplay-bench--file
                "-f" "eca-redisplay-bench-serve"))
         (process-environment (cons (concat "ECA_BENCH_GO=" go)
                                    process-environment)))
    (eca-process-start session #'ignore
                       (lambda (msg) (eca--handle-message session msg)))
    (setf (eca--session-status session) 'started)
    (add-hook 'eca-chat-content-received-functions
              #'eca-redisplay-bench--start-turn)
    (add-hook 'eca-chat-content-received-functions
              #'eca-redisplay-bench--notification-counter)
    ;; Before opening the chats, so their timers get named.
    (eca-redisplay-bench--instrument)
    (eca-redisplay-bench--show (eca-redisplay-bench--open-chats session))
    (redisplay t)
    (with-temp-file go)
    (run-at-time
     eca-redisplay-bench-warmup nil
     (lambda ()
       (let ((cpu (float-time (get-internal-run-time)))
             (gcs gcs-done))
         (setq eca-redisplay-bench--measuring t)
         (run-at-time
          eca-redisplay-bench-seconds nil
          (lambda ()
            (eca-redisplay-bench--or-die
              (setq eca-redisplay-bench--measuring nil)
              (let ((result (eca-redisplay-bench--result
                             (- (float-time (get-internal-run-time)) cpu)
                             (- gcs-done gcs)
                             loaded)))
                (with-temp-file out
                  (let ((print-length nil) (print-level nil))
                    (prin1 result (current-buffer))))
                (eca-process-stop session)
                (kill-emacs 0))))))))))

;;;; Report

(defun eca-redisplay-bench--stats (values)
  "Return (MEAN MIN MAX) of VALUES."
  (list (/ (apply #'+ values) (float (length values)))
        (apply #'min values)
        (apply #'max values)))

(defun eca-redisplay-bench--rows (results key)
  "Return (NAME MEAN MIN MAX) rows of KEY over the RESULTS plists.
A name missing from a run counts as 0 there."
  (let ((names nil))
    (dolist (r results)
      (dolist (e (plist-get r key))
        (unless (member (car e) names)
          (push (car e) names))))
    (sort (mapcar (lambda (name)
                    (cons (format "%s" name)
                          (eca-redisplay-bench--stats
                           (mapcar (lambda (r)
                                     (or (cdr (assoc name (plist-get r key))) 0))
                                   results))))
                  names)
          (lambda (a b) (> (nth 1 a) (nth 1 b))))))

(defun eca-redisplay-bench--table (title rows &optional limit)
  "Return a markdown table titled TITLE of ROWS, at most LIMIT of them."
  (concat
   (format "| %-46s | %7s | %7s | %7s |\n" title "mean/s" "min" "max")
   (format "|%s|%s|%s|%s|\n" (make-string 48 ?-) "--------:" "--------:" "--------:")
   (mapconcat (lambda (row)
                (apply #'format "| %-46s | %7.1f | %7.1f | %7.1f |"
                       (truncate-string-to-width (car row) 46) (cdr row)))
              (seq-take rows (or limit 12))
              "\n")
   "\n"))

(defun eca-redisplay-bench-report (&rest files)
  "Print a report over the result FILES of several runs.
FILES default to the remaining command line arguments."
  (let* ((files (or files (prog1 command-line-args-left
                            (setq command-line-args-left nil))))
         (results (mapcar (lambda (file)
                            (with-temp-buffer
                              (insert-file-contents file)
                              (read (current-buffer))))
                          files))
         (settings (plist-get (car results) :settings))
         (total (mapcar (lambda (r) (apply #'+ (mapcar #'cdr (plist-get r :redisplays))))
                        results))
         (cpu (mapcar (lambda (r) (* 100 (plist-get r :cpu))) results))
         (callers (make-hash-table :test #'equal)))
    (dolist (r results)
      (dolist (e (plist-get r :swp-callers))
        (puthash (car e) (+ (cdr e) (gethash (car e) callers 0)) callers)))
    (princ
     (concat
      (format "%d runs of %ds: %d chats, %d streaming, %d shown, %d other windows, %d notifications/s in %d writes/s%s%s\n\n"
              (length results) (plist-get settings :seconds)
              (plist-get settings :chats) (plist-get settings :busy)
              eca-redisplay-bench-visible
              (or (plist-get settings :other-windows) 0)
              (plist-get settings :rate) (plist-get settings :writes)
              (if (plist-get settings :compiled) ", byte-compiled" ", NOT byte-compiled")
              (if (plist-get settings :loaded)
                  (format ", loaded: %s" (string-join (plist-get settings :loaded) " "))
                ""))
      (eca-redisplay-bench--table
       "redisplays by cause"
       (cons (cons "TOTAL" (eca-redisplay-bench--stats total))
             (eca-redisplay-bench--rows results :redisplays)))
      "\n"
      (eca-redisplay-bench--table
       "calls"
       (eca-redisplay-bench--rows results :calls) 20)
      "\n"
      (eca-redisplay-bench--table
       "set-window-parameter by parameter"
       (eca-redisplay-bench--rows results :swp-params))
      "\n"
      (apply #'format "CPU: %.0f%% of a core (min %.0f%%, max %.0f%%), "
             (eca-redisplay-bench--stats cpu))
      (format "GCs: %s\n\n"
              (mapconcat (lambda (r) (number-to-string (plist-get r :gcs)))
                         results " "))
      (format "set-window-parameter callers (1 call in %d sampled):\n"
              eca-redisplay-bench-swp-sample)
      (mapconcat (lambda (e) (format "  %5d  %s" (cdr e) (car e)))
                 (seq-take (eca-redisplay-bench--sorted callers) 8)
                 "\n")
      "\n"))))

(provide 'eca-redisplay-bench)
;;; eca-redisplay-bench.el ends here

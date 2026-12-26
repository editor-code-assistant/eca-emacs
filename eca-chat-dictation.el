;;; eca-chat-dictation.el --- ECA chat voice dictation -*- lexical-binding: t; -*-
;; Copyright (C) 2025 Eric Dallo
;;
;; SPDX-License-Identifier: Apache-2.0
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  Speak a prompt instead of typing it.  A recorder (ffmpeg by
;;  default) records the microphone, the ECA server transcribes the
;;  recording with the provider of the chat's model (`audio/transcribe')
;;  and the text goes into the prompt, unsent, to review first.
;;
;;  Chats offer it only when their model's provider is one the server
;;  says transcribes (`config/updated''s `chat.transcription.providers'):
;;  a button shows before the prompt's `>' then.  Press it, or
;;  `eca-chat-dictate''s key, to record; release it after holding, or
;;  press it again, to transcribe.
;;
;;; Code:

(require 'subr-x)
(require 'eca-util)
(require 'eca-api)

(declare-function eca-chat--refresh-prompt-prefix "eca-chat")
(declare-function eca-chat--point-at-prompt-field-p "eca-chat")
(declare-function eca-chat--transcription-available-p "eca-chat")
(declare-function eca-chat--model "eca-chat")
(declare-function eca-chat--get-last-buffer "eca-chat")
(declare-function eca-chat-open "eca-chat")

(defvar eca-chat--id)

;;;; Options

(defcustom eca-chat-dictation-enabled t
  "Whether chats show the dictation button when their model transcribes.
The button sits before the prompt's `>'.  `eca-chat-dictate' works
without it."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-dictation-symbol (string #x1F3A4)
  "The dictation button on graphic frames whose fonts draw it.
The default, 🎤, shows as an emoji, with the emoji font.  Symbols that
Unicode shows as text by default, like 🎙, get a text font instead,
when one has them.  Where no font draws it,
`eca-chat-dictation-symbol-tty' shows instead."
  :type 'string
  :group 'eca)

(defcustom eca-chat-dictation-symbol-tty "mic"
  "The dictation button on terminals, and where no font draws the symbol.
That's `eca-chat-dictation-symbol', on graphic frames."
  :type 'string
  :group 'eca)

(defcustom eca-chat-dictation-language nil
  "The language you dictate in, an ISO-639-1 code like \"en\".
Nil uses the server's `transcription.language' config, else the
provider detects it."
  :type '(choice (const :tag "Detect it" nil) string)
  :group 'eca)

(defcustom eca-chat-dictation-max-seconds 300
  "The longest dictation, in seconds: the recording is transcribed then."
  :type 'integer
  :group 'eca)

(defcustom eca-chat-dictation-hold-delay 0.7
  "Seconds within which a held key or button counts as held, not tapped.
Holding `eca-chat-dictate''s key records until you release it, a tap
records until you press it again.  Emacs sees no key releases, only
the key repeating while held, so this must exceed your system's delay
before keys repeat."
  :type 'number
  :group 'eca)

(defcustom eca-chat-dictation-release-delay 0.25
  "Seconds the held key may not repeat before it counts as released."
  :type 'number
  :group 'eca)

(defcustom eca-chat-dictation-record-command nil
  "How to record the microphone, or nil to find a recorder.
Nil records with ffmpeg, else sox's rec, else arecord.  A function
gets the WAV file to write and returns the command, a list of the
program and its arguments.  It must record 16 kHz mono 16-bit PCM and
stop when interrupted, or when sent \"q\" for ffmpeg."
  :type '(choice (const :tag "Find a recorder" nil) function)
  :group 'eca)

(defcustom eca-chat-dictation-ffmpeg-input nil
  "The input format and device ffmpeg records from, as (FORMAT . DEVICE).
Nil picks the default microphone: pulse or alsa \"default\" on
GNU/Linux, avfoundation \":default\" on macOS and the first dshow
audio device on Windows.  E.g. (\"dshow\" . \"audio=Microphone\")."
  :type '(choice (const :tag "Default microphone" nil)
                 (cons (string :tag "Format") (string :tag "Device")))
  :group 'eca)

(defface eca-chat-dictation-face
  '((t :inherit eca-chat-option-key-face))
  "Face of the dictation button."
  :group 'eca)

(defface eca-chat-dictation-recording-face
  '((t :inherit error :weight bold))
  "Face of the dictation button while recording."
  :group 'eca)

;;;; State

(defvar-local eca-chat--dictation-state nil
  "The chat's dictation: nil, `recording' or `transcribing'.")

(defvar-local eca-chat--dictation-process nil
  "The recorder of the chat's dictation.")

(defvar-local eca-chat--dictation-file nil
  "The WAV file the chat's dictation records to.")

(defvar-local eca-chat--dictation-start nil
  "When the chat's dictation started recording, a float time.")

(defvar-local eca-chat--dictation-timer nil
  "The timer showing how long the chat's dictation records.")

(defvar-local eca-chat--dictation-request 0
  "The chat's last transcription request, to ignore stale answers.")

(defvar-local eca-chat--dictation-mouse-down nil
  "When pressing the button started the recording, a float time.")

(defvar eca-chat--dictation-hold nil
  "The dictation whose key may be held: a plist of `:buffer', `:phase'.
`:phase' is `pending' until the key repeats, then `holding'; `:timer'
ends it and `:exit' drops the key's transient map.")

(defvar eca-chat--dictation-ffmpeg-devices 'unknown
  "The input devices ffmpeg has, as found once.")

;;;; The button

(defvar eca-chat-dictation-button-map
  (let ((map (make-sparse-keymap)))
    (define-key map [down-mouse-1] #'eca-chat-dictation-mouse-down)
    (define-key map [mouse-1] #'eca-chat-dictation-mouse-up)
    (define-key map [drag-mouse-1] #'eca-chat-dictation-mouse-up)
    map)
  "Keymap of the dictation button: press to record, release to transcribe.")

(defun eca-chat--dictation-joins-p (char)
  "Whether CHAR joins the character before it, needing no glyph of its own.
Marks and format characters do, like variation selectors and ZWJ."
  (memq (get-char-code-property char 'general-category) '(Mn Me Cf)))

(defun eca-chat--dictation-font-draws-p (font string)
  "Whether FONT, a font object, has a real glyph for each char of STRING.
Not .notdef, glyph 0, nor one without width; nor are the boxes of a
font like LastResort, which macOS draws the characters no font has
with.  Characters joining the one before them need none."
  (and (not (string-match-p "last ?resort"
                            (downcase (format "%s" (font-get font :family)))))
       (let ((glyphs (ignore-errors
                       (font-get-glyphs font 0 (length string) string))))
         (and (vectorp glyphs)
              (seq-every-p
               (lambda (index)
                 (or (eca-chat--dictation-joins-p (aref string index))
                     ;; [FROM TO CHAR CODE WIDTH ...], or nil.
                     (when-let* ((glyph (aref glyphs index)))
                       (and (> (aref glyph 3) 0) (> (aref glyph 4) 0)))))
               (number-sequence 0 (1- (length string))))))))

(defun eca-chat--dictation-draws-p (string)
  "Whether the selected frame draws STRING, in its faces, with real glyphs.
Each character but ASCII ones, which always are, needs one of the font
Emacs picks for it, see `eca-chat--dictation-font-draws-p'."
  (seq-every-p
   (lambda (index)
     (let ((char (aref string index)))
       (or (< char 128)
           (eca-chat--dictation-joins-p char)
           (when-let* ((font (ignore-errors (font-at index nil string))))
             (eca-chat--dictation-font-draws-p font (string char))))))
   (number-sequence 0 (1- (length string)))))

(defun eca-chat--dictation-displayable (symbol fallback face)
  "SYMBOL in FACE where the selected frame draws it, else FALLBACK."
  (let ((text (propertize symbol 'face face)))
    (if (and (display-graphic-p)
             (not (string-empty-p symbol))
             (eca-chat--dictation-draws-p text))
        text
      (propertize fallback 'face face))))

(defun eca-chat--dictation-elapsed ()
  "How long the dictation has been recording, as M:SS."
  (let ((seconds (floor (- (float-time) (or eca-chat--dictation-start (float-time))))))
    (format "%d:%02d" (/ seconds 60) (% seconds 60))))

(defun eca-chat--dictation-key ()
  "The key of `eca-chat-dictate', or how to run it."
  (if-let* ((keys (where-is-internal #'eca-chat-dictate nil t)))
      (key-description keys)
    "M-x eca-chat-dictate"))

(defun eca-chat--dictation-button ()
  "The dictation button and a space, or nil when it doesn't show.
It goes before the prompt's `>', see `eca-chat--refresh-prompt-prefix',
which shows it as it is now."
  (when (or eca-chat--dictation-state
            (and eca-chat-dictation-enabled
                 (eca-chat--transcription-available-p)))
    (concat
     (propertize (pcase eca-chat--dictation-state
                   ('recording (propertize (concat "● " (eca-chat--dictation-elapsed))
                                           'face 'eca-chat-dictation-recording-face))
                   ('transcribing (eca-chat--dictation-displayable "⏳" "..." 'shadow))
                   (_ (eca-chat--dictation-displayable eca-chat-dictation-symbol
                                                       eca-chat-dictation-symbol-tty
                                                       'eca-chat-dictation-face)))
                 'mouse-face 'highlight
                 'pointer 'hand
                 'keymap eca-chat-dictation-button-map
                 'help-echo (pcase eca-chat--dictation-state
                              ('recording "Recording: click, or release after holding, to transcribe; C-g cancels")
                              ('transcribing "Transcribing the recording")
                              (_ (format "Dictate: click to record and again to transcribe, or hold to talk (%s)"
                                         (eca-chat--dictation-key)))))
     " ")))

;;;; Recording

(defun eca-chat--dictation-ffmpeg-devices ()
  "The input devices ffmpeg has, e.g. (\"alsa\" \"pulse\"), found once."
  (when (eq eca-chat--dictation-ffmpeg-devices 'unknown)
    (setq eca-chat--dictation-ffmpeg-devices
          (with-temp-buffer
            (when (eq 0 (ignore-errors (call-process "ffmpeg" nil t nil "-hide_banner" "-devices")))
              (goto-char (point-min))
              (let (devices)
                (while (re-search-forward "^ *DE? +\\([[:alnum:]_,]+\\) " nil t)
                  (push (match-string 1) devices))
                devices)))))
  eca-chat--dictation-ffmpeg-devices)

(defun eca-chat--dictation-dshow-device ()
  "The first audio device ffmpeg lists on Windows, or nil."
  (with-temp-buffer
    (ignore-errors
      (call-process "ffmpeg" nil t nil "-hide_banner" "-list_devices" "true" "-f" "dshow" "-i" "dummy"))
    (goto-char (point-min))
    (cond
     ((re-search-forward "\"\\([^\"]+\\)\" (audio)" nil t) (match-string 1))
     ((and (re-search-forward "DirectShow audio devices" nil t)
           (re-search-forward "\"\\([^\"]+\\)\"" nil t))
      (match-string 1)))))

(defun eca-chat--dictation-ffmpeg-input ()
  "The (FORMAT . DEVICE) ffmpeg records from."
  (or eca-chat-dictation-ffmpeg-input
      (pcase system-type
        ('darwin '("avfoundation" . ":default"))
        ('windows-nt
         (cons "dshow"
               (concat "audio="
                       (or (eca-chat--dictation-dshow-device)
                           (user-error (eca-error "Found no microphone for ffmpeg: set `eca-chat-dictation-ffmpeg-input'"))))))
        (_ (if (and (member "pulse" (eca-chat--dictation-ffmpeg-devices))
                    (or (executable-find "pactl") (executable-find "pulseaudio")
                        (executable-find "pipewire-pulse")))
               '("pulse" . "default")
             '("alsa" . "default"))))))

(defun eca-chat--dictation-command (file)
  "The command recording the microphone into the WAV FILE."
  (if eca-chat-dictation-record-command
      (funcall eca-chat-dictation-record-command file)
    (let ((seconds (number-to-string eca-chat-dictation-max-seconds)))
      (cond
       ((executable-find "ffmpeg")
        (let ((input (eca-chat--dictation-ffmpeg-input)))
          (list "ffmpeg" "-hide_banner" "-loglevel" "error"
                "-f" (car input) "-i" (cdr input) "-t" seconds
                "-ac" "1" "-ar" "16000" "-c:a" "pcm_s16le" "-y" file)))
       ((and (not (eq system-type 'windows-nt)) (executable-find "rec"))
        (list "rec" "-q" "-c" "1" "-r" "16000" "-b" "16" file "trim" "0" seconds))
       ((executable-find "arecord")
        (list "arecord" "-q" "-f" "S16_LE" "-r" "16000" "-c" "1" "-t" "wav" "-d" seconds file))
       (t (user-error (eca-error "Dictation needs ffmpeg, sox or arecord to record: install one, or set `eca-chat-dictation-record-command'")))))))

(defun eca-chat--dictation-process-output (process)
  "The last line PROCESS printed, or nil."
  (when-let* ((buffer (process-buffer process))
              ((buffer-live-p buffer)))
    (with-current-buffer buffer
      (car (last (split-string (buffer-string) "\n" t "[ \t\r]+"))))))

(defun eca-chat--dictation-has-audio-p (file)
  "Whether the WAV FILE has more than its header."
  (and file
       (file-exists-p file)
       (> (or (file-attribute-size (file-attributes file)) 0) 1024)))

(defun eca-chat--dictation-recording-buffer ()
  "The chat buffer recording a dictation, or nil."
  (seq-find (lambda (buffer)
              (eq 'recording (buffer-local-value 'eca-chat--dictation-state buffer)))
            (buffer-list)))

(define-minor-mode eca-chat-dictation-recording-mode
  "Active in a chat while it records a dictation.
\\<eca-chat-dictation-recording-mode-map>\\[eca-chat-dictation-stop] \
transcribes the recording, \\[eca-chat-dictation-cancel] cancels it."
  :lighter nil
  :keymap (let ((map (make-sparse-keymap)))
            (define-key map (kbd "RET") #'eca-chat-dictation-stop)
            (define-key map (kbd "<return>") #'eca-chat-dictation-stop)
            (define-key map (kbd "C-g") #'eca-chat-dictation-cancel)
            map))

(defun eca-chat--dictation-start ()
  "Start recording a dictation for the current chat."
  (unless (eca-chat--transcription-available-p)
    (user-error (eca-error "The chat's model can't transcribe audio: pick one whose provider can, e.g. OpenAI's")))
  (when-let* ((other (eca-chat--dictation-recording-buffer)))
    (with-current-buffer other
      (eca-chat--dictation-cancel-quietly)))
  (let* ((buffer (current-buffer))
         (file (make-temp-file "eca-dictation-" nil ".wav"))
         (command (condition-case err
                      (eca-chat--dictation-command file)
                    (error (delete-file file)
                           (signal (car err) (cdr err)))))
         (output (generate-new-buffer " *eca-dictation*"))
         (process (condition-case err
                      ;; A local directory: a TRAMP chat records here too.
                      (let ((default-directory temporary-file-directory))
                        (make-process :name "eca-dictation"
                                      :command command
                                      :buffer output
                                      :connection-type 'pipe
                                      :noquery t
                                      :sentinel #'eca-chat--dictation-sentinel))
                    (error (delete-file file)
                           (kill-buffer output)
                           ;; "%s": the command and error aren't a format.
                           (user-error "%s" (eca-error "Could not start the recorder %s: %s"
                                                       (car command) (error-message-string err)))))))
    (process-put process 'eca-chat-buffer buffer)
    (process-put process 'eca-file file)
    (process-put process 'eca-stop (if (string= "ffmpeg" (file-name-base (car command))) 'quit 'interrupt))
    (setq-local eca-chat--dictation-state 'recording)
    (setq-local eca-chat--dictation-process process)
    (setq-local eca-chat--dictation-file file)
    (setq-local eca-chat--dictation-start (float-time))
    (eca-chat-dictation-recording-mode 1)
    (add-hook 'kill-buffer-hook #'eca-chat--dictation-cancel-quietly nil t)
    (let ((timer (list nil)))
      (setcar timer (run-with-timer 1 1 (lambda () (eca-chat--dictation-tick buffer (car timer)))))
      (setq-local eca-chat--dictation-timer (car timer)))
    (eca-chat--refresh-prompt-prefix)
    (eca-info "Recording: %s or RET transcribes, C-g cancels" (eca-chat--dictation-key))))

(defun eca-chat--dictation-tick (buffer timer)
  "Show how long BUFFER's dictation records, every second of TIMER."
  (if (and (buffer-live-p buffer)
           (eq 'recording (buffer-local-value 'eca-chat--dictation-state buffer)))
      (with-current-buffer buffer
        (eca-chat--refresh-prompt-prefix))
    (cancel-timer timer)))

(defun eca-chat--dictation-stop-recorder (process)
  "Ask the recorder PROCESS to stop, writing its file; kill it if it won't."
  (when (process-live-p process)
    (if (eq 'quit (process-get process 'eca-stop))
        (process-send-string process "q")
      (interrupt-process process))
    (run-with-timer 3 nil (lambda ()
                            (when (process-live-p process)
                              (kill-process process))))))

(defun eca-chat--dictation-sentinel (process _event)
  "Transcribe or drop the recording once its recorder PROCESS exits."
  (unless (process-live-p process)
    (let ((buffer (process-get process 'eca-chat-buffer))
          (intent (process-get process 'eca-intent))
          (output (eca-chat--dictation-process-output process)))
      (when (buffer-live-p (process-buffer process))
        (kill-buffer (process-buffer process)))
      (if (eq intent 'cancel)
          ;; Dropped again now that it exited: a recorder killed while
          ;; it opened its file could write it after the cancel deleted it.
          (let ((file (process-get process 'eca-file)))
            (when (and file (file-exists-p file))
              (delete-file file)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (when (eq process eca-chat--dictation-process)
              (setq-local eca-chat--dictation-process nil)
              (cond
               ((eca-chat--dictation-has-audio-p eca-chat--dictation-file)
                (unless intent
                  (eca-info "Reached the %s seconds dictation limit: transcribing" eca-chat-dictation-max-seconds))
                (eca-chat--dictation-transcribe))
               (t
                (eca-chat--dictation-reset)
                (eca-error "Nothing was recorded%s" (if output (concat ": " output) "")))))))))))

;;;; Transcribing

(defun eca-chat--dictation-base64 (file)
  "The contents of FILE, base64-encoded on one line."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (base64-encode-region (point-min) (point-max) t)
    (buffer-string)))

(defun eca-chat--dictation-params (file)
  "The `audio/transcribe' params of the WAV FILE for the current chat."
  (append (list :audio (eca-chat--dictation-base64 file)
                :mimeType "audio/wav")
          (when eca-chat--id (list :chatId eca-chat--id))
          (when-let* ((model (eca-chat--model))) (list :model model))
          (when eca-chat-dictation-language (list :language eca-chat-dictation-language))))

(defun eca-chat--dictation-transcribe ()
  "Send the current chat's recording to the server to transcribe."
  (let ((buffer (current-buffer))
        (file eca-chat--dictation-file)
        (request (setq-local eca-chat--dictation-request (1+ eca-chat--dictation-request))))
    (eca-chat--dictation-end-hold)
    (eca-chat--dictation-cancel-timer)
    (when (bound-and-true-p eca-chat-dictation-recording-mode)
      (eca-chat-dictation-recording-mode -1))
    (setq-local eca-chat--dictation-state 'transcribing)
    (eca-chat--refresh-prompt-prefix)
    (condition-case err
        (eca-api-request-async
         (eca-session)
         :method "audio/transcribe"
         :params (eca-chat--dictation-params file)
         :success-callback (lambda (result) (eca-chat--dictation-done buffer request result nil))
         :error-callback (lambda (error) (eca-chat--dictation-done buffer request nil error)))
      (error
       (eca-chat--dictation-reset)
       (eca-error "Could not transcribe: %s" (error-message-string err))))
    ;; Sent: the recording isn't needed anymore.
    (when (and file (file-exists-p file))
      (delete-file file))
    (setq-local eca-chat--dictation-file nil)))

(defun eca-chat--dictation-error-message (error)
  "The message of the server's ERROR."
  (or (and (listp error) (plist-get error :message))
      (format "%s" error)))

(defun eca-chat--dictation-done (buffer request result error)
  "Put RESULT's text in BUFFER's prompt, or show ERROR, for REQUEST."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (eq 'transcribing eca-chat--dictation-state)
                 (eq request eca-chat--dictation-request))
        (eca-chat--dictation-reset)
        (let ((text (string-trim (or (plist-get result :text) ""))))
          (cond
           (error (eca-error "Transcription failed: %s" (eca-chat--dictation-error-message error)))
           ((string-empty-p text) (eca-warn "No speech was heard in the recording"))
           (t (eca-chat--dictation-insert text))))))))

(defun eca-chat--dictation-insert (text)
  "Put TEXT in the prompt, at point when it's there, else at its end.
A space separates it from a word before it.  It isn't sent."
  (let ((inhibit-read-only t)
        (insert-text (lambda ()
                       (unless (or (bolp) (memq (char-before) '(?\s ?\t ?\n)))
                         (insert " "))
                       (insert text))))
    (if (eca-chat--point-at-prompt-field-p)
        (funcall insert-text)
      (save-excursion
        (goto-char (point-max))
        (funcall insert-text)))))

;;;; Ending

(defun eca-chat--dictation-cancel-timer ()
  "Stop showing how long the dictation records."
  (when (timerp eca-chat--dictation-timer)
    (cancel-timer eca-chat--dictation-timer))
  (setq-local eca-chat--dictation-timer nil))

(defun eca-chat--dictation-reset ()
  "Back to no dictation in the current chat, dropping its recording."
  (eca-chat--dictation-end-hold)
  (eca-chat--dictation-cancel-timer)
  (when (and eca-chat--dictation-file (file-exists-p eca-chat--dictation-file))
    (delete-file eca-chat--dictation-file))
  (setq-local eca-chat--dictation-state nil)
  (setq-local eca-chat--dictation-process nil)
  (setq-local eca-chat--dictation-file nil)
  (setq-local eca-chat--dictation-start nil)
  (setq-local eca-chat--dictation-mouse-down nil)
  (when (bound-and-true-p eca-chat-dictation-recording-mode)
    (eca-chat-dictation-recording-mode -1))
  (remove-hook 'kill-buffer-hook #'eca-chat--dictation-cancel-quietly t)
  (eca-chat--refresh-prompt-prefix))

(defun eca-chat--dictation-cancel-quietly ()
  "Cancel the current chat's dictation, recording or transcribing."
  (when eca-chat--dictation-state
    (let ((process eca-chat--dictation-process))
      (setq-local eca-chat--dictation-request (1+ eca-chat--dictation-request))
      (eca-chat--dictation-reset)
      (when (process-live-p process)
        (process-put process 'eca-intent 'cancel)
        ;; Not `delete-process', which forgets it at once: its sentinel
        ;; must run once it really exited, to drop what it wrote.
        (kill-process process)))))

(defun eca-chat--dictation-finish ()
  "Stop the current chat's recording and transcribe it."
  (when (eq 'recording eca-chat--dictation-state)
    (let ((process eca-chat--dictation-process))
      (eca-chat--dictation-end-hold)
      (eca-chat--dictation-cancel-timer)
      (when (bound-and-true-p eca-chat-dictation-recording-mode)
        (eca-chat-dictation-recording-mode -1))
      (setq-local eca-chat--dictation-state 'transcribing)
      (eca-chat--refresh-prompt-prefix)
      (if (process-live-p process)
          (progn
            (process-put process 'eca-intent 'transcribe)
            (eca-chat--dictation-stop-recorder process))
        (eca-chat--dictation-transcribe)))))

;;;; Holding a key

(defun eca-chat--dictation-end-hold ()
  "Stop telling whether the dictation key is held."
  (when-let* ((hold eca-chat--dictation-hold))
    (setq eca-chat--dictation-hold nil)
    (when (timerp (plist-get hold :timer))
      (cancel-timer (plist-get hold :timer)))
    (when (functionp (plist-get hold :exit))
      (funcall (plist-get hold :exit)))))

(defun eca-chat--dictation-watch-hold (buffer key)
  "Tell a hold of KEY, which started BUFFER's recording, from a tap.
A key repeats while held: KEY repeating within
`eca-chat-dictation-hold-delay' is a hold, transcribed once it stops
repeating; else a tap, recording until the command runs again."
  (let ((map (make-sparse-keymap)))
    (define-key map (vector key) #'eca-chat--dictation-key-repeat)
    (setq eca-chat--dictation-hold
          (list :buffer buffer
                :phase 'pending
                :timer (run-with-timer eca-chat-dictation-hold-delay nil #'eca-chat--dictation-tapped)
                :exit (set-transient-map map (lambda () (and eca-chat--dictation-hold t)))))))

(defun eca-chat--dictation-key-repeat ()
  "The dictation key repeated, held: record until it stops repeating."
  (interactive)
  (when-let* ((hold eca-chat--dictation-hold))
    (when (timerp (plist-get hold :timer))
      (cancel-timer (plist-get hold :timer)))
    (setq eca-chat--dictation-hold
          (plist-put (plist-put hold :phase 'holding)
                     :timer (run-with-timer eca-chat-dictation-release-delay nil
                                            #'eca-chat--dictation-released)))))

(defun eca-chat--dictation-tapped ()
  "The dictation key didn't repeat: tapped, it records until run again."
  (when (eq 'pending (plist-get eca-chat--dictation-hold :phase))
    (eca-chat--dictation-end-hold)))

(defun eca-chat--dictation-released ()
  "The held dictation key stopped repeating: transcribe the recording."
  (when-let* ((buffer (plist-get eca-chat--dictation-hold :buffer)))
    (eca-chat--dictation-end-hold)
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (eca-chat--dictation-finish)))))

;;;; Commands

(defun eca-chat--dictation-target-buffer ()
  "The chat buffer to dictate to: the current one, else the last one."
  (if (derived-mode-p 'eca-chat-mode)
      (current-buffer)
    (let ((session (eca-session)))
      (eca-assert-session-running session)
      (eca-chat-open session)
      (or (eca-chat--get-last-buffer session)
          (user-error (eca-error "No chat to dictate to"))))))

;;;###autoload
(defun eca-chat-dictate ()
  "Dictate the prompt: speak, and what you said goes into the prompt.
Tap to record and again to transcribe, or hold to talk: the
recording is transcribed once you release the key.  While it records,
RET transcribes and \\[keyboard-quit] cancels.  The ECA server
transcribes with the provider of the chat's model, when it can; the
dictation button shows then.  The text isn't sent: review it first."
  (interactive)
  (let ((by-key (eq real-this-command 'eca-chat-dictate))
        (key last-command-event))
    (with-current-buffer (eca-chat--dictation-target-buffer)
      (pcase eca-chat--dictation-state
        ('recording (eca-chat--dictation-finish))
        ('transcribing (eca-info "Still transcribing the last recording"))
        (_ (eca-chat--dictation-start)
           (when by-key
             (eca-chat--dictation-watch-hold (current-buffer) key)))))))

(defun eca-chat-dictation-stop ()
  "Stop the chat's dictation and transcribe it into the prompt."
  (interactive)
  (eca-chat--dictation-finish))

(defun eca-chat-dictation-cancel ()
  "Cancel the chat's dictation: nothing is transcribed."
  (interactive)
  (when eca-chat--dictation-state
    (eca-chat--dictation-cancel-quietly)
    (eca-info "Dictation cancelled")))

(defun eca-chat--dictation-event-buffer (event)
  "The chat buffer EVENT clicked in."
  (window-buffer (posn-window (event-start event))))

(defun eca-chat-dictation-mouse-down (event)
  "Pressing the dictation button at EVENT records: release to transcribe."
  (interactive "e")
  (with-current-buffer (eca-chat--dictation-event-buffer event)
    (unless eca-chat--dictation-state
      (eca-chat--dictation-start)
      (setq-local eca-chat--dictation-mouse-down (float-time)))))

(defun eca-chat-dictation-mouse-up (event)
  "Releasing the dictation button at EVENT, after holding it, transcribes.
A short click keeps recording, until the next click."
  (interactive "e")
  (with-current-buffer (eca-chat--dictation-event-buffer event)
    (let ((down eca-chat--dictation-mouse-down))
      (setq-local eca-chat--dictation-mouse-down nil)
      (when (and (eq 'recording eca-chat--dictation-state)
                 (or (null down)
                     (>= (- (float-time) down) eca-chat-dictation-hold-delay)))
        (eca-chat--dictation-finish)))))

(provide 'eca-chat-dictation)
;;; eca-chat-dictation.el ends here

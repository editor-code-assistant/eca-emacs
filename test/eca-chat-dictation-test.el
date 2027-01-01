;;; eca-chat-dictation-test.el --- Tests for eca-chat-dictation -*- lexical-binding: t; -*-
;;; Commentary:
;; Voice dictation: the button before the prompt's `>', recording with a
;; recorder, transcribing through the server into the prompt, and
;; telling a held key or button from a tap.
;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'eca-chat)

(defun eca-chat-dictation-test--wav ()
  "A WAV-like file, longer than a WAV header."
  (let ((file (make-temp-file "eca-dictation-test-" nil ".wav")))
    (let ((coding-system-for-write 'no-conversion))
      (with-temp-file file
        (set-buffer-multibyte nil)
        (insert "RIFF" (make-string 4096 ?a))))
    file))

(defun eca-chat-dictation-test--chat ()
  "A chat buffer with its prompt, whose model transcribes.
The session its `eca-session' gives says openai transcribes."
  (let ((buffer (generate-new-buffer " *eca-dictation-test*")))
    (with-current-buffer buffer
      (insert "\n")
      (setq major-mode 'eca-chat-mode)
      (setq-local eca-chat--id "chat-1")
      (setq-local eca-chat--selected-model "openai/gpt-5")
      (eca-chat--insert-prompt-string))
    buffer))

(defun eca-chat-dictation-test--prefix (buffer)
  "What BUFFER shows before its prompt, the prompt field's before-string."
  (with-current-buffer buffer
    (overlay-get (eca-chat--prompt-field-ov) 'before-string)))

(defun eca-chat-dictation-test--button (buffer)
  "The dictation button BUFFER shows before its prompt's `>', or nil."
  (let ((prefix (eca-chat-dictation-test--prefix buffer)))
    (when (> (length prefix) (length eca-chat-prompt-prefix))
      ;; The button, a space, then the prompt's prefix.
      (substring prefix 0 (- (length prefix) (length eca-chat-prompt-prefix) 1)))))

(defun eca-chat-dictation-test--prompt (buffer)
  "The text of BUFFER's prompt."
  (with-current-buffer buffer
    (buffer-substring-no-properties (eca-chat--prompt-field-start-point) (point-max))))

(defun eca-chat-dictation-test--recorder (source &optional seconds)
  "A record command copying SOURCE to its file, then waiting SECONDS."
  (lambda (file)
    (list (expand-file-name invocation-name invocation-directory)
          "--batch" "-Q" "--eval"
          (format "(progn (copy-file %S %S t) (sleep-for %s))" source file (or seconds 0)))))

(defun eca-chat-dictation-test--await (pred &optional seconds)
  "Wait until PRED holds, SECONDS at most; return what it gives."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun eca-chat-dictation-test--request ()
  "The args of the first `audio/transcribe' request, as a plist."
  (cdr (spy-calls-args-for 'eca-api-request-async 0)))

(defun eca-chat-dictation-test--event (type buffer)
  "A mouse event of TYPE in BUFFER, shown in the selected window."
  (set-window-buffer (selected-window) buffer)
  (list type (list (selected-window) 1 '(0 . 0) 0)))

(defun eca-chat-dictation-test--fonts (fonts)
  "Fake a graphic frame whose fonts are FONTS.
Each of FONTS is (FAMILY CHARS CODE WIDTH): it says it has the CHARS,
a string, with glyphs CODE, WIDTH wide, or none when CODE is nil.
Emacs draws a character with the first of FONTS having it."
  (spy-on 'display-graphic-p :and-return-value t)
  (spy-on 'font-at :and-call-fake
          (lambda (index &optional _window string)
            (let ((char (aref string index)))
              (when-let* ((font (seq-find (lambda (font) (seq-contains-p (nth 1 font) char))
                                          fonts)))
                (font-spec :family (car font))))))
  (spy-on 'font-get-glyphs :and-call-fake
          (lambda (font from to string)
            (pcase-let ((`(,_ ,chars ,code ,width)
                         (assoc (format "%s" (font-get font :family)) fonts)))
              (vconcat
               (mapcar (lambda (index)
                         (let ((char (aref string index)))
                           (when (and code (seq-contains-p chars char))
                             (vector index index char code width 0 width 14 4 nil))))
                       (number-sequence from (1- to))))))))

(describe "eca chat dictation"
  (let (buffer wav session)
    (before-each
      (setq wav (eca-chat-dictation-test--wav))
      (setq session (make-eca--session :id "session-1" :transcription-providers '("openai")))
      (spy-on 'eca-session :and-return-value session)
      (spy-on 'eca-api-request-async)
      (spy-on 'eca-info)
      (spy-on 'eca-warn)
      (spy-on 'eca-error :and-call-fake (lambda (&rest args) (apply #'format args)))
      (setq buffer (eca-chat-dictation-test--chat)))

    (after-each
      (setq eca-chat-dictation-record-command nil)
      (when (buffer-live-p buffer)
        (kill-buffer buffer))
      (eca-chat--dictation-end-hold)
      (when (file-exists-p wav)
        (delete-file wav)))

    (describe "the button"
      (it "shows before the prompt's > while the chat's model transcribes"
        (expect (substring-no-properties (eca-chat-dictation-test--prefix buffer))
                :to-equal (concat "mic " eca-chat-prompt-prefix))
        (let ((button (eca-chat-dictation-test--button buffer)))
          (expect button :to-equal "mic")
          (expect (get-text-property 0 'keymap button) :to-be eca-chat-dictation-button-map))
        ;; It isn't buffer text: the prompt stays empty, the context line `@'.
        (expect (eca-chat-dictation-test--prompt buffer) :to-equal "")
        (with-current-buffer buffer
          (let ((ov (eca-chat--prompt-context-field-ov)))
            (expect (buffer-substring-no-properties (overlay-start ov) (overlay-end ov))
                    :to-equal "@")
            (expect (overlay-get ov 'after-string) :to-be nil))))

      (it "stays before the question prefix while the prompt answers a question"
        (with-current-buffer buffer
          (eca-chat--set-question-prompt-prefix t))
        (expect (substring-no-properties (eca-chat-dictation-test--prefix buffer))
                :to-equal (concat "mic " eca-chat-prompt-prefix-question))
        (with-current-buffer buffer
          (eca-chat--set-question-prompt-prefix nil)
          (setq-local eca-chat--dictation-state 'recording)
          (setq-local eca-chat--dictation-start (float-time))
          (eca-chat--refresh-prompt-prefix))
        (expect (substring-no-properties (eca-chat-dictation-test--prefix buffer))
                :to-equal (concat "● 0:00 " eca-chat-prompt-prefix)))

      (it "hides when the chat's model can't transcribe, or dictation is off"
        (with-current-buffer buffer
          (setq-local eca-chat--selected-model "github-copilot/gpt-5")
          (eca-chat--refresh-prompt-prefix))
        (expect (eca-chat-dictation-test--button buffer) :to-be nil)
        (expect (substring-no-properties (eca-chat-dictation-test--prefix buffer))
                :to-equal eca-chat-prompt-prefix)
        (with-current-buffer buffer
          (setq-local eca-chat--selected-model "openai/gpt-5")
          (eca-chat--refresh-prompt-prefix))
        (expect (eca-chat-dictation-test--button buffer) :to-equal "mic")
        (with-current-buffer buffer
          (let ((eca-chat-dictation-enabled nil))
            (eca-chat--refresh-prompt-prefix)))
        (expect (eca-chat-dictation-test--button buffer) :to-be nil))

      (it "shows its symbol, the microphone emoji, on graphic frames whose fonts draw it"
        (eca-chat-dictation-test--fonts '(("Menlo" "●" 7 9)
                                          ("Apple Color Emoji" "\N{MICROPHONE}⏳" 7 20)))
        (with-current-buffer buffer
          (eca-chat--refresh-prompt-prefix))
        (let ((button (eca-chat-dictation-test--button buffer)))
          (expect button :to-equal "\N{MICROPHONE}")
          (expect (get-text-property 0 'face button) :to-be 'eca-chat-dictation-face)
          (expect (get-text-property 0 'keymap button) :to-be eca-chat-dictation-button-map))
        ;; A variation selector joins the symbol: no font needs a glyph for it.
        (let ((eca-chat-dictation-symbol "\N{MICROPHONE}\N{VARIATION SELECTOR-16}"))
          (with-current-buffer buffer
            (eca-chat--refresh-prompt-prefix))
          (expect (eca-chat-dictation-test--button buffer) :to-equal eca-chat-dictation-symbol)))

      (it "shows `eca-chat-dictation-symbol-tty' when no font really draws its symbol"
        (dolist (fonts '(nil                                       ; no font has it
                         (("Menlo" "\N{MICROPHONE}" nil 9))        ; it has no glyph
                         (("Menlo" "\N{MICROPHONE}" 0 9))          ; .notdef
                         (("Menlo" "\N{MICROPHONE}" 7 0))          ; no width
                         ((".LastResort" "\N{MICROPHONE}" 7 16))   ; macOS's boxes
                         (("Last Resort High-Efficiency" "\N{MICROPHONE}" 7 16))))
          (eca-chat-dictation-test--fonts fonts)
          (with-current-buffer buffer
            (eca-chat--refresh-prompt-prefix))
          (let ((button (eca-chat-dictation-test--button buffer)))
            (expect button :to-equal "mic")
            (expect (get-text-property 0 'face button) :to-be 'eca-chat-dictation-face)))
        ;; ASCII needs no font check.
        (let ((eca-chat-dictation-symbol "REC"))
          (with-current-buffer buffer
            (eca-chat--refresh-prompt-prefix))
          (expect (eca-chat-dictation-test--button buffer) :to-equal "REC")))

      (it "is pressed and released through its keymap, the > isn't"
        (with-current-buffer buffer
          (set-window-buffer (selected-window) buffer)
          (let* ((prefix (eca-chat-dictation-test--prefix buffer))
                 (pos (eca-chat--prompt-field-start-point))
                 (posn-at (lambda (index)
                            (list (selected-window) pos '(0 . 0) 0 (cons prefix index)
                                  pos '(0 . 0) nil '(0 . 0) '(1 . 1)))))
            (expect (key-binding [down-mouse-1] t nil (funcall posn-at 0))
                    :to-be 'eca-chat-dictation-mouse-down)
            (expect (key-binding [mouse-1] t nil (funcall posn-at 2))
                    :to-be 'eca-chat-dictation-mouse-up)
            (expect (key-binding [down-mouse-1] t nil (funcall posn-at (string-search ">" prefix)))
                    :not :to-be 'eca-chat-dictation-mouse-down))))

      (it "shows how long it records, then that it transcribes"
        (with-current-buffer buffer
          (setq-local eca-chat--dictation-state 'recording)
          (setq-local eca-chat--dictation-start (- (float-time) 65))
          (eca-chat--refresh-prompt-prefix))
        (let ((button (eca-chat-dictation-test--button buffer)))
          (expect button :to-equal "● 1:05")
          (expect (get-text-property 0 'face button)
                  :to-be 'eca-chat-dictation-recording-face))
        (with-current-buffer buffer
          (setq-local eca-chat--dictation-state 'transcribing)
          (eca-chat--refresh-prompt-prefix))
        (expect (eca-chat-dictation-test--button buffer) :to-equal "...")
        (eca-chat-dictation-test--fonts '(("Noto Color Emoji" "⏳" 394 19)))
        (with-current-buffer buffer
          (eca-chat--refresh-prompt-prefix))
        (let ((button (eca-chat-dictation-test--button buffer)))
          (expect button :to-equal "⏳")
          (expect (get-text-property 0 'face button) :to-be 'shadow))
        (eca-chat-dictation-test--fonts nil)
        (with-current-buffer buffer
          (eca-chat--refresh-prompt-prefix))
        (expect (eca-chat-dictation-test--button buffer) :to-equal "...")))

    (describe "dictating"
      (it "records, then transcribes the recording into the prompt, unsent"
        (setq eca-chat-dictation-record-command (eca-chat-dictation-test--recorder wav))
        (with-current-buffer buffer
          (eca-chat-dictate)
          (expect eca-chat--dictation-state :to-be 'recording)
          (expect eca-chat-dictation-recording-mode :to-be-truthy))
        ;; This recorder stops by itself, as at the length limit.
        (expect (eca-chat-dictation-test--await
                 (lambda () (spy-calls-any 'eca-api-request-async)))
                :to-be-truthy)
        (let* ((request (eca-chat-dictation-test--request))
               (params (plist-get request :params)))
          (expect (plist-get request :method) :to-equal "audio/transcribe")
          (expect (plist-get params :mimeType) :to-equal "audio/wav")
          (expect (plist-get params :chatId) :to-equal "chat-1")
          (expect (plist-get params :model) :to-equal "openai/gpt-5")
          (expect (plist-member params :language) :to-be nil)
          (expect (base64-decode-string (plist-get params :audio))
                  :to-equal (with-temp-buffer
                              (set-buffer-multibyte nil)
                              (insert-file-contents-literally wav)
                              (buffer-string)))
          (with-current-buffer buffer
            (expect eca-chat--dictation-state :to-be 'transcribing)
            (expect eca-chat--dictation-file :to-be nil))
          (spy-on 'eca-chat--key-pressed-return)
          (funcall (plist-get request :success-callback) '(:text " fix the login bug "))
          (expect (eca-chat-dictation-test--prompt buffer) :to-equal "fix the login bug")
          (expect 'eca-chat--key-pressed-return :not :to-have-been-called)
          (with-current-buffer buffer
            (expect eca-chat--dictation-state :to-be nil)
            (expect eca-chat-dictation-recording-mode :not :to-be-truthy))
          (expect (eca-chat-dictation-test--button buffer) :to-equal "mic")))

      (it "stops recording when asked and transcribes, the recorder told to stop"
        (assume (not (eq system-type 'windows-nt)) "Interrupting processes is POSIX only")
        (setq eca-chat-dictation-record-command (eca-chat-dictation-test--recorder wav 30))
        (with-current-buffer buffer
          (eca-chat-dictate)
          ;; Once the recorder wrote its file.
          (eca-chat-dictation-test--await
           (lambda () (eca-chat--dictation-has-audio-p eca-chat--dictation-file)))
          (eca-chat-dictation-stop)
          (expect eca-chat--dictation-state :to-be 'transcribing))
        (expect (eca-chat-dictation-test--await
                 (lambda () (spy-calls-any 'eca-api-request-async)))
                :to-be-truthy)
        (expect 'eca-info :not :to-have-been-called-with
                "Reached the %s seconds dictation limit: transcribing" 300))

      (it "puts the text at point in the prompt, after a space following a word"
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert "please")
          (eca-chat--dictation-insert "fix it")
          (expect (eca-chat-dictation-test--prompt buffer) :to-equal "please fix it")
          (expect (point) :to-equal (point-max))))

      (it "appends the text to the prompt when point is elsewhere, leaving point"
        (with-current-buffer buffer
          (goto-char (point-max))
          (insert "please")
          (goto-char (point-min))
          (eca-chat--dictation-insert "fix it")
          (expect (eca-chat-dictation-test--prompt buffer) :to-equal "please fix it")
          (expect (point) :to-equal (point-min))))

      (it "sends the language of `eca-chat-dictation-language'"
        (with-current-buffer buffer
          (let ((eca-chat-dictation-language "pt"))
            (expect (plist-get (eca-chat--dictation-params wav) :language) :to-equal "pt"))))

      (it "shows the server's error and drops the dictation"
        (with-current-buffer buffer
          (setq-local eca-chat--dictation-file wav)
          (eca-chat--dictation-transcribe))
        (funcall (plist-get (eca-chat-dictation-test--request) :error-callback)
                 '(:type "error" :message "Your anthropic login can't transcribe audio."))
        (expect 'eca-error :to-have-been-called-with
                "Transcription failed: %s" "Your anthropic login can't transcribe audio.")
        (expect (eca-chat-dictation-test--prompt buffer) :to-equal "")
        (with-current-buffer buffer
          (expect eca-chat--dictation-state :to-be nil)))

      (it "warns when the recording had no speech"
        (with-current-buffer buffer
          (setq-local eca-chat--dictation-file wav)
          (eca-chat--dictation-transcribe))
        (funcall (plist-get (eca-chat-dictation-test--request) :success-callback) '(:text ""))
        (expect 'eca-warn :to-have-been-called-with "No speech was heard in the recording")
        (expect (eca-chat-dictation-test--prompt buffer) :to-equal ""))

      (it "ignores the answer of a cancelled transcription"
        (with-current-buffer buffer
          (setq-local eca-chat--dictation-file wav)
          (eca-chat--dictation-transcribe)
          (eca-chat-dictation-cancel))
        (funcall (plist-get (eca-chat-dictation-test--request) :success-callback) '(:text "too late"))
        (expect (eca-chat-dictation-test--prompt buffer) :to-equal ""))

      (it "drops a cancelled recording once its recorder exits"
        (setq eca-chat-dictation-record-command (eca-chat-dictation-test--recorder wav 30))
        (with-current-buffer buffer
          (eca-chat-dictate)
          (let ((file eca-chat--dictation-file))
            (eca-chat-dictation-cancel)
            (expect eca-chat--dictation-state :to-be nil)
            (expect (file-exists-p file) :to-be-truthy)
            ;; Simulate a final write before Emacs delivers the exit notification.
            (copy-file wav file t)
            (expect (eca-chat-dictation-test--await (lambda () (not (file-exists-p file))))
                    :to-be-truthy)
            (expect 'eca-api-request-async :not :to-have-been-called))))

      (it "keeps a new recording intact when cancel interrupts stop"
        (setq eca-chat-dictation-record-command (eca-chat-dictation-test--recorder wav 30))
        (spy-on 'eca-chat--dictation-stop-recorder)
        (with-current-buffer buffer
          (eca-chat-dictate)
          (let ((file eca-chat--dictation-file)
                next next-file)
            (expect (eca-chat-dictation-test--await (lambda () (eca-chat--dictation-has-audio-p file)))
                    :to-be-truthy)
            (eca-chat-dictation-stop)
            (eca-chat-dictation-cancel)
            (eca-chat-dictate)
            (setq next eca-chat--dictation-process
                  next-file eca-chat--dictation-file)
            (expect (eca-chat-dictation-test--await (lambda () (not (file-exists-p file))))
                    :to-be-truthy)
            (expect 'eca-api-request-async :not :to-have-been-called)
            (expect eca-chat--dictation-process :to-be next)
            (expect eca-chat--dictation-state :to-be 'recording)
            (expect (file-exists-p next-file) :to-be-truthy)
            (eca-chat-dictation-cancel)
            (expect (eca-chat-dictation-test--await (lambda () (not (file-exists-p next-file))))
                    :to-be-truthy))))

      (it "says nothing was recorded when the recorder wrote no audio"
        (setq eca-chat-dictation-record-command
              (lambda (_file)
                (list (expand-file-name invocation-name invocation-directory)
                      "--batch" "-Q" "--eval" "(princ \"no microphone\")")))
        (with-current-buffer buffer
          (eca-chat-dictate)
          (let ((file eca-chat--dictation-file))
            (expect (eca-chat-dictation-test--await (lambda () (null eca-chat--dictation-state)))
                    :to-be-truthy)
            (expect (file-exists-p file) :to-be nil)))
        (expect 'eca-error :to-have-been-called-with "Nothing was recorded%s" ": no microphone")
        (expect 'eca-api-request-async :not :to-have-been-called))

      (it "says when the recorder can't start, leaving nothing behind"
        (let ((buffers (buffer-list))
              file)
          (setq eca-chat-dictation-record-command
                (lambda (wav-file)
                  (setq file wav-file)
                  (list "eca-no-such-recorder-100%")))
          (let ((err-message (condition-case err
                                 (with-current-buffer buffer (eca-chat-dictate) nil)
                               (user-error (cadr err)))))
            (expect err-message :to-match
                    "\\`Could not start the recorder eca-no-such-recorder-100%: ")
            (expect (file-exists-p file) :to-be nil)
            (expect (cl-set-difference (buffer-list) buffers) :to-equal nil)
            (with-current-buffer buffer
              (expect eca-chat--dictation-state :to-be nil)))))

      (it "refuses when the chat's model can't transcribe"
        (with-current-buffer buffer
          (setq-local eca-chat--selected-model "github-copilot/gpt-5")
          (expect (eca-chat-dictate) :to-throw 'user-error))))

    (describe "holding the key"
      (before-each
        (setq eca-chat-dictation-record-command (eca-chat-dictation-test--recorder wav 30))
        (spy-on 'eca-chat--dictation-finish))

      (it "records while the key repeats, held, and transcribes once it stops"
        (let ((eca-chat-dictation-hold-delay 0.5)
              (eca-chat-dictation-release-delay 0.1))
          (with-current-buffer buffer
            (let ((real-this-command 'eca-chat-dictate)
                  (last-command-event ?\C-\s))
              (eca-chat-dictate))
            (expect (plist-get eca-chat--dictation-hold :phase) :to-be 'pending)
            (dotimes (_ 3)
              (eca-chat--dictation-key-repeat)
              (accept-process-output nil 0.03))
            (expect (plist-get eca-chat--dictation-hold :phase) :to-be 'holding)
            (expect 'eca-chat--dictation-finish :not :to-have-been-called)
            (expect (eca-chat-dictation-test--await
                     (lambda () (spy-calls-any 'eca-chat--dictation-finish)) 2)
                    :to-be-truthy)
            (expect eca-chat--dictation-hold :to-be nil))))

      (it "keeps recording after a tap, until run again"
        (let ((eca-chat-dictation-hold-delay 0.1))
          (with-current-buffer buffer
            (let ((real-this-command 'eca-chat-dictate)
                  (last-command-event ?\C-\s))
              (eca-chat-dictate))
            (expect (eca-chat-dictation-test--await (lambda () (null eca-chat--dictation-hold)) 2)
                    :to-be-truthy)
            (expect eca-chat--dictation-state :to-be 'recording)
            (eca-chat-dictate)
            (expect 'eca-chat--dictation-finish :to-have-been-called))))

      (it "doesn't watch the key when run with M-x"
        (with-current-buffer buffer
          (let ((real-this-command 'execute-extended-command)
                (last-command-event ?\r))
            (eca-chat-dictate))
          (expect eca-chat--dictation-hold :to-be nil)
          (expect eca-chat--dictation-state :to-be 'recording))))

    (describe "the mouse"
      (before-each
        (setq eca-chat-dictation-record-command (eca-chat-dictation-test--recorder wav 30))
        (spy-on 'eca-chat--dictation-finish))

      (it "records on a click, and transcribes on the next one"
        (eca-chat-dictation-mouse-down (eca-chat-dictation-test--event 'down-mouse-1 buffer))
        (eca-chat-dictation-mouse-up (eca-chat-dictation-test--event 'mouse-1 buffer))
        (expect (buffer-local-value 'eca-chat--dictation-state buffer) :to-be 'recording)
        (expect 'eca-chat--dictation-finish :not :to-have-been-called)
        (eca-chat-dictation-mouse-down (eca-chat-dictation-test--event 'down-mouse-1 buffer))
        (eca-chat-dictation-mouse-up (eca-chat-dictation-test--event 'mouse-1 buffer))
        (expect 'eca-chat--dictation-finish :to-have-been-called))

      (it "records while the button is held, and transcribes on its release"
        (eca-chat-dictation-mouse-down (eca-chat-dictation-test--event 'down-mouse-1 buffer))
        (with-current-buffer buffer
          (setq-local eca-chat--dictation-mouse-down (- (float-time) 1)))
        (eca-chat-dictation-mouse-up (eca-chat-dictation-test--event 'mouse-1 buffer))
        (expect 'eca-chat--dictation-finish :to-have-been-called)))

    (describe "the recorder"
      (before-each
        (setq eca-chat--dictation-ffmpeg-devices '("alsa" "pulse")))
      (after-each
        (setq eca-chat--dictation-ffmpeg-devices 'unknown))

      (it "records with ffmpeg from the pulse microphone, as 16 kHz mono 16-bit WAV"
        (spy-on 'executable-find :and-call-fake (lambda (name &rest _) (member name '("ffmpeg" "pactl"))))
        (let ((system-type 'gnu/linux))
          (expect (eca-chat--dictation-command "/tmp/a.wav")
                  :to-equal '("ffmpeg" "-hide_banner" "-loglevel" "error" "-f" "pulse" "-i" "default"
                              "-t" "300" "-ac" "1" "-ar" "16000" "-c:a" "pcm_s16le" "-y" "/tmp/a.wav"))))

      (it "records from alsa without a pulse server, and from avfoundation on macOS"
        (spy-on 'executable-find :and-call-fake (lambda (name &rest _) (equal name "ffmpeg")))
        (let ((system-type 'gnu/linux))
          (expect (eca-chat--dictation-ffmpeg-input) :to-equal '("alsa" . "default")))
        (let ((system-type 'darwin))
          (expect (eca-chat--dictation-ffmpeg-input) :to-equal '("avfoundation" . ":default")))
        (let ((eca-chat-dictation-ffmpeg-input '("dshow" . "audio=Mic")))
          (expect (eca-chat--dictation-ffmpeg-input) :to-equal '("dshow" . "audio=Mic"))))

      (it "falls back to sox, then arecord, and tells when there's no recorder"
        (let ((system-type 'gnu/linux))
          (spy-on 'executable-find :and-call-fake (lambda (name &rest _) (equal name "rec")))
          (expect (car (eca-chat--dictation-command "/tmp/a.wav")) :to-equal "rec")
          (spy-on 'executable-find :and-call-fake (lambda (name &rest _) (equal name "arecord")))
          (expect (eca-chat--dictation-command "/tmp/a.wav")
                  :to-equal '("arecord" "-q" "-f" "S16_LE" "-r" "16000" "-c" "1" "-t" "wav" "-d" "300" "/tmp/a.wav"))
          (spy-on 'executable-find :and-return-value nil)
          (expect (eca-chat--dictation-command "/tmp/a.wav") :to-throw 'user-error)))

      (it "uses `eca-chat-dictation-record-command'"
        (let ((eca-chat-dictation-record-command (lambda (file) (list "my-recorder" file))))
          (expect (eca-chat--dictation-command "/tmp/a.wav") :to-equal '("my-recorder" "/tmp/a.wav")))))))

(provide 'eca-chat-dictation-test)
;;; eca-chat-dictation-test.el ends here

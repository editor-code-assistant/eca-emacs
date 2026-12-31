;;; eca-chat.el --- ECA (Editor Code Assistant) chat -*- lexical-binding: t; -*-
;; Copyright (C) 2025 Eric Dallo
;;
;; SPDX-License-Identifier: Apache-2.0
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;;  The ECA (Editor Code Assistant) chat.
;;
;;; Code:

(require 'f)
(require 'find-func)
(require 'markdown-mode)
(require 'compat)
(require 'svg)
(require 'text-property-search)

(require 'eca-util)
(require 'eca-api)
(require 'eca-mcp)
(require 'eca-jobs)
(require 'eca-diff)
(require 'eca-table)
(require 'eca-chat-expandable)
(require 'eca-chat-context)
(require 'eca-chat-image)
(require 'eca-chat-dictation)

(require 'evil nil t)

(autoload 'eca-chat-timeline "eca-chat-timeline" nil t)

;; Variables

(eval-and-compile
  (defcustom eca-chat-parent-mode 'gfm-mode
    "The parent mode to eca-chat-mode inherit."
    :type 'symbol
    :group 'eca))

(defcustom eca-chat-mode-hook '()
  "Hooks to run after entering in eca chat mode hook."
  :type 'hook
  :group 'eca)

(defcustom eca-chat-finished-hook nil
  "List of functions to be called after ECA chat is finished.
For when chat went back to idle state."
  :type 'hook
  :group 'eca)

(defcustom eca-chat-tool-call-functions nil
  "Abnormal hook run when a tool call changes state in a live chat.
Each function is called with SESSION and CONTENT, the raw tool call
content plist whose `:type' is one of \"toolCallRun\",
\"toolCallRunning\", \"toolCalled\" or \"toolCallRejected\".  CONTENT
also carries `:id', `:name', `:server', `:arguments' and `:details';
for file edits `:details' has `:type' \"fileChange\" plus `:path',
`:diff', `:linesAdded' and `:linesRemoved'.  Functions run with the
chat buffer current after the content was rendered, and only for live
notifications, not when history is loaded.  Errors are demoted so they
never break chat rendering."
  :type 'hook
  :group 'eca)

(defcustom eca-chat-auto-revert-changed-files t
  "Whether to revert buffers visiting files edited by ECA tool calls.
When non-nil, once a tool call that changes a file finishes, the buffer
visiting that file is reverted from disk so it shows the new content,
like `auto-revert-mode' would but without waiting for its polling.
Buffers with unsaved changes are never reverted, so no edit is lost;
Emacs then asks about the file having changed on disk on the next save."
  :type 'boolean
  :group 'eca)

(defvar eca-chat-session-status-changed-functions nil
  "Abnormal hook run when a session aggregated status may have changed.
Each function is called with a single argument, the session.  It is
invoked on transitions that can change `eca-chat-session-status' (a chat
starting or finishing, a tool call requesting or resolving an approval, a
question being asked or answered).  Subscribers should be idempotent: the
hook may run even when the status is unchanged.  Used by integrations
such as the Doom workspaces tabline to refresh external indicators.")

(defvar eca-chat-content-received-functions nil
  "Abnormal hook run for every `chat/contentReceived' notification.
Each function is called with SESSION and PARAMS (the raw notification
plist carrying :chatId, :role and :content) before the content is
rendered in the chat buffer.  Errors in subscribers are demoted so
they never break chat rendering.  Used by integrations such as
`eca-chat-inline' to mirror streamed content elsewhere.")

(defvar eca-chat-deleted-functions nil
  "Abnormal hook run after a chat deletion is processed.
Each function is called with SESSION and CHAT-ID after the chat is
removed from the session registry and its buffer killed, when it
was known; the hook runs even for chat ids unknown to the client.")

(defvar eca-chat-response-seen-functions nil
  "Abnormal hook telling whether a finished response shows elsewhere.
When a turn finishes while no window of a visible frame displays its
chat, the functions are called in the chat buffer with the SESSION,
until one returns non-nil: the response is then seen where it shows,
so the chat is not marked unread.  Errors are demoted and count as
nil.  Used by integrations such as `eca-chat-inline', whose overlays
show the answers of chats whose buffer stays hidden.")

(defcustom eca-chat-window-side 'right
  "Where the ECA chat window should appear.
Can be `'left', `'right', `'top', `'bottom', or nil.  When nil, a chat
that is not already visible on the selected frame opens in the selected
window.  A visible chat on that frame remains in its existing window.
Dedicated and minibuffer windows cannot be reused.  Otherwise,
`eca-chat-use-side-window' controls whether the chat uses a dedicated
side window or a regular directional window."
  :type '(choice (const :tag "Current window" nil)
                 (const :tag "Left" left)
                 (const :tag "Right" right)
                 (const :tag "Top" top)
                 (const :tag "Bottom" bottom))
  :group 'eca)

(defcustom eca-chat-window-width 0.40
  "Width of ECA chat windows opened on the left or right."
  :type 'number
  :group 'eca)

(defcustom eca-chat-window-height 0.30
  "Height of ECA chat windows opened on the top or bottom."
  :type 'number
  :group 'eca)

(defcustom eca-chat-use-side-window t
  "Whether to display ECA chat in a dedicated side window.
When non-nil (default), ECA chat opens in a dedicated side window.
When nil, it opens in a regular directional window.  This setting is
ignored when `eca-chat-window-side' is nil, which displays the chat in
the selected window."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-focus-on-open t
  "Whether to focus the ECA chat window when it opens.
This has no effect when a new chat replaces the selected window because
that window is already focused."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-welcome-logo t
  "Whether to show ECA's logo above the welcome message of new chats.
The logo draws three cubes around a prompt, the cubes in
`eca-chat-welcome-logo-face' and the prompt in
`eca-chat-welcome-logo-prompt-face'.  It is an SVG image on graphic
displays able to show one, and braille elsewhere, e.g. terminals."
  :type 'boolean
  :group 'eca)


(defcustom eca-chat-prompt-separator "\n---"
  "The separator text between chat and prompt area."
  :type 'string
  :group 'eca)

(defcustom eca-chat-prompt-prefix "> "
  "The prompt prefix string used in eca chat buffer."
  :type 'string
  :group 'eca)

(defcustom eca-chat-read-only-history t
  "When non-nil, make the chat history/output area read-only.
Only the prompt block at the bottom stays editable, which prevents
accidental edits to previous messages and assistant output.  Set
to nil to keep the whole chat buffer writable."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-prompt-prefix-loading "⏳ "
  "The prompt prefix string used in eca chat buffer when loading."
  :type 'string
  :group 'eca)

(defcustom eca-chat-prompt-prefix-question "Answer> "
  "The prompt prefix string used when a question is pending."
  :type 'string
  :group 'eca)

(defcustom eca-chat-show-tool-call-status-symbols nil
  "Show status symbols alongside tool call bars and in background job buttons.
By default, ordinary tool calls show only the loading symbol unless
`eca-chat-expandable-block-arrows' is non-nil.  Changes take effect
when a label is drawn or updated."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-mcp-tool-call-loading-symbol "⏳"
  "Symbol for tool calls that are loading or running."
  :type 'string
  :group 'eca)

(defcustom eca-chat-mcp-tool-call-pending-approval-symbol "🚧"
  "Symbol for tool calls waiting for approval.
See `eca-chat-show-tool-call-status-symbols'."
  :type 'string
  :group 'eca)

(defcustom eca-chat-mcp-tool-call-error-symbol "✕"
  "Symbol for failed or rejected tool calls, in `eca-chat-tool-call-error-face'.
See `eca-chat-show-tool-call-status-symbols'."
  :type 'string
  :group 'eca)

(defcustom eca-chat-mcp-tool-call-success-symbol "✔"
  "Symbol for successful tool calls, in `eca-chat-tool-call-success-face'.
See `eca-chat-show-tool-call-status-symbols'."
  :type 'string
  :group 'eca)

(defcustom eca-chat-trust-on-symbol "🔥"
  "The string used in eca chat buffer mode-line when trust is ON."
  :type 'string
  :group 'eca)

(defcustom eca-chat-trust-off-symbol "🛡️"
  "The string used in eca chat buffer mode-line when trust is OFF."
  :type 'string
  :group 'eca)

(defcustom eca-chat-trust-on-symbol-tty "●"
  "Mode-line trust ON glyph used on terminal (non-graphic) frames."
  :type 'string
  :group 'eca)

(defcustom eca-chat-trust-off-symbol-tty "○"
  "Mode-line trust OFF glyph used on terminal (non-graphic) frames."
  :type 'string
  :group 'eca)

(defcustom eca-chat-expand-pending-approval-tools t
  "Whether to auto expand tool calls when pending approval."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-tool-call-auto-expansion-max-length 10000
  "Max content length of a pending approval tool call to auto expand.
With `eca-chat-expand-pending-approval-tools', tool calls pending
approval with more content characters than this stay collapsed: they
can be approved from their label and expanded manually.  When nil,
there is no limit."
  :type '(choice (const :tag "No limit" nil)
                 (integer :tag "Max characters"))
  :group 'eca)

(defcustom eca-chat-tool-call-fontify-markdown t
  "Whether to fontify tool call bodies as markdown.
When nil, tool call arguments and outputs are shown as plain text,
skipping the markdown fontification that is slow on long bodies.
Diffs and JSON outputs are still colored once, with their own major
mode.  Subagent conversations are still fontified as markdown."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-shrink-called-tools t
  "Whether to auto shrink tool calls after called."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-tab-line t
  "Whether to show a tab line with chat tabs at the top of each chat window.
When non-nil, enables `tab-line-mode' in chat buffers with tabs
for every open chat in the session.  Each tab shows the chat status
\(pending approval, loading), title and elapsed time."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-tab-line-close-button-show t
  "Whether to show close buttons on ECA chat tab-line tabs.
When nil, chat tabs are still shown but the close button is hidden."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-custom-model nil
  "Which model to use during chat, nil means use server's default.
Must be a valid model supported by server, check `eca-chat-select-model`."
  :type 'string
  :group 'eca)

(defcustom eca-chat-custom-agent nil
  "Which chat agent to use, if nil use server's default."
  :type 'string
  :group 'eca)

(defcustom eca-chat-trust-enable nil
  "When non-nil, auto-accept all tool calls."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-usage-string-format '(:session-tokens " / " :context-limit " (" :session-cost :quota ")")
  "Format to show about chat usage tokens/costs.

Costs are absent for subscription logins (e.g. Claude Pro/Max,
ChatGPT, GitHub Copilot), which show the subscription quota
instead.  Segments without a value render empty, and parentheses
left empty are dropped."
  :type '(repeat
          (choice
           (string :tag "any string like separators")
           (const :tag "Total tokens sent + received" :session-tokens)
           (const :tag "Total session cost" :session-cost)
           (const :tag "The context limit" :context-limit)
           (const :tag "The output limit" :output-limit)
           (const :tag "Last message cost" :last-message-cost)
           (const :tag "Subscription quota, e.g. 5h 42% · 7d 13%" :quota)
           (const :tag "The percentage of context limt used in the current session" :session-tokens-percentage)))
  :group 'eca)

(defcustom eca-chat-tps-format " · %d tok/s"
  "Format of the `:tps' module of `eca-chat-mode-line-format'.
Passed to `format' with the output tokens per second of the last
model response, as measured by the server.  The leading separator
joins it to `:elapsed-time', which it follows in the default
mode-line.  Once a turn ended, the line under its answer tells its
speed instead, see `eca-chat-turn-usage-format'."
  :type 'string
  :group 'eca)

(defcustom eca-chat-turn-usage-format '(:model :time :output-tokens :tps :cost)
  "What the line under the answer of each turn tells about the turn.
Its segments, in order, joined by \" · \", like
\"claude-sonnet-4-5 · 9.8s · 412 output tokens · 87 tok/s · $0.03\".
The segments without a value are left out, like the cost with a
subscription login.  Nil hides the line.  The server tells what a
turn used when it ends, and again when a chat is opened again.

`:tps' is how fast the model generated during the turn: its output
tokens over the time its responses took, each weighing as long as
it took, so short ones like tool calls barely sway it.  Once the
line tells the `:time' or `:tps' of a turn, the mode line leaves
out its `:elapsed-time' and `:tps' until the next turn starts."
  :type '(repeat
          (choice
           (const :tag "The model, e.g. claude-sonnet-4-5" :model)
           (const :tag "How long the turn took" :time)
           (const :tag "Tokens the model generated" :output-tokens)
           (const :tag "How fast the model generated them, in tokens/s" :tps)
           (const :tag "Tokens sent to the model, cache included" :input-tokens)
           (const :tag "The cost of the turn, when known" :cost)))
  :group 'eca)

(defcustom eca-chat-mode-line-format
  '(:workspace-folders :add-workspace-button :remove-workspace-button :spacer :init-progress "  " :bg-jobs " " :elapsed-time :tps "   " :context-bar :usage " " :trust)
  "Format for the ECA chat mode line.

When set to a list, each element is a module keyword or a
literal string.  Modules are rendered in order; use `:spacer'
to separate left-aligned and right-aligned content.

Available modules:
  `:workspace-folders' - project root paths
  `:add-workspace-button' - clickable [+] button
  `:remove-workspace-button' - clickable [-] button
  `:title' - chat title
  `:elapsed-time' - turn duration timer
  `:tps' - output tokens/s of the last response, see `eca-chat-tps-format'
  `:context-bar' - colored context-window usage bar (hover for details)
  `:usage' - token/cost info (see `eca-chat-usage-string-format')
  `:server-version' - shows \"ECA <version>\"
  `:init-progress' - init progress (auto-hides when done)
  `:trust' - trust mode indicator (🔥 when ON, 🛡 when OFF)
  `:spacer' - elastic space that right-aligns everything after it

Once a turn ended, `:elapsed-time' and `:tps' leave its time and
speed to the line under its answer until the next turn starts, see
`eca-chat-turn-usage-format'.  They stay when the line tells neither.

When the window is too narrow, the start of the mode line is elided
with \"…\" so that the right-aligned modules stay visible.

When set to a function, it receives the session as its sole
argument and should return a valid `mode-line-format' value.
The function is called once at buffer creation; include
`:eval' forms in the result for dynamic content.
This gives full control for powerline or doom-modeline users."
  :type '(choice
          (repeat
           (choice
            (string :tag "Literal string")
            (const :tag "Workspace folders" :workspace-folders)
            (const :tag "Add workspace button" :add-workspace-button)
            (const :tag "Remove workspace button" :remove-workspace-button)
            (const :tag "Background jobs" :bg-jobs)
            (const :tag "Chat title" :title)
            (const :tag "Elapsed time" :elapsed-time)
            (const :tag "Output tokens per second" :tps)
            (const :tag "Context usage bar" :context-bar)
            (const :tag "Usage info" :usage)
            (const :tag "ECA server version" :server-version)
            (const :tag "Init progress" :init-progress)
            (const :tag "Trust mode indicator" :trust)
            (const :tag "Right-align spacer" :spacer)))
          (function :tag "Custom function (receives session)"))
  :group 'eca)

(defcustom eca-chat-override-mode-line t
  "When non-nil, ECA chat sets a custom mode line for chat buffers.
Set this to nil to keep the default Emacs mode line (including buffer name)."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-diff-tool 'smerge
  "Select the method for displaying file-change diffs in ECA chat."
  :type '(choice (const :tag "Side-by-side Ediff" ediff)
                 (const :tag "Merge-style Smerge" smerge))
  :group 'eca)

(defcustom eca-chat-tool-call-prepare-throttle 'smart
  "Throttle strategy for handling `toolCallPrepare` events.
Possible values: `all` or `smart` (default)."
  :type '(choice (const :tag "Process all updates" all)
                 (const :tag "Smart throttle" smart))
  :group 'eca)

(defcustom eca-chat-tool-call-prepare-update-interval 5
  "When `smart`, process every Nth `toolCallPrepare` update.
Must be a positive integer."
  :type 'integer
  :group 'eca)

(defcustom eca-chat-stream-flush-interval 0.05
  "Seconds between renders of streamed assistant text.
Default is 0.05.  When nil, assistant text renders immediately.
When set to a non-negative number, top-level assistant text chunks
are combined and rendered on a timer, at most once per interval,
so a steady stream renders at a steady pace."
  :type '(choice (const :tag "Immediate rendering" nil)
                 (number :tag "Seconds"))
  :group 'eca)

(defcustom eca-chat-fontify-debounce-interval 0.15
  "Idle delay in seconds before a deferred fontify runs during streaming.
Instead of calling `font-lock-ensure' on every streamed chunk,
`eca-chat--render-content' schedules it via an idle timer with this
delay.  A single guaranteed `font-lock-ensure' always runs when the
response finishes, before table alignment.

When nil, no intermediate fontify is scheduled and the buffer is
only fontified at end-of-stream (jit-lock still handles visible-area
updates during streaming)."
  :type '(choice (const :tag "Disabled (final ensure only)" nil)
                 (number :tag "Seconds"))
  :group 'eca)

(defcustom eca-chat-hide-markdown-markup t
  "Whether ECA chat renders `markdown-markup' as invisible.
When non-nil, preserve the historical hidden-markup look.  When
nil, keep markup visible while leaving `markdown-hide-markup'
enabled.  This is recommended if fenced code blocks jump while
typing or streaming."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-list-bullets '("•" "◦" "▪" "▫")
  "Bullets of the items of markdown lists in chat, by nesting level.
Lighter than the ones of `markdown-list-item-bullets' by default, which
nil keeps.  They show with `eca-chat-list-marker-face'.  Takes effect
in new chats."
  :type '(choice (const :tag "Those of markdown-mode" nil)
                 (repeat (string :tag "Bullet")))
  :group 'eca)

(defcustom eca-chat-fontify-prompt t
  "Whether ECA chat applies Markdown fontification to prompt text.
When non-nil, preserve the historical prompt rendering behavior.
When nil, prompt edits skip Markdown block scans over chat history.
Set this to nil if typing in large ECA chat buffers is slow."
  :type 'boolean
  :group 'eca)

(defun eca-chat--apply-markdown-markup-visibility ()
  "Apply `eca-chat-hide-markdown-markup' in current buffer."
  (if eca-chat-hide-markdown-markup
      (add-to-invisibility-spec 'markdown-markup)
    (remove-from-invisibility-spec 'markdown-markup)))

(defvar-local eca-chat--syntax-propertize-function nil
  "Original syntax propertizer wrapped by ECA chat.")

(defvar eca-chat--code-spans nil
  "Code spans of the paragraph last looked at in a font-lock pass.
A list (BUFFER BEG END SPANS REJECTED): the chat being fontified, the
bounds of the paragraph, a vector of the match data of its code spans,
in order, and the match data left once no more are found.  It only has
BUFFER until the first look, and is nil outside of a pass, see
`eca-chat--fontify-region' and `eca-chat--inline-code-at-pos-a'.")

(defun eca-chat--fontification-history-end (end)
  "Return END clipped at the prompt when prompt fontification is nil."
  (if eca-chat-fontify-prompt
      end
    (if-let* ((prompt-start (eca-chat--prompt-area-start-point)))
        (min end prompt-start)
      end)))

(defvar-local eca-chat--turn-header nil
  "Marker at the header of the last user message of the chat.
It starts the current turn, see `eca-chat--turn-start'.")

(defun eca-chat--turn-start (pos)
  "Start of the line of the last user message header at or before POS.
Nil when no user message header precedes POS.  In the current turn,
`eca-chat--turn-header' tells it: looking for the header would scan
the turn, which can be most of the chat, for each chunk streamed in."
  (let ((prop 'eca-chat-user-message-header)
        (header eca-chat--turn-header))
    (if (and header
             (marker-position header)
             (<= (point-min) header pos)
             ;; A rollback deletes the header but leaves the marker.
             (get-text-property header prop))
        (marker-position header)
      (let ((at (if (get-text-property pos prop)
                    pos
                  (previous-single-property-change pos prop))))
        (when (and at (not (get-text-property at prop)))
          (setq at (1- at)))
        (when (and at (>= at (point-min)) (get-text-property at prop))
          (save-excursion
            (goto-char at)
            (line-beginning-position)))))))

(defun eca-chat--turn-end (pos limit)
  "Return the start of the first user message header after POS.
Return LIMIT when there is none before it."
  (let* ((prop 'eca-chat-user-message-header)
         (next (next-single-property-change pos prop nil limit)))
    ;; From inside a header, the first change is its own end.
    (if (and (< next limit)
             (not (get-text-property next prop)))
        (next-single-property-change next prop nil limit)
      next)))

(defun eca-chat--syntax-propertize (beg end)
  "Apply syntax properties from BEG to END, respecting prompt settings.
One turn at a time: a code fence left open in a turn would otherwise
pair with one of a later turn, making the text between them code."
  (let ((fontify-end (eca-chat--fontification-history-end end)))
    (when (and eca-chat--syntax-propertize-function
               (< beg fontify-end))
      ;; These properties tell the comments and code blocks, where there
      ;; are no code spans: look for the spans again once they're set.
      (let ((eca-chat--code-spans nil))
        (while (< beg fontify-end)
          (let ((turn-end (eca-chat--turn-end beg fontify-end)))
            (funcall eca-chat--syntax-propertize-function beg turn-end)
            (setq beg turn-end))))
      (when eca-chat--code-spans
        (setq eca-chat--code-spans (list (car eca-chat--code-spans)))))))

(defun eca-chat--find-previous-block-a (orig)
  "Look for a code fence left open in the turn of point only.
ORIG is `markdown-find-previous-block'.  It scans the text properties
back to the beginning of the chat, for each chunk streamed in and each
character typed in the prompt (#333), while a fence never spans a user
message header.

Narrow this search only, not all of markdown's propertizing: Emacs has
a single `syntax-ppss' cache for narrowed buffers, the one of the last
narrowing.  `eca-chat--fontify-region' narrows too, so each of them
would drop the cache of the other and parse the whole turn again."
  (let ((turn-start (and (derived-mode-p 'eca-chat-mode)
                         (eca-chat--turn-start (point)))))
    (save-restriction
      (when turn-start
        (narrow-to-region turn-start (point-max)))
      (funcall orig))))

(advice-add 'markdown-find-previous-block :around
            #'eca-chat--find-previous-block-a)

(defun eca-chat--font-lock-extend-region-function (beg end old-len)
  "Extend Markdown font-lock region from BEG to END with OLD-LEN."
  (when (fboundp 'markdown-font-lock-extend-region-function)
    (if eca-chat-fontify-prompt
        (markdown-font-lock-extend-region-function beg end old-len)
      (let ((fontify-end (eca-chat--fontification-history-end end)))
        (when (< beg fontify-end)
          (markdown-font-lock-extend-region-function
           beg fontify-end old-len))))))

(defun eca-chat--syntax-propertize-extend-region-function (beg end)
  "Extend Markdown syntax region from BEG to END, respecting prompt."
  (when (fboundp 'markdown-syntax-propertize-extend-region)
    (if eca-chat-fontify-prompt
        (markdown-syntax-propertize-extend-region beg end)
      (if-let* ((prompt-start (eca-chat--prompt-area-start-point)))
          (when (<= end prompt-start)
            (save-restriction
              (narrow-to-region (point-min) prompt-start)
              (markdown-syntax-propertize-extend-region beg end)))
        (markdown-syntax-propertize-extend-region beg end)))))

(defun eca-chat--fontify-chunk (start)
  "Fontify a whole chunk from START, whatever markup it hides.
Since Emacs 29, `jit-lock-function' ends chunks where text turns
invisible: every few characters in a chat, which hides its markup.
Font-lock covers the whole paragraph for each chunk, and jit-lock takes
only the chunk as done if another of the `jit-lock-functions' doesn't
tell the bounds it covered, like the one of `goto-address-mode' (#357).
`jit-lock-function' runs next, with nothing left to do unless it has to
defer the fontification."
  (unless (or (not jit-lock-mode)
              memory-full
              (and jit-lock-defer-timer
                   (or (not (eq jit-lock-defer-time 0))
                       (input-pending-p))))
    (jit-lock-fontify-now start (+ start jit-lock-chunk-size))))

(defun eca-chat--install-fontification-overrides ()
  "Install ECA chat fontification wrappers in current buffer."
  (unless (eq syntax-propertize-function #'eca-chat--syntax-propertize)
    (setq-local eca-chat--syntax-propertize-function syntax-propertize-function)
    (setq-local syntax-propertize-function #'eca-chat--syntax-propertize))
  (remove-hook 'syntax-propertize-extend-region-functions
               #'markdown-syntax-propertize-extend-region t)
  (add-hook 'syntax-propertize-extend-region-functions
            #'eca-chat--syntax-propertize-extend-region-function nil t)
  (remove-hook 'jit-lock-after-change-extend-region-functions
               #'markdown-font-lock-extend-region-function t)
  (add-hook 'jit-lock-after-change-extend-region-functions
            #'eca-chat--font-lock-extend-region-function t t)
  ;; Before `jit-lock-function', added once font-lock gets enabled.
  (add-hook 'fontification-functions #'eca-chat--fontify-chunk -50 t)
  (setq-local font-lock-fontify-region-function #'eca-chat--fontify-region))

(defvar-local eca-chat--tool-call-prepare-counters (make-hash-table :test 'equal)
  "Hash table mapping toolCall ID to message count.")

(defvar-local eca-chat--tool-call-prepare-content-cache (make-hash-table :test 'equal)
  "Hash table mapping toolCall ID to accumulated argument text.")

(defvar-local eca-chat--pending-approvals-cache 'dirty
  "Cached result of `eca-chat--has-pending-approvals-p'.
Either a boolean or the symbol `dirty' when the buffer must be
rescanned.")

(defvar eca-chat--tab-line-cache-by-session
  (make-hash-table :test 'eq :weakness 'key)
  "Stable chat tab-line descriptors keyed by session.")

(defun eca-chat--invalidate-pending-approvals-cache ()
  "Mark the pending approvals cache of the current buffer stale."
  (setq-local eca-chat--pending-approvals-cache 'dirty))

(defun eca-chat--invalidate-tab-line-cache (&optional session)
  "Invalidate stable tab-line cache for SESSION.
When SESSION is nil, use the current buffer session if available."
  (when-let* ((target (or session (ignore-errors (eca-session)))))
    (remhash target eca-chat--tab-line-cache-by-session)))

(add-hook 'eca-session-deleting-functions
          #'eca-chat--invalidate-tab-line-cache)

(defcustom eca-chat-tool-call-approval-content-size 0.9
  "The size of font of tool call approval."
  :type 'number
  :group 'eca)

(defcustom eca-chat-save-chat-initial-path 'workspace-root
  "The initial path to show in the `eca-chat-save-to-file' prompt."
  :type '(choice
          (const :tag "Workspace root" workspace-root)
          (string :tag "Custom path"))
  :group 'eca)

(defcustom eca-chat-table-beautify t
  "When non-nil, apply enhanced visual styling to markdown tables.
Adds header highlighting, dimmed separators, zebra-striped rows,
and subtler pipe characters.  Only affects visual presentation via
overlays — the underlying buffer text is unchanged, so copy/paste
works normally."
  :type 'boolean
  :group 'eca)

(defcustom eca-chat-history-page-size 50
  "Number of newest messages to load when opening a persisted chat.
When non-nil, `eca-chat-resume' opens chats with a bounded window of the
newest messages and shows a \"Load older messages\" control to page
through earlier history on demand, avoiding a full replay of very long
chats.  Chats forked from another chat are bounded the same way.  When
nil, the entire history is replayed (legacy behavior).  Changes reach
forks only after the server restarts."
  :type '(choice (const :tag "Full replay (no pagination)" nil)
                 (integer :tag "Newest messages per page"))
  :group 'eca)

(defcustom eca-chat-restore-on-restart 'all
  "Which chats `eca-restart' reopens once the server is back.
When `all', the chats open before the restart are reopened in their
tab order, showing the one that was active.  When `active', only the
active chat is reopened.  When nil, no chat is reopened: the session
starts with a new chat, the others stay resumable with
`eca-chat-resume'.  Reopened chats load their newest messages, see
`eca-chat-history-page-size'."
  :type '(choice (const :tag "All open chats" all)
                 (const :tag "Only the active chat" active)
                 (const :tag "None" nil))
  :group 'eca)

(defun eca-chat--incremental-updates-capability ()
  "Return the `incrementalUpdates' chat capability sent on initialize.
Its `historyPageSize' bounds the messages of chats the server creates,
like forks, following `eca-chat-history-page-size'."
  ;; nil means full replay; an empty plist would serialize to JSON null
  ;; and drop the whole capability, so ask for an unbounded page instead.
  (list :historyPageSize (or eca-chat-history-page-size
                             most-positive-fixnum)))

;; Faces

(defface eca-chat-prompt-prefix-face
  '((((background dark))  (:foreground "lime green" :weight bold))
    (((background light)) (:foreground "dark green" :weight bold)))
  "Face for the `eca-chat-prompt-prefix`."
  :group 'eca)

(defface eca-chat-prompt-stop-face
  '((t (:inherit error :underline t :weight bold)))
  "Face for the stop action when loading."
  :group 'eca)

(defface eca-chat-queued-prompt-face
  '((t :inherit font-lock-comment-face :slant italic :underline nil))
  "Face for the queued prompt indicator."
  :group 'eca)

(defface eca-chat-steer-prompt-face
  '((t :inherit font-lock-keyword-face :slant italic :underline nil))
  "Face for the steer prompt indicator."
  :group 'eca)

(defface eca-chat-tool-call-approval-content-face
  `((t :height ,eca-chat-tool-call-approval-content-size))
  "Face for the MCP tool calls approval content in chat."
  :group 'eca)

(defface eca-chat-tool-call-accept-face
  `((t (:inherit success :height ,eca-chat-tool-call-approval-content-size :underline t :weight bold)))
  "Face for the accept tool call action."
  :group 'eca)

(defface eca-chat-tool-call-accept-and-remember-face
  `((t (:inherit success :height ,eca-chat-tool-call-approval-content-size :underline t :weight bold)))
  "Face for the accept and remember tool call action."
  :group 'eca)

(defface eca-chat-tool-call-reject-face
  `((t (:inherit error :height ,eca-chat-tool-call-approval-content-size :underline t :weight bold)))
  "Face for the cancel tool call action."
  :group 'eca)

(defface eca-chat-tool-call-keybinding-face
  `((t :inherit font-lock-comment-face :height ,eca-chat-tool-call-approval-content-size))
  "Face for the tool call keybinding in chat."
  :group 'eca)

(defface eca-chat-tool-call-spacing-face
  `((t :height ,eca-chat-tool-call-approval-content-size))
  "Face for the tool call spacing in chat."
  :group 'eca)

(defface eca-chat-diff-view-face
  '((((background dark))  (:foreground "dodger blue" :underline t :weight bold))
    (((background light)) (:foreground "blue3" :underline t :weight bold)))
  "Face for the diff view button."
  :group 'eca)

(defface eca-chat-title-face
  '((t :height 0.9))
  "Face for the chat title."
  :group 'eca)

(defcustom eca-chat-user-message-tint 10
  "Percentage of the color of their bar in the background of user messages.
User messages, their header included, get a background tinted with
the color of `eca-chat-user-message-bar-face', which sets them apart
from the answers.  0 leaves them on the default background.  Takes
effect in new chats."
  :type 'number
  :group 'eca)

(add-to-list 'eca-chat--expandable-tint-percents
             '(eca-chat-user-message-bar-face . eca-chat-user-message-tint))

(defface eca-chat-user-messages-face
  '((t nil))
  "Face for the user sent messages in chat.
Plain by default: the header line above each message, the bar of
`eca-chat-user-message-bar-face' along it and the background it tints,
see `eca-chat-user-message-tint', already tell the turns apart.  It is
painted over the whole message, markdown spans included."
  :group 'eca)

(defface eca-chat-user-message-bar-face
  '((t :inherit font-lock-keyword-face))
  "Face for the bar along the user messages in chat."
  :group 'eca)

(defface eca-chat-user-message-sender-face
  '((t :inherit font-lock-keyword-face :weight bold))
  "Face for who sent the message, in the header of user messages."
  :group 'eca)

(defface eca-chat-user-message-time-face
  '((t :inherit font-lock-comment-face :slant normal))
  "Face for the time in the header of user messages."
  :group 'eca)

(defface eca-chat-user-message-action-face
  '((t :inherit eca-chat-user-message-bar-face))
  "Face for the actions in the header of user messages.
In the color of the bar along the messages by default: their pills
are tinted with it like the background of the header is, see
`eca-chat-user-message-tint', so they match it.  Shown with
`highlight' under the mouse."
  :group 'eca)

(defface eca-chat-list-marker-face
  '((t :inherit shadow :weight normal))
  "Face for the markers of markdown lists in chat, bullets and numbers.
It goes over `markdown-list-face', which themes like Doom's make red,
the color of errors.  See `eca-chat-list-bullets'."
  :group 'eca)

(defface eca-chat-system-messages-face
  '((t :inherit font-lock-builtin-face))
  "Face for the system messages in chat."
  :group 'eca)

(defface eca-chat-reason-label-face
  '((t :inherit font-lock-comment-face))
  "Face for the reason messages in chat."
  :group 'eca)

(defface eca-chat-hook-label-face
  '((t :inherit font-lock-keyword-face))
  "Face for the hook messages in chat."
  :group 'eca)

(defface eca-chat-time-face
  '((t :inherit font-lock-comment-face :slant italic :height 0.8))
  "Face for times spent in chat."
  :group 'eca)

(defface eca-chat-mcp-tool-call-label-face
  '((t :inherit font-lock-function-call-face))
  "Face for the MCP tool calls in chat."
  :group 'eca)

(defface eca-chat-subagent-tool-call-label-face
  '((t :inherit font-lock-constant-face))
  "Face for subagent tool call labels in chat."
  :group 'eca)

(defface eca-chat-subagent-tool-call-bar-face
  '((t :inherit eca-chat-subagent-tool-call-label-face :slant normal :weight normal))
  "Face for the bar of subagent tool calls, unless they failed.
It stays the color of their label whatever their state, unlike the
bars of the tool calls they run.  See `eca-chat-expandable-block-arrows'."
  :group 'eca)

(defface eca-chat-subagent-steps-info-face
  '((t :inherit font-lock-comment-face :slant italic :height 0.9))
  "Face for the steps done by subagent."
  :group 'eca)

(defface eca-chat-tool-call-progress-face
  '((t :inherit font-lock-comment-face :slant italic :height 0.9))
  "Face for the progress reported by a running tool call."
  :group 'eca)

(defface eca-chat-tool-call-running-face
  '((t :inherit font-lock-constant-face))
  "Face for the bar of tool calls being prepared or running.
See `eca-chat-expandable-block-arrows'."
  :group 'eca)

(defface eca-chat-tool-call-pending-face
  '((t :inherit warning :underline nil))
  "Face for the bar of tool calls waiting for approval.
See `eca-chat-expandable-block-arrows'."
  :group 'eca)

(defface eca-chat-tool-call-success-face
  '((t :inherit success :underline nil))
  "Face for the symbol and bar of tool calls that succeeded.
See `eca-chat-mcp-tool-call-success-symbol' and
`eca-chat-expandable-block-arrows'."
  :group 'eca)

(defface eca-chat-tool-call-error-face
  '((t :inherit error :underline nil))
  "Face for the symbol and bar of tool calls that failed or were rejected.
See `eca-chat-mcp-tool-call-error-symbol' and
`eca-chat-expandable-block-arrows'.  Some themes underline the `error'
face, which this one leaves out."
  :group 'eca)

(defface eca-chat-tool-call-job-running-face
  '((t :inherit eca-chat-tool-call-running-face))
  "Face for tool calls whose background job runs.
It colors the bar of their block and the button telling the job, which
shows its output.  Once the job ends, they take
`eca-chat-tool-call-success-face' when it completed,
`eca-chat-tool-call-error-face' when it failed or
`eca-chat-tool-call-job-killed-face' when it was killed."
  :group 'eca)

(defface eca-chat-tool-call-job-killed-face
  '((t :inherit shadow :underline nil))
  "Face for tool calls whose background job was killed.
Also for the jobs the chat doesn't know, like those of a chat resumed
after ECA restarted.  See `eca-chat-tool-call-job-running-face'."
  :group 'eca)

(defface eca-chat-file-change-label-face
  '((t :inherit diff-file-header))
  "Face for file change labels in chat, for files inside the workspace.
Files outside it use `eca-chat-file-change-label-outside-workspace-face'."
  :group 'eca)

(defface eca-chat-file-change-label-outside-workspace-face
  '((((background dark))  :foreground "#b8860b" :slant italic)
    (((background light)) :foreground "#8b6914" :slant italic))
  "Face for file change labels in chat, for files outside the workspace.
Those, like the scratch files models write to /tmp, are usually not
part of the project, so they show in a dark yellow, in italic, apart
from the files inside it, see `eca-chat-file-change-label-face'."
  :group 'eca)

(defface eca-chat-file-path-face
  '((t :inherit link))
  "Face for file paths in chat."
  :group 'eca)

(defface eca-chat-shell-command-face
  '((t :weight bold))
  "Face for breakdown commands that can never be auto-approved."
  :group 'eca)

(defface eca-chat-shell-command-remembered-face
  '((t :inherit success :weight bold))
  "Face for breakdown commands already approved or remembered."
  :group 'eca)

(defface eca-chat-shell-command-not-remembered-face
  '((t :inherit warning :weight bold))
  "Face for breakdown commands whose approval is not remembered yet."
  :group 'eca)

(defface eca-chat-shell-command-breakdown-prefix-face
  '((t :inherit font-lock-comment-face))
  "Face for the prefix of derived lines in shell command breakdowns."
  :group 'eca)

(defface eca-chat-shell-command-always-asks-face
  '((t :inherit font-lock-comment-face :slant italic :height 0.9))
  "Face for the annotation of commands that always ask for approval."
  :group 'eca)

(defface eca-chat--tool-call-table-key-face
  '((t :height 0.9 :inherit font-lock-comment-face))
  "Face for the MCP tool call table keys in chat."
  :group 'eca)

(defface eca-chat--tool-call-argument-key-face
  '()
  "Face for the MCP tool calls's argument key in chat."
  :group 'eca)

(defface eca-chat--tool-call-argument-value-face
  '((t :weight bold))
  "Face for the MCP tool calls's argument value in chat."
  :group 'eca)

(defface eca-chat-task-prefix-face
  '((t :inherit font-lock-operator-face :slant italic))
  "Face for the task text prefix in task label."
  :group 'eca)

(defface eca-chat-task-label-face
  '((t :height 0.9))
  "Face for the task area label in chat."
  :group 'eca)

(defface eca-chat-task-label-in-progress-face
  '((t :inherit font-lock-string-face))
  "Face for the task area label when a task is in progress."
  :group 'eca)

(defface eca-chat-task-in-progress-face
  '((t :inherit font-lock-string-face :weight bold))
  "Face for in-progress tasks in the task area."
  :group 'eca)

(defface eca-chat-task-progress-face
  '((t :inherit font-lock-comment-face :slant italic :height 0.9))
  "Face for the progress counter (e.g. 1/5) in the task label."
  :group 'eca)

(defface eca-chat-task-done-face
  '((t :inherit font-lock-comment-face :strike-through t))
  "Face for completed tasks in the task area."
  :group 'eca)

(defface eca-chat-welcome-face
  '((t :inherit font-lock-builtin-face))
  "Face for the welcome message in chat."
  :group 'eca)

(defface eca-chat-welcome-logo-face
  '((((class color) (min-colors 88) (background light)) :foreground "#007a95")
    (((class color) (min-colors 88) (background dark)) :foreground "#35b7d4")
    (((class color)) :foreground "cyan"))
  "Face for the cubes of the ECA logo above the welcome message."
  :group 'eca)

(defface eca-chat-welcome-logo-prompt-face
  '((t :inherit default))
  "Face for the prompt inside the ECA logo above the welcome message."
  :group 'eca)

(defface eca-chat-resume-link-face
  '((((background dark))  (:foreground "deep sky blue" :underline t))
    (((background light)) (:foreground "dark cyan" :underline t)))
  "Face for the resume session link in the welcome area."
  :group 'eca)

(defface eca-chat-load-more-face
  '((((background dark))  (:foreground "deep sky blue" :underline t))
    (((background light)) (:foreground "dark cyan" :underline t)))
  "Face for the \"Load older messages\" control in the chat."
  :group 'eca)

(defface eca-chat-option-key-face
  '((t :inherit font-lock-doc-face))
  "Face for the option keys in header-line of the chat."
  :group 'eca)

(defface eca-chat-option-value-face
  '((t :weight bold))
  "Face for the option values in header-line of the chat."
  :group 'eca)

(defface eca-chat-trust-on-face
  '((t :weight bold :inherit error))
  "Face for trust mode when on in mode-line."
  :group 'eca)

(defface eca-chat-trust-off-face
  '((t :inherit shadow))
  "Face for trust mode when off in mode-line."
  :group 'eca)

(defface eca-chat-usage-string-face
  '((t :height 0.9 :inherit font-lock-doc-face))
  "Face for the strings segments in usage string in mode-line of the chat."
  :group 'eca)

(defface eca-chat-context-system-prompt-face
  '((((background dark))  (:foreground "#61afef"))
    (((background light)) (:foreground "#2c6fbf")))
  "Face for the system-prompt segment of the context-usage bar."
  :group 'eca)

(defface eca-chat-context-tool-definitions-face
  '((((background dark))  (:foreground "#e8924a"))
    (((background light)) (:foreground "#c2772e")))
  "Face for the tool-definitions segment of the context-usage bar."
  :group 'eca)

(defface eca-chat-context-conversation-face
  '((((background dark))  (:foreground "#98c379"))
    (((background light)) (:foreground "#4f8f2f")))
  "Face for the conversation segment of the context-usage bar."
  :group 'eca)

(defface eca-chat-context-rules-face
  '((((background dark))  (:foreground "#c678dd"))
    (((background light)) (:foreground "#8a3fa0")))
  "Face for the rules segment of the context-usage bar."
  :group 'eca)

(defface eca-chat-context-skills-face
  '((((background dark))  (:foreground "#e5c07b"))
    (((background light)) (:foreground "#b58900")))
  "Face for the skills segment of the context-usage bar."
  :group 'eca)

(defface eca-chat-context-agents-face
  '((((background dark))  (:foreground "#d19a66"))
    (((background light)) (:foreground "#b5651d")))
  "Face for the AGENTS.md segment of the context-usage bar."
  :group 'eca)

(defface eca-chat-context-tool-calls-face
  '((((background dark))  (:foreground "#e06c75"))
    (((background light)) (:foreground "#c0392b")))
  "Face for the tool-calls segment of the context-usage bar."
  :group 'eca)

(defface eca-chat-context-free-face
  '((t :inherit shadow))
  "Face for the free-space segment of the context-usage bar."
  :group 'eca)

(defface eca-chat-context-compaction-marker-face
  '((((background dark))  (:foreground "#d7dae0"))
    (((background light)) (:foreground "#383a42")))
  "Face for the auto-compaction threshold marker on the context bar.
Its foreground is also used as the marker color in graphical frames."
  :group 'eca)

(defface eca-chat-elapsed-time-face
  '((t :height 0.9 :inherit font-lock-comment-face))
  "Face for the elapsed time indicator in mode-line of the chat."
  :group 'eca)

(defface eca-chat-tps-face
  '((t :inherit eca-chat-elapsed-time-face))
  "Face for the output tokens per second in mode-line of the chat."
  :group 'eca)

(defface eca-chat-turn-usage-face
  '((t :inherit font-lock-comment-face :slant normal :weight normal :height 0.9))
  "Face for the line under each answer telling what its turn used.
See `eca-chat-turn-usage-format'."
  :group 'eca)

(defface eca-chat-command-description-face
  '((t :inherit font-lock-comment-face))
  "Face for the descriptions in chat command completion."
  :group 'eca)

(defface eca-chat-approval-modeline-face
  '((((background dark))  :background "#4a4000")
    (((background light)) :background "#fff8dc"))
  "Face for modeline when approval is pending."
  :group 'eca)

(defface eca-tab-inactive-face
  '((t :inherit shadow))
  "Face for non-selected idle tab-line tabs."
  :group 'eca)

(defface eca-chat-tab-active-face
  '((t :inherit warning))
  "Face for selected active chat tabs.
Active means loading or pending approval."
  :group 'eca)

(defface eca-chat-tab-inactive-active-face
  '((((background dark))  :foreground "#b8860b")
    (((background light)) :foreground "#8b6914"))
  "Face for non-selected active chat tabs.
A dimmer yellow for loading/approval tabs that
are not currently selected."
  :group 'eca)

(defface eca-chat-tab-unread-face
  '((t :inherit success :weight bold))
  "Face for chat tabs with a finished response not yet seen."
  :group 'eca)

(defface eca-chat-flag-face
  '((t :inherit font-lock-number-face))
  "Face for flag markers in chat."
  :group 'eca)

(defface eca-chat-flag-bar-face
  '((t :inherit eca-chat-flag-face))
  "Face for the bar along the line of flags in chat."
  :group 'eca)

(defface eca-chat-flag-action-face
  '((t :inherit font-lock-comment-face :slant normal))
  "Face for the actions on the line of flags.
In the color of comments: the line has no background of its own to
match, unlike the header of user messages, whose actions take the
color of their bar, see `eca-chat-user-message-action-face'."
  :group 'eca)

(define-obsolete-face-alias 'eca-chat-rollback-face
  'eca-chat-flag-action-face "0.12.0")

(defface eca-chat-question-face
  '((t :inherit font-lock-string-face :weight bold))
  "Face for the question text in ask-question blocks."
  :group 'eca)

(defface eca-chat-question-option-face
  '((t :inherit font-lock-function-name-face :underline t))
  "Face for selectable option labels in ask-question blocks."
  :group 'eca)

(defface eca-chat-question-description-face
  '((t :inherit font-lock-comment-face))
  "Face for option descriptions in ask-question blocks."
  :group 'eca)

;; Internal

(defvar-local eca-chat--closed nil)

(defvar-local eca-chat--history '())
(defvar-local eca-chat--history-index -1)

(defvar-local eca-chat--welcome-shown nil
  "Non-nil when this buffer still displays the welcome banner.
Set when the welcome message and resume link are inserted in
`eca-chat-mode'; cleared by `eca-chat--clear'.  Used to decide
whether the first user prompt should erase the banner first.")

(defvar-local eca-chat--prompt-after-clear nil
  "Prompt text to restore after the next server-initiated clear.
Set by `eca-chat--rollback' so the rolled-back user message and
any prompt draft survive the `chat/cleared' redraw; consumed
once by `eca-chat-cleared'.")
(defvar-local eca-chat--id nil)
(defvar-local eca-chat--title nil)
(defvar-local eca-chat--custom-title nil)
(defvar-local eca-chat--selected-model nil)
(defvar-local eca-chat--selected-agent nil)
(defvar-local eca-chat--selected-variant nil)
(defvar-local eca-chat--available-variants nil)
(defvar-local eca-chat--selected-trust nil)
(defvar-local eca-chat--last-request-id 0)
(defvar-local eca-chat--spinner-string "")
(defvar-local eca-chat--spinner-timer nil)
(defvar-local eca-chat--prompt-start-time nil
  "Start time of the current prompt, from `current-time'.")
(defvar-local eca-chat--turn-duration-secs nil
  "Duration in seconds of the last completed turn.")
(defvar-local eca-chat--turn-usage-told nil
  "Non-nil once the line under the last answer tells its turn's time or speed.
Set when that line shows for a turn that ended, nil again when the
next turn starts.  Meanwhile the mode line leaves out the
`:elapsed-time' and `:tps' modules, which would tell them again.
See `eca-chat--insert-turn-usage'.")
(defvar-local eca-chat--turn-sources nil
  "The sources cited by the answer of the running turn, newest first.
Each is a (URL . TITLE) cons.  See `eca-chat--insert-turn-sources'.")
(defvar-local eca-chat--modeline-timer nil
  "Timer that refreshes the mode-line every second during loading.")
(defvar-local eca-chat--mode-line-layout-cache nil
  "Cons of the key and value of the last `eca-chat--mode-line-layout'.")
(defvar eca-chat--theme-generation 0
  "Count of theme switches, to invalidate caches of rendered widths.")
(defvar-local eca-chat--line-cache nil
  "Cached header and mode lines, see `eca-chat--cached-line'.
Alist mapping live windows to alists of (BUILD . (SESSION KEY VALUE)).")
(defvar-local eca-chat--has-timeline-entries 'dirty
  "Cached result of `eca-chat--header-has-timeline-p'.
Either a boolean or the symbol `dirty' when `eca-chat-expandable--id->ov'
must be rescanned.")

(defvar-local eca-chat--tool-call-elapsed-times (make-hash-table :test 'equal)
  "Mapping tool-call ID to `current-time' when toolCallRunning was received.")
(defvar-local eca-chat--tool-call-elapsed-timer nil
  "Repeating timer that updates elapsed-time display for running tool calls.")
(defvar-local eca-chat--background-jobs nil
  "Alist of the tool calls of the chat that started a background job.
Each is (ID . (:content CONTENT :parent-id PARENT-ID :roots ROOTS :job
JOB)): the toolCalled CONTENT of the tool call ID, the subagent tool
call it is nested in, if any, the workspace ROOTS to draw it with and
the last JOB the server told of, or nil when it didn't.")
(defvar-local eca-chat--background-job-timer nil
  "Repeating timer showing how long the background jobs have run.")
(defvar-local eca-chat--awaiting-tool-call-ids nil
  "Ids of tool calls shown in this chat that may still ask for approval.
A tool call is added when prepared or run and removed once it starts
running, is called or is rejected.  Forgotten when the chat goes idle.")
(defvar-local eca-chat--accept-batch nil
  "Tool calls `eca-chat-tool-call-accept-all' still has to approve.
A plist (:save SAVE :ids IDS): each tool call of IDS is approved
when it asks for manual approval, with SAVE as the
`chat/toolCallApprove' :save value, or none when SAVE is nil.
Nil when no batch is being accepted.")

(defvar-local eca-chat--table-resize-timer nil)
(defvar-local eca-chat--stream-pending-chunks nil
  "Pending top-level assistant text chunks for buffered stream rendering.")
(defvar-local eca-chat--stream-flush-timer nil
  "Timer that flushes pending assistant stream text.")
(defvar-local eca-chat--fontify-timer nil
  "Idle timer that defers `font-lock-ensure' during streaming.")
(defvar-local eca-chat--progress-text "")
(defvar-local eca-chat--progress-start-time nil)
(defvar-local eca-chat--last-user-message-pos nil)
(defvar-local eca-chat--last-response-copy-start nil
  "Buffer position where the latest assistant response starts.")
(defvar-local eca-chat--last-response-copy-kind nil
  "Kind of latest top-level assistant content for copy scoping.")
(defvar-local eca-chat--chat-loading nil)
(defvar-local eca-chat--unread nil
  "Non-nil when the last prompt finished while this buffer was not visible.")
(defvar-local eca-chat--session-cost nil)
(defvar-local eca-chat--quota nil)
(defvar-local eca-chat--message-cost nil)
(defvar-local eca-chat--message-input-tokens nil)
(defvar-local eca-chat--message-output-tokens nil)
(defvar-local eca-chat--message-output-tps nil
  "Output tokens per second of the last model response, or nil.
From the `messageOutputTps' field of the `usage' content, absent
when the server could not measure it, e.g. non-streamed requests.")
(defvar-local eca-chat--session-tokens nil)
(defvar-local eca-chat--session-limit-context nil)
(defvar-local eca-chat--session-limit-output nil)
(defvar-local eca-chat--session-auto-compact-percentage nil
  "Context-window percentage at which the server auto-compacts.
Nil when auto-compaction is disabled or unknown.")
(defvar-local eca-chat--context-breakdown nil
  "Latest context-window usage breakdown plist for the current chat.
Keys: :categories (vector of :name/:tokens plists), :usedTokens,
:freeTokens and :contextLimit, as sent in the `usage' content.")
(defvar-local eca-chat--context-bar-cache-key nil
  "Cache key for the rendered context-usage mode-line bar.")
(defvar-local eca-chat--context-bar-cache-value nil
  "Cached rendered context-usage mode-line bar string.")
(defvar-local eca-chat--queued-prompt nil)
(defvar-local eca-chat--steered-prompt nil)
(defvar-local eca-chat--subagent-chat-id->tool-call-id (make-hash-table :test 'equal)
  "Hash table mapping subagent chatId to the parent tool call expandable block id.")
(defvar-local eca-chat--subagent-usage (make-hash-table :test 'equal)
  "Hash table mapping tool-call-id to a plist (:session-tokens N :context-limit N).
Stores the latest usage data received for each running subagent.")

(defvar-local eca-chat--history-before-cursor nil
  "Opaque cursor for loading the older history page, or nil at the start.")
(defvar-local eca-chat--history-after-cursor nil
  "Opaque cursor for loading the newer history page, or nil at the tail.")
(defvar-local eca-chat--history-compaction-cursor nil
  "Opaque cursor at the last compaction boundary, or nil when never compacted.")
(defvar-local eca-chat--history-total nil
  "Total number of messages in the full chat history, from pagination meta.")
(defvar-local eca-chat--history-loading nil
  "Non-nil while an older-history page request is in flight.")

(defvar-local eca-chat--server-version nil
  "Cached ECA server version string for mode-line display.")

(defvar-local eca-chat--task-state nil
  "Current task state plist with :goal and :tasks.
Each task is a plist with :id, :content, :status, :priority, etc.")

(defvar-local eca-chat--stopping-safety-timer nil
  "Safety timer to force-clear \='stopping state.
Used when server never responds to stop request.")

(defvar-local eca-chat--pending-questions nil
  "Unanswered questions, oldest first.
Parallel `ask_user' tool calls leave several pending at once.  Each
is a plist with :session :request :question :options :tool-call-id
:allow-freeform, and :block-ov, the overlay of its block when it has
no tool call block to render in.")

(defvar-local eca-chat--prompt-answers-question nil
  "Whether the prompt text answers a question: it shows its prefix then.")

;; Buffer-local caches for singleton overlays.  The chat buffer
;; contains a fixed set of overlays that are created once at chat
;; setup (prompt-area, prompt-field, progress-area, context-area,
;; task-area).  Each lookup
;; historically scanned every overlay in the buffer via
;; `(overlays-in (point-min) (point-max))', which scales linearly
;; with chat length and is exercised on every streamed chunk.
;; Caching the overlay reference per buffer turns those lookups
;; into O(1).  The cache is invalidated automatically when the
;; cached overlay is deleted (its `overlay-buffer' becomes nil)
;; and explicitly in `eca-chat--clear'.
(defvar-local eca-chat--prompt-area-ov-cache nil)
(defvar-local eca-chat--prompt-field-ov-cache nil)
(defvar-local eca-chat--progress-area-ov-cache nil)
(defvar-local eca-chat--context-area-ov-cache nil)
(defvar-local eca-chat--task-area-ov-cache nil)


(defvar eca-chat--new-chat-id 0)

(defvar eca--chat-init-session nil
  "Dynamically bound session during `eca-chat-mode' initialization.")

(defvar eca--chat-init-skip-welcome nil
  "When non-nil, skip welcome message during `eca-chat-mode' init.
Bound while creating a buffer for a server-initiated chat (resume,
fork) whose content will be streamed in next, so the welcome text
and resume link are not left behind under the replayed messages.")

(defun eca-chat-new-buffer-name (session)
  "Return the chat buffer name for SESSION."
  (format "<eca-chat[%s]:%s:%s>"
          (eca--session-project-name session)
          (eca--session-id session)
          eca-chat--new-chat-id))

(defvar eca-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map markdown-mode-map)
    (define-key map (kbd "S-<return>") #'eca-chat--key-pressed-newline)
    (define-key map (kbd "C-<return>") #'eca-chat--key-pressed-queue)
    (define-key map (kbd "C-<up>") #'eca-chat--key-pressed-previous-prompt-history)
    (define-key map (kbd "C-<down>") #'eca-chat--key-pressed-next-prompt-history)
    (define-key map (kbd "RET") #'eca-chat--key-pressed-return)
    ;; evil-collection (and Spacemacs) bind RET to `markdown-do' in normal
    ;; state on `markdown-mode-map', which this map inherits and evil
    ;; ranks above it.  `markdown-do' follows links but inserts a GFM
    ;; checkbox anywhere else, e.g. next to a question option.  Remap it
    ;; so RET ends in the chat handler whichever keymap resolved it.
    (define-key map [remap markdown-do] #'eca-chat--key-pressed-return)
    (define-key map (kbd "C-c C-<return>") #'eca-chat-send-prompt-at-chat)
    ;; Bind only TAB, never the raw <tab> function-key event: binding
    ;; <tab> would block Emacs's <tab> -> TAB key translation in GUI
    ;; frames and shadow completion UIs' TAB bindings (e.g. corfu-map),
    ;; so TAB could not accept the selected candidate.  See #281.
    (define-key map (kbd "TAB") #'eca-chat--key-pressed-tab)
    (define-key map (kbd "C-c C-k") #'eca-chat-reset)
    (define-key map (kbd "C-c C-S-k") #'eca-chat-delete)
    (define-key map (kbd "C-c C-l") #'eca-chat-clear)
    (define-key map (kbd "C-c C-t") #'eca-chat-toggle-trust)
    (define-key map (kbd "C-c C-S-t") #'eca-chat-talk)
    ;; Terminals send C-@ for C-SPC.
    (define-key map (kbd "C-c C-SPC") #'eca-chat-dictate)
    (define-key map (kbd "C-c C-@") #'eca-chat-dictate)
    (define-key map (kbd "C-c C-S-b") #'eca-chat-select-agent)
    (define-key map (kbd "C-c C-b") #'eca-chat-cycle-agent)
    (define-key map (kbd "C-c C-m") #'eca-chat-select-model)
    (define-key map (kbd "C-c C-S-m") #'eca-mcp-toggle-server)
    (define-key map (kbd "C-c C-v") #'eca-chat-select-variant)
    (define-key map (kbd "C-c C-n") #'eca-chat-new)
    (define-key map (kbd "C-c C-f") #'eca-chat-select)
    (define-key map (kbd "C-c C-p") #'eca-chat-repeat-prompt)
    (define-key map (kbd "C-c C-d") #'eca-chat-clear-prompt)
    (define-key map (kbd "C-c C-w") #'eca-chat-copy-at-point)
    (define-key map (kbd "C-c C-S-h") #'eca-chat-timeline)
    (define-key map (kbd "C-c C-S-o") #'eca-chat-load-older-history)
    (define-key map (kbd "C-c C-a") #'eca-chat-tool-call-accept-all)
    (define-key map (kbd "C-c C-S-a") #'eca-chat-tool-call-accept-next)
    (define-key map (kbd "C-c C-y") #'eca-chat-tool-call-accept-all-and-remember)
    (define-key map (kbd "C-c C-r") #'eca-chat-tool-call-reject-next)
    (define-key map (kbd "C-c C-S-r") #'eca-chat-rename)
    (define-key map (kbd "C-c .") #'eca-transient-menu)
    (define-key map (kbd "C-c C-,") #'eca-settings)
    (define-key map (kbd "C-c C-<up>") #'eca-chat-go-to-prev-user-message)
    (define-key map (kbd "C-c C-<down>") #'eca-chat-go-to-next-user-message)
    (define-key map (kbd "C-c <up>") #'eca-chat-go-to-prev-expandable-block)
    (define-key map (kbd "C-c <down>") #'eca-chat-go-to-next-expandable-block)
    (define-key map (kbd "C-c <tab>") #'eca-chat-toggle-expandable-block)
    ;; The chevrons of top-level blocks, see
    ;; `eca-chat-expandable-block-chevrons'.
    (define-key map [left-margin mouse-1] #'eca-chat-expandable-toggle-at-margin)
    ;; Emacs 30 bound these in `tab-line-mode-map', but Emacs 31 only
    ;; binds them globally under `global-tab-line-mode', so the
    ;; buffer-local chat tab-line lost them.  Bind them explicitly.
    (define-key map (kbd "C-x <left>") #'eca-chat-previous-tab)
    (define-key map (kbd "C-x <right>") #'eca-chat-next-tab)
    (define-key map (kbd "C-x C-<left>") #'eca-chat-previous-tab)
    (define-key map (kbd "C-x C-<right>") #'eca-chat-next-tab)
    ;; Inline image size, of the image at point or else the last one
    ;; of the chat.  Uses `C-c C-z' as the prefix because `C-c
    ;; <letter>' sequences are reserved for users by the Emacs key
    ;; binding conventions; `C-c' followed by a control character is
    ;; reserved for major modes.  `=' is a no-Shift alias for `+' so
    ;; users on US layouts don't need to press Shift.
    (define-key map (kbd "C-c C-z t") #'eca-chat-image-toggle-size)
    (define-key map (kbd "C-c C-z +") #'eca-chat-image-zoom-in)
    (define-key map (kbd "C-c C-z =") #'eca-chat-image-zoom-in)
    (define-key map (kbd "C-c C-z -") #'eca-chat-image-zoom-out)
    (define-key map (kbd "C-c C-z 0") #'eca-chat-image-zoom-reset)
    (define-key map (kbd "C-c C-z s") #'eca-chat-save-image-at-point)
    map)
  "Keymap used by `eca-chat-mode'.")

(defun eca-chat--get-last-buffer (session)
  "Get the eca chat buffer for SESSION."
  (or (when-let* ((last-buff (eca--session-last-chat-buffer session)))
        (when (buffer-live-p last-buff)
          last-buff))
      (get-buffer (eca-chat-new-buffer-name session))))

(defun eca-chat--get-active-buffer (session)
  "Return the active chat buffer for SESSION.
Prefer the current buffer when it is a live registered chat for
SESSION; otherwise return the session's last chat buffer."
  (if (and (derived-mode-p 'eca-chat-mode)
           (not eca-chat--closed)
           (memq (current-buffer) (eca-vals (eca--session-chats session))))
      (current-buffer)
    (eca-chat--get-last-buffer session)))

(defun eca-chat--create-buffer (session)
  "Create the eca chat buffer for SESSION.
The buffer's `default-directory' is the session's first workspace
folder, not the one inherited from the current buffer: for a new
session this runs from the async `initialize' callback, when the
caller's `default-directory' is no longer in effect (#323)."
  (let ((buffer (get-buffer-create
                 (generate-new-buffer-name (eca-chat-new-buffer-name session)))))
    (when-let* ((dir (car (eca--session-workspace-folders session))))
      (with-current-buffer buffer
        (setq-local default-directory (file-name-as-directory dir))))
    buffer))

(defun eca-chat--get-chat-buffer (session chat-id)
  "Get chat buffer for SESSION and CHAT-ID, or nil when none registered.
Since the client now generates the chat-id at buffer creation
time (see `eca-chat-open'), every known chat is registered under
its real id and there is no `'empty' placeholder to migrate from."
  (eca-get (eca--session-chats session) chat-id))

(defun eca-chat--sibling-chat-buffer (session buffer)
  "Return the chat buffer to focus when BUFFER is closed in SESSION.
Prefers the previous chat (the tab to the left of BUFFER); when
BUFFER is the leftmost chat, returns the next one (to the right).
When BUFFER is not registered, returns any other live chat.
Returns nil when SESSION has no other live chat."
  (let* ((chats (-filter #'buffer-live-p
                         (eca-chat--session-chats-oldest-first session)))
         (pos (cl-position buffer chats)))
    (cond
     ((null pos) (-first (lambda (b) (not (eq b buffer))) chats))
     ((> pos 0) (nth (1- pos) chats))
     ((< (1+ pos) (length chats)) (nth (1+ pos) chats))
     (t nil))))

(defun eca-chat--switch-windows (buffer other)
  "Switch the windows showing BUFFER, on any frame, to OTHER.
Each window keeps its dedication flag, so the dedicated chat window
keeps showing a chat instead of falling back to an unrelated buffer."
  (dolist (win (get-buffer-window-list buffer nil t))
    (let ((dedicated (window-dedicated-p win)))
      (set-window-dedicated-p win nil)
      (set-window-buffer win other)
      (set-window-dedicated-p win dedicated))))

(defun eca-chat--switch-windows-to-sibling (session buffer)
  "Switch any window showing BUFFER to a sibling chat of SESSION.
Updates the session `last-chat-buffer' and preserves each window's
dedication flag so the dedicated chat window keeps showing a chat
instead of falling back to an unrelated buffer.  Returns the
sibling buffer switched to, or nil when SESSION has no other chat."
  (when-let* ((other (eca-chat--sibling-chat-buffer session buffer)))
    (setf (eca--session-last-chat-buffer session) other)
    (eca-chat--switch-windows buffer other)
    other))

(defun eca-chat--user-initiated-kill-p ()
  "Return non-nil when the current command is closing this live chat.
Only explicit kill commands and eca's own commands count, so that
incidental `kill-buffer' calls from unrelated code do not tear the
chat down.  Chats already marked `eca-chat--closed', and buffers
without a chat id, are never considered."
  (and (or (eq #'kill-current-buffer this-command)
           (eq #'kill-buffer this-command)
           (and (symbolp this-command)
                (string-prefix-p "eca-" (symbol-name this-command))))
       eca-chat--id
       (not eca-chat--closed)))

(defun eca-chat--on-buffer-killed ()
  "Handle killing of the current chat buffer.
Switches any window showing this chat to a sibling chat (so a
dedicated chat window is not replaced by an unrelated buffer such
as settings) and drops the chat from the session registry.  The
chat is never deleted server-side: it stays resumable and the
server retention cleanup takes care of old chats.  Delete
explicitly with `eca-chat-delete' or the /delete-chat command."
  (eca-chat--spinner-stop)
  (when (eca-chat--user-initiated-kill-p)
    (eca-chat--stream-flush)
    (let ((buffer (current-buffer))
          (chat-id eca-chat--id))
      (when-let* ((session (ignore-errors (eca-session))))
        (eca-chat--switch-windows-to-sibling session buffer)
        (setf (eca--session-chats session)
              (eca-dissoc (eca--session-chats session) chat-id))
        (eca-chat--invalidate-tab-line-cache session)
        (eca-chat--force-tab-line-update)
        (eca-chat--notify-status-changed session)))))

(defun eca-chat--insert (&rest contents)
  "Insert CONTENTS reseting undo-list to avoid buffer inconsistencies."
  (let ((inhibit-read-only t))
    (apply #'insert contents))
  (setq-local buffer-undo-list nil))

(defmacro eca-chat--with-overlays-pushed-past (pos &rest body)
  "Run BODY, which inserts text at POS, keeping overlays after it.
Overlays starting at POS would otherwise stay in front of the inserted
text.  A nil POS runs BODY unchanged."
  (declare (indent 1) (debug t))
  (let ((p (gensym "pos-"))
        (ovs (gensym "ovs-"))
        (size (gensym "size-")))
    `(let* ((,p ,pos)
            (,ovs (when ,p
                    (mapcar (lambda (o) (cons o (overlay-end o)))
                            (-filter (lambda (o) (= (overlay-start o) ,p))
                                     (overlays-in ,p ,p)))))
            (,size (buffer-size)))
       (prog1 (progn ,@body)
         (let ((delta (- (buffer-size) ,size)))
           (when (> delta 0)
             (dolist (entry ,ovs)
               (let ((o (car entry)))
                 (when (overlay-buffer o)
                   (move-overlay o (+ ,p delta)
                                 (if (= (cdr entry) ,p)
                                     (+ ,p delta)
                                   (overlay-end o))))))))))))

(defun eca-chat--spinner-start (callback)
  "Start modeline spinner calling CALLBACK when updating.
Skip the ticks run where the text must not change, see
`eca--text-change-unsafe-p': CALLBACK renders the spinner in the
buffer."
  (let ((buffer (current-buffer)))
    (setq eca-chat--spinner-timer
          (run-with-timer
           0 0.5
           (lambda ()
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (when (and eca-chat--spinner-timer
                            (not (eca--text-change-unsafe-p)))
                   (setq eca-chat--spinner-string
                         (if (= 3 (length eca-chat--spinner-string))
                             "."
                           (concat eca-chat--spinner-string ".")))
                   (funcall callback)))))))))

(defun eca-chat--spinner-stop ()
  "Stop the spinner and clear the current progress status."
  (when eca-chat--spinner-timer
    (cancel-timer eca-chat--spinner-timer)
    (setq eca-chat--spinner-timer nil))
  (setq eca-chat--spinner-string ""
        eca-chat--progress-text ""
        eca-chat--progress-start-time nil))

(defun eca-chat--time->presentable-time (ms)
  "Return a propertized presentable time for MS."
  (let ((secs (/ ms 1000)))
    (propertize (eca-chat--format-duration secs)
                'font-lock-face 'eca-chat-time-face)))

(defun eca-chat--elapsed-time-string (start-time)
  "Return a propertized elapsed-time string since START-TIME.
Uses `eca-chat--format-duration' for display, with
`eca-chat-time-face' and a `eca-chat--elapsed-time' text
property so the timer can locate it."
  (let* ((elapsed (floor (float-time (time-subtract (current-time) start-time))))
         (str (concat " " (propertize (eca-chat--format-duration elapsed)
                                      'font-lock-face 'eca-chat-time-face))))
    (propertize str 'eca-chat--elapsed-time t)))

(defun eca-chat--tool-call-elapsed-start (id)
  "Start tracking elapsed time for tool call ID.
Records current time (only on first call for ID) and ensures the shared
update timer is running.  The timer skips the ticks run where the text
must not change, see `eca--text-change-unsafe-p'."
  (unless (gethash id eca-chat--tool-call-elapsed-times)
    (puthash id (current-time) eca-chat--tool-call-elapsed-times))
  (unless eca-chat--tool-call-elapsed-timer
    (let ((buf (current-buffer))
          (timer nil))
      (setq timer
            (run-with-timer
             1 1
             (lambda ()
               (if (buffer-live-p buf)
                   (unless (eca--text-change-unsafe-p)
                     (with-current-buffer buf
                       (eca-chat--tool-call-elapsed-tick)))
                 ;; Buffer was killed — cancel ourselves to avoid leak
                 (cancel-timer timer)))))
      (setq eca-chat--tool-call-elapsed-timer timer))))

(defun eca-chat--tool-call-elapsed-stop (id)
  "Stop tracking elapsed time for tool call ID.
Cancels the shared timer when no more tool calls are being tracked."
  (remhash id eca-chat--tool-call-elapsed-times)
  (when (and eca-chat--tool-call-elapsed-timer
             (zerop (hash-table-count eca-chat--tool-call-elapsed-times)))
    (cancel-timer eca-chat--tool-call-elapsed-timer)
    (setq eca-chat--tool-call-elapsed-timer nil)))

(defun eca-chat--tool-call-elapsed-tick ()
  "Timer callback: update elapsed-time display for all running tool call."
  (eca-chat--allow-write
   (maphash
    (lambda (id start-time)
      (when-let* ((ov-label (eca-chat--get-expandable-content id)))
        (let* ((label-start (overlay-start ov-label))
               (ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content))
               (new-time (eca-chat--elapsed-time-string start-time)))
          (when ov-content
            (let ((label-end (1- (overlay-start ov-content))))
              (save-excursion
                ;; Find the text span with eca-chat--elapsed-time property
                (goto-char label-start)
                (let ((prop-start (text-property-any label-start label-end
                                                     'eca-chat--elapsed-time t)))
                  (when prop-start
                    (let ((prop-end (next-single-property-change
                                     prop-start 'eca-chat--elapsed-time nil label-end)))
                      (goto-char prop-start)
                      (delete-region prop-start prop-end)
                      (insert new-time)))))))
          ;; Keep the overlay property in sync so that functions which
          ;; rebuild the label from stored properties (e.g.
          ;; eca-chat--update-parent-subagent-status) use the latest value.
          (when (overlay-get ov-label 'eca-chat--tool-call-time)
            (overlay-put ov-label 'eca-chat--tool-call-time new-time)))))
    eca-chat--tool-call-elapsed-times)))

(defun eca-chat--tool-call-elapsed-stop-all ()
  "Cancel the elapsed-time timer and clear all tracked tool call."
  (when eca-chat--tool-call-elapsed-timer
    (cancel-timer eca-chat--tool-call-elapsed-timer)
    (setq eca-chat--tool-call-elapsed-timer nil))
  (clrhash eca-chat--tool-call-elapsed-times))

;;;; Background jobs

(defconst eca-chat--background-job-name-max-width 30
  "The widest the name of a background job shows in its button.")

(defun eca-chat--background-job (jobs tool-call-id)
  "Return the job of JOBS that the tool call TOOL-CALL-ID started, or nil."
  (seq-find (lambda (job) (equal tool-call-id (plist-get job :toolCallId)))
            jobs))

(defun eca-chat--background-job-running-p (job)
  "Return non-nil when the background JOB runs."
  (equal "running" (plist-get job :status)))

(defun eca-chat--background-job-face (job)
  "Return the face telling the state of the background JOB, or of none."
  (pcase (plist-get job :status)
    ("running" 'eca-chat-tool-call-job-running-face)
    ("completed" 'eca-chat-tool-call-success-face)
    ("failed" 'eca-chat-tool-call-error-face)
    (_ 'eca-chat-tool-call-job-killed-face)))

(defun eca-chat--background-job-name (content job)
  "Return the name of JOB, the background job of tool call CONTENT.
That is the description the model gave the job, else its id."
  (or (seq-find (lambda (name) (and (stringp name) (not (string-blank-p name))))
                (list (plist-get job :summary)
                      (plist-get (plist-get content :arguments) :background)))
      (plist-get job :id)
      "background job"))

(defun eca-chat--background-job-duration (job)
  "Return how long the background JOB ran, or has been running, or nil."
  (when-let* ((secs (or (and (eca-chat--background-job-running-p job)
                             (eca-jobs--elapsed-seconds (plist-get job :startedAt)))
                        (eca-jobs--parse-elapsed (plist-get job :elapsed)))))
    (eca-chat--format-duration secs)))

(defun eca-chat--background-job-status (session content job)
  "Return the status of CONTENT, a tool call that started background JOB.
It tells JOB in the label of the tool call, instead of the time the
tool call took: a button in the color of the state of JOB, which the
bar of the block takes too, with the name of JOB, how it ended, if it
did, and how long it ran, like \"tests  exit 1 · 48s\".  The button
shows the output of JOB from the server of SESSION.  A running JOB
counts its time, see `eca-chat--background-job-tick', and gets a
button killing it too.  JOB is nil when the chat doesn't know it, like
for a chat resumed after ECA restarted: the button then only tells its
name and does nothing.  Return nil when CONTENT failed without a JOB,
whose tool call looks like any failed one."
  (unless (and (null job) (plist-get content :error))
    (let* ((status (plist-get job :status))
           (running? (eca-chat--background-job-running-p job))
           (face (eca-chat--background-job-face job))
           (job-id (plist-get job :id))
           (name (eca-chat--background-job-name content job))
           (title (if (equal name job-id) job-id (format "%s (%s)" job-id name)))
           (outcome (pcase status
                      ("failed" (if-let* ((code (plist-get job :exitCode)))
                                    (format "exit %s" code)
                                  "failed"))
                      ("killed" "killed")))
           (duration (and job (eca-chat--background-job-duration job)))
           (symbol (when eca-chat-show-tool-call-status-symbols
                     (pcase status
                       ("running" eca-chat-mcp-tool-call-loading-symbol)
                       ("completed" eca-chat-mcp-tool-call-success-symbol)
                       ("failed" eca-chat-mcp-tool-call-error-symbol))))
           (text (propertize
                  (concat (when symbol (concat symbol " "))
                          (truncate-string-to-width
                           name eca-chat--background-job-name-max-width nil nil "…")
                          (when (or outcome duration) "  ")
                          outcome
                          (when (and outcome duration) " · ")
                          (when duration
                            ;; Where the time counts, see
                            ;; `eca-chat--background-job-tick'.
                            (propertize duration 'eca-chat--job-duration running?)))
                  'font-lock-face face))
           (button (if job-id
                       (eca-buttonize eca-chat-mode-map text
                                      (lambda ()
                                        (eca-jobs--view-output-by-id session job-id)))
                     (eca--button-pill text))))
      (add-text-properties 0 (length button)
                           (list 'eca-chat-expandable-bar-face face
                                 'help-echo (if job-id
                                                (format "Show the output of job %s" title)
                                              name))
                           button)
      (concat
       button
       (when (and running? job-id)
         (let ((kill (eca-buttonize
                      eca-chat-mode-map
                      (propertize "kill" 'font-lock-face 'eca-jobs-button-kill-face)
                      (lambda ()
                        (when (y-or-n-p (format "Kill job %s? " title))
                          (eca-jobs--kill session job-id))))))
           (add-text-properties 0 (length kill)
                                (list 'help-echo (format "Kill job %s" title))
                                kill)
           (concat " " kill)))))))

(defun eca-chat--track-background-job (session content parent-id roots)
  "Keep CONTENT, a tool call that started a background job, to tell it.
The job outlives the tool call: its label tells the job as SESSION
does, see `eca-chat--update-background-jobs'.  PARENT-ID and ROOTS
are those to draw CONTENT with, see
`eca-chat--render-called-tool-call'."
  (let ((id (plist-get content :id)))
    (setf (alist-get id eca-chat--background-jobs nil nil #'equal)
          (list :content content :parent-id parent-id :roots roots
                :job (eca-chat--background-job (eca--session-jobs session) id))))
  (eca-chat--background-job-timer-ensure))

(defun eca-chat--background-job-key (job)
  "Return what the label of the tool call of background JOB tells of it."
  (when job
    (list (plist-get job :id)
          (plist-get job :status)
          (plist-get job :summary)
          (plist-get job :exitCode)
          ;; A running job counts its time from its start.
          (if (eca-chat--background-job-running-p job)
              (plist-get job :startedAt)
            (plist-get job :elapsed)))))

(defun eca-chat--update-background-jobs (session)
  "Redraw the tool calls of the chat whose background job changed.
The jobs are those of SESSION, which the server just told.  The ones
of subagents show in the chat of their parent, so are redrawn too.
A job the server no longer tells, once the model learned how it
ended, keeps its last state."
  (let ((jobs (eca--session-jobs session)))
    (eca-chat--allow-write
     (dolist (entry eca-chat--background-jobs)
       (when-let* ((job (eca-chat--background-job jobs (car entry)))
                   ((not (equal (eca-chat--background-job-key job)
                                (eca-chat--background-job-key
                                 (plist-get (cdr entry) :job))))))
         (setcdr entry (plist-put (cdr entry) :job job))
         (eca-chat--render-called-tool-call
          session (plist-get (cdr entry) :content)
          (plist-get (cdr entry) :parent-id) (plist-get (cdr entry) :roots))))))
  (eca-chat--background-job-timer-ensure))

(defun eca-chat--show-background-job-duration (start end duration)
  "Show DURATION over the text between START and END.
That text tells how long a background job has been running, in the
label of its tool call.  An overlay draws DURATION over it, leaving
the text as it is: changing the text resets the undo of the prompt,
see `eca-chat--insert', so every second it would leave nothing to
undo there."
  (let* ((ov (or (seq-find (lambda (ov) (overlay-get ov 'eca-chat--job-duration))
                           (overlays-in start end))
                 (let ((ov (make-overlay start end nil t nil)))
                   (overlay-put ov 'eca-chat--job-duration t)
                   ;; Gone with the label, when it is drawn again.
                   (overlay-put ov 'evaporate t)
                   ov)))
         (shown (or (overlay-get ov 'display)
                    (buffer-substring-no-properties start end))))
    (unless (string= shown duration)
      (overlay-put ov 'display
                   (propertize duration 'face (get-text-property start 'face))))))

(defun eca-chat--background-job-tick ()
  "Show how long the running background jobs of the chat have run.
Each one counts in the button telling it in the label of its tool
call, see `eca-chat--background-job-status'."
  (dolist (entry eca-chat--background-jobs)
    (let ((job (plist-get (cdr entry) :job)))
      (when-let* (((eca-chat--background-job-running-p job))
                  (duration (eca-chat--background-job-duration job))
                  (ov-label (eca-chat--get-expandable-content (car entry)))
                  (ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content))
                  (end (overlay-start ov-content))
                  (start (text-property-any (overlay-start ov-label) end
                                            'eca-chat--job-duration t)))
        (eca-chat--show-background-job-duration
         start
         (next-single-property-change start 'eca-chat--job-duration nil end)
         duration)))))

(defun eca-chat--background-job-timer-stop ()
  "Stop the timer showing how long the background jobs have run."
  (when eca-chat--background-job-timer
    (cancel-timer eca-chat--background-job-timer)
    (setq eca-chat--background-job-timer nil)))

(defun eca-chat--background-job-timer-ensure ()
  "Run the timer showing how long the background jobs have run, as needed.
It ticks every second while a job of the chat runs, across turns, see
`eca-chat--background-job-tick'.  It skips the ticks while the chat
doesn't show, and those run where the display must not change, see
`eca--text-change-unsafe-p'."
  (if (not (seq-some (lambda (entry)
                       (eca-chat--background-job-running-p
                        (plist-get (cdr entry) :job)))
                     eca-chat--background-jobs))
      (eca-chat--background-job-timer-stop)
    (unless eca-chat--background-job-timer
      (let ((buffer (current-buffer))
            (timer nil))
        (setq timer
              (run-with-timer
               1 1
               (lambda ()
                 (cond
                  ((not (buffer-live-p buffer))
                   (cancel-timer timer))
                  ((and (get-buffer-window buffer 'visible)
                        (not (eca--text-change-unsafe-p)))
                   (with-current-buffer buffer
                     (eca-chat--background-job-tick)))))))
        (setq eca-chat--background-job-timer timer)))))

(defun eca-chat--selection-session ()
  "Return the session providing defaults for the current chat."
  (or eca--chat-init-session
      (ignore-errors (eca-session))))

(defun eca-chat--agent ()
  "The chat agent considering default and user option."
  (or eca-chat-custom-agent
      (if (local-variable-p 'eca-chat--selected-agent)
          eca-chat--selected-agent
        (-some-> (eca-chat--selection-session)
          (eca--session-chat-default-agent)))))

(defun eca-chat--model ()
  "The chat model considering default and user option."
  (or eca-chat-custom-model
      (if (local-variable-p 'eca-chat--selected-model)
          eca-chat--selected-model
        (-some-> (eca-chat--selection-session)
          (eca--session-chat-default-model)))))

(defun eca-chat--normalize-variant (variant)
  "Return nil when VARIANT is the UI no-variant sentinel."
  (unless (equal variant "-")
    variant))

(defun eca-chat--variant ()
  "The chat variant for the current model."
  (eca-chat--normalize-variant
   (if (local-variable-p 'eca-chat--selected-variant)
       eca-chat--selected-variant
     (-some-> (eca-chat--selection-session)
       (eca--session-chat-default-variant)))))

(defun eca-chat--trust ()
  "Non-nil when trust mode is on, auto-accepts tool call."
  (if (local-variable-p 'eca-chat--selected-trust)
      eca-chat--selected-trust
    (-some-> (eca-chat--selection-session)
      (eca--session-chat-default-trust))))

(defun eca-chat--model-provider (model)
  "The provider of MODEL, \"provider/model\", or nil."
  (when-let* (((stringp model))
              (slash (string-search "/" model))
              ((> slash 0)))
    (substring model 0 slash)))

(defun eca-chat--transcription-available-p ()
  "Non-nil when the server can transcribe audio for the chat's model.
That's when the model's provider is one of the session's that do."
  (when-let* ((provider (eca-chat--model-provider (eca-chat--model)))
              (session (eca-chat--selection-session)))
    (and (member provider (eca--session-transcription-providers session)) t)))

(defun eca-chat--mcps-summary (session)
  "The summary of MCP servers for SESSION."
  (let* ((running 0) (starting 0) (failed 0)
         (propertize-fn (lambda (n face &optional add-slash?)
                          (unless (zerop n)
                            (concat
                             (propertize (number-to-string n) 'font-lock-face face)
                             (when add-slash? (propertize "/" 'font-lock-face 'font-lock-comment-face))))))
         (mcp-servers (eca-mcp-servers session)))
    (if (seq-empty-p mcp-servers)
        "0"
      (progn
        (seq-doseq (mcp-server mcp-servers)
          (pcase (plist-get mcp-server :status)
            ("running" (cl-incf running))
            ("starting" (cl-incf starting))
            ("requires-auth" (cl-incf starting))
            ("failed" (cl-incf failed))))
        (let ((result (concat (funcall propertize-fn failed 'error (or (> running 0) (> starting 0)))
                              (funcall propertize-fn starting 'warning (> running 0))
                              (funcall propertize-fn running 'success))))
          (if (string-empty-p result) "0" result))))))

(defcustom eca-chat-context-bar-width 16
  "Width in characters of the context-usage bar in the mode-line."
  :type 'integer
  :group 'eca)

(defcustom eca-chat-context-bar-show-compaction-marker t
  "Whether to mark the auto-compaction threshold on the context bar."
  :type 'boolean
  :group 'eca)

(defconst eca-chat--context-bar-marker-px 2
  "Width in pixels of the auto-compaction marker in graphical frames.")

(defconst eca-chat--context-category-faces
  '(("System prompt" . eca-chat-context-system-prompt-face)
    ("Rules" . eca-chat-context-rules-face)
    ("Skills" . eca-chat-context-skills-face)
    ("AGENTS.md" . eca-chat-context-agents-face)
    ("Tool definitions" . eca-chat-context-tool-definitions-face)
    ("Tool calls" . eca-chat-context-tool-calls-face)
    ("Conversation" . eca-chat-context-conversation-face))
  "Fallback alist mapping context category name to a bar face.
Only used when the server does not provide a per-category color.")

(defun eca-chat--context-category-face (name)
  "Return the bar face for category NAME."
  (or (cdr (assoc name eca-chat--context-category-faces))
      'eca-chat-context-conversation-face))

(defun eca-chat--context-category-face-spec (cat)
  "Return a face spec for category CAT, preferring its server color.
Falls back to the client face palette for older servers."
  (let ((color (plist-get cat :color)))
    (if (and (stringp color) (not (string-empty-p color)))
        (list :foreground color)
      (eca-chat--context-category-face (plist-get cat :name)))))

(defun eca-chat--context-category-color (cat)
  "Return the bar color (hex string) for category CAT.
Prefers the server color, falling back to the client face foreground."
  (let ((color (plist-get cat :color)))
    (or (and (stringp color) (not (string-empty-p color)) color)
        (face-foreground (eca-chat--context-category-face (plist-get cat :name))
                         nil t)
        "#888888")))

(defun eca-chat--context-free-face-spec (breakdown)
  "Return the face spec for the free portion from BREAKDOWN."
  (let ((color (plist-get breakdown :freeColor)))
    (if (and (stringp color) (not (string-empty-p color)))
        (list :foreground color)
      'eca-chat-context-free-face)))

(defun eca-chat--context-free-color (breakdown)
  "Return the free-portion color (hex string) from BREAKDOWN."
  (let ((color (plist-get breakdown :freeColor)))
    (or (and (stringp color) (not (string-empty-p color)) color)
        (face-foreground 'eca-chat-context-free-face nil t)
        "#5c6370")))

(defun eca-chat--context-bar-help (breakdown used free limit &optional compact-pct)
  "Build the help-echo legend for the context bar from BREAKDOWN.
USED, FREE and LIMIT are the aggregate token counts.  Each line is
prefixed with a colored swatch matching the bar so the colors map to
their category.  COMPACT-PCT, when set, notes the auto-compaction
threshold percentage."
  (let* ((nf #'eca-chat--number->friendly-number)
         ;; Prefer the server-provided emoji swatch (consistent with the
         ;; /context text); fall back to a colored block for older servers.
         (swatch (lambda (emoji spec)
                   (or emoji (propertize "█" 'face spec))))
         (head (if (and limit (> limit 0))
                   (format "Context: %s / %s (%d%%)"
                           (funcall nf used) (funcall nf limit)
                           (round (* 100 (/ (float used) limit))))
                 (format "Context: %s used" (funcall nf used))))
         (rows (mapconcat
                (lambda (cat)
                  (format " %s %s: %s"
                          (funcall swatch (plist-get cat :emoji)
                                   (eca-chat--context-category-face-spec cat))
                          (plist-get cat :name)
                          (funcall nf (or (plist-get cat :tokens) 0))))
                (append (plist-get breakdown :categories) nil)
                "\n")))
    (concat head "\n" rows
            (when (and free (> free 0))
              (format "\n %s Free space: %s"
                      (funcall swatch (plist-get breakdown :freeEmoji)
                               (eca-chat--context-free-face-spec breakdown))
                      (funcall nf free)))
            (when (and compact-pct (numberp compact-pct) (> compact-pct 0))
              (format "\nAuto-compaction at %s%%"
                      (if (= compact-pct (round compact-pct))
                          (number-to-string (round compact-pct))
                        (format "%.1f" compact-pct))))
            "\n\nClick to run /context")))

(defvar eca-chat--context-bar-mode-line-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'eca-chat-show-context)
    map)
  "Keymap for the modeline context-usage bar.")

(defconst eca-chat--context-bar-eighths
  ["" "▏" "▎" "▍" "▌" "▋" "▊" "▉" "█"]
  "Left-block glyphs indexed by eighths (0..8) for sub-cell precision.")

(defun eca-chat--context-bar-indices-by-tokens (tokens)
  "Return indices into TOKENS ordered by descending value."
  (mapcar #'car
          (sort (cl-loop for v in tokens for i from 0 collect (cons i v))
                (lambda (a b) (> (cdr a) (cdr b))))))

(defun eca-chat--context-bar-allocate (tokens cells)
  "Allocate CELLS whole cells across TOKENS by proportion.
Every positive entry gets at least one cell when CELLS allows it; the
result is a list of non-negative integers summing to CELLS (or to the
number of cells available when there are more categories than cells)."
  (let* ((n (length tokens))
         (positives (cl-count-if (lambda (tk) (> tk 0)) tokens)))
    (cond
     ((or (<= cells 0) (zerop positives)) (make-list n 0))
     ((<= cells positives)
      ;; Too tight for all: one cell each to the CELLS largest categories.
      (let ((out (make-list n 0)))
        (dolist (i (seq-take (eca-chat--context-bar-indices-by-tokens tokens) cells))
          (when (> (nth i tokens) 0) (setf (nth i out) 1)))
        out))
     (t
      ;; One cell per positive category, then the rest by proportion.
      (let* ((total (apply #'+ tokens))
             (remaining (- cells positives))
             (running 0) (prev 0)
             (extra (mapcar (lambda (tk)
                              (setq running (+ running tk))
                              (let ((cum (round (* remaining (/ (float running) total)))))
                                (prog1 (- cum prev) (setq prev cum))))
                            tokens)))
        (cl-mapcar (lambda (tk e) (+ (if (> tk 0) 1 0) e)) tokens extra))))))

(defun eca-chat--context-bar-edge-spec (categories alloc)
  "Return the face spec for the sub-cell edge given CATEGORIES and ALLOC."
  (let ((last nil))
    (cl-loop for cat in categories for n in alloc
             when (> n 0) do (setq last cat))
    (eca-chat--context-category-face-spec (or last (car categories)))))

(defun eca-chat--context-bar-chars (categories breakdown width frac &optional marker-frac)
  "Build the block-character context bar string for terminal frames.
CATEGORIES/BREAKDOWN carry the usage data, WIDTH is the cell count and
FRAC the used fraction (0..1).  The used/free edge uses a fractional
block for sub-cell precision.  MARKER-FRAC, when non-nil, draws the
auto-compaction threshold marker on the matching cell."
  (let* ((colored-exact (* width frac))
         (colored-cells (min width (floor colored-exact)))
         (edge-eighths (if (< colored-cells width)
                           (min 7 (max 0 (round (* 8 (- colored-exact colored-cells)))))
                         0))
         (tokens (mapcar (lambda (c) (max 0 (or (plist-get c :tokens) 0))) categories))
         (alloc (eca-chat--context-bar-allocate tokens colored-cells))
         (bar ""))
    (cl-loop for cat in categories for n in alloc
             when (> n 0)
             do (setq bar (concat bar (propertize (make-string n ?█)
                                                  'face (eca-chat--context-category-face-spec cat)))))
    (when (> edge-eighths 0)
      (setq bar (concat bar (propertize (aref eca-chat--context-bar-eighths edge-eighths)
                                        'face (eca-chat--context-bar-edge-spec categories alloc)))))
    (let ((free-cells (- width (length bar))))
      (when (> free-cells 0)
        (setq bar (concat bar (propertize (make-string free-cells ?█)
                                          'face (eca-chat--context-free-face-spec breakdown))))))
    (when (and marker-frac (> (length bar) 0))
      (let ((idx (min (1- (length bar))
                      (max 0 (floor (* width (min 1.0 (max 0.0 marker-frac))))))))
        (setq bar (concat (substring bar 0 idx)
                          (propertize "│" 'face 'eca-chat-context-compaction-marker-face)
                          (substring bar (1+ idx))))))
    bar))

(defun eca-chat--context-bar-pixels-insert-marker (segs marker-x)
  "Overlay the auto-compaction marker on SEGS near MARKER-X pixels.
SEGS is a list of (PX . COLOR); return a new list with the same total
width, the marker overwriting `eca-chat--context-bar-marker-px' pixels
clamped to stay fully visible."
  (let* ((total (apply #'+ 0 (mapcar #'car segs)))
         (mw (min eca-chat--context-bar-marker-px total))
         (m-start (max 0 (min marker-x (- total mw))))
         (m-end (+ m-start mw))
         (mcolor (or (face-foreground 'eca-chat-context-compaction-marker-face nil t)
                     "#888888"))
         (x 0)
         (out nil))
    (dolist (s segs)
      (let* ((px (car s)) (color (cdr s))
             (start x) (end (+ x px))
             (le (max start (min end m-start)))
             (me (max start (min end m-end))))
        (when (> (- le start) 0) (push (cons (- le start) color) out))
        (when (> (- me le) 0) (push (cons (- me le) mcolor) out))
        (when (> (- end me) 0) (push (cons (- end me) color) out))
        (setq x end)))
    (nreverse out)))

(defun eca-chat--context-bar-pixels (categories breakdown width frac &optional marker-frac)
  "Build the pixel-width thin-segment context bar for graphical frames.
CATEGORIES/BREAKDOWN carry the usage data; each category is a
`:background'-colored space whose pixel width is proportional to its
share, giving sub-character granularity so small percentages still
show as a thin sliver.  WIDTH is the footprint in characters and FRAC
the used fraction (0..1).  MARKER-FRAC, when non-nil, overlays the
auto-compaction threshold marker at that fraction of the bar."
  (let* ((char-px (max 1 (frame-char-width)))
         (total-px (* width char-px))
         (used-px (min total-px (round (* total-px frac))))
         (tokens (mapcar (lambda (c) (max 0 (or (plist-get c :tokens) 0))) categories))
         (alloc (eca-chat--context-bar-allocate tokens used-px))
         (segs nil)
         (drawn 0))
    (cl-loop for cat in categories for px in alloc
             when (> px 0)
             do (push (cons px (eca-chat--context-category-color cat)) segs)
                (setq drawn (+ drawn px)))
    (let ((free-px (- total-px drawn)))
      (when (> free-px 0)
        (push (cons free-px (eca-chat--context-free-color breakdown)) segs)))
    (setq segs (nreverse segs))
    (when (and marker-frac segs)
      (setq segs (eca-chat--context-bar-pixels-insert-marker
                  segs (round (* total-px (min 1.0 (max 0.0 marker-frac)))))))
    (mapconcat (lambda (s)
                 (propertize " "
                             'display (list 'space :width (list (car s)))
                             'face (list :background (cdr s))))
               segs "")))

(defun eca-chat--context-bar-make-cache-key
    (breakdown categories width graphic? compact-pct)
  "Return a cache key for the context bar rendering inputs.
The inputs are the context BREAKDOWN, its CATEGORIES, the bar WIDTH,
GRAPHIC? (non-nil in graphical frames) and COMPACT-PCT, the
auto-compaction marker percentage or nil."
  (list width
        graphic?
        (when graphic? (frame-char-width))
        compact-pct
        (plist-get breakdown :usedTokens)
        (plist-get breakdown :freeTokens)
        (plist-get breakdown :contextLimit)
        (plist-get breakdown :freeColor)
        (plist-get breakdown :freeEmoji)
        (when graphic? (eca-chat--context-free-color breakdown))
        (mapcar (lambda (cat)
                  (list (plist-get cat :name)
                        (plist-get cat :tokens)
                        (plist-get cat :color)
                        (plist-get cat :emoji)
                        (when graphic?
                          (eca-chat--context-category-color cat))))
                categories)))

(defun eca-chat--context-bar ()
  "Return the propertized context-usage bar string, or nil.
Renders nothing until the server has sent a context breakdown.  In
graphical frames it draws pixel-width thin segments for high
granularity; terminals fall back to block characters.  The bar maps
the whole window (colored = used, dim = free); percentages and
per-category tokens are in the tooltip."
  (when-let* ((breakdown eca-chat--context-breakdown)
              (categories (append (plist-get breakdown :categories) nil)))
    (let* ((used (or (plist-get breakdown :usedTokens) 0))
           (free (plist-get breakdown :freeTokens))
           (limit (plist-get breakdown :contextLimit))
           (width (max 1 eca-chat-context-bar-width))
           (graphic? (display-graphic-p))
           (compact-pct (when (and eca-chat-context-bar-show-compaction-marker
                                   (numberp eca-chat--session-auto-compact-percentage)
                                   (> eca-chat--session-auto-compact-percentage 0))
                          eca-chat--session-auto-compact-percentage))
           (key (eca-chat--context-bar-make-cache-key
                 breakdown categories width graphic? compact-pct)))
      (if (equal key eca-chat--context-bar-cache-key)
          eca-chat--context-bar-cache-value
        (let* ((frac (if (and limit (> limit 0))
                         (min 1.0 (/ (float used) limit))
                       1.0))
               (marker-frac (when compact-pct
                              (min 1.0 (/ (float compact-pct) 100.0))))
               (help (eca-chat--context-bar-help
                      breakdown used free limit compact-pct))
               (bar (if graphic?
                        (eca-chat--context-bar-pixels
                         categories breakdown width frac marker-frac)
                      (eca-chat--context-bar-chars
                       categories breakdown width frac marker-frac)))
               (result (propertize
                        bar
                        'help-echo help
                        'local-map eca-chat--context-bar-mode-line-map)))
          (setq-local eca-chat--context-bar-cache-key key)
          (setq-local eca-chat--context-bar-cache-value result))))))

(defun eca-chat--build-tool-call-approval-str-content (session id spacing-line-prefix &optional chat-id details)
  "Build the tool call approval string for SESSION, ID and SPACING-LINE-PREFIX.
That is one line under the label of the tool call: its Accept, Always
and Reject buttons, each followed by the keys doing it for the
pending tool calls, see `eca-chat-tool-call-accept-all'.
CHAT-ID overrides the buffer-local `eca-chat--id' for the approval
request, useful for subagent tool calls.
DETAILS is the tool call details, used for shellCommand breakdowns to
show after Always the commands it would remember, hiding it when
nothing can be remembered."
  (let* ((keys-of (lambda (command)
                    (concat " " (propertize (key-description
                                             (car (where-is-internal command eca-chat-mode-map)))
                                            'font-lock-face 'eca-chat-tool-call-keybinding-face))))
         (action (lambda (label face help properties callback)
                   (let ((button (eca-buttonize
                                  eca-chat-mode-map
                                  (apply #'propertize label 'font-lock-face face properties)
                                  callback)))
                     (add-text-properties 0 (length button) (list 'help-echo help) button)
                     button)))
         (gap (propertize "   " 'font-lock-face 'eca-chat-tool-call-approval-content-face))
         (effective-chat-id (or chat-id eca-chat--id))
         (shell-command? (string= "shellCommand" (plist-get details :type)))
         ;; Only the keys that would be newly remembered: already-remembered
         ;; commands are excluded from the label.
         (remember-keys (when shell-command?
                          (delete-dups
                           (delq nil (mapcar (lambda (cmd)
                                               (-let* (((&plist :approvalKey approval-key :remembered remembered) cmd))
                                                 (when (and approval-key (not remembered))
                                                   approval-key)))
                                             (plist-get details :commands))))))
         ;; When remembering would save nothing new (no generalizable command,
         ;; or everything already remembered), hide the remember action.
         (hide-remember? (and shell-command? (null remember-keys))))
    (concat (propertize "\n" 'font-lock-face 'eca-chat-tool-call-spacing-face)
            (propertize
             (concat
              (funcall action "Accept" 'eca-chat-tool-call-accept-face
                       "Accept this tool call"
                       (list 'eca-tool-call-pending-approval-accept t 'eca-tool-call-id id)
                       (lambda ()
                         (eca-api-notify session
                                         :method "chat/toolCallApprove"
                                         :params (list :chatId effective-chat-id
                                                       :toolCallId id))))
              (funcall keys-of #'eca-chat-tool-call-accept-all)
              (unless hide-remember?
                (concat
                 gap
                 (funcall action "Always" 'eca-chat-tool-call-accept-and-remember-face
                          (if remember-keys
                              (format "Accept, remembering %s for this session"
                                      (string-join remember-keys ", "))
                            "Accept and remember for this session")
                          (list 'eca-tool-call-pending-approval-accept-and-remember t
                                'eca-tool-call-id id)
                          (lambda ()
                            (eca-api-notify session
                                            :method "chat/toolCallApprove"
                                            :params (list :chatId effective-chat-id
                                                          :save "session"
                                                          :toolCallId id))))
                 (when remember-keys
                   (concat " " (mapconcat
                                (lambda (key)
                                  (propertize key 'font-lock-face
                                              'eca-chat--tool-call-argument-value-face))
                                remember-keys
                                (propertize ", " 'font-lock-face
                                            'eca-chat-tool-call-approval-content-face))))
                 (funcall keys-of #'eca-chat-tool-call-accept-all-and-remember)))
              gap
              (funcall action "Reject" 'eca-chat-tool-call-reject-face
                       "Reject and tell ECA what to do differently"
                       (list 'eca-tool-call-pending-approval-reject t)
                       (lambda ()
                         (eca-api-notify session
                                         :method "chat/toolCallReject"
                                         :params (list :chatId effective-chat-id
                                                       :toolCallId id))))
              (funcall keys-of #'eca-chat-tool-call-reject-next))
             ;; The bar of the block runs along the line, wrapped too.
             'line-prefix spacing-line-prefix
             'wrap-prefix spacing-line-prefix))))

(defun eca-chat--insert-prompt-string ()
  "Insert the prompt and context string adding overlay metadatas."
  (let ((prompt-area-ov (make-overlay (line-beginning-position) (1+ (line-beginning-position)) (current-buffer))))
    (overlay-put prompt-area-ov 'eca-chat-prompt-area t))
  (eca-chat--insert eca-chat-prompt-separator)
  (let ((task-area-ov (make-overlay (1+ (point)) (line-end-position) (current-buffer) nil t)))
    (overlay-put task-area-ov 'eca-chat-task-area t)
    (eca-chat--insert " ")
    (move-overlay task-area-ov (overlay-start task-area-ov) (1- (overlay-end task-area-ov))))
  (let ((progress-area-ov (make-overlay (1+ (point)) (line-end-position) (current-buffer) nil t)))
    (overlay-put progress-area-ov 'eca-chat-progress-area t)
    (eca-chat--insert "\n")
    (move-overlay progress-area-ov (overlay-start progress-area-ov) (1- (overlay-end progress-area-ov))))
  (let ((context-area-ov (make-overlay (line-beginning-position) (line-end-position) (current-buffer) nil t)))
    (overlay-put context-area-ov 'eca-chat-context-area t)
    (eca-chat--insert (propertize eca-chat-context-prefix 'font-lock-face 'eca-chat-context-unlinked-face))
    (eca-chat--insert "\n")
    (move-overlay context-area-ov (overlay-start context-area-ov) (1- (overlay-end context-area-ov))))
  (let ((prompt-field-ov (make-overlay (line-beginning-position) (1+ (line-beginning-position)) (current-buffer))))
    (overlay-put prompt-field-ov 'eca-chat-prompt-field t))
  (eca-chat--refresh-prompt-prefix)
  (eca-chat--protect-non-prompt))

(defun eca-chat--refresh-prompt-prefix ()
  "Show the prompt's prefix: the dictation button, then `>'.
The button shows only when the chat can dictate, and the question
prefix replaces `>' while the prompt answers a question."
  (when-let* ((ov (eca-chat--prompt-field-ov)))
    (overlay-put ov 'before-string
                 (concat (eca-chat--dictation-button)
                         (propertize (if eca-chat--prompt-answers-question
                                         eca-chat-prompt-prefix-question
                                       eca-chat-prompt-prefix)
                                     'font-lock-face 'eca-chat-prompt-prefix-face)))))

(defun eca-chat--prompt-block-broken-p ()
  "Return non-nil when the prompt block markup is corrupted.
Checks that the separator, progress, context and prompt overlays
exist, that the progress area ends before the context line, that
the context line ends before the prompt field starts and that the
prompt field starts a line.  Edits crossing the block break these
invariants (see #305)."
  (let ((area-ov (eca-chat--prompt-area-ov))
        (progress-ov (eca-chat--prompt-progress-field-ov))
        (context-ov (eca-chat--prompt-context-field-ov))
        (prompt-ov (eca-chat--prompt-field-ov)))
    (or (not (and area-ov progress-ov context-ov prompt-ov))
        ;; The transient area renders in between, see
        ;; `eca-chat--refresh-transient-area'.
        (>= (overlay-end progress-ov) (overlay-start context-ov))
        (let ((prompt-start (overlay-start prompt-ov)))
          (or (>= (overlay-end context-ov) prompt-start)
              (not (eq (char-before prompt-start) ?\n)))))))

(defun eca-chat--rebuild-prompt-area (&optional prompt-text)
  "Rebuild the prompt block markup with PROMPT-TEXT in the field.
Deletes everything from the first prompt block overlay to the end
of the buffer, drops the block overlays and re-inserts a fresh
separator, task, progress, context and prompt structure.
Recovery path for a corrupted prompt block (see #305)."
  (let* ((inhibit-read-only t)
         (ovs (delq nil (list (eca-chat--prompt-area-ov)
                              (eca-chat--task-area-ov)
                              (eca-chat--prompt-progress-field-ov)
                              (eca-chat--prompt-context-field-ov)
                              (eca-chat--prompt-field-ov))))
         (start (when ovs (apply #'min (mapcar #'overlay-start ovs)))))
    (mapc #'delete-overlay ovs)
    (eca-chat--invalidate-overlay-caches)
    (delete-region (or start (point-max)) (point-max))
    (goto-char (point-max))
    (unless (bolp) (eca-chat--insert "\n"))
    (eca-chat--insert-prompt-string)
    (eca-chat--refresh-context)
    (eca-chat--refresh-transient-area)
    (eca-chat--set-prompt (or prompt-text ""))))

(defun eca-chat--clear (&optional new-prompt-content)
  "Clear the chat for SESSION and then insert NEW-PROMPT-CONTENT."
  (unless eca-chat--chat-loading
    (eca-chat--spinner-stop))
  (eca-chat--stream-flush)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (remove-overlays (point-min) (point-max)))
  (eca-chat--invalidate-overlay-caches)
  (eca-chat--invalidate-pending-approvals-cache)
  (eca-chat--invalidate-tab-line-cache)
  (eca-chat-expandable--reset-id-table)
  (setq-local eca-chat--has-timeline-entries nil)
  (setq-local eca-chat--task-state nil)
  ;; Cancel loading-related timers and reset state
  (when eca-chat--stopping-safety-timer
    (cancel-timer eca-chat--stopping-safety-timer)
    (setq-local eca-chat--stopping-safety-timer nil))
  (when eca-chat--modeline-timer
    (cancel-timer eca-chat--modeline-timer)
    (setq-local eca-chat--modeline-timer nil))
  (setq-local eca-chat--chat-loading nil)
  (setq-local eca-chat--turn-usage-told nil)
  (setq-local eca-chat--turn-sources nil)
  (eca-chat--clear-unread)
  (setq-local eca-chat--steered-prompt nil)
  (setq-local eca-chat--queued-prompt nil)
  (setq-local eca-chat--welcome-shown nil)
  (setq-local eca-chat--last-user-message-pos nil)
  (setq-local eca-chat--turn-header nil)
  (setq-local eca-chat--history-before-cursor nil)
  (setq-local eca-chat--history-after-cursor nil)
  (setq-local eca-chat--history-compaction-cursor nil)
  (setq-local eca-chat--history-total nil)
  (setq-local eca-chat--history-loading nil)
  (clrhash eca-chat--subagent-chat-id->tool-call-id)
  (clrhash eca-chat--subagent-usage)
  (eca-chat--background-job-timer-stop)
  (setq-local eca-chat--background-jobs nil)
  (eca-chat--insert "\n")
  (eca-chat--insert-prompt-string)
  (eca-chat--refresh-context)
  (when new-prompt-content
    (eca-chat--set-prompt new-prompt-content)))

(defun eca-chat--stop-prompt (session)
  "Stop the running chat prompt for SESSION.
Pending questions keep the turn active server-side, so allow
stopping while any is pending: cancel them, then notify the server."
  (when (or (eq eca-chat--chat-loading t)
            eca-chat--pending-questions)
    (eca-chat--stream-flush)
    (mapc #'eca-chat--cancel-question eca-chat--pending-questions)
    (eca-api-notify session
                    :method "chat/promptStop"
                    :params (list :chatId eca-chat--id))
    (eca-chat--set-chat-loading session 'stopping)))

(defun eca-chat--rollback-prompt-text (text)
  "Join rolled-back TEXT with the current prompt draft.
The draft goes after TEXT, separated by a blank line, so edits
typed before the rollback are kept.  Return nil when both are
empty."
  (let ((restored (string-trim (or text "")))
        (draft (or (eca-chat--prompt-content) "")))
    (cond
     ((string-empty-p draft) (unless (string-empty-p restored) restored))
     ((string-empty-p restored) draft)
     (t (concat restored "\n\n" draft)))))

(defun eca-chat--rollback (session content-id &optional text)
  "Rollback chat messages for SESSION to CONTENT-ID.
CONTENT-ID is a user message, removed with all after it, or a flag,
which servers supporting it keep, removing only what came after it.
TEXT is the rolled-back user message text; when the rollback
removes messages, it is restored into the prompt field with any
current draft appended, after the server clears the chat."
  (when eca-chat--chat-loading
    (user-error "Can't rollback while a prompt is running"))
  (eca-chat--stream-flush)
  (let ((rollback-messages-and-tools-str "1. Rollback messages and changes done by tool calls")
        (rollback-messages-str "2. Rollback only messages")
        (rollback-tools-str "3. Rollback only changes done by tool calls"))
    (when-let* ((rollback-type (completing-read "Select the rollback type:"
                                                (lambda (s pred action)
                                                  (if (eq 'metadata action)
                                                      `(metadata (display-sort-function . ,#'identity))
                                                    (complete-with-action action
                                                                          (list rollback-messages-and-tools-str
                                                                                rollback-messages-str
                                                                                rollback-tools-str)
                                                                          s
                                                                          pred))) nil t)))
      (let ((include (cond
                      ((string= rollback-type rollback-messages-str) ["messages"])
                      ((string= rollback-type rollback-tools-str) ["tools"])
                      ((string= rollback-type rollback-messages-and-tools-str) ["messages" "tools"]))))
        (when (member "messages" (append include nil))
          (setq-local eca-chat--prompt-after-clear
                      (eca-chat--rollback-prompt-text text)))
        (unwind-protect
            (eca-api-request-sync session
                                  :method "chat/rollback"
                                  :params (list :chatId eca-chat--id
                                                :contentId content-id
                                                :include include))
          ;; `eca-chat-cleared' or `eca-chat-truncated' consumes the
          ;; stash during the sync wait; this reset only drops a
          ;; leftover on request failure.
          (setq-local eca-chat--prompt-after-clear nil))))))

(defun eca-chat--delete-flag (content-id)
  "Delete the flag CONTENT-ID from the chat, as if it was never added.
That is its line and the empty line closing it.  The newline before it
stays, as it ends the block the flag follows, unlike what
`eca-chat--remove-expandable-content' does.  The saved turn positions
after it move back with the text."
  (when-let* ((ov-label (eca-chat--get-expandable-content content-id))
              (end (eca-chat--expandable-block-end content-id)))
    (let ((start (overlay-start ov-label))
          (inhibit-read-only t))
      (-some-> (overlay-get ov-label 'eca-chat--expandable-content-ov-content)
        (delete-overlay))
      (delete-overlay ov-label)
      (remhash content-id eca-chat-expandable--id->ov)
      (setq-local eca-chat--has-timeline-entries 'dirty)
      ;; Its bar evaporates with its text.
      (delete-region start end)
      ;; The blocks around it may stack now.
      (eca-chat--expandable-restack-before start)
      (eca-chat--shift-saved-positions end (- start end)))))

(defun eca-chat--remove-flag (session content-id)
  "Remove a flag identified by CONTENT-ID from the chat via SESSION."
  (eca-api-request-sync session
                        :method "chat/removeFlag"
                        :params (list :chatId eca-chat--id
                                      :contentId content-id))
  (eca-chat--delete-flag content-id))

(defun eca-chat--add-flag (session content-id)
  "Ask for a flag name and add it after non-flag block CONTENT-ID via SESSION."
  (when-let* ((block (eca-chat--get-expandable-content content-id))
              ((overlay-get block 'eca-chat--flag-text)))
    (user-error "Cannot flag another flag"))
  (let ((flag-text (read-string "Flag: ")))
    (unless (string-empty-p flag-text)
      (eca-api-request-sync session
                            :method "chat/addFlag"
                            :params (list :chatId eca-chat--id
                                          :contentId content-id
                                          :text flag-text)))))

(defun eca-chat--fork-from-flag (session content-id)
  "Fork the chat via SESSION, up to the flag or message CONTENT-ID.
The new chat keeps the history up to that one, included."
  (eca-api-request-sync session
                        :method "chat/fork"
                        :params (list :chatId eca-chat--id
                                      :contentId content-id)))

(defun eca-chat--set-chat-loading (session loading)
  "Set the SESSION chat loading state.
LOADING can be t (loading), \\='stopping (stop in progress), or nil (idle)."
  (unless (eq eca-chat--chat-loading loading)
    (setq-local eca-chat--chat-loading loading)
    (eca-chat--invalidate-tab-line-cache session)
    (pcase loading
      ('t
       (setq-local eca-chat--prompt-start-time (current-time))
       ;; A new turn: the mode line tells its time and speed again,
       ;; not the speed of the previous turn's last response.
       (setq-local eca-chat--turn-usage-told nil)
       ;; Left by a turn whose stop the server never confirmed.
       (setq-local eca-chat--turn-sources nil)
       (setq-local eca-chat--message-output-tps nil)
       (let ((buf (current-buffer))
             (timer nil))
         (setq timer
               (run-with-timer 1 1
                               (lambda ()
                                 (if (buffer-live-p buf)
                                     (with-current-buffer buf
                                       (eca-chat--force-tab-line-update))
                                   (cancel-timer timer)))))
         (setq-local eca-chat--modeline-timer timer))
       ;; Cancel any leftover stopping safety timer
       (when eca-chat--stopping-safety-timer
         (cancel-timer eca-chat--stopping-safety-timer)
         (setq-local eca-chat--stopping-safety-timer nil)))
      ('stopping
       ;; Clear visual indicators (looks idle) but stay logically loading
       ;; so new prompts are queued until server confirms finish.
       (when eca-chat--modeline-timer
         (cancel-timer eca-chat--modeline-timer)
         (setq-local eca-chat--modeline-timer nil))
       (eca-chat--force-tab-line-update)
       ;; Safety timeout: force-clear if server never sends finished
       (let ((buf (current-buffer)))
         (setq-local eca-chat--stopping-safety-timer
                     (run-with-timer 10 nil
                                     (lambda ()
                                       (when (buffer-live-p buf)
                                         (with-current-buffer buf
                                           (when (eq eca-chat--chat-loading 'stopping)
                                             (eca-chat--spinner-stop)
                                             (eca-chat--refresh-progress buf)
                                             (eca-chat--set-chat-loading session nil)))))))))
      (_
       ;; nil — full stop
       (when eca-chat--stopping-safety-timer
         (cancel-timer eca-chat--stopping-safety-timer)
         (setq-local eca-chat--stopping-safety-timer nil))
       (when eca-chat--prompt-start-time
         (setq-local eca-chat--turn-duration-secs
                     (floor (float-time (time-subtract (current-time) eca-chat--prompt-start-time))))
         (setq-local eca-chat--prompt-start-time nil)
         (setq-local eca-chat--unread
                     (not (eca-chat--response-seen-p session))))
       (when eca-chat--modeline-timer
         (cancel-timer eca-chat--modeline-timer)
         (setq-local eca-chat--modeline-timer nil))
       ;; The turn is over: no tool call is left to ask for approval.
       (setq-local eca-chat--awaiting-tool-call-ids nil)
       (setq-local eca-chat--accept-batch nil)
       (eca-chat--force-tab-line-update)))
    (eca-chat--refresh-transient-area)
    (eca-chat--notify-status-changed session)))

(defun eca-chat--set-prompt (text)
  "Set the chat prompt to be TEXT."
  (-some-> (eca-chat--prompt-field-start-point) (goto-char))
  (delete-region (point) (point-max))
  (eca-chat--insert text))

(defun eca-chat--cycle-history (n)
  "Cycle history by N."
  (when (and eca-chat--history (eca-chat--point-at-prompt-field-p))
    (when (and (>= (+ eca-chat--history-index n) 0)
               (nth (+ eca-chat--history-index n) eca-chat--history))
      (cl-incf eca-chat--history-index n)
      (eca-chat--set-prompt (nth eca-chat--history-index eca-chat--history)))))

(defun eca-chat--key-pressed-previous-prompt-history ()
  "Cycle previous the prompt history."
  (interactive)
  (eca-chat--cycle-history 1))

(defun eca-chat--key-pressed-next-prompt-history ()
  "Cycle next the prompt history."
  (interactive)
  (eca-chat--cycle-history -1))

(defun eca-chat--key-pressed-newline ()
  "Insert a newline character at point."
  (interactive)
  (when (>= (point) (eca-chat--prompt-field-start-point))
    (eca-chat--insert "\n")))

(defun eca-chat--key-pressed-queue ()
  "Queue the current prompt to be sent after the running prompt finishes.
Commands the client runs itself, like /resume, run right away instead,
see `eca-chat--run-client-command'."
  (interactive)
  (eca-chat--allow-write
   (let ((prompt (or (eca-chat--prompt-content) "")))
     (when (and (not (string-empty-p prompt))
                eca-chat--chat-loading
                (not (eca-chat--run-client-command prompt)))
       (eca-chat--queue-prompt prompt)))))

(defmacro eca-chat--cached-overlay (cache-var prop)
  "Return the singleton overlay tagged with PROP, memoized in CACHE-VAR.
Falls back to a single linear scan of overlays in the current
buffer when the cache is empty, holds a deleted overlay, or
points to an overlay in a different buffer.  CACHE-VAR must be a
buffer-local variable (defined with `defvar-local').

The returned overlay is the same one a plain
`(-first (-lambda (ov) (eq t (overlay-get ov PROP)))
         (overlays-in (point-min) (point-max)))'
would produce, but cached so that subsequent calls skip the scan."
  (declare (debug (symbolp form)))
  `(or (let ((ov ,cache-var))
         (when (and (overlayp ov)
                    (overlay-buffer ov)
                    (eq (overlay-buffer ov) (current-buffer))
                    (eq t (overlay-get ov ,prop)))
           ov))
       (setq ,cache-var
             (-first (-lambda (ov) (eq t (overlay-get ov ,prop)))
                     (overlays-in (point-min) (point-max))))))

(defun eca-chat--invalidate-overlay-caches ()
  "Clear all cached singleton-overlay references for the current buffer.
Should be called whenever overlays are wholesale removed, e.g. via
`erase-buffer' + `remove-overlays' in `eca-chat--clear'."
  (setq eca-chat--prompt-area-ov-cache nil
        eca-chat--prompt-field-ov-cache nil
        eca-chat--progress-area-ov-cache nil
        eca-chat--context-area-ov-cache nil
        eca-chat--task-area-ov-cache nil))

(defun eca-chat--prompt-field-ov ()
  "Return the overlay for the prompt field."
  (eca-chat--cached-overlay eca-chat--prompt-field-ov-cache
                            'eca-chat-prompt-field))

(defun eca-chat--prompt-field-start-point ()
  "Return the metadata overlay for the prompt field start point."
  (-some-> (eca-chat--prompt-field-ov) (overlay-start)))

(defun eca-chat--prompt-progress-field-ov ()
  "Return the overlay for the progress field."
  (eca-chat--cached-overlay eca-chat--progress-area-ov-cache
                            'eca-chat-progress-area))

(defun eca-chat--prompt-context-field-ov ()
  "Return the overlay for the context field."
  (eca-chat--cached-overlay eca-chat--context-area-ov-cache
                            'eca-chat-context-area))

(defun eca-chat--prompt-area-ov ()
  "Return the overlay for the prompt area."
  (eca-chat--cached-overlay eca-chat--prompt-area-ov-cache
                            'eca-chat-prompt-area))

(defun eca-chat--task-area-ov ()
  "Return the overlay for the task area."
  (eca-chat--cached-overlay eca-chat--task-area-ov-cache
                            'eca-chat-task-area))

(defun eca-chat--prompt-area-start-point ()
  "Return the metadata overlay for the prompt area start point."
  (-some-> (eca-chat--prompt-area-ov)
    (overlay-start)))

(defconst eca-chat--task-block-id "eca-chat-task"
  "Fixed expandable block ID for the task area widget.")

(defvar eca-chat--insertion-point-override nil
  "When non-nil, a marker overriding `eca-chat--content-insertion-point'.
Bound while prepending an older history page so the shared content
renderer inserts above existing content instead of just above the
prompt area.")

(defun eca-chat--content-insertion-point ()
  "Return the point where new chat content should be inserted.
When `eca-chat--insertion-point-override' is set, returns its position
\(used to prepend older history above existing content); otherwise the
position just before the prompt area start.  When the prompt area
overlay is missing (inconsistent buffer state, see #283), falls back
to `point-max' so callers never receive nil."
  (or (and eca-chat--insertion-point-override
           (marker-position eca-chat--insertion-point-override))
      (-some-> (eca-chat--prompt-area-start-point) (1-))
      (point-max)))

(defun eca-chat--load-older-control-region ()
  "Return (BEG . END) of the load-older control, or nil when absent.
END is the position just after the control (start of the message area)."
  (let ((beg (text-property-any (point-min) (point-max) 'eca-chat-load-older t)))
    (when beg
      (cons beg (or (text-property-not-all beg (point-max) 'eca-chat-load-older t)
                    (point-max))))))

(defun eca-chat--older-content-start ()
  "Return the position where an older history page should be inserted.
Just after the load-older control when present, else the top of the buffer."
  (or (cdr (eca-chat--load-older-control-region))
      (point-min)))

(defun eca-chat--read-only-end-point ()
  "Return the position where the read-only region ends.
This is the start of the progress area, so the history, the
separator and the task area are all read-only while the progress,
context and prompt input stay editable.  Falls back to the prompt
area start when the progress overlay does not exist yet."
  (or (-some-> (eca-chat--prompt-progress-field-ov) (overlay-start))
      (eca-chat--prompt-area-start-point)))

(defun eca-chat--protect-non-prompt (&optional from to)
  "Make the chat history, separator and task area read-only.
Apply the `read-only' text property from FROM (default
`point-min') up to the progress area so the history, the prompt
separator and the task area are locked, while the progress,
context and prompt input stay editable.  The first protected char
is `front-sticky' and the last is `rear-nonsticky' for
`read-only', so the locked region rejects edits while typing in
the progress/context/prompt still works.  No-op when
`eca-chat-read-only-history' is nil or the boundary is absent.
When TO is non-nil, stop there instead: callers that know the text
they changed, like a toggled block, only protect that range.

The properties are put silently, as font-lock does with faces: they
don't change the text, and the change hooks would otherwise run over
the whole range on each streamed chunk that adds some text in it,
e.g. rescanning the current turn for markdown checkboxes (#337)."
  (when eca-chat-read-only-history
    (when-let* ((end (eca-chat--read-only-end-point)))
      (let ((beg (max (point-min) (or from (point-min))))
            (stop (min end (or to end))))
        (when (< beg stop)
          (with-silent-modifications
            (put-text-property beg stop 'read-only t)
            (when (= stop end)
              (put-text-property (1- end) end 'rear-nonsticky '(read-only)))
            (when (= beg (point-min))
              (put-text-property (point-min) (1+ (point-min))
                                 'front-sticky '(read-only)))))))))

(defvar eca-chat--keep-point nil
  "Non-nil once a render moved point on purpose, so it is not restored.
Bound by `eca-chat--with-point-preserved' and set by the scroll
helpers when they move point to the prompt or onto an approval
button.")

(defmacro eca-chat--with-point-preserved (maintain-visibility &rest body)
  "Run BODY, restoring point afterwards unless BODY moved it on purpose.
Rendering inserts text wherever the content goes, dragging point
along, and streaming must not move the cursor.  Helpers that move
point deliberately set `eca-chat--keep-point' to keep the new
position: a plain `save-excursion' would undo it whenever the chat
window is the selected one.  When MAINTAIN-VISIBILITY is non-nil,
point is in the prompt and the bottom of the chat is shown, keep
the end of the prompt visible if BODY changed the text: content
that changes nothing, like a chunk of a collapsed block, skips
the layout work.  Queue-only updates can pass nil to avoid
layout checks while still preserving point."
  (declare (indent 1) (debug (form body)))
  (let ((saved (gensym "saved-point-"))
        (tick (gensym "chars-tick-"))
        (win (gensym "chat-window-")))
    `(let* ((eca-chat--keep-point nil)
            (,saved (point-marker))
            (,tick (buffer-chars-modified-tick))
            (,win (when ,maintain-visibility
                    (when-let* ((w (get-buffer-window (current-buffer))))
                      (and (eca-chat--point-at-prompt-field-p)
                           (eca-chat--viewing-bottom-p w)
                           w)))))
       (unwind-protect (progn ,@body)
         (when (and (not eca-chat--keep-point)
                    (eq (marker-buffer ,saved) (current-buffer)))
           (goto-char ,saved)
           (when (and ,win (/= ,tick (buffer-chars-modified-tick)))
             (eca-chat--ensure-prompt-end-visible ,win)))
         (set-marker ,saved nil)))))

(defun eca-chat--protect-changed-turn (tick)
  "Re-protect the current turn when its text changed since TICK.
TICK is a `buffer-chars-modified-tick' value.  Content that inserts
nothing, like a chunk queued for the next flush or appended to a
collapsed block, has nothing new to protect, so it skips the walk
over the whole turn."
  (unless (= tick (buffer-chars-modified-tick))
    (eca-chat--protect-non-prompt eca-chat--last-user-message-pos)))

(defun eca-chat--ensure-prompt-end-visible (win)
  "Scroll WIN so the end of the prompt is fully visible, keeping point.
Text inserted above the prompt pushes it down, and redisplay only
keeps the line of point visible, not the prompt lines below it."
  (when (window-live-p win)
    (with-selected-window win
      (save-excursion
        (unless (pos-visible-in-window-p (point-max))
          (goto-char (point-max))
          (recenter -1)
          ;; `recenter' can leave the last row partly under the mode
          ;; line when the window is not a whole number of lines tall.
          (unless (pos-visible-in-window-p (point-max))
            (goto-char (window-start))
            (vertical-motion 1)
            (set-window-start nil (point) t)))))))

(defun eca-chat--viewing-bottom-p (win)
  "Return non-nil when the prompt separator is displayed in WIN.
That means the user is viewing the bottom of the chat, so it is
fine to auto-scroll; when the user has scrolled up to read earlier
content, scrolling must be suppressed so the view does not jump."
  (when-let* ((prompt-start (eca-chat--prompt-area-start-point)))
    (>= (window-end win t) prompt-start)))

(defun eca-chat--ensure-prompt-visible (&optional force)
  "Scroll the chat window so the prompt area stays visible.
Only acts when the user is currently viewing the bottom of the
buffer, see `eca-chat--viewing-bottom-p'.  When FORCE is non-nil,
scroll unconditionally and keep point at the prompt past
`eca-chat--with-point-preserved': used right after sending a
prompt, when a long user message may already have pushed the
prompt below the window end, making the guard always fail, and to
resume following the chat after acting on a tool call approval."
  (when-let* ((win (get-buffer-window (current-buffer))))
    (when (and (eca-chat--prompt-area-start-point)
               (or force (eca-chat--viewing-bottom-p win)))
      (with-selected-window win
        (goto-char (point-max))
        (recenter -1))
      (when force
        (setq eca-chat--keep-point t)))))

(defun eca-chat--tool-call-accept-button-pos (id)
  "Return the position of the Accept button in tool call ID's label.
Return nil when the block is not rendered or awaits no approval."
  (when-let* ((ov-label (eca-chat--get-expandable-content id))
              (ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content)))
    (save-excursion
      (goto-char (overlay-start ov-label))
      (when-let* ((match (text-property-search-forward
                          'eca-tool-call-pending-approval-accept t t))
                  (pos (prop-match-beginning match)))
        ;; The label ends where the content overlay starts; a later
        ;; match belongs to another block.
        (when (< pos (overlay-start ov-content))
          pos)))))

(defun eca-chat--first-pending-approval-id ()
  "Return the id of the first tool call awaiting approval, or nil."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward
                        'eca-tool-call-pending-approval-accept t t)))
      (get-text-property (prop-match-beginning match) 'eca-tool-call-id))))

(defun eca-chat--ensure-tool-call-approval-visible (id)
  "Scroll so the label and approval buttons of tool call ID are visible.
Keeps the prompt at the window bottom when the expanded block fits
above it.  A block taller than the window would instead push its
label and Accept/Reject buttons above the window (#308), so anchor
the window at the label and move point onto the Accept button:
with the prompt off-screen, leaving point there would make
redisplay scroll right back to it.  Once the tool call resolves,
`eca-chat--move-on-from-approval' brings point back."
  (when-let* ((win (get-buffer-window (current-buffer)))
              (ov-label (eca-chat--get-expandable-content id))
              (label-start (save-excursion
                             (goto-char (overlay-start ov-label))
                             (line-beginning-position))))
    (with-selected-window win
      (goto-char (point-max))
      (recenter -1)
      (when (< label-start (window-start win))
        (set-window-start win label-start)
        (goto-char (or (eca-chat--tool-call-accept-button-pos id) label-start))
        (setq eca-chat--keep-point t)))))

(defun eca-chat--approval-acted-on-p (id)
  "Return non-nil when point is within tool call ID's block awaiting approval.
Point lands there when the user clicks or hits RET on a button, or
when `eca-chat--ensure-tool-call-approval-visible' anchored the
window on the block.  Must be checked before the block is
re-rendered without its buttons."
  (when-let* ((win (get-buffer-window (current-buffer)))
              (ov-label (eca-chat--get-expandable-content id))
              (ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content)))
    (and (eca-chat--tool-call-accept-button-pos id)
         (<= (overlay-start ov-label) (window-point win) (overlay-end ov-content)))))

(defun eca-chat--move-on-from-approval ()
  "Leave the block of a resolved approval the user acted on.
Anchor on the next tool call awaiting approval, or bring the prompt
back into view when none is left, so the chat is followed again
after accepting and rejecting to tell ECA what to do differently
lands at the prompt."
  (if-let* ((next-id (eca-chat--first-pending-approval-id)))
      (eca-chat--ensure-tool-call-approval-visible next-id)
    (eca-chat--ensure-prompt-visible t))
  (setq eca-chat--keep-point t))

(defun eca-chat--new-context-start-point ()
  "Return the metadata overlay for the new context area start point."
  (-some-> (eca-chat--prompt-context-field-ov)
    (overlay-start)))

(defconst eca-chat--prompt-boundary-guard-commands
  '(delete-backward-char
    backward-delete-char
    backward-delete-char-untabify
    backward-kill-word
    evil-delete-backward-word
    evil-delete-back-to-indentation
    evil-delete-backward-char)
  "Backward-deleting commands blocked at the prompt-field start.
At the start itself, `eca-chat--key-pressed-deletion' dings only for
these commands (and for a negative delete count).  Forward deletions
there - `delete-char' with a positive count, as used by
`evil-invert-char' (~), `evil-replace' (r), `evil-delete-char' (x) and
`evil-substitute' (s) - remove the first prompt character and fall
through to the wrapped command.  Above the prompt field the guard is
unconditional, except on the context line, which is editable and
protected by `eca-chat--apply-within-context-line'.")

(defun eca-chat--apply-within-context-line (context-ov fn &rest args)
  "Apply FN to ARGS keeping the newlines around the context line.
CONTEXT-OV is the context area overlay.  The newlines delimiting its
line belong to the prompt block markup: a forward `delete-char' at
the line end or a line-wise evil operator like `dd' would merge the
line with the prompt field or the transient/progress area and corrupt
the block (see #305).  The direction of a wrapped deletion cannot be told
from its arguments (evil's insert-state backspace, for one, wraps
`delete-backward-char'), so instead both newlines are made
`read-only' while FN runs and the `text-read-only' it then signals
is turned into a `ding'."
  (let* ((start (overlay-start context-ov))
         (end (save-excursion (goto-char start) (line-end-position)))
         (newlines (->> (list (when (> start (point-min)) (1- start))
                              (when (< end (point-max)) end))
                        (-non-nil)
                        (--remove (get-text-property it 'read-only))
                        (-map #'copy-marker))))
    (with-silent-modifications
      (dolist (marker newlines)
        (put-text-property marker (1+ marker) 'read-only t)))
    (unwind-protect
        (condition-case nil
            (apply fn args)
          (text-read-only (ding)))
      (with-silent-modifications
        (dolist (marker newlines)
          (remove-list-of-text-properties marker (1+ marker) '(read-only))
          (set-marker marker nil))))))

(defun eca-chat--sync-context-line (context-ov)
  "Drop the contexts whose item on the context line is no longer whole.
CONTEXT-OV is the context area overlay.  A region deletion (evil
`d0', `C-u' in insert state, a visual selection...) can take part
of an item with it; the context then counts as removed, like a
backspace on the item does, and the line is redrawn from
`eca-chat--context'."
  (let* ((start (overlay-start context-ov))
         (end (save-excursion (goto-char start) (line-end-position)))
         (pos start)
         (whole '()))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'eca-chat-context-item nil end))
            (item (get-text-property pos 'eca-chat-context-item)))
        (when (and item
                   (eql (- next pos) (get-text-property pos 'eca-chat-item-str-length)))
          (push item whole))
        (setq pos next)))
    (let ((kept (--filter (member it whole) eca-chat--context)))
      (unless (equal kept eca-chat--context)
        (setq-local eca-chat--context kept)
        (eca-chat--refresh-context)
        (end-of-line)))))

(defun eca-chat--key-pressed-deletion (side-effect-fn &rest args)
  "Apply SIDE-EFFECT-FN with ARGS before point.
Unless at the prompt field boundary.
Checks if it's in a context, removing it if so.
This is similar to actions like `backward-delete-char' but protects
the prompt/context line."
  (if (derived-mode-p 'eca-chat-mode)
      (let* ((cur-ov (car (overlays-in (line-beginning-position) (line-end-position))))
             (prompt-ov (eca-chat--prompt-field-ov))
             (context-ov (eca-chat--prompt-context-field-ov))
             (text (thing-at-point 'symbol))
             (in-prompt? (eca-chat--point-at-prompt-field-p))
             ;; On the context line, right above the prompt field.  Not
             ;; derived from `cur-ov', which is whatever overlay happens
             ;; to come first on the line (hl-line, ...).
             (in-context? (and context-ov
                               prompt-ov
                               (<= (overlay-start context-ov) (point))
                               (< (point) (overlay-start prompt-ov))))
             (context-item (-some->> text
                             (get-text-property 0 'eca-chat-context-item)))
             (item-str-length (-some->> text
                                (get-text-property 0 'eca-chat-item-str-length)))
             ;; The item the symbol at point starts in, unless point is
             ;; past its end, e.g. after text typed right after it.
             (item-bounds (when item-str-length
                            (when-let* ((bounds (eca--property-run-bounds
                                                 (car (bounds-of-thing-at-point 'symbol))
                                                 'eca-chat-expanded-item-str)))
                              (when (<= (car bounds) (point) (cdr bounds))
                                bounds)))))
        (cond
         ;; expandable item in context area
         ((and cur-ov
               context-item
               (not in-prompt?))
          (setq-local eca-chat--context (delete context-item eca-chat--context))
          (eca-chat--refresh-context))

         ;; expandable item in prompt: delete it whole, by its actual
         ;; bounds and never past the prompt start, since a partial
         ;; deletion can leave it shorter than `eca-chat-item-str-length'
         ((and cur-ov
               item-bounds
               in-prompt?)
          (delete-region (max (car item-bounds) (overlay-start prompt-ov))
                         (cdr item-bounds)))

         ;; Handle some evil commands
         ((and in-prompt?
               (or (eq 'evil-delete this-command)
                   (eq 'evil-change-line this-command)))
          (setf (nth 2 args) nil) ;; do not delete prompt line passing nil argument
          (apply side-effect-fn args))

         ;; start of the context line - its leading `@' is either the
         ;; first context or the unlinked prefix, and a backward deletion
         ;; would join the line with the transient/progress area above.
         ((and in-context?
               (= (point) (overlay-start context-ov)))
          (ding))

         ;; start of the prompt - keep the guard everywhere above the
         ;; prompt-field start except on the context line (handled below,
         ;; see #306), but at the start itself block only *backward*
         ;; deletions.  A forward deletion there (`delete-char' from
         ;; evil-invert-char ~, evil-replace r, evil-delete-char x,
         ;; evil-substitute s, or C-d) removes the first prompt char, which
         ;; is legitimate; everything else is unchanged.  A negative count
         ;; (e.g. `C-u - C-d') makes `delete-char' delete backward, so still
         ;; guard that.
         ((and prompt-ov
               (not in-context?)
               (or (< (point) (overlay-start prompt-ov))
                   (and (= (point) (overlay-start prompt-ov))
                        (or (memq this-command eca-chat--prompt-boundary-guard-commands)
                            (and (integerp (car args)) (< (car args) 0))))
                   (and (eq 'backward-kill-word this-command)
                        (string-blank-p (buffer-substring-no-properties
                                         (overlay-start prompt-ov) (point))))))
          (ding))

         ;; in context area trying to remove a context space separator or
         ;; the `@' prefix of the typed query
         ((and in-context?
               (not (eolp))
               (or (string= " " (string (char-before (point))))
                   (string= eca-chat-context-prefix (string (char-before (point)))))))

         ;; in context area removing a context
         ((and in-context?
               (string= eca-chat-context-prefix (string (char-before (point)))))
          (setq-local eca-chat--context (delete (car (last eca-chat--context)) eca-chat--context))
          (eca-chat--refresh-context)
          (end-of-line))

         ;; in context area editing the typed query (#306)
         (in-context?
          (apply #'eca-chat--apply-within-context-line context-ov side-effect-fn args)
          (eca-chat--sync-context-line context-ov))

         (t (apply side-effect-fn args))))
    (apply side-effect-fn args)))

(defconst eca-chat--kill-guarded-commands
  '(kill-line
    kill-visual-line
    kill-whole-line
    kill-region
    kill-sentence
    backward-kill-sentence
    kill-sexp
    backward-kill-sexp
    kill-paragraph
    backward-kill-paragraph)
  "Kill commands advised with `eca-chat--key-pressed-kill'.
Unlike the char/word deletions handled by
`eca-chat--key-pressed-deletion', these move by line, sentence,
sexp or paragraph, so from inside the prompt field they could
cross the prompt/context markup above it (see #305).")

(defun eca-chat--key-pressed-kill (kill-fn &rest args)
  "Apply KILL-FN with ARGS confined to the prompt field.
Inside the prompt field the buffer is narrowed to the field, so
kill motions clamp at the field start instead of crossing the
prompt/context markup above it and corrupting it (see #305).
Above the prompt field the kill is blocked like other deletions."
  (if (derived-mode-p 'eca-chat-mode)
      (let ((prompt-start (eca-chat--prompt-field-start-point)))
        (cond
         ((null prompt-start) (apply kill-fn args))
         ((< (point) prompt-start) (ding))
         (t (save-restriction
              (narrow-to-region prompt-start (point-max))
              (apply kill-fn args)))))
    (apply kill-fn args)))

(defun eca-chat--refine-context (context)
  "Refine CONTEXT before sending in prompt."
  (let* ((type (plist-get context :type))
         (refined (pcase type
                    ("cursor" (progn
                                ;; Last resort when the idle tracker did
                                ;; not populate the position yet.
                                (unless eca-chat--cursor-context
                                  (eca-chat--track-cursor))
                                (-> context
                                    (plist-put :path (plist-get eca-chat--cursor-context :path))
                                    (plist-put :position (plist-get eca-chat--cursor-context :position)))))
                    (_ context)))
         (path (plist-get refined :path)))
    (if path
        (plist-put (copy-sequence refined) :path (eca--path-local-to-remote path))
      refined)))

(defun eca-chat--normalize-prompt (prompt)
  "Normalize PROMPT before sending to server.
- If any expandable (@context or #file) is found, expand it.
- Removes # from #files."
  (let ((result "")
        (pos 0))
    (while (< pos (length prompt))
      (let* ((next-change (next-single-property-change pos 'eca-chat-expanded-item-str prompt (length prompt)))
             (expanded-str (get-text-property pos 'eca-chat-expanded-item-str prompt))
             (item-type (get-text-property pos 'eca-chat-item-type prompt)))
        (if expanded-str
            (setq result (concat result
                                 (cond
                                  ((eq item-type 'filepath)
                                   (eca--path-local-to-remote (substring expanded-str 1)))
                                  ;; Only path-based contexts go through path
                                  ;; translation; labels like buffer names
                                  ;; must be kept as-is.
                                  ((and (eq item-type 'context)
                                        (let ((ctx (get-text-property pos 'eca-chat-context-item prompt)))
                                          (or (null ctx) (plist-get ctx :path))))
                                   (concat "@" (eca--path-local-to-remote
                                                (substring expanded-str 1))))
                                  (t expanded-str))))
          (setq result (concat result (substring prompt pos next-change))))
        (setq pos next-change)))
    result))

(defun eca-chat--prompt-content ()
  "Return the current prompt content."
  (when-let* ((prompt-start (eca-chat--prompt-field-start-point)))
    (save-excursion
      (goto-char prompt-start)
      (string-trim (buffer-substring (point) (point-max))))))

(defun eca-chat--extract-contexts-from-prompt ()
  "Extract contexts from prompt text properties.
Resteps a list of context plists found in the prompt field, plus
raw @path tokens that resolve to existing files or directories
under a workspace root (e.g. after drilling into a directory
without finalizing it)."
  (when-let* ((prompt-start (eca-chat--prompt-field-start-point)))
    (let ((contexts '())
          (pos prompt-start)
          (end (point-max)))
      (while (< pos end)
        (when-let* ((context (get-text-property pos 'eca-chat-context-item)))
          (unless (member context contexts)
            (push context contexts)))
        (setq pos (next-single-property-change pos 'eca-chat-context-item nil end)))
      (append (nreverse contexts)
              (eca-chat--raw-prompt-contexts)))))

(defconst eca-chat--resume-command-regexp
  "\\`/resume\\(?:[[:blank:]]+\\(.+\\)\\)?\\'"
  "Match the /resume command, which the client runs itself.
Group 1 is the text typed after it, if any.")

(defun eca-chat--run-client-command (prompt)
  "Run PROMPT when it's a command the client runs itself, like /resume.
Return non-nil when it was one: the prompt is then cleared and kept
in the prompt history, like a sent one, but not sent to the server.
/resume opens the picker of `eca-chat-resume', as the resume link of
new chats does, the text after it filtering the chats."
  (when (stringp prompt)
    (let ((prompt (string-trim (substring-no-properties prompt))))
      (when (string-match eca-chat--resume-command-regexp prompt)
        (let ((query (match-string 1 prompt)))
          (add-to-list 'eca-chat--history prompt)
          (setq eca-chat--history-index -1)
          (eca-chat--set-prompt "")
          (eca-chat-resume query)
          t)))))

(defun eca-chat--send-prompt (session prompt)
  "Send PROMPT to server for SESSION.
Commands the client runs itself, like /resume, run instead, see
`eca-chat--run-client-command'."
  (when eca-chat--closed
    (user-error (eca-error "This chat is closed")))
  (unless (eca-chat--run-client-command prompt)
    (let* ((prompt-contexts (eca-chat--extract-contexts-from-prompt))
           (refined-contexts (->> (append eca-chat--context prompt-contexts)
                                  (-map #'eca-chat--refine-context)
                                  (-keep #'eca-chat--materialize-context))))
      (when eca-chat--welcome-shown (eca-chat--clear))
      (add-to-list 'eca-chat--history prompt)
      (setq eca-chat--history-index -1)
      (eca-chat--set-prompt "")
      (eca-chat--set-chat-loading session t)
      (eca-api-request-async
       session
       :method "chat/prompt"
       :params (append (list :message (eca-chat--normalize-prompt prompt)
                             :request-id (cl-incf eca-chat--last-request-id)
                             :chatId eca-chat--id
                             :model (eca-chat--model)
                             :agent (eca-chat--agent)
                             :contexts (vconcat refined-contexts))
                       (when-let* ((variant (eca-chat--variant)))
                         (list :variant variant))
                       (when (eca-chat--trust)
                         (list :trust t)))
       ;; The chat-id is already set buffer-locally at chat creation
       ;; time, so the prompt response carries no information we need
       ;; to act on.  Pass `#'ignore' (rather than nil) so the response
       ;; dispatcher still removes the pending-handler entry.
       :success-callback #'ignore))))

(defun eca-chat--queued-prompt-display-string (text)
  "Return a display string for queued prompt TEXT, truncated to 40 chars."
  (let* ((single-line (replace-regexp-in-string "\n" " " text))
         (truncated (if (> (length single-line) 40)
                        (concat (substring single-line 0 40) "...")
                      single-line)))
    (propertize (concat "Queued: " truncated)
                'font-lock-face 'eca-chat-queued-prompt-face)))

(defun eca-chat--transient-segment-queued ()
  "Return the queued-prompt segment string, or nil when not queued."
  (when eca-chat--queued-prompt
    (concat (eca-chat--queued-prompt-display-string eca-chat--queued-prompt)
            " "
            (eca-buttonize
             eca-chat-mode-map
             (propertize "[-]" 'font-lock-face 'eca-chat-prompt-stop-face)
             #'eca-chat--remove-queued-prompt)
            "\n")))

(defun eca-chat--update-queued-area ()
  "Refresh the transient area to reflect `eca-chat--queued-prompt'."
  (eca-chat--refresh-transient-area))

(defun eca-chat--queue-prompt (prompt)
  "Queue PROMPT to be sent to SESSION when it finish current prompt."
  (setq-local eca-chat--queued-prompt (if eca-chat--queued-prompt
                                          (concat eca-chat--queued-prompt "\n" prompt)
                                        prompt))
  (eca-chat--update-queued-area)
  (eca-chat--set-prompt ""))

(defun eca-chat--send-queued-prompt (session)
  "Send any queued prompt for SESSION."
  (when eca-chat--queued-prompt
    (eca-chat--send-prompt session eca-chat--queued-prompt)
    (setq-local eca-chat--queued-prompt nil)
    (eca-chat--update-queued-area)))

(defun eca-chat--remove-queued-prompt ()
  "Discard the queued prompt without sending it."
  (setq-local eca-chat--queued-prompt nil)
  (eca-chat--update-queued-area))

(defun eca-chat--steered-prompt-display-string (text)
  "Return a display string for steered prompt TEXT, truncated to 40 chars."
  (let* ((single-line (replace-regexp-in-string "\n" " " text))
         (truncated (if (> (length single-line) 40)
                        (concat (substring single-line 0 40) "...")
                      single-line)))
    (propertize (concat "Steering: " truncated)
                'font-lock-face 'eca-chat-steer-prompt-face)))

(defun eca-chat--transient-segment-steered ()
  "Return the steered-prompt segment string, or nil when not steered."
  (when eca-chat--steered-prompt
    (concat (eca-chat--steered-prompt-display-string eca-chat--steered-prompt)
            " "
            (eca-buttonize
             eca-chat-mode-map
             (propertize "[-]" 'font-lock-face 'eca-chat-prompt-stop-face)
             (lambda () (eca-chat--remove-steered-prompt (eca-session))))
            "\n")))

(defun eca-chat--update-steer-area ()
  "Refresh the transient area to reflect `eca-chat--steered-prompt'."
  (eca-chat--refresh-transient-area))

(defun eca-chat--transient-segment-loading ()
  "Return the loading/stop segment, or nil when idle.
Also returned while a question is pending so the prompt can be
stopped even if the chat reports idle awaiting the answer."
  (when (or (eq eca-chat--chat-loading t)
            eca-chat--pending-questions)
    (concat (propertize eca-chat-prompt-prefix-loading
                        'font-lock-face 'default)
            (eca-buttonize
             eca-chat-mode-map
             (propertize "stop" 'font-lock-face 'eca-chat-prompt-stop-face)
             (lambda () (eca-chat--stop-prompt (eca-session))))
            "\n")))

(defvar eca-chat-transient-area-segments
  '(eca-chat--transient-segment-loading
    eca-chat--transient-segment-steered
    eca-chat--transient-segment-queued)
  "Ordered list of zero-arg functions returning a propertized string or nil.
Each non-nil result is rendered on its own line, top to bottom, between
the progress area and the context line, so the controls of the running
prompt sit below its status while the context line stays right above
the prompt input (#322).  Add a new function here to make a new
dynamic line appear in that region.")

(defun eca-chat--refresh-transient-area ()
  "Re-render the transient area between progress and context line.
Iterates `eca-chat-transient-area-segments', concatenating each
segment's non-nil string result.  Uses `insert-before-markers' so
the context-area overlay's start advances past inserted content."
  (when-let* ((progress-ov (eca-chat--prompt-progress-field-ov))
              (context-ov (eca-chat--prompt-context-field-ov)))
    (save-excursion
      (let ((start (1+ (overlay-end progress-ov)))
            (end (overlay-start context-ov)))
        ;; An edit that crossed the prompt block markup can invert
        ;; these bounds; skip instead of signaling (see #305).
        (when (<= start end)
          (delete-region start end)
          (goto-char start)
          (dolist (seg eca-chat-transient-area-segments)
            (when-let* ((str (funcall seg)))
              (insert-before-markers str)))
          (setq-local buffer-undo-list nil))))))

(defun eca-chat--steer-prompt (session prompt)
  "Steer the running prompt for SESSION by injecting PROMPT at the next LLM turn."
  (setq-local eca-chat--steered-prompt (if eca-chat--steered-prompt
                                           (concat eca-chat--steered-prompt "\n" prompt)
                                         prompt))
  (eca-chat--update-steer-area)
  (eca-chat--set-prompt "")
  (eca-api-notify session
                  :method "chat/promptSteer"
                  :params (list :chatId eca-chat--id
                                :message (eca-chat--normalize-prompt prompt))))

(defun eca-chat--send-steered-prompt (session)
  "Merge any unconsumed steered prompt into the queued prompt for SESSION.
Does not send directly — `eca-chat--send-queued-prompt' handles sending."
  (ignore session)
  (when eca-chat--steered-prompt
    (setq-local eca-chat--queued-prompt
                (if eca-chat--queued-prompt
                    (concat eca-chat--steered-prompt "\n" eca-chat--queued-prompt)
                  eca-chat--steered-prompt))
    (setq-local eca-chat--steered-prompt nil)
    (eca-chat--update-steer-area)
    (eca-chat--update-queued-area)))

(defun eca-chat--remove-steered-prompt (session)
  "Discard the pending steer for SESSION and notify the server."
  (setq-local eca-chat--steered-prompt nil)
  (eca-chat--update-steer-area)
  (eca-api-notify session
                  :method "chat/promptSteerRemove"
                  :params (list :chatId eca-chat--id)))

(defun eca-chat--completion-active-p ()
  "Return non-nil if a completion popup is active."
  (or (and (bound-and-true-p completion-in-region-mode))
      (and (bound-and-true-p corfu--frame)
           (frame-live-p corfu--frame)
           (frame-visible-p corfu--frame))
      (bound-and-true-p company-candidates)))

(defun eca-chat--completion-accept ()
  "Accept the current completion candidate."
  (cond
   ((and (bound-and-true-p corfu--frame)
         (frame-visible-p corfu--frame)
         (fboundp 'corfu-insert))
    (corfu-insert))
   ((and (bound-and-true-p company-candidates)
         (fboundp 'company-complete-selection))
    (company-complete-selection))
   ((bound-and-true-p completion-in-region-mode)
    (completion-at-point))))

(defun eca-chat--face-at-point-member-p (faces)
  "Return non-nil when the `face' text property at point includes any of FACES.
The `face' property may be a single symbol or a list of faces: a bare
URL wrapped in emphasis such as **https://...** carries both
`markdown-plain-url-face' and `markdown-bold-face', so a plain `eq'
against a single symbol would miss it."
  (let ((prop (get-text-property (point) 'face)))
    (seq-some (lambda (f) (memq f faces))
              (if (listp prop) prop (list prop)))))

(defun eca-chat--follow-link-at-point ()
  "Open the markdown link or URL at point in the chat buffer.
Handles inline [text](url) links as well as bare URLs, including bare
URLs wrapped in markdown emphasis like **https://...** or _https://..._
where `thing-at-point' would otherwise capture the trailing markup
characters as part of the URL."
  (if (eca-chat--face-at-point-member-p '(markdown-plain-url-face))
      (when-let* ((url (thing-at-point 'url t)))
        (browse-url (string-trim url "[*_~`]+" "[*_~`]+")))
    (markdown-follow-thing-at-point nil)))

(defun eca-chat--key-pressed-return ()
  "Send the current prompt to eca process if in prompt."
  (interactive)
  (eca-chat--allow-write
   (let* ((session (eca-session))
          (prompt (eca-chat--prompt-content))
          (freeform-question (eca-chat--freeform-question)))
     (cond
      ;; check if completion popup is active
      ((eca-chat--completion-active-p)
       (eca-chat--completion-accept))

      ;; toggle the thumbnail of the image mention at point; handled
      ;; here since font-lock strips `keymap' text properties
      ((when-let* ((link (eca-chat--image-link-at (point))))
         (eca-chat--toggle-image-thumbnail link)
         t))

      ;; expand or shrink the inline image point is right after; on
      ;; the image itself, the keymap of its overlay handles RET
      ((when-let* ((ov (eca-chat--image-overlay-near (point))))
         (eca-chat-image-toggle-size ov)
         t))

      ;; check it's an actionable text: point on a button, its padding
      ;; included, or right after one
      ((or (get-text-property (point) 'eca-button-on-action)
           (-some->> (thing-at-point 'symbol) (get-text-property 0 'eca-button-on-action)))
       (funcall (or (get-text-property (point) 'eca-button-on-action)
                    (-some->> (thing-at-point 'symbol)
                      (get-text-property 0 'eca-button-on-action)))))

      ;; check is inside a expandable text
      ((eca-chat--expandable-content-at-point)
       (eca-chat--expandable-toggle-at-point (eca-chat--expandable-content-at-point)))

      ;; follow markdown link [text](url) or a bare URL, even when the URL
      ;; is wrapped in emphasis like **https://...** (face is then a list,
      ;; so check membership instead of `eq' against a single symbol).
      ((eca-chat--face-at-point-member-p '(markdown-link-face
                                           markdown-url-face
                                           markdown-plain-url-face))
       (eca-chat--follow-link-at-point))

      ;; pending question + freeform allowed — answer with prompt text,
      ;; clearing it even when other questions are left to answer
      ((and freeform-question
            (not (string-empty-p prompt)))
       (eca-chat--answer-question freeform-question prompt)
       (eca-chat--set-prompt ""))

      ;; pending question — block normal send/steer
      (eca-chat--pending-questions nil)

      ;; commands the client runs itself, like /resume, also while a
      ;; prompt runs, instead of steering them into it
      ((eca-chat--run-client-command prompt))

      ;; check prompt
      ((and (not (string-empty-p prompt))
            (not eca-chat--chat-loading))
       (eca-chat--send-prompt session prompt))

      ((and (not (string-empty-p prompt))
            eca-chat--chat-loading)
       (eca-chat--steer-prompt session prompt))

      (t nil)))))

(defun eca-chat--key-pressed-tab ()
  "Expand tool call if point is at expandable content, or use default behavior."
  (interactive)
  (cond
   ;; expandable toggle
   ((eca-chat--expandable-content-at-point)
    (eca-chat--allow-write
     (eca-chat--expandable-toggle-at-point (eca-chat--expandable-content-at-point))))

   ;; context completion
   ((and (eca-chat--prompt-context-field-ov)
         (eolp))
    (completion-at-point))

   ;; prompt completion for @context, #file or /command tokens
   ((and (eca-chat--point-at-prompt-field-p)
         (eca-chat--completion-type-at-point))
    (completion-at-point))

   (t t)))

(defun eca-chat--point-at-new-context-p ()
  "Return non-nil if point is at the context area.
Returns nil in buffers without the chat prompt overlays (a nil
context-area start would make `line-number-at-pos' fall back to
the current line, making this predicate true at any end of line)."
  (when-let* ((context-start (eca-chat--new-context-start-point)))
    (and (eq (line-number-at-pos (point))
             (line-number-at-pos context-start))
         (eolp))))

(defun eca-chat--point-at-prompt-field-p ()
  "Return non-nil if point is at the prompt field area."
  (let ((prompt-start (eca-chat--prompt-field-start-point)))
    (and prompt-start
         (>= (point) prompt-start))))

(defun eca-chat--header-click-map (command)
  "Return a sparse keymap running COMMAND on a header-line click."
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] command)
    map))

(defvar eca-chat--header-model-map
  (eca-chat--header-click-map #'eca-chat-select-model)
  "Keymap for clicking the model in the chat header line.")
(defvar eca-chat--header-agent-map
  (eca-chat--header-click-map #'eca-chat-select-agent)
  "Keymap for clicking the agent in the chat header line.")
(defvar eca-chat--header-variant-map
  (eca-chat--header-click-map #'eca-chat-select-variant)
  "Keymap for clicking the variant in the chat header line.")
(defvar eca-chat--header-mcp-map
  (eca-chat--header-click-map #'eca-mcp-details)
  "Keymap for clicking the MCP summary in the chat header line.")
(defvar eca-chat--header-timeline-map
  (eca-chat--header-click-map #'eca-chat-timeline)
  "Keymap for clicking the timeline search button in the chat header line.")
(defvar eca-chat--header-gear-map
  (eca-chat--header-click-map #'eca-settings-open-menu)
  "Keymap for clicking the settings gear in the chat header line.")

(defun eca-chat--header-line-options (session)
  "Return the model, agent, variant and MCP controls for SESSION."
  (when session
    (append
     (list (propertize "model:"
                       'font-lock-face 'eca-chat-option-key-face
                       'pointer 'hand
                       'keymap eca-chat--header-model-map)
           (-some-> (eca-chat--model)
             (propertize
              'font-lock-face 'eca-chat-option-value-face
              'pointer 'hand
              'keymap eca-chat--header-model-map))
           "  "
           (propertize "agent:"
                       'font-lock-face 'eca-chat-option-key-face
                       'pointer 'hand
                       'keymap eca-chat--header-agent-map)
           (-some-> (eca-chat--agent)
             (propertize 'font-lock-face 'eca-chat-option-value-face
                         'pointer 'hand
                         'keymap eca-chat--header-agent-map))
           "  ")
     (list (propertize "variant:"
                       'font-lock-face 'eca-chat-option-key-face
                       'pointer 'hand
                       'keymap eca-chat--header-variant-map)
           (propertize (or (eca-chat--variant) "-")
                       'font-lock-face 'eca-chat-option-value-face
                       'pointer 'hand
                       'keymap eca-chat--header-variant-map)
           "  ")
     (list (propertize "mcps:"
                       'font-lock-face 'eca-chat-option-key-face
                       'pointer 'hand
                       'keymap eca-chat--header-mcp-map)
           (let ((summary (copy-sequence (eca-chat--mcps-summary session))))
             ;; Append with lower priority so status faces keep their colors.
             (font-lock-append-text-property 0 (length summary)
                                             'font-lock-face 'eca-chat-option-value-face
                                             summary)
             (propertize summary
                         'pointer 'hand
                         'keymap eca-chat--header-mcp-map))))))

(defun eca-chat--header-timeline-button (options)
  "Return the timeline button if it fits between OPTIONS and the gear."
  ;; Don't collect or sort the timeline during redisplay.
  (when (eca-chat--header-has-timeline-p)
    (let* ((icon (propertize "⌕" 'face '(eca-chat-option-key-face header-line)))
           (width (eca-chat--string-pixel-width icon))
           (left (propertize (apply #'concat options) 'face 'header-line)))
      ;; Two columns for the gear, plus two on each side of the button.
      (when (<= (+ (eca-chat--string-pixel-width left) width (* 6 (frame-char-width)))
                (window-body-width nil t))
        (list (propertize " " 'display `(space :align-to (- right 4 (,width))))
              (propertize icon 'keymap eca-chat--header-timeline-map 'pointer 'hand
                          'help-echo "Search your messages and flags (C-c C-S-h)"))))))

(defun eca-chat--cached-line (build session key)
  "Return the selected window's line, calling BUILD with SESSION on a miss.
While SESSION (`eq') and KEY (`equal') match, redisplay gets the same
object without rebuilding it.  KEY is copied on a miss so in-place
mutations to lists or vectors invalidate the cache."
  (let* ((window (selected-window))
         (lines (alist-get window eca-chat--line-cache))
         (entry (alist-get build lines)))
    (if (and entry
             (eq session (car entry))
             (equal key (cadr entry)))
        (nth 2 entry)
      (let ((value (funcall build session)))
        (unless lines
          (setq eca-chat--line-cache
                (cl-delete-if-not #'window-live-p eca-chat--line-cache :key #'car)))
        (setf (alist-get build (alist-get window eca-chat--line-cache))
              (list session (copy-tree key t) value))
        value))))

(defun eca-chat--line-display-key ()
  "Return what pixel widths in chat lines depend on.
Covers the selected frame's font, theme and buffer face remapping."
  (vector (frame-char-width) eca-chat--theme-generation
          custom-enabled-themes face-remapping-alist
          (bound-and-true-p text-scale-mode-amount)))

(defun eca-chat--header-has-timeline-p ()
  "Return non-nil when the chat has user messages or flags to search."
  (when (eq eca-chat--has-timeline-entries 'dirty)
    (setq-local eca-chat--has-timeline-entries
                (cl-loop for ov being the hash-values of eca-chat-expandable--id->ov
                         thereis (and (eq (overlay-buffer ov) (current-buffer))
                                      (or (overlay-get ov 'eca-chat--user-message-id)
                                          (overlay-get ov 'eca-chat--flag-text))
                                      t))))
  eca-chat--has-timeline-entries)

(defun eca-chat--header-line-string (session)
  "Return the chat header line for SESSION.
Rebuilt only when its inputs change, see `eca-chat--cached-line'."
  (eca-chat--cached-line
   #'eca-chat--header-line-build session
   (vector (eca-chat--model)
           (eca-chat--agent)
           (eca-chat--variant)
           (and (eca--session-p session) (eca--session-tool-servers session))
           (eca-chat--header-has-timeline-p)
           (window-body-width nil t)
           (eca-chat--line-display-key))))

(defun eca-chat--header-line-build (session)
  "Build the chat header line for SESSION."
  (when-let* ((options (eca-chat--header-line-options session)))
    (append options (eca-chat--header-timeline-button options)
            (list (propertize " " 'display '(space :align-to (- right 2)))
                  (propertize "⚙" 'font-lock-face 'eca-chat-option-key-face
                              'pointer 'hand 'keymap eca-chat--header-gear-map)))))

(defun eca-chat--number->friendly-number (n)
  "Format N as `x.yM` for |N| >= 1M, `x.yK` for |N| >= 1K.
Otherwise show plain integer."
  (cond
   ((not n)
    "")

   ((>= (abs n) 1000000)
    (let* ((m (/ (abs n) 1000000.0))
           (s (format "%.1f" m))
           (s (if (string-match "\\.0\\'" s) (substring s 0 -2) s)))
      (concat (if (< n 0) "-" "") s "M")))
   ((>= (abs n) 1000)
    (let* ((k (/ (abs n) 1000.0))
           (s (format "%.1f" k))
           (s (if (string-match "\\.0\\'" s) (substring s 0 -2) s)))
      (concat (if (< n 0) "-" "") s "K")))
   (t (number-to-string n))))

(defun eca-chat--subagent-usage-str (tool-call-id)
  "Return a formatted usage string for subagent TOOL-CALL-ID.
Returns a string like \"31.5K / 200K\" or \"\" if no usage data."
  (if-let* ((usage (gethash tool-call-id eca-chat--subagent-usage))
            (session-tokens (plist-get usage :session-tokens))
            (context-limit (plist-get usage :context-limit)))
      (format "%s / %s"
              (eca-chat--number->friendly-number session-tokens)
              (eca-chat--number->friendly-number context-limit))
    ""))

(defun eca-chat--progress-number-string (n)
  "Format progress number N, dropping a zero fraction."
  (if (and (floatp n) (= n (ffloor n)))
      (number-to-string (truncate n))
    (number-to-string n)))

(defun eca-chat--tool-call-progress-info (progress)
  "Build a propertized progress string from tool call PROGRESS.
PROGRESS is a plist with :progress, and optional :total and :message."
  (let* ((value (plist-get progress :progress))
         (total (plist-get progress :total))
         (message (plist-get progress :message))
         (message (unless (or (null message) (string-empty-p message))
                    message))
         (count (cond
                 ((and value total)
                  (format "%s/%s"
                          (eca-chat--progress-number-string value)
                          (eca-chat--progress-number-string total)))
                 ((and value (not message))
                  (eca-chat--progress-number-string value))))
         (text (string-join (delq nil (list count message)) " · ")))
    (if (string-empty-p text)
        ""
      (propertize (format " (%s)" text)
                  'font-lock-face 'eca-chat-tool-call-progress-face))))

(defun eca-chat--subagent-steps-info (step max-steps usage-str)
  "Build a propertized steps-info string from STEP, MAX-STEPS and USAGE-STR."
  (propertize (cond
               ((and step max-steps (not (string-empty-p usage-str)))
                (format " (%d/%d steps, %s)" step max-steps usage-str))
               ((and step (not (string-empty-p usage-str)))
                (format " (%d steps, %s)" step usage-str))
               ((not (string-empty-p usage-str))
                (format " (%s)" usage-str))
               ((and step max-steps)
                (format " (%d/%d steps)" step max-steps))
               (step
                (format " (%d steps)" step))
               (t ""))
              'font-lock-face 'eca-chat-subagent-steps-info-face))

(defun eca-chat--usage-segment-str (segment)
  "Return the string of the usage SEGMENT of `eca-chat-usage-string-format'.
Segments without a value return an empty string."
  (let ((cost (lambda (v) (if v (concat "$" v) ""))))
    (pcase segment
      (:message-input-tokens (eca-chat--number->friendly-number eca-chat--message-input-tokens))
      (:message-output-tokens (eca-chat--number->friendly-number eca-chat--message-output-tokens))
      (:session-tokens (eca-chat--number->friendly-number eca-chat--session-tokens))
      ((or :message-cost :last-message-cost) (funcall cost eca-chat--message-cost))
      (:session-cost (funcall cost eca-chat--session-cost))
      (:quota (if eca-chat--quota
                  (eca-chat--mode-line-escape (eca--quota-short-str eca-chat--quota))
                ""))
      (:context-limit (eca-chat--number->friendly-number eca-chat--session-limit-context))
      (:output-limit (eca-chat--number->friendly-number eca-chat--session-limit-output))
      (:session-tokens-percentage
       (if (and eca-chat--session-tokens
                eca-chat--session-limit-context
                (> eca-chat--session-limit-context 0))
           (format "%.2f%%%%"
                   (* 100 (/ (float eca-chat--session-tokens) eca-chat--session-limit-context)))
         ""))
      ((pred stringp) segment)
      (_ ""))))

(defun eca-chat--usage-str ()
  "Return the usage string of this chat, or nil when there is nothing to show."
  (when (or eca-chat--message-input-tokens
            eca-chat--message-output-tokens
            eca-chat--session-tokens
            eca-chat--message-cost
            eca-chat--session-cost
            eca-chat--quota)
    (let ((str (->> eca-chat-usage-string-format
                    (-map (lambda (segment)
                            (propertize (eca-chat--usage-segment-str segment)
                                        'font-lock-face 'eca-chat-usage-string-face)))
                    (string-join)
                    ;; Drop parens left empty by absent costs/quota.
                    (replace-regexp-in-string " *( *)" "")
                    (string-trim))))
      (unless (string-empty-p str)
        (propertize str 'help-echo (eca-chat--usage-help))))))

(defun eca-chat--mode-line-escape (str)
  "Return STR with `%' doubled to be displayed literally in the mode line.
Text properties of STR are kept."
  (replace-regexp-in-string "%" (lambda (m) (concat m m)) str t t))

(defun eca-chat--usage-help ()
  "Return the help-echo text detailing the usage of this chat."
  (let ((usage (delq nil
                     (list (when eca-chat--session-tokens
                             (concat "Session tokens: "
                                     (eca-chat--number->friendly-number eca-chat--session-tokens)
                                     (when eca-chat--session-limit-context
                                       (concat " / " (eca-chat--number->friendly-number
                                                      eca-chat--session-limit-context)))))
                           (when eca-chat--message-cost
                             (concat "Last message cost: $" eca-chat--message-cost))
                           (when eca-chat--session-cost
                             (concat "Session cost: $" eca-chat--session-cost)))))
        (quota (when eca-chat--quota
                 (cons (format "Subscription quota (%s)"
                               (eca--quota-updated-str eca-chat--quota))
                       (mapcar (lambda (line) (concat " " line))
                               (eca--quota-window-lines eca-chat--quota))))))
    (string-join (append usage (when (and usage quota) '("")) quota) "\n")))

(defun eca-chat--format-duration (secs)
  "Format SECS into a human-readable duration string.
Returns \"Xs\" for < 60s, \"Xm Ys\" for < 1h and \"Xh Ym\" from then
on, like a background job running for hours, leaving out zero seconds
or minutes: \"Xm\" and \"Xh\"."
  (let ((hours (/ secs 3600))
        (mins (/ (mod secs 3600) 60))
        (remaining-secs (mod secs 60)))
    (cond
     ((< secs 60)            (format "%ds" secs))
     ((< secs 3600)          (if (zerop remaining-secs)
                                 (format "%dm" mins)
                               (format "%dm %ds" mins remaining-secs)))
     ((zerop mins)           (format "%dh" hours))
     (t                      (format "%dh %dm" hours mins)))))

(defun eca-chat--turn-duration-str ()
  "Return formatted turn duration string, or nil."
  (when-let* ((dur (cond
                    (eca-chat--prompt-start-time
                     (floor (float-time
                             (time-subtract (current-time)
                                            eca-chat--prompt-start-time))))
                    (eca-chat--turn-duration-secs
                     eca-chat--turn-duration-secs))))
    (concat (eca-chat--format-duration dur)
            (when eca-chat--prompt-start-time "…"))))

(defun eca-chat--tps-str ()
  "Return the output tokens per second string of this chat, or nil.
Formatted with `eca-chat-tps-format', nil while the speed of the
last model response is unknown."
  (when (numberp eca-chat--message-output-tps)
    (propertize
     (eca-chat--mode-line-escape
      (format eca-chat-tps-format eca-chat--message-output-tps))
     'face 'eca-chat-tps-face
     'help-echo (format (concat "Output speed of the last response: %d tokens/s\n"
                                "Measured from its first generated token to its end,\n"
                                "excluding tool runs and approval waits.")
                        eca-chat--message-output-tps))))

(defun eca-chat--model-short-name (model)
  "Return MODEL, a full model id, without its provider.
Like claude-sonnet-4-5 for anthropic/claude-sonnet-4-5."
  (car (last (split-string model "/"))))

(defun eca-chat--turn-time-str (ms)
  "Return MS, how long a turn took in milliseconds, as a short string.
In tenths of seconds under a minute, like 9.8s, else like 1m 12s."
  (if (< ms 59950)
      (format "%.1fs" (/ ms 1000.0))
    (eca-chat--format-duration (round ms 1000))))

(defun eca-chat--turn-tokens-str (tokens kind)
  "Return TOKENS tokens of KIND, like 412 output tokens or 2.4K."
  (format "%s %s token%s"
          (eca-chat--number->friendly-number tokens) kind
          (if (= tokens 1) "" "s")))

(defun eca-chat--turn-usage-segment (segment content)
  "Return SEGMENT of `eca-chat-turn-usage-format' for CONTENT, or nil.
CONTENT is a `turnUsage' content, which may lack the value."
  (pcase segment
    (:model (-some-> (plist-get content :model) (eca-chat--model-short-name)))
    (:time (-some-> (plist-get content :totalTimeMs) (eca-chat--turn-time-str)))
    (:output-tokens (-some-> (plist-get content :outputTokens)
                      (eca-chat--turn-tokens-str "output")))
    (:tps (-some->> (plist-get content :outputTps) (format "%d tok/s")))
    (:input-tokens (-some-> (plist-get content :inputTokens)
                     (eca-chat--turn-tokens-str "input")))
    (:cost (-some->> (plist-get content :cost) (concat "$")))))

(defun eca-chat--turn-usage-help (content)
  "Return the help of the line telling what the turn of CONTENT used.
CONTENT is a `turnUsage' content, the help tells it all."
  (-let (((&plist :model model :totalTimeMs ms :outputTokens output
                  :outputTps tps :inputTokens input :cost cost)
          content))
    (string-join
     (delq nil
           (list (when model (concat "Model: " model))
                 (when ms (format "Time: %s, from the prompt to the end of the turn"
                                  (eca-chat--turn-time-str ms)))
                 (when output (format "Output tokens: %d, %s" output
                                      "thinking, tool calls and subagents included"))
                 (when tps (format "Output speed: %d tokens/s, %s" tps
                                   "on average while the model generated, subagents excluded"))
                 (when input (format "Input tokens: %d, cache and subagents included"
                                     input))
                 (when cost (concat "Cost: $" cost))))
     "\n")))

(defun eca-chat--turn-usage-line (content)
  "Return the line telling what the turn of CONTENT used, or nil.
CONTENT is the `turnUsage' content ending the turn.  The line has
the segments of `eca-chat-turn-usage-format' with a value, nil when
none has."
  (when-let* ((segments (delq nil (mapcar (lambda (segment)
                                            (eca-chat--turn-usage-segment segment content))
                                          eca-chat-turn-usage-format))))
    (propertize (string-join segments " · ")
                'font-lock-face 'eca-chat-turn-usage-face
                'help-echo (eca-chat--turn-usage-help content)
                'eca-chat-turn-usage content
                ;; It shows as is, not as markdown.
                'eca-no-fontify t)))

(defun eca-chat--turn-usage-tells-time-p (content)
  "Return non-nil when the line of CONTENT tells the turn's time or speed.
CONTENT is a `turnUsage' content, the line is drawn with the segments
of `eca-chat-turn-usage-format', see `eca-chat--turn-usage-line'."
  (seq-some (lambda (segment)
              (and (memq segment '(:time :tps))
                   (eca-chat--turn-usage-segment segment content)))
            eca-chat-turn-usage-format))

(defun eca-chat--insert-turn-usage (content)
  "Insert under the answer of a turn the line telling what it used.
CONTENT is the `turnUsage' content ending the turn, live or when the
chat is opened again, see `eca-chat--turn-usage-line'.  The copy scope
of the answer ends before the line, see `eca-chat-copy-at-point'.
Once the line tells the time or speed of a turn that ended, the mode
line leaves them out, see `eca-chat--turn-usage-told'."
  (when-let* ((line (eca-chat--turn-usage-line content)))
    (eca-chat--refresh-copy-scopes)
    (let ((bol? (save-excursion
                  (goto-char (eca-chat--content-insertion-point))
                  (bolp))))
      (eca-chat--add-text-content (concat (unless bol? "\n") line "\n")))
    ;; The server tells what a turn used after telling it ended
    ;; (`chat/statusChanged' idle), when a queued prompt may already
    ;; run the next turn, whose time and speed the mode line keeps
    ;; telling.  Older history pages tell what older turns used.
    (when (and (not eca-chat--chat-loading)
               (not eca-chat--insertion-point-override)
               (eca-chat--turn-usage-tells-time-p content))
      (setq-local eca-chat--turn-usage-told t)
      (force-mode-line-update))))

(defun eca-chat--has-pending-approvals-p ()
  "Return non-nil if current buffer has any pending approval tool call.
The buffer scan result is cached since mode-line, tab-line and
header-line call this on every redisplay; rescanning a long chat
each time is too slow (#307).  Tool call lifecycle events and
`eca-chat--clear' mark the cache stale."
  (when (eq eca-chat--pending-approvals-cache 'dirty)
    (setq-local eca-chat--pending-approvals-cache
                (save-excursion
                  (goto-char (point-min))
                  (not (null (text-property-search-forward
                              'eca-tool-call-pending-approval-accept t t))))))
  eca-chat--pending-approvals-cache)

(defun eca-chat--needs-attention-p (buffer)
  "Return non-nil when chat BUFFER is waiting on the user.
A chat needs attention when it has a pending tool call approval
or an unanswered question.  A still loading chat is busy, not
waiting, so it is not considered."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (derived-mode-p 'eca-chat-mode)
              (or (eca-chat--has-pending-approvals-p)
                  (and eca-chat--pending-questions t))))))

(defun eca-chat-session-status (session)
  "Return the aggregated status of all chats in SESSION.
Return the symbol `waiting-approval' when any chat waits on the
user (pending tool call approval or question), `running' when any
chat is actively loading, otherwise `idle'.  A chat in the
transient `stopping' state is treated as idle since it is winding
down and visually looks idle."
  (let ((buffers (-filter #'buffer-live-p
                          (eca-vals (eca--session-chats session)))))
    (cond
     ((-first #'eca-chat--needs-attention-p buffers) 'waiting-approval)
     ((-first (lambda (buffer)
                (eq (buffer-local-value 'eca-chat--chat-loading buffer) t))
              buffers)
      'running)
     (t 'idle))))

(defun eca-chat-status (buffer)
  "Return the status symbol of chat BUFFER.
One of `waiting-approval', `waiting-answer', `stopping',
`running' or `idle'."
  (with-current-buffer buffer
    (cond
     ((eca-chat--has-pending-approvals-p) 'waiting-approval)
     (eca-chat--pending-questions 'waiting-answer)
     ((eq eca-chat--chat-loading 'stopping) 'stopping)
     (eca-chat--chat-loading 'running)
     (t 'idle))))

(defun eca-chat-elapsed-str (buffer)
  "Return elapsed or last turn duration string of chat BUFFER.
Nil when BUFFER is not live or never ran a prompt."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (eca-chat--turn-duration-str))))

(defun eca-chat-buffers (session)
  "Return SESSION's live chat buffers ordered oldest-first."
  (-filter #'buffer-live-p
           (eca-chat--session-chats-oldest-first session)))

(defun eca-chat--notify-status-changed (session)
  "Run `eca-chat-session-status-changed-functions' for SESSION.
No-op when SESSION is nil.  Called on transitions that may change the
aggregated session status so integrations can refresh."
  (when session
    (run-hook-with-args 'eca-chat-session-status-changed-functions session)))

(defun eca-chat-unread-p (buffer)
  "Return non-nil when BUFFER has a finished response not yet seen."
  (and (buffer-live-p buffer)
       (buffer-local-value 'eca-chat--unread buffer)))

(defun eca-chat-session-unread-count (session)
  "Return how many live chats of SESSION have an unread response."
  (-count #'eca-chat-unread-p (eca-vals (eca--session-chats session))))

(defun eca-chat--response-seen-p (session)
  "Return non-nil when the finished response of the current chat is seen.
It is when a window of a visible frame displays the chat, a window of
an invisible or iconified frame not counting, or when a function of
`eca-chat-response-seen-functions', called with SESSION, tells it
shows elsewhere."
  (or (get-buffer-window (current-buffer) 'visible)
      (with-demoted-errors "eca-chat-response-seen-functions: %S"
        (run-hook-with-args-until-success
         'eca-chat-response-seen-functions session))))

(defun eca-chat--clear-unread (&optional session)
  "Clear the unread flag of the current chat buffer, notifying SESSION.
When SESSION is nil, resolve it from the buffer.  No-op when the
buffer is not unread."
  (when eca-chat--unread
    (let ((session (or session (ignore-errors (eca-session)))))
      (setq-local eca-chat--unread nil)
      (eca-chat--invalidate-tab-line-cache session)
      (eca-chat--force-tab-line-update)
      (eca-chat--notify-status-changed session))))

(defun eca-chat--clear-unread-when-visible (window)
  "Clear unread state for the chat displayed in visible WINDOW.
Called by `pre-redisplay-functions', including after frame restoration.
WINDOW need not be selected or scrolled to the end of the response."
  (when (window-live-p window)
    (with-current-buffer (window-buffer window)
      (when (and eca-chat--unread
                 (eq t (frame-visible-p (window-frame window))))
        (eca-chat--clear-unread)))))

(defun eca-chat--maybe-notify-status-changed (session content)
  "Notify a status change for SESSION when CONTENT can alter attention.
Tool-call lifecycle events add or clear a pending approval, and
metadata/usage events update titles and costs shown by integrations,
so the status recompute is limited to those content types to avoid
scanning the buffer on every streamed chunk."
  (when (member (plist-get content :type)
                '("toolCallRun" "toolCallRunning" "toolCalled" "toolCallRejected"
                  "metadata" "usage"))
    (eca-chat--notify-status-changed session)))

(defun eca-chat--maybe-run-tool-call-functions (session content)
  "Run `eca-chat-tool-call-functions' when CONTENT is a tool call event.
Only the tool-call lifecycle content types trigger the hook, so
subscribers are not called for every chunk streamed to SESSION."
  (when (member (plist-get content :type)
                '("toolCallRun" "toolCallRunning" "toolCalled" "toolCallRejected"))
    (with-demoted-errors "eca-chat-tool-call-functions: %S"
      (run-hook-with-args 'eca-chat-tool-call-functions session content))))

(defun eca-chat--awaiting-tool-call-ids-update (ids content)
  "Return the tool call IDS awaiting approval updated with CONTENT.
Preparing or running a tool call adds its id; once it starts running,
is called or is rejected the id is removed.  Other content leaves IDS
unchanged."
  (let ((id (plist-get content :id)))
    (pcase (plist-get content :type)
      ((or "toolCallPrepare" "toolCallRun")
       (if (member id ids) ids (cons id ids)))
      ((or "toolCallRunning" "toolCalled" "toolCallRejected")
       (remove id ids))
      (_ ids))))

(defun eca-chat--accept-batch-auto-approve-p (batch content)
  "Non-nil when CONTENT asks approval for a tool call of BATCH.
BATCH is shaped like `eca-chat--accept-batch'.  `ask_user' tool calls
are questions to the user, so they are never approved automatically."
  (and (equal (plist-get content :type) "toolCallRun")
       (plist-get content :manualApproval)
       (not (equal (plist-get content :name) "ask_user"))
       (member (plist-get content :id) (plist-get batch :ids))))

(defun eca-chat--accept-batch-narrow (batch ids)
  "Return BATCH keeping only its tool calls among IDS.
BATCH is shaped like `eca-chat--accept-batch'.  Nil once no tool call
of BATCH is left."
  (when-let* ((kept (seq-filter (lambda (id) (member id ids))
                                (plist-get batch :ids))))
    (list :save (plist-get batch :save) :ids kept)))

(defun eca-chat--track-tool-call (session chat-id content)
  "Track tool call CONTENT and auto-approve it for the accept batch.
Updates `eca-chat--awaiting-tool-call-ids' and, when CONTENT asks
approval for a tool call of `eca-chat--accept-batch', approves it
through SESSION.  CHAT-ID is the chat owning the tool call, the
subagent chat for subagent tool calls.  Runs in the chat buffer
showing the tool call."
  (let* ((batch eca-chat--accept-batch)
         (id (plist-get content :id))
         (approve? (eca-chat--accept-batch-auto-approve-p batch content))
         (awaiting (eca-chat--awaiting-tool-call-ids-update
                    eca-chat--awaiting-tool-call-ids content)))
    (setq-local eca-chat--awaiting-tool-call-ids awaiting)
    (setq-local eca-chat--accept-batch
                (eca-chat--accept-batch-narrow
                 batch (if approve? (remove id awaiting) awaiting)))
    (when approve?
      (eca-api-notify session
                      :method "chat/toolCallApprove"
                      :params (append (list :chatId chat-id :toolCallId id)
                                      (when-let* ((save (plist-get batch :save)))
                                        (list :save save)))))))

(defun eca-chat--maybe-revert-changed-file (content)
  "Revert the buffer visiting the file changed by tool call CONTENT.
Only acts when `eca-chat-auto-revert-changed-files' is non-nil and
CONTENT is a finished tool call (`toolCalled') whose details are a
fileChange.  The buffer is reverted the way `auto-revert-mode' does it,
and only when it has no unsaved changes and the file on disk changed
since it was visited, so a preview or a failed edit leaves it alone.
Errors are demoted so they never break chat rendering."
  (when (and eca-chat-auto-revert-changed-files
             (equal (plist-get content :type) "toolCalled"))
    (let ((details (plist-get content :details)))
      (when (equal (plist-get details :type) "fileChange")
        (with-demoted-errors "eca-chat auto revert: %S"
          (when-let* ((path (plist-get details :path))
                      (buffer (find-buffer-visiting
                               (eca--path-remote-to-local path)))
                      ((not (buffer-modified-p buffer)))
                      ((not (verify-visited-file-modtime buffer)))
                      ((file-exists-p (buffer-file-name buffer))))
            (with-current-buffer buffer
              (revert-buffer 'ignore-auto 'dont-ask 'preserve-modes))))))))

(defun eca-chat--chat-status-prefix ()
  "Return a status prefix string for the current chat buffer.
Returns \"🚧 \" for pending approvals, \"⏳ \" for loading, or \"\" otherwise."
  (cond
   ((eca-chat--has-pending-approvals-p) "🚧 ")
   (eca-chat--chat-loading "⏳ ")
   (t "")))

(defun eca-chat--tab-line-tab-name (buffer)
  "Return a formatted tab label for chat BUFFER.
Shows a ● marker for unread responses and a 🚧 prefix for pending
approvals."
  (with-current-buffer buffer
    (let* ((title (eca-chat-title))
           (pending (eca-chat--has-pending-approvals-p))
           (unread (eca-chat-unread-p buffer)))
      (concat " "
              (when unread
                (propertize "● " 'face 'eca-chat-tab-unread-face))
              (when pending "🚧 ")
              title " "))))

(defun eca-chat--tab-line-active-p (buffer)
  "Return non-nil if BUFFER needs active tab styling."
  (and (buffer-live-p buffer)
       (or (buffer-local-value 'eca-chat--chat-loading buffer)
           (with-current-buffer buffer
             (eca-chat--has-pending-approvals-p)))))

(defun eca-chat--tab-line-tab-data (buffer)
  "Return cached tab data for chat BUFFER."
  (when (buffer-live-p buffer)
    `(tab
      (name . ,(eca-chat--tab-line-tab-name buffer))
      (buffer . ,buffer)
      (active . ,(eca-chat--tab-line-active-p buffer)))))

(defun eca-chat--tab-line-stable-tabs (session)
  "Return stable tab descriptors for SESSION."
  (or (gethash session eca-chat--tab-line-cache-by-session)
      (puthash session
               (-keep #'eca-chat--tab-line-tab-data
                      (eca-chat--session-chats-oldest-first session))
               eca-chat--tab-line-cache-by-session)))

(defun eca-chat--tab-line-face (tab _tabs face _selected-p _buffer)
  "Return FACE for TAB styled by selection, activity, and unread state.
Uses `eca-tab-inactive-face' for non-selected idle tabs,
`eca-chat-tab-active-face' for selected active tabs,
`eca-chat-tab-inactive-active-face' for non-selected active tabs,
and `eca-chat-tab-unread-face' for tabs with an unseen finished response.
Active tabs are loading or awaiting approval and take precedence."
  (let* ((buf (cdr (assq 'buffer tab)))
         (selectedp (cdr (assq 'selected tab)))
         (cached-active (assq 'active tab))
         (activep (if cached-active
                      (cdr cached-active)
                    (and buf (buffer-live-p buf)
                         (eca-chat--tab-line-active-p buf))))
         (unreadp (and buf (eca-chat-unread-p buf))))
    (cond
     ((and activep (not selectedp))
      `(:inherit (eca-chat-tab-inactive-active-face ,face)))
     (activep
      `(:inherit (eca-chat-tab-active-face ,face)))
     (unreadp
      `(:inherit (eca-chat-tab-unread-face ,face)))
     ((not selectedp)
      `(:inherit (eca-tab-inactive-face ,face)))
     (t face))))

(defun eca-chat--tab-line-tabs ()
  "Return tab descriptors for all chats in the current session.
Each tab is an alist with `name', `buffer', `active' and
`selected' entries.  Tabs are ordered oldest-first so new chats
appear on the right."
  (when-let* ((session (ignore-errors (eca-session))))
    (let ((current-buf (current-buffer)))
      (-keep (lambda (tab)
               (let ((buf (cdr (assq 'buffer tab))))
                 (when (buffer-live-p buf)
                   (append tab `((selected . ,(eq buf current-buf)))))))
             (eca-chat--tab-line-stable-tabs session)))))

(defun eca-chat--switch-tab (offset)
  "Switch to the chat tab OFFSET positions away, wrapping around.
Return the selected buffer, or nil when there is nothing to switch."
  (let* ((buffers (-keep (lambda (tab) (cdr (assq 'buffer tab)))
                         (eca-chat--tab-line-tabs)))
         (pos (-elem-index (current-buffer) buffers)))
    (when (and pos (> (length buffers) 1))
      (let ((buffer (nth (mod (+ pos offset) (length buffers)) buffers))
            (switch-to-buffer-obey-display-actions nil))
        (switch-to-buffer buffer)
        buffer))))

(defun eca-chat-previous-tab (&optional arg)
  "Switch to the ARGth previous chat tab, wrapping around.
Falls back to `previous-buffer' when the chat tab-line is off.
Emacs 31 only binds `C-x <left>' to tab switching under
`global-tab-line-mode', so chat buffers bind it themselves."
  (interactive "p")
  (if (bound-and-true-p tab-line-mode)
      (eca-chat--switch-tab (- (or arg 1)))
    (previous-buffer arg)))

(defun eca-chat-next-tab (&optional arg)
  "Switch to the ARGth next chat tab, wrapping around.
Falls back to `next-buffer' when the chat tab-line is off.
Emacs 31 only binds `C-x <right>' to tab switching under
`global-tab-line-mode', so chat buffers bind it themselves."
  (interactive "p")
  (if (bound-and-true-p tab-line-mode)
      (eca-chat--switch-tab (or arg 1))
    (next-buffer arg)))

(defun eca-chat--tab-line-close-tab (&optional e)
  "Close the chat tab clicked on.
The chat's `kill-buffer' hook switches any window showing it to a
sibling chat first, so the dedicated chat window keeps showing a
chat.  E is the mouse event."
  (interactive "e")
  (let* ((posnp (event-start e))
         (tab-prop (get-pos-property 1 'tab (car (posn-string posnp))))
         (buffer (if (bufferp tab-prop)
                     tab-prop
                   (cdr (assq 'buffer tab-prop)))))
    (when (and buffer (buffer-live-p buffer))
      (kill-buffer buffer))))

(defvar eca-chat--tab-close-map
  (let ((map (make-sparse-keymap)))
    (define-key map [tab-line mouse-1] #'eca-chat--tab-line-close-tab)
    (define-key map [tab-line mouse-2] #'eca-chat--tab-line-close-tab)
    map)
  "Keymap for the tab-line close button in chat buffers.")

(defun eca-chat--force-tab-line-update ()
  "Force tab-line to redraw in all chat windows by clearing the render cache."
  (walk-windows
   (lambda (win)
     (when (provided-mode-derived-p
            (buffer-local-value 'major-mode (window-buffer win))
            'eca-chat-mode)
       (set-window-parameter win 'tab-line-cache nil)))
   nil t)
  (force-mode-line-update t))

(defun eca-chat--sync-last-buffer ()
  "Update session last-chat-buffer to track the current chat buffer."
  (when-let* ((session (ignore-errors (eca-session))))
    (eca-chat--clear-unread session)
    (unless (eq (eca--session-last-chat-buffer session) (current-buffer))
      (setf (eca--session-last-chat-buffer session) (current-buffer)))))

(defun eca-chat-add-workspace-root ()
  "Prompt for a directory and add it as workspace."
  (interactive)
  (when-let* ((session (eca-session)))
    (let ((folder (read-directory-name "Add workspace: ")))
      (eca--session-add-workspace-folder session folder)
      (force-mode-line-update))))

(defun eca-chat-remove-workspace-root ()
  "Prompt for a workspace folder to remove from the current session.
Refuses when only one folder remains.  In `merged' worktree mode, a
removed folder sharing its git-common-dir with another session folder
may be auto-re-added on the next buffer visit."
  (interactive)
  (when-let* ((session (eca-session)))
    (let ((folders (eca--session-workspace-folders session)))
      (cond
       ((null folders)
        (user-error "No workspace folders to remove"))
       ((<= (length folders) 1)
        (user-error "Cannot remove the last workspace folder"))
       (t
        (let ((folder (completing-read "Remove workspace: " folders nil t)))
          (eca--session-remove-workspace-folder session folder)
          (force-mode-line-update)))))))

(defvar eca-chat--add-workspace-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1]
      #'eca-chat-add-workspace-root)
    map)
  "Keymap for the modeline [+] workspace button.")

(defvar eca-chat--remove-workspace-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1]
      #'eca-chat-remove-workspace-root)
    map)
  "Keymap for the modeline [-] workspace button.")

(defvar eca-chat--trust-toggle-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1]
      #'eca-chat-toggle-trust)
    map)
  "Keymap for the modeline trust indicator.")

(defun eca-chat--init-progress-str (session)
  "Return init progress string for SESSION, or nil when done.
Shows \"⏳ finished/total · latest-title\" while tasks
are in progress."
  (when-let* ((tasks (eca--session-init-tasks session)))
    (let* ((total (length tasks))
           (finished (length (seq-filter
                              (lambda (entry)
                                (equal "finish" (plist-get (cdr entry) :type)))
                              tasks)))
           (active (seq-filter
                    (lambda (entry)
                      (equal "start" (plist-get (cdr entry) :type)))
                    tasks)))
      (when (> (length active) 0)
        (let ((latest-title (plist-get (cdr (car active)) :title)))
          (propertize (format "⏳ %d/%d · %s" finished total latest-title)
                      'face 'shadow))))))

(defun eca-chat--mode-line-module (session keyword)
  "Return mode-line string segment for module KEYWORD in SESSION."
  (pcase keyword
    (:workspace-folders
     (let ((home (expand-file-name "~")))
       (string-join
        (mapcar (lambda (f)
                  (if (string-prefix-p home f)
                      (concat "~" (substring f (length home)))
                    f))
                (eca--session-workspace-folders session))
        ", ")))
    (:add-workspace-button
     (propertize " [+]"
                 'face 'shadow
                 'mouse-face 'highlight
                 'help-echo "Add workspace folder"
                 'local-map eca-chat--add-workspace-map))
    (:remove-workspace-button
     (when (> (length (eca--session-workspace-folders session)) 1)
       (propertize " [-]"
                   'face 'shadow
                   'mouse-face 'highlight
                   'help-echo "Remove workspace folder"
                   'local-map eca-chat--remove-workspace-map)))
    (:bg-jobs
     (when-let* ((jobs (eca--session-jobs session))
                 (running (seq-count (lambda (j) (string= "running" (plist-get j :status))) jobs)))
       (when (> running 0)
         (propertize (format " [%d %s]" running (if (= running 1) "job" "jobs"))
                     'face 'shadow))))
    (:title
     (eca-chat-title))
    ;; Once a turn ended, the line under its answer tells them.
    (:elapsed-time
     (unless eca-chat--turn-usage-told
       (when-let* ((str (eca-chat--turn-duration-str)))
         (let ((icon (if (eca-chat--has-pending-approvals-p) "🚧" "⏱")))
           (propertize (concat icon " " str)
                       'font-lock-face 'eca-chat-elapsed-time-face)))))
    (:tps
     (unless eca-chat--turn-usage-told
       (eca-chat--tps-str)))
    (:context-bar
     (when-let* ((bar (eca-chat--context-bar)))
       (concat bar " ")))
    (:usage
     (eca-chat--usage-str))
    (:server-version
     (when eca-chat--server-version
       (concat "ECA " eca-chat--server-version)))
    (:init-progress
     (eca-chat--init-progress-str session))
    (:trust
     (let* ((trust? (eca-chat--trust))
            (graphic? (display-graphic-p))
            (face (if trust?
                      'eca-chat-trust-on-face
                    'eca-chat-trust-off-face))
            (help (if trust?
                      "Trust ON - auto-accepting tool calls"
                    "Trust OFF - not auto-accepting tool calls"))
            (symbol (if trust?
                        (if graphic?
                            eca-chat-trust-on-symbol
                          eca-chat-trust-on-symbol-tty)
                      (if graphic?
                          eca-chat-trust-off-symbol
                        eca-chat-trust-off-symbol-tty))))
       (propertize symbol
                   'face face
                   'mouse-face 'highlight
                   'help-echo help
                   'local-map eca-chat--trust-toggle-map)))
    ((pred stringp) keyword)
    (_ "")))

(defun eca-chat--string-pixel-width (string)
  "Return the pixel width of STRING for header and mode line alignment.
Estimate it from the frame's column width without `string-pixel-width'."
  (cond
   ((string-empty-p string) 0)
   ((fboundp 'string-pixel-width) (string-pixel-width string))
   (t (* (string-width string) (frame-char-width)))))

(defun eca-chat--mode-line-pixel-width (string)
  "Return the pixel width of STRING when shown in the mode line.
It is measured with the `mode-line' face appended, as its font or
box may differ from the default face."
  (if (string-empty-p string)
      0
    (let ((string (copy-sequence string)))
      (add-face-text-property 0 (length string) 'mode-line t string)
      (eca-chat--string-pixel-width string))))

(defun eca-chat--mode-line-available-width ()
  "Return the pixel width usable by the mode line of the selected window.
It spans from the window left edge to the right edge of its text area,
the `right' position where right-aligned segments end."
  (- (nth 2 (window-inside-pixel-edges))
     (nth 0 (window-pixel-edges))))

(defun eca-chat--mode-line-elided (string start)
  "Return STRING with its first START chars replaced by \"…\".
START 0 keeps STRING whole, and START past its end drops all of it."
  (cond
   ((zerop start) string)
   ((> start (length string)) "")
   (t (concat "…" (substring string start)))))

(defun eca-chat--mode-line-elide-start (string max-width)
  "Return how many first chars of STRING to elide to fit MAX-WIDTH pixels.
The result is for `eca-chat--mode-line-elided': 0 when STRING fits,
past its end when not even \"…\" does."
  (cond
   ((<= (eca-chat--mode-line-pixel-width string) max-width) 0)
   ((> (eca-chat--mode-line-pixel-width "…") max-width)
    (1+ (length string)))
   (t
    ;; Bisect the smallest start whose elided tail fits.
    (let ((lo 1)
          (hi (length string)))
      (while (< lo hi)
        (let ((mid (/ (+ lo hi) 2)))
          (if (<= (eca-chat--mode-line-pixel-width
                   (eca-chat--mode-line-elided string mid))
                  max-width)
              (setq hi mid)
            (setq lo (1+ mid)))))
      lo))))

(defun eca-chat--mode-line-layout (left right)
  "Return (LEFT-START RIGHT-START RIGHT-WIDTH) to show LEFT and RIGHT.
The starts are the chars to elide from each side, see
`eca-chat--mode-line-elided', for RIGHT, then RIGHT-WIDTH pixels wide,
to fit flush right in the mode line of the selected window: LEFT is
elided first, then RIGHT when it does not fit alone.  The layout is
cached while the texts, window width, font and theme are the same."
  (let* ((width (eca-chat--mode-line-available-width))
         (key (list left right width (frame-char-width)
                    eca-chat--theme-generation)))
    (if (equal key (car eca-chat--mode-line-layout-cache))
        (cdr eca-chat--mode-line-layout-cache)
      (let* ((right-px (eca-chat--mode-line-pixel-width right))
             (layout
              (if (<= right-px width)
                  ;; Keep a space between both sides.
                  (list (eca-chat--mode-line-elide-start
                         left (- width right-px
                                 (eca-chat--mode-line-pixel-width " ")))
                        0
                        right-px)
                (let ((start (eca-chat--mode-line-elide-start right width)))
                  (list (1+ (length left))
                        start
                        (eca-chat--mode-line-pixel-width
                         (eca-chat--mode-line-elided right start)))))))
        (setq eca-chat--mode-line-layout-cache (cons key layout))
        layout))))

(defun eca-chat--mode-line-string (session)
  "Return the mode-line string for SESSION.
Rebuilt only when its inputs change, see `eca-chat--cached-line'.
A running turn's elapsed time and quota ages tick at most once a second."
  (eca-chat--cached-line
   #'eca-chat--mode-line-build session
   (let ((session-p (eca--session-p session)))
     (vector eca-chat--closed
             eca-chat-mode-line-format
             (and session-p (eca--session-workspace-folders session))
             (and session-p (eca--session-jobs session))
             (and session-p (eca--session-init-tasks session))
             eca-chat--custom-title
             eca-chat--title
             eca-chat--turn-usage-told
             (not (null eca-chat--prompt-start-time))
             ;; Seconds of the running turn, else clock seconds for quota ages.
             (cond
              (eca-chat--prompt-start-time
               (floor (- (float-time) (float-time eca-chat--prompt-start-time))))
              (eca-chat--quota (floor (float-time))))
             eca-chat--turn-duration-secs
             (eca-chat--has-pending-approvals-p)
             eca-chat--message-output-tps
             eca-chat-tps-format
             eca-chat--context-breakdown
             eca-chat--session-auto-compact-percentage
             eca-chat-context-bar-width
             eca-chat-context-bar-show-compaction-marker
             eca-chat--message-input-tokens
             eca-chat--message-output-tokens
             eca-chat--session-tokens
             eca-chat--message-cost
             eca-chat--session-cost
             eca-chat--quota
             eca-chat--session-limit-context
             eca-chat--session-limit-output
             eca-chat-usage-string-format
             eca-chat--server-version
             (eca-chat--trust)
             (display-graphic-p)
             eca-chat-trust-on-symbol
             eca-chat-trust-off-symbol
             eca-chat-trust-on-symbol-tty
             eca-chat-trust-off-symbol-tty
             (eca-chat--mode-line-available-width)
             (eca-chat--line-display-key)))))

(defun eca-chat--mode-line-build (session)
  "Build mode-line string for SESSION from `eca-chat-mode-line-format'.
When the window is too narrow for both sides, the start of the left
side is elided, or of the right side when it does not fit alone, so
that the end of the mode line, e.g. `:trust', stays visible."
  (if eca-chat--closed
      (propertize "*Closed session*"
                  'font-lock-face 'eca-chat-system-messages-face)
    (let* ((fmt eca-chat-mode-line-format)
           (spacer-pos (-elem-index :spacer fmt))
           (left-modules (if spacer-pos (-take spacer-pos fmt) fmt))
           (right-modules (when spacer-pos
                            (-drop (1+ spacer-pos) fmt)))
           (left (string-join
                  (-non-nil
                   (-map (lambda (m)
                           (eca-chat--mode-line-module session m))
                         left-modules))
                  ""))
           (right (string-trim
                   (string-join
                    (-non-nil
                     (-map (lambda (m)
                             (eca-chat--mode-line-module session m))
                           right-modules))
                    "")))
           (fill ""))
      ;; Pixel widths need Emacs 29+, on 28 right segments follow left.
      ;; `:align-to' never moves back, so a left side wider than the room
      ;; left would push the right side past the window edge (#341).
      (when (and (not (string-empty-p right))
                 (fboundp 'string-pixel-width))
        (pcase-let ((`(,left-start ,right-start ,right-px)
                     (eca-chat--mode-line-layout left right)))
          (setq left (eca-chat--mode-line-elided left left-start)
                right (eca-chat--mode-line-elided right right-start)
                fill (propertize
                      " " 'display
                      `((space :align-to (- right (,right-px))))))))
      (let ((result (concat left fill right)))
        (if (eca-chat--has-pending-approvals-p)
            (propertize result 'face
                        'eca-chat-approval-modeline-face)
          result)))))

(defun eca-chat--select-window ()
  "Select the chat window, displaying the buffer first if not visible."
  (let ((window (or (get-buffer-window (buffer-name))
                    (eca-chat--display-buffer (current-buffer)))))
    (when (window-live-p window)
      (select-window window))))

(defun eca-chat--display-in-selected-window (buffer)
  "Display BUFFER in the selected window without allowing a split.
Signal a user error when the selected window cannot display BUFFER."
  (when (or (window-minibuffer-p (selected-window))
            (window-dedicated-p (selected-window)))
    (user-error "Selected window cannot display an ECA chat"))
  ;; Current-window mode promises not to split, so it overrides display rules.
  (let ((display-buffer-overriding-action
         '((display-buffer-same-window)
           (inhibit-same-window . nil))))
    (display-buffer buffer)))

(defun eca-chat--display-buffer (buffer)
  "Display BUFFER according to customization.
When `eca-chat-window-side' is nil, display BUFFER in the selected
window unless it is already visible on the selected frame.  Otherwise,
display it on the configured side using either a side window or a
regular directional window.  If `eca-chat-focus-on-open' is non-nil,
select the resulting window."
  (let* ((side eca-chat-window-side)
         (size (when side
                 (if (memq side '(left right))
                     `((window-width . ,eca-chat-window-width))
                   `((window-height . ,eca-chat-window-height)))))
         (display-action
          (when side
            (if eca-chat-use-side-window
                `((display-buffer-in-side-window)
                  (side . ,side)
                  (slot . 0)
                  (dedicated . side)
                  ,@size
                  (window-parameters . ((no-delete-other-windows . t))))
              `((display-buffer-in-direction)
                (direction . ,(pcase side
                                ('top 'above)
                                ('bottom 'below)
                                (_ side)))
                ,@size))))
         (window
          (or
           ;; Already visible: keep it where it is.
           (get-buffer-window buffer)
           ;; Side-based modes reuse a visible chat (new-tab behavior).
           (when side
             (when-let* ((win
                          (if (buffer-local-value
                               'eca-chat--id
                               (window-buffer (selected-window)))
                              (selected-window)
                            (get-window-with-predicate
                             (lambda (w)
                               (buffer-local-value
                                'eca-chat--id (window-buffer w)))))))
               (set-window-buffer win buffer)
               win))
           ;; Nothing to reuse: open according to the configured mode.
           (if side
               (display-buffer buffer display-action)
             (eca-chat--display-in-selected-window buffer)))))
    ;; Select the window to give it focus if configured to do so.
    (when (and window eca-chat-focus-on-open)
      (select-window window))
    window))

(defun eca-chat--pop-window ()
  "Pop eca dedicated window if it exists."
  (let ((buffer (current-buffer)))
    (eca-chat--display-buffer buffer)))

(defun eca-chat--switch-to-buffer (buffer session)
  "Switch to chat BUFFER for SESSION."
  (unless (buffer-live-p buffer)
    (user-error "Chat buffer no longer exists"))
  (if-let* ((window (get-buffer-window buffer)))
      (select-window window)
    (eca-chat--display-buffer buffer))
  (with-current-buffer buffer
    (eca-chat--clear-unread session))
  (setf (eca--session-last-chat-buffer session) buffer)
  buffer)

(defun eca-chat--mark-header ()
  "Mark last messages header."
  (save-excursion
    (goto-char (eca-chat--content-insertion-point))
    (setq-local eca-chat--last-user-message-pos (point))))

(defun eca-chat--insert-turn-sources ()
  "Insert the sources the answer of the turn cited, under the answer.
One line each, in the order of their first citation, left out of the
copy of the answer."
  (when-let* ((sources (reverse eca-chat--turn-sources)))
    (setq-local eca-chat--turn-sources nil)
    (eca-chat--ensure-empty-line-before (eca-chat--content-insertion-point))
    (eca-chat--refresh-copy-scopes)
    (setq-local eca-chat--last-response-copy-start nil)
    (setq-local eca-chat--last-response-copy-kind 'break)
    ;; Not as markdown, which would drop the hover help and highlight.
    (eca-chat--add-text-content
     (propertize
      (mapconcat (-lambda ((url . title))
                   (make-text-button
                    (concat "🌐 " (if (string-empty-p (or title "")) url title)) nil
                    'action (lambda (_) (browse-url url))
                    ;; Emacs 28 needs it for `mouse-1'.
                    'follow-link t
                    'help-echo url))
                 sources "\n")
      'eca-no-fontify t))))

(defun eca-chat--align-tables (&optional from)
  "Align all markdown tables in the chat content area.
When FROM is non-nil, scan from that position; otherwise scan from
the last user message.  Falls back to `point-max' as the end bound
when the prompt area overlay is missing (see #283)."
  (eca-table-align (or from eca-chat--last-user-message-pos (point-min))
                   (or (eca-chat--prompt-area-start-point) (point-max))))

(defvar-local eca-chat--table-layout-width nil
  "Body width of the window the tables were last beautified for.
Nil when the chat was shown in no window.  The tables only depend on
the window width, so `eca-chat--on-window-size-change' lays them out
again only when it changes.")

(defun eca-chat--table-window-width ()
  "Return the body width of the window tables are beautified for.
That is the chat window in the selected frame, as
`eca-table--beautify-at-point' uses, or nil when there is none."
  (when-let* ((win (get-buffer-window (current-buffer))))
    (window-body-width win)))

(defun eca-chat--beautify-tables (&optional from)
  "Apply visual enhancements to markdown tables in the chat buffer.
When FROM is non-nil, scan from that position; otherwise scan from
the last user message.  Respects `eca-chat-table-beautify'.  Falls
back to `point-max' as the end bound when the prompt area overlay
is missing (see #283)."
  (setq eca-chat--table-layout-width (eca-chat--table-window-width))
  (eca-table-beautify (or from eca-chat--last-user-message-pos (point-min))
                      (or (eca-chat--prompt-area-start-point) (point-max))))

(defun eca-chat--on-window-size-change (frame)
  "Debounced handler for window resize; re-evaluates table action bars.
FRAME is the resized frame.  Changes that keep the width the tables
were laid out for, like the minibuffer or a window below growing,
are skipped: beautifying redoes all the tables of the chat."
  (dolist (win (window-list frame 'no-mini))
    (let ((buf (window-buffer win)))
      (when (and (buffer-live-p buf)
                 (eq (buffer-local-value 'major-mode buf) 'eca-chat-mode)
                 (buffer-local-value 'eca-chat-table-beautify buf))
        (with-current-buffer buf
          (unless (equal (eca-chat--table-window-width)
                         eca-chat--table-layout-width)
            (when (timerp eca-chat--table-resize-timer)
              (cancel-timer eca-chat--table-resize-timer))
            (setq eca-chat--table-resize-timer
                  (run-with-idle-timer
                   0.3 nil
                   (lambda (b)
                     (when (buffer-live-p b)
                       (with-current-buffer b
                         (eca-chat--beautify-tables (point-min))
                         ;; Reset truncation if no table wants it anymore
                         (unless (eca-table--any-truncated-p)
                           (setq-local truncate-lines nil)
                           (setq-local word-wrap t)))))
                   buf))))))))

(defun eca-chat--untagged-stretch (beg end)
  "Return the bounds of the untagged text around BEG..END.
The bounds are a cons (LO . HI) of the closest `eca-no-fontify'
runs before BEG and after END, or of the fontifiable buffer edges.
Return nil when BEG..END is not next to any tagged run."
  (save-restriction
    (widen)
    (let* ((limit (eca-chat--fontification-history-end (point-max)))
           (lo (if (and (> beg (point-min))
                        (not (get-text-property (1- beg) 'eca-no-fontify)))
                   (or (previous-single-property-change beg 'eca-no-fontify)
                       (point-min))
                 beg))
           (hi (if (and (< end limit)
                        (not (get-text-property end 'eca-no-fontify)))
                   (or (next-single-property-change end 'eca-no-fontify nil limit)
                       limit)
                 end)))
      (unless (and (= lo (point-min)) (>= hi limit))
        (cons lo (max hi end))))))

(defun eca-chat--find-code-spans (pos)
  "Return the `eca-chat--code-spans' of the paragraph at POS."
  (save-excursion
    (let ((end (progn (goto-char pos)
                      (markdown-end-of-text-block)
                      (point)))
          ;; From after POS: at the start of a paragraph, markdown goes
          ;; to the start of the previous one.
          (beg (progn (goto-char (min (1+ pos) (point-max)))
                      (markdown-beginning-of-text-block)
                      (point)))
          spans)
      (while (markdown-match-code end)
        (push (match-data t) spans))
      (list (current-buffer) beg end (vconcat (nreverse spans))
            (match-data t)))))

(defun eca-chat--code-span-index (spans pos)
  "Return the index of the first of SPANS ending at POS or after.
Return the number of SPANS when none does."
  (let ((low 0)
        (high (length spans)))
    (while (< low high)
      (let ((mid (/ (+ low high) 2)))
        (if (< (nth 1 (aref spans mid)) pos)
            (setq low (1+ mid))
          (setq high mid))))
    low))

(defun eca-chat--inline-code-at-pos-a (orig pos &optional from)
  "Look for the code span at POS among the ones of its paragraph.
ORIG is `markdown-inline-code-at-pos', called with POS and FROM.  It
scans the paragraph from its start for each emphasis candidate, which
makes fontifying a long one grow with the square of its length (#357).
A font-lock pass scans it once here, and then looks its spans up.
Table rows are left to ORIG, as they don't share code spans.  FROM, the
position to look for code spans from, is only passed on when non-nil,
as `markdown-mode' before 2.7 takes POS only."
  (cond
   ((and (eq (car eca-chat--code-spans) (current-buffer))
         (not (eca-table--table-line-at-p pos)))
    (pcase-let ((`(,_ ,beg ,end . ,_) eca-chat--code-spans))
      (unless (and beg (<= beg pos) (< pos end))
        (setq eca-chat--code-spans (eca-chat--find-code-spans pos))))
    (pcase-let* ((`(,_ ,_ ,_ ,spans ,rejected) eca-chat--code-spans)
                 (count (length spans))
                 (index (eca-chat--code-span-index spans pos)))
      ;; Like ORIG, tell nothing when there is no span from FROM on.
      (when (< (if from (eca-chat--code-span-index spans (1+ from)) 0)
               count)
        ;; Past the last span, ORIG goes by the last match it rejected,
        ;; one in a code block or a comment.  Emphasis then doesn't run
        ;; into a code block, hiding its markup there.
        (set-match-data (if (< index count) (aref spans index) rejected))
        (let ((group (if (eq (char-after (match-beginning 0)) ?`) 0 1)))
          (and (<= (match-beginning group) pos)
               (> (match-end 0) pos))))))
   (from (funcall orig pos from))
   (t (funcall orig pos))))

(advice-add 'markdown-inline-code-at-pos :around
            #'eca-chat--inline-code-at-pos-a)

(defun eca-chat--fontify-region (beg end &optional loudly)
  "Custom `font-lock-fontify-region-function' for chat buffers.
Walks BEG..END in `eca-no-fontify' property runs.  For each
untagged sub-range delegates to `font-lock-default-fontify-region'
forwarding LOUDLY; tagged sub-ranges are skipped entirely, which
avoids running gfm/markdown matchers (the dominant CPU cost
reported in #234) over still-streaming tool-call argument bodies
that have not yet stabilized.

Each untagged sub-range is fontified narrowed to the untagged text
around it: font-lock extends the region to whole lines and markdown
extends it to paragraph and block boundaries, which would otherwise
pull the adjacent tagged text back in and fontify it anyway.  A
construct crossing the edge of the tagged text, like a code block
fenced on both sides of it, keeps the match data markdown stores
out of the narrowing, and font-lock signals: the sub-range is then
fontified widened, as without the narrowing.

Cleanup is automatic: the `toolCalled' arm replaces the body with
fresh, un-tagged content, so on the next redisplay jit-lock asks
this function to refontify, the property is gone and the default
fontifier runs normally.

Returns `(jit-lock-bounds BEG . END)' with the bounds font-lock
extended the region to, which markdown does to whole paragraphs.
Told only of the chunk it asked for, jit-lock would fontify a long
paragraph again for each of its chunks, hanging Emacs (#357)."
  (let* ((pos beg)
         (fontify-end (min (eca-chat--fontification-history-end end)
                           (1+ (buffer-size))))
         (done-beg beg)
         (done-end end)
         (fontify (lambda (from to)
                    (let ((eca-chat--code-spans (list (current-buffer))))
                      (pcase (font-lock-default-fontify-region from to loudly)
                        (`(jit-lock-bounds ,real-beg . ,real-end)
                         (setq done-beg (min done-beg real-beg)
                               done-end (max done-end real-end))))))))
    (while (< pos fontify-end)
      (let ((skip (get-text-property pos 'eca-no-fontify))
            (next (or (next-single-property-change
                       pos 'eca-no-fontify nil fontify-end)
                      fontify-end)))
        (unless skip
          (if-let* ((stretch (eca-chat--untagged-stretch pos next)))
              (progn
                ;; Propertize widened first: narrowed, `syntax-propertize'
                ;; can't see the text before the narrowing.
                (syntax-propertize next)
                (condition-case nil
                    (save-restriction
                      (narrow-to-region (car stretch) (cdr stretch))
                      (let ((font-lock-dont-widen t))
                        (funcall fontify pos next)))
                  ;; Match data out of the narrowing, see the docstring.
                  (error (funcall fontify pos next))))
            (funcall fontify pos next)))
        (setq pos next)))
    `(jit-lock-bounds ,done-beg . ,done-end)))

(defun eca-chat--font-lock-ensure (beg end)
  "Fontify BEG to END without shifting visible chat windows.
Hidden markdown markup can change display geometry after streaming.
Preserve window starts and force a cheap redisplay update so fenced
block layout settles before later point motion."
  (prog1
      (eca-chat--with-preserved-scroll
        (font-lock-ensure beg end))
    (force-window-update (current-buffer))))

(defun eca-chat--schedule-fontify ()
  "Schedule a deferred `font-lock-ensure' for the current chat buffer.
Cancels any previously scheduled timer.  Does nothing when
`eca-chat-fontify-debounce-interval' is nil, letting jit-lock cover
visible-area fontification and relying on the final ensure at
end-of-stream for correctness.

The scoped region runs from `eca-chat--last-user-message-pos' (the
start of the current turn) to `point-max', so cost is bounded by
the new turn instead of the full chat history.

The timer skips a chat not shown in any window: there is no layout
to settle, jit-lock fontifies the text once the chat is shown, and
the final ensure at end-of-stream still runs."
  (when (timerp eca-chat--fontify-timer)
    (cancel-timer eca-chat--fontify-timer))
  (setq eca-chat--fontify-timer nil)
  (when (numberp eca-chat-fontify-debounce-interval)
    (let ((buf (current-buffer)))
      (setq eca-chat--fontify-timer
            (run-with-idle-timer
             eca-chat-fontify-debounce-interval nil
             (lambda ()
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (setq eca-chat--fontify-timer nil)
                   (when (get-buffer-window buf t)
                     (eca-chat--font-lock-ensure
                      (or eca-chat--last-user-message-pos (point-min))
                      (point-max)))))))))))

(defun eca-chat--copy-region-text (beg end)
  "Return plain text between BEG and END."
  (buffer-substring-no-properties beg end))

(defun eca-chat--copy-region (start end description)
  "Copy text between START and END and show DESCRIPTION."
  (let ((buffer (or (and (markerp start) (marker-buffer start))
                    (current-buffer)))
        (beg (if (markerp start) (marker-position start) start))
        (finish (if (markerp end) (marker-position end) end)))
    (with-current-buffer buffer
      (kill-new (string-trim-right
                 (eca-chat--copy-region-text beg finish))))
    (message "Copied %s" description)))

(defun eca-chat--make-copy-scope (start end kind prop &optional front-advance)
  "Create an invisible copy scope overlay from START to END.
KIND is the copied content kind.  PROP marks the overlay type.
When FRONT-ADVANCE is non-nil, text inserted at START stays out of
the scope."
  (let ((overlay (make-overlay start end nil front-advance nil)))
    (overlay-put overlay prop t)
    (overlay-put overlay 'eca-chat--copy-kind kind)
    overlay))

(defun eca-chat--code-fence-close-regexp (fence)
  "Return regexp matching the closing FENCE line."
  (concat "^[ \t]*" (regexp-quote fence) "[ \t]*$"))

(defun eca-chat--refresh-code-copy-scopes (&optional from to)
  "Refresh copy scopes for fenced code blocks between FROM and TO."
  (let* ((start (or from (point-min)))
         (end (or to (point-max)))
         (limit (copy-marker end)))
    (remove-overlays start end 'eca-chat--code-copy-scope t)
    (save-excursion
      (goto-char start)
      (while (re-search-forward "^[ \t]*\\(``+\\|~~+\\).*$" limit t)
        (let* ((open-start (line-beginning-position))
               (fence (match-string-no-properties 1))
               (close-regexp (eca-chat--code-fence-close-regexp fence)))
          (when (re-search-forward close-regexp limit t)
            ;; Spanning exactly the fence lines, the scope gives the
            ;; code range, see `eca-chat--copy-scope-range'.
            (eca-chat--make-copy-scope
             open-start (line-end-position) 'code
             'eca-chat--code-copy-scope t)))))
    (set-marker limit nil)))

(defun eca-chat--refresh-response-copy-scope (&optional from to)
  "Refresh the copy scope for assistant response between FROM and TO."
  (let* ((start (or from eca-chat--last-response-copy-start))
         (end (or to (eca-chat--content-insertion-point))))
    (when (and start end (< start end)
               (not (string-empty-p
                     (string-trim
                      (buffer-substring-no-properties start end)))))
      (remove-overlays start end 'eca-chat--response-copy-scope t)
      (eca-chat--make-copy-scope
       start end 'response 'eca-chat--response-copy-scope))))

(defun eca-chat--copy-scope-range (overlay)
  "Return the copy range for OVERLAY as a cons cell.
A code block scope spans its fence lines, the range is the code
between them.  Deriving it from the overlay keeps it right as the
chat changes without a pair of markers per code block, which every
edit of the buffer would have to update."
  (if (eq (overlay-get overlay 'eca-chat--copy-kind) 'code)
      (save-excursion
        (cons (progn (goto-char (overlay-start overlay))
                     (line-beginning-position 2))
              (progn (goto-char (overlay-end overlay))
                     (line-beginning-position))))
    (cons (overlay-start overlay) (overlay-end overlay))))

(defun eca-chat--copy-scope-description (overlay)
  "Return a user-facing description for OVERLAY."
  (pcase (overlay-get overlay 'eca-chat--copy-kind)
    ('code "code block")
    ('response "response")
    (_ "text")))

(defun eca-chat--smallest-copy-scope (prop)
  "Return smallest copy scope at point marked by PROP."
  (car (sort (seq-filter (lambda (overlay) (overlay-get overlay prop))
                         (overlays-at (point)))
             (lambda (left right)
               (< (- (overlay-end left) (overlay-start left))
                  (- (overlay-end right) (overlay-start right)))))))

(defun eca-chat--copy-scope-at-point ()
  "Return the best copy scope at point, preferring code blocks."
  (or (eca-chat--smallest-copy-scope 'eca-chat--code-copy-scope)
      (eca-chat--smallest-copy-scope 'eca-chat--response-copy-scope)))

(defun eca-chat--latest-response-copy-scope ()
  "Return the latest assistant response copy scope."
  (let ((end (or (eca-chat--content-insertion-point) (point-max))))
    (car (sort (seq-filter
                (lambda (overlay)
                  (overlay-get overlay 'eca-chat--response-copy-scope))
                (overlays-in (point-min) end))
               (lambda (left right)
                 (> (overlay-start left) (overlay-start right)))))))

(defun eca-chat--copy-scope (overlay)
  "Copy text described by copy scope OVERLAY."
  (let ((range (eca-chat--copy-scope-range overlay)))
    (eca-chat--copy-region
     (car range) (cdr range)
     (eca-chat--copy-scope-description overlay))))

(defun eca-chat-copy-at-point (&optional latest)
  "Copy code block or assistant response at point.
With prefix argument LATEST, copy the latest assistant response."
  (interactive "P")
  (if-let* ((overlay (if latest
                         (eca-chat--latest-response-copy-scope)
                       (or (eca-chat--copy-scope-at-point)
                           (eca-chat--latest-response-copy-scope)))))
      (eca-chat--copy-scope overlay)
    (user-error "No response to copy")))

(defun eca-chat--refresh-copy-scopes ()
  "Refresh copy scopes for the latest assistant response."
  (let ((start eca-chat--last-response-copy-start)
        (end (eca-chat--content-insertion-point)))
    (when (and start end (< start end))
      (eca-chat--refresh-response-copy-scope start end)
      (eca-chat--refresh-code-copy-scopes
       start (eca-chat--content-insertion-point)))))

(defun eca-chat--add-text-content (text &optional overlay-key overlay-value)
  "Add TEXT to the chat current position.
Add a overlay before with OVERLAY-KEY = OVERLAY-VALUE if passed."
  (save-excursion
    (goto-char (eca-chat--content-insertion-point))
    (when overlay-key
      (let ((ov (make-overlay (point) (point) (current-buffer))))
        (overlay-put ov overlay-key overlay-value)
        (when (eq overlay-key 'eca-chat--user-message-id)
          (overlay-put ov 'eca-chat--timestamp (float-time)))))
    (eca-chat--insert text)
    (point)))

(defun eca-chat--stream-buffering-enabled-p ()
  "Return non-nil when assistant stream text must be buffered."
  (and (numberp eca-chat-stream-flush-interval)
       (>= eca-chat-stream-flush-interval 0)))

(defun eca-chat--stream-cancel ()
  "Cancel the pending assistant stream flush timer."
  (when (timerp eca-chat--stream-flush-timer)
    (cancel-timer eca-chat--stream-flush-timer))
  (setq-local eca-chat--stream-flush-timer nil))

(defconst eca-chat--stream-deferred-flush-delay 0.05
  "Seconds before retrying a stream flush that could not run.
See `eca-chat--stream-flush-callback'.")

(defun eca-chat--stream-flush-callback (buffer)
  "Flush pending assistant stream text in BUFFER when it is live.
When the timer runs where the text must not change, e.g. from a
`sit-for' called during redisplay (#335), keep the text pending and
retry after `eca-chat--stream-deferred-flush-delay' instead.
`eca--text-change-unsafe-p' tells these runs apart."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      ;; The timer running this is done: forget it, so that the next
      ;; chunk, or the retry below, arms a new one.
      (eca-chat--stream-cancel)
      (if (and eca-chat--stream-pending-chunks
               (eca--text-change-unsafe-p))
          (eca-chat--stream-schedule-flush
           eca-chat--stream-deferred-flush-delay)
        (eca-chat--stream-flush)))))

(defun eca-chat--stream-schedule-flush (&optional delay)
  "Schedule a timer to flush pending assistant stream text.
Flush after DELAY seconds, `eca-chat-stream-flush-interval' by default."
  (eca-chat--stream-cancel)
  (let ((buffer (current-buffer)))
    (setq-local eca-chat--stream-flush-timer
                (run-with-timer (or delay eca-chat-stream-flush-interval) nil
                                #'eca-chat--stream-flush-callback
                                buffer))))

(defun eca-chat--stream-buffered-text (text)
  "Buffer top-level assistant stream TEXT in the current chat.
The first pending chunk arms the flush timer and later ones leave it
alone, so a steady stream renders every
`eca-chat-stream-flush-interval' seconds instead of waiting for a
pause."
  (push text eca-chat--stream-pending-chunks)
  (unless eca-chat--stream-flush-timer
    (eca-chat--stream-schedule-flush)))

(defun eca-chat--stream-flush ()
  "Render pending assistant stream text in the current chat."
  (let ((chunks eca-chat--stream-pending-chunks))
    (eca-chat--stream-cancel)
    (setq-local eca-chat--stream-pending-chunks nil)
    (when chunks
      (let ((text (mapconcat #'identity (nreverse chunks) "")))
        (unless (string-empty-p text)
          (eca-chat--with-point-preserved t
            (save-excursion
              (eca-chat--add-text-content text)
              (eca-chat--schedule-fontify)
              (eca-chat--protect-non-prompt eca-chat--last-user-message-pos))))))))

(defun eca-chat--remote-relative-filename (filename roots)
  "Return remote FILENAME relative to the first of ROOTS holding it.
Return nil when no root holds it.  Names are compared as strings:
resolving their true names, like `f-ancestor-of?' does, would
block on remote round trips."
  (-some (lambda (root)
           (let ((dir (file-name-as-directory root)))
             (when (and (string-prefix-p dir filename)
                        (> (length filename) (length dir)))
               (substring filename (length dir)))))
         roots))

(defun eca-chat--workspace-relative-filename (filename roots)
  "Return FILENAME relative to the first of ROOTS holding it, or nil.
Local names are only checked against local roots: no remote root can
hold them, and resolving its true name, like `f-ancestor-of?' does,
would block on a remote round trip."
  (if (file-remote-p filename)
      (eca-chat--remote-relative-filename filename roots)
    (-some->> (-first (lambda (root)
                        (and (not (file-remote-p root))
                             (f-ancestor-of? root filename)))
                      roots)
      (f-relative filename))))

(defun eca-chat--relativize-filename-for-workspace-root (filename roots &optional hide-filename?)
  "Relativize the FILENAME if a workspace root is found for ROOTS.
Show parent upwards if HIDE-FILENAME? is non nil."
  (let ((relative-path (or (eca-chat--workspace-relative-filename filename roots)
                           filename)))
    (if hide-filename?
        (f-parent relative-path)
      relative-path)))

(defun eca-chat--tool-call-body (body)
  "Return the tool call BODY, tagged to skip markdown fontification.
BODY is returned as is when `eca-chat-tool-call-fontify-markdown' is
non-nil."
  (if eca-chat-tool-call-fontify-markdown
      body
    (propertize body 'eca-no-fontify t)))

(defun eca-chat--fontify-code (code mode)
  "Return CODE colored by major MODE with `font-lock-face' properties.
Return CODE as is when MODE is unavailable or fails."
  (if (fboundp mode)
      (condition-case nil
          (with-temp-buffer
            ;; Modes like `diff-mode' only match lines ending in a newline.
            (insert code "\n")
            (delay-mode-hooks (funcall mode))
            (font-lock-ensure)
            (let ((pos (point-min)))
              (while (< pos (point-max))
                (let ((next (next-single-property-change pos 'face nil (point-max)))
                      (face (get-text-property pos 'face)))
                  (when face
                    (put-text-property pos next 'font-lock-face face))
                  (setq pos next))))
            (remove-list-of-text-properties (point-min) (point-max)
                                            '(face fontified))
            (buffer-substring (point-min) (1- (point-max))))
        (error code))
    code))

(defun eca-chat--tool-call-code (code lang mode)
  "Return CODE as a markdown code block of LANG.
When `eca-chat-tool-call-fontify-markdown' is nil, return CODE colored
by major MODE instead."
  (if eca-chat-tool-call-fontify-markdown
      (concat "```" lang "\n" code "\n```")
    (eca-chat--fontify-code code mode)))

(defun eca-chat--tool-call-inline-code (code)
  "Return CODE as markdown inline code.
When `eca-chat-tool-call-fontify-markdown' is nil, return CODE with the
inline code face instead."
  (if eca-chat-tool-call-fontify-markdown
      (concat "`" code "`")
    (propertize code 'font-lock-face 'markdown-inline-code-face)))

(defun eca-chat--tool-call-status-symbol (state)
  "Return the symbol of a tool call in STATE, for its label.
STATE is `running', `pending' (approval), `success' or `error', which
the symbol keeps as `eca-chat--tool-call-state'.  A tool call that
started a background job tells it instead, see
`eca-chat--background-job-status'.
It tells the block the face of its bar, see
`eca-chat-expandable-block-arrows', and
`eca-chat--tool-call-label-with-status' puts it in labels."
  (pcase-let ((`(,symbol ,face ,bar-face)
               (pcase-exhaustive state
                 ('running (list eca-chat-mcp-tool-call-loading-symbol
                                 nil 'eca-chat-tool-call-running-face))
                 ('pending (list eca-chat-mcp-tool-call-pending-approval-symbol
                                 nil 'eca-chat-tool-call-pending-face))
                 ('success (list eca-chat-mcp-tool-call-success-symbol
                                 'eca-chat-tool-call-success-face
                                 'eca-chat-tool-call-success-face))
                 ('error (list eca-chat-mcp-tool-call-error-symbol
                               'eca-chat-tool-call-error-face
                               'eca-chat-tool-call-error-face)))))
    (if face
        (propertize symbol 'font-lock-face face 'eca-chat-expandable-bar-face bar-face
                    'eca-chat--tool-call-state state)
      (propertize symbol 'eca-chat-expandable-bar-face bar-face
                  'eca-chat--tool-call-state state))))

(defun eca-chat--tool-call-label-with-status (head status &rest tail)
  "Return the label of a tool call: HEAD, its STATUS, then TAIL strings.
With bars, omit the success, error and approval symbols unless
`eca-chat-show-tool-call-status-symbols' is non-nil.  When omitted,
transfer the bar color to HEAD unless it already has one, as for
subagents."
  (if (and (not eca-chat-expandable-block-arrows)
           (not eca-chat-show-tool-call-status-symbols)
           (stringp status)
           (memq (get-text-property 0 'eca-chat--tool-call-state status)
                 '(success error pending)))
      (apply #'concat
             (if (text-property-not-all 0 (length head)
                                        'eca-chat-expandable-bar-face nil head)
                 head
               (propertize head 'eca-chat-expandable-bar-face
                           (get-text-property 0 'eca-chat-expandable-bar-face status)))
             tail)
    (apply #'concat head " " status tail)))

(defun eca-chat--file-change-diff (path diff roots)
  "Return a diff block for relative PATH from ROOTS with DIFF.
PATH links to its file when it exists.  Remote files aren't
checked: this runs from the process filter, where a remote round
trip blocks Emacs and may hang it."
  (concat "\n"
          (if (and path (or (file-remote-p path) (f-exists? path)))
              (eca-buttonize-link
               eca-chat-mode-map
               (propertize (eca-chat--relativize-filename-for-workspace-root path roots)
                           'font-lock-face 'eca-chat-file-path-face)
               (lambda () (find-file-other-window path)))
            (or path "")) "\n"
          (eca-chat--tool-call-code (or diff "") "diff" 'diff-mode)))

(defun eca-chat--file-change-details-label (details roots)
  "Build the label from DETAILS for a file change block.
The face of the file name tells whether the file is inside the
workspace ROOTS."
  (let* ((path (plist-get details :path))
         (added (plist-get details :linesAdded))
         (removed (plist-get details :linesRemoved))
         (face (if (and path (eca-chat--workspace-relative-filename path roots))
                   'eca-chat-file-change-label-face
                 'eca-chat-file-change-label-outside-workspace-face)))
    (concat (propertize (if path (f-filename path) "") 'font-lock-face face)
            " "
            (propertize (concat "+" (number-to-string (or added 0))) 'font-lock-face 'success)
            " "
            (propertize (concat "-" (number-to-string (or removed 0))) 'font-lock-face 'error))))


(defun eca-chat--refresh-progress (chat-buffer)
  "Refresh the progress indicator in CHAT-BUFFER, if present."
  (when (buffer-live-p chat-buffer)
    (with-current-buffer chat-buffer
      (when-let* ((ov (eca-chat--prompt-progress-field-ov)))
        ;; Editing the buffer on every tick would clear the prompt's undo history.
        (overlay-put ov 'before-string
                     (unless (string-empty-p eca-chat--progress-text)
                       (concat (propertize (concat "\n" eca-chat--progress-text)
                                           'face 'eca-chat-system-messages-face)
                               ;; Keep the time still as the spinner moves (#268).
                               (format "%-3s" eca-chat--spinner-string)
                               (when eca-chat--progress-start-time
                                 (eca-chat--elapsed-time-string eca-chat--progress-start-time)))))))))

(defun eca-chat--go-to-overlay (ov-key range-min range-max first?)
  "Navigate to overlay matching OV-KEY in RANGE-MIN..RANGE-MAX.
When FIRST? is non-nil pick the first match, otherwise the last.
Operates on the current buffer directly — callers pass range
values from their own buffer, so switching to
`eca-chat--get-last-buffer' would apply them to the wrong
buffer when multiple sessions exist."
  (let ((get-fn (if first? #'-first #'-last)))
    (when-let* ((ov (funcall get-fn (-lambda (ov) (overlay-get ov ov-key))
                             (overlays-in range-min range-max))))
      (goto-char (overlay-start ov)))))

(defun eca-chat--parse-unified-diff (diff-text)
  "Compatibility wrapper that delegates to `eca-diff-parse-unified-diff'.

DIFF-TEXT is the unified diff string to parse and resteps the parsed
plist produced by `eca-diff-parse-unified-diff'."
  (eca-diff-parse-unified-diff diff-text))

(defun eca-chat--show-diff-ediff (path diff)
  "Compatibility wrapper delegating to `eca-diff-show-ediff'.

PATH is the file path being shown and DIFF is the unified diff text.
This wrapper passes the current chat-buffer as CHAT-BUF so `eca-diff' can
restore the chat display after Ediff quits."
  (eca-diff-show-ediff path diff (current-buffer) (lambda (b) (ignore-errors (eca-chat--display-buffer b)))))


(defun eca-chat--show-diff-smerge (path diff)
  "Compatibility wrapper delegating to `eca-diff-show-smerge'.

PATH is the file path being shown and DIFF is the unified diff text.
This wrapper passes the current chat-buffer as CHAT-BUF so `eca-diff' can
restore the chat display after smerge quits."
  (eca-diff-show-smerge path diff (current-buffer) (lambda (b) (ignore-errors (eca-chat--display-buffer b)))))


(defun eca-chat--show-diff (path diff)
  "Dispatch DIFF view based on `eca-chat-diff-tool` for PATH."
  (pcase eca-chat-diff-tool
    ('ediff (eca-chat--show-diff-ediff path diff))
    ('smerge (eca-chat--show-diff-smerge path diff))))

(defun eca-chat--insert-prompt (text)
  "Insert TEXT to latest chat prompt point unless point is already in prompt.
A space goes before TEXT on an empty line or when TEXT would be
glued to the word before it.  Return the position after TEXT."
  (save-excursion
    (unless (eca-chat--point-at-prompt-field-p)
      (goto-char (eca-chat--prompt-field-start-point))
      (goto-char (line-end-position)))
    (when (or (= (line-beginning-position) (line-end-position))
              (not (memq (char-before) '(nil ?\s ?\t ?\n))))
      (eca-chat--insert " "))
    (eca-chat--insert text)
    (point)))

(defun eca-chat--refresh-theme-faces (&rest _)
  "Recompute chat faces derived from the current theme colors."
  ;; Themes may change the mode-line font or box, hence its layout.
  (cl-incf eca-chat--theme-generation)
  (eca-chat--update-expandable-block-faces)
  (eca-table-update-faces)
  (eca-chat--refresh-welcome-logos))

(defun eca-chat--register-theme-refresh ()
  "Keep theme-derived faces in sync after a theme switch.
Global and idempotent.  Registered globally because a theme switch
runs from whatever buffer is current, not the chat buffer (#301).
Emacs < 29 has no `enable-theme-functions', so advise
`enable-theme' / `disable-theme' there instead."
  (if (>= emacs-major-version 29)
      (progn
        (add-hook 'enable-theme-functions #'eca-chat--refresh-theme-faces)
        (add-hook 'disable-theme-functions #'eca-chat--refresh-theme-faces))
    (advice-add 'enable-theme :after #'eca-chat--refresh-theme-faces)
    (advice-add 'disable-theme :after #'eca-chat--refresh-theme-faces)))

(defconst eca-chat--welcome-logo-strokes
  '(((515 . 149) (665 . 236) (515 . 322) (365 . 236) (515 . 149))
    ((365 . 236) (365 . 380) (255 . 444) (255 . 527))
    ((665 . 236) (665 . 380) (775 . 444) (775 . 527))
    ((255 . 527) (390 . 605) (390 . 766) (255 . 844) (120 . 766)
     (120 . 605) (255 . 527))
    ((120 . 605) (255 . 683) (390 . 605))
    ((255 . 683) (255 . 844))
    ((775 . 527) (910 . 605) (910 . 766) (775 . 844) (640 . 766)
     (640 . 605) (775 . 527))
    ((640 . 605) (775 . 683) (910 . 605))
    ((775 . 683) (775 . 844))
    ((390 . 774) (515 . 848) (640 . 774)))
  "Strokes of the cubes of ECA's logo, polylines of (X . Y) points.
Measured on the 1024x1024 logo image of the eca repository, as the
middle of its white strokes, 34 wide.")

(defconst eca-chat--welcome-logo-prompt
  '((440 . 415) (588 . 474) (588 . 502) (440 . 566) (440 . 534)
    (547 . 488) (440 . 445))
  "Outline of the prompt of ECA's logo, in the coordinates of its cubes.")

(defconst eca-chat--welcome-logo-lines 8
  "Height of the image of ECA's logo, in lines.")

(defconst eca-chat--welcome-logo-rows
  '("⠀⠀⠀⠀⠀⢀⣠⣴⠟⠻⣦⣄⡀⠀⠀⠀⠀⠀"
    "⠀⠀⠀⠀⠀⣿⠿⣦⣄⣠⣴⠿⣿⠀⠀⠀⠀⠀"
    "⠀⠀⠀⠀⣀⣿⠀⠀⠉⠉⠀⠀⣿⣀⠀⠀⠀⠀"
    "⠀⠀⠀⣿⠋⠀⠀⠛⠶⣦⡄⠀⠀⠙⣿⠀⠀⠀"
    "⣀⣤⠾⠻⢶⣄⡀⠶⠛⠋⠁⢀⣠⡶⠟⠷⣤⣀"
    "⣿⠷⣦⣠⣴⠿⣿⠀⠀⠀⠀⣿⠿⣦⣄⣴⠾⣿"
    "⣿⡀⠈⣿⠀⣀⣿⠀⠀⠀⠀⣿⣀⠀⣿⠁⢀⣿"
    "⠈⠛⠷⡿⠞⠋⠙⠳⣦⣴⠞⠋⠙⠳⢿⠾⠛⠁")
  "ECA's logo traced in braille, for displays without SVG images.
Terminals draw its 36x32 dots evenly, as on eca-cli's welcome
screen.  Empty cells are blank braille patterns rather than spaces,
so that a fallback font drawing the braille draws all cells alike.")

(defun eca-chat--welcome-logo-prompt-p (row col)
  "Return non-nil when the logo cell at ROW and COL draws the prompt."
  (and (<= 3 row 4) (<= 7 col 10)))

(defun eca-chat--welcome-logo-line (row)
  "Return line ROW of `eca-chat--welcome-logo-rows' with its faces.
The cubes are in `eca-chat-welcome-logo-face' and the prompt in
`eca-chat-welcome-logo-prompt-face'."
  (let ((line (copy-sequence (nth row eca-chat--welcome-logo-rows))))
    (dotimes (col (length line))
      (unless (eq (aref line col) ?\u2800)
        (put-text-property col (1+ col) 'face
                           (if (eca-chat--welcome-logo-prompt-p row col)
                               'eca-chat-welcome-logo-prompt-face
                             'eca-chat-welcome-logo-face)
                           line)))
    line))

(defun eca-chat--welcome-logo-width (height)
  "Return the width in pixels of ECA's logo drawn HEIGHT pixels tall."
  (round (* height (/ 838.0 760))))

(defun eca-chat--welcome-logo-svg (height)
  "Return ECA's logo as an SVG image HEIGHT pixels tall.
The cubes take the color of `eca-chat-welcome-logo-face' and the
prompt that of `eca-chat-welcome-logo-prompt-face'."
  (let ((svg (svg-create (eca-chat--welcome-logo-width height) height
                         :viewBox "96 120 838 760"))
        (cubes (face-foreground 'eca-chat-welcome-logo-face nil 'default)))
    (dolist (points eca-chat--welcome-logo-strokes)
      (svg-polyline svg points :fill "none" :stroke cubes :stroke-width 34
                    :stroke-linejoin "round" :stroke-linecap "round"))
    (svg-polygon svg eca-chat--welcome-logo-prompt
                 :fill (face-foreground 'eca-chat-welcome-logo-prompt-face
                                        nil 'default))
    (svg-image svg :scale 1 :ascent 'center)))

(defun eca-chat--welcome-logo-strings ()
  "Return the strings drawing ECA's logo, one per line.
On graphic displays showing SVG, the logo is an image cut in slices
one line tall, so that the chat scrolls it line by line, unless
lines are spaced, which would split the slices apart.  Elsewhere,
the logo is drawn in braille, see `eca-chat--welcome-logo-rows'."
  (if (not (and (display-graphic-p) (image-type-available-p 'svg)))
      (mapcar #'eca-chat--welcome-logo-line
              (number-sequence 0 (1- (length eca-chat--welcome-logo-rows))))
    (let* ((line (default-font-height))
           (height (* eca-chat--welcome-logo-lines line))
           (width (eca-chat--welcome-logo-width height))
           (image (eca-chat--welcome-logo-svg height))
           (spacing (or line-spacing (frame-parameter nil 'line-spacing))))
      (if (and spacing (not (and (numberp spacing) (zerop spacing))))
          (list (propertize " " 'display image))
        (mapcar (lambda (row)
                  (propertize " " 'display
                              `((slice 0 ,(* row line) ,width ,line) ,image)))
                (number-sequence 0 (1- eca-chat--welcome-logo-lines)))))))

(defun eca-chat--welcome-logo-overlays ()
  "Return the overlays showing ECA's logo in the chat, in order."
  (sort (seq-filter (lambda (ov) (overlay-get ov 'eca-chat-welcome-logo))
                    (overlays-in (point-min) (point-max)))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun eca-chat--insert-welcome-logo ()
  "Insert ECA's logo above the welcome message, then a blank line.
Does nothing when `eca-chat-welcome-logo' is nil.  Each line of the
logo is an overlay string on an empty line of its own, which keeps
it out of markdown, and whose newline takes the height of the logo
alone (`line-height' t), so that image slices join."
  (when eca-chat-welcome-logo
    (dolist (string (eca-chat--welcome-logo-strings))
      (let ((ov (make-overlay (point) (point))))
        (overlay-put ov 'eca-chat-welcome-logo t)
        (overlay-put ov 'before-string string))
      (eca-chat--insert (propertize "\n" 'line-height t)))
    (eca-chat--insert "\n")))

(defun eca-chat--refresh-welcome-logos ()
  "Redraw ECA's logo of chats in the colors of the current theme.
The logo image takes the colors of its faces when drawn."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when-let* (((derived-mode-p 'eca-chat-mode))
                  (ovs (eca-chat--welcome-logo-overlays))
                  (strings (eca-chat--welcome-logo-strings))
                  ((= (length ovs) (length strings))))
        (cl-mapc (lambda (ov string) (overlay-put ov 'before-string string))
                 ovs strings)))))

(defmacro eca-chat-define-derived-mode (child name &optional docstring &rest body)
  "Wrapper for `define-derived-mode' with support for custom parent mode.
CHILD, NAME, DOCSTRING and BODY are passed down."
  (declare (indent defun))
  `(define-derived-mode ,child ,eca-chat-parent-mode ,name ,docstring ,@body))

;; Public

(eca-chat-define-derived-mode eca-chat-mode "eca-chat"
  "Major mode for ECA chat sessions.
\\{eca-chat-mode-map}"
  :group 'eca
  ;; Use word-wrap instead of visual-line-mode to preserve table formatting.
  ;; visual-line-mode wraps all lines including tables, breaking their layout.
  (setq-local word-wrap t)
  (setq-local truncate-lines nil)
  ;; Top-level blocks show their chevron in the left margin, like
  ;; `outline-minor-mode' shows its buttons in margins.  The fringe
  ;; goes between the margin and the text, also where it goes outside
  ;; otherwise, as wide as the gap keeping the chevrons apart from the
  ;; bars.
  (when (and eca-chat-expandable-block-chevrons
             (not eca-chat-expandable-block-arrows))
    (setq-local left-margin-width eca-chat--expandable-chevron-margin-width)
    (setq-local fringes-outside-margins nil)
    (setq-local left-fringe-width
                (eca-chat--expandable-chevron-fringe-width (frame-char-width))))
  ;; Scroll just enough to keep point visible instead of recentering,
  ;; otherwise the window jumps up and down while streamed chunks push
  ;; the prompt around (#268).  Users customizing `scroll-conservatively'
  ;; globally never see this, but the Emacs default (0) recenters.
  (setq-local scroll-conservatively 101)
  (setq-local scroll-margin 0)
  ;; The spinner is padded with trailing spaces to keep a fixed width.
  (setq-local show-trailing-whitespace nil)
  (hl-line-mode -1)
  (setq-local eca-chat--history '())
  (setq-local eca-chat--history-index -1)

  ;; Mutable defaults would otherwise be shared until locally assigned.
  (setq-local eca-chat-expandable--id->ov
              (make-hash-table :test 'equal))
  (setq-local eca-chat--tool-call-prepare-counters
              (make-hash-table :test 'equal))
  (setq-local eca-chat--tool-call-prepare-content-cache
              (make-hash-table :test 'equal))
  (setq-local eca-chat--tool-call-elapsed-times
              (make-hash-table :test 'equal))
  (setq-local eca-chat--subagent-chat-id->tool-call-id
              (make-hash-table :test 'equal))
  (setq-local eca-chat--subagent-usage
              (make-hash-table :test 'equal))

  ;; Show diff blocks in markdown-mode with colors.
  (setq-local markdown-fontify-code-blocks-natively t)
  ;; Enable gfm-view-mode-like rendering without read-only.
  (setq-local markdown-hide-markup t)
  (eca-chat--apply-markdown-markup-visibility)

  ;; markdown-mode declares keymap, help-echo, and mouse-face as
  ;; font-lock-extra-managed-props, which causes font-lock-ensure to
  ;; strip these properties from the entire buffer on every
  ;; refontification cycle.  ECA uses these properties on interactive
  ;; elements (approval buttons, expandable block labels, etc.) that
  ;; must survive font-lock.  Remove them so font-lock leaves our
  ;; interactive text properties intact.
  (setq-local font-lock-extra-managed-props
              (seq-difference font-lock-extra-managed-props
                              '(keymap help-echo mouse-face)))

  ;; Keep chat fontification overrides together.  Skip font-lock on
  ;; ranges tagged with `eca-no-fontify', which stops gfm/markdown
  ;; matchers from re-fontifying streaming tool-call argument bodies on
  ;; every chunk (see #234).  When configured, also skip prompt-area
  ;; Markdown block scans during typing.
  (eca-chat--install-fontification-overrides)

  (make-local-variable 'completion-at-point-functions)
  (setq-local completion-at-point-functions (list #'eca-chat-completion-at-point))

  ;; The server filters candidates by substring over full paths; make
  ;; sure client-side completion styles keep those candidates visible
  ;; regardless of the user's global completion configuration.
  (setq-local completion-category-defaults
              (cons '(eca-capf (styles basic substring))
                    completion-category-defaults))
  (setq-local completion-ignore-case t)

  ;; Turn raw @path/#path tokens into proper items after a space.
  (add-hook 'post-self-insert-hook #'eca-chat--post-self-insert nil t)

  (eca-chat--setup-item-stickiness)
  (add-hook 'after-change-functions
            #'eca-chat--auto-show-image-thumbnails-after-change nil t)

  (make-local-variable 'company-box-icons-functions)
  (when (featurep 'company-box)
    (add-to-list 'company-box-icons-functions #'eca-chat--completion-item-company-box-icon))

  (let ((session (or eca--chat-init-session (eca-session))))
    (when session
      (setq-local eca--session-id-cache (eca--session-id session)))
    (unless (listp header-line-format)
      (setq-local header-line-format (list header-line-format)))
    (add-to-list 'header-line-format `(t (:eval (eca-chat--header-line-string (eca-session)))))

    (when (eq 0 (length (string-trim (buffer-string))))
      (save-excursion
        (goto-char (point-min))
        (eca-chat--insert "\n")
        (unless eca--chat-init-skip-welcome
          (eca-chat--insert-welcome-logo)
          (eca-chat--insert (propertize (eca--session-chat-welcome-message session)
                                        'font-lock-face 'eca-chat-welcome-face))
          (eca-chat--insert "\n")
          (eca-chat--insert (eca-buttonize
                             eca-chat-mode-map
                             (propertize "Resume a previous session"
                                         'font-lock-face 'eca-chat-resume-link-face)
                             #'eca-chat-resume))
          (setq-local eca-chat--welcome-shown t))
        (eca-chat--insert-prompt-string)))

    ;; TODO is there a better way to do that?
    (advice-add 'delete-char :around #'eca-chat--key-pressed-deletion)
    (advice-add 'delete-backward-char :around #'eca-chat--key-pressed-deletion)
    (advice-add 'backward-delete-char :around #'eca-chat--key-pressed-deletion)
    (advice-add 'backward-delete-char-untabify :around #'eca-chat--key-pressed-deletion)
    (advice-add 'backward-kill-word :around #'eca-chat--key-pressed-deletion)
    (dolist (cmd eca-chat--kill-guarded-commands)
      (advice-add cmd :around #'eca-chat--key-pressed-kill))
    (when (featurep 'evil)
      (advice-add 'evil-delete-backward-word :around #'eca-chat--key-pressed-deletion)
      (advice-add 'evil-delete-back-to-indentation :around #'eca-chat--key-pressed-deletion)
      (advice-add 'evil-delete-whole-line :around #'eca-chat--key-pressed-deletion)
      (advice-add 'evil-delete-char :around #'eca-chat--key-pressed-deletion)
      (advice-add 'evil-delete :around #'eca-chat--key-pressed-deletion)
      (advice-add 'evil-delete-backward-char :around #'eca-chat--key-pressed-deletion))

    (add-hook 'eldoc-documentation-functions #'eca-chat-eldoc-function nil t)
    (eldoc-mode 1)

    (add-hook 'kill-buffer-hook #'eca-chat--on-buffer-killed nil t)

    ;; Paste image from clipboard support
    (when (fboundp 'yank-media-handler)
      ;; reset current handlers inherit from markdown
      (setq-local yank-media--registered-handlers nil)
      (yank-media-handler "image/png" #'eca-chat--yank-image-handler)
      (yank-media-handler "image/jpeg" #'eca-chat--yank-image-handler)
      (yank-media-handler "image/jpg" #'eca-chat--yank-image-handler)
      (yank-media-handler "image/gif" #'eca-chat--yank-image-handler)
      (yank-media-handler "image/webp" #'eca-chat--yank-image-handler)
      (advice-add 'yank :around #'eca-chat--yank-considering-image)
      (when (featurep 'evil)
        (advice-add 'evil-paste-after :around #'eca-chat--yank-considering-image)
        (advice-add 'evil-paste-before :around #'eca-chat--yank-considering-image)))

    (let ((chat-buffer (current-buffer)))
      (run-with-timer
       0.05
       nil
       (lambda ()
         (eca-chat--with-current-buffer chat-buffer
           (display-line-numbers-mode -1)
           (when (fboundp 'vi-tilde-fringe-mode) (vi-tilde-fringe-mode -1))
           (when (fboundp 'company-mode)
             (setq-local company-backends '(company-capf)
                         company-minimum-prefix-length 0))
           (when (fboundp 'corfu-mode)
             (setq-local corfu-auto-prefix 0))
           (setq-local eca-chat--server-version
                       (eca-process--get-current-server-version))
           (when eca-chat-override-mode-line
             (setq-local mode-line-format
                         (if (functionp eca-chat-mode-line-format)
                             (funcall eca-chat-mode-line-format session)
                           `(t (:eval (eca-chat--mode-line-string ,session))))))

           ;; Tab-line: show a tab for each open chat
           (when eca-chat-tab-line
             (require 'tab-line)
             (setq-local tab-line-tabs-function #'eca-chat--tab-line-tabs)
             (setq-local tab-line-new-button-show t)
             (setq-local tab-line-close-button-show eca-chat-tab-line-close-button-show)
             (setq-local tab-line-new-tab-function #'eca-chat-new)
             (setq-local tab-line-separator "")
             (setq-local tab-line-tab-face-functions '(eca-chat--tab-line-face))
             (face-remap-add-relative 'tab-line :height 0.9)
             ;; Use text × instead of XPM image so it inherits the tab background
             (setq-local tab-line-close-button
                         (propertize " × "
                                     'keymap eca-chat--tab-close-map
                                     'mouse-face 'tab-line-close-highlight
                                     'help-echo "Click to close tab"))
             (tab-line-mode 1))

           ;; Keep session last-chat-buffer in sync with the displayed chat
           (add-hook 'post-command-hook #'eca-chat--sync-last-buffer nil t)

           (force-mode-line-update)
           (run-hooks 'eca-chat-mode-hook))))))

  (face-remap-add-relative 'markdown-line-break-face
                           '(:underline nil))

  ;; Ensure markdown links look clickable regardless of theme.
  (face-remap-add-relative 'markdown-link-face
                           '(:underline t))
  (face-remap-add-relative 'markdown-plain-url-face
                           '(:underline t))

  ;; Ensure tables use a monospace font for proper alignment.
  (face-remap-add-relative 'markdown-table-face
                           '(:inherit fixed-pitch))

  ;; Lists keep their markers quiet, whatever the theme colors them.
  (face-remap-add-relative 'markdown-list-face 'eca-chat-list-marker-face)
  (when eca-chat-list-bullets
    (setq-local markdown-list-item-bullets eca-chat-list-bullets))

  ;; Compute expandable-block background faces from current theme and
  ;; keep them in sync when the user switches themes (#301).
  (eca-chat--refresh-theme-faces)
  (eca-chat--register-theme-refresh)

  ;; Re-evaluate table action bars when window is resized.
  (add-hook 'window-size-change-functions
            #'eca-chat--on-window-size-change)

  ;; Cover display-buffer and restored frames without requiring focus.
  (add-hook 'pre-redisplay-functions
            #'eca-chat--clear-unread-when-visible nil t)

  (goto-char (point-max)))

(defun eca-chat--task-find-by-id (id)
  "Find a task by ID in the current task state.
Returns the task plist or nil."
  (when-let* ((tasks (append (plist-get eca-chat--task-state :tasks) nil)))
    (-first (lambda (task) (equal id (plist-get task :id))) tasks)))



(defun eca-chat-title ()
  "Return the chat title."
  (cond
   (eca-chat--custom-title
    (propertize eca-chat--custom-title 'font-lock-face 'eca-chat-title-face))
   (eca-chat--title
    (propertize eca-chat--title 'font-lock-face 'eca-chat-title-face))
   (t "Empty chat")))

(defun eca-chat--handle-mcp-server-updated (session _server)
  "Handle mcp SERVER updated for SESSION."
  ;; TODO do for all chats
  (eca-chat--with-current-buffer (eca-chat--get-last-buffer session)
    (force-mode-line-update)))

(defun eca-chat--handle-init-progress (session)
  "Handle init progress update for SESSION.
Starts reopening the chats of a restart once the models are synced,
see `eca-chat-restore-chats'."
  (eca-chat--restore-maybe-start session)
  (when-let* ((buffer (eca-chat--get-last-buffer session)))
    (eca-chat--with-current-buffer buffer
      (force-mode-line-update))))

(defun eca-chat--set-agent (session new-agent &optional buffer)
  "Set new agent to NEW-AGENT notifying server for SESSION.
When BUFFER is provided, set the agent in that buffer instead of
the last chat buffer of SESSION."
  (let* ((target (or buffer (eca-chat--get-last-buffer session)))
         (chat-id (when (buffer-live-p target)
                    (buffer-local-value 'eca-chat--id target))))
    (eca-chat--with-current-buffer target
      (setq-local eca-chat--selected-agent new-agent))
    (setf (eca--session-chat-default-agent session) new-agent)
    (eca-api-notify session
                    :method "chat/selectedAgentChanged"
                    :params (append (list :agent new-agent)
                                    (when chat-id (list :chatId chat-id))))
    (eca-chat--notify-status-changed session)))

(defun eca-chat--set-trust (session value &optional buffer)
  "Set trust mode to VALUE for SESSION.
When BUFFER is provided, set in that buffer instead of
the last chat buffer of SESSION."
  (eca-chat--with-current-buffer (or buffer (eca-chat--get-last-buffer session))
    (setq-local eca-chat--selected-trust value)
    (force-mode-line-update))
  (setf (eca--session-chat-default-trust session) value))

(defun eca-chat--tool-call-auto-expandable-p (id)
  "Return non-nil when the tool call block ID may be auto expanded.
See `eca-chat-tool-call-auto-expansion-max-length'."
  (or (null eca-chat-tool-call-auto-expansion-max-length)
      (<= (or (eca-chat--expandable-content-length id) 0)
          eca-chat-tool-call-auto-expansion-max-length)))

(defun eca-chat--extra-argument-rows (args handled)
  "Return a content table row for the keys of ARGS not in HANDLED.
Specialized tool calls list the keys they already show, so that new
arguments are visible without a client update."
  (when (consp args)
    (let ((extra (cl-loop for (key value) on args by #'cddr
                          unless (memq key handled) append (list key value))))
      (when extra `(("Additional arguments" . ,extra))))))

(defun eca-chat--tool-call-file-change-details
    (content label approval-text time status _tool-call-next-line-spacing roots &optional parent-id)
  "Update tool call UI showing file change details.
CONTENT is the tool call content, LABEL is the label.
Can include optional APPROVAL-TEXT and TIME.
Append STATUS, ROOTS and optional PARENT-ID."
  (-let* (((&plist :name name :arguments args :details details :id id) content)
          (path (eca--path-remote-to-local (plist-get details :path)))
          (diff (plist-get details :diff))
          ;; Both native and MCP edits can supply a diff instead of raw text.
          (handled (append '(:all_occurrences)
                           (when path '(:path :file_path))
                           (when diff '(:content :original_content :new_content
                                        :old_string :new_string :match_form :new_form))))
          (view-diff-btn
           (when (and path diff)
             (eca-buttonize
              eca-chat-mode-map
              (propertize "diff" 'font-lock-face 'eca-chat-diff-view-face)
              (lambda ()
                (eca-chat--show-diff path diff))))))
    (eca-chat--update-expandable-content
     id
     (eca-chat--tool-call-label-with-status
      (concat (propertize label 'font-lock-face 'eca-chat-mcp-tool-call-label-face)
              " " (eca-chat--file-change-details-label
                   (plist-put (copy-sequence details) :path path) roots))
      status time
      (when view-diff-btn
        (concat " " view-diff-btn))
      approval-text)
     (eca-chat--tool-call-body
      (concat "Tool: " (eca-chat--tool-call-inline-code name)
              (eca-chat--content-table
               `(,@(when (plist-get args :all_occurrences)
                     '(("All occurrences" . "yes")))
                 ,@(eca-chat--extra-argument-rows args handled)))
              "\n" (eca-chat--file-change-diff path diff roots)))
     nil
     parent-id)))

(defun eca-chat--shell-command-state-face (cmd &optional approved?)
  "Return the face conveying the approval state of CMD, a breakdown entry.
When APPROVED? is non-nil the tool call is already approved (trusted,
auto-allowed or manually approved), so approvable commands render as
approved instead of pending."
  (-let* (((&plist :approvalKey approval-key :remembered remembered) cmd))
    (cond ((not approval-key) 'eca-chat-shell-command-face)
          ((or remembered approved?) 'eca-chat-shell-command-remembered-face)
          (t 'eca-chat-shell-command-not-remembered-face))))

(defun eca-chat--shell-command-breakdown-line (cmd prefix annotate-always-asks? &optional approved?)
  "Build a single breakdown line for CMD, a shellCommand details entry.
PREFIX is the line prefix string (`$ ' for the first command,
`↳ ' for the chained ones).
When ANNOTATE-ALWAYS-ASKS? is non-nil, commands that can never be
auto-approved get an annotation; only meaningful while the tool call is
pending approval (not on trusted/auto-allowed/finished calls).
APPROVED? is non-nil when the tool call is already approved."
  (-let* (((&plist :command command :args args :approvalKey approval-key) cmd))
    (concat (propertize prefix 'font-lock-face 'eca-chat-shell-command-breakdown-prefix-face)
            (propertize command 'font-lock-face (eca-chat--shell-command-state-face cmd approved?))
            (when (and args (> (length args) 0))
              (concat " " (string-join (append args nil) " ")))
            (when (and annotate-always-asks? (not approval-key))
              (propertize "  (always asks)" 'font-lock-face 'eca-chat-shell-command-always-asks-face)))))

(defun eca-chat--tool-call-shell-command-details (content label approval-text time status &optional parent-id output-text approved?)
  "Update tool call UI showing the shell command breakdown details.
CONTENT is the tool call content, LABEL is the label.
The raw command is always shown verbatim; the derived per-command
breakdown lines are added only when they help: chained commands or
always-asks annotations while pending approval.
Can include optional APPROVAL-TEXT and TIME.
Append STATUS and optional PARENT-ID and OUTPUT-TEXT.
APPROVED? is non-nil when the tool call is already approved (trusted,
auto-allowed or manually approved), coloring commands accordingly."
  (-let* (((&plist :arguments args :details details :id id) content)
          (commands (plist-get details :commands))
          (raw-command (or (plist-get args :command) ""))
          (work-dir (plist-get args :working_directory))
          (background (plist-get args :background))
          (handled (append '(:command :working_directory :background)
                           (when (and (equal (plist-get content :name) "git")
                                      (plist-get content :summary))
                             '(:operation :summary))))
          (annotate? (and approval-text t))
          (show-breakdown? (or (> (length commands) 1)
                               (and annotate?
                                    (seq-some (lambda (cmd) (not (plist-get cmd :approvalKey)))
                                              commands))))
          (raw-face (if (= 1 (length commands))
                        ;; Single command: the raw line is the command itself,
                        ;; so it carries the approval-state color directly.
                        (eca-chat--shell-command-state-face (elt commands 0) approved?)
                      'eca-chat--tool-call-argument-value-face))
          (body (concat (propertize "$ " 'font-lock-face 'eca-chat-shell-command-breakdown-prefix-face)
                        (propertize raw-command
                                    'font-lock-face raw-face
                                    'eca-no-fontify t)
                        (when show-breakdown?
                          (concat "\n\n"
                                  (mapconcat #'identity
                                             (seq-map-indexed
                                              (lambda (cmd idx)
                                                (eca-chat--shell-command-breakdown-line
                                                 cmd (if (zerop idx) "$ " "↳ ") annotate? approved?))
                                              commands)
                                             "\n")))
                        (when (and work-dir (not (string-empty-p work-dir)))
                          (concat "\n" (propertize (concat "in " work-dir)
                                                   'font-lock-face 'eca-chat--tool-call-table-key-face)))
                        (when background
                          (concat "\n" (propertize (format "background: %s" background)
                                                   'font-lock-face 'eca-chat--tool-call-table-key-face)))
                        (eca-chat--content-table (eca-chat--extra-argument-rows args handled))
                        (when (and output-text (not (string-empty-p output-text)))
                          (concat "\n" (eca-chat--content-table `(("Output" . ,output-text))))))))
    (eca-chat--update-expandable-content
     id
     (eca-chat--tool-call-label-with-status
      (propertize label 'font-lock-face 'eca-chat-mcp-tool-call-label-face)
      status time approval-text)
     (eca-chat--tool-call-body body)
     nil
     parent-id)))

(defun eca-chat--tool-call-json-outputs-details (content time status &optional parent-id)
  "Update tool call UI for json output given CONTENT, TIME, STATUS and PARENT-ID."
  (-let* (((&plist :name name :arguments arguments :server server :details details :id
             id :summary summary) content)
          (jsons (plist-get details :jsons))
          (label (or summary (format "Called tool: %s__%s" server name))))
    (eca-chat--update-expandable-content
     id
     (eca-chat--tool-call-label-with-status
      (propertize label 'font-lock-face 'eca-chat-mcp-tool-call-label-face)
      status time)
     (eca-chat--tool-call-body
      (eca-chat--content-table
       `(("Tool"   . ,name)
         ("Server" . ,server)
         ("Arguments" . ,arguments)
         ("Json output" . ,(concat "\n"
                                   (eca-chat--tool-call-code
                                    (string-join jsons "\n")
                                    "javascript" 'js-mode))))))
     nil
     parent-id)))

(defun eca-chat--subagent-label (label status)
  "Return the subagent LABEL, the start of a subagent tool call label.
Its bar shows in `eca-chat-subagent-tool-call-bar-face' rather than
in the color of its STATUS, unless that tells it failed."
  (propertize label
              'font-lock-face 'eca-chat-subagent-tool-call-label-face
              'eca-chat-expandable-bar-face
              (if (and (stringp status)
                       (> (length status) 0)
                       (eq (get-text-property 0 'eca-chat-expandable-bar-face status)
                           'eca-chat-tool-call-error-face))
                  'eca-chat-tool-call-error-face
                'eca-chat-subagent-tool-call-bar-face)))

(defun eca-chat--tool-call-subagent-details (id args label approval-text time status parent-id details &optional output-text)
  "Update tool call UI for a subagent tool call.
ID and ARGS are from the tool call content.
LABEL is the expandable block label.
DETAILS is the details of the tool call.
Can include optional APPROVAL-TEXT and TIME.
Append STATUS symbol.  Optional PARENT-ID for nested rendering."
  (-let* ((agent-name (plist-get args :agent))
          (task (plist-get args :task))
          (model (or (plist-get details :model) (plist-get args :model)))
          (variant (or (plist-get details :variant) (plist-get args :variant)))
          (step (plist-get details :step))
          (max-steps (plist-get details :maxSteps))
          (chat-id (plist-get details :subagentChatId))
          ;; The server prefixes the report with a handle for the parent model.
          (output-text (if (and output-text chat-id)
                           (string-remove-prefix (concat "Subagent chat_id: " chat-id "\n\n")
                                                 output-text)
                         output-text))
          (usage-str (eca-chat--subagent-usage-str id))
          (steps-info (eca-chat--subagent-steps-info step max-steps usage-str))
          (existing-ov (eca-chat--get-expandable-content id))
          ;; Preserve pending-approval status when a step update arrives with
          ;; loading status — an inner tool call may be waiting for approval.
          (status (if (and existing-ov
                           (string= status eca-chat-mcp-tool-call-loading-symbol)
                           (string= (overlay-get existing-ov 'eca-chat--tool-call-status)
                                    eca-chat-mcp-tool-call-pending-approval-symbol))
                      (eca-chat--tool-call-status-symbol 'pending)
                    status))
          (has-children? (and existing-ov
                              (eca-chat--segments-children
                               (overlay-get existing-ov 'eca-chat--expandable-content-segments))))
          ;; Only the input chat_id distinguishes a continuation from a new chat.
          (label (if (string-blank-p (or (plist-get args :chat_id) ""))
                     label
                   (let ((marker (if (or has-children? (> (or step 0) 1)
                                         (eq (get-text-property 0 'eca-chat--tool-call-state status)
                                             'success))
                                     " (resumed)" " (resume)")))
                     (if (and agent-name (string-prefix-p agent-name label))
                         (concat agent-name marker (substring label (length agent-name)))
                       (concat label marker)))))
          (new-label (eca-chat--tool-call-label-with-status
                      (concat (eca-chat--subagent-label label status) steps-info)
                      status time approval-text)))
    (if has-children?
        ;; Block already has nested child content (subagent tool calls, reasoning,
        ;; approval prompts, etc).  Only update the label line to reflect the new
        ;; step count / status, preserving all rendered children.
        (let* ((ov-content (overlay-get existing-ov 'eca-chat--expandable-content-ov-content))
               (open? (overlay-get existing-ov 'eca-chat--expandable-content-toggle))
               (has-content? (or (not (eca-chat--expandable-content-empty-p ov-content))
                                 has-children?))
               (old-bar-face (overlay-get existing-ov 'eca-chat--expandable-content-bar-face)))
          (when (eca-chat--expandable-set-prefixes existing-ov new-label)
            (eca-chat--expandable-repaint-bar existing-ov old-bar-face))
          (save-excursion
            (goto-char (overlay-start existing-ov))
            (delete-region (point) (1- (overlay-start ov-content)))
            (eca-chat--insert
             (eca-chat--propertize-unset
              (eca-chat--propertize-only-first-word
               new-label
               'line-prefix (eca-chat--expandable-label-prefix
                             existing-ov has-content? open?))
              'help-echo "mouse-1 / RET / tab: expand/collapse"))
            (eca-chat--expandable-paint-label existing-ov)))
      ;; No children yet — safe to replace the full content body
      (eca-chat--update-expandable-content
       id
       new-label
       (eca-chat--content-table
        `(("Agent" . ,agent-name)
          ("Model" . ,model)
          ,@(when variant `(("Variant" . ,variant)))
          ,@(eca-chat--extra-argument-rows
             args '(:agent :task :activity :chat_id :model :variant))
          ,@(when task `(("Task" . ,(concat task "\n\n"))))
          ,@(when output-text `(("Output" . ,(concat "\n" output-text))))))
       nil
       parent-id))
    ;; Store status and label on the overlay so we can update them later
    (when-let* ((ov (eca-chat--get-expandable-content id)))
      (overlay-put ov 'eca-chat--tool-call-status status)
      (overlay-put ov 'eca-chat--tool-call-label label)
      (overlay-put ov 'eca-chat--tool-call-steps-info steps-info)
      (overlay-put ov 'eca-chat--tool-call-step step)
      (overlay-put ov 'eca-chat--tool-call-max-steps max-steps)
      (overlay-put ov 'eca-chat--tool-call-time time))))

(defun eca-chat--refresh-subagent-usage-label (tool-call-id)
  "Refresh the label of subagent TOOL-CALL-ID to reflect latest usage data.
Rebuilds the steps-info string with current usage and updates the overlay."
  (when-let* ((ov-label (eca-chat--get-expandable-content tool-call-id))
              (label (overlay-get ov-label 'eca-chat--tool-call-label))
              (status (or (overlay-get ov-label 'eca-chat--tool-call-status) ""))
              (time (or (overlay-get ov-label 'eca-chat--tool-call-time) ""))
              (ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content)))
    (let* ((step (overlay-get ov-label 'eca-chat--tool-call-step))
           (max-steps (overlay-get ov-label 'eca-chat--tool-call-max-steps))
           (usage-str (eca-chat--subagent-usage-str tool-call-id))
           (steps-info (eca-chat--subagent-steps-info step max-steps usage-str))
           (new-label (eca-chat--tool-call-label-with-status
                       (concat (eca-chat--subagent-label label status) steps-info)
                       status time))
           (open? (overlay-get ov-label 'eca-chat--expandable-content-toggle))
           (has-content? (not (eca-chat--expandable-content-empty-p ov-content))))
      (overlay-put ov-label 'eca-chat--tool-call-steps-info steps-info)
      (save-excursion
        (goto-char (overlay-start ov-label))
        (delete-region (point) (1- (overlay-start ov-content)))
        (eca-chat--insert
         (eca-chat--propertize-unset
          (eca-chat--propertize-only-first-word
           new-label
           'line-prefix (eca-chat--expandable-label-prefix
                         ov-label has-content? open?))
          'help-echo "mouse-1 / RET / tab: expand/collapse")))
      (eca-chat--expandable-paint-label ov-label))))

(defun eca-chat--mark-tool-call-approval-resolved (id)
  "Mark tool call ID's block as past the approval stage."
  (when-let* ((ov (eca-chat--get-expandable-content id)))
    (overlay-put ov 'eca-chat--tool-call-approval-resolved t)))

(defun eca-chat--tool-call-approval-resolved-p (id)
  "Return non-nil when tool call ID already settled its approval."
  (when-let* ((ov (eca-chat--get-expandable-content id)))
    (overlay-get ov 'eca-chat--tool-call-approval-resolved)))

(defun eca-chat--subagent-child-pending-approval-p (parent-tool-call-id)
  "Return non-nil when a child of PARENT-TOOL-CALL-ID awaits approval.
Scans only the parent block's nested content region."
  (when-let* ((ov-label (eca-chat--get-expandable-content parent-tool-call-id))
              (ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content))
              ((overlay-buffer ov-content)))
    (text-property-any (overlay-start ov-content) (overlay-end ov-content)
                       'eca-tool-call-pending-approval-accept t)))

(defun eca-chat--restore-parent-subagent-status (parent-tool-call-id)
  "Refresh PARENT-TOOL-CALL-ID status after a child tool call update.
Keeps the pending approval symbol while a sibling child still waits
for approval, otherwise restores the loading symbol."
  (when parent-tool-call-id
    (eca-chat--update-parent-subagent-status
     parent-tool-call-id
     (eca-chat--tool-call-status-symbol
      (if (eca-chat--subagent-child-pending-approval-p parent-tool-call-id)
          'pending
        'running)))))

(defun eca-chat--update-parent-subagent-status (parent-tool-call-id new-status)
  "Update to NEW-STATUS symbol of a parent subagent tool call PARENT-TOOL-CALL-ID.
Only updates the label line, preserving all nested child content."
  (when-let* ((ov-label (eca-chat--get-expandable-content parent-tool-call-id))
              (label (overlay-get ov-label 'eca-chat--tool-call-label))
              (time (or (overlay-get ov-label 'eca-chat--tool-call-time) ""))
              (ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content)))
    (overlay-put ov-label 'eca-chat--tool-call-status new-status)
    (let* ((steps-info (or (overlay-get ov-label 'eca-chat--tool-call-steps-info) ""))
           (new-label (eca-chat--tool-call-label-with-status
                       (concat (eca-chat--subagent-label label new-status) steps-info)
                       new-status time))
           (open? (overlay-get ov-label 'eca-chat--expandable-content-toggle))
           (has-content? (not (eca-chat--expandable-content-empty-p ov-content)))
           (old-bar-face (overlay-get ov-label 'eca-chat--expandable-content-bar-face)))
      ;; The new status may change the color of the bar, which the
      ;; nested blocks draw too.
      (when (eca-chat--expandable-set-prefixes ov-label new-label)
        (eca-chat--expandable-repaint-bar ov-label old-bar-face))
      (save-excursion
        (goto-char (overlay-start ov-label))
        (delete-region (point) (1- (overlay-start ov-content)))
        (eca-chat--insert
         (eca-chat--propertize-unset
          (eca-chat--propertize-only-first-word
           new-label
           'line-prefix (eca-chat--expandable-label-prefix
                         ov-label has-content? open?))
          'help-echo "mouse-1 / RET / tab: expand/collapse")))
      (eca-chat--expandable-paint-label ov-label))))

(defun eca-chat--task-tool-call-p (content)
  "Return non-nil if CONTENT represents an eca__task tool call."
  (and (string= "eca" (plist-get content :server))
       (string= "task" (plist-get content :name))))

(defun eca-chat--task-format-task (task)
  "Format a single TASK as a checkbox line string."
  (let* ((status (plist-get task :status))
         (subject (plist-get task :subject))
         (done (string= status "done"))
         (in-progress (string= status "in-progress")))
    (cond
     (done
      (propertize (format "- [x] %s" subject)
                  'font-lock-face 'eca-chat-task-done-face
                  'eca-chat-task task))
     (in-progress
      (propertize (format "- [ ] %s" subject)
                  'font-lock-face 'eca-chat-task-in-progress-face
                  'eca-chat-task task))
     (t
      (propertize (format "- [ ] %s" subject)
                  'eca-chat-task task)))))

(defun eca-chat--task-build-content (tasks)
  "Build the expandable block content string from TASKS list."
  (mapconcat #'eca-chat--task-format-task tasks "\n"))

(defun eca-chat--response-copy-break-content-p (type)
  "Return non-nil when TYPE should restart response copy scope."
  (member type
          '("flag" "image"
            "reasonStarted" "reasonText" "reasonFinished"
            "hookActionStarted" "hookActionFinished"
            "toolCallPrepare" "toolCallRun" "toolCallRunning"
            "toolCalled" "toolCallRejected"
            "turnUsage")))

(defun eca-chat--mark-response-copy-break (type parent-tool-call-id)
  "Mark TYPE as a top-level break for response copy scope.
PARENT-TOOL-CALL-ID means content belongs to a tool block."
  (when (and (not parent-tool-call-id)
             (eca-chat--response-copy-break-content-p type))
    (setq-local eca-chat--last-response-copy-start nil)
    (setq-local eca-chat--last-response-copy-kind 'break)))

(defun eca-chat--set-task-widget (label body &optional approval-id)
  "Show LABEL and BODY in the task area widget, creating it when needed.
APPROVAL-ID is the tool call whose approval prompt LABEL carries, if any."
  (if (eca-chat--get-expandable-content eca-chat--task-block-id)
      (eca-chat--update-expandable-content eca-chat--task-block-id label body)
    (eca-chat--add-expandable-content eca-chat--task-block-id label body nil
                                      (overlay-start (eca-chat--task-area-ov))))
  (overlay-put (eca-chat--get-expandable-content eca-chat--task-block-id)
               'eca-chat--task-approval-id approval-id))

(defun eca-chat--task-widget-approval-id ()
  "Return the id of the tool call whose approval prompt the task widget shows."
  (when-let* ((ov-label (eca-chat--get-expandable-content eca-chat--task-block-id)))
    (overlay-get ov-label 'eca-chat--task-approval-id)))

(defun eca-chat--render-task-widget (&optional loading?)
  "Render the task area widget from `eca-chat--task-state'.
Without tasks the widget is removed, unless LOADING? is non-nil: a
placeholder label is then shown while a task tool call is in flight."
  (let ((tasks (append (plist-get eca-chat--task-state :tasks) nil)))
    (cond
     (tasks
      (let* ((active-summary (plist-get eca-chat--task-state :activeSummary))
             (done-count (length (-filter (lambda (task) (string= "done" (plist-get task :status))) tasks)))
             (total-count (length tasks))
             (in-progress-task (-first (lambda (task) (string= "in-progress" (plist-get task :status))) tasks))
             (label-text (or active-summary
                             (when in-progress-task (plist-get in-progress-task :subject))
                             ""))
             (prefix-text (if active-summary "Task: " "Tasks "))
             (progress-text (format " (%d/%d)" done-count total-count))
             (label-face (if in-progress-task 'eca-chat-task-label-in-progress-face 'eca-chat-task-label-face))
             (label (concat
                     (propertize prefix-text 'font-lock-face 'eca-chat-task-prefix-face)
                     (propertize label-text 'font-lock-face label-face)
                     (propertize progress-text 'font-lock-face 'eca-chat-task-progress-face))))
        (eca-chat--set-task-widget label (eca-chat--task-build-content tasks))))
     (loading?
      (eca-chat--set-task-widget
       (concat (propertize "Creating tasks... " 'font-lock-face 'eca-chat-task-prefix-face)
               (eca-chat--tool-call-status-symbol 'running))
       ""))
     (t
      (eca-chat--remove-expandable-content eca-chat--task-block-id)))))

(defun eca-chat--update-task-state (content)
  "Store the task state carried by the finished task tool call CONTENT.
The server sends a :details plist with :type \"task\", :activeSummary,
:tasks, :inProgressTaskIds and :summary; a failed or rejected call
carries none.  The widget is then re-rendered from the last known state,
dropping the placeholder or approval prompt shown for that call.  When
the widget is asking to approve another task tool call (the server asks
for the next call while the approved one still runs), that prompt is
kept and the new state shows once it resolves."
  (when-let* ((details (plist-get content :details)))
    (setq-local eca-chat--task-state details))
  (let ((approval-id (eca-chat--task-widget-approval-id)))
    (when (or (null approval-id)
              (equal approval-id (plist-get content :id)))
      (eca-chat--render-task-widget))))

(defun eca-chat--show-task-tool-call-approval (session content chat-id spacing-line-prefix)
  "Ask in the task widget to approve the task tool call CONTENT.
The task tool is rendered as the task area widget instead of a regular
tool call block, so its approval prompt has to be shown there too,
otherwise a chat with the task tool configured as `ask' hangs on
\"Waiting for tool call approval\" with nothing to accept or reject
\(editor-code-assistant/eca#584).  SESSION, CHAT-ID and
SPACING-LINE-PREFIX build the approval prompt for the tool call id."
  (-let* (((&plist :id id :name name :server server :arguments args :summary summary) content)
          (label (eca-chat--tool-call-label-with-status
                  (propertize (or summary (format "Calling tool: %s__%s" server name))
                              'font-lock-face 'eca-chat-mcp-tool-call-label-face)
                  (eca-chat--tool-call-status-symbol 'pending)
                  (eca-chat--build-tool-call-approval-str-content
                   session id spacing-line-prefix chat-id))))
    (eca-chat--set-task-widget label
                               (eca-chat--tool-call-body
                                (eca-chat--content-table `(("Tool" . ,name)
                                                           ("Server" . ,server)
                                                           ("Arguments" . ,args))))
                               id)
    (when eca-chat-expand-pending-approval-tools
      (eca-chat--expandable-content-toggle eca-chat--task-block-id t nil)
      (eca-chat--ensure-prompt-visible))))

(defun eca-chat--ensure-empty-line-before (pos)
  "Insert newlines at POS so that an empty line precedes it.
Does nothing at the start of the chat, after the load-older control,
or when the previous line is already empty.  Return the position after
the inserted newlines."
  (save-excursion
    (goto-char pos)
    (unless (or (bobp) (get-text-property (1- pos) 'eca-chat-load-older))
      (cond
       ((not (bolp)) (eca-chat--insert "\n\n"))
       ((not (save-excursion (forward-line -1) (eolp)))
        (eca-chat--insert "\n"))))
    (point)))

(defun eca-chat--action-button (face label help callback)
  "Return the LABEL action, a button in FACE, of a line of the chat.
Like the actions of user message headers and of flags.  RET or a
click on it runs CALLBACK, HELP tells what it does."
  (let ((action (eca-buttonize
                 eca-chat-mode-map
                 (propertize label 'font-lock-face face)
                 callback)))
    (add-text-properties 0 (length action)
                         (list 'help-echo help 'mouse-face 'highlight)
                         action)
    action))

(defun eca-chat--user-message-action (label help callback)
  "Return the LABEL action of a user message header.
RET or a click on it runs CALLBACK, HELP tells what it does."
  (eca-chat--action-button 'eca-chat-user-message-action-face
                           label help callback))

(defun eca-chat--user-message-header (session content-id text time)
  "Return the header line of a user message, for SESSION.
It tells who sent the message, at TIME when known, then the actions
on it, which need its CONTENT-ID: rollback, which restores its TEXT
in the prompt, fork and flag."
  (propertize
   (concat
    (propertize "You" 'font-lock-face 'eca-chat-user-message-sender-face)
    (when time
      (concat "  "
              (propertize (format-time-string "%H:%M" time)
                          'font-lock-face 'eca-chat-user-message-time-face
                          'help-echo (format-time-string "Sent on %F at %T" time))))
    (when content-id
      (concat "   "
              (eca-chat--user-message-action
               "↶ rollback" "Rollback the chat to before this message"
               (lambda () (eca-chat--rollback session content-id text)))
              "  "
              (eca-chat--user-message-action
               "⑂ fork" "Fork a new chat with the history up to this message"
               (lambda () (eca-chat--fork-from-flag session content-id)))
              "  "
              (eca-chat--user-message-action
               "⚑ flag" "Add a flag after this message"
               (lambda () (eca-chat--add-flag session content-id))))))
   'eca-chat-user-message-header t
   ;; Above a message starting with a `---' line, markdown would
   ;; fontify the header as a heading.
   'eca-no-fontify t))

(defun eca-chat--user-message-text-start (pos)
  "Return where the text of the user message starting at POS begins.
That is after its header line, unless it has none."
  (if (get-text-property pos 'eca-chat-user-message-header)
      (save-excursion
        (goto-char pos)
        (forward-line 1)
        (point))
    pos))

(defun eca-chat--insert-user-message-header (session ov-label content-id text time)
  "Insert the header line of the user message of OV-LABEL, for SESSION.
See `eca-chat--user-message-header' for CONTENT-ID, TEXT and TIME.
The header holds the actions on the message, so it no longer expands
like the block it is: its label loses the toggle keymap.  The header
starts the block, so a rollback to the message removes it too."
  (let ((start (overlay-start ov-label))
        (inhibit-read-only t))
    (remove-text-properties
     start (overlay-start (overlay-get ov-label 'eca-chat--expandable-content-ov-content))
     '(keymap nil help-echo nil))
    (save-excursion
      ;; The label overlay is empty, so it stays at the header start.
      (goto-char start)
      (eca-chat--insert (eca-chat--user-message-header session content-id text time)
                        "\n")
      ;; Older history pages go above the current turn, maybe right at
      ;; its header, which the marker then has to follow.
      (unless eca-chat--insertion-point-override
        (setq-local eca-chat--turn-header (copy-marker start t))))))

(defun eca-chat--paint-user-message (ov-label)
  "Paint the user message of OV-LABEL and its header.
A bar of `eca-chat-user-message-bar-face' runs along their lines,
wrapped ones too, on a background tinted with its color, see
`eca-chat-user-message-tint'.  `eca-chat-user-messages-face' covers
the message text: markdown fontification sets `face' on spans of it
\(bold, inline code), hiding the label's `font-lock-face' there, while
an overlay face merges over both.  The trailing newline is included so
`:extend' reaches the window edge on the last line too.  Text inserted
at their start (an older history page) stays outside of them."
  (when-let* ((ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content))
              (start (overlay-start ov-label))
              (end (overlay-start ov-content)))
    (let* ((tint (eca-chat--expandable-tint-face 'eca-chat-user-message-bar-face))
           (bar (make-overlay start end (current-buffer) t nil))
           (prefix (eca-chat--expandable-bar 'eca-chat-user-message-bar-face))
           (background (make-overlay start end (current-buffer) t nil))
           (face (make-overlay (eca-chat--user-message-text-start start) end
                               (current-buffer) t nil)))
      (add-face-text-property 0 (length prefix) tint t prefix)
      (overlay-put bar 'eca-chat--user-message-bar t)
      (overlay-put bar 'line-prefix prefix)
      (overlay-put bar 'wrap-prefix prefix)
      (overlay-put bar 'evaporate t)
      (overlay-put background 'face tint)
      (overlay-put background 'evaporate t)
      ;; Its actions keep the background of their pill.
      (eca-chat--overlay-buttons start end)
      (overlay-put face 'face 'eca-chat-user-messages-face)
      (overlay-put face 'evaporate t))))

(defun eca-chat--flag-action (label help callback)
  "Return the LABEL action of the line of a flag.
RET or a click on it runs CALLBACK, HELP tells what it does."
  (eca-chat--action-button 'eca-chat-flag-action-face label help callback))

(defun eca-chat--flag-line (session content-id text)
  "Return the line of the flag CONTENT-ID named TEXT, for SESSION.
It shows the flag, then the actions on it, which need CONTENT-ID:
rollback the chat to the flag, fork from it and remove it."
  (propertize
   (concat
    (propertize (concat "🚩️️ " text) 'font-lock-face 'eca-chat-flag-face)
    "   "
    (eca-chat--flag-action
     "↶ rollback" "Rollback the chat to this flag, removing what came after it"
     (lambda () (eca-chat--rollback session content-id)))
    "  "
    (eca-chat--flag-action
     "⑂ fork" "Fork a new chat with the history up to this flag"
     (lambda () (eca-chat--fork-from-flag session content-id)))
    "  "
    (eca-chat--flag-action
     "✕ remove" "Remove this flag"
     (lambda () (eca-chat--remove-flag session content-id))))
   ;; Its name shows as typed, not as markdown.
   'eca-no-fontify t))

(defun eca-chat--remove-block-toggle (start end)
  "Remove the toggle of blocks from the text between START and END.
That is the keymap and help expanding them, which buttons don't get:
they keep their own."
  (let ((inhibit-read-only t)
        (pos start))
    (while (< pos end)
      (let ((next (next-single-property-change pos 'eca-button-on-action nil end)))
        (unless (get-text-property pos 'eca-button-on-action)
          (remove-text-properties pos next '(keymap nil help-echo nil)))
        (setq pos next)))))

(defun eca-chat--paint-flag (ov-label)
  "Make the flag of OV-LABEL a line of actions, with a bar along it.
Like the header of user messages, it has nothing to expand: its text
loses the toggle of blocks, its actions keep their keymaps.  The bar
is drawn in `eca-chat-flag-bar-face', wrapped lines too.  Text inserted
at the start of the flag (an older history page, another flag) stays
outside of the bar."
  (when-let* ((ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content))
              (start (overlay-start ov-label))
              (end (overlay-start ov-content)))
    (eca-chat--remove-block-toggle start end)
    (let ((bar (make-overlay start end (current-buffer) t nil))
          (prefix (eca-chat--expandable-bar 'eca-chat-flag-bar-face)))
      (overlay-put bar 'eca-chat--flag-bar t)
      (overlay-put bar 'line-prefix prefix)
      (overlay-put bar 'wrap-prefix prefix)
      (overlay-put bar 'evaporate t))))

(defun eca-chat--linkify-user-message (session ov-label roots)
  "Make the image mentions of the user message of OV-LABEL toggleable.
RET on them toggles their thumbnail.  SESSION maps server paths
back to local ones, relative paths are resolved against ROOTS."
  (when-let* ((ov-content (overlay-get ov-label 'eca-chat--expandable-content-ov-content)))
    (let ((eca--path-session (or eca--path-session session)))
      (eca-chat--linkify-image-mentions
       (eca-chat--user-message-text-start (overlay-start ov-label))
       (overlay-start ov-content) roots))))

(defun eca-chat--render-called-tool-call (session content parent-id roots)
  "Draw CONTENT, a tool call that was called, in the chat of SESSION.
PARENT-ID is the subagent tool call it is nested in, if any, and ROOTS
the workspace roots.  A tool call that started a background job tells
the job instead of the time it took, see
`eca-chat--background-job-status'."
  (let* ((id (plist-get content :id))
         (name (plist-get content :name))
         (server (plist-get content :server))
         (label (or (plist-get content :summary)
                    (format "Called tool: %s__%s" server name)))
         (args (plist-get content :arguments))
         (outputs (plist-get content :outputs))
         (output-text (if outputs
                          (mapconcat (lambda (o) (or (plist-get o :text) "")) outputs "\n")
                        ""))
         (details (plist-get content :details))
         (job-status (when-let* ((tracked (alist-get id eca-chat--background-jobs
                                                     nil nil #'equal)))
                       (eca-chat--background-job-status
                        session content (plist-get tracked :job))))
         (time (unless job-status
                 (when-let* ((ms (plist-get content :totalTimeMs))
                             ((>= ms 1000)))
                   (concat " " (eca-chat--time->presentable-time ms)))))
         (status (or job-status
                     (eca-chat--tool-call-status-symbol
                      (if (plist-get content :error) 'error 'success)))))
    (pcase (plist-get details :type)
      ("fileChange" (eca-chat--tool-call-file-change-details content label nil time status nil roots parent-id))
      ("shellCommand" (eca-chat--tool-call-shell-command-details content label nil time status parent-id output-text t))
      ("jsonOutputs" (eca-chat--tool-call-json-outputs-details content time status parent-id))
      ("subagent" (eca-chat--tool-call-subagent-details id args label nil time status parent-id details output-text))
      (_ (eca-chat--update-expandable-content
          id
          (eca-chat--tool-call-label-with-status
           (propertize label 'font-lock-face 'eca-chat-mcp-tool-call-label-face)
           status time)
          (eca-chat--tool-call-body
           (eca-chat--content-table
            `(("Tool"   . ,name)
              ("Server" . ,server)
              ("Arguments" . ,args)
              ("Output" . ,output-text))))
          nil
          parent-id)))))

(defun eca-chat--render-content (session chat-buffer role content roots &optional parent-tool-call-id chat-id)
  "Render CONTENT inside CHAT-BUFFER for SESSION.
ROLE is the message role.  ROOTS is the list of workspace roots.
When PARENT-TOOL-CALL-ID is non-nil, renders as nested content inside
that expandable block (subagent mode).
CHAT-ID is the chat session the content belongs to, used for tool call
approval requests.  Falls back to the buffer-local `eca-chat--id'.
Must be called with `eca-chat--with-current-buffer' or equivalent."
  (let* ((content-id (plist-get content :contentId))
         (content-type (plist-get content :type))
         ;; Prefix of the approval lines under the label of a tool call
         ;; waiting for it, their bar like the one of the label.
         (tool-call-next-line-spacing
          (if eca-chat-expandable-block-arrows
              (make-string (1+ (length eca-chat-expandable-block-open-symbol)) ?\s)
            (concat (eca-chat--expandable-parent-prefix parent-tool-call-id)
                    (eca-chat--expandable-line-prefix
                     (if (equal "subagent" (plist-get (plist-get content :details) :type))
                         'eca-chat-subagent-tool-call-bar-face
                       'eca-chat-tool-call-pending-face)))))
         ;; Whether the user acted on this approval from within its
         ;; block; checked now, before rendering drops the buttons.
         (approval-acted-on? (and (member content-type '("toolCallRunning" "toolCalled"
                                                          "toolCallRejected"))
                                  (eca-chat--approval-acted-on-p (plist-get content :id)))))
    ;; Tool call lifecycle events are the only content that adds or
    ;; removes approval buttons; drop the cached scan result so the
    ;; next status check rescans the buffer.
    (when (member content-type '("toolCallRun" "toolCallRunning"
                                 "toolCalled" "toolCallRejected"))
      (eca-chat--invalidate-pending-approvals-cache)
      (eca-chat--invalidate-tab-line-cache session))
    (when (and (not parent-tool-call-id)
               (or (not (equal content-type "text"))
                   (member role '("user" "system"))))
      (eca-chat--stream-flush))
    (pcase content-type
      ("metadata"
       (unless parent-tool-call-id
         (setq-local eca-chat--title (plist-get content :title))
         (eca-chat--invalidate-tab-line-cache session)))
      ("text"
       (when-let* ((text (plist-get content :text)))
         (pcase role
           ("user"
            (unless parent-tool-call-id
              ;; Capture the insertion point before adding the user
              ;; expandable so we can scope `font-lock-ensure' to just
              ;; the newly-inserted region instead of the whole buffer.
              (let ((user-msg-start (eca-chat--content-insertion-point))
                    ;; Messages without a content id, like a compaction
                    ;; summary, can't be rolled back to, and get a block
                    ;; id of their own instead of all sharing nil.
                    (block-id (or content-id
                                  (symbol-name (gensym "eca-user-message-"))))
                    (msg-text (string-trim text))
                    ;; A prompt just sent comes back while the chat
                    ;; loads.  Resumed chats and older history pages
                    ;; don't tell when their messages were sent.
                    (time (when (and eca-chat--chat-loading
                                     (not eca-chat--insertion-point-override))
                            (float-time))))
                (when eca-chat--steered-prompt
                  (setq-local eca-chat--steered-prompt nil)
                  (eca-chat--update-steer-area))
                (eca-chat--add-expandable-content
                 block-id
                 (propertize msg-text 'font-lock-face 'eca-chat-user-messages-face)
                 "" nil nil t)
                (when-let* ((ov (eca-chat--get-expandable-content block-id)))
                  (overlay-put ov 'eca-chat--user-message-id content-id)
                  (when content-id
                    (setq-local eca-chat--has-timeline-entries t))
                  (overlay-put ov 'eca-chat--timestamp time)
                  (eca-chat--insert-user-message-header session ov content-id msg-text time)
                  (eca-chat--paint-user-message ov)
                  (eca-chat--linkify-user-message session ov roots))
                (setq-local eca-chat--last-response-copy-start nil)
                (setq-local eca-chat--last-response-copy-kind nil)
                (eca-chat--mark-header)
                (font-lock-ensure user-msg-start (point-max))
                ;; The user was at the prompt to send, so keep it
                ;; visible even when the message is long: the guard in
                ;; `eca-chat--ensure-prompt-visible' cannot pass then,
                ;; as the insertion pushes the prompt below the window
                ;; end.  Skip when prepending older history pages.
                (unless eca-chat--insertion-point-override
                  (eca-chat--ensure-prompt-visible t)))))
           ("system"
            ;; Older servers pad notices.  A turn may end with one, so
            ;; what follows it adds the empty line.
            (let ((text (string-trim text "\\(?:[ \t\r]*\n\\)+" "[ \t\r\n]+")))
              (unless (string-empty-p text)
                (if parent-tool-call-id
                    (eca-chat--append-expandable-paragraph
                     parent-tool-call-id
                     (propertize text 'font-lock-face 'eca-chat-system-messages-face))
                  (eca-chat--ensure-empty-line-before
                   (eca-chat--content-insertion-point))
                  (eca-chat--add-text-content
                   (propertize (concat text "\n")
                               'font-lock-face 'eca-chat-system-messages-face
                               'line-height 20))))))
           (_
            (if parent-tool-call-id
                ;; Subagent: append assistant text to the parent tool call content
                (eca-chat--update-expandable-content
                 parent-tool-call-id nil text t)
              ;; Unlike blocks, a notice leaves no empty line after itself.
              (let ((pos (eca-chat--content-insertion-point)))
                (when (and (> pos (point-min))
                           (eq (get-text-property (1- pos) 'font-lock-face)
                               'eca-chat-system-messages-face))
                  (eca-chat--add-text-content "\n")))
              (unless (eq eca-chat--last-response-copy-kind 'text)
                (setq-local eca-chat--last-response-copy-start
                            (eca-chat--content-insertion-point)))
              (setq-local eca-chat--last-response-copy-kind 'text)
              (if (eca-chat--stream-buffering-enabled-p)
                  (eca-chat--stream-buffered-text text)
                (eca-chat--add-text-content text)
                ;; Defer fontification: let jit-lock handle visible-area
                ;; updates and run a single final ensure in the
                ;; "finished" progress arm below.
                (eca-chat--schedule-fontify)))))))
      ("url"
       ;; Listed once the turn finishes, see `eca-chat--insert-turn-sources'.
       (let ((url (plist-get content :url)))
         (unless (or parent-tool-call-id
                     (assoc url eca-chat--turn-sources))
           (push (cons url (plist-get content :title)) eca-chat--turn-sources))))
      ("image"
       (eca-chat--render-image-content content parent-tool-call-id))
      ("flag"
       (let* ((flag-text (plist-get content :text))
              (flag-content-id (plist-get content :contentId))
              (after-id (plist-get content :afterContentId))
              (at-point (when after-id
                          (eca-chat--expandable-block-end after-id))))
         ;; A flag anchored to a block that is not rendered (e.g. on an
         ;; unloaded history page) is skipped; paging that page in
         ;; renders it in place.
         (unless (and after-id (not at-point))
           (let ((size (buffer-size)))
             ;; A block with nothing to expand, so that it keeps its
             ;; id: flags placed after it, truncations and navigation
             ;; find it like the other blocks.
             (eca-chat--with-overlays-pushed-past at-point
               (eca-chat--add-expandable-content
                flag-content-id
                (eca-chat--flag-line session flag-content-id flag-text)
                "" nil at-point t))
             (when at-point
               (eca-chat--shift-saved-positions at-point
                                                (- (buffer-size) size))))
           (when-let* ((ov (eca-chat--get-expandable-content flag-content-id)))
             (overlay-put ov 'eca-chat--flag-text flag-text)
             (when flag-text
               (setq-local eca-chat--has-timeline-entries t))
             (overlay-put ov 'eca-chat--flag-after-id after-id)
             ;; Replaying history tells us no creation time.
             (when (and after-id (not eca-chat--insertion-point-override)
                        (not (equal eca-chat--id (eca--session-opening-chat-id session))))
               (overlay-put ov 'eca-chat--timestamp (float-time)))
             (eca-chat--paint-flag ov))
           (when at-point
             (eca-chat--protect-non-prompt at-point)))))
      ("reasonStarted"
       (let ((id (plist-get content :id))
             (label (propertize "Thinking..." 'font-lock-face 'eca-chat-reason-label-face)))
         (eca-chat--add-expandable-content id label "" parent-tool-call-id)))
      ("reasonText"
       (let ((id (plist-get content :id))
             (label (propertize "Thinking..." 'font-lock-face 'eca-chat-reason-label-face))
             (text (plist-get content :text)))
         (eca-chat--update-expandable-content id label text t parent-tool-call-id)))
      ("reasonFinished"
       (let* ((id (plist-get content :id))
              (base (propertize "Thought" 'font-lock-face 'eca-chat-reason-label-face))
              (time (when-let* ((ms (plist-get content :totalTimeMs)))
                      (concat " " (eca-chat--time->presentable-time ms))))
              (label (concat base time)))
         (eca-chat--update-expandable-content id label "" t parent-tool-call-id)))
      ("hookActionStarted"
       (let* ((id (plist-get content :id))
              (name (plist-get content :name))
              (label (propertize (format "Running hook '%s'..." name) 'font-lock-face 'eca-chat-hook-label-face)))
         (eca-chat--add-expandable-content id label "" parent-tool-call-id)))
      ("hookActionFinished"
       (let* ((id (plist-get content :id))
              (name (plist-get content :name))
              (status (number-to-string (plist-get content :status)))
              (output (plist-get content :output))
              (error (plist-get content :error))
              (label (propertize (format "Executed hook '%s'" name) 'font-lock-face 'eca-chat-hook-label-face)))
         (eca-chat--update-expandable-content id label (eca-chat--content-table
                                                        (append
                                                         `(("Name" . ,name)
                                                           ("Status" . ,status))
                                                         (when output `(("Output" . ,output)))
                                                         (when error `(("Error" . ,error)))))
                                              nil parent-tool-call-id)))
      ("toolCallPrepare"
       (if (eca-chat--task-tool-call-p content)
           (unless (eca-chat--get-expandable-content eca-chat--task-block-id)
             (eca-chat--render-task-widget t))
         (when-let* ((id (plist-get content :id))
                     (name (plist-get content :name))
                     (server (plist-get content :server))
                     ;; A newer page may already show the result of this call.
                     ((not (and eca-chat--insertion-point-override
                                (eca-chat--get-expandable-content id)))))
           (let* ((argsText (plist-get content :argumentsText))
                  (details (plist-get content :details))
                  (subagent? (string= "subagent" (plist-get details :type)))
                  (label (or (plist-get content :summary)
                             (format "Preparing tool: %s__%s" server name)))
                  (current-count (gethash id eca-chat--tool-call-prepare-counters 0))
                  (args (or (gethash id eca-chat--tool-call-prepare-content-cache)
                            (puthash id (eca-chat--expandable-text-create)
                                     eca-chat--tool-call-prepare-content-cache)))
                  (should-update-ui-p
                   (pcase eca-chat-tool-call-prepare-throttle
                     ('all t)
                     ('smart (or (= current-count 0)
                                 ;; The complete call waits for earlier ones,
                                 ;; no update follows soon.
                                 (equal argsText "")
                                 (= (mod current-count eca-chat-tool-call-prepare-update-interval) 0))))))
             ;; Always count and accumulate the arguments.  Appending
             ;; only conses the chunk: the arguments are joined when the
             ;; UI shows them, so streaming a big file write stays linear.
             (puthash id (1+ current-count) eca-chat--tool-call-prepare-counters)
             (eca-chat--expandable-text-append args argsText)
             ;; Only update UI when throttling permits
             (when should-update-ui-p
               (let* ((new-content (eca-chat--expandable-text-string args))
                      (label-face (if subagent?
                                      'eca-chat-subagent-tool-call-label-face
                                    'eca-chat-mcp-tool-call-label-face))
                      (status (eca-chat--tool-call-status-symbol 'running))
                      (label (concat (if subagent?
                                         (eca-chat--subagent-label label status)
                                       (propertize label 'font-lock-face label-face))
                                     " " status))
                      ;; Tag body and accumulated content with `eca-no-fontify' so
                      ;; the custom `font-lock-fontify-region-function' skips them
                      ;; while the tool args are still streaming (#234).  The
                      ;; property travels through `eca-chat--insert' and
                      ;; `eca-chat--update-expandable-content' to every code
                      ;; path that lands the body in the buffer; the `toolCalled'
                      ;; arm later reinserts un-tagged final content, so jit-lock
                      ;; refontifies normally on the next redisplay.
                      (body (if subagent?
                                (eca-chat--content-table `())
                              (propertize
                               (eca-chat--content-table
                                `(("Tool" . ,name)
                                  ("Server" . ,server)
                                  ("Arguments" . ,new-content)))
                               'eca-no-fontify t)))
                      (update-content (if subagent?
                                          body
                                        (propertize new-content 'eca-no-fontify t))))
                 (if (eca-chat--get-expandable-content id)
                     ;; Update with accumulated content, not just this chunk
                     (eca-chat--update-expandable-content
                      id label update-content nil parent-tool-call-id)
                   (eca-chat--add-expandable-content
                    id label body parent-tool-call-id))))))))
      ("toolCallRun"
       (when (and (eca-chat--task-tool-call-p content)
                  (plist-get content :manualApproval))
         (eca-chat--show-task-tool-call-approval session content chat-id tool-call-next-line-spacing))
       (unless (or (eca-chat--task-tool-call-p content)
                   ;; A stale run from an older history page must not
                   ;; resurrect an already-answered approval prompt (#307).
                   (and (plist-get content :manualApproval)
                        (eca-chat--tool-call-approval-resolved-p
                         (plist-get content :id))))
         (let* ((id (plist-get content :id))
                (args (plist-get content :arguments))
                (name (plist-get content :name))
                (server (plist-get content :server))
                (label (or (plist-get content :summary)
                           (format "Calling tool: %s__%s" server name)))
                (manual? (plist-get content :manualApproval))
                (status (eca-chat--tool-call-status-symbol (if manual? 'pending 'running)))
                (details (plist-get content :details))
                (approval-text (when manual?
                                 (eca-chat--build-tool-call-approval-str-content session id tool-call-next-line-spacing chat-id details)))
                ;; Decide before rendering: the approval buttons and the
                ;; expansion below grow the block, which can push the
                ;; prompt out of the window and fail the check afterwards.
                (viewing-bottom? (and manual?
                                      eca-chat-expand-pending-approval-tools
                                      (-some-> (get-buffer-window (current-buffer))
                                        (eca-chat--viewing-bottom-p)))))
           ;; Register subagent mapping only for top-level tool calls
           (when (and (not parent-tool-call-id)
                      (string= "subagent" (plist-get details :type)))
             (puthash (plist-get details :subagentChatId) id eca-chat--subagent-chat-id->tool-call-id))
           (pcase (plist-get details :type)
             ("fileChange" (eca-chat--tool-call-file-change-details content label approval-text nil status tool-call-next-line-spacing roots parent-tool-call-id))
             ("shellCommand" (eca-chat--tool-call-shell-command-details content label approval-text nil status parent-tool-call-id nil (not manual?)))
             ("subagent" (eca-chat--tool-call-subagent-details id args label approval-text nil status parent-tool-call-id details))
             (_ (eca-chat--update-expandable-content
                 id
                 (eca-chat--tool-call-label-with-status
                  (propertize label 'font-lock-face 'eca-chat-mcp-tool-call-label-face)
                  status approval-text)
                 (eca-chat--tool-call-body
                  (eca-chat--content-table
                   `(("Tool" . ,name)
                     ("Server" . ,server)
                     ("Arguments" . ,args))))
                 nil
                 parent-tool-call-id)))
           ;; Mark this ID as having received toolCallRun so that any late-arriving
           ;; toolCallPrepare events (still in-flight for long files) don't overwrite
           ;; the approval prompt we just rendered.  Set this AFTER the pcase dispatch
           ;; so that if rendering errors, the flag doesn't poison subsequent prepare
           ;; events (which would prevent the block from ever being created).
           (when (and eca-chat-expand-pending-approval-tools manual?)
             (when parent-tool-call-id
               (eca-chat--expandable-content-toggle parent-tool-call-id t nil))
             ;; The approval buttons live in the label, so a too long
             ;; tool call stays collapsed and is still approvable.
             (when (eca-chat--tool-call-auto-expandable-p id)
               (eca-chat--expandable-content-toggle id t nil))
             (when viewing-bottom?
               (eca-chat--ensure-tool-call-approval-visible id)))
           ;; Update parent subagent status to show pending approval
           (when (and manual? parent-tool-call-id)
             (eca-chat--update-parent-subagent-status
              parent-tool-call-id (eca-chat--tool-call-status-symbol 'pending))))))
      ("toolCallRunning"
       ;; Approved (possibly from another client): drop the prompt, the
       ;; task list follows with toolCalled.
       (when (and (eca-chat--task-tool-call-p content)
                  (equal (plist-get content :id) (eca-chat--task-widget-approval-id)))
         (eca-chat--render-task-widget t))
       (unless (eca-chat--task-tool-call-p content)
         (let* ((id (plist-get content :id))
                (args (plist-get content :arguments))
                (name (plist-get content :name))
                (server (plist-get content :server))
                (label (or (plist-get content :summary)
                           (format "Running tool: %s__%s" server name)))
                (details (plist-get content :details))
                (status (eca-chat--tool-call-status-symbol 'running))
                (elapsed-time (progn
                                (eca-chat--tool-call-elapsed-start id)
                                (eca-chat--elapsed-time-string
                                 (gethash id eca-chat--tool-call-elapsed-times)))))
           ;; Register subagent mapping only for top-level tool calls
           (when (and (not parent-tool-call-id)
                      (string= "subagent" (plist-get details :type)))
             (let ((subagent-chat-id (plist-get details :subagentChatId)))
               (unless (gethash subagent-chat-id eca-chat--subagent-chat-id->tool-call-id)
                 (puthash subagent-chat-id id eca-chat--subagent-chat-id->tool-call-id))))
           (pcase (plist-get details :type)
             ("fileChange" (eca-chat--tool-call-file-change-details content label nil elapsed-time status tool-call-next-line-spacing roots parent-tool-call-id))
             ("shellCommand" (eca-chat--tool-call-shell-command-details content label nil elapsed-time status parent-tool-call-id nil t))
             ("subagent" (eca-chat--tool-call-subagent-details id args label nil elapsed-time status parent-tool-call-id details))
             (_ (eca-chat--update-expandable-content
                 id
                 (concat (propertize label 'font-lock-face 'eca-chat-mcp-tool-call-label-face)
                         (eca-chat--tool-call-progress-info (plist-get content :progress))
                         " " status elapsed-time)
                 (eca-chat--tool-call-body
                  (eca-chat--content-table
                   `(("Tool" . ,name)
                     ("Server" . ,server)
                     ("Arguments" . ,args))))
                 nil
                 parent-tool-call-id)))
           (eca-chat--mark-tool-call-approval-resolved id)
           ;; Keep parent pending while sibling approvals remain pending
           (eca-chat--restore-parent-subagent-status parent-tool-call-id))))
      ("toolCalled"
       (if (eca-chat--task-tool-call-p content)
           (eca-chat--update-task-state content)
         (let* ((id (plist-get content :id))
                (details (plist-get content :details)))
           ;; Cleanup counters for this tool-call id to avoid unbounded growth
           (remhash id eca-chat--tool-call-prepare-counters)
           (remhash id eca-chat--tool-call-prepare-content-cache)
           ;; Stop elapsed-time tracking for this tool call
           (eca-chat--tool-call-elapsed-stop id)
           ;; Another client may have answered this ask_user question first,
           ;; resolving the tool call here; drop our now-stale prompt state.
           (eca-chat--dismiss-pending-question-for-tool-call id)
           ;; Cleanup subagent mapping only for top-level tool calls
           (when (and (not parent-tool-call-id)
                      (string= "subagent" (plist-get details :type)))
             (remhash (plist-get details :subagentChatId) eca-chat--subagent-chat-id->tool-call-id))
           ;; The job it started outlives it, which its label keeps telling.
           (when (plist-get details :background)
             (eca-chat--track-background-job session content parent-tool-call-id roots))
           (eca-chat--render-called-tool-call session content parent-tool-call-id roots)
           (when eca-chat-shrink-called-tools
             (eca-chat--expandable-content-toggle id t t)
             (eca-chat--ensure-prompt-visible))
           (eca-chat--mark-tool-call-approval-resolved id)
           ;; Keep parent pending while sibling approvals remain pending
           (eca-chat--restore-parent-subagent-status parent-tool-call-id))))
      ("toolCallRejected"
       (when (eca-chat--task-tool-call-p content)
         (eca-chat--update-task-state content))
       (unless (eca-chat--task-tool-call-p content)
         (let* ((name (plist-get content :name))
                (server (plist-get content :server))
                (label (or (plist-get content :summary)
                           (format "Rejected tool: %s__%s" server name)))
                (args (plist-get content :arguments))
                (details (plist-get content :details))
                (status (eca-chat--tool-call-status-symbol 'error))
                (id (plist-get content :id)))
           ;; Cleanup counters for this tool-call id
           (remhash id eca-chat--tool-call-prepare-counters)
           (remhash id eca-chat--tool-call-prepare-content-cache)
           ;; Another client may have cancelled this ask_user question first,
           ;; rejecting the tool call here; drop our now-stale prompt state.
           (eca-chat--dismiss-pending-question-for-tool-call id)
           ;; Cleanup subagent mapping only for top-level tool calls
           (when (and (not parent-tool-call-id)
                      (string= "subagent" (plist-get details :type)))
             (remhash (plist-get details :subagentChatId) eca-chat--subagent-chat-id->tool-call-id))
           (pcase (plist-get details :type)
             ("fileChange" (eca-chat--tool-call-file-change-details content label nil nil status tool-call-next-line-spacing roots parent-tool-call-id))
             ("shellCommand" (eca-chat--tool-call-shell-command-details content label nil nil status parent-tool-call-id))
             ("subagent" (eca-chat--tool-call-subagent-details id args label nil nil status parent-tool-call-id details))
             (_ (eca-chat--update-expandable-content
                 id
                 (eca-chat--tool-call-label-with-status
                  (propertize label 'font-lock-face 'eca-chat-mcp-tool-call-label-face)
                  status)
                 (eca-chat--tool-call-body
                  (eca-chat--content-table `(("Tool" . ,name)
                                             ("Server" . ,server)
                                             ("Arguments" . ,args))))
                 nil
                 parent-tool-call-id)))
           (eca-chat--mark-tool-call-approval-resolved id)
           ;; Keep parent pending while sibling approvals remain pending
           (eca-chat--restore-parent-subagent-status parent-tool-call-id))))
      ("progress"
       (unless parent-tool-call-id
         (pcase (plist-get content :state)
           ("running"
            (let ((text (or (plist-get content :text) "")))
              (unless (equal text eca-chat--progress-text)
                (setq eca-chat--progress-text text
                      eca-chat--progress-start-time (current-time))))
            (unless eca-chat--spinner-timer
              (eca-chat--spinner-start
               (lambda ()
                 (eca-chat--refresh-progress chat-buffer))))
            (eca-chat--refresh-progress chat-buffer))
           ("finished"
            (eca-chat--insert-turn-sources)
            (eca-chat--spinner-stop)
            (eca-chat--tool-call-elapsed-stop-all)
            (pcase eca-chat--chat-loading
              ('stopping
               ;; Stopped prompt confirmed — minimal cleanup, no trailing newline
               (when (timerp eca-chat--fontify-timer)
                 (cancel-timer eca-chat--fontify-timer)
                 (setq eca-chat--fontify-timer nil))
               ;; Region-scoped fontify: only the current turn needs
               ;; (re)fontification at end-of-stream; full-buffer
               ;; fontify is O(buffer size) and was the dominant
               ;; cost on long chats.
               (eca-chat--font-lock-ensure
                (or eca-chat--last-user-message-pos (point-min))
                (point-max))
               (eca-chat--refresh-copy-scopes)
               (eca-chat--set-chat-loading session nil)
               (eca-chat--refresh-progress chat-buffer)
               (eca-chat--send-steered-prompt session)
               (eca-chat--send-queued-prompt session)
               (run-hooks 'eca-chat-finished-hook))
              ('t
               ;; Normal completion
               ;; The next prompt adds the empty line.
               (unless (save-excursion
                         (goto-char (eca-chat--content-insertion-point))
                         (bolp))
                 (eca-chat--add-text-content "\n"))
               (when (timerp eca-chat--fontify-timer)
                 (cancel-timer eca-chat--fontify-timer)
                 (setq eca-chat--fontify-timer nil))
               ;; Final guaranteed fontify before table alignment so
               ;; the beautifier sees fully-fontified text.  Scoped
               ;; to the current turn so cost does not grow with
               ;; chat history; previous turns were already
               ;; fontified at their own end-of-stream.
               (eca-chat--font-lock-ensure
                (or eca-chat--last-user-message-pos (point-min))
                (point-max))
               (eca-chat--refresh-copy-scopes)
               ;; Table align/beautify default to scanning from
               ;; `eca-chat--last-user-message-pos' when called with
               ;; no argument, scoping work to the current turn.
               (eca-chat--align-tables)
               (eca-chat--beautify-tables)
               (eca-chat--set-chat-loading session nil)
               (eca-chat--refresh-progress chat-buffer)
               (eca-chat--send-steered-prompt session)
               (eca-chat--send-queued-prompt session)
               (run-hooks 'eca-chat-finished-hook))
              (_
               ;; Idempotent UI cleanup for a `finished' arriving while
               ;; `chat-loading' is nil — e.g. server-driven progress not
               ;; started via `eca-chat--send-prompt', or after the 10s
               ;; stopping safety-timer already cleared the flag.  We still
               ;; clear the visible spinner / progress text and stop the
               ;; elapsed timers, but intentionally skip the trailing
               ;; newline, fontify and queued/steered-prompt dispatch so a
               ;; duplicate `finished' (the case 19aa392 guarded against)
               ;; still cannot insert a second newline or re-trigger a
               ;; queued prompt.
               (eca-chat--refresh-progress chat-buffer)))))))
      ("usage"
       (progn
         (if parent-tool-call-id
             ;; Subagent usage — store and refresh the tool call label
             (let ((session-tokens (plist-get content :sessionTokens))
                   (context-limit (plist-get (plist-get content :limit) :context)))
               (puthash parent-tool-call-id
                        (list :session-tokens session-tokens :context-limit context-limit)
                        eca-chat--subagent-usage)
               (eca-chat--refresh-subagent-usage-label parent-tool-call-id))
           (setq-local eca-chat--message-input-tokens  (plist-get content :messageInputTokens))
           (setq-local eca-chat--message-output-tokens (plist-get content :messageOutputTokens))
           (setq-local eca-chat--message-output-tps    (plist-get content :messageOutputTps))
           (setq-local eca-chat--session-tokens        (plist-get content :sessionTokens))
           (setq-local eca-chat--session-limit-context (plist-get (plist-get content :limit) :context))
           (setq-local eca-chat--session-limit-output  (plist-get (plist-get content :limit) :output))
           (setq-local eca-chat--message-cost          (plist-get content :lastMessageCost))
           (setq-local eca-chat--session-cost          (plist-get content :sessionCost))
           (setq-local eca-chat--quota                 (plist-get content :quota))
           (setq-local eca-chat--session-auto-compact-percentage (plist-get content :autoCompactPercentage))
           (setq-local eca-chat--context-breakdown     (plist-get content :contextBreakdown)))
         (force-mode-line-update)))
      ("turnUsage"
       (unless parent-tool-call-id
         (eca-chat--insert-turn-usage content)))
      (_ nil))
    (when approval-acted-on?
      (eca-chat--move-on-from-approval))
    ;; A flag positioned earlier in the history does not end the
    ;; response being streamed below it.
    (unless (plist-get content :afterContentId)
      (eca-chat--mark-response-copy-break
       content-type parent-tool-call-id))))

(defun eca-chat-content-received (session params)
  "Handle the content received notification with PARAMS for SESSION."
  (with-demoted-errors "eca-chat-content-received-functions: %S"
    (run-hook-with-args 'eca-chat-content-received-functions session params))
  (let* ((chat-id (plist-get params :chatId))
         (parent-chat-id (plist-get params :parentChatId))
         (role (plist-get params :role))
         (content (plist-get params :content))
         (roots (eca--session-workspace-folders session)))
    (if parent-chat-id
        ;; Subagent content → route to parent chat buffer, nested under tool call
        (when-let* ((parent-buffer (eca-get (eca--session-chats session) parent-chat-id))
                    ((buffer-live-p parent-buffer)))
          (eca-chat--with-current-buffer parent-buffer
            (when-let* ((tool-call-id (gethash chat-id eca-chat--subagent-chat-id->tool-call-id)))
              ;; Preserve the user's point: streaming must not move the cursor.
              (eca-chat--with-point-preserved t
                (let ((tick (buffer-chars-modified-tick)))
                  (eca-chat--render-content session parent-buffer role content roots tool-call-id chat-id)
                  (eca-chat--protect-changed-turn tick))
                (eca-chat--maybe-notify-status-changed session content)
                (eca-chat--maybe-revert-changed-file content)
                (eca-chat--maybe-run-tool-call-functions session content)
                (eca-chat--track-tool-call session chat-id content)))))
      ;; Normal content
      (when-let* ((chat-buffer (eca-chat--get-chat-buffer session chat-id))
                  ((buffer-live-p chat-buffer)))
        (eca-chat--with-current-buffer chat-buffer
          ;; Buffered assistant text does not change the display.  Preserve
          ;; point and receiver bookkeeping, but leave layout checks to the
          ;; actual flush.  All other content keeps visibility maintenance.
          (eca-chat--with-point-preserved
              (not (and (equal role "assistant")
                        (equal (plist-get content :type) "text")
                        (stringp (plist-get content :text))
                        (eca-chat--stream-buffering-enabled-p)))
            (let ((tick (buffer-chars-modified-tick)))
              (eca-chat--render-content session chat-buffer role content roots)
              (eca-chat--protect-changed-turn tick))
            (eca-chat--maybe-notify-status-changed session content)
            (eca-chat--maybe-revert-changed-file content)
            (eca-chat--maybe-run-tool-call-functions session content)
            (eca-chat--track-tool-call session chat-id content)))))))

(defun eca-chat--render-history-contents (session chat-buffer contents)
  "Prepend CONTENTS above existing content in CHAT-BUFFER for SESSION.
CONTENTS is the list of `chat/history' items (each shaped like a
`chat/contentReceived' payload); they are rendered in order at the top
of the message area so older pages stack above newer ones.  Subagent
items (those carrying :parentChatId) are routed into their parent tool
call exactly as the streaming path does.

The live-turn positions `eca-chat--last-user-message-pos' and
`eca-chat--last-response-copy-start' are saved, restored and shifted by
the prepended size, so prepending older content keeps the scope used by
the streaming renderer; fontification and table styling are applied to the
prepended region explicitly.  Callers are expected to re-apply
`eca-chat--protect-non-prompt' afterwards."
  (eca-chat--with-current-buffer chat-buffer
    (let* ((roots (eca--session-workspace-folders session))
           (start (eca-chat--older-content-start))
           (m (copy-marker start t))
           (saved-last-user-pos eca-chat--last-user-message-pos)
           (saved-copy-start eca-chat--last-response-copy-start)
           (saved-copy-kind eca-chat--last-response-copy-kind))
      (unwind-protect
          (let ((eca-chat--insertion-point-override m)
                (eca-chat-stream-flush-interval nil))
            ;; The labels below are empty overlays: keep them on their blocks.
            (eca-chat--with-overlays-pushed-past start
              (seq-do
               (lambda (item)
                 (let ((role (plist-get item :role))
                       (content (plist-get item :content))
                       (parent-chat-id (plist-get item :parentChatId))
                       (item-chat-id (plist-get item :chatId)))
                   (if parent-chat-id
                       (when-let* ((tool-call-id (gethash item-chat-id eca-chat--subagent-chat-id->tool-call-id)))
                         (eca-chat--render-content session chat-buffer role content roots tool-call-id item-chat-id))
                     (eca-chat--render-content session chat-buffer role content roots))))
               contents)))
        (setq-local eca-chat--last-user-message-pos saved-last-user-pos)
        (setq-local eca-chat--last-response-copy-start saved-copy-start)
        (setq-local eca-chat--last-response-copy-kind saved-copy-kind)
        (let ((pos (marker-position m)))
          (eca-chat--with-overlays-pushed-past pos
            (eca-chat--ensure-empty-line-before pos)))
        ;; The last block of the page may stack with the one below.
        (eca-chat--expandable-restack-before (marker-position m))
        (let ((end (marker-position m)))
          (font-lock-ensure start end)
          (eca-chat--align-tables start)
          (eca-chat--beautify-tables start))
        ;; Last, as aligning the tables moves the content below too.
        (eca-chat--shift-saved-positions start (- (marker-position m) start))
        (set-marker m nil)))))

(defun eca-chat--apply-history-meta (meta)
  "Update buffer-local history pagination cursors from META plist."
  (when meta
    (setq-local eca-chat--history-before-cursor (plist-get meta :beforeCursor))
    (setq-local eca-chat--history-after-cursor (plist-get meta :afterCursor))
    (setq-local eca-chat--history-compaction-cursor (plist-get meta :compactionCursor))
    (setq-local eca-chat--history-total (plist-get meta :total))))

(defun eca-chat--refresh-load-older-control ()
  "Insert or remove the clickable \"Load older messages\" control.
Shown at the top of the buffer only when an older page is available
\(`eca-chat--history-before-cursor' is non-nil)."
  (let ((inhibit-read-only t)
        (size (buffer-size)))
    (save-excursion
      (when-let* ((region (eca-chat--load-older-control-region)))
        (delete-region (car region) (cdr region)))
      (when eca-chat--history-before-cursor
        (goto-char (point-min))
        ;; The first block of the chat must start after the control.
        (eca-chat--with-overlays-pushed-past (point)
          (let ((beg (point)))
            (eca-chat--insert
             (eca-buttonize
              eca-chat-mode-map
              (propertize "Load older messages"
                          'font-lock-face 'eca-chat-load-more-face)
              #'eca-chat-load-older-history)
             "\n")
            (put-text-property beg (point) 'eca-chat-load-older t)))))
    (eca-chat--shift-saved-positions (point-min) (- (buffer-size) size))))

(defun eca-chat-load-older-history ()
  "Load and prepend the previous (older) page of this chat's history."
  (interactive)
  (let ((session (eca-session))
        (buffer (current-buffer))
        (chat-id eca-chat--id))
    (cond
     ((not eca-chat--history-before-cursor)
      (message "No older messages to load."))
     (eca-chat--history-loading
      (message "Already loading older messages…"))
     (t
      (setq-local eca-chat--history-loading t)
      (eca-api-request-async
       session
       :method "chat/history"
       :params (append (list :chatId chat-id
                             :before eca-chat--history-before-cursor)
                       (when eca-chat-history-page-size
                         (list :limit eca-chat-history-page-size)))
       :success-callback
       (lambda (res)
         (when (buffer-live-p buffer)
           (eca-chat--with-current-buffer buffer
             (setq-local eca-chat--history-loading nil)
             (if-let* ((err (plist-get res :error)))
                 (if (string= (plist-get err :code) "cursor_expired")
                     (message "Chat history changed; reopen the chat to continue paging.")
                   (message "Failed to load older messages: %s" (plist-get err :message)))
               (progn
                 (eca-chat--render-history-contents session buffer (append (plist-get res :contents) nil))
                 (eca-chat--apply-history-meta (plist-get res :meta))
                 (eca-chat--refresh-load-older-control)
                 (eca-chat--protect-non-prompt))))))
       :error-callback
       (lambda (err)
         (when (buffer-live-p buffer)
           (eca-chat--with-current-buffer buffer
             (setq-local eca-chat--history-loading nil)
             (message "Failed to load older messages: %s" err)))))))))

(defun eca-chat-cleared (session params)
  "Clear chat for SESSION and PARAMS requested by server."
  (-let* ((chat-id (plist-get params :chatId))
          (messages? (plist-get params :messages))
          (chat-buffer (eca-chat--get-chat-buffer session chat-id)))
    (when (buffer-live-p chat-buffer)
      (eca-chat--with-current-buffer chat-buffer
        (when messages?
          (let ((new-prompt eca-chat--prompt-after-clear))
            (setq-local eca-chat--prompt-after-clear nil)
            (eca-chat--clear new-prompt)))))))

(defun eca-chat--last-user-message-id ()
  "Return the id of the last user message block, or nil."
  (let ((last-pos nil)
        (last-id nil))
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when-let* ((id (overlay-get ov 'eca-chat--user-message-id)))
        (let ((pos (overlay-start ov)))
          (when (or (null last-pos) (> pos last-pos))
            (setq last-pos pos
                  last-id id)))))
    last-id))

(defun eca-chat--shift-saved-positions (pos delta)
  "Move saved turn positions at or after POS by DELTA.
Needed after inserting text above them, as they are plain numbers."
  (when (and eca-chat--last-user-message-pos
             (>= eca-chat--last-user-message-pos pos))
    (setq-local eca-chat--last-user-message-pos
                (+ eca-chat--last-user-message-pos delta)))
  (when (and eca-chat--last-response-copy-start
             (>= eca-chat--last-response-copy-start pos))
    (setq-local eca-chat--last-response-copy-start
                (+ eca-chat--last-response-copy-start delta))))

(defun eca-chat--expandable-block-end (id)
  "Return the position just after the expandable block ID, or nil."
  (when-let* ((ov (eca-chat--get-expandable-content id)))
    (let* ((ov-content (overlay-get ov 'eca-chat--expandable-content-ov-content))
           (end (if ov-content (overlay-end ov-content) (overlay-end ov))))
      (if (eq (char-after end) ?\n) (1+ end) end))))

(defun eca-chat--delete-content-from (start)
  "Delete the chat content from START up to the prompt, with its blocks."
  (let ((end (eca-chat--content-insertion-point))
        (inhibit-read-only t))
    (when (< start end)
      (dolist (o (overlays-in start end))
        (when (and (>= (overlay-start o) start)
                   (<= (overlay-end o) end))
          (when-let* ((id (overlay-get o 'eca-chat--expandable-content-id)))
            (remhash id eca-chat-expandable--id->ov))
          (delete-overlay o)))
      (delete-region start end)
      (setq-local eca-chat--has-timeline-entries 'dirty))
    ;; Like `eca-chat--mark-header', point at the end of the last
    ;; user message, where its response starts.
    (setq-local eca-chat--last-user-message-pos
                (-some-> (eca-chat--last-user-message-id)
                  (eca-chat--expandable-block-end)))
    (setq-local eca-chat--last-response-copy-start nil)
    (setq-local eca-chat--last-response-copy-kind nil)))

(defun eca-chat--truncate-from (content-id)
  "Delete the block with CONTENT-ID and all chat content after it.
Return nil when CONTENT-ID is not rendered in the current buffer."
  (when-let* ((ov (eca-chat--get-expandable-content content-id)))
    ;; The blank line before the block is kept, so the next user
    ;; message reuses it instead of adding another.
    (eca-chat--delete-content-from (overlay-start ov))
    t))

(defun eca-chat--truncate-after (content-id)
  "Delete all chat content after the block with CONTENT-ID, keeping it.
That is the flag a chat was rolled back to.  Return nil when
CONTENT-ID is not rendered in the current buffer."
  (when-let* ((start (eca-chat--expandable-block-end content-id)))
    ;; The empty line closing the block is kept, so the next user
    ;; message reuses it instead of adding another.
    (eca-chat--delete-content-from start)
    t))

(defun eca-chat--reopen (session chat-id &optional prompt)
  "Re-render CHAT-ID for SESSION from the server via `chat/open'.
PROMPT, when non-nil, replaces the prompt field once it is rendered."
  (eca-api-request-async
   session
   :method "chat/open"
   :params (append (list :chatId chat-id)
                   (when eca-chat-history-page-size
                     (list :limit eca-chat-history-page-size)))
   :success-callback
   (lambda (res)
     (when-let* ((buffer (eca-chat--get-chat-buffer session chat-id))
                 ((buffer-live-p buffer)))
       (eca-chat--with-current-buffer buffer
         (eca-chat--apply-history-meta (plist-get res :meta))
         (eca-chat--refresh-load-older-control)
         (eca-chat--protect-non-prompt)
         (when prompt
           (eca-chat--set-prompt prompt)))))
   :error-callback
   (lambda (err)
     (eca-warn "Failed to refresh chat %s: %s" chat-id err))))

(defun eca-chat-truncated (session params)
  "Remove messages from the chat, for SESSION and PARAMS.
PARAMS tell the first removed message, `:contentId', removed with all
after it, or the last kept one, `:afterContentId', like the flag the
chat was rolled back to, all after it being removed.  When that
message is not rendered (e.g. on an unloaded history page), or none is
told, re-open the chat from the server instead."
  (let* ((chat-id (plist-get params :chatId))
         (content-id (plist-get params :contentId))
         (after-id (plist-get params :afterContentId))
         (chat-buffer (eca-chat--get-chat-buffer session chat-id)))
    (when (buffer-live-p chat-buffer)
      (eca-chat--with-current-buffer chat-buffer
        (eca-chat--stream-flush)
        (let ((new-prompt eca-chat--prompt-after-clear))
          (setq-local eca-chat--prompt-after-clear nil)
          ;; Looking up a nil id would match any overlay without one.
          (if (cond (after-id (eca-chat--truncate-after after-id))
                    (content-id (eca-chat--truncate-from content-id)))
              (when new-prompt
                (eca-chat--set-prompt new-prompt))
            (eca-chat--reopen session chat-id new-prompt)))))))

(defun eca-chat--legacy-open-config-p (chat-config)
  "Return non-nil if CHAT-CONFIG is a legacy unscoped chat/open update.
Such restore updates carry selection fields only, none of the
session-level ones (models, agents, welcomeMessage)."
  (and (or (plist-member chat-config :selectModel)
           (plist-member chat-config :selectVariant)
           (plist-member chat-config :selectTrust))
       (not (or (plist-member chat-config :models)
                (plist-member chat-config :agents)
                (plist-member chat-config :welcomeMessage)))))

(defun eca-chat--config-target-id (session chat-config chat-id)
  "Return the chat targeted by CHAT-CONFIG for SESSION and CHAT-ID.
When CHAT-ID is nil, recognize selection-only restore updates from
legacy servers while a `chat/open' request is pending."
  (or chat-id
      (when (and (eca--session-opening-chat-id session)
                 (eca-chat--legacy-open-config-p chat-config))
        (eca--session-opening-chat-id session))))

(defun eca-chat--apply-session-defaults (session chat-config)
  "Apply selection defaults from CHAT-CONFIG to SESSION."
  (when (plist-member chat-config :selectModel)
    (setf (eca--session-chat-default-model session)
          (plist-get chat-config :selectModel)))
  (when (plist-member chat-config :selectAgent)
    (setf (eca--session-chat-default-agent session)
          (plist-get chat-config :selectAgent)))
  (when (plist-member chat-config :selectVariant)
    (setf (eca--session-chat-default-variant session)
          (eca-chat--normalize-variant
           (plist-get chat-config :selectVariant))))
  (when (plist-member chat-config :selectTrust)
    (setf (eca--session-chat-default-trust session)
          (eq t (plist-get chat-config :selectTrust)))))

(defun eca-chat--apply-transcription (session transcription)
  "Store TRANSCRIPTION's providers, those that transcribe, in SESSION.
Every chat shows or hides its dictation button, as its model can now."
  (when (plist-member transcription :providers)
    (setf (eca--session-transcription-providers session)
          (append (plist-get transcription :providers) nil))
    (seq-doseq (chat-buffer (eca-vals (eca--session-chats session)))
      (when (buffer-live-p chat-buffer)
        (with-current-buffer chat-buffer
          (eca-chat--refresh-prompt-prefix))))))

(defun eca-chat--apply-per-chat-config (chat-config buffer)
  "Apply the per-chat fields of CHAT-CONFIG to BUFFER's local state.
Used by `eca-chat-config-updated' to drive a single chat's UI from
a `config/updated' broadcast."
  (with-current-buffer buffer
    (when (plist-member chat-config :variants)
      (setq-local eca-chat--available-variants
                  (append (plist-get chat-config :variants) nil)))
    (when (plist-member chat-config :selectModel)
      (setq-local eca-chat--selected-model
                  (plist-get chat-config :selectModel))
      ;; Dictation follows the model's provider.
      (eca-chat--refresh-prompt-prefix))
    (when (plist-member chat-config :selectAgent)
      (setq-local eca-chat--selected-agent
                  (plist-get chat-config :selectAgent)))
    (when (plist-member chat-config :selectVariant)
      (setq-local eca-chat--selected-variant
                  (eca-chat--normalize-variant
                   (plist-get chat-config :selectVariant))))
    ;; Server-driven trust restore on chat resume (eca #426): keep the
    ;; mode-line shield/flame indicator in sync with the persisted
    ;; per-chat trust state so it matches the server's auto-approval
    ;; behavior for subsequent tool calls.
    (when (plist-member chat-config :selectTrust)
      (setq-local eca-chat--selected-trust
                  (eq t (plist-get chat-config :selectTrust))))
    (force-mode-line-update)))

(defun eca-chat--apply-selection-snapshot (selection buffer)
  "Apply atomic chat/open SELECTION fields to BUFFER."
  (when (and selection (buffer-live-p buffer))
    (let (chat-config)
      (dolist (mapping '((:model . :selectModel)
                         (:agent . :selectAgent)
                         (:variant . :selectVariant)
                         (:variants . :variants)
                         (:trust . :selectTrust)))
        (when (plist-member selection (car mapping))
          (setq chat-config
                (plist-put chat-config
                           (cdr mapping)
                           (plist-get selection (car mapping))))))
      (when chat-config
        (eca-chat--apply-per-chat-config chat-config buffer)))))

(defun eca-chat-config-updated (session chat-config &optional chat-id)
  "Update chat based on CHAT-CONFIG for SESSION and optional CHAT-ID.

Session-level fields (welcomeMessage, models, agents, transcription)
are always applied to the session record.  Variants and per-chat fields
\(selectModel, selectAgent, selectVariant, selectTrust) are scoped by
CHAT-ID:

- when CHAT-ID is present the per-chat fields apply only to that
  chat's buffer (eca-emacs#231 - prevents one chat's model change
  from leaking into other chats);

- while a legacy `chat/open' request is pending, an unscoped
  selection-only restore update applies to the opening chat;

- otherwise, when CHAT-ID is absent the legacy session-wide path is
  used.  This path is still needed for the initial `config/updated'
  after `initialize', which pushes session defaults to all chats."
  (let ((target-chat-id
         (eca-chat--config-target-id session chat-config chat-id)))
    (-some->> (plist-get chat-config :welcomeMessage)
      (setf (eca--session-chat-welcome-message session)))
    (-some->> (plist-get chat-config :models)
      (setf (eca--session-models session)))
    (-some->> (plist-get chat-config :agents)
      (setf (eca--session-chat-agents session)))
    (-some->> (plist-get chat-config :transcription)
      (eca-chat--apply-transcription session))
    (unless target-chat-id
      (eca-chat--apply-session-defaults session chat-config)
      (when (plist-member chat-config :variants)
        (setf (eca--session-chat-variants session)
              (append (plist-get chat-config :variants) nil))))
    (if target-chat-id
        (when-let* ((chat-buffer
                     (eca-get (eca--session-chats session) target-chat-id))
                    ((buffer-live-p chat-buffer)))
          (eca-chat--apply-per-chat-config chat-config chat-buffer))
      (seq-doseq (chat-buffer (eca-vals (eca--session-chats session)))
        (when (buffer-live-p chat-buffer)
          (eca-chat--apply-per-chat-config chat-config chat-buffer))))))

(defun eca-chat--initialize-selection-state (session)
  "Initialize the current chat's selection state from SESSION."
  (setq-local eca-chat--selected-agent
              (eca--session-chat-default-agent session))
  (setq-local eca-chat--selected-model
              (eca--session-chat-default-model session))
  (setq-local eca-chat--selected-variant
              (eca--session-chat-default-variant session))
  (setq-local eca-chat--available-variants
              (copy-sequence (eca--session-chat-variants session)))
  (setq-local eca-chat--selected-trust
              (eca--session-chat-default-trust session))
  ;; Dictation follows the model's provider.
  (eca-chat--refresh-prompt-prefix))

(defun eca-chat-deleted (session params)
  "Handle chat deleted notification for SESSION with PARAMS.
Switches any window showing the deleted chat to a sibling chat
before removing it (so a dedicated chat window keeps showing a
chat), and marks it closed so the `kill-buffer' hook skips its
own cleanup."
  (let* ((chat-id (plist-get params :chatId))
         (chat-buffer (eca-get (eca--session-chats session) chat-id)))
    (when chat-buffer
      (when (buffer-live-p chat-buffer)
        (eca-chat--switch-windows-to-sibling session chat-buffer)
        (with-current-buffer chat-buffer
          (eca-chat--stream-flush)
          (setq-local eca-chat--closed t)))
      (setf (eca--session-chats session)
            (eca-dissoc (eca--session-chats session) chat-id))
      (eca-chat--invalidate-tab-line-cache session)
      (when (buffer-live-p chat-buffer)
        (kill-buffer chat-buffer))
      (eca-chat--notify-status-changed session))
    (with-demoted-errors "eca-chat-deleted-functions: %S"
      (run-hook-with-args 'eca-chat-deleted-functions session chat-id))))

(defun eca-chat-opened (session params)
  "Handle chat/opened notification for SESSION with PARAMS.
Idempotent: if the chat-id is already known on the client side
\(e.g. a client-initiated chat where the client minted the id and
the server is just announcing the new chat to other observers\),
update the title and return without creating a duplicate buffer.
Otherwise, creates a new chat buffer for a server-initiated chat
\(e.g. /fork or replay via chat/open\) and registers it under the
real chat-id so subsequent `chat/contentReceived' notifications
render into it.  A :history plist in PARAMS means only the newest
page follows, so the load-older control is shown.

A registered buffer marked `eca-chat--closed' (left behind by
`eca-chat-exit' on restart) is treated as stale, not reused, so a
resumed chat gets a fresh writable buffer."
  (let* ((chat-id (plist-get params :chatId))
         (title (plist-get params :title))
         (existing (eca-get (eca--session-chats session) chat-id)))
    (cond
     ((and existing (buffer-live-p existing)
           (not (buffer-local-value 'eca-chat--closed existing)))
      ;; Already known: propagate title (if any) but do not duplicate.
      (when title
        (with-current-buffer existing
          (setq-local eca-chat--title title)))
      (eca-chat--invalidate-tab-line-cache session)
      (eca-chat--force-tab-line-update)
      (eca-chat--notify-status-changed session))
     (t
      ;; Any live buffer reaching here is a stale closed one; kill it so
      ;; it doesn't linger as an orphan `:closed' buffer.
      (when (and existing (buffer-live-p existing))
        (kill-buffer existing))
      (cl-incf eca-chat--new-chat-id)
      (let ((new-buffer (eca-chat--create-buffer session)))
        (with-current-buffer new-buffer
          (let ((eca--chat-init-session session)
                (eca--chat-init-skip-welcome t))
            (eca-chat-mode))
          (setq-local eca-chat--id chat-id)
          (setq-local eca-chat--title title)
          (eca-chat--initialize-selection-state session)
          ;; Server-created chats (forks) may stream only their newest
          ;; page; show the control to load the older ones.
          (when-let* ((history (plist-get params :history)))
            (eca-chat--apply-history-meta history)
            (eca-chat--refresh-load-older-control)))
        (setf (eca--session-chats session)
              (eca-assoc (eca--session-chats session) chat-id new-buffer))
        (eca-chat--invalidate-tab-line-cache session)
        (eca-chat--force-tab-line-update)
        (eca-chat--notify-status-changed session))))))

(defun eca-chat-ensure-chat-buffer (session chat-id)
  "Ensure a registered chat buffer for CHAT-ID exists in SESSION.
Creates a background buffer without displaying it when missing,
reusing the idempotent `chat/opened' path.  Returns the buffer."
  (eca-chat-opened session (list :chatId chat-id))
  (eca-chat--get-chat-buffer session chat-id))

(defun eca-chat-status-changed (session params)
  "Handle chat status changed notification for SESSION with PARAMS.
Synthesizes progress content-received events to update the
spinner.  Subagent chats (which have no dedicated buffer) are
silently ignored."
  (let* ((chat-id (plist-get params :chatId))
         (status (plist-get params :status))
         (chat-buffer (eca-get (eca--session-chats session) chat-id)))
    (when (and chat-buffer (buffer-live-p chat-buffer))
      (eca-chat--with-current-buffer chat-buffer
        (pcase status
          ("running"
           (eca-chat--set-chat-loading session t)
           (eca-chat-content-received session
                                      (list :chatId chat-id :role "system"
                                            :content (list :type "progress" :state "running" :text "Running..."))))
          ("idle"
           (eca-chat-content-received session
                                      (list :chatId chat-id :role "system"
                                            :content (list :type "progress" :state "finished")))))))))

;;; Ask question

(defun eca-chat-handle-ask-question (session request params)
  "Handle chat/askQuestion REQUEST for SESSION with PARAMS.
Renders the question in the chat buffer and switches the prompt
to answer mode.  Several questions can be pending at once, e.g.
from parallel `ask_user' tool calls, each answered on its own.
Returns :async — the response is sent later when the user answers
or cancels."
  (let* ((chat-id (plist-get params :chatId))
         (text (plist-get params :question))
         ;; Guard against a non-sequence `:options` (e.g. a malformed
         ;; string from a misbehaving server): `append' on a string would
         ;; split it into character integers that render as random numbers.
         (options (let ((raw (plist-get params :options)))
                    (when (or (listp raw) (vectorp raw))
                      (append raw nil))))
         (tool-call-id (plist-get params :toolCallId))
         (chat-buffer (eca-chat--get-chat-buffer session chat-id)))
    (if (and chat-buffer (buffer-live-p chat-buffer))
        (progn
          (eca-chat--with-current-buffer chat-buffer
            ;; The buttons rendered below answer this very question, so
            ;; answering one never settles another pending question.
            (let ((question (list :session session :request request
                                  :question text :options options
                                  :tool-call-id tool-call-id
                                  :allow-freeform (plist-get params :allowFreeform)
                                  :block-ov nil)))
              (if tool-call-id
                  (progn
                    (eca-chat--update-expandable-content
                     tool-call-id
                     (propertize (concat "Q: " text)
                                 'font-lock-face 'eca-chat-question-face)
                     (eca-chat--build-question-options-content question))
                    (eca-chat--expandable-content-toggle tool-call-id t nil))
                (plist-put question :block-ov
                           (eca-chat--render-ask-question-standalone question)))
              (setq eca-chat--pending-questions
                    (append eca-chat--pending-questions (list question)))
              (eca-chat--refresh-question-prompt-prefix)
              ;; A pending question keeps the turn active server-side, so
              ;; surface the stop affordance even if the chat reports idle.
              (eca-chat--refresh-transient-area)
              (eca-chat--notify-status-changed session)))
          :async)
      (list :answer nil :cancelled t))))

(defun eca-chat--normalize-question-option (opt)
  "Return a cons (LABEL . DESCRIPTION) for question OPT.
OPT may be a plist with :label/:description or a plain string.  LABEL is
always a non-nil string so option rendering never fails on bad data."
  (let* ((label (cond ((stringp opt) opt)
                      ((listp opt) (plist-get opt :label))))
         (desc (and (listp opt) (plist-get opt :description))))
    (cons (if (stringp label) label (format "%s" (or label opt)))
          (and (stringp desc) desc))))

(defun eca-chat--question-button (text action)
  "Return a button with TEXT calling ACTION.
ACTION settles a question, returning non-nil when it did.  Point then
moves on to the next pending question, so questions asked in parallel
can be answered in a row."
  (eca-buttonize eca-chat-mode-map
                 text
                 (lambda ()
                   (when (funcall action)
                     (eca-chat--goto-next-question)))))

(defun eca-chat--build-question-options-content (question)
  "Build expandable block content with QUESTION options and a cancel button."
  (concat
   (mapconcat
    (lambda (opt)
      (let* ((ld (eca-chat--normalize-question-option opt))
             (label (car ld))
             (desc (cdr ld))
             (btn (eca-chat--question-button
                   (propertize label 'font-lock-face 'eca-chat-question-option-face)
                   (lambda ()
                     (eca-chat--answer-question question label)))))
        (concat btn
                (when desc
                  (concat "  " (propertize desc 'font-lock-face 'eca-chat-question-description-face)))
                "\n")))
    (plist-get question :options)
    "")
   (eca-chat--question-button
    (propertize "Cancel" 'font-lock-face '(error :underline t))
    (lambda () (eca-chat--cancel-question question)))
   "\n"))

(defun eca-chat--render-ask-question-standalone (question)
  "Insert a standalone block for QUESTION and return its overlay.
Used as fallback when no toolCallId is available."
  (save-excursion
    (goto-char (eca-chat--content-insertion-point))
    (eca-chat--insert
     (concat "\n"
             (propertize (concat "Q: " (plist-get question :question))
                         'font-lock-face 'eca-chat-question-face)
             "\n"))
    (let ((block-start (point))
          (options (plist-get question :options)))
      (eca-chat--insert
       (concat
        (when options
          (concat
           "\n"
           (mapconcat
            (lambda (opt)
              (let* ((ld (eca-chat--normalize-question-option opt))
                     (label (car ld))
                     (desc (cdr ld))
                     (btn (eca-chat--question-button
                           (propertize label 'font-lock-face 'eca-chat-question-option-face)
                           (lambda ()
                             (eca-chat--answer-question question label)))))
                (concat "  " btn
                        (when desc
                          (concat "  " (propertize desc 'font-lock-face 'eca-chat-question-description-face)))
                        "\n")))
            options
            "")))
        "\n  "
        (eca-chat--question-button
         (propertize "Cancel" 'font-lock-face '(error :underline t))
         (lambda () (eca-chat--cancel-question question)))
        "\n\n"))
      (make-overlay block-start (point)))))

(defun eca-chat--collapse-question-block (question text)
  "Replace the standalone block of QUESTION with TEXT."
  (when-let* ((ov (plist-get question :block-ov))
              ((overlay-buffer ov)))
    (let ((start (overlay-start ov))
          (end (overlay-end ov))
          (inhibit-read-only t))
      (delete-overlay ov)
      (save-excursion
        (goto-char start)
        (delete-region start end)
        (eca-chat--insert text)))))

(defun eca-chat--settle-question (question result response)
  "Settle pending QUESTION, showing RESULT and sending RESPONSE.
RESULT replaces the question options in the chat.  Return non-nil
when QUESTION was pending, nil when it was already settled."
  (when (memq question eca-chat--pending-questions)
    (let ((session (plist-get question :session)))
      (setq eca-chat--pending-questions
            (remq question eca-chat--pending-questions))
      (eca-chat--allow-write
       (if-let* ((tool-call-id (plist-get question :tool-call-id)))
           (eca-chat--update-expandable-content
            tool-call-id nil (concat result "\n"))
         (eca-chat--collapse-question-block question (concat result "\n\n")))
       (eca-chat--refresh-question-prompt-prefix)
       (eca-chat--refresh-transient-area))
      (eca-api-send-request-response
       session (plist-get question :request) response)
      (eca-chat--notify-status-changed session)
      t)))

(defun eca-chat--answer-question (question answer)
  "Send ANSWER for pending QUESTION.
Clear the prompt, moving point there, once no question is left.
Return non-nil when QUESTION was still pending."
  (when (eca-chat--settle-question
         question
         (propertize (concat "→ " answer)
                     'font-lock-face 'eca-chat-question-option-face)
         (list :answer answer :cancelled :json-false))
    (unless eca-chat--pending-questions
      (eca-chat--allow-write
       (eca-chat--set-prompt "")))
    t))

(defun eca-chat--cancel-question (question)
  "Cancel pending QUESTION.
Return non-nil when QUESTION was still pending."
  (eca-chat--settle-question
   question
   (propertize "✗ Cancelled" 'font-lock-face 'font-lock-comment-face)
   (list :answer nil :cancelled t)))

(defun eca-chat--question-bounds (question)
  "Return (START . END) of the block of QUESTION in the chat, or nil."
  (when-let* ((ov (if-let* ((id (plist-get question :tool-call-id)))
                      (eca-chat--get-expandable-content id)
                    (plist-get question :block-ov)))
              ((overlay-buffer ov)))
    (cons (overlay-start ov)
          (overlay-end (or (overlay-get ov 'eca-chat--expandable-content-ov-content)
                           ov)))))

(defun eca-chat--pending-questions-top-down ()
  "Return the pending questions in the order they show in the chat."
  (sort (copy-sequence eca-chat--pending-questions)
        (-on #'< (lambda (question)
                   (or (car (eca-chat--question-bounds question))
                       most-positive-fixnum)))))

(defun eca-chat--freeform-question ()
  "Return the pending question that prompt text answers, or nil.
That is the topmost one accepting a freeform answer."
  (-first (lambda (question) (plist-get question :allow-freeform))
          (eca-chat--pending-questions-top-down)))

(defun eca-chat--goto-next-question ()
  "Move point onto the options of the topmost pending question, if any."
  (when-let* ((question (car (eca-chat--pending-questions-top-down)))
              (bounds (eca-chat--question-bounds question)))
    (goto-char (or (text-property-not-all (car bounds) (cdr bounds)
                                          'eca-button-on-action nil)
                   (car bounds)))))

(defun eca-chat--dismiss-pending-question-for-tool-call (tool-call-id)
  "Dismiss the pending question belonging to TOOL-CALL-ID, if any.
Used when another client answers the same `ask_user' question first, so
the server resolves the tool call out from under us.  The tool output is
rendered by the caller; here we only drop the local question state and
refresh the prompt so this client does not stay stuck in answer mode."
  (when-let* ((question (and tool-call-id
                             (-first (lambda (q)
                                       (equal tool-call-id
                                              (plist-get q :tool-call-id)))
                                     eca-chat--pending-questions))))
    (setq eca-chat--pending-questions
          (remq question eca-chat--pending-questions))
    (eca-chat--refresh-question-prompt-prefix)
    (eca-chat--refresh-transient-area)
    (eca-chat--notify-status-changed (ignore-errors (eca-session)))))

(defun eca-chat--refresh-question-prompt-prefix ()
  "Show the question prompt prefix while prompt text answers a question."
  (eca-chat--set-question-prompt-prefix
   (-any? (lambda (question) (plist-get question :allow-freeform))
          eca-chat--pending-questions)))

(defun eca-chat--set-question-prompt-prefix (active)
  "Toggle the prompt prefix for question mode.
When ACTIVE is non-nil, show the question prefix; otherwise restore normal."
  (setq-local eca-chat--prompt-answers-question active)
  (eca-chat--refresh-prompt-prefix))

(defun eca-chat-open (session)
  "Open or create dedicated eca chat window for SESSION."
  (eca-assert-session-running session)
  (unless (buffer-live-p (eca-chat--get-last-buffer session))
    (eca-chat--create-buffer session))
  (eca-chat--with-current-buffer (eca-chat--get-last-buffer session)
    (unless (derived-mode-p 'eca-chat-mode)
      (let ((eca--chat-init-session session))
        (eca-chat-mode))
      ;; Generate the chat-id eagerly so every chat/* request (including
      ;; the very first chat/prompt) carries a real id.  The server
      ;; treats a previously-unknown id as a new empty chat.
      (setq-local eca-chat--id (eca-uuid))
      (eca-chat--initialize-selection-state session)
      (eca-chat--track-cursor-position-schedule)
      (when eca-chat-auto-add-cursor
        (eca-chat--add-context (list :type "cursor")))
      (when eca-chat-auto-add-repomap
        (eca-chat--add-context (list :type "repoMap"))))
    (unless (member (current-buffer) (eca-vals (eca--session-chats session)))
      (cl-assert eca-chat--id nil "eca-chat--id must be set before registering buffer")
      (setf (eca--session-chats session)
            (eca-assoc (eca--session-chats session) eca-chat--id (current-buffer)))
      (eca-chat--invalidate-tab-line-cache session)
      (eca-chat--notify-status-changed session))
    (if (window-live-p (get-buffer-window (buffer-name)))
        (eca-chat--select-window)
      (eca-chat--pop-window))
    (eca-chat--clear-unread session)
    (unless (eca--session-last-chat-buffer session)
      (setf (eca--session-last-chat-buffer session) (current-buffer))))
  (eca-chat--track-cursor))

(defun eca-chat-exit (session)
  "Exit the ECA chat for SESSION."
  ;; Cancel the global repeating idle timer that tracks cursor position.
  (when (timerp eca-chat--cursor-context-timer)
    (cancel-timer eca-chat--cursor-context-timer)
    (setq eca-chat--cursor-context-timer nil))
  ;; Remove the global window-size-change handler registered by eca-chat-mode.
  (remove-hook 'window-size-change-functions #'eca-chat--on-window-size-change)
  ;; Closed chat buffers can keep SESSION reachable through buffer-local state.
  (eca-chat--invalidate-tab-line-cache session)
  (mapcar (lambda (title+buffer)
            (let ((chat-buffer (cdr title+buffer)))
              (when (buffer-live-p chat-buffer)
                (eca-chat--with-current-buffer chat-buffer
                  (eca-chat--stream-flush)
                  ;; Cancel all timers if chat was still loading/stopping.
                  (eca-chat--spinner-stop)
                  (eca-chat--tool-call-elapsed-stop-all)
                  ;; The server telling of its jobs is gone.
                  (eca-chat--background-job-timer-stop)
                  (when eca-chat--modeline-timer
                    (cancel-timer eca-chat--modeline-timer)
                    (setq-local eca-chat--modeline-timer nil))
                  (when eca-chat--stopping-safety-timer
                    (cancel-timer eca-chat--stopping-safety-timer)
                    (setq-local eca-chat--stopping-safety-timer nil))
                  (setq eca-chat--closed t)
                  (force-mode-line-update)
                  (goto-char (point-max))
                  (rename-buffer (concat (buffer-name) ":closed") t)
                  ;; Keep only the most recently closed chat buffer; kill older ones.
                  (let ((current (current-buffer)))
                    (dolist (b (buffer-list))
                      (when (and (not (eq b current))
                                 (string-match-p "^<eca-chat:.*>:closed$" (buffer-name b)))
                        (kill-buffer b))))
                  (when-let* ((window (get-buffer-window chat-buffer)))
                    (quit-window nil window))))))
          (eca--session-chats session)))

;;;###autoload
(defun eca-chat-clear ()
  "Clear the eca chat messages history on server and visually."
  (interactive)
  (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
    (when eca-chat--id
      (eca-api-request-sync (eca-session)
                            :method "chat/clear"
                            :params (list :chatId eca-chat--id :messages t)))
    (eca-chat--clear)))

;;;###autoload
(defun eca-chat-select-model ()
  "Select which model to use in the active chat."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (when eca-chat-custom-model
      (error (eca-error
              "The eca-chat-custom-model variable is already set: %s"
              eca-chat-custom-model)))
    (when-let* ((model (completing-read
                        "Select a model: "
                        (append (eca--session-models session) nil)
                        nil t))
                (target (eca-chat--get-active-buffer session)))
      (let ((chat-id (buffer-local-value 'eca-chat--id target))
            (variant (with-current-buffer target
                       (eca-chat--variant))))
        (eca-chat--with-current-buffer target
          (setq-local eca-chat--selected-model model)
          ;; Dictation follows the model's provider.
          (eca-chat--refresh-prompt-prefix))
        (setf (eca--session-chat-default-model session) model)
        (eca-api-notify session
                        :method "chat/selectedModelChanged"
                        :params (append (list :model model)
                                        (when variant
                                          (list :variant variant))
                                        (when chat-id
                                          (list :chatId chat-id))))
        (eca-chat--notify-status-changed session)))))

;;;###autoload
(defun eca-chat-select-variant ()
  "Select which variant to use in the active chat."
  (interactive)
  (let* ((session (eca-session))
         (target (and session
                      (eca-chat--get-active-buffer session))))
    (eca-assert-session-running session)
    (unless (buffer-live-p target)
      (user-error "No active chat"))
    (let* ((variants
            (with-current-buffer target
              (if (local-variable-p 'eca-chat--available-variants)
                  (copy-sequence eca-chat--available-variants)
                (append (eca--session-chat-variants session) nil))))
           (candidates (cons "-" (sort variants #'string-lessp)))
           (table (lambda (string pred action)
                    (if (eq action 'metadata)
                        `(metadata
                          (display-sort-function . ,#'identity)
                          (cycle-sort-function . ,#'identity))
                      (complete-with-action action candidates string pred)))))
      (when-let* ((variant (completing-read
                            "Select a variant: " table nil t)))
        (let ((normalized-variant
               (eca-chat--normalize-variant variant)))
          (eca-chat--with-current-buffer target
            (setq-local eca-chat--selected-variant normalized-variant))
          (setf (eca--session-chat-default-variant session)
                normalized-variant)
          (eca-chat--notify-status-changed session))))))

;;;###autoload
(defun eca-chat-select-agent ()
  "Select which chat agent to use in the active chat."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (when-let* ((agent (completing-read
                        "Select an agent: "
                        (append (eca--session-chat-agents session) nil)
                        nil t))
                (target (eca-chat--get-active-buffer session)))
      (eca-chat--set-agent session agent target))))

;;;###autoload
(defun eca-chat-cycle-agent ()
  "Cycle between chat agents in the active chat."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (let ((target (eca-chat--get-active-buffer session))
          (all-agents (append (eca--session-chat-agents session) nil)))
      (unless all-agents
        (user-error "No chat agents are available"))
      (unless (buffer-live-p target)
        (user-error "No active chat"))
      (let* ((current-agent
              (with-current-buffer target
                (eca-chat--agent)))
             (current-agent-index
              (seq-position all-agents current-agent))
             (next-agent
              (if current-agent-index
                  (or (nth (1+ current-agent-index) all-agents)
                      (car all-agents))
                (car all-agents))))
        (eca-chat--set-agent session next-agent target)))))

;;;###autoload
(defun eca-chat-add-flag ()
  "Add a named flag to the current chat.
Place it after the nearest message block at or before point.
A flag cannot mark another flag."
  (interactive)
  (eca-assert-session-running (eca-session))
  (when (get-char-property (point) 'eca-chat--flag-bar)
    (user-error "Cannot flag another flag"))
  (let ((nearest-id nil)
        (nearest-pos -1))
    (dolist (ov (overlays-in (point-min) (1+ (point))))
      (when-let* ((id (overlay-get ov 'eca-chat--expandable-content-id))
                  (pos (overlay-start ov)))
        (when (and (> pos nearest-pos)
                   (not (overlay-get ov 'eca-chat--flag-text)))
          (setq nearest-id id nearest-pos pos))))
    (if nearest-id
        (eca-chat--add-flag (eca-session) nearest-id)
      (message "No message found before point"))))

;;;###autoload
(defun eca-chat-toggle-trust ()
  "Toggle trust mode (auto-accept all tool call).
Sends chat/update to server so trust applies immediately to the next tool call."
  (interactive)
  (let ((new-value (not (eca-chat--trust))))
    (eca-chat--set-trust (eca-session) new-value (current-buffer))
    (when eca-chat--id
      (eca-api-request-sync (eca-session)
                            :method "chat/update"
                            :params (list :chatId eca-chat--id
                                          :trust (if new-value t :json-false))))
    (eca-info (if new-value
                  "Enabled trust-mode (Auto accept tool calls)"
                "Disabled trust-mode (Auto accept tool calls)"))))

(defun eca-chat--approval-buttons (prop)
  "Return (ID . ACTION) of each approval button with text property PROP.
Scans the current buffer in order; ID is the button's tool call id and
ACTION its callback."
  (save-excursion
    (goto-char (point-min))
    (let (buttons match)
      (while (setq match (text-property-search-forward prop t t))
        (let ((beg (prop-match-beginning match)))
          (when-let* ((action (get-text-property beg 'eca-button-on-action)))
            (push (cons (get-text-property beg 'eca-tool-call-id) action)
                  buttons))))
      (cl-remove-duplicates (nreverse buttons) :key #'cdr :test #'eq))))

(defun eca-chat--accept-pending-batch (prop save)
  "Accept the pending tool call batch of the active chat.
Press every approval button with text property PROP, then approve the
other tool calls still awaiting approval as each asks for it, passing
SAVE as the `chat/toolCallApprove' :save value when non-nil."
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (eca-chat--with-current-buffer (eca-chat--get-active-buffer session)
      (let* ((buttons (eca-chat--approval-buttons prop))
             (queued (seq-difference eca-chat--awaiting-tool-call-ids
                                     (mapcar #'car buttons))))
        (setq-local eca-chat--accept-batch
                    (and queued (list :save save :ids queued)))
        (mapc (lambda (button) (funcall (cdr button))) buttons)
        (eca-info "Accepted %d pending tool call(s)%s"
                  (length buttons)
                  (if queued
                      (format "; auto-accepting %d more in this batch"
                              (length queued))
                    ""))))))

;;;###autoload
(defun eca-chat-tool-call-accept-all ()
  "Accept all pending approval tool calls of the current batch in chat.
Accept every tool call waiting for approval, then accept the other tool
calls of the batch as the server asks about them, one by one.  Tool
calls of later batches ask as usual; `ask_user' is never accepted."
  (interactive)
  (eca-chat--accept-pending-batch 'eca-tool-call-pending-approval-accept nil))

;;;###autoload
(defun eca-chat-tool-call-accept-all-and-remember ()
  "Accept all pending approval tool calls of the batch, remembering them.
Like `eca-chat-tool-call-accept-all', but each approval is remembered
for the session."
  (interactive)
  (eca-chat--accept-pending-batch
   'eca-tool-call-pending-approval-accept-and-remember "session"))

(defun eca-chat--press-first-button (prop)
  "Run the action of the first button of the buffer with property PROP."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward prop t t))
                (action (get-text-property (prop-match-beginning match)
                                           'eca-button-on-action)))
      (funcall action))))

;;;###autoload
(defun eca-chat-tool-call-accept-next ()
  "Search the next pending approval tool call in the buffer and approve it.
Starting from the beginning of the buffer."
  (interactive)
  (eca-assert-session-running (eca-session))
  (eca-chat--with-current-buffer (eca-chat--get-active-buffer (eca-session))
    (eca-chat--press-first-button 'eca-tool-call-pending-approval-accept)))

;;;###autoload
(defun eca-chat-tool-call-reject-next ()
  "Search the next pending approval tool call in the buffer and reject it.
Starting from the beginning of the buffer."
  (interactive)
  (eca-assert-session-running (eca-session))
  (eca-chat--with-current-buffer (eca-chat--get-active-buffer (eca-session))
    (eca-chat--press-first-button 'eca-tool-call-pending-approval-reject)))

;;;###autoload
(defun eca-chat-reset ()
  "Kill the current chat buffer, keeping the chat on the server.
Switch to the previous chat when the session has others, or start
a fresh chat when this was the only one.  The killed chat stays
resumable; delete it explicitly with `eca-chat-delete'."
  (interactive)
  (let* ((session (eca-session))
         (buffer (eca-chat--get-last-buffer session)))
    (eca-assert-session-running session)
    (when (and (buffer-live-p buffer)
               (buffer-local-value 'eca-chat--id buffer))
      (with-current-buffer buffer
        (eca-chat--stream-flush))
      (let ((sibling (eca-chat--sibling-chat-buffer session buffer)))
        ;; nil when the user cancelled the kill: the chat is still there.
        (when (kill-buffer buffer)
          (unless sibling
            (eca-chat--new-chat session)))))))

;;;###autoload
(defun eca-chat-go-to-prev-user-message ()
  "Go to the previous user message from point."
  (interactive)
  (eca-assert-session-running (eca-session))
  (eca-chat--go-to-overlay 'eca-chat--user-message-id (point-min) (point) nil))

;;;###autoload
(defun eca-chat-go-to-next-user-message ()
  "Go to the next user message from point.
If there is no next user message, go to the chat prompt line."
  (interactive)
  (eca-assert-session-running (eca-session))
  (unless (eca-chat--go-to-overlay 'eca-chat--user-message-id (1+ (point)) (point-max) t)
    (goto-char (eca-chat--prompt-field-start-point))))

;;;###autoload
(defun eca-chat-go-to-prev-expandable-block ()
  "Go to the previous expandable block from point."
  (interactive)
  (eca-assert-session-running (eca-session))
  (eca-chat--go-to-overlay 'eca-chat--expandable-content-id (point-min) (point) nil))

;;;###autoload
(defun eca-chat-go-to-next-expandable-block ()
  "Go to the next expandable block from point."
  (interactive)
  (eca-assert-session-running (eca-session))
  (eca-chat--go-to-overlay 'eca-chat--expandable-content-id (1+ (point)) (point-max) t))

(defun eca-chat--session-chats-oldest-first (session)
  "Return SESSION's chat buffers ordered oldest-first."
  (nreverse (eca-vals (eca--session-chats session))))

(defun eca-chat--rotate-after (items pos)
  "Return ITEMS rotated to start right after position POS.
The element at POS is moved to the end so it is visited last.
When POS is nil, return ITEMS unchanged."
  (if pos
      (append (nthcdr (1+ pos) items)
              (cl-subseq items 0 (1+ pos)))
    items))

;;;###autoload
(defun eca-chat-go-to-next-attention-in-project ()
  "Go to the next chat of the current project needing attention.
A chat needs attention when it is waiting on you: a tool call
pending approval or an unanswered question.  Cycles through the
current session's chats, wrapping around, so repeated invocations
visit every chat that is waiting."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (let* ((chats (eca-chat--session-chats-oldest-first session))
           ;; Start searching after the current chat (wrapping) so each
           ;; call advances instead of re-selecting the current one.
           (ordered (eca-chat--rotate-after chats
                                            (cl-position (current-buffer)
                                                         chats)))
           (target (seq-find #'eca-chat--needs-attention-p ordered)))
      (if target
          (eca-chat--switch-to-buffer target session)
        (eca-info "No chat needs attention in this project")))))

;;;###autoload
(defun eca-chat-go-to-next-attention ()
  "Go to the next chat needing attention, cycling across projects.
A chat needs attention when it is waiting on you: a tool call
pending approval or an unanswered question.  Exhausts the current
project's chats first, then moves on to the next project (ECA
session), eventually visiting them all and wrapping around."
  (interactive)
  (let ((sessions (sort (copy-sequence (eca-vals eca--sessions))
                        (lambda (a b)
                          (< (eca--session-id a) (eca--session-id b))))))
    (eca-assert-session-running (car sessions))
    (let* ((entries (cl-loop
                     for session in sessions
                     append (cl-loop
                             for buffer in (eca-chat--session-chats-oldest-first
                                            session)
                             collect (cons session buffer))))
           ;; Anchor at the current chat; when not in a chat, anchor just
           ;; before the current session's entries so they are searched
           ;; first.
           (pos (or (cl-position (current-buffer) entries :key #'cdr)
                    (when-let* ((session (eca-session))
                                (idx (cl-position session entries
                                                  :key #'car)))
                      (1- idx))))
           (target (seq-find (lambda (entry)
                               (eca-chat--needs-attention-p (cdr entry)))
                             (eca-chat--rotate-after entries pos))))
      (if target
          (eca-chat--switch-to-buffer (cdr target) (car target))
        (eca-info "No chat needs attention in any project")))))

;;;###autoload
(defun eca-chat-toggle-expandable-block (&optional force-open?)
  "Toggle current expandable block at point.
Just open if FORCE-OPEN? is non-nil."
  (interactive)
  (eca-assert-session-running (eca-session))
  (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
    (unless (eca-chat--expandable-content-at-point-dwim)
      (eca-chat-go-to-prev-expandable-block))
    (when-let* ((ov (eca-chat--expandable-content-at-point-dwim)))
      (eca-chat--expandable-content-toggle (overlay-get ov 'eca-chat--expandable-content-id) (when force-open? t) (not force-open?)))))

;;;###autoload
(defun eca-chat-expand-all-blocks ()
  "Expand all expandable blocks in current chat."
  (interactive)
  (eca-assert-session-running (eca-session))
  (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
    (let ((expandable-overlays
           (-filter (lambda (ov) (overlay-get ov 'eca-chat--expandable-content-id))
                    (overlays-in (point-min) (point-max)))))
      (seq-doseq (ov expandable-overlays)
        (eca-chat--expandable-content-toggle (overlay-get ov 'eca-chat--expandable-content-id) t nil)))))

;;;###autoload
(defun eca-chat-collapse-all-blocks ()
  "Collapse all expandable blocks in current chat."
  (interactive)
  (eca-assert-session-running (eca-session))
  (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
    (let ((expandable-overlays
           (-filter (lambda (ov) (overlay-get ov 'eca-chat--expandable-content-id))
                    (overlays-in (point-min) (point-max)))))
      (seq-doseq (ov expandable-overlays)
        (eca-chat--expandable-content-toggle (overlay-get ov 'eca-chat--expandable-content-id) t t)))))

;;;###autoload
(defun eca-chat-add-context-to-system-prompt ()
  "Add context to system prompt in chat in a DWIM manner.

- If a region selected, add the file or the buffer content in
  that lines range.
- If in Dired, add the marked files/dirs or current file/dir at point.
- If in Treemacs, add selected file/dir.
- Else add current file or the whole buffer content."
  (interactive)
  (eca-assert-session-running (eca-session))
  (let* ((contexts (eca-chat--get-contexts-dwim)))
    (unless contexts
      (user-error "No context for this buffer; select a region to add its content"))
    (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
      (seq-doseq (context contexts)
        (eca-chat--add-context context)))))

;;;###autoload
(defun eca-chat-add-context-to-user-prompt (&optional arg)
  "Add context to user prompt in chat in a DWIM manner.

- If a region selected, add the file or the buffer content in
  that lines range.
- If in Dired, add the marked files/dirs or current file/dir at point.
- If in Treemacs, add selected file/dir.
- Else add current file or the whole buffer content.

With prefix ARG, add the context without selecting the chat
window, leaving point where it was."
  (interactive "P")
  (eca-assert-session-running (eca-session))
  (let* ((contexts (eca-chat--get-contexts-dwim)))
    (unless contexts
      (user-error "No context for this buffer; select a region to add its content"))
    (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
      (seq-doseq (context contexts)
        (eca-chat--insert-prompt (concat (eca-chat--context->str context 'static)
                                         " ")))
      (unless arg
        (eca-chat--select-window)
        (goto-char (line-end-position))))))

;;;###autoload
(defun eca-chat-add-filepath-to-user-prompt (&optional arg)
  "Add filepath to user prompt in chat in a DWIM manner.

- If a region selected, add filepath with lines range selected.
- If in Dired, add the marked files/dirs / current file/dir paths at point.
- If in Treemacs, add selected file/dir path.
- Else add current filepath.

With prefix ARG, add the filepath without selecting the chat
window, leaving point where it was."
  (interactive "P")
  (eca-assert-session-running (eca-session))
  (let* ((contexts (eca-chat--get-contexts-dwim)))
    (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
      (seq-doseq (context contexts)
        (when-let* ((path (plist-get context :path)))
          (eca-chat--insert-prompt (concat (eca-chat--filepath->str path (plist-get context :linesRange))
                                           " "))))
      (unless arg
        (eca-chat--select-window)
        (goto-char (line-end-position))))))

;;;###autoload
(defun eca-chat-drop-context-from-system-prompt (&optional arg)
  "Drop context from system prompt in chat if found.
if ARG is current prefix, ask for file, otherwise drop current file."
  (interactive "P")
  (eca-assert-session-running (eca-session))
  (-let ((path (if (equal arg '(4))
                   (read-file-name "Select the file to drop from context: " (funcall eca-find-root-for-buffer-function))
                 (buffer-file-name))))
    (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
      (eca-chat--remove-context (list :type "file"
                                      :path path))
      (eca-chat-open (eca-session)))))

;;;###autoload
(defun eca-chat-stop-prompt ()
  "Stop chat prompt."
  (interactive)
  (eca-assert-session-running (eca-session))
  (eca-chat--stop-prompt (eca-session)))

;;;###autoload
(defun eca-chat-send-prompt (prompt)
  "Send PROMPT to current chat session."
  (interactive "sPrompt: ")
  (eca-assert-session-running (eca-session))
  (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
    (eca-chat--send-prompt (eca-session) prompt)))

;;;###autoload
(defun eca-chat-show-context ()
  "Show the context-window usage breakdown via the /context command."
  (interactive)
  (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
    (let ((session (eca-session)))
      (when (and session (not eca-chat--chat-loading))
        (eca-chat--send-prompt session "/context")))))

;;;###autoload
(defun eca-chat-send-prompt-at-chat ()
  "Send the prompt in chat if not empty."
  (interactive)
  (eca-chat--with-current-buffer (eca-chat--get-last-buffer (eca-session))
    (let* ((session (eca-session))
           (prompt (eca-chat--prompt-content)))
      (when (and (not (string-empty-p prompt))
                 (not eca-chat--chat-loading))
        (eca-chat--send-prompt session prompt)))))

;;;###autoload
(defun eca-chat-toggle-window ()
  "Toggle presenting ECA chat window on the selected frame."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (let ((buffer (eca-chat--get-last-buffer session)))
      (if (buffer-live-p buffer)
          (if-let* ((win (get-buffer-window buffer)))
              ;; If visible, hide it
              (quit-window nil win)
            ;; If not visible, display it according to user settings
            (progn
              (eca-chat--display-buffer buffer)
              (with-current-buffer buffer
                (goto-char (point-max)))))
        (if (window-live-p (get-buffer-window (buffer-name)))
            (eca-chat--select-window)
          (eca-chat--pop-window))))))

(defvar eca-chat-new-chat-label
  (propertize "New chat" 'face 'font-lock-keyword-face))

;;;###autoload
(defun eca-chat-select ()
  "Select a chat.
Shows each chat with its status (🚧 pending approval, ⏳ loading),
title, and elapsed time annotation."
  (interactive)
  (let* ((session (eca-session))
         (buf-by-label (make-hash-table :test 'equal))
         (annotation-by-label (make-hash-table :test 'equal)))
    (eca-assert-session-running session)
    ;; Build items oldest-first (same order as tab-line)
    (let ((items (append
                  (nreverse
                   (-keep (lambda (buffer)
                            (when (buffer-live-p buffer)
                              (with-current-buffer buffer
                                (let* ((title (eca-chat-title))
                                       (status (eca-chat--chat-status-prefix))
                                       (label (concat status title))
                                       ;; Disambiguate duplicate titles
                                       (label (if (gethash label buf-by-label)
                                                  (concat label " (" eca-chat--id ")")
                                                label))
                                       (face (cond
                                              ((eca-chat--has-pending-approvals-p) 'warning)
                                              (eca-chat--chat-loading 'shadow)
                                              (t nil)))
                                       (display (if face
                                                    (propertize label 'face face)
                                                  label))
                                       (time-str (eca-chat--turn-duration-str)))
                                  (puthash display buffer buf-by-label)
                                  (when time-str
                                    (puthash display
                                             (propertize (concat "  " time-str)
                                                         'face 'eca-chat-elapsed-time-face)
                                             annotation-by-label))
                                  display))))
                          (eca-vals (eca--session-chats session))))
                  (list eca-chat-new-chat-label))))
      (when-let* ((chosen (completing-read
                           "Select the chat: "
                           (lambda (string pred action)
                             (if (eq action 'metadata)
                                 `(metadata
                                   (display-sort-function . ,#'identity)
                                   (annotation-function
                                    . ,(lambda (candidate)
                                         (gethash candidate annotation-by-label))))
                               (complete-with-action action items string pred)))
                           nil t)))
        (if-let* ((buffer (gethash chosen buf-by-label)))
            (progn
              (setf (eca--session-last-chat-buffer session) buffer)
              (eca-chat-open session))
          (eca-chat-new))))))

(defun eca-chat--relative-time (ms)
  "Return a relative-time string for epoch MS (milliseconds).
E.g. \"just now\", \"5m ago\", \"3h ago\", \"2d ago\"."
  (when ms
    (let* ((delta (- (float-time) (/ (float ms) 1000.0))))
      (cond
       ((< delta 60)    "just now")
       ((< delta 3600)  (format "%dm ago" (floor (/ delta 60))))
       ((< delta 86400) (format "%dh ago" (floor (/ delta 3600))))
       (t               (format "%dd ago" (floor (/ delta 86400))))))))

(defun eca-chat--kill-empty-welcome-buffer (session buffer keep-buffer)
  "Kill BUFFER for SESSION if it's a fresh welcome chat.
Skips when BUFFER equals KEEP-BUFFER or when the welcome banner is
no longer present (i.e. the user already exchanged messages there).
Marks the chat as `eca-chat--closed' so the `kill-buffer' hook does
not prompt for server-side deletion, and dissocs it from the
session's chat registry.  Used by `eca-chat-resume' to clean up
the empty buffer that was used to trigger the resume."
  (when (and (buffer-live-p buffer)
             (not (eq buffer keep-buffer))
             (with-current-buffer buffer eca-chat--welcome-shown))
    (with-current-buffer buffer
      (setq-local eca-chat--closed t)
      (when-let* ((cid eca-chat--id))
        (setf (eca--session-chats session)
              (eca-dissoc (eca--session-chats session) cid))
        (eca-chat--invalidate-tab-line-cache session)))
    (kill-buffer buffer)
    (eca-chat--force-tab-line-update)
    (eca-chat--notify-status-changed session)))

(defun eca-chat--open-response-found-p (response)
  "Return whether RESPONSE says the requested chat was found."
  (if (plist-member response :found)
      (plist-get response :found)
    (plist-get response :found?)))

(defun eca-chat--begin-opening (session chat-id)
  "Record that SESSION is opening CHAT-ID."
  (when (eca--session-opening-chat-id session)
    (user-error "Another chat is already opening"))
  (setf (eca--session-opening-chat-id session) chat-id))

(defun eca-chat--finish-opening (session chat-id)
  "Clear SESSION's opening marker when it still targets CHAT-ID."
  (when (equal chat-id (eca--session-opening-chat-id session))
    (setf (eca--session-opening-chat-id session) nil)))

(defun eca-chat--hydrate-opened-chat (session chat-buffer response)
  "Apply the chat/open RESPONSE to CHAT-BUFFER of SESSION.
Restores the chat selection (model, agent, variant, trust), its title
and the history paging state, the server having already replayed the
messages."
  (when (plist-member response :selection)
    (eca-chat--apply-selection-snapshot
     (plist-get response :selection)
     chat-buffer))
  (eca-chat--with-current-buffer chat-buffer
    (when-let* ((title (plist-get response :title)))
      (setq-local eca-chat--title title)
      (eca-chat--invalidate-tab-line-cache session))
    (eca-chat--apply-history-meta (plist-get response :meta))
    (eca-chat--refresh-load-older-control)
    (eca-chat--protect-non-prompt)))

(defun eca-chat--handle-open-response
    (session from-buffer chat-id response)
  "Hydrate CHAT-ID from chat/open RESPONSE for SESSION.
FROM-BUFFER is the buffer where the resume command started."
  (eca-chat--finish-opening session chat-id)
  (cond
   ((not (eca-chat--open-response-found-p response))
    (user-error "Server could not open chat %s" chat-id))
   ((plist-get response :error)
    (user-error
     "Server could not open chat %s: %s"
     chat-id
     (plist-get (plist-get response :error) :message)))
   ((not (buffer-live-p (eca-get (eca--session-chats session) chat-id)))
    (user-error "Resume: no buffer was registered for chat %s" chat-id))
   (t
    (let ((chat-buffer (eca-get (eca--session-chats session) chat-id)))
      (eca-chat--hydrate-opened-chat session chat-buffer response)
      (setf (eca--session-last-chat-buffer session) chat-buffer)
      (eca-chat-open session)
      (eca-chat--kill-empty-welcome-buffer
       session from-buffer chat-buffer)
      chat-buffer))))

(defun eca-chat--open-chat-ids (session)
  "Return the ids of the chats open in SESSION.
The chats a restart closed, whose buffers it left, don't count."
  (-keep (lambda (entry)
           (let ((buffer (cdr entry)))
             (when (and (buffer-live-p buffer)
                        (not (buffer-local-value 'eca-chat--closed buffer)))
               (car entry))))
         (eca--session-chats session)))

(defun eca-chat--resumable-chats (session chats)
  "Return the CHATS of a chat/list response SESSION can resume.
Leaves out the chats open in SESSION, the current one included, and
those the server can't open: legacy rows that predate chat ids come
without one, which `chat/open' doesn't find."
  (let ((open-ids (eca-chat--open-chat-ids session)))
    (seq-filter (lambda (chat)
                  (let ((id (plist-get chat :id)))
                    (and id (not (member id open-ids)))))
                chats)))

(defun eca-chat--resume-title (chat)
  "Return the title of CHAT, a chat/list entry, or \"Untitled\"."
  (let ((title (plist-get chat :title)))
    (if (and (stringp title) (not (string-blank-p title)))
        title
      "Untitled")))

(defun eca-chat--resume-labels (chats)
  "Return the labels of CHATS, chat/list entries, in the resume picker.
Their titles, as completion candidates must be unique, those shared
by several chats followed by the date the chat started, or was last
active, and by a number if that's not enough."
  (let ((title-counts (make-hash-table :test 'equal))
        (used (make-hash-table :test 'equal)))
    (dolist (chat chats)
      (cl-incf (gethash (eca-chat--resume-title chat) title-counts 0)))
    (mapcar
     (lambda (chat)
       (let* ((title (eca-chat--resume-title chat))
              (ms (or (plist-get chat :createdAt) (plist-get chat :updatedAt)))
              (base (if (and ms (> (gethash title title-counts) 1))
                        (format "%s (%s)" title
                                (format-time-string "%Y-%m-%d %H:%M"
                                                    (/ ms 1000.0)))
                      title))
              (label base)
              (n 1))
         (while (gethash label used)
           (setq n (1+ n)
                 label (format "%s (%d)" base n)))
         (puthash label t used)
         label))
     chats)))

(defun eca-chat--resume-cells (chat)
  "Return the cells telling about CHAT, a chat/list entry, when resuming.
In the columns of `eca-chat--resume-columns': when it was last active,
its prompts, or its messages for servers not telling them, its agent,
its model and its notes: whether it runs, whether it's an inline chat
and its flags.  Each cell is a string, or nil when CHAT lacks it."
  (let* ((time (eca-chat--relative-time
                (or (plist-get chat :updatedAt) (plist-get chat :createdAt))))
         (prompts (plist-get chat :userMessageCount))
         (messages (plist-get chat :messageCount))
         (count (cond
                 (prompts (format "%d prompt%s" prompts
                                  (if (= prompts 1) "" "s")))
                 (messages (format "%d message%s" messages
                                   (if (= messages 1) "" "s")))))
         (flags (seq-filter #'stringp (append (plist-get chat :flags) nil)))
         (notes (delq nil
                      (list
                       (when (member (plist-get chat :status)
                                     '("running" "stopping"))
                         (propertize "running" 'face 'warning))
                       (when (equal (plist-get chat :kind) "inline")
                         (propertize "inline" 'face 'shadow))
                       (when flags
                         (propertize (concat "⚑ " (string-join flags ", "))
                                     'face 'eca-chat-flag-face))))))
    (list (when time (propertize time 'face 'shadow))
          (when count (propertize count 'face 'shadow))
          (when-let* ((agent (plist-get chat :agent)))
            (propertize agent 'face 'shadow))
          (when-let* ((model (plist-get chat :model)))
            (propertize model 'face 'shadow))
          (when notes (string-join notes " ")))))

(defconst eca-chat--resume-columns '(right right left left left)
  "Alignment of the columns of the chats in the resume picker.
See `eca-chat--resume-cells'.")

(defconst eca-chat--resume-label-max-width 50
  "Widest label the columns of the resume picker line up after.
Longer labels push their own columns further, not those of all
chats.")

(defun eca-chat--resume-pad (text width align)
  "Return TEXT padded with spaces to WIDTH columns, aligned to ALIGN.
ALIGN is `left' or `right'."
  (let ((padding (make-string (max 0 (- width (string-width text))) ?\s)))
    (if (eq align 'right)
        (concat padding text)
      (concat text padding))))

(defun eca-chat--resume-rows (chats)
  "Return the rows of the resume picker for CHATS, chat/list entries.
Each row is (LABEL ANNOTATION CHAT), in the order of CHATS: LABEL is
the completion candidate, see `eca-chat--resume-labels', and
ANNOTATION tells about the chat in columns lined up across chats,
those no chat fills left out, see `eca-chat--resume-cells'."
  (when chats
    (let* ((labels (eca-chat--resume-labels chats))
           (rows (mapcar #'eca-chat--resume-cells chats))
           (label-width (min eca-chat--resume-label-max-width
                             (apply #'max (mapcar #'string-width labels))))
           (widths (apply #'cl-mapcar
                          (lambda (&rest cells)
                            (apply #'max (mapcar (lambda (cell)
                                                   (string-width (or cell "")))
                                                 cells)))
                          rows)))
      (cl-mapcar
       (lambda (label cells chat)
         (let ((columns (delq nil
                              (cl-mapcar
                               (lambda (cell width align)
                                 (unless (zerop width)
                                   (eca-chat--resume-pad (or cell "")
                                                         width align)))
                               cells widths eca-chat--resume-columns))))
           (list label
                 (string-trim-right
                  (concat (make-string (max 2 (- (+ label-width 2)
                                                 (string-width label)))
                                       ?\s)
                          (string-join columns "  ")))
                 chat)))
       labels rows chats))))

(defun eca-chat--read-chat-to-resume (chats &optional initial-input)
  "Ask which of CHATS, chat/list entries, to resume and return it.
They're offered in their order, the first one being the default.
INITIAL-INPUT, when non-nil, is the text the minibuffer starts with,
filtering them.  Return nil when nothing was picked."
  (let* ((rows (eca-chat--resume-rows chats))
         (labels (mapcar #'car rows))
         (table (lambda (string pred action)
                  (if (eq action 'metadata)
                      `(metadata
                        (display-sort-function . identity)
                        (cycle-sort-function . identity)
                        (annotation-function
                         . ,(lambda (label) (nth 1 (assoc label rows)))))
                    (complete-with-action action labels string pred))))
         ;; Bound to t when RET actions a button, like the resume link,
         ;; which would let the minibuffer prompt be edited.
         (inhibit-read-only nil)
         (choice (completing-read "Resume chat: " table nil t
                                  initial-input nil (car labels))))
    (nth 2 (assoc choice rows))))

(defun eca-chat--resume-chat (session chat-id from-buffer)
  "Open CHAT-ID, a chat SESSION's server keeps, in a new chat buffer.
FROM-BUFFER is the buffer where resuming started: a new chat still
showing the welcome message there is closed once the chat opens, see
`eca-chat--handle-open-response'."
  (eca-chat--begin-opening session chat-id)
  (condition-case err
      (eca-api-request-async
       session
       :method "chat/open"
       :params (append (list :chatId chat-id)
                       (when eca-chat-history-page-size
                         (list :limit eca-chat-history-page-size)))
       :success-callback
       (lambda (open-res)
         (eca-chat--handle-open-response
          session from-buffer chat-id open-res))
       :error-callback
       (lambda (request-err)
         (eca-chat--finish-opening session chat-id)
         (user-error "Failed to resume: %s" request-err)))
    (error
     (eca-chat--finish-opening session chat-id)
     (signal (car err) (cdr err)))))

;;;###autoload
(defun eca-chat-resume (&optional query)
  "Pick a previous chat of the session and resume it in a new chat.
Offers the chats the server keeps that aren't open, the most recently
active first, with when each was last active, its prompts, agent and
model, and its flags, see `eca-chat--resume-cells'.  QUERY, the text
typed after /resume, filters them, and \"latest\" resumes the first
one without asking.  A new chat still showing the welcome message,
where this started, closes once the chat is resumed."
  (interactive)
  (let ((session (eca-session))
        (from-buffer (current-buffer)))
    (eca-assert-session-running session)
    (let* ((listed (append (plist-get (eca-api-request-sync
                                       session :method "chat/list")
                                      :chats)
                           nil))
           (chats (eca-chat--resumable-chats session listed)))
      (cond
       ((null listed)
        (message "No previous chats to resume."))
       ((null chats)
        (message "No previous chats to resume: they're all open."))
       ((and query (string= (downcase query) "latest"))
        (eca-chat--resume-chat session (plist-get (car chats) :id)
                               from-buffer))
       ((when-let* ((chat (eca-chat--read-chat-to-resume chats query)))
          (eca-chat--resume-chat session (plist-get chat :id)
                                 from-buffer)))))))

;;; Reopening chats after a restart

(defvar eca-chat--restore-models-timeout 30
  "Seconds to wait for the models before reopening chats anyway.
Chats reopen once the server synced its models, see
`eca-chat--restore-ready-p'; this is the fallback for when the server
never reports it.")

(defun eca-chat--restorable-p (buffer)
  "Return non-nil when chat BUFFER can be reopened after a restart.
That is a live chat the server knows: a prompt was sent in it, or the
server created it, like resumed or forked chats.  A new chat still
showing the welcome message only exists on the client."
  (and (buffer-live-p buffer)
       (with-current-buffer buffer
         (and (derived-mode-p 'eca-chat-mode)
              eca-chat--id
              (not eca-chat--closed)
              (not eca-chat--welcome-shown)))))

(defun eca-chat-restorable-chats (session)
  "Return the chats of SESSION to reopen after a restart, or nil.
A plist with :ids, the ids of the chats in their tab order, and
:active, the id of the active chat when it is one of them, following
`eca-chat-restore-on-restart'.  The chats a restore in progress did
not reopen yet are kept, so restarting again does not lose them."
  (when eca-chat-restore-on-restart
    (let* ((pending (eca--session-chat-restore session))
           (queue (remq nil (cons (plist-get pending :opening)
                                  (plist-get pending :queue))))
           (active-buffer (eca-chat--get-active-buffer session))
           (active (cond
                    ((eca-chat--restorable-p active-buffer)
                     (buffer-local-value 'eca-chat--id active-buffer))
                    ((member (plist-get pending :active) queue)
                     (plist-get pending :active))))
           (ids (if (eq eca-chat-restore-on-restart 'active)
                    (when active (list active))
                  (-distinct
                   (append
                    (-keep (lambda (buffer)
                             (when (eca-chat--restorable-p buffer)
                               (buffer-local-value 'eca-chat--id buffer)))
                           (eca-chat--session-chats-oldest-first session))
                    queue)))))
      (when ids
        (list :ids ids :active active)))))

(defun eca-chat-restore-chats (session chats)
  "Reopen CHATS in SESSION, a session started by a restart.
CHATS is a plist from `eca-chat-restorable-chats'.  Chats reopen one
at a time once the server synced its models, see
`eca-chat--restore-ready-p': the active one first, in place of the new
chat SESSION opened on start if nobody used it, then the others in the
background, keeping their tab order."
  (when-let* ((ids (plist-get chats :ids)))
    (let ((active (plist-get chats :active)))
      (eca-chat--restore-cancel session)
      (setf (eca--session-chat-restore session)
            (list :queue (if (member active ids)
                             (cons active (remove active ids))
                           ids)
                  :order ids
                  :active active
                  :new-chat (eca-chat--get-last-buffer session)
                  :restored nil
                  :timer (run-with-timer eca-chat--restore-models-timeout nil
                                         #'eca-chat--restore-start session)))
      (eca-info "Reopening %d chat%s..." (length ids) (if (cdr ids) "s" ""))
      (eca-chat--restore-maybe-start session))))

(defun eca-chat--restore-ready-p (session)
  "Return non-nil when SESSION can reopen chats.
That is once the server synced its models, which it reports with the
`models' init task: chat/open only restores the model of a chat the
server knows, and the first models list resets the selection of every
open chat to the session defaults."
  (equal "finish"
         (plist-get (eca-get (eca--session-init-tasks session) "models")
                    :type)))

(defun eca-chat--restore-maybe-start (session)
  "Start reopening SESSION's chats if it is ready for it."
  (when (and (eca--session-chat-restore session)
             (eca-chat--restore-ready-p session))
    (eca-chat--restore-start session)))

(defun eca-chat--restore-start (session)
  "Start reopening SESSION's chats, unless already started."
  (when-let* ((state (eca--session-chat-restore session)))
    (unless (plist-get state :started)
      (when-let* ((timer (plist-get state :timer)))
        (cancel-timer timer))
      (setf (eca--session-chat-restore session)
            (plist-put (plist-put state :timer nil) :started t))
      (eca-chat--restore-next session))))

(defun eca-chat--restore-next (session)
  "Reopen the next chat of SESSION's restore, or finish it.
Chats opened meanwhile, e.g. resumed by hand, count as reopened."
  (when-let* ((state (eca--session-chat-restore session)))
    (let ((queue (plist-get state :queue))
          (restored (plist-get state :restored)))
      (while (and queue
                  (buffer-live-p
                   (eca-chat--get-chat-buffer session (car queue))))
        (push (car queue) restored)
        (setq queue (cdr queue)))
      (setq state (plist-put state :queue (cdr queue)))
      (setq state (plist-put state :opening (car queue)))
      (setf (eca--session-chat-restore session)
            (plist-put state :restored restored))
      (if queue
          (eca-chat--restore-open session (car queue))
        (eca-chat--restore-finish session)))))

(defun eca-chat--restore-open (session chat-id)
  "Reopen CHAT-ID in SESSION, then the next chat of the restore."
  ;; Lets the unscoped selection updates of legacy servers reach it.
  (unless (eca--session-opening-chat-id session)
    (setf (eca--session-opening-chat-id session) chat-id))
  (eca-api-request-async
   session
   :method "chat/open"
   :params (append (list :chatId chat-id)
                   (when eca-chat-history-page-size
                     (list :limit eca-chat-history-page-size)))
   :success-callback
   (lambda (response)
     (eca-chat--finish-opening session chat-id)
     (with-demoted-errors "eca-chat restore: %S"
       (eca-chat--restore-opened session chat-id response))
     (eca-chat--restore-next session))
   :error-callback
   (lambda (_err)
     (eca-chat--finish-opening session chat-id)
     (eca-chat--restore-next session))))

(defun eca-chat--restore-opened (session chat-id response)
  "Finish reopening CHAT-ID in SESSION from its chat/open RESPONSE."
  (let ((state (eca--session-chat-restore session))
        (buffer (eca-chat--get-chat-buffer session chat-id)))
    (when (and state
               (eca-chat--open-response-found-p response)
               (not (plist-get response :error))
               (buffer-live-p buffer))
      (eca-chat--hydrate-opened-chat session buffer response)
      (eca-chat--restore-replace-closed chat-id buffer)
      (setf (eca--session-chat-restore session)
            (plist-put state :restored
                       (cons chat-id (plist-get state :restored))))
      (eca-chat--restore-sort-tabs session (plist-get state :order))
      (when (equal chat-id (plist-get state :active))
        (eca-chat--restore-show session buffer
                                (plist-get state :new-chat))))))

(defun eca-chat--restore-replace-closed (chat-id buffer)
  "Replace the closed buffers of CHAT-ID with its reopened BUFFER.
They are left behind by the stopped session, see `eca-chat-exit'.
Windows showing them switch to BUFFER before they are killed."
  (dolist (closed (buffer-list))
    (when (and (not (eq closed buffer))
               (buffer-local-value 'eca-chat--closed closed)
               (equal chat-id (buffer-local-value 'eca-chat--id closed)))
      (eca-chat--switch-windows closed buffer)
      (kill-buffer closed))))

(defun eca-chat--unused-p (buffer)
  "Return non-nil when chat BUFFER is a new chat nobody used yet.
That is a live chat still showing the welcome message, with nothing
typed in its prompt."
  (and (buffer-live-p buffer)
       (buffer-local-value 'eca-chat--welcome-shown buffer)
       (with-current-buffer buffer
         (string-empty-p (or (eca-chat--prompt-content) "")))))

(defun eca-chat--restore-show (session buffer new-chat)
  "Show reopened chat BUFFER of SESSION in place of NEW-CHAT.
NEW-CHAT is the chat SESSION opened on start.  While nobody used it,
its windows switch to BUFFER and it is killed; otherwise BUFFER stays
in the background, as a tab."
  (cond
   ((eca-chat--unused-p new-chat)
    (eca-chat--switch-windows new-chat buffer)
    (setf (eca--session-last-chat-buffer session) buffer)
    (eca-chat--kill-empty-welcome-buffer session new-chat buffer))
   ((not (buffer-live-p new-chat))
    (setf (eca--session-last-chat-buffer session) buffer))))

(defun eca-chat--restore-sort-tabs (session order)
  "Sort SESSION's chat tabs so the chats in ORDER come first, in order.
The other chats, e.g. created during the restore, follow them."
  (let* ((oldest-first (reverse (eca--session-chats session)))
         (in-order (-keep (lambda (id) (assoc id oldest-first)) order))
         (others (-remove (lambda (entry) (member (car entry) order))
                          oldest-first)))
    (setf (eca--session-chats session) (reverse (append in-order others)))
    (eca-chat--invalidate-tab-line-cache session)
    (eca-chat--force-tab-line-update)
    (eca-chat--notify-status-changed session)))

(defun eca-chat--restore-finish (session)
  "End SESSION's restore, reporting how many chats were reopened.
When the active chat could not be reopened, the first reopened chat
shows in its place."
  (when-let* ((state (eca--session-chat-restore session)))
    (setf (eca--session-chat-restore session) nil)
    (let* ((order (plist-get state :order))
           (active (plist-get state :active))
           (restored (-filter (lambda (id)
                                (member id (plist-get state :restored)))
                              order)))
      (eca-chat--restore-sort-tabs session order)
      (when-let* (((and active restored (not (member active restored))))
                  (buffer (eca-chat--get-chat-buffer session (car restored)))
                  ((buffer-live-p buffer)))
        (eca-chat--restore-show session buffer (plist-get state :new-chat)))
      (cond
       ((null restored)
        (eca-warn "Could not reopen the chats open before the restart"))
       ((< (length restored) (length order))
        (eca-info "Reopened %d of the %d chats open before the restart"
                  (length restored) (length order)))
       (t
        (eca-info "Reopened %d chat%s"
                  (length restored) (if (cdr restored) "s" "")))))))

(defun eca-chat--restore-cancel (session)
  "Stop reopening SESSION's chats, e.g. as it is deleted."
  (when-let* ((state (eca--session-chat-restore session)))
    (when-let* ((timer (plist-get state :timer)))
      (cancel-timer timer))
    (setf (eca--session-chat-restore session) nil)))

(add-hook 'eca-session-deleting-functions #'eca-chat--restore-cancel)

;;;###autoload
(defun eca-chat-rename ()
  "Rename last visited chat to a custom NEW-NAME."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (with-current-buffer (eca-chat--get-active-buffer session)
      (let* ((current-title (or eca-chat--custom-title eca-chat--title ""))
             (new-name (read-string "Inform the new chat title: "
                                    (substring-no-properties current-title))))
        (unless (string-blank-p new-name)
          ;; Update local title immediately for responsiveness
          (setq-local eca-chat--title new-name)
          ;; Clear any custom title since we now have an official title
          (setq-local eca-chat--custom-title nil)
          (eca-chat--invalidate-tab-line-cache session)
          ;; Request server to persist and broadcast to other clients
          (eca-api-request-sync session
                                :method "chat/update"
                                :params (list :chatId eca-chat--id :title new-name))
          (eca-chat--notify-status-changed session))))))

;;;###autoload
(defun eca-chat-fork ()
  "Fork the active chat from its latest message into a new chat.
The forked chat is announced by the server via `chat/opened' and
gets its own buffer."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (eca-chat--with-current-buffer (eca-chat--get-active-buffer session)
      (let ((last-id nil)
            (last-pos -1))
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when-let* ((id (overlay-get ov 'eca-chat--user-message-id))
                      (pos (overlay-start ov)))
            (when (> pos last-pos)
              (setq last-id id
                    last-pos pos))))
        (unless last-id
          (user-error "Nothing to fork in this chat"))
        (eca-chat--fork-from-flag session last-id)))))

;;;###autoload
(defun eca-chat-delete ()
  "Delete the active chat of the current session from the server.
When called from a registered chat buffer, delete that chat.
Otherwise, delete the session's last visited chat.  Unlike killing
its buffer, this never prompts; the chat is always removed
server-side.  When the session has other chats, any window showing
the deleted chat switches to another chat first."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (let* ((buffer (eca-chat--get-active-buffer session))
           (chat-id (and (buffer-live-p buffer)
                         (buffer-local-value 'eca-chat--id buffer))))
      (unless (and (buffer-live-p buffer) chat-id)
        (user-error "No active chat to delete"))
      (with-current-buffer buffer
        (eca-chat--stream-flush))
      (eca-chat--switch-windows-to-sibling session buffer)
      (eca-api-request-sync session
                            :method "chat/delete"
                            :params (list :chatId chat-id))
      ;; The server normally sends `chat/deleted' before the response,
      ;; but clean up locally too so a missed notification cannot leave a
      ;; dead buffer in the session registry.
      (setf (eca--session-chats session)
            (eca-dissoc (eca--session-chats session) chat-id))
      (eca-chat--invalidate-tab-line-cache session)
      (when (buffer-live-p buffer)
        ;; Keep the kill hook from prompting or sending a second delete.
        (with-current-buffer buffer
          (setq-local eca-chat--closed t))
        (kill-buffer buffer))
      (eca-chat--force-tab-line-update))))

;;;###autoload
(defun eca-chat-new ()
  "Start a new ECA chat for same session."
  (interactive)
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (eca-chat--new-chat session)))

(defun eca-chat--new-chat (session)
  "Create and open a fresh chat buffer for SESSION.
Unlike `eca-chat-new', SESSION is passed explicitly so this works
even when called right after the previous chat buffer was killed
\(and `eca-session' could no longer resolve from the dead buffer)."
  (let ((_ (cl-incf eca-chat--new-chat-id))
        (new-chat-buffer (eca-chat--create-buffer session)))
    (setf (eca--session-last-chat-buffer session) new-chat-buffer)
    (eca-chat-open session)))

(declare-function whisper-run "ext:whisper" ())

;;;###autoload
(defun eca-chat-talk ()
  "Talk to the assistent by recording audio and transcribing it."
  (interactive)
  (unless (require 'whisper nil t)
    (user-error "Whisper.el is not available, please install it first"))
  (let ((session (eca-session)))
    (eca-assert-session-running session)
    (eca-chat-open session)
    (eca-chat--with-current-buffer (eca-chat--get-last-buffer session)
      (goto-char (point-max)))
    (let ((buffer (get-buffer-create "*whisper-stdout*")))
      (with-current-buffer buffer
        (erase-buffer)
        (make-local-variable 'whisper-after-transcription-hook)
        (add-hook 'whisper-after-transcription-hook
                  (lambda ()
                    (let ((transcription (buffer-substring
                                          (line-beginning-position)
                                          (line-end-position))))
                      (eca-chat--with-current-buffer (eca-chat--get-last-buffer session)
                        (eca-chat--insert transcription)
                        (newline)
                        (eca-chat--key-pressed-return))))
                  nil t)
        (whisper-run)
        (eca-info "Recording audio. Press RET when you are done.")
        (while (not (equal ?\r (read-char)))
          (sit-for 0.5))
        (whisper-run)))))

(defun eca-chat--format-message-for-completion (msg)
  "Format MSG for display in completion interface.
If MSG has :timestamp, prepends [HH:MM] to the text."
  (let ((timestamp (plist-get msg :timestamp))
        (text (plist-get msg :text)))
    (if timestamp
        (format "[%s] %s"
                (format-time-string "%H:%M" timestamp)
                text)
      text)))

(defun eca-chat--get-user-messages (&optional buffer)
  "Extract all user messages from the chat BUFFER.
If BUFFER is nil, use the last chat buffer from current session.
Resteps a list of plists, each containing:
  :text      - the message text
  :start     - start position in buffer
  :end       - end position in buffer
  :id        - message ID from overlay
  :line      - line number of the message
  :timestamp - timestamp when message was sent

Messages are ordered from newest to oldest.
Resteps empty list if session is not running or buffer is not available."
  (when-let* ((session (eca-session))
              (chat-buffer (or buffer (eca-chat--get-last-buffer session)))
              ((buffer-live-p chat-buffer)))
    (with-current-buffer chat-buffer
      (let ((messages '()))
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when-let* ((msg-id (overlay-get ov 'eca-chat--user-message-id))
                      (start (eca-chat--user-message-text-start (overlay-start ov)))
                      (end (save-excursion
                             (goto-char start)
                             (while (and (not (eobp))
                                         (progn (forward-line 1)
                                                (eq (get-text-property (point) 'font-lock-face)
                                                    'eca-chat-user-messages-face))))
                             (line-end-position 0)))
                      (text (string-trim (buffer-substring-no-properties start end))))
            (unless (string-empty-p text)
              (push (list :text text
                          :start start
                          :end end
                          :id msg-id
                          ;; Unknown for the messages of the history.
                          :timestamp (overlay-get ov 'eca-chat--timestamp)
                          :line (line-number-at-pos start))
                    messages))))
        messages))))

(defun eca-chat--select-message-from-completion (prompt)
  "Show completion with user messages using PROMPT.
Resteps selected message plist or nil if no messages or cancelled."
  (when-let* ((messages (eca-chat--get-user-messages)))
    (let ((table (make-hash-table :test 'equal)))
      (dolist (msg (reverse messages))
        (puthash (eca-chat--format-message-for-completion msg) msg table))
      (when-let* ((choice (completing-read
                           prompt
                           (lambda (string pred action)
                             (if (eq action 'metadata)
                                 `(metadata (display-sort-function . identity))
                               (complete-with-action action (hash-table-keys table) string pred)))
                           nil t)))
        (gethash choice table)))))

;;;###autoload
(defun eca-chat-clear-prompt ()
  "Clear the prompt input field in chat.
Rebuilds the prompt block markup when it is corrupted (see #305)."
  (interactive)
  (when-let* ((chat-buffer (eca-chat--get-last-buffer (eca-session))))
    (with-current-buffer chat-buffer
      (if (eca-chat--prompt-block-broken-p)
          (eca-chat--rebuild-prompt-area)
        (eca-chat--set-prompt "")))))

;;;###autoload
(defun eca-chat-repeat-prompt ()
  "Select a previous message and insert its text into the prompt."
  (interactive)
  (if-let* ((selected-msg (eca-chat--select-message-from-completion "Repeat prompt: "))
            (text (plist-get selected-msg :text))
            (chat-buffer (eca-chat--get-last-buffer (eca-session))))
      (progn
        (eca-chat--display-buffer chat-buffer)
        (with-current-buffer chat-buffer
          (eca-chat--set-prompt text)))
    (message "No user messages found")))

;;;###autoload
(defun eca-chat-save-to-file (&optional file)
  "Export the current chat to a FILE."
  (interactive)
  (eca-assert-session-running (eca-session))
  (with-current-buffer (eca-chat--get-last-buffer (eca-session))
    (let* ((initial-dir (pcase eca-chat-save-chat-initial-path
                          ('workspace-root (eca-find-root-for-buffer))
                          (_ eca-chat-save-chat-initial-path)))
           (initial-name (concat (or eca-chat--custom-title eca-chat--title)
                                 ".md"))
           (file (or file
                     (read-file-name "Select the file path to save the chat: " initial-dir nil nil initial-name)))
           (chat-content (buffer-string))
           (new-buffer (find-file-noselect file)))
      (with-current-buffer new-buffer
        (delete-region (point-min) (point-max))
        (insert chat-content)
        (save-buffer))
      (eca-info (format "Saved chat to '%s'" file)))))

(defun eca-chat--doctor-find-buffer ()
  "Find an ECA chat buffer to inspect for diagnostics.
Tries, in order: a chat buffer for the current buffer's session, then
the most recent chat of any running session.  Returns the buffer or
nil if no chat buffer can be located."
  (let ((session (ignore-errors (eca-session))))
    (or (and session
             (let ((b (ignore-errors (eca-chat--get-last-buffer session))))
               (and b (buffer-live-p b) b)))
        (-some (lambda (s)
                 (let ((b (ignore-errors (eca-chat--get-last-buffer s))))
                   (and b (buffer-live-p b) b)))
               (eca-vals eca--sessions)))))

(defun eca-chat--doctor-self-check (src-buf)
  "Probe loaded ECA chat code and SRC-BUF for fix-presence indicators.
Return a plist describing the state of mode-map bindings, the
cond ordering inside `eca-chat--key-pressed-return', the first
expandable label's keymap, and whether the loaded `.elc' is stale
relative to the on-disk `.el'."
  (let* ((mode-map-ret (ignore-errors
                         (lookup-key eca-chat-mode-map (kbd "RET"))))
         (mode-map-ret-ok (eq mode-map-ret 'eca-chat--key-pressed-return))
         (kpr-body (ignore-errors
                     (prin1-to-string
                      (symbol-function 'eca-chat--key-pressed-return))))
         (kpr-exp-pos (and kpr-body
                           (string-match-p "expandable-content-at-point"
                                           kpr-body)))
         (kpr-md-pos (and kpr-body
                          (string-match-p "markdown-link-face" kpr-body)))
         (cond-ok (cond ((and kpr-exp-pos kpr-md-pos)
                         (< kpr-exp-pos kpr-md-pos))
                        (t 'unknown)))
         (label-ov (with-current-buffer src-buf
                     ;; User messages and flags don't toggle: their
                     ;; label line holds their actions, whose keymaps
                     ;; run them.
                     (-first (lambda (o)
                               (and (overlay-get o 'eca-chat--expandable-content-id)
                                    (not (overlay-get o 'eca-chat--flag-text))
                                    (not (get-text-property
                                          (overlay-start o)
                                          'eca-chat-user-message-header))))
                             (overlays-in (point-min) (point-max)))))
         (label-ret
          (and label-ov
               (with-current-buffer src-buf
                 (save-excursion
                   (goto-char (overlay-start label-ov))
                   (let ((line-end (line-end-position))
                         (km nil)
                         (pos (point)))
                     (while (and (< pos line-end) (not km))
                       (setq km (get-text-property pos 'keymap))
                       (unless km
                         (setq pos (or (next-single-property-change
                                        pos 'keymap nil line-end)
                                       line-end))))
                     (when km
                       (or (lookup-key km (kbd "RET"))
                           (lookup-key km (kbd "<return>")))))))))
         (label-ret-ok (and label-ret (functionp label-ret)))
         (loaded-file (ignore-errors
                        (symbol-file 'eca-chat--insert-expandable-block
                                     'defun)))
         (source-file (ignore-errors
                        (find-library-name "eca-chat-expandable")))
         (stale-elc-p (and loaded-file source-file
                           (string-suffix-p ".elc" loaded-file)
                           (file-newer-than-file-p source-file
                                                   loaded-file))))
    (list :mode-map-ret mode-map-ret
          :mode-map-ret-ok mode-map-ret-ok
          :cond-ok cond-ok
          :has-label (not (null label-ov))
          :label-ret label-ret
          :label-ret-ok label-ret-ok
          :loaded-file loaded-file
          :source-file source-file
          :stale-elc-p stale-elc-p)))

(defun eca-chat--doctor-format (src-buf)
  "Return a markdown diagnostic string describing chat buffer SRC-BUF.
Captures `major-mode' derivation, RET binding, shadowing minor modes,
ECA chat state, prompt overlays, and rule-based hints."
  (let* ((mm (buffer-local-value 'major-mode src-buf))
         (in-chat-p (with-current-buffer src-buf
                      (derived-mode-p 'eca-chat-mode)))
         (parent-mode (and (boundp 'eca-chat-parent-mode)
                           eca-chat-parent-mode))
         (def-dir (buffer-local-value 'default-directory src-buf))
         (ret-cmd (with-current-buffer src-buf
                    (key-binding (kbd "RET"))))
         (return-cmd (with-current-buffer src-buf
                       (key-binding (kbd "<return>"))))
         (cm-cmd (with-current-buffer src-buf
                   (key-binding (kbd "C-m"))))
         (input-method (buffer-local-value 'current-input-method src-buf))
         (e-indent (and (boundp 'electric-indent-mode)
                        (buffer-local-value 'electric-indent-mode src-buf)))
         (e-pair (and (boundp 'electric-pair-mode)
                      (buffer-local-value 'electric-pair-mode src-buf)))
         (e-quote (and (boundp 'electric-quote-mode)
                       (buffer-local-value 'electric-quote-mode src-buf)))
         (evil-on (and (boundp 'evil-mode) (symbol-value 'evil-mode)))
         (evil-state-val (and (boundp 'evil-state)
                              (buffer-local-value 'evil-state src-buf)))
         (viper-on (and (boundp 'viper-mode) (symbol-value 'viper-mode)))
         (god-on (and (boundp 'god-local-mode)
                      (buffer-local-value 'god-local-mode src-buf)))
         (sp-on (and (boundp 'smartparens-mode)
                     (buffer-local-value 'smartparens-mode src-buf)))
         (paredit-on (and (boundp 'paredit-mode)
                          (buffer-local-value 'paredit-mode src-buf)))
         (corfu-on (and (boundp 'corfu-mode)
                        (buffer-local-value 'corfu-mode src-buf)))
         (company-on (and (boundp 'company-mode)
                          (buffer-local-value 'company-mode src-buf)))
         (chat-id (buffer-local-value 'eca-chat--id src-buf))
         (closed (buffer-local-value 'eca-chat--closed src-buf))
         (loading (buffer-local-value 'eca-chat--chat-loading src-buf))
         (pending (buffer-local-value 'eca-chat--pending-questions src-buf))
         (session (with-current-buffer src-buf
                    (ignore-errors (eca-session))))
         (prompt-area (with-current-buffer src-buf
                        (ignore-errors (eca-chat--prompt-area-ov))))
         (prompt-field (with-current-buffer src-buf
                         (ignore-errors (eca-chat--prompt-field-ov))))
         (prompt-content (with-current-buffer src-buf
                           (ignore-errors (eca-chat--prompt-content))))
         (pt (with-current-buffer src-buf (point)))
         (self (eca-chat--doctor-self-check src-buf))
         (hints nil))
    ;; --- compute hints ---
    (unless in-chat-p
      (push (format "Inspected buffer's `major-mode' is `%s' and is not \
derived from `eca-chat-mode'.  `eca-chat-mode' likely failed to activate." mm)
            hints))
    (when (and in-chat-p
               (not (eq ret-cmd 'eca-chat--key-pressed-return)))
      (push (format "RET is bound to `%s', not \
`eca-chat--key-pressed-return'.  Another keymap is intercepting RET — see \
\"Likely shadowing\" below." ret-cmd)
            hints))
    (when (and in-chat-p (null session))
      (push "(eca-session) returned nil from inside the chat buffer — \
the buffer is not registered to any ECA workspace." hints))
    (when (and in-chat-p (null prompt-area))
      (push "The `eca-chat-prompt-area' overlay is missing — chat buffer is \
in an inconsistent state.  Try `M-x eca-chat-reset'." hints))
    (when (and in-chat-p evil-on (eq evil-state-val 'insert))
      (push "evil-mode is in insert state.  `evil-insert-state-map' (an \
emulation map) beats major-mode maps.  If RET above is `evil-ret' / \
`newline', that is the cause." hints))
    (when (and in-chat-p pending)
      (push "An unanswered question is pending \
(`eca-chat--pending-questions' non-nil).  RET without freeform input is \
intentionally a no-op until you answer the question." hints))
    (when (and in-chat-p closed)
      (push "This chat is marked closed (`eca-chat--closed' non-nil); \
sending will raise a user-error." hints))
    (when (and in-chat-p (not (plist-get self :mode-map-ret-ok)))
      (push (format "`eca-chat-mode-map' RET is `%s', expected \
`eca-chat--key-pressed-return'.  Some code has clobbered the mode-map \
after `eca-chat' was loaded; check your user config."
                    (plist-get self :mode-map-ret))
            hints))
    (when (and in-chat-p (eq (plist-get self :cond-ok) nil))
      (push "`eca-chat--key-pressed-return' references the markdown-link \
clause before the expandable clause.  Loaded code predates commit \
`dac33d8'; pull master, restart Emacs, and `M-x byte-recompile-directory' \
if the warning persists." hints))
    (when (and in-chat-p (plist-get self :has-label)
               (not (plist-get self :label-ret-ok)))
      (push "The first expandable block label has no RET binding in its \
`keymap' text-property.  Either the loaded `eca-chat-expandable.el' \
predates commit `dac33d8' or this block was rendered before the fix was \
reloaded; start a new chat or wait for a fresh tool call to be rendered."
            hints))
    (when (and in-chat-p (plist-get self :stale-elc-p))
      (push (format "`%s' is newer than the loaded `%s'.  Recompile \
(`M-x byte-recompile-directory') or delete the stale `.elc' and restart \
Emacs." (plist-get self :source-file) (plist-get self :loaded-file))
            hints))
    ;; --- render report into temp buffer and return as string ---
    (with-temp-buffer
      (insert "### Inspected chat buffer\n\n")
      (insert (format "- buffer:            %s\n" (buffer-name src-buf)))
      (insert (format "- major-mode:        %s\n" mm))
      (insert (format "- derived from `eca-chat-mode': %s\n"
                      (if in-chat-p "yes" "NO")))
      (insert (format "- `eca-chat-parent-mode': %s\n" parent-mode))
      (insert (format "- default-directory: %s\n\n" def-dir))
      (insert "### Key bindings in chat buffer\n\n")
      (insert (format "- RET        → %s\n" (or ret-cmd "<unbound>")))
      (insert (format "- <return>   → %s\n" (or return-cmd "<unbound>")))
      (insert (format "- C-m        → %s\n\n" (or cm-cmd "<unbound>")))
      (insert "### Likely shadowing / input translation\n\n")
      (insert (format "- current-input-method:  %s\n" (or input-method "nil")))
      (insert (format "- electric-indent-mode:  %s\n" e-indent))
      (insert (format "- electric-pair-mode:    %s\n" e-pair))
      (insert (format "- electric-quote-mode:   %s\n" e-quote))
      (insert (format "- evil-mode:             %s (state=%s)\n"
                      evil-on evil-state-val))
      (insert (format "- viper-mode:            %s\n" viper-on))
      (insert (format "- god-local-mode:        %s\n" god-on))
      (insert (format "- smartparens-mode:      %s\n" sp-on))
      (insert (format "- paredit-mode:          %s\n" paredit-on))
      (insert (format "- corfu-mode:            %s\n" corfu-on))
      (insert (format "- company-mode:          %s\n\n" company-on))
      (insert "### ECA chat state\n\n")
      (insert (format "- eca-chat--id:                %s\n" chat-id))
      (insert (format "- eca-chat--closed:            %s\n" closed))
      (insert (format "- eca-chat--chat-loading:      %s\n" loading))
      (insert (format "- eca-chat--pending-questions: %d\n"
                      (length pending)))
      (insert "- (eca-session): ")
      (if session
          (insert (format "found (id=%s, roots=%S)\n\n"
                          (eca--session-id session)
                          (eca--session-workspace-folders session)))
        (insert "NIL — buffer is not registered to a workspace\n\n"))
      (insert "### Self-check\n\n")
      (insert (format "- `eca-chat-mode-map' RET → %s  %s\n"
                      (or (plist-get self :mode-map-ret) "<unbound>")
                      (if (plist-get self :mode-map-ret-ok) "✓" "✗")))
      (insert (format
               "- `eca-chat--key-pressed-return': expandable before \
markdown-link  %s\n"
               (let ((status (plist-get self :cond-ok)))
                 (cond ((eq status t) "✓")
                       ((null status) "✗")
                       (t "? (could not introspect)")))))
      (if (plist-get self :has-label)
          (insert (format "- nearest expandable label RET → %s  %s\n"
                          (let ((b (plist-get self :label-ret)))
                            (cond ((null b) "<unbound>")
                                  ((functionp b) "<toggle lambda>")
                                  (t (format "%s" b))))
                          (if (plist-get self :label-ret-ok) "✓" "✗")))
        (insert "- nearest expandable label RET: n.a. \
(no blocks rendered yet)\n"))
      (insert (format "- loaded from: %s\n"
                      (or (plist-get self :loaded-file) "<unknown>")))
      (when (plist-get self :stale-elc-p)
        (insert (format "  ⚠ source `%s' is newer than the loaded `.elc'\n"
                        (plist-get self :source-file))))
      (insert "\n")
      (insert "### Prompt overlays\n\n")
      (insert (format "- prompt-area overlay:  %s\n"
                      (if prompt-area
                          (format "%d..%d"
                                  (overlay-start prompt-area)
                                  (overlay-end prompt-area))
                        "MISSING")))
      (insert (format "- prompt-field overlay: %s\n"
                      (if prompt-field
                          (format "%d..%d"
                                  (overlay-start prompt-field)
                                  (overlay-end prompt-field))
                        "MISSING")))
      (insert (format "- point:                %d\n" pt))
      (insert (format "- (eca-chat--prompt-content): %S\n\n" prompt-content))
      (insert "### Hints\n\n")
      (if hints
          (dolist (h (nreverse hints))
            (insert "- " h "\n"))
        (insert "- No obvious issue detected by the static checks.\n"))
      (buffer-string))))

(defun eca-chat--doctor-section ()
  "Return a markdown-formatted diagnostic string for the active chat.
Auto-finds the chat buffer via `eca-chat--doctor-find-buffer'.  When
no chat buffer is available, returns a single-line notice instead.
Used by `eca-doctor'."
  (if-let* ((src-buf (eca-chat--doctor-find-buffer)))
      (eca-chat--doctor-format src-buf)
    "No chat buffer found in any running session.\n"))

(provide 'eca-chat)
;;; eca-chat.el ends here

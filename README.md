# ECA Emacs

[![MELPA](https://melpa.org/packages/eca-badge.svg)](https://melpa.org/#/eca)
[![License: Apache 2.0](https://img.shields.io/badge/License-Apache%202.0-blue.svg)](./LICENSE)

![demo](./demo.gif)

ECA (Editor Code Assistant) Emacs is an AI-powered pair-programming client for Emacs.
Inspired by lsp-mode’s JSONRPC handling, it connects to an external `eca` server process to provide interactive chat, code suggestions, context management and more.
It's everything automatic and smooth as UX and re-usability across editors is the main goal of ECA.

For more details about ECA, check [ECA server](https://github.com/editor-code-assistant/eca).

## Requirements

- Emacs 28.1 or later

### Optional

- Custom `eca` server binary
  - Server is already automatically downloaded for UX reasons unless you set `eca-custom-command`
- [whisper.el](https://github.com/natrys/whisper.el/blob/master/whisper.el) for Speech-to-Text support (optional)

## Installation

### Melpa

```
M-x package-install eca
```

### Use Package

```
(use-package eca
  :vc (:url "https://github.com/editor-code-assistant/eca-emacs" :rev :newest))
```

### Doom Emacs:

```elisp
(package! eca :recipe (:host github :repo "editor-code-assistant/eca-emacs" :files ("*.el")))
```

## Quickstart

1. Run `M-x eca` to start the eca process and initialize the workspace.
  - eca-emacs will check for `eca-custom-command`;
  - if not set, will check for a `eca` on `$PATH`;
  - if not found, will download `eca` automatically and cache it.
2. The dedicated chat window `<eca-chat>` pops up.
3. Type your prompt after the `> ` and press RET.
4. Attach more context auto completing after the `@`.

## Usage

### Unread responses

When a response finishes while its chat is not displayed in a visible frame,
the chat tab shows `●`. The `eca-workspaces` dashboard shows an unread count
for each workspace, even when folded, and `●` with an "unread response" hint
for idle unread chats. Pending approvals, questions and running prompts keep
their usual dashboard indicators instead.

Displaying the chat in any visible frame clears its unread marker; the chat
does not need focus, and you do not need to scroll to the end. Unread state
belongs to the open chat buffer and is not saved across closing or restarting
chats.

An inline chat (`eca-chat-inline-prompt`) is read in its overlay: its answer
counts as seen while the buffer of the overlay is displayed in a visible
frame, even though its chat buffer is not. It only becomes unread when that
buffer is out of view, the overlays are hidden or the overlay was dismissed,
and displaying the buffer with its overlay shown clears it.

On Doom Emacs, the workspace tabline also shows `●` before the workspaces
with an unread chat, see [Doom Emacs workspaces](#doom-emacs-workspaces).

Customize `eca-chat-tab-unread-face` for unread tabs (inherits `success`, in
bold) and `eca-workspaces-unread-face` for dashboard unread hints and counts
(inherits `success`).

### Commands

Server / process

- `eca`: Starts eca server/session + open chat
- `eca-stop`: Stop eca server/session
- `eca-restart`: Restart eca server/session
- `eca-workspaces`: live dashboard with all workspaces and chats,
  refreshed automatically as chats change state. Each chat shows its
  status (⏳ running, 🚧 pending approval, ❓ waiting answer), elapsed
  time, cost and model. Press `?` for all actions: open (`RET`), fold
  (`TAB`), new chat in any workspace (`+`), delete chat/workspace
  (`d`/`DEL`), rename (`r`), fork (`f`), compact (`C`), model/variant
  (`m`/`v`), accept/reject tool calls (`a`/`A`/`x`), stop prompt (`s`),
  resume a closed chat (`R`), refresh (`g`) and quit (`q`). When
  `eca-buttons-allow-mouse` is enabled, clicking the workspace text
  folds/unfolds it and clicking a chat switches to it
- `eca-settings`: Open the settings panel
- `eca-settings-open-menu`: Choose a settings tab (MCPs, Jobs, Providers or Global Config), also available from the ⚙ in the chat header
- `eca-mcp-toggle-server`: Filter MCP servers and start, stop, or connect one
- `eca-open-global-config`: Open ECA global config file

Chat

- `eca-chat-toggle-window`: Open/close chat
- `eca-switch-to-chat`: Switch to an active chat across sessions
- `eca-switch-to-project-chat`: Switch to a chat for the current session
- `eca-chat-select`: Select a chat for existing session
- `eca-chat-resume`: Pick a previous chat of the session to resume in a new chat, also typing `/resume` in the prompt or clicking `Resume a previous session` in a new chat. It offers the chats that aren't open, the most recently active first, telling when each was last active, its prompts, agent, model, whether it runs or is an inline chat, and its flags. Text after `/resume` filters them, and `/resume latest` resumes the most recent one right away.
- `eca-chat-new`: Start a new chat for current session/workspace folders.
- `eca-chat-rename`: Rename current chat
- `eca-chat-clear`: Clear chat messages both on server and local.
- `eca-chat-reset`: Close current chat buffer and start a new one (the chat stays on the server, resumable via `/resume` or `eca-chat-resume`)
- `eca-chat-delete`: Delete the active chat from the server without prompting (works from any buffer in the project)
- `eca-chat-select-model`: Change chat model
- `eca-chat-select-agent`: Change chat agent
- `eca-chat-cycle-agent`: Change chat agent to next available
- `eca-chat-add-context-to-system-prompt`: Add file/dirs to system prompt checking multiple modes with range support
- `eca-chat-add-context-to-user-prompt`: Add file/dirs to user prompt checking multiple modes with range support, jumping to the chat window (with prefix arg, keep point where it was)
- `eca-chat-add-filepath-to-user-prompt`: Add filepath mention only to user prompt checking multiple modes with range support, jumping to the chat window (with prefix arg, keep point where it was)
- `eca-chat-drop-context-from-system-prompt`: Drop a context from system prompt
- `eca-chat-add-flag`: Add a named flag after the nearest message block at or before point
- `eca-chat-send-prompt`: Send a prompt in chat interactively
- `eca-chat-send-prompt-at-chat` Open chat and send any prompt written there
- `eca-chat-clear-prompt`: Clear written prompt in chat
- `eca-chat-repeat-prompt`: Repeat a previously sent prompt
- `eca-chat-copy-at-point`: Copy the code block or assistant response at point
- `eca-chat-toggle-image-thumbnail`: Toggle the thumbnail of the image mention at point, also `RET` on it: a screenshot pasted in the prompt, an image file added as context, or an image mentioned in a sent message
- `eca-chat-stop-prompt`: Stop a running prompt in chat
- `eca-chat-tool-call-accept-all`: Accept all pending tool calls in chat
- `eca-chat-tool-call-accept-all-and-remember`: Accept all pending tool calls in chat and remember for session
- `eca-chat-tool-call-accept-next`: Accept next pending tool call in chat
- `eca-chat-tool-call-reject-next`: Reject next pending tool call in chat
- `eca-chat-go-to-prev-user-message`: Go to the previous user message from point
- `eca-chat-go-to-next-user-message`: Go to the next user message from point
- `eca-chat-go-to-prev-expandable-block`: Go to the previous expandable block from point
- `eca-chat-go-to-next-expandable-block`: Go to the next expandable block from point
- `eca-chat-go-to-next-attention`: Go to the next chat waiting on you (pending tool call approval or question), cycling across sessions
- `eca-chat-go-to-next-attention-in-project`: Same as `eca-chat-go-to-next-attention` but cycling only the current session chats
- `eca-chat-toggle-expandable-block`: Toggle current expandable block at point
- `eca-chat-expand-all-blocks`: Expand all expandable blocks in current chat
- `eca-chat-collapse-all-blocks`: Collapse all expandable blocks in current chat
- `eca-chat-timeline` (`C-c C-S-h` or `⌕` in the chat header): Jump to a loaded flag or message. Type any part of a flag name or message with default Emacs completion. Custom completion styles still apply. In `*Completions*` and Vertico with grouping enabled, flags come first, then your messages, newest first in each group. Long rows show the highlighted match in context. Known times stay on the right (`14:32` today, `1d 14:32` yesterday). Flag previews are for context only. Load older history first to include it in the search.
- `eca-chat-load-older-history`: Load and prepend the previous (older) page of the chat's history, also reachable via the "Load older messages" link at the top of the chat. Bound to `C-c C-S-o`.
- `eca-chat-dictate`: Dictate the prompt: tap to record and again to transcribe, or hold to talk; the ECA server transcribes with the provider of the chat's model and the text goes into the prompt, unsent. See [Voice dictation](#voice-dictation). While it records, `eca-chat-dictation-stop` (`RET`) transcribes and `eca-chat-dictation-cancel` (`C-g`) cancels.
- `eca-chat-talk`: Use whisper.el to send a prompt via voice.
- `eca-table-open`: Open the markdown table at point in a dedicated `*eca-table*` buffer where horizontal scrolling keeps the header aligned with the body, so wide tables can be read in full. Press `o` with point on any table to open it (the binding is scoped to the table, so it overrides `o` only there and works under evil/Doom too), or click `[o] open` on a wide table's action bar.
- `eca-chat-save-to-file`: Save chat to a file.

Inline prompt (chat from any buffer)

- `eca-chat-inline-prompt`: Ask ECA from any buffer, streaming the answer into a markdown-rendered overlay above point. When the buffer has no inline chat yet it asks which chat to use: an existing chat has its history forked server-side into the inline chat (keeping the original clean) or a new inline chat is created; the choice is sticky per buffer, so later calls reuse it directly (`C-u` always asks again). The active region (or current file) is attached as context, and calling it with point on an existing overlay sends a reply.
- `eca-chat-inline-reply`: Send a reply prompt for the overlay at point (`r` on the overlay)
- `eca-chat-inline-dismiss`: Dismiss the overlay at point, keeping the chat and the buffer association (`q`)
- `eca-chat-inline-stop`: Stop the running inline prompt (`s`)
- `eca-chat-inline-menu`: Transient with inline settings and extra actions (`m` on the overlay): select model/variant/agent for next inline prompts, open the backing chat, toggle overlays visibility, detach
- `eca-chat-inline-scroll-up` / `eca-chat-inline-scroll-down`: Scroll the answer viewport when it exceeds `eca-chat-inline-max-lines` (`n` / `p` on the overlay, or `C-M-v` / `C-M-S-v` anywhere in the buffer while the overlay is shown; those keep their regular behavior when there is nothing to scroll)
- `eca-chat-inline-approve-tool-call` / `eca-chat-inline-reject-tool-call`: Answer tool calls pending approval right from the overlay (`a` / `d`); questions are answered by opening the chat
- `eca-chat-inline-toggle-overlays`: Hide/show all inline overlays without dismissing them; hidden overlays keep streaming and show back on the next toggle or inline prompt
- `eca-chat-inline-open-chat`: Open the regular chat buffer behind the overlay at point (`m o`)
- `eca-chat-inline-select-model` / `eca-chat-inline-select-agent` / `eca-chat-inline-select-variant`: Quickly change the inline settings (also via `m`)
- `eca-chat-inline-detach`: Forget the buffer's inline chat association

### Variables

Server / process

- `eca-custom-command`: The `eca` server command; when nil ECA auto-downloads or uses `eca` from `$PATH`.
- `eca-server-download-method`: Method to download server (`curl` or `url-retrieve`, Emacs built-in way).
- `eca-server-download-url`: Custom URL to download the ECA server archive.
- `eca-server-fetch-timeout`: Seconds before a GitHub fetch (release check/download connection) is considered stuck.
- `eca-server-fetch-retries`: Times curl retries transient GitHub failures before eca falls back to the installed server.
- `eca-server-install-path`: Path of the downloaded ECA server binary. Each version is installed in its own directory, `versions/VERSION/` next to this path, which ECA starts it from and deletes once no process runs it anymore, so updating never deletes the binary of a running server. This path links to the version installed last, except on MS-Windows.
- `eca-server-version-file-path`: Path to the file storing the downloaded ECA server version.
- `eca-unzip-script`: Script/command template used to unzip the downloaded ECA server archive.
- `eca-extra-args`: Extra args to pass to the ECA server, e.g. `("--verbose")` or `("--log-level" "debug")`.
- `eca-min-gc-cons-threshold`: Temporary GC threshold used while processing heavy server messages.

Core / session

- `eca-before-initialize-hook`: Functions called before an ECA session is initialized.
- `eca-after-initialize-hook`: Functions called after an ECA session is initialized.
- `eca-find-root-for-buffer-function`: Function used to determine the workspace root for the current buffer.
- `eca-worktree-mode`: How ECA handles git worktrees of the same repository (`merged` or `isolated`).

Chat

- `eca-chat-parent-mode`: Set major-mode of chat parent, can be `markdown-mode`, `markdown-view-mode` or `gfm-view-mode` (default)
- `eca-chat-mode-hook`: Hooks to run after entering `eca-chat-mode`.
- `eca-chat-finished-hook`: Hooks to run after finishing a chat prompt.
- `eca-chat-tool-call-functions`: Abnormal hook run with `(session content)` when a tool call changes state (`toolCallRun`, `toolCallRunning`, `toolCalled`, `toolCallRejected`). See [Magit integration](#magit-integration).
- `eca-chat-auto-revert-changed-files`: Whether buffers visiting files edited by ECA are reverted from disk once the edit finishes (default `t`), so they show the new content without `auto-revert-mode`. Buffers with unsaved changes are never reverted.
- `eca-chat-use-side-window`: Whether the chat buffer uses a dedicated side window or a regular directional window. Ignored when `eca-chat-window-side` is `nil`.
- `eca-chat-window-side`: Where the chat appears (`left`, `right`, `top`, or `bottom`). Set to `nil` to open a chat that is not already visible on the selected frame in the selected window without creating a split. An already visible chat on that frame stays in its existing window; dedicated and minibuffer windows cannot be reused.
- `eca-chat-window-width`: Width of the chat window when on the left or right.
- `eca-chat-window-height`: Height of the chat window when on the top or bottom.
- `eca-chat-focus-on-open`: Whether to focus the chat when it opens in another window. Same-window display is already focused.
- `eca-chat-welcome-logo`: Whether to show ECA's logo above the welcome message of new chats (default `t`): an SVG image in graphic frames, braille in terminals. Style it with `eca-chat-welcome-logo-face` (the cubes) and `eca-chat-welcome-logo-prompt-face` (the prompt).
- `eca-chat-auto-add-repomap`: Whether to automatically include repoMap context when opening ECA.
- `eca-chat-auto-add-cursor`: Whether to automatically track the cursor position and add it as context. The `@cursor` context uses `eca-chat-context-cursor-unsaved-face` while its buffer has unsaved changes.
- `eca-chat-cursor-context-debounce`: Seconds to debounce updates when tracking cursor context.
- `eca-chat-prompt-separator`: Separator string between the chat content and the prompt area.
- `eca-chat-prompt-prefix`: Prompt prefix string shown before user input.
- `eca-chat-prompt-prefix-loading`: Prompt prefix string while a request is in progress.
- `eca-chat-read-only-history`: Whether the chat history/output, the `---` separator and the task area are read-only so only the progress, `@`-context and prompt input lines stay editable (default `t`). Set to `nil` to keep the whole buffer writable.
- `eca-chat-stream-flush-interval`: Seconds to buffer top-level assistant stream chunks before rendering (default `0.05`). Set to `nil` for immediate rendering.
- `eca-chat-hide-markdown-markup`: Whether to hide markdown markup in chat buffers (default `t`). Set to `nil` to keep fences/backticks visible, which may avoid fenced code blocks jumping while typing or streaming.
- `eca-chat-list-bullets`: Bullets of the items of markdown lists in chat, by nesting level (default `("•" "◦" "▪" "▫")`); `nil` keeps those of `markdown-list-item-bullets`. List markers, bullets and numbers, show with `eca-chat-list-marker-face` (grey by default), over the `markdown-list-face` of the theme.
- `eca-chat-fontify-prompt`: Whether to apply Markdown fontification to prompt text (default `t`). Set to `nil` to skip prompt-area Markdown block scans in large chat buffers.
- `eca-chat-history-page-size`: Number of newest messages to load when opening a persisted chat (default `50`). When non-nil, `eca-chat-resume` opens chats with a bounded window and shows a "Load older messages" control to page through earlier history on demand; set to `nil` to replay the entire history on open.
- `eca-chat-restore-on-restart`: Which chats `eca-restart` reopens once the server is back (default `all`): `all` reopens the chats that were open in their tab order, showing the active one first, `active` only the active chat, and `nil` none, the session then starting with a new chat. Chats reopen once the server synced its models, with their newest messages (see `eca-chat-history-page-size`) and their model, agent, variant and trust.
- `eca-chat-context-prefix`: Prefix used for context references in the chat buffer (default `@`).
- `eca-chat-filepath-prefix`: Prefix used for file path references in the chat buffer (default `#`).
- `eca-chat-expandable-block-arrows`: Whether expandable blocks like reasoning and tool calls show the open/close symbols below instead of a bar along them (default `nil`). The bar of tool calls is colored by their state, with `eca-chat-tool-call-running-face`, `eca-chat-tool-call-pending-face` (waiting for approval or running in the background), `eca-chat-tool-call-success-face` and `eca-chat-tool-call-error-face`, which stand in for their success and error symbols; subagents keep `eca-chat-subagent-tool-call-bar-face` unless they fail, and other blocks take the color of their label. Either way, blocks with nothing to expand show neither, and user messages and flags keep their bar.
- `eca-chat-expandable-block-chevrons`: Whether a chevron before their bar tells which blocks expand (default `t`): `eca-chat-expandable-block-collapsed-chevron` (default `›`) on collapsed blocks, `eca-chat-expandable-block-expanded-chevron` (default `⌄`) on expanded ones, both one column wide and shown with `eca-chat-expandable-block-chevron-face`. Top-level blocks show it in a left margin of the chat, one column wide, where clicking it expands or collapses the block, and nested blocks in the indent of their parent. No effect with `eca-chat-expandable-block-arrows`.
- `eca-chat-expandable-block-tint`: Percentage of the color of their bar in the background of expanded blocks, their label included, from their bar on (default `7`); failed tool calls take `eca-chat-expandable-block-error-tint` (default `12`), and user messages, their header included, `eca-chat-user-message-tint` of `eca-chat-user-message-bar-face` (default `10`). `0` leaves them on the default background.
- `eca-chat-expandable-block-open-symbol`: Symbol used for expandable blocks in open state, with `eca-chat-expandable-block-arrows`.
- `eca-chat-expandable-block-close-symbol`: Symbol used for expandable blocks in closed state, with `eca-chat-expandable-block-arrows`.
- `eca-chat-show-tool-call-status-symbols`: Show status symbols alongside colored bars and in background job buttons (default `nil`). Changes apply when a label is drawn or updated. When `eca-chat-expandable-block-arrows` is enabled, ordinary tool calls show status symbols regardless of this setting.
- `eca-chat-mcp-tool-call-loading-symbol`: Symbol for loading or running tools (default `⏳`).
- `eca-chat-mcp-tool-call-pending-approval-symbol`: Symbol for tools waiting for approval (default `🚧`).
- `eca-chat-mcp-tool-call-error-symbol`: Symbol for failed or rejected tools (default `✕`), shown with `eca-chat-tool-call-error-face`.
- `eca-chat-mcp-tool-call-success-symbol`: Symbol for successful tools (default `✔`), shown with `eca-chat-tool-call-success-face`.
- `eca-chat-expand-pending-approval-tools`: Whether to auto-expand tool calls that are pending approval.
- `eca-chat-shrink-called-tools`: Whether to auto-shrink tool calls after they have been executed.
- `eca-chat-fold-tool-calls`: Whether to fold each run of tool calls and thoughts under one line, like `Thought · 3 tool calls · 1 failed` (default `nil`). See [Folded tool calls](#folded-tool-calls).
- `eca-chat-tab-line`: Whether to show a tab line with chat tabs at the top of each chat window (default `t`). Each tab shows the chat status (pending approval, loading) and title.
- `eca-chat-tab-line-close-button-show`: Whether to show close buttons on ECA chat tab-line tabs (default `t`).
- `eca-chat-custom-model`: Override the model used for chat (nil = server default).
- `eca-chat-custom-agent`: Override the chat agent (nil = server default).
- `eca-chat-usage-string-format`: Controls what usage information (tokens/costs/limits/quota) is shown in the mode-line. Defaults to `(:session-tokens " / " :context-limit " (" :session-cost :quota ")")`. Subscription logins (Claude Pro/Max, ChatGPT, GitHub Copilot) have no costs and show their quota (`:quota`, e.g. `5h 42% · 7d 13%`) instead; hover it for reset times.
- `eca-chat-mode-line-format`: Controls the layout of the chat mode line. Can be a list of module keywords and literal strings, or a function for full control.
- `eca-chat-tps-format`: Format of the `:tps` mode-line module, which shows the output tokens per second of the last model response right after the elapsed time while a turn runs, e.g. `⏱ 42s… · 87 tok/s`. Defaults to `" · %d tok/s"`; remove `:tps` from `eca-chat-mode-line-format` to hide it. Once a turn ended, the line under its answer tells its time and speed (see `eca-chat-turn-usage-format`), so the mode line leaves out `:elapsed-time` and `:tps` until the next turn starts; they stay when that line tells neither, e.g. hidden.
- `eca-chat-turn-usage-format`: What the grey line under the answer of each turn tells about the turn, in order (default `(:model :time :output-tokens :tps :cost)`, e.g. `claude-sonnet-4-5 · 9.8s · 412 output tokens · 87 tok/s · $0.03`): `:model`, `:time` it took, `:output-tokens` the model generated (thinking, tool calls and subagents included), `:tps` how fast it generated them, `:input-tokens` sent to the model (cache included) and `:cost`, absent with subscription logins. The speed is the turn's, not its last response's: its output tokens over the time its responses took to generate them, so a short response, like a tool call, barely sways it; subagents are left out, as their model may differ. Hover the line for all of them. Turns of chats opened again show it too. `nil` hides it; it shows with `eca-chat-turn-usage-face`. Needs an ECA server newer than 0.174.0, which tells what turns used, and newer than 0.175.0 for the speed.
- `eca-chat-diff-tool`: How to show file diffs from chat (`smerge` or `ediff`).
- `eca-chat-tool-call-prepare-throttle`: Throttle strategy for `toolCallPrepare` events (`all` or `smart`).
- `eca-chat-tool-call-prepare-update-interval`: When using `smart` throttle, process every Nth `toolCallPrepare` update.
- `eca-chat-tool-call-approval-content-size`: Face height used for tool call approval UI text.
- `eca-chat-save-chat-initial-path`: Default initial path to save chats.
- `eca-chat-image-compact-height`: Max height in pixels of the images the assistant sends, like generated ones, until they're expanded (default `300`). A header line above each image holds its actions: `−`/`+` zoom it, `expand`/`shrink` switch it between compact and the width of the chat (`eca-chat-image-max-width`), as `RET` or a middle click on the image do, and `save` saves it.
- `eca-chat-image-start-expanded`: Whether the images the assistant sends start expanded instead of compact (default `nil`).
- `eca-chat-image-show-thumbnails`: Whether image mentions show inline as thumbnails right away (default `t`). When `nil` they show as text until `RET` toggles their thumbnail.
- `eca-chat-image-thumbnail-size`: Max width and height in pixels of image mention thumbnails (default `200`).
- `eca-chat-dictation-enabled`: Whether chats show the dictation button, before the prompt's `>`, when their model transcribes (default `t`). `eca-chat-dictate` works without it.
- `eca-chat-dictation-symbol` / `eca-chat-dictation-symbol-tty`: The dictation button on graphic frames whose fonts draw it (default `🎤`), and on terminals or where no font has a real glyph for it (default `mic`). `🎤` shows as an emoji, with your emoji font, like Apple Color Emoji or Noto Color Emoji. Symbols that Unicode shows as text by default, like `🎙`, get a text font instead, when one has them, and on macOS never Apple Color Emoji. Shown with `eca-chat-dictation-face`, and `eca-chat-dictation-recording-face` while recording.
- `eca-chat-dictation-language`: The language you dictate in, an ISO-639-1 code like `"en"`; `nil` (default) uses the server's `transcription.language`, else the provider detects it.
- `eca-chat-dictation-max-seconds`: The longest dictation, transcribed once it's reached (default `300`).
- `eca-chat-dictation-hold-delay`: Seconds within which a held key or button counts as held, not tapped (default `0.7`). It must exceed your system's delay before keys repeat, as Emacs sees no key releases, only the key repeating.
- `eca-chat-dictation-release-delay`: Seconds the held key may not repeat before it counts as released (default `0.25`).
- `eca-chat-dictation-record-command`: How to record the microphone: `nil` (default) uses ffmpeg, else sox's `rec`, else `arecord`; a function gets the WAV file to write and returns the command.
- `eca-chat-dictation-ffmpeg-input`: The `(FORMAT . DEVICE)` ffmpeg records from; `nil` (default) picks the default microphone: `pulse` or `alsa` on GNU/Linux, `avfoundation` on macOS, the first `dshow` audio device on Windows.

Completion

- `eca-completion-idle-delay`: Idle delay before triggering inline completion (0 = immediate, nil = disabled).
- `eca-completion-syntax-highlight`: Whether to syntax-highlight the inline ghost-text suggestion using the buffer's `major-mode` (default `t`).
- `eca-completion-overlay-dim-ratio`: Float in `[0.0, 1.0]` controlling how far each fontified span's foreground is blended toward the default background; lower values yield a more dimmed "ghost" look (default `0.5`, `nil` disables dimming). Effective only when `eca-completion-syntax-highlight` is non-nil.

Inline prompt

- `eca-chat-inline-max-lines`: Viewport height of the inline overlay in lines; longer answers scroll with `C-M-v`/`C-M-S-v` (auto-follows the tail while streaming, jumps to the head when finished). `nil` for no limit.
- `eca-chat-inline-wrap-column`: Column the inline answer is hard word-wrapped at; `nil` (default) wraps at the width of the window showing the buffer.
- `eca-chat-inline-dwim-contexts`: Whether to attach the active region (or current file) as context to inline prompts.
- `eca-chat-inline-model` / `eca-chat-inline-agent` / `eca-chat-inline-variant`: Model, agent and variant for inline chats, independent from regular chats; `nil` (default) lets the server decide (its `chatInline` config, the forked chat's selection, then the defaults).

Rewrite

- `eca-rewrite-prompt-prefix`: Text automatically prefixed to rewrite prompts.
- `eca-rewrite-finish-prefix`: Prefix text shown in the buffer when a rewrite finishes.
- `eca-rewrite-diff-tool`: Diff tool for rewrite overlays (`simple-diff` or `ediff`).
- `eca-rewrite-finished-action`: Action to take when a rewrite finishes (`show-overlay-actions`, `accept`, `diff`, `merge`).
- `eca-rewrite-on-finished-hook`: Hook run after a rewrite finishes, receiving the overlay as argument.

Settings

- `eca-settings-tab-line`: Whether to show a tab line in settings buffers (default `t`).
- `eca-settings-display-params`: Display parameters for the settings panel side window.

Doom Emacs

- `eca-doom-workspace-tabs`: Whether to decorate the Doom workspace tabline with the ECA session status of each workspace (default `t`).
- `eca-doom-stop-session-on-workspace-kill`: Whether killing a Doom workspace also stops the ECA session related to it, when no other workspace refers to that session (default `t`).

MCP

API / requests

- `eca-api-response-timeout`: Maximum time to wait (seconds) for synchronous API responses.
- `eca-api-request-while-no-input-may-block`: If non-nil, `eca-api-request-while-no-input` may block even when `non-essential` is set.

UI / misc

- `eca-buttons-allow-mouse`: Whether ECA buttons can be clicked with the mouse. Buttons are drawn as pills: their text in the color of their face, on a background tinted by it, which follows theme switches. Links, like file paths and URLs, keep their look.

### Keybindings

You can access the transient menu with common commands via `M-x eca-transient-menu` or by pressing `C-c .` in ECA windows.

#### Manual keybindings

| Feature                                        | key                                |
|-----------------------------------------------|------------------------------------|
| Chat: clear                                   | <kbd>C-c</kbd> <kbd>C-l</kbd>      |
| Chat: reset                                   | <kbd>C-c</kbd> <kbd>C-k</kbd>      |
| Chat: toggle trust                            | <kbd>C-c</kbd> <kbd>C-t</kbd>      |
| Chat: dictate (tap, or hold to talk)          | <kbd>C-c</kbd> <kbd>C-SPC</kbd>    |
| Chat: talk (whisper.el)                       | <kbd>C-c</kbd> <kbd>C-S-t</kbd>    |
| Chat: select agent                            | <kbd>C-c</kbd> <kbd>C-S-b</kbd>    |
| Chat: cycle agent                             | <kbd>C-c</kbd> <kbd>C-b</kbd>      |
| Chat: select model                            | <kbd>C-c</kbd> <kbd>C-m</kbd>      |
| Chat: toggle MCP server                       | <kbd>C-c</kbd> <kbd>C-S-m</kbd>    |
| Chat: new chat                                | <kbd>C-c</kbd> <kbd>C-n</kbd>      |
| Chat: select chat                             | <kbd>C-c</kbd> <kbd>C-f</kbd>      |
| Chat: repeat last prompt                      | <kbd>C-c</kbd> <kbd>C-p</kbd>      |
| Chat: clear prompt                            | <kbd>C-c</kbd> <kbd>C-d</kbd>      |
| Chat: copy at point                           | <kbd>C-c</kbd> <kbd>C-w</kbd>      |
| Chat: timeline                                | <kbd>C-c</kbd> <kbd>C-S-h</kbd>    |
| Chat: send prompt at chat buffer              | <kbd>C-c</kbd> <kbd>C-RET</kbd>    |
| Chat: accept all pending tool calls           | <kbd>C-c</kbd> <kbd>C-a</kbd>      |
| Chat: accept next pending tool call           | <kbd>C-c</kbd> <kbd>C-S-a</kbd>    |
| Chat: accept all tool calls and remember      | <kbd>C-c</kbd> <kbd>C-y</kbd>      |
| Chat: reject next pending tool call           | <kbd>C-c</kbd> <kbd>C-r</kbd>      |
| Chat: rename chat                             | <kbd>C-c</kbd> <kbd>C-S-r</kbd>    |
| Chat: prev prompt history                     | <kbd>C-↑</kbd>                     |
| Chat: next prompt history                     | <kbd>C-↓</kbd>                     |
| Chat: go to prev tool / diff / reason block   | <kbd>C-c</kbd> <kbd>↑</kbd>        |
| Chat: go to next tool / diff / reason block   | <kbd>C-c</kbd> <kbd>↓</kbd>        |
| Chat: go to prev user message                 | <kbd>C-c</kbd> <kbd>C-↑</kbd>      |
| Chat: go to next user message                 | <kbd>C-c</kbd> <kbd>C-↓</kbd>      |
| Chat: toggle expandable content at point      | <kbd>C-c</kbd> <kbd>Tab</kbd>      |
| Chat: expand/shrink image at point (or last)  | <kbd>C-c</kbd> <kbd>C-z</kbd> <kbd>t</kbd> |
| Chat: zoom in/out image at point (or last)    | <kbd>C-c</kbd> <kbd>C-z</kbd> <kbd>+</kbd> / <kbd>-</kbd> |
| Chat: reset image size at point (or last)     | <kbd>C-c</kbd> <kbd>C-z</kbd> <kbd>0</kbd> |
| Chat: save image at point (or last)           | <kbd>C-c</kbd> <kbd>C-z</kbd> <kbd>s</kbd> |
| Chat: open transient menu                     | <kbd>C-c</kbd> <kbd>.</kbd>        |
| Chat: go to settings                          | <kbd>C-c</kbd> <kbd>C-,</kbd>      |
| Settings: close panel, including Global Config | <kbd>C-c</kbd> <kbd>C-,</kbd>      |
| Settings: refresh current read-only tab        | <kbd>g</kbd>                        |
| Settings: close panel from a read-only tab     | <kbd>q</kbd> (default `quit-window` binding) |
| Settings: open transient menu                 | <kbd>C-c</kbd> <kbd>.</kbd>        |
| MCPs tab: show/hide the details of a server   | <kbd>RET</kbd> / <kbd>TAB</kbd>    |
| MCPs tab: start, stop, retry or connect       | <kbd>s</kbd>                        |
| MCPs tab: enable/disable in the config        | <kbd>e</kbd>                        |
| MCPs tab: edit the URL or command             | <kbd>E</kbd>                        |
| MCPs tab: remove from the config              | <kbd>D</kbd>                        |
| MCPs tab: logout                              | <kbd>L</kbd>                        |
| MCPs tab: add a server                        | <kbd>+</kbd>                        |
| MCPs tab: next/previous server                | <kbd>n</kbd> / <kbd>p</kbd>        |

## Features

Check detailed features [here](https://eca.dev/features/).

### Rewrite

Select a text and call `eca-rewrite`, after rewrite is finish, call any action on the overlay.

### Inline prompt

Call `eca-chat-inline-prompt` from any buffer to ask about the region or code at point without leaving it: the answer streams into an overlay above point while the conversation lives in a regular ECA chat. The answer is rendered as markdown like the chat (markup hidden per `eca-chat-hide-markdown-markup`, code blocks natively highlighted), word-wrapped to the window width (`eca-chat-inline-wrap-column`) inside a viewport of `eca-chat-inline-max-lines` lines, scrollable with `n`/`p` on the overlay (or `C-M-v`/`C-M-S-v` from anywhere in the buffer). The first use picks the backing chat (an existing chat forked server-side, or a new one) and keeps it associated with the buffer, so replies (`r` on the overlay) continue the same conversation; `C-u` forces picking the chat again. Use `a`/`d` to approve/reject tool calls, `q` to dismiss the overlay and `m` for a menu with more actions: select the model/variant/agent used by inline prompts (also pinnable via `eca-chat-inline-model`, `eca-chat-inline-agent` and `eca-chat-inline-variant`), open the backing chat, or toggle overlays visibility (`eca-chat-inline-toggle-overlays`).

### Code completion

Enable `eca-completion-mode` and call `eca-complete`.

### Voice dictation

Speak your prompt instead of typing it. When the chat's model can transcribe audio (an OpenAI model with a ChatGPT login or an API key, or a Claude model with a Claude Max login), a `🎤` button shows before the prompt's `>`:

- Click it to record and click again to transcribe, or hold it down while you talk and release it.
- Or press <kbd>C-c</kbd> <kbd>C-SPC</kbd> (`eca-chat-dictate`): tap it to record and again to transcribe, or hold it while you talk. Emacs sees no key releases, only the key repeating while held, so a hold is told from a tap by `eca-chat-dictation-hold-delay`.
- While it records, the button shows for how long, `RET` transcribes and `C-g` cancels; `⏳` shows while the server transcribes.

The ECA server transcribes the recording with the provider of the chat's model, with the login or key you already have, and the text goes into the prompt at point, unsent, for you to review. Recording needs `ffmpeg` (or sox's `rec`, or `arecord`); see `eca-chat-dictation-ffmpeg-input` to pick a microphone and `eca-chat-dictation-record-command` for another recorder. It needs an ECA server newer than 0.175.1.

### Speech-to-Text with whisper.el (Talk)

To transcribe offline instead, with [whisper.el](https://github.com/natrys/whisper.el/blob/master/whisper.el) installed, use the `eca-chat-talk`
command (or the <kbd>C-c</kbd> <kbd>C-S-t</kbd> keybinding) to talk to the Editor Code
Assistant. This will record audio until you press `RET`. Then, the
recorded audio will be transcribed to text, placed into the chat
buffer and sent.

We recommend to use the `small`, it is a good trade-off between
accuracy and transcription speed.

```elisp
(use-package whisper
  :custom
  (whisper-model "small"))
```

### Folded tool calls

Fold each run of tool calls and thoughts under one line, like
`Thought · 3 tool calls · 1 failed`, while it runs and in resumed chats:

```elisp
(setq eca-chat-fold-tool-calls t)
```

<kbd>RET</kbd>, <kbd>Tab</kbd> or a click on the line shows its blocks, and hides
them again. They always show while one of them waits for your approval or answer.
Changing the option applies to the blocks added from then on. Customize the line
with `eca-chat-fold-label-face`.

### Custom workspaces

Calling `M-x eca` with prefix `C-u` will ask for what workspaces to start the process.

### Doom Emacs workspaces

On Doom Emacs, chat buffers are "real" buffers: they show up in the workspace
buffer list and Doom never swaps them for the fallback buffer (e.g. when a
workspace is killed and the previous one, showing a chat, is restored).

With the `:ui workspaces` module, the workspace tabline is colored with the
ECA session status of each workspace: orange when a chat waits on you (pending
approval or question), dim yellow while a chat is running. A workspace with an
[unread response](#unread-responses) shows a green `●` before its name, and
its name is green too unless one of those colors applies. Customize the
colors via the `eca-doom-workspace-tab-attention-face`,
`eca-doom-workspace-tab-running-face` and `eca-doom-workspace-tab-unread-face`
faces, or disable with:

```elisp
(setq eca-doom-workspace-tabs nil)
```

Killing a workspace (`SPC TAB d`) also stops the ECA session related to it,
unless another workspace still refers to that session. Its chats remain
resumable server-side. Disable with:

```elisp
(setq eca-doom-stop-session-on-workspace-kill nil)
```

### Magit integration

ECA reverts the buffers visiting the files it edits (see
`eca-chat-auto-revert-changed-files`), but it does not refresh magit or other
buffers by itself. `eca-chat-tool-call-functions` runs every time a tool call
changes state, so you can decide when to refresh. This keeps a magit status
buffer next to the chat in sync after each file edit, except while you are
reading it:

```elisp
(defun my/eca-refresh-magit (_session content)
  (let ((details (plist-get content :details)))
    (when (and (equal (plist-get content :type) "toolCalled")
               (equal (plist-get details :type) "fileChange")
               (not (with-current-buffer (window-buffer)
                      (derived-mode-p 'magit-mode))))
      (let ((default-directory (file-name-directory (plist-get details :path))))
        (magit-refresh-all)))))

(add-hook 'eca-chat-tool-call-functions #'my/eca-refresh-magit)
```

`content` is the raw tool call plist: `:type`, `:id`, `:name`, `:server`,
`:arguments`, `:details` and, once finished, `:outputs` and `:error`. File
edits have `:details` with `:type` `"fileChange"`, `:path`, `:diff`,
`:linesAdded` and `:linesRemoved`. The hook runs with the chat buffer current
and only for live notifications, not when history is loaded.

## TRAMP / remote hosts

ECA can run when the current buffer is on a remote file (TRAMP: Docker, SSH, etc.). In
that case eca-emacs starts the ECA server on the remote host using TRAMP’s process
file handler, so the server runs where your project files live.

Auto-install of the ECA binary is **local only**. On a remote host you must either
install the `eca` binary on the remote machine so it appears on `PATH`, or point
`eca-custom-command` at the remote binary. See the [installation
guide](https://eca.dev/installation/) for how to install `eca`. To use a specific
path on the remote, set for example:

```elisp
(setq eca-custom-command '("/workspace/.local/bin/eca" "server"))
```

**Path translation:** by default, eca-emacs derives local-to-remote path prefix
mappings from your TRAMP workspace folders so file URIs sent to the server match
paths inside the container or remote host. For manual control, set
`eca-local-to-remote-prefix-map`, for example:

```elisp
(setq eca-local-to-remote-prefix-map
      '(("/Users/me/dev/project" . "/workspace/project")))
```

## Sandboxing

You can run the eca server under any sandbox tool that wraps a command
(firejail, bubblewrap, jai, docker, etc.) without writing a separate
launcher script. Configure `eca-process-wrapper-function` to prepend the
sandbox invocation in elisp. The function is called with the resolved
command (already including `eca-extra-args`) and the list of absolute
workspace folder paths that ECA will operate on, so it can dynamically
whitelist the directories the server needs.

When the sandbox tool hides or remaps the host PID, also set
`eca-send-process-id` to `nil`; otherwise the server's parent-process
watchdog would see an invalid PID and shut down right after startup.

<details>
<summary><strong>Example: jai</strong></summary>

[jai](https://jai.scs.stanford.edu/) is a lightweight Linux sandbox that
hides processes, environment variables, and any directory not explicitly
whitelisted with `-d`.

```elisp
(defun my/eca-jail-wrapper (command roots)
  "Wrap the eca server COMMAND with `jai', exposing ROOTS."
  (append (list "jai" "-j" "eca"
                "-D"                       ; do not expose $CWD
                "--unsetenv=*"             ; hide all environment vars
                "--setenv" "TERM")
          ;; Workspace roots picked at session startup.
          (cl-loop for d in roots
                   append (list "-d" (expand-file-name d)))
          ;; Always-needed directories for ECA itself.
          (list "-d" (expand-file-name "~/.config/eca/")
                "-d" (expand-file-name "~/.cache/eca/")
                "-d" (expand-file-name "~/.emacs.d/"))
          command))

(setq eca-process-wrapper-function #'my/eca-jail-wrapper)
(setq eca-send-process-id nil)
```

</details>

<details>
<summary><strong>Example: firejail</strong></summary>

The same shape works for any wrapper. Replace the `jai` prefix and flags:

```elisp
(defun my/eca-firejail-wrapper (command roots)
  (append (list "firejail" "--quiet"
                (format "--whitelist=%s" (expand-file-name "~/.config/eca"))
                (format "--whitelist=%s" (expand-file-name "~/.cache/eca")))
          (cl-loop for d in roots
                   append (list (format "--whitelist=%s"
                                        (expand-file-name d))))
          command))

(setq eca-process-wrapper-function #'my/eca-firejail-wrapper)
(setq eca-send-process-id nil)
```

</details>

### Limitations

- Sandbox tools that seal their directory whitelist at startup (jai,
  firejail's `--whitelist`, etc.) won't honor a workspace root added
  later in the same session. eca-emacs still sends
  `workspace/didChangeWorkspaceFolders` to the server when a root is
  added via `eca-chat-add-workspace-root` or the `[+]` mode-line button,
  but the sandbox itself blocks the new path. Workaround: launch ECA
  with `C-u M-x eca` and pre-select every root you intend to use.
- The wrapper function runs once per server start. Restart the eca
  session (`M-x eca-process-stop` then `M-x eca`) after editing it.

## Troubleshooting

Check before the [server troubleshooting](https://eca.dev/troubleshooting/).

### Debugging Steps

1. **Verify environment**: Check what environment variables are available to Emacs:
   ```elisp
   M-x eval-expression RET process-environment RET
   ```

2. **Test ECA manually**: Try running ECA from terminal to verify it works:
   ```bash
   eca --help
   ```
4. **Reset ECA**: Clear the workspace and restart:
   ```
   M-x eca-chat-reset
   M-x eca  ; Start fresh
   ```

### ECA Server Connection Issues

#### Problem: ECA server fails to start or connect

1. **Check ECA installation**: Verify ECA is available on your PATH or set `eca-custom-command`:
   ```elisp
   (setq eca-custom-command '("/path/to/your/eca/binary" "server"))
   ```

2. **Enable debug logging**: Add extra arguments for debugging:
   ```elisp
   (setq eca-extra-args '("--verbose" "--log-level" "debug"))
   ```

3. **Check environment variables**: Test if your API keys are available in Emacs:
   ```elisp
   M-x eval-expression RET (getenv "ANTHROPIC_API_KEY") RET
   ```

### Env vars not available

#### Solution: Use exec-path-from-shell

Install and configure `exec-path-from-shell` to import your shell environment into Emacs:

```elisp
(use-package exec-path-from-shell
  :init
  ;; Specify the environment variables ECA needs
  (setq exec-path-from-shell-variables
        '("ANTHROPIC_API_KEY"
          "OPENAI_API_KEY"
          "OLLAMA_API_BASE"
          "OPENAI_API_URL"
          "ANTHROPIC_API_URL"
          "ECA_CONFIG"
          "XDG_CONFIG_HOME"
          "PATH"
          "MANPATH"))
  ;; For macOS and Linux GUI environments
  (when (memq window-system '(mac ns x))
    (exec-path-from-shell-initialize)))
```

### Performance

#### Flyspell Performance in ECA Chat

see - this [comment](https://github.com/editor-code-assistant/eca-emacs/pull/42#issuecomment-3292134511)

If Flyspell is causing slowdowns during LLM streaming, you can enable spell-checking only while typing and disable it on submit by adding this to your personal Emacs config:


``` emacs-lisp

(defun my/eca-chat-flyspell-setup ()
  "Enable Flyspell during typing and disable on submit in `eca-chat-mode`."
  (when (derived-mode-p 'eca-chat-mode)
    ;; Disable Flyspell when submitting prompts
    (add-hook 'pre-command-hook
              (lambda ()
                (when (and (memq this-command '(eca-chat--key-pressed-return
                                                eca-chat-send-prompt-at-chat))
                           flyspell-mode)
                  (flyspell-mode -1)))
              nil t)
    ;; Re-enable Flyspell when typing
    (add-hook 'pre-command-hook
              (lambda ()
                (when (and (eq this-command 'self-insert-command)
                           (not flyspell-mode))
                  (flyspell-mode 1)))
              nil t)))

(add-hook 'eca-chat-mode-hook #'my/eca-chat-flyspell-setup)
```

How it works:

Submit (Enter/Return): Disables Flyspell just before sending your prompt or programmatic send, preventing spell-checking overhead during streaming.

Typing: Re-enables Flyspell on any character insertion (self-insert-command), giving you real-time spell checking while composing.

## Contributing 💙

Contributions are very welcome, please open a issue for discussion or pull request.

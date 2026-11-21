;;; pi-coding-agent-ui.el --- Shared state, faces, and UI primitives -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nouri

;; Author: Daniel Nouri <daniel.nouri@gmail.com>
;; Maintainer: Daniel Nouri <daniel.nouri@gmail.com>
;; URL: https://github.com/dnouri/pi-coding-agent

;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Foundation module for pi-coding-agent: shared state, faces, customization,
;; buffer management, display primitives, header-line, and major modes.
;;
;; This is the base layer that all other pi-coding-agent modules require.
;; It provides:
;; - Customization options and face definitions
;; - Buffer-local session variables (the shared mutable state)
;; - Buffer creation, naming, and navigation
;; - Display primitives (append-to-chat, scroll preservation, separators)
;; - Header-line formatting and activity phases
;; - Sending infrastructure (send-prompt, abort-send)
;; - Major mode definitions (chat-mode, input-mode)

;;; Code:

(require 'pi-coding-agent-core)
(require 'cl-lib)
(require 'project)
(require 'md-ts-mode)
(require 'pi-coding-agent-grammars)
(require 'color)
(require 'diff-mode)


;; Forward declarations: keymaps bind functions defined in other modules.
;; Grouped by target module for easy cross-referencing.

;; pi-coding-agent-render.el (chat buffer commands)
(declare-function pi-coding-agent-toggle-tool-section "pi-coding-agent-render")
(declare-function pi-coding-agent-shell-command-at-point "pi-coding-agent-render")
(declare-function pi-coding-agent-visit-file "pi-coding-agent-render")
(declare-function pi-coding-agent-open-at-point "pi-coding-agent-render")
(declare-function pi-coding-agent--dispatch-button "pi-coding-agent-render")
(declare-function pi-coding-agent--cleanup-on-kill "pi-coding-agent-render")
(declare-function pi-coding-agent--restore-tool-properties "pi-coding-agent-render")
(declare-function pi-coding-agent--tool-block-overlay "pi-coding-agent-render")
(declare-function pi-coding-agent--maybe-refresh-hot-tail-tables "pi-coding-agent-table")
(declare-function pi-coding-agent--jit-decorate-tables "pi-coding-agent-table")

;; pi-coding-agent-input.el (input buffer commands)
(declare-function pi-coding-agent-quit "pi-coding-agent-input")
(declare-function pi-coding-agent-send "pi-coding-agent-input")
(declare-function pi-coding-agent-abort "pi-coding-agent-input")
(declare-function pi-coding-agent-previous-input "pi-coding-agent-input")
(declare-function pi-coding-agent-next-input "pi-coding-agent-input")
(declare-function pi-coding-agent-history-isearch-backward "pi-coding-agent-input")
(declare-function pi-coding-agent-queue-steering "pi-coding-agent-input")
(declare-function pi-coding-agent-input-mode "pi-coding-agent-input")
(declare-function pi-coding-agent-smart-yank "pi-coding-agent-input")
(declare-function pi-coding-agent-attach-clipboard-image "pi-coding-agent-input")
(declare-function pi-coding-agent-remove-image-at-point "pi-coding-agent-input")
(declare-function pi-coding-agent-input-newline-or-preview "pi-coding-agent-input")
(declare-function pi-coding-agent--serialize-image-envelope
                  "pi-coding-agent-input" (envelope))
(declare-function pi-coding-agent--prepare-image-envelope-for-rpc
                  "pi-coding-agent-input" (envelope))
(declare-function pi-coding-agent--image-envelope-draft
                  "pi-coding-agent-input" (envelope))

;; Optional Agent Workspace integration.
(declare-function cabins-agent-workspace-open-temporary-workbench
                  "cabins-agent-workspace" (buffer))

;; pi-coding-agent-menu.el (menu and session commands)
(declare-function pi-coding-agent-menu "pi-coding-agent-menu")
(declare-function pi-coding-agent-new-session "pi-coding-agent-menu")
(declare-function pi-coding-agent-resume-session "pi-coding-agent-menu")
(declare-function pi-coding-agent-export-html "pi-coding-agent-menu")
(declare-function pi-coding-agent-compact "pi-coding-agent-menu")
(declare-function pi-coding-agent-select-model "pi-coding-agent-menu")
(declare-function pi-coding-agent-cycle-thinking "pi-coding-agent-menu")
(declare-function pi-coding-agent-fork-at-point "pi-coding-agent-menu")
(declare-function pi-coding-agent-copy-last-message "pi-coding-agent-menu")

;;;; Customization Group

(defgroup pi-coding-agent nil
  "Emacs frontend for pi coding agent."
  :group 'tools
  :prefix "pi-coding-agent-")

;;;; Customization

(defcustom pi-coding-agent-executable '("pi")
  "Command to invoke the pi binary, as a list of strings.
The first element is the program; remaining elements are passed
before \"--mode rpc\", `pi-coding-agent-extra-args', and the project
trust flag selected by `pi-coding-agent-project-trust-policy'.

For npx users:
  (setq pi-coding-agent-executable
        \\='(\"npx\" \"-y\" \"@earendil-works/pi-coding-agent@latest\"))"
  :type '(repeat string)
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-project-trust-policy 'approve
  "How to pass Pi project trust flags when starting RPC sessions.
Pi does not show its built-in project trust prompt in RPC mode.  The
Emacs frontend therefore approves project-local Pi inputs by default so
`.pi' prompts, skills, settings, themes, and extensions are available.

Allowed values are:
- `approve'     Pass --approve and trust project-local files for this run.
- `default'     Pass no trust flag and let Pi use trust.json and
                defaultProjectTrust.
- `no-approve'  Pass --no-approve and ignore project-local files for this run."
  :type '(choice (const :tag "Approve project-local files" approve)
                 (const :tag "Use Pi's trust default" default)
                 (const :tag "Ignore project-local files" no-approve))
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-rpc-timeout 30
  "Default timeout in seconds for synchronous RPC calls.
Some operations like model loading may need more time."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-input-window-height 10
  "Height of the input window.
An integer specifies an absolute number of lines.
A float between 0.0 and 1.0 (exclusive) specifies a fraction of the
total window height, e.g. 0.3 means 30% for input."
  :type '(choice (natnum :tag "Lines")
                 (float :tag "Fraction (0.0–1.0)"))
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-follow-tail-padding-lines nil
  "Complete visual lines kept below the last non-blank output line.
A positive integer pins following Output windows above this fixed breathing
room.  Nil or zero preserves Pi's natural tail-following behavior.  Very small
windows reduce the effective padding so at least one content line remains
visible.

This option may be set buffer-locally by integrations such as Agent Workspace."
  :type '(choice (const :tag "Disabled" nil)
                 (natnum :tag "Padding lines"))
  :group 'pi-coding-agent)
(make-variable-buffer-local 'pi-coding-agent-follow-tail-padding-lines)

(defcustom pi-coding-agent-streaming-scroll-context-lines nil
  "Obsolete block-start context setting.
Block-scoped streaming reanchoring has been removed.  Use
`pi-coding-agent-follow-tail-padding-lines' for fixed tail breathing room."
  :type '(choice (const :tag "Disabled" nil)
                 (natnum :tag "Context lines"))
  :group 'pi-coding-agent)
(make-obsolete-variable
 'pi-coding-agent-streaming-scroll-context-lines
 'pi-coding-agent-follow-tail-padding-lines
 "2026-10-20")

(defvar pi-coding-agent--legacy-scroll-warning-shown nil
  "Non-nil after warning about the obsolete block reanchor setting.")

(defun pi-coding-agent--warn-obsolete-scroll-setting ()
  "Warn once when the obsolete block reanchor setting is still enabled."
  (when (and (not pi-coding-agent--legacy-scroll-warning-shown)
             (boundp 'pi-coding-agent-streaming-scroll-context-lines)
             (symbol-value 'pi-coding-agent-streaming-scroll-context-lines))
    (setq pi-coding-agent--legacy-scroll-warning-shown t)
    (display-warning
     'pi-coding-agent
     (concat
      "`pi-coding-agent-streaming-scroll-context-lines' no longer reanchors "
      "streaming blocks; use `pi-coding-agent-follow-tail-padding-lines' "
      "for fixed tail breathing room.")
     :warning)))

(defcustom pi-coding-agent-parser-lifecycle-enabled t
  "Whether Pi chat buffers reclaim local Tree-sitter parsers from cold history.
The buffer-wide Markdown parsers and all unrecognized parser ownership remain
untouched.  This option may be set buffer-locally for A/B comparison."
  :type 'boolean
  :group 'pi-coding-agent)
(make-variable-buffer-local 'pi-coding-agent-parser-lifecycle-enabled)

(defcustom pi-coding-agent-parser-reconcile-delay 0.1
  "Seconds before a Pi chat buffer reconciles local parser ownership."
  :type 'number
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-parser-visible-margin-heights 1
  "Window heights retained around visible Pi chat content."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-parser-hot-tail-max-bytes (* 32 1024)
  "Maximum recent hot-tail bytes that retain local parsers.
Visible windows and actively updated tool blocks are retained independently."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-parser-lifecycle-metrics-functions nil
  "Functions called after Pi local parser reconciliation.
Each function receives CHAT-BUFFER, BEFORE-COUNT, AFTER-COUNT,
RECLAIMED-COUNT and RETAINED-RANGES."
  :type 'hook
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-cross-read-batching-enabled t
  "Whether compatible Pi deltas may be combined across process reads.
This option may be set buffer-locally in the chat buffer associated with a
process."
  :type 'boolean
  :group 'pi-coding-agent)
(make-variable-buffer-local 'pi-coding-agent-cross-read-batching-enabled)

(defcustom pi-coding-agent-cross-read-batching-delay 0.033
  "Maximum seconds a mergeable Pi delta may wait for an adjacent delta."
  :type 'number
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-cross-read-batching-metrics-functions nil
  "Functions called after a pending cross-read delta is dispatched.
Each function receives PROCESS, MERGED-EVENT-COUNT and REASON."
  :type 'hook
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-activity-phase-functions nil
  "Functions called after a session activity phase is applied.
Each function is called with five arguments:

  CHAT-BUFFER INPUT-BUFFER OLD-PHASE NEW-PHASE REASON

NEW-PHASE is one of \"thinking\", \"replying\", \"running\",
\"compact\", or \"idle\".  INPUT-BUFFER may be nil or dead during
session teardown.

REASON is one of `phase-change', `reset', `teardown',
`input-link', or `input-unlink'.  This lets handlers distinguish a
real session phase change from buffer lifecycle events that merely
reapply or clean up buffer-local UI.

This is an abnormal hook.  Functions should be idempotent because
pi-coding-agent may call them again with the same OLD-PHASE and
NEW-PHASE when session buffers are relinked or reset."
  :type 'hook
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-separator-width 72
  "Total width of section separators in chat buffer."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-tool-preview-lines 10
  "Maximum visual lines to show before collapsing tool output."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-bash-preview-lines 5
  "Maximum visual lines to show for bash output before collapsing.
Bash output is typically more verbose, so fewer lines are shown."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-preview-max-bytes 51200
  "Maximum bytes for tool output preview (50KB default).
Prevents huge single-line outputs from blowing up the chat buffer."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-output-image-max-width 320
  "Maximum displayed width in pixels for native images in Agent Output."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-output-image-max-height 240
  "Maximum displayed height in pixels for native images in Agent Output."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-output-image-max-base64-bytes (* 9 512 1024)
  "Largest base64 image payload decoded for Agent Output display.
Larger native image blocks retain their compact textual fallback."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-context-warning-threshold 70
  "Context usage percentage at which to show warning color."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-context-error-threshold 90
  "Context usage percentage at which to show error color."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-visit-file-other-window t
  "Whether RET requests the native opener for another window.
When non-nil, RET on a strict tool row, plain path reference, or local Markdown
link label calls `find-file-other-window'; when nil, it calls `find-file'.  A
prefix argument inverts that request.  Emacs display policy may redirect the
final window placement."
  :type 'boolean
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-input-markdown-highlighting t
  "Whether to enable markdown syntax highlighting in the input buffer.
When non-nil, the input buffer gets tree-sitter markdown highlighting
\(bold, italic, code spans, fenced blocks) while keeping raw markdown
markup visible.  When nil, the input buffer uses plain `text-mode'.

Takes effect for new sessions; existing input buffers keep their mode."
  :type 'boolean
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-copy-raw-markdown nil
  "Whether to copy raw markdown from the chat buffer.
When non-nil, copy commands (`kill-ring-save', `kill-region') preserve
raw markdown — bold markers (**), backticks, code fences, and setext
underlines are kept.  Useful for pasting into docs or other markdown-aware
contexts.

When nil (the default), only the visible text is copied."
  :type 'boolean
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-normalize-markdown-wrappers t
  "Whether to normalize whole-response Markdown fences in Agent Output.
When non-nil, an assistant text response beginning with a `markdown' or `md'
fence is presented as Markdown rather than as one outer code block.  Canonical
messages and persisted session data are never changed."
  :type 'boolean
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-extension-status-faces nil
  "Alist mapping extension status keys to faces in the header line.
Keys are exact `statusKey' strings sent by extension `setStatus' requests,
not necessarily extension package names.  Hovering header status text shows
the key to use here.  Values are face symbols or face attribute plists
accepted by `propertize'.

For example:
  \='((\"sub-status:usage\" . (:foreground \"#c6a0f6\"))
    (\"solveit-mode\" . warning))"
  :type '(alist :key-type string
                :value-type (choice (face :tag "Face")
                                     (plist :tag "Face attributes"
                                            :key-type symbol
                                            :value-type sexp)))
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-quit-without-confirmation nil
  "Whether quitting skips confirmation for a live process.
When non-nil, closing a session never asks whether a running pi process
should be terminated.  When nil, `pi-coding-agent-quit', direct buffer
kills, and exiting Emacs all prompt before killing a live process."
  :type 'boolean
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-hot-tail-turn-count 3
  "How many recent headed chat turns stay hot for redisplay refreshes.
The hot tail is the suffix of the chat buffer beginning at the Nth newest
`You' or `Assistant' setext heading.  Resize-sensitive features refresh only
inside that suffix; older history stays frozen until explicitly rebuilt."
  :type 'natnum
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-output-progress-display 'legacy
  "How execution progress is presented in new chat buffers.
`legacy' preserves the existing transcript and phase display.  `segmented'
uses tool segments and cached progress in the Input header, or the Output
mode line when its linked Input is not visible in the same frame.
This option does not override tool or completed-thinking display preferences.
Existing sessions keep their buffer-local value through resets and rebuilds."
  :type '(choice (const :tag "Legacy" legacy)
                 (const :tag "Segmented" segmented))
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-thinking-display 'visible
  "Default display mode for completed assistant thinking in new chat buffers.
New chat buffers copy this user preference into a buffer-local session value.
Later per-buffer toggles affect only that chat buffer; they do not change this
user option.

Allowed values are:
- `visible'  Keep completed thinking expanded as blockquote markdown.
- `hidden'   Collapse completed thinking to a short stub line.

Live thinking stays folded as `◌ Think · working' while the assistant is
working; TAB on that row opts into realtime expanded content.  Per-block TAB
toggles are temporary local overrides and are cleared by buffer rebuilds,
reloads, or whole-chat display-mode changes."
  :type '(choice (const :tag "Visible" visible)
                 (const :tag "Hidden" hidden))
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-activity-icon-style 'text
  "Type-marker style for tool activity and one-line thinking rows.
The value is selected only from this explicit option:

- `text' uses the stable `Tools' and `Think' labels.
- `emoji' uses fixed-width type markers.
- `none' omits the type marker.

Changing this option affects later projections, an explicit transcript
rebuild, and new chat buffers.  It does not scan or immediately rewrite
already rendered history.  Set it back to `text' to restore the prior text
shape.  Terminal sessions or systems without a suitable emoji font should
also select `text' explicitly; no font or frame-based fallback is performed."
  :type '(choice (const :tag "Text labels" text)
                 (const :tag "Emoji markers" emoji)
                 (const :tag "No type marker" none))
  :group 'pi-coding-agent)

(defconst pi-coding-agent--activity-icon-set
  '((tools . "🔧")
    (thinking . "💭"))
  "Fixed-width emoji markers used by activity type.")

(defun pi-coding-agent--activity-type-marker (type)
  "Return the configured activity marker for TYPE, or nil.
TYPE is `tools' or `thinking'.  Marker selection depends only on
`pi-coding-agent-activity-icon-style'."
  (pcase pi-coding-agent-activity-icon-style
    ('emoji (alist-get type pi-coding-agent--activity-icon-set))
    ('text (pcase type
             ('tools "Tools")
             ('thinking "Think")))
    (_ nil)))

(defcustom pi-coding-agent-tool-activity-display 'summary
  "How completed tool activity appears in the chat transcript.
`summary' keeps the established presentation: the tool header followed by
one summary line.  `grouped' keeps one result-first `Tools' row per user
turn; TAB on that row reveals one lightweight row per tool.  The obsolete
`hidden' value is accepted as an alias for `grouped'."
  :type '(choice (const :tag "Header plus summary line" summary)
                 (const :tag "Grouped by user turn" grouped)
                 (const :tag "Grouped (obsolete hidden alias)" hidden))
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-thinking-hidden-preview t
  "Whether hidden completed thinking should preview its first line.
This option is obsolete and ignored: collapsed completed thinking always
shows a one-line `Think · <preview>' stub truncated to the shared
display-column budget.  Keep the variable so existing init files that set
it keep loading without error."
  :type 'boolean
  :group 'pi-coding-agent)

(make-obsolete-variable 'pi-coding-agent-thinking-hidden-preview
                        "collapsed thinking always previews its first line"
                        "pi-coding-agent 1.0")

(defcustom pi-coding-agent-model-allowlist nil
  "Provider/model pairs exposed by the interactive model selector.
The selector still obtains complete model definitions and availability from
Pi's `get_available_models' RPC.  This option only limits which runtime models
are offered.  Nil exposes every runtime model."
  :type '(repeat (cons (string :tag "Provider")
                       (string :tag "Model ID")))
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-price-currency 'usd
  "Currency used to display Pi's USD-denominated model and session costs."
  :type '(choice (const :tag "US dollars" usd)
                 (const :tag "Chinese yuan" cny))
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-usd-to-cny-rate 7.2
  "USD-to-CNY rate used when `pi-coding-agent-price-currency' is `cny'."
  :type 'number
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-table-rendering 'overlay
  "How chat tables are rendered.
`overlay' keeps canonical Markdown in the buffer and replaces its display.
`buffer-text' writes selectable rendered characters into the buffer, keeping
Markdown in table metadata for responsive reflow and the raw-table toggle.
Streaming tables remain Markdown until their text block finishes.  Session
JSONL remains canonical in both modes.  Set this before creating sessions."
  :type '(choice (const overlay) (const buffer-text))
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-prettify-tables t
  "Whether display-only markdown tables use prettier visible separators.
When non-nil, table overlays replace raw markdown pipes and separator rows
with Unicode box-drawing characters in the visible display.  The underlying
buffer text stays canonical markdown, so copy, search, and session history
still operate on the raw table source."
  :type 'boolean
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-table-full-grid t
  "Whether prettified tables draw a full cell grid (web-style borders).
When non-nil, and `pi-coding-agent-prettify-tables' is also enabled,
tables render a top border, a horizontal rule between every row, and a
bottom border using Unicode box-drawing characters, so each cell is fully
enclosed like an HTML table.  When nil, tables keep only the column
verticals and a single header rule.  Has no effect when
`pi-coding-agent-prettify-tables' is nil (raw markdown pipes are used)."
  :type 'boolean
  :group 'pi-coding-agent)

(defconst pi-coding-agent--output-image-marker "[image attachment]"
  "Canonical textual fallback for a native image in Agent Output.")

(defun pi-coding-agent--output-image-data (block)
  "Decode and return supported native image bytes from BLOCK, or nil."
  (let ((mime (plist-get block :mimeType))
        (data (plist-get block :data)))
    (when (and (member mime '("image/png" "image/jpeg"
                              "image/gif" "image/webp"))
               (stringp data)
               (not (string-empty-p data))
               (<= (string-bytes data)
                   pi-coding-agent-output-image-max-base64-bytes)
               (= (% (length data) 4) 0))
      (condition-case nil
          (base64-decode-string data)
        (error nil)))))

(defun pi-coding-agent--output-image-spec (block)
  "Return a bounded display image spec for native image BLOCK, or nil."
  (when (display-images-p)
    (when-let* ((data (pi-coding-agent--output-image-data block)))
      (condition-case nil
          (create-image data nil t
                        :max-width pi-coding-agent-output-image-max-width
                        :max-height pi-coding-agent-output-image-max-height
                        :ascent 'center)
        (error nil)))))

(defun pi-coding-agent--output-image-marker (block &optional defer)
  "Return a non-owning Output marker for native image BLOCK.
When DEFER is non-nil, leave image-spec creation to the chat jit pass."
  (let ((marker
         (propertize pi-coding-agent--output-image-marker
                     'pi-coding-agent-output-image block
                     'rear-nonsticky
                     '(pi-coding-agent-output-image display help-echo)
                     'face 'shadow
                     'help-echo "Image output; C-j previews in Workbench")))
    (unless defer
      (when-let* ((spec (pi-coding-agent--output-image-spec block)))
        (put-text-property 0 (length marker) 'display spec marker)))
    marker))

(defun pi-coding-agent--jit-materialize-output-images (beg end)
  "Materialize deferred Output image markers overlapping BEG through END."
  (when (display-images-p)
    (let ((position beg))
      (while (< position end)
        (let* ((block (get-text-property
                       position 'pi-coding-agent-output-image))
               (span-start
                (if (and block
                         (> position (point-min))
                         (equal block
                                (get-text-property
                                 (1- position)
                                 'pi-coding-agent-output-image)))
                    (or (previous-single-property-change
                         position 'pi-coding-agent-output-image nil
                         (point-min))
                        (point-min))
                  position))
               (span-end
                (or (next-single-property-change
                     position 'pi-coding-agent-output-image nil
                     (if block (point-max) end))
                    (if block (point-max) end))))
          (when (and block
                     (not (get-text-property position 'display)))
            (when-let* ((spec (pi-coding-agent--output-image-spec block)))
              (let ((inhibit-read-only t))
                (put-text-property span-start span-end 'display spec))))
          (setq position (max (1+ position) span-end)))))))

(defun pi-coding-agent--output-image-at-point ()
  "Return the native Output image block at or immediately before point."
  (or (get-text-property (point) 'pi-coding-agent-output-image)
      (and (> (point) (point-min))
           (get-text-property (1- (point))
                              'pi-coding-agent-output-image))))

(defun pi-coding-agent-preview-output-image-at-point ()
  "Preview the native Output image at point in the Workspace Workbench."
  (interactive)
  (let* ((block (pi-coding-agent--output-image-at-point))
         (data (and block (pi-coding-agent--output-image-data block))))
    (unless data
      (user-error "Pi: No previewable Output image at point"))
    (unless (require 'cabins-agent-workspace nil t)
      (user-error "Pi: Agent Workspace is required for image preview"))
    (let* ((origin (selected-window))
           (name (format "*Pi Output Image Preview: %s*" (buffer-name)))
           (buffer (get-buffer-create name)))
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (set-buffer-multibyte nil)
          (insert data))
        (image-mode))
      (cabins-agent-workspace-open-temporary-workbench buffer)
      (when (window-live-p origin)
        (select-window origin)))))

(defun pi-coding-agent-chat-newline-or-preview ()
  "Preview an Output image at point, otherwise retain the prior C-j behavior."
  (interactive)
  (if (pi-coding-agent--output-image-at-point)
      (pi-coding-agent-preview-output-image-at-point)
    (newline)))

;;;; Faces

(defface pi-coding-agent-timestamp
  '((t :inherit shadow))
  "Face for timestamps in message headers."
  :group 'pi-coding-agent)

(defface pi-coding-agent-tool-name
  '((t :inherit font-lock-function-name-face :weight bold :slant italic))
  "Face for tool names (BASH, READ, etc.) in pi chat."
  :group 'pi-coding-agent)

(defface pi-coding-agent-tool-command
  '((t :inherit font-lock-function-name-face :slant italic))
  "Face for tool commands and arguments."
  :group 'pi-coding-agent)

(defface pi-coding-agent-tool-output
  '((t :inherit shadow))
  "Face for tool output text."
  :group 'pi-coding-agent)

(defface pi-coding-agent-activity-label
  '((t :inherit shadow :weight semi-bold))
  "Face for activity disclosure cues and type labels."
  :group 'pi-coding-agent)

(defface pi-coding-agent-activity-tool-name
  '((t :inherit shadow :weight semi-bold))
  "Face for tool names inside an expanded activity group."
  :group 'pi-coding-agent)

(defface pi-coding-agent-activity-summary
  '((t :inherit shadow))
  "Face for low-priority activity summary text."
  :group 'pi-coding-agent)

(defface pi-coding-agent-activity-running
  '((t :inherit warning))
  "Face for running tool activity."
  :group 'pi-coding-agent)

(defface pi-coding-agent-activity-failed
  '((t :inherit error :weight semi-bold))
  "Face for failed tool activity."
  :group 'pi-coding-agent)

(defface pi-coding-agent-activity-added
  '((t :inherit diff-added))
  "Face for added-line activity counts."
  :group 'pi-coding-agent)

(defface pi-coding-agent-activity-removed
  '((t :inherit diff-removed))
  "Face for removed-line activity counts."
  :group 'pi-coding-agent)

(define-button-type 'pi-coding-agent-activity-button
  'face nil
  'mouse-face 'highlight)

(defface pi-coding-agent-tool-block
  '((t :extend t))
  "Face for tool blocks.
Subtle blue-tinted background derived from the current theme."
  :group 'pi-coding-agent)

(defface pi-coding-agent-tool-block-error
  '((t :extend t))
  "Face for tool blocks after failed completion.
Background is derived from the current theme so syntax faces stay visible."
  :group 'pi-coding-agent)

(defface pi-coding-agent-diff-line-added
  '((t :extend t))
  "Face for added edit-diff lines.
Background is derived from the current theme so syntax faces stay visible."
  :group 'pi-coding-agent)

(defface pi-coding-agent-diff-line-removed
  '((t :extend t))
  "Face for removed edit-diff lines.
Background is derived from the current theme so syntax faces stay visible."
  :group 'pi-coding-agent)

(defface pi-coding-agent-collapsed-indicator
  '((t :inherit font-lock-comment-face :slant italic))
  "Face for collapsed content indicators."
  :group 'pi-coding-agent)

(defface pi-coding-agent-model-name
  '((t :inherit font-lock-type-face))
  "Face for model name in header line."
  :group 'pi-coding-agent)

(defface pi-coding-agent-activity-phase
  '((t :inherit shadow))
  "Face for activity phase label in header line."
  :group 'pi-coding-agent)

(defface pi-coding-agent-retry-notice
  '((t :inherit warning :slant italic))
  "Face for retry notifications (rate limit, overloaded, etc.)."
  :group 'pi-coding-agent)

(defface pi-coding-agent-error-notice
  '((t :inherit error))
  "Face for error notifications from the server."
  :group 'pi-coding-agent)

;;;; Dynamic Face Computation

(defun pi-coding-agent--blend-color (base target amount)
  "Blend BASE color toward TARGET by AMOUNT (0.0–1.0).
Returns a hex color string.  AMOUNT of 0.0 returns BASE unchanged;
1.0 returns TARGET."
  (apply #'color-rgb-to-hex
         (cl-mapcar (lambda (b tgt)
                      (+ (* (- 1.0 amount) b) (* amount tgt)))
                    (color-name-to-rgb base)
                    (color-name-to-rgb target))))

(defun pi-coding-agent--dark-color-p (color)
  "Return non-nil when COLOR has low lightness."
  (< (nth 2 (apply #'color-rgb-to-hsl (color-name-to-rgb color))) 0.5))

(defun pi-coding-agent--theme-face-background (face)
  "Return FACE background color from the current theme, or nil."
  (let ((bg (face-background face nil t)))
    (and bg (color-defined-p bg) bg)))

(defun pi-coding-agent--theme-face-foreground (face)
  "Return FACE foreground color from the current theme, or nil."
  (let ((fg (face-foreground face nil t)))
    (and fg (color-defined-p fg) fg)))

(defun pi-coding-agent--theme-diff-background (diff-face indicator-face)
  "Return a syntax-friendly line background derived from DIFF-FACE.
Prefer DIFF-FACE's own background.  If the theme only colors diff
foregrounds, blend the default background toward DIFF-FACE's foreground,
falling back to INDICATOR-FACE when needed."
  (or (pi-coding-agent--theme-face-background diff-face)
      (when-let* ((bg (pi-coding-agent--theme-face-background 'default))
                  (tint (or (pi-coding-agent--theme-face-foreground diff-face)
                            (pi-coding-agent--theme-face-foreground indicator-face))))
        (pi-coding-agent--blend-color
         bg tint (if (pi-coding-agent--dark-color-p bg) 0.20 0.10)))))

(defun pi-coding-agent--set-face-background-only (face background)
  "Set FACE to contribute only BACKGROUND so syntax foregrounds stay visible."
  (set-face-attribute face nil
                      :inherit nil
                      :foreground 'unspecified
                      :background (or background 'unspecified)
                      :extend t))

(defun pi-coding-agent--update-tool-block-face ()
  "Set `pi-coding-agent-tool-block' background from theme."
  (when-let* ((bg (pi-coding-agent--theme-face-background 'default)))
    (let* ((dark-p (pi-coding-agent--dark-color-p bg))
           (tint (if dark-p "#5555cc" "#3333aa"))
           (amount (if dark-p 0.12 0.08)))
      (set-face-attribute
       'pi-coding-agent-tool-block nil
       :background
       (pi-coding-agent--blend-color bg tint amount)))))

(defun pi-coding-agent--update-tool-block-error-face ()
  "Set `pi-coding-agent-tool-block-error' background from theme."
  (pi-coding-agent--set-face-background-only
   'pi-coding-agent-tool-block-error
   (pi-coding-agent--theme-diff-background
    'diff-removed 'diff-indicator-removed)))

(defun pi-coding-agent--update-edit-diff-faces ()
  "Set edit-diff line faces from the current theme."
  (pi-coding-agent--set-face-background-only
   'pi-coding-agent-diff-line-added
   (pi-coding-agent--theme-diff-background
    'diff-added 'diff-indicator-added))
  (pi-coding-agent--set-face-background-only
   'pi-coding-agent-diff-line-removed
   (pi-coding-agent--theme-diff-background
    'diff-removed 'diff-indicator-removed)))

(defun pi-coding-agent--update-theme-derived-faces (&rest _)
  "Set internal faces derived from the current theme.
Updates tool blocks plus edit-diff overlays.  Called from mode setup and
on theme changes."
  (dolist (update '(pi-coding-agent--update-tool-block-face
                    pi-coding-agent--update-tool-block-error-face
                    pi-coding-agent--update-edit-diff-faces))
    (condition-case-unless-debug nil
        (funcall update)
      (error nil))))

;; Recompute when theme changes (Emacs 29+)
(when (boundp 'enable-theme-functions)
  (add-hook 'enable-theme-functions
            #'pi-coding-agent--update-theme-derived-faces))

;;;; Language Detection

(defconst pi-coding-agent--extension-language-alist
  '(("ts" . "typescript") ("tsx" . "typescript")
    ("js" . "javascript") ("jsx" . "javascript") ("mjs" . "javascript")
    ("py" . "python") ("pyw" . "python")
    ("rb" . "ruby") ("rake" . "ruby")
    ("rs" . "rust")
    ("go" . "go")
    ("el" . "emacs-lisp") ("lisp" . "lisp") ("cl" . "lisp")
    ("sh" . "bash") ("bash" . "bash") ("zsh" . "zsh")
    ("c" . "c") ("h" . "c")
    ("cpp" . "cpp") ("cc" . "cpp") ("cxx" . "cpp") ("hpp" . "cpp")
    ("java" . "java")
    ("kt" . "kotlin") ("kts" . "kotlin")
    ("swift" . "swift")
    ("cs" . "csharp")
    ("php" . "php")
    ("json" . "json")
    ("yaml" . "yaml") ("yml" . "yaml")
    ("toml" . "toml")
    ("xml" . "xml")
    ("html" . "html") ("htm" . "html")
    ("css" . "css") ("scss" . "scss") ("sass" . "sass")
    ("sql" . "sql")
    ("md" . "markdown")
    ("org" . "org")
    ("lua" . "lua")
    ("r" . "r") ("R" . "r")
    ("pl" . "perl") ("pm" . "perl")
    ("hs" . "haskell")
    ("ml" . "ocaml") ("mli" . "ocaml")
    ("ex" . "elixir") ("exs" . "elixir")
    ("erl" . "erlang")
    ("clj" . "clojure") ("cljs" . "clojure")
    ("scala" . "scala")
    ("vim" . "vim")
    ("dockerfile" . "dockerfile")
    ("makefile" . "makefile") ("mk" . "makefile"))
  "Alist mapping file extensions to language names for syntax highlighting.")

(defsubst pi-coding-agent--tool-path (args)
  "Extract file path from tool ARGS.
Checks both :path and :file_path keys for compatibility."
  (or (plist-get args :path)
      (plist-get args :file_path)))

(defun pi-coding-agent--path-to-language (path)
  "Return language name for PATH based on file extension.
Returns \"text\" for unrecognized extensions to ensure consistent fencing.
Return nil when PATH is not a string."
  (when (stringp path)
    (let ((ext (downcase (or (file-name-extension path) ""))))
      (or (cdr (assoc ext pi-coding-agent--extension-language-alist))
          "text"))))

;;;; Major Modes

(defvar pi-coding-agent-chat-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'pi-coding-agent-quit)
    (define-key map (kbd "C-c C-p") #'pi-coding-agent-menu)
    (define-key map (kbd "C-c C-k") #'pi-coding-agent-abort)
    (define-key map (kbd "C-c C-n") #'pi-coding-agent-new-session)
    (define-key map (kbd "C-c C-r") #'pi-coding-agent-resume-session)
    (define-key map (kbd "C-c C-e") #'pi-coding-agent-export-html)
    (define-key map (kbd "C-c C-c") #'pi-coding-agent-compact)
    (define-key map (kbd "C-c C-m") #'pi-coding-agent-select-model)
    (define-key map (kbd "C-c C-t") #'pi-coding-agent-cycle-thinking)
    (define-key map (kbd "C-c C-y") #'pi-coding-agent-copy-last-message)
    (define-key map (kbd "n") #'pi-coding-agent-next-message)
    (define-key map (kbd "p") #'pi-coding-agent-previous-message)
    (define-key map (kbd "f") #'pi-coding-agent-fork-at-point)
    (define-key map (kbd "C-j") #'pi-coding-agent-chat-newline-or-preview)
    (define-key map (kbd "TAB") #'pi-coding-agent-toggle-tool-section)
    (define-key map (kbd "<tab>") #'pi-coding-agent-toggle-tool-section)
    (define-key map (kbd "!") #'pi-coding-agent-shell-command-at-point)
    (define-key map (kbd "RET") #'pi-coding-agent-visit-file)
    (define-key map (kbd "<return>") #'pi-coding-agent-visit-file)
    (define-key map (kbd "C-c C-o") #'pi-coding-agent-open-at-point)
    (define-key map [remap push-button] #'pi-coding-agent--dispatch-button)
    map)
  "Keymap for `pi-coding-agent-chat-mode'.")

;;;; You Heading Detection

(defconst pi-coding-agent--you-heading-re
  "^You\\( · .*\\)?$"
  "Regex matching the first line of a user turn setext heading.
Matches `You' at line start, optionally followed by ` · <timestamp>'.
Must be verified with `pi-coding-agent--at-you-heading-p' to confirm
the next line is a setext underline (===), avoiding false matches on
user message text starting with \"You\".")

(defun pi-coding-agent--at-you-heading-p ()
  "Return non-nil if current line is a You setext heading.
Checks that the current line matches `pi-coding-agent--you-heading-re'
and the next line is a setext underline (three or more `=' characters)."
  (and (save-excursion
         (beginning-of-line)
         (looking-at pi-coding-agent--you-heading-re))
       (save-excursion
         (forward-line 1)
         (looking-at "^=\\{3,\\}$"))))

(defvar-local pi-coding-agent--hot-tail-start nil
  "Marker at the start of the recent hot-tail suffix.
Tables and future redisplay-sensitive subsystems refresh only at or after
this boundary.")

(defconst pi-coding-agent--turn-heading-re
  "^\\(?:You\\(?: · .*\\)?\\|Assistant\\)$"
  "Regex matching headed chat turns that define the hot-tail boundary.")

(defun pi-coding-agent--at-turn-heading-p ()
  "Return non-nil if current line is a hot-tail turn heading.
A turn heading is a `You' or `Assistant' setext heading whose next line is
an underline of three or more `=' characters."
  (and (save-excursion
         (beginning-of-line)
         (looking-at pi-coding-agent--turn-heading-re))
       (save-excursion
         (forward-line 1)
         (looking-at "^=\\{3,\\}$"))))

;;;; Turn Detection

(defun pi-coding-agent--collect-you-headings ()
  "Return list of buffer positions of all You setext headings.
Scans from `point-min', returns positions in chronological order."
  (let (headings)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward pi-coding-agent--you-heading-re nil t)
        (let ((pos (match-beginning 0)))
          (save-excursion
            (goto-char pos)
            (when (pi-coding-agent--at-you-heading-p)
              (push pos headings))))))
    (nreverse headings)))

(defun pi-coding-agent--user-turn-index-at-point (&optional headings)
  "Return 0-based index of the user turn at or before point.
HEADINGS is an optional pre-computed list from
`pi-coding-agent--collect-you-headings'; when nil, the buffer is scanned.
Returns nil if point is before the first You heading."
  (let ((headings (or headings (pi-coding-agent--collect-you-headings)))
        (limit (point))
        (index 0)
        (result nil))
    (dolist (h headings)
      (when (<= h limit)
        (setq result index))
      (setq index (1+ index)))
    result))

(defun pi-coding-agent--update-hot-tail-boundary ()
  "Move `pi-coding-agent--hot-tail-start' to the recent headed-turn suffix.
The marker lands on the Nth newest `You' or `Assistant' heading, where N is
`pi-coding-agent-hot-tail-turn-count'.  If there are at most N headed turns,
all content stays hot and the marker moves to `point-min'.  A count of 0
makes the hot region empty by moving the marker to `point-max'."
  (let ((remaining pi-coding-agent-hot-tail-turn-count)
        (boundary nil))
    (unless (zerop remaining)
      (save-excursion
        (goto-char (point-max))
        (while (and (> remaining 0)
                    (re-search-backward pi-coding-agent--turn-heading-re nil t))
          (let ((candidate (match-beginning 0)))
            (when (save-excursion
                    (goto-char candidate)
                    (pi-coding-agent--at-turn-heading-p))
              (setq boundary candidate
                    remaining (1- remaining)))))))
    (move-marker
     pi-coding-agent--hot-tail-start
     (cond
      ((zerop pi-coding-agent-hot-tail-turn-count) (point-max))
      ((> remaining 0) (point-min))
      (t boundary))
     (current-buffer))))

(defun pi-coding-agent--in-hot-tail-p (pos)
  "Return non-nil when POS is inside the hot tail."
  (>= pos (marker-position pi-coding-agent--hot-tail-start)))

;;;; Local Parser Lifecycle

(defvar pi-coding-agent--live-tool-blocks)
(defvar pi-coding-agent--session-transition-generation)
(defvar pi-coding-agent--semantic-link-resolver-parsers)
(defvar pi-coding-agent--message-start-marker)
(defvar pi-coding-agent--streaming-marker)
(defvar pi-coding-agent--thinking-start-marker)
(defvar pi-coding-agent--thinking-marker)

(defvar-local pi-coding-agent--parser-reconcile-timer nil
  "Pending local parser reconciliation timer.")

(defvar-local pi-coding-agent--parser-lifecycle-generation 0
  "Generation invalidating stale local parser reconciliation callbacks.")

(defvar-local pi-coding-agent--parser-reconciling nil
  "Non-nil while the current chat buffer is reconciling local parsers.")

(defun pi-coding-agent--all-treesit-parsers ()
  "Return all Tree-sitter parsers associated with the current buffer."
  (condition-case nil
      (treesit-parser-list nil nil t)
    (wrong-number-of-arguments
     (treesit-parser-list))))

(defun pi-coding-agent--all-overlays ()
  "Return every overlay in the current buffer without duplicates."
  (delete-dups
   (append (car (overlay-lists)) (cdr (overlay-lists)))))

(defun pi-coding-agent--local-parser-overlay-metadata-p (overlay parsers)
  "Return non-nil when OVERLAY has complete local parser metadata in PARSERS."
  (let ((parser (overlay-get overlay 'treesit-parser))
        (host (overlay-get overlay 'treesit-host-parser))
        (timestamp (overlay-get overlay 'treesit-parser-ov-timestamp)))
    (and (overlay-buffer overlay)
         parser
         host
         (integerp timestamp)
         (if (fboundp 'treesit-parser-p)
             (and (treesit-parser-p parser)
                  (treesit-parser-p host)
                  (eq (ignore-errors (treesit-parser-buffer parser))
                      (current-buffer))
                  (eq (ignore-errors (treesit-parser-buffer host))
                      (current-buffer)))
           (and (memq parser parsers)
                (memq host parsers)))
         (not (eq parser host)))))

(defun pi-coding-agent--tag-local-parser-ownership (start end)
  "Tag complete local parsers owned by md-ts update between START and END."
  (unless pi-coding-agent--semantic-link-resolver-parsers
    (let ((parsers
           (unless (fboundp 'treesit-parser-p)
             (pi-coding-agent--all-treesit-parsers)))
          (tick (buffer-chars-modified-tick))
          (start (or start (point-min)))
          (end (or end (point-max))))
      (dolist (overlay (overlays-in start end))
        (when (and
               (pi-coding-agent--local-parser-overlay-metadata-p
                overlay parsers)
               (eql (overlay-get overlay 'treesit-parser-ov-timestamp) tick)
               (equal
                (ignore-errors
                  (treesit-parser-included-ranges
                   (overlay-get overlay 'treesit-parser)))
                (list (cons (overlay-start overlay) (overlay-end overlay)))))
          (overlay-put overlay 'pi-coding-agent-local-parser-owner 'md-ts))))))

(defun pi-coding-agent--observe-md-ts-local-range-update
    (original &rest arguments)
  "Call ORIGINAL with ARGUMENTS and tag md-ts local parser ownership."
  (prog1 (apply original arguments)
    (when (derived-mode-p 'pi-coding-agent-chat-mode)
      (pi-coding-agent--tag-local-parser-ownership
       (nth 3 arguments) (nth 4 arguments))
      (pi-coding-agent--schedule-parser-reconciliation))))

(defun pi-coding-agent--observe-native-local-range-update
    (original host-parser &rest arguments)
  "Call ORIGINAL with HOST-PARSER and ARGUMENTS and tag native local ownership."
  (let ((touched (apply original host-parser arguments)))
    (when (and (derived-mode-p 'pi-coding-agent-chat-mode)
               (not pi-coding-agent--semantic-link-resolver-parsers)
               (eq (treesit-parser-language host-parser) 'markdown))
      (let ((tick (buffer-chars-modified-tick))
            (touched-set (make-hash-table :test #'eq)))
        (dolist (parser touched)
          (puthash parser t touched-set))
        (dolist (overlay (overlays-in
                         (or (nth 4 arguments) (point-min))
                         (or (nth 5 arguments) (point-max))))
          (when (and
                 (overlay-get overlay 'treesit-parser-local-p)
                 (eq (overlay-get overlay 'treesit-host-parser) host-parser)
                 (gethash (overlay-get overlay 'treesit-parser) touched-set)
                 (eql (overlay-get overlay 'treesit-parser-ov-timestamp) tick)
                 (pi-coding-agent--local-parser-overlay-metadata-p overlay nil))
            (overlay-put overlay 'pi-coding-agent-local-parser-owner 'md-ts))))
      (pi-coding-agent--schedule-parser-reconciliation))
    touched))

(defun pi-coding-agent--ensure-parser-ownership-advice ()
  "Install idempotent ownership observers for Markdown local parser updates."
  (unless (advice-member-p
           #'pi-coding-agent--observe-md-ts-local-range-update
           'md-ts--treesit--update-ranges-local)
    (advice-add
     'md-ts--treesit--update-ranges-local :around
     #'pi-coding-agent--observe-md-ts-local-range-update))
  (when (and (>= emacs-major-version 31)
             (fboundp 'treesit--update-ranges-local)
             (not (advice-member-p
                   #'pi-coding-agent--observe-native-local-range-update
                   'treesit--update-ranges-local)))
    (advice-add 'treesit--update-ranges-local :around
                #'pi-coding-agent--observe-native-local-range-update)))

(defun pi-coding-agent--local-parser-ownership-overlay-p (overlay parsers)
  "Return non-nil when OVERLAY proves Pi-tagged local ownership in PARSERS."
  (and (eq (overlay-get overlay 'pi-coding-agent-local-parser-owner) 'md-ts)
       (pi-coding-agent--local-parser-overlay-metadata-p overlay parsers)))

(defun pi-coding-agent--local-parser-ownership-overlays ()
  "Return verified local parser ownership overlays in the current buffer."
  (let ((parsers
         (unless (fboundp 'treesit-parser-p)
           (pi-coding-agent--all-treesit-parsers))))
    (seq-filter
     (lambda (overlay)
       (pi-coding-agent--local-parser-ownership-overlay-p overlay parsers))
     (pi-coding-agent--all-overlays))))

(defun pi-coding-agent--merge-parser-ranges (ranges)
  "Sort and merge overlapping or adjacent RANGES."
  (let (merged)
    (dolist (range
             (sort (seq-filter
                    (lambda (item)
                      (and (integer-or-marker-p (car-safe item))
                           (integer-or-marker-p (cdr-safe item))
                           (< (car item) (cdr item))))
                    ranges)
                   (lambda (left right) (< (car left) (car right)))))
      (let ((start (max (point-min) (car range)))
            (end (min (point-max) (cdr range))))
        (when (< start end)
          (if (and merged (<= start (cdar merged)))
              (setcdr (car merged) (max end (cdar merged)))
            (push (cons start end) merged)))))
    (nreverse merged)))

(defun pi-coding-agent--parser-window-range (window)
  "Return retained parser range for WINDOW, including configured margin."
  (when (and (window-live-p window)
             (eq (window-buffer window) (current-buffer)))
    (let* ((start (or (window-start window) (point-min)))
           (end (or (window-end window t) (window-point window) (point-max)))
           (margin-lines
            (* pi-coding-agent-parser-visible-margin-heights
               (max 1 (window-body-height window)))))
      (cons
       (save-excursion
         (goto-char start)
         (forward-line (- margin-lines))
         (point))
       (save-excursion
         (goto-char end)
         (forward-line margin-lines)
         (point))))))

(defun pi-coding-agent--live-tool-parser-ranges ()
  "Return parser ranges occupied by actively updated tool blocks."
  (let (ranges)
    (when pi-coding-agent--live-tool-blocks
      (maphash
       (lambda (_tool-call-id block)
         (when-let* ((overlay
                      (and (fboundp 'pi-coding-agent--tool-block-overlay)
                           (pi-coding-agent--tool-block-overlay block)))
                     ((overlay-buffer overlay)))
           (push (cons (overlay-start overlay) (overlay-end overlay)) ranges)))
       pi-coding-agent--live-tool-blocks))
    ranges))

(defun pi-coding-agent--parser-tail-start (end max-bytes)
  "Return the earliest character position within MAX-BYTES before END."
  (let* ((minimum-byte (position-bytes (point-min)))
         (end-byte (position-bytes end))
         (target-byte (max minimum-byte (- end-byte max-bytes)))
         position)
    (while (and (< target-byte end-byte)
                (not (setq position (byte-to-position target-byte))))
      (setq target-byte (1+ target-byte)))
    (or position end)))

(defun pi-coding-agent--bounded-active-parser-range (start-marker end-marker)
  "Return bounded parser range ending at END-MARKER after START-MARKER."
  (when (and (markerp start-marker)
             (eq (marker-buffer start-marker) (current-buffer))
             (markerp end-marker)
             (eq (marker-buffer end-marker) (current-buffer)))
    (let ((start (marker-position start-marker))
          (end (marker-position end-marker)))
      (when (< start end)
        (cons (max start
                   (pi-coding-agent--parser-tail-start
                    end pi-coding-agent-parser-hot-tail-max-bytes))
              end)))))

(defun pi-coding-agent--active-content-parser-ranges ()
  "Return bounded parser ranges around live message and thinking tails."
  (delq nil
        (list
         (pi-coding-agent--bounded-active-parser-range
          pi-coding-agent--message-start-marker
          pi-coding-agent--streaming-marker)
         (pi-coding-agent--bounded-active-parser-range
          pi-coding-agent--thinking-start-marker
          pi-coding-agent--thinking-marker))))

(defun pi-coding-agent--parser-retained-ranges ()
  "Return merged ranges whose local parsers should remain active."
  (let* ((tail-boundary
          (if (markerp pi-coding-agent--hot-tail-start)
              (marker-position pi-coding-agent--hot-tail-start)
            (point-min)))
         (bounded-tail
          (max
           tail-boundary
           (pi-coding-agent--parser-tail-start
            (point-max) pi-coding-agent-parser-hot-tail-max-bytes)))
         (ranges
          (list (cons bounded-tail (point-max)))))
    (dolist (window (get-buffer-window-list (current-buffer) nil t))
      (when-let* ((range (pi-coding-agent--parser-window-range window)))
        (push range ranges)))
    (setq ranges
          (nconc (pi-coding-agent--active-content-parser-ranges)
                 (pi-coding-agent--live-tool-parser-ranges)
                 ranges))
    (pi-coding-agent--merge-parser-ranges ranges)))

(defun pi-coding-agent--parser-overlay-overlaps-ranges-p (overlay ranges)
  "Return non-nil when OVERLAY overlaps one of RANGES."
  (let ((start (overlay-start overlay))
        (end (overlay-end overlay)))
    (seq-some
     (lambda (range)
       (and (< start (cdr range)) (> end (car range))))
     ranges)))

(defun pi-coding-agent--parser-reconcile-suppressed-p ()
  "Return non-nil while cold local parsers must stay warm.
Reclaiming local parsers mid-stream lets the next redisplay recreate them
across cold history (thousands of md-ts inline parsers, seconds of work), so
reconciliation is deferred until the session returns to idle."
  (memq pi-coding-agent--status '(sending streaming compacting)))

(defun pi-coding-agent--reconcile-local-parsers ()
  "Reclaim verified local parsers wholly outside retained Pi ranges.
Return the number of parser objects reclaimed."
  (when (and pi-coding-agent-parser-lifecycle-enabled
             (derived-mode-p 'pi-coding-agent-chat-mode)
             (not pi-coding-agent--parser-reconciling)
             (not (pi-coding-agent--parser-reconcile-suppressed-p)))
    (let* ((pi-coding-agent--parser-reconciling t)
           (ranges (pi-coding-agent--parser-retained-ranges))
           (ownership (pi-coding-agent--local-parser-ownership-overlays))
           (all-overlays (pi-coding-agent--all-overlays))
           (groups (make-hash-table :test #'eq))
           (before (length ownership))
           (reclaimed 0))
      (dolist (overlay ownership)
        (push overlay
              (gethash (overlay-get overlay 'treesit-parser) groups)))
      (maphash
       (lambda (parser overlays)
         (let ((all-references
                (seq-filter
                 (lambda (overlay)
                   (eq (overlay-get overlay 'treesit-parser) parser))
                 all-overlays)))
           (when (and (= (length all-references) (length overlays))
                      (not (seq-some
                            (lambda (overlay)
                              (pi-coding-agent--parser-overlay-overlaps-ranges-p
                               overlay ranges))
                            overlays)))
             (when (ignore-errors
                     (treesit-parser-delete parser)
                     t)
               (dolist (overlay overlays)
                 (delete-overlay overlay))
               (setq reclaimed (1+ reclaimed))))))
       groups)
      (let ((after
             (length (pi-coding-agent--local-parser-ownership-overlays))))
        (run-hook-with-args
         'pi-coding-agent-parser-lifecycle-metrics-functions
         (current-buffer) before after reclaimed ranges))
      reclaimed)))

(defun pi-coding-agent--run-parser-reconciliation
    (buffer generation session-generation)
  "Reconcile parsers in BUFFER when GENERATION and SESSION-GENERATION are current."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (= generation pi-coding-agent--parser-lifecycle-generation)
                 (= session-generation
                    pi-coding-agent--session-transition-generation))
        (setq pi-coding-agent--parser-reconcile-timer nil)
        (condition-case nil
            (pi-coding-agent--reconcile-local-parsers)
          (error
           (setq-local pi-coding-agent-parser-lifecycle-enabled nil)))))))

(defun pi-coding-agent--schedule-parser-reconciliation (&rest _ignored)
  "Schedule one bounded-delay parser reconciliation for this Pi chat buffer."
  (when (and pi-coding-agent-parser-lifecycle-enabled
             (derived-mode-p 'pi-coding-agent-chat-mode)
             (not (timerp pi-coding-agent--parser-reconcile-timer)))
    (let ((buffer (current-buffer))
          (generation pi-coding-agent--parser-lifecycle-generation)
          (session-generation pi-coding-agent--session-transition-generation)
          (timer (timer-create)))
      (condition-case nil
          (progn
            (timer-set-function
             timer #'pi-coding-agent--run-parser-reconciliation
             (list buffer generation session-generation))
            (timer-set-time
             timer
             (timer-relative-time nil
                                  pi-coding-agent-parser-reconcile-delay))
            (timer-activate timer)
            (setq pi-coding-agent--parser-reconcile-timer timer))
        (error
         (setq pi-coding-agent--parser-reconcile-timer nil))))))

(defun pi-coding-agent--parser-window-scrolled (window _display-start)
  "Schedule parser reconciliation when WINDOW showing this buffer scrolls."
  (when (eq (window-buffer window) (current-buffer))
    (pi-coding-agent--schedule-parser-reconciliation)))

(defun pi-coding-agent--cancel-parser-reconciliation ()
  "Cancel parser reconciliation and invalidate delayed callbacks."
  (setq pi-coding-agent--parser-lifecycle-generation
        (1+ pi-coding-agent--parser-lifecycle-generation))
  (when (timerp pi-coding-agent--parser-reconcile-timer)
    (cancel-timer pi-coding-agent--parser-reconcile-timer))
  (setq pi-coding-agent--parser-reconcile-timer nil))

(defun pi-coding-agent--cleanup-parser-lifecycle ()
  "Cancel all local parser lifecycle state owned by this chat buffer."
  (pi-coding-agent--cancel-parser-reconciliation))

;;;; Chat Navigation

(defun pi-coding-agent--find-you-heading (search-fn)
  "Find the next You setext heading using SEARCH-FN.
SEARCH-FN is `re-search-forward' or `re-search-backward'.
Returns the position of the heading line start, or nil if not found."
  (save-excursion
    (let ((found nil))
      (while (and (not found)
                  (funcall search-fn pi-coding-agent--you-heading-re nil t))
        (let ((candidate (match-beginning 0)))
          (save-excursion
            (goto-char candidate)
            (when (pi-coding-agent--at-you-heading-p)
              (setq found candidate)))))
      found)))

(defun pi-coding-agent-next-message ()
  "Move to the next user message in the chat buffer."
  (interactive)
  (let ((pos (save-excursion
               (forward-line 1)
               (pi-coding-agent--find-you-heading #'re-search-forward))))
    (if pos
        (progn
          (goto-char pos)
          (when (get-buffer-window)
            (recenter 0)
            (pi-coding-agent--viewport-enter-reading
             (pi-coding-agent--viewport-window-state (selected-window))
             t)))
      (message "No more messages"))))

(defun pi-coding-agent-previous-message ()
  "Move to the previous user message in the chat buffer."
  (interactive)
  (let ((pos (save-excursion
               (beginning-of-line)
               (pi-coding-agent--find-you-heading #'re-search-backward))))
    (if pos
        (progn
          (goto-char pos)
          (when (get-buffer-window)
            (recenter 0)
            (pi-coding-agent--viewport-enter-reading
             (pi-coding-agent--viewport-window-state (selected-window))
             t)))
      (message "No previous message"))))

;;;; Copy Visible Text

(defun pi-coding-agent--visible-text-span-p (position)
  "Return non-nil when buffer text at POSITION contributes visible text.
This deliberately follows the package's existing visible-copy semantics:
active `invisible' text and text whose `display' property is the empty string
are omitted; nonempty display replacements and overlay display strings are not
expanded into synthetic buffer characters."
  (let ((invisible (get-text-property position 'invisible))
        (display (get-text-property position 'display)))
    (and (not (and invisible (invisible-p invisible)))
         (not (equal display "")))))

(defun pi-coding-agent--position-inside-omitted-text-p (position beg end)
  "Return non-nil when POSITION has no visible boundary in BEG..END.
A position strictly inside one omitted run, or between adjacent omitted property
runs, is hidden because neither neighboring character contributes visible text.
The outer run boundaries remain usable as adjacent visible positions."
  (and (< position end)
       (> position beg)
       (not (pi-coding-agent--visible-text-span-p position))
       (not (pi-coding-agent--visible-text-span-p (1- position)))))

(defun pi-coding-agent--visible-text (beg end)
  "Return visible text between BEG and END, preserving text properties.
Skips characters with `invisible' property matching `buffer-invisibility-spec'
and characters with `display' property equal to the empty string.
The returned string carries face properties from font-lock, which
display overlay strings render faithfully (bold, italic, code, etc.)."
  (let ((result nil)
        (pos beg))
    (while (< pos end)
      (let ((next (min
                   (next-single-char-property-change pos 'invisible nil end)
                   (next-single-char-property-change pos 'display nil end))))
        (when (pi-coding-agent--visible-text-span-p pos)
          (push (buffer-substring pos next) result))
        (setq pos next)))
    (apply #'concat (nreverse result))))

(defun pi-coding-agent--visible-text-with-position-map (beg end position)
  "Project visible buffer text from BEG to END and map POSITION into it.
Return a plist with `:text', `:positions', and `:index'.
`:positions' is a vector parallel to `:text': element N is the exact buffer
position of visible character N.  `:index' is the visible boundary at POSITION,
namely the number of projected characters whose source positions precede it.
A nonempty visible half-open range [A,B) maps back to the real buffer envelope
from `(aref POSITIONS A)' through one past `(aref POSITIONS (1- B))'.  This
preserves hidden inline spans inside a visible candidate while excluding hidden
prefixes and suffixes from its bounds.

The caller owns bounding BEG and END; this helper never widens or fontifies the
buffer.  Its visibility rule is exactly `pi-coding-agent--visible-text''s and,
like that function, does not interpret overlay display replacement strings."
  (unless (and (<= beg position) (<= position end))
    (error "Position %s is outside visible input range %s..%s"
           position beg end))
  (let ((chunks nil)
        (source-positions (make-vector (- end beg) nil))
        (visible-count 0)
        (pos beg)
        index index-set)
    (while (< pos end)
      (let ((next (min
                   (next-single-char-property-change pos 'invisible nil end)
                   (next-single-char-property-change pos 'display nil end))))
        (if (pi-coding-agent--visible-text-span-p pos)
            (progn
              (push (buffer-substring-no-properties pos next) chunks)
              (unless index-set
                (when (<= position next)
                  (setq index (+ visible-count
                                 (max 0 (min (- position pos)
                                             (- next pos)))))
                  (setq index-set t)))
              (let ((source pos))
                (while (< source next)
                  (aset source-positions visible-count source)
                  (setq source (1+ source)
                        visible-count (1+ visible-count)))))
          (unless index-set
            (when (<= position next)
              (setq index visible-count
                    index-set t))))
        (setq pos next)))
    (list :text (apply #'concat (nreverse chunks))
          :positions (cl-subseq source-positions 0 visible-count)
          :index (or index visible-count))))

(defun pi-coding-agent--filter-buffer-substring (beg end &optional delete)
  "Filter function for `filter-buffer-substring-function' in chat buffers.
When `pi-coding-agent-copy-raw-markdown' is nil, returns only visible
text between BEG and END.  If DELETE is non-nil, also removes the region.
Raw copying keeps Markdown characters but strips internal render properties."
  (if pi-coding-agent-copy-raw-markdown
      (substring-no-properties (buffer-substring--filter beg end delete))
    (prog1 (substring-no-properties (pi-coding-agent--visible-text beg end))
      (when delete (delete-region beg end)))))

(defvar-local pi-coding-agent--canonical-buffer-name nil
  "Stable session buffer name for this chat buffer.
A chat buffer may also be backed by a transcript file, but session lookup
still uses this name to find the live conversation.")

(defvar-local pi-coding-agent--canonical-session-directory nil
  "Stable session directory for this chat buffer.
Project lookup, window toggling, and path completion use this directory even
when the buffer is also backed by a transcript file elsewhere.")

(defvar-local pi-coding-agent--canonical-session-name nil
  "Optional named-session suffix for this chat buffer.")

(defvar pi-coding-agent--chat-buffer)

(defun pi-coding-agent--chat-session-buffer-name (&optional buffer)
  "Return the stable session buffer name for chat BUFFER.
Falls back to the live `buffer-name' when BUFFER has no canonical name yet."
  (with-current-buffer (or buffer (current-buffer))
    (or pi-coding-agent--canonical-buffer-name
        (buffer-name))))

(defun pi-coding-agent--chat-session-directory (&optional buffer)
  "Return the stable session directory for chat BUFFER.
Falls back to BUFFER's `default-directory' when no canonical directory is
recorded yet."
  (with-current-buffer (or buffer (current-buffer))
    (or pi-coding-agent--canonical-session-directory
        default-directory)))

(defun pi-coding-agent--chat-session-name (&optional buffer)
  "Return the optional named-session suffix for chat BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    pi-coding-agent--canonical-session-name))

(defun pi-coding-agent--set-chat-session-identity (dir &optional session)
  "Record the stable session identity for the current chat buffer.
DIR is the session directory and SESSION is the optional named-session suffix."
  (setq pi-coding-agent--canonical-buffer-name
        (pi-coding-agent--buffer-name :chat dir session)
        pi-coding-agent--canonical-session-directory dir
        pi-coding-agent--canonical-session-name session
        default-directory dir))

(defun pi-coding-agent--restore-chat-buffer-read-only ()
  "Restore the normal read-only contract for chat buffers after saving."
  (setq buffer-read-only t))

(define-derived-mode pi-coding-agent-chat-mode md-ts-mode "Pi-Chat"
  "Major mode for displaying pi conversation.
Derives from `md-ts-mode' for tree-sitter syntax highlighting.
This is a read-only buffer showing the conversation history."
  :group 'pi-coding-agent
  (setq-local buffer-read-only t)
  ;; Chat buffers are generated read-only views.  Recording every incremental
  ;; streaming and rendering update retains large undo trees for content the
  ;; user cannot edit, so keep undo disabled for the lifetime of the buffer.
  (buffer-disable-undo)
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  ;; Hide markdown markup (**, `, ```) for cleaner display
  (setq-local md-ts-hide-markup t)
  (md-ts--set-hide-markup t)
  ;; Hidden turn structure must not be revealed by incremental search.
  ;; Emacs 31 defaults `search-invisible' to `open', which would reopen
  ;; text-property hidden headings if this buffer inherited it.
  (setq-local search-invisible nil)
  ;; Strip hidden markup from copy operations (M-w, C-w)
  (setq-local filter-buffer-substring-function
              #'pi-coding-agent--filter-buffer-substring)
  (setq-local pi-coding-agent--thinking-display pi-coding-agent-thinking-display)
  (setq-local pi-coding-agent--output-progress-display
              pi-coding-agent-output-progress-display)
  ;; Reuse the existing mode line; never add an Output header or window.
  (setq-local mode-line-format
              (append (if (listp mode-line-format)
                          mode-line-format
                        (list mode-line-format))
                      '((:eval (pi-coding-agent--output-progress-mode-line-string)))))
  (setq-local pi-coding-agent--tool-activity-display
              pi-coding-agent-tool-activity-display)
  (setq-local pi-coding-agent--activity-table (make-hash-table :test 'equal))
  (setq-local pi-coding-agent--tool-activity-index
              (make-hash-table :test 'equal))
  (setq-local pi-coding-agent--activity-turn-counter 0)
  (setq-local pi-coding-agent--current-activity-turn nil)
  (setq-local pi-coding-agent--tool-args-cache (make-hash-table :test 'equal))
  (setq-local pi-coding-agent--transient-tool-pairs
              (make-hash-table :test 'equal))
  (setq-local pi-coding-agent--tool-detail-buffers
              (make-hash-table :test 'equal))
  (setq-local pi-coding-agent--live-tool-blocks (make-hash-table :test 'equal))
  (setq-local pi-coding-agent--tool-block-order-counter 0)
  (setq-local pi-coding-agent--thinking-block-order-counter 0)
  (setq-local pi-coding-agent--history-load-generation 0)
  (setq-local pi-coding-agent--session-transition-generation 0)
  (setq-local pi-coding-agent--session-transition-active nil)
  (pi-coding-agent--warn-obsolete-scroll-setting)
  ;; Disable hl-line-mode: its post-command-hook overlay update causes
  ;; scroll oscillation in buffers with invisible text + variable heights.
  (setq-local global-hl-line-mode nil)
  (hl-line-mode -1)
  ;; Make window-point follow inserted text (like comint does).
  ;; This is key for natural scroll behavior during streaming.
  (setq-local window-point-insertion-type t)
  ;; Recent content is hot by default in a fresh chat buffer.
  (setq-local pi-coding-agent--hot-tail-start (copy-marker (point-min) nil))
  (pi-coding-agent--ensure-parser-ownership-advice)

  ;; Run after font-lock to undo markdown damage in tool overlays.
  (jit-lock-register #'pi-coding-agent--restore-tool-properties)

  ;; Structural turn headings are hidden with `invisible', which md-ts
  ;; fontification clears.  Restore them after every fontification pass.
  (jit-lock-register #'pi-coding-agent--restore-hidden-structure)

  ;; Decorate pipe tables lazily as they scroll into view.  History replay
  ;; eagerly decorates only the hot tail; this jit-lock pass renders older
  ;; tables on the same redisplay that fontifies them, so resumed sessions
  ;; stay fast to load yet every table becomes a grid once seen.
  (jit-lock-register #'pi-coding-agent--jit-decorate-tables)
  (jit-lock-register #'pi-coding-agent--jit-materialize-output-images)
  ;; Compute theme-derived faces used by chat overlays.
  (pi-coding-agent--update-theme-derived-faces)

  ;; Saving a transcript should not make the live chat editable.
  (add-hook 'after-save-hook #'pi-coding-agent--restore-chat-buffer-read-only nil t)
  (add-hook 'window-configuration-change-hook
            #'pi-coding-agent--maybe-refresh-hot-tail-tables nil t)
  (add-hook 'window-configuration-change-hook
            #'pi-coding-agent--schedule-parser-reconciliation nil t)
  (add-hook 'window-configuration-change-hook
            #'pi-coding-agent--maybe-settle-current-window t t)
  (add-hook 'post-command-hook
            #'pi-coding-agent--viewport-post-command t t)
  (add-hook 'window-scroll-functions
            #'pi-coding-agent--parser-window-scrolled nil t)
  (add-hook 'window-scroll-functions
            #'pi-coding-agent--viewport-window-scrolled t t)
  (add-hook 'window-size-change-functions
            #'pi-coding-agent--maybe-rebalance-windows)
  (add-hook 'window-size-change-functions
            #'pi-coding-agent--maybe-settle-frame-following-windows t)
  (add-hook 'kill-buffer-query-functions
            #'pi-coding-agent--session-kill-buffer-query nil t)
  (add-hook 'kill-buffer-hook #'pi-coding-agent--cleanup-on-kill nil t))

(put 'pi-coding-agent-chat-mode 'mode-class 'special)

(defun pi-coding-agent-complete ()
  "Complete at point, suppressing help text in the *Completions* buffer.
This wraps `completion-at-point' with `completion-show-help' bound to nil,
removing the instructional header that would otherwise appear."
  (interactive)
  (let ((completion-show-help nil))
    (completion-at-point)))

(defvar pi-coding-agent-input-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'pi-coding-agent-send)
    (define-key map (kbd "TAB") #'pi-coding-agent-complete)
    (define-key map (kbd "C-c C-k") #'pi-coding-agent-abort)
    (define-key map (kbd "C-c C-p") #'pi-coding-agent-menu)
    (define-key map (kbd "C-c C-r") #'pi-coding-agent-resume-session)
    (define-key map (kbd "M-p") #'pi-coding-agent-previous-input)
    (define-key map (kbd "M-n") #'pi-coding-agent-next-input)
    (define-key map (kbd "<C-up>") #'pi-coding-agent-previous-input)
    (define-key map (kbd "<C-down>") #'pi-coding-agent-next-input)
    (define-key map (kbd "C-r") #'pi-coding-agent-history-isearch-backward)
    (define-key map (kbd "C-y") #'pi-coding-agent-smart-yank)
    (define-key map (kbd "C-j") #'pi-coding-agent-input-newline-or-preview)
    (define-key map (kbd "C-c C-i") #'pi-coding-agent-attach-clipboard-image)
    (define-key map (kbd "C-c C-d") #'pi-coding-agent-remove-image-at-point)
    ;; Message queuing (steering only - follow-up handled by C-c C-c)
    (define-key map (kbd "C-c C-s") #'pi-coding-agent-queue-steering)
    map)
  "Keymap for `pi-coding-agent-input-mode'.")

;;;; Session Directory Detection

(defun pi-coding-agent--session-directory ()
  "Determine directory for the current pi session context.
Inside pi buffers, uses the chat buffer's stable session directory so manual
transcript saves do not retarget the live session.  Elsewhere, uses the
current project root when available, falling back to `default-directory'.
Always returns an expanded absolute path; remote TRAMP home text is preserved."
  (pi-coding-agent--route-preserving-expand-file-name
   (cond
    ((derived-mode-p 'pi-coding-agent-chat-mode)
     (pi-coding-agent--chat-session-directory))
    ((derived-mode-p 'pi-coding-agent-input-mode)
     (if (buffer-live-p pi-coding-agent--chat-buffer)
         (with-current-buffer pi-coding-agent--chat-buffer
           (pi-coding-agent--chat-session-directory))
       default-directory))
    (t
     (or (when-let* ((proj (project-current)))
           ;; `project-current' may return an instance whose backend
           ;; never defined a `project-root' method (older projectile
           ;; returns (projectile . DIR)).  Recover the root from that
           ;; cons shape, else degrade to `default-directory' instead
           ;; of crashing session startup on `cl-no-applicable-method'.
           (condition-case nil
               (project-root proj)
             (cl-no-applicable-method
              (when (and (consp proj) (stringp (cdr proj)))
                (cdr proj)))))
         default-directory)))))

;;;; Buffer Naming & Creation

(defun pi-coding-agent--buffer-name (type dir &optional session)
  "Generate buffer name for TYPE (:chat or :input) in DIR.
Optional SESSION name creates a named session.
Uses abbreviated directory for readability in buffer lists."
  (let ((type-str (pcase type
                    (:chat "chat")
                    (:input "input")))
        (abbrev-dir (pi-coding-agent--route-preserving-abbreviate-file-name
                     dir)))
    (if (and session (not (string-empty-p session)))
        (format "*pi-coding-agent-%s:%s<%s>*" type-str abbrev-dir session)
      (format "*pi-coding-agent-%s:%s*" type-str abbrev-dir))))

(defun pi-coding-agent--find-session (dir &optional session)
  "Find existing chat buffer for DIR and SESSION.
Matches the chat buffer's stable session identity, even when the buffer is
also visiting a transcript file and therefore has a different live name."
  (let ((target-name (pi-coding-agent--buffer-name :chat dir session)))
    (cl-find-if
     (lambda (buf)
       (and (buffer-live-p buf)
            (with-current-buffer buf
              (and (derived-mode-p 'pi-coding-agent-chat-mode)
                   (equal (pi-coding-agent--chat-session-buffer-name)
                          target-name)))))
     (buffer-list))))

(defun pi-coding-agent--get-or-create-buffer (type dir &optional session)
  "Get or create buffer of TYPE for DIR and optional SESSION.
TYPE is :chat or :input.  Returns the buffer.
Existing buffers keep their state; session metadata is refreshed explicitly
by session setup code."
  (let* ((name (pi-coding-agent--buffer-name type dir session))
         (existing (if (eq type :chat)
                       (pi-coding-agent--find-session dir session)
                     (get-buffer name)))
         (buf (or existing (generate-new-buffer name))))
    (unless existing
      (with-current-buffer buf
        (pcase type
          (:chat
           (pi-coding-agent-chat-mode)
           (pi-coding-agent--set-chat-session-identity dir session))
          (:input
           (pi-coding-agent-input-mode)
           (setq default-directory dir)))))
    buf))

;;;; Project Buffer Discovery

(defun pi-coding-agent--normalize-directory (dir)
  "Normalize DIR for exact path comparisons.
Returns an expanded absolute path with a trailing slash."
  (pi-coding-agent--route-preserving-file-name-as-directory
   (pi-coding-agent--route-preserving-expand-file-name dir)))

(defun pi-coding-agent-project-buffers ()
  "Return pi chat buffers for the current project directory.
Matches buffers by their stable session directory, not by the live buffer name
or transcript file location.  Returns a list ordered by `buffer-list'
recency, with the most recent buffer first."
  (let ((target-dir (pi-coding-agent--normalize-directory
                     (pi-coding-agent--session-directory))))
    (cl-remove-if-not
     (lambda (buf)
       (and (buffer-live-p buf)
            (with-current-buffer buf
              (and (derived-mode-p 'pi-coding-agent-chat-mode)
                   (stringp (pi-coding-agent--chat-session-directory))
                   (string=
                    (pi-coding-agent--normalize-directory
                     (pi-coding-agent--chat-session-directory))
                    target-dir)))))
     (buffer-list))))

;;;; Window Hiding

(defun pi-coding-agent--hide-session-windows ()
  "Hide the current pi session in the selected frame.
Preserves this frame's window layout by deleting input windows (the
child splits created by `pi-coding-agent--display-buffers') and
replacing chat windows with their previous buffers via `bury-buffer'.

Must be called from a pi chat or input buffer.  Only affects windows
of the current session in the selected frame."
  (let ((chat-buf (pi-coding-agent--get-chat-buffer))
        (input-buf (pi-coding-agent--get-input-buffer)))
    (when (buffer-live-p input-buf)
      (dolist (win (get-buffer-window-list input-buf nil))
        (ignore-errors (delete-window win))))
    (when (buffer-live-p chat-buf)
      (dolist (win (get-buffer-window-list chat-buf nil))
        (with-selected-window win
          (bury-buffer))))))

;;;; Buffer-Local Session Variables

(defvar-local pi-coding-agent--process nil
  "The pi RPC subprocess for this session.")

(defvar-local pi-coding-agent--process-version nil
  "Detected pi CLI version for the current process.")

(defun pi-coding-agent--set-process (process)
  "Set the pi RPC subprocess PROCESS for this session.
Resets cached process version and starts a delayed version probe for
new live processes in interactive sessions."
  (when (and pi-coding-agent--process (null process))
    (pi-coding-agent--progress-finish "error"))
  (setq pi-coding-agent--process process
        pi-coding-agent--process-version nil)
  (when (and (processp process)
             (process-live-p process)
             (not noninteractive))
    (pi-coding-agent--probe-process-version-async (current-buffer))))

(defvar-local pi-coding-agent--chat-buffer nil
  "Reference to the chat buffer for this session.")

(defun pi-coding-agent--set-chat-buffer (buffer)
  "Set the chat BUFFER reference for this session.
In input buffers, also store BUFFER in `other-window-scroll-buffer'
so built-in other-window scrolling commands target the linked chat."
  (setq pi-coding-agent--chat-buffer buffer)
  (when (derived-mode-p 'pi-coding-agent-input-mode)
    (setq-local other-window-scroll-buffer buffer)))

(defvar-local pi-coding-agent--input-buffer nil
  "Reference to the input buffer for this session.")

(defvar pi-coding-agent-input-state-change-hook nil
  "Hook run in a linked input buffer after authoritative state changes.")

(defun pi-coding-agent--notify-input-state-change ()
  "Notify the linked input buffer that current runtime state changed."
  (when (buffer-live-p pi-coding-agent--input-buffer)
    (with-current-buffer pi-coding-agent--input-buffer
      (run-hooks 'pi-coding-agent-input-state-change-hook))))

(defvar pi-coding-agent--activity-phase)

(defun pi-coding-agent--set-input-buffer (buffer)
  "Set the input BUFFER reference for this session."
  (let ((old-buffer pi-coding-agent--input-buffer)
        (phase pi-coding-agent--activity-phase))
    (unless (eq old-buffer buffer)
      (when (and old-buffer (buffer-live-p old-buffer))
        (pi-coding-agent--run-activity-phase-functions
         (current-buffer) old-buffer phase "idle" 'input-unlink))
      (setq pi-coding-agent--input-buffer buffer)
      (when (and buffer (buffer-live-p buffer))
        (pi-coding-agent--set-activity-phase phase 'input-link t)))))

(defvar-local pi-coding-agent--output-progress-display 'legacy
  "Effective progress presentation for this session.
Copied from `pi-coding-agent-output-progress-display' when the chat is created.")

(defun pi-coding-agent--segmented-progress-p ()
  "Return non-nil when this buffer uses segmented progress."
  (eq pi-coding-agent--output-progress-display 'segmented))

(defun pi-coding-agent--set-output-progress-display (display)
  "Set effective progress DISPLAY for the current chat buffer."
  (setq pi-coding-agent--output-progress-display display)
  (pi-coding-agent--redraw-progress))

(defvar-local pi-coding-agent--thinking-display nil
  "Completed-thinking display mode for this chat buffer.
One of the symbols `visible' or `hidden'. Live streaming thinking is always
shown while the assistant is still working; this mode is applied when a
thinking block completes and whenever completed thinking is redisplayed later.
Temporary per-block TAB toggles do not change this buffer-local preference.")

(defun pi-coding-agent--set-thinking-display (mode)
  "Set completed-thinking display MODE for the current chat buffer."
  (setq pi-coding-agent--thinking-display mode))

(defun pi-coding-agent--thinking-display-mode ()
  "Return the active completed-thinking display mode for this chat buffer."
  (or pi-coding-agent--thinking-display
      pi-coding-agent-thinking-display
      'visible))

(defvar-local pi-coding-agent--canonical-messages nil
  "Canonical session messages cached for idle history rebuilds.
This is updated from successful history loads and completed agent turns.  It is
used when the buffer needs a canonical transcript again, such as reload,
resume, fork, or explicit history rerenders, so the buffer does not have to
parse rendered text back into message structure.")

(defun pi-coding-agent--set-canonical-messages (messages)
  "Set canonical session MESSAGES for the current chat buffer."
  (setq pi-coding-agent--canonical-messages messages))

(defvar-local pi-coding-agent--history-load-generation 0
  "Monotonic generation number for in-flight canonical history loads.
Each new history request or local outbound send bumps this counter so stale
callbacks cannot rebuild the chat buffer over newer session state.")

(defun pi-coding-agent--set-history-load-generation (generation)
  "Set canonical history-load GENERATION for the current chat buffer."
  (setq pi-coding-agent--history-load-generation generation))

(defun pi-coding-agent--invalidate-history-loads ()
  "Invalidate pending canonical history requests and return the new generation."
  (let ((next (1+ (or pi-coding-agent--history-load-generation 0))))
    (pi-coding-agent--set-history-load-generation next)
    next))

(defvar-local pi-coding-agent--session-transition-generation 0
  "Monotonic generation for async session-transition callbacks.
Each session switch, fork, or reset bumps this counter so stale callbacks
cannot apply older session identity or header state over a newer session view.")

(defvar-local pi-coding-agent--session-transition-active nil
  "Non-nil while a session switch or fork RPC is in flight.")

(defvar-local pi-coding-agent--session-transition-process nil
  "Process allowed to complete the active session transition.")

(defun pi-coding-agent--set-session-transition-generation (generation)
  "Set session-transition GENERATION for the current chat buffer."
  (setq pi-coding-agent--session-transition-generation generation))

(defun pi-coding-agent--begin-session-transition (&optional proc)
  "Invalidate pending session-transition callbacks and return the new generation.
Optional PROC may complete the transition before it becomes the current process."
  (let ((next (1+ (or pi-coding-agent--session-transition-generation 0))))
    (pi-coding-agent--set-session-transition-generation next)
    (setq pi-coding-agent--session-transition-active t
          pi-coding-agent--session-transition-process proc)
    next))

(defun pi-coding-agent--finish-session-transition (generation)
  "Mark session transition GENERATION finished when it is still current."
  (when (= generation pi-coding-agent--session-transition-generation)
    (setq pi-coding-agent--session-transition-active nil
          pi-coding-agent--session-transition-process nil)))

(defun pi-coding-agent--session-transition-active-p (&optional chat-buf)
  "Return non-nil when CHAT-BUF is switching sessions or forking."
  (with-current-buffer (or chat-buf (current-buffer))
    (and pi-coding-agent--session-transition-active t)))

(defun pi-coding-agent--session-transition-current-p (chat-buf proc generation)
  "Return non-nil when CHAT-BUF still expects PROC at GENERATION.
This keeps async session-transition callbacks from older switches, forks, or
resets from overwriting the current chat buffer state."
  (and (buffer-live-p chat-buf)
       (with-current-buffer chat-buf
         (and (or (eq pi-coding-agent--process proc)
                  (eq pi-coding-agent--session-transition-process proc))
              (= generation pi-coding-agent--session-transition-generation)))))

(defvar-local pi-coding-agent--streaming-marker nil
  "Marker for current streaming insertion point.")

(defun pi-coding-agent--set-streaming-marker (marker)
  "Set the streaming insertion point MARKER."
  (setq pi-coding-agent--streaming-marker marker))

(defvar-local pi-coding-agent--in-code-block nil
  "Non-nil when streaming inside a fenced code block.
Used to suppress ATX heading transforms inside code.")

(defvar-local pi-coding-agent--in-thinking-block nil
  "Non-nil while processing a thinking block for the current message.
Used for lifecycle resets when new messages or turns begin.")

(defvar-local pi-coding-agent--thinking-marker nil
  "Marker for insertion point inside the current thinking block.
Unlike `pi-coding-agent--streaming-marker', this marker stays anchored
in thinking text when other content blocks (for example, tool headers)
interleave during streaming.")

(defvar-local pi-coding-agent--thinking-start-marker nil
  "Marker for the start of the current thinking block.
Used to rewrite thinking content in place after whitespace normalization.")

(defvar-local pi-coding-agent--thinking-raw nil
  "Legacy raw thinking accumulator.
Kept nil during streaming; raw content now lives in chunked state.")

(defvar-local pi-coding-agent--thinking-raw-chunks nil
  "Raw thinking delta strings in reverse arrival order.")

(defvar-local pi-coding-agent--thinking-pending-chars nil
  "Pending trailing whitespace characters in reverse order.
Whitespace cannot be normalized until later content or thinking end arrives.")

(defvar-local pi-coding-agent--thinking-stream-started nil
  "Non-nil after the current thinking stream emits meaningful content.")

(defvar-local pi-coding-agent--thinking-live-expanded nil
  "Non-nil when the current live thinking block is user-expanded.")

(defvar-local pi-coding-agent--line-parse-state 'line-start
  "Parsing state for current line during streaming.
Values:
  `line-start' - at beginning of line, ready for heading or fence
  `fence-1'    - seen one backtick at line start
  `fence-2'    - seen two backticks at line start
  `mid-line'   - somewhere in middle of line

Starts as `line-start' because content begins after separator newline.")

;; pi-coding-agent--status is defined in pi-coding-agent-core.el as the single source of truth
;; for session activity state (idle, sending, streaming, compacting)

(defvar-local pi-coding-agent--activity-phase "idle"
  "Fine-grained activity phase for header-line display.
One of \"thinking\", \"replying\", \"running\",
\"compact\", or \"idle\".
Always populated and rendered in a fixed-width slot.")

(defun pi-coding-agent--run-activity-phase-functions
    (chat-buf input-buf old-phase new-phase reason)
  "Run activity phase functions for CHAT-BUF and INPUT-BUF.
OLD-PHASE is the previously applied phase.  NEW-PHASE is the phase that
is now applied.  REASON explains why the application happened.  User functions
are isolated so a customization error cannot break rendering or state
transitions."
  (dolist (fn pi-coding-agent-activity-phase-functions)
    (condition-case-unless-debug err
        (funcall fn chat-buf input-buf old-phase new-phase reason)
      (error
       (display-warning
        'pi-coding-agent
        (format "Activity phase function %S failed: %s"
                fn (error-message-string err))
        :error)))))

(defvar pi-coding-agent--progress-aggregate)
(defvar pi-coding-agent--progress-running-label)

(defun pi-coding-agent--set-activity-phase (phase &optional reason force)
  "Set activity PHASE for header-line display in current chat buffer.
PHASE should be one of \"thinking\", \"replying\",
\"running\", \"compact\", or \"idle\".  REASON defaults to
`phase-change'.  When FORCE is non-nil, rerun
`pi-coding-agent-activity-phase-functions' even if PHASE did not change.
Returns non-nil when the phase changed."
  (let ((chat-buf (pi-coding-agent--get-chat-buffer))
        (reason (or reason 'phase-change)))
    (if (and chat-buf
             (buffer-live-p chat-buf)
             (not (eq chat-buf (current-buffer))))
        (with-current-buffer chat-buf
          (pi-coding-agent--set-activity-phase phase reason force))
      (let* ((old-phase pi-coding-agent--activity-phase)
             (changed (not (equal old-phase phase))))
        (when (or changed force)
          (setq pi-coding-agent--activity-phase phase)
          (cond
           ((memq reason '(reset teardown))
            (pi-coding-agent--progress-reset))
           (changed
            (if (equal phase "idle")
                (pi-coding-agent--progress-finish)
              (pi-coding-agent--update-progress
               pi-coding-agent--progress-aggregate
               pi-coding-agent--progress-running-label))))
          (pi-coding-agent--run-activity-phase-functions
           (current-buffer) pi-coding-agent--input-buffer old-phase phase reason))
        changed))))

;;;; Cached Execution Progress

(defvar-local pi-coding-agent--progress-aggregate nil
  "Lightweight whole-turn aggregate supplied by the activity renderer.")
(defvar-local pi-coding-agent--progress-running-label nil
  "Bounded name of the single running tool, or nil.")
(defvar-local pi-coding-agent--progress-origin nil
  "Live request start time, retained across automatic retries.")
(defvar-local pi-coding-agent--progress-active nil
  "Non-nil while elapsed time may be sampled at semantic events.")
(defvar-local pi-coding-agent--progress-pending-prompt nil
  "Submitted prompt origin awaiting its live canonical user echo.")
(defvar-local pi-coding-agent--progress-pending-steers nil
  "FIFO of steering submission entries, each (ORIGIN . TEXT).
Entries carry only submitted text, not attachments or tool payloads.")
(defvar-local pi-coding-agent--progress-elapsed-cache nil
  "Elapsed seconds sampled at the most recent semantic progress event.")
(defvar-local pi-coding-agent--progress-outcome nil
  "Terminal outcome: \"done\", \"aborted\", \"error\", or nil.")
(defvar-local pi-coding-agent--progress-cache nil
  "Semantic progress snapshot; equal updates do not sample or redraw.")
(defvar-local pi-coding-agent--progress-parts nil
  "Cached progress strings, ordered phase/error, label, counts, elapsed.")
(defvar-local pi-coding-agent--progress-help nil
  "Full cached progress description, including counts and elapsed time.")

(defvar mode-line-window)

(defun pi-coding-agent--progress-display-window ()
  "Return the window whose status line is being evaluated."
  (if (and (boundp 'mode-line-window) (window-live-p mode-line-window))
      mode-line-window
    (selected-window)))

(defun pi-coding-agent--progress-chat-buffer ()
  "Return the authoritative chat buffer, requiring reciprocal Input linkage."
  (cond
   ((derived-mode-p 'pi-coding-agent-chat-mode) (current-buffer))
   ((and (derived-mode-p 'pi-coding-agent-input-mode)
         (buffer-live-p pi-coding-agent--chat-buffer)
         (eq (buffer-local-value 'pi-coding-agent--input-buffer
                                 pi-coding-agent--chat-buffer)
             (current-buffer)))
    pi-coding-agent--chat-buffer)))

(defun pi-coding-agent--redraw-progress ()
  "Request redisplay only in this chat and its reciprocally linked Input.
Does not select windows, fetch stats, or perform display-position calculations."
  (force-mode-line-update)
  (when (and (buffer-live-p pi-coding-agent--input-buffer)
             (eq (buffer-local-value 'pi-coding-agent--chat-buffer
                                     pi-coding-agent--input-buffer)
                 (current-buffer)))
    (with-current-buffer pi-coding-agent--input-buffer
      (force-mode-line-update))))

(defun pi-coding-agent--progress-running-count (aggregate)
  "Return running tool count in AGGREGATE.
Accept both the existing running-name list and numeric aggregate counts."
  (let ((running (plist-get aggregate :running)))
    (if (numberp running) running (length running))))

(defun pi-coding-agent--progress-elapsed ()
  "Return cached elapsed seconds, without sampling the clock."
  pi-coding-agent--progress-elapsed-cache)

(defun pi-coding-agent--progress-phase ()
  "Return the effective cached phase for this request."
  (or pi-coding-agent--progress-outcome
      (when (and pi-coding-agent--progress-active
                 (not (equal pi-coding-agent--activity-phase "compact"))
                 (> (pi-coding-agent--progress-running-count
                     pi-coding-agent--progress-aggregate) 0))
        "running")
      pi-coding-agent--activity-phase))

(defun pi-coding-agent--cache-progress-parts ()
  "Build bounded display parts from the current semantic progress snapshot."
  (let* ((aggregate pi-coding-agent--progress-aggregate)
         (phase (pi-coding-agent--progress-phase))
         (running (pi-coding-agent--progress-running-count aggregate))
         (failed (or (plist-get aggregate :failed) 0))
         (calls (or (plist-get aggregate :calls) 0))
         (completed (or (plist-get aggregate :completed)
                        (max 0 (- calls running))))
         (phase-face (if (member phase '("error" "aborted"))
                         'error 'pi-coding-agent-activity-phase)))
    (setq pi-coding-agent--progress-parts
          (delq nil
                (list
                 (concat
                  (cond
                   ((> failed 0)
                    (propertize (format "!%d " failed) 'face 'error))
                   ((equal phase "error") (propertize "! " 'face 'error)))
                  (propertize phase 'face phase-face))
                 (when (and (not pi-coding-agent--progress-outcome)
                            (not (equal phase "compact")) (> running 0))
                   (if (= running 1)
                       (or pi-coding-agent--progress-running-label "1 running")
                     (format "%d running" running)))
                 (when (> calls 0) (format "%d/%d calls" completed calls))
                 (when pi-coding-agent--progress-elapsed-cache
                   (format "%.1fs" pi-coding-agent--progress-elapsed-cache)))))
    (setq pi-coding-agent--progress-help
          (concat (string-join pi-coding-agent--progress-parts " · ")
                  (when (> failed 0)
                    (format " · %d call%s failed" failed
                            (if (= failed 1) "" "s")))))))

(defun pi-coding-agent--update-progress (aggregate &optional running-label)
  "Cache whole-turn AGGREGATE and bounded RUNNING-LABEL at a semantic event.
Only a changed phase, outcome, aggregate, or label samples elapsed time and
requests redisplay.  Display evaluation never calls this function.  The
renderer supplies lightweight authoritative counts, never tool payloads."
  (when-let* ((chat (pi-coding-agent--progress-chat-buffer)))
    (with-current-buffer chat
      (let* ((aggregate (copy-tree aggregate))
             (label (when (and (stringp running-label)
                               (= 1 (pi-coding-agent--progress-running-count
                                     aggregate)))
                      (truncate-string-to-width
                       (replace-regexp-in-string
                        "[\n\r\t]+" " " (substring running-label 0
                                                    (min 160 (length running-label))))
                       40 nil nil "…"))))
        ;; Terminal and compaction states must not retain an active tool label
        ;; or running count, including late tool results after termination.
        (when (or pi-coding-agent--progress-outcome
                  (member pi-coding-agent--activity-phase '("compact" "idle")))
          (setq label nil)
          (when aggregate (setq aggregate (plist-put aggregate :running 0))))
        (let ((snapshot
               (list (let ((pi-coding-agent--progress-aggregate aggregate))
                       (pi-coding-agent--progress-phase))
                     aggregate label pi-coding-agent--progress-origin)))
          (unless (equal snapshot pi-coding-agent--progress-cache)
            (setq pi-coding-agent--progress-cache snapshot
                  pi-coding-agent--progress-aggregate aggregate
                  pi-coding-agent--progress-running-label label)
            (when (and pi-coding-agent--progress-active
                       pi-coding-agent--progress-origin)
              (setq pi-coding-agent--progress-elapsed-cache
                    (max 0.0 (- (float-time) pi-coding-agent--progress-origin))))
            (pi-coding-agent--cache-progress-parts)
            (pi-coding-agent--redraw-progress)
            t))))))

(defun pi-coding-agent--progress-start (&optional origin)
  "Start a new request from submitted ORIGIN, or the current time.
ORIGIN is elapsed-clock seconds, not a historical session timestamp."
  (setq pi-coding-agent--progress-origin (or origin (float-time))
        pi-coding-agent--progress-active t
        pi-coding-agent--progress-elapsed-cache 0.0
        pi-coding-agent--progress-outcome nil
        pi-coding-agent--progress-cache nil
        pi-coding-agent--progress-aggregate nil
        pi-coding-agent--progress-running-label nil)
  (pi-coding-agent--update-progress nil))

(defun pi-coding-agent--progress-submit-steer (text)
  "Record TEXT and its submission time without changing the active turn.
Return an entry token used to remove a rejected steering submission."
  (when-let* ((chat (pi-coding-agent--progress-chat-buffer)))
    (with-current-buffer chat
      (let ((entry (cons (float-time) text)))
        (setq pi-coding-agent--progress-pending-steers
              (nconc pi-coding-agent--progress-pending-steers (list entry)))
        entry))))

(defun pi-coding-agent--progress-reject-steer (entry)
  "Remove rejected steering ENTRY without altering the active turn."
  (setq pi-coding-agent--progress-pending-steers
        (delq entry pi-coding-agent--progress-pending-steers)))

(defun pi-coding-agent--progress-accept-user (&optional canonical-text local-echo)
  "Accept a live canonical user boundary for CANONICAL-TEXT and LOCAL-ECHO.
A pending prompt echo retains its preflight origin, including expanded slash
prompts without LOCAL-ECHO.  Otherwise a queued steering echo starts a fresh
turn at its submitted origin.  LOCAL-ECHO without a pending submission does
not restart timing.  Unsubmitted external messages start at receipt.
CANONICAL-TEXT is the canonical plain text; expanded echoes consume pending
submissions in authoritative FIFO order rather than requiring text equality.
Never call this helper from history replay."
  (ignore canonical-text)
  (when-let* ((chat (pi-coding-agent--progress-chat-buffer)))
    (with-current-buffer chat
      (cond
       (pi-coding-agent--progress-pending-prompt
        (setq pi-coding-agent--progress-pending-prompt nil))
       (local-echo nil)
       (pi-coding-agent--progress-pending-steers
        (let ((entry (pop pi-coding-agent--progress-pending-steers)))
          (pi-coding-agent--progress-start (car entry))))
       (t (pi-coding-agent--progress-start))))))

(defun pi-coding-agent--progress-resume ()
  "Resume a same-request automatic retry, retaining its original start time."
  (when pi-coding-agent--progress-origin
    (setq pi-coding-agent--progress-active t
          pi-coding-agent--progress-outcome nil)
    (pi-coding-agent--update-progress pi-coding-agent--progress-aggregate)))

(defun pi-coding-agent--progress-finish (&optional outcome)
  "Freeze timing and clear running tools with terminal OUTCOME.
OUTCOME defaults to \"done\".  Completion cannot overwrite a previously
recorded abort or error.  A request without a live origin has no elapsed time."
  (when (or pi-coding-agent--progress-origin
            (member outcome '("aborted" "error")))
    (let ((outcome (or outcome "done")))
      (unless (and (equal outcome "done")
                   (member pi-coding-agent--progress-outcome '("aborted" "error")))
        (setq pi-coding-agent--progress-outcome outcome)))
    (when pi-coding-agent--progress-active
      (setq pi-coding-agent--progress-elapsed-cache
            (max 0.0 (- (float-time) pi-coding-agent--progress-origin)))))
  ;; A prompt that completed without a user echo must not claim the next
  ;; steering echo.  Steering survives ordinary completion until accepted.
  (setq pi-coding-agent--progress-pending-prompt nil)
  (when (member pi-coding-agent--progress-outcome '("error" "aborted"))
    (setq pi-coding-agent--progress-pending-steers nil))
  (setq pi-coding-agent--progress-active nil)
  (let ((aggregate (copy-tree pi-coding-agent--progress-aggregate)))
    (when aggregate (setq aggregate (plist-put aggregate :running 0)))
    (pi-coding-agent--update-progress aggregate)))

(defun pi-coding-agent--progress-reset ()
  "Clear live timing and counts for history, reload, reset, or teardown.
Preserves the session's effective display preference."
  (setq pi-coding-agent--progress-origin nil
        pi-coding-agent--progress-pending-prompt nil
        pi-coding-agent--progress-pending-steers nil
        pi-coding-agent--progress-active nil
        pi-coding-agent--progress-elapsed-cache nil
        pi-coding-agent--progress-outcome nil
        pi-coding-agent--progress-aggregate nil
        pi-coding-agent--progress-running-label nil)
  (pi-coding-agent--update-progress nil))

(defun pi-coding-agent--progress-string (&optional width)
  "Format cached progress, fitting WIDTH columns by dropping low priority parts.
The full cached state remains in help-echo even in a narrow window."
  (let* ((parts (or pi-coding-agent--progress-parts
                    (list pi-coding-agent--activity-phase)))
         (full (or pi-coding-agent--progress-help (string-join parts " · ")))
         (shown parts))
    (when width
      (while (and (cdr shown)
                  (> (string-width (string-join shown " · ")) width))
        (setq shown (butlast shown))))
    (propertize
     (if width
         (truncate-string-to-width (string-join shown " · ")
                                   (max 0 width) nil nil "…")
       (string-join parts " · "))
     'help-echo full)))

(defun pi-coding-agent--output-progress-mode-line-string ()
  "Show cached status in Output only when linked Input is absent in this frame."
  (when (and (pi-coding-agent--segmented-progress-p)
             (not (and (buffer-live-p pi-coding-agent--input-buffer)
                       (eq (buffer-local-value 'pi-coding-agent--chat-buffer
                                               pi-coding-agent--input-buffer)
                           (current-buffer))
                       (get-buffer-window pi-coding-agent--input-buffer
                                          (window-frame
                                           (pi-coding-agent--progress-display-window))))))
    (concat " │ " (pi-coding-agent--header-line-string))))

(defvar-local pi-coding-agent--cached-stats nil
  "Cached session statistics for header-line display.
Updated after each agent turn completes.")

(defvar-local pi-coding-agent--aborted nil
  "Non-nil if the current/last request was aborted.")

(defun pi-coding-agent--set-aborted (value)
  "Set the aborted flag to VALUE."
  (setq pi-coding-agent--aborted value)
  (when value
    (pi-coding-agent--progress-finish "aborted")))

(defvar-local pi-coding-agent--message-start-marker nil
  "Marker for start of current message content.
Used to replace raw markdown with rendered Org on message completion.")

(defun pi-coding-agent--set-message-start-marker (marker)
  "Set the message start MARKER."
  (setq pi-coding-agent--message-start-marker marker))

(defvar-local pi-coding-agent--tool-args-cache nil
  "Hash table mapping toolCallId to authoritative execution args.
Needed because `tool_execution_end' events do not include args.  This is
per-turn state and is cleared on turn end, history rebuild, and session reset.")

(defvar-local pi-coding-agent--transient-tool-pairs nil
  "Hash table mapping completed live toolCallIds to call/result pairs.
Entries bridge `tool_execution_end' to the next canonical message refresh.")

(defvar-local pi-coding-agent--tool-detail-buffers nil
  "Hash table mapping toolCallIds to read-only detail buffers.
The registry contains buffer identities only; complete payloads remain in
canonical messages or the bounded transient pair index.")

(defvar-local pi-coding-agent--live-tool-blocks nil
  "Hash table mapping toolCallId to live tool block records.
Concurrent preview and execution lifecycle work is keyed through this
registry so each live block keeps its own output and metadata.")

(defvar-local pi-coding-agent--tool-block-order-counter 0
  "Monotonic counter used to stamp tool block ordering metadata.")

(defvar-local pi-coding-agent--thinking-block-order-counter 0
  "Monotonic counter used to stamp completed thinking block metadata.")

(defvar-local pi-coding-agent--pending-tool-overlay nil
  "Compatibility overlay slot for legacy non-keyed helper paths.
Keyed live block helpers are authoritative for concurrent preview and
execution; this slot remains only for older single-tool flows.")

(defvar-local pi-coding-agent--assistant-header-shown nil
  "Non-nil if Assistant header has been shown for current prompt.
Used to avoid duplicate headers during retry sequences.")

(defvar-local pi-coding-agent--followup-queue nil
  "List of follow-up messages queued while agent is busy.
Messages are added when the user sends while streaming, compacting, or
waiting for local prompt preflight, post-run drain, or automatic retry.  The
oldest message is sent after the session settles, and dropped only after
prompt preflight accepts it.  This is simpler than using pi's RPC follow_up
command.")

(defun pi-coding-agent--message-envelope-p (message)
  "Return non-nil when MESSAGE is a text-plus-image envelope."
  (and (listp message)
       (plist-member message :text)
       (plist-member message :images)))

(defun pi-coding-agent--message-text (message)
  "Return MESSAGE's textual content without attachment identity."
  (if (pi-coding-agent--message-envelope-p message)
      (plist-get message :text)
    message))

(defun pi-coding-agent--message-images (message)
  "Return MESSAGE's ordered attachment UUID list, if any."
  (and (pi-coding-agent--message-envelope-p message)
       (plist-get message :images)))

(defun pi-coding-agent--message-transcript-text (message)
  "Return a non-owning transcript representation of MESSAGE."
  (concat (or (pi-coding-agent--message-text message) "")
          (mapconcat
           (lambda (image)
             (concat "\n" (pi-coding-agent--output-image-marker image)))
           (or (plist-get message :rpc-images)
               (mapcar (lambda (_uuid)
                         '(:type "image"))
                       (pi-coding-agent--message-images message)))
           "")))

(defun pi-coding-agent--push-followup (message)
  "Push MESSAGE onto the follow-up queue."
  (push message pi-coding-agent--followup-queue))

(defun pi-coding-agent--dequeue-followup ()
  "Dequeue and return the oldest follow-up message, or nil if empty.
Follow-ups are processed in FIFO order: first pushed, first sent."
  (when pi-coding-agent--followup-queue
    (let ((text (car (last pi-coding-agent--followup-queue))))
      (setq pi-coding-agent--followup-queue
            (butlast pi-coding-agent--followup-queue))
      text)))

(defun pi-coding-agent--clear-followup-queue ()
  "Clear all pending follow-up messages."
  (setq pi-coding-agent--followup-queue nil))

(defun pi-coding-agent--followups-in-fifo-order ()
  "Return queued follow-up messages in the order they would be sent."
  (reverse pi-coding-agent--followup-queue))

(defun pi-coding-agent--restore-input-text (text)
  "Restore TEXT or a complete message envelope to the linked input buffer.
Recovered text is older than any draft currently in the input buffer, so it is
placed first and separated from the draft by a blank line."
  (when-let* ((input-buf pi-coding-agent--input-buffer)
              ((buffer-live-p input-buf)))
    (with-current-buffer input-buf
      (let ((draft (buffer-string))
            (restored (if (pi-coding-agent--message-envelope-p text)
                          (pi-coding-agent--image-envelope-draft text)
                        text)))
        (erase-buffer)
        (insert restored)
        (unless (string-empty-p draft)
          (insert "\n\n" draft))
        (goto-char (point-max))))))

(defun pi-coding-agent--restore-followup-queue-to-input ()
  "Move all queued follow-ups back to the input buffer and clear the queue.
If the linked input buffer is gone, leave the queue intact rather than losing
user text."
  (cond
   ((null pi-coding-agent--followup-queue) t)
   ((buffer-live-p pi-coding-agent--input-buffer)
    (let ((text (pi-coding-agent--followups-in-fifo-order)))
      (pi-coding-agent--clear-followup-queue)
      (dolist (message (reverse text))
        (pi-coding-agent--restore-input-text message)))
    t)
   (t nil)))

(defun pi-coding-agent--peek-followup ()
  "Return the oldest queued follow-up message without removing it."
  (car (last pi-coding-agent--followup-queue)))

(defun pi-coding-agent--drop-followup (message)
  "Remove MESSAGE when it is the oldest queued follow-up.
Return non-nil when a message was removed.  Follow-ups are acknowledged after
prompt preflight succeeds, so rejected queued prompts remain available."
  (when (and pi-coding-agent--followup-queue
             (equal (pi-coding-agent--peek-followup) message))
    (pi-coding-agent--dequeue-followup)
    t))

(defvar-local pi-coding-agent--followup-drain-timer nil
  "Timer waiting to drain the local follow-up queue after Pi settles.")

(defun pi-coding-agent--followup-drain-pending-p ()
  "Return non-nil when a local follow-up drain is pending."
  (and pi-coding-agent--followup-drain-timer t))

(defvar-local pi-coding-agent--local-user-message nil
  "Text of user message we displayed locally, awaiting pi's echo.
Set when displaying a user message (normal send, follow-up).
Cleared when we receive message_start role=user from pi.
When nil and we receive message_start role=user, we display it.
When set but different from pi's message, we display pi's version
\(e.g., expanded template).")

(defvar-local pi-coding-agent--prompt-start-wait-active nil
  "Non-nil while a prompt is waiting for response, agent_start, or fallback.")

(defun pi-coding-agent--prompt-start-wait-active-p ()
  "Return non-nil when local prompt preflight still owns the next turn."
  (and pi-coding-agent--prompt-start-wait-active t))

(defun pi-coding-agent--session-busy-p (&optional chat-buf)
  "Return non-nil when CHAT-BUF has active or locally pending work.
When CHAT-BUF is nil, inspect the current buffer.  This includes Pi-owned
activity from `pi-coding-agent--status' plus session transitions, prompt
preflight, and follow-up drain waits."
  (with-current-buffer (or chat-buf (current-buffer))
    (or (memq pi-coding-agent--status '(sending streaming compacting))
        (pi-coding-agent--session-transition-active-p)
        (pi-coding-agent--prompt-start-wait-active-p)
        (pi-coding-agent--followup-drain-pending-p))))

(defun pi-coding-agent--canonical-rerender-safe-p ()
  "Return non-nil when the chat buffer may rebuild from canonical messages.
A locally displayed user prompt awaiting pi's echo is newer than the cached
canonical history, so rebuilding now would erase that visible turn."
  (and (eq pi-coding-agent--status 'idle)
       (not (pi-coding-agent--prompt-start-wait-active-p))
       (not (pi-coding-agent--followup-drain-pending-p))
       (null pi-coding-agent--local-user-message)))

(defvar-local pi-coding-agent--extension-status nil
  "Alist of extension status messages for header-line display.
Keys are extension identifiers (strings), values are status text.")

(defvar-local pi-coding-agent--working-message nil
  "Transient extension working message for header-line display.")

(defvar-local pi-coding-agent--unsupported-extension-ui-methods-warned nil
  "Unsupported extension UI method names already warned for this pi session.")

(defun pi-coding-agent--record-unsupported-extension-ui-warning (method)
  "Record an unsupported extension UI warning for METHOD.
Return non-nil when METHOD had not already been warned for this pi session."
  (unless (member method pi-coding-agent--unsupported-extension-ui-methods-warned)
    (push method pi-coding-agent--unsupported-extension-ui-methods-warned)
    t))

(defun pi-coding-agent--clear-unsupported-extension-ui-warnings ()
  "Forget unsupported extension UI warnings for the current pi session."
  (setq pi-coding-agent--unsupported-extension-ui-methods-warned nil))

(defvar-local pi-coding-agent--session-name nil
  "Cached session name for header-line display.
Extracted from session_info entries when session is loaded or switched.")

(defvar-local pi-coding-agent--commands nil
  "List of available commands from pi.
Each entry is a plist with :name, :source, and :description.
Optional :location (\"user\" or \"project\") and :path may be present.
Source is \"prompt\", \"extension\", or \"skill\".")

(defvar pi-coding-agent--builtin-commands
  '(("compact" :handler pi-coding-agent-compact       :args optional)
    ("new"     :handler pi-coding-agent-new-session)
    ("model"   :handler pi-coding-agent-select-model  :args optional)
    ("session" :handler pi-coding-agent-session-stats)
    ("name"    :handler pi-coding-agent-set-session-name :args required)
    ("fork"    :handler pi-coding-agent-fork)
    ("resume"  :handler pi-coding-agent-resume-session)
    ("reload"  :handler pi-coding-agent-reload)
    ("export"  :handler pi-coding-agent-export-html  :args optional)
    ("copy"    :handler pi-coding-agent-copy-last-message)
    ("quit"    :handler pi-coding-agent-quit))
  "Built-in slash commands dispatched client-side.
Each entry is (NAME . PLIST) where PLIST has:
  :handler  Function to call (symbol)
  :args     nil (no args), `optional', or `required'

Commands with :args `optional' pass the trailing text (or nil) to the
handler.  Commands with :args `required' prompt interactively when no
argument is given (the handler's `interactive' spec handles this).
Descriptions come from the handler's docstring.")

(defun pi-coding-agent--builtin-command-name (text)
  "Return the built-in slash command name in TEXT, or nil."
  (when (and (stringp text)
             (string-prefix-p "/" text))
    (let* ((without-slash (substring text 1))
           (words (split-string without-slash))
           (name (car words)))
      (and (assoc name pi-coding-agent--builtin-commands)
           name))))

(defun pi-coding-agent--builtin-command-text-p (text)
  "Return non-nil when TEXT names a client-side built-in command."
  (and (pi-coding-agent--builtin-command-name text) t))

(defun pi-coding-agent--set-commands (commands)
  "Set COMMANDS in current buffer and propagate to sibling session buffers.
COMMANDS is a list of plists with :name, :description, :source.
Both chat and input buffers share the same commands list, so this
setter updates all of them to keep them in sync."
  (setq pi-coding-agent--commands commands)
  (let ((chat-buf (pi-coding-agent--get-chat-buffer))
        (input-buf (pi-coding-agent--get-input-buffer)))
    (dolist (buf (list chat-buf input-buf))
      (when (and (buffer-live-p buf)
                 (not (eq buf (current-buffer))))
        (with-current-buffer buf
          (setq pi-coding-agent--commands commands))))))

;;;; Buffer Navigation

(defun pi-coding-agent--get-chat-buffer ()
  "Get the chat buffer for the current session.
Works from either chat or input buffer."
  (if (derived-mode-p 'pi-coding-agent-chat-mode)
      (current-buffer)
    pi-coding-agent--chat-buffer))

(defun pi-coding-agent--get-input-buffer ()
  "Get the input buffer for the current session.
Works from either chat or input buffer."
  (if (derived-mode-p 'pi-coding-agent-input-mode)
      (current-buffer)
    pi-coding-agent--input-buffer))

(defun pi-coding-agent--get-process ()
  "Get the pi process for the current session.
Works from either chat or input buffer."
  (if (derived-mode-p 'pi-coding-agent-chat-mode)
      pi-coding-agent--process
    (and pi-coding-agent--chat-buffer
         (buffer-local-value 'pi-coding-agent--process pi-coding-agent--chat-buffer))))

(defun pi-coding-agent--session-live-process-p (proc)
  "Return non-nil when PROC is a live process object."
  (and (processp proc) (process-live-p proc)))

(defun pi-coding-agent--process-kill-confirmation-required-p (proc)
  "Return non-nil when killing PROC should ask the user first."
  (and (pi-coding-agent--session-live-process-p proc)
       (not pi-coding-agent-quit-without-confirmation)
       (not (process-get proc 'pi-coding-agent-skip-kill-confirmation))))

(defun pi-coding-agent--skip-process-kill-confirmation (proc)
  "Suppress pi's own kill confirmation for PROC during intentional teardown."
  (when (processp proc)
    (process-put proc 'pi-coding-agent-skip-kill-confirmation t)))

(defun pi-coding-agent--session-kill-buffer-query ()
  "Ask before killing a session buffer would terminate a live pi process."
  (let ((proc (pi-coding-agent--get-process)))
    (or (not (pi-coding-agent--process-kill-confirmation-required-p proc))
        (yes-or-no-p "Pi session has a running process; kill it? "))))

(defun pi-coding-agent--session-kill-emacs-query ()
  "Ask before exiting Emacs terminates a live pi session process.
Session processes are started with `:noquery', so Emacs' own exit query
does not see them; this function replaces it with pi's confirmation.
Return nil to abort the exit."
  (or (not (cl-some (lambda (proc)
                      (and (process-get proc 'pi-coding-agent-chat-buffer)
                           (pi-coding-agent--process-kill-confirmation-required-p
                            proc)))
                    (process-list)))
      (yes-or-no-p "Pi session has a running process; exit anyway? ")))

;; Closing the last frame kills Emacs without killing session buffers, so
;; `kill-buffer-query-functions' never runs.  Guard that path explicitly.
(add-hook 'kill-emacs-query-functions
          #'pi-coding-agent--session-kill-emacs-query)

(defun pi-coding-agent--retarget-session-buffers (dir)
  "Retarget the current chat/input session buffers to DIR."
  (let* ((chat-buf (pi-coding-agent--get-chat-buffer))
         (session (and (buffer-live-p chat-buf)
                       (pi-coding-agent--chat-session-name chat-buf)))
         (input-buf (and (buffer-live-p chat-buf)
                         (buffer-local-value 'pi-coding-agent--input-buffer
                                             chat-buf)))
         (existing (pi-coding-agent--find-session dir session)))
    (unless (buffer-live-p chat-buf)
      (user-error "No pi session buffer"))
    (when (and existing (not (eq existing chat-buf)))
      (user-error "Pi session already open for: %s" dir))
    (with-current-buffer chat-buf
      (pi-coding-agent--set-chat-session-identity dir session)
      (rename-buffer pi-coding-agent--canonical-buffer-name))
    (when (buffer-live-p input-buf)
      (with-current-buffer input-buf
        (setq default-directory dir)
        (rename-buffer (pi-coding-agent--buffer-name :input dir session))
        (pi-coding-agent--set-chat-buffer chat-buf)))))

;;;; Display

(defun pi-coding-agent--window-can-split-for-input-p (window)
  "Return non-nil if WINDOW can be split into chat and input windows."
  (>= (window-total-height window)
      (* 2 window-min-height)))

(defun pi-coding-agent--input-height-for-window-height (total)
  "Compute input pane height for a container of TOTAL lines.
When `pi-coding-agent-input-window-height' is an integer, use it directly.
When it is a float, compute the height as that fraction of TOTAL.
In both cases, clamp the result to the range
\[`window-min-height', TOTAL - `window-min-height']."
  (let* ((max-input-height (- total window-min-height))
         (raw (if (floatp pi-coding-agent-input-window-height)
                  (round (* pi-coding-agent-input-window-height total))
                pi-coding-agent-input-window-height)))
    (max window-min-height
         (min raw max-input-height))))

(defun pi-coding-agent--input-height-for-window (window)
  "Return input pane height to use when splitting WINDOW."
  (pi-coding-agent--input-height-for-window-height
   (window-total-height window)))

(defun pi-coding-agent--rebalance-input-window (chat-win input-win)
  "Adjust INPUT-WIN height to match the configured ratio.
CHAT-WIN and INPUT-WIN must be a vertically stacked pair.
Only resizes when `pi-coding-agent-input-window-height' is a float."
  (when (and (floatp pi-coding-agent-input-window-height)
             (window-live-p chat-win)
             (window-live-p input-win))
    (let* ((total (+ (window-total-height chat-win)
                     (window-total-height input-win)))
           (target (pi-coding-agent--input-height-for-window-height total))
           (current (window-total-height input-win))
           (delta (- target current)))
      (unless (zerop delta)
        (window-resize input-win delta nil t)))))

(defun pi-coding-agent--maybe-rebalance-windows (_frame)
  "Rebalance pi chat/input window pairs after a frame size change.
Intended for `window-size-change-functions'."
  (when (floatp pi-coding-agent-input-window-height)
    (dolist (win (window-list nil 'no-mini))
      (when-let* ((input-buf (buffer-local-value
                              'pi-coding-agent--input-buffer
                              (window-buffer win)))
                  (input-win (get-buffer-window input-buf)))
        (unless (eq win input-win)
          (pi-coding-agent--rebalance-input-window win input-win))))))

(defvar pi-coding-agent--settling-following-window nil
  "Non-nil while Pi is changing following-window geometry.")

(defun pi-coding-agent--maybe-settle-frame-following-windows (frame)
  "Settle stale Pi Output windows on visible FRAME.
This runs after input-window rebalancing in `window-size-change-functions'."
  (when (and (not pi-coding-agent--settling-following-window)
             (eq (frame-visible-p frame) t))
    (dolist (window (window-list frame 'no-mini))
      (when (window-live-p window)
        (with-current-buffer (window-buffer window)
          (when (derived-mode-p 'pi-coding-agent-chat-mode)
            (pi-coding-agent--viewport-settle-stale-window window)))))))

(defun pi-coding-agent--windows-by-height (&optional windows)
  "Return live WINDOWS sorted by descending height.
If WINDOWS is nil, use all non-minibuffer windows in the selected frame."
  (sort (cl-remove-if-not #'window-live-p
                          (copy-sequence (or windows (window-list nil 'no-mini))))
        (lambda (a b)
          (> (window-total-height a)
             (window-total-height b)))))

(defun pi-coding-agent--window-with-most-height (&optional windows)
  "Return the tallest window from WINDOWS.
If WINDOWS is nil, use all non-minibuffer windows in the selected frame."
  (car (pi-coding-agent--windows-by-height windows)))

(defun pi-coding-agent--best-display-window (&optional preferred)
  "Return best window for displaying chat+input.
Use PREFERRED when it can be split, else pick the tallest splittable
window in the frame.  Falls back to PREFERRED or selected window."
  (or (and preferred
           (window-live-p preferred)
           (pi-coding-agent--window-can-split-for-input-p preferred)
           preferred)
      (cl-find-if #'pi-coding-agent--window-can-split-for-input-p
                  (pi-coding-agent--windows-by-height))
      preferred
      (selected-window)))

(defun pi-coding-agent--preferred-display-window (chat-wins input-wins selected)
  "Return preferred base window for displaying chat+input.
CHAT-WINS and INPUT-WINS are existing session windows.  SELECTED is the
currently selected window."
  (cond
   ;; Input-only visible: prefer selected non-input window so we can
   ;; replace it cleanly and avoid duplicate input windows.
   ((and input-wins (not chat-wins)
         (not (memq selected input-wins))
         (pi-coding-agent--window-can-split-for-input-p selected))
    selected)
   (chat-wins (pi-coding-agent--window-with-most-height chat-wins))
   (input-wins (pi-coding-agent--window-with-most-height input-wins))
   (t selected)))

(defun pi-coding-agent--delete-extra-input-windows (input-wins target)
  "Delete windows in INPUT-WINS except TARGET."
  (dolist (win input-wins)
    (unless (eq win target)
      (ignore-errors (delete-window win)))))

(defun pi-coding-agent--paired-input-window (chat-win input-buf)
  "Return input window below CHAT-WIN showing INPUT-BUF, or nil."
  (when (window-live-p chat-win)
    (let ((below (window-in-direction 'below chat-win)))
      (and below
           (eq (window-buffer below) input-buf)
           below))))

(defun pi-coding-agent--best-input-window (chat-buf input-buf)
  "Return best visible window for INPUT-BUF in current frame.
Prefer the input window below the selected CHAT-BUF window, then the
selected input window, then the tallest input window."
  (let* ((input-wins (get-buffer-window-list input-buf nil))
         (selected (selected-window))
         (selected-chat-win (and (eq (window-buffer selected) chat-buf)
                                 selected)))
    (or (pi-coding-agent--paired-input-window selected-chat-win input-buf)
        (and (memq selected input-wins)
             selected)
        (pi-coding-agent--window-with-most-height input-wins))))

(defun pi-coding-agent--focus-input-window (chat-buf input-buf)
  "Select a visible INPUT-BUF window for the CHAT-BUF session."
  (when-let* ((win (pi-coding-agent--best-input-window chat-buf input-buf)))
    (select-window win)))

(defun pi-coding-agent--display-buffers (chat-buf input-buf)
  "Ensure CHAT-BUF and INPUT-BUF are visible.
Uses a split window with chat above and input below.  Falls back to a
larger window when the selected one cannot be split."
  (let* ((chat-wins (get-buffer-window-list chat-buf nil))
         (input-wins (get-buffer-window-list input-buf nil))
         (selected (selected-window))
         (preferred (pi-coding-agent--preferred-display-window
                     chat-wins input-wins selected))
         (target (pi-coding-agent--best-display-window preferred))
         (input-win nil))
    ;; Remove stale input windows when restoring from an input-only view.
    (when (and input-wins (not chat-wins))
      (pi-coding-agent--delete-extra-input-windows input-wins target))
    (with-selected-window target
      (unless (pi-coding-agent--window-can-split-for-input-p target)
        (delete-other-windows target))
      (unless (pi-coding-agent--window-can-split-for-input-p target)
        (user-error "Window too small for chat + input layout"))
      (switch-to-buffer chat-buf)
      (with-current-buffer chat-buf
        (goto-char (point-max)))
      (let ((input-height (pi-coding-agent--input-height-for-window target)))
        (setq input-win (split-window nil (- input-height) 'below))
        (set-window-buffer input-win input-buf)
        ;; Soft-dedicate the input window so `display-buffer' never
        ;; targets it (magit, help, compilation, etc.).  The 'side
        ;; value still allows `switch-to-buffer' and `C-x o'.
        (set-window-dedicated-p input-win 'side)))
    (when (window-live-p input-win)
      (select-window input-win))))

;;; Scroll Behavior
;;
;; During streaming, windows "following" output (window-point at buffer end)
;; scroll to show new content. Windows where the user scrolled up stay put.
;;
;; Key mechanism: `window-point-insertion-type' is set to t in pi-coding-agent-chat-mode,
;; making window-point move with inserted text. We track which windows are
;; following before each insert, then restore point for non-following windows
;; afterward. Emacs naturally scrolls to keep point visible.

(cl-defstruct (pi-coding-agent--viewport-state
               (:constructor pi-coding-agent--make-viewport-state))
  "Authoritative viewport state for one WINDOW displaying one CHAT."
  window chat mode content-generation seen-generation new-output
  point-marker start-marker point-row saved-point saved-start
  dirty-reason replacements
  settling geometry-signature tail-settle-signature)

(defconst pi-coding-agent--viewport-state-parameter
  'pi-coding-agent-viewport-state
  "The sole window parameter used for Pi viewport state.")

(defvar-local pi-coding-agent--viewport-content-generation 0
  "Latest projected content generation in this chat buffer.")

(defvar pi-coding-agent--viewport-state-registry nil
  "Viewport states whose marker lifetimes need explicit management.")

(defun pi-coding-agent--window-following-p (window)
  "Return non-nil if WINDOW is following output (point at end of buffer)."
  (>= (window-point window) (1- (point-max))))

(defun pi-coding-agent--viewport-release-marker (marker)
  "Detach MARKER when it is live."
  (when (markerp marker)
    (set-marker marker nil)))

(defun pi-coding-agent--viewport-clear-reading-markers (state)
  "Detach and clear reading anchors owned by STATE."
  (pi-coding-agent--viewport-release-marker
   (pi-coding-agent--viewport-state-point-marker state))
  (pi-coding-agent--viewport-release-marker
   (pi-coding-agent--viewport-state-start-marker state))
  (setf (pi-coding-agent--viewport-state-point-marker state) nil
        (pi-coding-agent--viewport-state-start-marker state) nil
        (pi-coding-agent--viewport-state-point-row state) nil
        (pi-coding-agent--viewport-state-saved-point state) nil
        (pi-coding-agent--viewport-state-saved-start state) nil
        (pi-coding-agent--viewport-state-replacements state) nil))

(defun pi-coding-agent--viewport-release-state (state)
  "Release markers and registry ownership for STATE."
  (when (pi-coding-agent--viewport-state-p state)
    (pi-coding-agent--viewport-clear-reading-markers state)
    (setq pi-coding-agent--viewport-state-registry
          (delq state pi-coding-agent--viewport-state-registry))))

(defun pi-coding-agent--viewport-capture-reading-position (state)
  "Capture the logical reading position and screen row into STATE."
  (let ((window (pi-coding-agent--viewport-state-window state)))
    (when (and (window-live-p window)
               (eq (window-buffer window)
                   (pi-coding-agent--viewport-state-chat state)))
      (let ((point (window-point window))
            (start (window-start window)))
        (setf (pi-coding-agent--viewport-state-point-marker state)
              (set-marker
               (or (pi-coding-agent--viewport-state-point-marker state)
                   (make-marker))
               point (current-buffer))
              (pi-coding-agent--viewport-state-start-marker state)
              (set-marker
               (or (pi-coding-agent--viewport-state-start-marker state)
                   (make-marker))
               start (current-buffer))
              (pi-coding-agent--viewport-state-replacements state) nil
              (pi-coding-agent--viewport-state-saved-point state) point
              (pi-coding-agent--viewport-state-saved-start state) start
              (pi-coding-agent--viewport-state-point-row state)
              (and (pi-coding-agent--viewport-visible-window-p window)
                   (count-screen-lines start point nil window)))))))

(defun pi-coding-agent--viewport-initialize-state (window)
  "Create authoritative viewport state for WINDOW in the current chat."
  (let* ((following (pi-coding-agent--window-following-p window))
         (state
          (pi-coding-agent--make-viewport-state
           :window window
           :chat (current-buffer)
           :mode (if following 'following 'reading)
           :content-generation pi-coding-agent--viewport-content-generation
           :seen-generation
           (and following pi-coding-agent--viewport-content-generation)
           :new-output nil
           :geometry-signature
           (pi-coding-agent--viewport-geometry-signature window))))
    (unless following
      (pi-coding-agent--viewport-capture-reading-position state))
    (set-window-parameter window pi-coding-agent--viewport-state-parameter state)
    (push state pi-coding-agent--viewport-state-registry)
    state))

(defun pi-coding-agent--viewport-window-state (window &optional no-create)
  "Return WINDOW's viewport state for the current chat.
When NO-CREATE is non-nil, return nil instead of initializing missing state."
  (when (and (window-live-p window)
             (eq (window-buffer window) (current-buffer)))
    (let ((state
           (window-parameter window pi-coding-agent--viewport-state-parameter)))
      (when (pi-coding-agent--viewport-state-p state)
        (cond
         ;; `split-window' copies window parameters.  A copied state remains
         ;; owned by the original window and must not be released here.
         ((not (eq (pi-coding-agent--viewport-state-window state) window))
          (set-window-parameter
           window pi-coding-agent--viewport-state-parameter nil)
          (setq state nil))
         ((not (eq (pi-coding-agent--viewport-state-chat state)
                   (current-buffer)))
          (pi-coding-agent--viewport-release-state state)
          (set-window-parameter
           window pi-coding-agent--viewport-state-parameter nil)
          (setq state nil))))
      (or state
          (unless no-create
            (pi-coding-agent--viewport-initialize-state window))))))

(defun pi-coding-agent--viewport-window-state-read-only (window)
  "Return WINDOW's current-chat viewport state without mutation."
  (when (and (window-live-p window)
             (eq (window-buffer window) (current-buffer)))
    (let ((state
           (window-parameter window pi-coding-agent--viewport-state-parameter)))
      (and (pi-coding-agent--viewport-state-p state)
           (eq (pi-coding-agent--viewport-state-window state) window)
           (eq (pi-coding-agent--viewport-state-chat state) (current-buffer))
           state))))

(defun pi-coding-agent-viewport-state (&optional window)
  "Return a read-only snapshot of Pi viewport state for WINDOW.
The returned plist is detached from the internal mutable state.  WINDOW
defaults to the selected window.  Return nil for non-Pi or unbound windows."
  (let ((window (or window (selected-window))))
    (when (and (window-live-p window)
               (buffer-live-p (window-buffer window)))
      (with-current-buffer (window-buffer window)
        (when (derived-mode-p 'pi-coding-agent-chat-mode)
          (when-let* ((state
                       (pi-coding-agent--viewport-window-state-read-only
                        window)))
            (list
             :chat (pi-coding-agent--viewport-state-chat state)
             :mode (pi-coding-agent--viewport-state-mode state)
             :following
             (eq (pi-coding-agent--viewport-state-mode state) 'following)
             :content-generation
             (pi-coding-agent--viewport-state-content-generation state)
             :seen-generation
             (pi-coding-agent--viewport-state-seen-generation state)
             :new-output
             (pi-coding-agent--viewport-state-new-output state)
             :point
             (and (markerp
                   (pi-coding-agent--viewport-state-point-marker state))
                  (marker-position
                   (pi-coding-agent--viewport-state-point-marker state)))
             :start
             (and (markerp
                   (pi-coding-agent--viewport-state-start-marker state))
                  (marker-position
                   (pi-coding-agent--viewport-state-start-marker state)))
             :point-row
             (pi-coding-agent--viewport-state-point-row state)
             :dirty-reason
             (pi-coding-agent--viewport-state-dirty-reason state)
             :settling
             (pi-coding-agent--viewport-state-settling state))))))))

(defun pi-coding-agent--viewport-enter-following (state)
  "Move STATE to following mode and clear its reading anchors."
  (let ((changed
         (or (not (eq (pi-coding-agent--viewport-state-mode state)
                      'following))
             (pi-coding-agent--viewport-state-new-output state))))
    (setf (pi-coding-agent--viewport-state-mode state) 'following
          (pi-coding-agent--viewport-state-seen-generation state)
          (pi-coding-agent--viewport-state-content-generation state)
          (pi-coding-agent--viewport-state-new-output state) nil
          (pi-coding-agent--viewport-state-dirty-reason state) nil)
    (pi-coding-agent--viewport-clear-reading-markers state)
    (when changed
      (force-mode-line-update t))))

(defun pi-coding-agent--viewport-enter-reading (state &optional capture)
  "Move STATE to reading mode.
When CAPTURE is non-nil, refresh its logical reading anchors."
  (let ((changed
         (not (eq (pi-coding-agent--viewport-state-mode state) 'reading))))
    (setf (pi-coding-agent--viewport-state-mode state) 'reading)
    (when (or capture changed
              (not (markerp
                    (pi-coding-agent--viewport-state-point-marker state))))
      (pi-coding-agent--viewport-capture-reading-position state))
    (when changed
      (force-mode-line-update t))))

(defun pi-coding-agent--viewport-reconcile-window
    (window &optional defer-reading-capture)
  "Synchronize WINDOW's state with its current point-at-end mode.
DEFER-READING-CAPTURE skips refreshing unchanged reading anchors when the
caller will capture them immediately afterward."
  (when (and (window-live-p window)
             (eq (window-buffer window) (current-buffer))
             (not pi-coding-agent--settling-following-window))
    (when-let* ((state (pi-coding-agent--viewport-window-state window)))
      (unless (pi-coding-agent--viewport-state-settling state)
        (if (pi-coding-agent--window-following-p window)
            (pi-coding-agent--viewport-enter-following state)
          (pi-coding-agent--viewport-enter-reading
           state (not defer-reading-capture)))))))

(defun pi-coding-agent--viewport-post-command ()
  "Synchronize the selected Pi viewport after an interactive command."
  (when (eq (window-buffer (selected-window)) (current-buffer))
    (pi-coding-agent--viewport-reconcile-window (selected-window))))

(defun pi-coding-agent--viewport-window-scrolled (window _display-start)
  "Synchronize viewport state after WINDOW scrolls.
This hook only writes state; it never changes window geometry."
  (when (and (window-live-p window)
             (eq (window-buffer window) (current-buffer)))
    (pi-coding-agent--viewport-reconcile-window window)))

(defun pi-coding-agent--viewport-window-rebound (frame)
  "Release stale viewport state for windows rebound on FRAME."
  (dolist (window (window-list frame 'no-minibuffer))
    (when-let* ((state
                (window-parameter
                 window pi-coding-agent--viewport-state-parameter)))
      (unless (and (pi-coding-agent--viewport-state-p state)
                   (eq (pi-coding-agent--viewport-state-window state) window)
                   (eq (window-buffer window)
                       (pi-coding-agent--viewport-state-chat state)))
        (when (and (pi-coding-agent--viewport-state-p state)
                   (eq (pi-coding-agent--viewport-state-window state) window))
          (pi-coding-agent--viewport-release-state state))
        (set-window-parameter
         window pi-coding-agent--viewport-state-parameter nil)))))

(defun pi-coding-agent--viewport-prune-dead-windows (&rest _)
  "Release registered viewport states whose windows were deleted."
  (dolist (state (copy-sequence pi-coding-agent--viewport-state-registry))
    (unless (window-live-p (pi-coding-agent--viewport-state-window state))
      (pi-coding-agent--viewport-release-state state))))

(defun pi-coding-agent--viewport-window-state-changed (&rest _)
  "Settle dirty visible Pi windows before their next redisplay."
  (unless pi-coding-agent--settling-following-window
    (dolist (frame (frame-list))
      (when (eq (frame-visible-p frame) t)
        (pi-coding-agent--maybe-settle-frame-following-windows frame)))))

(defun pi-coding-agent--viewport-reset-states (&optional buffer)
  "Release viewport states bound to BUFFER, defaulting to the current buffer."
  (let ((buffer (or buffer (current-buffer))))
    (dolist (state (copy-sequence pi-coding-agent--viewport-state-registry))
      (when (eq (pi-coding-agent--viewport-state-chat state) buffer)
        (let ((window (pi-coding-agent--viewport-state-window state)))
          (when (window-live-p window)
            (set-window-parameter
             window pi-coding-agent--viewport-state-parameter nil)))
        (pi-coding-agent--viewport-release-state state)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq pi-coding-agent--viewport-content-generation 0)))))

(add-hook 'window-buffer-change-functions
          #'pi-coding-agent--viewport-window-rebound)
(add-hook 'window-state-change-functions
          #'pi-coding-agent--viewport-prune-dead-windows)
(add-hook 'window-state-change-functions
          #'pi-coding-agent--viewport-window-state-changed)

(defvar-local pi-coding-agent--viewport-transaction-depth 0
  "Current nested viewport transaction depth.")

(defvar-local pi-coding-agent--viewport-transaction-captures nil
  "Outermost viewport transaction captures for the current chat.")

(defvar-local pi-coding-agent--viewport-transaction-dirty-windows nil
  "Windows changed by the current viewport transaction.")

(defvar-local pi-coding-agent--viewport-transaction-replacements nil
  "Region replacements registered by the current viewport transaction.")

(defvar-local pi-coding-agent--viewport-transaction-capture-count 0
  "Number of outermost viewport transaction captures.")

(defvar-local pi-coding-agent--viewport-transaction-settle-count 0
  "Number of outermost viewport transaction settlements.")

(defun pi-coding-agent--viewport-visible-window-p (window)
  "Return non-nil when WINDOW belongs to a visible frame."
  (and (window-live-p window)
       (eq (frame-visible-p (window-frame window)) t)))

(defun pi-coding-agent--viewport-geometry-signature (window)
  "Return the viewport geometry signature for WINDOW."
  (list (window-buffer window)
        (window-body-height window)
        (window-body-width window)
        (frame-visible-p (window-frame window))))

(defun pi-coding-agent--viewport-capture-transaction ()
  "Capture visible windows before the outermost transaction mutates text."
  (setq pi-coding-agent--viewport-transaction-captures nil
        pi-coding-agent--viewport-transaction-dirty-windows nil
        pi-coding-agent--viewport-transaction-replacements nil)
  (cl-incf pi-coding-agent--viewport-transaction-capture-count)
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (pi-coding-agent--viewport-reconcile-window window t)
    (let ((state (pi-coding-agent--viewport-window-state window)))
      (if (pi-coding-agent--viewport-visible-window-p window)
          (progn
            (setf (pi-coding-agent--viewport-state-geometry-signature state)
                  (pi-coding-agent--viewport-geometry-signature window))
            (when (eq (pi-coding-agent--viewport-state-mode state) 'reading)
              (pi-coding-agent--viewport-capture-reading-position state))
            (push
             (list
              :window window
              :state state
              :point (window-point window)
              :start (window-start window)
              :row
              (and (eq (pi-coding-agent--viewport-state-mode state) 'reading)
                   (pi-coding-agent--viewport-state-point-row state)))
             pi-coding-agent--viewport-transaction-captures))
        (setf (pi-coding-agent--viewport-state-dirty-reason state) 'hidden
              (pi-coding-agent--viewport-state-saved-point state)
              (window-point window)
              (pi-coding-agent--viewport-state-saved-start state)
              (window-start window))))))

(defun pi-coding-agent--viewport-note-mutation (&optional reason)
  "Mark displayed chat windows dirty for mutation REASON."
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (let ((state (pi-coding-agent--viewport-window-state window)))
      (unless (eq (pi-coding-agent--viewport-state-dirty-reason state) 'hidden)
        (setf (pi-coding-agent--viewport-state-dirty-reason state)
              (or reason 'content)))
      (cl-pushnew
       window pi-coding-agent--viewport-transaction-dirty-windows :test #'eq))))

(defun pi-coding-agent--viewport-register-replacement
    (start end delta &optional fallback)
  "Register replacement START END DELTA and optional FALLBACK.
Coordinates describe the text before the replacement.  FALLBACK is the best
new position when a saved reading anchor was deleted."
  (let ((replacement (list start end delta fallback)))
    (push replacement pi-coding-agent--viewport-transaction-replacements))
  (pi-coding-agent--viewport-note-mutation 'replacement))

(defun pi-coding-agent--viewport-position-replaced-p (position)
  "Return non-nil when old POSITION was deleted by this transaction."
  (seq-some
   (lambda (replacement)
     (and (<= (nth 0 replacement) position)
          (< position (nth 1 replacement))))
   pi-coding-agent--viewport-transaction-replacements))

(defun pi-coding-agent--viewport-map-replaced-position (position)
  "Map old POSITION through transaction replacements.
Return nil when POSITION was deleted and no replacement fallback is available."
  (let ((delta 0))
    (catch 'mapped
      (dolist
          (replacement
           (nreverse
            (copy-sequence
             pi-coding-agent--viewport-transaction-replacements)))
        (pcase-let ((`(,start ,end ,change ,fallback) replacement))
          (cond
           ((and (<= start position) (< position end))
            (throw 'mapped
                   (if fallback
                       (min (+ fallback delta) (point-max))
                     (min position (point-max)))))
           ((>= position end)
            (setq delta (+ delta change))))))
      (+ position delta))))

(defun pi-coding-agent--viewport-advance-hidden-state (state)
  "Advance hidden reading anchors in STATE through this transaction."
  (when (and pi-coding-agent--viewport-transaction-replacements
             (eq (pi-coding-agent--viewport-state-mode state) 'reading))
    (let ((point
           (pi-coding-agent--viewport-map-replaced-position
            (or (pi-coding-agent--viewport-state-saved-point state)
                (point-min))))
          (start
           (pi-coding-agent--viewport-map-replaced-position
            (or (pi-coding-agent--viewport-state-saved-start state)
                (point-min)))))
      (setf (pi-coding-agent--viewport-state-saved-point state) point
            (pi-coding-agent--viewport-state-saved-start state) start
            ;; Force full start/row restoration when the frame becomes visible.
            (pi-coding-agent--viewport-state-replacements state)
            '((0 0 0 nil)))
      (when (markerp (pi-coding-agent--viewport-state-point-marker state))
        (set-marker
         (pi-coding-agent--viewport-state-point-marker state) point))
      (when (markerp (pi-coding-agent--viewport-state-start-marker state))
        (set-marker
         (pi-coding-agent--viewport-state-start-marker state) start)))))

(defun pi-coding-agent--viewport-window-start-fills-p
    (start point-max body-height window)
  "Return non-nil when START fills BODY-HEIGHT rows through POINT-MAX in WINDOW."
  (>= (count-screen-lines start point-max nil window)
      (1- body-height)))

(defun pi-coding-agent--viewport-clamp-reading-row
    (saved-row above-lines tail-lines body-height)
  "Clamp SAVED-ROW using ABOVE-LINES, TAIL-LINES, and BODY-HEIGHT."
  (let* ((max-row (min (max 0 (1- body-height)) above-lines))
         (total-lines (+ above-lines tail-lines)))
    (if (< total-lines body-height)
        (min saved-row max-row)
      (let ((min-row (max 0 (- body-height tail-lines))))
        (max min-row (min saved-row max-row))))))

(defun pi-coding-agent--viewport-restore-reading-window (capture)
  "Restore the reading window described by transaction CAPTURE."
  (let* ((window (plist-get capture :window))
         (state (plist-get capture :state)))
    (when (and (window-live-p window)
               (eq (window-buffer window) (current-buffer))
               (eq (pi-coding-agent--viewport-state-chat state)
                   (current-buffer)))
      (let* ((point-marker
              (pi-coding-agent--viewport-state-point-marker state))
             (start-marker
              (pi-coding-agent--viewport-state-start-marker state))
             (point
              (or (and (pi-coding-agent--viewport-position-replaced-p
                        (plist-get capture :point))
                       (pi-coding-agent--viewport-map-replaced-position
                        (plist-get capture :point)))
                  (and (markerp point-marker)
                       (marker-position point-marker))
                  (point-min)))
             (start
              (or (and (pi-coding-agent--viewport-position-replaced-p
                        (plist-get capture :start))
                       (pi-coding-agent--viewport-map-replaced-position
                        (plist-get capture :start)))
                  (and (markerp start-marker)
                       (marker-position start-marker))
                  point))
             (maximum (point-max)))
        (setq point (max (point-min) (min point maximum))
              start (max (point-min) (min start maximum)))
        (if (null pi-coding-agent--viewport-transaction-replacements)
            (set-window-point window point)
          (with-selected-window window
            (let ((body-height (max 1 (window-body-height window))))
              (goto-char point)
              (if (pi-coding-agent--viewport-window-start-fills-p
                   start maximum body-height window)
                  (progn
                    (set-window-start window start t)
                    (set-window-point window (max point start)))
                (let* ((above-lines
                        (count-screen-lines (point-min) point nil window))
                       (tail-lines
                        (max 1
                             (count-screen-lines point maximum nil window)))
                       (row
                        (pi-coding-agent--viewport-clamp-reading-row
                         (or (plist-get capture :row) 0)
                         above-lines tail-lines body-height)))
                  (recenter row))))))
        (pi-coding-agent--viewport-capture-reading-position state)))))

(defun pi-coding-agent--viewport-settle-stale-window (window)
  "Synchronously settle dirty or geometrically stale Pi WINDOW."
  (when (and (pi-coding-agent--viewport-visible-window-p window)
             (eq (window-buffer window) (current-buffer)))
    (let* ((state (pi-coding-agent--viewport-window-state window))
           (geometry (pi-coding-agent--viewport-geometry-signature window))
           (dirty (pi-coding-agent--viewport-state-dirty-reason state))
           (geometry-stale
            (not (equal
                  geometry
                  (pi-coding-agent--viewport-state-geometry-signature state)))))
      (when (and (not (pi-coding-agent--viewport-state-settling state))
                 (or dirty geometry-stale
                     (and (eq (pi-coding-agent--viewport-state-mode state)
                              'following)
                          (pi-coding-agent--following-window-settle-stale-p
                           window))))
        (let ((pi-coding-agent--viewport-transaction-replacements
               (or (pi-coding-agent--viewport-state-replacements state)
                   (and geometry-stale '((0 0 0 nil)))))
              (capture
               (list
                :window window
                :state state
                :point
                (or (pi-coding-agent--viewport-state-saved-point state)
                    (window-point window))
                :start
                (or (pi-coding-agent--viewport-state-saved-start state)
                    (window-start window))
                :row
                (pi-coding-agent--viewport-state-point-row state))))
          (setf (pi-coding-agent--viewport-state-settling state) t)
          (unwind-protect
              (if (eq (pi-coding-agent--viewport-state-mode state) 'following)
                  (pi-coding-agent--settle-following-window window)
                (pi-coding-agent--viewport-restore-reading-window capture))
            (setf (pi-coding-agent--viewport-state-settling state) nil
                  (pi-coding-agent--viewport-state-dirty-reason state) nil
                  (pi-coding-agent--viewport-state-replacements state) nil
                  (pi-coding-agent--viewport-state-geometry-signature state)
                  geometry)))))))

(defun pi-coding-agent--viewport-settle-capture (capture)
  "Settle one transaction CAPTURE according to its authoritative state."
  (let* ((window (plist-get capture :window))
         (state (plist-get capture :state)))
    (when (and (window-live-p window)
               (memq window
                     pi-coding-agent--viewport-transaction-dirty-windows)
               (eq (window-buffer window) (current-buffer)))
      (if (not (pi-coding-agent--viewport-visible-window-p window))
          (setf (pi-coding-agent--viewport-state-dirty-reason state) 'hidden)
        (setf (pi-coding-agent--viewport-state-settling state) t)
        (unwind-protect
            (if (eq (pi-coding-agent--viewport-state-mode state) 'following)
                (pi-coding-agent--settle-following-window window)
              (pi-coding-agent--viewport-restore-reading-window capture))
          (setf (pi-coding-agent--viewport-state-settling state) nil
                (pi-coding-agent--viewport-state-dirty-reason state) nil
                (pi-coding-agent--viewport-state-replacements state) nil
                (pi-coding-agent--viewport-state-geometry-signature state)
                (pi-coding-agent--viewport-geometry-signature window)))))))

(defun pi-coding-agent--viewport-settle-transaction ()
  "Settle all dirty windows captured by the outermost transaction."
  (when pi-coding-agent--viewport-transaction-dirty-windows
    (cl-incf pi-coding-agent--viewport-transaction-settle-count)
    (save-selected-window
      (dolist (capture
               (nreverse pi-coding-agent--viewport-transaction-captures))
        (pi-coding-agent--viewport-settle-capture capture)))
    (dolist (state pi-coding-agent--viewport-state-registry)
      (when (and (eq (pi-coding-agent--viewport-state-chat state)
                     (current-buffer))
                 (eq (pi-coding-agent--viewport-state-dirty-reason state)
                     'hidden))
        (pi-coding-agent--viewport-advance-hidden-state state)))))

(defun pi-coding-agent--call-with-viewport-transaction (function)
  "Call FUNCTION inside a nestable synchronous viewport transaction."
  (if (> pi-coding-agent--viewport-transaction-depth 0)
      (unwind-protect
          (progn
            (cl-incf pi-coding-agent--viewport-transaction-depth)
            (funcall function))
        (cl-decf pi-coding-agent--viewport-transaction-depth))
    (let ((inhibit-redisplay t))
      (setq pi-coding-agent--viewport-transaction-depth 1)
      (unwind-protect
          (progn
            (pi-coding-agent--viewport-capture-transaction)
            (funcall function))
        (unwind-protect
            (pi-coding-agent--viewport-settle-transaction)
          (setq pi-coding-agent--viewport-transaction-depth 0
                pi-coding-agent--viewport-transaction-captures nil
                pi-coding-agent--viewport-transaction-dirty-windows nil
                pi-coding-agent--viewport-transaction-replacements nil))))))

(defmacro pi-coding-agent--with-viewport-transaction (&rest body)
  "Evaluate BODY in one nestable synchronous viewport transaction."
  (declare (indent 0) (debug t))
  `(pi-coding-agent--call-with-viewport-transaction
    (lambda () ,@body)))

(defvar-local pi-coding-agent--tail-settle-count 0
  "Number of effective tail-settle operations in this chat buffer.")

(defun pi-coding-agent--following-window-settle-signature (window)
  "Return the current tail-settle geometry signature for WINDOW."
  (with-current-buffer (window-buffer window)
    (list (current-buffer)
          (window-body-height window)
          (window-body-width window)
          pi-coding-agent-follow-tail-padding-lines
          (frame-visible-p (window-frame window)))))

(defun pi-coding-agent--following-window-settle-stale-p (window)
  "Return non-nil when following WINDOW needs tail geometry settlement."
  (with-current-buffer (window-buffer window)
    (let ((state (pi-coding-agent--viewport-window-state window)))
      (not (equal
            (pi-coding-agent--viewport-state-tail-settle-signature state)
            (pi-coding-agent--following-window-settle-signature window))))))

(defun pi-coding-agent--record-following-window-settle (window)
  "Record WINDOW's current settled tail geometry."
  (with-current-buffer (window-buffer window)
    (setf
     (pi-coding-agent--viewport-state-tail-settle-signature
      (pi-coding-agent--viewport-window-state window))
     (pi-coding-agent--following-window-settle-signature window))))

(defun pi-coding-agent--settle-following-window (window)
  "Settle following WINDOW at its buffer's configured output tail.
Nil or zero padding keeps the native `set-window-point' behavior.  Positive
padding uses the last non-whitespace display position and native `recenter' to
leave complete visual lines below real content.  Hidden frames defer visual
measurement until their next visible window notification."
  (when (and (window-live-p window)
             (not pi-coding-agent--settling-following-window))
    (let ((pi-coding-agent--settling-following-window t)
          (buffer (window-buffer window)))
      (with-current-buffer buffer
        (cl-incf pi-coding-agent--tail-settle-count))
      (let* ((point-max (with-current-buffer buffer (point-max)))
             (padding
              (buffer-local-value
               'pi-coding-agent-follow-tail-padding-lines buffer))
             (body-height (max 0 (window-body-height window)))
             (effective-padding
              (if (and (integerp padding) (> padding 0))
                  (min padding (max 0 (1- body-height)))
                0)))
        (cond
         ((or (zerop effective-padding)
              (not (eq (frame-visible-p (window-frame window)) t)))
          (set-window-point window point-max))
         (t
          (save-current-buffer
            ;; Callers may bind the Output buffer while Input stays selected.
            ;; Align these before `with-selected-window' saves Input's point.
            (set-buffer (window-buffer (selected-window)))
            (with-selected-window window
              (let* ((tail
                      (save-excursion
                        (goto-char point-max)
                        (skip-chars-backward " \t\n\r")
                        (point)))
                     (required-backward-lines
                      (max 0
                           (1- (- body-height effective-padding))))
                     (available-backward-lines
                      (save-excursion
                        (goto-char tail)
                        (vertical-motion
                         (- required-backward-lines) window))))
                (if (or (= tail (point-min))
                        (> available-backward-lines
                           (- required-backward-lines)))
                    (progn
                      (set-window-point window point-max)
                      (set-window-start window (point-min) t))
                  (goto-char tail)
                  (recenter (- (1+ effective-padding)))
                  (set-window-point window point-max)
                  (set-window-vscroll window 0)))))))
        (pi-coding-agent--record-following-window-settle window)))))

(defun pi-coding-agent--maybe-settle-current-window ()
  "Settle the selected Pi window when its viewport state is stale."
  (let ((window (selected-window)))
    (when (and (not pi-coding-agent--settling-following-window)
               (window-live-p window)
               (eq (window-buffer window) (current-buffer))
               (eq (frame-visible-p (window-frame window)) t))
      (pi-coding-agent--viewport-settle-stale-window window))))

(defun pi-coding-agent--clear-obsolete-scroll-window-parameters ()
  "Remove pre-unification viewport parameters from live windows."
  (dolist (frame (frame-list))
    (dolist (window (window-list frame 'no-mini))
      (dolist (parameter
               '(pi-coding-agent-streaming-scroll-generation
                 pi-coding-agent-tail-settle-signature
                 pi-reading-chat
                 pi-reading-follow
                 pi-reading-new
                 pi-reading-seen))
        (set-window-parameter window parameter nil)))))

(pi-coding-agent--clear-obsolete-scroll-window-parameters)

(defmacro pi-coding-agent--with-scroll-preservation (&rest body)
  "Evaluate BODY in a viewport transaction preserving reading/following windows."
  (declare (indent 0) (debug t))
  `(pi-coding-agent--with-viewport-transaction
     (pi-coding-agent--viewport-note-mutation 'content)
     ,@body))

(defun pi-coding-agent--append-to-chat (text)
  "Append TEXT to the chat buffer.
Windows following the output (point at end) will scroll to show new text.
Windows where user scrolled up (point earlier) stay in place."
  (let ((inhibit-read-only t))
    (pi-coding-agent--with-scroll-preservation
      (save-excursion
        (goto-char (point-max))
        (insert text)))))

(defun pi-coding-agent--make-separator (label &optional timestamp)
  "Create a setext-style H1 heading separator with LABEL.
If TIMESTAMP (Emacs time value) is provided, append it after \" · \".
Returns a markdown setext heading: label line followed by === underline.
Fontification is handled by `md-ts-mode'.

Using setext headings enables outline/imenu navigation and keeps our
turn markers as H1 while LLM ATX headings are leveled down to H2+."
  (let* ((timestamp-str (when timestamp
                          (pi-coding-agent--format-message-timestamp timestamp)))
         (header-line (if timestamp-str
                          (concat label " · " timestamp-str)
                        label))
         ;; Underline must be at least 3 chars, and at least as long as header
         (underline-len (max 3 (length header-line)))
         (underline (make-string underline-len ?=)))
    (concat header-line "\n" underline "\n")))

;;;; Quiet Transcript Structure

(defconst pi-coding-agent--turn-marker "❯"
  "Visible marker that opens a user turn in the chat transcript.")

(defconst pi-coding-agent--single-line-preview-columns 72
  "Display-column budget for one-line transcript previews.
Ellipsis characters count toward this budget.")

(defconst pi-coding-agent--hidden-turn-structure-property
  'pi-coding-agent-hidden-turn-structure
  "Text property recording turn structure that must stay invisible.
`md-ts-mode' registers `invisible' in `font-lock-extra-managed-props',
so tree-sitter fontification clears the visibility property.  This
property is not font-lock managed and lets
`pi-coding-agent--restore-hidden-turn-structure' put `invisible' back
after every fontification pass.")

(defconst pi-coding-agent--tool-activity-region-property
  'pi-coding-agent-tool-activity-region
  "Text property marking tool activity regions.
Values are `header' for the always-hidden tool header and `body' for the
one-line activity text that a turn-level reveal can show.  Like
`pi-coding-agent--hidden-turn-structure-property' this survives
tree-sitter fontification because it is not font-lock managed.")

(defconst pi-coding-agent--tool-activity-shown-property
  'pi-coding-agent-tool-activity-shown
  "Text property present on tool activity text a reveal has made visible.")

(defun pi-coding-agent--hide-region (start end property value)
  "Mark START..END as hidden structure recorded in PROPERTY with VALUE.
The text stays in the buffer; `invisible' hides the characters and every
newline inside the range gets an empty `display' property because
`invisible' does not remove line breaks."
  (when (< start end)
    (let ((inhibit-read-only t))
      (add-text-properties start end
                           (list property value
                                 'invisible t))
      (save-excursion
        (goto-char start)
        (while (search-forward "\n" end t)
          (put-text-property (1- (point)) (point) 'display ""))))))

(defun pi-coding-agent--show-region (start end property)
  "Remove hidden structure PROPERTY from START..END and reveal the text."
  (when (< start end)
    (let ((inhibit-read-only t)
          (pos start))
      (while (< pos end)
        (let ((next (next-single-char-property-change pos property nil end)))
          (remove-text-properties
           pos next
           (list property nil 'invisible nil 'display nil))
          (setq pos next))))))

(defun pi-coding-agent--hide-turn-structure (start end)
  "Hide turn structure text between START and END.
START..END keeps its buffer text so turn navigation, fork-at-point,
hot-tail boundaries and outline scanning still find the original
headings."
  (pi-coding-agent--hide-region start end
                                pi-coding-agent--hidden-turn-structure-property
                                t))

(defun pi-coding-agent--hide-tool-activity (start end kind)
  "Hide tool activity text between START and END as activity KIND.
KIND is `header' for the always-hidden header or `body' for the one-line
reduced activity text."
  (when (< start end)
    (let ((inhibit-read-only t))
      (remove-text-properties start end
                              (list pi-coding-agent--tool-activity-shown-property nil))
      (pi-coding-agent--hide-region start end
                                    pi-coding-agent--tool-activity-region-property
                                    kind))))

(defun pi-coding-agent--show-tool-activity (start end)
  "Reveal hidden tool activity text between START and END."
  (when (< start end)
    (let ((inhibit-read-only t)
          (pos start))
      (while (< pos end)
        (let ((next (next-single-char-property-change pos 'invisible nil end)))
          (when (eq t (get-text-property pos 'invisible))
            (remove-text-properties pos next '(invisible nil)))
          (setq pos next)))
      ;; Drop only our folded newlines; md-ts markup hiding uses its own value.
      (let ((pos start))
        (while (< pos end)
          (let ((next (next-single-char-property-change pos 'display nil end)))
            (when (equal "" (get-text-property pos 'display))
              (remove-text-properties pos next '(display nil)))
            (setq pos next))))
      (add-text-properties start end
                           (list pi-coding-agent--tool-activity-shown-property t)))))

(defun pi-coding-agent--mark-tool-activity-visible (start end)
  "Mark START..END as revealable tool activity that is currently visible."
  (when (< start end)
    (let ((inhibit-read-only t))
      (add-text-properties start end
                           (list pi-coding-agent--tool-activity-region-property
                                 'body
                                 pi-coding-agent--tool-activity-shown-property
                                 t)))))

(defun pi-coding-agent--tool-activity-hidden-p (pos)
  "Return non-nil when tool activity at POS is currently hidden."
  (and (get-text-property pos pi-coding-agent--tool-activity-region-property)
       (not (get-text-property pos pi-coding-agent--tool-activity-shown-property))
       (eq t (get-text-property pos 'invisible))))

(defun pi-coding-agent--restore-hidden-structure (beg end)
  "Restore invisible turn structure in BEG..END after fontification."
  (let ((inhibit-read-only t))
    (let ((pos beg))
      (while (< pos end)
        (let ((next (next-single-char-property-change
                     pos pi-coding-agent--hidden-turn-structure-property
                     nil end)))
          (when (get-text-property pos pi-coding-agent--hidden-turn-structure-property)
            (put-text-property pos next 'invisible t))
          (setq pos next))))))

(defun pi-coding-agent--restore-hidden-turn-structure (beg end)
  "Restore hidden structure between BEG and END.
Compatibility wrapper for `pi-coding-agent--restore-hidden-structure'."
  (pi-coding-agent--restore-hidden-structure beg end))

(defun pi-coding-agent--truncate-middle (text columns)
  "Return TEXT shortened to COLUMNS display columns from the middle.
Both the leading and trailing ends are kept; the ellipsis counts toward
COLUMNS."
  (let ((text (or text "")))
    (if (<= (string-width text) columns)
        text
      (let* ((ellipsis "…")
             (budget (max 4 (- columns 1)))
             (head (ceiling (* budget 0.45)))
             (tail (- budget head)))
        (concat (substring text 0 (min (length text) head))
                ellipsis
                (substring text (max 0 (- (length text) (max 1 tail)))))))))

(defun pi-coding-agent--insert-turn-heading (label &optional timestamp)
  "Insert a hidden setext LABEL heading at the end of the chat buffer.
The heading keeps its text for navigation but is invisible, and its line
breaks are folded so it adds no blank line.  TIMESTAMP is kept in the
heading text only, never in visible output."
  (let* ((start (1+ (point-max)))
         (heading (pi-coding-agent--make-separator label timestamp)))
    (pi-coding-agent--append-to-chat (concat "\n" heading))
    (pi-coding-agent--hide-turn-structure start (point-max))))

(defun pi-coding-agent--insert-user-turn-marker (&optional timestamp)
  "Insert the visible user turn marker and its folded paragraph separator.
The buffer keeps `❯' plus an empty paragraph line so the following user
text still starts a fresh Markdown block.  The first newline displays as
a space and the empty line's newline is folded, so the marker and the first
body line share one visual line.  TIMESTAMP is exposed only through the
marker's `help-echo'."
  (let* ((help (if timestamp
                   (format "You · %s"
                           (pi-coding-agent--format-message-timestamp timestamp))
                 "You"))
         (start (point-max)))
    (pi-coding-agent--append-to-chat
     (propertize pi-coding-agent--turn-marker 'help-echo help))
    (pi-coding-agent--append-to-chat "\n\n")
    (let ((inhibit-read-only t))
      (put-text-property (1+ start) (+ start 2) 'display " ")
      (put-text-property (+ start 2) (+ start 3) 'display ""))))

(defun pi-coding-agent--single-line-preview (text &optional columns)
  "Return TEXT truncated to COLUMNS display columns with an ellipsis.
COLUMNS defaults to `pi-coding-agent--single-line-preview-columns', and
the ellipsis counts toward the budget."
  (let ((columns (or columns pi-coding-agent--single-line-preview-columns)))
    (truncate-string-to-width (or text "") columns nil nil "…")))

;;;; Formatting Utilities

(defun pi-coding-agent--format-number (n)
  "Format number N with thousands separators."
  (let ((str (number-to-string n)))
    (replace-regexp-in-string
     "\\([0-9]\\)\\([0-9]\\{3\\}\\)\\([^0-9]\\|$\\)"
     "\\1,\\2\\3"
     (replace-regexp-in-string
      "\\([0-9]\\)\\([0-9]\\{3\\}\\)\\([0-9]\\{3\\}\\)\\([^0-9]\\|$\\)"
      "\\1,\\2,\\3\\4" str))))

(defun pi-coding-agent--format-cost (usd &optional precision)
  "Format USD cost in the configured currency with optional PRECISION."
  (let* ((cny (eq pi-coding-agent-price-currency 'cny))
         (value (if cny (* usd pi-coding-agent-usd-to-cny-rate) usd))
         (digits (or precision 2))
         (amount (format (format "%%.%df" digits) value)))
    (concat (if cny "≈¥" "$")
            (replace-regexp-in-string "\\.?0+\\'" "" amount))))

(defun pi-coding-agent--truncate-string (str max-len)
  "Truncate STR to MAX-LEN chars, adding ellipsis if needed."
  (if (and str (> (length str) max-len))
      (concat (substring str 0 (- max-len 1)) "…")
    str))

(defun pi-coding-agent--ms-to-time (ms)
  "Convert milliseconds MS to Emacs time value.
Returns nil if MS is nil."
  (and ms (seconds-to-time (/ ms 1000.0))))

(defun pi-coding-agent--format-relative-time (time)
  "Format TIME (Emacs time value) as relative time string."
  (condition-case nil
      (let* ((now (current-time))
             (diff (float-time (time-subtract now time)))
             (minutes (/ diff 60))
             (hours (/ diff 3600))
             (days (/ diff 86400)))
        (cond
         ((< minutes 1) "just now")
         ((< minutes 60) (format "%d min ago" (floor minutes)))
         ((< hours 24) (format "%d hr ago" (floor hours)))
         ((< days 7) (format "%d days ago" (floor days)))
         (t (format-time-string "%b %d" time))))
    (error "Unknown time format")))

(defun pi-coding-agent--format-message-timestamp (time)
  "Format TIME for message headers as YYYY-MM-DD HH:MM."
  (format-time-string "%Y-%m-%d %H:%M" time))

;;;; Dependency Checking

(defconst pi-coding-agent--pi-package "@earendil-works/pi-coding-agent"
  "Npm package name for the pi CLI supported by pi-coding-agent.")

(defconst pi-coding-agent--minimum-pi-version "0.81.0"
  "Minimum supported pi CLI version.")

(defun pi-coding-agent--pi-install-command ()
  "Return the npm command to install the supported pi CLI."
  (format "npm install -g %s" pi-coding-agent--pi-package))

(defun pi-coding-agent--dependency-directory (&optional directory)
  "Return the directory where process dependencies should be checked.
Use DIRECTORY when non-nil.  In pi buffers, prefer the active session
directory; otherwise use `default-directory'."
  (or directory
      (if (derived-mode-p 'pi-coding-agent-chat-mode
                          'pi-coding-agent-input-mode)
          (pi-coding-agent--session-directory)
        default-directory)))

(defun pi-coding-agent--multi-hop-remote-prefix-p (prefix)
  "Return non-nil when PREFIX is a TRAMP multi-hop route."
  (and (stringp prefix)
       (string-search "|" prefix)))

(defun pi-coding-agent--remote-exec-path-directory
    (entry directory remote-prefix)
  "Return ENTRY from the function `exec-path' under remote DIRECTORY.
REMOTE-PREFIX is DIRECTORY's full TRAMP prefix.  Nil and empty entries mean the
remote DIRECTORY itself.  Process-local absolute entries are re-prefixed with
REMOTE-PREFIX so multi-hop routes are not collapsed by generic file helpers."
  (cond
   ((or (null entry) (equal entry ""))
    (pi-coding-agent--route-preserving-file-name-as-directory directory))
   ((not (stringp entry))
    nil)
   ((pi-coding-agent--remote-prefix-for-path entry)
    (when (equal (pi-coding-agent--remote-prefix-for-path entry)
                 remote-prefix)
      (pi-coding-agent--route-preserving-file-name-as-directory entry)))
   ((file-name-absolute-p entry)
    (pi-coding-agent--route-preserving-file-name-as-directory
     (concat remote-prefix entry)))
   (t
    (pi-coding-agent--route-preserving-file-name-as-directory
     (pi-coding-agent--route-preserving-expand-file-name entry directory)))))

(defun pi-coding-agent--remote-executable-path
    (program directory remote-prefix)
  "Return PROGRAM as an Emacs path in remote DIRECTORY.
REMOTE-PREFIX is DIRECTORY's full TRAMP prefix."
  (cond
   ((pi-coding-agent--remote-prefix-for-path program)
    (and (equal (pi-coding-agent--remote-prefix-for-path program)
                remote-prefix)
         program))
   ((file-name-absolute-p program)
    (concat remote-prefix program))
   (t
    (pi-coding-agent--route-preserving-expand-file-name program directory))))

(defun pi-coding-agent--remote-executable-file-p (path)
  "Return non-nil when remote PATH names an executable file.
This intentionally uses ordinary file predicates so TRAMP performs real I/O in
normal operation; tests should stub this predicate or `file-executable-p' for
fake hosts."
  (ignore-errors (file-executable-p path)))

(defun pi-coding-agent--remote-executable-find (program directory)
  "Find PROGRAM on remote DIRECTORY while preserving its full TRAMP route.
This is a focused replacement for `executable-find' on multi-hop remotes,
where generic file-name operations can collapse `/ssh:bastion|sudo:host:' to
`/sudo:host:'.  It binds `default-directory' to DIRECTORY, asks the function
`exec-path' for the process-local remote PATH, and returns the first executable
candidate re-prefixed with DIRECTORY's full TRAMP route."
  (let* ((remote-prefix (pi-coding-agent--remote-prefix directory))
         (directory (pi-coding-agent--route-preserving-file-name-as-directory
                     (pi-coding-agent--route-preserving-expand-file-name
                      directory)))
         (path-entries (let ((default-directory directory))
                         (exec-path)))
         (suffixes (or exec-suffixes '(""))))
    (when (and (stringp program)
               (not (string-empty-p program))
               remote-prefix)
      (catch 'found
        (if (string-search "/" program)
            (dolist (suffix suffixes)
              (when-let* ((candidate
                           (pi-coding-agent--remote-executable-path
                            (concat program suffix)
                            directory remote-prefix))
                          ((pi-coding-agent--remote-executable-file-p
                            candidate)))
                (throw 'found candidate)))
          (dolist (entry path-entries)
            (when-let* ((dir (pi-coding-agent--remote-exec-path-directory
                              entry directory remote-prefix)))
              (dolist (suffix suffixes)
                (let ((candidate
                       (pi-coding-agent--route-preserving-expand-file-name
                        (concat program suffix) dir)))
                  (when (pi-coding-agent--remote-executable-file-p candidate)
                    (throw 'found candidate)))))))))))

(defun pi-coding-agent--check-pi (&optional directory)
  "Check if pi binary is available in DIRECTORY's execution context.
Bind `default-directory' to DIRECTORY and use that execution context.  For
multi-hop remote directories, ask the function `exec-path' for remote PATH
entries and re-prefix candidates; otherwise delegate to `executable-find'.
Returns t if available, nil otherwise."
  (let* ((directory (pi-coding-agent--dependency-directory directory))
         (default-directory directory)
         (program (car pi-coding-agent-executable))
         (remote-prefix (pi-coding-agent--remote-prefix directory)))
    (and program
         (if (pi-coding-agent--multi-hop-remote-prefix-p remote-prefix)
             (pi-coding-agent--remote-executable-find program directory)
           (executable-find program t))
         t)))

(defun pi-coding-agent--check-dependencies (&optional directory)
  "Check all required dependencies.
When DIRECTORY is non-nil, perform process dependency checks there.  Displays
warnings for missing dependencies."
  (let ((directory (pi-coding-agent--dependency-directory directory)))
    (unless (pi-coding-agent--check-pi directory)
      (display-warning 'pi (format "%s not found in %s. Install with: %s"
                                   (car pi-coding-agent-executable)
                                   (if-let* ((remote-prefix (pi-coding-agent--remote-prefix directory)))
                                       (format "remote PATH (%s)" remote-prefix)
                                     "PATH")
                                   (pi-coding-agent--pi-install-command))
                       :error)))
  (pi-coding-agent--maybe-install-essential-grammars)
  (pi-coding-agent--maybe-warn-incompatible-markdown-grammar)
  (pi-coding-agent--maybe-install-optional-grammars))

;;;; Startup Header

(defconst pi-coding-agent-version "2.7.0"
  "Version of pi-coding-agent.")

(defconst pi-coding-agent--version-probe-delay 0.1
  "Seconds to wait before probing `pi --version' for a new process.")

(defun pi-coding-agent--extract-pi-version (output)
  "Extract a standalone semantic pi version from OUTPUT, or nil."
  (when (stringp output)
    (catch 'version
      (dolist (line (split-string output "[\r\n]+" t))
        (let ((trimmed (string-trim line)))
          (when (string-match
                 "\\`v?\\([0-9]+\\.[0-9]+\\.[0-9]+\\)\\'"
                 trimmed)
            (throw 'version (match-string 1 trimmed))))))))

(defun pi-coding-agent--pi-version-outdated-p (version)
  "Return non-nil when VERSION is older than supported pi."
  (and (stringp version)
       (condition-case nil
           (version< version pi-coding-agent--minimum-pi-version)
         (error nil))))

(defun pi-coding-agent--warn-if-pi-version-outdated (version)
  "Warn when VERSION is older than `pi-coding-agent--minimum-pi-version'."
  (when (pi-coding-agent--pi-version-outdated-p version)
    (display-warning
     'pi
     (format "Pi CLI version %s is older than the supported minimum %s. Upgrade with: %s"
             version
             pi-coding-agent--minimum-pi-version
             (pi-coding-agent--pi-install-command))
     :warning)))

(defun pi-coding-agent--finish-pi-version-process (proc)
  "Collect `pi --version' output from PROC and invoke its callback."
  (let ((callback (process-get proc 'pi-coding-agent-version-callback))
        (stdout-buf (process-get proc 'pi-coding-agent-version-stdout-buf))
        (stderr-buf (process-get proc 'pi-coding-agent-version-stderr-buf)))
    (unwind-protect
        (let* ((stdout (when (buffer-live-p stdout-buf)
                         (with-current-buffer stdout-buf
                           (buffer-string))))
               (stderr (when (buffer-live-p stderr-buf)
                         (with-current-buffer stderr-buf
                           (buffer-string))))
               (output (concat (or stdout "") "\n" (or stderr ""))))
          (when callback
            (funcall callback (pi-coding-agent--extract-pi-version output))))
      (when (buffer-live-p stdout-buf)
        (kill-buffer stdout-buf))
      (when (buffer-live-p stderr-buf)
        (kill-buffer stderr-buf)))))

(defun pi-coding-agent--run-pi-version-once-async (callback &optional directory)
  "Run `pi --version' asynchronously and call CALLBACK with version or nil.
Run in DIRECTORY, defaulting to `default-directory'.  Process creation uses
`default-directory' file handlers when present, with separate stdout and stderr
buffers."
  (let ((stdout-buf (generate-new-buffer " *pi-coding-agent-version-stdout*"))
        (stderr-buf (generate-new-buffer " *pi-coding-agent-version-stderr*"))
        (directory (or directory default-directory)))
    (condition-case nil
        (let* ((default-directory directory)
               (proc (make-process
                      :name "pi-version"
                      :command `(,@pi-coding-agent-executable "--version")
                      :connection-type 'pipe
                      :file-handler t
                      :buffer stdout-buf
                      :stderr stderr-buf
                      :noquery t
                      :sentinel
                      (lambda (proc _event)
                        (when (memq (process-status proc) '(exit signal))
                          (pi-coding-agent--finish-pi-version-process proc))))))
          (process-put proc 'pi-coding-agent-version-callback callback)
          (process-put proc 'pi-coding-agent-version-stdout-buf stdout-buf)
          (process-put proc 'pi-coding-agent-version-stderr-buf stderr-buf)
          proc)
      (error
       (when (buffer-live-p stdout-buf)
         (kill-buffer stdout-buf))
       (when (buffer-live-p stderr-buf)
         (kill-buffer stderr-buf))
       (funcall callback nil)))))

(defun pi-coding-agent--request-pi-version-async (callback)
  "Resolve pi CLI version asynchronously and call CALLBACK with string or nil."
  (let ((directory default-directory))
    (run-at-time pi-coding-agent--version-probe-delay nil
                 #'pi-coding-agent--run-pi-version-once-async
                 callback directory)))

(defun pi-coding-agent--probe-process-version-async (chat-buf)
  "Probe and cache CLI version for CHAT-BUF's process.
Stores the result in CHAT-BUF and emits a minibuffer notice when available."
  (when (buffer-live-p chat-buf)
    (with-current-buffer chat-buf
      (let ((default-directory (pi-coding-agent--chat-session-directory chat-buf)))
        (pi-coding-agent--request-pi-version-async
         (lambda (version)
           (when (and version (buffer-live-p chat-buf))
             (with-current-buffer chat-buf
               (setq pi-coding-agent--process-version version)
               (message "Pi: version %s" version)
               (pi-coding-agent--warn-if-pi-version-outdated version)))))))))

(defun pi-coding-agent--format-startup-header ()
  "Format the startup header string with styled separator."
  (let ((separator (pi-coding-agent--make-separator "Pi Coding Agent for Emacs")))
    (concat
     separator "\n"
     "C-c C-c   send prompt\n"
     "C-c C-k   abort\n"
     "C-c C-r   resume session\n"
     "C-c C-p   menu\n")))

(defun pi-coding-agent--display-startup-header ()
  "Display the startup header in the chat buffer."
  (pi-coding-agent--append-to-chat (pi-coding-agent--format-startup-header)))

;;;; Header Line

(defun pi-coding-agent--format-tokens-compact (n)
  "Format token count N compactly (e.g., 50k, 1.2M)."
  (cond
   ((>= n 1000000) (format "%.1fM" (/ n 1000000.0)))
   ((>= n 1000) (format "%.0fk" (/ n 1000.0)))
   (t (number-to-string n))))

(defun pi-coding-agent--shorten-model-name (name)
  "Shorten model NAME for display.
Removes common prefixes like \"Claude \" and suffixes like \" (latest)\"."
  (let ((short
         (cdr (assoc name
                     '(("DeepSeek V4 Flash" . "V4 Flash")
                       ("DeepSeek V4 Pro" . "V4 Pro")
                       ("DeepSeek V4 Flash Vision Exp" . "V4 Vision"))))))
    (or short
        (thread-last name
          (replace-regexp-in-string "^[Cc]laude " "")
          (replace-regexp-in-string " (latest)$" "")
          (replace-regexp-in-string "^claude-" "")))))

(defun pi-coding-agent--shorten-model-reference (provider model-id)
  "Return a compact display reference for PROVIDER and MODEL-ID."
  (format "[%s/%s]"
          (or (cdr (assoc provider '(("deepseek" . "ds")))) provider "?")
          (or (cdr (assoc model-id
                          '(("deepseek-v4-flash" . "v4-flash")
                            ("deepseek-v4-pro" . "v4-pro")
                            ("deepseek-v4-flash-vision-exp" . "v4-vision"))))
              model-id
              "?")))

(defun pi-coding-agent--model-reference (model)
  "Return MODEL's (PROVIDER . ID) reference, or nil."
  (when (listp model)
    (let ((provider (plist-get model :provider))
          (model-id (plist-get model :id)))
      (when (and (stringp provider) (stringp model-id))
        (cons provider model-id)))))

(defun pi-coding-agent--model-allowlisted-p (model)
  "Return non-nil when MODEL is in `pi-coding-agent-model-allowlist'."
  (or (null pi-coding-agent-model-allowlist)
      (and (member (pi-coding-agent--model-reference model)
                   pi-coding-agent-model-allowlist)
           t)))

;;; Header-Line Formatting

(defvar pi-coding-agent--header-model-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] #'pi-coding-agent-select-model)
    (define-key map [header-line mouse-2] #'pi-coding-agent-select-model)
    map)
  "Keymap for clicking model name in header-line.")

(defvar pi-coding-agent--header-thinking-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] #'pi-coding-agent-cycle-thinking)
    (define-key map [header-line mouse-2] #'pi-coding-agent-cycle-thinking)
    map)
  "Keymap for clicking thinking level in header-line.")

(defun pi-coding-agent--header-format-context (percent context-window)
  "Format context usage for header-line display.
PERCENT is context usage (0–100), CONTEXT-WINDOW is the max tokens.
When PERCENT is nil, usage is unknown and rendered as \"?\".
Returns nil if CONTEXT-WINDOW is 0."
  (when (> context-window 0)
    (if (null percent)
        (format " ?/%s" (pi-coding-agent--format-tokens-compact context-window))
      (let ((pct-str (pi-coding-agent--header-escape-text
                      (format " %.1f%%/%s" percent
                              (pi-coding-agent--format-tokens-compact context-window)))))
        (propertize pct-str
                    'face (cond
                           ((> percent pi-coding-agent-context-error-threshold) 'error)
                           ((> percent pi-coding-agent-context-warning-threshold) 'warning)
                           (t nil)))))))

(defun pi-coding-agent--header-format-stats (stats)
  "Format compact header stats from STATS.
Shows cumulative session cost and server-provided context percentage.
Returns nil if STATS is nil."
  (when stats
    (let* ((cost (or (plist-get stats :cost) 0))
           (ctx (plist-get stats :contextUsage))
           (raw-tokens (and ctx (plist-get ctx :tokens)))
           (percent (if (or (null raw-tokens)
                            (pi-coding-agent--json-null-p raw-tokens))
                        nil
                      (plist-get ctx :percent)))
           (context-window (or (and ctx (plist-get ctx :contextWindow)) 0)))
      (concat
       " │"
       (concat " session " (pi-coding-agent--format-cost cost 2))
       (pi-coding-agent--header-format-context percent context-window)))))

(defun pi-coding-agent--header-escape-text (text)
  "Escape TEXT for use in `header-line-format'."
  (replace-regexp-in-string "%" "%%" text t t))

(defun pi-coding-agent--header-format-extension-status (ext-status)
  "Format EXT-STATUS alist for header-line display.
Returns extension statuses joined with \" · \", or empty string."
  (if (null ext-status)
      ""
    (mapconcat (lambda (pair)
                 (let* ((key (car pair))
                        (text (pi-coding-agent--header-escape-text (cdr pair)))
                        (face (cdr (assoc key pi-coding-agent-extension-status-faces)))
                        (properties (and (stringp key)
                                         (list 'help-echo key
                                               'mouse-face 'highlight))))
                   (when face
                     (setq properties (append properties (list 'face face))))
                   (if properties
                       (apply #'propertize text properties)
                     text)))
               ext-status
               " · ")))

(defun pi-coding-agent--header-format-identity
    (model-short thinking activity-phase-str)
  "Format identity group from MODEL-SHORT, THINKING, and ACTIVITY-PHASE-STR."
  (concat
   (propertize model-short
               'face 'pi-coding-agent-model-name
               'mouse-face 'highlight
               'help-echo "mouse-1: Select model"
               'local-map pi-coding-agent--header-model-map)
   (if (string-empty-p thinking)
       ""
     (concat " • "
             (propertize thinking
                         'mouse-face 'highlight
                         'help-echo "mouse-1: Cycle thinking level"
                         'local-map pi-coding-agent--header-thinking-map)))
   " " activity-phase-str))

(defun pi-coding-agent--header-format-context-group (session-name)
  "Format context group from SESSION-NAME.
Returns a leading-pipe group string or empty string
when no session name exists."
  (if (and session-name (not (string-empty-p session-name)))
      (concat " │ " (pi-coding-agent--truncate-string session-name 30))
    ""))

(defun pi-coding-agent--header-format-extension-group (ext-status working-message)
  "Format extension group from EXT-STATUS and WORKING-MESSAGE.
Returns a leading-pipe group string or empty string
when no extension info exists."
  (let* ((status-str (pi-coding-agent--header-format-extension-status ext-status))
         (working-str (if (and working-message (not (string-empty-p working-message)))
                          (propertize (pi-coding-agent--header-escape-text working-message)
                                      'face 'shadow)
                        ""))
         (parts nil))
    (unless (string-empty-p status-str)
      (push status-str parts))
    (unless (string-empty-p working-str)
      (push working-str parts))
    (if parts
        (concat " │ " (mapconcat #'identity (nreverse parts) " · "))
      "")))

(defun pi-coding-agent--header-line-string ()
  "Return formatted header-line string for input buffer.
Accesses state from the linked chat buffer."
  (let* ((chat-buf
          (or (pi-coding-agent--progress-chat-buffer)
              ;; Preserve legacy headers for callers with a one-way link.
              ;; Segmented status requires reciprocal session ownership.
              (when (and (buffer-live-p pi-coding-agent--chat-buffer)
                         (not (eq (buffer-local-value
                                   'pi-coding-agent--output-progress-display
                                   pi-coding-agent--chat-buffer)
                                  'segmented)))
                pi-coding-agent--chat-buffer)))
         (state (and chat-buf (buffer-local-value 'pi-coding-agent--state chat-buf)))
         (stats (and chat-buf (buffer-local-value 'pi-coding-agent--cached-stats chat-buf)))
         (ext-status (and chat-buf (buffer-local-value 'pi-coding-agent--extension-status chat-buf)))
         (working-message (and chat-buf (buffer-local-value 'pi-coding-agent--working-message chat-buf)))
         (session-name (and chat-buf (buffer-local-value 'pi-coding-agent--session-name chat-buf)))
         (model-obj (plist-get state :model))
         (model-name (cond
                      ((stringp model-obj) model-obj)
                      ((plist-get model-obj :name))
                      (t "")))
         (model-short (if (string-empty-p model-name) "..."
                        (pi-coding-agent--shorten-model-name model-name)))
         (thinking (or (plist-get state :thinking-level) ""))
         (activity-phase (or (and chat-buf
                                  (buffer-local-value 'pi-coding-agent--activity-phase chat-buf))
                             "idle"))
         (segmented (and chat-buf
                         (buffer-local-value
                          'pi-coding-agent--output-progress-display chat-buf)))
         (segmented (eq segmented 'segmented))
         (activity-phase-str
          (if segmented
              (with-current-buffer chat-buf
                (pi-coding-agent--progress-string))
            (propertize (format "%-8s" activity-phase)
                        'face 'pi-coding-agent-activity-phase)))
         (identity (pi-coding-agent--header-format-identity
                    model-short thinking activity-phase-str))
         (metadata (concat
                    (pi-coding-agent--header-format-stats stats)
                    (pi-coding-agent--header-format-context-group session-name)
                    (pi-coding-agent--header-format-extension-group
                     ext-status working-message)))
         (full (concat identity metadata))
         (width (window-body-width (pi-coding-agent--progress-display-window))))
    (if (or (not segmented) (<= (string-width full) width))
        full
      ;; On narrow displays preserve phase/error first.  Optional progress
      ;; parts degrade in priority order, then identity/context/session use
      ;; the remaining budget.  No window geometry or display positions change.
      (let* ((progress (with-current-buffer chat-buf
                         (pi-coding-agent--progress-string (max 1 (- width 9)))))
             (remaining (max 0 (- width (string-width progress) 1)))
             (details (concat
                       (pi-coding-agent--header-format-identity
                        model-short thinking "") metadata)))
        (propertize
         (concat progress
                 (when (> remaining 0)
                   (concat " " (truncate-string-to-width
                                details remaining nil nil "…"))))
         'help-echo (concat
                     (substring-no-properties full) " · "
                     (with-current-buffer chat-buf
                       (or pi-coding-agent--progress-help ""))))))))

;;; State Management

(defun pi-coding-agent--refresh-header ()
  "Refresh header-line by fetching and caching session stats."
  (when-let* ((proc (pi-coding-agent--get-process))
             (chat-buf (pi-coding-agent--get-chat-buffer)))
    (let ((input-buf (buffer-local-value 'pi-coding-agent--input-buffer chat-buf)))
      (pi-coding-agent--rpc-async proc '(:type "get_session_stats")
                     (lambda (response)
                       (when (eq (plist-get response :success) t)
                         (when (buffer-live-p chat-buf)
                           (with-current-buffer chat-buf
                             (setq pi-coding-agent--cached-stats (plist-get response :data))))
                         ;; Update the input buffer's header line
                         (when (buffer-live-p input-buf)
                           (dolist (win (get-buffer-window-list input-buf nil t))
                             (with-selected-window win
                               (force-mode-line-update))))))))))

(defun pi-coding-agent--merge-state-response-status (remote-status)
  "Return status after merging REMOTE-STATUS with local pending work."
  (if (and (eq remote-status 'idle)
           (pi-coding-agent--prompt-start-wait-active-p)
           (memq pi-coding-agent--status '(sending streaming compacting)))
      pi-coding-agent--status
    remote-status))

(defun pi-coding-agent--apply-state-response (chat-buf response)
  "Apply get_state RESPONSE to CHAT-BUF.
Updates buffer-local state variables and refreshes mode-line.
Safely handles dead buffers by checking liveness first."
  (when (and (eq (plist-get response :success) t)
             (buffer-live-p chat-buf))
    (with-current-buffer chat-buf
      (let* ((old-session-id (plist-get pi-coding-agent--state :session-id))
             (new-state (pi-coding-agent--extract-state-from-response
                         response
                         (pi-coding-agent--chat-session-directory chat-buf)))
             (new-session-id (plist-get new-state :session-id)))
        (when (and old-session-id
                   new-session-id
                   (not (equal old-session-id new-session-id)))
          (pi-coding-agent--clear-unsupported-extension-ui-warnings))
        (let ((new-status
               (pi-coding-agent--merge-state-response-status
                (plist-get new-state :status))))
          (plist-put new-state :status new-status)
          (setq pi-coding-agent--status new-status
                pi-coding-agent--state new-state)))
      (pi-coding-agent--notify-input-state-change)
      (force-mode-line-update t))))

;;;; Sending Infrastructure

(defconst pi-coding-agent--prompt-start-timeout 0.5
  "Seconds to wait for agent_start after a successful prompt response.
Some extension commands can complete without a visible agent turn; this timeout
returns the frontend to idle for that no-turn success path.")

(defvar-local pi-coding-agent--prompt-start-timer nil
  "Timer waiting for agent_start after prompt preflight success.")

(defvar-local pi-coding-agent--prompt-start-generation 0
  "Generation used to match prompt-start fallback timers to their prompt.")

(defun pi-coding-agent--cancel-prompt-start-timer ()
  "Cancel any pending prompt-start fallback timer."
  (when (timerp pi-coding-agent--prompt-start-timer)
    (cancel-timer pi-coding-agent--prompt-start-timer))
  (setq pi-coding-agent--prompt-start-timer nil))

(defun pi-coding-agent--invalidate-prompt-start-wait ()
  "Cancel and invalidate any pending wait for agent_start."
  (pi-coding-agent--cancel-prompt-start-timer)
  (setq pi-coding-agent--prompt-start-wait-active nil)
  (setq pi-coding-agent--prompt-start-generation
        (1+ pi-coding-agent--prompt-start-generation)))

(defun pi-coding-agent--begin-prompt-start-wait ()
  "Mark the current prompt as waiting for agent_start and return its token."
  (pi-coding-agent--invalidate-prompt-start-wait)
  (setq pi-coding-agent--prompt-start-wait-active t)
  pi-coding-agent--prompt-start-generation)

(defun pi-coding-agent--prompt-start-current-p (generation)
  "Return non-nil when GENERATION is still the active prompt-start wait."
  (and generation
       (pi-coding-agent--prompt-start-wait-active-p)
       (= generation pi-coding-agent--prompt-start-generation)))

(defun pi-coding-agent--clear-sending-if-no-agent-start
    (chat-buf generation &optional on-no-agent-start)
  "Return CHAT-BUF to idle if GENERATION produced no agent_start.
When ON-NO-AGENT-START is non-nil, call it after the session returns to idle."
  (when (buffer-live-p chat-buf)
    (with-current-buffer chat-buf
      (when (pi-coding-agent--prompt-start-current-p generation)
        (setq pi-coding-agent--prompt-start-timer nil)
        (setq pi-coding-agent--prompt-start-wait-active nil)
        (setq pi-coding-agent--prompt-start-generation
              (1+ pi-coding-agent--prompt-start-generation))
        (when (eq pi-coding-agent--status 'sending)
          (setq pi-coding-agent--status 'idle)
          (pi-coding-agent--set-activity-phase "idle")
          (when on-no-agent-start
            (funcall on-no-agent-start)))))))

(defun pi-coding-agent--schedule-prompt-start-fallback
    (chat-buf generation &optional on-no-agent-start)
  "Schedule idle fallback for CHAT-BUF after success with no agent_start.
GENERATION ties the fallback to the prompt response that scheduled it.
ON-NO-AGENT-START is called if the fallback actually fires."
  (when (buffer-live-p chat-buf)
    (with-current-buffer chat-buf
      (when (pi-coding-agent--prompt-start-current-p generation)
        (pi-coding-agent--cancel-prompt-start-timer)
        (setq pi-coding-agent--prompt-start-timer
              (run-at-time pi-coding-agent--prompt-start-timeout nil
                           #'pi-coding-agent--clear-sending-if-no-agent-start
                           chat-buf generation on-no-agent-start))))))

(defun pi-coding-agent--send-prompt
    (text &optional on-success on-failure on-no-agent-start)
  "Send TEXT as a prompt to the pi process.
Slash commands are sent literally - pi handles expansion.
Shows an error message if process is unavailable.
ON-SUCCESS is called in the chat buffer after prompt preflight accepts TEXT.
ON-FAILURE is called in the chat buffer if preflight rejects TEXT.
ON-NO-AGENT-START is called if success is not followed by agent_start."
  (let* ((message (pi-coding-agent--message-text text))
         (images (and (pi-coding-agent--message-images text)
                      (plist-get text :rpc-images)))
         (proc (pi-coding-agent--get-process))
        (chat-buf (pi-coding-agent--get-chat-buffer))
        (prompt-generation nil))
    (when (buffer-live-p chat-buf)
      (with-current-buffer chat-buf
        (pi-coding-agent--progress-start)
        (setq pi-coding-agent--progress-pending-prompt
              pi-coding-agent--progress-origin)))
    (cond
     ((null proc)
      (when (and on-failure (buffer-live-p chat-buf))
        (with-current-buffer chat-buf
          (funcall on-failure)))
      (pi-coding-agent--abort-send chat-buf)
      (message "Pi: No process available - try M-x pi-coding-agent-reload or C-c C-p R"))
     ((not (process-live-p proc))
      (when (and on-failure (buffer-live-p chat-buf))
        (with-current-buffer chat-buf
          (funcall on-failure)))
      (pi-coding-agent--abort-send chat-buf)
      (message "Pi: Process died - try M-x pi-coding-agent-reload or C-c C-p R"))
     (t
      (when (buffer-live-p chat-buf)
        (with-current-buffer chat-buf
          (setq prompt-generation (pi-coding-agent--begin-prompt-start-wait))
          (setq pi-coding-agent--status 'sending)
          (pi-coding-agent--set-activity-phase
           (if (pi-coding-agent--segmented-progress-p) "waiting" "thinking"))))
      (pi-coding-agent--rpc-async
       proc
       (append (list :type "prompt" :message message)
               (when images
                 (list :images (vconcat images))))
       (lambda (response)
         (if (eq (plist-get response :success) t)
             (when (buffer-live-p chat-buf)
               (with-current-buffer chat-buf
                 (when (pi-coding-agent--prompt-start-current-p prompt-generation)
                   (when on-success
                     (funcall on-success))
                   (pi-coding-agent--schedule-prompt-start-fallback
                    chat-buf prompt-generation on-no-agent-start))))
           (let ((current-failure nil))
             (when (buffer-live-p chat-buf)
               (with-current-buffer chat-buf
                 (when (pi-coding-agent--prompt-start-current-p prompt-generation)
                   (setq current-failure t)
                   (pi-coding-agent--invalidate-prompt-start-wait)
                   (when on-failure
                     (funcall on-failure)))))
             (when current-failure
               (pi-coding-agent--abort-send chat-buf)
               (message "Pi: Send failed%s"
                        (if-let* ((error-text (plist-get response :error)))
                            (format ": %s" error-text)
                          "")))))))))))

(defun pi-coding-agent--abort-send (chat-buf)
  "Clean up after a failed send attempt in CHAT-BUF.
Resets activity phase and status to idle."
  (when (buffer-live-p chat-buf)
    (with-current-buffer chat-buf
      (pi-coding-agent--invalidate-prompt-start-wait)
      (setq pi-coding-agent--local-user-message nil)
      (setq pi-coding-agent--pre-compaction-status nil)
      (setq pi-coding-agent--status 'idle)
      (pi-coding-agent--progress-finish "error")
      (pi-coding-agent--set-activity-phase "idle"))))


(provide 'pi-coding-agent-ui)
;;; pi-coding-agent-ui.el ends here

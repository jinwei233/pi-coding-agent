;;; pi-coding-agent-render.el --- Chat rendering and tool display -*- lexical-binding: t; -*-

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

;; Rendering module for pi-coding-agent: streaming chat display, tool output,
;; and fontification.
;;
;; This module handles everything that appears in the chat buffer:
;; - Streaming message display (text deltas, thinking blocks)
;; - Tool call output (overlay creation, streaming preview, toggle)
;; - Event dispatching (handle-display-event)
;; - Streaming fontification (incremental syntax highlighting)
;; - Diff overlay highlighting
;; - Compaction display
;; - File navigation from strict tool rows, plain paths, and local
;;   Markdown labels
;; - Session history display and rendering

;;; Code:

(require 'pi-coding-agent-ui)
(require 'pi-coding-agent-table)
(require 'pi-coding-agent-reading)
(require 'cl-lib)
(require 'ansi-color)
(require 'thingatpt)

;; Forward references for functions in other modules
(declare-function pi-coding-agent-compact "pi-coding-agent-menu" (&optional custom-instructions))
(declare-function pi-coding-agent--prepare-image-envelope-for-rpc
                  "pi-coding-agent-input" (envelope))
;; Declare the Emacs 29 minimum API.  Adding Emacs 30's optional TAG here makes
;; its byte compiler pad three-argument calls, producing incompatible bytecode.
(declare-function treesit-parser-create "treesit.c"
                  (language &optional buffer no-reuse))
(declare-function treesit-parser-delete "treesit.c" (parser))
(declare-function treesit-parser-list "treesit.c"
                  (&optional buffer language tag))
(declare-function treesit-parser-language "treesit.c" (parser))
(declare-function treesit-parser-included-ranges "treesit.c" (parser))
(declare-function treesit-parser-root-node "treesit.c" (parser))
(declare-function treesit-parser-set-included-ranges "treesit.c"
                  (parser ranges))
(declare-function treesit-node-descendant-for-range "treesit.c"
                  (node beg end &optional named))
(declare-function treesit-query-capture "treesit.c"
                  (node query &optional beg end node-only))
(declare-function comint-output-filter "comint" (process string))
(declare-function comint-term-environment "comint" ())
(declare-function shell-mode "shell" ())

(defconst pi-coding-agent--history-replay-gc-threshold (* 64 1024 1024)
  "Minimum `gc-cons-threshold' used while replaying full session history.")

(defcustom pi-coding-agent-history-replay-slice-size 8
  "Maximum number of messages rendered in one asynchronous history slice."
  :type 'integer
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-history-replay-slice-seconds 0.02
  "Soft time budget in seconds for one asynchronous history slice.
At least one message is rendered per slice, so a single large message may
exceed this budget."
  :type 'number
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-history-replay-asynchronous t
  "Whether interactive session history loads render in event-loop slices.
Batch Emacs remains synchronous so scripts and unit tests keep deterministic
completion semantics."
  :type 'boolean
  :group 'pi-coding-agent)

(defcustom pi-coding-agent-history-replay-stable-viewport nil
  "Whether asynchronous history replay keeps visible content stable.
When non-nil, history is rendered in a hidden staging buffer and committed
after the complete replay.  This keeps the current buffer readable while the
event-loop-friendly replay runs in the background.  The option is intended to
be enabled buffer-locally by hosts that already show a useful history tail."
  :type 'boolean
  :group 'pi-coding-agent)

(defvar pi-coding-agent-history-replay-force-asynchronous nil
  "Non-nil forces sliced replay in batch tests and benchmarks.")

(cl-defstruct (pi-coding-agent--history-replay-job
               (:constructor pi-coding-agent--make-history-replay-job))
  buffer target-buffer stable-viewport messages results index previous-role
  generation validator completion timer finished)

(defvar-local pi-coding-agent--history-replay-job nil
  "Current asynchronous history replay job for this chat buffer.")

;;;; Response Display

(defvar-local pi-coding-agent--defer-history-postprocessing nil
  "Non-nil while replaying history with batched display post-processing.
When set, per-message explicit fontification and table decoration are skipped.
Jit-lock fontifies visible markdown at redisplay; history post-processing only
adds display-only table overlays for the recent hot tail after insertion.")

(defvar-local pi-coding-agent--streaming-table-candidate nil
  "Non-nil when recent streaming text may contain a markdown pipe table.
Streaming table decoration is comparatively expensive because it queries the
current message with tree-sitter.  Most assistant text is not table content, so
we track whether a pipe has appeared since the last decoration attempt and skip
the query when no table can be present.")

(defvar-local pi-coding-agent--markdown-fence-state nil
  "Opening fence metadata for the current projected assistant text.")

(defvar-local pi-coding-agent--markdown-line-buffer nil
  "Fragments of the incomplete Markdown logical line, stored newest first.")

(defvar-local pi-coding-agent--assistant-projection-mode 'probe
  "Current assistant wrapper projection mode: `probe', `plain', or `wrapped'.")

(defvar-local pi-coding-agent--assistant-projection-pending ""
  "Withheld wrapper text: a probe string or newest-first wrapped line fragments.")

(defvar-local pi-coding-agent--assistant-wrapper-fence nil
  "Opening fence metadata for the current whole-response Markdown wrapper.")

(defvar-local pi-coding-agent--assistant-text-seen-input nil
  "Non-nil after the current assistant text unit receives its first delta.")

(defvar-local pi-coding-agent--assistant-wrapper-raw-chunks nil
  "Raw delta strings retained only while a Markdown wrapper is being probed.")

(defvar-local pi-coding-agent--assistant-text-start-marker nil
  "Start marker for the current live assistant text unit.")

(defvar-local pi-coding-agent--tool-activity-display nil
  "Effective tool activity display mode for this chat buffer.
Nil means use `pi-coding-agent-tool-activity-display'.")

(defvar-local pi-coding-agent--activity-table nil
  "Turn identity to `pi-coding-agent--activity-record' table.")

(defvar-local pi-coding-agent--tool-activity-index nil
  "Tool call ID to turn identity table.")

(defvar-local pi-coding-agent--activity-turn-counter 0
  "Monotonic source for stable activity turn identities.")

(defvar-local pi-coding-agent--current-activity-turn nil
  "Stable identity of the user turn currently receiving tool activity.")

(defvar-local pi-coding-agent--history-activity-initializations 0
  "Number of grouped activity initialization passes in the current replay.")

(defvar-local pi-coding-agent--tool-activity-revealed nil
  "List of user turn ordinals whose tool activity is currently revealed.")

(defconst pi-coding-agent--history-render-state-variables
  '(pi-coding-agent--canonical-messages
    pi-coding-agent--hot-tail-start
    pi-coding-agent--streaming-marker
    pi-coding-agent--in-code-block
    pi-coding-agent--in-thinking-block
    pi-coding-agent--thinking-marker
    pi-coding-agent--thinking-start-marker
    pi-coding-agent--thinking-raw
    pi-coding-agent--thinking-raw-chunks
    pi-coding-agent--thinking-pending-chars
    pi-coding-agent--thinking-stream-started
    pi-coding-agent--thinking-live-expanded
    pi-coding-agent--line-parse-state
    pi-coding-agent--markdown-fence-state
    pi-coding-agent--markdown-line-buffer
    pi-coding-agent--assistant-projection-mode
    pi-coding-agent--assistant-projection-pending
    pi-coding-agent--assistant-wrapper-fence
    pi-coding-agent--assistant-text-seen-input
    pi-coding-agent--assistant-wrapper-raw-chunks
    pi-coding-agent--assistant-text-start-marker
    pi-coding-agent--message-start-marker
    pi-coding-agent--tool-args-cache
    pi-coding-agent--transient-tool-pairs
    pi-coding-agent--tool-detail-buffers
    pi-coding-agent--live-tool-blocks
    pi-coding-agent--tool-block-order-counter
    pi-coding-agent--thinking-block-order-counter
    pi-coding-agent--pending-tool-overlay
    pi-coding-agent--assistant-header-shown
    pi-coding-agent--streaming-table-candidate
    pi-coding-agent--last-table-display-width
    pi-coding-agent--table-decoration-pending
    pi-coding-agent--tool-activity-display
    pi-coding-agent--output-progress-display
    pi-coding-agent--progress-aggregate
    pi-coding-agent--progress-running-label
    pi-coding-agent--progress-origin
    pi-coding-agent--progress-active
    pi-coding-agent--progress-elapsed-cache
    pi-coding-agent--progress-outcome
    pi-coding-agent--progress-cache
    pi-coding-agent--progress-parts
    pi-coding-agent--progress-help
    pi-coding-agent--progress-pending-prompt
    pi-coding-agent--progress-pending-steers
    pi-coding-agent--activity-table
    pi-coding-agent--tool-activity-index
    pi-coding-agent--activity-turn-counter
    pi-coding-agent--current-activity-turn
    pi-coding-agent--history-activity-initializations
    pi-coding-agent--reading-turns
    pi-coding-agent--reading-current
    pi-coding-agent--reading-title
    pi-coding-agent--reading-welcome-hidden
    pi-coding-agent--visible-string-cache)
  "Buffer-local state that belongs to rendered transcript text.")

(defun pi-coding-agent--history-postprocessing-deferred-p ()
  "Return non-nil when history display post-processing is currently deferred."
  pi-coding-agent--defer-history-postprocessing)

(defun pi-coding-agent--decorate-tables-unless-deferred (start end)
  "Decorate markdown tables between START and END unless deferred."
  (unless (pi-coding-agent--history-postprocessing-deferred-p)
    (pi-coding-agent--decorate-tables-in-region start end)))

(defun pi-coding-agent--display-user-message (text &optional timestamp)
  "Display user message TEXT in the chat buffer.
The turn opens with a visible `❯' marker beside its first line.  The
structural `You' setext heading stays in the buffer for navigation but
is hidden, and TIMESTAMP reaches the user only through the marker's
`help-echo'."
  (let ((start (with-current-buffer (pi-coding-agent--get-chat-buffer) (point-max))))
    (with-current-buffer (pi-coding-agent--get-chat-buffer)
      (when (pi-coding-agent--history-postprocessing-deferred-p)
        (pi-coding-agent--activity-flush-history-record))
      (pi-coding-agent--activity-begin-turn)
      (pi-coding-agent--reading-begin-turn text)
      (pi-coding-agent--insert-turn-heading "You" timestamp)
      (pi-coding-agent--insert-user-turn-marker timestamp)
      (pi-coding-agent--append-to-chat (concat text "\n"))
      (pi-coding-agent--decorate-tables-unless-deferred start (point-max)))))

(defun pi-coding-agent--display-agent-start ()
  "Display separator for new agent turn.
Only shows the Assistant header once per prompt, even during retries.
Note: status is set to `streaming' by the event handler."
  (pi-coding-agent--set-aborted nil)  ; Reset abort flag for new turn
  ;; Only show header if not already shown for this prompt.
  (unless pi-coding-agent--assistant-header-shown
    (pi-coding-agent--insert-turn-heading "Assistant")
    (setq pi-coding-agent--assistant-header-shown t))
  ;; Create markers at current end position
  ;; message-start-marker: where content begins (for later replacement)
  ;; streaming-marker: where new deltas are inserted
  (pi-coding-agent--set-message-start-marker (copy-marker (point-max) nil))
  (pi-coding-agent--set-streaming-marker (copy-marker (point-max) t))
  ;; Reset streaming parse state - content starts at line beginning, outside code/thinking block
  (pi-coding-agent--reset-assistant-markdown-state)
  (setq pi-coding-agent--in-thinking-block nil)
  (setq pi-coding-agent--streaming-table-candidate nil)
  (pi-coding-agent--set-activity-phase "thinking"))

(defun pi-coding-agent--markdown-fence-line-info (line)
  "Return Markdown fence metadata for LINE, or nil.
The returned plist contains `:char', `:length', and `:info'.  Only fences
indented by at most three spaces are recognized."
  (when (string-match
         "\\`[ ]\\{0,3\\}\\(`\\{3,\\}\\|~\\{3,\\}\\)\\(.*\\)\\'"
         line)
    (let ((run (match-string 1 line))
          (info (match-string 2 line)))
      (when (or (eq (aref run 0) ?~)
                (not (string-match-p "`" info)))
        (list :char (aref run 0)
              :length (length run)
              :info (string-trim info))))))

(defun pi-coding-agent--markdown-fence-next-state (state line)
  "Return fence STATE after consuming complete Markdown LINE.
STATE is nil outside a fence or the opening fence metadata returned by
`pi-coding-agent--markdown-fence-line-info'."
  (let ((info (pi-coding-agent--markdown-fence-line-info line)))
    (cond
     ((null state) info)
     ((and info
           (eq (plist-get info :char) (plist-get state :char))
           (>= (plist-get info :length) (plist-get state :length))
           (string-empty-p (plist-get info :info)))
      nil)
     (t state))))

(defun pi-coding-agent--markdown-wrapper-info (line)
  "Return fence metadata when LINE opens a Markdown presentation wrapper."
  (when-let* ((info (pi-coding-agent--markdown-fence-line-info line))
              (language (downcase (plist-get info :info)))
              ((member language '("markdown" "md"))))
    info))

(defun pi-coding-agent--markdown-closing-line-p (line opening)
  "Return non-nil when LINE closes the fence described by OPENING."
  (let ((info (pi-coding-agent--markdown-fence-line-info line)))
    (and info
         (eq (plist-get info :char) (plist-get opening :char))
         (>= (plist-get info :length) (plist-get opening :length))
         (string-empty-p (plist-get info :info)))))

(defun pi-coding-agent--project-assistant-markdown (text)
  "Return presentation projection metadata for assistant TEXT.
An explicit whole-response Markdown wrapper is removed without modifying TEXT.
The result is a plist containing `:text' and `:wrapped'."
  (let ((source (pi-coding-agent--render-safe-string text)))
    (with-temp-buffer
      (insert source)
      (goto-char (point-min))
      (skip-chars-forward " \t\n")
      (let* ((opening-start (line-beginning-position))
             (opening-end (line-end-position))
             (opening-line
              (buffer-substring-no-properties opening-start opening-end))
             (opening (pi-coding-agent--markdown-wrapper-info opening-line)))
        (if (not opening)
            (list :text source :wrapped nil)
          (goto-char (point-max))
          (skip-chars-backward " \t\n")
          (let* ((closing-end (line-end-position))
                 (closing-start (line-beginning-position))
                 (closing-line
                  (buffer-substring-no-properties closing-start closing-end)))
            (if (and (> closing-start opening-end)
                     (pi-coding-agent--markdown-closing-line-p
                      closing-line opening))
                (let ((body-start
                       (if (and (< opening-end (point-max))
                                (eq (char-after opening-end) ?\n))
                           (1+ opening-end)
                         opening-end))
                      (suffix-start
                       (if (and (< closing-end (point-max))
                                (eq (char-after closing-end) ?\n))
                           (1+ closing-end)
                         closing-end)))
                  (list :text
                        (concat
                         (buffer-substring-no-properties
                          (point-min) opening-start)
                         (buffer-substring-no-properties
                          body-start closing-start)
                         (buffer-substring-no-properties
                          suffix-start (point-max)))
                        :wrapped t
                        :fence opening))
              (list :text source :wrapped nil))))))))

(defun pi-coding-agent--transform-complete-assistant-markdown (text)
  "Demote headings in complete assistant TEXT using isolated fence state."
  (let ((pi-coding-agent--line-parse-state 'line-start)
        (pi-coding-agent--in-code-block nil)
        (pi-coding-agent--markdown-fence-state nil)
        (pi-coding-agent--markdown-line-buffer nil))
    (pi-coding-agent--transform-delta text)))

(defun pi-coding-agent--reset-assistant-markdown-state ()
  "Reset streaming assistant Markdown projection and fence state."
  (setq pi-coding-agent--line-parse-state 'line-start
        pi-coding-agent--in-code-block nil
        pi-coding-agent--markdown-fence-state nil
        pi-coding-agent--markdown-line-buffer nil
        pi-coding-agent--assistant-projection-mode 'probe
        pi-coding-agent--assistant-projection-pending ""
        pi-coding-agent--assistant-wrapper-fence nil
        pi-coding-agent--assistant-text-seen-input nil
        pi-coding-agent--assistant-wrapper-raw-chunks nil)
  (when (markerp pi-coding-agent--assistant-text-start-marker)
    (set-marker pi-coding-agent--assistant-text-start-marker nil))
  (setq pi-coding-agent--assistant-text-start-marker nil))

(defun pi-coding-agent--finish-markdown-line-state ()
  "Commit the current incomplete line to streaming fence state."
  (when pi-coding-agent--markdown-line-buffer
    (setq pi-coding-agent--markdown-fence-state
          (pi-coding-agent--markdown-fence-next-state
           pi-coding-agent--markdown-fence-state
           (apply #'concat (nreverse pi-coding-agent--markdown-line-buffer)))
          pi-coding-agent--in-code-block
          (and pi-coding-agent--markdown-fence-state t)
          pi-coding-agent--markdown-line-buffer nil)))

(defun pi-coding-agent--transform-delta (delta)
  "Transform DELTA for display, handling code blocks and heading levels.
Uses and updates buffer-local state variables for parse state.
Returns the transformed string.  Fence recognition is line-oriented and keeps
enough state to remain independent of process-delta boundaries."
  (let ((start 0)
        (result nil))
    (while (string-match "\n" delta start)
      (let* ((end (match-beginning 0))
             (next-start (match-end 0))
             (fragment (substring delta start end))
             (line-start-p (eq pi-coding-agent--line-parse-state 'line-start))
             (transformed
              (if (and line-start-p
                       (not pi-coding-agent--markdown-fence-state)
                       (string-prefix-p "#" fragment))
                  (concat "#" fragment)
                fragment))
             (line (if pi-coding-agent--markdown-line-buffer
                       (apply #'concat
                              (nreverse
                               (cons fragment
                                     pi-coding-agent--markdown-line-buffer)))
                     fragment)))
        (push transformed result)
        (push "\n" result)
        (setq pi-coding-agent--markdown-fence-state
              (pi-coding-agent--markdown-fence-next-state
               pi-coding-agent--markdown-fence-state line)
              pi-coding-agent--in-code-block
              (and pi-coding-agent--markdown-fence-state t)
              pi-coding-agent--markdown-line-buffer nil
              pi-coding-agent--line-parse-state 'line-start
              start next-start)))
    (let* ((fragment (substring delta start))
           (line-start-p (eq pi-coding-agent--line-parse-state 'line-start))
           (transformed
            (if (and line-start-p
                     (not pi-coding-agent--markdown-fence-state)
                     (string-prefix-p "#" fragment))
                (concat "#" fragment)
              fragment)))
      (unless (string-empty-p fragment)
        (push fragment pi-coding-agent--markdown-line-buffer)
        (setq pi-coding-agent--line-parse-state 'mid-line))
      (push transformed result))
    (apply #'concat (nreverse result))))

(defun pi-coding-agent--wrapper-prefix-possible-p (text)
  "Return non-nil when incomplete TEXT may become a Markdown wrapper opener."
  (and (not (string-match-p "\n" text))
       (string-match "\\`\\( *\\)\\(.*\\)\\'" text)
       (<= (length (match-string 1 text)) 3)
       (let ((rest (match-string 2 text)))
         (or (string-empty-p rest)
             (let* ((char (aref rest 0))
                    (run-end 0))
               (and (memq char '(?` ?~))
                    (progn
                      (while (and (< run-end (length rest))
                                  (eq (aref rest run-end) char))
                        (setq run-end (1+ run-end)))
                      (if (< run-end 3)
                          (= run-end (length rest))
                        (let ((info (downcase
                                     (string-trim-left
                                      (substring rest run-end) "[ \t]+"))))
                          (or (string-prefix-p info "markdown")
                              (string-prefix-p info "md")
                              (string-match-p
                               "\\`\\(?:markdown\\|md\\)[ \t]*\\'"
                               info)))))))))))

(defun pi-coding-agent--last-nonblank-line-start (text)
  "Return the start of the last nonblank line in TEXT, or zero."
  (let ((end (length text)))
    (while (and (> end 0)
                (memq (aref text (1- end)) '(?\s ?\t ?\n ?\r)))
      (setq end (1- end)))
    (if (zerop end)
        0
      (1+ (or (cl-position ?\n text :end end :from-end t) -1)))))

(defun pi-coding-agent--project-wrapped-stream-tail (text)
  "Split wrapped streaming TEXT into `(EMIT . RETAIN)'.
RETAIN holds the last nonblank logical line and trailing whitespace so a final
wrapper delimiter can be consumed at text end."
  (let ((keep-start (pi-coding-agent--last-nonblank-line-start text)))
    (cons (substring text 0 keep-start)
          (list (substring text keep-start)))))

(defun pi-coding-agent--project-assistant-stream-delta (delta)
  "Return the presentable part of assistant DELTA and retain wrapper look-behind."
  (if (not pi-coding-agent-normalize-markdown-wrappers)
      (progn
        (setq pi-coding-agent--assistant-projection-mode 'plain)
        delta)
    (pcase pi-coding-agent--assistant-projection-mode
      ('plain delta)
      ('wrapped
       (if (not (string-search "\n" delta))
           (progn
             (unless (string-empty-p delta)
               (push delta pi-coding-agent--assistant-projection-pending))
             "")
         (let* ((text
                 (apply #'concat
                        (nreverse
                         (cons delta pi-coding-agent--assistant-projection-pending))))
                (parts (pi-coding-agent--project-wrapped-stream-tail text)))
           (setq pi-coding-agent--assistant-projection-pending (cdr parts))
           (car parts))))
      (_
       (let ((text (concat pi-coding-agent--assistant-projection-pending delta)))
         ;; Probe the first nonblank line without dropping its blank margin.
         (string-match "\\`\\(?:[ \t]*\n\\)*" text)
         (let* ((line-start (match-end 0))
                (partial (substring text line-start)))
           (cond
            ((string-match "\n" text line-start)
             (let* ((line-end (match-beginning 0))
                    (line (substring text line-start line-end))
                    (opening (pi-coding-agent--markdown-wrapper-info line))
                    (rest (substring text (1+ line-end))))
               (if opening
                   (let ((parts
                          (pi-coding-agent--project-wrapped-stream-tail rest)))
                     (setq pi-coding-agent--assistant-projection-mode 'wrapped
                           pi-coding-agent--assistant-wrapper-fence opening
                           pi-coding-agent--assistant-projection-pending
                           (cdr parts))
                     (concat (substring text 0 line-start) (car parts)))
                 (setq pi-coding-agent--assistant-projection-mode 'plain
                       pi-coding-agent--assistant-projection-pending "")
                 (string-trim-left text "\n+"))))
            ((or (string-match-p "\\`[ \t]*\\'" partial)
                 (pi-coding-agent--wrapper-prefix-possible-p partial))
             (setq pi-coding-agent--assistant-projection-pending text)
             "")
            (t
             (setq pi-coding-agent--assistant-projection-mode 'plain
                   pi-coding-agent--assistant-projection-pending "")
             (string-trim-left text "\n+")))))))))

(defun pi-coding-agent--remove-final-wrapper-line (text opening)
  "Remove a final wrapper delimiter described by OPENING from TEXT.
Return `(RESULT . CLOSED)' while preserving whitespace outside that line."
  (with-temp-buffer
    (insert text)
    (goto-char (point-max))
    (skip-chars-backward " \t\n")
    (let ((closing-end (line-end-position))
          (closing-start (line-beginning-position)))
      (if (and (> closing-end closing-start)
               (pi-coding-agent--markdown-closing-line-p
                (buffer-substring-no-properties closing-start closing-end)
                opening))
          (let ((suffix-start
                 (if (and (< closing-end (point-max))
                          (eq (char-after closing-end) ?\n))
                     (1+ closing-end)
                   closing-end)))
            (cons
             (concat
              (buffer-substring-no-properties (point-min) closing-start)
              (buffer-substring-no-properties suffix-start (point-max)))
             t))
        (cons text nil)))))

(defun pi-coding-agent--insert-message-fragment (text)
  "Transform and insert assistant TEXT at the streaming marker."
  (unless (string-empty-p text)
    (let ((transformed (pi-coding-agent--transform-delta text))
          (inhibit-read-only t))
      (pi-coding-agent--with-scroll-preservation
        (save-excursion
          (goto-char (marker-position pi-coding-agent--streaming-marker))
          (insert transformed)
          (set-marker pi-coding-agent--streaming-marker (point))))
      (when (string-match-p "|" text)
        (setq pi-coding-agent--streaming-table-candidate t))
      (when (and pi-coding-agent--streaming-table-candidate
                 (string-match-p "\n" text))
        (setq pi-coding-agent--streaming-table-candidate nil)
        (pi-coding-agent--maybe-decorate-streaming-table)))))

(defun pi-coding-agent--insert-markdown-boundary (fence)
  "Insert an invisible parser boundary closing FENCE at the streaming marker."
  (when (and fence pi-coding-agent--streaming-marker)
    (let ((start (marker-position pi-coding-agent--streaming-marker))
          (inhibit-read-only t))
      (save-excursion
        (goto-char start)
        (insert "\n"
                (make-string (plist-get fence :length)
                             (plist-get fence :char))
                "\n")
        (add-text-properties
         start (point)
         '(display ""
           pi-coding-agent-markdown-boundary t
           rear-nonsticky (display pi-coding-agent-markdown-boundary)))
        (set-marker pi-coding-agent--streaming-marker (point))))))

(defun pi-coding-agent--markdown-open-fence (text)
  "Return unmatched opening fence metadata after scanning TEXT."
  (let ((state nil))
    (dolist (line (split-string text "\n"))
      (setq state (pi-coding-agent--markdown-fence-next-state state line)))
    state))

(defun pi-coding-agent--markdown-boundary-string (fence)
  "Return invisible presentation text that closes FENCE."
  (when fence
    (propertize
     (concat "\n"
             (make-string (plist-get fence :length)
                          (plist-get fence :char))
             "\n")
     'display ""
     'pi-coding-agent-markdown-boundary t
     'rear-nonsticky '(display pi-coding-agent-markdown-boundary))))

(defun pi-coding-agent--finish-assistant-text ()
  "Flush pending assistant projection state and isolate an open fence."
  (when (memq pi-coding-agent--assistant-projection-mode
              '(probe plain wrapped))
    (let ((pending
           (if (listp pi-coding-agent--assistant-projection-pending)
               (apply #'concat
                      (nreverse pi-coding-agent--assistant-projection-pending))
             pi-coding-agent--assistant-projection-pending))
          (wrapper-closed nil))
      (when (eq pi-coding-agent--assistant-projection-mode 'probe)
        (setq pending (string-trim-left pending "\n+")))
      (when (eq pi-coding-agent--assistant-projection-mode 'wrapped)
        (let ((result
               (pi-coding-agent--remove-final-wrapper-line
                pending pi-coding-agent--assistant-wrapper-fence)))
          (setq pending (car result)
                wrapper-closed (cdr result))))
      (if (and (eq pi-coding-agent--assistant-projection-mode 'wrapped)
               (not wrapper-closed)
               (markerp pi-coding-agent--assistant-text-start-marker))
          (let ((raw
                 (apply #'concat
                        (nreverse
                         pi-coding-agent--assistant-wrapper-raw-chunks)))
                (start
                 (marker-position
                  pi-coding-agent--assistant-text-start-marker))
                (inhibit-read-only t))
            (delete-region
             start (marker-position pi-coding-agent--streaming-marker))
            (set-marker pi-coding-agent--streaming-marker start)
            (pi-coding-agent--reset-assistant-markdown-state)
            (pi-coding-agent--insert-message-fragment raw))
        (pi-coding-agent--insert-message-fragment pending))
      (pi-coding-agent--finish-markdown-line-state)
      (pi-coding-agent--insert-markdown-boundary
       pi-coding-agent--markdown-fence-state))
    (setq pi-coding-agent--assistant-projection-mode nil
          pi-coding-agent--assistant-projection-pending ""
          pi-coding-agent--assistant-wrapper-fence nil
          pi-coding-agent--assistant-text-seen-input nil
          pi-coding-agent--assistant-wrapper-raw-chunks nil
          pi-coding-agent--markdown-fence-state nil
          pi-coding-agent--markdown-line-buffer nil
          pi-coding-agent--in-code-block nil
          pi-coding-agent--line-parse-state 'line-start)))

(defun pi-coding-agent--display-message-delta (delta &optional canonical-p)
  "Display streaming message DELTA at the streaming marker.
CANONICAL-P means source-order boundary handling already used message evidence.
Transforms ATX headings (outside code blocks) by adding one # level
to keep our setext H1 separators as the top-level document structure.
Modification hooks fire normally so jit-lock marks inserted text for
fontification; tree-sitter re-parses at the C level on each insert."
  (when (and delta pi-coding-agent--streaming-marker)
    (unless canonical-p
      (pi-coding-agent--activity-text-boundary delta t))
    (pi-coding-agent--reading-text delta)
    (let* ((delta (pi-coding-agent--render-safe-string delta))
           ;; Wrapper probing owns blank margins; plain output keeps trimming.
           (delta (if (or pi-coding-agent-normalize-markdown-wrappers
                          pi-coding-agent--assistant-text-seen-input)
                      delta
                    (string-trim-left delta "\n+"))))
      (unless pi-coding-agent--assistant-text-seen-input
        (when (markerp pi-coding-agent--assistant-text-start-marker)
          (set-marker pi-coding-agent--assistant-text-start-marker nil))
        (setq pi-coding-agent--assistant-text-start-marker
              (copy-marker pi-coding-agent--streaming-marker nil)
              pi-coding-agent--assistant-text-seen-input
              (not (string-empty-p delta))))
      (unless pi-coding-agent--assistant-projection-mode
        (setq pi-coding-agent--assistant-projection-mode 'probe))
      (when (memq pi-coding-agent--assistant-projection-mode
                  '(probe wrapped))
        (push delta pi-coding-agent--assistant-wrapper-raw-chunks))
      (let ((projected
             (pi-coding-agent--project-assistant-stream-delta delta)))
        (when (eq pi-coding-agent--assistant-projection-mode 'plain)
          (setq pi-coding-agent--assistant-wrapper-raw-chunks nil))
        (pi-coding-agent--insert-message-fragment projected)
        (unless (string-empty-p projected)
          (pi-coding-agent--reading-text-inserted))))))

(defun pi-coding-agent--thinking-insert-position ()
  "Return insertion position for thinking text.
Prefers `pi-coding-agent--thinking-marker' when available so interleaved
tool headers do not move the thinking insertion point."
  (if (and pi-coding-agent--thinking-marker
           (marker-position pi-coding-agent--thinking-marker))
      (marker-position pi-coding-agent--thinking-marker)
    (marker-position pi-coding-agent--streaming-marker)))

(defun pi-coding-agent--thinking-normalize-text (text)
  "Normalize streaming thinking TEXT for stable markdown rendering.
Removes boundary blank lines and collapses internal blank-line runs to
at most one empty paragraph separator while preserving indentation."
  (let* ((source (or text ""))
         (without-leading-blank-lines
          (replace-regexp-in-string "\\`\\(?:[ \t]*\n\\)+" "" source))
         (without-boundary-blank-lines
          (replace-regexp-in-string "\\(?:\n[ \t]*\\)+\\'" ""
                                    without-leading-blank-lines)))
    (if (string-empty-p without-boundary-blank-lines)
        ""
      (replace-regexp-in-string
       "\n\\(?:[ \t]*\n\\)\\{2,\\}" "\n\n"
       without-boundary-blank-lines))))

(defun pi-coding-agent--thinking-blockquote-text (text)
  "Convert normalized thinking TEXT to markdown blockquote lines."
  (if (string-empty-p text)
      ""
    (concat "> " (replace-regexp-in-string "\n" "\n> " text))))

(defconst pi-coding-agent--activity-live-cue "◌"
  "Single-column cue used for live folded activity rows.")

(defconst pi-coding-agent--activity-tool-indent-columns 4
  "Display columns before a tool name in an expanded activity group.")

(defun pi-coding-agent--activity-row-text
    (cue type content &optional cue-face)
  "Return an activity row from CUE, TYPE marker, and optional CONTENT.
TYPE is passed to `pi-coding-agent--activity-type-marker'.  When a marker is
present, join it to CONTENT with ` · '.  Without a marker, join CUE directly
to CONTENT.  Empty content never leaves trailing whitespace or a separator.
CUE-FACE defaults to `pi-coding-agent-activity-label'."
  (let* ((marker (pi-coding-agent--activity-type-marker type))
         (cue-text
          (propertize cue
                      'font-lock-face
                      (or cue-face 'pi-coding-agent-activity-label)))
         (marker-text
          (and marker
               (propertize marker
                           'font-lock-face
                           'pi-coding-agent-activity-label))))
    (concat
     cue-text
     (when marker-text (concat " " marker-text))
     (when (and content (not (string-empty-p content)))
       (if marker-text
           (concat
            (propertize " · "
                        'font-lock-face
                        'pi-coding-agent-activity-summary)
            content)
         (concat " " content))))))

(declare-function pi-coding-agent--segmented-progress-p "pi-coding-agent-ui")
(declare-function pi-coding-agent--progress-accept-user "pi-coding-agent-ui"
                  (&optional canonical-text local-echo))
(declare-function pi-coding-agent--update-progress "pi-coding-agent-ui"
                  (aggregate &optional running-label))
(declare-function pi-coding-agent--progress-reset "pi-coding-agent-ui")
(declare-function pi-coding-agent--progress-finish "pi-coding-agent-ui" (&optional outcome))
(declare-function pi-coding-agent--progress-resume "pi-coding-agent-ui")

(defun pi-coding-agent--thinking-live-stub ()
  "Return the stable folded live-thinking stub."
  (if (pi-coding-agent--segmented-progress-p)
      (pi-coding-agent--activity-row-text
       "▸" 'thinking
       (propertize "思考记录" 'font-lock-face 'pi-coding-agent-activity-summary))
    (pi-coding-agent--activity-row-text
     pi-coding-agent--activity-live-cue
     'thinking
     (propertize "working"
                 'font-lock-face
                 'pi-coding-agent-activity-running)
     'pi-coding-agent-activity-running)))

(defun pi-coding-agent--thinking-hidden-stub (normalized)
  "Return the collapsed completed-thinking stub for NORMALIZED.
The preview comes from the first non-empty physical line and is truncated to
the shared display-column budget, so single-line thinking previews too."
  (let* ((line (pi-coding-agent--first-nonempty-line normalized))
         (content
          (and line
               (propertize line
                           'font-lock-face
                           'pi-coding-agent-activity-summary)))
         (text (pi-coding-agent--activity-row-text
                "▸" 'thinking content)))
    (pi-coding-agent--single-line-preview text)))

(defun pi-coding-agent--propertize-live-thinking (rendered display)
  "Return RENDERED tagged as the current live thinking block.
DISPLAY is either `hidden' for the stable folded stub or `visible' for the
user-expanded live block."
  (let ((text (copy-sequence rendered)))
    (add-text-properties
     0 (length text)
     `(pi-coding-agent-thinking-live t
       pi-coding-agent-thinking-live-display ,display
       help-echo "TAB: toggle live thinking")
     text)
    text))

(defun pi-coding-agent--live-thinking-rendered-text (&optional expanded)
  "Return the current live thinking projection.
When EXPANDED is nil, return the stable one-line working stub.  When EXPANDED
is non-nil, render the raw thinking collected so far as a blockquote."
  (pi-coding-agent--propertize-live-thinking
   (if expanded
       (let ((normalized
              (pi-coding-agent--thinking-normalize-text
               (pi-coding-agent--thinking-stream-raw-content))))
         (concat (pi-coding-agent--activity-row-text
                  "▾" 'thinking nil 'pi-coding-agent-activity-running)
                 "\n"
                 (if (string-empty-p normalized)
                     "> "
                   (pi-coding-agent--thinking-blockquote-text normalized))))
     (pi-coding-agent--thinking-live-stub))
   (if expanded 'visible 'hidden)))

(defun pi-coding-agent--next-thinking-block-order ()
  "Return the next monotonically increasing completed-thinking block order."
  (let ((order (or pi-coding-agent--thinking-block-order-counter 0)))
    (setq pi-coding-agent--thinking-block-order-counter (1+ order))
    order))

(defun pi-coding-agent--propertize-completed-thinking
    (rendered order normalized display)
  "Return RENDERED tagged as completed thinking block metadata.
ORDER identifies the logical block across rerenders.  NORMALIZED stores the
canonical completed thinking text, and DISPLAY records whether this block is
currently shown as `visible' or `hidden'."
  (propertize rendered
              'pi-coding-agent-thinking-block order
              'pi-coding-agent-thinking-normalized normalized
              'pi-coding-agent-thinking-block-display display
              'help-echo "TAB: toggle completed thinking"))

(defun pi-coding-agent--apply-completed-thinking-properties
    (start end order normalized display)
  "Tag START..END as completed thinking metadata.
ORDER identifies the block, NORMALIZED stores its canonical text, and DISPLAY
records whether it is currently shown as `visible' or `hidden'."
  (when (< start end)
    (add-text-properties
     start end
     `(pi-coding-agent-thinking-block ,order
       pi-coding-agent-thinking-normalized ,normalized
       pi-coding-agent-thinking-block-display ,display
       help-echo "TAB: toggle completed thinking"))))

(defun pi-coding-agent--apply-rendered-face-properties (rendered start end)
  "Copy RENDERED face intervals onto the equal text in START..END.
Only `face' and `font-lock-face' are copied; completed-thinking metadata is
owned by `pi-coding-agent--apply-completed-thinking-properties'."
  (when (and (= (length rendered) (- end start))
             (< start end))
    (remove-text-properties start end '(face nil font-lock-face nil))
    (let ((source 0)
          (limit (length rendered)))
      (while (< source limit)
        (let* ((next (next-property-change source rendered limit))
               (face (get-text-property source 'face rendered))
               (font-lock-face
                (get-text-property source 'font-lock-face rendered))
               properties)
          (when face
            (setq properties (list 'face face)))
          (when font-lock-face
            (setq properties
                  (append properties
                          (list 'font-lock-face font-lock-face))))
          (when properties
            (add-text-properties
             (+ start source) (+ start next) properties))
          (setq source next))))))

(defun pi-coding-agent--thinking-block-probe-pos (pos)
  "Return a position inside the completed-thinking block at POS, or nil.
Checks POS and the preceding character so point on a block boundary can still
resolve to the completed thinking block the user was inspecting."
  (when (> (point-max) (point-min))
    (let ((probe (cond ((<= pos (point-min)) (point-min))
                       ((>= pos (point-max)) (max (point-min)
                                                  (1- (point-max))))
                       (t pos))))
      (cond
       ((get-text-property probe 'pi-coding-agent-thinking-block) probe)
       ((and (> probe (point-min))
             (get-text-property (1- probe)
                                'pi-coding-agent-thinking-block))
        (1- probe))))))

(defun pi-coding-agent--thinking-block-at-pos (pos)
  "Return completed-thinking block order at POS, or nil."
  (when-let* ((probe (pi-coding-agent--thinking-block-probe-pos pos)))
    (get-text-property probe 'pi-coding-agent-thinking-block)))

(defun pi-coding-agent--live-thinking-probe-pos (pos)
  "Return a position inside the live thinking block at POS, or nil."
  (when (> (point-max) (point-min))
    (let ((probe (cond ((<= pos (point-min)) (point-min))
                       ((>= pos (point-max)) (max (point-min)
                                                  (1- (point-max))))
                       (t pos))))
      (cond
       ((get-text-property probe 'pi-coding-agent-thinking-live) probe)
       ((and (> probe (point-min))
             (get-text-property (1- probe)
                                'pi-coding-agent-thinking-live))
        (1- probe))))))

(defun pi-coding-agent--live-thinking-at-point-p ()
  "Return non-nil when point is inside the current live thinking block."
  (and (markerp pi-coding-agent--thinking-start-marker)
       (marker-position pi-coding-agent--thinking-start-marker)
       (markerp pi-coding-agent--thinking-marker)
       (marker-position pi-coding-agent--thinking-marker)
       (pi-coding-agent--live-thinking-probe-pos (point))))

(defun pi-coding-agent--thinking-block-start (block-order)
  "Return the start position of completed thinking BLOCK-ORDER, or nil."
  (when block-order
    (text-property-any (point-min) (point-max)
                       'pi-coding-agent-thinking-block block-order)))

(defun pi-coding-agent--thinking-block-bounds-from-probe (probe)
  "Return completed-thinking bounds around PROBE, or nil.
PROBE must already be inside a completed-thinking block."
  (when (get-text-property probe 'pi-coding-agent-thinking-block)
    (cons (or (previous-single-property-change
               (1+ probe)
               'pi-coding-agent-thinking-block
               nil
               (point-min))
              (point-min))
          (or (next-single-property-change
               probe
               'pi-coding-agent-thinking-block
               nil
               (point-max))
              (point-max)))))

(defun pi-coding-agent--thinking-block-bounds-at-pos (pos)
  "Return bounds of the completed-thinking block at POS, or nil."
  (when-let* ((probe (pi-coding-agent--thinking-block-probe-pos pos)))
    (pi-coding-agent--thinking-block-bounds-from-probe probe)))

(defun pi-coding-agent--thinking-block-metadata-at-pos (pos)
  "Return completed-thinking block metadata at POS, or nil."
  (when-let* ((probe (pi-coding-agent--thinking-block-probe-pos pos))
              (bounds (pi-coding-agent--thinking-block-bounds-from-probe probe))
              (normalized (get-text-property probe
                                             'pi-coding-agent-thinking-normalized)))
    (list :order (get-text-property probe 'pi-coding-agent-thinking-block)
          :display (or (get-text-property probe
                                          'pi-coding-agent-thinking-block-display)
                       'visible)
          :normalized normalized
          :start (car bounds)
          :end (cdr bounds))))

(defun pi-coding-agent--replace-thinking-region (rendered)
  "Replace the active thinking region with RENDERED text.
RENDERED should already be the markdown to insert, or an empty string to remove
an empty placeholder block.  Returns non-nil when the resulting region is
non-empty."
  (when (and (markerp pi-coding-agent--thinking-start-marker)
             (markerp pi-coding-agent--thinking-marker)
             (marker-position pi-coding-agent--thinking-start-marker)
             (marker-position pi-coding-agent--thinking-marker))
    (let* ((start (marker-position pi-coding-agent--thinking-start-marker))
           (end (marker-position pi-coding-agent--thinking-marker))
           (text (or rendered ""))
           (plain-text (substring-no-properties text))
           (order (and (> (length text) 0)
                       (get-text-property 0 'pi-coding-agent-thinking-block text)))
           (normalized (and order
                            (get-text-property 0
                                               'pi-coding-agent-thinking-normalized
                                               text)))
           (display (and order
                         (get-text-property 0
                                            'pi-coding-agent-thinking-block-display
                                            text))))
      (when (<= start end)
        (let ((existing (buffer-substring-no-properties start end)))
          (if (equal existing plain-text)
              (progn
                (when order
                  (pi-coding-agent--apply-completed-thinking-properties
                   start end order normalized display))
                (pi-coding-agent--apply-rendered-face-properties
                 text start end))
            (goto-char start)
            (delete-region start end)
            (insert text)
            (set-marker pi-coding-agent--thinking-marker (point))))
        (not (string-empty-p text))))))

(defun pi-coding-agent--replace-live-thinking-region (rendered)
  "Replace the active live thinking region with RENDERED."
  (when (and (markerp pi-coding-agent--thinking-start-marker)
             (markerp pi-coding-agent--thinking-marker)
             (marker-position pi-coding-agent--thinking-start-marker)
             (marker-position pi-coding-agent--thinking-marker))
    (let ((start (marker-position pi-coding-agent--thinking-start-marker))
          (end (marker-position pi-coding-agent--thinking-marker))
          (text (or rendered ""))
          (inhibit-read-only t))
      (when (<= start end)
        (goto-char start)
        (delete-region start end)
        (insert text)
        (set-marker pi-coding-agent--thinking-start-marker start)
        (set-marker pi-coding-agent--thinking-marker (point))
        (not (string-empty-p text))))))

(defun pi-coding-agent--thinking-pending-string ()
  "Materialize and clear pending thinking whitespace."
  (prog1
      (if pi-coding-agent--thinking-pending-chars
          (concat (vconcat
                   (nreverse pi-coding-agent--thinking-pending-chars)))
        "")
    (setq pi-coding-agent--thinking-pending-chars nil)))

(defun pi-coding-agent--thinking-normalize-internal-space (space)
  "Normalize pending internal thinking SPACE before new content."
  (let ((newline-count (cl-count ?\n space)))
    (if (<= newline-count 2)
        space
      (let ((first (string-match "\n" space))
            (last (cl-position ?\n space :from-end t)))
        (concat (substring space 0 first)
                "\n\n"
                (substring space (1+ last)))))))

(defun pi-coding-agent--thinking-stream-transform-delta (delta)
  "Return the normalized blockquote fragment produced by thinking DELTA.
Only DELTA and bounded whitespace state are processed; earlier thinking text is
never rescanned."
  (let (pieces)
    (dolist (char (string-to-list delta))
      (if (memq char '(?\s ?\t ?\n))
          (push char pi-coding-agent--thinking-pending-chars)
        (let ((space (pi-coding-agent--thinking-pending-string)))
          (unless pi-coding-agent--thinking-stream-started
            ;; Complete leading blank lines are boundary whitespace.  Keep
            ;; indentation on the first meaningful line.
            (when-let* ((last-newline
                         (cl-position ?\n space :from-end t)))
              (setq space (substring space (1+ last-newline))))
            (setq pi-coding-agent--thinking-stream-started t))
          (unless (string-empty-p space)
            (push (pi-coding-agent--thinking-normalize-internal-space space)
                  pieces))
          (push (char-to-string char) pieces))))
    ;; The thinking block already owns its initial "> " prefix.  Only line
    ;; breaks introduced by this fragment need a new blockquote prefix.
    (replace-regexp-in-string
     "\n" "\n> " (mapconcat #'identity (nreverse pieces) "") t t)))

(defun pi-coding-agent--thinking-stream-raw-content ()
  "Return streamed raw thinking content with one linear materialization."
  (mapconcat #'identity
             (nreverse pi-coding-agent--thinking-raw-chunks)
             ""))

(defun pi-coding-agent--ensure-blank-line-separator ()
  "Ensure exactly one blank line separator at point.
Normalizes any existing newline run to two newlines."
  (let ((start (point))
        (scan (point))
        (newline-count 0))
    (while (eq (char-after scan) ?\n)
      (setq newline-count (1+ newline-count))
      (setq scan (1+ scan)))
    (cond
     ((< newline-count 2)
      (insert (make-string (- 2 newline-count) ?\n)))
     ((> newline-count 2)
      (delete-region (+ start 2) (+ start newline-count))))))

(defun pi-coding-agent--preceding-hidden-line-p ()
  "Return non-nil when the text before point is hidden transcript structure.
Hidden turn headings and hidden tool activity contribute no visible line, so a
paragraph gap before the next block would show up as a stray blank line."
  (let ((probe (1- (point))))
    (and (> probe (point-min))
         (or (and (get-text-property
                   probe pi-coding-agent--tool-activity-region-property)
                  (pi-coding-agent--tool-activity-hidden-p probe))
             (and (get-text-property probe 'pi-coding-agent-cold-tool-block)
                  (pi-coding-agent--tool-activity-hidden-p probe))
             (and (get-text-property probe pi-coding-agent--hidden-turn-structure-property)
                  (invisible-p (get-text-property probe 'invisible)))))))

(defun pi-coding-agent--ensure-blank-line-before-block ()
  "Ensure point is on a fresh line with a blank line above.
Used before inserting a new block (thinking, tool) so it is visually
separated from preceding content.  A preceding hidden tool block already
has no visible line, so it does not get a second gap."
  (if (pi-coding-agent--preceding-hidden-line-p)
      (unless (bolp) (insert "\n"))
    (unless (bolp)
      (insert "\n"))
    (unless (save-excursion
              (forward-line -1)
              (looking-at-p "^$"))
      (insert "\n"))))

(defun pi-coding-agent--reset-thinking-state ()
  "Detach and clear all thinking-stream state for the current turn."
  (when (markerp pi-coding-agent--thinking-marker)
    (set-marker pi-coding-agent--thinking-marker nil))
  (when (markerp pi-coding-agent--thinking-start-marker)
    (set-marker pi-coding-agent--thinking-start-marker nil))
  (setq pi-coding-agent--thinking-marker nil
        pi-coding-agent--thinking-start-marker nil
        pi-coding-agent--thinking-raw nil
        pi-coding-agent--thinking-raw-chunks nil
        pi-coding-agent--thinking-pending-chars nil
        pi-coding-agent--thinking-stream-started nil
        pi-coding-agent--thinking-live-expanded nil))

(defmacro pi-coding-agent--with-window-rewrite-preservation (&rest body)
  "Execute BODY as a whole-buffer viewport replacement transaction."
  (declare (indent 0) (debug t))
  `(let ((old-point-max (point-max))
         result)
     (pi-coding-agent--with-viewport-transaction
       (setq result (progn ,@body))
       (pi-coding-agent--viewport-register-replacement
        (point-min)
        old-point-max
        (- (point-max) old-point-max)))
     result))

(defun pi-coding-agent--display-thinking-start ()
  "Start a thinking fragment using the configured presentation."
  (if (pi-coding-agent--reading-grouped-p)
      (setq pi-coding-agent--reading-chunks nil
            pi-coding-agent--in-thinking-block t)
    (pi-coding-agent--display-thinking-block-start)))

(defun pi-coding-agent--display-thinking-delta (delta)
  "Project thinking DELTA using the configured presentation."
  (if (pi-coding-agent--reading-grouped-p)
      (pi-coding-agent--reading-thought-delta (or delta ""))
    (pi-coding-agent--display-thinking-block-delta delta)))

(defun pi-coding-agent--display-thinking-end (content)
  "Complete thinking CONTENT using the configured presentation."
  (if (pi-coding-agent--reading-grouped-p)
      (progn
        (pi-coding-agent--reading-thought-end content)
        (setq pi-coding-agent--in-thinking-block nil))
    (pi-coding-agent--display-thinking-block-end content)))

(defun pi-coding-agent--display-thinking-block-start ()
  "Insert the stable live thinking stub."
  (when pi-coding-agent--streaming-marker
    (setq pi-coding-agent--in-thinking-block t)
    (let ((inhibit-read-only t))
      (pi-coding-agent--with-scroll-preservation
        (save-excursion
          (goto-char (marker-position pi-coding-agent--streaming-marker))
          ;; No separator needed when this is the first content in the message.
          (when (and pi-coding-agent--message-start-marker
                     (> (point)
                        (marker-position pi-coding-agent--message-start-marker)))
            (pi-coding-agent--ensure-blank-line-before-block))
          ;; Track thinking insertion separately so it stays anchored even if
          ;; other block types (tool headers) interleave in the same message.
          ;; Keep insertion-type nil so inserts at this exact point happen
          ;; after the marker (we then advance it explicitly per delta).
          (pi-coding-agent--reset-thinking-state)
          (let ((start (point)))
            (setq pi-coding-agent--thinking-live-expanded nil)
            (insert (pi-coding-agent--live-thinking-rendered-text nil))
            (setq pi-coding-agent--thinking-start-marker
                  (copy-marker start nil))
            (setq pi-coding-agent--thinking-marker
                  (copy-marker (point) nil))))))))

(defun pi-coding-agent--display-thinking-block-delta (delta)
  "Display streaming thinking DELTA in the current thinking block.
Normalizes boundary and paragraph whitespace while streaming."
  (when (and delta pi-coding-agent--streaming-marker)
    (let ((delta (pi-coding-agent--render-safe-string delta))
          (inhibit-read-only t))
      (unless (and pi-coding-agent--thinking-start-marker
                   pi-coding-agent--thinking-marker
                   (marker-position pi-coding-agent--thinking-start-marker)
                   (marker-position pi-coding-agent--thinking-marker))
        (pi-coding-agent--display-thinking-start))
      (if (and pi-coding-agent--thinking-start-marker
               pi-coding-agent--thinking-marker)
          (let ((fragment
                 (progn
                   (push delta pi-coding-agent--thinking-raw-chunks)
                   (pi-coding-agent--thinking-stream-transform-delta delta))))
            (when (and pi-coding-agent--thinking-live-expanded
                       (not (string-empty-p fragment)))
              (pi-coding-agent--with-scroll-preservation
                (save-excursion
                  (goto-char
                   (marker-position pi-coding-agent--thinking-marker))
                  (insert fragment)
                  (set-marker pi-coding-agent--thinking-marker (point))))))
        ;; Fallback for malformed event streams that skip thinking_start.
        (let ((transformed (replace-regexp-in-string "\n" "\n> " delta)))
          (pi-coding-agent--with-scroll-preservation
            (save-excursion
              (goto-char (pi-coding-agent--thinking-insert-position))
              (insert transformed)
              (when pi-coding-agent--thinking-marker
                (set-marker pi-coding-agent--thinking-marker (point))))))))))

(defun pi-coding-agent--display-thinking-block-end (content)
  "End thinking block (blockquote).
Non-empty string CONTENT is authoritative; otherwise streamed chunks are used."
  (when pi-coding-agent--streaming-marker
    (let* ((old-point-max (point-max))
           (rewrite-start (and (markerp pi-coding-agent--thinking-start-marker)
                               (marker-position pi-coding-agent--thinking-start-marker)))
           (rewrite-end (and (markerp pi-coding-agent--thinking-marker)
                             (marker-position pi-coding-agent--thinking-marker))))
      (pi-coding-agent--with-viewport-transaction
        (setq pi-coding-agent--in-thinking-block nil)
        (let ((inhibit-read-only t))
          (pi-coding-agent--with-scroll-preservation
            (save-excursion
              (if (and pi-coding-agent--thinking-start-marker
                       pi-coding-agent--thinking-marker)
                  (let ((raw
                         (if (and (stringp content)
                                  (not (string-empty-p content)))
                             content
                           (pi-coding-agent--thinking-stream-raw-content))))
                    (when (pi-coding-agent--replace-thinking-region
                           (pi-coding-agent--completed-thinking-rendered-text
                            raw))
                      (goto-char (pi-coding-agent--thinking-insert-position))
                      (pi-coding-agent--ensure-blank-line-separator)))
                ;; Fallback for malformed event streams that skip thinking_start.
                        (goto-char (pi-coding-agent--thinking-insert-position))
                (pi-coding-agent--ensure-blank-line-separator))
              (pi-coding-agent--reset-thinking-state))))
        (when (and rewrite-start rewrite-end)
          (pi-coding-agent--viewport-register-replacement
           rewrite-start
           rewrite-end
           (- (point-max) old-point-max)
           rewrite-start))))))

(defconst pi-coding-agent--followup-drain-delay 0.05
  "Seconds to wait after agent_end before draining local follow-ups.
Pi may emit post-run compaction or retry events immediately after agent_end;
this short delay lets those events claim ordering before Emacs sends a local
follow-up as a fresh prompt.")

(defun pi-coding-agent--cancel-followup-drain-timer ()
  "Cancel any pending local follow-up queue drain timer."
  (when (timerp pi-coding-agent--followup-drain-timer)
    (cancel-timer pi-coding-agent--followup-drain-timer))
  (setq pi-coding-agent--followup-drain-timer nil))

(defun pi-coding-agent--ready-to-drain-followups-p ()
  "Return non-nil when a queued follow-up may become the next prompt."
  (and pi-coding-agent--followup-queue
       (eq pi-coding-agent--status 'idle)
       (not (pi-coding-agent--session-transition-active-p))
       (not (pi-coding-agent--prompt-start-wait-active-p))
       (null pi-coding-agent--local-user-message)))

(defun pi-coding-agent--drain-followup-queue-if-idle (buffer)
  "Drain BUFFER's follow-up queue only if the session is still idle."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq pi-coding-agent--followup-drain-timer nil)
      (when (pi-coding-agent--ready-to-drain-followups-p)
        (pi-coding-agent--process-followup-queue)))))

(defun pi-coding-agent--schedule-followup-queue-processing ()
  "Schedule local follow-up queue processing after post-run events settle."
  (when (pi-coding-agent--ready-to-drain-followups-p)
    (pi-coding-agent--cancel-followup-drain-timer)
    (setq pi-coding-agent--followup-drain-timer
          (run-at-time pi-coding-agent--followup-drain-delay nil
                       #'pi-coding-agent--drain-followup-queue-if-idle
                       (current-buffer)))))

(defun pi-coding-agent--display-agent-end-1 ()
  "Implement final agent-turn projection inside a viewport transaction."
  (pi-coding-agent--finish-assistant-text)
  (pi-coding-agent--reading-finish pi-coding-agent--aborted)
  ;; Reset per-turn state for clean next turn.
  (setq pi-coding-agent--local-user-message nil)
  (setq pi-coding-agent--in-thinking-block nil)
  (pi-coding-agent--reset-thinking-state)
  (let ((was-aborted pi-coding-agent--aborted))
    (let ((inhibit-read-only t))
      (pi-coding-agent--finalize-live-tool-blocks 'pi-coding-agent-tool-block-error)
      (pi-coding-agent--activity-finalize-live-turn)
      (when pi-coding-agent--tool-args-cache
        (clrhash pi-coding-agent--tool-args-cache))
      ;; Abort stops Pi-owned work, but local follow-ups were never accepted
      ;; by Pi and must remain editable.  This is idempotent once the queue
      ;; has transferred to the input buffer.
      (when pi-coding-agent--aborted
        (when pi-coding-agent--transient-tool-pairs
          (clrhash pi-coding-agent--transient-tool-pairs))
        (pi-coding-agent--cleanup-tool-detail-buffers)
        (pi-coding-agent--with-scroll-preservation
          (save-excursion
            (goto-char (point-max))
            ;; Remove trailing whitespace before adding indicator
            (skip-chars-backward " \t\n")
            (delete-region (point) (point-max))
            (insert "\n\n" (propertize "[Aborted]" 'face 'error) "\n")))
        (pi-coding-agent--set-aborted nil)
        (unless (pi-coding-agent--restore-followup-queue-to-input)
          (message "Pi: Follow-up recovery is pending because the input buffer is unavailable")))
      (pi-coding-agent--with-scroll-preservation
        (save-excursion
          (goto-char (point-max))
          (skip-chars-backward "\n")
          (delete-region (point) (point-max))
          (insert "\n"))))
    (pi-coding-agent--set-activity-phase
     (if (eq pi-coding-agent--status 'sending) "thinking" "idle"))
    (pi-coding-agent--refresh-header)
    ;; Give immediate post-run compaction/retry events a chance to arrive before
    ;; turning a local follow-up into a new independent prompt.
    (unless was-aborted
      (pi-coding-agent--schedule-followup-queue-processing))))

(defun pi-coding-agent--display-agent-end ()
  "Finalize agent turn: normalize whitespace, handle abort, schedule queue."
  (pi-coding-agent--with-viewport-transaction
    (pi-coding-agent--display-agent-end-1)))

(defun pi-coding-agent--dispatch-builtin-command (text)
  "Try to dispatch TEXT as a built-in slash command.
Returns non-nil if TEXT matched a built-in command and was handled."
  (when (string-prefix-p "/" text)
    (let* ((without-slash (substring text 1))
           (words (split-string without-slash))
           (cmd-name (car words))
           (entry (assoc cmd-name pi-coding-agent--builtin-commands)))
      (when entry
        (let ((handler (plist-get (cdr entry) :handler))
              (args-spec (plist-get (cdr entry) :args))
              (arg-str (let ((rest (string-trim
                                    (substring without-slash (length cmd-name)))))
                         (and (not (string-empty-p rest)) rest))))
          (pcase args-spec
            ('optional (funcall handler arg-str))
            ('required (if arg-str
                          (funcall handler arg-str)
                        (call-interactively handler)))
            (_ (funcall handler)))
          t)))))

(defun pi-coding-agent--prepare-and-send (message &optional queued)
  "Prepare chat buffer state and send MESSAGE to pi.
Built-in slash commands are dispatched locally via the dispatch table.
Other slash commands (extensions, skills, prompts) are sent to pi without
local transcript display.  Regular text is displayed after prompt preflight
accepts it.
When QUEUED is non-nil, MESSAGE is the oldest local follow-up and is removed
from the queue only after prompt preflight succeeds.
Must be called with chat buffer current.  Pi events own streaming/idle turn
transitions; prompt submission marks the local pre-event window as busy."
  (pi-coding-agent--invalidate-history-loads)
  (let* ((queued-message message)
         (text (pi-coding-agent--message-text message))
         (images (pi-coding-agent--message-images message))
         transcript)
    (when (and images (null (plist-get message :rpc-images)))
      (condition-case error-data
          (setq message
                (if (buffer-live-p pi-coding-agent--input-buffer)
                    (with-current-buffer pi-coding-agent--input-buffer
                      (pi-coding-agent--prepare-image-envelope-for-rpc message))
                  (user-error "Pi: Image message has no recovery input buffer")))
        (user-error
         (when queued
           (pi-coding-agent--restore-followup-queue-to-input))
         (message "%s" (error-message-string error-data))
         (setq message nil))))
    (when message
      (setq transcript (pi-coding-agent--message-transcript-text message)))
    (cond
   ((null message))
   ;; Built-in slash commands are interactive client actions, not durable queued
   ;; prompts.  Busy input refuses new ones; this guard keeps stale queued items
   ;; from running later out of context.
   ((and images (pi-coding-agent--builtin-command-text-p text))
    (if queued
        (pi-coding-agent--restore-followup-queue-to-input)
      (pi-coding-agent--restore-input-text message))
    (message "Pi: Local /%s commands cannot include images"
             (pi-coding-agent--builtin-command-name text)))
   ((and queued (pi-coding-agent--builtin-command-text-p text))
    (pi-coding-agent--restore-followup-queue-to-input)
    (message "Pi: Cannot run queued /%s command automatically"
             (pi-coding-agent--builtin-command-name text)))
   ;; Built-in slash commands: dispatch locally.
   ((pi-coding-agent--dispatch-builtin-command text))
   ;; Other slash commands: don't display locally, send to pi.
   ((string-prefix-p "/" text)
    (pi-coding-agent--send-prompt
     message
     (when queued
       (lambda () (pi-coding-agent--drop-followup queued-message)))
     (if queued
         #'pi-coding-agent--restore-followup-queue-to-input
       (lambda () (pi-coding-agent--restore-input-text message)))
     #'pi-coding-agent--schedule-followup-queue-processing))
   ;; Regular text is displayed only after prompt preflight accepts it.  That
   ;; keeps rejected prompts out of the transcript and lets us restore them to
   ;; the input buffer for user recovery.
   (queued
    (pi-coding-agent--send-prompt
     message
     (lambda ()
       (when (pi-coding-agent--drop-followup queued-message)
         (pi-coding-agent--display-user-message transcript (current-time))
         (setq pi-coding-agent--local-user-message text)
         (setq pi-coding-agent--assistant-header-shown nil)))
     #'pi-coding-agent--restore-followup-queue-to-input
     #'pi-coding-agent--schedule-followup-queue-processing))
   (t
    (pi-coding-agent--send-prompt
     message
     (lambda ()
       (pi-coding-agent--display-user-message transcript (current-time))
       (setq pi-coding-agent--local-user-message text)
       (setq pi-coding-agent--assistant-header-shown nil))
     (lambda () (pi-coding-agent--restore-input-text message))
     #'pi-coding-agent--schedule-followup-queue-processing)))))

(defun pi-coding-agent--process-followup-queue ()
  "Send the oldest follow-up only when it is safe to become the next prompt.
Messages are processed in FIFO order and dropped only after preflight accepts
them."
  (when (pi-coding-agent--ready-to-drain-followups-p)
    (when-let* ((message (pi-coding-agent--peek-followup)))
      (pi-coding-agent--prepare-and-send message 'queued))))

(defun pi-coding-agent--display-compaction-failure (error-message)
  "Display failed compaction ERROR-MESSAGE without changing the queue."
  (let ((error-text (or (pi-coding-agent--normalize-string-or-null error-message)
                        "unknown error")))
    (pi-coding-agent--display-error (format "Compaction failed: %s" error-text))
    (message "Pi: Compaction failed: %s" error-text)))

(defun pi-coding-agent--post-compaction-activity-phase ()
  "Return activity phase after a compaction_end event."
  (if (or (eq pi-coding-agent--status 'sending)
          (pi-coding-agent--prompt-start-wait-active-p))
      "thinking"
    "idle"))

(defun pi-coding-agent--handle-compaction-end-event (event)
  "Display canonical compaction_end EVENT and manage follow-up queues.
Status transitions are handled by `pi-coding-agent--update-state-from-event'."
  (let ((result (pi-coding-agent--compaction-result-from-event event)))
    (cond
     ((pi-coding-agent--normalize-boolean (plist-get event :aborted))
      (pi-coding-agent--set-activity-phase
       (pi-coding-agent--post-compaction-activity-phase))
      (message "Pi: Compaction cancelled")
      (unless (pi-coding-agent--restore-followup-queue-to-input)
        (message "Pi: Follow-up recovery is pending because the input buffer is unavailable")))
     (result
      (pi-coding-agent--handle-compaction-success
       (plist-get result :tokensBefore)
       (plist-get result :summary)
       (pi-coding-agent--ms-to-time (plist-get result :timestamp)))
      (if (eq pi-coding-agent--status 'sending)
          (progn
            ;; Pi is either retrying automatically or resuming a prompt whose
            ;; preflight compacted first.  Keep local follow-ups behind that
            ;; Pi-owned work.
            (pi-coding-agent--set-activity-phase "thinking"))
        (pi-coding-agent--set-activity-phase "idle")
        (pi-coding-agent--schedule-followup-queue-processing)))
     (t
      (pi-coding-agent--set-activity-phase
       (pi-coding-agent--post-compaction-activity-phase))
      (pi-coding-agent--display-compaction-failure
       (plist-get event :errorMessage))
      ;; During prompt preflight, Pi reports compaction failure before the
      ;; prompt RPC failure that owns the original prompt text.  Restore local
      ;; follow-ups now; the prompt callback clears the wait and restores the
      ;; direct prompt if Pi rejects it.
      (pi-coding-agent--restore-followup-queue-to-input)))))

(defun pi-coding-agent--display-retry-start (event)
  "Display retry notice from auto_retry_start EVENT.
Shows attempt number, delay, and raw error message."
  (when pi-coding-agent--transient-tool-pairs
    (clrhash pi-coding-agent--transient-tool-pairs))
  (pi-coding-agent--cleanup-tool-detail-buffers)
  (let* ((attempt (plist-get event :attempt))
         (max-attempts (plist-get event :maxAttempts))
         (delay-ms (plist-get event :delayMs))
         (error-msg (or (plist-get event :errorMessage) "transient error"))
         (delay-sec (/ (or delay-ms 0) 1000.0))
         (notice (format "⟳ Retry %d/%d in %.0fs — %s"
                         (or attempt 1)
                         (or max-attempts 3)
                         delay-sec
                         error-msg)))
    (pi-coding-agent--append-to-chat
     (concat (propertize notice 'face 'pi-coding-agent-retry-notice) "\n"))))

(defun pi-coding-agent--display-retry-end (event)
  "Display retry result from auto_retry_end EVENT.
Shows success or final failure with raw error."
  (let* ((success (plist-get event :success))
         (attempt (plist-get event :attempt))
         (final-error (or (plist-get event :finalError) "unknown error")))
    (if (eq success t)
        (pi-coding-agent--append-to-chat
         (concat (propertize (format "✓ Retry succeeded on attempt %d"
                                     (or attempt 1))
                             'face 'pi-coding-agent-retry-notice)
                 "\n\n"))
      ;; Final failure
      (pi-coding-agent--append-to-chat
       (concat (propertize (format "✗ Retry failed after %d attempts — %s"
                                   (or attempt 1)
                                   final-error)
                           'face 'pi-coding-agent-error-notice)
               "\n\n")))))

(defun pi-coding-agent--display-error (error-msg)
  "Display ERROR-MSG from the server."
  (pi-coding-agent--append-to-chat
   (concat "\n" (propertize (format "[Error: %s]" (or error-msg "unknown"))
                            'face 'pi-coding-agent-error-notice)
           "\n")))

(defconst pi-coding-agent--startup-env-node-hint
  (concat "Probable cause: Pi's Node launcher cannot see `node`.\n\n"
          "Emacs found the configured Pi launcher, but it uses `/usr/bin/env node`, "
          "which searches the subprocess PATH, not only Emacs `exec-path`. "
          "Put Node's bin directory on the PATH seen by Emacs-created "
          "processes, or set `pi-coding-agent-executable` to a wrapper "
          "that does.")
  "Hint shown when Pi's Node launcher cannot find node at startup.")

(defun pi-coding-agent--startup-env-node-error-p (exit-code stderr)
  "Return non-nil when EXIT-CODE and STDERR look like env failing to find node."
  (and (equal exit-code 127)
       (stringp stderr)
       (let ((case-fold-search nil))
         (catch 'found
           (dolist (line (split-string stderr "[\r\n]+" t))
             (when (and (string-match-p "\\(?:\\`\\|/\\)env:" line)
                        (string-match-p
                         "\\(?:\\`\\|[^[:alnum:]_]\\)node\\(?:[^[:alnum:]_]\\|\\'\\)"
                         line))
               (throw 'found t)))))))

(defun pi-coding-agent--format-process-error
    (heading error-msg &optional stderr detail)
  "Format process error HEADING and ERROR-MSG.
Include optional STDERR in a text fence and optional DETAIL before it."
  (let ((stderr (and (stringp stderr)
                     (not (string-empty-p stderr))
                     stderr)))
    (concat "\n"
            (propertize heading 'face 'pi-coding-agent-error-notice)
            "\n\n"
            (or error-msg "unknown error")
            (when detail (concat "\n\n" detail))
            (when stderr
              (concat "\n\n"
                      (propertize "stderr:"
                                  'face 'pi-coding-agent-retry-notice)
                      "\n```text\n"
                      stderr
                      (unless (string-suffix-p "\n" stderr) "\n")
                      "```\n")))))

(defun pi-coding-agent--display-startup-error (error-msg &optional stderr exit-code)
  "Display a pi startup ERROR-MSG, optional STDERR, and EXIT-CODE."
  (pi-coding-agent--append-to-chat
   (concat (pi-coding-agent--format-process-error
            "✗ pi failed to start" error-msg stderr)
           (when (pi-coding-agent--startup-env-node-error-p exit-code stderr)
             (concat "\n" pi-coding-agent--startup-env-node-hint "\n")))))

(defun pi-coding-agent--display-process-exit-error
    (error-msg &optional stderr exit-code)
  "Display a pi process exit ERROR-MSG, optional STDERR, and EXIT-CODE."
  (pi-coding-agent--append-to-chat
   (pi-coding-agent--format-process-error
    "✗ pi process exited" error-msg stderr
    (when exit-code
      (format "Exit code: %s" exit-code)))))

(defun pi-coding-agent--display-extension-error (event)
  "Display extension error from extension_error EVENT."
  (let* ((extension-path (plist-get event :extensionPath))
         (extension-event (plist-get event :event))
         (error-msg (plist-get event :error))
         (extension-name (if extension-path (file-name-nondirectory extension-path) "unknown")))
    (pi-coding-agent--append-to-chat
     (concat "\n"
             (propertize (format "[Extension error in %s (%s): %s]"
                                 extension-name
                                 (or extension-event "unknown")
                                 (or error-msg "unknown error"))
                         'face 'pi-coding-agent-error-notice)
             "\n"))))

(defun pi-coding-agent--extension-ui-notify (event)
  "Handle notify method from EVENT."
  (let ((msg (plist-get event :message))
        (notify-type (plist-get event :notifyType)))
    (message "Pi: %s%s"
             (pcase notify-type
               ("warning" "⚠ ")
               ("error" "✗ ")
               (_ ""))
             msg)))

(defun pi-coding-agent--extension-ui-confirm (event proc)
  "Handle confirm method from EVENT, responding via PROC."
  (let* ((id (plist-get event :id))
         (title (plist-get event :title))
         (msg (plist-get event :message))
         ;; Don't add colon if title already ends with one
         (separator (if (string-suffix-p ":" title) " " ": "))
         (prompt (format "%s%s%s " title separator msg))
         (confirmed (yes-or-no-p prompt)))
    (when proc
      (pi-coding-agent--send-extension-ui-response proc
                     (list :type "extension_ui_response"
                           :id id
                           :confirmed (if confirmed t :json-false))))))

(defun pi-coding-agent--extension-ui-select (event proc)
  "Handle select method from EVENT, responding via PROC."
  (let* ((id (plist-get event :id))
         (title (plist-get event :title))
         (options (append (plist-get event :options) nil))
         (selected (completing-read (concat title " ") options nil t)))
    (when proc
      (pi-coding-agent--send-extension-ui-response proc
                     (list :type "extension_ui_response"
                           :id id
                           :value selected)))))

(defun pi-coding-agent--extension-ui-input (event proc)
  "Handle input method from EVENT, responding via PROC."
  (let* ((id (plist-get event :id))
         (title (plist-get event :title))
         (placeholder (plist-get event :placeholder))
         (value (read-string (concat title " ") placeholder)))
    (when proc
      (pi-coding-agent--send-extension-ui-response proc
                     (list :type "extension_ui_response"
                           :id id
                           :value value)))))

(defun pi-coding-agent--extension-ui-set-editor-text (event)
  "Handle set_editor_text method from EVENT."
  (let ((text (plist-get event :text)))
    (when-let* ((input-buf pi-coding-agent--input-buffer))
      (when (buffer-live-p input-buf)
        (with-current-buffer input-buf
          (erase-buffer)
          (insert text))))))

(defun pi-coding-agent--extension-ui-set-status (event)
  "Handle setStatus method from EVENT."
  (let ((key (plist-get event :statusKey))
        (text (plist-get event :statusText)))
    (when text
      (setq text (ansi-color-filter-apply
                  (pi-coding-agent--render-safe-string text))))
    (if text
        (setq pi-coding-agent--extension-status
              (cons (cons key text)
                    (assoc-delete-all key pi-coding-agent--extension-status)))
      (setq pi-coding-agent--extension-status
            (assoc-delete-all key pi-coding-agent--extension-status)))
    (force-mode-line-update t)))

(defun pi-coding-agent--extension-ui-set-working-message (event)
  "Handle setWorkingMessage method from EVENT."
  (let ((msg (plist-get event :message)))
    (when msg
      (setq msg (ansi-color-filter-apply
                 (pi-coding-agent--render-safe-string msg))))
    (setq pi-coding-agent--working-message msg)
    (force-mode-line-update t)))

(defconst pi-coding-agent--extension-ui-fire-and-forget-methods
  '("notify" "setStatus" "setWidget" "setTitle" "set_editor_text"
    "setWorkingMessage")
  "Extension UI methods that do not expect RPC responses.")

(defun pi-coding-agent--extension-ui-response-required-p (method)
  "Return non-nil when unsupported extension UI METHOD may expect a response."
  (not (member method pi-coding-agent--extension-ui-fire-and-forget-methods)))

(defun pi-coding-agent--extension-ui-warn-unsupported-once (method)
  "Warn at most once per pi session for unsupported extension UI METHOD."
  (when (pi-coding-agent--record-unsupported-extension-ui-warning method)
    (message "Pi: extension UI method `%s' not supported in Emacs" method)))

(defun pi-coding-agent--extension-ui-unsupported (event proc)
  "Handle unsupported method from EVENT, using PROC to cancel when needed.
Warn at most once per method in a pi session.
Dialog-like methods receive a cancelled response so extensions do not hang;
fire-and-forget methods are only warned because they do not expect responses.
See URL `https://github.com/dnouri/pi-coding-agent/issues/176'."
  (let ((method (plist-get event :method))
        (id (plist-get event :id)))
    (pi-coding-agent--extension-ui-warn-unsupported-once method)
    (when (and proc
               id
               (pi-coding-agent--extension-ui-response-required-p method))
      (pi-coding-agent--send-extension-ui-response
       proc (list :type "extension_ui_response"
                  :id id
                  :cancelled t)))))

(defun pi-coding-agent--handle-extension-ui-request (event)
  "Handle extension_ui_request EVENT from pi.
Dispatches to appropriate handler based on method."
  (let ((method (plist-get event :method))
        (proc pi-coding-agent--process))
    (pcase method
      ("notify"         (pi-coding-agent--extension-ui-notify event))
      ("confirm"        (pi-coding-agent--extension-ui-confirm event proc))
      ("select"         (pi-coding-agent--extension-ui-select event proc))
      ("input"          (pi-coding-agent--extension-ui-input event proc))
      ("set_editor_text" (pi-coding-agent--extension-ui-set-editor-text event))
      ("setStatus"      (pi-coding-agent--extension-ui-set-status event))
      ("setWorkingMessage" (pi-coding-agent--extension-ui-set-working-message event))
      ("setWidget"      nil)
      (_                (pi-coding-agent--extension-ui-unsupported event proc)))))

(defun pi-coding-agent--display-no-model-warning ()
  "Display warning when no model is available.
Shown when the session starts without a configured model/API key."
  (pi-coding-agent--append-to-chat
   (concat "\n"
           (propertize "⚠ No models available"
                       'face 'pi-coding-agent-error-notice)
           "\n\n"
           (propertize "To get started, either:\n"
                       'face 'pi-coding-agent-retry-notice)
           (propertize "  • Set an API key: "
                       'face 'pi-coding-agent-retry-notice)
           "ANTHROPIC_API_KEY, OPENAI_API_KEY, GEMINI_API_KEY, etc.\n"
           (propertize "  • Or run "
                       'face 'pi-coding-agent-retry-notice)
           (propertize "pi --login"
                       'face 'pi-coding-agent-tool-command)
           (propertize " in a terminal to authenticate via OAuth\n"
                       'face 'pi-coding-agent-retry-notice)
           "\n")))

(defun pi-coding-agent--cleanup-on-kill ()
  "Clean up resources when chat buffer is killed.
Also kills the linked input buffer and fontification cache buffers.

Note: This runs from `kill-buffer-hook', which executes AFTER the kill
decision is made.  For proper cancellation support, use `pi-coding-agent-quit'
which asks upfront before any buffers are touched."
  (when (derived-mode-p 'pi-coding-agent-chat-mode)
    (pi-coding-agent--viewport-reset-states)
    (pi-coding-agent--cleanup-parser-lifecycle)
    (pi-coding-agent--cleanup-tool-detail-buffers)
    (pi-coding-agent--cancel-followup-drain-timer)
    (pi-coding-agent--invalidate-prompt-start-wait)
    (pi-coding-agent--set-activity-phase "idle" 'teardown t)
    (dolist (proc (delete-dups (delq nil (list pi-coding-agent--process
                                               pi-coding-agent--session-transition-process))))
      (when (processp proc)
        (pi-coding-agent--cancel-pending-delta proc)
        (pi-coding-agent--unregister-display-handler proc)
        (when (process-live-p proc)
          (delete-process proc))))
    (when (and pi-coding-agent--input-buffer (buffer-live-p pi-coding-agent--input-buffer))
      (let ((input-buf pi-coding-agent--input-buffer))
        (pi-coding-agent--set-input-buffer nil) ; break cycle before kill
        (kill-buffer input-buf)))
    (pi-coding-agent--cleanup-visible-string-buffer)))

(defun pi-coding-agent--cleanup-input-on-kill ()
  "Clean up when input buffer is killed.
Also kills the linked chat buffer (which handles process cleanup).

Note: This runs from `kill-buffer-hook', which executes AFTER the kill
decision is made.  For proper cancellation support, use `pi-coding-agent-quit'
which asks upfront before any buffers are touched."
  (when (derived-mode-p 'pi-coding-agent-input-mode)
    (when (and pi-coding-agent--chat-buffer (buffer-live-p pi-coding-agent--chat-buffer))
      (let* ((chat-buf pi-coding-agent--chat-buffer)
             (proc (buffer-local-value 'pi-coding-agent--process chat-buf)))
        (pi-coding-agent--set-chat-buffer nil) ; break cycle before kill
        (when (and proc (process-live-p proc))
          (pi-coding-agent--skip-process-kill-confirmation proc)
          (set-process-query-on-exit-flag proc nil))
        (kill-buffer chat-buf)))))

(defun pi-coding-agent--register-display-handler (process)
  "Register display and process-exit handlers for PROCESS."
  (process-put process 'pi-coding-agent-display-handler
               (pi-coding-agent--make-display-handler process))
  (process-put process 'pi-coding-agent-exit-handler
               (pi-coding-agent--make-process-exit-handler process)))

(defun pi-coding-agent--unregister-display-handler (process)
  "Unregister display and process-exit handlers for PROCESS."
  (pi-coding-agent--flush-pending-delta process 'unregister)
  (process-put process 'pi-coding-agent-display-handler nil)
  (process-put process 'pi-coding-agent-exit-handler nil))

(defun pi-coding-agent--make-display-handler (process)
  "Create a display event handler for PROCESS."
  (lambda (event)
    (when-let* ((chat-buf (process-get process 'pi-coding-agent-chat-buffer)))
      (when (buffer-live-p chat-buf)
        (with-current-buffer chat-buf
          ;; Transition processes may finish guarded RPC callbacks, but only
          ;; the associated live process owns transcript and progress events.
          (when (eq process pi-coding-agent--process)
            (pi-coding-agent--handle-display-event event)))))))

(defun pi-coding-agent--make-process-exit-handler (process)
  "Create a frontend cleanup handler for PROCESS exit."
  (lambda (response)
    (when-let* ((chat-buf (process-get process 'pi-coding-agent-chat-buffer))
                ((buffer-live-p chat-buf)))
      (with-current-buffer chat-buf
        (pi-coding-agent--mark-process-exited process response)))))

(defun pi-coding-agent--mark-process-exited (process response)
  "Mark current chat buffer idle after PROCESS exits with RESPONSE."
  (when (eq pi-coding-agent--process process)
    (let ((error-msg (or (plist-get response :error) "Process exited")))
      (setq pi-coding-agent--status 'idle)
      (setq pi-coding-agent--state-timestamp (float-time))
      (setq pi-coding-agent--state
            (plist-put pi-coding-agent--state :last-error error-msg))
      (unwind-protect
          (unless (process-get process 'pi-coding-agent-exit-error-rendered)
            (pi-coding-agent--finish-assistant-text)
            (pi-coding-agent--display-process-exit-error
             error-msg
             (plist-get response :stderr)
             (plist-get response :exitCode))
            (process-put process 'pi-coding-agent-exit-error-rendered t))
        (pi-coding-agent--activity-interrupt-live-turn)
        (pi-coding-agent--reading-finish t)
        (pi-coding-agent--set-process nil)
        (pi-coding-agent--set-activity-phase "idle")
        (setq pi-coding-agent--local-user-message nil)
        (setq pi-coding-agent--pre-compaction-status nil)
        (pi-coding-agent--cancel-followup-drain-timer)
        (pi-coding-agent--invalidate-prompt-start-wait)
        (pi-coding-agent--restore-followup-queue-to-input)
        (force-mode-line-update t)))))

(defun pi-coding-agent--display-custom-message (content)
  "Display visible custom CONTENT in the current chat buffer."
  (when (and (stringp content)
             (not (string-empty-p content)))
    (pi-coding-agent--reading-hide-welcome)
    (let ((start (point-max)))
      (pi-coding-agent--append-to-chat (concat "\n" content "\n"))
      (pi-coding-agent--decorate-tables-unless-deferred start (point-max)))
    ;; Reset so next assistant message shows its header
    (setq pi-coding-agent--assistant-header-shown nil)))

(defun pi-coding-agent--activity-execution-current-p (event)
  "Return whether execution EVENT is new semantic work in the current turn.
An old owner or an already running/completed start cannot publish phase.
Completed duplicate ends may refine their original record, but not live state."
  (let* ((id (plist-get event :toolCallId))
         (owner (pi-coding-agent--activity-record-for-tool id))
         (tool (and owner (pi-coding-agent--activity-tool owner id)))
         (status (plist-get tool :status)))
    (and (or (null owner)
             (equal (pi-coding-agent--activity-record-turn-id owner)
                    pi-coding-agent--current-activity-turn))
         (if (equal (plist-get event :type) "tool_execution_start")
             (not (memq status '(running succeeded failed)))
           (not (memq status '(succeeded failed)))))))

(defun pi-coding-agent--handle-display-event (event)
  "Handle EVENT for display purposes.
Updates buffer-local state and renders display updates."
  ;; Update state first (now buffer-local)
  (when (or (not (member (plist-get event :type)
                        '("tool_execution_start" "tool_execution_update" "tool_execution_end")))
            (pi-coding-agent--activity-execution-current-p event))
    (pi-coding-agent--update-state-from-event event))
  (when (or (and (member (plist-get event :type)
                         '("tool_execution_start" "tool_execution_update" "tool_execution_end"))
                (pi-coding-agent--activity-execution-current-p event))
            (and (equal (plist-get event :type) "message_update")
                 (member (plist-get (plist-get event :assistantMessageEvent) :type)
                         '("text_delta" "thinking_delta" "toolcall_start"
                           "toolcall_delta" "toolcall_end"))))
    (pi-coding-agent--reading-content-event))
  ;; Then handle display
  (pcase (plist-get event :type)
    ("agent_start"
     (pi-coding-agent--invalidate-prompt-start-wait)
     (pi-coding-agent--cancel-followup-drain-timer)
     (pi-coding-agent--reading-run-start)
     (pi-coding-agent--display-agent-start))
    ("message_start"
     (let* ((message (plist-get event :message))
            (role (plist-get message :role)))
       (pi-coding-agent--finish-assistant-text)
       ;; A new message starts a fresh rendering context.
       (setq pi-coding-agent--in-thinking-block nil)
       (pi-coding-agent--reset-thinking-state)
       (pcase role
         ("user"
          ;; User message from pi - check if we displayed it locally
          (let* ((content (plist-get message :content))
                 (timestamp (plist-get message :timestamp))
                 (text (when content
                         (pi-coding-agent--extract-user-message-text content)))
                 (display-text (when content
                                 (pi-coding-agent--extract-user-message-display content)))
                 (local-msg pi-coding-agent--local-user-message))
            ;; Consume submitted request timing even for slash-expanded user
            ;; echoes; steering switches progress only at its canonical turn.
            (when display-text
              (pi-coding-agent--progress-accept-user text local-msg))
            ;; Clear local tracking
            (setq pi-coding-agent--local-user-message nil)
            ;; Display if: no local message, OR pi's message differs (expanded template)
            (when (and display-text
                       (or (null local-msg)
                           (not (string= (or text "") local-msg))))
              (pi-coding-agent--display-user-message
               display-text
               (pi-coding-agent--ms-to-time timestamp))
              ;; Reset so next assistant message shows its header
              (setq pi-coding-agent--assistant-header-shown nil))))
         ("custom"
          (when (plist-get message :display)
            (pi-coding-agent--display-custom-message
             (plist-get message :content))))
         (_
          ;; Assistant message - show header if needed, reset markers
          (pi-coding-agent--reading-message-start)
          (pi-coding-agent--activity-reset-canonical-cursor)
          (pi-coding-agent--reset-assistant-markdown-state)
          (setq pi-coding-agent--streaming-table-candidate nil)
          (unless pi-coding-agent--assistant-header-shown
            (pi-coding-agent--insert-turn-heading "Assistant")
            (setq pi-coding-agent--assistant-header-shown t))
          (pi-coding-agent--set-message-start-marker (copy-marker (point-max) nil))
          (pi-coding-agent--set-streaming-marker (copy-marker (point-max) t))))))
    ("message_update"
     (when-let* ((msg-event (plist-get event :assistantMessageEvent))
                 (event-type (plist-get msg-event :type)))
       (pcase event-type
         ("text_start"
          (pi-coding-agent--finish-assistant-text)
          (pi-coding-agent--reset-assistant-markdown-state))
         ("text_delta"
          (let* ((message (plist-get event :message))
                 (index (plist-get msg-event :contentIndex))
                 (blocks (pi-coding-agent--content-block-list
                          (plist-get message :content)))
                 (canonical-p (and (integerp index) (>= index 0)
                                   (equal (plist-get (nth index blocks) :type) "text"))))
            (when (and canonical-p (pi-coding-agent--segmented-progress-p))
              (pi-coding-agent--activity-reconcile-canonical message index))
            (pi-coding-agent--set-activity-phase "replying")
            (pi-coding-agent--display-message-delta
             (plist-get msg-event :delta) canonical-p)))
         ("text_end"
          ;; Text block ended — finalize any active table that may have
          ;; a trailing row without newline (backstop for streaming).
          (pi-coding-agent--finish-assistant-text)
          (pi-coding-agent--maybe-decorate-streaming-table)
          (setq pi-coding-agent--streaming-table-candidate nil))
         ("thinking_start"
          (pi-coding-agent--finish-assistant-text)
          (pi-coding-agent--display-thinking-start))
         ("thinking_delta"
          (pi-coding-agent--display-thinking-delta (plist-get msg-event :delta)))
         ("thinking_end"
          (pi-coding-agent--display-thinking-end (plist-get msg-event :content)))
         ((or "toolcall_start" "toolcall_delta" "toolcall_end")
          ;; Preview reconciliation follows the authoritative assistant
          ;; message content.  The current contentIndex decides which
          ;; generic tool header is still streaming or complete.
          (when (equal event-type "toolcall_start")
            (pi-coding-agent--finish-assistant-text))
          (pi-coding-agent--set-activity-phase "running")
          (pi-coding-agent--reconcile-toolcall-previews
           (plist-get event :message)
           event-type
           (plist-get msg-event :contentIndex)))
         ("error"
          ;; Error during streaming (e.g., API error)
          (pi-coding-agent--finish-assistant-text)
          (pi-coding-agent--progress-finish "error")
          (pi-coding-agent--display-error (plist-get msg-event :reason))))))
    ("message_end"
     (let* ((message (plist-get event :message))
            (assistant-p (equal (plist-get message :role) "assistant")))
       (when assistant-p
         (pi-coding-agent--finish-assistant-text))
       (when (and assistant-p
                  (member (plist-get message :stopReason) '("error" "aborted")))
         (setf (pi-coding-agent--reading-turn-state
                (pi-coding-agent--reading-current)) 'interrupted))
       ;; Display error if message ended with error (e.g., API error)
       (when (equal (plist-get message :stopReason) "error")
         (pi-coding-agent--progress-finish "error")
         (pi-coding-agent--display-error (plist-get message :errorMessage)))
       ;; Text arrives incrementally, while native image blocks are complete
       ;; only on message_end.
       (when assistant-p
         (let ((images
                (delq nil
                      (mapcar
                       (lambda (block)
                         (when (equal (plist-get block :type) "image")
                           (pi-coding-agent--output-image-marker block)))
                       (pi-coding-agent--content-block-list
                        (plist-get message :content))))))
           (when images
             (pi-coding-agent--append-to-chat
              (concat "\n" (string-join images "\n") "\n")))))
       ;; Refresh header so cost and context % update promptly.
       (when assistant-p
         (pi-coding-agent--refresh-header)))
     (pi-coding-agent--render-complete-message))
    ("tool_execution_start"
     (when (pi-coding-agent--activity-execution-current-p event)
       (pi-coding-agent--finish-assistant-text)
       (pi-coding-agent--set-activity-phase "running"))
     (let* ((tool-call-id (plist-get event :toolCallId))
            (args (plist-get event :args))
            (block (pi-coding-agent--tool-block-get tool-call-id)))
       ;; Cache args for tool_execution_end (which doesn't include args)
       (when (and tool-call-id pi-coding-agent--tool-args-cache)
         (puthash tool-call-id args pi-coding-agent--tool-args-cache))
       (if (pi-coding-agent--tool-activity-grouped-mode-p)
           (pi-coding-agent--activity-start-tool
            tool-call-id (plist-get event :toolName) args t nil event)
         (when (pi-coding-agent--segmented-progress-p)
           (pi-coding-agent--activity-start-tool
            tool-call-id (plist-get event :toolName) args t nil event))
         ;; Reuse the keyed preview block when it already exists.
         (unless block
           (setq block (pi-coding-agent--display-tool-start
                        (plist-get event :toolName) args tool-call-id)))
         ;; Update header and path from authoritative args.
         ;; During streaming, the header may show placeholders since delta
         ;; args can be partial.  Execution start carries the real args.
         (pi-coding-agent--display-tool-update-header
          (plist-get event :toolName) args block)
         (pi-coding-agent--tool-block-sync-path-metadata
          block (pi-coding-agent--tool-arg-path args)))))
    ("tool_execution_end"
     (when (pi-coding-agent--activity-execution-current-p event)
       (pi-coding-agent--set-activity-phase "thinking"))
     (let* ((tool-call-id (plist-get event :toolCallId))
            (tool-name (plist-get event :toolName))
            (result (plist-get event :result))
            (block (pi-coding-agent--tool-block-get tool-call-id))
            ;; Retrieve cached args since tool_execution_end doesn't include args
            (args (or (when (and tool-call-id pi-coding-agent--tool-args-cache)
                        (prog1 (gethash tool-call-id pi-coding-agent--tool-args-cache)
                          (remhash tool-call-id pi-coding-agent--tool-args-cache)))
                      (plist-get
                       (plist-get (pi-coding-agent--resolve-tool-detail-pair
                                   tool-call-id) :tool-call)
                       :arguments))))
       (when (and tool-call-id pi-coding-agent--transient-tool-pairs)
         (puthash
          tool-call-id
          (list :tool-call
                (list :type "toolCall" :id tool-call-id
                      :name tool-name :arguments args)
                :tool-result
                (append (list :role "toolResult"
                              :toolCallId tool-call-id
                              :toolName tool-name
                              :isError (plist-get event :isError))
                        result))
          pi-coding-agent--transient-tool-pairs))
       (if (pi-coding-agent--tool-activity-grouped-mode-p)
           (pi-coding-agent--activity-finish-tool
            tool-call-id tool-name args
            (plist-get result :content)
            (plist-get result :details)
            (plist-get event :isError)
            t event)
         (when (pi-coding-agent--segmented-progress-p)
           (pi-coding-agent--activity-finish-tool
            tool-call-id tool-name args (plist-get result :content)
            (plist-get result :details) (plist-get event :isError) t event))
         (pi-coding-agent--display-tool-end tool-name
                                            args
                                            (plist-get result :content)
                                            (plist-get result :details)
                                            (plist-get event :isError)
                                            block))))
    ("tool_execution_update"
     (unless (pi-coding-agent--tool-activity-grouped-mode-p)
       (pi-coding-agent--display-tool-update
        (plist-get event :partialResult)
        (pi-coding-agent--tool-block-get (plist-get event :toolCallId)))))
    ("compaction_start"
     (pi-coding-agent--cancel-followup-drain-timer)
     (pi-coding-agent--set-activity-phase "compact")
     (message (if (equal (plist-get event :reason) "overflow")
                  "Pi: Context overflow, compacting..."
                "Pi: Compacting...")))
    ("compaction_end"
     (pi-coding-agent--cancel-followup-drain-timer)
     (pi-coding-agent--handle-compaction-end-event event))
    ("agent_end"
     (pi-coding-agent--set-canonical-messages
      (or (plist-get event :messages)
          (plist-get pi-coding-agent--state :messages)))
     (when (and (vectorp pi-coding-agent--canonical-messages)
                pi-coding-agent--transient-tool-pairs)
       (let ((all-promoted t))
         (maphash
          (lambda (tool-call-id _pair)
            (unless (pi-coding-agent--canonical-tool-pair tool-call-id)
              (setq all-promoted nil)))
          pi-coding-agent--transient-tool-pairs)
         (when all-promoted
           (clrhash pi-coding-agent--transient-tool-pairs))))
     (pi-coding-agent--display-agent-end)
     (pi-coding-agent--update-hot-tail-boundary)
     (unless (pi-coding-agent--tool-activity-grouped-mode-p)
       (pi-coding-agent--cool-completed-tool-blocks-outside-hot-tail))
     (pi-coding-agent--schedule-parser-reconciliation))
    ("auto_retry_start"
     (pi-coding-agent--progress-resume)
     (pi-coding-agent--cancel-followup-drain-timer)
     (pi-coding-agent--display-retry-start event))
    ("auto_retry_end"
     (pi-coding-agent--display-retry-end event)
     (unless (eq (plist-get event :success) t)
       (pi-coding-agent--progress-finish "error")
       (pi-coding-agent--set-activity-phase "idle")
       (pi-coding-agent--restore-followup-queue-to-input)))
    ("extension_error"
     (pi-coding-agent--display-extension-error event))
    ("extension_ui_request"
     (pi-coding-agent--handle-extension-ui-request event))))


;;;; Tool Output

(defun pi-coding-agent--truncate-to-visual-lines (content max-lines width)
  "Truncate CONTENT to fit within MAX-LINES visual lines at WIDTH.
Also respects `pi-coding-agent-preview-max-bytes'.
Strips blank lines for compact display but tracks original line numbers.

Returns a plist with:
  :content      - the truncated content (or original if no truncation)
  :visual-lines - number of visual lines in result
  :hidden-lines - raw lines hidden (including stripped blanks)
  :line-map     - vector mapping displayed line to original line number"
  (let* ((safe-max-lines (max 0 (or max-lines 0)))
         (safe-width (max 1 (or width 1)))
         (trimmed (string-trim-right content "\n+"))
         (all-lines (if (string-empty-p trimmed)
                        nil
                      (split-string trimmed "\n")))
         (total-raw-lines (length all-lines))
         (visual-count 0)
         (byte-count 0)
         (max-bytes pi-coding-agent-preview-max-bytes)
         (result-lines nil)
         (line-map nil)  ; list of original line numbers for kept lines
         (truncated-first-line nil)
         (original-line-num 0))
    (if (= safe-max-lines 0)
        (list :content ""
              :visual-lines 0
              :hidden-lines total-raw-lines
              :line-map [])
      ;; Accumulate non-blank lines until we'd exceed limits
      (catch 'done
        (dolist (line all-lines)
          (setq original-line-num (1+ original-line-num))
          ;; Skip blank lines (they don't count toward visual limit)
          (unless (string-empty-p line)
            (let* ((line-len (length line))
                   ;; Visual lines: ceiling(length / width), minimum 1
                   (line-visual-lines (max 1 (ceiling (float line-len) safe-width)))
                   (new-visual-count (+ visual-count line-visual-lines))
                   ;; +1 for newline between lines
                   (new-byte-count (+ byte-count line-len (if result-lines 1 0))))
              ;; Check if adding this line would exceed limits
              (cond
               ;; Not first line and exceeds limits: stop
               ((and result-lines
                     (or (> new-visual-count safe-max-lines)
                         (> new-byte-count max-bytes)))
                (throw 'done nil))
               ;; First line exceeds limits: truncate it to fit
               ((and (null result-lines)
                     (or (> new-visual-count safe-max-lines)
                         (> new-byte-count max-bytes)))
                (let* ((max-chars-by-visual (* safe-max-lines safe-width))
                       (max-chars (min max-chars-by-visual max-bytes)))
                  (setq line (substring line 0 (min line-len max-chars)))
                  (setq line-len (length line))
                  (setq line-visual-lines (max 1 (ceiling (float line-len) safe-width)))
                  (setq new-visual-count line-visual-lines)
                  (setq new-byte-count line-len)
                  (setq truncated-first-line t))))
              (setq visual-count new-visual-count)
              (setq byte-count new-byte-count)
              (push line result-lines)
              (push original-line-num line-map)))))
      (let* ((kept-lines (nreverse result-lines))
             (line-map-vec (vconcat (nreverse line-map)))
             (last-displayed (if (> (length line-map-vec) 0)
                                 (aref line-map-vec (1- (length line-map-vec)))
                               0))
             (hidden (- total-raw-lines last-displayed)))
        (list :content (string-join kept-lines "\n")
              :visual-lines visual-count
              ;; Report hidden lines; truncated first line means there's hidden content even with 1 line
              :hidden-lines (if (and truncated-first-line (= hidden 0)) 1 hidden)
              :line-map line-map-vec)))))

(defun pi-coding-agent--reset-tool-activity-state ()
  "Reset per-buffer tool activity state."
  (pi-coding-agent--activity-clear-state)
  (setq pi-coding-agent--tool-activity-revealed nil))

(defun pi-coding-agent--clear-render-artifacts ()
  "Delete pi-owned render artifacts in the current chat buffer.
This removes completed/pending tool overlays, diff overlays, and lightweight
cold-tool metadata before buffer reset or history rebuild, then clears keyed
live-tool state, cached execution args, and the compatibility pending overlay
slot so buffer and render state stay consistent.  Tree-sitter overlays are
left alone."
  (pi-coding-agent--reset-assistant-markdown-state)
  (pi-coding-agent--reading-clear)
  (setq pi-coding-agent--assistant-projection-mode nil)
  (remove-overlays (point-min) (point-max) 'pi-coding-agent-tool-block t)
  (remove-overlays (point-min) (point-max) 'pi-coding-agent-diff-overlay t)
  (let ((inhibit-read-only t))
    (let ((position (point-max)))
      (while (setq position
                   (text-property-any
                    (point-min) position
                    'pi-coding-agent-markdown-boundary t))
        (let ((end
               (next-single-property-change
                position 'pi-coding-agent-markdown-boundary nil
                (point-max))))
          (delete-region position end)
          (setq position (point-max)))))
    (remove-text-properties
     (point-min) (point-max) '(pi-coding-agent-cold-tool-block nil)))
  (setq pi-coding-agent--pending-tool-overlay nil
        pi-coding-agent--tool-block-order-counter 0
        pi-coding-agent--thinking-block-order-counter 0)
  (when pi-coding-agent--tool-args-cache
    (clrhash pi-coding-agent--tool-args-cache))
  (when pi-coding-agent--transient-tool-pairs
    (clrhash pi-coding-agent--transient-tool-pairs))
  (pi-coding-agent--cleanup-tool-detail-buffers)
  (pi-coding-agent--reset-tool-activity-state)
  (when pi-coding-agent--live-tool-blocks
    (clrhash pi-coding-agent--live-tool-blocks)))

(cl-defstruct (pi-coding-agent--tool-block
               (:constructor pi-coding-agent--make-tool-block))
  tool-call-id
  overlay
  header-end
  end-marker
  order
  path
  raw-path
  path-error
  offset
  line-map
  last-tail)

(defun pi-coding-agent--ensure-live-tool-blocks ()
  "Return the live tool block registry for the current buffer."
  (or pi-coding-agent--live-tool-blocks
      (setq pi-coding-agent--live-tool-blocks
            (make-hash-table :test 'equal))))

(defun pi-coding-agent--next-tool-block-order ()
  "Return the next monotonically increasing live tool block order."
  (let ((order (or pi-coding-agent--tool-block-order-counter 0)))
    (setq pi-coding-agent--tool-block-order-counter (1+ order))
    order))

(defun pi-coding-agent--reserve-tool-block-order (&optional order)
  "Return ORDER, or allocate the next implicit live tool block order.
When ORDER is non-nil, advance the monotonic counter past it so later
implicit insertions still sort after explicitly ordered preview blocks."
  (if order
      (progn
        (setq pi-coding-agent--tool-block-order-counter
              (max (or pi-coding-agent--tool-block-order-counter 0)
                   (1+ order)))
        order)
    (pi-coding-agent--next-tool-block-order)))

(defun pi-coding-agent--tool-block-get (tool-call-id)
  "Return the live tool block for TOOL-CALL-ID, or nil."
  (when (and tool-call-id pi-coding-agent--live-tool-blocks)
    (gethash tool-call-id pi-coding-agent--live-tool-blocks)))

(defun pi-coding-agent--live-tool-blocks-in-order ()
  "Return all live tool blocks sorted by their recorded order."
  (let (blocks)
    (when pi-coding-agent--live-tool-blocks
      (maphash (lambda (_tool-call-id block)
                 (push block blocks))
               pi-coding-agent--live-tool-blocks))
    (sort blocks
          (lambda (left right)
            (< (pi-coding-agent--tool-block-order left)
               (pi-coding-agent--tool-block-order right))))))

(defun pi-coding-agent--tool-block-next-after-order (order)
  "Return the first live tool block whose order is greater than ORDER."
  (seq-find (lambda (block)
              (> (pi-coding-agent--tool-block-order block) order))
            (pi-coding-agent--live-tool-blocks-in-order)))

(defun pi-coding-agent--tool-block-register (block)
  "Register BLOCK in the keyed live registry when it has a tool call ID."
  (when-let* ((tool-call-id (pi-coding-agent--tool-block-tool-call-id block)))
    (puthash tool-call-id block (pi-coding-agent--ensure-live-tool-blocks)))
  block)

(defun pi-coding-agent--tool-block-unregister (block)
  "Remove BLOCK from the keyed live registry."
  (when-let* ((tool-call-id (pi-coding-agent--tool-block-tool-call-id block))
              (live-blocks pi-coding-agent--live-tool-blocks))
    (remhash tool-call-id live-blocks))
  block)

(defun pi-coding-agent--tool-block-from-overlay (overlay)
  "Return the tool block record attached to OVERLAY, or nil."
  (and overlay (overlay-get overlay 'pi-coding-agent-tool-block-record)))

(defun pi-coding-agent--current-tool-block ()
  "Return the compatibility current tool block, or nil.
This is only used by legacy single-tool rendering paths that still rely
on `pi-coding-agent--pending-tool-overlay'."
  (pi-coding-agent--tool-block-from-overlay pi-coding-agent--pending-tool-overlay))

(defun pi-coding-agent--all-live-tool-blocks ()
  "Return all distinct live tool blocks in the current buffer.
Includes keyed blocks from `pi-coding-agent--live-tool-blocks' and, when
needed for compatibility, the current non-keyed pending block."
  (let ((blocks (pi-coding-agent--live-tool-blocks-in-order))
        (current (pi-coding-agent--current-tool-block)))
    (if (and current (not (memq current blocks)))
        (append blocks (list current))
      blocks)))

(defun pi-coding-agent--finalize-live-tool-blocks (face)
  "Finalize every currently live tool block with FACE."
  (dolist (block (pi-coding-agent--all-live-tool-blocks))
    (pi-coding-agent--tool-block-finalize block face)))

(defun pi-coding-agent--tool-block-overlays-in-region (start end)
  "Return tool block overlays overlapping START..END in buffer order."
  (sort (seq-filter (lambda (ov)
                      (overlay-get ov 'pi-coding-agent-tool-block))
                    (overlays-in start end))
        (lambda (left right)
          (< (overlay-start left) (overlay-start right)))))

(defun pi-coding-agent--tool-block-refresh-overlay (block)
  "Sync BLOCK metadata and bounds onto its overlay."
  (when-let* ((ov (pi-coding-agent--tool-block-overlay block))
              (end-marker (pi-coding-agent--tool-block-end-marker block)))
    (move-overlay ov (overlay-start ov) (marker-position end-marker))
    (overlay-put ov 'pi-coding-agent-tool-block-record block)
    (overlay-put ov 'pi-coding-agent-header-end
                 (pi-coding-agent--tool-block-header-end block))
    (overlay-put ov 'pi-coding-agent-tool-path
                 (pi-coding-agent--tool-block-path block))
    (overlay-put ov 'pi-coding-agent-tool-raw-path
                 (pi-coding-agent--tool-block-raw-path block))
    (overlay-put ov 'pi-coding-agent-tool-path-error
                 (pi-coding-agent--tool-block-path-error block))
    (overlay-put ov 'pi-coding-agent-tool-offset
                 (pi-coding-agent--tool-block-offset block))
    (overlay-put ov 'pi-coding-agent-line-map
                 (pi-coding-agent--tool-block-line-map block))
    (overlay-put ov 'pi-coding-agent-last-tail
                 (pi-coding-agent--tool-block-last-tail block)))
  block)

(defun pi-coding-agent--tool-emacs-path (path)
  "Return Pi tool PATH normalized for Emacs in the current chat session."
  (pi-coding-agent--emacs-path
   path
   (pi-coding-agent--chat-session-directory)))

(defun pi-coding-agent--tool-arg-get (args prop)
  "Return PROP from ARGS without signaling during passive rendering."
  (when (listp args)
    (condition-case nil
        (plist-get args prop)
      (error nil))))

(defun pi-coding-agent--tool-arg-member (args prop)
  "Return non-nil when PROP is present in ARGS, without signaling."
  (when (listp args)
    (condition-case nil
        (plist-member args prop)
      (error nil))))

(defun pi-coding-agent--tool-arg-offset (args)
  "Return ARGS' optional positive line offset as an integer, or nil."
  (let ((offset (pi-coding-agent--tool-arg-get args :offset)))
    (when (stringp offset)
      (setq offset (string-to-number offset)))
    (and (integerp offset) (> offset 0) offset)))

(defun pi-coding-agent--tool-arg-path (args)
  "Extract path metadata from ARGS without signaling."
  (or (pi-coding-agent--tool-arg-get args :path)
      (pi-coding-agent--tool-arg-get args :file_path)))

(defun pi-coding-agent--tool-path-string (path)
  "Return PATH when it is a nonempty NUL-free string, otherwise nil."
  (and (stringp path)
       (not (string-empty-p path))
       (not (pi-coding-agent--path-string-contains-nul-p path))
       path))

(defun pi-coding-agent--render-safe-string (value &optional nil-value)
  "Return VALUE as a string safe for render string APIs.
Nil becomes NIL-VALUE, or the empty string when NIL-VALUE is nil.
This helper does not escape display controls; callers that render metadata in
headers should also use `pi-coding-agent--escape-control-chars-for-display'."
  (cond
   ((stringp value) value)
   ((null value) (or nil-value ""))
   (t
    (condition-case nil
        (format "%s" value)
      (error "#<unprintable>")))))

(defun pi-coding-agent--content-block-list (content)
  "Return CONTENT as a list of plist blocks, or nil when malformed."
  (cond
   ((vectorp content)
    (cl-remove-if-not #'consp (append content nil)))
   ((and (listp content)
         (or (null content) (consp (car content))))
    (cl-remove-if-not #'consp content))
   (t nil)))

(defconst pi-coding-agent--tool-inline-detail-byte-limit (* 64 1024)
  "Largest tool detail that may be expanded inline in a hot block.")

(defconst pi-coding-agent--tool-summary-error-bytes 2048
  "Maximum prefix size scanned for a one-line completed tool summary.")

(defun pi-coding-agent--line-count-label (count)
  "Return COUNT formatted as a singular or plural line label."
  (if count (format "%d line%s" count (if (eql count 1) "" "s")) "output"))

(defun pi-coding-agent--tool-text-line-count (text)
  "Return the physical line count of TEXT without splitting it."
  (if (or (not (stringp text)) (string-empty-p text))
      0
    (let ((count 1)
          (position 0))
      (while (string-match "\n" text position)
        (setq count (1+ count)
              position (match-end 0)))
      (when (and (> count 1) (string-suffix-p "\n" text))
        (setq count (1- count)))
      count)))

(defun pi-coding-agent--tool-byte-label (text)
  "Return a compact byte-size label for TEXT."
  (let ((bytes (if (stringp text) (string-bytes text) 0)))
    (if (< bytes 1024)
        (format "%d B" bytes)
      (format "%.1f KiB" (/ bytes 1024.0)))))

(defun pi-coding-agent--tool-diff-counts (diff)
  "Return (ADDED . REMOVED) line counts for DIFF."
  (let ((added 0)
        (removed 0)
        (position 0))
    (when (stringp diff)
      (while (< position (length diff))
        (pcase (aref diff position)
          (?+ (setq added (1+ added)))
          (?- (setq removed (1+ removed))))
        (setq position
              (if (string-match "\n" diff position)
                  (match-end 0)
                (length diff)))))
    (cons added removed)))

(defun pi-coding-agent--first-nonempty-line (text &optional limit)
  "Return the first non-empty physical line of TEXT within LIMIT chars.
Only a bounded prefix is examined and no full filtered or split copy of
TEXT is allocated, so the summary path stays cheap on large payloads.
The returned line is trimmed and escaped for one-line display."
  (when (stringp text)
    (let* ((limit (or limit pi-coding-agent--tool-summary-error-bytes))
           (prefix (if (> (length text) limit) (substring text 0 limit) text))
           (start (string-match "[^ \t\r\n]" prefix)))
      (when start
        (let ((line-end (or (string-match "\n" prefix start) (length prefix))))
          (pi-coding-agent--escape-control-chars-for-display
           (string-trim (substring prefix start line-end))))))))

(defun pi-coding-agent--tool-result-text (content)
  "Extract raw text from vector or list tool result CONTENT."
  (mapconcat
   (lambda (block)
     (when (equal (plist-get block :type) "text")
       (pi-coding-agent--render-safe-string (plist-get block :text))))
   (pi-coding-agent--content-block-list content)
   "\n"))

(defun pi-coding-agent--tool-result-images (content)
  "Return native image blocks from tool result CONTENT."
  (seq-filter
   (lambda (block)
     (equal (plist-get block :type) "image"))
   (pi-coding-agent--content-block-list content)))

(defun pi-coding-agent--insert-output-image-blocks (blocks &optional defer)
  "Insert native image BLOCKS at point using Output rendering.
When DEFER is non-nil, leave image-spec creation to the chat jit pass."
  (dolist (block blocks)
    (unless (bolp)
      (insert "\n"))
    (insert (pi-coding-agent--output-image-marker block defer) "\n")))

(defun pi-coding-agent--tool-generic-summary (data)
  "Return a fixed conservative one-line summary for generic DATA."
  (let ((scalar-keys '(:path :query :command :url :status))
        (large-keys '(:content :body :payload :data))
        (parts nil))
    (dolist (key scalar-keys)
      (when-let* ((value (pi-coding-agent--tool-arg-get data key))
                  ((or (stringp value) (numberp value) (symbolp value))))
        (let* ((text (pi-coding-agent--render-safe-string value))
               (shown (if (> (string-bytes text) 120)
                          (concat (substring text 0 (min 117 (length text))) "...")
                        text)))
          (push (format "%s=%s" (substring (symbol-name key) 1) shown)
                parts))))
    (dolist (key large-keys)
      (when (pi-coding-agent--tool-arg-member data key)
        (let ((value (pi-coding-agent--tool-arg-get data key)))
          (push (format "%s=<%s>"
                        (substring (symbol-name key) 1)
                        (cond
                         ((stringp value) (pi-coding-agent--tool-byte-label value))
                         ((vectorp value) (format "%d items" (length value)))
                         ((listp value) (format "%d fields" (/ (length value) 2)))
                         (t "hidden")))
                parts))))
    (cond
     ((null data) "")
     (parts
        (string-join (nreverse parts) " ")
      )
     (t
      (format "%d fields"
              (if (listp data) (/ (length data) 2) 0))))))

(defun pi-coding-agent--canonical-tool-pair (tool-call-id)
  "Return canonical call/result pair for TOOL-CALL-ID, or nil."
  (let ((messages pi-coding-agent--canonical-messages)
        tool-call
        tool-result)
    (when (vectorp messages)
      (dotimes (index (length messages))
        (let ((message (aref messages index)))
          (if (equal (plist-get message :role) "toolResult")
              (when (equal (plist-get message :toolCallId) tool-call-id)
                (setq tool-result message))
            (when (vectorp (plist-get message :content))
              (dolist (block (append (plist-get message :content) nil))
                (when (and (equal (plist-get block :type) "toolCall")
                           (equal (plist-get block :id) tool-call-id))
                  (setq tool-call block)))))))
      (when (or tool-call tool-result)
        (list :tool-call tool-call :tool-result tool-result)))))

(defun pi-coding-agent--resolve-tool-detail-pair (tool-call-id)
  "Resolve TOOL-CALL-ID to a canonical or transient call/result pair."
  (or (pi-coding-agent--canonical-tool-pair tool-call-id)
      (and pi-coding-agent--transient-tool-pairs
           (gethash tool-call-id pi-coding-agent--transient-tool-pairs))))

(defun pi-coding-agent--tool-detail-text (pair)
  "Return complete display text recovered from tool PAIR."
  (let* ((tool-call (plist-get pair :tool-call))
         (result (plist-get pair :tool-result))
         (name (or (plist-get tool-call :name)
                   (plist-get result :toolName)))
         (args (plist-get tool-call :arguments))
         (raw (pi-coding-agent--tool-result-text
               (plist-get result :content)))
         (details (plist-get result :details)))
    (pcase name
      ("write" (or (pi-coding-agent--tool-arg-get args :content) raw))
      ("edit" (or (pi-coding-agent--tool-arg-get details :diff) raw))
      ((or "read" "bash") raw)
      (_
       (if-let* ((json (pi-coding-agent--pretty-print-json details)))
           (if (string-empty-p raw) json (concat raw "\n\nDetails\n" json))
         raw)))))

(define-derived-mode pi-coding-agent-tool-detail-mode special-mode "Pi-Detail"
  "Major mode for a lazily rendered Pi tool detail."
  (setq-local buffer-read-only t)
  (define-key pi-coding-agent-tool-detail-mode-map
              (kbd "RET") #'pi-coding-agent-visit-file)
  (define-key pi-coding-agent-tool-detail-mode-map
              (kbd "q") #'pi-coding-agent--quit-tool-detail-buffer))

(defun pi-coding-agent--quit-tool-detail-buffer ()
  "Kill the current tool detail buffer and close its window."
  (interactive)
  (quit-window t))

(defun pi-coding-agent--detail-buffer-unregister ()
  "Remove the current detail buffer from its owning chat registry."
  (let ((owner (and (boundp 'pi-coding-agent--detail-owner)
                    pi-coding-agent--detail-owner))
        (tool-call-id (and (boundp 'pi-coding-agent--detail-tool-call-id)
                           pi-coding-agent--detail-tool-call-id)))
    (when (buffer-live-p owner)
      (with-current-buffer owner
      (when pi-coding-agent--tool-detail-buffers
          (remhash tool-call-id
                   pi-coding-agent--tool-detail-buffers))))))

(defun pi-coding-agent--cleanup-tool-detail-buffers ()
  "Kill and unregister every detail buffer owned by the current chat."
  (when pi-coding-agent--tool-detail-buffers
    (let (buffers)
      (maphash (lambda (_id buffer) (push buffer buffers))
               pi-coding-agent--tool-detail-buffers)
      (clrhash pi-coding-agent--tool-detail-buffers)
      (dolist (buffer buffers)
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(defun pi-coding-agent--open-tool-detail-buffer (tool-call-id)
  "Open or refresh the read-only detail buffer for TOOL-CALL-ID."
  (let* ((pair (pi-coding-agent--resolve-tool-detail-pair tool-call-id))
         (detail (and pair (pi-coding-agent--tool-detail-text pair))))
    (unless pair
      (user-error "Tool detail unavailable for %s: pair not found" tool-call-id))
    (let* ((owner (current-buffer))
           (tool
            (when-let* ((record
                         (pi-coding-agent--activity-record-for-tool
                          tool-call-id)))
              (pi-coding-agent--activity-tool record tool-call-id)))
           (existing (and pi-coding-agent--tool-detail-buffers
                          (gethash tool-call-id
                                   pi-coding-agent--tool-detail-buffers)))
           (buffer
            (if (buffer-live-p existing)
                existing
              (generate-new-buffer
               (format "*Pi tool detail %s:%s*"
                       (substring (md5 (format "%S"
                                              (list pi-coding-agent--canonical-session-directory
                                                    pi-coding-agent--canonical-session-name)))
                                  0 8)
                       tool-call-id)))))
      (puthash tool-call-id buffer pi-coding-agent--tool-detail-buffers)
      (with-current-buffer buffer
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (or detail ""))
          (when tool
            (pi-coding-agent--activity-propertize-detail-lines
             (point-min) (point-max) tool))
          (goto-char (point-min))
          (pi-coding-agent-tool-detail-mode)
          (setq-local pi-coding-agent--detail-owner owner)
          (setq-local pi-coding-agent--detail-tool-call-id tool-call-id)
          (add-hook 'kill-buffer-hook
                    #'pi-coding-agent--detail-buffer-unregister nil t)))
      (display-buffer buffer)
      buffer)))

(defun pi-coding-agent--unicode-escape-char (char)
  "Return a display escape for Unicode CHAR."
  (if (<= char #xffff)
      (format "\\u%04X" char)
    (format "\\U%08X" char)))

(defun pi-coding-agent--escape-control-chars-for-display (text &optional preserve-newlines)
  "Return TEXT with control and format chars escaped for safe display.
When PRESERVE-NEWLINES is non-nil, leave newline separators untouched.
This helper is display-only; callers must keep raw metadata separately."
  (when (stringp text)
    (mapconcat
     (lambda (char)
       (let ((category (get-char-code-property char 'general-category)))
         (cond
          ((eq char ?\n) (if preserve-newlines "\n" "\\n"))
          ((eq char ?\r) "\\r")
          ((eq char ?\t) "\\t")
          ((or (< char 32) (= char #x7f))
           (format "\\x%02X" char))
          ((or (eq category 'Cc)
               (eq category 'Cf))
           (pi-coding-agent--unicode-escape-char char))
          (t (char-to-string char)))))
     text
     "")))

(defun pi-coding-agent--tool-display-value-string (value &optional placeholder)
  "Return VALUE escaped for one-line tool header display.
Nil becomes PLACEHOLDER.  Non-string values are stringified first so malformed
backend metadata cannot make passive rendering signal."
  (cond
   ((stringp value)
    (pi-coding-agent--escape-control-chars-for-display value))
   ((null value) placeholder)
   (t
    (pi-coding-agent--escape-control-chars-for-display
     (pi-coding-agent--render-safe-string value)))))

(defun pi-coding-agent--tool-display-path-string (path)
  "Return PATH escaped for one-line tool header display, or nil.
NUL-containing and non-string paths remain absent, so malformed path metadata
renders with the normal absent-path placeholder."
  (when-let* ((path (pi-coding-agent--tool-path-string path)))
    (pi-coding-agent--escape-control-chars-for-display path)))

(defun pi-coding-agent--tool-render-path-metadata (path)
  "Return passive render metadata for backend tool PATH.
The returned plist may contain:

`:path'       normalized Emacs path safe for navigation, or nil;
`:raw-path'   original backend path string, or nil;
`:path-error' user-facing error string when PATH was present but unsafe.

Never signal for invalid backend metadata; keep strict validation inside
`pi-coding-agent--tool-emacs-path' and record any failure here."
  (cond
   ((null path) nil)
   ((not (stringp path))
    (list :path-error "Tool path metadata is not a string"))
   ((string-empty-p path) nil)
   (t
    (condition-case err
        (list :path (pi-coding-agent--tool-emacs-path path)
              :raw-path path)
      (error
       (list :raw-path path
             :path-error (pi-coding-agent--escape-control-chars-for-display
                          (error-message-string err))))))))

(defun pi-coding-agent--tool-render-path (path)
  "Return PATH normalized for passive tool rendering, or nil.
Never signal for invalid backend metadata."
  (plist-get (pi-coding-agent--tool-render-path-metadata path) :path))

(defun pi-coding-agent--tool-block-sync-path-metadata (block path)
  "Sync PATH-derived navigation metadata on BLOCK and its overlay.
A nil, missing, or empty PATH clears stale safe-path, raw-path, and error
metadata.  Invalid PATH values clear the safe path and store controlled raw
path/error metadata for `pi-coding-agent-visit-file'."
  (when block
    (let ((metadata (pi-coding-agent--tool-render-path-metadata path)))
      (setf (pi-coding-agent--tool-block-path block)
            (plist-get metadata :path)
            (pi-coding-agent--tool-block-raw-path block)
            (plist-get metadata :raw-path)
            (pi-coding-agent--tool-block-path-error block)
            (plist-get metadata :path-error)))
    (pi-coding-agent--tool-block-refresh-overlay block))
  block)

(defun pi-coding-agent--tool-block-set-offset (block offset)
  "Store OFFSET metadata on BLOCK and its overlay."
  (when block
    (setf (pi-coding-agent--tool-block-offset block) offset)
    (pi-coding-agent--tool-block-refresh-overlay block))
  block)

(defun pi-coding-agent--tool-block-set-line-map (block line-map)
  "Store LINE-MAP metadata on BLOCK and its overlay."
  (when block
    (setf (pi-coding-agent--tool-block-line-map block) line-map)
    (pi-coding-agent--tool-block-refresh-overlay block))
  block)

(defun pi-coding-agent--tool-block-set-last-tail (block last-tail)
  "Store LAST-TAIL preview cache metadata on BLOCK and its overlay."
  (when block
    (setf (pi-coding-agent--tool-block-last-tail block) last-tail)
    (pi-coding-agent--tool-block-refresh-overlay block))
  block)

(defun pi-coding-agent--tool-block-create
    (tool-name args &optional tool-call-id order preview-state path-metadata-policy)
  "Insert a live tool block for TOOL-NAME with ARGS and return it.
When TOOL-CALL-ID is non-nil, register the block in the keyed live
registry.  ORDER records the intended block ordering metadata.
When PREVIEW-STATE is `streaming', generic tool headers omit ARGS.
When PATH-METADATA-POLICY is `defer', leave navigation metadata absent
until an authoritative tool execution/history event supplies it."
  (let* ((block-order (pi-coding-agent--reserve-tool-block-order order))
         (next-block (and order
                          (pi-coding-agent--tool-block-next-after-order
                           block-order)))
         (header-display (pi-coding-agent--tool-header tool-name args preview-state))
         (block nil)
         (inhibit-read-only t))
    (pi-coding-agent--with-scroll-preservation
      (save-excursion
        (goto-char (if next-block
                       (overlay-start (pi-coding-agent--tool-block-overlay next-block))
                     (point-max)))
        (pi-coding-agent--ensure-blank-line-before-block)
        (let ((start (point)))
          (insert header-display "\n")
          (let* ((header-end (copy-marker (point) nil))
                 ;; Keep the body-end marker fixed on unrelated inserts at the
                 ;; block boundary.  Live updates move it explicitly.
                 (end-marker (copy-marker (point) nil)))
            ;; When inserting before an already-live later block, keep one
            ;; blank separator after the new block without making it part of
            ;; the tool block overlay itself.
            (when next-block
              (insert "\n"))
            (let ((ov (make-overlay start (marker-position end-marker) nil nil nil)))
              (overlay-put ov 'pi-coding-agent-tool-block t)
              (overlay-put ov 'pi-coding-agent-tool-name tool-name)
              (overlay-put ov 'face 'pi-coding-agent-tool-block)
              (setq block (pi-coding-agent--make-tool-block
                           :tool-call-id tool-call-id
                           :overlay ov
                           :header-end header-end
                           :end-marker end-marker
                           :order block-order))
              (if (eq path-metadata-policy 'defer)
                  (pi-coding-agent--tool-block-refresh-overlay block)
                (pi-coding-agent--tool-block-sync-path-metadata
                 block (pi-coding-agent--tool-arg-path args))))))))
    (setq pi-coding-agent--pending-tool-overlay
          (pi-coding-agent--tool-block-overlay block))
    (when (and block (pi-coding-agent--tool-activity-hidden-mode-p))
      (pi-coding-agent--hide-tool-block-header block)
      (pi-coding-agent--display-tool-running-line block))
    (pi-coding-agent--tool-block-register block)))

(defun pi-coding-agent--tool-block-finalize (block face)
  "Finalize BLOCK with FACE and remove it from the live keyed registry.
Restore its header after any direct Markdown fontification that ran without
the registered jit-lock cleanup pass."
  (when-let* ((block block)
              (ov (pi-coding-agent--tool-block-overlay block)))
    (when-let* ((end-marker (pi-coding-agent--tool-block-end-marker block)))
      (set-marker-insertion-type end-marker nil))
    (overlay-put ov 'face face)
    (pi-coding-agent--tool-block-refresh-overlay block)
    (when-let* ((header-end
                 (marker-position
                  (pi-coding-agent--tool-block-header-end block))))
      (pi-coding-agent--restore-tool-properties
       (overlay-start ov) header-end))
    (pi-coding-agent--tool-block-unregister block)
    (when (eq pi-coding-agent--pending-tool-overlay ov)
      (setq pi-coding-agent--pending-tool-overlay nil)))
  block)

(defun pi-coding-agent--tool-block-delete (block)
  "Delete BLOCK's text and overlay, then remove it from live state."
  (when-let* ((block block)
              (ov (pi-coding-agent--tool-block-overlay block))
              (start (overlay-start ov))
              (end (overlay-end ov)))
    (let* ((previous-tool (and (> start (point-min))
                               (seq-find (lambda (other)
                                           (overlay-get other 'pi-coding-agent-tool-block))
                                         (overlays-at (1- start)))))
           (next-tool (and (< end (point-max))
                           (seq-find (lambda (other)
                                       (overlay-get other 'pi-coding-agent-tool-block))
                                     (overlays-at (1+ end)))))
           (delete-start start)
           (delete-end end)
           (inhibit-read-only t))
      (cond
       ((and next-tool (eq (char-after end) ?\n))
        (setq delete-end (1+ end)))
       ((and previous-tool (eq (char-before start) ?\n))
        (setq delete-start (1- start))))
      (pi-coding-agent--with-scroll-preservation
        (delete-region delete-start delete-end))
      (delete-overlay ov)
      (when-let* ((header-end (pi-coding-agent--tool-block-header-end block)))
        (set-marker header-end nil))
      (when-let* ((end-marker (pi-coding-agent--tool-block-end-marker block)))
        (set-marker end-marker nil))
      (pi-coding-agent--tool-block-unregister block)
      (when (eq pi-coding-agent--pending-tool-overlay ov)
        (setq pi-coding-agent--pending-tool-overlay nil)
        (when-let* ((last-block (car (last (pi-coding-agent--live-tool-blocks-in-order)))))
          (setq pi-coding-agent--pending-tool-overlay
                (pi-coding-agent--tool-block-overlay last-block))))))
  nil)

(defun pi-coding-agent--tool-overlay-finalize (face &optional block)
  "Finalize BLOCK, or the current pending tool block, with FACE."
  (pi-coding-agent--tool-block-finalize
   (or block (pi-coding-agent--current-tool-block))
   face))

(defun pi-coding-agent--pretty-print-json (plist-data)
  "Return PLIST-DATA as a 2-space indented JSON string, or nil.
Handles the plist/vector representation from `json-parse-string'
with `:object-type \\='plist'.  Returns nil when PLIST-DATA is nil."
  (when plist-data
    (require 'json)
    ;; json-serialize is fast (C) but has no pretty-print option;
    ;; json-encode supports it, but needs alists — so we round-trip.
    (let* ((compact (json-serialize plist-data))
           (parsed (json-parse-string compact :object-type 'alist))
           (json-encoding-pretty-print t)
           (json-encoding-default-indentation "  "))
      (json-encode parsed))))

(defun pi-coding-agent--propertize-details-region (details-json)
  "Return DETAILS-JSON as a details section marked as metadata.
The details payload keeps tool-output styling while setting
`pi-coding-agent-no-fontify' so explicit markdown fontification
can safely skip this region."
  (propertize (concat "**Details**\n" details-json)
              'font-lock-face 'pi-coding-agent-tool-output
              'pi-coding-agent-no-fontify t))

(defun pi-coding-agent--tool-header (tool-name args &optional preview-state)
  "Return propertized header for tool TOOL-NAME with ARGS.
The tool name prefix uses `pi-coding-agent-tool-name' face and
the arguments use `pi-coding-agent-tool-command' face.
Built-in tools show specialized formats (e.g., \"$ cmd\" for bash).
Generic tools show JSON args: compact when the full header fits
within `fill-column', pretty-printed otherwise.
When PREVIEW-STATE is `streaming', generic tools show only their
name and do not parse or pretty-print ARGS.  Built-in tools ignore
PREVIEW-STATE and keep their compact streaming headers.
Uses `font-lock-face' to survive tree-sitter refontification."
  (let* ((raw-tool-name tool-name)
         (tool-name (or (pi-coding-agent--tool-display-value-string
                         tool-name "tool")
                        "tool"))
         (path (pi-coding-agent--tool-display-path-string
                (pi-coding-agent--tool-arg-path args))))
    (pcase raw-tool-name
      ("bash"
       (let ((cmd (pi-coding-agent--tool-display-value-string
                   (pi-coding-agent--tool-arg-get args :command)
                   "...")))
         (concat (propertize "$" 'font-lock-face 'pi-coding-agent-tool-name)
                 (propertize (concat " " cmd) 'font-lock-face 'pi-coding-agent-tool-command))))
      ((or "read" "write" "edit")
       (concat (propertize tool-name 'font-lock-face 'pi-coding-agent-tool-name)
               (propertize (concat " " (or path "...")) 'font-lock-face 'pi-coding-agent-tool-command)))
      (_
       (let ((name (propertize tool-name 'font-lock-face 'pi-coding-agent-tool-name)))
         (if (eq preview-state 'streaming)
             name
           (let* ((large-field-p
                   (seq-some
                    (lambda (key)
                      (pi-coding-agent--tool-arg-member args key))
                    '(:content :body :payload :data)))
                  (json-pretty
                   (and (not large-field-p)
                        (condition-case nil
                            (when-let* ((json
                                        (pi-coding-agent--pretty-print-json args)))
                              (pi-coding-agent--escape-control-chars-for-display
                               json t))
                          (error nil))))
                  (json-compact
                   (when json-pretty
                     (mapconcat #'string-trim
                                (split-string json-pretty "\n") " ")))
                  (json
                   (cond
                    ((null json-pretty) nil)
                    ((<= (+ (length tool-name) 1 (length json-compact))
                         fill-column)
                     json-compact)
                    (t json-pretty)))
                  (summary (and (not json)
                                (pi-coding-agent--tool-generic-summary args)))
                  (display (or json summary)))
             (if (or (null display) (string-empty-p display))
                 name
               (concat name
                       (propertize (concat " " display)
                                   'font-lock-face
                                   'pi-coding-agent-tool-command))))))))))

(defun pi-coding-agent--display-tool-start
    (tool-name args &optional tool-call-id order preview-state path-metadata-policy)
  "Insert a tool header for TOOL-NAME with ARGS and return its live block.
When TOOL-CALL-ID is non-nil, register the block in the keyed live
registry.  ORDER records ordering metadata for future reconciliation.
When PREVIEW-STATE is `streaming', generic tool headers omit ARGS.
PATH-METADATA-POLICY is forwarded to `pi-coding-agent--tool-block-create'."
  (pi-coding-agent--tool-block-create
   tool-name args tool-call-id order preview-state path-metadata-policy))

(defun pi-coding-agent--display-tool-update-header
    (tool-name args &optional block preview-state)
  "Update BLOCK's header for TOOL-NAME with ARGS.
When BLOCK is nil, fall back to the current compatibility tool block.
Replaces the header text when it has changed (e.g., when authoritative
args arrive at tool_execution_start after streaming placeholder).
When PREVIEW-STATE is `streaming', generic tool headers omit ARGS."
  (when-let* ((block (or block (pi-coding-agent--current-tool-block)))
              (ov (pi-coding-agent--tool-block-overlay block))
              (ov-start (overlay-start ov))
              (header-end (pi-coding-agent--tool-block-header-end block)))
    (let ((new-header (pi-coding-agent--tool-header tool-name args preview-state))
          (header-limit (1- (marker-position header-end))))
      (when (<= ov-start header-limit)
        (let ((old-header (buffer-substring-no-properties ov-start header-limit)))
          (unless (string= old-header (substring-no-properties new-header))
            (let ((inhibit-read-only t))
              (pi-coding-agent--with-scroll-preservation
                (save-excursion
                  (goto-char ov-start)
                  (delete-region ov-start header-limit)
                  (insert new-header)
                  ;; Keep HEADER-END after the preserved newline that separates
                  ;; header and body.  The marker already tracks that boundary
                  ;; across the delete/insert above; resetting it here would
                  ;; move it before the newline and glue future body content to
                  ;; the header.
                  (pi-coding-agent--tool-block-refresh-overlay block))))))))))

(defun pi-coding-agent--message-tool-calls (message)
  "Return MESSAGE toolCall content blocks in assistant source order.
Each element is a plist `(:content-index N :tool-call TOOL-CALL)'."
  (let ((content-vec (plist-get message :content))
        (tool-calls nil))
    (when (vectorp content-vec)
      (dotimes (content-index (length content-vec))
        (let ((block (aref content-vec content-index)))
          (when (equal (plist-get block :type) "toolCall")
            (push (list :content-index content-index
                        :tool-call block)
                  tool-calls)))))
    (nreverse tool-calls)))

(defun pi-coding-agent--reconcile-toolcall-preview-block
    (content-index tool-call &optional event-type event-content-index)
  "Create or update the preview block for TOOL-CALL at CONTENT-INDEX.
EVENT-TYPE and EVENT-CONTENT-INDEX identify the content block whose
streaming state changed."
  (let* ((tool-call-id (plist-get tool-call :id))
         (tool-name (plist-get tool-call :name))
         (args (plist-get tool-call :arguments))
         (event-entry-p (or (null event-content-index)
                            (equal event-content-index content-index)))
         (streaming-p (member event-type '("toolcall_start" "toolcall_delta")))
         (preview-state (and streaming-p 'streaming))
         (existing-block (pi-coding-agent--tool-block-get tool-call-id))
         (block (or existing-block
                    (pi-coding-agent--display-tool-start
                     tool-name args tool-call-id content-index preview-state
                     'defer))))
    (setq pi-coding-agent--pending-tool-overlay
          (pi-coding-agent--tool-block-overlay block))
    (when (and existing-block event-entry-p)
      (pi-coding-agent--display-tool-update-header
       tool-name args block preview-state))
    (when (and event-entry-p (equal tool-name "write"))
      (let ((content-entry (pi-coding-agent--tool-arg-member args :content)))
        (when content-entry
          (pi-coding-agent--display-tool-streaming-text
           (or (pi-coding-agent--tool-arg-get args :content) "")
           pi-coding-agent-tool-preview-lines
           (pi-coding-agent--path-to-language
            (pi-coding-agent--tool-path-string
             (pi-coding-agent--tool-arg-path args)))
           block))))
    block))

(defun pi-coding-agent--prune-stale-toolcall-previews (tool-call-ids)
  "Drop keyed live preview blocks whose IDs are absent from TOOL-CALL-IDS."
  (dolist (block (pi-coding-agent--live-tool-blocks-in-order))
    (when-let* ((tool-call-id (pi-coding-agent--tool-block-tool-call-id block)))
      (unless (member tool-call-id tool-call-ids)
        (pi-coding-agent--tool-block-delete block)))))

(defun pi-coding-agent--reconcile-toolcall-previews
    (message &optional event-type event-content-index)
  "Reconcile live preview blocks from assistant MESSAGE content.
EVENT-TYPE and EVENT-CONTENT-INDEX identify the toolcall block whose
streaming state changed."
  (let* ((entries (pi-coding-agent--message-tool-calls message))
         (tool-call-ids (delq nil (mapcar (lambda (entry)
                                            (plist-get (plist-get entry :tool-call) :id))
                                          entries))))
    (if (pi-coding-agent--tool-activity-grouped-mode-p)
        (if (pi-coding-agent--segmented-progress-p)
            (pi-coding-agent--activity-reconcile-canonical
             message event-content-index)
          (dolist (entry entries)
            (let ((tool-call (plist-get entry :tool-call)))
              (pi-coding-agent--activity-start-tool
               (plist-get tool-call :id)
               (plist-get tool-call :name)
               (plist-get tool-call :arguments)
               t))))
      (when (pi-coding-agent--segmented-progress-p)
        (pi-coding-agent--activity-reconcile-canonical message event-content-index))
      (pi-coding-agent--prune-stale-toolcall-previews tool-call-ids)
      (dolist (entry entries)
        (pi-coding-agent--reconcile-toolcall-preview-block
         (plist-get entry :content-index)
         (plist-get entry :tool-call)
         event-type
         event-content-index)))))

(defun pi-coding-agent--extract-text-from-content (content-blocks)
  "Extract text from CONTENT-BLOCKS vector efficiently.
Returns the concatenated text from all text blocks.
Optimized for the common case of a single text block."
  (if (and (vectorp content-blocks) (> (length content-blocks) 0))
      (let ((first-block (aref content-blocks 0)))
        (if (and (= (length content-blocks) 1)
                 (equal (plist-get first-block :type) "text"))
            ;; Fast path: single text block (common case)
            (pi-coding-agent--render-safe-string
             (plist-get first-block :text))
          ;; Slow path: multiple blocks, need to filter and concat
          (mapconcat (lambda (c)
                       (if (equal (plist-get c :type) "text")
                           (pi-coding-agent--render-safe-string
                            (plist-get c :text))
                         ""))
                     content-blocks "")))
    ""))

(defun pi-coding-agent--extract-user-message-text (content)
  "Extract text from user message CONTENT.
CONTENT is a vector of content blocks from a user message.
Returns the concatenated text, or nil if empty."
  (let ((text (pi-coding-agent--extract-text-from-content content)))
    (unless (string-empty-p text) text)))

(defun pi-coding-agent--extract-user-message-display (content &optional defer)
  "Return visible user CONTENT with one rendered marker per native image.
When DEFER is non-nil, defer image-spec creation to the chat jit pass."
  (let ((blocks (if (vectorp content) (append content nil) content))
        (parts nil))
    (dolist (block blocks)
      (pcase (plist-get block :type)
        ("text" (push (or (plist-get block :text) "") parts))
        ("image"
         (push (concat "\n"
                       (pi-coding-agent--output-image-marker block defer))
               parts))))
    (let ((display (apply #'concat (nreverse parts))))
      (unless (string-empty-p display) display))))

(defun pi-coding-agent--get-tail-lines (content n)
  "Get last N non-blank lines from CONTENT by scanning backward.
Blank lines are included in the returned content but do not count
toward N, so downstream consumers that strip blanks still get N
content lines.
Returns (TAIL-CONTENT . HAS-HIDDEN) where HAS-HIDDEN is non-nil
if there are earlier lines not included in TAIL-CONTENT.
This is O(k) where k is the size of the tail, not O(n) like `split-string'."
  (let* ((len (length content))
         (pos len)
         (newlines-found 0))
    (cond
     ((= len 0)
      (cons "" nil))
     ((<= n 0)
      (cons "" (not (string-empty-p (string-trim-right content "\n+")))))
     (t
      ;; Skip trailing newlines
      (while (and (> pos 0) (eq (aref content (1- pos)) ?\n))
        (setq pos (1- pos)))
      ;; Find N newlines from the end, skipping blank-line boundaries.
      ;; A newline at `pos' leads to a blank line when content[pos+1]
      ;; is also a newline — that boundary doesn't add a content line.
      (while (and (> pos 0) (< newlines-found n))
        (setq pos (1- pos))
        (when (and (eq (aref content pos) ?\n)
                   (not (eq (aref content (1+ pos)) ?\n)))
          (setq newlines-found (1+ newlines-found))))
      ;; Adjust pos to start after the Nth newline
      (when (and (> pos 0) (eq (aref content pos) ?\n))
        (setq pos (1+ pos)))
      ;; Return tail and whether there's hidden content
      (cons (substring content pos) (> pos 0))))))

(defun pi-coding-agent--tool-block-replace-body
    (block display-content show-hidden-indicator lang)
  "Replace BLOCK body with DISPLAY-CONTENT.
SHOW-HIDDEN-INDICATOR adds the collapsed-output hint line.
LANG is passed to `pi-coding-agent--wrap-in-src-block' for fence construction."
  (when-let* ((block block)
              (header-end (pi-coding-agent--tool-block-header-end block))
              (end-marker (pi-coding-agent--tool-block-end-marker block)))
    (let ((inhibit-read-only t))
      (pi-coding-agent--with-scroll-preservation
        (save-excursion
          (goto-char (marker-position header-end))
          (delete-region (marker-position header-end)
                         (marker-position end-marker))
          (when show-hidden-indicator
            (insert (propertize "... (earlier output)\n"
                                'face
                                'pi-coding-agent-collapsed-indicator)))
          (unless (string-empty-p display-content)
            (insert (pi-coding-agent--wrap-in-src-block
                     display-content lang)
                    "\n"))
          (set-marker end-marker (point))
          (pi-coding-agent--tool-block-refresh-overlay block))))))

(defun pi-coding-agent--display-tool-streaming-text
    (raw-text max-lines &optional lang block)
  "Display RAW-TEXT as streaming content in BLOCK.
Shows a rolling tail truncated to MAX-LINES visual lines.
When BLOCK is nil, fall back to the current compatibility tool block.

When LANG is non-nil, wrap the tail in a markdown fenced code block so
that `md-ts-mode' language injection handles syntax highlighting.
Skips redraw when only the trailing partial line changed (the preview
shows complete lines only)."
  (let ((raw-text (pi-coding-agent--render-safe-string raw-text)))
    (when-let* ((block (or block (pi-coding-agent--current-tool-block))))
      (let* (;; For language-aware streaming, only show complete lines
             ;; (exclude trailing partial line) to keep the preview
             ;; stable across partial-token deltas.
             (complete-text
              (if (and lang (not (string-suffix-p "\n" raw-text)))
                  (let ((last-nl (cl-position ?\n raw-text :from-end t)))
                    (if last-nl (substring raw-text 0 (1+ last-nl)) ""))
                raw-text))
             (tail-result (pi-coding-agent--get-tail-lines complete-text max-lines))
             (tail-content (or (car tail-result) ""))
             (has-hidden (cdr tail-result))
             (truncation (pi-coding-agent--truncate-to-visual-lines
                          tail-content max-lines
                          (pi-coding-agent--chat-display-width)))
             (display-content
              (string-trim-right
               (or (plist-get truncation :content) "")
               "\n+"))
             (show-hidden-indicator
              (or has-hidden
                  (> (plist-get truncation :hidden-lines) 0)))
             (cache-key (if show-hidden-indicator
                            (concat "H:" display-content)
                          display-content))
             (last-tail (pi-coding-agent--tool-block-last-tail block)))
        (unless (equal cache-key last-tail)
          (pi-coding-agent--tool-block-replace-body
           block display-content show-hidden-indicator lang)
          (pi-coding-agent--tool-block-set-last-tail block cache-key))))))

(defun pi-coding-agent--display-tool-update (partial-result &optional block)
  "Display PARTIAL-RESULT as streaming output in BLOCK.
When BLOCK is nil, fall back to the current compatibility tool block.
PARTIAL-RESULT has the same structure as a tool result plist with
`:content'.  Extracts text from content blocks and delegates to
`pi-coding-agent--display-tool-streaming-text'."
  (when partial-result
    (if (pi-coding-agent--tool-activity-hidden-mode-p)
        (pi-coding-agent--display-tool-running-line
         (or block (pi-coding-agent--current-tool-block)))
      (let* ((content-blocks (plist-get partial-result :content))
             (raw-output (pi-coding-agent--extract-text-from-content content-blocks)))
        (pi-coding-agent--display-tool-streaming-text
         raw-output pi-coding-agent-bash-preview-lines nil block)))))

(defun pi-coding-agent--markdown-fence-delimiter (content)
  "Return a markdown fence delimiter safe for CONTENT.
Uses triple backticks by default.  If CONTENT contains triple-backtick
runs, uses a tilde fence longer than any tilde run in CONTENT."
  (let ((text (or content "")))
    (if (string-match-p "```+" text)
        (let ((max-tilde-run 0)
              (pos 0))
          (while (string-match "~+" text pos)
            (setq max-tilde-run
                  (max max-tilde-run
                       (- (match-end 0) (match-beginning 0))))
            (setq pos (match-end 0)))
          (make-string (max 3 (1+ max-tilde-run)) ?~))
      "```")))

(defun pi-coding-agent--wrap-in-src-block (content lang)
  "Wrap CONTENT in a markdown fenced code block with LANG.
Returns markdown string for syntax highlighting."
  (let ((fence (pi-coding-agent--markdown-fence-delimiter content)))
    (format "%s%s\n%s\n%s" fence (or lang "") content fence)))

(defun pi-coding-agent--display-tool-end-legacy
    (tool-name args content details is-error &optional block)
  "Display result for TOOL-NAME and finalize BLOCK.
ARGS contains tool arguments, CONTENT is a list of content blocks.
DETAILS contains tool-specific data (e.g., a diff for the edit tool);
for generic tools, non-nil DETAILS are rendered below the content.
IS-ERROR indicates failure.
When BLOCK is nil, fall back to the current compatibility tool block and,
if none exists, render the result at point without a live overlay."
  (let* ((block (or block (pi-coding-agent--current-tool-block)))
         (is-error (eq t is-error))
         (content-blocks (pi-coding-agent--content-block-list content))
         (text-blocks (seq-filter (lambda (c) (equal (plist-get c :type) "text"))
                                  content-blocks))
         (raw-output (mapconcat (lambda (c)
                                  (pi-coding-agent--render-safe-string
                                   (plist-get c :text)))
                                text-blocks "\n"))
         ;; Determine language for syntax highlighting
         (lang (pi-coding-agent--path-to-language
                (pi-coding-agent--tool-path-string
                 (pi-coding-agent--tool-arg-path args))))
         (edit-diff (and (equal tool-name "edit")
                         (pi-coding-agent--tool-arg-get details :diff)))
         ;; For edit tool with a string diff, we'll apply diff overlays after insertion.
         (is-edit-diff (and (not is-error)
                            (stringp edit-diff)))
         (display-content
          (ansi-color-filter-apply
           (pi-coding-agent--render-safe-string
            (pcase tool-name
              ("edit" (or edit-diff raw-output))
              ("write" (or (pi-coding-agent--tool-arg-get args :content)
                           raw-output))
              ((or "bash" "read") raw-output)
              (_ (if-let* ((details-json
                           (pi-coding-agent--pretty-print-json details)))
                     (concat raw-output "\n\n"
                             (pi-coding-agent--propertize-details-region
                              details-json))
                   raw-output))))))
         (preview-limit (pcase tool-name
                          ("bash" pi-coding-agent-bash-preview-lines)
                          (_ pi-coding-agent-tool-preview-lines)))
         ;; Use visual line truncation with byte limit
         (width (pi-coding-agent--chat-display-width))
         (truncation (pi-coding-agent--truncate-to-visual-lines
                      display-content preview-limit width))
         (hidden-count (plist-get truncation :hidden-lines))
         (needs-collapse (> hidden-count 0))
         (inhibit-read-only t))
    (pi-coding-agent--with-scroll-preservation
      (save-excursion
        (if block
            (let* ((header-end (pi-coding-agent--tool-block-header-end block))
                   (end-marker (pi-coding-agent--tool-block-end-marker block)))
              (goto-char (marker-position header-end))
              (delete-region (marker-position header-end)
                             (marker-position end-marker))
              (if needs-collapse
                  ;; Long output: show preview with toggle button.
                  (let ((preview-content (plist-get truncation :content)))
                    (pi-coding-agent--insert-tool-content-with-toggle
                     preview-content display-content lang is-edit-diff hidden-count nil))
                ;; Short output: show all without toggle.
                (pi-coding-agent--insert-rendered-tool-content
                 (string-trim-right display-content "\n+")
                 lang
                 is-edit-diff))
              (set-marker end-marker (point))
              (pi-coding-agent--tool-block-refresh-overlay block)
              ;; Note: no [error] badge — error content in the block is sufficient,
              ;; and the overlay face already shifts to pi-coding-agent-tool-block-error.
              (when (and (equal tool-name "read")
                         (pi-coding-agent--tool-arg-offset args))
                (pi-coding-agent--tool-block-set-offset
                 block (pi-coding-agent--tool-arg-offset args)))
              (when-let* ((line-map (plist-get truncation :line-map)))
                (pi-coding-agent--tool-block-set-line-map block line-map))
              (pi-coding-agent--tool-overlay-finalize
               (if is-error 'pi-coding-agent-tool-block-error
                 'pi-coding-agent-tool-block)
               block)
              (when (eobp)
                (insert "\n")))
          (progn
            (goto-char (point-max))
            (if needs-collapse
                (let ((preview-content (plist-get truncation :content)))
                  (pi-coding-agent--insert-tool-content-with-toggle
                   preview-content display-content lang is-edit-diff hidden-count nil))
              (pi-coding-agent--insert-rendered-tool-content
               (string-trim-right display-content "\n+")
               lang
               is-edit-diff))
            (insert "\n")))))))

(defun pi-coding-agent--tool-summary-record
    (tool-call-id tool-name args content details is-error)
  "Build a lightweight summary record for one completed tool."
  (let* ((bounded (pi-coding-agent--tool-result-prefix content))
         (raw (car bounded))
         (error-p (eq is-error t))
         (lines (unless (cdr bounded) (pi-coding-agent--tool-text-line-count raw)))
         (path (pi-coding-agent--tool-path-string
                (pi-coding-agent--tool-arg-path args)))
         (first-line (pi-coding-agent--first-nonempty-line raw))
         (command (pi-coding-agent--tool-arg-get args :command))
         (detail-locator (list :tool-call-id tool-call-id))
         summary)
    (setq summary
          (pi-coding-agent--single-line-preview
           (if error-p
               (format "failed · %s"
                       (pi-coding-agent--tool-error-summary raw details))
             (pcase tool-name
               ("edit"
                (let* ((diff (pi-coding-agent--tool-arg-get details :diff))
                       (counts (pi-coding-agent--tool-diff-counts diff)))
                  (format "+%d -%d" (car counts) (cdr counts))))
               ("write"
                (let ((written (or (pi-coding-agent--tool-arg-get args :content)
                                   "")))
                  (format "%s · %s"
                          (pi-coding-agent--line-count-label
                           (pi-coding-agent--tool-text-line-count written))
                          (pi-coding-agent--tool-byte-label written))))
               ("read"
                (let* ((offset (pi-coding-agent--tool-arg-offset args))
                       (end (and offset lines (> lines 0) (+ offset lines -1))))
                  (format "%s%s"
                          (if offset
                              (format "L%d-L%d · " offset (or end offset))
                            "")
                          (pi-coding-agent--line-count-label lines))))
               ("bash"
                (if first-line
                    (format "%s · %s"
                            (pi-coding-agent--line-count-label lines) first-line)
                  (pi-coding-agent--line-count-label lines)))
               (_
                (let ((args-summary (pi-coding-agent--tool-generic-summary args))
                      (details-summary
                       (pi-coding-agent--tool-generic-summary details)))
                  (string-join
                   (delq nil
                         (list (unless (string-empty-p args-summary) args-summary)
                               (unless (string-empty-p details-summary)
                                 (concat "result " details-summary))))
                   " · ")))))))
    (list :tool-call-id tool-call-id
          :tool-name tool-name
          :error error-p
          :path path
          :command (and (stringp command) command)
          :offset (pi-coding-agent--tool-arg-offset args)
          :line-count lines
          :summary summary
          :images (pi-coding-agent--tool-result-images content)
          :detail-locator detail-locator)))

;;;; Turn Tool Activity

(defun pi-coding-agent--tool-result-prefix (content)
  "Return (PREFIX . TRUNCATED) without formatting full tool CONTENT."
  (let ((remaining pi-coding-agent--tool-summary-error-bytes) chunks truncated)
    (catch 'full
      (dolist (block (pi-coding-agent--content-block-list content))
        (when (equal (plist-get block :type) "text")
          (let ((text (plist-get block :text)))
            (when (stringp text)
              (if (> (length text) remaining)
                  (progn (push (substring text 0 remaining) chunks)
                         (setq truncated t) (throw 'full nil))
                (push text chunks)
                (setq remaining (max 0 (- remaining (length text) 1)))))))))
    (cons (string-join (nreverse chunks) "\n") truncated)))

(defun pi-coding-agent--tool-error-summary (prefix details)
  "Extract an explicit error from bounded PREFIX or structured DETAILS."
  (let ((structured (or (pi-coding-agent--tool-arg-get details :errorMessage)
                        (pi-coding-agent--tool-arg-get details :error)))
        (code (pi-coding-agent--tool-arg-get details :exitCode)))
    (or (and (stringp structured)
             (pi-coding-agent--first-nonempty-line structured))
        (let ((case-fold-search t))
          (when (string-match
                 "^.*\\(?:error\\|exception\\|fatal\\|permission denied\\|not found\\|fail\\(?:ed\\|ure\\)\\|exit code [1-9][0-9]*\\).*$"
                 prefix)
            (pi-coding-agent--first-nonempty-line (match-string 0 prefix))))
        (and code (format "exit %s" code))
        "tool call failed")))

(cl-defstruct (pi-coding-agent--activity-record
               (:constructor pi-coding-agent--make-activity-record))
  turn-id
  segment-ordinal
  segments
  current-segment
  (tool-segments (make-hash-table :test 'equal))
  (canonical-index 0)
  start-marker
  end-marker
  rendered-text
  history-dirty
  expanded
  live
  detail-tool-call-id
  tools
  calls
  running
  (started 0)
  (completed 0)
  (bash 0)
  (mcp 0)
  (other 0)
  failed
  file-counts
  added
  removed
  test-passed
  test-failed
  (read-counts (make-hash-table :test 'equal)))

(defun pi-coding-agent--tool-activity-mode ()
  "Return the effective tool activity display mode.
The former `hidden' value is a compatibility alias for `grouped'."
  (let ((mode (or pi-coding-agent--tool-activity-display
                  pi-coding-agent-tool-activity-display)))
    (if (eq mode 'hidden) 'grouped mode)))

(defun pi-coding-agent--tool-activity-grouped-mode-p ()
  "Return non-nil when tool activity is grouped by user turn."
  (eq (pi-coding-agent--tool-activity-mode) 'grouped))

(defun pi-coding-agent--ensure-activity-state ()
  "Ensure buffer-local grouped activity indexes exist."
  (unless (hash-table-p pi-coding-agent--activity-table)
    (setq pi-coding-agent--activity-table (make-hash-table :test 'equal)))
  (unless (hash-table-p pi-coding-agent--tool-activity-index)
    (setq pi-coding-agent--tool-activity-index
          (make-hash-table :test 'equal))))

(defun pi-coding-agent--initialize-history-activity ()
  "Initialize grouped activity once for the current history replay."
  (pi-coding-agent--ensure-activity-state)
  (cl-incf pi-coding-agent--history-activity-initializations))

(defun pi-coding-agent--activity-begin-turn ()
  "Allocate and select the next stable activity turn identity."
  (pi-coding-agent--ensure-activity-state)
  (setq pi-coding-agent--current-activity-turn
        (prog1 pi-coding-agent--activity-turn-counter
          (setq pi-coding-agent--activity-turn-counter
                (1+ pi-coding-agent--activity-turn-counter)))))

(defun pi-coding-agent--activity-current-turn ()
  "Return the current activity turn, allocating an orphan turn if needed."
  (or pi-coding-agent--current-activity-turn
      (pi-coding-agent--activity-begin-turn)))

(defun pi-coding-agent--activity-record-for-turn (turn-id &optional create)
  "Return activity record for TURN-ID, creating it when CREATE is non-nil."
  (pi-coding-agent--ensure-activity-state)
  (or (gethash turn-id pi-coding-agent--activity-table)
      (when create
        (let ((record
               (pi-coding-agent--make-activity-record
                :turn-id turn-id
                :history-dirty nil
                :expanded nil
                :live nil
                :detail-tool-call-id nil
                :tools nil
                :calls 0
                :running nil
                :failed 0
                :file-counts (make-hash-table :test 'equal)
                :read-counts (make-hash-table :test 'equal)
                :added 0
                :removed 0
                :test-passed 0
                :test-failed 0)))
          (puthash turn-id record pi-coding-agent--activity-table)
          record))))

(defun pi-coding-agent--activity-record-for-tool (tool-call-id)
  "Return the activity record owning TOOL-CALL-ID."
  (when (and tool-call-id
             (hash-table-p pi-coding-agent--tool-activity-index))
    (when-let* ((turn-id
                 (gethash tool-call-id pi-coding-agent--tool-activity-index)))
      (let ((turn (pi-coding-agent--activity-record-for-turn turn-id)))
        (or (gethash tool-call-id
                     (pi-coding-agent--activity-record-tool-segments turn))
            turn)))))

(defun pi-coding-agent--activity-projections (turn)
  "Return TURN's projected records, without changing its identity."
  (or (pi-coding-agent--activity-record-segments turn) (list turn)))

(defun pi-coding-agent--activity-own-tool (turn tool-call-id)
  "Return the projection owning TOOL-CALL-ID, allocating in TURN if needed."
  (if (not (and (pi-coding-agent--segmented-progress-p)
                (pi-coding-agent--tool-activity-grouped-mode-p)))
      turn
    (or (gethash tool-call-id (pi-coding-agent--activity-record-tool-segments turn))
        (let ((segment
               (or (pi-coding-agent--activity-record-current-segment turn)
                   (let ((new (pi-coding-agent--make-activity-record
                               :turn-id (pi-coding-agent--activity-record-turn-id turn)
                               :segment-ordinal
                               (1+ (length (pi-coding-agent--activity-record-segments turn)))
                               :calls 0 :failed 0 :added 0 :removed 0
                               :test-passed 0 :test-failed 0
                               :file-counts (make-hash-table :test 'equal))))
                     (setf (pi-coding-agent--activity-record-segments turn)
                           (append (pi-coding-agent--activity-record-segments turn)
                                   (list new))
                           (pi-coding-agent--activity-record-current-segment turn) new)
                     new))))
          (puthash tool-call-id segment
                   (pi-coding-agent--activity-record-tool-segments turn))
          segment))))

(defun pi-coding-agent--activity-publish-progress (turn)
  "Publish authoritative TURN counts for a live semantic event."
  (when (and (pi-coding-agent--segmented-progress-p)
             (equal (pi-coding-agent--activity-record-turn-id turn)
                    pi-coding-agent--current-activity-turn)
             (not (pi-coding-agent--history-postprocessing-deferred-p)))
    (let* ((aggregate (pi-coding-agent--activity-aggregates turn))
           (running (plist-get aggregate :running)))
      (pi-coding-agent--update-progress
       aggregate (and (= (length running) 1) (car running))))))

(defun pi-coding-agent--activity-text-boundary (text &optional live)
  "Close the current tool segment for nonblank canonical TEXT.
LIVE requests an event-sampled progress update; history only flushes its row."
  (when (and (pi-coding-agent--segmented-progress-p)
             (stringp text) (string-match-p "[^[:space:]]" text)
             pi-coding-agent--current-activity-turn)
    (when-let* ((turn (pi-coding-agent--activity-record-for-turn
                      pi-coding-agent--current-activity-turn))
                (segment (pi-coding-agent--activity-record-current-segment turn)))
      (pi-coding-agent--activity-flush-history-record segment)
      (setf (pi-coding-agent--activity-record-current-segment turn) nil)
      (when live (pi-coding-agent--activity-publish-progress turn)))))

(defun pi-coding-agent--activity-reset-canonical-cursor ()
  "Reset the current message's canonical cursor, not its tool segment."
  (when pi-coding-agent--current-activity-turn
    (when-let* ((turn (pi-coding-agent--activity-record-for-turn
                      pi-coding-agent--current-activity-turn)))
      (setf (pi-coding-agent--activity-record-canonical-index turn) 0))))

(defun pi-coding-agent--activity-reconcile-canonical (message &optional index)
  "Assign new blocks in canonical MESSAGE through INDEX in source order.
The existing preview reconciliation cursor avoids revisiting earlier text
boundaries; repeated tool snapshots only refine pending call metadata."
  (let* ((turn (pi-coding-agent--activity-record-for-turn
                (pi-coding-agent--activity-current-turn) t))
         (content (pi-coding-agent--content-block-list (plist-get message :content)))
         (limit (min (length content) (if (integerp index) (1+ index) (length content))))
         (cursor (pi-coding-agent--activity-record-canonical-index turn)))
    (cl-loop for block in content for ordinal from 0 below limit do
             (pcase (plist-get block :type)
               ("text" (when (or (>= ordinal cursor)
                                 (and (= ordinal (1- cursor))
                                      (equal ordinal index)))
                         ;; Revisit only the newest text block: whitespace
                         ;; may acquire its first nonblank delta later.
                         (pi-coding-agent--activity-text-boundary
                          (plist-get block :text) t)))
               ("toolCall"
                (when (or (>= ordinal cursor) (equal ordinal index))
                  (pi-coding-agent--activity-start-tool
                   (plist-get block :id) (plist-get block :name)
                   (plist-get block :arguments) t t block)))))
    (setf (pi-coding-agent--activity-record-canonical-index turn)
          (max cursor limit))))

(defun pi-coding-agent--activity-tool (record tool-call-id)
  "Return TOOL-CALL-ID's lightweight record in activity RECORD."
  (seq-find
   (lambda (tool)
     (equal tool-call-id (plist-get tool :tool-call-id)))
   (pi-coding-agent--activity-record-tools record)))

(defun pi-coding-agent--activity-put-tool (record tool)
  "Insert or replace lightweight TOOL in activity RECORD."
  (let ((tool-call-id (plist-get tool :tool-call-id))
        (tools (pi-coding-agent--activity-record-tools record))
        old
        replaced)
    (setq tools
          (mapcar
           (lambda (existing)
             (if (equal tool-call-id
                        (plist-get existing :tool-call-id))
                 (progn
                   (setq replaced t
                         old existing)
                   tool)
               existing))
           tools))
    (unless replaced
      (setq tools (append tools (list tool)))
      (setf (pi-coding-agent--activity-record-calls record)
            (1+ (pi-coding-agent--activity-record-calls record))))
    (when old
      (pi-coding-agent--activity-adjust-aggregate record old -1))
    (pi-coding-agent--activity-adjust-aggregate record tool 1)
    (setf (pi-coding-agent--activity-record-tools record) tools)
    (when tool-call-id
      (puthash tool-call-id
               (pi-coding-agent--activity-record-turn-id record)
               pi-coding-agent--tool-activity-index))
    ;; Turn records stay authoritative.  Segments share these same light plists.
    (unless (pi-coding-agent--activity-record-segment-ordinal record)
      (when-let* ((segment
                   (gethash tool-call-id
                            (pi-coding-agent--activity-record-tool-segments record))))
        (pi-coding-agent--activity-put-tool segment tool)))
    tool))

(defun pi-coding-agent--activity-adjust-file-count (record path delta &optional read)
  "Adjust PATH's count in activity RECORD by DELTA."
  (when path
    (let* ((table (if read (pi-coding-agent--activity-record-read-counts record)
                    (pi-coding-agent--activity-record-file-counts record)))
           (count (+ (gethash path table 0) delta)))
      (if (> count 0)
          (puthash path count table)
        (remhash path table)))))

(defun pi-coding-agent--activity-adjust-aggregate (record tool delta)
  "Apply TOOL's aggregate contribution to RECORD using DELTA."
  (let ((tool-call-id (plist-get tool :tool-call-id)))
    (unless (eq (plist-get tool :status) 'pending)
      (cl-incf (pi-coding-agent--activity-record-started record) delta))
    (when (memq (plist-get tool :status) '(succeeded failed))
      (cl-incf (pi-coding-agent--activity-record-completed record) delta))
    (pcase (plist-get tool :classification)
      ('bash (cl-incf (pi-coding-agent--activity-record-bash record) delta))
      ('mcp (cl-incf (pi-coding-agent--activity-record-mcp record) delta))
      ('other (cl-incf (pi-coding-agent--activity-record-other record) delta)))
    (pcase (plist-get tool :status)
      ('running
       (if (> delta 0)
           (setf (pi-coding-agent--activity-record-running record)
                 (cons (cons tool-call-id
                             (or (plist-get tool :tool-name) "tool"))
                       (assoc-delete-all
                        tool-call-id
                        (pi-coding-agent--activity-record-running record))))
         (setf (pi-coding-agent--activity-record-running record)
               (assoc-delete-all
                tool-call-id
                (pi-coding-agent--activity-record-running record)))))
      ('failed
       (setf (pi-coding-agent--activity-record-failed record)
             (+ (pi-coding-agent--activity-record-failed record) delta))))
    (when (and (eq (plist-get tool :status) 'succeeded)
               (member (plist-get tool :tool-name) '("read" "edit" "write")))
      (pi-coding-agent--activity-adjust-file-count
       record (plist-get tool :path) delta
       (equal (plist-get tool :tool-name) "read")))
    (when (eq (plist-get tool :status) 'succeeded)
    (setf (pi-coding-agent--activity-record-added record)
          (+ (pi-coding-agent--activity-record-added record)
             (* delta (or (plist-get tool :added) 0)))
          (pi-coding-agent--activity-record-removed record)
          (+ (pi-coding-agent--activity-record-removed record)
             (* delta (or (plist-get tool :removed) 0)))))
    (pcase (plist-get tool :test-status)
      ('passed
       (setf (pi-coding-agent--activity-record-test-passed record)
             (+ (pi-coding-agent--activity-record-test-passed record)
                delta)))
      ('failed
       (setf (pi-coding-agent--activity-record-test-failed record)
             (+ (pi-coding-agent--activity-record-test-failed record)
                delta))))))

(defun pi-coding-agent--activity-test-status (details)
  "Return normalized structured test status from DETAILS, or nil."
  (let ((value (or (pi-coding-agent--tool-arg-get details :testStatus)
                   (pi-coding-agent--tool-arg-get details :test-status))))
    (cond
     ((memq value '(passed pass success)) 'passed)
     ((memq value '(failed fail error)) 'failed)
     ((and (stringp value)
           (string-match-p "\\`\\(?:pass\\|passed\\|success\\)\\'" value))
      'passed)
     ((and (stringp value)
           (string-match-p "\\`\\(?:fail\\|failed\\|error\\)\\'" value))
      'failed))))

(defun pi-coding-agent--activity-explicit-mcp-p (metadata)
  "Return non-nil for explicit MCP type in direct METADATA."
  (or (member (pi-coding-agent--tool-arg-get metadata :toolType) '("mcp" mcp))
      (member (pi-coding-agent--tool-arg-get metadata :tool-type) '("mcp" mcp))
      (eq (pi-coding-agent--tool-arg-get metadata :isMcp) t)))

(defun pi-coding-agent--activity-classification (name metadata)
  "Classify NAME from explicit METADATA, never from an MCP name prefix."
  (cond
   ((equal name "bash") 'bash)
   ((or (pi-coding-agent--activity-explicit-mcp-p metadata)
        (seq-some
         (lambda (key)
           (pi-coding-agent--activity-explicit-mcp-p
            (pi-coding-agent--tool-arg-get metadata key)))
         '(:metadata :registration :tool))) 'mcp)
   ((member name '("read" "edit" "write")) 'file)
   (t 'other)))

(defun pi-coding-agent--activity-completed-tool-record
    (tool-call-id tool-name args content details is-error &optional metadata)
  "Build one completed lightweight activity record for TOOL-CALL-ID.
TOOL-NAME and ARGS describe the call.  Full CONTENT and DETAILS remain in
canonical or transient pair storage; IS-ERROR records completion status.
METADATA supplies explicit tool classification."
  (let* ((summary-record
          (pi-coding-agent--tool-summary-record
           tool-call-id tool-name args content details is-error))
         (path-metadata
          (pi-coding-agent--tool-render-path-metadata
           (pi-coding-agent--tool-arg-path args)))
         (diff-counts
          (if (equal tool-name "edit")
              (pi-coding-agent--tool-diff-counts
               (pi-coding-agent--tool-arg-get details :diff))
            '(0 . 0)))
         (written
          (and (equal tool-name "write")
               (pi-coding-agent--tool-arg-get args :content))))
    ;; Native image blocks may contain large base64 payloads.  The activity
    ;; record keeps only the detail locator; canonical/transient data owns
    ;; the complete result.
    (setq summary-record (plist-put summary-record :images nil))
    (let ((record
           (append
            (list :status (if (eq is-error t) 'failed 'succeeded)
                  :classification (pi-coding-agent--activity-classification
                                   tool-name metadata)
                  :path (plist-get path-metadata :path)
                  :raw-path (plist-get path-metadata :raw-path)
                  :path-error (plist-get path-metadata :path-error)
                  :added (if (stringp written)
                             (pi-coding-agent--tool-text-line-count written)
                           (car diff-counts))
                  :removed (cdr diff-counts)
                  :test-status (pi-coding-agent--activity-test-status details))
            summary-record)))
      (plist-put record :target
                 (pi-coding-agent--tool-activity-target-label record)))))

(defun pi-coding-agent--activity-running-tool-record
    (tool-call-id tool-name args &optional metadata)
  "Build one running record for TOOL-CALL-ID, TOOL-NAME, and ARGS.
METADATA supplies explicit tool classification."
  (let* ((path-metadata
          (pi-coding-agent--tool-render-path-metadata
           (pi-coding-agent--tool-arg-path args)))
         (path (plist-get path-metadata :path))
         (command (pi-coding-agent--tool-arg-get args :command))
         (record (list :tool-call-id tool-call-id
                       :tool-name tool-name
                       :status 'running
                       :classification (pi-coding-agent--activity-classification
                                        tool-name metadata)
                       :path path
                       :raw-path (plist-get path-metadata :raw-path)
                       :path-error (plist-get path-metadata :path-error)
                       :command (and (stringp command) command)
                       :offset (pi-coding-agent--tool-arg-offset args)
                       :summary "running"
                       :added 0
                       :removed 0
                       :detail-locator (list :tool-call-id tool-call-id))))
    (plist-put record :target
               (pi-coding-agent--tool-activity-target-label record))))

(defun pi-coding-agent--activity-aggregates (record)
  "Return lightweight aggregate plist for activity RECORD."
  (list
   :calls (pi-coding-agent--activity-record-calls record)
   :running (mapcar #'cdr
                    (pi-coding-agent--activity-record-running record))
   :started (pi-coding-agent--activity-record-started record)
   :completed (pi-coding-agent--activity-record-completed record)
   :bash (pi-coding-agent--activity-record-bash record)
   :mcp (pi-coding-agent--activity-record-mcp record)
   :other (pi-coding-agent--activity-record-other record)
   :failed (pi-coding-agent--activity-record-failed record)
   :files
   (hash-table-count (pi-coding-agent--activity-record-file-counts record))
   :read (hash-table-count (pi-coding-agent--activity-record-read-counts record))
   :added (pi-coding-agent--activity-record-added record)
   :removed (pi-coding-agent--activity-record-removed record)
   :test-status
   (cond
    ((> (pi-coding-agent--activity-record-test-failed record) 0) 'failed)
    ((> (pi-coding-agent--activity-record-test-passed record) 0) 'passed))))

(defun pi-coding-agent--activity-summary-parts (record)
  "Return prioritized propertized summary parts for activity RECORD."
  (let* ((aggregate (pi-coding-agent--activity-aggregates record))
         (failed (plist-get aggregate :failed))
         (files (plist-get aggregate :files))
         (reads (plist-get aggregate :read))
         (segmented (pi-coding-agent--segmented-progress-p))
         (bash (plist-get aggregate :bash))
         (mcp (plist-get aggregate :mcp))
         (other (plist-get aggregate :other))
         (added (plist-get aggregate :added))
         (removed (plist-get aggregate :removed))
         (tests (plist-get aggregate :test-status))
         (running (plist-get aggregate :running))
         (calls (plist-get aggregate :calls))
         parts)
    (when (> failed 0)
      (push (propertize (format "%d call%s failed" failed (if (= failed 1) "" "s"))
                        'font-lock-face 'pi-coding-agent-activity-failed)
            parts))
    (when (eq tests 'failed)
      (push (propertize "tests failed"
                        'font-lock-face 'pi-coding-agent-activity-failed)
            parts))
    (when (> files 0)
      (push (propertize (format "edited %d" files)
                        'font-lock-face 'pi-coding-agent-activity-summary)
            parts))
    (when (or (> added 0) (> removed 0))
      (let (counts)
        (when (> added 0)
          (push (propertize (format "+%d" added)
                            'font-lock-face 'pi-coding-agent-activity-added)
                counts))
        (when (> removed 0)
          (push (propertize (format "-%d" removed)
                            'font-lock-face 'pi-coding-agent-activity-removed)
                counts))
        (push (concat "ops " (string-join (nreverse counts) " ")) parts)))
    (when (and segmented (> bash 0))
      (push (propertize (format "%d command%s" bash (if (= bash 1) "" "s"))
                        'font-lock-face 'pi-coding-agent-activity-summary) parts))
    (when (and segmented (> mcp 0))
      (push (propertize (format "MCP %d" mcp)
                        'font-lock-face 'pi-coding-agent-activity-summary) parts))
    (when (> reads 0)
      (push (propertize (format "read %d" reads)
                        'font-lock-face 'pi-coding-agent-activity-summary) parts))
    (pcase tests
      ('passed
       (push (propertize "tests passed"
                         'font-lock-face 'success)
             parts)))
    (when (and running (not segmented))
      (push (propertize
             (format "running %s" (car running))
             'font-lock-face 'pi-coding-agent-activity-running)
            parts))
    (when (and segmented (> other 0))
      (push (propertize (format "%d other" other)
                        'font-lock-face 'pi-coding-agent-activity-summary) parts))
    (push (propertize (format "%d call%s" calls (if (= calls 1) "" "s"))
                      'font-lock-face 'pi-coding-agent-activity-summary)
          parts)
    (nreverse parts)))

(defun pi-coding-agent--activity-line-budget ()
  "Return a conservative display-column budget for an activity row."
  (max 1
       (min pi-coding-agent--single-line-preview-columns
            (if-let* ((window (get-buffer-window (current-buffer) t)))
                (max 1 (- (window-body-width window) 2))
              pi-coding-agent--single-line-preview-columns))))

(defun pi-coding-agent--activity-group-text (record)
  "Return the one-line group text for activity RECORD."
  (let* ((legacy-live (and (pi-coding-agent--activity-record-live record)
                           (not (pi-coding-agent--segmented-progress-p))))
         (cue (cond
               ((pi-coding-agent--activity-record-expanded record) "▾")
               (legacy-live
                pi-coding-agent--activity-live-cue)
               (t "▸")))
         (cue-face
          (cond
           (legacy-live
            'pi-coding-agent-activity-running)
           ((or (> (pi-coding-agent--activity-record-failed record) 0)
                (> (pi-coding-agent--activity-record-test-failed record) 0))
            'pi-coding-agent-activity-failed)
           (t 'pi-coding-agent-activity-label)))
         (parts
          (if legacy-live
              (list (propertize "working"
                                'font-lock-face
                                'pi-coding-agent-activity-running))
            (pi-coding-agent--activity-summary-parts record)))
         (budget (pi-coding-agent--activity-line-budget))
         (result (pi-coding-agent--activity-row-text
                  cue 'tools nil cue-face))
         content)
    (catch 'full
      (dolist (part parts)
        (let* ((candidate-content
                (if content
                    (concat
                     content
                     (propertize " · "
                                 'font-lock-face
                                 'pi-coding-agent-activity-summary)
                     part)
                  part))
               (candidate
                (pi-coding-agent--activity-row-text
                 cue 'tools candidate-content cue-face)))
          (if (<= (string-width candidate) budget)
              (setq content candidate-content
                    result candidate)
            (throw 'full nil)))))
    (when (and (not content) (car parts)
               (<= (+ 2 (string-width (car parts))) budget))
      (setq content (car parts)
            result (concat (propertize cue 'font-lock-face cue-face) " " content)))
    (when (and (or (> (pi-coding-agent--activity-record-failed record) 0)
                   (> (pi-coding-agent--activity-record-test-failed record) 0))
               (not content)
               (not legacy-live))
      (setq result (if (>= budget 6) "failed" "!")))
    (propertize (truncate-string-to-width result budget nil nil "…")
                'help-echo (string-join parts " · "))))

(defun pi-coding-agent--activity-tool-prefix (cue cue-face)
  "Return the fixed-width tool-row prefix for CUE using CUE-FACE."
  (let* ((cue-text
          (and cue (propertize cue 'font-lock-face cue-face)))
         (prefix
          (if cue-text
              (concat
               (make-string
                (max 0
                     (- pi-coding-agent--activity-tool-indent-columns
                        (string-width cue-text)
                        1))
                ?\s)
               cue-text
               " ")
            (make-string pi-coding-agent--activity-tool-indent-columns ?\s))))
    (unless (= (string-width prefix)
               pi-coding-agent--activity-tool-indent-columns)
      (error "Activity tool prefix must occupy %d display columns"
             pi-coding-agent--activity-tool-indent-columns))
    prefix))

(defun pi-coding-agent--activity-tool-line (tool)
  "Return the one-line display text for lightweight TOOL."
  (let* ((status (plist-get tool :status))
         (cue (pcase status
                ('running pi-coding-agent--activity-live-cue)
                ('failed "!")
                (_ nil)))
         (name (or (plist-get tool :tool-name) "tool"))
         (target (plist-get tool :target))
         (target (unless (and (equal name "bash")
                              (equal target "cd"))
                   target))
         (summary (plist-get tool :summary))
         (text
          (concat (pi-coding-agent--activity-tool-prefix
                   cue
                   (if (eq status 'failed)
                       'pi-coding-agent-activity-failed
                     'pi-coding-agent-activity-running))
                  (propertize name
                              'font-lock-face
                              'pi-coding-agent-activity-tool-name)
                  (if (and target (not (string-empty-p target)))
                      (concat "  "
                              (propertize target
                                          'font-lock-face
                                          'pi-coding-agent-activity-summary))
                    "")
                  (if (and summary (not (string-empty-p summary)))
                      (concat " · "
                              (propertize summary
                                          'font-lock-face
                                          (if (eq status 'failed)
                                              'pi-coding-agent-activity-failed
                                            'pi-coding-agent-activity-summary)))
                    ""))))
    (truncate-string-to-width
     text (pi-coding-agent--activity-line-budget) nil nil "…")))

(defun pi-coding-agent--activity-propertize-region
    (start end turn-id &optional tool-call-id kind segment)
  "Attach TURN-ID, TOOL-CALL-ID, KIND and SEGMENT to START..END."
  (add-text-properties
   start end
   `(pi-coding-agent-activity-turn ,turn-id
     pi-coding-agent-activity-segment ,segment
     pi-coding-agent-activity-kind ,kind
     pi-coding-agent-activity-tool-call-id ,tool-call-id)))

(defun pi-coding-agent--activity-detail-line (tool text row)
  "Return TOOL's authoritative file line for detail TEXT at zero-based ROW."
  (pcase (plist-get tool :tool-name)
    ("read" (+ (or (plist-get tool :offset) 1) row))
    ("write" (1+ row))
    ("edit"
     (when (string-match
            "\\`[ +-] *\\([1-9][0-9]*\\)\\(?:[ \t]+\\|\\'\\)" text)
       (string-to-number (match-string 1 text))))))

(defun pi-coding-agent--activity-propertize-detail-lines
    (start end tool &optional indentation)
  "Attach TOOL navigation metadata to detail lines from START to END.
INDENTATION is the number of display-only prefix characters inserted before
each source line."
  (let ((row 0)
        (indentation (or indentation 0)))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (let* ((line-start (min end (+ (line-beginning-position) indentation)))
               (line-end (min end (line-end-position)))
               (text (buffer-substring-no-properties line-start line-end))
               (line (pi-coding-agent--activity-detail-line tool text row)))
          (add-text-properties
           (line-beginning-position) (min end (1+ (line-end-position)))
           `(pi-coding-agent-activity-detail-owned t
             pi-coding-agent-tool-path ,(plist-get tool :path)
             pi-coding-agent-tool-raw-path ,(plist-get tool :raw-path)
             pi-coding-agent-tool-path-error ,(plist-get tool :path-error)
             pi-coding-agent-tool-line ,line))
          (setq row (1+ row))
          (forward-line 1))))))

(defun pi-coding-agent--activity-insert-detail (record tool)
  "Insert expanded detail for TOOL in activity RECORD."
  (when-let* ((pair (pi-coding-agent--resolve-tool-detail-pair
                     (plist-get tool :tool-call-id)))
              (detail (pi-coding-agent--tool-detail-text pair)))
    (let ((start (point)))
      (insert
       (propertize
        (concat
         (replace-regexp-in-string "^" "    " detail)
         (unless (string-suffix-p "\n" detail) "\n"))
        'font-lock-face 'pi-coding-agent-tool-output
        'pi-coding-agent-no-fontify t))
      (pi-coding-agent--activity-propertize-region
       start (point)
       (pi-coding-agent--activity-record-turn-id record)
       (plist-get tool :tool-call-id)
       'detail (pi-coding-agent--activity-record-segment-ordinal record))
      (pi-coding-agent--activity-propertize-detail-lines
       start (point) tool 4))))

(defun pi-coding-agent--activity-render-record (record)
  "Render activity RECORD by rewriting only its own projection region."
  (let* ((start-marker (pi-coding-agent--activity-record-start-marker record))
         (end-marker (pi-coding-agent--activity-record-end-marker record))
         (existing-p (and (markerp start-marker)
                          (marker-position start-marker)
                          (markerp end-marker)
                          (marker-position end-marker)))
         (inhibit-read-only t))
    (pi-coding-agent--with-scroll-preservation
      (save-excursion
        (if existing-p
            (progn
              (goto-char (marker-position start-marker))
              (delete-region (point) (marker-position end-marker)))
          (goto-char (point-max))
          (pi-coding-agent--ensure-blank-line-before-block)
          (setq start-marker (copy-marker (point) nil)
                end-marker (copy-marker (point) nil))
          (setf (pi-coding-agent--activity-record-start-marker record)
                start-marker
                (pi-coding-agent--activity-record-end-marker record)
                end-marker))
        (let ((group-start (point))
              (turn-id (pi-coding-agent--activity-record-turn-id record)))
          (let ((text (pi-coding-agent--activity-group-text record)))
            (setf (pi-coding-agent--activity-record-rendered-text record) text)
            (insert text "\n"))
          (make-text-button
           group-start (point)
           :type 'pi-coding-agent-activity-button
           'action #'pi-coding-agent--activity-toggle-group-button
           'follow-link t
           'help-echo "TAB/RET/click: toggle tools"
           'pi-coding-agent-tool-toggle t
           'pi-coding-agent-activity-group t
           'pi-coding-agent-activity-turn turn-id
           'pi-coding-agent-activity-segment
           (pi-coding-agent--activity-record-segment-ordinal record)
           'help-echo (concat (get-text-property group-start 'help-echo)
                              "\nTAB/RET/click: toggle tools"))
          (pi-coding-agent--activity-propertize-region
           group-start (point) turn-id nil 'group
           (pi-coding-agent--activity-record-segment-ordinal record))
          (when (pi-coding-agent--activity-record-expanded record)
            (dolist (tool (pi-coding-agent--activity-record-tools record))
              (let ((tool-start (point))
                    (tool-call-id (plist-get tool :tool-call-id)))
                (insert (pi-coding-agent--activity-tool-line tool) "\n")
                (make-text-button
                 tool-start (point)
                 :type 'pi-coding-agent-activity-button
                 'action #'pi-coding-agent--activity-tool-button-action
                 'follow-link t
                 'help-echo
                 (if (plist-get tool :path)
                     "TAB: details; RET/click: visit file"
                   "TAB/RET/click: details")
                 'pi-coding-agent-tool-toggle t
                 'pi-coding-agent-activity-tool t
                 'pi-coding-agent-activity-turn turn-id
                 'pi-coding-agent-activity-segment
                 (pi-coding-agent--activity-record-segment-ordinal record)
                 'pi-coding-agent-activity-tool-call-id tool-call-id)
                (pi-coding-agent--activity-propertize-region
                 tool-start (point) turn-id tool-call-id 'tool
                 (pi-coding-agent--activity-record-segment-ordinal record))
                (when (equal
                       tool-call-id
                       (pi-coding-agent--activity-record-detail-tool-call-id
                        record))
                  (pi-coding-agent--activity-insert-detail record tool)))))
          (set-marker end-marker (point)))))))

(defun pi-coding-agent--activity-record-rendered-p (record)
  "Return non-nil when RECORD owns a live projection region."
  (let ((start (pi-coding-agent--activity-record-start-marker record))
        (end (pi-coding-agent--activity-record-end-marker record)))
    (and (markerp start)
         (marker-position start)
         (markerp end)
         (marker-position end)
         (< (marker-position start) (marker-position end)))))

(defun pi-coding-agent--activity-render-live-update (record)
  "Render RECORD when its current live projection needs visible refresh.
Folded live groups remain byte-for-byte stable after their first display.
Expanded groups continue to refresh their per-tool rows."
  (when (or (and (pi-coding-agent--segmented-progress-p)
                 (not (equal-including-properties
                       (pi-coding-agent--activity-group-text record)
                       (pi-coding-agent--activity-record-rendered-text record))))
            (pi-coding-agent--activity-record-expanded record)
            (not (pi-coding-agent--activity-record-rendered-p record)))
    (pi-coding-agent--activity-render-record record)))

(defun pi-coding-agent--activity-stage-history-record (record)
  "Mark history RECORD dirty and retain its first source-order position."
  (unless (pi-coding-agent--activity-record-start-marker record)
    (save-excursion
      (goto-char (point-max))
      (pi-coding-agent--ensure-blank-line-before-block)
      (let ((position (point)))
        (setf (pi-coding-agent--activity-record-start-marker record)
              (copy-marker position nil)
              (pi-coding-agent--activity-record-end-marker record)
              (copy-marker position nil)))))
  (setf (pi-coding-agent--activity-record-history-dirty record) t))

(defun pi-coding-agent--activity-flush-history-record (&optional record)
  "Render dirty history RECORD once, defaulting to the current turn."
  (let ((record
         (or record
             (and pi-coding-agent--current-activity-turn
                  (pi-coding-agent--activity-record-for-turn
                   pi-coding-agent--current-activity-turn)))))
    (when record
      (dolist (projection (pi-coding-agent--activity-projections record))
        (when (pi-coding-agent--activity-record-history-dirty projection)
          (setf (pi-coding-agent--activity-record-history-dirty projection) nil)
          (pi-coding-agent--activity-render-record projection))))))

(defun pi-coding-agent--activity-update-tool (turn record tool live)
  "Replace TOOL in authoritative TURN and projected RECORD for LIVE event."
  (let ((old (pi-coding-agent--activity-tool turn (plist-get tool :tool-call-id)))
        (before (and live (pi-coding-agent--activity-aggregates turn)))
        (was-live (pi-coding-agent--activity-record-live record)))
    (when (and (eq (plist-get old :classification) 'mcp)
               (eq (plist-get tool :classification) 'other))
      (setq tool (plist-put tool :classification 'mcp)))
    (when live
      (setf (pi-coding-agent--activity-record-live turn) t
            (pi-coding-agent--activity-record-live record) t))
    (unless (equal old tool)
      (pi-coding-agent--activity-put-tool turn tool)
      (cond
       ((not (pi-coding-agent--tool-activity-grouped-mode-p)) nil)
       ((and (not live) (pi-coding-agent--history-postprocessing-deferred-p))
        (pi-coding-agent--activity-stage-history-record record))
       (live
        (if (and (not was-live)
                 (not (pi-coding-agent--segmented-progress-p))
                 (pi-coding-agent--activity-record-rendered-p record))
            (pi-coding-agent--activity-render-record record)
          (pi-coding-agent--activity-render-live-update record)))
       (t (pi-coding-agent--activity-render-record record)))
      (when (and live (not (equal before (pi-coding-agent--activity-aggregates turn))))
        (pi-coding-agent--activity-publish-progress turn)))
    record))

(defun pi-coding-agent--activity-start-tool
    (tool-call-id tool-name args &optional live pending metadata)
  "Register TOOL-CALL-ID, TOOL-NAME and ARGS before or at execution start.
PENDING marks canonical preview, not execution.  METADATA supplies explicit
classification.  LIVE uses event-driven rendering, stable in legacy mode."
  (when (or (pi-coding-agent--tool-activity-grouped-mode-p)
            (pi-coding-agent--segmented-progress-p))
    (pi-coding-agent--reading-current)
    (let* ((owner (pi-coding-agent--activity-record-for-tool tool-call-id))
           (turn (pi-coding-agent--activity-record-for-turn
                  (if owner (pi-coding-agent--activity-record-turn-id owner)
                    (pi-coding-agent--activity-current-turn)) t))
           (record (pi-coding-agent--activity-own-tool turn tool-call-id))
           (old (pi-coding-agent--activity-tool turn tool-call-id))
           (tool (pi-coding-agent--activity-running-tool-record
                  tool-call-id tool-name args metadata)))
      (when pending
        (setq tool (plist-put tool :status 'pending)
              tool (plist-put tool :summary "pending"))
        (when (and tool-call-id pi-coding-agent--tool-args-cache)
          (puthash tool-call-id args pi-coding-agent--tool-args-cache)))
      (if (or (memq (plist-get old :status) '(succeeded failed))
              (and pending (eq (plist-get old :status) 'running)))
          record
        (pi-coding-agent--activity-update-tool turn record tool live)))))

(defun pi-coding-agent--activity-finish-tool
    (tool-call-id tool-name args content details is-error &optional live metadata)
  "Complete TOOL-CALL-ID in its original segment and authoritative turn.
TOOL-NAME, ARGS, CONTENT, DETAILS and IS-ERROR supply structured evidence.
LIVE requests semantic refresh; METADATA supplies explicit classification."
  (pi-coding-agent--reading-current)
  (let* ((owner (pi-coding-agent--activity-record-for-tool tool-call-id))
         (turn (pi-coding-agent--activity-record-for-turn
                (if owner (pi-coding-agent--activity-record-turn-id owner)
                  (pi-coding-agent--activity-current-turn)) t))
         (record (pi-coding-agent--activity-own-tool turn tool-call-id))
         (tool (pi-coding-agent--activity-completed-tool-record
                tool-call-id tool-name args content details is-error metadata)))
    (pi-coding-agent--activity-update-tool turn record tool live)))

(defun pi-coding-agent--activity-finalize-live-turn ()
  "Finalize the current live activity group with one local rewrite."
  (when (and (or (pi-coding-agent--tool-activity-grouped-mode-p)
                 (pi-coding-agent--segmented-progress-p))
             pi-coding-agent--current-activity-turn)
    (when-let* ((record
                 (pi-coding-agent--activity-record-for-turn
                  pi-coding-agent--current-activity-turn)))
      (when (pi-coding-agent--activity-record-live record)
        (setf (pi-coding-agent--activity-record-live record) nil)
        (dolist (projection (pi-coding-agent--activity-projections record))
          (setf (pi-coding-agent--activity-record-live projection) nil)
          (when (pi-coding-agent--tool-activity-grouped-mode-p)
            (if (pi-coding-agent--segmented-progress-p)
                (pi-coding-agent--activity-render-live-update projection)
              (pi-coding-agent--activity-render-record projection))))))))

(defun pi-coding-agent--activity-interrupt-live-turn ()
  "Settle running tools in the current live turn after process exit."
  (when (and (or (pi-coding-agent--tool-activity-grouped-mode-p)
                 (pi-coding-agent--segmented-progress-p))
             pi-coding-agent--current-activity-turn)
    (when-let* ((record
                 (pi-coding-agent--activity-record-for-turn
                  pi-coding-agent--current-activity-turn))
                ((pi-coding-agent--activity-record-live record)))
      (dolist (tool (copy-sequence
                     (pi-coding-agent--activity-record-tools record)))
        (when (eq (plist-get tool :status) 'running)
          (let ((settled (copy-sequence tool)))
            (setq settled (plist-put settled :status 'failed)
                  settled (plist-put settled :summary "interrupted"))
            (pi-coding-agent--activity-put-tool record settled))))
      (setf (pi-coding-agent--activity-record-live record) nil)
      (dolist (projection (pi-coding-agent--activity-projections record))
        (setf (pi-coding-agent--activity-record-live projection) nil)
        (when (pi-coding-agent--tool-activity-grouped-mode-p)
          (pi-coding-agent--activity-render-record projection)))
      (pi-coding-agent--activity-publish-progress record))))

(defun pi-coding-agent--activity-record-at-point ()
  "Return the grouped activity record at point."
  (let ((turn-id
         (or (get-text-property (point) 'pi-coding-agent-activity-turn)
             (and (> (point) (point-min))
                  (get-text-property
                   (1- (point)) 'pi-coding-agent-activity-turn)))))
    (and turn-id
         (pi-coding-agent--activity-record-for-projection
          turn-id (or (get-text-property (point) 'pi-coding-agent-activity-segment)
                      (and (> (point) (point-min))
                           (get-text-property (1- (point))
                                              'pi-coding-agent-activity-segment)))))))

(defun pi-coding-agent--activity-tool-at-point (record)
  "Return activity tool from RECORD at point."
  (let ((tool-call-id
         (or (get-text-property
              (point) 'pi-coding-agent-activity-tool-call-id)
             (and (> (point) (point-min))
                  (get-text-property
                   (1- (point))
                   'pi-coding-agent-activity-tool-call-id)))))
    (and tool-call-id
         (pi-coding-agent--activity-tool record tool-call-id))))

(defun pi-coding-agent--activity-toggle-group (record)
  "Toggle the tool list for activity RECORD."
  (setf (pi-coding-agent--activity-record-expanded record)
        (not (pi-coding-agent--activity-record-expanded record))
        (pi-coding-agent--activity-record-detail-tool-call-id record)
        nil)
  (pi-coding-agent--activity-render-record record))

(defun pi-coding-agent--reading-expand-tools (record)
  "Expand tools in RECORD without changing any other turn."
  (setf (pi-coding-agent--activity-record-expanded record) t
        (pi-coding-agent--activity-record-detail-tool-call-id record) nil))

(defun pi-coding-agent--activity-record-for-projection (turn-id segment)
  "Return TURN-ID's exact SEGMENT projection, or its legacy turn record."
  (when-let* ((turn (pi-coding-agent--activity-record-for-turn turn-id)))
    (if segment
        (seq-find (lambda (record)
                    (equal segment (pi-coding-agent--activity-record-segment-ordinal record)))
                  (pi-coding-agent--activity-record-segments turn))
      turn)))

(defun pi-coding-agent--activity-toggle-group-button (button)
  "Toggle the activity group owned by BUTTON."
  (when-let* ((record
               (pi-coding-agent--activity-record-for-projection
                (button-get button 'pi-coding-agent-activity-turn)
                (button-get button 'pi-coding-agent-activity-segment))))
    (pi-coding-agent--activity-toggle-group record)))

(defun pi-coding-agent--activity-toggle-tool-detail (record tool)
  "Toggle inline or external detail for TOOL in activity RECORD."
  (let* ((tool-call-id (plist-get tool :tool-call-id))
         (pair (pi-coding-agent--resolve-tool-detail-pair tool-call-id))
         (detail (and pair (pi-coding-agent--tool-detail-text pair))))
    (unless pair
      (user-error "Tool detail unavailable for %s: pair not found" tool-call-id))
    (if (> (string-bytes detail)
           pi-coding-agent--tool-inline-detail-byte-limit)
        (pi-coding-agent--open-tool-detail-buffer tool-call-id)
      (setf (pi-coding-agent--activity-record-detail-tool-call-id record)
            (unless
                (equal
                 tool-call-id
                 (pi-coding-agent--activity-record-detail-tool-call-id record))
              tool-call-id))
      (pi-coding-agent--activity-render-record record))))

(defun pi-coding-agent--activity-visit-tool (tool)
  "Visit TOOL's authoritative file target, or open its detail."
  (cond
   ((plist-get tool :path)
    (pi-coding-agent--visit-file-target
     (list :source :tool
           :emacs-path (plist-get tool :path)
           :line (or (plist-get tool :offset) 1))
     current-prefix-arg))
   ((plist-get tool :path-error)
    (user-error "%s" (plist-get tool :path-error)))
   (t
    (pi-coding-agent--open-tool-detail-buffer
     (plist-get tool :tool-call-id)))))

(defun pi-coding-agent--activity-tool-button-action (button)
  "Run the primary action for grouped activity BUTTON."
  (when-let* ((record
               (pi-coding-agent--activity-record-for-projection
                (button-get button 'pi-coding-agent-activity-turn)
                (button-get button 'pi-coding-agent-activity-segment)))
              (tool
               (pi-coding-agent--activity-tool
                record
                (button-get button
                            'pi-coding-agent-activity-tool-call-id))))
    (pi-coding-agent--activity-visit-tool tool)))

(defun pi-coding-agent--activity-toggle-at-point ()
  "Handle grouped activity TAB at point and return non-nil when handled."
  (when-let* ((record (pi-coding-agent--activity-record-at-point)))
    (pcase
        (or (get-text-property (point) 'pi-coding-agent-activity-kind)
            (and (> (point) (point-min))
                 (get-text-property
                  (1- (point)) 'pi-coding-agent-activity-kind)))
      ('group (pi-coding-agent--activity-toggle-group record))
      ((or 'tool 'detail)
       (when-let* ((tool (pi-coding-agent--activity-tool-at-point record)))
         (pi-coding-agent--activity-toggle-tool-detail record tool))))
    t))

(defun pi-coding-agent--activity-clear-state ()
  "Release grouped activity markers and indexes."
  (when (hash-table-p pi-coding-agent--activity-table)
    (maphash
     (lambda (_turn-id record)
       (dolist (projection (cons record (pi-coding-agent--activity-record-segments record)))
         (dolist (marker
                  (list (pi-coding-agent--activity-record-start-marker projection)
                        (pi-coding-agent--activity-record-end-marker projection)))
           (when (markerp marker)
             (set-marker marker nil)))))
     pi-coding-agent--activity-table)
    (clrhash pi-coding-agent--activity-table))
  (when (hash-table-p pi-coding-agent--tool-activity-index)
    (clrhash pi-coding-agent--tool-activity-index))
  (setq pi-coding-agent--activity-turn-counter 0
        pi-coding-agent--current-activity-turn nil
        pi-coding-agent--history-activity-initializations 0))

(defvar pi-coding-agent--activity-button-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map button-map)
    (define-key map (kbd "TAB") #'pi-coding-agent-toggle-tool-section)
    (define-key map (kbd "<tab>") #'pi-coding-agent-toggle-tool-section)
    map)
  "Activity button map with local TAB expansion and inherited RET action.")

(button-type-put 'pi-coding-agent-activity-button
                 'keymap pi-coding-agent--activity-button-map)

;;;; Tool Activity Visibility (legacy summary support)

(defun pi-coding-agent--tool-activity-hidden-mode-p ()
  "Return non-nil when completed tool activity is hidden until revealed."
  (eq (pi-coding-agent--tool-activity-mode) 'hidden))

(defun pi-coding-agent--tool-activity-turn-ordinal (&optional position headings)
  "Return the 0-based user turn ordinal containing POSITION.
Orphaned content before the first user heading (for example a compacted
history window that starts mid-turn) uses the synthetic ordinal -1 so its
tool activity can still be revealed.  HEADINGS may be a precomputed list
from `pi-coding-agent--collect-you-headings'."
  (save-excursion
    (when position (goto-char position))
    (or (pi-coding-agent--user-turn-index-at-point headings) -1)))

(defun pi-coding-agent--tool-activity-revealed-p (&optional ordinal)
  "Return non-nil when turn ORDINAL currently shows its tool activity."
  (and (integerp ordinal)
       (memql ordinal pi-coding-agent--tool-activity-revealed)))

(defun pi-coding-agent--tool-activity-command-hint (command)
  "Return a short hint for COMMAND without echoing the whole command line.
Only the first word is kept so the reveal line never shows the full command,
its flags, or escaped newlines."
  (when (and (stringp command) (not (string-empty-p (string-trim command))))
    (let ((token (car (split-string (string-trim command) "[ \t\n]+"))))
      (pi-coding-agent--truncate-middle token 24))))

(defun pi-coding-agent--tool-activity-target-label (record)
  "Return the compact target label for RECORD.
Prefers a project-relative path; tools without a path fall back to a short
command hint."
  (let ((path (plist-get record :path)))
    (if (and (stringp path) (not (string-empty-p path)))
        (let* ((dir (or (and (boundp 'pi-coding-agent--canonical-session-directory)
                             pi-coding-agent--canonical-session-directory)
                        default-directory))
               (relative (condition-case nil
                             (file-relative-name path dir)
                           (error path))))
          (pi-coding-agent--truncate-middle relative 44))
      (pi-coding-agent--tool-activity-command-hint (plist-get record :command)))))

(defun pi-coding-agent--tool-activity-line (record)
  "Return the single-line reduced activity text for RECORD."
  (let* ((name (or (plist-get record :tool-name) "tool"))
         (target (pi-coding-agent--tool-activity-target-label record))
         (counter (plist-get record :summary))
         (counter (and (stringp counter)
                       (not (string-empty-p counter))
                       counter)))
    (pi-coding-agent--single-line-preview
     (string-join (delq nil (list name target counter)) " · "))))

(defun pi-coding-agent--tool-activity-body-text (record)
  "Return the visible-by-reveal body text for RECORD."
  (if (pi-coding-agent--tool-activity-hidden-mode-p)
      (pi-coding-agent--tool-activity-line record)
    (or (plist-get record :summary) "")))

(defun pi-coding-agent--set-tool-activity-revealed (ordinal revealed)
  "Record that turn ORDINAL shows or hides its tool activity per REVEALED."
  (if revealed
      (unless (memql ordinal pi-coding-agent--tool-activity-revealed)
        (setq pi-coding-agent--tool-activity-revealed
              (cons ordinal pi-coding-agent--tool-activity-revealed)))
    (setq pi-coding-agent--tool-activity-revealed
          (delq ordinal pi-coding-agent--tool-activity-revealed))))

(defun pi-coding-agent--tool-activity-body-runs (&optional ordinal headings)
  "Return (START . END) runs of reduced tool activity text.
When ORDINAL is non-nil only runs inside that turn are returned.
HEADINGS may be a precomputed user-heading list."
  (let ((headings (or headings
                      (and ordinal
                           (pi-coding-agent--collect-you-headings))))
        (position (point-min))
        runs)
    (while (< position (point-max))
      (let ((end (next-single-char-property-change
                  position pi-coding-agent--tool-activity-region-property
                  nil (point-max))))
        (when (and (eq (get-text-property
                        position pi-coding-agent--tool-activity-region-property)
                       'body)
                   (or (null ordinal)
                       (eql ordinal
                            (pi-coding-agent--tool-activity-turn-ordinal
                             position headings))))
          (push (cons position end) runs))
        (setq position end)))
    (nreverse runs)))

(defun pi-coding-agent--tool-activity-any-p (&optional ordinal)
  "Return non-nil when the buffer has reduced tool activity.
When ORDINAL is non-nil only that turn is considered."
  (or (pi-coding-agent--tool-activity-body-runs ordinal)
      (and (not (pi-coding-agent--tool-activity-hidden-mode-p))
           nil)))

(defun pi-coding-agent--reveal-tool-activity-in-turn (ordinal)
  "Show the reduced tool activity of turn ORDINAL."
  (when (integerp ordinal)
    (dolist (run (pi-coding-agent--tool-activity-body-runs ordinal))
      (pi-coding-agent--show-tool-activity (car run) (cdr run)))
    (pi-coding-agent--set-tool-activity-revealed ordinal t)
    (force-mode-line-update t)))

(defun pi-coding-agent--hide-tool-activity-in-turn (ordinal)
  "Hide the tool activity of turn ORDINAL again."
  (when (integerp ordinal)
    (let ((headings (pi-coding-agent--collect-you-headings)))
      (with-current-buffer (current-buffer)
        (let ((inhibit-read-only t))
          ;; Collapse expanded details first so only the reduced line is rewritten.
          (dolist (overlay (overlays-in (point-min) (point-max)))
            (when (and (overlay-get overlay 'pi-coding-agent-tool-block)
                       (overlay-get overlay 'pi-coding-agent-tool-detail-expanded)
                       (eql ordinal
                            (pi-coding-agent--tool-activity-turn-ordinal
                             (overlay-start overlay) headings)))
              (let ((block (pi-coding-agent--tool-block-from-overlay overlay)))
                (when block
                  (pi-coding-agent--collapse-tool-detail block)))))
          (dolist (run (pi-coding-agent--tool-activity-body-runs
                        ordinal headings))
            (let ((kind (get-text-property
                         (car run)
                         pi-coding-agent--tool-activity-region-property)))
              (pi-coding-agent--hide-tool-activity
               (car run) (cdr run) kind))))))
    (pi-coding-agent--set-tool-activity-revealed ordinal nil)
    (force-mode-line-update t)))

(defun pi-coding-agent--display-tool-running-line (block)
  "Ensure BLOCK's body is the single reduced running line."
  (when-let* ((ov (pi-coding-agent--tool-block-overlay block))
              (header-end (pi-coding-agent--tool-block-header-end block))
              (end-marker (pi-coding-agent--tool-block-end-marker block))
              (start (marker-position header-end))
              (end (marker-position end-marker)))
    (let* ((name (or (overlay-get ov 'pi-coding-agent-tool-name) "tool"))
           (line (format "▸ %s · running" name)))
      (unless (equal (buffer-substring-no-properties start end)
                     (concat line "\n"))
        (let ((inhibit-read-only t))
          (pi-coding-agent--with-scroll-preservation
            (save-excursion
              (goto-char start)
              (delete-region start end)
              (insert line "\n")
              (set-marker end-marker (point))
              (pi-coding-agent--tool-block-refresh-overlay block))))))))

(defun pi-coding-agent--hide-tool-block-header (block)
  "Hide BLOCK's header text, keeping it in the buffer."
  (when-let* ((ov (pi-coding-agent--tool-block-overlay block))
              (header-end (pi-coding-agent--tool-block-header-end block)))
    (let ((start (overlay-start ov))
          (end (marker-position header-end)))
      (when (< start end)
        (pi-coding-agent--hide-tool-activity start end 'header)))))

(defun pi-coding-agent--collapse-tool-detail (block)
  "Collapse BLOCK's expanded detail back to its reduced activity line."
  (when-let* ((ov (pi-coding-agent--tool-block-overlay block))
              (header-end (pi-coding-agent--tool-block-header-end block))
              (end-marker (pi-coding-agent--tool-block-end-marker block)))
    (let ((inhibit-read-only t)
          (record (overlay-get ov 'pi-coding-agent-tool-summary)))
      (pi-coding-agent--with-scroll-preservation
        (save-excursion
          (goto-char (marker-position header-end))
          (delete-region (point) (marker-position end-marker))
          (pi-coding-agent--insert-tool-summary record)
          (set-marker end-marker (point))
          (pi-coding-agent--tool-block-refresh-overlay block)
          (overlay-put ov 'pi-coding-agent-tool-detail-expanded nil))))))

(defun pi-coding-agent--toggle-tool-activity-at-point ()
  "Toggle tool activity visibility for the turn at point.
Returns non-nil when the turn had tool activity and was toggled."
  (when (pi-coding-agent--tool-activity-hidden-mode-p)
    (let* ((ordinal (pi-coding-agent--tool-activity-turn-ordinal))
           (runs (and ordinal (pi-coding-agent--tool-activity-body-runs ordinal))))
      (when (and ordinal runs)
        (if (pi-coding-agent--tool-activity-revealed-p ordinal)
            (pi-coding-agent--hide-tool-activity-in-turn ordinal)
          (pi-coding-agent--reveal-tool-activity-in-turn ordinal))
        t))))

(defun pi-coding-agent--insert-tool-summary-fragment (text)
  "Insert summary TEXT without exposing open Markdown block delimiters.
Tool tails are derived display content, but they share the chat buffer's
Markdown parser.  Hide an inserted escape before fence-like lines and raw HTML
openers that could consume later assistant content."
  (let ((case-fold-search t)
        (copy-start 0)
        (search-start 0))
    (while (string-match
            (concat
             "^\\([ ]\\{0,3\\}\\)"
             "\\([`~]\\{3,\\}"
             "\\|<\\(?:script\\|pre\\|style\\|textarea\\)\\(?:[ \t>]\\|$\\)"
             "\\|<!--\\|<\\?\\|<![A-Z]\\|<!\\[CDATA\\[\\)")
            text search-start)
      (insert (substring text copy-start (match-beginning 2)))
      (insert (propertize "\\" 'display ""))
      (setq copy-start (match-beginning 2)
            search-start (match-end 2)))
    (insert (substring text copy-start))))

(defun pi-coding-agent--insert-tool-summary (record)
  "Insert the one-line activity or summary text for RECORD as a button.
In `hidden' mode the line is the reduced `<tool> · <target> · <count>'
text and stays hidden until the turn is revealed; failures stay visible.
The button carries the toggle metadata that TAB dispatch, RET activation and
cold-history collapsed detection rely on.  It has no visible expand label and
no button face: discoverability comes from `help-echo' only."
  (let* ((hidden-mode (pi-coding-agent--tool-activity-hidden-mode-p))
         (error-p (plist-get record :error))
         (summary (pi-coding-agent--tool-activity-body-text record))
         (tool-call-id (plist-get record :tool-call-id))
         (ordinal (pi-coding-agent--tool-activity-turn-ordinal))
         (reveal-p (pi-coding-agent--tool-activity-revealed-p ordinal)))
    (let ((inhibit-read-only t)
          (start (point)))
      (pi-coding-agent--insert-tool-summary-fragment summary)
      (insert "\n")
      (make-text-button
       start (point)
       'action #'pi-coding-agent--toggle-tool-summary
       'follow-link t
       'face nil
       'help-echo "TAB/click: expand tool detail"
       'pi-coding-agent-tool-toggle t
       'pi-coding-agent-tool-call-id tool-call-id
       'pi-coding-agent-summary (plist-get record :summary)
       'pi-coding-agent-tool-record record
       'pi-coding-agent-tool-images (plist-get record :images)
       'pi-coding-agent-expanded nil)
      ;; Successful activity lines stay revealable; only their visibility
      ;; depends on the turn state.  Failure lines stay visible unconditionally.
      (when (and hidden-mode (not error-p))
        (if reveal-p
            (pi-coding-agent--mark-tool-activity-visible start (point))
          (pi-coding-agent--hide-tool-activity start (point) 'body))))
    (pi-coding-agent--insert-output-image-blocks
     (plist-get record :images)
     pi-coding-agent--defer-history-postprocessing)))

(defun pi-coding-agent--render-tool-detail-inline
    (block tool-call-id summary)
  "Render TOOL-CALL-ID detail inline in BLOCK, retaining SUMMARY for collapse."
  (let* ((pair (pi-coding-agent--resolve-tool-detail-pair tool-call-id))
         (detail (and pair (pi-coding-agent--tool-detail-text pair)))
         (tool-call (plist-get pair :tool-call))
         (tool-result (plist-get pair :tool-result))
         (name (or (plist-get tool-call :name)
                   (plist-get tool-result :toolName)))
         (args (plist-get tool-call :arguments))
         (lang (pi-coding-agent--path-to-language
                (pi-coding-agent--tool-path-string
                 (pi-coding-agent--tool-arg-path args))))
         (edit-p (equal name "edit"))
         (header-end (pi-coding-agent--tool-block-header-end block))
         (end-marker (pi-coding-agent--tool-block-end-marker block))
         (inhibit-read-only t))
    (unless pair
      (user-error "Tool detail unavailable for %s: pair not found" tool-call-id))
    (save-excursion
      (goto-char (if (pi-coding-agent--tool-activity-hidden-mode-p)
                     (marker-position end-marker)
                   (marker-position header-end)))
      (unless (pi-coding-agent--tool-activity-hidden-mode-p)
        (delete-region (point) (marker-position end-marker)))
      (pi-coding-agent--insert-rendered-tool-content detail lang edit-p)
      (pi-coding-agent--insert-output-image-blocks
       (pi-coding-agent--tool-result-images
        (plist-get tool-result :content))
       pi-coding-agent--defer-history-postprocessing)
      (insert-text-button
       "[-]"
       'action #'pi-coding-agent--toggle-tool-summary
       'follow-link t
       'pi-coding-agent-tool-toggle t
       'pi-coding-agent-tool-call-id tool-call-id
       'pi-coding-agent-summary summary
       'pi-coding-agent-tool-record
       (and block (overlay-get (pi-coding-agent--tool-block-overlay block)
                               'pi-coding-agent-tool-summary))
       'pi-coding-agent-tool-images
       (pi-coding-agent--tool-result-images
        (plist-get tool-result :content))
       'pi-coding-agent-expanded t)
      (insert "\n")
      (set-marker end-marker (point))
      (pi-coding-agent--tool-block-refresh-overlay block)
      (overlay-put (pi-coding-agent--tool-block-overlay block)
                   'pi-coding-agent-tool-detail-expanded t)
      ;; The reduced activity line keeps its own button; mark it expanded so a
      ;; second TAB collapses instead of appending another copy of the detail.
      (let* ((body-start (marker-position header-end))
             (first-button (or (button-at body-start)
                               (save-excursion
                                 (goto-char body-start)
                                 (next-button (point))))))
        (when (and first-button
                   (button-get first-button 'pi-coding-agent-tool-toggle))
          (button-put first-button 'pi-coding-agent-expanded t))))))

(defun pi-coding-agent--toggle-tool-summary (button)
  "Expand, collapse, or open the lazily resolved detail for BUTTON."
  (let* ((tool-call-id (button-get button 'pi-coding-agent-tool-call-id))
         (summary (button-get button 'pi-coding-agent-summary))
         (expanded (button-get button 'pi-coding-agent-expanded))
         (overlay (seq-find
                   (lambda (candidate)
                     (overlay-get candidate 'pi-coding-agent-tool-block))
                   (overlays-at (button-start button))))
         (block (and overlay
                     (pi-coding-agent--tool-block-from-overlay overlay))))
    (unless tool-call-id
      (user-error "Tool detail unavailable: missing toolCallId"))
    (if expanded
        (pi-coding-agent--collapse-tool-detail block)
      (let* ((pair (pi-coding-agent--resolve-tool-detail-pair tool-call-id))
             (detail (and pair (pi-coding-agent--tool-detail-text pair))))
        (unless pair
          (user-error "Tool detail unavailable for %s: pair not found"
                      tool-call-id))
        (if (> (string-bytes detail)
               pi-coding-agent--tool-inline-detail-byte-limit)
            (pi-coding-agent--open-tool-detail-buffer tool-call-id)
          (pi-coding-agent--render-tool-detail-inline
           block tool-call-id summary))))))

(defun pi-coding-agent--display-tool-end-summary
    (tool-name args content details is-error &optional block)
  "Finalize BLOCK with a summary-first completed tool presentation."
  (let* ((block (or block (pi-coding-agent--current-tool-block)))
         (tool-call-id (and block
                            (pi-coding-agent--tool-block-tool-call-id block)))
         (record (pi-coding-agent--tool-summary-record
                  tool-call-id tool-name args content details is-error))
         (inhibit-read-only t))
    (pi-coding-agent--with-scroll-preservation
      (save-excursion
        (if block
            (let ((header-end (pi-coding-agent--tool-block-header-end block))
                  (end-marker (pi-coding-agent--tool-block-end-marker block)))
              (goto-char (marker-position header-end))
              (delete-region (point) (marker-position end-marker))
              (pi-coding-agent--insert-tool-summary record)
              (set-marker end-marker (point))
              (when (pi-coding-agent--tool-activity-hidden-mode-p)
                (pi-coding-agent--hide-tool-block-header block))
              (when (equal tool-name "read")
                (pi-coding-agent--tool-block-set-offset
                 block (pi-coding-agent--tool-arg-offset args)))
              (pi-coding-agent--tool-block-refresh-overlay block)
              (overlay-put (pi-coding-agent--tool-block-overlay block)
                           'pi-coding-agent-tool-summary record)
              (pi-coding-agent--tool-overlay-finalize
               (if (eq is-error t)
                   'pi-coding-agent-tool-block-error
                 'pi-coding-agent-tool-block)
               block))
          (goto-char (point-max))
          (pi-coding-agent--insert-tool-summary record))
        ;; A hidden block already ends with its own (folded) newline, so an
        ;; extra one would show up as a stray blank line.
        (when (and (eobp)
                   (not (pi-coding-agent--tool-activity-hidden-mode-p)))
          (insert "\n"))))))

(defun pi-coding-agent--display-tool-end
    (tool-name args content details is-error &optional block)
  "Finalize one tool result using summary-first rendering when locatable.
Legacy direct helper calls without a toolCallId retain the complete renderer;
real live and history tools always carry an id and use the summary renderer."
  (let* ((block (or block (pi-coding-agent--current-tool-block)))
         (tool-call-id (and block
                            (pi-coding-agent--tool-block-tool-call-id block))))
    (if tool-call-id
        (pi-coding-agent--display-tool-end-summary
         tool-name args content details is-error block)
      (progn
        (pi-coding-agent--display-tool-end-legacy
         tool-name args content details is-error block)
        (let ((inhibit-read-only t))
          (save-excursion
            (goto-char (point-max))
            (pi-coding-agent--insert-output-image-blocks
             (pi-coding-agent--tool-result-images content)
             pi-coding-agent--defer-history-postprocessing)))))))

(defun pi-coding-agent--ranges-excluding-property (start end prop)
  "Return contiguous ranges in START..END where PROP is nil."
  (let ((pos start)
        (ranges nil))
    (while (< pos end)
      (let* ((excluded (get-text-property pos prop))
             (next (or (next-single-property-change pos prop nil end)
                       end)))
        (unless excluded
          (push (cons pos next) ranges))
        (setq pos next)))
    (nreverse ranges)))

(defun pi-coding-agent--font-lock-ensure-excluding-property (start end prop)
  "Fontify START..END while skipping regions where PROP is non-nil.
Stops after the first font-lock error to avoid repeated failures."
  (catch 'pi-coding-agent--font-lock-failed
    (dolist (range (pi-coding-agent--ranges-excluding-property start end prop))
      (condition-case err
          (font-lock-ensure (car range) (cdr range))
        (error
         (when debug-on-error
           (message "pi-coding-agent: toggle fontification failed: %S" err))
         (throw 'pi-coding-agent--font-lock-failed nil))))))

(defun pi-coding-agent--toggle-tool-output-legacy (button)
  "Toggle between preview and full content for BUTTON.
Preserves window scroll position during the toggle."
  (let* ((inhibit-read-only t)
         (expanded (button-get button 'pi-coding-agent-expanded))
         (full-content (button-get button 'pi-coding-agent-full-content))
         (preview-content (button-get button 'pi-coding-agent-preview-content))
         (lang (button-get button 'pi-coding-agent-lang))
         (is-edit-diff (button-get button 'pi-coding-agent-is-edit-diff))
         (hidden-count (button-get button 'hidden-count))
         (btn-start (button-start button))
         (btn-end (button-end button)))
    (save-excursion
      ;; Find the tool overlay
      (goto-char btn-start)
      (when-let* ((bounds (pi-coding-agent--find-tool-block-bounds))
                  (ov (seq-find (lambda (o) (overlay-get o 'pi-coding-agent-tool-block))
                                (overlays-at (point))))
                  (header-end (overlay-get ov 'pi-coding-agent-header-end)))
        ;; Save window positions relative to content-start
        ;; Windows before the tool block: save absolute position
        ;; Windows inside tool block: will use header position after toggle
        ;; Emacs 29's `font-lock-ensure' requires integer bounds below.
        (let* ((content-start (marker-position header-end))
               (block-start (car bounds))
               (old-end (1+ btn-end)))
          (pi-coding-agent--with-viewport-transaction
            ;; Delete from content start to after button.
            (delete-region content-start old-end)
            (goto-char content-start)
            ;; Toggle: if currently expanded, show collapsed (and vice versa).
            (pi-coding-agent--insert-tool-content-with-toggle
             preview-content full-content lang is-edit-diff hidden-count
             (not expanded))
            ;; Ensure fontification of inserted content (JIT font-lock is lazy)
            ;; while excluding metadata-like details payload.
            (pi-coding-agent--font-lock-ensure-excluding-property
             content-start (point) 'pi-coding-agent-no-fontify)
            ;; Update overlay to include new content.
            (move-overlay ov block-start (point))
            (pi-coding-agent--viewport-register-replacement
             content-start old-end (- (point) old-end) block-start)))))))

(defun pi-coding-agent--toggle-tool-output (button)
  "Toggle legacy output or a summary-first BUTTON."
  (if (button-get button 'pi-coding-agent-tool-call-id)
      (pi-coding-agent--toggle-tool-summary button)
    (pi-coding-agent--toggle-tool-output-legacy button)))

(defun pi-coding-agent--replace-thinking-block-region (start end rendered)
  "Replace completed-thinking text in START..END with RENDERED.
Returns the new bounds as (START . NEW-END)."
  (let ((inhibit-read-only t)
        new-end)
    (save-excursion
      (goto-char start)
      (delete-region start end)
      (insert rendered)
      (setq new-end (point))
      (condition-case-unless-debug nil
          (font-lock-ensure start new-end)
        (error nil)))
    (cons start new-end)))

(defun pi-coding-agent--replace-thinking-block (block rendered)
  "Replace completed thinking BLOCK with RENDERED text.
Returns the new block bounds as (START . END) and preserves useful window
context after the rewrite."
  (let* ((start (plist-get block :start))
         (end (plist-get block :end))
         new-bounds)
    (pi-coding-agent--with-viewport-transaction
      (setq new-bounds
            (pi-coding-agent--replace-thinking-block-region
             start end rendered))
      (pi-coding-agent--viewport-register-replacement
       start end (- (cdr new-bounds) end) start))
    new-bounds))

(defun pi-coding-agent--toggle-live-thinking-at-point ()
  "Toggle the current live thinking block at point.
Returns non-nil when point was inside the live thinking block."
  (when (pi-coding-agent--live-thinking-at-point-p)
    (let* ((original-pos (point))
           (start (marker-position pi-coding-agent--thinking-start-marker)))
      (setq pi-coding-agent--thinking-live-expanded
            (not pi-coding-agent--thinking-live-expanded))
      (pi-coding-agent--with-scroll-preservation
        (save-excursion
          (pi-coding-agent--replace-live-thinking-region
           (pi-coding-agent--live-thinking-rendered-text
            pi-coding-agent--thinking-live-expanded))))
      (goto-char
       (max start
            (min original-pos
                 (max start
                      (1- (marker-position
                           pi-coding-agent--thinking-marker)))))))
    t))

(defun pi-coding-agent--completed-thinking-blocks ()
  "Return completed thinking blocks in the current buffer in source order."
  (let ((pos (point-min))
        blocks)
    (while (< pos (point-max))
      (if (get-text-property pos 'pi-coding-agent-thinking-block)
          (when-let* ((block (pi-coding-agent--thinking-block-metadata-at-pos pos)))
            (push block blocks)
            (setq pos (plist-get block :end)))
        (setq pos (or (next-single-property-change
                       pos 'pi-coding-agent-thinking-block nil (point-max))
                      (point-max)))))
    (nreverse blocks)))

(defun pi-coding-agent--apply-thinking-display-to-completed-blocks (display)
  "Rewrite every completed thinking block in the current buffer for DISPLAY.
DISPLAY is either `visible' or `hidden'.  Returns replacement records when at
least one completed thinking block changed, otherwise nil.  Unrelated buffer
content is left alone.  Each replacement record is (START END DELTA), using
coordinates from before the rewrites."
  (let (replacements)
    (save-excursion
      (dolist (block (nreverse (pi-coding-agent--completed-thinking-blocks)))
        (unless (eq (plist-get block :display) display)
          (when-let* ((rendered
                       (pi-coding-agent--completed-thinking-rendered-from-normalized
                        (plist-get block :normalized)
                        (plist-get block :order)
                        display)))
            (let* ((start (plist-get block :start))
                   (end (plist-get block :end))
                   (new-bounds (pi-coding-agent--replace-thinking-block-region
                                start end rendered)))
              (push (list start end (- (cdr new-bounds) end))
                    replacements))))))
    replacements))

(defun pi-coding-agent--toggle-thinking-block-at-point ()
  "Toggle the live or completed thinking block at point.
Returns non-nil when point was inside a thinking block and it toggled
successfully."
  (or (pi-coding-agent--toggle-live-thinking-at-point)
      (when-let* ((block (pi-coding-agent--thinking-block-metadata-at-pos (point)))
                  (normalized (plist-get block :normalized))
                  (order (plist-get block :order))
                  (display (plist-get block :display))
                  (rendered
                   (pi-coding-agent--completed-thinking-rendered-from-normalized
                    normalized
                    order
                    (if (eq display 'hidden) 'visible 'hidden))))
        (let* ((original-pos (point))
               (new-bounds (pi-coding-agent--replace-thinking-block
                            block rendered))
               (new-start (car new-bounds))
               (new-end (cdr new-bounds)))
          (goto-char (max new-start
                          (min original-pos (max new-start (1- new-end))))))
        t)))

(defun pi-coding-agent--insert-rendered-tool-content (content lang is-edit-diff)
  "Insert CONTENT rendered for LANG with a trailing newline.
When IS-EDIT-DIFF is non-nil, apply diff overlays to the inserted block."
  (let ((content-start (point)))
    (insert (pi-coding-agent--wrap-in-src-block content lang) "\n")
    (when is-edit-diff
      (pi-coding-agent--apply-diff-overlays content-start (point)))))

(defun pi-coding-agent--tool-hidden-line-label (hidden-count)
  "Return the plain display label for HIDDEN-COUNT hidden lines."
  (format "... (%d more lines)" hidden-count))

(defun pi-coding-agent--insert-tool-content-with-toggle
    (preview-content full-content lang is-edit-diff hidden-count expanded)
  "Insert tool content with a toggle button.
When EXPANDED is nil, shows PREVIEW-CONTENT with expand button.
When EXPANDED is non-nil, shows FULL-CONTENT with collapse button.
LANG is for syntax highlighting.  IS-EDIT-DIFF applies diff overlays.
HIDDEN-COUNT is stored for the button label."
  (let* ((display-content (if expanded
                              (string-trim-right full-content "\n+")
                            preview-content))
         (button-label (if expanded
                           "[-]"
                         (pi-coding-agent--tool-hidden-line-label hidden-count))))
    (pi-coding-agent--insert-rendered-tool-content
     display-content
     lang
     is-edit-diff)
    (insert-text-button
     (propertize button-label 'face 'pi-coding-agent-collapsed-indicator)
     'action #'pi-coding-agent--toggle-tool-output
     'follow-link t
     'pi-coding-agent-tool-toggle t
     'pi-coding-agent-full-content full-content
     'pi-coding-agent-preview-content preview-content
     'pi-coding-agent-lang lang
     'pi-coding-agent-is-edit-diff is-edit-diff
     'pi-coding-agent-expanded expanded
     'hidden-count hidden-count)
    (insert "\n")))

(defun pi-coding-agent--find-tool-block-bounds ()
  "Find the bounds of the tool block at point.
Returns (START . END) if inside a tool block, nil otherwise."
  (let ((overlays (overlays-at (point))))
    (when-let* ((ov (seq-find (lambda (o) (overlay-get o 'pi-coding-agent-tool-block)) overlays)))
      (cons (overlay-start ov) (overlay-end ov)))))

(defun pi-coding-agent--find-toggle-button-in-region (start end)
  "Find a toggle button between START and END."
  (save-excursion
    (goto-char start)
    (let ((found nil))
      (while (and (not found) (< (point) end))
        (let ((btn (button-at (point))))
          (if (and btn (button-get btn 'pi-coding-agent-tool-toggle))
              (setq found btn)
            (forward-char 1))))
      found)))

(defun pi-coding-agent-toggle-tool-section ()
  "Toggle the section at point.
Completed thinking toggles first, then grouped activity, then legacy tool
output.  Other text falls back to `outline-cycle'."
  (interactive)
  (unless (or (pi-coding-agent--reading-toggle)
              (pi-coding-agent--toggle-thinking-block-at-point))
    (unless (and (pi-coding-agent--tool-activity-grouped-mode-p)
                 (pi-coding-agent--activity-toggle-at-point))
      (let ((original-pos (point)))
        (if-let* ((bounds (pi-coding-agent--find-tool-block-bounds)))
            (if-let* ((btn (pi-coding-agent--find-toggle-button-in-region
                            (car bounds) (cdr bounds))))
                (progn
                  (if (button-get btn 'pi-coding-agent-tool-call-id)
                      (pi-coding-agent--toggle-tool-summary btn)
                    (pi-coding-agent--toggle-tool-output btn))
                  ;; Try to restore position, clamped to new block bounds.
                  (when-let* ((new-bounds
                               (pi-coding-agent--find-tool-block-bounds)))
                    (goto-char (min original-pos (1- (cdr new-bounds))))))
              (or (pi-coding-agent--toggle-tool-activity-at-point)
                  (outline-cycle)))
          (if-let* ((cold-block (pi-coding-agent--cold-tool-block-at-point))
                    (tool-call-id
                     (plist-get (plist-get cold-block :metadata)
                                :tool-call-id)))
              (pi-coding-agent--open-tool-detail-buffer tool-call-id)
            (or (pi-coding-agent--toggle-tool-activity-at-point)
                (outline-cycle))))))))

;;;; Tool Block Cooling
;;
;; Completed tool blocks outside the hot tail (older than the most
;; recent `pi-coding-agent-hot-tail-turn-count' headed turns) are
;; cooled into plain text.  The cold form keeps the header, visible
;; preview, and lightweight authoritative target metadata, but drops
;; overlays, buttons, full-content payloads, and syntax-tagged rendering.

(defun pi-coding-agent--ensure-cold-tool-property-nonsticky ()
  "Keep cold tool authority from spreading across insertion boundaries."
  (unless (eq t (alist-get 'pi-coding-agent-cold-tool-block
                           text-property-default-nonsticky))
    (setq-local text-property-default-nonsticky
                (cons '(pi-coding-agent-cold-tool-block . t)
                      (assq-delete-all
                       'pi-coding-agent-cold-tool-block
                       (copy-sequence text-property-default-nonsticky))))))

(defun pi-coding-agent--tool-overlay-live-p (overlay)
  "Return non-nil when OVERLAY's tool block is still in the live registry."
  (when-let* ((rec (overlay-get overlay 'pi-coding-agent-tool-block-record))
              (id (pi-coding-agent--tool-block-tool-call-id rec)))
    (pi-coding-agent--tool-block-get id)))

(defun pi-coding-agent--completed-tool-overlay-p (overlay)
  "Return non-nil when OVERLAY is a completed (finalized) tool block.
Live tool blocks that are still executing are excluded."
  (and (overlayp overlay)
       (overlay-buffer overlay)
       (overlay-get overlay 'pi-coding-agent-tool-block)
       (not (eq overlay pi-coding-agent--pending-tool-overlay))
       (not (pi-coding-agent--tool-overlay-live-p overlay))
       (overlay-get overlay 'pi-coding-agent-header-end)))

(defun pi-coding-agent--tool-overlay-visible-body (overlay)
  "Return the currently visible body text for completed tool OVERLAY.
Extracts the text between the outer fence lines, removing only the
wrapper newline inserted before the closing fence.  Collapsed blocks
therefore cool into their visible preview only."
  (when-let* ((header-end-marker (overlay-get overlay 'pi-coding-agent-header-end))
              (header-end (and (markerp header-end-marker)
                               (marker-position header-end-marker)))
              (overlay-end (overlay-end overlay)))
    (save-excursion
      (goto-char header-end)
      (when-let* ((opening-fence (pi-coding-agent--fence-line-info-at-point)))
        (forward-line 1)
        (let ((content-start (point))
              (closing-start nil))
          (while (and (not closing-start) (< (point) overlay-end))
            (let ((line-info (pi-coding-agent--fence-line-info-at-point)))
              (when (pi-coding-agent--fence-closing-line-p opening-fence line-info)
                (setq closing-start (line-beginning-position))))
            (unless closing-start
              (forward-line 1)))
          (when closing-start
            (let ((wrapped-body (buffer-substring-no-properties
                                 content-start closing-start)))
              (if (string-suffix-p "\n" wrapped-body)
                  (substring wrapped-body 0 -1)
                wrapped-body))))))))

(defun pi-coding-agent--cold-tool-target-metadata
    (overlay header-end collapsed)
  "Return lightweight target metadata for cold tool OVERLAY.
HEADER-END is the current absolute end of its header.  COLLAPSED is non-nil
when the visible body is a mapped preview.  The result deliberately excludes
buttons, full content, markers, and absolute buffer positions."
  (let ((record (pi-coding-agent--tool-block-from-overlay overlay)))
    (list :order (and record (pi-coding-agent--tool-block-order record))
          :tool-call-id
          (and record (pi-coding-agent--tool-block-tool-call-id record))
          :tool-name (overlay-get overlay 'pi-coding-agent-tool-name)
          :path (overlay-get overlay 'pi-coding-agent-tool-path)
          :raw-path (overlay-get overlay 'pi-coding-agent-tool-raw-path)
          :path-error (overlay-get overlay 'pi-coding-agent-tool-path-error)
          :offset (overlay-get overlay 'pi-coding-agent-tool-offset)
          :summary (plist-get
                    (overlay-get overlay 'pi-coding-agent-tool-summary)
                    :summary)
          ;; Only collapsed previews need the small visible-line map.
          :line-map (and collapsed
                         (overlay-get overlay 'pi-coding-agent-line-map))
          :header-length (- header-end (overlay-start overlay)))))

(defun pi-coding-agent--tool-overlay-cold-metadata (overlay)
  "Return cold-history metadata for completed tool OVERLAY.
The result carries its visible body, lightweight target metadata and, for a
currently collapsed block, its hidden count.  Expanded blocks return no hidden
count because cold history must stay preview-only."
  (when-let* ((header-end (marker-position
                           (overlay-get overlay 'pi-coding-agent-header-end))))
    (let* ((summary-record
            (overlay-get overlay 'pi-coding-agent-tool-summary))
           (visible-body
            (or (plist-get summary-record :summary)
                (pi-coding-agent--tool-overlay-visible-body overlay)))
           (button (pi-coding-agent--find-toggle-button-in-region
                    header-end (overlay-end overlay)))
           (collapsed (and button
                           (not (button-get button
                                            'pi-coding-agent-expanded))))
           (hidden-count (and collapsed
                              (button-get button 'hidden-count))))
      (when visible-body
        (list :visible-body visible-body
            :target-metadata
            (pi-coding-agent--cold-tool-target-metadata
             overlay header-end collapsed)
              :summary-p (and summary-record t)
              :hidden-count (and (integerp hidden-count)
                                 (> hidden-count 0)
                                 hidden-count))))))

(defun pi-coding-agent--cool-tool-overlay-hidden
    (overlay metadata header-end &optional headings)
  "Cool OVERLAY with METADATA in hidden tool activity mode.
HEADER-END marks the boundary between the hidden header and the activity
line.  Keeps both in place, drops overlay, button and diff interactivity, and
records lightweight cold metadata so the activity line can be revealed and its
detail opened later.  HEADINGS may be a precomputed user-heading list."
  (let* ((ov-start (overlay-start overlay))
         (ov-end (overlay-end overlay))
         (target-metadata (plist-get metadata :target-metadata))
         (ordinal
          (pi-coding-agent--tool-activity-turn-ordinal ov-start headings))
         (reveal-p (pi-coding-agent--tool-activity-revealed-p ordinal))
         (inhibit-read-only t))
    (remove-overlays ov-start ov-end 'pi-coding-agent-diff-overlay t)
    (remove-text-properties
     ov-start ov-end '(pi-coding-agent-cold-tool-block nil))
    (delete-overlay overlay)
    (save-excursion
      (goto-char header-end)
      (let* ((body-start (point))
             (line-end (progn (forward-line 1) (point)))
             (activity-line (buffer-substring-no-properties body-start line-end)))
        ;; Drop expanded detail text, keeping only the reduced activity line.
        (when (< line-end ov-end)
          (delete-region line-end ov-end))
        (pi-coding-agent--hide-tool-activity ov-start (1- header-end) 'header)
        (unless reveal-p
          (pi-coding-agent--hide-tool-activity body-start line-end 'body))
        (pi-coding-agent--ensure-cold-tool-property-nonsticky)
        (add-text-properties
         ov-start (point)
         `(pi-coding-agent-cold-tool-block
           ,(plist-put (copy-sequence target-metadata)
                       :activity-line activity-line)))))
    t))

(defun pi-coding-agent--cool-tool-overlay (overlay &optional headings)
  "Rewrite completed tool OVERLAY into its cold plain-history form.
Preserves the header and visible preview, drops overlays, buttons, and
diff annotations.  HEADINGS may be a precomputed user-heading list."
  (when (pi-coding-agent--completed-tool-overlay-p overlay)
    (when-let* ((metadata (pi-coding-agent--tool-overlay-cold-metadata overlay))
                (visible-body (plist-get metadata :visible-body))
                (header-end (marker-position
                             (overlay-get overlay 'pi-coding-agent-header-end))))
      (if (pi-coding-agent--tool-activity-hidden-mode-p)
          (pi-coding-agent--cool-tool-overlay-hidden
           overlay metadata header-end headings)
      (let* ((inhibit-read-only t)
             (hidden-count (plist-get metadata :hidden-count))
             (target-metadata (plist-get metadata :target-metadata))
             (summary-p (plist-get metadata :summary-p))
             (cold-body
              (if summary-p
                  (concat visible-body "\n")
                (concat
                 (pi-coding-agent--wrap-in-src-block visible-body nil)
                 "\n"
                 (when hidden-count
                   (concat (pi-coding-agent--tool-hidden-line-label hidden-count)
                           "\n")))))
             (ov-start (overlay-start overlay))
             (ov-end (overlay-end overlay)))
        (remove-overlays ov-start ov-end 'pi-coding-agent-diff-overlay t)
        (remove-text-properties
         ov-start ov-end '(pi-coding-agent-cold-tool-block nil))
        (delete-overlay overlay)
        (save-excursion
          (goto-char header-end)
          (delete-region header-end ov-end)
          (if summary-p
              (pi-coding-agent--insert-tool-summary-fragment cold-body)
            (insert cold-body))
          (pi-coding-agent--ensure-cold-tool-property-nonsticky)
          (add-text-properties
           ov-start (point)
           `(pi-coding-agent-cold-tool-block ,target-metadata)))
        t)))))

(defun pi-coding-agent--cool-completed-tool-blocks (overlays)
  "Cool the given completed tool OVERLAYS.
Blocks are processed from the end of the buffer backward so region
rewrites do not disturb remaining candidates."
  (let* ((candidates (seq-filter #'pi-coding-agent--completed-tool-overlay-p
                                 overlays))
         (sorted (sort (copy-sequence candidates)
                       (lambda (a b)
                         (> (overlay-start a) (overlay-start b)))))
         (headings (pi-coding-agent--collect-you-headings)))
    (pi-coding-agent--with-scroll-preservation
      (save-excursion
        (dolist (overlay sorted)
          (pi-coding-agent--cool-tool-overlay overlay headings)))))
  (force-mode-line-update t))

(defun pi-coding-agent--cool-completed-tool-blocks-outside-hot-tail ()
  "Cool completed tool blocks that fall before the hot-tail boundary.
Uses the same `pi-coding-agent--hot-tail-start' marker that tables
use for resize scope, so there is one unified hot-tail concept."
  (when (and (markerp pi-coding-agent--hot-tail-start)
             (> (marker-position pi-coding-agent--hot-tail-start) (point-min)))
    (let* ((boundary (marker-position pi-coding-agent--hot-tail-start))
           (cold-overlays
            (seq-filter (lambda (ov)
                          (and (pi-coding-agent--completed-tool-overlay-p ov)
                               (< (overlay-start ov) boundary)))
                        (overlays-in (point-min) boundary))))
      (when cold-overlays
        (pi-coding-agent--cool-completed-tool-blocks cold-overlays)))))

;;;; File Navigation

(defun pi-coding-agent--positive-location-p (value)
  "Return non-nil when VALUE is a positive one-based integer."
  (and (integerp value) (> value 0)))

(defun pi-coding-agent--diff-line-at-point ()
  "Extract line number from diff line at point.
Returns the line number if point is on an added, removed, or context
line, nil otherwise.
Diff format: [+- ] LINENUM content.
For example: '+ 7     code', '-12     code', or '  9     context'."
  (save-excursion
    (beginning-of-line)
    (when (looking-at "^[ +-] *\\([1-9][0-9]*\\)\\(?:[ \t]+\\|$\\)")
      (string-to-number (match-string 1)))))

(defun pi-coding-agent--fence-line-info-at-point ()
  "Return fence info for current line, or nil when not on a fence line.
Return value is plist `(:char CHAR :len LEN :trailing TEXT)'.
TEXT is everything after the fence run on this line.
Only recognizes fences indented by at most three spaces."
  (save-excursion
    (beginning-of-line)
    (let ((indent-start (point)))
      (skip-chars-forward " ")
      (let ((indent (- (point) indent-start))
            (char (char-after)))
        (when (and (<= indent 3)
                   (memq char '(?` ?~)))
          (let ((start (point)))
            (skip-chars-forward (char-to-string char))
            (let ((len (- (point) start)))
              (when (>= len 3)
                (list :char char
                      :len len
                      :trailing (buffer-substring-no-properties
                                 (point) (line-end-position)))))))))))

(defun pi-coding-agent--fence-closing-line-p (fence line-info)
  "Return non-nil when LINE-INFO closes FENCE.
FENCE and LINE-INFO are plists from
`pi-coding-agent--fence-line-info-at-point'."
  (and line-info
       (= (plist-get line-info :char) (plist-get fence :char))
       (>= (plist-get line-info :len) (plist-get fence :len))
       (string-match-p "^[ \t]*$" (plist-get line-info :trailing))))

(defun pi-coding-agent--code-block-line-at-point (&optional start-pos)
  "Return line number within code block content at point.
Supports both backtick and tilde fenced blocks.  Returns nil unless
point is on a content line inside an open fenced block.
When START-POS is non-nil, parse fences starting from that position."
  (save-excursion
    (let* ((target-line (line-number-at-pos))
           (scan-start (or start-pos (point-min)))
           (open-fence nil)
           (open-line nil)
           (result nil)
           line-no)
      (goto-char scan-start)
      (beginning-of-line)
      (setq line-no (line-number-at-pos))
      (while (and (<= line-no target-line) (not result))
        (let ((line-info (pi-coding-agent--fence-line-info-at-point)))
          (cond
           (open-fence
            (cond
             ((pi-coding-agent--fence-closing-line-p open-fence line-info)
              (setq open-fence nil)
              (setq open-line nil))
             ((= line-no target-line)
              (setq result (- line-no open-line)))))
           (line-info
            (setq open-fence line-info)
            (setq open-line line-no))))
        (forward-line 1)
        (setq line-no (1+ line-no)))
      result)))

(defun pi-coding-agent--tool-overlay-collapsed-p (overlay)
  "Return non-nil when OVERLAY is currently collapsed.
Collapsed tool blocks contain a toggle button whose
`pi-coding-agent-expanded' property is nil.  Expanded blocks and
non-collapsible blocks return nil."
  (when-let* ((btn (pi-coding-agent--find-toggle-button-in-region
                   (overlay-start overlay)
                   (overlay-end overlay))))
    (not (button-get btn 'pi-coding-agent-expanded))))

(defun pi-coding-agent--tool-line-from-metadata
    (tool-name stored-offset line-map header-end use-line-map)
  "Calculate the file line at point from tool rendering metadata.
TOOL-NAME and STORED-OFFSET identify tool semantics.  LINE-MAP maps visible
preview rows when USE-LINE-MAP is non-nil.  HEADER-END bounds fence parsing.
Invalid read offsets and positions without a meaningful file row return nil."
  (let ((offset (cond
                 ((not (equal tool-name "read")) 1)
                 ((null stored-offset) 1)
                 ((and (integerp stored-offset) (> stored-offset 0))
                  stored-offset))))
    (if (equal tool-name "edit")
        ;; Edit navigation uses the explicit line number in diff rows.
        (pi-coding-agent--diff-line-at-point)
      (when offset
        (if (and use-line-map line-map header-end)
            ;; Collapsed preview strips blank lines, so its authoritative map
            ;; must not fall through to expanded code-block coordinates.
            (save-excursion
              (let* ((current-line (line-number-at-pos))
                     (header-line (line-number-at-pos header-end))
                     (lines-from-header (- current-line header-line))
                     (map-index (1- lines-from-header)))
                (when (and (>= map-index 0) (< map-index (length line-map)))
                  (let ((mapped-line (aref line-map map-index)))
                    (when (pi-coding-agent--positive-location-p mapped-line)
                      (+ mapped-line (1- offset)))))))
          ;; Expanded/full output preserves blank lines: derive from code block.
          (when-let* ((header-end header-end)
                      (block-line
                       (pi-coding-agent--code-block-line-at-point header-end)))
            (+ block-line (1- offset))))))))

(defun pi-coding-agent--tool-line-at-point (overlay)
  "Calculate the physical file line at point for hot tool OVERLAY.
Any chat restriction is restored exactly after the authoritative lookup."
  (save-restriction
    (widen)
    (let ((line-map (overlay-get overlay 'pi-coding-agent-line-map))
          (header-end (overlay-get overlay 'pi-coding-agent-header-end))
          (tool-name (overlay-get overlay 'pi-coding-agent-tool-name))
          (offset (overlay-get overlay 'pi-coding-agent-tool-offset)))
      (if (and (overlay-get overlay 'pi-coding-agent-tool-summary)
               (not (overlay-get overlay
                                 'pi-coding-agent-tool-detail-expanded)))
          (if (equal tool-name "read") (or offset 1) 1)
        (pi-coding-agent--tool-line-from-metadata
         tool-name offset line-map header-end
         (and line-map header-end
              (pi-coding-agent--tool-overlay-collapsed-p overlay)))))))

(cl-defun pi-coding-agent--make-file-target
    (source raw emacs-path &key line column range bounds fragment label)
  "Return a resolved file target for SOURCE and RAW candidate.
EMACS-PATH is the normalized local or TRAMP path for Emacs operations.
The returned plist has this contract:

  `:source'     is `:tool', `:link', or `:text';
  `:raw'        is the original metadata, link destination, or text candidate;
  `:display'    is that candidate escaped for prompts and messages;
  `:emacs-path' is the normalized path for Emacs file operations;
  `:shell-path' is the unquoted path in the local or TRAMP shell namespace;
  `:shell-path-error' explains why no safe shell path can be represented;
  `:shell-directory' is the canonical directory selecting that shell host;
  `:line', `:column', and `:range' are optional source locations;
  `:bounds'     is an optional cons of buffer positions;
  `:fragment'   is an optional local-link fragment, outside filesystem paths;
  `:label'      is an optional control-safe Markdown link label.

Keyword arguments LINE, COLUMN, RANGE, BOUNDS, FRAGMENT, and LABEL supply those
fields.  Representable shell paths are absolute or remote-home-rooted, so
leading-dash relative names cannot become options.  A shell-only conversion
error is stored
rather than signaled, leaving `:emacs-path' usable by Emacs-only consumers.
Shell consumers must use `pi-coding-agent--file-target-shell-path' or the
exactly-once quoted `pi-coding-agent--file-target-shell-argument'; `:shell-path'
is not command text.  Constructing a target does not check file existence."
  (let ((anchor (pi-coding-agent--chat-session-directory))
        shell-path shell-path-error)
    (condition-case err
        (setq shell-path
              (pi-coding-agent--shell-command-path emacs-path anchor))
      (user-error
       (setq shell-path-error (error-message-string err))))
    (list :source source
          :raw raw
          :display (pi-coding-agent--escape-control-chars-for-display raw)
          :emacs-path emacs-path
          :shell-path shell-path
          :shell-path-error shell-path-error
          :shell-directory anchor
          :line line
          :column column
          :range range
          :bounds bounds
          :fragment fragment
          :label label)))

(defun pi-coding-agent--file-target-shell-path (target)
  "Return TARGET's unquoted shell-local path, or signal `user-error'.
Shell conversion failures are delayed until this shell-action boundary so
Emacs-only target consumers can always use a valid `:emacs-path'."
  (or (plist-get target :shell-path)
      (user-error "%s" (or (plist-get target :shell-path-error)
                            "File target has no shell path"))))

(defun pi-coding-agent--file-target-shell-argument (target)
  "Return TARGET safely quoted exactly once as one shell operand.
The result is suitable for a `shell-command' run with TARGET's
`:shell-directory' as `default-directory'."
  (pi-coding-agent--shell-quote-path
   (pi-coding-agent--file-target-shell-path target)
   (plist-get target :shell-directory)))

(defun pi-coding-agent--isolated-shell-star-p (command index)
  "Return non-nil when COMMAND has an isolated `*' at INDEX.
This is Dired's shell-agnostic textual rule: both neighbors must independently
be a string edge, an ASCII space, or a tab.  Quotes and backslashes have no
special meaning; explicit marker placement is the user's responsibility."
  (and (eq (aref command index) ?*)
       (or (zerop index)
           (memq (aref command (1- index)) '(?\s ?\t)))
       (or (= (1+ index) (length command))
           (memq (aref command (1+ index)) '(?\s ?\t)))))

(defun pi-coding-agent--simple-shell-command-p (body)
  "Return non-nil when BODY is safe for automatic file-argument appending.
This is an explicit fail-closed ASCII whitelist, not a shell parser:

  BODY := H* COMMAND (H+ OPTION)* H*
  H := ASCII space or tab
  COMMAND := one or more of A-Z a-z 0-9 _ + . / -,
             containing at least one of A-Z a-z 0-9 _ and not being a
             path metatoken such as `.`, `..`, or `/`
  OPTION := `-` followed by one or more of A-Z a-z 0-9 _ + . / : = , -

Thus ordinary commands such as `file`, `cat`, `wc -l`, and path-like command
words are accepted.  Arguments other than options, controls, non-ASCII space,
quotes, escapes, comments, redirections, substitutions, and globs are rejected."
  (when (and
         (stringp body)
         (string-match
          (concat "\\`[ \t]*\\([A-Za-z0-9_+./-]+\\)"
                  "\\(?:[ \t]+-[A-Za-z0-9_+./:=,-]+\\)*"
                  "[ \t]*\\'")
          body))
    (let ((command (match-string 1 body)))
      (and (string-match-p "[A-Za-z0-9_]" command)
           (not (member command '("." ".." "/" "./" "../" "-" "--")))))))

(defun pi-coding-agent--terminal-shell-async-start (command)
  "Return start of COMMAND's narrow native async suffix, or nil.
The suffix is one ampersand preceded by one or more ASCII spaces or tabs and
followed only by ASCII spaces or tabs.  Scan backward once so malformed long
near-suffixes cannot cause regular-expression backtracking."
  (let ((index (length command)))
    (while (and (> index 0)
                (memq (aref command (1- index)) '(?\s ?\t)))
      (setq index (1- index)))
    (when (and (> index 0)
               (eq (aref command (1- index)) ?&))
      (let ((ampersand (1- index)))
        (setq index ampersand)
        (while (and (> index 0)
                    (memq (aref command (1- index)) '(?\s ?\t)))
          (setq index (1- index)))
        (and (< index ampersand) index)))))

(defun pi-coding-agent--shell-command-with-file (command argument)
  "Return validated COMMAND with already-quoted file ARGUMENT supplied.
ARGUMENT is safe shell text and is never quoted again.  Every `*' with
string-edge, ASCII-space, or tab boundaries on both sides is replaced linearly;
quotes and escapes do not alter this Dired-style textual marker grammar.  A
marker permits explicit compound, control, and multiline shell syntax.

Without a marker, append ARGUMENT only when the body satisfies
`pi-coding-agent--simple-shell-command-p'.  Recognize asynchronous execution
only as one terminal ` &' suffix whose ampersand is preceded by ASCII space or
tab; strip that suffix before substitution and validation, then reattach it.
Reject blank bodies and any other raw terminal ampersand before `shell-command'
can classify it asynchronously."
  (let ((async-start (pi-coding-agent--terminal-shell-async-start command))
        async-suffix)
    (when async-start
      (setq async-suffix (substring command async-start)
            command (substring command 0 async-start)))
    (when (or (string-match-p "\\`[ \t]*\\'" command)
              (and (not async-suffix)
                   (string-match-p "\\`[ \t]*&[ \t]*\\'" command)))
      (user-error "Shell command cannot be empty"))
    (let ((index 0)
          (last 0)
          (marker-p nil)
          parts)
      (while (< index (length command))
        (when (and (eq (aref command index) ?*)
                   (pi-coding-agent--isolated-shell-star-p command index))
          (setq marker-p t)
          (push (substring command last index) parts)
          (push argument parts)
          (setq last (1+ index)))
        (setq index (1+ index)))
      (let ((body
             (if marker-p
                 (progn
                   (push (substring command last) parts)
                   (apply #'concat (nreverse parts)))
               (unless (pi-coding-agent--simple-shell-command-p command)
                 (user-error
                  (concat "Compound shell commands require an isolated * "
                          "file placeholder")))
               (concat command " " argument))))
        (when (string-match-p "&[ \t]*\\'" body)
          (user-error
           "Ambiguous terminal ampersand; use a terminal ` &' suffix"))
        (concat body async-suffix)))))

(defun pi-coding-agent--strict-text-file-path-p (path quoted)
  "Return non-nil when PATH has the strict plain-text file grammar.
PATH must be absolute, home-relative, explicitly relative with `./', or have
at least two slash-separated relative components.  When QUOTED is non-nil,
ASCII spaces are also allowed in a final component with a conventional file
extension.  This keeps the accepted quoted form narrow enough to reject common
prose and command tails.  Empty, dot, and dot-dot components are rejected."
  (when (and (stringp path) (not (string-empty-p path)))
    (let ((body (cond
                 ((string-prefix-p "./" path) (substring path 2))
                 ((string-prefix-p "~/" path) (substring path 2))
                 ((string-prefix-p "/" path) (substring path 1))
                 ((string-match-p "/" path) path))))
      (let ((components (and body (split-string body "/" nil))))
        (and body
             (not (string-empty-p body))
             (not (string-suffix-p "/" body))
             (or (not quoted)
                 (cl-every (lambda (component)
                             (not (string-match-p " " component)))
                           (butlast components)))
             (or (not quoted)
                 (not (string-match-p " " path))
                 (string-match-p
                  "\\.[[:alnum:]][-[:alnum:]_.+]*\\'"
                  (car (last components))))
             (cl-every
              (lambda (component)
                (and (not (member component '("" "." "..")))
                     (or (not quoted)
                         (equal component (string-trim component)))
                     (string-match-p
                      (if quoted
                          "\\`[-[:alnum:]_.+ ]+\\'"
                        "\\`[-[:alnum:]_.+]+\\'")
                      component)))
              components))))))

(defconst pi-coding-agent--max-text-file-candidate-length 4096
  "Maximum number of characters in a plain-text file candidate.
This matches the common conservative PATH_MAX scale while bounding regexp
input, allocation, and at-point scans even for generated chat lines.  It is a
character bound because Emacs buffer and string positions count characters.")

(defconst pi-coding-agent--text-file-input-radius
  (+ 2 (* 2 pi-coding-agent--max-text-file-candidate-length))
  "Maximum source-text radius inspected around a file-target point.
One candidate length covers candidate text; the second retains bounded wrapper,
escape-parity, hidden-markup, and quote-authority context.")

(defun pi-coding-agent--parse-text-file-candidate (raw quoted start end)
  "Parse strict plain-text file candidate RAW between START and END.
QUOTED permits spaces in the path.  START and END are caller-owned offsets
returned unchanged as `:bounds'.  Return nil unless all of RAW matches the
path grammar, optionally followed by `:LINE', `:LINE:COLUMN', or
`#LSTART-LEND'.  A `:LINE' or `:LINE:COLUMN' may itself be followed by one
terminal diagnostic-separator colon.  That separator is excluded from `:raw'
and `:bounds'; arbitrary path colons and no-space diagnostic prose remain
invalid.  Candidates longer than
`pi-coding-agent--max-text-file-candidate-length' are rejected before any
regexp runs.  This pure helper performs no buffer access or file I/O."
  (when (and (stringp raw)
             (<= (length raw)
                 pi-coding-agent--max-text-file-candidate-length))
    (let ((case-fold-search nil)
          (path raw)
          (candidate-raw raw)
          (candidate-end end)
          line column range diagnostic-separator)
      (cond
       ((string-match
         "\\`\\(.*\\):\\([1-9][0-9]*\\):\\([1-9][0-9]*\\)\\(:\\)?\\'"
         raw)
        (setq path (match-string 1 raw)
              line (string-to-number (match-string 2 raw))
              column (string-to-number (match-string 3 raw))
              diagnostic-separator (match-beginning 4)))
       ((string-match
         "\\`\\(.*\\):\\([1-9][0-9]*\\)\\(:\\)?\\'" raw)
        (setq path (match-string 1 raw)
              line (string-to-number (match-string 2 raw))
              diagnostic-separator (match-beginning 3)))
       ((string-match
         "\\`\\(.*\\)#L\\([1-9][0-9]*\\)-L\\([1-9][0-9]*\\)\\'" raw)
        (let ((first (string-to-number (match-string 2 raw)))
              (last (string-to-number (match-string 3 raw))))
          (when (<= first last)
            (setq path (match-string 1 raw)
                  line first
                  range (cons first last))))))
      (when diagnostic-separator
        (setq candidate-raw (substring raw 0 -1)
              candidate-end (1- end)))
      (when (and (or (not (string-match-p "#L" raw)) range)
                 (pi-coding-agent--strict-text-file-path-p path quoted))
        (list :raw candidate-raw
              :path path
              :line line
              :column column
              :range range
              :diagnostic-separator (and diagnostic-separator t)
              :bounds (cons start candidate-end))))))

(defun pi-coding-agent--text-file-diagnostic-context-p
    (candidate text lexical-end following-index)
  "Return non-nil when CANDIDATE has valid diagnostic context in TEXT.
Ordinary candidates always pass.  A diagnostic separator must be the actual
last character of the lexical candidate ending at LEXICAL-END, followed at
FOLLOWING-INDEX by exactly one ASCII space and non-whitespace diagnostic text.
Callers place FOLLOWING-INDEX after any authoritative quote wrapper."
  (or (not (plist-get candidate :diagnostic-separator))
      (let ((separator (cdr (plist-get candidate :bounds))))
        (and (= (1+ separator) lexical-end)
             (< (1+ following-index) (length text))
             (eq (aref text separator) ?:)
             (eq (aref text following-index) ?\s)
             (not (pi-coding-agent--text-file-whitespace-p
                   (aref text (1+ following-index))))))))

(defun pi-coding-agent--single-quote-boundary-p (text index opening)
  "Return non-nil when the quote at INDEX in TEXT is a wrapper boundary.
When OPENING is non-nil, accept line start, whitespace, or an opening Markdown
wrapper before the quote.  Otherwise accept line end, whitespace, trailing
punctuation, or a closing Markdown wrapper after it."
  (let ((neighbor-index (if opening (1- index) (1+ index))))
    (or (< neighbor-index 0)
        (>= neighbor-index (length text))
        (memq (aref text neighbor-index)
              (string-to-list
               (if opening " \t([{<" " \t.,;!?)]}>"))))))

(defun pi-coding-agent--escaped-text-quote-p (text index)
  "Return non-nil when the quote at INDEX in TEXT is backslash-escaped.
An overlong backslash run is conservatively treated as escaped."
  (let ((cursor (1- index))
        (remaining pi-coding-agent--max-text-file-candidate-length)
        (slashes 0))
    (while (and (>= cursor 0) (> remaining 0)
                (eq (aref text cursor) ?\\))
      (setq slashes (1+ slashes)
            cursor (1- cursor)
            remaining (1- remaining)))
    (or (and (= remaining 0) (>= cursor 0)
             (eq (aref text cursor) ?\\))
        (cl-oddp slashes))))

(defun pi-coding-agent--text-wrapper-quote-p (text index quote opening)
  "Return non-nil when TEXT at INDEX is a usable QUOTE wrapper.
OPENING selects the boundary direction.  Backslash-escaped quotes are literal.
Single quotes use prose boundaries; backticks use the same conservative
orientation, except an unescaped backtick after an even backslash run may open."
  (and (eq (aref text index) quote)
       (not (pi-coding-agent--escaped-text-quote-p text index))
       (or (pi-coding-agent--single-quote-boundary-p text index opening)
           (and opening (eq quote ?`) (> index 0)
                (eq (aref text (1- index)) ?\\)))))

(defun pi-coding-agent--text-wrapper-bounds-at-index (text index quote)
  "Return non-crossing QUOTE wrapper bounds around INDEX in TEXT.
The returned cons excludes delimiters.  Backtick delimiter runs pair only with
runs of the same length, so ordinary Markdown double-backtick spans work while
embedded shorter runs remain content.  Single quotes remain one-character
prose wrappers.  Pairing scans only bounded TEXT from left to right.  A new
unambiguous opener supersedes an unmatched opener; a matching closer, including
a whitespace-ambiguous delimiter, closes the active opener.  Thus completed
spans on either side of INDEX cannot cross-pair, while an unrelated unmatched
earlier opener cannot poison a later local pair.  Overlong contents still
return bounds so the wrapper remains authoritative-invalid rather than exposing
an inner path token."
  (let ((cursor 0)
        (limit (length text))
        opening found)
    (while (and (not found) (< cursor limit))
      (if (or (not (eq (aref text cursor) quote))
              (pi-coding-agent--escaped-text-quote-p text cursor))
          (setq cursor (1+ cursor))
        (let* ((run-start cursor)
               (run-end
                (if (eq quote ?`)
                    (progn
                      (while (and (< cursor limit)
                                  (eq (aref text cursor) quote))
                        (setq cursor (1+ cursor)))
                      cursor)
                  (1+ cursor)))
               (run-length (- run-end run-start))
               (opens (pi-coding-agent--text-wrapper-quote-p
                       text run-start quote t))
               (closes (pi-coding-agent--text-wrapper-quote-p
                        text (1- run-end) quote nil)))
          (cond
           ((null opening)
            (when opens
              (setq opening (list run-start run-end run-length))))
           ((and closes (= run-length (nth 2 opening)))
            (when (<= (nth 1 opening) index run-start)
              (setq found (cons (nth 1 opening) run-start)))
            (setq opening nil))
           (opens
            (setq opening (list run-start run-end run-length))))
          (setq cursor run-end))))
    found))

(defun pi-coding-agent--text-wrapper-extent (text bounds quote)
  "Return BOUNDS expanded to include surrounding QUOTE delimiters in TEXT."
  (let ((start (1- (car bounds)))
        (end (cdr bounds)))
    (when (eq quote ?`)
      (while (and (> start 0) (eq (aref text (1- start)) quote))
        (setq start (1- start)))
      (while (and (< end (length text)) (eq (aref text end) quote))
        (setq end (1+ end))))
    (cons start (if (eq quote ?`) end (1+ end)))))

(defun pi-coding-agent--quoted-text-file-candidate-at-index (text index)
  "Return a quoted file candidate surrounding INDEX in TEXT, or nil.
Only the nearest unescaped wrapper pair of each supported kind is considered,
so unrelated or unmatched earlier wrappers cannot poison local lookup.
Markdown backtick spans take authority over nested prose single quotes."
  (catch 'authoritative-wrapper
    (dolist (quote '(?` ?'))
      (when-let* ((bounds
                   (pi-coding-agent--text-wrapper-bounds-at-index
                    text index quote)))
        (throw
         'authoritative-wrapper
         (when-let* ((candidate
                      (pi-coding-agent--parse-text-file-candidate
                       (substring text (car bounds) (cdr bounds))
                       t (car bounds) (cdr bounds)))
                     (candidate-bounds (plist-get candidate :bounds))
                     ((<= (car candidate-bounds) index
                          (cdr candidate-bounds)))
                     ((pi-coding-agent--text-file-diagnostic-context-p
                       candidate text (cdr bounds) (1+ (cdr bounds)))))
           (plist-put candidate :extent
                      (pi-coding-agent--text-wrapper-extent
                       text bounds quote))))))))

(defun pi-coding-agent--inside-text-wrapper-p (text index)
  "Return non-nil when INDEX is inside a supported wrapper in TEXT."
  (seq-some (lambda (quote)
              (pi-coding-agent--text-wrapper-bounds-at-index
               text index quote))
            '(?' ?`)))

(defun pi-coding-agent--text-file-whitespace-p (character)
  "Return non-nil when CHARACTER delimits an unquoted candidate."
  (memq character '(?\s ?\t ?\n ?\r)))

(defun pi-coding-agent--unquoted-text-file-candidate-at-index (text index)
  "Return the whitespace-bounded candidate at INDEX in TEXT, or nil.
Scanning stops after `pi-coding-agent--max-text-file-candidate-length'
characters in either direction.  Markdown wrappers and trailing punctuation
are excluded exactly as in the strict first-slice grammar."
  (let* ((length (length text))
         (probe (cond
                 ((and (< index length)
                       (not (pi-coding-agent--text-file-whitespace-p
                             (aref text index))))
                  index)
                 ((and (> index 0)
                       (not (pi-coding-agent--text-file-whitespace-p
                             (aref text (1- index)))))
                  (1- index)))))
    (when probe
      (let ((begin probe)
            (end (1+ probe))
            (remaining pi-coding-agent--max-text-file-candidate-length)
            overlong token-begin token-end)
        (while (and (> begin 0)
                    (not (pi-coding-agent--text-file-whitespace-p
                          (aref text (1- begin))))
                    (> remaining 0))
          (setq begin (1- begin)
                remaining (1- remaining)))
        (when (and (> begin 0)
                   (not (pi-coding-agent--text-file-whitespace-p
                         (aref text (1- begin)))))
          (setq overlong t))
        (setq remaining pi-coding-agent--max-text-file-candidate-length)
        (while (and (< end length)
                    (not (pi-coding-agent--text-file-whitespace-p
                          (aref text end)))
                    (> remaining 0))
          (setq end (1+ end)
                remaining (1- remaining)))
        (when (and (< end length)
                   (not (pi-coding-agent--text-file-whitespace-p
                         (aref text end))))
          (setq overlong t))
        (unless (or overlong
                    (> (- end begin)
                       pi-coding-agent--max-text-file-candidate-length))
          (setq token-begin begin
                token-end end)
          (let (html-closing-tag)
            (while (and (< begin end)
                        (memq (aref text begin) '(?\( ?\[ ?\{)))
              (setq begin (1+ begin)))
            (setq html-closing-tag
                  (and (< (1+ begin) end)
                       (eq (aref text begin) ?<)
                       (eq (aref text (1+ begin)) ?/)))
            (while (and (< begin end) (eq (aref text begin) ?<))
              (setq begin (1+ begin)))
            (while (and (< begin end)
                        (memq (aref text (1- end))
                              (string-to-list ".,;!?)]}>")))
              (setq end (1- end)))
            (when (and (<= begin index end)
                       (not html-closing-tag))
              (let ((raw (substring text begin end)))
                ;; Quote-aware parsing owns tokens containing supported quotes.
                (unless (string-match-p "[`']" raw)
                  (when-let* ((candidate
                               (pi-coding-agent--parse-text-file-candidate
                                raw nil begin end))
                              (candidate-bounds
                               (plist-get candidate :bounds))
                              ((<= begin index (cdr candidate-bounds)))
                              ((or
                                (not (plist-get
                                      candidate :diagnostic-separator))
                                (and (= end token-end)
                                     (pi-coding-agent--text-file-diagnostic-context-p
                                      candidate text end token-end)))))
                    (plist-put candidate :extent
                               (cons token-begin token-end))))))))))))

(defun pi-coding-agent--text-file-candidate-at-index (text index)
  "Return the strict file candidate at INDEX in one-line TEXT, or nil.
Lookup is exact rather than nearest-on-line: INDEX must fall within, or at the
exclusive end boundary of, the candidate text.  Work and allocations are
bounded around INDEX; unrelated candidates are never collected or parsed."
  (when (and (stringp text) (integerp index)
             (<= 0 index) (<= index (length text)))
    (or (pi-coding-agent--quoted-text-file-candidate-at-index text index)
        (pi-coding-agent--unquoted-text-file-candidate-at-index text index))))

(defun pi-coding-agent--bounded-line-window-at-point ()
  "Return bounded current-line window metadata around point.
The plist contains `:start', `:end', `:start-complete', and `:end-complete'.
Complete edges are real line or buffer boundaries; incomplete edges are the
explicit candidate scan limit.  No operation searches farther than that limit."
  (let* ((origin (point))
         (lower (max (point-min)
                     (- origin pi-coding-agent--text-file-input-radius)))
         (upper (min (point-max)
                     (+ origin pi-coding-agent--text-file-input-radius)))
         start end start-complete end-complete)
    (save-excursion
      (goto-char origin)
      (if (search-backward "\n" lower t)
          (setq start (1+ (point))
                start-complete t)
        (setq start lower
              start-complete (= lower (point-min))))
      (goto-char origin)
      (if (search-forward "\n" upper t)
          (setq end (1- (point))
                end-complete t)
        (setq end upper
              end-complete (= upper (point-max)))))
    (list :start start :end end
          :start-complete start-complete :end-complete end-complete)))

(defun pi-coding-agent--raw-text-file-candidate-visible-p
    (candidate window-start)
  "Return non-nil when raw CANDIDATE text is visible at WINDOW-START.
Wrapper delimiters are outside candidate bounds.  Hidden text inside the raw
candidate instead belongs to visible projection, which will derive a candidate
from what the user actually sees."
  (let* ((bounds (plist-get candidate :bounds))
         (start (+ window-start (car bounds)))
         (end (+ window-start (cdr bounds))))
    (equal (plist-get candidate :raw)
           (substring-no-properties
            (pi-coding-agent--visible-text start end)))))

(defun pi-coding-agent--raw-diagnostic-context-visible-p
    (candidate window-start)
  "Return non-nil when CANDIDATE's context at WINDOW-START is visible.
Hidden Markdown may not fabricate the separator, required space, or first
diagnostic character.  Ordinary non-diagnostic candidates always pass."
  (or (not (plist-get candidate :diagnostic-separator))
      (let* ((bounds (plist-get candidate :bounds))
             (separator (+ window-start (cdr bounds)))
             (following
              (+ window-start
                 (cdr (or (plist-get candidate :extent) bounds)))))
        (and (pi-coding-agent--visible-text-span-p separator)
             (pi-coding-agent--visible-text-span-p following)
             (pi-coding-agent--visible-text-span-p (1+ following))))))

(defun pi-coding-agent--target-closing-markdown-source-p (start end)
  "Return non-nil when omitted source in START..END only closes target markup.
Accept emphasis/code delimiter runs or one link-label close plus a simple hidden
destination and trailing delimiters.  This intentionally narrow grammar keeps
unrelated invisible text from fabricating diagnostic context."
  (let ((source (buffer-substring-no-properties start end)))
    (or (string-empty-p source)
        (string-match-p "\\`[*_`]+\\'" source)
        (string-match-p
         "\\`]\\(?:([^ \t\r\n()]*)\\)?[*_`]*\\'" source))))

(defun pi-coding-agent--visible-diagnostic-context-source-p
    (candidate visible-input)
  "Return non-nil when projected CANDIDATE has literal diagnostic text.
VISIBLE-INPUT supplies its visible-to-source position map.  Only narrow
source-proven target-closing Markdown may lie between the separator and its
visible space.  The first diagnostic character must immediately follow that
space in source.  Thus unrelated hidden markup cannot fabricate the grammar."
  (or (not (plist-get candidate :diagnostic-separator))
      (let* ((separator (cdr (plist-get candidate :bounds)))
             (positions (plist-get visible-input :positions))
             (separator-source (aref positions separator))
             (space-source (aref positions (1+ separator)))
             (diagnostic-source (aref positions (+ separator 2))))
        (and (= diagnostic-source (1+ space-source))
             (pi-coding-agent--target-closing-markdown-source-p
              (1+ separator-source) space-source)))))

(defun pi-coding-agent--visible-file-candidate-buffer-bounds
    (candidate visible-input)
  "Map nonempty visible CANDIDATE bounds through VISIBLE-INPUT.
Return the real buffer envelope.  Internal hidden markup remains inside that
envelope, while hidden delimiters and link destinations remain outside it."
  (let* ((bounds (plist-get candidate :bounds))
         (start (car bounds))
         (end (cdr bounds))
         (positions (plist-get visible-input :positions)))
    (when (< start end)
      (cons (aref positions start)
            (1+ (aref positions (1- end)))))))

(defun pi-coding-agent--markdown-code-span-at-point-p (start end)
  "Return non-nil when point is fontified as inline code in START..END.
Check both sides of a visible boundary.  This preserves authoritative code-span
semantics when its delimiters are outside the bounded resolver window."
  (seq-some
   (lambda (position)
     (let ((face (and (<= start position) (< position end)
                      (get-char-property position 'face))))
       (or (eq face 'md-ts-code)
           (and (listp face) (memq 'md-ts-code face)))))
   (list (point) (1- (point)))))

(define-error 'pi-coding-agent-semantic-link-parser-error
  "Semantic Markdown parser failure")

(defvar pi-coding-agent--semantic-link-resolver-parsers nil
  "Dynamically bound identities of live semantic resolver parsers.
The `:active' sentinel distinguishes resolver lookup from direct helper tests.
A parser remains registered only when its direct deletion fails, allowing outer
cleanup to retry that exact identity without claiming unrelated new parsers.")

(defvar pi-coding-agent--semantic-code-span-at-point nil
  "Dynamically record code-span ownership during semantic resolution.
The `:active' sentinel limits this side channel to the public resolver call;
direct capture-helper tests do not mutate global state.")

(defconst pi-coding-agent--semantic-link-query
  '(((inline_link) @link)
    ((image) @link)
    ((full_reference_link) @link)
    ((collapsed_reference_link) @link)
    ((shortcut_link) @link)
    ((code_span) @opaque)
    ((html_tag) @opaque)
    ((link_destination) @opaque)
    ((link_title) @opaque))
  "Tree-sitter query for Markdown links relevant to file ownership.")

(defconst pi-coding-agent--max-semantic-link-host-length (* 256 1024)
  "Maximum characters parsed as one semantic Markdown inline host.
Semantic parsing must see a complete canonical `inline' or `pipe_table_cell'
host: parsing a clipped fragment can lose real ownership or invent links inside
an enclosing construct.  A 262,144-character cap keeps press-time native parser
work and recovery scanning explicitly bounded while covering the existing
100,000-character generated-line case and labels well beyond the old 16,388
character plain-text window.  Hosts beyond this cap fail closed and suppress
strict text fallback.")

(defun pi-coding-agent--semantic-link-child (node type)
  "Return NODE's first named child whose tree-sitter type is TYPE."
  (seq-find (lambda (child)
              (string= (treesit-node-type child) type))
            (treesit-node-children node t)))

(defun pi-coding-agent--semantic-link-code-projection (pairs)
  "Normalize code-span PAIRS while retaining one source position per character.
PAIRS are (CHARACTER . BUFFER-POSITION) entries with delimiters removed.
Markdown code spans render line endings as spaces.  When non-space content is
wrapped by a space at both ends, one space is removed from each end."
  (let (normalized)
    (while pairs
      (let* ((pair (pop pairs))
             (character (car pair)))
        (cond
         ((and (eq character ?\r) pairs (eq (caar pairs) ?\n))
          (push (cons ?\s (cdr pair)) normalized)
          (pop pairs))
         ((memq character '(?\r ?\n))
          (push (cons ?\s (cdr pair)) normalized))
         (t (push pair normalized)))))
    (setq normalized (nreverse normalized))
    (if (and (> (length normalized) 2)
             (eq (caar normalized) ?\s)
             (eq (car (car (last normalized))) ?\s)
             (seq-some (lambda (pair) (not (eq (car pair) ?\s))) normalized))
        (butlast (cdr normalized))
      normalized)))

(defun pi-coding-agent--semantic-link-label-projection (label)
  "Return rendered source projection for tree-sitter LABEL.
The returned plist has rendered `:raw-text', control-safe `:text', and a
`:positions' vector parallel to `:raw-text'.  Its `:bounds' is the source
envelope from the
first through last emitted label character.  Emphasis, strong, and code
delimiters are omitted; punctuation escapes emit only their escaped character;
and nested links/images emit only their recursively rendered label text.  Every
emitted character keeps its exact source position, so internal hidden markup
remains inside the envelope but never becomes actionable.

Traversal uses an explicit work stack, so deeply nested labels remain bounded
by the complete host cap rather than Emacs Lisp recursion depth.  Projection
derives solely from source and tree shape, never from font-lock, invisibility,
faces, display, buttons, or overlays."
  (let ((work (list (list :node label)))
        output)
    (while work
      (let* ((action (pop work))
             (kind (car action)))
        (pcase kind
          (:source
           (let ((start (nth 1 action))
                 (end (nth 2 action)))
             (while (< start end)
               (push (cons (char-after start) start) output)
               (setq start (1+ start)))))
          (:pairs
           (dolist (pair (nth 1 action))
             (push pair output)))
          (:node
           (let* ((node (nth 1 action))
                  (type (treesit-node-type node)))
             (cond
              ((member type '("emphasis_delimiter" "code_span_delimiter"
                              "html_tag")))
              ((string= type "backslash_escape")
               (push (list :source
                           (min (treesit-node-end node)
                                (1+ (treesit-node-start node)))
                           (treesit-node-end node))
                     work))
              ((and (string= type "image")
                    (or (pi-coding-agent--semantic-link-child
                         node "link_destination")
                        (pi-coding-agent--semantic-link-child
                         node "link_label")))
               (when-let* ((description
                            (pi-coding-agent--semantic-link-child
                             node "image_description")))
                 (push (list :node description) work)))
              ((and (member type '("inline_link" "full_reference_link"
                                   "collapsed_reference_link"))
                    (or (not (string= type "inline_link"))
                        (pi-coding-agent--semantic-link-child
                         node "link_destination")))
               (when-let* ((text (pi-coding-agent--semantic-link-child
                                  node "link_text")))
                 (push (list :node text) work)))
              ((string= type "code_span")
               (let* ((delimiters
                       (seq-filter
                        (lambda (child)
                          (string= (treesit-node-type child)
                                   "code_span_delimiter"))
                        (treesit-node-children node t)))
                      (start (and delimiters
                                  (treesit-node-end (car delimiters))))
                      (end (and delimiters
                                (treesit-node-start (car (last delimiters))))))
                 (when (and start end (<= start end))
                   (let (pairs)
                     (while (< start end)
                       (push (cons (char-after start) start) pairs)
                       (setq start (1+ start)))
                     (push (list :pairs
                                 (pi-coding-agent--semantic-link-code-projection
                                  (nreverse pairs)))
                           work)))))
              (t
               (let ((cursor (treesit-node-start node))
                     actions)
                 (dolist (child (treesit-node-children node t))
                   (when (< cursor (treesit-node-start child))
                     (push (list :source cursor (treesit-node-start child))
                           actions))
                   (push (list :node child) actions)
                   (setq cursor (treesit-node-end child)))
                 (when (< cursor (treesit-node-end node))
                   (push (list :source cursor (treesit-node-end node)) actions))
                 (setq work (nconc (nreverse actions) work))))))))))
    (let ((pairs (nreverse output)))
      (when pairs
        (let* ((raw-text (apply #'string (mapcar #'car pairs)))
               (positions (vconcat (mapcar #'cdr pairs))))
          (list :raw-text raw-text
                :text (pi-coding-agent--escape-control-chars-for-display
                       raw-text)
                :positions positions
                :bounds (cons (aref positions 0)
                              (1+ (aref positions
                                        (1- (length positions)))))))))))

(defun pi-coding-agent--semantic-link-parent-owner (node)
  "Return a semantic label owner containing nested NODE, or nil.
Inline and reference hyperlinks own nested image alt text.  A standalone image
likewise owns any nested link or image source in its visible description.  The
ancestor must physically contain NODE in its `link_text' or
`image_description', so destination ancestry can never establish ownership."
  (let ((ancestor (treesit-node-parent node))
        owner)
    (while (and ancestor (not owner))
      (let* ((type (treesit-node-type ancestor))
             (label-type (if (string= type "image")
                             "image_description" "link_text")))
        (when (member type '("inline_link" "image" "full_reference_link"
                             "collapsed_reference_link" "shortcut_link"))
          (when-let* ((label (pi-coding-agent--semantic-link-child
                              ancestor label-type))
                      ((<= (treesit-node-start label)
                           (treesit-node-start node)
                           (treesit-node-end node)
                           (treesit-node-end label))))
            (setq owner ancestor))))
      (setq ancestor (treesit-node-parent ancestor)))
    owner))

(defun pi-coding-agent--semantic-link-fragment-index (destination)
  "Return the first unescaped fragment marker index in DESTINATION.
Backslash-escaped punctuation follows Markdown destination source semantics."
  (let ((index 0)
        (limit (length destination))
        found)
    (while (and (< index limit) (not found))
      (cond
       ((and (eq (aref destination index) ?\\)
             (< (1+ index) limit)
             (string-match-p "[[:punct:]]"
                             (char-to-string
                              (aref destination (1+ index)))))
        (setq index (+ index 2)))
       ((eq (aref destination index) ?#)
        (setq found index))
       (t (setq index (1+ index)))))
    found))

(defun pi-coding-agent--semantic-link-unescape (destination)
  "Decode basic Markdown punctuation escapes in local DESTINATION.
Other backslashes remain literal and are subsequently rejected by the strict
file-path grammar rather than being assigned broader path semantics."
  (let ((index 0)
        (limit (length destination))
        pieces)
    (while (< index limit)
      (if (and (eq (aref destination index) ?\\)
               (< (1+ index) limit)
               (string-match-p "[[:punct:]]"
                               (char-to-string
                                (aref destination (1+ index)))))
          (progn
            (push (char-to-string (aref destination (1+ index))) pieces)
            (setq index (+ index 2)))
        (push (char-to-string (aref destination index)) pieces)
        (setq index (1+ index))))
    (apply #'concat (nreverse pieces))))

(defun pi-coding-agent--semantic-link-malformed-end (start limit)
  "Return malformed inline-link ownership end after shortcut ending at START.
A shortcut immediately followed by `(' is the installed grammar's recovery
shape for an incomplete or malformed inline link.  Scan no farther than LIMIT,
which is the end of a complete capped host.  Backslash escapes skip the next
character; bare destinations balance nested parentheses; an angle destination
is recognized only at destination start and ignores parentheses through its
unescaped `>'; and title quotes/parentheses are recognized only immediately
after destination whitespace.  Return the position after the real outer close,
or LIMIT for an incomplete streamed tail."
  (when (and (< start limit) (eq (char-after start) ?\())
    (let ((cursor (1+ start))
          (depth 1)
          (phase :destination)
          (destination-start t)
          angle quote done)
      (while (and (< cursor limit) (not done))
        (let ((character (char-after cursor)))
          (cond
           (quote
            (cond
             ((eq character ?\\)
              (setq cursor (min limit (+ cursor 2))))
             ((eq character quote)
              (setq quote nil
                    phase :after-title
                    cursor (1+ cursor)))
             (t (setq cursor (1+ cursor)))))
           (angle
            ;; CommonMark angle destinations cannot contain line endings, even
            ;; after a backslash.  Leave invalid angle state at that boundary
            ;; so the next outer close terminates malformed ownership.
            (cond
             ((memq character '(?\n ?\r))
              (setq angle nil
                    phase :trailing
                    cursor (1+ cursor)))
             ((and (eq character ?\\) (< (1+ cursor) limit))
              (if (memq (char-after (1+ cursor)) '(?\n ?\r))
                  (setq angle nil
                        phase :trailing)
                (setq destination-start nil))
              (setq cursor (min limit (+ cursor 2))))
             ((eq character ?>)
              (setq angle nil
                    phase :destination-ended
                    cursor (1+ cursor)))
             (t (setq cursor (1+ cursor)))))
           ;; Escape parity follows naturally: skipping a pair leaves the next
           ;; backslash or close to be interpreted on the following iteration.
           ((eq character ?\\)
            (cond
             ((eq phase :destination) (setq destination-start nil))
             ((memq phase '(:destination-ended :after-destination
                             :after-title))
              (setq phase :trailing)))
            (setq cursor (min limit (+ cursor 2))))
           ((and (eq phase :destination) destination-start
                 (eq character ?<))
            (setq angle t
                  destination-start nil
                  cursor (1+ cursor)))
           ((and (eq phase :destination) (= depth 1)
                 (memq character '(?\s ?\t ?\n ?\r)))
            (setq phase :after-destination
                  cursor (1+ cursor)))
           ((and (eq phase :destination-ended)
                 (memq character '(?\s ?\t ?\n ?\r)))
            (setq phase :after-destination
                  cursor (1+ cursor)))
           ((and (memq phase '(:after-destination :after-title))
                 (memq character '(?\s ?\t ?\n ?\r)))
            (setq cursor (1+ cursor)))
           ((and (eq phase :after-destination)
                 (memq character '(?\" ?')))
            (setq quote character
                  cursor (1+ cursor)))
           ((and (eq phase :after-destination) (eq character ?\())
            (setq phase :parenthesized-title
                  depth (1+ depth)
                  cursor (1+ cursor)))
           ((and (eq phase :parenthesized-title) (eq character ?\())
            (setq depth (1+ depth)
                  cursor (1+ cursor)))
           ((and (eq phase :destination) (eq character ?\())
            (setq destination-start nil
                  depth (1+ depth)
                  cursor (1+ cursor)))
           ((eq character ?\))
            (setq depth (1- depth)
                  cursor (1+ cursor))
            (cond
             ((= depth 0) (setq done t))
             ((and (= depth 1) (eq phase :parenthesized-title))
              (setq phase :after-title))))
           ((memq phase '(:after-destination :after-title))
            (setq phase :trailing
                  cursor (1+ cursor)))
           (t
            (cond
             ((eq phase :destination) (setq destination-start nil))
             ((eq phase :destination-ended) (setq phase :trailing)))
            (setq cursor (1+ cursor))))))
      (if done cursor limit))))

(defun pi-coding-agent--semantic-link-markdown-host-parser ()
  "Return md-ts-mode's trustworthy canonical Markdown host parser.
The canonical host parser is the sole unrestricted Markdown parser whose
actual root covers the accessible buffer and lookup position.  md-ts-mode uses
that shape for its document parser and restricted, no-reuse parsers for local
work.  Requiring this shape avoids parser-list ordering and refuses ambiguous
or partial host state rather than querying the wrong Markdown document."
  (let ((positions (delete-dups
                    (list (point)
                          (max (point-min) (1- (point))))))
        candidates)
    (dolist (parser (treesit-parser-list))
      ;; Test included ranges before asking for a root: arbitrary restricted
      ;; parsers are not trusted and cannot break canonical selection.
      (when (and (eq (treesit-parser-language parser) 'markdown)
                 (null (treesit-parser-included-ranges parser)))
        (let ((root (treesit-parser-root-node parser)))
          (when (and (eq (treesit-node-language root) 'markdown)
                     (<= (treesit-node-start root) (point-min))
                     (>= (treesit-node-end root) (point-max))
                     (seq-every-p
                      (lambda (position)
                        (<= (treesit-node-start root) position
                            (treesit-node-end root)))
                      positions))
            (push parser candidates)))))
    (unless (= (length candidates) 1)
      (signal 'pi-coding-agent-semantic-link-parser-error
              '("No unique canonical Markdown host parser")))
    (car candidates)))

(defun pi-coding-agent--semantic-link-inline-host-node-at-point ()
  "Return the Markdown host node whose inline grammar owns point.
Installed md-ts-mode injects `markdown-inline' only into Markdown `inline' and
`pipe_table_cell' nodes.  Consult its canonical unrestricted host tree so
fenced/indented code, reference definitions, restricted competing parsers, and
other block source cannot be reinterpreted merely because it resembles inline
syntax."
  (let* ((parser (pi-coding-agent--semantic-link-markdown-host-parser))
         (root (treesit-parser-root-node parser)))
    (catch 'host
      (dolist (position (delete-dups
                         (list (point)
                               (max (point-min) (1- (point))))))
        (let ((node (treesit-node-descendant-for-range
                     root position position)))
          (while node
            (when (member (treesit-node-type node)
                          '("inline" "pipe_table_cell"))
              (throw 'host node))
            (setq node (treesit-node-parent node))))))))

(defun pi-coding-agent--semantic-link-host-at-point ()
  "Return complete canonical inline-host metadata at point, or nil.
Only the host types used by md-ts-mode's established local inline range rules,
`inline' and `pipe_table_cell', are accepted.  The returned plist contains the
complete host bounds and `:over-cap' when safely parsing that host would exceed
`pi-coding-agent--max-semantic-link-host-length'.  No clipped source fragment is
ever presented to the inline grammar."
  (when-let* ((host (pi-coding-agent--semantic-link-inline-host-node-at-point)))
    (let ((start (treesit-node-start host))
          (end (treesit-node-end host)))
      (when (<= start (point) end)
        (list :start start :end end
              :over-cap
              (> (- end start)
                 pi-coding-agent--max-semantic-link-host-length))))))

(defun pi-coding-agent--semantic-link-range-projection (start end)
  "Project rendered inline source from START through END in the current buffer.
This is used only for a grammar recovery label whose outer link node was lost
because the inline grammar cannot resolve an inner shortcut reference without
document-wide definitions."
  (let ((parser (treesit-parser-create 'markdown-inline nil t)))
    (when pi-coding-agent--semantic-link-resolver-parsers
      (push parser pi-coding-agent--semantic-link-resolver-parsers))
    (unwind-protect
        (progn
          (treesit-parser-set-included-ranges parser (list (cons start end)))
          (pi-coding-agent--semantic-link-label-projection
           (treesit-parser-root-node parser)))
      (treesit-parser-delete parser)
      (setq pi-coding-agent--semantic-link-resolver-parsers
            (delq parser pi-coding-agent--semantic-link-resolver-parsers)))))

(defun pi-coding-agent--semantic-link-reparse-shortcut-outer (candidate)
  "Return detached outer owner recovered from shortcut CANDIDATE.
CANDIDATE records source `:start', `:open', `:label-end', and `:end'.
Temporarily copy only that bounded source and replace nested shortcut brackets
with equal-width braces.  This models this phase's explicit unresolved-shortcut
deferral without changing the chat buffer or shifting source offsets."
  (let* ((source-start (plist-get candidate :start))
         (open (plist-get candidate :open))
         (label-end (plist-get candidate :label-end))
         (source-end (plist-get candidate :end))
         (source (buffer-substring-no-properties source-start source-end))
         metadata)
    ;; The temporary parse establishes only the recovered outer destination.
    ;; Neutralize every nested square delimiter in its label at equal width;
    ;; the original source is projected independently below, preserving valid
    ;; nested image rendering and literal malformed/shortcut text exactly.
    (let ((cursor (- (1+ open) source-start))
          (limit (- label-end source-start)))
      (while (< cursor limit)
        (pcase (aref source cursor)
          (?\[ (aset source cursor ?{))
          (?\] (aset source cursor ?})))
        (setq cursor (1+ cursor))))
    (with-temp-buffer
      (insert source)
      (let ((parser (treesit-parser-create 'markdown-inline nil t)))
        (when pi-coding-agent--semantic-link-resolver-parsers
          (push parser pi-coding-agent--semantic-link-resolver-parsers))
        (unwind-protect
            (let* ((root (treesit-parser-root-node parser))
                   (outer
                    (seq-find
                     (lambda (capture)
                       (let ((node (cdr capture)))
                         (and (= (treesit-node-start node) (point-min))
                              (= (treesit-node-end node) (point-max))
                              (member (treesit-node-type node)
                                      '("inline_link" "image")))))
                     (treesit-query-capture
                      root pi-coding-agent--semantic-link-query
                      (point-min) (point-max)))))
              (when outer
                (let* ((node (cdr outer))
                       (type (treesit-node-type node))
                       (destination
                        (pi-coding-agent--semantic-link-child
                         node "link_destination")))
                  (when destination
                    (setq metadata
                          (list
                           :type type
                           :destination-start
                           (+ source-start
                              (- (treesit-node-start destination)
                                 (point-min)))
                           :destination-end
                           (+ source-start
                              (- (treesit-node-end destination)
                                 (point-min)))))))))
          (treesit-parser-delete parser)
          (setq pi-coding-agent--semantic-link-resolver-parsers
                (delq parser
                      pi-coding-agent--semantic-link-resolver-parsers)))))
    (if metadata
        (append
         (list :start source-start
               :end source-end
               :label-start (1+ open)
               :label-end label-end
               :label-projection
               (pi-coding-agent--semantic-link-range-projection
                (1+ open) label-end)
               :parent-owner-start nil
               :reference-image nil
               :malformed nil)
         metadata)
      (list :type "shortcut_link" :start source-start :end source-end
            :malformed source-end))))

(defun pi-coding-agent--semantic-link-unescaped-bang-before-p (position start)
  "Return non-nil when POSITION follows an unescaped `!' after START."
  (when (and (> position start) (eq (char-before position) ?!))
    (let ((cursor (- position 2))
          (backslashes 0))
      (while (and (>= cursor start) (eq (char-after cursor) ?\\))
        (setq backslashes (1+ backslashes)
              cursor (1- cursor)))
      (zerop (% backslashes 2)))))

(defun pi-coding-agent--semantic-link-recover-shortcut-outer
    (captures start end position)
  "Recover an outer construct from CAPTURES in START..END at POSITION.
The installed inline grammar treats every shortcut as a link before definition
lookup and therefore cannot emit a containing hyperlink.  This phase explicitly
defers shortcut definitions, so balance source brackets once, find an enclosing
outer label followed by a parenthesized tail, and reparse only that complete
bounded construct with nested shortcuts neutralized."
  (let ((shortcut-starts (make-hash-table :test #'eql))
        (open-for-shortcut (make-hash-table :test #'eql))
        (close-for-open (make-hash-table :test #'eql))
        (opaque-ends (make-hash-table :test #'eql))
        (seen-opens (make-hash-table :test #'eql))
        stack outer-image best)
    (dolist (capture captures)
      (cond
       ((string= (plist-get capture :type) "shortcut_link")
        (puthash (plist-get capture :start) t shortcut-starts))
       ((member (plist-get capture :type)
                '("code_span" "html_tag" "link_destination" "link_title"))
        (puthash (plist-get capture :start)
                 (plist-get capture :end) opaque-ends))))
    (let ((cursor start))
      (while (< cursor end)
        (let ((character (char-after cursor)))
          (cond
           ((gethash cursor opaque-ends)
            (setq cursor (gethash cursor opaque-ends)))
           ((eq character ?\\)
            (setq cursor (min end (+ cursor 2))))
           ((eq character ?\[)
            (when (gethash cursor shortcut-starts)
              ;; Only the nearest lexical opener and outermost image opener
              ;; can establish additional ownership.  Persisting/traversing
              ;; the full stack for every shortcut would be quadratic.
              (puthash cursor
                       (delete-dups
                        (delq nil (list (caar stack) outer-image)))
                       open-for-shortcut))
            (push (cons cursor outer-image) stack)
            (when (and (not outer-image)
                       (pi-coding-agent--semantic-link-unescaped-bang-before-p
                        cursor start))
              (setq outer-image cursor))
            (setq cursor (1+ cursor)))
           ((eq character ?\])
            (when stack
              (let ((entry (pop stack)))
                (puthash (car entry) cursor close-for-open)
                (when (eq (car entry) outer-image)
                  (setq outer-image (cdr entry)))))
            (setq cursor (1+ cursor)))
           (t (setq cursor (1+ cursor)))))))
    (catch 'recovered
      (dolist (capture captures)
        (dolist (open (gethash (plist-get capture :start)
                               open-for-shortcut))
          (when-let* ((label-end (gethash open close-for-open))
                      ((< label-end end))
                      ((eq (char-after (1+ label-end)) ?\())
                      ((not (gethash open seen-opens)))
                      (seen (puthash open t seen-opens))
                      ((<= open position))
                      (source-end
                       (pi-coding-agent--semantic-link-malformed-end
                        (1+ label-end) end))
                      ((< position source-end)))
            (let* ((imagep
                    (pi-coding-agent--semantic-link-unescaped-bang-before-p
                     open start))
                   (source-start (if imagep (1- open) open))
                   (nested-link
                    (and (not imagep)
                         (seq-some
                          (lambda (inner)
                            (and (member (plist-get inner :type)
                                         '("inline_link"
                                           "full_reference_link"
                                           "collapsed_reference_link"))
                                 (< open (plist-get inner :start))
                                 (<= (plist-get inner :end) label-end)))
                          captures))))
              ;; CommonMark permits links inside image descriptions but never
              ;; links inside links.  Do not fabricate an apparent recovered
              ;; hyperlink by neutralizing a completed nested hyperlink.
              (unless nested-link
                (let ((owner
                       (pi-coding-agent--semantic-link-reparse-shortcut-outer
                        (list :start source-start :open open
                              :label-end label-end :end source-end))))
                  (cond
                   ((not (plist-get owner :malformed))
                    (when (or (not best)
                              (and (string= (plist-get owner :type) "image")
                                   (not (string= (plist-get best :type)
                                                 "image")))
                              (< (plist-get owner :start)
                                 (plist-get best :start)))
                      (setq best owner)))
                   ((not best) (setq best owner)))
                  ;; An incomplete malformed tail consumes the host remainder;
                  ;; no later candidate can supply a containing outer close.
                  (when (and (plist-get owner :malformed)
                             (= source-end end))
                    (throw 'recovered best)))))))))
    best))

(defun pi-coding-agent--semantic-link-select-owner (captures start end position)
  "Select one semantic owner from CAPTURES at POSITION in START..END.
Malformed recovery has source-order priority.  Completed recovery extents are
skipped before scanning later captures, so total malformed scanning is linear
in the complete capped host.  Otherwise label ancestry removes nested activation
captures, and explicit grammar type order selects the owner.  Ambiguous owners
of one semantic type fail closed before label projection."
  (let* ((ordered
          (sort (copy-sequence captures)
                (lambda (left right)
                  (< (plist-get left :start) (plist-get right :start)))))
         (parent-owner-starts (make-hash-table :test #'eql))
         (scanned-through (point-min))
         malformed-owner owners)
    (dolist (capture captures)
      (when-let* ((parent-start
                   (plist-get capture :parent-owner-start)))
        (puthash parent-start t parent-owner-starts)))
    ;; Find the earliest malformed extent that reaches point.  Once an extent
    ;; closes before point, captures nested inside it cannot own point and are
    ;; skipped.  This avoids rescanning the same recovery tail for every nested
    ;; shortcut capture.
    (catch 'owned-malformed
      (dolist (capture ordered)
        (let ((type (plist-get capture :type))
              (node-start (plist-get capture :start))
              (node-end (plist-get capture :end)))
          (when (and (not (plist-get capture :parent-owner-start))
                     (>= node-start scanned-through)
                     (<= node-start position)
                     (or (string= type "shortcut_link")
                         (and (string= type "image")
                              (null (plist-get capture :destination-start))
                              (not (plist-get capture :reference-image)))))
            (when-let* ((malformed-end
                         (pi-coding-agent--semantic-link-malformed-end
                          node-end end)))
              (if (< position malformed-end)
                  (progn
                    (setq malformed-owner
                          (append (list :end malformed-end
                                        :malformed malformed-end)
                                  capture))
                    (throw 'owned-malformed malformed-owner))
                (setq scanned-through (max scanned-through malformed-end))))))))
    (or (pi-coding-agent--semantic-link-recover-shortcut-outer
         ordered start end position)
        malformed-owner
        (progn
          ;; Markdown label ancestry is activation ancestry.  Hyperlinks
          ;; (including unsupported shortcut/reference forms) own nested image
          ;; alt text; standalone images own nested link/image descriptions.
          (dolist (capture captures)
            (let ((type (plist-get capture :type))
                  (node-start (plist-get capture :start))
                  (node-end (plist-get capture :end)))
              (when (and (or (not (string= type "shortcut_link"))
                             (gethash node-start parent-owner-starts))
                         (<= node-start position)
                         (< position node-end))
                (push (append (list :end node-end :malformed nil) capture)
                      owners))))
          (setq owners
                (seq-remove
                 (lambda (owner) (plist-get owner :parent-owner-start))
                 owners))
          (catch 'owner
            (dolist (type '("inline_link" "full_reference_link"
                            "collapsed_reference_link" "shortcut_link"
                            "image"))
              (let ((matches
                     (seq-filter
                      (lambda (owner)
                        (string= (plist-get owner :type) type))
                      owners)))
                (when (> (length matches) 1)
                  (signal 'pi-coding-agent-semantic-link-parser-error
                          (list (format "Ambiguous semantic %s owners" type))))
                (when matches (throw 'owner (car matches))))))))))

(defun pi-coding-agent--semantic-link-captures (start end)
  "Return detached installed-grammar owner metadata in complete START..END.
Use a short-lived independent `markdown-inline' parser so raw, fontified, and
streaming buffers have identical semantics.  Query captures are reduced to the
single semantic owner at point before projecting only that owner's label.  This
keeps deeply nested/recovery trees linear and fails ambiguity closed before
expensive projection.  All node types, bounds, labels, and destinations are
copied to a plist before deleting the parser; no caller observes a tree node
after its parser lifetime.  Installed md-ts-mode 0.3 creates its own local
inline parsers lazily during fontification and exposes no public link resolver.
This parser never changes text, overlays, font-lock properties, visibility, or
the mode's parser set."
  (let ((parser (treesit-parser-create 'markdown-inline nil t)))
    (when pi-coding-agent--semantic-link-resolver-parsers
      (push parser pi-coding-agent--semantic-link-resolver-parsers))
    (unwind-protect
        (progn
          (treesit-parser-set-included-ranges parser (list (cons start end)))
          (let* ((captures
                  (mapcar
                   (lambda (capture)
                     (let* ((node (cdr capture))
                            (type (treesit-node-type node))
                            (label-type (if (string= type "image")
                                            "image_description" "link_text"))
                            (label (pi-coding-agent--semantic-link-child
                                    node label-type))
                            (destination
                             (pi-coding-agent--semantic-link-child
                              node "link_destination"))
                            (parent-owner
                             (pi-coding-agent--semantic-link-parent-owner node)))
                       (list :type type
                             :start (treesit-node-start node)
                             :end (treesit-node-end node)
                             :label-start
                             (and label (treesit-node-start label))
                             :label-end (and label (treesit-node-end label))
                             :label-node label
                             :parent-owner-start
                             (and parent-owner
                                  (treesit-node-start parent-owner))
                             :reference-image
                             (and (string= type "image") label
                                  (null destination)
                                  (> (treesit-node-end node)
                                     (1+ (treesit-node-end label))))
                             :destination-start
                             (and destination (treesit-node-start destination))
                             :destination-end
                             (and destination (treesit-node-end destination)))))
                   (treesit-query-capture
                    (treesit-parser-root-node parser)
                    pi-coding-agent--semantic-link-query start end)))
                 (_code-span
                  (when (eq pi-coding-agent--semantic-code-span-at-point
                            :active)
                    (setq pi-coding-agent--semantic-code-span-at-point
                          (and
                           (seq-some
                            (lambda (capture)
                              (and
                               (string= (plist-get capture :type) "code_span")
                               (seq-some
                                (lambda (position)
                                  (<= (plist-get capture :start) position
                                      (1- (plist-get capture :end))))
                                (delete-dups
                                 (list (point)
                                       (max (point-min) (1- (point))))))))
                            captures)
                           t))))
                 (owner (pi-coding-agent--semantic-link-select-owner
                         captures start end (point))))
            (when owner
              (when (and (not (plist-get owner :malformed))
                         (member (plist-get owner :type)
                                 '("inline_link" "image"))
                         (plist-get owner :destination-start)
                         (plist-get owner :label-node)
                         (not (plist-get owner :label-projection)))
                (plist-put
                 owner :label-projection
                 (pi-coding-agent--semantic-link-label-projection
                  (plist-get owner :label-node))))
              ;; Tree nodes must not escape the short-lived parser.
              (plist-put owner :label-node nil)
              (list owner))))
      (treesit-parser-delete parser)
      (setq pi-coding-agent--semantic-link-resolver-parsers
            (delq parser pi-coding-agent--semantic-link-resolver-parsers)))))

(defun pi-coding-agent--semantic-link-owner-at-point (host)
  "Return the semantic activation owner at point inside complete HOST.
The result is detached metadata containing physical, projected-label, and
destination extents.  Label ancestry decides nested ownership explicitly:
hyperlinks own nested image alt text, while standalone images own nested label
constructs.  Unsupported shortcut references do not own ordinary bracketed
text, preserving Phase 1's strict wrapper behavior.  However, a shortcut link
or non-reference shortcut image immediately followed by an opening parenthesis
is malformed inline recovery and owns its balanced, escape-aware tail.  Full
and collapsed references always own and suppress fallback."
  (car (pi-coding-agent--semantic-link-captures
        (plist-get host :start) (plist-get host :end))))

(defun pi-coding-agent--semantic-link-target (owner)
  "Return the valid local file target for semantic link OWNER, or nil.
Only an inline link or inline image with a strict local destination qualifies.
URL schemes, mailto links, protocol-relative links, fragment-only links, empty
or malformed destinations, bare filenames, and reference forms are owned but
invalid.  A local fragment is returned separately and is never interpreted as
line metadata."
  (let* ((type (plist-get owner :type))
         (label-projection (plist-get owner :label-projection))
         (label-positions (plist-get label-projection :positions))
         (destination-start (plist-get owner :destination-start))
         (destination-end (plist-get owner :destination-end))
         (position (point)))
    (when (and (not (plist-get owner :malformed))
               (member type '("inline_link" "image"))
               label-positions destination-start destination-end
               ;; A point activates only at the leading source boundary of an
               ;; emitted label character.  No trailing boundary is accepted
               ;; when it is physically a hidden Markdown delimiter.
               (seq-contains-p label-positions position #'=))
      (let* ((raw (buffer-substring-no-properties
                   destination-start destination-end))
             (angle (and (> (length raw) 1)
                         (string-prefix-p "<" raw)
                         (string-suffix-p ">" raw)))
             (source (if angle (substring raw 1 -1) raw))
             (fragment-index
              (pi-coding-agent--semantic-link-fragment-index source))
             (path-source (if fragment-index
                              (substring source 0 fragment-index)
                            source))
             (fragment (and fragment-index
                            (substring source (1+ fragment-index))))
             (path (pi-coding-agent--semantic-link-unescape path-source))
             (case-fold-search t))
        (when (and (not (string-empty-p path))
                   (not (string-prefix-p "#" source))
                   (not (string-prefix-p "//" source))
                   (not (string-match-p
                         "\\`[[:alpha:]][[:alnum:]+.-]*:" source))
                   (pi-coding-agent--strict-text-file-path-p path angle))
          (let* ((anchor (pi-coding-agent--chat-session-directory))
                 (emacs-path (pi-coding-agent--emacs-path path anchor))
                 (label (plist-get label-projection :text)))
            (pi-coding-agent--make-file-target
             :link raw emacs-path
             :bounds (plist-get label-projection :bounds)
             :fragment fragment
             :label label)))))))

(defun pi-coding-agent--trim-url-candidate (url)
  "Return URL without common trailing prose punctuation."
  (when (stringp url)
    (while (string-match-p "[]),.;:!?，。；：！？）】]+\\'" url)
      (setq url (substring url 0 -1)))
    url))

(defun pi-coding-agent--normalize-web-url (url)
  "Return a browser URL for URL-like text, or nil."
  (when-let* ((url)
              (candidate (pi-coding-agent--trim-url-candidate
                          (substring-no-properties url))))
    (cond
     ((string-match-p "\\`[[:alpha:]][[:alnum:]+.-]*:" candidate)
      candidate)
     ((string-prefix-p "//" candidate)
      (concat "https:" candidate))
     ((string-match-p
       "\\`[[:alnum:]][[:alnum:]-]*\\(?:\\.[[:alnum:]][[:alnum:]-]*\\)+\\(?::[0-9]+\\)?/"
       candidate)
      (concat "https://" candidate)))))

(defun pi-coding-agent--visible-url-at-point ()
  "Return a visible URL or bare domain path at point, or nil."
  (or (pi-coding-agent--normalize-web-url (thing-at-point 'url t))
      (save-excursion
        (let ((line-start (line-beginning-position))
              (line-end (line-end-position))
              (position (point))
              found)
          (goto-char line-start)
          (while (and (not found)
                      (re-search-forward
                       "\\(?:https?://\\|[[:alnum:]][[:alnum:]-]*\\(?:\\.[[:alnum:]][[:alnum:]-]*\\)+\\(?::[0-9]+\\)?/\\)[^][<>()\"'`[:space:]]+"
                       line-end t))
            (when (<= (match-beginning 0) position (match-end 0))
              (setq found
                    (pi-coding-agent--normalize-web-url
                     (match-string-no-properties 0)))))
          found))))

(defun pi-coding-agent--semantic-link-url-from-owner (owner)
  "Return browser URL destination for semantic link OWNER, or nil."
  (let* ((type (plist-get owner :type))
         (label-projection (plist-get owner :label-projection))
         (label-positions (plist-get label-projection :positions))
         (destination-start (plist-get owner :destination-start))
         (destination-end (plist-get owner :destination-end))
         (position (point)))
    (when (and (not (plist-get owner :malformed))
               (member type '("inline_link" "image"))
               label-positions destination-start destination-end
               (seq-contains-p label-positions position #'=))
      (let* ((raw (buffer-substring-no-properties
                   destination-start destination-end))
             (angle (and (> (length raw) 1)
                         (string-prefix-p "<" raw)
                         (string-suffix-p ">" raw)))
             (source (if angle (substring raw 1 -1) raw)))
        (pi-coding-agent--normalize-web-url source)))))

(defun pi-coding-agent--semantic-link-url-at-point ()
  "Return browser URL from a Markdown link label at point, or nil."
  (or (get-text-property (point) 'pi-coding-agent-table-url)
      (condition-case nil
      (save-restriction
        (widen)
        (let ((pi-coding-agent--semantic-link-resolver-parsers (list :active))
              (pi-coding-agent--semantic-code-span-at-point :active)
              state owner url)
          (setq state (pi-coding-agent--semantic-link-parser-state))
          (unwind-protect
              (progn
                (pi-coding-agent--semantic-link-isolate-parser-state state)
                (let ((treesit-range-settings nil))
                  (when-let* ((host
                               (pi-coding-agent--semantic-link-host-at-point)))
                    (unless (plist-get host :over-cap)
                      (setq owner
                            (pi-coding-agent--semantic-link-owner-at-point
                             host)))))
                (when owner
                  (setq url
                        (pi-coding-agent--semantic-link-url-from-owner
                         owner))))
            (pi-coding-agent--semantic-link-cleanup-parser-state state))
          url))
    (pi-coding-agent-semantic-link-parser-error nil)
    (error nil))))

(defun pi-coding-agent--semantic-link-parser-overlays ()
  "Return every inline-parser overlay md-ts could adopt in this buffer.
Use `overlay-lists' rather than positional overlay APIs: local ranges are
half-open, so `overlays-at' misses a host whose exclusive end is point.  md-ts
adopts any overlapping overlay carrying a matching parser even when host and
timestamp metadata are incomplete, so all such preexisting identities must be
isolated and restored."
  (seq-filter
   (lambda (overlay)
     (when-let* ((parser (overlay-get overlay 'treesit-parser)))
       (eq (treesit-parser-language parser) 'markdown-inline)))
   (append (car (overlay-lists)) (cdr (overlay-lists)))))

(defun pi-coding-agent--semantic-link-parser-state ()
  "Snapshot parser identities/ranges and complete local-overlay state."
  (list
   :parsers
   (mapcar (lambda (parser)
             (cons parser (treesit-parser-included-ranges parser)))
           (treesit-parser-list))
   :overlays
   (mapcar
    (lambda (overlay)
      (let ((parser (overlay-get overlay 'treesit-parser)))
        (list overlay (overlay-start overlay) (overlay-end overlay)
              parser (treesit-parser-included-ranges parser)
              (overlay-get overlay 'treesit-parser-ov-timestamp))))
    (pi-coding-agent--semantic-link-parser-overlays))))

(defun pi-coding-agent--semantic-link-isolate-parser-state (state)
  "Hide preexisting local parsers in STATE during resolver-owned parsing.
A stale md-ts local parser would otherwise be replaced as a side effect of
lazy range discovery.  Temporarily hiding both identifying properties makes
md-ts create disposable resolver-owned state instead."
  (dolist (entry (plist-get state :overlays))
    (let ((overlay (car entry)))
      (overlay-put overlay 'treesit-parser nil)
      (overlay-put overlay 'treesit-parser-ov-timestamp nil))))

(defun pi-coding-agent--semantic-link-cleanup-parser-state (state)
  "Restore preexisting parser STATE after isolated semantic lookup.
Local range discovery is dynamically disabled, so lookup cannot create or adopt
parser overlays.  Preexisting identities are still restored defensively with
their ranges, bounds, and timestamps.  Cleanup is best-effort across every
identity before its first error is re-signaled."
  (let* ((old-parser-state (plist-get state :parsers))
         (old-overlay-state (plist-get state :overlays))
         cleanup-error)
    (cl-labels ((remember-error
                 (error-data)
                 (unless cleanup-error
                   (setq cleanup-error error-data))))
      (unwind-protect
          (progn
            ;; Retry only an explicitly registered resolver parser whose direct
            ;; unwind deletion failed.  Identity, not "newness", establishes
            ;; ownership and preserves foreign parsers created during lookup.
            (dolist (parser
                     (delq :active
                           (copy-sequence
                            pi-coding-agent--semantic-link-resolver-parsers)))
              (condition-case error-data
                  (progn
                    (treesit-parser-delete parser)
                    (setq pi-coding-agent--semantic-link-resolver-parsers
                          (delq
                           parser
                           pi-coding-agent--semantic-link-resolver-parsers)))
                (error (remember-error error-data))))
            (let ((current-parsers (treesit-parser-list)))
              (dolist (entry old-parser-state)
                (let ((parser (car entry))
                      (ranges (cdr entry)))
                  (when (memq parser current-parsers)
                    (condition-case error-data
                        (unless (equal
                                 ranges
                                 (treesit-parser-included-ranges parser))
                          (treesit-parser-set-included-ranges parser ranges))
                      (error (remember-error error-data))))))))
        ;; Restore every preexisting overlay even if disposal or another
        ;; restoration fails.  Identity comes first so an error cannot leave an
        ;; overlay hidden from md-ts and later lifecycle cleanup.
        (dolist (entry old-overlay-state)
          (let ((overlay (nth 0 entry))
                (start (nth 1 entry))
                (end (nth 2 entry))
                (parser (nth 3 entry))
                (ranges (nth 4 entry))
                (timestamp (nth 5 entry)))
            (when (overlay-buffer overlay)
              (condition-case error-data
                  (progn
                    (overlay-put overlay 'treesit-parser parser)
                    (overlay-put overlay 'treesit-parser-ov-timestamp timestamp)
                    (move-overlay overlay start end)
                    (unless (equal
                             ranges
                             (treesit-parser-included-ranges parser))
                      (treesit-parser-set-included-ranges parser ranges)))
                (error (remember-error error-data)))))))
      (when cleanup-error
        (signal (car cleanup-error) (cdr cleanup-error))))))

(defun pi-coding-agent--semantic-link-file-target-at-point ()
  "Return explicit tri-state semantic Markdown link resolution at point.
The `:status' value is exactly one of `:not-a-link', `:owned-valid', or
`:owned-invalid'.  Ownership is source/tree based, independent of font-lock,
invisibility, faces, buttons, file existence, and unreleased md-ts-mode APIs.
This distinction prevents an owned non-file or malformed link from falling
through to a path-like visible label.

A missing/ambiguous canonical host or any tree/query/node failure signals
`pi-coding-agent-semantic-link-parser-error'; parser failure is never semantic
absence.  Only a complete canonical inline/table-cell host is parsed, up to
`pi-coding-agent--max-semantic-link-host-length'; an over-cap host returns
owned-invalid and cannot reach text fallback.  Lookup snapshots parser state,
isolates every preexisting inline overlay md-ts could adopt, and dynamically
disables local range discovery.  It therefore creates no md-ts parser overlays,
including at half-open host endpoints.  Lookup temporarily widens so buffer
narrowing cannot clip semantic ownership; the caller's restriction is restored."
  (save-restriction
    (widen)
    (let ((pi-coding-agent--semantic-link-resolver-parsers (list :active))
          (pi-coding-agent--semantic-code-span-at-point :active)
          state parse-result)
    (condition-case error-data
        (setq state (pi-coding-agent--semantic-link-parser-state))
      (error
       (signal 'pi-coding-agent-semantic-link-parser-error
               (list (error-message-string error-data)))))
    (unwind-protect
        (setq parse-result
              (condition-case error-data
                  (progn
                    (pi-coding-agent--semantic-link-isolate-parser-state state)
                    (cl-labels
                        ((resolve
                          ()
                          (let* ((host
                                  (pi-coding-agent--semantic-link-host-at-point))
                                 (owner
                                  (and
                                   host
                                   (not (plist-get host :over-cap))
                                   (pi-coding-agent--semantic-link-owner-at-point
                                    host))))
                            (cond
                             ((and host (plist-get host :over-cap))
                              (list :status :owned-invalid
                                    :reason :host-over-cap))
                             ((not owner)
                              (append
                               (list :status :not-a-link)
                               (and
                                (eq pi-coding-agent--semantic-code-span-at-point
                                    t)
                                (list :markdown-code-span t))))
                             (t (list :status :owner :owner owner))))))
                      ;; The resolver queries only the canonical block tree and
                      ;; its own short-lived inline parser.  Disable md-ts range
                      ;; discovery dynamically so lookup cannot create, adopt,
                      ;; or partially initialize local parser overlays at all.
                      (let ((treesit-range-settings nil))
                        (resolve))))
                (pi-coding-agent-semantic-link-parser-error
                 (signal (car error-data) (cdr error-data)))
                (error
                 (signal 'pi-coding-agent-semantic-link-parser-error
                         (list (error-message-string error-data))))))
      (condition-case error-data
          (pi-coding-agent--semantic-link-cleanup-parser-state state)
        (pi-coding-agent-semantic-link-parser-error
         (signal (car error-data) (cdr error-data)))
        (error
         (signal 'pi-coding-agent-semantic-link-parser-error
                 (list (error-message-string error-data))))))
    ;; Path normalization is outside the parser-failure boundary: controlled
    ;; path `user-error' values retain their established target contract.
    (if (eq (plist-get parse-result :status) :owner)
        (if-let* ((target
                   (pi-coding-agent--semantic-link-target
                    (plist-get parse-result :owner))))
            (list :status :owned-valid :target target)
          (list :status :owned-invalid))
      parse-result))))

(defun pi-coding-agent--text-file-target-at-point (&optional markdown-code-span)
  "Return a strict markup-visible file target on the current line, or nil.
MARKDOWN-CODE-SPAN means semantic parsing already established code-span
ownership at point.  This buffer layer snapshots a fixed-size window around
point.  Supported raw quote wrappers complete within that snapshot remain
authoritative, including invalid quoted prose or commands; semantically owned
or fontified Markdown code remains authoritative when its delimiters lie
outside the snapshot.  Otherwise it first uses an
already-visible raw token, then projects backing buffer text according to
fontified chat markup, maps point into that projection, delegates pure candidate
parsing, and maps candidate bounds back to real buffer positions.  It never
widens, fontifies, or scans the whole current line.  Hidden
link destinations and syntax do not become candidate text.

The projection follows backing-buffer text properties, not synthetic overlay
replacement strings such as wrapped table displays, which lack character-level
source positions."
  (let* ((window (pi-coding-agent--bounded-line-window-at-point))
         (window-start (plist-get window :start))
         (window-end (plist-get window :end))
         (text (buffer-substring-no-properties window-start window-end))
         (index (- (point) window-start))
         (wrapped (or markdown-code-span
                      (pi-coding-agent--inside-text-wrapper-p text index)
                      (pi-coding-agent--markdown-code-span-at-point-p
                       window-start window-end)))
         candidate bounds input-length)
    ;; A failed wrapper parse owns the result: never expose an inner path from
    ;; fontified `cat src/foo.el' or single-quoted prose.  Without a wrapper, a
    ;; normal visible token takes the cheap path before projection is allocated.
    (unless (pi-coding-agent--position-inside-omitted-text-p
             (point) window-start window-end)
      (let* ((raw-candidate
              (if wrapped
                  (pi-coding-agent--quoted-text-file-candidate-at-index
                   text index)
                (pi-coding-agent--text-file-candidate-at-index text index)))
             (raw-text-visible
              (and raw-candidate
                   (pi-coding-agent--raw-text-file-candidate-visible-p
                    raw-candidate window-start)))
             (raw-context-visible
              (and raw-candidate
                   (pi-coding-agent--raw-diagnostic-context-visible-p
                    raw-candidate window-start)))
             (raw-visible (and raw-text-visible raw-context-visible))
             ;; An otherwise visible diagnostic candidate with hidden separator
             ;; context is authoritative-invalid.  If instead target markup is
             ;; hidden, normal visible projection remains authoritative.
             (hidden-diagnostic-context
              (and raw-candidate raw-text-visible
                   (plist-get raw-candidate :diagnostic-separator)
                   (not raw-context-visible))))
        (when raw-visible
          (let ((raw-bounds (plist-get raw-candidate :bounds)))
            (setq candidate raw-candidate
                  bounds (cons (+ window-start (car raw-bounds))
                               (+ window-start (cdr raw-bounds)))
                  input-length (length text))))
        (when (and (not candidate) (not wrapped)
                   (not hidden-diagnostic-context))
          (let* ((visible-input
                  (pi-coding-agent--visible-text-with-position-map
                   window-start window-end (point)))
                 (visible-text (plist-get visible-input :text))
                 (visible-candidate
                  (pi-coding-agent--text-file-candidate-at-index
                   visible-text (plist-get visible-input :index))))
            (when (and visible-candidate
                       (pi-coding-agent--visible-diagnostic-context-source-p
                        visible-candidate visible-input))
              (setq candidate visible-candidate
                    bounds
                    (pi-coding-agent--visible-file-candidate-buffer-bounds
                     visible-candidate visible-input)
                    input-length (length visible-text))))))
      (when-let* ((candidate candidate)
                  ;; Lexical extent includes wrappers and punctuation trimmed
                  ;; from returned bounds, so clipped windows cannot fabricate
                  ;; an apparently complete candidate.
                  (extent (or (plist-get candidate :extent)
                              (plist-get candidate :bounds)))
                  (complete-start
                   (or (> (car extent) 0)
                       (plist-get window :start-complete)))
                  (complete-end
                   (or (< (cdr extent) input-length)
                       (plist-get window :end-complete)))
                  (bounds bounds)
                  (raw (plist-get candidate :raw))
                  (path (plist-get candidate :path))
                  (anchor (pi-coding-agent--chat-session-directory))
                  (emacs-path (pi-coding-agent--emacs-path path anchor)))
        (pi-coding-agent--make-file-target
         :text raw emacs-path
         :line (plist-get candidate :line)
         :column (plist-get candidate :column)
         :range (plist-get candidate :range)
         :bounds bounds)))))

(defun pi-coding-agent--tool-overlay-at-point ()
  "Return the authoritative hot tool overlay at physical point, or nil.
Any chat restriction is restored exactly after lookup."
  (save-restriction
    (widen)
    (seq-find (lambda (overlay)
                (overlay-get overlay 'pi-coding-agent-tool-block))
              (overlays-at (point)))))

(defun pi-coding-agent--tool-file-target-from-metadata
    (stored-path raw-path path-error bounds line-function)
  "Return an authoritative tool target from stored metadata, or nil.
STORED-PATH, RAW-PATH, and PATH-ERROR retain the render-time path decision.
BOUNDS identify the owning hot or cold block.  LINE-FUNCTION is called only
for a valid path.  A stored error signals `user-error'; explicit path absence
returns nil."
  (cond
   (stored-path
    (unless (stringp stored-path)
      (user-error "Tool path metadata is not a string"))
    (let* ((emacs-path (pi-coding-agent--tool-emacs-path stored-path))
           (raw (if (stringp raw-path) raw-path stored-path)))
      (pi-coding-agent--make-file-target
       :tool raw emacs-path
       :line (funcall line-function)
       :bounds bounds)))
   (path-error
    (user-error "%s" path-error))))

(defun pi-coding-agent--tool-file-target (overlay)
  "Return the authoritative file target for hot tool OVERLAY, or nil."
  (pi-coding-agent--tool-file-target-from-metadata
   (overlay-get overlay 'pi-coding-agent-tool-path)
   (overlay-get overlay 'pi-coding-agent-tool-raw-path)
   (overlay-get overlay 'pi-coding-agent-tool-path-error)
   (cons (overlay-start overlay) (overlay-end overlay))
   (lambda () (pi-coding-agent--tool-line-at-point overlay))))

(defun pi-coding-agent--activity-detail-file-target-at-point ()
  "Return the authoritative grouped-detail file target at point, or nil."
  (let* ((position
          (if (get-text-property
               (point) 'pi-coding-agent-activity-detail-owned)
              (point)
            (and (> (point) (point-min)) (1- (point)))))
         (owned
          (and position
               (get-text-property
                position 'pi-coding-agent-activity-detail-owned))))
    (when owned
      (let ((path (get-text-property position 'pi-coding-agent-tool-path))
            (raw (get-text-property
                  position 'pi-coding-agent-tool-raw-path))
            (path-error
             (get-text-property
              position 'pi-coding-agent-tool-path-error))
            (line (get-text-property position 'pi-coding-agent-tool-line)))
        (cond
         (path
          (save-excursion
            (goto-char position)
            (pi-coding-agent--make-file-target
             :tool (or raw path) path
             :line line
             :bounds (cons (line-beginning-position) (line-end-position)))))
         (path-error
          (user-error "%s" path-error)))))))

(defun pi-coding-agent--cold-tool-block-at-point ()
  "Return authoritative cold-tool metadata and physical bounds at point.
Return nil outside a cold tool.  Any chat restriction is restored exactly."
  (save-restriction
    (widen)
    (when-let* ((metadata
                 (get-text-property (point)
                                    'pi-coding-agent-cold-tool-block)))
      (let ((start (or (previous-single-property-change
                        (1+ (point)) 'pi-coding-agent-cold-tool-block
                        nil (point-min))
                       (point-min)))
            (end (or (next-single-property-change
                      (point) 'pi-coding-agent-cold-tool-block
                      nil (point-max))
                     (point-max))))
        (list :metadata metadata :bounds (cons start end))))))

(defun pi-coding-agent--cold-tool-line-at-point (cold-block)
  "Calculate the physical meaningful file line at point for COLD-BLOCK."
  (save-restriction
    (widen)
    (let* ((metadata (plist-get cold-block :metadata))
           (bounds (plist-get cold-block :bounds))
           (header-length (plist-get metadata :header-length))
           (header-end (and (integerp header-length)
                            (+ (car bounds) header-length)))
           (line-map (plist-get metadata :line-map)))
      (if (plist-get metadata :summary)
          (if (equal (plist-get metadata :tool-name) "read")
              (or (plist-get metadata :offset) 1)
            1)
        (pi-coding-agent--tool-line-from-metadata
         (plist-get metadata :tool-name)
         (plist-get metadata :offset)
         line-map header-end line-map)))))

(defun pi-coding-agent--cold-tool-file-target (cold-block)
  "Return the authoritative file target for COLD-BLOCK, or nil."
  (let ((metadata (plist-get cold-block :metadata)))
    (pi-coding-agent--tool-file-target-from-metadata
     (plist-get metadata :path)
     (plist-get metadata :raw-path)
     (plist-get metadata :path-error)
     (plist-get cold-block :bounds)
     (lambda () (pi-coding-agent--cold-tool-line-at-point cold-block)))))

(defun pi-coding-agent--file-target-at-point ()
  "Return the file target at point, or nil.
Resolution priority is authoritative hot/cold tool metadata, semantic Markdown
link ownership, then strict visible text.  Invalid or absent tool metadata never
falls through.  Semantic lookup is explicitly tri-state, so an owned non-file,
reference, or malformed link also never falls through to a path-like label."
  (let ((detail-owned
         (or (get-text-property
              (point) 'pi-coding-agent-activity-detail-owned)
             (and (> (point) (point-min))
                  (get-text-property
                   (1- (point)) 'pi-coding-agent-activity-detail-owned)))))
    (if detail-owned
        (pi-coding-agent--activity-detail-file-target-at-point)
      (if-let* ((overlay (pi-coding-agent--tool-overlay-at-point)))
          (pi-coding-agent--tool-file-target overlay)
        (if-let* ((cold-block (pi-coding-agent--cold-tool-block-at-point)))
            (pi-coding-agent--cold-tool-file-target cold-block)
          (pcase (pi-coding-agent--semantic-link-file-target-at-point)
            (`(:status :owned-valid :target ,target) target)
            (`(:status :owned-invalid) nil)
            (`(:status :not-a-link . ,properties)
             (pi-coding-agent--text-file-target-at-point
              (plist-get properties :markdown-code-span)))))))))

(defconst pi-coding-agent--shell-execution-buffer-variables
  '(process-environment exec-path shell-file-name shell-command-switch
    process-connection-type coding-system-for-read coding-system-for-write
    default-process-coding-system process-coding-system-alist
    inherit-process-coding-system process-adaptive-read-buffering
    async-shell-command-width comint-terminfo-terminal
    tramp-remote-process-environment)
  "Narrow process-launch variables captured for one shell execution.")

(defconst pi-coding-agent--shell-execution-dynamic-variables
  '(connection-local-profile-alist connection-local-criteria-alist
    connection-local-default-application enable-connection-local-variables)
  "Global connection-local configuration captured for one shell execution.")

(defun pi-coding-agent--copy-shell-execution-value (value)
  "Copy VALUE for an execution snapshot, including nested strings."
  (cond
   ((stringp value) (copy-sequence value))
   ((consp value)
    (cons (pi-coding-agent--copy-shell-execution-value (car value))
          (pi-coding-agent--copy-shell-execution-value (cdr value))))
   ((vectorp value)
    (apply #'vector
           (mapcar #'pi-coding-agent--copy-shell-execution-value value)))
   (t value)))

(defun pi-coding-agent--shell-execution-snapshot (directory)
  "Snapshot shell execution state for DIRECTORY in the current chat buffer.
The snapshot is taken before prompting and owns one command launch.  It includes
DIRECTORY; effective process environment, executable path, shell and switch;
process/coding values; and remote connection configuration used by native
file-process dispatch.  Local asynchronous terminal variables are resolved now
so an existing output buffer cannot replace the invocation environment."
  (require 'comint)
  (let* ((directory (copy-sequence directory))
         (remote-p (file-remote-p directory))
         (buffer-variables
          (if remote-p
              pi-coding-agent--shell-execution-buffer-variables
            (remq 'tramp-remote-process-environment
                  pi-coding-agent--shell-execution-buffer-variables)))
         (buffer-values
          (delq nil
                (mapcar
                 (lambda (variable)
                   (and (boundp variable)
                        (cons variable
                              (pi-coding-agent--copy-shell-execution-value
                               (symbol-value variable)))))
                 buffer-variables)))
         (base-environment
          (pi-coding-agent--copy-shell-execution-value process-environment))
         (default-directory directory)
         (async-environment
          (append
           (and (natnump async-shell-command-width)
                (list (format "COLUMNS=%d" async-shell-command-width)))
           (comint-term-environment)
           base-environment)))
    (list
     :directory directory
     :buffer-values buffer-values
     :async-process-environment async-environment
     :dynamic-values
     ;; A remote handler can recalculate effective values from these global
     ;; tables.  Freeze them only for remote dispatch; local launches need no
     ;; broad connection-profile capture.
     (and remote-p
          (delq nil
                (mapcar
                 (lambda (variable)
                   (and (boundp variable)
                        (cons variable
                              (pi-coding-agent--copy-shell-execution-value
                               (symbol-value variable)))))
                 pi-coding-agent--shell-execution-dynamic-variables))))))

(defun pi-coding-agent--call-with-shell-buffer-values (values function)
  "Call FUNCTION after temporarily installing buffer-local VALUES.
VALUES is an alist from an execution snapshot.  Restore both each value and its
original localness after the launch attempt, including when installation fails."
  (let ((buffer (current-buffer))
        originals)
    (unwind-protect
        (progn
          (dolist (entry values)
            (let ((variable (car entry)))
              (push (list variable
                          (local-variable-p variable buffer)
                          (boundp variable)
                          (and (boundp variable) (symbol-value variable)))
                    originals)
              (set (make-local-variable variable) (cdr entry))))
          (funcall function))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (dolist (original originals)
            (cond
             ((not (nth 1 original))
              (kill-local-variable (car original)))
             ((nth 2 original)
              (set (make-local-variable (car original)) (nth 3 original)))
             (t
              (make-local-variable (car original))
              (makunbound (car original))))))))))

(defun pi-coding-agent--async-shell-mode ()
  "Enter the native asynchronous shell output mode for this Emacs version."
  (if (and (>= emacs-major-version 30)
           (boundp 'async-shell-command-mode))
      (funcall async-shell-command-mode)
    (shell-mode)))

(defun pi-coding-agent--async-shell-display-action (&optional deferred)
  "Return native async display action, with version handling for DEFERRED.
Immediate display uses `allow-no-window' on Emacs 29 and later.  Deferred
first-output display gained that action in Emacs 30."
  (and (or (not deferred) (>= emacs-major-version 30))
       '(nil (allow-no-window . t))))

(defun pi-coding-agent--start-snapshotted-async-shell-command
    (snapshot command &optional output-buffer)
  "Start local asynchronous COMMAND under SNAPSHOT with native shell UI.
COMMAND has no terminal ampersand.  OUTPUT-BUFFER, when non-nil, is the buffer
or name reused by native revert behavior.  This mirrors only the Emacs
29.4/30.1 local async branch that surrounds process launch; compatibility
helpers centralize their mode and display differences.  Preserve native buffer
naming, conflict policy, output retention, process name, sentinel, filter,
revert, and display behavior while replacing only process-launch values."
  (let* ((buffer (get-buffer-create
                  (or output-buffer shell-command-buffer-name-async
                      "*Async Shell Command*")))
         (buffer-name (buffer-name buffer))
         (process (get-buffer-process buffer))
         (directory (plist-get snapshot :directory)))
    (when process
      (cond
       ((eq async-shell-command-buffer 'confirm-kill-process)
        (shell-command--same-buffer-confirm "Kill it")
        (kill-process process))
       ((eq async-shell-command-buffer 'confirm-new-buffer)
        (shell-command--same-buffer-confirm "Use a new buffer")
        (setq buffer (generate-new-buffer buffer-name)))
       ((eq async-shell-command-buffer 'new-buffer)
        (setq buffer (generate-new-buffer buffer-name)))
       ((eq async-shell-command-buffer 'confirm-rename-buffer)
        (shell-command--same-buffer-confirm "Rename it")
        (with-current-buffer buffer (rename-uniquely))
        (setq buffer (get-buffer-create buffer-name)))
       ((eq async-shell-command-buffer 'rename-buffer)
        (with-current-buffer buffer (rename-uniquely))
        (setq buffer (get-buffer-create buffer-name)))))
    (with-current-buffer buffer
      (shell-command-save-pos-or-erase)
      (setq default-directory directory)
      (require 'shell)
      (let* ((values (copy-tree (plist-get snapshot :buffer-values)))
             (environment-entry (assq 'process-environment values)))
        (if environment-entry
            (setcdr environment-entry
                    (copy-sequence
                     (plist-get snapshot :async-process-environment)))
          (push (cons 'process-environment
                      (copy-sequence
                       (plist-get snapshot :async-process-environment)))
                values))
        (cl-progv (mapcar #'car values) (mapcar #'cdr values)
          (setq process
                (start-process-shell-command "Shell" buffer command))))
      (setq mode-line-process '(":%s"))
      (pi-coding-agent--async-shell-mode)
      (setq-local revert-buffer-function
                  (lambda (&rest _)
                    (pi-coding-agent--start-snapshotted-async-shell-command
                     snapshot command buffer)))
      (set-process-sentinel process #'shell-command-sentinel)
      (set-process-filter process #'comint-output-filter)
      (if async-shell-command-display-buffer
          (display-buffer buffer (pi-coding-agent--async-shell-display-action))
        (let ((nonce (make-symbol "nonce")))
          (add-function
           :before (process-filter process)
           (lambda (proc _string)
             (let ((output (process-buffer proc)))
               (when (buffer-live-p output)
                 (remove-function (process-filter proc) nonce)
                 (display-buffer
                  output (pi-coding-agent--async-shell-display-action t)))))
           `((name . ,nonce))))))))

(defun pi-coding-agent--call-native-shell-command (snapshot command)
  "Run COMMAND through native shell machinery under execution SNAPSHOT."
  (let* ((dynamic-values (plist-get snapshot :dynamic-values))
         (dynamic-symbols (mapcar #'car dynamic-values))
         (dynamic-bindings (mapcar #'cdr dynamic-values)))
    (cl-progv dynamic-symbols dynamic-bindings
      (pi-coding-agent--call-with-shell-buffer-values
       (plist-get snapshot :buffer-values)
       (lambda ()
         (let* ((default-directory (plist-get snapshot :directory))
                (handler
                 (find-file-name-handler
                  (directory-file-name default-directory) 'shell-command)))
           (if (and (not handler)
                    (string-match "[ \t]*&[ \t]*\\'" command))
               (pi-coding-agent--start-snapshotted-async-shell-command
                snapshot (substring command 0 (match-beginning 0)))
             (shell-command command))))))))

(defun pi-coding-agent--call-with-shell-directory (directory function)
  "Call FUNCTION with DIRECTORY as the current shell working directory.
Stay in the current buffer so its shell and process environment apply.  If a
canonical chat session transition occurs during the call, keep that transition's
new `default-directory' after the temporary binding unwinds."
  (let ((session-directory (pi-coding-agent--chat-session-directory)))
    (unwind-protect
        (let ((default-directory directory))
          (funcall function))
      (let ((current-session-directory
             (pi-coding-agent--chat-session-directory)))
        (unless (equal session-directory current-session-directory)
          (setq default-directory current-session-directory))))))

(defun pi-coding-agent-shell-command-at-point ()
  "Read and run a Dired-inspired command on the file target at point.
One command word followed only by whitespace-delimited options beginning with
`-' automatically receives the safely quoted target.  All other command text,
including ordinary arguments, compound/control syntax, and multiple lines,
must place a textual isolated `*' bounded on each side by a space, tab, or
string edge.  A terminal whitespace-delimited ` &' uses asynchronous shell
output.  Prompting and execution use a snapshot of the target session's local
or TRAMP execution environment."
  (interactive)
  (let* ((target (or (pi-coding-agent--file-target-at-point)
                     (user-error "No file at point")))
         ;; Do this before opening the minibuffer: shell-only target failures
         ;; must not consume input, and TARGET must remain a stable snapshot.
         (argument (pi-coding-agent--file-target-shell-argument target))
         (shell-directory (plist-get target :shell-directory))
         (execution-snapshot
          (pi-coding-agent--shell-execution-snapshot shell-directory))
         (command
          (pi-coding-agent--call-with-shell-directory
           shell-directory
           (lambda ()
             (read-shell-command
              (format "! on %s: " (plist-get target :display))))))
         (shell-command-text
          (pi-coding-agent--shell-command-with-file command argument)))
    ;; Reuse the target snapshot even if the chat changed sessions while the
    ;; prompt was active.
    (pi-coding-agent--call-with-shell-directory
     shell-directory
     (lambda ()
       (pi-coding-agent--call-native-shell-command
        execution-snapshot shell-command-text)))))

(defun pi-coding-agent--goto-file-target-location (line column)
  "Move to optional one-based physical LINE and COLUMN in the current file.
A nil LINE preserves the point, mark, and restriction established by native
file visiting.  Explicit locations are computed against the full file, clamp
at physical EOF or EOL, and deactivate any stale region after a successful
move.  COLUMN uses display columns and never inserts text.  If the resulting
position is inaccessible, obey `widen-automatically': widen when non-nil, or
signal `user-error' without changing point or the restriction when nil.  Range
starts are already represented by LINE; range ends and link fragments do not
affect navigation."
  (when line
    (let ((position
           (save-excursion
             (save-restriction
               (widen)
               (goto-char (point-min))
               (forward-line (1- line))
               (when column
                 ;; Emacs 29's `move-to-column' requires a fixnum, while strict
                 ;; target parsing can produce a larger integer.  Either value
                 ;; is past any real line end, so this preserves EOL clamping.
                 (move-to-column (min (1- column) most-positive-fixnum)))
               (point)))))
      (cond
       ((and (<= (point-min) position) (<= position (point-max))))
       (widen-automatically (widen))
       (t (user-error "Position is outside accessible part of buffer")))
      (goto-char position)
      (deactivate-mark))))

(defun pi-coding-agent--validate-file-target-location (source line column)
  "Validate SOURCE's optional one-based LINE and COLUMN before opening.
Tool rows retain their established controlled error for any absent or malformed
mapped LINE.  Other sources may omit a location, but explicit coordinates must
be positive integers and COLUMN requires LINE."
  (cond
   ((eq source :tool)
    (unless (pi-coding-agent--positive-location-p line)
      (user-error "No file line at point")))
   ((and line (not (pi-coding-agent--positive-location-p line)))
    (user-error "File line must be a positive integer")))
  (cond
   ((and column (not (pi-coding-agent--positive-location-p line)))
    (user-error "File column requires a valid line"))
   ((and column (not (pi-coding-agent--positive-location-p column)))
    (user-error "File column must be a positive integer"))))

(defun pi-coding-agent--visit-file-target (target toggle)
  "Visit TARGET, honoring TOGGLE's window inversion.
Validate locations before requesting a native opener.  After opening, apply a
location only when the resulting buffer actually visits a file; native Dired
buffers and other non-file buffers retain the point and mark chosen by Emacs.
A target without a location preserves native behavior."
  (let ((source (plist-get target :source))
        (path (plist-get target :emacs-path))
        (line (plist-get target :line))
        (column (plist-get target :column)))
    (pi-coding-agent--validate-file-target-location source line column)
    (let ((use-other-window
           (if toggle
               (not pi-coding-agent-visit-file-other-window)
             pi-coding-agent-visit-file-other-window)))
      (funcall (if use-other-window #'find-file-other-window #'find-file)
               path))
    ;; Decide applicability from public post-open buffer semantics.  In
    ;; particular, do not preflight local or remote paths to detect directories.
    (when (and line
               (buffer-file-name (current-buffer))
               (not (derived-mode-p 'dired-mode)))
      (pi-coding-agent--goto-file-target-location line column))))

(defun pi-coding-agent--dispatch-button
    (&optional position use-mouse-action strict-return)
  "Dispatch a remapped chat button at POSITION.
On keyboard RET, a Pi tool toggle retains its standard button action.  Every
other button resolves once through the strict file-target visitor: authoritative
tool ownership is preserved, while only a semantically owned local Markdown
link is accepted outside tools.  Invalid, non-local, reference, malformed, and
non-Markdown buttons fail closed.  Other keyboard keys, mouse events, and direct
calls to `push-button' retain standard behavior.  USE-MOUSE-ACTION has the same
meaning as for `push-button'.  STRICT-RETURN is non-nil only for interactive
RET."
  (interactive
   (list (if (integerp last-command-event) (point) last-command-event)
         nil
         (equal (this-single-command-keys) [?\r])))
  (if (not strict-return)
      (push-button position use-mouse-action)
    (if-let* ((button (button-at (or position (point)))))
        (if (button-get button 'pi-coding-agent-tool-toggle)
            (push-button position use-mouse-action)
          (let ((target (or (pi-coding-agent--file-target-at-point)
                            (user-error "No file at point"))))
            (if (memq (plist-get target :source) '(:tool :link))
                (pi-coding-agent--visit-file-target
                 target current-prefix-arg)
              (user-error "No file at point"))))
      (push-button position use-mouse-action))))

(defun pi-coding-agent-visit-file (&optional toggle)
  "Visit one strict file target at point.
Targets may be file-content rows in tool output, plain path references, or
labels of local Markdown links.  Tool headers and other non-content rows are
not visitable.  Plain path locations use a one-based physical file line and
optional one-based column; a line range visits its first line only.  Explicit
locations obey `widen-automatically' in file-visiting buffers and are ignored in
native Dired buffers.  Targets without a location preserve native point,
mark, and narrowing.  By default, `pi-coding-agent-visit-file-other-window'
selects which native opener Pi requests; Emacs display policy controls final
placement.  With prefix argument TOGGLE, invert the opener request."
  (interactive "P")
  (let ((target (or (pi-coding-agent--file-target-at-point)
                    (user-error "No file at point"))))
    (pi-coding-agent--visit-file-target target toggle)))

(defun pi-coding-agent-open-at-point (&optional toggle)
  "Open a web URL at point, falling back to `pi-coding-agent-visit-file'.
Visible URLs and remote Markdown link labels are opened with `browse-url'.
When no URL is present, local file target behavior matches RET.  With prefix
argument TOGGLE, pass the fallback request to `pi-coding-agent-visit-file'."
  (interactive "P")
  (if-let* ((url (or (pi-coding-agent--semantic-link-url-at-point)
                    (pi-coding-agent--visible-url-at-point))))
      (browse-url url)
    (pi-coding-agent-visit-file toggle)))

;;;; Diff Overlay Highlighting

;; Overlay priorities determine stacking order (higher = on top)
;; Tool-block overlay has no priority (defaults to 0)
(defconst pi-coding-agent--diff-line-priority 10
  "Priority for diff line background overlays.
Higher than tool-block (0) so diff colors show through.")

(defconst pi-coding-agent--diff-indicator-priority 20
  "Priority for diff indicator (+/-) overlays.
Higher than line background so indicator face isn't obscured.")

(defun pi-coding-agent--apply-diff-overlays (start end)
  "Apply diff highlighting overlays to region from START to END.
Scans for lines starting with +/- and applies diff faces via overlays.
Overlays survive font-lock refontification, unlike text properties.
The diff format from pi is: [+-]<space><padded-line-number><space><code>
For example: '+ 7     code' or '-12     code'"
  (save-excursion
    (goto-char start)
    (while (re-search-forward "^\\([+-]\\) *\\([0-9]+\\)" end t)
      (let* ((indicator (match-string 1))
             (is-added (string= indicator "+"))
             (indicator-start (match-beginning 1))
             (line-end (line-end-position))
             ;; Overlay for the indicator character
             (ind-ov (make-overlay indicator-start (match-end 1)))
             ;; Overlay for the rest of the line (background color)
             (line-ov (make-overlay (match-beginning 1) line-end)))
        ;; Indicator face (+/-) - highest priority to show on top
        (overlay-put ind-ov 'face (if is-added
                                      'diff-indicator-added
                                    'diff-indicator-removed))
        (overlay-put ind-ov 'priority pi-coding-agent--diff-indicator-priority)
        (overlay-put ind-ov 'pi-coding-agent-diff-overlay t)
        ;; Line background face - higher than tool-block but lower than indicator.
        ;; Use theme-derived background-only faces so syntax foregrounds stay visible.
        (overlay-put line-ov 'face (if is-added
                                      'pi-coding-agent-diff-line-added
                                    'pi-coding-agent-diff-line-removed))
        (overlay-put line-ov 'priority pi-coding-agent--diff-line-priority)
        (overlay-put line-ov 'pi-coding-agent-diff-overlay t)))))

;;;; Compaction Display

(defun pi-coding-agent--display-compaction-result (tokens-before summary &optional timestamp)
  "Display a compaction result block in the chat buffer.
TOKENS-BEFORE is the token count before compaction.
SUMMARY is the compaction summary text (markdown).
TIMESTAMP is optional time when compaction occurred."
  (let ((start (with-current-buffer (pi-coding-agent--get-chat-buffer) (point-max))))
    (pi-coding-agent--append-to-chat
     (concat "\n" (pi-coding-agent--make-separator "Compaction" timestamp) "\n"
             (propertize (format "Compacted from %s tokens\n\n"
                                 (pi-coding-agent--format-number (or tokens-before 0)))
                         'face 'pi-coding-agent-tool-name)
             (pi-coding-agent--render-safe-string summary) "\n"))
    (with-current-buffer (pi-coding-agent--get-chat-buffer)
      (pi-coding-agent--decorate-tables-unless-deferred start (point-max)))))

(defun pi-coding-agent--handle-compaction-success (tokens-before summary &optional timestamp)
  "Handle successful compaction: display result and notify user.
TOKENS-BEFORE is the pre-compaction token count.
SUMMARY is the compaction summary text.
TIMESTAMP is optional time when compaction occurred."
  (pi-coding-agent--display-compaction-result tokens-before summary timestamp)
  (pi-coding-agent--refresh-header)
  (message "Pi: Compacted from %s tokens" (pi-coding-agent--format-number (or tokens-before 0))))

(defun pi-coding-agent--render-complete-message ()
  "Finalize completed message: ensure trailing newline, decorate tables.
Uses message-start-marker and streaming-marker to find content.
No explicit fontification needed — jit-lock + tree-sitter fontify
at each redisplay cycle during streaming, and any remaining gaps
are fontified at the redisplay after this function returns.
Display-only table decoration is applied after the content is stable."
  (when (and pi-coding-agent--message-start-marker pi-coding-agent--streaming-marker)
    (let ((start (marker-position pi-coding-agent--message-start-marker))
          (end (marker-position pi-coding-agent--streaming-marker)))
      (when (< start end)
        (let ((inhibit-read-only t))
          (pi-coding-agent--with-scroll-preservation
            (save-excursion
              (goto-char end)
              (unless (eq (char-before) ?\n)
                (insert "\n")
                (set-marker pi-coding-agent--streaming-marker (point))))))
        (if (pi-coding-agent--chat-buffer-hidden-p)
            (setq pi-coding-agent--table-decoration-pending t)
          (pi-coding-agent--decorate-tables-in-region
           start (marker-position pi-coding-agent--streaming-marker)))))))

;;;; Tool Property Restoration

(defun pi-coding-agent--restore-tool-properties (beg end)
  "Restore tool header faces after tree-sitter fontification in BEG..END.
Tree-sitter markdown applies `invisible' and `face' properties to markup
patterns in tool headers (for example, `$ echo **hello**').  This strips
that markdown damage and restores the intended `font-lock-face' values for
all overlapping tool headers, live or finalized."
  (let ((inhibit-read-only t))
    (dolist (ov (pi-coding-agent--tool-block-overlays-in-region beg end))
      (when-let* ((ov-start (overlay-start ov))
                  (ov-end (overlay-end ov))
                  (header-end-marker (overlay-get ov 'pi-coding-agent-header-end))
                  (header-end (marker-position header-end-marker)))
        (when (and (< beg ov-end) (> end ov-start))
          ;; Header: restore face from font-lock-face (varies per span)
          (let ((hdr-beg (max beg ov-start))
                (hdr-end (min end header-end)))
            (when (< hdr-beg hdr-end)
              (remove-text-properties
               hdr-beg hdr-end
               '(invisible nil))
              (let ((pos hdr-beg))
                (while (< pos hdr-end)
                  (let* ((fl-face (get-text-property pos 'font-lock-face))
                         (next (or (next-single-property-change
                                    pos 'font-lock-face nil hdr-end)
                                   hdr-end)))
                    (when fl-face
                      (put-text-property pos next 'face fl-face))
                    (setq pos next))))
              (put-text-property hdr-beg hdr-end 'fontified t)
              ;; Hidden tool headers must stay invisible after this cleanup.
              (pi-coding-agent--restore-hidden-structure hdr-beg hdr-end))))))))

;;;; History Display

(defun pi-coding-agent--extract-history-user-message-text (message)
  "Extract visible user text from history MESSAGE.
Supports both string content and text-block vectors.  Returns nil when
MESSAGE has no visible text content."
  (let ((content (plist-get message :content)))
    (cond
     ((stringp content)
      (unless (string-empty-p content) content))
     ((vectorp content)
      (pi-coding-agent--extract-user-message-display
       content pi-coding-agent--defer-history-postprocessing))
     (t nil))))

(defun pi-coding-agent--completed-thinking-rendered-from-normalized
    (normalized &optional block-order display)
  "Return completed thinking NORMALIZED text rendered for DISPLAY.
BLOCK-ORDER identifies the logical completed-thinking block across rerenders.
Returns nil when NORMALIZED has no visible completed-thinking content."
  (unless (string-empty-p normalized)
    (let ((display (or display (pi-coding-agent--thinking-display-mode))))
      (pi-coding-agent--propertize-completed-thinking
       (pcase display
         ('hidden (pi-coding-agent--thinking-hidden-stub normalized))
         (_ (concat (pi-coding-agent--activity-row-text
                     "▾" 'thinking nil)
                    "\n"
                    (pi-coding-agent--thinking-blockquote-text normalized))))
       (or block-order (pi-coding-agent--next-thinking-block-order))
       normalized
       display))))

(defun pi-coding-agent--completed-thinking-rendered-text
    (text &optional block-order display)
  "Return completed thinking TEXT rendered for DISPLAY.
BLOCK-ORDER identifies the logical completed-thinking block across rerenders.
Returns nil when TEXT normalizes to no visible thinking content."
  (pi-coding-agent--completed-thinking-rendered-from-normalized
   (pi-coding-agent--thinking-normalize-text text)
   block-order
   display))

(defun pi-coding-agent--render-history-thinking (text)
  "Render completed thinking TEXT during session history replay.
Uses the current buffer's completed-thinking display mode."
  (if (pi-coding-agent--reading-grouped-p)
      (pi-coding-agent--reading-thought-end text)
    (when-let* ((rendered (pi-coding-agent--completed-thinking-rendered-text text)))
      (pi-coding-agent--render-history-text rendered))))

(defun pi-coding-agent--build-tool-result-index (messages)
  "Build hash-table mapping toolCallId to toolResult message from MESSAGES."
  (let ((index (make-hash-table :test 'equal)))
    (when (vectorp messages)
      (dotimes (i (length messages))
        (let ((msg (aref messages i)))
          (when (equal (plist-get msg :role) "toolResult")
            (puthash (plist-get msg :toolCallId) msg index)))))
    index))

(defun pi-coding-agent--history-postprocess-start ()
  "Return the first position that needs eager history post-processing.
Large resumed histories should render the visible tail promptly.  Older content
relies on jit-lock when visited: tree-sitter fontification and the registered
`pi-coding-agent--jit-decorate-tables' pass both run as each region scrolls into
view, so eager decoration is limited to the same hot-tail suffix used by resize
refreshes."
  (if (markerp pi-coding-agent--hot-tail-start)
      (marker-position pi-coding-agent--hot-tail-start)
    (point-min)))

(defconst pi-coding-agent--history-table-separator-candidate-re
  "^[ \t>]*|?[-:| \t]*---[-:| \t]*|[-:| \t]*$"
  "Regex matching a cheap markdown pipe-table separator candidate.
This avoids invoking tree-sitter for ordinary prose or shell commands that
contain `|' but cannot be pipe tables.")

(defun pi-coding-agent--history-table-candidate-p (start end)
  "Return non-nil when START..END may contain a markdown pipe table."
  (save-excursion
    (goto-char start)
    (re-search-forward
     pi-coding-agent--history-table-separator-candidate-re end t)))

(defun pi-coding-agent--postprocess-history-buffer ()
  "Run consolidated display post-processing after history replay.
History replay inserts many small user/assistant chunks.  Running fontification
and table decoration after each chunk is expensive in large sessions, so replay
defers that work.  Fontification and table decoration are both left to jit-lock
on redisplay (see `pi-coding-agent--jit-decorate-tables'); the only synchronous
pass here decorates candidate tables in the recent hot tail so the visible tail
is a grid immediately, without waiting for a redisplay."
  (let ((start (pi-coding-agent--history-postprocess-start))
        (end (point-max)))
    (when (pi-coding-agent--history-table-candidate-p start end)
      ;; Narrowing keeps tree-sitter's initial parse proportional to the hot
      ;; tail instead of the entire resumed transcript.
      (save-restriction
        (narrow-to-region start end)
        (pi-coding-agent--decorate-tables-in-region start end)))))

(defun pi-coding-agent--render-history-text (text)
  "Render TEXT as markdown content with proper isolation.
Ensures markdown structures don't leak to subsequent content.
Display-only table decoration is applied after deferred history insertion."
  (when (and text (not (string-empty-p text)))
    (let* ((projection
            (if pi-coding-agent-normalize-markdown-wrappers
                (pi-coding-agent--project-assistant-markdown text)
              (list :text text :wrapped nil)))
           (presented
            (if (plist-get projection :wrapped)
                (pi-coding-agent--transform-complete-assistant-markdown
                 (plist-get projection :text))
              (plist-get projection :text)))
           (boundary
            (pi-coding-agent--markdown-boundary-string
             (pi-coding-agent--markdown-open-fence presented)))
           (start
            (with-current-buffer
                (pi-coding-agent--get-chat-buffer)
              (point-max))))
      (pi-coding-agent--append-to-chat (concat presented boundary))
      (pi-coding-agent--reading-text-inserted)
      (with-current-buffer (pi-coding-agent--get-chat-buffer)
        ;; History replay should keep rendering even if markdown
        ;; fontification trips over a tree-sitter/runtime mismatch.
        ;; Preserve debugger behavior when `debug-on-error' is non-nil.
        (unless (pi-coding-agent--history-postprocessing-deferred-p)
          (condition-case-unless-debug nil
              (font-lock-ensure start (point-max))
            (error nil))
          (pi-coding-agent--decorate-tables-in-region start (point-max))))
      ;; Two trailing newlines reset any open markdown list/paragraph context
      (pi-coding-agent--append-to-chat "\n\n"))))

(defun pi-coding-agent--render-history-tool (tool-call result)
  "Render a single tool from history: TOOL-CALL block with its RESULT.
TOOL-CALL is a content block plist with :type \"toolCall\", :id, :name,
and :arguments.  RESULT is the matching toolResult message, or nil."
  (let ((tool-name (plist-get tool-call :name))
        (args (plist-get tool-call :arguments))
        (tool-call-id (plist-get tool-call :id)))
    (if (pi-coding-agent--tool-activity-grouped-mode-p)
        (if result
            (pi-coding-agent--activity-finish-tool
             tool-call-id tool-name args
             (plist-get result :content)
             (plist-get result :details)
             (plist-get result :isError) nil tool-call)
          (pi-coding-agent--activity-start-tool
           tool-call-id tool-name args nil
           (pi-coding-agent--segmented-progress-p) tool-call))
      (when (pi-coding-agent--segmented-progress-p)
        (if result
            (pi-coding-agent--activity-finish-tool
             tool-call-id tool-name args (plist-get result :content)
             (plist-get result :details) (plist-get result :isError) nil tool-call)
          (pi-coding-agent--activity-start-tool
           tool-call-id tool-name args nil t tool-call)))
      (pi-coding-agent--display-tool-start tool-name args tool-call-id)
      (if result
          (pi-coding-agent--display-tool-end
           tool-name args
           (plist-get result :content)
           (plist-get result :details)
           (plist-get result :isError))
        (pi-coding-agent--tool-overlay-finalize 'pi-coding-agent-tool-block)
        (let ((inhibit-read-only t))
          (save-excursion (goto-char (point-max)) (insert "\n")))))))

(defun pi-coding-agent--render-history-assistant-content (message results)
  "Render assistant MESSAGE content blocks in source order.
RESULTS maps toolCallId strings to matching toolResult messages."
  (let ((content (plist-get message :content))
        (pending-text nil))
    (pi-coding-agent--reading-message-start)
    (cl-labels ((flush-text ()
                  (when pending-text
                    (pi-coding-agent--activity-text-boundary
                     (string-join (reverse pending-text) ""))
                    (pi-coding-agent--reading-text
                     (string-join (reverse pending-text) ""))
                    (pi-coding-agent--render-history-text
                     (string-join (nreverse pending-text) ""))
                    (setq pending-text nil))))
      (cond
       ((stringp content)
        (unless (string-empty-p content)
          (pi-coding-agent--activity-text-boundary content)
          (pi-coding-agent--reading-text content)
          (pi-coding-agent--render-history-text content)))
       ((vectorp content)
        (dolist (block (pi-coding-agent--content-block-list content))
          (let ((block-type (plist-get block :type)))
            (pcase block-type
              ("text"
               (push (pi-coding-agent--render-safe-string
                      (plist-get block :text))
                     pending-text))
              ("thinking"
               (flush-text)
               (pi-coding-agent--render-history-thinking
                (pi-coding-agent--render-safe-string
                 (plist-get block :thinking))))
              ("image"
               (flush-text)
               (pi-coding-agent--render-history-text
                (pi-coding-agent--output-image-marker
                 block pi-coding-agent--defer-history-postprocessing)))
              ("toolCall"
               (flush-text)
               (pi-coding-agent--render-history-tool
                block (gethash (plist-get block :id) results))))))
        (flush-text))))))

(defun pi-coding-agent--rerender-canonical-history ()
  "Rebuild the current chat buffer from cached canonical messages.
Visible chat windows keep useful context after the rewrite: windows already at
or showing the tail stay at the rebuilt tail, while other windows restore point
and approximately the same screen-line row, clamped so the window stays filled
when possible."
  (let ((messages pi-coding-agent--canonical-messages))
    (when (vectorp messages)
      (pi-coding-agent--with-window-rewrite-preservation
        (pi-coding-agent--display-session-history messages (current-buffer))))))

(defun pi-coding-agent--set-chat-thinking-display (mode)
  "Set completed-thinking display MODE for the current chat buffer.
Completed thinking already shown in the buffer is rewritten in place so the
whole-buffer toggle applies one mode to every finished thinking block without
rebuilding unrelated chat content. Live thinking stays visible while the
assistant is still working, and MODE is used when that block completes."
  (let ((chat-buf (pi-coding-agent--get-chat-buffer)))
    (unless chat-buf
      (user-error "No pi session buffer"))
    (with-current-buffer chat-buf
      (pi-coding-agent--set-thinking-display mode)
      ;; Switching from visible legacy blocks back to grouped thinking needs
      ;; the canonical order; never replay over an unfinished live response.
      (if (and (eq pi-coding-agent-thinking-activity-display 'grouped)
               (not pi-coding-agent--streaming-marker)
               (vectorp pi-coding-agent--canonical-messages))
          (pi-coding-agent--rerender-canonical-history)
        (dolist (turn pi-coding-agent--reading-turns)
          (pi-coding-agent--reading-render turn)))
      (pi-coding-agent--with-viewport-transaction
        (when-let* ((replacements
                     (pi-coding-agent--apply-thinking-display-to-completed-blocks
                      mode)))
          (dolist (replacement replacements)
            (pcase-let ((`(,start ,end ,delta) replacement))
              (pi-coding-agent--viewport-register-replacement
               start end delta start))))))
    (message "Pi: This chat now %s completed thinking"
             (if (eq mode 'hidden) "hides" "shows"))))

(defun pi-coding-agent--display-history-message (message previous-role results)
  "Display one history MESSAGE and return its role grouping state.
PREVIOUS-ROLE is the preceding visible message role.  RESULTS maps tool call
IDs to their result messages."
  (let ((role (plist-get message :role)))
    (pcase role
      ("user"
       (let* ((text (pi-coding-agent--extract-history-user-message-text message))
              (timestamp (pi-coding-agent--ms-to-time
                          (plist-get message :timestamp))))
         (when text
           (pi-coding-agent--display-user-message text timestamp)))
       "user")
      ("assistant"
       (unless (equal previous-role "assistant")
         (pi-coding-agent--insert-turn-heading "Assistant"))
       (pi-coding-agent--render-history-assistant-content message results)
       (setf (pi-coding-agent--reading-turn-state
              (pi-coding-agent--reading-current))
             (if (member (plist-get message :stopReason) '("error" "aborted"))
                 'interrupted 'complete))
       "assistant")
      ("custom"
       (when (plist-get message :display)
         (pi-coding-agent--display-custom-message
          (plist-get message :content)))
       "custom")
      ("compactionSummary"
       (let* ((summary (plist-get message :summary))
              (tokens-before (plist-get message :tokensBefore))
              (timestamp (pi-coding-agent--ms-to-time
                          (plist-get message :timestamp))))
         (pi-coding-agent--display-compaction-result
          tokens-before summary timestamp))
       "compactionSummary")
      (_ previous-role))))

(defun pi-coding-agent--display-history-messages (messages)
  "Display MESSAGES from session history with full tool rendering.
Consecutive assistant messages are grouped under one header.
Tool calls are rendered with headers, output, overlays, and toggles."
  (let ((previous-role nil)
        (results (pi-coding-agent--build-tool-result-index messages)))
    (dotimes (index (length messages))
      (setq previous-role
            (pi-coding-agent--display-history-message
             (aref messages index) previous-role results)))))

(defun pi-coding-agent--prepare-session-history-display (messages)
  "Prepare the current chat buffer to display canonical MESSAGES."
  (pi-coding-agent--cancel-parser-reconciliation)
  (pi-coding-agent--progress-reset)
  (pi-coding-agent--set-canonical-messages messages)
  (let ((inhibit-read-only t))
    (pi-coding-agent--clear-render-artifacts)
    (when (pi-coding-agent--tool-activity-grouped-mode-p)
      (pi-coding-agent--initialize-history-activity))
    (erase-buffer)
    (insert (pi-coding-agent--format-startup-header) "\n")))

(defun pi-coding-agent--finish-session-history-display ()
  "Finalize a complete history replay in the current chat buffer."
  (pi-coding-agent--activity-flush-history-record)
  (when (pi-coding-agent--segmented-progress-p)
    (when-let* ((turn (and pi-coding-agent--current-activity-turn
                          (pi-coding-agent--activity-record-for-turn
                           pi-coding-agent--current-activity-turn))))
      (pi-coding-agent--update-progress
       (pi-coding-agent--activity-aggregates turn))))
  (pi-coding-agent--reading-finish)
  (goto-char (point-max))
  (unless (bolp)
    (insert "\n"))
  (pi-coding-agent--set-message-start-marker nil)
  (pi-coding-agent--set-streaming-marker nil)
  (pi-coding-agent--update-hot-tail-boundary)
  (unless (pi-coding-agent--tool-activity-grouped-mode-p)
    (pi-coding-agent--cool-completed-tool-blocks-outside-hot-tail))
  (pi-coding-agent--postprocess-history-buffer)
  (goto-char (point-max))
  (pi-coding-agent--schedule-parser-reconciliation))

(defun pi-coding-agent--display-session-history (messages &optional chat-buf)
  "Display session history MESSAGES in the chat buffer.
MESSAGES is a vector of message plists from get_messages RPC.
CHAT-BUF is the target buffer; if nil, uses `pi-coding-agent--get-chat-buffer'.
Note: When called from async callbacks, pass CHAT-BUF explicitly."
  (setq chat-buf (or chat-buf (pi-coding-agent--get-chat-buffer)))
  (when (and chat-buf (buffer-live-p chat-buf))
    (with-current-buffer chat-buf
      (let ((inhibit-read-only t)
            ;; A full resume/reload rebuild allocates many short strings,
            ;; overlays, and display properties.  Keep GC out of the hot path;
            ;; Emacs will collect normally after the dynamic binding unwinds.
            (gc-cons-threshold
             (max gc-cons-threshold
                  pi-coding-agent--history-replay-gc-threshold)))
        (pi-coding-agent--prepare-session-history-display messages)
        (when (vectorp messages)
          (let ((pi-coding-agent--defer-history-postprocessing t))
            (pi-coding-agent--display-history-messages messages)))
        (pi-coding-agent--finish-session-history-display)))))

(defun pi-coding-agent--discard-treesit-state-before-text-swap (buffer)
  "Remove local tree-sitter state from BUFFER before swapping its text."
  (with-current-buffer buffer
    (pi-coding-agent--cancel-parser-reconciliation)
    (let ((parsers (treesit-parser-list nil nil t)))
      (dolist (overlay (overlays-in (point-min) (point-max)))
        (when-let* ((parser (overlay-get overlay 'treesit-parser)))
          (cl-pushnew parser parsers)
          (delete-overlay overlay)))
      (dolist (parser parsers)
        ;; Deleting a host parser may also invalidate its local embedded
        ;; parsers, so tolerate those already-deleted objects in PARSERS.
        (ignore-errors (treesit-parser-delete parser)))
      (setq treesit-primary-parser nil))))

(defun pi-coding-agent--restore-treesit-state-after-text-swap ()
  "Recreate tree-sitter state for the current Markdown chat buffer."
  (when (derived-mode-p 'md-ts-mode)
    (let ((inline-parser (treesit-parser-create 'markdown-inline)))
      (treesit-parser-set-included-ranges
       inline-parser `((,(point-min) . ,(point-min)))))
    (treesit-parser-create 'markdown)
    (md-ts-setup)))

(defun pi-coding-agent--move-history-render-markers (source target)
  "Move SOURCE's indexed render markers to TARGET, keeping their identities.
Window and layout markers already in TARGET stay there.  Visit shared render
records once, including markers stored in overlay properties."
  (let ((pending (mapcar (lambda (variable)
                           (buffer-local-value variable source))
                         pi-coding-agent--history-render-state-variables))
        (seen (make-hash-table :test #'eq)))
    (with-current-buffer source
      (setq pending (append (car (overlay-lists))
                            (cdr (overlay-lists)) pending)))
    (while pending
      (let ((object (pop pending)))
        (unless (gethash object seen)
          (cond
           ((markerp object)
            (when (eq (marker-buffer object) source)
              (set-marker object (marker-position object) target)))
           ((or (consp object) (vectorp object) (recordp object)
                (hash-table-p object) (overlayp object))
            (puthash object t seen)
            (cond
             ((consp object)
              (push (car object) pending)
              (push (cdr object) pending))
             ((or (vectorp object) (recordp object))
              (dotimes (index (length object))
                (push (aref object index) pending)))
             ((hash-table-p object)
              (maphash (lambda (key value)
                         (push key pending) (push value pending))
                       object))
             ((overlayp object)
              (push (overlay-properties object) pending))))))))))

(defun pi-coding-agent--commit-staged-history (job)
  "Commit the completed staged history in JOB to its target buffer."
  (let* ((render-buffer (pi-coding-agent--history-replay-job-buffer job))
         (target-buffer
          (pi-coding-agent--history-replay-job-target-buffer job)))
    (with-current-buffer target-buffer
      (let ((old-point-max (point-max)))
        (pi-coding-agent--with-viewport-transaction
          (let ((inhibit-read-only t))
            (pi-coding-agent--clear-render-artifacts))
          (pi-coding-agent--discard-treesit-state-before-text-swap target-buffer)
          (pi-coding-agent--discard-treesit-state-before-text-swap render-buffer)
          (let ((inhibit-read-only t)
                (inhibit-modification-hooks t)
                (overlays
                 (with-current-buffer render-buffer
                   (mapcar
                    (lambda (overlay)
                      (list overlay
                            (overlay-start overlay)
                            (overlay-end overlay)))
                    (append (car (overlay-lists))
                            (cdr (overlay-lists)))))))
            ;; Swapping text also moves TARGET's saved window/layout markers
            ;; to staging; killing staging then detaches them.  Copy the text
            ;; without a diff pass; the viewport transaction restores readers.
            (delete-region (point-min) (point-max))
            (insert-buffer-substring render-buffer)
            (pi-coding-agent--move-history-render-markers
             render-buffer target-buffer)
            (dolist (variable pi-coding-agent--history-render-state-variables)
              (set (make-local-variable variable)
                   (buffer-local-value variable render-buffer)))
            (pi-coding-agent--restore-treesit-state-after-text-swap)
            ;; treesit-major-mode-setup deletes overlays.  Reattach the same
            ;; projection objects afterwards so indexes retain valid identities.
            (dolist (entry overlays)
              (move-overlay
               (car entry) (nth 1 entry) (nth 2 entry) target-buffer)))
          (pi-coding-agent--viewport-register-replacement
           (point-min)
           old-point-max
           (- (point-max) old-point-max))
          (pi-coding-agent--schedule-parser-reconciliation))))))

(defun pi-coding-agent--finish-history-replay-job (job success)
  "Finish asynchronous history replay JOB with SUCCESS status."
  (unless (pi-coding-agent--history-replay-job-finished job)
    (setf (pi-coding-agent--history-replay-job-finished job) t)
    (when-let* ((timer (pi-coding-agent--history-replay-job-timer job))
                ((timerp timer)))
      (cancel-timer timer))
    (let ((buffer (pi-coding-agent--history-replay-job-buffer job))
          (target-buffer
           (pi-coding-agent--history-replay-job-target-buffer job)))
      (when (and success
                 (pi-coding-agent--history-replay-job-stable-viewport job)
                 (buffer-live-p buffer)
                 (buffer-live-p target-buffer))
        (condition-case err
            (pi-coding-agent--commit-staged-history job)
          (error
           (setq success nil)
           (message "Pi: Failed to commit rendered session history - %s"
                    (error-message-string err)))))
      (when (buffer-live-p target-buffer)
        (with-current-buffer target-buffer
          (when (eq pi-coding-agent--history-replay-job job)
            (setq pi-coding-agent--history-replay-job nil))))
      (when (and (not (eq buffer target-buffer))
                 (buffer-live-p buffer))
        ;; Render-owned markers, overlays, and caches now belong to TARGET-BUFFER.
        ;; The normal chat cleanup would clear those shared objects after the
        ;; commit, so discard staging without that hook.
        (with-current-buffer buffer
          (remove-hook 'kill-buffer-hook
                       #'pi-coding-agent--cleanup-on-kill t))
        (let ((kill-buffer-query-functions nil))
          (kill-buffer buffer))))
    (when-let* ((completion
                 (pi-coding-agent--history-replay-job-completion job)))
      (funcall completion success))))

(defun pi-coding-agent--history-replay-job-current-p (job)
  "Return non-nil when asynchronous history replay JOB still owns its buffer."
  (let ((buffer (pi-coding-agent--history-replay-job-buffer job))
        (target-buffer
         (pi-coding-agent--history-replay-job-target-buffer job)))
    (and (buffer-live-p buffer)
         (buffer-live-p target-buffer)
         (with-current-buffer target-buffer
           (and (eq pi-coding-agent--history-replay-job job)
                (= pi-coding-agent--history-load-generation
                   (pi-coding-agent--history-replay-job-generation job))))
         (or (null (pi-coding-agent--history-replay-job-validator job))
             (funcall (pi-coding-agent--history-replay-job-validator job))))))

(defun pi-coding-agent--run-history-replay-slice (job)
  "Render the next bounded slice for asynchronous history replay JOB."
  (setf (pi-coding-agent--history-replay-job-timer job) nil)
  (if (not (pi-coding-agent--history-replay-job-current-p job))
      (pi-coding-agent--finish-history-replay-job job nil)
    (condition-case-unless-debug err
        (let* ((buffer (pi-coding-agent--history-replay-job-buffer job))
               (messages (pi-coding-agent--history-replay-job-messages job))
               (length (length messages))
               (limit (max 1 pi-coding-agent-history-replay-slice-size))
               (deadline (+ (float-time)
                            (max 0 pi-coding-agent-history-replay-slice-seconds)))
               (count 0))
          (with-current-buffer buffer
            (let ((inhibit-read-only t)
                  (inhibit-redisplay t)
                  (gc-cons-threshold
                   (max gc-cons-threshold
                        pi-coding-agent--history-replay-gc-threshold))
                  (pi-coding-agent--defer-history-postprocessing t))
              (while (and (< (pi-coding-agent--history-replay-job-index job)
                             length)
                          (or (= count 0)
                              (and (< count limit)
                                   (< (float-time) deadline))))
                (let ((index (pi-coding-agent--history-replay-job-index job)))
                  (setf (pi-coding-agent--history-replay-job-previous-role job)
                        (pi-coding-agent--display-history-message
                         (aref messages index)
                         (pi-coding-agent--history-replay-job-previous-role job)
                         (pi-coding-agent--history-replay-job-results job))
                        (pi-coding-agent--history-replay-job-index job)
                        (1+ index))
                  (setq count (1+ count))))))
          (if (< (pi-coding-agent--history-replay-job-index job) length)
              (setf (pi-coding-agent--history-replay-job-timer job)
                    (run-at-time
                     0 nil #'pi-coding-agent--run-history-replay-slice job))
            (with-current-buffer buffer
              (let ((inhibit-read-only t)
                    (gc-cons-threshold
                     (max gc-cons-threshold
                          pi-coding-agent--history-replay-gc-threshold)))
                (pi-coding-agent--finish-session-history-display)))
            (pi-coding-agent--finish-history-replay-job job t)))
      (quit
       (pi-coding-agent--finish-history-replay-job job nil)
       (signal 'quit nil))
      (error
       (pi-coding-agent--finish-history-replay-job job nil)
       (message "Pi: Failed to render session history - %s"
                (error-message-string err))))))

(defun pi-coding-agent--cancel-history-replay (&optional chat-buf)
  "Cancel the asynchronous history replay owned by CHAT-BUF."
  (let ((chat-buf (or chat-buf (pi-coding-agent--get-chat-buffer))))
    (when (buffer-live-p chat-buf)
      (with-current-buffer chat-buf
        (when pi-coding-agent--history-replay-job
          (pi-coding-agent--finish-history-replay-job
           pi-coding-agent--history-replay-job nil))))))

(defun pi-coding-agent--display-session-history-async
    (messages chat-buf completion &optional valid-p generation)
  "Display history MESSAGES incrementally in CHAT-BUF.
Call COMPLETION with non-nil after a complete replay, or nil after cancellation
or failure.  Optional VALID-P is checked before every slice.  GENERATION reuses
an existing history-load generation; otherwise this function creates one."
  (when (and chat-buf (buffer-live-p chat-buf))
    (with-current-buffer chat-buf
      (pi-coding-agent--cancel-history-replay chat-buf)
      (pi-coding-agent--progress-reset)
      (let* ((generation (or generation
                             (pi-coding-agent--invalidate-history-loads)))
             (progress-display pi-coding-agent--output-progress-display)
             (tool-display pi-coding-agent--tool-activity-display)
             (table-rendering pi-coding-agent-table-rendering)
             (stable-viewport
              pi-coding-agent-history-replay-stable-viewport)
             (render-buffer
              (if stable-viewport
                  (generate-new-buffer " *pi-history-replay*")
                chat-buf))
             (job
              (pi-coding-agent--make-history-replay-job
               :buffer render-buffer
               :target-buffer chat-buf
               :stable-viewport stable-viewport
               :messages (if (vectorp messages) messages [])
               :results (pi-coding-agent--build-tool-result-index messages)
               :index 0
               :previous-role nil
               :generation generation
               :validator valid-p
               :completion completion)))
        (when stable-viewport
          (with-current-buffer render-buffer
            (pi-coding-agent-chat-mode)
            (setq-local pi-coding-agent--output-progress-display progress-display
                        pi-coding-agent--tool-activity-display tool-display
                        pi-coding-agent-table-rendering table-rendering)))
        (with-current-buffer render-buffer
          (let ((inhibit-read-only t))
            (pi-coding-agent--prepare-session-history-display messages)))
        (setq pi-coding-agent--history-replay-job job)
        (setf (pi-coding-agent--history-replay-job-timer job)
              (run-at-time
               0 nil #'pi-coding-agent--run-history-replay-slice job))
        job))))

(provide 'pi-coding-agent-render)

;;; pi-coding-agent-render.el ends here

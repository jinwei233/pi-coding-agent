;;; pi-coding-agent-table.el --- Responsive chat table rendering -*- lexical-binding: t; -*-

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

;; Responsive markdown pipe table rendering for pi-coding-agent chat buffers.
;;
;; Detects pipe tables via tree-sitter, wraps them to the window width via
;; `markdown-table-wrap', and renders the wrapped output as per-line display
;; overlays by default.  The optional buffer-text backend stores raw Markdown
;; in metadata and writes real selectable characters, reflowing visible tables
;; outside redisplay.  Session data always remains canonical.
;;
;; Key entry points for the render module:
;; - `pi-coding-agent--decorate-tables-in-region' — stable path
;; - `pi-coding-agent--maybe-decorate-streaming-table' — streaming path
;; - `pi-coding-agent--maybe-refresh-hot-tail-tables' — resize path
;; - `pi-coding-agent--jit-decorate-tables' — lazy scroll-into-view path
;;
;; Depends on `pi-coding-agent-ui' for visible-text extraction and
;; scroll preservation, and on `markdown-table-wrap' for the wrapping engine.

;;; Code:

(require 'pi-coding-agent-ui)
(require 'cl-lib)
(require 'markdown-table-wrap)

(defvar pi-coding-agent--assistant-projection-mode)
(defvar pi-coding-agent--assistant-text-start-marker)
(declare-function pi-coding-agent--semantic-link-url-at-point "pi-coding-agent-render")

;; Persistent fontification buffer for visible-string extraction.  Global
;; (not buffer-local) because Emacs is single-threaded: the erase-insert-
;; fontify sequence always completes within one event cycle, so concurrent
;; chat sessions cannot race.
(defvar pi-coding-agent--visible-string-buffer nil)

;;;; User Options

(defcustom pi-coding-agent-table-cell-render-function nil
  "Function to render a table cell for display, or nil for the default.
When non-nil, called with the raw cell string (after pipe-splitting) and
must return a propertized display string (delimiters may be folded,
faces applied).  When nil, cells are rendered via
`pi-coding-agent--markdown-visible-string' (markdown fontification).
This lets an external table styler plug in WITHOUT pi depending on it —
pi only calls whatever function the user sets here."
  :type '(choice (const :tag "Default (markdown fontification)" nil)
                 (function :tag "Custom cell render function"))
  :group 'pi-coding-agent)

;;;; Buffer-Local State

(defvar-local pi-coding-agent--last-table-display-width nil
  "Last visible chat width used for display-only table wrapping.")

(defvar-local pi-coding-agent--table-decoration-pending nil
  "Non-nil when table decoration was skipped because the buffer was hidden.
Set by streaming and message-completion paths when the chat buffer has
no visible window.  Cleared by the hot-tail refresh hook when the
buffer becomes visible again.")

(defvar-local pi-coding-agent--visible-string-cache
  nil
  "Session-level cache for `pi-coding-agent--markdown-visible-string'.
Maps markdown cell text to its visible rendering.  The mapping is purely
functional (input text → stripped text), so entries never go stale.
Survives across tables and resize operations, eliminating redundant
fontification when the same cell content reappears at different widths.")

(defvar-local pi-coding-agent--table-pixel-safety-cache nil
  "Cache of final table pixel-safety decisions for this chat buffer.")

(defconst pi-coding-agent--table-emoji-presentation-map
  `((#x1f6e0 . ,(string #x1f6e0 #xfe0f))
    (#x2699 . ,(string #x2699 #xfe0f))
    (#x26a0 . ,(string #x26a0 #xfe0f)))
  "Verified same-base VS16 projections for display-only table cells.
Keys are text-default Emoji code points whose bare glyph is unsafe in the
supported GUI font stack.  Values preserve the base code point and append one
variation selector.  This map is intentionally small and table-local.")

;;;; Visibility and Width

(defun pi-coding-agent--chat-display-window ()
  "Return a visible window showing the current chat buffer.
Prefer a window on the selected frame, then fall back to any
visible frame."
  (or (get-buffer-window (current-buffer) nil)
      (get-buffer-window (current-buffer) 'visible)))

(defun pi-coding-agent--chat-buffer-hidden-p ()
  "Return non-nil when the current chat buffer has no visible window.
Returns nil in batch mode so unit tests that use windowless temp
buffers are not affected by the visibility guard."
  (and (not noninteractive)
       (null (pi-coding-agent--chat-display-window))))

(defun pi-coding-agent--chat-window-width ()
  "Return usable character columns for the chat window, or nil if hidden.
Excludes columns reserved by fringes such as line-number display."
  (when-let* ((window (pi-coding-agent--chat-display-window)))
    (window-max-chars-per-line window)))

(defun pi-coding-agent--chat-display-width ()
  "Return the usable character width of the chat window, or 80 if hidden."
  (or (when (eq pi-coding-agent-table-rendering 'buffer-text)
        ;; Real text has one layout per buffer: use the smallest visible
        ;; window to avoid alternating widths when focus moves between them.
        (when-let* ((windows (get-buffer-window-list
                             (current-buffer) nil 'visible)))
          (apply #'min (mapcar #'window-max-chars-per-line windows))))
      (pi-coding-agent--chat-window-width) 80))

;;;; Hot-Tail Resize Refresh

(defun pi-coding-agent--refresh-hot-tail-tables (width)
  "Refresh display-only tables in the hot tail using WIDTH."
  (when (markerp pi-coding-agent--hot-tail-start)
    (pi-coding-agent--decorate-tables-in-region
     (marker-position pi-coding-agent--hot-tail-start)
     (point-max)
     width)))

(defun pi-coding-agent--maybe-refresh-hot-tail-tables ()
  "Refresh hot-tail tables after a visible chat-width change.
Also catches up on deferred decoration when the buffer becomes
visible after streaming while hidden."
  (if (eq pi-coding-agent-table-rendering 'buffer-text)
      (pi-coding-agent--schedule-text-tables)
    (when-let* ((width (pi-coding-agent--chat-window-width)))
    (when (or pi-coding-agent--table-decoration-pending
              (not (equal width pi-coding-agent--last-table-display-width)))
      (setq pi-coding-agent--table-decoration-pending nil)
      (setq pi-coding-agent--last-table-display-width width)
      (let ((gc-cons-threshold (max gc-cons-threshold (* 8 1024 1024))))
        ;; Known macOS NS limitation: shrinking a scrolled chat frame can move
        ;; the top visible line after overlay rewrapping.  Reproduce with
        ;; `pi-coding-agent-gui-test-table-resize-refreshes-hot-tail-only'.
        (pi-coding-agent--with-scroll-preservation
          (save-excursion
            (pi-coding-agent--refresh-hot-tail-tables width))))))))

;;;; Tree-Sitter Detection

;; Tell the Emacs 29 byte compiler about the Emacs 30 signature so
;; calls with the LANGUAGE argument don't trigger arity warnings.
;; Same pattern as md-ts-mode.
(declare-function treesit-parser-list "treesit.c"
  (&optional buffer language))

(defun pi-coding-agent--markdown-parser ()
  "Return the first markdown tree-sitter parser for the current buffer.
On Emacs 30+ this uses the LANGUAGE argument of `treesit-parser-list'.
On Emacs 29, which lacks that parameter, we filter manually."
  (if (>= emacs-major-version 30)
      (car (treesit-parser-list (current-buffer) 'markdown))
    (cl-find 'markdown (treesit-parser-list)
             :key #'treesit-parser-language)))

(defvar pi-coding-agent--treesit-table-query nil
  "Pre-compiled tree-sitter query for pipe_table nodes.")

(defvar pi-coding-agent--treesit-data-row-query nil
  "Pre-compiled tree-sitter query for pipe_table data rows.")

(defun pi-coding-agent--ensure-treesit-queries ()
  "Ensure tree-sitter table queries are compiled.
Compiles both queries once against the current buffer's markdown
language, avoiding the per-call sexp→compiled compilation overhead
that thrashes tree-sitter's single-entry query cache."
  (unless pi-coding-agent--treesit-table-query
    (let ((lang (treesit-parser-language
                 (pi-coding-agent--markdown-parser))))
      (setq pi-coding-agent--treesit-table-query
            (treesit-query-compile lang '((pipe_table) @table)))
      (setq pi-coding-agent--treesit-data-row-query
            (treesit-query-compile lang '((pipe_table (pipe_table_row) @row)))))))

(defun pi-coding-agent--treesit-table-regions (beg end)
  "Find pipe-table regions between BEG and END using tree-sitter.
Returns a list of (START . END) pairs for each `pipe_table' node
whose start position falls within the range."
  (let ((regions nil))
    (when-let* ((parser (pi-coding-agent--markdown-parser)))
      (pi-coding-agent--ensure-treesit-queries)
      (let ((captures (treesit-query-capture
                       (treesit-parser-root-node parser)
                       pi-coding-agent--treesit-table-query
                       beg end)))
        (dolist (cap captures)
          (when (eq (car cap) 'table)
            (let ((node (cdr cap)))
              (push (cons (treesit-node-start node)
                          (treesit-node-end node))
                    regions))))))
    (nreverse regions)))

(defun pi-coding-agent--remove-table-overlays (beg end)
  "Remove display-only table overlays in the region BEG..END."
  (dolist (ov (overlays-in beg end))
    (when (overlay-get ov 'pi-coding-agent-table-display)
      (delete-overlay ov))))

(defun pi-coding-agent--table-has-data-row-p (beg end)
  "Return non-nil if the pipe_table between BEG and END has data rows.
A table needs at least one `pipe_table_row' child to be worth
decorating (header + separator alone is not enough)."
  (when-let* ((parser (pi-coding-agent--markdown-parser)))
    (pi-coding-agent--ensure-treesit-queries)
    (let ((captures (treesit-query-capture
                     (treesit-parser-root-node parser)
                     pi-coding-agent--treesit-data-row-query
                     beg end)))
      (cl-some (lambda (cap) (eq (car cap) 'row)) captures))))

;;;; Streaming Decoration

(defun pi-coding-agent--maybe-decorate-streaming-table ()
  "Decorate the active streaming table if complete enough.
Called after a newline-containing delta or at `text_end'.  Only the
last table in the current message is touched; earlier tables retain
their existing overlays.  Skips decoration when the buffer has no
visible window; sets `pi-coding-agent--table-decoration-pending'
so the hot-tail refresh hook can catch up on visibility."
  (when (and pi-coding-agent--message-start-marker
             pi-coding-agent--streaming-marker
             ;; Canonical Markdown must stay intact while deltas append and
             ;; wrapper normalization can still replace the active block.
             (or (not (eq pi-coding-agent-table-rendering 'buffer-text))
                 (null pi-coding-agent--assistant-projection-mode)))
    (if (pi-coding-agent--chat-buffer-hidden-p)
        (setq pi-coding-agent--table-decoration-pending t)
      (let* ((start (marker-position pi-coding-agent--message-start-marker))
             (end (marker-position pi-coding-agent--streaming-marker))
             (regions (pi-coding-agent--treesit-table-regions start end)))
        (when-let* ((last-region (car (last regions))))
          (let ((width (pi-coding-agent--chat-display-width)))
            (setq pi-coding-agent--last-table-display-width width)
            (when (pi-coding-agent--table-has-data-row-p
                   (car last-region) (cdr last-region))
              (pi-coding-agent--remove-table-overlays
               (car last-region) (cdr last-region))
              (pi-coding-agent--decorate-table
               (car last-region) (cdr last-region) width))))))))

;;;; Row Helpers

(defun pi-coding-agent--table-spacer-line-p (line)
  "Return non-nil if LINE is a table spacer row (all cells whitespace)."
  (and (string-prefix-p "|" line)
       (string-blank-p (replace-regexp-in-string "|" "" line))))

(defun pi-coding-agent--table-separator-line-p (line)
  "Return non-nil if LINE is a table separator row."
  (and (string-match-p "-" line)
       (string-match-p "\\`|[-: |]+|?\\'" line)))

(defun pi-coding-agent--split-table-line-prefix (line)
  "Split table LINE into its container prefix and bare pipe-table text.
Returns (PREFIX . BARE), where PREFIX is everything before the first `|'."
  (if-let* ((pipe-index (string-match-p "|" line)))
      (cons (substring line 0 pipe-index)
            (substring line pipe-index))
    (cons "" line)))

(defun pi-coding-agent--split-table-row (line)
  "Split table LINE into cells, keeping pipes inside code spans literal.
This mirrors `markdown-table-wrap--split-table-row' for normal rows, but
does not treat `|' inside inline backtick code spans as column separators."
  (let* ((trimmed (string-trim line))
         (len (length trimmed))
         (pos 0)
         (code-run 0)
         (cells nil)
         (current nil))
    (while (< pos len)
      (let ((ch (aref trimmed pos)))
        (cond
         ((and (= ch ?|)
               (zerop code-run)
               (or (zerop pos)
                   (/= (aref trimmed (1- pos)) ?\\)))
          (push (string-trim (apply #'string (nreverse current))) cells)
          (setq current nil)
          (setq pos (1+ pos)))
         ((and (= ch ?`)
               (or (zerop pos)
                   (/= (aref trimmed (1- pos)) ?\\)))
          (let ((run-start pos))
            (while (and (< pos len)
                        (= (aref trimmed pos) ?`))
              (push ?` current)
              (setq pos (1+ pos)))
            (let ((run-len (- pos run-start)))
              (cond
               ((zerop code-run)
                (setq code-run run-len))
               ((= code-run run-len)
                (setq code-run 0))))))
         (t
          (push ch current)
          (setq pos (1+ pos))))))
    (push (string-trim (apply #'string (nreverse current))) cells)
    (setq cells (nreverse cells))
    (when (and cells (string-empty-p (car cells)))
      (setq cells (cdr cells)))
    (when (and cells (string-empty-p (car (last cells))))
      (setq cells (butlast cells)))
    cells))

;;;; Visible-String Extraction

(defun pi-coding-agent--visible-string-buffer ()
  "Return the persistent fontification buffer, creating it if needed."
  (unless (buffer-live-p pi-coding-agent--visible-string-buffer)
    (setq pi-coding-agent--visible-string-buffer
          (generate-new-buffer " *pi-visible-string*"))
    (with-current-buffer pi-coding-agent--visible-string-buffer
      (md-ts-mode)
      (setq-local md-ts-hide-markup t)
      (md-ts--set-hide-markup t)))
  pi-coding-agent--visible-string-buffer)

(defconst pi-coding-agent--markdown-inline-chars-re "[*_`~\\[]"
  "Regexp matching characters that can start markdown inline syntax.
Cells without any of these characters have identical visible rendering
and can skip the fontification buffer entirely.")

(defun pi-coding-agent--markdown-visible-string (markdown)
  "Return the visible chat-buffer rendering of MARKDOWN.
This hides markdown delimiters the same way `pi-coding-agent-chat-mode'
does, so wrapped table overlays match ordinary visible-copy semantics.
Uses a persistent fontification buffer to avoid per-call mode setup.
Cells with no inline syntax characters are returned as-is."
  (if (not (string-match-p pi-coding-agent--markdown-inline-chars-re markdown))
      markdown
    (with-current-buffer (pi-coding-agent--visible-string-buffer)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert markdown))
      ;; Guard against treesit-query-error or other font-lock failures
      ;; (e.g. md-ts-mode query incompatibility with tree-sitter 0.26+).
      ;; On failure, fall back to the raw markdown string, but still let
      ;; `debug-on-error' surface the original failure when requested.
      (condition-case-unless-debug nil
          (font-lock-ensure)
        (error nil))
      (when (and (fboundp 'pi-coding-agent--semantic-link-url-at-point)
                 (string-match-p "\\[" markdown))
        ;; Capture hidden link destinations before markup is removed.  The
        ;; resulting property survives cell wrapping and real-text insertion.
        (save-excursion
          (goto-char (point-min))
          (while (re-search-forward "\\[\\([^]\n]+\\)\\]" nil t)
            (let ((beg (match-beginning 1)) (end (match-end 1)))
              (goto-char beg)
              (when-let* ((url (pi-coding-agent--semantic-link-url-at-point)))
                (put-text-property beg end 'pi-coding-agent-table-url url))
              (goto-char end)))))
      (pi-coding-agent--visible-text (point-min) (point-max)))))

;;;; Cell Rendering

(defun pi-coding-agent--break-visible-technical-token (word width)
  "Break overlong visible WORD into WIDTH-sized readable fragments.
ASCII technical tokens prefer a break after URL/path/identifier punctuation.
Other text uses the wrapper's display-width-aware fallback.  Text properties
and canonical buffer content are preserved."
  (if (or (/= (length word) (string-bytes word))
          (<= (length word) width))
      (markdown-table-wrap--force-break-plain word width)
    (let ((start 0)
          (length (length word))
          fragments)
      (while (> (- length start) width)
        (let* ((limit (+ start width))
               (minimum (+ start (max 1 (/ width 2))))
               (break
                (cl-loop for position downfrom limit above minimum
                         when (memq (aref word (1- position))
                                    '(?/ ?. ?- ?_ ?: ?? ?& ?= ?#))
                         return position)))
          (setq break (or break limit))
          (push (substring word start break) fragments)
          (setq start break)))
      (when (< start length)
        (push (substring word start) fragments))
      (nreverse fragments))))

(defun pi-coding-agent--wrap-visible-table-cell (text width)
  "Wrap already-extracted visible TEXT to WIDTH without reparsing Markdown.
Visible cells no longer contain active Markdown delimiters, so punctuation such
as the opening bracket in `[ssoForwardProxy]' must remain attached to its
token.  Text properties are preserved by substring-based splitting."
  (if (or (<= width 0) (string-empty-p text))
      (list (or text ""))
    (let ((words (split-string text "[ \t]+" t))
          lines
          (current-line "")
          (current-width 0))
      (dolist (word words)
        (let ((word-width (markdown-table-wrap-visible-width word)))
          (cond
           ((> word-width width)
            (when (> current-width 0)
              (push current-line lines)
              (setq current-line ""
                    current-width 0))
            (dolist (fragment
                     (pi-coding-agent--break-visible-technical-token
                      word width))
              (unless (string-empty-p current-line)
                (push current-line lines))
              (setq current-line fragment
                    current-width
                    (markdown-table-wrap-visible-width fragment))))
           ((zerop current-width)
            (setq current-line word
                  current-width word-width))
           ((<= (+ current-width 1 word-width) width)
            (setq current-line (concat current-line " " word)
                  current-width (+ current-width 1 word-width)))
           (t
            (push current-line lines)
            (setq current-line word
                  current-width word-width)))))
      (when (> current-width 0)
        (push current-line lines))
      (or (nreverse lines) (list "")))))

(defun pi-coding-agent--render-table-row-lines (cells col-widths aligns)
  "Render table CELLS into display lines using COL-WIDTHS and ALIGNS.
When `pi-coding-agent-prettify-tables' is non-nil, emits Unicode
box-drawing verticals instead of markdown pipes."
  (let* ((num-cols (length col-widths))
         (padded (append cells (make-list (max 0 (- num-cols (length cells))) "")))
         (aligns (append aligns
                         (make-list (max 0 (- num-cols (length aligns))) nil)))
         (wrapped-cells
          (cl-mapcar (lambda (cell column-width)
                       (pi-coding-agent--wrap-visible-table-cell
                        (or cell "") column-width))
                     padded col-widths))
         (max-height (apply #'max (mapcar #'length wrapped-cells)))
         (pretty pi-coding-agent-prettify-tables)
         (delim-open  (if pretty "│ " "| "))
         (delim-mid   (if pretty " │ " " | "))
         (delim-close (if pretty " │" " |")))
    (cl-loop for line-index below max-height
             collect
             (let ((acc (list delim-open)))
               (cl-loop for cell-lines in wrapped-cells
                        for column-width in col-widths
                        for align in aligns
                        for first = t then nil
                        do
                        (unless first (push delim-mid acc))
                        (let* ((cell (or (nth line-index cell-lines) ""))
                               (empty (string-empty-p cell))
                               (pad (if empty
                                        column-width
                                      (max 0 (- column-width
                                                 (markdown-table-wrap-visible-width cell))))))
                          (cond
                           (empty
                            (push (make-string column-width ?\s) acc))
                           ((eq align 'right)
                            (push (make-string pad ?\s) acc)
                            (push cell acc))
                           ((eq align 'center)
                            (let ((left-pad (/ pad 2)))
                              (push (make-string left-pad ?\s) acc)
                              (push cell acc)
                              (push (make-string (- pad left-pad) ?\s) acc)))
                           (t
                            (push cell acc)
                            (push (make-string pad ?\s) acc)))))
               (push delim-close acc)
               (apply #'concat (nreverse acc))))))

(defun pi-coding-agent--render-table-separator-line (col-widths aligns)
  "Render the separator line for COL-WIDTHS and ALIGNS.
When `pi-coding-agent-prettify-tables' is non-nil, emits a box-drawing
rule (├─┼─┤) directly; otherwise emits standard markdown syntax."
  (let* ((num-cols (length col-widths))
         (aligns (append aligns
                         (make-list (max 0 (- num-cols (length aligns))) nil))))
    (if pi-coding-agent-prettify-tables
        (concat "├─" (mapconcat (lambda (w) (make-string w ?─))
                                col-widths "─┼─")
                "─┤")
      (let ((parts
             (cl-mapcar
              (lambda (column-width align)
                (if (zerop column-width)
                    ""
                  (let ((dashes (make-string column-width ?-)))
                    (pcase align
                      ('left
                       (if (>= column-width 2)
                           (concat ":" (substring dashes 1))
                         ":"))
                      ('right
                       (if (>= column-width 2)
                           (concat (substring dashes 1) ":")
                         ":"))
                      ('center
                       (if (>= column-width 3)
                           (concat ":" (substring dashes 2) ":")
                         (if (>= column-width 2) "::" ":")))
                      (_ dashes)))))
              col-widths aligns)))
        (concat "| " (mapconcat #'identity parts " | ") " |")))))

(defun pi-coding-agent--table-full-grid-p ()
  "Return non-nil when tables should render a full web-style cell grid.
Requires both `pi-coding-agent-prettify-tables' and
`pi-coding-agent-table-full-grid' to be enabled."
  (and pi-coding-agent-prettify-tables
       pi-coding-agent-table-full-grid))

(defun pi-coding-agent--render-table-grid-rule (col-widths position)
  "Render a horizontal box-drawing rule for COL-WIDTHS.
POSITION is one of `top', `middle', or `bottom', selecting the corner
and junction characters (┌┬┐ / ├┼┤ / └┴┘).  Each column contributes
`column-width' + 2 horizontal bars to match the one-space cell padding
used by `pi-coding-agent--render-table-row-lines'."
  (let ((left  (pcase position ('top "┌") ('bottom "└") (_ "├")))
        (mid   (pcase position ('top "┬") ('bottom "┴") (_ "┼")))
        (right (pcase position ('top "┐") ('bottom "┘") (_ "┤"))))
    (concat left
            (mapconcat (lambda (w) (make-string (+ w 2) ?─))
                       col-widths mid)
            right)))

(defun pi-coding-agent--table-alignments (separator-line)
  "Return column alignment symbols parsed from SEPARATOR-LINE."
  (mapcar (lambda (cell)
            (let ((trimmed (string-trim cell)))
              (cond
               ((and (string-prefix-p ":" trimmed)
                     (string-suffix-p ":" trimmed)) 'center)
               ((string-suffix-p ":" trimmed) 'right)
               ((string-prefix-p ":" trimmed) 'left)
               (t nil))))
          (pi-coding-agent--split-table-row (string-trim separator-line))))

;;;; Display Groups

(defun pi-coding-agent--normalize-table-display-cell (cell)
  "Return a display-only Emoji presentation copy of CELL.
Only entries in `pi-coding-agent--table-emoji-presentation-map' are changed,
and an existing VS16 is never duplicated.  Text properties on the base
character are copied to the inserted selector."
  (let ((index 0)
        (length (length cell))
        (changed nil)
        pieces)
    (while (< index length)
      (let* ((character (aref cell index))
             (replacement
              (alist-get character
                         pi-coding-agent--table-emoji-presentation-map)))
        (push (substring cell index (1+ index)) pieces)
        (when (and replacement
                   (or (= index (1- length))
                       (/= (aref cell (1+ index)) #xfe0f)))
          (let ((selector (substring replacement 1)))
            (set-text-properties
             0 (length selector) (text-properties-at index cell) selector)
            (push selector pieces)
            (setq changed t))))
      (setq index (1+ index)))
    (if changed
        (apply #'concat (nreverse pieces))
      cell)))

(defun pi-coding-agent--table-ascii-cells-p (headers rows)
  "Return non-nil when every visible cell in HEADERS and ROWS is ASCII."
  (cl-every
   (lambda (cell)
     (= (length cell) (string-bytes cell)))
   (append headers (apply #'append rows))))

(defun pi-coding-agent--table-cell-min-content-width
    (_raw-cell display-cell header-p)
  "Return atomic minimum width for DISPLAY-CELL.
Headers stay whole.  Data cells may wrap at whitespace, including whitespace
inside inline code, but never force-break an individual technical or otherwise
unbroken token."
  (if header-p
      (markdown-table-wrap-visible-width display-cell)
    (let ((minimum 0))
      (dolist (token (split-string display-cell "[[:space:]]+" t))
        (setq minimum
              (max minimum
                   (markdown-table-wrap-visible-width token))))
      minimum)))

(defun pi-coding-agent--table-column-minima
    (raw-headers raw-rows display-headers display-rows num-cols)
  "Return per-column atomic widths for raw and display table cells."
  (let ((minima (make-vector num-cols 0)))
    (cl-loop for raw in raw-headers
             for display in display-headers
             for column from 0 below num-cols
             do
             (aset minima column
                   (max (aref minima column)
                        (pi-coding-agent--table-cell-min-content-width
                         raw display t))))
    (cl-loop for raw-row in raw-rows
             for display-row in display-rows
             do
             (cl-loop for raw in raw-row
                      for display in display-row
                      for column from 0 below num-cols
                      do
                      (aset minima column
                            (max
                             (aref minima column)
                             (pi-coding-agent--table-cell-min-content-width
                              raw display nil)))))
    minima))

(defun pi-coding-agent--table-widths-with-minima
    (headers rows content-width num-cols minima)
  "Allocate table widths without going below MINIMA.
Return nil when CONTENT-WIDTH cannot hold all atomic minima and grid borders."
  (let* ((border-overhead (+ (* 3 num-cols) 1))
         (floors
          (vconcat
           (cl-loop for column below num-cols
                    collect (max 1 (aref minima column)))))
         (minimum-total
          (+ border-overhead
             (cl-loop for value across floors sum value))))
    (when (<= minimum-total content-width)
      (let* ((widths
              (vconcat
               (markdown-table-wrap-compute-widths
                headers rows content-width num-cols)))
             (deficits
              (cl-loop for column below num-cols
                       sum (max 0 (- (aref floors column)
                                     (aref widths column))))))
        ;; Waterfill optimizes balance but does not know Pi's atomic-token
        ;; floors.  Move its existing budget from columns with slack.
        (dotimes (column num-cols)
          (let ((needed (- (aref floors column) (aref widths column))))
            (while (> needed 0)
              (let ((donor nil)
                    (largest-slack 0))
                (dotimes (candidate num-cols)
                  (let ((slack (- (aref widths candidate)
                                  (aref floors candidate))))
                    (when (> slack largest-slack)
                      (setq donor candidate
                            largest-slack slack))))
                (unless donor
                  (setq needed 0
                        deficits 1))
                (when donor
                  (let ((moved (min needed largest-slack)))
                    (aset widths donor (- (aref widths donor) moved))
                    (aset widths column (+ (aref widths column) moved))
                    (setq needed (- needed moved)
                          deficits (- deficits moved))))))))
        (when (zerop deficits)
          (append widths nil))))))

(defun pi-coding-agent--stacked-table-rule (width position)
  "Return a WIDTH-column stacked-table rule at POSITION."
  (concat (pcase position ('top "┌") ('bottom "└") (_ "├"))
          (make-string (max 0 (- width 2)) ?─)
          (pcase position ('top "┐") ('bottom "┘") (_ "┤"))))

(defun pi-coding-agent--stacked-table-content-line (text inner-width)
  "Frame TEXT in a stacked table with INNER-WIDTH content columns."
  (let ((padding
         (max 0 (- inner-width
                   (markdown-table-wrap-visible-width text)))))
    (concat "│ " text (make-string padding ?\s) " │")))

(defun pi-coding-agent--stacked-table-groups
    (headers rows width num-cols _minima)
  "Return narrow responsive display groups, or nil when unsafe.
This layout needs at least two columns.  Each raw data row becomes a framed
row title plus labeled field lines, preserving the raw-line mapping.  The body
is column-agnostic, so wide comparison tables that cannot fit a grid still
stack instead of falling through to raw pipes."
  (let ((inner-width (- width 4)))
    (when (and pi-coding-agent-prettify-tables
               (>= num-cols 2)
               (>= inner-width 16))
      (let* ((padded-headers
              (append headers
                      (make-list (max 0 (- num-cols (length headers))) "")))
             (title-column-p
              (string-empty-p (or (car padded-headers) "")))
             (legend
              (mapconcat
               #'identity
               (seq-filter
                (lambda (header) (not (string-empty-p header)))
                padded-headers)
               " / "))
             (legend-lines
              (pi-coding-agent--wrap-visible-table-cell legend inner-width))
             (header-group
              (cons
               (pi-coding-agent--stacked-table-rule width 'top)
               (mapcar
                (lambda (line)
                  (pi-coding-agent--stacked-table-content-line
                   line inner-width))
                legend-lines)))
             (separator-group
              (list (pi-coding-agent--stacked-table-rule width 'middle)))
             (last-index (1- (length rows)))
             (data-groups
              (cl-loop
               for row in rows
               for row-index from 0
               collect
               (let ((cells
                      (append row
                              (make-list
                               (max 0 (- num-cols (length row))) "")))
                     lines)
                 (dotimes (column num-cols)
                   (let ((header (nth column padded-headers))
                         (cell (nth column cells)))
                     (when (or (not (string-empty-p cell))
                               (not (string-empty-p header)))
                       (let ((entry
                              (if (and title-column-p (zerop column))
                                  cell
                                (concat header
                                        (if (string-empty-p cell) ":" ": ")
                                        cell))))
                         (setq lines
                               (append
                                lines
                                (mapcar
                                 (lambda (line)
                                   (pi-coding-agent--stacked-table-content-line
                                    line inner-width))
                                 (pi-coding-agent--wrap-visible-table-cell
                                  entry inner-width))))))))
                 (append
                  lines
                  (list
                   (pi-coding-agent--stacked-table-rule
                    width
                    (if (= row-index last-index) 'bottom 'middle))))))))
        (append (list header-group separator-group) data-groups)))))

(defun pi-coding-agent--table-display-projection (raw-lines width)
  "Return the display projection plist for RAW-LINES at WIDTH.
The plist contains `:groups', `:normalized-p', and `:ascii-cells-p'.  Nil means
the table cannot preserve its atomic min-content widths and must stay raw."
  (let* ((no-prefix (cl-every (lambda (l) (and (> (length l) 0)
                                               (= (aref l 0) ?|)))
                              raw-lines))
         (parts (unless no-prefix
                  (mapcar #'pi-coding-agent--split-table-line-prefix raw-lines)))
         (prefixes (unless no-prefix (mapcar #'car parts)))
         (bare-lines (if no-prefix raw-lines (mapcar #'cdr parts)))
         (prefix-width (if no-prefix 0
                         (apply #'max 0 (mapcar #'string-width prefixes)))))
    (when (>= (length bare-lines) 2)
      (let* ((headers (pi-coding-agent--split-table-row
                       (string-trim (car bare-lines))))
             (aligns (pi-coding-agent--table-alignments (cadr bare-lines)))
             (rows (mapcar (lambda (line)
                             (pi-coding-agent--split-table-row
                              (string-trim line)))
                           (nthcdr 2 bare-lines)))
             (visible-cache
              (or pi-coding-agent--visible-string-cache
                  (setq pi-coding-agent--visible-string-cache
                        (make-hash-table :test 'equal :size 256))))
             (display-cell
              (lambda (cell)
                (or (gethash cell visible-cache)
                    (puthash cell
                             (if pi-coding-agent-table-cell-render-function
                                 (funcall pi-coding-agent-table-cell-render-function cell)
                               (pi-coding-agent--markdown-visible-string cell))
                             visible-cache))))
             (visible-headers (mapcar display-cell headers))
             (visible-rows
              (mapcar (lambda (row)
                        (mapcar display-cell row))
                      rows))
             (display-headers
              (mapcar #'pi-coding-agent--normalize-table-display-cell
                      visible-headers))
             (display-rows
              (mapcar
               (lambda (row)
                 (mapcar #'pi-coding-agent--normalize-table-display-cell row))
               visible-rows))
             (normalized-p
              (or (cl-some #'identity
                           (cl-mapcar
                            (lambda (before after)
                              (not (string= before after)))
                            visible-headers display-headers))
                  (cl-some
                   #'identity
                   (cl-mapcar
                    (lambda (before-row after-row)
                      (cl-some
                       #'identity
                       (cl-mapcar
                        (lambda (before after)
                          (not (string= before after)))
                        before-row after-row)))
                    visible-rows display-rows))))
             (num-cols (max (length display-headers)
                            (length aligns)
                            (if display-rows
                                (apply #'max (mapcar #'length display-rows))
                              0)))
             (content-width (max 1 (- width prefix-width)))
             (minima
              (pi-coding-agent--table-column-minima
               headers rows display-headers display-rows num-cols))
             (col-widths
              (pi-coding-agent--table-widths-with-minima
               display-headers display-rows content-width num-cols minima))
             (header-lines
              (and col-widths
                   (pi-coding-agent--render-table-row-lines
                    display-headers col-widths aligns)))
             (separator-line
              (and col-widths
                   (pi-coding-agent--render-table-separator-line
                    col-widths aligns)))
             (row-groups
              (and col-widths
                   (mapcar (lambda (row)
                             (pi-coding-agent--render-table-row-lines
                              row col-widths aligns))
                           display-rows)))
             ;; Full web-style grid: weave border rules into the existing
             ;; per-raw-line groups so the group↔raw-line 1:1 invariant that
             ;; `pi-coding-agent--decorate-table' relies on is preserved.
             ;; The top border joins the header group, an inter-row rule
             ;; prefixes every data group after the first, and the bottom
             ;; border joins the last group (or the separator group when the
             ;; table has no data rows).
             (full-grid (pi-coding-agent--table-full-grid-p))
             (has-data (consp row-groups))
             (header-group
              (and col-widths
                   (if full-grid
                       (cons
                        (pi-coding-agent--render-table-grid-rule col-widths 'top)
                        header-lines)
                     header-lines)))
             (sep-group
              (and col-widths
                   (if (and full-grid (not has-data))
                       (list
                        separator-line
                        (pi-coding-agent--render-table-grid-rule
                         col-widths 'bottom))
                     (list separator-line))))
             (data-groups
              (and
               col-widths
               (if (and full-grid has-data)
                   (let ((mid-rule (pi-coding-agent--render-table-grid-rule
                                    col-widths 'middle))
                         (bottom (pi-coding-agent--render-table-grid-rule
                                  col-widths 'bottom))
                         (last-index (1- (length row-groups))))
                     (cl-loop for group in row-groups
                              for i from 0
                              collect
                              (append (when (> i 0) (list mid-rule))
                                      group
                                      (when (= i last-index) (list bottom)))))
                 row-groups))))
        (let* ((layout (if col-widths 'grid 'stacked))
               (groups
                (if col-widths
                    (append (list header-group)
                            (list sep-group)
                            data-groups)
                  (pi-coding-agent--stacked-table-groups
                   display-headers display-rows
                   content-width num-cols minima))))
          (when groups
            (list
             :groups
             (if no-prefix
                 groups
               (cl-mapcar
                (lambda (prefix group)
                  (mapcar (lambda (line) (concat prefix line)) group))
                prefixes groups))
             :layout layout
             :normalized-p normalized-p
             :ascii-cells-p
             (pi-coding-agent--table-ascii-cells-p
              display-headers display-rows))))))))

(defun pi-coding-agent--table-display-groups (raw-lines width)
  "Return prefix-aware display groups for RAW-LINES at WIDTH.
Each result element corresponds to one raw source line.  Return nil when the
available width cannot preserve atomic technical tokens."
  (plist-get
   (pi-coding-agent--table-display-projection raw-lines width)
   :groups))

;;;; Line Mapping

(defun pi-coding-agent--table-line-mapping (raw-lines wrapped-lines)
  "Map RAW-LINES to groups of WRAPPED-LINES for per-line display.
Returns a list of string lists.  Element i contains the wrapped
display lines for raw line i, or nil if no separator was found.

The mapping uses the separator row as an anchor:
  - Lines before the separator belong to the header (raw line 0).
  - The separator itself belongs to raw line 1.
  - Data lines after the separator are partitioned by spacer rows
    (all-whitespace-cell rows inserted by `markdown-table-wrap'
    between logical data rows when wrapping occurs).
This intentionally depends on `markdown-table-wrap''s current wrapped
output shape; the regression tests in `pi-coding-agent-table-test.el'
guard that contract until upstream offers a stable structured mapping API."
  (when-let* ((sep-idx (cl-position-if
                         #'pi-coding-agent--table-separator-line-p
                         wrapped-lines)))
    (let* ((header-group (seq-subseq wrapped-lines 0 sep-idx))
           (sep-line (nth sep-idx wrapped-lines))
           (data-wrapped (seq-subseq wrapped-lines (1+ sep-idx)))
           ;; Raw table: 1 header line + 1 separator line + N data lines
           (n-data (- (length raw-lines) 2))
           (data-groups
            (cond
             ((= n-data 0) nil)
             ((= n-data 1) (list data-wrapped))
             (t
              ;; Split by spacer rows; spacers themselves are excluded.
              (let ((groups nil) (current nil))
                (dolist (line data-wrapped)
                  (if (pi-coding-agent--table-spacer-line-p line)
                      (when current
                        (push (nreverse current) groups)
                        (setq current nil))
                    (push line current)))
                (when current
                  (push (nreverse current) groups))
                (let ((result (nreverse groups)))
                  (if (= (length result) n-data)
                      result
                    ;; No spacers found → 1:1 mapping (table fits in width)
                    (mapcar #'list data-wrapped))))))))
      (append (list header-group)
              (list (list sep-line))
              data-groups))))

;;;; Font Neutralization

(defconst pi-coding-agent--visual-face-attrs
  '(:foreground :background :weight :slant :underline
    :overline :strike-through :box :inverse-video)
  "Face attributes preserved in table display strings.
Font-identity attributes (:family, :foundry, :width, :height) are
excluded so table columns align regardless of the theme's font choices.")

(defun pi-coding-agent--face-visual-attr (face-val attr)
  "Return effective ATTR from FACE-VAL, following inheritance.
FACE-VAL may be a face name, an anonymous attribute plist, or a list
mixing both forms.  Returns `unspecified' when the attribute is unset."
  (cond
   ((null face-val) 'unspecified)
   ((symbolp face-val)
    (if (facep face-val)
        (face-attribute face-val attr nil t)
      'unspecified))
   ((and (consp face-val) (keywordp (car face-val)))
    (or (plist-get face-val attr) 'unspecified))
   ((listp face-val)
    (cl-loop for f in face-val
             for v = (pi-coding-agent--face-visual-attr f attr)
             unless (eq v 'unspecified) return v
             finally return 'unspecified))
   (t 'unspecified)))

(defun pi-coding-agent--visual-face-spec (face-val)
  "Resolve FACE-VAL to an anonymous plist with only visual attributes.
Returns nil when the face contributes no visual attributes."
  (let (spec)
    (dolist (attr pi-coding-agent--visual-face-attrs)
      (let ((val (pi-coding-agent--face-visual-attr face-val attr)))
        (unless (eq val 'unspecified)
          (setq spec (plist-put spec attr val)))))
    spec))

(defun pi-coding-agent--neutralize-fonts (str)
  "Return copy of STR with font-identity face attributes removed.
Walks each `face' span, resolves the effective visual attributes
\(foreground, weight, slant, etc.), and replaces the face with an
anonymous spec.  Font-identity attributes (:family, :foundry, :width,
:height) are omitted so the buffer's default font governs rendering.
This prevents column misalignment in GUI Emacs when inline markdown
faces like `md-ts-code' inherit from `fixed-pitch'."
  (let ((result (copy-sequence str))
        (pos 0)
        (len (length str)))
    (while (< pos len)
      (let* ((next (next-single-property-change pos 'face result len))
             (face-val (get-text-property pos 'face result)))
        (when face-val
          (let ((spec (pi-coding-agent--visual-face-spec face-val)))
            (if spec
                (put-text-property pos next 'face spec result)
              (remove-text-properties pos next '(face nil) result))))
        (setq pos next)))
    result))

;;;; Pixel Safety

(defun pi-coding-agent--table-neutralize-groups (groups)
  "Return GROUPS with every final display line font-neutralized once."
  (mapcar
   (lambda (group)
     (mapcar #'pi-coding-agent--neutralize-fonts group))
   groups))

(defun pi-coding-agent--table-string-face-signature (string)
  "Return the face-span signature of STRING for pixel-cache keys."
  (let ((position 0)
        (length (length string))
        signature)
    (while (< position length)
      (let ((next (next-single-property-change
                   position 'face string length)))
        (push (list position next
                    (get-text-property position 'face string))
              signature)
        (setq position next)))
    (nreverse signature)))

(defun pi-coding-agent--table-pixel-width-in-window (string window)
  "Return pixel width of STRING in the display context of WINDOW."
  (with-selected-window window
    (string-pixel-width string)))

(defun pi-coding-agent--table-display-context (window cell-width)
  "Return a cache signature for WINDOW with ASCII CELL-WIDTH."
  (let ((frame (window-frame window)))
    (list window
          frame
          (current-buffer)
          (window-body-width window)
          (frame-parameter frame 'font)
          (face-attribute 'default :family frame t)
          (face-attribute 'default :height frame t)
          (face-attribute 'default :weight frame t)
          (face-attribute 'fixed-pitch :family frame t)
          (face-attribute 'fixed-pitch :height frame t)
          (copy-tree face-remapping-alist)
          (and (boundp 'text-scale-mode-amount)
               text-scale-mode-amount)
          cell-width)))

(defun pi-coding-agent--table-line-pixel-safe-p (line window cell-width)
  "Return non-nil when LINE and every vertical boundary are safe in WINDOW."
  (let ((safe t)
        (position 0)
        (length (length line)))
    (while (and safe (< position length))
      (when (memq (aref line position) '(?│ ?|))
        (let* ((prefix (substring line 0 (1+ position)))
               (expected
                (* cell-width
                   (markdown-table-wrap-visible-width prefix)))
               (actual
                (pi-coding-agent--table-pixel-width-in-window
                 prefix window)))
          (setq safe (and (numberp actual) (= actual expected)))))
      (setq position (1+ position)))
    (when safe
      (let ((actual
             (pi-coding-agent--table-pixel-width-in-window line window))
            (expected
             (* cell-width
                (markdown-table-wrap-visible-width line))))
        (setq safe (and (numberp actual) (= actual expected)))))
    safe))

(defun pi-coding-agent--table-groups-pixel-safe-p (groups window)
  "Return non-nil when final GROUPS satisfy the cell grid in WINDOW.
The result is cached per chat buffer by final content, face spans, and the
complete target display context."
  (let* ((cell-width
          (pi-coding-agent--table-pixel-width-in-window "M" window))
         (context
          (and (numberp cell-width)
               (pi-coding-agent--table-display-context window cell-width)))
         (face-signature
          (mapcar
           (lambda (group)
             (mapcar #'pi-coding-agent--table-string-face-signature group))
           groups))
         (key (and context (list groups face-signature context)))
         (cache
          (or pi-coding-agent--table-pixel-safety-cache
              (setq pi-coding-agent--table-pixel-safety-cache
                    (make-hash-table :test 'equal :size 32))))
         (missing (make-symbol "missing"))
         (cached (if key (gethash key cache missing) missing)))
    (if (not (eq cached missing))
        cached
      (let ((safe
             (and context
                  (cl-every
                   (lambda (group)
                     (cl-every
                      (lambda (line)
                        (pi-coding-agent--table-line-pixel-safe-p
                         line window cell-width))
                      group))
                   groups))))
        (when key
          (when (> (hash-table-count cache) 128)
            (clrhash cache))
          (puthash key safe cache))
        safe))))

(defun pi-coding-agent--table-display-safe-p (groups ascii-cells-p)
  "Return non-nil when GROUPS are safe to install as display overlays.
ASCII cell content needs no GUI probe.  Batch and terminal sessions preserve
their existing structural rendering without invoking pixel APIs.  Interactive
graphical sessions fail closed when no live target window is available."
  (or ascii-cells-p
      noninteractive
      (not (display-graphic-p))
      (when-let* ((window (pi-coding-agent--chat-display-window)))
        (pi-coding-agent--table-groups-pixel-safe-p groups window))))

;;;; Selectable Text Projection

(defvar-local pi-coding-agent--text-table-timer nil
  "Coalesced visible-table reflow timer, never a redisplay-time mutation.")

(defvar-local pi-coding-agent--text-table-refreshing nil
  "Non-nil during the selectable table reflow pass.")

(defun pi-coding-agent--text-table-overlays (beg end)
  "Return selectable table metadata overlapping BEG..END."
  (cl-remove-if-not
   (lambda (ov) (overlay-get ov 'pi-coding-agent-table-text))
   (overlays-in beg end)))

(defun pi-coding-agent--text-table-string (raw width)
  "Project RAW Markdown to real characters at WIDTH, or return RAW."
  (if (or (> (string-bytes raw) 32768)
          (> (cl-count ?\n raw) 256))
      ;; A single giant table is not an interactive work bound.  Preserve its
      ;; selectable Markdown rather than blocking focus on a full grid pass.
      raw
    (let* ((trimmed (string-trim-right raw "\n+"))
         (trailing (substring raw (length trimmed)))
         (projection (pi-coding-agent--table-display-projection
                      (split-string trimmed "\n") width))
         (groups (and projection
                      (pi-coding-agent--table-neutralize-groups
                       (plist-get projection :groups)))))
    (if (and groups
             (pi-coding-agent--table-display-safe-p
              groups (plist-get projection :ascii-cells-p)))
        (let ((text (concat (mapconcat (lambda (group)
                                        (mapconcat #'identity group "\n"))
                                      groups "\n") trailing)))
          (if (or (> (string-bytes text) 65536)
                  (> (cl-count ?\n text) 512))
              raw
            text))
      raw))))

(defun pi-coding-agent--text-table-find-token (token text cursor)
  "Find whole TOKEN in TEXT after CURSOR, ignoring substring collisions."
  (let ((separators (string-to-list " \t\n│┼─┌┐└┘├┤|")) found)
    (catch 'found
      (while (setq found (string-search token text cursor))
        (let ((end (+ found (length token))))
          (when (and (or (= found 0) (memq (aref text (1- found)) separators))
                     (or (= end (length text)) (memq (aref text end) separators)))
            (throw 'found found))
          (setq cursor end)))
      nil)))

(defun pi-coding-agent--text-table-map-position (position beg old text)
  "Map POSITION in OLD table at BEG to a token occurrence in new TEXT.
Real-text reflow restores reading anchors after bounded delete/insert."
  (let* ((index (- position beg))
         (start index) (end index)
         (separators " \t\n│┼─┌┐└┘├┤|")
         (new (substring-no-properties text)))
    (while (and (> start 0)
                (not (memq (aref old (1- start)) (string-to-list separators))))
      (setq start (1- start)))
    (while (and (< end (length old))
                (not (memq (aref old end) (string-to-list separators))))
      (setq end (1+ end)))
    (let* ((token (substring old start end))
           (offset (- index start))
           (ordinal 0) (cursor 0) found)
      (unless (string-empty-p token)
        (while (and (<= cursor start)
                    (setq found (pi-coding-agent--text-table-find-token token old cursor))
                    (<= found start))
          (cl-incf ordinal)
          (setq cursor (+ found (length token))))
        (setq cursor 0 found nil)
        (dotimes (_ ordinal)
          (setq found (pi-coding-agent--text-table-find-token token new cursor))
          (when found (setq cursor (+ found (length token))))))
      (+ beg (if found (+ found offset)
               (min (length new)
                    (round (* (/ (float index) (max 1 (length old)))
                              (length new)))))))))

(defun pi-coding-agent--text-table-reflow (ov width &optional raw-p)
  "Reflow table metadata OV at WIDTH, revealing Markdown when RAW-P.
Cache the last two layouts (normal/focus); skip unchanged text entirely.
Replace only this table without diffing the transcript."
  (let* ((raw (overlay-get ov 'pi-coding-agent-table-source))
         (key (list width raw-p pi-coding-agent-prettify-tables
                    pi-coding-agent-table-full-grid
                    pi-coding-agent-table-cell-render-function
                    (frame-parameter nil 'font)
                    face-remapping-alist
                    (and (boundp 'text-scale-mode-amount)
                         text-scale-mode-amount)))
         (cache (overlay-get ov 'pi-coding-agent-table-layouts))
         (text (or (cdr (assoc key cache))
                   (if raw-p raw
                     (pi-coding-agent--text-table-string raw width))))
         (beg (overlay-start ov))
         (end (overlay-end ov)))
    (unless (assoc key cache)
      (overlay-put ov 'pi-coding-agent-table-layouts
                   (seq-take (cons (cons key text) cache) 2)))
    (unless (or (equal key (overlay-get ov 'pi-coding-agent-table-layout-key))
                (equal (buffer-substring-no-properties beg end)
                       (substring-no-properties text)))
      (let ((inhibit-read-only t)
            (buffer-undo-list t))
        (pi-coding-agent--with-viewport-transaction
          ;; Preserve reading markers explicitly without diff latency.
          (let* ((old (buffer-substring-no-properties beg end))
                 (markers
                  (delete-dups
                   (cons (mark-marker)
                         (cl-loop for state in pi-coding-agent--viewport-state-registry
                                  when (eq (pi-coding-agent--viewport-state-chat state)
                                           (current-buffer))
                                  append
                                  (list (pi-coding-agent--viewport-state-point-marker state)
                                        (pi-coding-agent--viewport-state-start-marker state))))))
                 (anchors
                  (delq nil (mapcar
                             (lambda (marker)
                               (when (and (markerp marker)
                                          (eq (marker-buffer marker) (current-buffer))
                                          (< beg (marker-position marker) end))
                                 (cons marker (marker-position marker))))
                             markers))))
            (overlay-put ov 'evaporate nil)
            (unwind-protect
                (progn
                  ;; Even a 10ms diff budget costs 50-70ms in native GUI Emacs.
                  ;; Skip diffing altogether; restore token anchors explicitly.
                  (replace-region-contents beg end text 0)
                  (move-overlay ov beg (+ beg (length text)))
                  (dolist (anchor anchors)
                    (set-marker (car anchor)
                                (pi-coding-agent--text-table-map-position
                                 (cdr anchor) beg old text))))
              (overlay-put ov 'evaporate t)))
          ;; Restored token markers preserve reading positions in the table.
          ;; Register the net length change at its old end, not a deletion of
          ;; every cell (which would force readers back to the top border).
          (pi-coding-agent--viewport-register-replacement
           end end (- (length text) (- end beg))))))
    (overlay-put ov 'pi-coding-agent-table-layout-key key)
    (overlay-put ov 'pi-coding-agent-table-rendered text)
    (with-silent-modifications
      ;; Generated text already has its final inline colors.  Do not send a
      ;; huge grid paragraph back through Markdown's lazy fontification.
      (put-text-property (overlay-start ov) (overlay-end ov) 'fontified t))
    (unless (equal key (overlay-get ov 'pi-coding-agent-table-faced-key))
      (pi-coding-agent--restore-text-table-faces ov)
      (overlay-put ov 'pi-coding-agent-table-faced-key key))))

(defun pi-coding-agent--restore-text-table-faces (ov &optional start finish)
  "Restore table OV's colors within START..FINISH, without display text."
  (let ((text (overlay-get ov 'pi-coding-agent-table-rendered))
        (beg (overlay-start ov))
        (position (max 0 (- (or start (overlay-start ov)) (overlay-start ov))))
        (limit (min (- (overlay-end ov) (overlay-start ov))
                    (- (or finish (overlay-end ov)) (overlay-start ov))))
        (inhibit-read-only t))
    (when (and text (= (length text) (- (overlay-end ov) beg)))
      (with-silent-modifications
        (remove-text-properties
         (+ beg position) (+ beg limit) '(display nil invisible nil)))
      (while (< position limit)
        (let ((next (next-single-property-change
                     position 'face text limit)))
          (with-silent-modifications
            (put-text-property (+ beg position) (+ beg next) 'face
                               (or (get-text-property position 'face text)
                                   'default)))
          (setq position next)))
      (setq position (max 0 (- (or start beg) beg)))
      (while (< position limit)
        (let ((next (next-single-property-change
                     position 'pi-coding-agent-table-url text limit)))
          (with-silent-modifications
            (put-text-property
             (+ beg position) (+ beg next) 'pi-coding-agent-table-url
             (get-text-property position 'pi-coding-agent-table-url text)))
          (setq position next))))))

(defun pi-coding-agent--decorate-table (beg end width)
  "Render table BEG..END at WIDTH using the selected rendering backend."
  (if (not (eq pi-coding-agent-table-rendering 'buffer-text))
      (pi-coding-agent--decorate-table-overlay beg end width)
    (let* ((beg (save-excursion (goto-char beg) (line-beginning-position)))
           (ov (or (car (pi-coding-agent--text-table-overlays beg end))
                   (let ((metadata (make-overlay beg end nil nil nil)))
                     (overlay-put metadata 'pi-coding-agent-table-text t)
                     (overlay-put metadata 'pi-coding-agent-table-source
                                  (buffer-substring-no-properties beg end))
                     (overlay-put metadata 'evaporate t)
                     metadata))))
      (pi-coding-agent--remove-table-overlays beg end)
      (pi-coding-agent--text-table-reflow ov width)
      t)))

(defun pi-coding-agent--materialize-tables (beg end width)
  "Reflow existing and new complete tables overlapping BEG..END at WIDTH."
  (let* ((pi-coding-agent--text-table-refreshing t)
         (existing (pi-coding-agent--text-table-overlays beg end))
         (regions (pi-coding-agent--treesit-table-regions beg end))
         (active (and pi-coding-agent--assistant-projection-mode
                      (markerp pi-coding-agent--assistant-text-start-marker)
                      (marker-position
                       pi-coding-agent--assistant-text-start-marker)))
         (candidates
          (cl-remove-if
           (lambda (r)
             (or (and active (>= (cdr r) active))
                 (pi-coding-agent--text-table-overlays (car r) (cdr r))
                 (pi-coding-agent--table-raw-p (car r) (cdr r))
                 (not (pi-coding-agent--table-has-data-row-p
                       (car r) (cdr r)))))
           regions)))
    ;; Descending coordinates avoid stale tree-sitter node positions as
    ;; projection changes buffer length.  Metadata overlays track later edits.
    (dolist (r (reverse candidates))
      (pi-coding-agent--decorate-table (car r) (cdr r) width))
    (dolist (ov existing)
      (unless (overlay-get ov 'pi-coding-agent-table-raw)
        (pi-coding-agent--text-table-reflow ov width)))))

(defun pi-coding-agent--refresh-visible-text-tables (buffer)
  "Reflow only BUFFER's visible tables, safely outside redisplay."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq pi-coding-agent--text-table-timer nil)
      (when (eq pi-coding-agent-table-rendering 'buffer-text)
        (when-let* ((windows (get-buffer-window-list buffer nil 'visible)))
          (let ((pi-coding-agent--text-table-refreshing t)
                (width (pi-coding-agent--chat-display-width)))
            (pi-coding-agent--with-viewport-transaction
              (save-excursion
                (dolist (window windows)
                  (with-selected-window window
                    (pi-coding-agent--materialize-tables
                     (window-start window)
                     (or (window-end window t) (point-max)) width)))))))))))

(defun pi-coding-agent--schedule-text-tables ()
  "Coalesce visible reflows; do not rewrite buffers during jit-lock."
  (unless (or pi-coding-agent--text-table-refreshing
              (timerp pi-coding-agent--text-table-timer)
              (pi-coding-agent--chat-buffer-hidden-p))
    (setq pi-coding-agent--text-table-timer
          (run-with-idle-timer
           0 nil #'pi-coding-agent--refresh-visible-text-tables
           (current-buffer)))))

;;;; Overlay Creation

(defun pi-coding-agent--decorate-table-overlay (beg end width)
  "Create per-line display overlays for the raw table between BEG and END.
WIDTH is the target display width.  The raw buffer text is preserved;
each raw line gets its own overlay whose `display' property shows the
corresponding wrapped output (which may span multiple visual lines
when columns wrap).

Container prefixes (for example `> ' in blockquotes or list indentation)
are preserved on every visual continuation line.  Trailing newlines from
the tree-sitter node are preserved in the last overlay's display string so
blank-line spacing between a table and following text is not collapsed."
  (let* ((table-beg (save-excursion (goto-char beg) (line-beginning-position)))
         (raw (buffer-substring-no-properties table-beg end))
         (trimmed (string-trim-right raw "\n+"))
         (trailing (substring raw (length trimmed))))
    (when-let* ((raw-lines (split-string trimmed "\n"))
                (projection
                 (pi-coding-agent--table-display-projection raw-lines width))
                (groups (plist-get projection :groups))
                (final-groups
                 (pi-coding-agent--table-neutralize-groups groups))
                ((pi-coding-agent--table-display-safe-p
                  final-groups
                  (plist-get projection :ascii-cells-p))))
      (unless (and (not (plist-get projection :normalized-p))
                   (= (length final-groups) (length raw-lines))
                   (cl-every (lambda (raw-line group)
                               (and (= (length group) 1)
                                    (equal raw-line (car group))))
                             raw-lines final-groups))
        (let ((n (length raw-lines)))
          (save-excursion
            (goto-char table-beg)
            (dotimes (i n)
              (let* ((line-beg (line-beginning-position))
                     (line-end (if (= i (1- n))
                                   end ; last line: cover trailing newlines
                                 (min (1+ (line-end-position)) end)))
                     (group (nth i final-groups))
                     (display-str (concat
                                   (mapconcat #'identity group "\n")
                                   (if (= i (1- n)) trailing "\n")))
                     (ov (make-overlay line-beg line-end nil nil nil)))
                (overlay-put ov 'display display-str)
                (overlay-put ov 'face 'default)
                (overlay-put ov 'pi-coding-agent-table-display t)
                (overlay-put ov 'evaporate t))
              (forward-line 1))))
        t))))

(defun pi-coding-agent--decorate-tables-in-region (beg end &optional width)
  "Decorate complete pipe tables in BEG..END with display overlays.
WIDTH is the target display width; defaults to the value from
`pi-coding-agent--chat-display-width'.  Tables inside fenced code
blocks are skipped (tree-sitter excludes them automatically), and
header-only tables are left undecorated until they gain a data row.
Idempotent: existing table overlays in the region are removed first."
  (let ((width (or width (pi-coding-agent--chat-display-width)))
         ;; Defer GC during batch decoration to reduce pause frequency.
         ;; 8 MB threshold prevents inter-call GC during consecutive
         ;; decoration passes (e.g., resize sweeps).  Standard pattern
         ;; used by org-mode and magit for batch operations.
         (gc-cons-threshold (max gc-cons-threshold (* 8 1024 1024))))
    (setq pi-coding-agent--last-table-display-width width)
    (if (eq pi-coding-agent-table-rendering 'buffer-text)
        (if (pi-coding-agent--chat-buffer-hidden-p)
            (setq pi-coding-agent--table-decoration-pending t)
          (pi-coding-agent--materialize-tables beg end width))
      (pi-coding-agent--remove-table-overlays beg end)
      (dolist (region (pi-coding-agent--treesit-table-regions beg end))
        (when (pi-coding-agent--table-has-data-row-p (car region) (cdr region))
          (pi-coding-agent--decorate-table (car region) (cdr region) width))))))

;;;; Lazy Scroll-Into-View Decoration (jit-lock)

;; History replay only decorates the hot tail eagerly (see
;; `pi-coding-agent--postprocess-history-buffer'); older tables are left as raw
;; markdown so large resumed sessions load promptly.  Tree-sitter fontification
;; already renders lazily as jit-lock brings each region into view, but table
;; decoration is a display-overlay pass that jit-lock does not know about, so
;; older tables would stay raw until a resize or manual toggle.  Registering a
;; jit-lock function closes that gap: as you scroll an older table into view,
;; it is decorated on the same redisplay pass that fontifies it -- no load-time
;; cost, because jit-lock only ever runs on regions about to be displayed.

(defun pi-coding-agent--jit-decorate-tables (beg end)
  "Decorate pipe tables overlapping BEG..END, expanded to whole tables.
Registered with `jit-lock-register' so tables render when scrolled into
view.  jit-lock hands out arbitrary chunk boundaries that may bisect a
table, so the region is grown to the full extent of every overlapping
table before decorating; this keeps the idempotent overlay-removal in
`pi-coding-agent--decorate-tables-in-region' aligned to whole tables and
never leaves a table decorated from a partial range."
  (if (eq pi-coding-agent-table-rendering 'buffer-text)
      (progn
        (dolist (ov (pi-coding-agent--text-table-overlays beg end))
          (pi-coding-agent--restore-text-table-faces ov beg end))
        ;; Never change buffer length inside fontification/redisplay.
        (pi-coding-agent--schedule-text-tables))
    (when-let* ((regions (pi-coding-agent--treesit-table-regions beg end)))
      (let ((full-beg (apply #'min beg (mapcar #'car regions)))
            (full-end (apply #'max end (mapcar #'cdr regions))))
        (pi-coding-agent--decorate-tables-in-region full-beg full-end)))))

;;;; Cleanup

(defun pi-coding-agent--cancel-text-table-refresh ()
  "Cancel the finite reflow callback owned by the current chat."
  (when (timerp pi-coding-agent--text-table-timer)
    (cancel-timer pi-coding-agent--text-table-timer))
  (setq pi-coding-agent--text-table-timer nil))

(defun pi-coding-agent--cleanup-visible-string-buffer ()
  "Kill the persistent visible-string fontification buffer.
Called from `pi-coding-agent--cleanup-on-kill' when a chat buffer dies."
  (pi-coding-agent--cancel-text-table-refresh)
  (when (buffer-live-p pi-coding-agent--visible-string-buffer)
    (kill-buffer pi-coding-agent--visible-string-buffer)
    (setq pi-coding-agent--visible-string-buffer nil)))

(defun pi-coding-agent--all-table-regions (beg end)
  "Return raw Markdown and materialized table regions overlapping BEG..END."
  (let ((metadata (pi-coding-agent--text-table-overlays beg end)))
    (append
     (mapcar (lambda (ov) (cons (overlay-start ov) (overlay-end ov))) metadata)
     (cl-remove-if
      (lambda (r) (pi-coding-agent--text-table-overlays (car r) (cdr r)))
      (pi-coding-agent--treesit-table-regions beg end)))))

;;;; Toggle (reveal raw table text for inspection / copy)

;; When a table is toggled to raw (its display overlays removed so the
;; canonical pipe text is visible for inspection / copy), we mark it
;; with a lightweight overlay (`pi-coding-agent-table-raw') so the
;; resize / re-decoration path leaves it alone.  State is overlay
;; presence -- no separate bookkeeping -- mirroring the established
;; Emacs pattern of `org-latex-preview' and `org-toggle-inline-images'.

(defun pi-coding-agent--table-raw-p (beg end)
  "Return non-nil when the table at BEG..END is marked raw (toggled off)."
  (cl-some (lambda (ov) (overlay-get ov 'pi-coding-agent-table-raw))
           (overlays-in beg end)))

(defun pi-coding-agent--table-pretty-p (beg end)
  "Return non-nil when the table at BEG..END currently has display overlays."
  (cl-some (lambda (ov)
             (or (overlay-get ov 'pi-coding-agent-table-display)
                 (and (overlay-get ov 'pi-coding-agent-table-text)
                      (not (overlay-get ov 'pi-coding-agent-table-raw)))))
           (overlays-in beg end)))

(defun pi-coding-agent--mark-table-raw (beg end)
  "Mark the table at BEG..END as raw so resize won't re-decorate it."
  (pi-coding-agent--unmark-table-raw beg end)
  (let ((ov (make-overlay beg end nil nil nil)))
    (overlay-put ov 'pi-coding-agent-table-raw t)
    (overlay-put ov 'evaporate t)))

(defun pi-coding-agent--unmark-table-raw (beg end)
  "Remove the raw marker from the table at BEG..END."
  (dolist (ov (overlays-in beg end))
    (when (overlay-get ov 'pi-coding-agent-table-raw)
      (delete-overlay ov))))

(defun pi-coding-agent--table-at-point ()
  "Return (BEG . END) for the tree-sitter table at point, or nil."
  (or (when-let* ((ov (car (pi-coding-agent--text-table-overlays
                           (point) (min (1+ (point)) (point-max))))))
        (cons (overlay-start ov) (overlay-end ov)))
      (cl-find-if (lambda (r)
                    (and (>= (point) (car r)) (< (point) (cdr r))))
                  (pi-coding-agent--treesit-table-regions
                   (point-min) (point-max)))))

(defun pi-coding-agent--force-table-state (state regions width)
  "Apply STATE (`pretty' or `raw') to REGIONS at WIDTH."
  (dolist (r (if (eq pi-coding-agent-table-rendering 'buffer-text)
                 (reverse (sort (copy-sequence regions)
                                (lambda (a b) (< (car a) (car b)))))
               regions))
    (let* ((beg (car r)) (end (cdr r))
           (text-ov (car (pi-coding-agent--text-table-overlays beg end))))
      (if text-ov
          (progn
            (overlay-put text-ov 'pi-coding-agent-table-raw (eq state 'raw))
            (pi-coding-agent--text-table-reflow text-ov width (eq state 'raw)))
        (pcase state
        ('pretty
         (pi-coding-agent--unmark-table-raw beg end)
         (pi-coding-agent--remove-table-overlays beg end)
         (pi-coding-agent--decorate-table beg end width))
        ('raw
         (pi-coding-agent--remove-table-overlays beg end)
         (pi-coding-agent--mark-table-raw beg end)))))))

(defun pi-coding-agent-toggle-table-pretty (&optional arg)
  "Toggle the pretty rendering of the table at point, or all tables.
Point-aware, like `org-latex-preview':
  - Point on a table  → toggle that table (pretty⇄raw).
  - Point off-table, no region → toggle all tables in the buffer (if
    any are pretty, make all raw; otherwise make all pretty).
  - Active region      → toggle tables whose start falls in the region.
  - \\[universal-argument] → force pretty on all tables in the buffer.
  - \\[universal-argument] \\[universal-argument]
    → force raw on all tables in the buffer.

The optional prefix ARG overrides the toggle direction: a single
\\[universal-argument] forces pretty on all tables, two force raw, and
nil toggles as described above.

With overlay rendering the buffer text stays canonical.  With buffer-text
rendering the raw toggle restores Markdown from table metadata.  In either
mode, toggle state is disposable: resume/reload reconstructs pretty tables
from canonical session data."
  (interactive "P")
  (let ((width (pi-coding-agent--chat-display-width))
        (all (pi-coding-agent--all-table-regions
              (point-min) (point-max))))
    (cond
     ;; C-u C-u → force raw on all.
     ((equal arg '(16))
      (pi-coding-agent--force-table-state 'raw all width)
      (message "Tables raw (%d)" (length all)))
     ;; C-u → force pretty on all.
     ((equal arg '(4))
      (pi-coding-agent--force-table-state 'pretty all width)
      (message "Tables pretty (%d)" (length all)))
     ;; Active region → toggle tables starting in the region.
     ((use-region-p)
      (let* ((regs (pi-coding-agent--all-table-regions
                    (region-beginning) (region-end)))
             (any-pretty (cl-some
                          (lambda (r)
                            (pi-coding-agent--table-pretty-p
                             (car r) (cdr r)))
                          regs))
             (state (if any-pretty 'raw 'pretty)))
        (pi-coding-agent--force-table-state state regs width)
        (message "Region tables %s (%d)"
                 (if (eq state 'raw) "raw" "pretty") (length regs))))
     ;; Point on a table → toggle it.
     ((pi-coding-agent--table-at-point)
      (let* ((bounds (pi-coding-agent--table-at-point))
             (pretty (pi-coding-agent--table-pretty-p
                      (car bounds) (cdr bounds))))
        (pi-coding-agent--force-table-state
         (if pretty 'raw 'pretty) (list bounds) width)
        (message "Table %s" (if pretty "raw" "pretty"))))
     ;; Point off-table → toggle all.
     (t
      (let ((any-pretty (cl-some
                          (lambda (r)
                            (pi-coding-agent--table-pretty-p
                             (car r) (cdr r)))
                          all)))
        (pi-coding-agent--force-table-state
         (if any-pretty 'raw 'pretty) all width)
        (message "Tables %s (%d)"
                 (if any-pretty "raw" "pretty") (length all)))))))

;; Keep the re-decoration path (resize, resume, hot-tail refresh) from
;; re-decorating tables that have been explicitly toggled to raw.
;; Generalizes the existing overlay machinery so a user can dynamically
;; disable rendering for a given table (or the whole buffer) without the
;; next refresh clobbering that choice.  Purely additive: when no raw
;; markers are present, behaviour is unchanged.
(defun pi-coding-agent--skip-raw-tables (orig-fn beg end width)
  "Call ORIG-FN to decorate the table at BEG..END at WIDTH, unless raw.
Used as `:around' advice on `pi-coding-agent--decorate-table' so the
resize / resume / hot-tail re-decoration path skips tables marked raw."
  (unless (pi-coding-agent--table-raw-p beg end)
    (funcall orig-fn beg end width)))
(advice-add 'pi-coding-agent--decorate-table :around
            #'pi-coding-agent--skip-raw-tables)

(provide 'pi-coding-agent-table)
;;; pi-coding-agent-table.el ends here

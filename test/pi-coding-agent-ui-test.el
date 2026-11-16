;;; pi-coding-agent-ui-test.el --- Tests for pi-coding-agent-ui -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Daniel Nouri

;; Author: Daniel Nouri <daniel.nouri@gmail.com>

;;; Commentary:

;; Tests for buffer naming, creation, major modes, session directory,
;; buffer linkage, and startup header — the UI foundation layer.

;;; Code:

(require 'ert)
(require 'warnings)  ; ensure display-warning is loaded (not autoloaded)
(require 'pi-coding-agent)
(require 'pi-coding-agent-test-common)

;;; Buffer Naming

(ert-deftest pi-coding-agent-test-buffer-name-chat ()
  "Buffer name for chat includes abbreviated directory."
  (let ((name (pi-coding-agent--buffer-name :chat "/home/user/project/")))
    (should (string-match-p "\\*pi-coding-agent-chat:" name))
    (should (string-match-p "project" name))))

(ert-deftest pi-coding-agent-test-buffer-name-input ()
  "Buffer name for input includes abbreviated directory."
  (let ((name (pi-coding-agent--buffer-name :input "/home/user/project/")))
    (should (string-match-p "\\*pi-coding-agent-input:" name))
    (should (string-match-p "project" name))))

(ert-deftest pi-coding-agent-test-buffer-name-abbreviates-home ()
  "Buffer name abbreviates home directory to ~."
  (let ((name (pi-coding-agent--buffer-name :chat (expand-file-name "~/myproject/"))))
    (should (string-match-p "~" name))))

(ert-deftest pi-coding-agent-test-buffer-name-preserves-multi-hop-route ()
  "Buffer names keep the full TRAMP route for remote sessions."
  (let* ((dir "/ssh:bastion|sudo:root@pi-host:/home/pi/project/")
         (name (pi-coding-agent--buffer-name :chat dir)))
    (should (string-match-p (regexp-quote dir) name))
    (should-not (string-match-p (regexp-quote "/sudo:root@pi-host:")
                                name))))

(ert-deftest pi-coding-agent-test-path-to-language-known-extension ()
  "path-to-language returns correct language for known extensions."
  (should (equal "python" (pi-coding-agent--path-to-language "/tmp/foo.py")))
  (should (equal "javascript" (pi-coding-agent--path-to-language "/tmp/bar.js")))
  (should (equal "emacs-lisp" (pi-coding-agent--path-to-language "/tmp/baz.el"))))

(ert-deftest pi-coding-agent-test-path-to-language-unknown-extension ()
  "path-to-language returns 'text' for unknown extensions.
This ensures all files get code fences for consistent display."
  (should (equal "text" (pi-coding-agent--path-to-language "/tmp/foo.txt")))
  (should (equal "text" (pi-coding-agent--path-to-language "/tmp/bar.xyz")))
  (should (equal "text" (pi-coding-agent--path-to-language "/tmp/noext"))))

(ert-deftest pi-coding-agent-test-path-to-language-ignores-non-string ()
  "path-to-language returns nil for malformed path metadata."
  (should-not (pi-coding-agent--path-to-language '(:not "a path")))
  (should-not (pi-coding-agent--path-to-language ["not" "a" "path"])))

;;; Buffer Creation

(ert-deftest pi-coding-agent-test-get-or-create-buffer-creates-new ()
  "get-or-create-buffer creates a new buffer if none exists."
  (let* ((dir "/tmp/pi-coding-agent-test-unique-12345/")
         (buf (pi-coding-agent--get-or-create-buffer :chat dir)))
    (unwind-protect
        (progn
          (should (bufferp buf))
          (should (buffer-live-p buf)))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest pi-coding-agent-test-get-or-create-buffer-returns-existing ()
  "get-or-create-buffer returns existing buffer."
  (let* ((dir "/tmp/pi-coding-agent-test-unique-67890/")
         (buf1 (pi-coding-agent--get-or-create-buffer :chat dir))
         (buf2 (pi-coding-agent--get-or-create-buffer :chat dir)))
    (unwind-protect
        (should (eq buf1 buf2))
      (when (buffer-live-p buf1)
        (kill-buffer buf1)))))

;;; Major Modes

(ert-deftest pi-coding-agent-test-chat-mode-is-read-only ()
  "pi-coding-agent-chat-mode sets buffer to read-only."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (should buffer-read-only)))

(ert-deftest pi-coding-agent-test-chat-mode-disables-undo-history ()
  "Generated chat updates do not accumulate undo history."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (should (eq buffer-undo-list t))
    (let ((inhibit-read-only t))
      (insert "streamed response")
      (delete-region (point-min) (point-max)))
    (should (eq buffer-undo-list t))))

(ert-deftest pi-coding-agent-test-chat-mode-has-word-wrap ()
  "pi-coding-agent-chat-mode enables word wrap."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (should word-wrap)
    (should-not truncate-lines)))

;;;; Local Parser Lifecycle

(ert-deftest pi-coding-agent-test-parser-lifecycle-native-emacs31 ()
  "The actual Emacs 31 updater tags and reclaims its cold local parsers."
  (skip-unless (>= emacs-major-version 31))
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (unwind-protect
        (progn
          (let ((inhibit-read-only t))
            (dotimes (index 12)
              (insert (format "Paragraph %d with **bold**.\n\n" index))))
          (treesit-update-ranges (point-min) (point-max))
          (let ((owned (pi-coding-agent--local-parser-ownership-overlays)))
            (should (= 12 (length owned)))
            (should (cl-every
                     (lambda (overlay)
                       (overlay-get overlay 'treesit-parser-local-p))
                     owned))
            (setq-local pi-coding-agent-parser-hot-tail-max-bytes 0)
            (move-marker pi-coding-agent--hot-tail-start (point-max))
            (dolist (status '(sending streaming compacting))
              (setq pi-coding-agent--status status)
              (should-not (pi-coding-agent--reconcile-local-parsers))
              (should (= 12 (length (pi-coding-agent--local-parser-ownership-overlays)))))
            (setq pi-coding-agent--status 'idle)
            (should (= 12 (pi-coding-agent--reconcile-local-parsers)))
            (should-not (pi-coding-agent--local-parser-ownership-overlays))))
      (pi-coding-agent--cancel-parser-reconciliation))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-native-rejects-untouched-overlay ()
  "Matching native metadata alone does not establish foreign ownership."
  (skip-unless (>= emacs-major-version 31))
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let* ((host (treesit-parser-create 'markdown))
           (foreign (treesit-parser-create 'markdown-inline nil t))
           (overlay (make-overlay (point-min) (point-max))))
      (unwind-protect
          (progn
            (overlay-put overlay 'treesit-parser foreign)
            (overlay-put overlay 'treesit-parser-local-p t)
            (overlay-put overlay 'treesit-host-parser host)
            (overlay-put overlay 'treesit-parser-ov-timestamp
                         (buffer-chars-modified-tick))
            (pi-coding-agent--observe-native-local-range-update
             (lambda (&rest _) nil) host nil nil nil nil)
            (should-not (overlay-get overlay 'pi-coding-agent-local-parser-owner)))
        (pi-coding-agent--cancel-parser-reconciliation)
        (delete-overlay overlay)
        (treesit-parser-delete foreign)))))

(defun pi-coding-agent-test--insert-parser-paragraphs (count)
  "Insert COUNT deterministic Markdown paragraphs in the current buffer."
  (let ((inhibit-read-only t))
    (dotimes (index count)
      (insert (format "Paragraph %04d with **bold** and `code`.\n\n" index)))))

(defun pi-coding-agent-test--reconciled-local-parser-count (paragraphs)
  "Return retained local parser count after PARAGRAPHS become cold."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (setq-local pi-coding-agent-parser-hot-tail-max-bytes 512)
    (pi-coding-agent-test--insert-parser-paragraphs paragraphs)
    (font-lock-ensure)
    (pi-coding-agent--cancel-parser-reconciliation)
    (move-marker pi-coding-agent--hot-tail-start (point-min))
    (pi-coding-agent--reconcile-local-parsers)
    (length (pi-coding-agent--local-parser-ownership-overlays))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-tags-only-md-ts-owned-overlays ()
  "Pi ownership tags cover md-ts overlays but exclude a foreign parser overlay."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent-test--insert-parser-paragraphs 2)
    (font-lock-ensure)
    (pi-coding-agent--cancel-parser-reconciliation)
    (let* ((owned (pi-coding-agent--local-parser-ownership-overlays))
           (foreign-parser
            (treesit-parser-create 'markdown-inline nil t))
           (host (treesit-parser-create 'markdown))
           (foreign-overlay (make-overlay (point-min) (line-end-position))))
      (unwind-protect
          (progn
            (treesit-parser-set-included-ranges
             foreign-parser
             (list (cons (overlay-start foreign-overlay)
                         (overlay-end foreign-overlay))))
            (overlay-put foreign-overlay 'treesit-parser foreign-parser)
            (overlay-put foreign-overlay 'treesit-host-parser host)
            (overlay-put foreign-overlay 'treesit-parser-ov-timestamp
                         (buffer-chars-modified-tick))
            (should (= (length owned) 2))
            (should
             (seq-every-p
              (lambda (overlay)
                (eq (overlay-get
                     overlay 'pi-coding-agent-local-parser-owner)
                    'md-ts))
              owned))
            (should-not
             (memq foreign-overlay
                   (pi-coding-agent--local-parser-ownership-overlays)))
            (setq-local pi-coding-agent-parser-hot-tail-max-bytes 0)
            (move-marker pi-coding-agent--hot-tail-start (point-max))
            (pi-coding-agent--reconcile-local-parsers)
            (should (overlay-buffer foreign-overlay))
            (should (memq foreign-parser
                          (pi-coding-agent--all-treesit-parsers))))
        (when (overlay-buffer foreign-overlay)
          (delete-overlay foreign-overlay))
        (when (memq foreign-parser (pi-coding-agent--all-treesit-parsers))
          (treesit-parser-delete foreign-parser))))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-preserves-shared-parser ()
  "A verified local parser stays live while an unknown overlay references it."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent-test--insert-parser-paragraphs 1)
    (font-lock-ensure)
    (pi-coding-agent--cancel-parser-reconciliation)
    (let* ((owned (car (pi-coding-agent--local-parser-ownership-overlays)))
           (parser (overlay-get owned 'treesit-parser))
           (foreign (make-overlay (overlay-start owned) (overlay-end owned))))
      (unwind-protect
          (progn
            (overlay-put foreign 'treesit-parser parser)
            (setq-local pi-coding-agent-parser-hot-tail-max-bytes 0)
            (move-marker pi-coding-agent--hot-tail-start (point-max))
            (should (= 0 (pi-coding-agent--reconcile-local-parsers)))
            (should (overlay-buffer owned))
            (should (memq parser (pi-coding-agent--all-treesit-parsers))))
        (when (overlay-buffer foreign)
          (delete-overlay foreign))))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-bounds-cold-history ()
  "Doubling cold history does not increase retained local parser count."
  (let ((short (pi-coding-agent-test--reconciled-local-parser-count 100))
        (long (pi-coding-agent-test--reconciled-local-parser-count 200)))
    (should (= short long))
    (should (< long 20))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-defers-reclaim-while-streaming ()
  "Streaming keeps cold parsers warm; the idle pass reclaims them."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent-test--insert-parser-paragraphs 20)
    (font-lock-ensure)
    (pi-coding-agent--cancel-parser-reconciliation)
    (setq-local pi-coding-agent-parser-hot-tail-max-bytes 0)
    (move-marker pi-coding-agent--hot-tail-start (point-max))
    (let ((warm (length (pi-coding-agent--local-parser-ownership-overlays))))
      (should (> warm 0))
      ;; While the session is producing output, reclaiming is deferred so the
      ;; next redisplay re-ranges existing parsers instead of recreating them.
      (setq pi-coding-agent--status 'streaming)
      (should (pi-coding-agent--parser-reconcile-suppressed-p))
      (should-not (pi-coding-agent--reconcile-local-parsers))
      (should (= warm
                 (length (pi-coding-agent--local-parser-ownership-overlays))))
      ;; Once the turn ends, the same scheduled pass reclaims cold parsers.
      (setq pi-coding-agent--status 'idle)
      (should-not (pi-coding-agent--parser-reconcile-suppressed-p))
      (should (> (pi-coding-agent--reconcile-local-parsers) 0))
      (should-not (pi-coding-agent--local-parser-ownership-overlays)))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-freezes-rendered-properties ()
  "Reclaiming cold parsers preserves source and rendered text properties."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent-test--insert-parser-paragraphs 4)
    (font-lock-ensure)
    (pi-coding-agent--cancel-parser-reconciliation)
    (goto-char (point-min))
    (search-forward "bold")
    (let* ((position (1- (point)))
           (source (buffer-string))
           (face (get-text-property position 'face))
           (display (get-text-property position 'display))
           (invisible (get-text-property position 'invisible)))
      (setq-local pi-coding-agent-parser-hot-tail-max-bytes 0)
      (move-marker pi-coding-agent--hot-tail-start (point-max))
      (should (> (pi-coding-agent--reconcile-local-parsers) 0))
      (should (equal source (buffer-string)))
      (should (equal face (get-text-property position 'face)))
      (should (equal display (get-text-property position 'display)))
      (should (equal invisible (get-text-property position 'invisible)))
      (should-not (pi-coding-agent--local-parser-ownership-overlays)))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-restores-only-refontified-range ()
  "Refontifying a cold paragraph recreates only its bounded local parser."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent-test--insert-parser-paragraphs 20)
    (font-lock-ensure)
    (pi-coding-agent--cancel-parser-reconciliation)
    (setq-local pi-coding-agent-parser-hot-tail-max-bytes 0)
    (move-marker pi-coding-agent--hot-tail-start (point-max))
    (pi-coding-agent--reconcile-local-parsers)
    (should-not (pi-coding-agent--local-parser-ownership-overlays))
    (let ((end (save-excursion
                 (goto-char (point-min))
                 (forward-paragraph)
                 (point))))
      (font-lock-flush (point-min) end)
      (font-lock-ensure (point-min) end)
      (pi-coding-agent--cancel-parser-reconciliation)
      (let ((restored (pi-coding-agent--local-parser-ownership-overlays)))
        (should (= (length restored) 1))
        (should (<= (overlay-end (car restored)) end))))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-survives-full-fontification-refresh ()
  "A full refresh restores display state without keeping all history parsers."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent-test--insert-parser-paragraphs 40)
    (font-lock-ensure)
    (pi-coding-agent--cancel-parser-reconciliation)
    (setq-local pi-coding-agent-parser-hot-tail-max-bytes 256)
    (move-marker pi-coding-agent--hot-tail-start (point-min))
    (should (> (pi-coding-agent--reconcile-local-parsers) 0))
    (font-lock-flush (point-min) (point-max))
    (font-lock-ensure (point-min) (point-max))
    (pi-coding-agent--cancel-parser-reconciliation)
    (should (> (length (pi-coding-agent--local-parser-ownership-overlays)) 1))
    (pi-coding-agent--reconcile-local-parsers)
    (let ((retained (pi-coding-agent--local-parser-ownership-overlays)))
      (should retained)
      (should (< (length retained) 10)))
    (goto-char (point-min))
    (search-forward "bold")
    (let ((face (get-text-property (1- (point)) 'face)))
      (should (or (eq face 'bold)
                  (and (listp face) (memq 'bold face)))))))

(ert-deftest pi-coding-agent-test-parser-retained-ranges-merge-windows-and-tail ()
  "Visible windows, margins, and the bounded tail form merged retained ranges."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((inhibit-read-only t))
      (dotimes (index 100)
        (insert (format "Line %03d\n" index))))
    (let* ((first-start (save-excursion
                          (goto-char (point-min)) (forward-line 10) (point)))
           (first-end (save-excursion
                        (goto-char (point-min)) (forward-line 20) (point)))
           (second-start (save-excursion
                           (goto-char (point-min)) (forward-line 50) (point)))
           (second-end (save-excursion
                         (goto-char (point-min)) (forward-line 60) (point)))
           (pi-coding-agent-parser-visible-margin-heights 1)
           (pi-coding-agent-parser-hot-tail-max-bytes 20))
      (move-marker pi-coding-agent--hot-tail-start (point-min))
      (cl-letf (((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _args) '(first second)))
                ((symbol-function 'window-live-p) (lambda (_window) t))
                ((symbol-function 'window-buffer)
                 (lambda (_window) (current-buffer)))
                ((symbol-function 'window-start)
                 (lambda (window)
                   (if (eq window 'first) first-start second-start)))
                ((symbol-function 'window-end)
                 (lambda (window &optional _update)
                   (if (eq window 'first) first-end second-end)))
                ((symbol-function 'window-body-height)
                 (lambda (_window &optional _pixelwise) 2)))
        (let ((ranges (pi-coding-agent--parser-retained-ranges)))
          (should (= (length ranges) 3))
          (should (< (caar ranges) first-start))
          (should (> (cdar ranges) first-end))
          (should (= (cdar (last ranges)) (point-max))))))))

(ert-deftest pi-coding-agent-test-parser-retained-ranges-include-live-content ()
  "Message, thinking, and tool activity retain their bounded parser ranges."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((inhibit-read-only t))
      (insert (make-string 1000 ?x)))
    (setq-local pi-coding-agent-parser-hot-tail-max-bytes 20)
    (move-marker pi-coding-agent--hot-tail-start (point-min))
    (setq-local pi-coding-agent--message-start-marker (copy-marker 101)
                pi-coding-agent--streaming-marker (copy-marker 201)
                pi-coding-agent--thinking-start-marker (copy-marker 301)
                pi-coding-agent--thinking-marker (copy-marker 401))
    (let* ((tool-overlay (make-overlay 501 551))
           (tool-block
            (pi-coding-agent--make-tool-block
             :tool-call-id "tool-1" :overlay tool-overlay)))
      (puthash "tool-1" tool-block pi-coding-agent--live-tool-blocks)
      (cl-letf (((symbol-function 'get-buffer-window-list)
                 (lambda (&rest _args) nil)))
        (should
         (equal (pi-coding-agent--parser-retained-ranges)
                (list (cons 181 201)
                      (cons 381 401)
                      (cons 501 551)
                      (cons 981 1001))))))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-cleanup-cancels-timer ()
  "Killing lifecycle state invalidates and cancels its pending timer."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((generation pi-coding-agent--parser-lifecycle-generation))
      (pi-coding-agent--schedule-parser-reconciliation)
      (should (timerp pi-coding-agent--parser-reconcile-timer))
      (pi-coding-agent--cleanup-parser-lifecycle)
      (should-not pi-coding-agent--parser-reconcile-timer)
      (should (= pi-coding-agent--parser-lifecycle-generation
                 (1+ generation))))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-ignores-stale-generation ()
  "A delayed reconciliation cannot modify a newer parser lifecycle generation."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent--cancel-parser-reconciliation)
    (let ((calls 0)
          (generation pi-coding-agent--parser-lifecycle-generation)
          (session-generation
           pi-coding-agent--session-transition-generation))
      (setq pi-coding-agent--parser-lifecycle-generation (1+ generation))
      (cl-letf (((symbol-function 'pi-coding-agent--reconcile-local-parsers)
                 (lambda () (setq calls (1+ calls)))))
        (pi-coding-agent--run-parser-reconciliation
         (current-buffer) generation session-generation))
      (should (= calls 0)))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-error-disables-only-optimization ()
  "A reconciliation error disables lifecycle work without escaping."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent--cancel-parser-reconciliation)
    (let ((generation pi-coding-agent--parser-lifecycle-generation)
          (session-generation
           pi-coding-agent--session-transition-generation))
      (cl-letf (((symbol-function 'pi-coding-agent--reconcile-local-parsers)
                 (lambda () (error "injected parser failure"))))
        (pi-coding-agent--run-parser-reconciliation
         (current-buffer) generation session-generation))
      (should-not pi-coding-agent-parser-lifecycle-enabled))))

(ert-deftest pi-coding-agent-test-parser-delete-error-preserves-ownership ()
  "A parser deletion error keeps its ownership overlay for a later retry."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent-test--insert-parser-paragraphs 1)
    (font-lock-ensure)
    (pi-coding-agent--cancel-parser-reconciliation)
    (let ((owned (car (pi-coding-agent--local-parser-ownership-overlays))))
      (setq-local pi-coding-agent-parser-hot-tail-max-bytes 0)
      (move-marker pi-coding-agent--hot-tail-start (point-max))
      (cl-letf (((symbol-function 'treesit-parser-delete)
                 (lambda (_parser) (error "injected delete failure"))))
        (should (= 0 (pi-coding-agent--reconcile-local-parsers))))
      (should (overlay-buffer owned))
      (should
       (memq owned (pi-coding-agent--local-parser-ownership-overlays))))))

(ert-deftest pi-coding-agent-test-parser-lifecycle-timers-are-buffer-local ()
  "Scheduling and cleanup in one chat buffer do not affect another."
  (let ((first (generate-new-buffer " *pi-parser-first*"))
        (second (generate-new-buffer " *pi-parser-second*")))
    (unwind-protect
        (progn
          (with-current-buffer first
            (pi-coding-agent-chat-mode)
            (pi-coding-agent--schedule-parser-reconciliation))
          (with-current-buffer second
            (pi-coding-agent-chat-mode)
            (pi-coding-agent--schedule-parser-reconciliation))
          (let ((second-timer
                 (buffer-local-value
                  'pi-coding-agent--parser-reconcile-timer second)))
            (with-current-buffer first
              (pi-coding-agent--cleanup-parser-lifecycle))
            (should-not
             (buffer-local-value
              'pi-coding-agent--parser-reconcile-timer first))
            (should
             (eq second-timer
                 (buffer-local-value
                  'pi-coding-agent--parser-reconcile-timer second)))))
      (when (buffer-live-p first) (kill-buffer first))
      (when (buffer-live-p second) (kill-buffer second)))))

(ert-deftest pi-coding-agent-test-chat-mode-disables-hl-line ()
  "pi-coding-agent-chat-mode disables hl-line to prevent scroll oscillation."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (should-not hl-line-mode)
    (should-not (buffer-local-value 'global-hl-line-mode (current-buffer)))))

(ert-deftest pi-coding-agent-test-chat-mode-is-special-buffer-mode ()
  "Chat mode advertises the standard special-buffer contract."
  (should (eq (get 'pi-coding-agent-chat-mode 'mode-class) 'special)))

(ert-deftest pi-coding-agent-test-chat-mode-adds-window-change-hook ()
  "pi-coding-agent-chat-mode installs the buffer-local width refresh hook."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (should (local-variable-p 'window-configuration-change-hook))
    (should (memq #'pi-coding-agent--maybe-refresh-hot-tail-tables
                  window-configuration-change-hook))
    (should (memq #'pi-coding-agent--schedule-parser-reconciliation
                  window-configuration-change-hook))
    (should (memq #'pi-coding-agent--parser-window-scrolled
                  window-scroll-functions))))

(ert-deftest pi-coding-agent-test-chat-mode-initializes-with-theme-derived-diff-faces ()
  "Chat mode startup should not depend on diff-mode being loaded elsewhere."
  (with-temp-buffer
    (let ((debug-on-error t))
      (pi-coding-agent-chat-mode)
      (should (derived-mode-p 'pi-coding-agent-chat-mode)))))

(ert-deftest pi-coding-agent-test-thinking-display-default-is-visible ()
  "Package default keeps completed thinking expanded in new chat buffers."
  (should (eq (default-value 'pi-coding-agent-thinking-display) 'visible)))

(ert-deftest pi-coding-agent-test-chat-mode-initializes-thinking-display-from-default ()
  "New chat buffers inherit the configured completed-thinking display default."
  (let ((pi-coding-agent-thinking-display 'hidden))
    (with-temp-buffer
      (pi-coding-agent-chat-mode)
      (should (eq pi-coding-agent--thinking-display 'hidden)))))

(ert-deftest pi-coding-agent-test-thinking-display-override-is-buffer-local ()
  "Changing one chat buffer's thinking display leaves others and the default alone."
  (let ((pi-coding-agent-thinking-display 'visible)
        (buf-a (generate-new-buffer " *pi-thinking-display-a*"))
        (buf-b (generate-new-buffer " *pi-thinking-display-b*")))
    (unwind-protect
        (progn
          (with-current-buffer buf-a
            (pi-coding-agent-chat-mode)
            (pi-coding-agent--set-thinking-display 'hidden))
          (with-current-buffer buf-b
            (pi-coding-agent-chat-mode))
          (should (eq pi-coding-agent-thinking-display 'visible))
          (should (eq (buffer-local-value 'pi-coding-agent--thinking-display buf-a) 'hidden))
          (should (eq (buffer-local-value 'pi-coding-agent--thinking-display buf-b) 'visible)))
      (when (buffer-live-p buf-a)
        (kill-buffer buf-a))
      (when (buffer-live-p buf-b)
        (kill-buffer buf-b)))))

(ert-deftest pi-coding-agent-test-theme-diff-background-prefers-diff-face-background ()
  "Theme-derived diff lines should reuse an existing diff background first."
  (cl-letf (((symbol-function 'face-background)
             (lambda (face &optional _frame _inherit)
               (pcase face
                 ('diff-added "#224422")
                 ('default "#111111")
                 (_ nil))))
            ((symbol-function 'color-defined-p)
             (lambda (color) (stringp color))))
    (should (equal (pi-coding-agent--theme-diff-background
                    'diff-added 'diff-indicator-added)
                   "#224422"))))

(ert-deftest pi-coding-agent-test-theme-diff-background-prefers-diff-face-foreground ()
  "Theme-derived diff lines should prefer the diff face foreground before the indicator."
  (cl-letf (((symbol-function 'face-background)
             (lambda (face &optional _frame _inherit)
               (pcase face
                 ('diff-added nil)
                 ('default "#111111")
                 (_ nil))))
            ((symbol-function 'face-foreground)
             (lambda (face &optional _frame _inherit)
               (pcase face
                 ('diff-added "#bb3333")
                 ('diff-indicator-added "#22aa22")
                 (_ nil))))
            ((symbol-function 'color-defined-p)
             (lambda (color) (stringp color))))
    (should (equal (pi-coding-agent--theme-diff-background
                    'diff-added 'diff-indicator-added)
                   (pi-coding-agent--blend-color "#111111" "#bb3333" 0.20)))))

(ert-deftest pi-coding-agent-test-theme-diff-background-falls-back-to-indicator-foreground ()
  "Theme-derived diff lines should fall back to the indicator color when needed."
  (cl-letf (((symbol-function 'face-background)
             (lambda (face &optional _frame _inherit)
               (pcase face
                 ('diff-added nil)
                 ('default "#fefefe")
                 (_ nil))))
            ((symbol-function 'face-foreground)
             (lambda (face &optional _frame _inherit)
               (pcase face
                 ('diff-added nil)
                 ('diff-indicator-added "#22aa22")
                 (_ nil))))
            ((symbol-function 'color-defined-p)
             (lambda (color) (stringp color))))
    (should (equal (pi-coding-agent--theme-diff-background
                    'diff-added 'diff-indicator-added)
                   (pi-coding-agent--blend-color "#fefefe" "#22aa22" 0.10)))))

(ert-deftest pi-coding-agent-test-update-theme-derived-faces-uses-background-only-overlays ()
  "Theme-derived overlay faces should only contribute background tint."
  (let (calls)
    (cl-letf (((symbol-function 'face-background)
               (lambda (face &optional _frame _inherit)
                 (pcase face
                   ('default "#111111")
                   ('diff-added "#224422")
                   ('diff-removed nil)
                   (_ nil))))
              ((symbol-function 'face-foreground)
               (lambda (face &optional _frame _inherit)
                 (pcase face
                   ('diff-removed "#bb3333")
                   ('diff-indicator-removed "#aa2222")
                   (_ nil))))
              ((symbol-function 'color-defined-p)
               (lambda (color) (stringp color)))
              ((symbol-function 'set-face-attribute)
               (lambda (face _frame &rest args)
                 (push (cons face args) calls))))
      (pi-coding-agent--update-theme-derived-faces)
      (dolist (face '(pi-coding-agent-diff-line-added
                      pi-coding-agent-diff-line-removed
                      pi-coding-agent-tool-block-error))
        (let ((args (cdr (assq face calls))))
          (should args)
          (should (eq (plist-get args :inherit) nil))
          (should (eq (plist-get args :foreground) 'unspecified))
          (should (stringp (plist-get args :background)))
          (should (eq (plist-get args :extend) t)))))))

(ert-deftest pi-coding-agent-test-chat-mode-write-file-preserves-chat-state ()
  "`write-file' keeps chat buffers in chat mode with file backing attached."
  (let ((file nil)
        (root (pi-coding-agent-test--make-temp-directory
               "pi-coding-agent-test-write-file-"))
        (make-backup-files nil))
    (unwind-protect
        (with-temp-buffer
          (pi-coding-agent-chat-mode)
          (setq default-directory root)
          (setq pi-coding-agent--process 'mock-process)
          (let ((inhibit-read-only t))
            (insert "Assistant\n=========\n\nHello\n"))
          (setq file (pi-coding-agent-test--write-chat-buffer
                      (current-buffer) "pi-coding-agent-chat-write-"))
          (should (derived-mode-p 'pi-coding-agent-chat-mode))
          (should (eq pi-coding-agent--process 'mock-process))
          (should (equal buffer-file-name file))
          (should buffer-read-only))
      (ignore-errors (delete-file file))
      (ignore-errors (delete-directory root t)))))

(ert-deftest pi-coding-agent-test-chat-mode-save-buffer-keeps-writing-to-bound-file ()
  "Later `save-buffer' keeps writing to the same file-backed chat buffer."
  (let ((file nil)
        (make-backup-files nil))
    (unwind-protect
        (progn
          (with-temp-buffer
            (pi-coding-agent-chat-mode)
            (let ((inhibit-read-only t))
              (insert "Assistant\n=========\n\nHello\n"))
            (setq file (pi-coding-agent-test--write-chat-buffer
                        (current-buffer) "pi-coding-agent-chat-save-"))
            (let ((inhibit-read-only t))
              (goto-char (point-max))
              (insert "More\n"))
            (save-buffer)
            (should (derived-mode-p 'pi-coding-agent-chat-mode))
            (should (equal buffer-file-name file))
            (should buffer-read-only))
          (with-temp-buffer
            (insert-file-contents file)
            (should (equal (buffer-string)
                           "Assistant\n=========\n\nHello\nMore\n"))))
      (ignore-errors (delete-file file)))))

(ert-deftest pi-coding-agent-test-session-chat-write-file-preserves-canonical-name-and-directory ()
  "Session chat buffers keep their canonical identity after `write-file'."
  (let ((root (pi-coding-agent-test--make-temp-directory
               "pi-coding-agent-test-write-file-session-"))
        (file nil)
        (chat nil)
        (input nil)
        (make-backup-files nil))
    (unwind-protect
        (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
                  ((symbol-function 'pi-coding-agent--start-process) (lambda (_) nil)))
          (setq chat (pi-coding-agent--setup-session root nil)
                input (buffer-local-value 'pi-coding-agent--input-buffer chat))
          (setq file (pi-coding-agent-test--write-chat-buffer
                      chat "pi-coding-agent-chat-session-" "Saved copy\n"))
          (with-current-buffer chat
            (should (equal (pi-coding-agent--chat-session-buffer-name)
                           (pi-coding-agent-test--chat-buffer-name root)))
            (should (equal (pi-coding-agent--session-directory) root))
            (should (equal buffer-file-name file))
            (should buffer-read-only)))
      (pi-coding-agent-test--kill-live-buffers input chat)
      (ignore-errors (delete-file file))
      (ignore-errors (delete-directory root t)))))

(ert-deftest pi-coding-agent-test-input-mode-keeps-own-mode-with-markdown-default ()
  "pi-coding-agent-input-mode keeps its identity with markdown highlighting."
  (with-temp-buffer
    (pi-coding-agent-input-mode)
    (should (derived-mode-p 'pi-coding-agent-input-mode))
    (should (derived-mode-p 'text-mode))
    (should-not md-ts-hide-markup)))

(ert-deftest pi-coding-agent-test-input-mode-not-read-only ()
  "pi-coding-agent-input-mode allows editing."
  (with-temp-buffer
    (pi-coding-agent-input-mode)
    (should-not buffer-read-only)))

;;; Session Directory Detection

(ert-deftest pi-coding-agent-test-session-directory-uses-project-root ()
  "Session directory is project root when in a project."
  (let ((default-directory "/tmp/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _) '(vc . "/home/user/myproject/")))
              ((symbol-function 'project-root)
               (lambda (_) "/home/user/myproject/")))
      (should (equal (pi-coding-agent--session-directory) "/home/user/myproject/")))))

(ert-deftest pi-coding-agent-test-session-directory-falls-back-to-default ()
  "Session directory is default-directory when not in a project."
  (let ((default-directory "/tmp/somedir/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _) nil)))
      (should (equal (pi-coding-agent--session-directory) "/tmp/somedir/")))))

(ert-deftest pi-coding-agent-test-session-directory-preserves-multi-hop-root ()
  "Session directory detection keeps multi-hop TRAMP project roots intact."
  (let ((default-directory "/tmp/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _)
                 '(vc . "/ssh:bastion|sudo:root@pi-host:/srv/project/")))
              ((symbol-function 'project-root)
               (lambda (_)
                 "/ssh:bastion|sudo:root@pi-host:/srv/project/")))
      (should (equal (pi-coding-agent--session-directory)
                     "/ssh:bastion|sudo:root@pi-host:/srv/project/")))))

(ert-deftest pi-coding-agent-test-session-directory-recovers-projectile-root ()
  "Recovers root when a backend returns a cons cell with no `project-root'.
Older projectile returns (projectile . DIR) but defines no method, raising
`cl-no-applicable-method' (issue #234)."
  (let ((default-directory "/tmp/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _) (cons 'projectile "/home/user/proj/")))
              ((symbol-function 'project-root)
               (lambda (_proj)
                 (signal 'cl-no-applicable-method
                         (list 'project-root
                               (cons 'projectile "/home/user/proj/"))))))
      (should (equal (pi-coding-agent--session-directory) "/home/user/proj/")))))

(ert-deftest pi-coding-agent-test-session-directory-survives-malformed-backend ()
  "Degrades to `default-directory' when a backend's root can't be found.
Closes the category from issue #234: any instance without a usable
`(SYMBOL . DIR)' shape must not crash session startup."
  (let ((default-directory "/tmp/somedir/"))
    (cl-letf (((symbol-function 'project-current)
               (lambda (&rest _) (vector 'weird-backend)))
              ((symbol-function 'project-root)
               (lambda (_proj)
                 (signal 'cl-no-applicable-method
                         (list 'project-root
                               (vector 'weird-backend))))))
      (should (equal (pi-coding-agent--session-directory) "/tmp/somedir/")))))

;;; Buffer Linkage

(defvar-local pi-coding-agent-test--activity-marker nil
  "Buffer-local marker used by activity-phase hook tests.")

(ert-deftest pi-coding-agent-test-input-buffer-finds-chat ()
  "Input buffer can find associated chat buffer."
  (pi-coding-agent-test-with-mock-session "/tmp/pi-coding-agent-test-link1/"
    (with-current-buffer "*pi-coding-agent-input:/tmp/pi-coding-agent-test-link1/*"
      (should (eq (pi-coding-agent--get-chat-buffer)
                  (get-buffer "*pi-coding-agent-chat:/tmp/pi-coding-agent-test-link1/*"))))))

(ert-deftest pi-coding-agent-test-chat-buffer-finds-input ()
  "Chat buffer can find associated input buffer."
  (pi-coding-agent-test-with-mock-session "/tmp/pi-coding-agent-test-link2/"
    (with-current-buffer "*pi-coding-agent-chat:/tmp/pi-coding-agent-test-link2/*"
      (should (eq (pi-coding-agent--get-input-buffer)
                  (get-buffer "*pi-coding-agent-input:/tmp/pi-coding-agent-test-link2/*"))))))

(ert-deftest pi-coding-agent-test-activity-phase-functions-receive-session-buffers ()
  "Activity phase functions receive buffers, phases, and reason."
  (let ((calls nil)
        (dir "/tmp/pi-coding-agent-test-activity-hook/"))
    (pi-coding-agent-test-with-mock-session dir
      (let ((chat (get-buffer (pi-coding-agent--buffer-name :chat dir)))
            (input (get-buffer (pi-coding-agent--buffer-name :input dir)))
            (pi-coding-agent-activity-phase-functions
             (list (lambda (chat-buf input-buf old-phase new-phase reason)
                     (push (list chat-buf input-buf old-phase new-phase reason)
                           calls)))))
        (with-current-buffer chat
          (pi-coding-agent--set-activity-phase "thinking")
          (pi-coding-agent--set-activity-phase "thinking"))
        (should (= (length calls) 1))
        (pcase-let ((`(,seen-chat ,seen-input ,old-phase ,new-phase ,reason)
                     (car calls)))
          (should (eq seen-chat chat))
          (should (eq seen-input input))
          (should (equal old-phase "idle"))
          (should (equal new-phase "thinking"))
          (should (eq reason 'phase-change)))))))

(ert-deftest pi-coding-agent-test-reset-session-state-forces-idle-activity-phase ()
  "Session reset applies idle even when user display state needs resync."
  (let ((calls nil)
        (dir "/tmp/pi-coding-agent-test-activity-reset/"))
    (pi-coding-agent-test-with-mock-session dir
      (let ((chat (get-buffer (pi-coding-agent--buffer-name :chat dir)))
            (input (get-buffer (pi-coding-agent--buffer-name :input dir)))
            (pi-coding-agent-activity-phase-functions
             (list (lambda (chat-buf input-buf old-phase new-phase reason)
                     (push (list chat-buf input-buf old-phase new-phase reason)
                           calls)))))
        (with-current-buffer chat
          (pi-coding-agent--set-activity-phase "running")
          (setq calls nil)
          (pi-coding-agent--reset-session-state))
        (should (= (length calls) 1))
        (pcase-let ((`(,seen-chat ,seen-input ,old-phase ,new-phase ,reason)
                     (car calls)))
          (should (eq seen-chat chat))
          (should (eq seen-input input))
          (should (equal old-phase "running"))
          (should (equal new-phase "idle"))
          (should (eq reason 'reset)))))))

(ert-deftest pi-coding-agent-test-set-input-buffer-resyncs-activity-phase ()
  "Relinking an input buffer reapplies the current activity phase."
  (let ((calls nil)
        (dir "/tmp/pi-coding-agent-test-activity-relink/")
        (new-input (generate-new-buffer " *pi-activity-relink-input*")))
    (unwind-protect
        (pi-coding-agent-test-with-mock-session dir
          (let ((chat (get-buffer (pi-coding-agent--buffer-name :chat dir)))
                (pi-coding-agent-activity-phase-functions
                 (list (lambda (chat-buf input-buf old-phase new-phase reason)
                         (push (list chat-buf input-buf old-phase new-phase reason)
                               calls)))))
            (with-current-buffer chat
              (pi-coding-agent--set-activity-phase "running")
              (setq calls nil)
              (pi-coding-agent--set-input-buffer new-input))
            (pcase-let ((`(,seen-chat ,seen-input ,old-phase ,new-phase ,reason)
                         (cl-find-if (lambda (call)
                                       (eq (cadr call) new-input))
                                     calls)))
              (should (eq seen-chat chat))
              (should (eq seen-input new-input))
              (should (equal old-phase "running"))
              (should (equal new-phase "running"))
              (should (eq reason 'input-link)))))
      (when (buffer-live-p new-input)
        (kill-buffer new-input)))))

(ert-deftest pi-coding-agent-test-set-input-buffer-clears-old-input-activity ()
  "Relinking input buffers lets hooks clean state from the old input."
  (let ((dir "/tmp/pi-coding-agent-test-activity-relink-cleanup/")
        (new-input (generate-new-buffer " *pi-activity-relink-cleanup-input*")))
    (unwind-protect
        (pi-coding-agent-test-with-mock-session dir
          (let ((chat (get-buffer (pi-coding-agent--buffer-name :chat dir)))
                (old-input (get-buffer (pi-coding-agent--buffer-name :input dir)))
                (pi-coding-agent-activity-phase-functions
                 (list (lambda (_chat-buf input-buf _old-phase new-phase reason)
                         (when (buffer-live-p input-buf)
                           (with-current-buffer input-buf
                             (cond
                              ((eq reason 'input-unlink)
                               (setq pi-coding-agent-test--activity-marker nil))
                              ((not (equal new-phase "idle"))
                               (setq pi-coding-agent-test--activity-marker t)))))))))
            (with-current-buffer chat
              (pi-coding-agent--set-activity-phase "running"))
            (with-current-buffer old-input
              (should pi-coding-agent-test--activity-marker))
            (with-current-buffer chat
              (pi-coding-agent--set-input-buffer new-input))
            (with-current-buffer old-input
              (should-not pi-coding-agent-test--activity-marker))
            (with-current-buffer new-input
              (should pi-coding-agent-test--activity-marker))))
      (when (buffer-live-p new-input)
        (kill-buffer new-input)))))

(ert-deftest pi-coding-agent-test-activity-phase-reason-distinguishes-relink-from-idle ()
  "Relinking input buffers does not look like a real idle transition."
  (let ((finished-notifications 0)
        (dir "/tmp/pi-coding-agent-test-activity-relink-reason/")
        (new-input (generate-new-buffer " *pi-activity-relink-reason-input*")))
    (unwind-protect
        (pi-coding-agent-test-with-mock-session dir
          (let ((chat (get-buffer (pi-coding-agent--buffer-name :chat dir)))
                (pi-coding-agent-activity-phase-functions
                 (list (lambda (_chat-buf _input-buf old-phase new-phase reason)
                         (when (and (eq reason 'phase-change)
                                    (not (equal old-phase "idle"))
                                    (equal new-phase "idle"))
                           (setq finished-notifications
                                 (1+ finished-notifications)))))))
            (with-current-buffer chat
              (pi-coding-agent--set-activity-phase "running")
              (pi-coding-agent--set-input-buffer new-input))
            (should (= finished-notifications 0))
            (with-current-buffer chat
              (pi-coding-agent--set-activity-phase "idle"))
            (should (= finished-notifications 1))))
      (when (buffer-live-p new-input)
        (kill-buffer new-input)))))

(ert-deftest pi-coding-agent-test-chat-buffer-kill-forces-teardown-activity-phase ()
  "Killing a chat buffer applies idle with teardown as the reason."
  (let ((calls nil)
        (dir "/tmp/pi-coding-agent-test-activity-teardown/"))
    (pi-coding-agent-test-with-mock-session dir
      (let ((chat (get-buffer (pi-coding-agent--buffer-name :chat dir)))
            (input (get-buffer (pi-coding-agent--buffer-name :input dir)))
            (pi-coding-agent-activity-phase-functions
             (list (lambda (chat-buf input-buf old-phase new-phase reason)
                     (push (list chat-buf input-buf old-phase new-phase reason)
                           calls)))))
        (with-current-buffer chat
          (pi-coding-agent--set-activity-phase "running"))
        (setq calls nil)
        (kill-buffer chat)
        (pcase-let ((`(,seen-chat ,seen-input ,old-phase ,new-phase ,reason)
                     (cl-find-if (lambda (call)
                                   (and (eq (nth 4 call) 'teardown)
                                        (equal (nth 2 call) "running")
                                        (equal (nth 3 call) "idle")))
                                 calls)))
          (should (eq seen-chat chat))
          (should (or (null seen-input)
                      (eq seen-input input)))
          (should (equal old-phase "running"))
          (should (equal new-phase "idle"))
          (should (eq reason 'teardown)))))))

(ert-deftest pi-coding-agent-test-get-process-from-chat ()
  "Can get process from chat buffer."
  (let ((default-directory "/tmp/pi-coding-agent-test-proc1/")
        (fake-proc 'mock-process))
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
              ((symbol-function 'pi-coding-agent--start-process) (lambda (_) fake-proc))
              ((symbol-function 'pi-coding-agent--display-buffers) #'ignore))
      (unwind-protect
          (progn
            (pi-coding-agent)
            (with-current-buffer "*pi-coding-agent-chat:/tmp/pi-coding-agent-test-proc1/*"
              (should (eq (pi-coding-agent--get-process) fake-proc))))
        (ignore-errors (kill-buffer "*pi-coding-agent-chat:/tmp/pi-coding-agent-test-proc1/*"))
        (ignore-errors (kill-buffer "*pi-coding-agent-input:/tmp/pi-coding-agent-test-proc1/*"))))))

(ert-deftest pi-coding-agent-test-get-process-from-input ()
  "Can get process from input buffer via chat buffer."
  (let ((default-directory "/tmp/pi-coding-agent-test-proc2/")
        (fake-proc 'mock-process))
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
              ((symbol-function 'pi-coding-agent--start-process) (lambda (_) fake-proc))
              ((symbol-function 'pi-coding-agent--display-buffers) #'ignore))
      (unwind-protect
          (progn
            (pi-coding-agent)
            (with-current-buffer "*pi-coding-agent-input:/tmp/pi-coding-agent-test-proc2/*"
              (should (eq (pi-coding-agent--get-process) fake-proc))))
        (ignore-errors (kill-buffer "*pi-coding-agent-chat:/tmp/pi-coding-agent-test-proc2/*"))
        (ignore-errors (kill-buffer "*pi-coding-agent-input:/tmp/pi-coding-agent-test-proc2/*"))))))

(ert-deftest pi-coding-agent-test-display-buffers-uses-current-frame-window-list ()
  "`pi-coding-agent--display-buffers' should query windows in current frame only."
  (let ((root "/tmp/pi-coding-agent-test-display-frame-local/")
        (all-frames-args nil))
    (make-directory root t)
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
              ((symbol-function 'pi-coding-agent--start-process) (lambda (_) nil)))
      (unwind-protect
          (let* ((chat (pi-coding-agent--setup-session root nil))
                 (input (buffer-local-value 'pi-coding-agent--input-buffer chat))
                 (orig-get-buffer-window-list (symbol-function 'get-buffer-window-list)))
            (delete-other-windows)
            (cl-letf (((symbol-function 'get-buffer-window-list)
                       (lambda (buffer minibuf &optional all-frames)
                         (push all-frames all-frames-args)
                         (funcall orig-get-buffer-window-list buffer minibuf all-frames))))
              (pi-coding-agent--display-buffers chat input))
            (should-not (memq t all-frames-args)))
        (pi-coding-agent-test--kill-session-buffers root)
        (delete-other-windows)))))

(ert-deftest pi-coding-agent-test-chat-mode-map-binds-commands ()
  "Chat mode map binds abort, session, context, model, and info chords."
  (dolist (expected '(("C-c C-k" . pi-coding-agent-abort)
                      ("C-c C-n" . pi-coding-agent-new-session)
                      ("C-c C-r" . pi-coding-agent-resume-session)
                      ("C-c C-e" . pi-coding-agent-export-html)
                      ("C-c C-c" . pi-coding-agent-compact)
                      ("C-c C-m" . pi-coding-agent-select-model)
                      ("C-c C-t" . pi-coding-agent-cycle-thinking)
                      ("C-c C-y" . pi-coding-agent-copy-last-message)))
    (should (eq (lookup-key pi-coding-agent-chat-mode-map
                            (kbd (car expected)))
                (cdr expected)))))

(ert-deftest pi-coding-agent-test-display-buffers-soft-dedicates-input-window ()
  "Input window should be soft-dedicated so `display-buffer' skips it."
  (let ((root "/tmp/pi-coding-agent-test-dedicated/"))
    (make-directory root t)
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
              ((symbol-function 'pi-coding-agent--start-process) (lambda (_) nil)))
      (unwind-protect
          (let* ((chat (pi-coding-agent--setup-session root nil))
                 (input (buffer-local-value 'pi-coding-agent--input-buffer chat)))
            (delete-other-windows)
            (pi-coding-agent--display-buffers chat input)
            (should (eq 'side (window-dedicated-p
                               (get-buffer-window input)))))
        (pi-coding-agent-test--kill-session-buffers root)
        (delete-other-windows)))))

(ert-deftest pi-coding-agent-test-hide-session-windows-uses-current-frame-window-list ()
  "`pi-coding-agent--hide-session-windows' should query current frame windows only."
  (let ((root "/tmp/pi-coding-agent-test-hide-frame-local/")
        (all-frames-args nil))
    (make-directory root t)
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
              ((symbol-function 'pi-coding-agent--start-process) (lambda (_) nil)))
      (unwind-protect
          (progn
            (delete-other-windows)
            (switch-to-buffer "*scratch*")
            (setq default-directory root)
            (pi-coding-agent)
            (let ((chat (get-buffer (pi-coding-agent-test--chat-buffer-name root)))
                  (orig-get-buffer-window-list (symbol-function 'get-buffer-window-list)))
              (with-current-buffer chat
                (cl-letf (((symbol-function 'get-buffer-window-list)
                           (lambda (buffer minibuf &optional all-frames)
                             (push all-frames all-frames-args)
                             (funcall orig-get-buffer-window-list buffer minibuf all-frames))))
                  (pi-coding-agent--hide-session-windows)))
              (should-not (memq t all-frames-args))))
        (pi-coding-agent-test--kill-session-buffers root)
        (delete-other-windows)))))

;;; Chat Keymap

(ert-deftest pi-coding-agent-test-chat-mode-map-shell-command-at-point ()
  "The chat `!' key runs one file command without changing other actions."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent--set-chat-session-identity "/tmp/project/")
    (let ((inhibit-read-only t))
      (insert "src/report.el"))
    (goto-char (+ (point-min) 2))
    (let (prompt command command-directory)
      (cl-letf (((symbol-function 'read-shell-command)
                 (lambda (value)
                   (setq prompt value)
                   "file *"))
                ((symbol-function 'shell-command)
                 (lambda (value)
                   (setq command value
                         command-directory default-directory))))
        (let ((binding (key-binding (kbd "!"))))
          (should (eq binding #'pi-coding-agent-shell-command-at-point))
          (call-interactively binding)))
      (should (equal "! on src/report.el: " prompt))
      (should (equal "file /tmp/project/src/report.el" command))
      (should (equal "/tmp/project/" command-directory)))
    (should (eq (lookup-key pi-coding-agent-chat-mode-map (kbd "RET"))
                #'pi-coding-agent-visit-file))
    (should (eq (lookup-key pi-coding-agent-chat-mode-map
                            [remap push-button])
                #'pi-coding-agent--dispatch-button))
    (dolist (key '("&" "E" "o"))
      (should-not (lookup-key pi-coding-agent-chat-mode-map (kbd key))))))

;;; Startup Header

(ert-deftest pi-coding-agent-test-startup-header-shows-version ()
  "Startup header includes version."
  (let ((header (pi-coding-agent--format-startup-header)))
    (should (string-match-p "Pi" header))))

(ert-deftest pi-coding-agent-test-startup-header-shows-keybindings ()
  "Startup header includes key keybindings."
  (let ((header (pi-coding-agent--format-startup-header)))
    (should (string-match-p "C-c C-c" header))
    (should (string-match-p "send" header))))

(ert-deftest pi-coding-agent-test-startup-header-shows-pi-label ()
  "Startup header includes the product label."
  (let ((header (pi-coding-agent--format-startup-header)))
    (should (string-match-p "^Pi Coding Agent for Emacs$" header))))

(ert-deftest pi-coding-agent-test-extract-pi-version-from-clean-output ()
  "Extract the plain semantic version returned by pi."
  (should (equal (pi-coding-agent--extract-pi-version "0.79.1\n")
                 "0.79.1")))

(ert-deftest pi-coding-agent-test-extract-pi-version-from-stderr-style-output ()
  "Ignore npm warnings and extract the standalone pi version line."
  (should (equal (pi-coding-agent--extract-pi-version
                  "npm warn deprecated package@1.0.0: old\n0.79.1\n")
                 "0.79.1")))

(ert-deftest pi-coding-agent-test-extract-pi-version-returns-nil-for-unparseable-output ()
  "Unparseable version output should be harmless."
  (should-not (pi-coding-agent--extract-pi-version "npm warn only\n")))

(ert-deftest pi-coding-agent-test-pi-version-outdated-compares-segments-numerically ()
  "Compare pi versions numerically, not lexically."
  (should (pi-coding-agent--pi-version-outdated-p "0.79.0"))
  (should (pi-coding-agent--pi-version-outdated-p "0.80.99"))
  (should-not (pi-coding-agent--pi-version-outdated-p "0.81.0"))
  (should-not (pi-coding-agent--pi-version-outdated-p "0.81.1"))
  (should-not (pi-coding-agent--pi-version-outdated-p "1.0.0")))

(ert-deftest pi-coding-agent-test-finish-pi-version-process-parses-stderr ()
  "Version probing should accept pi versions printed to stderr."
  (let ((proc (start-process "pi-coding-agent-test-version" nil "cat"))
        (stdout-buf (generate-new-buffer " *pi-test-version-stdout*"))
        (stderr-buf (generate-new-buffer " *pi-test-version-stderr*"))
        (resolved-version nil))
    (unwind-protect
        (progn
          (with-current-buffer stderr-buf
            (insert "npm warn deprecated package@1.0.0: old\n0.79.1\n"))
          (process-put proc 'pi-coding-agent-version-callback
                       (lambda (version)
                         (setq resolved-version version)))
          (process-put proc 'pi-coding-agent-version-stdout-buf stdout-buf)
          (process-put proc 'pi-coding-agent-version-stderr-buf stderr-buf)
          (pi-coding-agent--finish-pi-version-process proc)
          (should (equal resolved-version "0.79.1"))
          (should-not (buffer-live-p stdout-buf))
          (should-not (buffer-live-p stderr-buf)))
      (when (process-live-p proc)
        (delete-process proc))
      (when (buffer-live-p stdout-buf)
        (kill-buffer stdout-buf))
      (when (buffer-live-p stderr-buf)
        (kill-buffer stderr-buf)))))

(ert-deftest pi-coding-agent-test-request-pi-version-async-waits-before-probe ()
  "Version lookup waits briefly before starting the probe process."
  (let ((scheduled-delay nil)
        (scheduled-directory nil)
        (resolved-version nil))
    (cl-letf (((symbol-function 'pi-coding-agent--run-pi-version-once-async)
               (lambda (callback &optional directory)
                 (setq scheduled-directory directory)
                 (funcall callback "0.79.1")))
              ((symbol-function 'run-at-time)
               (lambda (secs _repeat fn &rest args)
                 (setq scheduled-delay secs)
                 (apply fn args)
                 'mock-timer)))
      (let ((default-directory "/ssh:pi-host:/home/pi/project/"))
        (pi-coding-agent--request-pi-version-async
         (lambda (version)
           (setq resolved-version version)))))
    (should (= scheduled-delay pi-coding-agent--version-probe-delay))
    (should (equal scheduled-directory "/ssh:pi-host:/home/pi/project/"))
    (should (equal resolved-version "0.79.1"))))

(ert-deftest pi-coding-agent-test-run-pi-version-uses-default-directory-file-handler ()
  "Version probes let `default-directory' file handlers create the process."
  (let ((pi-coding-agent-executable '("pi"))
        (captured nil)
        (captured-default-directory nil)
        (dummy-proc (start-process "pi-coding-agent-test-version-capture" nil "cat")))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'make-process)
                     (lambda (&rest args)
                       (setq captured args
                             captured-default-directory default-directory)
                       dummy-proc)))
            (pi-coding-agent--run-pi-version-once-async
             #'ignore "/ssh:pi-host:/home/pi/project/"))
          (should (eq (plist-get captured :file-handler) t))
          (should (equal captured-default-directory
                         "/ssh:pi-host:/home/pi/project/"))
          (should (bufferp (plist-get captured :buffer)))
          (should (bufferp (plist-get captured :stderr))))
      (when-let* ((stdout-buf (plist-get captured :buffer)))
        (when (buffer-live-p stdout-buf)
          (kill-buffer stdout-buf)))
      (when-let* ((stderr-buf (plist-get captured :stderr)))
        (when (buffer-live-p stderr-buf)
          (kill-buffer stderr-buf)))
      (when (process-live-p dummy-proc)
        (delete-process dummy-proc)))))

(ert-deftest pi-coding-agent-test-probe-process-version-uses-chat-session-directory ()
  "Version probing uses the stable chat session directory."
  (let ((captured-default-directory nil))
    (with-temp-buffer
      (pi-coding-agent-chat-mode)
      (setq default-directory "/tmp/transcript/"
            pi-coding-agent--canonical-session-directory
            "/ssh:pi-host:/home/pi/project/")
      (cl-letf (((symbol-function 'pi-coding-agent--request-pi-version-async)
                 (lambda (_callback)
                   (setq captured-default-directory default-directory))))
        (pi-coding-agent--probe-process-version-async (current-buffer)))
      (should (equal captured-default-directory
                     "/ssh:pi-host:/home/pi/project/")))))

(ert-deftest pi-coding-agent-test-set-process-probes-version-for-current-process ()
  "Setting process starts version probe and stores result for current process."
  (let ((callback nil)
        (messages nil)
        (noninteractive nil)
        (proc (start-process "pi-coding-agent-test-proc" nil "cat")))
    (unwind-protect
        (with-temp-buffer
          (pi-coding-agent-chat-mode)
          (cl-letf (((symbol-function 'pi-coding-agent--request-pi-version-async)
                     (lambda (cb)
                       (setq callback cb)
                       nil))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (pi-coding-agent--set-process proc)
            (should callback)
            (funcall callback "0.79.1")
            (should (equal pi-coding-agent--process-version "0.79.1"))
            (should (equal (car messages) "Pi: version 0.79.1"))))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest pi-coding-agent-test-set-process-version-callback-uses-chat-buffer-context ()
  "Version callback updates chat buffer even when current buffer changed."
  (let ((callback nil)
        (messages nil)
        (noninteractive nil)
        (proc (start-process "pi-coding-agent-test-proc-a" nil "cat")))
    (unwind-protect
        (with-temp-buffer
          (pi-coding-agent-chat-mode)
          (let ((chat-buf (current-buffer)))
            (cl-letf (((symbol-function 'pi-coding-agent--request-pi-version-async)
                       (lambda (cb)
                         (setq callback cb)
                         nil))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) messages))))
              (pi-coding-agent--set-process proc)
              (with-temp-buffer
                (funcall callback "0.79.1"))
              (with-current-buffer chat-buf
                (should (equal pi-coding-agent--process-version "0.79.1")))
              (should (equal (car messages) "Pi: version 0.79.1")))))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest pi-coding-agent-test-probe-process-version-warns-when-pi-too-old ()
  "Version probe warns clearly for unsupported pi versions."
  (let ((callback nil)
        (warning-text nil)
        (noninteractive nil)
        (proc (start-process "pi-coding-agent-test-proc-old" nil "cat")))
    (unwind-protect
        (with-temp-buffer
          (pi-coding-agent-chat-mode)
          (cl-letf (((symbol-function 'pi-coding-agent--request-pi-version-async)
                     (lambda (cb)
                       (setq callback cb)
                       nil))
                    ((symbol-function 'message) #'ignore)
                    ((symbol-function 'display-warning)
                     (lambda (_type message &rest _)
                       (setq warning-text message))))
            (pi-coding-agent--set-process proc)
            (should callback)
            (funcall callback "0.79.0")
            (should (equal pi-coding-agent--process-version "0.79.0"))
            (should (string-match-p "0.79.0" warning-text))
            (should (string-match-p "0.81.0" warning-text))
            (should (string-match-p
                     "npm install -g @earendil-works/pi-coding-agent"
                     warning-text))
            (should-not (string-match-p
                         "npm install -g @earendil-works/pi-coding-agent@"
                         warning-text))))
      (when (process-live-p proc)
        (delete-process proc)))))

(ert-deftest pi-coding-agent-test-probe-process-version-does-not-warn-when-supported ()
  "Version probe accepts the minimum supported pi version."
  (let ((callback nil)
        (warning-called nil)
        (noninteractive nil)
        (proc (start-process "pi-coding-agent-test-proc-supported" nil "cat")))
    (unwind-protect
        (with-temp-buffer
          (pi-coding-agent-chat-mode)
          (cl-letf (((symbol-function 'pi-coding-agent--request-pi-version-async)
                     (lambda (cb)
                       (setq callback cb)
                       nil))
                    ((symbol-function 'message) #'ignore)
                    ((symbol-function 'display-warning)
                     (lambda (&rest _)
                       (setq warning-called t))))
            (pi-coding-agent--set-process proc)
            (should callback)
            (funcall callback "0.81.0")
            (should (equal pi-coding-agent--process-version "0.81.0"))
            (should-not warning-called)))
      (when (process-live-p proc)
        (delete-process proc)))))

;;; Copy Visible Text

(defmacro pi-coding-agent-test--with-chat-markup (markdown &rest body)
  "Insert MARKDOWN into a chat-mode buffer, fontify, then run BODY.
Buffer is read-only with `inhibit-read-only' used for insertion.
`font-lock-ensure' runs before BODY to apply invisible/display properties."
  (declare (indent 1) (debug (stringp body)))
  `(with-temp-buffer
     (pi-coding-agent-chat-mode)
     (let ((inhibit-read-only t))
       (insert ,markdown))
     (font-lock-ensure)
     ,@body))

(ert-deftest pi-coding-agent-test-visible-text-strips-bold-markers ()
  "visible-text strips invisible bold markers (**)."
  (pi-coding-agent-test--with-chat-markup "Hello **bold** world"
    (should (equal (pi-coding-agent--visible-text (point-min) (point-max))
                   "Hello bold world"))))

(ert-deftest pi-coding-agent-test-visible-text-strips-inline-code-backticks ()
  "visible-text strips invisible backticks around inline code."
  (pi-coding-agent-test--with-chat-markup "Use `foo` here"
    (should (equal (pi-coding-agent--visible-text (point-min) (point-max))
                   "Use foo here"))))

(ert-deftest pi-coding-agent-test-visible-text-strips-code-fences ()
  "visible-text strips invisible code fences and language label."
  (pi-coding-agent-test--with-chat-markup "```python\ndef foo():\n    pass\n```\n"
    (let ((result (pi-coding-agent--visible-text (point-min) (point-max))))
      (should (string-match-p "def foo" result))
      (should-not (string-match-p "```" result))
      (should-not (string-match-p "python" result)))))

(ert-deftest pi-coding-agent-test-visible-text-strips-setext-underline ()
  "visible-text strips setext underlines (hidden by md-ts-hide-markup)."
  (pi-coding-agent-test--with-chat-markup "Assistant\n=========\n\nHello\n"
    (let ((result (pi-coding-agent--visible-text (point-min) (point-max))))
      (should (string-match-p "Assistant" result))
      (should-not (string-match-p "=====" result))
      (should (string-match-p "Hello" result)))))

(ert-deftest pi-coding-agent-test-visible-text-strips-atx-heading-prefix ()
  "visible-text strips invisible ATX heading prefix characters."
  (pi-coding-agent-test--with-chat-markup "## Code Example\n\nSome text\n"
    (let ((result (pi-coding-agent--visible-text (point-min) (point-max))))
      (should (string-match-p "Code Example" result))
      (should (string-match-p "Some text" result))
      (should-not (string-match-p "^##" result)))))

(ert-deftest pi-coding-agent-test-visible-text-preserves-plain-text ()
  "visible-text preserves text that has no hidden markup."
  (pi-coding-agent-test--with-chat-markup "Just plain text with no markup"
    (should (equal (pi-coding-agent--visible-text (point-min) (point-max))
                   "Just plain text with no markup"))))

(ert-deftest pi-coding-agent-test-visible-text-position-map-preserves-source-envelope ()
  "Visible character indices map exactly across omitted property spans."
  (with-temp-buffer
    (insert "aXXbcYYd")
    (put-text-property 2 4 'invisible 'md-ts--markup)
    (put-text-property 6 8 'invisible 'md-ts--markup)
    (let ((at-boundary
           (pi-coding-agent--visible-text-with-position-map 1 9 6))
          (inside-hidden
           (pi-coding-agent--visible-text-with-position-map 1 9 7)))
      (should (equal "abcd" (plist-get at-boundary :text)))
      (should (equal [1 4 5 8] (plist-get at-boundary :positions)))
      (should (= 3 (plist-get at-boundary :index)))
      (should (= 3 (plist-get inside-hidden :index)))
      ;; Visible [1,3) is "bc" and maps to the real half-open envelope 4..6.
      (let ((positions (plist-get at-boundary :positions)))
        (should (equal (cons (aref positions 1)
                             (1+ (aref positions 2)))
                       '(4 . 6)))))))

(ert-deftest pi-coding-agent-test-copy-raw-markdown-defcustom-default ()
  "pi-coding-agent-copy-raw-markdown defcustom defaults to nil."
  (should (eq pi-coding-agent-copy-raw-markdown nil)))

(ert-deftest pi-coding-agent-test-project-trust-policy-default ()
  "Project trust policy defaults to approving project-local Pi inputs."
  (should (eq pi-coding-agent-project-trust-policy 'approve)))

(ert-deftest pi-coding-agent-test-hot-tail-turn-count-defcustom-defaults ()
  "Hot-tail turn count defaults to 3 headed turns."
  (should (= 3 pi-coding-agent-hot-tail-turn-count)))

(ert-deftest pi-coding-agent-test-extension-status-properties-apply-in-header-line ()
  "Extension status properties are applied by status key in the header line."
  (let ((pi-coding-agent-extension-status-faces
         '(("sub-status:usage" . (:foreground "#c6a0f6")))))
    (with-temp-buffer
      (pi-coding-agent-chat-mode)
      (setq pi-coding-agent--state '(:model "claude-sonnet-4")
            pi-coding-agent--extension-status
            '(("solveit-mode" . "⚡ concise")
              ("sub-status:usage" . "4h51m 1% · 9h9m 41%")))
      (let ((header (pi-coding-agent--header-line-string)))
        (should (string-match-p "⚡ concise · 4h51m 1%% · 9h9m 41%%"
                                (substring-no-properties header)))
        (should-not (get-text-property (string-match-p "⚡" header) 'face header))
        (should (equal (get-text-property (string-match-p "⚡" header)
                                          'help-echo header)
                       "solveit-mode"))
        (should (eq (get-text-property (string-match-p "⚡" header)
                                       'mouse-face header)
                    'highlight))
        (should (equal (get-text-property (string-match-p "4h" header) 'face header)
                       '(:foreground "#c6a0f6")))
        (should (equal (get-text-property (string-match-p "4h" header)
                                          'help-echo header)
                       "sub-status:usage"))
        (should (eq (get-text-property (string-match-p "4h" header)
                                       'mouse-face header)
                    'highlight))))))

(ert-deftest pi-coding-agent-test-kill-ring-save-strips-by-default ()
  "kill-ring-save strips hidden markup by default."
  (pi-coding-agent-test--with-chat-markup "Hello **bold** world"
    (kill-ring-save (point-min) (point-max))
    (should (equal (car kill-ring) "Hello bold world"))))

(ert-deftest pi-coding-agent-test-kill-ring-save-keeps-raw-when-enabled ()
  "When copy-raw-markdown is t, kill-ring-save keeps raw markdown."
  (pi-coding-agent-test--with-chat-markup "Hello **bold** world"
    (let ((pi-coding-agent-copy-raw-markdown t))
      (kill-ring-save (point-min) (point-max))
      (should (equal (car kill-ring) "Hello **bold** world")))))

;;; Chat Navigation Behavior

(ert-deftest pi-coding-agent-test-next-message-from-top ()
  "n from point-min reaches first You heading."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (should (looking-at "You · 10:00"))))

(ert-deftest pi-coding-agent-test-next-message-successive ()
  "Successive n reaches each You heading in order."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (should (looking-at "You · 10:00"))
    (pi-coding-agent-next-message)
    (should (looking-at "You · 10:05"))
    (pi-coding-agent-next-message)
    (should (looking-at "You · 10:10"))))

(ert-deftest pi-coding-agent-test-next-message-recognizes-full-date-heading ()
  "Message navigation recognizes full-date You headings."
  (with-temp-buffer
    (insert "Intro\n\nYou · 2026-06-13 10:05\n========================\nQuestion\n")
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (should (looking-at "You · 2026-06-13 10:05"))))

(ert-deftest pi-coding-agent-test-next-message-at-last ()
  "n at last You heading keeps point and shows message."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (pi-coding-agent-next-message)
    (pi-coding-agent-next-message)
    (should (looking-at "You · 10:10"))
    (let ((pos (point))
          (shown-message nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq shown-message (apply #'format fmt args)))))
        (pi-coding-agent-next-message))
      ;; Point stays on the last heading
      (should (= (point) pos))
      (should (equal shown-message "No more messages")))))

(ert-deftest pi-coding-agent-test-previous-message-from-last ()
  "p from last You heading reaches previous."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    ;; Navigate to last heading first
    (pi-coding-agent-next-message)
    (pi-coding-agent-next-message)
    (pi-coding-agent-next-message)
    (should (looking-at "You · 10:10"))
    (pi-coding-agent-previous-message)
    (should (looking-at "You · 10:05"))))

(ert-deftest pi-coding-agent-test-previous-message-at-first ()
  "p at first You heading keeps point and shows message."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (should (looking-at "You · 10:00"))
    (let ((pos (point))
          (shown-message nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq shown-message (apply #'format fmt args)))))
        (pi-coding-agent-previous-message))
      ;; Point stays on the first heading
      (should (= (point) pos))
      (should (equal shown-message "No previous message")))))

(ert-deftest pi-coding-agent-test-other-window-scroll-buffer-set-locally ()
  "Session setup stores `other-window-scroll-buffer' as input-local state."
  (let ((root "/tmp/pi-coding-agent-test-scroll-other/")
        (original-default (default-value 'other-window-scroll-buffer)))
    (make-directory root t)
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
              ((symbol-function 'pi-coding-agent--start-process) (lambda (_) nil))
              ((symbol-function 'pi-coding-agent--display-buffers) #'ignore))
      (unwind-protect
          (progn
            (let ((default-directory root))
              (pi-coding-agent))
            (let ((chat (get-buffer (pi-coding-agent-test--chat-buffer-name root)))
                  (input (get-buffer (pi-coding-agent-test--input-buffer-name root))))
              (with-current-buffer input
                (should (local-variable-p 'other-window-scroll-buffer))
                (should (eq other-window-scroll-buffer chat)))
              (should (eq (default-value 'other-window-scroll-buffer)
                          original-default))))
        (set-default 'other-window-scroll-buffer original-default)
        (pi-coding-agent-test--kill-session-buffers root)))))

(ert-deftest pi-coding-agent-test-other-window-for-scrolling-tracks-each-input-session ()
  "Each input buffer scrolls its own chat buffer."
  (let ((root-a "/tmp/pi-coding-agent-test-scroll-a/")
        (root-b "/tmp/pi-coding-agent-test-scroll-b/")
        (original-default (default-value 'other-window-scroll-buffer)))
    (make-directory root-a t)
    (make-directory root-b t)
    (cl-letf (((symbol-function 'project-current) (lambda (&rest _) nil))
              ((symbol-function 'pi-coding-agent--start-process) (lambda (_) nil))
              ((symbol-function 'pi-coding-agent--display-buffers) #'ignore))
      (unwind-protect
          (progn
            (let ((default-directory root-a))
              (pi-coding-agent))
            (let ((default-directory root-b))
              (pi-coding-agent))
            (let* ((chat-a (get-buffer (pi-coding-agent-test--chat-buffer-name root-a)))
                   (input-a (get-buffer (pi-coding-agent-test--input-buffer-name root-a)))
                   (chat-b (get-buffer (pi-coding-agent-test--chat-buffer-name root-b)))
                   (input-b (get-buffer (pi-coding-agent-test--input-buffer-name root-b))))
              (delete-other-windows)
              (switch-to-buffer chat-a)
              (let* ((chat-win-a (selected-window))
                     (input-win-a (split-window chat-win-a -10 'below))
                     (chat-win-b (split-window chat-win-a nil 'right))
                     input-win-b)
                (set-window-buffer input-win-a input-a)
                (set-window-buffer chat-win-b chat-b)
                (setq input-win-b (split-window chat-win-b -10 'below))
                (set-window-buffer input-win-b input-b)
                (select-window input-win-a)
                (should (eq (window-buffer (other-window-for-scrolling)) chat-a))
                (select-window input-win-b)
                (should (eq (window-buffer (other-window-for-scrolling)) chat-b)))))
        (set-default 'other-window-scroll-buffer original-default)
        (pi-coding-agent-test--kill-session-buffers root-a)
        (pi-coding-agent-test--kill-session-buffers root-b)))))

;;; Turn Detection

(ert-deftest pi-coding-agent-test-turn-index-on-first-heading ()
  "Turn index is 0 when point is on first You heading."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (should (= (pi-coding-agent--user-turn-index-at-point) 0))))

(ert-deftest pi-coding-agent-test-turn-index-in-first-body ()
  "Turn index is 0 when point is in first user message body."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (forward-line 2) ; skip heading + underline into body
    (should (= (pi-coding-agent--user-turn-index-at-point) 0))))

(ert-deftest pi-coding-agent-test-turn-index-on-underline ()
  "Turn index is 0 when point is on === underline of first You."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (forward-line 1) ; on ===
    (should (= (pi-coding-agent--user-turn-index-at-point) 0))))

(ert-deftest pi-coding-agent-test-turn-index-on-second-heading ()
  "Turn index is 1 on second You heading."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (pi-coding-agent-next-message)
    (should (= (pi-coding-agent--user-turn-index-at-point) 1))))

(ert-deftest pi-coding-agent-test-turn-index-on-assistant-heading ()
  "Turn index is index of preceding You when point is on Assistant heading."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    ;; Navigate to first You, then move into assistant section
    (pi-coding-agent-next-message)
    (forward-line 4) ; past heading + underline + body + blank → "Assistant"
    (should (looking-at "Assistant"))
    (should (= (pi-coding-agent--user-turn-index-at-point) 0))))

(ert-deftest pi-coding-agent-test-turn-index-in-assistant-body ()
  "Turn index is index of preceding You when point is in assistant response."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (pi-coding-agent-next-message)
    (forward-line 6) ; heading + underline + body + blank + Assistant + underline → response
    (should (looking-at "First answer"))
    (should (= (pi-coding-agent--user-turn-index-at-point) 0))))

(ert-deftest pi-coding-agent-test-turn-index-before-first-you ()
  "Turn index is nil before first You heading."
  (with-temp-buffer
    (pi-coding-agent-test--insert-chat-turns)
    (goto-char (point-min))
    (should-not (pi-coding-agent--user-turn-index-at-point))))

(ert-deftest pi-coding-agent-test-turn-index-empty-buffer ()
  "Turn index is nil in empty buffer."
  (with-temp-buffer
    (should-not (pi-coding-agent--user-turn-index-at-point))))

(ert-deftest pi-coding-agent-test-turn-index-no-false-match ()
  "Turn index ignores text starting with You without setext underline."
  (with-temp-buffer
    (insert "You mentioned something\nRegular text\n\n"
            "You · 10:00\n===========\nFirst question\n")
    (goto-char (point-min))
    ;; Point is on "You mentioned" which has no === underline
    (should-not (pi-coding-agent--user-turn-index-at-point))
    ;; Move to the real heading
    (goto-char (point-max))
    (should (= (pi-coding-agent--user-turn-index-at-point) 0))))

;;; You Heading Detection

(ert-deftest pi-coding-agent-test-heading-re-matches-plain-you ()
  "Heading regex matches bare `You' at start of line."
  (should (string-match-p pi-coding-agent--you-heading-re "You")))

(ert-deftest pi-coding-agent-test-heading-re-matches-you-with-timestamp ()
  "Heading regex matches `You · 22:10' at start of line."
  (should (string-match-p pi-coding-agent--you-heading-re "You · 22:10")))

(ert-deftest pi-coding-agent-test-heading-re-rejects-you-colon ()
  "Heading regex does not match `You:' (old broken pattern)."
  (should-not (string-match-p pi-coding-agent--you-heading-re "You: hello")))

(ert-deftest pi-coding-agent-test-heading-re-rejects-mid-line ()
  "Heading regex does not match `You' mid-line."
  (should-not (string-match-p pi-coding-agent--you-heading-re "  You · 22:10")))

(ert-deftest pi-coding-agent-test-heading-re-rejects-you-prefix ()
  "Heading regex does not match words starting with You like `Your'."
  (should-not (string-match-p pi-coding-agent--you-heading-re "Your code is fine")))

(ert-deftest pi-coding-agent-test-at-you-heading-p-true ()
  "Predicate returns t when on a valid You setext heading."
  (with-temp-buffer
    (insert "You · 22:10\n===========\n")
    (goto-char (point-min))
    (should (pi-coding-agent--at-you-heading-p))))

(ert-deftest pi-coding-agent-test-at-you-heading-p-no-underline ()
  "Predicate returns nil when You line lacks setext underline."
  (with-temp-buffer
    (insert "You · 22:10\nSome text\n")
    (goto-char (point-min))
    (should-not (pi-coding-agent--at-you-heading-p))))

(ert-deftest pi-coding-agent-test-at-you-heading-p-short-underline ()
  "Predicate returns t with minimum 3-char underline."
  (with-temp-buffer
    (insert "You\n===\n")
    (goto-char (point-min))
    (should (pi-coding-agent--at-you-heading-p))))

(ert-deftest pi-coding-agent-test-at-you-heading-p-wrong-line ()
  "Predicate returns nil when not on the heading line."
  (with-temp-buffer
    (insert "You · 22:10\n===========\nBody text\n")
    (goto-char (point-max))
    (forward-line -1)  ; on "Body text"
    (should-not (pi-coding-agent--at-you-heading-p))))

;;; Hot Tail

(ert-deftest pi-coding-agent-test-hot-tail-boundary-keeps-buffer-hot-when-few-turns ()
  "Buffers with at most N headed turns stay entirely hot."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((inhibit-read-only t))
      (insert "You · 10:00\n===========\nFirst question\n\n"
              "Assistant\n=========\nFirst answer\n\n"
              "You · 10:05\n===========\nSecond question\n"))
    (let ((pi-coding-agent-hot-tail-turn-count 3))
      (pi-coding-agent--update-hot-tail-boundary)
      (should (= (marker-position pi-coding-agent--hot-tail-start)
                 (point-min))))))

(ert-deftest pi-coding-agent-test-hot-tail-boundary-moves-to-nth-newest-heading ()
  "Hot tail starts at the Nth newest headed turn boundary."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((inhibit-read-only t))
      (insert "You · 10:00\n===========\nFirst question\n\n"
              "Assistant\n=========\nFirst answer\n\n"
              "You · 10:05\n===========\nSecond question\n\n"
              "Assistant\n=========\nSecond answer\n\n"
              "You · 10:10\n===========\nThird question\n"))
    (let ((pi-coding-agent-hot-tail-turn-count 3))
      (pi-coding-agent--update-hot-tail-boundary)
      (goto-char (marker-position pi-coding-agent--hot-tail-start))
      (should (looking-at "You · 10:05")))))

(ert-deftest pi-coding-agent-test-hot-tail-boundary-stops-after-recent-headings ()
  "Cold historical headings are not validated after the boundary is found."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((inhibit-read-only t))
      (dotimes (index 100)
        (insert (format "You · %03d\n===========\nQuestion\n\n" index)))
      (insert "Assistant\n=========\nAnswer\n"))
    (let ((pi-coding-agent-hot-tail-turn-count 3)
          (checks 0)
          (original (symbol-function 'pi-coding-agent--at-turn-heading-p)))
      (cl-letf (((symbol-function 'pi-coding-agent--at-turn-heading-p)
                 (lambda ()
                   (setq checks (1+ checks))
                   (funcall original))))
        (pi-coding-agent--update-hot-tail-boundary))
      (should (= checks 3))
      (goto-char (marker-position pi-coding-agent--hot-tail-start))
      (should (looking-at "You · 098")))))

(ert-deftest pi-coding-agent-test-hot-tail-boundary-zero-skips-heading-scan ()
  "A zero-sized hot tail moves to point-max without scanning headings."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((inhibit-read-only t))
      (insert "You\n===\nQuestion\n"))
    (let ((pi-coding-agent-hot-tail-turn-count 0)
          (checks 0))
      (cl-letf (((symbol-function 'pi-coding-agent--at-turn-heading-p)
                 (lambda () (setq checks (1+ checks)) t)))
        (pi-coding-agent--update-hot-tail-boundary))
      (should (= checks 0))
      (should (= (marker-position pi-coding-agent--hot-tail-start)
                 (point-max))))))

(ert-deftest pi-coding-agent-test-in-hot-tail-p-respects-boundary ()
  "Positions before the hot-tail marker are cold; marker and later are hot."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((inhibit-read-only t))
      (insert "You · 10:00\n===========\nFirst question\n\n"
              "Assistant\n=========\nFirst answer\n\n"
              "You · 10:05\n===========\nSecond question\n\n"
              "Assistant\n=========\nSecond answer\n\n"
              "You · 10:10\n===========\nThird question\n"))
    (let ((pi-coding-agent-hot-tail-turn-count 3))
      (pi-coding-agent--update-hot-tail-boundary)
      (should-not (pi-coding-agent--in-hot-tail-p (point-min)))
      (should (pi-coding-agent--in-hot-tail-p
               (marker-position pi-coding-agent--hot-tail-start))))))

;;; Executable Customization

(ert-deftest pi-coding-agent-test-check-pi-uses-executable ()
  "check-pi uses car of `pi-coding-agent-executable' for lookup."
  (let ((pi-coding-agent-executable '("npx" "pi"))
        looked-up-command
        remote-flag)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (cmd &optional remote)
                 (setq looked-up-command cmd
                       remote-flag remote)
                 (when (equal cmd "npx")
                   "/usr/bin/npx"))))
      (should (pi-coding-agent--check-pi))
      (should (equal looked-up-command "npx"))
      (should (eq remote-flag t)))))

(ert-deftest pi-coding-agent-test-check-pi-returns-nil-when-missing ()
  "check-pi returns nil when executable is not found."
  (let ((pi-coding-agent-executable '("nonexistent-binary")))
    (cl-letf (((symbol-function 'executable-find) (lambda (_cmd &optional _remote) nil)))
      (should-not (pi-coding-agent--check-pi)))))

(ert-deftest pi-coding-agent-test-check-pi-uses-remote-executable-find ()
  "Remote sessions should look for pi on the remote host."
  (let ((pi-coding-agent-executable '("pi"))
        (default-directory "/ssh:pi-host:/home/pi/project/")
        (calls nil))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (cmd &optional remote)
                 (push (list cmd remote default-directory) calls)
                 (and remote "/ssh:pi-host:/usr/bin/pi"))))
      (should (pi-coding-agent--check-pi))
      (should (member '("pi" t "/ssh:pi-host:/home/pi/project/") calls))
      (should-not (cl-find-if (lambda (call)
                                (and (equal (car call) "pi")
                                     (null (cadr call))))
                              calls)))))

(ert-deftest pi-coding-agent-test-check-pi-multi-hop-uses-full-prefix-candidates ()
  "Multi-hop remote dependency lookup builds candidates with the full route."
  (let ((pi-coding-agent-executable '("pi"))
        (exec-path '("/usr/local/bin" "/usr/bin" nil))
        (exec-suffixes '(""))
        (default-directory "/ssh:bastion|sudo:root@pi-host:/srv/project/")
        (checked nil))
    (cl-letf (((symbol-function 'exec-path)
               (lambda () exec-path))
              ((symbol-function 'executable-find)
               (lambda (&rest _)
                 (ert-fail "multi-hop lookup should not call executable-find")))
              ((symbol-function 'file-executable-p)
               (lambda (path)
                 (push path checked)
                 (equal path
                        "/ssh:bastion|sudo:root@pi-host:/usr/bin/pi"))))
      (should (pi-coding-agent--check-pi))
      (should (member "/ssh:bastion|sudo:root@pi-host:/usr/local/bin/pi"
                      checked))
      (should (member "/ssh:bastion|sudo:root@pi-host:/usr/bin/pi"
                      checked))
      (should-not (cl-some (lambda (path)
                             (string-prefix-p "/sudo:root@pi-host:" path))
                           checked)))))

(ert-deftest pi-coding-agent-test-check-pi-multi-hop-uses-remote-exec-path ()
  "Multi-hop dependency lookup asks TRAMP for the remote PATH entries."
  (let ((pi-coding-agent-executable '("pi"))
        (exec-path '("/local-only/bin"))
        (exec-suffixes '(""))
        (remote-dir "/ssh:bastion|sudo:root@pi-host:/srv/project/")
        (checked nil))
    (cl-letf (((symbol-function 'exec-path)
               (lambda ()
                 (should (equal default-directory remote-dir))
                 '("/opt/remote/bin")))
              ((symbol-function 'executable-find)
               (lambda (&rest _)
                 (ert-fail "multi-hop lookup should not call executable-find")))
              ((symbol-function 'file-executable-p)
               (lambda (path)
                 (push path checked)
                 (equal path
                        "/ssh:bastion|sudo:root@pi-host:/opt/remote/bin/pi"))))
      (let ((default-directory remote-dir))
        (should (pi-coding-agent--check-pi)))
      (should (equal checked
                     '("/ssh:bastion|sudo:root@pi-host:/opt/remote/bin/pi"))))))

(ert-deftest pi-coding-agent-test-check-dependencies-no-local-warning-for-remote-pi ()
  "Remote dependency checks should not warn just because local PATH lacks pi."
  (let ((pi-coding-agent-executable '("pi"))
        (default-directory "/ssh:pi-host:/home/pi/project/")
        (warning-text nil)
        (remote-lookup nil))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_cmd &optional remote)
                 (setq remote-lookup remote)
                 (and remote "/ssh:pi-host:/usr/bin/pi")))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _)
                 (setq warning-text msg)))
              ((symbol-function 'pi-coding-agent--maybe-install-essential-grammars)
               #'ignore)
              ((symbol-function 'pi-coding-agent--maybe-warn-incompatible-markdown-grammar)
               #'ignore)
              ((symbol-function 'pi-coding-agent--maybe-install-optional-grammars)
               #'ignore))
      (pi-coding-agent--check-dependencies)
      (should remote-lookup)
      (should-not warning-text))))

(ert-deftest pi-coding-agent-test-check-dependencies-warning-names-remote-path ()
  "Remote missing-pi warnings explain that the remote PATH was checked."
  (let ((pi-coding-agent-executable '("pi"))
        (warning-text nil))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (_cmd &optional _remote) nil))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq warning-text msg)))
              ((symbol-function 'pi-coding-agent--maybe-install-essential-grammars)
               #'ignore)
              ((symbol-function 'pi-coding-agent--maybe-warn-incompatible-markdown-grammar)
               #'ignore)
              ((symbol-function 'pi-coding-agent--maybe-install-optional-grammars)
               #'ignore))
      (pi-coding-agent--check-dependencies "/ssh:pi-host:/home/pi/project/")
      (should (string-match-p "remote PATH (/ssh:pi-host:)" warning-text))
      (should (string-match-p "npm install -g @earendil-works/pi-coding-agent" warning-text))
      (should-not (string-match-p "@earendil-works/pi-coding-agent@" warning-text)))))

(ert-deftest pi-coding-agent-test-check-dependencies-warning-names-multi-hop-remote-path ()
  "Remote missing-pi warnings preserve the full TRAMP route."
  (let ((pi-coding-agent-executable '("pi"))
        (exec-path '("/usr/bin"))
        (warning-text nil))
    (cl-letf (((symbol-function 'exec-path)
               (lambda () exec-path))
              ((symbol-function 'pi-coding-agent--remote-executable-file-p)
               (lambda (_path) nil))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq warning-text msg)))
              ((symbol-function 'pi-coding-agent--maybe-install-essential-grammars)
               #'ignore)
              ((symbol-function 'pi-coding-agent--maybe-warn-incompatible-markdown-grammar)
               #'ignore)
              ((symbol-function 'pi-coding-agent--maybe-install-optional-grammars)
               #'ignore))
      (pi-coding-agent--check-dependencies
       "/ssh:bastion|sudo:root@pi-host:/srv/project/")
      (should (string-match-p
               (regexp-quote "remote PATH (/ssh:bastion|sudo:root@pi-host:)")
               warning-text)))))

(ert-deftest pi-coding-agent-test-check-dependencies-uses-explicit-directory ()
  "An explicit dependency directory overrides the caller buffer context."
  (let ((checked-directory nil))
    (cl-letf (((symbol-function 'pi-coding-agent--check-pi)
               (lambda (&optional directory)
                 (setq checked-directory directory)
                 t))
              ((symbol-function 'pi-coding-agent--maybe-install-essential-grammars)
               #'ignore)
              ((symbol-function 'pi-coding-agent--maybe-warn-incompatible-markdown-grammar)
               #'ignore)
              ((symbol-function 'pi-coding-agent--maybe-install-optional-grammars)
               #'ignore))
      (pi-coding-agent--check-dependencies "/ssh:pi-host:/home/pi/project/")
      (should (equal checked-directory "/ssh:pi-host:/home/pi/project/")))))

(ert-deftest pi-coding-agent-test-executable-default-value ()
  "Default value of pi-coding-agent-executable is (\"pi\")."
  (should (equal (default-value 'pi-coding-agent-executable) '("pi"))))

(ert-deftest pi-coding-agent-test-check-dependencies-names-executable ()
  "Warning message includes the actual executable name."
  (let ((pi-coding-agent-executable '("my-custom-pi"))
        (warning-text nil))
    (cl-letf (((symbol-function 'executable-find) (lambda (_cmd &optional _remote) nil))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq warning-text msg))))
      (pi-coding-agent--check-dependencies)
      (should (string-match-p "my-custom-pi" warning-text))
      (should (string-match-p
               "npm install -g @earendil-works/pi-coding-agent"
               warning-text))
      (should-not (string-match-p
                   "npm install -g @earendil-works/pi-coding-agent@"
                   warning-text)))))

;;; Essential Grammar Install Prompt (markdown + markdown-inline)

(ert-deftest pi-coding-agent-test-essential-grammars-ignore-optional-gaps ()
  "Only Markdown grammars should count as essential for chat rendering."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (lang &rest _)
               (memq lang '(markdown markdown-inline)))))
    (should-not (pi-coding-agent--missing-essential-grammars))))

(ert-deftest pi-coding-agent-test-missing-essential-grammars-detected ()
  "Detect when markdown or markdown-inline grammars are missing."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (lang &rest _)
               (not (memq lang '(markdown markdown-inline))))))
    (should (equal '(markdown markdown-inline)
                   (pi-coding-agent--missing-essential-grammars)))))

(ert-deftest pi-coding-agent-test-no-missing-essential-grammars ()
  "Return nil when both essential grammars are installed."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (_lang &rest _) t)))
    (should-not (pi-coding-agent--missing-essential-grammars))))

(ert-deftest pi-coding-agent-test-essential-grammars-auto-install ()
  "Auto-install essential grammars without prompting when action is `auto'."
  (let ((installed-langs nil)
        (noninteractive nil)
        (pi-coding-agent-essential-grammar-action 'auto))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (not (memq lang '(markdown markdown-inline)))))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (lang &optional _out-dir)
                 (push lang installed-langs)))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-essential-grammars)
      (should (memq 'markdown installed-langs))
      (should (memq 'markdown-inline installed-langs)))))

(ert-deftest pi-coding-agent-test-essential-grammars-prompt-accept ()
  "Install essential grammars when action is `prompt' and user accepts."
  (let ((installed-langs nil)
        (noninteractive nil)
        (pi-coding-agent-essential-grammar-action 'prompt))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (not (memq lang '(markdown markdown-inline)))))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (lang &optional _out-dir)
                 (push lang installed-langs)))
              ((symbol-function 'y-or-n-p) (lambda (_prompt) t))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-essential-grammars)
      (should (memq 'markdown installed-langs))
      (should (memq 'markdown-inline installed-langs)))))

(ert-deftest pi-coding-agent-test-essential-grammars-prompt-decline ()
  "Warn without installing when action is `prompt' and user declines."
  (let ((installed nil)
        (warning-message nil)
        (noninteractive nil)
        (pi-coding-agent-essential-grammar-action 'prompt))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (not (memq lang '(markdown markdown-inline)))))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (_lang &optional _out-dir)
                 (setq installed t)))
              ((symbol-function 'y-or-n-p) (lambda (_prompt) nil))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq warning-message msg)))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-essential-grammars)
      (should-not installed)
      (should (stringp warning-message))
      (should (string-match-p "not installed" warning-message)))))

(ert-deftest pi-coding-agent-test-essential-grammars-warn-only ()
  "Only warn when action is `warn' — never attempt installation."
  (let ((installed nil)
        (warning-message nil)
        (noninteractive nil)
        (pi-coding-agent-essential-grammar-action 'warn))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (not (memq lang '(markdown markdown-inline)))))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (_lang &optional _out-dir)
                 (setq installed t)))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq warning-message msg)))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-essential-grammars)
      (should-not installed)
      (should (stringp warning-message))
      (should (string-match-p "not installed" warning-message)))))

(ert-deftest pi-coding-agent-test-essential-grammars-error-without-cc ()
  "Show clear error when C compiler is not available."
  (let ((noninteractive nil)
        (error-message nil)
        (pi-coding-agent-essential-grammar-action 'auto))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (not (memq lang '(markdown markdown-inline)))))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (_lang &optional _out-dir)
                 (error "Cannot find suitable compiler")))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq error-message msg)))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-essential-grammars)
      (should (stringp error-message))
      (should (string-match-p "C compiler" error-message)))))

(ert-deftest pi-coding-agent-test-essential-grammars-no-install-in-batch ()
  "Never install essential grammars in batch mode."
  (let ((noninteractive t)
        (installed nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (not (memq lang '(markdown markdown-inline)))))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (_lang &optional _out-dir)
                 (setq installed t))))
      (pi-coding-agent--maybe-install-essential-grammars)
      (should-not installed))))

;;; Markdown Grammar Compatibility

(ert-deftest pi-coding-agent-test-incompatible-markdown-grammar-detected ()
  "Detect an installed Markdown grammar that lacks required table nodes."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (_lang &rest _) t))
            ((symbol-function 'pi-coding-agent--markdown-grammar-compatible-p)
             (lambda () nil)))
    (should (pi-coding-agent--markdown-grammar-incompatible-p))))

(ert-deftest pi-coding-agent-test-missing-markdown-grammar-not-incompatible ()
  "Missing Markdown grammar is handled by the missing-essential path."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (_lang &rest _) nil))
            ((symbol-function 'pi-coding-agent--markdown-grammar-compatible-p)
             (lambda () nil)))
    (should-not (pi-coding-agent--markdown-grammar-incompatible-p))))

(ert-deftest pi-coding-agent-test-incompatible-markdown-grammar-warns-once ()
  "Warn once when the loaded Markdown grammar is incompatible."
  (let ((noninteractive nil)
        (pi-coding-agent--markdown-grammar-warning-done nil)
        (warnings nil))
    (cl-letf (((symbol-function 'pi-coding-agent--markdown-grammar-incompatible-p)
               (lambda () t))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (push msg warnings))))
      (pi-coding-agent--maybe-warn-incompatible-markdown-grammar)
      (pi-coding-agent--maybe-warn-incompatible-markdown-grammar)
      (should (= 1 (length warnings)))
      (should (string-match-p "Incompatible Markdown" (car warnings)))
      (should (string-match-p "treesit-extra-load-path" (car warnings))))))

;;; Grammar Recipe Validation

(ert-deftest pi-coding-agent-test-grammar-recipes-all-registered ()
  "All grammar recipes are registered in `treesit-language-source-alist'.
Catches accidentally dropped or malformed entries."
  (dolist (recipe pi-coding-agent-grammar-recipes)
    (let ((lang (car recipe)))
      (should (assq lang treesit-language-source-alist)))))

(ert-deftest pi-coding-agent-test-grammar-recipes-have-required-fields ()
  "Every recipe has LANG, URL, and REVISION.  SOURCE-DIR is optional."
  (dolist (recipe pi-coding-agent-grammar-recipes)
    (should (symbolp (nth 0 recipe)))      ; LANG
    (should (stringp (nth 1 recipe)))      ; URL
    (should (string-prefix-p "https://" (nth 1 recipe)))
    (should (stringp (nth 2 recipe)))))    ; REVISION

(ert-deftest pi-coding-agent-test-grammar-recipes-source-dir-entries ()
  "Recipes needing SOURCE-DIR have it set (monorepos with subdirectories)."
  (let ((ts-recipe (assq 'typescript treesit-language-source-alist))
        (tsx-recipe (assq 'tsx treesit-language-source-alist))
        (php-recipe (assq 'php treesit-language-source-alist)))
    ;; These share repos with other parsers — SOURCE-DIR is required
    (should (equal (nth 3 ts-recipe) "typescript/src"))
    (should (equal (nth 3 tsx-recipe) "tsx/src"))
    (should (equal (nth 3 php-recipe) "php/src"))))

;;; Optional Grammar Install Prompt (embedded languages)

(ert-deftest pi-coding-agent-test-missing-optional-grammars-detected ()
  "Detect missing optional grammars from recipe list."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (lang &rest _)
               (memq lang '(python bash)))))
    (let ((missing (pi-coding-agent--missing-optional-grammars)))
      ;; python and bash are installed, rest should be missing
      (should-not (memq 'python missing))
      (should-not (memq 'bash missing))
      (should-not (memq 'markdown missing))
      (should-not (memq 'markdown-inline missing))
      (should (memq 'javascript missing))
      (should (memq 'rust missing)))))

(ert-deftest pi-coding-agent-test-optional-grammars-offer-install ()
  "Offer to install optional grammars when missing."
  (let ((pi-coding-agent--grammar-prompt-done nil)
        (pi-coding-agent-grammar-declined-set nil)
        (noninteractive nil)
        (installed-langs nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (memq lang '(markdown markdown-inline python))))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt) t))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (lang &optional _out-dir)
                 (push lang installed-langs)))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-optional-grammars)
      ;; Should have installed some grammars (not python, already present)
      (should installed-langs)
      (should-not (memq 'python installed-langs))
      (should (memq 'javascript installed-langs)))))

(ert-deftest pi-coding-agent-test-optional-grammars-decline-persists ()
  "Declining optional grammars saves the missing set via customize."
  (let ((pi-coding-agent--grammar-prompt-done nil)
        (pi-coding-agent-grammar-declined-set nil)
        (noninteractive nil)
        (saved-var nil)
        (saved-val nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (memq lang '(markdown markdown-inline))))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt) nil))
              ((symbol-function 'customize-save-variable)
               (lambda (var val)
                 (setq saved-var var saved-val val)
                 (set var val)))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-optional-grammars)
      (should (eq saved-var 'pi-coding-agent-grammar-declined-set))
      ;; Saved the full set of missing grammars
      (should (memq 'javascript saved-val))
      (should (memq 'rust saved-val)))))

(ert-deftest pi-coding-agent-test-optional-grammars-no-repeat-in-session ()
  "No re-prompt after already prompted this session."
  (let ((pi-coding-agent--grammar-prompt-done t)
        (pi-coding-agent-grammar-declined-set nil)
        (noninteractive nil)
        (prompted nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (memq lang '(markdown markdown-inline))))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt) (setq prompted t))))
      (pi-coding-agent--maybe-install-optional-grammars)
      (should-not prompted))))

(ert-deftest pi-coding-agent-test-optional-grammars-no-prompt-when-all-installed ()
  "No prompt when all optional grammars are already installed."
  (let ((pi-coding-agent--grammar-prompt-done nil)
        (pi-coding-agent-grammar-declined-set nil)
        (noninteractive nil)
        (prompted nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (_lang &rest _) t))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt) (setq prompted t))))
      (pi-coding-agent--maybe-install-optional-grammars)
      (should-not prompted))))

(ert-deftest pi-coding-agent-test-optional-grammars-no-prompt-in-batch ()
  "Never prompt for optional grammars in batch mode."
  (let ((pi-coding-agent--grammar-prompt-done nil)
        (pi-coding-agent-grammar-declined-set nil)
        (noninteractive t)
        (prompted nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (memq lang '(markdown markdown-inline))))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt) (setq prompted t))))
      (pi-coding-agent--maybe-install-optional-grammars)
      (should-not prompted))))

(ert-deftest pi-coding-agent-test-optional-grammars-cc-failure-reports ()
  "Report failure with actionable error when compiler is missing."
  (let ((pi-coding-agent--grammar-prompt-done nil)
        (pi-coding-agent-grammar-declined-set nil)
        (noninteractive nil)
        (install-attempts 0)
        (warning-text nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (memq lang '(markdown markdown-inline))))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt) t))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (_lang &optional _out-dir)
                 (cl-incf install-attempts)
                 (error "Cannot find suitable compiler")))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq warning-text msg)))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-optional-grammars)
      (should (= install-attempts 1))
      (should (stringp warning-text))
      (should (string-match-p "C compiler" warning-text)))))

(ert-deftest pi-coding-agent-test-optional-grammars-prompt-mentions-command ()
  "The prompt mentions M-x pi-coding-agent-install-grammars."
  (let ((pi-coding-agent--grammar-prompt-done nil)
        (pi-coding-agent-grammar-declined-set nil)
        (noninteractive nil)
        (prompt-text nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (memq lang '(markdown markdown-inline python))))
              ((symbol-function 'y-or-n-p)
               (lambda (prompt) (setq prompt-text prompt) nil))
              ((symbol-function 'customize-save-variable) #'ignore)
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-optional-grammars)
      (should (stringp prompt-text))
      (should (string-match-p "pi-coding-agent-install-grammars" prompt-text)))))

;;; Stickiness: Decline persists, new grammars re-prompt

(ert-deftest pi-coding-agent-test-optional-grammars-decline-suppresses-permanently ()
  "After declining, same missing set on next startup does NOT re-prompt."
  (let ((pi-coding-agent--grammar-prompt-done nil)
        (pi-coding-agent-grammar-declined-set nil)
        (noninteractive nil)
        (prompt-count 0))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (memq lang '(markdown markdown-inline))))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt)
                 (cl-incf prompt-count)
                 nil))
              ((symbol-function 'customize-save-variable)
               (lambda (var val) (set var val)))
              ((symbol-function 'message) #'ignore))
      ;; First session: user declines
      (pi-coding-agent--maybe-install-optional-grammars)
      (should (= prompt-count 1))
      (should pi-coding-agent-grammar-declined-set)
      ;; Simulate Emacs restart: reset session flag, keep persisted set
      (setq pi-coding-agent--grammar-prompt-done nil)
      ;; Second session: same missing grammars — no prompt
      (pi-coding-agent--maybe-install-optional-grammars)
      (should (= prompt-count 1)))))

(ert-deftest pi-coding-agent-test-optional-grammars-new-grammar-reprompts ()
  "Adding a new grammar to recipes re-prompts even after a prior decline.
Simulates: user declined when javascript/rust were missing, then
a new grammar (e.g., `zig') appears in the missing set."
  (let ((pi-coding-agent--grammar-prompt-done nil)
        ;; Prior decline covered javascript and rust only
        (pi-coding-agent-grammar-declined-set '(javascript rust))
        (noninteractive nil)
        (prompted nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 ;; javascript, rust, AND go are all missing
                 (memq lang '(markdown markdown-inline))))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt) (setq prompted t) nil))
              ((symbol-function 'customize-save-variable)
               (lambda (var val) (set var val)))
              ((symbol-function 'message) #'ignore))
      ;; `go' is missing but not in declined-set → re-prompt
      (pi-coding-agent--maybe-install-optional-grammars)
      (should prompted))))

(ert-deftest pi-coding-agent-test-optional-grammars-accept-does-not-persist ()
  "Accepting the install offer does not persist a declined set."
  (let ((pi-coding-agent--grammar-prompt-done nil)
        (pi-coding-agent-grammar-declined-set nil)
        (noninteractive nil)
        (customize-called nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (lang &rest _)
                 (memq lang '(markdown markdown-inline))))
              ((symbol-function 'y-or-n-p)
               (lambda (_prompt) t))
              ((symbol-function 'treesit-install-language-grammar)
               (lambda (_lang &optional _out-dir) nil))
              ((symbol-function 'customize-save-variable)
               (lambda (&rest _) (setq customize-called t)))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--maybe-install-optional-grammars)
      (should-not customize-called)
      (should-not pi-coding-agent-grammar-declined-set))))

;;; Install Helper: pi-coding-agent--install-grammars

(ert-deftest pi-coding-agent-test-install-grammars-returns-count ()
  "install-grammars returns number of successfully installed grammars."
  (cl-letf (((symbol-function 'treesit-install-language-grammar)
             (lambda (_lang &optional _out-dir) nil))
            ((symbol-function 'message) #'ignore))
    (should (= (pi-coding-agent--install-grammars '(python rust go)) 3))))

(ert-deftest pi-coding-agent-test-install-grammars-empty-list ()
  "install-grammars with empty list returns 0."
  (should (= (pi-coding-agent--install-grammars '()) 0)))

(ert-deftest pi-coding-agent-test-install-grammars-failure-returns-partial-count ()
  "install-grammars returns count of grammars installed before failure."
  (let ((warning-text nil))
    (cl-letf (((symbol-function 'treesit-install-language-grammar)
               (lambda (lang &optional _out-dir)
                 (when (eq lang 'rust)
                   (error "cc: not found"))))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq warning-text msg)))
              ((symbol-function 'message) #'ignore))
      ;; python succeeds (idx=1), rust fails (idx=2, returned as 1)
      (should (= (pi-coding-agent--install-grammars '(python rust go)) 1))
      (should (string-match-p "rust" warning-text))
      (should (string-match-p "1/3" warning-text)))))

(ert-deftest pi-coding-agent-test-install-grammars-names-failing-grammar ()
  "install-grammars warning identifies which grammar failed."
  (let ((warning-text nil))
    (cl-letf (((symbol-function 'treesit-install-language-grammar)
               (lambda (lang &optional _out-dir)
                 (when (eq lang 'go)
                   (error "compilation failed"))))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq warning-text msg)))
              ((symbol-function 'message) #'ignore))
      (pi-coding-agent--install-grammars '(python rust go))
      (should (string-match-p "`go'" warning-text)))))

;;; Installed Optional Grammars

(ert-deftest pi-coding-agent-test-installed-optional-grammars ()
  "installed-optional-grammars returns only grammars that are available."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (lang &rest _)
               (memq lang '(python rust)))))
    (let ((installed (pi-coding-agent--installed-optional-grammars)))
      (should (memq 'python installed))
      (should (memq 'rust installed))
      (should-not (memq 'javascript installed)))))

;;; Interactive Command: M-x pi-coding-agent-install-grammars

(ert-deftest pi-coding-agent-test-install-grammars-command-all-installed ()
  "Interactive command shows message when all grammars are installed."
  (let ((msg nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (_lang &rest _) t))
              ((symbol-function 'pi-coding-agent--markdown-grammar-compatible-p)
               (lambda () t))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (pi-coding-agent-install-grammars)
      (should (string-match-p "installed" msg))
      (should (string-match-p "✓" msg)))))

(ert-deftest pi-coding-agent-test-install-grammars-command-shows-status-buffer ()
  "Interactive command creates status buffer listing missing grammars."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (lang &rest _)
               (memq lang '(markdown markdown-inline python))))
            ((symbol-function 'pi-coding-agent--markdown-grammar-compatible-p)
             (lambda () t))
            ((symbol-function 'pop-to-buffer)
             #'ignore))
    (unwind-protect
        (progn
          (pi-coding-agent-install-grammars)
          (let ((buf (get-buffer "*pi-coding-agent-grammars*")))
            (should buf)
            (with-current-buffer buf
              ;; Has missing grammars listed
              (should (string-match-p "Missing" (buffer-string)))
              (should (string-match-p "javascript" (buffer-string)))
              ;; Has installed grammars listed
              (should (string-match-p "Installed" (buffer-string)))
              (should (string-match-p "python" (buffer-string)))
              ;; Has keybinding hint
              (should (string-match-p "Press.*i.*to install" (buffer-string)))
              ;; Is in special-mode (read-only)
              (should (derived-mode-p 'special-mode)))))
      (when-let* ((buf (get-buffer "*pi-coding-agent-grammars*")))
        (kill-buffer buf)))))

(ert-deftest pi-coding-agent-test-install-grammars-command-shows-essential-missing ()
  "Interactive command highlights missing essential grammars prominently."
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (_lang &rest _) nil))
            ((symbol-function 'pi-coding-agent--markdown-grammar-compatible-p)
             (lambda () t))
            ((symbol-function 'pop-to-buffer)
             #'ignore))
    (unwind-protect
        (progn
          (pi-coding-agent-install-grammars)
          (let ((buf (get-buffer "*pi-coding-agent-grammars*")))
            (should buf)
            (with-current-buffer buf
              (should (string-match-p "ESSENTIAL" (buffer-string)))
              (should (string-match-p "markdown" (buffer-string))))))
      (when-let* ((buf (get-buffer "*pi-coding-agent-grammars*")))
        (kill-buffer buf)))))

(ert-deftest pi-coding-agent-test-install-grammars-command-warns-incompatible-markdown ()
  "Interactive command warns when an installed Markdown grammar is incompatible."
  (let ((warning-text nil)
        (msg nil))
    (cl-letf (((symbol-function 'treesit-language-available-p)
               (lambda (_lang &rest _) t))
              ((symbol-function 'pi-coding-agent--markdown-grammar-compatible-p)
               (lambda () nil))
              ((symbol-function 'display-warning)
               (lambda (_type msg &rest _) (setq warning-text msg)))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (pi-coding-agent-install-grammars)
      (should (string-match-p "Incompatible Markdown" warning-text))
      (should-not msg))))

;;; CI Install Script Smoke Test

(ert-deftest pi-coding-agent-test-ci-install-script-loads ()
  "The CI grammar install script loads without error.
Catches wiring bugs like requiring deleted modules."
  ;; Just load it — if the requires are broken, this errors.
  ;; We mock the install loop to avoid actually compiling grammars.
  (cl-letf (((symbol-function 'treesit-language-available-p)
             (lambda (_lang &rest _) t))
            ((symbol-function 'message) #'ignore))
    ;; Tests run from the project root (Makefile sets load-path to ".")
    (load (expand-file-name "scripts/install-ts-grammars.el") nil t t)))

;;; check-dependencies

(ert-deftest pi-coding-agent-test-check-dependencies-calls-grammar-checks ()
  "check-dependencies invokes grammar install and compatibility checks."
  (let ((essential-called nil)
        (compatibility-called nil)
        (optional-called nil))
    (cl-letf (((symbol-function 'pi-coding-agent--check-pi) (lambda (&optional _directory) t))
              ((symbol-function 'pi-coding-agent--maybe-install-essential-grammars)
               (lambda () (setq essential-called t)))
              ((symbol-function 'pi-coding-agent--maybe-warn-incompatible-markdown-grammar)
               (lambda () (setq compatibility-called t)))
              ((symbol-function 'pi-coding-agent--maybe-install-optional-grammars)
               (lambda () (setq optional-called t))))
      (pi-coding-agent--check-dependencies)
      (should essential-called)
      (should compatibility-called)
      (should optional-called))))

;;; State response

(ert-deftest pi-coding-agent-test-session-busy-includes-prompt-start-wait ()
  "A locally pending prompt keeps the session busy before Pi echoes events."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((generation (pi-coding-agent--begin-prompt-start-wait)))
      (setq pi-coding-agent--status 'idle)
      (should (pi-coding-agent--prompt-start-current-p generation))
      (should (pi-coding-agent--session-busy-p (current-buffer))))))

(ert-deftest pi-coding-agent-test-session-busy-includes-session-transition ()
  "An in-flight session switch keeps the session busy."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (setq pi-coding-agent--status 'idle)
    (let ((generation (pi-coding-agent--begin-session-transition 'mock-proc)))
      (should (pi-coding-agent--session-transition-active-p (current-buffer)))
      (should (pi-coding-agent--session-busy-p (current-buffer)))
      (pi-coding-agent--finish-session-transition generation)
      (should-not (pi-coding-agent--session-transition-active-p
                   (current-buffer))))))

(ert-deftest pi-coding-agent-test-apply-state-response-normalizes-remote-session-file ()
  "Applying state anchors inbound sessionFile paths in the chat session dir."
  (let ((chat-buf (generate-new-buffer "*test-state-remote-session-file*")))
    (unwind-protect
        (with-current-buffer chat-buf
          (pi-coding-agent-chat-mode)
          (pi-coding-agent--set-chat-session-identity
           "/ssh:pi-host:/home/pi/project/")
          (pi-coding-agent--apply-state-response
           chat-buf
           '(:success t :data (:isStreaming :false
                               :isCompacting :false
                               :sessionId "remote-session"
                               :sessionFile "/home/pi/.pi/sessions/current.jsonl")))
          (should (equal (plist-get pi-coding-agent--state :session-file)
                         "/ssh:pi-host:/home/pi/.pi/sessions/current.jsonl")))
      (kill-buffer chat-buf))))

(ert-deftest pi-coding-agent-test-apply-state-response-ignores-nul-session-file ()
  "Applying state does not store unsafe sessionFile as a navigable path."
  (let ((chat-buf (generate-new-buffer "*test-state-nul-session-file*")))
    (unwind-protect
        (with-current-buffer chat-buf
          (pi-coding-agent-chat-mode)
          (let ((bad (concat "/tmp/a" (string ?\0) "b.jsonl")))
            (pi-coding-agent--apply-state-response
             chat-buf
             (list :success t
                   :data (list :isStreaming :false
                               :isCompacting :false
                               :sessionId "nul-session"
                               :sessionFile bad)))
            (should (equal (plist-get pi-coding-agent--state :session-id)
                           "nul-session"))
            (should-not (plist-get pi-coding-agent--state :session-file))))
      (kill-buffer chat-buf))))

(ert-deftest pi-coding-agent-test-apply-state-response-keeps-local-prompt-start-busy ()
  "Stale idle get_state must not erase local prompt preflight state."
  (let ((chat-buf (generate-new-buffer "*test-state-local-prompt-start*")))
    (unwind-protect
        (with-current-buffer chat-buf
          (pi-coding-agent-chat-mode)
          (let ((generation (pi-coding-agent--begin-prompt-start-wait)))
            (setq pi-coding-agent--status 'sending
                  pi-coding-agent--state '(:session-id "same-session"))
            (pi-coding-agent--apply-state-response
             chat-buf
             '(:success t :data (:isStreaming :false
                                 :isCompacting :false
                                 :sessionId "same-session"
                                 :sessionFile "/tmp/same.jsonl")))
            (should (pi-coding-agent--prompt-start-current-p generation))
            (should (eq pi-coding-agent--status 'sending))
            (should (eq (plist-get pi-coding-agent--state :status) 'sending))
            (should (pi-coding-agent--session-busy-p chat-buf))))
      (kill-buffer chat-buf))))

(ert-deftest pi-coding-agent-test-apply-state-response-preserves-extension-ui-warnings-without-session-change ()
  "Applying state keeps unsupported UI warnings within the same pi session."
  (let ((chat-buf (generate-new-buffer "*test-state-same-session*")))
    (unwind-protect
        (progn
          (with-current-buffer chat-buf
            (pi-coding-agent-chat-mode)
            (setq pi-coding-agent--state nil
                  pi-coding-agent--unsupported-extension-ui-methods-warned
                  '("setWidget")))
          (pi-coding-agent--apply-state-response
           chat-buf
           '(:success t :data (:isStreaming :false
                               :sessionId "new-session"
                               :sessionFile "/tmp/new.jsonl")))
          (with-current-buffer chat-buf
            (should (equal pi-coding-agent--unsupported-extension-ui-methods-warned
                           '("setWidget"))))
          (with-current-buffer chat-buf
            (setq pi-coding-agent--unsupported-extension-ui-methods-warned
                  '("setWidget")))
          (pi-coding-agent--apply-state-response
           chat-buf
           '(:success t :data (:isStreaming :false
                               :sessionId "new-session"
                               :sessionFile "/tmp/newer.jsonl")))
          (with-current-buffer chat-buf
            (should (equal pi-coding-agent--unsupported-extension-ui-methods-warned
                           '("setWidget")))))
      (kill-buffer chat-buf))))

(ert-deftest pi-coding-agent-test-apply-state-response-resets-extension-ui-warnings-on-session-change ()
  "Applying state clears unsupported UI warnings when the pi session changes."
  (let ((chat-buf (generate-new-buffer "*test-state-session-change*")))
    (unwind-protect
        (progn
          (with-current-buffer chat-buf
            (pi-coding-agent-chat-mode)
            (setq pi-coding-agent--state '(:session-id "old-session")
                  pi-coding-agent--unsupported-extension-ui-methods-warned
                  '("setWidget")))
          (pi-coding-agent--apply-state-response
           chat-buf
           '(:success t :data (:isStreaming :false
                               :sessionId "new-session"
                               :sessionFile "/tmp/new.jsonl")))
          (with-current-buffer chat-buf
            (should (equal (plist-get pi-coding-agent--state :session-id)
                           "new-session"))
            (should (null pi-coding-agent--unsupported-extension-ui-methods-warned))))
      (kill-buffer chat-buf))))

;;; Input Window Height (integer and float ratio)

(ert-deftest pi-coding-agent-test-input-height-integer-returns-configured-value ()
  "Integer setting returns that many lines when window is large enough."
  (let ((pi-coding-agent-input-window-height 10)
        (window-min-height 4))
    (should (= (pi-coding-agent--input-height-for-window-height 40) 10))))

(ert-deftest pi-coding-agent-test-input-height-integer-clamps-to-max ()
  "Integer setting clamps when window is too small."
  (let ((pi-coding-agent-input-window-height 10)
        (window-min-height 4))
    (should (= (pi-coding-agent--input-height-for-window-height 12) 8))))

(ert-deftest pi-coding-agent-test-input-height-float-computes-ratio ()
  "Float setting computes height as fraction of total."
  (let ((pi-coding-agent-input-window-height 0.3)
        (window-min-height 4))
    (should (= (pi-coding-agent--input-height-for-window-height 40) 12))))

(ert-deftest pi-coding-agent-test-input-height-float-clamps-to-min ()
  "Float setting clamps up to window-min-height for tiny ratios."
  (let ((pi-coding-agent-input-window-height 0.05)
        (window-min-height 4))
    (should (= (pi-coding-agent--input-height-for-window-height 40) 4))))

(ert-deftest pi-coding-agent-test-input-height-float-clamps-to-max ()
  "Float setting clamps down to preserve chat min-height."
  (let ((pi-coding-agent-input-window-height 0.9)
        (window-min-height 4))
    (should (= (pi-coding-agent--input-height-for-window-height 40) 36))))

(ert-deftest pi-coding-agent-test-input-height-float-small-window ()
  "Float ratio on a small total still respects min heights."
  (let ((pi-coding-agent-input-window-height 0.3)
        (window-min-height 4))
    (should (= (pi-coding-agent--input-height-for-window-height 10) 4))))

;;; Dynamic ratio rebalancing

(defmacro pi-coding-agent-test-with-split-layout (&rest body)
  "Execute BODY with a chat/input window pair.
Binds `chat-win' and `input-win' for use in BODY."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (pi-coding-agent-chat-mode)
     (let ((input-buf (generate-new-buffer " *test-input*")))
       (unwind-protect
           (progn
             (setq-local pi-coding-agent--input-buffer input-buf)
             (delete-other-windows)
             (switch-to-buffer (current-buffer))
             (let* ((input-win (split-window nil -10 'below))
                    (chat-win (selected-window)))
               (set-window-buffer input-win input-buf)
               ,@body))
         (when (buffer-live-p input-buf)
           (kill-buffer input-buf))))))

(ert-deftest pi-coding-agent-test-rebalance-adjusts-float-ratio ()
  "Rebalance resizes input window to match float ratio."
  (let ((pi-coding-agent-input-window-height 0.3))
    (pi-coding-agent-test-with-split-layout
      (pi-coding-agent--rebalance-input-window chat-win input-win)
      (let* ((total (+ (window-total-height chat-win)
                       (window-total-height input-win)))
             (expected (pi-coding-agent--input-height-for-window-height total)))
        (should (= (window-total-height input-win) expected))))))

(ert-deftest pi-coding-agent-test-rebalance-skips-integer-height ()
  "Rebalance is a no-op when height is an integer."
  (let ((pi-coding-agent-input-window-height 10))
    (pi-coding-agent-test-with-split-layout
      (let ((before (window-total-height input-win)))
        (pi-coding-agent--rebalance-input-window chat-win input-win)
        (should (= (window-total-height input-win) before))))))

(ert-deftest pi-coding-agent-test-chat-mode-adds-size-change-hook ()
  "Chat mode installs the window-size-change rebalance hook."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (should (memq #'pi-coding-agent--maybe-rebalance-windows
                  window-size-change-functions))
    (should (memq #'pi-coding-agent--maybe-settle-frame-following-windows
                  window-size-change-functions))))

(ert-deftest pi-coding-agent-test-obsolete-scroll-setting-warns-once ()
  "The removed block-reanchor setting produces one process-level warning."
  (let ((pi-coding-agent--legacy-scroll-warning-shown nil)
        (warnings 0))
    (cl-progv '(pi-coding-agent-streaming-scroll-context-lines) '(2)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (&rest _args) (cl-incf warnings))))
        (with-temp-buffer
          (pi-coding-agent-chat-mode))
        (with-temp-buffer
          (pi-coding-agent-chat-mode))))
    (should (= warnings 1))))

(ert-deftest pi-coding-agent-test-unset-obsolete-scroll-setting-does-not-warn ()
  "The default obsolete setting stays silent."
  (let ((pi-coding-agent--legacy-scroll-warning-shown nil)
        (warnings 0))
    (cl-progv '(pi-coding-agent-streaming-scroll-context-lines) '(nil)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (&rest _args) (cl-incf warnings))))
        (with-temp-buffer
          (pi-coding-agent-chat-mode))))
    (should (zerop warnings))))

(ert-deftest pi-coding-agent-test-tail-settle-nil-and-zero-use-natural-path ()
  "Nil and zero padding only update window point through native following."
  (dolist (padding '(nil 0))
    (pi-coding-agent-test-with-split-layout
      (let ((inhibit-read-only t))
        (insert "tail"))
      (setq-local pi-coding-agent-follow-tail-padding-lines padding)
      (set-window-vscroll chat-win 1)
      (cl-letf (((symbol-function 'recenter)
                 (lambda (&rest _args)
                   (ert-fail "Natural following must not recenter")))
                ((symbol-function 'set-window-vscroll)
                 (lambda (&rest _args)
                   (ert-fail "Natural following must preserve pixel vscroll"))))
        (pi-coding-agent--settle-following-window chat-win))
      (should (= (window-point chat-win) (point-max))))))

(ert-deftest pi-coding-agent-test-tail-settle-clamps-small-windows ()
  "One-row windows use natural following and taller windows clamp padding."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 20)
        (insert (format "line %d\n" index))))
    (setq-local pi-coding-agent-follow-tail-padding-lines 2)
    (dolist (height '(1 2 3 4 5))
      (let (recenter-arg)
        (cl-letf (((symbol-function 'window-body-height)
                   (lambda (_window &optional _pixelwise) height))
                  ((symbol-function 'frame-visible-p) (lambda (_frame) t))
                  ((symbol-function 'vertical-motion)
                   (lambda (lines &rest _args) lines))
                  ((symbol-function 'count-screen-lines)
                   (lambda (&rest _args)
                     (ert-fail
                      "Tail settlement must not scan the full transcript")))
                  ((symbol-function 'recenter)
                   (lambda (arg &optional _redisplay)
                     (setq recenter-arg arg)))
                  ((symbol-function 'set-window-vscroll) #'ignore))
          (pi-coding-agent--settle-following-window chat-win))
        (if (= height 1)
            (should-not recenter-arg)
          (should (= recenter-arg
                     (- (1+ (min 2 (1- height)))))))))))

(ert-deftest pi-coding-agent-test-tail-settle-keeps-short-transcript-at-top ()
  "Positive padding does not push a short transcript to the window bottom."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (insert "one\ntwo\nthree"))
    (setq-local pi-coding-agent-follow-tail-padding-lines 2)
    (cl-letf (((symbol-function 'recenter)
               (lambda (&rest _args)
                 (ert-fail "Short transcripts must keep natural top layout"))))
      (pi-coding-agent--settle-following-window chat-win))
    (should (= (window-start chat-win) (point-min)))
    (should (= (window-point chat-win) (point-max)))))

(ert-deftest pi-coding-agent-test-hidden-frame-defers-tail-measurement ()
  "Positive padding on a hidden frame avoids all visual-line measurement."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (insert "tail"))
    (setq-local pi-coding-agent-follow-tail-padding-lines 2)
    (cl-letf (((symbol-function 'frame-visible-p) (lambda (_frame) nil))
              ((symbol-function 'vertical-motion)
               (lambda (&rest _args)
                 (ert-fail "Hidden frames must not measure visual lines")))
              ((symbol-function 'count-screen-lines)
               (lambda (&rest _args)
                 (ert-fail "Hidden frames must not measure visual lines")))
              ((symbol-function 'recenter)
               (lambda (&rest _args)
                 (ert-fail "Hidden frames must not recenter"))))
      (pi-coding-agent--settle-following-window chat-win))
    (should (= (window-point chat-win) (point-max)))))

(ert-deftest pi-coding-agent-test-visible-frame-recovers-deferred-tail-settle ()
  "A visible-frame notification settles geometry deferred while hidden."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 40)
        (insert (format "line %d\n" index))))
    (setq-local pi-coding-agent-follow-tail-padding-lines 2)
    (let ((visible nil)
          recenter-arg
          (before pi-coding-agent--tail-settle-count))
      (cl-letf (((symbol-function 'frame-visible-p)
                 (lambda (_frame) (and visible t)))
                ((symbol-function 'vertical-motion)
                 (lambda (lines &rest _args) lines))
                ((symbol-function 'recenter)
                 (lambda (arg &optional _redisplay)
                   (setq recenter-arg arg)))
                ((symbol-function 'set-window-vscroll) #'ignore))
        (pi-coding-agent--settle-following-window chat-win)
        (should-not recenter-arg)
        (setq visible t)
        (pi-coding-agent--maybe-settle-frame-following-windows
         (window-frame chat-win)))
      (should (= recenter-arg -3))
      (should (= pi-coding-agent--tail-settle-count (+ before 2))))))

(ert-deftest pi-coding-agent-test-tail-settle-signature-detects-real-change ()
  "Recorded geometry becomes stale when the configured padding changes."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (insert "tail"))
    (pi-coding-agent--settle-following-window chat-win)
    (should-not
     (pi-coding-agent--following-window-settle-stale-p chat-win))
    (setq-local pi-coding-agent-follow-tail-padding-lines 2)
    (should
     (pi-coding-agent--following-window-settle-stale-p chat-win))))

(ert-deftest pi-coding-agent-test-tail-signature-lives-in-unified-state ()
  "Tail settlement does not create a second viewport window parameter."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (insert "tail"))
    (pi-coding-agent--settle-following-window chat-win)
    (should
     (pi-coding-agent--viewport-state-p
      (window-parameter
       chat-win pi-coding-agent--viewport-state-parameter)))
    (should-not
     (window-parameter chat-win 'pi-coding-agent-tail-settle-signature))
    (should-not
     (window-parameter
      chat-win 'pi-coding-agent-streaming-scroll-generation))))

(ert-deftest pi-coding-agent-test-obsolete-viewport-parameters-cleared-on-load ()
  "Pre-unification parameters are cleared without removing unified state."
  (pi-coding-agent-test-with-split-layout
    (let ((state (pi-coding-agent--viewport-window-state chat-win))
          (parameters
           '(pi-coding-agent-streaming-scroll-generation
             pi-coding-agent-tail-settle-signature
             pi-reading-chat
             pi-reading-follow
             pi-reading-new
             pi-reading-seen)))
      (dolist (parameter parameters)
        (set-window-parameter chat-win parameter t))
      (pi-coding-agent--clear-obsolete-scroll-window-parameters)
      (dolist (parameter parameters)
        (should-not (window-parameter chat-win parameter)))
      (should
       (eq state
           (window-parameter
            chat-win pi-coding-agent--viewport-state-parameter))))))

(ert-deftest pi-coding-agent-test-hidden-reading-transaction-skips-line-measurement ()
  "A hidden reading window is marked dirty without visual-line work."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 40)
        (insert (format "line %d\n" index))))
    (set-window-point chat-win (point-min))
    (pi-coding-agent--viewport-reconcile-window chat-win)
    (cl-letf (((symbol-function 'frame-visible-p) (lambda (_frame) nil))
              ((symbol-function 'count-screen-lines)
               (lambda (&rest _args)
                 (ert-fail "Hidden transactions must not measure visual lines")))
              ((symbol-function 'vertical-motion)
               (lambda (&rest _args)
                 (ert-fail "Hidden transactions must not measure visual lines")))
              ((symbol-function 'recenter)
               (lambda (&rest _args)
                 (ert-fail "Hidden transactions must not recenter"))))
      (let ((inhibit-read-only t))
        (pi-coding-agent--with-scroll-preservation
          (goto-char (point-max))
          (insert "new output\n"))))
    (should
     (eq (pi-coding-agent--viewport-state-dirty-reason
          (pi-coding-agent--viewport-window-state chat-win))
         'hidden))))

(ert-deftest pi-coding-agent-test-tail-settle-signature-ignores-manual-scroll ()
  "Content and manual scroll changes do not request resize settlement."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 40)
        (insert (format "line %d\n" index))))
    (pi-coding-agent--settle-following-window chat-win)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert "changed\n"))
    (set-window-start chat-win (point-min))
    (set-window-vscroll chat-win 1)
    (should-not
     (pi-coding-agent--following-window-settle-stale-p chat-win))))

(ert-deftest pi-coding-agent-test-tail-settle-reentrancy-guard ()
  "A nested settle request cannot mutate geometry or increment its count."
  (pi-coding-agent-test-with-split-layout
    (let ((before pi-coding-agent--tail-settle-count)
          (pi-coding-agent--settling-following-window t))
      (pi-coding-agent--settle-following-window chat-win)
      (should (= pi-coding-agent--tail-settle-count before)))))

(ert-deftest pi-coding-agent-test-viewport-transaction-nests-once ()
  "Nested viewport transactions capture and settle only at depth zero."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (insert "context\n"))
    (set-window-point chat-win (point-max))
    (setq-local pi-coding-agent--viewport-transaction-capture-count 0
                pi-coding-agent--viewport-transaction-settle-count 0)
    (let ((inhibit-read-only t))
      (pi-coding-agent--with-viewport-transaction
        (pi-coding-agent--viewport-note-mutation 'outer)
        (pi-coding-agent--with-viewport-transaction
          (pi-coding-agent--viewport-note-mutation 'inner)
          (goto-char (point-max))
          (insert "reply\n"))))
    (should (= pi-coding-agent--viewport-transaction-capture-count 1))
    (should (= pi-coding-agent--viewport-transaction-settle-count 1))
    (should (= pi-coding-agent--viewport-transaction-depth 0))
    (should-not pi-coding-agent--viewport-transaction-captures)
    (should-not pi-coding-agent--viewport-transaction-dirty-windows)
    (should-not pi-coding-agent--viewport-transaction-replacements)))

(ert-deftest pi-coding-agent-test-viewport-reading-transaction-measures-once ()
  "An established reading window measures its row once before each mutation."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 80)
        (insert (format "line %02d\n" index))))
    (set-window-start chat-win (point-min))
    (set-window-point chat-win 17)
    (pi-coding-agent--viewport-reconcile-window chat-win)
    (let ((measurements 0)
          (measure (symbol-function 'count-screen-lines))
          (inhibit-read-only t))
      (cl-letf (((symbol-function 'count-screen-lines)
                 (lambda (&rest args)
                   (cl-incf measurements)
                   (apply measure args))))
        (pi-coding-agent--with-viewport-transaction
          (should (= measurements 1))
          (goto-char (point-max))
          (insert "reply\n")
          (pi-coding-agent--viewport-note-mutation 'append))
        (should (= measurements 2)))
      (should (= (window-point chat-win) 17)))))

(ert-deftest pi-coding-agent-test-viewport-reading-capture-reuses-markers ()
  "Reading captures retain markers while refreshing positions and metadata."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 80)
        (insert (format "line %02d\n" index))))
    (set-window-point chat-win 17)
    (pi-coding-agent--viewport-reconcile-window chat-win)
    (let* ((state (pi-coding-agent--viewport-window-state chat-win))
           (point-marker
            (pi-coding-agent--viewport-state-point-marker state))
           (start-marker
            (pi-coding-agent--viewport-state-start-marker state)))
      (setf (pi-coding-agent--viewport-state-replacements state)
            '((1 9 0 1)))
      (set-window-start chat-win 9)
      (set-window-point chat-win 33)
      (pi-coding-agent--viewport-reconcile-window chat-win)
      (should (eq point-marker
                  (pi-coding-agent--viewport-state-point-marker state)))
      (should (eq start-marker
                  (pi-coding-agent--viewport-state-start-marker state)))
      (should (eq (marker-buffer point-marker) (current-buffer)))
      (should (eq (marker-buffer start-marker) (current-buffer)))
      (should (= (marker-position point-marker) 33))
      (should (= (marker-position start-marker) 9))
      (should (= (pi-coding-agent--viewport-state-saved-point state) 33))
      (should (= (pi-coding-agent--viewport-state-saved-start state) 9))
      (should (= (pi-coding-agent--viewport-state-point-row state)
                 (count-screen-lines 9 33 nil chat-win)))
      (should-not (pi-coding-agent--viewport-state-replacements state)))))

(ert-deftest pi-coding-agent-test-viewport-replacement-restores-deleted-anchors ()
  "Deleted reading point and start use the registered replacement fallback."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 80)
        (insert (format "line %02d\n" index))))
    (let (start end)
      (save-excursion
        (goto-char (point-min))
        (forward-line 10)
        (setq start (point))
        (forward-line 10)
        (setq end (point)))
      (set-window-start chat-win start)
      (set-window-point chat-win (+ start 10))
      (pi-coding-agent--viewport-reconcile-window chat-win)
      (let ((old-size (- end start))
            (inhibit-read-only t))
        (pi-coding-agent--with-viewport-transaction
          (delete-region start end)
          (goto-char start)
          (insert "replacement\n")
          (pi-coding-agent--viewport-register-replacement
           start end (- (length "replacement\n") old-size) start)))
      (should (= (window-point chat-win) start))
      (should (= (window-start chat-win) start))
      (let ((state (pi-coding-agent--viewport-window-state chat-win)))
        (should (= (marker-position
                    (pi-coding-agent--viewport-state-point-marker state))
                   start))
        (should (= (marker-position
                    (pi-coding-agent--viewport-state-start-marker state))
                   start))))))

(ert-deftest pi-coding-agent-test-viewport-maps-later-replacement-fallback ()
  "A later replacement fallback includes deltas from earlier regions."
  (with-temp-buffer
    (insert (make-string 100 ?x))
    (let ((pi-coding-agent--viewport-transaction-replacements
           '((30 40 -5 30)
             (10 20 5 10))))
      (should (= (pi-coding-agent--viewport-map-replaced-position 35) 35))
      (should (= (pi-coding-agent--viewport-map-replaced-position 50) 50)))))

(ert-deftest pi-coding-agent-test-hidden-reading-anchors-advance-per-transaction ()
  "Hidden anchors are advanced per text version, not by deferred raw mappings."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 80)
        (insert (format "line %02d\n" index))))
    (let ((chat-buffer (current-buffer))
          visible reading-start reading-point
          first-start first-end second-start second-end)
      (save-excursion
        (goto-char (point-min))
        (forward-line 25)
        (setq reading-start (point))
        (forward-line 5)
        (setq reading-point (point))
        (goto-char (point-min))
        (forward-line 5)
        (setq first-start (point))
        (forward-line 5)
        (setq first-end (point)))
      (set-window-start chat-win reading-start)
      (set-window-point chat-win reading-point)
      (pi-coding-agent--viewport-reconcile-window chat-win)
      (select-window input-win)
      (with-current-buffer chat-buffer
        (cl-letf (((symbol-function 'frame-visible-p)
                   (lambda (_frame) (and visible t))))
          (let ((inhibit-read-only t)
                (old-size (- first-end first-start)))
            (pi-coding-agent--with-viewport-transaction
              (delete-region first-start first-end)
              (goto-char first-start)
              (insert (make-string 80 ?a))
              (pi-coding-agent--viewport-register-replacement
               first-start first-end (- 80 old-size) first-start)))
          (let* ((state (pi-coding-agent--viewport-window-state chat-win))
                 (point (pi-coding-agent--viewport-state-saved-point state)))
            (setq second-start (- point 2)
                  second-end (+ point 2)))
          (let ((inhibit-read-only t))
            (pi-coding-agent--with-viewport-transaction
              (delete-region second-start second-end)
              (goto-char second-start)
              (insert "x")
              (pi-coding-agent--viewport-register-replacement
               second-start second-end -3 second-start)))
          (let ((state (pi-coding-agent--viewport-window-state chat-win)))
            (should (= (pi-coding-agent--viewport-state-saved-point state)
                       second-start))
            (should (= (marker-position
                        (pi-coding-agent--viewport-state-point-marker state))
                       second-start)))
          (setq visible t)
          (pi-coding-agent--viewport-settle-stale-window chat-win)))
      (should (= (window-point chat-win) second-start)))))

(ert-deftest pi-coding-agent-test-viewport-transaction-cleans-nonlocal-exits ()
  "Errors, quits, and throws cannot leak viewport transaction state."
  (pi-coding-agent-test-with-split-layout
    (dolist (kind '(error quit throw))
      (pcase kind
        ('error
         (should-error
          (pi-coding-agent--with-viewport-transaction
            (pi-coding-agent--viewport-note-mutation kind)
            (error "expected"))))
        ('quit
         (should
          (condition-case nil
              (progn
                (pi-coding-agent--with-viewport-transaction
                  (pi-coding-agent--viewport-note-mutation kind)
                  (signal 'quit nil))
                nil)
            (quit t))))
        ('throw
         (should
          (eq 'escaped
              (catch 'viewport-test
                (pi-coding-agent--with-viewport-transaction
                  (pi-coding-agent--viewport-note-mutation kind)
                  (throw 'viewport-test 'escaped)))))))
      (should (= pi-coding-agent--viewport-transaction-depth 0))
      (should-not pi-coding-agent--viewport-transaction-captures)
      (should-not pi-coding-agent--viewport-transaction-dirty-windows)
      (should-not pi-coding-agent--viewport-transaction-replacements)
      (should-not inhibit-redisplay))))

(ert-deftest pi-coding-agent-test-viewport-state-self-heals-at-tail ()
  "Command and scroll hooks synchronize reading/following without mode-line writes."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 40)
        (insert (format "line %d\n" index))))
    (set-window-point chat-win (point-min))
    (pi-coding-agent--viewport-window-scrolled
     chat-win (window-start chat-win))
    (should
     (eq (plist-get (pi-coding-agent-viewport-state chat-win) :mode)
         'reading))
    (set-window-point chat-win (point-max))
    (pi-coding-agent--viewport-post-command)
    (should
     (plist-get (pi-coding-agent-viewport-state chat-win) :following))))

(ert-deftest pi-coding-agent-test-viewport-internal-settle-does-not-change-mode ()
  "Internal settlement geometry is not interpreted as user navigation."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (insert "history\n"))
    (set-window-point chat-win (point-min))
    (let ((state (pi-coding-agent--viewport-window-state chat-win)))
      (pi-coding-agent--viewport-enter-reading state t)
      (set-window-point chat-win (point-max))
      (setf (pi-coding-agent--viewport-state-settling state) t)
      (pi-coding-agent--viewport-reconcile-window chat-win)
      (should (eq (pi-coding-agent--viewport-state-mode state) 'reading))
      (setf (pi-coding-agent--viewport-state-settling state) nil)
      (pi-coding-agent--viewport-reconcile-window chat-win)
      (should (eq (pi-coding-agent--viewport-state-mode state) 'following)))))

(ert-deftest pi-coding-agent-test-viewport-prunes-deleted-window-markers ()
  "Deleting a window releases its registered reading anchors."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 40)
        (insert (format "line %d\n" index))))
    (let* ((original-state
            (pi-coding-agent--viewport-window-state chat-win))
           (extra-window (split-window chat-win nil 'right))
           state point-marker)
      (set-window-buffer extra-window (current-buffer))
      (set-window-point extra-window (point-min))
      (pi-coding-agent--viewport-reconcile-window extra-window)
      (setq state (pi-coding-agent--viewport-window-state extra-window)
            point-marker
            (pi-coding-agent--viewport-state-point-marker state))
      (should-not (eq state original-state))
      (should
       (eq original-state
           (window-parameter
            chat-win pi-coding-agent--viewport-state-parameter)))
      (should (marker-position point-marker))
      (delete-window extra-window)
      (pi-coding-agent--viewport-prune-dead-windows)
      (should-not (marker-position point-marker))
      (should-not (memq state pi-coding-agent--viewport-state-registry)))))

(ert-deftest pi-coding-agent-test-viewport-window-notifications-settle-once ()
  "Visibility and selection notifications converge after one effective settle."
  (pi-coding-agent-test-with-split-layout
    (let ((inhibit-read-only t))
      (dotimes (index 40)
        (insert (format "line %d\n" index))))
    (set-window-point chat-win (point-max))
    (pi-coding-agent--settle-following-window chat-win)
    (let* ((state (pi-coding-agent--viewport-window-state chat-win))
           (before pi-coding-agent--tail-settle-count))
      (setf (pi-coding-agent--viewport-state-dirty-reason state) 'content)
      (pi-coding-agent--viewport-window-state-changed)
      (should (= pi-coding-agent--tail-settle-count (1+ before)))
      (save-selected-window
        (select-window input-win)
        (pi-coding-agent--viewport-window-state-changed)
        (select-window chat-win)
        (pi-coding-agent--viewport-window-state-changed))
      (should (= pi-coding-agent--tail-settle-count (1+ before)))
      (should-not (pi-coding-agent--viewport-state-dirty-reason state)))))

;;; Cached Fixed Progress

(ert-deftest pi-coding-agent-test-progress-default-and-effective-preferences ()
  "Progress defaults to legacy, independently of tool and thinking preferences."
  (should (eq (eval (car (get 'pi-coding-agent-output-progress-display
                            'standard-value)) t) 'legacy))
  (let ((pi-coding-agent-output-progress-display 'segmented)
        (pi-coding-agent-tool-activity-display 'summary)
        (pi-coding-agent-thinking-display 'visible))
    (with-temp-buffer
      (pi-coding-agent-chat-mode)
      (should (pi-coding-agent--segmented-progress-p))
      (should (eq pi-coding-agent--tool-activity-display 'summary))
      (should (eq (pi-coding-agent--thinking-display-mode) 'visible))
      (let ((pi-coding-agent-output-progress-display 'legacy))
        (pi-coding-agent--reset-session-state)
        (should (pi-coding-agent--segmented-progress-p))
        (pi-coding-agent--set-output-progress-display 'legacy)
        (should-not (pi-coding-agent--segmented-progress-p))))))

(ert-deftest pi-coding-agent-test-progress-semantic-cache-no-io ()
  "Equal deltas neither resample the clock nor redraw, and display has no IO."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent--set-output-progress-display 'segmented)
    (let ((clock 10.0) (samples 0) (redraws 0))
      (cl-letf (((symbol-function 'float-time)
                 (lambda (&rest _) (cl-incf samples) clock))
                ((symbol-function 'force-mode-line-update)
                 (lambda (&rest _) (cl-incf redraws)))
                ((symbol-function 'pi-coding-agent--refresh-header)
                 (lambda (&rest _) (ert-fail "stats refresh")))
                ((symbol-function 'pi-coding-agent--rpc-async)
                 (lambda (&rest _) (ert-fail "RPC")))
                ((symbol-function 'run-at-time)
                 (lambda (&rest _) (ert-fail "timer")))
                ((symbol-function 'run-with-timer)
                 (lambda (&rest _) (ert-fail "timer"))))
        (pi-coding-agent--progress-start)
        (setq clock 12.0)
        (pi-coding-agent--set-activity-phase "replying")
        (should (= (pi-coding-agent--progress-elapsed) 2.0))
        (let ((before-samples samples) (before-redraws redraws))
          (dotimes (_ 100)
            (pi-coding-agent--set-activity-phase "replying")
            (pi-coding-agent--update-progress nil))
          (should (= before-samples samples))
          (cl-letf (((symbol-function 'insert-file-contents)
                     (lambda (&rest _) (ert-fail "file IO")))
                    ((symbol-function 'call-process)
                     (lambda (&rest _) (ert-fail "process IO")))
                    ((symbol-function 'window-start)
                     (lambda (&rest _) (ert-fail "display position"))))
            ;; Installing primitive mocks can itself consult the clock on
            ;; native-comp builds.  Snapshot after installation, not before.
            (let ((display-samples samples))
              (pi-coding-agent--header-line-string)
              (pi-coding-agent--output-progress-mode-line-string)
              (pi-coding-agent--progress-string 20)
              (pi-coding-agent--progress-elapsed)
              (should (= display-samples samples))))
          (should (= before-redraws redraws)))))))

(ert-deftest pi-coding-agent-test-progress-running-priority-and-bounded-label ()
  "Parallel running counts beat text phase; terminal and compact clear running."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent--progress-start)
    (pi-coding-agent--set-activity-phase "thinking")
    (pi-coding-agent--update-progress
     '(:calls 3 :started 2 :completed 0 :running 2 :failed 1))
    (should (equal (pi-coding-agent--progress-phase) "running"))
    (should (string-match-p "2 running" (pi-coding-agent--progress-string)))
    (pi-coding-agent--set-activity-phase "replying")
    (should (equal (pi-coding-agent--progress-phase) "running"))
    (pi-coding-agent--update-progress
     '(:calls 3 :started 2 :completed 1 :running 1 :failed 1)
     (make-string 1000 ?x))
    (should (<= (string-width pi-coding-agent--progress-running-label) 40))
    (pi-coding-agent--set-activity-phase "compact")
    (should (equal (pi-coding-agent--progress-phase) "compact"))
    (should-not pi-coding-agent--progress-running-label)
    (should (= (plist-get pi-coding-agent--progress-aggregate :running) 0))
    (pi-coding-agent--progress-finish)
    (should (equal (pi-coding-agent--progress-phase) "done"))
    (should-not (string-match-p "running" (pi-coding-agent--progress-string)))))

(ert-deftest pi-coding-agent-test-progress-elapsed-retry-terminal-and-reset ()
  "Elapsed includes waiting/retry, freezes on abort/error, and resets for history."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (let ((clock 100.0))
      (cl-letf (((symbol-function 'float-time) (lambda (&rest _) clock)))
        (pi-coding-agent--progress-start)
        (setq clock 103.0)
        (pi-coding-agent--set-activity-phase "thinking")
        (should (= (pi-coding-agent--progress-elapsed) 3.0))
        (pi-coding-agent--progress-finish "error")
        (setq clock 105.0)
        (pi-coding-agent--progress-resume)
        (should (= pi-coding-agent--progress-origin 100.0))
        (should (= (pi-coding-agent--progress-elapsed) 5.0))
        (pi-coding-agent--update-progress
         '(:calls 2 :completed 0 :running 2 :failed 1))
        (setq clock 108.0)
        (pi-coding-agent--set-aborted t)
        (should (= (pi-coding-agent--progress-elapsed) 8.0))
        (should (= (plist-get pi-coding-agent--progress-aggregate :running) 0))
        (setq clock 110.0)
        (pi-coding-agent--progress-finish "done")
        (pi-coding-agent--set-activity-phase "idle")
        (should (equal pi-coding-agent--progress-outcome "aborted"))
        (should (= (pi-coding-agent--progress-elapsed) 8.0))
        (pi-coding-agent--progress-reset)
        (should-not (pi-coding-agent--progress-elapsed))
        (should-not pi-coding-agent--progress-origin)
        (should-not pi-coding-agent--progress-aggregate)
        (pi-coding-agent--progress-start)
        (should (= pi-coding-agent--progress-origin 110.0))
        (setq clock 111.0)
        (pi-coding-agent--progress-finish "error")
        (pi-coding-agent--progress-finish "done")
        (should (equal pi-coding-agent--progress-outcome "error"))
        (should (= (pi-coding-agent--progress-elapsed) 1.0))))))

(ert-deftest pi-coding-agent-test-progress-pending-submission-cleanup ()
  "Pending steering survives done, but reset, abort, and errors clear it."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (dolist (outcome '("aborted" "error"))
      (pi-coding-agent--progress-start)
      (setq pi-coding-agent--progress-pending-prompt
            pi-coding-agent--progress-origin)
      (pi-coding-agent--progress-submit-steer "next")
      (pi-coding-agent--progress-finish outcome)
      (should-not pi-coding-agent--progress-pending-prompt)
      (should-not pi-coding-agent--progress-pending-steers))
    (pi-coding-agent--progress-start)
    (pi-coding-agent--progress-submit-steer "next")
    (pi-coding-agent--progress-reset)
    (should-not pi-coding-agent--progress-pending-steers)))

(ert-deftest pi-coding-agent-test-progress-process-detach-and-kill-cleanup ()
  "Process detach freezes error; buffer teardown clears only its own progress."
  (pi-coding-agent-test-with-mock-session "/tmp/pi-progress-cleanup/"
    (let ((chat (get-buffer (pi-coding-agent--buffer-name
                             :chat "/tmp/pi-progress-cleanup/")))
          (other (generate-new-buffer " *pi-progress-other*")))
      (unwind-protect
          (progn
            (with-current-buffer other
              (pi-coding-agent-chat-mode)
              (pi-coding-agent--progress-start))
            (with-current-buffer chat
              (pi-coding-agent--progress-start)
              (setq pi-coding-agent--process 'mock-proc)
              (pi-coding-agent--set-process nil)
              (should (equal pi-coding-agent--progress-outcome "error"))
              (should-not pi-coding-agent--progress-active)
              (pi-coding-agent--set-activity-phase "idle" 'teardown t)
              (should-not pi-coding-agent--progress-origin)
              (should-not pi-coding-agent--progress-elapsed-cache)
              (should-not pi-coding-agent--progress-outcome))
            (kill-buffer chat)
            (with-current-buffer other
              (should pi-coding-agent--progress-active)
              (should pi-coding-agent--progress-origin)))
        (when (buffer-live-p other) (kill-buffer other))))))

(ert-deftest pi-coding-agent-test-progress-narrow-failure-help-and-identity ()
  "Narrow progress preserves failure and full help; wide headers retain identity."
  (with-temp-buffer
    (pi-coding-agent-chat-mode)
    (pi-coding-agent--set-output-progress-display 'segmented)
    (setq pi-coding-agent--state '(:model (:name "claude-sonnet")
                                  :thinking-level "high")
          pi-coding-agent--cached-stats '(:cost 1.0)
          pi-coding-agent--session-name "my-session")
    (pi-coding-agent--progress-start)
    (pi-coding-agent--set-activity-phase "running")
    (pi-coding-agent--update-progress
     '(:calls 4 :completed 2 :running 2 :failed 1))
    (let ((tiny (pi-coding-agent--progress-string 2)))
      (should (<= (string-width tiny) 2))
      (should (string-prefix-p "!" tiny))
      (should (string-match-p "1 call failed" (get-text-property 0 'help-echo tiny)))
      (should (string-match-p "2/4 calls" (get-text-property 0 'help-echo tiny))))
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 180)))
      (let ((header (pi-coding-agent--header-line-string)))
        (should (string-match-p "sonnet" header))
        (should (string-match-p "session.*my-session" header))
        (should (string-match-p "running" header))))
    (cl-letf (((symbol-function 'window-body-width) (lambda (&rest _) 15)))
      (let ((header (pi-coding-agent--header-line-string)))
        (should (<= (string-width header) 15))
        (should (string-prefix-p "!1" header))
        (should (string-match-p "my-session" (get-text-property 0 'help-echo header)))))))

(ert-deftest pi-coding-agent-test-progress-frame-placement-and-association-guards ()
  "Placement uses the evaluated frame and never follows a stale Input link."
  (pi-coding-agent-test-with-mock-session "/tmp/pi-progress-placement/"
    (let* ((chat (get-buffer (pi-coding-agent--buffer-name
                             :chat "/tmp/pi-progress-placement/")))
           (input (buffer-local-value 'pi-coding-agent--input-buffer chat))
           (mode-line-window (selected-window))
           (expected-frame (window-frame mode-line-window))
           (visible t) (redrawn nil))
      (with-current-buffer chat
        (pi-coding-agent--set-output-progress-display 'segmented)
        (pi-coding-agent--progress-start)
        (cl-letf (((symbol-function 'get-buffer-window)
                   (lambda (buffer frame)
                     (should (eq buffer input))
                     (should (eq frame expected-frame))
                     (and visible mode-line-window))))
          (should-not (pi-coding-agent--output-progress-mode-line-string))
          (setq visible nil)
          (should (stringp (pi-coding-agent--output-progress-mode-line-string))))
        (with-current-buffer input (pi-coding-agent--set-chat-buffer nil))
        (cl-letf (((symbol-function 'force-mode-line-update)
                   (lambda (&rest _) (push (current-buffer) redrawn))))
          (pi-coding-agent--set-activity-phase "thinking"))
        (should (equal redrawn (list chat))))
      (with-current-buffer input
        (should-not (pi-coding-agent--progress-chat-buffer))
        (should-not (pi-coding-agent--update-progress '(:calls 99)))))))

(provide 'pi-coding-agent-ui-test)
;;; pi-coding-agent-ui-test.el ends here

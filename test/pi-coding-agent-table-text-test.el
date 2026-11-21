;;; pi-coding-agent-table-text-test.el --- Selectable table tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'pi-coding-agent)
(require 'pi-coding-agent-test-common)

(defconst pi-table-text-test-source
  "| Name | Notes |\n|---|---|\n| Alice | A long readable description of the service |\n| Bob | Another useful description |\n")

(defmacro pi-table-text-test-buffer (&rest body)
  (declare (indent 0))
  `(with-temp-buffer
     (pi-coding-agent-chat-mode)
     (setq-local pi-coding-agent-table-rendering 'buffer-text)
     (let ((inhibit-read-only t)) (insert pi-table-text-test-source))
     ,@body))

(ert-deftest pi-coding-agent-test-table-text-real-characters-copy-and-toggle ()
  (pi-table-text-test-buffer
    (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
    (let ((ov (car (pi-coding-agent--text-table-overlays 1 (point-max)))))
      (should ov)
      (should-not (overlay-get ov 'display))
      (should-not (cl-some (lambda (o) (overlay-get o 'pi-coding-agent-table-display))
                          (overlays-in 1 (point-max))))
      (should (string-match-p "┌" (buffer-string)))
      (should (equal pi-table-text-test-source
                     (overlay-get ov 'pi-coding-agent-table-source)))
      (goto-char 1)
      (search-forward "Alice")
      (should (equal (buffer-substring-no-properties (- (point) 5) (point)) "Alice"))
      (should (equal (pi-coding-agent--visible-text 1 (point-max)) (buffer-string)))
      (let ((inhibit-message t)) (pi-coding-agent-toggle-table-pretty))
      (should (equal (buffer-substring-no-properties 1 (point-max)) pi-table-text-test-source))
      (pi-coding-agent--decorate-tables-in-region 1 (point-max) 50)
      (should (equal (buffer-substring-no-properties 1 (point-max)) pi-table-text-test-source))
      (let ((inhibit-message t)) (pi-coding-agent-toggle-table-pretty))
      (should (string-match-p "┌" (buffer-string))))))

(ert-deftest pi-coding-agent-test-table-text-reflow-cache-and-no-op ()
  (pi-table-text-test-buffer
    (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
    (let ((initial (buffer-substring-no-properties 1 (point-max)))
          (tick (buffer-chars-modified-tick)))
      (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
      (should (= tick (buffer-chars-modified-tick)))
      (pi-coding-agent--decorate-tables-in-region 1 (point-max) 65)
      (should-not (equal initial (buffer-substring-no-properties 1 (point-max))))
      (cl-letf (((symbol-function 'pi-coding-agent--text-table-string)
                 (lambda (&rest _) (ert-fail "cached width recomputed"))))
        (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35))
      (should (equal initial (buffer-substring-no-properties 1 (point-max)))))))

(ert-deftest pi-coding-agent-test-table-text-multiple-tables-and-marker ()
  (pi-table-text-test-buffer
    (let ((inhibit-read-only t)) (goto-char (point-max))
      (insert "\nProse\n\n" pi-table-text-test-source "\nAfter\n"))
    (goto-char (point-max))
    (let ((tail (copy-marker (point) t)))
      (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
      (should (= 2 (length (pi-coding-agent--text-table-overlays 1 (point-max)))))
      (should (= (marker-position tail) (point-max)))
      (pi-coding-agent--decorate-tables-in-region 1 (point-max) 60)
      (should (= (marker-position tail) (point-max)))
      (should (string-suffix-p "After\n" (buffer-string)))
      (let ((inhibit-message t)) (pi-coding-agent-toggle-table-pretty '(16)))
      (should (= 2 (cl-count-if (lambda (ov) (overlay-get ov 'pi-coding-agent-table-raw))
                               (pi-coding-agent--text-table-overlays 1 (point-max))))))))

(ert-deftest pi-coding-agent-test-table-text-stream-defers-to-block-end ()
  (pi-coding-agent-test--with-streaming-assistant
    (setq-local pi-coding-agent-table-rendering 'buffer-text)
    (pi-coding-agent--display-message-delta pi-table-text-test-source)
    (should-not (pi-coding-agent--text-table-overlays 1 (point-max)))
    (should (string-match-p "| Alice |" (buffer-string)))
    (pi-coding-agent--finish-assistant-text)
    (pi-coding-agent--maybe-decorate-streaming-table)
    (should (pi-coding-agent--text-table-overlays 1 (point-max)))
    (pi-coding-agent--display-message-delta "\nFollowing paragraph\n")
    (pi-coding-agent--finish-assistant-text)
    (should (string-suffix-p "Following paragraph\n" (buffer-string)))))

(ert-deftest pi-coding-agent-test-table-text-jit-only-schedules-and-fontifies ()
  (pi-table-text-test-buffer
    (let ((tick (buffer-chars-modified-tick)))
      (pi-coding-agent--jit-decorate-tables 1 (point-max))
      (should (= tick (buffer-chars-modified-tick)))
      (should (timerp pi-coding-agent--text-table-timer))
      (let ((timer pi-coding-agent--text-table-timer))
        (pi-coding-agent--jit-decorate-tables 1 (point-max))
        (should (eq timer pi-coding-agent--text-table-timer)))
      (pi-coding-agent--cancel-text-table-refresh))
    (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
    (font-lock-ensure)
    (pi-coding-agent--jit-decorate-tables 1 (point-max))
    (should (get-text-property 1 'face))
    (should-not (get-text-property 1 'display))))

(ert-deftest pi-coding-agent-test-table-text-prefixes-code-and-trailing-space ()
  (pi-table-text-test-buffer
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert "> | **Name** | Code |\n> |---|---|\n> | Alice | `a|b` |\n\n"
              "```\n| A | B |\n|---|---|\n| x | y |\n```\n"))
    (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
    (should (= 1 (length (pi-coding-agent--text-table-overlays 1 (point-max)))))
    (should (string-match-p "a|b" (buffer-string)))
    (should (string-match-p "\n\n```\n| A |" (buffer-string)))))

(ert-deftest pi-coding-agent-test-table-text-link-destination-survives-wrap ()
  (pi-table-text-test-buffer
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert "| Name | Link |\n|---|---|\n| Alice | [Documentation](https://example.com/docs) |\n"))
    (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
    (goto-char 1)
    (search-forward "Doc")
    (backward-char 2)
    (should (equal (pi-coding-agent--semantic-link-url-at-point)
                   "https://example.com/docs"))))

(ert-deftest pi-coding-agent-test-table-text-giant-table-keeps-raw ()
  (pi-table-text-test-buffer
    (let* ((raw (concat "| A | B |\n|---|---|\n"
                        (apply #'concat (make-list 1000 "| a | some data |\n")))))
      (let ((inhibit-read-only t)) (erase-buffer) (insert raw))
      (cl-letf (((symbol-function 'pi-coding-agent--table-display-projection)
                 (lambda (&rest _) (ert-fail "giant projection must be bounded"))))
        (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35))
      (should (equal raw (buffer-substring-no-properties 1 (point-max)))))))

(ert-deftest pi-coding-agent-test-table-text-staged-history-keeps-source ()
  (let ((target (generate-new-buffer " *pi-text-target*"))
        (stage (generate-new-buffer " *pi-text-stage*")))
    (unwind-protect
        (progn
          (dolist (b (list target stage))
            (with-current-buffer b
              (pi-coding-agent-chat-mode)
              (setq-local pi-coding-agent-table-rendering 'buffer-text)))
          (with-current-buffer stage
            (let ((inhibit-read-only t)) (insert pi-table-text-test-source))
            (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35))
          (let ((job (pi-coding-agent--make-history-replay-job
                      :buffer stage :target-buffer target :stable-viewport t)))
            (pi-coding-agent--finish-history-replay-job job t))
          (should-not (buffer-live-p stage))
          (with-current-buffer target
            (let ((ov (car (pi-coding-agent--text-table-overlays 1 (point-max)))))
              (should ov)
              (should (equal pi-table-text-test-source
                             (overlay-get ov 'pi-coding-agent-table-source)))
              (pi-coding-agent--decorate-tables-in-region 1 (point-max) 65)
              (should (eq target (overlay-buffer ov)))
              (should (string-match-p "┌" (buffer-string))))))
      (dolist (b (list target stage))
        (when (buffer-live-p b) (kill-buffer b))))))

(ert-deftest pi-coding-agent-test-table-text-two-window-width-owner ()
  (save-window-excursion
    (pi-table-text-test-buffer
      (set-window-buffer (selected-window) (current-buffer))
      (let ((other (split-window-right)))
        (set-window-buffer other (current-buffer))
        (should (= (pi-coding-agent--chat-display-width)
                   (min (window-max-chars-per-line (selected-window))
                        (window-max-chars-per-line other))))))))

(ert-deftest pi-coding-agent-test-table-text-diff-timeout-keeps-cell-mark ()
  (pi-table-text-test-buffer
    (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
    (goto-char 1) (search-forward "Alice") (backward-char 5)
    (set-mark (point))
    (cl-letf (((symbol-function 'replace-region-contents)
               (lambda (beg end text &rest _)
                 (goto-char beg) (delete-region beg end) (insert text) nil)))
      (pi-coding-agent--decorate-tables-in-region 1 (point-max) 65))
    (goto-char (mark))
    (should (looking-at "Alice"))))

(ert-deftest pi-coding-agent-test-table-text-visible-cold-only-not-offscreen ()
  (pi-table-text-test-buffer
    (let ((inhibit-read-only t))
      (goto-char (point-max)) (insert "\nGap\n\n" pi-table-text-test-source))
    (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
    (let* ((tables (sort (pi-coding-agent--text-table-overlays 1 (point-max))
                         (lambda (a b) (< (overlay-start a) (overlay-start b)))))
           (cold (car tables)) (offscreen (cadr tables))
           (old (buffer-substring-no-properties
                 (overlay-start offscreen) (overlay-end offscreen))))
      (setq pi-coding-agent--hot-tail-start (copy-marker (overlay-start offscreen)))
      (pi-coding-agent--materialize-tables
       (+ 3 (overlay-start cold)) (1- (overlay-end cold)) 65)
      (should (equal old (buffer-substring-no-properties
                         (overlay-start offscreen) (overlay-end offscreen))))
      (should (= 65 (car (overlay-get cold 'pi-coding-agent-table-layout-key))))
      (should (= 35 (car (overlay-get offscreen 'pi-coding-agent-table-layout-key)))))))

(ert-deftest pi-coding-agent-test-table-text-anchor-subtoken-ordinal ()
  (should (= 11 (pi-coding-agent--text-table-map-position
                3 1 "x item-2 item-20 item-2" "x item-20 item-2 item-2"))))

(ert-deftest pi-coding-agent-test-table-text-replacement-error-keeps-bounds ()
  (pi-table-text-test-buffer
    (pi-coding-agent--decorate-tables-in-region 1 (point-max) 35)
    (let* ((ov (car (pi-coding-agent--text-table-overlays 1 (point-max))))
           (end (overlay-end ov)) (text (buffer-string)))
      (cl-letf (((symbol-function 'replace-region-contents)
                 (lambda (&rest _) (error "Synthetic replacement refusal"))))
        (should-error (pi-coding-agent--decorate-tables-in-region 1 (point-max) 65)))
      (should (equal text (buffer-string)))
      (should (= end (overlay-end ov)))
      (should (overlay-get ov 'evaporate)))))

(provide 'pi-coding-agent-table-text-test)

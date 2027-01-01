;;; dev-py-ruff.el --- Ruff for Python projects -*- lexical-binding: t; -*-

(require 'flymake)
(require 'compile)
(require 'project)

(defun dev-py-ruff--root ()
  (if-let* ((project (project-current)))
      (expand-file-name (project-root project))
    default-directory))

(defun dev-py-ruff--program ()
  (let ((local (expand-file-name ".venv/bin/ruff" (dev-py-ruff--root))))
    (if (file-executable-p local) local (executable-find "ruff"))))

(defun dev-py-ruff--source-p ()
  (and buffer-file-name (derived-mode-p 'python-mode 'python-ts-mode)
       (not (file-remote-p buffer-file-name))
       (string-match-p "\\.pyi?\\'" buffer-file-name)
       (file-in-directory-p buffer-file-name (dev-py-ruff--root))
       (not (string-match-p "/\\.venv/" buffer-file-name))))

(defun dev-py-ruff--stdin-args (command)
  (append command (list "--force-exclude" "--stdin-filename" buffer-file-name "-")))

;;; Diagnostics

(defvar-local dev-py-ruff--process nil)
(defvar-local dev-py-ruff--completing nil)
(defvar-local dev-py-ruff--pending nil)

(defun dev-py-ruff--popup-shown (&rest _)
  (when (memq #'dev-py-ruff--lint flymake-diagnostic-functions)
    (setq dev-py-ruff--completing t)))

(defun dev-py-ruff--popup-closed (buffer)
  ;; Corfu can tear down after switching to a different buffer.
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when dev-py-ruff--completing
        (setq dev-py-ruff--completing nil)
        (when-let* ((report dev-py-ruff--pending))
          (setq dev-py-ruff--pending nil)
          (when (and flymake-mode (memq #'dev-py-ruff--lint flymake-diagnostic-functions))
            (dev-py-ruff--lint report)))))))

(defun dev-py-ruff--basedpyright-active-p ()
  (and (bound-and-true-p eglot--managed-mode)
       (memq #'eglot-flymake-backend flymake-diagnostic-functions)
       (when-let* ((server (eglot-current-server)))
         (and (jsonrpc-running-p server)
              (equal (plist-get (eglot--server-info server) :name) "basedpyright")))))

(defun dev-py-ruff--position (location)
  "Convert Ruff's one-based character LOCATION to a buffer position."
  (goto-char (point-min))
  (unless (and (zerop (forward-line (1- (plist-get location :row))))
               (<= 1 (plist-get location :column)
                   (1+ (- (line-end-position) (point)))))
    (user-error "Invalid Ruff edit location"))
  (+ (point) (1- (plist-get location :column))))

(defun dev-py-ruff--apply-fix (tick edits)
  "Apply only the selected diagnostic's EDITS to the checked revision TICK."
  (unless (= tick (buffer-chars-modified-tick))
    (user-error "Buffer changed since Ruff checked it. Run Flymake again"))
  (save-excursion
    (save-restriction
      (widen)
      ;; Resolve positions before changing any line or column offsets.
      (let ((changes
             (mapcar (lambda (edit)
                       (list (dev-py-ruff--position (plist-get edit :location))
                             (dev-py-ruff--position (plist-get edit :end_location))
                             (plist-get edit :content)))
                     edits)))
        (atomic-change-group
          (dolist (change (sort changes (lambda (a b) (> (car a) (car b)))))
            (pcase-let ((`(,beg ,end ,text) change))
              (goto-char beg)
              (delete-region beg end)
              (insert text))))))))

(defun dev-py-ruff--ignore-line (tick row code)
  "Suppress only CODE on Ruff's designated ROW in revision TICK."
  (unless (= tick (buffer-chars-modified-tick))
    (user-error "Buffer changed since Ruff checked it. Run Flymake again"))
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (dev-py-ruff--position (list :row row :column 1)))
      (let ((case-fold-search t))
        (if (and (re-search-forward "#[ \t]*noqa:[ \t]*" (line-end-position) t)
                 (nth 4 (syntax-ppss)))
            (insert code ", ")
          (end-of-line)
          (insert "  # noqa: " code))))))

(defun dev-py-ruff--actions (item)
  "Offer only the fix and line suppression for Ruff diagnostic ITEM."
  (let* ((fix (plist-get item :fix))
         (edits (plist-get fix :edits))
         (label (or (plist-get fix :message) "Apply Ruff fix"))
         (code (plist-get item :code))
         (row (plist-get item :noqa_row))
         (tick (buffer-chars-modified-tick))
         actions)
    (when (and (stringp code) (string-match-p "\\`[A-Z]+[0-9]+\\'" code)
               (integerp row) (> row 0))
      (push (cons (format "Disable %s for this line" code)
                  (apply-partially #'dev-py-ruff--ignore-line tick row code))
            actions))
    (when (consp edits)
      (push (cons (if (equal (plist-get fix :applicability) "safe")
                      label (concat label " (unsafe)"))
                  (apply-partially #'dev-py-ruff--apply-fix tick edits))
            actions))
    actions))

(defun dev-py-ruff--diagnostic (item)
  (let* ((code (or (plist-get item :code) "invalid-syntax"))
         (loc (plist-get item :location))
         (region (flymake-diag-region (current-buffer) (plist-get loc :row)
                                      (plist-get loc :column)))
         (type (cond ((member code '("invalid-syntax" "F821" "F822" "F823")) :error)
                     ((string-match-p "\\`\\(I\\|UP\\|SIM\\|RUF\\)[0-9]" code) :note)
                     (t :warning))))
    (when (and region
               ;; Avoid duplicate syntax, unused-name and undefined-name diagnostics.
               (not (and (member code '("invalid-syntax" "F401" "F821" "F841" "F842"))
                         (dev-py-ruff--basedpyright-active-p))))
      (flymake-make-diagnostic (current-buffer) (car region) (cdr region)
                               type (format "Ruff: %s %s" code (plist-get item :message))
                               (when-let* ((actions (dev-py-ruff--actions item)))
                                 (list (cons 'dev-actions actions)))))))

(defun dev-py-ruff--cancel ()
  (when dev-py-ruff--process
    (let ((proc dev-py-ruff--process))
      (setq dev-py-ruff--process nil)
      (delete-process proc))))

(defun dev-py-ruff--results (output)
  (condition-case err
      (unless (string-empty-p output)
        (let ((items (json-parse-string output :object-type 'plist :array-type 'list)))
          (save-restriction
            (widen)
            (delq nil (mapcar #'dev-py-ruff--diagnostic items)))))
    (error
     (flymake-log :warning "Ruff: %s" (error-message-string err))
     nil)))

(defun dev-py-ruff--lint (report &rest _)
  "Check unsaved text without blocking Emacs or publishing stale results."
  (dev-py-ruff--cancel)
  ;; Keep the previous overlays until completion ends. Reporting nil would
  ;; clear them. Only the latest Flymake callback is still valid.
  (if dev-py-ruff--completing
      (setq dev-py-ruff--pending report)
    (dev-py-ruff--run report)))

(defun dev-py-ruff--run (report)
  (let* ((source (current-buffer))
         (tick (buffer-chars-modified-tick))
         (chunks nil)
         (command (cons (dev-py-ruff--program)
                        (dev-py-ruff--stdin-args
                         '("check" "--quiet" "--no-fix" "--no-fix-only" "--output-format=json"))))
         (proc
          (make-process
           :name "ruff" :command command :noquery t
           :coding 'utf-8-unix :connection-type 'pipe
           :filter (lambda (_proc text) (push text chunks))
           :sentinel
           (lambda (proc _event)
             (when (and (memq (process-status proc) '(exit signal))
                        (buffer-live-p source))
               (with-current-buffer source
                 (when (eq proc dev-py-ruff--process)
                   (setq dev-py-ruff--process nil)
                   ;; A popup may have opened while Ruff was running.
                   (cond (dev-py-ruff--completing (setq dev-py-ruff--pending report))
                         ((= tick (buffer-chars-modified-tick))
                          (funcall report (dev-py-ruff--results
                                           (apply #'concat (nreverse chunks)))))))))))))
    (setq dev-py-ruff--process proc)
    (save-restriction
      (widen)
      (process-send-region proc (point-min) (point-max)))
    (process-send-eof proc)))

;;; Editing

;; Restrict fixes without selecting I001: --select would enable it even
;; when the project has turned it off.
(defconst dev-py-ruff--imports
  '("check" "--fix-only" "--no-unsafe-fixes" "--config" "lint.fixable=[\"I001\"]"))

(defun dev-py-ruff--edit (&rest commands)
  "Run COMMANDS on a scratch copy and apply the final result as one edit."
  (unless (dev-py-ruff--source-p) (user-error "Not a project Python file"))
  (let ((program (or (dev-py-ruff--program) (user-error "Ruff unavailable")))
        (steps (mapcar #'dev-py-ruff--stdin-args commands))
        (source (current-buffer))
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (save-restriction
      (widen)
      (with-temp-buffer
        (insert-buffer-substring source)
        (dolist (args steps)
          (unless (eq 0 (apply #'call-process-region (point-min) (point-max)
                               program t '(t nil) nil args))
            (user-error "Ruff %s failed, check syntax and configuration" (car args))))
        (let ((result (current-buffer)))
          (with-current-buffer source
            (atomic-change-group (replace-buffer-contents result))))))))

(defun ruff-format ()
  "Format this Python buffer."
  (interactive)
  (dev-py-ruff--edit '("format")))

(defun ruff-sort-imports ()
  "Sort imports if enabled by the project's Ruff rules."
  (interactive)
  (dev-py-ruff--edit dev-py-ruff--imports))

(defun ruff-fix ()
  "Apply Ruff's safe fixes to this Python buffer."
  (interactive)
  (dev-py-ruff--edit '("check" "--fix-only" "--no-unsafe-fixes")))

(defun ruff-check-project ()
  "Check saved files and show clickable results in a compilation buffer."
  (interactive)
  (let ((default-directory (dev-py-ruff--root)))
    (compilation-start
     (concat (shell-quote-argument (or (dev-py-ruff--program) (user-error "Ruff unavailable")))
             " check --exit-zero --no-fix --no-fix-only --output-format=concise .")
     'compilation-mode (lambda (_) "*Ruff*"))))

(defun dev-py-ruff--save ()
  (condition-case err
      (dev-py-ruff--edit dev-py-ruff--imports '("format"))
    (error (message "Saving unchanged: %s" (error-message-string err)))))

(defun dev-py-ruff--isort (original &rest args)
  "Use the same sorter for Swanky's automatic imports as for saving."
  (if (memq #'dev-py-ruff--save before-save-hook)
      (ruff-sort-imports)
    (apply original args)))

;;; Lifecycle

(declare-function dev-py-bundled-stub-p "dev-py")

(defvar-local dev-py-ruff--started-flymake nil)

(defun dev-py-ruff--setup ()
  (when (and (dev-py-ruff--source-p)
             (not (dev-py-bundled-stub-p))
             (dev-py-ruff--program))
    (add-hook 'before-save-hook #'dev-py-ruff--save nil t)
    (add-hook 'kill-buffer-hook #'dev-py-ruff--cancel nil t)
    ;; Eglot replaces the backend list when it takes over a buffer.
    (add-hook 'flymake-diagnostic-functions #'dev-py-ruff--lint nil t)
    (if flymake-mode
        (flymake-start)
      (setq dev-py-ruff--started-flymake t)
      (flymake-mode 1))))

(defun dev-py-ruff--disable ()
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (memq #'dev-py-ruff--save before-save-hook)
        (dev-py-ruff--cancel)
        (setq dev-py-ruff--completing nil dev-py-ruff--pending nil)
        (remove-hook 'before-save-hook #'dev-py-ruff--save t)
        (remove-hook 'kill-buffer-hook #'dev-py-ruff--cancel t)
        (remove-hook 'flymake-diagnostic-functions #'dev-py-ruff--lint t)
        (cond (dev-py-ruff--started-flymake
               (setq dev-py-ruff--started-flymake nil)
               (flymake-mode -1))
              (flymake-mode (flymake-start)))))))

(defun dev-py-ruff--watch-corfu ()
  (dev-add-advice 'corfu--popup-show :after #'dev-py-ruff--popup-shown)
  (dev-add-advice 'corfu--teardown :after #'dev-py-ruff--popup-closed))

(defun dev-py-ruff-enable ()
  (dev-py-ruff--watch-corfu)
  (dev-on-disable #'dev-py-ruff--disable)
  (dev-add-hook 'python-base-mode-hook #'dev-py-ruff--setup 90)
  (dev-add-hook 'eglot-managed-mode-hook #'dev-py-ruff--setup)
  (dev-add-advice 'py-isort-buffer :around #'dev-py-ruff--isort)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (dev-py-ruff--setup))))

(provide 'dev-py-ruff)
;;; dev-py-ruff.el ends here

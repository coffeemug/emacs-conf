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

(defun dev-py-ruff--diagnostic (item)
  (let* ((code (or (plist-get item :code) "invalid-syntax"))
         (loc (plist-get item :location))
         (region (flymake-diag-region (current-buffer) (plist-get loc :row)
                                      (plist-get loc :column)))
         (type (cond ((member code '("invalid-syntax" "F821" "F822" "F823")) :error)
                     ((string-match-p "\\`\\(I\\|UP\\|SIM\\|RUF\\)[0-9]" code) :note)
                     (t :warning))))
    (when region
      (flymake-make-diagnostic (current-buffer) (car region) (cdr region)
                               type (format "Ruff: %s %s" code (plist-get item :message))))))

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
                   (when (= tick (buffer-chars-modified-tick))
                     (funcall report (dev-py-ruff--results
                                      (apply #'concat (nreverse chunks))))))))))))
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

(defvar-local dev-py-ruff--started-flymake nil)

(defun dev-py-ruff--setup ()
  (when (and (dev-py-ruff--source-p) (dev-py-ruff--program))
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
        (remove-hook 'before-save-hook #'dev-py-ruff--save t)
        (remove-hook 'kill-buffer-hook #'dev-py-ruff--cancel t)
        (remove-hook 'flymake-diagnostic-functions #'dev-py-ruff--lint t)
        (cond (dev-py-ruff--started-flymake
               (setq dev-py-ruff--started-flymake nil)
               (flymake-mode -1))
              (flymake-mode (flymake-start)))))))

(defun dev-py-ruff-enable ()
  (dev-on-disable #'dev-py-ruff--disable)
  (dev-add-hook 'python-base-mode-hook #'dev-py-ruff--setup 90)
  (dev-add-hook 'eglot-managed-mode-hook #'dev-py-ruff--setup)
  (dev-add-advice 'py-isort-buffer :around #'dev-py-ruff--isort)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (dev-py-ruff--setup))))

(provide 'dev-py-ruff)
;;; dev-py-ruff.el ends here

;;; dev-py-profile.el --- Python REPL timing and Swanky profiles  -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'color)
(require 'hl-line)

;; SLIME and its Python extensions are loaded by dev-py-slime before activation.
(defvar slime-repl-shortcut-table)

(defun dev-py-profile-enable ()
  "Enable timing and profiling shortcuts and source annotations until `dev-disable'."
  (dev-py--install-measurements)
  (dev-py--install-profile-bars))

;;; One-shot REPL timing and profiling

(defvar-local dev-py--measurement-prompt nil)
(defvar slime-py-profile--next-eval)
(defvar slime-py-profile-eval-functions)

(defun dev-py--toggle-measurement (kind)
  "Arm KIND for one submission, or cancel it if already armed."
  (unless (derived-mode-p 'slime-repl-mode)
    (user-error "Use this command in the Python REPL"))
  (let ((previous (and dev-py--measurement-prompt
                       (overlay-get dev-py--measurement-prompt 'measurement))))
    (let* ((amount (unless (eq previous kind)
                     (pcase kind
                       ('profile_for (read-number "Duration (seconds): "))
                       ('time_n (read-number "Iterations: " 1)))))
           (label (pcase kind
                    ('profile_for (format "profile %ss" amount))
                    ('time_n (format "time ×%s" amount))
                    (_ kind))))
      (when amount
        (unless (and (> amount 0)
                     (if (eq kind 'time_n) (integerp amount) (< amount 1.0e+INF)))
          (user-error (if (eq kind 'time_n) "Enter a positive integer"
                        "Enter a positive duration in seconds"))))
      (when previous
        (delete-overlay dev-py--measurement-prompt)
        (setq dev-py--measurement-prompt nil))
      (unless (eq previous kind)
        (setq dev-py--measurement-prompt
              (make-overlay slime-repl-prompt-start-mark slime-repl-input-start-mark))
        (overlay-put dev-py--measurement-prompt 'measurement kind)
        (overlay-put dev-py--measurement-prompt 'amount amount)
        (overlay-put dev-py--measurement-prompt 'before-string
                     (propertize (format "[%s] " label) 'face 'font-lock-keyword-face))))))

(defun dev-py-repl-time ()
  "Time the next Python command."
  (interactive)
  (dev-py--toggle-measurement 'time))

(defun dev-py-repl-profile-for ()
  "Profile repeated runs of the next command for a duration in seconds."
  (interactive)
  (dev-py--toggle-measurement 'profile_for))

(defun dev-py-repl-time-n ()
  "Repeat the next command a specified number of times."
  (interactive)
  (dev-py--toggle-measurement 'time_n))

(defun dev-py-repl-profile ()
  "Profile the next Python command and show its call tree."
  (interactive)
  (dev-py--toggle-measurement 'profile))

(defun dev-py--measurement-event (event)
  "Consume the pending measurement only when SLIME submits REPL input."
  (when dev-py--measurement-prompt
    (pcase event
      (`(:emacs-rex (swank-repl:listener-eval ,input . ,_) ,package ,thread ,continuation)
       (let* ((kind (overlay-get dev-py--measurement-prompt 'measurement))
              (amount (overlay-get dev-py--measurement-prompt 'amount))
              (form (cond (amount
                           `(swank:dev-py-repeat ,input ,(symbol-name kind)
                                                 ,(number-to-string amount)))
                          ((eq kind 'time) `(swank:dev-py-time ,input))
                          (t (cadr event))))
              (request `(:emacs-rex ,form ,package ,thread ,continuation)))
         (dev-py--toggle-measurement kind)
         (if (memq kind '(profile profile_for))
             ;; Wrap the entire loop in one sampling session and one report.
             (let ((slime-py-profile--next-eval slime-py-profile-mode)
                   (slime-py-profile-eval-functions
                    (cons 'swank:dev-py-repeat slime-py-profile-eval-functions)))
               (slime-py-profile--wrap-eval request))
           (slime-dispatch-event request slime-dispatching-connection)
           t))))))

(defun dev-py--install-measurements ()
  (defslime-repl-shortcut nil ("time")
    (:handler 'dev-py-repl-time)
    (:one-liner "Time the next Python command."))
  (defslime-repl-shortcut nil ("profile_for" "profile-for")
    (:handler 'dev-py-repl-profile-for)
    (:one-liner "Profile the next Python command repeatedly for a duration in seconds."))
  (defslime-repl-shortcut nil ("time_n" "time-n")
    (:handler 'dev-py-repl-time-n)
    (:one-liner "Time the next Python command N times (default 1)."))
  (defslime-repl-shortcut nil ("profile")
    (:handler 'dev-py-repl-profile)
    (:one-liner "Profile the next Python command and show its call tree."))
  (dolist (name '("time" "profile_for" "time_n" "profile"))
    (let ((shortcut (slime-lookup-shortcut name)))
      (dev-on-disable
       (lambda () (setq slime-repl-shortcut-table
                        (delq shortcut slime-repl-shortcut-table))))))
  (dev-add-hook 'slime-event-hooks #'dev-py--measurement-event))

;;; Profile line costs

(defvar-local dev-py--profile-old-margin nil)
(defvar-local dev-py--profile-old-fringes nil)
(defconst dev-py--profile-bar-width 48
  "Width in text columns for a line accounting for all samples.")

(defface dev-py-profile-self
  '((((class color) (background dark)) :background "#416897")
    (t :background "#d2dff7"))
  "Self samples in a Python profile bar.")

(defface dev-py-profile-callees
  '((((class color) (background dark)) :background "#394665")
    (t :background "#e8effb"))
  "Samples attributed to callees in a Python profile bar.")

(defun dev-py--profile-segment (start end face priority)
  "Tint existing characters without changing layout or covering expressions."
  (when (< start end)
    (let ((bar (make-overlay start end)))
      (overlay-put bar 'slime-py-profile t)
      (overlay-put bar 'face face)
      (overlay-put bar 'priority priority)
      (push bar slime-py-profile--overlays))))

(defun dev-py--profile-set-margin (width outside)
  ;; Keep the fringe out of the gap between the arrow and the bar.
  (setq-local fringes-outside-margins outside)
  (setq-local left-margin-width width)
  (dolist (window (get-buffer-window-list nil nil t))
    (pcase-let ((`(,left ,right ,_ ,persistent) (window-fringes window)))
      (set-window-fringes window left right outside persistent))
    (set-window-margins window width (cdr (window-margins window)))))

(defun dev-py--profile-clear-margin ()
  (when dev-py--profile-old-margin
    (dev-py--profile-set-margin dev-py--profile-old-margin dev-py--profile-old-fringes)
    (setq dev-py--profile-old-margin nil)))

(defvar dev-py--profile-file nil
  "File entry supplied by Swanky when automatically enabling annotations.")

(defun dev-py--profile-show-file (file)
  (let ((dev-py--profile-file file))
    (dev-py-profile-mode 1)))

(defun dev-py--profile-disable ()
  (dev-py-profile-mode -1))

(defvar-local dev-py--profile-groups nil)
(defvar-local dev-py--profile-scope nil)
(defvar-local dev-py--profile-tick nil)

(defun dev-py--profile-function ()
  "Return the function containing this line, or nil for global code."
  (save-excursion
    (back-to-indentation)
    (if (derived-mode-p 'python-ts-mode)
        ;; Use the line's first character even when point is in indentation.
        ;; A range keeps blank lines from matching the next function.
        (let* ((pos (point))
               (node (treesit-node-on pos (min (1+ pos) (point-max)) 'python))
               (owner (treesit-parent-until
                       node (lambda (n)
                              (member (treesit-node-type n)
                                      '("function_definition" "decorated_definition"))) t)))
          (when (equal (treesit-node-type owner) "decorated_definition")
            (setq owner (treesit-node-child-by-field-name owner "definition")))
          (when (equal (treesit-node-type owner) "function_definition")
            (treesit-node-start owner)))
      (let ((name (python-info-current-defun t)))
        (when (and name (not (string-prefix-p "class " name))) name)))))

(defun dev-py--profile-visible (overlay visible)
  "Hide or restore OVERLAY without losing its position during edits."
  (dolist (property '(face before-string help-echo))
    (overlay-put overlay property
                 (and visible (plist-get (overlay-get overlay 'dev-py-display) property)))))

(defun dev-py--profile-follow-point ()
  "Update only the two affected groups when point changes functions."
  (save-restriction
    (widen)
    (let ((scope (dev-py--profile-function)))
      (cond
       ((not (equal dev-py--profile-tick (buffer-chars-modified-tick)))
        (setq dev-py--profile-groups (make-hash-table :test #'equal)
              dev-py--profile-tick (buffer-chars-modified-tick))
        (save-excursion
          (dolist (o slime-py-profile--overlays)
            (when (eq (overlay-buffer o) (current-buffer))
              (goto-char (overlay-start o))
              (let ((owner (dev-py--profile-function)))
                (unless (overlay-get o 'dev-py-display)
                  (overlay-put o 'dev-py-display (overlay-properties o)))
                (push o (gethash owner dev-py--profile-groups))
                (dev-py--profile-visible o (equal owner scope)))))))
       ((not (equal scope dev-py--profile-scope))
        (dolist (o (gethash dev-py--profile-scope dev-py--profile-groups))
          (dev-py--profile-visible o nil))
        (dolist (o (gethash scope dev-py--profile-groups))
          (dev-py--profile-visible o t))))
      (setq dev-py--profile-scope scope))))

(defvar-local dev-py--profile-restore-hl-line nil)

(defun dev-py--profile-hide-hl-line ()
  "Suspend both kinds of line highlighting until this buffer leaves profile mode."
  (unless dev-py--profile-restore-hl-line
    (let ((local hl-line-mode)
          (override (local-variable-p 'global-hl-line-mode))
          (global global-hl-line-mode))
      (setq dev-py--profile-restore-hl-line
            (lambda ()
              (if override
                  (setq-local global-hl-line-mode global)
                (kill-local-variable 'global-hl-line-mode))
              (when local (hl-line-mode 1))
              (when (eq (window-buffer) (current-buffer))
                (global-hl-line-highlight))))
      (when local (hl-line-mode -1))
      (setq-local global-hl-line-mode nil)
      (global-hl-line-unhighlight))))

(define-minor-mode dev-py-profile-mode
  "Show the latest Swanky profile in this source buffer.
Show only the function at point, or global code outside functions."
  :lighter " Profile"
  (if dev-py-profile-mode
      (let* ((profile (or (bound-and-true-p slime-py-profile--highlighted)
                          (bound-and-true-p slime-py-profile--last)))
             (file (or dev-py--profile-file
                       (and buffer-file-name
                            (seq-find (lambda (entry)
                                        (eq (current-buffer)
                                            (slime-py--file-buffer (plist-get entry :file))))
                                      (plist-get profile :files))))))
        (unless file
          (setq dev-py-profile-mode nil)
          (user-error "No profile data for this buffer"))
        (dev-py--profile-hide-hl-line)
        (add-hook 'change-major-mode-hook #'dev-py--profile-disable nil t)
        (add-hook 'kill-buffer-hook #'dev-py--profile-disable nil t)
        (dev-py--profile-buffer file (plist-get profile :samples))
        (setq dev-py--profile-tick nil)
        (dev-py--profile-follow-point)
        (add-hook 'post-command-hook #'dev-py--profile-follow-point nil t))
    (when dev-py--profile-restore-hl-line
      (funcall dev-py--profile-restore-hl-line)
      (setq dev-py--profile-restore-hl-line nil))
    (remove-hook 'post-command-hook #'dev-py--profile-follow-point t)
    (setq dev-py--profile-groups nil dev-py--profile-scope nil dev-py--profile-tick nil)
    (remove-hook 'change-major-mode-hook #'dev-py--profile-disable t)
    (remove-hook 'kill-buffer-hook #'dev-py--profile-disable t)
    (dev-py--profile-clear-margin)
    (slime-py-profile--remove-overlays)))

(defun dev-py--profile-disable-all ()
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when dev-py-profile-mode (dev-py--profile-disable)))))

(defun dev-py--profile-line (self cum samples)
  "Show the cumulative bar and percentage for the line at point."
  (let ((start (pos-bol))
        (end (min (1+ (pos-eol)) (point-max)))
        (priority 10))
    (unless dev-py--profile-old-margin
      (setq dev-py--profile-old-margin (or left-margin-width 0))
      (setq dev-py--profile-old-fringes fringes-outside-margins)
      (dev-py--profile-set-margin (+ dev-py--profile-old-margin 7) t))
    ;; Keep Swanky's hover text and overlay cleanup.
    (slime-py-profile--overlay start end nil priority self cum samples)
    (let* ((ratio (/ (float cum) samples))
           (label (concat (if (>= ratio 0.9995) "100%" (format "%4.1f%%" (* 100 ratio)))
                          (if (> cum (* 2 self)) " ↳" "  ")))
           (width (max 1 (round (* ratio dev-py--profile-bar-width))))
           ;; Split the rounded width so the segments always sum to the total.
           (self-width (round (* width self) cum)))
      (overlay-put (car slime-py-profile--overlays) 'before-string
                   (propertize " " 'display `((margin left-margin) ,label)))
      (save-excursion
        (goto-char start)
        (move-to-column self-width)
        (let ((split (point)))
          (dev-py--profile-segment start split 'dev-py-profile-self priority)
          (move-to-column width)
          (dev-py--profile-segment split (point) 'dev-py-profile-callees priority))))))

(defun dev-py--profile-owner (start end)
  "Identify the innermost Python scope containing the span START to END."
  (if (derived-mode-p 'python-ts-mode)
      (let ((node (treesit-node-at start 'python)))
        (while (and node
                    (or (< (treesit-node-end node) end)
                        (not (member (treesit-node-type node)
                                     '("function_definition" "lambda" "class_definition")))))
          (setq node (treesit-node-parent node)))
        (when node (treesit-node-start node)))
    (save-excursion
      (goto-char start)
      (python-info-current-defun))))

(defun dev-py--profile-shades ()
  "Five background shades from 10% to 100%, preserving syntax colors."
  (let ((hot (color-name-to-rgb (face-background 'slime-py-profile-hot nil t)))
        (base (color-name-to-rgb (face-background 'default nil t))))
    (cl-loop for intensity in '(0.10 0.325 0.55 0.775 1.0)
             for rgb = (color-blend hot base intensity)
             collect (list :background (apply #'color-rgb-to-hex (append rgb '(2)))))))

(defun dev-py--profile-buffer (file samples)
  "Render FILE with program-wide line costs and per-function expression costs."
  (slime-py-profile--remove-overlays)
  (dev-py--profile-clear-margin)
  (let ((shades (dev-py--profile-shades))
        (peaks (make-hash-table :test #'equal))
        changed spans)
    (save-excursion
      (save-restriction
        (widen)
        (pcase-dolist (`(,line ,self ,cum ,text) (plist-get file :lines))
          (slime-py--goto-line line)
          (if (equal text (buffer-substring-no-properties (pos-bol) (pos-eol)))
              (dev-py--profile-line self cum samples)
            (push line changed)))
        (when changed
          (message "Profile skipped %d changed lines in %s" (length changed) (buffer-name)))
        (pcase-dolist (`(,line ,col ,last ,last-col ,self ,cum) (plist-get file :spans))
          (when (and (> cum 0) (not (memq line changed)) (not (memq last changed)))
            (let ((start (slime-py-profile--position line col))
                  (end (slime-py-profile--position last last-col)))
              (when (< start end)
                (let ((owner (dev-py--profile-owner start end)))
                  (puthash owner (max cum (gethash owner peaks 0)) peaks)
                  (push (list start end self cum owner) spans))))))
        (pcase-dolist (`(,start ,end ,self ,cum ,owner) spans)
          (let ((level (round (* (1- (length shades)) (/ (float cum) (gethash owner peaks))))))
            ;; Swanky gives shorter, nested expressions higher priority.
            (slime-py-profile--overlay
             start end (nth level shades) (+ 20 (- 1000 (min 999 (- end start))))
             self cum samples)))))))

(defun dev-py--clear-profile-on-quit ()
  "Clear source annotations when quitting a Swanky profiler report."
  (when (bound-and-true-p slime-py-profile-report-minor-mode)
    (slime-py-profile-clear-highlights)))

(defun dev-py--install-profile-bars ()
  (let ((previous (face-background 'slime-py-profile-hot)))
    (set-face-background 'slime-py-profile-hot
                         (if (eq (frame-parameter nil 'background-mode) 'dark)
                             "#914359" "#f6cdd8"))
    (dev-on-disable (lambda () (set-face-background 'slime-py-profile-hot previous))))
  (dev-add-hook 'quit-window-hook #'dev-py--clear-profile-on-quit)
  (dev-add-advice 'slime-py-profile--highlight-buffer :override #'dev-py--profile-show-file)
  (dev-add-advice 'slime-py-profile-clear-highlights :before #'dev-py--profile-disable-all)
  (dev-on-disable #'slime-py-profile-clear-highlights))

(provide 'dev-py-profile)
;;; dev-py-profile.el ends here

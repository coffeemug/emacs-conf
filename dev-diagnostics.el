;;; dev-diagnostics.el --- Shared Flymake display and navigation  -*- lexical-binding: t; -*-

(let ((file (expand-file-name "pretty-menu"
                              (file-name-directory (or load-file-name buffer-file-name)))))
  (autoload 'pretty-menu-show file)
  (autoload 'pretty-tooltip-show file)
  (autoload 'pretty-tooltip-hide file))

;;; Flymake

(use-package flymake
  :ensure nil
  :defer t
  :custom
  (flymake-error-bitmap '(exclamation-mark flymake-error-fringe))
  :config
  (dev-theme-flymake-colors)
  (add-hook 'enable-theme-functions #'dev-theme-flymake-colors)
  (add-hook 'disable-theme-functions #'dev-theme-flymake-colors)
  ;; Use one mark for errors even when Flymake falls back to the margin.
  (put 'flymake-error 'flymake-margin-string '("!" compilation-error))
  ;; Keep warnings and notes in diagnostics and ElDoc without gutter marks.
  (put 'flymake-warning 'before-string "")
  (put 'flymake-note 'before-string ""))

(with-eval-after-load 'eglot
  ;; Keep the text cursor and diagnostic underline on hover.
  (dolist (type '(eglot-error eglot-warning eglot-note))
    (put type 'flymake-overlay-control
         (assq-delete-all 'mouse-face (get type 'flymake-overlay-control)))))

;; Opening the diagnostics list (clicking a gutter mark, or M-x
;; flymake-show-buffer-diagnostics) moves focus to it. RET there jumps to
;; the problem, q closes the list.
(defun my/flymake-select-diagnostics (&rest _)
  "After advice for `flymake-show-buffer-diagnostics': select its window."
  (when-let* ((window (get-buffer-window (flymake--diagnostics-buffer-name))))
    (select-window window)))

(defun dev-diagnostics-errors-p ()
  "Return non-nil if Flymake reports errors in the current buffer."
  (and (bound-and-true-p flymake-mode)
       (seq-some (lambda (diagnostic)
                   (>= (flymake--severity (flymake-diagnostic-type diagnostic))
                       (flymake--severity :error)))
                 (flymake-diagnostics))))

;;; Diagnostics list

(defun dev-diagnostics--before-p (a b)
  "Order diagnostic rows by descending severity, then ascending line."
  (let ((left (plist-get (car a) :severity))
        (right (plist-get (car b) :severity)))
    (if (= left right)
        (< (plist-get (car a) :line) (plist-get (car b) :line))
      (> left right))))

(defun my/flymake-compact-columns ()
  "Format single-buffer diagnostics after Flymake builds the header."
  (when (derived-mode-p 'flymake-diagnostics-buffer-mode)
    (setq header-line-format nil
          tabulated-list-sort-key nil
          tabulated-list-entries (sort tabulated-list-entries #'dev-diagnostics--before-p))
    (let ((keep (cl-loop for field across tabulated-list-format
                         for i from 0
                         unless (member (car field) '("Col" "Origin" "Code"))
                         collect i)))
      (setq tabulated-list-format (cl-map 'vector (lambda (i) (aref tabulated-list-format i)) keep))
      (cl-loop for field across tabulated-list-format
               unless (equal (car field) "Message")
               do (setf (cdddr field) (plist-put (cdddr field) :pad-right
                                               (if (equal (car field) "Line") 4 5))))
      (dolist (entry tabulated-list-entries)
        (setf (cadr entry) (cl-map 'vector (lambda (i) (aref (cadr entry) i)) keep))))))

;;; Doom modeline

(defun my/modeline-flymake-click (event)
  "Browse diagnostics for the window whose counts were clicked."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (flymake-show-buffer-diagnostics))

(defun dev-diagnostics--dim-zero-counts (segment)
  "Gray out zero counts and their icons in Doom's full Flymake display."
  (when (or (eq doom-modeline-check 'full)
            (and (eq doom-modeline-check 'auto) (not doom-modeline--limited-width-p)))
    (let ((replacements
           (cl-loop for (kind . face) in '((error . doom-modeline-urgent)
                                           (warning . doom-modeline-warning)
                                           (note . doom-modeline-info))
                    when (zerop (alist-get kind doom-modeline--flymake-counts))
                    collect (cons face 'dev-theme-zero-count-face))))
      ;; Icons nest the severity face inside :inherit alongside their font.
      ;; Only modify the rendered segment, never Doom's cached icons.
      (when replacements
        (cl-loop for start = 0 then end
                 while (< start (length segment))
                 for end = (next-single-property-change start 'face segment (length segment))
                 for face = (get-text-property start 'face segment)
                 for dimmed = (cl-sublis replacements face)
                 unless (equal face dimmed)
                 do (put-text-property start end 'face dimmed segment))))))

(defun my/modeline-flymake-tooltip (segment)
  (when (and segment (> (length segment) 0))
    (dev-diagnostics--dim-zero-counts segment)
    (put-text-property
     0 (length segment) 'help-echo
     (string-replace "Display minor mode menu" "Browse diagnostics"
                     (get-text-property 0 'help-echo segment))
     segment))
  segment)

(defvar dev-diagnostics--hover nil
  "Window and diagnostics currently under the pointer.")
(defvar dev-diagnostics--timer nil)

(defun dev-diagnostics--at-mouse (mouse)
  "Return the window and Flymake diagnostics at pixel position MOUSE."
  (pcase-let ((`(,frame ,x . ,y) mouse))
    (when-let* (((eq frame (selected-frame))) ((display-graphic-p frame))
                ((wholenump x)) ((wholenump y))
                (pos (posn-at-x-y x y frame))
                ((not (posn-area pos)))
                (win (posn-window pos)) ((window-live-p win))
                (pt (posn-point pos)) ((integerp pt)))
      (with-current-buffer (window-buffer win)
        (when-let* ((overlay (cdr (get-char-property-and-overlay pt 'help-echo win)))
                    (diags
                     (cond
                      ((overlay-get overlay 'dev-diagnostic)
                       (delq nil (mapcar (lambda (o) (overlay-get o 'dev-diagnostic))
                                         (overlays-at pt))))
                      ((and (bound-and-true-p flymake-mode)
                            (overlay-get overlay 'flymake-diagnostic))
                       (flymake-diagnostics pt)))))
          (cons win diags))))))

(defun dev-diagnostics--hide ()
  "Stop tracking the pointer and dismiss any diagnostic tooltip."
  (when dev-diagnostics--timer
    (cancel-timer dev-diagnostics--timer)
    (setq dev-diagnostics--timer nil dev-diagnostics--hover nil)
    (when (featurep 'pretty-menu) (pretty-tooltip-hide))))

(defun dev-diagnostics--entry (diag)
  "Choose an icon and face for DIAG."
  (let ((severity (flymake--severity (flymake-diagnostic-type diag))))
    (append (cond ((>= severity (flymake--severity :error)) '("stop" error))
                  ((>= severity (flymake--severity :warning)) '("alert" warning))
                  (t '("info" font-lock-function-name-face)))
            (list (flymake-diagnostic-text diag)))))

(defun dev-diagnostics--update (show)
  "Check that the tooltip still applies, displaying it on the first tick SHOW."
  (let ((mouse (mouse-pixel-position)))
    (cond
     ((or (active-minibuffer-window) (not (frame-focus-state))
          (bound-and-true-p pretty-menu-active)
          (not (equal dev-diagnostics--hover (dev-diagnostics--at-mouse mouse))))
      (dev-diagnostics--hide))
     (show
      (pretty-tooltip-show (cdr mouse)
                           (mapcar #'dev-diagnostics--entry (cdr dev-diagnostics--hover)))))))

(defun dev-diagnostics--show-help (original help)
  "Route Flymake mouse help to a tooltip and delegate other HELP to ORIGINAL."
  (let ((target (and (stringp help)
                     (dev-diagnostics--at-mouse (mouse-pixel-position)))))
    (if (not target)
        (when original (funcall original help))
      (unless (equal target dev-diagnostics--hover)
        (dev-diagnostics--hide)
        (setq dev-diagnostics--hover target
              dev-diagnostics--timer
              (run-at-time 0.12 0.08
                           (let ((first t))
                             (lambda ()
                               (dev-diagnostics--update first)
                               (setq first nil)))))))))

(defun dev-diagnostics--enable-tooltip ()
  "Enable diagnostic tooltips until `dev-disable'."
  (dev-set 'show-help-function
           (apply-partially #'dev-diagnostics--show-help show-help-function))
  (dev-add-hook 'pre-command-hook #'dev-diagnostics--hide)
  (dev-add-hook 'pretty-menu-open-hook #'dev-diagnostics--hide)
  (dev-on-disable #'dev-diagnostics--hide))

(defun dev-diagnostics--eglot-fixes (diag)
  "Request quick fixes with only DIAG in the LSP diagnostic context."
  (when-let* ((server (and (bound-and-true-p eglot--managed-mode)
                           (eglot-current-server)))
              ((eglot-server-capable :codeActionProvider))
              (data (flymake-diagnostic-data diag))
              (raw (alist-get 'eglot-lsp-diag data))
              (version (or (alist-get 'eglot--doc-version data) eglot--docver))
              ((equal version eglot--docver)))
    (let* ((params (list :textDocument (eglot--TextDocumentIdentifier)
                         :range (plist-get raw :range)
                         :context (list :diagnostics (vector raw) :only ["quickfix"])))
           (actions (eglot--request server :textDocument/codeAction params)))
      (cl-loop for action across actions
               for kind = (plist-get action :kind)
               for targets = (plist-get action :diagnostics)
               when (and (not (plist-get action :disabled))
                         (or (equal kind "quickfix")
                             (and kind (string-prefix-p "quickfix." kind)))
                         (or (seq-empty-p targets) (seq-contains-p targets raw #'equal)))
               collect (cons (plist-get action :title)
                             (apply-partially #'eglot-execute server action))))))

(defun dev-diagnostics--actions (diag)
  "Return (LABEL . FUNCTION) pairs from DIAG's backend only."
  (if (eq (flymake-diagnostic-backend diag) 'eglot-flymake-backend)
      (condition-case err
          (dev-diagnostics--eglot-fixes diag)
        (error (message "Eglot code actions: %s" (error-message-string err)) nil))
    (alist-get 'dev-actions (flymake-diagnostic-data diag))))

(defun dev-diagnostics--menu (event)
  "Show actions for the first diagnostic in Flymake's hover message at EVENT."
  (interactive "e")
  (mouse-set-point event)
  (when-let* ((diag (and (bound-and-true-p flymake-mode)
                         (car (flymake-diagnostics (point))))))
    (let* ((text (flymake-diagnostic-text diag))
           (actions (dev-diagnostics--actions diag)))
      (pretty-menu-show
       event
       (cons (list "Copy diagnostic" (lambda () (kill-new text)) "copy" ?c)
             (cl-loop for (label . fn) in actions
                      for i from 0
                      collect (list label fn "light_bulb" (and (< i 10) (aref "1234567890" i)))))
       (string-join (split-string text) " ")))))

;;; Activation

(defun dev-diagnostics--bind-menu ()
  "Use the diagnostic menu in Flymake buffers until `dev-disable'."
  (require 'flymake)
  (let ((old (lookup-key flymake-mode-map [mouse-3])))
    (define-key flymake-mode-map [mouse-3] #'dev-diagnostics--menu)
    (dev-on-disable (lambda () (define-key flymake-mode-map [mouse-3] old)))))

(defun dev-diagnostics-enable ()
  "Install the diagnostics list and modeline controls until `dev-disable'."
  (dev-diagnostics--bind-menu)
  (dev-diagnostics--enable-tooltip)
  (dev-add-advice 'flymake-show-buffer-diagnostics :after
                  #'my/flymake-select-diagnostics)
  (dev-add-hook 'tabulated-list-revert-hook #'my/flymake-compact-columns)
  (when (fboundp 'doom-modeline--check-keymap)
    (let* ((map (doom-modeline--check-keymap 'flymake))
           (down (lookup-key map [mode-line down-mouse-1]))
           (click (lookup-key map [mode-line mouse-1])))
      (define-key map [mode-line down-mouse-1] #'ignore)
      (define-key map [mode-line mouse-1] #'my/modeline-flymake-click)
      (dev-on-disable
       (lambda ()
         (define-key map [mode-line down-mouse-1] down)
         (define-key map [mode-line mouse-1] click))))
    (dev-add-advice 'doom-modeline--flymake-render :filter-return
                    #'my/modeline-flymake-tooltip)))

(provide 'dev-diagnostics)
;;; dev-diagnostics.el ends here

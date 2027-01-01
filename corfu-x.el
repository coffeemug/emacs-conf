;;; corfu-x.el --- Completion popup appearance and behavior -*- lexical-binding: t; -*-

(defconst corfu-x-row-spacing 4 "Extra pixels between popup rows.")

(defun my/corfu-row-spacing (buffer)
  "Space completion rows before Corfu measures the popup height."
  (when (and (display-graphic-p) (equal (buffer-name buffer) " *corfu*"))
    (with-current-buffer buffer
      (setq-local line-spacing corfu-x-row-spacing)
      ;; The scrollbar sits in the fringe, including the padding beside it.
      (setf (alist-get 'fringe face-remapping-alist) '(corfu-default fringe)
            ;; Thumb rows use their own bitmap faces. Keep the thumb's
            ;; foreground and fill the rest of the row with its background.
            (alist-get 'corfu--bar face-remapping-alist)
            `((:background ,(face-background 'corfu-default nil t)) corfu--bar)
            (alist-get 'corfu--cbar face-remapping-alist)
            `((:background ,(face-background 'corfu-current nil t)) corfu--cbar))))
  buffer)

(defun my/corfu-annotation-column (args)
  "Left-align annotations with at least two spaces after the longest name."
  (let* ((rows (car args))
         (labels (mapcar (lambda (row) (string-trim (nth 2 row))) rows))
         (width (apply #'max 0 (mapcar #'string-width labels))))
    (if (zerop width) args
      (list (cl-mapcar
             (lambda (row label)
               (list (car row) (cadr row)
                     (concat "  " label (make-string (- width (string-width label)) 32))))
             rows labels)))))

(defvar nerd-icons-corfu--space)

(defun my/corfu-icon-padding (formatter)
  "Give graphical completion icons a full space on either side."
  (if (and formatter (display-graphic-p))
      (lambda (candidate)
        (let ((nerd-icons-corfu--space " "))
          (funcall formatter candidate)))
    formatter))

(defvar corfu-auto-commands)

(defun my/corfu-auto-after-dot (fn)
  "Allow Corfu to start automatically only after typing a dot."
  ;; Still run the hook to cancel pending requests on subsequent keys.
  (let ((corfu-auto-commands (and (eq last-command-event ?.)
                                  (eq (char-before) ?.)
                                  corfu-auto-commands)))
    (funcall fn)))

;; When completion is asked for with TAB, just open the popup. By default
;; the text all candidates have in common is inserted first, which after
;; "foo." typed "__" (every candidate was a dunder) and, with the flex
;; matching the SLIME REPL uses, left the cursor in front of it.
(defvar my/corfu-manual-start nil)

(defun my/corfu-mark-manual-start (fn &rest args)
  "Around advice for `corfu--in-region-1': note that completion was asked for."
  (let ((my/corfu-manual-start t)) (apply fn args)))

(defun my/corfu-no-prefix-expansion (fn str table pred pt &rest more)
  "Around advice for `corfu--try-completion': don't insert the common prefix."
  (let ((result (apply fn str table pred pt more)))
    (if (and my/corfu-manual-start (consp result)) (cons str pt) result)))

(defun my/corfu-show-docs ()
  "Show documentation for the selected completion candidate."
  (interactive)
  (unless (and (corfu-popupinfo--visible-p)
               (eq corfu-popupinfo--function #'corfu-popupinfo--get-documentation))
    (corfu-popupinfo-documentation)))

(use-package corfu
  :defer t

  :custom
  (corfu-auto t)
  (corfu-auto-delay 0)             ; Auto completion is restricted to dots.
  (corfu-right-margin-width 1.25)
  (corfu-auto-prefix 2)
  (corfu-cycle t)
  (corfu-preselect 'first)          ; RET accepts the highlighted candidate
  (corfu-popupinfo-delay nil)        ; docs popup only on request

  :config
  (add-to-list 'savehist-additional-variables 'corfu-history)
  (add-to-list 'corfu-continue-commands #'my/corfu-show-docs)

  :bind
  (:map corfu-map
        ("C-n" . corfu-next)
        ("C-p" . corfu-previous)
        ("TAB" . corfu-insert)
        ([tab] . corfu-insert)
        ("RET" . corfu-insert)
        ;; Some modes (the SLIME REPL) bind the Enter key itself, which would
        ;; win over RET and run the line instead of accepting the candidate.
        ([return] . corfu-insert)
        ;; Docs for the highlighted candidate: the same key as docs at the
        ;; cursor outside the list.
        ("C-h ." . my/corfu-show-docs)))

(use-package nerd-icons-corfu
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(defun corfu-x-enable ()
  "Enable shared Corfu behavior until `dev-disable'."
  (require 'corfu)
  (dev-add-hook 'before-save-hook #'corfu-quit)
  (dev-global-mode 'corfu-popupinfo-mode)
  (dev-global-mode 'corfu-history-mode)
  (dev-add-advice 'corfu--make-buffer :filter-return #'my/corfu-row-spacing)
  (dev-add-advice 'corfu--format-candidates :filter-args #'my/corfu-annotation-column)
  (dev-add-advice 'nerd-icons-corfu-formatter :filter-return #'my/corfu-icon-padding)
  (dev-add-advice 'corfu-auto--post-command :around #'my/corfu-auto-after-dot)
  (dev-add-advice 'corfu--in-region-1 :around #'my/corfu-mark-manual-start)
  (dev-add-advice 'corfu--try-completion :around #'my/corfu-no-prefix-expansion))

(provide 'corfu-x)
;;; corfu-x.el ends here

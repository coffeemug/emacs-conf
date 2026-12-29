;;; -*- lexical-binding: t; -*-

;; Shared base for the language-specific files (dev-py.el, ...): the
;; completion popup, Eglot and Flymake. Not loaded at startup and not meant
;; to be loaded on its own; each language file requires it.

(use-package corfu
  :init
  ;; Completion popups only where there is a good source of candidates:
  ;; buffers managed by a language server (Eglot). The language files turn
  ;; it on in other places of their own (dev-py.el: the SLIME REPL).
  (defun my/corfu-follow-eglot ()
    "Turn the completion popup on while Eglot manages this buffer."
    (corfu-mode (if (eglot-managed-p) 1 -1)))
  (add-hook 'eglot-managed-mode-hook #'my/corfu-follow-eglot)
  (corfu-popupinfo-mode)
  (corfu-history-mode)

  ;; When completion is asked for with TAB, just open the popup. By default
  ;; the text all candidates have in common is inserted first, which after
  ;; "foo." typed "__" (every candidate was a dunder) and, with the flex
  ;; matching the SLIME REPL uses, left the cursor in front of it.
  (defvar my/corfu-manual-start nil)
  (define-advice corfu--in-region-1 (:around (fn &rest args) no-prefix-expansion)
    (let ((my/corfu-manual-start t)) (apply fn args)))
  (define-advice corfu--try-completion
      (:around (fn str table pred pt &rest more) no-prefix-expansion)
    (let ((result (apply fn str table pred pt more)))
      (if (and my/corfu-manual-start (consp result)) (cons str pt) result)))

  ;; Order of the list right after a dot ("os.", "foo."): names picked before
  ;; first (most recent first), then ordinary names alphabetically ignoring
  ;; case, then ALL_CAPS constants, then _private names, then __dunder__ names. The language server's
  ;; own order there is plain ASCII, which puts every CONSTANT before the
  ;; functions. Everywhere else the source's own order is kept, since there
  ;; it ranks by relevance (names in scope before auto-imports, and so on).
  (defun my/corfu-attribute-sort (candidates)
    (let ((picked (make-hash-table :test #'equal))
          (position 0))
      (dolist (name (bound-and-true-p corfu-history))
        (unless (gethash name picked) (puthash name position picked))
        (setq position (1+ position)))
      (cl-flet ((key (name)
                  (list (gethash (substring-no-properties name) picked most-positive-fixnum)
                        (cond ((string-prefix-p "__" name) 3)
                              ((string-prefix-p "_" name) 2)
                              ((let ((case-fold-search nil)) ; ALL_CAPS constant
                                 (string-match-p "\\`[A-Z][A-Z0-9_]*\\'" name))
                               1)
                              (t 0))
                        (downcase name))))
        (mapcar #'cdr
                (sort (mapcar (lambda (name) (cons (key name) name)) candidates)
                      (lambda (a b)
                        (pcase-let ((`(,ap ,ac ,an) (car a))
                                    (`(,bp ,bc ,bn) (car b)))
                          (cond ((/= ap bp) (< ap bp))
                                ((/= ac bc) (< ac bc))
                                (t (string< an bn))))))))))

  (define-advice corfu--sort-function (:around (default) attributes-after-dot)
    (if (save-excursion
          (skip-chars-backward "A-Za-z0-9_")
          (eq (char-before) ?.))
        #'my/corfu-attribute-sort
      (funcall default)))

  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  (corfu-cycle t)
  (corfu-preselect 'first)          ; RET accepts the highlighted candidate
  (corfu-popupinfo-delay nil)        ; docs popup only on request

  :config
  (add-to-list 'savehist-additional-variables 'corfu-history)

  :hook
  ((before-save . corfu-quit))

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
        ("C-h ." . corfu-popupinfo-toggle)))

(use-package nerd-icons-corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package eglot
  :ensure nil

  :preface
  ;; Echo-area docs in Eglot buffers, one line: inside a call's parentheses,
  ;; the type line of the function being called ("(function) def f(...) -> T");
  ;; otherwise the type line for the symbol at the cursor, or else a
  ;; diagnostic. Available code actions come last, so they show in the full
  ;; docs (C-h .) and reach the echo area only when there is nothing else.
  (defun my/eglot-eldoc-order ()
    (when (bound-and-true-p eglot--managed-mode)
      (setq-local eldoc-documentation-functions
                  '(my/eglot-call-eldoc
                    eglot-signature-eldoc-function
                    eglot-hover-eldoc-function
                    flymake-eldoc-function
                    eglot-highlight-eldoc-function
                    eglot-code-action-suggestion))))

  :init
  (add-hook 'eglot-managed-mode-hook #'my/eglot-eldoc-order 90)

  :bind (:map eglot-mode-map
              ("C-h ." . my/docs-at-point))

  :config
  (defun my/eglot-call-eldoc (cb &rest _ignored)
    "Docs for the function whose call parentheses the cursor is inside.
Asks the language server for hover information at the function's name."
    (when-let* (((eglot-server-capable :hoverProvider))
                (open (nth 1 (syntax-ppss)))
                ((eq (char-after open) ?\())
                (name-end (save-excursion (goto-char open)
                                          (skip-chars-backward " \t")
                                          (point)))
                ((memq (char-syntax (or (char-before name-end) ?\s)) '(?w ?_))))
      (let ((buf (current-buffer)))
        (eglot--async-request
         (eglot--current-server-or-lose)
         :textDocument/hover (save-excursion
                               (goto-char (1- name-end))
                               (eglot--TextDocumentPositionParams))
         :success-fn (eglot--lambda ((Hover) contents range)
                       (eglot--when-buffer-window buf
                         (let* ((info (unless (seq-empty-p contents)
                                        (eglot--hover-info contents range)))
                                (pos (and info (string-match "\n" info))))
                           (while (and pos (get-text-property pos 'invisible info))
                             (setq pos (string-match "\n" info (1+ pos))))
                           (funcall cb info :echo pos))))
         :hint :my/call-hover))
      t)))

(use-package flymake
  :ensure nil
  :config
  ;; Opening the diagnostics list (clicking a gutter mark, or M-x
  ;; flymake-show-buffer-diagnostics) moves focus to it. RET there jumps to
  ;; the problem, q closes the list.
  (define-advice flymake-show-buffer-diagnostics (:after (&rest _) select-window)
    (when-let* ((window (get-buffer-window (flymake--diagnostics-buffer-name))))
      (select-window window))))

(provide 'dev)

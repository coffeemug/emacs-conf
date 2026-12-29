;;; -*- lexical-binding: t; -*-

;; Shared base for the language-specific files (dev-py.el, ...): the
;; completion popup, Eglot and Flymake. Not loaded at startup and not meant
;; to be loaded on its own; each language file requires it.
;;
;; Everything here can be switched off again. Loading a dev file only
;; defines things; `dev-enable' (called by each language file's own enable
;; command, such as `dev-py-enable') switches them on, and `dev-disable'
;; switches everything off: language servers stopped, hooks, advice and global
;; modes removed. The libraries themselves (corfu, Eglot, ...) stay loaded
;; but do nothing. project-x.el does this when a project is opened and closed.
;;
;; To stay reversible, a dev file must switch things on only from its enable
;; function, and only through the dev-add-hook / dev-add-advice / dev-set /
;; dev-global-mode / dev-on-disable helpers below. Settings that do nothing
;; while the feature is off (a package's own options and keymaps) can stay
;; in ordinary use-package blocks.

;;; Switching on and off

(defvar dev--active nil
  "The dev setups that are switched on, as symbols (dev, dev-py, ...).")

(defvar dev--undo nil
  "Functions that undo what the dev setups switched on, newest first.")

(defun dev-add-hook (hook function &optional depth)
  "Add FUNCTION to HOOK until `dev-disable'."
  (add-hook hook function depth)
  (push (lambda () (remove-hook hook function)) dev--undo))

(defun dev-add-advice (symbol how function)
  "Advise SYMBOL with FUNCTION (see `advice-add' for HOW) until `dev-disable'."
  (advice-add symbol how function)
  (push (lambda () (advice-remove symbol function)) dev--undo))

(defun dev-set (variable value)
  "Set VARIABLE's global value to VALUE until `dev-disable'."
  (let* ((bound (default-boundp variable))
         (old (and bound (default-value variable))))
    (set-default variable value)
    (push (lambda () (if bound (set-default variable old) (makunbound variable)))
          dev--undo)))

(defun dev-global-mode (mode)
  "Turn the global minor MODE on until `dev-disable', unless it is on already."
  (unless (and (boundp mode) (symbol-value mode))
    (funcall mode 1)
    (push (lambda () (funcall mode -1)) dev--undo)))

(defun dev-on-disable (function)
  "Call FUNCTION, with no arguments, when `dev-disable' runs."
  (push function dev--undo))

(defun dev-enable ()
  "Switch on the shared development setup: completion popup, Eglot, Flymake."
  (interactive)
  (unless (memq 'dev dev--active)
    (push 'dev dev--active)
    (require 'corfu)
    ;; Completion popups only where there is a good source of candidates:
    ;; buffers managed by a language server (Eglot). The language files turn
    ;; it on in other places of their own (dev-py.el: the SLIME REPL).
    (dev-add-hook 'eglot-managed-mode-hook #'my/corfu-follow-eglot)
    (dev-add-hook 'eglot-managed-mode-hook #'my/eglot-eldoc-order 90)
    (dev-add-hook 'pre-redisplay-functions #'my/eglot-highlight-hints)
    (dev-add-hook 'before-save-hook #'corfu-quit)
    (dev-global-mode 'corfu-popupinfo-mode)
    (dev-global-mode 'corfu-history-mode)
    (dev-add-advice 'corfu-auto--post-command :around #'my/corfu-auto-after-dot)
    (dev-add-advice 'corfu--in-region-1 :around #'my/corfu-mark-manual-start)
    (dev-add-advice 'corfu--try-completion :around #'my/corfu-no-prefix-expansion)
    (dev-add-advice 'corfu--sort-function :around #'my/corfu-sort-after-dot)
    (dev-add-advice 'flymake-show-buffer-diagnostics :after
                    #'my/flymake-select-diagnostics)
    ;; Registered last, so it runs first on disable, while the hooks above
    ;; are still in place to tidy each buffer as its server goes away.
    (dev-on-disable #'dev--shutdown)))

(defun dev-disable ()
  "Switch off everything the dev files switched on."
  (interactive)
  (while dev--undo
    (with-demoted-errors "dev-disable: %S"
      (funcall (pop dev--undo))))
  (setq dev--active nil))

(defun dev--shutdown ()
  "Stop the language servers and close the completion popup everywhere."
  (when (featurep 'eglot)
    (ignore-errors (eglot-shutdown-all))
    ;; A server that was still starting up is not on Eglot's list yet.
    (dolist (process (process-list))
      (when (string-prefix-p "EGLOT" (process-name process))
        (delete-process process))))
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (bound-and-true-p corfu-mode)
        (corfu-mode -1)))))

;;; Completion popup

(defun my/corfu-follow-eglot ()
  "Turn the completion popup on while Eglot manages this buffer."
  (corfu-mode (if (eglot-managed-p) 1 -1)))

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

;; Order of the list right after a dot ("os.", "foo."): names picked before
;; first (most recent first), then ordinary names alphabetically ignoring
;; case, then ALL_CAPS constants, then _private names, then __dunder__ names.
;; The language server's own order there is plain ASCII, which puts every
;; CONSTANT before the functions. Everywhere else the source's own order is kept, since there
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

(defun my/corfu-sort-after-dot (default)
  "Around advice for `corfu--sort-function': use the order above after a dot."
  (if (save-excursion
        (skip-chars-backward "A-Za-z0-9_")
        (eq (char-before) ?.))
      #'my/corfu-attribute-sort
    (funcall default)))

(use-package corfu
  :defer t

  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  (corfu-cycle t)
  (corfu-preselect 'first)          ; RET accepts the highlighted candidate
  (corfu-popupinfo-delay nil)        ; docs popup only on request

  :config
  (add-to-list 'savehist-additional-variables 'corfu-history)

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
  :after corfu
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

;;; Eglot

;; Inlay hints are display strings, so they don't inherit the line overlay.
(defvar-local my/eglot-highlighted-hints nil)

(defun my/eglot-highlight-hints (_window)
  "Extend the current line's background through Eglot's inlay hints."
  (when (or my/eglot-highlighted-hints (bound-and-true-p eglot-inlay-hints-mode))
    (let* ((line (bound-and-true-p global-hl-line-overlay))
           (hints (when (and (overlayp line) (eq (overlay-buffer line) (current-buffer)))
                    (seq-filter (lambda (ov) (overlay-get ov 'eglot--inlay-hint))
                                (overlays-in (overlay-start line) (overlay-end line))))))
      (unless (equal hints (mapcar #'car my/eglot-highlighted-hints))
        (dolist (saved my/eglot-highlighted-hints)
          (when (overlay-buffer (car saved))
            (apply #'overlay-put saved)))
        (setq my/eglot-highlighted-hints
              (mapcar
               (lambda (ov)
                 (let* ((key (if (overlay-get ov 'before-string) 'before-string 'after-string))
                        (original (overlay-get ov key))
                        (text (copy-sequence original)))
                   (add-face-text-property 0 (length text) 'hl-line t text)
                   (overlay-put ov key text)
                   (list ov key original)))
               hints))))))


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

(use-package eglot
  :ensure nil
  :defer t

  :custom
  ;; A file reached by jumping to a definition outside the project (a
  ;; library's source, say) is handled by the server already running,
  ;; instead of starting another one for it.
  (eglot-extend-to-xref t)
  (eglot-code-action-indications '(eldoc-hint))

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

;;; Flymake

(use-package flymake
  :ensure nil
  :defer t
  :custom
  (flymake-error-bitmap '(exclamation-mark flymake-error-fringe))
  :config
  ;; Use one mark for errors even when Flymake falls back to the margin.
  (put 'flymake-error 'flymake-margin-string '("!" compilation-error))
  ;; Keep warnings and notes in diagnostics and ElDoc without gutter marks.
  (put 'flymake-warning 'before-string "")
  (put 'flymake-note 'before-string ""))

;; Opening the diagnostics list (clicking a gutter mark, or M-x
;; flymake-show-buffer-diagnostics) moves focus to it. RET there jumps to
;; the problem, q closes the list.
(defun my/flymake-select-diagnostics (&rest _)
  "After advice for `flymake-show-buffer-diagnostics': select its window."
  (when-let* ((window (get-buffer-window (flymake--diagnostics-buffer-name))))
    (select-window window)))

(provide 'dev)

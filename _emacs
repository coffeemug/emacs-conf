;;; -*- lexical-binding: t; -*-

(use-package package
  :config
  (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/")))

(use-package use-package
  :init
  (setq use-package-always-ensure t))

(use-package emacs
  :ensure nil

  :init
  (savehist-mode)
  (global-prettify-symbols-mode)
  (recentf-mode)
  ;; Show mouse-over help (such as a diagnostic's message) in the echo area,
  ;; immediately, instead of in a pop-up tooltip after a delay.
  (tooltip-mode -1)
  (add-to-list 'recentf-exclude "ido\\.last\\'")

  :custom
  (frame-title-format "%b")
  (ring-bell-function 'ignore)
  (inhibit-startup-message t)
  (initial-scratch-message "")
  (sentence-end-double-space nil)
  (completion-styles '(flex))
  (completion-ignore-case t)
  (frame-inhibit-implied-resize t)
  (backup-directory-alist `(("." . ,(concat user-emacs-directory "backup"))))
  (custom-file (concat user-emacs-directory "custom.el"))
  (tab-always-indent 'complete)
  (use-short-answers t)

  :config
  (setq org-directory "~/Dropbox/Org/")

  (menu-bar-mode 0)
  (electric-pair-mode t)
  (defun display-startup-echo-area-message ()
    (message "Let the hacking begin!"))
  (toggle-text-mode-auto-fill)

  (when (display-graphic-p)
    (tool-bar-mode 0)
    (scroll-bar-mode -1)
    (pixel-scroll-precision-mode)
    (setq-default cursor-type 'bar))

  ;; Platform specific
  (when (eq system-type 'darwin)
    (setq mac-command-modifier 'meta))
  (when (boundp 'x-super-keysym)
    (setq x-super-keysym 'meta))

  :bind (("C-o" . other-window))

  ;; Specialize isearch
  :config
  (defun my-goto-match-beginning ()
    (when (and isearch-forward isearch-other-end)
      (goto-char isearch-other-end)))

  :hook (isearch-mode-end . my-goto-match-beginning)

  :bind (("C-s" . isearch-forward-regexp)
	 ("C-r" . isearch-backward-regexp)
	 ("M-%" . query-replace-regexp))

  ;; Add "unfill" command
  :config
  (defun unfill-paragraph (&optional region)
    "Takes a multi-line paragraph and makes it into a single line of text."
    (interactive (progn (barf-if-buffer-read-only) '(t)))
    (let ((fill-column (point-max))
          ;; This would override `fill-column' if it's an integer.
          (emacs-lisp-docstring-fill-column t))
      (fill-paragraph nil region)))

  :bind (("C-q" . unfill-paragraph))

  ;; frequent shortcuts
  :config
  (defun jump-to-init-file ()
    (interactive)
    (find-file
     (file-truename user-init-file)))

  (defun find-org-file ()
    (interactive)
    (let ((default-directory org-directory))
      (ido-find-file)))

  (defun jump-to-todo-file ()
    (interactive)
    (find-file
     (concat org-directory "todo.org")))

  :bind (("C-c j ." . jump-to-init-file)
	 ("C-c j d" . jump-to-todo-file)
	 ("C-c j o" . find-org-file)
	 ("C-c j s" . scratch-buffer))
  )

(use-package doom-themes
  :config
  (load-theme 'doom-one t))

(use-package corfu
  :init
  ;; Completion popups only where there is a good source of candidates:
  ;; buffers managed by a language server (Eglot), and the SLIME REPL.
  (defun my/corfu-follow-eglot ()
    "Turn the completion popup on while Eglot manages this buffer."
    (corfu-mode (if (eglot-managed-p) 1 -1)))
  (add-hook 'eglot-managed-mode-hook #'my/corfu-follow-eglot)
  (add-hook 'slime-repl-mode-hook #'corfu-mode)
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
  (tab-always-indent 'complete)     ; TAB indents, or completes if already indented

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

;; Configure completion
(use-package ido
  :config
  (ido-mode 'file)

  (setq confirm-nonexistent-file-or-buffer nil)
  (setq ido-enable-flex-matching t))

(use-package vertico
  :config
  (vertico-mode))

(use-package marginalia
  :config
  (marginalia-mode))

(use-package consult
  :demand t

  :custom
  (consult-preview-key nil)

  :config
  (fset 'vanilla-grep #'grep)
  (fset 'grep #'consult-grep)

  (defun gb/consult--source-recentf-items ()
    (let ((ht (consult--buffer-file-hash))
          file-name-handler-alist ;; No Tramp slowdown please.
          items)
      (dolist (file recentf-list (nreverse items))
	;; Emacs 29 abbreviates file paths by default, see
	;; `recentf-filename-handlers'.
	(unless (eq (aref file 0) ?/)
          (setq file (expand-file-name file)))
	(unless (gethash file ht)
          (push (propertize
		 (file-name-nondirectory file)
		 'multi-category `(file . ,file))
		items)))))

  (plist-put consult-source-recent-file
             :items #'gb/consult--source-recentf-items)

  :bind (
	 ("C-x b" . consult-buffer)
	 ("M-g g" . consult-goto-line)
	 ("M-g M-g" . consult-goto-line)
	 ))

(use-package hl-line
  :config
  (global-hl-line-mode 1))

(use-package nerd-icons)

(use-package nerd-icons-completion
  :after marginalia
  :config
  (nerd-icons-completion-mode))

(use-package project
  :ensure nil
  :custom
  (project-vc-extra-root-markers '(".project")))

(use-package doom-modeline
  :preface
  ;; The Python version in the mode line is the one uv would run from the
  ;; file's directory: the project's .venv inside a uv project, uv's default
  ;; Python elsewhere. That is the same choice the SLIME REPL gets, since it
  ;; is started through uv too. `uv python find' only reports; it never
  ;; creates or syncs an environment. Without uv, doom-modeline's own lookup
  ;; is used.
  (defun my/modeline-python-command ()
    (let ((python (and (executable-find "uv")
                       (car (ignore-errors (process-lines "uv" "python" "find"))))))
      (if (and python (file-executable-p python))
          (list python "--version")
        (doom-modeline-env--python-args))))

  :config
  (doom-modeline-mode 1)
  (with-eval-after-load 'doom-modeline-env
    (setq doom-modeline-env-python-command #'my/modeline-python-command))

  :custom
  (doom-modeline-project-detection 'project)
  (doom-modeline-buffer-file-name-style 'auto))

(use-package which-key
  :config
  (which-key-mode))

(use-package embark
  :bind
  (("C-." . embark-act)
   ("M-." . embark-dwim))
  )

(use-package embark-consult
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package treesit
  :ensure nil
  :custom
  (treesit-enabled-modes t)
  (treesit-auto-install-grammar 'always))

(use-package eldoc
  :ensure nil

  :custom
  (eldoc-echo-area-use-multiline-p nil)   ; echo area: one line of docs

  :init
  ;; C-h . toggles a docs panel at the bottom of the frame, a quarter of its
  ;; height, with the full docs for the thing at the cursor. Focus moves into
  ;; the panel; C-h . again or q closes it and returns to where you were.
  (add-to-list 'display-buffer-alist
               '("\\`\\*eldoc"
                 (display-buffer-reuse-window display-buffer-in-side-window)
                 (side . bottom)
                 (window-height . 0.25)))

  (defun my/docs-at-point ()
    "Toggle the docs panel for the thing at the cursor."
    (interactive)
    (let ((panel (and (bound-and-true-p eldoc--doc-buffer)
                      (buffer-live-p eldoc--doc-buffer)
                      (get-buffer-window eldoc--doc-buffer))))
      (cond (panel (quit-window nil panel))
            ((bound-and-true-p eldoc-mode)
             (eldoc-doc-buffer t)
             (when-let* ((window (get-buffer-window eldoc--doc-buffer)))
               (select-window window)))
            (t (call-interactively #'display-local-help)))))
  (keymap-global-set "C-h ." #'my/docs-at-point))

(use-package eglot
  :ensure nil

  :preface
  ;; Python uses basedpyright (a pyright fork that also has docstrings for
  ;; C-implemented builtins). Install it with: uv tool install basedpyright
  ;; On a machine without it, Python files simply open without Eglot.
  (defun my/python-eglot-ensure ()
    (when (executable-find "basedpyright-langserver")
      (eglot-ensure)))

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
  (add-hook 'python-base-mode-hook #'my/python-eglot-ensure)
  (add-hook 'eglot-managed-mode-hook #'my/eglot-eldoc-order 90)
  ;; SLIME adds its own signature display to Python buffers when it loads into
  ;; them; put the order back afterwards.
  (add-hook 'slime-autodoc-mode-hook #'my/eglot-eldoc-order 90)

  :hook ((c-ts-mode . eglot-ensure)
	 (c++-ts-mode . eglot-ensure))

  :bind (:map eglot-mode-map
              ("C-h ." . my/docs-at-point))

  :config
  (add-to-list 'eglot-server-programs
               '((python-mode python-ts-mode) "basedpyright-langserver" "--stdio"))

  ;; Point basedpyright at the project's own .venv when it has one; otherwise
  ;; it checks against the system Python and cannot see the project's
  ;; packages. Strictness is "standard", the same as pyright's default;
  ;; basedpyright's own default ("recommended") reports a good deal more.
  (setq-default eglot-workspace-configuration
                (lambda (_server)
                  ;; Called with `default-directory' set to the project root.
                  (let ((python (expand-file-name ".venv/bin/python")))
                    `(:basedpyright (:analysis (:typeCheckingMode "standard"))
                      ,@(when (file-executable-p python)
                          `(:python (:pythonPath ,python)))))))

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

(use-package python
  :ensure nil
  :custom
  ;; Don't announce "Can't guess python-indent-offset" for files with no
  ;; indented code to guess from; the default of 4 is still used.
  (python-indent-guess-indent-offset-verbose nil))

;; Python interactive development with SLIME: swanky-python, a Python backend
;; for SLIME. M-x slime in a project starts Python and connects to it.
;;
;; Neither swanky-python nor slime-star is in a package archive; they are git
;; checkouts under site-lisp/ in the Emacs directory. To set up a machine:
;;   cd <emacs dir>/site-lisp
;;   git clone https://github.com/sczi/swanky-python
;;   git clone --recursive https://github.com/mmontone/slime-star
;; and install uv. swanky-python follows its main branch, which needs Python
;; 3.15+; update with git pull. Without the swanky-python checkout or uv this
;; whole block is skipped; slime-star is optional.
;;
;; swanky-python's README warns that it takes SLIME over for Python, so do
;; Common Lisp work in a separate Emacs without it.
(defvar my/swanky-python-dir
  (expand-file-name "site-lisp/swanky-python" user-emacs-directory))
(defvar my/slime-star-dir
  (expand-file-name "site-lisp/slime-star" user-emacs-directory))
(defun my/swanky-python-available-p ()
  (and (file-directory-p my/swanky-python-dir)
       (executable-find "uv")))

(use-package py-isort
  :if (my/swanky-python-available-p))

(use-package slime
  :if (my/swanky-python-available-p)

  :init
  (add-to-list 'load-path (expand-file-name "slimy-python" my/swanky-python-dir))
  (setq slime-contribs '(slime-py slime-fancy))
  (when (file-directory-p my/slime-star-dir)
    (add-to-list 'load-path my/slime-star-dir)
    (add-to-list 'slime-contribs 'slime-star t))

  :config
  ;; Start the project's Python through uv, with swanky-python added for that
  ;; run only, so nothing is installed into the project's own environment.
  (add-to-list 'slime-lisp-implementations
               `(uv-swanky ("uv" "run" "--with-editable" ,my/swanky-python-dir
                            "python")))
  (setq slime-default-lisp 'uv-swanky)
  ;; MELPA's SLIME reports no version, which would otherwise raise a
  ;; "Versions differ ... Continue?" prompt on every connection.
  (setq slime-protocol-version 'ignore)
  ;; Completion-as-you-type (corfu) and SLIME's blocking requests get in each
  ;; other's way in two ways, both ending in "Reply to canceled synchronous
  ;; eval request":
  ;; - corfu abandons a request when the next key arrives, so let each request
  ;;   finish (C-g still interrupts one);
  ;; - corfu's timer can fire while a request (say, from TAB) is still waiting
  ;;   and start a second one inside it; the first reply then cancels the
  ;;   second. A completion request that would start inside another request
  ;;   is skipped instead: it reports no candidates.
  (defvar my/slime-eval-in-progress nil)
  (define-advice slime-eval (:around (eval-fn sexp &rest arguments) finish-request)
    (unless (and my/slime-eval-in-progress
                 (memq (car-safe sexp) '(swank:fuzzy-completions
                                         swank:simple-completions
                                         swank:completions)))
      (let ((throw-on-input nil)
            (my/slime-eval-in-progress t))
        (apply eval-fn sexp arguments))))
  ;; Right after a dot, tell the completion popup to open immediately, as it
  ;; does in files. Without this hint the popup waits for two typed characters,
  ;; so "foo." showed nothing in the REPL even though SLIME had candidates.
  (define-advice slime-py-complete-symbol (:filter-return (result) open-after-dot)
    (if (and result (eq (char-before (car result)) ?.))
        (append result '(:company-prefix-length t))
      result))
  ;; swanky-python makes the "(" key print SLIME's own signature line
  ;; ("f(x)") in the echo area. In buffers the language server manages, type
  ;; a plain "(" instead, so the echo area keeps a single source (see the
  ;; Eglot block above). The SLIME REPL is unaffected.
  (define-advice slime-py-open-paren (:around (open-paren n) plain-in-eglot-buffers)
    (interactive "p")
    (if (bound-and-true-p eglot--managed-mode)
        (progn (setq this-command 'self-insert-command)
               (self-insert-command n))
      (funcall open-paren n)))
  ;; Load the contribs now, so Python buffers get SLIME's keys from the start.
  ;; slime-star's files predate Emacs 31's "missing lexical-binding cookie"
  ;; warning; silence it for this load only.
  (let ((warning-inhibit-types '((files missing-lexbind-cookie))))
    (slime-setup)))

(use-package uniquify
  :ensure nil
  :custom
  (uniquify-buffer-name-style 'forward))

(use-package exec-path-from-shell
  :if (eq system-type 'darwin)
  :init (exec-path-from-shell-initialize))

(use-package org
  :ensure nil

  ;; general stuff
  :custom
  (org-default-notes-file (concat org-directory "default.org"))
  (org-startup-folded 'overview)
  (org-fontify-done-headline nil)
  (org-todo-keyword-faces '(("CHECK" . org-warning)))

  ;; style heading markup
  :config
  (setq org-heading-markup-alpha-factor 0.5)

  (defun blend-colors (color1 color2 alpha)
    (apply 'color-rgb-to-hex
           `(,@(cl-mapcar (lambda (x y) (+ (* x alpha) (* y (- 1 alpha))))
			  (color-name-to-rgb color1)
			  (color-name-to-rgb color2))
	     2)))

  (defun org-de-emphasized-face (level)
    (let ((org-face (nth (1- (min level org-n-level-faces)) org-level-faces)))
      `(:inherit ,org-face :foreground ,(blend-colors
					 (face-foreground org-face nil t)
					 (face-background 'default nil t)
					 org-heading-markup-alpha-factor))))

  :hook (org-mode . (lambda ()
  		      (font-lock-add-keywords
  		       nil
  		       '(("^\\(\\*+\\) "
  			  (0 (let ((level (- (match-end 0) (match-beginning 0) 1)))
  			       (put-text-property (match-beginning 0)
  						  (- (match-end 0) 1)
  						  'face
  						  (org-de-emphasized-face level)))))))))

  ;; style list bullet points and horizontal separators
  :hook (org-mode . (lambda ()
		      (font-lock-add-keywords
		       nil
		       '(("^[[:space:]]*\\(-\\) " 1 'shadow)
			 ("^-\\{5,\\}" 0 'shadow)))))

  ;; style emphasis markup
  :config
  (defun org-emphasis-markup-matcher (limit)
    (let* ((ok (re-search-forward org-emph-re limit t))
	   (start-pos (match-beginning 2))
	   (end-pos (match-end 2)))
      (when ok
	(set-match-data
	 (list start-pos end-pos
	       start-pos (+ start-pos 1)
	       (- end-pos 1) end-pos)))
      ok))

  :hook (org-mode . (lambda ()
		      (font-lock-add-keywords
		       nil
		       `((org-emphasis-markup-matcher
			  (1 'shadow)
			  (2 'shadow))))))
  )

(use-package markdown-mode)

(use-package css-mode
  :ensure nil
  :custom
  (css-indent-offset 2))

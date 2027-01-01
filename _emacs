;;; -*- lexical-binding: t; -*-

;; Local packages live alongside this file, even when the init file is symlinked.
(add-to-list 'load-path
             (file-name-directory (file-truename (or load-file-name buffer-file-name))))
(require 'window-x)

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
    (setq-default cursor-type 'bar))

  ;; A daemon can start before its first graphical frame.
  (when (or (display-graphic-p) (daemonp))
    (pixel-scroll-precision-mode 1))

  ;; Platform specific
  (when (eq system-type 'darwin)
    (setq mac-command-modifier 'meta))
  (when (boundp 'x-super-keysym)
    (setq x-super-keysym 'meta))

  (defun my/goto-definition-at-mouse (event)
    "Run the clicked buffer's M-. command at EVENT."
    (interactive "e")
    (mouse-set-point event)
    (let ((this-command (key-binding (kbd "M-."))))
      (call-interactively this-command)))

  (defun my/beginning-of-line (arg)
    "Move to the first nonblank character if it precedes point, else line start.
With a numeric argument other than 1, use normal C-a behavior."
    (interactive "^p")
    (let ((origin (point)))
      (move-beginning-of-line arg)
      (when (and (= arg 1) (< (point) origin))
        (let ((start (point)))
          (skip-chars-forward "[:space:]" origin)
          (when (= (point) origin)
            (goto-char start))))))

  :bind (("C-a" . my/beginning-of-line)
         ("C-o" . other-window)
         ([mouse-3] . mouse-set-point)
         ([M-down-mouse-1] . ignore)
         ([M-mouse-1] . my/goto-definition-at-mouse))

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
  ;; Keep the original prompt for M-x grep-classic and preserve Lisp
  ;; calls to grep, which always supply a shell command.
  (require 'grep)
  (unless (fboundp 'grep-classic)
    (defalias 'grep-classic (symbol-function 'grep)))

  (defun my/grep-interactive (original &rest args)
    "Use Consult for interactive grep."
    (interactive)
    (if args
        (apply original args)
      (call-interactively #'consult-ripgrep)))
  (advice-add 'grep :around #'my/grep-interactive)

  ;; Consult inverts this same regexp list for C-x b SPC.
  (defun my-consult-filter-popups (consult &rest args)
    (let* ((popups (when (bound-and-true-p popper-x-mode)
                     (seq-filter #'popper-x-captures-p (buffer-list))))
           (consult-buffer-filter
            (if popups
                (cons (concat "\\`" (regexp-opt (mapcar #'buffer-name popups)) "\\'")
                      consult-buffer-filter)
              consult-buffer-filter)))
      (apply consult args)))
  (advice-add 'consult-buffer :around #'my-consult-filter-popups)

  ;; Consult already hides internal buffers in the normal list.  Keep
  ;; them out of the inverted list too, including Popper's blank panel.
  (plist-put consult-source-hidden-buffer :items
             (lambda ()
               (consult--buffer-query
                :sort 'visibility :filter 'invert :buffer-list t
                :predicate (lambda (buf) (not (string-prefix-p " " (buffer-name buf))))
                :as #'consult--buffer-pair)))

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

  (defun my-consult-buffer (here)
    "From a panel or tool buffer, switch in the last editor window.
With a prefix argument HERE, run Consult in the selected window."
    (interactive "P")
    (if-let* ((origin (selected-window))
              ((and (not here) (not (window-x-editor-p origin))))
              (target (window-x-last-editor)))
        (progn
          (select-window target)
          (condition-case err
              (consult-buffer)
            (quit (when (window-live-p origin) (select-window origin))
                  (signal (car err) (cdr err)))))
      (consult-buffer)))

  :bind (
	 ("C-x b" . my-consult-buffer)
	 ("M-g g" . consult-goto-line)
	 ("M-g M-g" . consult-goto-line)
	 ))

(use-package hl-line
  :config
  (global-hl-line-mode 1))

(use-package scroll-hl-line
  :ensure nil)

(use-package pgtk-scroll
  :ensure nil
  :if (and (eq system-type 'gnu/linux) (featurep 'pgtk))
  :custom
  (mouse-wheel-progressive-speed nil)
  (pixel-scroll-precision-interpolate-mice nil)
  (pixel-scroll-precision-large-scroll-height nil))

(use-package nerd-icons)

(use-package nerd-icons-completion
  :after marginalia
  :config
  (nerd-icons-completion-mode))

(use-package doom-modeline
  :config
  (doom-modeline-mode 1)

  :custom
  (doom-modeline-project-detection 'project)
  (doom-modeline-buffer-file-name-style 'auto))

(use-package which-key
  :config
  (which-key-mode))

(use-package popper-x
  :ensure popper
  :custom
  (popper-x-exclude-buffers
   (list (rx buffer-start "*scratch*" buffer-end)))
  (popper-x-noisy-buffers
   (list (rx buffer-start "*"
             (or "Messages*" "Warnings*" "Flymake log*" "EGLOT " "inferior-lisp*"
                 "slime-events*" "slime-compilation*"))))
  :config
  (popper-x-mode 1))

(use-package treesit
  :ensure nil
  :custom
  (treesit-enabled-modes t)
  (treesit-auto-install-grammar 'always))

(use-package eldoc
  :ensure nil

  :custom
  (eldoc-idle-delay 0.05)
  (eldoc-echo-area-use-multiline-p nil)   ; echo area: one line of docs

  :config
  ;; The idle timer can fire between mouse-down and mouse-up.
  (eldoc-add-command 'mouse-drag-region))

(use-package slime-repl
  :ensure nil
  :defer t
  :custom-face
  (slime-repl-output-face ((t (:inherit default)))))

(use-package python
  :ensure nil
  :custom
  ;; Don't announce "Can't guess python-indent-offset" for files with no
  ;; indented code to guess from; the default of 4 is still used.
  (python-indent-guess-indent-offset-verbose nil))

(use-package uniquify
  :ensure nil
  :custom
  (uniquify-buffer-name-style 'forward))

(use-package exec-path-from-shell
  :if (eq system-type 'darwin)
  :init (exec-path-from-shell-initialize))

(use-package org
  :ensure nil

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

;; One open project at a time, with its language-specific setup.
(use-package project-x
  :ensure nil)

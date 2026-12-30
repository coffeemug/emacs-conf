;;; -*- lexical-binding: t; -*-

;; Local packages live alongside this file, even when the init file is symlinked.
(add-to-list 'load-path
             (file-name-directory (file-truename (or load-file-name buffer-file-name))))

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
  ;; Keep logs and transient panels under C-x b SPC, including in projects.
  ;; Leave interactive buffers such as *scratch*, shells and REPLs visible.
  (add-to-list 'consult-buffer-filter
               (rx buffer-start "*"
                   (or "EGLOT " "slime-help:" "eldoc"
                       "Messages*" "Warnings*" "inferior-lisp*"
                       "slime-events*" "slime-compilation*" "slime-inspector*"
                       "Python documentation*")))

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
    "Switch in the last editing window from a popup, or HERE with a prefix."
    (interactive "P")
    (if-let* ((popup (and (not here) (bound-and-true-p popper-mode)
                          (assq (selected-window) popper-open-popup-alist)))
              (target (get-mru-window nil nil t t)))
        (progn
          (select-window target)
          (condition-case err
              (consult-buffer)
            (quit (when (window-live-p (car popup)) (select-window (car popup)))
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

(use-package popper
  :bind (("C-." . popper-toggle)
         ("C-M-`" . popper-toggle-type))
  :init
  (setq popper-reference-buffers
        `("\\*Messages\\*$" "\\*Warnings\\*$"
          ,(rx buffer-start "*Process List*" buffer-end)
          ,(rx buffer-start "*inferior-lisp*")
          ,(rx buffer-start "*slime-events*" buffer-end)
          ,(rx buffer-start "*slime-source*" buffer-end)
          ,(rx buffer-start "*slime-repl" (or space "*"))
          ,(rx buffer-start "*sldb" (or space "*"))
	  ,(rx buffer-start "*Ido Completions*" buffer-end)
          help-mode compilation-mode slime-repl-mode sldb-mode slime-inspector-mode))
  (setq popper-window-height
        (lambda (win)
          (fit-window-to-buffer win
                                (floor (frame-height) 3)
                                (floor (frame-height) 4))))
  (popper-mode 1)
  :config
  ;; Keep the last closed popup first, even when new buffers have no display time.
  (defun my-popper-refresh ()
    (let ((previous popper-buried-popup-alist))
      (setq popper-buried-popup-alist nil)
      (popper--find-buried-popups)
      (dolist (group popper-buried-popup-alist)
        (let ((old (alist-get (car group) previous nil nil #'equal))
              (new (cdr group)))
          (setcdr group (append (seq-filter (lambda (p) (rassq (cdr p) new)) old)
                                (seq-remove (lambda (p) (rassq (cdr p) old)) new)))))))

  (defun my-popper-refresh-on-open (&rest _)
    (unless popper-open-popup-alist (my-popper-refresh)))
  (advice-add 'popper-toggle :before #'my-popper-refresh-on-open)

  ;; Direct displays (e.g. C-c C-z) bypass popper-toggle.
  (defun my-popper-refresh-direct-display (&rest _)
    (unless (memq this-command '(popper-toggle popper-cycle popper-cycle-backwards))
      (my-popper-refresh)))
  (advice-add 'popper-select-popup-at-bottom :after #'my-popper-refresh-direct-display)

  (defun my-popper-window-command (command)
    (when (assq (selected-window) popper-open-popup-alist)
      ;; Popper hides all visible popups when there's nothing to cycle to.
      (let ((group (when popper-group-function (funcall popper-group-function))))
        (if (alist-get group popper-buried-popup-alist nil nil #'equal)
            command
          #'ignore))))
  ;; C-[ is ESC. Decode it before Meta prefix lookup on graphical terminals.
  (defun my-popper-decode-bracket (frame)
    (with-selected-frame frame
      (when (display-graphic-p)
        (define-key input-decode-map [27]
                    '(menu-item "" [popper-back]
                      :filter (lambda (key)
                                (when (and popper-mode
                                           (assq (selected-window) popper-open-popup-alist))
                                  key)))))))
  (add-hook 'after-make-frame-functions #'my-popper-decode-bracket)
  (mapc #'my-popper-decode-bracket (frame-list))
  (let ((map (make-sparse-keymap)))
    (dolist (key '("<popper-back>" "M-[" "M-{"))
      (define-key map (kbd key)
                  '(menu-item "" popper-cycle-backwards :filter my-popper-window-command)))
    (dolist (key '("C-]" "M-]" "M-}"))
      (define-key map (kbd key)
                  '(menu-item "" popper-cycle :filter my-popper-window-command)))
    (add-to-list 'minor-mode-map-alist (cons 'popper-mode map))))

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

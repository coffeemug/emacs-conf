;;; -*- lexical-binding: t; -*-

;; Python development: basedpyright through Eglot, and interactive work with
;; SLIME (swanky-python). Not loaded at startup: project-x.el loads it when
;; a Python project is opened, or load it by hand. Loading switches it on;
;; `dev-disable' switches it (and every other dev setup) off again, and
;; `dev-py-enable' switches it back on. See dev.el for how that works.

(let ((dir (file-name-directory (or load-file-name buffer-file-name))))
  (require 'dev (expand-file-name "dev.el" dir))
  (require 'modifier-keys (expand-file-name "modifier-keys.el" dir))
  (require 'dev-py-ruff (expand-file-name "dev-py-ruff.el" dir))
  (require 'dev-py-docs (expand-file-name "dev-py-docs.el" dir)))

(defun dev-py-switch-to-repl ()
  "Open the REPL in the debugger frame at point, or switch to it as usual."
  (interactive)
  (if (and (derived-mode-p 'sldb-mode) (get-text-property (point) 'frame))
      (slime-py-set-repl-to-frame)
    (slime-switch-to-output-buffer)))

(defun dev-py--show-repl-definition (location)
  "Visit LOCATION in the last editor window, leaving the REPL panel open."
  (if (not location)
      (message "Definition not found.")
    (slime-push-definition-stack)
    (when-let* ((popup (window-parameter nil 'window-side))
                (editor (get-mru-window nil nil t t)))
      (select-window editor))
    (slime-pop-to-location location)))

(defun dev-py-repl-find-definition ()
  "Find the live object's source, falling back to Jedi for names like range."
  (interactive)
  (if (and (slime-connected-p) (equal (slime-lisp-implementation-name) "python"))
      (let ((name (or (slime-symbol-at-point) (user-error "No Python name at point")))
            (origin (selected-window))
            (pos (point)))
        (slime-eval-async
            `(swank:find-definition-for-thing (swank-common:resolve-name ,name))
          (lambda (location)
            (if location
                (dev-py--show-repl-definition location)
              ;; Jedi asks Emacs for the selected window's current input.
              (when (and (eq origin (selected-window))
                         (eq (current-buffer) (window-buffer origin))
                         (= pos (point)) (equal name (slime-symbol-at-point)))
                (slime-eval-async '(swank:find-definition)
                  #'dev-py--show-repl-definition))))))
    (call-interactively #'slime-edit-definition)))

(defun dev-py--bind-repl-definition ()
  (let* ((key [remap slime-edit-definition])
         (previous (lookup-key slime-repl-mode-map key)))
    (define-key slime-repl-mode-map key #'dev-py-repl-find-definition)
    (dev-on-disable (lambda () (define-key slime-repl-mode-map key previous)))))

(define-minor-mode dev-py-repl-keys-mode
  "Make the project's SLIME REPL accessible from every buffer."
  :global t
  :keymap (define-keymap "C-c C-z" #'dev-py-switch-to-repl))

(defun dev-py-eval-region-or-defun ()
  "Evaluate the active region, or the definition or statement at point."
  (interactive)
  (call-interactively (if (use-region-p) #'slime-eval-region #'slime-eval-defun)))

(defun dev-py-load-or-show-errors ()
  "Show existing Flymake errors or compile and load the Python file."
  (interactive)
  (if (and (derived-mode-p 'python-mode 'python-ts-mode)
           (bound-and-true-p flymake-mode)
           (seq-some (lambda (diagnostic)
                       (>= (flymake--severity (flymake-diagnostic-type diagnostic))
                           (flymake--severity :error)))
                     (flymake-diagnostics)))
      (flymake-show-buffer-diagnostics)
    (call-interactively #'slime-compile-and-load-file)))

(defun dev-py-enable ()
  "Switch on the Python development setup."
  (interactive)
  (unless (memq 'dev-py dev--active)
    ;; Restore the default checker after Eglot restores its saved backends.
    (dev-on-disable #'dev-py--restore-checker)
    (dev-enable)
    (dev-add-advice 'corfu--sort-function :around #'my/corfu-sort-after-dot)
    (push 'dev-py dev--active)
    (dev-py--enable-flymake-display)
    (dev-py--disable-default-checker)
    (dev-py-ruff-enable)
    (dev-py--setup-typeshed)
    (dev-py--bind-source-keys)
    (dev-py--enable-semantic-colors)
    (dev-add-hook 'python-base-mode-hook #'my/python-eglot-ensure)
    (dev-set 'eldoc-display-functions
             (cl-substitute #'my/python-eldoc-echo #'eldoc-display-in-echo-area
                            (default-value 'eldoc-display-functions)))
    (dev-add-hook 'pre-command-hook #'my/python-hover-clear)
    (let ((timer (run-with-timer 0.05 0.05 #'my/python-hover-update)))
      (dev-on-disable (lambda ()
                        (cancel-timer timer)
                        (my/python-hover-clear))))
    (when (require 'doom-modeline-env nil t)
      (dev-set 'doom-modeline-env-python-command #'my/modeline-python-command))
    (if (not (my/swanky-python-available-p))
        (when (bound-and-true-p project-x-current)
          (display-warning 'dev-py
                           (if (executable-find "uv")
                               (format "Swanky checkout missing: %s" my/swanky-python-dir)
                             "Cannot start Swanky: uv is not on PATH")
                           :error))
      (dev-py--slime-hooks-on)
      (require 'slime-presentations)
      (dev-py--bind-repl-definition)
      ;; SLIME attaches this map to live objects, including REPL results.
      (let ((previous (lookup-key slime-presentation-map [mouse-1])))
        (define-key slime-presentation-map [mouse-1]
                    #'slime-inspect-presentation-at-mouse)
        (dev-on-disable
         (lambda () (define-key slime-presentation-map [mouse-1] previous))))
      (let ((previous (lookup-key slime-inspector-mode-map ",")))
        (define-key slime-inspector-mode-map "," #'dev-py-inspector-options)
        (dev-on-disable
         (lambda () (define-key slime-inspector-mode-map "," previous))))
      ;; Swanky doesn't implement compile-defun.  Use C-c C-c for evaluation.
      ;; C-c ~ should switch modules without changing Python's working directory.
      (pcase-dolist (`(,key . ,command)
                     '(([remap slime-compile-defun] . dev-py-eval-region-or-defun)
                       ([remap slime-compile-and-load-file] . dev-py-load-or-show-errors)
                       ([remap slime-sync-package-and-default-directory] . my/slime-sync-package)))
        (let ((previous (lookup-key python-base-mode-map key)))
          (define-key python-base-mode-map key command)
          (dev-on-disable
           (lambda () (define-key python-base-mode-map key previous)))))
      ;; Eglot remaps display-local-help, so bind the key directly.
      ;; The SLIME REPL inherits Python's map through slime-py.
      (keymap-set python-base-mode-map "C-h ." #'my/python-docs-at-point)
      (dev-on-disable (lambda () (keymap-unset python-base-mode-map "C-h ." t)))
      ;; The completion popup in the REPL too.
      (dev-add-hook 'slime-repl-mode-hook #'corfu-mode)
      (dev-add-hook 'slime-repl-mode-hook #'dev-py--repl-display)
      ;; SLIME adds its own signature display to Python buffers when it loads
      ;; into them; put the echo-area order from dev.el back afterwards.
      (dev-add-hook 'slime-autodoc-mode-hook #'my/eglot-eldoc-order 90)
      ;; Swanky returns nil after loading a file.  Inline messages need text.
      (when (fboundp 'slime-star-display-eval-result)
        (dev-add-advice 'slime-star-display-eval-result :before-while #'stringp))
      (dev-add-advice 'slime-eval :around #'my/slime-finish-request)
      (dev-add-advice 'slime-y-or-n-p :around #'dev-py--auto-load-module)
      (dev-add-advice 'slime-repl-set-package :around #'dev-py--switch-module)
      (dev-add-advice 'slime-sync-package-and-default-directory :before
                      #'dev-py--load-module-before-sync)
      (dev-add-advice 'slime-py-complete-symbol :filter-return
                      #'my/slime-py-open-after-dot)
      (dev-add-advice 'slime-py-open-paren :around
                      #'my/slime-py-plain-paren-in-eglot)
      ;; SLIME shows the inferior process at launch and the REPL on connection.
      (dev-add-advice 'slime-start :around #'dev-py--slime-start)
      (dev-add-advice 'slime-attempt-connection :around #'dev-py--slime-poll)
      (dev-add-advice 'slime-hide-inferior-lisp-buffer :override #'ignore)
      (dev-on-disable #'dev-py--slime-shutdown)
      (when (bound-and-true-p project-x-current)
        (dev-global-mode 'dev-py-repl-keys-mode)
        (unless (or (slime-connected-p) slime-connect-retry-timer
                    (get-buffer-process "*inferior-lisp*"))
          (condition-case err
              (slime 'uv-swanky)
            (error (display-warning 'dev-py (error-message-string err) :error))))))))

;;; Flymake diagnostics

(defun my/modeline-flymake-click (event)
  "Browse diagnostics for the window whose counts were clicked."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (flymake-show-buffer-diagnostics))

(defun dev-py--diagnostic-before-p (a b)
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
          tabulated-list-entries (sort tabulated-list-entries #'dev-py--diagnostic-before-p))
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

(defun dev-py--dim-zero-counts (segment)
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
    (dev-py--dim-zero-counts segment)
    (put-text-property
     0 (length segment) 'help-echo
     (string-replace "Display minor mode menu" "Browse diagnostics"
                     (get-text-property 0 'help-echo segment))
     segment))
  segment)

(defvar-local dev-py--removed-checker nil)

(defun dev-py--quiet-typeshed ()
  "Keep navigation but disable Flymake in bundled typeshed stubs."
  (when (and (bound-and-true-p flymake-mode)
             (derived-mode-p 'python-base-mode)
             buffer-file-name
             (string-match-p
              (rx "/" (or "site-packages/" "dist-packages/" "jedi/third_party/"
                          "basedpyright/dist/" "pyright/dist/")
                  (optional (* any) "/")
                  (or "typeshed" "typeshed-fallback") "/"
                  (* any) ".pyi" eos)
              buffer-file-name))
    ;; Ignore late diagnostic reports from the still-running server.
    (when (bound-and-true-p eglot--flymake-report-fn)
      (setq-local eglot--flymake-report-fn nil))
    (flymake-mode -1)))

(defun dev-py--setup-typeshed ()
  ;; Eglot and Ruff can both enable Flymake after the major mode starts.
  (dev-add-hook 'python-base-mode-hook #'dev-py--quiet-typeshed 95)
  (dev-add-hook 'eglot-managed-mode-hook #'dev-py--quiet-typeshed 95)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (bound-and-true-p flymake-mode)
        (dev-py--quiet-typeshed)
        (unless flymake-mode
          (let ((stub buffer))
            (dev-on-disable
             (lambda ()
               (when (buffer-live-p stub)
                 (with-current-buffer stub (flymake-mode 1)))))))))))

(defun dev-py--remove-checker ()
  "Remove Python's standalone checker before Ruff starts Flymake."
  (when (and (derived-mode-p 'python-base-mode)
             (memq #'python-flymake flymake-diagnostic-functions))
    (remove-hook 'flymake-diagnostic-functions #'python-flymake t)
    (setq dev-py--removed-checker t)))

(defun dev-py--disable-default-checker ()
  (dev-add-hook 'python-base-mode-hook #'dev-py--remove-checker -90)
  (dev-add-hook 'eglot-managed-mode-hook #'dev-py--remove-checker -90)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (dev-py--remove-checker))))

(defun dev-py--restore-checker ()
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when dev-py--removed-checker
        (add-hook 'flymake-diagnostic-functions #'python-flymake nil t)
        (setq dev-py--removed-checker nil)))))

(defun dev-py--enable-flymake-display ()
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

;;; Inspector options

(defvar hydra-hint-display-type)

(defun dev-py--close-inspector-hydra ()
  (when (and (bound-and-true-p hydra-curr-map)
             (eq hydra-curr-map dev-py-options/keymap))
    (let ((hydra-hint-display-type 'message))
      (hydra-keyboard-quit))))

(defun dev-py--set-inspector-options (options keys)
  (slime-py--inspector-update `(inspector:set-filter-options ',keys))
  ;; Rebuild immediately from the requested state.  SLIME refreshes
  ;; the inspector asynchronously, so a new query could be stale.
  (dev-py--show-inspector-options options keys))

(defun dev-py-inspector-options ()
  "Toggle filters in the current Swanky inspector view until dismissed."
  (interactive)
  (require 'hydra)
  (if-let* ((options (slime-eval '(inspector:inspector-view-options))))
      (progn
        (add-hook 'kill-buffer-hook #'dev-py--close-inspector-hydra nil t)
        (dev-py--show-inspector-options
         options (cl-loop for (key _ on) in options when on collect key)))
    (message "No options")))

(defun dev-py--show-inspector-options (options enabled)
  (let ((hydra-hint-display-type 'message))
    (eval
     `(defhydra dev-py-options (:exit t)
        "Options"
        ,@(cl-loop for (key label) in options
                   for on = (member key enabled)
                   for next = (if on (remove key enabled) (cons key enabled))
                   collect (list key `(dev-py--set-inspector-options ',options ',next)
                                 (if on (concat "✓ " label) label)))
        ("r" (dev-py--set-inspector-options ',options nil) "reset")
        ("," nil "close")
        ("q" nil))
     t)
    (dev-py-options/body)))

;;; Python source bindings

(defun dev-py--bind-source-keys ()
  ;; The SLIME REPL also inherits python-base-mode-map.
  (require 'python)
  (dolist (map (list python-mode-map python-ts-mode-map))
    (keymap-set map "TAB" #'dev-py-tab)
    (keymap-set map "<backtab>" #'dev-py-backtab)
    ;; SLIME's minor modes bind M-. directly.  Meta-click follows M-.
    ;; Use Basedpyright through xref while Eglot manages the source.
    (define-key map [remap slime-edit-definition]
                '(menu-item "" xref-find-definitions
                            :filter (lambda (cmd) (and (bound-and-true-p eglot--managed-mode)
                                                       cmd))))
    (dev-on-disable
     (lambda ()
       (keymap-unset map "TAB" t)
       (keymap-unset map "<backtab>" t)
       (define-key map [remap slime-edit-definition] nil)))))

;;; Python indentation

(defun dev-py--next-indent (backward &optional minimum)
  "Cycle through Python indentation levels at point, respecting MINIMUM."
  (let* ((here (current-indentation))
         (levels (seq-filter (lambda (n) (>= n (or minimum 0)))
                             (python-indent-calculate-levels)))
         (ordered (if backward (reverse levels) levels)))
    (or (seq-find (lambda (n) (if backward (< n here) (> n here))) ordered)
        (car ordered) here)))

(defun dev-py--cycle-region (backward)
  "Move selected lines together, cycling from the first nonblank line."
  (let ((deactivate-mark nil)
        (end (region-end))
        start leftmost)
    (save-excursion
      (goto-char (region-beginning))
      (beginning-of-line)
      (while (< (point) end)
        (back-to-indentation)
        (unless (eolp)
          (unless start
            (setq start (line-beginning-position) leftmost (current-column)))
          (setq leftmost (min leftmost (current-column))))
        (forward-line 1))
      (when start
        (goto-char start)
        (let* ((here (current-indentation))
               ;; A later line may be further left.  Never flatten the block.
               (minimum (- here leftmost))
               (delta (- (dev-py--next-indent backward minimum) here)))
          (unless (zerop delta)
            (indent-rigidly start end delta)))))))

(defun dev-py-tab (&optional backward)
  "Cycle indentation in a region or leading whitespace, otherwise complete.
With BACKWARD, cycle in reverse anywhere on the line."
  (interactive)
  (cond ((use-region-p) (dev-py--cycle-region backward))
        ((<= (current-column) (current-indentation))
         (indent-line-to (dev-py--next-indent backward))
         (back-to-indentation))
        (backward
         (save-excursion
           (indent-line-to (dev-py--next-indent t))))
        (t (completion-at-point))))

(defun dev-py-backtab ()
  "Cycle indentation in reverse anywhere on the line or in the region."
  (interactive)
  (dev-py-tab t))

;;; REPL display

;; `pixel-scroll-precision-mode' (on in the init file) lets the line the
;; cursor is on stay cut off at the bottom of a window. In the REPL that is
;; the line being typed, whenever the window is not a whole number of lines
;; tall. Ask for the whole line there.
(defun dev-py--repl-display ()
  (setq-local make-cursor-line-fully-visible t))

;;; Python attribute completion

;; After a dot, group ordinary names, ALL_CAPS constants, _private names,
;; then __dunder__ names. Within each group, show recent picks first and
;; sort the rest alphabetically ignoring case. Keep server order elsewhere.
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
                        (cond ((/= ac bc) (< ac bc))
                              ((/= ap bp) (< ap bp))
                              (t (string< an bn))))))))))

(defun my/corfu-sort-after-dot (default)
  "Around advice for `corfu--sort-function': use the order above after a dot."
  (if (and (or (derived-mode-p 'python-base-mode)
               (and (derived-mode-p 'slime-repl-mode)
                    (slime-connected-p)
                    (equal (slime-lisp-implementation-name) "python")))
           (save-excursion
             (skip-chars-backward "A-Za-z0-9_")
             (eq (char-before) ?.)))
      #'my/corfu-attribute-sort
    (funcall default)))

;;; Python syntax highlighting

(defun dev-py--match-literal (limit)
  (let ((case-fold-search nil))
    (catch 'found
      (while (re-search-forward (rx symbol-start (or "True" "False" "None") symbol-end) limit t)
        (unless (save-excursion (nth 8 (syntax-ppss (match-beginning 0))))
          (throw 'found t))))))

(defun dev-py--bracket-face ()
  "Distinguish collection construction from indexing, types and interpolation."
  (let ((parent (when (derived-mode-p 'python-ts-mode)
                  (treesit-node-type (treesit-node-parent (treesit-node-at (match-beginning 0)))))))
    (cond ((equal parent "type_parameter") 'dev-theme-grouping-face)
          ((equal parent "subscript") 'dev-theme-indexing-face)
          ((member parent '("interpolation" "format_expression")) 'dev-theme-accent-face)
          (t 'dev-theme-collection-face))))

(defun dev-py--match-brace (limit)
  "Match collection and interpolation braces, leaving literal text alone."
  (catch 'found
    (while (re-search-forward "[{}]" limit t)
      (let ((pos (match-beginning 0)))
        (when (if (derived-mode-p 'python-ts-mode)
                  (member (treesit-node-type (treesit-node-parent (treesit-node-at pos)))
                          '("dictionary" "set" "dictionary_comprehension"
                            "set_comprehension" "interpolation" "format_expression"))
                (not (save-excursion (nth 8 (syntax-ppss pos)))))
          (throw 'found t))))))

(defun dev-py--match-definition (limit)
  "Match the defining keyword and name before LIMIT."
  (when (derived-mode-p 'python-ts-mode)
    (catch 'found
      (while (re-search-forward
              (rx line-start (* blank) (group (? "async" (+ blank)) (or "def" "class"))
                  (+ blank) (group (+ (or word "_"))))
              limit t)
        (let ((node (treesit-node-at (match-beginning 2))))
          (when (member (treesit-node-type (treesit-node-parent node))
                        '("function_definition" "class_definition"))
            (throw 'found t)))))))

(defun dev-py--match-self (limit)
  "Match self as an identifier, excluding attribute names."
  (when (derived-mode-p 'python-ts-mode)
    (let ((case-fold-search nil))
      (catch 'found
        (while (re-search-forward (rx symbol-start "self" symbol-end) limit t)
          (let ((node (treesit-node-at (match-beginning 0))))
            (when (and (equal (treesit-node-type node) "identifier")
                       (not (equal (treesit-node-field-name node) "attribute")))
              (throw 'found t))))))))

(defun dev-py--match-keyword-argument (limit)
  "Match the name of a keyword argument in a call before LIMIT."
  (when (derived-mode-p 'python-ts-mode)
    (catch 'found
      (while (re-search-forward
              (rx symbol-start (group (+ (or word "_"))) (* blank) "=") limit t)
        (let ((node (treesit-node-at (match-beginning 1))))
          (when (and (equal (treesit-node-field-name node) "name")
                     (equal (treesit-node-type (treesit-node-parent node))
                            "keyword_argument"))
            (throw 'found t)))))))

(defconst dev-py--theme-keywords
  `((dev-py--match-literal (0 'font-lock-number-face t))
    (dev-py--match-self (0 'dev-theme-instance-face prepend))
    (dev-py--match-keyword-argument (1 'dev-theme-identifier-face prepend))
    (dev-py--match-definition
     (1 'dev-theme-definition-face prepend)
     (2 (if (equal (match-string-no-properties 1) "class")
            'dev-theme-definition-face
          'dev-theme-function-definition-face) prepend))
    ;; Keep existing faces in strings, comments and numeric literals.
    (,(rx (any "()")) (0 'dev-theme-grouping-face keep))
    (,(rx (any "[]")) (0 (dev-py--bracket-face) keep))
    (dev-py--match-brace (0 (dev-py--bracket-face) t))
    ("->" (0 'dev-theme-accent-face keep))
    (,(rx (or ":=" (any "=+*/%@<>!&|^~-"))) (0 'dev-theme-operator-face keep))
    (,(rx (any ".,:;")) (0 'dev-theme-punctuation-face keep))))

(defun dev-py--semantic-colors ()
  (when (derived-mode-p 'python-mode 'python-ts-mode)
    (dev-theme-apply dev-py--theme-keywords)))

(defun dev-py--enable-semantic-colors ()
  (dev-add-hook 'python-base-mode-hook #'dev-py--semantic-colors)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (dev-py--semantic-colors))))

;;; Eglot

;; Python uses basedpyright (a pyright fork that also has docstrings for
;; C-implemented builtins). Install it with: uv tool install basedpyright
;; On a machine without it, Python files simply open without Eglot.
(defun my/python-eglot-ensure ()
  (when (executable-find "basedpyright-langserver")
    (eglot-ensure)))

(use-package eglot
  :ensure nil
  :defer t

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
                    `(:basedpyright
                      (:analysis
                       (:typeCheckingMode "standard"
                        :inlayHints (:functionReturnTypes t
                                     :variableTypes :json-false
                                     :callArgumentNames :json-false
                                     :genericTypes :json-false)))
                      ,@(when (file-executable-p python)
                          `(:python (:pythonPath ,python))))))))

;;; Mode line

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

;;; SLIME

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

;; Swanky's package list only includes modules already in sys.modules.
(defun dev-py--project-modules (project)
  "Return an alist of module names and files without importing anything."
  (let ((root (project-root project))
        (files (make-hash-table :test #'equal))
        modules)
    (dolist (file (project-files project))
      (when (and (string-suffix-p ".py" file) (file-regular-p file))
        (puthash (file-relative-name file root) file files)))
    (maphash
     (lambda (path file)
       (let* ((dir (if (and (string-prefix-p "src/" path)
                            (not (gethash "src/__init__.py" files)))
                       "src/" ""))
              (base (file-name-sans-extension (string-remove-prefix dir path)))
              (parts (split-string base "/")))
         ;; Each parent directory must be a regular Python package.
         (when (and (seq-every-p (lambda (part)
                                   (string-match-p "\\`[[:alpha:]_][[:alnum:]_]*\\'" part))
                                 parts)
                    (cl-loop for parent in (butlast parts)
                             do (setq dir (concat dir parent "/"))
                             always (gethash (concat dir "__init__.py") files)))
           (when (equal (car (last parts)) "__init__")
             (setq parts (butlast parts)))
           (when parts
             (push (cons (string-join parts ".") file) modules)))))
     files)
    modules))

(defun dev-py--auto-load-module (ask thread tag question)
  "Accept Swanky's module import prompt and pass other questions to ASK."
  (if (and (let ((case-fold-search nil))
             (string-match-p (rx string-start "load module "
                                 (+ (not (any space "?"))) "?" string-end)
                             question))
           (equal (slime-lisp-implementation-name) "python"))
      (slime-dispatch-event `(:emacs-return ,thread ,tag t))
    (funcall ask thread tag question)))

(defun dev-py--load-module-before-sync ()
  "Import the current Python file before SLIME checks whether its package exists."
  (when (and (derived-mode-p 'python-base-mode)
             buffer-file-name (file-regular-p buffer-file-name)
             (equal (slime-lisp-implementation-name) "python"))
    (let ((file (slime-to-lisp-filename buffer-file-name)))
      ;; Loading an already imported file would re-execute its top-level code.
      (unless (slime-eval `(cl:packagep (swank::guess-package ,file)))
        (slime-eval `(swank:load-file ,file))))))

(defun my/slime-sync-package ()
  "Switch the REPL to the current Python module without changing directory."
  (interactive)
  (dev-py--load-module-before-sync)
  (slime-repl-set-package (slime-current-package)))

(defvar vertico-sort-override-function)
(defvar dev-py--module-history nil
  "Minibuffer history for Swanky's package switcher, saved by Savehist.")

(defun dev-py--read-module (modules loaded initial)
  "Put project modules first and private names last in the package prompt."
  (let ((project-names (make-hash-table :test #'equal)))
    (dolist (module modules)
      (puthash (car module) t project-names))
    (let ((vertico-sort-override-function
           (lambda (candidates)
             (let (local external private)
               (dolist (name (vertico-sort-history-alpha candidates))
                 (cond ((and (not (equal name "__main__"))
                             (string-match-p (rx (or string-start ".") "_") name))
                        (push name private))
                       ((gethash name project-names) (push name local))
                       (t (push name external))))
               (nconc (nreverse local) (nreverse external) (nreverse private))))))
      (completing-read "Package: " (delete-dups (append loaded (mapcar #'car modules)))
                       nil t initial 'dev-py--module-history))))

(defun dev-py--switch-module (switch name)
  "Offer project modules for ,in-package and import only the chosen one."
  (interactive
   (lambda (spec)
     (if-let* ((project (or (bound-and-true-p project-x-current) (project-current)))
               ((equal (slime-lisp-implementation-name) "python")))
         (let* ((loaded (slime-eval '(swank:list-all-package-names t)))
                (modules (dev-py--project-modules project))
                (guess (ignore-errors
                         (slime-eval `(swank::guess-package ,(slime-current-package)))))
                (initial (unless (equal guess (slime-lisp-package)) guess))
                (name (dev-py--read-module modules loaded initial)))
           (when-let* ((file (cdr (assoc name modules)))
                       ((not (member name loaded))))
             (slime-eval `(swank:load-file ,(slime-to-lisp-filename file))))
           (list name))
       (advice-eval-interactive-spec spec))))
  (funcall switch name))

(defun my/uv-swanky-options ()
  "Start uv in the active project even when SLIME is launched from scratch."
  (let ((project (bound-and-true-p project-x-current)))
    ;; Swanky sends its startup code over stdin.  With -c, __main__ has no
    ;; __file__, so multiprocessing workers won't try to reload "<stdin>".
    `(("uv" "run" "--with-editable" ,my/swanky-python-dir
       "python" "-c" "import sys; exec(sys.stdin.read())")
      ,@(when project
          (list :directory (expand-file-name (project-root project)))))))

(use-package slime
  :if (my/swanky-python-available-p)
  :defer t

  :init
  (add-to-list 'load-path (expand-file-name "slimy-python" my/swanky-python-dir))
  (setq slime-contribs '(slime-py slime-fancy))
  (when (file-directory-p my/slime-star-dir)
    (add-to-list 'load-path my/slime-star-dir)
    (add-to-list 'slime-contribs 'slime-star t))

  :config
  ;; Start the project's Python through uv, with swanky-python added for that
  ;; run only, so nothing is installed into the project's own environment.
  (setf (alist-get 'uv-swanky slime-lisp-implementations)
        '(my/uv-swanky-options))
  (setq slime-default-lisp 'uv-swanky)
  ;; MELPA's SLIME reports no version, which would otherwise raise a
  ;; "Versions differ ... Continue?" prompt on every connection.
  (setq slime-protocol-version 'ignore)
)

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

(defun my/slime-finish-request (eval-fn sexp &rest arguments)
  "Around advice for `slime-eval', see above."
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
(defun my/slime-py-open-after-dot (result)
  "Filter-return advice for `slime-py-complete-symbol', see above."
  (if (and result (eq (char-before (car result)) ?.))
      (append result '(:company-prefix-length t))
    result))

;; swanky-python makes the "(" key print SLIME's own signature line
;; ("f(x)") in the echo area. In buffers the language server manages, type
;; a plain "(" instead, so the echo area keeps a single source (see the
;; Eglot block in dev.el). The SLIME REPL is unaffected.
(defun my/slime-py-plain-paren-in-eglot (open-paren n)
  "Around advice for `slime-py-open-paren', see above."
  (interactive "p")
  (if (bound-and-true-p eglot--managed-mode)
      (progn (setq this-command 'self-insert-command)
             (self-insert-command n))
    (funcall open-paren n)))

;; SLIME's Python support hooks itself into Python buffers the moment it is
;; loaded, with no switch to take it out again. So the first time, note
;; which functions it added to the hooks below; switching off removes
;; exactly those, and switching on again puts them back in the same order.
(defconst dev-py--slime-hook-names
  '(python-base-mode-hook lisp-mode-hook after-save-hook after-revert-hook))

(defvar dev-py--slime-hooks 'unknown
  "What SLIME added to `dev-py--slime-hook-names': ((HOOK FUNCTION...) ...).")

(defun dev-py--slime-hooks-on ()
  (require 'python)
  (if (eq dev-py--slime-hooks 'unknown)
      (let ((before (mapcar (lambda (hook)
                              (cons hook (and (default-boundp hook)
                                              (copy-sequence (default-value hook)))))
                            dev-py--slime-hook-names)))
        ;; Load SLIME and its contribs now, so Python buffers get SLIME's
        ;; keys from the start. Keep slime-star's obsolete macro and missing
        ;; lexical-binding warnings out of the way during this load.
        (let ((warning-inhibit-types '((files missing-lexbind-cookie)))
              (warning-minimum-level :error)
              (inhibit-message t))
          (require 'slime)
          (slime-setup))
        (setq dev-py--slime-hooks
              (mapcar (lambda (entry)
                        (cons (car entry)
                              (seq-difference (default-value (car entry))
                                              (cdr entry))))
                      before)))
    (pcase-dolist (`(,hook . ,functions) dev-py--slime-hooks)
      (dolist (function (reverse functions))
        (add-hook hook function))))
  (dev-on-disable
   (lambda ()
     (pcase-dolist (`(,hook . ,functions) dev-py--slime-hooks)
       (dolist (function functions)
         (remove-hook hook function))))))

(defun dev-py--slime-start (start &rest args)
  "Launch Swanky without displaying the inferior process buffer."
  (let ((display-buffer-overriding-action '(display-buffer-no-window (allow-no-window . t))))
    (save-current-buffer (apply start args))))

(defun dev-py--slime-poll (poll process &rest args)
  "Silence SLIME's port polling, but show the process log on failure."
  (if (process-live-p process)
      (let ((inhibit-message t)) (apply poll process args))
    (slime-cancel-connect-retry-timer)
    (when-let* ((buffer (process-buffer process))) (display-buffer buffer))
    (message "Swanky failed to start (exit status %s)" (process-exit-status process))))

(defun dev-py--slime-shutdown ()
  "Disconnect SLIME, kill its buffers and take it out of the buffers left."
  (slime-cancel-connect-retry-timer)
  ;; A synchronous eval can leave a zero-delay read queued for the old socket.
  (cancel-function-timers #'slime-process-available-input)
  (let ((inhibit-message t))
    (ignore-errors (slime-disconnect-all)))
  (let ((kill-buffer-query-functions nil))
    (dolist (buffer (buffer-list))
      (when (buffer-live-p buffer)
        (if (string-match-p "\\`\\*\\(slime\\|inferior-lisp\\|sldb\\)"
                            (buffer-name buffer))
            (let ((inhibit-message t)) (kill-buffer buffer))
          (with-current-buffer buffer
            (dolist (mode '(slime-autodoc-mode slime-editing-mode slime-mode))
              (when (and (boundp mode) (symbol-value mode))
                (ignore-errors (funcall mode -1))))))))))

(provide 'dev-py)

(dev-py-enable)

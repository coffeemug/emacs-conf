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
  (require 'dev-py-slime (expand-file-name "dev-py-slime.el" dir))
  (require 'dev-py-docs (expand-file-name "dev-py-docs.el" dir)))

(defun dev-py-enable ()
  "Switch on the Python development setup."
  (interactive)
  (unless (memq 'dev-py dev--active)
    ;; Restore the default checker after Eglot restores its saved backends.
    (dev-on-disable #'dev-py--restore-checkers)
    (dev-enable)
    (dev-add-advice 'corfu--sort-function :around #'my/corfu-sort-after-dot)
    (push 'dev-py dev--active)
    (dev-py--setup-checkers)
    (dev-py-ruff-enable)
    (dev-py--bind-source-keys)
    (dev-py--enable-semantic-colors)
    (dev-add-hook 'python-base-mode-hook #'my/python-eglot-ensure)
    (when (require 'doom-modeline-env nil t)
      (dev-set 'doom-modeline-env-python-command #'my/modeline-python-command))
    (dev-py-docs-enable)
    (dev-py-slime-enable)))

;;; Python checker selection

(defvar-local dev-py--removed-checker nil)
(defvar-local dev-py--stub-state nil
  "Saved (LOCAL-P EGLOT-EXCLUSIONS FLYMAKE-ACTIVE-P) for a bundled stub.")

(defun dev-py-bundled-stub-p ()
  "Return non-nil for typeshed files bundled with Python tooling."
  (and buffer-file-name
       (string-match-p
        (rx "/" (or "site-packages/" "dist-packages/" "jedi/third_party/"
                    "basedpyright/dist/" "pyright/dist/")
            (optional (* any) "/")
            (or "typeshed" "typeshed-fallback") "/"
            (* any) ".pyi" eos)
        buffer-file-name)))

(defun dev-py--configure-checkers ()
  "Choose checkers before Eglot and Ruff set up a Python buffer."
  (when (derived-mode-p 'python-base-mode)
    (when (memq #'python-flymake flymake-diagnostic-functions)
      (remove-hook 'flymake-diagnostic-functions #'python-flymake t)
      (setq dev-py--removed-checker t))
    (when (and (not dev-py--stub-state) (dev-py-bundled-stub-p))
      ;; Keep Eglot navigation in bundled stubs, without starting Flymake.
      (setq dev-py--stub-state (list (local-variable-p 'eglot-stay-out-of)
                                     (bound-and-true-p eglot-stay-out-of)
                                     flymake-mode))
      (setq-local eglot-stay-out-of (cons 'flymake (bound-and-true-p eglot-stay-out-of)))
      ;; A stub already open when the project starts may have diagnostics.
      (when flymake-mode
        (when (bound-and-true-p eglot--flymake-report-fn)
          (setq-local eglot--flymake-report-fn nil))
        (flymake-mode -1)))))

(defun dev-py--setup-checkers ()
  (dev-add-hook 'python-base-mode-hook #'dev-py--configure-checkers -90)
  (dev-add-hook 'eglot-managed-mode-hook #'dev-py--configure-checkers -90)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (dev-py--configure-checkers))))

(defun dev-py--restore-checkers ()
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when dev-py--removed-checker
        (add-hook 'flymake-diagnostic-functions #'python-flymake nil t)
        (setq dev-py--removed-checker nil))
      (when dev-py--stub-state
        (pcase-let ((`(,local ,previous ,active) dev-py--stub-state))
          (setq dev-py--stub-state nil)
          (if local
              (setq-local eglot-stay-out-of previous)
            (kill-local-variable 'eglot-stay-out-of))
          (when active (flymake-mode 1)))))))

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

(provide 'dev-py)

(dev-py-enable)

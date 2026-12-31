;;; -*- lexical-binding: t; -*-

;; Python development: basedpyright through Eglot, and interactive work with
;; SLIME (swanky-python). Not loaded at startup: project-x.el loads it when
;; a Python project is opened, or load it by hand. Loading switches it on;
;; `dev-disable' switches it (and every other dev setup) off again, and
;; `dev-py-enable' switches it back on. See dev.el for how that works.

(require 'dev (expand-file-name
               "dev.el" (file-name-directory (or load-file-name buffer-file-name))))

(define-minor-mode dev-py-repl-keys-mode
  "Make the project's SLIME REPL accessible from every buffer."
  :global t
  :keymap (define-keymap "C-c C-z" #'slime-switch-to-output-buffer))

(defun dev-py-enable ()
  "Switch on the Python development setup."
  (interactive)
  (unless (memq 'dev-py dev--active)
    (dev-enable)
    (dev-add-advice 'corfu--sort-function :around #'my/corfu-sort-after-dot)
    (push 'dev-py dev--active)
    (dev-add-hook 'python-base-mode-hook #'my/python-eglot-ensure)
    (dev-set 'eldoc-display-functions
             (cl-substitute #'my/python-eldoc-echo #'eldoc-display-in-echo-area
                            (default-value 'eldoc-display-functions)))
    ;; Wait for treemacs: setting its list earlier would lose its defaults.
    (with-eval-after-load 'treemacs
      (when (memq 'dev-py dev--active)
        (add-to-list 'treemacs-ignored-file-predicates #'dev-py--tree-ignore-p)))
    (dev-on-disable
     (lambda ()
       (when (boundp 'treemacs-ignored-file-predicates)
         (setq treemacs-ignored-file-predicates
               (delq #'dev-py--tree-ignore-p treemacs-ignored-file-predicates)))))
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
      ;; SLIME attaches this map to live objects, including REPL results.
      (let ((previous (lookup-key slime-presentation-map [mouse-1])))
        (define-key slime-presentation-map [mouse-1]
                    #'slime-inspect-presentation-at-mouse)
        (dev-on-disable
         (lambda () (define-key slime-presentation-map [mouse-1] previous))))
      (let ((previous (lookup-key slime-inspector-mode-map ",")))
        (define-key slime-inspector-mode-map "," #'slime-py-inspector-options)
        (dev-on-disable
         (lambda () (define-key slime-inspector-mode-map "," previous))))
      ;; C-c C-c is SLIME's compile-defun, which swanky-python doesn't
      ;; implement; in Python buffers make it evaluate the definition instead.
      ;; C-c ~ should switch modules without changing Python's working directory.
      (pcase-dolist (`(,key . ,command)
                     '(([remap slime-compile-defun] . slime-eval-defun)
                       ([remap slime-sync-package-and-default-directory] . my/slime-sync-package)))
        (let ((previous (lookup-key python-base-mode-map key)))
          (define-key python-base-mode-map key command)
          (dev-on-disable
           (lambda () (define-key python-base-mode-map key previous)))))
      ;; The completion popup in the REPL too.
      (dev-add-hook 'slime-repl-mode-hook #'corfu-mode)
      (dev-add-hook 'slime-repl-mode-hook #'dev-py--repl-display)
      ;; SLIME adds its own signature display to Python buffers when it loads
      ;; into them; put the echo-area order from dev.el back afterwards.
      (dev-add-hook 'slime-autodoc-mode-hook #'my/eglot-eldoc-order 90)
      (dev-add-advice 'my/docs-at-point :around #'my/python-docs-at-point)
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

;;; File tree

;; Keep __pycache__ out of the treemacs side panel. Git ignores it already,
;; but treemacs learns that too late for a directory Python has just made:
;; it then folds the new __pycache__ into a collapsed row such as src/pkg,
;; and the package's own files vanish from the tree until a refresh.
(defun dev-py--tree-ignore-p (filename _path)
  "Say whether treemacs should leave out FILENAME; see above."
  (string= filename "__pycache__"))

;;; REPL display

;; `pixel-scroll-precision-mode' (on in the init file) lets the line the
;; cursor is on stay cut off at the bottom of a window. In the REPL that is
;; the line being typed, whenever the window is not a whole number of lines
;; tall. Ask for the whole line there.
(defun dev-py--repl-display ()
  (face-remap-add-relative 'slime-repl-output-face 'default)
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

;;; Eglot

;; Python uses basedpyright (a pyright fork that also has docstrings for
;; C-implemented builtins). Install it with: uv tool install basedpyright
;; On a machine without it, Python files simply open without Eglot.
(defun my/python-eglot-ensure ()
  (when (executable-find "basedpyright-langserver")
    (eglot-ensure)))

(defun my/python-hover-summary (text width)
  "Compact a multiline basedpyright signature in TEXT to fit WIDTH columns."
  (save-match-data
    (when (string-match
           (rx string-start (? "```python\n") (? (or "(method) " "(function) "))
               (? "async ") "def " (group (+ (or word "_")) "(") "\n"
               (group (+ (seq blank (* nonl) "\n")))
               (group ") -> " (+ nonl)))
           text)
      (let* ((name (match-string 1 text))
             (params (match-string 2 text))
             (result (match-string 3 text))
             (args (replace-regexp-in-string "\n[ \t]*" " " (string-trim params)))
             (full (concat name args result)))
        (if (<= (string-width full) width) full (concat name "…" result))))))

(defun my/python-eldoc-echo (docs interactive)
  "Shorten a leading Python hover only in ElDoc's one-line echo area."
  (when-let* (((derived-mode-p 'python-base-mode))
              (doc (car docs))
              ((eq (plist-get (cdr doc) :origin) #'eglot-hover-eldoc-function))
              (summary (my/python-hover-summary
                        (car doc) (1- (window-width (minibuffer-window))))))
    ;; Keep the original docs intact for the other ElDoc display functions.
    (let ((props (plist-put (copy-sequence (cdr doc)) :echo summary)))
      (setq docs (cons (cons (car doc) props) (cdr docs)))))
  (eldoc-display-in-echo-area docs interactive))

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
                    `(:basedpyright (:analysis (:typeCheckingMode "standard"))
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

(defun my/python-hover ()
  "Get fresh hover data for the symbol at point on an explicit help request."
  (when (bound-and-true-p eglot--managed-mode)
    (ignore-errors
      (plist-get (jsonrpc-request (eglot-current-server) :textDocument/hover
                                  (eglot--TextDocumentPositionParams) :timeout 2)
                 :contents))))

(defun my/python-docs-indent ()
  "Render basedpyright's leading HTML spaces as indentation."
  (save-excursion
    (goto-char (point-min))
    (while (re-search-forward "^\\(?:&nbsp;\\)+" nil t)
      (replace-match (make-string (/ (- (match-end 0) (match-beginning 0)) 6) ?\s)
                     t t))))

(defun my/python-docs-at-point (fallback)
  "Show Eglot hover docs when available.
With a prefix argument, open the full SLIME help page instead."
  (if (not (derived-mode-p 'python-base-mode 'slime-repl-mode))
      (funcall fallback)
    (let* ((hover (unless current-prefix-arg (my/python-hover)))
           (text (and hover (ignore-errors (eglot--hover-info hover))))
           (name (and (not text)
                      (fboundp 'slime-py-help-symbol)
                      (slime-connected-p)
                      (equal (slime-lisp-implementation-name) "python")
                      (slime-symbol-at-point))))
      (cond
       (text
        ;; Keep this explicit request separate from ElDoc's idle updates.
        (let ((buffer (get-buffer-create "*Python documentation*")))
          (with-current-buffer buffer
            (special-mode)
            (visual-line-mode 1)
            (let ((inhibit-read-only t))
              (erase-buffer)
              (insert text)
              (my/python-docs-indent)
              (goto-char (point-min))))
          (pop-to-buffer buffer)))
       (current-prefix-arg
        (unless name
          (user-error "SLIME help needs a connected Python session and a symbol at point"))
        (slime-py-help-symbol name))
       (t
        (unless (and name (ignore-errors (bufferp (slime-py-help-symbol name))))
          (funcall fallback)))))))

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

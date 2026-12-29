;;; -*- lexical-binding: t; -*-

;; Python development: basedpyright through Eglot, and interactive work with
;; SLIME (swanky-python). Not loaded at startup; load this file by hand.

(require 'dev (expand-file-name
               "dev.el" (file-name-directory (or load-file-name buffer-file-name))))

(use-package eglot
  :ensure nil
  :defer t

  :preface
  ;; Python uses basedpyright (a pyright fork that also has docstrings for
  ;; C-implemented builtins). Install it with: uv tool install basedpyright
  ;; On a machine without it, Python files simply open without Eglot.
  (defun my/python-eglot-ensure ()
    (when (executable-find "basedpyright-langserver")
      (eglot-ensure)))

  :init
  (add-hook 'python-base-mode-hook #'my/python-eglot-ensure)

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
(with-eval-after-load 'doom-modeline-env
  (setq doom-modeline-env-python-command #'my/modeline-python-command))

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
  ;; The completion popup in the REPL too.
  (add-hook 'slime-repl-mode-hook #'corfu-mode)
  ;; SLIME adds its own signature display to Python buffers when it loads into
  ;; them; put the echo-area order from dev.el back afterwards.
  (add-hook 'slime-autodoc-mode-hook #'my/eglot-eldoc-order 90)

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
  ;; Eglot block in dev.el). The SLIME REPL is unaffected.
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

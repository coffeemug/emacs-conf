;;; dev-py-slime.el --- Interactive Python with Swanky  -*- lexical-binding: t; -*-

(require 'window-x
         (expand-file-name "window-x.el"
                           (file-name-directory (or load-file-name buffer-file-name))))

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
  (setq slime-protocol-version 'ignore))

;;; Activation

(defun dev-py-slime-enable ()
  "Set up SLIME when available and start Swanky for an active project."
  (if (not (my/swanky-python-available-p))
      (when (bound-and-true-p project-x-current)
        (display-warning 'dev-py
                         (if (executable-find "uv")
                             (format "Swanky checkout missing: %s" my/swanky-python-dir)
                           "Cannot start Swanky: uv is not on PATH")
                         :error))
    (dev-py--slime-hooks-on)
    (require 'slime-presentations)
    (dev-py--bind-slime-keys)
    (dev-py--install-slime-hooks-and-advice)
    (dev-on-disable #'dev-py--slime-shutdown)
    (when (bound-and-true-p project-x-current)
      (dev-py--start-project-repl))))

(defun dev-py--start-project-repl ()
  (dev-global-mode 'dev-py-repl-keys-mode)
  (unless (or (slime-connected-p) slime-connect-retry-timer
              (get-buffer-process "*inferior-lisp*"))
    (condition-case err
        (slime 'uv-swanky)
      (error (display-warning 'dev-py (error-message-string err) :error)))))

(defun dev-py--bind-slime-keys ()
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
       (lambda () (define-key python-base-mode-map key previous))))))

(defun dev-py--repl-autodoc-context (parse)
  "Skip signature lookup when Swanky cannot scan an unfinished REPL call."
  (if (derived-mode-p 'slime-repl-mode)
      (condition-case nil (funcall parse) (scan-error nil))
    (funcall parse)))

(defun dev-py--install-slime-hooks-and-advice ()
  (require 'eglot)
  (dev-py--install-measurements)
  (dev-py--install-profile-bars)
  (dev-add-advice 'slime-handle-repl-shortcut :around #'dev-py--shortcut-menu)
  (dev-add-hook 'slime-repl-mode-hook #'dev-py--repl-enable-checks)
  (dev-add-advice 'slime-repl-insert-prompt :after #'dev-py--repl-refresh)
  (dev-add-advice 'eglot-handle-notification :around #'dev-py--repl-diagnostics)
  ;; The completion popup in the REPL too.
  (dev-add-hook 'slime-repl-mode-hook #'corfu-mode)
  (dev-add-hook 'slime-repl-mode-hook #'dev-py--repl-display)
  ;; SLIME adds its own signature display to Python buffers when it loads
  ;; into them; put the echo-area order from dev.el back afterwards.
  (dev-add-advice 'slime-autodoc--parse-context :around #'dev-py--repl-autodoc-context)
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
  (dev-add-advice 'slime-hide-inferior-lisp-buffer :override #'ignore))

;;; REPL navigation and evaluation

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
    (when-let* ((editor (window-x-last-editor)))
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
           (dev-diagnostics-errors-p))
      (flymake-show-buffer-diagnostics)
    (call-interactively #'slime-compile-and-load-file)))

;;; Python REPL shortcuts

(defvar slime-repl-shortcut-table)

(defconst dev-py--shortcut-descriptions
  '(("change-package" . "Switch the REPL to another Python module.")
    ("push-package" . "Save the current module and switch to another.")
    ("pop-package" . "Return to the last saved module.")
    ("change-directory" . "Change Python’s working directory.")
    ("load-system" . "Import the packages in an installed distribution.")
    ("browse-system" . "Open a distribution’s metadata directory in Dired.")
    ("resend-form" . "Run the last REPL input again.")
    ("restart-inferior-lisp" . "Restart Python and reconnect the REPL.")
    ("disconnect" . "Disconnect this SLIME session.")
    ("disconnect-all" . "Disconnect all SLIME sessions.")
    ("quit" . "Stop the current Python backend and close its REPL.")
    ("sayoonara" . "Stop the current backend and close all SLIME buffers.")
    ("help" . "List Python REPL commands and aliases.")))

(defun dev-py--shortcuts ()
  "Keep Swanky commands and supported SLIME shortcuts, including aliases."
  (cl-loop for shortcut in slime-repl-shortcut-table
           for name = (car (slime-repl-shortcut.names shortcut))
           for doc = (cdr (assoc name dev-py--shortcut-descriptions))
           when doc collect
           (make-slime-repl-shortcut
            :symbol (slime-repl-shortcut.symbol shortcut)
            :names (slime-repl-shortcut.names shortcut)
            :handler (slime-repl-shortcut.handler shortcut)
            :one-liner doc)
           else when (memq (slime-repl-shortcut.handler shortcut)
                           '(dev-py-repl-time dev-py-repl-profile))
           collect shortcut))

(defun dev-py--shortcut-annotation (name)
  (when-let* ((shortcut (slime-lookup-shortcut name)))
    (concat (make-string (max 2 (- 23 (string-width name))) ?\s)
            (slime-repl-shortcut.one-liner shortcut))))

(defun dev-py--shortcut-menu (original)
  "Limit the comma menu and its help buffer to Python commands."
  (if (or (> (point) slime-repl-input-start-mark)
          (not (equal (slime-lisp-implementation-name) "python")))
      (funcall original)
    (let ((slime-repl-shortcut-table (dev-py--shortcuts)))
      (minibuffer-with-setup-hook
          (lambda ()
            (setq-local completion-extra-properties
                        '(:annotation-function dev-py--shortcut-annotation)))
        (funcall original)))))

;;; One-shot REPL timing and profiling

(defvar-local dev-py--measurement-prompt nil)
(defvar slime-py-profile--next-eval)

(defun dev-py--toggle-measurement (kind)
  "Arm KIND for one submission, or cancel it if already armed."
  (unless (derived-mode-p 'slime-repl-mode)
    (user-error "Use this command in the Python REPL"))
  (let ((previous (and dev-py--measurement-prompt
                       (overlay-get dev-py--measurement-prompt 'measurement))))
    (when previous
      (delete-overlay dev-py--measurement-prompt)
      (setq dev-py--measurement-prompt nil))
    (unless (eq previous kind)
      (setq dev-py--measurement-prompt
            (make-overlay slime-repl-prompt-start-mark slime-repl-input-start-mark))
      (overlay-put dev-py--measurement-prompt 'measurement kind)
      (overlay-put dev-py--measurement-prompt 'before-string
                   (propertize (format "[%s] " kind) 'face 'font-lock-keyword-face)))))

(defun dev-py-repl-time ()
  "Time the next Python command."
  (interactive)
  (dev-py--toggle-measurement 'time))

(defun dev-py-repl-profile ()
  "Profile the next Python command and show its call tree."
  (interactive)
  (dev-py--toggle-measurement 'profile))

(defun dev-py--measurement-event (event)
  "Consume the pending measurement only when SLIME submits REPL input."
  (when dev-py--measurement-prompt
    (pcase event
      (`(:emacs-rex (swank-repl:listener-eval ,input . ,_) ,package ,thread ,continuation)
       (let ((kind (overlay-get dev-py--measurement-prompt 'measurement)))
         (dev-py--toggle-measurement kind)
         (if (eq kind 'profile)
             ;; Reuse Swanky's normal profiling, cleanup and report handling.
             (let ((slime-py-profile--next-eval slime-py-profile-mode))
               (slime-py-profile--wrap-eval event))
           (slime-dispatch-event
            `(:emacs-rex (swank:dev-py-time ,input) ,package ,thread ,continuation)
            slime-dispatching-connection)
           t))))))

(defun dev-py--install-measurements ()
  (defslime-repl-shortcut nil ("time")
    (:handler 'dev-py-repl-time)
    (:one-liner "Time the next Python command."))
  (defslime-repl-shortcut nil ("profile")
    (:handler 'dev-py-repl-profile)
    (:one-liner "Profile the next Python command and show its call tree."))
  (dolist (name '("time" "profile"))
    (let ((shortcut (slime-lookup-shortcut name)))
      (dev-on-disable
       (lambda () (setq slime-repl-shortcut-table
                        (delq shortcut slime-repl-shortcut-table))))))
  (dev-add-hook 'slime-event-hooks #'dev-py--measurement-event))

;;; Profile line costs

(defvar-local dev-py--profile-old-margin nil)
(defvar-local dev-py--profile-old-fringes nil)
(defconst dev-py--profile-bar-width 48
  "Width in text columns for a line accounting for all samples.")

(defface dev-py-profile-self
  '((((class color) (background dark)) :background "#414f72")
    (t :background "#d2dff7"))
  "Self samples in a Python profile bar.")

(defface dev-py-profile-callees
  '((((class color) (background dark)) :background "#39435a")
    (t :background "#e8effb"))
  "Samples attributed to callees in a Python profile bar.")

(defun dev-py--profile-segment (start end face priority)
  "Tint existing characters without changing layout or covering expressions."
  (when (< start end)
    (let ((bar (make-overlay start end)))
      (overlay-put bar 'slime-py-profile t)
      (overlay-put bar 'face face)
      (overlay-put bar 'priority priority)
      (push bar slime-py-profile--overlays))))

(defun dev-py--profile-set-margin (width outside)
  ;; Keep the fringe out of the gap between the arrow and the bar.
  (setq-local fringes-outside-margins outside)
  (setq-local left-margin-width width)
  (dolist (window (get-buffer-window-list nil nil t))
    (pcase-let ((`(,left ,right ,_ ,persistent) (window-fringes window)))
      (set-window-fringes window left right outside persistent))
    (set-window-margins window width (cdr (window-margins window)))))

(defun dev-py--profile-clear-margin ()
  (when dev-py--profile-old-margin
    (dev-py--profile-set-margin dev-py--profile-old-margin dev-py--profile-old-fringes)
    (setq dev-py--profile-old-margin nil)))

(defun dev-py--profile-clear-margins ()
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer (dev-py--profile-clear-margin))))

(defun dev-py--profile-line (original start end face priority self cum samples)
  "Replace Swanky's full-line shading while preserving its expression overlays."
  (if (not (plist-get face :extend))
      (funcall original start end face priority self cum samples)
    (unless dev-py--profile-old-margin
      (setq dev-py--profile-old-margin (or left-margin-width 0))
      (setq dev-py--profile-old-fringes fringes-outside-margins)
      (dev-py--profile-set-margin (+ dev-py--profile-old-margin 7) t))
    ;; Keep Swanky's hover text and overlay cleanup.
    (funcall original start end nil priority self cum samples)
    (let* ((ratio (/ (float cum) samples))
           (label (concat (if (>= ratio 0.9995) "100%" (format "%4.1f%%" (* 100 ratio)))
                          (if (> cum (* 2 self)) " ↳" "  ")))
           (width (max 1 (round (* ratio dev-py--profile-bar-width))))
           ;; Split the rounded width so the segments always sum to the total.
           (self-width (round (* width self) cum)))
      (overlay-put (car slime-py-profile--overlays) 'before-string
                   (propertize " " 'display `((margin left-margin) ,label)))
      (save-excursion
        (goto-char start)
        (move-to-column self-width)
        (let ((split (point)))
          (dev-py--profile-segment start split 'dev-py-profile-self priority)
          (move-to-column width)
          (dev-py--profile-segment split (point) 'dev-py-profile-callees priority))))))

(defun dev-py--profile-owner (start end)
  "Identify the innermost Python scope containing the span START to END."
  (if (derived-mode-p 'python-ts-mode)
      (let ((node (treesit-node-at start 'python)))
        (while (and node
                    (or (< (treesit-node-end node) end)
                        (not (member (treesit-node-type node)
                                     '("function_definition" "lambda" "class_definition")))))
          (setq node (treesit-node-parent node)))
        (when node (treesit-node-start node)))
    (save-excursion
      (goto-char start)
      (python-info-current-defun))))

(defun dev-py--profile-shades ()
  "Six background shades from 25% to 100%, preserving syntax colors."
  (let ((hot (color-name-to-rgb (face-background 'slime-py-profile-hot nil t)))
        (base (color-name-to-rgb (face-background 'default nil t))))
    (cl-loop for level from 0 to 5
             for rgb = (color-blend hot base (+ 0.25 (* 0.15 level)))
             collect (list :background (apply #'color-rgb-to-hex (append rgb '(2)))))))

(defun dev-py--profile-buffer (original file)
  "Keep Swanky's line annotations and scale expression costs per function."
  ;; Render spans separately: Swanky drops calls with no self samples.
  (funcall original (plist-put (copy-sequence file) :spans nil))
  (let ((samples (plist-get slime-py-profile--highlighted :samples))
        (shades (dev-py--profile-shades))
        (peaks (make-hash-table :test #'equal))
        changed spans)
    (save-excursion
      (save-restriction
        (widen)
        (pcase-dolist (`(,line ,_ ,_ ,text) (plist-get file :lines))
          (slime-py--goto-line line)
          (unless (equal text (buffer-substring-no-properties (pos-bol) (pos-eol)))
            (push line changed)))
        (pcase-dolist (`(,line ,col ,last ,last-col ,self ,cum) (plist-get file :spans))
          (when (and (> cum 0) (not (memq line changed)) (not (memq last changed)))
            (let ((start (slime-py-profile--position line col))
                  (end (slime-py-profile--position last last-col)))
              (when (< start end)
                (let ((owner (dev-py--profile-owner start end)))
                  (puthash owner (max cum (gethash owner peaks 0)) peaks)
                  (push (list start end self cum owner) spans))))))
        (pcase-dolist (`(,start ,end ,self ,cum ,owner) spans)
          (let ((level (round (* 5.0 (/ (float cum) (gethash owner peaks))))))
            ;; Swanky gives shorter, nested expressions higher priority.
            (slime-py-profile--overlay
             start end (nth level shades) (+ 20 (- 1000 (min 999 (- end start))))
             self cum samples)))))))

(defun dev-py--clear-profile-on-quit ()
  "Clear source annotations when quitting a Swanky profiler report."
  (when (bound-and-true-p slime-py-profile-report-minor-mode)
    (slime-py-profile-clear-highlights)))

(defun dev-py--install-profile-bars ()
  (let ((previous (face-background 'slime-py-profile-hot)))
    (set-face-background 'slime-py-profile-hot
                         (if (eq (frame-parameter nil 'background-mode) 'dark)
                             "#914359" "#f6cdd8"))
    (dev-on-disable (lambda () (set-face-background 'slime-py-profile-hot previous))))
  (dev-add-hook 'quit-window-hook #'dev-py--clear-profile-on-quit)
  (dev-add-advice 'slime-py-profile--highlight-buffer :around #'dev-py--profile-buffer)
  (dev-add-advice 'slime-py-profile--overlay :around #'dev-py--profile-line)
  (dev-add-advice 'slime-py-profile--remove-overlays :before #'dev-py--profile-clear-margin)
  (dev-add-advice 'slime-py-profile-clear-highlights :before #'dev-py--profile-clear-margins)
  (dev-on-disable #'slime-py-profile-clear-highlights))

;;; REPL call diagnostics

;; Give Basedpyright a virtual sibling of the module so relative imports
;; work.  Only the current prompt follows the source, never earlier inputs.
(defvar dev-py--repl-documents (make-hash-table :test #'equal))
(defvar-local dev-py--repl-uri nil)
(defvar-local dev-py--repl-server nil)
(defvar-local dev-py--repl-version 0)
(defvar-local dev-py--repl-checked-version nil)
(defvar-local dev-py--repl-confirmed-version nil)
(defvar-local dev-py--repl-first-line nil)
(defvar-local dev-py--repl-timer nil)
(defvar-local dev-py--repl-errors nil)

(defconst dev-py--repl-helper
  (expand-file-name "dev-py-repl.py" (file-name-directory (or load-file-name buffer-file-name))))
(defvar-local dev-py--repl-preamble nil)
(defvar-local dev-py--repl-generation 0)

(defun dev-py--repl-refresh ()
  "Snapshot the live namespace once per prompt, independently of typing."
  (when (and (derived-mode-p 'slime-repl-mode) (slime-connected-p)
             (equal (slime-lisp-implementation-name) "python")
             (stringp slime-buffer-package))
    (let* ((connection (slime-connection))
           (generation (cl-incf dev-py--repl-generation))
           (query '(swank:dev-py-preamble)))
      (setq dev-py--repl-preamble nil)
      ;; Register the RPC in an isolated dictionary, leaving user bindings alone.
      (unless (process-get connection 'dev-py-preamble)
        (let ((code (with-temp-buffer
                      (insert-file-contents dev-py--repl-helper)
                      ;; SLIME encodes the request as UTF-8, so pass text, not JSON bytes.
                      (decode-coding-string (json-serialize (buffer-string)) 'utf-8-unix))))
          (setq query `(cl:progn
                        (swank:eval-and-grab-output ,(concat "exec(" code ", {})"))
                        ,query))))
      (slime-eval-async query
        (lambda (preamble)
          (process-put connection 'dev-py-preamble t)
          (when (= generation dev-py--repl-generation)
            (setq dev-py--repl-preamble preamble)
            (dev-py--repl-edited)))
        slime-buffer-package))))

(defun dev-py--repl-project-buffer ()
  "Find a Python buffer providing the project's server even in __main__."
  (when (bound-and-true-p project-x-current)
    (let ((root (project-root project-x-current)))
      (seq-find (lambda (buffer)
                  (with-current-buffer buffer
                    (and buffer-file-name (derived-mode-p 'python-mode 'python-ts-mode)
                         (eglot-managed-p) (file-in-directory-p buffer-file-name root))))
                (buffer-list)))))

(defun dev-py--repl-source ()
  (when (and (stringp slime-buffer-package) (not (equal slime-buffer-package "__main__"))
             (bound-and-true-p project-x-current))
    (let* ((root (project-root project-x-current))
           (src (expand-file-name "src" root))
           (path (replace-regexp-in-string "\\." "/" slime-buffer-package))
           (names (list (concat path ".py") (concat path "/__init__.py"))))
      (cl-loop for name in names
               thereis (or (get-file-buffer (expand-file-name name root))
                           (get-file-buffer (expand-file-name name src)))))))

(defun dev-py--repl-close-document ()
  (when dev-py--repl-uri
    (remhash dev-py--repl-uri dev-py--repl-documents)
    (when (jsonrpc-running-p dev-py--repl-server)
      (jsonrpc-notify dev-py--repl-server :textDocument/didClose
                      `(:textDocument (:uri ,dev-py--repl-uri))))
    (setq dev-py--repl-uri nil dev-py--repl-server nil)))

(defun dev-py--repl-check (buffer)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq dev-py--repl-timer nil)
      (let ((source (dev-py--repl-source)))
        (if-let* ((start (marker-position slime-repl-input-start-mark))
                  (input (buffer-substring-no-properties start (point-max)))
                  ((not (string-blank-p input)))
                  (context (or source (and dev-py--repl-preamble
                                           (dev-py--repl-project-buffer))))
                  (server (with-current-buffer context
                            (and (eglot-managed-p) (eglot-current-server))))
                  ((jsonrpc-running-p server)))
            (let* ((file (if source (buffer-file-name source)
                           (expand-file-name "main.py" (project-root project-x-current))))
                   (uri (eglot-path-to-uri
                         (format "%s_repl_%x.py" (file-name-sans-extension file)
                                 (sxhash-eq buffer))))
                   (prefix (concat
                            (when source
                              (with-current-buffer source
                                (save-restriction
                                  (widen)
                                  (concat (buffer-substring-no-properties (point-min) (point-max))
                                          "\n\n"))))
                            dev-py--repl-preamble))
                   (text (concat prefix input)))
              (unless (and (eq server dev-py--repl-server) (equal uri dev-py--repl-uri))
                (dev-py--repl-close-document))
              (setq dev-py--repl-first-line (cl-count ?\n prefix))
              (setq-local eglot-move-to-linepos-function
                          (buffer-local-value 'eglot-move-to-linepos-function context))
              (cl-incf dev-py--repl-version)
              (if dev-py--repl-uri
                  (jsonrpc-notify server :textDocument/didChange
                                  `(:textDocument (:uri ,uri :version ,dev-py--repl-version)
                                    :contentChanges [(:text ,text)]))
                (setq dev-py--repl-uri uri dev-py--repl-server server)
                (puthash uri buffer dev-py--repl-documents)
                (jsonrpc-notify server :textDocument/didOpen
                                `(:textDocument (:uri ,uri :languageId "python"
                                                :version ,dev-py--repl-version :text ,text)))))
          (dev-py--repl-close-document))))))

(defun dev-py--repl-position (position)
  (goto-char slime-repl-input-start-mark)
  (let ((lines (- (plist-get position :line) dev-py--repl-first-line)))
    (when (> lines 0) (forward-line lines))
    (save-restriction
      (narrow-to-region (point) (point-max))
      (funcall eglot-move-to-linepos-function (plist-get position :character))
      (point))))

(defun dev-py--repl-diagnostics (original server method &rest params)
  "Keep virtual document diagnostics out of the project's Flymake list."
  (if-let* (((eq method 'textDocument/publishDiagnostics))
            (buffer (gethash (plist-get params :uri) dev-py--repl-documents)))
      (with-current-buffer buffer
        (when (and dev-py--repl-first-line (eq server dev-py--repl-server)
                   (equal dev-py--repl-version (plist-get params :version)))
          (mapc #'delete-overlay dev-py--repl-errors)
          (setq dev-py--repl-errors nil dev-py--repl-checked-version dev-py--repl-version)
          (save-excursion
            (seq-doseq (diag (plist-get params :diagnostics))
              (let* ((range (plist-get diag :range))
                     (start (plist-get range :start)))
                (when (and (>= (plist-get start :line) dev-py--repl-first-line)
                           (or (member (plist-get diag :code)
                                       '("reportArgumentType" "reportCallIssue"
                                         "reportOptionalCall" "reportAttributeAccessIssue"))
                               (and dev-py--repl-preamble
                                    (equal (plist-get diag :code) "reportUndefinedVariable"))))
                  (let* ((type (pcase (plist-get diag :severity)
                                 (1 :error) (2 :warning) (_ :note)))
                         (overlay (make-overlay (dev-py--repl-position start)
                                                (dev-py--repl-position (plist-get range :end)))))
                    (overlay-put overlay 'dev-py-severity type)
                    (overlay-put overlay 'face
                                 (pcase type (:error 'flymake-error)
                                        (:warning 'flymake-warning) (_ 'flymake-note)))
                    (overlay-put overlay 'help-echo (plist-get diag :message))
                    (overlay-put overlay 'dev-diagnostic
                                 (flymake-make-diagnostic
                                  (current-buffer) (overlay-start overlay) (overlay-end overlay)
                                  type (plist-get diag :message)))
                    (push overlay dev-py--repl-errors))))))))
    (apply original server method params)))

(defun dev-py--repl-edited (&rest _)
  (when dev-py--repl-timer (cancel-timer dev-py--repl-timer))
  (mapc #'delete-overlay dev-py--repl-errors)
  (setq dev-py--repl-errors nil dev-py--repl-first-line nil
        dev-py--repl-timer (run-with-idle-timer 0.2 nil #'dev-py--repl-check
                                                (current-buffer))))

(defun dev-py--repl-confirm-error (_end-of-input)
  "Consume the first RET on a type error, leaving SLIME to handle the next."
  (when (and (eq this-command 'slime-repl-return)
             (slime-input-complete-p slime-repl-input-start-mark (point-max)))
    ;; RET can beat the idle timer. Give the server a bounded chance to reply.
    (when dev-py--repl-timer
      (cancel-timer dev-py--repl-timer)
      (dev-py--repl-check (current-buffer)))
    (let ((deadline (+ (float-time) 0.4)))
      (while (and dev-py--repl-first-line
                  (not (equal dev-py--repl-checked-version dev-py--repl-version))
                  (< (float-time) deadline))
        (accept-process-output nil 0.02)))
    (unless (and (eq last-command 'dev-py--repl-confirm-error)
                 (equal dev-py--repl-confirmed-version dev-py--repl-version))
      (when-let* ((error-overlay
                   (seq-find (lambda (o) (eq (overlay-get o 'dev-py-severity) :error))
                             dev-py--repl-errors)))
        (setq this-command 'dev-py--repl-confirm-error
              dev-py--repl-confirmed-version dev-py--repl-version)
        (message "Type error — press RET again to evaluate anyway. %s"
                 (car (split-string (overlay-get error-overlay 'help-echo) "\n")))
        t))))

(defun dev-py--repl-enable-checks ()
  (add-hook 'slime-repl-return-hooks #'dev-py--repl-confirm-error 90 t)
  (add-hook 'after-change-functions #'dev-py--repl-edited nil t)
  (add-hook 'kill-buffer-hook #'dev-py--repl-close-document nil t))

;;; REPL display

;; `pixel-scroll-precision-mode' (on in the init file) lets the line the
;; cursor is on stay cut off at the bottom of a window. In the REPL that is
;; the line being typed, whenever the window is not a whole number of lines
;; tall. Ask for the whole line there.
(defun dev-py--repl-display ()
  (setq-local make-cursor-line-fully-visible t))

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

;;; Module selection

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

;;; Completion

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

;;; SLIME lifecycle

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

(provide 'dev-py-slime)
;;; dev-py-slime.el ends here

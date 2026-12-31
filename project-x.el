;;; project-x.el --- One open project at a time, on top of project.el  -*- lexical-binding: t; -*-

;; Emacs has one project open at a time, or none.
;;
;;   C-x p p   `project-x-open'   pick a recent project or any directory
;;   C-x p k   `project-x-close'  go back to an empty Emacs
;;
;; Opening a project:
;; - closes whatever was open first (see below);
;; - pins it: project.el reports it as the current project in every buffer,
;;   including files opened from somewhere else, so C-x p f, C-x p g and
;;   friends always act on the open project;
;; - switches on the development setup for each kind of project it is (see
;;   `project-x-types'): a Python project gets dev-py.el;
;; - shows the project's files in a side panel (treemacs).
;;
;; Closing a project asks about unsaved files, switches the development
;; setups off again (`dev-disable' in dev.el), kills every buffer except
;; *scratch* and *Messages*, and removes the pin. The libraries that were
;; loaded stay in memory, doing nothing; short of that it is Emacs as it
;; started.
;;
;; Eglot is the exception to the pin: when it looks up the project of a file,
;; to decide which language server the file belongs to, it gets the answer
;; project.el would normally give.

(require 'project)
(require 'seq)

(defconst project-x--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Where this file lives; the dev-*.el files are next to it.")

(defvar project-x-types
  '((python :markers ("pyproject.toml" "uv.lock" "setup.py" "requirements.txt"
                      ".python-version")
            :file "dev-py.el"
            :feature dev-py
            :enable dev-py-enable))
  "Kinds of project and the development setup each one gets.
Each element is (NAME . PLIST). A project is of kind NAME when one of the
files in :markers exists in its root directory; a project can be of several
kinds. For each, :file (next to this file) is loaded if :feature is not
there yet, then the function :enable is called. What it switches on must be
undone by `dev-disable'; see dev.el.")

(defvar project-x-keep-buffers '("*scratch*" "*Messages*")
  "Buffers that survive closing a project.")

(defvar project-x-current nil
  "The open project, as a project.el project, or nil.")

;;; The pin

(defun project-x--pinned (_directory)
  "The open project, whatever the directory, unless Eglot is asking."
  (and (not (bound-and-true-p eglot-lsp-context))
       project-x-current))

(defun project-x--pinned-for-eglot (directory)
  "The open project, when Eglot asks about a file inside it.
Only reached when project.el itself found no project there, which is the
case for a directory that is not under version control."
  (and (bound-and-true-p eglot-lsp-context)
       project-x-current
       (file-in-directory-p directory (project-root project-x-current))
       project-x-current))

;; First and last of the ways project.el knows to find a project.
(add-hook 'project-find-functions #'project-x--pinned -90)
(add-hook 'project-find-functions #'project-x--pinned-for-eglot 90)

(defun project-x--project-at (root)
  "The project.el project for the directory ROOT.
The project is exactly ROOT: when project.el would put ROOT inside a larger
project, or knows no project there, ROOT becomes a plain-directory project."
  (let* ((project-x-current nil)
         (found (project-current nil root)))
    (if (and found (file-equal-p (project-root found) root))
        found
      (cons 'transient root))))

;;; Opening and closing

(defun project-x-open (directory)
  "Open the project in DIRECTORY, closing the one that is open.
Interactively, pick one of the projects opened before, most recent first,
or choose any directory."
  (interactive (list (project-prompt-project-dir)))
  (let ((root (file-name-as-directory (expand-file-name directory))))
    (cond
     ((not (file-directory-p root))
      (user-error "No such directory: %s" root))
     ((and project-x-current
           (file-equal-p root (project-root project-x-current)))
      (project-x--show-tree)
      (message "%s is already open" (abbreviate-file-name root)))
     (t
      (project-x--reset)
      (let ((project (project-x--project-at root)))
        (setq project-x-current project)
        (project-remember-project project))
      (project-x--enable-types root)
      (project-x--show-tree)
      (force-mode-line-update t)
      (message "Opened %s" (abbreviate-file-name root))))))

(defun project-x-close ()
  "Close the open project and go back to an empty Emacs."
  (interactive)
  (unless project-x-current
    (user-error "No project is open"))
  (let ((root (project-root project-x-current)))
    (project-x--reset)
    (message "Closed %s" (abbreviate-file-name root))))

(defun project-x--enable-types (root)
  "Switch on the development setup for each kind of project ROOT is."
  (pcase-dolist (`(,name . ,plist) project-x-types)
    (when (seq-some (lambda (marker)
                      (file-exists-p (expand-file-name marker root)))
                    (plist-get plist :markers))
      (condition-case err
          (progn
            (require (plist-get plist :feature)
                     (expand-file-name (plist-get plist :file)
                                       project-x--directory))
            (funcall (plist-get plist :enable)))
        (error (message "project-x: the %s setup failed: %s"
                        name (error-message-string err)))))))

(defun project-x-find-file ()
  "Start Ido at the open project root in persistent buffers and SLIME REPLs."
  (interactive)
  (if (and project-x-current
           (or (member (buffer-name) project-x-keep-buffers)
               (derived-mode-p 'slime-repl-mode)))
      (ido-find-file-in-dir (project-root project-x-current))
    (ido-find-file)))

(defun project-x--reset ()
  "Bring Emacs back to how it started: nothing open, no development setup.
Asks about unsaved files first; quitting there leaves everything as it was."
  (save-some-buffers)
  (when (and (seq-some (lambda (buffer)
                         (and (buffer-file-name buffer) (buffer-modified-p buffer)))
                       (buffer-list))
             (not (yes-or-no-p "Unsaved changes will be lost; close anyway? ")))
    (user-error "Cancelled"))
  ;; Language servers, REPLs, hooks, advice.
  (when (fboundp 'dev-disable)
    (dev-disable))
  (setq project-x-current nil)
  ;; One window per frame, showing *scratch*.
  (project-x--hide-tree)
  (let ((scratch (get-scratch-buffer-create)))
    (dolist (frame (frame-list))
      (with-selected-frame frame
        (let ((window (or (seq-find (lambda (window)
                                      (not (window-parameter window 'window-side)))
                                    (window-list frame 'no-minibuffer))
                          (frame-selected-window frame)))
              (ignore-window-parameters t))
          (ignore-errors (delete-other-windows window))
          (set-window-dedicated-p window nil)
          (set-window-buffer window scratch)))))
  ;; Every buffer but the kept ones and Emacs's own hidden ones.
  (let ((kill-buffer-query-functions nil))
    (dolist (buffer (buffer-list))
      (when (and (buffer-live-p buffer)
                 (not (member (buffer-name buffer) project-x-keep-buffers))
                 (not (string-prefix-p " " (buffer-name buffer))))
        (with-current-buffer buffer
          (set-buffer-modified-p nil))
        (ignore-errors (kill-buffer buffer)))))
  (force-mode-line-update t))

;;; The file panel

(defun project-x--tree-press (event)
  "Focus the tree without moving point."
  (interactive "e")
  (select-window (posn-window (event-start event))))

(defun project-x--tree-click (event)
  "Keep point in place unless the click opens a file in another window."
  (interactive "e")
  (let* ((pos (event-start event))
         (window (posn-window pos))
         (target (posn-point pos)))
    (select-window window)
    (when (and (integerp target) (< target (point-max)))
      (project-x--hover-clear)
      ;; A marker follows the original row as children are inserted above it.
      (let* ((cursor (point-marker))
             (node (save-excursion
                     (goto-char target)
                     (text-property-not-all (line-beginning-position)
                                            (line-end-position) :path nil)))
             (path (and node (get-text-property node :path))))
        (unwind-protect
            (progn
              (goto-char target)
              (if (eq (car event) 'double-mouse-1)
                  (treemacs-doubleclick-action event)
                (treemacs-single-click-expand-action event))
              (when (and (not (eq window (selected-window)))
                         (stringp path)
                         (equal path (buffer-file-name (window-buffer (selected-window)))))
                (set-marker cursor target (window-buffer window))))
          (when (and (window-live-p window)
                     (eq (marker-buffer cursor) (window-buffer window)))
            (with-selected-window window
              (goto-char cursor)
              (hl-line-highlight)))
          (set-marker cursor nil))))))

(defun project-x--tree-resize (event)
  "Drag the tree's right edge in pixels, keeping the original grab offset."
  (interactive "e")
  (let* ((start (event-start event))
         (window (posn-window start))
         (frame (window-frame window))
         ;; The pointer may already have moved when Emacs reads the press.
         (origin (+ (car (window-pixel-edges window)) (car (posn-x-y start))))
         (width (window-pixel-width window))
         (window-resize-pixelwise t)
         next)
    (if (not (display-graphic-p frame))
        (mouse-drag-vertical-line event)
      (let ((track-mouse 'dragging)
            (moving t))
        (project-x--hover-clear)
        (while moving
          (setq next (read-event)
                moving (mouse-movement-p next))
          ;; Sample the latest position instead of replaying stale
          ;; motion events. Include the button release for short drags.
          (when (and (window-live-p window)
                     (or moving (mouse-event-p next)))
            (let* ((mouse (mouse-pixel-position))
                   (x (and (eq frame (car mouse)) (cadr mouse)))
                   (delta (and x (- (+ width (- x origin))
                                    (window-pixel-width window)))))
              (when (and delta (/= delta 0))
                (adjust-window-trailing-edge window delta t t))))))
      (unless (mouse-event-p next)
        (push next unread-command-events)))))

(defun project-x-toggle-tree ()
  "Toggle Treemacs for the open project."
  (interactive)
  (if project-x-current
      (call-interactively #'treemacs)
    (message "Treemacs: no active project")))

(use-package treemacs
  :commands treemacs
  :custom
  (treemacs-is-never-other-window t)
  (treemacs-persist-file nil)  ; project-x supplies the active project
  :defer t
  :init
  ;; The project's name on the top line: treemacs and the colour themes make
  ;; it 1.2 times the normal size. Same size as the rest; the theme's colour
  ;; and weight are kept. (Set this way, it holds across theme changes.)
  (custom-set-faces '(treemacs-root-face ((t (:height 1.0 :underline nil)))))
  :config
  ;; Ignore new cache directories before Treemacs can fold them into a parent.
  (add-to-list 'treemacs-ignored-file-predicates
               (lambda (filename _path) (string= filename "__pycache__")))
  ;; Follow the active file and expand its parent directories.
  (treemacs-follow-mode 1)
  ;; No built-in mouse highlight on names; see the hover highlight below.
  (put 'treemacs-button 'mouse-face nil)
  ;; Tint files by git status and leave out the ones git ignores. Both need
  ;; python3; without it the tree simply shows everything, untinted.
  (when (and (executable-find "git") (executable-find "python3"))
    (treemacs-git-mode 'deferred)
    (treemacs-hide-gitignored-files-mode 1))
  ;; Files open in the window chosen below, by mouse and by RET alike.
  (setq treemacs-default-visit-action #'project-x-tree-visit)
  (treemacs-define-doubleclick-action 'file-node-open #'project-x-tree-visit)
  (treemacs-define-doubleclick-action 'file-node-closed #'project-x-tree-visit)
  :hook (treemacs-mode . project-x--tree-setup)
  :bind (("C-\\" . project-x-toggle-tree)
         :map treemacs-mode-map
         ("C-o" . other-window)
         ;; One click opens a file or expands a directory; treemacs's
         ;; default needs a double click.
         ([vertical-line down-mouse-1] . project-x--tree-resize)
         ([right-divider down-mouse-1] . project-x--tree-resize)
         ([down-mouse-1] . project-x--tree-press)
         ([mouse-1] . project-x--tree-click)
         ([double-mouse-1] . project-x--tree-click)))

(use-package treemacs-nerd-icons
  :after treemacs
  :config
  (treemacs-load-theme "nerd-icons")
  ;; The theme draws the top line as an oversized icon at the left edge,
  ;; which lines up with nothing below it. Draw it the way directories are
  ;; drawn instead: arrow, icon, name, all at normal size, so the project's
  ;; contents sit under it like any directory's.
  (let* ((size treemacs-nerd-icons-icon-size)
         (sep treemacs-nerd-icons-tab)
         (arrow-face 'treemacs-nerd-icons-file-face)
         (repo (nerd-icons-octicon "nf-oct-repo" :height size
                                   :face 'treemacs-nerd-icons-root-face))
         (open (nerd-icons-octicon "nf-oct-chevron_down" :face arrow-face
                                   :height (* 0.75 size) :v-adjust 0.1))
         (closed (nerd-icons-octicon "nf-oct-chevron_right" :face arrow-face
                                     :height (* 0.75 size) :v-adjust 0.1)))
    (treemacs-modify-theme "nerd-icons"
      :config
      (progn
        (treemacs-create-icon :icon (format "%s%s%s%s" open sep repo sep)
                              :extensions (root-open)
                              :fallback 'same-as-icon)
        (treemacs-create-icon :icon (format "%s%s%s%s" closed sep repo sep)
                              :extensions (root-closed)
                              :fallback 'same-as-icon)))))

(defun project-x--show-tree ()
  "Show the open project's files in a side panel of the selected frame."
  (when project-x-current
    (require 'treemacs)
    (let ((root (project-root project-x-current)))
      (save-selected-window
        (let ((default-directory root))
          (treemacs-add-and-display-current-project-exclusively)))
      ;; Treemacs learns which files git ignores in the background, and
      ;; a tree drawn before that shows them. Ask now; they are taken out
      ;; of the tree when the answer arrives.
      (when (bound-and-true-p treemacs-hide-gitignored-files-mode)
        (ignore-errors
          (treemacs--prefetch-gitignore-cache (treemacs-canonical-path root))))
      (project-x--tree-sync)
      (project-x--hover-start))))

;;;; Which window a file from the tree opens in
;;
;; Treemacs opens a file in the most recently used window, whatever it
;; shows, so a click made on the way back from the REPL replaces the REPL.
;; Instead, in this order:
;; 1. the window already showing the file;
;; 2. the most recently used editor window: one showing a file, or a buffer
;;    that is not a tool's (REPL, debugger, help, ...). Tools' buffers are
;;    told by their names, *like this*; *scratch* counts as an editor;
;; 3. with tools in every window, the least recently used of them.

(defun project-x--tree-window-p (window)
  (eq (buffer-local-value 'major-mode (window-buffer window)) 'treemacs-mode))

(defun project-x--editor-window-p (window)
  "Non-nil when WINDOW shows something a file may take the place of."
  (let ((buffer (window-buffer window)))
    (and (not (window-dedicated-p window))
         (not (project-x--tree-window-p window))
         (or (buffer-file-name buffer)
             (equal (buffer-name buffer) "*scratch*")
             (not (string-match-p "\\`[ *]" (buffer-name buffer)))))))

(defun project-x--editor-window (&optional frame)
  "Return the most recently used editor window of FRAME, or nil."
  (car (sort (seq-filter #'project-x--editor-window-p
                         (window-list frame 'no-minibuffer))
             (lambda (a b) (> (window-use-time a) (window-use-time b))))))

(defun project-x--file-window (file)
  "Return the window of the selected frame to open FILE in; see above.
Nil when the frame has no window to use."
  (or (when-let* ((buffer (get-file-buffer file)))
        (get-buffer-window buffer))
      (project-x--editor-window)
      (car (sort (seq-remove (lambda (window)
                               (or (window-dedicated-p window)
                                   (project-x--tree-window-p window)))
                             (window-list nil 'no-minibuffer))
                 (lambda (a b) (< (window-use-time a) (window-use-time b)))))))

(defun project-x-tree-visit (&optional arg)
  "Open the file on the tree's current line in the window chosen above.
Anything else on the line, and a tree with no other window beside it, is
left to treemacs; ARG is passed on to it."
  (interactive "P")
  (let* ((button (treemacs-current-button))
         (path (and button (treemacs-button-get button :path)))
         (window (and (stringp path) (file-regular-p path)
                      (project-x--file-window path))))
    (if (not window)
        (treemacs-visit-node-no-split arg)
      (select-window window)
      (find-file path))))

;;;; Which line of the tree is highlighted
;;
;; Keep the last editor's file highlighted while navigating the tree.
;; Selection takes precedence over the quieter mouse highlight.
;;
;; Emacs reports mouse movement to Lisp only with `track-mouse' switched on
;; everywhere, and then moving the mouse in the middle of a key sequence
;; (C-x ...) breaks the sequence. So the hover asks where the mouse is,
;; twenty times a second while a tree is visible. (A `help-echo' function
;; would be told about movement too, but under pgtk it is also told,
;; wrongly and often, that the mouse has left.)

(require 'text-property-search)

(defvar-local project-x--tree-file nil
  "File displayed in the most recently used editor window.")

(defun project-x--tree-face (frame amount &optional accent)
  "Blend AMOUNT of ACCENT's foreground into FRAME's background."
  (let ((bg (color-values (face-background 'default frame) frame))
        (fg (color-values (face-foreground (or accent 'default) frame t) frame)))
    (when (and bg fg)
      (list :background
            (apply #'format "#%02x%02x%02x"
                   (cl-mapcar (lambda (b f)
                                (round (/ (+ b (* amount (- f b))) 257.0)))
                              bg fg))
            :extend t))))

(defvar-local project-x--pointer-overlay nil
  "Keep the hand pointer over the entire tree, including new entries.")

(defun project-x--tree-setup ()
  "Set up a new tree buffer; on `treemacs-mode-hook'."
  (setq-local void-text-area-pointer 'hand)
  (unless project-x--pointer-overlay
    (setq project-x--pointer-overlay
          (make-overlay (point-min) (point-max) nil nil t)))
  (overlay-put project-x--pointer-overlay 'pointer 'hand)
  (setq-local hl-line-range-function #'project-x--tree-line-range)
  (setq-local hl-line-overlay-priority 1))

(defun project-x--tree-line-range ()
  "Return the visible row for the last editor's file without moving point."
  (when project-x--tree-file
    (save-excursion
      (goto-char (point-min))
      (when-let* ((match (text-property-search-forward
                          :path project-x--tree-file #'equal)))
        (goto-char (prop-match-beginning match))
        (cons (line-beginning-position) (line-beginning-position 2))))))

(defun project-x--in-project-p (buffer)
  "Non-nil when BUFFER is visiting a file of the open project."
  (when-let* ((project-x-current)
              (file (buffer-file-name buffer)))
    (string-prefix-p (expand-file-name (project-root project-x-current))
                     (expand-file-name file))))

(defun project-x--tree-sync (&optional frame)
  "Update the selected file and its brightness in FRAME's tree."
  (let* ((frame (cond ((windowp frame) (window-frame frame))
                      ((frame-live-p frame) frame)
                      (t (selected-frame))))
         (selected (frame-selected-window frame))
         (selected (or (and (window-minibuffer-p selected)
                            (minibuffer-selected-window))
                       selected)))
    (dolist (window (window-list frame 'no-minibuffer))
      (with-current-buffer (window-buffer window)
        (when (derived-mode-p 'treemacs-mode)
          (let* ((focused (eq window selected))
                 ;; The window a click would open a file in, tools aside.
                 (editor (if (and (not focused)
                                  (project-x--editor-window-p selected))
                             selected
                           (project-x--editor-window frame)))
                 (buffer (and editor (window-buffer editor))))
            (setq project-x--tree-file
                  (and buffer (or (null project-x-current)
                                  (project-x--in-project-p buffer))
                       (buffer-file-name buffer)))
            (setq-local hl-line-face
                        (or (if focused
                                (project-x--tree-face frame 0.28 'font-lock-function-name-face)
                              (project-x--tree-face frame 0.14))
                            'highlight))
            (when (overlayp hl-line-overlay)
              (overlay-put hl-line-overlay 'face hl-line-face)
              (overlay-put hl-line-overlay 'priority 1)
              (hl-line-move hl-line-overlay))
            (when (overlayp (bound-and-true-p treemacs--fringe-indicator-overlay))
              (overlay-put treemacs--fringe-indicator-overlay 'window
                           (unless (or focused project-x--tree-file)
                             (minibuffer-window frame))))))))))

(add-hook 'window-selection-change-functions #'project-x--tree-sync)
(add-hook 'window-buffer-change-functions #'project-x--tree-sync)

(defvar project-x--hover-overlay nil
  "The overlay highlighting the tree line under the mouse.")

(defvar project-x--hover-timer nil
  "The timer that keeps the hover highlight under the mouse.")

(defvar project-x--hover-mouse nil
  "Where the mouse was when the hover highlight was last worked out.")

(defun project-x--hover-start ()
  (unless project-x--hover-timer
    (setq project-x--hover-timer
          (run-with-timer 0.05 0.05 #'project-x--hover-update))))

(defun project-x--hover-stop ()
  (when project-x--hover-timer
    (cancel-timer project-x--hover-timer)
    (setq project-x--hover-timer nil))
  (project-x--hover-clear))

(defun project-x--hover-sync ()
  "Track the mouse whenever a tree is visible, including standalone trees."
  (setq project-x--hover-mouse nil)
  (if (get-window-with-predicate
       (lambda (window)
         (eq (buffer-local-value 'major-mode (window-buffer window))
             'treemacs-mode))
       'no-minibuffer 'visible)
      (project-x--hover-start)
    (project-x--hover-stop)))

(add-hook 'window-state-change-hook #'project-x--hover-sync)

(defun project-x--hover-update ()
  "Put the hover highlight on the tree line under the mouse, if there is one."
  (let ((mouse (mouse-pixel-position)))
    ;; Timers still run while the divider drag waits for mouse events.
    (unless (or (eq track-mouse 'dragging)
                (equal mouse project-x--hover-mouse))
      (setq project-x--hover-mouse mouse)
      (let* ((frame (car mouse))
             (x (cadr mouse))
             (y (cddr mouse))
             (posn (and x y (frame-live-p frame)
                        (ignore-errors (posn-at-x-y x y frame))))
             (window (and posn (posn-window posn)))
             (position (and posn (null (posn-area posn)) (posn-point posn))))
        (if (and position
                 (window-live-p window)
                 (eq (buffer-local-value 'major-mode (window-buffer window))
                     'treemacs-mode))
            (project-x--hover-show window position)
          (project-x--hover-clear))))))

(defun project-x--hover-show (window position)
  "Highlight the line at POSITION of the tree in WINDOW."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (goto-char position)
      (let ((start (line-beginning-position))
            (end (line-beginning-position 2)))
        (unless project-x--hover-overlay
          (setq project-x--hover-overlay (make-overlay start end)))
        (overlay-put project-x--hover-overlay 'face
                     (or (project-x--tree-face (window-frame window) 0.08)
                         'highlight))
        (unless (and (eq (overlay-buffer project-x--hover-overlay) (current-buffer))
                     (= (overlay-start project-x--hover-overlay) start)
                     (= (overlay-end project-x--hover-overlay) end))
          (move-overlay project-x--hover-overlay start end (current-buffer)))))))

(defun project-x--hover-clear ()
  ;; Recheck the row even if the pointer stays still.
  (when (and project-x--hover-overlay (overlay-buffer project-x--hover-overlay))
    (setq project-x--hover-mouse nil))
  (when project-x--hover-overlay
    (delete-overlay project-x--hover-overlay)))

(defun project-x--hide-tree ()
  "Close the side panel in every frame."
  (project-x--hover-stop)
  (dolist (buffer (buffer-list))
    (when (and (buffer-live-p buffer)
               (eq (buffer-local-value 'major-mode buffer) 'treemacs-mode))
      (ignore-errors (kill-buffer buffer)))))

;; A frame opened later (emacsclient) gets the panel too.
(add-hook 'server-after-make-frame-hook #'project-x--show-tree)

;;; Keys

(keymap-global-set "C-x C-f" #'project-x-find-file)
(keymap-set project-prefix-map "p" #'project-x-open)
(keymap-set project-prefix-map "k" #'project-x-close)

(provide 'project-x)
;;; project-x.el ends here

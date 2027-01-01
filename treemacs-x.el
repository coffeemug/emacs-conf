;;; treemacs-x.el --- Single-root Treemacs file panel  -*- lexical-binding: t; -*-

;;; Commentary:
;; Use `treemacs-x-show' to open a directory, `treemacs-x-toggle' to toggle
;; the panel in the selected frame, and `treemacs-x-hide' to close it everywhere.

;;; Code:

(require 'cl-lib)
(require 'hl-line)
(require 'seq)
(require 'text-property-search)
(require 'use-package)
(require 'window-x (expand-file-name "window-x.el"
                                     (file-name-directory (or load-file-name buffer-file-name))))

(defvar treemacs-x--root nil
  "Directory passed to `treemacs-x-show', shared by all frames.")

(autoload 'pretty-menu-show
  (expand-file-name "pretty-menu" (file-name-directory (or load-file-name buffer-file-name))))

;;; Mouse controls

(defun treemacs-x--press (event)
  "Focus the tree without moving point."
  (interactive "e")
  (select-window (posn-window (event-start event))))

(defun treemacs-x--click (event)
  "Run the click action and keep keyboard focus on the clicked tree node."
  (interactive "e")
  (let* ((pos (event-start event))
         (target (posn-point pos)))
    (select-window (posn-window pos))
    (when (and (integerp target) (< target (point-max)))
      (treemacs-x--hover-clear)
      (save-selected-window
        (if (eq (car event) 'double-mouse-1)
            (treemacs-doubleclick-action event)
          (treemacs-single-click-expand-action event)))
      (treemacs-x--sync))))

(defconst treemacs-x--file-actions
  '(("Rename" treemacs-rename-file "pencil" ?r)
    ("Delete" treemacs-delete-file "trash" ?d)
    ("Copy path (absolute)" treemacs-copy-absolute-path-at-point "copy" ?a)
    ("Copy path (relative)" treemacs-copy-relative-path-at-point "link" ?p)
    ("Copy filename" treemacs-copy-filename-at-point "file" ?y)))

(defconst treemacs-x--folder-actions
  '(("New file" treemacs-create-file "file_added" ?f)
    ("New folder" treemacs-create-dir "file_directory" ?n)
    ("Rename" treemacs-rename-file "pencil" ?r)
    ("Delete" treemacs-delete-file "trash" ?d)
    ("Copy path (absolute)" treemacs-copy-absolute-path-at-point "copy" ?a)
    ("Copy path (relative)" treemacs-copy-relative-path-at-point "link" ?p)
    ("Copy folder name" treemacs-copy-filename-at-point "file_directory" ?y)))

(defconst treemacs-x--root-actions
  '(("New file" treemacs-create-file "file_added" ?f)
    ("New folder" treemacs-create-dir "file_directory" ?n)))

(defun treemacs-x--file-menu (event)
  "Show actions for the clicked node, or create at the root on empty space."
  (interactive "e")
  (mouse-set-point event)
  (pcase (treemacs--prop-at-point :state)
    ((or 'file-node-open 'file-node-closed)
     (pretty-menu-show event treemacs-x--file-actions))
    ((or 'dir-node-open 'dir-node-closed)
     (pretty-menu-show event treemacs-x--folder-actions))
    (_
     ;; Treemacs derives the creation directory from the button on this line.
     (save-excursion
       (goto-char (point-min))
       (pretty-menu-show event treemacs-x--root-actions)))))

(defun treemacs-x--resize (event)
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
        (treemacs-x--hover-clear)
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

;;; Panel commands and configuration

(defun treemacs-x-toggle ()
  "Toggle the Treemacs panel while preserving editor focus."
  (interactive)
  (if treemacs-x--root
      (save-selected-window
        (call-interactively #'treemacs))
    (message "Treemacs: no active project")))

(defun treemacs-x--bind-help-quit ()
  "Make q dismiss the Treemacs help menu just like Escape."
  (when-let* ((map (bound-and-true-p hydra-curr-map)))
    (define-key map "q" (lookup-key map [escape]))))

(use-package treemacs
  :commands treemacs
  :functions (treemacs-follow-mode treemacs-git-mode
              treemacs-hide-gitignored-files-mode treemacs-visit-node-no-split
              treemacs--prefetch-gitignore-cache)
  :custom
  (treemacs-is-never-other-window t)
  (treemacs-persist-file nil)
  :defer t
  :init
  ;; The project's name on the top line: treemacs and the colour themes make
  ;; it 1.2 times the normal size. Same size as the rest; the theme's colour
  ;; and weight are kept. (Set this way, it holds across theme changes.)
  (custom-set-faces '(treemacs-root-face ((t (:height 1.0 :underline nil)))))
  :config
  ;; Treemacs rebuilds each help keymap whenever it opens the menu.
  (advice-add 'treemacs-common-helpful-hydra :after #'treemacs-x--bind-help-quit)
  (advice-add 'treemacs-advanced-helpful-hydra :after #'treemacs-x--bind-help-quit)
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
  (setq treemacs-default-visit-action #'treemacs-x-visit)
  (treemacs-define-doubleclick-action 'file-node-open #'treemacs-x-visit)
  (treemacs-define-doubleclick-action 'file-node-closed #'treemacs-x-visit)
  (add-hook 'treemacs-mode-hook #'treemacs-x--setup)
  :bind (("C-\\" . treemacs-x-toggle)
         :map treemacs-mode-map
         ("C-o" . other-window)
         ([mouse-3] . treemacs-x--file-menu)
         ;; One click opens a file or expands a directory; treemacs's
         ;; default needs a double click.
         ([vertical-line down-mouse-1] . treemacs-x--resize)
         ([right-divider down-mouse-1] . treemacs-x--resize)
         ([down-mouse-1] . treemacs-x--press)
         ([mouse-1] . treemacs-x--click)
         ([double-mouse-1] . treemacs-x--click)))

(use-package treemacs-nerd-icons
  :after treemacs
  :functions (treemacs-load-theme treemacs--propagate-new-icons nerd-icons-octicon)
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

(defvar treemacs--find-user-project-functions)

(defun treemacs-x-show (root)
  "Show only ROOT in the selected frame, preserving editor focus."
  (interactive "DTree root: ")
  (require 'treemacs)
  (let ((root (file-name-as-directory (expand-file-name root))))
    (save-selected-window
      ;; Use the requested directory even when it is inside a larger project.
      (let ((default-directory root)
            (treemacs--find-user-project-functions (list (lambda () root))))
        (treemacs-add-and-display-current-project-exclusively)))
    (setq treemacs-x--root root)
    ;; Prefetch ignored files so the initial tree updates when Git replies.
    (when (bound-and-true-p treemacs-hide-gitignored-files-mode)
      (ignore-errors
        (treemacs--prefetch-gitignore-cache (treemacs-canonical-path root))))
    (treemacs-x--sync)
    (treemacs-x--hover-start)))

;;; Which window a file from the tree opens in
;;
;; Treemacs opens a file in the most recently used window, whatever it
;; shows, so a click made on the way back from the REPL replaces the REPL.
;; Instead, in this order:
;; 1. the window already showing the file;
;; 2. the most recently used editor window;
;; 3. with tools in every window, the least recently used of them.

(defun treemacs-x--window-p (window)
  (eq (buffer-local-value 'major-mode (window-buffer window)) 'treemacs-mode))

(defun treemacs-x--file-window (file)
  "Return the window of the selected frame to open FILE in; see above.
Nil when the frame has no window to use."
  (or (when-let* ((buffer (get-file-buffer file)))
        (get-buffer-window buffer))
      (window-x-last-editor)
      (car (sort (seq-remove (lambda (window)
                               (or (window-dedicated-p window)
                                   (treemacs-x--window-p window)))
                             (window-list nil 'no-minibuffer))
                 (lambda (a b) (< (window-use-time a) (window-use-time b)))))))

(defun treemacs-x-visit (&optional arg)
  "Open the file on the tree's current line in the window chosen above.
Anything else on the line, and a tree with no other window beside it, is
left to treemacs; ARG is passed on to it."
  (interactive "P")
  (let* ((button (treemacs-current-button))
         (path (and button (treemacs-button-get button :path)))
         (window (and (stringp path) (file-regular-p path)
                      (treemacs-x--file-window path))))
    (if (not window)
        (treemacs-visit-node-no-split arg)
      (select-window window)
      (find-file path))))

;;; Which line of the tree is highlighted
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

(defvar-local treemacs-x--active-file nil
  "File displayed in the most recently used editor window.")

(defun treemacs-x--face (frame amount &optional accent)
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

(defvar-local treemacs-x--pointer-overlay nil
  "Keep the hand pointer over the entire tree, including new entries.")

(defun treemacs-x--setup ()
  "Set up a new tree buffer; on `treemacs-mode-hook'."
  ;; Mouse commands should prompt in the minibuffer, including confirmations.
  (setq-local use-dialog-box nil
              use-file-dialog nil
              treemacs-read-string-input 'from-minibuffer)
  (setq-local void-text-area-pointer 'hand)
  (unless treemacs-x--pointer-overlay
    (setq treemacs-x--pointer-overlay
          (make-overlay (point-min) (point-max) nil nil t)))
  (overlay-put treemacs-x--pointer-overlay 'pointer 'hand)
  (setq-local hl-line-range-function #'treemacs-x--line-range)
  (setq-local hl-line-overlay-priority 1))

(defun treemacs-x--line-range ()
  "Return the visible row for the last editor's file without moving point."
  (when treemacs-x--active-file
    (save-excursion
      (goto-char (point-min))
      (when-let* ((match (text-property-search-forward
                          :path treemacs-x--active-file #'equal)))
        (goto-char (prop-match-beginning match))
        (cons (line-beginning-position) (line-beginning-position 2))))))

(defun treemacs-x--sync (&optional frame)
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
                                  (window-x-editor-p selected))
                             selected
                           (window-x-last-editor frame)))
                 (file (and editor (buffer-file-name (window-buffer editor)))))
            (setq treemacs-x--active-file
                  (and file (or (null treemacs-x--root)
                                (string-prefix-p treemacs-x--root (expand-file-name file)))
                       file))
            (setq-local hl-line-face
                        (or (if focused
                                (treemacs-x--face frame 0.28 'font-lock-function-name-face)
                              (treemacs-x--face frame 0.14))
                            'highlight))
            (when (overlayp hl-line-overlay)
              (overlay-put hl-line-overlay 'face hl-line-face)
              (overlay-put hl-line-overlay 'priority 1)
              (hl-line-move hl-line-overlay))
            (when (overlayp (bound-and-true-p treemacs--fringe-indicator-overlay))
              (overlay-put treemacs--fringe-indicator-overlay 'window
                           (unless (or focused treemacs-x--active-file)
                             (minibuffer-window frame))))))))))

(add-hook 'window-selection-change-functions #'treemacs-x--sync)
(add-hook 'window-buffer-change-functions #'treemacs-x--sync)

(defvar treemacs-x--hover-overlay nil
  "The overlay highlighting the tree line under the mouse.")

(defvar treemacs-x--hover-timer nil
  "The timer that keeps the hover highlight under the mouse.")

(defvar treemacs-x--hover-mouse nil
  "Where the mouse was when the hover highlight was last worked out.")

(defun treemacs-x--hover-start ()
  (unless treemacs-x--hover-timer
    (setq treemacs-x--hover-timer
          (run-with-timer 0.05 0.05 #'treemacs-x--hover-update))))

(defun treemacs-x--hover-stop ()
  (when treemacs-x--hover-timer
    (cancel-timer treemacs-x--hover-timer)
    (setq treemacs-x--hover-timer nil))
  (treemacs-x--hover-clear))

(defun treemacs-x--hover-sync ()
  "Track the mouse whenever a tree is visible, including standalone trees."
  (setq treemacs-x--hover-mouse nil)
  (if (get-window-with-predicate
       #'treemacs-x--window-p 'no-minibuffer 'visible)
      (treemacs-x--hover-start)
    (treemacs-x--hover-stop)))

(add-hook 'window-state-change-hook #'treemacs-x--hover-sync)

(defun treemacs-x--hover-update ()
  "Put the hover highlight on the tree line under the mouse, if there is one."
  (let ((mouse (mouse-pixel-position)))
    ;; Timers still run inside the menu and divider drag event loops.
    (unless (or (bound-and-true-p pretty-menu-active)
                (eq track-mouse 'dragging)
                (equal mouse treemacs-x--hover-mouse))
      (setq treemacs-x--hover-mouse mouse)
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
            (treemacs-x--hover-show window position)
          (treemacs-x--hover-clear))))))

(defun treemacs-x--hover-show (window position)
  "Highlight the line at POSITION of the tree in WINDOW."
  (with-current-buffer (window-buffer window)
    (save-excursion
      (goto-char position)
      (let ((start (line-beginning-position))
            (end (line-beginning-position 2)))
        (unless treemacs-x--hover-overlay
          (setq treemacs-x--hover-overlay (make-overlay start end)))
        (overlay-put treemacs-x--hover-overlay 'face
                     (or (treemacs-x--face (window-frame window) 0.08)
                         'highlight))
        (unless (and (eq (overlay-buffer treemacs-x--hover-overlay) (current-buffer))
                     (= (overlay-start treemacs-x--hover-overlay) start)
                     (= (overlay-end treemacs-x--hover-overlay) end))
          (move-overlay treemacs-x--hover-overlay start end (current-buffer)))))))

(defun treemacs-x--hover-clear ()
  ;; Recheck the row even if the pointer stays still.
  (when (and treemacs-x--hover-overlay (overlay-buffer treemacs-x--hover-overlay))
    (setq treemacs-x--hover-mouse nil))
  (when treemacs-x--hover-overlay
    (delete-overlay treemacs-x--hover-overlay)))

(add-hook 'pretty-menu-open-hook #'treemacs-x--hover-clear)

(defun treemacs-x-hide ()
  "Close the side panel in every frame and forget the current root."
  (interactive)
  (setq treemacs-x--root nil)
  (treemacs-x--hover-stop)
  (dolist (buffer (buffer-list))
    (when (and (buffer-live-p buffer)
               (eq (buffer-local-value 'major-mode buffer) 'treemacs-mode))
      (ignore-errors (kill-buffer buffer)))))

(provide 'treemacs-x)
;;; treemacs-x.el ends here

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

(eval-and-compile
  (defconst project-x--directory
    (file-name-directory (or load-file-name (bound-and-true-p byte-compile-current-file)
                             buffer-file-name))
    "Directory containing the project, tree and language configuration files."))

(require 'treemacs-x (expand-file-name "treemacs-x" project-x--directory))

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
  (treemacs-x-hide)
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

(defun project-x--show-tree ()
  "Show the open project in the selected frame, if there is one."
  (when project-x-current
    (treemacs-x-show (project-root project-x-current))))

;; A frame opened later (emacsclient) gets the panel too.
(add-hook 'server-after-make-frame-hook #'project-x--show-tree)

;;; Keys

(keymap-global-set "C-x C-f" #'project-x-find-file)
(keymap-set project-prefix-map "g" #'consult-ripgrep)
(keymap-set project-prefix-map "p" #'project-x-open)
(keymap-set project-prefix-map "k" #'project-x-close)

(provide 'project-x)
;;; project-x.el ends here

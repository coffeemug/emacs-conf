;;; dev-theme.el --- Shared development buffer styling -*- lexical-binding: t; -*-

;; Language modules recognize syntax and pass their font-lock rules to
;; dev-theme-apply.  Keep the surrounding Emacs theme for inherited faces.
(defgroup dev-theme nil "Development buffer styling." :group 'faces)

(defconst dev-theme-line-spacing 1)

(defface dev-theme-definition-face
  '((t (:weight bold)))
  "Definition keywords and class names." :group 'dev-theme)

(defface dev-theme-function-definition-face
  '((t (:weight bold :foreground "#8fbcde")))
  "Function names at their definitions." :group 'dev-theme)

(defface dev-theme-instance-face
  '((t (:foreground "#898093")))
  "Instance references." :group 'dev-theme)

(defface dev-theme-grouping-face
  '((t (:foreground "#5b6268")))
  "Grouping and type parameters." :group 'dev-theme)

(defface dev-theme-indexing-face
  '((t (:foreground "#707986")))
  "Indexing and slicing." :group 'dev-theme)

(defface dev-theme-collection-face
  '((t (:foreground "#58aee5")))
  "Collection literals and comprehensions." :group 'dev-theme)

(defface dev-theme-operator-face
  '((t (:foreground "#75808f")))
  "Operators." :group 'dev-theme)

(defface dev-theme-zero-count-face
  '((t (:foreground "#8994a6")))
  "Modeline diagnostic icons and counts when zero." :group 'dev-theme)

(defface dev-theme-punctuation-face
  '((t (:foreground "#8994a6")))
  "Separators and punctuation." :group 'dev-theme)

(defface dev-theme-accent-face
  '((t (:inherit font-lock-builtin-face)))
  "Namespaces, interpolation and return arrows." :group 'dev-theme)

(defface dev-theme-identifier-face
  '((t (:inherit font-lock-variable-name-face)))
  "Properties and named arguments." :group 'dev-theme)

(defface dev-theme-literal-face
  '((t (:foreground "#d08770")))
  "Numbers and literal constants." :group 'dev-theme)

(defface dev-theme-comment-face
  '((t (:foreground "#719a82")))
  "Comment foreground." :group 'dev-theme)

(defconst dev-theme--remaps-template
  '((font-lock-number-face dev-theme-literal-face font-lock-number-face)
    (font-lock-comment-face dev-theme-comment-face font-lock-comment-face)
    (eglot-semantic-namespace dev-theme-accent-face)
    (eglot-semantic-property dev-theme-identifier-face)
    ;; Preserve the symbol's kind regardless of declaration or library status.
    (eglot-semantic-static (:inherit nil))
    (eglot-semantic-declaration (:inherit nil))
    (eglot-semantic-defaultLibrary (:inherit nil))))

(defvar-local dev-theme--remaps nil)
(defvar-local dev-theme--keywords nil)
(defvar-local dev-theme--old-spacing nil)

(defun dev-theme-apply (keywords)
  "Style the current buffer with shared faces and language-specific KEYWORDS."
  (unless dev-theme--remaps
    (setq dev-theme--old-spacing (and (local-variable-p 'line-spacing)
                                     (list line-spacing))
          dev-theme--keywords keywords
          dev-theme--remaps (copy-tree dev-theme--remaps-template))
    (setq-local line-spacing dev-theme-line-spacing
                face-remapping-alist (append dev-theme--remaps face-remapping-alist))
    (font-lock-add-keywords nil keywords t)
    (font-lock-flush)))

(defun dev-theme-disable ()
  "Remove development styling from all participating buffers."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when dev-theme--remaps
        (font-lock-remove-keywords nil dev-theme--keywords)
        (dolist (entry dev-theme--remaps)
          (setq face-remapping-alist (delq entry face-remapping-alist)))
        (when (equal line-spacing dev-theme-line-spacing)
          (if dev-theme--old-spacing
              (setq-local line-spacing (car dev-theme--old-spacing))
            (kill-local-variable 'line-spacing)))
        (setq dev-theme--remaps nil dev-theme--keywords nil dev-theme--old-spacing nil)
        (font-lock-flush)))))

;; Shared package faces retain their existing scope across languages.
(custom-set-faces
 '(eglot-highlight-symbol-face
   ((t (:foreground "#8fbc8f" :background "#394449" :weight normal :box nil)))))

(defun dev-theme-flymake-colors (&optional _theme)
  "Match Flymake's wavy underlines to the active theme."
  (dolist (pair '((flymake-error . error)
                  (flymake-warning . warning)
                  (flymake-note . success)))
    (when-let* ((color (face-foreground (cdr pair) nil t)))
      (set-face-attribute (car pair) nil :underline (list :style 'wave :color color)))))

(provide 'dev-theme)

;;; dev-py-docs.el --- Python documentation at point  -*- lexical-binding: t; -*-

;;; Commentary:
;; dev-py.el installs the ElDoc formatter and the C-h . handler while
;; Python development is enabled.  The popup keeps its own copy of each
;; page so idle ElDoc updates don't change what you're reading.

;;; Code:

(require 'eldoc)
(require 'face-remap)

;; The project setup loads Eglot and SLIME on demand.
(declare-function eglot-hover-eldoc-function "eglot")
(declare-function eglot-current-server "eglot")
(declare-function eglot--TextDocumentPositionParams "eglot")
(declare-function eglot--hover-info "eglot")
(declare-function jsonrpc-request "jsonrpc")
(declare-function slime-connected-p "slime")
(declare-function slime-lisp-implementation-name "slime")
(declare-function slime-symbol-at-point "slime")
(declare-function slime-py-help-symbol "slime-py-help")
(defvar slime-help--imenu-index)

;;; ElDoc echo area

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

;;; Documentation sources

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

(defun my/python-slime-page ()
  "Get SLIME's help text and index without opening a second popup."
  (when-let* (((fboundp 'slime-py-help-symbol))
              ((slime-connected-p))
              ((equal (slime-lisp-implementation-name) "python"))
              (name (slime-symbol-at-point)))
    (let* ((existing (buffer-list))
           (display-buffer-overriding-action
            '((display-buffer-no-window) (allow-no-window . t)))
           (page (save-current-buffer (slime-py-help-symbol name))))
      (when (bufferp page)
        (unwind-protect
            (with-current-buffer page
              ;; SLIME uses both text buttons and overlay buttons.  Carry
              ;; the latter along with the text, including their actions.
              (let ((text (buffer-string)))
                (dolist (ov (overlays-in (point-min) (point-max)))
                  (when (overlay-get ov 'button)
                    (add-text-properties
                     (1- (overlay-start ov)) (1- (overlay-end ov))
                     (plist-put (overlay-properties ov) 'button (list t)) text)))
                (list text slime-help--imenu-index)))
          (unless (memq page existing) (kill-buffer page)))))))

(defun my/python-docs-fetch (tab)
  "Return (TEXT INDEX) for TAB at point, or nil if unavailable."
  ;; Swanky can abort a lookup for a name that exists only statically.
  (ignore-errors
    (if (eq tab 'slime)
        (my/python-slime-page)
      (when-let* ((hover (my/python-hover))
                  (text (eglot--hover-info hover))
                  ((not (string-empty-p text))))
        (list text nil)))))

;;; Tabbed popup

(defvar-local my/python-docs-origin nil)
(defvar-local my/python-docs-tab nil)
(defvar-local my/python-docs-pages nil)
(defvar-local my/python-docs-other-view nil
  "Point and window start saved when leaving the other tab.")

(defun my/python-docs-label (tab label)
  (let* ((active (eq tab my/python-docs-tab))
         (accent (face-foreground 'font-lock-builtin-face nil t))
         (bg (if active accent (face-background 'mode-line-inactive nil t)))
         (fg (if active (face-background 'default) (face-foreground 'default)))
         ;; A box matching the fill adds vertical padding without an outline.
         (face `(:foreground ,fg :background ,bg
                 :weight ,(if active 'bold 'normal)
                 :box (:line-width (1 . 3) :color ,bg))))
    (if active
        (propertize label 'face face)
      (propertize label 'face face 'pointer 'hand
                  'mouse-face (plist-put (copy-sequence face) :foreground accent)
                  'local-map (define-keymap
                               "<header-line> <down-mouse-1>" #'ignore
                               "<header-line> <mouse-1>" #'my/python-docs-click)))))

(defun my/python-docs-header ()
  (list " " (my/python-docs-label 'basedpyright "  Basedpyright  ")
        " " (my/python-docs-label 'slime "  SLIME  ")))

(defun my/python-docs-show (tab page)
  "Display PAGE in TAB, keeping the two sources in one Popper entry."
  (setq my/python-docs-tab tab
        header-line-format (my/python-docs-header))
  (setf (alist-get tab my/python-docs-pages) page)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (insert (car page))
    (when (eq tab 'basedpyright) (my/python-docs-indent))
    (setq-local imenu--index-alist nil
                imenu-create-index-function
                (lambda () (copy-tree (cadr page))))
    (goto-char (point-min))))

(defun my/python-docs-switch ()
  "Switch documentation sources, looking up each one only on first use."
  (interactive)
  (let* ((tab (if (eq my/python-docs-tab 'slime) 'basedpyright 'slime))
         (origin my/python-docs-origin)
         (page (or (alist-get tab my/python-docs-pages)
                   (when (marker-buffer origin)
                     (with-current-buffer (marker-buffer origin)
                       (save-excursion
                         (goto-char origin)
                         (my/python-docs-fetch tab)))))))
    (if (not page)
        (message "No %s documentation here"
                 (if (eq tab 'slime) "SLIME" "Basedpyright"))
      (let ((view my/python-docs-other-view))
        (setq my/python-docs-other-view (cons (point) (window-start)))
        (my/python-docs-show tab page)
        (when view
          (goto-char (car view))
          (set-window-start nil (cdr view)))))))

(defun my/python-docs-click (event)
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (my/python-docs-switch))

(define-derived-mode my/python-docs-mode special-mode "Python docs"
  "Read Python documentation from Basedpyright and SLIME."
  (face-remap-set-base 'header-line
                       `(:underline (:color ,(face-foreground 'font-lock-builtin-face nil t)
                                     :position t))
                       'tab-bar)
  (visual-line-mode 1))
(keymap-set my/python-docs-mode-map "TAB" #'my/python-docs-switch)
(keymap-set my/python-docs-mode-map "<tab>" #'my/python-docs-switch)
;; Buttons normally take over TAB.  Keep it for tabs even on a link.
(keymap-set my/python-docs-mode-map "<remap> <forward-button>" #'my/python-docs-switch)
(keymap-set my/python-docs-mode-map "n" (lambda () (interactive) (forward-button 1 t)))
(keymap-set my/python-docs-mode-map "p" #'backward-button)

(defun my/python-docs-at-point ()
  "Open Python docs, starting on SLIME in the REPL or with a prefix."
  (interactive)
  (let* ((origin (point-marker))
         (tab (if (or current-prefix-arg (derived-mode-p 'slime-repl-mode))
                  'slime 'basedpyright))
         (page (or (my/python-docs-fetch tab)
                   (when (eq tab 'basedpyright)
                     (setq tab 'slime)
                     (my/python-docs-fetch tab)))))
    (cond
     (page
      (let ((buffer (get-buffer-create "*Python documentation*")))
        (with-current-buffer buffer
          (my/python-docs-mode)
          (setq my/python-docs-origin origin)
          (my/python-docs-show tab page))
        (pop-to-buffer buffer)))
     (current-prefix-arg (user-error "No SLIME documentation at point"))
     (t (call-interactively #'display-local-help)))))

(provide 'dev-py-docs)
;;; dev-py-docs.el ends here

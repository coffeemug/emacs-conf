;;; dev-py-docs.el --- Python documentation at point  -*- lexical-binding: t; -*-

;;; Commentary:
;; The popup keeps its own copy of each page so idle ElDoc updates don't
;; change what you're reading.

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
(declare-function slime-eval-async "slime")
(declare-function meta-down-p "modifier-keys")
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

;;; Mouse hover

(defvar my/python-hover-mouse nil)
(defvar my/python-hover-target nil)
(defvar my/python-hover-message nil)
(defvar my/python-hover-link nil)

(defun my/python-hover-clear ()
  "Cancel pending mouse help and restore point's ElDoc if still applicable."
  (when my/python-hover-link
    (delete-overlay my/python-hover-link)
    (setq my/python-hover-link nil))
  (when (and my/python-hover-message
             (equal (current-message) my/python-hover-message)
             (not (active-minibuffer-window)))
    (let ((message-log-max nil))
      (if eldoc-last-message (message "%s" eldoc-last-message) (message nil))))
  (setq my/python-hover-message nil
        my/python-hover-target nil))

(defun my/python-hover-symbol (mouse meta)
  "Identify the Python symbol under MOUSE, prioritizing links when META is held."
  (pcase-let ((`(,frame ,x . ,y) mouse))
    (when-let* (((wholenump x)) ((wholenump y))
                ((frame-live-p frame)) ((frame-focus-state frame))
                ((not (or (active-minibuffer-window) this-command track-mouse)))
                (pos (posn-at-x-y x y frame))
                (win (posn-window pos))
                ((window-live-p win))
                (pt (posn-point pos))
                ((not (or (posn-area pos) (posn-string pos)
                          (and (not meta) (mouse-posn-property pos 'help-echo))))))
      (with-current-buffer (window-buffer win)
        (when (if (derived-mode-p 'slime-repl-mode)
                  (and meta (slime-connected-p)
                       (equal (slime-lisp-implementation-name) "python"))
                (and (derived-mode-p 'python-base-mode)
                     (bound-and-true-p eglot--managed-mode) (or meta eldoc-mode)))
          (save-excursion
            (goto-char pt)
            ;; Earlier REPL output can contain unmatched quotes.
            (when (and (looking-at-p "\\sw\\|\\s_")
                       (or (derived-mode-p 'slime-repl-mode)
                           (not (nth 8 (syntax-ppss)))))
              (skip-syntax-backward "w_")
              (list win (current-buffer) (point) (buffer-chars-modified-tick) meta))))))))

(defun my/python-hover-current-p (target)
  "Return non-nil if TARGET is still active and under the mouse."
  (and (eq target my/python-hover-target)
       (equal target (my/python-hover-symbol (mouse-pixel-position) (meta-down-p)))))

(defun my/python-hover-show-link (target)
  "Underline TARGET if it is still under the mouse with Meta held."
  (when (my/python-hover-current-p target)
    (with-current-buffer (nth 1 target)
      (save-excursion
        (goto-char (nth 2 target))
        (skip-syntax-forward "w_")
        (let ((link (make-overlay (nth 2 target) (point))))
          (overlay-put link 'window (car target))
          (overlay-put link 'face '(:underline t))
          (overlay-put link 'pointer 'hand)
          (setq my/python-hover-link link))))))

(defun my/python-hover-definition (target)
  "Look up TARGET without moving point or jumping to the result."
  (if (derived-mode-p 'slime-repl-mode)
      ;; The REPL's Jedi fallback uses the actual cursor, not the mouse.
      (when-let* ((name (slime-symbol-at-point)))
        (slime-eval-async
            `(swank:find-definition-for-thing (swank-common:resolve-name ,name))
          (lambda (location)
            (when (eq (car-safe location) :location)
              (my/python-hover-show-link target)))))
    (when-let* ((server (eglot-current-server)))
      (jsonrpc-async-request
       server :textDocument/definition (eglot--TextDocumentPositionParams)
       :success-fn (lambda (locations)
                     (when (length> locations 0)
                       (my/python-hover-show-link target)))
       :error-fn #'ignore :timeout 2))))

(defun my/python-hover-request (target)
  "Request a definition with Meta held, or ordinary hover text otherwise."
  (when (my/python-hover-current-p target)
    (with-current-buffer (nth 1 target)
      (save-excursion
        (goto-char (nth 2 target))
        (if (nth 4 target)
            (my/python-hover-definition target)
          (eglot-hover-eldoc-function
           (lambda (text &rest props)
             (when (and text (my/python-hover-current-p target))
               (let (eldoc-last-message)
                 (my/python-eldoc-echo
                  (list `(,text :origin eglot-hover-eldoc-function ,@props)) t)
                 (setq my/python-hover-message eldoc-last-message))))))))))

(defun my/python-hover-update ()
  "Wait for a brief pause on a symbol without enabling global mouse tracking."
  (let* ((mouse (mouse-pixel-position))
         (meta (meta-down-p))
         (state (cons meta mouse)))
    (when (or meta (not (equal state my/python-hover-mouse)))
      (setq my/python-hover-mouse state)
      (let ((target (my/python-hover-symbol mouse meta)))
        (unless (equal target my/python-hover-target)
          (my/python-hover-clear)
          (when target
            (setq my/python-hover-target target)
            (run-at-time 0.1 nil #'my/python-hover-request target)))))))

;;; Documentation sources

(defun my/python-hover ()
  "Get fresh hover data for the symbol at point on an explicit help request."
  (when (bound-and-true-p eglot--managed-mode)
    (ignore-errors
      (plist-get (jsonrpc-request (eglot-current-server) :textDocument/hover
                                  (eglot--TextDocumentPositionParams) :timeout 2)
                 :contents))))

(defun my/python-docs-decode-entities ()
  "Decode Basedpyright's HTML escapes once, including leading indentation."
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (while (re-search-forward (rx (or (seq bol (+ "&nbsp;")) "&gt;" "&lt;" "&amp;")) nil t)
        (replace-match
         (pcase (match-string-no-properties 0)
           ("&gt;" ">")
           ("&lt;" "<")
           ("&amp;" "&")
           (spaces (make-string (/ (length spaces) 6) ?\s)))
         t t)))))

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
    (when (eq tab 'basedpyright) (my/python-docs-decode-entities))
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

(defun dev-py-docs-enable ()
  "Enable Python documentation and hover links until `dev-disable'."
  (require 'python)
  ;; Eglot remaps display-local-help, so bind the key directly.
  ;; The SLIME REPL inherits Python's map through slime-py.
  (let ((previous (keymap-lookup python-base-mode-map "C-h .")))
    (keymap-set python-base-mode-map "C-h ." #'my/python-docs-at-point)
    (dev-on-disable
     (lambda ()
       (if previous
           (keymap-set python-base-mode-map "C-h ." previous)
         (keymap-unset python-base-mode-map "C-h ." t)))))
  (dev-set 'eldoc-display-functions
           (cl-substitute #'my/python-eldoc-echo #'eldoc-display-in-echo-area
                          (default-value 'eldoc-display-functions)))
  (dev-add-hook 'pre-command-hook #'my/python-hover-clear)
  (let ((timer (run-with-timer 0.05 0.05 #'my/python-hover-update)))
    (dev-on-disable (lambda ()
                      (cancel-timer timer)
                      (my/python-hover-clear)))))

(provide 'dev-py-docs)
;;; dev-py-docs.el ends here

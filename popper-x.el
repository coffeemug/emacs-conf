;;; popper-x.el --- One popup panel built on Popper -*- lexical-binding: t; -*-

;;; Commentary:
;; M-' hides or reopens the panel.  Inside it, M-j moves it between
;; bottom and right, M-[ and M-] cycle, and M-" includes or skips noisy buffers.
;; Quitting restores the previous panel state and refocuses the opening window.

;;; Code:

(require 'popper)
(require 'seq)

;;; Buffer selection and display

(defcustom popper-x-include-buffers
  (list (rx buffer-start "*" (* anychar) "*" buffer-end))
  "Buffer name regexps for ordinary popups.
Noisy and excluded rules take precedence."
  :type '(repeat regexp)
  :group 'popper)

(defcustom popper-x-noisy-buffers nil
  "Buffer name regexps for popups skipped during normal cycling.
These are captured even if they do not match `popper-x-include-buffers'.
Use `popper-x-toggle-logs' to include them in cycling."
  :type '(repeat regexp)
  :group 'popper)

(defcustom popper-x-exclude-buffers nil
  "Buffer name regexps excluded from both ordinary and noisy popups."
  :type '(repeat regexp)
  :group 'popper)

(defun popper-x--matches-p (name patterns)
  (let ((case-fold-search nil))
    (seq-some (lambda (pattern) (string-match-p pattern name)) patterns)))

(defun popper-x--buffer-p (buffer)
  (let ((name (buffer-name buffer)))
    (and (not (popper-x--matches-p name popper-x-exclude-buffers))
         (or (popper-x--matches-p name popper-x-include-buffers)
             (popper-x--matches-p name popper-x-noisy-buffers)))))

(defvar popper-x-mode)

(defun popper-x-captures-p (buffer)
  "Return non-nil if Popper-X currently handles BUFFER as a popup.
Include noisy and manually added popups, but respect buffers raised
to ordinary status.  BUFFER may be a buffer object or its name."
  (and popper-x-mode popper-mode
       (when-let* ((buf (get-buffer buffer)))
         (popper-display-control-p buf))))

(defun popper-x--fit-height (win)
  (fit-window-to-buffer win (floor (frame-height) 3) (floor (frame-height) 4)))

(defvar popper-x--side 'bottom
  "Panel position for this Emacs session, either `bottom' or `right'.")

(defvar popper-x--include-logs nil)

(defun popper-x--log-indicator ()
  (propertize (if popper-x--include-logs " Noisy" "")
              'face 'mode-line-emphasis
              'help-echo "M-\" toggles noisy buffers in popup cycling"))

(defvar popper-x--empty-buffer nil)

(defun popper-x--empty-buffer ()
  "Return a blank panel that still accepts the popup keys."
  (unless (buffer-live-p popper-x--empty-buffer)
    (setq popper-x--empty-buffer (generate-new-buffer " *popper-x*"))
    (with-current-buffer popper-x--empty-buffer
      (special-mode)
      (setq-local popper-popup-status 'popup)))
  popper-x--empty-buffer)

(defun popper-x-toggle-logs ()
  "Toggle noisy buffers in popup cycling for this session."
  (interactive)
  (setq popper-x--include-logs (not popper-x--include-logs))
  (force-mode-line-update t))

(defun popper-x--cycle-candidate-p (popup)
  (when-let* ((name (buffer-name (cdr popup))))
    (and (not (eq (cdr popup) popper-x--empty-buffer))
         (or popper-x--include-logs
             (not (popper-x--matches-p name popper-x-noisy-buffers))))))

(defun popper-x--cycle (cycle &optional num)
  "Skip logs without displaying them or removing them from the cycle."
  (let* ((group (when (and popper-group-function (not (equal num 0)))
                  (funcall popper-group-function)))
         (buried (alist-get group popper-buried-popup-alist nil nil #'equal))
         (ordered (if (< (or num 1) 0) (reverse buried) buried))
         (target (seq-find #'popper-x--cycle-candidate-p ordered)))
    (when target
      (if (eq target (car ordered))
          (funcall cycle num)
        ;; Rotate past skipped entries, keeping them in circular order.
        (when popper-open-popup-alist (popper-close-latest))
        (let* ((entries (alist-get group popper-buried-popup-alist nil nil #'equal))
               (index (seq-position entries target #'eq)))
          (setf (alist-get group popper-buried-popup-alist nil nil #'equal)
                (append (nthcdr index entries) (take index entries))))
        (popper-open-latest group)))))

(defun popper-x--show (buffer &optional alist)
  (if (eq popper-x--side 'right)
      (select-window
       (display-buffer-in-side-window
        buffer (append '((side . right) (slot . 0) (window-width . 0.4)) alist)))
    (popper-select-popup-at-bottom buffer alist)))

(defun popper-x--display (buffer &optional alist)
  (let ((origin (selected-window))
        (source (window-buffer)))
    (popper-x--show buffer alist)
    ;; Quitting can recreate the panel, so remember it symbolically.
    (unless (and (eq origin (selected-window)) (eq source (window-buffer)))
      (let ((origins (or (frame-parameter nil 'popper-x--origins)
                         (make-hash-table :test 'eq :weakness 'key))))
        (puthash (window-buffer) (if (eq origin (selected-window)) 'popup origin)
                 origins)
        (set-frame-parameter nil 'popper-x--origins origins)))
    ;; Direct displays (e.g. C-c C-z) bypass popper-toggle.
    (unless (memq this-command '(popper-toggle popper-cycle popper-cycle-backwards))
      (popper--update-popups)
      (popper-x--refresh))
    (selected-window)))

;;; Popup discovery and history

;; A direct buffer switch can bypass display-buffer and put a matching
;; buffer in the editor.  Only manage side windows and buried buffers.
(defun popper-x--side-or-buried (popups)
  (seq-filter (lambda (popup)
                (let ((win (car popup)))
                  (if win (window-parameter win 'window-side)
                    (not (eq (cdr popup) popper-x--empty-buffer)))))
              popups))

;; Keep the last closed popup first, even when new buffers have no display time.
(defun popper-x--refresh ()
  (let ((previous popper-buried-popup-alist))
    (setq popper-buried-popup-alist nil)
    (popper--find-buried-popups)
    (dolist (group popper-buried-popup-alist)
      (let ((old (alist-get (car group) previous nil nil #'equal))
            (new (cdr group)))
        (setcdr group (append (seq-filter (lambda (p) (rassq (cdr p) new)) old)
                              (seq-remove (lambda (p) (rassq (cdr p) old)) new)))))))

(defun popper-x--refresh-on-open (&optional arg)
  "Put the most recent eligible popup first, or supply a blank panel."
  (unless popper-open-popup-alist
    (popper-x--refresh)
    (unless (equal arg 16)
      (let* ((group (when popper-group-function (funcall popper-group-function)))
             (buried (alist-get group popper-buried-popup-alist nil nil #'equal))
             (target (or (seq-find #'popper-x--cycle-candidate-p buried)
                         (cons nil (popper-x--empty-buffer)))))
        (setf (alist-get group popper-buried-popup-alist nil nil #'equal)
              (cons target (delq target buried)))))))

;; Closing the panel ends its quit history.  Popper keeps a separate
;; list of buried buffers for reopening and cycling.
(defun popper-x--record-visit ()
  (when (and (null popper-open-popup-alist)
             (frame-parameter nil 'popper-x--history))
    (set-frame-parameter nil 'popper-x--history nil)
    (set-frame-parameter nil 'popper-x--origins nil))
  (dolist (popup popper-open-popup-alist)
    (when (window-live-p (car popup))
      (let* ((frame (window-frame (car popup)))
             (history (frame-parameter frame 'popper-x--history)))
        (unless (eq (car history) (cdr popup))
          (set-frame-parameter
           frame 'popper-x--history
           (cons (cdr popup) (delq (cdr popup) (seq-filter #'buffer-live-p history)))))))))

;; Keep each mode's q command, including SLDB's asynchronous exit.
;; Only intervene at the point where Emacs actually quits the window.
(defun popper-x--quit (quit &optional window action)
  (let* ((win (or window (selected-window)))
         (buf (window-buffer win)))
    (if (not (and popper-mode (eq win (selected-window))
                  (memq action '(bury kill))
                  (eq buf (cdr (assq win popper-open-popup-alist)))
                  (or (memq this-command '(quit-window debugger-quit slime-inspector-quit))
                      (and (eq action 'kill)
                           (eq (buffer-local-value 'major-mode buf) 'sldb-mode)))))
        (funcall quit window action)
      (let* ((origins (frame-parameter nil 'popper-x--origins))
             (origin (and origins (gethash buf origins)))
             (previous (unless (eq buf popper-x--empty-buffer)
                         (seq-find
                          (lambda (b)
                            (and (buffer-live-p b) (not (eq b buf))
                                 (popper-display-control-p b)))
                          (frame-parameter nil 'popper-x--history)))))
        (prog1 (funcall quit win 'kill)
          (unless (buffer-live-p buf)
            (when (buffer-live-p previous)
              (popper-x--show previous))
            (when (window-live-p origin)
              (select-window origin))
            (popper--update-popups)
            (popper-x--refresh)))))))

;;; Commands and keys

(defun popper-x-toggle-side ()
  "Switch between bottom and right for the rest of this Emacs session."
  (interactive)
  (unless (assq (selected-window) popper-open-popup-alist)
    (user-error "Select a popup first"))
  (let ((buffer (current-buffer))
        (start (window-start))
        (side (window-parameter nil 'window-side)))
    (delete-window)
    (setq popper-x--side (if (eq side 'right) 'bottom 'right))
    (popper-x--show buffer)
    (set-window-start nil start t)))

(defun popper-x--window-command (command)
  (when (assq (selected-window) popper-open-popup-alist)
    command))

;; Take precedence over SLIME's minor mode only in a popup.
(defvar popper-x--emulation-maps
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-j")
                '(menu-item "" popper-x-toggle-side :filter popper-x--window-command))
    (define-key map (kbd "M-[")
                '(menu-item "" popper-cycle-backwards :filter popper-x--window-command))
    (define-key map (kbd "M-]")
                '(menu-item "" popper-cycle :filter popper-x--window-command))
    (define-key map (kbd "M-\"")
                '(menu-item "" popper-x-toggle-logs :filter popper-x--window-command))
    (list (cons 'popper-x-mode map))))

;;; Doom Modeline integration

(defvar doom-modeline--modelines)
(declare-function doom-modeline "doom-modeline-core")
(declare-function doom-modeline-def-modeline "doom-modeline-core")
(declare-function doom-modeline-add-segment "doom-modeline-core")

;; Keep Doom's active-window bar flush left, even in popups.
(with-eval-after-load 'doom-modeline
  ;; Expand Doom's macro only once the optional package is loaded.
  (eval '(doom-modeline-def-segment popper-x (identity popper-mode-line)) t)
  (apply #'doom-modeline-def-modeline 'popper-x
         (alist-get 'main doom-modeline--modelines))
  (doom-modeline-add-segment 'popper-x 'bar :after 'popper-x))

(defun popper-x--mode-line (format)
  (if (and (bound-and-true-p doom-modeline-mode) popper-mode-line)
      (list "%e" (doom-modeline 'popper-x))
    format))

;;; Mode lifecycle

(defconst popper-x--advice
  '((popper-cycle :around popper-x--cycle)
    (popper--modified-mode-line :filter-return popper-x--mode-line)
    (popper--find-popups :filter-return popper-x--side-or-buried)
    (popper-toggle :before popper-x--refresh-on-open)
    (popper--update-popups :after popper-x--record-visit)
    (quit-restore-window :around popper-x--quit)))

(defvar popper-x--saved-settings nil)

(defun popper-x--enable ()
  ;; Popper reads its buffer rules and display function at startup.
  (setq popper-x--saved-settings
        (list popper-mode popper-reference-buffers popper-window-height
              popper-display-function popper-mode-line))
  (when popper-mode (popper-mode -1))
  (setq popper-reference-buffers '(popper-x--buffer-p)
        popper-window-height #'popper-x--fit-height
        popper-display-function #'popper-x--display
        popper-mode-line (when popper-mode-line
                           (list "" popper-mode-line '(:eval (popper-x--log-indicator)))))
  (dolist (spec popper-x--advice)
    (apply #'advice-add spec))
  (add-to-list 'emulation-mode-map-alists 'popper-x--emulation-maps)
  (popper-mode 1))

(defun popper-x--disable ()
  (popper-mode -1)
  (when (buffer-live-p popper-x--empty-buffer)
    (kill-buffer popper-x--empty-buffer))
  (dolist (spec popper-x--advice)
    (advice-remove (car spec) (nth 2 spec)))
  (setq emulation-mode-map-alists
        (delq 'popper-x--emulation-maps emulation-mode-map-alists))
  (dolist (frame (frame-list))
    (set-frame-parameter frame 'popper-x--history nil)
    (set-frame-parameter frame 'popper-x--origins nil))
  ;; Popper caches automatic matches even after its rules change.
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (eq popper-popup-status 'popup)
        (kill-local-variable 'popper-popup-status))))
  (pcase-let ((`(,enabled ,rules ,height ,display ,label) popper-x--saved-settings))
    (setq popper-reference-buffers rules
          popper-window-height height
          popper-display-function display
          popper-mode-line label
          popper-x--saved-settings nil)
    (when enabled (popper-mode 1))))

;;;###autoload
(define-minor-mode popper-x-mode
  "Manage a single Popper panel with filtered cycling and per-frame history."
  :global t
  :group 'popper
  :keymap (define-keymap
            "M-'" #'popper-toggle
            "C-M-`" #'popper-toggle-type)
  (if popper-x-mode
      (unless popper-x--saved-settings (popper-x--enable))
    (when popper-x--saved-settings (popper-x--disable))))

(provide 'popper-x)
;;; popper-x.el ends here

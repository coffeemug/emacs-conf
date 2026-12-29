;;; scroll-hl-line.el --- Keep highlighting on the original line -*- lexical-binding: t; -*-

(require 'hl-line)

(defcustom scroll-hl-line-delay 0.15
  "Seconds of inactivity before restoring the cursor and line highlight."
  :type 'number
  :group 'hl-line)

(defvar scroll-hl-line--timer nil)
(defvar scroll-hl-line--window nil)
(defvar scroll-hl-line--cursor-visible nil)

(defun scroll-hl-line--highlight (original)
  "Hide the line and text cursor only in the suppressed window."
  (if (eq (selected-window) scroll-hl-line--window)
      (let ((hl-line-range-function #'ignore))
        (prog1 (funcall original)
          (when (overlayp global-hl-line-overlay)
            (internal-show-cursor nil nil))))
    (funcall original)))

(defun scroll-hl-line--restore ()
  (when scroll-hl-line--timer
    (cancel-timer scroll-hl-line--timer)
    (when (and scroll-hl-line--cursor-visible
               (window-live-p scroll-hl-line--window))
      (internal-show-cursor scroll-hl-line--window t))
    (setq scroll-hl-line--timer nil scroll-hl-line--window nil
          scroll-hl-line--cursor-visible nil)
    (with-selected-window (selected-window) (global-hl-line-highlight))))

(defun scroll-hl-line--track (move &rest args)
  "Hide the highlight only when MOVE displaces point to a different line."
  ;; Timer callbacks may run with an unrelated current buffer.
  (with-current-buffer (window-buffer)
    (let ((line (line-beginning-position))
          (start (window-start))
          (offset (window-vscroll nil t)))
      (prog1 (apply move args)
        (when global-hl-line-mode
          (unless (eq scroll-hl-line--window (selected-window))
            (scroll-hl-line--restore))
          (cond
           ((and (= start (window-start)) (= offset (window-vscroll nil t)))
            (scroll-hl-line--restore))
           ((or scroll-hl-line--timer (/= line (line-beginning-position)))
            (if scroll-hl-line--timer
                (cancel-timer scroll-hl-line--timer)
              (setq scroll-hl-line--cursor-visible (internal-show-cursor-p)))
            (setq scroll-hl-line--window (selected-window)
                  scroll-hl-line--timer
                  (run-at-time scroll-hl-line-delay nil #'scroll-hl-line--restore))
            (global-hl-line-highlight))))))))

(defun scroll-hl-line--interrupt ()
  (unless (memq this-command '(pixel-scroll-precision mwheel-scroll))
    (scroll-hl-line--restore)))

(define-minor-mode scroll-hl-line-mode
  "Hide the cursor and highlight when scrolling displaces the current line."
  :global t
  :group 'hl-line
  (if scroll-hl-line-mode
      (progn
        (advice-add 'global-hl-line-highlight :around #'scroll-hl-line--highlight)
        ;; Run inside PGTK's wheel handler, so queued events do not count
        ;; as stationary scrolls.  Observe each actual step instead.
        (dolist (command '(pixel-scroll-precision mwheel-scroll pgtk-scroll--tick))
          (advice-add command :around #'scroll-hl-line--track '((depth . 90))))
        (add-hook 'pre-command-hook #'scroll-hl-line--interrupt))
    (advice-remove 'global-hl-line-highlight #'scroll-hl-line--highlight)
    (dolist (command '(pixel-scroll-precision mwheel-scroll pgtk-scroll--tick))
      (advice-remove command #'scroll-hl-line--track))
    (remove-hook 'pre-command-hook #'scroll-hl-line--interrupt)
    (scroll-hl-line--restore)))

(scroll-hl-line-mode 1)
(provide 'scroll-hl-line)
;;; scroll-hl-line.el ends here

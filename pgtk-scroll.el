;;; pgtk-scroll.el --- High-resolution wheel scrolling on Linux -*- lexical-binding: t; -*-

(require 'pixel-scroll)

(defgroup pgtk-scroll nil
  "Mouse wheel scrolling on Linux with PGTK."
  :group 'mouse)

(defcustom pgtk-scroll-scale 0.2
  "Fraction of the vertical wheel distance to scroll."
  :type 'float)

(defcustom pgtk-scroll-frames 4
  "Frames per movement.  Zero and one both disable blending."
  :type 'natnum)

(defvar pgtk-scroll--timer nil)
(defvar pgtk-scroll--remaining 0)
(defvar pgtk-scroll--frames 0)
(defvar pgtk-scroll--window nil)
(defvar pgtk-scroll--buffer nil)

(defun pgtk-scroll--stop ()
  (when pgtk-scroll--timer (cancel-timer pgtk-scroll--timer))
  (setq pgtk-scroll--timer nil pgtk-scroll--remaining 0
        pgtk-scroll--window nil pgtk-scroll--buffer nil))

(defun pgtk-scroll--top-p ()
  (and (= (window-start) (point-min)) (zerop (window-vscroll nil t))))

(defun pgtk-scroll--move (step)
  "Move STEP pixels, positive toward the beginning of the buffer."
  (condition-case err
      (if (< step 0)
          (pixel-scroll-precision-scroll-down (- step))
        (unless (pgtk-scroll--top-p)
          (pixel-scroll-precision-scroll-up step)
          (when (= (window-start) (point-min)) (redisplay t))))
    (beginning-of-buffer
     ;; Overshooting a partially clipped first line can skip redisplay.
     (if (= (window-start) (point-min))
         (progn (set-window-vscroll nil 0 t) (redisplay t))
       (message "%s" (error-message-string err))))
    (end-of-buffer (message "%s" (error-message-string err)))))

(defun pgtk-scroll--tick ()
  "Share pending motion across frames, including input since the last tick."
  (let ((window pgtk-scroll--window)
        (deadline (+ (float-time) (/ 1.0 60))))
    (if (not (and (window-live-p window)
                  (eq (window-buffer window) pgtk-scroll--buffer)))
        (pgtk-scroll--stop)
      (with-selected-window window
        (let ((start (window-start))
              (offset (window-vscroll nil t))
              (step (round pgtk-scroll--remaining pgtk-scroll--frames)))
          (setq pgtk-scroll--remaining (- pgtk-scroll--remaining step)
                pgtk-scroll--frames (1- pgtk-scroll--frames))
          (condition-case err
              (pgtk-scroll--move step)
            (error (pgtk-scroll--stop) (signal (car err) (cdr err))))
          (if (or (zerop pgtk-scroll--remaining)
                  (and (= start (window-start)) (= offset (window-vscroll nil t)))
                  (and (> step 0) (pgtk-scroll--top-p)))
              (pgtk-scroll--stop)
            (setq pgtk-scroll--timer
                  (run-at-time (max 0.001 (- deadline (float-time))) nil
                               #'pgtk-scroll--tick))))))))

(defun pgtk-scroll--wheel (original event)
  "Scale vertical wheel motion, leaving touchpads and other events to Emacs."
  (let* ((delta (nth 4 event))
         (dy (cdr-safe delta))
         (window (mwheel-event-window event)))
    (if (not (and (eq window-system 'pgtk) (window-live-p window)
                  (numberp dy) (not (zerop dy)) (zerop (car delta))
                  (> (window-text-height window t) 1)
                  (not (eq (device-class last-event-frame last-event-device)
                           'touchpad))))
        (progn (pgtk-scroll--stop) (funcall original event))
      (unless (and (eq window pgtk-scroll--window)
                   (eq (window-buffer window) pgtk-scroll--buffer)
                   (> (* dy pgtk-scroll--remaining) 0))
        (pgtk-scroll--stop))
      (let ((amount (max 1 (round (* (abs dy) pgtk-scroll-scale)))))
        (setq pgtk-scroll--window window
              pgtk-scroll--buffer (window-buffer window)
              pgtk-scroll--remaining
              (+ pgtk-scroll--remaining (if (< dy 0) (- amount) amount))
              pgtk-scroll--frames
              (min (max 1 pgtk-scroll-frames) (abs pgtk-scroll--remaining))))
      (unless pgtk-scroll--timer (pgtk-scroll--tick)))))

;; M-< can leave the first line partially clipped after pixel scrolling.
(defun my-show-buffer-start (&rest _)
  (when (and (bobp) (eq (current-buffer) (window-buffer))
             (> (window-vscroll nil t) 0))
    (set-window-start nil (point-min))
    (set-window-vscroll nil 0 t)))

(defun pgtk-scroll--interrupt ()
  (unless (eq this-command 'pixel-scroll-precision) (pgtk-scroll--stop)))

(define-minor-mode pgtk-scroll-mode
  "Scale and blend high-resolution wheel movements."
  :global t
  (pgtk-scroll--stop)
  (if pgtk-scroll-mode
      (progn
        (advice-add 'beginning-of-buffer :after #'my-show-buffer-start)
        (advice-add 'pixel-scroll-precision :around #'pgtk-scroll--wheel)
        (add-hook 'pre-command-hook #'pgtk-scroll--interrupt))
    (advice-remove 'beginning-of-buffer #'my-show-buffer-start)
    (advice-remove 'pixel-scroll-precision #'pgtk-scroll--wheel)
    (remove-hook 'pre-command-hook #'pgtk-scroll--interrupt)))

(pgtk-scroll-mode 1)
(provide 'pgtk-scroll)
;;; pgtk-scroll.el ends here

;;; pretty-menu.el --- Mouse and keyboard action menus -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'seq)
(require 'corfu nil t)
(require 'posframe)
(require 'nerd-icons)

(defvar pretty-menu-active nil
  "Non-nil while a popup owns pointer input.")

(defvar pretty-menu-open-hook nil
  "Hook for clearing existing hover effects before displaying a menu.")

(defconst pretty-menu--buffer " *pretty-menu*")

(defun pretty-menu--position (info)
  "Keep the menu inside its parent frame, flipping at the edges."
  (cl-flet ((place (at size limit)
              (max 0 (if (<= (+ at size) limit) at (- at size)))))
    (let ((xy (plist-get info :position)))
      (cons (place (car xy) (plist-get info :posframe-width)
                   (plist-get info :parent-frame-width))
            (place (cdr xy) (plist-get info :posframe-height)
                   (plist-get info :parent-frame-height))))))

(defun pretty-menu--render (items title)
  "Render ITEMS and optional TITLE, recording selectable row numbers."
  ;; The heading can also use the space occupied by icons and shortcuts.
  (let* ((label-width (cl-loop for item in items maximize (string-width (car item))))
         (width (max label-width (- (min 59 (string-width (or title ""))) 5)))
         (index 0))
    (with-current-buffer (get-buffer-create pretty-menu--buffer)
      (erase-buffer)
      (setq-local cursor-type nil
                  truncate-lines t
                  line-spacing (or (bound-and-true-p corfu-x-row-spacing) 4))
      (when title
        (let ((fill-column (+ width 7))
              (fill-prefix "  "))
          (insert fill-prefix title)
          (fill-region (point-min) (point-max))
          (goto-char (point-max))
          (insert "\n")
          (put-text-property (point-min) (point) 'face 'font-lock-comment-face)
          (put-text-property (1- (point)) (point) 'line-spacing 8)))
      (pcase-dolist (`(,label ,_command ,icon ,key) items)
        (let ((start (point)))
          (insert " " (nerd-icons-octicon (concat "nf-oct-" icon) :height 0.9)
                  "  " label (make-string (+ 3 (- width (string-width label))) ?\s)
                  (propertize (if key (char-to-string key) " ") 'face 'shadow) "  ")
          (add-text-properties start (point) (list 'pretty-menu-row index 'pointer 'hand))
          (cl-incf index)
          (unless (= index (length items)) (insert "\n"))))
      (goto-char (point-min))
      (current-buffer))))

(defun pretty-menu--frame-xy (pos)
  "Translate window-relative POS to pixels in its frame."
  (let* ((win (posn-window pos))
         (xy (posn-x-y pos))
         (inside (window-inside-pixel-edges win)))
    ;; Event Y includes header and tab lines, unlike the inside edges.
    (cons (+ (car inside) (car xy))
          (+ (cadr (window-pixel-edges win)) (cdr xy)))))

(defun pretty-menu--row (event buffer)
  "Return the menu row at EVENT, including events sent to its parent frame."
  (let* ((pos (event-end event))
         (win (posn-window pos))
         (menu (get-buffer-window buffer t))
         (frame (and menu (window-frame menu))))
    (when frame
      ;; PGTK sometimes reports the release on the child frame itself,
      ;; with coordinates relative to the parent instead of a window.
      (when (eq win frame)
        (pcase-let ((`(,x . ,y) (posn-x-y pos))
                    (`(,left . ,top) (frame-position frame)))
          (setq pos (posn-at-x-y (- x left) (- y top) frame))))
      ;; PGTK can deliver motion and clicks to the window under the popup.
      (when (and (window-live-p win) (eq (window-frame win) (frame-parent frame)))
        (pcase-let* ((`(,x . ,y) (pretty-menu--frame-xy pos))
                     (`(,left . ,top) (frame-position frame))
                     (dx (- x left))
                     (dy (- y top)))
          (setq pos (and (<= 0 dx) (< dx (frame-pixel-width frame))
                         (<= 0 dy) (< dy (frame-pixel-height frame))
                         (posn-at-x-y dx dy frame)))))
      (when (and pos (eq (posn-window pos) menu) (integerp (posn-point pos)))
        (with-current-buffer buffer
          (save-excursion
            (goto-char (posn-point pos))
            (get-text-property (line-beginning-position) 'pretty-menu-row)))))))

(defun pretty-menu--read (buffer items)
  "Read a selection from ITEMS while BUFFER is displayed."
  (let ((track-mouse 'dropping)
        (frame (window-frame (get-buffer-window buffer t)))
        (index 0)
        (highlight (make-overlay 1 1 buffer)))
    (overlay-put highlight 'face (if (facep 'corfu-current) 'corfu-current 'highlight))
    (unwind-protect
        (catch 'done
          (while t
            (with-current-buffer buffer
              (if (null index)
                  (delete-overlay highlight)
                (goto-char (text-property-any (point-min) (point-max)
                                              'pretty-menu-row index))
                (move-overlay highlight (point) (line-end-position) buffer)))
            (let ((event (read-event)))
              (cond
               ;; Moving into the popup can switch frames before button-down.
               ((and (eq (car-safe event) 'switch-frame)
                     (memq (cadr event) (list frame (frame-parent frame)))) nil)
               ((mouse-movement-p event)
                (setq index (pretty-menu--row event buffer)))
               ((mouse-event-p event)
                (let ((row (pretty-menu--row event buffer)))
                  (cond ((null row) (throw 'done nil))
                        ((eq (event-basic-type event) 'mouse-1)
                         (unless (memq 'down (event-modifiers event))
                           (throw 'done (nth row items))))
                        (t (throw 'done nil)))))
               ((memq event '(down ?\C-n))
                (setq index (mod (1+ (or index -1)) (length items))))
               ((memq event '(up ?\C-p))
                (setq index (mod (1- (or index 0)) (length items))))
               ((memq event '(return ?\r)) (throw 'done (and index (nth index items))))
               (t (throw 'done (seq-find (lambda (item) (eq event (nth 3 item))) items)))))))
      (delete-overlay highlight))))

(defun pretty-menu--show-frame (buffer xy handler)
  "Show BUFFER at XY with shared popup styling and position HANDLER."
  (let ((posframe-mouse-banish-function #'ignore))
    (posframe-show
     buffer :position xy :poshandler handler
     :border-width (or (bound-and-true-p corfu-border-width) 1)
     :border-color (if (facep 'corfu-border)
                       (face-background 'corfu-border nil t)
                     (face-foreground 'shadow nil t))
     :background-color (face-background (if (facep 'corfu-default)
                                           'corfu-default 'default) nil t)
     :left-fringe 0 :right-fringe 0)))

(defconst pretty-tooltip--buffer " *pretty-tooltip*")

(defun pretty-tooltip--position (info)
  "Place the tooltip below or above the pointer without covering it."
  (pcase-let* ((`(,x . ,y) (plist-get info :position))
               (width (plist-get info :posframe-width))
               (height (plist-get info :posframe-height))
               (gap (frame-char-height (plist-get info :parent-frame))))
    (cons (max 0 (min x (- (plist-get info :parent-frame-width) width)))
          (if (<= (+ y gap height) (plist-get info :parent-frame-height))
              (+ y gap)
            (max 0 (- y gap height))))))

(defun pretty-tooltip-show (xy entries)
  "Display (ICON FACE MESSAGE) ENTRIES near frame pixel coordinates XY."
  (let ((buffer (get-buffer-create pretty-tooltip--buffer))
        (columns (min 68 (max 20 (- (frame-width) 8)))))
    (with-current-buffer buffer
      (erase-buffer)
      (setq-local cursor-type nil
                  line-spacing (or (bound-and-true-p corfu-x-row-spacing) 4))
      (pcase-dolist (`(,icon ,face ,text) entries)
        (unless (bobp) (insert (propertize "\n" 'line-spacing 8)))
        (let ((start (point))
              (fill-column columns)
              (fill-prefix "    "))
          (insert fill-prefix (string-join (split-string text) " "))
          (fill-region start (point-max))
          (goto-char start)
          (delete-char 4)
          (insert " " (nerd-icons-octicon (concat "nf-oct-" icon) :face face :height 0.9) "  ")
          (goto-char (point-max))))
      (goto-char (point-min))
      (while (not (eobp))
        (end-of-line)
        (insert "  ")
        (forward-line 1))
      (goto-char (point-min)))
    (pretty-menu--show-frame buffer xy #'pretty-tooltip--position)))

(defun pretty-tooltip-hide ()
  "Dismiss the diagnostic tooltip."
  (when (get-buffer pretty-tooltip--buffer)
    (posframe-hide pretty-tooltip--buffer)))

(defun pretty-menu--popup (event items title)
  "Display ITEMS at EVENT with optional TITLE and return the chosen item."
  ;; Native mouse-face and help-echo processing happens before read-event.
  ;; Suppress it for the entire lifetime of the popup, including cleanup.
  (let* ((pretty-menu-active t)
         (mouse-highlight nil)
         (show-help-function nil)
         (mouse-autoselect-window nil)
         (xy (pretty-menu--frame-xy (event-start event)))
         (buffer (pretty-menu--render items title)))
    (run-hooks 'pretty-menu-open-hook)
    (unwind-protect
        (progn
          (pretty-menu--show-frame buffer xy #'pretty-menu--position)
          (pretty-menu--read buffer items))
      (posframe-hide buffer))))

(defun pretty-menu-show (event items &optional title)
  "Show ITEMS at mouse EVENT and invoke the selected action after dismissal.
Each item is (LABEL COMMAND OCTICON KEY), where KEY is a character.
COMMAND may also be a zero-argument function.  TITLE is an optional heading."
  (let ((choice (if (and (display-graphic-p) (posframe-workable-p))
                    (pretty-menu--popup event items title)
                  (assoc (completing-read (if title (concat title ": ") "Action: ")
                                          items nil t) items))))
    (when-let* ((action (cadr choice)))
      (if (commandp action) (call-interactively action) (funcall action)))))

(provide 'pretty-menu)
;;; pretty-menu.el ends here

;;; window-x.el --- Editor window selection -*- lexical-binding: t; -*-

(defun window-x-editor-p (window)
  "Return non-nil if WINDOW is suitable for opening an editor buffer.
Exclude panels and tool buffers, but allow files and *scratch*."
  (and (window-live-p window)
       (not (window-minibuffer-p window))
       (not (window-dedicated-p window))
       (not (window-parameter window 'window-side))
       (not (window-no-other-p window))
       (with-current-buffer (window-buffer window)
         (and (not (derived-mode-p 'treemacs-mode))
              (or buffer-file-name
                  (equal (buffer-name) "*scratch*")
                  (not (string-match-p "\\`[ *]" (buffer-name))))))))

(defun window-x-last-editor (&optional frame)
  "Return the most recently used editor window on FRAME, or nil.
FRAME defaults to the selected frame."
  (let (best)
    (dolist (window (window-list frame 'no-minibuffer) best)
      (when (and (window-x-editor-p window)
                 (or (not best) (> (window-use-time window) (window-use-time best))))
        (setq best window)))))

(provide 'window-x)
;;; window-x.el ends here

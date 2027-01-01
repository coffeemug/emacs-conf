;;; modifier-keys.el --- Poll physical modifier keys -*- lexical-binding: t; -*-

;; The native module replaces these definitions when it loads.  Keep
;; existing native bindings intact if this file is evaluated again.
(unless (fboundp 'meta-down-p)
  (defun meta-down-p ()
    "Return nil when native Meta key polling is unavailable."
    nil))

(unless (fboundp 'ctrl-down-p)
  (defun ctrl-down-p ()
    "Return nil when native Control key polling is unavailable."
    nil))

(defun modifier-keys--build (source output)
  "Compile SOURCE and replace OUTPUT only after a successful build."
  (let* ((include (expand-file-name "../Resources/include" invocation-directory))
         (tmp (make-temp-file (concat output "-") nil module-file-suffix)))
    (unwind-protect
        (with-temp-buffer
          (unless (equal 0 (call-process "clang" nil t nil "-dynamiclib" "-O2"
                                         "-I" include "-framework" "CoreGraphics"
                                         source "-o" tmp))
            (error "Cannot build modifier-keys: %s" (buffer-string)))
          (rename-file tmp output t))
      (when (file-exists-p tmp) (delete-file tmp)))))

(defun modifier-keys--load ()
  (let* ((source (expand-file-name "modifier-keys.c"
                                   (file-name-directory (or load-file-name buffer-file-name))))
         (cache (locate-user-emacs-file "modifier-keys/"))
         (output (expand-file-name (concat system-configuration module-file-suffix) cache)))
    (make-directory cache t)
    (when (or (not (file-exists-p output)) (file-newer-than-file-p source output))
      (modifier-keys--build source output))
    (module-load output)))

(when (and (eq system-type 'darwin) (fboundp 'module-load) module-file-suffix)
  (condition-case err
      (modifier-keys--load)
    (error (display-warning 'modifier-keys (error-message-string err)))))

(provide 'modifier-keys)
;;; modifier-keys.el ends here

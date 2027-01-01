;;; modifier-keys.el --- Poll physical modifier keys -*- lexical-binding: t; -*-

(require 'seq)

(unless (fboundp 'modifier-keys-pressed)
  (defun modifier-keys-pressed ()
    "Return nil when native modifier polling is unavailable."
    nil))

(defun modifier-keys--build (source output)
  "Compile SOURCE and replace OUTPUT only after a successful build."
  (let* ((mac (eq system-type 'darwin))
         (flags (if mac
                    (list "-dynamiclib" "-I"
                          (expand-file-name "../Resources/include" invocation-directory)
                          "-framework" "CoreGraphics")
                  (with-temp-buffer
                    (unless (equal 0 (call-process "pkg-config" nil t nil
                                                   "--cflags" "--libs" "gdk-3.0"))
                      (error "Cannot find GDK 3: %s" (buffer-string)))
                    (append '("-shared" "-fPIC") (split-string (buffer-string))))))
         (tmp (make-temp-file (concat output "-") nil module-file-suffix)))
    (unwind-protect
        (with-temp-buffer
          (unless (equal 0 (apply #'call-process (if mac "clang" "cc") nil t nil
                                  "-O2" source "-o" tmp flags))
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

(when (and (memq system-type '(darwin gnu/linux))
           (fboundp 'module-load) module-file-suffix)
  (condition-case err
      (modifier-keys--load)
    (error (display-warning 'modifier-keys (error-message-string err)))))

(defun modifier-keys--meta-p (key)
  "Return non-nil if Emacs maps platform modifier KEY to Meta."
  (pcase key
    ('command (or (not (boundp 'mac-command-modifier))
                  (eq mac-command-modifier 'meta)))
    ('option (or (not (boundp 'mac-option-modifier))
                 (eq mac-option-modifier 'meta)))
    ('super (eq (bound-and-true-p x-super-keysym) 'meta))
    ('hyper (eq (bound-and-true-p x-hyper-keysym) 'meta))
    ('control (if (eq system-type 'darwin)
                  (eq (bound-and-true-p mac-control-modifier) 'meta)
                (eq (bound-and-true-p x-ctrl-keysym) 'meta)))
    ;; On standard Linux layouts Alt supplies Emacs's Meta modifier.
    ('alt (eq (or (bound-and-true-p x-alt-keysym)
                  (bound-and-true-p x-meta-keysym) 'meta) 'meta))
    ('meta (eq (or (bound-and-true-p x-meta-keysym) 'meta) 'meta))))

(defun meta-down-p ()
  "Return t if a key currently mapped to Meta is held."
  (seq-some #'modifier-keys--meta-p (modifier-keys-pressed)))

(defun ctrl-down-p ()
  "Return t if the physical Control key is held."
  (and (memq 'control (modifier-keys-pressed)) t))

(provide 'modifier-keys)
;;; modifier-keys.el ends here

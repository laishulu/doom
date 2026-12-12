;;; config.el -*- lexical-binding: t; -*-
;;(toggle-debug-on-error)
(load! "encoding")
(load! "ui")
(load! "fonts")
(load! "mouse")
(load! "edit")
(load! "tree")
(load! "evil")
(load! "note")
(load! "languages/init")
(load! "ai")

;; Doom sets `custom-file' but never loads it.
(when (and (bound-and-true-p custom-file)
           (stringp custom-file)
           (file-exists-p custom-file))
  (load custom-file 'noerror))

(defun ke ()
  "kill-emacs"
  (interactive)
  (kill-emacs))

;; Host-specific overrides (not versioned).
(when (file-exists-p "~/.site/init.el")
  (condition-case err
      (load-file "~/.site/init.el")
    (error (message "~/.site/init.el failed to load: %S" err))))

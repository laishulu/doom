;;; tree.el -*- lexical-binding: t; -*-
(map! :leader
      (:prefix "t"
        :desc "tree"            :nv "t" #'treemacs))

(after! treemacs
  (add-to-list 'treemacs-pre-file-insert-predicates
               #'treemacs-is-file-git-ignored?)
  (setq treemacs-width 30)

  ;; Allow dotfiles at the top level so our custom predicate can filter them
  (setq treemacs-show-hidden-files t)

  (defvar my/treemacs-git-tracked-cache (make-hash-table :test #'equal)
    "Cache for `my/treemacs-git-tracked-p': FILE -> (TRACKED . TIME).")

  (defvar my/treemacs-git-tracked-ttl 10
    "Seconds a cached `my/treemacs-git-tracked-p' result stays valid.")

  (defun my/treemacs-git-tracked-p (file)
    "Return non-nil if FILE is tracked or staged in its git repository.

Results are cached for `my/treemacs-git-tracked-ttl' seconds."
    (let* ((file (expand-file-name file))
           (now (float-time))
           (cached (gethash file my/treemacs-git-tracked-cache))
           (default-directory (file-name-directory file)))
      (if (and cached (< (- now (cdr cached)) my/treemacs-git-tracked-ttl))
          (car cached)
        (let ((tracked
               (and (executable-find "git")
                    (locate-dominating-file default-directory ".git")
                    ;; --error-unmatch exits 0 only when tracked/staged.
                    (ignore-errors
                      (zerop (process-file "git" nil nil nil
                                           "ls-files" "--error-unmatch"
                                           (file-relative-name file)))))))
          (puthash file (cons tracked now) my/treemacs-git-tracked-cache)
          tracked))))

  ;; Custom filter predicate:
  ;; Returning non-nil hides the file; returning nil displays it.
  (add-to-list 'treemacs-ignored-file-predicates
               (lambda (file _)
                 (let ((name (file-name-nondirectory file)))
                   (cond
                    ;; Always hide the internal .git directory
                    ((string= name ".git") t)
                    ;; For dotfiles/directories: hide if untracked, show if tracked/staged
                    ((string-prefix-p "." name)
                     (not (my/treemacs-git-tracked-p file)))
                    ;; Keep standard (non-dot) files visible
                    (t nil))))))

(after! doom-themes
  (unless (display-graphic-p)
    (remove-hook 'doom-load-theme-hook #'doom-themes-treemacs-config)))

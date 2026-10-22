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

  ;; Check whether FILE (or any file inside it) is staged or tracked by git
  (defun my/treemacs-git-tracked-p (file)
    "Return non-nil if FILE is tracked or staged (git add) in the repository."
    (let ((default-directory (file-name-directory (expand-file-name file))))
      (when (locate-dominating-file default-directory ".git")
        (let* ((rel-name (file-relative-name file))
               ;; git ls-files --error-unmatch returns 0 if tracked/staged, non-zero otherwise
               (exit-code (call-process "git" nil nil nil
                                        "ls-files" "--error-unmatch" rel-name)))
          (= exit-code 0)))))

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

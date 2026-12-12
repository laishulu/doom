;;; ui.el -*- lexical-binding: t; -*-
;; maximize frame
(add-to-list 'initial-frame-alist '(fullscreen . maximized))
;; bring frame to front
(add-hook 'emacs-startup-hook
          (lambda ()
            (when (display-graphic-p)
              (let ((frame (selected-frame)))
                (select-frame-set-input-focus frame)))))
;; soft wrap
;; minor modes with no argument toggle; always pass 1/-1 explicitly
(global-visual-line-mode 1)
(blink-cursor-mode 1)
(global-term-cursor-mode 1)
(setq-default fill-column 80)
(global-display-fill-column-indicator-mode 1)
;; hard-wrap prose (yaml-mode opts out below)
(add-hook! 'text-mode-hook (auto-fill-mode 1))
(add-hook! 'yaml-mode-hook (auto-fill-mode -1))

(setq doom-theme 'doom-one)

(set-display-table-slot standard-display-table
                        'vertical-border
                        (make-glyph-code ?│))

;; highlight-indent-guides
(setq highlight-indent-guides-suppress-auto-error t)

(map! :g "C-M-s-h" #'evil-window-left
      :g "C-M-s-j" #'evil-window-down
      :g "C-M-s-k" #'evil-window-up
      :g "C-M-s-l" #'evil-window-right)

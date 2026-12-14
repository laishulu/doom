;;; edit.el -*- lexical-binding: t; -*-

;;
;;; Indentation: two spaces, never tabs
;;
;; These are only defaults. Doom derives `tab-width' from each mode's own indent
;; variable (`doom-set-indent', on `change-major-mode-after-body-hook'), and
;; several modes set that variable -- or `tab-width' itself -- from their own
;; defaults, which `setq-default' cannot reach. `+edit-indent-2-spaces-h' is
;; enforced from mode hooks, which run after both, so it is what actually wins.
(setq-default indent-tabs-mode nil
              tab-width 2
              standard-indent 2
              c-basic-offset 2
              ;; Evil's default is 4; Doom re-derives it per buffer, except in
              ;; the modes `doom-set-indent' skips (org, special-mode).
              evil-shift-width 2)

(defvar +edit-indent-width 2
  "Indent width enforced by `+edit-indent-2-spaces-h'.")

(defvar +edit-indent-vars
  '(evil-shift-width              ; Doom keeps it in sync with `tab-width'
    python-indent-offset
    sh-basic-offset
    sh-indentation
    js-indent-level               ; `json-mode' is derived from `js-mode'
    json-ts-mode-indent-offset
    rust-indent-offset
    rust-ts-mode-indent-offset
    haskell-indent-offset         ; haskell-indent-mode
    haskell-indentation-layout-offset
    haskell-indentation-starter-offset
    haskell-indentation-left-offset
    haskell-indentation-ifte-offset
    haskell-indentation-where-pre-offset
    haskell-indentation-where-post-offset
    c-basic-offset
    markdown-list-indent-width)
  "Indent variables forced to `+edit-indent-width' in the modes listed below.")

(defun +edit-indent-2-spaces-h ()
  "Force 2-space, tab-free indentation in the current buffer."
  (setq-local indent-tabs-mode nil
              tab-width +edit-indent-width
              standard-indent +edit-indent-width)
  (dolist (var +edit-indent-vars)
    (when (boundp var)
      (set (make-local-variable var) +edit-indent-width))))

;; Opt-in modes only: `makefile-*-mode' needs tabs for recipes, and org/elisp
;; want `tab-width' 8 for alignment (neither inserts tabs, so both are fine).
(dolist (hook '(python-mode-hook python-ts-mode-hook
                sh-mode-hook bash-ts-mode-hook
                c-mode-hook c++-mode-hook c-ts-mode-hook c++-ts-mode-hook
                objc-mode-hook
                js-mode-hook js-json-mode-hook json-mode-hook jsonc-mode-hook
                json-ts-mode-hook
                rust-mode-hook rustic-mode-hook rust-ts-mode-hook
                haskell-mode-hook haskell-ts-mode-hook
                nix-mode-hook nix-ts-mode-hook
                yaml-mode-hook yaml-ts-mode-hook
                markdown-mode-hook gfm-mode-hook markdown-ts-mode-hook))
  (add-hook hook #'+edit-indent-2-spaces-h 'append))

;; Formatters undo the 2-space policy unless told otherwise: shfmt emits tabs,
;; rustfmt 4-space indents, and ruff/black 4-space indents. clang-format and
;; prettier already follow `c-basic-offset'/`js-indent-level' through Doom's
;; format module; the rest are pinned below.
(after! apheleia
  (setf (alist-get 'shfmt apheleia-formatters)
        '("shfmt" "-i" "2" "-filename" filepath "-"))
  (setf (alist-get 'rustfmt apheleia-formatters)
        '("rustfmt" "--quiet" "--emit" "stdout" "--config" "tab_spaces=2"))

  ;; Ruff's `indent-width' (unlike black's) is configurable, and unlike a
  ;; project `[tool.ruff] indent-width' this reaches every project. It is a
  ;; top-level option, so `--config indent-width=2' is enough. Elements of the
  ;; command are forms: Apheleia evaluates them in the buffer being formatted.
  (setf (alist-get 'ruff apheleia-formatters)
        '("ruff" "format" "--silent"
          (apheleia-formatters-fill-column "--line-length")
          "--config" (format "indent-width=%d" +edit-indent-width)
          "--stdin-filename" filepath "-"))
  (dolist (mode '(python-mode python-ts-mode python-base-mode))
    (add-to-list 'apheleia-mode-alist (cons mode 'ruff))))

;; ws-butler would eat markdown's trailing two-space hard line breaks
(after! ws-butler
  (add-hook! 'markdown-mode-hook (ws-butler-mode -1)))

;; disable META key sequence of interpreting ESC to META
(global-set-key [escape] 'keyboard-escape-quit)

(setq confirm-kill-processes nil)

(use-package! sis
  :after (evil)
  :config
  (sis-ism-lazyman-config "1" "2" 'fcitx5)
  (sis-global-respect-mode t)
  (sis-global-inline-mode t)
  (sis-global-context-mode t)
  (sis-global-cursor-color-mode t))

;;
;;; Super (Cmd) clipboard keys
;;
(defun +edit-clipboard-act (fn)
  "Call FN on the region, or on the current line when there is no region."
  (if (use-region-p)
      (funcall fn (region-beginning) (region-end))
    (funcall fn (line-beginning-position) (line-end-position))))

(defun +edit-clipboard-copy ()
  "Copy the region, or the current line, to the clipboard."
  (interactive)
  (+edit-clipboard-act #'clipboard-kill-ring-save))

(defun +edit-clipboard-cut ()
  "Cut the region, or the current line, to the clipboard."
  (interactive)
  (+edit-clipboard-act #'clipboard-kill-region))

(map! :g "s-c" #'+edit-clipboard-copy
      :g "s-v" #'clipboard-yank
      :g "s-x" #'+edit-clipboard-cut
      :g "s-a" #'mark-whole-buffer)

;;
;;; Super (Cmd) undo/redo keys
;;
;; The desktop passes Super+Z / Super+Shift+Z through as real s-z / s-Z events
;; (it does not inject Ctrl+Z here), so these bindings are what make the keys
;; work; use the same undo-fu commands Doom's own undo/redo keys use.
(map! :g "s-z" #'undo-fu-only-undo
      :g "s-Z" #'undo-fu-only-redo)

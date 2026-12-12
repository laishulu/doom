;;; haskell.el -*- lexical-binding: t; -*-
(after! lsp-haskell
  ;; ormolu, https://github.com/tweag/ormolu
  (setq lsp-haskell-formatting-provider "ormolu"))

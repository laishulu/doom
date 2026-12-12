#!/usr/bin/env bash
set -euo pipefail

if [[ $(uname) == 'Darwin' ]]; then
  brew tap d12frosted/emacs-plus
  brew install emacs-plus
  brew tap laishulu/homebrew
  brew install macism
  # required dependencies
  brew install git ripgrep
  # optional dependencies
  brew install coreutils fd
  # Installs clang
  xcode-select --install
  # needed by vterm of emacs
  brew install cmake libvterm
  brew install editorconfig gnu-indent global
fi

# Back up existing configs instead of deleting them, and don't prompt: this
# script may be piped into bash, where stdin is the script itself.
stamp=$(date +%Y%m%d%H%M%S)
for dir in ~/.config/doom ~/.config/emacs; do
  if [[ -e $dir ]]; then
    echo "backing up $dir -> $dir.bak.$stamp"
    mv "$dir" "$dir.bak.$stamp"
  fi
done

mkdir -p ~/.config
git clone --depth 1 https://github.com/doomemacs/doomemacs ~/.config/emacs
git clone https://github.com/laishulu/doom.git ~/.config/doom
~/.config/emacs/bin/doom install

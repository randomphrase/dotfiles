#!/bin/sh
# Run by the devcontainer CLI in each new dev container (--dotfiles-repository).
set -e
cd "$(dirname "$0")"
ln -sf "$PWD/zshrc" ~/.zshrc
ln -sf "$PWD/zshenv" ~/.zshenv
sudo chsh -s /usr/bin/zsh "$(id -un)"
uv tool install basedpyright

#!/bin/bash

set -euo pipefail

brew install tmux wget htop watchman coreutils p7zip tree ncdu ripgrep cmake

# ---------- Build emacs on an ARM Mac from source
# Note: if building for emacs 29 need to brew install jansson, but not for 30 and newer
# Note: the emacs binary built here links libtree-sitter.<major>.<minor>.dylib by
# soname, so a brew upgrade that moves tree-sitter to a new minor version leaves
# emacs unable to start until it is rebuilt. See macos.org for the rebuild.
brew install gcc libgccjit make gnutls texinfo autoconf pkg-config tree-sitter tree-sitter-cli

brew install ispell

# Emacs markdown-mode uses this to preview markdown
brew install pandoc

brew install uv

# Codex CLI
brew install --cask codex

brew install shellcheck

# YAML language server
brew install yaml-language-server

# TypeScript language server. Claude Code's typescript-lsp plugin needs this
# binary on PATH and does not install it; without it the plugin loads with an
# "Executable not found in $PATH" error and Claude falls back to grep for
# finding definitions and references.
brew install typescript-language-server

# Structural search over a tree-sitter AST. scripts/diff-symbols.sh in the
# skills repo requires it, and it is used by hand for review questions grep is bad at, such as
# "does this shape already exist elsewhere" -- see todo.org there.
brew install ast-grep

brew install awscli

brew install curl git

# Rust
brew install rust-analyzer

# Runtime version manager; Dotfiles/zshrc activates it when it is present
brew install mise

# Used by the Emacs notifications setup (Dotfiles/emacs.d/init.el)
brew install terminal-notifier

# Used by the Claude Code status line (Dotfiles/claude/scripts/status-line.sh)
brew install jq

# Used by bin/wtf-llm-summarize and bin/wtf-llm-mindmap
brew install ollama

# Hugging Face Hub CLI, for pulling models and datasets. The binary is `hf`;
# `huggingface-cli` is the old name and is not installed.
brew install hf

# Tools the global claude CLAUDE.md advertises as available
brew install imagemagick

# Not advertised to Claude, but depended on anyway, so do not prune these along
# with that list: Dotfiles/claude/settings.json allowlists `node --check` and
# `gh pr merge`, Dotfiles/emacs.d/user-lisp/wtf-github.el shells out to gh, and
# the wtf-demo-video skill renders with node.
brew install node gh

# Encodes rendered frames to video for the wtf-demo-video and wtf-film skills
brew install ffmpeg

# Pictures for the wtf-ui-design skill: svgo shrinks SVGs, blender renders from scripts.
# The wtf-film skill makes whole films with blender.
brew install svgo
if [ ! -d /Applications/Blender.app ]; then
    brew install --cask blender
fi

# Docker Desktop (provides the docker CLI). Guarded so re-running the script
# doesn't fail on a machine where Docker.app was installed manually.
if [ ! -d /Applications/Docker.app ]; then
    brew install --cask docker
fi

# Docker Sandboxes CLI; independent of Docker Desktop. Homebrew refuses to load
# formulae from a third-party tap until it is trusted. Run `sbx login` afterwards.
brew trust docker/tap
brew install docker/tap/sbx

# Stop macOS popping its input-source bubble beside the cursor. With a second
# input source enabled it fires whenever the cursor jumps, which a redrawing TUI
# like Claude Code does constantly. Takes effect after logging out and back in.
defaults write kCFPreferencesAnyApplication TSMLanguageIndicatorEnabled 0

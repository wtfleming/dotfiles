#!/bin/bash

set -euo pipefail

# Homebrew. ~/.zprofile isn't in this repo, so put brew on PATH for new shells here.
if [ ! -x /opt/homebrew/bin/brew ]; then
    installer="$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
    /bin/bash -c "$installer"
fi
if ! grep -qs '^[^#]*brew shellenv' "$HOME/.zprofile"; then
    # shellcheck disable=SC2016  # written literally, for the new shell to expand
    printf '\n%s\n' 'eval "$(/opt/homebrew/bin/brew shellenv)"' >> "$HOME/.zprofile"
fi
eval "$(/opt/homebrew/bin/brew shellenv)"
# Otherwise brew stops for a y/n at every install that brings in dependencies
export HOMEBREW_NO_ASK=1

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

# org-roam-graph (C-c n g in emacs) draws with its dot command
brew install graphviz

brew install uv

# Claude Code, by the native installer because that one updates itself. Both checks are
# needed: ~/.local/bin is only on PATH once zshrc is synced, and brew or npm put it elsewhere.
if [ ! -x "$HOME/.local/bin/claude" ] && ! command -v claude >/dev/null; then
    curl -fsSL https://claude.ai/install.sh | bash
fi

# Claude Code skills. The repo is private, so this needs the GitHub SSH key that macos.org
# describes.
if [ ! -d "$HOME/src/skills" ]; then
    git clone git@github.com:wtfleming/skills.git "$HOME/src/skills"
fi
# Only when not deployed yet, so a re-run can't deploy work in progress. commands is the
# last directory the sync makes, so a sync that failed before it is retried.
if [ ! -d "$HOME/.claude/commands" ]; then
    "$HOME/src/skills/sync-skills.sh"
fi

# Codex CLI
brew install --cask codex

brew install shellcheck

# Scans commits for credentials before they are pushed
brew install gitleaks

# YAML language server
brew install yaml-language-server

# TypeScript language server. Claude Code's typescript-lsp plugin needs this
# binary on PATH and does not install it; without it the plugin loads with an
# "Executable not found in $PATH" error and Claude falls back to grep for
# finding definitions and references.
brew install typescript-language-server

# Terraform language server, started by terraform-mode in Dotfiles/emacs.d/init.el
brew install terraform-ls

# Structural search over a tree-sitter AST. scripts/diff-symbols.sh in the
# skills repo requires it, and it is used by hand for review questions grep is bad at, such as
# "does this shape already exist elsewhere" -- see todo.org there.
brew install ast-grep

brew install awscli

brew install curl git

# Its filter settings are in Dotfiles/gitconfig, because the sync overwrites the
# ~/.gitconfig that `git lfs install` would write them to.
brew install git-lfs

# Rust. Dotfiles/zshrc already puts ~/.cargo/bin on PATH, so rustup needn't.
if [ ! -x "$HOME/.cargo/bin/rustup" ]; then
    curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- -y --no-modify-path
fi
# rust-analyzer comes from rustup so that it matches the compiler. Components are
# per toolchain: a project pinned to another one needs them added there too.
"$HOME/.cargo/bin/rustup" component add rust-analyzer rust-src

# Runtime version manager; Dotfiles/zshrc activates it when it is present
brew install mise

# Used by the Emacs notifications setup (Dotfiles/emacs.d/init.el)
brew install terminal-notifier

# Used by the Claude Code status line (Dotfiles/claude/scripts/status-line.sh)
brew install jq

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

# Fonts Dotfiles/emacs.d/init.el uses. Guarded because brew won't overwrite a font
# that was installed by hand.
if ! compgen -G "$HOME/Library/Fonts/FiraCode-*" >/dev/null; then
    brew install --cask font-fira-code
fi
if ! compgen -G "$HOME/Library/Fonts/FiraGO-*" >/dev/null; then
    brew install --cask font-firago
fi

# Stop macOS popping its input-source bubble beside the cursor. With a second
# input source enabled it fires whenever the cursor jumps, which a redrawing TUI
# like Claude Code does constantly. Takes effect after logging out and back in.
defaults write kCFPreferencesAnyApplication TSMLanguageIndicatorEnabled 0

# Turn off the shortcuts that collide with emacs. macos.org says where each one is in
# System Settings.
#   32, 33: Mission Control, application windows (C-up, C-down)
#   79, 81: move left / right a space (C-left, C-right)
#   118: switch to desktop 1 (C-1)
#   60, 61: select the previous / next input source (C-SPC, C-M-SPC)
#   164: start dictation (Control twice)
for id in 32 33 79 81 118 60 61 164; do
    defaults write com.apple.symbolichotkeys AppleSymbolicHotKeys -dict-add "$id" \
        '<dict><key>enabled</key><false/></dict>'
done
# Without this the shortcuts stay on until the next login.
/System/Library/PrivateFrameworks/SystemAdministration.framework/Resources/activateSettings -u ||
    echo "Log out and back in to turn off the macOS shortcuts that collide with emacs."

# These two are last because both ask for a password, and sudo gives up if nobody answers.

# Docker Desktop (provides the docker CLI). Guarded so re-running the script
# doesn't fail on a machine where Docker.app was installed manually.
if [ ! -d /Applications/Docker.app ]; then
    brew install --cask docker
fi

# For exporting LaTeX from emacs. Several GB.
brew install --cask mactex

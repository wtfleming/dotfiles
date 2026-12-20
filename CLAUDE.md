# CLAUDE.md

Guidance for Claude Code when working in this repository.

## What this repo is

Personal dotfiles for macOS (with some Linux/Raspbian/Ubuntu setup notes). The
canonical copies of config files live under `Dotfiles/` and a few helper scripts
live under `bin/`. They are deployed to the home directory by `sync-dotfiles.sh`.

## How deployment works

`sync-dotfiles.sh` **copies** (not symlinks) files from `~/src/dotfiles` into the
home directory. Key consequences to keep in mind:

- The repo is the source of truth. Edits made to deployed files in `$HOME` do **not**
  flow back — change the file under `Dotfiles/` and re-run the sync.
- **A new file usually needs a matching copy step in `sync-dotfiles.sh`**, or it is
  never deployed — but *which* step, or whether one is needed at all, depends on how its
  directory is copied. Two patterns are in use:
  - **Copied by name** — `Dotfiles/gitconfig`, `Dotfiles/claude/settings.json`, most of
    `emacs.d/`. Add a line, and write it as `run cp ...`, not bare `cp`: `run` echoes the
    command so the sync's output accounts for every file. A bare `cp` still copies, it
    just goes unreported.
  - **Copied by glob** — `bin/*` and `emacs.d/user-lisp/*.el`. A new *file* there needs
    no edit. A new *directory* is where the two diverge. `bin/*` matches one, and `cp`
    without `-r` exits 1 on a directory operand, so `set -e` stops the sync there and
    nothing below it is copied — the `~/.claude` files included. `user-lisp/*.el` matches only a
    directory whose own name ends `.el`, so an ordinary subdirectory there is skipped
    without a word instead. The abort itself is not silent — `cp` prints its own error
    and an `EXIT` trap names the step it stopped at — but neither tells you which of the
    later steps still need running.
- **Deleting or renaming a file here does not remove the deployed copy** — `cp` only
  ever adds. Delete it from `$HOME` by hand as well, in the same change. Skipping that
  leaves a file nothing in the repo accounts for, which later reads as untracked local
  cruft and gets "restored", silently reversing the deletion.
- **Claude Code skills, commands, agents and their reference files are in `~/src/skills`**,
  deployed by that repo's `sync-skills.sh`. Both repos copy into `~/.claude/scripts/`, so
  don't make the sync clear it. `CLAUDE.global.md` names
  `~/.claude/reference/code-review-checklist.md`, which comes from there, and nothing
  checks that it still exists. Tools the skills need are still installed by
  `install-dependencies-macos.sh` here.
- `Dotfiles/emacs.d/my-customized.el` is intended to hold machine-local emacs changes;
  sync only `touch`es it so it stays empty in git.
- `Dotfiles/claude/CLAUDE.global.md` is deployed to `~/.claude/CLAUDE.md` — it is the
  global memory file, not documentation for this repo.
  - Its "command line tools available" list and the `brew install` lines in
    `install-dependencies-macos.sh` are a pair, and nothing checks one against the
    other. The list is deliberately **not** a mirror of the script: it carries only
    tools Claude would otherwise fail to discover or would invoke under the wrong
    name, so installing something new rarely earns a list entry — but removing or
    renaming a listed tool must prune the list in the same change, or Claude is
    told to reach for a binary that isn't there.
- `old-scripts/` is archived and deliberately **not** deployed.

## Workflow

- Work on a branch and open a PR to `main`; don't commit to `main` directly.
  Automated code review runs only on PRs, so a direct push gets no review. (The
  `lint` workflow runs either way — on every PR, and on pushes to `main`.)
- **When you act on a review comment, reply to it on the PR saying what you did,
  and resolve the thread.** A pushed fix with no reply leaves the reviewer — and
  anyone reading the PR later — to diff the branch and guess which comment it
  answered. Reply on the comment thread itself, not as a new top-level comment.
  - Verify a finding before acting on it; automated reviewers are wrong often
    enough that "it was reported" is not a reason to change code. Say in the
    reply how it was verified, not just that it was fixed.
  - Declining is a legitimate outcome. Reply with the reason and leave it at
    that — don't manage the thread's resolved state afterwards, and don't reopen
    a thread something else resolved. CodeRabbit resolves one when it accepts the
    reply, which is a verdict worth having rather than one to overrule.
  - Replies are public on this repo. Say what changed and why; don't paste
    internal reasoning, paths outside the repo, or machine-specific output.

## Conventions

- Shell scripts target bash/zsh on macOS. Keep them `shellcheck`-clean — CI runs
  the same set on every push, with the shellcheck version pinned in `lint.yml`:
  `shellcheck sync-dotfiles.sh install-dependencies-macos.sh bin/* Dotfiles/claude/scripts/*.sh`
- CI also fails on a character a reviewer cannot see in `CLAUDE.md` or the global memory
  file.
- Prefer POSIX-compatible test syntax (`[ "$x" = "$y" ]`, not `==`) in `sh` scripts.
- Don't hardcode secrets or work-specific identity. Personal identity lives in
  `Dotfiles/gitconfig`, which ends with an `includeIf "gitdir:~/src/work/"` pointing
  at `~/.gitconfig-work`. That file is **not** in this repo and must never be added
  to it — it is the one place a work email is allowed to live. Work repos checked
  out under `~/src/work/` pick it up; everything else, this repo included, keeps the
  personal identity, so a commit here stays personal even on a work machine. Git
  ignores the include silently when the file is absent, so personal machines need
  nothing. The `~/src/work/` prefix is the convention the config keys on — a work
  checkout outside it silently gets the personal identity instead.
- This is a **public** repo — don't commit credentials, tokens, internal hostnames,
  or work email addresses.

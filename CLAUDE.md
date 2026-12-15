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
  directory is copied. Three patterns are in use:
  - **Copied by name** — `Dotfiles/gitconfig`, `Dotfiles/claude/settings.json`, most of
    `emacs.d/`. Add a line, and write it as `run cp ...`, not bare `cp`: `run` echoes the
    command so the sync's output accounts for every file. A bare `cp` still copies, it
    just goes unreported.
  - **Copied by glob** — `bin/*` and `emacs.d/user-lisp/*.el`. A new *file* there needs
    no edit. A new *directory* is where the two diverge. `bin/*` matches one, and `cp`
    without `-r` exits 1 on a directory operand, so `set -e` stops the sync there and
    nothing below it is copied — `~/.claude` included. `user-lisp/*.el` matches only a
    directory whose own name ends `.el`, so an ordinary subdirectory there is skipped
    without a word instead. The abort itself is not silent — `cp` prints its own error
    and an `EXIT` trap names the step it stopped at — but neither tells you which of the
    later steps still need running.
  - **Swept whole** — `skills/`, `scripts/`, `reference/`, `agents/` and `commands/`
    under `Dotfiles/claude/`, each copied as `cp -R .../X/. ~/.claude/X/`.
    New files *and* whole new subdirectories deploy with no change to the sync, so
    adding a skill, agent or command needs nothing here.
- **Deleting or renaming a file here does not remove the deployed copy** — `cp` only
  ever adds. Delete it from `$HOME` by hand as well, in the same change. Skipping that
  leaves a file nothing in the repo accounts for, which later reads as untracked local
  cruft and gets "restored", silently reversing the deletion. For a rename it is worse:
  both names stay live, and for `agents/`, `commands/` and `skills/` both stay
  registered.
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
- `Dotfiles/claude/tests/` holds checks that run against the repo copy of a script.
  It is deliberately **not** deployed — nothing in `~/.claude` runs them, and a test suite
  in the home directory is cruft. It is therefore also not one of the swept directories
  above; adding a file there needs no sync change *because* nothing syncs it.
- `Dotfiles/claude/evals/` holds benchmarks run by hand, because each run spends model
  tokens. It is not deployed and CI does not run it against a model; CI shellchecks its
  scripts, and a smoke test drives the runner with a stand-in. Its
  fixtures are deliberately vulnerable code, so a finding there is the fixture working.
- `old-scripts/` is archived and deliberately **not** deployed.

## Workflow

- **When the default model changes, compare `wtf-ship-it` with a plain prompt again**, on
  issues whose real fix is already merged. If the answer moves, update the two places that
  say when the skill is worth its cost: its `description` and its row in `SKILLS.md`. Ask
  before the paid runs. Read the patches as well as the test results: in December 2026, on
  three issues with Opus 5.5, both passed and failed the same hidden tests. `wtf-ship-it`
  cost about 4.5 times as much, and fixed bugs in two of the three that the plain prompt
  left in. A version with fewer review agents and rounds, tried on two of them, cost about
  half as much and lost three of the four bugs that review had fixed. That setup is not in
  this repo, because it uses a private repo's code.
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
  `shellcheck sync-dotfiles.sh install-dependencies-macos.sh bin/* Dotfiles/claude/scripts/*.sh Dotfiles/claude/skills/*/scripts/*.sh Dotfiles/claude/tests/*.sh Dotfiles/claude/evals/*/*.sh`
- CI also parses the YAML frontmatter of every `SKILL.md`, agent and command. A header
  that does not parse registers wrong or not at all, and nothing else notices —
  `shellcheck` skips markdown and `jq` only sees `settings.json`. Two further steps check
  what parsing cannot: that each file registers under the `wtf-` name its path promises
  and has a description, and that no instruction file holds a character a reviewer cannot
  see.
- The smoke tests in `Dotfiles/claude/tests/` are the only checks that *execute* anything.
  **No push or PR runs them**, because they are too slow: after changing a script, run its
  test locally. `gh workflow run smoke.yml --ref <branch>` runs them all. Each one is
  there because its script fails in a way no static check reaches.
  `resolve-scope.sh` is almost entirely branching and is the single authority on what every
  review reads, so a wrong answer there is a confident report about the wrong code.
  `baseline-worktree.sh` builds and destroys git worktrees, so its failure modes are a
  guard that does not stop the run and half a pair left registered for the next run to trip
  over. `publish-verify-section.sh` rewrites a public PR description, so its failure mode is
  deleting prose the author wrote, somewhere that notifies watchers and cannot be taken
  back — it lived as a fenced block inside `reference/github-publishing.md` until the
  shellcheck glob and a test could reach it. `fix-snapshot.sh` builds the diff a fix
  round's cold review reads, so its failure mode is a diff that omits a file in silence.
  `diff-symbols.sh` maps a diff to the declarations it touched, so its failure modes are a
  line credited to the wrong symbol and an unparsed file dropped rather than listed.
  `pr-wait.sh` decides when a pushed commit's checks have finished, and when a bot has
  reviewed it or a rerun has started, so its failure modes are settling on the previous
  commit's results and a long wait lost to one failed poll.
  `verify_geometry.py` is the only check on a `wtf-show-me` page's connectors before a
  person looks at it, so its failure mode is a broken connector passing.
  `text-fit.sh` is the only measured check on text in a `wtf-show-me` page, a
  `wtf-demo-video` frame or a `wtf-simulate` panel, so its failure modes are spilled text
  passing and a probe that never ran reading as a pass.
  `check-text-smoke.sh` drives `wtf-demo-video`'s `render.mjs`, whose failure modes are a
  line too short to read left off `--check-text`'s list, an ordinary way of building a
  title put on it, and frames from several browsers put out of order. It also runs `capture.mjs`,
  whose failure mode is a cursor sent to the wrong place. It needs Playwright, named by `PLAYWRIGHT_DIR`.
  `explainer-smoke.sh` drives `wtf-explainer`'s `check.mjs` and its film page, whose failure
  modes are a defect called clean, a film that opens on an empty frame and a frame that
  depends on the one painted before it. It needs `PLAYWRIGHT_DIR` too.
  `simulate-smoke.sh` drives `wtf-simulate`'s template with its own `smoke.mjs`, whose failure
  modes are a write-up that promises a slider will move a number when it does not, and a
  `Math.random()` that moves one when no slider did. It needs `PLAYWRIGHT_DIR` too.
  `procgen-smoke.sh` drives `wtf-procgen`'s kit and its `check.mjs`, whose failure modes are a
  scene called good that breaks on another seed or frame order, feet that slide, and a lookup
  table that names a function the kit does not have. It needs `PLAYWRIGHT_DIR` too.
  `ui-design-smoke.sh` runs three parts of `wtf-ui-design`: its opening-hours recipe, whose failure
  mode is a page that sends someone to a locked door, its map scripts, whose failure modes are a
  walk where nobody may walk and a map drawn from half the data, and its `check.mjs`, whose failure
  modes are a defect called clean, ordinary design reported until nobody reads it, and a page that
  never loaded reading as a pass. It needs `PLAYWRIGHT_DIR` too.
  `film-smoke.sh` runs `wtf-film`'s scripts and the two `wtf-demo-video` scripts it shares, whose
  failure modes are dangerous flashing passed as safe, a sound that lands off its frame, a
  film joined from missing or stale frames, a rehearsal that calls a hidden face or a crash fine, and a
  caption that does not go with the voice. A stand-in plays the voice everywhere, and Blender in CI; where the real one is installed it also renders the starter and
  rehearses four spoilt copies of it. It needs `PLAYWRIGHT_DIR` too, for the drawn films.
  `record-smoke.sh` runs `wtf-record`'s `record.sh` with a stand-in `uvx`, whose failure modes are
  the old code filmed as the fix and a failed recording that looks like a finished one.
  `publish-check.sh` is the last thing between a captured credential and a public PR, so
  its failure modes are a scan that could not run reading as a clean one and a denylist
  line that matches everything or nothing.
  `evals/review-traps/run.sh` produces a number someone will decide on, so its failure
  modes are a case that cannot be built and a score read from the wrong section of a report.
  A new test file here needs a step added to
  `.github/workflows/smoke.yml` — the shellcheck glob picks it up, but nothing runs it
  otherwise.
- Prefer POSIX-compatible test syntax (`[ "$x" = "$y" ]`, not `==`) in `sh` scripts.
- **New agents, commands and skills under `Dotfiles/claude/` take a `wtf-` prefix**,
  in the file name *and* the registered name. These share a namespace with whatever
  the current project defines in its own `.claude/`, and a collision resolves
  silently to one of them rather than erroring. Where the registered name lives
  differs by type:
  - agent — the `name:` frontmatter, which is what `subagent_type` must match
  - command — the file name; there is no `name:` field
  - skill — both the directory name and `name:`
- **Keep `SKILLS.md` up to date.** It is the root catalog of every skill and command, and
  nothing checks it. When you add, rename or remove one, or change what it does, what it is
  for or how it is called, update its row in the same change. Its pictures are in
  `docs/images/`. Replace one when that skill's output no longer looks like it. `SKILLS.md`
  says what each one is for. `Dotfiles/claude/README.md` says how it works and why, so
  don't repeat that in both.
- `reference/` and `scripts/` are reached by explicit path from `CLAUDE.md` and
  `settings.json`, so they share no namespace and are not prefixed.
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

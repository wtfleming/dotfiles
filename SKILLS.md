# Claude Code skills

Every Claude Code skill and slash command in this repo: what it is for, and an example of
how to ask for it. `sync-dotfiles.sh` deploys them to `~/.claude/`, so they work in every
project. [`Dotfiles/claude/README.md`](Dotfiles/claude/README.md) explains how they work and
why they are built that way.

Type the name with a slash (`/wtf-investigate`). Except for `wtf-ship-it`, which runs only
when you name it, you can also ask in plain words. The ones marked *command* live in
`Dotfiles/claude/commands/`, and the rest in `Dotfiles/claude/skills/`. Both are used the
same way.

**Jump to:** [building and shipping](#building-and-shipping) ·
[reviewing](#reviewing) · [checking and debugging](#checking-and-debugging) ·
[writing](#writing) · [designing screens](#designing-screens) ·
[drawing and explaining](#drawing-and-explaining) ·
[learning](#learning)

## How the pull request skills fit together

`wtf-ship-it` runs this whole path by itself. Each step also works alone. None of them
merges: that is always yours.

```mermaid
flowchart LR
    D["wtf-design-review<br>right shape?"] --> R["wtf-code-review<br>any defects?"]
    R --> V["wtf-code-verify<br>does it work?"]
    V --> C["wtf-create-pr<br>open it"]
    C --> B["wtf-babysit-pr<br>wait for CI and bots"]
    B <--> A["wtf-address-review<br>answer comments"]
```

## Building and shipping

| Skill | What it is for | Example |
|---|---|---|
| [`wtf-ship-it`](Dotfiles/claude/skills/wtf-ship-it/SKILL.md) | Takes an issue or a description to a PR that is ready to merge. It agrees a spec with you, then builds, reviews, verifies and opens the PR. Expensive, so keep it for risky work such as concurrency; a plain prompt is enough for an ordinary issue. | `/wtf-ship-it #412` |
| [`wtf-create-pr`](Dotfiles/claude/commands/wtf-create-pr.md) *(command)* | Checks the branch, flags docs that have gone stale, then writes and opens the PR without asking again. | `/wtf-create-pr --draft` |
| [`wtf-babysit-pr`](Dotfiles/claude/skills/wtf-babysit-pr/SKILL.md) | Watches an open PR, fixes CI failures the branch caused and answers reviews until only your decisions are left. | `/wtf-babysit-pr 123 --rounds 2` |
| [`wtf-address-review`](Dotfiles/claude/skills/wtf-address-review/SKILL.md) | Goes through the open review comments once. It checks each one, fixes or declines it, pushes, and replies on the thread. It also points out a mistake that earlier PRs were flagged for too. | "address the review comments on #123" |

## Reviewing

These report and do not change your code.

| Skill | What it is for | Example |
|---|---|---|
| [`wtf-code-review`](Dotfiles/claude/commands/wtf-code-review.md) *(command)* | Finds defects in a change, or in a named area of the code, using reviewers that never saw the conversation that wrote it. `--lite` uses one reviewer. | `/wtf-code-review main --lite` |
| [`wtf-design-review`](Dotfiles/claude/commands/wtf-design-review.md) *(command)* | Asks whether unfinished work is the right shape, while it is still cheap to change. | `/wtf-design-review src/sync` |
| [`wtf-doc-review`](Dotfiles/claude/commands/wtf-doc-review.md) *(command)* | Checks a design doc's claims against the code and production data, then says whether it is ready to approve. | `/wtf-doc-review docs/rfcs/0042-sharded-queue.md` |
| [`wtf-pr-brief`](Dotfiles/claude/commands/wtf-pr-brief.md) *(command)* | Prepares you to review a large PR: what it is for, how it works, and which lines need your eyes. | `/wtf-pr-brief 9123` |
| [`wtf-app-review`](Dotfiles/claude/skills/wtf-app-review/SKILL.md) | Uses and reads a whole app, then saves a ranked file of its real problems. The worst ten at most are tasks, each with a prompt you can hand to an agent. The file is the only thing it writes. | "evaluate this app and tell me what needs fixing" |
| [`wtf-security-audit`](Dotfiles/claude/skills/wtf-security-audit/SKILL.md) | Looks for vulnerabilities in one area of a codebase, and tries to refute each one before reporting it. | "security audit the auth module" |

## Checking and debugging

| Skill | What it is for | Example |
|---|---|---|
| [`wtf-code-verify`](Dotfiles/claude/skills/wtf-code-verify/SKILL.md) | Proves that code works by running it, including the inputs it must refuse. Expensive: it can start services and build a second copy of the repo. Afterwards it offers to save how it started the app as a skill in that project. | "does this actually work?" |
| [`wtf-prod-impact`](Dotfiles/claude/commands/wtf-prod-impact.md) *(command)* | Reads live telemetry to say whether a change would hurt production once deployed, and which queries to watch after the deploy. It only reads production. | `/wtf-prod-impact` |
| [`wtf-investigate`](Dotfiles/claude/skills/wtf-investigate/SKILL.md) | Finds and proves the root cause of a bug, an alert or a regression, and ends with a failing test and what would stop it coming back. It does not fix the bug. | "why is this test flaky?" |
| [`wtf-record`](Dotfiles/claude/skills/wtf-record/SKILL.md) | Films a bug in a web app and then its fix, with the same scripted steps, as a matching before and after. The script can be replayed later. It does not replace a test. | "record the bug and the fix" |

## Writing

| Skill | What it is for | Example |
|---|---|---|
| [`wtf-write`](Dotfiles/claude/skills/wtf-write/SKILL.md) | Writes a whole document: a how-to or runbook, an explainer for engineers and product managers, a comparison, or an article. It asks about missing facts instead of inventing them. It can also build a guide to your writing voice. | "document how billing retries work for the PMs" |
| [`wtf-humanize-text`](Dotfiles/claude/skills/wtf-humanize-text/SKILL.md) | Rewrites existing text so it stops reading as machine written, and keeps every fact. | "humanize this README" |

`wtf-humanize-text` changes this:

> It's not just a faster build tool, it's a new way to think about your pipeline.

to this, when the text around it supports the fact:

> The build tool caches each step, so a rebuild after a small change takes seconds.

## Designing screens

| Skill | What it is for | Example |
|---|---|---|
| [`wtf-ui-design`](Dotfiles/claude/skills/wtf-ui-design/SKILL.md) | A web page or app screen: designed and built from your real facts, redesigned, or critiqued. For a new one it looks at similar sites, settles the tone with you and shows you three different first screens to pick from, then measures the result and has a fresh reviewer name its biggest problem. It also researches how other products solve one control, such as a command menu, and recommends one way. Ask for a 3D page that scrolling moves along, and it builds that too. | "design a landing page for this project" |
| [`wtf-dashboard-design`](Dotfiles/claude/skills/wtf-dashboard-design/SKILL.md) | A whole dashboard screen, designed, built or critiqued. It checks that the numbers agree before it looks at the pixels. | "is this dashboard any good?" |

## Drawing and explaining

| Skill | What it makes | Example |
|---|---|---|
| [`wtf-show-me`](Dotfiles/claude/skills/wtf-show-me/SKILL.md) | The smallest sketch that makes the point: a call tree, a file tree, a diff of either, Mermaid or one HTML page. It can also draw a real object from its parts, or a map of a real place. | "show me how the sync works" |
| [`wtf-explainer`](Dotfiles/claude/skills/wtf-explainer/SKILL.md) | A short animation of one mechanism, as a GIF, a video or stills. It plays where no JavaScript runs. | "a GIF of the retry queue for the README" |
| [`wtf-simulate`](Dotfiles/claude/skills/wtf-simulate/SKILL.md) | An interactive page with a real simulation underneath, a guided tour and sliders that move real numbers. | "build an interactive explainer for TLS" |
| [`wtf-demo-video`](Dotfiles/claude/skills/wtf-demo-video/SKILL.md) | A launch or demo video of a project, made from screenshots of its real interface. | "make a 15-second launch video" |
| [`wtf-film`](Dotfiles/claude/skills/wtf-film/SKILL.md) | A short film in any style: 3D, by scripting Blender, or drawn in 2D as cut paper, newsprint or scratchboard. The score, sound effects and a voiceover with captions are made from code too. It shows you three looks to pick from first. | "a 30-second film in the style of a 90s mecha anime" |
| [`wtf-procgen`](Dotfiles/claude/skills/wtf-procgen/SKILL.md) | A world, a landscape or a creature drawn by code from a seed, with no image files: a live page, a GIF, a video, stills, or code for your game. | "generate a pixel-art island I can reroll" |

### What they look like

`wtf-show-me` answers in plain text when text is enough:

```text
submitForm
  createSession
    persistPrompt
    launchAgent
  navigateToSession
```

`wtf-explainer` makes a film that plays by itself. This is the sample scene it ships with:

![Animated diagram: one page is painted by four browsers at once, and ffmpeg joins the frames into a video](docs/images/wtf-explainer.gif)

`wtf-simulate` makes a place you can explore. This is its reference example, where a van
carries one web request through a town and each building adds its milliseconds:

![Isometric town with a van stopped at the Edge Depot, beside a panel that shows where the request's time goes](docs/images/wtf-simulate.webp)

`wtf-procgen` draws places that don't exist. This is one of the two scenes it ships with,
given four seeds:

![Four different pixel-art islands seen from above, with moving sea, villages, rivers and forests](docs/images/wtf-procgen.webp)

`wtf-film` makes films in 3D, from a Blender script, or drawn. These are frames of the six-second
3D film it ships with:

![Four frames of a cartoon: a small green robot walks across a desert, leaps, and lands on a big red button](docs/images/wtf-film.webp)

And this is one moment of the drawn one, as cut paper, newsprint and scratchboard:

![A man in a small boat lifts the glowing moon out of the sea on his fishing line, drawn three ways](docs/images/wtf-film-drawn.webp)

## Learning

| Skill | What it is for | Example |
|---|---|---|
| [`wtf-quiz-me`](Dotfiles/claude/skills/wtf-quiz-me/SKILL.md) | Quizzes you one question at a time on a PR, a part of the codebase or any topic, and goes deeper depending on your answers. | `/wtf-quiz-me 2022 F1 drivers` |

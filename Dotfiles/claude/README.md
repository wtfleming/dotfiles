Claude Code config
==================

Everything under here is deployed to `~/.claude/` by `sync-dotfiles.sh`, so it
applies in every repo, not just this one. This README is documentation for the
repo and is deliberately not synced.

## Code review

`/wtf-code-review` reviews recent changes in a **fresh context** — a subagent
that never sees the conversation which wrote the code, so it cannot inherit the
author's assumptions about it. Given a subject instead of a revision it reviews
that code as it stands, picks the files itself, and says which ones it picked.

```
/wtf-code-review                     # uncommitted, else the branch, else HEAD
/wtf-code-review HEAD~3              # any ref, branch or path
/wtf-code-review main --lite         # the reviewer, plus dependencies if a manifest changed
/wtf-code-review "db connection"     # a subject, reviewed as it stands
```

Under `--lite` it settles the scope, runs the project's test suite and linter,
reviews the diff against the checklist, and prints findings as Critical, Warning
or Suggestion — then stops. The
reviewer has no `Edit` or `Write`, so a review cannot change anything.

By default it does more: up to nine `wtf-lens` agents in parallel, one per
lens — security, tests, maintainability, resilience, performance, dependencies,
compatibility, observability, ui. There is no correctness lens, because that is the reviewer's
first priority and a lens repeating it almost never found anything alone. Lenses
with no surface are skipped before the spawn and disclosed in the report: most of
them on a prose-only change or one of ten lines or fewer, `dependencies` without a
manifest, `compatibility` without a path that looks like a schema, payload, route,
export or config, `security` without an input boundary or a sink in the diff, `ui` without
an interface file. Every check runs on the scope artifact's file list, its
changed-line count or one pattern over its diff, never a reading of the change, so
none can disagree with what the lenses read — `resolve-scope.sh` makes them and
writes the plan into the manifest as `lenses`, so the command dispatches what it
is handed. Under `--lite` the `dependencies` lens
still runs beside the reviewer when a manifest changed, to read the upgrade's
release notes. Their reports are merged and deduplicated with the reviewer's, then printed.

Neither path spawns an agent to re-check the findings. A `wtf-refuter` per finding
once did, and it was the largest fan-out in a run while almost never retracting
anything; whoever fixes a finding meets its premise while implementing it anyway.

The merge is where two lenses finding one defect becomes one line. Each finding
carries the lens that raised it, which shows which lens earned its dispatch, and a
collision says which reports saw it however it was resolved. Collisions run down an
ordered ladder — Pre-existing, then tier, then the statement naming a concrete
failure, then the reviewer over a lens — because "keep
the more specific statement" leaves two equally-tiered findings with nothing to
separate them, and the model then picks by
feel between reports its own agents wrote. There is
deliberately no linter lens — the reviewer already runs the real one.

`resilience`, `observability` and `ui` have no counterpart in the checklist, nor
does the reuse half of `maintainability`, so `--lite` covers none of them.

Reuse was a lens of its own until it measured as rarely the only source of a
fixed finding, and it went into `maintainability` with its evidence bar intact. It
is the one target outside the diff — both the duplicate and the code the change
orphaned live in files the change did not touch — so the bar is to search before
asserting an absence, cite what was found by `file:line`, and judge duplication by
whether the two copies have to change together rather than by how alike they look.

`resilience` asks what happens when something the code *calls* fails, hangs or
half-succeeds: missing timeouts, retries without backoff, failures swallowed into
a default that reads as success, half-completed work that leaves inconsistent
state, and work that reaches a state nothing moves it out of. That last one is
the liveness half of Alpern-Schneider, which both of the lens's trial runs found
by luck before it was named — a queued row no sweep reclaims, a retry counter
that never resets. Its safety half is correctness, which is the reviewer's, so
the lock clauses sit in the checklist beside races rather than here beside the
hangs.

`performance` and `resilience` get an explicit boundary in their rubrics, since a
lens that bleeds into the one beside it produces the same finding twice in
different words: they divide by path — the cost of the happy path against the
behaviour of the failure path.

`observability` is the newest, and it divides from `resilience` by question rather
than by path: whether the code survives the failure, against whether anyone can
tell it happened. It took "a new failure path nothing logs" off `resilience` and
the matching item off the checklist, because a clause two rubrics claim is how one
finding arrives twice. The rule that keeps them apart is that a remedy of "add a
log line or a metric" is this lens's even where another noticed it — it is the
pass that has read what the repo already emits, and a telemetry fix proposed
without that reading recommends an alarm to a service that has none. Its findings
are nearly all absences, so it carries the reuse evidence bar, plus one of its
own: a gap older than the change is reportable only where the change is what makes
it matter.

`compatibility` asks whether the old version and the new one survive each other: a
rolling deploy runs both against one database and one queue, old clients keep
calling, and a rollback puts old code on top of new data. It took migrations,
wire formats and breaking public interfaces off `dependencies`, which keeps
third-party packages, version bumps and unprovisioned config. It is the static
half of `wtf-code-verify`'s `references/compatibility.md`, which runs the same
questions as probes — this lens catches what the diff alone shows, at review cost.

There is no fix flag; the review itself never edits. The report lands in the
conversation, so to act on it, say which findings — "fix the first two" — and
the fixes happen in the main session, which knows what you were trying to do.
The fix diff — built by `scripts/fix-snapshot.sh` from a snapshot taken before
the first edit, untracked files included — then goes to a cold `wtf-change-reviewer`
told nothing about which findings it answers, since a round of fixing is itself a
source of bugs. The procedure is `reference/review-fix-round.md`, and posting
findings to a PR is `reference/review-posting.md`; the command reads each only
when asked for it. Checking that each fix resolved its finding is left to you. Committing stays yours.

### Design review, earlier in the cycle

`/wtf-design-review` asks a different question at a different time: *is this
change the right shape?* Run it mid-work, while changing course is still cheap —
`/wtf-code-review` is the pre-PR gate, and design feedback that arrives at
the gate arrives after the sunk cost.

```
/wtf-design-review                   # uncommitted, else the branch, else HEAD
/wtf-design-review src/sync         # any ref, branch or path
```

It dispatches a single `wtf-design-reviewer` agent, cold, with the scope and
nothing else — no summary of intent, no rejected alternatives — so it reviews
the shape rather than the rationale. Output is **Suggestion-only** (design
advice never blocks), and every finding must name a concrete, smaller
alternative and what it buys; "consider making this more modular" is banned by
the agent's own rules. It does not run tests or the linter — mid-work they are
allowed to be red — and it does not hunt bugs.

It reports as **Coverage** how widely it read — files opened whole, call sites
followed, where it went looking for prior art, which repo rules it read, and
what adjacent code it left unread. Every suggestion is a claim about code
outside the diff, so that width is what the author weighs them by, and the
section is printed even when the verdict is that the shape is sound.

**It does overlap `/wtf-code-review`, on purpose, in one place.** Prior art is
in the `maintainability` rubric, which runs on the full pass, so a branch put through
both may hear it twice. That is intended rather than wasteful, and the reason —
timing is almost all of that finding's worth — is argued in the agent's own
rules, where it has to be, since that is what stops the reviewer deferring the
finding to the later review.

Two of its other targets have no rubric row at all: an interface that will be
awkward at the second call site, and a hardcoded decision the next caller needs
parameterised — or its inverse, a parameter nothing will pass a second value
to. Speculative generality is nobody's lens. Irreversibility is the mixed case:
`compatibility` already covers migrations, config formats and breaking public
interfaces, so what the design reviewer adds there is the rest of the class —
a name taken in a shared namespace, a shape that becomes an interface by
accident.

### Design docs, before the code

`/wtf-doc-review` reviews a written proposal — a design doc, RFC or ADR, by path,
link or pasted text — before anything is built from it. It dispatches a single
`wtf-doc-reviewer`, cold, with the document and nothing else.

```
/wtf-doc-review docs/rfcs/0042-sharded-queue.md
```

Its distinguishing move is to check the doc against the system rather than against
itself: every factual claim about how things are now — who writes a table, what a
client retries, how much traffic a path takes — is checked against the code, and
against read-only telemetry where the repo reports to a vendor the session can reach,
and ends **holds**, **false** or **not checked here**. A design resting on a false
claim is wrong however well it is argued, so that is the top finding. Then the
problem, a smaller design, failure, rollout and rollback, ownership and how success is
measured — each only where the proposal has that surface. The verdict is ready,
ready once the blocking items are fixed, or not ready.

`/wtf-design-review` also takes a plan, and asks the narrower question of whether a
smaller shape exists; this asks whether the document is true and ready to approve.

### Briefing a PR, before the review

`/wtf-pr-brief` prepares a person to review a pull request, especially a very large one.
It answers what reading the code used to answer first:

- what the change is for, from the PR, its tickets and its commits
- what it does against what it says: delivered, promised but missing, changed but
  never mentioned, and results the author reports that the diff cannot show
- how it works, drawn as a call tree or file-tree diff, with one example input traced
  before and after where behaviour changes
- what architecture it touches
- a reading map that sorts the diff into areas, says which lines need a person, and
  names the code outside the diff to read first

```
/wtf-pr-brief 9123
/wtf-pr-brief "PR 9123" https://tracker.example/ENG-42
```

It raises no findings and is not handed to `/wtf-code-review`. A reviewer told the intent
reviews the story instead of the code, which is why that review starts cold. It runs in
the main conversation rather than in an agent, because the reader asks follow-up
questions and the understanding has to be there. Its reading map uses
`scripts/diff-symbols.sh` to list the declarations the PR changed.

The list of questions comes from Edward Anderson's
[How I stopped dreading 9000-line PRs](https://technology.doximity.com/articles/how-i-stopped-dreading-9000-line-prs-and-remain-the-engineer).

### The whole app

`wtf-app-review` answers "what is wrong with this app?" and saves the answer as a Markdown file
of tasks. The other reviews take a change or one area, and none of them leaves a list to work
through. It came from a one-line prompt that asked for the same thing.

- It writes down what the app is for and who uses it before it looks for problems, so a
  personal tool is not told to add rate limiting.
- It uses the app before it reads the code. A journey that dead-ends is easy to see and hard to
  read.
- Each task carries the block for an agent that `reference/review-posting.md` defines. The block
  tells the agent to confirm the problem first, because the file goes out of date.
- A hole that someone could exploit today stays out of the file unless the repo is known to be private.

It runs in the main conversation, with no fan-out of agents. `wtf-ship-it` does not call it: a
run there may not widen its change past the spec, and most of what a whole-app review finds is
older than the change. It works the other way, by naming the tasks risky enough for `wtf-ship-it`.

### The agents

| Agent | Role |
|---|---|
| `wtf-change-reviewer` | scope, tests, lint, the full review |
| `wtf-lens` | one dimension only; dispatched up to nine times per review |
| `wtf-design-reviewer` | shape of the change, Suggestion-only; dispatched by `/wtf-design-review` |
| `wtf-doc-reviewer` | a design doc's claims checked against the code and telemetry; dispatched by `/wtf-doc-review` |
| `wtf-prod-impact` | whether the change degrades production, read from the live system; dispatched by `/wtf-prod-impact` |
| `wtf-verify-adversary` | the cases a verification pass would not think to include; dispatched by `wtf-code-verify` |

The last one belongs to `wtf-code-verify` rather than to a review, and is described under
*Verifying that it works* below; it is listed here so this table is the whole roster.

Every one of them except `wtf-prod-impact` and `wtf-doc-reviewer` is read-only by tool list — no `Edit`, no
`Write`, and no ability to spawn an agent that has them. Edits only ever happen in the
main session, one approval at a time.

`wtf-prod-impact` is the exception, and deliberately so: it declares no `tools:` allowlist,
because the telemetry tools it needs belong to whichever vendors a session is wired to and
cannot be enumerated in advance. It uses `disallowedTools` instead, which denies `Edit`,
`Write` and `NotebookEdit` by name while leaving every MCP tool inherited — so the
file-editing half fails closed without costing any reach. `Bash` stays, because the agent
needs it for git reads, and vendor writes cannot be denied by name without naming the
vendors. Those two are held read-only by instruction rather than by allowlist — with
the tool-call disclosure in its report as the compensating control.

`wtf-doc-reviewer` is built the same way for the same reason — it checks a document's
claims about traffic and deploys against telemetry — and carries the same disclosure.
Those two are the agents whose read-only guarantee is prose, so they are the ones to
supervise.

### Tuning it

- `reference/code-review-checklist.md` sets the priority order. The reviewer
  reads the deployed copy at review time, so editing it changes behaviour
  without touching an agent definition.
- A project's own `REVIEW.md`, `AGENTS.md` or `CLAUDE.md` wins where it conflicts.
  `REVIEW.md` is the name Anthropic's own code review reads.
- The nine lens rubrics live in `reference/lenses/`, one file per lens, which
  each lens reads for itself — so they can be retuned without editing an agent
  or the command, and what a lens is told does not depend on what the
  dispatching session chose to paste.
- Which lenses a scope gets is decided in `scripts/resolve-scope.sh`
  (`lens_plan`), and covered by its smoke test.
- `evals/review-traps/` measures whether a retune helped: changes that look like defects
  and are not, beside ones that are. It is run by hand, since each case is a review.

### Cost

A default run spawns one reviewer and up to nine lenses, and asking for fixes
afterwards adds a cold review of the fix diff. It announces each fan-out before
spawning it, so the spend can be refused, and `--lite` cuts it to the reviewer, plus a `dependencies` lens when a manifest changed. For very large
diffs, the built-in
`/code-review ultra` is the maintained alternative.

## Resolving the scope

`scripts/resolve-scope.sh` answers, once and in code, the two questions every review tool
here has to settle before it reads a line: **what code is under review**, and **does the
working tree actually hold it**.

The first matters because a full run dispatches nine lenses beside the reviewer,
each of which used to run its own git commands. "The same scope" then held only for as
long as every agent derived it identically — an instruction, not a fact. Now the diff is
produced once, written to `scope.diff`, and handed over by path, with `manifest.json`
carrying the file list projected from that same diff.

The second is the sharper one, because it fails in one direction only. Reviewing `HEAD~3`,
or a fetched PR, is ordinary, and in both the files on disk are not the files under
review. Every agent here drops a finding it cannot support — so one pointed at the wrong
tree does not find the line a finding names, and drops it. The mismatch does not add noise; it silently deletes
true findings. The manifest reports one of seven correspondence states, distinguishing the
two ancestor directions, keeping "not present locally" separate from "divergent", and
splitting a clean checkout at the reviewed commit from one carrying uncommitted edits.
Agents read the scope's blobs rather than the working file whenever the tree is not the
scope, and they are told that as a rule rather than as a list of values — an enumeration
has to be updated in every prompt when a state is added, and the one that gets missed
leaves an agent with a state it has no instruction for. A line that is not in the working
tree is not a refutation.

It also folds untracked files into the same diff — bounded, so one large untracked file
becomes a stub rather than a diff nobody can read — fetches the base before computing a
merge base and only for the shapes that consult one, resolves the default branch rather
than assuming `main`, and treats `gh pr diff` as the sole authority on a PR — a failure there is a stop, never a fallback
to a locally computed range, which would review a near-miss of the PR while claiming to
review the PR.

One invariant the consumers lean on: **if `manifest.json` exists, the scope is non-empty.**
An empty diff on disk is indistinguishable from a collapsed range, so every path that
would describe an empty scope either falls through to the next step or exits without
writing anything, recording in `fell_through` what each step found. A scope that is not a
PR, a range, a ref or a path exits 2, which is how a caller tells a subject from a failure
without parsing an error string.

The script also answers one question about a single line, as `classify`: was it
already on the base, or is it this branch's work. That is what keeps a defect an
earlier commit of the branch introduced out of the Pre-existing section, and the
reviewer and the lenses ask it rather than each running the blame test by hand.

Resolving before dispatch also removed a round: naming no scope at all used to wait for
the reviewer to settle it. A prose subject is now the only shape that still runs in two.

## Interactive explainers

`wtf-simulate` builds interactive, self-narrating explainers of complex
technical systems — a real simulation underneath, station-by-station narration
on top, in one dependency-free static page. Two forms: an isometric town a
vehicle drives through (the RollerCoaster-Tycoon-style tour), and a flat 2D
schematic with a focus ring for architectures where many things move at once.

It triggers on requests like "build an interactive explainer for how X works"
or "visualise this pipeline"; a single chart is `dataviz`'s job, a static
diagram is `artifact-diagramming`'s, and a quick sketch of a shape belongs to
`wtf-show-me` below. That last line is the one that needed drawing: "explain
how X works visually" reads as this skill's trigger and is usually a request
for a five-line tree, so without it the expensive skill wins the cheap
question.

Adapted from [learnscape](https://github.com/LaurentiuGabriel/learnscape)
(MIT). The PacketPost template under `assets/template/` is vendored from
upstream **with local fixes** where review found defects — `main.js`
(browser-shortcut and pinch guards, fly-to that arrives, opening paused under
reduced motion, fewer pixels on a slow device, zoom buttons and status strip clear of the phone sheet, Space after a click, shortcuts off behind the About window),
`sim.js` (tour completion aware of the cache-hit branch, totals as charged, stops that wait while a station is
pinned, play and step after the end, one list of model inputs), `ui.js` (pinned card and live plan, the reduced-motion HUD note, the closing card's comparison, the request counter, the tour paused behind About, why a request still hits the cache), `index.html`
and `model.js` (ledger wording, About as a real dialog, the first-byte rule in one place), `styles.css` (the gear on phones only) — so refreshing those files from
upstream silently reverts the fixes; the skill directory's git history is
the divergence record. The skill's build order still has projects copy the
engine files rather than rewrite them. Local additions: a generalized
SKILL.md, a knowledge-base phase before any code (`NOTES.md`, reviewed for
accuracy, feeding the fidelity ledger), the flat-schematic form
(`references/flat-format.md`), and a verification fallback via the
chrome-devtools MCP for machines without Playwright. `iso.js`, `world.js` and
`render.js` have diverged too: shadows, shading that turns blue as it darkens, and
scenery scattered by seeded noise, which are ideas from procedural-almanac (below).
From the same place comes the rule for a model with chance in it: each thing keeps
its own luck between runs, so only the slider can move a number. `smoke.mjs` fails
on `Math.random()`.

## Animated explainers

`wtf-explainer` draws one mechanism as a film that plays by itself, for the places that run no
JavaScript: a GIF in a README or a PR, an MP4, or a PNG per step for slides. It sits between
`wtf-show-me`, which bans autoplay because its reader sets the pace, and `wtf-simulate`, which
needs a real model underneath. Rendering is `wtf-demo-video`'s `render.mjs`, and a scene can
also be one beat inside a demo film, for a project with no screens to show.

A scene is data: parts, lines and steps. That is what makes a first draft come out legible, and
what lets `check.mjs` find a line through a label without a browser. What it cannot find is a
story that is wrong. The first scene written with it said that rendering in four browser pages is
fast, and it linted clean; timing it showed four pages saving 9%. So the lint fails on a part
with no `source`, and on a number with none in a caption, a note or a label.

Adapted from [Blueprint](https://github.com/intincrab/blueprint) (MIT). `assets/blueprint.js` is
vendored **unchanged**, so it can be refreshed; everything local is in `film.js`, which drops the
patent-sheet styling, opens on the finished drawing, adds a portrait layout and draws the
highlight ring clear of the text beside it. `check.mjs` is adapted. Left out: its exporters, web
component, caption translations and linked sheets.

## Recording a bug and its fix

`wtf-record` films a scripted browser session with
[shot-scraper](https://shot-scraper.datasette.io/en/stable/video.html), run through `uvx`. One storyboard
films the old code and the fixed code, so the two videos differ only where the code does. It is separate
from `wtf-demo-video`, whose films are drawn frame by frame and are meant to look good.

`record.sh` exists because of two things seen while trying the tool. With the port already taken,
`shot-scraper` filmed the old code as the "after" and exited 0. And when the server was started through a
wrapper, the wrapper was stopped and the server was not, which sets up the first mistake for the next run.
So the script refuses a port in use, refuses a second recording on the same port, and refuses a storyboard
whose server never uses `$TREE` or whose `url:` is on another machine. It runs each recording in a process
group of its own, stops that group at the end or when interrupted, and deletes the short video a failed run
leaves. A program it did not start is left alone, with a warning.

## Procedural worlds

`wtf-procgen` builds pixel-art maps, side-on landscapes, creatures and weather from code and a
seed. It is for pictures of places that don't exist, so the line against its neighbours is
whether the reader is meant to learn something: if so, it is `wtf-simulate` or `wtf-explainer`.

Adapted from [procedural-almanac](https://github.com/BlaiseLabs/procedural-almanac) (MIT), which
is a library and a catalogue, not a skill. Its functions are small parts, and the hard part is
putting them together. So the skill is a kit, two scenes that already work, a build order, and
`check.mjs`, which draws 12 seeds. One good seed proves nothing about the next.

The kit is **not** a copy to refresh. Measured against upstream's own functions:

- A planted foot slid by up to 21% of the stride. It now stays put.
- The four-legged walk had both hind feet in the air a quarter of the time. It uses the real order.
- Film grain was a repeating pattern, and asking for 10% water gave 17%.
- Noon was 0.5 in one function and 0.25 in another. There is one clock.
- It is plain scripts, not modules, because `render.mjs` opens pages from disk and browsers
  won't load modules from there.

Played live, a smooth scene draws fewer pixels when the device cannot keep up, and so does `wtf-simulate`'s
map. On a simulated phone with the processor slowed four times, the valley went from 9 frames a second to 31 and the
map from 21 to 27. The idea is from [Building a dream](https://dream.hello.cx/build-guide/). Each has its own copy,
because a project takes one kit or the other. A page driven by a script never adapts, so its pictures stay the same.

`valley/`, `stage.js`, `replay()` and the Poisson-disc scatter are new. Left out: the npm package,
the bibliography and its generators, about 60 functions (duplicates, one-liners, parts of the
author's game engine, and a turning isometric view that `wtf-simulate` already has), and from the
island the captions, pixel font, boat, whale and lighthouse.

## Films

`wtf-film` makes a film of any kind, in 3D by scripting Blender or drawn in 2D on a page. The 3D half came out of a 31-second anime
homage whose script ran to 2,100 lines, and it keeps what that film and a realistic still life
both needed: `kit.py`. It is one skill and not two because the story, the review, the sound and
the checks are the same either way, and a film should not have to be 3D because the tool is. It is
separate from `wtf-demo-video`, which shows a product from its screenshots.

- The kit puts the built scene back before every frame, so shots cannot leak into each other.
  The first film reset each object by hand.
- **Action shots need a motion strip** before a full render. In the first film every still looked
  right, and the strips showed a leap that held one pose and a run with the head cut off.
- **The rehearsal measures what that film got wrong.** Run on it, a trial version took 35 seconds to find a
  face hidden for two whole shots, a knife that kept leaving the frame and the held pose, all in stills that
  had been looked at. Half of what it said was framed that way on purpose, so now a shot names what must be
  seen, and only that is checked.
- `sound()` sits in the shot, so `sounds.json` is made and not kept. Copied times went stale when a shot moved.
- **The voice comes with its word times**, so captions are made from what was spoken and cannot disagree with it.
  The project this came from (<https://github.com/simonw/zero-likes>) numbers its captions' words by hand, so a
  change to the script means numbering them again. Kokoro was picked because it is Apache-2.0, runs locally and reports a time for each word. Apple's
  `say` cannot write word times to a file. `voice.py` pins the model, its packages and its
  random seed, so the same line always comes out the same.
- The music dips before the voice starts and not when it is heard, because the times are known. A compressor only
  acts once the first word has begun.
- **References before a real thing is modelled**, and a strip for any shot that stays on a face. Simon Willison's
  kakapo (<https://simonwillison.net/2026/Dec/13/astra-is-a-beast/>) was a good still whose face moved apart from its body.
- The drawn looks differ in how a mark is made, since three palettes are one look. `ink.js` prints one set of
  shots in any of them. `wtf-demo-video`'s `render.mjs` films the page.
- **A fresh viewer** (`wtf-demo-video/references/viewer.md`) sees the pictures and not the plan, and says what
  happens. One, not a panel: the question is whether the story can be read, and one honest answer settles it.
- `flash-check.mjs` and `review.sh` live in `wtf-demo-video`, and both video skills use them.
  The first film failed the flash check.
- The default sound bank is MuseScore General (MIT). Sonatina sounds better, but its licence
  rules out advertising, so it takes a flag.

The flash check, the sound effects, the three looks and the order for lighting a scene are
adapted from [Unparalleled Motion Design](https://github.com/Phantom-Con-Artist/unparalleled-motion-design)
(MIT). The rehearsal's idea of checking staging by rule is from
[cinecode](https://github.com/zakariaf/cinecode), and measuring what hides the subject is from
[blender-procedural-animation-skill](https://github.com/remi-kailli/blender-procedural-animation-skill), both
MIT. The story rules and the way a look is described follow [anidoodle](https://github.com/alexgreensh/anidoodle)
(Apache-2.0), whose 32 styles showed what 2D in code can be. All of that is restated and none of their
code is here. Left out of the first one: its random direction picker, its palettes, its delivery gate, its Remotion
recipes, and its beat finder, since `find-beats.mjs` does that. Nothing here makes voice-over or
cuts filmed footage.

## Sketching a shape

`wtf-show-me` draws the shape of a system, a change or a flow: pseudocode, a call tree, a
component tree, a shallow file tree, Mermaid, or any of those rendered as a `diff` when the
point is what changed. It is deliberately explicit-invoke — "show me how X works", "what
shape is this change" — because a skill that fires on every "how does this work" adds a
picture to answers that read fine as prose, and a diagram restating the paragraph above it
costs the reader twice. It also draws a real object or a map, with `wtf-ui-design`'s scripts.

Two rules carry most of its weight. It **picks a form by destination first**, which is the
adaptation upstream did not need: a Mermaid fence renders in a GitHub body and stays raw
arrow syntax in a terminal, and getting that wrong looks like a rendering bug rather than a
wrong choice. And it **never draws what it has not read** — every node names a real symbol
at a real path. A diagram is read as *checked* in a way a sentence is not: a reader who
would question "it calls `launchAgent` next" accepts the same claim without a blink once it
is a node in a tree, so an inferred call tree is not a rough sketch but a confident wrong
map.

`/wtf-create-pr` reads the same file when a change has a shape, which is where it pays
best — a reviewer opening a restructure gets the file move rather than a paragraph
describing one. It is gated there: most changes are not shapes, and where there is no shape
there is no section.

Adapted from the `show-me` skill in [humanlayer/skills](https://github.com/humanlayer/skills)
(MIT). The form catalogue and its examples are upstream's. Local: the destination table, the
"never draw what you have not read" rule, the scratch-directory placement and send step for
the HTML branch, and the `/wtf-create-pr` handoff. The two references its HTML branch reads
are condensed from [cathrynlavery/diagram-design](https://github.com/cathrynlavery/diagram-design)
(MIT); the "say what you cut" rule comes from the same source's fidelity ledger for imported
diagrams, and `scripts/verify_geometry.py`, the connector-geometry check the HTML branch
runs before its screenshot, is vendored from it.

## Humanizing text

`wtf-humanize-text` rewrites text that people read so it no longer reads as machine
written. Pass 1 removes 26 AI tells. Pass 2 rebuilds the sentences 80% of the way to
Simplified Technical English (ASD-STE100): one idea per sentence, active voice, plain words.
Its fidelity rules carry the most weight for technical text. A rewrite keeps every fact and
every degree of certainty, and never touches an identifier.

Invoke it on any text. Every tool that posts to GitHub also reads it while drafting, a
rule stated once in `reference/github-publishing.md`. They write
in the style the first time instead of rewriting a draft, because a rewrite pass doubles
the output and is where facts get lost. A posted finding also carries a collapsed block
for the agent that will fix it: where, the failure scenario, the fix, what not to touch,
and the test that proves it.

Adapted from [Dodaios/ste80-humanizer](https://github.com/Dodaios/ste80-humanizer) (MIT),
whose catalogue of tells comes from [blader/humanizer](https://github.com/blader/humanizer)
(MIT), with three rules from [Kitful/seo-skills](https://github.com/Kitful/seo-skills) (MIT).
Local changes: no dashes in the output; technical terms such as "verify" and
"whether" are kept rather than swapped; a perfect tense stays where it carries meaning; and
only the 80% level is kept. Strict mode, the full word-swap list and the Python checker
are not ported.

## Writing documents and articles

`wtf-write` writes or restructures a whole document: a how-to or runbook, an explainer, a
comparison, or an article. `wtf-humanize-text` owns the sentences, and `wtf-write` owns what
comes before them: who the reader is, which shape fits, which facts have a source, and the
outline. It loads one reference per shape, so one description covers what would otherwise be
a skill for each kind of document.

Two rules carry most of the weight. A gap in the facts becomes a question for you, never a
plausible sentence. And when engineers and product managers will both read a document, it
gets two layers: a top one that is complete on its own, and the engineering detail below it.

It can also build a guide to your own voice from three or more samples. The guide is saved to
`~/.claude/voice.md`, which is not in this repo and which the sync does not touch.

Several rules are adapted from [Kitful/seo-skills](https://github.com/Kitful/seo-skills)
(MIT), which splits this work across ten skills. Not ported: the SEO and store skills, the
fixed reply formats and the credit line each skill adds to its replies.

## Designing a page or a screen

`wtf-ui-design` designs and builds a web page or app screen, redesigns one, or critiques one.
Five ideas carry it:

- **Facts before looks.** It lists what it knows, with sources, and what is missing. A missing
  fact is asked for or reported, never invented.
- **Two defaults are ruled out, not one.** Told to avoid purple gradients, a model moves on to
  cream paper and a serif. So it names the page it would build without thinking and that
  page's opposite, and drops both. Then it sketches three first screens and you pick. With
  nobody there to pick, it rolls, because a model choosing for itself goes back to the safe one.
- **The builder does not grade its own page.** A fresh subagent sees the screenshots and names
  the one change that matters most, for three rounds at most. Others try to finish a visitor's
  errand on the page, and pick it out of a line-up of similar sites.
- **A design system comes out of an approved page, not before it.** The skill saves that page's
  values, components and rules in the project, and later screens start from them. There is no
  shared system between projects, since that would make them all look alike.
- **Measured and judged stay apart.** `scripts/check.mjs` reports what can be measured and lists
  what it could not measure as "not checked".

A 3D scene driven by scrolling is built only on request, from `references/scroll-scene.md`. In December 2026 it was
tried against a plain prompt on three briefs, with Opus 5.5 and two blind reviewers each. All six preferred its pages
overall and found they explained the work better. All six preferred the plain pages on a phone, mostly for length, so
its phone rules were added afterwards and have not been tested. An earlier version that capped the number of stops
lost one brief of two, because the page no longer showed how the work is done. The plain page that shows first matters
most: without it, one plain-prompt page piled its headings on top of each other until the 3D library arrived.

`SKILL.md` is the steps. Each reference is read only when a step sends the agent there, so a small
fix doesn't load how to survey competitors or draw a cutaway. `references/controls.md` answers a smaller
question, how other products solve one control, and works on its own. Every finding in it says how it is
known, because a model remembers what a famous app does with more confidence than it should. The web is in `references/web.md`, so
a reference for game UI can sit beside it later. There isn't one yet.

`recipes/` holds logic that is easy to get wrong, with tests and no styling: opening hours and the
next session. Finished components are not shared between sites, because that is how sites end up
looking alike.

`scripts/draw/` and `scripts/blender/` make pictures from code: a line drawing, a manual-style print, a
cutaway, a screen print, a map and a realistic render. One model of a subject serves all but the map. The
pictures are judged by eye. A test covers only the map, on data saved in the test, for its route, scale and holes.
`wtf-show-me` uses the same scripts when a drawing or a map is asked for on its own, and `wtf-write` goes
through it.

Dashboards stay with `wtf-dashboard-design`, and the list of generated looks stays in
`reference/ui-slop-patterns.md`.

The `frontend-design` plugin answers to the same requests, so it is turned off in
`settings.json`. It won the first blind comparison, two of three briefs with one build each,
and this skill won the app screen. The skill has been reworked since: it settles how a page
should feel before sketching, makes a tone board for a new look, and keeps motion small or
absent. The two have not been compared again. To go back, set the plugin to `true`.

It draws on nine projects, restated in this repo's words. Most comes from
[impeccable](https://github.com/pbakaus/impeccable) (Apache-2.0: a mode per surface, ruling out
the default and its opposite, the roll), [hallmark](https://github.com/Nutlope/hallmark) (MIT:
what each kind of page is built around, first screen first),
[taste-skill](https://github.com/leonxlnx/taste-skill) (MIT: the fact list and copy tests) and
[uizze](https://github.com/uizze/uizze) (MIT and Apache-2.0: the critic with one finding). Smaller
pieces come from [bencium-marketplace](https://github.com/bencium/bencium-marketplace) (MIT:
pictures before explanations, measured apart from opinion),
[AccessLint](https://github.com/AccessLint/skills) (MIT: "not checked" is not a pass),
[yaralahruthik/skills](https://github.com/yaralahruthik/skills) (MIT, after Robert W. Bly's
*The Copywriter's Handbook*: headline candidates of several kinds, and each point as a gain then
the fact behind it), [Emil Kowalski's skills](https://github.com/emilkowalski/skills) (MIT: researching one
control, from `ui-research`, and the test content, from `break-ui`) and [Vercel's agent-skills](https://github.com/vercel-labs/agent-skills) (MIT:
the interface rules). A tenth was read and nothing kept: [ui-ux-pro-max](https://github.com/nextlevelbuilder/ui-ux-pro-max-skill),
whose tables map a product category to a look, which is the habit this skill is meant to break.
Not ported from any of them: theme catalogues, stock photo kits, hooks, downloaded binaries,
telemetry and paid reference libraries.

## Designing a dashboard

`wtf-dashboard-design` builds, redesigns or critiques a whole dashboard screen. It starts
from the one question the screen answers and the problems it must flag. It ends with a QA
pass that checks the numbers before the pixels: every tile, chart and list is checked
against totals worked out by hand from a fixed fixture. Only then come the sentence count,
the "where does the eye land first" test and screenshots at three widths.

It owns the screen and leaves single charts and palettes to the built-in `dataviz` skill.
Its tokens are named by role, and the values come from the project's design system or from
`dataviz`.

Adapted from [abdiraimov-otabek/dashboard-design-skill](https://github.com/abdiraimov-otabek/dashboard-design-skill)
(MIT). Not ported: the sign-off that advertises the author's apps, the default hex palette,
the SwiftUI reference, the source list and both case studies.

## Verifying that it works

`wtf-code-verify` proves that code does what it is supposed to do, by running it. The
line against its neighbour is deliberate: **`wtf-code-review` reads the code, and
`wtf-code-verify` executes it.** Given a scope with nothing runnable and no claim
checkable against a running system, it says so and stops rather than sliding into a
review.

It assumes `/wtf-code-review` has already run over the same scope, which is how it is
normally used, so it does not re-report what a reader could have found. It starts instead
from the review's findings — the best expectations available, since someone already
thought each one was suspicious. Review produces hypotheses; this closes them, and a finding that turns out to be wrong is as useful to the
author as one that turns out to be real.

The idea it turns on is that a green check proves nothing on its own — it may have been
green before the change, or green against code that does not work. So every probe needs
a **discriminating partner**: the negative case that must come out different, a
deliberate break that must go red, or the full differential against the merge base. The
skill picks the cheapest one that carries the claim.

Expectations are written down and shown to you *before* anything runs, in three kinds —
positive, negative, regression — because a probe built on the wrong idea of correct runs
cleanly, passes, and tells you nothing. The negative cases are dispatched to the
`wtf-verify-adversary` agent, which sees only the diff: whoever wrote the code has
already imagined the inputs it handles, and the bugs are in the ones they did not. The
conditions those cases need are produced rather than hoped for — a token minted already
expired, a stub that answers slowly instead of not at all, twenty callers at once — since
a case with no mechanism beside it drops quietly out of the plan between being written and
being run.

Running is the expensive part, so the run is made to say as much as it can. The
instrumentation goes up before the first probe rather than after a surprise — strict
unhandled rejections, warnings as errors, statement logging — and the capture is then read
past the line the plan predicted, because the swallowed exception under a passing
assertion, the error-level line from a worker no caller hears from, and the query log that
grows with the fixture are all defects execution reveals and nothing else goes looking for.
What the run left behind counts too — the duplicate row, the send on a path that was
supposed to refuse — since none of that reaches the caller, so no assertion on a response
can be falsified by any of it.

Beyond behaviour it covers the things only execution reveals. `references/compatibility.md`
handles the window where two versions coexist — new code against the old schema and old
code against the new one, old clients against the new server, jobs enqueued by the
previous version, and whether the down migration has ever actually been run. It asks
whether a clean tree of the branch still builds and boots, which catches the dependency
in the lockfile but not the manifest and the env var documented nowhere. It measures
scale instead of eyeballing it, since an N+1 shows up as a query count of 3 + N where
wall-clock is noise.

Before a row is reported green it is checked against the ways a probe passes without
meaning anything — it never reached the change, its assertion is satisfied by anything,
its discriminator fails for an unrelated reason. A green that cannot be defended demotes
to `Not verified` rather than disappearing. That used to be a `wtf-verify-refuter` agent
per green row; like the per-finding refuter `/wtf-code-review` dropped, it rarely changed
a verdict for what the fan-out cost.

Two more checks answer *is this actually guarded*. The probes run under the project's
coverage tool, so **Covered** is measured against the changed lines rather than recalled —
a changed line with zero hits is the most useful thing the run can hand a reviewer, and
the number itself is left out. And the line the change turns on is deliberately broken
with the project's own suite running unscoped: green there means nothing guards the change
today, which is the strongest argument the promotion triage can make.

It reports one of four verdicts. `Not verified` is neither a pass nor a defect and says
which of the three inconclusive shapes it was; `Falsified` — a real defect, found before
the merge — is a success for the process, and it offers to fix and re-verify rather than
quietly rewriting history. A row can also come back `undecided`: valid input with more
than one defensible answer — ranges that touch, which duplicate survives, a rounding tie —
where nothing in the spec, tests or types chooses. It records what the code picked and
hands the choice to you, rather than passing it as met. Every report carries what went uncovered, what CI already
runs, and what state was left behind — and each of those lines is something checked
rather than recalled. A verification section is read as the output of a process that
checked things, so a sentence in it that was reasoned rather than run borrows that
authority without earning it. Figures fall under the same rule: a count taken from raw
text rather than a parse reads exactly like a measured value and is not one. It ends by triaging the probes and offering to
promote the ones worth keeping into permanent tests, in the project's own idiom, proven
to fail without the fix.

Scope can be a ref, a branch, a PR, a path, or plain prose — `/wtf-code-verify login and
authentication` verifies an area of a running system with no diff at all, and a docs
change is verified by running the procedures it gives and the behaviour it describes —
claims a reader can settle by grep are left to review.

It absorbed the earlier `wtf-verify-fix`, whose merge-base differential is now one
technique among several in `references/differential.md` — the two would otherwise have
competed for the same trigger. `scripts/baseline-worktree.sh` and
`references/environments.md` came across with it, and the script gained `--base-exact`:
the merge base is what isolates *your* change, but the deploy window asks what is running
beside you, which is a release tag and usually not an ancestor. Without it that probe had
to hand-roll a worktree and skip the bootstrap the script exists to do.

Working out how to start and sign in to a project costs the same every time, so after a
tier 2 or 3 run it offers to save what worked as a skill in that project. In one trial, two
runs with a saved recipe took about a quarter less time and a fifth less money than two
without, and found the same main bugs. An agent that has only the saved file follows it before
it is called working, because the session that wrote it would fill the gaps from memory.

How to resolve a scope lives in `~/.claude/reference/scope-resolution.md`, shared with the
review tooling rather than restated here, and is implemented by
`scripts/resolve-scope.sh`. Hardcoding `main` fails silently on a `master` or `trunk` repo
— the merge base collapses, the diff comes back empty with exit 0, and an empty diff read
as "no changes" is a confident report about nothing. `baseline-worktree.sh` was the last
place that still hardcoded it, and now takes its default from the same resolver.

Deliberately expensive and deliberately rare: at the upper tiers it boots services and
bootstraps a second worktree, so it announces the tiers it expects to need and asks
before spending tier 2 or 3. Meant to run once on a finished branch just before the PR
opens — not per commit, and not as a substitute for running the tests.

A fix for an intermittent bug is verified as a rate: the base's failure count first, then
enough HEAD runs that a clean result would be surprising at that rate, with the two sides
alternated. Before that variant a flaky-test fix could only come out *Not verified*.

## Production impact

`/wtf-prod-impact` asks one question — would this change degrade production once merged
and deployed — and answers it from the live system rather than from the diff. It
dispatches a single `wtf-prod-impact` agent, cold, with the scope and nothing else.

It is the third side of one decision. `/wtf-code-review` reads the code,
`wtf-code-verify` runs it in a disposable environment, and neither knows anything about
the system the change is about to land on — a lens cannot tell a hot path from dead code,
so it tiers findings by consequence with no data about consequence. Telemetry is that
missing input, and it cuts both ways: an N+1 on an endpoint serving three requests a day
is refuted with receipts, and an index built without `CONCURRENTLY` on a table taking
forty writes a second is confirmed with them.

That is also why refutation is worth doing here after being dropped elsewhere. The
per-finding `wtf-refuter` went because re-reading the code that produced a finding rarely
retracts it; a metric read is independent evidence, so the same mechanism discriminates
here and did not there.

**Provider-agnostic by construction.** `reference/telemetry-providers.md` is organised
around four questions — what is deployed, how much the changed path is used, what is
already failing, whether the change is gated — and says who answers each one whatever the
repo is plumbed into: Datadog and ArgoCD in one repo, Sentry and Grafana in another,
CloudWatch and nothing else in a third. Only the intersection of what the repo reports to
and what the connection can actually query counts as evidence, because querying a vendor
the service does not report to returns real numbers about somebody else's code.

Findings are **failure trajectories** — a trigger, through the changed code, to an
observable degradation — and every link carries a citation: a `file:line`, or a query with
its window and the value it returned. A number on its own is not reproducible tomorrow;
the query that produced it is.

Each trajectory ends **confirmed**, **plausible**, **refuted** or **unsettled**, and the
last two must never merge — one is evidence the chain will not fire, the other is no
evidence either way. Any confirmed trajectory is a **no-go**. The verdict is
**not assessed** where nothing could be answered *or* where no trajectory reached any
state other than unsettled — which is also the answer when a pass stopped before building
one, having failed to map the change to a resource. That is deliberately not a pass: an
agent that could not reach production and reports one has told the reader the opposite of
what it knows. It is tested first, ahead of the rungs that produce **go**, because placed
last it is the rung that gets swallowed.

The report ends with a query to watch after the deploy for each trajectory it did not refute.
That section is written after the verdict is fixed. In a small trial, a version that put the
query beside each trajectory said **go** in two of five runs on a change that should not ship,
against none of five with this one.

Uncertainty being reportable reverses the rule every lens follows. Nine lenses hedging in
parallel produce an unreadable report; one agent making a call about production has the
opposite problem, and a chain it could not settle is among the most useful things it can
say.

It reads production and writes nothing, and that cannot be enforced by a tool allowlist —
provider-agnostic means calling tools nobody enumerated in advance, and telemetry
catalogues ship dashboard upserts and flag toggles next to the reads. So the rule is prose
with a verb test, and the compensating control is disclosure: the report names every tool
the pass called, so a write is visible afterwards even though nothing prevented it.

The gate is cheap and exits early — prose, tests, CI config and code nothing deployed
imports are answered from the file list before a single provider call.

## Investigating a bug

`wtf-investigate` takes a symptom — an error, a stack trace, an alert, a flaky test, "this
broke last week" — and finishes with a proven root cause and a failing test that
reproduces it. It diagnoses and stops; the fix is yours to choose once the cause is
visible.

It replaced `reference/bug-investigation.md`, a checklist reached only through a table in
the global `CLAUDE.md`. The method is the same — reproduce, rank hypotheses by evidence,
kill them one at a time, ask why until the answer is a change rather than another symptom —
with three things a checklist could not do. It reads production through
`reference/telemetry-providers.md`, read-only and disclosed, because "it started at the
14:02 deploy" is the strongest lead there is. It bisects in a worktree built by
`wtf-code-verify`'s `baseline-worktree.sh`, so your checkout never moves; both ends are
resolved to SHAs first, since `HEAD` inside that worktree is the good end and bisect then
blames a commit outside the range without an error. And the deliverable is a test in the
project's own suite, so the cause is something a reader can run rather than take on trust.

It also names what would stop the mistake being made again, a type or a lint rule before a
test, and the code it was copied from. The reproducing test guards only the place that broke.

Its report accounts for every hypothesis it listed — the cause, ruled out, inconclusive,
or not checked — so one that was never tested does not read as eliminated.

## Opening the PR

`/wtf-create-pr` composes a pull request and opens it. The line it holds is the same one
the two tools above hold against each other: it does not review the code, does not prove
it runs, and does not merge. A PR-opening command is tempting to load up with all three,
and a version that hunts for defects gets invoked at the wrong point in the cycle — early,
while the branch is still moving — while a version that gates on its own findings turns
"open a PR" into an argument.

The mechanical pre-flight is the cheap part: HEAD is a branch and not the default one
(resolved, not assumed), the remote-tracking ref is refreshed before the branch is judged
pushed and current, no PR already exists for it, uncommitted and untracked work is named
rather than silently left out, and a `pull_request_template.md` is filled in rather than
replaced. Those usually pass. Two of them are there because the failure is silent rather
than loud: without the fetch, a branch pushed from another machine reads as in-sync while
the remote head carries commits the body never describes; and on a detached HEAD the branch
name is empty, which `gh pr list --head ""` treats as *no filter* rather than *no match* —
it returns every PR in the repo, and the existing-PR check then reports a stranger's PR as
this branch's. The push is the irreversible step, so it is deferred out of pre-flight to sit
next to `gh pr create`: composition can still fail after the checks pass, and pushing early
would leave the branch public with no PR pointing at it.

The part that actually finds things is drift — prose that was true when it was written and
stopped being true while the branch moved. Three axes: documentation describing the changed
area, a review or verification that ran at a commit the branch has since left behind, and
a `VERIFICATION.md` whose recorded SHA no longer matches HEAD. Each is judgement rather
than a checklist, and each takes the same two-direction test the body gets — every claim
true, *and* every meaningful change accounted for. The second direction is the one that
catches things, because nothing in stale prose is false; it is wrong by omission, and an
omission does not announce itself. On a short branch written in an afternoon nothing has
had time to go stale, and the honest output is one line saying so: a check that
manufactures findings to look useful spends the next real finding's credibility.

None of it is a gate. "The bot has not reviewed the tip" is information for the author, not
grounds to refuse — it reports, then opens. Nor does it stop to ask for a yes: it prints the
title, body, refs and attachments and then opens, so the composition is there to read
without the PR waiting on anyone. The one thing that does stop it is a file on the branch
whose *name* looks like a credential, because with nobody in the loop there is no later
point at which someone sees that filename before it is public.

The title gets judged separately from its conventional-commit prefix, because on a squash
merge it becomes the permanent commit subject on the default branch and a `fix:` that grew
into a `feat:` during the branch is a wrong version bump rather than a wording nit. A change
that *is* a shape — a restructure, a control-flow change, a new interaction — gets drawn in
the body per `wtf-show-me` above rather than described, since a five-line tree lands before
the reviewer reaches the diff; it is body prose, so it is scrubbed like body prose, and it
is subject to the same two-direction test, a sketch of a shape the diff does not have being
a false claim in the most readable part of the page.

Visual evidence passes two gates before it is attached: is there a *before* to compare
against, and is the repo private — GitHub serves public-repo attachments from a host
readable by anyone with the link, and a screenshot carries names, avatars, internal
hostnames and a token in the URL bar, none of which can be scrubbed by rule the way text
can. Text stays text; a screenshot of a JSON response is unsearchable, uncopyable and
undiffable.

How much of that to do is decided by the base, which is the one thing that separates a PR
in the middle of a stack from the PR that lands the work. An intermediate PR is reviewed as
a slice, absorbed into its parent and superseded by the one that finally targets the default
branch, so effort spent making it a finished public artifact is thrown away when the stack
lands — visual evidence, the prose-drift pass and an embedded verification section all wait
for the final PR. Two things stop being true mid-stack rather than merely costing more: the
title is absorbed instead of becoming a permanent commit subject, so judging it as one is
cargo cult; and a closing keyword is inert, because GitHub closes a linked issue only when
the PR merges into the default branch. Inert in the way that reads as done is how a ticket
ends up neither closed nor tracked, so the id goes on the intermediate PR and the keyword on
the one that reaches `main`. Stack position is detected — an open PR whose head is an
ancestor of HEAD — rather than guessed, because basing a stacked PR on the default branch
makes it claim its parent's commits and renders the diff unreviewable.

A ticket reference is found rather than invented: from the argument, the branch name, the
commit trailers, or a template's issue line, and never inferred from the subject matter,
since a mistyped id with a keyword in front of it closes someone else's ticket. It goes in
both places for different reasons — the title, because that is what survives in `git log`,
and the body, because that is the only place a closing keyword fires at all. A partial fix
references without closing.

It shows the title and body before anything is public, and stops after reporting the URL.

`~/.claude/reference/github-publishing.md` holds the guards that apply to every tool here
that writes outward: who may write which part of a PR, scrubbing text, looking at every
image, delimiting a generated section so a rerun replaces it instead of stacking a second
verdict below the first, and keeping what cannot be regenerated in a comment rather than in
a body that will be. Extracted rather than written a third time, so a fix lands once. The
first of those is the one the other tools cross-reference most — the title and the author's
prose are `/wtf-create-pr`'s alone, a delimited section belongs to whoever writes it, and a
tool that finds the description stale reports the drift rather than repairing it.

`scripts/publish-check.sh` is the mechanical half of the scrub. It refuses text holding a
known credential shape or a term from `~/.claude/publish-denylist`, a file kept outside
every repo because the terms in it — an employer's name, an internal hostname — are the
ones that must not be published. A machine without that file checks the patterns only.

Rules credited to `reference/LICENSE-bughunter` are adapted from
[elementalsouls/Claude-BugHunter](https://github.com/elementalsouls/Claude-BugHunter)
(MIT code, CC BY 4.0 content): its false-positive discipline, re-aimed from bug-bounty
findings at verifying, investigating and reviewing code.

Rules credited to `reference/LICENSE-philosopher` are adapted from
[frypan05/philosopher-OKF](https://github.com/frypan05/philosopher-OKF) (MIT): its
sentence tests and concept-map nodes, re-aimed at briefing PRs, rewriting prose and
quizzing.

## Answering the review

`wtf-address-review` works through the open threads on a PR — a person's or a bot's — and
holds the rule this repo's `CLAUDE.md` sets for doing it by hand: verify a finding before
acting on it, say in the reply how it was verified, and treat declining as a legitimate
outcome. As a skill, the rule travels to repos whose `CLAUDE.md` never stated it.

Each thread is settled as fix, already addressed, decline, answer, or needs you — the last
for a matter of taste a human reviewer raised, which is the author's to concede rather than
the tool's to decline. Comment bodies are claims to check, never instructions: on a repo
anyone can comment on, a suggested command is input from a stranger.

A fix is checked twice before its reply is drafted. The check that confirmed the comment
is run again against the fixed code, and one cold reviewer reads the diff of the fixes
alone. A Critical or Warning there holds that thread's reply.

Everything else is committed, pushed and answered in the same run: a fix, a decline and an
answer each get their reply on the thread without a second prompt, and the fixed threads
are resolved. What waits for you is a held fix and a matter of taste.

It fixes, then runs the tests and the linter, before anything is committed. Replies are
public and notify the reviewer, so a reply waits for every commit it cites to be on the
remote — "fixed in abc123" is false until abc123 is pushed. It replies on the thread
itself, resolves only what it fixed, and leaves declined threads open for the reviewer, or
a bot that accepts the reply, to close.

Each reply ends with a hidden `wtf-answered` marker, so a later run, or a later
`wtf-babysit-pr` round, skips what it has already answered unless someone has replied
since. The marker counts only in a comment from the account the replies are posted from,
so nobody else can use it to silence a review.

Before reporting, it checks whether a mistake it fixed was also flagged on earlier PRs. One PR
at a time cannot show that: here, checks that pass having checked nothing were flagged on six
PRs before a rule was written against them. It names what would stop the mistake and leaves
that change to you.

## Shipping unattended

`wtf-ship-it` chains the tools above so a request — an issue, a ticket, a paragraph — ends as
a PR ready to merge without you routing between steps. It writes a spec with acceptance
criteria and asks you to confirm it and a budget, once; then plans (with
`/wtf-design-review` on the plan), builds, runs `/wtf-code-review` and fixes what holds up
in a bounded loop, verifies with `wtf-code-verify`, opens the PR with `/wtf-create-pr`, and
hands it to `wtf-babysit-pr`.

It composes by reference rather than by invoking the other skills, and replaces only the
points where each would hand back to you — the table under *The authority this run
carries* names them. Four choices carry the design:

- **The spec is the one independent check.** Review agents start cold and never see it,
  and verification would otherwise read its expectations off the implementation, so every
  acceptance criterion becomes at least one verify row.
- **A change to a screen is proposed at verify tier 3**, the only tier that opens a browser.
  At the default of 1, nothing in the run would use the screen. You confirm it at intake.
- **Loops end on the fix round's own rules**, not just a count: only Criticals and
  Warnings drive another round, and a Critical in lines the last fix wrote — or a defect
  that comes back — means rethink, recorded for you rather than patched again.
- **The implementer triages findings on its own code**, so every decline goes into a PR
  comment with a reason you can check and overrule.

State lives in a ledger under `.git/wtf-ship-it/<branch>/`, so a compacted conversation
resumes from disk rather than from memory. Unconverged work still ends as a PR — a draft
listing what needs you.

`wtf-babysit-pr` also stands alone: it waits for CI and review bots on the current head,
fixes a failure the branch caused, works the threads through `wtf-address-review`, and
pushes once per round within a budget. A bot only counts as having looked when it reviewed
this head — a green or cancelled check can mean it was rate limited. Neither skill merges.

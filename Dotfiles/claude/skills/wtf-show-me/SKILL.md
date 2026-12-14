---
name: wtf-show-me
description: >-
  Sketch the shape of a system, a change or a flow so it can be read at a
  glance — pseudocode, a call tree, a component tree, a shallow file tree, a
  diff of any of those, or Mermaid where the destination renders it. Also draws
  a real object from its parts (a line drawing, a cutaway) and a map of a real
  place. Use only when explicitly asked to show something rather than describe
  it: "show me how X works", "sketch this", "diagram this", "draw the flow",
  "what shape is this change", "a cutaway of a ball valve", "a map of this
  walk", "/wtf-show-me". Also read by /wtf-create-pr when a PR body needs the
  shape of a change. NOT for: something a real model drives, where a slider
  moves real numbers or a tour runs itself (that is wtf-simulate); a GIF or video
  that plays by itself (wtf-explainer); a chart or plot
  of data (dataviz); a whole dashboard (wtf-dashboard-design); or an ordinary prose answer nobody asked to
  see drawn.
---

# Show me

Pick the smallest view that makes the point, put it next to the short prose it
supports, and stop. The failure this skill exists to prevent is not an ugly
diagram — it is a correct one that nobody needed, drawn because drawing was
asked for. A picture that restates the paragraph above it costs the reader
twice: once to read the paragraph, once to discover the picture added nothing.

Everything here is drawn in advance. A page may step through its diagram a
part at a time, but each step is already drawn. **If a real model has to
compute what the reader sees** — a slider that moves real numbers, a tour that
runs and pauses — stop and use `wtf-simulate`, which builds a running
simulation. If nothing is computed, it belongs here.

## Pick by destination first

The forms are not interchangeable across destinations, and the way this fails
is silent: a Mermaid fence in a terminal is a screenful of arrow syntax where a
diagram was promised, and it looks like a rendering bug rather than a wrong
choice.

| Destination | What actually renders | Reach for |
|---|---|---|
| this conversation, a terminal | fenced text only — a Mermaid fence stays raw source | pseudocode, call tree, component tree, file tree, and diffs of each |
| a PR body, a `.md` file read on GitHub | GitHub renders a Mermaid fence | all of the above, plus Mermaid |
| a page opened locally | anything | one HTML file — see the last section |

## Then pick by what you are showing

Logic or an algorithm — pseudocode:

```text
on(save)
  if content is unchanged
    return cached result
  write new content
  return fresh result
```

Runtime control flow — a call tree:

```text
submitForm
  createSession
    persistPrompt
    launchAgent
  navigateToSession
```

UI structure — a component tree, carrying the state and module boundaries that
matter and nothing else:

```tsx
<SessionPage> (apps/example/src/routes/session.tsx)
  useSessionEvents()
  <SessionToolbar>
    <RunSkillButton> (packages/ui)
```

File responsibility, or a broad refactor — a shallow file tree:

```text
src/
├── commands/       # parses user actions
├── sessions/       # owns session state
└── transport/      # sends API requests
```

Two components talking, over time — Mermaid, where the destination renders it:

```mermaid
sequenceDiagram
    participant User
    participant UI
    participant Daemon
    User->>UI: choose command
    UI->>Daemon: send expanded prompt
    Daemon-->>UI: stream result
```

When most of the block is new, when omitted context would hide ownership or
order, or when the reader needs a copyable target shape — show the real code
in its own fence instead.

## A real object or a real place

How a valve works, where a part sits, the way to the trailhead: no fence can show
these. Read `~/.claude/skills/wtf-ui-design/references/drawing.md`, which has scripts
for a line drawing, a cutaway and a map. Take the plainest that answers the question,
usually `line`. The result is an SVG file: open it as it is, or put it in an HTML page.
The scripts download two packages and, for a map, OpenStreetMap's data, so they need a
network; the finished file does not.

"Never draw what you have not read" holds here too: look up the real parts and sizes,
and name the source. Where a wrong part could hurt someone, such as wiring or gas, say
that somebody in the trade should check the drawing.

## Use `diff` when the shape already exists

When the point is *what changed* rather than what is there, render the form
above as a `diff` instead of drawing two of them. These are the forms
`/wtf-create-pr` reaches for, because a PR is about a change.

A tree — file layout here; a call tree or a component tree diffs the same way:

```diff
 src/
 ├── commands/
+│   └── show-me.ts       # expands the slash command
 ├── sessions/
-└── transport.ts
+└── transport/
+    ├── client.ts
+    └── stream.ts
```

Pseudocode, for a state or control-flow change:

```diff
 on(save)
-  write content
+  if content is unchanged
+    return cached result
+  write new content
+  invalidate cache
```

A line that only gains a child is context, not a `-`/`+` pair.

## Rules

**Never draw what you have not read.** Every symbol and path is a real one,
taken from the file rather than from a plausible naming scheme; pseudocode may
paraphrase logic, but only logic you have read. A diagram
is read as *checked* in a way a sentence is not — a reader who would question
"it calls `launchAgent` next" accepts the same claim without a blink once it is
a node in a tree. So an inferred call tree is not a rough sketch, it is a
confident wrong map, and it is believed for exactly as long as it takes someone
to act on it.

**Keep only what answers the question asked.** Every extra call, file, prop,
state and boundary is a claim the reader has to check, and it competes with the
one that mattered. A tree that shows the whole module to establish where two
functions sit has hidden them.

**Say what you cut.** When keeping the view small means merging or dropping
something — two steps drawn as one box, a branch left out — say so in a line
beside it. A merged node reads as the real structure, so an unstated merge is
a wrong map too, just one drawn on purpose.

**One form, or two. Never all of them.** The menu above is a menu.

**If prose says it in one line, say the line.** Not everything asked as "show
me" wants a drawing; sometimes it wants an answer. Likewise, if a table with a
few columns says the same thing, give the table.

## When a fence is not enough

A visual UI, a layout, a side-by-side state comparison, a concept too dense for
Mermaid — write one focused HTML file: a diagram, an infographic, or a short
slide deck, whichever fits the point. Read
[`references/html-design.md`](references/html-design.md) first: the budget,
palette, type and connector rules a page needs to look designed. Match the
product's colours, type and spacing where it has them, use real labels and real
data, and make it work on a phone as well as a desktop. When the point is an
order that seeing everything at once would hide, let the reader step through
it: [`references/html-steps.md`](references/html-steps.md).

**Write it to this session's scratch directory, not the working tree.** A
`show-me-*.html` dropped in the repo turns up in `git status`, reads as
something the branch meant to add, and gets committed with it — a file in the
history of a change it had nothing to do with, when it was written to be thrown
away. Check the render as the design reference describes, then hand it over:

```
Bash(open <scratch>/show-me/{topic}.html)
```

`open` puts it on this machine's screen only. If the user may be following
from another device — the session offers a tool for sending them a file, such
as `SendUserFile` — send the HTML with it as well; that reader is on a phone,
which is why the page has to fit one.

One file, no build step, no CDN — it has to open from `file://` on a machine
with no network. If it wants a framework, the subject has outgrown this skill.

---

Adapted from the `show-me` skill in
[humanlayer/skills](https://github.com/humanlayer/skills) (MIT — see `LICENSE`);
the two references credit a second MIT source at their own feet.

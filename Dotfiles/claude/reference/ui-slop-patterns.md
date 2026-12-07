# UI Slop Patterns

What machine-built interfaces do that a careful designer's do not. The `ui` lens
reads this to review a change, and `wtf-ship-it` reads it before building
anything a user sees. The catalogue describes the patterns; what to do about
them belongs to whoever is reading.

The test for every element: **does it tell the user what state they are in,
where they are, or what to do next?** An element that does none of those is
decoration, and needs a reason to stay.

The project's own design wins. A pattern below that the project's components,
tokens or existing screens already use is its idiom, not slop. Only something
the change introduces can match.

## The interface says something false or useless

These mislead or cost the user something, so each can be a defect.

- **Leakage from the brief.** Copy that describes how the thing was built or
  where it runs, rather than the user's task: "Processed locally in your
  browser" on an internal tool, "Built with React", a tagline lifted from the
  ticket. The cause is the builder's own instructions reaching the screen: a
  spec says "runs client-side" and the header says so.
- **The system's view instead of the user's.** State named the way the server
  sees it ("Not processed yet", "In the queue"), or a label built from a field
  name (`[Save 3 contacts as known people]` from `relation: known`). Name things
  by what the user does: notifications, not webhook config.
- **Badges on a state that never changes.** `ACTIVE` on a profile that is always
  active while signed in, `VERIFIED` on the app's own logo, `LIVE` or `SYNCED`
  on data fetched once. A badge marks a state that is not the default and can
  change: `Disconnected`, `Error`, `Syncing (3 left)`. Its condition being
  constant in the code is the evidence.
- **Motion with nothing behind it.** A pulsing dot or spinner on something that
  is not in progress. Animation reports work in flight or answers the user's
  own action; otherwise it claims activity that is not happening.
- **Emoji in controls and headings.** `🚀 Fast performance`, `✨ Smart
  workflows`. Screen readers read them aloud ("rocket"), and they stand in for
  an icon set the project may already have.
- **A hint that repeats its control.** `[Add a reference]` with "Add a reference
  to something whose value you know" beside it. Rename the control so the hint
  is not needed: `[Add a known value]`.
- **An instruction as a disabled button's label.** `[Select items to import]`.
  The action loses its name while disabled, and the label changes under the
  user when it enables. Keep the action's name; say what is missing nearby.
- **Sales copy in a product screen.** Elevate, supercharge, unleash, empower,
  seamless; "It's not just a dashboard, it's your command center"; several
  slogans on a sign-in page. A screen names what is there: "Projects", "Open
  tasks". `wtf-humanize-text` §12 and §16 list the words.

## The generated look

Defaults that appear whatever the subject. Each is legitimate when the brief or
the project asks for it; unasked, it is taste, never a defect.

- **Eyebrows.** A tiny uppercase, letter-spaced or monospace label above every
  heading or card (`01 — OVERVIEW`, `// SYSTEM STATUS`). Monospace is for real
  code, paths and serial numbers.
- **Numbering that is not a sequence.** `01 / 02 / 03` on items with no order.
- **The card kit.** Everything in identical rounded, bordered, shadowed cards on
  an even grid, and cards nested inside cards. Spacing, rules and type size can
  separate content without a box.
- **The default palette.** An indigo or violet accent (`#6366f1`, `#8b5cf6`,
  Tailwind `indigo-500`/`violet-500`), diagonal gradients, blurred colour blobs
  behind content, glow, glass (`backdrop-blur`) panels.
- **The over-correction.** Avoiding the above by reaching for the next default:
  cream paper background, a high-contrast editorial serif with a monospace
  partner, terracotta, clay or sage accents.
- **Entrance motion on everything.** Every section fading and sliding up, a
  hover lift on every card. Motion nobody triggered draws the eye; one deliberate
  moment, or none, is the norm.

Adapted from birep's "LLM UI Smells" gist
(<https://gist.github.com/birep/bb865b2799d3f86d55fde62d7911afbb>), which has no
licence. Its ideas are restated here in this repo's words.

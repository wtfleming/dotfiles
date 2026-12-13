# UI Slop Patterns

What machine-built interfaces do that a careful designer's do not. The `ui` lens
reads this to review a change, `wtf-ship-it` reads it before building
anything a user sees, and `wtf-ui-design` and `wtf-demo-video` read **The
generated look** for the look to avoid. The catalogue describes the patterns; what to do about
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
  where it runs, rather than the user's task: "Processed locally on your
  device" on an internal tool, "Powered by Postgres", a tagline lifted from the
  ticket. The cause is the builder's own instructions reaching the screen: a
  spec says "runs client-side" and the header says so.
- **The system's view instead of the user's.** State named the way the server
  sees it ("Pending ingestion", "Awaiting worker"), or a label built from a
  field name (`[Move 4 orders to HELD]` from `status: HELD`). Name things
  by what the user does: notifications, not webhook config.
- **Badges on a state that never changes.** `ONLINE` beside the signed-in
  user's own name, `VERIFIED` on the app's own logo, `LIVE` or `SYNCED`
  on data fetched once. A badge marks a state that is not the default and can
  change: `Offline`, `Failed`, `Uploading 2 of 5`. Its condition being
  constant in the code is the evidence.
- **Motion with nothing behind it.** A pulsing dot or spinner on something that
  is not in progress. Animation reports work in flight or answers the user's
  own action; otherwise it claims activity that is not happening.
- **Emoji in controls and headings.** `⚡ Instant sync`, `🎯 Goals`. Screen
  readers read them aloud ("high voltage"), and they stand in for
  an icon set the project may already have.
- **A hint that repeats its control.** `[Link]` with "Link this record to
  another record" beside it. Rename the control so the hint is not needed:
  `[Link to record]`.
- **An instruction as a disabled button's label.** `[Choose files to upload]`.
  The action loses its name while disabled, and the label changes under the
  user when it enables. Keep the action's name; say what is missing nearby.
- **Invented proof.** Customer logos, quotes, star ratings, user counts or
  uptime figures that nobody supplied. They are claims, and readers act on them.
  The evidence is that the brief and the repo hold no source for them.
- **Sales copy in a product screen.** Elevate, supercharge, unleash, empower,
  seamless; a line claiming the product is "more than" what it plainly is;
  several slogans on a sign-in page. A screen names what is there:
  "Projects", "Open tasks". `wtf-humanize-text` §12 and §16 list the words.

## The generated look

Defaults that appear whatever the subject. Each is legitimate when the brief or
the project asks for it; unasked, it is taste, never a defect.

- **Eyebrows.** A tiny uppercase, letter-spaced or monospace label above every
  heading or card (`02 · SETTINGS`, `// NETWORK`). Monospace is for real
  code, paths and serial numbers.
- **Numbering that is not a sequence.** `01 / 02 / 03` on items with no order.
- **The card kit.** Everything in identical rounded, bordered, shadowed cards on
  an even grid, and cards nested inside cards. Spacing, rules and type size can
  separate content without a box.
- **The default palette.** An indigo or violet accent (`#6366f1`, `#8b5cf6`,
  Tailwind `indigo-500`/`violet-500`), diagonal gradients, blurred colour blobs
  behind content, glow, glass (`backdrop-blur`) panels.
- **The usual emphasis.** Gradient-filled headings, a coloured bar down one side
  of a rounded card, a row of big numbers with small labels under the hero.
- **The stacked-band skeleton.** A huge heavy headline top left with a paragraph and
  a button under it, then full-width bands of flat colour, each with its heading on
  the left and text on the right, flat vector drawings, and a last band repeating the
  first action. A new font and palette do not hide it.
- **The over-correction.** Avoiding the above by reaching for the next default:
  cream paper background, a high-contrast editorial serif with a monospace
  partner, terracotta, clay or sage accents.
- **The soft default.** Every page a pastel or chalky ground, dark text tinted to match
  and one muted accent, whatever the subject. It is the safe way to avoid being garish.
- **Entrance motion on everything.** Every section fading and sliding up, a
  hover lift on every card. Motion nobody triggered draws the eye; one deliberate
  moment, or none, is the norm.

Adapted from birep's "LLM UI Smells" gist
(<https://gist.github.com/birep/bb865b2799d3f86d55fde62d7911afbb>), which has no
licence. Its ideas are restated here in this repo's words.

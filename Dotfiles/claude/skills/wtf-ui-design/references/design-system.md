# Save the design system, and start the next screen from it

Each project gets its own: never start one from another project's. Take it from the page as built, not from the
contract, and only what the page uses.

- **The values**, where the stack keeps them (a theme file, a Tailwind config), or else `tokens.css`: colours by
  role, type sizes and weights, spacing, corners, line weights, motion times. Each value once.
- **The components** the page has (button, link, field, table, header), each with its states, in the project's own
  form or else `components.css`. Nothing the page does not use.
- **`DESIGN.md`**, about a page, with these headings in this order, which other tools also read: Overview (the idea,
  how strong it is, where the signature may and may not appear), Colors, Typography, Layout, Shapes, Motion, Voice,
  Components, Do's and Don'ts. Say what each is for and point to the values; do not copy them. Link it from the
  project's `CLAUDE.md`, or nothing will read it.
- **How another page opens.** The first page's opening is usually its own, so the next one needs a header and a way
  to begin. Build those parts and look at them on a stub page with the next page's real words. A part that is
  described but not built is a guess. Check that the parts work away from where the first page put them, and that no
  two rules fight, such as "one very large line" and two large sizes side by side.

Then make the approved page use those files, and check that it looks the same as before.

## The next screen

Read `DESIGN.md` and the values first. The look is settled, so the sketches in step 3 differ only in composition and
what leads. A screen with one obvious layout needs no sketches. Use the saved values: a new colour or size is added
to the system and reported, never slipped into the page. The signature is quieter on a working screen than on the
landing page. Give the critic a screenshot of an approved page and ask whether both belong to one place, and whether
the new one is only a copy.

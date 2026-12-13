# Designing for the web

Read before step 3. The numbers are starting points. The contract or the project's design system overrides
them, except where the line is about access or honesty.

## What the page is built around

For a page with a visitor who wants something. The visitor's job decides where the action goes, which sections
belong, and how the page ends. A text-beside-picture hero, a row of figures, three steps and an email band is how
software pages look, and wrong for nearly everything else. Where a page fits several rows, take the one that
matches its one action and borrow single sections from the others.

| Job | The action | Sections that belong | Ends with |
|---|---|---|---|
| **Sign up** (software, API) | start, in the nav and first screen; for a developer tool, the install command | the product doing its work, a code sample, pricing, questions | the same action, short |
| **Try** (app, game) | a download per platform, under the headline | the main screen or key art, named moments shown in screens | the download, beside one last screen |
| **Buy** (a product) | the thing with its price and options | it in use, up close, how it is made, delivery and returns | the offer again |
| **Book** (restaurant, class, clinic) | next free times or a date picker, near the menu too | the room or the food, menu or timetable with prices, getting there | hours, address, booking |
| **Visit** (shop, gallery, venue) | today's hours and the address | what is on now, what is next by date | how to get there |
| **Attend** (event) | tickets, with the date and place as the headline | line-up, schedule, ticket types, travel | tickets or questions |
| **Hire** (studio, freelancer) | plain contact details | the work, one project opened up, what they do | contact details |
| **Join** (club, community) | "your first visit" | what a session is like, when and where, membership prices | the first visit |
| **Subscribe** (newsletter, podcast) | the email field or the latest episode, in the first screen | a real issue, who makes it, the archive | the archive, or the field again |
| **Listen** (band, film, publication) | the new release, with its links side by side | the release, dates, earlier work | dates or catalogue |

The first screen shows **the thing itself**: the room, the cover, the running product. A stranger should know what
the place or product is at a glance, before reading and before being asked for anything. A picture of the product is
a real screenshot, or the real interface built in HTML. **With no pictures**, lead with type, a fact set large (the
date, the price, the menu), or a drawing that shows what a photo could not, such as how the thing comes apart. Ask
for photos in the report, and never leave grey boxes where they would go. A page with three facts is a short page,
not a padded one. Let something show at the bottom edge of the first screen, so nobody takes it for the whole page.

## Operate and read

- **Operate**: the main task is visible without scrolling, one primary button a view, and the familiar control
  beats a clever one. Dense is fine; unlabelled is not. Destructive actions ask first or can be undone.
- **Read**: 60 to 75 characters a line, a way to see where you are in the whole, headings that make sense read on
  their own, and code that can be copied.

## Words

- The headline says what it is, in words a stranger knows. The clever line can go second.
- Try the copy on a business in another trade. If it still fits, it says nothing: put in a fact, not a synonym.
- Use each device once on a page: a two-fragment heading, "X, not Y", a joke at the end of a paragraph.
- A button names its result: "Save changes", "Book a table". It keeps that name in the dialog and the toast.
- A link says where it goes. "Learn more" and "Explore" say nothing.
- Errors say what went wrong and what to do next. Empty screens say what will be here and how to start.
- One admitted limit ("Mac only", "closed Mondays") earns more trust than another benefit. It must be true.
- Sentence case, unless the project does otherwise.

## Type, colour, space

- Choose a face for what it says about the subject. Two families at most, and a third only for real code. Load
  the weights you use, with `font-display: swap`. Self-host where the project allows.
- Words meant to be read run level. Text on its side or along a curve is decoration.
- Make the steps between sizes obvious. Body is 16px or more. Very large headings are set tighter, never below
  -0.04em. Use `text-wrap: balance` on headings and tabular figures in columns.
- Pick how strong the colour is before which colour. Quiet, firm and loud are each right somewhere: full-strength
  colour, near-black, plain white, one hue over the whole page, or hardly any colour at all. A pale tinted ground with
  dark tinted text is a good choice for some subjects, and a habit when it turns up on every page.
- Name colours by role, and give each a job before a value. One accent, kept for the action and what is selected.
  Tint greys toward the palette. On a coloured ground, mix secondary text from that ground, not from grey.
- Contrast: 4.5:1 for text, 3:1 for large text and for the edge of a control. Colour is never the only signal.
- No lines, joints or texture behind words, even when the contrast passes. Clear the pattern where the text sits.
- More space above a heading than below it. Groups are tight inside and far apart. Sections need not share a height
  or a layout, and a box needs a reason.
- Draw icons from one set at one weight. Never emoji, and no stock-style illustration of people or places.

## Drawings

Aim for clean: few shapes, each one right. Looking at the render and patching it adds detail but seldom mends a
drawing that started wrong, so get the shape right first and start again when it is not.

1. **Plan it in numbers.** Pick one view, usually straight from the side, and keep every object in it. List the real
   object's parts and their sizes relative to each other, then place them on a grid in the `viewBox`.
2. **Build from simple shapes.** Rectangles, circles and short paths on round coordinates. Mirror and repeat with
   `<use>` and `transform`. Parts that join overlap, so no gap shows. Long freehand curves are where drawings go
   wrong.
3. **Test the outline.** Fill it all black and screenshot it at 100px. If it cannot be named without its label,
   throw it away and draw a second version from a new plan. Do not patch it. Do the same if it could be taken for
   something rude or grim: long rounded upright shapes are the usual culprit.
4. **Shade with three tones a material**: base, shade and light, as crisp shapes. One light direction for the whole
   scene. Never darken every edge. Gradients only for something round and shiny, and a shadow where it stands.
5. **Add only the details that identify it**: the drill's chuck and trigger, the mixer's drum ring and wheel. Keep
   one corner radius and one line weight across the set.
6. **Look at it large**, alone, for parts that float, gaps and wobbly edges. Three rounds at most. Then place it.

Code-drawn scenes drift cute: plump shapes, toy proportions, a bubbly headline face to match. That suits a few
subjects. For the rest, use the real object's proportions and plain lettering. Where the weather or season is yours
to choose, show the place at its best.

## Motion

On a page that persuades, motion that shows what the thing does can say it faster than the headline: tools leaving a
wall, a file being read line by line. Build it around the subject, not around sections fading in. On a screen people
work in, motion only answers the user or reports progress, and the more often an action is repeated, the less it
should move. Use less than you first think of: one small movement, over in a second or two (a photo's slow settle may take five), and then
the page is still. The picture must be worth looking at with no motion at all. Nothing crosses words, bounces or hides the
headline or the button until it has finished. Nothing loops beside text someone is reading. Content is visible
without it: no section waits on a scroll to appear, and the page reads with JavaScript off. Name the properties in a
transition, and honour `prefers-reduced-motion`.

Pick by what the page has, and use one on a page, or none:

| Technique | Good for | How |
|---|---|---|
| **Settle** | one real photo, large: a place, a room, a product | starts 5 to 8% too big and eases to its true size over 5s, so it ends sharp. Set `transform-origin` on what matters in the picture |
| **Closer** | a photo further down | grows up to 12% as the reader scrolls it through the window, and stops when they stop |
| **Before and after** | a repair, a redesign, an edit | one picture wiped over the other with `clip-path: inset()`, best with a slider the reader drags |
| **Draw a line** | a route, a chart, a signature, the link between two things | `pathLength="1"`, then `stroke-dashoffset` from 1 to 0 |
| **Move one part** | a code-drawn object | turn the mixer's drum or swing the lid with `transform-box: fill-box`. Zooming into a drawing only shows how few details it has |
| **Grow from here** | a thumbnail opening to its page or dialog | a view transition, with the same `view-transition-name` on both |

```css
.frame { overflow: clip; }
@media (prefers-reduced-motion: no-preference) {
  .settle img { animation: settle 5s ease-out both; transform-origin: 70% 40%; }
  @supports (animation-timeline: view()) {
    .closer img { animation: closer linear both; animation-timeline: view(); } /* timeline after the shorthand */
  }
}
@keyframes settle { from { scale: 1.08; } }
@keyframes closer { to { scale: 1.12; } }
```

Animate `transform`, `scale`, `translate`, `opacity` and, for small areas, `clip-path`. Never zoom a picture that
has text in it. Anything that starts by itself and runs past five seconds beside other content needs a pause control
(WCAG 2.2.2). Scroll-driven animation reached every major browser only in October 2026, so the page must be right
without it.

## Being found

For any page strangers should find through a search engine. Skip it for screens behind a sign-in.

- **Use the visitor's words.** The title and main heading say what it is and, for a place, where: "Boxing for
  beginners in Hexley". A clever headline can be bigger, but the plain one is the `h1`.
- **Title and description** are written for this page alone, from its facts, as the two lines someone will read in a
  list of results.
- **Words are real text**, in the HTML before any script runs. Never in a picture, a canvas or CSS `content`.
- **Links** are `<a href>` whose words say where they go. A picture that says something has `alt`.
- **Structured data** (JSON-LD) where Google has a type for the subject: a local business with its name, address and
  hours, an event, a product, a recipe. Only facts that are also visible on the page. Never a rating nobody gave.
- **For the whole site**, put in the report what the page cannot do alone: a sitemap, one address for each page, and
  no `noindex` left over from testing.

Don't bother with a keywords tag, a word count or repeating phrases: Google says it ignores the first two, and the
third counts as spam. Nothing here promises a ranking. Say so if asked.

## Interface rules

- **Elements**: `<button>` for actions and `<a>` for places. Headings in order. An icon button has a name.
- **Focus**: visible on everything, and not hidden under a sticky header. Dialogs take focus and give it back.
- **Forms**: a real label on each field, the right `type` and `autocomplete`, paste allowed, the error beside its
  field, focus on the first error. Submit stays enabled until the request starts, and then shows it is working.
- **Touch**: main targets about 44px, 16px text in inputs so iOS does not zoom, nothing that needs hover.
- **Content**: try the longest name, an empty list, one item and a thousand. Flex children need `min-width: 0` to
  shrink.
- **Images**: width and height set, `alt` that says what matters (empty when decorative), lazy below the first
  screen and never on it.
- **Page**: a title, a description, `lang`, the viewport tag, `color-scheme`, `theme-color`, an icon for the tab,
  and an image for when the link is shared. Filters and tabs live in the URL. Never disable zoom.

## The checker

`scripts/check.mjs` renders the page at each width, saves a screenshot of every screenful, and reports sideways
scroll, text that spills or collides, low contrast, crowded tap targets, focus that cannot be seen, broken images
and exceptions. Without `--widths` it also tries every 40px from 320 to 1920 for sideways scroll. It needs
Playwright, which goes in the scratch directory and not in the user's project.

```bash
mkdir -p "$SCRATCH/check" && cd "$SCRATCH/check"
[ -d node_modules/playwright ] || { npm init -y >/dev/null && npm i -D playwright && npx playwright install chromium; }
node ~/.claude/skills/wtf-ui-design/scripts/check.mjs <url or file.html> --out shots
```

Run it from any directory that already has Playwright, with full paths for the page and `--out`.

Add `--search` for a page strangers should find: it looks for what *Being found* asks for. On a finished page, run it
again with `--browser webkit` (Safari's engine) and `--browser firefox`, after `npx
playwright install webkit firefox`. Their screenshots are saved beside the others: compare them.

`--widths 1440` is enough for a sketch, and `--widths 700,320` is worth a run on a finished page. Add `--dark` for
a second run when the page has a dark theme. Exit 1 means findings, and exit 2 means nothing was checked. Use a
server for anything that loads modules or data.

It sees the page as it first loads, and it cannot see clipped artwork or drawings that collide. Open menus,
dialogs, errors, hover and the other states are yours to look at. A label over a progress bar can be reported as
spilling: settle that from the screenshot.

Adapted in part from Hallmark (the job table), taste-skill (the copy tests) and Vercel's Web Interface Guidelines
(the interface rules), restated in this repo's words. `Dotfiles/claude/README.md` has the links.

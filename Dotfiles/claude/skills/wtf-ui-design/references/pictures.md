# Pictures and motion

## Photo or drawing

Choose by what the visitor needs to believe. To trust a person, a place, food or workmanship they need to see the
real thing, so plan for photos. Draw what a photo cannot show, such as how it works or how to get there, and where
the subject is playful or the drawing is the point.

- **The client's own photos come first.** Ask for them by name. A shot list in the report beats "we need photos":
  who or what, doing what, from where, in what light, which way up, and which slot on the page it fills. "Nell at an
  open panel, from the side, daylight, not looking at the camera. Upright, first screen."
- **Stand-ins**, until they arrive, come from a source with a clear licence (Wikimedia Commons lists one for each
  file). Record the file, author and licence. Say on the sketch and in the report that they are stand-ins: a
  stranger must never pass for the firm's own staff, and a borrowed picture never passes for their work.
- **Design for an ordinary phone photo**, because that is what will come. Crop hard, grade the set alike, and let
  the page still stand if the picture is only fair.
- **Choose the photo for its crop.** Try it at the slot's real shape, wide and phone, before designing round it. Keep
  the face and the hands at work in frame, and pass over one with another firm's name on the clothes or a setting that
  is wrong for the client, such as an office ceiling for someone who wires houses.

## Choosing a drawing style

Flat and cartoon-like is one style among several, and the one code falls into by itself. It is right for plenty of
sites: food, children, clubs, games, anything playful. Choose it on the tone board because the subject wants it, never
because it is what came out. Say in the contract which style it is and why, and when the last few pages made for this
user were all in one style, give at least one of the three directions another.

The others, and what each suits, are in [styles.md](styles.md): a realistic render, a service-manual print, a line
drawing, a cutaway, a screen print and a real map.

Two other skills make pictures for a page as well:

- `~/.claude/skills/wtf-procgen/SKILL.md`: an invented landscape, map or creature, for games, the outdoors and playful
  subjects. Use a still unless the movement is the point.
- `~/.claude/skills/wtf-explainer/SKILL.md`: a short film of how something works, for a section further down. Place the
  MP4 with `controls` and its finished drawing as the poster, so it does not start by itself.

## Flat drawings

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

Flat scenes drift cute, and the cause is mostly too little true information: parts as plain rectangles, with nothing
showing how they are made or joined. Colour and a straight-on view matter less. Where the subject is playful, enjoy
it. Elsewhere use real parts at real sizes, fine lines of more than one weight, one hard shadow that follows the
shape, and plain lettering, or use another style. Gradients on a flat drawing look fake, and a thick even outline
makes it more of a cartoon. Where the weather or season is yours to choose, show the place at its best.

## Motion

On a page that persuades, motion that shows what the thing does can say it faster than the headline: tools leaving a
wall, a file being read line by line. Build it around the subject, not around sections fading in. On a screen people
work in, motion only answers the user or reports progress, and the more often an action is repeated, the less it
should move. Use less than you first think of: one small movement, over in a second or two (a photo's slow settle
may take five), and then the page is still. The picture must be worth looking at with no motion at all. Nothing
crosses words, bounces or hides the headline or the button until it has finished. Nothing loops beside text someone
is reading. Content is visible without it: no section waits on a scroll to appear, and the page reads with
JavaScript off. Name the properties in a transition, and honour `prefers-reduced-motion`.

A scene that the reader's scrolling drives has its own rules, in [scroll-scene.md](scroll-scene.md), and is built only
when the user asks for one.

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

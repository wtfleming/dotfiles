# Drawn films

`index.html` draws each frame again from nothing with `ink.js`, whose header and comments are the
reference. `film(look, shots)` is the last line. Open the page in a browser to watch it, or with `?t=3.5`
to hold a frame. The starter can be seen in all three looks with `?look=newsprint` and `?look=scratch`.

## The looks

| Look | What a mark is | Suits | Draw for it |
|---|---|---|---|
| `paper` | a cut or torn piece with grain and a shadow | fables, warmth, jokes, anything told to a child | few, big, simple pieces, overlapping. `torn` for hills, water and smoke, scissors for things people made. `lift` for what is near |
| `newsprint` | a dot: black for tone, one warm ink | memory, crime, news, anything that claims to have happened | in greys, with **one** thing in orange. Nothing thinner than two dots (0.15 units) survives |
| `scratch` | a white cut in a black board | night, dread, storms, the sea, animals | light, not objects. Leave at least half the board black. Give a dark thing an `edge` |

- A look is a way of making marks and not a palette. Change the colours freely, and write
  `film({ name: 'newsprint', spot: '#2c7fb0' }, ...)` for another board or ink. The spot plate prints where a
  colour has more red than blue, so draw in orange whatever ink it is printed in.
- One look for a whole film, unless the change of look is the turn of the story.
- The picture must work as black shapes first. Check `sheet-grey.png`.

## Moving

- `hold` is how many frames each set of marks lasts. At 3, the print shivers eight times a second as if each
  drawing were made by hand. At 1 it boils, and at 24 it looks frozen.
- For a handmade feel, move the figures on the same beat: `i = i - i % 2` at the top of the shot.
- Build a figure from `place()` inside `place()`: the boat, the man in it, his head on him. A pose is then
  one row of numbers, and `keys()` goes between rows.
- `elbow()` finds the joint for a hand that has to be at a point, so set the hand.
- Put far things first. Give the near ones more travel and the far ones less.
- For 9:16, `WIDE` is about 5. Place things again for it; nothing reflows by itself.

## Adding a look

When none of these is the one, write it in `ink.js` next to the others. Settle these six before any code:

1. **The tool and the surface**, named: "a soft brush with one load of ink on wet paper".
2. **The mark:** what one touch leaves, how long, how wide, what makes it vary.
3. **The edge:** how a shape ends. Cut, bled, lost, outlined?
4. **Tone:** how it gets darker. More marks, bigger, crossed, layered?
5. **What it can never do.** No greys, no outlines, no curves. This is most of what makes it itself.
6. **How it moves:** what changes from one drawing to the next, and what stays.

`paper` shows how to draw each shape directly. `newsprint` and `scratch` show how to draw plainly into `draft`, read
it back with `readDraft()` and print it as marks. Take every random choice from `hash()`, with `drawing` in it
if it should shiver and without if it should hold. Compare a still at full size with a photograph of the real thing.

---

The idea of describing a look by its tool, mark, edge, order and motion is from anidoodle by Alex Greenshpun
(<https://github.com/alexgreensh/anidoodle>, Apache-2.0). The code and the looks here are our own.

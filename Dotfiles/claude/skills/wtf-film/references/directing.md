# Directing

## The story first

A gorgeous film in which nothing happens is a screensaver. Even at ten seconds:

- **Say the change in two words with an arrow:** "built → alive", "his → everyone's". A list of scenes
  is not a change.
- **Say it in three sentences:** who wants what, what they do, what it costs or brings.
- **Name the frame where it turns.** Something inside the story causes it. Give it the most room.
- **Bring one thing back changed.** Show it early without comment, and again at the end. The viewer finds it,
  and that is the pay-off.
- **For every shot, ask what changed.** If the answer is the camera or the style, cut the shot.

Then time it for someone who sees it once and does not know what is coming:

- List what the viewer must take in, shot by shot. Each is a **read**: time to find it, to understand
  it, and to let it land. Small, dark and far off takes longer.
- One read at a time. A cause and its reaction go one after the other.
- Fast actions, slow meanings. A blow can take three frames if what it means then gets a second.
- Before a read, put the eye there: something moves, lights up, or a character looks at it.

## Find the picture first

A film is remembered as one or two pictures. Find them before the plot. Answer these about the
idea, and write down whatever is surprising:

1. What is the biggest thing here, and the smallest? Can they share a frame?
2. What would this look like if it were an animal, a building, weather?
3. What is the moment just before it happens? Just after?
4. Where does nobody put a camera?
5. What is the wrong size, the wrong place or the wrong number of?
6. What could be shown only by its shadow, its reflection or what it did to the room?
7. What is the feeling, and which real place has it?
8. What does everyone else show? Cross it out.

A good picture passes these: you can describe it in one sentence; a child could draw it; it
still works small and grey; it asks a question; it could not belong to another film.

## A real thing

A model built from memory can pass as a still and fail as soon as it moves. Before modelling a real
animal, person, machine or place:

1. **Find three or more stills** from different sides, for its shape, its proportions and what its surfaces are like.
2. **Find a clip of it moving**, and turn it into pictures: put it in `reference/`, so your own strips do not
   write over it, and run `~/.claude/skills/wtf-demo-video/scripts/review.sh strip reference/clip.webm 2-5`. Try Wikimedia Commons
   and the Internet Archive. If there is no clip you can download, ask the user for one, or use a near relative and say so.
3. **Write down what moves with what**, a row for each part you will build:

   | Part | Hangs on | When it moves | What stays still |
   |---|---|---|---|
   | beak and eyes | the head, stiffly | with every turn of the head | their place on the head |
   | head | the neck | in quick turns, then holds for a second or more | the body |

   The second column is your tree of `joint()`s. A face built beside the head, and not on it, drifts off it.
4. Keep the strip. Compare yours with it in step 5 of the skill.

References are for facts. Don't put one in the film, or copy its framing, unless its licence allows that.
Say early if the kit cannot do the subject (`blender.md`, limits): a stylised bird that moves like a bird is
better than a realistic one that does not.

## Three looks

Build that moment once, roughly, with one framing. Then make it three times. Each look changes
the kind of world: how light works, what things are made of, how much is drawn, how it moves.
Three colour schemes of one look are one look. Include one you expect to lose.

For each, write a line: "ink on wet paper, two colours, moves on every third frame". If the line
would fit a hundred films ("cinematic, moody"), it is not a look yet.

## A named style

Copy the reasons, not the surface. Make a row for each device you plan to use:

| What they do | Why it works | What in our story can do that job | How ours differs |
|---|---|---|---|
| holds a still frame for seconds while a phone rings | dread, and it costs nothing to draw | the lift that does not arrive | ours ends with the lift opening |

Leave their characters, logos, names, music and exact shots alone. A row whose last column is
empty is a copy.

## Light, in this order (lit look)

Turn everything off and add one at a time. Render a still after each.

1. **Main light.** One, large, from the side or behind the subject rather than beside the camera.
   This is the whole mood. Get it right alone.
2. **The dark side.** Decide how dark. Let the `sky()` lift it a little, in a colour that is not
   the main light's. Dark is allowed.
3. **Edge.** A small lamp behind the subject, on the dark side, only as strong as it takes to
   separate the subject from the ground. Check where else it lands: one near a wall draws a hard
   wedge of light on it.
4. **Ground contact.** A soft dark patch where things touch the floor. Without it they float.
5. **Background.** Last, and dimmer than the subject. If the eye goes there first, it is too bright.

- Give each material its own roughness. One roughness everywhere reads as plastic.
- Something that glows is pale in the middle and coloured at its rim, as a flame is. Its light
  should fall on what is next to it: put a `lamp()` there.
- In the toon look the three tones are the light. Keep one `key` direction for a scene, make the
  shade a different hue and not just a darker one, and keep outlines for figures, not scenery.

## Camera

- Lens: 18 to 24 close and low makes things huge and near. 35 to 50 is a person standing there.
  85 and up flattens, and is for faces and objects.
- A camera move has a reason: it follows, it reveals, or it arrives. Otherwise hold still.
- Work out how far the figure travels, with its arms up and anything it holds, and frame for that.
- Keep the direction of travel the same across a cut, unless the turn is the point.
- Show how big something is: put a thing of known size next to it.

## Action

- Wind-up, blow, follow-through. The wind-up is longest, the blow is 2 to 4 frames, and the
  follow-through overshoots and settles. Give `keys()` a different ease for each part.
- Write down three or four **different** poses for a move before animating it: crouch, stretch,
  tuck, land. If two look alike as black shapes, change one.
- Weight shows in what the thing does to the world: dust, a dent, a shake two frames long, a
  hold after the blow.
- Frames made this way have no motion blur. Sell speed with stretch, a smear shape for a frame, dust
  or streaks.
- Drawn animation changes pose on every second or third frame. `i - i % 2` does that to a figure
  while the camera stays smooth.
- Full-frame white or red flashes are the quickest way to fail the flash check. One is plenty.

## Joins and colour

- For each join, ask: **would a plain cut be just as good?** If so, cut. A fancier join has to
  carry something across: a shape, a direction, a sound, an object.
- Change the subject's size by at least 1.3 times across a cut, or its angle clearly. Less looks like a mistake.
- Cut on movement. Start the next sound slightly before its picture.
- Give each shot one main colour, and write them in a row before building. The row should change
  where the story does. `review/colours.png` shows what you got.
- Hold the last picture longer than feels right.

---

The picture questions, the three looks, the light order and the removal test for joins are
restated from Unparalleled Motion Design by Subhradeep Sarkar
(<https://github.com/Phantom-Con-Artist/unparalleled-motion-design>, MIT, see `LICENSE-umd`).
The story rules follow anidoodle by Alex Greenshpun (<https://github.com/alexgreensh/anidoodle>,
Apache-2.0), and the reads follow ClaudeAnimationBase by John Heibel
(<https://github.com/JohnHeibel/ClaudeAnimationBase>, MIT), both in our own words.

# Building a scene

## The order

Each step reads the maps of the ones before it, so do them in this order and look after each. When
the picture is about a road or a town, place that first and keep hills, water and trees off it, or it
gets whatever room is left.

1. **Palette.** Pick 12 to 30 colours and put them in one object. Grade them together with
   `gradeColour`. Make darks and lights with `hueShiftTone`, not by scaling. Changing the
   mood later is then one line.
2. **Land.** Heights from noise, then cut into a few flat levels. Flat levels with a wall between
   read as land. A smooth height map reads as fog.
3. **Water.** Choose the share of water and use `levelCut`. Get distance to the shore
   everywhere with `chamferDistance`. Foam, beaches and shallows all come from that one map.
4. **Where things may go.** Keep one map of what is already there: a house, a road, a field.
   Place the big things first. People change the land, so level the ground under a town
   before you place its houses.
5. **Things.** `poissonPoints` gives even spacing. Slow noise decides where they are
   thick. Filter by the map from step 4.
6. **Life.** A few things that move with a purpose. Three deer beat thirty dots.
7. **Light.** The hour, then lamps.
8. **Weather.** Last, because it goes over everything.

Within a frame: ground, shadows, things from back to front, smoke and birds, cloud shadows and fog, the
light of the hour, then whatever glows. A lamp drawn before the light of the hour is dimmed with the
rest.

## From above, in pixels

- **Lift each level** by a few rows and fill the wall under it. The nearer row overwrites the
  further one, so paint from the top of the picture to the bottom.
- **Keep a depth map.** Store the land's row for each pixel as `frame.z`, and pass `z` to
  `blitSprite`. A deer then goes behind a cliff with no sorting.
- **Paint the ground once** and copy it each frame. Only water changes.
- **Build sprites once** and stamp them. Bend a tree with `sway`, do not redraw it.
- **Cast shadows that follow the sun.** Lay every shadow into one mask, then darken the ground once
  where the mask is set. `shadeEllipse` is only for a small thing, and darkens twice where two overlap.
- **Outline sprites, not ground.** The outline is what separates a tree from the grass.
- **A tall thing hides what is north of it.** Keep most trees out of the 15 rows below a road or
  a house.

## Side-on, smooth

- Draw in the scene's own units. `stage.js` scales the picture to the window or the film.
- Use four to six layers. Far ones are paler, slower and simpler: `aerialPerspective` for the
  colour, and a `slide` of 0.04 far to 1 near. Put something dark and out of reach closest to the camera.
- Pass **every** colour through one function that adds the hour and the distance. One colour that
  skips it glows at night.
- Noise round a threshold is most of the picture's shape. An average of noise hugs the middle,
  so spread it out, but not with `clamp`, which gives every mountain a flat top.

## Side-on, in pixels

Neither starter is this, but the island has the parts: keep its `index.html`, its frame buffer and
`putImageData` from `scene.js`, and take the layers from the valley.

- Draw far to near into one buffer. There is no depth map to keep.
- `hillLine` gives the ground line. Leave `terrace` out: at this size it makes square steps.
- Do not scatter things evenly over a slope. They look like stickers on a wall. Cut the slope into
  ledges, each with its own crest, and stand things on the crests with `scatterAlong`.
- The lamps in `gradeFrame` are pools on flat ground, all one colour. For a coloured glow, mix it into
  the pixels round the thing yourself with `mixPacked`, and dither where two colours meet, or
  there is a hard seam.
- Draw a large animal from a curve of its back and a curve of its belly with `fillPolygon`.
  `followSpine` is for a body seen from above.

## A creature

1. Write the kind as ranges: leg, body, neck, coat. An individual is one draw from them.
2. Draw it standing first, as a list of parts for `drawParts`, and get the outline right. If the
   black shape does not say "deer", no detail will.
3. Give each leg a hip, a `footStep` and a `twoBoneLimb`. Its step moves on with **distance
   walked**, never time, or the feet skate.
4. Put each foot on the ground under that foot, not under the body, and tilt the body to the slope.
5. Check the reach: both bones together must be longer than the hip is high and the stride is long,
   or the foot lifts off at the end of each step.
6. Film two seconds and watch one foot.

Other bodies: two legs use `stride` or `run`, insects `tripod`, a spider `wave` with 4 pairs. A
fish or a snake is `followSpine` and no legs.

## Chance

- **One stream for each kind of thing**: `new SeededRandom(SEED + 5)` for people, `+ 6` for deer. One
  shared stream means a new tree moves every house.
- **One draw for each decision.** If one number sets a tree's place, size and colour, they are tied
  together and it shows as rows.
- **Let the seed choose the big things**: the season, whether there is a lake, one large mountain or
  many small ones. If it only moves the details, every seed is the same picture.
- **Expect the seed that has none.** No flat ground, no river, no second village. Every `[0]`
  and `reduce` needs an answer for an empty list.

## Time

- `paint(t)` has to work for any `t`, in any order. The renderer draws frames on four browsers at once.
- Prefer motion that is a formula in `t`: `wrap(t * speed + phase, 1)` is a puff of smoke for ever.
- What cannot be a formula goes inside `replay()`: flocks, walkers, rain. All it changes has to
  be in the state that `make()` returns, its random stream included.
- **A film that loops** needs every cycle to fit a whole number of times into `DURATION`. Use
  `turn = (n) => 2 * Math.PI * n * t / DURATION` for every angle, with `n` whole, and give a school or
  a drift a closed path made of such turns. Whatever runs in `replay()` (`flockStep`, `particleField`,
  `pulseRise`, `gridWalk`) jumps at the join, so it can't be used.

## When it looks wrong

| What you see | Usually |
|---|---|
| Grey, dead shadows | Darkened by scaling. Use `hueShiftTone` |
| Neon orange shadows on sand or skin | `hueShiftTone` goes through red. Use `mixPacked` toward one violet |
| Sand goes grey at night | `hourTables` is tuned for green and blue. It gives three arrays of 256: edit them for your palette |
| Grey smears on plain ground | `cloudShadows` needs busy ground. Leave it out |
| Busy, nothing stands out | Too many tones in the ground. Two, close together, and save contrast for the main thing |
| Rows or a grid in the scatter | One random number used for two things, or a jittered grid. Use `poissonPoints` |
| Blocks in the noise | Sampled at whole numbers. Divide x and y by the size you want |
| A rainbow | Colours picked one at a time. Grade them together, or pull them to one hue with `hueMix` |
| Night is a black rectangle | Too dark. Keep blue, add a moon edge, and light a few windows |
| Feet slide | The step follows time, not distance |
| Everything shimmers | Something random in the drawing. `check.mjs` names the line |
| Slow | Redrawing what never changes. Build it once, then stamp it |

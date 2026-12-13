# Techniques

What to call for what you need. Everything is on `KIT`, for example `KIT.clamp`. Optional
arguments are in `{ }`. The comment above each function in `assets/kit/` has the detail.

Conventions: angles in radians, time `t` in seconds, time of day 0 midnight, 0.25 dawn, 0.5 noon,
0.75 dusk. `random` is a `SeededRandom`. In `core.js` and `canvas.js` a colour is `[r, g, b]`. In
`pixels.js` it is one packed number. A **map** is a typed array with (x, y) at `y * w + x`. A
**buffer** is `{ w, h, px }`, and a **sprite** is a buffer with the point it stands on, `ax, ay`.

## Chance (`core.js`)

| I need | Call |
|---|---|
| a number from the user's seed words | `seedOf('otter-point')` |
| a stream of numbers for one kind of thing | `new SeededRandom(SEED + 5)`, then `next()`, `range(a, b)`, `int(a, b)`, `chance(p)`, `sign()`, `pick(list)` |
| the same luck for thing number i every time | `indexRandom(i, seed)` |
| the same luck for a grid point | `latticeRandom(x, y, seed)`, or `latticeHash` for an integer |
| to hash a string or an integer | `hashString(s)`, `hash32(n)` |
| clouds, moisture, where the woods are | `fractalNoise(x / size, y / size, seed, octaves, gain)`, 0..1 but mostly 0.3 to 0.7 |
| one smooth scale of noise | `gradientNoise(x, y, seed)` |
| cracks, veins, ridges | `ridgedNoise(x, y, seed, octaves)` |
| a gust, a drift, anything along one line | `noiseLine(x, seed)` |
| noise that scrolls for ever | `noiseTile(size, cells, seed)` |

## Numbers and stores (`core.js`)

| I need | Call |
|---|---|
| the usual | `clamp(v, lo, hi)`, `lerp(a, b, t)`, `smoothstep(from, to, v)` |
| to go off one side and come back on the other | `wrap(v, span)` |
| the short way round between two angles | `angleDiff(a, b)` |
| life that moves a step at a time, in any frame order | `replay(dt, make, step)`, which gives `(t) => state` |
| a thing drawn once and stamped often | `stampCache(limit).get(key, make)` |

## Colour

| I need | Call |
|---|---|
| to read and write colours | `hexToRgb`, `rgbToHex`, `rgba(c, alpha)`, `rgbToHsl`, `hslToRgb` |
| one mood over a whole palette | `gradeColour(hex, { hue, hueMix, sat, light, contrast, warm })` |
| to blend, lighten, darken | `mixColour(a, b, t)`, `shade(c, -1..1)`, `hueToward(h, to, t)` |
| packed colours for pixel art | `packRgb(r, g, b)`, `mixPacked(a, b, t)`, `scalePacked(c, k)` |
| a pixel artist's ramp, cool in the dark and warm in the light | `hueShiftTone(c, k)`, k about -2..2 |

## Land from above (`world.js`)

| I need | Call |
|---|---|
| an island's height at a tile, 0..1 | `islandHeight(x, y, size, seed, { rough, long })` |
| 40% water, unless many heights are equal | `levelCut(heights, 0.4)`, the height to flood to. Call it before cutting the land into levels |
| distance from the shore, a road, a wall, everywhere | `chamferDistance(mask, w, h)`, in thirds of a pixel, to the nearest cell marked **0**. So mark the road 0 and the rest 1 |
| a river | `windingRiver(x, y, seed, level) > 0`, then keep the run that reaches the sea |
| separate islands, what can be reached, nearest first | `floodFill(start, w, n, open)` |
| fields or city blocks at an angle | `plotGrid(x, y, size, angle)` |
| trees or rocks over an area | `poissonPoints(w, h, gap, random)`, then filter |
| a road or a way round things | `gridAStar(from, to, { free, budget, cost })` |
| the nearest place something can stand | `nearestFreeCell(cx, cy, free, r)` |
| a path with fewer corners | `straightenPath(points, clear)` with `segmentClear(x0, y0, x1, y1, step, free)` |
| a heading that wanders | `wanderingHeading(a, s, seed, bias, turn)` |
| lit windows that change through the night | `windowLit(building, row, col, seed, t, share)` |

## Land from the side (`world.js`, `canvas.js`)

| I need | Call |
|---|---|
| a line of hills or mountains | `hillLine(x, { freq, seed, base, height, sharp, rough, terrace }, width, pictureHeight)` |
| things along the way, the same when they scroll back | `scatterAlong(from, to, every, seed, { chance, salt, variants, size })` |
| the sky's colours, sun and moon | `dayCycle(sky, tod)` |
| a colour as the hour and the distance show it | `aerialPerspective(c, day, depth, haze)` |
| clouds | `puffCloud(g, x, y, s, i, { colour, shadow, alpha })` |
| a lake or a wet street | `mirrorBelow(g, w, h, { base, alpha, ripple, t })` |
| mist between layers, shafts of light | `fogBands(g, w, h, { band, colour, alpha, t })`, `lightRays(g, w, h, { count, colour, alpha, seed, t, reach })` |
| a glow | `glowSprite(c, size)` with `drawImage` |
| a comic-book line with hatching | `inkedLine(g, lineAt, w, h, { colour, ink, depth, scroll })` |
| to finish a frame | `vignette(g, w, h, amount)`, then `grain(g, w, h, amount)` |
| a canvas to draw into | `makeCanvas(w, h)` |

## Plants

| I need | Call |
|---|---|
| branches: a tree, coral, antlers | `branchingTree(x, y, { levels, forks, spread, decay, length, width, lean, curl }, random)`, which gives `segments` and `tips` |
| kelp, reeds, grass, a banner | `swayingChain(x, y, { segments, length, sway, speed, lean }, t, i)`. It grows up; `lean: Math.PI` hangs it |
| a pixel crown of leaves, and a trunk | `leafCrown(r, random, cx, cy, rx, ry, leaf, { clumps, bloom, bloomEvery })`, `barkTrunk(r, x, yTop, yBase, w, bark, lean)` |

## Pixel drawing (`pixels.js`)

| I need | Call |
|---|---|
| a picture to draw into | `buffer(w, h)` |
| shapes | `fillEllipse`, `fillCapsule(r, xa, ya, ra, xb, yb, rb, c)`, `fillPolygon(r, pts, c)`, `lineCells(xa, ya, xb, yb, plot)` |
| smoke or a splash 4 pixels or more across, without mixing colours | `ditherEllipse(r, cx, cy, rx, ry, c, alpha)` |
| a shadow on the ground | `shadeEllipse(r, cx, cy, rx, ry, k)` |
| an outline | `outlinePass(r, ink)` |
| a sprite from rows of letters | `spriteFromRows(rows, colourOf, ink)` |
| a sprite from a drawing | `trimSprite(r, ax, ay)` |
| to stamp it, flipped, swaying, behind things | `blitSprite(r, sprite, x, y, { flip, sway, z })` |
| a soft edge between two grounds | `ditheredBorder(f, x, y, n)`, `bayerThreshold(x, y)` |
| a cliff or a wall | `wallShade(kind, x, y)`: stone, earth, snow, sand |
| a roof | `roofPlan(kind, w, d, eave, cx, by)`: gable, hip, flat, then `roofTone(plan, cover, x, y)`: tile, redtile, thatch, plank, plain |
| the sea or a river | `waterTime(t)` once a frame, then `waterPixel(x, y, d, beach, bank, now, palette)` |

`outlinePass` needs one empty pixel round the drawing. `lineCells` gives cells outside the picture too.
`spriteFromRows` stands on its bottom row, so set `ax, ay` to the middle for something that swims or
flies. `flip` does not move points you keep beside a sprite, such as a lamp or an eye.

## Light and weather on pixels (`pixels.js`)

| I need | Call |
|---|---|
| the light of the hour over a frame | `hourLight(tod)`, `hourTables(light, wet)`, `gradeFrame(frame, tables, lights)`, each light `{ x, y, r, k }`: reach and strength 0..1. It holds off the dark and adds no colour, so tint a fire's surroundings amber first |
| clouds' shadows, fog, lightning | `cloudShadows(frame, { x, y, seed, cover, strong })`, `fogBanks(frame, { x, y, density, seed, colour })`, `lightningFlash(frame, age)` |

## Creatures (`life.js`, `canvas.js`)

| I need | Call |
|---|---|
| a kind, and different individuals of it | `genomeFrom(kind, random)`: `[a, b]` a range, a longer list a choice, `{ chance }` yes or no |
| a child of two | `crossGenomes(a, b, kind, random, mutation)` |
| colours that go together | `coatColours(random, { hue, spread, s, l, accent })` |
| which leg moves when | `gaitTiming(name, pairs)`: walk, trot, pace (camels), bound, stride, run, tripod, wave |
| a foot that stays put | `footStep(phase, stride, lift, duty)`, with `phase = distance * strideRate(stride, duty)` |
| a knee between a hip and a foot | `twoBoneLimb(hip, target, upper, lower, bend)` |
| a snake, a fish, a dragon from above | `followSpine(points, head, length, maxBend)` |
| legs on a body seen from above | `plantedFoot(foot, rest, stride, { ahead, mayStep, dt, time, lift })` |
| to draw a figure from parts with one outline | `drawParts(g, parts, k, { dir, toneOf, line, shadow, marks })`, with `tones(c)` |

## Movement (`life.js`)

All but `fleeVector` and `formationSlot` remember the last step, so they go inside `replay()`, and a
film of them does not loop.

| I need | Call |
|---|---|
| birds, fish, a herd | `flockStep(agents, dt, { cohesion, alignment, separation, speed, flee, band, wander })` |
| a V of geese, a school, a loose group | `formationSlot(kind, x, y, heading, slot, gap)` |
| people pottering about on tiles | `gridWalk(walker, dt, { speed, canStep, random, pause })` |
| to run from something | `fleeVector(x, y, threats)` |
| something that bounces or settles | `dampedSpring(x, v, target, stiffness, damping, dt)` |
| jellyfish, paper lanterns | `pulseRise(a, dt, t, { rate, push, sway })` |
| rain, snow, leaves; bubbles, smoke, embers; dust, fireflies | `particleField(count, w, h, random)`, then `fall`, `rise` or `hover`, then `wrapAround(q, w, h, margin)` |

## The page (`stage.js`)

`KIT.stage({ w, h, duration, seed, pixels, scene })`. `scene` is `(SEED, g) => paint`, and `paint(t)`
draws one moment, for any `t` from 0 up.

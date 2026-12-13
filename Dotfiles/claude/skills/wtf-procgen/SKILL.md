---
name: wtf-procgen
description: >-
  Build pictures, worlds and creatures from code and a seed, with no image files:
  pixel-art maps seen from above (islands, towns, rivers, forests, roads, people,
  herds), side-on landscapes with depth, animals that walk with their feet planted,
  sprites, weather, day and night. Comes out as a page that plays live, a GIF, an MP4,
  PNGs, or code for the user's own game. Every seed gives a different one. Use when the
  user asks to generate a world, a map, a landscape, a creature, sprites or an ambient
  scene from code: "generate a pixel-art island", "procedural terrain", "make a
  walking creature", "a seeded world I can reroll", "an animated background of a
  forest", "generate sprites for my game", "/wtf-procgen". NOT for: explaining how a
  system works (wtf-simulate, wtf-explainer); a product video (wtf-demo-video); a chart
  (dataviz); an image of a real person or place; 3D or WebGL.
---

# Procedural worlds

You write a program that draws a place. The seed decides which place. The work is in three
things: choosing what the picture is of, giving it few enough colours, and looking at
many seeds instead of the one that came out well.

| File | What it is |
|---|---|
| `assets/kit/` | 108 functions on one global, `KIT`, and `stage.js`, the page round a scene. |
| `assets/island/` | Starter: pixel art from above. Terraces, a river, villages, roads, people, deer, a day with a storm. |
| `assets/valley/` | Starter: smooth drawing, side-on. Hills in depth, a lake, a walking family of deer, seasons. |
| `references/techniques.md` | "I need a..." to the function and how to call it. Read this, not the kit. |
| `references/building.md` | The order to build in, and what goes wrong. Read it before you start. |
| `scripts/check.mjs` | Opens a scene with 12 seeds, fails on what one frame hides, and makes a sheet of them all. |

Filming is `wtf-demo-video`'s `render.mjs`.

## 1. Settle what it is

Find out four things. Take them from the request, choose the rest yourself and say what you
chose. Ask only when two readings would give different work.

- **The place, and what is happening in it.** One sentence with a verb: "a desert town at
  dusk, a caravan coming in". Name the one thing the eye should land on.
- **From above or side-on.** From above suits maps, towns and games. Side-on suits
  landscapes, creatures and moods.
- **Pixels or smooth.** Pixels for a retro or game look, and for a GIF, which holds 256 colours.
- **What they get:** a live page, a GIF, an MP4, stills, or code in their project.

## 2. Set up

Work in `~/procgen/<name>/`, outside any project. Start from the nearest starter:

```sh
P=~/.claude/skills/wtf-procgen V=~/.claude/skills/wtf-demo-video
D=~/procgen/<name> && mkdir -p "$D" && cd "$D" &&
if [ -e index.html ]; then echo "a scene is already here; nothing copied"; else
  cp -R "$P"/assets/kit "$P"/assets/island/. "$P"/LICENSE .     # or assets/valley/.
fi &&
{ [ -e package.json ] || npm init -y >/dev/null; } && npm i -D playwright && npx playwright install chromium
"$V"/scripts/check-deps.sh
```

`P` and `V` are used below. Set them again in each new shell. For side-on pixel art, start from the
island: see "Side-on, in pixels" in `building.md`.

If `node` or `ffmpeg` is missing, give the user the `brew install` line and stop.

**For the user's own game**, do not bring the kit. Build and check the thing here first, then
write only the functions it uses into their project, in their language and module style. Put
the whole of `LICENSE` beside what you took, or in a comment above it.

## 3. Build it

Read `references/building.md`, then the starter's own files, then change them. Keep the
parts your place needs and delete the rest: a desert has no lake code in it.

Two rules hold the rest up:

- **A frame depends only on the seed and `t`.** No `Math.random()`, no `Date`, and nothing
  remembered from the last frame. Life that moves a step at a time goes inside
  `replay()`.
- **One palette, graded together.** Every colour is in one place. Nothing picks a colour while
  it draws.

Add one layer at a time, in the order `building.md` gives, and look at a still after each:

```sh
node "$V"/scripts/render.mjs --stills stills --at 4 --size 1152x648
```

Open the PNG. For pixel art crop in on it as well, because most mistakes are three pixels wide:
`magick stills/at-4.00.png -crop 400x260+300+200 +repage -scale 300% close.png`.

## 4. Look at many seeds

```sh
node "$P"/scripts/check.mjs            # writes seeds.png; --at 14 for another moment
```

Fix every `FAIL`. It lets through a drift of 8 shades in 255 or less between two frames. Then read `seeds.png` as a critic who did not make it, and name the three
worst things on it. The usual ones:

- A seed where the main thing is missing, tiny, or hidden behind something.
- Twelve that look the same. The seed should change the shape of the place, not only where the
  trees are.
- An even texture with nowhere for the eye to land.

Fix those three and make the sheet again. Keep going until the worst seed is one you
would show. Finish on seeds you have not tuned for: `--seeds fig,oak,elm,ash,yew,fir`. Then pick the
best one as the page's own `seed`. To see one seed at full size, put it there and make a still.

If the place has a rule that must hold, such as "nothing stands on the road", a sheet is too few to
trust. Count the seeds that break it in a loop over a few hundred, without drawing. One trial build
had a tower on the road in 62 of 400 seeds, three of them on a sheet that had been looked at.

The sheet is one moment. Make another at a different `--at`, so a thing that is well placed for a
second does not flatter the rest. Look at other hours too: night is where a picture goes to mud.

## 5. Deliver

```sh
node "$V"/scripts/render.mjs --out world.mp4 --size 1920x1080 --fps 30
```

Pixel art needs a whole multiple of its own size, or some pixels come out wider than others.
For 384 x 216 that is 768x432, 1152x648, 1536x864 or 1920x1080, not 1280x720.

A GIF is made from PNG frames, not from an MP4, which smears the colours and makes the GIF more
than twice as big. Water and weather change every pixel, so keep it short: four seconds of the
island is 1.4 MB.

```sh
rm -rf gif && node "$V"/scripts/render.mjs --stills gif --size 384x216 --at "$(node -p 'Array.from({length:40},(_,i)=>(2+i/10).toFixed(2)).join()')" &&
cat $(ls gif/at-*.png | sort -V) | ffmpeg -loglevel error -y -f image2pipe -framerate 10 -i - -vf "scale=iw*2:-1:flags=neighbor,split[a][b];[a]palettegen=stats_mode=full[p];[b][p]paletteuse=dither=none:diff_mode=rectangle" world.gif && ls -lh world.gif
```

That is 40 frames from second 2, ten a second. For a smooth scene use `--size 960x540` and drop the
`scale=...,`. A GIF plays round and round, so this one jumps at the join. If that matters, and
for an ambient scene it does, build the scene to loop ("Time" in `building.md`), take every frame from 0
up to `DURATION`, and check it with `render.mjs --check-loop`.

A page to send someone, as one file that opens with a double click:

```sh
node -e 'const fs=require("fs");fs.writeFileSync("world.html",fs.readFileSync("index.html","utf8").replace(/<script src="([^"]+)"><\/script>/g,(_,f)=>"<script>\n"+fs.readFileSync(f,"utf8")+"</script>")+"<!--\n"+fs.readFileSync("LICENSE","utf8")+"-->\n")'
```

A sprite sheet or a single sprite: write the buffer to a canvas and take `toDataURL()`, at 1x,
with a transparent background.

Tell the user where the file is, the seed, and that `?seed=any-words` on the page gives another.
Show them the sheet of seeds: it is the best picture of what they got. Say what you chose for
them, and name any seed or hour that is still weak.

---

The kit is adapted from [procedural-almanac](https://github.com/BlaiseLabs/procedural-almanac)
by Blaiselabs (MIT, see `LICENSE`), and the island follows its example. It has fixes
upstream does not, so do not refresh it from there. Upstream's catalogue gives the source
of each technique.

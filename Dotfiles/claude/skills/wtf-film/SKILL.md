---
name: wtf-film
description: >-
  Make a short film from code in any style: characters, machines, places and
  action, modelled, lit, animated and rendered by scripting Blender, with a
  score and sound effects made the same way. For a story, a spoof, a homage, a
  title sequence, a trailer, a mood piece or a 3D product shot. Use when the
  user asks for a film, a short, an animation or a trailer, names a film, a
  show or an art style to work in ("in the style of a 90s mecha anime"), or
  wants Blender driven by script: "make a 30-second film where", "animate
  this story", "/wtf-film". NOT for: a video that sells a product from its
  screenshots (wtf-demo-video); how a mechanism works (wtf-explainer); pixel
  art, landscapes or creatures from a seed (wtf-procgen); a still picture for
  a web page (wtf-ui-design); or cutting footage someone filmed.
argument-hint: '[the idea, the style, the length, the format]'
---

# Film

Arguments: $ARGUMENTS

`film.py` builds every object once. Each shot is then a function of its frame
number, so any frame can be rendered alone, by any process, and looks the same.
Nothing carries over from one frame to the next.

Files, under `~/.claude/skills/wtf-film/`:

| File | What it is |
|---|---|
| `assets/film.py` | A working six-second film to replace. Read it first: it shows the whole shape. |
| `assets/kit.py` | Looks, shapes, joints, smoke, words, camera, easing. Its header and docstrings are the reference. |
| `assets/score.py`, `assets/music.py` | The starter's cue, and the library it is written with. |
| `assets/sounds.json` | The starter's sound effects. |
| `scripts/render.sh` | Renders with several Blenders at once and makes the MP4. |
| `scripts/score.sh`, `scripts/sfx.mjs` | Music through sampled instruments; sound effects and the final mix. |
| `references/directing.md` | Finding the picture, the look, lighting, action, joins. **Read before step 2.** |
| `references/blender.md` | Blender 5 facts, and what the kit cannot do. Read when you go past the kit. |
| `references/sound.md` | Scoring and effects. Read before step 6. |

It shares two scripts with `wtf-demo-video`, in `~/.claude/skills/wtf-demo-video/scripts/`:
`review.sh` turns the video into pictures you can read, and `flash-check.mjs` screens it
for flashing that can cause a seizure.

## 1. Set up

Work in `~/films/<name>/`, or where the user says.

```sh
D=~/films/<name> && mkdir -p "$D" && cd "$D" &&
if [ -e film.py ]; then echo "a film is already here; nothing copied"; else
  cp ~/.claude/skills/wtf-film/assets/* . && git init -q && printf 'frames/\nreview/\n*.mp4\n*.wav\n__pycache__/\n' > .gitignore
fi
command -v blender ffmpeg ffprobe node python3
```

If one is missing, name it with its `brew install` line and stop. Commit after each step the
user approves: a film is one long file that gets rewritten, and the last good version is
the one people ask for.

## 2. Agree on the picture

Ask only for what the request leaves open: what happens, how long, which shape of
frame, and where it will be shown. A film that will advertise something limits the
music (`sound.md`).

Then, from `directing.md`, find **the one picture** people should remember. Build that
moment, roughly, in **three looks** with the same framing: three worlds, not three
palettes. Show the three stills and let the user pick. It is the cheapest point at
which to be wrong.

With a named film or style, take its devices, not its characters, logos, music or
shots. `directing.md` has the table to fill in.

## 3. Write the shot list

One row a shot: seconds, what happens in one sentence, camera, what moves, what is
heard, how it joins the next. Say which shots are **action shots**: anything that
walks, runs, jumps, falls, fights or hits. Get it approved before building more.

## 4. Build

- Palette first, as named materials at the top of the file. No colour appears anywhere else.
- Build what the camera sees. Spend the detail on whatever fills the frame longest.
- Hang parts on `joint()`s, so a pose is a handful of `turn()`s. Write a walk, a jump or
  a blow as its own function that takes a frame number.
- Each shape of frame is its own composition. `--size 1080x1920` gives a frame 9 units high and
  about 5 wide for `words()` (`kit.WIDE`), so move the camera and the words; nothing reflows by itself.
- Anything random takes its seed from the frame or the object.
- Draft often. A still takes seconds:

  ```sh
  blender -b --factory-startup --python-exit-code 1 -P film.py -- --scale 50 --frames 60,88 --out frames/look
  ```

## 5. Draft, review, repeat

```sh
F=~/.claude/skills/wtf-film/scripts V=~/.claude/skills/wtf-demo-video/scripts
$F/render.sh draft.mp4 --scale 50
$V/review.sh sheet draft.mp4            # review/sheet.png, sheet-grey.png, colours.png
$V/review.sh strip draft.mp4 3-4.4      # 12 pictures a second, for one action shot
node $V/flash-check.mjs draft.mp4
$F/render.sh draft.mp4 --check          # exit 1 if a frame depends on the one before it
```

**Every action shot gets a motion strip before any full-size render.** Stills hide the
faults that ruin action: each frame looks fine while the pose never changes. In every
strip, check that:

- the pose differs from picture to picture; a held pose sliding along a curve is not a jump
- the head, the hands and whatever they hold stay in the frame
- nothing in the set crosses or hides the figure, or sits behind a caption
- feet on the ground stay where they are
- the blow lands on one clear frame, with a wind-up before it and something moved by it

Then read the sheet, the grey sheet (can you still find the subject in every picture?) and
the colour strip (does the colour change when the story does?). Write the **three worst
problems** as `3.4s, what is wrong, the exact change`, fix them, and draft again. Stop when
what is left is something you would knowingly ship.

A flash-check `FAIL` is not a matter of taste. Slow the flashing, dim it, or make it smaller.

Show the user the draft, and have them approve it before the full render.

## 6. Sound

Read `sound.md`. Take the times from the shot table that `render.sh` prints, then:

```sh
$F/score.sh 6                                   # score.py -> music.wav, for a 6-second film
node $F/sfx.mjs sounds.json --music music.wav   # -> effects.wav and mix.wav
```

You cannot hear. Send `mix.wav`, or the draft with it, and ask the user to listen before
you call the sound finished.

## 7. Render and hand over

```sh
$F/render.sh final.mp4 --audio mix.wav
node $V/flash-check.mjs final.mp4 && $V/review.sh sheet final.mp4
```

Estimate the time first from the draft: full size is four times the pixels of `--scale 50`.
Read the final sheet as well, since glow, outlines and focus change with size.

Send the MP4 with `SendUserFile` when it is available. Say what the reviews fixed, what is
still rough, that nobody but the user has heard the sound, and where the folder is.
If the film uses Sonatina, say that it must not be used as advertising.

---
name: wtf-film
description: >-
  Make a short film from code in any style, in 3D or drawn in 2D: characters,
  machines, places and action. 3D is modelled, lit and animated by scripting
  Blender. Drawn films come out as cut paper, newsprint or scratchboard. The
  score, sound effects and a voiceover with captions are made from code too. For a story, a spoof, a homage, a
  title sequence, a trailer, a mood piece or a 3D product shot. Use when the
  user asks for a film, a short, an animation or a trailer, names a film, a
  show or an art style to work in ("in the style of a 90s mecha anime"), or
  wants Blender driven by script: "make a 30-second film where", "animate
  this story", "a cut-paper short about", "/wtf-film". NOT for: a video that sells a product from its
  screenshots (wtf-demo-video); how a mechanism works (wtf-explainer); pixel
  art, landscapes or creatures from a seed (wtf-procgen); a still picture for
  a web page (wtf-ui-design); or cutting footage someone filmed.
argument-hint: '[the idea, the style, the length, the format]'
---

# Film

Arguments: $ARGUMENTS

Each shot is a function of its frame number, so any frame can be rendered alone, by any
process, and looks the same. Nothing carries over from one frame to the next.

There are two ways to make the picture. The story, the review, the sound and the checks are the same.

| | 3D, in Blender | Drawn, on a page |
|---|---|---|
| Good at | weight, scale, machines, light, a camera that moves through a place | ink, print and paper; people with faces; jokes, fables, poems; a look nobody expects |
| Bad at | soft bodies, real faces, anything that should look handmade | a camera that goes round things; hundreds of parts |
| You write | `film.py`, with `kit.py` | `index.html`, with `ink.js` |

Files, under `~/.claude/skills/wtf-film/`:

| File | What it is |
|---|---|
| `assets/film.py` | 3D: a working six-second film to replace. Read it first: it shows the whole shape. |
| `assets/kit.py` | Looks, shapes, joints, smoke, words, camera, easing. Its header and docstrings are the reference. |
| `assets/drawn/` | Drawn: `index.html`, a working nine-second film to replace, and `ink.js`, the looks and shapes. |
| `assets/score.py`, `assets/music.py` | The 3D starter's cue, and the library it is written with. |
| `scripts/render.sh` | Renders with several Blenders at once and makes the MP4. |
| `scripts/rehearse.mjs` | Checks a drawn film and writes its sound list. `render.sh --rehearse` does it for 3D. |
| `scripts/voice.py` | Speaks the lines of a voiceover, and says when each word is said. |
| `scripts/score.sh`, `scripts/sfx.mjs` | Music through sampled instruments; sound effects and the final mix. |
| `references/directing.md` | The story, the picture, the look, lighting, action, joins. **Read before step 2.** |
| `references/drawn.md` | The three drawn looks, and how to add one. Read before drawing. |
| `references/blender.md` | Blender 5 facts, and what the kit cannot do. Read when you go past the kit. |
| `references/sound.md` | Voice, scoring and effects. Read before step 6, or before step 3 if anyone speaks. |

It shares these with `wtf-demo-video`, in `~/.claude/skills/wtf-demo-video/`:
`scripts/render.mjs` renders a drawn film, `scripts/review.sh` turns a video into pictures you can
read, `scripts/flash-check.mjs` screens it for flashing that can cause a seizure, and
`references/viewer.md` is how to have it watched by someone who has not seen the plan.

## 1. Set up

Work in `~/films/<name>/`, or where the user says.

```sh
D=~/films/<name> && mkdir -p "$D" && cd "$D" &&
if [ -e film.py ] || [ -e index.html ]; then echo "a film is already here; nothing copied"; else
  cp ~/.claude/skills/wtf-film/assets/*.py . && git init -q && printf 'frames/\nreview/\nstills/\nnode_modules/\n*.mp4\n*.wav\n__pycache__/\n' > .gitignore
fi
command -v blender ffmpeg ffprobe node python3
```

For a drawn film, or to try a drawn look in step 2:

```sh
cp -n ~/.claude/skills/wtf-film/assets/drawn/* . ; npm init -y >/dev/null && npm i -D playwright && npx playwright install chromium
```

Only 3D needs Blender. If one is missing, name it with its `brew install` line and stop. Commit after each step the
user approves: a film is one long file that gets rewritten, and the last good version is
the one people ask for.

## 2. Agree on the picture

Ask only for what the request leaves open: what happens, how long, which shape of
frame, whether anyone speaks, and where it will be shown. A film that will advertise something limits the
music (`sound.md`).

Then, from `directing.md`, write **the story in three sentences** and find **the one picture**
people should remember. Build that moment, roughly, in **three looks** with the same framing:
three worlds, not three palettes. Unless the user has named a style, make at least one of them 3D
and one drawn. Show the three stills and let the user pick. It is the cheapest point at
which to be wrong.

If the film shows a **real** animal, person, machine or place, collect references before modelling it:
"A real thing" in `directing.md`.

With a named film or style, take its devices, not its characters, logos, music or
shots. `directing.md` has the table to fill in.

## 3. Write the shot list

One row a shot: seconds, what happens in one sentence, what the viewer has to take in, camera,
what moves, what is heard, how it joins the next. A shot in which nothing changes goes. Say which shots are **action shots**: anything that
walks, runs, jumps, falls, fights or hits. Get it approved before building more.

With a voiceover, write its lines first and speak them (`sound.md`, Voice). How long each line
takes decides how long its shot is, and not the other way round.

## 4. Build

- Palette first, as named materials at the top of the file. No colour appears anywhere else.
- Build what the camera sees. Spend the detail on whatever fills the frame longest.
- Hang parts on `joint()`s, so a pose is a handful of `turn()`s. Write a walk, a jump or
  a blow as its own function that takes a frame number.
- Each shape of frame is its own composition. `--size 1080x1920` gives a frame 9 units high and
  about 5 wide for `words()` (`kit.WIDE`), so move the camera and the words; nothing reflows by itself.
- Anything random takes its seed from the frame or the object.
- In each shot, name what the viewer must see: `watch(face=head)`, or in a drawn film
  `watch('face', points)`. In a 3D action shot add `acts(robot=robot)`. Leave out a shot that hides
  the face on purpose. The rehearsal in step 5 checks these and nothing else.
- Put `sound("impact", switch, db=-3)` on the frame where a sound lands, in the shot itself.
  Then it stays in step when the shot moves.
- A spoken line starts in the shot as well: `caption(cap, say("late", i - 12))`. `sound.md` has both forms.
- Draft often. A still takes seconds:

  ```sh
  blender -b --factory-startup --python-exit-code 1 -P film.py -- --scale 50 --frames 60,88 --out frames/look
  node ~/.claude/skills/wtf-demo-video/scripts/render.mjs --fps 24 --at 2.5,3.6      # drawn: stills/at-2.50.png
  ```

## 5. Draft, review, repeat

```sh
F=~/.claude/skills/wtf-film/scripts V=~/.claude/skills/wtf-demo-video/scripts
$F/render.sh draft.mp4 --rehearse       # seconds, and no pictures: fix every FAIL before rendering
$F/render.sh draft.mp4 --scale 50
$F/render.sh draft.mp4 --check          # exit 1 if a frame depends on the one before it
# a drawn film, instead of those three; the rehearsal includes the frame check:
node $F/rehearse.mjs && node $V/render.mjs --fps 24 --out draft.mp4

$V/review.sh sheet draft.mp4            # review/sheet.png, sheet-grey.png, colours.png
$V/review.sh strip draft.mp4 3-4.4      # 12 pictures a second, for one action shot
node $V/flash-check.mjs draft.mp4
```

The rehearsal names the shot, the frame and whatever is in the way: `robot is hidden on 20 of 29
frames, worst at frame 88, 100% by pole`. It measures what you named and has no opinion of the
picture. In a drawn film it cannot see one shape over another.

**Every action shot gets a motion strip before any full-size render, and so does every shot that stays
on a face or a living thing.** Stills hide the faults that ruin movement: each frame looks fine while
the pose never changes, or while the face slides about on the head. In every strip, check that:

- the pose differs from picture to picture; a held pose sliding along a curve is not a jump
- parts that are joined move together: eyes, beak and mouth with the head, the head with the neck
- it moves as the reference strip does, where there is one
- the head, the hands and whatever they hold stay in the frame
- nothing in the set crosses or hides the figure, or sits behind a caption
- feet on the ground stay where they are
- the blow lands on one clear frame, with a wind-up before it and something moved by it

Then read the sheet, the grey sheet (can you still find the subject in every picture?) and
the colour strip (does the colour change when the story does?). Write the **three worst
problems** as `3.4s, what is wrong, the exact change`, fix them, and draft again. Stop when
what is left is something you would knowingly ship.

A flash-check `FAIL` is not a matter of taste. Slow the flashing, dim it, or make it smaller.

When you would ship it, have it watched by a fresh viewer: `viewer.md`. You know what is
supposed to happen, so you can no longer see what does.

Show the user the draft, and have them approve it before the full render.

## 6. Sound

Read `sound.md`. The rehearsal wrote `sounds.json` from the film's `sound()` and `say()` calls, and writes over
it each time, so change the calls and not the file. Take the music's times from the shot table.

```sh
$F/render.sh draft.mp4 --rehearse               # or: node $F/rehearse.mjs
$F/score.sh 6                                   # score.py -> music.wav, for a 6-second film
node $F/sfx.mjs sounds.json --music music.wav   # -> effects.wav and mix.wav
```

You cannot hear. Send `mix.wav`, or the draft with it, and ask the user to listen before
you call the sound finished.

## 7. Render and hand over

```sh
$F/render.sh final.mp4 --audio mix.wav          # or: node $V/render.mjs --fps 24 --audio mix.wav --out final.mp4
node $V/flash-check.mjs final.mp4 && $V/review.sh sheet final.mp4
```

Estimate the time first from the draft: full size is four times the pixels of `--scale 50`.
`render.mjs` writes over an old `final.mp4`; `render.sh` keeps it under a number. `render.mjs` also fades out the
last 1.2 s of sound: add `--no-fade` if someone is still speaking then. Read the final sheet as well, since glow, outlines and focus change with size.

Send the MP4 with `SendUserFile` when it is available. Say what the reviews fixed, what is
still rough, that nobody but the user has heard the sound, and where the folder is.
If the film uses Sonatina, say that it must not be used as advertising. If it has a voiceover, say that the voice
is synthetic, since some places that show films ask for that to be declared.

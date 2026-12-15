---
name: wtf-demo-video
description: >-
  Make a short motion-graphics demo video of a project — a launch clip, a
  product reel, a feature demo — written as code and rendered to MP4, built
  from the project's real UI screenshots. Use when the user asks for a demo
  video, launch video, promo clip, product reel, animated walkthrough or "a
  video of this project": "make a video demoing this", "build a 15-second
  launch video", "/wtf-demo-video". NOT for recording a real session, such as a
  bug or its fix (wtf-record), editing existing footage, a story, a spoof or an animated film (wtf-film),
  explaining how a mechanism works with no product to show (wtf-explainer), an
  interactive explainer someone clicks through (wtf-simulate), or a GIF of a UI
  bug.
argument-hint: '[what to demo, length, format — e.g. "15s launch video, 16:9 and 9:16"]'
---

# Demo video

Arguments: $ARGUMENTS

## The engine contract

Everything follows from this. Break it and frames stutter, drift or differ
between renders.

- The film is one `index.html`. It sets `window.DURATION` (seconds) and defines
  `window.seek(t)`, which paints the exact frame for time `t` from nothing but
  `t`. It may return a promise. If it needs something loaded first, such as a
  web font no element has used yet, it sets `window.READY` to a promise, and
  the renderer waits for it.
- No timers, `setInterval`, `requestAnimationFrame`-driven state, CSS
  transitions or CSS animations. No unseeded `Math.random()` and no `Date`.
  Anything that accumulates from frame to frame breaks seeking to an arbitrary
  `t`.
- No `will-change`. A cached compositor layer repaints text slightly
  differently depending on which frame came before.
- Easing is a closed-form spring of time (`spring` and `track` in `kit.js`),
  so frame 600 never needs frames 0–599. Springs land exactly on their target,
  so a film can loop.
- Sizes derive from the frame (`layout()`), never fixed pixels, so one timeline
  renders at 16:9, 9:16 and 1:1. Reframe per format; don't crop.
- Canvas, DOM or SVG are all fine. Default to DOM with transforms, since text
  stays crisp and screenshots drop in as `<img>`. Don't reach for Remotion or
  another framework unless the user asks for one.

The skill's files, all under `~/.claude/skills/wtf-demo-video/`:

| File | What it does |
|---|---|
| `assets/index.html` | The empty starter: the page, the `seek(t)` contract and a preview loop. It has no look on purpose, since starter styling ends up in the film. |
| `references/craft.md` | Numbers for story, text, motion, the camera, the cursor and transitions, the defaults that look generated, and how to write review notes. Read it before the beat sheet. |
| `references/viewer.md` | Having the film watched by someone who has not seen the plan. |
| `assets/kit.js` | `spring`, `track`, `layout`, `place`, plus `cursor()`, a pointer that enters, glides, clicks and leaves, and `terminal()`, which types commands and prints their output. Read its header comments before using them. |
| `scripts/check-deps.sh` | Lists every missing dependency with its install command. |
| `scripts/capture.mjs` | Screenshots states of the running app from a shot list, and cuts single elements out of the page. |
| `scripts/render.mjs` | Renders stills, the video, a loop check or a reading-time check. |
| `scripts/beat-track.mjs` | Synthesizes a backing track and its beat grid. |
| `scripts/find-beats.mjs` | Finds the beat grid of a supplied track. |
| `scripts/review.sh` | Turns the video into a contact sheet, a blurred grey one, a colour strip, or a motion strip of one stretch. |
| `scripts/flash-check.mjs` | Screens the video for flashing that can cause a seizure. |

## 1. Set up the video directory, then check dependencies

Work in `~/demo-videos/<project>/` unless the user names somewhere else.
**Don't put it inside the project:** a dev server under `cargo watch`,
`nodemon`, Vite and the like restarts when files appear there, and an
`npm install` adds thousands of them.

```sh
D=~/demo-videos/<project> && mkdir -p "$D/assets" "$D/refs" && cd "$D" &&
if [ -e index.html ]; then echo "a film is already here; nothing copied or installed"; else
  cp ~/.claude/skills/wtf-demo-video/assets/{index.html,kit.js} . && npm init -y >/dev/null && npm i -D playwright && npx playwright install chromium
fi
~/.claude/skills/wtf-demo-video/scripts/check-deps.sh
```

If a film is already there, revise it when that is what was asked for, and pick
another name when it is not.

**When the product's UI has changed since the film was made**, don't rebuild the film. Copy `assets/`
to `assets-old/`, run `capture.mjs shots.json` again with the same `--size` and `--dpr`, and compare each
pair of pictures. Fix any step whose selector is gone. Where something moved, update the cursor, highlight
and crop positions in `index.html` from what the capture prints. Then go on from the stills in step 4,
since the old timing may no longer fit the new text.

The last line lists every missing tool with its install command. If `node` or
`ffmpeg` is missing, tell the user exactly what is missing and the
`brew install` line for it, then stop. Don't install system packages yourself,
and don't hand-roll a substitute encoder.

Open `index.html` with `?t=3` in a browser to hold a frame. Without `?t` it
loops in real time.

## 2. Gather real material

The difference between a demo and a stock template is the actual product.
Two things only the user has, so ask for both in one message before starting:
the URL of a running instance of the app, rather than starting one yourself
(skip this for a CLI, which has no screens to capture), and a reference — a
frame from a video they like (`refs/frame.png`), a video, or a style to name.

- **Pitch.** Read the README and the code until you can say in one sentence
  what the project does and who it is for. That sentence is the logline.
  Take the palette and fonts from the project's own stylesheet, so the film
  looks like the product.
- **Screens.** Capture the real UI with `capture.mjs`, from a shot list of
  pages and the steps to reach each state. The script's header documents the
  format.

  ```sh
  node ~/.claude/skills/wtf-demo-video/scripts/capture.mjs shots.json --out assets   # 1440x900 at 2x
  ```

  - Survey the site first with a throwaway list at `--dpr 1`, and look at
    every shot. Routes that exist can still render empty or as a 404 in a dev
    database.
  - Look in every shot for real people's names, emails, customer data and keys,
    since the video is likely to be public. If there are any, ask for demo data
    or leave that screen out; don't blur it and move on.
  - To bring one control or card forward and carry it back into place
    (`craft.md`, Story), give its shot `"cutout": 40`. That writes the element on
    transparency, the page without it, and where it sits.
  - When one flow passes through several states (typed, loading, result), take them in one run with
    `{ "shot": "typed" }` steps, so the states match each other. Each click prints where it landed, in
    CSS px of the viewport: aim `cursor()` there, scaled the way the screenshot is.
  - Keep `shots.json` beside the film, and write what it needs at the top as `"needs"`: the app's
    version, the seed data, the login. It is how the film gets made again.
  - Use `type` rather than `fill` for search boxes, since they usually react to
    keyup.
  - Don't create accounts or write data in the user's database just to reach a
    logged-in state. Ask first, or leave those features out.
  - For a CLI, paste real command output into `terminal()` rather than
    inventing it.
  - For a library or a service with nothing to see, show the mechanism for one
    beat: `~/.claude/skills/wtf-explainer/SKILL.md`, Render, has how to place one
    in this film.
  - Don't invent features, numbers or quotes.
- **Reference.** Say what to take from the reference, such as palette, type,
  pacing or grain, and what to ignore, which is usually the subject. Naming a
  style beats describing one. With a video reference,
  pull four frames a second with `ffmpeg -i ref.mp4 -vf fps=4 refs/%03d.png`,
  since most moves last under half a second and one a second misses them. Log
  each shot before writing code: when it starts and ends, how it enters, what
  holds, how it leaves. To copy one move, pull that second at the video's full
  frame rate and read its position a third and two thirds of the way through:
  linear is at 33% and 67%, ease-out near 70% and 96%, ease-in-out near 15% and
  85%. Then write down the rule behind a move, such as "each
  result grows out of the control that caused it", and reuse the rule rather
  than the shot. With no reference, the project's own
  look is the reference. Don't fall back to the default gradient:
  `~/.claude/reference/ui-slop-patterns.md` lists the generated look to avoid.

## 3. Write the beat sheet before any code

Describe the video as moments, not adjectives: what is on screen at each
timestamp, what changes between them, and what carries over from each beat to
the next. Use the user's beat sheet if they
gave one. Otherwise draft one and get it approved, since it is the user's
call. Read `references/craft.md` first. The shape that works for a 15-second
launch:

```
0s   the product already doing its thing; frame 0 is the thumbnail
2s   the need, or the old way failing
4s   the main screen
6s   one feature in action: the cursor enters, clicks, the UI responds
9s   the result, the biggest moment, at normal speed
11s  the claim, in one line
13s  the mark and the call to action, held to the end
```

Rules for the sheet:

- A visual payoff every 3–5 seconds.
- One element morphs between states (button → loader → panel → chart) instead
  of hard cuts.
- Every line is up long enough to read (`craft.md`, Text).
- The first 3 seconds carry the video. Spend the most polish there.
- Loop only if asked: then end on frame 0's shot instead of the mark.
- At 120 BPM a beat is 0.5s and a 4/4 bar 2s, so the timestamps above fall on
  beats and most on downbeats. Keep scene changes there if there will be music.

## 4. Build, render, critique, repeat

Build the timeline in `index.html`.
Techniques that worked:

- **Interaction inside a screenshot.** Draw the typed text over the real input
  box, then reveal the after-state screenshot through a `clip-path` that
  springs open. A dropdown slides open this way.
- **Navigation.** Slide the next page up over the current one, opaque. A
  crossfade of two busy screenshots reads as mush.
- **Colour morphs.** Blend in OKLCH, but hold the hue when one end is
  near-grey. Otherwise the blend swings through unrelated hues: amber to ink
  passes through teal.

Then render and critique in a loop:

```sh
R=~/.claude/skills/wtf-demo-video/scripts/render.mjs
node $R --stills stills/   # one PNG per second
rows=$(( ($(ls stills/t*.png | wc -l) + 3) / 4 ))
ffmpeg -loglevel error -y -i stills/t%03d.png \
  -vf "scale=480:-1,tile=4x$rows:padding=6:color=0x222222" -frames:v 1 contact.png
```

Measure the text at the same frames. Each run reports text that spills out of
its box or off the frame, and text that crosses other text:

```sh
for s in stills/t*.png; do t=$((10#$(basename "$s" .png | tr -dc 0-9)))
  echo "t=$t"; ~/.claude/scripts/text-fit.sh "index.html?t=$t" 1920x1080; done
```

A finding on a frame where text is still moving in or out is expected; one on a
frame where the beat holds is a defect. A line ending "nothing was checked"
means it could not run, which is not a pass. Check a standalone SVG asset the same way,
with the file in place of `index.html`.

Look for lines that are not up long enough to read:

```sh
node $R --check-text   # lists each line with the time it has and needs; exit 2 if there was no text
```

The list says where to look, and you judge each line against the film. Hold a
short one longer or cut words from it. A label nobody needs to read can stay, and
the script's header names what it lists wrongly or cannot see. An empty list does
not replace watching the text in the stills.

Read `contact.png`, then the individual stills that look wrong. Whole seconds
miss transitions, so also render the moments between beats, where things
morph, cross or hand over:

```sh
node $R --stills stills/ --at 3.4,3.6,3.8   # stills/at-3.40.png and so on
```

**Name the three worst problems**, written as review notes the way
`references/craft.md` describes, fix them, and re-render. Common problems:

- collisions and clipping
- text below the size floor in `craft.md`
- dead air
- two things competing for the eye
- an element popping in with no motion
- muddy mid-transition frames, or a jump across a cut
- any default `craft.md` bans creeping back

Repeat until the first three seconds look finished and the worst problems
left are ones you would knowingly ship. If the film should loop, check that it
does:

```sh
node $R --check-loop   # exit 1, and the region that differs, if t=0 and t=DURATION don't match
```

Then render the video. By default it spreads frames across 4 browsers,
and `--workers` changes that.

```sh
node $R --out final.mp4                        # 1920x1080, 60fps
node $R --out final-9x16.mp4 --size 1080x1920
```

Check the encode with `ffprobe -v error -show_entries format=duration final.mp4`.
Review the encoded file itself, not just the page:

```sh
V=~/.claude/skills/wtf-demo-video/scripts
$V/review.sh sheet final.mp4          # review/sheet.png, sheet-grey.png and colours.png
$V/review.sh strip final.mp4 3.5-4.5  # 12 pictures a second of one move
node $V/flash-check.mjs final.mp4     # exit 1: flashing that can cause a seizure
```

A `FAIL` from the flash check is never a matter of taste: slow the flashing, dim it
or make it smaller. `craft.md`, Reviewing, says how to read the pictures. List every stretch where the picture is frozen for 2 s or more:

```sh
ffmpeg -hide_banner -i final.mp4 -vf freezedetect=n=0.003:d=2 -an -f null - 2>freeze.log \
  && { grep freeze_ freeze.log || echo "no frozen stretches"; } || tail -3 freeze.log
```

A hold on the last line is meant. One in the first three seconds is dead air.

Then have the film watched once by a fresh viewer, as `references/viewer.md` says,
and fix what they misread.

## 5. Optional extras, only when asked

- **Soundtrack.** Scene changes go on downbeats, the first beat of each bar.
  `craft.md` says which frame of the move lands there. For a supplied track,
  find its beats:

  ```sh
  node ~/.claude/skills/wtf-demo-video/scripts/find-beats.mjs song.mp3
  ```

  That writes `beats.json` and `beat-check.wav`, the track with a click on each
  beat and a higher one on each downbeat. Ask the user to listen to it before
  cutting to the grid. If the clicks fall between the beats, add `--offbeat`.
  If the high click is on the wrong beat, ask roughly when a bar starts and add
  `--one SECONDS`. Have them listen again after either. If it finds no steady
  beat, cut to the picture instead.

  Or synthesize a track, which needs no check:

  ```sh
  node ~/.claude/skills/wtf-demo-video/scripts/beat-track.mjs --duration 15 --bpm 120 --key A
  ```

  That writes `track.wav` and `beats.json`. Mux either one in with
  `render.mjs --audio FILE`, which sets it to -14 LUFS, or quieter if its peaks
  would clip, and fades out the last 1.2 s. Add `--no-fade` if the film loops.
- **A voiceover.** `wtf-film` has the voice and the mixer. Write `lines.json` and speak it as "Voice" in
  `~/.claude/skills/wtf-film/references/sound.md` says, before the beat sheet's times are fixed. Then write `sounds.json` by hand,
  with the second each line starts, and mix it over the track:

  ```sh
  echo '{ "seconds": 15, "events": [ { "kind": "voice", "line": "open", "at": 0.8 } ] }' > sounds.json
  node ~/.claude/skills/wtf-film/scripts/sfx.mjs sounds.json --music track.wav      # mix.wav, for render.mjs --audio
  ```

  Add `--no-fade` to the render if a line ends in the last 1.2 s. `voice.js` has the time of every word, for captions.
- **More formats.** Render 16:9, 9:16 and 1:1 from the same `seek(t)` by
  varying `--size`, and branch on `layout().portrait` where the composition
  needs reframing. Desktop screenshots letterbox badly in 9:16. Zoom the window
  in on the region that matters rather than shrinking the whole page to fit.
  Keep 9:16 text inside the platform's safe band (`references/craft.md`).

## 6. Deliver

Hand over:

- `final.mp4`, plus any other formats
- a poster frame: `ffmpeg -ss 1 -i final.mp4 -frames:v 1 poster.png`
- `final.txt`, the film in words, for people who cannot watch it and for places where a video has no
  alt text: one line per beat, with its time, what is on screen and any words shown, such as
  `0:04  The search box opens and "spring physics" is typed into it.` Write it from the finished
  film's contact sheet and not from the beat sheet, which says what was planned.
- the path to the video directory, so the user can re-render after a one-line
  edit, or capture again when the UI changes

Send the MP4 with `SendUserFile` when it is available. Report what the critique
loop fixed, and anything you knowingly left rough. If the film has sound, say that
you measured its level and timing but nobody has listened to the mix.

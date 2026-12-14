# Sound

## Which bank, and who may use the film

| Bank | Sound | Licence | Use it for |
|---|---|---|---|
| MuseScore General (default) | clean, a little thin | MIT | anything |
| Sonatina (`--sonatina`) | real sections, more grand | CC Sampling Plus 1.0 | **never anything that advertises or promotes** |

Sonatina's licence excludes all advertising and promotional use, except to promote the new work
itself. A film that promotes a product, a company or a service is out, even one shown only at work.
Ask what the film is for before choosing. Don't hint at a style by copying its theme: write a new one.

## The cue

- Write to the picture. Times in `score.py` are seconds, and a shot's start is in the table
  that `render.sh` prints. A frame number over the fps is a time: `101 / 24`.
- Decide where the music is silent first. A hit after half a second of nothing is twice the hit.
- One idea, three or four notes, stated early, broken in the middle, and whole at the end.
- Build by adding voices and going up, not only by getting louder.
- Put low drums and bass under big things, and leave the middle empty where there are effects.
- The sampled strings are slow to speak. For fast notes use `pizz`, or layer a `marimba` or
  `drums` on the same beat to give them a front.
- Keep one thing constant through a fast passage (`drive()` does), or the energy drops at each cut.
- To cut the picture to existing music, use `find-beats.mjs` from `wtf-demo-video` instead.

## Effects

- Call `sound()` on the frame that matters: the contact, the loudest point of a whoosh, the end of a riser.
  `sfx.mjs` starts each sound early enough to land there. A `drone` starts on its frame.
- Two or three layers make one real sound: an `impact` for the weight and a `click` for the contact.
- Fewer is better. Mark the blow, the step and the door; not every move.
- Keep steps and whooshes 8 to 12 dB under the main blow.
- A small sound panned to where the thing is on screen does more than a loud one. Give `sound()` the thing,
  or a point, and it does that.

## What you can check, and what you cannot

`score.sh` and `sfx.mjs` set the loudness and prevent clipping. You can look at a waveform
(`ffmpeg -i mix.wav -filter_complex showwavespic=s=1600x300 -frames:v 1 wave.png`) and see that
the hit is where the picture has it. You cannot tell whether it sounds good. Ask the user to
listen, with one question each time: does the hit land, or does it feel late?

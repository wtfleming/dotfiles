# Sound

## Which bank, and who may use the film

| Bank | Sound | Licence | Use it for |
|---|---|---|---|
| MuseScore General (default) | clean, a little thin | MIT | anything |
| Sonatina (`--sonatina`) | real sections, more grand | CC Sampling Plus 1.0 | **never anything that advertises or promotes** |

Sonatina's licence excludes all advertising and promotional use, except to promote the new work
itself. A film that promotes a product, a company or a service is out, even one shown only at work.
Ask what the film is for before choosing. Don't hint at a style by copying its theme: write a new one.

## Voice

Write `lines.json` in the film's folder, then speak it. It needs `uv`, and the first run takes a minute and 1.3 GB of disk.

```json
{ "voice": "af_heart", "speed": 1, "width": 32, "lines": { "late": "The moon was late again.", "home": "Nobody asked where it had been." } }
```

```sh
uv run ~/.claude/skills/wtf-film/scripts/voice.py --try af_heart,af_bella,am_michael,bf_emma   # the first line in each
uv run ~/.claude/skills/wtf-film/scripts/voice.py                                             # voice/*.wav and voice.js
```

- The user picks the voice by ear: send them the `--try` files. American voices start with `af_` or `am_`, British with
  `bf_` or `bm_`. Those four are among its best. It speaks English only, and one voice a film.
- It prints how long each line takes and where its captions split. `width` is the most letters in a caption: 32, or
  about 18 for 9:16. Run it again after any change to `lines.json`.
- Write for the ear: short sentences, one idea each, about 3 words a second. Say what the picture does not show.
- A line of one or two words can come out badly. Join it to its neighbour.
- For a name it says wrong, spell the sounds: `[Kokoro](/kˈOkəɹO/)`. The caption still shows the name.

Start a line in its shot, 12 frames in here, and show its caption:

```python
cap = words("", 0, -3.9, 0.55, PAPER, BOLD, align="CENTER")       # 3D, once, with the other words
caption(cap, say("late", i - 12), spoken=flat_yellow)             # in the shot
```

```js
// drawn: add <script src="voice.js"></script> after ink.js
caption(say('late', i - 12), 0, -3.9, 0.55, { spoken: '#f7dc93' });
```

`spoken` colours the word being said. Leave it out for plain subtitles, and leave out `caption()` for no words at all.
A line that runs on over a cut is written in both shots with the film's own frame, `say('late', frame - 84)`
(`kit.frame` in 3D). The rehearsal fails a caption that goes before its line ends.

`sfx.mjs` mixes the voice in and dips the music around it. It refuses two lines at once and a line that outlives
the film. Keep loud effects off the words: they are not dipped. Leave gaps too, as a film that talks all the way
through has no room for a picture.

The voice is Kokoro-82M, Apache-2.0, so it may be used in anything, advertising included.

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

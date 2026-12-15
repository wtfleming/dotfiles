# /// script
# requires-python = "==3.12.*"
# dependencies = [
#   "kokoro==0.9.4",
#   "en-core-web-sm @ https://github.com/explosion/spacy-models/releases/download/en_core_web_sm-3.8.0/en_core_web_sm-3.8.0-py3-none-any.whl",
# ]
# [tool.uv]
# exclude-newer = "2026-12-14T00:00:00Z"
# ///
"""voice.py: speak the lines of a film, and say when each word is said.

  uv run voice.py                                      lines.json -> voice/NAME.wav and voice.js
  uv run voice.py --try af_heart,am_michael,bf_emma    the first line in each voice, to choose by ear

Run it in the film's folder. lines.json:
  { "voice": "af_heart", "speed": 1, "width": 32, "lines": { "late": "The moon is late again." } }

width is the most letters a caption shows at once: 32 unless given, about 18 for 9:16. speed is 1 unless given.
A name that comes out wrong can be spelled in sounds: [Kokoro](/kˈOkəɹO/).

say() in kit.py and ink.js reads voice.js, so a caption always shows what was spoken.

The voice is Kokoro-82M (Apache-2.0, English only here). The first run takes a minute and 1.3 GB of disk.
"""
import argparse
import array
import json
import os
import re
import sys
import wave

MODEL, REVISION, RATE = "hexgrad/Kokoro-82M", "f3ff3571791e39611d31c381e3a41a3af07b4987", 24000
LEAD = 0.05   # seconds kept before the first word, so that a line starts on its frame
PAUSES = ".,;:!?…—–-"


def speaker(voices):
    """A function from (text, one of the voices, speed) to (samples, tokens)."""
    import logging
    import warnings
    warnings.filterwarnings("ignore")
    from huggingface_hub import hf_hub_download
    import torch
    from kokoro import KModel, KPipeline
    logging.getLogger("huggingface_hub").setLevel(logging.ERROR)
    fetch = lambda name: hf_hub_download(MODEL, name, revision=REVISION)
    packs = {}
    for voice in voices:
        try:
            packs[voice] = fetch("voices/%s.pt" % voice)
        except Exception as e:
            sys.exit("could not get the voice %s: %s\nThe voices are listed at https://huggingface.co/%s/blob/main/VOICES.md" % (voice, str(e).splitlines()[0], MODEL))
    model = KModel(repo_id=MODEL, config=fetch("config.json"), model=fetch("kokoro-v1_0.pth")).eval()
    pipelines = {accent: KPipeline(lang_code=accent, repo_id=MODEL, model=model) for accent in {voice[0] for voice in voices}}

    def speak(text, voice, speed):
        samples, tokens = [], []
        torch.manual_seed(0)   # the model adds noise: without this the same line differs on every run
        for part in pipelines[voice[0]](text, voice=packs[voice], speed=speed):   # long text comes back in several parts
            at = len(samples) / RATE
            samples += part.audio.tolist()
            tokens += [(t.text, bool(t.whitespace), *(None if s is None else s + at for s in (t.start_ts, t.end_ts))) for t in part.tokens]
            tokens[-1] = (tokens[-1][0], True, *tokens[-1][2:])
        return samples, tokens
    return speak


def words_of(tokens):
    """[text, start, end, pause] for each word as it is written: "$", "12.50" and "," are one. A dash joins the word
    before it, or the word after it at the start of a line. pause: the voice stops there, as it does not after the full stop in "Dr."."""
    words, fresh = [], True
    for text, space, start, end in tokens:
        says = any(c.isalnum() for c in text)
        wordless = words and not any(c.isalnum() for c in words[-1][0])
        if not words or fresh and not wordless and (says or text[0] in "$£€\"“‘'(#@"):
            words.append([text, None, None, False])
        else:
            words[-1][0] += (" " if fresh else "") + text
            if any(c in PAUSES for c in text):
                words[-1][3] = not says
            elif says or fresh:   # a closing quote after a comma leaves the pause there
                words[-1][3] = False
        # Punctuation has times too, but they are the pause after the word.
        if says and start is not None:
            words[-1][1] = start if words[-1][1] is None else words[-1][1]
            words[-1][2] = end
        fresh = space
    if not words or words[0][1] is None:
        return []
    for before, word in zip(words, words[1:]):
        if word[1] is None:   # no time of its own: as the word before it ends
            word[1] = word[2] = before[2]
    return words


def phrases_of(words, width):
    """Split where the voice pauses, then into the most even pieces that fit."""
    size = lambda piece: len(" ".join(w[0] for w in piece))
    runs, run = [], []
    for k, word in enumerate(words):
        run.append(word)
        # A sentence always ends a run. A comma or a dash does if the run is long enough to stand alone.
        if k == len(words) - 1 or word[3] and (re.search(r"[.!?…][\"”’')]*$", word[0]) or size(run) >= width / 2):
            runs.append(run)
            run = []
    out = []
    for run in runs:
        best = [(0, [])]   # the best split of the first k words: how uneven it is, and its pieces
        for k in range(1, len(run) + 1):
            # One word may be longer than the width, and then it stands alone.
            fits = [j for j in range(k) if size(run[j:k]) <= width or j == k - 1]
            # Stopping where the voice does not costs as much as a piece half empty.
            stop = 0 if run[k - 1][3] else (width / 2) ** 2
            best.append(min(((best[j][0] + stop + (width - size(run[j:k])) ** 2, best[j][1] + [run[j:k]]) for j in fits), key=lambda b: b[0]))
        out += best[-1][1]
    return out


def once(pairs):
    """json.load() would keep the last of two lines with one name, and say nothing."""
    names = [name for name, _ in pairs]
    for name in names:
        if names.count(name) > 1:
            sys.exit("lines.json: %s is there twice" % name)
    return dict(pairs)


def main():
    p = argparse.ArgumentParser(prog="voice.py")
    p.add_argument("--try", dest="trial")
    args = p.parse_args()
    if args.trial == "":
        sys.exit("--try needs a voice, or several with commas between them")
    try:
        with open("lines.json", encoding="utf-8") as f:
            script = json.load(f, object_pairs_hook=once)
        lines = script["lines"]
        first = next(iter(lines.values()))
    except (OSError, ValueError, KeyError, TypeError, AttributeError, StopIteration) as e:
        sys.exit("lines.json needs { \"lines\": { \"name\": \"what is said\" } }: %s" % (e or "no lines"))
    unknown = set(script) - {"voice", "speed", "width", "lines"}
    if unknown:
        sys.exit("lines.json: no such setting: %s" % ", ".join(sorted(unknown)))
    speed, width = script.get("speed", 1), script.get("width", 32)
    if not (isinstance(speed, (int, float)) and 0.5 <= speed <= 2):
        sys.exit("lines.json: speed is a number from 0.5 to 2, not %r" % speed)
    if not (isinstance(width, int) and width >= 8):
        sys.exit("lines.json: width is a whole number of letters, 8 or more, not %r" % width)
    for name, text in lines.items():
        if not re.fullmatch(r"[a-z0-9-]+", name):
            sys.exit("lines.json: %r: a name is small letters, digits and dashes" % name)
        if not (isinstance(text, str) and any(c.isalnum() for c in text)):
            sys.exit("lines.json: %s says nothing" % name)
    voices = [v.strip() for v in args.trial.split(",")] if args.trial else [script.get("voice", "af_heart")]
    for voice in voices:
        if not re.fullmatch(r"[ab][fm]_[a-z]+", str(voice)):
            sys.exit("%s is not an English voice: they start with af_, am_, bf_ or bm_" % voice)

    os.makedirs("voice", exist_ok=True)
    made, jobs = {}, [("try-" + v, first, v) for v in voices] if args.trial else [(n, t, voices[0]) for n, t in lines.items()]
    # Looked at first, so that new sound is never left with old times.
    for path in ["voice/%s.wav" % name for name, _, _ in jobs] + ([] if args.trial else ["voice.js"]):
        if os.path.exists(path) and not os.access(path, os.W_OK):
            sys.exit("%s cannot be written" % path)
    speak, spoken = speaker(voices), {}
    for name, text, voice in jobs:
        samples, tokens = speak(text, voice, speed)
        words = words_of(tokens)
        if not words:
            sys.exit("%s: no word times came back for %r" % (name, text))
        cut = max(0, int((words[0][1] - LEAD) * RATE))
        samples = samples[cut:]
        for word in words:
            word[1], word[2] = round(word[1] - cut / RATE, 3), round(word[2] - cut / RATE, 3)
        # The model leaves about half a second of nothing at the end.
        samples = samples[:int((words[-1][2] + 0.25) * RATE)]
        spoken[name] = array.array("h", (int(max(-1, min(1, s)) * 32767) for s in samples))
        seconds = round(len(samples) / RATE, 3)
        made[name] = {"seconds": seconds, "phrases": [[w[:2] for w in piece] for piece in phrases_of(words, width)]}
        print("%-14s %5.2fs  %s" % (name, seconds, " | ".join(" ".join(w[0] for w in piece) for piece in phrases_of(words, width))))
    # Written only now, so that a run that stops half way leaves the old sound with the old times.
    for name, data in spoken.items():
        with wave.open("voice/%s.wav" % name, "wb") as f:
            f.setnchannels(1), f.setsampwidth(2), f.setframerate(RATE)
            if sys.byteorder == "big":
                data.byteswap()
            f.writeframes(data.tobytes())
    if args.trial:
        print("voice/try-*.wav: ask the user to pick one, then put it in lines.json.")
        return
    # A script and not plain JSON, because a page opened from disk may not fetch a file.
    with open("voice.js", "w", encoding="utf-8") as f:
        f.write("window.VOICE = " + json.dumps(made, ensure_ascii=False, indent=1) + "\n")
    print("voice.js: %d lines, %.2fs of speech. Nobody has heard it yet: ask the user to listen." % (len(made), sum(v["seconds"] for v in made.values())))


if __name__ == "__main__":
    main()

"""music.py: write a cue for a film in seconds, not bars. score.py imports it; score.sh turns it into sound.

  from music import *
  hit(4.2)                                # everyone, on the frame that matters
  note("horn", 1.0, 0.5, "D4", 100)       # voice, second, length, pitch or list of pitches, strength 1 to 127
  save()                                  # the last line

Notes land a few milliseconds off the time given, at slightly uneven strength, as players would. Perfect
repeats are most of what makes a score sound synthetic. The same score comes out the same every time.
"""
import random
import struct
import sys

TICKS = 960   # a second
# General MIDI programs, for MuseScore General. score.sh mixes "band" under "orchestra".
ORCHESTRA = {"strings": 48, "slow strings": 49, "pizz": 45, "violin": 40, "cello": 42, "bass": 43, "harp": 46,
             "choir": 52, "trumpet": 56, "trombone": 57, "tuba": 58, "horn": 60, "brass": 61, "oboe": 68,
             "clarinet": 71, "flute": 73, "piano": 0}
BAND = {"drums": 0, "taiko": 116, "timpani": 47, "bells": 14, "celesta": 8, "marimba": 12}
# Sonatina Symphonic Orchestra numbers its presets differently, and has only these. It has no short bowed strings.
SONATINA = {"strings": 2, "slow strings": 2, "pizz": 9, "violin": 2, "cello": 8, "bass": 10, "choir": 35,
            "trumpet": 28, "trombone": 32, "brass": 32, "tuba": 34, "horn": 30}
KICK, SNARE, RIM, HAT, CRASH, RIDE = 36, 38, 37, 42, 49, 51

_rng = random.Random(4)
_events = {"orchestra": [], "band": []}
_channels = {"orchestra": {}, "band": {"drums": 9}}


def pitch(p):
    """"D4" to 62, "Bb2" to 46. Middle C is C4."""
    if isinstance(p, int):
        return p
    step = {"C": 0, "D": 2, "E": 4, "F": 5, "G": 7, "A": 9, "B": 11}[p[0]]
    return 12 * (int(p.lstrip("ABCDEFG#b")) + 1) + step + p.count("#") - p[1:].count("b")


def note(voice, t, length, pitches, strength=90):
    group = "orchestra" if voice in ORCHESTRA else "band"
    if voice not in ORCHESTRA and voice not in BAND:
        raise ValueError("no voice called %r; there are %s" % (voice, ", ".join([*ORCHESTRA, *BAND])))
    channels = _channels[group]
    if voice not in channels:
        free = [c for c in range(16) if c != 9 and c not in channels.values()]
        if not free:
            raise ValueError("more than 15 voices in one group")
        channels[voice] = free[0]
    for p in pitches if isinstance(pitches, (list, tuple)) else [pitches]:
        on = max(0.0, t + _rng.uniform(-0.008, 0.008))
        v = max(1, min(127, round(strength) + _rng.randint(-7, 7)))
        key = pitch(p)
        if not 0 <= key <= 127:
            raise ValueError("%s is off the keyboard: C-1 to G9" % p)
        _events[group].append((round(on * TICKS), 1, bytes((0x90 | channels[voice], key, v))))
        _events[group].append((round(max(t + length, on + 0.03) * TICKS), 0, bytes((0x80 | channels[voice], key, 0))))


def run(voice, t0, t1, pitches, v0, v1, step=0.125):
    """Repeated notes from t0 to t1, stepping through pitches, growing from strength v0 to v1."""
    count = round((t1 - t0) / step)
    pitches = pitches if isinstance(pitches, (list, tuple)) else [pitches]
    for j in range(count):
        note(voice, t0 + j * step, step * 0.9, pitches[j % len(pitches)], v0 + (v1 - v0) * j / max(1, count - 1))


def hit(t, strength=120, chord=("D3", "A3", "D4"), length=0.5):
    """Everyone at once. Put it on the frame the eye reads as the blow."""
    note("timpani", t, 0.6, ["D2", "D3"], strength)
    note("taiko", t, 0.6, ["D2", "D1"], strength)
    note("drums", t, 0.3, [KICK, CRASH], strength)
    note("brass", t, length, list(chord), strength)
    note("bass", t, length, "D1", strength)


def drive(t0, t1, root="D2", beat=0.25, strength=96):
    """A 3+3+2 engine: drums on the accents over a constant motor of short notes, so the energy never drops out."""
    base, line = pitch(root), (0, 0, 0, 3, 0, 0, 5, 7)
    for j in range(round((t1 - t0) / beat)):
        t, k = t0 + j * beat, j % 8
        accent = k in (0, 3, 6)
        for half in (0, 1):
            note("strings", t + half * beat / 2, beat * 0.4, [base + line[k] + 12, base + line[k] + 24],
                 strength + (6 if accent and not half else -16))
            note("drums", t + half * beat / 2, 0.08, SNARE, 44 if half else 58)
        note("pizz", t, beat * 0.8, base + line[k], strength)
        if accent:
            note("timpani", t, 0.3, base, strength + 20)
            note("taiko", t, 0.3, [base - 12, base], strength + 20)
            note("drums", t, 0.2, KICK, strength + 16)


def _varlen(v):
    out = [v & 0x7F]
    while v > 0x7F:
        v >>= 7
        out.append(0x80 | (v & 0x7F))
    return bytes(reversed(out))


def save():
    """score.py OUTDIR [--sonatina]: writes orchestra.mid and band.mid, and prints what each must load."""
    sonatina = "--sonatina" in sys.argv
    for group, programs in (("orchestra", SONATINA if sonatina else ORCHESTRA), ("band", BAND)):
        if not _events[group]:
            continue
        missing = [v for v in _channels[group] if v not in programs]
        if missing:
            sys.exit("Sonatina has no %s" % ", ".join(missing))
        setup = b"".join(b"\x00" + bytes((0xC0 | ch, programs[v])) for v, ch in _channels[group].items())
        body, last = b"\x00\xff\x51\x03" + (500000).to_bytes(3, "big") + setup, 0
        for tick, _, msg in sorted(_events[group]):   # a note ends before the next starts on the same tick
            body += _varlen(tick - last) + msg
            last = tick
        body += b"\x00\xff\x2f\x00"
        with open("%s/%s.mid" % (sys.argv[1], group), "wb") as out:
            out.write(b"MThd" + struct.pack(">IHHH", 6, 0, 1, TICKS // 2) + b"MTrk" + struct.pack(">I", len(body)) + body)
        print(group, ",".join("%d:%d" % (ch, programs[v]) for v, ch in _channels[group].items()))

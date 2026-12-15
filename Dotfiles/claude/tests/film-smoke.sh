#!/usr/bin/env bash
# Exercise wtf-film's scripts, and the flash check and review pictures it shares with wtf-demo-video.
#
# Their failure modes are dangerous flashing passed as safe, a sound that lands off its frame, a
# film joined from missing or stale frames, a rehearsal that calls a hidden face or a crash fine, and a
# caption that does not go with the voice.
#
# A stand-in plays Blender, and another the voice. With a real one on PATH the starter film is rendered as well. The drawn
# films need Playwright: PLAYWRIGHT_DIR is a folder that has it installed.
set -Eeuo pipefail

SKILLS="$(cd "$(dirname "$0")/.." && pwd)/skills"
FILM=$SKILLS/wtf-film DEMO=$SKILLS/wtf-demo-video/scripts
: "${PLAYWRIGHT_DIR:?a folder with playwright installed}"
PLAYWRIGHT_DIR=$(cd "$PLAYWRIGHT_DIR" && pwd)
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
cd "$WORK"
failures=0

report() { # LABEL OK DETAIL
  if [ "$2" = 1 ]; then echo "  ok    $1"; else
    printf '  FAIL  %s\n%s\n' "$1" "$3" >&2
    failures=$((failures + 1))
  fi
}
# expect LABEL EXIT TEXT COMMAND...: the command must exit so, and print TEXT.
expect() {
  local label=$1 want=$2 text=$3 rc=0 out
  shift 3
  out=$("$@" 2>&1) || rc=$?
  report "$label" "$([ "$rc" = "$want" ] && [[ $out == *"$text"* ]] && echo 1 || echo 0)" "exit $rc, wanted $want and '$text': $out"
}

echo "flash-check"
# flashing FILE RATE AREA [LOW HIGH]: grey levels, RATE times a second, over that share of the frame.
flashing() {
  ffmpeg -loglevel error -y -f lavfi -i "color=black:s=320x180:r=30:d=3,format=gray,geq=lum='if(lt(X,W*$3)*lt(mod(T*$2,1),0.5),${5:-235},${4:-16})'" -pix_fmt yuv420p "$1"
}
flashing fast.mp4 5 1
flashing slow.mp4 2 1
flashing small.mp4 5 0.12
flashing faint.mp4 5 1 100 110
ffmpeg -loglevel error -y -f lavfi -i "color=black:s=320x180:r=30:d=3" -f lavfi -i "color=red:s=320x180:r=30:d=3" \
  -filter_complex "[0][1]overlay=enable='lt(mod(t*5,1),0.5)'" red.mp4
expect "five flashes a second fail" 1 "more than 3 flashes" node "$DEMO/flash-check.mjs" fast.mp4
expect "five red flashes a second fail" 1 "more than 3 red flashes" node "$DEMO/flash-check.mjs" red.mp4
expect "two a second pass" 0 "nothing over the limit" node "$DEMO/flash-check.mjs" slow.mp4
expect "a small area is noted and passes" 0 "note" node "$DEMO/flash-check.mjs" small.mp4
expect "a faint flicker passes" 0 "nothing over the limit" node "$DEMO/flash-check.mjs" faint.mp4
# changes FILE COUNT: that many changes between black and white inside a second, then nothing.
changes() {
  ffmpeg -loglevel error -y -f lavfi -i "color=black:s=320x180:r=30:d=3,format=gray,geq=lum='if(mod(clip(floor((T-0.5)/0.1)+1,0,$2),2),235,16)'" -pix_fmt yuv420p "$1"
}
changes seven.mp4 7
changes eight.mp4 8
expect "three flashes and half of another pass" 0 "nothing over the limit" node "$DEMO/flash-check.mjs" seven.mp4
expect "four flashes fail" 1 "more than 3 flashes" node "$DEMO/flash-check.mjs" eight.mp4
ffmpeg -loglevel error -y -f lavfi -i "color=black:s=320x180:r=120:d=2,format=gray,geq=lum='if(mod(N,2),235,16)'" -pix_fmt yuv420p quick.mp4
expect "flashing on every other frame of 120 a second fails" 1 "more than 3 flashes" node "$DEMO/flash-check.mjs" quick.mp4
ffmpeg -loglevel error -y -f lavfi -i "color=black:s=320x180:r=120:d=10,format=gray,geq=lum='if(between(N,480,599)*mod(N,2),235,16)'" \
  -vf "select='between(n,480,599)+lt(mod(n,9),4)'" -fps_mode vfr -pix_fmt yuv420p uneven.mp4
expect "fast flashing in a film of uneven frames fails" 1 "more than 3 flashes" node "$DEMO/flash-check.mjs" uneven.mp4
expect "a missing film is not a pass" 2 "cannot read" node "$DEMO/flash-check.mjs" nothing.mp4
head -c 3000 fast.mp4 > cut.mp4
expect "a broken film is not a pass" 2 "cannot" node "$DEMO/flash-check.mjs" cut.mp4
# With its index in front, a film cut short still opens. This one only flashes in the part that is gone.
ffmpeg -loglevel error -y -f lavfi -i "color=black:s=320x180:r=30:d=6,format=gray,geq=lum='if(gt(T,4)*lt(mod(T*5,1),0.5),235,16)',noise=alls=20:allf=t" \
  -pix_fmt yuv420p -movflags +faststart late.mp4
expect "flashing late in a film fails" 1 "more than 3 flashes" node "$DEMO/flash-check.mjs" late.mp4
head -c "$(($(wc -c < late.mp4) * 6 / 10))" late.mp4 > cut.mp4
expect "a film that stops being readable is not a pass" 2 "to the end" node "$DEMO/flash-check.mjs" cut.mp4

echo "review"
mkdir "a film" && mv slow.mp4 "a film/"
expect "a sheet" 0 "sheet.png" "$DEMO/review.sh" sheet "a film/slow.mp4" 9
size=$(ffprobe -v error -show_entries stream=width,height -of csv=p=0 "a film/review/sheet.png")
report "the sheet has nine pictures in rows of five" "$([ "$size" = 2424,546 ] && echo 1 || echo 0)" "$size"
expect "a strip" 0 "12 pictures" "$DEMO/review.sh" strip "a film/slow.mp4" 1-2
expect "a strip of an uneven number" 0 "13 pictures" "$DEMO/review.sh" strip "a film/slow.mp4" 1-2.1
corner=$(ffmpeg -loglevel error -i "a film/review/strip-1-2.1.png" -vf "crop=400:200:2500:600,scale=1:1,format=gray" -f rawvideo - | od -An -tu1 | tr -d ' ')
report "no picture from after the stretch" "$([ "$corner" -gt 100 ] && [ "$corner" -lt 150 ] && echo 1 || echo 0)" "the last cell is $corner, not the grey ground"
expect "a strip past the end is refused" 2 "not inside the film" "$DEMO/review.sh" strip "a film/slow.mp4" 8-9
expect "a strip between two frames is refused" 2 "no picture" "$DEMO/review.sh" strip "a film/slow.mp4" 2.99-3
expect "a sheet nobody could read is refused" 2 "too many to read" "$DEMO/review.sh" sheet "a film/slow.mp4" 100000

echo "sfx"
cat > sounds.json <<'JSON'
{ "seconds": 3, "events": [ { "kind": "impact", "at": 1.5, "db": -3 }, { "kind": "whoosh", "at": 0.6, "db": -12 } ] }
JSON
expect "effects alone" 0 "2 sounds" node "$FILM/scripts/sfx.mjs" sounds.json
# The first loud moment after 1 s, and the loudest before it, in seconds.
read -r blow air < <(node -e '
  const b = require("fs").readFileSync("effects.wav").subarray(44), level = (s) => { let m = 0; for (let i = Math.round(s * 48000); i < (s + 0.01) * 48000; i++) m = Math.max(m, Math.abs(b.readInt16LE(i * 4))); return m; };
  const steps = [...Array(298).keys()].map((k) => k / 100), top = Math.max(...steps.map(level));
  const early = steps.filter((s) => s < 1.2), loud = early.map(level);
  console.log(steps.find((s) => s > 1 && level(s) > top / 2), early[loud.indexOf(Math.max(...loud))]);')
report "an impact lands on its time" "$(awk -v x="$blow" 'BEGIN { print (x >= 1.48 && x <= 1.52) }')" "wanted 1.5, got $blow"
report "a whoosh is loudest on its time" "$(awk -v x="$air" 'BEGIN { print (x >= 0.45 && x <= 0.75) }')" "wanted 0.6, got $air"
for kind in riser click step; do
  echo "{ \"seconds\": 3, \"events\": [ { \"kind\": \"$kind\", \"at\": 1.5, \"pan\": -1 } ] }" > one.json
  node "$FILM/scripts/sfx.mjs" one.json >/dev/null
  read -r peak left right < <(node -e '
    const b = require("fs").readFileSync("effects.wav").subarray(44), top = [0, 0]; let at = 0;
    for (let i = 0; i < b.length / 4; i++) for (const s of [0, 1]) { const v = Math.abs(b.readInt16LE(i * 4 + s * 2)); if (v > top[s]) { top[s] = v; if (!s) at = i / 48000; } }
    console.log(at, ...top);')
  report "a $kind lands on its time, on its side" "$(awk -v x="$peak" -v l="$left" -v r="$right" 'BEGIN { print (x >= 1.4 && x <= 1.6 && l > 4 * r) }')" "peak at $peak, left $left, right $right"
done
node "$FILM/scripts/sfx.mjs" sounds.json >/dev/null
cp effects.wav music.wav
expect "effects over music" 0 "over the music" node "$FILM/scripts/sfx.mjs" sounds.json --music music.wav
loud=$(ffmpeg -hide_banner -nostats -i mix.wav -af ebur128 -f null - 2>&1 | sed -n 's/^ *I: *\(-[0-9.]*\) LUFS/\1/p' | tail -1)
report "the mix is near -14 LUFS" "$(awk -v l="${loud:-0}" 'BEGIN { print (l > -17 && l < -13) }')" "$loud"
# ffmpeg's compressor can drop the end of the music, but not on every run.
echo '{ "seconds": 8, "events": [ { "kind": "click", "at": 1, "db": -12 } ] }' > long.json
ffmpeg -loglevel error -y -f lavfi -i "sine=440:d=8:r=48000" -ac 2 tone.wav
loudness() { ffmpeg -nostdin -hide_banner -ss "$1" -to "$2" -i mix.wav -af volumedetect -f null - 2>&1 | sed -n 's/.*mean_volume: \(.*\) dB/\1/p'; }
ends=
for _ in 1 2 3 4 5 6; do
  node "$FILM/scripts/sfx.mjs" long.json --music tone.wav >/dev/null
  ends+=" $(loudness 7.9 8)"
done
report "the music lasts to the end of the film" "$(awk -v e="$ends" -v m="$(loudness 5 6)" 'BEGIN { n = split(e, v, " "); ok = n == 6 && m > -40; for (k in v) if (v[k] < m - 0.3) ok = 0; print ok + 0 }')" "the last 0.1 s, in dB:$ends"
echo '{ "seconds": 3, "events": [ { "kind": "boing", "at": 1 } ] }' > bad.json
expect "an unknown sound is refused" 2 "no such sound" node "$FILM/scripts/sfx.mjs" bad.json
echo '{ "seconds": 3, "events": [ { "kind": "click", "at": 9 } ] }' > bad.json
expect "a sound after the end is refused" 2 "inside the film" node "$FILM/scripts/sfx.mjs" bad.json
# One value that is not a number used to silence the whole track.
for bad in '"db": "loud"' '"pan": null' '"length": 0'; do
  echo "{ \"seconds\": 3, \"events\": [ { \"kind\": \"drone\", \"at\": 1, $bad } ] }" > bad.json
  expect "a sound with $bad is refused" 2 "event 1 (drone)" node "$FILM/scripts/sfx.mjs" bad.json
done
echo null > bad.json
expect "a list that is null is refused" 2 "needs \"seconds\"" node "$FILM/scripts/sfx.mjs" bad.json
expect "music with no name is refused" 2 "--music needs a value" node "$FILM/scripts/sfx.mjs" sounds.json --music ""

echo "voice"
# The stand-in model says each word as a 0.3 s tone, one every 0.4 s from 0.5 s. A "." or "," is a token of its own.
# Each sentence comes back as a part of its own, and only the first has silence before it. "mute" comes back with no times.
mkdir -p talk/fake && cd talk
cat > fake/kokoro.py <<'PY'
import math, re
from types import SimpleNamespace as Bag
class KModel:
    def __init__(self, **k): print("a model was loaded")
    def eval(self): return self
class KPipeline:
    def __init__(self, **k): pass
    def __call__(self, text, voice, speed):
        parts = re.split(r"(?<=[.])(?<!Dr[.])\s+", text)
        for k, part in enumerate(parts): yield self.say(part, 0 if k else 0.5, 0.6 if k == len(parts) - 1 else 0)
    def say(self, text, at, after):
        tokens = []
        for t, space in re.findall(r"(Dr\.|[$]|[\w':]+(?:[.]\d+)?|[^\w\s])(\s*)", text):
            says = t[0].isalnum()
            timed = t != "$" and "mute" not in text
            tokens.append(Bag(text=t, whitespace=space, start_ts=at if timed else None, end_ts=at + 0.3 if timed else None))
            at += 0.4 if says else 0
        audio = [0.0] * int((at + after) * 24000)
        for t in tokens:
            if t.text[0].isalnum() and timed:
                for i in range(int(t.start_ts * 24000), int(t.end_ts * 24000)): audio[i] = 0.4 * math.sin(i / 2)
        return Bag(audio=Bag(tolist=lambda: audio), tokens=tokens)
PY
echo 'def manual_seed(n): pass' > fake/torch.py
cat > fake/huggingface_hub.py <<'PY'
def hf_hub_download(repo, name, revision):
    if "nobody" in name: raise OSError("404")
    return name
PY
speak() { PYTHONPATH=fake python3 "$FILM/scripts/voice.py" "$@"; }
cat > lines.json <<'JSON'
{ "width": 18, "lines": { "one": "It cost Dr. Lee $12.50, which hurt. The moon is late again" } }
JSON
expect "a long phrase is cut to the width of a tall film" 0 "It cost Dr. | Lee \$12.50, | which hurt. | The moon is | late again" speak
cat > lines.json <<'JSON'
{ "lines": { "dash": "- Hello there, my friend.", "dots": "... and then it left.", "and": "We had fish & chips by the sea last night." } }
JSON
expect "a line can start with a dash" 0 "- Hello there, my friend." speak
expect "or with dots" 0 "... and then it left." speak
expect "an ampersand is a word and not a pause" 0 "We had fish & chips | by the sea last night." speak
cat > lines.json <<'JSON'
{ "width": 24, "lines": { "one": "It cost Dr. Lee $12.50, which hurt. The moon is late again", "two": "So he left." } }
JSON
expect "lines are spoken" 0 "voice.js: 2 lines" speak
expect "captions stop where the voice does, and not at Dr." 0 "It cost Dr. Lee \$12.50, | which hurt. | The moon is late again" speak
expect "a word's time is when it is heard" 0 "0.05 4.05" node -p \
  'const { one } = JSON.parse(require("fs").readFileSync("voice.js", "utf8").split("=")[1]); [one.phrases[0][0][1], one.phrases[2][3][1]].join(" ")'
cp lines.json whole.json && cksum voice/one.wav voice.js > before
echo '{ "lines": { "one": "Something else.", "two": "mute" } }' > lines.json
expect "a line that comes back with no times stops the run" 1 "two: no word times" speak
report "and leaves the sound and the times as they were" "$(cksum voice/one.wav voice.js | cmp -s - before && echo 1 || echo 0)" "voice/one.wav or voice.js changed"
mv whole.json lines.json
echo '{ "seconds": 8, "events": [ { "kind": "voice", "line": "one", "at": 2 } ] }' > sounds.json
ffmpeg -loglevel error -y -f lavfi -i "sine=440:d=8:r=48000" -ac 2 tone.wav
expect "a line never started is named" 0 "NEVER SAID: two" node "$FILM/scripts/sfx.mjs" sounds.json --music tone.wav
# level FROM TO: the loudness of that stretch of the mix around the tone's pitch, in dB.
level() { ffmpeg -nostdin -hide_banner -ss "$1" -to "$2" -i mix.wav -af "bandpass=f=440:width_type=h:w=40,volumedetect" -f null - 2>&1 | sed -n 's/.*mean_volume: \(.*\) dB/\1/p'; }
before=$(level 0.5 1.4) during=$(level 2.34 2.44) after=$(level 7.5 7.9)
report "the music is down while someone speaks, and up again after" "$(awk -v b="$before" -v d="$during" -v a="$after" 'BEGIN { print (b - d > 7 && a - d > 7) }')" "before $before, during $during, after $after"
first=$(node -e 'const b = require("fs").readFileSync("voice.wav").subarray(44); for (let i = 0; i < b.length; i += 4) if (Math.abs(b.readInt16LE(i)) > 500) { console.log(i / 4 / 48000); break; }')
report "a line starts on its second" "$(awk -v x="$first" 'BEGIN { print (x > 2 && x < 2.1) }')" "wanted 2.05, got $first"
says() { echo "{ \"seconds\": 8, \"events\": [ $1 ] }" > bad.json; node "$FILM/scripts/sfx.mjs" bad.json; }
expect "two lines at once are refused" 2 "two (3s to" says '{ "kind": "voice", "line": "one", "at": 1 }, { "kind": "voice", "line": "two", "at": 3 }'
expect "a line that outlives the film is refused" 2 "after the film does" says '{ "kind": "voice", "line": "one", "at": 6 }'
expect "a line nobody has spoken is refused" 2 "run voice.py" says '{ "kind": "voice", "line": "three", "at": 1 }'
echo '{ "seconds": 8, "events": [ { "kind": "voice", "line": "two", "at": 5.3 }, { "kind": "voice", "line": "one", "at": 0.3 } ] }' > close.json
expect "two lines are mixed" 0 "2 spoken lines" node "$FILM/scripts/sfx.mjs" close.json --music tone.wav
during=$(level 1.04 1.14) between=$(level 5.1 5.3)
report "the music dips once for two lines close together" "$(awk -v b="$between" -v d="$during" 'BEGIN { print (b - d < 1 && d - b < 1) }')" "during $during, between $between"
cp voice/two.wav voice/cut.wav
expect "a line taken out of the script is refused" 2 "no line called cut" says '{ "kind": "voice", "line": "cut", "at": 1 }'
expect "a voice that is not there is refused" 1 "could not get the voice af_nobody" speak --try af_nobody
expect "voices can be tried" 0 "ask the user to pick" speak --try af_heart,bf_emma
report "the model is loaded once for all of them" "$([ "$(speak --try af_heart,am_adam,bf_emma | grep -c 'model was loaded')" = 1 ] && echo 1 || echo 0)" "loaded more than once"
echo '{ "lines": { "one": "..." } }' > lines.json
expect "a line with nothing to say is refused" 1 "one says nothing" speak
cd ..

echo "score"
mkdir score && cp "$FILM"/assets/{music,score}.py score/
expect "the starter's cue" 0 "orchestra" python3 score/score.py score
cp score/orchestra.mid first.mid && python3 score/score.py score >/dev/null
report "the same score gives the same notes" "$(cmp -s first.mid score/orchestra.mid && echo 1 || echo 0)" "the MIDI differs"
printf 'from music import *\nhit(2.0)\ndrive(3, 4)\nnote("horn", 1.0, 0.5, "Bb3")\nsave()\n' > score/one.py
expect "hit() and drive() play on Sonatina too" 0 "orchestra" python3 score/one.py score --sonatina
python3 score/one.py score >/dev/null
first=$(python3 - score/band.mid <<'PY'
import sys
b = open(sys.argv[1], "rb").read()
division, i, tick = int.from_bytes(b[12:14], "big"), 22, 0
while True:
    d = 0
    while b[i] & 0x80:
        d, i = d << 7 | b[i] & 0x7F, i + 1
    d, i = d << 7 | b[i], i + 1
    tick += d
    if b[i] == 0xFF:
        i += 3 + b[i + 2]
    elif b[i] >> 4 == 0xC:
        i += 2
    else:
        break
print(tick / (2 * division))   # 120 to the minute: two quarter notes a second
PY
)
report "a hit lands on its second" "$(awk -v x="$first" 'BEGIN { print (x > 1.98 && x < 2.02) }')" "wanted 2, got $first"
printf 'from music import *\nnote("kazoo", 1.0, 0.5, "D4")\nsave()\n' > score/bad.py
expect "an unknown voice is refused" 1 "no voice called" python3 score/bad.py score
printf 'from music import *\nnote("oboe", 1.0, 0.5, "D4")\nsave()\n' > score/bad.py
expect "a voice Sonatina lacks is refused" 1 "Sonatina has no oboe" python3 score/bad.py score --sonatina
printf 'from music import *\nnote("bells", 1.0, 0.5, "C10")\nsave()\n' > score/bad.py
expect "a note off the keyboard is refused" 1 "C10 is off the keyboard" python3 score/bad.py score
for pitches in '["D4", "E4"]' '("D4", "E4")'; do
  printf 'from music import *\nrun("strings", 0, 1, %s, 70, 100, step=0.25)\nsave()\n' "$pitches" > score/steps.py
  python3 score/steps.py score >/dev/null && cksum < score/orchestra.mid
done > steps
report "run() steps through a tuple as through a list" "$([ "$(sort -u steps | wc -l)" -eq 1 ] && echo 1 || echo 0)" "$(cat steps)"
if [ "$(uname)" = Darwin ]; then
  # The stand-in synth writes a tone, or with FAKE=silent nothing to hear. The bank is already in the cache.
  mkdir -p bin cache/wtf-film && touch cache/wtf-film/MuseScore_General.sf2
  cat > bin/swift <<'SH'
#!/usr/bin/env bash
ffmpeg -nostdin -loglevel error -y -f lavfi -i "sine=440:d=$5:r=48000,volume=$([ "${FAKE:-}" = silent ] && echo 0 || echo 1)" -ac 2 "$4"
SH
  chmod +x bin/swift
  score() { (cd score && PATH="$WORK/bin:$PATH" XDG_CACHE_HOME="$WORK/cache" "$FILM/scripts/score.sh" "${length:-6}" "$@"); }
  expect "score.sh mixes the groups" 0 "music.wav: 6s" score
  loud=$(ffmpeg -hide_banner -nostats -i score/music.wav -af ebur128 -f null - 2>&1 | sed -n 's/^ *I: *\(-[0-9.]*\) LUFS/\1/p' | tail -1)
  report "the music is near -14 LUFS" "$(awk -v l="${loud:-0}" 'BEGIN { print (l > -16 && l < -12) }')" "$loud"
  FAKE=silent expect "a silent group is refused" 2 "came out silent" score
  expect "two lengths are refused" 2 "one length" score 8
  length=0.3 expect "a cue too short to measure is refused" 2 "too short" score
else
  echo "  NOT RUN: score.sh needs macOS"
fi

echo "render"
# The stand-in: 6 frames, each a grey of its own number. FAKE breaks it one way at a time.
cat > blender <<'SH'
#!/usr/bin/env bash
set -eu
out=frames frames='' part=0/1
while [ $# -gt 0 ]; do case $1 in
  --rehearse) case ${FAKE:-} in
      crash) echo "Traceback: frame 4" >&2; exit 1 ;;
      hidden) echo "FAIL wide: face is hidden"; echo "REHEARSED faults: 1"; exit 1 ;;
      *) echo "REHEARSED no faults"; exit ;; esac ;;
  --list) [ "${FAKE:-}" != none ] || { echo 'TOTAL 0 frames 10 fps 0.000s'; exit; }
    printf 'SHOT wide shot 0-5 0.00s 0.60s\nTOTAL 6 frames 10 fps 0.600s\n'; exit ;;
  --out) out=$2; shift ;; --frames) frames=$2; shift ;; --part) part=$2; shift ;;
esac; shift; done
[ "${FAKE:-}" != broken ] || { echo "Traceback: at once" >&2; exit 1; }
mkdir -p "$out"
k=0 before=0
for f in ${frames//,/ }; do k=$((k + 1)); done
for f in $([ -n "$frames" ] && echo "${frames//,/ }" || seq "${part%/*}" "${part#*/}" 5); do
  [ "${FAKE:-}" = crash ] && [ "$f" = 4 ] && { echo "Traceback: frame 4" >&2; exit 1; }
  [ "${FAKE:-}" = slow ] && sleep 1
  [ "${FAKE:-}" = short ] && [ "$f" = 4 ] && continue
  grey=$((f * 40)); [ "${FAKE:-}" = leak ] && grey=$((grey + before)); before=30
  ffmpeg -nostdin -loglevel error -y -f lavfi -i "color=0x$(printf '%02x%02x%02x' "$grey" "$grey" "$grey"):s=64x36" -frames:v 1 "$out/$(printf %05d "$f").png"
done
SH
chmod +x blender
touch film.py
export BLENDER=$WORK/blender
R=$FILM/scripts/render.sh
expect "a film of every frame" 0 "6 frames" "$R" out.mp4
shades=$(ffmpeg -loglevel error -i out.mp4 -vf scale=1:1,format=gray -f rawvideo - | od -An -tu1)
report "the frames are in order" "$(tr -s ' ' '\n' <<<"$shades" | awk 'NF { if (c++ && $1 + 0 <= last + 0) bad = 1; last = $1 } END { print (c == 6 && !bad) }')" "$shades"
touch frames/out/00099.png
expect "a frame of an older cut is cleared, and the older film kept" 0 "now out-v1.mp4" "$R" out.mp4 --audio music.wav
length=$(ffprobe -v error -select_streams v -show_entries stream=duration -of csv=p=0 out.mp4)
report "longer music does not lengthen the film" "$(awk -v x="$length" 'BEGIN { print (x > 0.55 && x < 0.65) }')" "$length"
heard() { ffprobe -v error -select_streams a -show_entries stream=codec_name -of csv=p=0 out.mp4; }
report "the film has its sound" "$([ "$(heard)" = aac ] && echo 1 || echo 0)" "no audio stream"
ffmpeg -loglevel error -y -i music.wav -t 0.2 brief.wav
expect "a film with a brief track" 0 "6 frames" "$R" out.mp4 --audio brief.wav
length=$(ffprobe -v error -select_streams v -show_entries stream=duration -of csv=p=0 out.mp4)
report "shorter music does not cut the film" "$(awk -v x="$length" 'BEGIN { print (x > 0.55 && x < 0.65) }')" "$length"
# A video as the sound must not lend the film its pictures.
ffmpeg -loglevel error -y -f lavfi -i color=white:s=640x360:r=30:d=2 -i music.wav -shortest -pix_fmt yuv420p other.mp4
expect "a video can be the sound" 0 "6 frames" "$R" out.mp4 --audio other.mp4
first=$(ffmpeg -loglevel error -i out.mp4 -frames:v 1 -vf scale=1:1,format=gray -f rawvideo - | od -An -tu1 | tr -d ' ')
report "and the pictures are still the film's" "$([ "$first" -lt 40 ] && echo 1 || echo 0)" "the first frame is $first, not black"
expect "a file with no sound is refused" 2 "no sound in" "$R" out.mp4 --audio film.py
expect "audio with no name is refused" 2 "--audio needs a value" "$R" out.mp4 --audio ""
expect "a missing folder is refused" 2 "no such folder" "$R" nowhere/out.mp4
expect "a percent sign in the name" 0 "6 frames" "$R" "100%.mp4"
FAKE=none expect "a film of no frames has nothing to check" 2 "no frames" "$R" out.mp4 --check
FAKE=broken expect "a crash is not a frame that depends on another" 2 "Traceback" "$R" out.mp4 --check
expect "two modes at once are refused" 2 "one at a time" "$R" out.mp4 --check --rehearse
FAKE=slow "$R" stopped.mp4 >/dev/null 2>&1 & stopped=$!
for _ in {1..100}; do [ -z "$(find frames/stopped -name log2 2>/dev/null)" ] || break; sleep 0.1; done
workers=$(pgrep -P "$stopped" | tr '\n' ' ')
kill "$stopped" && { wait "$stopped" || true; }
sleep 0.3
# shellcheck disable=SC2086 # one argument each
report "a render that is stopped stops its Blenders" "$([ -n "$workers" ] && ! kill -0 $workers 2>/dev/null && echo 1 || echo 0)" "of '$workers' some live on"
was=$(cksum < out.mp4)
FAKE=crash expect "a crash stops the film and shows why" 2 "Traceback" "$R" out.mp4
FAKE=short expect "a missing frame stops the film" 2 "expected 6 frames, got 5" "$R" out.mp4
report "a failed render leaves the last film alone" "$([ "$was" = "$(cksum < out.mp4)" ] && echo 1 || echo 0)" "out.mp4 changed"
expect "steady frames pass --check" 0 "holds" "$R" out.mp4 --check
FAKE=leak expect "a frame that depends on the last one fails --check" 1 "FAIL frame 2" "$R" out.mp4 --check
expect "a clean rehearsal passes" 0 "no faults" "$R" out.mp4 --rehearse
FAKE=hidden expect "a fault fails the rehearsal" 1 "face is hidden" "$R" out.mp4 --rehearse
FAKE=crash expect "a rehearsal that crashed is not a fault list" 2 "Traceback" "$R" out.mp4 --rehearse
unset BLENDER

echo "drawn"
mkdir drawn && cd drawn && cp "$FILM"/assets/drawn/* . && ln -s "$PLAYWRIGHT_DIR/node_modules" node_modules
N=$FILM/scripts/rehearse.mjs
for look in paper newsprint scratch; do
  sed "s/?? 'paper'/?? '$look'/" index.html > "$look.html"
  expect "the starter rehearses in $look" 0 "no faults" node "$N" "$look.html" --size 480x270
done
for look in paper newsprint scratch; do
  expect "a still in $look" 0 "wrote 1 still" node "$DEMO/render.mjs" "$look.html" --size 480x270 --stills "$look" --at 1
done
sums=$(cksum {paper,newsprint,scratch}/*.png | awk '{ print $1 }' | sort -u | wc -l | tr -d ' ')
report "three looks are three pictures" "$([ "$sums" = 3 ] && echo 1 || echo 0)" "$sums different pictures"
at=$(node -p 'JSON.parse(require("fs").readFileSync("sounds.json")).events.find((e) => e.kind === "impact").at')
report "a sound is timed by its frame" "$([ "$at" = 4.583 ] && echo 1 || echo 0)" "frame 110 at 24 a second is 4.583, got $at"
# page NAME SCRIPT: a film of one shot.
page() { printf '<body style="margin:0"><script src="ink.js"></script><script>%s</script>' "$2" > "$1.html"; }
page out "film('paper', [['one', 24, (i) => { shape(oval(9, 0, 1), '#f00'); watch('face', oval(9, 0, 1)); }]]);"
expect "a face outside the frame fails" 1 "face is outside the frame on 24 of 24" node "$N" out.html --size 480x270
page blind "film('newsprint', [['one', 24, () => { glow(0, 0, 2, 'orange'); place(0, 0, { size: [2, 1] }, () => shape(oval(0, 0, 1), '#f00')); }]]);"
expect "a film that watches nothing is not a pass" 2 "framing was not checked" node "$N" blind.html --size 480x270
report "a film with no sounds clears the old list" "$([ "$(node -p 'JSON.parse(require("fs").readFileSync("sounds.json")).events.length')" = 0 ] && echo 1 || echo 0)" "$(cat sounds.json)"
page wide "film('paper', [['one', 24, () => { place(0, 0, { size: [9, 1] }, () => watch('wide', oval(0, 0, 1))); }]]);"
expect "a thing stretched past the sides is outside the frame" 1 "wide is outside the frame" node "$N" wide.html --size 480x270
echo '<p>hello' > plain.html
expect "a page that is not a film could not run" 2 "not a drawn film" node "$N" plain.html
PLAYWRIGHT_BROWSERS_PATH=$WORK/none expect "a missing browser is not a fault in the film" 2 "no browser" node "$N" out.html
letters() { page "$1" "film('paper', [['one', 24, () => { $2 }]]);"; node "$DEMO/render.mjs" "$1.html" --size 480x270 --stills "$1" --at 0.5 >/dev/null; cksum < "$1/at-0.50.png"; }
straight=$(letters straight "words('Up', 0, 0, 2, { align: 'center' });") leaning=$(letters leaning "words('Up', 0, 0, 2, { align: 'center', turn: 30 });")
report "words turn with what they are on" "$([ "$leaning" != "$straight" ] && [ "$(letters turned "place(0, 0, { turn: 30 }, () => words('Up', 0, 0, 2, { align: 'center' }));")" = "$leaning" ] && echo 1 || echo 0)" "not the picture of words turned by themselves"
report "words in a mirrored place still read forwards" "$([ "$(letters mirrored "place(0, 0, { size: [-1, 1] }, () => words('Up', 0, 0, 2, { align: 'center' }));")" = "$straight" ] && echo 1 || echo 0)" "not the picture of plain words"
page leak "let n = 0; film('paper', [['one', 24, () => shape(oval(n++ / 20, 0, 1), '#f00')]]);"
expect "a frame that depends on the last one fails" 1 "depends on the frames painted before it" node "$N" leak.html --size 480x270
page clear "film({ name: 'scratch', ground: 'transparent' }, [['one', 24, (i) => { if (i < 5) shape(oval(0, 0, 3), '#fff'); }]]);"
expect "nothing is left over on a clear ground" 2 "framing was not checked" node "$N" clear.html --size 480x270
page empty "film('paper', [['one', 24, () => watch('face', [])]]);"
expect "watching no points is refused" 1 "was given no points" node "$N" empty.html --size 480x270
page nan "film('paper', [['one', 24, () => watch('face', oval(undefined, 0, 1))]]);"
expect "watching a point that is not a number is refused" 1 "not a number" node "$N" nan.html --size 480x270
page late "film('paper', [['one', 24, (i) => { watch('face', oval(0, 0, 1)); if (i === 23) Promise.reject(new Error('too late')); }]]);"
expect "a shot that fails in a promise on its last frame fails" 1 "too late" node "$N" late.html --size 480x270
page part "film('paper', [['one', 16.8, () => {}]]);"
expect "a shot of part of a frame is refused" 1 "must be a whole number" node "$N" part.html --size 480x270
page stuck "film('paper', [['one', 24, (i) => { while (i === 3) {} }]]);"
expect "a shot that never ends is stopped" 1 "frame 3: the drawing did not settle" node "$N" stuck.html --size 480x270
page throws "film('paper', [['one', 24, (i) => { if (i === 9) missing(); }]]);"
expect "a shot that throws fails and names the frame" 1 "frame 9" node "$N" throws.html --size 480x270
cp ../talk/voice.js .
# spoken NAME SHOTS: a film of two shots that shows the line "two", 1.4 s long, so 34 frames.
spoken() { page "$1" "</script><script src=\"voice.js\"></script><script>const up = (i) => { watch('m', oval(0, 0, 1)); caption(say('two', i), 0, -4, 0.5); }; film('paper', [$2]);"; }
spoken whole "['a', 24, (i) => up(i)], ['b', 24, () => up(frame)]"
expect "a caption that lasts as long as its line passes" 0 "1 sounds" node "$N" whole.html --size 480x270
spoken gone "['a', 24, (i) => up(i)], ['b', 24, () => {}]"
expect "a caption that goes at the cut fails" 1 "two: its caption is up for 24 of its 34 frames" node "$N" gone.html --size 480x270
page third "</script><script src=\"voice.js\"></script><script>film('paper', [['one', 1, () => { const [a, b] = [97, 98].map((i) => say('one', i)); throw new Error(\`\${a.now}, \${b.now}: \${b.words.join(' ')}\`); }]]);"
expect "a later phrase is shown with the word being said" 1 "2, 3: The moon is late again" node "$N" third.html --size 480x270
page mute "film('paper', [['one', 24, (i) => say('three', i)]]);"
expect "a line that was never spoken is refused" 1 "no line called three" node "$N" mute.html --size 480x270
page odd "film('crayon', []);"
expect "an unknown look is refused" 1 "no look called crayon" node "$N" odd.html --size 480x270
cd ..

report "the kit and the starter are valid Python" "$(python3 -c 'import sys
for p in sys.argv[1:]: compile(open(p).read(), p, "exec")' "$FILM"/assets/*.py && echo 1 || echo 0)" "see above"
skipped=
if command -v blender >/dev/null; then
  mkdir real && cd real && cp "$FILM"/assets/*.py .
  for shape in 1920x1080 1080x1920; do
    expect "the starter renders in Blender at $shape" 0 "144 frames" "$R" starter.mp4 --scale 12 --size "$shape"
  done
  expect "a scale of nothing is refused" 2 "before the first frame" "$R" starter.mp4 --scale 0
  expect "frames that run backwards are refused" 1 "runs backwards" blender -b --factory-startup --python-exit-code 1 -P film.py -- --frames 88-60
  expect "the starter rehearses without a fault" 0 "everything watched stays in sight" "$R" starter.mp4 --rehearse
  expect "its sounds come from its shots" 0 "7 sounds" node "$FILM/scripts/sfx.mjs" sounds.json
  # spoil LABEL TEXT SED: the starter with one thing wrong must fail its rehearsal and say TEXT.
  spoil() {
    mkdir -p spoilt && cp kit.py spoilt/ && sed "$3" film.py > spoilt/film.py
    ! cmp -s film.py spoilt/film.py || { report "$1" 0 "the starter changed, and this sed no longer spoils it"; return; }
    (cd spoilt && "$R" x.mp4 --rehearse) > spoilt.txt 2>&1 && rc=0 || rc=$?
    report "$1" "$([ "$rc" = 1 ] && grep -q "$2" spoilt.txt && echo 1 || echo 0)" "exit $rc: $(cat spoilt.txt)"
  }
  spoil "a pole in front of the face is named" "robot is hidden .* by pole" 's/^switch = loft/pole = box((1.2, 0.4, 14), DARK, loc=(3.4, -5, 5)); switch = loft/'
  spoil "a caption over the face is named" "robot is hidden .* by 'CLICK'" 's/^click = words("CLICK", -7.2, 0.4, 2.6/click = words("CLICK", -5, 0, 4/; s/^    jump(i)$/    jump(i); show(click)/'
  spoil "a camera that misses the face fails" "robot is outside the frame" 's/(3.6, 0, keys(i, (9, 2.4), (18, 4.5), (28, 2.6)))/(3.6, 0, -1)/'
  spoil "a leap that holds one pose fails" "robot holds one pose" 's/(19, (-6, -55, -165, 1.0)), (25, (14, -20, -120, 1.1)), (28, (10, 0, -20, 0.7), settle)/(28, (10, 24, -150, 1.2))/'
  # An opaque panel made with an alpha hides things too, and a sun has no size to put back.
  cat > panel.py <<'PY'
import os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from kit import *
import bpy
start()
bpy.context.scene.collection.objects.link(bpy.data.objects.new("sun", bpy.data.lights.new("sun", "SUN")))
face = box((1, 1, 1), flat("#ff0000"))
card = panel(-8, -4.5, 8, 4.5, flat("#000000", alpha=0.9))
look((0, -9, 0), (0, 0, 0))
def covered(i, n):
    show(card)
    watch(face=face)
def turning(i, n):
    face.rotation_euler.z = i / 9
    acts(figure=face)
run([("covered", 24, covered), ("slides", 24, turning)])
PY
  expect "an opaque panel hides a face" 1 "covered: face is hidden on 24 of 24" blender -b --factory-startup --python-exit-code 1 -P panel.py -- --rehearse
  expect "a figure of one stiff part holds its pose" 1 "slides: figure holds one pose" blender -b --factory-startup --python-exit-code 1 -P panel.py -- --rehearse
  cp ../talk/voice.js . && cat > talk.py <<'PY'
import os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import kit
kit.start()
marked = ""
ob, red = kit.words("", 0, 0, 1, kit.flat("#ffffff")), kit.flat("#ff0000")
def up(i, n):
    global marked
    said = kit.say("two", kit.frame)
    kit.caption(ob, said, red)
    now = "".join(str(c.material_index) for c in ob.data.body_format)
    if said and now != marked: print("CAPTION from", kit.frame, ob.data.body, now)
    marked = now
kit.run([("a", 24, up), ("b", 24, lambda i, n: None)])
PY
  expect "a caption marks the word being said" 1 "CAPTION from 11 So he left. 00011000000" blender -b --factory-startup --python-exit-code 1 -P talk.py -- --rehearse
  expect "a caption that goes at the cut fails in 3D" 1 "two: its caption is up for 24 of its 34 frames" blender -b --factory-startup --python-exit-code 1 -P talk.py -- --rehearse
  expect "the starter's frames stand alone" 0 "holds" "$R" starter.mp4 --scale 25 --check
  expect "the starter passes the flash check" 0 "nothing over the limit" node "$DEMO/flash-check.mjs" starter.mp4
  cat > camera.py <<'PY'
import os, sys
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import kit
kit.start()
kit.sky((0, "#ffffff"))
kit.look((8, -8, 3), (0, 0, 1), lens=85)
def moves(i, n): kit.look((0, -5, 0), (0, 0, 0), lens=20, fstop=1)
def stays(i, n): print("CAMERA", round(kit.cam.data.lens), round(kit.cam.location.x), kit.cam.data.dof.use_dof)
kit.run([("moves", 1, moves), ("stays", 1, stays)])
PY
  expect "a shot that leaves the camera alone gets the built one" 0 "CAMERA 85 8 False" \
    blender -b --factory-startup --python-exit-code 1 -P camera.py -- --scale 5
  cd ..
else
  skipped=', but kit.py and film.py were only compiled: no blender here'
fi

[ "$failures" = 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "all passed$skipped"

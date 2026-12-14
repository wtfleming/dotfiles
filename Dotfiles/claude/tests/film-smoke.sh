#!/usr/bin/env bash
# Exercise wtf-film's scripts, and the flash check and review pictures it shares with wtf-demo-video.
#
# Their failure modes are dangerous flashing passed as safe, a sound that lands off its frame, a
# film joined from missing or stale frames, and a rehearsal that calls a hidden face or a crash fine.
#
# A stand-in plays Blender. With a real one on PATH the starter film is rendered as well. The drawn
# films need Playwright: PLAYWRIGHT_DIR is a folder that has it installed.
set -Eeuo pipefail

SKILLS="$(cd "$(dirname "$0")/.." && pwd)/skills"
FILM=$SKILLS/wtf-film DEMO=$SKILLS/wtf-demo-video/scripts
: "${PLAYWRIGHT_DIR:?a folder with playwright installed}"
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
expect "a missing film is not a pass" 2 "cannot read" node "$DEMO/flash-check.mjs" nothing.mp4
head -c 3000 fast.mp4 > cut.mp4
expect "a broken film is not a pass" 2 "cannot" node "$DEMO/flash-check.mjs" cut.mp4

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
cp effects.wav music.wav
expect "effects over music" 0 "over the music" node "$FILM/scripts/sfx.mjs" sounds.json --music music.wav
loud=$(ffmpeg -hide_banner -nostats -i mix.wav -af ebur128 -f null - 2>&1 | sed -n 's/^ *I: *\(-[0-9.]*\) LUFS/\1/p' | tail -1)
report "the mix is near -14 LUFS" "$(awk -v l="${loud:-0}" 'BEGIN { print (l > -17 && l < -13) }')" "$loud"
echo '{ "seconds": 3, "events": [ { "kind": "boing", "at": 1 } ] }' > bad.json
expect "an unknown sound is refused" 2 "no such sound" node "$FILM/scripts/sfx.mjs" bad.json
echo '{ "seconds": 3, "events": [ { "kind": "click", "at": 9 } ] }' > bad.json
expect "a sound after the end is refused" 2 "inside the film" node "$FILM/scripts/sfx.mjs" bad.json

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
  --list) printf 'SHOT wide shot 0-5 0.00s 0.60s\nTOTAL 6 frames 10 fps 0.600s\n'; exit ;;
  --out) out=$2; shift ;; --frames) frames=$2; shift ;; --part) part=$2; shift ;;
esac; shift; done
mkdir -p "$out"
k=0 before=0
for f in ${frames//,/ }; do k=$((k + 1)); done
for f in $([ -n "$frames" ] && echo "${frames//,/ }" || seq "${part%/*}" "${part#*/}" 5); do
  [ "${FAKE:-}" = crash ] && [ "$f" = 4 ] && { echo "Traceback: frame 4" >&2; exit 1; }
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
report "three looks are three pictures" "$(
  for look in paper newsprint scratch; do node "$DEMO/render.mjs" "$look.html" --size 480x270 --stills "$look" --at 1 >/dev/null; done
  [ "$(cat paper/*.png | cksum)" != "$(cat newsprint/*.png | cksum)" ] && [ "$(cat newsprint/*.png | cksum)" != "$(cat scratch/*.png | cksum)" ] && echo 1 || echo 0)" "two looks came out the same"
at=$(node -p 'JSON.parse(require("fs").readFileSync("sounds.json")).events.find((e) => e.kind === "impact").at')
report "a sound is timed by its frame" "$([ "$at" = 4.583 ] && echo 1 || echo 0)" "frame 110 at 24 a second is 4.583, got $at"
# page NAME SCRIPT: a film of one shot.
page() { printf '<body style="margin:0"><script src="ink.js"></script><script>%s</script>' "$2" > "$1.html"; }
page out "film('paper', [['one', 24, (i) => { shape(oval(9, 0, 1), '#f00'); watch('face', oval(9, 0, 1)); }]]);"
expect "a face outside the frame fails" 1 "face is outside the frame on 24 of 24" node "$N" out.html --size 480x270
page leak "let n = 0; film('paper', [['one', 24, () => shape(oval(n++ / 20, 0, 1), '#f00')]]);"
expect "a frame that depends on the last one fails" 1 "depends on the frames painted before it" node "$N" leak.html --size 480x270
page throws "film('paper', [['one', 24, (i) => { if (i === 9) missing(); }]]);"
expect "a shot that throws fails and names the frame" 1 "frame 9" node "$N" throws.html --size 480x270
page odd "film('crayon', []);"
expect "an unknown look is refused" 1 "no look called crayon" node "$N" odd.html --size 480x270
cd ..

if command -v blender >/dev/null; then
  mkdir real && cd real && cp "$FILM"/assets/*.py .
  for shape in 1920x1080 1080x1920; do
    expect "the starter renders in Blender at $shape" 0 "144 frames" "$R" starter.mp4 --scale 12 --size "$shape"
  done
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
  echo "  NOT RUN: no blender here, so kit.py and film.py were not tested"
fi

[ "$failures" = 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "all passed"

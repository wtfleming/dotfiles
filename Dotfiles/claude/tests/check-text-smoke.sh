#!/usr/bin/env bash
# Exercise wtf-demo-video's render.mjs against small films in a real browser: --check-text, and
# the order of a rendered film's frames. Also capture.mjs: states taken in the middle of a flow.
#
# Its failure modes are a line too short to read passing as clean, an ordinary way of building a
# title listed until nobody reads the output, frames from several browsers put out of order, and a
# cursor aimed where the click was not.
#
# PLAYWRIGHT_DIR names a directory with playwright and its Chromium installed.

set -Eeuo pipefail

SKILL="$(cd "$(dirname "$0")/.." && pwd)/skills/wtf-demo-video"
cd "${PLAYWRIGHT_DIR:?set PLAYWRIGHT_DIR to a directory with playwright installed}"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
cp "$SKILL/assets/kit.js" "$WORK/"
failures=0

# film LABEL EXPECTED BODY SCRIPT [FLAGS...]: EXPECTED is the exit status, a colon, then the listed texts.
film() {
  local label=$1 expected=$2 body=$3 script=$4 rc=0 out actual
  shift 4
  cat > "$WORK/film.html" <<HTML
<!doctype html><meta charset="utf-8"><style>body{margin:0;font:40px/1.2 sans-serif}div,pre{position:absolute;left:50px;top:50px;margin:0;white-space:nowrap}i{font-style:normal;display:inline-block}</style>
<body>$body<script src="kit.js"></script><script>const \$=(s)=>document.querySelector(s);window.DURATION=4;window.seek=(t)=>{$script};</script>
HTML
  out=$(node "$SKILL/scripts/render.mjs" "$WORK/film.html" --check-text "$@" 2>&1) || rc=$?
  actual="$rc:$(printf '%s\n' "$out" | sed -n 's/^t=.*: "\(.*\)"$/\1/p' | paste -sd'|' -)"
  if [ "$expected" = "$actual" ]; then
    echo "  ok    $label"
  else
    printf '  FAIL  %s: expected "%s", got "%s"\n%s\n' "$label" "$expected" "$actual" "$out" >&2
    failures=$((failures + 1))
  fi
}
HOLD='<div style="top:400px">Held throughout</div>'
# $(...) below is the film's own JavaScript.
# shellcheck disable=SC2016
{
film "held line" "0:" "$HOLD" ""
film "flashed line" "0:Gone before anyone reads it" "$HOLD<div id=a>Gone before anyone reads it</div>" '$("#a").style.opacity=t>1&&t<1.8?1:0'
film "drifting line" "0:Never still" "$HOLD<div id=a>Never still</div>" '$("#a").style.transform=`translateX(${t*40}px)`'
film "last line under 2 s" "0:The end" "$HOLD<div id=a>The end</div>" '$("#a").style.opacity=t>2.5?1:0'
film "off the frame" "0:Half out of frame" "$HOLD<div id=a style='left:1800px'>Half out of frame</div>" ""
film "a span per letter is one word" "0:" "<div id=a><i>L</i><i>a</i><i>u</i><i>n</i><i>c</i><i>h</i></div>" '[...$("#a").children].forEach((e,n)=>e.style.transform=`translateY(${60*(1-spring(t-n*.02,SPRING.type))}px)`);$("#a").style.opacity=t<1.7?1:0'
film "a span per word is separate words" "0:Ship it to all your users" "$HOLD<style>#a i{margin-right:12px}</style><div id=a><i>Ship</i><i>it</i><i>to</i><i>all</i><i>your</i><i>users</i></div>" '$("#a").style.opacity=t<1.5?1:0'
film "a child that never shows" "0:Save all of your changes right now" "$HOLD<div id=a>Save all of your changes right now<i style='opacity:0'>x</i></div>" '$("#a").style.opacity=t>1&&t<1.5?1:0'
film "parked outside its mask" "0:Out from under a mask" "$HOLD<div style='overflow:hidden;width:800px;height:48px'><div id=a style='left:0;top:0'>Out from under a mask</div></div>" '$("#a").style.transform=`translateY(${t>2&&t<2.4?0:100}px)`'
film "at rest in a tight mask" "0:" "<div style='overflow:hidden;width:800px;height:40px;line-height:40px'><div style='left:0;top:0'>Resting in a mask</div></div>" ""
film "rebuilt on every seek" "0:" "<section></section>" '$("section").innerHTML="<div>Ship it today</div>"'
film "rebuilt and flashed" "0:Ship it today to everyone" "$HOLD<section></section>" '$("section").innerHTML=t>1&&t<1.6?"<div>Ship it today to everyone</div>":""'
film "typing and a counter" "0:" "<div id=a></div><div id=b style='top:200px'></div>" '$("#a").textContent="typed out".slice(0,Math.floor(t*12));$("#b").textContent=Math.floor(Math.min(t,1.5)*4000)+" users"'
film "words split by a line break" "0:Ship it today" "$HOLD<div id=a>Ship it<br>today</div>" '$("#a").style.opacity=t>1&&t<2.2?1:0'
film "stacked SVG lines" "0:Ship it today" "$HOLD<svg width=900 height=300><text id=a font-size=40><tspan x=50 y=150>Ship it</tspan><tspan x=50 y=210>today</tspan></text></svg>" '$("#a").style.opacity=t>1&&t<2.2?1:0'
film "typing sampled just after a space" "0:" "<div id=a></div>" '$("#a").textContent="Ship it now".slice(0,Math.floor(t*10+1e-6))'
film "typed text erased" "0:" "$HOLD<div id=a></div>" '$("#a").textContent="Teams of every size".slice(0,t<2.5?99:Math.max(0,19-Math.floor((t-2.5)*20)))'
film "erased and retyped, then gone" "0:Ship fast" "$HOLD<div id=a></div>" '$("#a").textContent=t<2?"Ship it":t<2.2?"Ship":t<2.5?"Ship fast":""'
film "words leaving one by one" "0:" "$HOLD<div id=a><i>Ship</i> <i>it</i> <i>today</i></div>" '[...$("#a").children].forEach((e,n)=>e.style.transform=`scale(${t>2+n*.2?0:1})`)'
film "a slow drift" "0:Never quite still" "$HOLD<div id=a>Never quite still</div>" '$("#a").style.transform=`translateX(${t*5}px)`'
film "easing to a stop" "0:" "$HOLD<div id=a>Ship it now</div>" '$("#a").style.transform=`translateX(${60*Math.exp(-4*t)}px)`;$("#a").style.opacity=t<2.65?1:0'
film "cut down to one short word" "0:teams" "$HOLD<div id=a></div>" '$("#a").textContent=t<2?"Made for teams":t<2.25?"teams":""'
film "an underscore in a span per letter" "0:" "$HOLD<div id=a><i>a</i><i>_</i><i>b</i></div>" '$("#a").style.opacity=t<.95?1:0'
film "a caption swapped too fast" "0:First caption here" "<div id=a></div>" '$("#a").textContent=t<.25?"First caption here":"Second one"'
film "only a terminal" "2:" "<pre id=a></pre>" 'terminal($("#a"),t,{lines:[{cmd:"npm test"},{out:"ok"}]})'
film "a caption loose beside a terminal" "0:Gone before anyone reads it" "$HOLD<span id=c>Gone before anyone reads it</span><pre id=a></pre>" 'terminal($("#a"),t,{lines:[{cmd:"npm test"},{out:"ok"}]});$("#c").style.opacity=t>1&&t<1.8?1:0'
film "no text" "2:" "" ""
film "not alongside another check" "2:" "$HOLD" "" --check-loop
}

# Each frame shows its own number in binary, and a stand-in ffmpeg keeps the PNGs it is sent.
mkdir "$WORK/bin"
cat > "$WORK/bin/ffmpeg" <<'SH'
#!/bin/sh
[ "$1" = -version ] && exit 0
for out; do :; done
cat > "$out"
SH
chmod +x "$WORK/bin/ffmpeg"
cat > "$WORK/order.html" <<'HTML'
<!doctype html><body style="margin:0"><script>
const bits = [...Array(8)].map((_, i) => { const e = document.createElement('div'); e.style.cssText = `position:absolute;top:0;height:100%;width:40px;left:${i * 40}px`; document.body.append(e); return e; });
window.DURATION = 4.2; window.seek = (t) => bits.forEach((e, i) => { e.style.background = (Math.round(t * 10) >> i) & 1 ? '#fff' : '#000'; });
</script>
HTML
rc=0
out=$(PATH="$WORK/bin:$PATH" node "$SKILL/scripts/render.mjs" "$WORK/order.html" --out "$WORK/order.mp4" --size 320x180 --fps 10 --workers 4 2>&1) || rc=$?
got=$([ "$rc" = 0 ] && node - "$WORK/order.mp4" <<'JS'
const { chromium } = require(process.cwd() + '/node_modules/playwright');
(async () => {
  const all = require('fs').readFileSync(process.argv[2]), sig = Buffer.from('89504e470d0a1a0a', 'hex'), pngs = [];
  for (let a = 0, b; a >= 0 && a < all.length; a = b) { b = all.indexOf(sig, a + 8); pngs.push(all.subarray(a, b < 0 ? undefined : b).toString('base64')); }
  const browser = await chromium.launch(), page = await browser.newPage();
  console.log((await page.evaluate((files) => Promise.all(files.map(async (f) => {
    const img = new Image(); img.src = 'data:image/png;base64,' + f; await img.decode();
    const c = new OffscreenCanvas(320, 180).getContext('2d'); c.drawImage(img, 0, 0);
    return [...Array(8)].reduce((n, _, i) => n + (c.getImageData(i * 40 + 20, 90, 1, 1).data[0] > 127 ? 1 << i : 0), 0);
  })), pngs)).join(' '));
  await browser.close();
})();
JS
) || true
if [ "$got" = "$(seq -s ' ' 0 41 | sed 's/ $//')" ]; then echo "  ok    frames from four browsers in order"; else
  printf '  FAIL  frames from four browsers in order: exit %s, got "%s"\n%s\n' "$rc" "$got" "$out" >&2
  failures=$((failures + 1))
fi

# The first click moves the button 1000px down the page, so the second has to scroll to it.
cat > "$WORK/app.html" <<'HTML'
<!doctype html><body style="margin:0;height:3000px"><button style="position:absolute;left:100px;top:50px;width:80px;height:20px" onclick="this.style.top='1050px';document.body.style.background='#f00'">go</button>
HTML
cat > "$WORK/shots.json" <<JSON
{ "needs": "nothing", "base": "file://$WORK/", "shots": [{ "name": "end", "path": "app.html",
  "steps": [{ "shot": "start" }, { "click": "button" }, { "shot": "clicked" }, { "click": "button" }] }] }
JSON
rc=0
out=$(node "$SKILL/scripts/capture.mjs" "$WORK/shots.json" --out "$WORK/shots" --size 400x300 --dpr 1 2>&1) || rc=$?
clicks=$(printf '%s\n' "$out" | grep '^click')
if [ "$rc" = 0 ] && [ "$(printf '%s\n' "$clicks" | head -1)" = "click button  at 140,60" ] &&
  printf '%s\n' "$clicks" | tail -1 | grep 'scrolled to reach it' >/dev/null &&
  [ -s "$WORK/shots/end.png" ] && [ -s "$WORK/shots/start.png" ] && [ -s "$WORK/shots/clicked.png" ] && ! cmp -s "$WORK/shots/start.png" "$WORK/shots/clicked.png"; then
  echo "  ok    states and clicks from one flow"
else
  printf '  FAIL  states and clicks from one flow: exit %s\n%s\n' "$rc" "$out" >&2
  failures=$((failures + 1))
fi
# Most of this button is off the side, so the click is not at its middle. It writes down where it was.
cat > "$WORK/app.html" <<'HTML'
<!doctype html><body style="height:200px"><button style="position:fixed;left:0;top:50px;width:1000px;height:20px" onclick="document.body.dataset.at=event.clientX+','+event.clientY">go</button>
HTML
sed 's/{ "shot": "clicked" }, { "click": "button" }/{ "waitFor": "[data-at=\\"200,60\\"]" }/' "$WORK/shots.json" > "$WORK/wide.json"
out=$(node "$SKILL/scripts/capture.mjs" "$WORK/wide.json" --out "$WORK/wide" --size 400x300 --dpr 1 2>&1) || true
case $out in
  *"click button  at 200,60"*end.png*) echo "  ok    a click on something partly off the screen" ;;
  *) printf '  FAIL  a click on something partly off the screen\n%s\n' "$out" >&2; failures=$((failures + 1)) ;;
esac
# The click on the outer frame lands in the inner one, which has a border and padding of its own.
cat > "$WORK/app.html" <<'HTML'
<!doctype html><body style="margin:0;height:300px"><iframe style="position:absolute;left:20px;top:30px;width:360px;height:260px;border:0" srcdoc="<body style='margin:0'><iframe style='position:absolute;left:120px;top:60px;width:100px;height:100px;border:5px solid;padding:10px' srcdoc='hello'></iframe>"></iframe>
HTML
sed 's/"steps": .*/"steps": [{ "wait": 300 }, { "click": "iframe" }] }] }/' "$WORK/shots.json" > "$WORK/frame.json"
out=$(node "$SKILL/scripts/capture.mjs" "$WORK/frame.json" --out "$WORK/frame" --size 400x300 --dpr 1 2>&1) || true
case $out in
  *"click iframe  at 200,160"*) echo "  ok    a click inside a frame" ;;
  *) printf '  FAIL  a click inside a frame\n%s\n' "$out" >&2; failures=$((failures + 1)) ;;
esac
rc=0
node "$SKILL/scripts/capture.mjs" <(sed 's/"clicked"/"end"/' "$WORK/shots.json") --out "$WORK/shots" >/dev/null 2>&1 || rc=$?
if [ "$rc" = 2 ]; then echo "  ok    a step that would overwrite another shot"; else
  echo "  FAIL  a step that would overwrite another shot: exit $rc" >&2
  failures=$((failures + 1))
fi

[ "$failures" -eq 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "all passed"

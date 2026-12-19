#!/usr/bin/env bash
# Exercise wtf-ui-design's times.mjs recipe against a fixed clock, its map scripts on a place made up here, then its
# check.mjs against one clean page and copies of it, each broken one way.
#
# Its failure modes are a defect called clean, ordinary design reported until nobody reads it, and
# a page that never loaded reading as a pass. The recipe's is sending someone to a locked door, and the map's is a
# walk where nobody may walk, or a map drawn from half the data.
#
# PLAYWRIGHT_DIR names a directory with playwright and its browsers installed.

set -Eeuo pipefail

SKILL="$(cd "$(dirname "$0")/.." && pwd)/skills/wtf-ui-design"
CHECK="$SKILL/scripts/check.mjs"
cd "${PLAYWRIGHT_DIR:?set PLAYWRIGHT_DIR to a directory with playwright installed}"
WORK="$(mktemp -d)"
server=
trap '[ -z "$server" ] || kill "$server" 2>/dev/null || true; rm -rf "$WORK"' EXIT
failures=0
SR=".sr{position:absolute;width:1px;height:1px;margin:-1px;overflow:hidden;clip:rect(0 0 0 0);white-space:nowrap}"

cat > "$WORK/times.mjs" <<'EOF'
import { pathToFileURL } from 'node:url';
const { openState, nextSession, instant, calendarFile } = await import(pathToFileURL(process.argv[2]));
const all = [['08:00', '18:00']], closures = [{ from: '2026-12-09', to: '2026-12-16' }];
const diner = { zone: 'America/New_York', closures, week: { sun: all, mon: all, tue: all, thu: all, fri: all, sat: all } };
const cafe = { zone: 'America/New_York', week: { mon: [['11:00', '14:00'], ['17:00', '21:30']] } };
const gym = { zone: 'Europe/London', closures: [{ from: '2026-12-25' }], sessions: [{ day: 'sat', start: '11:00' },
  { day: 'mon', start: '18:00' }, { day: 'wed', start: '18:00' }, { day: 'fri', start: '09:00' }] };
let bad = 0;
const is = (label, got, want) => { if (got !== want) { bad++; console.error(`  FAIL ${label}: ${got}, not ${want}`); } };
const hours = (at, want, place = diner) => {
  const s = openState(new Date(at), place);
  is(at, s.open ? `open to ${s.closes}` : s.opens ? `${s.opens.date} ${s.opens.time} +${s.opens.daysAway}${s.closure ? ' closure' : ''}` : 'never', want);
};
hours('2026-12-03T12:59:59Z', '2026-12-03 08:00 +0');
hours('2026-12-03T13:00:00Z', 'open to 18:00');
hours('2026-12-03T22:59:59Z', 'open to 18:00');
hours('2026-12-03T23:00:00Z', '2026-12-04 08:00 +1');
hours('2026-12-01T23:30:00Z', '2026-12-03 08:00 +2'); // Tuesday night, shut on Wednesdays
hours('2026-12-08T23:00:00Z', '2026-12-17 08:00 +9 closure');
hours('2026-12-15T20:00:00Z', '2026-12-17 08:00 +2 closure');
hours('2026-12-17T04:59:59Z', '2026-12-17 08:00 +1'); // the closure's last day is a Wednesday, shut anyway
hours('2026-12-17T05:00:00Z', '2026-12-17 08:00 +0');
hours('2027-03-14T11:59:59Z', '2027-03-14 08:00 +0'); // the clocks went forward that morning
hours('2027-03-14T12:00:00Z', 'open to 18:00');
hours('2026-12-14T20:00:00Z', '2026-12-14 17:00 +0', cafe); // between lunch and dinner
hours('2026-12-15T02:30:00Z', '2026-12-21 11:00 +7', cafe);
hours('2026-12-14T17:00:00Z', 'open to 14:00', { ...cafe, week: { mon: [...cafe.week.mon].reverse() } }); // dinner listed first
hours('2026-12-15T02:30:00Z', '2026-12-21 11:00 +7', { ...cafe, closures: [{ from: '2026-12-16' }] }); // shut that day anyway
hours('2026-12-15T12:00:00Z', 'never', { zone: 'America/New_York', week: {} });
const next = (at, want) => { const s = nextSession(new Date(at), gym); is(at, `${s.date} ${s.start} +${s.daysAway}`, want); };
next('2026-12-14T17:59:59Z', '2026-12-14 18:00 +0');
next('2026-12-14T18:00:00Z', '2026-12-16 18:00 +2');
next('2026-12-20T23:59:59Z', '2026-12-21 18:00 +1');
next('2026-12-24T12:00:00Z', '2026-12-26 11:00 +2'); // not Christmas Day
next('2026-07-13T17:00:00Z', '2026-07-15 18:00 +2'); // 6pm in summer time
is('no sessions', nextSession(new Date(), { zone: 'Europe/London', sessions: [] }), null);
is('summer', instant('2026-07-13', '18:00', 'Europe/London').toISOString(), '2026-07-13T17:00:00.000Z');
is('the day the clocks change', instant('2027-03-14', '08:00', 'America/New_York').toISOString(), '2027-03-14T12:00:00.000Z');
is('the same day further west', instant('2027-03-14', '08:00', 'America/Los_Angeles').toISOString(), '2027-03-14T15:00:00.000Z');
is('a time the clocks skip', instant('2027-03-14', '02:30', 'America/New_York').toISOString(), '2027-03-14T07:30:00.000Z');
is('a time the clocks skip, east of it', instant('2027-03-28', '01:30', 'Europe/London').toISOString(), '2027-03-28T01:30:00.000Z');
const file = calendarFile({ id: 'b', date: '2026-07-13', start: '18:00', minutes: 60, zone: 'Europe/London', title: 'Boxing, beginners',
  place: 'Arch 9; Low Road', notes: 'Ten minutes early – '.repeat(9) + '\nBring trainers' });
for (const line of ['DTSTART:20260713T170000Z', 'DTEND:20260713T180000Z', 'SUMMARY:Boxing\\, beginners', 'LOCATION:Arch 9\\; Low Road']) is(line, file.includes(`${line}\r\n`), true);
const odd = calendarFile({ id: 'b', date: '2026-07-13', start: '18:00', minutes: 60, zone: 'UTC', title: 'a\\b\\,c', place: 'x\rEND:VEVENT\r\ny\nz' });
is('backslashes', odd.includes('SUMMARY:a\\\\b\\\\\\,c\r\n'), true);
is('line breaks cannot start a new field', odd.includes('LOCATION:x\\nEND:VEVENT\\ny\\nz\r\n'), true);
is('longest line', file.split('\r\n').every((l) => Buffer.byteLength(l) <= 75), true);
is('folded text survives', file.replaceAll('\r\n ', '').includes('early – \\nBring trainers'), true);
process.exit(bad ? 1 : 0);
EOF
for zone in UTC Asia/Tokyo America/Los_Angeles; do
  if TZ=$zone node "$WORK/times.mjs" "$SKILL/recipes/times.mjs"; then echo "  ok   times recipe, clock in $zone"
  else echo "  FAIL times recipe, clock in $zone" >&2; failures=$((failures + 1)); fi
done

cat > "$WORK/map.mjs" <<'EOF'
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
const [draw, work] = process.argv.slice(2);
const load = (file) => import(pathToFileURL(join(draw, file)));
const { loadFeatures } = await load('map-data.mjs');
const { canWalk, findWalk } = await load('map-route.mjs');
const { wrap } = await load('paths.mjs');
let bad = 0;
const is = (label, got, want) => { if (got !== want) { bad++; console.error(`  FAIL ${label}: ${got}, not ${want}`); } };

const reply = (data) => { globalThis.fetch = async () => new Response(JSON.stringify(data)); };
const saved = join(work, 'map-data', 'osm-1_2_3_4.json');
reply({ remark: 'runtime error: Query timed out', elements: [] });
is('a half answer', await loadFeatures([1, 2, 3, 4], join(work, 'map-data')).catch((e) => e.message), 'the map server did not finish: runtime error: Query timed out');
is('a half answer is not kept', existsSync(saved), false);
reply({ elements: [{ id: 7 }] });
is('asked again', (await loadFeatures([1, 2, 3, 4], join(work, 'map-data')))[0]?.id, 7);
is('a whole answer is kept', existsSync(saved), true);

// Places are [north, east] in units of 0.001 degrees from 0, 0, about 111 m each.
const way = (highway, nodes, places) => ({ type: 'way', tags: { highway }, nodes, geometry: places.map(([n, e]) => ({ lat: n / 1000, lon: e / 1000 })) });
const walk = (ways, ...stops) => { try { return Math.round(findWalk(ways, stops.map((s) => s.map((v) => v / 1000))).metres); } catch (e) { return e.message; } };
const apart = 'two of the route points are not joined by any path or road on the map';
is('both stops between two points of a path', walk([way('footway', [1, 2], [[0, 0], [0, 10]])], [0, 4], [0, 4.5]), 56);
is('a path that is longer than the road', walk([way('primary', [1, 2], [[0, 0], [0, 10]]), way('path', [1, 3, 2], [[0, 0], [5, 5], [0, 10]])], [0, 0], [0, 10]), 1573);
is('a road that is far shorter', walk([way('primary', [1, 2], [[0, 0], [0, 10]]), way('path', [1, 3, 2], [[0, 0], [20, 5], [0, 10]])], [0, 0], [0, 10]), 1113);
is('a bridge over a path', walk([way('path', [1, 2, 3], [[0, 0], [0, 5], [0, 10]]), way('path', [4, 5, 6], [[-5, 5], [0, 5], [5, 5]])], [0, 0], [5, 5]), apart);
is('nowhere to walk', walk([], [0, 0], [0, 1]), 'there is no path or road to walk on the map');
const many = Array.from({ length: 200000 }, (_, i) => i);
is('more points than fit in one call', walk([way('path', many, many.map((i) => [0, i / 100000]))], [0, 0], [0, 0.0001]), 0);
for (const [tags, want] of [[{ highway: 'footway' }, true], [{ highway: 'footway', foot: 'no' }, false], [{ highway: 'motorway' }, false],
  [{ highway: 'service', access: 'private' }, false], [{ highway: 'service', access: 'private', foot: 'yes' }, true]]) is(JSON.stringify(tags), canWalk(tags), want);
is('rows of a credit', wrap('one two three', 7).join('|'), 'one two|three');

// A map 220 m across, of a wood with a clearing, both drawn the same way round.
const ring = (low, high) => [[low, low], [low, high], [high, high], [high, low], [low, low]].map(([n, e]) => ({ lat: n / 1000, lon: e / 1000 }));
const bbox = [0, 0, 0.002, 0.002];
const wood = { type: 'relation', tags: { natural: 'wood' }, members: [{ role: 'outer', geometry: ring(0.2, 1.8) }, { role: 'inner', geometry: ring(0.8, 1.2) }] };
const peak = (name, ele) => ({ type: 'node', lat: 0.001, lon: 0.001, tags: { natural: 'peak', name, ele } });
mkdirSync(join(work, 'map-data'), { recursive: true });
writeFileSync(join(work, 'map-data', `osm-${bbox.join('_')}.json`), JSON.stringify({ elements: [wood, peak('Bare'), peak('Low', '812 m'), peak('Feet', '2664 ft')] }));
writeFileSync(join(work, 'place.json'), JSON.stringify({ place: 'A wood', bbox, width: 390, peaks: ['Bare', 'Low', 'Feet'].map((name) => ({ name, side: 'left' })) }));
execFileSync('node', [join(draw, 'map.mjs'), join(work, 'place.json'), join(work, 'place.svg')]);
const svg = readFileSync(join(work, 'place.svg'), 'utf8');
is('no number is missing', svg.includes('NaN'), false);
is('a short scale', svg.includes('>50 m</text>'), true);
is('heights that are in metres', [...svg.matchAll(/class="height"[^>]*>([^<]*)/g)].map((m) => m[1]).join(), '812 m');
const loops = svg.match(/fill="#8fa873" d="([^"]*)"/)[1].split('Z').filter(Boolean).map((d) => d.slice(1).split('L').map((p) => p.split(' ').map(Number)));
const clockwise = loops.map((l) => l.reduce((sum, [x, y], i) => sum + x * l[(i + 1) % l.length][1] - l[(i + 1) % l.length][0] * y, 0) > 0);
is('the clearing runs against the wood', clockwise.length === 2 && clockwise[0] !== clockwise[1], true);
process.exit(bad ? 1 : 0);
EOF
if node "$WORK/map.mjs" "$SKILL/scripts/draw" "$WORK"; then echo "  ok   maps"; else echo "  FAIL maps" >&2; failures=$((failures + 1)); fi

# page CSS BODY: the clean page with more CSS and more at the end of its body.
page() {
  cat <<EOF
<!doctype html><html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width"><title>t</title><style>
body{margin:0;font:16px/1.5 sans-serif;color:oklch(0.25 0.02 250);background:#fff}
nav,main{padding:16px}nav a{display:inline-block;padding:8px}
.dark{background:#123;color:#fff;padding:16px}
a:focus-visible,button:focus-visible{outline:3px solid #06c}
.row{display:flex;overflow-x:auto}.row p{flex:0 0 600px}
$1</style></head><body><nav><a href="#a">One</a> <a href="#b">Two</a></nav><main><h1>Title</h1>
<p>Some text with <a href="#c">a link</a> inside it.</p>
<div class="dark"><p>On dark</p><button>Save</button></div>
<div class="row"><p>A row that scrolls</p><p>on its own</p></div></main>$2</body></html>
EOF
}

# check LABEL EXIT PATTERN CSS BODY [ARG...]: PATTERN must be in the output. "nothing found" alone also means nothing was left unchecked.
check() {
  local label=$1 want=$2 pattern=$3 rc=0 out
  page "$4" "$5" > "$WORK/page.html"
  shift 5
  out=$(node "$CHECK" "$WORK/page.html" --out "$WORK/shots" "$@" 2>&1) || rc=$?
  if [ "$rc" = "$want" ] && grep -qF -- "$pattern" <<<"$out" &&
    { [ "$pattern" != "nothing found" ] && [ "$label" != "a clean page" ] || ! grep -q "not checked" <<<"$out"; }; then echo "  ok    $label"; else
    printf '  FAIL  %s\nexit %s: %s\n' "$label" "$rc" "$out" >&2
    failures=$((failures + 1))
  fi
}

check "a clean page" 0 "nothing found, 4 Tab stops" "" ""
[ -s "$WORK/shots/390-01.png" ] && [ -s "$WORK/shots/1440-full.png" ] && [ -s "$WORK/shots/1440-less-motion-01.png" ] || { echo "  FAIL  no screenshots" >&2; failures=$((failures + 1)); }

tall=$(node -p 'require("fs").readFileSync(process.argv[1]).readUInt32BE(20)' "$WORK/shots/1366-01.png")
[ "$tall" = 768 ] || { echo "  FAIL  the small laptop is ${tall}px tall, not 768" >&2; failures=$((failures + 1)); }

check "a page wider than a phone" 1 'sideways; furthest out is div#wide' "" '<div id="wide" style="width:500px">x</div>'
check "a page wider than the window only between widths" 1 'sideways at 880px (by 120)' "@media(min-width:870px) and (max-width:890px){#mid{width:1000px}}" '<div id="mid">x</div>'
check "text out of its box" 1 "spills" ".b{width:60px;border:1px solid;white-space:nowrap}" '<p class="b">much too long for this</p>'
check "pale text" 1 "#999999 on #ffffff is 2.85:1" "" '<p style="color:#999">pale</p>'
check "large text needs less" 0 "nothing found" "" '<p style="color:#888;font-size:24px">large</p>'
check "text faded by its parent" 1 "needs 4.5:1" "" '<div style="opacity:.5"><p>faded</p></div>'
check "text faded with its own background" 1 "#ffffff on #808080" "" '<div style="background:#000;opacity:.5"><p style="color:#fff">faded</p></div>'
check "strong text faded a little with its background" 0 "nothing found" "" '<div style="background:#000;opacity:.9"><p style="color:#fff">fine</p></div>'
check "text in an svg is not a pass" 0 'not checked: contrast of text in an svg: text "Pale"' "" '<svg width="90" height="30"><text y="20" fill="#eee">Pale</text></svg>'
check "a shadow root is not a pass" 0 "not checked: the contents of a shadow root: div#host" "" '<div id="host"></div><script>host.attachShadow({mode:"open"}).innerHTML="<p style=color:#eee>pale</p>"</script>'
check "an oklch colour" 1 "needs 4.5:1" "" '<p style="color:oklch(0.8 0 0)">pale</p>'
check "a tint under text" 1 "#ffffff on #808080" "" '<div style="background:#000"><p style="background:rgba(255,255,255,.502);color:#fff">x</p></div>'
WHITE='url("data:image/svg+xml,%3Csvg xmlns=%22http://www.w3.org/2000/svg%22 width=%2290%22 height=%2290%22>%3Crect width=%2290%22 height=%2290%22 fill=%22%23fff%22/>%3C/svg>")'
check "text that a gradient runs into" 1 "#22292f over a picture or gradient is below 4.5:1 in 1 place, worst in p#g" "" '<p id="g" style="color:#22292f;background:linear-gradient(90deg,#000,#fff)">A line long enough to start in the dark and end in the light, at any width of window</p>'
check "text a gradient suits" 0 "nothing found" "" '<p style="color:#fff;background:linear-gradient(90deg,#000,#345)">fine</p>'
check "white text on a white picture" 1 "100% of the lettering, down to 1.00:1" "" "<div style='background:$WHITE;color:#fff'><p>Lost</p></div>"
check "a shadow that rescues text on a picture" 0 "nothing found" "" "<div style='background:$WHITE;color:#fff;font-size:30px;text-shadow:0 0 2px #000,0 0 2px #000,0 0 3px #000,0 0 3px #000,0 0 4px #000,0 0 4px #000'><p>Found</p></div>"
check "a picture that ignores the pointer" 0 "nothing found" "" \
  '<div style="position:relative"><svg style="position:absolute;inset:0;width:100%;height:100%;pointer-events:none"><rect width="100%" height="100%" fill="#000"/></svg><p style="position:relative;color:#fff">x</p></div>'
DIM='<div style="position:relative"><p style="color:#000;background:linear-gradient(#fff,#eee)">Dim</p><div style="position:absolute;inset:0;background:rgba(255,255,255,.85)"></div></div>'
check "text under a see-through cover is not a pass" 0 'contrast of text that something covers: p "Dim"' "" "$DIM" --widths 390
check "nor under its parent's ::after" 0 'contrast of text that something covers: p "Dim"' ".v{position:relative;background:linear-gradient(#fff,#eee);color:#000}.v::after{content:'';position:absolute;inset:0;background:rgba(255,255,255,.85)}" '<div class="v"><p>Dim</p></div>' --widths 390
check "nor under its own child" 0 'contrast of text that something covers: p "Dim"' "" '<p style="position:relative;color:#000;background:linear-gradient(#fff,#eee)">Dim<span style="position:absolute;inset:0;background:rgba(255,255,255,.85)"></span></p>' --widths 390
check "nor under a cover with words of its own" 0 'contrast of text that something covers: p "Dim"' "" "${DIM/.85)\"><\/div>/.85);text-align:right\">Sold out</div>}" --widths 390
check "a closed pop-up covers nothing" 1 'worst in p "Low"' "" '<p style="color:#999;background:linear-gradient(#777,#888)">Low</p><div style="position:fixed;inset:0;background:rgba(0,0,0,.6);opacity:0;pointer-events:none"></div>' --widths 390
check "nor does a ::before behind the text" 1 'worst in p.h "Low"' ".h{position:relative;z-index:0;color:#999}.h::before{content:'';position:absolute;inset:0;z-index:-1;background:linear-gradient(#777,#888)}" '<div style="background:linear-gradient(#777,#888)"><p class="h">Low</p></div>' --widths 390
check "a link stretched over a card covers nothing" 0 "nothing found" ".v{position:relative;background:linear-gradient(#fff,#eee);color:#000}.v a::after{content:'';position:absolute;inset:0}.v a{color:#000}" '<div class="v"><p>Clear</p><a href="#z">Open</a></div>' --widths 390
check "outlined text is not a fault" 0 'not checked: contrast of outlined text over a picture: p "Edged"' "" '<p style="font-size:60px;color:#fff;-webkit-text-stroke:2px #000;background:linear-gradient(#fff,#eee)">Edged</p>' --widths 390
check "text faded with its gradient is not a pass" 0 'not checked: contrast over a picture, a gradient or another element: p "x"' "" '<div style="opacity:.9;background:linear-gradient(#000,#fff)"><p>x</p></div>' --widths 390
check "more pictures than it looks at is not a pass" 0 "not checked: contrast over a picture, past the first 40 places: p#last" ".far{display:flex;overflow-x:auto}.far p{flex:0 0 400px;color:#fff;background:linear-gradient(#000,#123)}" \
  "<div class='far'>$(for _ in $(seq 40); do printf '<p>x</p>'; done)<p id='last'>x</p></div>" --widths 390
# A scene that stays put for three screens. It eases after the scrollbar, and each caption shows only near its own stop.
SCENE='.tall{height:400vh}.stage{position:sticky;top:0;height:100vh;background:#123;color:#fff;overflow:hidden}.stage p{position:absolute;left:20px;top:40vh;opacity:0}'
scene() {
  printf '%s' '<div class="tall"><div class="stage"><p>First stop</p><p'"$1"'>Second stop</p><p>Third stop</p><p>Last stop</p></div></div><script>
let at=0;const wrap=document.querySelector(".tall"),said=[...document.querySelectorAll(".stage p")];
(function go(){const r=wrap.getBoundingClientRect();at+=(Math.min(1,Math.max(0,-r.top/(r.height-innerHeight)))-at)*.1;
said.forEach((p,i)=>{p.style.opacity=Math.max(0,Math.min(1,2.2-Math.abs(at*3-i)*4))});requestAnimationFrame(go)})()</script>'
}
check "a pale caption in a scene that stays put" 1 "#445566 on #112233" "$SCENE" "$(scene ' style="color:#456"')" --widths 390
check "a scene with captions that can be read" 0 "nothing found" "$SCENE" "$(scene '')" --widths 390
check "a scene is photographed between its stops" 0 "8 screens" "$SCENE" "$(scene '')" --widths 390
check "a pale caption over a picture in a scene" 1 "#445566 over a picture or gradient" "${SCENE/background:#123/background:linear-gradient(#123,#234)}" \
  "<p style='color:#fff;background:linear-gradient(#000,#123)'>Plain</p>$(scene ' style="color:#456"')" --widths 390
check "one pale colour at several stops is one finding" 1 "#445566 on #112233 is 2.10:1, needs 4.5:1, in 4 places" "${SCENE/color:#fff/color:#456}" "$(scene '')" --widths 390
check "a caption out of its box at a later stop" 1 '"Second stop" spills' "$SCENE" "$(scene ' style="width:60px;white-space:nowrap;border:1px solid"')" --widths 390
fading=$(scene ''); fading=${fading/2.2-/1.4-}
check "a caption that is clearest between two photographs" 0 "nothing found" "$SCENE.gap{height:125vh}" "<div class='gap'></div>$fading" --widths 390
check "a caption equally faded in the photographs either side of its best" 0 "nothing found" "$SCENE.tall{position:absolute;top:125vh;left:0;right:0}" "$fading" --widths 390
check "a pale caption in an element that held another" 1 "#cccccc on #ffffff" ".tall{height:400vh}.stage{position:sticky;top:0;height:100vh;background:#fff}" \
  '<div class="tall"><div class="stage"><p id="said">First</p></div></div><script>onscroll=()=>{const n=Math.round(scrollY/innerHeight);said.textContent=["First","Second","Third","Last"][n]??"Last";said.style.color=n===2?"#ccc":"#000"}</script>' --widths 390
check "a pale caption that differs only by its number" 1 "#cccccc on #ffffff" ".tall{height:400vh}.stage{position:sticky;top:0;height:100vh;background:#fff}" \
  '<div class="tall"><div class="stage"><p id="said">Step 0</p></div></div><script>onscroll=()=>{const n=Math.round(scrollY/innerHeight);said.textContent="Step "+n;said.style.color=n===2?"#ccc":"#000"}</script>' --widths 390
check "a scene that is only a picture behind" 0 "8 screens" ".tall{height:400vh}.stage{position:sticky;top:0;height:100vh;background:$WHITE}" '<div class="tall"><div class="stage"></div></div>' --widths 390
moving=$(scene ''); moving=${moving/<p>First/<div class=slide>Wider than its box</div><p>First}
check "text that moves with a scene is reported once" 1 "390px: 1 found" "$SCENE.slide{position:absolute;top:10vh;width:60px;border:1px solid;white-space:nowrap}" \
  "$moving<script>onscroll=()=>{document.querySelector('.slide').style.width=60+scrollY/100+'px'}</script>" --widths 390
check "pale text further down a box that scrolls by itself" 1 "#bbbbbb on #ffffff" ".app{position:fixed;inset:0;overflow:auto;background:#fff}" '<div class="app"><p>Top</p><p style="margin-top:1500px;color:#bbb">Low</p></div>' --widths 390
check "an empty backdrop is not a scene" 0 "4 screens" ".bg{position:fixed;inset:0;z-index:-1;background:#fff}.t{height:2700px}" '<div class="bg"></div><div class="t"></div>' --widths 390
check "nor is a fixed picture behind the page" 0 "4 screens" ".bg{position:fixed;inset:0;z-index:-1;background:$WHITE}.t{height:2700px}" '<div class="bg"></div><div class="t"></div>' --widths 390
check "a scene that comes late, and not at all once the page scrolls" 1 "#445566 on #112233" ".t{height:3000px}" \
  '<div id="s"></div><div class="t"></div><script>let moved=false;onscroll=()=>{moved=true};setTimeout(()=>{if(!moved)s.innerHTML="<p style=\"color:#456;background:#123\">Late</p>"},1200)</script>' --widths 390
check "a page too long to finish is not a pass" 0 "not checked: the page past its first 60 screenshots" "@media(prefers-reduced-motion:no-preference){.t{height:70000px}}" '<div class="t"></div>' --widths 390
check "nor one too long only with less motion" 0 "not checked: the page past its first 60 screenshots" "@media(prefers-reduced-motion:reduce){.t{height:70000px}}" '<div class="t"></div>' --widths 390
check "a crash only with less motion" 1 "error     with less motion asked for: still broken" "" '<script>if(matchMedia("(prefers-reduced-motion: reduce)").matches)throw new Error("still broken")</script>' --widths 390
check "text over something that moves is not a pass" 0 "not checked: contrast over something that moves: p#v" "" \
  '<div style="position:relative;height:60px"><canvas id="c" width="300" height="60" style="position:absolute"></canvas><p id="v" style="position:relative;color:#fff">x</p></div><script>const g=c.getContext("2d");let n=0;setInterval(()=>{g.fillStyle="hsl("+(n+=47)+" 90% 30%)";g.fillRect(0,0,300,60)},9)</script>'
check "movement for someone who asked for less" 1 "asked for less motion: div.m (go)" "@keyframes go{to{translate:40px}}.m{width:9px;height:9px;background:#123;animation:go 1s infinite}" '<div class="m"></div>'
check "movement that stops when asked" 0 "nothing found" "@keyframes go{to{translate:40px}}.m{width:9px;height:9px;background:#123}@media(prefers-reduced-motion:no-preference){.m{animation:go 1s infinite}}" '<div class="m"></div>'
check "text that waits for an animation it does not get" 1 'never appears for someone who asked for less motion: "Come in"' "@keyframes in{to{opacity:1}}.in{opacity:0;animation:in .2s forwards}@media(prefers-reduced-motion:reduce){.in{animation:none}}" '<p class="in">Come in</p>'
check "a slide that only comes round by itself is not a fault" 0 'can still be reached: "Second slide"' "@keyframes on{to{visibility:visible}}.s{visibility:hidden;animation:on .1s forwards}@media(prefers-reduced-motion:reduce){.s{animation:none}}" '<p class="s">Second slide</p>'
check "movement with no animation behind it is not a pass" 0 "not checked: something still changes on screen" "" \
  '<canvas id="c" width="300" height="60"></canvas><script>const g=c.getContext("2d");let n=0;setInterval(()=>{g.fillStyle="hsl("+(n+=47)+" 90% 30%)";g.fillRect(0,0,300,60)},9)</script>' --widths 390
check "a missing image" 1 "did not load: nope.png" "" '<img src="nope.png" alt="a thing">'
check "an exception" 1 "boom" "" '<script>throw new Error("boom")</script>'
check "crowded small targets" 1 "too close to" ".t a{display:inline-block;font-size:10px;line-height:12px}" '<p class="t"><a href="#1">1</a><a href="#2">2</a></p>'
check "a small target with room" 0 "nothing found" ".t a{font-size:10px;line-height:12px;display:inline-block;margin:24px}" '<p class="t"><a href="#1">1</a><a href="#2">2</a></p>'
check "crowded labels of hidden inputs" 1 'input.n "A" is' "label{display:inline-block;font-size:9px;line-height:12px}label:focus-within{outline:3px solid #06c}.n{position:absolute;opacity:0}" '<label><input class="n" type="checkbox">A</label><label><input class="n" type="checkbox">B</label>'
check "focus nobody can see" 1 'button "Go" looks the same with and without focus' "button.x:focus-visible{outline:none}" '<button class="x">Go</button>'
check "focus shown on the label" 0 "nothing found" "label:focus-within{outline:3px solid #06c}input{outline:none;opacity:0}" '<label>Pick <input type="checkbox"></label>'
check "focus shown on the far edge of a big label" 0 "nothing found" ".big{display:block;height:200px;padding:40px;border-bottom:4px solid #fff}.big:focus-within{border-color:#06c}.big input{outline:none}" '<label class="big"><input type="checkbox"> Pick</label>'
check "focus a big label does not show" 1 "looks the same with and without focus" ".big{display:block;height:200px;padding:40px}.big input{outline:none}" '<label class="big"><input type="checkbox"> Pick</label>'
check "text only a screen reader gets" 0 "nothing found" "$SR" '<p class="sr">Words for a <b>screen</b> reader</p><fieldset><legend class="sr">Your tools</legend>One</fieldset><table><thead class="sr"><tr><th>Name</th><th><span>Price</span></th></tr></thead><tr><td>Saw</td><td>4</td></tr></table>'
check "a Tab that never leaves" 0 'focus past button#s "Stay"' "" \
  '<button id="s">Stay</button><script>onkeydown=(e)=>{if(e.key==="Tab"){e.preventDefault();s.focus()}}</script>'
check "a div with a click handler" 1 'div.card "Open" looks clickable' ".card{cursor:pointer}" '<div class="card"><b>Open</b></div>'
check "a button role the keyboard cannot reach" 1 'div.card "Open" looks clickable' ".card{cursor:pointer}" '<div class="card" role="button">Open</div>'
check "a button role it can" 0 "nothing found" ".card{cursor:pointer}.card:focus-visible{outline:3px solid #06c}" '<div class="card" role="button" tabindex="0">Open</div>'
check "only the asked width" 1 "320px: 1 found" "" '<div style="width:350px">x</div>' --widths 320
FOUND='<script>document.head.insertAdjacentHTML("beforeend","<meta name=description content=Tools>")</script>'
check "a page with the search basics" 0 "search: nothing found" "" "$FOUND" --widths 390 --search
check "no description" 1 "search    no description" "" "" --widths 390 --search
check "a page told to stay out of search" 1 "keeps this page out" "" "$FOUND<meta name=robots content='noindex, follow'>" --widths 390 --search
check "a page that only limits its previews" 0 "search: nothing found" "" "$FOUND<meta name=robots content='index, max-image-preview:none'>" --widths 390 --search
check "a link that says nothing" 1 'do not say where they go: "Read more"' "" "$FOUND<p><a href='/x'>Read more</a></p>" --widths 390 --search
check "a picture with no alt" 1 "no alt attribute: data:" "" "$FOUND<img src='data:image/svg+xml,<svg xmlns=%22http://www.w3.org/2000/svg%22 width=%229%22 height=%229%22/>'>" --widths 390 --search
check "broken structured data" 1 "not valid JSON" "" "$FOUND<script type='application/ld+json'>{name:1}</script>" --widths 390 --search
check "words that need JavaScript" 1 "without JavaScript" "" "$FOUND<script>document.body.insertAdjacentHTML('beforeend','<p>'+'word '.repeat(90)+'</p>')</script>" --widths 390 --search
check "words a script adds after the page has loaded" 1 "without JavaScript" "" "$FOUND<script>setTimeout(()=>document.body.insertAdjacentHTML('beforeend','<p>'+'word '.repeat(90)+'</p>'),700)</script>" --widths 390 --search
check "search is only checked when asked" 0 "nothing found" "" "" --widths 390
for b in webkit firefox; do
  check "a clean page in $b" 0 "nothing found, 4 Tab stops" "" "" --browser "$b"
  check "focus nobody can see in $b" 1 'button "Go" looks the same' "button.x:focus-visible{outline:none}" '<button class="x">Go</button>' --browser "$b"
  check "a page wider than a phone in $b" 1 'sideways; furthest out is div#wide' "" '<div id="wide" style="width:500px">x</div>' --browser "$b"
done
check "the dark theme" 1 "#333333 on #000000" "@media(prefers-color-scheme:dark){body{background:#000;color:#333}}" "" --dark

page "" "" | sed 's/<meta name="viewport"[^>]*>//' > "$WORK/page.html"
rc=0; out=$(node "$CHECK" "$WORK/page.html" --out "$WORK/shots" 2>&1) || rc=$?
if [ "$rc" = 1 ] && grep -q "no viewport meta tag" <<<"$out"; then echo "  ok    no viewport tag"; else
  printf '  FAIL  no viewport tag\nexit %s: %s\n' "$rc" "$out" >&2; failures=$((failures + 1)); fi

# Anything that stops the check is exit 2 and says so, never a pass.
for target in "file://$WORK/none.html" "http://127.0.0.1:9/"; do
  rc=0; out=$(node "$CHECK" "$target" --out "$WORK/shots" 2>&1) || rc=$?
  if [ "$rc" = 2 ] && grep -q "nothing was checked" <<<"$out"; then echo "  ok    no page at ${target%%:*}:"; else
    printf '  FAIL  no page at %s\nexit %s: %s\n' "$target" "$rc" "$out" >&2; failures=$((failures + 1)); fi
done

# /missing is a tidy 404, /busy answers 503 from its fourth load on and /once from its second, /slow has a picture that never comes.
page "" "$FOUND" > "$WORK/clean.html"
page "" '<img src="/never.png" alt="" loading="lazy" width="50" height="50">' > "$WORK/slow.html"
cat > "$WORK/serve.mjs" <<'EOF'
import { readFileSync } from 'node:fs';
import { createServer } from 'node:http';
const [clean, slow] = process.argv.slice(2).map((file) => readFileSync(file));
let loads = 0, again = 0;
createServer(({ url }, reply) => {
  if (url === '/never.png') return;
  const status = url === '/missing' ? 404 : (url === '/busy' && ++loads > 3) || (url === '/once' && ++again > 1) ? 503 : 200;
  const robots = { '/hidden': 'googlebot: nofollow, noindex', '/previews': 'max-image-preview:none' }[url];
  reply.writeHead(status, { 'content-type': 'text/html', ...(robots && { 'x-robots-tag': robots }) }).end(url === '/slow' ? slow : clean);
}).listen(0, '127.0.0.1', function () { console.log(this.address().port); });
EOF
node "$WORK/serve.mjs" "$WORK/clean.html" "$WORK/slow.html" > "$WORK/port" &
server=$!
disown   # or bash reports its end
for _ in $(seq 50); do [ -s "$WORK/port" ] && break; sleep 0.1; done
# served LABEL EXIT PATTERN PATH [ARG...]
served() {
  local label=$1 want=$2 pattern=$3 path=$4 rc=0 out
  shift 4
  out=$(node "$CHECK" "http://127.0.0.1:$(cat "$WORK/port")$path" --out "$WORK/shots" "$@" 2>&1) || rc=$?
  if [ "$rc" = "$want" ] && grep -qF -- "$pattern" <<<"$out"; then echo "  ok    $label"; else
    printf '  FAIL  %s\nexit %s: %s\n' "$label" "$rc" "$out" >&2; failures=$((failures + 1)); fi
}
served "a page that is not there" 2 "answered 404" /missing --widths 390
served "a server that gives up half way" 2 "answered 503" /busy
served "what was found before the second load fails is kept" 2 "390px: nothing found" /once --widths 390
served "a picture still loading is not a pass" 0 "not checked: an image that was still loading: /never.png" /slow --widths 390
served "a header that keeps the page out of search" 1 "X-Robots-Tag header" /hidden --widths 390 --search
served "a header that only limits previews" 0 "search: nothing found" /previews --widths 390 --search

rc=0; node "$CHECK" "$WORK/page.html" --browser opera >/dev/null 2>&1 || rc=$?
if [ "$rc" = 64 ]; then echo "  ok    an unknown browser"; else echo "  FAIL  an unknown browser: exit $rc" >&2; failures=$((failures + 1)); fi

[ "$failures" = 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "ui-design smoke: all passed"

#!/usr/bin/env bash
# Exercise wtf-explainer: the lint against copies of its template scene, each broken one way, then
# the template itself through wtf-demo-video's renderer in a real browser.
#
# Its failure modes are a defect the lint calls clean, a film that opens on an empty frame, and a
# frame that depends on which frame was painted before it.
#
# PLAYWRIGHT_DIR names a directory with playwright and its Chromium installed.

set -Eeuo pipefail

SKILLS="$(cd "$(dirname "$0")/.." && pwd)/skills"
SKILL="$SKILLS/wtf-explainer"
cd "${PLAYWRIGHT_DIR:?set PLAYWRIGHT_DIR to a directory with playwright installed}"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
cp "$SKILL"/assets/* "$WORK/"
failures=0

report() { # LABEL OK DETAIL
  if [ "$2" = 1 ]; then echo "  ok    $1"; else
    printf '  FAIL  %s\n%s\n' "$1" "$3" >&2
    failures=$((failures + 1))
  fi
}

# lint LABEL EXIT PATTERN SCRIPT: SCRIPT edits the template scene, s, and PATTERN must be in the output.
lint() {
  local rc=0 out ok=0
  node -e 'const fs=require("fs");globalThis.window={};require(process.argv[1]);const s=window.SCENE;eval(process.argv[2]);
    fs.writeFileSync(process.argv[3],"window.SCENE = "+JSON.stringify(s)+";\n")' "$WORK/scene.js" "$4" "$WORK/broken.js"
  out=$(node "$SKILL/scripts/check.mjs" "$WORK/broken.js" 2>&1) || rc=$?
  if [ "$rc" = "$2" ] && grep -qF -- "$3" <<<"$out"; then ok=1; fi
  report "$1" "$ok" "exit $rc: $out"
}
lint "the template is clean" 0 "tall: 4 steps, 23.0s, clean" ""
lint "no portrait layout" 0 "wide: 4 steps" "delete s.tall"
lint "an unknown id" 1 'unknown part or line "nope"' "s.steps[0].draw.push('nope')"
lint "a line through a part" 1 'line "i1" cuts through part "x"' "s.parts.push({id:'x',kind:'box',at:[195,105],size:[30,30],source:'x'})"
lint "a defect only in portrait" 1 'part "b1" overlaps part "b2"' "s.tall.parts.b2.at=s.tall.parts.b1.at"
lint "a ring through a note" 1 'the glow ring on "enc" runs through note "fast"' "s.steps[3].then.note={at:'enc.e',text:'fast',dx:1}"
lint "labels too small to read" 1 "in a README column" "s.size=[1200,700]"
lint "a part with no source" 1 'part "b1" has no "source"' "delete s.parts[1].source"
lint "a number with no source" 1 "step 4 states a number" "s.steps[3].say='Done in 24 seconds.';delete s.steps[3].source"
lint "a number only in a nested note" 1 "step 4 states a number" "s.steps[3].say='Done.';delete s.steps[3].source;s.steps[3].run[0].arrive={note:{at:[320,10],text:'24 s'}}"
lint "a numeral is not a number" 0 "clean" "s.steps[0].say='A film (1) is a page.'"
lint "a hold too short to read" 1 "to read" "s.steps[1].hold=0;s.steps[1].run=[]"
# A change that lands as the film ends still has to finish.
settled=$(cd "$SKILL" && node -e '
  const B = require("./assets/blueprint.js"), { forFrame } = require("./assets/film.js");
  const spec = forFrame({ colors: {}, size: [300, 200],
    parts: [{ id: "a", kind: "dot", at: [50, 100] }, { id: "b", kind: "drawer", at: [200, 100], slots: 3 }], lines: [{ id: "l", from: "a", to: "b" }],
    steps: [{ say: "x", hold: 0, run: [{ on: "l", dur: 2, arrive: { set: { b: { fill: 1 } } } }] }] }, false);
  const tl = B.compile(spec, B.layout(spec));
  console.log(tl.total - tl.sets.b[0].a >= 0.45 - 1e-9 ? 1 : 0);')
report "the last change finishes" "$settled" "the film ends before the last state change does"
lint "a caption too long" 1 "wraps to 3 rows and 2 fit" "s.steps[0].say='word '.repeat(24).trim()"
lint "a caption too long only in portrait" 1 "wraps to 4 rows and 3 fit" "s.steps[0].say='word '.repeat(19).trim();"
lint "a caption with no spaces" 1 "rows and 2 fit" "s.steps[0].say='x'.repeat(200)"
lint "a caption in wide characters" 1 "wraps to 3 rows and 2 fit" "s.steps[0].say='図'.repeat(80)"
lint "a title too long" 1 "the title wraps to" "s.title='word '.repeat(24).trim()"
lint "a line through a label" 1 'runs through label of "film"' "s.parts[0].labelAt='e';s.lines[0].from='film.e'"
lint "text on a zone's border" 1 'sits on the border of zone "z"' "s.parts.push({id:'z',kind:'zone',at:[70,139],size:[130,78]});s.steps[0].draw.push('z')"
lint "a gate that swings into a part" 1 'gate "g" swings into' "s.parts.push({id:'g',kind:'gate',at:[440,190],open:1,source:'x'},{id:'y',kind:'box',at:[455,140],size:[30,20],source:'x'})"
lint "a badge over a part" 1 'badge on "enc" overlaps part "y"' "s.parts.push({id:'y',kind:'box',at:[600,90],size:[30,20],source:'x'})"
lint "a part off the sheet" 1 'part "enc" runs off the sheet' "s.parts[5].at=[630,140]"
lint "a label off the sheet" 1 'label of "film" runs off the sheet' "s.parts[0].labelAt='w'"
lint "a line label off the sheet" 1 'the label of line "q" runs off the sheet' "s.lines.push({id:'q',from:[200,6],to:[270,6],label:'hi'});s.steps[0].draw.push('q')"
lint "a note where a part comes later" 0 "wide: 4 steps" "s.steps[0].note={at:[320,245],text:'hello'};delete s.tall"
lint "a note on a part" 1 'note "hello" overlaps part "b4"' "s.steps[2].note={at:[320,245],text:'hello'}"
lint "a swapped text too wide" 1 'of "b1" is wider than the part' "s.steps[3].then.set={b1:{text:'a very long status text'}}"
lint "a swapped text through a line" 1 'runs through text "a much longer file name" of "film"' "s.parts[0].labelAt='e';s.parts[0].label='';s.lines[0].from='film.e';s.steps[0].set={film:{text:'a much longer file name'}}"
lint "an override for no part" 1 'tall.lines: unknown id "i11"' "s.tall.lines.i11=s.tall.lines.i1;delete s.tall.lines.i1"
lint "an unknown key under tall" 1 'tall: unknown key "line"' "s.tall.line={}"
lint "a number in a line label" 1 'line "i1" states a number' "s.lines[0].label='200 ms'"
lint "a number in a free label" 1 'label "q" states a number' "s.parts.push({id:'q',kind:'label',at:[200,15],label:'200 ms'});s.steps[0].draw.push('q');delete s.tall"
lint "a sourced number in a free label" 0 "clean" "s.parts.push({id:'q',kind:'label',at:[200,15],label:'200 ms',source:'x'});s.steps[0].draw.push('q');delete s.tall"
lint "a number in a swapped text" 1 "step 1 states a number" "s.steps[0].set={enc:{text:'99%'}}"
lint "a camera move" 1 '"view" is not used here' "s.steps[0].view='all'"
lint "a chip nobody can read" 1 "colors.fail on bg" "s.colors.fail='#ff9a9a';s.steps[1].run[0].color='fail'"
lint "a pale colour no chip uses" 0 "clean" "s.colors.fail='#ff9a9a'"
lint "an unknown colour" 1 'unknown colour "background"' "s.colors.background='#ffffff'"
lint "a paper" 1 '"paper" is not used here' "s.paper='white'"
lint "a span of one number" 1 'step 2 run 1: "span" must be two numbers' "s.steps[1].run[0].span=[0.5]"
lint "a state that is not a number" 1 'part "enc": "down" is "80%"' "s.steps[3].then.set={enc:{down:'80%'}}"
lint "a state out of range" 1 'part "enc": "down" is 80' "s.steps[3].then.set={enc:{down:80}}"
lint "a starting state that is not a number" 1 'part "film": "lines" is "8"' "s.parts[0].lines='8'"
lint "a state in range" 0 "clean" "s.steps[3].then.set={enc:{down:1}}"
lint "a chip with no text" 1 'step 2 run 1: a chip needs "text"' "delete s.steps[1].run[0].text"
lint "a chip too long" 1 "40 characters wide; 13 fit" "s.steps[1].run[0].text='x'.repeat(40)"
lint "an unknown run colour" 1 'unknown color "red"' "s.steps[1].run[0].color='red'"
lint "an unknown run item" 1 'unknown item "pakcet"' "s.steps[1].run[0].item='pakcet'"
lint "a number only in portrait" 1 'line "i1" states a number' "s.tall.lines.i1.label='200 ms'"
lint "a caption per language" 1 "step 4: captions, notes and labels are plain strings" "s.steps.forEach((x)=>x.say={en:x.say})"
lint "no title" 1 'no "title"' "delete s.title"
lint "an empty title" 1 'no "title"' "s.title=' '"
lint "a label in wide characters" 1 'label of "q" is wider than the part' "s.parts.push({id:'q',kind:'box',at:[440,20],size:[96,30],label:'図'.repeat(12),source:'x'});s.steps[0].draw.push('q');delete s.tall"
lint "a line off the sheet" 1 'line "i2" runs off the sheet' "s.lines[1].via=[[200,-60]];delete s.tall"
lint "two notes in one place" 1 'note "second" overlaps note "first"' "s.steps[0].note=[{at:[400,14],text:'first'},{at:[400,14],text:'second'}];delete s.tall"
lint "notes in one place, a step apart" 0 "clean" "s.steps[0].note={at:[400,14],text:'first'};s.steps[1].note={at:[400,14],text:'second'};delete s.tall"
lint "a badge nobody can see" 1 "colors.fail on bg" "s.colors.fail='#ffffff';s.steps[3].then={fail:['enc']}"
lint "a font the browser would drop" 1 '"font" is not a list' "s.font='3270 Nerd Font, monospace'"
lint "a quoted font" 0 "clean" "s.font='\\'3270 Nerd Font\\', ui-monospace, monospace'"
lint "a blank source" 1 'part "b1" has no "source"' "s.parts[1].source=' '"
lint "parts in one place, never together" 0 "clean" "s.parts.push({id:'x1',kind:'box',at:[440,20],size:[40,20],source:'x'},{id:'x2',kind:'box',at:[440,20],size:[40,20],source:'x'});s.steps[0].draw.push('x1');s.steps[1].erase=['x1'];s.steps[2].draw.push('x2');delete s.tall"
lint "parts in one place, together" 1 'part "x1" overlaps part "x2"' "s.parts.push({id:'x1',kind:'box',at:[440,20],size:[40,20],source:'x'},{id:'x2',kind:'box',at:[440,20],size:[40,20],source:'x'});s.steps[0].draw.push('x1','x2');delete s.tall"
lint "a blueprint" 0 "clean" "s.blueprint=true"
lint "a blueprint that is not a switch" 1 '"blueprint" is true or false' "s.blueprint='blue'"
lint "no size" 2 "two positive numbers" "delete s.size"
lint "an accent nobody can read" 1 "colors.accent on bg" "s.colors.accent='#f2b84b'"
lint "a colour the engine would drop" 1 "colors.accent must be" "s.colors.accent='oklch(80% 0.1 75)'"
lint "no colours" 2 "cannot read" "delete s.colors"

rc=0
{ printf 'require("fs").writeFileSync("%s", "");\n' "$WORK/ran"; cat "$WORK/scene.js"; } > "$WORK/broken.js"
out=$(node "$SKILL/scripts/check.mjs" "$WORK/broken.js" 2>&1) || rc=$?
report "a scene is never run" "$([ "$rc" = 2 ] && [ ! -e "$WORK/ran" ] && echo 1 || echo 0)" "exit $rc: $out"

rc=0
sed 's/^window.SCENE = //' "$WORK/scene.js" > "$WORK/bare.js"
out=$(node "$SKILL/scripts/check.mjs" "$WORK/bare.js" 2>&1) || rc=$?
report "a scene the page could not load" "$([ "$rc" = 2 ] && echo 1 || echo 0)" "exit $rc: $out"

stills() { node "$SKILLS/wtf-demo-video/scripts/render.mjs" "$WORK/$1" --stills "$WORK/$2" --at "$3" --size "$4" 2>&1; }
# same A B: no pixel further apart than render.mjs itself puts down to compositing noise.
same() { node - "$1" "$2" <<'JS'
const { chromium } = require(process.cwd() + '/node_modules/playwright');
const fs = require('fs');
(async () => {
  const browser = await chromium.launch(), page = await browser.newPage();
  const max = await page.evaluate(async (files) => {
    const [a, b] = await Promise.all(files.map(async (f) => {
      const img = new Image(); img.src = 'data:image/png;base64,' + f; await img.decode();
      const c = new OffscreenCanvas(img.width, img.height).getContext('2d'); c.drawImage(img, 0, 0);
      return c.getImageData(0, 0, img.width, img.height).data;
    }));
    let m = 0; for (let i = 0; i < a.length; i++) m = Math.max(m, Math.abs(a[i] - b[i]));
    return m;
  }, process.argv.slice(2).map((f) => fs.readFileSync(f).toString('base64')));
  await browser.close();
  process.exit(max <= 8 ? 0 : 1);
})();
JS
}
for size in 1280x720 720x1280; do
  ok=1
  out=$(stills index.html "a$size" 1,10,17,22 "$size" && stills index.html "b$size" 22,17,10,1 "$size") || ok=0
  [ "$ok" = 0 ] || for t in 1.00 10.00 17.00 22.00; do same "$WORK/a$size/at-$t.png" "$WORK/b$size/at-$t.png" || ok=0; done
  report "same frames in any order at $size" "$ok" "$out"
done

# The drawing alone, below the caption: what the film opens on is what it ends on.
sed 's#</style>#\#stage > div:first-child { visibility: hidden }</style>#' "$WORK/index.html" > "$WORK/bare.html"
rendered=1
out=$(stills bare.html c 0,12,22.9 1280x720) || rendered=0
report "the drawing renders alone" "$rendered" "$out"
if [ "$rendered" = 1 ]; then
  report "opens on the finished drawing" "$(same "$WORK/c/at-0.00.png" "$WORK/c/at-22.90.png" && echo 1 || echo 0)" "the first and last frames differ"
  report "and not on a half-built one" "$(same "$WORK/c/at-0.00.png" "$WORK/c/at-12.00.png" && echo 0 || echo 1)" "the first frame matches one at 12s"
fi

# The film draws the grid and border itself, and they must not bring back an order between frames.
sed 's/^window.SCENE = {/&"blueprint": true,/' "$WORK/scene.js" > "$WORK/blueprint-scene.js"
sed 's/"scene.js"/"blueprint-scene.js"/' "$WORK/index.html" > "$WORK/blueprint.html"
ok=1
out=$(stills blueprint.html e 1,10 1280x720 && stills blueprint.html f 10,1 1280x720) || ok=0
[ "$ok" = 0 ] || for t in 1.00 10.00; do same "$WORK/e/at-$t.png" "$WORK/f/at-$t.png" || ok=0; done
[ "$ok" = 0 ] || ! same "$WORK/e/at-10.00.png" "$WORK/a1280x720/at-10.00.png" || ok=0
report "a blueprint draws its sheet, in any order" "$ok" "$out"

# Inside a demo film: mounted while hidden it would stay blank, so it has to say so.
sed 's#<div id="stage">#<div id="stage" style="display:none">#' "$WORK/index.html" > "$WORK/hidden.html"
rc=0
out=$(stills hidden.html d 1 1280x720) || rc=$?
report "mounted while hidden" "$([ "$rc" = 1 ] && [[ $out == *"has no size"* ]] && echo 1 || echo 0)" "exit $rc: $out"

[ "$failures" -eq 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "all passed"

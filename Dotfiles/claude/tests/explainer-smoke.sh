#!/usr/bin/env bash
# Exercise wtf-explainer: the lint against a broken copy of its template scene per rule, then the
# template itself through wtf-demo-video's renderer in a real browser.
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
lint "a caption too long" 1 "keep it under 100" "s.steps[0].say='word '.repeat(24)"
lint "an accent nobody can read" 1 "colors.accent on bg" "s.colors.accent='#f2b84b'"
lint "a colour the engine would drop" 1 "colors.accent must be" "s.colors.accent='oklch(80% 0.1 75)'"
lint "no colours" 2 "cannot read" "delete s.colors"

rc=0
printf 'window.SCENE = { "title": String(1) };' > "$WORK/broken.js"
out=$(node "$SKILL/scripts/check.mjs" "$WORK/broken.js" 2>&1) || rc=$?
report "a scene is never run" "$([ "$rc" = 2 ] && echo 1 || echo 0)" "exit $rc: $out"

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
  out=$(stills index.html "a$size" 1,10,17,22 "$size"; stills index.html "b$size" 22,17,10,1 "$size")
  ok=1
  for t in 1.00 10.00 17.00 22.00; do same "$WORK/a$size/at-$t.png" "$WORK/b$size/at-$t.png" || ok=0; done
  report "same frames in any order at $size" "$ok" "$out"
done

# The drawing alone, below the caption: what the film opens on is what it ends on.
sed 's#</style>#\#stage > div:first-child { visibility: hidden }</style>#' "$WORK/index.html" > "$WORK/bare.html"
out=$(stills bare.html c 0,12,22.9 1280x720)
report "opens on the finished drawing" "$(same "$WORK/c/at-0.00.png" "$WORK/c/at-22.90.png" && echo 1 || echo 0)" "$out"
report "and not on a half-built one" "$(same "$WORK/c/at-0.00.png" "$WORK/c/at-12.00.png" && echo 0 || echo 1)" "$out"

[ "$failures" -eq 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "all passed"

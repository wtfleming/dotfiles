#!/usr/bin/env bash
# Exercise wtf-procgen: the kit's claims as numbers, the lookup table against the kit, then both
# starters and broken copies of them through check.mjs in a real browser.
#
# Its failure modes are a scene called good that breaks on another seed or in another frame order,
# feet that slide, and a table that sends Claude to a function that is not there.
#
# PLAYWRIGHT_DIR names a directory with playwright and its Chromium installed.

# shellcheck disable=SC2016  # the ${} in single quotes are JavaScript's
set -Eeuo pipefail

TESTS="$(cd "$(dirname "$0")" && pwd)"
SKILL="$(dirname "$TESTS")/skills/wtf-procgen"
cd "${PLAYWRIGHT_DIR:?set PLAYWRIGHT_DIR to a directory with playwright installed}"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
failures=0

report() { # LABEL OK DETAIL
  if [ "$2" = 1 ]; then echo "  ok    $1"; else
    printf '  FAIL  %s\n%s\n' "$1" "$3" >&2
    failures=$((failures + 1))
  fi
}

cat > "$WORK/load.cjs" <<'JS'
const { readFileSync } = require("fs");
module.exports = (skill, files) => { for (const f of files) (0, eval)(readFileSync(`${skill}/assets/${f}.js`, "utf8")); return globalThis.KIT; };
JS

# kit LABEL CODE: CODE returns a problem, or nothing. K is the kit and deer() the valley's deer.
kit() {
  local rc=0 out
  out=$(node -e '
    const K = require(process.argv[1])(process.argv[2], ["kit/core", "kit/pixels", "kit/world", "kit/life", "kit/canvas", "valley/deer"]);
    const deer = () => makeDeer(), doc = (f) => require("fs").readFileSync(`${process.argv[2]}/${f}`, "utf8");
    const bad = new Function("K", "deer", "doc", process.argv[3])(K, deer, doc);
    if (bad) console.log(bad);' "$WORK/load.cjs" "$SKILL" "$2" 2>&1) || rc=$?
  report "$1" "$([ "$rc" = 0 ] && [ -z "$out" ] && echo 1 || echo 0)" "exit $rc: $out"
}

kit "a foot on the ground does not slide" '
  for (const gait of ["walk", "trot", "pace", "bound", "stride", "run"]) {
    const { duty } = K.gaitTiming(gait), turn = K.strideRate(3, duty);
    for (let d = 0, was; d < 40; d += 0.01) {
      const f = K.footStep(d * turn, 3, 1, duty), x = d + f.x;
      if (f.y === 0 && was !== undefined && Math.abs(x - was) > 1e-9) return `${gait}: moved ${x - was}`;
      was = f.y === 0 ? x : undefined;
    }
  }'
kit "a walk never lifts both feet of a pair" '
  const { duty, legs } = K.gaitTiming("walk");
  for (let p = 0; p < 6.28; p += 0.001) for (const l of legs)
    if (K.footStep(p + l.near, 1, 1, duty).y > 0 && K.footStep(p + l.far, 1, 1, duty).y > 0) return `both up at ${p}`;'
kit "a drawn hoof stays put on uneven ground" '
  const D = deer(), turf = { freq: 1.5, seed: 400, base: 0.83, height: 0.085, rough: 0.28 }, ground = (x) => K.hillLine(x, turf, 1280, 720), U = 7.4;
  const d = D.individual(new K.SeededRandom(1)), { duty, legs } = K.gaitTiming("walk"), was = [];
  for (let f = 0; f < 1500; f++) {
    const x = f, y = ground(x), hooves = D.pose(d, x / U, (u) => (y - ground(x + u * U)) / U, 0).filter((p) => p.tone === "hoof" && p.s === "cap");
    const offsets = ["far", "near"].flatMap((side) => legs.map((l) => l[side]));
    for (let i = 0; i < 4; i++) {
      const down = K.footStep((x / U) * d.turn + offsets[i], d.stride, 1, duty).y === 0, at = x + hooves[i].x1 * d.g.size * U;
      if (down && was[i] !== undefined && Math.abs(at - was[i]) > 1e-6) return `hoof ${i} slid ${at - was[i]} px at frame ${f}`;
      was[i] = down ? at : undefined;
    }
  }'
kit "levelCut floods the share asked for" '
  const h = Array.from({ length: 16384 }, (_, i) => K.fractalNoise((i % 128) / 30, (i >> 7) / 30, 4));
  for (const share of [0.1, 0.3, 0.7]) { const cut = K.levelCut(h, share), got = h.filter((v) => v < cut).length / h.length; if (Math.abs(got - share) > 0.01) return `asked ${share}, got ${got}`; }'
kit "random numbers by index show no repeat" '
  const n = 256, v = Float64Array.from({ length: n * n }, (_, i) => K.indexRandom(i, 5) - 0.5);
  for (let dy = 0; dy <= 12; dy++) for (let dx = dy ? -12 : 1; dx <= 12; dx++) {
    let s = 0, e = 0;
    for (let y = 0; y + dy < n; y++) for (let x = Math.max(0, -dx); x < n - Math.max(0, dx); x++, e++) s += v[y * n + x] * v[(y + dy) * n + x + dx];
    if (Math.abs((s / e) * 12) > 0.03) return `correlation ${(s / e) * 12} at ${dx},${dy}`;
  }'
kit "scattered points keep their distance" '
  const p = K.poissonPoints(200, 100, 6, new K.SeededRandom(3));
  if (p.length < 250) return `only ${p.length} points`;
  for (let i = 0; i < p.length; i++) for (let j = 0; j < i; j++) if (Math.hypot(p[i][0] - p[j][0], p[i][1] - p[j][1]) < 6) return `two are too near`;'
kit "a sprite with its anchor between pixels is drawn" '
  const s = { ...K.buffer(3, 1), ax: 1.5, ay: 0.5 }; s.px.set([1, 2, 3]);
  for (const flip of [false, true]) {
    const r = K.buffer(9, 9); K.blitSprite(r, s, 4, 4, { flip });
    const got = [...r.px].filter((c) => c).join("");
    if (got !== (flip ? "321" : "123")) return `flip ${flip} drew "${got}"`;
  }'
kit "a shadow leaves empty pixels empty, and a crown leaves other drawing alone" '
  const r = K.buffer(40, 40), near = K.packRgb(1, 0, 0);
  K.shadeEllipse(r, 9, 9, 5, 5); if (r.px.some((c) => c)) return "the shadow drew on nothing";
  r.px[0] = near; K.leafCrown(r, new K.SeededRandom(1), 25, 25, 8, 8, [near + 9, near + 10, near + 11, near + 12]);
  return r.px[0] === near ? "" : "a far pixel was painted";'
kit "two very long number seeds differ" '
  return K.seedOf("9007199254740992") !== K.seedOf("9007199254740993") && K.seedOf("9".repeat(400)) < 1e6 && K.seedOf("42") === 42 ? "" : "they do not";'
kit "a spine keeps its length and bends no further than asked" '
  let p = Array.from({ length: 12 }, (_, i) => [-i * 5, 0]);
  for (let f = 1; f < 300; f++) {
    p = K.followSpine(p, [Math.sin(f / 9) * 40, Math.cos(f / 7) * 40], 5, 0.4);
    for (let i = 1; i < p.length; i++) {
      const at = (k) => Math.atan2(p[k][1] - p[k - 1][1], p[k][0] - p[k - 1][0]);
      if (Math.abs(Math.hypot(p[i][0] - p[i - 1][0], p[i][1] - p[i - 1][1]) - 5) > 1e-9) return `length, frame ${f}`;
      if (i > 1 && Math.abs(K.angleDiff(at(i - 1), at(i))) > 0.4 + 1e-9) return `bend, frame ${f}`;
    }
  }'
kit "a foot seen from above waits, then steps to its place" '
  let f = { x: 0, y: 0, t: 1 };
  f = K.plantedFoot(f, [2.9, 0], 6, { dt: 0.05 }); if (f.x || f.t !== 1) return "moved too soon";
  f = K.plantedFoot(f, [9, 0], 6, { dt: 0.05, mayStep: false }); if (f.x) return "moved when told not to";
  for (let i = 0; i < 9; i++) f = K.plantedFoot(f, [3.1, 0], 6, { dt: 0.05 });
  return f.x === 3.1 && f.z === 0 ? "" : `ended at ${f.x}`;'
kit "a walker keeps to the tiles it may enter" '
  const free = (x, y) => x >= 0 && y >= 0 && x < 6 && y < 6 && (x + y * 3) % 5 !== 4, random = new K.SeededRandom(2), seen = new Set();
  let a = { x: 0.5, y: 0.5, tx: 0.5, ty: 0.5 };
  for (let i = 0; i < 5000; i++) {
    a = K.gridWalk(a, 0.1, { speed: 3, random, canStep: (x, y, i, j) => free(i, j) });
    const x = Math.floor(a.x), y = Math.floor(a.y);
    if (!free(x, y)) return `stood on ${x},${y}`;
    seen.add(x + "," + y);
  }
  return seen.size > 3 ? "" : "it hardly moved";'
kit "a straightened path has fewer corners and crosses nothing" '
  const free = (x, y) => !(x > 3 && x < 7 && y < 8), clear = (a, b) => K.segmentClear(...a, ...b, 0.1, free);
  const path = [...Array(10).keys()].map((y) => [1, y]).concat([...Array(8).keys()].map((i) => [i + 2, 9]), [...Array(9).keys()].map((i) => [9, 8 - i]));
  const out = K.straightenPath(path, clear);
  if (out.length >= path.length / 2) return `${out.length} corners left`;
  for (let i = 1; i < out.length; i++) if (!clear(out[i - 1], out[i])) return `crosses at corner ${i}`;'
kit "a polygon fills its square and nothing else" '
  const r = K.buffer(9, 9); K.fillPolygon(r, [[1.5, 1.5], [5.5, 1.5], [5.5, 5.5], [1.5, 5.5]], 1);
  for (let y = 0; y < 9; y++) for (let x = 0; x < 9; x++) if (!!r.px[y * 9 + x] !== (x > 1 && x < 6 && y > 1 && y < 6)) return `wrong at ${x},${y}`;'
kit "replay gives one state for a time, whatever was asked before" '
  const at = K.replay(0.1, () => ({ r: new K.SeededRandom(1), x: 0 }), (s) => (s.x += s.r.next())), first = at(2).x;
  at(5); at(0.3);
  return at(2).x === first ? "" : "differs";'
kit "techniques.md and the kit name the same functions" '
  const table = doc("references/techniques.md"), all = Object.keys(K), gone = all.filter((n) => !new RegExp(`\\b${n}\\b`).test(table));
  const calls = ["SKILL.md", "references/techniques.md", "references/building.md"].flatMap((f) => [...doc(f).matchAll(/`(?:new |KIT\.)?([A-Za-z0-9]+)\(/g)].map((m) => m[1]));
  const own = ["next", "range", "int", "chance", "sign", "pick", "stage", "paint", "make", "toDataURL"]; // methods, the page and the browser
  const unknown = calls.filter((n) => !all.includes(n) && !own.includes(n));
  return gone.length || unknown.length ? `not in the table: ${gone}; not in the kit: ${unknown}` : "";'

# scene LABEL STARTER EXIT PATTERN [FILE FROM TO]: check.mjs on a copy of STARTER, with FROM replaced in FILE.
scene() {
  local rc=0 out ok=0 dir="$WORK/scene"
  rm -rf "$dir" && mkdir "$dir" && cp -R "$SKILL/assets/kit" "$SKILL/assets/$2/." "$dir/"
  if [ $# -gt 4 ]; then
    node -e 'const fs=require("fs"),[,f,a,b]=process.argv,s=fs.readFileSync(f,"utf8");
      if(!s.includes(a))throw new Error("not in "+f+": "+a);fs.writeFileSync(f,s.replace(a,()=>b))' "$dir/$5" "$6" "$7"
  fi
  out=$(node "$SKILL/scripts/check.mjs" "$dir/index.html" --seeds "${SEEDS:-2}" --out "$WORK/seeds.png" 2>&1) || rc=$?
  if [ "$rc" = "$3" ] && grep -qF -- "$4" <<<"$out"; then ok=1; fi
  report "$1" "$ok" "exit $rc: $out"
}
SEEDS=12 scene "the island holds on 12 seeds" island 0 "12 seeds"
SEEDS=12 scene "the valley holds on 12 seeds" valley 0 "12 seeds"
scene "a page whose own seed is one of the counted ones" island 0 "2 seeds" scene.js "seed: 'otter-point'" "seed: 'seed-1'"
scene "a page that throws" island 1 "page error: nope is not defined at scene.js:" scene.js "paintGround(t);
    paintThings" "nope(t);
    paintThings"
scene "a page that throws for one seed only" island 1 "seed-1: page error: no river at land.js:" land.js "const inRiver =" "if (SEED !== KIT.seedOf('otter-point')) throw new Error('no river');
  const inRiver ="
scene "a blank frame" valley 1 "is blank" scene.js "t = time;" "return;"
scene "a frame that remembers the last one" valley 1 "changed after another was drawn" scene.js "t = time;" "t = time + (KIT.n = (KIT.n ?? 0) + 1) / 5;"
scene "a draw that rolls dice" valley 1 "calls Math.random() at scene.js:" scene.js "t = time;" "t = time; Math.random();"
scene "a clock in the world" island 1 "calls Date.now() at land.js:" land.js "const ROWS = H + 32;" "const ROWS = H + 32; Date.now();"
scene "a seed nobody reads" island 1 "is the seed used?" scene.js "const look = makeLook(SEED)" "SEED = 7; const look = makeLook(SEED)"

scene "a seed that never finishes drawing" valley 1 "seed-1: page error: did not finish in" scene.js "t = time;" "t = time; if (t && SEED === KIT.seedOf('seed-1')) { console.error('something else'); for (;;); }"

# cannot LABEL PATTERN COMMAND...: the check could not run, which is neither a pass nor a bad scene.
cannot() {
  local label=$1 want=$2 rc=0 out ok=0
  shift 2
  out=$("$@" 2>&1) || rc=$?
  if [ "$rc" = 2 ] && grep -qF -- "$want" <<<"$out"; then ok=1; fi
  report "$label" "$ok" "exit $rc: $out"
}
rm -rf "$WORK/scene" && mkdir "$WORK/scene" && cp -R "$SKILL/assets/kit" "$SKILL/assets/island/." "$WORK/scene/"
cannot "no page to check" "no such page" node "$SKILL/scripts/check.mjs" "$WORK/none.html"
cannot "a sheet that cannot be written" "could not finish" node "$SKILL/scripts/check.mjs" "$WORK/scene/index.html" --seeds 2 --out "$WORK/none/seeds.png"
cannot "no browser installed" "could not start the browser" env PLAYWRIGHT_BROWSERS_PATH="$WORK/none" node "$SKILL/scripts/check.mjs" "$WORK/scene/index.html"

# Playwright sets navigator.webdriver, which hides the controls, so this one page is opened without it.
cat > "$WORK/person.cjs" <<'JS'
const { chromium } = require(require.resolve("playwright", { paths: [process.cwd()] }));
(async () => {
  const browser = await chromium.launch(), page = await browser.newPage({ viewport: { width: 390, height: 780 }, hasTouch: true, isMobile: true }), bad = [];
  page.on("pageerror", (e) => bad.push(e.message));
  await page.addInitScript(() => Object.defineProperty(navigator, "webdriver", { get: () => false }));
  await page.goto("file://" + process.argv[2]);
  const at = () => page.evaluate(() => +document.forms[0].at.value);
  await page.waitForFunction(() => +document.forms[0].at.value > 0.2, null, { timeout: 15000 }).catch(() => bad.push("it does not play"));
  await page.click("[name=play]");
  const paused = await at();
  await page.waitForTimeout(300);
  if ((await at()) !== paused) bad.push("Pause does not stop it");
  bad.push(...(await page.evaluate(() => [...document.querySelectorAll("canvas, input, button")]
    .filter((e) => { const b = e.getBoundingClientRect(); return b.left < 0 || b.right > innerWidth || b.bottom > innerHeight; }).map((e) => `off a phone screen: ${e.name || e.tagName}`))));
  if (await page.evaluate(() => [...document.querySelectorAll("input, button")].some((e) => e.offsetHeight < 44))) bad.push("a control is too small to touch");
  console.log(bad.join("; "));
  await browser.close();
})();
JS
rc=0
out=$(node "$WORK/person.cjs" "$WORK/scene/index.html" 2>&1) || rc=$?
report "opened by a person it plays, pauses and fits a phone" "$([ "$rc" = 0 ] && [ -z "$out" ] && echo 1 || echo 0)" "exit $rc: $out"

rm -rf "$WORK/scene" && mkdir "$WORK/scene" && cp -R "$SKILL/assets/kit" "$SKILL/assets/valley/." "$WORK/scene/"
rc=0
out=$(node "$TESTS/keep-pace.mjs" "$WORK/scene/index.html" 1170 2>&1) || rc=$?
report "a smooth scene draws fewer pixels on a slow phone" "$([ "$rc" = 0 ] && echo 1 || echo 0)" "exit $rc: $out"

[ "$failures" -eq 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "all passed"

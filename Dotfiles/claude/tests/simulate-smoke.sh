#!/usr/bin/env bash
# Exercise wtf-simulate's template through its own smoke.mjs, then copies of it broken so that a
# write-up promises something a slider does not do, or a draw is different every time.
#
# PLAYWRIGHT_DIR names a directory with playwright and its Chromium installed.

set -Eeuo pipefail

TESTS="$(cd "$(dirname "$0")" && pwd)"
SKILL="$(dirname "$TESTS")/skills/wtf-simulate"
cd "${PLAYWRIGHT_DIR:?set PLAYWRIGHT_DIR to a directory with playwright installed}"
WORK="$(mktemp -d)"
server=
trap '[ -z "$server" ] || kill "$server" 2>/dev/null; rm -rf "$WORK"' EXIT
failures=0

report() { # LABEL OK DETAIL
  if [ "$2" = 1 ]; then echo "  ok    $1"; else
    printf '  FAIL  %s\n%s\n' "$1" "$3" >&2
    failures=$((failures + 1))
  fi
}

# copy NAME FILE FROM TO: a copy of the template with FROM replaced in js/FILE. FROM must be there.
copy() {
  cp -R "$SKILL/assets/template" "$WORK/$1"
  node -e 'const fs=require("fs"),[,f,a,b]=process.argv,s=fs.readFileSync(f,"utf8");
    if(!s.includes(a))throw new Error("not in "+f+": "+a);fs.writeFileSync(f,s.replace(a,()=>b))' "$WORK/$1/js/$2" "$3" "$4"
}

# smoke LABEL DIR EXIT PATTERN...: every PATTERN must be in the output.
smoke() {
  local label=$1 dir=$2 want=$3 rc=0 out ok=1
  shift 3
  out=$(node "$SKILL/scripts/smoke.mjs" "file://$dir/index.html" --out "$WORK/shot.png" 2>&1) || rc=$?
  [ "$rc" = "$want" ] || ok=0
  for p in "$@"; do grep -qF -- "$p" <<<"$out" || ok=0; done
  report "$label" "$ok" "exit $rc: $out"
}

smoke "the template keeps its promises" "$SKILL/assets/template" 0 "slider promises tried: 5" "PASS"

copy frozen sim.js "if (van.dwell <= 0 ||" "if (true || van.dwell <= 0 ||"
smoke "a station frozen on arrival" "$WORK/frozen" 1 "secure should go up, went 60 → 60" "records should go up, went 18 → 18"

copy wrong world.js "{ set: { dbq: 20 }, watch: 'records', expect: 'up' }" \
  "{ set: { dbq: 20 }, watch: 'records', expect: 'same' }, { set: { nope: 1 }, watch: 'records', expect: 'up' },
   { set: { dbq: 20 }, watch: 'nope', expect: 'up' }, { set: { dbq: 900 }, watch: 'records', expect: 'up' }"
smoke "a promise that cannot be kept" "$WORK/wrong" 1 "records should go same, went 18 → 60" "no control #nope" \
  'no number at [data-watch="nope"]' "#dbq cannot be set to 900"

copy silent world.js "tries: [{ set: { dbq: 20 }, watch: 'records', expect: 'up' }]" "tries: []"
smoke "an invitation with nothing to check it" "$WORK/silent" 0 "with no tries: records"

copy dice render.js "function treeSize(p) { return 0.5 +" "function treeSize(p) { return Math.random() * 0.01 + 0.5 +"
smoke "a draw that rolls dice" "$WORK/dice" 1 "Math.random() at render.js:"

copy dice-map render.js "function treeSize(p) { return 0.5 +" "function treeSize(p) { [0].map(Math.random); return 0.5 +"
smoke "dice rolled through a callback" "$WORK/dice-map" 1 "Math.random() at render.js:"

# Served at /, an inline script has no file name in the stack.
cp -R "$SKILL/assets/template" "$WORK/inline"
echo '<script>Math.random()</script>' >> "$WORK/inline/index.html"
port=$((20000 + RANDOM % 20000)) rc=0
python3 -m http.server "$port" --bind 127.0.0.1 --directory "$WORK/inline" >/dev/null 2>&1 &
server=$!
curl -s --retry 20 --retry-connrefused --retry-delay 1 -o /dev/null "http://127.0.0.1:$port/"
out=$(node "$SKILL/scripts/smoke.mjs" "http://127.0.0.1:$port/" --out "$WORK/shot.png" 2>&1) || rc=$?
kill "$server"
wait "$server" 2>/dev/null || true
server=
report "dice in an inline script" "$([ "$rc" = 1 ] && grep -qF "Math.random() at index.html:" <<<"$out" && echo 1 || echo 0)" "exit $rc: $out"

# What the panel says about a request must hold while that request is still on the road.
cat > "$WORK/trip.js" <<'JS'
const { chromium } = require(require.resolve("playwright", { paths: [process.cwd()] }));
(async () => {
  const browser = await chromium.launch();
  const page = await browser.newPage({ viewport: { width: 1440, height: 900 } });
  await page.goto("file://" + process.argv[2] + "/index.html");
  await page.waitForFunction(() => window.Sim && window.UI && window.UI.el["sum-total"]);
  const stop = async () => {
    await page.evaluate(() => { Sim.state.speed = 8; Sim.step(); });
    await page.waitForFunction(() => Sim.state.paused, null, { timeout: 20000 });
    return page.evaluate(() => { UI.paint(true); return [Sim.state.station, UI.el["sum-ttfb"].textContent, UI.el["sum-total"].textContent].join(" / "); });
  };
  const trip = async (last) => { const seen = []; do seen.push(await stop()); while (!seen.at(-1).startsWith(last)); return seen; };
  const bad = (await trip("render")).filter((s) => !s.endsWith("/ 418 ms / 725 ms"));
  if (bad.length) console.log("first request, totals moved:", bad.join("; "));

  await page.evaluate(() => { Sim.replayTour(); Sim.run(); });
  await trip("edge");
  await page.click("#edgehit");
  // The van pauses as it turns for home. Unticking the box then is too late to change this trip.
  const cargo = await page.evaluate(() => {
    Sim.state.paused = false;
    for (let i = 0; i < 2000 && Sim.van.routeName === "out"; i++) Sim.update(0.05);
    UI.el.edgehit.click();
    return Sim.state.cargoBytes;
  });
  if (!cargo) console.log("cache hit unticked after the turn: the van lost its cargo");
  const next = await stop();
  if (!next.startsWith("transfer")) console.log("cache hit ticked at the depot, then went to", next);
  await browser.close();
})().catch((e) => { console.log(e.message); process.exit(1); });
JS
rc=0
out=$(node "$WORK/trip.js" "$SKILL/assets/template" 2>&1) || rc=$?
report "the totals hold for the whole request, and a hit ticked at the depot turns the van" "$([ "$rc" = 0 ] && [ -z "$out" ] && echo 1 || echo 0)" "exit $rc: $out"

rc=0
out=$(node "$TESTS/keep-pace.mjs" "$SKILL/assets/template/index.html" 780 2>&1) || rc=$?
report "the map draws fewer pixels on a slow phone" "$([ "$rc" = 0 ] && echo 1 || echo 0)" "exit $rc: $out"

[ "$failures" -eq 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "all passed"

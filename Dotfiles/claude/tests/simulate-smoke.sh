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

# What a reader can do to a run: move a slider halfway, pin a station, step, use the keyboard or a phone.
cat > "$WORK/reader.js" <<'JS'
const { chromium } = require(require.resolve("playwright", { paths: [process.cwd()] }));
const url = "file://" + process.argv[2] + "/index.html";
let checks = 0;
const want = (what, got, expected) => {
  checks++;
  if (JSON.stringify(got) !== JSON.stringify(expected)) console.log(`${what}: got ${JSON.stringify(got)}, want ${JSON.stringify(expected)}`);
};
(async () => {
  const browser = await chromium.launch();
  const open = async (width = 1440, height = 900) => {
    const page = await (await browser.newContext({ viewport: { width, height } })).newPage();
    page.on("pageerror", (e) => console.log("page error:", e.message));
    await page.goto(url);
    await page.waitForFunction(() => window.Sim && window.UI && window.UI.el["sum-total"]);
    // Runs the simulation by hand, so no check waits on the clock: stops when `until` holds.
    // No check here looks at the map, and drawing fourteen of them at once starves the rest.
    await page.evaluate(() => {
      Renderer.draw = () => {};
      window.drive = (until) => {
        Sim.state.paused = false;
        for (let i = 0; i < 40000 && !until(); i++) Sim.update(0.05);
        const hit = !!until();
        Sim.state.paused = true;
        UI.paint(true);
        return hit;
      };
      window.slide = (id, v) => { UI.el[id].value = v; UI.el[id].dispatchEvent(new Event("input", { bubbles: true })); };
      window.text = (id) => document.getElementById(id).textContent;
    });
    return page;
  };
  const jobs = {
    async closingCard() {
      const page = await open();
      const run = (cacheHit, slideAfter) => page.evaluate(([hit, after]) => {
        if (UI.el.edgehit.checked !== hit) UI.el.edgehit.click();
        Sim.run();
        drive(() => Sim.state.requests === 1 && !Sim.state.station);
        if (after) slide("rtt", 5);
        drive(() => Sim.state.finished);
        return [text("stage-short").match(/against (.*) for/)[1], /Nothing about the network changed/.test(text("stage-body")),
          /entirely DNS and the connection being warm/.test(text("stage-body"))];
      }, [cacheHit, slideAfter]);
      want("closing card, nothing touched", await run(false, false), ["725 ms", true, false]);
      want("closing card, cache hit from the start", await run(true, false), ["547 ms", true, true]);
      want("closing card, round trip moved after the first request", await run(false, true), ["725 ms", false, false]);
    },
    async closingCardLater() {
      const page = await open();
      want("closing card, controls moved after the end", await page.evaluate(() => {
        drive(() => Sim.state.finished);
        slide("rtt", 5);
        UI.el.edgehit.click();
        UI.showDistrict(World.districts[2], true);
        UI.unpin();
        return /Nothing about the network changed.*the connection and the cache being warm/.test(text("stage-body"));
      }), true);
    },
    async totals() {
      const page = await open();
      want("round trip moved after the Return Road: note before, note after, First byte, Complete is Spent", await page.evaluate(() => {
        const noted = () => /for the settings as they are now/.test(text("sum-note"));
        drive(() => Sim.state.station === "transfer" && Sim.van.dwell <= 0);
        const before = noted();
        slide("rtt", 300);
        drive(() => Sim.state.station === "render");
        return [before, noted(), text("sum-ttfb"), text("sum-total") === text("hud-elapsed")];
      }), [false, true, "418 ms", true]);
    },
    async pin() {
      const page = await open();
      const chip = (name) => page.evaluate((n) => [...UI.el["district-chips"].children].find((b) => b.textContent === n).click(), name);
      await page.evaluate(() => drive(() => Sim.state.station === "resolve"));
      await chip("Records Hall");
      want("unpinned while paused", await page.evaluate(() => { UI.unpin(); return [text("stage-name"), text("stage-chip")]; }), ["Name Registry", "DNS"]);
      await chip("Records Hall");
      want("an unread stop waits for the unpin", await page.evaluate(() => { drive(() => Sim.state.station === "connect"); return Sim.state.station; }), "resolve");
      want("and the tour goes on after it", await page.evaluate(() => { UI.unpin(); return drive(() => Sim.state.station === "connect"); }), true);
      await chip("Records Hall");
      want("Run clears the pinned card", await page.evaluate(() => { UI.run(); return text("stage-name") !== "Records Hall" && text("stage-chip") !== "pinned"; }), true);
    },
    async pinByKeyboard() {
      const page = await open();
      const held = () => page.evaluate(() => Sim.state.hold);
      for (const key of ["Enter", "Escape"]) {
        await page.focus("#district-chips button:nth-child(3)");
        await page.keyboard.press("Enter");
        const pinned = await held();
        await page.keyboard.press(key);
        want(`pinned with Enter, released with ${key}`, [pinned, await held()], [true, false]);
      }
    },
    async keys() {
      const page = await open();
      const paused = () => page.evaluate(() => Sim.state.paused);
      await page.click("#rtt");
      await page.keyboard.press("Space");
      want("Space after a slider", await paused(), true);
      await page.click("label:has(#labels)");
      await page.keyboard.press("Space");
      want("Space after a checkbox", [await paused(), await page.isChecked("#labels")], [false, false]);
      await page.focus("#btn-panel");
      await page.keyboard.press("Space");
      want("Space on a focused button", [await paused(), await page.isVisible("#inspector")], [false, false]);
    },
    async about() {
      const page = await open();
      // The dialog's close event comes a task after it closes, so let two frames pass.
      const state = () => page.evaluate(() => new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(() =>
        done([Sim.state.paused, !document.getElementById("about").open, Sim.state.requests])))));
      await page.evaluate(() => { drive(() => Sim.state.requests === 1); Sim.play(); });
      await page.click("#btn-about");
      want("About pauses the tour", await state(), [true, false, 1]);
      await page.keyboard.press("r");
      await page.keyboard.press("Space");
      want("shortcuts behind About", await state(), [true, false, 1]);
      await page.keyboard.press("Escape");
      want("closing About resumes the tour", await state(), [false, true, 1]);
      await page.keyboard.press("Space");
      want("Space after About was clicked open", await state(), [true, true, 1]);
      await page.focus("#btn-about");
      await page.keyboard.press("Enter");
      const focus = [];
      for (let i = 0; i < 4; i++) {
        focus.push(await page.evaluate(() => document.activeElement === document.body || !!document.activeElement.closest("#about")));
        await page.keyboard.press("Tab");
      }
      want("focus stays in About", focus, [true, true, true, true]);
      await page.keyboard.press("Escape");
      await page.click("#btn-about");
      await page.click("#about-close");
      want("closing About leaves a paused tour paused", await state(), [true, true, 1]);
    },
    async counter() {
      const page = await open();
      want("request counter at the desk, on the next trip, at the end", await page.evaluate(() => {
        const at = (until) => { drive(until); return text("hud-trip"); };
        return [at(() => Sim.state.station === "render"), at(() => Sim.state.requests === 1 && Sim.state.station === "resolve"), at(() => Sim.state.finished)];
      }), ["1 / 3", "2 / 3", "3 / 3"]);
    },
    async stepOffAStop() {
      const page = await open();
      want("note after stepping off a reading stop", await page.evaluate(() => {
        drive(() => Sim.state.reading);
        Sim.step();
        Sim.update(0.05);
        UI.paint(true);
        return [/holding/.test(text("hud-note")), UI.el.dwell.hidden];
      }), [false, true]);
    },
    async afterTheEnd() {
      const page = await open();
      const end = () => page.evaluate(() => drive(() => Sim.state.finished));
      const going = () => page.evaluate(() => [Sim.state.finished, Sim.state.requests]);   // S pauses again at the first station
      for (const [what, act] of [["Space", () => page.keyboard.press("Space")], ["the play button", () => page.click("#btn-play")], ["S", () => page.keyboard.press("s")]]) {
        await end();
        await act();
        want(`${what} after the end`, await going(), [false, 0]);
      }
    },
    async keptCopy() {
      const page = await open();
      want("why request 1, then request 2, hits with Cache hit off", await page.evaluate(() => {
        const told = () => /kept a copy/.test(text("sum-note"));
        drive(() => Sim.state.station === "records");
        const first = told();
        drive(() => Sim.state.requests === 1 && Sim.state.station === "edge");
        return [first, told(), /kept a copy/.test(text("hud-note")), document.querySelector('[data-watch="secure"]').title];
      }), [false, true, true, "connection reused, no handshake"]);
    },
    async gear() {
      const [desktop, phone] = [await open(), await open(390, 844)];
      want("gear on a desktop, on a phone", [await desktop.isVisible("#btn-tune"), await phone.isVisible("#btn-tune")], [false, true]);
    },
    async stepThenRun() {
      const page = await open();
      want("Run after stepping", await page.evaluate(() => {
        for (let n = 0; n < 100 && !Sim.state.finished; n++) { Sim.step(); for (let i = 0; i < 40000 && !Sim.state.paused; i++) Sim.update(0.05); }
        if (!Sim.state.finished) return "never finished";
        Sim.run();
        for (let i = 0; i < 2000 && Sim.state.station !== "resolve"; i++) Sim.update(0.05);
        return Sim.state.paused;
      }), false);
    },
    async restoredBoxes() {
      const page = await (await browser.newContext()).newPage();
      // Stands in for a browser that restores the boxes before the scripts run.
      await page.route("**/js/iso.js", async (r) => r.fulfill({ contentType: "text/javascript",
        body: `tls13.checked = false; edgehit.checked = true; follow.checked = false;\n` + require("fs").readFileSync(process.argv[2] + "/js/iso.js", "utf8") }));
      await page.goto(url);
      want("boxes the browser restored", await page.evaluate(() => [Sim.state.tls13, Sim.state.edgeHit]), [false, true]);
      await page.keyboard.press("f");   // turns Follow on only if the camera had it off
      want("Follow after F, restored unticked", await page.isChecked("#follow"), true);
    },
  };
  for (const [w, h] of [[390, 844], [360, 640], [768, 1024], [844, 390]]) jobs[`zoomer${w}x${h}`] = async () => {
    const page = await open(w, h);
    for (const sheet of ["closed", "open", "dismissed"]) {
      if (sheet === "open") await page.evaluate(() => UI.el["sheet-handle"].click());
      if (sheet === "dismissed") await page.evaluate(() => UI.el["btn-panel"].click());
      for (const settings of ["closed", "open"]) {
        if (settings === "open") await page.evaluate(() => UI.el["btn-tune"].click());
        // The sheet slides, and the page measures it again as it does: wait until nothing has moved for five frames.
        await page.evaluate(() => new Promise((done) => {
          let last = "", still = 0;
          const look = () => {
            const now = ["inspector", "dock", "hud", "zoomer"].map((id) => JSON.stringify(document.getElementById(id).getBoundingClientRect())).join();
            still = now === last && !document.getElementById("inspector").getAnimations().length ? still + 1 : 0;
            last = now;
            if (still < 5) requestAnimationFrame(look); else done();
          };
          look();
        }));
        want(`sheet at ${w}x${h}, ${sheet}, settings ${settings}, covered by the HUD`, await page.evaluate(() => {
          const sheet = document.getElementById("inspector").getBoundingClientRect();
          return sheet.height > 0 && sheet.top < document.getElementById("hud").getBoundingClientRect().bottom;
        }), false);
        want(`zoom buttons at ${w}x${h}, sheet ${sheet}, settings ${settings}, cover`, await page.evaluate(() => {
          const z = document.getElementById("zoomer"), a = z.getBoundingClientRect();
          if (getComputedStyle(z).visibility === "hidden") return [];
          return ["#inspector", "#hud", "#dock", ".topbar"].filter((s) => {
            const b = document.querySelector(s).getBoundingClientRect();
            return b.width && a.left < b.right && b.left < a.right && a.top < b.bottom && b.top < a.bottom;
          });
        }), []);
        // Hidden buttons cover nothing, so check that they show where there is room.
        if (sheet === "closed" && settings === "closed") want(`zoom buttons shown at ${w}x${h}`, await page.isVisible("#zoomer"), h > 400);
        if (settings === "open") await page.evaluate(() => UI.el["btn-tune"].click());
      }
    }
  };
  await Promise.all(Object.entries(jobs).map(([name, job]) => job().catch((e) => console.log(`${name}: ${e.message}`))));
  if (checks !== 82) console.log(`${checks} checks ran, not 82`);
  await browser.close();
})().catch((e) => { console.log(e.message); process.exit(1); });
JS
rc=0
out=$(node "$WORK/reader.js" "$SKILL/assets/template" 2>&1) || rc=$?
report "the page holds up when the reader slides, pins, steps, types or uses a phone" "$([ "$rc" = 0 ] && [ -z "$out" ] && echo 1 || echo 0)" "exit $rc: $out"

rc=0
out=$(node "$TESTS/keep-pace.mjs" "$SKILL/assets/template/index.html" 780 2>&1) || rc=$?
report "the map draws fewer pixels on a slow phone" "$([ "$rc" = 0 ] && echo 1 || echo 0)" "exit $rc: $out"

[ "$failures" -eq 0 ] || { echo "$failures failed" >&2; exit 1; }
echo "all passed"

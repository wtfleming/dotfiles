/* smoke.mjs — headless check for an explainer built from this skill.
 *
 *   node smoke.mjs <url> [--out smoke.png] [--steps 60] [--dpr 1]
 *
 * A canvas app fails silently: one thrown error and you get an empty frame on a
 * page that still looks fine. This loads the page, fails on any console error or
 * page error, steps the vehicle through every station of the whole run, checks
 * that each one actually fired, and writes a screenshot at each station's first
 * visit (smoke-<station>.png by default) plus one of the finished run (--out).
 *
 * At each station it also runs ~/.claude/scripts/text-fit.js over the page and lists panel
 * or HUD text that spills out of its box or collides with other text, once per problem.
 * Those are warnings, not failures: a deliberate layer, like a panel fading out under the
 * dock, reads the same to the check as a defect, so look at each in its screenshot.
 *
 * At each station it then does what the write-up tells the reader to do: each entry in the
 * district's `tries` (world.js) moves the real controls and compares a panel number before and
 * after. A promise that does not hold is a failure; "drag" or "toggle" in a write-up with no
 * `tries` is a warning.
 *
 * A call to Math.random() from the page's own files is a failure too, with its file and line.
 *
 * LOOK AT THE SCREENSHOTS. Canvas labels are invisible to that check, and occlusion,
 * label collisions and plates landing on empty ground do not raise errors.
 *
 * Requires playwright:  npm i -D playwright && npx playwright install chromium
 * Exits 1 on any failure, so it can gate a commit.
 */
import { createRequire } from 'node:module';
import { pathToFileURL, fileURLToPath } from 'node:url';

/* This script lives in the skill directory, not in the project being tested, and
   ESM resolves a bare import relative to the importing file — so a plain
   `import 'playwright'` looks in the skill's (nonexistent) node_modules and
   fails even when the project has playwright installed. Resolve it from the
   working directory instead. */
let chromium;
try {
  /* require(), not import(): playwright is CommonJS, and a dynamic import of a
     CJS file by URL does not reliably surface its named exports. */
  const req = createRequire(pathToFileURL(process.cwd() + '/'));
  chromium = req('playwright').chromium;
} catch {
  try {
    ({ chromium } = await import('playwright'));
  } catch {
    console.error('playwright not found. From your project directory, run:');
    console.error('  npm i -D playwright && npx playwright install chromium');
    console.error('Or skip this check and open index.html in a browser instead.');
    process.exit(2);
  }
}

const args = process.argv.slice(2);
const url = args.find((a) => !a.startsWith('--'));
const flag = (name, dflt) => {
  const i = args.indexOf('--' + name);
  return i >= 0 && args[i + 1] ? args[i + 1] : dflt;
};

if (!url) {
  console.error('usage: node smoke.mjs <url> [--out smoke.png] [--steps 60] [--dpr 1]');
  process.exit(2);
}

const out = flag('out', 'smoke.png');
const maxSteps = Number(flag('steps', 60));
const dpr = Number(flag('dpr', 1));

/* page.evaluate has no timeout, so a page whose main thread is wedged — an
   unbounded loop in the first animation frame gets past goto's load event —
   blocks the first evaluate forever and the gate hangs instead of failing.
   The margin covers goto (30s), the step loop and the screenshots; unref()
   keeps a clean finish from waiting on it. */
setTimeout(() => {
  console.error(`FAIL: smoke timed out — is the page's main thread wedged?`);
  process.exit(1);
}, 2000 * maxSteps + 60_000).unref();

const fail = [];
const browser = await chromium.launch();
const page = await browser.newPage({
  viewport: { width: 1440, height: 900 },
  deviceScaleFactor: dpr
});

page.on('console', (m) => {
  if (m.type() === 'error' || m.type() === 'warning') fail.push(`${m.type()}: ${m.text()}`);
});
page.on('pageerror', (e) => fail.push(`pageerror: ${e.message}`));
page.on('requestfailed', (r) => fail.push(`requestfailed: ${r.url()}`));
/* A draw that rolls dice shimmers, and a model that does changes its numbers when no control
   moved. Neither raises an error, so note who calls Math.random(). */
await page.addInitScript(() => {
  const random = Math.random, callers = window.__random = new Set();
  Math.random = () => {
    // The first frame from a file: a callback has Array.map or the like in between.
    const from = new Error().stack.match(/((?:https?|file):\/\/[^\s()]+):(\d+):\d+/);
    if (from) {
      const at = new URL(from[1]);
      // A library from another site is not the page's own. An address that ends in / is the page itself.
      if (at.protocol === 'file:' || at.origin === location.origin) callers.add(`${at.pathname.split('/').pop() || 'index.html'}:${from[2]}`);
    }
    return random();
  };
});

await page.goto(url, { waitUntil: 'load' });
await page.waitForTimeout(1000);

/* The globals both forms expose. If one is missing, a script tag is out of
   order or a file threw while loading. `Iso` is not listed: the flat form has
   none, and where it is needed its absence throws while world.js loads. */
const globals = await page.evaluate(() =>
  ['World', 'Sim', 'Renderer', 'UI'].filter((k) => !window[k])
);
if (globals.length) fail.push(`missing globals: ${globals.join(', ')}`);

// The skill's scripts/ sits three levels under ~/.claude, beside the shared scripts/.
const TEXT_FIT = fileURLToPath(new URL('../../../scripts/text-fit.js', import.meta.url));
async function textFit() {
  await page.addScriptTag({ path: TEXT_FIT });
  return (await page.evaluate(() => window.textFit())).map((f) => f.message);
}

const textWarnings = new Map();   // finding -> stations it was seen at
/* One entry of a district's `tries`: { first, set, watch, expect }. `first` and `set` map a
   control's element id to a value, `watch` names a [data-watch] element, whose data-value is
   the number on screen, and `expect` is up, down or same. Returns a problem, or null. */
async function runTry(t) {
  const set = (values) => page.evaluate((vals) => {
    const was = {};
    for (const [id, v] of Object.entries(vals)) {
      const el = document.getElementById(id);
      if (!el) throw new Error(`no control #${id}`);
      const box = el.type === 'checkbox';
      was[id] = box ? el.checked : el.value;
      if (box) el.checked = v; else el.value = v;
      if (!box && Number(el.value) !== Number(v)) throw new Error(`#${id} cannot be set to ${v}`);
      el.dispatchEvent(new Event('input', { bubbles: true }));
      el.dispatchEvent(new Event('change', { bubbles: true }));
    }
    return was;
  }, values || {});
  const read = async () => {
    await page.waitForTimeout(200);   // the panel repaints at most every 90 ms
    const v = await page.evaluate((w) =>
      document.querySelector(`[data-watch="${w}"]`)?.getAttribute('data-value'), t.watch);
    if (v == null || v === '' || !Number.isFinite(Number(v))) throw new Error(`no number at [data-watch="${t.watch}"]`);
    return Number(v);
  };
  try {
    if (!['up', 'down', 'same'].includes(t.expect)) throw new Error(`expect is "${t.expect}", not up, down or same`);
    const was = await set(t.first);
    const before = await read();
    const moved = await set(t.set);
    const after = await read();
    await set({ ...moved, ...was });
    const got = Math.abs(after - before) < 1e-6 ? 'same' : after > before ? 'up' : 'down';
    return got === t.expect ? null : `${t.watch} should go ${t.expect}, went ${before} → ${after}`;
  } catch (e) {
    return e.message.split('\n')[0];
  }
}

const tried = new Set();          // districts whose `tries` have run
let triesRun = 0;
const untested = [];
let seen = [];
let finished = false;
const shots = [];

if (!globals.length) {
  /* Step past the reading stops rather than waiting them out: step() zeroes the
     current dwell and advances exactly one station. The wait between steps has
     to cover travel to the next station, not just the step itself. */
  for (let i = 0; i < maxSteps; i++) {
    await page.evaluate(() => {
      window.Sim.state.speed = 8;
      window.Sim.step();
    });
    await page.waitForTimeout(420);
    const st = await page.evaluate(() => ({
      station: window.Sim.state.station,
      finished: window.Sim.state.finished
    }));
    if (st.finished) { seen.push(st.station); finished = true; break; }
    if (st.station && !seen.includes(st.station)) {
      /* step() has paused the run on arrival, so the camera can settle. */
      await page.waitForTimeout(600);
      // insert -<station> before the extension
      const shot = out.replace(/(\.\w+)$/, `-${st.station.replace(/[^\w-]/g, '_')}$1`);
      await page.screenshot({ path: shot });
      shots.push(shot);
      // A probe that cannot run is a warning too: it must not take the gate's report with it.
      const found = await textFit().catch((e) => [`text check could not run: ${e.message}`]);
      for (const f of found) textWarnings.set(f, [...(textWarnings.get(f) || []), st.station]);

      const d = await page.evaluate((id) => {
        const key = (window.World.stationToDistrict || {})[id] || id;
        const hit = window.World.districts.find((x) => x.id === key);
        return hit && { id: hit.id, body: hit.body, tries: hit.tries || [] };
      }, st.station);
      if (d && !tried.has(d.id)) {
        tried.add(d.id);
        if (!d.tries.length && /\b(drag|toggle)\b/i.test(d.body)) untested.push(d.id);
        for (const t of d.tries) {
          triesRun++;
          const problem = await runTry(t);
          if (problem) fail.push(`${d.id}: try ${JSON.stringify(t.set)}: ${problem}`);
        }
      }
    }
    if (st.station) seen.push(st.station);
  }

  const expected = await page.evaluate(() =>
    Object.values(window.World.stations).flat().map((s) => s.id)
  );
  const missed = expected.filter((id) => !seen.includes(id));
  if (missed.length) fail.push(`stations never fired: ${missed.join(', ')}`);
  if (!finished) fail.push(`run did not finish within ${maxSteps} steps`);
}

for (const at of await page.evaluate(() => [...window.__random])) fail.push(`Math.random() at ${at}: use a seeded hash, so a redraw or a rerun gives the same result`);
await page.screenshot({ path: out });
await browser.close();

const unique = [...new Set(seen)];
console.log(`stations visited (${unique.length}): ${unique.join(' → ') || '—'}`);
console.log(`run finished: ${finished}`);
console.log(`slider promises tried: ${triesRun}`);
if (untested.length) console.log(`write-ups that invite the reader to move a control, with no tries: ${untested.join(', ')}`);
console.log(`screenshots: ${[...shots, out].join(', ')}`);
if (textWarnings.size) {
  console.log(`\ntext that may not fit (${textWarnings.size}) — check each in its screenshot:`);
  for (const [f, at] of textWarnings) console.log(`  ${f}  [${at.join(', ')}]`);
}

if (fail.length) {
  console.error(`\nFAIL (${fail.length}):`);
  for (const f of fail) console.error('  ' + f);
  process.exit(1);
}
console.log('\nPASS — no console or page errors. Now look at the screenshots.');

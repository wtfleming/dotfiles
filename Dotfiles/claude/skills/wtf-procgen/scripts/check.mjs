/* check.mjs: look at a scene across many seeds, and fail on what one good-looking frame hides.
 *
 *   node check.mjs [index.html] [--seeds 12] [--at 4] [--out seeds.png]
 *
 * --seeds N | a,b,c   how many seeds to try, or which. The page's own seed always comes first, and is not drawn twice.
 * --at T              the moment drawn on the sheet, in seconds (default: a sixth of the way through).
 * --out FILE          the sheet: one labelled frame a seed. Read it: the checks cannot tell good from dull.
 *
 * It fails on a page error, a blank frame, a frame that changes with the order frames are asked for in, a clock or
 * Math.random called from the page's own files, and a seed that changes nothing. Two frames count as the same if no
 * channel differs by more than 8 of 255, so a drift slower than that gets through. It also reports how long a
 * frame takes. Exits 1 on a failure and 2 if it could not run. Run it from a directory with playwright installed.
 */
import { pathToFileURL } from 'node:url';
import { statSync, writeFileSync } from 'node:fs';
import path from 'node:path';
import { loadChromium, flag, rejectUnknown } from '../../wtf-demo-video/scripts/lib.mjs';

const args = process.argv.slice(2), VALUED = ['seeds', 'at', 'out'];
rejectUnknown(args, VALUED);
const file = path.resolve(args.find((a, i) => !a.startsWith('--') && !VALUED.includes((args[i - 1] || '').slice(2))) ?? 'index.html');
const stop = (why) => { console.error(why); process.exit(2); };
if (!statSync(file, { throwIfNoEntry: false })?.isFile()) stop(`no such page: ${file}`);
const ask = flag(args, 'seeds', '12'), counted = /^\d+$/.test(ask);
const named = counted ? Array.from({ length: Math.max(0, Number(ask) - 1) }, (_, i) => `seed-${i + 1}`) : ask.split(',').map((s) => s.trim()).filter(Boolean);
if (!named.length) stop('--seeds needs at least 2, or a list: --seeds a,b,c');
const seeds = [null, ...named];
const at = flag(args, 'at', null), out = flag(args, 'out', 'seeds.png');
if (at !== null && !(at.trim() !== '' && Number(at) >= 0 && Number.isFinite(Number(at)))) stop('--at takes a time in seconds');
const chromium = loadChromium(), LIMIT = 30_000;
// page.evaluate has no timeout of its own, so a seed that loops for ever would hang the check.
const within = (ms, pending) => {
  let timer;
  pending.catch(() => {});
  const late = new Promise((_, no) => { timer = setTimeout(() => no(Object.assign(new Error(`did not finish in ${ms / 1000}s: a loop that never ends, or far too slow`), { late: true })), ms); });
  return Promise.race([pending, late]).finally(() => clearTimeout(timer));
};

/* Runs in the page before its scripts: notes who calls what would make two runs differ. The clock still works. */
const watch = () => {
  window.__now = performance.now.bind(performance);
  window.__impure = new Set();
  const note = (what) => {
    const line = new Error().stack.split('\n').find((l) => l.includes('file://'));
    if (line) window.__impure.add(`${what} at ${line.match(/([^/]+:\d+):\d+\)?$/)?.[1] ?? line.trim()}`);
  };
  const random = Math.random, RealDate = Date, now = performance.now;
  Math.random = () => { note('Math.random()'); return random(); };
  window.Date = new Proxy(RealDate, {
    construct: (D, a) => { if (!a.length) note('new Date()'); return new D(...a); },
    apply: (D) => { note('Date()'); return D(); },
    get: (D, k) => (k === 'now' ? () => { note('Date.now()'); return D.now(); } : Reflect.get(D, k)),
  });
  performance.now = () => { note('performance.now()'); return now.call(performance); };
};
/* Runs in the page: how much of picture a is one colour, and how many of its pixels differ from picture b. */
const compare = async ([a, b]) => {
  const read = async (src) => {
    const img = new Image();
    img.src = 'data:image/png;base64,' + src;
    await img.decode();
    const c = Object.assign(document.createElement('canvas'), { width: img.width, height: img.height }).getContext('2d');
    c.drawImage(img, 0, 0);
    return c.getImageData(0, 0, img.width, img.height).data;
  };
  const p = await read(a), q = await read(b), count = new Map();
  let differ = 0;
  for (let i = 0; i < p.length; i += 4) {
    const key = (p[i] << 16) | (p[i + 1] << 8) | p[i + 2];
    count.set(key, (count.get(key) ?? 0) + 1);
    if (Math.max(Math.abs(p[i] - q[i]), Math.abs(p[i + 1] - q[i + 1]), Math.abs(p[i + 2] - q[i + 2])) > 8) differ++;
  }
  let most = 0;
  for (const n of count.values()) most = Math.max(most, n); // spreading this many colours overflows the stack
  return { flat: most / (p.length / 4), differ };
};

const failures = [], shots = [], times = [], plain = (words) => words.trim().toLowerCase();
let own;
const record = (why) => { failures.push(why); console.error(`FAIL  ${why}`); };
const browser = await chromium.launch().catch((e) => stop(`could not start the browser: ${e.message}`));
try {
  const helper = await browser.newPage();
  for (const seed of seeds) {
    if (seed !== null && own !== undefined && plain(seed) === plain(own)) {
      if (counted) seeds.push(`seed-${Number(ask)}`); // the next one, to still draw as many as were asked for
      else console.log(`${seed} is the page's own seed: already drawn`);
      continue;
    }
    const name = seed ?? "the page's own seed", errors = [], fail = (why) => record(`${name}: ${why}`);
    const page = await browser.newPage({ viewport: { width: 768, height: 432 } });
    page.on('pageerror', (e) => errors.push(e.message + (e.stack?.match(/\/([^/\s]+:\d+):\d+\)?$/m)?.[1].replace(/^/, ' at ') ?? '')));
    page.on('console', (m) => { if (m.type() === 'error') errors.push(`${m.text()} ${path.basename(m.location().url)}`.trim()); });
    await page.addInitScript(watch);
    const look = async () => {
      await page.goto(pathToFileURL(file).href + (seed === null ? '' : `?seed=${encodeURIComponent(seed)}`), { waitUntil: 'load' });
      await page.evaluate(() => window.READY);
      const duration = await page.evaluate(() => (typeof window.seek === 'function' ? window.DURATION : null));
      if (!(duration > 0)) { if (!errors.length) fail('the page sets no window.seek and window.DURATION'); return; }
      if (seed === null) own = await page.evaluate(() => window.SEED_WORDS);
      const t = at === null ? duration / 6 : Number(at), shoot = async (when) => {
        await page.evaluate((s) => window.seek(s), when);
        return (await page.screenshot()).toString('base64');
      };
      const first = await shoot(t);
      await page.evaluate((s) => window.seek(s), Math.max(duration * 0.9, t + duration / 2)); // later than t, to catch what can't go back
      const again = await shoot(t), { flat, differ } = await helper.evaluate(compare, [first, again]);
      if (flat > 0.98) fail(`the frame at ${t.toFixed(2)}s is blank: ${(flat * 100).toFixed(1)}% of it is one colour`);
      if (differ) fail(`the frame at ${t.toFixed(2)}s changed after another was drawn: ${differ} pixels differ. It may only depend on t`);
      shots.push({ name, png: first });
      // One pixel read back, so the time includes the drawing and not only the asking for it.
      const took = (await page.evaluate((from) => {
        const took = [], begin = window.__now();
        for (let i = 0; i < 20 && window.__now() - begin < 2000; i++) { // a slow scene gets fewer, to finish inside the limit
          const start = window.__now();
          window.seek(from + i / 30);
          document.querySelector('canvas')?.getContext('2d')?.getImageData(0, 0, 1, 1);
          took.push(window.__now() - start);
        }
        return took;
      }, t)).sort((a, b) => a - b);
      times.push({ name, ms: took[took.length >> 1] });
      for (const what of await page.evaluate(() => [...window.__impure])) if (!failures.some((f) => f.endsWith(what))) fail(`calls ${what}`);
    };
    try {
      await within(LIMIT, look());
    } catch (e) {
      if (e.late) errors.unshift(e.message); // first, as only three are printed
      else if (!errors.length) errors.push(e.message.split('\n')[0]);
    } finally {
      for (const e of [...new Set(errors)].slice(0, 3)) fail(`page error: ${e}`);
      await within(5_000, page.close()).catch(() => {});
    }
  }
  if (shots.length === 1 && !failures.length) stop('only one seed was drawn, so nothing shows the seed is used: name another');
  if (shots.length) {
    const columns = Math.ceil(Math.sqrt(shots.length)), sheet = await browser.newPage({ viewport: { width: columns * 480, height: 100 } });
    await sheet.setContent(`<style>body{margin:0;display:grid;grid-template-columns:repeat(${columns},1fr);background:#111;color:#eee;font:14px sans-serif}
      img{width:100%;display:block}figure{margin:2px}</style>`);
    for (const shot of shots) // one at a time: the browser dies on a message over about 100 MB
      await sheet.evaluate(async ({ name, png }) => {
        const f = document.createElement('figure'), img = new Image();
        img.src = 'data:image/png;base64,' + png;
        await img.decode();
        f.append(img, name);
        document.body.append(f);
      }, shot);
    writeFileSync(out, await sheet.screenshot({ fullPage: true }));
  }
} catch (e) {
  stop(`could not finish: ${e.message}`);
}
await within(5_000, browser.close()).catch(() => {});
times.sort((a, b) => a.ms - b.ms);
if (times.length) console.log(`a frame takes ${times[times.length >> 1].ms.toFixed(1)} ms, and ${times.at(-1).ms.toFixed(1)} ms on the slowest seed, ${times.at(-1).name} (over 33 ms will not play smoothly)`);
if (shots.length > 1 && new Set(shots.map((s) => s.png)).size === 1) record('every seed draws the same picture: is the seed used?');
if (shots.length) console.log(`wrote ${out}: ${shots.length} seeds. Look at it.`);
process.exit(failures.length ? 1 : 0);

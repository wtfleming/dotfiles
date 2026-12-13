/* check.mjs: look at a scene across many seeds, and fail on what one good-looking frame hides.
 *
 *   node check.mjs [index.html] [--seeds 12] [--at 4] [--out seeds.png]
 *
 * --seeds N | a,b,c   how many seeds to try, or which. The page's own seed always comes first.
 * --at T              the moment drawn on the sheet, in seconds (default: a sixth of the way through).
 * --out FILE          the sheet: one labelled frame a seed. Read it: the checks cannot tell good from dull.
 *
 * It fails on a page error, a blank frame, a frame that changes with the order frames are asked for in, a clock or
 * Math.random called from the page's own files, and a seed that changes nothing. It also reports how long a
 * frame takes. Exits 1 on a failure and 2 if it could not run. Run it from a directory with playwright installed.
 */
import { pathToFileURL } from 'node:url';
import { existsSync, writeFileSync } from 'node:fs';
import path from 'node:path';
import { loadChromium, flag, rejectUnknown } from '../../wtf-demo-video/scripts/lib.mjs';

const args = process.argv.slice(2), VALUED = ['seeds', 'at', 'out'];
rejectUnknown(args, VALUED);
const file = path.resolve(args.find((a, i) => !a.startsWith('--') && !VALUED.includes((args[i - 1] || '').slice(2))) ?? 'index.html');
const stop = (why) => { console.error(why); process.exit(2); };
if (!existsSync(file)) stop(`no such page: ${file}`);
const ask = flag(args, 'seeds', '12'), many = /^\d+$/.test(ask) ? Number(ask) : 0;
if (/^\d+$/.test(ask) && many < 2) stop('--seeds needs at least 2, or a list: --seeds a,b,c');
const seeds = [null, ...(many ? Array.from({ length: many - 1 }, (_, i) => `seed-${i + 1}`) : ask.split(',').map((s) => s.trim()).filter(Boolean))];
const at = flag(args, 'at', null), out = flag(args, 'out', 'seeds.png');
if (at !== null && !(at.trim() !== '' && Number(at) >= 0)) stop('--at takes a time in seconds');
const chromium = loadChromium();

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

const browser = await chromium.launch(), failures = [], shots = [], times = [];
try {
  const helper = await browser.newPage();
  for (const seed of seeds) {
    const name = seed ?? "the page's own seed", errors = [], fail = (why) => failures.push(`${name}: ${why}`);
    const page = await browser.newPage({ viewport: { width: 768, height: 432 } });
    page.on('pageerror', (e) => errors.push(e.message));
    page.on('console', (m) => { if (m.type() === 'error') errors.push(m.text()); });
    await page.addInitScript(watch);
    try {
      await page.goto(pathToFileURL(file).href + (seed === null ? '' : `?seed=${encodeURIComponent(seed)}`), { waitUntil: 'load' });
      await page.evaluate(() => window.READY);
      const duration = await page.evaluate(() => (typeof window.seek === 'function' ? window.DURATION : null));
      if (!(duration > 0)) { fail(errors[0] ?? 'the page sets no window.seek and window.DURATION'); continue; }
      const t = at === null ? duration / 6 : Number(at), shoot = async (when) => {
        await page.evaluate((s) => window.seek(s), when);
        return (await page.screenshot()).toString('base64');
      };
      const first = await shoot(t);
      await page.evaluate((s) => window.seek(s), duration * 0.9);
      const again = await shoot(t), { flat, differ } = await helper.evaluate(compare, [first, again]);
      if (flat > 0.98) fail(`the frame at ${t.toFixed(2)}s is blank: ${(flat * 100).toFixed(1)}% of it is one colour`);
      if (differ) fail(`the frame at ${t.toFixed(2)}s changed after another was drawn: ${differ} pixels differ. It may only depend on t`);
      shots.push({ name, png: first });
      // One pixel read back, so the time includes the drawing and not only the asking for it.
      times.push(...(await page.evaluate((from) => Array.from({ length: 20 }, (_, i) => {
        const start = window.__now();
        window.seek(from + i / 30);
        document.querySelector('canvas')?.getContext('2d')?.getImageData(0, 0, 1, 1);
        return window.__now() - start;
      }), t)));
      for (const what of await page.evaluate(() => [...window.__impure])) if (!failures.some((f) => f.endsWith(what))) fail(`calls ${what}`);
    } catch (e) {
      if (!errors.length) errors.push(e.message.split('\n')[0]);
    } finally {
      if (errors.length) fail(`page error: ${errors[0]}`);
      await page.close();
    }
  }
  if (shots.length) {
    const columns = Math.ceil(Math.sqrt(shots.length)), sheet = await browser.newPage({ viewport: { width: columns * 480, height: 100 } });
    await sheet.setContent(`<style>body{margin:0;display:grid;grid-template-columns:repeat(${columns},1fr);background:#111;color:#eee;font:14px sans-serif}
      img{width:100%;display:block}figure{margin:2px}</style>`);
    await sheet.evaluate(async (list) => {
      for (const { name, png } of list) {
        const f = document.createElement('figure'), img = new Image();
        img.src = 'data:image/png;base64,' + png;
        await img.decode();
        f.append(img, name);
        document.body.append(f);
      }
    }, shots);
    writeFileSync(out, await sheet.screenshot({ fullPage: true }));
  }
} finally {
  await browser.close();
}
times.sort((a, b) => a - b);
if (times.length) console.log(`a frame takes ${times[times.length >> 1].toFixed(1)} ms, ${times[Math.floor(times.length * 0.95)].toFixed(1)} ms at worst (over 33 ms will not play smoothly)`);
if (shots.length > 1 && new Set(shots.map((s) => s.png)).size === 1) failures.push('every seed draws the same picture: is the seed used?');
if (shots.length) console.log(`wrote ${out}: ${shots.length} seeds. Look at it.`);
for (const f of failures) console.error(`FAIL  ${f}`);
process.exit(failures.length ? 1 : 0);

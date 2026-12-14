/* rehearse.mjs: run every frame of a drawn film without making a video.
 *
 *   node rehearse.mjs [index.html] [--size 1920x1080]
 *
 * Prints the shot table, writes sounds.json from the film's sound() calls, and checks two things: that what
 * watch() names stays inside the frame, and that a frame painted by itself is the one painted after others.
 * Exit 1: a fault, or the page threw. Exit 2: it could not run. For a Blender film use render.sh --rehearse.
 *
 * It cannot see one shape drawn over another: look at the strips for that.
 * Run it in the film's folder, where playwright is installed.
 */
import { existsSync, writeFileSync } from 'node:fs';
import path from 'node:path';
import { pathToFileURL } from 'node:url';
import { flag, loadChromium, rejectUnknown } from '../../wtf-demo-video/scripts/lib.mjs';

const args = process.argv.slice(2);
rejectUnknown(args, ['size']);
const [width, height] = flag(args, 'size', '1920x1080').split('x').map(Number);
const film = path.resolve(args.find((a, k) => !a.startsWith('--') && args[k - 1] !== '--size') ?? 'index.html');
if (!existsSync(film)) { console.error(`no such page: ${film}`); process.exit(2); }
if (!(width > 0 && height > 0)) { console.error('--size takes WIDTHxHEIGHT'); process.exit(2); }

const browser = await loadChromium().launch();
let faults = 0;
const fail = (text) => { console.log(`FAIL ${text}`); faults++; };
try {
  const open = async () => {
    const page = await browser.newPage({ viewport: { width, height } });
    page.on('pageerror', (e) => { page.broke ??= e.message; });
    await page.goto(pathToFileURL(film).href);
    if (page.broke) throw new Error(`the page threw: ${page.broke}`);
    return page;
  };
  const page = await open();
  const table = await page.evaluate(() => window.ASKED && { fps: FPS, frames: FRAMES, shots: SHOTS });
  if (!table) throw new Error('not a drawn film: the page does not end with film(look, shots)');
  const { fps, frames, shots } = table, sounds = [], shotOf = [];
  for (const [name, n] of shots) {
    const start = shotOf.length;
    console.log(`SHOT ${name.padEnd(12)} ${start}-${start + n - 1}  ${(start / fps).toFixed(2)}s`);
    for (let k = 0; k < n; k++) shotOf.push({ name, n, start });
  }
  console.log(`TOTAL ${frames} frames ${fps} fps ${(frames / fps).toFixed(3)}s`);

  const cut = new Map();
  for (let f = 0; f < frames; f++) {
    // Half a frame in, so rounding cannot land on the one before.
    const said = await page.evaluate((t) => { seek(t); return ASKED; }, (f + 0.5) / fps).catch((e) => { throw new Error(`frame ${f}: ${e.message.split('\n')[0]}`); });
    for (const s of said.sounds) sounds.push({ at: Math.round((f / fps) * 1000) / 1000, ...s });
    for (const w of said.watched) if (w.cut > 0.25) {
      const key = `${shotOf[f].start} ${w.name}`;
      cut.set(key, [...(cut.get(key) ?? []), { f, share: w.cut, who: w.name }]);
    }
  }
  for (const rows of cut.values()) {
    const { name, n } = shotOf[rows[0].f], worst = rows.reduce((a, b) => (b.share > a.share ? b : a));
    if (rows.length >= Math.min(fps / 4, n / 2)) fail(`${name}: ${worst.who} is outside the frame on ${rows.length} of ${n} frames, worst at frame ${worst.f} (${(worst.f / fps).toFixed(2)}s), ${Math.round(worst.share * 100)}%`);
  }

  const shoot = async (p, f) => { await p.evaluate((t) => seek(t), (f + 0.5) / fps); return p.screenshot(); };
  for (const start of new Set(shotOf.map((s) => s.start))) {
    const f = start + Math.floor(shotOf[start].n / 2), alone = await open();
    await shoot(page, Math.max(0, f - 20));
    if (!(await shoot(page, f)).equals(await shoot(alone, f))) fail(`${shotOf[f].name}: frame ${f} depends on the frames painted before it`);
    await alone.close();
  }
  if (sounds.length) {
    writeFileSync('sounds.json', JSON.stringify({ seconds: frames / fps, events: sounds }, null, 1));
    console.log(`REHEARSED sounds.json: ${sounds.length} sounds`);
  }
  console.log(faults ? `REHEARSED faults: ${faults}` : 'REHEARSED no faults');
} catch (e) {
  console.error(e.message);
  faults++;
} finally {
  await browser.close();
}
process.exitCode = faults ? 1 : 0;

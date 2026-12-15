/* rehearse.mjs: run every frame of a drawn film without making a video.
 *
 *   node rehearse.mjs [index.html] [--size 1920x1080]
 *
 * Prints the shot table, writes sounds.json from the film's sound() and say() calls, and checks three things: that what
 * watch() names stays inside the frame, that a caption stays up for as long as its line is spoken, and that the middle
 * frame of each shot, painted by itself, is the one painted after others. Exit 1: a fault, or the page threw. Exit 2: it could not run, or no shot calls watch(). For a Blender film use render.sh --rehearse.
 *
 * It cannot see one shape drawn over another: look at the strips for that.
 * Run it in the film's folder, where playwright is installed.
 */
import { existsSync, writeFileSync } from 'node:fs';
import path from 'node:path';
import { pathToFileURL } from 'node:url';
import { flag, loadChromium, rejectUnknown, within } from '../../wtf-demo-video/scripts/lib.mjs';

const args = process.argv.slice(2);
rejectUnknown(args, ['size']);
const [width, height] = flag(args, 'size', '1920x1080').split('x').map(Number);
const film = path.resolve(args.find((a, k) => !a.startsWith('--') && args[k - 1] !== '--size') ?? 'index.html');

const stop = (text) => { console.error(text); process.exit(2); };
if (!existsSync(film)) stop(`no such page: ${film}`);
if (!(width > 0 && height > 0)) stop('--size takes WIDTHxHEIGHT');
const browser = await loadChromium().launch().catch((e) => stop(`no browser: ${e.message}`));
let faults = 0, watched = 0;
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
  if (!table) { await browser.close(); stop('not a drawn film: the page does not end with film(look, shots)'); }
  const { fps, frames, shots } = table, sounds = [], shotOf = [];
  for (const [name, n] of shots) {
    const start = shotOf.length;
    console.log(`SHOT ${name.padEnd(12)} ${start}-${start + n - 1}  ${(start / fps).toFixed(2)}s`);
    for (let k = 0; k < n; k++) shotOf.push({ name, n, start });
  }
  console.log(`TOTAL ${frames} frames ${fps} fps ${(frames / fps).toFixed(3)}s`);

  const cut = new Map(), up = {};
  for (let f = 0; f < frames; f++) {
    // Half a frame in, so rounding cannot land on the one before.
    const said = await within(10_000, 'the drawing', page.evaluate((t) => { seek(t); return ASKED; }, (f + 0.5) / fps)).catch((e) => { throw new Error(`frame ${f}: ${e.message.split('\n')[0]}`); });
    if (page.broke) throw new Error(`by frame ${f} the page threw: ${page.broke}`);   // in a promise or a timer
    for (const s of said.sounds) sounds.push({ at: Math.round((f / fps) * 1000) / 1000, ...s });
    for (const saying of new Set(said.captioned)) up[saying] = (up[saying] ?? 0) + 1;
    watched += said.watched.length;
    const worst = {};   // a name may be watched twice on one frame
    for (const w of said.watched) worst[w.name] = Math.max(worst[w.name] ?? 0, w.cut);
    for (const [who, share] of Object.entries(worst)) if (share > 0.25) {
      const key = `${shotOf[f].start} ${who}`;
      cut.set(key, [...(cut.get(key) ?? []), { f, share, who }]);
    }
  }
  for (const rows of cut.values()) {
    const { name, n } = shotOf[rows[0].f], worst = rows.reduce((a, b) => (b.share > a.share ? b : a));
    if (rows.length >= Math.min(fps / 4, n / 2)) fail(`${name}: ${worst.who} is outside the frame on ${rows.length} of ${n} frames, worst at frame ${worst.f} (${(worst.f / fps).toFixed(2)}s), ${Math.round(worst.share * 100)}%`);
  }

  const lasts = await page.evaluate(() => Object.fromEntries(Object.entries(window.VOICE ?? {}).map(([line, v]) => [line, v.seconds])));
  for (const [saying, count] of Object.entries(up)) {
    const [line] = saying.split(' '), last = Math.ceil(lasts[line] * fps);
    if (count < last - 1) fail(`${line}: its caption is up for ${count} of its ${last} frames. A line that runs on over a cut is said in both shots, counted from the film's frame: say('${line}', frame - START)`);
  }

  const shoot = async (p, f) => { await p.evaluate((t) => seek(t), (f + 0.5) / fps); return p.screenshot(); };
  for (const start of new Set(shotOf.map((s) => s.start))) {
    const f = start + Math.floor(shotOf[start].n / 2), alone = await open();
    await shoot(page, Math.max(0, f - 20));
    if (!(await shoot(page, f)).equals(await shoot(alone, f))) fail(`${shotOf[f].name}: frame ${f} depends on the frames painted before it`);
    await alone.close();
  }
  if (page.broke) throw new Error(`the page threw at the end: ${page.broke}`);
  // Written even when empty, or the sounds of an older cut would be mixed into this one.
  writeFileSync('sounds.json', JSON.stringify({ seconds: frames / fps, events: sounds }, null, 1));
  console.log(`REHEARSED sounds.json: ${sounds.length} sounds`);
  if (faults) console.log(`REHEARSED faults: ${faults}`);
  else console.log(watched ? 'REHEARSED no faults' : 'REHEARSED framing was not checked: no shot calls watch()');
} catch (e) {
  console.error(e.message);
  faults++;
} finally {
  await browser.close();
}
process.exitCode = faults ? 1 : watched ? 0 : 2;

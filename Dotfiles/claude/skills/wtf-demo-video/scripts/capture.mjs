/* capture.mjs — screenshot real states of a running app, for use as film assets.
 *
 *   node capture.mjs shots.json [--out assets] [--size 1440x900] [--dpr 2] [--dark]
 *
 * shots.json:
 *   {
 *     "base": "http://localhost:3000",
 *     "shots": [
 *       { "name": "home", "path": "/" },
 *       { "name": "search-results", "path": "/",
 *         "steps": [ { "fill": ["input[name=q]", "spring physics"] },
 *                    { "press": "Enter" },
 *                    { "waitFor": ".results" } ],
 *         "selector": "main" }
 *     ]
 *   }
 *
 * Steps run in order: click (selector), fill ([selector, text]), type ([selector,
 * text] as real keystrokes, for inputs that react to keyup), press (key), hover
 * (selector), waitFor (selector), wait (ms), shot (name). A shot step saves the viewport
 * as <name>.png and the flow carries on, so every state comes from one run and the states
 * match. Each click prints where the pointer was, in CSS px of the viewport, for the
 * film's cursor to aim at. "selector" crops the shot to one
 * element; "fullPage": true captures the whole scroll height, for a camera pan;
 * otherwise the viewport is captured. "cutout": 40 with a selector writes the element
 * alone on transparency as <name>.png, with a 40px margin for its shadow, and the same
 * viewport without it as <name>-empty.png, and prints where the one sits in the other,
 * so the element can leave its place and come back. All shots share one browser
 * context, so a login step in an early shot carries over to later ones.
 *
 * A failing shot is reported and skipped; the rest still run. Exits 1 if any failed.
 * Requires playwright installed in the working directory (see render.mjs).
 */
import { mkdirSync, readFileSync } from 'node:fs';
import path from 'node:path';
import { loadChromium, flag as argFlag, rejectUnknown } from './lib.mjs';

const args = process.argv.slice(2);
const flag = (name, dflt) => argFlag(args, name, dflt);
rejectUnknown(args, ['out', 'size', 'dpr', 'dark']);
const chromium = loadChromium();
const list = args[0];
if (!list || list.startsWith('--')) {
  console.error('usage: node capture.mjs shots.json [--out assets] [--size 1440x900] [--dpr 2] [--dark]');
  process.exit(2);
}
const { base = '', shots } = JSON.parse(readFileSync(list, 'utf8'));
// Each name is an output file, so a missing or repeated one would overwrite another shot.
const names = shots.flatMap((s) => [
  ...(Array.isArray(s.steps) ? s.steps : []).filter((step) => step?.shot !== undefined).map((step) => step.shot),
  ...(s.cutout != null && s.name ? [s.name, `${s.name}-empty`] : [s.name]),
]);
// macOS ignores case in file names.
const files = names.map((n) => n && path.normalize(String(n)).toLowerCase());
const bad = files.findIndex((n, i) => !n || files.indexOf(n) !== i);
if (bad >= 0) {
  console.error(names[bad] ? `shot names "${names[files.indexOf(files[bad])]}" and "${names[bad]}" would write the same file` : 'every shot needs a "name"');
  process.exit(2);
}
const badCut = shots.find((s) => s.cutout != null && !(Number.isFinite(s.cutout) && s.cutout >= 0 && s.selector && !s.fullPage));
if (badCut) {
  console.error(`shot "${badCut.name}": "cutout" is a margin in px, and needs a "selector" and no "fullPage"`);
  process.exit(2);
}
const outDir = flag('out', 'assets');
const [width, height] = flag('size', '1440x900').split('x').map(Number);
const dpr = Number(flag('dpr', 2));
mkdirSync(outDir, { recursive: true });

/* Returns where the cutout sits in the empty shot, in CSS px. */
async function cutOut(page, { selector, cutout: margin }, file, emptyFile) {
  const el = page.locator(selector).first();
  await el.scrollIntoViewIfNeeded();
  // The styles below are the document's, and do not reach into a shadow root.
  if (!(await el.evaluate((e) => { e.setAttribute('data-cutout', ''); return e.getRootNode() === document; }))) throw new Error(`${selector} is inside a web component; cut out the component instead`);
  const b = await el.boundingBox();
  if (!b) throw new Error(`${selector} is not visible`);
  // Whole pixels, so the cutout lines up exactly when it is put back.
  const x = Math.max(0, Math.floor(b.x - margin)), y = Math.max(0, Math.floor(b.y - margin));
  const right = Math.min(width, Math.ceil(b.x + b.width + margin)), bottom = Math.min(height, Math.ceil(b.y + b.height + margin));
  if (b.x < 0 || b.y < 0 || b.x + b.width > width || b.y + b.height > height) throw new Error(`${selector} does not fit in the ${width}x${height} viewport`);
  const clip = { x, y, width: right - x, height: bottom - y };
  // Descendants the page hides itself stay hidden: only the element is forced visible.
  const alone = await page.addStyleTag({ content: 'html,body{background:none!important}body,body::before,body::after,body *:not([data-cutout],[data-cutout] *){visibility:hidden!important}[data-cutout]{visibility:visible!important}[data-cutout]::backdrop{background:none!important;backdrop-filter:none!important}' });
  await page.screenshot({ path: file, animations: 'disabled', clip, omitBackground: true });
  await alone.evaluate((e) => e.remove());
  await page.addStyleTag({ content: '[data-cutout]{opacity:0!important}' });
  await page.screenshot({ path: emptyFile, animations: 'disabled' });
  return clip;
}

/* A frame reports positions from its own corner, inside the border and padding of its element. */
async function inViewport(frame, x, y) {
  if (frame.parentFrame()) {
    const el = await frame.frameElement();
    const b = await el.boundingBox();
    const f = await el.evaluate((e) => { const s = getComputedStyle(e); return { x: e.clientLeft + parseFloat(s.paddingLeft), y: e.clientTop + parseFloat(s.paddingTop), w: e.offsetWidth, h: e.offsetHeight }; });
    // The box is measured after any CSS scale, and the rest before it.
    x = b.x + (f.x + x) * b.width / f.w;
    y = b.y + (f.y + y) * b.height / f.h;
  }
  return `${Math.round(x)},${Math.round(y)}`;
}

let pointer;
/* Prints where the click lands. A page that had to scroll to it no longer matches an earlier shot. */
async function click(page, selector) {
  const el = page.locator(selector).first();
  const before = await el.boundingBox();
  await el.scrollIntoViewIfNeeded();
  const b = await el.boundingBox();
  pointer = null;
  await el.click();
  const at = await pointer;
  if (at) console.log(`click ${selector}  at ${at}${before?.x === b?.x && before?.y === b?.y ? '' : '  (scrolled to reach it)'}`);
}

const browser = await chromium.launch();
const context = await browser.newContext({
  viewport: { width, height }, deviceScaleFactor: dpr,
  colorScheme: args.includes('--dark') ? 'dark' : 'light',
});
// Asked of the page: Playwright does not always click the middle of an element.
await context.exposeBinding('__capturePointer', ({ frame }, x, y) => { pointer = inViewport(frame, x, y).catch(() => null); });
await context.addInitScript(() => addEventListener('mousedown', (e) => window.__capturePointer(e.clientX, e.clientY), true));
context.setDefaultTimeout(10000); // a mistyped selector fails in 10s, not 30
let failed = 0;
for (const shot of shots) {
  const page = await context.newPage();
  try {
    await page.goto(new URL(shot.path || '/', base || undefined).href, { waitUntil: 'load' });
    for (const [i, step] of (shot.steps || []).entries()) {
      try {
        if (step.shot && Object.keys(step).length > 1) throw new Error('"shot" needs a step of its own');
        if (step.click) await click(page, step.click);
        else if (step.fill) await page.fill(step.fill[0], step.fill[1]);
        else if (step.type) await page.locator(step.type[0]).pressSequentially(step.type[1], { delay: 60 });
        else if (step.press) await page.keyboard.press(step.press);
        else if (step.hover) await page.hover(step.hover);
        else if (step.waitFor) await page.waitForSelector(step.waitFor);
        else if (step.wait) await page.waitForTimeout(step.wait);
        else if (step.shot) {
          const file = path.join(outDir, `${step.shot}.png`);
          await page.screenshot({ path: file, animations: 'disabled' });
          console.log(`ok    ${file}`);
        } else throw new Error('unknown step');
      } catch (e) {
        // Playwright's first line rarely names the selector, so name the step.
        throw new Error(`step ${i + 1} ${JSON.stringify(step)}: ${e.message.split('\n')[0]}`);
      }
    }
    // A blinking caret or a half-finished transition would otherwise be baked into the asset.
    await page.addStyleTag({ content: '*,*::before,*::after{transition:none!important;animation:none!important;caret-color:transparent!important}' });
    const file = path.join(outDir, `${shot.name}.png`);
    if (shot.cutout != null) {
      const emptyFile = path.join(outDir, `${shot.name}-empty.png`);
      const c = await cutOut(page, shot, file, emptyFile);
      console.log(`ok    ${file}  ${c.width}x${c.height} at ${c.x},${c.y} in ${emptyFile}`);
      continue;
    }
    if (shot.selector) await page.locator(shot.selector).first().screenshot({ path: file, animations: 'disabled' });
    else await page.screenshot({ path: file, animations: 'disabled', fullPage: !!shot.fullPage });
    console.log(`ok    ${file}`);
  } catch (e) {
    failed++;
    console.error(`FAIL  ${shot.name}: ${e.message.split('\n')[0]}`);
  } finally {
    await page.close();
  }
}
await browser.close();
process.exitCode = failed ? 1 : 0;

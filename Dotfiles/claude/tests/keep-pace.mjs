/* keep-pace.mjs PAGE WIDTH: feed a live page made-up frame times at phone size, and check that it draws fewer pixels
   when slow and more when fast. WIDTH is the canvas width it should open with. Run where playwright is installed. */
import { createRequire } from 'node:module';
import { pathToFileURL } from 'node:url';
const { chromium } = createRequire(pathToFileURL(process.cwd() + '/'))('playwright');
const [page_, opens] = process.argv.slice(2), bad = [];
const browser = await chromium.launch();
const page = await browser.newPage({ viewport: { width: 390, height: 844 }, deviceScaleFactor: 3 });
page.on('pageerror', (e) => bad.push(e.message));
await page.addInitScript(() => {
  Object.defineProperty(navigator, 'webdriver', { get: () => false });   // the page only adapts for a person
  let queue = [], at = 0;
  window.requestAnimationFrame = (f) => queue.push(f);
  window.run = (seconds, rate) => {
    for (let n = seconds * rate; n > 0; n--) { at += 1000 / rate; const now = queue; queue = []; now.forEach((f) => f(at)); }
    return document.querySelector('canvas').width;
  };
});
await page.goto(pathToFileURL(page_).href);
const run = (seconds, rate) => page.evaluate(([s, r]) => window.run(s, r), [seconds, rate]);
const check = (ok, what) => { if (!ok) bad.push(what); };
const start = await run(5, 60);
check(start === Number(opens), `opened at ${start}, wanted ${opens}`);
check(await run(10, 35) === start, 'changed at a fair 35 frames a second');
const down = await run(4, 20);
check(down < start, `still ${down} wide after 4 slow seconds`);
const floor = await run(60, 8);
check(floor === 390, `${floor} wide at its lowest, wanted one pixel per CSS pixel`);
const up = await run(90, 60);
check(up === start, `came back to ${up}, not ${start}`);
const again = await run(4, 20), held = await run(60, 60);
check(held === again && again < start, `went back to ${held} after ${again} had to be chosen twice`);
const size = async (width, height) => { await page.setViewportSize({ width, height }); await page.waitForFunction(([w, h]) => innerWidth === w && innerHeight === h, [width, height]); await page.evaluate(() => window.dispatchEvent(new Event('resize'))); };
await size(390, 780);
check(await run(1, 60) === again, 'the address bar going away made it start again');
await size(380, 780);
const fresh = await run(1, 60);
check(fresh > again, `still ${fresh} wide after the window changed width`);
const crawl = await run(60, 0.7);
check(crawl === 380, `${crawl} wide at less than a frame a second`);
await browser.close();
console.log(bad.length ? bad.join('\n') : `${start} down to ${floor}`);
process.exitCode = bad.length ? 1 : 0;

#!/usr/bin/env node
/* check.mjs: measure a rendered page and photograph it.
 *
 *   node check.mjs <url | file.html> [--out shots] [--widths 1440,1366,768,390] [--dark]
 *        [--browser chromium | webkit | firefox] [--search]
 *
 * At every width it scrolls the page, saves one screenshot per screenful and one of the whole
 * page, and reports:
 *
 *   overflow  the page scrolls sideways; without --widths, also looked for every 40px from 320 to 1920
 *   text      text spilling out of its box or over other text (~/.claude/scripts/text-fit.js)
 *   contrast  text below WCAG AA: 4.5:1, or 3:1 when large. Over a picture or gradient, when a tenth of the lettering is
 *   image     an image that did not load
 *   error     an uncaught exception in the page
 *   tap       phone widths only: a target under 24x24 with no clear space round it (WCAG 2.5.8)
 *   focus     first width only, walking with Tab: a stop where focus changes nothing on screen, and
 *             things that show a pointer cursor and cannot be reached
 *   motion    first width only, loaded again by someone who asks for less motion: what still moves, and text
 *             left see-through
 *   search    with --search, for a page strangers should find: what keeps it out of search results or
 *             makes it hard to understand there
 *
 * 1366 is a small laptop, 768px tall: its first screenshot shows what falls below the first screen there.
 *
 * Where a scene stays put while the page scrolls under it, it stops every half screen, and measures each caption where it showed.
 *
 * What it could not measure is listed as "not checked", and is not a pass: text over a video, or inside an
 * svg or a shadow root, for example. It does not see hover, open menus, other states, placeholders or canvas text.
 *
 * Requires playwright in the working directory: npm i -D playwright && npx playwright install chromium
 * Exits 0 when nothing was found, 1 with findings, 2 when it could not be checked to the end, 64 when
 * called wrongly.
 */
import { mkdirSync, mkdtempSync, rmSync, statSync } from 'node:fs';
import { createRequire } from 'node:module';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const PHONE = 600;      // widths up to this are emulated as a touch phone
const TAB = process.platform === 'darwin' && process.argv.includes('webkit') ? 'Alt+Tab' : 'Tab';   // Safari's Tab skips links and buttons
const MAX_STOPS = 80;   // Tab stops before the focus walk gives up
const MAX_LOOKS = 40;   // places to stop and photograph what is behind text, at each width
const MAX_SCREENS = 60; // screenshots of one page at one width
const SETTLE = 1200;    // ms for a scene that eases after the scrollbar to arrive
const MAX_PARTS = 12;   // Tab presses inside one control, such as a date's day, month and year, before it counts as a trap

const usage = (why) => {
  console.error(`${why}\nusage: check.mjs <url | file.html> [--out dir] [--widths 1440,1366,768,390] [--dark] [--browser chromium|webkit|firefox] [--search]`);
  process.exit(64);
};
const opts = { out: 'shots', widths: '', dark: false, search: false, browser: 'chromium' };
let target;
for (let i = 2; i < process.argv.length; i++) {
  const a = process.argv[i];
  if (a === '--dark' || a === '--search') opts[a.slice(2)] = true;
  else if (a === '--out' || a === '--widths' || a === '--browser') {
    const value = process.argv[++i];
    if (!value || value.startsWith('--')) usage(`${a} needs a value`);
    opts[a.slice(2)] = value;
  }
  else if (a.startsWith('--') || target) usage(`unexpected argument ${a}`);
  else target = a;
}
if (!target) usage('no page given');
const widths = (opts.widths || '1440,1366,768,390').split(',').map(Number);
if (!widths.every((w) => Number.isInteger(w) && w >= 200)) usage(`bad --widths ${opts.widths}`);
if (!['chromium', 'webkit', 'firefox'].includes(opts.browser)) usage(`no such browser: ${opts.browser}`);
const isUrl = /^(https?|file):/.test(target);
if (!isUrl && !statSync(target, { throwIfNoEntry: false })?.isFile()) usage(`not a file: ${target}`);
const url = isUrl ? target : pathToFileURL(resolve(target)).href;

let reported = false;
const cannot = (why) => { console.error(`${why}\n${reported ? 'only what is listed above was checked' : 'nothing was checked'}`); process.exit(2); };
let engine;
try {
  // From the working directory: this script's own directory has no node_modules.
  engine = createRequire(pathToFileURL(process.cwd() + '/'))('playwright')[opts.browser];
} catch (e) {
  cannot(`playwright did not load here (${e.message.split('\n')[0]})\nrun: npm i -D playwright && npx playwright install ${opts.browser}`);
}
const textFit = fileURLToPath(new URL('../../../scripts/text-fit.js', import.meta.url));

/* Runs in the page. How far it scrolls sideways, which is not at all where the window itself clips that way: the root's
 * overflow decides, or the body's where the root has none. */
function sideways() {
  const root = document.documentElement;
  const [own, body] = [root, document.body].map((el) => getComputedStyle(el).overflowX);
  return /^(hidden|clip)$/.test(own === 'visible' ? body : own) ? 0 : root.scrollWidth - root.clientWidth;
}

/* Runs in the page. The boxes that fill most of the window and stay put while the page scrolls. An empty one is only a backdrop,
 * and so is a fixed one with only a background picture. */
function stages() {
  return [...document.body.querySelectorAll('*')].filter((el) => {
    const { position } = getComputedStyle(el);
    if (!/^(sticky|fixed)$/.test(position) || !el.checkVisibility({ opacityProperty: true, visibilityProperty: true })) return false;
    const r = el.getBoundingClientRect();
    if (r.height < innerHeight / 2 || r.width < innerWidth / 2 || r.top >= innerHeight / 2 || r.bottom <= innerHeight / 2) return false;
    return el.innerText?.trim() || [el, ...el.querySelectorAll('*')].some((e) => e.matches('canvas,svg,img,video,iframe') || e.shadowRoot
      || (position === 'sticky' && getComputedStyle(e).backgroundImage.includes('url(')));
  });
}

/* Runs in the page at each stop. Remembers which text showed and where it was clearest, as some hides again when scrolled past.
 * One element can hold a scene's captions in turn, so each has its own note. A number that counts up is one caption, until its colour changes. */
function noteText() {
  window.checkSeen ??= new Map();
  const pinned = window.checkStages();
  // Text in a box that scrolls by itself is reached by scrolling that box, so the page's own scroll position says nothing.
  const heldBy = (stage, el) => {
    if (!stage.contains(el)) return false;
    for (let a = el; a !== stage.parentElement; a = a.parentElement) {
      if (/auto|scroll/.test(getComputedStyle(a).overflow) && (a.scrollHeight > a.clientHeight + 1 || a.scrollWidth > a.clientWidth + 1)) return false;
    }
    return true;
  };
  const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
  for (let n = walker.nextNode(); n; n = walker.nextNode()) {
    const el = n.parentElement;
    if (!n.textContent.trim() || !el.checkVisibility({ opacityProperty: true, visibilityProperty: true })) continue;
    let shows = 1;
    for (let a = el; a; a = a.parentElement) shows *= Number(getComputedStyle(a).opacity);
    const r = el.getBoundingClientRect(), x = r.left + r.width / 2, y = r.top + r.height / 2;
    if (x < 0 || y < 0 || x > innerWidth || y > innerHeight) shows = 0;
    if (!window.checkSeen.has(el)) window.checkSeen.set(el, new Map());
    const notes = window.checkSeen.get(el), caption = n.textContent.trim().replace(/\d+/g, getComputedStyle(el).color), note = notes.get(caption);
    if (shows > (note?.shows ?? -1) + 0.01) notes.set(caption, { shows, y: scrollY, pinned: pinned.some((s) => heldBy(s, el)) });
    else if (note.shows - shows < 0.01 && note.y !== scrollY) note.steady = true;   // as clear as it gets, not caught part way through a fade
  }
}

/* Runs in the page. With here, it measures only the contrast of the text set aside for this scroll position, and does not scroll. */
function measure({ phone, extra, first: firstWidth, here }) {
  const found = [], skipped = {}, later = new Set();
  const skip = (why, what) => { (skipped[why] ??= []).push(what); };
  const words = (el) => (el.innerText ?? el.textContent).trim();   // an svg's elements have no innerText
  const isButton = (el) => el.matches('input[type=submit],input[type=reset],input[type=button]');
  const name = (el) => {
    const id = el.id ? `#${el.id}` : el.classList.length ? `.${el.classList[0]}` : '';
    const text = (words(el) || (isButton(el) && el.value) || el.getAttribute('aria-label') || el.labels?.[0]?.innerText || '').replace(/\s+/g, ' ').trim().slice(0, 40);
    return `${el.tagName.toLowerCase()}${id}${text ? ` "${text}"` : ''}`;
  };
  const shown = (el) => el.checkVisibility({ opacityProperty: true, visibilityProperty: true });
  const root = document.documentElement;

  // A canvas pixel turns any colour the browser can print, oklch() included, into 0-255 RGB and 0-1 alpha.
  const ctx = Object.assign(document.createElement('canvas'), { width: 1, height: 1 }).getContext('2d', { willReadFrequently: true });
  const cache = {};
  const rgba = (c) => cache[c] ??= (() => {
    ctx.clearRect(0, 0, 1, 1); ctx.fillStyle = c; ctx.fillRect(0, 0, 1, 1);
    const [r, g, b, a] = ctx.getImageData(0, 0, 1, 1).data;
    return [r, g, b, a / 255];
  })();
  const over = (top, under) => [0, 1, 2].map((i) => top[i] * top[3] + under[i] * (1 - top[3]));
  const light = (c) => c.map((v) => v / 255).map((v) => (v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4))
    .reduce((n, v, i) => n + v * [0.2126, 0.7152, 0.0722][i], 0);
  const hex = (c) => '#' + c.map((v) => Math.round(v).toString(16).padStart(2, '0')).join('');
  // elementsFromPoint() leaves out anything with pointer-events: none, such as an overlay.
  const style = document.head.appendChild(document.createElement('style'));
  style.textContent = '*{pointer-events:auto!important;scroll-behavior:auto!important}';
  const sheet = document.body.appendChild(document.createElement('i'));
  sheet.style.background = 'Canvas';
  const canvas = over(rgba(getComputedStyle(document.body).backgroundColor), rgba(getComputedStyle(sheet).backgroundColor));
  sheet.remove();

  const painted = (cs) => cs.backgroundImage !== 'none';
  const pseudo = (el) => ['::before', '::after'].some((p) => {
    const cs = getComputedStyle(el, p);
    return cs.content !== 'none' && cs.position === 'absolute' && (painted(cs) || rgba(cs.backgroundColor)[3] > 0) && parseFloat(cs.width) > 40 && parseFloat(cs.height) > 10;
  });
  // What is painted behind a point of el, from the bottom up, or null where a picture, gradient or pseudo-element is in the way.
  const behind = (el, x, y, faded) => {
    const stack = document.elementsFromPoint(x, y), at = stack.indexOf(el);
    if (at < 0) return null;
    const layers = [];
    for (const e of stack.slice(at)) {
      const cs = getComputedStyle(e), bg = rgba(cs.backgroundColor);
      if (/^(img|video|canvas|svg|picture|iframe|path|rect|image)$/i.test(e.tagName) || painted(cs) || (e !== el && pseudo(e))) return null;
      if (bg[3] > 0) layers.push({ el: e, color: bg });
      if (bg[3] === 1 && !faded.some((a) => a.contains(e))) break;
    }
    return layers.reverse();
  };
  // opacity fades an element's background and text together, so each faded ancestor is painted whole and then mixed in.
  const flatten = (layers, [group, ...inner], under = canvas) => {
    const paint = (list) => list.reduce((c, layer) => over(layer.color, c), under);
    if (!group) return paint(layers);
    const below = paint(layers.filter((layer) => !group.contains(layer.el)));
    const whole = flatten(layers.filter((layer) => group.contains(layer.el)), inner, below);
    return over([...whole, Number(getComputedStyle(group).opacity)], below);
  };

  const fades = (a) => Number(getComputedStyle(a).opacity) < 0.99;   // an eased fade stops just short of 1
  const seeThrough = (el) => { for (let a = el; a; a = a.parentElement) if (fades(a)) return true; return false; };
  const pairs = {}, pictured = [];
  const judge = (el, first) => {
    const box = el.getBoundingClientRect();
    if (!first() || box.width < 2 || box.height < 2) return;
    // Centring a box wider than the window can leave its text outside.
    let r = first();
    if (here === undefined) for (const inline of ['center', 'start', 'end']) {
      el.scrollIntoView({ block: 'center', inline });
      r = first();
      const mid = r.left + r.width / 2;
      if (mid > 0 && mid < root.clientWidth) break;
    }
    for (let a = el; a; a = a.parentElement) {
      const s = getComputedStyle(a);
      if (s.mixBlendMode !== 'normal' || s.filter !== 'none') { skip('contrast of text with a filter or a blend mode', name(el)); return; }
    }
    const cs = getComputedStyle(el);
    const faded = [];   // outermost first
    for (let a = el; a; a = a.parentElement) if (fades(a)) faded.unshift(a);
    const layers = behind(el, r.left + r.width / 2, r.top + r.height / 2, faded);
    const ink = rgba(cs.webkitTextFillColor || cs.color);
    const size = parseFloat(cs.fontSize), need = size >= 24 || (size >= 18.66 && Number(cs.fontWeight) >= 700) ? 3 : 4.5;
    if (!layers && ink[3] > 0 && faded.every((a) => a === el && !painted(cs) && rgba(cs.backgroundColor)[3] === 0)) {
      const stack = document.elementsFromPoint(r.left + r.width / 2, r.top + r.height / 2), under = stack.slice(Math.max(stack.indexOf(el), 0));
      const solid = under.findIndex((e) => rgba(getComputedStyle(e).backgroundColor)[3] === 1 && !seeThrough(e));
      if (solid >= 0) under.length = solid + 1;   // nobody sees what is under it
      if (under.some((e) => /^(video|iframe)$/i.test(e.tagName))) { skip('contrast over a video or a frame', name(el)); return; }
      // A screenshot puts an endless animation back to its start, so the pictures would not show this one.
      if (document.getAnimations().some((a) => a.effect?.getComputedTiming().iterations === Infinity && under.some((e) => e === a.effect.target || a.effect.target?.contains(e)))) {
        skip('contrast over something that moves', name(el));
        return;
      }
      if (parseFloat(cs.webkitTextStrokeWidth) > 0) { skip('contrast of outlined text over a picture', name(el)); return; }
      el.dataset.checkPictured = pictured.length;
      pictured.push({ name: name(el), need, shows: Number(cs.opacity), ink: [...ink.slice(0, 3), ink[3] * Number(cs.opacity)], hex: hex(ink.slice(0, 3)) });
      return;
    }
    if (!layers || ink[3] === 0) { skip('contrast over a picture, a gradient or another element', name(el)); return; }
    const bg = flatten(layers, faded), fg = flatten([...layers, { el, color: ink }], faded), [hi, lo] = [light(fg), light(bg)].sort((a, b) => b - a);
    const ratio = (hi + 0.05) / (lo + 0.05);
    if (ratio >= need) return;
    const pair = pairs[`${hex(fg)} on ${hex(bg)}`] ??= { ratio, need, n: 0, sample: name(el) };
    pair.n++;
    pair.need = Math.max(pair.need, need);
  };
  const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
  const seen = new Set();
  for (let n = walker.nextNode(); n; n = walker.nextNode()) {
    const el = n.parentElement;
    if (!n.textContent.trim() || seen.has(el) || el.closest('script,style,noscript,:disabled,[aria-disabled=true]') || window.textFit.forReaders(el)) continue;
    seen.add(el);
    const notes = [...window.checkSeen.get(el)?.values() ?? []], came = notes.filter((note) => note.shows);
    if (here === undefined) {
      if ((came.length ? came : notes).some((note) => note.pinned || !shown(el))) {
        for (const note of came) { later.add(note.y); note.later = true; }
        if (!came.length) skip('contrast of text that never came into the window', name(el));
        continue;
      }
    } else {
      const note = came.find((one) => one.later && one.y === here);
      if (!note) continue;
      const r = el.getBoundingClientRect(), y = r.top + r.height / 2;
      if (!shown(el) || y < 0 || y > innerHeight) { skip('contrast of text that had hidden again', name(el)); continue; }
      if (note.shows < 0.99 && !note.steady) { skip('contrast of text only seen part way through a fade', name(el)); continue; }
    }
    if (!shown(el)) continue;
    if (el.closest('svg')) { skip('contrast of text in an svg', name(el)); continue; }
    const range = document.createRange();
    range.selectNodeContents(n);
    judge(el, () => [...range.getClientRects()].find((r) => r.width > 2 && r.height > 2));
  }
  // What a field holds is not a text node.
  for (const el of here !== undefined ? [] : document.querySelectorAll('input:not([type=hidden],[type=checkbox],[type=radio],[type=range],[type=color],[type=file],[type=image]),textarea,select')) {
    if ((isButton(el) || el.value) && !el.matches(':disabled,[aria-disabled=true]') && shown(el)) judge(el, () => el.getBoundingClientRect());
  }

  if (here !== undefined) { style.remove(); return { pairs, skipped, pictured }; }

  const TARGETS = 'a[href],button,input:not([type=hidden]),select,textarea,summary,[role=button],[role=link],[role=tab],[role=checkbox],[role=radio],[role=switch],[role=menuitem]';
  scrollTo(0, 0);
  if (extra > 1) {
    const clipped = (el) => {
      for (let a = el.parentElement; a && a !== document.body; a = a.parentElement) if (getComputedStyle(a).overflowX !== 'visible') return true;
      return false;
    };
    const edge = (el) => el.getBoundingClientRect().right + scrollX;
    const wide = [...document.body.querySelectorAll('*')].filter((el) => shown(el) && edge(el) > root.clientWidth + 1 && !clipped(el));
    const worst = wide.sort((a, b) => edge(b) - edge(a))[0];
    found.push(['overflow', `the page scrolls ${extra}px sideways${worst ? `; furthest out is ${name(worst)}` : ''}`]);
  }

  for (const img of document.images) {
    const src = img.getAttribute('src') || '(no src)';
    if (!shown(img) || (img.complete && img.naturalWidth)) continue;   // a picture half sent already has a width
    if (img.complete) found.push(['image', `did not load: ${src}`]);
    else skip('an image that was still loading', src);
  }
  if (phone) {
    const targets = [...document.querySelectorAll(TARGETS)].filter((el) => !el.matches(':disabled')).map((el) => {
      // A label is part of its control's target, and all of it when the control itself is hidden.
      const boxes = [el, ...(el.labels ?? [])].filter(shown).map((e) => e.getBoundingClientRect()).filter((r) => r.width > 2 && r.height > 2);
      if (!boxes.length) return null;
      const l = Math.min(...boxes.map((r) => r.left)), t = Math.min(...boxes.map((r) => r.top));
      const r = Math.max(...boxes.map((b) => b.right)), b = Math.max(...boxes.map((x) => x.bottom));
      return { el, l, t, r, b, x: (l + r) / 2, y: (t + b) / 2, small: r - l < 23.5 || b - t < 23.5 };
    }).filter(Boolean);
    const inSentence = (el) => getComputedStyle(el).display === 'inline' && words(el.parentElement).length > words(el).length + 3
      && [...el.parentElement.childNodes].some((c) => c.nodeType === 3 && c.textContent.trim().length > 2);
    for (const a of targets.filter((t) => t.small && !inSentence(t.el))) {
      const crowd = targets.find((b) => b !== a && !a.el.contains(b.el) && !b.el.contains(a.el) && (b.small
        ? Math.hypot(a.x - b.x, a.y - b.y) < 24
        : Math.hypot(a.x - Math.max(b.l, Math.min(a.x, b.r)), a.y - Math.max(b.t, Math.min(a.y, b.b))) < 12));
      if (crowd) found.push(['tap', `${name(a.el)} is ${Math.round(a.r - a.l)}x${Math.round(a.b - a.t)} and too close to ${name(crowd.el)}`]);
    }
  }
  if (firstWidth) {
    // A role alone takes no focus. Tabs, radios and menu items are let off: arrow keys move between them.
    const reach = 'a[href],button,input,select,textarea,summary,label,[tabindex]:not([tabindex="-1"]),[contenteditable],[role=tab],[role=radio],[role=menuitem]';
    for (const el of document.body.querySelectorAll('*')) {
      if (getComputedStyle(el).cursor !== 'pointer' || getComputedStyle(el.parentElement).cursor === 'pointer' || !shown(el)) continue;
      if (!el.closest(reach) && !el.querySelector(reach)) found.push(['focus', `${name(el)} looks clickable and the keyboard cannot reach it`]);
    }
  }
  style.remove();
  for (const el of document.querySelectorAll('iframe')) skip('the contents of an iframe', name(el));
  for (const el of document.querySelectorAll('*')) if (el.shadowRoot) skip('the contents of a shadow root', name(el));
  return { found, pairs, skipped, pictured, later: [...later].sort((a, b) => a - b) };
}

/* Contrast of text over a picture or gradient, from screenshots. Two with the text in different loud colours differ only
 * where the letters are, and one without it shows what is behind them there. Two with its box filled show whether
 * anything in front dims it: the soft edges of thin letters would look dimmed by themselves. budget is shared by every call at one width. */
async function overPictures(page, list, budget, stay = false) {
  const skipped = {}, groups = {};
  const skip = (why, i) => { (skipped[why] ??= []).push(list[i].name); };
  let left = list.map((_, i) => i);
  if (!left.length) return { groups, skipped };
  const reader = await page.context().newPage();   // the page's own scripts cannot get at this one
  const style = await page.addStyleTag({ content: '/**/' });
  const shoot = async (ink, box) => {
    await style.evaluate((el, [c, box]) => {
      el.textContent = `*{-webkit-text-fill-color:transparent!important;transition:none!important;scroll-behavior:auto!important}[data-check-now]{-webkit-text-fill-color:${c}!important${box ? `;background:${box}!important` : ''}}`;
    }, [ink, box]);
    return (await page.screenshot({ animations: 'disabled' })).toString('base64');
  };
  for (; left.length && budget.looks > 0; budget.looks--) {
    // One that overlaps another waits for a later look, or a cover with words of its own would be filled as well.
    const boxes = await page.evaluate(({ ids, stay }, now = []) => ids.map((i, k) => {
      if (!k) for (const old of document.querySelectorAll('[data-check-now]')) delete old.dataset.checkNow;
      const el = document.querySelector(`[data-check-pictured="${i}"]`);
      if (!el) return { i, rects: [] };
      if (!k && !stay) el.scrollIntoView({ block: 'center', inline: 'center', behavior: 'instant' });
      const own = [...el.childNodes].filter((n) => n.nodeType === 3 && n.textContent.trim()).flatMap((n) => {
        const range = document.createRange();
        range.selectNodeContents(n);
        return [...range.getClientRects()];
      });
      const rects = (own.length ? own : [el.getBoundingClientRect()]).map((b) => [b.left, b.top, b.right, b.bottom]);
      const inside = rects.every(([l, t, r, b]) => l >= 0 && t >= 0 && r <= innerWidth && b <= innerHeight);
      const a = el.getBoundingClientRect();
      if (k && (!inside || now.some((b) => a.left < b.right && b.left < a.right && a.top < b.bottom && b.top < a.bottom))) return null;
      now.push(a);
      el.dataset.checkNow = '';
      return { i, rects };
    }).filter(Boolean), { ids: left, stay });
    const first = left[0], shots = [];
    for (const ink of ['transparent', '#f0f', '#0f0', 'transparent']) shots.push(await shoot(ink));
    for (const box of ['#f0f', '#0f0']) shots.push(await shoot('transparent', box));
    const results = await reader.evaluate(async ({ shots, boxes, list, wide }) => {
      const [bare, pink, green, again, pinkBox, greenBox] = await Promise.all(shots.map(async (data) => {
        const img = new Image();
        img.src = `data:image/png;base64,${data}`;
        await img.decode();
        const ctx = Object.assign(document.createElement('canvas'), { width: img.width, height: img.height }).getContext('2d', { willReadFrequently: true });
        ctx.drawImage(img, 0, 0);
        return ctx.getImageData(0, 0, img.width, img.height);
      }));
      const { width: W, height: H } = bare, scale = W / wide;
      const light = (c) => c.map((v) => v / 255).map((v) => (v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4))
        .reduce((n, v, i) => n + v * [0.2126, 0.7152, 0.0722][i], 0);
      const apart = (a, b, at) => Math.abs(a.data[at] - b.data[at]) + Math.abs(a.data[at + 1] - b.data[at + 1]) + Math.abs(a.data[at + 2] - b.data[at + 2]);
      return boxes.map(({ i, rects }) => {
        const letters = new Map();
        const full = 765 * list[i].shows * 0.95;   // pink and green are 765 apart
        let moved = 0, seen = 0, most = 0, dimmed = 0, mostDimmed = 0;
        for (const rect of rects) {
          const [l, t, r, b] = rect.map((v) => v * scale);
          for (let y = Math.max(0, Math.floor(t)); y < Math.min(H, b); y++) for (let x = Math.max(0, Math.floor(l)); x < Math.min(W, r); x++) {
            const at = (y * W + x) * 4, d = apart(pink, green, at);
            seen++;
            if (apart(bare, again, at) > 12) moved++;
            if (d > 30) letters.set(at, d);
            most = Math.max(most, d);
            if (d > 30 && apart(pinkBox, greenBox, at) < full) { dimmed++; mostDimmed = Math.max(mostDimmed, d); }
          }
        }
        if (moved > seen / 100) return { i, why: 'contrast over something that moves' };
        // Letters at full strength there are in front of what hides the box, such as a ::before behind the text.
        if (dimmed > letters.size / 20 && mostDimmed < full) return { i, why: 'contrast of text that something covers' };
        const { ink, need } = list[i], ratios = [];
        for (const [at, d] of letters) {
          if (d < most / 2) continue;   // the soft edge of a letter
          const under = [...bare.data.slice(at, at + 3)], fg = under.map((v, k) => ink[k] * ink[3] + v * (1 - ink[3]));
          const [hi, lo] = [light(fg), light(under)].sort((p, q) => q - p);
          ratios.push((hi + 0.05) / (lo + 0.05));
        }
        if (!ratios.length) return { i, why: 'contrast of text that something covers' };
        ratios.sort((p, q) => p - q);
        return { i, low: ratios.filter((v) => v < need).length / ratios.length, worst: ratios[Math.floor(ratios.length / 50)] };
      });
    }, { shots, boxes, list, wide: await page.evaluate(() => innerWidth) });
    for (const { i, why, low, worst } of results) {
      if (why && i !== first) continue;   // it may do better in the middle of the window
      left = left.filter((n) => n !== i);
      if (why) { skip(why, i); continue; }
      if (low < 0.1) continue;
      const group = groups[`${list[i].hex} ${list[i].need}`] ??= { ...list[i], low: 0, n: 0 };
      group.n++;
      if (low > group.low) Object.assign(group, { low, worst, name: list[i].name });
    }
  }
  for (const i of left) skip(`contrast over a picture, past the first ${MAX_LOOKS} places`, i);
  await style.evaluate((el) => {
    el.remove();
    for (const old of document.querySelectorAll('[data-check-pictured]')) { delete old.dataset.checkPictured; delete old.dataset.checkNow; }
  });
  await reader.close();
  return { groups, skipped };
}

/* Runs in the page. Names what is moving now by itself. Scroll-driven animation is the reader's doing. */
function moving() {
  const moves = /^(transform|translate|scale|rotate|offsetDistance|left|right|top|bottom|margin.*|backgroundPosition.*)$/;
  return document.getAnimations().filter((a) => a.playState === 'running' && a.timeline === document.timeline && !(a instanceof CSSTransition)
    && a.effect?.target?.checkVisibility({ opacityProperty: true, visibilityProperty: true })
    && a.effect.getKeyframes().some((k) => Object.keys(k).some((key) => moves.test(key))))
    .map(({ effect: { target: el }, animationName }) => `${el.tagName.toLowerCase()}${el.id ? `#${el.id}` : el.classList.length ? `.${el.classList[0]}` : ''}${animationName ? ` (${animationName})` : ''}`);
}

/* Whether one robots value, from a tag or a header, keeps a page out of the main search engines. A crawler's name with a
 * colon makes what follows, up to the next name, for that crawler alone. max-image-preview:none is not a none. */
function keepsOut(value) {
  let crawler = 'googlebot';
  return value.split(',').some((part) => {
    const [, named, rest] = /^\s*(?!max-|unavailable)([a-z][\w-]*)\s*:(.*)$/is.exec(part) ?? [null, crawler, part];
    crawler = named;
    return /^(googlebot|bingbot)$/i.test(crawler) && /^(noindex|none)$/i.test(rest.trim());
  });
}

/* Runs in the page. Only what Google's own documentation says matters. */
function searchBasics() {
  const found = [], metas = (n) => [...document.querySelectorAll(`meta[name="${n}" i]`)].map((m) => m.content.trim()).filter(Boolean);
  const some = (what, list) => list.length && found.push(`${what}: ${list.slice(0, 3).join(', ')}${list.length > 3 ? ` and ${list.length - 3} more` : ''}`);
  if (!document.title.trim()) found.push('no title');
  if (!metas('description').length) found.push('no description');
  if (![...document.querySelectorAll('h1')].some((h) => h.textContent.trim())) found.push('no main heading (h1)');
  const links = [...document.links].map((a) => ({ a, text: (a.getAttribute('aria-label') || a.textContent || '').trim() || [...a.querySelectorAll('img')].map((i) => i.alt).join(' ').trim() }));
  some('links with no words', links.filter((l) => !l.text).map((l) => l.a.getAttribute('href')));
  some('links that do not say where they go', links.filter((l) => /^((click )?here|(read|learn|see|find out) more|more|explore|link)\W*$/i.test(l.text)).map((l) => `"${l.text}"`));
  some('links a search engine cannot follow', links.filter((l) => /^javascript:/i.test(l.a.getAttribute('href'))).map((l) => `"${l.text}"`));
  some('pictures with no alt attribute', [...document.images].filter((i) => !i.hasAttribute('alt')).map((i) => (i.getAttribute('src') || '').slice(0, 60)));
  for (const s of document.querySelectorAll('script[type="application/ld+json"]')) try { JSON.parse(s.textContent); } catch { found.push('structured data that is not valid JSON'); }
  return { found, robots: ['robots', 'googlebot', 'bingbot'].flatMap(metas) };
}

/* Tab through the page. At each stop, the same patch of screen with and without focus must differ. */
async function walkFocus(page, width, height) {
  const found = [], skipped = {};
  await page.addStyleTag({ content: '*{scroll-behavior:auto!important}' });
  // Start from the top: Tab goes on from wherever the browser last left its focus point.
  await page.evaluate(() => {
    const start = document.createElement('i');
    start.tabIndex = -1;
    document.body.prepend(start);
    start.focus();
    start.remove();
  });
  let stops = 0, parts = 0, ended = false;
  while (stops < MAX_STOPS) {
    await page.keyboard.press(TAB);
    await page.evaluate(() => new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done))));
    const at = await page.evaluate(() => {
      const el = document.activeElement;
      if (!el || el === document.body || el === document.documentElement) return null;
      const again = !!el.dataset.walked, same = el === window.checkStop;
      // Its labels count: a card that is one big label often shows the focus on its own edge.
      const boxes = [el, ...(el.labels ?? [])].map((e) => e.getBoundingClientRect());
      const x = Math.min(...boxes.map((r) => r.left)), y = Math.min(...boxes.map((r) => r.top));
      const w = Math.max(...boxes.map((r) => r.right)) - x, h = Math.max(...boxes.map((r) => r.bottom)) - y;
      el.dataset.walked = '1';
      const text = (el.getAttribute('aria-label') || el.innerText || el.getAttribute('name') || '').replace(/\s+/g, ' ').trim().slice(0, 40);
      return { again, same, x, y, w, h, frame: el.tagName === 'IFRAME', name: `${el.tagName.toLowerCase()}${el.id ? '#' + el.id : ''}${text ? ` "${text}"` : ''}` };
    });
    if (!at) { ended = true; break; }
    if (at.same && ++parts < MAX_PARTS) continue;
    if (at.again) { skipped[`focus past ${at.name}, where Tab goes round in a loop`] = []; ended = true; break; }
    stops++;
    parts = 0;
    if (at.frame) break;
    // Padded, so a ring drawn outside the element and a styled parent are in the patch.
    const x = Math.max(0, at.x - 12), y = Math.max(0, at.y - 12);
    const clip = { x, y, width: Math.min(width, at.x + at.w + 12) - x, height: Math.min(height, at.y + at.h + 12) - y };
    if (clip.width < 1 || clip.height < 1) { found.push(['focus', `${at.name} takes focus while off the screen`]); continue; }
    const shot = () => page.screenshot({ clip, animations: 'disabled' });
    const on = await shot();
    await page.evaluate(() => (window.checkStop = document.activeElement).blur());
    if (on.equals(await shot())) found.push(['focus', `${at.name} looks the same with and without focus`]);
    await page.evaluate(() => window.checkStop.focus({ preventScroll: true }));   // WebKit would start again from the top
  }
  if (!ended) skipped[stops < MAX_STOPS ? 'focus past an iframe' : `focus past the first ${MAX_STOPS} stops`] = [];
  return { found, skipped, stops };
}

const answered = (response) => {
  if (response?.status() >= 400) throw new Error(`${url} answered ${response.status()}`);
  return response;
};
const open = async (page) => answered(await page.goto(url, { waitUntil: 'load', timeout: 30000 }));
/* A script can add words or a scene well after the load event, and some drop the scene once the reader scrolls.
 * A page that never goes quiet is read as it is after 5 seconds. */
const quiet = async (page) => {
  if (!await page.evaluate(() => document.scripts.length)) return;
  await page.waitForLoadState('networkidle', { timeout: 5000 }).catch(() => {});
  await page.waitForTimeout(1500);
};

try { mkdirSync(opts.out, { recursive: true }); } catch (e) { usage(`cannot use --out ${opts.out}: ${e.message}`); }
// macOS 27 stops Playwright's Firefox reading ~/Library/Application Support, and Firefox then will not start.
const home = opts.browser === 'firefox' && process.platform === 'darwin' ? mkdtempSync(join(tmpdir(), 'check-firefox-')) : '';
process.on('exit', () => {
  try { if (home) rmSync(home, { recursive: true, force: true, maxRetries: 10, retryDelay: 100 }); } catch { /* Firefox is still writing to it: the system clears its temp folder */ }
});
let browser;
try { browser = await engine.launch(home ? { env: { ...process.env, CFFIXED_USER_HOME: home } } : {}); } catch (e) { cannot(`${opts.browser} did not start: ${e.message.split('\n')[0]}\nrun: npx playwright install ${opts.browser}`); }
/* Scrolls the page a screenful at a time, or half of one past a scene that stays put, with a screenshot at each stop. */
async function sweep(page, tag, height, look = () => {}) {
  await page.evaluate(`window.checkStages = ${stages}`);
  let shots = 0, pinned = false;
  for (let y = 0; y < await page.evaluate(() => document.documentElement.scrollHeight); y += pinned ? height / 2 : height) {
    if (shots && await page.evaluate(() => scrollY + innerHeight >= document.documentElement.scrollHeight - 1)) break;
    if (shots === MAX_SCREENS) return { shots, skipped: { [`the page past its first ${MAX_SCREENS} screenshots`]: [] } };
    await page.evaluate((to) => scrollTo({ top: to, behavior: 'instant' }), y);
    await page.waitForTimeout(400);   // lazy images and scroll-triggered reveals
    pinned = await page.evaluate(() => window.checkStages().length > 0);
    if (pinned) await page.waitForTimeout(SETTLE - 400);
    await page.evaluate(noteText);
    await look();
    await page.screenshot({ path: join(opts.out, `${tag}-${String(++shots).padStart(2, '0')}.png`), animations: 'disabled' });
  }
  return { shots, skipped: {} };
}

/* Looks again, either side of its best stop, for text in a scene that was only ever seen part way through a fade. */
async function lookAgain(page, height) {
  const tries = await page.evaluate((step) => [...new Set([...window.checkSeen.values()].flatMap((notes) => [...notes.values()])
    .filter((note) => note.pinned && note.shows > 0 && note.shows < 0.99)
    .flatMap((note) => [-2, -1, 1, 2].map((n) => Math.max(0, Math.round(note.y + n * step)))))].sort((a, b) => a - b), height / 8);
  for (const y of tries) {
    await page.evaluate((to) => scrollTo({ top: to, behavior: 'instant' }), y);
    await page.waitForTimeout(SETTLE);
    await page.evaluate(noteText);
  }
}

/* The page as it is for someone whose system asks for less motion. texts: what the ordinary page showed. */
async function lessMotion(settings, tag, height, texts, known) {
  const context = await browser.newContext({ ...settings, reducedMotion: 'reduce' }), page = await context.newPage();
  const found = [], skipped = {}, names = new Set();
  page.on('pageerror', (e) => {
    const message = e.message.split('\n')[0];
    if (!known.includes(message)) found.push(['error', `with less motion asked for: ${message}`]);
  });
  // For a carousel that moves every few seconds: how long to wait for it, and what it slides.
  await page.addInitScript(() => {
    window.checkTimer = 0;
    window.checkSlid = [];
    for (const set of ['setTimeout', 'setInterval']) {
      const real = window[set];
      window[set] = function (what, ms, ...rest) {
        if (ms >= 500 && ms <= 8000) window.checkTimer = Math.max(window.checkTimer, ms);
        return real.call(window, what, ms, ...rest);
      };
    }
    document.addEventListener('transitionrun', (e) => {
      const el = e.target;
      if (!/^(transform|translate|scale|rotate|left|right|top|bottom|margin.*)$/.test(e.propertyName) || !el.checkVisibility({ opacityProperty: true, visibilityProperty: true })) return;
      // The usual way to turn motion off is a transition of 0.01ms, which still fires this.
      const lasts = el.getAnimations({ subtree: true }).some((a) => a.transitionProperty === e.propertyName && a.effect.target === el && a.effect.getComputedTiming().duration >= 100);
      if (lasts) window.checkSlid.push(`${el.tagName.toLowerCase()}${el.id ? `#${el.id}` : el.classList.length ? `.${el.classList[0]}` : ''}`);
    }, true);
  });
  await open(page);
  await quiet(page);
  let changes = false;
  const { skipped: past } = await sweep(page, `${tag}-less-motion`, height, async () => {
    for (const n of await page.evaluate(moving)) names.add(n);
    const before = await page.screenshot();
    await page.waitForTimeout(300);
    changes ||= !before.equals(await page.screenshot());
  });
  Object.assign(skipped, past);
  const wait = await page.evaluate(() => { scrollTo({ top: 0, behavior: 'instant' }); return window.checkTimer; });
  if (wait) {
    await page.waitForTimeout(700);   // what the scrolling itself set off is the reader's doing
    await page.evaluate(() => { window.checkSlid = []; });
    const before = await page.screenshot();
    await page.waitForTimeout(wait + 300);
    changes ||= !before.equals(await page.screenshot());
    for (const n of await page.evaluate(() => window.checkSlid)) names.add(n);
  }
  if (names.size) found.push(['motion', `still moves for someone who asked for less motion: ${[...names].slice(0, 5).join(', ')}${names.size > 5 ? ` and ${names.size - 5} more` : ''}`]);
  else if (changes) skipped['something still changes on screen with less motion asked for, and no CSS animation says what'] = [];
  const { gone, hidden } = await page.evaluate((texts) => {
    const here = new Map();   // text: 2 it showed, 1 it is hidden outright, as a carousel's next slide is, 0 it was left see-through
    const walker = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT);
    for (let n = walker.nextNode(); n; n = walker.nextNode()) {
      const text = n.textContent.replace(/\s+/g, ' ').trim();
      if (text) here.set(text, Math.max(here.get(text) ?? 0, window.checkSeen.has(n.parentElement) ? 2 : n.parentElement.checkVisibility({ visibilityProperty: true }) ? 0 : 1));
    }
    return { gone: texts.filter((t) => here.get(t) === 0), hidden: texts.filter((t) => here.get(t) === 1) };
  }, texts);
  if (hidden.length) skipped['whether text that stayed hidden with less motion asked for can still be reached'] = hidden.map((t) => `"${t.slice(0, 40)}"`);
  if (gone.length) found.push(['motion', `never appears for someone who asked for less motion: ${gone.slice(0, 3).map((t) => `"${t.slice(0, 40)}"`).join(', ')}${gone.length > 3 ? ` and ${gone.length - 3} more` : ''}`]);
  await context.close();
  return { found, skipped };
}

let count = 0;
function report(title, found, skipped, rest = '') {
  count += found.length;
  reported = true;
  console.log(`\n${title}: ${found.length ? `${found.length} found` : 'nothing found'}${rest}`);
  for (const [kind, message] of found) console.log(`  ${kind.padEnd(9)} ${message}`);
  for (const [why, what] of Object.entries(skipped)) {
    const more = what.length - 5;
    console.log(`  not checked: ${why}${what.length ? `: ${what.slice(0, 5).join(', ')}${more > 0 ? ` and ${more} more` : ''}` : ''}`);
  }
}
try {
  for (const [i, width] of widths.entries()) {
    const phone = width <= PHONE, height = phone ? 844 : width <= 1024 ? 1024 : width === 1366 ? 768 : 900;
    const settings = { viewport: { width, height }, ...(opts.browser !== 'firefox' && { isMobile: phone }), hasTouch: phone, colorScheme: opts.dark ? 'dark' : 'light', bypassCSP: true };
    const context = await browser.newContext(settings), page = await context.newPage(), errors = [];
    page.on('pageerror', (e) => errors.push(['error', e.message.split('\n')[0]]));
    await open(page);
    await page.waitForFunction(() => document.fonts.status === 'loaded', null, { timeout: 30000 })
      .catch(() => { throw new Error('a font was still loading after 30 seconds'); });
    await quiet(page);

    const tag = `${opts.browser === 'chromium' ? '' : `${opts.browser}-`}${width}${opts.dark ? '-dark' : ''}`;
    const { shots, skipped: past } = await sweep(page, tag, height);
    await lookAgain(page, height);
    const texts = await page.evaluate(() => [...new Set([...window.checkSeen.keys()].flatMap((el) => [...el.childNodes])
      .filter((n) => n.nodeType === 3).map((n) => n.textContent.replace(/\s+/g, ' ').trim()).filter(Boolean))]);
    await page.evaluate(() => scrollTo({ top: 0, behavior: 'instant' }));
    await page.waitForTimeout(600);
    await page.screenshot({ path: join(opts.out, `${tag}-full.png`), fullPage: true, animations: 'disabled' });

    const layout = await page.evaluate(() => document.documentElement.clientWidth);
    const found = phone && layout > width + 1 && !await page.$('meta[name=viewport]') ? [['overflow', 'no viewport meta tag, so a phone draws the desktop page, shrunk']] : [];
    await page.addScriptTag({ path: textFit });
    const fits = new Set();   // by what each is about: the distance in the message changes as a scene moves
    const fit = async () => {
      const all = (await page.evaluate(() => window.textFit())).map((f) => [JSON.stringify([f.kind, f.text, f.where, f.with]), f.message]);
      found.push(...all.filter(([key]) => !fits.has(key)).map(([, message]) => ['text', message]));
      for (const [key] of all) fits.add(key);
    };
    await fit();
    const m = await page.evaluate(measure, { phone, extra: await page.evaluate(sideways), first: i === 0 });
    found.push(...m.found);
    const focus = i === 0 ? await walkFocus(page, width, height) : { found: [], skipped: {} };
    const budget = { looks: MAX_LOOKS }, pictures = await overPictures(page, m.pictured, budget);
    const skipped = { ...m.skipped, ...focus.skipped, ...past };
    const add = (more) => { for (const [why, what] of Object.entries(more)) skipped[why] = [...(skipped[why] ?? []), ...what]; };
    add(pictures.skipped);
    for (const y of m.later) {
      await page.evaluate((to) => scrollTo({ top: to, behavior: 'instant' }), y);
      await page.waitForTimeout(SETTLE);
      await fit();
      const there = await page.evaluate(measure, { here: y }), behind = await overPictures(page, there.pictured, budget, true);
      for (const [key, p] of Object.entries(there.pairs)) {
        const pair = m.pairs[key] ??= { ...p, n: 0 };
        pair.n += p.n;
        pair.need = Math.max(pair.need, p.need);
      }
      for (const [key, g] of Object.entries(behind.groups)) {
        const group = pictures.groups[key] ??= { ...g, n: 0 };
        group.n += g.n;
        if (g.low > group.low) Object.assign(group, { low: g.low, worst: g.worst, name: g.name });
      }
      add(there.skipped);
      add(behind.skipped);
    }
    const places = (n) => `${n} place${n > 1 ? 's' : ''}`;
    for (const [k, p] of Object.entries(m.pairs)) found.push(['contrast', `${k} is ${p.ratio.toFixed(2)}:1, needs ${p.need}:1, in ${places(p.n)}, such as ${p.sample}`]);
    for (const g of Object.values(pictures.groups)) found.push(['contrast', `${g.hex} over a picture or gradient is below ${g.need}:1 in ${places(g.n)}, worst in ${g.name}: ${Math.round(g.low * 100)}% of the lettering, down to ${g.worst.toFixed(2)}:1`]);
    found.push(...focus.found, ...errors);
    report(`${tag}px`, found, skipped, `${i === 0 ? `, ${focus.stops} Tab stops` : ''}, ${shots} screens`);
    await context.close();
    if (i === 0) {
      const still = await lessMotion(settings, tag, height, texts, errors.map(([, message]) => message));
      report(`${tag}px, less motion`, still.found, still.skipped);
    }
  }
  if (opts.search) {
    const words = async (javaScriptEnabled) => {
      const page = await browser.newPage({ javaScriptEnabled, bypassCSP: true });
      const response = await open(page);
      if (javaScriptEnabled) await quiet(page);
      const n = (await page.locator('body').innerText()).split(/\s+/).filter(Boolean).length;
      const headers = (await response?.headersArray() ?? []).filter((h) => h.name.toLowerCase() === 'x-robots-tag').map((h) => h.value);
      return { n, headers, ...await page.evaluate(searchBasics) };
    };
    const { n, found, robots, headers } = await words(true), plain = await words(false);
    // Both, as a crawler can stop at a tag that a script would have removed.
    if ([...plain.robots, ...robots].some(keepsOut)) found.unshift('a robots tag keeps this page out of search results');
    if (headers.some(keepsOut)) found.push('an X-Robots-Tag header keeps this page out of search results');
    if (plain.n < n / 2) found.push(`only ${plain.n} of the page's ${n} words are there without JavaScript, which some search engines do not run`);
    count += found.length;
    console.log(`\nsearch: ${found.length ? `${found.length} found` : 'nothing found'}`);
    for (const message of found) console.log(`  search    ${message}`);
  }
  if (!opts.widths) {
    const page = await browser.newPage({ bypassCSP: true }), wide = [];
    await open(page);
    for (let width = 320; width <= 1920; width += 40) {
      await page.setViewportSize({ width, height: 900 });
      const over = () => page.evaluate(sideways);
      if (await over() <= 1) continue;
      answered(await page.reload());   // WebKit can keep a table's old width when a window shrinks
      const extra = await over();
      if (extra > 1) wide.push(`${width}px (by ${extra})`);
    }
    if (wide.length) {
      count++;
      console.log(`\nbetween widths: 1 found\n  overflow  the page scrolls sideways at ${wide.join(', ')}`);
    }
  }
} catch (e) {
  await browser.close();
  cannot(`stopped early: ${e.message.split('\n')[0]}`);
}
await browser.close();
console.log(`\n${count} found. Screenshots are in ${opts.out}/: look at them, most design problems are not in this list.`);
process.exit(count ? 1 : 0);

/* render.mjs — render a seek(t) page to video, frame by frame.
 *
 *   node render.mjs [index.html] [--out final.mp4] [--fps 60] [--size 1920x1080]
 *                   [--workers 4] [--audio track.wav] [--stills stills/] [--at 3.4,3.6]
 *                   [--no-fade] [--check-loop] [--check-text]
 *
 * The page must define window.DURATION (seconds) and window.seek(t), which paints
 * the exact frame for time t and may return a promise. It may also set
 * window.READY to a promise the renderer awaits first, e.g. for web fonts that
 * no element has used yet. Frames are seek()ed and
 * screenshotted across --workers browsers at once (seek is pure, so any of them
 * can paint any frame), then piped in order straight into ffmpeg.
 *
 * --audio FILE    set to -14 LUFS, or quieter if its peaks would clip, by one fixed gain
 *                 so its dynamics survive, and faded out over the last 1.2s.
 * --no-fade       keep the audio at full level to the last frame, for a film that loops.
 * --stills DIR    skip the video; write one PNG per whole second for review.
 * --at T,T,...    with --stills (DIR defaults to stills/): write at-<T>.png for just
 *                 these times instead, to look at the moments between whole seconds.
 * --check-loop    skip the video; compare the frame at 0 with the frame at DURATION,
 *                 write loop-first.png / loop-last.png, exit 1 if they differ.
 *
 * --check-text    skip the video; list text that may not be held long enough to read, as places
 *                 to look rather than a verdict: exit 0 either way, 2 if there was no text to
 *                 check. Held means still, at its full opacity and inside the frame.
 *                 terminal() output, typing and counters are skipped, and the summary says how
 *                 many. Not seen: text in a canvas or image, and text hidden by a clip-path or
 *                 by something drawn over it. Listed wrongly: a title with a blinking caret
 *                 other than terminal()'s. Counted roughly: each piece of SVG text is its own
 *                 word, and words that are flex or grid items are each a line.
 *
 * Requires ffmpeg on PATH, and playwright installed in the working directory:
 *   npm i -D playwright && npx playwright install chromium
 * Exits 1 on any page error, so a broken frame never ships silently.
 */
import { pathToFileURL } from 'node:url';
import { spawn, spawnSync } from 'node:child_process';
import { mkdirSync, existsSync, writeFileSync, rmSync, renameSync } from 'node:fs';
import { availableParallelism } from 'node:os';
import path from 'node:path';
import { loadChromium, flag as argFlag, rejectUnknown } from './lib.mjs';

const args = process.argv.slice(2);
const VALUED = ['out', 'fps', 'size', 'workers', 'audio', 'stills', 'at'];
const flag = (name, dflt) => argFlag(args, name, dflt);
const positional = args.filter((a, i) => !a.startsWith('--') && !VALUED.includes((args[i - 1] || '').slice(2)));
rejectUnknown(args, [...VALUED, 'no-fade', 'check-loop', 'check-text']);
const chromium = loadChromium();

const filmPath = path.resolve(positional[0] || 'index.html');
const out = flag('out', 'final.mp4');
// ffmpeg writes here and the result replaces `out` only on success, so a failed render never costs the last good one.
const partial = path.join(path.dirname(out), path.basename(out, path.extname(out)) + '.partial' + path.extname(out));
const fps = Number(flag('fps', 60));
const [width, height] = flag('size', '1920x1080').split('x').map(Number);
const workers = Number(flag('workers', Math.min(4, availableParallelism())));
const audio = flag('audio', null);
const atArg = flag('at', null);
// Number('') is 0, so map an empty element to NaN and let the check below reject it
const atTimes = atArg != null ? atArg.split(',').map((s) => (s.trim() === '' ? NaN : Number(s))) : null;
const stillsDir = flag('stills', atArg != null ? 'stills' : null);
const checkLoop = args.includes('--check-loop');
const checkText = args.includes('--check-text');

if (!existsSync(filmPath)) {
  console.error(`no such page: ${filmPath}`);
  process.exit(2);
}
if (!(Number.isFinite(fps) && fps > 0 && width > 0 && height > 0 && Number.isInteger(workers) && workers >= 1)) {
  console.error('--fps and --workers must be positive, and --size WIDTHxHEIGHT');
  process.exit(2);
}
if (atTimes && !atTimes.every((t) => Number.isFinite(t) && t >= 0)) {
  console.error('--at takes comma-separated times in seconds, e.g. --at 3.4,3.6');
  process.exit(2);
}
// Stills are named to the hundredth, so two times can claim one file.
const atNames = atTimes ? atTimes.map((t) => t.toFixed(2)) : [];
const atClash = atNames.find((n, i) => atNames.indexOf(n) !== i);
if (atClash) {
  console.error(`--at has more than one time that would be written as at-${atClash}.png`);
  process.exit(2);
}
if (checkText && (checkLoop || stillsDir)) {
  console.error('--check-text runs on its own, without --check-loop, --stills or --at');
  process.exit(2);
}
if (!stillsDir && !checkLoop && !checkText && spawnSync('ffmpeg', ['-version']).error) {
  console.error('ffmpeg not found. Install it with:  brew install ffmpeg');
  process.exit(2);
}

const READY_MS = 30_000, SEEK_MS = 10_000;
// Raced in Node, not in the page: a film that blocks its main thread never runs its own timer.
// The abandoned evaluate rejects once the browser closes, so it gets a no-op handler.
const within = (ms, what, pending) => {
  let timer;
  pending.catch(() => {});
  const late = new Promise((_, reject) => { timer = setTimeout(() => reject(new Error(`${what} did not settle in ${ms / 1000}s`)), ms); });
  return Promise.race([pending, late]).finally(() => clearTimeout(timer));
};
// The dB that brings the part of the track the film uses to -14 LUFS, short of a -1.5 dBTP peak.
// Measured in stereo, as it is encoded: a mono file loses 3 dB a channel on the way.
const audioGain = (file, seconds) => {
  const r = spawnSync('ffmpeg', ['-hide_banner', '-nostats', '-t', String(seconds), '-i', file, '-vn', '-af', 'aformat=channel_layouts=stereo,loudnorm=print_format=json', '-f', 'null', '-'], { encoding: 'utf8' });
  if (r.status !== 0) throw new Error(`ffmpeg could not read ${file}: ${r.stderr.trim().split('\n').pop()}`);
  const { input_i: lufs, input_tp: peak } = JSON.parse(r.stderr.slice(r.stderr.lastIndexOf('{'), r.stderr.lastIndexOf('}') + 1));
  const gain = Math.min(-14 - Number(lufs), -1.5 - Number(peak));
  return Number.isFinite(gain) ? gain.toFixed(2) : 0; // silence measures -inf
};
/* Runs in the page: every block of text now, as the text nodes it is built from. A node's
   opacity is 0 while it is hidden, outside the frame or outside a box that clips it. */
const readText = () => {
  const known = (window.__textBlocks ??= []), blocks = new Map(), skipped = new Set();
  const pathOf = (el) => { const p = []; for (let e = el; e.parentElement; e = e.parentElement) p.push([...e.parentElement.children].indexOf(e)); return p.join(); };
  // Whether two neighbouring nodes with no whitespace between them still read as two words.
  // Layout offsets ignore transforms, so letters in flight do not change the answer.
  const apart = (a, b) => {
    let top = a.parentElement;
    while (!top.contains(b)) top = top.parentElement;
    const under = (n) => { while (n.parentNode !== top) n = n.parentNode; return n; };
    const p = under(a), q = under(b);
    if (p.nodeType !== 1 || q.nodeType !== 1) return false;
    if (q.offsetWidth == null || p.offsetWidth == null) return true; // SVG has no layout offsets
    const em = parseFloat(getComputedStyle(q).fontSize);
    return q.offsetLeft - p.offsetLeft - p.offsetWidth > 0.15 * em || Math.abs(q.offsetTop - p.offsetTop) > 0.8 * em;
  };
  const walk = document.createTreeWalker(document.body, NodeFilter.SHOW_TEXT | NodeFilter.SHOW_ELEMENT);
  let space = false;
  for (let n = walk.nextNode(); n; n = walk.nextNode()) {
    if (n.nodeType === 1) { space ||= n.tagName === 'BR'; continue; }
    if (n.parentElement.closest('script,style')) continue;
    if (!n.textContent.trim()) { space = true; continue; }
    const terminal = n.parentElement.closest(':has(> .kit-caret, > .kit-prompt, > .kit-out)');
    if (terminal) { skipped.add(terminal); space = true; continue; }
    // A title split into a span per word or letter is still one line to read.
    let block = n.parentElement;
    while (getComputedStyle(block).display.startsWith('inline') && block.parentElement) block = block.parentElement;
    const range = document.createRange();
    range.selectNodeContents(n);
    const r = range.getBoundingClientRect();
    if (!r.width) continue; // display: none
    const slack = 0.25 * parseFloat(getComputedStyle(n.parentElement).fontSize); // a tight mask trims the empty top of the line box
    const box = { left: 0, top: 0, right: innerWidth, bottom: innerHeight };
    let opacity = getComputedStyle(n.parentElement).visibility === 'visible' ? 1 : 0;
    let inside = r.left >= -1 && r.top >= -1 && r.right <= innerWidth + 1 && r.bottom <= innerHeight + 1;
    let escapes = null; // the ancestor an absolutely positioned box is laid out in: clips below it do not apply
    for (let e = n.parentElement; e; e = e.parentElement) {
      const cs = getComputedStyle(e);
      opacity *= Number(cs.opacity);
      if (escapes === e) escapes = null;
      if (!escapes && e !== document.body && e !== document.documentElement && !cs.display.startsWith('inline ') && cs.display !== 'inline') {
        const c = e.getBoundingClientRect();
        if (cs.overflowX !== 'visible') { box.left = Math.max(box.left, c.left); box.right = Math.min(box.right, c.right); inside &&= r.left >= c.left - slack && r.right <= c.right + slack; }
        if (cs.overflowY !== 'visible') { box.top = Math.max(box.top, c.top); box.bottom = Math.min(box.bottom, c.bottom); inside &&= r.top >= c.top - slack && r.bottom <= c.bottom + slack; }
      }
      if (!escapes && (cs.position === 'absolute' || cs.position === 'fixed')) escapes = e.offsetParent ?? document.documentElement;
    }
    const onScreen = Math.min(r.right, box.right) > Math.max(r.left, box.left) && Math.min(r.bottom, box.bottom) > Math.max(r.top, box.top);
    const nodes = blocks.get(block) ?? [];
    const prev = nodes.at(-1);
    nodes.push({ n, text: n.textContent, gap: !!prev && (space || apart(prev.n, n)), opacity: onScreen ? opacity : 0, x: r.x, y: r.y, inside });
    blocks.set(block, nodes);
    space = false;
  }
  const out = [...blocks].map(([el, nodes]) => {
    const raw = nodes.map((b) => (b.gap ? ' ' : '') + b.text).join('').replace(/\s+/g, ' ').trim(), path = pathOf(el);
    // A film may rebuild its elements on every seek, so a new one takes over from the one it replaced.
    const gone = (k) => !k.el.isConnected;
    let k = known.find((k) => k.el === el) ?? known.find((k) => gone(k) && k.raw === raw) ?? known.find((k) => gone(k) && k.path === path);
    if (!k) known.push(k = { id: known.length });
    Object.assign(k, { el, raw, path });
    return { id: k.id, raw, nodes: nodes.map(({ n, ...rest }) => rest) };
  });
  return { blocks: out, terminals: skipped.size };
};
// A browser per worker, not a page: pages in one browser take their screenshots in turn.
const browsers = await Promise.all(Array.from({ length: checkLoop || checkText || stillsDir ? 1 : workers }, () => chromium.launch()));
let ff = null, done = null;
try {
  // Each page keeps its own errors, so a failure is pinned to the frame that page was painting.
  const openPage = async (browser) => {
    const page = await browser.newPage({ viewport: { width, height }, deviceScaleFactor: 1 });
    page.errors = [];
    page.on('pageerror', (e) => page.errors.push(e.message));
    page.on('console', (m) => {
      if (m.type() !== 'error') return;
      const { url } = m.location();
      page.errors.push(url ? `${m.text()} (${url})` : m.text());
    });
    await page.goto(pathToFileURL(filmPath).href, { waitUntil: 'load' });
    // Fonts and images that land mid-render swap in on a random frame.
    // window.READY is the film's own promise for anything else it must load first.
    // An <img> with no src rejects decode() too, so only a failed src counts.
    const broken = await within(READY_MS, 'window.READY, fonts and images', page.evaluate(async () => {
      await window.READY;
      await document.fonts.ready;
      const failed = await Promise.all([...document.images].map((img) => img.decode().then(() => null, () => img.getAttribute('src') && img.src)));
      return failed.filter(Boolean);
    }));
    if (broken.length) page.errors.push(`image failed to decode (${broken[0]})`);
    if (page.errors.length) throw new Error(`page error while loading ${filmPath}: ${page.errors[0]}`);
    return page;
  };
  const pages = [await openPage(browsers[0])];
  const duration = await pages[0].evaluate(() => window.DURATION);
  if (!(Number.isFinite(duration) && duration > 0)) throw new Error('window.DURATION is not a positive number');
  if (!(await pages[0].evaluate(() => typeof window.seek === 'function'))) throw new Error('window.seek is not defined');
  if (atTimes && atTimes.some((t) => t > duration)) throw new Error(`--at has a time past the film's ${duration}s`);

  const paint = async (page, t) => {
    const at = `t=${t.toFixed(3)}s`;
    try {
      await within(SEEK_MS, 'seek', page.evaluate((t) => window.seek(t), t));
    } catch (e) {
      throw new Error(`seek threw at ${at}: ${e.message.split('\n')[0]}`);
    }
    if (page.errors.length) throw new Error(`page error at ${at}: ${page.errors[0]}`);
  };
  const shoot = async (page, t) => {
    await paint(page, t);
    return page.screenshot({ type: 'png' });
  };

  if (checkLoop) {
    const first = await shoot(pages[0], 0), last = await shoot(pages[0], duration);
    writeFileSync('loop-first.png', first);
    writeFileSync('loop-last.png', last);
    // A whole-frame average hides a small leftover element, so count changed pixels.
    // A channel off by more than 8/255 is a real change; compositing noise stays under 6.
    const cmp = await browsers[0].newPage();
    const r = await cmp.evaluate(async ([a, b]) => {
      const pixels = async (b64) => {
        const img = new Image();
        img.src = 'data:image/png;base64,' + b64;
        await img.decode();
        const c = new OffscreenCanvas(img.width, img.height).getContext('2d');
        c.drawImage(img, 0, 0);
        return c.getImageData(0, 0, img.width, img.height);
      };
      const A = await pixels(a), B = await pixels(b);
      let n = 0, x0 = Infinity, y0 = Infinity, x1 = -1, y1 = -1;
      for (let i = 0; i < A.data.length; i += 4) {
        const d = Math.max(Math.abs(A.data[i] - B.data[i]), Math.abs(A.data[i + 1] - B.data[i + 1]), Math.abs(A.data[i + 2] - B.data[i + 2]));
        if (d > 8) {
          const p = i / 4, x = p % A.width, y = Math.floor(p / A.width);
          n++; x0 = Math.min(x0, x); y0 = Math.min(y0, y); x1 = Math.max(x1, x); y1 = Math.max(y1, y);
        }
      }
      return { n, total: A.width * A.height, box: n ? `${x1 - x0 + 1}x${y1 - y0 + 1}+${x0}+${y0}` : '' };
    }, [first.toString('base64'), last.toString('base64')]);
    // Tolerate a few stray antialiased edge pixels, nothing a viewer would see as a jump.
    const ok = r.n <= r.total * 1e-4;
    console.log(ok
      ? `loop seamless: t=0 and t=${duration} match (${r.n} stray pixels)`
      : `loop BREAKS: ${r.n} pixels differ between t=0 and t=${duration}, in region ${r.box} (see loop-first.png, loop-last.png)`);
    if (!ok) process.exitCode = 1;
  } else if (checkText) {
    const STEP = 0.1, count = Math.ceil(duration / STEP - 1e-9);
    const shown = new Map(); // block and text -> a sample per step it is in the page for
    let terminals = 0;
    for (let i = 0; i < count; i++) {
      await paint(pages[0], i * STEP);
      const now = await pages[0].evaluate(readText);
      terminals = Math.max(terminals, now.terminals);
      for (const b of now.blocks) {
        const key = `${b.id} ${b.nodes.length} ${b.raw}`;
        if (!shown.has(key)) shown.set(key, { id: b.id, samples: [] });
        shown.get(key).samples.push({ nodes: b.nodes, i });
      }
    }
    const lines = [];
    for (const { id, samples } of shown.values()) {
      const peak = samples[0].nodes.map((_, k) => Math.max(...samples.map((s) => s.nodes[k].opacity)));
      const live = peak.flatMap((p, k) => (p > 0.05 ? [k] : [])); // nodes the film never shows are not part of the line
      const on = samples.filter((s) => live.some((k) => s.nodes[k].opacity > 0.05));
      if (!on.length) continue;
      const text = live.map((k) => (samples[0].nodes[k].gap ? ' ' : '') + samples[0].nodes[k].text).join('').replace(/\s+/g, ' ').trim();
      const spells = []; // the stretches it is on screen for, as [first, last] samples
      let hold = [], best = 0, from = on[0].i;
      on.forEach((s, n) => {
        const next = n > 0 && on[n - 1].i === s.i - 1;
        if (next) spells.at(-1)[1] = s.i; else spells.push([s.i, s.i]);
        const readable = live.every((k) => s.nodes[k].inside && s.nodes[k].opacity >= peak[k] - 0.02);
        if (!readable || !next) hold = [];
        // Keep the latest samples that all lie within a pixel of each other: a slow drift never
        // builds up a hold, and a move easing to a stop keeps the part of its tail that is still.
        const moved = (o) => live.some((k) => Math.abs(s.nodes[k].x - o.nodes[k].x) >= 1 || Math.abs(s.nodes[k].y - o.nodes[k].y) >= 1);
        hold = hold.slice(hold.findLastIndex(moved) + 1);
        if (readable) hold.push(s);
        if (hold.length > best) { best = hold.length; from = hold[0].i; }
      });
      lines.push({ id, text, spells, last: on.at(-1).i, held: best * STEP, from: from * STEP });
    }
    // Text being typed, erased or counted is judged at its fullest, so the steps on the way are skipped.
    const digits = (s) => s.replace(/\d[\d.,]*/g, '#');
    const spells = lines.flatMap((l) => l.spells.map(([first, last]) => ({ id: l.id, text: l.text, first, last })));
    const beside = (a, test) => spells.some((b) => b.id === a.id && test(b));
    const more = (b, a) => b.text.length > a.text.length && (b.text.startsWith(a.text) || b.text.endsWith(a.text));
    const cut = (a) => beside(a, (b) => b.last === a.first - 1 && more(b, a)); // what is left of the text before it
    const step = (a) => beside(a, (b) => b.first === a.last + 1 && more(b, a))
      || (a.last - a.first < 3 && beside(a, (b) => b.first === a.last + 1 && digits(a.text) === digits(b.text)))
      // One cut is a new caption; several brief ones in a row are erasing.
      || (a.last - a.first < 3 && cut(a) && beside(a, (b) => (b.last === a.first - 1 && more(b, a) && cut(b)) || (b.first === a.last + 1 && more(a, b))));
    const checked = lines.filter((l) => !spells.filter((a) => a.id === l.id && a.text === l.text).every(step));
    let short = 0;
    for (const l of checked) {
      // craft.md, Text: 0.5s plus 0.3s a word, and at least 2s for the line the film ends on.
      const need = Math.max(0.5 + 0.3 * l.text.split(' ').length, l.last === count - 1 ? 2 : 0);
      if (l.held < need - 1e-6) {
        short++;
        console.log(`t=${l.from.toFixed(1)}s  held ${l.held.toFixed(1)}s, needs ${need.toFixed(1)}s: "${l.text}"`);
      }
    }
    const skips = [[lines.length - checked.length, 'typing or counter steps'], [terminals, 'terminal() blocks']].filter(([n]) => n).map(([n, what]) => `${n} ${what}`);
    const note = skips.length ? ` (skipped ${skips.join(', ')})` : '';
    if (!checked.length) { console.log(`no text to check${note}; nothing was checked`); process.exitCode = 2; }
    else { console.log(`${checked.length} pieces of text, ${short} to look at${note}`); }
  } else if (stillsDir) {
    mkdirSync(stillsDir, { recursive: true });
    const times = atTimes || Array.from({ length: Math.floor(duration) + 1 }, (_, s) => s);
    for (const s of times) {
      // The last whole second can equal DURATION, one frame past the end.
      const t = Math.min(s, duration - 1 / fps);
      // --at stills get their own prefix, so they stay out of the t%03d contact sheet.
      const name = atTimes ? `at-${s.toFixed(2)}.png` : `t${String(s).padStart(3, '0')}.png`;
      writeFileSync(path.join(stillsDir, name), await shoot(pages[0], t));
    }
    console.log(`wrote ${times.length} stills to ${stillsDir}`);
  } else {
    pages.push(...await Promise.all(browsers.slice(1).map(openPage)));
    const frames = Math.round(duration * fps);
    const gain = audio ? audioGain(audio, duration) : 0;
    const fade = args.includes('--no-fade') ? '' : `,afade=t=out:st=${Math.max(0, duration - 1.2)}:d=${Math.min(1.2, duration)}`;
    ff = spawn('ffmpeg', [
      '-y', '-loglevel', 'error',
      '-f', 'image2pipe', '-framerate', String(fps), '-c:v', 'png', '-i', '-',
      // apad pads a short track with silence, so -shortest always cuts to the video's length.
      // -ac 2: ffmpeg's AAC encoder can hang on mono that opens with long silence.
      ...(audio ? ['-i', audio, '-af', `volume=${gain}dB,apad${fade}`, '-ac', '2', '-c:a', 'aac', '-b:a', '192k', '-shortest'] : []),
      '-c:v', 'libx264', '-pix_fmt', 'yuv420p', '-crf', '16', '-preset', 'slow',
      '-movflags', '+faststart', partial,
    ], { stdio: ['pipe', 'inherit', 'inherit'] });
    done = new Promise((res, rej) => {
      ff.on('error', rej);
      ff.on('close', (code) => (code === 0 ? res() : rej(new Error(`ffmpeg exited ${code}`))));
    });
    // ffmpeg can exit mid-render (a full disk); report that, not an unhandled rejection or EPIPE.
    done.catch(() => {});
    ff.stdin.on('error', () => {});
    const started = Date.now();
    // One batch is one frame per page; writing each batch in order keeps the stream ordered.
    for (let i = 0; i < frames; i += pages.length) {
      if (ff.exitCode !== null) await done;
      const batch = await Promise.all(pages.map((p, j) => (i + j < frames ? shoot(p, (i + j) / fps) : null)));
      for (const buf of batch) {
        if (buf && !ff.stdin.write(buf)) await Promise.race([new Promise((r) => ff.stdin.once('drain', r)), done]);
      }
      if (Math.floor(i / fps) !== Math.floor((i + pages.length) / fps)) process.stdout.write(`\r${Math.min(i + pages.length, frames)}/${frames} frames`);
    }
    ff.stdin.end();
    await done;
    ff = null;
    renameSync(partial, out);
    const secs = ((Date.now() - started) / 1000).toFixed(1);
    console.log(`\rwrote ${out}: ${frames} frames, ${duration}s at ${fps}fps, ${width}x${height}, ${pages.length} workers, ${secs}s`);
  }
} catch (e) {
  console.error(e.message);
  process.exitCode = 1;
  // A live ffmpeg would wait on stdin forever and keep the process from exiting.
  if (ff) {
    ff.stdin.destroy();
    ff.kill('SIGKILL');
    rmSync(partial, { force: true });
  }
} finally {
  await Promise.all(browsers.map((b) => b.close()));
}

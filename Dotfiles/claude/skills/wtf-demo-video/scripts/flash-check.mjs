/* flash-check.mjs — screen a finished video for flashing that can trigger a seizure.
 *
 *   node flash-check.mjs film.mp4
 *
 * After WCAG 2.3.1: a flash is a pair of opposite changes in relative luminance of 10% or more
 * where the darker side is under 0.8, or a pair of changes to and from a saturated red. More than
 * three in one second, over a quarter of the frame, fails. Smaller areas are listed and do not fail.
 *
 * Exit 0 passes, 1 fails, 2 could not run. It is a screen on a 32x18 grid, not a certificate: it
 * cannot see fine stripes, which are a risk of their own. Have anything for broadcast tested.
 *
 * Adapted from flash-check.mjs in Unparalleled Motion Design by Subhradeep Sarkar (MIT,
 * https://github.com/Phantom-Con-Artist/unparalleled-motion-design, see ../references/LICENSE-umd).
 */
import { spawn, spawnSync } from 'node:child_process';

const COLS = 32, ROWS = 18, CELLS = COLS * ROWS;
const LIMIT = 3;
const FAIL_AREA = 0.25, NOTE_AREA = 0.06;

const die = (message) => { console.error(message); process.exit(2); };
const [film, ...rest] = process.argv.slice(2);
if (!film || film.startsWith('--') || rest.length) die('usage: flash-check.mjs film.mp4');

const probe = spawnSync('ffprobe', ['-v', 'error', '-select_streams', 'v:0', '-show_entries', 'stream=r_frame_rate,avg_frame_rate', '-of', 'csv=p=0', film], { encoding: 'utf8' });
if (probe.error) die('ffprobe not found: brew install ffmpeg');
const [base, average] = probe.stdout.trim().split(',').map((r) => { const [num, den] = r.split('/').map(Number); return num / den; });
if (probe.status !== 0 || !(average > 0)) die(`cannot read a video in ${film}: ${probe.stderr.trim()}`);
// Two different rates mean uneven frames, and sampling those at the average can step over every flash.
const fps = Math.abs(base - average) < 0.01 ? average : Math.max(240, average);

const linear = Float64Array.from({ length: 256 }, (_, i) => (i / 255 <= 0.04045 ? i / 255 / 12.92 : ((i / 255 + 0.055) / 1.055) ** 2.4));

// Follows one value. Returns true each time it has turned round and moved far enough the other way.
function turns(farEnough) {
  let low, high, direction = 0;
  return (v) => {
    if (low === undefined) { low = high = v; return false; }
    low = Math.min(low, v);
    high = Math.max(high, v);
    const up = direction <= 0 && farEnough(low, v), down = direction >= 0 && farEnough(v, high);
    if (!up && !down) return false;
    direction = up ? 1 : -1;
    low = high = v;
    return true;
  };
}
const kinds = {
  light: { farEnough: (dark, light) => light - dark >= 0.1 && dark < 0.8, value: (r, g, b) => 0.2126 * r + 0.7152 * g + 0.0722 * b },
  red: { farEnough: (low, high) => high - low > 20, value: (r, g, b) => (r + g + b > 0 && r / (r + g + b) >= 0.8 ? Math.max(0, (r - g - b) * 320) : 0) },
};
for (const kind of Object.values(kinds)) {
  kind.cells = Array.from({ length: CELLS }, () => ({ turned: turns(kind.farEnough), at: [] }));
  kind.stretches = [];
  kind.most = { flashes: 0, at: 0 };
}

let n = 0;
function look(px) {
  for (const kind of Object.values(kinds)) {
    const counts = kind.cells.map((cell, i) => {
      if (cell.turned(kind.value(linear[px[i * 3]], linear[px[i * 3 + 1]], linear[px[i * 3 + 2]]))) cell.at.push(n);
      while (cell.at.length && cell.at[0] <= n - fps) cell.at.shift();
      return Math.floor(cell.at.length / 2);
    });
    // The rate that a quarter of the frame reaches, for the summary line.
    const shared = [...counts].sort((a, b) => b - a)[Math.ceil(CELLS * FAIL_AREA) - 1];
    if (shared > kind.most.flashes) kind.most = { flashes: shared, at: n / fps };
    const area = counts.filter((c) => c > LIMIT).length / CELLS;
    if (area < NOTE_AREA) continue;
    const last = kind.stretches.at(-1);
    if (last && n / fps - last.to < 0.5) { last.to = n / fps; last.area = Math.max(last.area, area); }
    else kind.stretches.push({ from: Math.max(0, n / fps - 1), to: n / fps, area });
  }
  n += 1;
}

// -xerror: without it ffmpeg reads half of a damaged film and calls that a success.
const ffmpeg = spawn('ffmpeg', ['-v', 'error', '-xerror', '-i', film, '-an', '-vf', `fps=${fps},scale=${COLS}:${ROWS}:flags=area,format=rgb24`, '-f', 'rawvideo', '-'], { stdio: ['ignore', 'pipe', 'pipe'] });
let errors = '', left = Buffer.alloc(0);
ffmpeg.stderr.on('data', (d) => { errors += d; });
const closed = new Promise((resolve) => { ffmpeg.on('error', () => resolve(-1)); ffmpeg.on('close', resolve); });
for await (const chunk of ffmpeg.stdout) {
  left = Buffer.concat([left, chunk]);
  while (left.length >= CELLS * 3) { look(left.subarray(0, CELLS * 3)); left = left.subarray(CELLS * 3); }
}
if ((await closed) !== 0 || n < 2) die(`could not read ${film} to the end: ${errors.trim().slice(0, 300)}`);

let failed = false;
for (const [name, { stretches, most }] of Object.entries(kinds)) {
  for (const s of stretches) {
    const fails = s.area >= FAIL_AREA;
    failed ||= fails;
    console.log(`${fails ? 'FAIL' : 'note'}  ${s.from.toFixed(2)}s to ${s.to.toFixed(2)}s: more than ${LIMIT} ${name === 'red' ? 'red flashes' : 'flashes'} in a second, over ${Math.round(s.area * 100)}% of the frame`);
  }
  console.log(`${name}: a quarter of the frame flashes at most ${most.flashes} times in a second${most.flashes ? `, up to ${most.at.toFixed(2)}s` : ''}`);
}
console.log(failed ? 'Slow it, dim it, or keep it to a small part of the frame.' : `${n} frames, nothing over the limit`);
process.exit(failed ? 1 : 0);

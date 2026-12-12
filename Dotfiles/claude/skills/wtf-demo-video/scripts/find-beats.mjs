/* find-beats.mjs — find the beat grid of a supplied music track.
 *
 *   node find-beats.mjs song.mp3 [--duration 60] [--one SECONDS] [--offbeat]
 *                       [--out beats.json]
 *
 * Reads the first --duration seconds and writes the same shape as beat-track.mjs:
 *   { "bpm": 120, "beat": 0.5, "beats": [0.2, 0.7, ...], "downbeats": [0.2, 2.2, ...] }
 * Times count from the start of the file, as render.mjs --audio plays it. Beside it
 * goes beat-check.wav: the track with a click on every beat, higher on each downbeat.
 *
 * Have someone listen to beat-check.wav before cutting to the grid. The script cannot
 * hear which beat starts a bar, and can land on the off-beat. --offbeat moves every
 * click half a beat, for when they fall between the beats. --one says roughly when a
 * bar starts, and the nearest click becomes a downbeat. Listen again after either.
 * It assumes one steady tempo in 4/4, and may report half or double the tempo you
 * would tap.
 *
 * The four-band onset measure follows Linnea by Emir C. (MIT,
 * https://github.com/emircesur/Linnea, see ../references/LICENSE-linnea).
 *
 * Requires ffmpeg on PATH. Exits 1 if the track has no clear steady beat,
 * or if there is under 10s of it to judge by.
 */
import { spawnSync } from 'node:child_process';
import { existsSync, writeFileSync } from 'node:fs';
import path from 'node:path';
import { flag as argFlag, rejectUnknown } from './lib.mjs';

const args = process.argv.slice(2);
const flag = (name, dflt) => argFlag(args, name, dflt);
rejectUnknown(args, ['duration', 'one', 'offbeat', 'out']);
const track = args[0];
const duration = Number(flag('duration', 60));
const oneArg = flag('one', null);
const one = oneArg == null ? null : Number(oneArg);
const out = flag('out', 'beats.json');
if (!track || track.startsWith('--') || !(duration > 0) || (one != null && !(one >= 0))) {
  console.error('usage: node find-beats.mjs TRACK [--duration SECONDS] [--one SECONDS] [--offbeat] [--out beats.json]');
  process.exit(2);
}
if (!existsSync(track)) {
  console.error(`no such track: ${track}`);
  process.exit(2);
}

const RATE = 11025, HOP = 128, HPS = RATE / HOP; // hops a second, 12ms each
const dec = spawnSync('ffmpeg', ['-v', 'error', '-t', String(duration), '-i', track, '-ac', '1', '-ar', String(RATE), '-f', 'f32le', '-'],
  { maxBuffer: 2 ** 30 });
if (dec.error || dec.status !== 0) {
  console.error(dec.error ? `ffmpeg failed to run: ${dec.error.message}` : `ffmpeg could not read ${track}: ${dec.stderr}`);
  process.exit(2);
}
const x = new Float32Array(Uint8Array.from(dec.stdout).buffer);
const hops = Math.floor(x.length / HOP), seconds = hops / HPS;
// Under about 10s there are so few beats that some grid fits even noise.
if (seconds < 9.9) {
  console.error(`only ${seconds.toFixed(1)}s of audio to judge by; find-beats needs at least 10s`);
  process.exit(1);
}

// How sharply the sound rises at each hop, summed over four frequency bands, so a
// quiet hat still counts under a loud bass.
const onset = new Float64Array(hops);
const CUT = [0.06, 0.2, 0.5], low = [0, 0, 0];
let prev = [0, 0, 0, 0];
for (let h = 0; h < hops; h++) {
  const energy = [0, 0, 0, 0];
  for (let i = h * HOP; i < (h + 1) * HOP; i++) {
    for (let k = 0; k < 3; k++) low[k] += CUT[k] * (x[i] - low[k]);
    const bands = [low[0], low[1] - low[0], low[2] - low[1], x[i] - low[2]];
    for (let k = 0; k < 4; k++) energy[k] += bands[k] ** 2;
  }
  const loud = energy.map((v) => Math.log(1 + (1000 * v) / HOP));
  onset[h] = loud.reduce((sum, v, k) => sum + Math.max(0, v - prev[k]), 0);
  prev = loud;
}
const near = (t) => {
  const i = Math.round(t * HPS);
  return Math.max(onset[i - 1] || 0, onset[i] || 0, onset[i + 1] || 0);
};

// Tempo and phase are searched together: fixing the tempo first lets a small error
// in it walk the grid off the beat.
let best = { score: 0 };
const search = (from, to, step) => {
  for (let bpm = from; bpm <= to; bpm += step) {
    const beat = 60 / bpm;
    const prior = Math.exp(-(Math.log2(bpm / 120) ** 2) / 1.6); // settles half against double tempo
    for (let first = 0; first < beat; first += 1 / HPS) {
      let sum = 0, n = 0;
      for (let t = first; t < seconds; t += beat) { sum += near(t); n++; }
      if ((sum / n) * prior > best.score) best = { score: (sum / n) * prior, bpm, beat, first, strength: sum / n };
    }
  }
};
search(70, 180, 0.1);
if (best.score) search(best.bpm - 0.1, best.bpm + 0.1, 0.01);
let mean = 0;
for (let h = 0; h < hops; h++) mean += near(h / HPS) / hops;
// Pink noise and a rubato orchestral piece score 1.3-1.4 here; songs with a beat, 1.7 and up.
// Scattered hits in near-silence score high too, so some stretch must have an onset on six
// beats in a row. One miss between hits is allowed: a slow song is found at double tempo.
let run = 0, longest = 0, missed = 0;
for (let t = best.first; t < seconds; t += best.beat) {
  if (near(t) > mean) { longest = Math.max(longest, ++run); missed = 0; }
  else if (++missed > 1) run = 0;
}
if (!best.score || best.strength / mean < 1.6 || longest < 6) {
  console.error(`no steady beat found in ${track}`);
  process.exit(1);
}

const { beat } = best;
const first = args.includes('--offbeat') ? (best.first + beat / 2) % beat : best.first;
const bar = one == null ? 0 : Math.max(0, Math.round((one - first) / beat)) % 4;
const beats = Array.from({ length: Math.ceil((seconds - first) / beat) }, (_, i) => +(first + i * beat).toFixed(3));
const downbeats = beats.filter((_, i) => i % 4 === bar);
writeFileSync(out, JSON.stringify({ bpm: +best.bpm.toFixed(1), beat: +beat.toFixed(4), beats, downbeats }, null, 1) + '\n');

const buf = Buffer.alloc(44 + x.length * 2);
buf.write('RIFF', 0); buf.writeUInt32LE(36 + x.length * 2, 4); buf.write('WAVEfmt ', 8);
buf.writeUInt32LE(16, 16); buf.writeUInt16LE(1, 20); buf.writeUInt16LE(1, 22);
buf.writeUInt32LE(RATE, 24); buf.writeUInt32LE(RATE * 2, 28); buf.writeUInt16LE(2, 32); buf.writeUInt16LE(16, 34);
buf.write('data', 36); buf.writeUInt32LE(x.length * 2, 40);
const mix = x.map((v) => v * 0.5);
for (const [i, t] of beats.entries()) {
  const hz = i % 4 === bar ? 1800 : 1000, at = Math.round(t * RATE);
  for (let k = 0; k < 0.05 * RATE && at + k < mix.length; k++) mix[at + k] += 0.5 * Math.exp(-k / 110) * Math.sin((2 * Math.PI * hz * k) / RATE);
}
mix.forEach((v, i) => buf.writeInt16LE(Math.round(Math.max(-1, Math.min(1, v)) * 32767), 44 + i * 2));
const check = path.join(path.dirname(out), 'beat-check.wav');
writeFileSync(check, buf);
console.log(`wrote ${out} (${best.bpm.toFixed(1)} BPM, first downbeat ${downbeats[0]}s) and ${check}; listen to it before cutting to this grid`);

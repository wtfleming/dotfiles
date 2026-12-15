/* sfx.mjs — sound effects made from nothing, the voice, and the final mix.
 *
 *   node sfx.mjs sounds.json [--music music.wav] [--music-db -6]     writes effects.wav and mix.wav
 *
 * sounds.json:
 *   { "seconds": 6, "events": [ { "kind": "impact", "at": 4.21, "db": -3, "weight": 0.9 },
 *                               { "kind": "whoosh", "at": 3.5, "db": -12, "length": 0.5, "pan": -0.6, "panTo": 0.6 } ] }
 *
 * `at` is when a sound LANDS: an impact's blow, a whoosh's loudest point, the end of a riser. So it is the
 * time of the frame it belongs to. Kinds: impact, step, whoosh, riser, click, drone.
 * weight 0 is light and bright, 1 heavy and low. db is -6 unless given, pan runs from -1 to 1.
 *
 * { "kind": "voice", "line": "late", "at": 2.5 } plays voice/late.wav, made by voice.py, from that second. Its db is
 * against the usual level of speech, 0 unless given, and it is always in the middle. Two lines may not overlap, and the last must end before the film.
 *
 * The music dips under the louder effects, and by 10 dB from just before the voice until just after it. The mix is
 * set to -14 LUFS. Someone has to listen to it.
 *
 * The sounds are adapted from sound-kit.mjs in Unparalleled Motion Design by Subhradeep Sarkar (MIT,
 * https://github.com/Phantom-Con-Artist/unparalleled-motion-design, see ../references/LICENSE-umd).
 */
import { spawnSync } from 'node:child_process';
import { existsSync, readFileSync, writeFileSync } from 'node:fs';

const RATE = 48000, TAU = Math.PI * 2;
const die = (message) => { console.error(message); process.exit(2); };

// Seeded, from -1 to 1. Every event has its own seed, so a repeated sound is never an exact copy.
const dice = (seed) => {
  let a = seed >>> 0;
  return () => {
    a = (a + 0x6d2b79f5) | 0;
    let t = Math.imul(a ^ (a >>> 15), 1 | a);
    t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
    return ((t ^ (t >>> 14)) >>> 0) / 2147483648 - 1;
  };
};
const make = (length, sample) => Float32Array.from({ length: Math.max(1, Math.round(length * RATE)) }, (_, i, n = length * RATE) => sample(i / RATE, i / n));
// Noise through a band-pass whose centre moves, which is what gives air a direction.
function air(length, random, hz, q) {
  let low = 0, band = 0;
  return make(length, (t, p) => {
    const f = 2 * Math.sin(Math.PI * Math.min(0.22, hz(p) / RATE));
    low += f * band;
    band += f * (random() - low - band / q);
    return band;
  });
}

// Each returns the sound, and the second inside it that lands on `at`.
const KINDS = {
  impact({ length = 1.8, weight = 0.6, random }) {
    const base = 110 - 45 * weight;
    let phase = 0, soft = 0;
    return [make(length, (t) => {
      const n = random();
      phase += (TAU * (base * 0.5 + base * Math.exp(-t * 22))) / RATE;
      soft += (n - soft) * 0.12;
      return Math.tanh(1.5 * (Math.sin(phase) * Math.exp(-t * (4.5 - 2.5 * weight)) + soft * Math.exp(-t * 42) * 1.1 + n * Math.exp(-t * 320) * 0.25));
    }), 0.006];
  },
  step({ length = 0.25, weight = 0.4, random }) {
    let soft = 0;
    return [make(length, (t) => {
      soft += (random() - soft) * (0.3 - 0.22 * weight);
      return Math.sin(TAU * (150 - 90 * weight) * t) * Math.exp(-t * 30) + soft * Math.exp(-t * 45) * 1.6;
    }), 0.004];
  },
  whoosh({ length = 0.7, weight = 0.5, random }) {
    const peak = 0.62, x = air(length, random, (p) => 160 + (2600 - 1900 * weight) * Math.exp(-(((p - peak) / 0.26) ** 2)), 1.1);
    return [x.map((v, i) => { const p = i / x.length; return v * (p < peak ? (p / peak) ** 2.4 : Math.exp(-(p - peak) * 9)); }), length * peak];
  },
  riser({ length = 1.6, weight = 0.5, random }) {
    let phase = 0;
    const x = air(length, random, (p) => 180 + (2400 - 1400 * weight) * p ** 2.2, 1.6);
    return [x.map((v, i) => { const p = i / x.length; phase += (TAU * (55 + 55 * p * p)) / RATE; return (v * 0.8 + Math.sin(phase) * 0.25) * p ** 2.6 * Math.min(1, (1 - p) * 90); }), length];
  },
  click({ length = 0.16, weight = 0.5, random }) {
    const gap = 0.022 + 0.01 * weight;   // two contacts close together, as a real switch makes
    const contact = (t) => (t < 0 ? 0 : random() * Math.exp(-t * 900) * 0.8 + Math.sin(TAU * (1500 - 900 * weight) * t) * Math.exp(-t * 210) + Math.sin(TAU * (240 - 90 * weight) * t) * Math.exp(-t * 60) * 0.9);
    return [make(length, (t) => 0.45 * contact(t) + contact(t - gap)), gap];
  },
  drone({ length = 10, note = 55, random }) {
    let soft = 0;
    const a = random() * Math.PI, b = random() * Math.PI;
    return [make(length, (t) => {
      soft += (random() - soft) * 0.008;
      return (Math.sin(TAU * note * t + a) * 0.7 + Math.sin(TAU * note * 2.003 * t + b) * 0.2 + soft * 5) * Math.min(1, t / 1.2, (length - t) / 1.2);
    }), 0];
  },
};

// A small room: four combs and an all-pass, a little different on each side.
function room(dry, offset) {
  const wet = new Float32Array(dry.length);
  for (const delay of [1557, 1617, 1491, 1422]) {
    const line = new Float32Array(delay + offset);
    let dull = 0;
    for (let i = 0; i < dry.length; i++) {
      const k = i % line.length, y = line[k];
      dull += (y - dull) * 0.45;
      line[k] = dry[i] + dull * 0.8;
      wet[i] += y * 0.25;
    }
  }
  const line = new Float32Array(556 + offset);
  return wet.map((x, i) => { const k = i % line.length, y = line[k]; line[k] = x + y * 0.5; return y - x * 0.5; });
}

const args = process.argv.slice(2);
const flag = (name) => { const i = args.indexOf(name); if (i < 0) return undefined; const v = args.splice(i, 2)[1]; return v || die(`${name} needs a value`); };
const music = flag('--music'), musicDb = Number(flag('--music-db') ?? -6);
if (args.length !== 1 || args[0].startsWith('--')) die('usage: sfx.mjs sounds.json [--music music.wav] [--music-db -6]');
if (music && !existsSync(music)) die(`no such file: ${music}`);
if (!Number.isFinite(musicDb)) die('--music-db needs a number');
let sounds;
try { sounds = JSON.parse(readFileSync(args[0], 'utf8')); } catch (e) { die(`${args[0]}: ${e.message}`); }
const { seconds, events = [] } = sounds ?? {};
if (!(Number.isFinite(seconds) && seconds > 0)) die('sounds.json needs "seconds", the length of the film, as a number');
if (!events.length) die('sounds.json has no events');

let script = {};
try { if (existsSync('voice.js')) script = JSON.parse(readFileSync('voice.js', 'utf8').split('=').slice(1).join('=')); } catch (e) { die(`voice.js is damaged, so run voice.py again: ${e.message.split('\n')[0]}`); }
/* A spoken line at 48 kHz, brought to one level, since they come out of the model at several. */
function spoken(line, where) {
  if (!/^[a-z0-9-]+$/.test(line ?? '')) die(`${where}: "line" must be a name from lines.json`);
  // voice/ may still hold lines that have since been taken out of the script.
  if (!Object.hasOwn(script, line)) die(`${where}: no line called ${line} in voice.js; run voice.py`);
  const file = `voice/${line}.wav`;
  if (!existsSync(file)) die(`${where}: no ${file}; run voice.py`);
  const r = spawnSync('ffmpeg', ['-loglevel', 'error', '-i', file, '-f', 'f32le', '-ac', '1', '-ar', String(RATE), '-'], { maxBuffer: 2 ** 30 });
  if (r.error || r.status !== 0) die(`${where}: ${r.error?.message ?? r.stderr}`);
  const x = Float32Array.from({ length: r.stdout.length >> 2 }, (_, i) => r.stdout.readFloatLE(i * 4));
  const top = x.reduce((m, v) => Math.max(m, Math.abs(v)), 0);
  if (!(top > 0.001)) die(`${where}: ${file} is silent`);
  let sum = 0, n = 0;
  for (const v of x) if (Math.abs(v) > top / 20) { sum += v * v; n++; }   // the pauses do not count
  return x.map((v) => v * (0.1 / Math.sqrt(sum / n)));
}

const size = Math.round(seconds * RATE), sides = [new Float32Array(size), new Float32Array(size)], voice = new Float32Array(size), said = [];
events.forEach((event, k) => {
  const { kind, at, db = kind === 'voice' ? 0 : -6, pan = 0, panTo = pan } = event ?? {}, where = `event ${k + 1} (${kind})`;
  if (kind !== 'voice' && !Object.hasOwn(KINDS, kind)) die(`${where}: no such sound; there are ${Object.keys(KINDS).join(', ')}, voice`);
  if (!(Number.isFinite(at) && at >= 0 && at <= seconds)) die(`${where}: "at" must be a number, a second inside the film, 0 to ${seconds}`);
  // One value that is not a number would silence the whole track.
  for (const name of ['db', 'pan', 'panTo', 'length', 'weight', 'note']) if (event[name] !== undefined && !Number.isFinite(event[name])) die(`${where}: "${name}" must be a number`);
  if (event.length <= 0) die(`${where}: "length" must be more than 0`);
  if (kind === 'voice') {
    const x = spoken(event.line, where), to = at + x.length / RATE, gain = 10 ** (db / 20), from = Math.round(at * RATE);
    if (to > seconds + 0.01) die(`${event.line} ends at ${to.toFixed(2)}s, after the film does (${seconds}s)`);
    const other = said.find((o) => at < o.to && o.at < to);
    if (other) die(`${event.line} (${at}s to ${to.toFixed(2)}s) talks over ${other.line} (${other.at}s to ${other.to.toFixed(2)}s)`);
    said.push({ line: event.line, at, to });
    for (let i = 0; i < x.length && from + i < size; i++) voice[from + i] += x[i] * gain;
    return;
  }
  const [x, lands] = KINDS[kind]({ ...event, random: dice(k * 104729 + 7932) });
  const loudest = x.reduce((m, v) => Math.max(m, Math.abs(v)), 0), gain = 10 ** (db / 20) / loudest, from = Math.round((at - lands) * RATE);
  for (let i = Math.max(0, -from); i < x.length && from + i < size; i++) {
    const turn = ((pan + (panTo - pan) * (i / x.length) + 1) * Math.PI) / 4;
    sides[0][from + i] += x[i] * gain * Math.cos(turn) * Math.SQRT2;
    sides[1][from + i] += x[i] * gain * Math.sin(turn) * Math.SQRT2;
  }
});
sides.forEach((side, s) => room(side, s * 37).forEach((v, i) => { side[i] += v * 0.18; }));
let peak = 0.7;
for (const side of sides) for (const v of side) peak = Math.max(peak, Math.abs(v));

function save(name, [left, right], gain) {
  const wav = Buffer.alloc(44 + size * 4);
  wav.write('RIFF', 0); wav.writeUInt32LE(36 + size * 4, 4); wav.write('WAVEfmt ', 8);
  wav.writeUInt32LE(16, 16); wav.writeUInt16LE(1, 20); wav.writeUInt16LE(2, 22); wav.writeUInt32LE(RATE, 24);
  wav.writeUInt32LE(RATE * 4, 28); wav.writeUInt16LE(4, 32); wav.writeUInt16LE(16, 34);
  wav.write('data', 36); wav.writeUInt32LE(size * 4, 40);
  for (let i = 0; i < size; i++) [left, right].forEach((side, s) => wav.writeInt16LE(Math.round(Math.max(-1, Math.min(1, side[i] * gain)) * 32767), 44 + i * 4 + s * 2));
  writeFileSync(name, wav);
}
save('effects.wav', sides, 0.7 / peak);
if (said.length) save('voice.wav', [voice, voice], 1);

// Where the music is down: from 0.4 s before a line to 0.6 s after it. It stays down through a gap too short to rise in.
const spans = [];
for (const { at, to } of said.sort((a, b) => a.at - b.at)) {
  if (spans.length && at - spans.at(-1).to < 1.5) spans.at(-1).to = to; else spans.push({ at, to });
}
const dip = spans.map(({ at, to }) => `clip(min((t-${at - 0.4})/0.4,(${to + 0.6}-t)/0.6),0,1)`).join('+');

const inputs = ['-hide_banner', '-nostats', '-y', '-i', 'effects.wav', ...(said.length ? ['-i', 'voice.wav'] : []), ...(music ? ['-i', music] : [])];
const over = said.length ? '[1:a]' : '', tracks = 1 + (said.length > 0) + Boolean(music);
// Trimmed after the compressor and not before: ffmpeg 8's can drop the last second of inputs that end.
const mix = music
  ? `[${tracks - 1}:a]aresample=${RATE},volume=${musicDb}dB${dip && `,asetnsamples=256,volume='pow(10,-0.5*(${dip}))':eval=frame`},apad[m];[0:a]asplit[e][k];[k]apad[key];[m][key]sidechaincompress=threshold=0.06:ratio=2.5:attack=5:release=220,atrim=0:${seconds}[under];[under][e]${over}amix=inputs=${tracks}:normalize=0`
  : `[0:a]${over}amix=inputs=${tracks}:normalize=0`;
const ffmpeg = (rest) => {
  const r = spawnSync('ffmpeg', [...inputs, ...rest], { encoding: 'utf8' });
  if (r.error || r.status !== 0) die(`ffmpeg failed: ${r.error?.message ?? r.stderr.trim().split('\n').slice(-3).join('\n')}`);
  return r.stderr;
};
const loud = Number(/ I:\s+(-?[\d.]+) LUFS/.exec(ffmpeg(['-filter_complex', `${mix},ebur128[o]`, '-map', '[o]', '-f', 'null', '-']).split('Summary:').pop())?.[1]);
// Under 0.4 s of sound has no loudness to measure. Leave such a mix as it is.
const lift = loud > -60 ? -14 - loud : 0;
ffmpeg(['-filter_complex', `${mix},volume=${lift}dB,alimiter=limit=0.84:level=disabled[o]`, '-map', '[o]', '-ar', String(RATE), '-c:a', 'pcm_s16le', 'mix.wav']);
const unsaid = Object.keys(script).filter((line) => !said.some((s) => s.line === line));
if (unsaid.length) console.log(`NEVER SAID: ${unsaid.join(', ')}. say() starts a line on the frame where its count is exactly 0.`);
console.log(`mix.wav: ${events.length - said.length} sounds${said.length ? ` and ${said.length} spoken lines` : ''}${music ? ' over the music' : ''}, ${seconds}s. Nobody has heard it yet: ask the user to listen.`);

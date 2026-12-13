/* core.js: numbers, seeded randomness, noise, colour, and two small stores. Load it before the rest of the kit.
   Plain scripts on one global, KIT, so a page opens from a file and render.mjs can film it.
   Colours here are [r, g, b], 0..255. pixels.js packs them into whole pixels. */
(() => {
const KIT = (globalThis.KIT ??= {});
const TAU = Math.PI * 2;

// ---------------------------------------------------------------- numbers
const clamp = (v, lo = 0, hi = 1) => (v < lo ? lo : v > hi ? hi : v);
const lerp = (a, b, t) => a + (b - a) * t;
/* 0 at edge0, 1 at edge1, eased at both ends. */
const smoothstep = (edge0, edge1, v) => {
  const t = clamp((v - edge0) / (edge1 - edge0));
  return t * t * (3 - 2 * t);
};
/* A remainder that is never negative: what scrolls off one side comes back on the other. */
const wrap = (v, span) => ((v % span) + span) % span;
/* The signed turn from angle a to angle b, the short way round: -pi..pi. */
const angleDiff = (a, b) => {
  const d = (b - a) % TAU;
  return d > Math.PI ? d - TAU : d < -Math.PI ? d + TAU : d;
};

// ---------------------------------------------------------------- seeded randomness
/* One well-mixed 32-bit integer (Jenkins). */
function hash32(n) {
  let a = n | 0;
  a = (a + 0x7ed55d16 + (a << 12)) | 0;
  a = (a ^ 0xc761c23c ^ (a >>> 19)) | 0;
  a = (a + 0x165667b1 + (a << 5)) | 0;
  a = ((a + 0xd3a2646c) ^ (a << 9)) | 0;
  a = (a + 0xfd7046c5 + (a << 3)) | 0;
  a = (a ^ 0xb55a4f09 ^ (a >>> 16)) | 0;
  return a >>> 0;
}
/* A string as a 32-bit integer: FNV-1a, then hash32, so "a1" and "a2" come out unrelated. */
function hashString(s) {
  let h = 2166136261;
  for (let i = 0; i < s.length; i++) h = Math.imul(h ^ s.charCodeAt(i), 16777619);
  return hash32(h);
}
/* The number a seed stands for, 1 or more: words are hashed, whole numbers of up to 15 digits are themselves, nothing is 1. */
function seedOf(value) {
  const s = String(value ?? '').trim();
  if (/^\d{1,15}$/.test(s)) return Math.max(1, +s);
  return s ? (hashString(s.toLowerCase()) % 99999) + 1 : 1;
}
/* A stream of numbers in [0, 1) from a seed (mulberry32). Every draw moves the stream on, so adding a draw in the
   middle changes everything after it: give each kind of thing a stream of its own, new SeededRandom(SEED + 5). */
class SeededRandom {
  constructor(seed) {
    this.s = hash32((typeof seed === 'string' ? hashString(seed) : seed) ^ 0x9e3779b9) || 1;
  }
  next() {
    this.s = (this.s + 0x6d2b79f5) | 0;
    let t = this.s;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  }
  range(a, b) { return a + (b - a) * this.next(); }
  int(a, b) { return Math.floor(this.range(a, b + 1)); } // both ends included
  chance(p) { return this.next() < p; }
  sign() { return this.next() < 0.5 ? -1 : 1; }
  pick(list) { return list[Math.floor(this.next() * list.length)]; }
}
/* A number in [0, 1) for the i-th thing, with no stream to carry: the 7th star is always the 7th star. */
const indexRandom = (i, seed) => hash32((i * 374761393) ^ hash32(seed)) / 4294967296;
/* The same for a whole-number point of a grid, as an integer (to pick from a list) and in [0, 1). */
const latticeHash = (x, y, seed = 0) => hash32((x * 374761393) ^ hash32((y * 668265263) ^ (seed * 1274126177)));
const latticeRandom = (x, y, seed = 0) => latticeHash(x, y, seed) / 4294967296;

// ---------------------------------------------------------------- noise: 0..1, smooth, the same at the same place
/* Gradient noise round 0: a random slope at each grid point, blended. corner(x, y) is the slope's angle. */
function gradients(x, y, corner) {
  const xi = Math.floor(x), yi = Math.floor(y), fx = x - xi, fy = y - yi;
  const fade = (t) => t * t * t * (t * (t * 6 - 15) + 10);
  const at = (i, j) => {
    const a = corner(xi + i, yi + j);
    return Math.cos(a) * (fx - i) + Math.sin(a) * (fy - j);
  };
  const u = fade(fx), v = fade(fy), a = at(0, 0), b = at(1, 0), c = at(0, 1), d = at(1, 1);
  return a + (b - a) * u + (c - a) * v + (a - b - c + d) * u * v;
}
const slopes = (seed) => (x, y) => latticeRandom(x, y, seed) * TAU;
const gradientNoise = (x, y, seed = 0) => clamp(0.5 + gradients(x, y, slopes(seed)));
/* Several scales added, each finer one fainter: land, clouds, moisture. It hugs the middle: half of it lies within
   0.41..0.59, so a threshold of 0.7 is rare. Use levelCut to ask for a share instead. */
function fractalNoise(x, y, seed = 0, octaves = 4, gain = 0.5, lacunarity = 2) {
  let sum = 0, amp = 1, total = 0;
  for (let o = 0; o < octaves; o++) {
    sum += amp * gradients(x, y, slopes(seed + o * 101));
    total += amp;
    amp *= gain;
    x *= lacunarity;
    y *= lacunarity;
  }
  return clamp(0.5 + sum / total);
}
/* Fractal noise folded at its middle: the highs are thin sharp lines (cracks, veins, ridges, streams). */
function ridgedNoise(x, y, seed = 0, octaves = 3) {
  let sum = 0, amp = 1, total = 0;
  for (let o = 0; o < octaves; o++) {
    sum += amp * clamp(1 - 2 * Math.abs(gradients(x, y, slopes(seed + o * 57))));
    total += amp;
    amp *= 0.5;
    x *= 2;
    y *= 2;
  }
  return sum / total;
}
/* Noise along a line: a gust, a drifting heading, a skyline. */
const noiseLine = (x, seed = 0) => gradientNoise(x, seed * 0.731 + 7.3, seed);
/* A size x size square of noise whose edges meet, to scroll for ever by reading it at a wrapped offset. */
function noiseTile(size, cells, seed) {
  const out = new Float32Array(size * size), corner = (x, y) => latticeRandom(wrap(x, cells), wrap(y, cells), seed) * TAU;
  for (let y = 0, i = 0; y < size; y++)
    for (let x = 0; x < size; x++, i++) out[i] = clamp(0.5 + gradients((x * cells) / size, (y * cells) / size, corner));
  return out;
}

// ---------------------------------------------------------------- colour
const hexToRgb = (hex) => {
  const s = hex.replace('#', ''), n = parseInt(s.length === 3 ? s.replace(/./g, '$&$&') : s, 16);
  return [(n >> 16) & 255, (n >> 8) & 255, n & 255];
};
const rgbToHex = (c) => '#' + c.map((v) => Math.round(clamp(v, 0, 255)).toString(16).padStart(2, '0')).join('');
const rgba = (c, alpha = 1) => `rgba(${c[0] | 0},${c[1] | 0},${c[2] | 0},${alpha})`;
const mixColour = (a, b, t) => [0, 1, 2].map((i) => a[i] + (b[i] - a[i]) * t);
/* Toward black below 0, toward white above it, -1..1. */
const shade = (c, k) => mixColour(c, k < 0 ? [0, 0, 0] : [255, 255, 255], Math.abs(k));
/* [hue 0..360, saturation 0..1, lightness 0..1] */
function rgbToHsl([r, g, b]) {
  r /= 255; g /= 255; b /= 255;
  const mx = Math.max(r, g, b), mn = Math.min(r, g, b), l = (mx + mn) / 2, d = mx - mn;
  if (!d) return [0, 0, l];
  const h = mx === r ? ((g - b) / d) % 6 : mx === g ? (b - r) / d + 2 : (r - g) / d + 4;
  return [wrap(h * 60, 360), Math.min(1, d / (1 - Math.abs(2 * l - 1))), l];
}
function hslToRgb([h, s, l]) {
  const k = (n) => wrap(n + h / 30, 12), a = s * Math.min(l, 1 - l);
  return [0, 8, 4].map((n) => 255 * (l - a * Math.max(-1, Math.min(k(n) - 3, 9 - k(n), 1))));
}
/* A hue moved part of the way toward another, the short way. A hue over 100 degrees away only leans, because half way
   round passes through a third colour. */
const hueToward = (h, to, t) => {
  const d = wrap(to - h + 180, 360) - 180;
  return wrap(h + d * t * (Math.abs(d) > 100 ? 0.25 : 1), 360);
};
/* One grade for a whole palette, so colours picked one at a time look like one picture. Every key is optional.
   hue and hueMix pull every hue one way; sat and contrast multiply; light adds; warm is -1 (blue) .. 1 (amber). */
function gradeColour(hex, { hue, hueMix = 0, sat = 1, light = 0, contrast = 1, warm = 0 } = {}) {
  let [h, s, l] = rgbToHsl(hexToRgb(hex));
  if (hue !== undefined) h = hueToward(h, hue, hueMix);
  l = clamp(0.5 + (clamp(l + light) - 0.5) * contrast);
  const c = hslToRgb([h, clamp(s * sat), l]);
  return rgbToHex([c[0] + 46 * warm, c[1] + 12 * warm, c[2] - 46 * warm]);
}

// ---------------------------------------------------------------- stores
/* Things drawn once and stamped many times: get(key, make). Past the limit the oldest is dropped. */
function stampCache(limit = 1500) {
  const kept = new Map();
  return {
    get(key, make) {
      if (!kept.has(key)) {
        kept.set(key, make());
        if (kept.size > limit) kept.delete(kept.keys().next().value);
      }
      return kept.get(key);
    },
  };
}
/* Life that moves a step at a time, made safe to seek. make() builds the state, step(state, t, dt) moves it on, and the
   function returned gives the state at any t. Going back starts again from make(), so a frame never depends on the
   frames asked for before it. All of the state, its random stream included, has to live in what make() returns. */
function replay(dt, make, step) {
  let n = 0, state = null;
  return (t) => {
    const want = Math.floor(t / dt + 1e-6);
    if (!state || want < n) { state = make(); n = 0; }
    while (n < want) { n++; step(state, n * dt, dt); }
    return state;
  };
}

Object.assign(KIT, {
  clamp, lerp, smoothstep, wrap, angleDiff,
  hash32, hashString, seedOf, SeededRandom, indexRandom, latticeHash, latticeRandom,
  gradientNoise, fractalNoise, ridgedNoise, noiseLine, noiseTile,
  hexToRgb, rgbToHex, rgba, mixColour, shade, rgbToHsl, hslToRgb, hueToward, gradeColour,
  stampCache, replay,
});
})();

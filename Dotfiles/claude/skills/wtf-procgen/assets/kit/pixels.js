/* pixels.js: pixel art, drawn a whole pixel at a time with no anti-aliasing.
   A picture is a buffer { w, h, px }: px is a Uint32Array of packed colours, row by row, 0 for nothing. A sprite is a
   buffer with an anchor (ax, ay), the point of it that stands on the ground. Put a finished frame on a canvas with
   putImageData(new ImageData(new Uint8ClampedArray(r.px.buffer), r.w, r.h), 0, 0). */
(() => {
const KIT = globalThis.KIT;
const { clamp, lerp, wrap, rgbToHsl, hslToRgb, latticeRandom, fractalNoise, noiseTile } = KIT;
const R = (c) => c & 255, G = (c) => (c >>> 8) & 255, B = (c) => (c >>> 16) & 255;

// ---------------------------------------------------------------- packed colours: 0xAABBGGRR, as ImageData keeps them
const packRgb = (r, g, b) => ((255 << 24) | ((b & 255) << 16) | ((g & 255) << 8) | (r & 255)) >>> 0;
const mixPacked = (a, b, t) => packRgb(lerp(R(a), R(b), t), lerp(G(a), G(b), t), lerp(B(a), B(b), t));
const scalePacked = (c, k) => packRgb(Math.min(255, R(c) * k), Math.min(255, G(c) * k), Math.min(255, B(c) * k));
/* A colour k steps along a pixel artist's ramp: darker (below 0) turns toward blue-violet and richer, lighter toward
   yellow and paler. Shadows that only darken look dead. Make ramps with this, not with scalePacked. But sand and other
   pale oranges pass through red on the way and come out neon: darken those with mixPacked toward one violet. */
function hueShiftTone(c, k) {
  const [h, s, l] = rgbToHsl([R(c), G(c), B(c)]), pale = l > 0.72 ? 0.45 : 1;
  const turn = wrap((k < 0 ? 250 : 52) - h + 180, 360) - 180;
  return packRgb(...hslToRgb([
    h + turn * Math.min(0.32, Math.abs(k) * 0.075) * pale,
    clamp(s * (k < 0 ? 1 - 0.07 * k * pale : 1 - 0.14 * k)),
    clamp(k < 0 ? l * 0.8 ** -k : l + (1 - l) * (1 - 0.72 ** k), 0.02, 0.97),
  ]));
}

// ---------------------------------------------------------------- dither
const BAYER = [0, 8, 2, 10, 12, 4, 14, 6, 3, 11, 1, 9, 15, 7, 13, 5];
/* Show a share t of one thing among another where t > bayerThreshold(x, y): spread evenly, and still as things move. */
const bayerThreshold = (x, y) => (BAYER[((y & 3) << 2) | (x & 3)] + 0.5) / 16;
/* Whether a pixel near the border of two regions belongs to the other. f: the other's share, from 0 at the far side of
   the border. n: the pixel's own random number, so the pattern does not read as a screen. */
const ditheredBorder = (f, x, y, n) => f > 0 && f > bayerThreshold(x, y) * 0.5 + 0.25 * (n - 0.5);

// ---------------------------------------------------------------- drawing into a buffer
const buffer = (w, h) => ({ w, h, px: new Uint32Array(w * h) });
/* Calls at(x, y, i) for every pixel of an ellipse that is inside the buffer. */
function inEllipse(r, cx, cy, rx, ry, at) {
  if (rx < 0.5 || ry < 0.5) { cx = Math.round(cx); cy = Math.round(cy); rx = Math.max(rx, 0.1); ry = Math.max(ry, 0.1); }
  for (let y = Math.max(0, Math.ceil(cy - ry)); y <= Math.min(r.h - 1, Math.floor(cy + ry)); y++) {
    const dx = rx * Math.sqrt(Math.max(0, 1 - ((y - cy) / ry) ** 2));
    for (let x = Math.max(0, Math.ceil(cx - dx)); x <= Math.min(r.w - 1, Math.floor(cx + dx)); x++) at(x, y, y * r.w + x);
  }
}
const fillEllipse = (r, cx, cy, rx, ry, c) => inEllipse(r, cx, cy, rx, ry, (x, y, i) => (r.px[i] = c));
/* See-through without mixing colours: a share alpha of its pixels (smoke, dust, a splash). */
const ditherEllipse = (r, cx, cy, rx, ry, c, alpha) =>
  inEllipse(r, cx, cy, rx, ry, (x, y, i) => { if (bayerThreshold(x, y) < alpha) r.px[i] = c; });
/* A shadow: what is there multiplied by k, a little bluer. */
const shadeEllipse = (r, cx, cy, rx, ry, k = 0.72) =>
  inEllipse(r, cx, cy, rx, ry, (x, y, i) => {
    const c = r.px[i];
    r.px[i] = packRgb(R(c) * (k - 0.02), G(c) * k, Math.min(255, B(c) * (k + 0.06)));
  });
/* A limb or a branch: a line as thick as ra at one end and rb at the other (radii). */
function fillCapsule(r, xa, ya, ra, xb, yb, rb, c) {
  const n = Math.max(1, Math.ceil(Math.hypot(xb - xa, yb - ya) * 1.5));
  for (let i = 0; i <= n; i++) {
    const t = i / n, k = lerp(ra, rb, t);
    fillEllipse(r, lerp(xa, xb, t), lerp(ya, yb, t), k, k, c);
  }
}
/* plot(x, y) for each pixel of a line one pixel wide. It is not clipped: check the bounds in plot. */
function lineCells(xa, ya, xb, yb, plot) {
  let x = Math.round(xa), y = Math.round(ya);
  xb = Math.round(xb);
  yb = Math.round(yb);
  const dx = Math.abs(xb - x), dy = -Math.abs(yb - y), sx = x < xb ? 1 : -1, sy = y < yb ? 1 : -1;
  for (let e = dx + dy; ; ) {
    plot(x, y);
    if (x === xb && y === yb) return;
    const e2 = 2 * e;
    if (e2 >= dy) { e += dy; x += sx; }
    if (e2 <= dx) { e += dx; y += sy; }
  }
}
/* A filled polygon of [x, y] points. */
function fillPolygon(r, pts, c) {
  const ys = pts.map((p) => p[1]);
  for (let y = Math.max(0, Math.ceil(Math.min(...ys))); y <= Math.min(r.h - 1, Math.floor(Math.max(...ys))); y++) {
    const xs = [];
    pts.forEach((a, i) => {
      const b = pts[(i + 1) % pts.length];
      if ((a[1] <= y) !== (b[1] <= y)) xs.push(a[0] + ((y - a[1]) / (b[1] - a[1])) * (b[0] - a[0]));
    });
    xs.sort((p, q) => p - q);
    for (let i = 0; i + 1 < xs.length; i += 2)
      for (let x = Math.max(0, Math.ceil(xs[i])); x <= Math.min(r.w - 1, Math.floor(xs[i + 1])); x++) r.px[y * r.w + x] = c;
  }
}
/* A line round everything drawn. It needs one empty pixel of margin. */
function outlinePass(r, ink) {
  const { w, h, px } = r, hit = [];
  for (let y = 0, i = 0; y < h; y++)
    for (let x = 0; x < w; x++, i++)
      if (!px[i] && ((x > 0 && px[i - 1]) || (x < w - 1 && px[i + 1]) || (y > 0 && px[i - w]) || (y < h - 1 && px[i + w]))) hit.push(i);
  for (const i of hit) px[i] = ink;
}

// ---------------------------------------------------------------- sprites
/* A buffer cut down to what was drawn in it, anchored at (ax, ay) of the buffer. */
function trimSprite(r, ax, ay) {
  let xa = r.w, ya = r.h, xb = -1, yb = -1;
  for (let y = 0, i = 0; y < r.h; y++)
    for (let x = 0; x < r.w; x++, i++)
      if (r.px[i]) { xa = Math.min(xa, x); xb = Math.max(xb, x); ya = Math.min(ya, y); yb = y; }
  if (xb < 0) return { ...buffer(1, 1), ax: 0, ay: 0 };
  const s = { ...buffer(xb - xa + 1, yb - ya + 1), ax: ax - xa, ay: ay - ya };
  for (let y = 0; y < s.h; y++) s.px.set(r.px.subarray((ya + y) * r.w + xa, (ya + y) * r.w + xb + 1), y * s.w);
  return s;
}
/* A sprite written as rows of letters, "." empty, each letter read through colourOf. ink: an outline round it (none if
   left out). It stands on the middle of its bottom row. */
function spriteFromRows(rows, colourOf, ink) {
  const r = buffer(Math.max(...rows.map((row) => row.length)) + 2, rows.length + 2);
  rows.forEach((row, y) => [...row].forEach((ch, x) => { if (ch !== '.' && ch !== ' ') r.px[(y + 1) * r.w + x + 1] = colourOf(ch); }));
  if (ink) outlinePass(r, ink);
  return { ...r, ax: r.w >> 1, ay: r.h - 2 };
}
/* A sprite stamped with its anchor on (x, y). flip: mirrored. sway(up): pixels to shift a row that is up above the foot,
   to bend a tree without drawing it again. z: the row of the land it stands on, when r has a depth map r.z (one row
   number per pixel): it is hidden where something nearer is already drawn. */
function blitSprite(r, s, x, y, { flip = false, sway, z } = {}) {
  const oy = Math.round(y - s.ay), ox = Math.round(x - (flip ? s.w - 1 - s.ax : s.ax));
  for (let sy = Math.max(0, -oy); sy < Math.min(s.h, r.h - oy); sy++) {
    const dx = ox + (sway ? Math.round(sway(s.ay - sy)) : 0);
    for (let sx = Math.max(0, -dx); sx < Math.min(s.w, r.w - dx); sx++) {
      const c = s.px[sy * s.w + (flip ? s.w - 1 - sx : sx)], i = (oy + sy) * r.w + dx + sx;
      if (!c) continue;
      if (z !== undefined) {
        if (r.z[i] > z) continue;
        r.z[i] = z;
      }
      r.px[i] = c;
    }
  }
}

// ---------------------------------------------------------------- plants
/* A crown of leaves: round clumps about (cx, cy), each lit on its own and the crown lit as a whole from the upper left.
   leaf: four colours, dark to light. bloom: a colour dotted over it. */
function leafCrown(r, random, cx, cy, rx, ry, leaf, { clumps = Math.max(4, Math.round((rx * ry) / 7)), bloom, bloomEvery = 9 } = {}) {
  const mark = 0xff000001, balls = [[cx, cy, Math.min(rx, ry) * 0.6]], inside = [];
  for (let k = 0; k < clumps; k++) {
    const a = random.range(0, Math.PI * 2), d = Math.sqrt(random.next()) * 0.62;
    balls.push([cx + Math.cos(a) * d * rx, cy + Math.sin(a) * d * ry, random.range(0.34, 0.52) * Math.min(rx, ry) + 0.8]);
  }
  for (const [x, y, q] of balls) fillEllipse(r, x, y, q, q, mark);
  for (let i = 0; i < r.px.length; i++) if (r.px[i] === mark) inside.push(i);
  for (const i of inside) {
    const x = i % r.w, y = (i / r.w) | 0;
    let best = 1e9, c;
    for (const q of balls) {
      const d = Math.hypot(x - q[0], y - q[1]) / q[2];
      if (d < best) { best = d; c = q; }
    }
    const whole = (-(x - cx) / rx) * 0.55 - ((y - cy) / ry) * 0.85;
    const own = 1 - Math.hypot(x - (c[0] - c[2] * 0.32), y - (c[1] - c[2] * 0.42)) / (c[2] * 1.05);
    const t = whole * 0.55 + (own - 0.42) * 1.25 + ((x * 7 + y * 13) % 5 === 0 ? 0.1 : 0);
    const step = t > 0.72 ? 3 : t > 0.18 ? 2 : t > -0.42 ? 1 : 0;
    r.px[i] = bloom && step && (x * 31 + y * 17) % bloomEvery === 0 ? bloom : leaf[step];
  }
}
/* A trunk w pixels wide from yTop to yBase, wider at the foot, its top lean pixels to one side. bark: [dark, light]. */
function barkTrunk(r, x, yTop, yBase, w, bark, lean = 0) {
  for (let y = Math.round(yTop); y <= yBase; y++) {
    const u = (y - yTop) / Math.max(1, yBase - yTop), wide = w + (u > 0.8 ? 1 : 0), left = Math.round(x + lean * (1 - u)) - (wide >> 1);
    for (let k = 0; k < wide; k++) {
      const px = left + k;
      if (px >= 0 && y >= 0 && px < r.w && y < r.h) r.px[y * r.w + px] = k === 0 && wide > 1 ? bark[1] : bark[0];
    }
  }
}

// ---------------------------------------------------------------- walls and roofs
/* How light a wall is at a texel of its 16 x 16 tile, about 0.5..1.1, its top row lit: multiply the wall's colour. */
function wallShade(kind, x, y) {
  const rough = (a, b) => latticeRandom(a, b, 3);
  if (y === 0) return 1;
  if (kind === 'stone') { // blocks eight wide in staggered courses of five, mortar between
    const course = Math.floor((y - 1) / 5), u = x + (course & 1) * 4;
    if ((y - 1) % 5 === 4 || u % 8 === 7) return 0.55;
    return 0.84 + (rough(Math.floor(u / 8), course) - 0.5) * 0.12 - ((y - 1) % 5) * 0.015;
  }
  if (kind === 'earth') return (Math.floor((y - 1) / 3) & 1 ? 0.8 : 0.72) - (rough(x, y) < 0.12 ? 0.12 : 0) + (y === 1 ? 0.1 : 0);
  if (kind === 'snow') return y < 3 ? 0.98 : 0.86 - (rough(x >> 1, y >> 2) < 0.3 ? 0.05 : 0);
  if (kind === 'sand') return 0.9 - (rough(x, y) < 0.18 ? 0.12 : 0) - (y > 10 ? 0.05 : 0);
  throw new Error(`"${kind}" is not a wall (one of: stone, earth, snow, sand)`);
}
/* A roof seen from above and in front, the middle of its near eave at (cx, by), over walls w wide and d deep. */
function roofPlan(kind, w, d, eave, cx, by) {
  if (!['gable', 'hip', 'flat'].includes(kind)) throw new Error(`"${kind}" is not a roof (one of: gable, hip, flat)`);
  const D = d + eave * 2, x0 = Math.round(cx - w / 2 - eave), yN = by - D + 1;
  return { kind, x0, x1: x0 + w + eave * 2 - 1, yN, yS: by, yR: yN + Math.round(D * 0.3), inset: kind === 'hip' ? Math.round(D * 0.42) : 0 };
}
const COVERS = {
  tile: (x, y, mortar = -1) => {
    const r = y % 4, j = (x + (Math.floor(y / 4) % 2) * 3) % 6;
    return r === 3 || j === 0 ? mortar : j === 1 && r < 2 ? 1 : r === 2 && mortar < 0 ? -1 : 0;
  },
  redtile: (x, y) => COVERS.tile(x, y, 1),
  thatch: (x, y) => {
    const r = y % 5, n = (x * 7 + y * 13 + ((x * y) % 7)) % 11;
    return r === 4 && (x * 3 + y) % 4 ? -1 : r === 0 && n < 4 ? 1 : n === 5 || n === 9 ? -2 : n < 2 ? 1 : 0;
  },
  plank: (x, y) => [1, 0, y % 9 === 4 ? -2 : 0, 0, 0, -1][x % 6],
  plain: () => 0,
};
/* A roof pixel's tone, -2..2 steps from the roof's own colour (give it to hueShiftTone): which slope it is on, the
   covering's pattern, the lit ridge and the dark eave. cover: tile, redtile, thatch, plank, plain. */
function roofTone({ kind, x0, x1, yN, yS, yR, inset }, cover, x, y) {
  if (!COVERS[cover]) throw new Error(`"${cover}" is not a covering (one of: ${Object.keys(COVERS).join(', ')})`);
  if (kind === 'flat') { // a parapet: lit along the back and left, dark in front, its shadow on the roof inside
    if (x === x0 || y === yN) return 1;
    if (x === x1 || y === yS) return -1;
    return y === yN + 1 || x === x0 + 1 ? -2 : COVERS[cover](x - x0, y - yN);
  }
  let side = y < yR ? 'n' : 's';
  if (kind === 'hip') {
    const near = { w: (x - x0) / inset, e: (x1 - x) / inset, n: (y - yN) / Math.max(1, yR - yN), s: (yS - y) / Math.max(1, yS - yR) };
    side = Object.keys(near).reduce((a, b) => (near[b] < near[a] ? b : a));
  }
  if (y === yR && side !== 'e') return 2;
  const down = (y - yR) / Math.max(1, yS - yR), slope = side === 's' ? (down > 0.8 ? -1 : down < 0.16 ? 1 : 0) : 0;
  return clamp({ n: 1, s: 0, w: 0, e: -1 }[side] + slope + COVERS[cover](x - x0, y - (side === 'n' ? yN : yR)), -2, 2);
}

// ---------------------------------------------------------------- water
const N = 128;
let tiles;
/* The water at one moment, to share between every pixel of a frame: where its swells and ripples have drifted to. */
function waterTime(t) {
  tiles ??= { swell: noiseTile(N, 8, 11), rip1: noiseTile(N, 32, 23), rip2: noiseTile(N, 26, 37), bed: noiseTile(N, 10, 51) };
  return { t, flick: Math.floor(t * 15) };
}
/* One pixel of water seen from above. d: how far from the shore, in pixels. beach: the nearest shore is a beach, so foam
   laps it and sand shows through. bank: 0..2, how much a bank above shades it. palette: LV seven colours shallow to
   deep, SAND three from the beach out, FOAM, FOAM2, GLINT, GLINT2, WEED, WEED2 (the same colour as LV[4] for none). */
function waterPixel(wx, wy, d, beach, bank, { t, flick }, palette) {
  const P = palette, read = (tile, x, y) => tile[(y & 127) * N + (x & 127)];
  if (beach) {
    const foam = 1.4 + 1.6 * (1 + Math.sin(t * 1.5 + wx * 0.11 + wy * 0.05)); // its width breathes
    if (d < foam || (d < foam + 1 && (wx + wy + flick) & 1)) return d < foam - 1 ? P.FOAM : P.FOAM2;
  } else if (d <= 1) return (wx + flick) % 4 ? P.FOAM2 : P.FOAM;
  const drift = (t * 15) | 0;
  const swell = read(tiles.swell, wx + ((t * 6) | 0), wy + ((t * 2) | 0));
  const ripple = (read(tiles.rip1, wx + drift, wy * 3) + read(tiles.rip2, wx - ((t * 10) | 0) + 64, wy * 3 + ((t * 4) | 0))) / 2;
  let lv = (d > 48 ? 4 : d > 16 ? 3 : 2) + bank + (swell < 0.33 ? 1 : swell > 0.7 ? -1 : 0);
  lv += ripple > 0.7 ? -2 : ripple > 0.62 ? -1 : ripple < 0.33 ? 1 : 0;
  if (ripple > 0.6 && d > 2) { // a glint: a short dash on a crest, coming and going on its own beat
    const gx = (wx + drift) >> 2, beat = Math.floor(t * 3 + latticeRandom(gx, wy, 3) * 9), g = latticeRandom(gx, wy, beat);
    if (g < 0.02) return g < 0.01 ? P.GLINT : P.GLINT2;
  }
  if (beach && d < 12) return ripple > 0.66 ? P.LV[1] : P.SAND[d < 5 ? 0 : d < 8 ? 1 : 2];
  if (d > 3) {
    const sway = Math.round(Math.sin(wy * 0.35 + t * 2.2)), bed = read(tiles.bed, (wx + sway) >> 1, wy >> 1);
    if (bed > 0.69 || (bed > 0.65 && (wx + wy) & 1)) return bed > 0.73 && (wx ^ wy) & 2 ? P.WEED2 : P.WEED;
  }
  return P.LV[clamp(lv, 0, 6)];
}

// ---------------------------------------------------------------- the light of the hour. tod: 0 midnight, 0.25 dawn, 0.5 noon, 0.75 dusk
/* How much it is night and how much the low light of dawn or dusk, each 0..1. */
function hourLight(tod) {
  const day = -Math.cos(tod * Math.PI * 2), night = clamp((-day - 0.15) * 1.6);
  return { night, dusk: clamp(1 - Math.abs(day) * 3.2) * (1 - night * 0.5), morning: wrap(tod, 1) < 0.5 };
}
/* That light as three tables, a channel's value in and its graded value out: night sinks to deep blue, dusk warms the
   lights a little and lifts the shadows into violet. wet: 0..1, how much rain greys it. */
function hourTables({ night, dusk, morning }, wet = 0) {
  const k = dusk * (morning ? 0.7 : 1), [wr, wg, wb, sr, sb] = morning ? [0.02, 0.05, 0.04, 6, 20] : [0.03, 0.08, 0.17, 12, 28];
  const r = lerp(1, 0.34, night) * (1 + wr * k) * lerp(1, 0.86, wet);
  const g = lerp(1, 0.43, night) * (1 - wg * k) * lerp(1, 0.9, wet);
  const b = lerp(1, 0.72, night) * (1 - wb * k) * lerp(1, 0.96, wet);
  const table = (f) => Uint8Array.from({ length: 256 }, (_, v) => Math.min(255, f(v, (1 - v / 255) * k)));
  return [
    table((v, low) => v * r + night * 3 + low * sr),
    table((v) => v * g + night * 5),
    table((v, low) => v * b + night * 10 + low * sb),
  ];
}
/* The frame graded by those tables, in place, with lamps holding off the dark. lights: { x, y, r: reach, k: strength
   0..1 }, each squashed, as the ground is seen from above. Draw what glows after this, or it is dimmed too. */
function gradeFrame(frame, [LR, LG, LB], lights = []) {
  const { w, h, px } = frame, hold = new Float32Array(px.length);
  for (const L of lights)
    for (let y = Math.max(0, Math.floor(L.y - L.r / 1.5)); y <= Math.min(h - 1, Math.ceil(L.y + L.r / 1.5)); y++)
      for (let x = Math.max(0, Math.floor(L.x - L.r)); x <= Math.min(w - 1, Math.ceil(L.x + L.r)); x++) {
        const d = Math.hypot(x - L.x, (y - L.y) * 1.5) / L.r;
        if (d < 1) hold[y * w + x] = Math.max(hold[y * w + x], (1 - d) ** 2 * L.k);
      }
  for (let i = 0; i < px.length; i++) {
    const c = px[i], r = R(c), g = G(c), b = B(c), x = i % w, y = (i / w) | 0;
    // the light comes in steps of a sixth, dithered at their edges
    const k = hold[i] > 0.02 ? Math.min(0.85, Math.floor(hold[i] * 6 + ((x * 3 + y * 5) & 3) / 4) / 6) : 0;
    px[i] = packRgb(lerp(LR[r], r, k), lerp(LG[g], g, k), lerp(LB[b], b, k));
  }
}

// ---------------------------------------------------------------- weather over a frame, in place
/* field(wx, wy) read every 8 pixels over the frame and smoothed between, then each(i, value, x, y). */
function slowField(frame, ox, oy, field, each) {
  const C = 8, { w, h } = frame, gw = Math.ceil(w / C) + 2, gh = Math.ceil(h / C) + 2, x0 = Math.floor(ox / C), y0 = Math.floor(oy / C);
  const g = Float32Array.from({ length: gw * gh }, (_, i) => field((x0 + (i % gw)) * C, (y0 + ((i / gw) | 0)) * C));
  for (let y = 0, i = 0; y < h; y++) {
    const gy = (y + oy) / C - y0, j = Math.floor(gy), v = gy - j;
    for (let x = 0; x < w; x++, i++) {
      const gx = (x + ox) / C - x0, k = j * gw + Math.floor(gx), u = gx % 1;
      each(i, lerp(lerp(g[k], g[k + 1], u), lerp(g[k + gw], g[k + gw + 1], u), v), x, y);
    }
  }
}
/* Clouds' shadows on the land. x, y: the view plus the wind's drift. cover: 0..1 of the sky. strong: false at dawn and
   dusk, for half a shadow. */
function cloudShadows(frame, { x, y, seed, cover, strong = true }) {
  const edge = 0.74 - cover * 0.36, px = frame.px;
  const bent = (wx, wy) => fractalNoise(wx / 120 + 0.35 * Math.sin(wy / 53), wy / 84 + 0.35 * Math.sin(wx / 67), seed, 3);
  slowField(frame, x, y, bent, (i, n, sx, sy) => {
    if (n < edge || (n < edge + 0.035 && (sx + sy) & 1) || (!strong && (sx ^ sy) & 1)) return;
    const c = px[i];
    px[i] = packRgb(R(c) * 0.82, G(c) * 0.82, B(c) * 0.9);
  });
}
/* Banks of fog: laid over where thick, dithered where middling, a veil where thin. density: 0..1. colour: packed. */
function fogBanks(frame, { x, y, density, seed, colour = 0xfff4f0ea }) {
  const px = frame.px, bent = (wx, wy) => fractalNoise(wx / 70 + 0.3 * Math.sin(wy / 37), wy / 46 + 0.3 * Math.sin(wx / 43), seed, 3);
  slowField(frame, x, y, bent, (i, n, sx, sy) => {
    const a = density * 1.15 - 0.42 + (n - 0.5) * 1.5;
    if (a >= 1) px[i] = mixPacked(px[i], colour, 0.86);
    else if (bayerThreshold(sx, sy) < a) px[i] = mixPacked(px[i], colour, 0.74);
    else if (a > 0.3) px[i] = mixPacked(px[i], colour, 0.22);
  });
}
/* A flash of lightning, age seconds after it struck: lit, dark, lit, then gone by 0.34 s. */
function lightningFlash(frame, age) {
  const k = age < 0 || age >= 0.34 ? 0 : age < 0.08 || (age > 0.16 && age < 0.24) ? 1 : age < 0.16 ? 0 : 0.35;
  if (k) for (let i = 0; i < frame.px.length; i++) frame.px[i] = mixPacked(frame.px[i], 0xffffffff, 0.64 * k);
}

Object.assign(KIT, {
  packRgb, mixPacked, scalePacked, hueShiftTone, bayerThreshold, ditheredBorder,
  buffer, fillEllipse, ditherEllipse, shadeEllipse, fillCapsule, lineCells, fillPolygon, outlinePass,
  trimSprite, spriteFromRows, blitSprite, leafCrown, barkTrunk, wallShade, roofPlan, roofTone,
  waterTime, waterPixel, hourLight, hourTables, gradeFrame, cloudShadows, fogBanks, lightningFlash,
});
})();

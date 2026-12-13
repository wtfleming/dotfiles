/* canvas.js: smooth drawing on a canvas 2D context g. Colours are [r, g, b]. A picture is w x h pixels. t is seconds.
   stage.js scales the context, so draw in the scene's own w x h units whatever size it is shown at. */
(() => {
const KIT = globalThis.KIT;
const { clamp, wrap, rgba, hexToRgb, mixColour, shade, indexRandom } = KIT;
const TAU = Math.PI * 2;
const makeCanvas = (w, h) => Object.assign(document.createElement('canvas'), { width: w, height: h });

// ---------------------------------------------------------------- the day. t: 0 midnight, 0.25 dawn, 0.5 noon, 0.75 dusk
const KEYS = [[0, 'night'], [0.21, 'night'], [0.27, 'dawn'], [0.36, 'day'], [0.64, 'day'], [0.73, 'dusk'], [0.79, 'night'], [1, 'night']];
/* The sky at a moment. sky: { night, dawn, day, dusk }, each [top, horizon] as "#rrggbb". Gives top and horizon, night
   (0 by day .. 1), and where the sun and moon are: x 0 rising .. 1 setting (1 .. 2 while down), y their height, below 0 when set. */
function dayCycle(sky, t) {
  t = wrap(t, 1);
  const i = Math.max(0, KEYS.findIndex(([at]) => at > t) - 1), [ta, a] = KEYS[i], [tb, b] = KEYS[i + 1], u = (t - ta) / (tb - ta);
  const mix = (k) => mixColour(hexToRgb(sky[a][k]), hexToRgb(sky[b][k]), u), orbit = (s) => ({ x: s * 2, y: Math.sin(s * TAU) });
  return {
    top: mix(0), horizon: mix(1), night: 1 - clamp(Math.sin((t - 0.25) * TAU) * 1.6 + 0.35),
    sun: orbit(wrap(t - 0.25, 1)), moon: orbit(wrap(t + 0.25, 1)),
  };
}
/* A colour as that day shows it: cooled and dimmed after dark, and faded toward the horizon the further off it is.
   depth: 0 at the horizon .. 1 near. Pass every colour in the scene through this and the layers hold together. */
function aerialPerspective(c, day, depth = 1, haze = 0.6) {
  const dark = mixColour(c, day.top, 0.68).map((v) => v * 0.5);
  return mixColour(mixColour(c, dark, day.night * 0.85), day.horizon, clamp((1 - depth) * haze, 0, 0.92));
}

// ---------------------------------------------------------------- a figure made of parts
/* A colour's tones for soft shading: the dark leans blue-violet, the light leans cream. */
const tones = (c) => ({
  dark: mixColour(shade(c, -0.32), [46, 42, 92], 0.14), base: c,
  light: mixColour(shade(c, 0.2), [255, 236, 190], 0.14), line: mixColour(shade(c, -0.68), [24, 14, 34], 0.35),
});
function outline(g, p, k, grow = 0) {
  const size = (r) => Math.max(0.3, r * k + grow);
  g.beginPath();
  if (p.s === 'ell') g.ellipse(p.x * k, -p.y * k, size(p.rx), size(p.ry), -(p.rot || 0), 0, TAU);
  else if (p.s === 'body')
    for (const [x, y, rx, ry, rot = 0] of p.ells) {
      g.moveTo(x * k + size(rx) * Math.cos(rot), -y * k - size(rx) * Math.sin(rot));
      g.ellipse(x * k, -y * k, size(rx), size(ry), -rot, 0, TAU);
    }
  else if (p.s === 'cap') {
    const x1 = p.x1 * k, y1 = -p.y1 * k, x2 = p.x2 * k, y2 = -p.y2 * k, a = Math.atan2(y2 - y1, x2 - x1);
    g.arc(x1, y1, size(p.r1), a + Math.PI / 2, a - Math.PI / 2);
    g.arc(x2, y2, size(p.r2), a - Math.PI / 2, a + Math.PI / 2);
    g.closePath();
  } else if (p.s === 'poly') {
    p.pts.forEach(([x, y], i) => g[i ? 'lineTo' : 'moveTo'](x * k, -y * k));
    g.closePath();
  } else throw new Error(`"${p.s}" is not a part (one of: ell, cap, body, poly, line, eye)`);
}
function strokeLine(g, p, k, width, colour) {
  Object.assign(g, { lineWidth: width, lineCap: 'round', lineJoin: 'round', strokeStyle: colour });
  g.beginPath();
  p.pts.forEach(([x, y], i) => g[i ? 'lineTo' : 'moveTo'](x * k, -y * k));
  g.stroke();
}
/* A figure at the context's origin, its point on the ground: one outline round everything, then each part far to near,
   shaded in three tones, lit from the upper left. Parts are in the figure's units, x forward and y up, each with a z
   (higher is nearer) and a tone, a name for toneOf:
     ell   x, y, rx, ry, rot       cap   x1, y1, r1, x2, y2, r2 (a tapered limb)
     body  ells: [[x, y, rx, ry, rot], ...] drawn as one shape
     poly  pts                     line  pts, w             eye   x, y, r
   k: pixels per unit. dir: 1 facing right, -1 left. shadow: the width of its shadow on the ground. marks(g, part, k):
   drawn over each part, clipped to it (spots, stripes). */
function drawParts(g, parts, k, { dir = 1, toneOf, line, shadow, marks }) {
  const ow = Math.max(0.9, k * 0.3), sorted = [...parts].sort((a, b) => a.z - b.z);
  g.save();
  g.scale(dir, 1);
  if (shadow) {
    g.fillStyle = 'rgba(10,8,20,0.22)';
    g.beginPath();
    g.ellipse(0, 0.2 * k, (shadow / 2) * k, Math.max(1, 0.9 * k), 0, 0, TAU);
    g.fill();
  }
  for (const p of sorted) {
    if (p.s === 'eye') continue;
    if (p.s === 'line') { strokeLine(g, p, k, p.w * k + ow * 2, rgba(line)); continue; }
    g.fillStyle = g.strokeStyle = rgba(line);
    outline(g, p, k, p.s === 'poly' ? 0 : ow);
    g.fill();
    if (p.s === 'poly') { g.lineWidth = ow * 2; g.lineJoin = 'round'; g.stroke(); }
  }
  for (const p of sorted) {
    if (p.s === 'eye') {
      for (const [x, y, r, c] of [[p.x, p.y, p.r, 'rgb(20,16,26)'], [p.x - p.r * 0.3 * dir, p.y + p.r * 0.35, p.r * 0.38, 'rgba(255,250,235,0.9)']]) {
        g.fillStyle = c;
        g.beginPath();
        g.arc(x * k, -y * k, r * k, 0, TAU);
        g.fill();
      }
      continue;
    }
    const t = toneOf(p.tone);
    if (p.s === 'line') { strokeLine(g, p, k, p.w * k, rgba(t.base)); continue; }
    g.save();
    outline(g, p, k);
    g.fillStyle = rgba(t.dark);
    g.fill();
    g.clip();
    // the same shape again, moved toward the light: the base tone, then a highlight on large parts
    const big = p.s === 'body' ? Math.max(...p.ells.map((e) => Math.max(e[2], e[3]))) : p.s === 'ell' ? Math.max(p.rx, p.ry) : p.s === 'cap' ? Math.max(p.r1, p.r2) : 2;
    const step = big * 0.32 * k;
    g.save();
    g.translate(-step * 0.45 * dir, -step * 0.55);
    outline(g, p, k);
    g.fillStyle = rgba(t.base);
    g.fill();
    if (big > 1.4 && p.s !== 'poly') {
      g.translate(-step * 0.35 * dir, -step * 0.45);
      outline(g, p, k, -big * 0.4 * k);
      g.fillStyle = rgba(t.light, 0.85);
      g.fill();
    }
    g.restore();
    if (marks) marks(g, p, k);
    g.restore();
  }
  g.restore();
}

// ---------------------------------------------------------------- in the picture
/* A soft glow to stamp with drawImage wherever something glows. Far cheaper than shadowBlur on each. */
const glows = new Map();
function glowSprite(c, size = 64) {
  const key = [...c, size].join();
  if (!glows.has(key)) {
    const s = makeCanvas(size, size), g = s.getContext('2d'), gr = g.createRadialGradient(size / 2, size / 2, 0, size / 2, size / 2, size / 2);
    gr.addColorStop(0, rgba(c, 1));
    gr.addColorStop(0.35, rgba(c, 0.55));
    gr.addColorStop(1, rgba(c, 0));
    g.fillStyle = gr;
    g.fillRect(0, 0, size, size);
    glows.set(key, s);
  }
  return glows.get(key);
}
/* A cloud of six puffs along an arch, its shaded side below and to the right. s: its size, 1 is about 44 pixels across.
   i: which cloud, so each has puffs of its own. */
function puffCloud(g, x, y, s, i, { colour, shadow, alpha = 1 }) {
  for (const [ox, oy, c, a] of [[1.5 * s, 2 * s, shadow, alpha * 0.6], [0, 0, colour, alpha]]) {
    g.fillStyle = rgba(c, a);
    g.beginPath(); // one path, so puffs that overlap do not show through each other
    for (let j = 0; j < 6; j++) {
      const r = (5 + Math.sin(j * 1.7 + i) * 2) * s, px = x + ox + (j - 2.5) * 6 * s, py = y + oy - Math.sin((j / 5) * Math.PI) * 4 * s;
      g.moveTo(px + r, py);
      g.arc(px, py, r, 0, TAU);
    }
    g.fill();
  }
}
/* A line of land inked like a comic: a dark line, and hatching under it that moves with the land. lineAt(x): its y.
   depth: 0 far .. 1 near. scroll: how far the land has scrolled, in pixels. */
function inkedLine(g, lineAt, w, h, { colour, ink = 1, depth = 1, scroll = 0 }) {
  const step = w / 160, gap = w / 45, lw = (h / 200) * (0.6 + 0.8 * depth), land = new Path2D();
  for (let x = -step; x <= w + step; x += step) land.lineTo(x, lineAt(x));
  g.save();
  Object.assign(g, { strokeStyle: rgba(mixColour(colour, [18, 14, 26], 0.8), ink * (0.55 + 0.45 * depth)), lineWidth: lw, lineJoin: 'round' });
  g.stroke(land);
  land.lineTo(w + step, h);
  land.lineTo(-step, h);
  g.clip(land);
  g.globalAlpha = 0.16 * ink;
  g.lineWidth = lw * 0.6;
  g.beginPath();
  for (let x = -wrap(scroll, gap) - gap * 3; x < w + gap; x += gap) {
    const y = lineAt(x) + gap * 1.5;
    g.moveTo(x, y);
    g.lineTo(x + gap * 2.2, y + gap * 2.2);
  }
  g.stroke();
  g.restore();
}

// ---------------------------------------------------------------- over the whole picture, in this order
/* What is drawn above a line, mirrored below it with a ripple (a wet street, a lake). base: the line, a share of h. */
let above;
function mirrorBelow(g, w, h, { base, alpha = 0.5, ripple = 2, t }) {
  const y0 = Math.round(h * base), strip = Math.max(1, Math.round(h / 100)), s = g.getTransform().a; // canvas pixels per unit
  // One copy to read from: drawing a canvas onto itself copies all of it, for every strip.
  above ??= makeCanvas(1, 1);
  if (above.width !== g.canvas.width || above.height !== g.canvas.height) Object.assign(above, { width: g.canvas.width, height: g.canvas.height });
  const copy = above.getContext('2d');
  copy.globalCompositeOperation = 'copy';
  copy.drawImage(g.canvas, 0, 0);
  g.save();
  for (let y = 0; y + y0 < h && y0 - y - strip >= 0; y += strip) {
    const deep = y / (h - y0);
    g.globalAlpha = alpha * (1 - deep * 0.7);
    g.save();
    g.translate(Math.sin(t * 2 + (y / strip) * 0.7) * ripple * (deep + 0.2), y0 + y + strip);
    g.scale(1, -1);
    g.drawImage(above, 0, (y0 - y - strip) * s, w * s, strip * s, 0, 0, w, strip);
    g.restore();
  }
  g.restore();
}
/* Fog in a band: [top, bottom], shares of h. */
function fogBands(g, w, h, { band: [top, bottom], colour, alpha, t }) {
  for (let k = 0; k < 3; k++) {
    const y = h * (top + (bottom - top) * (k / 2)) + Math.sin(t * 0.2 + k) * h * 0.01, half = h * (bottom - top) * 0.6, gr = g.createLinearGradient(0, y - half, 0, y + half);
    gr.addColorStop(0, rgba(colour, 0));
    gr.addColorStop(0.5, rgba(colour, alpha * 0.6));
    gr.addColorStop(1, rgba(colour, 0));
    g.fillStyle = gr;
    g.fillRect(0, y - half, w, half * 2);
  }
}
/* Slanting shafts of light from above, only ever lightening. reach: how far down, a share of h. */
function lightRays(g, w, h, { count = 6, colour, alpha, seed, t, reach = 0.85 }) {
  g.save();
  g.globalCompositeOperation = 'lighter';
  const gr = g.createLinearGradient(0, 0, 0, h * reach), lean = w * 0.18;
  gr.addColorStop(0, rgba(colour, alpha));
  gr.addColorStop(1, rgba(colour, 0));
  g.fillStyle = gr;
  for (let i = 0; i < count; i++) {
    const x = w * (indexRandom(i, seed) * 1.2 - 0.1) + Math.sin(t * 0.25 + i * 1.9) * w * 0.04, rw = w * (0.03 + indexRandom(i, seed + 1) * 0.06);
    g.beginPath();
    g.moveTo(x, 0);
    g.lineTo(x + rw, 0);
    g.lineTo(x + rw + lean, h * reach);
    g.lineTo(x + lean - rw, h * reach);
    g.fill();
  }
  g.restore();
}
/* The corners darkened by amount, 0..1, the middle left clear. */
function vignette(g, w, h, amount) {
  const gr = g.createRadialGradient(w / 2, h / 2, Math.min(w, h) * 0.35, w / 2, h / 2, Math.max(w, h) * 0.75);
  gr.addColorStop(0, 'rgba(0,0,0,0)');
  gr.addColorStop(1, `rgba(0,0,0,${amount})`);
  g.fillStyle = gr;
  g.fillRect(0, 0, w, h);
}
/* Film or paper grain, amount 0..1. It holds still, so it costs a GIF little. */
let grainTile;
function grain(g, w, h, amount) {
  if (!grainTile) {
    grainTile = makeCanvas(256, 256);
    const c = grainTile.getContext('2d'), im = c.createImageData(256, 256);
    for (let i = 0; i < 65536; i++) im.data.set([0, 1, 2, 3].map((k) => (k < 3 ? 20 + indexRandom(i, 5) * 215 : 255)), i * 4);
    c.putImageData(im, 0, 0);
  }
  g.save();
  g.globalAlpha = amount;
  g.globalCompositeOperation = 'overlay';
  g.fillStyle = g.createPattern(grainTile, 'repeat');
  g.fillRect(0, 0, w, h);
  g.restore();
}

Object.assign(KIT, {
  makeCanvas, dayCycle, aerialPerspective, tones, drawParts, glowSprite, puffCloud, inkedLine,
  mirrorBelow, fogBands, lightRays, vignette, grain,
});
})();

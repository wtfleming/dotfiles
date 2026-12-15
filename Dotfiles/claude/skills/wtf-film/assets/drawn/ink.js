/* ink.js: what a drawn film needs. index.html writes shot functions and ends with film(LOOK, SHOTS).
 *
 * A shot is [name, frames, function]. The function gets (i, n): the frame within the shot, and the shot's
 * length. It draws everything again from nothing, so a frame depends only on its number.
 *
 * The frame is 9 units high and centred on 0, 0: x to the right, y up, angles in degrees, anticlockwise.
 * WIDE is how many units across: 16 at 16:9. Draw from the back to the front.
 *
 * The looks, set by film(look, ...):
 *   paper      each shape is a piece of cut or torn paper with its own grain and shadow. Colours as given.
 *   newsprint  two plates printed as dots: black for how dark a colour is, one warm ink for how orange it is.
 *   scratch    black board, scraped white: the lighter a colour, the more and wider the cuts. Black is bare
 *              board, so a shape needs a light edge or a light ground to be seen.
 */
const UNIT = 9, W = innerWidth, H = innerHeight, U = H / UNIT, WIDE = W / U;
let frame = 0;   // the film's frame number
let drawing = 0; // which drawing it is: the marks are made afresh on each, `hold` frames apart

// ---------------------------------------------------------------- numbers
const clamp = (t, a = 0, b = 1) => Math.max(a, Math.min(b, t));
const ease = (t) => (t = clamp(t)) * t * (3 - 2 * t);
const settle = (t) => 1 - (1 - clamp(t)) ** 3;
const strike = (t) => clamp(t) ** 3;
const mix = (a, b, t) => (Array.isArray(a) ? a.map((v, k) => v + (b[k] - v) * t) : a + (b - a) * t);
/* The value at frame i: keys(i, [0, 0], [8, -10], [14, 70, strike]). A value is a number or an array, such as a
   whole pose. The way there is ease unless you name another. */
function keys(i, ...marks) {
  if (i <= marks[0][0]) return marks[0][1];
  for (let k = 1; k < marks.length; k++) {
    const [at, value, how = ease] = marks[k], [from, before] = marks[k - 1];
    if (i < at) return mix(before, value, how((i - from) / (at - from)));
  }
  return marks.at(-1)[1];
}
/* 0 to 1, always the same for the same numbers. */
function hash(a, b = 0, c = 0) {
  let h = Math.imul(a | 0, 374761393) ^ Math.imul(b | 0, 668265263) ^ Math.imul(c | 0, 2147483647 - 1640531527);
  h = Math.imul(h ^ (h >>> 13), 1274126177);
  return ((h ^ (h >>> 16)) >>> 0) / 4294967296;
}
const wobble = (x, seed) => { const k = Math.floor(x); return mix(hash(k, seed), hash(k + 1, seed), ease(x - k)) * 2 - 1; };

// ---------------------------------------------------------------- shapes, as lists of points
const oval = (x, y, rx, ry = rx, n = 28) => Array.from({ length: n }, (_, k) => [x + rx * Math.cos((k / n) * 2 * Math.PI), y + ry * Math.sin((k / n) * 2 * Math.PI)]);
const block = (x0, y0, x1, y1) => [[x0, y0], [x1, y0], [x1, y1], [x0, y1]];
function along(p, sub, closed) {
  const at = (k) => (closed ? p[(k + p.length) % p.length] : p[clamp(k, 0, p.length - 1)]), out = [];
  for (let k = 0; k < p.length - (closed ? 0 : 1); k++) {
    const [a, b, c, d] = [at(k - 1), at(k), at(k + 1), at(k + 2)];
    for (let s = 0; s < sub; s++) {
      const t = s / sub;
      out.push([0, 1].map((j) => 0.5 * (2 * b[j] + (c[j] - a[j]) * t + (2 * a[j] - 5 * b[j] + 4 * c[j] - d[j]) * t * t + (3 * b[j] - a[j] - 3 * c[j] + d[j]) * t ** 3)));
    }
  }
  return closed ? out : [...out, p.at(-1)];
}
/* An arm, a leg, a rope or a trunk: the outline round a curve through points, from width w0 to w1, round at the ends. */
function limb(points, w0, w1 = w0) {
  const p = along(points, 6), left = [], right = [];
  p.forEach(([x, y], k) => {
    const [ax, ay] = p[Math.max(0, k - 1)], [bx, by] = p[Math.min(p.length - 1, k + 1)];
    const far = Math.hypot(bx - ax, by - ay) || 1, w = mix(w0, w1, k / (p.length - 1)) / 2;
    left.push([x - ((by - ay) / far) * w, y + ((bx - ax) / far) * w]);
    right.unshift([x + ((by - ay) / far) * w, y - ((bx - ax) / far) * w]);
  });
  const cap = ([x, y], [ax, ay], w) => { const a = Math.atan2(y - ay, x - ax); return [0.6, 0, -0.6].map((d) => [x + (w / 2) * Math.cos(a + d), y + (w / 2) * Math.sin(a + d)]); };
  return [...left, ...cap(p.at(-1), p.at(-2), w1), ...right, ...cap(p[0], p[1], w0)];
}
/* Where the elbow or knee goes, for a hand that must reach a point. side 1 or -1 picks which way it bends. */
function elbow([ax, ay], [bx, by], upper, lower, side = 1) {
  const far = clamp(Math.hypot(bx - ax, by - ay), 0.01, (upper + lower) * 0.999);
  const a = Math.atan2(by - ay, bx - ax) + side * Math.acos(clamp((upper ** 2 + far ** 2 - lower ** 2) / (2 * upper * far), -1, 1));
  return [ax + upper * Math.cos(a), ay + upper * Math.sin(a)];
}

// ---------------------------------------------------------------- the sheet
const canvasOf = (w, h) => Object.assign(document.createElement('canvas'), { width: Math.ceil(w), height: Math.ceil(h) });
const sheet = canvasOf(W, H), g = sheet.getContext('2d');
document.body.append(sheet);
const DRAFT = 0.5;   // newsprint and scratch draw plain shapes here first, then print them
const draft = canvasOf(W * DRAFT, H * DRAFT), d = draft.getContext('2d');
const small = canvasOf(W / 4, H / 4), sm = small.getContext('2d', { willReadFrequently: true });
let M = new DOMMatrix(), LOOK = null, lettering = [];
const toPixels = ([x, y]) => { const p = M.transformPoint({ x, y }); return [p.x, p.y]; };

/* Draw inside a moved, turned or scaled frame: place(3, 1, { turn: 20, size: 1.5 }, () => { ... }).
   A hand hangs on an arm by calling place inside place. */
function place(x, y, { turn = 0, size = 1 }, draw) {
  const was = M;
  const [sx, sy = sx] = [size].flat();
  M = M.translate(x, y).rotate(turn).scale(sx, sy);
  draw();
  M = was;
}
/* Look at a point, closer or further: camera(-2, 1, 1.6, () => { ... the whole scene ... }). */
const camera = (x, y, zoom, draw) => place(-x * zoom, -y * zoom, { size: zoom }, draw);

const trace = (c, p) => { c.beginPath(); p.forEach(([x, y], k) => (k ? c.lineTo(x, y) : c.moveTo(x, y))); c.closePath(); };
/* A colour that changes from one point to another. Cut paper has none, and takes the first colour. */
const fade = (from, a, to, b) => ({ from, a, to, b });

/* A filled shape through points. corners: straight edges. torn: torn paper, for hills, smoke and water.
   lift: how far paper stands off the sheet. edge: a light rim this wide, for the scratchboard. */
function shape(points, colour, { corners = false, torn = false, lift = 1, edge = 0, edgeColour = LOOK.edge } = {}) {
  const p = (corners ? points : along(points, 5, true)).map(toPixels);
  if (LOOK.name === 'paper') return cutPaper(p, colour.from ?? colour, torn, lift, points.length);
  const q = p.map(([x, y]) => [x * DRAFT, y * DRAFT]);
  trace(d, q);
  if (colour.from) {
    const [a, b] = [colour.a, colour.b].map(toPixels), blend = d.createLinearGradient(a[0] * DRAFT, a[1] * DRAFT, b[0] * DRAFT, b[1] * DRAFT);
    blend.addColorStop(0, colour.from); blend.addColorStop(1, colour.to);
    d.fillStyle = blend;
  } else d.fillStyle = colour;
  d.fill();
  if (edge) { d.strokeStyle = edgeColour; d.lineWidth = edge * U * DRAFT; d.lineJoin = 'round'; d.stroke(); }
}
/* Light round a thing. In paper it is three rings of thin sheet. */
function glow(x, y, r, colour, amount = 0.6) {
  if (amount <= 0) return;
  if (LOOK.name === 'paper') {
    for (const k of [1, 0.75, 0.5]) { g.globalAlpha = 0.16 * amount / 0.6; trace(g, oval(x, y, r * k, r * k, 60).map(toPixels)); g.fillStyle = colour; g.fill(); }
    g.globalAlpha = 1;
    return;
  }
  const [px, py] = toPixels([x, y]), size = Math.hypot(M.a, M.b) * r * DRAFT, light = d.createRadialGradient(px * DRAFT, py * DRAFT, 0, px * DRAFT, py * DRAFT, size);
  light.addColorStop(0, colour); light.addColorStop(1, `rgb(from ${colour} r g b / 0)`);
  d.save(); d.globalAlpha = amount; d.fillStyle = light;
  d.fillRect(px * DRAFT - size, py * DRAFT - size, size * 2, size * 2);
  d.restore();
}
/* Lettering over the picture. x, y is the left (or centre, right) end of the baseline, size the height in units. */
function words(body, x, y, size, { colour = LOOK.words, font = 'Georgia, serif', weight = 700, align = 'left', turn = 0 } = {}) {
  lettering.push({ body, x, y, size, colour, font, weight, align, turn, m: M });
}
/* What say() returned, as one line centred on x. spoken: a colour for the word being said. */
function caption(said, x, y, size, { colour = LOOK.words, spoken = colour, font = 'Georgia, serif', weight = 700 } = {}) {
  if (!said) return;
  asked.captioned.push(`${said.line} ${said.from}`);   // a line may be said more than once
  g.font = `${weight} ${size * U}px ${font}`;
  const wide = (text) => g.measureText(text).width / U, left = x - wide(said.words.join(' ')) / 2;
  said.words.forEach((word, k) => words(word, left + wide(said.words.slice(0, k).join(' ') + (k ? ' ' : '')), y, size, { colour: k === said.now ? spoken : colour, font, weight }));
}

// ---------------------------------------------------------------- cut paper
const grain = (w, h, seed, spots, dark) => {
  const tile = canvasOf(w, h), t = tile.getContext('2d');
  t.fillStyle = '#fff'; t.fillRect(0, 0, w, h);
  for (let k = 0; k < spots; k++) {
    const x = hash(k, seed) * w, y = hash(k, seed + 1) * h, a = hash(k, seed + 2) * Math.PI, len = 2 + 9 * hash(k, seed + 3) ** 3;
    t.strokeStyle = `rgba(0,0,0,${dark * hash(k, seed + 4)})`; t.lineWidth = 0.6 + hash(k, seed + 5);
    t.beginPath(); t.moveTo(x, y); t.lineTo(x + len * Math.cos(a), y + len * Math.sin(a)); t.stroke();
  }
  return tile;
};
let fibre = null;
function rough(p, far, step, seed) {
  let run = 0;
  return p.map(([x, y], k) => {
    const [ax, ay] = p[(k + p.length - 1) % p.length], [bx, by] = p[(k + 1) % p.length];
    run += Math.hypot(x - ax, y - ay);
    const len = Math.hypot(bx - ax, by - ay) || 1, off = far * (wobble(run / step, seed) + 0.5 * wobble(run / step * 3.1, seed + 9));
    return [x + ((by - ay) / len) * off, y - ((bx - ax) / len) * off];
  });
}
const finer = (p, step) => p.flatMap(([x, y], k) => {
  const [bx, by] = p[(k + 1) % p.length], n = Math.max(1, Math.round(Math.hypot(bx - x, by - y) / step));
  return Array.from({ length: n }, (_, s) => [mix(x, bx, s / n), mix(y, by, s / n)]);
});
function cutPaper(p, colour, torn, lift, seed) {
  const s = H / 1080, piece = rough(finer(p, (torn ? 7 : 22) * s), (torn ? 3.2 : 1.1) * s, (torn ? 16 : 60) * s, seed);
  g.save();
  g.shadowColor = 'rgba(10,12,24,0.5)'; g.shadowBlur = (4 + 9 * lift) * s; g.shadowOffsetX = 3 * lift * s; g.shadowOffsetY = 6 * lift * s;
  if (torn) {   // the white core of the sheet, showing past the torn colour
    trace(g, rough(piece, 3.4 * s, 9 * s, seed + 5)); g.strokeStyle = g.fillStyle = '#f3ecdd'; g.lineWidth = 5 * s; g.lineJoin = 'round'; g.stroke(); g.shadowColor = 'transparent';
  }
  trace(g, piece); g.fillStyle = colour; g.fill();
  g.shadowColor = 'transparent'; g.globalCompositeOperation = 'multiply';
  const tooth = g.createPattern(fibre, 'repeat');
  tooth.setTransform(new DOMMatrix([1, 0, 0, 1, M.e + seed * 37, M.f + seed * 91]));   // the grain travels with the piece
  g.fillStyle = tooth; g.fill();
  g.restore();
}

// ---------------------------------------------------------------- printing the draft
/* The draft as numbers, a quarter of the size: at(x, y) is [red, green, blue], 0 to 1, at a pixel of the sheet. */
function readDraft() {
  sm.clearRect(0, 0, small.width, small.height);
  sm.drawImage(draft, 0, 0, small.width, small.height);
  const { data } = sm.getImageData(0, 0, small.width, small.height), w = small.width, h = small.height;
  return (x, y) => { const k = 4 * (clamp(Math.floor(y / 4), 0, h - 1) * w + clamp(Math.floor(x / 4), 0, w - 1)); return [data[k] / 255, data[k + 1] / 255, data[k + 2] / 255]; };
}
let stock = null;
function newsprint() {
  const at = readDraft(), cell = H / 120;
  g.drawImage(stock, 0, 0);
  const plate = (angle, colour, dx, dy, amount) => {
    const c = Math.cos(angle), s = Math.sin(angle), reach = Math.ceil(Math.hypot(W, H) / 2 / cell) + 1;
    g.beginPath();
    for (let a = -reach; a <= reach; a++) for (let b = -reach; b <= reach; b++) {
      const x = W / 2 + (a * c - b * s) * cell, y = H / 2 + (a * s + b * c) * cell;
      if (x < -cell || y < -cell || x > W + cell || y > H + cell) continue;
      const tone = amount(at(x, y));
      if (tone < 0.04) continue;   // the lightest dots never reach the paper
      const r = Math.sqrt(tone / Math.PI) * cell * (1 + 0.22 * tone) * (0.95 + 0.1 * hash(a, b));
      g.moveTo(x + dx + r, y + dy); g.arc(x + dx, y + dy, r, 0, 7);
    }
    g.fillStyle = colour; g.fill();
  };
  const slip = (k) => (hash(drawing, k) - 0.5) * cell * 0.22;   // each sheet lands a hair off the last
  g.globalCompositeOperation = 'multiply';
  plate(Math.PI / 12, LOOK.spot, cell * 0.3 + slip(1), slip(2), ([r, , b]) => clamp((r - b) * 1.25));
  plate(Math.PI / 4, LOOK.ink, 0, 0, (c) => 1 - Math.max(...c) ** 1.5);
  g.globalCompositeOperation = 'source-over';
}
function scratch() {
  const at = readDraft(), gap = H / 170, cuts = new Map(), light = (x, y) => { const [r, gr, b] = at(x, y); return 0.3 * r + 0.55 * gr + 0.15 * b; };
  g.fillStyle = LOOK.board; g.fillRect(0, 0, W, H);
  const pass = (salt, turn, from) => {
    for (let a = 0; a * gap < W + gap; a++) for (let b = 0; b * gap < H + gap; b++) {
      const x = (a + hash(a, b, salt)) * gap, y = (b + hash(a, b, salt + 1)) * gap, tone = light(x, y);
      if (tone < from || hash(a, b, salt + 2) > (tone - from) * 4) continue;   // fewer and fewer towards the dark, so it has no edge
      // Cuts follow the form: along an edge of light, or at the hand's own slant where it is even.
      const step = gap * 2.5, sx = light(x + step, y) - light(x - step, y), sy = light(x, y + step) - light(x, y - step);
      const angle = (Math.hypot(sx, sy) > 0.05 ? Math.atan2(sx, -sy) : -0.65 + 0.35 * wobble(x / 190, 3) + 0.35 * wobble(y / 150, 4)) + turn + 0.25 * (hash(a, b, salt + 3) - 0.5);
      let half = gap * (1.1 + 1.5 * hash(a, b, salt + 4));
      const ux = Math.cos(angle), uy = Math.sin(angle);
      for (const end of [half, -half]) if (Math.abs(light(x + ux * end, y + uy * end) - tone) > 0.3 * tone + 0.04) half *= 0.45;   // stop at an edge
      const w = gap * (0.1 + 0.42 * tone), [r, gr, bl] = at(x, y), most = Math.max(r, gr, bl, 0.01);
      const key = [r, gr, bl].map((v, k) => Math.round(mix(LOOK.clay[k], (v / most) * 250, LOOK.tint) / 10) * 10).join();
      if (!cuts.has(key)) cuts.set(key, new Path2D());
      const cut = cuts.get(key);
      cut.moveTo(x - ux * half, y - uy * half); cut.lineTo(x - uy * w, y + ux * w); cut.lineTo(x + ux * half, y + uy * half); cut.lineTo(x + uy * w, y - ux * w); cut.closePath();
    }
  };
  pass(drawing * 10, 0, 0.03);
  pass(drawing * 10 + 5, 1.1, 0.42);   // a crossing set where it is lighter
  pass(drawing * 10 + 7, 0.2, 0.75);   // and the lights close up
  for (const [key, path] of cuts) { g.fillStyle = `rgb(${key})`; g.fill(path); }
}
function setLettering() {
  for (const w of lettering) {
    M = w.m;
    const [x, y] = toPixels([w.x, w.y]), s = H / 1080;
    const flip = M.a * M.d > M.b * M.c ? -1 : 1;   // in a mirrored place() the words still read forwards
    g.save(); g.translate(x, y); g.rotate(Math.atan2(flip * M.b, flip * M.a) - (w.turn * Math.PI) / 180);
    g.font = `${w.weight} ${w.size * Math.hypot(M.a, M.b)}px ${w.font}`; g.textAlign = w.align; g.fillStyle = w.colour;
    if (LOOK.name === 'paper') { g.shadowColor = 'rgba(10,12,24,0.5)'; g.shadowBlur = 7 * s; g.shadowOffsetY = 4 * s; }
    g.fillText(w.body, 0, 0);
    g.restore();
  }
}

// ---------------------------------------------------------------- rehearsal and running
const asked = { sounds: [], watched: [], captioned: [] };   // read by rehearse.mjs after each frame
/* On the frame a sound lands: if (i === 28) sound('impact', [x, y], { db: -3 }). Panned to the point. */
function sound(kind, point = null, event = {}) {
  const pan = point ? { pan: Math.round(clamp((toPixels(point)[0] / W - 0.5) * 1.6, -1, 1) * 100) / 100 } : {};
  asked.sounds.push({ kind, ...pan, ...event });
}
/* A line voice.py has spoken: say('late', i - 12) starts it 12 frames into the shot, and frame - 90 on the film's
   frame 90, for a line that runs on over a cut. Returns what caption() shows, or null while nobody speaks. */
function say(line, i) {
  if (!Object.hasOwn(window.VOICE ?? {}, line)) throw new Error(`no line called ${line} in voice.js: is it in lines.json, and has voice.py run since?`);
  if (!Number.isFinite(i)) throw new Error(`say('${line}') needs the frame, counted from where the line starts: say('${line}', i)`);
  if (i === 0) sound('voice', null, { line });
  const { seconds, phrases } = VOICE[line], t = i / FPS;
  if (t < 0 || t >= seconds) return null;
  const phrase = phrases.findLast((p) => p[0][1] <= t) ?? phrases[0];
  return { line, from: frame - i, words: phrase.map(([word]) => word), now: phrase.filter(([, at]) => at <= t).length - 1 };
}
/* What must stay inside the frame: watch('face', oval(x, y, 0.5)). What is drawn over it is not checked. */
function watch(name, points) {
  const p = points.map(toPixels);
  if (!p.length || !p.flat().every(Number.isFinite)) throw new Error(`watch('${name}') was given no points, or one that is not a number`);
  asked.watched.push({ name, cut: p.filter(([x, y]) => x < 0 || y < 0 || x > W || y > H).length / p.length });
}

const LOOKS = {
  paper: { ground: '#e9dfc8', words: '#f6efe0', edge: '#fff' },
  newsprint: { ground: '#ffffff', words: '#efe8d6', edge: '#fff', ink: '#1d1a17', spot: '#ee6a2c', stock: '#e6dfcc' },
  scratch: { ground: '#000000', words: '#ebe5d8', edge: '#c9c4b8', board: '#0d0c0b', clay: [235, 229, 216], tint: 0.6 },
};
/* The last line of the film. look is a name above, or { name: 'newsprint', spot: '#2c7fb0' } to change one.
   hold: how many frames each set of marks lasts. The figures can move on every frame or on the same ones. */
function film(look, shots, { fps = 24, hold = 3 } = {}) {
  const named = typeof look === 'string' ? { name: look } : look;
  if (!Object.hasOwn(LOOKS, named.name)) throw new Error(`no look called ${named.name}; there are ${Object.keys(LOOKS).join(', ')}`);
  for (const [name, n] of shots) if (!(Number.isInteger(n) && n > 0)) throw new Error(`shot ${name} lasts ${n} frames; it must be a whole number`);
  LOOK = { ...LOOKS[named.name], ...named };
  if (LOOK.name === 'paper') fibre = grain(512, 512, 5, 5200, 0.16);
  if (LOOK.name === 'newsprint') {
    stock = canvasOf(W, H);
    const s = stock.getContext('2d');
    s.fillStyle = LOOK.stock; s.fillRect(0, 0, W, H);
    s.globalCompositeOperation = 'multiply'; s.drawImage(grain(W, H, 8, (W * H) / 260, 0.22), 0, 0);
  }
  const total = shots.reduce((n, s) => n + s[1], 0);
  Object.assign(window, { FPS: fps, FRAMES: total, SHOTS: shots.map(([name, n]) => [name, n]), DURATION: total / fps, ASKED: asked });
  window.seek = (t) => {
    frame = clamp(Math.floor(t * fps + 1e-6), 0, total - 1);
    drawing = Math.floor(frame / hold);
    let k = 0, i = frame;
    while (i >= shots[k][1]) i -= shots[k++][1];
    asked.sounds.length = asked.watched.length = asked.captioned.length = lettering.length = 0;
    M = new DOMMatrix([U, 0, 0, -U, W / 2, H / 2]);
    for (const c of [g, d]) { c.globalAlpha = 1; c.globalCompositeOperation = 'source-over'; c.clearRect(0, 0, W, H); c.fillStyle = LOOK.ground; c.fillRect(0, 0, W, H); }
    const whole = M;
    shots[k][2](i, shots[k][1]);
    M = whole;
    ({ paper() {}, newsprint, scratch })[LOOK.name]();
    setLettering();
  };
  // Opened by hand: play in real time, or hold a frame with ?t=3.5. The renderer calls seek() itself.
  if (navigator.webdriver) return;
  const still = new URLSearchParams(location.search).get('t');
  if (still != null) return seek(Number(still));
  const began = performance.now();
  (function loop() { seek(((performance.now() - began) / 1000) % DURATION); requestAnimationFrame(loop); })();
}

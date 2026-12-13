/* world.js: land, distances, rivers, ways across a grid, where things go, and things that grow.
   A map over the land is a typed array, one value per pixel, row by row: (x, y) is at y * w + x. */
(() => {
const KIT = globalThis.KIT;
const { clamp, lerp, angleDiff, indexRandom, gradientNoise, fractalNoise, noiseLine } = KIT;

// ---------------------------------------------------------------- land
/* The y of a line of hills at x, seen side-on. freq: hills across the width. base: where the lowest land sits and
   height: how far the highest rises above it, both shares of the picture's height. sharp: 0 round .. 1 pointed.
   rough: how strong each finer scale is. terrace: flat steps. */
function hillLine(x, { freq = 2, seed = 0, base = 0.7, height = 0.15, sharp = 0, rough = 0.45, terrace = 0 }, width, pictureHeight) {
  let v = 0, amp = 1, total = 0, f = freq / width;
  for (let o = 0; o < 4; o++) {
    const n = noiseLine(x * f, seed + o * 13);
    v += amp * lerp(n, 1 - Math.abs(n * 2 - 1), sharp);
    total += amp;
    amp *= rough;
    f *= 2.1;
  }
  v = 0.5 + 0.5 * Math.tanh((v / total - lerp(0.5, 0.68, sharp)) * 4); // an average of noise hugs the middle: spread it out, with no flat tops
  if (terrace) v = Math.round(v * terrace) / terrace;
  return pictureHeight * (base - height * v);
}
/* An island's height at a tile of a size x size map, 0..1: noise pressed down toward the edge and lifted in the middle.
   long stretches it along x. rough is the noise's gain. */
function islandHeight(x, y, size, seed, { rough = 0.5, long = false } = {}) {
  const dx = (x + 0.5) / size - 0.5, dy = (y + 0.5) / size - 0.5;
  const d = long ? Math.hypot(dx * 0.7, dy * 1.6) * 2 : Math.hypot(dx, dy) * 2;
  const v = fractalNoise(x / (size * 0.28), y / (size * 0.28), seed, 4, rough) * 1.25 - 0.1;
  return clamp(v * (1 - clamp(d, 0, 1.2) ** 2.2) + 0.25 * (1 - d));
}
/* The height that a share of these heights lies below: levelCut(heights, 0.3) floods about 30% of the map. Cells of
   exactly that height stay dry, so heights in a few flat steps miss the share: cut before you step them. */
function levelCut(heights, share) {
  const sorted = Float64Array.from(heights).sort();
  return sorted[clamp(Math.floor(sorted.length * share), 0, sorted.length - 1)];
}
/* For every cell not marked 0, how far it is from the nearest that is, in thirds of a cell: a step across costs 3 and a
   diagonal one 4. 60000 where nothing is marked 0. Foam, beaches and "keep off the river" all come from this. */
function chamferDistance(mask, w, h) {
  const D = Uint16Array.from({ length: w * h }, (_, i) => (mask[i] ? 60000 : 0));
  const pass = (from, to, s) => {
    for (let y = from; y !== to; y += s)
      for (let x = s > 0 ? 0 : w - 1; x >= 0 && x < w; x += s) {
        const i = y * w + x, back = y - s >= 0 && y - s < h;
        let d = D[i];
        if (x - s >= 0 && x - s < w) d = Math.min(d, D[i - s] + 3, back ? D[i - s * w - s] + 4 : 60000);
        if (back) d = Math.min(d, D[i - s * w] + 3, x + s >= 0 && x + s < w ? D[i - s * w + s] + 4 : 60000);
        D[i] = d;
      }
  };
  pass(0, h, 1);
  pass(h - 1, -1, -1);
  return D;
}
/* Above 0 in a river that winds where slow noise crosses its middle, 1 at its centre line. level: its width, about
   0.03 a stream .. 0.15 a wide river. */
const windingRiver = (x, y, seed, level) => 1 - (Math.abs(fractalNoise(x / 300, y / 300, seed, 3) - 0.5) * 2) / (level * 0.2);
/* The next heading of something that wanders by itself, s along its way. bias: the way it tends. turn: the most it
   turns in a step. */
function wanderingHeading(a, s, seed, bias = 0, turn = 0.06) {
  const want = bias + 2.3 * (fractalNoise(s / 560, 3.1, seed + 5, 3) - 0.5) + 0.6 * (gradientNoise(s / 120, 9.7, seed + 6) - 0.5);
  return a + clamp(angleDiff(a, want), -turn, turn);
}
/* Square plots in a grid laid at an angle (fields, paddies, a city's blocks): which plot, and how far to its edge. */
function plotGrid(x, y, size, angle) {
  const u = x * Math.cos(angle) + y * Math.sin(angle), v = -x * Math.sin(angle) + y * Math.cos(angle);
  const iu = Math.floor(u / size), iv = Math.floor(v / size), fu = u - iu * size, fv = v - iv * size;
  return { iu, iv, edge: Math.min(fu, fv, size - fu, size - fv) };
}

// ---------------------------------------------------------------- where things go
/* Points strewn over w x h, no two nearer than gap, with no clumps and no rows (Bridson's Poisson disc sampling).
   Filter the result by what the land allows. */
function poissonPoints(w, h, gap, random) {
  const cell = gap / Math.SQRT2, gw = Math.ceil(w / cell), gh = Math.ceil(h / cell), grid = new Array(gw * gh), out = [], open = [];
  const add = (p) => {
    grid[Math.floor(p[1] / cell) * gw + Math.floor(p[0] / cell)] = p;
    out.push(p);
    open.push(p);
  };
  const clear = ([x, y]) => {
    if (x < 0 || y < 0 || x >= w || y >= h) return false;
    const cx = Math.floor(x / cell), cy = Math.floor(y / cell);
    for (let j = Math.max(0, cy - 2); j <= Math.min(gh - 1, cy + 2); j++)
      for (let i = Math.max(0, cx - 2); i <= Math.min(gw - 1, cx + 2); i++) {
        const q = grid[j * gw + i];
        if (q && (q[0] - x) ** 2 + (q[1] - y) ** 2 < gap * gap) return false;
      }
    return true;
  };
  add([random.range(0, w), random.range(0, h)]);
  while (open.length) {
    const i = random.int(0, open.length - 1), [x, y] = open[i];
    let found = false;
    for (let k = 0; k < 20 && !found; k++) {
      const a = random.range(0, Math.PI * 2), d = gap * random.range(1, 2), p = [x + Math.cos(a) * d, y + Math.sin(a) * d];
      if (clear(p)) { add(p); found = true; }
    }
    if (!found) { open[i] = open[open.length - 1]; open.pop(); }
  }
  return out;
}
/* Things along a line: a slot every so often, kept by chance, nudged within it. A slot keeps its number, so it is the
   same thing each time it scrolls into view. salt: another pattern from the same seed. */
function scatterAlong(from, to, every, seed, { chance = 0.7, salt = 0, variants = 4, size = [0.85, 1.15] } = {}) {
  const out = [];
  seed += salt * 101;
  for (let i = Math.floor(from / every); i <= Math.ceil(to / every); i++) {
    if (indexRandom(i, seed + 31) > chance) continue;
    out.push({
      i,
      x: (i + (indexRandom(i, seed + 37) - 0.5) * 0.8) * every,
      variant: Math.floor(indexRandom(i, seed + 41) * variants),
      size: lerp(size[0], size[1], indexRandom(i, seed + 43)),
    });
  }
  return out;
}
/* Whether a window is lit: a share of them, a pattern that changes every 25 seconds on each building's own schedule. */
const windowLit = (building, row, col, seed, t, share) =>
  indexRandom(building * 977 + row * 31 + col, seed + 3 + Math.floor((t + indexRandom(building, 5) * 40) / 25)) < share;

// ---------------------------------------------------------------- ways across a grid
/* A shortest way from cell a to cell b, eight ways, never cutting a blocked corner: [[x, y], ...] or null. free(x, y):
   the cell can be stood on. budget: how many cells to look at. cost(x, y): 1 or more, to prefer some ground. */
function gridAStar(a, b, { free, budget = 5000, cost = () => 1 }) {
  const key = (x, y) => (x + 32768) * 65536 + (y + 32768), goal = key(b[0], b[1]);
  const guess = (x, y) => {
    const dx = Math.abs(x - b[0]), dy = Math.abs(y - b[1]);
    return Math.max(dx, dy) + 0.414 * Math.min(dx, dy);
  };
  const best = new Map([[key(a[0], a[1]), 0]]), came = new Map(), heap = [[guess(a[0], a[1]), a[0], a[1]]];
  const push = (n) => {
    heap.push(n);
    for (let i = heap.length - 1; i > 0; ) {
      const p = (i - 1) >> 1;
      if (heap[p][0] <= heap[i][0]) break;
      [heap[p], heap[i]] = [heap[i], heap[p]];
      i = p;
    }
  };
  const pop = () => {
    const top = heap[0], last = heap.pop();
    if (heap.length) {
      heap[0] = last;
      for (let i = 0; ; ) {
        let m = i;
        for (const c of [2 * i + 1, 2 * i + 2]) if (c < heap.length && heap[c][0] < heap[m][0]) m = c;
        if (m === i) break;
        [heap[m], heap[i]] = [heap[i], heap[m]];
        i = m;
      }
    }
    return top;
  };
  for (let seen = 0; heap.length && seen < budget; seen++) {
    const [, x, y] = pop(), k = key(x, y);
    if (k === goal) {
      const out = [[x, y]];
      for (let c = came.get(k); c !== undefined; c = came.get(c)) out.push([Math.floor(c / 65536) - 32768, (c % 65536) - 32768]);
      return out.reverse();
    }
    for (let dx = -1; dx <= 1; dx++)
      for (let dy = -1; dy <= 1; dy++) {
        const nx = x + dx, ny = y + dy;
        if ((!dx && !dy) || !free(nx, ny) || (dx && dy && (!free(nx, y) || !free(x, ny)))) continue;
        const nk = key(nx, ny), g = best.get(k) + (dx && dy ? 1.414 : 1) * cost(nx, ny);
        if (g < (best.get(nk) ?? Infinity)) {
          best.set(nk, g);
          came.set(nk, k);
          push([g + guess(nx, ny), nx, ny]);
        }
      }
  }
  return null;
}
/* The first open cell on rings round (cx, cy), or null within r rings. */
function nearestFreeCell(cx, cy, free, r = 14) {
  if (free(cx, cy)) return [cx, cy];
  for (let d = 1; d <= r; d++)
    for (let i = -d; i <= d; i++)
      for (const [x, y] of [[cx + i, cy - d], [cx + i, cy + d], [cx - d, cy + i], [cx + d, cy + i]]) if (free(x, y)) return [x, y];
  return null;
}
/* Whether a straight line crosses nothing, asked at points about step apart. */
function segmentClear(x0, y0, x1, y1, step, free) {
  const n = Math.ceil(Math.hypot(x1 - x0, y1 - y0) / step);
  for (let i = 1; i < n; i++) if (!free(lerp(x0, x1, i / n), lerp(y0, y1, i / n))) return false;
  return true;
}
/* A way with the corners it does not need taken out. clear(a, b): the line between two points crosses nothing. */
function straightenPath(points, clear) {
  const out = [points[0]];
  for (let i = 2; i < points.length; i++) if (!clear(out[out.length - 1], points[i])) out.push(points[i - 1]);
  out.push(points[points.length - 1]);
  return out;
}
/* Everything reachable from a cell of a w-wide map of n cells by steps left, right, up and down, nearest first, as
   Map(index -> steps). Separate islands, a river followed down from its source, what can be walked to. */
function floodFill(start, w, n, open) {
  const steps = new Map([[start, 0]]), queue = [start];
  for (let q = 0; q < queue.length; q++) {
    const i = queue[q], x = i % w;
    for (const j of [x > 0 ? i - 1 : -1, x < w - 1 ? i + 1 : -1, i - w, i + w])
      if (j >= 0 && j < n && !steps.has(j) && open(j)) {
        steps.set(j, steps.get(i) + 1);
        queue.push(j);
      }
  }
  return steps;
}

// ---------------------------------------------------------------- growth
/* A branching thing (a tree, coral, antlers) as geometry. segments are in the order to draw them, trunk first, each a
   curve from (x0, y0) to (x1, y1) bent toward (cx, cy); level counts down to 1 at the tips. spread: radians either
   side. decay: each level's length and width as a share of the last. length and width: the trunk's. lean: to one side.
   curl: how much a branch bends. Past 7 levels of 2 forks there are more branches than a small picture can show. */
function branchingTree(x, y, { levels = 4, forks = 2, spread = 0.5, decay = 0.72, length = 14, width = 2.4, lean = 0, curl = 0 }, random) {
  const segments = [], tips = [];
  const branch = (x0, y0, a, len, w, level) => {
    const x1 = x0 + Math.sin(a) * len, y1 = y0 - Math.cos(a) * len;
    segments.push({ x0, y0, cx: x0 + Math.sin(a + curl) * len * 0.5, cy: y0 - Math.cos(a + curl) * len * 0.5, x1, y1, width: w, level });
    if (level <= 1) return void tips.push([x1, y1]);
    for (let j = 0; j < forks; j++) {
      const fan = (forks > 1 ? j / (forks - 1) - 0.5 : 0) * 2 * spread + random.range(-0.18, 0.18);
      branch(x1, y1, a + fan + lean * 0.2, len * decay * random.range(0.85, 1.1), w * decay, level - 1);
    }
  };
  branch(x, y, random.range(-0.08, 0.08) + lean * 0.3, length, width, levels);
  return { segments, tips };
}
/* Points from a fixed foot to a swaying tip (kelp, a reed, a vine, a frond, a banner). sway: how far the tip swings, in
   radians. i: which one this is, so neighbours are out of step. */
function swayingChain(x, y, { segments = 10, length = 40, sway = 0.5, speed = 0.9, lean = 0 }, t, i = 0) {
  const pts = [[x, y]];
  for (let j = 1; j <= segments; j++) {
    const a = Math.sin(t * speed + i * 1.3 + j * 0.35) * sway * (j / segments) + lean;
    x += (Math.sin(a) * length) / segments;
    y -= (Math.cos(a) * length) / segments;
    pts.push([x, y]);
  }
  return pts;
}

Object.assign(KIT, {
  hillLine, islandHeight, levelCut, chamferDistance, windingRiver, wanderingHeading, plotGrid,
  poissonPoints, scatterAlong, windowLit,
  gridAStar, nearestFreeCell, segmentClear, straightenPath, floodFill,
  branchingTree, swayingChain,
});
})();

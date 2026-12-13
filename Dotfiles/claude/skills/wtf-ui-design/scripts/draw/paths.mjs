/* paths.mjs: lines and grids on the page. A point is [x, y], a line is a list of points. */

export const distance = (a, b) => Math.hypot(b[0] - a[0], b[1] - a[1]);

/* Positive when the loop runs clockwise on the page. */
function signedArea(loop) {
  let doubled = 0;
  loop.forEach((p, i) => {
    const q = loop[(i + 1) % loop.length];
    doubled += p[0] * q[1] - q[0] * p[1];
  });
  return doubled / 2;
}

export const areaOf = (loop) => Math.abs(signedArea(loop));

/* Outlines all run one way and holes the other, so overlapping areas add up and only a hole is left empty. */
export const wind = (loop, isHole) => (signedArea(loop) > 0 === isHole ? [...loop].reverse() : loop);

/* Drops the points that sit within `tolerance` of a straight line (Douglas-Peucker). */
export function simplify(points, tolerance) {
  if (points.length < 3) return points;
  const first = points[0];
  const last = points.at(-1);
  const length = distance(first, last);
  let furthest = 0;
  let split = 0;
  for (let i = 1; i < points.length - 1; i++) {
    const p = points[i];
    const cross = (last[0] - first[0]) * (p[1] - first[1]) - (last[1] - first[1]) * (p[0] - first[0]);
    const off = length < 1e-6 ? distance(p, first) : Math.abs(cross) / length;
    if (off > furthest) {
      furthest = off;
      split = i;
    }
  }
  if (furthest <= tolerance) return [first, last];
  const before = simplify(points.slice(0, split + 1), tolerance);
  const after = simplify(points.slice(split), tolerance);
  return [...before.slice(0, -1), ...after];
}

const SNAP = 0.35;   // segment ends closer than this are the same point
const MAX_TURN = 0.9;   // radians; a sharper corner starts a new line

const cellOf = (p) => p.map((v) => Math.round(v / SNAP));

/* Joins [start, end] segments that continue each other into long lines. */
export function joinSegments(segments) {
  const endsByCell = new Map();
  segments.forEach((segment, index) => segment.forEach((point, end) => {
    const cell = cellOf(point).join();
    if (!endsByCell.has(cell)) endsByCell.set(cell, []);
    endsByCell.get(cell).push({ index, from: point, to: segment[1 - end] });
  }));

  const used = new Set();
  const direction = (a, b) => Math.atan2(b[1] - a[1], b[0] - a[0]);
  const nextAfter = (line) => {
    const tip = line.at(-1);
    const heading = direction(line.at(-2), tip);
    const [column, row] = cellOf(tip);
    let best = null;
    let bestScore = MAX_TURN;
    for (let x = column - 1; x <= column + 1; x++) {
      for (let y = row - 1; y <= row + 1; y++) {
        for (const candidate of endsByCell.get(`${x},${y}`) ?? []) {
          const gap = distance(candidate.from, tip);
          if (used.has(candidate.index) || gap > SNAP) continue;
          const difference = direction(candidate.from, candidate.to) - heading;
          const turn = Math.abs(Math.atan2(Math.sin(difference), Math.cos(difference)));
          const tooShortToTell = distance(candidate.from, candidate.to) < 0.05;
          const score = gap + (tooShortToTell ? 0.5 : turn);
          if (score < bestScore) {
            bestScore = score;
            best = candidate;
          }
        }
      }
    }
    return best;
  };
  const extend = (line) => {
    for (let next = nextAfter(line); next; next = nextAfter(line)) {
      used.add(next.index);
      line.push(next.to);
    }
  };

  const lines = [];
  segments.forEach((segment, index) => {
    if (used.has(index)) return;
    used.add(index);
    const line = [...segment];
    extend(line);
    line.reverse();
    extend(line);
    lines.push(simplify(line, 0.12));
  });
  return lines;
}

// Which sides of a grid square a contour crosses, by which corners are above the level:
// 1 = top left, 2 = top right, 4 = bottom right, 8 = bottom left. The high side stays on the right.
const CROSSINGS = {
  1: ['left top'], 2: ['top right'], 3: ['left right'], 4: ['right bottom'], 5: ['left top', 'right bottom'],
  6: ['top bottom'], 7: ['left bottom'], 8: ['bottom left'], 9: ['bottom top'], 10: ['top right', 'bottom left'],
  11: ['bottom right'], 12: ['right left'], 13: ['right top'], 14: ['top left'],
};

/* Closed loops round every area of a grid of numbers that is above `level`, in grid squares. */
export function contours(values, width, height, level, tolerance = 0.6) {
  const inside = (x, y) => x >= 0 && y >= 0 && x < width && y < height;
  const isHigh = (x, y) => inside(x, y) && values[y * width + x] > level;
  const crossing = (x1, y1, x2, y2) => {
    let t = 0.5;
    if (inside(x1, y1) && inside(x2, y2)) {
      const from = values[y1 * width + x1];
      const to = values[y2 * width + x2];
      t = (level - from) / (to - from);
    }
    return [x1 + (x2 - x1) * t, y1 + (y2 - y1) * t];
  };
  const key = (p) => `${p[0].toFixed(7)},${p[1].toFixed(7)}`;

  const steps = new Map();
  for (let y = -1; y < height; y++) {
    for (let x = -1; x < width; x++) {
      const corners = isHigh(x, y) * 1 + isHigh(x + 1, y) * 2 + isHigh(x + 1, y + 1) * 4 + isHigh(x, y + 1) * 8;
      const sides = {
        top: () => crossing(x, y, x + 1, y),
        right: () => crossing(x + 1, y, x + 1, y + 1),
        bottom: () => crossing(x, y + 1, x + 1, y + 1),
        left: () => crossing(x, y, x, y + 1),
      };
      for (const pair of CROSSINGS[corners] ?? []) {
        const [from, to] = pair.split(' ').map((side) => sides[side]());
        steps.set(key(from), { point: from, next: key(to) });
      }
    }
  }

  const loops = [];
  while (steps.size) {
    const loop = [];
    let at = steps.keys().next().value;
    while (steps.has(at)) {
      const { point, next } = steps.get(at);
      steps.delete(at);
      loop.push(point);
      at = next;
    }
    if (loop.length < 4) continue;
    const middle = loop.length >> 1;
    const firstHalf = simplify(loop.slice(0, middle + 1), tolerance);
    const secondHalf = simplify(loop.slice(middle), tolerance);
    loops.push([...firstHalf.slice(0, -1), ...secondHalf]);
  }
  return loops;
}

/* A grid of numbers with each one averaged with its neighbours. */
export function blur(values, width, height) {
  const at = (x, y) => values[Math.min(height - 1, Math.max(0, y)) * width + Math.min(width - 1, Math.max(0, x))];
  const row = (x, y) => at(x - 1, y) + 2 * at(x, y) + at(x + 1, y);
  return values.map((_, i) => {
    const x = i % width;
    const y = (i - x) / width;
    return (row(x, y - 1) + 2 * row(x, y) + row(x, y + 1)) / 16;
  });
}

export const escapeText = (text) => text.replaceAll('&', '&amp;').replaceAll('<', '&lt;');

/* Text broken between words into rows of at most `letters`. */
export function wrap(text, letters) {
  const rows = [];
  for (const word of text.split(' ')) {
    if (rows.length && rows.at(-1).length + 1 + word.length <= letters) rows[rows.length - 1] += ` ${word}`;
    else rows.push(word);
  }
  return rows;
}

/* The d attribute of an SVG path. */
export function pathData(lines, { closed = false } = {}) {
  const number = (v) => String(+v.toFixed(2));
  const write = (line) => `M${line.map((p) => p.map(number).join(' ')).join('L')}${closed ? 'Z' : ''}`;
  return lines.map(write).join('');
}

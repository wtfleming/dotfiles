/* life.js: legs and gaits, spines, individuals drawn from a kind, and how things move by themselves.
   Walkers, flocks and particles take a state and give the next one. Run them inside replay() in core.js, so a frame can
   be asked for in any order. A step's phase is an angle: a whole step is 2 pi. */
(() => {
const KIT = globalThis.KIT;
const { clamp, lerp, angleDiff, smoothstep, hslToRgb } = KIT;
const PI = Math.PI, TAU = PI * 2;

// ---------------------------------------------------------------- walking, seen from the side
/* Where a foot is at a moment of its step, from where it rests: x forward, y up. It is on the ground for the share duty
   of the step, moving back as steadily as the body moves on, so it does not slide; then it swings forward. */
function footStep(phase, stride, lift, duty = 0.5) {
  const u = KIT.wrap(phase / TAU + (1 - duty) / 2, 1) / (1 - duty); // 0..1 in the swing, over 1 on the ground
  if (u < 1) return { x: -Math.cos(PI * u) * stride, y: Math.sin(PI * u) * lift };
  return { x: stride * (1 - (2 * (u - 1) * (1 - duty)) / duty), y: 0 };
}
/* How far the phase turns for each unit the body walks. Drive the phase with distance, distance * strideRate(...), never
   with time: that is what plants the feet. */
const strideRate = (stride, duty = 0.5) => (PI * duty) / stride;
/* A gait: how long each foot is down, and the phase of each pair of legs, front to back, near side and far side. Add a
   leg's phase to the body's. tripod and wave take any number of pairs (an insect has 3, a spider 4). */
const GAITS = {
  walk: { duty: 0.65, legs: [{ near: 0, far: PI }, { near: PI / 2, far: 1.5 * PI }] }, // each hind foot, then the fore on its side
  trot: { duty: 0.5, legs: [{ near: 0, far: PI }, { near: PI, far: 0 }] }, // diagonal pairs
  pace: { duty: 0.6, legs: [{ near: 0, far: PI }, { near: 0, far: PI }] }, // both legs of a side: a camel
  bound: { duty: 0.4, legs: [{ near: 0, far: 0.4 }, { near: PI, far: PI + 0.4 }] }, // the fore pair, then the hind pair
  stride: { duty: 0.6, legs: [{ near: 0, far: PI }] }, // two legs, walking
  run: { duty: 0.35, legs: [{ near: 0, far: PI }] }, // two legs, running: both off the ground between steps
  tripod: { duty: 0.5, legs: (n) => Array.from({ length: n }, (_, i) => ({ near: ((i + 1) % 2) * PI, far: (i % 2) * PI })) },
  wave: { duty: 0.7, legs: (n) => Array.from({ length: n }, (_, i) => ({ near: (i * PI) / 2 + PI, far: (i * PI) / 2 })) },
};
function gaitTiming(name, pairs = 3) {
  const g = GAITS[name];
  if (!g) throw new Error(`"${name}" is not a gait (one of: ${Object.keys(GAITS).join(', ')})`);
  return { duty: g.duty, legs: typeof g.legs === 'function' ? g.legs(pairs) : g.legs };
}
/* Two bones from a hip to a point: where the knee goes so the foot lands on it. bend: 1 or -1, the side the knee goes to.
   Out of reach, the limb straightens toward the point, so check the foot it gives back. */
function twoBoneLimb(hip, target, upper, lower, bend) {
  const dx = target.x - hip.x, dy = target.y - hip.y;
  const reach = clamp(Math.hypot(dx, dy), Math.abs(upper - lower) + 0.01, upper + lower - 0.01);
  const first = Math.atan2(dy, dx) - bend * Math.acos(clamp((upper * upper + reach * reach - lower * lower) / (2 * upper * reach), -1, 1));
  const knee = { x: hip.x + Math.cos(first) * upper, y: hip.y + Math.sin(first) * upper };
  const second = Math.atan2(target.y - knee.y, target.x - knee.x);
  return { knee, foot: { x: knee.x + Math.cos(second) * lower, y: knee.y + Math.sin(second) * lower } };
}

// ---------------------------------------------------------------- a body seen from above: a spine that follows its head, feet that step
/* A spine moved on: points[0] is put at head, and every other point is drawn after the one before it, length behind,
   bending no more than maxBend radians at each joint. Gives new points. */
function followSpine(points, head, length, maxBend) {
  const out = [[...head]];
  for (let i = 1; i < points.length; i++) {
    const [lx, ly] = out[i - 1], toward = Math.atan2(points[i][1] - ly, points[i][0] - lx);
    let a = toward;
    if (i > 1) {
      const back = Math.atan2(ly - out[i - 2][1], lx - out[i - 2][0]);
      a = back + clamp(angleDiff(back, toward), -maxBend, maxBend);
    }
    out.push([lx + Math.cos(a) * length, ly + Math.sin(a) * length]);
  }
  return out;
}
/* A foot that stays where it was put until the body has left it behind, then steps. foot: { x, y, t } (t is 1 when
   planted). rest: where it would stand now. ahead: how far past that to step, [x, y]. mayStep: false while the opposite
   foot is in the air. Gives the next foot, with z, how high it is. */
function plantedFoot(foot, rest, stride, { ahead = [0, 0], mayStep = true, dt, time = 0.18, lift = 1 }) {
  let f = { z: 0, ...foot };
  if (f.t >= 1 && mayStep && Math.hypot(rest[0] - f.x, rest[1] - f.y) > stride / 2)
    f = { ...f, t: 0, from: [f.x, f.y], to: [rest[0] + ahead[0], rest[1] + ahead[1]] };
  if (f.t >= 1) return f;
  const t = Math.min(1, f.t + dt / time), e = smoothstep(0, 1, t);
  return { ...f, t, x: lerp(f.from[0], f.to[0], e), y: lerp(f.from[1], f.to[1], e), z: t < 1 ? lift * Math.sin(PI * t) : 0 };
}

// ---------------------------------------------------------------- individuals from a kind
const isRange = (g) => Array.isArray(g) && g.length === 2 && g.every((v) => typeof v === 'number');
/* One individual of a kind. Two numbers are a range, any other list is a choice, { chance: p } is true or false, and
   anything else is kept: { leg: [5, 7], coat: ['plain', 'spotted'], antlers: { chance: 0.4 }, gait: 'walk' }. */
function genomeFrom(kind, random) {
  const draw = (g) => (isRange(g) ? random.range(...g) : Array.isArray(g) ? random.pick(g) : g?.chance !== undefined ? random.chance(g.chance) : g);
  return Object.fromEntries(Object.entries(kind).map(([name, g]) => [name, draw(g)]));
}
/* A child of two of a kind: numbers between its parents', anything else one parent's, and now and then a mutation that
   never leaves the kind. */
function crossGenomes(a, b, kind, random, mutation = 0.05) {
  const fresh = genomeFrom(kind, random), child = {};
  for (const [name, g] of Object.entries(kind)) {
    const t = random.next(), mutates = random.chance(mutation);
    if (isRange(g)) child[name] = clamp(lerp(a[name], b[name], t) + (mutates ? random.range(-1, 1) * mutation * (g[1] - g[0]) : 0), ...g);
    else child[name] = mutates ? fresh[name] : t < 0.5 ? a[name] : b[name];
  }
  return child;
}
/* A coat's colours that go together, as [r, g, b]: the back, a paler belly, and an accent across the wheel. hue: about
   which hue, and spread: how far from it. s, l: ranges. accent: degrees round from the back. */
function coatColours(random, { hue = random.range(0, 360), spread = 25, s = [0.35, 0.6], l = [0.42, 0.6], accent } = {}) {
  const h = hue + random.range(-1, 1) * spread, sat = random.range(...s), light = random.range(...l);
  const turn = (accent ?? random.pick([150, 180, 30, -30, 60, -60, 120])) + random.range(-15, 15);
  return {
    back: hslToRgb([h, sat, light]),
    belly: hslToRgb([h + random.range(10, 35), sat * 0.45, clamp(light + 0.26, 0.6, 0.9)]),
    accent: hslToRgb([h + turn, clamp(sat + random.range(0, 0.25), 0, 0.85), clamp(light + random.range(-0.05, 0.18), 0.3, 0.75)]),
  };
}

// ---------------------------------------------------------------- moving by itself
/* One step of a damped spring: [x, v] a moment later. Stiff springs need small steps: keep dt * sqrt(stiffness) under 1. */
function dampedSpring(x, v, target, stiffness, damping, dt) {
  v += (-stiffness * (x - target) - damping * v) * dt;
  return [x + v * dt, v];
}
/* A flock or a school a moment later. agents: { x, y, vx, vy, seed?, speed? }. Each steers to the middle (cohesion) and
   the common heading (alignment), away from any within separation.within, and holds its speed in [least, most]. flee:
   { x, y, push }. band: { from, to, pull }, heights to keep between. wander: { t, rate: [x, y], amount: [x, y] }. */
function flockStep(agents, dt, { cohesion, alignment, separation, speed, flee, band, wander }) {
  const n = agents.length, mean = (k) => agents.reduce((s, a) => s + a[k], 0) / n, [cx, cy, cvx, cvy] = ['x', 'y', 'vx', 'vy'].map(mean);
  return agents.map((a) => {
    let ax = (cx - a.x) * cohesion + (cvx - a.vx) * alignment, ay = (cy - a.y) * cohesion + (cvy - a.vy) * alignment;
    for (const b of agents) {
      const dx = a.x - b.x, dy = a.y - b.y, d2 = dx * dx + dy * dy;
      if (b === a || d2 >= separation.within ** 2) continue;
      ax += (dx * separation.push) / (d2 + 1);
      ay += (dy * separation.push) / (d2 + 1);
    }
    if (band) ay += (Math.max(0, band.from - a.y) - Math.max(0, a.y - band.to)) * band.pull;
    if (flee) {
      const dx = a.x - flee.x, dy = a.y - flee.y, d = Math.hypot(dx, dy) + 1;
      ax += (dx / d) * flee.push;
      ay += (dy / d) * flee.push;
    }
    if (wander) {
      ax += Math.sin(wander.t * wander.rate[0] + (a.seed || 0)) * wander.amount[0];
      ay += Math.cos(wander.t * wander.rate[1] + (a.seed || 0)) * wander.amount[1];
    }
    let vx = a.vx + ax * dt, vy = a.vy + ay * dt;
    const now = Math.hypot(vx, vy) || 1e-6, k = clamp(now, speed[0] * (a.speed ?? 1), speed[1] * (a.speed ?? 1)) / now;
    vx *= k;
    vy *= k;
    return { ...a, x: a.x + vx * dt, y: a.y + vy * dt, vx, vy };
  });
}
/* A walker on a grid of tiles a moment later: to the middle of its tile (tx, ty), then on to a neighbour it may step to,
   sometimes after a pause { chance, from, to }. canStep(fromX, fromY, toX, toY). moving: whether it walked just now. */
function gridWalk(walker, dt, { speed, canStep, random, pause }) {
  const a = { ...walker, moving: false };
  if (a.wait > 0) { a.wait -= dt; return a; }
  const dx = a.tx - a.x, dy = a.ty - a.y, d = Math.hypot(dx, dy);
  if (d >= 0.05) {
    const k = Math.min(1, (speed * dt) / d);
    return { ...a, x: a.x + dx * k, y: a.y + dy * k, dir: dx ? Math.sign(dx) : a.dir, moving: true };
  }
  const x = Math.floor(a.x), y = Math.floor(a.y), open = [[1, 0], [-1, 0], [0, 1], [0, -1]].filter(([i, j]) => canStep(x, y, x + i, y + j));
  if (open.length) {
    const [i, j] = random.pick(open);
    a.tx = x + i + 0.5;
    a.ty = y + j + 0.5;
  }
  if (pause && random.chance(pause.chance)) a.wait = random.range(pause.from, pause.to);
  return a;
}
/* Which way to run: every threat { x, y, r: its reach } pushes away, the pushes added. [0, 0] with none in reach. */
function fleeVector(x, y, threats) {
  let fx = 0, fy = 0;
  for (const q of threats) {
    const d = Math.hypot(x - q.x, y - q.y);
    if (d < q.r) { fx += (x - q.x) / (d + 0.1); fy += (y - q.y) / (d + 0.1); }
  }
  return [fx, fy];
}
/* A follower's place behind a leader heading la. slot: 0, 1, 2... kind: vee (birds), school (fish), cluster (a loose
   herd). gap: the distance between neighbours. Pull the follower toward it with dampedSpring. */
function formationSlot(kind, lx, ly, la, slot, gap = 7) {
  const place = (back, side) => ({ x: lx - Math.cos(la) * back - Math.sin(la) * side, y: ly - Math.sin(la) * back + Math.cos(la) * side });
  if (kind === 'vee') {
    const back = Math.ceil((slot + 1) / 2) * gap;
    return place(back, (slot % 2 ? 1 : -1) * back * 0.7);
  }
  if (kind === 'school') return place(gap * (0.5 + slot * 0.25), Math.sin(slot * 2.1) * gap * 0.6);
  if (kind === 'cluster') return place(Math.cos(slot * 2.4) * gap * (1 + (slot % 4) * 0.6), Math.sin(slot * 2.4) * gap * (1 + (slot % 4) * 0.6));
  throw new Error(`"${kind}" is not a formation (one of: vee, school, cluster)`);
}
/* Something that rises in pulses and sways (a jelly, a paper lantern). a: { x, y, phase, seed? }. */
function pulseRise(a, dt, t, { rate = 2.2, push = 9, sway = [0.3, 3] } = {}) {
  const phase = a.phase + dt * rate;
  return { ...a, phase, x: a.x + Math.sin(t * sway[0] + (a.seed || 0)) * sway[1] * dt, y: a.y - Math.max(0, Math.sin(phase)) * push * dt };
}

// ---------------------------------------------------------------- particles: { x, y, z: depth 0.4 far .. 1 near, p: phase, s: its own number 0..1 }
const particleField = (count, w, h, random) =>
  Array.from({ length: count }, () => ({ x: random.range(0, w), y: random.range(0, h), z: random.range(0.4, 1), p: random.range(0, TAU), s: random.next() }));
const drift = (q, dt, vx, vy) => ({ ...q, x: q.x + vx * dt, y: q.y + vy * dt, p: q.p + dt * (1 + q.s) });
/* Rain, snow, petals, leaves. sway: [rate, amount], a side to side flutter. */
const fall = (q, dt, { speed, wind = 0, sway = [1, 0] }) => drift(q, dt, (wind + Math.sin(q.p * sway[0]) * sway[1]) * q.z, speed * q.z);
/* Bubbles, embers, smoke. spread: how much faster the fastest is. */
const rise = (q, dt, { speed, spread = 0, wind = 0, sway = [1, 0] }) => drift(q, dt, wind + Math.sin(q.p * sway[0]) * sway[1], -(speed + q.s * spread));
/* Dust, plankton, fireflies: small loops where it is. x and y: [rate, amount]. */
const hover = (q, dt, { x, y }) => drift(q, dt, Math.sin(q.p * x[0]) * x[1], Math.cos(q.p * y[0]) * y[1]);
/* What leaves the field comes back on the far side, so it never thins out. */
const wrapAround = (q, w, h, margin = 30) =>
  ({ ...q, x: KIT.wrap(q.x + margin, w + margin * 2) - margin, y: KIT.wrap(q.y + margin, h + margin * 2) - margin });

Object.assign(KIT, {
  footStep, strideRate, gaitTiming, twoBoneLimb, followSpine, plantedFoot,
  genomeFrom, crossGenomes, coatColours, dampedSpring, flockStep, gridWalk, fleeVector, formationSlot, pulseRise,
  particleField, fall, rise, hover, wrapAround,
});
})();

/* deer.js: a deer, side-on. A kind is ranges to draw from, an individual is one draw, and a pose is a list of parts for
   drawParts. One unit is about a hand's width; x is forward and y is up from the ground under the middle of the body. */
function makeDeer() {
  const { genomeFrom, coatColours, tones, gaitTiming, strideRate, footStep, twoBoneLimb, clamp } = KIT;
  const KIND = { leg: [7.6, 9], long: [0.92, 1.1], deep: [0.92, 1.1], neck: [4.6, 6], antlers: { chance: 0.5 }, spotted: { chance: 0.4 }, hue: [18, 34], size: [0.92, 1.06] };
  const WALK = gaitTiming('walk');

  function individual(random, g = genomeFrom(KIND, random), fawn = false) {
    const coat = coatColours(random, { hue: g.hue, spread: 5, s: [0.38, 0.52], l: [0.4, 0.5], accent: 0 });
    if (fawn) Object.assign(g, { size: 0.62, antlers: false, spotted: true, neck: g.neck * 0.85 });
    const stride = g.leg * 0.34;
    return { g, coat, stride, turn: strideRate(stride, WALK.duty) / g.size }; // turn: how far its step moves on for each unit it walks
  }

  /* How the deer stands when it has walked far units. groundAt(x): how high the ground is x units ahead of it. light(c): a
     colour as the hour shows it. look: -1 head down .. 1 head up. */
  function pose(deer, far, groundAt, look) {
    const { g, stride } = deer, phase = far * deer.turn, parts = [], at = (x) => groundAt(x * g.size) / g.size;
    const slope = clamp((at(5) - at(-5)) / 10, -0.4, 0.4), bob = Math.cos(phase * 2) * 0.12;
    const on = (x, y) => [x, y + x * slope + bob]; // a point of the body, tilted with the ground
    const L = g.long, D = g.deep, hip = g.leg * 0.98;
    for (const [side, z] of [['far', 0], ['near', 4]])
      WALK.legs.forEach((pair, k) => {
        const front = k === 0, [hx, hy] = on((front ? 4.3 : -4.5) * L, hip), f = footStep(phase + pair[side], stride, 1.5, WALK.duty);
        const foot = { x: hx + f.x, y: at(hx + f.x) + f.y }, bone = g.leg * 0.535;
        const { knee, foot: end } = twoBoneLimb({ x: hx, y: hy }, { x: foot.x, y: foot.y + 0.35 }, bone, bone, front ? -1 : 1); // a fore knee bends forward, a hock back
        const tone = side === 'far' ? 'shade' : 'coat';
        parts.push({ s: 'cap', x1: hx, y1: hy + 0.6, r1: front ? 1.25 : 1.7, x2: knee.x, y2: knee.y, r2: 0.55, z, tone });
        parts.push({ s: 'cap', x1: knee.x, y1: knee.y, r1: 0.52, x2: end.x, y2: end.y, r2: 0.36, z: z + 0.1, tone });
        parts.push({ s: 'cap', x1: end.x, y1: end.y, r1: 0.4, x2: end.x + 0.35, y2: end.y - 0.1, r2: 0.36, z: z + 0.2, tone: 'hoof' });
      });
    const ell = (x, y, rx, ry, rot = 0) => [...on(x, y), rx, ry, rot + slope], top = hip + 1.1;
    parts.push({ s: 'body', ells: [ell(3.7 * L, top + 0.1, 3 * L, 2.75 * D), ell(0, top - 0.1, 4.6 * L, 2.35 * D), ell(-4 * L, top + 0.25, 2.9 * L, 2.6 * D)], z: 2, tone: 'coat', mark: 'body' });
    const tilt = 1.02 + look * 0.22, [nx, ny] = on(5 * L, top + 1.2), hx = nx + Math.cos(tilt) * g.neck, hy = ny + Math.sin(tilt) * g.neck;
    parts.push({ s: 'cap', x1: nx - 0.4, y1: ny - 0.6, r1: 2, x2: hx, y2: hy, r2: 1.05, z: 2.5, tone: 'coat' });
    parts.push({ s: 'ell', x: hx - 1.1, y: hy + 1.1, rx: 1.45, ry: 0.55, rot: 2.5, z: 2.4, tone: 'shade' }); // far ear
    parts.push({ s: 'body', ells: [[hx + 0.5, hy + 0.3, 1.6, 1.25, -0.2], [hx + 2, hy - 0.25, 1.35, 0.72, -0.28]], z: 3, tone: 'coat' });
    parts.push({ s: 'ell', x: hx + 3.2, y: hy - 0.55, rx: 0.4, ry: 0.36, z: 3.2, tone: 'hoof' }); // nose
    parts.push({ s: 'ell', x: hx - 0.9, y: hy + 1.15, rx: 1.5, ry: 0.58, rot: 2.3, z: 3.3, tone: 'belly' });
    parts.push({ s: 'eye', x: hx + 0.95, y: hy + 0.55, r: 0.3, z: 3.4 });
    if (g.antlers)
      for (const [z, dx] of [[2.3, 0.5], [3.1, 0]]) {
        const a = [hx + dx - 0.1, hy + 1.3], curve = [a, [a[0] - 1.1, a[1] + 1.8], [a[0] - 0.9, a[1] + 3.6], [a[0] + 0.3, a[1] + 4.8]];
        parts.push({ s: 'line', pts: curve, w: 0.36, z, tone: 'horn' });
        for (const [i, dx2, dy] of [[1, 1.3, 1.2], [2, 1.3, 0.9]]) parts.push({ s: 'line', pts: [curve[i], [curve[i][0] + dx2, curve[i][1] + dy]], w: 0.3, z, tone: 'horn' });
      }
    const [tx, ty] = on(-6.7 * L, top + 0.9);
    parts.push({ s: 'ell', x: tx, y: ty, rx: 0.65, ry: 1.2, rot: 0.5 + Math.sin(phase) * 0.12, z: 2.2, tone: 'belly' });
    return parts;
  }

  /* What drawParts needs to colour it. */
  function dress(deer, light) {
    const { back, belly } = deer.coat, dark = back.map((v) => v * 0.72);
    const set = Object.fromEntries(Object.entries({ coat: back, shade: dark, belly, hoof: [52, 40, 38], horn: [196, 170, 130] }).map(([k, c]) => [k, tones(light(c))]));
    const marks = (g, p, k) => {
      if (p.mark !== 'body') return;
      const [, [bx, by, rx, ry]] = p.ells;
      g.fillStyle = KIT.rgba(light(belly), 0.75);
      g.beginPath();
      g.ellipse(bx * k, -(by - ry * 1.05) * k, rx * 1.7 * k, ry * 0.62 * k, 0, 0, Math.PI * 2);
      g.fill();
      if (!deer.g.spotted) return;
      for (let i = 0; i < 16; i++) {
        const x = bx - 6 + (i % 8) * 1.25 + (i > 7 ? 0.6 : 0), y = by + (i > 7 ? 0.5 : 1.5) + Math.sin(i * 2.4) * 0.25;
        g.beginPath();
        g.arc(x * k, -y * k, 0.27 * k, 0, Math.PI * 2);
        g.fill();
      }
    };
    return { toneOf: (name) => set[name], line: set.coat.line, shadow: 15, marks };
  }
  return { KIND, individual, pose, dress };
}

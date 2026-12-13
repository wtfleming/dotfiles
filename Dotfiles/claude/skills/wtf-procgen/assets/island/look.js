/* look.js: how the island looks. Every colour is here, graded together, and every sprite is drawn from them once. */
function makeLook(SEED) {
  const { SeededRandom, hexToRgb, gradeColour, packRgb, hueShiftTone, buffer, fillEllipse, fillCapsule, lineCells, outlinePass,
    trimSprite, spriteFromRows, leafCrown, barkTrunk, roofPlan, roofTone, branchingTree, footStep, strideRate, gaitTiming, coatColours, genomeFrom } = KIT;

  // ------------------------------------------------------------ colour
  // One grade over every colour: change the mood of the whole island here.
  const GRADE = { sat: 1.08, warm: 0.05, contrast: 1.04 };
  const hex = (s) => packRgb(...hexToRgb(gradeColour(s, GRADE)));
  // A colour's ramp, -2 (darkest) .. 2 (lightest). Memoised, as it is asked for a million times.
  const ramps = new Map();
  const tone = (c, k) => {
    if (!ramps.has(c)) ramps.set(c, [-1.7, -0.85, 0, 0.75, 1.5].map((s) => (s ? hueShiftTone(c, s) : c)));
    return ramps.get(c)[k + 2];
  };
  const C = Object.fromEntries(Object.entries({
    sand: '#ead9a2', wetSand: '#d3bd86', lush: '#74c25a', dry: '#a7c463', wood1: '#58a44c', wood2: '#468f48', heath: '#86a05c',
    moor: '#a08f6a', rock: '#a39c8e', earth: '#a8774f', stone: '#8f8c87', dirt: '#cfac72', plank: '#a9763f', bank: '#9c7c4e',
    wheat: '#e2c25c', greens: '#6aab4b', cabbage: '#93c979', fallow: '#a87b53', bark: '#5b3b26', barkLit: '#87593a',
    leafInk: '#1e2b22', ink: '#24191b', plaster: '#ece0c6', timber: '#c9996a', door: '#5d3b25', glass: '#33496c', lit: '#ffd98a',
    lamp: '#fff0b0', pole: '#3b2f2c', smoke: '#d9d6d2', rain: '#a9c2e2', firefly: '#e9ff8f', gull: '#fbfbf6', bloom: '#fff0f6',
  }).map(([k, v]) => [k, hex(v)]));
  C.flowers = ['#fff4e0', '#ffd75a', '#ff9fb8', '#c9a9ff'].map(hex);
  const LEAF = {
    meadow: ['#2f6b35', '#4d9a43', '#78c25a', '#a8df7c'], wood: ['#24532f', '#3b7d3c', '#5aa148', '#86c767'],
    pine: ['#1d4433', '#2e6444', '#468556', '#6aa874'], blossom: ['#7a4a6a', '#c9739c', '#f0a3c3', '#ffd6e6'],
  };
  for (const k in LEAF) LEAF[k] = LEAF[k].map(hex);
  const SEA = {
    LV: ['#74cfdc', '#5ec0d7', '#4caecf', '#3e9bc5', '#3489ba', '#2c78ad', '#25679f'].map(hex), SAND: ['#e2d3a0', '#bfd0a6', '#8cc2b4'].map(hex),
    FOAM: hex('#f6fdff'), FOAM2: hex('#c4ecf2'), GLINT: hex('#ffffff'), GLINT2: hex('#dff8ff'), WEED: hex('#2f7db0'), WEED2: hex('#3487b6'),
  };
  const RIVER = { ...SEA, LV: ['#9ee6dc', '#86d9d6', '#6fcad0', '#5cb8c8', '#4ea6bf', '#4494b4', '#3b83a8'].map(hex), WEED: hex('#4a9a8a'), WEED2: hex('#58a890') };

  // ------------------------------------------------------------ plants
  function tree({ kind, leaf, size, lean, id }) {
    const r = buffer(34, 44), x = 17, y = 41, random = new SeededRandom(SEED * 7 + id);
    if (kind === 'cone') {
      const up = Math.round(1 + 2 * size), k = 0.45 + size * 0.6;
      barkTrunk(r, x, y - up - 6 * size, y, 1, [C.bark, C.barkLit]);
      for (let j = 0; j < 3; j++) leafCrown(r, random, x, y - up - 2 * k - j * 3.8 * k, (3.6 - j * 1.05) * k, (2.6 - j * 0.75) * k, LEAF[leaf], { clumps: 4 });
    } else {
      const rx = 2.4 + 4 * size, ry = rx * 0.84, cy = y - Math.round(1 + 3.2 * size) - ry * 0.8;
      barkTrunk(r, x, cy + ry * 0.3, y, size > 0.55 ? 2 : 1, [C.bark, C.barkLit], lean);
      leafCrown(r, random, x + lean, cy, rx, ry, LEAF[leaf], leaf === 'blossom' ? { bloom: C.bloom, bloomEvery: 7 } : {});
    }
    outlinePass(r, C.leafInk);
    return trimSprite(r, x, y);
  }
  function palm({ lean, id }) {
    const r = buffer(30, 30), x = 15, y = 27, top = y - 13, random = new SeededRandom(SEED + id);
    barkTrunk(r, x, top, y, 1, [C.bank, C.bank], lean);
    for (let f = 0; f < 7; f++) { // fronds: each goes out at its own angle and falls under its own weight
      const a = -Math.PI * (0.04 + (0.92 * f) / 6), long = random.range(5.5, 7.5);
      let px = x + lean, py = top;
      for (let j = 1; j <= 5; j++) {
        const u = j / 5, nx = x + lean + Math.cos(a) * long * u, ny = top + Math.sin(a) * long * 0.7 * u + u * u * 5;
        lineCells(px, py, nx, ny, (i, k) => (r.px[k * r.w + i] = LEAF.meadow[j < 3 ? 3 : j < 5 ? 2 : 1]));
        px = nx;
        py = ny;
      }
    }
    outlinePass(r, C.leafInk);
    return trimSprite(r, x, y);
  }
  // The old tree on the summit: branches, with blossom at every tip.
  const greatTree = (() => {
    const r = buffer(64, 60), x = 32, y = 57, random = new SeededRandom(SEED + 77);
    const { segments, tips } = branchingTree(x, y, { levels: 5, spread: 0.62, decay: 0.74, length: 11, width: 3.6 }, random);
    for (const s of segments) fillCapsule(r, s.x0, s.y0, s.width / 2, s.x1, s.y1, s.width * 0.37, s.level > 3 ? C.bark : C.barkLit);
    for (const [tx, ty] of tips) leafCrown(r, random, tx, ty, 3.4, 2.8, LEAF.blossom, { clumps: 3, bloom: C.bloom, bloomEvery: 6 });
    outlinePass(r, C.leafInk);
    return trimSprite(r, x, y);
  })();

  // ------------------------------------------------------------ what people build
  function house({ w, d, tall, kind, cover, roof, wall, door }) {
    const r = buffer(w + 6, d + tall + 9), x = (w >> 1) + 3, y = d + tall + 6, left = x - (w >> 1), windows = [];
    for (let j = 0; j < tall; j++)
      for (let i = 0; i < w; i++) {
        const inDoor = i >= door && i < door + 2 && j < 4;
        r.px[(y - j) * r.w + left + i] = inDoor ? C.door : tone(wall, j === tall - 1 ? -2 : i === w - 1 ? -1 : 0); // dark under the eave
      }
    for (let i = 1; i < w - 1; i += 3) {
      if (i + 1 >= door && i <= door + 2) continue;
      r.px[(y - 2) * r.w + left + i] = C.glass;
      windows.push([left + i - x, -2]);
    }
    const plan = roofPlan(kind, w, d, 1, x, y - tall);
    for (let j = plan.yN; j <= plan.yS; j++) for (let i = plan.x0; i <= plan.x1; i++) r.px[j * r.w + i] = tone(roof, roofTone(plan, cover, i, j));
    for (let j = 0; j < 4; j++) for (let i = 0; i < 2; i++) r.px[(plan.yR - 3 + j) * r.w + x + (w >> 2) + i] = tone(C.stone, j ? -i : 1);
    outlinePass(r, C.ink);
    return { ...r, ax: x, ay: y, windows, flue: [w >> 2, plan.yR - 4 - y] };
  }
  const post = spriteFromRows(['l', 'p', 'p', 'p'], (ch) => (ch === 'l' ? C.lamp : C.pole), C.ink);

  // ------------------------------------------------------------ who lives here. A walk is a few drawings, picked by the step's phase
  function person(random) {
    const g = genomeFrom({ skin: ['#f1c9a5', '#d9a77e', '#b07a52', '#8a5a3a'], hair: ['#2b1d14', '#5a3a22', '#c9a26a', '#d8d2c8'], hat: { chance: 0.35 } }, random);
    const coat = coatColours(random, { s: [0.45, 0.7], l: [0.42, 0.56] });
    const ink = { h: hex(g.hat ? '#e0c068' : g.hair), k: hex(g.skin), s: packRgb(...coat.back), t: tone(packRgb(...coat.accent), -1) };
    const body = [g.hat ? 'hhhh' : '.hh.', '.kk.', '.ss.', 'ssss', '.ss.'];
    return [['.tt.', '.tt.'], ['.tt.', 't..t'], ['.tt.', '..t.']].map((legs) => spriteFromRows([...body, ...legs], (ch) => ink[ch], C.ink));
  }
  const DEER = { size: [0.85, 1.1], antlers: { chance: 0.4 }, hue: [24, 36] };
  function deer(random, fawn) {
    const g = genomeFrom(DEER, random), s = g.size * (fawn ? 0.72 : 1), { legs, duty } = gaitTiming('walk'), STRIDE = 1;
    const coat = coatColours(random, { hue: g.hue, spread: 8, s: [0.35, 0.5], l: [0.4, 0.5] }), back = packRgb(...coat.back), belly = packRgb(...coat.belly);
    const draw = (phase, grazing) => {
      const r = buffer(19, 15), y = 12, dot = (x, j, c) => (r.px[Math.round(j) * r.w + Math.round(x)] = c);
      for (const side of ['far', 'near'])
        legs.forEach((pair, k) => {
          const f = footStep(phase + pair[side], STRIDE, 1, duty), x = (k ? 6.5 : 11.5) + f.x + (side === 'far' ? 0.6 : 0);
          for (let j = 9; j <= y - (f.y > 0.5 ? 1 : 0); j++) dot(x, j, side === 'far' ? tone(back, -1) : back);
        });
      fillEllipse(r, 9, 7.5, 3.8 * s, 2 * s, back);
      fillEllipse(r, 9, 8.6, 2.6 * s, 0.7, belly);
      const hx = 9 + 4.6 * s, hy = grazing ? 9.5 : 5 - s;
      fillCapsule(r, 9 + 2.6 * s, 6.8, 1, hx - 0.6, hy + 0.6, 0.8, back);
      fillEllipse(r, hx, hy, 1.5, 1.1, tone(back, 1));
      dot(hx - 1, hy - 2, back);
      if (g.antlers && !fawn && !grazing) for (const [i, j] of [[-1, -3], [0, -3], [-2, -4], [1, -4]]) if (hy + j >= 1) dot(hx + i, hy + j, belly);
      dot(9 - 4 * s, 6, belly); // its tail
      outlinePass(r, C.ink);
      return { ...r, ax: 9, ay: y };
    };
    return { walk: Array.from({ length: 8 }, (_, i) => draw((i / 8) * Math.PI * 2, false)), graze: draw(0, true), turn: strideRate(STRIDE, duty) };
  }
  const gull = [['#...#', '.#.#.', '..#..'], ['.....', '##.##', '..#..']].map((rows) => spriteFromRows(rows, () => C.gull));

  return { C, LEAF, SEA, RIVER, hex, tone, tree, palm, greatTree, house, post, person, deer, gull };
}

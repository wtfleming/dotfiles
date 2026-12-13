/* land.js: the island a seed grows, built once as maps of one value per pixel: its terraces, river, villages, fields, roads
   and trees. Later steps read the maps of earlier ones, so the order matters. */
function makeLand(SEED, W, H, look) {
  const { SeededRandom, clamp, latticeRandom, latticeHash, indexRandom, fractalNoise, islandHeight, levelCut, chamferDistance, floodFill, windingRiver,
    plotGrid, poissonPoints, gridAStar, nearestFreeCell, lineCells } = KIT;
  const { C, hex, tone } = look;
  const ROWS = H + 32; // a few more rows than the picture, since high land is lifted up into view
  const n = W * ROWS, TOP = 6, LAND = 0.44; // the highest terrace, and the share of the picture that is land
  const at = (x, y) => clamp(Math.round(y), 0, ROWS - 1) * W + clamp(Math.round(x), 0, W - 1);
  const map = (f) => Float32Array.from({ length: n }, (_, i) => f(i % W, (i / W) | 0, i));
  const mask = (f) => Uint8Array.from({ length: n }, (_, i) => (f(i) ? 1 : 0));

  // ------------------------------------------------------------ height, cut into terraces: -1 the sea, 0 the beach, 1..6 above it
  const height = map((x, y) => islandHeight((x - W / 2) * 0.5 + 100, (y - H / 2) * 0.5 + 100, 200, SEED, { long: true, rough: 0.6 }));
  const shore = levelCut(height.subarray(0, W * H), 1 - LAND), step = (levelCut(height.filter((e) => e > shore), 0.97) - shore) / TOP;
  const level = Int8Array.from(height, (e) => (e < shore ? -1 : Math.min(TOP, Math.floor((e - shore) / step))));
  let main = new Map(); // the largest piece of land: the villages and roads keep to it
  for (let i = 0, seen = new Uint8Array(n); i < n; i++) {
    if (level[i] < 0 || seen[i]) continue;
    const piece = floodFill(i, W, n, (j) => level[j] >= 0);
    for (const j of piece.keys()) seen[j] = 1;
    if (piece.size > main.size) main = piece;
    if (piece.size < 40) for (const j of piece.keys()) level[j] = -1; // too small to stand on
  }
  let peak = main.keys().next().value;
  for (const i of main.keys()) if (i < W * H && height[i] > height[peak]) peak = i;
  const summit = { x: peak % W, y: (peak / W) | 0 };
  // Distances, in thirds of a pixel: to the land from the sea, and to the sea from the land.
  const toLand = chamferDistance(mask((i) => level[i] < 0), W, ROWS), toSea = chamferDistance(mask((i) => level[i] >= 0), W, ROWS);

  // ------------------------------------------------------------ the river: the highest winding band of land that reaches the sea
  const river = new Uint8Array(n);
  {
    const band = mask((i) => main.has(i) && windingRiver(i % W, (i / W) | 0, SEED, 0.06) > 0), seen = new Uint8Array(n);
    let best = null, source = -1;
    for (let i = 0; i < n; i++) {
      if (!band[i] || seen[i]) continue;
      const run = [...floodFill(i, W, n, (j) => band[j]).keys()], top = Math.max(...run.map((j) => height[j]));
      for (const j of run) seen[j] = 1;
      if (run.length > 60 && run.some((j) => toSea[j] <= 3) && top > source) { best = run; source = top; }
    }
    for (const i of best ?? []) river[i] = 1;
  }
  const inRiver = chamferDistance(river, W, ROWS), toRiver = chamferDistance(mask((i) => !river[i]), W, ROWS);

  // ------------------------------------------------------------ villages, on the flattest ground: one near the sea, one far from it
  const used = new Uint8Array(n); // 1 a house, 2 a square, 3 a field, 4 a road
  const sameLevel = (x, y, rx, ry) => { // the share of a patch that is one dry terrace
    let same = 0, all = 0;
    for (let j = -ry; j <= ry; j += 2) for (let i = -rx; i <= rx; i += 2, all++) same += level[at(x + i, y + j)] === level[at(x, y)] && !river[at(x + i, y + j)];
    return same / all;
  };
  const sites = [];
  for (let y = 28; y < H - 20; y += 4)
    for (let x = 24; x < W - 24; x += 4) {
      const i = at(x, y);
      if (level[i] >= 1 && level[i] <= 4 && main.has(i) && toRiver[i] > 30) sites.push({ x, y, i, flat: sameLevel(x, y, 16, 12) });
    }
  const villages = [], choose = (score, list) => { if (list.length) villages.push(list.reduce((a, b) => (score(b) > score(a) ? b : a))); };
  choose((s) => s.flat - Math.abs(toSea[s.i] - 70) / 200, sites);
  choose((s) => s.flat - level[s.i] * 0.02, sites.filter((s) => Math.hypot(s.x - villages[0].x, s.y - villages[0].y) > 90 && toSea[s.i] > 50));
  for (const v of villages) // people level the ground they build on, and terrace the slope round it
    for (const i of main.keys()) {
      const x = i % W, y = (i / W) | 0, d = Math.hypot((x - v.x) / 34, (y - v.y) / 21) + (fractalNoise(x / 20, y / 20, SEED + 8, 2) - 0.5) * 0.5;
      const L = level[v.i], give = Math.max(0, Math.floor((d - 1) * 7));
      if (d < 2 && level[i] > 0) level[i] = Math.max(1, clamp(level[i], L - give, L + give));
    }
  const toBeach = chamferDistance(mask((i) => level[i] !== 0), W, ROWS);
  const STYLES = [[['thatch', '#caa35c'], ['plank', '#8d6b4b']], [['redtile', '#bb5840'], ['tile', '#5c719c']]], houses = [], fields = new Uint32Array(n);
  const CROPS = [C.wheat, C.greens, C.cabbage, C.fallow, C.wheat, 0, 0, 0];
  villages.forEach((v, k) => {
    const random = new SeededRandom(SEED + 101 * (k + 1));
    for (let j = -4; j <= 4; j++) for (let i = -6; i <= 6; i++) used[at(v.x + i, v.y + j)] = 2;
    for (let tries = 0, built = 0; tries < 1500 && built < 8; tries++) { // further out the more tries have failed
      const a = random.range(0, Math.PI * 2), far = random.range(9, 22 + tries / 60), w = random.int(8, 12), d = random.int(5, 7);
      const x0 = Math.round(v.x + Math.cos(a) * far * 1.3 - w / 2), y0 = Math.round(v.y + Math.sin(a) * far * 0.8 - d / 2), L = level[at(x0, y0)];
      let clear = L >= 1 && x0 > 4 && x0 + w < W - 4 && y0 > 16 && y0 + d < H - 2;
      for (let y = y0 - 4; clear && y < y0 + d + 3; y++)
        for (let x = x0 - 2; x < x0 + w + 2; x++) if (level[at(x, y)] !== L || used[at(x, y)] || toRiver[at(x, y)] < 9 || toSea[at(x, y)] < 12) { clear = false; break; }
      if (!clear) continue;
      for (let y = y0; y < y0 + d; y++) for (let x = x0; x < x0 + w; x++) used[at(x, y)] = 1;
      const [cover, roof] = random.pick(STYLES[k]);
      houses.push({ id: houses.length, x: x0 + (w >> 1), y: y0 + d - 1, sprite: look.house({ w, d, cover, roof: hex(roof), tall: random.int(4, 6),
        kind: random.pick(['gable', 'hip']), wall: random.chance(0.6) ? C.plaster : C.timber, door: random.int(1, w - 3), chimney: true }) });
      built++;
    }
    for (let y = v.y - 42; y <= v.y + 42; y++) // fields round it, in plots laid at the village's own angle
      for (let x = v.x - 58; x <= v.x + 58; x++) {
        const i = at(x, y), d = Math.hypot((x - v.x) * 0.8, y - v.y), angle = 0.35 + k * 0.5;
        if (x < 0 || x >= W || y < 0 || y >= ROWS || d < 15 || d > 24 + 24 * fractalNoise(x / 38, y / 38, SEED + 5, 3)) continue;
        if (level[i] !== level[v.i] || used[i] || toRiver[i] < 9 || toSea[i] < 15) continue;
        const p = plotGrid(x - v.x, y - v.y, 7, angle), crop = CROPS[latticeHash(p.iu, p.iv, SEED) & 7];
        if (!crop) continue;
        const row = Math.floor((x - v.x) * Math.cos(angle) + (y - v.y) * Math.sin(angle)) & 1;
        fields[i] = p.edge < 0.9 ? C.bank : tone(crop, row ? -1 : 0);
        used[i] = 3;
      }
  });

  // ------------------------------------------------------------ roads: a shortest way over cells of 3 pixels, a terrace at a time, cheaper where one already runs
  const CELL = 3, roads = [], paths = new Uint8Array(n);
  const free = (cx, cy) => {
    const x = cx * CELL + 1, y = cy * CELL + 1, i = at(x, y);
    if (x < 3 || y < 3 || x >= W - 3 || y >= H - 3 || level[i] < 0 || used[i] === 1) return false;
    const round = [-3, 0, 3].flatMap((j) => [-3, 0, 3].map((k) => level[at(x + k, y + j)]));
    return Math.max(...round) - Math.min(...round) <= 1;
  };
  const cellOf = (p) => nearestFreeCell(Math.round((p.x - 1) / CELL), Math.round((p.y - 1) / CELL), free, 20);
  const beach = { x: -1 };
  if (villages[0]) for (const i of floodFill(villages[0].i, W, n, (j) => level[j] >= 0).keys()) if (level[i] === 0 && toSea[i] > 9) { Object.assign(beach, { x: i % W, y: (i / W) | 0 }); break; }
  for (const [a, b] of [[villages[0], villages[1]], [villages[1] ?? villages[0], { x: summit.x, y: summit.y + 5 }], [villages[0], beach]]) {
    const from = a && b && b.x >= 0 && cellOf(a), to = from && cellOf(b);
    const cells = to && gridAStar(from, to, { free, budget: 60000, cost: (x, y) => (paths[at(x * CELL + 1, y * CELL + 1)] ? 1 : 2) });
    if (!cells || cells.length < 4) continue;
    const line = [];
    for (let k = 1; k < cells.length; k++) lineCells(cells[k - 1][0] * CELL + 1, cells[k - 1][1] * CELL + 1, cells[k][0] * CELL + 1, cells[k][1] * CELL + 1, (x, y) => { const last = line.at(-1); if (!last || last[0] !== x || last[1] !== y) line.push([x, y]); });
    for (const [x, y] of line) for (const i of [at(x, y), at(x + 1, y), at(x, y + 1), at(x + 1, y + 1)]) if (level[i] >= 0 && used[i] !== 1) { paths[i] = 1; used[i] = 4; }
    roads.push(line);
  }
  const lamps = roads.flatMap((line) => line.filter((_, k) => k % 34 === 17).map(([x, y], k) => ({ x: x + (k & 1 ? 4 : -3), y })))
    .filter((p) => level[at(p.x, p.y)] === level[at(p.x, p.y + 1)] && level[at(p.x, p.y)] >= 0 && !river[at(p.x, p.y)] && used[at(p.x, p.y)] !== 1);

  // ------------------------------------------------------------ trees: strewn evenly, then kept where the land and a slow noise want them
  const trees = [], palms = [], wild = new SeededRandom(SEED + 9);
  for (const [px, py] of poissonPoints(W, ROWS, 5.2, wild)) {
    const x = Math.round(px), y = Math.round(py), i = at(x, y), L = level[i], id = i, roll = (k) => indexRandom(id, SEED + k);
    if (x < 3 || x > W - 4 || y < 6 || L < 1 || used[i] || toRiver[i] < 7 || toSea[i] < 9 || level[at(x, y + 1)] !== L) continue;
    if (Math.hypot(x - summit.x, y - summit.y) < 9) continue;
    if ([3, 7, 11, 15].some((up) => [1, 2, 4].includes(used[at(x, y - up)])) && roll(2) < 0.85) continue; // few trees stand in front of a house or a road
    const wood = fractalNoise(x / 38, y / 38, SEED + 5, 3) > [0, 0.58, 0.56, 0.49, 0.47, 0.49, 0.62][L];
    if (roll(3) > (wood ? (L > 4 ? 0.6 : 0.95) : L > 2 && L < 5 ? 0.2 : 0.07)) continue;
    const cone = L >= 5 || (L >= 3 && roll(5) < 0.4), leaf = cone ? 'pine' : L <= 2 ? (roll(4) < 0.16 ? 'blossom' : 'meadow') : 'wood';
    trees.push({ x, y, phase: roll(8) * 6.3, size: 0.72 + roll(6) * 0.45, sprite: look.tree({ kind: cone ? 'cone' : 'round', leaf, size: 0.72 + roll(6) * 0.45, lean: Math.round(roll(7) * 2 - 1), id }) });
  }
  for (const [px, py] of poissonPoints(W, ROWS, 10, wild)) {
    const x = Math.round(px), y = Math.round(py), i = at(x, y);
    if (level[i] === 0 && toSea[i] > 6 && !used[i] && indexRandom(i, SEED + 13) < 0.35) palms.push({ x, y, phase: x, size: 0.6, sprite: look.palm({ id: i, lean: indexRandom(i, SEED + 14) < 0.5 ? -3 : 3 }) });
  }

  return { W, ROWS, n, at, height, shore, level, main, summit, toLand, toSea, toBeach, river, inRiver, toRiver, used, villages, houses, fields, paths, roads, lamps, trees, palms,
    grain: map((x, y) => latticeRandom(x, y, SEED)), wet: map((x, y) => fractalNoise(x / 70, y / 70, SEED + 3, 3)) };
}

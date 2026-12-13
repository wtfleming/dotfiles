/* scene.js: the island through a day. The ground is painted once. A frame is the ground, its moving water, everything
   standing on it, the weather, the light of the hour, and then whatever glows, in that order. */
KIT.stage({ w: 384, h: 216, duration: 24, pixels: true, seed: 'otter-point', scene: (SEED, g) => {
  const { clamp, smoothstep, wrap, indexRandom, latticeHash, fractalNoise, SeededRandom, replay, packRgb, mixPacked, ditheredBorder, bayerThreshold, shadeEllipse,
    ditherEllipse, blitSprite, lineCells, wallShade, scalePacked, waterTime, waterPixel, hourLight, hourTables, gradeFrame, cloudShadows, fogBanks, lightningFlash,
    flockStep, fleeVector, formationSlot, gaitTiming, strideRate, particleField, fall, hover, wrapAround } = KIT;
  const W = 384, H = 216, LIFT = 4, DAY = 24; // LIFT: how many pixels a terrace stands above the one below. DAY: seconds in a day
  const look = makeLook(SEED), land = makeLand(SEED, W, H, look), { C, SEA, RIVER, tone } = look, { at, level } = land;
  const liftAt = (x, y) => Math.max(0, level[at(x, y)]) * LIFT;

  // ------------------------------------------------------------ the ground, painted once from back to front: each pixel lifted by its terrace, with a wall under it where the land in front is lower
  const frame = { w: W, h: H, px: new Uint32Array(W * H), z: new Int16Array(W * H) }; // z: the row of the land each pixel belongs to
  const ground = new Uint32Array(W * H), groundZ = new Int16Array(W * H).fill(-1), from = new Int32Array(W * H).fill(-1), part = new Uint8Array(W * H);
  const GROUND = 0, WATER = 1, STREAM = 2, FALLS = 3; // what a pixel is: the last three move
  function colourAt(x, y) {
    const i = at(x, y), L = level[i], m = land.wet[i], n = land.grain[i], shaded = y > 0 && level[i - W] > L ? -1 : 0; // the foot of a wall
    if (land.paths[i]) return land.river[i] ? tone(C.plank, x & 1 ? 0 : -1) : tone(C.dirt, n < 0.15 ? -1 : shaded);
    if (land.fields[i]) return tone(land.fields[i], shaded);
    let c;
    if (L <= 0) c = ditheredBorder((9 - land.toSea[i] / 3) / 6, x, y, n) ? C.wetSand : C.sand;
    else if (L <= 2) c = ditheredBorder((0.47 - m) * 5, x, y, n) ? C.dry : C.lush;
    else if (L <= 4) c = ditheredBorder((m - 0.55) * 4, x, y, n) ? C.wood2 : C.wood1;
    else if (L === 5) c = ditheredBorder((0.45 - m) * 4, x, y, n) ? C.moor : C.heath;
    else c = ditheredBorder((fractalNoise(x / 14, y / 14, SEED + 21, 2) - 0.6) * 4, x, y, n) ? C.rock : C.moor;
    if (L >= 1 && L <= 2 && n > 0.988) return C.flowers[latticeHash(x, y, 4) & 3];
    return tone(c, shaded || (n < 0.1 ? -1 : n > 0.93 ? 1 : 0));
  }
  for (let y = 0; y < land.ROWS; y++)
    for (let x = 0; x < W; x++) {
      const i = y * W + x, L = level[i], top = y - liftAt(x, y), put = (sy, c, kind) => {
        if (sy < 0 || sy >= H) return;
        const s = sy * W + x;
        ground[s] = c; groundZ[s] = y; from[s] = i; part[s] = kind;
      };
      put(top, colourAt(x, y), L < 0 ? WATER : land.river[i] && !land.paths[i] ? STREAM : GROUND);
      const foot = y + 1 - (y + 1 < land.ROWS ? liftAt(x, y + 1) : 0), kind = L <= 3 ? 'earth' : 'stone';
      for (let sy = top + 1; sy < foot; sy++) {
        const down = sy - top;
        if (land.river[i]) put(sy, 0, FALLS);
        else if (land.paths[i]) put(sy, tone(C.stone, down & 1 ? -1 : 1), GROUND); // steps
        else put(sy, down === 1 ? tone(colourAt(x, y), -1) : scalePacked(C[kind], Math.min(1, wallShade(kind, x & 15, down & 15))), GROUND);
      }
    }
  const moving = [];
  for (let s = 0; s < W * H; s++) {
    if (!part[s]) continue;
    const i = from[s], bank = (k) => i - k * W >= 0 && level[i - k * W] > 0;
    moving.push({ s, i, x: i % W, y: (i / W) | 0, kind: part[s], beach: land.toBeach[i] <= land.toLand[i] + 4, bank: bank(1) ? 2 : bank(2) ? 1 : 0 });
  }
  const FALL = [SEA.FOAM, RIVER.LV[0], SEA.FOAM2, RIVER.LV[1], SEA.FOAM, RIVER.LV[2], SEA.FOAM2, RIVER.LV[0]];
  function paintGround(t) {
    const now = waterTime(t);
    frame.px.set(ground);
    frame.z.set(groundZ);
    for (const { s, i, x, y, kind, beach, bank } of moving)
      frame.px[s] = kind === WATER ? waterPixel(x, y, land.toLand[i] / 3, beach, bank, now, SEA)
        : kind === STREAM ? waterPixel(x, y, land.inRiver[i] / 3 + 1, false, 0, now, RIVER)
        : FALL[(((s / W) | 0) - Math.floor(t * 26) + x * 5) & 7];
  }

  // ------------------------------------------------------------ who lives here. Everything that changes is inside make(), so any frame can be asked for
  const cast = new SeededRandom(SEED + 5), WALK = gaitTiming('walk'), STRIDE = 2.2;
  const folk = land.roads.flatMap((line) => Array.from({ length: Math.min(4, 1 + Math.floor(line.length / 40)) }, () => ({ line, sprites: look.person(cast) })));
  const meadow = land.trees.concat([land.summit]).map((p) => ({ x: p.x, y: p.y + 6 })) // open grass, away from people
    .filter((p) => level[at(p.x, p.y)] >= 1 && land.main.has(at(p.x, p.y)) && !land.used[at(p.x, p.y)] && p.y < H - 10)
    .reduce((a, b) => { const far = (p) => Math.min(60, ...land.villages.map((v) => Math.hypot(v.x - p.x, v.y - p.y))) - level[at(p.x, p.y)] * 5; return a && far(a) >= far(b) ? a : b; }, null) ?? land.summit;
  const herd = Array.from({ length: 5 }, (_, k) => look.deer(cast, k === 4));
  const grass = (x, y) => { const i = at(x, y); return level[i] >= 1 && !land.river[i] && land.used[i] !== 1 && Math.abs(level[i] - level[at(meadow.x, meadow.y)]) <= 1; };
  const life = replay(1 / 20, () => {
    const random = new SeededRandom(SEED + 6);
    return {
      folk: folk.map(({ line }) => ({ along: random.range(0, line.length - 1), dir: random.sign(), wait: 0, pace: random.range(7, 11) })),
      deer: herd.map((_, k) => ({ x: meadow.x + random.range(-9, 9), y: meadow.y + random.range(-5, 5), vx: random.range(-1, 1), vy: 0, seed: k * 2, phase: 0, fear: 0, flip: false })),
      rain: particleField(170, W, H, random),
      flies: particleField(26, W, H, random).map((q, k) => { const t = land.trees[(k * 37) % Math.max(1, land.trees.length)] ?? land.summit; return { ...q, x: t.x + random.range(-8, 8), y: t.y - liftAt(t.x, t.y) + random.range(-4, 6) }; }),
    };
  }, (s, t, dt) => {
    s.folk.forEach((p, k) => {
      if ((p.wait -= dt) > 0) return;
      p.along += p.dir * p.pace * dt;
      const end = folk[k].line.length - 1;
      if (p.along <= 0 || p.along >= end) { p.along = clamp(p.along, 0, end); p.dir = -p.dir; p.wait = 1.5; }
    });
    const people = s.folk.map((p, k) => ({ x: folk[k].line[Math.round(p.along)][0], y: folk[k].line[Math.round(p.along)][1], r: 24 }));
    const next = flockStep(s.deer, dt, { cohesion: 0.12, alignment: 0.25, separation: { within: 8, push: 9 }, speed: [0, 16], wander: { t, rate: [0.31, 0.43], amount: [2.5, 2] } });
    s.deer = next.map((d, k) => {
      const [fx, fy] = fleeVector(d.x, d.y, people), old = s.deer[k], home = Math.hypot(meadow.x - d.x, meadow.y - d.y);
      d.fear = fx || fy ? 1 : Math.max(0, old.fear - dt);
      const calm = Math.hypot(d.vx, d.vy) / (d.fear ? 14 : 4); // no faster than a stroll unless frightened
      if (calm > 1) { d.vx /= calm; d.vy /= calm; }
      d.vx += (fx * 60 + (home > 16 ? (meadow.x - d.x) * 0.3 : 0)) * dt;
      d.vy += (fy * 60 + (home > 16 ? (meadow.y - d.y) * 0.3 : 0)) * dt;
      if (!grass(d.x, d.y)) Object.assign(d, { x: old.x, y: old.y, vx: -old.vx * 0.5, vy: -old.vy * 0.5 });
      d.phase = old.phase + Math.hypot(d.x - old.x, d.y - old.y) * strideRate(STRIDE, WALK.duty);
      if (Math.abs(d.vx) > 0.6) d.flip = d.vx < 0;
      return d;
    });
    s.rain = s.rain.map((q) => wrapAround(fall(q, dt, { speed: 260, wind: -70 }), W, H, 8));
    s.flies = s.flies.map((q) => hover(q, dt, { x: [0.9, 5], y: [1.3, 4] }));
  });

  // ------------------------------------------------------------ everything that stands on the ground
  const still = [...land.trees, ...land.palms].map((p) => ({ ...p, reach: 2.5 + 3.4 * p.size }));
  function paintThings(t, s, wind) {
    const stand = (sprite, x, y, options) => blitSprite(frame, sprite, x, y - liftAt(x, y), { z: Math.round(y), ...options });
    for (const p of still) shadeEllipse(frame, p.x + 2, p.y - liftAt(p.x, p.y), p.reach, p.reach * 0.45, 0.78);
    for (const h of land.houses) shadeEllipse(frame, h.x + 3, h.y - liftAt(h.x, h.y) + 1, h.sprite.w * 0.55, 2.4, 0.72);
    for (const p of still) stand(p.sprite, p.x, p.y, { sway: (up) => (up > 4 ? Math.sin(t * 2 + p.phase) * (up - 4) * 0.05 * wind : 0) });
    const top = land.summit;
    stand(look.greatTree, top.x, top.y, { sway: (up) => (up > 8 ? Math.sin(t * 1.4) * (up - 8) * 0.03 * wind : 0) });
    for (const h of land.houses) stand(h.sprite, h.x, h.y);
    for (const p of land.lamps) stand(look.post, p.x, p.y);
    s.folk.forEach((p, k) => {
      const [x, y] = folk[k].line[Math.round(p.along)], step = Math.floor(p.along / 1.6) & 3;
      stand(folk[k].sprites[p.wait > 0 ? 0 : [0, 1, 0, 2][step]], x, y, { flip: p.dir * (folk[k].line.at(-1)[0] - folk[k].line[0][0]) < 0 });
    });
    s.deer.forEach((d, k) => {
      const still = Math.hypot(d.vx, d.vy) < 1.8;
      stand(still ? herd[k].graze : herd[k].walk[Math.floor(wrap(d.phase / (Math.PI * 2), 1) * 8)], d.x, d.y, { flip: d.flip });
    });
  }
  function paintAir(t, wind, night) {
    for (const h of land.houses) // smoke: five puffs to a chimney, each the same puff come round again
      for (let k = 0; k < 5; k++) {
        const age = wrap(t * 0.32 + k / 5 + h.id * 0.37, 1), [fx, fy] = h.sprite.flue;
        ditherEllipse(frame, h.x + fx + age * 9 * wind + Math.sin(age * 5 + h.id), h.y - liftAt(h.x, h.y) + fy - age * 15, 0.9 + age * 2.4, 0.8 + age * 1.8, C.smoke, 0.7 * (1 - age));
      }
    if (night > 0.3) return;
    const u = wrap(t / DAY + 0.05, 1) * 2.2, lead = (v) => ({ x: -40 + v * (W + 80), y: 52 + Math.sin(v * 5) * 14 }); // gulls cross once a day, in a vee
    for (let k = 0; k < 7; k++) {
      const a = lead(u - k * 0.004), b = lead(u - k * 0.004 + 0.01), p = formationSlot('vee', a.x, a.y, Math.atan2(b.y - a.y, b.x - a.x), k - 1, k ? 7 : 0);
      shadeEllipse(frame, p.x + 14, p.y + 30, 2, 1, 0.72);
      blitSprite(frame, look.gull[Math.floor(t * 5 + k * 0.6) & 1], p.x, p.y);
    }
  }

  // ------------------------------------------------------------ a frame
  const image = new ImageData(new Uint8ClampedArray(frame.px.buffer), W, H), set = (x, y, c) => { if (x >= 0 && y >= 0 && x < W && y < H) frame.px[y * W + x] = c; };
  const lampsAt = [
    ...land.houses.flatMap((h) => h.sprite.windows.map(([i, j], k) => ({ x: h.x + i, y: h.y - liftAt(h.x, h.y) + j, z: h.y, r: 9, c: C.lit, on: indexRandom(h.id * 9 + k, SEED) * 0.5 }))),
    ...land.lamps.map((p) => ({ x: p.x, y: p.y - liftAt(p.x, p.y) - 4, z: p.y, r: 17, c: C.lamp, on: 0.2 })),
  ];
  return (t) => {
    const tod = wrap(0.32 + t / DAY, 1), light = hourLight(tod), near = (middle, half) => smoothstep(half, half * 0.5, Math.abs(wrap(tod - middle + 0.5, 1) - 0.5));
    const storm = near(0.98, 0.1), fog = near(0.2, 0.09), wind = 1 + storm * 2.5, s = life(t);
    paintGround(t);
    paintThings(t, s, wind);
    const lit = lampsAt.filter((l) => light.night > l.on && l.x >= 0 && l.x < W && l.y >= 0 && l.y < H && frame.z[l.y * W + l.x] <= l.z); // not behind a tree
    paintAir(t, wind, light.night);
    cloudShadows(frame, { x: t * 7, y: t * 2, seed: SEED + 31, cover: 0.3 + 0.6 * storm, strong: light.dusk < 0.5 });
    if (fog) fogBanks(frame, { x: t * 5, y: 0, density: fog * 0.55, seed: SEED + 33 });
    gradeFrame(frame, hourTables(light, storm), lit.map((l) => ({ x: l.x, y: l.y + 2, r: l.r, k: light.night * 0.9 })));
    for (const l of lit) set(l.x, l.y, l.c);
    if (light.night > 0.5 && !storm) for (const q of s.flies) if (Math.sin(q.p * 2.3) > 0) set(Math.round(q.x), Math.round(q.y), C.firefly);
    if (storm > 0.1) {
      for (const q of s.rain.slice(0, Math.round(170 * storm)))
        lineCells(q.x, q.y, q.x - 1.4, q.y + 5 * q.z, (x, y) => { if (x >= 0 && y >= 0 && x < W && y < H) frame.px[y * W + x] = mixPacked(frame.px[y * W + x], C.rain, 0.5); });
      const beat = Math.floor(t / 1.3); // a chance of lightning every 1.3 seconds
      if (storm > 0.6 && indexRandom(beat, SEED + 41) < 0.45) lightningFlash(frame, t - beat * 1.3 - 0.2);
    }
    g.putImageData(image, 0, 0);
  };
} });

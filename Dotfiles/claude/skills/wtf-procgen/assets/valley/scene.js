/* scene.js: a family of deer walking through a valley, for a day. The camera walks with them, so each layer slides past
   at its own depth. A frame is painted from the back: sky, hills, lake, the near ground, the deer, then the light. */
KIT.stage({ w: 1280, h: 720, duration: 24, seed: 'otter-point', scene: (SEED, g) => {
  const { clamp, lerp, smoothstep, wrap, indexRandom, SeededRandom, stampCache, replay, hexToRgb, rgba, mixColour, gradeColour, dayCycle, aerialPerspective, hillLine, scatterAlong,
    branchingTree, swayingChain, puffCloud, glowSprite, mirrorBelow, fogBands, lightRays, vignette, grain, drawParts, crossGenomes, flockStep, particleField, fall, wrapAround } = KIT;
  const W = 1280, H = 720, DAY = 24, PACE = 62, UNIT = 7.4, TAU = Math.PI * 2; // PACE: how far they walk in a second. UNIT: pixels to a unit of deer

  // ------------------------------------------------------------ the look. The seed picks a season, and one grade holds it together
  const SEASONS = [
    { grass: '#8dbb52', leaf: ['#8fc45a', '#a7cf63', '#f2b4cc'], hill: '#6f9a5c', bark: '#6b4c3a', bits: '#f7cfe0', grade: { warm: 0.02 } },
    { grass: '#76a848', leaf: ['#4f8f3f', '#5c9b45', '#6fa94a'], hill: '#557f55', bark: '#5c4130', bits: '#f4f0c0', grade: { sat: 1.05 } },
    { grass: '#bda04c', leaf: ['#d9822b', '#c8552e', '#e3ae3c'], hill: '#9a7a4c', bark: '#4f372b', bits: '#e0913a', grade: { warm: 0.1 } },
    { grass: '#dde6ec', leaf: ['#eef4f8', '#d5e2ea', '#f7fafc'], hill: '#9fb2bd', bark: '#4a4046', bits: '#ffffff', grade: { warm: -0.06, sat: 0.9 } },
  ];
  const cast = new SeededRandom(SEED + 1), season = cast.pick(SEASONS), colour = (s) => hexToRgb(gradeColour(s, season.grade));
  const GRASS = colour(season.grass), HILL = colour(season.hill), BARK = colour(season.bark), LEAF = season.leaf.map(colour), BITS = colour(season.bits), STONE = colour('#8d8f98');
  const SKY = { night: ['#0a0f2c', '#2a3560'], dawn: ['#5f78b4', '#f9bd92'], day: ['#4d9bd6', '#d3eaf2'], dusk: ['#3d3c7c', '#f58d5c'] };
  for (const k in SKY) SKY[k] = SKY[k].map((c) => gradeColour(c, season.grade));
  const lake = cast.chance(0.65);

  // ------------------------------------------------------------ the land: layers from far to near. depth is how solid the air leaves it, slide how fast it goes past
  const layer = (o) => { const at = (x) => hillLine(x, o, W, H); return { ...o, at }; };
  const LAYERS = [
    { depth: 0.16, slide: 0.04, freq: 2.2, base: 0.6, height: cast.range(0.24, 0.4), sharp: cast.range(0.5, 1), rough: 0.5, c: mixColour(HILL, [120, 130, 160], 0.6) },
    { depth: 0.34, slide: 0.1, freq: 2.6, base: 0.62, height: 0.2, sharp: 0.25, c: mixColour(HILL, [110, 125, 150], 0.3), every: 13, tall: 12 },
    { depth: 0.55, slide: 0.2, freq: 2.2, base: 0.66, height: 0.13, sharp: 0, c: HILL, every: 30, tall: 32 },
  ].map((o, i) => layer({ ...o, seed: SEED % 997 + i * 50 }));
  const near = layer({ freq: 1.5, seed: SEED % 997 + 400, base: 0.83, height: 0.085, rough: 0.28 }), groundAt = near.at;

  // ------------------------------------------------------------ who lives here. Everything that changes is inside make(), so any frame can be asked for
  const deer = makeDeer(), stag = deer.individual(cast), doe = deer.individual(cast);
  doe.g.antlers = false;
  const fawn = deer.individual(cast, crossGenomes(stag.g, doe.g, deer.KIND, cast), true);
  const herd = [[stag, 150], [doe, -40], [fawn, -172]]; // each with where it walks, ahead of the camera's middle
  const life = replay(1 / 30, () => {
    const random = new SeededRandom(SEED + 2);
    return {
      birds: Array.from({ length: 16 }, (_, i) => ({ x: W * 0.75 + random.range(-60, 60), y: H * 0.22 + random.range(-30, 30), vx: -40, vy: 0, seed: i, speed: random.range(0.9, 1.1) })),
      bits: particleField(46, W, H, random),
    };
  }, (s, t, dt) => {
    const about = { x: W * (0.5 + 0.36 * Math.sin(t * 0.21 + 1)), y: H * 0.2 };
    s.birds = flockStep(s.birds, dt, { cohesion: 0.5, alignment: 0.7, separation: { within: 34, push: 90 }, speed: [55, 95], band: { from: H * 0.08, to: H * 0.36, pull: 1.5 }, wander: { t, rate: [0.5, 0.8], amount: [20, 14] } });
    for (const b of s.birds) { b.vx += (about.x - b.x) * 0.35 * dt; b.vy += (about.y - b.y) * 0.2 * dt; }
    s.bits = s.bits.map((q) => wrapAround(fall(q, dt, { speed: season === SEASONS[3] ? 46 : 26, wind: -PACE * 0.9, sway: [1.6, 22] }), W, H, 20));
  });

  // ------------------------------------------------------------ painting. ink() is the only way a colour reaches the canvas: it puts the hour and the distance into it
  let day, t;
  const ink = (c, depth = 1, alpha = 1) => rgba(aerialPerspective(c, day, depth, 0.8), alpha);
  const dot = (x, y, r) => { g.moveTo(x + r, y); g.arc(x, y, r, 0, TAU); };
  const sunlit = () => mixColour([255, 244, 214], [255, 168, 96], 1 - clamp(day.sun.y * 2.2));

  function sky() {
    const gr = g.createLinearGradient(0, 0, 0, H * 0.66);
    gr.addColorStop(0, rgba(day.top));
    gr.addColorStop(1, rgba(day.horizon));
    g.fillStyle = gr;
    g.fillRect(0, 0, W, H);
    for (let i = 0; i < 130 && day.night > 0.2; i++) {
      g.fillStyle = rgba([235, 240, 255], day.night * (0.35 + 0.35 * Math.sin(t * 2 + i * 7)) * (0.4 + 0.6 * indexRandom(i, SEED + 3)));
      g.beginPath();
      dot(indexRandom(i, SEED + 1) * W, indexRandom(i, SEED + 2) * H * 0.55, 0.7 + indexRandom(i, SEED + 4) * 0.9);
      g.fill();
    }
    for (const [body, c, r] of [[day.sun, sunlit(), 30], [day.moon, [226, 232, 250], 21]]) {
      if (body.y < -0.2) continue;
      const x = W * (0.1 + body.x * 0.8), y = H * (0.6 - body.y * 0.48);
      g.globalAlpha = 0.55;
      g.drawImage(glowSprite(c.map(Math.round)), x - r * 6, y - r * 6, r * 12, r * 12);
      g.globalAlpha = 1;
      g.fillStyle = rgba(c);
      g.beginPath();
      dot(x, y, r);
      g.fill();
    }
    const white = mixColour(mixColour([255, 255, 255], day.horizon, 0.25), day.top, day.night * 0.8), shadow = mixColour(day.top, day.horizon, 0.6);
    for (let i = 0; i < 7; i++) {
      const s = 1.6 + indexRandom(i, SEED + 6) * 2.4, span = W + 360;
      puffCloud(g, wrap(indexRandom(i, SEED + 7) * span - t * (4 + s * 2), span) - 180, H * (0.07 + indexRandom(i, SEED + 8) * 0.27), s, i, { colour: white, shadow, alpha: 0.75 * (1 - day.night * 0.6) });
    }
  }

  function hills(camera) {
    LAYERS.forEach((L, k) => {
      const shift = camera * L.slide, land = new Path2D();
      for (let x = -8; x <= W + 8; x += 4) land.lineTo(x, L.at(x + shift));
      land.lineTo(W + 8, H);
      land.lineTo(-8, H);
      g.fillStyle = ink(L.c, L.depth);
      g.fill(land);
      if (L.every) {
        g.fillStyle = ink(L.c.map((v) => v * 0.78), L.depth);
        g.beginPath();
        for (const p of scatterAlong(shift - 60, shift + W + 60, L.every, SEED + k, { chance: 0.62, size: [0.6, 1.25] })) { // trees too far off to need branches
          const x = p.x - shift, y = L.at(p.x) + 2, h = L.tall * p.size;
          if (p.variant < 2) { g.moveTo(x, y - h); g.lineTo(x + h * 0.26, y); g.lineTo(x - h * 0.26, y); }
          else { dot(x, y - h * 0.5, h * 0.34); g.rect(x - h * 0.04, y - h * 0.3, h * 0.08, h * 0.3); }
        }
        g.fill();
      }
      fogBands(g, W, H, { band: [0.5 + k * 0.03, 0.62 + k * 0.03], colour: day.horizon, alpha: 0.2 + 0.3 * smoothstep(0.5, 0, day.sun.y) * (1 - day.night), t: t + k * 9 });
    });
  }

  function water() {
    const base = 0.665;
    g.fillStyle = ink(mixColour(day.top, [40, 80, 110], 0.35), 0.8);
    g.fillRect(0, H * base, W, H);
    mirrorBelow(g, W, H, { base, alpha: 0.62, ripple: 4, t });
    g.strokeStyle = rgba(day.horizon, 0.5);
    g.lineWidth = 1.2;
    g.beginPath();
    for (let i = 0; i < 46; i++) {
      const y = H * (base + 0.012 + indexRandom(i, SEED + 11) ** 1.5 * 0.17), x = wrap(indexRandom(i, SEED + 12) * W * 1.2 - t * PACE * 0.3 + Math.sin(t + i) * 5, W * 1.2) - W * 0.1, half = (8 + indexRandom(i, SEED + 13) * 30) * (0.6 + 0.4 * Math.sin(t * 1.3 + i * 2));
      g.moveTo(x - half, y);
      g.lineTo(x + half, y);
    }
    g.stroke();
  }

  // A tree's branches are grown once for each slot along the way. Its leaves are drawn dark, then base, then light, each a little nearer the sun.
  const grown = stampCache(60);
  function tree(p, x, y) {
    const { segments } = grown.get(p.i, () => branchingTree(0, 0, { levels: 5, spread: 0.46, decay: 0.72, length: 84 * p.size, width: 17 * p.size, lean: (indexRandom(p.i, SEED + 21) - 0.5) * 0.7, curl: 0.12 }, new SeededRandom(SEED + p.i * 31)));
    const sway = (h) => Math.sin(t * 1.1 + p.i) * h * 0.012, leaf = LEAF[p.variant % LEAF.length], boughs = segments.filter((s) => s.level < 4);
    g.save();
    g.translate(x, y);
    g.lineCap = 'round';
    g.strokeStyle = ink(BARK);
    for (const s of segments) {
      g.lineWidth = s.width;
      g.beginPath();
      g.moveTo(s.x0 + sway(-s.y0), s.y0);
      g.quadraticCurveTo(s.cx + sway(-s.cy), s.cy, s.x1 + sway(-s.y1), s.y1);
      g.stroke();
    }
    for (const [k, off, size] of [[-0.3, 0, 1], [0, -0.16, 0.88], [0.22, -0.4, 0.5]]) {
      g.fillStyle = ink(KIT.shade(leaf, k));
      g.beginPath();
      boughs.forEach(({ x1, y1, level }, i) => { const r = (19 + level * 4 + indexRandom(i, p.i) * 12) * p.size; dot(x1 + sway(-y1) * 1.6 + off * r * 0.7, y1 + off * r, r * size); });
      g.fill();
    }
    g.restore();
  }

  function nearGround(camera) {
    for (const p of scatterAlong(camera - 260, camera + W + 260, 360, SEED + 40, { chance: 0.75, size: [0.8, 1.3] })) tree(p, p.x - camera, groundAt(p.x) + 6);
    const land = new Path2D();
    for (let x = -8; x <= W + 8; x += 4) land.lineTo(x, groundAt(x + camera));
    land.lineTo(W + 8, H);
    land.lineTo(-8, H);
    const gr = g.createLinearGradient(0, H * 0.74, 0, H);
    gr.addColorStop(0, ink(KIT.shade(GRASS, 0.12)));
    gr.addColorStop(1, ink(KIT.shade(GRASS, -0.5)));
    g.fillStyle = gr;
    g.fill(land);
    for (const p of scatterAlong(camera - 40, camera + W + 40, 210, SEED + 50, { chance: 0.5 })) { // stones, half sunk
      const x = p.x - camera, y = groundAt(p.x) + 16 + p.variant * 16, r = 13 * p.size;
      for (const [k, dy, s] of [[-0.35, 2, 1], [0.05, 0, 0.92], [0.25, -2.5, 0.55]]) {
        g.fillStyle = ink(KIT.shade(STONE, k));
        g.beginPath();
        g.ellipse(x - (1 - s) * r * 0.5, y + dy, r * 1.5 * s, r * s, 0, Math.PI, TAU);
        g.fill();
      }
    }
  }

  /* Tufts of grass in a band below the ground's edge. from, to: how far below. slide: 1 is the ground itself. */
  function grassTufts(camera, { from, to, every, tall, slide = 1, salt, c, flowers }) {
    const shift = camera * slide;
    for (const p of scatterAlong(shift - 40, shift + W + 40, every, SEED, { chance: 0.8, salt, size: [0.6, 1.3] })) {
      const y = groundAt(slide === 1 ? p.x : p.x - shift + camera) + lerp(from, to, indexRandom(p.i, SEED + salt)), x = p.x - shift;
      g.fillStyle = ink(KIT.shade(c, (indexRandom(p.i, SEED + salt + 1) - 0.6) * 0.45));
      g.beginPath();
      for (let b = -2; b <= 2; b++) { // a blade is wide at the root and bends over toward its tip
        const long = tall * p.size * (1 - Math.abs(b) * 0.17), lean = b * 0.2 + (indexRandom(p.i * 5 + b, SEED + salt) - 0.5) * 0.3, half = tall * 0.035;
        const [[rx, ry], [mx, my], , [tx, ty]] = swayingChain(x + b * tall * 0.07, y, { segments: 3, length: long, sway: 0.24, speed: 1.6, lean }, t, p.x * 0.011);
        const over = (tx - rx) * 0.5; // how far the tip falls past the line of the blade
        g.moveTo(rx - half, ry);
        g.quadraticCurveTo(mx - half, my, tx + over, ty + Math.abs(over) * 0.4);
        g.quadraticCurveTo(mx + half, my, rx + half, ry);
        if (flowers && !b && p.variant === 0) flowers.push([tx + over, ty + Math.abs(over) * 0.4]);
      }
      g.fill();
    }
  }

  return (time) => {
    t = time;
    day = dayCycle(SKY, 0.27 + t / DAY);
    const camera = t * PACE, s = life(t);
    sky();
    hills(camera);
    if (lake) water();
    g.strokeStyle = ink([44, 46, 62], 0.75);
    g.lineWidth = 2;
    g.lineCap = 'round';
    g.beginPath();
    if (day.night < 0.8) s.birds.forEach((b, i) => { const flap = Math.sin(t * 9 + i * 1.7) * 4; g.moveTo(b.x - 7, b.y - flap); g.quadraticCurveTo(b.x - 2, b.y - 2, b.x, b.y); g.quadraticCurveTo(b.x + 2, b.y - 2, b.x + 7, b.y - flap); });
    g.stroke();
    nearGround(camera);
    grassTufts(camera, { from: 0, to: 8, every: 9, tall: 15, salt: 1, c: GRASS });
    for (const [animal, ahead] of herd) {
      const x = camera + W / 2 + ahead, y = groundAt(x), k = UNIT * animal.g.size, look = Math.sin(t * 0.5 + ahead) * 0.8;
      g.save();
      g.translate(x - camera, y);
      drawParts(g, deer.pose(animal, x / UNIT, (u) => (y - groundAt(x + u * UNIT)) / UNIT, look), k, deer.dress(animal, (c) => aerialPerspective(c, day, 1)));
      g.restore();
    }
    const flowers = [];
    grassTufts(camera, { from: 12, to: 92, every: 11, tall: 22, salt: 2, c: GRASS, flowers });
    g.fillStyle = ink(BITS);
    g.beginPath();
    for (const [x, y] of flowers) dot(x, y, 3);
    for (const q of s.bits) dot(q.x, q.y, 1 + q.z * 1.9);
    g.fill();
    grassTufts(camera, { from: 150, to: 176, every: 26, tall: 100, slide: 1.5, salt: 3, c: KIT.shade(GRASS, -0.55) }); // close to the camera, and dark
    const low = smoothstep(0.55, 0.05, day.sun.y) * smoothstep(-0.12, 0.1, day.sun.y);
    if (low > 0) lightRays(g, W, H, { count: 5, colour: sunlit(), alpha: 0.085 * low, seed: SEED, t });
    vignette(g, W, H, 0.34);
    grain(g, W, H, 0.045);
  };
} });

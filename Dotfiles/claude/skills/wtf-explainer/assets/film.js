/* film.js: plays a SCENE with blueprint.js as a pure function of t.

     const film = EXPLAINER.mount(host, SCENE);   // host: an element with a size
     window.DURATION = film.duration; window.seek = film.seek;

   Inside another film, pass { intro: false } to skip the opening title, and
   call film.seek(t - start). blueprint.js is vendored unchanged; everything
   this skill does differently is here. */
(function (root) {
  // Opens on the finished drawing under the title, since frame 0 is the thumbnail, then builds it up.
  const INTRO = 2.3, LEAD = 0.3, END = 1.5, FADE = 0.25;
  // Shared with check.mjs, which measures the drawing without rendering it.
  const RING_PAD = 3, LABEL = 11, CAPTION = { size: 52, line: 1.25, width: 0.92 };
  const clamp = (x) => Math.min(1, Math.max(0, x));

  /* The engine's spec for one frame shape: scene.tall overrides positions, and
     the fields only this skill reads are dropped. */
  function forFrame(scene, tall) {
    if (tall && !scene.tall) throw new Error('a portrait frame needs a "tall" layout in the scene');
    const { tall: over, font, blueprint, parts, lines = [], steps, ...rest } = scene;
    const pick = tall ? over : {};
    // A state change takes 0.45s and the engine stops 0.4s after the last step, so that step rests for the difference.
    const settle = (s, i) => (i === steps.length - 1 && s.hold < 0.05 ? { ...s, hold: 0.05 } : s);
    const merge = (list, by = {}) => list.map(({ source, ...x }) => ({ ...x, ...by[x.id] }));
    return {
      ...rest,
      size: pick.size || scene.size,
      colors: { ...scene.colors, grid: scene.colors.bg },
      parts: merge(parts, pick.parts), lines: merge(lines, pick.lines), steps: merge(steps).map(settle),
    };
  }

  /* Where the caption and the drawing go in a W×H frame. Portrait keeps both
     inside the band a phone app does not draw over (168 to 1330 of 1920). */
  function fit(W, H, size) {
    const tall = H > W, u = Math.min(W, H) / 1080;
    const top = (tall ? 180 : 56) * u, capH = (tall ? 220 : 150) * u, bottom = tall ? 1330 * u : H - 40 * u;
    const y0 = top + capH, scale = Math.min(W * 0.94 / size[0], (bottom - y0) / size[1]);
    const w = size[0] * scale, h = size[1] * scale;
    // Monospace is 0.6em a character.
    const cols = Math.floor(W * CAPTION.width / (CAPTION.size * u * 0.6)), rows = Math.floor(capH / (CAPTION.size * CAPTION.line * u));
    return { tall, u, top, capH, cols, rows, scale, w, h, x: (W - w) / 2, y: y0 + (bottom - y0 - h) / 2 };
  }

  /* A drafting sheet's grid and border, over the whole frame. Whole pixels, so every line of the grid
     is equally sharp. */
  function paper({ u, scale, x, y }, { bg, ink }) {
    const grid = document.createElement('div'), border = document.createElement('div');
    const cell = Math.round(16 * scale), line = Math.max(1, Math.round(1.5 * u)), tone = `color-mix(in srgb, ${ink} 13%, ${bg})`;
    Object.assign(grid.style, {
      position: 'absolute', inset: 0, backgroundColor: bg,
      backgroundImage: `linear-gradient(${tone} ${line}px, transparent 0), linear-gradient(90deg, ${tone} ${line}px, transparent 0)`,
      backgroundSize: `${cell}px ${cell}px`, backgroundPosition: `${Math.round(x)}px ${Math.round(y)}px`,
    });
    Object.assign(border.style, { position: 'absolute', inset: Math.round(16 * u) + 'px', border: `${Math.max(1, Math.round(3 * u))}px solid ${ink}` });
    return [grid, border];
  }

  const toEngine = (t) => t - INTRO + LEAD;
  const toFilm = (t) => t + INTRO - LEAD;

  function mount(host, scene, { intro = true } = {}) {
    const W = host.clientWidth, H = host.clientHeight;
    if (!W || !H) throw new Error('the explainer\'s element has no size; mount it while it is on the page, and hide it with opacity or visibility');
    const spec = forFrame(scene, H > W);
    const box = fit(W, H, spec.size), font = scene.font || 'ui-monospace, Menlo, Consolas, monospace';
    const cap = document.createElement('div'), sheet = document.createElement('div');
    if (scene.blueprint) host.append(...paper(box, scene.colors));
    host.append(cap, sheet);
    Object.assign(cap.style, {
      position: 'absolute', left: `${50 * (1 - CAPTION.width)}%`, width: `${100 * CAPTION.width}%`, top: box.top + 'px', height: box.capH + 'px',
      fontFamily: font, fontSize: CAPTION.size * box.u + 'px', fontWeight: 600, lineHeight: CAPTION.line, color: scene.colors.ink, textAlign: 'center', textWrap: 'balance', overflowWrap: 'anywhere',
    });
    Object.assign(sheet.style, { position: 'absolute', left: box.x + 'px', top: box.y + 'px', width: box.w + 'px' });

    const ctl = root.BLUEPRINT.mount(sheet, spec, { play: 'still', controls: false, font: false });
    // The engine falls back quietly on a bad colour or an unknown id, and the film would ship with it.
    const wrong = [...ctl.layout.errors, ...ctl.layout.warnings];
    if (wrong.length) throw new Error('scene: ' + wrong[0]);

    // Keep the drawing and drop the patent sheet around it: border, header and caption band.
    const wrap = sheet.firstChild, svg = wrap.querySelector('.bp-svg'), [w, h] = spec.size;
    svg.setAttribute('viewBox', `16 44 ${w} ${h}`);
    for (const el of svg.children) if (el.tagName !== 'defs' && el.dataset.k !== 'cam') el.style.display = 'none';
    svg.style.setProperty('--bp-font', font);
    svg.style.borderRadius = 0;
    if (scene.blueprint) svg.style.background = 'none';
    // Bigger type in the width check.mjs assumes: the letter-spacing it replaces took up the difference.
    const css = document.createElement('style');
    css.textContent = `.bp-svg .bp-tx{font-size:${LABEL}px;letter-spacing:0}.bp-svg .bp-note{font-size:10.3px;letter-spacing:0}`;
    host.append(css);
    // The engine's ring sits 7 units out, where it strikes through a note or a label beside the part.
    for (const r of svg.querySelectorAll('.bp-glow')) {
      const by = 7 - RING_PAD;
      for (const [k, d] of [['x', by], ['y', by], ['width', -2 * by], ['height', -2 * by]]) r.setAttribute(k, Number(r.getAttribute(k)) + d);
    }

    const { steps, total } = ctl.timeline;
    const skip = intro ? 0 : toFilm(0);
    function seek(time) {
      const t = time + skip, opening = intro && t < INTRO, et = toEngine(t);
      ctl.seek(opening ? total : Math.min(et, total));
      // Repainted whole: when Chromium redraws only what moved, the antialiasing it leaves depends on the frame before.
      wrap.remove();
      sheet.append(wrap);
      sheet.style.opacity = opening ? clamp((INTRO - t) / FADE) : 1;
      const now = steps.findLast((s) => s.a <= et);
      cap.textContent = opening ? scene.title : now ? now.say : '';
      cap.style.opacity = opening ? clamp((INTRO - t) / FADE) : now ? clamp((et - now.a) / FADE) : 0;
    }
    return { seek, duration: toFilm(total) + END - skip };
  }

  const api = { END, RING_PAD, LABEL, mount, forFrame, fit, toFilm };
  if (typeof module === 'object' && module.exports) module.exports = api;
  else root.EXPLAINER = api;
})(globalThis);

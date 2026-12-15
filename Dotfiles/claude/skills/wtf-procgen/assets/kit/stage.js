/* stage.js: the page round a scene. stage() reads the seed from ?seed=, makes the canvas, sets the window.DURATION, window.SEED_WORDS and
   window.seek(t) that render.mjs and check.mjs drive, and, opened by hand, plays the scene with a few controls.

   KIT.stage({ w, h, duration, seed, pixels, scene })
     w, h      the scene's size in its own units: art pixels for pixel art (384 x 216), about 1280 x 720 for smooth drawing
     duration  how long a film of it runs, in seconds. The page opened by hand plays on past it.
     seed      the words used when the address gives none
     pixels    true for pixel art: the canvas is w x h and is shown enlarged, with hard edges
     scene     (SEED, g) => paint. It builds the world once. paint(t) draws the moment t, for any t from 0 up. */
(() => {
const KIT = globalThis.KIT;
KIT.stage = ({ w, h, duration, seed = 'otter-point', pixels = false, scene }) => {
  const words = new URLSearchParams(location.search).get('seed') || seed, driven = navigator.webdriver;
  const canvas = KIT.makeCanvas(w, h), g = canvas.getContext('2d');
  document.body.prepend(canvas);
  document.head.append(Object.assign(document.createElement('style'), { textContent: `
    html, body { margin: 0; height: 100%; background: #10141c; overflow: hidden; }
    body { display: grid; grid-template: 1fr auto / minmax(0, 1fr); place-items: center; font: 14px system-ui, sans-serif; color: #dfe5ee; }
    canvas { display: block; ${pixels ? 'image-rendering: pixelated;' : ''} }
    form { display: flex; flex-wrap: wrap; justify-content: center; gap: 12px; align-items: center; padding: 10px; }
    input, button { font: inherit; }
    @media (pointer: coarse) { input, button { min-height: 44px; font-size: 16px; } }` }));
  const paint = scene(KIT.seedOf(words), g);

  let now = 0;
  const draw = () => {
    g.setTransform(canvas.width / w, 0, 0, canvas.height / h, 0, 0);
    paint(now);
  };
  /* Played live, a smooth scene is drawn with fewer pixels on a device that cannot keep up: after two seconds in a row
     under 27 frames a second, and more again after five over 48. A level that was too slow once is not tried again, so the
     picture does not keep changing. Level n draws 1.5^n times fewer, never under one per CSS pixel. */
  let wide = innerWidth, level = 0, best = 0, raised = false, seen = -Infinity, from = 0, frames = 0, slow = 0, fast = 0;
  const sharpness = () => Math.max(Math.min(1, devicePixelRatio), devicePixelRatio / 1.5 ** (level / 2));
  const keepPace = (at) => {
    if (at - seen > 5000) { from = at + 1000; frames = slow = fast = 0; }   // just opened, paused, or back from another tab
    seen = at;
    if (at < from) return;
    frames++;
    if (at - from < 1000) return;
    const rate = (frames * 1000) / (at - from);
    from = at; frames = 0;
    slow = rate < 27 ? slow + 1 : 0;
    fast = rate > 48 ? fast + 1 : 0;
    if (slow >= 2 && sharpness() > 1) {
      level += rate < 14 ? 3 : 1;
      if (raised) best = level;
      raised = false;
    } else if (fast >= 5 && level > best) { level--; raised = true; }
    else return;
    slow = fast = 0;
    from = at + 1000;
    fit();
  };
  const fit = () => {
    // A new width is a new amount of work, so start again. Not a new height: a phone's address bar changes that all the time.
    if (innerWidth !== wide) { wide = innerWidth; level = best = 0; raised = false; seen = -Infinity; }
    const room = innerHeight - (driven ? 0 : document.querySelector('form').offsetHeight), dpr = pixels ? devicePixelRatio : sharpness();
    let k = Math.min(innerWidth / w, room / h);
    if (pixels && k * dpr >= 1) k = Math.floor(k * dpr) / dpr; // whole multiples, so every art pixel is the same size
    Object.assign(canvas.style, { width: w * k + 'px', height: h * k + 'px' });
    if (!pixels) Object.assign(canvas, { width: Math.max(1, Math.round(w * k * dpr)), height: Math.max(1, Math.round(h * k * dpr)) }); // a hidden page has no room, and drawing a 0-wide canvas throws
    draw();
  };
  window.DURATION = duration;
  window.SEED_WORDS = words;
  window.seek = (t) => { now = t; draw(); };
  addEventListener('resize', fit);
  if (driven) return fit();

  document.body.insertAdjacentHTML('beforeend', `<form>
    <label>Seed <input name="seed" size="16"></label> <button>Build</button>
    <button type="button" name="other">Another</button>
    <button type="button" name="play">Pause</button>
    <input type="range" name="at" min="0" max="${duration}" step="0.05" aria-label="Time"></form>`);
  const f = document.forms[0], go = (s) => (location.search = '?seed=' + encodeURIComponent(s));
  f.seed.value = words;
  f.onsubmit = (e) => { e.preventDefault(); go(f.seed.value); };
  f.other.onclick = () => go('seed-' + KIT.hashString(words) % 100000);
  let playing = true, last = performance.now();
  f.play.onclick = () => { playing = !playing; f.play.textContent = playing ? 'Pause' : 'Play'; };
  f.at.oninput = () => window.seek(+f.at.value);
  fit();
  (function loop(at) {
    if (playing) {
      if (!pixels) keepPace(at);
      window.seek(now + Math.min(0.1, Math.max(0, at - last) / 1000));
      if (now > +f.at.max) f.at.max = +f.at.max + duration; // it plays on past the film
      f.at.value = now;
    }
    last = at;
    requestAnimationFrame(loop);
  })(last);
};
})();

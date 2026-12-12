window.SCENE = {
  "title": "How a demo video is rendered",
  "colors": { "bg": "#ffffff", "ink": "#111111", "muted": "#666666", "accent": "#1f5fbf", "ok": "#1a7f4b", "fail": "#b42318" },
  "size": [640, 280],
  "parts": [
    { "id": "film", "kind": "book", "at": [70, 140], "size": [84, 60], "lines": 8, "label": "index.html", "source": "wtf-demo-video/assets/index.html" },
    { "id": "b1", "kind": "screen", "at": [320, 105], "size": [72, 48], "source": "render.mjs: browsers" },
    { "id": "b2", "kind": "screen", "at": [320, 35], "size": [72, 48], "source": "render.mjs: browsers" },
    { "id": "b3", "kind": "screen", "at": [320, 175], "size": [72, 48], "source": "render.mjs: browsers" },
    { "id": "b4", "kind": "screen", "at": [320, 245], "size": [72, 48], "source": "render.mjs: browsers" },
    { "id": "enc", "kind": "press", "at": [565, 140], "size": [64, 84], "label": "ffmpeg", "source": "render.mjs: spawn('ffmpeg')" }
  ],
  "lines": [
    { "id": "i1", "from": "film.e-8", "to": "b1.w" },
    { "id": "i2", "from": "film.e-24", "to": "b2.w" },
    { "id": "i3", "from": "film.e+8", "to": "b3.w" },
    { "id": "i4", "from": "film.e+24", "to": "b4.w" },
    { "id": "o1", "from": "b1.e", "to": "enc.w" },
    { "id": "o2", "from": "b2.e", "to": "enc.w" },
    { "id": "o3", "from": "b3.e", "to": "enc.w" },
    { "id": "o4", "from": "b4.e", "to": "enc.w" }
  ],
  "steps": [
    { "say": "A film is a page that can paint any moment you ask for.", "draw": ["film"] },
    { "say": "One browser paints it a frame at a time: 79 seconds for a 15-second film.",
      "source": "render.mjs --workers 1, 900 frames at 1080p: 79.1s",
      "draw": ["i1", "b1", "o1", "enc"],
      "run": [
        { "on": "i1", "item": "chip", "text": "0", "dur": 0.6 },
        { "on": "o1", "item": "chip", "text": "0", "dur": 0.6 },
        { "on": "i1", "item": "chip", "text": "1", "dur": 0.6 },
        { "on": "o1", "item": "chip", "text": "1", "dur": 0.6 }
      ] },
    { "say": "But no frame needs the one before it, so open more browsers.",
      "draw": ["i2", "b2", "o2", "i3", "b3", "o3", "i4", "b4", "o4"] },
    { "say": "Four of them finish the same film in 24 seconds.",
      "source": "render.mjs --workers 4, same film and machine: 23.7s",
      "run": [
        { "on": "i1", "item": "chip", "text": "2", "dur": 0.7 },
        { "on": "i2", "item": "chip", "text": "3", "dur": 0.7, "with": true },
        { "on": "i3", "item": "chip", "text": "4", "dur": 0.7, "with": true },
        { "on": "i4", "item": "chip", "text": "5", "dur": 0.7, "with": true },
        { "on": "o1", "item": "chip", "text": "2", "dur": 0.7, "at": 0.8 },
        { "on": "o2", "item": "chip", "text": "3", "dur": 0.7, "at": 1.1 },
        { "on": "o3", "item": "chip", "text": "4", "dur": 0.7, "at": 1.4 },
        { "on": "o4", "item": "chip", "text": "5", "dur": 0.7, "at": 1.7 }
      ],
      "then": { "ok": ["enc"], "glow": ["enc"] } }
  ],
  "tall": {
    "size": [300, 280],
    "parts": {
      "film": { "at": [150, 38], "size": [72, 52], "labelAt": "e" },
      "b1": { "at": [114, 134], "size": [56, 40] },
      "b2": { "at": [40, 134], "size": [56, 40] },
      "b3": { "at": [188, 134], "size": [56, 40] },
      "b4": { "at": [262, 134], "size": [56, 40] },
      "enc": { "at": [150, 234], "size": [56, 72], "labelAt": "e" }
    },
    "lines": {
      "i1": { "from": "film.s-10", "to": "b1.n" }, "i2": { "from": "film.s-30", "to": "b2.n" },
      "i3": { "from": "film.s+10", "to": "b3.n" }, "i4": { "from": "film.s+30", "to": "b4.n" },
      "o1": { "from": "b1.s", "to": "enc.n" }, "o2": { "from": "b2.s", "to": "enc.n" },
      "o3": { "from": "b3.s", "to": "enc.n" }, "o4": { "from": "b4.s", "to": "enc.n" }
    }
  }
};

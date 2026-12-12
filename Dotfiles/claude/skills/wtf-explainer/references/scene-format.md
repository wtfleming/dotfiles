# The scene format

`scene.js` is `window.SCENE = { … };` with strict JSON inside: quoted keys, no
comments, no trailing commas, no expressions. `check.mjs` parses it and never runs it.

```json
{
  "title": "How a cache works",
  "colors": { "bg": "#ffffff", "ink": "#111111", "muted": "#666666", "accent": "#1f5fbf", "ok": "#1a7f4b", "fail": "#b42318" },
  "font": "'IBM Plex Mono', monospace",
  "size": [640, 280],
  "parts": [], "lines": [], "steps": [],
  "tall": { "size": [300, 280], "parts": {}, "lines": {} }
}
```

- `title`: required. Shown over the finished drawing for the first 2 seconds. Five words or so.
- `colors`: all six, as `#rrggbb`. `ink`, `muted` and `accent` need a contrast of 4.5 on `bg`.
  `ok` and `fail` need 3 when a badge or a run uses them, and 4.5 for a chip.
- `font`: optional. Quote a name with a digit in it. A web font also needs its `@font-face` in `index.html`, from a local file. The
  lint's widths assume monospace; a wider face can spill without it noticing.
- `blueprint`: optional. `true` draws a drafting sheet's grid and border over the whole frame, in `ink`
  on `bg`. For the classic look use `bg` `#173f73`, `ink` `#eef4fb`, `muted` `#b4cae4`, `accent`
  `#ffcf4a`, `ok` `#7fe0a8` and `fail` `#ff9d8f`.
- `size`: the drawing area in units, (0, 0) at its top left. Smaller makes everything in it bigger.
  640×280 fills a 16:9 frame, and 300×280 fills the part of a 9:16 frame that phone apps leave clear.
- `tall`: what changes in portrait, by id: usually `at`, `size` and `labelAt` for parts, `from` and
  `to` for lines. Steps are shared.

Ids are letters, digits, `_` and `-`. Parts and lines share one namespace.

## Parts

```json
{ "id": "drawer", "kind": "drawer", "at": [300, 88], "size": [84, 38], "label": "cache",
  "labelAt": "n", "slots": 3, "fill": 0, "source": "src/cache.ts:14" }
```

- `at`: the centre. Give parts that talk to each other the same x or y, so lines run straight, and
  leave 40 units between parts and 24 at the edges.
- `label`: about 14 characters a line, `\n` for a second line.
- `labelAt`: `in` (default for `box`, `screen`), `s` (below, default for most), `n`, `e`, `w`, `top`
  (default for `zone`).
- `source`: where you read that this part exists. Only `zone`, `label` and `dot` may leave it out,
  and only when their label has no number in it.
- `muted`, and `hatch` on a `box`: a quieter label, and a solid fill.
- A state key from the table sets how the part starts.

| kind | default size | state keys | good for |
|---|---|---|---|
| `box` | 96×56 | | a service, a worker, anything with a name inside |
| `screen` | 100×74 | | a browser, an app, a user |
| `cabinet` | 80×96 | (`rows`) | a database, storage, an archive |
| `drum` | 72×86 | | a database, a big store |
| `drawer` | 76×36 | `fill` 0…slots, (`slots`) | a cache, a small buffer |
| `stack` | 56×72 | `count` 0…max, (`max`) | a stack, undo history |
| `queue` | 130×30 | `count` 0…slots, (`slots`) | a queue, an inbox |
| `tank` | 56×78 | `level` 0…1 | a token bucket, memory, a budget |
| `book` | 74×54 | `lines` 0…max, (`max`) | a file, a log, a ledger |
| `wheel`, `gear` | 50×50 | spins | slow work, a process running |
| `clock` | 46×46 | spins | a timer, a timeout, a TTL |
| `gauge` | 56×56 | `value` 0…1 | load, an error rate |
| `lamp` | 30×42 | `on` 0/1, lights | a status |
| `bell` | 40×42 | rings | an alert |
| `valve` | 30×30 | `open` 0/1 | a circuit breaker, a feature flag |
| `gate` | 76×44 | `open` 0/1 | an auth check, a rate limit |
| `lock` | 32×40 | `open` 0/1 | a mutex, encryption |
| `key` | 38×16 | | a secret, credentials |
| `switch` | 48×48 | `to` index, (`outs` angles) | a router, a load balancer |
| `sieve` | 62×36 | | a filter, validation |
| `press` | 58×82 | `down` 0…1 | compile, compress, transform |
| `hopper` | 58×46 | | an intake, batching |
| `letter` | 36×24 | | a message, an event |
| `tower` | 40×84 | `on`, lights | a publisher, a network |
| `zone` | 220×150 | | a boundary: a server, a process. Drawn behind; leave 30 units round its contents |
| `label` | 80×14 | | free text, in its `label` |
| `dot` | 8×8 | | where a line branches |

Any part takes `text` in a step's `set`, which replaces its label. A part's own starting text is
always `label`.

## Lines

```json
{ "id": "a1", "from": "app.e", "to": "store.w", "kind": "track", "label": "HTTPS", "arrow": true }
```

- `from`, `to`: `id.side` with `n e s w ne nw se sw`, or `id` for the centre. `store.w-12` is 12
  units above the middle of that side, `bus.n+30` is 30 to the right.
- Lines turn at right angles. `bend` is `hv`, `vh`, `h`, `v` or `straight`; `via: [[x, y]]` routes by hand.
- `kind`: `track` (default), `pipe`, `belt`, `wire` (dashed, for control or "talks to"), `dim` (a
  measured span; put the measure in `label`, and where it came from in the line's `source`). `heavy` makes a track thick. `arrow` is `true` or `"both"`.

## Steps

Order within a step: draw and erase, then everything else together, then `then`, then a rest.

```json
{ "say": "A request checks the drawer first. The first time, it is empty.",
  "draw": ["up", "drawer"],
  "run": [
    { "on": "a1", "item": "chip", "text": "#42", "dur": 0.8 },
    { "on": "up", "item": "chip", "text": "#42", "dur": 0.6, "arrive": { "fail": ["drawer"] } }
  ],
  "note": { "at": "drawer.e", "text": "2 ms" },
  "then": { "set": { "drawer": { "fill": 1 } } },
  "source": "docs/latency.md, p50 for a hit" }
```

- `say`: the caption, a plain string. `source`: required when the caption, a note or a `text` in `set` has a number
  in it. The text on a chip is an example value and needs none.
- `draw`, `erase`: part and line ids. Every id needs a `draw`; the lint
  fails without one, since the part would sit there from the start. Draw a background in step one.
- `run`: things travelling along lines, one after another. `with: true` starts with the one before;
  `at: 1.5` starts that long into the step. `item` is `ball` (default), `chip` (needs `text`, under 14
  characters), `packet`, `bit`, `letter` or `key`. `back: true` goes the other way, `span: [0, 0.5]`
  stops halfway, `stay: true` stays there until the step ends, `count` and `gap` send several, `color`
  is `accent`, `ok`, `fail` or `ink`. A run `from` and `to` two ports needs no line.
- `arrive`, `then`: the effects below, when that run lands or when all of them have.
- Effects: `set` (state, over half a second), `glow` (a dashed ring), `ok` and `fail` (a badge),
  `spin`, `ring`, `light`, `note`.
- `note`: `{ at, text, dx, dy, anchor, keep }`. For a number or two words. It leaves with its step
  unless `keep` is set or the step is the last.
- `hold`: seconds to rest. Leave it out and the caption stays up long enough to read.

A first step that draws everything leaves nothing to build up. Three to six steps is usual; past ten,
split the subject.

Adapted from `references/craft.md` in Blueprint by Ajay Chauhan (MIT, see `../LICENSE`).

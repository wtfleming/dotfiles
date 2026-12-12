#!/usr/bin/env node
/* check.mjs: lint a scene without a browser, in both of its layouts.
 *
 *   node check.mjs [scene.js]
 *
 * Reports unknown ids and bad steps; parts that overlap; lines through a part or
 * through text; text off the sheet, under a highlight ring or a badge, or on a
 * zone's border; text too small where the film is watched; captions too long or up
 * too briefly; colours too close to the background; and parts and numbers with no
 * "source". It checks that a source is there, not that it says what the scene says.
 *
 * Text widths are estimates for a monospace font, so still look at the frames. The
 * last line printed is render.mjs --at with the middle and end of every step.
 *
 * Exits 0 when clean, 1 with findings, 2 when the scene could not be read.
 *
 * Adapted from scripts/check.mjs in Blueprint by Ajay Chauhan (MIT, see ../LICENSE).
 */
import { readFileSync } from 'node:fs';
import { createRequire } from 'node:module';

const require = createRequire(import.meta.url);
const BP = require('../assets/blueprint.js');
const { END, RING_PAD, LABEL, forFrame, fit, toFilm } = require('../assets/film.js');

const file = process.argv[2] || 'scene.js';
let scene;
try {
  // Parsed as JSON and never run: a scene can be drafted from a page or a ticket someone else wrote.
  const text = readFileSync(file, 'utf8'), start = /^\s*window\.SCENE\s*=/;
  if (!start.test(text)) throw new Error('it does not start with "window.SCENE ="');
  scene = JSON.parse(text.replace(start, '').replace(/;\s*$/, ''));
  forFrame(scene, false);
  // The engine has a default size and film.js does not.
  const sized = (s) => Array.isArray(s) && s.length === 2 && s.every((n) => Number.isFinite(n) && n > 0);
  if (!sized(scene.size) || (scene.tall?.size && !sized(scene.tall.size))) throw new Error('"size" must be two positive numbers');
} catch (e) {
  console.error(`cannot read ${file}: ${e.message}\nIt must be  window.SCENE = { … };  with strict JSON inside, and "colors", "size", "parts" and "steps".`);
  process.exit(2);
}

const CH = 6.6;       // label character width, in drawing units
const RING = RING_PAD + 0.8;  // a highlight ring's outer edge, half its stroke included
const MIN_PX = 11;    // smallest label where the film is watched
const WATCHED = { wide: [1280, 720, 830, 'a README column'], tall: [1080, 1920, 390, 'a phone'] };
const box = (x, y, w, h) => ({ x, y, w, h });
const hit = (a, b, pad = 0) => a.x < b.x + b.w - pad && b.x < a.x + a.w - pad && a.y < b.y + b.h - pad && b.y < a.y + a.h - pad;
const inset = (b, d) => box(b.x + d, b.y + d, b.w - 2 * d, b.h - 2 * d);
function segHitsBox(p, q, b) {
  // Liang–Barsky clip of segment pq against box b
  let t0 = 0, t1 = 1; const dx = q[0] - p[0], dy = q[1] - p[1];
  const P = [-dx, dx, -dy, dy], Q = [p[0] - b.x, b.x + b.w - p[0], p[1] - b.y, b.y + b.h - p[1]];
  for (let i = 0; i < 4; i++) {
    if (P[i] === 0) { if (Q[i] < 0) return false; continue; }
    const r = Q[i] / P[i];
    if (P[i] < 0) { if (r > t1) return false; if (r > t0) t0 = r; } else { if (r < t0) return false; if (r < t1) t1 = r; }
  }
  return t1 - t0 > 1e-6;
}

// Same grammar as PORT_RE in runtime/blueprint.js: an id (letters, digits, _ and -), an
// optional side, an optional signed offset. Ids may contain "-", so never split on it.
const PORT_RE = /^([A-Za-z0-9_-]+)(?:\.(n|s|e|w|c|ne|nw|se|sw))?(?:([+-]\d+(?:\.\d+)?))?$/;
const endId = r => { if (Array.isArray(r)) return null; const m = PORT_RE.exec(String(r)); return m ? m[1] : null; };

// Every note and swapped-in label in a step, at any depth: they also hang off "then" and a run's "arrive".
const shownTexts = (o) => Object.entries(o).flatMap(([k, v]) => (k === 'note' ? [v].flat().map((n) => n?.text) : k === 'set' ? Object.values(v ?? {}).map((x) => x?.text) : v && typeof v === 'object' ? shownTexts(v) : []));

// How many rows of at most `cols` characters a caption wraps to. A word longer than a row breaks.
const rowsOf = (text, cols) => {
  let rows = 1, used = 0;
  for (const w of String(text).split(/\s+/)) {
    const wide = BP.cols(w);
    if (used && used + 1 + wide > cols) { rows++; used = 0; }
    used += (used ? 1 : 0) + wide;
    while (used > cols) { rows++; used -= cols; }
  }
  return rows;
};

// Is colour k used by a badge or a run, at any depth of the steps?
const uses = (o, k) => Object.entries(o).some(([n, v]) => (n === k && v?.length) || (n === 'color' && v === k) || (v && typeof v === 'object' && uses(v, k)));
const sourced = (x) => String(x.source ?? '').trim() !== '';
// A numeral like (2) refers to a part, so it is not a claim.
const hasNumber = (...texts) => /\d/.test(texts.join(' ').replace(/\(\d+\)/g, ''));
const ITEMS = ['ball', 'chip', 'packet', 'bit', 'letter', 'key'], RUN_COLORS = ['accent', 'ok', 'fail', 'ink'];
const UNIT = ['level', 'value', 'on', 'open', 'down'];   // state that runs from 0 to 1

let failed = 0;
const chips = scene.steps.flatMap((s) => [s.run ?? []].flat()).filter((r) => r?.item === 'chip').map((r) => r.color);
// Notes are written in the accent colour, and the text on a moving chip is the background showing through it.
const light = (hex) => [1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16) / 255).map((c) => (c <= 0.04045 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4)).reduce((n, c, i) => n + c * [0.2126, 0.7152, 0.0722][i], 0);
for (const k of ['bg', 'ink', 'muted', 'accent', 'ok', 'fail']) {
  const c = scene.colors[k];
  if (!/^#[0-9a-f]{6}$/i.test(c)) { console.log(`colors.${k} must be #rrggbb, got ${c}`); failed++; }
  else if (/^#[0-9a-f]{6}$/i.test(scene.colors.bg)) {
    const need = ['ink', 'muted', 'accent'].includes(k) || chips.includes(k) ? 4.5 : uses(scene.steps, k) ? 3 : 0;
    const [hi, lo] = [light(c), light(scene.colors.bg)].sort((a, b) => b - a), ratio = (hi + 0.05) / (lo + 0.05);
    if (ratio < need) { console.log(`colors.${k} on bg has a contrast of ${ratio.toFixed(1)}; ${need === 3 ? 'a badge or a run' : 'text'} in it needs ${need}`); failed++; }
  }
}
for (const k of Object.keys(scene.colors)) if (!['bg', 'ink', 'muted', 'accent', 'ok', 'fail'].includes(k)) { console.log(`colors: unknown colour "${k}"`); failed++; }
let frames = '';
for (const shape of scene.tall ? ['wide', 'tall'] : ['wide']) {
    const spec = forFrame(scene, shape === 'tall');
    const L = BP.layout(spec), tl = BP.compile(spec, L), W = L.W, H = L.H;
    const warn = [...L.warnings], err = [...L.errors];
    if (!tl.steps.length) err.push('the scene has no steps; add at least one { say, draw } step');
    if (shape === 'tall') {
      for (const k of Object.keys(scene.tall)) if (!['size', 'parts', 'lines'].includes(k)) err.push(`tall: unknown key "${k}" (it takes size, parts and lines)`);
      for (const k of ['parts', 'lines']) for (const id of Object.keys(scene.tall[k] ?? {})) if (!L[k][id]) err.push(`tall.${k}: unknown id "${id}"`);
    }
    const sheet = box(0, 0, W, H);
    const [fw, fh, px, where] = WATCHED[shape], area = fit(fw, fh, [W, H]), label = LABEL * area.scale * px / fw;
    if (label < MIN_PX) warn.push(`labels are ${label.toFixed(1)}px in ${where}; they need ${MIN_PX}. Make "size" smaller, with fewer parts in it`);
    const solid = L.order.filter(p => !['zone', 'label', 'dot'].includes(L.parts[p].p.kind));
    // When each id is on the sheet: from its first draw (or the start, if no step draws it)
    // until an erase that is not followed by another draw.
    const shown = id => {
      const ev = tl.draws[id];
      if (!ev || !ev.length) return [0, Infinity];
      const first = ev.find(e => e.type === 'draw'), last = ev[ev.length - 1];
      return [first ? first.a : 0, last.type === 'erase' ? last.b : Infinity];
    };
    const meets = (a, b) => a[0] < b[1] && b[0] < a[1];
    for (const pid of L.order) if (!tl.draws[pid]) warn.push(`part "${pid}" is never drawn by a step, so it sits on the sheet from the start (add it to a step's "draw")`);
    for (const lid of Object.keys(L.lines)) if (!tl.draws[lid]) warn.push(`line "${lid}" is never drawn by a step, so it sits on the sheet from the start (add it to a step's "draw")`);
    const rects = [];   // things that must not collide: [name, box, owner, [from, to] seconds]
    const texts = [];   // text a line must not cross: [name, box, owner, [from, to] seconds]
    for (const pid of L.order) {
      const P = L.parts[pid], b = box(P.box.x, P.box.y, P.box.w, P.box.h), when = shown(pid);
      if (P.p.kind !== 'zone' && P.p.kind !== 'label' && !hit(inset(b, -0.5), sheet) || b.x < -1 || b.y < -1 || b.x + b.w > W + 1 || b.y + b.h > H + 1) warn.push(`part "${pid}" runs off the sheet (${Math.round(b.x)},${Math.round(b.y)} ${b.w}×${b.h} on ${W}×${H})`);
      if (!['zone', 'label', 'dot'].includes(P.p.kind)) rects.push([`part "${pid}"`, b, pid, when]);
      // A step's "set" can swap the label, so each text is measured for the time it is up.
      const swaps = (tl.sets[pid] || []).filter((e) => e.key === 'text');
      [{ a: when[0], v: P.p.label }, ...swaps].forEach(({ a, v }, i) => {
        const lg = BP.labelGeom({ ...P, p: { ...P.p, label: v } }), up = [a, swaps[i]?.a ?? when[1]];
        if (!lg) return;
        const name = i ? `text "${lg.lines[0]}" of "${pid}"` : `label of "${pid}"`;
        const wMax = Math.max(...lg.lines.map(BP.cols)) * CH, x0 = P.box.x + (lg.anchor === 'middle' ? lg.x - wMax / 2 : lg.anchor === 'end' ? lg.x - wMax : lg.x);
        const lb = box(x0, P.box.y + lg.y - 9, wMax, 11 * lg.lines.length + 1);
        const inside = lg.at === 'in' || lg.at === 'c' || lg.at === 'top';
        if (!inside) rects.push([name, lb, pid, up]);
        else if (P.p.kind === 'zone') rects.push([`the title of zone "${pid}"`, lb, pid, up]);   // drawn under parts, but nothing should cover it
        // Lines run under parts, and a part's paper fill hides them, so text inside a solid part
        // is safe. A free label, a zone's corner title (zones sit under lines) and every outside
        // label are not.
        if (!inside || P.p.kind === 'label' || P.p.kind === 'zone') texts.push([name, lb, pid, up]);
        if (lb.x < 0 || lb.y < 0 || lb.x + lb.w > W || lb.y + lb.h > H) warn.push(`${name} runs off the sheet`);
        if (lg.at === 'in' && wMax > P.box.w - 8) warn.push(`${name} is wider than the part (${Math.round(wMax)} > ${P.box.w - 8}px); widen the part or break the text with \\n`);
      });
      const ld = BP.leaderOf(P);
      if (ld) {
        const tw = ld.text.length * 7.6, tx = ld.anchor === 'middle' ? ld.tx - tw / 2 : ld.anchor === 'end' ? ld.tx - tw : ld.tx;
        const nb = box(tx, ld.ty - 10, tw, 12);
        rects.push([`numeral ${ld.text} of "${pid}"`, nb, pid, when]);
        texts.push([`numeral ${ld.text} of "${pid}"`, nb, pid, when]);
        if (nb.x < 0 || nb.y < 0 || nb.x + nb.w > W || nb.y + nb.h > H) warn.push(`numeral ${ld.text} of "${pid}" falls off the sheet (try another "lead")`);
      }
    }
    for (let i = 0; i < rects.length; i++) for (let j = i + 1; j < rects.length; j++) {
      const [na, a, oa, ta] = rects[i], [nb, b, ob, tb] = rects[j];
      if (oa === ob || !meets(ta, tb)) continue;
      if (hit(a, b, 1)) warn.push(`${na} overlaps ${nb}`);
    }
    const lineLabels = {};
    for (const [lid, X] of Object.entries(L.lines)) {
      if (!X.l.label) continue;
      const at = BP.polyAt(X.pts, X.l.labelPos ?? 0.5), tw = BP.cols(X.l.label) * CH + 6;
      const lb = Math.abs(at.dx) >= Math.abs(at.dy) ? box(at.x - tw / 2, at.y - 15, tw, 12) : box(at.x + 5, at.y - 6, tw, 12);
      lineLabels[lid] = lb;
      texts.push([`the label of line "${lid}"`, lb, lid, shown(lid)]);
      if (lb.x < 0 || lb.y < 0 || lb.x + lb.w > W || lb.y + lb.h > H) warn.push(`the label of line "${lid}" runs off the sheet (move the line or set "labelPos")`);
    }
    // Notes: where each one sits and while it is up.
    const notes = [];
    tl.notes.forEach((m, i) => {
      const n = m.n;
      const p = Array.isArray(n.at) ? { x: n.at[0], y: n.at[1], side: null } : L.lines[n.at] ? { ...BP.polyAt(L.lines[n.at].pts, n.pos ?? 0.5), side: 'n' } : BP.port(n.at, L.parts);
      const rows = String(n.text).split('\n'), tw = Math.max(...rows.map(BP.cols)) * 6.2;
      const dx = n.dx ?? (p.side && p.side.includes('w') ? -6 : 6), dy = n.dy ?? (p.side === 'n' ? -6 : p.side === 's' ? 14 : 3);
      const an = n.anchor || (dx < 0 ? 'end' : p.side === 'n' || p.side === 's' ? 'middle' : 'start');
      const x = p.x + dx, x0 = an === 'end' ? x - tw : an === 'middle' ? x - tw / 2 : x;
      const nb = box(x0, p.y + dy - 9, tw, 11 * rows.length + 1);
      if (x0 < 0 || x0 + tw > W || nb.y < 0 || nb.y + nb.h > H) warn.push(`note "${rows[0]}" runs off the sheet (set "anchor", "dx" or "dy")`);
      const up = [m.a, m.b - 0.3];   // fully faded 0.3 s before m.b
      for (const [nm, b, , rw] of rects) if (meets(up, rw) && hit(nb, b, 1.5)) { warn.push(`note "${rows[0]}" overlaps ${nm}`); break; }
      for (const [other, b, t] of notes) if (meets(up, t) && hit(nb, b, 1.5)) warn.push(`note "${rows[0]}" overlaps note "${other}"`);
      notes.push([rows[0], nb, up]);
      texts.push([`note "${rows[0]}"`, nb, `note${i}`, up]);
    });
    for (const [lid, X] of Object.entries(L.lines)) {
      if (X.pts.some(([x, y]) => x < 0 || y < 0 || x > W || y > H)) warn.push(`line "${lid}" runs off the sheet`);
      const ends = [X.l.from, X.l.to].map(endId), when = shown(lid);
      for (let k = 1; k < X.pts.length; k++) {
        for (const pid of solid) {
          if (ends.includes(pid)) continue;
          const b = L.parts[pid].box;
          if (segHitsBox(X.pts[k - 1], X.pts[k], inset(box(b.x, b.y, b.w, b.h), 2))) { warn.push(`line "${lid}" cuts through part "${pid}" (add "via" points or move the part)`); break; }
        }
      }
      // No text on a line: part labels, numerals, notes and other lines' labels. Only text that is
      // on the sheet while the line is counts, and the text box is shrunk a little so a line that
      // merely grazes a letter's side bearing does not count.
      for (const [nm, b, owner, tw] of texts) {
        if (owner === lid || !meets(when, tw)) continue;
        const tb = inset(b, 1.5);
        if (X.pts.some((q, k) => k && segHitsBox(X.pts[k - 1], q, tb))) warn.push(`line "${lid}" runs through ${nm} (move the text: "labelAt", "lead", the note's "dx"/"dy", or route the line with "via")`);
      }
      if (lineLabels[lid]) for (const [n, b] of rects) if (hit(lineLabels[lid], b, 1)) warn.push(`label of line "${lid}" overlaps ${n}`);
    }
    // A highlight ring may enclose text or miss it, never strike through it.
    for (const g of tl.glows) {
      if (!L.parts[g.id]) continue;
      const b = L.parts[g.id].box, ring = box(b.x - RING, b.y - RING, b.w + 2 * RING, b.h + 2 * RING);
      for (const [nm, r, , tw] of texts) {
        const tb = inset(r, 1);
        const inside = tb.x >= ring.x && tb.y >= ring.y && tb.x + tb.w <= ring.x + ring.w && tb.y + tb.h <= ring.y + ring.h;
        if (hit(tb, ring) && !inside && meets([g.a, g.b], tw)) warn.push(`the glow ring on "${g.id}" runs through ${nm} (move the text or drop the glow)`);
      }
    }
    // Zones are drawn as dashed borders under everything: text should sit inside or outside one,
    // never across its border.
    const zones = L.order.filter(p => L.parts[p].p.kind === 'zone').map(p => [p, box(L.parts[p].box.x, L.parts[p].box.y, L.parts[p].box.w, L.parts[p].box.h)]);
    const within = (a, b) => a.x >= b.x && a.y >= b.y && a.x + a.w <= b.x + b.w && a.y + a.h <= b.y + b.h;
    for (const [zid, z] of zones) for (const [nm, b, owner] of texts) {
      if (owner === zid) continue;
      const tb = inset(b, 1.5);
      if (hit(tb, z) && !within(tb, z)) warn.push(`${nm} sits on the border of zone "${zid}" (move it fully inside or outside)`);
    }
    // A gate's arm swings up to 76° out of its box when it opens: what it sweeps must be clear.
    for (const pid of L.order) {
      const P = L.parts[pid];
      if (P.p.kind !== 'gate') continue;
      const open = Math.min(1, Math.max(0, ...[P.p.open, ...(tl.sets[pid] || []).filter(e => e.key === 'open').map(e => e.v)].map(Number).filter(Number.isFinite)));
      if (!(open > 0)) continue;
      const b = P.box, piv = [b.x + b.w * 0.06, b.y + b.h * 0.32], len = b.w * 0.94, arms = [];
      for (let deg = 0; deg <= 76 * open + 0.01; deg += 4) { const r = -Math.min(deg, 76 * open) * Math.PI / 180; arms.push([piv, [piv[0] + len * Math.cos(r), piv[1] + len * Math.sin(r)]]); }
      const top = Math.min(...arms.map(([, q]) => q[1]));
      if (top < 0) warn.push(`gate "${pid}" swings off the top of the sheet when it opens (move it down ${Math.ceil(-top)}px)`);
      const swingHits = (r, pad = 0) => arms.some(([p0, q]) => segHitsBox(p0, q, inset(r, pad)));
      for (const [nm, r, owner] of rects) if (owner !== pid && swingHits(r, 1)) { warn.push(`gate "${pid}" swings into ${nm} when it opens (its arm rises ${Math.round(b.y - top)}px above the part)`); }
      for (const [nm, r, owner] of texts) if (owner !== pid && !rects.some(x => x[0] === nm) && swingHits(r, 1)) warn.push(`gate "${pid}" swings into ${nm} when it opens`);
      for (const [zid, z] of zones) {
        const inside = q => q[0] > z.x && q[0] < z.x + z.w && q[1] > z.y && q[1] < z.y + z.h;
        if (arms.some(([p0, q]) => inside(p0) !== inside(q))) warn.push(`gate "${pid}" swings across the border of zone "${zid}" when it opens`);
      }
    }
    // ✓/✕ badges sit off a top corner of their part (BP.badgeAt): clear of the part's own leader, and
    // of everything else.
    for (const pid of [...new Set(tl.marks.map(m => m.id))]) {
      const P = L.parts[pid], at = BP.badgeAt(P), badge = box(at.x - 9, at.y - 9, 18, 18), ld = BP.leaderOf(P);
      if (ld) {
        const [x0, y0, cx, cy, x1, y1] = ld.d.match(/-?\d+(?:\.\d+)?/g).map(Number), pts = [];
        for (let k = 0; k <= 8; k++) { const t = k / 8, u = 1 - t; pts.push([u * u * x0 + 2 * u * t * cx + t * t * x1, u * u * y0 + 2 * u * t * cy + t * t * y1]); }
        const nb = rects.find(x => x[2] === pid && x[0].startsWith('numeral'));
        if (pts.some((q, k) => k && segHitsBox(pts[k - 1], q, badge)) || (nb && hit(nb[1], badge, 1))) warn.push(`the ✓/✕ badge on "${pid}" lands on its numeral ${ld.text} (give the part another "lead")`);
      }
      for (const [nm, r, owner] of rects) if (owner !== pid && hit(badge, r, 1)) warn.push(`the ✓/✕ badge on "${pid}" overlaps ${nm}`);
      // Text that is up while one of this part's badges is (zone titles and notes included).
      const up = tl.marks.filter(m => m.id === pid).map(m => [m.a, m.b ?? Infinity]);
      for (const [nm, r, owner, tw] of texts) if (owner !== pid && !rects.some(x => x[0] === nm) && up.some(w => meets(w, tw)) && hit(badge, r, 1)) warn.push(`the ✓/✕ badge on "${pid}" covers ${nm}`);
    }
    const tooTall = (text) => rowsOf(text, area.cols) > area.rows && `wraps to ${rowsOf(text, area.cols)} rows and ${area.rows} fit; cut words`;
    if (tooTall(scene.title)) warn.push(`the title ${tooTall(scene.title)}`);
    tl.steps.forEach((s, i) => {
      if (tooTall(s.say)) warn.push(`step ${i + 1}: the caption ${tooTall(s.say)}`);
      const up = s.b - s.a;
      if (s.held && up < s.read - 0.05) warn.push(`step ${i + 1}: the caption is up ${up.toFixed(1)}s and needs ${s.read.toFixed(1)}s to read; drop "hold" or raise it by ${(s.read - up).toFixed(1)}`);
    });
    for (const pid of L.order) for (const key of L.parts[pid].kind.state ?? []) {
      if (key === 'text') continue;
      for (const v of [L.parts[pid].p[key], ...(tl.sets[pid] || []).filter((e) => e.key === key).map((e) => e.v)]) {
        if (v === undefined) continue;
        const top = UNIT.includes(key) ? 1 : Infinity;
        if (!(['number', 'boolean'].includes(typeof v) && v >= 0 && v <= top)) warn.push(`part "${pid}": "${key}" is ${JSON.stringify(v)}; it takes a number from 0${top === 1 ? ' to 1' : ''}`);
      }
    }
    if (shape === 'wide') {
      if (typeof scene.title !== 'string' || !scene.title.trim()) warn.push('the scene has no "title"; the film opens on it');
      // Unquoted, each word of a family name must be a CSS identifier, or the browser drops the whole list.
      const family = /^\s*(?:'[^']*'|"[^"]*"|-?[a-z_][\w-]*(?:\s+-?[a-z_][\w-]*)*)\s*$/i;
      if (scene.font != null && !String(scene.font).split(',').every((f) => family.test(f))) warn.push(`"font" is not a list of font names: ${JSON.stringify(scene.font)}; put quotes round a name that has a digit or a sign in it`);
      if (!['undefined', 'boolean'].includes(typeof scene.blueprint)) warn.push(`"blueprint" is true or false, not ${JSON.stringify(scene.blueprint)}`);
      for (const k of ['fig', 'sheet', 'paper', 'sources']) if (k in scene) warn.push(`"${k}" is not used here; remove it`);
      for (const p of scene.parts) if (!sourced(p) && !['zone', 'label', 'dot'].includes(p.kind)) warn.push(`part "${p.id}" has no "source": name the file, page or command it was read from`);
      for (const p of scene.parts) if (['zone', 'label', 'dot'].includes(p.kind) && !sourced(p) && hasNumber(p.label, scene.tall?.parts?.[p.id]?.label)) warn.push(`the label of ${p.kind} "${p.id}" states a number with no "source"`);
      for (const l of scene.lines ?? []) if (hasNumber(l.label, scene.tall?.lines?.[l.id]?.label) && !sourced(l)) warn.push(`the label of line "${l.id}" states a number with no "source"`);
      scene.steps.forEach((s, i) => {
        if (s.view) warn.push(`step ${i + 1}: "view" is not used here, since the film opens and ends on the whole drawing; make the drawing smaller or split the subject`);
        const said = [s.say, ...shownTexts(s)];
        if (said.some((x) => x && typeof x === 'object')) warn.push(`step ${i + 1}: captions, notes and labels are plain strings here, one language a film`);
        [s.run ?? []].flat().forEach((r, j) => {
          const bad = (m) => warn.push(`step ${i + 1} run ${j + 1}: ${m}`);
          if (!ITEMS.includes(r.item ?? 'ball')) bad(`unknown item "${r.item}" (${ITEMS.join(', ')})`);
          if (!RUN_COLORS.includes(r.color ?? 'accent')) bad(`unknown color "${r.color}" (${RUN_COLORS.join(', ')})`);
          if (r.span != null && !(Array.isArray(r.span) && r.span.length === 2 && r.span.every((n) => typeof n === 'number' && n >= 0 && n <= 1))) bad('"span" must be two numbers from 0 to 1');
          const wide = BP.cols(String(r.text ?? '').trim());
          if (r.item === 'chip' && (wide < 1 || wide > 13)) bad(wide ? `the chip's text is ${wide} characters wide; 13 fit` : 'a chip needs "text"');
        });
        if (hasNumber(...said) && !sourced(s)) warn.push(`step ${i + 1} states a number with no "source": say where it was measured or read`);
      });
      frames = tl.steps.flatMap((s) => [(s.a + s.r) / 2, s.b - 0.1]).map((t) => toFilm(t).toFixed(2)).join(',');
    }
    const found = [...new Set([...err, ...warn])];
    console.log(`${shape}: ${tl.steps.length} steps, ${(toFilm(tl.total) + END).toFixed(1)}s, ${found.length ? found.length + ' to fix' : 'clean'}`);
    found.forEach((x) => console.log('  ' + x));
    failed += found.length;
}
console.log(`--at 0,${frames}`);
process.exit(failed ? 1 : 0);

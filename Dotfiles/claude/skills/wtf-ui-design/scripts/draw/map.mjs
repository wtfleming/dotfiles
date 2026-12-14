#!/usr/bin/env node
/* map.mjs: draw a real place as an SVG map, from OpenStreetMap.
 *
 *   node map.mjs <place.json> <out.svg>
 *
 * The place file. Positions are [lat, lon], and only the first three settings are needed:
 *
 *   place     its name
 *   bbox      [south, west, north, east], up to about 10 km across
 *   width     CSS pixels the map is shown at. Type is sized for it, so give phones a file of their own
 *   route     points a walk passes, in order; it follows real paths between them
 *   marker    a point to mark
 *   hills     { "every": metres between contours, "credit": who measured the heights there }
 *   peaks     [{ "name": as OpenStreetMap spells it, "side": "left" | "right" | "above" }]
 *   labels    [{ "text", "at", "style": "town" | "small" | "water", "turn": degrees, "align": "start" | "end" }]
 *
 * Downloads are kept in map-data/ beside the place file. The credits are printed on the map: the licence of the data
 * asks for them. Heights: https://github.com/tilezen/joerd/blob/master/docs/attribution.md says whom to credit.
 */
import { readFileSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { loadFeatures, loadHeights } from './map-data.mjs';
import { canWalk, findWalk } from './map-route.mjs';
import { areaOf, blur, contours, distance, escapeText, pathData, simplify, wind, wrap } from './paths.mjs';

const COLORS = {
  land: '#e3e6cf', shade: '#b5bfbb', wood: '#8fa873', grass: '#f0efdc', rock: '#6f7468', contour: '#7d7448',
  water: '#173f56', stream: '#4f8aa0', waterText: '#e9f1ee', road: '#fffdf4', roadEdge: '#5c5f4c', path: '#3d4234',
  building: '#b3b69c', ink: '#182420', route: '#e5341c',
};

const [placeFile, out] = process.argv.slice(2);
if (!out) {
  console.error('usage: map.mjs <place.json> <out.svg>');
  process.exit(64);
}
const { place, bbox, width, route, marker, hills, peaks = [], labels = [] } = JSON.parse(readFileSync(placeFile, 'utf8'));
for (const [name, value] of Object.entries({ place, bbox, width })) if (!value) throw new Error(`the place file has no ${name}`);
if (hills && !(hills.every && hills.credit)) throw new Error('hills needs both every and credit');
const [south, west, north, east] = bbox;
const metresPerLat = 111250;
const metresPerLon = 111320 * Math.cos((south + north) / 2 * Math.PI / 180);
const pixelsPerMetre = width / ((east - west) * metresPerLon);
const height = Math.round((north - south) * metresPerLat * pixelsPerMetre);
const toPage = ({ lat, lon }) => [
  (lon - west) * metresPerLon * pixelsPerMetre,
  (north - lat) * metresPerLat * pixelsPerMetre,
];

const folder = join(dirname(placeFile), 'map-data');
const features = await loadFeatures(bbox, folder);
const waysWhere = (test) => features.filter((feature) => feature.type === 'way' && feature.tags && test(feature.tags));

/* Joins lines end to end into rings. */
function joinRings(lines) {
  const pieces = [...lines];
  const rings = [];
  while (pieces.length) {
    let ring = pieces.pop();
    const touches = (point) => distance(point, ring.at(-1)) < 0.01;
    for (;;) {
      const next = pieces.findIndex((piece) => touches(piece[0]) || touches(piece.at(-1)));
      if (next < 0) break;
      const [piece] = pieces.splice(next, 1);
      ring = ring.concat(touches(piece[0]) ? piece.slice(1) : piece.reverse().slice(1));
    }
    rings.push(ring);
  }
  return rings;
}

/* A lake or wood can be a relation, whose outlines and holes come as separate ways. */
function ringsOf(feature) {
  if (feature.type === 'way') return [wind(feature.geometry.map(toPage), false)];
  const members = feature.members.filter((member) => member.geometry);
  return [false, true].flatMap((isHole) => {
    const lines = members.filter((member) => (member.role === 'inner') === isHole).map((member) => member.geometry.map(toPage));
    return joinRings(lines).map((ring) => wind(ring, isHole));
  });
}

function areas(test) {
  const found = features.filter((feature) => feature.type !== 'node' && feature.tags && test(feature.tags));
  return pathData(found.flatMap(ringsOf).filter((ring) => ring.length > 3 && areaOf(ring) > 1), { closed: true });
}

const linePath = (places) => pathData([simplify(places.map(toPage), 0.16)]);
const lines = (test) => waysWhere(test).map((way) => linePath(way.geometry)).join('');

/* OpenStreetMap draws a cliff with its foot on the right, so short ticks go that way. */
function cliffTicks() {
  const ticks = [];
  for (const way of waysWhere((tags) => tags.natural === 'cliff')) {
    const line = way.geometry.map(toPage);
    let along = 0;
    line.slice(1).forEach((to, i) => {
      const from = line[i];
      const length = distance(from, to);
      for (; along < length; along += 2.3) {
        const x = from[0] + (to[0] - from[0]) * along / length;
        const y = from[1] + (to[1] - from[1]) * along / length;
        const reach = (2.2 + 1.8 * Math.abs(Math.sin(x * 15 + y * 7))) / length;   // uneven, as rock is
        ticks.push([[x, y], [x - (to[1] - from[1]) * reach, y + (to[0] - from[0]) * reach]]);
      }
      along -= length;
    });
  }
  return pathData(ticks);
}

async function drawHills() {
  const step = 1.4;   // pixels between samples
  const margin = 12;   // samples outside the map, so contours run off its edge
  const columns = Math.ceil(width / step) + 2 * margin;
  const rows = Math.ceil(height / step) + 2 * margin;
  const heightAt = await loadHeights(bbox, folder);
  const heights = new Float32Array(columns * rows).map((_, i) => {
    const x = (i % columns - margin) * step;
    const y = (Math.floor(i / columns) - margin) * step;
    return heightAt(north - y / metresPerLat / pixelsPerMetre, west + x / metresPerLon / pixelsPerMetre);
  });
  const ground = blur(blur(heights, columns, rows), columns, rows);
  const cell = step / pixelsPerMetre;

  // Light from the north-west, 38 degrees up: how far the ground turns from it, and the shadows ridges throw.
  const slopeOfLight = Math.tan(38 * Math.PI / 180);
  const at = (x, y) => ground[Math.min(rows - 1, Math.max(0, y)) * columns + Math.min(columns - 1, Math.max(0, x))];
  const light = ground.map((z, i) => {
    const x = i % columns;
    const y = (i - x) / columns;
    for (let away = 2; away < 130 && x >= away && y >= away; away += 2) {
      const ridge = at(x - away, y - away) - z;
      if (ridge > away * Math.SQRT2 * cell * slopeOfLight) return 0.1;
    }
    const riseEast = (at(x + 1, y) - at(x - 1, y)) / (2 * cell);
    const riseSouth = (at(x, y + 1) - at(x, y - 1)) / (2 * cell);
    return ((riseEast + riseSouth) * Math.SQRT1_2 + slopeOfLight) / Math.hypot(1, slopeOfLight) / Math.hypot(riseEast, riseSouth, 1);
  });
  const dark = blur(light, columns, rows).map((value) => 1 - value);

  const region = (grid, level) => {
    const loops = contours(grid, columns, rows, level, 0.1).filter((loop) => areaOf(loop) > 7);
    return pathData(loops.map((loop) => loop.map((point) => point.map((v) => (v - margin) * step))), { closed: true });
  };
  const shades = [0.405, 0.49, 0.57, 0.65, 0.74, 0.84].map((level) => (
    `<path fill="${COLORS.shade}" style="mix-blend-mode:multiply" opacity=".42" d="${region(dark, level)}"/>`));
  const highest = ground.reduce((a, b) => Math.max(a, b));
  const lowest = ground.reduce((a, b) => Math.min(a, b));
  const contourLines = [];
  for (let level = Math.ceil(lowest / hills.every) * hills.every; level < highest; level += hills.every) {
    const isFifth = level % (hills.every * 5) === 0;
    contourLines.push(`<path stroke-width="${isFifth ? 0.8 : 0.38}" opacity="${isFifth ? 0.7 : 0.6}" d="${region(ground, level + 0.01)}"/>`);
  }
  return `${shades.join('\n')}\n<g fill="none" stroke="${COLORS.contour}">${contourLines.join('\n')}</g>`;
}

function drawPeak({ name, side }) {
  const peak = features.find((feature) => feature.tags?.natural === 'peak' && feature.tags.name === name);
  if (!peak) throw new Error(`no peak called ${name} inside the bbox`);
  const [x, y] = toPage(peak);
  const [dx, dy, anchor] = { left: [-9, 4, 'end'], right: [9, 4, 'start'], above: [0, -9, 'middle'] }[side];
  const metres = /^(-?\d+(\.\d+)?)( ?m)?$/.exec(peak.tags.ele)?.[1];   // a number, perhaps with m after it
  const summit = metres ? `<tspan class="height" dx="6">${Math.round(metres)} m</tspan>` : '';
  return `<path fill="${COLORS.ink}" d="M${x - 5.5} ${y + 4}h11l-5.5 -9z"/>
<text class="peak" text-anchor="${anchor}" x="${x + dx}" y="${y + dy}">${escapeText(name)}${summit}</text>`;
}

function drawLabel({ text, at: [lat, lon], style, turn = 0, align = 'middle' }) {
  const [x, y] = toPage({ lat, lon });
  return `<text class="${style}" text-anchor="${align}" transform="translate(${x.toFixed(1)} ${y.toFixed(1)}) rotate(${turn})">${escapeText(text)}</text>`;
}

function drawRoute() {
  const ways = waysWhere((tags) => tags.highway && canWalk(tags));
  const walk = findWalk(ways, route);
  console.log(`the route is ${(walk.metres / 1000).toFixed(1)} km`);
  const d = linePath(walk.places);
  return `<path fill="none" stroke="${COLORS.road}" stroke-width="6" d="${d}"/>
<path fill="none" stroke="${COLORS.route}" stroke-width="3.4" d="${d}"/>`;
}

function drawMarker() {
  const [x, y] = toPage({ lat: marker[0], lon: marker[1] });
  return `<circle cx="${x}" cy="${y}" r="6" fill="${COLORS.road}" stroke="${COLORS.route}" stroke-width="3.4"/>`;
}

function drawFooter() {
  const scaleMetres = [1, 2, 5, 10, 20, 50, 100, 200, 500, 1000, 2000, 5000].findLast((metres) => metres * pixelsPerMetre < width / 4) ?? 1;
  const scale = scaleMetres < 1000 ? `${scaleMetres} m` : `${scaleMetres / 1000} km`;
  const bar = scaleMetres * pixelsPerMetre;
  const credits = ['© OpenStreetMap contributors'];
  if (hills) credits.push(`Heights: ${hills.credit}`);
  // 6.5px is a wide guess for a letter, since the font that shows may not be Gill Sans.
  const room = width - 12 - (bar + 18 + scale.length * 6.5 + 12);
  const rows = (width < 600 ? credits : [credits.join('. ')]).flatMap((credit) => wrap(credit, room / 6.5));
  const baseline = height - 10 - (rows.length - 1) * 16;
  const creditRows = rows.map((row, i) => (
    `<text class="footer" text-anchor="end" x="${width - 12}" y="${baseline + i * 16}">${escapeText(row)}</text>`));
  return `<path fill="${COLORS.land}" d="M0 ${baseline - 18}H${width}V${height}H0z"/>
<path fill="none" stroke="${COLORS.ink}" stroke-width="1.1" d="M12 ${baseline - 6}v4h${bar}v-4"/>
<text class="footer" x="${bar + 18}" y="${baseline}">${scale}</text>
${creditRows.join('\n')}`;
}

const isGrass = (tags) => ['meadow', 'grass', 'farmland'].includes(tags.landuse) || tags.leisure === 'park';
const isWood = (tags) => tags.natural === 'wood' || tags.landuse === 'forest';
const isStream = (tags) => ['stream', 'drain', 'ditch'].includes(tags.waterway);
const isPath = (tags) => ['path', 'footway', 'bridleway', 'track', 'steps'].includes(tags.highway);
const isRoad = (tags) => ['motorway', 'trunk', 'primary', 'secondary', 'tertiary', 'unclassified'].includes(tags.highway);
const isLane = (tags) => ['residential', 'living_street', 'pedestrian', 'service'].includes(tags.highway);
// A few buildings in the country need to be dark to show. A whole town of dark ones hides everything else.
const buildingColor = pixelsPerMetre > 0.3 ? COLORS.building : COLORS.ink;
const roads = lines(isRoad);
const lanes = lines(isLane);

writeFileSync(out, `<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 ${width} ${height}" role="img" aria-label="Map of ${escapeText(place).replaceAll('"', '&quot;')}" font-family="Gill Sans, Gill Sans MT, Carlito, sans-serif">
<style>
text { fill: ${COLORS.ink}; paint-order: stroke; stroke: ${COLORS.land}; stroke-width: 2.5px; stroke-linejoin: round }
.peak { font-size: 14px; font-weight: 600 }
.height { font-size: 12px; font-weight: 400 }
.town { font-size: 20px; font-weight: 600 }
.small { font-size: 12px; font-style: italic }
.water { font-size: 18px; font-style: italic; fill: ${COLORS.waterText}; stroke: ${COLORS.water} }
.footer { font-size: 12px; stroke-width: 0 }
</style>
<rect width="${width}" height="${height}" fill="${COLORS.land}"/>
<g stroke-linejoin="round" stroke-linecap="round">
<path fill="${COLORS.grass}" d="${areas(isGrass)}"/>
<path fill="${COLORS.wood}" d="${areas(isWood)}"/>
${hills ? await drawHills() : ''}
<path fill="${COLORS.rock}" opacity=".55" d="${areas((tags) => tags.natural === 'bare_rock')}"/>
<path fill="none" stroke="${COLORS.ink}" stroke-width=".5" opacity=".8" d="${cliffTicks()}"/>
<path fill="none" stroke="${COLORS.stream}" stroke-width=".8" d="${lines(isStream)}"/>
<path fill="none" stroke="${COLORS.water}" stroke-width="1.8" d="${lines((tags) => tags.waterway === 'river')}"/>
<path fill="${COLORS.water}" d="${areas((tags) => tags.natural === 'water')}"/>
<path fill="none" stroke="${COLORS.path}" stroke-width=".8" stroke-dasharray="3.4 2.3" stroke-linecap="butt" d="${lines(isPath)}"/>
<g fill="none" stroke="${COLORS.roadEdge}"><path stroke-width="4.1" d="${roads}"/><path stroke-width="2.2" d="${lanes}"/></g>
<g fill="none" stroke="${COLORS.road}"><path stroke-width="2.5" d="${roads}"/><path stroke-width="1.1" d="${lanes}"/></g>
<path fill="${buildingColor}" d="${areas((tags) => tags.building)}"/>
${route ? drawRoute() : ''}
${marker ? drawMarker() : ''}
</g>
${[...peaks.map(drawPeak), ...labels.map(drawLabel)].join('\n')}
${drawFooter()}
</svg>
`);

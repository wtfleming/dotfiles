/* map-data.mjs: what a map is drawn from. Each reply is saved in `folder` and asked for once. A bbox is
 * [south, west, north, east] in degrees. */
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, readFileSync, renameSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';

const HEADERS = { 'User-Agent': 'map-drawing-script/1.0 (automated client)' };
const TILE = 256;   // pixels along the side of a height tile

async function fetchOnce(file, url, options, check = () => {}) {
  if (!existsSync(file)) {
    const reply = await fetch(url, { headers: HEADERS, ...options });
    if (!reply.ok) throw new Error(`${url} answered ${reply.status}`);
    const body = Buffer.from(await reply.arrayBuffer());
    check(body);
    writeFileSync(`${file}.part`, body);   // renamed when whole, so a run that was stopped leaves nothing to reuse
    renameSync(`${file}.part`, file);
  }
  return file;
}

/* Overpass answers 200 even when a query ran out of time or memory, with what it had found so far and a remark. */
function refuseRemark(body) {
  const { remark } = JSON.parse(body);
  if (remark) throw new Error(`the map server did not finish: ${remark}`);
}

/* A network that wants a sign-in answers everything with a web page. */
function refuseOther(body) {
  if (body.toString('latin1', 1, 4) !== 'PNG') throw new Error('the height server sent something that is not a picture');
}

/* The roads, water, woods, buildings and summits of OpenStreetMap, through the Overpass API. */
export async function loadFeatures(bbox, folder) {
  mkdirSync(folder, { recursive: true });
  const query = `[out:json][timeout:60][bbox:${bbox.join()}];
    (
      way[highway];
      way[waterway];
      way[natural~'^(water|wood|cliff|bare_rock)$'];
      way[landuse~'^(forest|meadow|farmland|grass)$'];
      way[leisure=park];
      way[building];
      relation[natural~'^(water|wood|bare_rock)$'];
      relation[landuse~'^(forest|meadow|farmland|grass)$'];
      relation[leisure=park];
      relation[type=multipolygon][building];
      node[natural=peak];
    );
    out geom;`;
  const body = new URLSearchParams({ data: query });
  const file = await fetchOnce(join(folder, `osm-${bbox.join('_')}.json`), 'https://overpass-api.de/api/interpreter', { method: 'POST', body }, refuseRemark);
  return JSON.parse(readFileSync(file, 'utf8')).elements;
}

/* Returns heightAt(lat, lon) in metres, from the Terrarium tiles of the AWS Terrain Tiles data set. */
export async function loadHeights([south, west, north, east], folder) {
  const zoom = Math.min(13, Math.floor(Math.log2(4 * 360 / (east - west))));
  const columnOf = (lon) => (lon + 180) / 360 * 2 ** zoom;
  const rowOf = (lat) => (1 - Math.asinh(Math.tan(lat * Math.PI / 180)) / Math.PI) / 2 * 2 ** zoom;

  const columns = [west, east].map((lon) => Math.floor(columnOf(lon)));
  const rows = [north, south].map((lat) => Math.floor(rowOf(lat)));

  const tiles = new Map();
  for (let column = columns[0]; column <= columns[1]; column++) {
    for (let row = rows[0]; row <= rows[1]; row++) {
      const url = `https://s3.amazonaws.com/elevation-tiles-prod/terrarium/${zoom}/${column}/${row}.png`;
      const file = await fetchOnce(join(folder, `heights-${zoom}-${column}-${row}.png`), url, {}, refuseOther);
      tiles.set(`${column} ${row}`, execFileSync('magick', [file, '-depth', '8', 'rgb:-']));
    }
  }
  const heightOfPixel = (x, y) => {
    const pixels = tiles.get(`${Math.floor(x / TILE)} ${Math.floor(y / TILE)}`);
    const at = ((y % TILE) * TILE + x % TILE) * 3;
    return pixels[at] * 256 + pixels[at + 1] + pixels[at + 2] / 256 - 32768;
  };
  const onTiles = (pixel, [first, last]) => Math.min((last + 1) * TILE - 2, Math.max(first * TILE, pixel));
  return (lat, lon) => {
    const x = onTiles(columnOf(lon) * TILE - 0.5, columns);
    const y = onTiles(rowOf(lat) * TILE - 0.5, rows);
    const left = Math.floor(x);
    const top = Math.floor(y);
    const mix = (a, b, share) => a * (1 - share) + b * share;
    const upper = mix(heightOfPixel(left, top), heightOfPixel(left + 1, top), x - left);
    const lower = mix(heightOfPixel(left, top + 1), heightOfPixel(left + 1, top + 1), x - left);
    return mix(upper, lower, y - top);
  };
}

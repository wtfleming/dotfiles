/* map-route.mjs: the shortest walk along real paths and roads. */

// How much further a metre of each kind counts, so that a walk keeps off the roads where it can.
const COST = { path: 1, footway: 1, bridleway: 1, steps: 1, pedestrian: 1, track: 1.1 };
const ROAD_COST = 2.5;

const NOT_FOR_WALKERS = ['motorway', 'motorway_link', 'construction', 'proposed', 'raceway'];
const CLOSED = ['no', 'private', 'use_sidepath'];

/* foot says who may walk there, and overrules both access and the kind of road. A motorroad has a motorway's rules. */
export function canWalk({ highway, foot, access, motorroad }) {
  if (foot) return !CLOSED.includes(foot);
  return !NOT_FOR_WALKERS.includes(highway) && motorroad !== 'yes' && !CLOSED.includes(access);
}

const FURTHEST = 500;   // metres from a route point to a path, past which the point is more likely a mistake
const METRES_PER_DEGREE = 111250;
function metresBetween(a, b) {
  const eastWest = (a.lon - b.lon) * METRES_PER_DEGREE * Math.cos(a.lat * Math.PI / 180);
  const northSouth = (a.lat - b.lat) * METRES_PER_DEGREE;
  return Math.hypot(eastWest, northSouth);
}

/* Every stretch between two points of a way. Ways meet where they share a node: a bridge and the path under it can have
 * a point at the same place and not meet. */
function stretchesOf(ways) {
  const junctions = new Map();
  const stretches = [];
  for (const way of ways) {
    const cost = COST[way.tags.highway] ?? ROAD_COST;
    const along = way.nodes.map((node, i) => {
      if (!junctions.has(node)) junctions.set(node, { place: way.geometry[i], links: [] });
      return junctions.get(node);
    });
    along.slice(1).forEach((b, i) => stretches.push({ a: along[i], b, cost }));
  }
  return stretches;
}

/* How far along a stretch, 0 to 1, it comes closest to a place, and how close. */
function closest({ a, b }, stop) {
  const metresFrom = ({ lat, lon }) => [
    (lon - stop.lon) * METRES_PER_DEGREE * Math.cos(stop.lat * Math.PI / 180),
    (lat - stop.lat) * METRES_PER_DEGREE,
  ];
  const [x, y] = metresFrom(a.place);
  const [endX, endY] = metresFrom(b.place);
  const [dx, dy] = [endX - x, endY - y];
  const share = Math.min(1, Math.max(0, -(x * dx + y * dy) / (dx * dx + dy * dy || 1)));
  return { share, metres: Math.hypot(x + dx * share, y + dy * share) };
}

/* The junction at the nearest point of any stretch, which is split there if it has none. */
function joinNearest(stretches, stop) {
  let best = { metres: Infinity };
  for (const stretch of stretches) {
    const { share, metres } = closest(stretch, stop);
    if (metres < best.metres) best = { stretch, share, metres };
  }
  const { stretch, share } = best;
  if (!stretch) throw new Error('there is no path or road to walk on the map');
  if (best.metres > FURTHEST) throw new Error(`route point ${stop.lat}, ${stop.lon} is ${Math.round(best.metres)} m from any path on the map`);
  const { a, b, cost } = stretch;
  if (share === 0) return a;
  if (share === 1) return b;
  const between = (from, to) => from + (to - from) * share;
  const middle = { place: { lat: between(a.place.lat, b.place.lat), lon: between(a.place.lon, b.place.lon) }, links: [] };
  stretch.b = middle;
  stretches.push({ a: middle, b, cost });
  return middle;
}

/* Dijkstra's search. Returns the links to walk, in order. */
function cheapestWay(start, end) {
  const costTo = new Map([[start, 0]]);
  const arrivedBy = new Map();
  const waiting = new Set([start]);
  while (waiting.size) {
    let here = null;
    for (const place of waiting) {
      if (!here || costTo.get(place) < costTo.get(here)) here = place;
    }
    if (here === end) break;
    waiting.delete(here);
    for (const link of here.links) {
      const cost = costTo.get(here) + link.cost;
      if (cost >= (costTo.get(link.to) ?? Infinity)) continue;
      costTo.set(link.to, cost);
      arrivedBy.set(link.to, { ...link, from: here });
      waiting.add(link.to);
    }
  }
  const links = [];
  for (let at = end; at !== start; at = links[0].from) {
    if (!arrivedBy.has(at)) throw new Error('two of the route points are not joined by any path or road on the map');
    links.unshift(arrivedBy.get(at));
  }
  return links;
}

/* From stop to stop, each [lat, lon] and moved to the nearest point of a path. Returns { places, metres }. */
export function findWalk(ways, stops) {
  const stretches = stretchesOf(ways);
  const junctions = stops.map(([lat, lon]) => joinNearest(stretches, { lat, lon }));
  for (const { a, b, cost } of stretches) {
    const metres = metresBetween(a.place, b.place);
    a.links.push({ to: b, metres, cost: metres * cost });
    b.links.push({ to: a, metres, cost: metres * cost });
  }
  const links = junctions.slice(1).flatMap((junction, i) => cheapestWay(junctions[i], junction));
  return {
    places: [junctions[0].place, ...links.map((link) => link.to.place)],
    metres: links.reduce((sum, link) => sum + link.metres, 0),
  };
}

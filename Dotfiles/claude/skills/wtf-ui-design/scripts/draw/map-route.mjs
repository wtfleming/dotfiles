/* map-route.mjs: the shortest walk along real paths and roads. */

// How much further a metre of each kind counts, so that a walk keeps off the roads where it can.
const COST = { path: 1, footway: 1, bridleway: 1, steps: 1, pedestrian: 1, track: 1.1 };
const ROAD_COST = 2.5;

const METRES_PER_DEGREE = 111250;
function metresBetween(a, b) {
  const eastWest = (a.lon - b.lon) * METRES_PER_DEGREE * Math.cos(a.lat * Math.PI / 180);
  const northSouth = (a.lat - b.lat) * METRES_PER_DEGREE;
  return Math.hypot(eastWest, northSouth);
}

function buildNetwork(ways) {
  const network = new Map();
  const junction = (place) => {
    const key = `${place.lat} ${place.lon}`;
    if (!network.has(key)) network.set(key, { place, links: [] });
    return network.get(key);
  };
  for (const way of ways) {
    const cost = COST[way.tags.highway] ?? ROAD_COST;
    way.geometry.slice(1).forEach((place, i) => {
      const a = junction(way.geometry[i]);
      const b = junction(place);
      const metres = metresBetween(a.place, b.place);
      a.links.push({ to: b, metres, cost: metres * cost });
      b.links.push({ to: a, metres, cost: metres * cost });
    });
  }
  return [...network.values()];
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

/* From stop to stop, each [lat, lon] and moved to the nearest path. Returns { places, metres }. */
export function findWalk(ways, stops) {
  const network = buildNetwork(ways);
  const nearest = ([lat, lon]) => {
    const distances = network.map((junction) => metresBetween(junction.place, { lat, lon }));
    return network[distances.indexOf(Math.min(...distances))];
  };
  const junctions = stops.map(nearest);
  const links = junctions.slice(1).flatMap((junction, i) => cheapestWay(junctions[i], junction));
  return {
    places: [junctions[0].place, ...links.map((link) => link.to.place)],
    metres: links.reduce((sum, link) => sum + link.metres, 0),
  };
}

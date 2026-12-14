/* shapes.mjs: what a subject is built from. Millimetres: x to the right, y up, z towards the viewer. */
import { BufferGeometry, ExtrudeGeometry, Float32BufferAttribute, LatheGeometry, Matrix4, Quaternion, Shape, Vector2, Vector3 } from 'three';

/* Outlines, drawn flat in x and y. Cut a hole with outline.holes.push(anotherOutline). */
export const outline = (points) => new Shape(points.map((p) => new Vector2(...p)));

export const circle = (radius, x = 0, y = 0) => new Shape().absarc(x, y, radius, 0, Math.PI * 2);

export function polygon(sides, radius, x = 0, y = 0) {
  const angles = Array.from({ length: sides }, (_, i) => (i + 0.5) * 2 * Math.PI / sides);
  return outline(angles.map((a) => [x + radius * Math.cos(a), y + radius * Math.sin(a)]));
}

export function roundRect(width, height, radius, x = 0, y = 0) {
  const left = x - width / 2;
  const right = x + width / 2;
  const bottom = y - height / 2;
  const top = y + height / 2;
  if (radius === 0) return outline([[left, bottom], [right, bottom], [right, top], [left, top]]);
  const quarter = Math.PI / 2;
  const shape = new Shape();
  shape.absarc(right - radius, bottom + radius, radius, -quarter, 0);
  shape.absarc(right - radius, top - radius, radius, 0, quarter);
  shape.absarc(left + radius, top - radius, radius, quarter, 2 * quarter);
  shape.absarc(left + radius, bottom + radius, radius, 2 * quarter, 3 * quarter);
  shape.closePath();
  return shape;
}

/* Geometry */
export function extrude(shape, back, front, curveSegments = 24) {
  const geometry = new ExtrudeGeometry(shape, { depth: front - back, bevelEnabled: false, curveSegments });
  return geometry.translate(0, 0, back);
}

/* Turned on a lathe round the y axis. The profile is [radius, height] points, from the bottom up. */
export const lathe = (profile, segments = 48) => new LatheGeometry(profile.map((p) => new Vector2(...p)), segments);

const BEND_STEP = 3;   // mm between points round a bend
const TUBE_SIDES = 24;
const LONGEST_MITRE = 3;   // times the tube's width, so that a hairpin does not end in a spike

/* A path with each corner turned on a true radius, as pipe and cable are bent. With a radius of 0 it stays sharp. */
export function bend(points, radius) {
  const path = [points[0].clone()];
  points.slice(1, -1).forEach((corner, i) => {
    const before = points[i];
    const after = points[i + 2];
    const toBefore = before.clone().sub(corner).normalize();
    const toAfter = after.clone().sub(corner).normalize();
    const angle = toBefore.angleTo(toAfter);
    if (radius === 0 || angle > Math.PI - 0.02) {
      path.push(corner.clone());
      return;
    }
    const room = 0.49 * Math.min(corner.distanceTo(before), corner.distanceTo(after));
    const setback = Math.min(radius / Math.tan(angle / 2), room);
    const actual = setback * Math.tan(angle / 2);
    const centre = toBefore.clone().add(toAfter).normalize().multiplyScalar(actual / Math.sin(angle / 2)).add(corner);
    const from = corner.clone().addScaledVector(toBefore, setback).sub(centre);
    const to = corner.clone().addScaledVector(toAfter, setback).sub(centre);
    const sweepAngle = from.angleTo(to);
    const steps = Math.max(3, Math.ceil(sweepAngle * actual / BEND_STEP));
    for (let k = 0; k <= steps; k++) {
      const fromShare = Math.sin((1 - k / steps) * sweepAngle) / Math.sin(sweepAngle);
      const toShare = Math.sin((k / steps) * sweepAngle) / Math.sin(sweepAngle);
      path.push(centre.clone().addScaledVector(from, fromShare).addScaledVector(to, toShare));
    }
  });
  path.push(points.at(-1).clone());
  return path;
}

/* A solid tube along a path, `radius` across its side and `depth` the other way. */
export function sweep(path, radius, depth = radius) {
  const segments = TUBE_SIDES;
  const positions = [];
  const normals = [];
  const triangles = [];
  const normal = new Vector3();
  let before;
  path.forEach((point, i) => {
    const leaving = path[Math.min(i + 1, path.length - 1)].clone().sub(path[Math.min(i, path.length - 2)]).normalize();
    const arriving = path[Math.max(i, 1)].clone().sub(path[Math.max(i - 1, 0)]).normalize();
    const along = arriving.clone().add(leaving).normalize();
    if (i === 0) {
      normal.set(1, 0, 0);
      if (Math.abs(normal.dot(along)) > 0.998) normal.set(0, 0, 1);
    }
    // A cut across a corner is longer than the tube is wide, as in a mitre joint.
    const halfTurn = along.dot(leaving);   // its cosine
    const outwards = leaving.clone().addScaledVector(along, -halfTurn).normalize();
    // Turned with the path, by way of the stretch between two rings, or the tube twists. Taking off the part along it
    // keeps rounding from adding up.
    if (before) {
      normal.applyQuaternion(new Quaternion().setFromUnitVectors(before, arriving));
      normal.applyQuaternion(new Quaternion().setFromUnitVectors(arriving, along));
    }
    normal.addScaledVector(along, -normal.dot(along)).normalize();
    before = along;
    const across = along.clone().cross(normal);
    for (let k = 0; k < segments; k++) {
      const cos = Math.cos(k / segments * Math.PI * 2);
      const sin = Math.sin(k / segments * Math.PI * 2);
      const offset = normal.clone().multiplyScalar(cos * radius).addScaledVector(across, sin * depth);
      offset.addScaledVector(outwards, offset.dot(outwards) * (Math.min(1 / halfTurn, LONGEST_MITRE) - 1));
      positions.push(...offset.add(point));
      normals.push(...normal.clone().multiplyScalar(cos / radius).addScaledVector(across, sin / depth).normalize());
    }
  });
  for (let i = 0; i < path.length - 1; i++) {
    for (let k = 0; k < segments; k++) {
      const a = i * segments + k;
      const b = i * segments + (k + 1) % segments;
      triangles.push(a, b, a + segments, b, b + segments, a + segments);
    }
  }
  const cap = (ring, inwards) => {
    const outwards = path[ring].clone().sub(path[inwards]).normalize();
    const first = positions.length / 3;
    for (let k = 0; k < segments; k++) {
      const from = (ring * segments + k) * 3;
      positions.push(...positions.slice(from, from + 3));
      normals.push(...outwards);
    }
    for (let k = 1; k < segments - 1; k++) {
      triangles.push(...(ring === 0 ? [first, first + k + 1, first + k] : [first, first + k, first + k + 1]));
    }
  };
  cap(0, 1);
  cap(path.length - 1, path.length - 2);

  const geometry = new BufferGeometry();
  geometry.setAttribute('position', new Float32BufferAttribute(positions, 3));
  geometry.setAttribute('normal', new Float32BufferAttribute(normals, 3));
  geometry.setIndex(triangles);
  return geometry;
}

/* Parts: a subject's build() returns a list of these.
 * turn is [x, y, z] in degrees, applied before move. marks are [from, to] lines on the surface, such as wood grain
 * or a screw's slot, placed with the part. outline: false draws no lines. shadow: false casts none. */
export function part(material, geometry, { turn = [0, 0, 0], move = [0, 0, 0], marks = [], ...options } = {}) {
  const [x, y, z] = turn.map((degrees) => degrees * Math.PI / 180);
  const place = new Matrix4().makeRotationX(x);
  place.premultiply(new Matrix4().makeRotationY(y));
  place.premultiply(new Matrix4().makeRotationZ(z));
  place.setPosition(...move);
  return {
    material,
    geometry: geometry.applyMatrix4(place),
    marks: marks.map((line) => line.map((point) => new Vector3(...point).applyMatrix4(place))),
    ...options,
  };
}

export function tube(material, points, radius, { bendRadius = 0, depth = radius } = {}) {
  const places = points.map((p) => new Vector3(...p));
  const path = bend(places.filter((place, i) => i === 0 || !place.equals(places[i - 1])), bendRadius);
  return part(material, sweep(path, radius, depth), { tubeRadius: radius });
}

/* Words on a surface that faces the viewer, centred on `move`. `size` is the height of the type. */
export const lettering = (text, size, color, move) => ({ text, size, color, at: new Vector3(...move) });

/* Repeatable random numbers from 0 to 1, for the small differences between real things. */
export function random(seed) {
  let state = seed;
  return () => {
    state = state + 0x6D2B79F5 | 0;   // mulberry32
    let t = Math.imul(state ^ state >>> 15, 1 | state);
    t = t + Math.imul(t ^ t >>> 7, 61 | t) ^ t;
    return ((t ^ t >>> 14) >>> 0) / 4294967296;
  };
}

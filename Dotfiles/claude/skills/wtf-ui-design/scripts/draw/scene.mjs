/* scene.mjs: a subject seen by a camera. Answers what is in view at a point, what is in shadow, and which lines show. */
import { resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
import { BufferGeometry, DoubleSide, Float32BufferAttribute, PerspectiveCamera, Ray, Triangle, Vector3 } from 'three';
import { toCreasedNormals } from 'three/addons/utils/BufferGeometryUtils.js';
import { MeshBVH } from 'three-mesh-bvh';

const CLEARANCE = 0.3;   // mm a ray starts off its own surface
const CREASE = 35 * Math.PI / 180;   // faces meeting at less than this angle are one curved surface
const GAP = 5;   // mm in front of what is behind it before a line counts as standing clear

export async function loadSubject(file) {
  return import(pathToFileURL(resolve(file)));
}

export function cameraOf({ cameras }, name) {
  if (cameras[name]) return cameras[name];
  console.error(`no camera called ${name}: the subject has ${Object.keys(cameras).join(', ')}`);
  process.exit(64);
}

/* Looks level and slides the picture up or down to the target, so uprights stay upright. */
function levelCamera({ eye, target, fov, size: [width, height] }) {
  const camera = new PerspectiveCamera(fov, width / height, 10, 20000);
  camera.position.set(...eye);
  camera.lookAt(target[0], eye[1], target[2]);
  camera.updateMatrixWorld();
  const offCentre = new Vector3(...target).project(camera).y;
  camera.setViewOffset(width, height, 0, -offCentre * height / 2, width, height);
  return camera;
}

export function createScene(items, view, wall) {
  const [width, height] = view.size;
  const camera = levelCamera(view);
  const eye = camera.position;
  const parts = items.filter((item) => item.geometry);
  const letterings = items.filter((item) => item.text);

  for (const part of parts) {
    const geometry = toCreasedNormals(part.geometry, CREASE);
    part.positions = geometry.attributes.position;
    part.normals = geometry.attributes.normal;
  }
  const positions = parts.flatMap((part) => Array.from(part.positions.array));
  const partOfFace = parts.flatMap((part) => Array(part.positions.count / 3).fill(part));
  const normals = new Float32BufferAttribute(parts.flatMap((part) => Array.from(part.normals.array)), 3);
  const everything = new BufferGeometry();
  everything.setAttribute('position', new Float32BufferAttribute(positions, 3));
  const tree = new MeshBVH(everything, { indirect: true });

  const project = (point) => {
    const { x, y } = point.clone().project(camera);
    return [(x + 1) * width / 2, (1 - y) * height / 2];
  };
  const rayThrough = (x, y) => new Vector3(x / width * 2 - 1, 1 - y / height * 2, 0.5).unproject(camera).sub(eye).normalize();
  const cast = (from, direction, near = 0, far = Infinity) => tree.raycastFirst(new Ray(from, direction), DoubleSide, near, far);

  /* A line along a tube's side grazes the flat facets of its own tube, so near hits on `tube` do not hide it. */
  const isVisible = (point, clearance = CLEARANCE, tube = null) => {
    const towardsEye = eye.clone().sub(point);
    const away = towardsEye.length();
    towardsEye.normalize();
    let hit = cast(point, towardsEye, clearance, away - 1);
    while (hit && partOfFace[hit.faceIndex] === tube && hit.distance < tube.tubeRadius / 2) {
      hit = cast(point, towardsEye, hit.distance + 0.01, away - 1);
    }
    return !hit;
  };

  const smoothNormalAt = (hit) => {
    const corners = [0, 1, 2].map((n) => hit.faceIndex * 3 + n);
    const places = corners.map((n) => new Vector3().fromBufferAttribute(everything.attributes.position, n));
    const turns = corners.map((n) => new Vector3().fromBufferAttribute(normals, n));
    return Triangle.getInterpolation(hit.point, ...places, ...turns, new Vector3()).normalize();
  };

  /* What the eye sees through a point of the picture: { point, normal, part }, part being null for the wall. */
  const lookAt = (x, y) => {
    const direction = rayThrough(x, y);
    const hit = cast(eye, direction);
    if (hit) {
      const normal = smoothNormalAt(hit);
      if (normal.dot(direction) > 0) normal.negate();
      return { point: hit.point, normal, part: partOfFace[hit.faceIndex] };
    }
    if (wall === undefined) return null;
    const point = eye.clone().addScaledVector(direction, (wall - eye.z) / direction.z);
    return { point, normal: new Vector3(0, 0, 1), part: null };
  };

  /* How squarely light from `direction` falls on a surface, 0 to 1, and 0 where something is in the way. */
  const lightOn = ({ point, normal }, direction, far = Infinity) => {
    const facing = normal.dot(direction);
    if (facing <= 0) return 0;
    const from = point.clone().addScaledVector(normal, CLEARANCE);
    let blocker = cast(from, direction, 0, far);
    while (blocker && partOfFace[blocker.faceIndex].shadow === false) blocker = cast(from, direction, blocker.distance + 0.01, far);
    return blocker ? 0 : facing;
  };

  /* How far off the nearest part is. The wall counts as background. */
  const depthAt = (x, y) => cast(eye, rayThrough(x, y))?.distance ?? Infinity;

  return { width, height, eye, parts, letterings, project, isVisible, lookAt, lightOn, depthAt };
}

/* A part's faces, with points that coincide made into one so that neighbours can be found. */
function weld(part) {
  const points = [];
  const indexByPlace = new Map();
  const indexOf = (point) => {
    const place = point.toArray().map((v) => Math.round(v * 500)).join();
    if (!indexByPlace.has(place)) {
      indexByPlace.set(place, points.length);
      points.push(point);
    }
    return indexByPlace.get(place);
  };
  const faces = [];
  for (let i = 0; i < part.positions.count; i += 3) {
    const corners = [i, i + 1, i + 2].map((n) => new Vector3().fromBufferAttribute(part.positions, n));
    const [a, b, c] = corners;
    const normal = b.clone().sub(a).cross(c.clone().sub(a));
    const indices = corners.map(indexOf);
    if (new Set(indices).size < 3 || normal.length() < 1e-7) continue;
    faces.push({ indices, normal: normal.normalize() });
  }
  return { points, faces };
}

/* Edges where a part turns sharply or turns out of view. A tube turns out of view between its edges, so only its ends
 * come from here. */
function partEdges(part, eye) {
  const { points, faces } = weld(part);
  const edges = new Map();
  for (const face of faces) {
    const isFront = face.normal.dot(eye.clone().sub(points[face.indices[0]])) > 0;
    face.indices.forEach((from, i) => {
      const to = face.indices[(i + 1) % 3];
      const key = from < to ? `${from} ${to}` : `${to} ${from}`;
      if (!edges.has(key)) edges.set(key, { from, to, sides: [] });
      edges.get(key).sides.push({ normal: face.normal, isFront });
    });
  }
  const found = [];
  for (const { from, to, sides: [one, other] } of edges.values()) {
    if (other && !one.isFront && !other.isFront) continue;
    const isSharp = !other || one.normal.dot(other.normal) < Math.cos(CREASE);
    const isContour = !other || one.isFront !== other.isFront;
    if (isSharp || (isContour && !part.tubeRadius)) found.push({ from: points[from], to: points[to], isContour, part });
  }
  return found;
}

/* The two sides of a tube: across each triangle, the line where the smooth surface turns away from the eye. */
function tubeSides(part, eye) {
  const found = [];
  for (let i = 0; i < part.positions.count; i += 3) {
    const corners = [i, i + 1, i + 2].map((n) => {
      const point = new Vector3().fromBufferAttribute(part.positions, n);
      const normal = new Vector3().fromBufferAttribute(part.normals, n);
      return { point, facing: normal.dot(eye.clone().sub(point).normalize()) };
    });
    const turns = [];
    corners.forEach((a, n) => {
      const b = corners[(n + 1) % 3];
      if (a.facing > 0 !== b.facing > 0) turns.push(a.point.clone().lerp(b.point, a.facing / (a.facing - b.facing)));
    });
    if (turns.length === 2) found.push({ from: turns[0], to: turns[1], isContour: true, part, isTubeSide: true });
  }
  return found;
}

export const CREASE_LINE = 0;
export const CLEAR_LINE = 1;
export const OUTLINE = 2;

/* The parts of every edge that show, as { weight, part, segment: [[x, y], [x, y]] }. The weight is OUTLINE where the
 * background is behind the edge, CLEAR_LINE where the edge stands clear of another part, and CREASE_LINE otherwise. */
export function visibleLines(scene) {
  const { width, height, eye, project, isVisible, depthAt } = scene;
  const edges = scene.parts.filter((part) => part.outline !== false).flatMap((part) => [
    ...part.marks.map(([from, to]) => ({ from, to, part })),
    ...partEdges(part, eye),
    ...(part.tubeRadius ? tubeSides(part, eye) : []),
  ]);

  const found = [];
  for (const edge of edges) {
    const start = project(edge.from);
    const end = project(edge.to);
    const length = Math.hypot(end[0] - start[0], end[1] - start[1]);
    const isOffPage = [0, 1].some((axis) => {
      const limit = [width, height][axis];
      return Math.max(start[axis], end[axis]) < 0 || Math.min(start[axis], end[axis]) > limit;
    });
    if (length < 0.02 || isOffPage) continue;

    const pointAt = (t) => edge.from.clone().lerp(edge.to, t);
    const shows = (t) => isVisible(pointAt(t), CLEARANCE, edge.isTubeSide ? edge.part : null);
    const aside = [-(end[1] - start[1]) / length * 0.9, (end[0] - start[0]) / length * 0.9];
    const weightAt = (t) => {
      if (!edge.isContour) return CREASE_LINE;
      const point = pointAt(t);
      const [x, y] = project(point);
      const behind = Math.max(depthAt(x + aside[0], y + aside[1]), depthAt(x - aside[0], y - aside[1]));
      const gap = behind - point.distanceTo(eye);
      if (gap === Infinity) return OUTLINE;
      return gap > GAP ? CLEAR_LINE : CREASE_LINE;
    };

    const steps = Math.ceil(length / 1.2);
    const weights = Array.from({ length: steps }, (_, i) => (shows((i + 0.5) / steps) ? weightAt((i + 0.5) / steps) : null));
    for (let i = 1; i < steps - 1; i++) {
      const isBlip = weights[i - 1] === weights[i + 1] && weights[i - 1] !== null && weights[i] !== null;
      if (isBlip) weights[i] = weights[i - 1];
    }
    const hiddenFrom = (visible, hidden) => {
      for (let i = 0; i < 6; i++) {
        const middle = (visible + hidden) / 2;
        if (shows(middle)) visible = middle;
        else hidden = middle;
      }
      return visible;
    };
    for (let i = 0; i < steps;) {
      let next = i;
      while (next < steps && weights[next] === weights[i]) next++;
      if (weights[i] !== null) {
        const from = weights[i - 1] === null ? hiddenFrom((i + 0.5) / steps, (i - 0.5) / steps) : i / steps;
        const to = weights[next] === null ? hiddenFrom((next - 0.5) / steps, (next + 0.5) / steps) : next / steps;
        found.push({ weight: weights[i], part: edge.part, segment: [project(pointAt(from)), project(pointAt(to))] });
      }
      i = next;
    }
  }
  return found;
}

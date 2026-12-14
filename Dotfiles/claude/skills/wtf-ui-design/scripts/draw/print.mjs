#!/usr/bin/env node
/* print.mjs: draw a subject as a screen print, a PNG of two or three see-through inks on paper.
 *
 *   node print.mjs <subject.mjs> <out.png> [camera]
 *
 * Besides materials, cameras and build(), the subject exports print:
 *
 *   paper      a colour
 *   inks       colours, lightest first; the last one also prints the lines
 *   lamp       optional light in the picture: { at: [x, y, z], reach: mm at which it starts to fade }
 *   coverage   ({ material, window, lamp, fromLamp, glass }) => how much of each ink to lay there, 0 to 1
 *
 * coverage is asked about every pixel. material is undefined where there is no part. window and lamp are how strongly
 * each light reaches the surface. fromLamp is the distance to the lamp on the page, as a share of its width. glass is
 * the point [x, y, z] where a part made with { glass: true } is in front. Values between 0 and 1 come out as grain.
 */
import { execFileSync } from 'node:child_process';
import { Color, SRGBColorSpace, Vector3 } from 'three';
import { blur } from './paths.mjs';
import { cameraOf, createScene, loadSubject, visibleLines } from './scene.mjs';
import { random } from './shapes.mjs';

const LINE_WIDTHS = [1.7, 2.8, 4.6];   // creases, clear edges, outline
const MISREGISTER = [{ x: 0, y: 0, turn: 0 }, { x: 5, y: -3, turn: 0.0012 }, { x: -2, y: 2, turn: -0.0006 }];
const WINDOW = new Vector3(-0.75, 0.42, 0.62).normalize();

const [subjectFile, out, cameraName = 'wide'] = process.argv.slice(2);
if (!out) {
  console.error('usage: print.mjs <subject.mjs> <out.png> [camera]');
  process.exit(64);
}
const { build, cameras, print, wall } = await loadSubject(subjectFile);
const camera = cameraOf({ cameras }, cameraName);
const items = build();
const scene = createScene(items.filter((item) => !item.glass), camera, wall);
const glassItems = items.filter((item) => item.glass);
const glassScene = glassItems.length ? createScene(glassItems, camera) : null;
if (glassScene) {
  const clearOfGlass = glassScene.isVisible;
  glassScene.isVisible = (point, ...rest) => clearOfGlass(point, ...rest) && scene.isVisible(point);
}
const { width, height } = scene;

const clamp = (v, low = 0, high = 1) => Math.min(high, Math.max(low, v));
const nextRandom = random(3);

/* Smooth random values, 0 to 1, that change over `cell` pixels. */
function noise(cell) {
  const columns = Math.ceil(width / cell) + 3;
  const rows = Math.ceil(height / cell) + 3;
  const grid = Float32Array.from({ length: columns * rows }, nextRandom);
  const ease = (t) => t * t * (3 - 2 * t);
  return (x, y) => {
    const column = Math.floor(x / cell);
    const row = Math.floor(y / cell);
    const across = ease(x / cell - column);
    const down = ease(y / cell - row);
    const at = row * columns + column;
    const top = grid[at] * (1 - across) + grid[at + 1] * across;
    const bottom = grid[at + columns] * (1 - across) + grid[at + columns + 1] * across;
    return top * (1 - down) + bottom * down;
  };
}

function cutStencils() {
  const stencils = print.inks.map(() => new Float32Array(width * height));
  const lampAt = print.lamp && new Vector3(...print.lamp.at);
  const lampOnPage = lampAt && scene.project(lampAt);
  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width; x++) {
      const surface = scene.lookAt(x + 0.5, y + 0.5);
      const spot = { material: surface?.part?.material, window: 0, lamp: 0 };
      if (surface) {
        spot.window = scene.lightOn(surface, WINDOW);
        if (lampAt) {
          const toLamp = lampAt.clone().sub(surface.point);
          const away = toLamp.length();
          spot.lamp = scene.lightOn(surface, toLamp.normalize(), away) * Math.min(1.5, print.lamp.reach / away);
        }
      }
      if (lampAt) spot.fromLamp = Math.hypot(x - lampOnPage[0], y - lampOnPage[1]) / width;
      const pane = glassScene?.lookAt(x + 0.5, y + 0.5);
      const isInFront = pane && (!surface || pane.point.distanceTo(scene.eye) < surface.point.distanceTo(scene.eye));
      if (isInFront) spot.glass = pane.point.toArray();
      print.coverage(spot).forEach((amount, ink) => {
        stencils[ink][y * width + x] = amount;
      });
    }
  }
  return stencils;
}

/* Lines whose width wanders, as a hand-cut line does. */
function drawLines(stencil) {
  const wander = noise(26);
  const dot = (x, y, radius) => {
    for (let row = Math.max(0, Math.floor(y - radius - 1)); row <= Math.min(height - 1, y + radius + 1); row++) {
      for (let column = Math.max(0, Math.floor(x - radius - 1)); column <= Math.min(width - 1, x + radius + 1); column++) {
        const amount = clamp(radius + 0.5 - Math.hypot(column - x, row - y));
        const at = row * width + column;
        stencil[at] = Math.max(stencil[at], amount);
      }
    }
  };
  for (const { weight, segment: [from, to] } of [scene, glassScene].filter(Boolean).flatMap(visibleLines)) {
    const steps = Math.ceil(Math.hypot(to[0] - from[0], to[1] - from[1]) / 0.8) || 1;
    for (let i = 0; i <= steps; i++) {
      const x = from[0] + (to[0] - from[0]) * i / steps;
      const y = from[1] + (to[1] - from[1]) * i / steps;
      const onPage = x >= 0 && y >= 0 && x < width && y < height;
      if (onPage) dot(x, y, LINE_WIDTHS[weight] / 2 * (0.55 + 0.9 * wander(x, y)));
    }
  }
}

/* Softened, then cut hard against noise: that one step gives torn edges, dry middles and grain in the half tones. */
function layInk(picture, stencil, ink, offset) {
  const soft = blur(stencil, width, height);
  const fine = noise(2.1);
  const coarse = noise(4.8);
  const edge = noise(5);
  const pinhole = noise(3.2);
  const patch = noise(190);
  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width; x++) {
      const fromX = clamp(Math.round(x - offset.x - (y - height / 2) * offset.turn), 0, width - 1);
      const fromY = clamp(Math.round(y - offset.y + (x - width / 2) * offset.turn), 0, height - 1);
      const grain = (fine(x, y) * 0.6 + coarse(x, y) * 0.4 - 0.5) * 1.9 + (edge(x, y) - 0.5) * 0.34;
      const threshold = clamp(0.5 + grain, 0.08, 0.97);
      let amount = clamp((soft[fromY * width + fromX] - threshold) / 0.16 + 0.5);
      if (pinhole(x, y) > 0.99 - 0.08 * patch(x, y) ** 3) amount *= 0.25;
      amount *= 0.93 + 0.07 * patch(x, y);
      for (let channel = 0; channel < 3; channel++) {
        picture[(y * width + x) * 3 + channel] *= 1 - amount + amount * ink[channel];
      }
    }
  }
}

const rgb = (color) => Object.values(new Color(color).getRGB({}, SRGBColorSpace));
const paper = rgb(print.paper);
const picture = Float32Array.from({ length: width * height * 3 }, (_, i) => paper[i % 3] * 255);
const stencils = cutStencils();
drawLines(stencils.at(-1));
stencils.forEach((stencil, i) => layInk(picture, stencil, rgb(print.inks[i]), MISREGISTER[i]));
execFileSync('magick', ['-size', `${width}x${height}`, '-depth', '8', 'rgb:-', out], { input: Buffer.from(picture) });

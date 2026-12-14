#!/usr/bin/env node
/* draw.mjs: draw a subject as an SVG, in one of three styles.
 *
 *   node draw.mjs <line | manual | cutaway> <subject.mjs> <out.svg> [camera]
 *
 *   line      lines only, in three weights
 *   manual    a service-manual print: flat tones, one accent colour and one hard shadow
 *   cutaway   flat colour, one hard shadow and lines
 *
 * The subject file exports materials, cameras, build() and perhaps wall: valve.mjs is the example. The camera is
 * 'wide' unless named.
 */
import { writeFileSync } from 'node:fs';
import { Color, SRGBColorSpace, Vector3 } from 'three';
import { areaOf, contours, escapeText, joinSegments, pathData } from './paths.mjs';
import { cameraOf, CLEAR_LINE, createScene, CREASE_LINE, loadSubject, OUTLINE, visibleLines } from './scene.mjs';

// weights are the widths of creases, of edges that stand clear and of the outline, in a picture 1200 wide.
const STYLES = {
  line: { paper: '#ffffff', ink: '#1b2226', weights: [0.55, 1.05, 2.3] },
  manual: { paper: '#f4f1ea', ink: '#14303a', inkOnDark: '#9db4ba', weights: [0.6, 0.95, 2] },
  cutaway: { paper: '#f2f2ee', ink: '#20262b', inkOnDark: '#8b98a0', weights: [0.5, 0.9, 1.5] },
};
const SUN = new Vector3(-0.55, 0.75, 1.3).normalize();   // one hard light: soft light cut into flat tones looks like camouflage
const SHADE_BELOW = 0.2;
const SMALLEST = 24;   // square pixels; a smaller patch is dirt

const [styleName, subjectFile, out, cameraName = 'wide'] = process.argv.slice(2);
const style = STYLES[styleName];
if (!style || !out) {
  console.error('usage: draw.mjs <line | manual | cutaway> <subject.mjs> <out.svg> [camera]');
  process.exit(64);
}
const subject = await loadSubject(subjectFile);
const scene = createScene(subject.build(), cameraOf(subject, cameraName), subject.wall);
const { width, height } = scene;

const colorOf = (part) => (styleName === 'line' ? style.paper : subject.materials[part.material][styleName]);
const colorless = styleName !== 'line' && scene.parts.find((part) => !subject.materials[part.material]?.[styleName]);
if (colorless) throw new Error(`the material ${colorless.material} has no colour for ${styleName}`);
const isDark = (color) => new Color(color).getHSL({}, SRGBColorSpace).l < 0.28;

function flatColors() {
  const seen = [];
  for (let y = 0; y < height; y++) {
    for (let x = 0; x < width; x++) {
      const surface = scene.lookAt(x + 0.5, y + 0.5);
      const light = surface ? scene.lightOn(surface, SUN) : 1;
      seen.push({ color: surface?.part ? colorOf(surface.part) : null, isShaded: light < SHADE_BELOW, part: surface?.part });
    }
  }
  const region = (test) => {
    const loops = contours(seen.map((pixel) => (test(pixel) ? 1 : 0)), width, height, 0.5);
    const onPage = loops.map((loop) => loop.map(([x, y]) => [x + 0.5, y + 0.5]));
    return pathData(onPage.filter((loop) => areaOf(loop) > SMALLEST), { closed: true });
  };
  const colors = new Set(seen.map((pixel) => pixel.color).filter(Boolean));
  // The stroke closes the hairline gaps between neighbouring colours.
  const fills = [...colors].map((color) => `<path fill="${color}" stroke="${color}" stroke-width=".7" d="${region((pixel) => pixel.color === color)}"/>`);
  const shade = (opacity, test) => `<path fill="${style.ink}" fill-opacity="${opacity}" d="${region((pixel) => pixel.isShaded && test(pixel))}"/>`;
  return [...fills, shade(0.35, (pixel) => pixel.part), shade(0.16, (pixel) => !pixel.part)].join('\n');
}

function lines() {
  const visible = visibleLines(scene);
  const write = (weight, stroke, test = () => true) => {
    const segments = visible.filter((line) => line.weight === weight && test(line)).map((line) => line.segment);
    if (!segments.length) return '';
    return `<path stroke="${stroke}" stroke-width="${style.weights[weight] * width / 1200}" d="${pathData(joinSegments(segments))}"/>`;
  };
  const onDark = (line) => isDark(colorOf(line.part));
  return [
    '<g fill="none" stroke-linecap="round" stroke-linejoin="round">',
    write(CREASE_LINE, style.ink, (line) => !onDark(line)),
    write(CREASE_LINE, style.inkOnDark, onDark),
    write(CLEAR_LINE, style.ink),
    write(OUTLINE, style.ink),
    '</g>',
  ].join('\n');
}

function letterings() {
  return scene.letterings.filter((words) => scene.isVisible(words.at, 0.05)).map(({ text, size, color, at }) => {
    const centre = scene.project(at);
    const right = scene.project(at.clone().add(new Vector3(1, 0, 0)));
    const down = scene.project(at.clone().add(new Vector3(0, -1, 0)));
    const matrix = [right[0] - centre[0], right[1] - centre[1], down[0] - centre[0], down[1] - centre[1], ...centre];
    const fill = styleName === 'line' ? style.ink : color;
    return `<text transform="matrix(${matrix.map((v) => v.toFixed(3)).join(' ')})" font-size="${size}" dy=".35em" fill="${fill}">${escapeText(text)}</text>`;
  }).join('\n');
}

writeFileSync(out, `<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 ${width} ${height}" font-family="Arial Narrow, Arial, sans-serif" font-weight="600" text-anchor="middle">
<rect width="${width}" height="${height}" fill="${style.paper}"/>
${styleName === 'line' ? '' : flatColors()}
${lines()}
${letterings()}
</svg>
`);

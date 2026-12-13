/* valve.mjs: the example subject, a lever ball valve in a 22 mm copper pipe clipped to a wall. */
import { circle, extrude, lathe, part, polygon, roundRect, tube } from './shapes.mjs';

const AXIS = 45;   // mm from the wall to the middle of the pipe

// One colour for each style. The manual style keeps to near-white, one mid tone and one accent.
export const materials = {
  copper: { manual: '#c9a08a', cutaway: '#c9764a' },
  brass: { manual: '#fffdf8', cutaway: '#d9b25f' },
  steel: { manual: '#e3e7e5', cutaway: '#c9ced1' },
  grip: { manual: '#d8431f', cutaway: '#c8321f' },
};

// eye and target in mm, fov in degrees, size in pixels. The eye stays level: target only slides the picture.
export const cameras = {
  wide: { eye: [330, 210, 820], target: [30, -25, 40], fov: 15, size: [1200, 900] },
  phone: { eye: [330, 210, 820], target: [25, -25, 40], fov: 15, size: [780, 900] },
};

export const wall = 0;   // z of the surface behind, which takes the shadow

export function build() {
  const clip = circle(15);
  clip.holes.push(circle(11));
  const turnedOnPipe = { move: [0, 0, AXIS] };
  const body = [[0, -52], [14.5, -52], [14.5, -36], [17, -36], [17, -20], [21, -13], [21, 13], [17, 20], [17, 36], [14.5, 36], [14.5, 52], [0, 52]];

  return [
    tube('copper', [[0, -300, AXIS], [0, 300, AXIS]], 11),
    part('brass', lathe(body), turnedOnPipe),
    ...[-27, 27].map((y) => part('brass', extrude(polygon(6, 20.5), -8, 8), { turn: [-90, 0, 0], move: [0, y, AXIS] })),
    part('brass', extrude(circle(10), 60, 76)),
    part('brass', extrude(polygon(6, 9), 76, 82)),
    part('steel', extrude(circle(4), 82, 92)),
    part('steel', extrude(roundRect(118, 22, 9, 42, 0), 84, 87)),
    part('grip', extrude(roundRect(76, 25, 10, 66, 0), 81.5, 89.5)),
    part('steel', extrude(polygon(6, 6.4), 87, 92.5)),
    part('steel', extrude(clip, -8, 8), { turn: [-90, 0, 0], move: [0, -100, AXIS] }),
    part('steel', extrude(circle(4.5), 0, 31), { move: [0, -100, 0] }),
    part('steel', extrude(roundRect(64, 18, 4), 0, 3), { move: [0, -100, 0] }),
    ...[-24, 24].map((x) => part('steel', extrude(circle(4.6), 3, 5.4), { move: [x, -100, 0], marks: [[[-3, 1, 5.5], [3, -1, 5.5]]] })),
  ];
}

// For print.mjs: how much yellow, red and blue to lay on each material.
export const print = {
  paper: '#f6f4ec',
  inks: ['#ffc414', '#e83e28', '#14345c'],
  coverage({ material, window }) {
    const shade = window > 0.5 ? 0 : 1 - window * 2;
    switch (material) {
      case 'copper': return [1, 0.55, shade];
      case 'brass': return [1, 0, shade];
      case 'steel': return [0, 0, shade];
      case 'grip': return [0, 1, shade];
      default: return [0, 0, window ? 0 : 1];
    }
  },
};

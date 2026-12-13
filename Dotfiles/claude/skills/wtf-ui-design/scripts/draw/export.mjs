#!/usr/bin/env node
/* export.mjs: write a subject's parts as an OBJ file, for Blender.
 *
 *   node export.mjs <subject.mjs> <out.obj>
 */
import { writeFileSync } from 'node:fs';
import { Group, Mesh, MeshBasicMaterial } from 'three';
import { OBJExporter } from 'three/addons/exporters/OBJExporter.js';
import { loadSubject } from './scene.mjs';

const [subjectFile, out] = process.argv.slice(2);
if (!out) {
  console.error('usage: export.mjs <subject.mjs> <out.obj>');
  process.exit(64);
}
const { build } = await loadSubject(subjectFile);
const group = new Group();
for (const { material, geometry } of build().filter((item) => item.geometry)) {
  geometry.deleteAttribute('normal');   // Blender works out its own once the corners are rounded
  geometry.deleteAttribute('uv');
  const mesh = new Mesh(geometry, new MeshBasicMaterial({ name: material }));
  mesh.name = material;
  group.add(mesh);
}
writeFileSync(out, new OBJExporter().parse(group));

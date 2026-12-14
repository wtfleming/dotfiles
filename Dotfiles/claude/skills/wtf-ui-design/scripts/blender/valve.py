"""valve.py: the valve of draw/valve.mjs as a realistic render.

    node draw/export.mjs draw/valve.mjs valve.obj
    blender -b --factory-startup --python-exit-code 1 -P blender/valve.py -- valve.obj valve.png [final]
"""
import os
import sys

import bpy

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import studio

model, out, *rest = sys.argv[sys.argv.index('--') + 1:]
target = (0.03, -0.045, -0.02)

studio.empty_scene()
studio.import_subject(model, {
    'copper': studio.material('copper', (0.72, 0.30, 0.16), metallic=1, roughness=0.28, unevenness=0.05),
    'brass': studio.material('brass', (0.66, 0.44, 0.16), metallic=1, roughness=0.32, unevenness=0.1),
    'steel': studio.material('steel', (0.55, 0.56, 0.57), metallic=1, roughness=0.35, unevenness=0.05),
    'grip': studio.material('grip', (0.50, 0.03, 0.015), roughness=0.4, unevenness=0.1),
})
bpy.ops.mesh.primitive_plane_add(size=4, rotation=(1.5708, 0, 0))
bpy.context.object.data.materials.append(studio.material('plaster', (0.55, 0.54, 0.50), roughness=0.9, unevenness=0.3))
studio.window_light(target, reach=0.25)
studio.level_camera(eye=(0.30, -0.80, 0.17), target=target, lens=110)
studio.render(os.path.abspath(out), final='final' in rest)

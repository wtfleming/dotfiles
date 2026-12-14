"""studio.py: what every Blender render needs. A scene script imports it and runs as

    blender -b --factory-startup --python-exit-code 1 -P scene.py -- <its own arguments>

Metres: x to the right, y away from the viewer, z up. valve.py is the example.
"""
import math

import bpy
from mathutils import Vector

DRAFT = {'samples': 50, 'width': 900}
FINAL = {'samples': 300, 'width': 1800}


def empty_scene():
    bpy.ops.wm.read_factory_settings(use_empty=True)
    scene = bpy.context.scene
    scene.render.engine = 'CYCLES'
    scene.cycles.use_denoising = True
    scene.view_settings.view_transform = 'AgX'
    scene.view_settings.look = 'AgX - Medium High Contrast'

    cycles = bpy.context.preferences.addons['cycles'].preferences
    for kind in ('OPTIX', 'CUDA', 'METAL', 'HIP', 'ONEAPI'):
        try:
            cycles.compute_device_type = kind
        except TypeError:   # this build of Blender does not know that kind
            continue
        cycles.get_devices()
        graphics_cards = [device for device in cycles.devices if device.type == kind]
        if graphics_cards:
            for device in cycles.devices:
                device.use = device.type == kind
            scene.cycles.device = 'GPU'
            break


def material(name, color, metallic=0.0, roughness=0.5, unevenness=0.0):
    """color is linear red, green, blue from 0 to 1. unevenness roughens the surface a little: try 0.1."""
    made = bpy.data.materials.new(name)
    made.use_nodes = True
    nodes = made.node_tree.nodes
    surface = nodes['Principled BSDF']
    surface.inputs['Base Color'].default_value = (*color, 1)
    surface.inputs['Metallic'].default_value = metallic
    surface.inputs['Roughness'].default_value = roughness
    if unevenness:
        noise = nodes.new('ShaderNodeTexNoise')
        noise.inputs['Scale'].default_value = 90
        noise.inputs['Detail'].default_value = 8
        bump = nodes.new('ShaderNodeBump')
        bump.inputs['Strength'].default_value = unevenness
        bump.inputs['Distance'].default_value = 0.001
        position = nodes.new('ShaderNodeNewGeometry')
        links = made.node_tree.links
        links.new(position.outputs['Position'], noise.inputs['Vector'])
        links.new(noise.outputs[0], bump.inputs['Height'])
        links.new(bump.outputs['Normal'], surface.inputs['Normal'])
    return made


def import_subject(path, materials, edge=0.0004):
    """Bring in a file written by draw/export.mjs. Its edges are rounded by `edge` metres, so that they catch light."""
    bpy.ops.wm.obj_import(filepath=path, global_scale=0.001)
    for part in bpy.context.selected_objects:
        name = part.data.materials[0].name
        part.data.materials[0] = materials[name.split('.')[0]]
        weld = part.modifiers.new('weld', 'WELD')
        weld.merge_threshold = 0.00001
        bevel = part.modifiers.new('bevel', 'BEVEL')
        bevel.width = edge
        bevel.segments = 3
        bevel.angle_limit = math.radians(35)
        bevel.harden_normals = True   # keeps the flat faces flat
        part.data.shade_smooth()


def _aim(thing, target):
    direction = Vector(target) - thing.location
    thing.rotation_euler = direction.to_track_quat('-Z', 'Y').to_euler()


def _area_light(location, target, size, watts, color):
    light = bpy.data.lights.new('light', 'AREA')
    light.size = size
    light.energy = watts
    light.color = color
    holder = bpy.data.objects.new('light', light)
    holder.location = location
    bpy.context.scene.collection.objects.link(holder)
    _aim(holder, target)


def window_light(target, reach):
    """Soft light from the left, a weak cool fill from the right, and a dim room. reach is the subject's size in metres."""
    x, y, z = target
    _area_light((x - 2.2 * reach, y - 2.2 * reach, z + 1.8 * reach), target, 1.6 * reach, 150 * reach ** 2, (1, 0.94, 0.86))
    _area_light((x + 3 * reach, y - 2 * reach, z + reach), target, 3 * reach, 20 * reach ** 2, (0.8, 0.88, 1))
    world = bpy.data.worlds.new('room')
    world.use_nodes = True
    background = world.node_tree.nodes['Background']
    background.inputs['Color'].default_value = (0.5, 0.55, 0.6, 1)
    background.inputs['Strength'].default_value = 0.35
    bpy.context.scene.world = world


def level_camera(eye, target, lens=85, fstop=16):
    """Looks level and slides the picture to the target, so uprights stay upright. Focused on the target."""
    camera = bpy.data.cameras.new('camera')
    camera.lens = lens
    holder = bpy.data.objects.new('camera', camera)
    holder.location = eye
    bpy.context.scene.collection.objects.link(holder)
    bpy.context.scene.camera = holder
    _aim(holder, (target[0], target[1], eye[2]))
    distance = math.hypot(target[0] - eye[0], target[1] - eye[1])
    camera.shift_y = (target[2] - eye[2]) / distance * lens / camera.sensor_width
    camera.dof.use_dof = True
    camera.dof.focus_distance = distance
    camera.dof.aperture_fstop = fstop


def render(out, final=False, shape=(4, 3)):
    """Saves a PNG: small and quick, or large and clean when final."""
    quality = FINAL if final else DRAFT
    scene = bpy.context.scene
    scene.cycles.samples = quality['samples']
    scene.render.resolution_x = quality['width']
    scene.render.resolution_y = quality['width'] * shape[1] // shape[0]
    scene.render.filepath = out
    bpy.ops.render.render(write_still=True)

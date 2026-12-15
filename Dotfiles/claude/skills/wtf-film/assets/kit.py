"""kit.py: what a Blender film needs. film.py imports it, builds everything once, then ends with kit.run(SHOTS).

  blender -b --factory-startup --python-exit-code 1 -P film.py -- [--list] [--frames 0-40,96] [--part 0/3]
                                                                  [--scale 50] [--size 1920x1080] [--out frames]
  ... -- --rehearse     draws nothing: checks what watch() and acts() name, and writes sounds.json from sound()
                        and say()

A shot is (name, frames, function). The function gets (i, n): the frame within the shot, and the shot's length.
Before each frame the scene goes back to how film.py built it, so a frame depends only on its number and any
process can render any frame. What goes back: position, rotation, scale, visibility, materials and their unlinked
node values, words, lights, camera. What does not: mesh points. Set those on every frame that shows the mesh.

x to the right, y away from the viewer, z up. Colours are "#rrggbb". The toon look shows them exactly; the lit
look runs everything, words too, through a film-like curve that softens them.
"""
import argparse
import json
import math
import os
import random
import sys
from math import cos, pi, radians, sin

import bmesh
import bpy
from mathutils import Matrix, Vector

_p = argparse.ArgumentParser(prog="film.py")
_p.add_argument("--out", default="frames")
_p.add_argument("--frames", default="")
_p.add_argument("--part", default="0/1")
_p.add_argument("--scale", type=int, default=100)
_p.add_argument("--size", default="1920x1080")
_p.add_argument("--list", action="store_true")
_p.add_argument("--rehearse", action="store_true")
args = _p.parse_args(sys.argv[sys.argv.index("--") + 1:] if "--" in sys.argv else [])

if args.scale < 1:
    _p.error("--scale is a percentage, 1 or more: %d" % args.scale)

W, H = (int(v) for v in args.size.split("x"))
UNIT = 9.0                 # words are laid out in a frame 9 units high, centred on 0, 0
WIDE = UNIT * W / H        # and this many wide: 16 for 16:9
frame = 0                  # the film's frame number, for anything that runs across shots

bpy.ops.wm.read_factory_settings(use_empty=True)
scene = bpy.context.scene
_link = scene.collection.objects.link
cam = bpy.data.objects.new("camera", bpy.data.cameras.new("camera"))
_link(cam)
scene.camera = cam
cam.data.clip_start, cam.data.clip_end = 0.1, 6000
cam.location, cam.rotation_euler, cam.data.lens = (0, -10, 0), (pi / 2, 0, 0), 35

# Words live in a scene of their own, laid over the picture, so glow, depth of field and impact() never touch them.
_over = bpy.data.scenes.new("words")
_ocam = bpy.data.objects.new("words camera", bpy.data.cameras.new("words camera"))
_over.collection.objects.link(_ocam)
_over.camera = _ocam
_ocam.data.type = "ORTHO"
_ocam.data.ortho_scale = max(WIDE, UNIT)
_ocam.location = (0, 0, 50)


def start(look="toon", fps=24, samples=16, glow=0.5):
    """look "toon": flat colours exactly as written. "lit": real lights and surfaces, film-like contrast.
    glow blooms anything brighter than white; 0 turns it off."""
    for s in (scene, _over):
        s.render.engine = "BLENDER_EEVEE"
        s.render.resolution_x, s.render.resolution_y = W, H
        s.render.resolution_percentage = args.scale
        s.render.fps = fps
        s.eevee.taa_render_samples = samples
        s.view_settings.view_transform = "Standard" if look == "toon" else "AgX"
    scene.render.image_settings.file_format = "PNG"
    _over.render.film_transparent = True
    if look == "lit":
        scene.eevee.use_raytracing = True

    tree = bpy.data.node_groups.new("comp", "CompositorNodeTree")
    tree.interface.new_socket(name="Image", in_out="OUTPUT", socket_type="NodeSocketColor")
    scene.compositing_node_group = tree
    picture, words = tree.nodes.new("CompositorNodeRLayers"), tree.nodes.new("CompositorNodeRLayers")
    words.scene = _over
    bloom, over, out = (tree.nodes.new(k) for k in ("CompositorNodeGlare", "CompositorNodeAlphaOver", "NodeGroupOutput"))
    for name, value in (("Type", "Bloom"), ("Threshold", 1.05), ("Strength", glow), ("Size", 0.55)):
        bloom.inputs[name].default_value = value
    bloom.mute = not glow
    tree.links.new(picture.outputs["Image"], bloom.inputs["Image"])
    tree.links.new(bloom.outputs["Image"], over.inputs["Background"])
    tree.links.new(words.outputs["Image"], over.inputs["Foreground"])
    tree.links.new(over.outputs[0], out.inputs[0])


# ---------------------------------------------------------------- colour and surfaces
def rgb(h, a=1.0):
    h = h.lstrip("#")
    lin = lambda c: c / 12.92 if c <= 0.04045 else ((c + 0.055) / 1.055) ** 2.4
    return tuple(lin(int(h[i:i + 2], 16) / 255) for i in (0, 2, 4)) + (a,)


def _nodes(thing):
    thing.use_nodes = True
    thing.node_tree.nodes.clear()
    return thing.node_tree


def _emission(mat, nt, colour, alpha, strength):
    out, em = nt.nodes.new("ShaderNodeOutputMaterial"), nt.nodes.new("ShaderNodeEmission")
    em.name = "Emission"
    em.inputs["Strength"].default_value = strength
    if isinstance(colour, bpy.types.NodeSocket):
        nt.links.new(colour, em.inputs["Color"])
    else:
        em.inputs["Color"].default_value = colour
    if alpha is None:
        nt.links.new(em.outputs[0], out.inputs["Surface"])
        return mat
    mix = nt.nodes.new("ShaderNodeMixShader")
    mix.name = "Mix"
    mix.inputs[0].default_value = alpha
    nt.links.new(nt.nodes.new("ShaderNodeBsdfTransparent").outputs[0], mix.inputs[1])
    nt.links.new(em.outputs[0], mix.inputs[2])
    nt.links.new(mix.outputs[0], out.inputs["Surface"])
    mat.surface_render_method = "BLENDED"
    return mat


def flat(colour, strength=1.0, alpha=None):
    """One colour, no light. strength over 1 glows. Give an alpha, even 1, to anything that will fade."""
    mat = bpy.data.materials.new("flat")
    return _emission(mat, _nodes(mat), rgb(colour), alpha, strength)


def toon(shade, base, light, key=(-0.45, -0.6, 0.66)):
    """Three flat tones, picked by how far the surface turns towards the key direction."""
    mat = bpy.data.materials.new("toon")
    nt = _nodes(mat)
    dot, ramp = nt.nodes.new("ShaderNodeVectorMath"), nt.nodes.new("ShaderNodeValToRGB")
    dot.operation = "DOT_PRODUCT"
    dot.inputs[1].default_value = Vector(key).normalized()
    nt.links.new(nt.nodes.new("ShaderNodeNewGeometry").outputs["Normal"], dot.inputs[0])
    tones = ramp.color_ramp
    tones.interpolation = "CONSTANT"
    tones.elements.remove(tones.elements[1])
    tones.elements[0].position, tones.elements[0].color = 0.0, rgb(shade)
    tones.elements.new(0.3).color = rgb(base)
    tones.elements.new(0.62).color = rgb(light)
    nt.links.new(dot.outputs["Value"], ramp.inputs[0])
    return _emission(mat, nt, ramp.outputs["Color"], None, 1.0)


def surface(colour, rough=0.5, metal=0.0, uneven=0.0, grain=8.0):
    """A real material for the lit look. uneven, about 0.1, breaks up the shine; grain is how fine it is."""
    mat = bpy.data.materials.new("surface")
    mat.use_nodes = True
    nt = mat.node_tree
    body = nt.nodes["Principled BSDF"]
    body.inputs["Base Color"].default_value = rgb(colour)
    body.inputs["Roughness"].default_value = rough
    body.inputs["Metallic"].default_value = metal
    if uneven:
        noise, bump = nt.nodes.new("ShaderNodeTexNoise"), nt.nodes.new("ShaderNodeBump")
        noise.inputs["Scale"].default_value = grain
        bump.inputs["Strength"].default_value = uneven
        nt.links.new(nt.nodes.new("ShaderNodeTexCoord").outputs["Object"], noise.inputs["Vector"])
        nt.links.new(noise.outputs[0], bump.inputs["Height"])
        nt.links.new(bump.outputs["Normal"], body.inputs["Normal"])
    return mat


def mist(colour, thick=0.6):
    """For a Cloud in the lit look: lit like a surface, but see-through where it turns away, so it has no hard rim."""
    mat = surface(colour, rough=1.0)
    nt = mat.node_tree
    facing, power = nt.nodes.new("ShaderNodeLayerWeight"), nt.nodes.new("ShaderNodeMath")
    power.operation = "MULTIPLY_ADD"   # Facing is 0 head on and 1 at the rim
    power.inputs[1].default_value, power.inputs[2].default_value, power.use_clamp = -1.25 * thick, thick, True
    nt.links.new(facing.outputs["Facing"], power.inputs[0])
    nt.links.new(power.outputs[0], nt.nodes["Principled BSDF"].inputs["Alpha"])
    mat.surface_render_method = "BLENDED"
    mat.use_transparency_overlap = False
    return mat


def paint(mat, colour=None, strength=None, alpha=None):
    """Change a flat() material for this frame."""
    nodes = mat.node_tree.nodes
    if colour is not None:
        nodes["Emission"].inputs["Color"].default_value = rgb(colour)
    if strength is not None:
        nodes["Emission"].inputs["Strength"].default_value = strength
    if alpha is not None:
        nodes["Mix"].inputs[0].default_value = alpha


def sky(*stops):
    """Colours by height: sky((0, "#ffc058"), (0.3, "#c21a2c"), (1, "#2a0a2e")). 0 is the horizon, 1 straight up."""
    world = bpy.data.worlds.new("sky")
    scene.world = world
    nt = _nodes(world)
    coord, sep = nt.nodes.new("ShaderNodeTexCoord"), nt.nodes.new("ShaderNodeSeparateXYZ")
    ramp, back = nt.nodes.new("ShaderNodeValToRGB"), nt.nodes.new("ShaderNodeBackground")
    back.name = "Sky"
    nt.links.new(coord.outputs["Generated"], sep.inputs[0])
    nt.links.new(sep.outputs[2], ramp.inputs[0])
    tones = ramp.color_ramp
    tones.elements.remove(tones.elements[1])
    tones.elements[0].position, tones.elements[0].color = stops[0][0], rgb(stops[0][1])
    for at, colour in stops[1:]:
        tones.elements.new(at).color = rgb(colour)
    flash, mix = nt.nodes.new("ShaderNodeBackground"), nt.nodes.new("ShaderNodeMixShader")
    flash.name, mix.name = "Flash", "Mix"
    mix.inputs[0].default_value = 0
    nt.links.new(ramp.outputs["Color"], back.inputs["Color"])
    nt.links.new(back.outputs[0], mix.inputs[1])
    nt.links.new(flash.outputs[0], mix.inputs[2])
    nt.links.new(mix.outputs[0], nt.nodes.new("ShaderNodeOutputWorld").inputs["Surface"])


def flash(colour="#ffffff", amount=1.0):
    """Blend the whole sky towards one colour for this frame."""
    nodes = scene.world.node_tree.nodes
    nodes["Flash"].inputs["Color"].default_value = rgb(colour)
    nodes["Mix"].inputs[0].default_value = amount


def impact(mat, ground):
    """One hard graphic frame: everything in mat, on ground. Check the film with flash-check.mjs if you use it."""
    scene.view_layers[0].material_override = mat
    flash(ground)


def lamp(at, towards, size, watts, colour="#ffffff"):
    """An area light for the lit look. Large and near is soft; small or far is hard."""
    data = bpy.data.lights.new("lamp", "AREA")
    data.size, data.energy, data.color = size, watts, rgb(colour)[:3]
    ob = bpy.data.objects.new("lamp", data)
    _link(ob)
    ob.location = at
    ob.rotation_euler = (Vector(towards) - Vector(at)).to_track_quat("-Z", "Y").to_euler()
    return ob


# ---------------------------------------------------------------- shapes
# Every shape takes mat, then parent=, loc=, rot= (degrees) and line= (a black outline this thick; toon look).
_line = None


def _add(name, data, mat, parent=None, loc=(0, 0, 0), rot=(0, 0, 0), line=0.0):
    global _line
    ob = bpy.data.objects.new(name, data)
    _link(ob)
    data.materials.append(mat)
    if line:
        if _line is None:
            _line = flat("#000000")
            _line.use_backface_culling = True
        data.materials.append(_line)
        hull = ob.modifiers.new("line", "SOLIDIFY")   # a shell turned inside out: only its far side shows
        hull.thickness, hull.offset, hull.material_offset = line, 1, 1
        hull.use_flip_normals, hull.use_rim, hull.use_even_offset = True, False, True
    ob.parent = parent
    ob.location = loc
    ob.rotation_euler = [radians(a) for a in rot]
    return ob


def _mesh(name, bm, mat, **at):
    data = bpy.data.meshes.new(name)
    bmesh.ops.recalc_face_normals(bm, faces=bm.faces[:])
    bm.to_mesh(data)
    bm.free()
    return _add(name, data, mat, **at)


def joint(parent=None, loc=(0, 0, 0)):
    """An empty to hang parts on: turn it and everything below it turns."""
    ob = bpy.data.objects.new("joint", None)
    _link(ob)
    ob.parent, ob.location = parent, loc
    return ob


def box(size, mat, bevel=0.0, top=(1, 1), **at):
    """top scales the upper end, for tapered blocks. Bevel everything a little: a razor edge says computer."""
    bm = bmesh.new()
    for v in bmesh.ops.create_cube(bm, size=1.0)["verts"]:
        k = top if v.co.z > 0 else (1, 1)
        v.co = (v.co.x * size[0] * k[0], v.co.y * size[1] * k[1], v.co.z * size[2])
    if bevel:
        bmesh.ops.bevel(bm, geom=bm.edges[:], offset=bevel, segments=2, affect="EDGES")
    return _mesh("box", bm, mat, **at)


def ball(r, mat, **at):
    bm = bmesh.new()
    bmesh.ops.create_uvsphere(bm, u_segments=40, v_segments=24, radius=r)
    for f in bm.faces:
        f.smooth = True
    return _mesh("ball", bm, mat, **at)


def _curve(points, sub):
    """Points along a smooth curve through the given ones, sub to each stretch."""
    p = [points[0] * 2 - points[1], *points, points[-1] * 2 - points[-2]]
    return [0.5 * (2 * b + (c - a) * t + (2 * a - 5 * b + 4 * c - d) * t * t + (3 * b - a - 3 * c + d) * t ** 3)
            for a, b, c, d in zip(p, p[1:], p[2:], p[3:]) for t in (s / sub for s in range(sub))] + [points[-1]]


def loft(rings, mat, power=2.6, seg=24, sub=1, **at):
    """A body through rings of (z, half width, half depth[, y offset[, x offset]]), bottom to top.
    power 2 is round, higher is boxier. This is what stops a figure from looking built out of boxes.
    sub=8 curves the profile through the rings; two rings close together then keep a corner. Use it in the lit look."""
    bm, made, e = bmesh.new(), [], 2.0 / power
    for z, hx, hy, yo, xo in _curve([Vector((*ring, 0, 0)[:5]) for ring in rings], sub):
        hx, hy = max(hx, 0.001), max(hy, 0.001)
        ring = []
        for k in range(seg):
            c, s = cos(2 * pi * k / seg), sin(2 * pi * k / seg)
            ring.append(bm.verts.new((xo + hx * math.copysign(abs(c) ** e, c), yo + hy * math.copysign(abs(s) ** e, s), z)))
        made.append(ring)
    _skin(bm, made)
    return _mesh("loft", bm, mat, **at)


def _skin(bm, rings):
    for a, b in zip(rings, rings[1:]):
        for k in range(len(a)):
            n = (k + 1) % len(a)
            bm.faces.new((a[k], a[n], b[n], b[k])).smooth = True
    for cap in (bm.faces.new(rings[0][::-1]), bm.faces.new(rings[-1])):
        for edge in cap.edges:
            edge.smooth = False


def plate(points, thick, mat, bevel=0.0, **at):
    """A polygon of (x, z) points, facing the viewer, this thick."""
    bm = bmesh.new()
    front = [bm.verts.new((x, -thick / 2, z)) for x, z in points]
    back = [bm.verts.new((x, thick / 2, z)) for x, z in points]
    bm.faces.new(front)
    bm.faces.new(back[::-1])
    for k in range(len(points)):
        n = (k + 1) % len(points)
        bm.faces.new((front[k], back[k], back[n], front[n]))
    if bevel:
        bmesh.ops.bevel(bm, geom=bm.edges[:], offset=bevel, segments=2, affect="EDGES")
    return _mesh("plate", bm, mat, **at)


def tube(points, r, mat, seg=16, sub=12, **at):
    """A hose, cable, branch or tail along a smooth curve through points."""
    path = _curve([Vector(q) for q in points], sub)
    bm, rings, side = bmesh.new(), [], None
    for i, q in enumerate(path):
        along = (path[min(i + 1, len(path) - 1)] - path[max(i - 1, 0)]).normalized()
        if side is None:
            side = (Vector((0, 0, 1)) if abs(along.z) < 0.9 else Vector((1, 0, 0))).cross(along).normalized()
        else:
            side = (side - along * side.dot(along)).normalized()   # carried along, so the tube never twists
        up = along.cross(side)
        rings.append([bm.verts.new(q + (side * cos(2 * pi * k / seg) + up * sin(2 * pi * k / seg)) * r) for k in range(seg)])
    _skin(bm, rings)
    return _mesh("tube", bm, mat, **at)


def label(body, size, mat, font=None, parent=None, loc=(0, 0, 0), facing="front"):
    """Lettering on a thing in the scene. facing: front (towards the viewer), back, left, right or up."""
    ob = _words(body, size, mat, font, "CENTER")
    _link(ob)
    ob.parent, ob.location = parent, loc
    ob.rotation_euler = [radians(a) for a in {"front": (90, 0, 0), "back": (90, 0, 180), "left": (90, 0, -90),
                                              "right": (90, 0, 90), "up": (0, 0, 0)}[facing]]
    return ob


class Cloud:
    """Smoke, dust or steam as one lump. Separate balls always read as stacked balls; these melt together.
    Each frame: cloud.set([((x, y, z), radius), ...]). Anything not set this frame is not drawn."""
    made = []

    def __init__(self, mat, detail=0.35):
        data = bpy.data.metaballs.new("cloud%d" % len(Cloud.made))
        data.resolution = data.render_resolution = detail
        data.threshold = 0.1
        self.ob = _add("cloud%d" % len(Cloud.made), data, mat)   # its own name, or Blender melts all clouds into one
        self.ob.hide_render = True
        Cloud.made.append(self)

    def set(self, puffs):
        parts = self.ob.data.elements
        parts.clear()
        for at, r in puffs:
            if r > 0:
                part = parts.new()
                part.co, part.radius = at, r * 1.4
        self.ob.hide_render = not len(parts)


# ---------------------------------------------------------------- words over the picture
def _words(body, size, mat, font, align, bold=0.0):
    data = bpy.data.curves.new("words", "FONT")
    data.body, data.size, data.align_x, data.offset = body, size, align, bold
    if font:
        data.font = bpy.data.fonts.load(font, check_existing=True)
    data.materials.append(mat)
    return bpy.data.objects.new("words", data)


def words(body, x, y, size, mat, font=None, align="LEFT", bold=0.0, stretch=1.0, layer=2):
    """Lettering over the picture, hidden until show(). x, y is the left (or centre, right) end of the baseline."""
    ob = _words(body, size, mat, font, align, bold)
    _over.collection.objects.link(ob)
    ob.location, ob.scale.x, ob.hide_render = (x, y, layer), stretch, True
    return ob


def panel(x0, y0, x1, y1, mat, layer=1):
    """A flat rectangle over the picture, for a title card or behind a caption. Hidden until show()."""
    data = bpy.data.meshes.new("panel")
    data.from_pydata([(x0, y0, 0), (x1, y0, 0), (x1, y1, 0), (x0, y1, 0)], [], [(0, 1, 2, 3)])
    data.materials.append(mat)
    ob = bpy.data.objects.new("panel", data)
    _over.collection.objects.link(ob)
    ob.location, ob.hide_render = (0, 0, layer), True
    return ob


def _lens():
    """The camera's inverse matrix, and what turns x / depth into the units words() uses."""
    return cam.matrix_world.inverted(), max(WIDE, UNIT) * cam.data.lens / cam.data.sensor_width


def on_screen(point):
    """Where a point in the scene lands, in the units words() uses, so a caption can follow a thing."""
    bpy.context.view_layer.update()
    into, k = _lens()
    c = into @ Vector(point)
    return c.x * k / -c.z, c.y * k / -c.z


# ---------------------------------------------------------------- acting and camera
def show(*things, on=True):
    """Show or hide things and everything hung on them."""
    for ob in things:
        for part in (ob, *ob.children_recursive):
            part.hide_render = not on


def hide(*things):
    show(*things, on=False)


def ease(t):
    t = max(0.0, min(1.0, t))
    return t * t * (3 - 2 * t)


def settle(t):
    t = max(0.0, min(1.0, t))
    return 1 - (1 - t) ** 3


def strike(t):
    return max(0.0, min(1.0, t)) ** 3


def keys(i, *marks):
    """The value at frame i. marks are (frame, value[, how it gets there]): keys(i, (0, 0), (8, -10), (14, 70, strike)).
    A value is a number, or a tuple of them for a whole pose. The way there is ease unless you name another."""
    if i <= marks[0][0]:
        return marks[0][1]
    for a, b in zip(marks, marks[1:]):
        if i < b[0]:
            t = (b[2] if len(b) > 2 else ease)((i - a[0]) / (b[0] - a[0]))
            if isinstance(a[1], (tuple, list)):
                return tuple(p + (q - p) * t for p, q in zip(a[1], b[1]))
            return a[1] + (b[1] - a[1]) * t
    return marks[-1][1]


def turn(ob, x=0.0, y=0.0, z=0.0):
    ob.rotation_euler = (radians(x), radians(y), radians(z))


def look(eye, at, lens=35, roll=0.0, shake=0.0, fstop=None, focus=None):
    """Point the camera. lens: 24 wide and dramatic, 35 to 50 natural, 85 for objects. fstop blurs what is not at focus."""
    eye, at = Vector(eye), Vector(at)
    if shake:
        r = random.Random(frame * 7 + 1)
        jolt = lambda: Vector([r.uniform(-1, 1) for _ in range(3)]) * shake
        eye, at = eye + jolt(), at + jolt()
    cam.location = eye
    cam.rotation_euler = (at - eye).to_track_quat("-Z", "Y").to_euler()
    cam.rotation_euler.rotate_axis("Z", radians(roll))
    cam.data.lens = lens
    cam.data.dof.use_dof = fstop is not None
    if fstop is not None:
        cam.data.dof.aperture_fstop = fstop
        cam.data.dof.focus_distance = (Vector(focus if focus is not None else at) - eye).length


# ---------------------------------------------------------------- rehearsal
_watched, _acting, _heard = {}, {}, []   # what the shot asked for on this frame
_lines, _captioned = {}, []              # voice.js, once a shot has asked for it; the lines whose words are up


def watch(**things):
    """In a shot: what the viewer must be able to see. watch(face=head, switch=switch). --rehearse fails where the
    frame cuts it, or where anything hides it: the set, a caption, or the figure's own arm. Watch the part that
    matters, such as a face, not a whole figure, and leave it out of a shot that hides it on purpose."""
    _watched.update(things)


def acts(**roots):
    """In an action shot: a figure that must keep changing pose. acts(robot=robot). --rehearse fails on a held pose."""
    _acting.update(roots)


def sound(kind, thing=None, **event):
    """On the frame a sound lands: if i == 28: sound("impact", switch, db=-3, weight=0.8). Its time is this frame's,
    and it is panned to where the thing (or a point) is on screen. The rest is as sfx.mjs takes it."""
    _heard.append((kind, thing, event))


def say(line, i):
    """A line voice.py has spoken: say("late", i - 12) starts it 12 frames into the shot, and frame - 90 on the film's
    frame 90, for a line that runs on over a cut. Returns what caption() shows, or None while nobody speaks."""
    if not _lines and os.path.exists("voice.js"):
        with open("voice.js", encoding="utf-8") as f:
            _lines.update(json.loads(f.read().partition("=")[2]))
    if line not in _lines:
        raise KeyError("no line called %s in voice.js: is it in lines.json, and has voice.py run since?" % line)
    if i == 0:
        sound("voice", line=line)
    t = i / scene.render.fps
    if not 0 <= t < _lines[line]["seconds"]:
        return None
    k = max([0] + [k for k, piece in enumerate(_lines[line]["phrases"]) if piece[0][1] <= t])
    piece = _lines[line]["phrases"][k]
    return (line, frame - i), [w for w, _ in piece], sum(at <= t for _, at in piece) - 1   # a line may be said more than once


def caption(ob, said, spoken=None):
    """Put what say() returned into ob, which is words("", ...), and show it. spoken: a flat() for the word being said."""
    if not said:
        return
    saying, body, now = said
    _captioned.append(saying)
    ob.data.body = " ".join(body)
    show(ob)
    if spoken:
        if len(ob.data.materials) < 2:
            ob.data.materials.append(spoken)
        ob.material_slots[1].material = spoken
        start = len(" ".join(body[:now])) + (now > 0)
        for k, letter in enumerate(ob.data.body_format):
            letter.material_index = int(now >= 0 and start <= k < start + len(body[now]))


def _called(ob):
    """What film.py calls an object, or the nearest thing it hangs on that has a name there."""
    names = {}
    for name, value in vars(sys.modules["__main__"]).items():
        for item in value if isinstance(value, (list, tuple)) else (value,):
            item = item.ob if isinstance(item, Cloud) else item
            if isinstance(item, bpy.types.Object):
                names.setdefault(item.name, name)
    up = ob
    while up is not None:
        if up.name in names:
            return names[up.name]
        up = up.parent
    return ob.name


def _parts(thing):
    thing = thing.ob if isinstance(thing, Cloud) else thing
    return [o for o in (thing, *thing.children_recursive) if o.type != "EMPTY"]


def _points(ob, most=40):
    if ob.type != "MESH":
        return [Vector(c) for c in ob.bound_box]
    spots = ob.data.vertices
    return [spots[k].co for k in range(0, len(spots), max(1, len(spots) // most))]


def _see_through(ob):
    mat = ob.active_material
    if not mat or mat.surface_render_method != "BLENDED":
        return False
    fade = mat.node_tree.nodes.get("Mix")   # flat() with an alpha; at 1 it hides what is behind it
    return not fade or fade.inputs[0].default_value < 0.899   # Blender keeps 0.9 as 0.8999...


def _blocker(depsgraph, eye, at, own):
    """The object between the camera and a point, or None. See-through materials do not count."""
    way = at - eye
    left = way.length - 0.01
    way.normalize()
    start = eye.copy()
    for _ in range(50):
        hit, where, _n, _i, ob, _m = scene.ray_cast(depsgraph, start, way, distance=max(left, 0))
        if not hit:
            return None
        ob = ob.original
        if ob in own:
            return None
        if not ob.hide_render and not _see_through(ob):
            return ob
        left -= (where - start).length + 0.01
        start = where + way * 0.01
    return None


def _see(thing, depsgraph):
    """How much of a thing is outside the frame, how much of the rest is hidden, and by what."""
    own = [o for o in _parts(thing) if not o.hide_render]
    captions = []
    for ob in _over.objects:
        if ob.type in {"MESH", "FONT"} and not ob.hide_render and not _see_through(ob):
            corners = [ob.matrix_world @ Vector(c) for c in ob.bound_box]
            captions.append((min(c.x for c in corners), max(c.x for c in corners), min(c.y for c in corners), max(c.y for c in corners), ob))
    eye, total, seen, hidden, by = cam.matrix_world.translation, 0, 0, 0, {}
    into, k = _lens()
    for ob in own:
        for local in _points(ob):
            at = ob.matrix_world @ local
            c = into @ at
            total += 1
            if c.z >= 0:
                continue
            x, y = c.x * k / -c.z, c.y * k / -c.z
            if abs(x) > WIDE / 2 or abs(y) > UNIT / 2:
                continue
            seen += 1
            over = next((o for x0, x1, y0, y1, o in captions if x0 <= x <= x1 and y0 <= y <= y1), None)
            over = over or _blocker(depsgraph, eye, at, own)
            if over:
                hidden += 1
                by[over] = by.get(over, 0) + 1
    if not total:
        return 1, 0, None
    return 1 - seen / total, hidden / seen if seen else 0, max(by, key=by.get) if by else None


def _pose(root):
    """Where the corners of each part are, with the figure's own travel and turning taken out."""
    where, way, _ = root.matrix_world.decompose()
    back = way.inverted()
    return [back @ (o.matrix_world @ Vector(c) - where) for o in _parts(root) for c in o.bound_box]


def _rehearse(shots, starts):
    fps = scene.render.fps
    built, events, checked, faults, up = _Built(), [], 0, 0, {}
    global frame
    for (name, n, act), start in zip(shots, starts):
        bad, held, last = {}, {}, {}
        for i in range(n):
            built.restore()
            frame = start + i
            for asked in (_watched, _acting, _heard, _captioned):
                asked.clear()
            act(i, n)
            for saying in set(_captioned):
                up[saying] = up.get(saying, 0) + 1
            bpy.context.view_layer.update()
            _over.view_layers[0].update()
            for kind, thing, event in _heard:
                if thing is not None and "pan" not in event:
                    at = thing.matrix_world.translation if isinstance(thing, bpy.types.Object) else thing
                    event = {"pan": round(max(-1, min(1, on_screen(at)[0] / WIDE * 1.6)), 2), **event}
                events.append({"kind": kind, "at": round(frame / fps, 3), **event})
            for who, root in _acting.items():
                pose = _pose(root)
                size = 2 * max((p.length for p in pose), default=0)
                before = last.get(who)
                same = before and before[0] == i - 1 and max((a - b).length for a, b in zip(pose, before[1])) < 0.004 * size
                since = before[2] if same else i
                last[who] = (i, pose, since)
                if i - since > held.get(who, (0, 0))[1]:
                    held[who] = (since, i - since)
                checked += 1
            if i % 2 and n > 1 or not _watched:
                continue
            depsgraph = bpy.context.evaluated_depsgraph_get()
            for who, thing in _watched.items():
                cut, hidden, by = _see(thing, depsgraph)
                checked += 1
                for what, share, limit in (("outside the frame", cut, 0.25), ("hidden", hidden, 0.4)):
                    if share > limit:
                        bad.setdefault((who, what), []).append((i, share, by))
        # A quarter of a second in all, not in a row: a knife that leaves the frame at every step counts.
        for (who, what), rows in bad.items():
            if 2 * len(rows) >= min(fps / 4, n / 2):
                i, share, by = max(rows, key=lambda r: r[1])
                by = " by %s" % (repr(by.data.body) if by.type == "FONT" else _called(by)) if what == "hidden" else ""
                print("FAIL %s: %s is %s on %d of %d frames, worst at frame %d (%.2fs), %d%%%s"
                      % (name, who, what, min(2 * len(rows), n), n, start + i, (start + i) / fps, share * 100, by))
                faults += 1
        for who, (since, length) in held.items():
            if length >= fps / 3:
                print("FAIL %s: %s holds one pose for %d of %d frames, from frame %d (%.2fs)"
                      % (name, who, length + 1, n, start + since, (start + since) / fps))
                faults += 1
    for (line, _), count in up.items():
        last = math.ceil(_lines[line]["seconds"] * fps)
        if count < last - 1:
            print("FAIL %s: its caption is up for %d of its %d frames. A line that runs on over a cut is said in both shots, "
                  "counted from the film's frame: say(%r, frame - START)" % (line, count, last, line))
            faults += 1
    # Written even when empty, or the sounds of an older cut would be mixed into this one.
    with open("sounds.json", "w") as f:
        json.dump({"seconds": round(sum(n for _, n, _ in shots) / fps, 3), "events": events}, f, indent=1)
    print("REHEARSED sounds.json: %d sounds" % len(events))
    if not checked and not faults:
        print("REHEARSED nothing was checked: no shot calls watch() or acts()")
        sys.exit(2)
    print("REHEARSED faults: %d" % faults if faults else "REHEARSED everything watched stays in sight, and every action keeps moving")
    sys.exit(1 if faults else 0)


# ---------------------------------------------------------------- running
def _sockets():
    trees = [m.node_tree for m in bpy.data.materials if m.node_tree] + [w.node_tree for w in bpy.data.worlds if w.node_tree]
    for tree in trees:
        for node in tree.nodes:
            for socket in (*node.inputs, *(node.outputs if node.type in {"VALUE", "RGB"} else ())):
                if hasattr(socket, "default_value") and not socket.is_linked or node.type in {"VALUE", "RGB"}:
                    yield socket


def _keep(value):
    return tuple(value) if hasattr(value, "__len__") and not isinstance(value, str) else value


class _Built:
    """How film.py left the scene, to go back to before each frame."""

    def __init__(self):
        everything = [*scene.objects, *_over.objects]
        self.objects = [(o, _keep(o.location), tuple(o.rotation_euler), _keep(o.scale), o.hide_render,
                         [s.material for s in o.material_slots], o.data.body if o.type == "FONT" else None)
                        for o in everything]
        self.lamps = [(d, d.energy, _keep(d.color), getattr(d, "size", None)) for d in bpy.data.lights]   # only an area light has a size
        dof = cam.data.dof
        self.camera = (cam.data.lens, dof.use_dof, dof.aperture_fstop, dof.focus_distance)
        self.values = [(s, _keep(s.default_value)) for s in _sockets()]

    def restore(self):
        for o, loc, rot, scale, hidden, mats, body in self.objects:
            o.location, o.rotation_euler, o.scale, o.hide_render = loc, rot, scale, hidden
            for slot, mat in zip(o.material_slots, mats):
                if slot.material != mat:
                    slot.material = mat
            if body is not None and o.data.body != body:
                o.data.body = body
        for d, energy, colour, size in self.lamps:
            d.energy, d.color = energy, colour
            if size is not None:
                d.size = size
        for socket, value in self.values:
            socket.default_value = value
        for cloud in Cloud.made:
            cloud.set([])
        scene.view_layers[0].material_override = None
        dof = cam.data.dof
        cam.data.lens, dof.use_dof, dof.aperture_fstop, dof.focus_distance = self.camera


def _wanted(total):
    part, parts = (int(v) for v in args.part.split("/"))
    if not args.frames:
        return list(range(total))[part::parts]
    out = []
    for piece in args.frames.split(","):
        a, _, b = piece.partition("-")
        if b and int(b) < int(a):
            sys.exit("--frames runs backwards: %s" % piece)
        out += range(int(a), int(b or a) + 1)
    beyond = [f for f in out if f >= total]
    if beyond:
        sys.exit("the film has frames 0 to %d; asked for %s" % (total - 1, beyond[:5]))
    return out[part::parts]


def run(shots):
    """Render the frames asked for on the command line. The last line of film.py."""
    global frame
    starts, total = [], 0
    for name, n, act in shots:
        starts.append(total)
        total += n
    if args.list:
        fps = scene.render.fps
        for (name, n, _), s in zip(shots, starts):
            print("SHOT %-12s %5d-%-5d %6.2fs %5.2fs" % (name, s, s + n - 1, s / fps, n / fps))
        print("TOTAL %d frames %d fps %.3fs" % (total, fps, total / fps))
        return
    if args.rehearse:
        _rehearse(shots, starts)
    built, folder = _Built(), os.path.abspath(args.out)
    os.makedirs(folder, exist_ok=True)
    for f in _wanted(total):
        k = max(k for k, s in enumerate(starts) if s <= f)
        built.restore()
        frame = f
        shots[k][2](f - starts[k], shots[k][1])
        scene.render.filepath = os.path.join(folder, "%05d.png" % f)
        bpy.ops.render.render(write_still=True)

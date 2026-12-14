# Drawing pictures with these scripts

Copy `scripts/draw/` and `scripts/blender/` from `~/.claude/skills/wtf-ui-design/` into a scratch directory, run `npm ci`
in `draw/`, and run the commands from the scratch directory itself. `node <script>` alone shows its usage. [styles.md](styles.md) says which picture suits
what.

| Picture | Command |
|---|---|
| Line, manual, cutaway | `node draw/draw.mjs manual tap.mjs tap.svg`, then `svgo tap.svg` |
| Screen print | `node draw/print.mjs tap.mjs tap.png`, then save as AVIF |
| Map | `node draw/map.mjs place.json place.svg`: settings are listed in `map.mjs` |
| Realistic | `node draw/export.mjs tap.mjs tap.obj`, then a Blender scene like `blender/valve.py` |

Show an SVG with `<img>`, not pasted into the page: a map's styles would change the page's own text. For a page that has
to be one file, make the `src` a data URI:

```sh
echo "data:image/svg+xml;base64,$(base64 < place.svg | tr -d '\n')"
```

## A new subject

Copy `draw/valve.mjs` into the project and point its import at `draw/shapes.mjs`. One model serves every style.

1. Look up real sizes and list the parts. Work in mm: x right, y up, z towards the viewer.
2. Build with `shapes.mjs`: `lathe` for anything round, `tube` for pipe and wire, `extrude` for plates.
3. A lathe profile runs from the bottom up on the outside, or the part comes out inside out.
4. Let parts overlap by 1 mm. Faces at the same depth flicker, and two parts that run into each other get no line at
   the join, so put a nut or a collar there.
5. Give every material a colour for each style. Dark colours get light lines by themselves.
6. Set the camera: `target` lands in the middle of the picture. Draw `line` and look. The `phone` camera crops to
   what matters.
7. Add the small true things: nuts, screws, seams, `marks` for grain. Marks do not reach Blender.

## Settings that mattered

- Camera: `fov` 15 to 30, from far off. Wider distorts.
- Manual: near-white, one or two mid tones, one accent.
- Screen print: use 0 or 1 for flat areas. Values between become grain, and grain everywhere looks dirty.
- Map: at most 10 km across. Answer 502 or 504 means a busy server: wait, then run it again. "The map
  server did not finish" means too much was asked for: use a smaller bbox.

## Blender

`studio.py` gives the empty scene, materials, window light, level camera and render. Metres, z up: the
model's `[x, y, z]` becomes `(x, -z, y) / 1000`.

- Draft small until it is right, then add `final`.
- Keep soft light on one side.
- Scanned materials from Poly Haven (free, CC0) beat wood made in code.
- Cloth: bending stiffness 45 to 60 and 10 to 15% spare fabric. Less stiffness crinkles like paper, and less fabric
  lies flat.
- Let cloth fall on a simple hidden stand-in. A dense model makes it slow.

## What it cannot do

- Faces, animals and plants.
- See-through glass, except in the screen print.
- Lettering on surfaces that do not face the viewer.
- Sea on a map: it comes out as land.

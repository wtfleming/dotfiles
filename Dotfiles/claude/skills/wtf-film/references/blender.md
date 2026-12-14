# Blender

Checked on 5.3.1. Most scripts found online are for 4.x and fail on these:

- The engine is `BLENDER_EEVEE`. The compositor tree is `scene.compositing_node_group`, with a
  `NodeGroupOutput`; there is no `scene.node_tree`.
- Glare settings are inputs, not properties: `node.inputs["Type"].default_value = "Bloom"`.
- The Mix node has one socket set for each data type, with repeated names. Find colour sockets by
  identifier: `A_Color`, `B_Color`, `Result_Color`, and `Factor_Float`.
- The noise texture's output is `Factor`, not `Fac`. Use `outputs[0]`.
- See-through materials need `surface_render_method = "BLENDED"`.
- `--python-exit-code 1` must come before `-P`. Without it a script that crashes exits 0.
- `--factory-startup` keeps the user's add-ons and settings out of the film.

## The kit's limits

- **Only what `kit.py` lists goes back between frames.** If a shot changes anything else, such as
  mesh points, a modifier or a curve, set it on every frame of every shot that shows the thing.
  `render.sh --check` catches a miss only if the frame it picks shows it.
- **No keyframes, so no motion blur, physics or particles.** Those need the frames in order.
  Bake a simulation to a file first if a film truly needs one.
- **Characters are jointed solids.** There is no skin that bends. It suits robots, toys, puppets,
  animals at a distance and people in silhouette, not realistic human faces.
- `Cloud` with `toon()` is drawn smoke. With `mist()` it is a wisp of steam; a close, heavy cloud in
  the lit look needs a volume material, which is slow.
- **The rehearsal looks at solid things.** Anything see-through is ignored (a `flat()` with an alpha counts once it is at 0.9), glow is not seen, and a caption
  counts as the whole box round its words. It looks at every second frame.
- A `Cloud` hidden by `.set([])` is the only thing whose shape is cleared for you.
- Outlines are a shell around the mesh. They break on open or paper-thin shapes, and their width is in
  scene units, so they grow as the camera nears.
- The lit look also softens `words()`. Plain white comes out
  light grey (197 of 255); `flat("#ffffff", 8)` gives 246.

## Speed

On an M1 Pro the toon starter renders about six half-size frames a second with three processes, and
the lit test film about one. Samples (`start(samples=)`), depth of field and transparency cost most.
More than three or four `--jobs` seldom helps, because they share one GPU.

## Going further

Read a property's name from Blender rather than guessing at it:

```sh
blender -b --factory-startup --python-expr 'import bpy; print([p.identifier for p in bpy.context.scene.eevee.bl_rna.properties])'
```

For single stills with real window light, `~/.claude/skills/wtf-ui-design/scripts/blender/studio.py`
uses Cycles and looks better, slowly.

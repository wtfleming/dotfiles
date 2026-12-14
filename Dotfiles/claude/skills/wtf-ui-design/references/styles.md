# Picture styles beyond the flat drawing

Read only the one you chose. All of them start from true information: real parts, at real sizes, joined the way they
really are. Look the sizes up. Where a mistake could mislead someone, such as wiring, say in the report that somebody
in the trade should check it.

| Style | Suits | Wrong for |
|---|---|---|
| Realistic render | products, tools, interiors, larger firms, sites that want realism | people; standing in for the client's real work or food |
| Service-manual print | manufacturers, repair, equipment, technical products | soft or homely subjects, objects with few parts |
| Line drawing | how-to steps, parts, specifications | a first screen that has to carry a mood |
| Cutaway | how a thing works or what is hidden; a comic-book feel | mood, or construction you do not know |
| Screen print | breweries, outdoor shops, gigs, packaging | medicine, finance, precise product views |
| Treated photos | making mixed or ordinary photos a set | food, property, anything where the true colour informs |
| Real map | inns, trails, delivery areas, venues | live directions, places with thin map data |

The scripts for all but the photos are in the skill, and [drawing.md](drawing.md) says how to run them. The first
four come from one 3D model built in code, in real units. Keep the camera level so uprights stay upright, and frame
it once for wide screens and again for phones: crop to the part that matters instead of shrinking the whole.

- **Realistic render.** Blender, run from a script with
  `blender -b --factory-startup --python-exit-code 1 -P scene.py`. It handles cloth and food as well
  as made things, and is weak at faces and animals. Soft light from one side, rounded edges, some surface
  texture and a few imperfections. Draft small at about 50 samples, finish at about 300, and save as AVIF. Close up looks
  more real than the whole object. Use it only where the site wants realism, and never describe it as a photo of the
  client's work or food.
- **Service-manual print.** Hidden lines removed, two flat colours and one accent kept for what matters, and one hard
  shadow worked out from the model. Soft light cut into flat tones looks like camouflage.
- **Line drawing.** Three weights: heavy where the object meets the background, medium where a part stands clear of what
  is behind it, thin for creases. One even weight looks like a cartoon.
- **Cutaway.** Break each layer back further than the one under it. Give sides that go away from the viewer a darker
  colour than the front, or a box reads as skewed. Parts fill their openings the way the real ones do.
- **Screen print.** Two or three see-through inks, with every other colour made where they overlap. For each ink: blur,
  add noise, then cut hard, which gives the torn edge and the grain. Shift each ink 2 to 5 px. Keep flat areas flat,
  since speckle everywhere looks dirty. Save as AVIF, because grain makes other formats large.
- **Treated photos.** Give every photo the same spread of tones first, then one treatment for the whole set, in the site's
  own colours. Never coarse dots in a strong colour: they hide what is in the picture. `magick` does all of these.
  - *Own colours, calmed*: saturation to about half, then blended with a tint of the palette. Suits most businesses.
  - *Two colours*: dark ink in the shadows, a warm colour in the middle tones, paper in the lights. Venues, events.
  - *One soft ink*: one colour from dark to paper. Quiet, and close to a brand colour.
  - *Black and white* with a little film grain. Classic, and the least particular to one client.
  - *One-ink print*: solid ink on a tint, no middle tones. For vintage or retro firms, and sparingly. Dark photos lose
    their subject, so lighten those first or leave them out.
- **Real map.** One small request to OpenStreetMap's Overpass for the area, saved with the project. One strong colour for
  the route or the area, and everything else quiet. Faint steps for hills, since strong ones look like lakes. Set the
  type for the width it will be shown at, with its own phone version. Print "© OpenStreetMap contributors" on it, and
  credit any height data separately.

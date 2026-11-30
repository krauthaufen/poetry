# Wombat heap: workarounds in this repo that are no longer needed

2026-11-30. The front end (`web/`) renders through wombat by way of the FableCube toy (`../fablecube-toy/lib`).
wombat's renderer has a path called the heap: every plain scene leaf goes through it and leaves of one shader are
drawn together, however many there are. One leaf per thing costs about 3.2 KB of JS heap and nothing per frame
(measured, `~/projects/wombat.fable/docs/heap.md`; the pattern is `~/projects/wombat.fable/examples/HelloMany/Many.fs`).
Some of `web/App.fs` was written before that was known, and some of its comments describe bugs that are fixed.

## Versions (what this repo pins, what it needs)

`web/node_modules` is a link to `../fablecube-toy/lib/node_modules`, and `$(Portable)` comes from
`../fablecube-toy/lib/Toy.props`. So versions change in the toy, not here.

| | Now (toy) | Needed |
|---|---|---|
| Aardvark.Portable.* | 0.1.0-prerelease0021 | 0.1.0-prerelease0042 or later |
| @aardworx/wombat.adaptive | ^0.3.6 (0.3.6 installed) | 0.3.8 |
| @aardworx/wombat.rendering | ^0.25.20 (0.25.20 installed) | 0.25.31 |
| @aardworx/wombat.dom | ^0.25.23 (0.25.23 installed) | 0.25.38 |

The npm update alone is worth doing: a leaf went from 7.1 KB to 3.2 KB. The tree has up to two sprites per passive
(some 4,100 passives, so up to 8,200 leaves): about 58 MB before, about 28 MB after. Measure again after updating.

## No longer needed

| Where (`web/App.fs`) | What it does by hand | Replace with | Needs |
|---|---|---|---|
| 345-350, 449, 1072-1074 | `Capacity` (24000) and its comment: a mesh padded to a fixed vertex count | Delete the field. Nothing reads it; the padding itself was removed after wombat.rendering 0.25.18 | nothing |
| 89, 853-865, 2526-2530 | The fight picture: twelve meshes, one per colour, all packed again every frame (`stage`, called from `Tick`) | One leaf per foe, ally and mark: a shared disc mesh, `Sg.Translate`, `Sg.Scale`, `Sg.Uniform ("Color", …)` | versions above; measure first |
| 387-404, 1123-1134, 2567-2598 | `Found`, `Rings`, `Opened`, `Path`, `Gain`, `Loss`: one merged mesh per colour, packed again in `update` on every allocation, hover or search | Possibly one leaf per connection with its colour as a uniform. Not a clear win, see below | versions above; measure first |
| every `…Uv` field (351-353, 388, 395-404), `noUv` 995-996 | All-zero texture coordinates beside every flat mesh | A flat shader whose vertex type has no `DiffuseColorCoordinates` (`web/Shaders.fs` `flatVertex` uses the sprite's `Vertex`) | nothing, but test on iOS Safari |

The fight picture as leaves:

```fsharp
for f in m.Foes do                      // the model holds where each foe is now
    sg {
        Sg.Translate (f.At.X, f.At.Y, 0.0)
        Sg.Scale f.Radius
        Sg.Uniform ("Color", rankColor f.Rank)
        disc                            // ONE mesh value, made once
    }
```

Not sure this is better here: the positions change every frame, and with FableCube that means a model list whose
elements change every frame. The heap's own cost is small (moving 20,000 leaves takes about 250 ms, so a few hundred
take a few ms), but what FableCube does with such a list was not measured. Try it on the fight with the most enemies
and compare the frame time with the current twelve meshes.

The tree's connection overlays: each connection has its own ribbon (arcs differ), so leaves cannot share one
geometry, and `Links` is an array in the model on purpose (a list there costs load time). One leaf per connection
would be a few thousand leaves at 3.2 KB plus their own vertex data. It removes `paths` and the repacking, and adds
that memory. Measure before deciding (`~/projects/wombat.fable/scripts/leaf-cost.mjs` shows how the numbers in
heap.md were taken).

One more thing to check, not confirmed: `quad<'m>` (2456) is a generic value, and Fable compiles it to a function
(`web/build/App.fs.js`, `export function quad()`), which packs two new buffers on every call. If every sprite gets
buffers of its own, the renderer stores 8,200 quads instead of one, because it shares data by identity. Look at
how the generated view calls it; if it is called per sprite, make the two buffers module-level values.

## Keep as is (raw buffers that are right here)

- `Web` (1069-1071, 2563-2566): every connection of the tree, dim, as one static mesh of some 180,000 vertices.
  It is made once, never changes and takes no pointer. That is decoration, not things; one mesh is right.
- `AscendancyWeb`: the same, for the ascendancy.
- The sprites (2610-2618): already one leaf per icon and per frame, which is the pattern.
- Packing bulk data in `update` and keeping it in the model as a `Buffer` (1069 comment): still right, see
  FableCube `dogfood/poetry.md`, "A big list in the model is followed element by element".

## Outdated statements in this repo's docs

All in `web/App.fs`; fixes are recorded in `~/projects/FableCube/dogfood/poetry.md`.

- 336-338: "the view has a single loop, over the passives: with a second one FableCube rebuilds the whole render
  control on every change". Fixed in FableCube 627589f (children after a conditional one keep their own cells).
  More than one loop in a scene is fine now.
- 345-349: "A mesh keeps the number of vertices it was made with (the toy gives its draw call once) … the path's
  has always that many vertices, the unused ones all in one point". Fixed in wombat.rendering 0.25.18: a mesh's
  count follows its data. The code no longer pads; only the comment and `Capacity` are left.
- 363-365: the render control "is made anew, canvas and all, whenever they change". Same fix (627589f). Keeping
  the camera in the model is still fine, but it is no longer forced.
- 2454-2455: "Two triangles, not a strip: many strips drawn together come out joined". Fixed in wombat.rendering
  0.25.13. A strip works; two triangles are fine too.
- 2761-2765: "a conditional child makes the list dynamic from there on … Being fixed in FableCube". It is fixed
  (627589f). The order of `tree m` and the wrapping `div` are no longer needed.
- 2549-2551: "picking by pixel would draw every sprite once more on each pointer move (and with thousands of
  them the canvas came out empty for two frames after each)". The empty frames came from the render control being
  rebuilt (fixed). Whether pixel picking with 8,200 sprites is fast enough now was not tested; the ground's proxy
  box works and can stay.

## Order to do it in (smallest and safest first)

1. Delete `Capacity` and correct the six comments above. No behaviour changes.
2. In the toy: update the three npm packages, then Portable to 0042 (it fixes swapped right and middle mouse
   buttons, so code that worked around the swap must change). Run the toy's checks and this repo's `web/build.sh`.
3. Check how `quad` is called; share its buffers if it is not shared.
4. Drop the zero texture coordinates, with a test on iOS Safari.
5. Try the fight picture as leaves and measure. Keep whichever is faster.
6. Only then think about the connection overlays, with numbers.

## Added 2026-11-30, after these notes were written

The versions above were raised: Aardvark.Portable 0.1.0-prerelease0044, wombat.rendering 0.25.31, wombat.dom
0.25.38, wombat.adaptive 0.3.8. A leaf now costs 3.2 KB of JS heap. Line and point colours, facing text and
`Sg.InstanceAttribute` came with 0043, the rest below with 0044. Also new, and worth knowing before writing a workaround
(`~/projects/wombat.fable/docs/heap.md`, example `~/projects/wombat.fable/examples/HelloLabels`):

- `Sg.Billboard` makes any subtree face the camera around its origin; `Sg.PixelScale n` gives it a size in
  pixels (alone it keeps the world orientation). Both are derived on the GPU and stay clickable. Use them for
  markers and gizmos instead of a trafo computed from the camera. No `Sg.Instanced` inside, and ray-cast queries
  do not see the subtree.
- Uniform tables (`UniformColumn`, `UniformTable`, `Sg.Uniforms (table, row)`): when a uniform of every thing
  changes at once, the values live in one array and a change is one upload. Leaves and shaders stay as they are.
- `Primitives.Box (size)` is centred on the origin with those edge lengths, and a `Box3d` is filled exactly.
  Before wombat.dom 0.25.37 a box whose size was not 1 was misplaced; remove any offset that corrected for it.
- Two effects that differ only in a captured value (two `DefaultSurfaces.constantColor` colours) drew the first
  colour before wombat.rendering 0.25.31. A workaround through a uniform or vertex colours is no longer needed.
- A mipped texture in the atlas now uses its whole mip chain (it stopped at level 6 before 0.25.30), so large
  images seen from far alias less.

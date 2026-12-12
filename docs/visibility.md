# Selecting visible parts of a large scene

Build a `Scene` from bounded draws or groups of instances. Give each camera
its own clip matrix and layer filter. `visibleRanges` returns contiguous runs
of potentially visible parts, ready for `WorldGenerate` or individual draws.
The cameras can share a scene index across frames, including an inset camera,
a reflection, and a camera that hides the shell of a model to reveal its interior.

## Enclose the submitted geometry

Build a `Part` with `bounds minimumCorner maximumCorner`, a layer bit mask, and
a payload of your choice. The box encloses all positions the draw can produce
in the coordinate frame of the supplied clip matrix. Include movement within an
instance cluster, skeletal deformation, and displacement in the vertex shader
when picking the enclosure. A beam entering the picture can pass the test even
when its center and all eight corners are offscreen.

Use one `Scene` for the instances of a common material and template, or store
whole draw commands as payloads. A payload can also be a stable simulation ID
that you resolve against the sample you are drawing. Keep the index as long as
its bounds and layer bits apply. A moving flock can share a conservative envelope
over a motion interval. Groups with independent transforms can use their local
boxes with their own local-to-clip matrices.

## Submit the selected runs

This example uses one `WorldGenerate` per run. Each generator receives offsets
from zero up to `rangeCount run - 1`, so it can look up an instance directly.

```haskell
import GameIO.Graphics
import GameIO.Graphics.Visibility

visibleInstances
  :: InstanceTemplate -> Material -> ShaderInputs
  -> Mat4 -> LayerFilter -> Scene InstanceData
  -> Either VisibilityError [WorldDraw]
visibleInstances template material inputs clip layers scene = do
  view <- frustum clip
  pure (map drawRun (visibleRanges view layers scene))
  where
    drawRun run = WorldGenerate template (rangeCount run) instanceAt material inputs clip
      where
        instanceAt offset = maybe fallbackInstance partPayload (rangePart run offset)
    fallbackInstance = InstanceData (Vec4 0 0 0 1) (Vec4 0 0 0 0) (0, 0, 0, 0) 0
```

For example, tag all parts of a near shell with bit 0. Draw the exterior with
`allLayers` and use `LayerFilter Nothing 1` on the interior camera to suppress
the tagged parts. `LayerFilter (Just 2) 1` selects parts tagged with bit 1 and
also applies the bit 0 exclusion. Use `rangeParts` to walk draws in spatial
index order. Preserve application order explicitly for draw modes that depend
on the ordering of equal-depth fragments.

## Layer translucent draws

Submit opaque draws with `WorldDepth`, followed by transparent draws with
`WorldAlpha`. Use `backToFront worldToView ranges` on the selected transparent
parts to sort their box centers along the camera's forward axis. The
right-handed view matrix comes from `lookAtMat4`. The clip matrix for culling
is `multiplyMat4 projection worldToView`. When the translucent parts share a
material and template, `map partPayload ordered` feeds a single `WorldStream`.

Equal-depth keys retain scene input order. A large, folded, or intersecting
surface can require finer parts or a dedicated compositing pass because
center ordering approximates the order of its fragments. Opaque per-pixel
occlusion comes from the depth buffer. The index tests enclosures against clip
planes and applies the specified layer filter.

## Clip and hierarchy behavior

`frustum` uses Vulkan's default homogeneous clip volume, with an XY range
of `[-w, w]` and a depth range of `[0, w]`. Points and touching boxes are
valid. Bounds are tested against each plane with positive support vertices
and a margin for Float rounding. The tests can retain boxes around frustum
corners. CPU and GPU selection assume the same clip transform and finite
vertex calculations. A shader using additional clip distances can further
trim the selected draws. [Vulkan primitive clipping](https://docs.vulkan.org/spec/latest/chapters/vertexpostproc.html#vertexpostproc-clipping)

The index partitions the parts recursively at the median of their centers
along the widest centroid axis, storing the parts in contiguous subtree
ranges. An outer enclosure can reject a subtree. Per-axis extrema of part
endpoints also bound the worst member's support value for each plane. This
lets a plane pass all the parts collectively, including groups where every
box crosses a plane. Once a plane is resolved, the children skip it. Bitwise
layer unions and intersections apply the same early-out idea to layer
filters. [Assarsson and Möller on hierarchical frustum culling](https://www.cse.chalmers.se/~uffe/vfc_bbox.pdf), [bounding volume hierarchy construction](https://www.pbr-book.org/4ed/Primitives_and_Intersection_Acceleration/Bounding_Volume_Hierarchies)

## Reproduce the measurements

`visibility-laws` compares the index with independent homogeneous projection
of all eight corners of each reference box using rational arithmetic. The
suite covers eye-plane crossings, touching faces, a wide beam, an infinite
projection, reversed depth, view changes, mask precedence, range indexing,
and transparent ordering. `visibility-gpu` creates an offscreen Vulkan
device and reads pixels back without opening a window.

```text
cabal test visibility-laws
cabal run visibility-gpu
cabal run visibility-bench --enable-optimization=2
```

One Cabal run with GHC 9.14.1 and `-O2` on Windows and a Core i7-13620H used
131,072 boxed records per scene and 33 distinct views per case. The table
reports median CPU microseconds per view. The flat scan uses the public bounds
test on each record. The count-only runs inspect selection sizes. The payload
runs also read and sum the visible integer payloads.

| Workload | Visible records | Runs | Flat count | Indexed count | Flat with payloads | Indexed with payloads |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Narrow view | 81 | 14 | 5,160 | 48 | 5,119 | 58 |
| Whole grid inside | 131,072 | 1 | 11,525 | 4.7 | 11,985 | 5,069 |
| Every box crosses the near plane | 131,072 | 1 | 10,113 | 4.2 | 10,249 | 5,764 |

Construction took 594–671 ms per scene with the input parts already
materialized. The indexed count is cheap when the result fits in a single
run. Reading each payload and writing GPU instance records still takes time
proportional to the number submitted. Spatially interleaved masks and scenes
whose enclosures overlap many clip boundaries can visit substantially more
nodes and produce more runs. Reuse the index across views or frames to
amortize its construction.

On a GeForce RTX 3050 6GB Laptop GPU, the offscreen check rendered the same
16,388 instances from two cameras. The indexed runs submitted three and two
instances respectively, with byte-identical 128×96 RGBA8 results. Pixel
checks exercised the large beam, the hidden front part, far-to-near alpha
blending, and depth occlusion of the farther translucent part.

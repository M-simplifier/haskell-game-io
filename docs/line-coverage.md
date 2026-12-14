# Draw a glowing filament as the camera turns

A wire narrower than one pixel can fall between every sample in a row.
The light disappears, then returns at full power a fraction of a pixel
later. `GameIO.Graphics.LineCoverage` draws a wider footprint and weights
the emitted light by the portion of the pixel covered by the wire.

![Luminous rings sampled at the centre, filtered by area and rendered at double resolution.](../site/assets/line-coverage.png)

The three panels are crops from one camera pose. From left to right they
show one centre sample, area coverage, and twice the width and height with
a four-sample linear average. Look at the spokes inside the smallest ring.

## Add one batch to a frame

`Line` takes two endpoints, a full diameter in world units and a colour.
Keep RGB linear. Values above one survive in an `RGBA16Float` target.
Alpha scales the amount of added light. Draw the batch after opaque geometry
so walls hide it. Give the batch the current **render-target** extent and
the same vertical field of view in radians as `perspectiveMat4`.

```haskell
import Data.Maybe (maybeToList)
import GameIO.Graphics
import GameIO.Graphics.LineCoverage

filaments :: [Line]
filaments =
  [ Line (Vec3 (-1) 0 (-5)) (Vec3 1 0.3 (-5)) 0.004 (Color 3 1 0.2 1)
  , Line (Vec3 (-1) 0 (-5)) (Vec3 1 0.1 (-8)) 0.006 (Color 0.2 1 2 1) ]

withFilaments :: Renderer -> (Lines -> IO a) -> IO a
withFilaments renderer run = withLines renderer filaments run >>= either (fail . show) pure

addFilaments :: Lines -> (Int,Int) -> Float -> Mat4 -> Frame -> Frame
addFilaments batch size angle viewProjection frame =
  frame { frameWorld = frameWorld frame ++
            maybeToList (drawLines batch size angle viewProjection) }
```

Put the drawing loop inside `withFilaments renderer`. Both geometry and
material stay resident. `drawLines` returns `Nothing` for an empty viewport
or an invalid angle. Each successful draw uses one additive batch. It tests
the existing depth without writing a new one, so `shadowCaster` skips it.
The additive blend also accumulates alpha. A later effect that takes depth
from this pass still sees the surface behind the wire.

To share a material across multiple meshes, build the geometry with
`lineMesh`, create the material from `lineMaterial AreaCoverage` and submit
it with `lineDraw`. Empty meshes and nonpositive or nonfinite diameters
return a `PlanError`. The index in `InvalidVertex` counts mesh vertices,
eight per line.

## Use the scene's projection

`lineMaterialWithProjection` takes a Haskell function from an endpoint to
its homogeneous clip coordinates. For a camera far from the origin, subtract
the eye first. Pass a matrix with the view rotation and projection only.

```haskell
import GameIO.Graphics.Shader (Expr(Transform, Homogeneous))
import qualified GameIO.Graphics.Surface as S

relative :: MaterialConfig
relative = lineMaterialWithProjection
  (\p -> Transform (Homogeneous (p - S.xyz (S.uniform 1)))) AreaCoverage
```

Pass `[Vec4 eyeX eyeY eyeZ 0]` as the extra uniforms to `lineDraw`. Slot
zero holds the pixel dimensions and focal length. The projection must
produce standard perspective clip coordinates with positive forward W,
near plane Z = 0 and far plane Z = W. Use rigid transforms for world-space
diameters, or scale the diameter along with the endpoints.

## Check motion, coverage and cost

```powershell
cabal run line-coverage-check
cabal run line-coverage-check -- --capture lines.png
cabal run line-coverage-check -- --bench
```

The [check](../tests/LineCoverageCheck.hs) rotates a camera through 48
positions covering one pixel at 640 × 360. A vertical 4 mm wire at 5 m
spans about 0.264 pixels. The test sums the linear red values in a row,
then compares a receding diagonal against a CPU reference that clips the
projected quadrilateral to each pixel square. The errors below use linear
RGBA8 readback after an RGBA16F pass.

| Sampling | Dark rows out of 48 | Row energy | Diagonal mean absolute error |
| --- | ---: | ---: | ---: |
| Centre | 35 | 0–1 | 0.03166 |
| Area | 0 | 0.263–0.267 | 0.00013 |
| Two by two | 22 | 0–0.498 | 0.00773 |

On a GeForce RTX 3050 6 GB Laptop GPU with GHC 9.14.1, a separate fixture
of 1,152 segments at 1600 × 900 took 0.069 ms, 0.076 ms and 0.176 ms in
the same order. These are medians of 91 completed GPU intervals per mode,
including the final display pass and excluding readback. The two-by-two
case draws at 3200 × 1800. The benchmark uses the same segment mesh for
all three modes. It measures this scene and adapter only.

The filter integrates the projection of a square pixel along the line
normal. Separate end quads keep the depth crossing fixed when the line
passes through an opaque plane. At a diagonal end, the two one-dimensional
coverage factors are multiplied as an approximation. Adjacent additive
segments can overlap at sharp bends. A segment that projects to a point
vanishes. Use a point sprite for a light that should stay visible end-on.

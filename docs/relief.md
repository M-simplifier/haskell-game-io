# Light between buildings

[Sunbreak](../examples/Sunbreak.hs) renders a railway at sunset. Follow the
slanting band of light from the edge of the dome across the bridge. Compare
the distant roofs, the base of each column and the illuminated windows.

Open `sunbreak.exe` or run `cabal run sunbreak`. Move the pointer or use the
arrow keys to slide the divider. The left side shows the original image.
Press Space for full views and Esc to close. The viewer renders both prints
on the GPU at launch and keeps them as textures for the comparison.

To save the two prints, supply two new file paths. To test the divider and
presentation on a hidden window, pass `--check`.

```powershell
cabal run sunbreak -- city.png original.png
cabal run sunbreak -- --check
cabal run relief-gpu
```

Both photographs use the same geometry, lens, exposure and display curve.
The original selects the first layer, so the compositor drops the unused
lighting pass. Each print reduces a 3200 × 1800 linear image to 1600 × 900.
The subsequent timing run warms the three passes and takes the median of
31 GPU intervals for **just the middle pass**, drawn at 1600 × 900 throughout.
An adapter without timestamps reports that instead of a time.

## Add one layer before bloom

Import `GameIO.Graphics.Relief` as `R` and `GameIO.Graphics.Compositor` as
`C`. Allocate the effect with `R.withRelief renderer` once around the drawing
loop. The callback receives `fx`. Values in the look can change every frame
without creating another material.

```haskell
data LayerName = World | Lit deriving (Eq, Ord, Show)

picture fx size world finish =
  let look = (R.daylight 0.066 850 0.78)
        { R.contactRadius = 1.3, R.contactStrength = 0.82
        , R.hazeStart = 21, R.hazeDensity = 0.018
        , R.hazeColor = Vec3 0.22 0.228 0.44
        , R.sunUV = Vec2 0.578 0.345, R.sunColor = Vec3 1 0.38 0.092
        , R.shaftStrength = 0.83, R.shaftDistance = 32 }
  in C.Picture
       [ C.Layer World RGBA16Float C.Full (pure world)
       , C.Layer Lit RGBA16Float C.Full (R.relief fx size look World) ]
       (finish <$> C.colorOf Lit)
```

Supply the near plane, far plane and **vertical angle in radians** used by
`perspectiveMat4`. Use the actual render extent for `size`. Both inputs and
the destination must have identical pixel grids. The source must contain
linear RGB and ordinary Vulkan perspective depth in [0,1]. Orthographic,
reversed and logarithmic depths require a different reconstruction.

If another pass has already shaded the world, bind its colour and the
original depth independently.

```haskell
R.reliefFrame fx size look <$> C.colorOf Shaded <*> C.depthOf World
```

The result retains alpha and can exceed one. Keep it in `RGBA16Float`
until display. Later passes still take depth from `World`. A full-screen
colour pass does not forward the depth attachment. Draw the sky in
`FrameWithBackground` to leave depth at one. An additive overlay without
depth inherits the distance of whatever is behind it. Put nearby sparks
or lettering after Relief if they should stay bright.

## Choose a contact mode

The blue strip floats 0.40 units above a card. The orange sheet folds up
from that same card. Both rise to the same height. Only the sheet touches.

![A blue strip and orange fold rendered twice. The dark fringe around the blue strip on the left disappears on the right.](../site/assets/contact.png)

**Left, BroadContact.** Existing `R.withRelief renderer` and `R.reliefBindings`
keep the original calculation. It gives a broad shadow to steps and deep
recesses. With a large search radius, a thin object in front of a wall can
also darken the wall around its outline.

**Right, TightContact.** Change the acquisition line to
`R.withReliefMode renderer R.TightContact`. Keep the same `Look`, layer
order and calls to `relief` or `reliefFrame`. For a standalone screen,
use `R.reliefBindingsFor R.TightContact`. If another pass supplies contact
shading, turn it off before comparing. Applying both will darken the scene twice.

TightContact uses the same eight pairs of depth samples. Each pair gets one
weight so a flat slope still cancels. Take the larger absolute difference in
forward distance between the centre and its two neighbours. The weight fades
from full at one third of the limit to zero at the limit. The limit is the
smaller of 24% of `contactRadius` and 1.5 times the distance to the sample
on the plane through the centre parallel to the image. This keeps a large
radius from reaching across a sharp depth break near the camera.

Depth alone cannot tell whether two surfaces touch behind an edge. A very
small gap can still leave a fringe. Very steep joins can lose shadow.
Compare at the intended camera distance, especially on stairs and ledges.

Run the [offscreen test](../tests/ReliefGPU.hs) with a new file name.

```powershell
cabal run relief-gpu -- --capture contact.png
```

The test renders real triangles into a D32 depth buffer. At each size it
subtracts the shaded red channel from a reference rendered with contact
strength zero. It averages the difference in three strips of the card,
each 2% of the image width and spanning the middle third of the height.
The capture places two 600 × 360 renders side by side.

| 1200 × 720, radius 0.78, strength 0.72 | Beside blue strip | Beside fold | Flat card |
| --- | ---: | ---: | ---: |
| BroadContact | 48.00 | 18.04 | 0 |
| TightContact | 0 | 12.00 | 0 |

These are 8-bit channel differences from one RTX 3050 Laptop GPU. The test
also checks the entire left half against the unshaded reference in tight mode.

## Contact in motion

If several dim copies of a moving edge follow it across a wall, set
`contactStrength = 0` for one frame. If the copies disappear, try
`R.withStableRelief renderer` at setup. Keep the same `Look`, layers and
calls to `relief` or `reliefFrame`. For a standalone screen use
`R.stableReliefBindings`. If the copies remain with contact off, check
cast shadows, reflections and frame blending separately.

![Seven positions of a strip. Detached dark lines in the first two columns disappear in the third.](../site/assets/moving-contact.png)

Each row is a crop from a separate frame. From left to right the columns
use BroadContact, TightContact and the stable path. All three read only
the current frame. In the first two, widely spaced samples can pick up
the strip at several offsets. Moving the camera can also round an offset
to a different pixel.

The stable path reads ten opposing pairs in a fixed 5 × 5 square with
the corners omitted. Their weights change with projected radius. The
addresses stay fixed. A depth jump fades both sides of a pair together
so a tilted plane stays even. The cutoff in scaled inverse depth is
the smaller of 2.5 pixels and 24% of the projected radius. A pair that
reaches clear depth or crosses a screen edge contributes nothing.

The shadow reaches at most two pixels along either axis, even if
`contactRadius` is large. It gets finer as resolution rises. Use the
older modes for broad shading in recesses. There are 20 contact reads
instead of 16, with no extra pass, history or jitter. Geometry that
flickers in the depth buffer can still flicker in the result.

```powershell
cabal run relief-gpu -- --capture-motion moving-contact.png
```

The [GPU test](../tests/ReliefGPU.hs) draws a two-pixel strip 0.04 units
in front of a sheet at distance 4. The image is 480 × 360 with a 90°
vertical field of view. Haze and shafts are off. The first test measures
the largest drop in red more than two pixels from the strip against a
contact-off frame. The second holds the projected shape fixed and varies
distance by 0.03 across a rounding boundary of the sparse search.
These are 8-bit red channel differences on Intel UHD Graphics.

| Measurement | Radius / strength | Broad | Tight | Stable |
| --- | --- | ---: | ---: | ---: |
| Remote shadow | 0.78 / 0.72 | 15 | 15 | 0 |
| Peak change between frames | 0.78 / 0.72 | 10 | 10 | 1 |
| Remote shadow | 0.83 / 0.84 | 18 | 18 | 0 |
| Peak change between frames | 0.83 / 0.84 | 11 | 11 | 0 |

The stable path still darkened the first pixel beside the strip by 35 and
40 respectively. On the folded sheet at 1200 × 720, the median GPU time
of the Relief pass was 1.04 ms for TightContact and 0.86 ms for stable
in one interleaved run of 25 samples each after warmup on this adapter.
Check timing and the width of the crease at your target resolution.

## Camera-relative projection

When a surface shimmers far from the world origin, check its depth before
lighting. With a large translation, rounding clip Z and W independently
can move the reconstructed surface.

Choose one path per draw. Both are opt-in.

| Vertices handed to the shader | Draw matrix | Vertex projection |
| --- | --- | --- |
| Model-local, with a separate model matrix | `projectModel camera model` | Ordinary `Transform` |
| Already in world space | View-projection | `S.projectPosition` |

### Moving models

The silhouette of a rotating panel can stay put while its depth changes
enough to move a shadow across it. By the time a shader receives a combined
matrix, the model and camera translations may have rounded independently.
Keep them separate until the draw.

```haskell
import GameIO.Graphics.Plan

-- Build once per view. The direction is a vector, e.g. Vec3 0 0 (-1).
makeCamera :: Float -> Float -> Vec3 -> Vec3 -> Either PlanError RelativeCamera
makeCamera fov aspect eye forward = do
  lens <- perspectiveMat4 fov aspect 0.5 850
  relativeCamera lens eye forward (Vec3 0 1 0)

-- Use each result as the complete matrix for a local mesh.
drawMatrices :: RelativeCamera -> [Mat4] -> [Mat4]
drawMatrices camera = map (projectModel camera)
```

`GameIO.Graphics` also exports these functions. Pass the projection alone
as `lens`. Supply a direction directly if the camera has one. Adding a
short direction to a distant eye to create a target can lose precision.
The projection must have finite entries and the view needs a finite eye
and a non-degenerate direction and up vector.

The camera stores the projection `P`, orientation `R` and eye. For each
model `M`, `projectModel` evaluates `P · (R · (T(−eye) · M))`. This costs
an extra matrix product and a translation per model on the CPU. It uses
the existing vertex shader and draw layout. `projectModel camera identityMat4`
recovers the ordinary view-projection. Multiplying that result by a model
would reintroduce the original rounding error.

Keep the light's matrix for shadow draws. Orthographic paths and existing
draws are unchanged. Avoid subtracting the eye twice or using an already
projected model. Sub-pixel offsets already lost in stored world coordinates
cannot be recovered here.

```powershell
cabal test geometry-laws --test-show-details=direct
cabal run relief-gpu
```

The [geometry test](../test/GeometrySpec.hs) projects a point on a moving,
rotating and scaled model in 26 poses. A separate Double calculation
gives its screen position at 1920 × 1280 and its depth. In the tested
range one D32 step is 2^−24.

| Peak error, GHC 9.14.1 | Ordinary VP × M | `projectModel` |
| --- | ---: | ---: |
| Screen position, pixels | 0.003912 | 0.000020 |
| Depth, D32 steps | 661.26 | 3.31 |

The [offscreen test](../tests/ReliefGPU.hs) renders a moving plate near the
origin, then shifts the plate and eye together by 14,000 units along Z.
Translations are exactly representable in Float. It compares D32 samples
on the GPU before converting the comparison to bytes. On Intel UHD Graphics
at 192 × 128, the reference covered 18,109 samples over 26 frames. The
ordinary product differed in depth at 18,109 pixels. The relative path
matched both coverage and depth at every pixel. This checks translation
invariance on this fixture. It does not measure the brightness of shadows.

### World-space vertices

```haskell
import GameIO.Graphics.Surface qualified as S

-- eye and worldPoint are vertex expressions of type S.V l Vec3.
clip = S.projectPosition near far eye worldPoint
```

Use the same `Float` clip planes as `perspectiveMat4`. Supply a view-projection
matrix for the draw. Apply model transforms to the point first so that
the eye and point share world coordinates. The helper subtracts the eye
before applying the linear part of the matrix, then derives Z from W.
It preserves the ordinary homogeneous transform for an orthographic
light, zero displacement W or invalid clip planes. Use your own projection
for other depth conventions. It cannot restore bits already lost when
storing a world position.

The GPU test translates the camera 14,000 units along Z. With clip planes
0.5 and 850 the three panels 8, 32 and 128 units away differed from the
reference by 1, 0 and 1 D32 steps on this adapter. The reference uses
Double arithmetic rounded to Float. The portable `shader-laws` test also
covers rotation, orthographic projection and invalid parameters.

## Tune the three cues separately

* **Contact.** Turn off haze and shafts. Raise `contactRadius` in world units
  until the foot of a column separates from its plinth. In BroadContact
  and TightContact, eight pairs sample
  opposite integer pixel offsets. Perspective device depth is affine on a
  plane, so their signed slopes cancel there. Beyond the radius a foreground
  object stops darkening its distant background. The projected search radius
  is capped at 7.5% of image height. Missing pairs at screen edges and small
  features can weaken the effect. This measures local concavity, not the
  direction of a light.
* **Air.** Set `hazeStart` close to the forward distance of the subject.
  A surface another `log 2 / hazeDensity` units away is halfway to
  `hazeColor`. Clear depth skips both contact and haze. To disable haze, use
  zero density.
* **Shafts.** Project the light into top-left-origin UV and set
  `shaftStrength` to zero when it is behind the camera. Twenty-four
  stratified samples count open sky toward the light. A bright opaque
  surface blocks it. Samples outside the image contribute zero. At
  `shaftDistance` the additive veil on a surface reaches half strength.
  Open sky receives the full distance factor. The sample pattern is fixed
  in screen space. Narrow gaps can shimmer in motion. This approximation
  has no information about hidden or offscreen occluders.

Zero all three strengths (including haze density) for a colour reference.
Invalid camera parameters and nonfinite controls bypass the effect.
Keep intermediate products in the representable floating-point range.
The [GPU checks](../tests/ReliefGPU.hs) exercise tilted planes, contact,
a distant silhouette, five known distances, an opening in a wall, and
separate HDR colour and depth producers. To check the generated shader
independently, run the following with SPIRV-Tools installed.

```powershell
cabal run relief-gpu -- --emit-spirv relief.spv
spirv-val --target-env vulkan1.3 relief.spv
cabal run relief-gpu -- --emit-tight-spirv tight.spv
spirv-val --target-env vulkan1.3 tight.spv
cabal run relief-gpu -- --emit-stable-spirv stable.spv
spirv-val --target-env vulkan1.3 stable.spv
```

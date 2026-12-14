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

## Tune the three cues separately

* **Contact.** Turn off haze and shafts. Raise `contactRadius` in world units
  until the foot of a column separates from its plinth. Eight pairs sample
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
```

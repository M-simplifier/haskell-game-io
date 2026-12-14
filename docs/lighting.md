# Lighting a wet platform

To see the lights in motion, [photograph a porcelain orrery in Beacon](#follow-the-shadow-in-beacon)
at two different times. To build up a material from scratch, start here.

Move an amber strip over a dark floor. Increase the wet coverage to bring
out its reflection. Then turn on a row of blue lamps, one at a time. The
same fragment shader handles each change.

The Haskell blocks below form one module, `WetFloor.hs`. Use world-space
vertices and normals with the default vertex shader. The output is linear
RGB for an `RGBA16Float` target. Apply exposure and display conversion in
your final pass.

## Start with one material

```haskell
module WetFloor (Floor, withFloor, passes) where

import Control.Exception (bracket)
import Data.ByteString.Builder (Builder, toLazyByteString)
import qualified Data.ByteString.Lazy as Lazy
import GameIO.Graphics
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Lighting as L
import qualified GameIO.Graphics.Surface as S

tile :: S.Surface l
tile = (S.surface (S.v3 0.08 0.09 0.12)) { S.roughness = 0.72 }
```

For dry tile, `S.shade hit tile [S.PointLight position intensity 0.1]`
already gives a highlight. The last argument bounds inverse-square falloff
within 0.1 world units. Set `S.metallic` to 1 for metal. Its base color
then tints the reflection and its diffuse response vanishes.

## Move the reflection and cast a shadow

Uniform 0 holds the eye position and wet coverage. Uniform 1 holds train X,
the number of lamps switched on, a shadow bias and a spare component.
The next four uniforms are the columns of the light's view-projection matrix.

```haskell
fixedLights :: S.Geometry l -> [S.Light l]
fixedLights hit =
  let controls = S.uniform 1
      center = S.v3 (S.x controls) 1.4 (-2.8)
      half = S.v3 1.5 0 0
      amber = L.strip hit (center - half) (center + half) (S.v3 16 6 2) 0.08
      lightVP = MakeMat4 (S.uniform 2) (S.uniform 3) (S.uniform 4) (S.uniform 5)
      clip = MatrixVector lightVP (S.rgba (S.position hit) 1)
      visible = L.pcf3x3 Texture0 (1/512) (S.z controls) clip
      sky = S.Sun (S.v3 3 5 (-2)) (S.v3 0.33 0.43 0.7)
  in [amber, L.shadow visible sky, S.Ambient (S.v3 0.14 0.17 0.23)]
```

Only the sky light casts this shadow. Its direction points **toward** the
source. Pass the receiver position in light clip space, before dividing
by W. For a rectangular map, give `pcf3x3` the vector
`S.v2 (1/width) (1/height)`. It compares nine nearest D32 samples and
averages the results. `L.hardShadow Texture0 bias clip` takes one sample.
Both use Vulkan depth in [0,1] and count equality as lit. Bias moves the
receiver toward the light in depth units. Too much detaches the shadow.
Taps clamp at the border. Receivers outside the light frustum, including
those with W at or below 1e-20, get full visibility.
[GPU Gems, chapter 11](https://developer.nvidia.com/gpugems/gpugems/part-ii-lighting-and-shadows/chapter-11-shadow-map-antialiasing)
explains why the comparisons come first.

## Switch lamps on without recompiling

```haskell
rows :: [Builder]
rows =
  [ L.pointRow (Vec3 (-2) 0.9 0.5) (Vec3 0.2 0.8 3) 0.12
  , L.pointRow (Vec3    0  0.9 0.5) (Vec3 0.1 1.2 2) 0.12
  , L.pointRow (Vec3    2  0.9 0.5) (Vec3 0.4 0.6 4) 0.12
  ]

floorShader :: LoopLimit -> FragmentShader
floorShader limit = FragmentShader $
  let eye = S.uniform 0
      hit = S.geometry (S.xyz eye)
      p = S.position hit
      grain = S.noise2 (S.scale 6 (S.v2 (S.x p) (S.z p)))
      rough = S.mix 0.23 0.48 grain
      wet = S.w eye
      fixed = L.coatedShade hit tile wet rough (fixedLights hit)
      active = CountFromFloat (S.y (S.uniform 1))
      lamp = L.pointTable Texture1 (fromIntegral (length rows))
      extra = L.sumLights limit active lamp (L.coatedLight hit tile wet rough)
  in S.rgba (fixed + extra) 1
```

`coatedShade` adds the material's emission once. `coatedLight` and
`S.reflectedLight` return only the reflection from one light, so adding
a lamp cannot multiply the emission. At zero coverage this reduces to
the dry material. The roughness of the upper layer varies across the floor.

Each `pointRow` takes the same arguments as `S.PointLight`, on the CPU.
It packs two RGBA32Float texels, XYZ and radius followed by linear RGB
intensity and a spare zero. Use nearest filtering. The table height stays
fixed when the count changes. `sumLights` accepts any indexed source and
emits one `foldCount` loop with a validated limit of at most 64. The work
per fragment still grows with the active count. Keep screen derivatives
outside a loop whose count varies across a pixel quad.

## Connect the two passes

```haskell
data Floor = Floor Material Texture RenderTarget Mat4

withFloor :: Renderer -> (Floor -> IO a) -> IO a
withFloor renderer use = do
  let n = length rows
  limit <- maybe (fail "At most 64 lamps") pure (loopLimit (fromIntegral n))
  projection <- either (fail . show) pure (orthographicMat4 12 1 0.05 18)
  view <- either (fail . show) pure (lookAtMat4 (Vec3 3 5 (-2)) (Vec3 0 0 0) (Vec3 0 1 0))
  let config = MaterialConfig WorldDepth defaultVertexShader (floorShader limit)
      pixels = Lazy.toStrict (toLazyByteString (mconcat rows))
      upload = createTextureFloat32 renderer Nearest RGBA32Float 2 n pixels
  bracket (createRenderTarget renderer RGBA8 512 512) (destroyRenderTarget renderer) $ \depth ->
    bracket upload (destroyTexture renderer) $ \lamps ->
      bracket (createMaterial renderer config) (destroyMaterial renderer) $ \paint ->
        use (Floor paint lamps depth (multiplyMat4 projection view))

passes :: Floor -> RenderTarget -> Mat4 -> Mesh -> [Mesh] -> Vec4 -> Vec4 -> [RenderPass]
passes (Floor paint lamps depth lightVP) output camera ground casters eyeWet controls =
  let clear = Color 0 0 0 1
      cast mesh = WorldDraw mesh Nothing lightVP
      textures = [(Texture0, renderTargetDepth depth), (Texture1, lamps)]
      inputs = ShaderInputs textures (eyeWet : controls : mat4Columns lightVP)
      draw = WorldDrawWith ground paint inputs camera
  in [ RenderPass depth (Frame clear (map cast casters) [])
     , RenderPass output (Frame clear [draw] []) ]
```

Keep `withFloor` around your render loop. For a camera at (0,2,5), try
`passes floorData output camera ground casters (Vec4 0 2 5 0.85) (Vec4 0 3 0.001 0)`.
Submit the result to `renderOffscreen`. The first pass draws the shadow
casters from the light. The second draws just the floor. Add any visible
props to that second frame with their own materials. Move the strip with
the first component of the last vector. Change its second component from
0 to 3 to see each lamp appear.

## What the approximations mean

* The [base model](shaders.md) and the coat both use single-scattering GGX,
  correlated Smith visibility and Schlick Fresnel. Perceptual roughness is
  clamped to [0.05,1]. The coat has normal reflectance 0.04. It attenuates
  the base once by its Fresnel reflection times coverage. This follows the
  [layering model in Filament](https://google.github.io/filament/main/filament.html)
  with Smith visibility on both layers. It omits refraction, changes in the
  base index of refraction and repeated bounces. A wet sheen still needs
  actual light sources. To reflect scenery, supply another view or probe.
* `strip` uses total intensity across the segment. It averages inverse-square
  falloff along the line and evaluates the material in one direction, toward
  the point closest to the reflected view ray. This adapts the
  [representative point approach by Brian Karis](https://cdn2.unrealengine.com/Resources/files/2013SiggraphPresentationsNotes-26915738.pdf).
  It can exaggerate very narrow highlights. Split a strip crossing the
  surface horizon into shorter segments and distribute its intensity.
  The radius bounds attenuation by increasing the squared distance along
  the line just enough to keep the nearest sample at least that far away.
  Point lights and strips both have a minimum effective radius of 0.0001.
* For a spotlight, try `L.spot hit (L.Cone (S.v3 0 (-1) 0) 0.96 0.72) position intensity radius`.
  The axis points out of the lamp. The cosine thresholds define the inner
  and outer half-angles. The squared transition follows the
  [Khronos punctual light model](https://github.com/KhronosGroup/glTF/blob/main/extensions/2.0/Khronos/KHR_lights_punctual/README.md#inner-and-outer-cone-angles).
  Equal thresholds make a hard edge. A zero axis extinguishes the beam.

## Follow the shadow in Beacon

The clock is out of view. Look for its minute marks on the floor, then
follow a hand across the porcelain rabbit. These commands take two
1280 by 960 photographs on a Vulkan adapter without opening a window.
The first argument is time in seconds, with a 12-second period.

```powershell
cabal run beacon -- 3.2 lamps.png
cabal run beacon -- 9.0 moon.png
```

In [Beacon.hs](../examples/Beacon.hs), follow one mesh through the picture.

1. `clock` builds the metal grille, leaving gaps between the marks.
   `G.combine` joins it to the sculpture and the floor. The first draw in
   `picture` sees this mesh from the sun. [`shadowCaster`](renderer.md#replay-a-list-from-the-light)
   keeps depth and skips colour writes. The second sees it from the
   camera and samples `depthOf Shadow`. Remove `clock phase` from `parts`
   to let the sun through. The rabbit still casts its own shadow.
   A partial clock can mean the grille crosses the near plane of the
   light camera. In `fromSun`, try changing `G.times 2.35 sun` to `sun`.
   Moving that camera back along the same axis restores the missing marks
   while keeping the direction of the sunlight.
2. `bindings` connects the light matrix, depth map and lamp table to the
   shader. In `lighting`, put `0` in place of `glaze` in both calls to
   the coated model. Watch the sharp reflection soften on the ears.
   The amount of metal in the brass still comes from the mesh.
3. `lights` positions the moving bulbs and supplies the very same positions
   to `pointRow`. Set the last component of `Vec4 x y z (fromIntegral rows)`
   in `render` to zero. The bulbs still glow, but their light disappears
   from the sculpture. Only the sun has a shadow map. The blue sky
   reflection and contact darkening are artistic fits.
4. The camera pass renders at twice the output dimensions in both axes.
   `highlights` gathers bright samples before the horizontal and vertical
   blur. `printImage` adds the glow to the HDR picture, applies exposure
   and a film curve, then uses a display gamma of 2.2. Check the links
   above the star at several times. Sampling the full-resolution highlights
   too sparsely can turn a tiny glint into a streak that flickers.

For a batch of stills, `render` accepts a size and a list of time and path
pairs. It keeps the programs and compositor alive across images. This
example rebuilds the single mesh and uploads the light table for each
photograph. A real-time animation can keep fixed geometry resident.

## Check the result

On Windows, `cabal run lighting-check` runs the CPU checks and a Vulkan
readback. [LightingSpec](../test/LightingSpec.hs) varies the active count
from zero through 64 and past the limit, then reduces it again. It also
checks an oblique view, a back-facing view and a coincident eye. It compares
every pixel with a Double reference that integrates the strip numerically
and counts shadowed pixels directly from rectangles. The tolerance is one
8-bit code value per channel. A useful regression case is pixel (0,3) in
the first trial. Three of its nine taps are lit. Replacing PCF with a
single comparison gives zero visibility there, which fails the CPU check.
Use `-- --cpu` for the CPU checks alone or
`-- --emit-shaders DIR` to write SPIR-V into an existing directory.

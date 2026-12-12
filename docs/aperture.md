# Depth-aware apertures

Render two worlds from the same camera and look through an opening between
them. The composite retains the depth of the visible world for subsequent
drawing and post-processing. The application supplies the opening’s shape,
the ray for each pixel, and the transition between worlds.

## Draw both views

Create two render targets with matching extents and the same view, projection,
and viewport. Clear their depth to one. Render the visible side of each world
into its own target. In particular, clip the other world’s geometry at the
plane of the opening. The compositor can reject an other-world fragment in
front of that plane, and the clip lets a surface farther along that ray make
it into the texture.

Bind the two targets to the full-screen material’s `ShaderInputs` in this
order. Use UVs that run from `(0,0)` at the top left to `(1,1)` at the bottom
right, aligned with the render targets’ texel centers.

| Slot | Texture |
| --- | --- |
| `Texture0` | `renderTargetTexture current` |
| `Texture1` | `renderTargetDepth current` |
| `Texture2` | `renderTargetTexture other` |
| `Texture3` | `renderTargetDepth other` |

Assign the material to a full-screen world draw in a fresh pass with
`WorldDepthLessOrEqual`. `renderTargetDepth` samples the red component of
the depth image with nearest filtering. The less-or-equal comparison lets
a selected sky pixel at depth one pass against a cleared attachment and
retain its original depth. [Vulkan fragment depth replacement](https://docs.vulkan.org/spec/latest/chapters/fragops.html#fragops-shader-depthreplacement), [Vulkan comparison operators](https://docs.vulkan.org/refpages/latest/refpages/source/VkCompareOp.html)

Opaque foreground geometry occludes the opening through its sampled depth.
Draw translucent foregrounds that should blend over either view after the
full-screen draw in the same pass, using the composited depth test.

## Shape the opening in world space

This camera looks down the negative Z axis at a plane through the world
origin. The projection uses a vertical field of view of `pi / 2` and a
16:9 aspect ratio. Positive values of `interior` identify the opening’s
elliptical interior. A camera with a different orientation can supply its
own origin, forward, right, and up vectors as uniforms.

```haskell
import GameIO.Graphics.Aperture
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S

opening :: FragmentShader
opening = depthComposite planeDepth interior id
  where
    eye = S.v3 0 0 2
    ray = S.v3 ((2 * S.x InterpolatedUV - 1) * (16 / 9))
               (1 - 2 * S.y InterpolatedUV) (-1)
    distance = portalIntersection eye ray (S.v4 0 0 1 0)
    planeDepth = perspectiveDepth 0.25 32 distance
    interior = letExpr (eye + S.scale distance ray) $ \point ->
      1 - S.x point * S.x point - 2 * S.y point * S.y point
```

Scale each ray so its dot product with the camera’s unit forward vector is
one. `portalIntersection` then returns forward view depth in world units,
including for oblique rays. Plane coefficients are `(nx, ny, nz, offset)` for
`dot normal position + offset = 0`. Negating all four coefficients describes
the same opening. A parallel ray or zero plane normal yields `-1`. Use finite
inputs and keep nonzero intermediates within the normal Float range. The
reference evaluator also maps nonfinite intersections to `-1`. Vulkan
implementations can flush subnormal values to zero, and portable handling of
NaNs and infinities requires Vulkan float controls. [Vulkan floating-point precision](https://docs.vulkan.org/spec/latest/appendices/spirvenv.html#spirvenv-precision-operation)

Use `perspectiveDepth` with the same near and far distances as
`perspectiveMat4`. It maps positive view depth `d` to window depth
`far * (d - near) / (d * (far - near))` inside the frustum. Its implementation
takes the differences and divides before combining the terms to preserve
precision without forming the large product. A positive hit before the near
plane has device depth zero so the opening remains visible as the camera
approaches it. A hit at or beyond the far plane, a nonpositive hit, and
reversed or nonpositive clip ranges yield one. The closest Float below one
is the upper bound for hits strictly inside the far plane. [Vulkan clip volume and viewport depth](https://docs.vulkan.org/guide/latest/depth.html)

The other view supplies both outputs where the opening depth is in `[0,1)`,
the interior value is strictly positive, and the sampled depth in each view
is at or behind the opening. The current view supplies both outputs
everywhere else, including the rim. Replace `id` with a shader expression
to tint the other view. The transform receives the other view’s sampled
color and runs in uniform control flow, so fine derivatives are available.

`portalIntersection` accepts rays from either side. When the camera crosses
the plane, swap which scene occupies the current and other slots. At the
eye-plane coincidence, `perspectiveDepth` closes the opening. An application
that needs a chosen side at that instant can give its ray origin a small
offset toward that side for the intersection calculation.

## Verify on Windows

```powershell
cabal test aperture-laws
cabal run aperture-gpu
cabal run aperture-gpu -- --capture .work/aperture
```

The portable tests compare known ray hits, the engine’s perspective matrix,
and explicit color/depth cases with the shader evaluator. The GPU executable
draws two overlapping scenes in 96×64 offscreen targets and checks every
pixel against analytic coverage and view-space distances. It exercises both
directions, occlusion by current geometry, rejection of other-world geometry
in front of the plane, near-plane crossing, parallel and behind-eye rays,
and far clipping and rounding. Its second pass reads the composited depth
attachment with two channels of precision and tests depth-one equality
separately. `--capture` writes the color and depth-probe PNGs using the
supplied path prefix.

## Reading depth back into a lens

With a perspective camera, the raw D32 channel is nonlinear. Use
`linearDepth near far z` to obtain positive eye depth along the camera
axis, or `reciprocalDepth near far z` for a lens whose blur scales with
inverse distance. Both take the same near and far distances as
`perspectiveMat4`. The far endpoint stays at the far plane when the
texture is clear. Invalid projections and nonfinite samples yield zero.
The inverse-depth form blends the two reciprocals directly to avoid
cancellation near the far plane. Depth quantization has already occurred
in the attachment and cannot be undone.

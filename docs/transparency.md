# Intersecting transparent surfaces

A droplet on the pane can cross an earlier drop. With ordinary alpha
blending the order of two differently coloured draws changes the result.
[`Lens`](../examples/station/Lens.hs) puts 4,200 droplets in a floating
point layer. It resolves the light from that layer after using the optical
thickness to bend the image of the station behind it.

## One attachment per depth interval

Clear an `RGBA16Float` layer to `Color 0 0 0 0`. Choose `WorldAdditive`
and have the fragment shader output `accumulate colour opacity`. Use
straight, linear RGB. Read the resulting texture in a later pass.

```haskell
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import GameIO.Graphics.Transparency

glass :: FragmentShader
glass = FragmentShader $
  let dye = S.xyz InterpolatedColor
      opacity = S.w InterpolatedColor
  in accumulate dye opacity

printGlass :: FragmentShader
printGlass = FragmentShader $
  let layer = resolve (SampleAt Texture0 InterpolatedUV)
      scene = S.xyz (SampleAt Texture1 InterpolatedUV)
  in S.rgba (S.through layer scene) 1
```

For opacity `a`, a sheet contributes optical thickness
`d = -log (1 - a)`. The additive blend unit multiplies the source RGB
by source alpha, and adds alpha itself with factor one. A single draw
therefore contributes `(d * colour, d)`. At a pixel with total thickness
`D`, transmittance is `exp (-D)`, the product of the individual
transmissions. Emitted light is the accumulated RGB times
`(1 - exp (-D)) / D`. The analytic limit of that factor at zero is one.

This is a well-mixed approximation within an interval. If a nearly opaque
red pane hides a blue one, their transmissions combine correctly but the
blue still contributes too much colour. Split the range at the foreground
silhouette and compose the intervals in order. Draw into each layer using
the same geometry and its own half-open depth range.

```haskell
visibleOpacity :: DepthRange l -> S.F l Float -> S.F l Float -> S.F l Float -> S.F l Float
visibleOpacity interval opaque z = inRange interval z . inFrontOf opaque z

stack :: FragmentShader
stack = FragmentShader $
  let layer slot = resolve (SampleAt slot InterpolatedUV)
      scene = S.xyz (SampleAt Texture2 InterpolatedUV)
  in S.rgba (S.through (layer Texture0 <> layer Texture1) scene) 1
```

Keep all three depths in the same units. `inFrontOf` assumes smaller
depths are nearer, with equality assigned to the opaque geometry. Pass
zero opacity for hidden fragments. Transparent draws do not populate
the depth buffer. Each additional interval costs another set of draws
and a texture. A single shader can read up to four textures.

## Error and validation

Opacity is saturated, then transmission is floored at 2^-20. A second
order expansion for small opacity and for the response near zero avoids
cancellation. Arithmetic still rounds on each half-float addition.
Contributions need to fit in half precision, including thickness times
HDR colour. A dense field can lose faint contributions or overflow.
Use a smaller exposure or more intervals when this matters.

Run `cabal run transparency-check`. The executable draws 84 photographs
across three depth splits, permuting sheets on both sides of the split.
It compares every RGBA8 pixel against a Double reference using products
of transmissions. The tolerance is less than two 8-bit steps. The cases
include an empty field, opacity one, faint repeated layers and an opaque
occluder at an exact depth boundary.

For background, see McGuire's [weighted blended transparency](https://casual-effects.blogspot.com/2015/03/implemented-weighted-blended-order.html)
and the discussion of [additive absorbance](https://arxiv.org/pdf/1912.08485#page=6).
The implementation here uses the optical thickness itself for the
colour weight and stores a single RGBA sum per interval.

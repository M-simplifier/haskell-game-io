# Fog, light shafts, and clouds

Use `GameIO.Graphics.Atmosphere` to add fog between the camera and a lit
surface, scatter a moving lamp through mist, or put an advected cloud layer
behind the scene. Each effect returns a `Surface.Transfer`. Apply it to the
surface or sky with `S.through`, then apply exposure and the display transform
to the result. The input and output are linear RGB radiance.

```haskell
import GameIO.Graphics.Atmosphere qualified as A
import GameIO.Graphics.Plan (Vec3)
import GameIO.Graphics.Surface qualified as S

stationMist :: S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3
stationMist eye hit litPlatform =
  S.through (A.heightFog 0.12 0.25 0.45 blueMist eye hit) litPlatform
  where blueMist = S.v3 0.05 0.12 0.24
```

With one world unit per metre, this mist removes about 11% of background
light per metre at and below 0.25 m. Its extinction decreases exponentially
above that height with a falloff of 0.45 per metre. The source color is the
radiance approached along a very long path through the mist. It can exceed
the display range if the scene uses HDR.

Use `A.fog` for constant extinction, with the camera-to-surface length in
world units. `A.heightFog` integrates the height profile directly between
world positions, including horizontal rays and rays that cross the base
plane. `A.heightOpticalDepth` exposes that integral before it becomes a
transfer. Behind glass, compose transfers from the eye outward, for example
`S.through (nearMist <> glass <> farMist) farColor`. Each transfer in this
chain describes its own segment. [Physically Based Rendering, Transmittance](https://pbr-book.org/4ed/Volume_Scattering/Transmittance)

## Put a moving light in the mist

A single evaluation at the midpoint works when the light changes slowly over
the segment. A narrow beam that intersects the ray off center needs
sampling along the ray. Choose the sample count with `A.marchSteps` at
setup and handle `Nothing` for counts outside 1–64. The count belongs to
the shader. Lamp transforms, intensity and cone angles can come from
uniforms every frame.

```haskell
trainFog :: A.MarchSteps -> S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3
         -> S.F l Vec3 -> S.F l Vec3 -> S.F l Vec3
trainFog steps eye hit lampPosition lampOutward litScene =
  S.through (A.marchVolume steps alongRay eye hit) litScene
  where
    lamp = A.Spotlight
      { A.spotOrigin = lampPosition
      , A.spotDirection = lampOutward
      , A.spotIntensity = S.v3 6.5 3.1 0.8
      , A.spotMinRadius = 0.7
      , A.spotInnerCosine = 0.97
      , A.spotOuterCosine = 0.87
      }
    alongRay ray p = A.scatteringSample extinction (ambient + beam)
      where
        extinction = 0.12 * exp (-0.45 * S.maxE 0 (S.y p - 0.25))
        ambient = S.v3 0.05 0.12 0.24
        beam = S.scale 0.82 (A.spotScattering lamp 0.42 ray p)
```

The marcher gives the field the unit ray pointing into the scene and the
sample position in world space. A positive asymmetry concentrates scattering
when the camera looks toward the lamp. The cone softens between the two
cosines, and `spotMinRadius` caps the inverse-square attenuation near the
lamp. Multiply the beam by visibility at each sample to introduce a shadow
or a patterned beam. Supply the nearest opaque world position as `hit`,
or a finite background point for a sky ray. In a screen-space pass,
reconstruct the world position from depth and the camera projection before
calling the marcher.

Last Platform evaluates its moving headlight at the midpoint of the
eye-to-surface segment, then feeds the result into analytic height fog.
[Last Platform](last-platform.md)

`A.scatteringSample` uses the same asymptotic source color as `A.fog`.
For custom transport, `VolumeSample` takes the gray extinction and the
linear RGB radiance added per world unit. Add samples with `<>` for
media that overlap at a point. Compose `S.Transfer` values with `<>`
for segments that occur in front of one another. For every midpoint,
the marcher treats both coefficients as constant over that step and solves
transmittance and added radiance over the step in closed form.
[Physically Based Rendering, The Equation of Transfer](https://www.pbr-book.org/4ed/Light_Transport_II_Volume_Rendering/The_Equation_of_Transfer)

## Tint a distant view

`A.aerialPerspective` accepts an `AirColumn` with RGB Rayleigh optical
depths and gray aerosol optical depth. For a local scene with distinct
height profiles, compute each column with `A.heightOpticalDepth`. Use
unit extinction for the molecular profile and scale that column length by
its three extinction coefficients. Pass incident RGB irradiance and the
cosine between the eye ray and the direction toward the light. A Rayleigh
phase function gives the molecular part its angular response, and aerosol
albedo with Henyey–Greenstein phase shapes the haze around the light.

Transmittance follows Beer’s law for the sum of the two optical depths.
The inscattering calculation treats the column as a uniform mixture with
fixed illumination and angle. This gives an inexpensive approximation
for local haze with a distant light. Planetary horizon and twilight
rendering require curvature and illumination along the light path, with
additional care for multiple scattering. [Bruneton and Neyret, Precomputed Atmospheric Scattering](https://doi.org/10.1111/j.1467-8659.2008.01245.x)

## Shape and move a cloud layer

```haskell
cloudAt :: S.F l Float -> S.F l Vec3 -> A.VolumeSample l 'FragmentStage
cloudAt seconds p = A.scatteringSample (0.09 * A.cloudDensity layer p) litCloud
  where
    layer = A.CloudLayer
      { A.cloudBaseY = 65
      , A.cloudTopY = 92
      , A.cloudScale = 18
      , A.cloudCoverage = 0.8
      , A.cloudErosion = 0.35
      , A.cloudOffset = S.v3 (2 * seconds) 0 (-0.8 * seconds)
      }
    litCloud = S.v3 0.83 0.78 0.71
```

Import `FragmentStage` from `GameIO.Graphics.Shader` with `DataKinds`
for this signature. Pass `\_ p -> cloudAt seconds p` as the field.
Clip the segment to the cloud slab and the opaque scene where possible.
The density grows quickly above the base and tapers near the top. Coverage
controls how much of the layer fills, erosion breaks up cloud edges, and
offset shifts the billows without moving the layer planes. Changing the
vertical offset moves billows through the same height profile. Feed a local
light estimate into the source to shape bright rims and shaded interiors.
The test scene uses one extra density sample toward the light as an
approximation to cloud shadows. Its density shaping follows the general
practice of combining a height profile, billow shape and edge erosion.
[Schneider and Vos, Nubis, SIGGRAPH 2017](https://www.advances.realtimerendering.com/s2017/Nubis%20-%20Authoring%20Realtime%20Volumetric%20Cloudscapes%20with%20the%20Decima%20Engine%20-%20Final%20.pdf)

## Precision and cost

Use finite positions and settings with representable intermediate values.
Keep the cloud’s scaled noise coordinates and the adjacent lattice corners
within the signed 32-bit range. World coordinates near the camera preserve
more sub-cell detail in Float. The exponential helper uses a Taylor expansion
at small optical depth to keep the contribution of a very thin medium.

Analytic fog takes constant work per fragment. Marching costs one field
evaluation per step. The cloud density uses three cubic value-noise
evaluations within the layer, and an additional shadow probe adds another
density evaluation. Narrow beams and fine cloud details need steps short
enough to resolve them. Compare neighboring sample counts in motion and
keep the interval close to the volume. Divergent field expressions require
care with implicit texture gradients and screen-space derivatives.

## Verify on Windows

```powershell
cabal run atmosphere-check
cabal run atmosphere-check -- --capture atmosphere
cabal run atmosphere-check -- --emit-spirv atmosphere
```

The check exercises constant and height-varying extinction, thin fog,
phase orientation, composition of overlapping media, and midpoint
convergence against a continuous integral. The Vulkan pass compares
every 96 × 64 pixel of the height fog, RGB air column, and moving
light scenes with independent Double references. It probes cloud pixels
against the shader interpreter and checks that wind changes the rendered
silhouette. The console prints Vulkan timestamp measurements for those
offscreen passes when the adapter supplies them. The capture flag encodes
the test colors to sRGB and writes opaque PNGs for inspection.

On Windows x64 with an RTX 3050 6 GB Laptop GPU and Khronos validation
enabled, the independent references and the two cloud probes differed
from GPU readback by at most one RGBA8 code value per channel. The GPU
timestamps for these 96 × 64 passes were about 0.007 ms for height fog
and the air column, 0.020–0.022 ms for the 48-step shaft, and
0.080–0.098 ms for the 24-step clouds with a shadow probe. Those
intervals describe the test passes at this extent.

A direct GHC 9.14.1 `-O1` build of the Windows test executable took
18.8 s from an empty output directory and 3.1 s when recompiling the
atmosphere module and the test. GHC 9.6.7 also type-checked the test
and its dependencies. The four emitted modules passed `spirv-val`
with the Vulkan 1.2 target.

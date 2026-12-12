# A material is a Haskell expression

Start with a world-space normal, a point on the surface and a camera.
This module builds a fragment shader for a metal object seen through
colored mist. Set uniform slot 0 to the camera position in world units and
slot 1 to the position of a moving lamp. Write the linear RGB result to
an RGBA16Float target before exposure and display conversion.

    module Lamp (lamp) where

    import GameIO.Graphics.Shader
    import qualified GameIO.Graphics.Surface as S

    lamp :: FragmentShader
    lamp = FragmentShader $
      let eye = S.xyz (S.uniform 0)
          hit = S.geometry eye
          metal = (S.surface (S.v3 0.92 0.55 0.22))
            { S.metallic = 0.9, S.roughness = 0.33 }
          lights = [ S.PointLight (S.xyz (S.uniform 1)) (S.v3 18 12 8) 0.1
                   , S.Sun (S.v3 1 2 3) (S.v3 0.6 0.7 1)
                   , S.Ambient 0.18 ]
          distance = S.norm (eye - S.position hit)
          mist = S.medium (S.v3 0.04 0.025 0.012) (S.v3 0.12 0.23 0.4) distance
      in S.rgba (S.through mist (S.shade hit metal lights)) 1

Use a world or surface vertex shader that passes positions and normals in
that same coordinate system. The default vertex shader forwards the source
attributes unchanged. For an instanced mesh, read InstanceRoot,
InstanceParameters and InstanceColor in the vertex stage. The instanced
stream supplies corner position and those three attributes. Construct UVs
and normals explicitly for each instance when the defaults would be wrong.

## What the author controls

* S.F l a and S.V l a select fragment or vertex expressions. Functions
  polymorphic in the stage work in both. Arithmetic on vectors is componentwise,
  literals broadcast, and S.scale multiplies a vector by a scalar. A host list
  of lights specializes the program. Their parameter values can change per draw.
  S.uniform returns zero outside the 48 slots. Use uniformSlot and Uniform
  when an invalid layout should stop material creation.
* S.shade uses the [GGX and correlated Smith model described in Filament](https://google.github.io/filament/main/filament.html).
  The normal-incidence dielectric reflectance is 0.04. Perceptual roughness
  has a floor of 0.05. Light directions point toward the source. A point
  source uses inverse-square attenuation bounded by its radius. Ambient
  supplies diffuse irradiance. Reflections, shadows and indirect light need
  scene data or another pass.
* Transfer represents a layer of emitted and transmitted RGB light.
  Combine layers from the eye outward with (<>) and finish with S.through.
  For example, S.through (air <> window <> water) seabed evaluates along
  one path in linear light. S.glass takes the reflected color. Supply the
  refracted background sample yourself. S.medium uses exponential extinction.
  S.phaseHG follows the [Henyey-Greenstein phase function](https://pbr-book.org/4ed/Volume_Scattering/Phase_Functions)
  with positive cosine looking toward the light. S.filmic applies the
  [Narkowicz curve](https://knarkowicz.wordpress.com/2016/01/06/aces-filmic-tone-mapping-curve/)
  before the display transfer function.
* Distance functions are negative inside. Combine disk and roundedBox with
  union, intersection or subtractShape. Apply S.coverage to the resulting
  scalar in uniform fragment control flow for a pixel-wide transition.
* S.choose evaluates both GPU operands. S.branch introduces structured
  control flow. Compute S.fwidth and other derivatives outside divergent
  branches. Explicit letExpr and letVertex give a computation a specific
  dominating location. Local bindings retain the original rank-2 scope.
  For dynamic iteration foldCount caps the requested count at its validated
  limit, at most 64. SampleAt uses explicit mip level zero in both stages.

## Replacing depth

DepthFragmentShader depth rgba and MaskedDepthFragmentShader discard depth rgba
write window-space Z for every surviving pixel. True discards both outputs.
For a standard Vulkan projection with a [0,1] viewport depth range, supply
clip Z divided by clip W. Distances in meters and depths from an unrelated
projection must first be transformed into the receiving view. Use finite
inputs. Replacement depth saturates to [0,1]. The CPU fallback for NaN is 1.
Vulkan floating-point modes can differ for exceptional inputs.
Only the replacement variants declare
[DepthReplacing and FragDepth](https://docs.vulkan.org/refpages/latest/refpages/source/FragDepth.html).
The pipeline still controls the depth comparison and writes. In particular,
an overlay with depth testing disabled cannot occlude later world geometry.

## How sharing works

The compiler builds a graph keyed by operation, result type and ordered
operands. Literal bits, component indices and result references are distinct.
Constants use their exact bits. Control-flow nodes include their bodies and
loop variables use lexical levels. A local GHC StableName table accelerates
visits to Haskell values reused by ordinary let. Hash matches require name
equality. A cache miss falls back to structural interning. Object identity
never determines a serialized ID. The tiny unsafePerformIO boundary obtains
only a stable name, with no mutable global table or unsafe coercion.

Scheduling reuses a value only where its definition dominates the use.
The compiler lifts expressions required by both arms before a split.
Both arms inherit the parent environment. An arm's local results stay in
that arm, and its actual exit label feeds OpPhi. Loop-carried values have
the same discipline. The compiler avoids hoisting a texture read over a
branch that intentionally guards it. Shared instructions in disjoint arms
can therefore appear twice. To avoid exponential *host-side construction*,
bind and reuse subexpressions instead of recursively building independent
copies. A graph pass cannot recover time already spent constructing a tree.

## Verification

Run the portable laws, then the hidden Windows test with a Vulkan adapter.
For an external validator, create an empty directory named spv first.

    cabal test shader-laws
    cabal run shader-check
    cabal test shader-laws --test-options="--emit-shaders spv"
    cabal run shader-check -- --emit-shaders spv
    Get-ChildItem spv -Filter *.spv | ForEach-Object {
      spirv-val --target-env vulkan1.3 $_.FullName
      if ($LASTEXITCODE) { throw $_.Name }
    }

The portable recurrence in [ShaderLaws](../test/ShaderLaws.hs) shares each
intermediate between two operands and reuses the final value in RGB. At 96
steps the generated fragment module has 96 multiplies, one input load and
4,704 bytes on GHC 9.14.1. A separate scalar recurrence checks the result.
This measures code growth, not execution time on the GPU.

[ShaderGPU](../tests/ShaderGPU.hs) compares the typed CPU evaluator and
actual color and sampled D32 depth with fixed expected values in both draw
orders and with the subject alone. The Windows RTX 3050 Laptop check allowed
one 8-bit code value on readback. A deliberate change to write the original
raster depth passed SPIR-V validation and failed the depth observation
(191 instead of 64). The observations cover these fixtures and driver,
with application-supplied texture lookup on the CPU. They do not imply
bitwise agreement for transcendental functions or arbitrary hardware.

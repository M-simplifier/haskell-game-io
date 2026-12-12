# Pose a rig and place it in a world

Use `GameIO.Motion` to animate an actor in model space. A `Transform` contains
translation, rotation, and scale in that order. With column vectors, it acts
as `T * R * S`. Each joint first acts in its parent frame. A root acts in
the model frame. The actor's world matrix comes from the application and
can change without resampling the pose. [glTF transform conventions](https://registry.khronos.org/glTF/specs/2.0/glTF-2.0.html#transformations)

## Turn one wing at its hinge

Declare the root before its two children. The wing meshes in this example
are authored in their own joint coordinates, with the hinge at the origin.

```haskell
import GameIO.Graphics.Plan (Mat4, Vec3(..), multiplyMat4)
import GameIO.Motion

rightWing, leftWing :: Joint
rightWing = Joint 1
leftWing = Joint 2

wingLocal :: Float -> Rotation -> Transform
wingLocal x rotation = Transform (Vec3 x 0 0) rotation (Vec3 1 1 1)

wingRig :: Either MotionError Rig
wingRig = makeRig
  [ JointSpec Nothing identityTransform
  , JointSpec (Just (Joint 0)) (wingLocal 2 identityRotation)
  , JointSpec (Just (Joint 0)) (wingLocal (-2) identityRotation)
  ]

wingPose :: Rig -> Float -> Either MotionError Pose
wingPose rig bank = poseWith (bindPose rig)
  [(rightWing, wingLocal 2 (rotationZ bank))]

placePart :: Mat4 -> Pose -> Joint -> Maybe Mat4
placePart worldFromModel pose joint =
  multiplyMat4 worldFromModel <$> jointMatrix (modelMatrices pose) joint
```

`poseWith` replaces absolute local transforms, so the right wing keeps its
two-unit hinge offset as it rolls. A transition can place the same pose in a
second world by calling `placePart` with the new `worldFromModel`. For rendering,
multiply the result by the camera's view-projection matrix on the left.

`interpolatePose` blends local transforms before solving the joint hierarchy.
For example, interpolating two root rotations moves a child's hinge around the
root along an arc. The poses must share the same joint order, parents and bind
transforms. Translation and scale vary linearly. Rotation uses shortest-arc
spherical interpolation, with normalized linear interpolation for nearly
identical orientations. Angles use radians. Fractions outside `[0,1]` pick the
nearest endpoint, and NaN picks the earlier pose. [Ken Shoemake, *Animating Rotation with Quaternion Curves*](https://www.cs.cmu.edu/~kiranb/animation/p245-shoemake.pdf)

A rig can contain several roots. Invalid parents, unusable inverse binds,
and nonfinite model matrices produce `MotionError`. A bind scale needs an
inverse. A pose may flatten a joint or use negative scale. World placement
can also include scale, in which case lit materials need to transform normals
accordingly.

## Deform a continuous mesh

Paint the bind geometry in the rig's model space. Supply one list of
`Influence joint weight` values for each vertex to `bindMesh`. The binding
validates joint indices and weights and normalizes the positive weights. Reuse
the bound mesh and compute `skinPalette pose` once per sampled pose. Each palette
entry is the posed joint's model matrix multiplied by its inverse bind matrix.
This sends each rest vertex into the joint's bind-local frame before moving it
with the current joint. [Khronos skinning tutorial](https://github.khronos.org/glTF-Tutorials/gltfTutorial/gltfTutorial_020_Skins.html)

`skinMesh` returns `MeshData` with deformed positions and normals, ready for
`createMesh` or CPU geometry work. It preserves the mesh indices, colors, UVs,
and extra attributes. Normals use the normalized inverse transpose of the
blended linear transform with weights held fixed. For a collapsed transform,
the cofactor still gives a normal where two independent tangent directions
survive. When that gives a zero vector, the original normal direction is used.
This approximation leaves out the derivative of the weights across the mesh.
[SIGGRAPH skinning course, §6](https://skinning.org/direct-methods.pdf#page=9)

### Drive the vertex shader with the same palette

`paletteRows` emits three `Vec4`s in joint order. Each joint occupies 48 bytes
at a 16-byte row stride. The fourth homogeneous row is implicit. Dot the three
rows with `(x,y,z,1)` to get the joint's contribution to a point. Blend the
points or blend the rows and apply them once. To get a direction, use a fourth
component of zero. For skinned lighting, apply the normal transform described
above.

For a native material using two fixed joints, put the second joint's weight in
`VertexWithDetails`'s `extra.x`, use `1 - weight` for the first joint, and upload
the rows with `ShaderInputs [] (paletteRows palette)`. The following shader
expects a two-joint rig with its rows occupying slots 0 through 5.

```haskell
import GameIO.Graphics.Shader qualified as S

twoJointShader :: Maybe S.VertexShader
twoJointShader = case traverse S.uniformSlot [0 .. 5] of
  Just [x0, y0, z0, x1, y1, z1] -> Just (S.VertexShader
    (S.Transform (S.Homogeneous (S.MakeVec3 (axis x0 x1) (axis y0 y1) (axis z0 z1))))
    S.VertexUV S.VertexColor)
  _ -> Nothing
  where
    axis first second =
      let w = S.Component S.X2 S.VertexExtra
          row = S.FloatBinary S.Float4 S.AddF
            (S.ScaleVector S.Vector4 (S.Uniform first) (1 - w))
            (S.ScaleVector S.Vector4 (S.Uniform second) w)
      in S.Dot S.Vector4 row (S.Homogeneous S.VertexPosition)
```

With the renderer's `uniformSlots` limit, reserve three slots per supplied
joint and count the material's other uniforms in the same budget. A small
fixed joint set fits the existing vertex attributes and uniform interface. A
larger palette can be consumed by the CPU path or packed for a renderer with
indexed skin attributes and a larger GPU buffer.

Run `cabal test motion-laws` to check interpolation, hierarchy, asymmetric
wing placement, bind inverse, weighted deformation, and the Haskell shader
interpreter's palette layout. These checks use the same public modules as a
game. Run `cabal run motion-gpu` on a supported Windows Vulkan host to
compare the GPU and CPU deformation paths through offscreen readback.

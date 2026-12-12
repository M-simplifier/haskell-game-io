-- The strict skinning fold carries twelve affine coefficients and a cursor.
{-# OPTIONS_GHC -fmax-worker-args=16 #-}

module GameIO.Motion.Skin
  ( Influence(..)
  , SkinMesh
  , SkinError(..)
  , bindMesh
  , skinInfluences
  , SkinPalette
  , skinPalette
  , paletteRows
  , jointSkinMatrix
  , skinMesh
  ) where

import Control.Monad (unless)
import Data.Array (Array, bounds, inRange, (!))
import Data.Bifunctor (first)
import qualified Data.List as List
import Data.Word (Word32)
import GameIO.Graphics.Plan
  ( Mat4, MeshData, PlanError, Vec3(..), Vec4(..), Vertex(..), meshData
  , meshIndices, meshVertices, vertexValues
  )
import GameIO.Motion.Rig
import GameIO.Motion.Transform (Affine(..), affineMatrix, finite)
import GHC.Float (double2Float, float2Double)

data Influence = Influence !Joint !Float deriving (Eq, Show)

data BoundVertex = BoundVertex !Vertex ![Influence] deriving (Eq, Show)
data SkinMesh = SkinMesh !Rig ![BoundVertex] ![Word32] deriving (Eq, Show)

data SkinError
  = WeightCountMismatch !Int !Int
  | InvalidWeight !Int !Joint
  | InvalidWeightJoint !Int !Joint
  | UnweightedVertex !Int
  | SkinRigMismatch
  | InvalidDeformedMesh !PlanError
  deriving (Eq, Show)

-- | Bind indexed geometry expressed in rig model space. Provide one list of
-- influences per mesh vertex. Positive weights are normalized once, preserving
-- order. Zero weights are discarded after validating their joint indices.
bindMesh :: Rig -> MeshData -> [[Influence]] -> Either SkinError SkinMesh
bindMesh rig mesh weights
  | supplied /= expected = Left (WeightCountMismatch expected supplied)
  | otherwise = do
      vertices <- traverse bindVertex (zip3 [0..] source weights)
      Right (SkinMesh rig vertices (meshIndices mesh))
  where
    source = meshVertices mesh
    expected = length source
    supplied = length weights
    count = jointCount rig
    bindVertex (index, vertex, influences) = do
      mapM_ (checkInfluence index) influences
      let total = List.foldl' (\s (Influence _ weight) -> s + float2Double weight) 0 influences
      unless (total > 0) (Left (UnweightedVertex index))
      Right (BoundVertex vertex
        [Influence joint (double2Float (float2Double weight / total))
        | Influence joint weight <- influences, weight > 0])
    checkInfluence index (Influence joint@(Joint slot) weight)
      | slot < 0 || slot >= count = Left (InvalidWeightJoint index joint)
      | not (finite weight) || weight < 0 = Left (InvalidWeight index joint)
      | otherwise = Right ()

-- | The normalized influences in mesh vertex order.
skinInfluences :: SkinMesh -> [[Influence]]
skinInfluences (SkinMesh _ vertices _) = [weights | BoundVertex _ weights <- vertices]

data SkinPalette = SkinPalette !Rig !(Array Joint Affine) deriving (Eq, Show)

-- | Each matrix is the posed model-space joint matrix times the joint's
-- inverse bind matrix. The same palette can deform several meshes on a rig.
skinPalette :: Pose -> Either MotionError SkinPalette
skinPalette pose = SkinPalette (poseRig pose) <$> skinAffines pose

jointSkinMatrix :: SkinPalette -> Joint -> Maybe Mat4
jointSkinMatrix (SkinPalette _ matrices) joint
  | inRange (bounds matrices) joint = Just (affineMatrix (matrices ! joint))
  | otherwise = Nothing

-- | Three consecutive rows per joint, in rig order, for a shader uniform
-- array. Dot a row with (x,y,z,1) to compute one component of a skinned point.
paletteRows :: SkinPalette -> [Vec4]
paletteRows (SkinPalette _ matrices) = foldr prepend [] matrices
  where
    prepend (Affine x y z) rest = x : y : z : rest

-- | Linear blend skinning on the CPU. The triangles, UVs, colors, and extra
-- vertex attributes retain their original values. Positions and normals are
-- returned in the rig's model space.
skinMesh :: SkinPalette -> SkinMesh -> Either SkinError MeshData
skinMesh (SkinPalette rig matrices) (SkinMesh boundRig vertices indices)
  | rig /= boundRig = Left SkinRigMismatch
  | otherwise = first InvalidDeformedMesh (meshData (map deform vertices) indices)
  where
    -- bindMesh checks every slot against this rig's bounds.
    deform (BoundVertex source weights) = deformVertex (blended weights) source
    blended [Influence joint _] = matrices ! joint
    blended weights = List.foldl' addInfluence zeroAffine weights
    addInfluence result (Influence joint weight) = accumulate result weight (matrices ! joint)

zeroAffine :: Affine
zeroAffine = Affine zero zero zero
  where zero = Vec4 0 0 0 0

accumulate :: Affine -> Float -> Affine -> Affine
accumulate (Affine x y z) weight (Affine px py pz) = Affine (row x px) (row y py) (row z pz)
  where
    row (Vec4 a b c d) (Vec4 i j k l) =
      Vec4 (a + weight * i) (b + weight * j) (c + weight * k) (d + weight * l)

deformVertex :: Affine -> Vertex -> Vertex
deformVertex matrix source = case source of
  VertexWithDetails _ _ _ _ extra -> VertexWithDetails moved uv color litNormal extra
  _ -> VertexWithNormal moved uv color litNormal
  where
    (position, uv, color, normal) = vertexValues source
    moved = applyPoint matrix position
    litNormal = applyNormal matrix normal

applyPoint :: Affine -> Vec3 -> Vec3
applyPoint (Affine x y z) (Vec3 px py pz) = Vec3 (row x) (row y) (row z)
  where
    row (Vec4 a b c d) = a * px + b * py + c * pz + d

-- The cofactor matrix carries normals through the linear map at fixed
-- weights. Its scale cancels on normalization, so retain only the sign of
-- the determinant. Double intermediates cover the range of Float inputs.
applyNormal :: Affine -> Vec3 -> Vec3
applyNormal (Affine (Vec4 xx xy xz _) (Vec4 yx yy yz _) (Vec4 zx zy zz _)) normal@(Vec3 nx ny nz) =
  case unit3D (scale3D sign cofactorNormal) of
    Just transformed -> transformed
    Nothing -> case unit3D (wide3 normal) of
      Just original -> original
      Nothing -> normal
  where
    x = wide3 (Vec3 xx yx zx)
    y = wide3 (Vec3 xy yy zy)
    z = wide3 (Vec3 xz yz zz)
    cx = cross3D y z
    cy = cross3D z x
    cz = cross3D x y
    sign = if dot3D x cx < 0 then -1 else 1
    cofactorNormal = scale3D (float2Double nx) cx `plus3D`
                     scale3D (float2Double ny) cy `plus3D`
                     scale3D (float2Double nz) cz

data Vec3D = Vec3D !Double !Double !Double

wide3 :: Vec3 -> Vec3D
wide3 (Vec3 x y z) = Vec3D (float2Double x) (float2Double y) (float2Double z)

dot3D :: Vec3D -> Vec3D -> Double
dot3D (Vec3D x y z) (Vec3D a b c) = x * a + y * b + z * c

cross3D :: Vec3D -> Vec3D -> Vec3D
cross3D (Vec3D x y z) (Vec3D a b c) = Vec3D (y * c - z * b) (z * a - x * c) (x * b - y * a)

plus3D :: Vec3D -> Vec3D -> Vec3D
plus3D (Vec3D x y z) (Vec3D a b c) = Vec3D (x + a) (y + b) (z + c)

scale3D :: Double -> Vec3D -> Vec3D
scale3D s (Vec3D x y z) = Vec3D (s * x) (s * y) (s * z)

unit3D :: Vec3D -> Maybe Vec3
unit3D v@(Vec3D x y z)
  | lengthSquared > 0 && lengthSquared < 1 / 0 =
      let k = recip (sqrt lengthSquared)
      in Just (Vec3 (double2Float (x * k)) (double2Float (y * k)) (double2Float (z * k)))
  | otherwise = Nothing
  where
    lengthSquared = dot3D v v

{-# LANGUAGE RankNTypes #-}

-- | Camera-facing emissive segments with pixel-area filtering. Render after
-- opaque geometry in a linear, perspective world pass. Each segment tests
-- depth without writing it. There is no temporal history.
module GameIO.Graphics.LineCoverage
  ( Line(..)
  , Lines, withLines, drawLines
  , Sampling(..)
  , lineMesh
  , lineMaterial
  , lineMaterialWithProjection
  , lineDraw
  ) where

import Control.Exception (bracket)
import Data.List (findIndex)
import qualified GameIO.Graphics as G
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S

-- | Endpoints, positive full diameter in world units, straight linear RGB
-- and intensity. RGB can exceed one. Alpha scales the additive contribution
-- and is clamped to [0,1]. A segment viewed end-on covers zero area.
data Line = Line !G.Vec3 !G.Vec3 !Float !G.Color deriving (Eq, Show)

-- | A resident batch. Its lifetime includes both mesh and material.
data Lines = Lines !G.Mesh !G.Material

-- | Upload a nonempty batch and allocate the filtered material once.
-- Invalid input returns 'Left' before any resources are allocated.
-- For batches sharing a single material, use 'lineMesh' and 'lineDraw'.
withLines :: G.Renderer -> [Line] -> (Lines -> IO a) -> IO (Either G.PlanError a)
withLines renderer segments use = case lineMesh segments of
  Left problem -> pure (Left problem)
  Right geometry -> fmap Right $
    bracket (G.createMesh renderer geometry) (G.destroyMesh renderer) $ \mesh ->
    bracket (G.createMaterial renderer (lineMaterial AreaCoverage)) (G.destroyMaterial renderer) $
      use . Lines mesh

-- | Actual render-target extent, vertical field of view in radians and
-- world-to-clip transform. Returns 'Nothing' for invalid camera dimensions.
drawLines :: Lines -> (Int,Int) -> Float -> G.Mat4 -> Maybe G.WorldDraw
drawLines (Lines mesh material) size angle matrix = lineDraw size angle matrix [] mesh material

-- | The same geometry with a centre sample or with pixel-area coverage.
data Sampling = CentreSample | AreaCoverage deriving (Eq, Show)

-- | Keep endpoints resident. The middle quad spans the exact original
-- endpoints. Two narrow end quads extend coverage at constant endpoint
-- depth, so padding never moves an intersection with an opaque surface.
lineMesh :: [Line] -> Either G.PlanError G.MeshData
lineMesh linesToDraw
  | Just index <- findIndex invalidDiameter linesToDraw = Left (G.InvalidVertex (index * 8))
  | otherwise = G.meshData (concatMap corners linesToDraw)
      (concatMap indices (zipWith const [0,8..] linesToDraw))
  where
    invalidDiameter (Line _ _ diameter _) = diameter <= 0 || isNaN diameter || isInfinite diameter
    corners (Line a b diameter color) =
      [G.VertexWithDetails a (G.Vec2 end side) color b (G.Vec2 (diameter * 0.5) 0)
        | end <- [-1,0,1,2], side <- [-1,1]]
    indices i = [i + base + k | base <- [0,2,4], k <- [0,1,3,0,3,2]]

-- | Additive material for a mesh returned by 'lineMesh'.
lineMaterial :: Sampling -> G.MaterialConfig
lineMaterial = lineMaterialWithProjection (Transform . Homogeneous)

-- | Supply the scene's own homogeneous perspective projection when its depth
-- is computed by a custom vertex shader. Slot 0 remains the canvas parameter.
lineMaterialWithProjection
  :: (forall l. S.V l G.Vec3 -> S.V l G.Vec4) -> Sampling -> G.MaterialConfig
lineMaterialWithProjection project sampling =
  G.MaterialConfig G.WorldAdditive (lineVertex project sampling) (lineFragment sampling)

-- | Pair a 'lineMesh' and 'lineMaterial' with the actual render-target
-- extent and vertical field of view in radians. Extra uniforms begin at
-- slot 1. Invalid dimensions or too many uniforms return 'Nothing'.
lineDraw :: (Int,Int) -> Float -> G.Mat4 -> [G.Vec4] -> G.Mesh -> G.Material -> Maybe G.WorldDraw
lineDraw (width,height) fov transform extra mesh material
  | width <= 0 || height <= 0 || not (fov > 0 && fov < pi) = Nothing
  | not (focal > 0) || isInfinite focal = Nothing
  | not (null (drop (fromIntegral uniformSlots - 1) extra)) = Nothing
  | otherwise = Just (G.WorldDrawWith mesh material (G.ShaderInputs [] (canvas:extra)) transform)
  where
    focal = fromIntegral height / (2 * tan (fov * 0.5))
    canvas = G.Vec4 (2 / fromIntegral width) (2 / fromIntegral height) focal 0

lineVertex :: (forall l. S.V l G.Vec3 -> S.V l G.Vec4) -> Sampling -> VertexShader
lineVertex project sampling = SurfaceVertexShader $
  letVertex (project VertexPosition) $ \a ->
  letVertex (project VertexNormal) $ \b ->
  letVertex (clipNear a b) $ \first ->
  letVertex (clipNear b a) $ \lastPoint ->
  letVertex (S.xy (S.uniform 0)) $ \pixel ->
  letVertex ((S.xy lastPoint / S.splat (safeW lastPoint) -
              S.xy first / S.splat (safeW first)) / pixel) $ \spanPx ->
  letVertex (S.norm spanPx) $ \extent ->
  letVertex (S.scale (1 / S.maxE 0.0001 extent) spanPx) $ \tangent ->
  letVertex (S.v2 (negate (S.y tangent)) (S.x tangent)) $ \normal ->
  letVertex (S.choose (Compare Less (S.x VertexUV) 0.5) first lastPoint) $ \endpoint ->
  letVertex (safeW endpoint) $ \w ->
  letVertex (S.x VertexExtra * S.z (S.uniform 0)) $ \radiusScale ->
  letVertex (abs (S.x normal) + abs (S.y normal)) $ \axisWidth ->
  let padding = case sampling of
        CentreSample -> 0
        AreaCoverage -> axisWidth * 0.5 + 0.02
      at = S.saturate (S.x VertexUV)
      extension = (S.x VertexUV - at) * padding
      u = at * extent + extension
      v = S.y VertexUV * (radiusScale / w + padding)
      offset = S.scale extension tangent + S.scale v normal
      plane = S.xy endpoint + S.scale (S.w endpoint) (offset * pixel)
      visible = BoolBinary Both
        (BoolBinary EitherTrue (Compare LessEqual 0 (S.z a)) (Compare LessEqual 0 (S.z b)))
        (Compare Greater extent 0.0001)
      clip = S.choose visible (S.v4 (S.x plane) (S.y plane) (S.z endpoint) (S.w endpoint))
                (Constant4 (G.Vec4 0 0 (-1) 1))
  -- Perspective interpolation divides by clip W. Multiply pixel offsets by
  -- W here and recover them with the interpolated W in the fragment stage.
  in VertexOutputs clip (S.v2 (u*w) (v*w)) VertexColor (S.v3 w extent radiusScale)
       (S.v3 (abs (S.x normal)) (abs (S.y normal)) 0) VertexPosition VertexNormal VertexExtra
  where
    safeW p = S.maxE 1e-7 (S.w p)
    -- Clip the centreline before any divide. The renderer still clips the quad.
    clipNear p q =
      letExpr (S.z p) $ \z ->
      letExpr (S.saturate (negate z / S.maxE 1e-20 (S.z q - z))) $ \t ->
      S.choose (Compare Less z 0) (S.mix p q t) p

lineFragment :: Sampling -> FragmentShader
lineFragment CentreSample = FragmentShader $
  S.rgba (S.xyz InterpolatedColor) (S.saturate (S.w InterpolatedColor))
lineFragment AreaCoverage = FragmentShader $
  letExpr (S.x InterpolatedPosition) $ \w ->
  letExpr (S.x InterpolatedUV / w) $ \along ->
  letExpr (S.y InterpolatedUV / w) $ \across ->
  letExpr (S.z InterpolatedPosition / w) $ \radius ->
  letExpr (S.maxE (S.x InterpolatedNormal) (S.y InterpolatedNormal)) $ \major ->
  letExpr (S.minE (S.x InterpolatedNormal) (S.y InterpolatedNormal)) $ \minor ->
  letExpr ((major + minor) * 0.5) $ \support ->
  let cdf t = footprintCDF major minor support t
      sides = S.saturate (cdf (across + radius) - cdf (across - radius))
      -- Along and across the segment the square has the same marginal
      -- distribution. Their product approximates coverage at diagonal caps.
      caps = S.branch (Compare Less support (S.minE along (S.y InterpolatedPosition-along))) 1
                (S.saturate (cdf along - cdf (along-S.y InterpolatedPosition)))
  in S.rgba (S.xyz InterpolatedColor) (S.saturate (S.w InterpolatedColor) * sides * caps)

-- | CDF of a one-pixel square projected onto the segment normal. Its density
-- is the convolution of two uniforms: a plateau with linear shoulders.
footprintCDF :: S.F l Float -> S.F l Float -> S.F l Float -> S.F l Float -> S.F l Float
footprintCDF major minor support distance =
  letExpr (S.maxE 0 (support - abs distance)) $ \width ->
  letExpr (S.minE width minor) $ \shoulder ->
  letExpr ((S.maxE 0 (width-minor) + 0.5*shoulder*shoulder/S.maxE 1e-6 minor) / major) $ \tailArea ->
  S.choose (Compare Less distance 0) tailArea (1-tailArea)

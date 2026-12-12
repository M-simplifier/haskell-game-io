{-# LANGUAGE DataKinds #-}

-- | Unsorted, intersecting surfaces in a single floating-point attachment.
-- Each draw adds optical thickness and its first colour moment. Treat each
-- accumulation as a well-mixed medium. Use several depth intervals where
-- preserving front-to-back colour is important.
module GameIO.Graphics.Transparency
  ( accumulate, resolve, DepthRange(..), inRange, inFrontOf ) where

import GameIO.Graphics.Plan (Vec3, Vec4)
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S

-- | Straight linear RGB and opacity. Output this from a @WorldAdditive@
-- material to an RGBA16Float target cleared to transparent black. The
-- blend unit multiplies RGB by thickness and adds the alpha unscaled.
-- Opacity one transmits 2^-20 to keep the logarithm finite.
accumulate :: S.F l Vec3 -> S.F l Float -> S.F l Vec4
accumulate colour opacity = S.rgba colour thickness
  where
    a = S.saturate opacity
    -- Avoid cancellation for opacity smaller than a Float ulp near one.
    thickness = S.choose (Compare Less a 0.001) (a * (1 + 0.5*a))
      (negate (log (S.maxE (1 / 1048576) (1-a))))

-- | Turn the accumulated RGBA back into an ordinary transfer. Combine
-- intervals with '<>' in front-to-back order, then apply 'S.through'.
-- Division by zero is avoided even on eager shader backends.
resolve :: S.F l Vec4 -> S.Transfer l 'FragmentStage
resolve moments = S.Transfer (S.scale response (S.xyz moments)) (S.splat t)
  where
    d = S.maxE 0 (S.w moments)
    t = exp (negate d)
    response = S.choose (Compare Less d 0.001)
      (1 - d * (0.5 - d / 6)) ((1-t) / S.maxE d 0.001)

-- | A half-open interval of increasing depths. Use a consistent space
-- (e.g. linear eye distance) for the two bounds and the fragment depth.
-- Adjacent intervals share a boundary without counting it twice.
data DepthRange l = DepthRange (S.F l Float) (S.F l Float)

-- | Zero outside the interval. A reversed or empty interval is empty.
inRange :: DepthRange l -> S.F l Float -> S.F l Float -> S.F l Float
inRange (DepthRange lo hi) z = keep
  (BoolBinary Both (Compare LessEqual lo z) (Compare Less z hi))

-- | Reject fragments at or behind an opaque surface, e.g. the sampled
-- depth of an earlier pass. Smaller depths are closer to the camera.
inFrontOf :: S.F l Float -> S.F l Float -> S.F l Float -> S.F l Float
inFrontOf opaque z = keep (Compare Less z opaque)

keep :: S.F l Bool -> S.F l Float -> S.F l Float
keep condition a = S.choose condition a 0

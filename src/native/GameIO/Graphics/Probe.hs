-- | Inspect a material input, including depth, without changing its producer.
-- Submit probes separately from performance samples. Each probe re-evaluates
-- just the dependencies of the selected layer, with the original canvas size.
module GameIO.Graphics.Probe
  ( Probe, withProbe, Display(..), inspectLayer, unpackDepth24 ) where

import Data.Word (Word8)
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S

data Probe = Probe !(Screen Texture) !(Screen Texture) !(Screen Texture) !(Screen Texture)

-- | 'Radiance' applies a film curve and a display exponent. 'Proximity'
-- exaggerates differences near clear depth. 'Depth24' is data, not a colour.
data Display = Stored | Radiance | Proximity | Depth24 deriving (Eq, Show)

withProbe :: Renderer -> (Probe -> IO a) -> IO a
withProbe renderer use =
  let make f = withScreen renderer (f <$> sampler id)
  in make (\slot -> FragmentShader (SampleAt slot InterpolatedUV)) $ \stored ->
     make (\slot -> FragmentShader (S.rgba (S.filmic (S.xyz (SampleAt slot InterpolatedUV)) ** (1/2.2)) 1)) $ \hdr ->
     make (\slot -> FragmentShader (S.rgba (S.splat ((1 - depth slot) ** 0.2)) 1)) $ \distance ->
     make (\slot -> FragmentShader (depthCode slot)) $ \packed ->
       use (Probe stored hdr distance packed)
  where
    depth :: TextureSlot -> S.F l Float
    depth slot = S.x (SampleAt slot InterpolatedUV)
    -- Quantize normalized depth, most significant byte first. The integer
    -- range [0, 2^24-1] is exactly representable in binary32.
    depthCode :: TextureSlot -> S.F l Vec4
    depthCode slot =
      let n = S.floorE (S.saturate (depth slot) * 16777215)
          hi = S.floorE (n / 65536)
          mid = S.floorE (n / 256) - 256 * hi
          lo = n - 256 * S.floorE (n / 256)
      in S.v4 (hi / 255) (mid / 255) (lo / 255) 1

-- | Decode the RGB bytes of a 'Depth24' inspection, with no gamma correction.
-- The result is projected depth. It is not distance to the camera in metres.
unpackDepth24 :: Word8 -> Word8 -> Word8 -> Double
unpackDepth24 r g b = (65536 * fromIntegral r + 256 * fromIntegral g + fromIntegral b) / 16777215

-- | Build a new output for the given canvas. Input attachments are sampled
-- at pixel centres using their normal filters (nearest for depth).
inspectLayer :: Probe -> (Int, Int) -> Display -> k -> Picture k -> Picture k
inspectLayer (Probe raw hdr near packed) size display k (Picture layers _) =
  Picture layers $ view <$> readTexture k
  where
    (material, readTexture) = case display of
      Stored -> (raw, colorOf)
      Radiance -> (hdr, colorOf)
      Proximity -> (near, depthOf)
      Depth24 -> (packed, depthOf)
    view = screen material size

-- A field of two interfering waves, printed through a second shader.
-- Run with: cabal run ripple -- waves.png
module Main (main) where

import Data.ByteString qualified as BS
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import GameIO.Image (encodePng, rgbaImage)
import System.Environment (getArgs)

data LayerName = Water deriving (Eq, Ord, Show)

waves :: UniformSlot -> FragmentShader
waves clock = FragmentShader $
  let p = (InterpolatedUV - 0.5) * S.v2 1.6 1
      wave focus = sin (117 * S.norm (p - focus) - S.x (Uniform clock))
      height = wave (S.v2 0.26 0.12) + wave (S.v2 (-0.31) (-0.08))
  in S.v4 height 0 0 1

ink :: TextureSlot -> FragmentShader
ink paper = FragmentShader $
  let h = S.x (SampleAt paper InterpolatedUV)
      sea = S.mix (S.v3 0.008 0.05 0.13) (S.v3 0.12 0.70 0.74) (0.25 * h + 0.5)
      gold = S.v3 1 0.87 0.54
  in S.rgba (S.mix sea gold (S.smoothstep 1.18 1.65 h)) 1

ripple :: Screen Float -> Screen Texture -> (Int,Int) -> Float -> Picture LayerName
ripple field printInk size time = Picture
  [Layer Water RGBA16Float Full (pure (screen field size time))]
  (screen printInk size <$> colorOf Water)

main :: IO ()
main = do
  args <- getArgs
  path <- case args of
    [file] -> pure file
    _ -> fail "Usage: cabal run ripple -- waves.png"
  withOffscreenRenderer $ \renderer ->
    withCompositor renderer $ \compositor ->
    withScreen renderer (waves <$> parameter (\t -> Vec4 t 0 0 0)) $ \field ->
    withScreen renderer (ink <$> sampler id) $ \printInk -> do
      let size = (960,600)
      FramePixels w h pixels <- photograph compositor size (ripple field printInk size 1.2)
      image <- either (fail . show) pure (rgbaImage w h pixels)
      BS.writeFile path (encodePng image)

module Main (main) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (toLazyByteString, word32LE)
import Data.ByteString.Lazy qualified as BL
import Data.List (permutations, transpose)
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import GameIO.Graphics.Surface qualified as S
import GameIO.Graphics.Transparency
import System.Environment (getArgs)

-- A split passes through green. An opaque surface occludes yellow.
-- Blue is behind the split, but remains in front of the opaque surface.
data Sheet = Sheet Float Float Float Float Float

sheets :: [Sheet]
sheets = [Sheet 0.125 1 0 0 0.66, Sheet 0.5 0 1 0 0.48,
          Sheet 0.625 0 0 1 0.82, Sheet 0.75 1 1 0 1]

deposit :: FragmentShader
deposit = FragmentShader $
  let tint = S.uniform 0
      limits = S.uniform 1
      depth = S.z limits
      a = inRange (DepthRange (S.x limits) (S.y limits)) depth
        $ inFrontOf 0.75 depth (S.w tint)
  in accumulate (S.xyz tint) a

display :: TextureSlot -> TextureSlot -> FragmentShader
display front back = FragmentShader $
  let readLayer slot = resolve (SampleAt slot InterpolatedUV)
  in S.rgba (S.through (readLayer front <> readLayer back) (S.v3 0.1 0.2 0.3)) 1

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--emit-shaders", prefix] -> do
      let write name shader = BL.writeFile (prefix ++ name ++ ".spv") $
            toLazyByteString (foldMap word32LE (compileFragmentShader shader))
      write "deposit" deposit
      write "resolve" (display Texture0 Texture1)
    [] -> exercise
    _ -> fail "Expected [--emit-shaders PREFIX]"

exercise :: IO ()
exercise = withOffscreenRenderer $ \r -> withCompositor r $ \c ->
  withScreen r (display <$> sampler fst <*> sampler snd) $ \film ->
  bracket (createMaterial r (MaterialConfig WorldAdditive defaultVertexShader deposit))
    (destroyMaterial r) $ \material -> do
      let corner x y = Vertex x y 0 0 0 (Color 1 1 1 1)
      shape <- either (fail . show) pure $
        meshData [corner (-1) (-1), corner 3 (-1), corner (-1) 3] [0,1,2]
      bracket (createMesh r shape) (destroyMesh r) $ \mesh -> do
        let draw lo hi (Sheet z red green blue a) =
              WorldDrawWith mesh material (ShaderInputs [] [Vec4 red green blue a,
                Vec4 lo hi z 0]) identityMat4
            size = (17,11)
            layer scene near lo hi = Layer near RGBA16Float Full . pure $
              Frame (Color 0 0 0 0) (map (draw lo hi) scene) []
            photo scene split = Picture
              [layer scene True 0 split, layer scene False split 1]
              (curry (screen film size) <$> colorOf True <*> colorOf False)
            trials = permutations sheets ++ [[], [Sheet 0.25 1 0 0 1],
              [Sheet 0.2 0 1 0 (-1)], replicate 24 (Sheet 0.25 1 0.4 0 0.0004)]
        forM_ trials $ \scene -> forM_ [0,0.5,1] $ \split -> do
          pixels <- photograph c size (photo scene split)
          let expected = reference split scene
              rgba = BS.unpack (pixelRGBA8 pixels)
              agrees a b = abs (fromIntegral a - b*255) < 2
          unless (length rgba == 17*11*4 && and (zipWith agrees rgba (cycle expected))) $
            fail ("unexpected optical mixture: " ++ show (take 4 rgba, expected, split))
        putStrLn "84 GPU photographs: order, bin boundary, occlusion and optical thickness passed."

-- Independent product of transmissions, with layer colours averaged in
-- Double. Empty intervals must leave the background exactly as it was.
reference :: Float -> [Sheet] -> [Double]
reference split scene = apply (filter ((<split) . depthOfSheet) seen)
  (apply (filter ((>=split) . depthOfSheet) seen) [0.1,0.2,0.3]) ++ [1]
  where
    depthOfSheet (Sheet d _ _ _ _) = d
    seen = filter ((<0.75) . depthOfSheet) scene
    apply group incoming
      | total == 0 = incoming
      | otherwise = zipWith (\source bg -> (1-t) * source / total + t*bg) col incoming
      where
        transmissions = [max (2**(-20)) (min 1 (1 - realToFrac a)) | Sheet _ _ _ _ a <- group]
        t = product transmissions
        weights = map (negate . log) transmissions
        total = sum weights
        col = map sum . transpose $
          [map ((*w) . realToFrac) [r,g,b] | (w,Sheet _ r g b _) <- zip weights group]

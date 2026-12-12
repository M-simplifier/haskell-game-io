{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RankNTypes #-}

module Main (main) where

import Control.Monad (forM_, unless)
import Data.Bits ((.&.), shiftR)
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as Lazy
import Data.Word (Word32)
import GameIO.Graphics.Plan
import GameIO.Graphics.Shader
import qualified GameIO.Graphics.Surface as S
import System.Environment (getArgs)

main :: IO ()
main = do
  limit <- maybe (fail "missing loop limit") pure (loopLimit 4)
  let deep = compileFragmentShader (sharing 96)
      compact = compileFragmentShader (sharing 8)
      nested = compileFragmentShader (loops limit)
      depth = compileFragmentShader (DepthFragmentShader 0.5 1)
      scalar = compileFragmentShader defaultFragmentShader
  ops <- either fail pure (instructions deep)
  check "one multiply per shared recurrence, one source read"
    (length (filter ((== 133) . fst) ops) == 96 && length (filter ((== 61) . fst) ops) == 1)
  check "growth depends on the number of unique expressions"
    (length deep - length compact == 88 * 10)
  check "Haskell sharing and independent reconstruction emit identical modules"
    (compact == compileFragmentShader (rebuilt 8))
  let guarded = compileFragmentShader conditionalChain
  guardedOps <- either fail pure (instructions guarded)
  check "both mandatory arms reuse the preceding conditional"
    (length (filter ((== 247) . fst) guardedOps) == 24)
  let reference 0 a = a
      reference n a = reference (n - 1 :: Int) (a*a + 0.125)
      expected = reference 96 0.25
  color "CPU evaluates the same deep graph" (sharing 96) (Color expected expected expected 1)
  color "nested and sibling loop bindings" (loops limit) (Color 8 14 8 1)
  color "derivative samples retain independent lane bindings" derivatives (Color 0.5 0.25 0.75 1)
  color "normal-incidence dielectric, direct and ambient" polished
    (let k a = (0.96*a + 0.01)/pi + a*0.25/pi in Color (k 0.5) (k 0.25) (k 0.125) 1)
  color "transmission composition is front to back" layers (Color 0.5 0.25 0.25 1)
  color "bounded nonlinear math and zero-safe normalization" math (Color 0 0.5 0.5 1)
  color "signed distance, filtered edge, isotropic phase" edges (Color 0 0.5 (1/(4*pi)) 1)
  forM_ [(-1,0), (0.375,0.375), (2,1), (0/0,1)] $ \(z, expectedZ) ->
    check "replacement depth bounded" (fmap snd (sample (DepthFragmentShader (FloatLiteral z) 1)) == Just expectedZ)
  check "ordinary shader preserves interpolated depth" (fmap snd (sample defaultFragmentShader) == Just 0.625)
  check "discard suppresses both outputs" (sample (MaskedDepthFragmentShader (BoolLiteral True) 0.2 1) == Nothing)
  forM_ [(scalar, False), (depth, True)] $ \(words32, expectedMode) -> do
    instructions' <- either fail pure (instructions words32)
    let hasDepth = any (\(op,args) -> op == 16 && drop 1 args == [12]) instructions'
    check "DepthReplacing follows output type" (hasDepth == expectedMode)
  let programs =
        [ ("sharing", deep), ("loops", nested), ("plain-depth", depth), ("guarded", guarded)
        , ("derivatives", compileFragmentShader derivatives)
        , ("pbr", compileFragmentShader polished), ("layers", compileFragmentShader layers)
        , ("math", compileFragmentShader math), ("edges", compileFragmentShader edges)
        , ("noise", compileFragmentShader (FragmentShader (splat (S.noise2 InterpolatedUV))))
        ]
  args <- getArgs
  case args of
    [] -> pure ()
    ["--emit-shaders", directory] -> forM_ programs $ \(name, code) ->
      Lazy.writeFile (directory ++ "/" ++ name ++ ".frag.spv")
        (Builder.toLazyByteString (foldMap Builder.word32LE code))
    _ -> fail "Usage: shader-laws [--emit-shaders DIR]"
  putStrLn ("Shader laws passed. Shared 96-step recurrence: " ++ show (length deep * 4) ++ " bytes.")

sharing :: Int -> FragmentShader
sharing count = FragmentShader $
  let step a = a*a + 0.125
      q = foldr (const step) (S.x InterpolatedUV) [1..count]
  in S.v4 q q q 1

rebuilt :: Int -> FragmentShader
rebuilt count = FragmentShader (S.v4 (tree count) (tree count) (tree count) 1)
  where
    tree 0 = S.x InterpolatedUV
    tree n = tree (n-1) * tree (n-1) + 0.125

conditionalChain :: FragmentShader
conditionalChain = FragmentShader $
  let step q = S.branch FrontFacing (q + 1) (q - 1)
      result = foldr (const step) (S.x InterpolatedUV) [1..24 :: Int]
  in splat result

loops :: LoopLimit -> FragmentShader
loops limit = FragmentShader $
  let outer start = foldCount Float1 limit (UnsignedLiteral 2) start $ \i total ->
        foldCount Float1 limit (UnsignedLiteral 2) total $ \j inner ->
          inner + UnsignedFloat i + UnsignedFloat j + 1
      a = outer 0
  in S.v4 a (outer 6) a 1

derivatives :: FragmentShader
derivatives = FragmentShader $ letExpr (2 * S.x InterpolatedUV) $ \level ->
  S.v4 (Derivative ScreenX Float1 level) (Derivative ScreenY Float1 level) (S.fwidth level) 1

polished :: FragmentShader
polished = FragmentShader $
  let hit = S.geometry (S.v3 0 2 0)
      paint = (S.surface (S.v3 0.5 0.25 0.125)) { S.roughness = 1 }
      lights = [S.PointLight (S.v3 0 2 0) 4 0.1, S.Ambient 0.25]
  in S.rgba (S.shade hit paint lights) 1

layers :: FragmentShader
layers = FragmentShader $
  let red = S.glass 0.5 1 (S.v3 1 0 0)
      green = S.medium (log 2) (S.v3 0 1 0) 1
  in S.rgba (S.through (red <> green <> mempty) (S.v3 0 0 1)) 1

math :: FragmentShader
math = FragmentShader $
  let field = S.unit (S.v3 0 0 0)
  in S.v4 (S.norm field) (tanh (atanh 0.5)) (cos (acos 0.5)) 1

edges :: FragmentShader
edges = FragmentShader $
  let region = S.subtractShape (S.roundedBox 1 0.1) (S.disk 0.25)
      distance = region InterpolatedUV
  in S.v4 distance (S.coverage distance) (S.phaseHG 0 1) 1

sample :: FragmentShader -> Maybe (Color, Float)
sample program = evaluateFragmentWithDepth program (\_ _ -> white) (const (Vec4 0 0 0 0)) quad
  where
    white = Color 1 1 1 1
    p = Vec3 0 0 0
    n = Vec3 0 1 0
    point u = FragmentSample (Vec2 u 0) white p n p n (Vec2 0 0) (Vec4 1 1 0.625 1) True
    quad = FragmentQuad (point 0.25) (point 0.5) (point 0.375) (point 0.625)

color :: String -> FragmentShader -> Color -> IO ()
color label shader (Color r g b a) = case sample shader of
  Just (Color u v w t, _) ->
    check (label ++ " observed " ++ show [u,v,w,t])
      (and (zipWith (\actual expected -> abs (actual - expected) < 2e-6) [u,v,w,t] [r,g,b,a]))
  Nothing -> fail (label ++ " unexpectedly discarded")

check :: String -> Bool -> IO ()
check label success = unless success (fail label)

instructions :: [Word32] -> Either String [(Word32, [Word32])]
instructions (0x07230203 : _ : _ : _ : _ : body) = walk body
  where
    walk [] = Right []
    walk (op : rest) =
      let count = fromIntegral (shiftR op 16) - 1
          (parameters, next) = splitAt count rest
      in if count < 0 || length parameters /= count
           then Left "truncated SPIR-V instruction"
           else ((op .&. 65535, parameters) :) <$> walk next
instructions _ = Left "SPIR-V header missing"

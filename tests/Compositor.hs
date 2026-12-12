module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (bracket, try)
import Control.Monad (forM, forM_, unless, void)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import GameIO.Graphics
import GameIO.Graphics.Compositor
import GameIO.Graphics.Graph qualified as G
import GameIO.Graphics.Probe
import GameIO.Graphics.Screen
import GameIO.Graphics.Shader
import System.Exit (die)

data Key = Leaf | Bounce | Again | Absent | Unseen deriving (Eq, Ord, Show)

main :: IO ()
main = withOffscreenRenderer $ \renderer -> do
  putStrLn (rendererAdapterName renderer)
  let size = (127, 65)
      shot = reflected size 181
  plan <- either (die . show) pure (planPicture Reuse size shot)
  assert "dependency order" (map G.stepName (pictureSteps plan) == [Just Leaf, Just Bounce, Just Again, Nothing])
  assert "dead branch" (G.discarded plan == [Unseen])
  assert "two of four targets reused" (pictureSavings plan == 2 * 127 * 65 * 8)
  separate <- withPolicy Distinct renderer $ \c -> photograph c size shot
  checkPixels size 181 separate
  retired <- withCompositor renderer $ \c -> do
    warm <- rehearsalReport c size shot
    assert "GPU warmup" (map passExtent (reportPasses warm) == replicate 4 size)
    first <- photograph c size shot
    checkPixels size 181 first
    withProbe renderer $ \scope -> do
      photograph c size (inspectLayer scope size Stored Leaf shot) >>= checkPixels size 181
      let geometry = Picture [Layer Leaf RGBA8 Full (pure (source size 11))] (pure (source size 19))
      FramePixels _ _ white <- photograph c size (inspectLayer scope size Depth24 Leaf geometry)
      assert "clear depth" (BS.all (== 255) white && unpackDepth24 255 255 255 == 1)
      FramePixels _ _ near <- photograph c size (inspectLayer scope size Proximity Leaf geometry)
      assert "depth preview" (BS.take 4 near == BS.pack [0,0,0,255])
      depthTest renderer c scope size
    bindingTest renderer c size
    assert "reuse must preserve pixels" (pixelRGBA8 separate == pixelRGBA8 first)
    let broken = Picture [] (blit size <$> colorOf Absent)
    rejects "bad read" (MissingLayer Nothing "Absent") (photograph c size broken)
    rejects "bad size" (InvalidLayer "Leaf" (Divide 0))
      (photograph c size (Picture [Layer Leaf RGBA8 (Divide 0) (pure (source size 1))] (blit size <$> colorOf Leaf)))
    wrong <- newEmptyMVar
    void $ forkIO $ try (trim c) >>= putMVar wrong
    takeMVar wrong >>= assert "worker thread" . (== Left WrongCompositorThread)
    void (drainReports renderer)
    -- Keep the tickets, reuse the images, resize, discard the pool and only
    -- then read the CPU copies in reverse order.
    pending <- forM [1..17] $ \i -> do
      let dims = if i < 10 then size else (133, 79)
          byte = i * 11
      ticket <- submitPhotograph c dims (reflected dims byte)
      pure (dims, byte, ticket)
    trim c
    forM_ (reverse pending) $ \(dims, byte, ticket) ->
      awaitReadback renderer ticket >>= checkPixels dims byte
    reports <- drainReports renderer
    assert "completed submission sequence"
      (map (frameSubmissionIndex . reportMetrics) reports == [readbackSubmission t | (_,_,t) <- pending])
    let half = Picture [Layer Leaf RGBA16Float (Divide 2) (pure (Frame (Color 0 0 1 1) [] []))]
          (blit size <$> colorOf Leaf)
    void (submitPicture c size half)
    waitRenderer renderer
    metrics <- drainReports renderer
    assert "odd extents and HDR" (concatMap (map passExtent . reportPasses) metrics == [(64,33), size])
    pure c
  rejects "closed" CompositorClosed (photograph retired size shot)
  putStrLn "compositor GPU checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (die label)

rejects :: String -> CompositorError -> IO a -> IO ()
rejects label expected action = do
  result <- try (void action)
  assert (label ++ " " ++ show result) (result == Left expected)

reflected :: (Int,Int) -> Word8 -> Picture Key
reflected dims r = Picture
  [ Layer Again RGBA8 Full (blit dims <$> colorOf Bounce)
  , Layer Leaf RGBA8 Full (pure (source dims r))
  , Layer Unseen RGBA8 Full (blit dims <$> colorOf Absent)
  , Layer Bounce RGBA8 Full (blit dims <$> colorOf Leaf)
  ] (blit dims <$> colorOf Again)

-- An asymmetric calibration target catches wrong orientation, late reads of
-- the next frame, and accidental sRGB transfer.
source :: (Int, Int) -> Word8 -> Frame
source (w,h) r = Frame (Color (fromIntegral r / 255) 0 0 1) []
  [OverlayBatch Nothing (rect (w `div` 2) (h `div` 2) (Color 0 1 0 1))]

blit :: (Int,Int) -> Texture -> Frame
blit (w,h) texture = Frame (Color 0 0 1 1) []
  [OverlayBatch (Just texture) (rect w h (Color 1 1 1 1))]

rect :: Int -> Int -> Color -> [Vertex]
rect width height rgba = [a,b,c,a,c,d]
  where
    at u v = Vertex (u * fromIntegral width) (v * fromIntegral height) 0 u v rgba
    a = at 0 0
    b = at 1 0
    c = at 1 1
    d = at 0 1

checkPixels :: (Int, Int) -> Word8 -> FramePixels -> IO ()
checkPixels size@(w,h) red image = do
  assert "wrong dimensions" ((pixelWidth image, pixelHeight image) == size)
  let expected = BS.pack $ concat
        [if x < w `div` 2 && y < h `div` 2 then [0,255,0,255] else [red,0,0,255]
        | y <- [0..h-1], x <- [0..w-1]]
  assert ("unexpected pixel in " ++ show (size, red)) (pixelRGBA8 image == expected)

-- Every byte matters. Two constant coordinates would miss a swizzle and
-- testing only far depth would accept a shader which always returned white.
depthTest :: Renderer -> Compositor -> Probe -> (Int,Int) -> IO ()
depthTest r c scope size = forM_ [0, 0.03125, 0.1234567, 0.5, 0.99991] $ \z -> do
  let vertex x y = Vertex x y z 0 0 (Color 0 0 0 1)
  quad <- either (die . show) pure (meshData
    [vertex (-1) (-1), vertex 1 (-1), vertex 1 1, vertex (-1) 1] [0,1,2,0,2,3])
  bracket (createMesh r quad) (destroyMesh r) $ \mesh -> do
    let solid = pure (Frame (Color 0 0 0 1) [WorldDraw mesh Nothing identityMat4] [])
        pic = Picture [Layer Leaf RGBA8 Full solid] solid
    FramePixels _ _ bytes <- photograph c size (inspectLayer scope size Depth24 Leaf pic)
    let value i = unpackDepth24 (BS.index bytes i) (BS.index bytes (i+1)) (BS.index bytes (i+2))
    assert ("projected depth " ++ show z)
      (all (\i -> abs (value i - realToFrac z) <= 1.1 / 16777215) [0,4..BS.length bytes - 4])

bindingTest :: Renderer -> Compositor -> (Int,Int) -> IO ()
bindingTest r c size = do
  let overflow get n = try (withScreen r (sequenceA (replicate n get) *> pure defaultFragmentShader) (const (pure ())))
  overflow (sampler id) 5 >>= assert "texture exhaustion" . (== Left TooManySamplers)
  overflow (parameter id) 49 >>= assert "parameter exhaustion" . (== Left TooManyParameters)
  let combine first gain second offset = FragmentShader
        ((SampleAt first InterpolatedUV * Uniform gain) + (SampleAt second InterpolatedUV * Uniform offset))
      field a color = Layer a RGBA8 Full (pure (Frame color [] []))
      paint = combine <$> sampler fst <*> parameter (const (Vec4 1 0 0 0))
                      <*> sampler snd <*> parameter (const (Vec4 0 1 1 1))
  withScreen r paint $ \fx -> do
    let pic = Picture [field Leaf (Color 1 0 0 1), field Bounce (Color 0 1 0 1)]
          (screen fx size <$> ((,) <$> colorOf Leaf <*> colorOf Bounce))
    FramePixels w h pixels <- photograph c size pic
    assert "bound two samplers and two uniforms in order"
      (pixels == BS.concat (replicate (w*h) (BS.pack [255,255,0,255])))

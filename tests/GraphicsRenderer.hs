module Main (main) where

import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, readMVar, threadDelay, tryPutMVar)
import Control.Exception (bracket, throwIO, try)
import Control.Monad (forM, forM_, replicateM_, unless, void)
import qualified Data.ByteString as BS
import Data.Maybe (isJust)
import Data.Word (Word8)
import GameIO.Graphics
import GameIO.Graphics.Shader
import GameIO.Platform

main :: IO ()
main = do
  withOffscreenRenderer $ \renderer -> do
    putStrLn ("Offscreen adapter " ++ rendererAdapterName renderer)
    rejects NoPresentationSurface (renderFrame renderer (solid black))
    checkOwners renderer
    checkFormats renderer
    checkStreaming renderer
    checkTickets renderer
    checkBoundedHistory renderer
  checkIndependentOwners
  checkWindowFrames
  putStrLn "Renderer checks passed"

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

rejects :: GraphicsError -> IO a -> IO ()
rejects expected action = do
  result <- try (void action)
  check ("expected " ++ show expected ++ ", observed " ++ show result) (result == Left expected)

withTarget :: Renderer -> TargetFormat -> Int -> Int -> (RenderTarget -> IO a) -> IO a
withTarget renderer format w h =
  bracket (createRenderTarget renderer format w h) (destroyRenderTarget renderer)

solid :: Color -> Frame
solid color = Frame color [] []

black, red, blue, white :: Color
black = Color 0 0 0 1
red = Color 1 0 0 1
blue = Color 0 0 1 1
white = Color 1 1 1 1

quad :: Float -> Float -> Float -> Float -> Color -> [Vertex]
quad x y w h tint =
  [ at x y 0 0, at (x+w) y 1 0, at (x+w) (y+h) 1 1
  , at x y 0 0, at (x+w) (y+h) 1 1, at x (y+h) 0 1
  ]
  where
    at px py u v = Vertex px py 0 u v tint

pixel :: FramePixels -> Int -> Int -> [Word8] -> IO ()
pixel = pixelWithin 0

pixelWithin :: Int -> FramePixels -> Int -> Int -> [Word8] -> IO ()
pixelWithin tolerance frame x y expected = do
  let actual = BS.unpack (BS.take 4 (BS.drop ((y * pixelWidth frame + x) * 4) (pixelRGBA8 frame)))
  check ("pixel " ++ show (x,y) ++ " expected " ++ show expected ++ ", observed " ++ show actual)
    (length actual == 4 && and (zipWith (\a b -> abs (fromIntegral a - fromIntegral b) <= tolerance) actual expected))

checkOwners :: Renderer -> IO ()
checkOwners renderer = do
  child <- newEmptyMVar
  _ <- forkFinally (rejects WrongRendererThread (waitRenderer renderer)) (putMVar child)
  readMVar child >>= either throwIO pure
  withTarget renderer RGBA8 5 3 $ \target -> do
    ticket <- submitOffscreenReadback renderer [RenderPass target (solid red)] target
    withOffscreenRenderer $ \other -> do
      rejects ForeignResource (pollReadback other ticket)
      rejects ForeignResource (awaitReadback other ticket)
      rejects ForeignResource (renderOffscreenReadback other [] target)
    pixels <- awaitReadback renderer ticket
    pixel pixels 0 0 [255,0,0,255]
  void (drainReports renderer)

checkFormats :: Renderer -> IO ()
checkFormats renderer = do
  forM_ [RGBA8, RGBA16Float] $ \format -> withTarget renderer format 37 23 $ \target -> do
    result <- try (void (renderOffscreenReadback renderer [] target))
    case result of
      Left (InvalidPass (SampleBeforeWrite _)) -> pure ()
      _ -> fail ("unwritten target was not rejected: " ++ show result)
    let frame = Frame (Color 0.25 0.5 0.75 0.5) []
          [ OverlayBatch Nothing (quad 0 0 9 11 red)
          , OverlayBatch Nothing (quad 29 19 8 4 blue)
          , ClippedOverlay (ClipRect 0 0 0 1) Nothing (quad 0 0 37 23 white)
          ]
    capture <- renderOffscreenReadback renderer [RenderPass target frame] target
    check "target extent and tightly packed RGBA" $
      (pixelWidth capture, pixelHeight capture, BS.length (pixelRGBA8 capture)) == (37,23,37*23*4)
    pixel capture 0 0 [255,0,0,255]
    pixel capture 36 22 [0,0,255,255]
    -- A hardware UNORM clear can pick either adjacent byte at half steps.
    let clearTolerance = if format == RGBA8 then 1 else 0
    pixelWithin clearTolerance capture 11 8 [64,128,191,128]
    same <- renderOffscreenReadback renderer [] target
    check "copy restored sampled layout" (capture == same)
    clipped <- renderOffscreenReadback renderer [RenderPass target (solid (Color 2 (-1) 0.5 1))] target
    pixelWithin clearTolerance clipped 3 7 [255,0,128,255]
    reports <- drainReports renderer
    check "copy-only report and adjacent overlay batching" $ case reports of
      [rendered, copied, cleared] -> null (reportPasses copied) &&
        all (isJust . reportReadbackNSec) [rendered, copied, cleared] &&
        case reportPasses rendered of
          [draw] -> passDrawCalls draw == 1 && passTriangles draw == 4 && passExtent draw == (37,23)
          _ -> False
      _ -> False
  putStrLn "Verified odd extents, RGBA channel order, row orientation, alpha, HDR clamping and copy-only reads"

checkStreaming :: Renderer -> IO ()
checkStreaming renderer =
  withTarget renderer RGBA8 64 32 $ \target ->
  withTarget renderer RGBA8 77 13 $ \other ->
  bracket (createInstanceTemplate renderer corners) (destroyInstanceTemplate renderer) $ \template ->
  bracket (createMaterial renderer materialConfig) (destroyMaterial renderer) $ \material -> do
    let stream records = WorldStream template records material (ShaderInputs [] []) identityMat4
        generated n f = WorldGenerate template n f material (ShaderInputs [] []) identityMat4
        draw records = RenderPass target (Frame black [stream records] [])
        left = point (-0.5) (255,0,0,255)
        right = point 0.5 (0,0,255,255)
        passes =
          [ RenderPass other (Frame black [stream [right]] [])
          , RenderPass target (Frame black [stream [left], stream [], stream [right]] [])
          ]
    rejects InvalidInstances (submitOffscreen renderer [draw [point (0/0) (0,0,0,0)]])
    rejects InvalidInstances (submitOffscreen renderer [RenderPass target (Frame black [generated (-1) (const left)] [])])
    rejects InvalidInstances (submitOffscreen renderer [RenderPass target (Frame black
      [generated 2 (\i -> if i == 0 then left else point (1/0) (0,0,0,0))] [])])
    warmed <- prewarmOffscreen renderer passes
    warmup <- drainReports renderer
    check "two-slot warm-up reports" (length warmup == 2 && drop 1 warmup == [warmed])
    check "physical draw and stream offsets" $ case reportPasses warmed of
      [a,b] -> passExtent a == (77,13) && passDrawCalls a == 1 && passExtent b == (64,32)
        && passDrawCalls b == 2 && passStreams b == 2 && passInstances b == 2 && passTriangles b == 4
      _ -> False
    pixels <- renderOffscreenReadback renderer [] target
    pixel pixels 16 16 [255,0,0,255]
    pixel pixels 48 16 [0,0,255,255]
    pixel pixels 30 16 [0,0,0,255]
    -- Both slots grow above the initial 64 KiB, then reuse small prefixes.
    first <- submitOffscreenReadback renderer [draw (replicate 2048 left)] target
    second <- submitOffscreenReadback renderer [draw (replicate 4096 right)] target
    _ <- submitOffscreen renderer [draw []]
    latest <- renderOffscreenReadback renderer [draw [left, right]] target
    awaitReadback renderer second >>= \p -> pixel p 48 16 [0,0,255,255]
    awaitReadback renderer first >>= \p -> pixel p 16 16 [255,0,0,255]
    check "stream contents after growth" (pixels == latest)
    let drawGenerated = Frame black [generated 2 (\i -> if i == 0 then left else right)] []
    regenerated <- renderOffscreenReadback renderer [RenderPass target drawGenerated] target
    check "generated instances have the same colors and positions" (pixels == regenerated)
    void (drainReports renderer)
    putStrLn "Verified per-pass and per-draw stream offsets, growth, two-slot rehearsal and depth equal to one"
  where
    point x tint = InstanceData (Vec4 x 0 1 1) (Vec4 0 0 0 0) tint 0
    corners = [Vec3 x y 0 | (x,y) <- [(-r,-r),(r,-r),(r,r),(-r,-r),(r,r),(-r,r)]]
    r = 0.24
    root = MakeVec3 (Component X4 InstanceRoot) (Component Y4 InstanceRoot) (Component Z4 InstanceRoot)
    vertex = VertexShader (Transform (Homogeneous (FloatBinary Float3 AddF VertexPosition root)))
      (MakeVec2 0 0) InstanceColor
    materialConfig = MaterialConfig WorldDepthLessOrEqual vertex (FragmentShader InterpolatedColor)

checkTickets :: Renderer -> IO ()
checkTickets renderer = do
  source <- createRenderTarget renderer RGBA8 32 16
  target <- createRenderTarget renderer RGBA8 32 16
  let sample = Frame black [] [OverlayBatch (Just (renderTargetTexture source)) (quad 0 0 32 16 white)]
      frame n = solid (Color (fromIntegral n / 255) 0 1 1)
      capture n = submitOffscreenReadback renderer
        [RenderPass source (frame n), RenderPass target sample, RenderPass source (solid red)] target
  start <- rendererLastSubmission renderer
  tickets <- forM [1..12 :: Word8] $ \n -> do
    ticket <- capture n
    check "submission ID" (readbackSubmission ticket == start + fromIntegral n)
    pure (n, ticket)
  -- Logical invalidation is immediate. The final two frames can still refer
  -- to the physical resources, and their tickets must remain readable.
  destroyRenderTarget renderer source
  destroyRenderTarget renderer target
  destroyRenderTarget renderer target
  rejects ResourceReleased (submitOffscreen renderer [RenderPass target (solid black)])
  forM_ (reverse tickets) $ \(n,ticket) -> do
    early <- pollReadback renderer ticket
    pixels <- awaitReadback renderer ticket
    again <- pollReadback renderer ticket
    check "durable repeated or late readback" (maybe True (== pixels) early && again == Just pixels)
    pixel pixels 3 9 [n,0,255,255]
  waitRenderer renderer
  reports <- drainReports renderer
  check "ordered reports after newer ticket requested first" $
    map (frameSubmissionIndex . reportMetrics) reports == [start+1 .. start+12]
  forM_ reports $ \report -> do
    check "chronological host observations" (reportCompletedAtNSec report >= reportSubmittedAtNSec report)
    check "offscreen timing" (reportAcquireNSec report == 0 && framePresentCallNSec (reportMetrics report) == 0
      && isJust (reportReadbackNSec report) && length (reportPasses report) == 3)
    check "GPU time when supported" (all (maybe True (>= 0) . passGPUNSec) (reportPasses report))
  putStrLn ("Read back 12 durable tickets. First report " ++ show (take 1 reports))

checkBoundedHistory :: Renderer -> IO ()
checkBoundedHistory renderer = withTarget renderer RGBA8 8 8 $ \target -> do
  start <- rendererLastSubmission renderer
  let pass = RenderPass target (solid blue)
  _ <- submitOffscreen renderer (replicate 25 pass)
  replicateM_ 519 (submitOffscreen renderer [pass])
  waitRenderer renderer
  reports <- drainReports renderer
  check "newest 512 reports in order" (map (frameSubmissionIndex . reportMetrics) reports == [start+9 .. start+520])
  check "drain consumes history" . null =<< drainReports renderer
  check "latest survives drain" . (== Just (start+520)) . fmap frameSubmissionIndex =<< rendererLastMetrics renderer
  -- Leave outstanding work for normal bracket cleanup.
  _ <- submitOffscreen renderer [pass]
  void (submitOffscreen renderer [pass])

checkIndependentOwners :: IO ()
checkIndependentOwners = do
  readyA <- newEmptyMVar
  readyB <- newEmptyMVar
  let start color expected ready peer = do
        result <- newEmptyMVar
        let draw = withOffscreenRenderer $ \renderer -> withTarget renderer RGBA8 11 9 $ \target -> do
              putMVar ready ()
              _ <- readMVar peer
              replicateM_ 12 $ do
                p <- renderOffscreenReadback renderer [RenderPass target (solid color)] target
                pixel p 5 4 expected
        _ <- forkFinally draw $ \outcome -> do
          void (tryPutMVar ready ())
          putMVar result outcome
        pure result
  a <- start red [255,0,0,255] readyA readyB
  b <- start blue [0,0,255,255] readyB readyA
  forM_ [a,b] $ \result -> readMVar result >>= either throwIO pure
  putStrLn "Verified independent concurrent renderers without window surfaces"

checkWindowFrames :: IO ()
checkWindowFrames = withWindowVisibility False (WindowConfig "Renderer checks" 256 160) $ \window ->
  withRenderer window $ \renderer -> do
    let presentOne attempts
          | attempts <= (0 :: Int) = fail "hidden swapchain did not present"
          | otherwise = do
              _ <- pollWindowEvents window
              status <- renderFrame renderer (solid red)
              unless (status == FramePresented) (threadDelay 1000 >> presentOne (attempts-1))
    replicateM_ 8 (presentOne 120)
    resizeWindow window 301 191
    replicateM_ 8 (presentOne 120)
    waitRenderer renderer
    reports <- drainReports renderer
    check "window pass count" (length reports >= 16)
    check "recreated per-slot depth attachments" $
      any ((== [(301,191)]) . map passExtent . reportPasses) reports
    putStrLn "Verified hidden presentation, two outstanding frames and swapchain recreation"

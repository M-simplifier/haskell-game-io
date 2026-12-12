{-# LANGUAGE CPP #-}

module Main (main) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar, tryPutMVar)
import Control.Exception (SomeException, bracket, throwIO, try)
import Control.Monad (forM_, void)
import Data.List (sort)
import Data.Maybe (listToMaybe)
import Data.Word (Word64)
import GameIO.Graphics
import GameIO.Graphics.Shader
import GameIO.Platform (WindowConfig(..), withWindowVisibility)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (RTSStats(allocated_bytes), getRTSStats, getRTSStatsEnabled)
import System.Environment (getArgs)
import System.Exit (die)
import System.Mem (performGC)
import Text.Printf (printf)
import Text.Read (readMaybe)
#ifndef RENDERER_BENCH_LEGACY
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
#endif

data Workload = DynamicResident | StaticInstances | Overlay | Offscreen
#ifndef RENDERER_BENCH_LEGACY
  | DynamicStream | DynamicGenerate
#endif

data Mode = Sync
#ifndef RENDERER_BENCH_LEGACY
  | Submit
#endif

data Options = Options
  { frames :: !Int
  , warmup :: !Int
  , jobs :: !Int
  , workloads :: ![Workload]
  , mode :: !Mode
#ifndef RENDERER_BENCH_LEGACY
  , verify :: !Bool
#endif
  }

workloadName :: Workload -> String
workloadName DynamicResident = "dynamic-resident"
workloadName StaticInstances = "static"
workloadName Overlay = "overlay"
workloadName Offscreen = "offscreen"
#ifndef RENDERER_BENCH_LEGACY
workloadName DynamicStream = "dynamic-stream"
workloadName DynamicGenerate = "dynamic-generate"
#endif

dynamicWorkloads, allWorkloads :: [Workload]
dynamicWorkloads = [DynamicResident
#ifndef RENDERER_BENCH_LEGACY
  , DynamicStream, DynamicGenerate
#endif
  ]
allWorkloads = dynamicWorkloads ++ [StaticInstances, Overlay, Offscreen]

modeName :: Mode -> String
modeName Sync = "sync"
#ifndef RENDERER_BENCH_LEGACY
modeName Submit = "submit"
#endif

defaultOptions :: Options
defaultOptions = Options 200 24 1 allWorkloads Sync
#ifndef RENDERER_BENCH_LEGACY
  False
#endif

usage :: String
usage = unlines
  [ "renderer-bench [--case NAME] [--frames N] [--warmup N] [--jobs N]"
  , "Cases are " ++ unwords ("all" : "dynamic" : map workloadName allWorkloads) ++ "."
  , "Instancing draws 4096 instances, overlay draws 2048 quads, and offscreen samples between two passes."
  , "Each job owns a hidden window and renderer. Use +RTS -T -RTS for allocation stats."
#ifndef RENDERER_BENCH_LEGACY
  , "Use --mode submit for pipelined submission, or --mode sync to wait after each frame."
  , "Use --verify to compare the resident and streaming paths with untimed readback."
#endif
  ]

parseOptions :: Options -> [String] -> Maybe Options
parseOptions options [] = Just options
parseOptions options ("--frames" : n : rest) = do
  count <- readPositive n
  parseOptions options { frames = count } rest
parseOptions options ("--warmup" : n : rest) = do
  count <- readPositive n
  parseOptions options { warmup = count } rest
parseOptions options ("--jobs" : n : rest) = do
  count <- readPositive n
  parseOptions options { jobs = count } rest
parseOptions options ("--case" : name : rest) = do
  selected <- lookup name (("all", allWorkloads) : ("dynamic", dynamicWorkloads) :
    [(workloadName workload, [workload]) | workload <- allWorkloads])
  parseOptions options { workloads = selected } rest
parseOptions options ("--mode" : "sync" : rest) = parseOptions options { mode = Sync } rest
#ifndef RENDERER_BENCH_LEGACY
parseOptions options ("--mode" : "submit" : rest) = parseOptions options { mode = Submit } rest
parseOptions options ("--verify" : rest) = parseOptions options { verify = True } rest
#endif
parseOptions _ _ = Nothing

readPositive :: String -> Maybe Int
readPositive value = do
  count <- readMaybe value
  if count > 0 then Just count else Nothing

main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    ["--help"] -> putStr usage
    _ -> maybe (die usage) run (parseOptions defaultOptions arguments)

run :: Options -> IO ()
run options = do
#ifndef RENDERER_BENCH_LEGACY
  when (verify options) verifyWorldPaths
#endif
  forM_ (workloads options) (runWorkload options)

data Samples = Samples ![Word64] ![Double]

data Worker = Worker
  { workerThread :: !ThreadId
  , workerReady :: !(MVar (Either SomeException String))
  , workerSamples :: !(MVar (Either SomeException Samples))
  , workerExited :: !(MVar (Either SomeException ()))
  }

runWorkload :: Options -> Workload -> IO ()
runWorkload options workload = do
  start <- newEmptyMVar
  finish <- newEmptyMVar
  withWorkers (jobs options) (spawnWorker start finish) $ \workers -> do
    adapters <- traverse (awaitResult . workerReady) workers
    allocationBefore <- allocatedBytes
    startNSec <- getMonotonicTimeNSec
    putMVar start ()
    samples <- traverse (awaitResult . workerSamples) workers
    endNSec <- getMonotonicTimeNSec
    allocationAfter <- allocatedBytes
    putMVar finish ()
    forM_ workers (awaitResult . workerExited)
    let count = frames options * jobs options
        wallMS = milliseconds (endNSec - startNSec)
    printf "case=%s mode=%s jobs=%d frames-per-job=%d warmup-per-job=%d extent=%dx%d adapters=%s\n"
      (workloadName workload) (modeName (mode options)) (jobs options) (frames options)
      (warmup options) extent extent (show adapters)
    printf "wall-ms=%.3f completed-frames=%d frames-per-second=%.1f\n"
      wallMS count (fromIntegral count * 1000 / wallMS)
    describe "frame-call-ms" (concat [map milliseconds times | Samples times _ <- samples])
    describe "gpu-timestamp-ms" (concat [map (/ 1000000) times | Samples _ times <- samples])
    case (-) <$> allocationAfter <*> allocationBefore of
      Nothing -> putStrLn "ghc-allocation unavailable (enable +RTS -T -RTS)"
      Just bytes -> printf "ghc-allocated-bytes=%d ghc-bytes-per-frame=%.1f\n"
        bytes (fromIntegral bytes / fromIntegral count :: Double)
  where
    spawnWorker :: MVar () -> MVar () -> IO Worker
    spawnWorker start finish = do
      ready <- newEmptyMVar
      samples <- newEmptyMVar
      exited <- newEmptyMVar
      thread <- forkIOWithUnmask $ \unmask -> do
        outcome <- try $ unmask $ withHiddenRenderer $ \renderer ->
          withWorkload renderer (mode options) workload $ \draw -> do
            forM_ [0 .. warmup options - 1] draw
            waitRenderer renderer
            void (gpuTimes renderer)
            putMVar ready (Right (rendererAdapterName renderer))
            readMVar start
            measured <- measure renderer (frames options) draw
            putMVar samples (Right measured)
            readMVar finish
        case outcome of
          Left failure -> do
            void (tryPutMVar ready (Left failure))
            void (tryPutMVar samples (Left failure))
          Right () -> pure ()
        putMVar exited outcome
      pure (Worker thread ready samples exited)

withWorkers :: Int -> IO Worker -> ([Worker] -> IO a) -> IO a
withWorkers count spawn use = go count []
  where
    go 0 workers = use workers
    go remaining workers = bracket spawn join $ \worker ->
      go (remaining - 1) (worker : workers)
    join worker = killThread (workerThread worker) >> void (readMVar (workerExited worker))

awaitResult :: MVar (Either SomeException a) -> IO a
awaitResult result = readMVar result >>= either throwIO pure

allocatedBytes :: IO (Maybe Word64)
allocatedBytes = do
  enabled <- getRTSStatsEnabled
  if enabled
    -- Sample cumulative allocation after GC, outside the wall interval.
    then performGC >> (Just . allocated_bytes <$> getRTSStats)
    else pure Nothing

measure :: Renderer -> Int -> (Int -> IO ()) -> IO Samples
measure renderer count draw = loop 0 [] []
  where
    loop index calls gpuChunks
      | index == count = do
          waitRenderer renderer
          tailTimes <- gpuTimes renderer
          pure (Samples calls (concat (tailTimes : gpuChunks)))
      | otherwise = do
          before <- getMonotonicTimeNSec
          draw index
          after <- getMonotonicTimeNSec
          let next = index + 1
              !elapsed = after - before
          -- Reclaim completed reports without waiting for more GPU work.
          chunks <- if rem next 128 == 0
            then (: gpuChunks) <$> gpuTimes renderer
            else pure gpuChunks
          loop next (elapsed : calls) chunks

gpuTimes :: Renderer -> IO [Double]
#ifdef RENDERER_BENCH_LEGACY
-- Legacy offscreen draws run synchronously without timestamp queries.
gpuTimes _ = pure []
#else
gpuTimes renderer = do
  reports <- drainReports renderer
  pure [time | report <- reports, Just time <- [frameGPUNSec (reportMetrics report)]]
#endif

milliseconds :: Word64 -> Double
milliseconds value = fromIntegral value / 1000000

describe :: String -> [Double] -> IO ()
describe label values = do
  let ordered = sort values
      rank percent = listToMaybe (drop (div (percent * length ordered - 1) 100) ordered)
  case (rank 50, rank 95) of
    (Just median, Just p95) ->
      printf "%s p50=%.3f p95=%.3f samples=%d\n" label median p95 (length values)
    _ -> printf "%s unavailable\n" label

extent :: Int
extent = 512

withHiddenRenderer :: (Renderer -> IO a) -> IO a
withHiddenRenderer use =
  withWindowVisibility False (WindowConfig "Haskell Game IO renderer benchmark" extent extent) $ \window ->
    withRenderer window use

withTarget :: Renderer -> (RenderTarget -> IO a) -> IO a
withTarget renderer =
  bracket (createRenderTarget renderer RGBA8 extent extent) (destroyRenderTarget renderer)

withWorld :: Renderer -> (InstanceTemplate -> Material -> IO a) -> IO a
withWorld renderer use =
  bracket (createInstanceTemplate renderer instanceCorners) (destroyInstanceTemplate renderer) $ \template ->
    bracket (createMaterial renderer instanceMaterial) (destroyMaterial renderer) (use template)

drawPasses :: Mode -> Renderer -> [RenderPass] -> IO ()
drawPasses Sync = renderOffscreen
#ifndef RENDERER_BENCH_LEGACY
drawPasses Submit = \renderer passes -> void (submitOffscreen renderer passes)
#endif

withWorkload :: Renderer -> Mode -> Workload -> ((Int -> IO ()) -> IO a) -> IO a
withWorkload renderer submission workload use = withTarget renderer $ \target ->
  let draw = drawPasses submission renderer
      world command = draw (worldPass target command)
  in case workload of
    DynamicResident -> withWorld renderer $ \template material ->
      use $ \index ->
        bracket (createInstances renderer (recordsAt index)) (destroyInstances renderer) $ \instances ->
          world (WorldInstances template instances material inputs identityMat4)
    StaticInstances -> withWorld renderer $ \template material ->
      bracket (createInstances renderer (recordsAt 0)) (destroyInstances renderer) $ \instances ->
        use (const (world (WorldInstances template instances material inputs identityMat4)))
    Overlay -> use (const (draw [RenderPass target (Frame clearColor [] overlayTiles)]))
    Offscreen -> withTarget renderer $ \source ->
      let sourceFrame = Frame (Color 0.08 0.30 0.64 1) [] []
          sample = OverlayBatch (Just (renderTargetTexture source)) (quad 0 0 side side (Color 1 1 1 1))
          side = fromIntegral extent
      in use (const (draw [RenderPass source sourceFrame, RenderPass target (Frame clearColor [] [sample])]))
#ifndef RENDERER_BENCH_LEGACY
    DynamicStream -> withWorld renderer $ \template material ->
      use $ \index ->
        world (WorldStream template (recordsAt index) material inputs identityMat4)
    DynamicGenerate -> withWorld renderer $ \template material ->
      use $ \index ->
        world (WorldGenerate template 4096 (instanceAt index) material inputs identityMat4)
#endif

worldPass :: RenderTarget -> WorldDraw -> [RenderPass]
worldPass target draw = [RenderPass target (Frame clearColor [draw] [])]

clearColor :: Color
clearColor = Color 0.03 0.06 0.11 1

inputs :: ShaderInputs
inputs = ShaderInputs [] []

instanceCorners :: [Vec3]
instanceCorners =
  [ Vec3 (-r) (-r) 0, Vec3 r (-r) 0, Vec3 r r 0
  , Vec3 (-r) (-r) 0, Vec3 r r 0, Vec3 (-r) r 0
  ]
  where
    r = 0.010

instanceMaterial :: MaterialConfig
instanceMaterial = MaterialConfig WorldDepth vertex (FragmentShader InterpolatedColor)
  where
    root = MakeVec3 (Component X4 InstanceRoot) (Component Y4 InstanceRoot) (Component Z4 InstanceRoot)
    vertex = VertexShader
      (Transform (Homogeneous (FloatBinary Float3 AddF VertexPosition root)))
      (MakeVec2 0 0) InstanceColor

recordsAt :: Int -> [InstanceData]
recordsAt frameIndex =
  [ instanceAt frameIndex index | index <- [0 .. 4095] ]

{-# INLINE instanceAt #-}
instanceAt :: Int -> Int -> InstanceData
instanceAt frameIndex i =
  InstanceData (Vec4 (center column + shift) (center row) 0.5 1) (Vec4 shift 0 0 1)
    (fromIntegral (25 + column * 2), fromIntegral (90 + row), 185, 255) (fromIntegral i)
  where
    (row, column) = i `quotRem` 64
    center :: Int -> Float
    center index = (fromIntegral index + 0.5) / 32 - 1
    shift = fromIntegral (rem frameIndex 16) / 4096

overlayTiles :: [OverlayBatch]
overlayTiles =
  [ OverlayBatch Nothing (quad (x * 8) (y * 16) 8 16 (Color 0.28 0.74 1 0.62))
  | y <- [0 .. 31], x <- [0 .. 63]
  ]

quad :: Float -> Float -> Float -> Float -> Color -> [Vertex]
quad x y width height color =
  [ corner x y 0 0, corner right y 1 0, corner right bottom 1 1
  , corner x y 0 0, corner right bottom 1 1, corner x bottom 0 1
  ]
  where
    right = x + width
    bottom = y + height
    corner px py u v = Vertex px py 0 u v color

#ifndef RENDERER_BENCH_LEGACY
verifyWorldPaths :: IO ()
verifyWorldPaths =
  withHiddenRenderer $ \renderer -> withTarget renderer $ \target -> withWorld renderer $ \template material -> do
    let records = recordsAt 3
        readWorld draw = renderOffscreenReadback renderer (worldPass target draw) target
    resident <- bracket (createInstances renderer records) (destroyInstances renderer) $ \instances ->
      readWorld (WorldInstances template instances material inputs identityMat4)
    streamed <- readWorld (WorldStream template records material inputs identityMat4)
    generated <- readWorld (WorldGenerate template 4096 (instanceAt 3) material inputs identityMat4)
    let centerFirst = BS.take 4 (BS.drop ((4 * extent + 4) * 4) (pixelRGBA8 streamed))
    let dimensions = (pixelWidth streamed, pixelHeight streamed)
    unless (streamed == resident) (die "Resident and streamed RGBA8 output differ")
    unless (generated == resident) (die "Resident and generated RGBA8 output differ")
    unless (dimensions == (extent, extent) && centerFirst == BS.pack [25, 90, 185, 255]) $
      die ("Unexpected dimensions and first instance pixel " ++ show (dimensions, BS.unpack centerFirst))
    putStrLn "Verified equal resident, streamed and generated RGBA8 output at frame 3"
#endif

{-# LANGUAGE ForeignFunctionInterface #-}

module Main (main) where

import Control.Concurrent (getNumCapabilities, runInBoundThread)
import Control.Monad (forM, forM_, unless, void, when)
import Data.Int (Int32, Int64)
import Data.List (intercalate)
import Data.Ratio ((%))
import Data.Word (Word32, Word64)
import Debug.Trace (traceEventIO)
import Director qualified as D
import Foreign (Ptr, alloca, peek)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (getAllocationCounter)
import GHC.Stats qualified as RTS
import GameIO.Graphics qualified as G
import GameIO.Graphics.Compositor qualified as C
import GameIO.Studio qualified as S
import System.CPUTime (getCPUTime)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)
import Tidal qualified

data Options = Options
  { frameCount :: !Int
  , eventMarkers :: !Bool
  , extraRehearsal :: !Bool
  }

size :: (Int, Int)
size = (800, 450)

clipFrames :: Int
clipFrames = 1200

usage :: String
usage = "Usage: frame-pacing [--frames 1..1200] [--trace] [--extra-rehearsal] +RTS -T [RTS options] -RTS"

parse :: Options -> [String] -> Maybe Options
parse options [] = Just options
parse options ("--trace" : rest) = parse options { eventMarkers = True } rest
parse options ("--extra-rehearsal" : rest) = parse options { extraRehearsal = True } rest
parse options ("--frames" : value : rest) = do
  count <- readMaybe value
  if count >= 1 && count <= clipFrames
    then parse options { frameCount = count } rest
    else Nothing
parse _ _ = Nothing

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--help"] -> putStrLn usage
    _ -> maybe (die usage) (runInBoundThread . run) (parse (Options clipFrames False False) args)

run :: Options -> IO ()
run options = do
  enabled <- RTS.getRTSStatsEnabled
  unless enabled (die "Enable GHC runtime statistics with +RTS -T -RTS.")
  (warmup, frames) <- either (die . show) pure $ do
    desk <- D.flightDesk
    let take' = S.emptyTake desk
        warmupTimes = [0, 5, 10, 15] ++ [15 | extraRehearsal options]
    warmup <- D.frames take' warmupTimes
    frames <- D.frames take' [fromIntegral i % 60 | i <- [0 .. frameCount options - 1]]
    pure (warmup, frames)
  rows <- G.withOffscreenRenderer $ \renderer ->
    Tidal.withGallery renderer $ \gallery ->
      C.withCompositor renderer $ \compositor -> alloca $ \cycleBuffer -> do
        capabilities <- getNumCapabilities
        hPutStrLn stderr (G.rendererAdapterName renderer ++ ", capabilities=" ++ show capabilities)
        let picture = Tidal.picture gallery size . D.shot
        forM_ warmup (C.rehearse compositor size . picture)
        void (G.drainReports renderer)
        thread <- getCurrentThread
        let sample = counters thread cycleBuffer
            mark frame phase = when (eventMarkers options) $
              traceEventIO ("frame-pacing " ++ show frame ++ " " ++ phase)
        cpuStart <- getCPUTime
        samples <- forM (zip [0..] frames) $ \(frame, shot) -> do
          mark frame "submit"
          before <- sample
          serial <- C.submitPicture compositor size (picture shot)
          submitted <- sample
          mark frame "wait"
          G.waitRenderer renderer
          finished <- sample
          mark frame "complete"
          latest <- G.rendererLastMetrics renderer
          case latest of
            Just metrics | G.frameSubmissionIndex metrics == serial ->
              pure $! Row frame (clockNSec before) (delta before submitted) (delta submitted finished) metrics
            _ -> die ("Missing renderer metrics for submission " ++ show serial)
        cpuEnd <- getCPUTime
        hPutStrLn stderr ("process_cpu_ns=" ++ show ((cpuEnd - cpuStart) `quot` 1000))
        pure samples
  putStrLn $ intercalate ","
    [ "frame", "serial", "start_ns", "submit_ns", "wait_ns", "prepare_ns", "encode_ns"
    , "vk_submit_ns", "gpu_ns", "submit_thread_cycles", "wait_thread_cycles"
    , "submit_alloc_bytes", "wait_alloc_bytes", "submit_gcs", "wait_gcs"
    , "submit_major_gcs", "wait_major_gcs", "submit_gc_ns", "wait_gc_ns" ]
  mapM_ (putStrLn . renderRow) rows

data Counters = Counters
  { clockNSec :: !Word64
  , threadCycles :: !Word64
  , allocationCounter :: !Int64
  , collections :: !Word32
  , majorCollections :: !Word32
  , collectionNSec :: !RTS.RtsTime
  }

counters :: Ptr () -> Ptr Word64 -> IO Counters
counters thread buffer = do
  now <- getMonotonicTimeNSec
  ok <- queryThreadCycleTime thread buffer
  when (ok == 0) (die "QueryThreadCycleTime failed.")
  cycles <- peek buffer
  allocated <- getAllocationCounter
  stats <- RTS.getRTSStats
  pure $! Counters now cycles allocated (RTS.gcs stats) (RTS.major_gcs stats) (RTS.gc_elapsed_ns stats)

data Phase = Phase
  { elapsedNSec :: !Word64
  , consumedCycles :: !Word64
  , allocatedBytes :: !Int64
  , gcCount :: !Word32
  , majorGCCount :: !Word32
  , gcNSec :: !RTS.RtsTime
  }

delta :: Counters -> Counters -> Phase
delta before after = Phase
  (clockNSec after - clockNSec before)
  (threadCycles after - threadCycles before)
  (allocationCounter before - allocationCounter after)
  (collections after - collections before)
  (majorCollections after - majorCollections before)
  (collectionNSec after - collectionNSec before)

data Row = Row !Int !Word64 !Phase !Phase !G.FrameMetrics

renderRow :: Row -> String
renderRow (Row frame start submit wait metrics) = intercalate ","
  [ show frame, show (G.frameSubmissionIndex metrics), show start
  , show (elapsedNSec submit), show (elapsedNSec wait), show (G.framePrepareNSec metrics)
  , show (G.frameEncodeNSec metrics), show (G.frameSubmitNSec metrics), maybe "" show (G.frameGPUNSec metrics)
  , show (consumedCycles submit), show (consumedCycles wait)
  , show (allocatedBytes submit), show (allocatedBytes wait)
  , show (gcCount submit), show (gcCount wait), show (majorGCCount submit), show (majorGCCount wait)
  , show (gcNSec submit), show (gcNSec wait) ]

foreign import ccall unsafe "GetCurrentThread"
  getCurrentThread :: IO (Ptr ())

foreign import ccall unsafe "QueryThreadCycleTime"
  queryThreadCycleTime :: Ptr () -> Ptr Word64 -> IO Int32

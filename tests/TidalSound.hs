-- Exercise the public recording path, including the score itself, without
-- opening an audio endpoint or creating a window.
module Main (main) where

import Control.Exception (bracket, try)
import Control.Monad (forM_, unless)
import Data.Array (Array, listArray, (!))
import Data.ByteString qualified as BS
import Flight
import GameIO.Audio qualified as Audio
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openBinaryTempFile)
import Tidal.Sound (soundRate, writeSound)

main :: IO ()
main = bracket temporaryPath removeFile $ \path -> do
  let total = round (duration * fromIntegral soundRate)
      neutralFlight = route (const neutral)
      steerRight = route (\tick -> if tick > 240 then Controls 1 (-0.6) else neutral)
      orbit i = (neutralFlight i)
        { shotLens = Orbit, shotZoom = 1.32, shotYawTrim = 2.35, shotPitchTrim = -0.28 }
      record i count source = writeSound path i count source >> BS.readFile path
  full <- record 0 total neutralFlight
  decoded <- Audio.decodeWav full
  let body = BS.drop 44 full
  check "20 seconds of stereo PCM16" $
    soundRate == 48000 && total == 960000 && Audio.pcmSampleRate decoded == soundRate &&
    Audio.pcmChannels decoded == Audio.Stereo && Audio.pcmFrames decoded == total &&
    BS.length body == 4*total
  check "silent seam and no hard cuts" (continuous body)
  let cut i count = BS.take (4*count) (BS.drop (4*i) body)
  -- Include a sub-tick cut, the two membrane crossings, and the last frame.
  forM_ [(0,1),(283,117),(479184,24000),(506399,803),(total-406,406),(total-1,1)] $
    \(i,count) -> do
      segment <- record i count neutralFlight
      check ("sample-accurate cut at " ++ show i) (BS.drop 44 segment == cut i count)
  camera <- record 0 total orbit
  check "camera-only edits leave the entire WAVE unchanged" (camera == full)
  pilot <- BS.drop 44 <$> record 0 (4*soundRate) steerRight
  check "no change before steering" (BS.take (8*soundRate) pilot == cut 0 (2*soundRate))
  check "steering changes the sound" (pilot /= cut 0 (4*soundRate))
  invalid <- try (writeSound path (total-1) 2 neutralFlight)
  check "cannot wrap a recording through the end" (invalid == Left (Audio.InvalidFrameCount 2))
  putStrLn "Tidal Glass recording, continuity, camera, steering and cut checks passed"
  where
    temporaryPath = do
      directory <- getTemporaryDirectory
      (path,handle) <- openBinaryTempFile directory "tidal.wav"
      hClose handle
      pure path

route :: (Int -> Controls) -> Int -> Shot
route drive = atFrame
  where
    atFrame frame =
      let state = positions ! (frame `div` (soundRate `div` fromInteger tickHz))
      in pose 0 state state
    ticks = round (duration * fromInteger tickHz)
    positions :: Array Int Flight
    positions = listArray (0,ticks) (scanl step launch [1..ticks])
    step flight t = steer (fromIntegral t) (drive t) flight

-- These limits describe this arrangement, not arbitrary music. Inspect the
-- actual bytes: a muted track, full-scale clip, or quarter-scale jump in
-- either channel would all survive an exact slice comparison.
continuous :: BS.ByteString -> Bool
continuous bytes = scan 0 0 0 0 0
  where
    signed i =
      let n = fromIntegral (BS.index bytes i) + 256*fromIntegral (BS.index bytes (i+1)) :: Int
      in if n >= 32768 then n-65536 else n
    scan !i !prevL !prevR !peakL !peakR
      | i >= BS.length bytes = prevL == 0 && prevR == 0 && min peakL peakR > 4096
      | otherwise =
          let l = signed i
              r = signed (i+2)
              amplitude = max (abs l) (abs r)
          in (i /= 0 || amplitude == 0) && amplitude < 32767 &&
             abs (l-prevL) < 8192 && abs (r-prevR) < 8192 &&
             scan (i+4) l r (max peakL (abs l)) (max peakR (abs r))

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

-- | The same flight can drive a native stream or an exact run of PCM frames.
module Tidal.Sound (withSound, writeSound, soundRate) where

import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (AsyncException (ThreadKilled), bracket, evaluate, fromException, throwIO, try)
import Control.Monad (when)
import Data.Array (Array, listArray, (!))
import Data.IORef (IORef, atomicWriteIORef, newIORef, readIORef)
import Data.Word (Word64)
import Flight (Shot (..), duration, tickHz)
import GHC.Clock (getMonotonicTimeNSec)
import GameIO.Audio qualified as Audio
import GameIO.Audio.Score (StereoSample (..), renderStereo, writeWave)
import System.IO (hPutStrLn, stderr)
import Tidal.Sound.Music (music)
import Tidal.Sound.Synthesis

period :: Int
period = round (duration * fromIntegral soundRate)

backing :: Field
backing = field period music

-- The downstroke moves from the shoulder (pi) out to the tip (3.45).
-- Ice-hiss from low flight follows the tip down towards sea level at -10 m.
data Wind = Wind !Double !Double !Double

wind :: Shot -> Wind
wind shot = Wind (rush*(1-pan)) (rush*(1+pan)) spray
  where
    phase = realToFrac (shotFlap shot)
    bank = realToFrac (shotBank shot)
    plunge = max 0 (cos (phase-3.45))
    wing = plunge*plunge*plunge*plunge
    height = realToFrac (shotY shot) + 10 + 1.2*sin (phase-0.14)
    sea = rise 0 12 (realToFrac (shotZ shot))
    pan = 0.39*bank
    speed = min 1.4 (realToFrac (abs (shotVx shot) + abs (shotVy shot)) / 10)
    rush = 0.011 + 0.021*speed + wing*(0.067 + 0.035*speed)
    spray = sea * (1-rise 1 8 height) * (0.042+0.03*wing)

blend :: Double -> Wind -> Wind -> Wind
blend u (Wind a b c) (Wind x y z) = Wind (mix a x) (mix b y) (mix c z)
  where mix p q = p + (q-p)*u

-- Both clocks arrive here. Noise is indexed by source frame, so a seek
-- reconstructs even the turbulent detail without stepping from the start.
at :: Int -> Wind -> StereoSample
at source (Wind left right spray) =
  StereoSample (channel l 0 left) (channel r 43.87 right)
  where
    n = source `mod` period
    t = fromIntegral n / fromIntegral soundRate
    StereoSample l r = sample backing n
    edge = window 0.023 0.24 (fromIntegral period / fromIntegral soundRate) t
    hush = 1 - 0.78 * window 0.21 0.145 0.355 (t-9.62)
             - 0.68 * window 0.21 0.18 0.52 (t-10)
    channel dry offset gain =
      let u = t+offset
          cloth = noise (328*u) + 0.51*noise (1260*u) + 0.18*noise (6432*u)
          foam = noise (2761*u) + 0.41*noise (9671*u)
          pressure = realToFrac dry + gain*cloth + spray*foam
      in realToFrac (0.94 * tanh (1.34 * edge * hush * pressure))

-- | Absolute first frame, frame count, and shots indexed by absolute audio
-- frame. Interpolate between the two simulation ticks enclosing a sample,
-- even at a cut. Rendering any slice gives the same PCM as cutting the
-- complete recording. No real-time clock or endpoint participates here.
writeSound :: FilePath -> Int -> Int -> (Int -> Shot) -> IO ()
writeSound path start count shot
  | start < 0 || start >= period = throwIO (Audio.VoicePositionOutOfRange start)
  | count <= 0 || count > period-start = throwIO (Audio.InvalidFrameCount count)
  | otherwise = writeWave path soundRate count score
  where
    stride = soundRate `div` fromInteger tickHz
    firstTick = start `div` stride
    lastTick = (start+count-1) `div` stride + 1
    controls :: Array Int Wind
    controls = listArray (firstTick,lastTick)
      [wind (shot (tick*stride)) | tick <- [firstTick..lastTick]]
    score i =
      let (tick,j) = (start+i) `quotRem` stride
      in at (start+i) (blend (fromIntegral j / fromIntegral stride)
                             (controls ! tick) (controls ! (tick+1)))

-- The graphics thread publishes a timestamped control point. Only the
-- producer owns the cursor and the stream. For a stalled or hidden window
-- it stops extrapolating, then re-primes from the next visible position.
type Input = Maybe (Word64, Float, Shot)

withSound :: ((Maybe (Float, Shot) -> IO ()) -> IO a) -> IO a
withSound action = bracket acquire release $ \opened -> case opened of
  Left issue -> do
    hPutStrLn stderr ("Audio unavailable, continuing silently: " ++ show issue)
    action (const (pure ()))
  Right audio -> do
    stream <- Audio.openStream audio soundRate Audio.Stereo capacity
    latest <- newIORef Nothing
    done <- newEmptyMVar
    let publish Nothing = atomicWriteIORef latest Nothing
        publish (Just (rate,shot)) = do
          now <- getMonotonicTimeNSec
          atomicWriteIORef latest (Just (now,rate,shot))
        start = forkFinally (produce stream latest) (putMVar done)
        stop tid = do
          killThread tid
          result <- takeMVar done
          case result of
            Left issue | Just ThreadKilled <- fromException issue -> pure ()
                       | otherwise -> throwIO issue
            Right () -> pure ()
    bracket start stop $ \_ -> action publish
  where
    acquire = do
      _ <- evaluate backing
      try @Audio.AudioError (Audio.openAudio Audio.defaultAudioConfig)
    release = either (const (pure ())) Audio.closeAudio

capacity :: Int
capacity = soundRate `div` 25

-- While draining, the count is how much space must become available
-- before the last audible frame has been mixed. The zero tail gives us
-- time to pause the voice without an underrun.
data State = Quiet | Playing !Double !Double !Wind | Draining !Int

fadeFrames :: Int
fadeFrames = soundRate `div` 200

cross :: Float -> StereoSample -> StereoSample -> StereoSample
cross u (StereoSample l r) (StereoSample l' r') =
  StereoSample (l + u*(l'-l)) (r + u*(r'-r))

moving :: Double -> Wind -> StereoSample
moving source motion
  | u == 0 = at index motion
  | otherwise = cross (realToFrac u) (at index motion) (at (index+1) motion)
  where
    index = floor source
    u = source - fromIntegral index

-- Preserve already queued samples across a cut. Crossfade where the old
-- queue ends, so no snapshot of a concurrently moving read cursor is needed.
transition :: State -> Int -> StereoSample -> StereoSample
transition previous i incoming
  | i >= fadeFrames = incoming
  | otherwise =
      let u = realToFrac (rise 0 (fromIntegral fadeFrames) (fromIntegral i))
          outgoing = case previous of
            Playing cursor speed motion -> moving (cursor + speed*fromIntegral i) motion
            _ -> StereoSample 0 0
      in cross u outgoing incoming

produce :: Audio.AudioStream -> IORef Input -> IO ()
produce stream latest = do
  outcome <- try @Audio.AudioError (loop Quiet)
  case outcome of
    Left issue -> hPutStrLn stderr ("Audio stream stopped: " ++ show issue)
    Right () -> pure ()
  where
    voice = Audio.streamVoice stream
    loop previous = do
      input <- readIORef latest
      now <- getMonotonicTimeNSec
      next <- case input of
        Just (stamp,rate,shot) | rate > 0, now-stamp < 300000000 -> do
          let age = fromIntegral (now-stamp) / 1e9
              speed = realToFrac rate
              position = (realToFrac (shotSeconds shot) + age*speed) * fromIntegral soundRate
          room <- Audio.streamWritableFrames stream
          let expected = position + fromIntegral (capacity-room)*speed
              drift cursor = let d = expected-cursor
                             in d - fromIntegral (round (d / fromIntegral period) :: Int)*fromIntegral period
              current = wind shot
          if room < fadeFrames then pure previous else do
            let (start,make) = case previous of
                  Playing cursor oldSpeed old
                    | speed == oldSpeed, abs (drift cursor) < 0.08 * fromIntegral soundRate ->
                        (cursor, \i -> moving (cursor+speed*fromIntegral i)
                           (blend (fromIntegral i / fromIntegral room) old current))
                  _ -> let cut = fromIntegral (round expected :: Int)
                       in (cut, \i -> transition previous i (moving (cut+speed*fromIntegral i) current))
            enqueue room make
            case previous of
              Quiet -> Audio.resumeVoice voice
              _ -> pure ()
            pure (Playing (start+speed*fromIntegral room) speed current)
        _ -> drain previous
      threadDelay 3000
      loop next
    drain Quiet = pure Quiet
    drain previous = do
      room <- Audio.streamWritableFrames stream
      case previous of
        Playing {} | room >= capacity `div` 2 -> do
          enqueue room (\i -> transition previous i (StereoSample 0 0))
          pure (Draining (capacity-room+fadeFrames))
        Draining through | room >= through -> do
          Audio.pauseVoice voice
          Audio.resetStream stream
          pure Quiet
        _ -> pure previous
    enqueue count make = do
      pcm <- renderStereo soundRate count make
      written <- Audio.writeStream stream pcm
      when (written /= count) (fail "Single-producer stream lost its reserved capacity")

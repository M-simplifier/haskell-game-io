-- | A short, seekable acoustic scene. Compose continuous gestures in seconds,
-- then print them into one immutable stereo field before opening a device.
module Tidal.Sound.Synthesis
  ( Field, field, sample, soundRate
  , Event (..), Voice (..), note, wave, noise, rise, window
  ) where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Array.ST (STUArray, newArray, readArray, runSTUArray, writeArray)
import Data.Array.Unboxed (UArray, (!))
import Data.Bits (shiftR, xor)
import Data.Word (Word32)
import GameIO.Audio.Score (StereoSample (..))

soundRate :: Int
soundRate = 48000

-- Start, duration, gain, pan (-1..1), pressure as a function of local time.
data Event = Event !Double !Double !Double !Double (Double -> Double)

data Voice = Call | Cantor | Veil | Bass | Wire | Drop | Skin

-- Articulations share a harmonic series, but not a fixed spectrum. The
-- creature leans down through the pitch, the upper voice scoops up into it.
note :: Voice -> Double -> Double -> Int -> Double -> Double -> Event
note voice start spanS pitch gain pan = Event start spanS gain pan play
  where
    hz = 440 * 2 ** (fromIntegral (pitch - 69) / 12)
    play = case voice of
      Call -> \t ->
        let throat = wave (2.6*t + 0.1 * wave (0.7*t))
            p = hz * (t - 0.015*exp (-9*t) - 0.027*t*t + 0.0012*throat)
            press = rise 0 0.14 t * (0.8 + 0.2*throat)
            body = wave (p + 0.067 * press * wave (2*p))
        in window 0.054 0.17 spanS t *
          (body + 0.61*wave (0.5*p) + 0.49*wave (2.002*p)
            + press*(0.32*wave (3*p) + 0.19*wave (5*p + 0.12*throat)))
      Cantor -> \t ->
        let breath = rise 0.032 0.24 t
            vibrato = breath * wave (5.38*t + 0.08*wave (3*t))
            p = hz * (t + 0.0033*exp (-26*t) + 0.00024*vibrato)
            shine = 0.37 + 0.48*exp (-9*t)
            air = noise (5380*t + hz) - noise (1230*t)
        in window 0.053 0.17 spanS t *
          (wave p + 0.29*wave (0.997*p + 0.11)
            + shine*(0.66*wave (2*p+0.11) + 0.36*wave (3*p+0.04)
            + 0.23*wave (4.001*p) + 0.12*wave (6*p)) + 0.039 * air)
      Veil -> \t ->
        let p = t*hz + 0.045*wave (4.15*t + hz)
            grain = 0.72 + 0.22 * wave (0.62*t + 0.03*hz)
        in window (min 0.42 (spanS*0.26)) 0.52 spanS t * grain *
          (wave p + 0.67*wave (1.004*p + 0.23) + 0.48*wave (1.995*p)
            + 0.33*wave (3*p+0.04) + 0.19*wave (3.98*p) + 0.13*wave (6*p))
      Bass -> \t ->
        let p = t * hz - 0.06 * exp (-22*t)
        in window 0.025 0.21 spanS t * (0.8 + 0.18*exp (-3*t)) *
          (wave p + 0.57*wave (2*p+0.14) + 0.28*wave (3*p) + 0.096*wave (5*p))
      Wire -> \t ->
        let p = hz*t
            attack = exp (-23*t)
        in window 0.0018 0.11 spanS t * exp (-3.75*t) *
          (wave p + 0.48*wave (2.003*p) + 0.36*wave (3.005*p)
            + attack*(0.67*wave (4.013*p) + 0.51*wave (6.037*p)
              + 0.19*noise (5300*t + hz)))
      Drop -> \t ->
        let p = t*hz
        in window 0.003 0.23 spanS t * exp (-2.65*t) *
          (wave p + 0.42*wave (1.004*p) + 0.32*wave (2.008*p)
            + exp (-5*t)*(0.41*wave (2.731*p) + 0.29*wave (4.118*p)))
      Skin -> \t ->
        let p = hz*t - 1.61*exp (-26*t)
        in window 0.0017 0.07 spanS t * exp (-7*t) *
          (wave p + 0.4*wave (1.586*p) + 0.14*wave (2.207*p)
            + 0.56*noise (5700*t) * exp (-53*t))

wave :: Double -> Double
wave x = sin (2*pi*x)
{-# INLINE wave #-}

-- Smooth value noise at an arbitrary phase, with no mutable random seed.
noise :: Double -> Double
noise phase = a + (b-a)*u*u*(3-2*u)
  where
    index = floor phase :: Int
    u = phase - fromIntegral index
    a = randomAt (fromIntegral index)
    b = randomAt (fromIntegral (index+1))
    randomAt :: Word32 -> Double
    randomAt n =
      let x = (n + 0xe65d3621) * 0xb5297a4d
          y = (x `xor` (x `shiftR` 16)) * 0x68e31da5
      in fromIntegral (y `xor` (y `shiftR` 15)) / 2147483648 - 1
{-# INLINE noise #-}

rise :: Double -> Double -> Double -> Double
rise start end x = u*u*(3-2*u)
  where u = max 0 (min 1 ((x-start)/(end-start)))
{-# INLINE rise #-}

window :: Double -> Double -> Double -> Double -> Double
window attack release duration t = rise 0 attack t * rise 0 release (duration-t)
{-# INLINE window #-}

newtype Field = Field (UArray Int Float)

sample :: Field -> Int -> StereoSample
sample (Field samples) n = StereoSample (samples ! (2*n)) (samples ! (2*n+1))
{-# INLINE sample #-}

field :: Int -> [Event] -> Field
field count events = Field $ runSTUArray $ do
  output <- newArray (0,2*count-1) 0
  forM_ events $ \(Event start lengthS gain pan play) -> do
    let begin = round (start * fromIntegral soundRate)
        end = min count (begin + round (lengthS * fromIntegral soundRate))
        l = gain * sqrt (1-pan)
        r = gain * sqrt (1+pan)
        add !i !x = readArray output i >>= writeArray output i . (+x)
        loop !n = when (n < end) $ do
          let t = fromIntegral (n-begin) / fromIntegral soundRate
              !x = play t
          add (2*n) (realToFrac (x*l))
          add (2*n+1) (realToFrac (x*r))
          loop (n+1)
    loop (max 0 begin)
  chamber count output
  pure output

-- Four dissimilar round trips. An orthogonal scattering matrix folds them
-- into one another, losing more high frequencies with every reflection.
chamber :: Int -> STUArray s Int Float -> ST s ()
chamber count output = do
  room <- newArray (0,4*4096-1) 0 :: ST s (STUArray s Int Float)
  let loop !i !a0 !b0 !c0 !d0 = when (i < count) $ do
        let echo channel delay prev = do
              x <- readArray room (channel*4096 + (i-delay) `mod` 4096)
              pure (prev + 0.38*(x-prev))
            send channel = writeArray room (channel*4096 + i `mod` 4096)
        l <- readArray output (2*i)
        r <- readArray output (2*i+1)
        a <- echo 0 2017 a0
        b <- echo 1 2609 b0
        c <- echo 2 3253 c0
        d <- echo 3 3821 d0
        send 0 (l + 0.427*(a+b+c+d))
        send 1 (r + 0.427*(a-b+c-d))
        send 2 (0.55*(l+r) + 0.427*(a+b-c-d))
        send 3 (0.68*(l-r) + 0.427*(a-b-c+d))
        writeArray output (2*i)   (l + 0.147*(a-c+b))
        writeArray output (2*i+1) (r + 0.147*(b-d-a))
        loop (i+1) a b c d
  loop 0 0 0 0 0

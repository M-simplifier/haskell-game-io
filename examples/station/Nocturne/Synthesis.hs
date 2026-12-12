{-# LANGUAGE BangPatterns #-}

module Nocturne.Synthesis
  ( Cue (..)
  , Instrument (..)
  , note
  , mixScore
  , sampleRate
  , scoreFrames
  , wave
  , smooth
  , window
  , noise
  , grain
  ) where

import Control.Monad (forM_, when)
import Data.Array.IO (IOUArray, freeze, newArray, readArray, writeArray)
import Data.Array.Unboxed (UArray, listArray, (!))
import Data.Bits ((.&.), shiftR, xor)
import Data.Word (Word32)
import GameIO.Audio.Score (StereoSample (..))

sampleRate, scoreFrames :: Int
sampleRate = 48000
scoreFrames = 24 * sampleRate

-- Start and span in seconds, amplitude, pan in [-1,1], then pressure at an
-- elapsed time. The renderer wraps both pickups and releases around the loop.
data Cue = Cue !Float !Float !Float !Float (Float -> Float)

data Instrument = Felt | Bow | Glass | Air

-- Bow and Air have evolving harmonic spectra. Felt and Glass lose their
-- high modes early, so a soft reply can be heard over the previous decay.
note :: Instrument -> Float -> Float -> Int -> Float -> Float -> Cue
note instrument start hold pitch gain pan = Cue start spanS gain pan play
  where
    hz = 440 * 2 ** (fromIntegral (pitch - 69) / 12)
    tailS = case instrument of
      Felt -> 0.43
      Bow -> 0.69
      Glass -> 0.68
      Air -> 0.36
    spanS = hold + tailS
    play = case instrument of
      Felt -> \t ->
        let p = hz*t
            hammer = exp (-34*t)
            wire = wave p + 0.16*wave (1.0018*p+0.19)
              + 0.47*exp (-1.9*t)*wave (2.0012*p+0.08)
              + 0.20*exp (-4.3*t)*wave (3.006*p-0.03)
            strike = hammer * (0.28*wave (4.012*p) + 0.19*wave (6.051*p+0.21)
              + 0.047*noise (13600*t+hz))
        in window 0.0046 tailS spanS t * exp (-1.77*t) * (wire + strike)
      Bow -> \t ->
        let vibrato = smooth 0.11 0.53 t * wave (4.33*t + 0.005*hz)
            p = hz*t + 0.00041*hz*vibrato
            body = wave p + 0.46*wave (2*p+0.075) + 0.25*wave (3*p-0.09)
            pressure = 0.63+0.37*wave (0.79*t+0.011*hz)
            hair = 0.18*wave (4*p) + 0.097*wave (5*p+0.19)
              + 0.035*noise (5430*t+hz)
        in window (min 0.50 (0.29*hold)) tailS spanS t * (0.84+0.16*pressure)
            * (body + pressure*hair)
      Glass -> \t ->
        let p = hz*t
            ring = wave p + 0.13*wave (1.006*p-0.14)
              + exp (-2.9*t)*(0.34*wave (2.752*p) + 0.15*wave (3.83*p))
        in window 0.012 tailS spanS t * exp (-2.35*t) * ring
      Air -> \t ->
        let vibrato = smooth 0.08 0.39 t * wave (5.12*t + 0.007*hz)
            p = hz*t + 0.00033*hz*vibrato + 0.061*exp (-13*t)
            mouth = 0.27 + 0.50*smooth 0.034 0.23 t
                   - 0.35*smooth (0.54*hold) hold t
            breath = noise (11240*t+1.13*hz) - 0.45*noise (3720*t+hz)
        in window (min 0.17 (0.31*hold)) tailS spanS t *
            (wave p + mouth*(0.47*wave (2*p+0.055) + 0.22*wave (3*p)
                            + 0.08*wave (5*p+0.093)) + 0.08*breath)

-- Linear interpolation across a 4096-step circular sine. This gives the
-- partials one shared table and avoids calling libm for each harmonic.
wave :: Float -> Float
wave phase = a + fraction*(b-a)
  where
    position = 4096*phase
    i = floor position
    index = i .&. 4095
    fraction = position-fromIntegral i
    a = sineTable ! index
    b = sineTable ! (index+1)
{-# INLINE wave #-}

sineTable :: UArray Int Float
sineTable = listArray (0,4096)
  ([realToFrac (sin (2*pi*fromIntegral i/4096) :: Double) | i <- [0..4095 :: Int]] ++ [0])

smooth :: Float -> Float -> Float -> Float
smooth start end x = u*u*(3-2*u)
  where u = max 0 (min 1 ((x-start)/(end-start)))
{-# INLINE smooth #-}

window :: Float -> Float -> Float -> Float -> Float
window attack release lengthS t = smooth 0 attack t * smooth 0 release (lengthS-t)
{-# INLINE window #-}

-- Stateless signed white noise and cubic interpolation between grains.
grain :: Int -> Float
grain index = fromIntegral (mixed `shiftR` 8) / 8388608 - 1
  where
    n = fromIntegral index :: Word32
    stagger = (n + 0x3c6ef35f) * 0x85ebca6b
    hashed = (stagger `xor` (stagger `shiftR` 13)) * 0xc2b2ae35
    mixed = hashed `xor` (hashed `shiftR` 16)
{-# INLINE grain #-}

noise :: Float -> Float
noise x = a + (b-a)*u*u*(3-2*u)
  where
    index = floor x
    u = x - fromIntegral index
    a = grain index
    b = grain (index+1)
{-# INLINE noise #-}

-- Render once into one interleaved, unboxed field. An immutable, frame-indexed
-- view serves the mixer and the offline WAV writer with the same sample pairs.
mixScore :: [Cue] -> [Cue] -> (Int -> StereoSample) -> IO (Int -> StereoSample)
mixScore roomCues dryCues atmosphere = do
  output <- newArray (0, 2*scoreFrames-1) 0 :: IO (IOUArray Int Float)
  forM_ roomCues (printCue output)
  canopy output
  forM_ dryCues (printCue output)
  let blend :: Int -> IO ()
      blend !frame = when (frame < scoreFrames) $ do
        let StereoSample airL airR = atmosphere frame
        left <- readArray output (2*frame)
        right <- readArray output (2*frame+1)
        writeArray output (2*frame) (level (left + airL))
        writeArray output (2*frame+1) (level (right + airR))
        blend (frame+1)
  blend 0
  saved <- freeze output :: IO (UArray Int Float)
  pure $ \frame ->
    let j = 2*(frame `mod` scoreFrames)
    in StereoSample (saved ! j) (saved ! (j+1))
  where
    -- Smooth headroom for the contact, drop and wheel transients that may
    -- coincide. Small room and environmental signals retain their dynamics.
    level pressure = 0.95*x / sqrt (1+x*x)
      where x = 1.34 * pressure

printCue :: IOUArray Int Float -> Cue -> IO ()
printCue output (Cue start spanS gain pan play) = do
  segment 0 begin (min count (scoreFrames-begin))
  segment (scoreFrames-begin) 0 (max 0 (count-(scoreFrames-begin)))
  where
    rate = fromIntegral sampleRate
    begin = round (rate*start) `mod` scoreFrames
    count = round (rate*spanS)
    left = gain * sqrt (0.5*(1-pan))
    right = gain * sqrt (0.5*(1+pan))
    segment :: Int -> Int -> Int -> IO ()
    segment !age !frame !remaining = when (remaining > 0) $ do
      let !value = play (fromIntegral age/rate)
          offset = 2*frame
      oldLeft <- readArray output offset
      oldRight <- readArray output (offset+1)
      writeArray output offset (oldLeft + left*value)
      writeArray output (offset+1) (oldRight + right*value)
      segment (age+1) (frame+1) (remaining-1)

-- Four canopy and concourse paths feed a damped, orthogonal scattering
-- network. Warm it with the preceding five seconds of the circular score.
canopy :: IOUArray Int Float -> IO ()
canopy output = do
  delays <- newArray (0, 4*4096-1) 0 :: IO (IOUArray Int Float)
  let loop :: Int -> Float -> Float -> Float -> Float -> IO ()
      loop !i !prevA !prevB !prevC !prevD = when (i < scoreFrames) $ do
        let frame = if i < 0 then scoreFrames+i else i
            tap :: Int -> Int -> IO Float
            tap channel offset = readArray delays (channel*4096 + ((i-offset) .&. 4095))
            send :: Int -> Float -> IO ()
            send channel = writeArray delays (channel*4096 + (i .&. 4095))
            damp prev x = prev + 0.24*(x-prev)
            feedback = 0.417
        left <- readArray output (2*frame)
        right <- readArray output (2*frame+1)
        a <- damp prevA <$> tap 0 1559
        b <- damp prevB <$> tap 1 2221
        c <- damp prevC <$> tap 2 2927
        d <- damp prevD <$> tap 3 3757
        send 0 (left          + feedback*(a+b+c+d))
        send 1 (right         + feedback*(a-b+c-d))
        send 2 (0.53*(left+right) + feedback*(a+b-c-d))
        send 3 (0.66*(left-right) + feedback*(a-b-c+d))
        when (i >= 0) $ do
          writeArray output (2*frame) (left + 0.21*a + 0.18*c - 0.12*d)
          writeArray output (2*frame+1) (right + 0.22*b + 0.13*c + 0.15*d)
        loop (i+1) a b c d
  loop (-5*sampleRate) 0 0 0 0

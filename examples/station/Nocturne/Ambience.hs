{-# LANGUAGE BangPatterns #-}

module Nocturne.Ambience (ambience, rainAt, railAt, drops, wheelsets, announcement) where

import qualified Data.List as List
import GameIO.Audio.Score (StereoSample (..))
import Nocturne.Synthesis

ambience :: Int -> StereoSample
ambience frame = StereoSample (dropL + trainL) (dropR + trainR)
  where
    t = fromIntegral frame / fromIntegral sampleRate
    StereoSample dropL dropR = rainAt t
    StereoSample trainL trainR = railAt t

-- Three grain sizes find different surfaces. The distant splash is shared;
-- the fine spray from either side of the canopy is independent.
rainAt :: Float -> StereoSample
rainAt t = StereoSample (canopy + spray 53712) (canopy + spray 87234)
  where
    shelter = 1 - 0.29 * window 0.46 0.65 5.32 (t-8.98)
    canopy = (0.70 + 0.19*wave (t/8-0.10) + 0.11*wave (t/4+0.20)) *
      (0.023*grainLoop 6960 6433 t + 0.012*grainLoop 30912 11290 t)
    spray seed = shelter * (0.034*grainLoop 86352 seed t
                           + 0.024*grainLoop 317952 (seed+87321) t)

-- The two grains meeting at the loop boundary are neighbours in the same
-- periodic sequence, including for the finer, channel-specific spray.
grainLoop :: Int -> Int -> Float -> Float
grainLoop count seed t = a + (b-a)*fraction*fraction*(3-2*fraction)
  where
    phase = fromIntegral count * t / 24
    i = floor phase
    fraction = phase - fromIntegral i
    a = grain (seed + if i == count then 0 else i)
    b = grain (seed + if i+1 >= count then 0 else i+1)

-- The lights reach the centre first. Traction and wheel noise trail them
-- across the front and pass out on the left at 6.95 and 17.95 seconds.
railAt :: Float -> StereoSample
railAt t
  | t >= 3 && t < 7 = train 2261 (t-3)
  | t >= 14 && t < 18 = train 4538 (t-14)
  | otherwise = StereoSample 0 0
  where
    train seed u = StereoSample
      (pressure * (body*sqrt (0.5*(1-pan)) + echo))
      (pressure * (body*sqrt (0.5*(1+pan)) - 0.73*echo))
      where
        position = (1.91-u)*0.82
        distance = sqrt (0.13 + position*position)
        pan = 0.92 * position/distance
        pressure = window 0.45 0.88 4 u * (0.20 + 0.80*0.33/(0.20 + distance*distance))
        shudder = 0.85 + 0.13*wave (11.3*u) + 0.06*wave (22.61*u+0.23)
        motorPhase = (47.72 + 0.0019*seed)*u - 4.9*distance
        motor = 0.16*wave motorPhase + 0.077*wave (2.023*motorPhase+0.17)
                + 0.055*wave (3.011*motorPhase+0.08)
        road = 0.14*noise (237*u+seed) + 0.124*noise (1157*u+2.3*seed)
               + 0.092*noise (4928*u+5.7*seed)
        sheen = 0.032*window 0.61 1.07 3.58 (u-0.26) *
          (wave ((529+0.013*seed)*u - 23*distance) +
           0.43*wave (882*u - 35*distance+0.10))
        body = shudder*(motor + road) + sheen
        echo = 0.016*noise (2123*u+8.5*seed) + 0.007*wave (2*motorPhase+0.26)

-- Short paired impacts from actual wheelsets. The second wheel follows each
-- first with a more occluded impact and slightly different modes.
wheelsets :: [Cue]
wheelsets = concatMap pass [3, 14]
  where
    pass start = concatMap (bogie start)
      [ (0.68, 0.83, 0.35), (1.14, 0.66, 0.65), (1.68, 0.35, 0.94)
      , (1.99, -0.18, 1), (2.56, -0.63, 0.77), (3.01, -0.82, 0.54)
      , (3.54, -0.88, 0.33)
      ]
    bogie start (position, pan, weight) =
      [clack (start+position) (0.051*weight) pan (118+8*position)
      ,clack (start+position+0.078) (0.036*weight) (pan*0.95) (102+5*position)]
    clack start gain pan fundamental = Cue start 0.162 gain pan $ \t ->
      let p = fundamental*t + 0.09*(1-exp (-43*t))
          steel = wave p + 0.40*wave (2.163*p) + 0.25*wave (6.73*p+0.12)
          grit = 0.77*noise (5634*t+71*start)*exp (-31*t)
      in window 0.002 0.036 0.162 t * exp (-24*t) * (steel + grit)

drops :: [Cue]
drops = [water index | index <- [0..143]]
  where
    water index = Cue start spanS amp pan play
      where
        dice salt = grain (8191*index+salt)
        start = (fromIntegral index + 0.45 + 0.46*dice 7813)/6
        spanS = 0.059 + 0.025*dice 2689
        amp = 0.019 + 0.017*dice 10331
        pan = 0.88*dice 3817
        hz = 703 + 320*dice 6221
        play t = window 0.0012 0.015 spanS t * exp (-61*t) *
          (0.87*wave (hz*t + 0.82*(1-exp (-58*t))) +
           0.25*wave (2.74*hz*t) + 0.41*noise (16760*t+44*start))

-- Vowels formed by changing resonances of a rough pulse train. Rolls off
-- both ends of the spectrum like the small loudspeaker over the far track.
data Vowel = Open | Front | Round | Closed

announcement :: [Cue]
announcement =
  [ click 6.96 0.0088
  , syllable 7.08 0.32 0.032 151 Open Front
  , syllable 7.44 0.34 0.041 147 Front Round
  , syllable 7.86 0.24 0.031 139 Round Open
  , syllable 8.20 0.43 0.045 132 Closed Round
  , click 8.71 0.0063
  , click 18.14 0.0061
  , syllable 18.23 0.39 0.035 143 Round Open
  , syllable 18.68 0.21 0.029 137 Open Front
  , syllable 18.94 0.48 0.038 126 Front Closed
  ]
  where
    position = -0.52
    click start amp = Cue start 0.088 amp position $ \t ->
      window 0.003 0.017 0.088 t * exp (-46*t) * noise (3452*t+95*start)
    syllable start lengthS amp fundamental from to = Cue start lengthS amp position $ \t ->
      let u = t/lengthS
          pitch = fundamental*t + 0.31*wave (0.55*u) - 0.44*u*u
          shape = smooth 0.16 0.71 u
          mixHarmonic !total (n, a, b) =
            total + (a+(b-a)*shape)*wave (n*pitch + 0.11*n)
          vowels = List.foldl' mixHarmonic 0 harmonics
          static = 0.14 * (noise (7160*t+77*start) - noise (2100*t+137*start))
      in window 0.048 0.106 lengthS t * (vowels + static) * (0.92+0.08*wave (57*t))
      where
        harmonics = [(n, response from (n*fundamental), response to (n*fundamental))
                    | n <- [2..19]]
    response vowel freq = 0.57*resonance formant1 158 + 0.32*resonance formant2 252
                           + 0.10*resonance 2410 303
      where
        (formant1, formant2) = case vowel of
          Open -> (672, 1274)
          Front -> (432, 1892)
          Round -> (479, 953)
          Closed -> (311, 1188)
        resonance center width = 1 / (1 + distance*distance)
          where distance = (freq-center)/width

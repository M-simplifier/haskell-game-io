-- | Original 24-second score for Last Platform. Frequencies, instruments,
-- the station and its trains are all synthesized locally from this score.
module Nocturne (score, scoreAt, sampleRate, scoreFrames) where

import GameIO.Audio.Score (StereoSample (..))
import Nocturne.Ambience (ambience, announcement, drops, wheelsets)
import Nocturne.Synthesis

-- | Render a circular stereo field for GameIO.Audio.Score and capture.
scoreAt :: IO (Int -> StereoSample)
scoreAt = mixScore (melody ++ harmony ++ reflection ++ announcement)
                   (drops ++ wheelsets) ambience

-- | Interleaved samples of one traversal, left then right.
score :: IO [Float]
score = do
  at <- scoreAt
  let samples frame
        | frame == scoreFrames = []
        | StereoSample left right <- at frame = left : right : samples (frame+1)
  pure (samples 0)

-- The traveller's palm meets the glass at the full-reach cue in Actor.Blocking.
contactSecond :: Float
contactSecond = 10.55

-- The first four notes are an anacrusis, up a fourth, up a third, then a
-- step down. The third rises by a semitone when the reflection takes it up.
melody :: [Cue]
melody = map felt
  [ (0.34, 0.39, 69, 0.168), (0.78, 0.39, 74, 0.194)
  , (1.22, 0.89, 77, 0.213), (2.21, 0.59, 76, 0.166)
  , (3.06, 0.59, 74, 0.140), (3.77, 0.53, 69, 0.124)
  , (4.59, 1.09, 72, 0.122)
  , (6.16, 0.64, 69, 0.123), (7.00, 0.44, 70, 0.111)
  , (7.56, 0.98, 76, 0.138)
  , (contactSecond-0.88, 0.39, 69, 0.168), (contactSecond-0.44, 0.39, 74, 0.199)
  , (contactSecond, 0.89, 78, 0.222), (contactSecond+0.99, 0.59, 76, 0.176)
  , (12.24, 0.93, 73, 0.160), (13.39, 0.65, 71, 0.140)
  , (14.29, 0.77, 69, 0.120)
  , (15.54, 0.34, 67, 0.100), (15.97, 1.31, 74, 0.151)
  , (17.55, 0.41, 69, 0.116)
  , (18.18, 0.74, 74, 0.169), (19.04, 0.43, 72, 0.120)
  , (19.56, 1.05, 77, 0.176), (20.82, 0.55, 76, 0.145)
  , (21.46, 0.97, 73, 0.128), (22.63, 0.48, 69, 0.111)
  , (23.52, 0.96, 64, 0.095)
  ]
  where
    felt (start, hold, pitch, gain) = note Felt start hold pitch gain (-0.17)

-- Lower felt strings sit under a bowed trio. Longer notes enter separately
-- and lean through the bar line to keep the chords breathing under the piano.
harmony :: [Cue]
harmony = concat
  [ chord 0.03 38 45 (53, 57, 64)   -- Dm(add9)
  , chord 3.02 34 46 (57, 62, 64)   -- B-flat maj7(#11)
  , chord 6.03 43 50 (58, 62, 64)   -- Gm6/9
  , chord 9.16 42 45 (57, 61, 64)   -- Dmaj9/F-sharp
  , chord 12.07 43 50 (59, 66, 69)  -- Gmaj9
  , chord 15.01 39 46 (55, 57, 62)  -- E-flat maj7(#11)
  , chord 18.00 38 46 (53, 57, 65)  -- B-flat maj7/D
  , chord 21.02 33 45 (55, 58, 61)  -- A7(b9)
  , [note Bow (-0.47) 1.98 50 0.022 0.16]
  ]
  where
    chord start root fifth (lower, middle, upper) =
      [ note Bow start 2.48 root 0.073 (-0.07)
      , note Felt (start+0.16) 1.75 fifth 0.073 0.07
      , note Bow (start+0.21) 2.26 lower 0.033 (-0.49)
      , note Bow (start+0.32) 2.14 middle 0.028 0.24
      , note Bow (start+0.46) 2.04 upper 0.022 0.59
      , note Felt (start+1.79) 0.86 lower 0.034 (-0.31)
      ]

-- The right-hand reply is first only a few notes in the glass. At the
-- touch a breathy sustained voice joins it and carries the changed third.
reflection :: [Cue]
reflection =
  [ note Glass 1.32 0.79 81 0.031 0.62
  , note Glass 2.61 0.65 76 0.029 0.68
  , note Glass 4.69 0.86 77 0.036 0.63
  , note Air 5.76 1.15 65 0.029 0.45
  , note Glass 7.64 0.99 81 0.029 0.69
  , note Air 8.67 0.62 69 0.037 0.60
  , note Air 9.95 0.80 74 0.060 0.26
  , note Glass contactSecond 1.41 74 0.050 0.47
  , note Glass (contactSecond+0.037) 1.11 81 0.029 (-0.33)
  , note Air (contactSecond+0.03) 1.12 78 0.065 0.15
  , note Glass (contactSecond+0.06) 1.05 90 0.031 0.58
  , note Air 11.73 0.96 76 0.061 0.27
  , note Bow 11.81 1.79 54 0.029 (-0.36)
  , note Air 12.49 0.94 81 0.051 0.37
  , note Air 13.41 0.59 78 0.044 0.41
  , note Glass 13.72 0.83 83 0.032 0.63
  , note Glass 16.31 0.73 81 0.023 0.55
  , note Air 17.78 1.21 65 0.030 0.54
  , note Glass 19.63 0.76 84 0.035 0.68
  , note Air 20.06 1.07 69 0.027 0.40
  , note Glass 21.54 0.97 76 0.027 0.61
  , note Air 22.93 0.81 64 0.025 0.36
  ]

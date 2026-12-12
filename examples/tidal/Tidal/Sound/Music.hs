-- | Soundings. Eight bars at 96 beats per minute, with two crossings:
-- the rider touches the membrane on beat 16, the camera follows 550 ms later.
module Tidal.Sound.Music (music) where

import Tidal.Sound.Synthesis

music :: [Event]
music = cantus ++ bed ++ strings ++ percussion ++ strait ++ crossing ++ orrery

beat :: Double -> Double
beat x = x*0.625

-- The first five pitches are D G B A G. Reflecting the intervals gives
-- G# D# B C# D#. The same animal sings on both sides of the glass.
cantus :: [Event]
cantus = concat
  [ call 0.34 (-0.59) 1 motif
  , call 4.36 (-0.25) 0.72 [(0,0.51,50),(0.5,1.18,43),(1.67,0.44,47),(2.12,0.5,50),(2.6,1.3,52)]
  , call 9.6 0.72 0.49 [(0,1.18,47),(1.12,0.61,45),(1.72,1,40)]
  , sing 16.84 1 (invert motif)
  , sing 20.66 0.95 [(0,0.4,68),(0.36,0.9,75),(1.32,0.47,71),(1.79,0.55,68),(2.33,0.67,66),(3.01,0.38,68)]
  , call 21.36 (-0.62) 0.36 motif
  , sing 24 1.05 [(t,d,p+3) | (t,d,p) <- invert motif]
  , sing 27.62 0.98 [(0,0.51,73),(0.5,0.87,78),(1.31,0.6,76),(1.91,0.48,75),(2.36,1.1,71)]
  ]
  where
    motif = [(0,0.48,50),(0.4,1.1,43),(1.4,0.48,47),(1.86,0.44,45),(2.27,1.22,43)]
    invert = map (\(t,d,p) -> (t,d,118-p))
    call start pan gain line =
      [note Call (beat (start+t)) (beat d+0.085) p (0.071*gain) (pan+0.05*t) | (t,d,p) <- line]
    sing start gain line = concat
      [ [ note Cantor (at-0.026) (beat d+0.139) p (0.093*gain) 0.04
        , note Drop (at+0.006) 0.81 (p+12) (0.018*gain) (-0.33)
        , note Veil (at-0.03) (beat d+0.38) (p-12) (0.055*gain) 0.32
        , note Wire (at+beat 0.75) 0.82 p (0.014*gain) (-0.69)
        ]
      | (t,d,p) <- line, let at = beat (start+t) ]

bed :: [Event]
bed = concat
  [ chord 0 4.2 28 [47,55,62,66] 0.77
  , chord 4 4.1 36 [43,52,59,62] 0.83
  , chord 8 4.12 33 [52,55,59,62] 0.9
  , chord 12 2.3 35 [45,52,59,66] 0.82
  , chord 14 1.78 35 [45,51,60,66] 0.82
  , chord 16.78 3.36 28 [47,56,63,66,71] 1.1
  , chord 20 4.25 33 [52,56,59,63,73] 1.0
  , chord 24 4.04 38 [45,54,61,66,69] 1.08
  , chord 28 1.86 30 [49,52,57,61,68] 1.0
  , chord 29.67 2.3 35 [45,52,59,66] 0.81
  ]
  where
    chord start beats low notes gain =
      note Bass (beat start) (beat beats) low (0.102*gain) 0 :
      [note Veil (beat start + delay) (beat beats + 0.24) pitch (0.031*gain) pan
      | (pitch,(delay,pan)) <- zip notes [(0.03,-0.56),(0,0.6),(0.01,-0.16),(0.024,0.82),(0.07,-0.76)]]

-- A pair of plucked strings across the player. Their cross-rhythm runs
-- through the downbeat where the camera swings back to the sea.
strings :: [Event]
strings = concat
  [ harp 0.04 0.52 [(0,71),(0.75,78),(1.5,79),(2.76,74),(3.27,71),(3.75,66)]
  , harp 4.02 0.59 [(0,64),(0.46,71),(0.81,74),(1.5,78),(2,76),(2.75,71),(3.5,67)]
  , harp 8.02 0.73 [(0,57),(0.74,64),(1.5,71),(2.5,74),(3,76),(3.76,79)]
  , harp 12.02 0.81 [(0,66),(0.48,71),(0.76,76),(1.5,78),(2,75),(2.33,78),(2.67,81),(3,84)]
  , harp 16.91 0.81 [(0,52),(0.58,59),(1.08,66),(1.57,68),(2.1,75),(2.34,80),(2.58,83)]
  , harp 20.02 0.9 [(0,57),(0.5,64),(0.76,71),(1.5,75),(2.24,76),(2.75,71),(3.5,64)]
  , harp 24 0.89 [(0,62),(0.5,69),(0.75,73),(1.51,78),(2,81),(2.75,73),(3.5,69)]
  , harp 28 0.85 [(0,54),(0.52,61),(0.77,69),(1.48,73),(2.02,71),(2.51,66),(3,64)]
  ]
  where
    harp start gain line = concat
      [ [ note Wire at 0.97 pitch (gain*amp) pan
        , note Drop (at+beat 0.75) 0.91 (pitch+12) (gain*amp*0.23) (-pan)
        ]
      | ((t,pitch),(amp,pan)) <- zip line (cycle [(0.062,-0.48),(0.036,0.5),(0.049,-0.27),(0.043,0.64)])
      , let at = beat (start+t) ]

percussion :: [Event]
percussion =
  [ note Skin (beat t) 0.67 pitch gain pan
  | (t,pitch,gain,pan) <-
      [ (4,36,0.067,0),(6.75,47,0.035,0.26),(7.51,43,0.058,-0.4)
      , (8,33,0.125,0),(11,40,0.06,-0.42),(12,35,0.09,0),(13.5,42,0.054,0.34)
      , (14,47,0.057,-0.49),(14.76,51,0.04,0.46),(15,47,0.045,-0.26)
      , (16.85,40,0.12,0),(18.47,47,0.061,0.42),(19.5,44,0.049,-0.23)
      , (20,33,0.103,0),(21.51,45,0.061,0.56),(22.75,47,0.048,-0.52),(23.51,49,0.056,0.32)
      , (24,38,0.13,0),(25.5,45,0.065,0.35),(26,38,0.073,0),(26.76,45,0.055,-0.36)
      , (27.5,49,0.053,0.3),(28,42,0.102,0),(29.5,47,0.078,-0.27),(30,35,0.12,0)
      ] ]

strait :: [Event]
strait =
  [ Event 0 9.94 0.033 (-0.72) (surf 0.2)
  , Event 0 9.96 0.032 0.72 (surf 0.55)
  , Event 0.36 2.7 0.059 (-0.69) (bellow 0)
  , Event 0.39 2.7 0.026 0.44 (bellow 0.24)
  , Event 2.26 2.2 0.019 0.78 (answer 0)
  , Event 2.71 2.2 0.013 0.59 (answer 0.15)
  , Event 3.25 3.8 0.077 (-0.31) (flank 0)
  , Event 3.39 3.8 0.09 0.68 (flank 64)
  , Event 4.94 2.21 0.137 0.1 $ \t ->
      window 0.045 0.71 2.21 t * exp (-1.81*t) *
        (wave (35*t-2.1*exp (-7*t)) + 0.46*wave (70*t-3*exp (-6*t)))
  ]
  where
    bellow seed t =
      let p = 112*t - 1.61*t*t + 11.2*wave (0.34*t+0.68) + 0.12*wave (4.1*t)
          breath = 0.85 + 0.15*noise (6*t+seed)
      in window 0.98 1.72 2.7 t * breath *
        (wave p + 0.7*wave (2*p+seed) + 0.31*wave (3.02*p)
          + 0.16*wave (5.01*p) + 0.15*noise (840*t+100*seed))
    answer seed t =
      let p = (312+62*seed)*t - 17*wave (0.53*t) + 0.26*wave (4.9*t)
      in window 0.69 1.51 2.2 t * (wave p + 0.39*wave (2*p + seed))
    surf offset t =
      let u = t+offset
          tide = 0.69 + 0.21*wave (0.31*u) + 0.15*wave (0.5*u)
      in window 0.04 0.52 9.94 t * tide *
         (noise (190*u) + 0.53*noise (1143*u) + 0.21*noise (8138*u))
    flank offset t =
      let s = t-1.67
          crest = 1/(1 + 11*s*s)
          phase = 81*t - 8*sqrt (0.031+s*s)
      in window 1.54 2.13 3.8 t *
          (0.54*wave phase + 0.23*wave (2*phase+0.2*noise (32*t)) +
           0.57*noise (144*t+offset) + crest*(0.77*noise (790*t+offset) + 0.33*noise (4116*t+offset)))

crossing :: [Event]
crossing =
  [ Event 7.47 2.53 0.058 (-0.5) (draw 0)
  , Event 7.47 2.53 0.052 0.58 (draw 0.27)
  , Event 9.84 0.52 0.092 (-0.67) (film 0)
  , Event 9.87 0.52 0.092 0.62 (film 0.19)
  , Event 9.973 1.47 0.205 0 $ \t ->
      window 0.058 0.72 1.47 t * exp (-2.2*t) *
        (wave (30*t-2.94*exp (-15*t)) + 0.59*wave (60*t-4.21*exp (-13*t)))
  , note Drop 10.014 0.81 71 0.032 (-0.34)
  , note Drop 10.057 0.79 78 0.016 0.45
  , Event 10.16 1.7 0.063 (-0.31) (burst 0)
  , Event 10.17 1.7 0.062 0.45 (burst 0.33)
  ] ++
  [ note Drop (10.55+offset) 1.52 pitch (0.051-0.034*offset) pan
  | (offset,pitch,pan) <- [(0,83,-0.5),(0.03,87,0.58),(0.09,90,0.2),(0.2,95,-0.84),(0.34,99,0.79)] ]
  where
    film seed t =
      let p = 270*t - 104*t*t + 0.48*noise (33*t+seed)
      in window 0.15 0.37 0.52 t *
         (0.39*wave p + noise (753*t+100*seed) + 0.53*noise (3731*t+seed))
    draw seed t =
      let x = t / 2.53
          p = (57 + 3*seed)*t + 29*t*t + 41*x*x*x*x
      in window 2.48 0.16 2.53 t *
        (wave p + 0.5*wave (p*1.498) + x*x*(0.64*noise (seed*170+1340*t) + 0.27*wave (4.02*p)))
    burst seed t = window 0.39 1.31 1.7 t *
      (noise (1433*t+67*seed) + 0.49*noise (7120*t+seed) + 0.34*wave (192*t+18*t*t+seed))

-- Two arcs brush past opposite ears. Each tooth excites the same ring.
orrery :: [Event]
orrery =
  [ Event 11.38 2.8 0.052 0.81 (rim 0)
  , Event 13.24 2.8 0.047 (-0.76) (rim 0.17)
  ]
  where
    rim seed t =
      let s = t-1.42
          angle = 7.6*t + 1.6*wave (0.21*s)
          bite = max 0 (wave angle)
          p = 94*t - 13*sqrt (0.12+s*s)
          rattle = noise (947*t + 130*seed) + 0.63*noise (5123*t + 100*seed)
      in window 1.42 1.38 2.8 t *
        (0.64*wave p + 0.26*wave (3.98*p+seed) + bite*bite*bite*rattle)

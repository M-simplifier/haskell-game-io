-- | Brass, ironwork and the far bank of the river.
module Platform.Station
  ( Station, build, station, riverbank, platform, glass, clockCentre
  ) where

import Control.Monad.Trans.Cont (ContT)
import GameIO.Animation qualified as A
import GameIO.Graphics
import Platform.Lettering (crest, inscription, numeral)
import Platform.Stage

data Station = Station Mesh Mesh Mesh Mesh Mesh Mesh Mesh

build :: Renderer -> ContT a IO Station
build r = Station
  <$> upload r (place railPoint (rails ++ canopies ++ opposing ++ cables) ++ skyline)
  <*> upload r (shift clockCentre dial ++ partition)
  <*> upload r (pointer 0.245 0.038 0.048)
  <*> upload r (pointer 0.358 0.026 0.063)
  <*> upload r (pointer 0.398 0.009 0.08)
  <*> upload r (numberPlate (tint 0.56 gold) "12")
  <*> upload r (numberPlate (tint 0.71 teal) "13")
  where
    numberPlate c number =
      box midnight (Vec3 0 0 (-0.012)) (Vec3 0.365 0.24 0.02)
      ++ inscription c 0.177 number

station :: Station -> View -> Enamel -> [WorldDraw]
station set@(Station _ clockwork hour minute sweep twelve thirteen) v m =
  [ riverbank set v m
  , rigid v m clockwork (Vec3 1 0 0) up (Vec3 0 0 1) (Vec3 0 0 0)
  , hand hour (reading/12)
  , hand minute reading
  , hand sweep (2.54 + 2*tau*t/24)
  , flippingNumber
  ]
  where
    t = seconds v
    turn = smooth 4.57 5.08 t - smooth 15.61 16.12 t
    angle = pi*(turn - if turn < 0.5 then 0 else 1)
    flippingNumber = rigid v m (if turn < 0.5 then twelve else thirteen) sideways
      (mul (cos angle) up `sub` mul (sin angle) along)
      (mul (-sin angle) up `sub` mul (cos angle) along)
      (railPoint (Vec3 4.18 1.484 1.34))
    hand mesh a = rigid v m mesh (Vec3 (cos a) (-sin a) 0)
                           (Vec3 (sin a) (cos a) 0) (Vec3 0 0 1) clockCentre
    reading = tau * (10.153 + realToFrac (A.sample (realToFrac t) hours))

riverbank :: Station -> View -> Enamel -> WorldDraw
riverbank (Station scenery _ _ _ _ _ _) v m =
  rigid v m scenery (Vec3 1 0 0) up (Vec3 0 0 1) (Vec3 0 0 0)

-- The minute hand goes six revolutions per passage. The hour hand regains
-- its original position after the second train. No reset is visible.
hours :: A.Anim Double
hours = (+) <$> A.delay 3.67 skip <*> A.delay 14.67 skip
  where
    skip = A.tween 3.05 (A.easing (A.applyEasing A.spring . A.applyEasing A.smoothstep))
           A.lerp 0 6

clockCentre :: Vec3
clockCentre = Vec3 2.06 2.06 (-2.32)

dial :: Shape
dial = concat
  [ rim midnight (0.543,-0.18) (0.543,-0.031)
  , rim iron (0.543,-0.031) (0.532,0.016)
  , rim bronze (0.542,-0.014) (0.534,0.003)
  , rim (tint 0.41 gold) (0.535,0.006) (0.531,0.011)
  , rim iron (0.532,0.016) (0.506,0.049)
  , rim midnight (0.507,0.049) (0.477,0.055)
  , rim (tint 0.44 gold) (0.507,0.051) (0.501,0.055)
  , rim bronze (0.483,0.058) (0.461,0.052)
  , rim (tint 0.6 gold) (0.474,0.058) (0.463,0.051)
  , rim iron (0.462,0.051) (0.45,0.008)
  , rim (Color 1 1 1 (-2)) (0.451,0) (0.001,0)
  , rim bronze (0.429,0.006) (0.425,0.006)
  , rim bronze (0.383,0.006) (0.378,0.006)
  , rim bronze (0.278,0.006) (0.274,0.006)
  , rim (tint 1.37 bronze) (0.262,0.006) (0.259,0.006)
  , ring 40 midnight (0,0.104) (0.044,0.104)
  , ring 40 bronze (0.008,0.109) (0.031,0.109)
  , ring 40 gold (0,0.111) (0.015,0.111)
  , concatMap tick [0..59]
  , concat [place (rotate (i*tau/12)) (shift (Vec3 0 0 0.016) (numeral ink nums))
           | (i,nums) <- zip [0..] ["XII","I","II","III","IIII","V","VI","VII","VIII","IX","X","XI"]]
  , shift (Vec3 0 0.156 0.015) (crest bronze 0.194)
  , shift (Vec3 0 (-0.164) 0.013) (inscription bronze 0.038 "AURORA")
  , concat [box iron (Vec3 (s*0.18) 0.87 (-0.08)) (Vec3 0.046 0.78 0.074)
         ++ box bronze (Vec3 (s*0.18) 0.562 (-0.08)) (Vec3 0.09 0.023 0.107)
         ++ box bronze (Vec3 (s*0.18) 0.582 (-0.08)) (Vec3 0.072 0.012 0.091)
           | s <- [-1,1]]
  , box midnight (Vec3 0 0.645 (-0.07)) (Vec3 0.43 0.077 0.098)
  , box bronze (Vec3 0 0.61 (-0.012)) (Vec3 0.43 0.008 0.022)
  ]
  where
    rim = ring 128
    ink = colour 0.089 0.052 0.038
    rotate a (Vec3 x y z) = Vec3 (x*cos a + y*sin a) (y*cos a - x*sin a) z
    tick :: Int -> Shape
    tick i = place (rotate (fromIntegral i*tau/60)) $
      let important = i `mod` 5 == 0
          mark size inset = panel ink (Vec3 0 inset 0.012) (Vec3 size 0 0) (Vec3 0 (if important then 0.044 else 0.027) 0)
      in if important then mark 0.017 0.404 ++ shift (Vec3 0 0.493 0.069) (ring 12 bronze (0,0) (0.007,0))
                      else mark 0.006 0.406

pointer :: Float -> Float -> Float -> Shape
pointer len width z
  | width < 0.01 =
      bar (bulb 0.76 0.12 0.04) width (p 0 (-0.117)) (p 0 len)
      ++ shift (p 0 (-0.092)) (ring 18 bronze (0.016,0) (0.024,0))
  | otherwise = concat
      [ quad ink (p (-w) (-0.066)) (p w (-0.066)) (p w (0.6*len)) (p (-w) (0.6*len))
      , quad ink (p 0 (0.53*len)) (p (1.45*w) (0.66*len)) (p 0 (len+0.027)) (p (-1.45*w) (0.66*len))
      , shift (p 0 (0.655*len)) (ring 4 (tint 0.43 gold) (0,0.005) (0.77*w,0.005))
      , shift (p 0 (-0.066)) (ring 24 ink (0,0.002) (1.35*w,0.002))
      ]
  where
    p x y = Vec3 x y z
    w = width/2
    ink = colour 0.028 0.012 0.019

-- Barely visible studs at the bevel leave the centre clear for both hands.
partition :: Shape
partition = concat
  [ bar iron 0.009 (p a 0) (p a 3.56)
  , bar (tint 0.47 teal) 0.003 (p (a+0.008) 0) (p (a+0.008) 3.56)
  , bar iron 0.054 (p a 0.024) (p b 0.024)
  , bar (tint 0.6 teal) 0.004 (p a 0.061) (p b 0.061)
  , bar bronze 0.015 (p a 2.32) (p b 2.32)
  , concat [box bronze (p a y) (Vec3 0.054 0.031 0.081) | y <- [0.18,0.21,1.92,1.95]]
  ]
  where
    a = glassEnd
    b = 2.72
    p z y = Vec3 (z*glassSlope) y z

glass :: Shape
glass = quad iron (p glassEnd 0.05) (p 2.72 0.05) (p 2.72 3.76) (p glassEnd 3.76)
  where p z y = Vec3 (z*glassSlope) y z

platform :: Shape
platform = place railPoint (quad iron (p (-12) (-1.72)) (p 90 (-1.72)) (p 90 12) (p (-12) 12))
  where p x z = Vec3 x 0 z

rails :: Shape
rails = concat
  [ box midnight (Vec3 35 (-1.21) (-4.38)) (Vec3 110 0.33 6.7)
  , box iron (Vec3 35 (-0.27) (-1.59)) (Vec3 110 0.53 0.25)
  , box iron (Vec3 35 (-0.3) (-5.84)) (Vec3 110 0.53 1.24)
  , concat [box iron (Vec3 35 (-0.86) z) (Vec3 110 0.17 0.1)
          ++ box blue (Vec3 35 (-0.757) z) (Vec3 110 0.037 0.133)
          ++ box (tint 0.45 teal) (Vec3 35 (-0.735) (z+0.044)) (Vec3 110 0.008 0.024)
           | z <- [-4.24,-2.8]]
  , concat [box (tint (0.63+salt i*0.9) midnight) (Vec3 (fromIntegral i * 0.67) (-1) (-3.52))
                (Vec3 0.22 0.14 2.36) | i <- [-6..92]]
  , concat [box gold (Vec3 x (-0.16) (-5.192)) (Vec3 0.35 0.038 0.07)
           | x <- [0,2..70]]
  ]

opposing :: Shape
opposing = concat
  [ box midnight (Vec3 32 (-0.35) (-7.6)) (Vec3 105 0.69 4.62)
  , box (tint 0.77 blue) (Vec3 32 0.013 (-5.45)) (Vec3 105 0.03 0.195)
  , box (tint 0.6 gold) (Vec3 32 0.036 (-5.342)) (Vec3 105 0.019 0.036)
  , concat [bay i | i <- [-1..14]]
  , signboard
  ]
  where
    bay i = shift (Vec3 (5.6*fromIntegral i) 0 (-6.61)) $ concat
      [ box midnight (Vec3 0 1.85 0) (Vec3 0.224 3.7 0.22)
      , concat [arch s | s <- [-1,1]]
      , box blue (Vec3 (-0.1) 1.85 0.116) (Vec3 0.017 3.7 0.012)
      , box iron (Vec3 0 0.28 0) (Vec3 0.43 0.56 0.41)
      , box bronze (Vec3 0 0.58 0) (Vec3 0.484 0.041 0.477)
      , box iron (Vec3 0 3.28 0) (Vec3 0.62 0.29 0.48)
      , concat [bar iron 0.087 (Vec3 0 2.31 0) (Vec3 (1.72*s) 3.58 0)
              ++ bar bronze 0.028 (Vec3 0 2.65 0) (Vec3 (1.4*s) 3.58 0)
               | s <- [-1,1]]
      , box midnight (Vec3 2.8 3.65 0) (Vec3 5.6 0.23 2.9)
      , box blue (Vec3 2.8 3.62 1.47) (Vec3 5.6 0.08 0.07)
      , box (tint 0.51 teal) (Vec3 2.8 3.53 1.42) (Vec3 5.6 0.022 0.07)
      , box (tint (0.7+salt i) gold) (Vec3 2.8 3.46 0.81) (Vec3 3.84 0.052 0.16)
      , concat [box iron (Vec3 k 3.452 0.81) (Vec3 0.063 0.09 0.26) | k <- [1.5,3.25,4.46]]
      , box bronze (Vec3 2.8 3.603 1.52) (Vec3 5.6 0.039 0.046)
      , box iron (Vec3 2.8 0.62 (-2.31)) (Vec3 5.6 0.075 0.06)
      , concat [box midnight (Vec3 x 0.448 (-2.28)) (Vec3 0.025 0.894 0.03)
              | x <- [0,0.26..5.6]]
      , if even i
        then box bronze (Vec3 2.7 0.47 (-0.53)) (Vec3 2.81 0.083 0.44)
          ++ box iron (Vec3 2.7 0.74 (-0.74)) (Vec3 2.81 0.32 0.051)
          ++ concat [box midnight (Vec3 x 0.239 (-0.53)) (Vec3 0.12 0.46 0.31) | x <- [1.7,3.7]]
        else box midnight (Vec3 2.7 1.4 (-1.61)) (Vec3 1.2 2.3 0.17)
          ++ box (tint 0.54 teal) (Vec3 2.7 1.48 (-1.52)) (Vec3 1.04 1.85 0.04)
      ]

    arch s = concat [frame i | i <- [0::Int ..8]]
      where
        point i z =
          let a = fromIntegral i*pi/18
          in Vec3 (s*(0.11+2.49*(1-cos a))) (1.957+1.43*sin a) z
        frame i = bar midnight 0.077 (point i 0.148) (point (i+1) 0.148)
               ++ bar bronze 0.021 (point i 0.198) (point (i+1) 0.198)
               ++ if even i then bar iron 0.044 (point i 0.147) (Vec3 0 3.48 0.147) else []

-- A glass-enamel number plate on two hangers. Enough clearance over the
-- platform, but low enough to read under the luminous roof.
signboard :: Shape
signboard = shift (Vec3 2.52 2.416 (-5.773)) $ concat
  [ box midnight (Vec3 0 0 0) (Vec3 2.24 0.821 0.087)
  , concat [box bronze (Vec3 0 s 0.049) (Vec3 2.203 0.041 0.042)
         ++ box (tint 0.32 gold) (Vec3 (-0.694) s 0.078) (Vec3 0.743 0.022 0.026)
           | s <- [-0.371,0.371]]
  , concat [box midnight (Vec3 s 0.75 0) (Vec3 0.038 0.857 0.046) | s <- [-0.96,0.96]]
  , box (tint 0.63 bronze) (Vec3 (-0.27) 0 0.051) (Vec3 0.024 0.696 0.02)
  , shift (Vec3 (-0.673) 0 0.061) (inscription (tint 0.58 gold) 0.447 "12")
  , shift (Vec3 0.398 0.034 0.061) (inscription (tint 0.697 teal) 0.205 "AURORA")
  , box (tint 0.5 teal) (Vec3 0.393 (-0.231) 0.056) (Vec3 1.089 0.025 0.019)
  ]

canopies :: Shape
canopies = concat
  [ box midnight (Vec3 39 3.38 1.21) (Vec3 102 0.3 4.91)
  , box iron (Vec3 39 3.23 (-1.21)) (Vec3 102 0.34 0.24)
  , box bronze (Vec3 39 3.054 (-1.17)) (Vec3 102 0.035 0.29)
  , box (tint 0.6 gold) (Vec3 39 3.04 (-1.12)) (Vec3 102 0.015 0.1)
  , concat [support (4.6+5.1*i) | i <- [0..13]]
  , concat [box iron (Vec3 29 3.115 z) (Vec3 72 0.079 0.154) | z <- [0,0.45..3.4]]
  ]
  where
    support x = shift (Vec3 x 0 1.34) $ concat
      [ box midnight (Vec3 0 1.53 0) (Vec3 0.345 3.06 0.36)
      , box iron (Vec3 0 0.29 0) (Vec3 0.49 0.58 0.494)
      , concat [box (tint 0.89 bronze) (Vec3 (-0.181) 1.59 s) (Vec3 0.036 2.11 0.038)
             ++ box (tint 0.14 gold) (Vec3 (-0.193) 1.59 s) (Vec3 0.027 2.11 0.012)
             ++ box (tint 0.8 blue) (Vec3 (-0.246) 0.287 (s*1.19)) (Vec3 0.022 0.455 0.022)
               | s <- [-0.143,0.143]]
      , box midnight (Vec3 (-0.213) 1.338 0) (Vec3 0.104 0.834 0.421)
      , box bronze (Vec3 (-0.265) 1.338 0) (Vec3 0.023 0.753 0.385)
      , box midnight (Vec3 (-0.282) 1.338 0) (Vec3 0.021 0.731 0.362)
      , concat [bar bronze 0.012 (Vec3 (-0.287) 1.484 z) (Vec3 (-0.42) 1.484 z) | z <- [-0.18,0.18]]
      , shift (Vec3 (-0.3) 1.211 0) $ place (\(Vec3 x1 y z) -> Vec3 (-z) y x1) $
            crest (tint 0.2 gold) 0.262
      , concat [box bronze (Vec3 0 y 0) (Vec3 0.53 0.037 0.535) | y <- [0.065,0.54,0.592,2.52,2.59,2.98]]
      , concat [box blue (Vec3 0 1.82 (s*0.18)) (Vec3 0.381 2.35 0.055)
              ++ bar iron 0.11 (Vec3 0 2.3 0) (Vec3 0 3.18 (s*1.77)) | s <- [-1,1]]
      , box iron (Vec3 0 3.12 0) (Vec3 0.3 0.19 4.78)
      , box midnight (Vec3 2.55 3.15 (-2.03)) (Vec3 3.68 0.115 0.25)
      , box gold (Vec3 2.55 3.08 (-2.03)) (Vec3 3.46 0.043 0.19)
      , bar bronze 0.03 (Vec3 0 3.14 (-1.83)) (Vec3 0 2.42 (-1.83))
      , box iron (Vec3 0 2.45 (-1.83)) (Vec3 0.28 0.1 0.28)
      , shift (Vec3 0 2.32 (-1.83)) lantern
      ]

lantern :: Shape
lantern = concat
  [ box gold (Vec3 0 0 0) (Vec3 0.164 0.223 0.164)
  , box iron (Vec3 0 (-0.118) 0) (Vec3 0.219 0.027 0.219)
  , box bronze (Vec3 0 (-0.14) 0) (Vec3 0.148 0.028 0.148)
  , box (tint 0.61 gold) (Vec3 0 (-0.168) 0) (Vec3 0.046 0.045 0.046)
  , concat [bar iron 0.017 (Vec3 x (-0.114) z) (Vec3 (1.2*x) 0.13 (1.2*z))
           | x <- [-0.087,0.087], z <- [-0.087,0.087]]
  , box bronze (Vec3 0 0.021 0) (Vec3 0.222 0.011 0.22)
  ]

cables :: Shape
cables = concat
  [ concat [bar midnight 0.021 (Vec3 (-8) y z) (Vec3 95 y z) | z <- [-4.2,-3.52,-3.1], y <- [4.21,4.59]]
  , concat [portal x ++ hangingWire x | x <- [-9,2..82]]
  , concat [bar midnight 0.016 (Vec3 (-3) 3.28 z) (Vec3 81 3.28 z) | z <- [-1.55,-1.65,-1.81]]
  ]
  where
    hangingWire x = concat
      [ let p t = Vec3 (x+11*t) (4.88-2.41*t*(1-t)) z
        in bar midnight 0.019 (p a) (p b) ++
           if even i then bar midnight 0.012 (p a) (Vec3 (x+11*a) 4.21 z) else []
      | z <- [-4.2,-3.1], i <- [0::Int ..13]
      , let a = fromIntegral i/14
            b = fromIntegral (i+1)/14]
    portal x = concat
      [ box midnight (Vec3 x 2.65 (-5.81)) (Vec3 0.129 5.3 0.161)
      , concat [bar midnight 0.058 (Vec3 x y (-5.81)) (Vec3 x y 0) | y <- [4.67,5.09]]
      , concat [bar midnight 0.029 (Vec3 x 4.67 z) (Vec3 x 5.09 (z+0.61))
              ++ bar midnight 0.029 (Vec3 x 5.09 (z+0.61)) (Vec3 x 4.67 (z+1.22))
               | z <- [-5.81,-4.59..(-1.1)]]
      , bar midnight 0.072 (Vec3 x 3.46 (-5.81)) (Vec3 x 4.67 (-3.52))
      , concat [bar midnight 0.042 (Vec3 x 4.2 z) (Vec3 x 4.67 z) | z <- [-4.2,-3.52,-3.1]]
      ]

skyline :: Shape
skyline = concat [tower i | i <- [0..54]]
  where
    tower i = shift (Vec3 x 0 z) $ concat
      [ box (tint (0.3+salt i) midnight) (Vec3 0 (h/2-2) 0) (Vec3 w (h+4) 3.8)
      , box midnight (Vec3 0 (h+0.24) 0) (Vec3 (w*0.68) 0.57 2.7)
      , concat [box midnight (Vec3 x1 (h+0.49) 0.97) (Vec3 0.121 (1+salt i*1.7) 0.12) | x1 <- [-0.41,0.14]]
      , if even i then bar iron 0.064 (Vec3 0 h 0) (Vec3 0 (h+1.93) 0)
           ++ box (bulb 2.1 0.08 0.022) (Vec3 0 (h+1.96) 0) (Vec3 0.15 0.15 0.16) else []
      , concat [panel (tint (0.12+salt (k+17)) lamp) (Vec3 (w*(col-1.5)/4.8) (0.16+row*0.947) 1.92)
                         (Vec3 (w*0.124) 0 0) (Vec3 0 0.414 0)
               | row <- [-2..h-1], col <- [0..3]
               , let k = i*97 + round row * 7 + round col + 125
                     lamp = if salt (k+14) < 0.2 then gold else teal
               , salt k > 0.44]
      ]
      where
        x = fromIntegral (i `mod` 18) * 3.88 - 38 + salt (i*31) * 3
        z = -23 - fromIntegral (i `div` 18) * 12 - salt (i*7) * 6
        w = 2.3 + 4.42*salt (i+10)
        h = 2.24 + 4.8*salt (i+6) + 3.7*fromIntegral (i `div` 18)

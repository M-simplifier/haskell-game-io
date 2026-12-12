-- | The express. Four short coaches built around a rounded shoulder;
-- seats and loops stand in front of the light on the opposite wall.
module Platform.Train (Express, assemble, pass) where

import Control.Monad.Trans.Cont (ContT)
import GameIO.Graphics
import Platform.Lettering (crest, inscription)
import Platform.Stage

data Express = Express Mesh Mesh Mesh Mesh

assemble :: Renderer -> ContT a IO Express
assemble r = Express <$> upload r body <*> upload r (cab "12") <*> upload r (cab "13") <*> upload r tailLamps

pass :: Express -> View -> Enamel -> [WorldDraw]
pass (Express coach ordinary midnightRun tailLights) v m
  | pos > 76 || pos < (-63) = []
  | otherwise = placeCar headlamps pos : placeCar tailLights (pos+57.3)
              : [placeCar coach (pos+x) | x <- [0,14.4,28.8,43.2]]
  where
    pos = nose v
    headlamps = if seconds v < 11 then ordinary else midnightRun
    placeCar = roll v m

body :: Shape
body = concat
  [ box midnight (Vec3 7.06 0.68 0) (Vec3 14.1 2.05 2.55)
  , box iron (Vec3 7.06 1.36 0) (Vec3 14.1 2.39 2.58)
  , box iron (Vec3 7.2 1.26 0) (Vec3 14.4 2.22 2.2)
  , concat [box iron (Vec3 7.06 y 1.333) (Vec3 14.08 0.026 0.078)
           ++ box (tint 0.21 teal) (Vec3 7.06 (y+0.017) 1.358) (Vec3 14.08 0.007 0.03)
           | y <- [0.11,0.17,0.23,0.289]]
  , concat [box midnight (Vec3 x 0.45 1.35) (Vec3 0.014 0.363 0.01)
          ++ box bronze (Vec3 x 0.546 1.36) (Vec3 0.027 0.025 0.016)
           | x <- [1.92,3.21..13.7]]
  , box midnight (Vec3 7.06 0.03 1.294) (Vec3 14.08 0.43 0.098)
  , box blue (Vec3 7.06 0.487 1.298) (Vec3 14.08 0.552 0.081)
  , box (tint 0.81 bronze) (Vec3 7.06 0.633 1.344) (Vec3 14.08 0.155 0.023)
  , box (tint 0.57 gold) (Vec3 7.06 0.726 1.344) (Vec3 14.08 0.017 0.023)
  , box midnight (Vec3 7.06 2.254 1.32) (Vec3 14.08 0.328 0.049)
  , box (tint 0.48 gold) (Vec3 7.06 2.273 1.346) (Vec3 14.08 0.031 0.01)
  , concat [sheet i | i <- [0..11]]
  , concat [box iron (Vec3 x 2.865 0) (Vec3 2.64 0.21 1.27) | x <- [2.94,11.27]]
  , shift (Vec3 6.43 0.432 1.362) (crest (tint 0.43 gold) 0.74)
  , shift (Vec3 7.38 0.435 1.362) (inscription (tint 0.42 gold) 0.114 "AURORA")
  , concat [box iron (Vec3 x 2.29 1.38) (Vec3 1.43 0.251 0.075)
         ++ shift (Vec3 x 2.29 1.42) (inscription (tint 0.61 gold) 0.119 "AURORA")
           | x <- [3.1,10.91]]
  , concat [window i | i <- [0..7]]
  , concat [door x | x <- [1.18,12.92]]
  , concat [box midnight (Vec3 x (-0.343) 0) (Vec3 2.1 0.46 2.31) | x <- [1.9,12.4]]
  ]
  where
    sheet :: Int -> Shape
    sheet i =
      let v x j = let a = fromIntegral j*pi/12
                  in Vec3 x (2.42+0.379*sin a) (1.345*cos a)
      in quad blue (v 0 i) (v 14.1 i) (v 14.1 (i+1)) (v 0 (i+1))

window :: Int -> Shape
window i = shift (Vec3 (2.548 + fromIntegral i*1.286) 0 1.294) $ concat
  [ box midnight (Vec3 0 1.436 0.023) (Vec3 1.28 1.34 0.045)
  , pane (Color (0.8+salt i*0.31) 0.7 0.3 (-3)) 1.43 0.056 1.15 1.145
  , pane (tint 0.87 gold) 1.934 0.061 1.148 0.064
  , pane (tint 0.47 gold) 1.755 0.061 1.145 0.026
  , pane (tint 1.28 bronze) 1.655 0.064 1.172 0.028
  , pane (tint 0.43 gold) 1.611 0.064 1.172 0.009
  , pane (tint 0.33 gold) 1.094 0.071 1.143 0.026
  , pane (tint 0.27 bronze) 0.961 0.065 1.081 0.154
  , concat [box bronze (Vec3 k 1.82 0.068) (Vec3 0.023 0.235 0.009)
          ++ shift (Vec3 k 1.66 0.083) (ring 12 bronze (0.053,0) (0.067,0))
           | k <- [-0.29,0.26]]
  , pane (tint 0.34 gold) 0.844 0.072 1.19 0.014
  , box iron (Vec3 0.583 1.422 0.072) (Vec3 0.043 1.367 0.042)
  , if salt i < 0.27 then [] else commuter i
  ]
  where
    pane c y z w h = panel c (Vec3 0 y z) (Vec3 w 0 0) (Vec3 0 h 0)

commuter :: Int -> Shape
commuter i = shift (Vec3 (0.76*salt (i+8)-0.38) height 0.092) $ concat
  [ place (\(Vec3 x y z) -> Vec3 (x*0.91) (y*1.19) z) (ring 19 ink (0,0) (0.108,0))
  , box ink (Vec3 0 (-0.118) 0) (Vec3 0.12 0.11 0.02)
  , quad ink (p (-0.165) (-0.198)) (p (-0.082) (-0.129)) (p 0.082 (-0.129)) (p 0.168 (-0.198))
  , quad ink (p (-0.165) (-0.198)) (p 0.168 (-0.198)) (p 0.211 (0.889-height)) (p (-0.204) (0.889-height))
  , if even i then [] else quad ink (p (-0.047) 0.057) (p (-0.1) 0) (p (-0.167) (-0.183)) (p 0 (-0.174))
  ]
  where
    p x y = Vec3 x y 0
    height = 1.207+0.34*salt (i+34)
    ink = bulb 0.145 0.071 0.063

door :: Float -> Shape
door x = shift (Vec3 x 0 1.35) $ concat
  [ box midnight (Vec3 0 1.105 0) (Vec3 1.28 2.2 0.048)
  , concat [box blue (Vec3 s 1.103 0.036) (Vec3 0.575 2.137 0.02)
          ++ box iron (Vec3 s 1.53 0.057) (Vec3 0.48 1.12 0.039)
          ++ panel (Color 1.1 0.78 0.5 (-3)) (Vec3 s 1.53 0.106) (Vec3 0.395 0 0) (Vec3 0 1.045 0)
          ++ box (tint 0.36 gold) (Vec3 s 1.86 0.11) (Vec3 0.406 0.031 0.023)
          ++ box bronze (Vec3 (s*0.45) 0.722 0.064) (Vec3 0.043 0.227 0.023)
          ++ box bronze (Vec3 s 0.633 0.051) (Vec3 0.567 0.154 0.021)
           | s <- [-0.3,0.3]]
  , box (bulb 1.84 0.111 0.022) (Vec3 0 2.27 0) (Vec3 0.173 0.039 0.038)
  ]

cab :: String -> Shape
cab destination = concat
  [ box iron (Vec3 (-0.058) 1.13 0) (Vec3 0.147 2.61 2.53)
  , box blue (Vec3 (-0.142) 0.47 0) (Vec3 0.115 1.087 2.53)
  , box bronze (Vec3 (-0.201) 0.61 0) (Vec3 0.024 0.158 2.53)
  , box midnight (Vec3 (-0.161) 1.594 0) (Vec3 0.08 1.097 2.48)
  , concat [screen s | s <- [-0.594,0.594]]
  , box midnight (Vec3 (-0.153) 2.321 0) (Vec3 0.066 0.329 2.28)
  , box bronze (Vec3 (-0.194) 2.321 0) (Vec3 0.033 0.294 1.546)
  , box midnight (Vec3 (-0.215) 2.321 0) (Vec3 0.014 0.261 1.507)
  , shift (Vec3 (-0.237) 2.321 0) (place face (inscription (tint 0.74 gold) 0.177 ("LAST  " ++ destination)))
  , shift (Vec3 (-0.232) 0.701 0) (place face (crest (tint 0.93 gold) 0.89))
  , concat [box (tint 0.21 teal) (Vec3 (-0.213) y 0) (Vec3 0.017 0.023 2.51)
           | y <- [0.06,0.19,0.985]]
  , box midnight (Vec3 (-0.181) (-0.22) 0) (Vec3 0.275 0.245 2.56)
  , box iron (Vec3 (-0.322) (-0.205) 0) (Vec3 0.176 0.31 0.52)
  , box midnight (Vec3 (-0.411) (-0.23) 0) (Vec3 0.148 0.192 0.28)
  , concat [lamp s | s <- [-0.948,0.948]]
  , concat [box midnight (Vec3 (-0.231) (0.236+0.037*i) 0) (Vec3 0.022 0.023 1.19)
           | i <- [0..5]]
  , concat [box bronze (Vec3 (-0.221) 2.35 s) (Vec3 0.029 0.109 0.176)
          ++ box (bulb 2.4 0.168 0.028) (Vec3 (-0.242) 2.35 s) (Vec3 0.023 0.056 0.128)
           | s <- [-0.96,0.96]]
  ]
  where
    face (Vec3 x y z) = Vec3 (-z) y x
    screen z = shift (Vec3 (-0.222) 1.59 z) $ place face $ concat
      [ panel (Color 0.13 0.29 0.36 (-4)) (Vec3 0 0 0) (Vec3 1.081 0 0) (Vec3 0 0.997 0)
      , bar midnight 0.034 (Vec3 (-0.265) (-0.496) 0.011) (Vec3 0.142 0.238 0.011)
      , bar iron 0.021 (Vec3 0.103 (-0.35) 0.018) (Vec3 0.149 0.316 0.018)
      , box bronze (Vec3 (-0.265) (-0.48) 0.019) (Vec3 0.147 0.055 0.036)
      ]
    lamp z = shift (Vec3 (-0.237) 0.666 z) $ place face $ concat
      [ ring 32 midnight (0,0) (0.235,0)
      , ring 32 bronze (0.214,0) (0.185,0.065)
      , ring 32 midnight (0.181,0.065) (0.158,0.054)
      , ring 32 (tint 3 gold) (0,0.081) (0.145,0.043)
      , ring 32 (tint 0.68 gold) (0.165,0.06) (0.142,0.043)
      ]

tailLamps :: Shape
tailLamps = concat [box (bulb 3.55 0.033 0.012) (Vec3 0.02 0.745 z) (Vec3 0.089 0.18 0.278)
                  | z <- [-0.875,0.875]]

module StationCLI
  ( Command (..), Scene (..), PlayOptions (..), Schedule (..)
  , parse, help, frameTimes
  ) where

import Control.Monad (unless)
import Data.List (stripPrefix)
import Data.Ratio ((%))
import Text.Read (readMaybe)
import Transport (loopSeconds)

data Scene = Scene
  { sceneSize :: !(Int, Int)
  , sceneOrigin :: !Rational
  , sceneRain :: !Float
  , sceneParallax :: !Float
  }

data PlayOptions = PlayOptions
  { playScene :: !Scene
  , playHidden :: !Bool
  , playSilent :: !Bool
  , playVolume :: !Float
  , playDuration :: !(Maybe Rational)
  , playPhotos :: !(Maybe FilePath)
  , playReport :: !(Maybe FilePath)
  }

data Schedule = Schedule
  { duration :: !Rational
  , frameRate :: !Int
  }

data Command
  = Play !PlayOptions
  | Still !Scene !FilePath
  | Capture !Scene !Schedule !FilePath
  | Sound !Rational !Rational !FilePath
  | Bench !Scene !Schedule !Bool !(Maybe FilePath)
  | Check !(Maybe FilePath)
  | Help

data Mode = Preview | Photo | Sequence | Wave | Measure | Verify
  deriving Eq

parse :: [String] -> Either String Command
parse argv = case argv of
      [flag] | flag `elem` ["help", "-h", "--help"] -> Right Help
      ["--check"] -> Right (Check Nothing)
      [verb, flag] | verb `elem` ["play", "still", "capture", "sound", "bench", "check"]
                    && flag `elem` ["-h", "--help"] -> Right Help
      "play" : rest -> command Preview rest
      "still" : rest -> command Photo rest
      "capture" : rest -> command Sequence rest
      "sound" : rest -> command Wave rest
      "bench" : rest -> command Measure rest
      "check" : rest -> command Verify rest
      token : _ | Nothing <- stripPrefix "--" token ->
        Left ("Unknown command " ++ show token)
      _ -> command Preview argv

command :: Mode -> [String] -> Either String Command
command mode args = do
  options <- collect [] args
  let value = flip lookup options
      flag name = maybe False (const True) (value name)
      setting name fallback from = maybe (Right fallback) from (value name)
      output = maybe (Left "Specify --out") Right (value "--out")
  start <- setting "--at" 0 (inRange "--at" 0 loopSeconds)
  extent <- setting "--size" (if mode == Preview then (1152,648) else (1280,720)) size
  rain <- setting "--rain" 1 (unit "--rain")
  parallax <- setting "--parallax" 0 (\raw -> realToFrac <$> inRange "--parallax" (-1) 1 raw)
  rate <- setting "--fps" 30 (natural "--fps" 120)
  seconds <- traverse (inRange "--seconds" (1/48000) 120) (value "--seconds")
  volume <- setting "--volume" 0.48 (unit "--volume")
  let scene = Scene extent start rain parallax
      schedule fallback = Schedule (maybe fallback id seconds) rate
  case mode of
    Preview -> do
      let hidden = flag "--hidden"
      whenHidden hidden seconds
      pure (Play (PlayOptions scene hidden (hidden || flag "--mute") volume
        seconds (value "--out") (value "--report")))
    Photo -> Still scene <$> output
    Sequence -> Capture scene (schedule loopSeconds) <$> output
    Wave -> Sound start (duration (schedule loopSeconds)) <$> output
    Measure -> Right (Bench scene (schedule 2) (flag "--lockstep") (value "--out"))
    Verify -> Right (Check (value "--out"))
  where
    visuals = ["--at", "--size", "--rain", "--parallax"]
    allowed = case mode of
      Preview -> visuals ++ ["--seconds", "--volume", "--out", "--report"]
      Photo -> visuals ++ ["--out"]
      Sequence -> visuals ++ ["--seconds", "--fps", "--out"]
      Wave -> ["--at", "--seconds", "--out"]
      Measure -> visuals ++ ["--seconds", "--fps", "--out"]
      Verify -> ["--out"]
    flags = case mode of
      Preview -> ["--mute", "--hidden"]
      Measure -> ["--lockstep"]
      _ -> []
    collect seen [] = Right seen
    collect seen (key : rest)
      | key `elem` map fst seen = Left ("Repeated option " ++ key)
      | key `elem` flags = collect ((key,"") : seen) rest
      | key `elem` allowed = case rest of
          val : more | not (null val), Nothing <- stripPrefix "--" val ->
            collect ((key,val) : seen) more
          _ -> Left ("Missing value for " ++ key)
      | otherwise = Left ("Unknown option " ++ show key ++ " for this command")
    whenHidden hidden seconds =
      unless (not hidden || maybe False (> 0) seconds)
        (Left "Hidden play requires --seconds")

unit :: String -> String -> Either String Float
unit label raw = realToFrac <$> inRange label 0 1 raw

inRange :: String -> Rational -> Rational -> String -> Either String Rational
inRange label lower upper raw = case decimal raw of
  Just n | n >= lower && n <= upper -> Right n
  _ -> Left ("Invalid " ++ label ++ " value " ++ show raw ++ ". Run last-platform help.")

decimal :: String -> Maybe Rational
decimal raw = do
  let (sign, digits) = case raw of
        '-' : rest -> (-1, rest)
        '+' : rest -> (1, rest)
        _          -> (1, raw)
      (whole, tailDigits) = break (== '.') digits
      fraction = drop 1 tailDigits
      joined = whole ++ fraction
  unless (not (null joined) && length joined <= 16
    && length fraction <= 9 && all (\c -> '0' <= c && c <= '9') joined) Nothing
  numerator <- readMaybe joined
  pure (sign * numerator % (10 ^ length fraction))

natural :: String -> Int -> String -> Either String Int
natural label upper raw = case readMaybe raw :: Maybe Integer of
  Just n | n > 0 && n <= toInteger upper -> Right (fromInteger n)
  _ -> Left ("Invalid " ++ label ++ " value " ++ show raw ++ " (expected 1–" ++ show upper ++ ")")

size :: String -> Either String (Int, Int)
size raw = case break (`elem` "xX") raw of
  (w, _ : h) -> (,) <$> natural "width" 4096 w <*> natural "height" 4096 h
  _ -> Left ("Invalid --size value " ++ show raw ++ " (expected WIDTHxHEIGHT)")

-- One frame at the start, then each interval strictly before the end.
frameTimes :: Rational -> Schedule -> [Rational]
frameTimes start (Schedule seconds fps) =
  [start + frame % rate | frame <- [0 .. count - 1]]
  where
    rate = toInteger fps
    count = ceiling (seconds * fromInteger rate)

help :: String
help = unlines
  [ "Last Platform"
  , ""
  , "  last-platform [play] [--mute] [--volume 0..1] [--seconds N] [--out PHOTO_DIR]"
  , "                     [--hidden --report FILE.ndjson]"
  , "  last-platform still --out FILE.png"
  , "  last-platform capture --out NEW_DIR [--seconds N] [--fps N]"
  , "  last-platform sound --out FILE.wav [--at N] [--seconds N]"
  , "  last-platform bench [--out FILE.ndjson] [--seconds N] [--fps N] [--lockstep]"
  , "  last-platform check [--out FILE.ndjson]"
  , ""
  , "Drawing options for play, still, capture and bench"
  , "  --at N           Start at a scene time in 0..24 (default 0)."
  , "  --size WxH       Output size in pixels (default 1280x720, play 1152x648)."
  , "  --rain 0..1      Rain intensity (default 1)."
  , "  --parallax -1..1  Camera shift (default 0, automatic)."
  , ""
  , "The preview loops every 24 seconds. Capture and sound default to one loop."
  , "Bench defaults to two seconds. Frame sequences default to 30 fps (1–120)."
  , "Move the pointer to reveal controls. Drag the track to scrub."
  , "Space play/pause, Left/Right step, wheel rain, P photo, M mute, F11 full screen."
  , "Gamepad: A play/pause, D-pad Left/Right step a frame, LB/RB jump a second."
  , "Left stick look, LT/RT decrease/increase rain, X photo, Y center the view."
  ]

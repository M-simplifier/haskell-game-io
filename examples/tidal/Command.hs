module Command
  ( Request (..), Verb (..), Quality (..), Invalid (..), parse, schedule, interval, help
  ) where

import Control.Monad (unless, when)
import Data.Char (isDigit)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ratio ((%))
import Director (lenses, lensName)
import Flight (duration, Lens)
import GameIO.Studio (Scope (..), parseSeconds)
import Text.Read (readMaybe)

data Verb = Play | Schema | Take | Trace | Check | Capture | Bench | Sound | Inspect | Help
  deriving (Eq, Show)

data Quality = Native | Fine deriving (Eq, Show)

data Request = Request
  { action :: !Verb
  , inputs :: [(Scope, FilePath)]
  , output :: Maybe FilePath
  , origins :: [Rational]
  , framesPerSecond :: !Int
  , count :: !Int
  , views :: [Lens]
  , size :: !(Int,Int)
  , sampling :: !Quality
  , asynchronous :: !Bool
  , lockstep :: !Bool
  , cold :: !Bool
  , mute :: !Bool
  } deriving (Eq, Show)

data Invalid = UnknownCommand String | UnknownOption String | Repeated String
             | MissingArgument String | BadArgument String String | Incompatible String
             | ExceedsDuration Rational
  deriving (Eq,Show)

verbs :: [(String,Verb)]
verbs = [("play",Play), ("schema",Schema), ("take",Take), ("trace",Trace)
        ,("check",Check), ("capture",Capture), ("bench",Bench), ("sound",Sound)
        ,("inspect",Inspect), ("help",Help), ("--help",Help), ("-h",Help)]

help :: String
help = unlines
  [ "TIDAL GLASS    /    Game IO"
  , "  gameio play                         Fly the twenty-second loop (default)"
  , "  gameio schema                       Inspect the desk and available tracks"
  , "  gameio take                         Print an editable example or merge takes"
  , "  gameio check                        Compare 30, 60 and 120 fps replays"
  , "  gameio trace --at 1199/120,10       Inspect a pose and its wing tips"
  , "  gameio capture --at 5,10,15 --views chase,reverse --out stills"
  , "  gameio inspect --at 10 --views chase --out layers"
  , "  gameio bench --at 9 --frames 121 --fps 60 --lockstep --out crossing"
  , "  gameio sound --out score            Write a synchronized stereo WAV"
  , ""
  , "  --input FILE     Add all tracks. --pilot FILE and --camera FILE restrict edits."
  , "  --at T           Start in seconds (decimal or ratio). Comma list for stills."
  , "  --fps N          1..480. --frames N gives a sequence, first sample at T."
  , "  --views LIST     chase,orbit,reverse,side,follow. Default follows the take."
  , "  --size WxH       800x450 offscreen, 1280x720 play. --out DIR must be new."
  , "  --sampling MODE  fine (default), native. Applies to play, capture, inspect and bench."
  , "  --async          Pace capture to scene time. Drop images under pressure."
  , "  --lockstep       Wait after every benchmark frame. --cold skips rehearsal."
  , "  --mute           Play silently. All offline commands leave speakers alone."
  , ""
  , "  WASD / arrows    Fly              Drag / wheel    Orbit / zoom"
  , "  Space / Shift    Pause / slow     Right drag      Scrub"
  , "  1-5 / Tab / 0    Lens / next / reset camera       , .    Step one tick"
  , "  R / Backspace    Replay / revert  P    Save photo and take"
  , "  F11              Full screen      Esc  Close"
  , ""
  , "  Left stick / D-pad   Fly           LB / RB   Previous / next lens"
  , "  A / Menu             Pause         X / Y     Save photo and take / replay"
  ]

parse :: [String] -> Either Invalid Request
parse args = do
  (verb,rest) <- case args of
    [] -> Right (Play,[])
    name:xs -> maybe (Left (UnknownCommand name)) (\v -> Right (v,xs)) (lookup name verbs)
  opts <- options (allowed verb) Map.empty rest
  let value key = Map.lookup key opts
      flag key = Map.member key opts
      parseArg key decode fallback = case value key of
        Nothing -> Right fallback
        Just raw -> maybe (Left (BadArgument key raw)) Right (decode raw)
  starts <- parseArg "--at" (traverse parseSeconds . split)
    (if flag "--frames" then [0] else defaultTimes verb)
  unless (and (zipWith (<) starts (drop 1 starts))) (Left (Incompatible "times must increase"))
  fps <- parseArg "--fps" (natural 480) 60
  let remaining = duration - fromMaybe 0 (firstOf starts)
      defaultCount
        | verb == Bench && not (flag "--at") = max 1 (ceiling (remaining * fromIntegral fps))
        | verb == Sound = max 1 (floor (remaining * fromIntegral fps))
        | otherwise = 1
  lengthInFrames <- parseArg "--frames" (natural 9601) defaultCount
  when (length starts > 1 && (flag "--frames" || elem verb [Play,Sound,Inspect]))
    (Left (Incompatible "use one --at time for play, sound, inspect or sequences"))
  requested <- parseArg "--views" (traverse lens . split) []
  when (nub requested /= requested) (Left (Incompatible "duplicate view"))
  when (verb == Inspect && length requested > 1) (Left (Incompatible "inspect takes one view"))
  canvas <- parseArg "--size" dimensions (if verb == Play then (1280,720) else (800,450))
  quality <- parseArg "--sampling" (\s -> lookup s [("native",Native),("fine",Fine)]) Fine
  let source = [(scope,path) | (scope,key) <- [(WholeTake,"--input"), (InputOnly,"--pilot"),
                                                (CameraOnly,"--camera")], Just path <- [value key]]
      request = Request verb source (value "--out") starts fps lengthInFrames requested canvas quality
                  (flag "--async") (flag "--lockstep") (flag "--cold") (flag "--mute")
      end = if verb == Sound then interval request else toInteger (lengthInFrames-1) % toInteger fps
      latest = foldr max 0 starts + end
  when (latest > duration) (Left (ExceedsDuration latest))
  pure request
  where
    firstOf [] = Nothing
    firstOf (x:_) = Just x
    lens name = lookup name [(lensName x,x) | x <- lenses]
    natural bound raw
      | null raw || length raw > 6 || any (not . isDigit) raw = Nothing
      | otherwise = do
          n <- readMaybe raw
          if n >= 1 && n <= bound then Just n else Nothing
    dimensions raw = case break (=='x') raw of
      (a,'x':b) -> do
        w <- natural 8192 a
        h <- natural 8192 b
        if w*h <= 16777216 then Just (w,h) else Nothing
      _ -> Nothing

defaultTimes :: Verb -> [Rational]
defaultTimes Trace = [0,5,1199/120,10,1201/120,15]
defaultTimes Capture = [10]
defaultTimes Inspect = [10]
defaultTimes _ = [0]

interval :: Request -> Rational
interval req = toInteger (count req) % toInteger (framesPerSecond req)

schedule :: Request -> [Rational]
schedule req = [t + toInteger i % toInteger (framesPerSecond req)
               | t <- origins req, i <- [0 .. count req-1]]

allowed :: Verb -> [String]
allowed verb = case verb of
  Schema -> []
  Help -> []
  Play -> project ++ ["--size","--at","--mute","--sampling"]
  Take -> project
  Check -> project
  Inspect -> project ++ ["--at","--views","--size","--sampling"]
  Sound -> sequenceFlags
  Trace -> sequenceFlags ++ ["--views"]
  Capture -> rendering ++ ["--async"]
  Bench -> rendering ++ ["--lockstep"]
  where
    project = ["--input","--pilot","--camera","--out"]
    sequenceFlags = project ++ ["--at","--fps","--frames"]
    rendering = sequenceFlags ++ ["--views","--size","--cold","--sampling"]

options :: [String] -> Map.Map String String -> [String] -> Either Invalid (Map.Map String String)
options _ current [] = Right current
options valid current (key:rest)
  | notElem key valid = Left (UnknownOption key)
  | Map.member key current = Left (Repeated key)
  | elem key ["--async","--cold","--lockstep","--mute"] = add "" rest
  | otherwise = case rest of
      [] -> Left (MissingArgument key)
      []:_ -> Left (MissingArgument key)
      ('-':'-':_):_ -> Left (MissingArgument key)
      value:xs -> add value xs
  where add value = options valid (Map.insert key value current)

split :: String -> [String]
split text = case break (==',') text of
  (name,[]) -> [name]
  (name,_:rest) -> name:split rest

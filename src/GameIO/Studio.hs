-- | A small editing desk over "GameIO.Replay". Register the controls a
-- collaborator can use. A take is data, has no effects, and can be opened
-- with authority over only selected tracks. Camera edits cannot create
-- simulation inputs. The game supplies the meaning of every track.
module GameIO.Studio
  ( Desk, Track (..), Domain (..), Curve (..), Scope (..)
  , desk, describe, Issue (..), Problem (..)
  , Take, Cue (..), emptyTake, insertCues, readTake, writeTake, takeCues
  , takeTape, direct, samples
  , parseSeconds, showSeconds
  , Value (..), encodeJSON
  ) where

import Control.Monad (foldM, unless, when)
import Data.Bifunctor (first)
import Data.Char (isAsciiLower, isDigit, ord)
import Data.Foldable (toList, traverse_)
import Data.Foldable qualified as Foldable
import Data.List (elemIndex, intercalate)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ratio ((%), denominator, numerator)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import GameIO.Replay qualified as R
import Numeric (showHex)
import Text.Read (readMaybe)

-- | A continuous range with its unit, or a vocabulary indexed from zero.
data Domain = Range String !Float !Float | Choices (NonEmpty String)
  deriving (Eq, Show)

data Curve = Hold | Linear | Smooth deriving (Eq, Show)

-- | An 'Input' sends a message on a fixed tick. A 'Camera' edits a separate
-- value at the exact requested time. Camera functions run in desk order.
-- Choices give their zero-based index to the supplied function.
data Track a v
  = Input String Domain (Float -> a)
  | Camera String Domain Curve (Float -> v -> v)

data Scope = WholeTake | InputOnly | CameraOnly | Only (NonEmpty String)
  deriving (Eq, Show)

data Desk a v = Desk String !R.TickRate !Rational [Track a v] !(Map String (Track a v))

data Issue
  = BadDesk String
  | WrongHeader String
  | AtLine !Int Problem
  | OutsideTake !Rational
  | ClockError R.ReplayError
  deriving (Eq, Show)

data Problem
  = BadSyntax
  | BadTime String
  | UnknownTrack String
  | OutsideScope String
  | BadValue String String Domain
  | BadTick String
  | CameraWithTick String
  | TooEarly !R.Tick !R.Tick
  | TooLate !R.Tick
  deriving (Eq, Show)

trackName :: Track a v -> String
trackName (Input key _ _) = key
trackName (Camera key _ _ _) = key

domain :: Track a v -> Domain
domain (Input _ d _) = d
domain (Camera _ d _ _) = d

-- | Validate a public channel description once. The end time is inclusive.
desk :: String -> R.TickRate -> Rational -> [Track a v] -> Either Issue (Desk a v)
desk name rate end tracks = do
  unless (slug name && end > 0) (Left (BadDesk name))
  index <- foldM register Map.empty tracks
  pure (Desk name rate end tracks index)
  where
    register index track = do
      let key = trackName track
      unless (slug key && Map.notMember key index && valid track) (Left (BadDesk key))
      pure (Map.insert key track index)
    valid track = case domain track of
      Range _ lo hi -> finite lo && finite hi && lo <= hi
      Choices names -> all slug names && distinct (NE.toList names) && case track of
        Camera _ _ curve _ -> curve == Hold
        Input {} -> True
    distinct keys = Map.size (Map.fromList [(k,()) | k <- keys]) == length keys

finite :: Float -> Bool
finite x = not (isNaN x || isInfinite x)

slug :: String -> Bool
slug [] = False
slug (x:xs) = isAsciiLower x && all (\c -> isAsciiLower c || isDigit c || c == '-') xs

header :: Desk a v -> String
header (Desk name rate _ _ _) =
  unwords ["gameio-take", "1", name, show (R.ticksPerSecond rate)]

describe :: Desk a v -> Value
describe spec@(Desk name rate end tracks _) = Object
  [ ("format", Text (header spec)), ("name", Text name)
  , ("tickHz", Whole (toInteger (R.ticksPerSecond rate)))
  , ("endSeconds", Text (showSeconds end))
  , ("columns", Array (map Text ["seconds", "track", "value", "[appliedTick]"]))
  , ("tracks", Array (map describeTrack tracks))
  ]
  where
    describeTrack track = Object
      [ ("name", Text (trackName track))
      , ("kind", Text (case track of Input {} -> "input"; Camera {} -> "camera"))
      , ("curve", Text (case track of Input {} -> "tick"; Camera _ _ c _ -> show c))
      , ("domain", case domain track of
           Range unit lo hi -> Object
             [("unit",Text unit), ("min", Number (realToFrac lo)), ("max", Number (realToFrac hi))]
           Choices names -> Array (map Text (NE.toList names)))
      ]

-- | Editable data. A missing tick means the first tick ending at or after
-- the event. Supply the actual applied tick when a live input arrived late.
data Cue = Cue
  { cueTime :: !Rational
  , cueTrack :: String
  , cueValue :: String
  , cueTick :: !(Maybe R.Tick)
  } deriving (Eq, Show)

data Take a v = Take !(Desk a v) !(Seq Cue) !(R.Tape a) !(Map String (Map Rational Float))

emptyTake :: Desk a v -> Take a v
emptyTake spec@(Desk _ rate _ _ _) = Take spec Seq.empty (R.emptyTape rate) Map.empty

takeCues :: Take a v -> [Cue]
takeCues (Take _ cues _ _) = toList cues

takeTape :: Take a v -> R.Tape a
takeTape (Take _ _ tape _) = tape

-- | All or nothing. Existing events precede new events at a shared tick.
-- If two camera keys share a time and track the later edit wins.
insertCues :: Scope -> [Cue] -> Take a v -> Either Issue (Take a v)
insertCues scope cues = append scope (zip [1..] cues)

append :: Scope -> [(Int,Cue)] -> Take a v -> Either Issue (Take a v)
append scope additions (Take spec@(Desk _ rate end _ tracks) cues tape lenses) = do
  case scope of
    Only names -> traverse_ checkName names
    _ -> Right ()
  (next, inputs, cameras) <- foldM add (cues, Seq.empty, lenses) additions
  result <- if Seq.null inputs then Right tape else
    first ClockError (R.tapeFromApplied rate (R.tapeEvents tape ++ toList inputs))
  pure (Take spec next result cameras)
  where
    checkName name = unless (Map.member name tracks) (Left (AtLine 0 (UnknownTrack name)))
    add (rows, inputs, cameras) (line, Cue time key value tick) = do
      let reject p = Left (AtLine line p)
      when (time < 0 || time > end) (reject (BadTime (showSeconds time)))
      track <- maybe (reject (UnknownTrack key)) Right (Map.lookup key tracks)
      unless (admits scope track) (reject (OutsideScope key))
      x <- maybe (reject (BadValue key value (domain track))) Right (decode (domain track) value)
      case track of
        Input _ _ event -> do
          earliest <- first ClockError (R.nominalTick rate time)
          let at = maybe earliest id tick
          when (at < earliest) (reject (TooEarly earliest at))
          when (R.tickTime rate at > end) (reject (TooLate at))
          pure (rows |> Cue time key value (Just at), inputs |> R.Applied time at (event x), cameras)
        Camera {} -> do
          when (tick /= Nothing) (reject (CameraWithTick key))
          let put = Map.insert time x . maybe Map.empty id
          pure (rows |> Cue time key value Nothing, inputs, Map.alter (Just . put) key cameras)

admits :: Scope -> Track a v -> Bool
admits WholeTake _ = True
admits InputOnly Input {} = True
admits CameraOnly Camera {} = True
admits (Only names) track = elem (trackName track) names
admits _ _ = False

decode :: Domain -> String -> Maybe Float
decode (Choices names) value = fromIntegral <$> elemIndex value (NE.toList names)
decode (Range _ lo hi) value
  | length value <= 48, all (\c -> isDigit c || elem c ".+-eE") value
  , length (dropWhile (\c -> c /= 'e' && c /= 'E') value) <= 5 = do
      number <- readMaybe value
      if finite number && number >= lo && number <= hi then Just number else Nothing
  | otherwise = Nothing

-- | A take starts with the exact desk header. All other lines hold
-- @seconds track value [appliedTick]@. Blank lines and # comments are fine.
-- The caller retains control of the filesystem and the authority mask.
readTake :: Scope -> String -> Take a v -> Either Issue (Take a v)
readTake scope source take0@(Take spec _ _ _) = case content of
  (_,line):rows | unwords line == header spec -> do
    incoming <- traverse parse rows
    append scope incoming take0
  _ -> Left (WrongHeader (header spec))
  where
    content = [(i,tokens) | (i,line) <- zip [1..] (lines source)
                          , let tokens = words (takeWhile (/='#') line), not (null tokens)]
    parse (i,row) = do
      let reject p = Left (AtLine i p)
      (raw, key, value, tick) <- case row of
        [time,k,v] -> Right (time,k,v,Nothing)
        [time,k,v,n] -> do
          number <- maybe (reject (BadTick n)) Right (digits n)
          pure (time,k,v,Just (fromInteger number))
        _ -> reject BadSyntax
      t <- maybe (reject (BadTime raw)) Right (parseSeconds raw)
      pure (i, Cue t key value tick)

writeTake :: Take a v -> String
writeTake (Take spec cues _ _) = unlines (header spec : map row (toList cues))
  where
    row (Cue t key value tick) =
      unwords ([showSeconds t, key, value] ++ maybe [] (pure . show) tick)

-- | No frame-rate rounding. A decimal or a ratio is parsed as exact
-- seconds. Invalid or negative values are rejected.
parseSeconds :: String -> Maybe Rational
parseSeconds value = case break (\c -> c == '.' || c == '/') value of
  (whole, []) -> fromInteger <$> digits whole
  (whole, '/':rest) -> do
    n <- digits whole
    d <- digits rest
    if d > 0 then Just (n % d) else Nothing
  (whole, '.':rest) -> do
    n <- if null whole then Just 0 else digits whole
    f <- digits rest
    pure (fromInteger n + f % (10 ^ length rest))
  _ -> Nothing

digits :: String -> Maybe Integer
digits value
  | not (null value) && all isDigit value = readMaybe value
  | otherwise = Nothing

showSeconds :: Rational -> String
showSeconds t
  | denominator t == 1 = show (numerator t)
  | otherwise = show (numerator t) ++ "/" ++ show (denominator t)

-- | A camera keeps the base setting before its first key, then holds the
-- last one. Values between keys use the desk's explicit interpolation.
direct :: Take a v -> Rational -> v -> Either Issue v
direct (Take (Desk _ _ end tracks _) _ _ cameras) time base
  | time < 0 || time > end = Left (OutsideTake time)
  | otherwise = Right (Foldable.foldl' apply base tracks)
  where
    apply view (Camera name _ curve f) =
      maybe view (\x -> f x view) (Map.lookup name cameras >>= at curve)
    apply view Input {} = view
    at curve keys = do
      (t,x) <- Map.lookupLE time keys
      pure $ case Map.lookupGT time keys of
        Nothing -> x
        Just (u,y) ->
          let alpha = fromRational ((time-t) / (u-t)) :: Double
              blend = case curve of
                Hold -> 0
                Linear -> alpha
                Smooth -> alpha * alpha * (3 - 2 * alpha)
          in realToFrac ((1 - blend) * realToFrac x + blend * realToFrac y)

-- | Walk the simulation once for any ordered sample schedule. Use 'direct'
-- on each result for as many independent views as you want.
samples :: R.Step a s -> s -> Take a v -> [Rational] -> Either Issue [R.Bracket s]
samples step initial (Take (Desk _ _ end _ _) _ tape _) times =
  reverse . snd <$> foldM sample (R.startPlayback tape initial, []) times
  where
    sample (cursor,acc) time
      | time < 0 || time > end = Left (OutsideTake time)
      | otherwise = do
          (pair, next) <- first ClockError (R.advancePlayback step time cursor)
          pure (next, pair:acc)

-- | Small output vocabulary shared by application observations and native
-- metrics. Non-finite floating point values are emitted as JSON null.
data Value
  = Object [(String,Value)] | Array [Value] | Text String
  | Number !Double | Whole !Integer | Boolean !Bool | Null
  deriving (Eq, Show)

encodeJSON :: Value -> String
encodeJSON (Object fields) = "{" ++ intercalate ","
  [quoted key ++ ":" ++ encodeJSON val | (key,val) <- fields] ++ "}"
encodeJSON (Array values) = "[" ++ intercalate "," (map encodeJSON values) ++ "]"
encodeJSON (Text s) = quoted s
encodeJSON (Number x)
  | isNaN x || isInfinite x = "null"
  | otherwise = show x
encodeJSON (Whole x) = show x
encodeJSON (Boolean b) = if b then "true" else "false"
encodeJSON Null = "null"

quoted :: String -> String
quoted s = '"' : concatMap escape s ++ "\""
  where
    escape '"' = "\\\""
    escape '\\' = "\\\\"
    escape c | ord c < 32 = "\\u" ++ replicate (4 - length hex) '0' ++ hex
             | ord c >= 0xd800 && ord c <= 0xdfff = "\\ufffd"
             | otherwise = [c]
      where hex = showHex (ord c) ""

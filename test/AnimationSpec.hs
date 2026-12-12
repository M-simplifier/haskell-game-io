module Main (main) where

import Control.Monad (forM_, unless)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Ratio ((%))
import GameIO.Animation qualified as A
import GameIO.Graphics.Plan (Vec3 (..))
import GameIO.Motion qualified as M
import GameIO.Replay qualified as R
import System.Exit (die)

main :: IO ()
main = do
  compositionChecks
  tweenChecks
  keyframeChecks
  replayChecks
  putStrLn "Animation sampling, composition, interpolation, and replay checks passed."

check :: String -> Bool -> IO ()
check label holds = unless holds (die ("Failed: " ++ label))

success :: Show e => Either e a -> IO a
success = either (die . show) pure

compositionChecks :: IO ()
compositionChecks = do
  let value = A.fromFunction (\seconds -> round (4 * seconds) :: Int)
      offset = (+) <$> value
      scale = (*) <$> value
      shift = (+ 2)
      slow = (/ 2)
      clock = slow <$> A.time
      pair = (,) <$> value <*> A.delay 1 value
  forM_ [-2, -1.75 .. 3] $ \t -> do
    let at :: A.Anim a -> a
        at = A.sample t
    check "Functor identity" (at (fmap id value) == at value)
    check "Functor composition" (at (fmap (negate . abs) value) == at (fmap negate (fmap abs value)))
    check "Applicative identity" (at (pure id <*> value) == at value)
    check "Applicative composition" (at (pure (.) <*> offset <*> scale <*> value) == at (offset <*> (scale <*> value)))
    check "Applicative homomorphism" (at (pure abs <*> pure (-3 :: Int)) == at (pure 3))
    check "Applicative interchange" (at (offset <*> pure 3) == at (pure ($ 3) <*> offset))
    check "parallel tracks sample the same clock" (at pair == (at value, A.sample (t - 1) value))
    check "time is the outer sample time" (at A.time == t)
    check "warp samples the whole composition at the inner clock" (at (A.warp clock pair) == A.sample (slow t) pair)
    check "retiming composes outer clock first"
      (at (A.retime shift (A.retime slow value)) == at (A.retime (slow . shift) value))
  let reverseTrack = A.retime (2 -) (A.tween 2 A.linear A.lerp 0 10)
  check "reverse, then scrub in arbitrary order"
    (map (`A.sample` reverseTrack) [2, -1, 1, 3, 1, 0] == [0, 10, 5, 0, 5, 10])
  check "negative delay advances a track" (A.sample 0 (A.delay (-1) A.time) == 1)
  check "procedural clocks receive nonfinite inputs" (isNaN (A.sample (0 / 0) A.time))

tweenChecks :: IO ()
tweenChecks = do
  let fade = A.tween 2 A.smoothstep A.lerp 2 10
  forM_ [(-1 / 0, 2), (-1, 2), (0, 2), (0.5, 3.25), (1, 6), (2, 10), (3, 10), (1 / 0, 10)] $ \(seconds, position) ->
    check "smooth tween at a known time" (A.sample seconds fade == position)
  check "NaN samples the first value" (A.sample (0 / 0) fade == 2)
  forM_ [0, -1, 0 / 0, -1 / 0, 1 / 0] $ \duration -> do
    let cut = A.tween duration A.linear A.lerp 2 10
    check "invalid or zero duration switches at zero" (map (`A.sample` cut) [-1, 0, 1, 0 / 0] == [2, 10, 10, 2])
  let custom = A.easing (const 1.25)
      overshoot = A.tween 1 custom A.lerp 0 4
      rebound = A.tween 1 A.spring A.lerp 0 1
  check "custom easing receives the interior and can overshoot" (map (`A.sample` overshoot) [0, 0.5, 1] == [0, 5, 4])
  check "custom easing has exact boundary weights" (map (A.applyEasing custom) [-1, 0 / 0, 0, 1, 2] == [0, 0, 0, 1, 1])
  check "spring overshoots and settles" (A.sample 0.5 rebound > 1 && A.sample 0.875 rebound < 1 && A.sample 1 rebound == 1)
  check "scalar interpolation preserves endpoints exactly" (isNegativeZero (A.lerp 0 (-0) (1 / 0)) && A.lerp 1 (0 / 0) 3 == 3)
  check "equal scalar values hold through a segment" (all (\weight -> A.lerp weight 22 22 == 22) [0.01, 0.33, 0.9, 1.08])
  check "scalar interpolation avoids overflow between large opposite values" (A.lerp 0.5 (-1.7e308) 1.7e308 == 0)

keyframeChecks :: IO ()
keyframeChecks = do
  let keys = (-2, -1) :| [(1, 5), (5, 1)]
      expectError label expected result = case result of
        Left actual -> check label (actual == expected)
        Right _ -> die ("Unexpected success: " ++ label)
  track <- success (A.keyframes A.linear A.lerp keys)
  forM_ [(-1 / 0, -1), (-2, -1), (-0.5, 2), (1, 5), (2, 4), (5, 1), (1 / 0, 1), (0 / 0, -1)] $ \(seconds, position) ->
    check "keyframe uses the actual neighboring times" (A.sample seconds track == position)
  exact <- success (A.keyframes A.linear (\_ _ _ -> 'x') ((0, 'a') :| [(1, 'b'), (2, 'c')]))
  check "exact keys bypass the interpolator" (map (`A.sample` exact) [-1, 0, 0.5, 1, 2, 3] == "aaxbcc")
  singleton <- success (A.keyframes A.linear A.lerp ((3, 5) :| []))
  check "a lone key holds everywhere" (all (\t -> A.sample t singleton == 5) [-1 / 0, 0, 3, 1 / 0, 0 / 0])
  wide <- success (A.keyframes A.linear A.lerp ((-1.7e308, 0) :| [(1.7e308, 8)]))
  forM_ [(-8.5e307, 2), (0, 4), (8.5e307, 6)] $ \(seconds, position) ->
    check "finite opposing key times can span more than the largest Double"
      (abs (A.sample seconds wide - position) < 1e-12)
  smooth <- success (A.keyframes A.smoothstep A.lerp ((0, 0) :| [(1, 1), (3, 3)]))
  let epsilon = 1e-4
      speed t = abs (A.sample t smooth - A.sample 1 smooth) / epsilon
  check "smoothstep eases to rest on both sides of a key" (speed (1 - epsilon) < 0.001 && speed (1 + epsilon) < 0.001)
  expectError "NaN first key" (A.NonFiniteKeyTime 0) (A.keyframes A.linear A.lerp ((0 / 0, 0) :| []))
  expectError "infinite later key" (A.NonFiniteKeyTime 2) (A.keyframes A.linear A.lerp ((0, 0) :| [(1, 1), (1 / 0, 2)]))
  expectError "duplicate key" (A.NonIncreasingKeyTime 1 0 (-0)) (A.keyframes A.linear A.lerp ((0, 0) :| [(-0, 1)]))
  expectError "descending keys" (A.NonIncreasingKeyTime 2 2 1) (A.keyframes A.linear A.lerp ((0, 0) :| [(2, 1), (1, 2)]))

replayChecks :: IO ()
replayChecks = do
  rate <- success (R.mkTickRate 60)
  tape <- success (R.tapeFromEvents rate [(1, ())])
  let step tick crossings previous = case crossings of
        [] -> previous
        _ -> Just tick
      transform x = M.Transform (Vec3 x 0 0) M.identityRotation (Vec3 1 1 1)
      actor = A.tween 4 A.linear (M.interpolateTransform . realToFrac) (transform 0) (transform 8)
      farClock Nothing = pure 0
      farClock (Just tick) = A.delay (fromRational (R.tickTime rate tick)) (A.tween 1 A.smoothstep A.lerp 0 4)
      frame seconds bracket =
        let across = A.warp (farClock (R.beforeState bracket)) actor
        in A.sample (fromRational seconds) ((,) <$> actor <*> across)
      bracketSeconds bracket =
        let before = R.tickTime rate (R.beforeTick bracket)
            after = R.tickTime rate (R.afterTick bracket)
        in before + R.bracketAlpha bracket * (after - before)
      expected = [(1 % 2, 1, 0), (1, 2, 0), (5 % 4, 2.5, 1.25), (3 % 2, 3, 4), (2, 4, 8)]
  forM_ expected $ \(seconds, near, far) -> do
    bracket <- success (R.seek step tape Nothing seconds)
    check "only the reflection advances on its own clock after the crossing" (frame seconds bracket == (transform near, transform far))
  (_, intermediate) <- success (R.advancePlayback step 2 (R.startPlayback tape Nothing))
  (split, _) <- success (R.advancePlayback step 3 intermediate)
  (direct, _) <- success (R.advancePlayback step 3 (R.startPlayback tape Nothing))
  check "splitting replay calls preserves the presentation sample" (frame 3 direct == frame 3 split)
  let seconds = 5 % 4
  live <- success (R.advanceLive step (seconds + R.tickTime rate 1) [(1, ())] (R.startLive rate Nothing))
  offline <- success (R.seek step (R.liveTape live) Nothing seconds)
  let bracket = R.liveBracket live
  check "the live bracket clock agrees with replay at the displayed time"
    (bracketSeconds bracket == seconds && frame (bracketSeconds bracket) bracket == frame seconds offline)

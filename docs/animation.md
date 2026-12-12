# Sample the same movement on two clocks

An actor turns toward a window. Across the glass, the actor's reflection
holds still until a train crosses the platform. Both figures can use the
same turn. The reflection reads it at a different time.

```haskell
import GameIO.Animation qualified as A

turn :: A.Anim Double
turn = A.tween 2 A.smoothstep A.lerp 0 45

reflectionClock :: Double -> A.Anim Double
reflectionClock crossing =
  A.delay crossing (A.tween 1 A.smoothstep A.lerp 0 2)

headings :: Double -> A.Anim (Double, Double)
headings crossing = (,) <$> turn <*> A.warp (reflectionClock crossing) turn
```

When the train crosses at `2` seconds, `A.sample 2 (headings 2)` gives
`(45, 0)` degrees. Half a second later, `A.sample 2.5 (headings 2)` gives
`(45, 22.5)`. At `3` seconds both turns are complete. The reflection clock
can also drive another track, such as a hand reaching for the glass.

`Anim` describes a value at any sample time. Scrubbing backwards gives the
same value at a shared time as playing forwards. `fmap` transforms the
sampled values and `<*>` combines tracks at the same time. `warp` samples
a track at the time returned by another track. `retime` takes a Haskell
function for this purpose, so `A.retime (2 -) turn` runs the turn backwards
over two seconds. `A.time` is the caller's time itself, ready to map into a
procedural movement such as `sin . (2 * pi *)`.

## Author the positions between two gestures

Put each key's time in seconds beside its value. `keyframes` accepts a
nonempty, strictly ascending list of finite times and returns the first
invalid key's zero-based index in `KeyframeError`. A first key can be
before or after zero.

```haskell
import Data.List.NonEmpty (NonEmpty (..))
import GameIO.Animation qualified as A

glance :: Either A.KeyframeError (A.Anim Double)
glance = A.keyframes A.smoothstep A.lerp
  ((0, 0) :| [(0.7, 22), (1.1, 22), (1.8, 0)])
```

Every key is hit exactly. Between keys `smoothstep` eases into and out of
each segment, and either end holds its value outside the track. Here the
two equal keys hold the actor's gaze for `0.4` seconds. `linear` gives a
constant rate through a segment with `lerp`. `spring` gives an overshoot
and a small rebound. Use `easing` to supply a curve for fractions strictly
between zero and one. Its weights pass through to the interpolator, so
`lerp` can extrapolate when a curve goes past one.

`tween` measures a duration from zero. A zero, negative, or nonfinite
duration switches to the second value at zero seconds. Both `tween` and
`keyframes` use the first value at a NaN sample time. A track built with
`fromFunction` receives the caller's time directly.

## Turn a rigged joint

An interpolator receives a `Double` weight and the two endpoint values.
For a joint, `GameIO.Motion` interpolates translations and scales linearly
and rotates along the shortest arc. Angles in `GameIO.Motion` are in radians.

```haskell
import GameIO.Animation qualified as A
import GameIO.Graphics.Plan (Vec3 (..))
import GameIO.Motion qualified as M

neck :: A.Anim M.Transform
neck = A.tween 2 A.smoothstep (M.interpolateTransform . realToFrac)
  (local M.identityRotation)
  (local (M.rotationY (pi / 4)))
  where
    local rotation = M.Transform (Vec3 0 1.6 0) rotation (Vec3 1 1 1)
```

Pass the sampled local transform and its joint to `poseWith` on the actor's pose. Motion's
interpolators clamp weights to the endpoint range. To overshoot a rotation,
animate the angle with `spring` and `lerp`, then map `rotationY` over it.
[Rig and pose guide](motion.md)

## Use the replay bracket as the clock

Store the crossing tick in the replayed game state. At draw time the bracket's
earlier state supplies that discrete event and the fraction supplies the
continuous clock. An offline sample at an exact tick repeats that tick at
both ends. Live samples use completed ticks and present a tick behind the
live clock after startup. Add this function to the first example to draw
those same headings while playing or capturing a replay.

```haskell
import GameIO.Replay qualified as R

replayHeadings :: R.TickRate -> R.Bracket (Maybe R.Tick) -> (Double, Double)
replayHeadings rate bracket =
  let before = R.tickTime rate (R.beforeTick bracket)
      after = R.tickTime rate (R.afterTick bracket)
      seconds = before + R.bracketAlpha bracket * (after - before)
      glassClock = case R.beforeState bracket of
        Nothing -> pure 0
        Just tick -> reflectionClock (fromRational (R.tickTime rate tick))
  in A.sample (fromRational seconds) ((,) <$> turn <*> A.warp glassClock turn)
```

Replay keeps exact rational seconds. Convert to `Double` when sampling the
animation. In a long-running simulation, subtract the scene's time origin
in rational seconds before converting, and express the crossing relative to
the same origin. [Fixed-step replay guide](replay.md)

Run `cabal test animation-laws` to exercise composition, interpolation
boundaries, and the two clocks at known replay times.

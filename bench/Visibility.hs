module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM, unless)
import qualified Data.Foldable as Foldable
import Data.List (sort)
import Data.Word (Word64)
import GameIO.Graphics.Plan
import GameIO.Graphics.Visibility
import GHC.Clock (getMonotonicTimeNSec)
import Text.Printf (printf)

main :: IO ()
main = do
  grid <- fixture 0.5
  crossing <- fixture 0
  let offsets = [fromIntegral i / 64 | i <- [-16 .. 16 :: Int]]
      narrow shift = translateMat4 (Vec3 shift (shift / 3) 0)
      wide shift = multiplyMat4
        (translateMat4 (Vec3 (shift / 4) (shift / 5) 0))
        (scaleMat4 (Vec3 (1 / 128) (1 / 128) 1))
  narrowFrusta <- mapM (success . frustum . narrow) offsets
  wideFrusta <- mapM (success . frustum . wide) offsets
  let count = length grid
  printf "%d records per scene, %d distinct views per workload\n" count (length offsets)
  (index, buildNS) <- taken (buildScene grid)
  printf "BVH construction (materialized input): %.3f ms\n" (milliseconds buildNS)
  measure "Narrow view" grid index narrowFrusta
  measure "Entire grid inside" grid index wideFrusta
  (crossingIndex, crossBuildNS) <- taken (buildScene crossing)
  printf "Crossing BVH construction (materialized input): %.3f ms\n" (milliseconds crossBuildNS)
  measure "Every box crosses the near plane" crossing crossingIndex wideFrusta

fixture :: Float -> IO [Part Int]
fixture depth = forM [(column, row) | row <- [0 .. 255], column <- [0 .. 511 :: Int]] $ \(column, row) -> do
  let x = fromIntegral (column - 256) / 4
      y = fromIntegral (row - 128) / 4
      !key = row * 512 + column
  box <- success $ bounds (Vec3 (x - 0.09) (y - 0.09) (depth - 0.01))
                         (Vec3 (x + 0.09) (y + 0.09) (depth + 0.01))
  evaluate (Part box 0 key)

measure :: String -> [Part Int] -> Scene Int -> [Frustum] -> IO ()
measure label parts scene volumes = do
  samples <- forM volumes $ \volume -> do
    (linear, linearNS) <- taken (linearCount volume parts)
    ((!selected, !ranges), queryNS) <- taken (counts volume scene)
    (linearChecksum, linearPayloadNS) <- taken (linearEntries volume parts)
    (rangeChecksum, queryPayloadNS) <- taken (selectedEntries volume scene)
    unless (linear == selected && linearChecksum == rangeChecksum) $
      fail ("Linear and indexed results disagree in " ++ label)
    pure (selected, ranges, linearNS, queryNS, linearPayloadNS, queryPayloadNS)
  let selected = [count | (count, _, _, _, _, _) <- samples]
      ranges = [count | (_, count, _, _, _, _) <- samples]
  putStrLn label
  printf "  Visible records %d, spans %d (medians)\n" (median selected) (median ranges)
  printf "  Select counts: flat %.3f us, BVH %.3f us\n"
    (microseconds (median [time | (_, _, time, _, _, _) <- samples]))
    (microseconds (median [time | (_, _, _, time, _, _) <- samples]))
  printf "  Select and read all visible payloads: flat %.3f us, BVH %.3f us\n"
    (microseconds (median [time | (_, _, _, _, time, _) <- samples]))
    (microseconds (median [time | (_, _, _, _, _, time) <- samples]))

taken :: a -> IO (a, Word64)
taken value = do
  start <- getMonotonicTimeNSec
  evaluated <- evaluate value
  finish <- getMonotonicTimeNSec
  pure (evaluated, finish - start)

linearCount :: Frustum -> [Part Int] -> Int
linearCount volume = Foldable.foldl' count 0
  where
    count total part = if classifyBounds volume (partBounds part) == Outside then total else total + 1
{-# NOINLINE linearCount #-}

counts :: Frustum -> Scene Int -> (Int, Int)
counts volume = Foldable.foldl' count (0, 0) . visibleRanges volume allLayers
  where
    count (!total, !runs) range =
      let !nextTotal = total + rangeCount range
          !nextRuns = runs + 1
      in (nextTotal, nextRuns)
{-# NOINLINE counts #-}

linearEntries :: Frustum -> [Part Int] -> Int
linearEntries volume = Foldable.foldl' add 0
  where
    add total part = if classifyBounds volume (partBounds part) == Outside
      then total else total + partPayload part
{-# NOINLINE linearEntries #-}

selectedEntries :: Frustum -> Scene Int -> Int
selectedEntries volume = Foldable.foldl' add 0 . concatMap rangeParts . visibleRanges volume allLayers
  where
    add total part = total + partPayload part
{-# NOINLINE selectedEntries #-}

median :: Ord a => [a] -> a
median values = case drop (length values `quot` 2) (sort values) of
  value:_ -> value
  [] -> error "A benchmark workload needs at least one sample"

microseconds, milliseconds :: Word64 -> Double
microseconds time = fromIntegral time / 1000
milliseconds time = fromIntegral time / 1000000

success :: Show error => Either error a -> IO a
success = either (fail . show) pure

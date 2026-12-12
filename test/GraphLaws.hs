module Main (main) where

import Control.Monad (forM_, unless)
import Data.Bits (testBit)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import GameIO.Graphics.Graph
import System.Exit (die)

type Name = Int
type Texture = (Slot Bool, Attachment)
type Body = (Name, [Texture])
type Plan = Schedule Name Bool Texture Body

assert :: String -> Bool -> IO ()
assert label condition = unless condition (die label)

main :: IO ()
main = do
  forM_ [0 .. (2 ^ (15 :: Int) - 1 :: Int)] exercise
  let stage k xs = Stage k False (body k xs)
      plan ss = compile Reuse ss False (body 0 [1])
      expect label e = either (assert label . (== e)) (const (die label))
  expect "duplicate" (DuplicateStage 1) (plan [stage 1 [], stage 1 []])
  expect "missing root" (MissingStage Nothing 1) (plan [])
  expect "missing read" (MissingStage (Just 1) 2) (plan [stage 1 [2]])
  expect "self" (DependencyCycle (1 :| [1])) (plan [stage 1 [1]])
  expect "cycle" (DependencyCycle (2 :| [3, 2])) (plan [stage 1 [2], stage 2 [3], stage 3 [2]])
  p <- either (die . show) pure (plan [stage 1 [], stage 8 [9], stage 9 [8]])
  assert "cull before checking reads" (discarded p == [8,9])
  assert "missing storage" (case run (\_ _ -> Nothing) p of
    Left (MissingStorage _ Colour) -> True
    _ -> False)
  putStrLn "32,768 dependency graphs, both allocation policies, reference images and rejection cases passed"

-- Each edge samples both attachments, including a repeated colour read.
-- The schedule must declare it once, but evaluate it as often as requested.
body :: Name -> [Name] -> Recipe Name Texture Body
body k refs = (,) k <$> traverse (uncurry sample) (requests refs)

requests :: [Name] -> [(Name, Attachment)]
requests refs = [(r, a) | r <- refs, a <- [Colour, Depth, Colour]]

exercise :: Int -> IO ()
exercise bits = do
  let refs k = [j | j <- [0 .. k - 1], testBit bits (k * (k - 1) `div` 2 + j)]
      keys = [0..4]
      stage k = Stage k (odd k) (body k (refs k))
      live k = S.insert k (S.unions (map live (refs k)))
      expected = S.toAscList (live 5)
      context msg = "graph " ++ show bits ++ " " ++ msg
      build policy order = compile policy (map stage order) True (body 5 (refs 5))
      verify policy = do
        p <- either (die . show) pure (build policy (reverse keys))
        q <- either (die . show) pure (build policy keys)
        assert (context "order invariance") (steps p == steps q)
        assert (context "reachability") (sort (map (maybe 5 id . stepName) (steps p)) == expected)
        assert (context "discarded") (discarded p == filter (`notElem` expected) keys)
        checkPlayback context refs p
        pure p
  distinct <- verify Distinct
  reused <- verify Reuse
  assert (context "distinct") (length (slots distinct) == length expected)
  forM_ [False, True] $ \format -> do
    let events = steps reused
        count t = length [() | s <- events, let Slot d _ = stepSlot s,
                               d == format, stepIndex s <= t, lastReader s >= t]
        peak = maximum (0 : map (count . stepIndex) events)
    assert (context "minimum number of slots")
      (peak == length [() | Slot d _ <- slots reused, d == format])

-- Write the producer's identity to each simulated image and read it back via
-- the real slot assignment. This catches both a wrong key and a premature reuse.
checkPlayback :: (String -> String) -> (Int -> [Int]) -> Plan -> IO ()
checkPlayback context refs p = do
  (work, result) <- either (die . show) pure (run (\s a -> Just (s,a)) p)
  let go _ [] = pure ()
      go images ((dest@(Slot fmt _), (k, inputs)):rest) = do
        assert (context "storage descriptor") (fmt == odd k)
        assert (context "read/write alias") (dest `notElem` map fst inputs)
        let observed = traverse (\(s,a) -> (,a) <$> M.lookup s images) inputs
        assert (context "deleted or wrong image") (observed == Just (requests (refs k)))
        go (M.insert dest k images) rest
  go M.empty (work ++ [(outputSlot p, result)])

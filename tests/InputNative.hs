{-# LANGUAGE ForeignFunctionInterface #-}

module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (try)
import Control.Monad (replicateM_, unless, void)
import Data.Int (Int32)
import Data.Maybe (mapMaybe)
import Data.Word (Word32, Word64)
import Foreign.Ptr (IntPtr (..), Ptr, WordPtr (..))
import GameIO.Platform
import GHC.Clock (getMonotonicTimeNSec)
import Text.Printf (printf)

main :: IO ()
main = withWindowVisibility False config $ \first ->
  withWindowVisibility False config $ \second ->
    withDeferredWindow config $ \deferred -> do
      firstHandle <- nativeWindowHandle first
      secondHandle <- nativeWindowHandle second
      deferredHandle <- nativeWindowHandle deferred
      mapM_ (void . pollWindowEventsObserved) [first, second, deferred]

      showWindow first
      mapM_ inactive [firstHandle, secondHandle, deferredHandle]
      mapM_ cannotCapture [first, second, deferred]
      mapM_ inactiveGamepads [first, second, deferred]
      rightThread first

      postClose firstHandle
      postClose secondHandle
      threadDelay 90000
      resizeWindow first 179 113
      firstEvents <- pollWindowEventsObserved first
      let firstReceived = map observedWindowEvent firstEvents
      case firstEvents of
        [sized, closed] -> do
          check "synchronous resize has receipt only"
            (windowEvent (observedWindowEvent sized) == WindowResized 179 113
              && observedQueueTiming sized == Nothing)
          check "an older queue estimate respects causality in replay"
            (windowEventTimeNSec (replayWindowEvent closed) == windowEventTimeNSec (observedWindowEvent sized))
        _ -> fail ("unexpected resize and close observations: " ++ show firstReceived)
      _ <- queuedDelay firstEvents

      beforeSecondPoll <- getMonotonicTimeNSec
      secondEvents <- pollWindowEventsObserved second
      check "one offscreen pump does not dispatch another window's posted messages"
        (all ((>= beforeSecondPoll) . windowEventTimeNSec . observedWindowEvent) secondEvents)
      secondDelay <- queuedDelay secondEvents
      check "an idle inbox uses the queue estimate for replay"
        (all (\event -> windowEventTimeNSec (replayWindowEvent event) <
          windowEventTimeNSec (observedWindowEvent event)) secondEvents)

      postClose firstHandle
      check "legacy observations of another window are separate"
        . null =<< pollWindowEventsStamped second
      stamped <- pollWindowEventsStamped first
      check "legacy stamped pump sees the same close request" (map windowEvent stamped == [CloseRequested])
      postClose firstHandle
      check "legacy plain pump sees the same close request" . (== [CloseRequested]) =<< pollWindowEvents first

      postClose secondHandle
      check "the interactive pump returns only its own events" . null =<< pollWindowEventsObserved deferred
      sibling <- pollWindowEventsObserved second
      check "a shared thread still stamps the destination window"
        (length sibling == 1 && length (estimates sibling) == 1)

      let burstSize = 5000
      replicateM_ burstSize (postClose firstHandle)
      start <- getMonotonicTimeNSec
      burst <- pollWindowEventsObserved first
      let received = map observedWindowEvent burst
          payloads = map windowEvent received
      check "the pump drains every queued close exactly once" (payloads == replicate burstSize CloseRequested)
      check "receive and replay stamps both have strict dispatch order"
        (strictlyIncreasing (map windowEventSequence received)
          && nondecreasing (map windowEventTimeNSec received)
          && nondecreasing (map (windowEventTimeNSec . replayWindowEvent) burst))
      check "every queued message carries its original time" (length (estimates burst) == burstSize)
      end <- getMonotonicTimeNSec
      printf "Verified hidden Win32 windows. Queue delay %.1f ms. Drained %d lifecycle messages in %.1f ms.\n"
        (ms secondDelay) burstSize (ms (end - start))

      postQuitMessage 0
      closing <- traverse pollWindowEventsObserved [first, second, deferred]
      check "thread quit reaches every window once"
        (all ((== [CloseRequested]) . map (windowEvent . observedWindowEvent)) closing)
  where
    config = WindowConfig "Game IO input verification" 160 96
    ms nanoseconds = fromIntegral nanoseconds / (1000000 :: Double)

queuedDelay :: [ObservedWindowEvent] -> IO Word64
queuedDelay events = case [event | event <- events, windowEvent (observedWindowEvent event) == CloseRequested] of
  [event] -> case observedQueueTiming event >>= queueEstimatedNSec of
    Just estimate -> do
      let receipt = windowEventTimeNSec (observedWindowEvent event)
      check "a stalled pump can measure waiting time independently of receipt" (estimate + 45000000 <= receipt)
      pure (receipt - estimate)
    Nothing -> fail "close request did not have an estimated queue time"
  _ -> fail ("expected one close request: " ++ show events)

estimates :: [ObservedWindowEvent] -> [Word64]
estimates = mapMaybe ((>>= queueEstimatedNSec) . observedQueueTiming)

strictlyIncreasing :: Ord a => [a] -> Bool
strictlyIncreasing values = and (zipWith (<) values (drop 1 values))

nondecreasing :: Ord a => [a] -> Bool
nondecreasing values = and (zipWith (<=) values (drop 1 values))

inactive :: Ptr () -> IO ()
inactive hwnd = do
  visible <- isWindowVisible hwnd
  foreground <- getForegroundWindow
  check "offscreen and deferred windows stay hidden and inactive" (visible == 0 && foreground /= hwnd)

cannotCapture :: Window -> IO ()
cannotCapture window = do
  setRelativePointerMode window True
  relative <- windowRelativePointerMode window
  setPointerCapture window True
  drag <- windowPointerCaptured window
  setPointerVisible window False
  check "inactive windows cannot acquire the pointer" (not (relative || drag))

inactiveGamepads :: Window -> IO ()
inactiveGamepads window = do
  setGamepadInput window True
  setGamepadInput window True
  events <- pollWindowEvents window
  setGamepadInput window False
  cancelled <- pollWindowEvents window
  check "hidden windows neither receive nor cancel foreground gamepads"
    (null [() | WindowGamepad{} <- events ++ cancelled])

rightThread :: Window -> IO ()
rightThread window = do
  result <- newEmptyMVar
  _ <- forkIO (try (pollWindowEventsObserved window) >>= putMVar result)
  checked <- takeMVar result
  check "polling remains bound to the Win32 owner thread" (checked == Left WrongWindowThread)
  padResult <- newEmptyMVar
  _ <- forkIO (try (setGamepadInput window True) >>= putMVar padResult)
  padChecked <- takeMVar padResult
  check "gamepad opt-in belongs to the owner thread" (padChecked == Left WrongWindowThread)

check :: String -> Bool -> IO ()
check problem ok = unless ok (fail problem)

-- WM_CLOSE is a lifecycle message for this process's private HWND.
postClose :: Ptr () -> IO ()
postClose hwnd = postMessage hwnd 0x0010 0 0 >>= check "PostMessageW (WM_CLOSE)" . (/= 0)

foreign import ccall unsafe "PostMessageW" postMessage :: Ptr () -> Word32 -> WordPtr -> IntPtr -> IO Int32
foreign import ccall unsafe "IsWindowVisible" isWindowVisible :: Ptr () -> IO Int32
foreign import ccall unsafe "GetForegroundWindow" getForegroundWindow :: IO (Ptr ())
foreign import ccall unsafe "PostQuitMessage" postQuitMessage :: Int32 -> IO ()

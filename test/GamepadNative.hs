module Main (main) where

import Control.Monad (forM_, unless)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Foreign
import GameIO.Input
import GameIO.Platform.XInput qualified as X

main :: IO ()
main = do
  layout
  discovery
  -- Only count attached devices. Never log controls or request vibration.
  slots <- traverse X.readSlot [Pad1 .. Pad4]
  states <- either (fail . ("XInputGetState failed: " ++) . show) pure (sequence slots)
  putStrLn ("XInput layout and hotplug passed. Connected slots: " ++ show (length (filter isJust states)))

layout :: IO ()
layout = allocaBytesAligned 16 4 $ \p -> do
  -- Little-endian XINPUT_STATE with reserved button bits set, distinct
  -- trigger values, both signed endpoints and deliberately asymmetric axes.
  pokeArray p [42,0,0,0, 0x11,0xae, 30,255, 0,128, 255,127, 0,255, 1,0]
  s <- X.peekSample p
  check "signed axes, independent triggers, reserved bits"
    (s == padSample [PadUp,PadStart,PadRB,PadB,PadY] (-32768,32767) (-256,1) 30 255)
  fillBytes p 0 16
  forM_ (zip [0..15] [ [PadUp],[PadDown],[PadLeft],[PadRight],[PadStart],[PadBack]
                      , [PadLS],[PadRS],[PadLB],[PadRB],[],[],[PadA],[PadB],[PadX],[PadY] ]) $
    \(i,buttons) -> do
      pokeByteOff p 4 (bit i :: Word16)
      decoded <- X.peekSample p
      check ("button bit " ++ show i) (decoded == padSample buttons (0,0) (0,0) 0 0)

discovery :: IO ()
discovery = do
  let run now tracker responses expectedSlots expectedEvents = do
        called <- newIORef []
        let device slot = do
              modifyIORef' called (slot:)
              pure (maybe (Right Nothing) id (lookup slot responses))
        (next, events) <- X.poll device now tracker
        seen <- reverse <$> readIORef called
        check ("polled slots at " ++ show now) (seen == expectedSlots)
        check ("ordered snapshots at " ++ show now) (events == expectedEvents)
        pure next
      allSlots = [Pad1 .. Pad4]
      active slot sample = (slot,Right (Just sample))
      here slot sample = WindowGamepad slot (Just sample)
      gone slot = WindowGamepad slot Nothing
      held = padSample [PadA] (0,23000) (0,0) 0 0
  empty <- run 42 X.initial [] allSlots []
  idle <- run 1041 empty [] [] []
  pads <- run 1042 idle [active Pad4 held, active Pad2 neutralSample] allSlots
    [here Pad2 neutralSample, here Pad4 held]
  check "disable cancels both slots in order" (X.disconnect pads == [gone Pad2, gone Pad4])
  same <- run 1043 pads [active Pad2 neutralSample,active Pad4 held] [Pad2,Pad4] []
  changed <- run 1044 same [active Pad2 held] [Pad2,Pad4] [here Pad2 held,gone Pad4]
  failed <- run 1045 changed [(Pad2,Left 5)] [Pad2] [gone Pad2]
  _ <- run 2042 failed [active Pad4 held] allSlots [here Pad4 held]
  pure ()

check :: String -> Bool -> IO ()
check name condition = unless condition (fail name)

{-# LANGUAGE ForeignFunctionInterface #-}

-- | Windows x64 polling, isolated from calibration, focus and gameplay.
module GameIO.Platform.XInput
  ( Tracker, initial, disconnect, poll, readSlot, peekSample
  ) where

import Control.Monad (foldM)
import Data.Map.Strict qualified as Map
import Foreign
import GameIO.Input.Event (WindowEvent (WindowGamepad))
import GameIO.Input.Gamepad

-- A missing slot can cost much more to query than a connected controller.
-- Keep the clock in milliseconds, matching GetTickCount64.
data Tracker = Tracker !(Maybe Word64) !(Map.Map PadSlot PadSample)

initial :: Tracker
initial = Tracker Nothing Map.empty

disconnect :: Tracker -> [WindowEvent]
disconnect (Tracker _ pads) = [WindowGamepad slot Nothing | slot <- Map.keys pads]

-- | Sample active players on every pump. Check empty slots at most once
-- per second, including when all controllers have been unplugged.
poll :: (PadSlot -> IO (Either Word32 (Maybe PadSample)))
     -> Word64 -> Tracker -> IO (Tracker, [WindowEvent])
poll readState now (Tracker lastScan old)
  | not scan && Map.null old = pure (Tracker lastScan old, [])
  | otherwise = do
      (pads, changes) <- foldM check (old, []) slots
      pure (Tracker (if scan then Just now else lastScan) pads, reverse changes)
  where
    scan = maybe True (\t -> now - t >= 1000) lastScan
    slots = if scan then [minBound..maxBound] else Map.keys old
    check result@(pads, changes) slot = do
      -- Even an unexpected driver error must immediately cancel held input.
      current <- either (const Nothing) id <$> readState slot
      let update = maybe (Map.delete slot) (Map.insert slot) current
      pure $ if current == Map.lookup slot old then result
             else (update pads, WindowGamepad slot current : changes)

-- | The return value itself is the error code. Never inspect an unwritten
-- buffer. A device can disappear between any two reads.
readSlot :: PadSlot -> IO (Either Word32 (Maybe PadSample))
readSlot slot = allocaBytesAligned 16 4 $ \p -> do
  code <- xInputGetState (fromIntegral (fromEnum slot)) p
  case code of
    0 -> Right . Just <$> peekSample p
    1167 -> pure (Right Nothing)  -- ERROR_DEVICE_NOT_CONNECTED
    _ -> pure (Left code)

-- XINPUT_STATE contains a DWORD packet number then XINPUT_GAMEPAD.
-- Compare the actual controls, ignoring the packet and reserved button bits.
peekSample :: Ptr Word8 -> IO PadSample
peekSample p = do
  flags <- peekByteOff p 4 :: IO Word16
  let buttons = [b | (n,b) <- bits, testBit flags n]
      stick i = (,) <$> peekByteOff p i <*> peekByteOff p (i+2)
  padSample buttons <$> stick 8 <*> stick 12 <*> peekByteOff p 6 <*> peekByteOff p 7
  where
    bits = [(0,PadUp),(1,PadDown),(2,PadLeft),(3,PadRight)
           ,(4,PadStart),(5,PadBack),(6,PadLS),(7,PadRS),(8,PadLB),(9,PadRB)
           ,(12,PadA),(13,PadB),(14,PadX),(15,PadY)]

foreign import ccall safe "XInputGetState"
  xInputGetState :: Word32 -> Ptr Word8 -> IO Word32

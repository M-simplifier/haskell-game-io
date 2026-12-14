module GameIO.Input.Event
  ( WindowEvent (..)
  , KeyMessage (..)
  , PointerButton (..)
  , TimedWindowEvent (..)
  , HostStamp (..)
  , eventStamp
  , QueueTiming
  , queueTimeMSec
  , queueEstimatedNSec
  , unwrapQueueTimeMSec
  , estimateQueueTiming
  , ObservedWindowEvent
  , observeWindowEvent
  , observedWindowEvent
  , observedQueueTiming
  , replayWindowEvent
  ) where

import Data.Word (Word16, Word32, Word64)
import GameIO.Input.Gamepad (PadSample, PadSlot)

data PointerButton
  = PointerLeft | PointerMiddle | PointerRight | PointerX1 | PointerX2
  deriving (Eq, Ord, Show)

data KeyMessage = KeyMessage
  { keyVirtual :: !Word32
  , keyScanCode :: !Word32
  , keyExtended :: !Bool
  , keyDown :: !Bool
  , keyRepeated :: !Bool
  } deriving (Eq, Show)

-- | Pointer positions use client pixels. Wheel deltas are the signed native
-- units, including fractions of a detent. 'WindowPointerWheel' holds the
-- horizontal and vertical deltas followed by the client position. Text units
-- are UTF-16.
data WindowEvent
  = CloseRequested
  | WindowResized !Int !Int
  | WindowFocusChanged !Bool
  | WindowKeyChanged !KeyMessage
  | WindowTextCodeUnit !Word16
  | WindowComposition !String
  | WindowCompositionEnded
  | WindowPointerMoved !Int !Int
  | WindowPointerDelta !Int !Int
  | WindowPointerButton !PointerButton !Bool !Int !Int
  | WindowPointerWheel !Int !Int !Int !Int
  | WindowPointerCaptureLost
  | WindowGamepad !PadSlot !(Maybe PadSample)
  deriving (Eq, Show)

data TimedWindowEvent = TimedWindowEvent
  { windowEventTimeNSec :: !Word64
  , windowEventSequence :: !Word64
  , windowEvent :: !WindowEvent
  } deriving (Eq, Show)

-- | The sequence breaks ties within one monotonic clock reading.
data HostStamp = HostStamp !Word64 !Word64 deriving (Eq, Ord, Show)

eventStamp :: TimedWindowEvent -> HostStamp
eventStamp item = HostStamp (windowEventTimeNSec item) (windowEventSequence item)

-- | A Win32 message queue clock reading and its projection onto the host
-- monotonic clock. The projection has the precision of the Windows tick clock.
data QueueTiming = QueueTiming !Word32 !(Maybe Word64)
  deriving (Eq, Show)

-- | Original 32-bit millisecond value, including its native rollover.
queueTimeMSec :: QueueTiming -> Word32
queueTimeMSec (QueueTiming milliseconds _) = milliseconds

queueEstimatedNSec :: QueueTiming -> Maybe Word64
queueEstimatedNSec (QueueTiming _ estimated) = estimated

-- | Recover the most recent uptime for a posted DWORD. A message may have
-- waited up to half a revolution of the 32-bit clock.
unwrapQueueTimeMSec :: Word32 -> Word64 -> Maybe Word64
unwrapQueueTimeMSec postedAt uptime
  | elapsed < 0x80000000 && fromIntegral elapsed <= uptime = Just (uptime - fromIntegral elapsed)
  | otherwise = Nothing
  where
    elapsed = fromIntegral uptime - postedAt

-- | Project the posted DWORD using a contemporaneous uptime and host clock
-- sample.
estimateQueueTiming :: Word32 -> Word64 -> Word64 -> QueueTiming
estimateQueueTiming postedAt uptime host = QueueTiming postedAt $ do
  postedUptime <- unwrapQueueTimeMSec postedAt uptime
  let elapsedNSec = (uptime - postedUptime) * 1000000
  if elapsedNSec <= host then Just (host - elapsedNSec) else Nothing

data ObservedWindowEvent = ObservedWindowEvent
  !TimedWindowEvent !(Maybe QueueTiming) !Word64
  deriving (Eq, Show)

-- | Give an event an occurrence time for an ordered replay stream. Thread the
-- previous replay time through the stream (zero for the first event). A queue
-- estimate can preserve time spent waiting in the pump, subject to the
-- preceding event's time and the current event's receipt time.
observeWindowEvent :: Word64 -> TimedWindowEvent -> Maybe QueueTiming -> ObservedWindowEvent
observeWindowEvent previous received queued =
  ObservedWindowEvent received queued (min receivedAt (max previous occurrence))
  where
    receivedAt = windowEventTimeNSec received
    occurrence = maybe receivedAt id (queued >>= queueEstimatedNSec)

-- | High-resolution monotonic receipt stamp and the window's dispatch sequence.
observedWindowEvent :: ObservedWindowEvent -> TimedWindowEvent
observedWindowEvent (ObservedWindowEvent received _ _) = received

-- | Queue information exists for messages removed and dispatched by the
-- platform pump. Synchronous callbacks carry only a receipt stamp.
observedQueueTiming :: ObservedWindowEvent -> Maybe QueueTiming
observedQueueTiming (ObservedWindowEvent _ queued _) = queued

-- | Candidate occurrence time and original dispatch sequence. Replay records
-- the simulation tick that consumes it.
replayWindowEvent :: ObservedWindowEvent -> TimedWindowEvent
replayWindowEvent (ObservedWindowEvent received _ occurrence) =
  received {windowEventTimeNSec = occurrence}

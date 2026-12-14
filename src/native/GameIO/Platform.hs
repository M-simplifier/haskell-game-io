module GameIO.Platform
  ( Window
  , WindowConfig(..)
  , WindowEvent(..)
  , TimedWindowEvent(..)
  , ObservedWindowEvent
  , observedWindowEvent
  , observedQueueTiming
  , replayWindowEvent
  , QueueTiming
  , queueTimeMSec
  , queueEstimatedNSec
  , KeyMessage(..)
  , PointerButton(..)
  , PlatformError(..)
  , withWindow
  , withWindowVisibility
  , withDeferredWindow
  , showWindow
  , nativeWindowHandle
  , windowFramebufferSize
  , pollWindowEvents
  , pollWindowEventsStamped
  , pollWindowEventsObserved
  , setGamepadInput
  , resizeWindow
  , setWindowMinimumSize
  , setPointerCapture
  , windowPointerCaptured
  , setPointerVisible
  , setRelativePointerMode
  , windowRelativePointerMode
  ) where

import Foreign.Ptr (Ptr)
import GameIO.Input.Event
  ( QueueTiming, observedQueueTiming, observedWindowEvent
  , queueEstimatedNSec, queueTimeMSec, replayWindowEvent
  )
import GameIO.Platform.Win32

-- | Borrow the Win32 HWND on its owning thread, within the window scope.
nativeWindowHandle :: Window -> IO (Ptr ())
nativeWindowHandle window = assertWindowThread window >> pure (snd (windowHandles window))

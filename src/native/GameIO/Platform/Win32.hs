{-# LANGUAGE ForeignFunctionInterface #-}

module GameIO.Platform.Win32
  ( Window
  , WindowConfig(..)
  , WindowEvent(..)
  , TimedWindowEvent(..)
  , ObservedWindowEvent
  , KeyMessage(..)
  , PointerButton(..)
  , PlatformError(..)
  , withWindow
  , withWindowVisibility
  , withDeferredWindow
  , showWindow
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
  , windowHandles
  , assertWindowThread
  , withWindowRenderer
  , retainNativeWindow
  ) where

import Control.Concurrent (runInBoundThread)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, withMVar)
import Control.Exception
  ( Exception, SomeException, bracket, catch, finally, mask, mask_
  , onException, throwIO
  )
import Control.Monad (unless, void, when)
import Data.Char (ord)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Foreign hiding (void)
import GameIO.Input.Event
import GameIO.Platform.XInput qualified as XInput
import GHC.Clock (getMonotonicTimeNSec)
import System.IO.Unsafe (unsafePerformIO)

type Handle = Ptr ()
type WinBool = Int32
type LResult = IntPtr
type WindowProc = Handle -> Word32 -> WordPtr -> IntPtr -> IO LResult

data WindowConfig = WindowConfig
  { windowTitle :: String
  , windowWidth :: Int
  , windowHeight :: Int
  } deriving (Eq, Show)

data PlatformError
  = InvalidWindowSize !Int !Int
  | InvalidWindowTitle
  | WrongWindowThread
  | WindowClosed
  | WindowRendererInUse
  | WindowNativeWorkUnconfirmed
  | Win32Failed !String !Word32
  deriving (Eq, Show)

instance Exception PlatformError

data QueueClock = QueueClock !Word32 !Word64 !Word64
data PostedMessage = PostedMessage !Handle !Word32 !WordPtr !IntPtr !QueueClock

data MessagePump = MessagePump
  { postedMessage :: !(IORef (Maybe PostedMessage))
  , pumpWindows :: !(IORef [(Handle, Inbox)])
  }

-- Only opening and closing a window use the registry lock. Dispatch, including
-- reentrant callbacks and pumps shared by nested window scopes, is thread-local.
{-# NOINLINE threadPumps #-}
threadPumps :: MVar [(Word32, (Int, MessagePump))]
threadPumps = unsafePerformIO (newMVar [])

withThreadPump :: Word32 -> (MessagePump -> IO a) -> IO a
withThreadPump thread = bracket acquire (const release)
  where
    acquire = modifyMVar threadPumps $ \pumps -> case lookup thread pumps of
      Just (count, pump) -> pure (entry (count + 1) pump : others pumps, pump)
      Nothing -> do
        pump <- MessagePump <$> newIORef Nothing <*> newIORef []
        pure (entry 1 pump : pumps, pump)
    release = modifyMVar_ threadPumps $ \pumps -> pure $ case lookup thread pumps of
      Just (count, pump) | count > 1 -> entry (count - 1) pump : others pumps
      _ -> others pumps
    entry count pump = (thread, (count, pump))
    others = filter ((/= thread) . fst)

data EventQueue = EventQueue !Word64 !Word64 ![ObservedWindowEvent]

data Inbox = Inbox
  { inboxEvents :: !(IORef EventQueue)
  , inboxFailure :: !(IORef (Maybe SomeException))
  , inboxInteractive :: !Bool
  , inboxFocusSince :: !(IORef (Maybe Word64))
  , inboxPointer :: !(IORef (Maybe PointerLease))
  , inboxPointerBoundary :: !(IORef Word64)
  , inboxClip :: !(IORef (Maybe ClipBounds))
  , inboxVisible :: !(IORef Bool)
  , inboxMinimumSize :: !(IORef (Maybe (Int, Int)))
  , inboxGamepads :: !(IORef (Maybe XInput.Tracker))
  }

data Window = Window
  { windowHandle :: !Handle
  , windowInstance :: !Handle
  , windowClass :: !String
  , windowProc :: !(FunPtr WindowProc)
  , windowThread :: !Word32
  , windowPump :: !MessagePump
  , windowInbox :: !Inbox
  , windowLive :: !(IORef Bool)
  , windowClaimed :: !(IORef Bool)
  , windowRetained :: !(IORef Bool)
  }

withWindow :: WindowConfig -> (Window -> IO a) -> IO a
withWindow = withWindowVisibility True

withWindowVisibility :: Bool -> WindowConfig -> (Window -> IO a) -> IO a
withWindowVisibility visible = withWindowMode (if visible then VisibleWindow else OffscreenWindow)

-- | Create an interactive window whose first show is controlled by the caller.
withDeferredWindow :: WindowConfig -> (Window -> IO a) -> IO a
withDeferredWindow = withWindowMode DeferredWindow

data WindowMode = VisibleWindow | DeferredWindow | OffscreenWindow deriving (Eq)

withWindowMode :: WindowMode -> WindowConfig -> (Window -> IO a) -> IO a
withWindowMode mode config use = runInBoundThread $
  bracket (setThreadDpiAwarenessContext perMonitorAwareV2) restoreDpi $ \_ -> do
    thread <- getCurrentThreadId
    withThreadPump thread $ \pump -> bracket (openWindow mode config thread pump) closeWindow use
  where
    restoreDpi previous =
      unless (previous == nullPtr) (void (setThreadDpiAwarenessContext previous))

openWindow :: WindowMode -> WindowConfig -> Word32 -> MessagePump -> IO Window
openWindow mode config thread pump = mask_ $ do
  checkExtent (windowWidth config) (windowHeight config)
  when ('\0' `elem` windowTitle config) (throwIO InvalidWindowTitle)
  instanceHandle <- getModuleHandle nullPtr >>= requireHandle "GetModuleHandleW"
  cursor <- loadCursor nullPtr (wordPtrToPtr idcArrow) >>= requireHandle "LoadCursorW"
  let interactive = mode /= OffscreenWindow
  inbox <- Inbox <$> newIORef (EventQueue 0 0 []) <*> newIORef Nothing <*> pure interactive
    <*> newIORef Nothing <*> newIORef Nothing <*> newIORef 0 <*> newIORef Nothing
    <*> newIORef True <*> newIORef Nothing <*> newIORef Nothing
  live <- newIORef True
  claimed <- newIORef False
  retained <- newIORef False
  callback <- makeWindowProc (dispatch pump inbox)
  let name = "HaskellGameIO." ++ show (ptrToWordPtr (castFunPtrToPtr callback))
  withWideString name $ \namePtr -> do
    register instanceHandle cursor namePtr callback
      `onException` freeHaskellFunPtr callback
    let unregister = unregisterAndFree namePtr instanceHandle callback
    hwnd <- (do
      dpi <- getDpiForSystem
      (width, height) <- adjustedSize dpi (windowWidth config) (windowHeight config)
      withWideString (windowTitle config) $ \titlePtr ->
        createWindowEx (if interactive then 0 else wsExNoActivate) namePtr titlePtr wsOverlappedWindow cwUseDefault cwUseDefault
          width height nullPtr nullPtr instanceHandle nullPtr
          >>= requireHandle "CreateWindowExW") `onException` unregister
    let window = Window hwnd instanceHandle name callback thread pump inbox live claimed retained
    modifyIORef' (pumpWindows pump) ((hwnd, inbox) :)
    (when (mode == VisibleWindow) (showWindow window) >> checkCallback inbox >> pure window)
      `onException` closeWindow window

-- | Show a window prepared with 'withDeferredWindow'. Offscreen windows
-- created with @withWindowVisibility False@ remain offscreen.
showWindow :: Window -> IO ()
showWindow window = do
  assertWindowThread window
  let inbox = windowInbox window
      hwnd = windowHandle window
  when (inboxInteractive inbox) $ do
    void (showWindowNative hwnd swShow)
    resumeFocus inbox hwnd (enqueue inbox Nothing)
    checkCallback inbox

closeWindow :: Window -> IO ()
closeWindow window = mask_ $ do
  assertOwnerThread window
  writeIORef (windowLive window) False
  retained <- readIORef (windowRetained window)
  let hwnd = windowHandle window
  let instanceHandle = windowInstance window
  modifyIORef' (pumpWindows (windowPump window)) (filter ((/= hwnd) . fst))
  -- The class must be unregistered before GHC releases its callable address.
  -- If destruction or unregistration fails, keeping the callback alive is safe.
  let destroy = do
        alive <- isWindow hwnd
        when (alive /= 0) (requireBool "DestroyWindow" =<< destroyWindow hwnd)
  releaseActivePointer (windowInbox window) hwnd
    `finally` unless retained (destroy >> withWideString (windowClass window) (\name ->
      unregisterAndFree name instanceHandle (windowProc window)))

windowHandles :: Window -> (Handle, Handle)
windowHandles window = (windowInstance window, windowHandle window)

assertWindowThread :: Window -> IO ()
assertWindowThread window = do
  assertOwnerThread window
  live <- readIORef (windowLive window)
  unless live (throwIO WindowClosed)
  retained <- readIORef (windowRetained window)
  when retained (throwIO WindowNativeWorkUnconfirmed)

assertOwnerThread :: Window -> IO ()
assertOwnerThread window = do
  thread <- getCurrentThreadId
  unless (thread == windowThread window) (throwIO WrongWindowThread)

retainNativeWindow :: Window -> IO ()
retainNativeWindow window = writeIORef (windowRetained window) True

withWindowRenderer :: Window -> IO a -> IO a
withWindowRenderer window use = bracket acquire release (const use)
  where
    acquire = do
      assertWindowThread window
      claimed <- atomicModifyIORef' (windowClaimed window) (\current -> (True, current))
      when claimed (throwIO WindowRendererInUse)
    release () = writeIORef (windowClaimed window) False

windowFramebufferSize :: Window -> IO (Int, Int)
windowFramebufferSize window = do
  assertWindowThread window
  ifM (isIconic (windowHandle window))
    (pure (0, 0))
    (clientSize (windowHandle window))

resizeWindow :: Window -> Int -> Int -> IO ()
resizeWindow window width height = do
  assertWindowThread window
  checkExtent width height
  dpi <- getDpiForWindow (windowHandle window)
  (outerWidth, outerHeight) <- adjustedSize dpi width height
  requireBool "SetWindowPos" =<< setWindowPos (windowHandle window) nullPtr
    0 0 outerWidth outerHeight (swpNoMove .|. swpNoZOrder .|. swpNoActivate)

setWindowMinimumSize :: Window -> Int -> Int -> IO ()
setWindowMinimumSize window width height = do
  assertWindowThread window
  checkExtent width height
  writeIORef (inboxMinimumSize (windowInbox window)) (Just (width, height))

pollWindowEvents :: Window -> IO [WindowEvent]
pollWindowEvents window = map windowEvent <$> pollWindowEventsStamped window

pollWindowEventsStamped :: Window -> IO [TimedWindowEvent]
pollWindowEventsStamped window = map observedWindowEvent <$> pollWindowEventsObserved window

-- | Drain this window's events in dispatch order. A visible window pumps the
-- owning thread's queue, while an offscreen window selects its own messages.
pollWindowEventsObserved :: Window -> IO [ObservedWindowEvent]
pollWindowEventsObserved window = do
  assertWindowThread window
  allocaBytesAligned msgSize 8 pump
  checkCallback inbox
  pollGamepads window
  atomicModifyIORef' (inboxEvents inbox) $ \(EventQueue next latest reversed) ->
    (EventQueue next latest [], reverse reversed)
  where
    inbox = windowInbox window
    loop = windowPump window
    target = if inboxInteractive inbox then nullPtr else windowHandle window
    pump message = do
      pending <- mask_ $ do
        pending <- peekMessage message target 0 0 pmRemove
        when (pending /= 0) (dispatchPosted loop message)
        pure pending
      when (pending /= 0) (pump message)

-- | Opt in once on the window thread. Only a focused interactive window
-- samples controllers. Repeated calls with the same setting do nothing.
-- Disabling queues a disconnect for each controller seen by this window.
setGamepadInput :: Window -> Bool -> IO ()
setGamepadInput window enabled = mask_ $ do
  assertWindowThread window
  let inbox = windowInbox window
      ref = inboxGamepads inbox
  current <- readIORef ref
  case (enabled, current) of
    (True, Nothing) | inboxInteractive inbox -> writeIORef ref (Just XInput.initial)
    (False, Just tracker) -> do
      mapM_ (enqueue inbox Nothing) (XInput.disconnect tracker)
      writeIORef ref Nothing
    _ -> pure ()

pollGamepads :: Window -> IO ()
pollGamepads window = do
  let inbox = windowInbox window
      ref = inboxGamepads inbox
  active <- readIORef ref
  case active of
    Nothing -> pure ()
    Just tracker -> do
      eligible <- inputEligible inbox (windowHandle window)
      (next, events) <- if eligible
        then do
          now <- getTickCount64
          XInput.poll XInput.readSlot now tracker
        else pure (XInput.initial, XInput.disconnect tracker)
      mask_ $ do
        mapM_ (enqueue inbox Nothing) events
        writeIORef ref (Just next)

dispatchPosted :: MessagePump -> Ptr () -> IO ()
dispatchPosted pump message = do
  kind <- peekByteOff message msgMessageOffset
  milliseconds <- peekByteOff message msgTimeOffset
  clock <- QueueClock milliseconds <$> getTickCount64 <*> getMonotonicTimeNSec
  if kind == wmQuit then requestThreadQuit pump clock else do
    hwnd <- peekByteOff message 0
    wParam <- peekByteOff message msgWParamOffset
    lParam <- peekByteOff message msgLParamOffset
    when (keyMessage kind) $ do
      windows <- readIORef (pumpWindows pump)
      allowed <- maybe (pure True) (inputInFocus (Just clock)) (lookup hwnd windows)
      when allowed (void (translateMessage message))
    writeIORef (postedMessage pump) (Just (PostedMessage hwnd kind wParam lParam clock))
    void (dispatchMessage message) `finally` writeIORef (postedMessage pump) Nothing

-- Only the callback for this message may claim its queue time. The slot is
-- empty while any nested callbacks run, including sent focus or size messages.
claimPosted :: MessagePump -> Handle -> Word32 -> WordPtr -> IntPtr -> IO (Maybe QueueClock)
claimPosted pump hwnd kind wParam lParam = do
  expected <- readIORef (postedMessage pump)
  case expected of
    Just (PostedMessage target tag w l clock)
      | target == hwnd && tag == kind && w == wParam && l == lParam -> do
          writeIORef (postedMessage pump) Nothing
          pure (Just clock)
    _ -> pure Nothing

requestThreadQuit :: MessagePump -> QueueClock -> IO ()
requestThreadQuit pump clock = do
  windows <- readIORef (pumpWindows pump)
  mapM_ (\(hwnd, inbox) -> requestClose inbox hwnd (enqueue inbox (Just clock))) windows

data PointerKind = DragPointer | RelativePointer deriving (Eq)
data PointerLease = PointerLease !PointerKind !Bool
data ClipBounds = ClipBounds !Int32 !Int32 !Int32 !Int32 deriving (Eq)

-- | Confinement is available while this window is in the foreground. A
-- request racing with deactivation leaves capture off.
setPointerCapture :: Window -> Bool -> IO ()
setPointerCapture window = setPointerMode window DragPointer

-- | Acquire foreground relative mouse input and hide the confined cursor.
-- Focus or capture loss ends the interval. A fresh request can start another.
setRelativePointerMode :: Window -> Bool -> IO ()
setRelativePointerMode window = setPointerMode window RelativePointer

setPointerMode :: Window -> PointerKind -> Bool -> IO ()
setPointerMode window kind requested = mask_ $ do
  assertWindowThread window
  let inbox = windowInbox window
  let hwnd = windowHandle window
  current <- pointerMode inbox
  if requested && current /= Just kind then do
    releaseActivePointer inbox hwnd
    acquirePointer window kind
  else when (not requested && current == Just kind) (releaseActivePointer inbox hwnd)

windowPointerCaptured :: Window -> IO Bool
windowPointerCaptured window = windowUsesPointerMode window DragPointer

windowRelativePointerMode :: Window -> IO Bool
windowRelativePointerMode window = windowUsesPointerMode window RelativePointer

windowUsesPointerMode :: Window -> PointerKind -> IO Bool
windowUsesPointerMode window kind = do
  assertWindowThread window
  (== Just kind) <$> pointerMode (windowInbox window)

pointerMode :: Inbox -> IO (Maybe PointerKind)
pointerMode inbox = fmap (\(PointerLease kind _) -> kind) <$> readIORef (inboxPointer inbox)

acquirePointer :: Window -> PointerKind -> IO ()
acquirePointer window kind = do
  eligible <- inputEligible inbox hwnd
  available <- if eligible && kind == DragPointer then (== nullPtr) <$> getCapture else pure eligible
  when available $ do
    boundary <- readIORef (inboxPointerBoundary inbox)
    raw <- acquireRawMouse hwnd
    when (raw || kind == DragPointer) $ do
      let lease = PointerLease kind raw
          rollback = releasePointerLease inbox hwnd lease
          eligibleAtBoundary = do
            same <- (== boundary) <$> readIORef (inboxPointerBoundary inbox)
            if same then inputEligible inbox hwnd else pure False
      acquired <- (do
        drained <- if raw then discardQueuedRawMotion window else pure True
        when (kind == RelativePointer) (discardObservedMotion inbox)
        stillEligible <- eligibleAtBoundary
        if not (drained && stillEligible) then pure False else do
          confined <- clipToClient inbox hwnd
          allowed <- eligibleAtBoundary
          if not (confined && allowed) then pure False else do
            captured <- case kind of
              RelativePointer -> pure True
              DragPointer -> void (setCapture hwnd) >> ((== hwnd) <$> getCapture)
            active <- eligibleAtBoundary
            when (active && not captured) (win32Failure "SetCapture")
            when (active && captured) $ do
              when (kind == RelativePointer) (applyPointerVisible False)
              writeIORef (inboxPointer inbox) (Just lease)
            pure (active && captured)
        ) `onException` rollback
      unless acquired rollback
  where
    inbox = windowInbox window
    hwnd = windowHandle window

inputEligible :: Inbox -> Handle -> IO Bool
inputEligible inbox hwnd = do
  focused <- inputInFocus Nothing inbox
  if not focused then pure False else do
    foreground <- getForegroundWindow
    if foreground /= hwnd then pure False else do
      active <- getFocus
      minimized <- isIconic hwnd
      visible <- isWindowVisible hwnd
      enabled <- isWindowEnabled hwnd
      pure (active == hwnd && minimized == 0 && visible /= 0 && enabled /= 0)

-- Old raw packets can still be queued after unregistering the device. Give
-- them to DefWindowProc before activating another lease. A continuously
-- refilling queue may defer acquisition until the next request.
discardQueuedRawMotion :: Window -> IO Bool
discardQueuedRawMotion window = allocaBytesAligned msgSize 8 (drain rawDrainLimit)
  where
    drain 0 _ = pure False
    drain remaining message = do
      pending <- peekMessage message (windowHandle window) wmInput wmInput pmRemove
      if pending == 0 then pure True else do
        dispatchPosted (windowPump window) message
        drain (remaining - 1) message
    rawDrainLimit = 10000 :: Int

discardObservedMotion :: Inbox -> IO ()
discardObservedMotion inbox = modifyIORef' (inboxEvents inbox) $ \(EventQueue next latest events) ->
  EventQueue next latest (filter keep events)
  where
    keep event = case windowEvent (observedWindowEvent event) of
      WindowPointerDelta _ _ -> False
      _ -> True

setPointerVisible :: Window -> Bool -> IO ()
setPointerVisible window visible = do
  assertWindowThread window
  let inbox = windowInbox window
  when (inboxInteractive inbox) $ do
    changed <- atomicModifyIORef' (inboxVisible inbox) (\previous -> (visible, previous /= visible))
    mode <- pointerMode inbox
    -- WM_SETCURSOR also applies the policy when the pointer next moves.
    overClient <- if changed then pointerOverClient (windowHandle window) else pure False
    when (mode /= Nothing || overClient) (applyPointerVisible (visible && mode /= Just RelativePointer))

applyPointerVisible :: Bool -> IO ()
applyPointerVisible visible = do
  cursor <- if visible
    then loadCursor nullPtr (wordPtrToPtr idcArrow) >>= requireHandle "LoadCursorW"
    else pure nullPtr
  void (setCursor cursor)

pointerOverClient :: Handle -> IO Bool
pointerOverClient hwnd = allocaBytesAligned pointSize 8 $ \point -> do
  found <- getCursorPos point
  if found == 0 then pure False else do
    nativePoint <- peekByteOff point 0
    owner <- windowFromPoint nativePoint
    if owner /= hwnd then pure False else do
      mapped <- screenToClient hwnd point
      x <- fromIntegral <$> (peekByteOff point pointX :: IO Int32)
      y <- fromIntegral <$> (peekByteOff point pointY :: IO Int32)
      (width, height) <- clientSize hwnd
      pure (mapped /= 0 && x >= 0 && x < width && y >= 0 && y < height)

dispatch :: MessagePump -> Inbox -> WindowProc
dispatch pump inbox hwnd message wParam lParam =
  mask $ \restore -> do
    queued <- claimPosted pump hwnd message wParam lParam
    restore (process queued) `catch` \exception -> do
      writeIORef (inboxFailure inbox) (Just exception)
      defWindowProc hwnd message wParam lParam
  where
    process queued
      | message == wmClose = requestClose inbox hwnd emit >> pure 0
      | message == wmDestroy = leaveFocus inbox hwnd emit >> useDefault
      | message == wmCancelMode || message == wmEnterMenuLoop || message == wmEnterSizeMove =
          cancelPointer inbox hwnd emit >> useDefault
      | (message == wmShowWindow || message == wmEnable) && wParam == 0 =
          leaveFocus inbox hwnd emit >> useDefault
      | message == wmGetMinMaxInfo = do
          minimumSize <- readIORef (inboxMinimumSize inbox)
          case minimumSize of
            Nothing -> useDefault
            Just (width, height) -> do
              dpi <- getDpiForWindow hwnd
              (outerWidth, outerHeight) <- adjustedSize dpi width height
              let limits = intPtrToPtr lParam
              pokeByteOff limits minMaxMinimumWidth outerWidth
              pokeByteOff limits minMaxMinimumHeight outerHeight
              pure 0
      | message == wmSize = do
          (width, height) <- if wParam == sizeMinimized then pure (0, 0) else clientSize hwnd
          if width == 0 || height == 0 then leaveFocus inbox hwnd emit else do
            reclip
            resumeFocus inbox hwnd emit
          emit (WindowResized width height)
          pure 0
      | message == wmMove = reclip >> useDefault
      | message == wmDpiChanged = do
          let rect = intPtrToPtr lParam
          left <- peekByteOff rect rectLeft
          top <- peekByteOff rect rectTop
          right <- peekByteOff rect rectRight
          bottom <- peekByteOff rect rectBottom
          requireBool "SetWindowPos (WM_DPICHANGED)" =<< setWindowPos hwnd nullPtr
            left top (right - left) (bottom - top) (swpNoZOrder .|. swpNoActivate)
          pure 0
      | message == wmSetFocus = enterFocus inbox emit >> pure 0
      | message == wmActivate =
          if lowWord wParam == 0 || (wParam `shiftR` 16) .&. 0xffff /= 0 then
            leaveFocus inbox hwnd emit >> useDefault
          else do
            result <- useDefault
            resumeFocus inbox hwnd emit
            pure result
      | message == wmKillFocus = leaveFocus inbox hwnd emit >> pure 0
      | message == wmCaptureChanged = do
          mode <- pointerMode inbox
          when (mode == Just DragPointer && intPtrToPtr lParam /= hwnd) (cancelPointer inbox hwnd emit)
          pure 0
      | message == wmSetCursor && lowWord lParam == htClient && inboxInteractive inbox = do
          visible <- readIORef (inboxVisible inbox)
          mode <- pointerMode inbox
          if visible && mode /= Just RelativePointer then useDefault else setCursor nullPtr >> pure 1
      | message == wmInput = do
          when (wParam .&. 0xff == 0) (whenFocused (rawMotion inbox lParam emit))
          useDefault
      | keyMessage message = do
          allowed <- inputInFocus queued inbox
          if not allowed then pure 0 else do
            emit keyEvent
            if message == wmSysKeyDown || message == wmSysKeyUp then useDefault else pure 0
      | message == wmChar = whenFocused (emit (WindowTextCodeUnit (fromIntegral wParam))) >> pure 0
      | message == wmMouseMove = when (inboxInteractive inbox) (emit (WindowPointerMoved x y)) >> pure 0
      | Just (button, down) <- mouseButton message wParam = do
          whenFocused (emit (WindowPointerButton button down x y))
          pure (if button == PointerX1 || button == PointerX2 then 1 else 0)
      | message == wmMouseWheel || message == wmMouseHWheel = do
          whenFocused $ do
            (clientX, clientY) <- screenPoint hwnd x y
            let delta = signedHighWord wParam
            let (horizontal, vertical) = if message == wmMouseWheel then (0, delta) else (delta, 0)
            emit (WindowPointerWheel horizontal vertical clientX clientY)
          pure 0
      | otherwise = useDefault
      where
        emit = enqueue inbox queued
        whenFocused action = inputInFocus queued inbox >>= \allowed -> when allowed action
        reclip = do
          mode <- pointerMode inbox
          when (mode /= Nothing) $ do
            boundary <- readIORef (inboxPointerBoundary inbox)
            clipped <- clipToClient inbox hwnd
            stayedActive <- (== boundary) <$> readIORef (inboxPointerBoundary inbox)
            if stayedActive then unless clipped (cancelPointer inbox hwnd emit) else
              releaseOwnedClip inbox hwnd
    useDefault = defWindowProc hwnd message wParam lParam
    x = fromIntegral (fromIntegral lParam :: Int16)
    y = signedHighWord lParam
    keyEvent = WindowKeyChanged KeyMessage
      { keyVirtual = fromIntegral wParam
      , keyScanCode = fromIntegral ((lParam `shiftR` 16) .&. 0xff)
      , keyExtended = testBit lParam 24
      , keyDown = message == wmKeyDown || message == wmSysKeyDown
      , keyRepeated = (message == wmKeyDown || message == wmSysKeyDown) && testBit lParam 30
      }

keyMessage :: Word32 -> Bool
keyMessage message = message == wmKeyDown || message == wmKeyUp || message == wmSysKeyDown || message == wmSysKeyUp

inputInFocus :: Maybe QueueClock -> Inbox -> IO Bool
inputInFocus queued inbox = do
  focus <- readIORef (inboxFocusSince inbox)
  pure $ case focus of
    Nothing -> False
    Just gained -> case queued of
      Nothing -> True
      Just (QueueClock posted uptime _) -> maybe True (>= gained) (unwrapQueueTimeMSec posted uptime)

enterFocus :: Inbox -> (WindowEvent -> IO ()) -> IO ()
enterFocus inbox emit = when (inboxInteractive inbox) $ do
  focus <- readIORef (inboxFocusSince inbox)
  when (focus == Nothing) $ do
    now <- getTickCount64
    writeIORef (inboxFocusSince inbox) (Just now)
    emit (WindowFocusChanged True)

resumeFocus :: Inbox -> Handle -> (WindowEvent -> IO ()) -> IO ()
resumeFocus inbox hwnd emit = when (inboxInteractive inbox) $ do
  current <- getFocus
  minimized <- isIconic hwnd
  foreground <- getForegroundWindow
  when (current == hwnd && foreground == hwnd && minimized == 0) (enterFocus inbox emit)

leaveFocus :: Inbox -> Handle -> (WindowEvent -> IO ()) -> IO ()
leaveFocus inbox hwnd emit = do
  focus <- atomicModifyIORef' (inboxFocusSince inbox) (\current -> (Nothing, current))
  modifyIORef' (inboxGamepads inbox) (fmap (const XInput.initial))
  cancelPointer inbox hwnd emit `finally`
    when (focus /= Nothing) (emit (WindowFocusChanged False))

cancelPointer :: Inbox -> Handle -> (WindowEvent -> IO ()) -> IO ()
cancelPointer inbox hwnd emit = do
  modifyIORef' (inboxPointerBoundary inbox) (+ 1)
  mode <- pointerMode inbox
  when (mode /= Nothing) $
    releaseActivePointer inbox hwnd `finally` emit WindowPointerCaptureLost

requestClose :: Inbox -> Handle -> (WindowEvent -> IO ()) -> IO ()
requestClose inbox hwnd emit = cancelPointer inbox hwnd emit `finally` emit CloseRequested

mouseButton :: Word32 -> WordPtr -> Maybe (PointerButton, Bool)
mouseButton message wParam
  | message == wmLeftDown = Just (PointerLeft, True)
  | message == wmLeftUp = Just (PointerLeft, False)
  | message == wmRightDown = Just (PointerRight, True)
  | message == wmRightUp = Just (PointerRight, False)
  | message == wmMiddleDown = Just (PointerMiddle, True)
  | message == wmMiddleUp = Just (PointerMiddle, False)
  | message == wmXDown = Just (xButton, True)
  | message == wmXUp = Just (xButton, False)
  | otherwise = Nothing
  where
    xButton = if signedHighWord wParam == 1 then PointerX1 else PointerX2

enqueue :: Inbox -> Maybe QueueClock -> WindowEvent -> IO ()
enqueue inbox queued event = do
  time <- getMonotonicTimeNSec
  let !timing = estimate <$> queued
  atomicModifyIORef' (inboxEvents inbox) $ \(EventQueue next latest events) ->
    let !observed = observeWindowEvent latest (TimedWindowEvent time next event) timing
        nextTime = windowEventTimeNSec (replayWindowEvent observed)
    in (EventQueue (next + 1) nextTime (observed : events), ())
  where
    estimate (QueueClock milliseconds uptime host) = estimateQueueTiming milliseconds uptime host

checkCallback :: Inbox -> IO ()
checkCallback inbox = do
  failure <- atomicModifyIORef' (inboxFailure inbox) (\saved -> (Nothing, saved))
  maybe (pure ()) throwIO failure

register :: Handle -> Handle -> Ptr Word16 -> FunPtr WindowProc -> IO ()
register instanceHandle cursor name callback = allocaBytesAligned windowClassSize 8 $ \cls -> do
  fillBytes cls 0 windowClassSize
  pokeByteOff cls wcSize (fromIntegral windowClassSize :: Word32)
  pokeByteOff cls wcProc callback
  pokeByteOff cls wcInstance instanceHandle
  pokeByteOff cls wcCursor cursor
  pokeByteOff cls wcName name
  atom <- registerClassEx cls
  when (atom == 0) (win32Failure "RegisterClassExW")

unregisterAndFree :: Ptr Word16 -> Handle -> FunPtr WindowProc -> IO ()
unregisterAndFree name instanceHandle callback = do
  requireBool "UnregisterClassW" =<< unregisterClass name instanceHandle
  freeHaskellFunPtr callback

checkExtent :: Int -> Int -> IO ()
checkExtent width height =
  when (width <= 0 || height <= 0 || width > largest || height > largest) $
    throwIO (InvalidWindowSize width height)
  where
    largest = fromIntegral (maxBound :: Int32) - 4096

clientSize :: Handle -> IO (Int, Int)
clientSize hwnd = allocaBytesAligned rectSize 4 $ \rect -> do
  requireBool "GetClientRect" =<< getClientRect hwnd rect
  right <- peekByteOff rect rectRight :: IO Int32
  bottom <- peekByteOff rect rectBottom :: IO Int32
  pure (fromIntegral right, fromIntegral bottom)

adjustedSize :: Word32 -> Int -> Int -> IO (Int32, Int32)
adjustedSize dpi width height = allocaBytesAligned rectSize 4 $ \rect -> do
  fillBytes rect 0 rectSize
  pokeByteOff rect rectRight (fromIntegral width :: Int32)
  pokeByteOff rect rectBottom (fromIntegral height :: Int32)
  requireBool "AdjustWindowRectExForDpi" =<< adjustWindowRectExForDpi
    rect wsOverlappedWindow 0 0 dpi
  left <- peekByteOff rect rectLeft
  top <- peekByteOff rect rectTop
  right <- peekByteOff rect rectRight
  bottom <- peekByteOff rect rectBottom
  pure (right - left, bottom - top)

screenPoint :: Handle -> Int -> Int -> IO (Int, Int)
screenPoint hwnd x y = allocaBytesAligned pointSize 4 $ \point -> do
  pokeByteOff point pointX (fromIntegral x :: Int32)
  pokeByteOff point pointY (fromIntegral y :: Int32)
  requireBool "ScreenToClient" =<< screenToClient hwnd point
  clientX <- peekByteOff point pointX :: IO Int32
  clientY <- peekByteOff point pointY :: IO Int32
  pure (fromIntegral clientX, fromIntegral clientY)

clipToClient :: Inbox -> Handle -> IO Bool
clipToClient inbox hwnd = do
  foreground <- getForegroundWindow
  if foreground /= hwnd then pure False else
    allocaBytesAligned rectSize 4 $ \rect -> do
      requireBool "GetClientRect" =<< getClientRect hwnd rect
      width <- peekByteOff rect rectRight :: IO Int32
      height <- peekByteOff rect rectBottom :: IO Int32
      if width <= 0 || height <= 0 then pure False else do
        requireBool "ClientToScreen (top left)" =<< clientToScreen hwnd rect
        requireBool "ClientToScreen (bottom right)" =<< clientToScreen hwnd (rect `plusPtr` rectRight)
        requested <- readClipBounds rect
        previous <- readIORef (inboxClip inbox)
        current <- traverse (const currentClip) previous
        if maybe False (/= previous) current then pure False else do
          active <- getForegroundWindow
          if active /= hwnd then pure False else do
            installed <- setClip hwnd "ClipCursor" rect
            when installed $ do
              actual <- currentClip
              writeIORef (inboxClip inbox) (Just (maybe requested id actual))
            pure installed

readClipBounds :: Ptr () -> IO ClipBounds
readClipBounds rect = ClipBounds <$> peekByteOff rect rectLeft <*> peekByteOff rect rectTop
  <*> peekByteOff rect rectRight <*> peekByteOff rect rectBottom

currentClip :: IO (Maybe ClipBounds)
currentClip = allocaBytesAligned rectSize 4 $ \rect -> do
  ok <- getClipCursor rect
  if ok == 0 then pure Nothing else Just <$> readClipBounds rect

releaseActivePointer :: Inbox -> Handle -> IO ()
releaseActivePointer inbox hwnd = do
  lease <- atomicModifyIORef' (inboxPointer inbox) (\held -> (Nothing, held))
  mapM_ (releasePointerLease inbox hwnd) lease

releasePointerLease :: Inbox -> Handle -> PointerLease -> IO ()
releasePointerLease inbox hwnd (PointerLease kind hasRaw) =
  releaseOwnedClip inbox hwnd `finally` (releaseDrag `finally` (releaseRaw `finally` restoreCursor))
  where
    releaseDrag = when (kind == DragPointer) $ do
      captured <- getCapture
      when (captured == hwnd) (requireBool "ReleaseCapture" =<< releaseCapture)
    releaseRaw = when hasRaw (releaseRawMouse hwnd)
    restoreCursor = when (kind == RelativePointer) $ do
      foreground <- getForegroundWindow
      when (foreground == hwnd) $ do
        inside <- pointerOverClient hwnd
        when inside (readIORef (inboxVisible inbox) >>= applyPointerVisible)

releaseOwnedClip :: Inbox -> Handle -> IO ()
releaseOwnedClip inbox hwnd = do
  owned <- atomicModifyIORef' (inboxClip inbox) (\previous -> (Nothing, previous))
  mapM_ release owned
  where
    release bounds = do
      current <- currentClip
      when (current == Just bounds) (void (setClip hwnd "ClipCursor (release)" nullPtr))

setClip :: Handle -> String -> Ptr () -> IO Bool
setClip hwnd operation rect = do
  success <- clipCursor rect
  if success /= 0 then pure True else do
    errorCode <- getLastError
    active <- getForegroundWindow
    if errorCode == 5 && active /= hwnd
      then pure False
      else throwIO (Win32Failed operation errorCode)

rawMouse :: Handle -> Word32 -> IO ()
rawMouse hwnd flags = allocaBytesAligned rawDeviceSize 8 $ \device -> do
  pokeByteOff device 0 (1 :: Word16)
  pokeByteOff device 2 (2 :: Word16)
  pokeByteOff device 4 flags
  pokeByteOff device 8 hwnd
  requireBool "RegisterRawInputDevices" =<< registerRawInputDevices device 1 (fromIntegral rawDeviceSize)

-- The registration is process-wide. Protect Game IO's check and update
-- against each other, and respect an existing registration from the host.
{-# NOINLINE rawRegistry #-}
rawRegistry :: MVar ()
rawRegistry = unsafePerformIO (newMVar ())

acquireRawMouse :: Handle -> IO Bool
acquireRawMouse hwnd = withMVar rawRegistry $ \() -> do
  registrations <- registeredMice
  if null registrations then rawMouse hwnd 0 >> pure True else pure False

releaseRawMouse :: Handle -> IO ()
releaseRawMouse hwnd = withMVar rawRegistry $ \() -> do
  registrations <- registeredMice
  when (elem (2, 0, hwnd) registrations) (rawMouse nullPtr ridevRemove)

registeredMice :: IO [(Word16, Word32, Handle)]
registeredMice = alloca $ \count -> fetch count (3 :: Int)
  where
    deviceSize = fromIntegral rawDeviceSize
    fetch count attempts = do
      poke count 0
      status <- getRegisteredRawInputDevices nullPtr count deviceSize
      when (status == maxBound) $ do
        problem <- getLastError
        unless (problem == errorInsufficientBuffer) (throwIO (Win32Failed operation problem))
      required <- peek count
      if required == 0 then pure [] else
        allocaBytesAligned (fromIntegral required * rawDeviceSize) 8 $ \devices -> do
          returned <- getRegisteredRawInputDevices devices count deviceSize
          if returned /= maxBound then readDevices devices (fromIntegral returned) [] else do
            problem <- getLastError
            if problem == errorInsufficientBuffer && attempts > 1 then fetch count (attempts - 1) else
              throwIO (Win32Failed operation problem)
    operation = "GetRegisteredRawInputDevices"
    readDevices :: Ptr () -> Int -> [(Word16, Word32, Handle)] -> IO [(Word16, Word32, Handle)]
    readDevices _ 0 found = pure found
    readDevices device remaining found = do
      page <- peekByteOff device 0 :: IO Word16
      usage <- peekByteOff device 2
      matches <- if page == 1 && (usage == 2 || usage == 0)
        then do
          flags <- peekByteOff device 4
          hwnd <- peekByteOff device 8
          pure ((usage, flags, hwnd) : found)
        else pure found
      readDevices (device `plusPtr` rawDeviceSize) (remaining - 1) matches

rawMotion :: Inbox -> IntPtr -> (WindowEvent -> IO ()) -> IO ()
rawMotion inbox lParam emit = do
  lease <- readIORef (inboxPointer inbox)
  case lease of
    Just (PointerLease _ True) -> alloca $ \size -> allocaBytesAligned rawMouseSize 8 $ \raw -> do
      poke size (fromIntegral rawMouseSize)
      count <- getRawInputData (intPtrToPtr lParam) ridInput raw size (fromIntegral rawHeaderSize)
      when (count == fromIntegral rawMouseSize) $ do
        kind <- peekByteOff raw rawType :: IO Word32
        flags <- peekByteOff raw rawMouseFlags :: IO Word16
        when (kind == rimTypeMouse && not (testBit flags 0)) $ do
          dx <- peekByteOff raw rawMouseX :: IO Int32
          dy <- peekByteOff raw rawMouseY :: IO Int32
          when (dx /= 0 || dy /= 0) (emit (WindowPointerDelta (fromIntegral dx) (fromIntegral dy)))
    _ -> pure ()

withWideString :: String -> (Ptr Word16 -> IO a) -> IO a
withWideString value = withArray0 0 (concatMap utf16 value)
  where
    utf16 char
      | code <= 0xffff = [fromIntegral code]
      | otherwise =
          let supplementary = code - 0x10000
          in [fromIntegral (0xd800 + (supplementary `shiftR` 10)),
              fromIntegral (0xdc00 + (supplementary .&. 0x3ff))]
      where
        code = ord char

signedHighWord :: (Integral a, Bits a) => a -> Int
signedHighWord value = fromIntegral (fromIntegral (value `shiftR` 16) :: Int16)

lowWord :: Integral a => a -> Word16
lowWord = fromIntegral

ifM :: IO WinBool -> IO a -> IO a -> IO a
ifM condition yes no = condition >>= \value -> if value /= 0 then yes else no

requireHandle :: String -> Handle -> IO Handle
requireHandle operation handle
  | handle == nullPtr = win32Failure operation
  | otherwise = pure handle

requireBool :: String -> WinBool -> IO ()
requireBool operation ok = when (ok == 0) (win32Failure operation)

win32Failure :: String -> IO a
win32Failure operation = getLastError >>= throwIO . Win32Failed operation

-- Layouts for the Windows SDK x64 ABI. All pointers in these records are 8 bytes.
windowClassSize, wcSize, wcProc, wcInstance, wcCursor, wcName :: Int
windowClassSize = 80
wcSize = 0
wcProc = 8
wcInstance = 24
wcCursor = 40
wcName = 64

msgSize, msgMessageOffset, msgWParamOffset, msgLParamOffset, msgTimeOffset :: Int
msgSize = 48
msgMessageOffset = 8
msgWParamOffset = 16
msgLParamOffset = 24
msgTimeOffset = 32

rectSize, rectLeft, rectTop, rectRight, rectBottom :: Int
rectSize = 16
rectLeft = 0
rectTop = 4
rectRight = 8
rectBottom = 12

pointSize, pointX, pointY, rawDeviceSize, rawHeaderSize, rawMouseSize :: Int
pointSize = 8
pointX = 0
pointY = 4
rawDeviceSize = 16
rawHeaderSize = 24
rawMouseSize = 48

rawType, rawMouseFlags, rawMouseX, rawMouseY :: Int
rawType = 0
rawMouseFlags = 24
rawMouseX = 36
rawMouseY = 40

minMaxMinimumWidth, minMaxMinimumHeight :: Int
minMaxMinimumWidth = 24
minMaxMinimumHeight = 28

perMonitorAwareV2 :: Handle
perMonitorAwareV2 = intPtrToPtr (-4)

wsOverlappedWindow, wsExNoActivate, pmRemove, swpNoMove, swpNoZOrder, swpNoActivate :: Word32
wsOverlappedWindow = 0x00cf0000
wsExNoActivate = 0x08000000
pmRemove = 1
swpNoMove = 0x0002
swpNoZOrder = 0x0004
swpNoActivate = 0x0010

cwUseDefault, swShow :: Int32
cwUseDefault = minBound
swShow = 5

idcArrow, sizeMinimized :: WordPtr
idcArrow = 32512
sizeMinimized = 1

htClient :: Word16
htClient = 1

ridInput, ridevRemove, rimTypeMouse :: Word32
ridInput = 0x10000003
ridevRemove = 1
rimTypeMouse = 0

errorInsufficientBuffer :: Word32
errorInsufficientBuffer = 122

wmDestroy, wmMove, wmSize, wmActivate, wmSetFocus, wmKillFocus, wmEnable, wmClose, wmQuit,
  wmShowWindow, wmCancelMode, wmSetCursor, wmGetMinMaxInfo, wmInput :: Word32
wmDestroy = 0x0002
wmMove = 0x0003
wmSize = 0x0005
wmActivate = 0x0006
wmSetFocus = 0x0007
wmKillFocus = 0x0008
wmEnable = 0x000a
wmClose = 0x0010
wmQuit = 0x0012
wmShowWindow = 0x0018
wmCancelMode = 0x001f
wmSetCursor = 0x0020
wmGetMinMaxInfo = 0x0024
wmInput = 0x00ff

wmKeyDown, wmKeyUp, wmChar, wmSysKeyDown, wmSysKeyUp, wmDpiChanged :: Word32
wmKeyDown = 0x0100
wmKeyUp = 0x0101
wmChar = 0x0102
wmSysKeyDown = 0x0104
wmSysKeyUp = 0x0105
wmDpiChanged = 0x02e0

wmMouseMove, wmLeftDown, wmLeftUp, wmRightDown, wmRightUp, wmMiddleDown, wmMiddleUp :: Word32
wmMouseMove = 0x0200
wmLeftDown = 0x0201
wmLeftUp = 0x0202
wmRightDown = 0x0204
wmRightUp = 0x0205
wmMiddleDown = 0x0207
wmMiddleUp = 0x0208

wmMouseWheel, wmMouseHWheel, wmXDown, wmXUp, wmEnterMenuLoop, wmCaptureChanged, wmEnterSizeMove :: Word32
wmMouseWheel = 0x020a
wmMouseHWheel = 0x020e
wmXDown = 0x020b
wmXUp = 0x020c
wmEnterMenuLoop = 0x0211
wmCaptureChanged = 0x0215
wmEnterSizeMove = 0x0231

foreign import ccall "wrapper" makeWindowProc :: WindowProc -> IO (FunPtr WindowProc)
foreign import ccall unsafe "GetCurrentThreadId" getCurrentThreadId :: IO Word32
foreign import ccall unsafe "GetLastError" getLastError :: IO Word32
foreign import ccall unsafe "GetTickCount64" getTickCount64 :: IO Word64
foreign import ccall unsafe "GetModuleHandleW" getModuleHandle :: Ptr Word16 -> IO Handle
foreign import ccall safe "LoadCursorW" loadCursor :: Handle -> Ptr Word16 -> IO Handle
foreign import ccall safe "RegisterClassExW" registerClassEx :: Ptr () -> IO Word16
foreign import ccall safe "UnregisterClassW" unregisterClass :: Ptr Word16 -> Handle -> IO WinBool
foreign import ccall safe "CreateWindowExW" createWindowEx
  :: Word32 -> Ptr Word16 -> Ptr Word16 -> Word32 -> Int32 -> Int32 -> Int32 -> Int32
  -> Handle -> Handle -> Handle -> Ptr () -> IO Handle
foreign import ccall safe "DestroyWindow" destroyWindow :: Handle -> IO WinBool
foreign import ccall unsafe "IsWindow" isWindow :: Handle -> IO WinBool
foreign import ccall unsafe "IsIconic" isIconic :: Handle -> IO WinBool
foreign import ccall unsafe "IsWindowVisible" isWindowVisible :: Handle -> IO WinBool
foreign import ccall unsafe "IsWindowEnabled" isWindowEnabled :: Handle -> IO WinBool
foreign import ccall safe "DefWindowProcW" defWindowProc :: WindowProc
foreign import ccall safe "ShowWindow" showWindowNative :: Handle -> Int32 -> IO WinBool
foreign import ccall safe "PeekMessageW" peekMessage
  :: Ptr () -> Handle -> Word32 -> Word32 -> Word32 -> IO WinBool
foreign import ccall safe "TranslateMessage" translateMessage :: Ptr () -> IO WinBool
foreign import ccall safe "DispatchMessageW" dispatchMessage :: Ptr () -> IO LResult
foreign import ccall unsafe "GetClientRect" getClientRect :: Handle -> Ptr () -> IO WinBool
foreign import ccall safe "SetWindowPos" setWindowPos
  :: Handle -> Handle -> Int32 -> Int32 -> Int32 -> Int32 -> Word32 -> IO WinBool
foreign import ccall unsafe "AdjustWindowRectExForDpi" adjustWindowRectExForDpi
  :: Ptr () -> Word32 -> WinBool -> Word32 -> Word32 -> IO WinBool
foreign import ccall unsafe "GetDpiForWindow" getDpiForWindow :: Handle -> IO Word32
foreign import ccall unsafe "GetDpiForSystem" getDpiForSystem :: IO Word32
foreign import ccall unsafe "SetThreadDpiAwarenessContext" setThreadDpiAwarenessContext :: Handle -> IO Handle
foreign import ccall unsafe "ScreenToClient" screenToClient :: Handle -> Ptr () -> IO WinBool
foreign import ccall unsafe "ClientToScreen" clientToScreen :: Handle -> Ptr () -> IO WinBool
foreign import ccall safe "ClipCursor" clipCursor :: Ptr () -> IO WinBool
foreign import ccall unsafe "GetClipCursor" getClipCursor :: Ptr () -> IO WinBool
foreign import ccall safe "SetCapture" setCapture :: Handle -> IO Handle
foreign import ccall safe "ReleaseCapture" releaseCapture :: IO WinBool
foreign import ccall unsafe "GetCapture" getCapture :: IO Handle
foreign import ccall unsafe "GetForegroundWindow" getForegroundWindow :: IO Handle
foreign import ccall unsafe "GetFocus" getFocus :: IO Handle
foreign import ccall unsafe "GetCursorPos" getCursorPos :: Ptr () -> IO WinBool
-- The Windows x64 ABI passes the eight-byte POINT aggregate by value.
foreign import ccall safe "WindowFromPoint" windowFromPoint :: Word64 -> IO Handle
foreign import ccall unsafe "SetCursor" setCursor :: Handle -> IO Handle
foreign import ccall safe "RegisterRawInputDevices" registerRawInputDevices
  :: Ptr () -> Word32 -> Word32 -> IO WinBool
foreign import ccall unsafe "GetRegisteredRawInputDevices" getRegisteredRawInputDevices
  :: Ptr () -> Ptr Word32 -> Word32 -> IO Word32
foreign import ccall unsafe "GetRawInputData" getRawInputData
  :: Handle -> Word32 -> Ptr () -> Ptr Word32 -> Word32 -> IO Word32

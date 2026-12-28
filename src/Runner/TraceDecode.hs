-- | The decoder of the trace of a core: the self time of each activation of a member, with the path it took.
module Runner.TraceDecode (
    PointKind(..),
    PointInfo(..),
    Item(..),
    Sample(..),
    LockSample(..),
    CallSample(..),
    DispatchSample(..),
    Decoded(..),
    timeline,
    calibration,
    tickHeadTail,
    isrSwitches,
    ContextSwitches(..),
    contextSwitches,
    eventReceptions,
    InterruptWindows(..),
    interruptWindows,
    decodeCore,
    pathsOf
) where

import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import qualified Data.ByteString as BS
import Data.List (foldl', minimumBy)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import qualified Data.Set as S
import Data.Word (Word32)

-- | What a point of the generated code marks.
data PointKind = Entry | Exit | FinalExit | Branch | E0 | E1 | X1 | X0 | Reception | NextReception | CallStart | CallEnd
  deriving (Eq, Show)

-- | A point of the map: its kind, its class, its member, if any, the start in the source of a branch or an exit,
-- and the operation and the target of a call to the platform.
data PointInfo = PointInfo {
    pointKind :: PointKind,
    pointClass :: String,
    pointMember :: Maybe String,
    pointStart :: Maybe (Int, Int),
    pointCall :: Maybe (String, String)
  } deriving (Eq, Show)

-- | An item with its absolute time in cycles of the counter, or a gap in the trace.
data Item = Item Integer Word32 Word32 | Gap
  deriving (Eq, Show)

-- | The self time of an activation of a member, in cycles, with the branches it went through.
data Sample = Sample {
    sampleMember :: (String, String),
    sampleSelf :: Integer,
    sampleBranches :: S.Set (Int, Int),
    -- | The instant of its entry, to find it in the trace
    sampleAt :: Integer,
    -- | The interrupts taken during it, outside the members it calls
    sampleInterrupts :: Int,
    -- | The times its thread left the processor during it, outside the members it calls
    sampleSwitches :: Int
  } deriving (Eq, Show)

-- | The costs of the lock and of the unlock of a call to a procedure, in cycles.
data LockSample = LockSample {
    lockProcedure :: (String, String),
    lockCost :: Integer,
    unlockCost :: Integer
  } deriving (Eq, Show)

-- | The cost of a call to an operation of the platform, in cycles, by the member that makes it, the operation and its target.
data CallSample = CallSample {
    callMember :: (String, String),
    callOperation :: String,
    callTarget :: String,
    callCost :: Integer
  } deriving (Eq, Show)

-- | The dispatch of an activation of a task, in cycles, by the class of the task and the action it led to:
-- from the reception to the entry of the action, and from the exit of the last action back to the loop.
data DispatchSample = DispatchSample {
    dispatchAction :: (String, String),
    dispatchCost :: Integer
  } deriving (Eq, Show)

-- | What the decoder gives of a core.
data Decoded = Decoded {
    decodedSamples :: [Sample],
    decodedLocks :: [LockSample],
    decodedCalls :: [CallSample],
    decodedDispatches :: [DispatchSample],
    -- | The activations left open by a gap, an inconsistency or the end of the trace
    decodedDiscarded :: Int
  } deriving (Eq, Show)

kindPoint, kindEvent, kindSwitch, kindIrqEntry, kindIrqExit, kindUptime, kindGap :: Word32
kindPoint = 0
kindEvent = 1
kindSwitch = 2
kindIrqEntry = 3
kindIrqExit = 4
kindUptime = 5
kindGap = 15

-- | The items of a core with their absolute time: an UPTIME gives the upper bits of the counter,
-- and every other item extends the time of the one before it; after a gap, items wait for the next UPTIME.
timeline :: BS.ByteString -> [Item]
timeline bytes = go Nothing [ (word offset, word (offset + 4)) | offset <- [0, 8 .. BS.length bytes - 8] ]

  where

    word offset = foldr (\i acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index bytes (offset + i))) 0 [0 .. 3 :: Int]

    turn = 1 `shiftL` 28 :: Integer

    go _ [] = []
    go synced ((stamp, value) : rest)
        | kind == kindGap = Gap : go Nothing rest
        | kind == kindUptime = let now = fromIntegral value * turn + low in Item now kind value : go (Just (now, low)) rest
        | otherwise = case synced of
            Nothing -> go Nothing rest
            Just (before, lowBefore) ->
                let now = before + ((low - lowBefore) `mod` turn) in Item now kind value : go (Just (now, low)) rest

      where

        kind = stamp .&. 0xF
        low = fromIntegral (stamp `shiftR` 4) :: Integer

-- | The cost of a point: the shortest gap between two consecutive calibration points.
calibration :: [Item] -> Integer
calibration items =
    case [ b - a | (Item a ka da, Item b kb db) <- zip items (drop 1 items), ka == kindPoint, kb == kindPoint, da == 0, db == 0 ] of
        [] -> 0
        gaps -> minimum gaps

-- | The vector of the entries and exits around the routines of the clock.
clockVector :: Word32
clockVector = 0xFFFFFFFF

-- | The scan of the gaps between consecutive points of a thread for the head and the tail of the tick.
data TickScan = TickScan {
    -- | The last point of the thread outside any window, and its instant
    scanPoint :: Maybe (Word32, Integer),
    -- | The first entry and the last exit of the clock since that point
    scanClock :: Maybe (Integer, Integer),
    scanDepth :: Int,
    -- | Whether a thread switch or another interrupt came since that point
    scanSpoiled :: Bool,
    -- | The shortest gap of each pair of points with nothing between
    scanClean :: M.Map (Word32, Word32) Integer,
    -- | The gaps of each pair of points with a tick between, with its visible span
    scanTicked :: [((Word32, Word32), Integer, Integer)]
  }

-- | The head and the tail of each tick that falls between two consecutive points of a thread, which no item marks:
-- the gap between them less the visible span of the tick, from its first entry to its last exit, and less the
-- shortest gap of the same pair of points with nothing between.
tickHeadTail :: [Item] -> [Integer]
tickHeadTail items =
    let final = foldl' scan (TickScan Nothing Nothing 0 False M.empty []) items
    in [ gap - visible - b | (pair, gap, visible) <- reverse (scanTicked final), Just b <- [M.lookup pair (scanClean final)] ]

  where

    scan s Gap = s { scanPoint = Nothing, scanClock = Nothing, scanDepth = 0, scanSpoiled = False }
    scan s (Item t kind value)
        | kind == kindIrqEntry && value == clockVector =
            s { scanDepth = scanDepth s + 1, scanClock = Just (maybe (t, t) id (scanClock s)) }
        | kind == kindIrqEntry = s { scanDepth = scanDepth s + 1, scanSpoiled = True }
        | kind == kindIrqExit && value == clockVector =
            s { scanDepth = max 0 (scanDepth s - 1), scanClock = fmap (\(first, _) -> (first, t)) (scanClock s) }
        | kind == kindIrqExit = s { scanDepth = max 0 (scanDepth s - 1) }
        | kind == kindSwitch = s { scanSpoiled = True }
        | kind == kindPoint && value /= 0 && scanDepth s == 0 =
            let fresh = s { scanPoint = Just (value, t), scanClock = Nothing, scanSpoiled = False }
            in case scanPoint s of
                Just (before, at) | not (scanSpoiled s) -> case scanClock s of
                    Nothing -> fresh { scanClean = M.insertWith min (before, value) (t - at) (scanClean s) }
                    Just (first, lastExit) -> fresh { scanTicked = ((before, value), t - at, lastExit - first) : scanTicked s }
                _ -> fresh
        | otherwise = s

-- | The scan of the body of a procedure for an interrupt raised inside it: after its E1, inside the window of the
-- interrupt with its depth, and after the exit of the window.
data IsrScan = IsrIdle | AfterE1 PointInfo Integer | InIsr PointInfo Integer Integer Int | AfterIsr PointInfo Integer Integer Integer

-- | The interrupt switch of each interrupt that a procedure raises inside its body: the greater of the entry, from its
-- E1 to the IRQ_ENTRY, and the exit, from the IRQ_EXIT to its X1, each less the cost of a point. A body with any other
-- item between its points and the window of the interrupt is left out.
isrSwitches :: M.Map Word32 PointInfo -> Integer -> [Item] -> [Integer]
isrSwitches points cost items = reverse (snd (foldl' scan (IsrIdle, []) items))

  where

    scan (_, found) Gap = (IsrIdle, found)
    scan (st, found) (Item t kind value) = case st of
        AfterE1 e1 at
            | kind == kindIrqEntry && value /= clockVector -> (InIsr e1 at t 1, found)
        InIsr e1 at entry depth
            | kind == kindIrqEntry -> (InIsr e1 at entry (depth + 1), found)
            | kind == kindIrqExit && depth == 1 -> (AfterIsr e1 at entry t, found)
            | kind == kindIrqExit -> (InIsr e1 at entry (depth - 1), found)
            | otherwise -> (st, found)
        AfterIsr e1 at entry exit
            | kind == kindPoint, Just info <- M.lookup value points, pointKind info == X1, sameMember info e1 ->
                (IsrIdle, max (entry - at - cost) (t - exit - cost) : found)
        _ -> (start t kind value, found)

    -- | Any other item ends the scan, and an E1 starts another
    start t kind value = case M.lookup value points of
        Just info | kind == kindPoint && pointKind info == E1 -> AfterE1 info t
        _ -> IsrIdle

    sameMember a b = pointClass a == pointClass b && pointMember a == pointMember b

-- | The context switches of a trace, in cycles, each less the cost of its points.
data ContextSwitches = ContextSwitches {
    -- | From the entry of an action whose send hands over the processor to the reception of the receiver, less the send alone
    switchesIn :: [Integer],
    -- | From the next reception of the receiver, which blocks, to the exit of the action that sent
    switchesOut :: [Integer],
    -- | From the exit of an interrupt to the reception of the task it wakes
    switchesFromIrq :: [Integer],
    -- | From the last exit of the routines of the clock to the reception of the task that the tick wakes, with the tail of the tick
    switchesFromTick :: [Integer],
    -- | What the action that sent runs before it leaves the processor and after it gets it back, less the send alone
    switchesAround :: [Integer]
  } deriving (Eq, Show)

-- | The scan of an action whose send hands over the processor: after its entry, after the switch with whether the event
-- came, in the receiver from its reception with its next reception if it came last, and after the switch back.
data SendScan
    = SendIdle
    | SendEntered PointInfo Integer
    | SendLeft PointInfo Integer Integer Bool
    | SendAway PointInfo Integer Integer Integer (Maybe Integer)
    | SendBack PointInfo Integer Integer Integer Integer Integer

-- | A send that handed over the processor: the action, its entry, the switch, the reception and the next reception of
-- the receiver, the switch back and the exit of the action.
data SendRound = SendRound (String, String) Integer Integer Integer Integer Integer Integer

-- | The scan of an interrupt that wakes a task: after its exit, after the switch and after the event, each with whether
-- the interrupt is the one of the clock.
data IrqScan = IrqIdle | IrqExited Bool Integer | IrqSwitched Bool Integer | IrqWoken Bool Integer

-- | The context switches of a trace. An action that goes from its entry to its exit with no item between gives the
-- send alone, and the shortest one of each action is taken from its switches in. A round with any other item between
-- the items of its switches is left out.
contextSwitches :: M.Map Word32 PointInfo -> Integer -> [Item] -> ContextSwitches
contextSwitches points cost items =
    let (_, alone, rounds) = foldl' send (SendIdle, M.empty, []) items
        (_, woken) = foldl' irq (IrqIdle, []) items
        sent = [ (r, s) | r@(SendRound action _ _ _ _ _ _) <- reverse rounds, Just s <- [M.lookup action alone] ]
    in ContextSwitches
        [ (b - a) - s - 3 * cost | (SendRound _ a _ b _ _ _, s) <- sent ]
        [ (d - c) - 2 * cost | SendRound _ _ _ _ c _ d <- reverse rounds ]
        [ cycles | (False, cycles) <- reverse woken ]
        [ cycles | (True, cycles) <- reverse woken ]
        [ (s1 - a - cost) + (d - s2 - cost) - s | (SendRound _ a s1 _ _ s2 d, s) <- sent ]

  where

    memberOf info = (pointClass info, maybe "" id (pointMember info))

    send (_, alone, rounds) Gap = (SendIdle, alone, rounds)
    send (st, alone, rounds) (Item t kind value) =
        let info = if kind == kindPoint then M.lookup value points else Nothing
            is k = fmap pointKind info == Just k
            exitOf e = is Exit && fmap memberOf info == Just (memberOf e)
            fresh = case info of
                Just e -> if pointKind e == Entry then SendEntered e t else SendIdle
                Nothing -> SendIdle
            to st' = (st', alone, rounds)
        in case st of
            SendEntered e a ->
                if kind == kindSwitch then to (SendLeft e a t False)
                else if exitOf e then (SendIdle, M.insertWith min (memberOf e) (t - a - cost) alone, rounds)
                else to fresh
            SendLeft e a s1 False -> if kind == kindEvent then to (SendLeft e a s1 True) else to fresh
            SendLeft e a s1 True -> if is Reception then to (SendAway e a s1 t Nothing) else to fresh
            SendAway e a s1 b next ->
                if kind == kindSwitch then to (maybe SendIdle (\c -> SendBack e a s1 b c t) next)
                else to (SendAway e a s1 b (if is NextReception then Just t else Nothing))
            SendBack e a s1 b c s2 ->
                if exitOf e then (SendIdle, alone, SendRound (memberOf e) a s1 b c s2 t : rounds) else to fresh
            SendIdle -> to fresh

    irq (_, found) Gap = (IrqIdle, found)
    irq (st, found) (Item t kind value) =
        if kind == kindIrqExit then (IrqExited (value == clockVector) t, found)
        else case st of
            IrqExited clock exit -> (if kind == kindSwitch then IrqSwitched clock exit else IrqIdle, found)
            IrqSwitched clock exit -> (if kind == kindEvent then IrqWoken clock exit else IrqIdle, found)
            IrqWoken clock exit ->
                if kind == kindPoint && fmap pointKind (M.lookup value points) == Just Reception
                    then (IrqIdle, (clock, t - exit - 3 * cost) : found)
                    else (IrqIdle, found)
            IrqIdle -> (IrqIdle, found)

-- | The scan of a reception that does not block: after the next reception of a task, with whether its event came.
data ReceptionScan = ReceptionIdle | ReceptionNext Integer Bool

-- | The reception of each event that a task finds in its queue: from its next reception to its reception with only the
-- event between, so with no thread switch, less the cost of two points.
eventReceptions :: M.Map Word32 PointInfo -> Integer -> [Item] -> [Integer]
eventReceptions points cost items = reverse (snd (foldl' scan (ReceptionIdle, []) items))

  where

    scan (_, found) Gap = (ReceptionIdle, found)
    scan (st, found) (Item t kind value) =
        let is k = kind == kindPoint && fmap pointKind (M.lookup value points) == Just k
        in if is NextReception then (ReceptionNext t False, found)
           else case st of
               ReceptionNext next False -> (if kind == kindEvent then ReceptionNext next True else ReceptionIdle, found)
               ReceptionNext next True -> (ReceptionIdle, if is Reception then t - next - 2 * cost : found else found)
               ReceptionIdle -> (ReceptionIdle, found)

-- | What the OSAL runs inside the windows of the interrupts, in cycles, each less the cost of its points.
data InterruptWindows = InterruptWindows {
    -- | The routine of a timer connected to a task, a window of the clock with no item inside
    windowsTimerToTask :: [Integer],
    -- | The routine of an interrupt connected to a task, a window with no item inside
    windowsInterruptToTask :: [Integer],
    -- | The window of a timer connected to a handler, less its action: before its entry and after its exit
    windowsTimerHandler :: [Integer],
    -- | The window of an interrupt connected to a handler, less its action
    windowsInterruptHandler :: [Integer],
    -- | The kernel between two routines of the clock of the same tick
    windowsBetweenTimers :: [Integer]
  } deriving (Eq, Show)

-- | The scan of the windows of the interrupts: after an entry, with whether it is of the clock; after the event of a
-- handler; in its action, with the entry of the window, that of the action, its member, the windows open inside it and
-- its exit if it came last; and after an exit of the clock.
data WindowScan
    = WindowIdle
    | WindowEntered Bool Integer
    | WindowEvent Bool Integer
    | WindowAction Bool Integer Integer (String, String) Int (Maybe Integer)
    | WindowClockExited Integer

-- | The windows of the interrupts of a trace: the routines that only wake a task, what surrounds the action of a
-- handler, and the gaps between the routines of the clock that follow one another.
interruptWindows :: M.Map Word32 PointInfo -> Integer -> [Item] -> InterruptWindows
interruptWindows points cost items =
    let (_, found) = foldl' scan (WindowIdle, []) items
        of' kind = reverse [ cycles | (k, cycles) <- found, k == kind ]
    in InterruptWindows (of' (0 :: Int)) (of' 1) (of' 2) (of' 3) (of' 4)

  where

    memberOf info = (pointClass info, maybe "" id (pointMember info))

    scan (_, found) Gap = (WindowIdle, found)
    scan (st, found) (Item t kind value) =
        let info = if kind == kindPoint then M.lookup value points else Nothing
            clock = value == clockVector
            -- | Any item that does not follow starts the scan again
            fresh = if kind == kindIrqEntry then WindowEntered clock t
                    else if kind == kindIrqExit && clock then WindowClockExited t
                    else WindowIdle
            exited ofClock = if ofClock then WindowClockExited t else WindowIdle
        in case st of
            WindowEntered ofClock entry ->
                if kind == kindIrqExit then (exited ofClock, ((if ofClock then 0 else 1), t - entry - cost) : found)
                else if kind == kindEvent then (WindowEvent ofClock entry, found)
                else (fresh, found)
            WindowEvent ofClock entry -> case info of
                Just e -> if pointKind e == Entry then (WindowAction ofClock entry t (memberOf e) 0 Nothing, found) else (fresh, found)
                Nothing -> (fresh, found)
            WindowAction ofClock entry action member depth lastExit ->
                if kind == kindIrqEntry then (WindowAction ofClock entry action member (depth + 1) Nothing, found)
                else if kind == kindIrqExit && depth > 0 then (WindowAction ofClock entry action member (depth - 1) Nothing, found)
                else if kind == kindIrqExit then case lastExit of
                    Just exit -> (exited ofClock, ((if ofClock then 2 else 3), (action - entry) + (t - exit) - 3 * cost) : found)
                    Nothing -> (exited ofClock, found)
                else
                    let ends = depth == 0 && fmap pointKind info == Just Exit && fmap memberOf info == Just member
                    in (WindowAction ofClock entry action member depth (if ends then Just t else Nothing), found)
            WindowClockExited exit ->
                if kind == kindIrqEntry && clock then (WindowEntered True t, (4, t - exit - cost) : found) else (fresh, found)
            WindowIdle -> (fresh, found)

-- | What an activation is: a member, a procedure or a call to an operation of the platform with its operation and target.
data FrameKind = MemberFrame | ProcedureFrame | CallFrame String String
  deriving Eq

-- | An activation still open: a member from its entry, a procedure from its E0 or a call from the point before it.
data Frame = Frame {
    frameMember :: (String, String),
    frameKind :: FrameKind,
    frameStart :: Integer,
    -- | E1 and X1 of a procedure, each with the cycles excluded before it
    frameBody :: Maybe (Integer, Integer),
    frameBodyEnd :: Maybe (Integer, Integer),
    -- | The cycles that are not its own: its children, the interrupts and the time away from the processor
    frameExcluded :: Integer,
    -- | Its own points between its ends
    framePoints :: Integer,
    -- | Its calls, each of which leaves in it the head of its first point and the tail of its last one
    frameCalls :: Integer,
    frameBranches :: S.Set (Int, Int),
    -- | The interrupts taken and the times its thread left the processor while it was the innermost activation
    frameInterrupts :: Int,
    frameSwitches :: Int
  }

-- | The sample of an action that has ended with nothing open, which waits for what the thread does next:
-- the call to the action it continues to is its own, and the return to the loop is of the dispatch.
data Pending = Pending {
    pendingSample :: Sample,
    pendingExit :: Integer,
    -- | The cycles excluded since its exit
    pendingExcluded :: Integer
  }

-- | A thread: its open activations, innermost first, its last reception with the cycles excluded since it,
-- when it left the processor, the action that ended last, and the action and the first part of the dispatch
-- of its activation.
data Thread = Thread {
    threadStack :: [Frame],
    threadReception :: Maybe (Integer, Integer),
    threadAway :: Maybe Integer,
    threadPending :: Maybe Pending,
    threadDispatch :: Maybe ((String, String), Integer)
  }

emptyThread :: Thread
emptyThread = Thread [] Nothing Nothing Nothing Nothing

-- | The window of an interrupt, from its entry to its exit, which the activation it interrupts does not count.
data Window = Window {
    windowStart :: Integer,
    -- | The activations of the handlers that run in it
    windowFrames :: [Frame],
    -- | Whether the last item was the event of a handler, whose entry comes next
    windowEvent :: Bool
  }

-- | The state of the decoder of a core.
data State = State {
    stateThreads :: M.Map Word32 Thread,
    stateCurrent :: Word32,
    -- | The windows of the interrupts open, innermost first
    stateInterrupts :: [Window],
    stateSamples :: [Sample],
    stateLocks :: [LockSample],
    stateCalls :: [CallSample],
    stateDispatches :: [DispatchSample],
    stateDiscarded :: Int,
    -- | The exit of the last routine of the clock, when no other item came after it
    stateClockExit :: Maybe Integer
  }

-- | Decodes the items of a core with the map of the points, the cost of a point and the head and the tail of the tick,
-- in cycles.
decodeCore :: M.Map Word32 PointInfo -> Integer -> Integer -> [Item] -> Decoded
decodeCore points cost tickCost items =
    let final = foldl' step (State M.empty 0 [] [] [] [] [] 0 Nothing) items
    in Decoded (reverse (stateSamples final)) (reverse (stateLocks final)) (reverse (stateCalls final))
               (reverse (stateDispatches final)) (stateDiscarded final + openIn final)

  where

    -- | The activations still open in the threads and in the windows, and the actions that ended without the end of
    -- their activation
    openIn st = sum [ length (threadStack t) + maybe 0 (const 1) (threadPending t) | t <- M.elems (stateThreads st) ]
                + sum (map (length . windowFrames) (stateInterrupts st))

    step st Gap =
        st { stateThreads = M.empty, stateInterrupts = [], stateDiscarded = stateDiscarded st + openIn st, stateClockExit = Nothing }
    step st (Item t kind value)
        -- | The work of the kernel between two routines of the clock of the same tick is not of the activation it interrupts
        | kind == kindIrqEntry && value == clockVector =
            let between = maybe st (\exit -> excludeOutside (t - exit) st) (stateClockExit st)
            in between { stateInterrupts = Window t [] False : stateInterrupts between, stateClockExit = Nothing }
        | kind == kindIrqExit = (closeInterrupt t st) { stateClockExit = if value == clockVector then Just t else Nothing }
        | otherwise = itemStep st { stateClockExit = Nothing } t kind value

    itemStep st t kind value
        | kind == kindIrqEntry = st { stateInterrupts = Window t [] False : stateInterrupts st }
        | kind == kindEvent = case stateInterrupts st of
            -- | The event of a handler; the one of a task is followed by its reception, which marks the activation
            w : outer -> st { stateInterrupts = w { windowEvent = True } : outer }
            [] -> st
        | kind == kindSwitch = switchTo t value st
        | kind == kindPoint && value /= 0 = maybe st (pointAt t st) (M.lookup value points)
        | kind == kindUptime = tick st
        | otherwise = st

    -- | The UPTIME of each tick, inside the window of its routine: the activation that the tick interrupts does not
    -- count its head and its tail, which fall outside the windows of its routines
    tick st = case stateInterrupts st of
        w : outer -> let st' = excludeOutside tickCost st { stateInterrupts = outer } in st' { stateInterrupts = w : stateInterrupts st' }
        [] -> excludeOutside tickCost st

    -- | The activation outside the windows open does not count the cycles: the handler of the innermost window, or the thread
    excludeOutside cycles st = case stateInterrupts st of
        o : rest -> st { stateInterrupts = o { windowFrames = excludeTop cycles (windowFrames o) } : rest }
        [] -> excludeInCurrent cycles st

    -- | The innermost window ends: the activations of handlers left open in it are discarded, and the activation it
    -- interrupted does not count its cycles, be it a handler in the window around it or the thread
    closeInterrupt t st = case stateInterrupts st of
        w : outer -> interrupted (excludeOutside (t - windowStart w)
            st { stateInterrupts = outer, stateDiscarded = stateDiscarded st + length (windowFrames w) })
        [] -> st

    -- | The innermost activation outside the windows open counts one interrupt more
    interrupted st =
        let count f = f { frameInterrupts = frameInterrupts f + 1 }
        in case stateInterrupts st of
            o : rest -> st { stateInterrupts = o { windowFrames = onTop count (windowFrames o) } : rest }
            [] -> onThread (stateCurrent st) (\th -> th { threadStack = onTop count (threadStack th) }) st

    onTop f stack = case stack of
        top : rest -> f top : rest
        [] -> []

    excludeInCurrent cycles st = onThread (stateCurrent st) (excludeThread cycles) st

    -- | The innermost activation of the thread does not count the cycles, or, if none is open, the action that
    -- ended last or the dispatch from the last reception
    excludeThread cycles th = case (threadStack th, threadPending th, threadReception th) of
        ([], Just p, _) -> th { threadPending = Just p { pendingExcluded = pendingExcluded p + cycles } }
        ([], Nothing, Just (r, excluded)) -> th { threadReception = Just (r, excluded + cycles) }
        (stack, _, _) -> th { threadStack = excludeTop cycles stack }

    excludeTop cycles stack = case stack of
        f : rest -> f { frameExcluded = frameExcluded f + cycles } : rest
        [] -> []

    onThread tid f st = st { stateThreads = M.alter (Just . f . maybe emptyThread id) tid (stateThreads st) }

    switchTo t heir st =
        let away = onThread (stateCurrent st) (\th -> th { threadAway = Just t }) st
            back th = case threadAway th of
                Just since ->
                    let returned = excludeThread (t - since) th
                    in returned { threadAway = Nothing
                                , threadStack = onTop (\f -> f { frameSwitches = frameSwitches f + 1 }) (threadStack returned) }
                Nothing -> th
        in onThread heir back away { stateCurrent = heir }

    -- | A point inside the window of an interrupt belongs to the activation of a handler, which is open or whose event
    -- came last; any other is discarded
    pointAt t st info = case stateInterrupts st of
        w : outer
            | not (null (windowFrames w)) || (pointKind info == Entry && windowEvent w) ->
                let (frames', st', ended) = applyPoint t info (windowFrames w) st
                in (maybe id emit ended st') { stateInterrupts = w { windowFrames = frames', windowEvent = False } : outer }
            | otherwise -> st { stateDiscarded = stateDiscarded st + 1 }
        [] -> threadPoint t info st

    emit sample st = st { stateSamples = sample : stateSamples st }

    -- | A point of the thread that runs. An action entered after a reception starts the dispatch of the
    -- activation; one entered after an action that continued to it gives that action the call; the return
    -- to the loop of the task closes the dispatch.
    threadPoint t info st =
        let th = M.findWithDefault emptyThread (stateCurrent st) (stateThreads st)
            -- | The cycles from the exit of the action that ended last to now, without those excluded
            sincePending p = max 0 (t - pendingExit p - pendingExcluded p - cost)
            update f = onThread (stateCurrent st) f
        in case (pointKind info, threadStack th) of
            (Reception, _) -> update (\th' -> th' { threadReception = Just (t, 0) }) st
            (NextReception, _) ->
                let closed = case (threadPending th, threadDispatch th) of
                        (Just p, Just (action, first)) ->
                            \st' -> emit (pendingSample p) st' { stateDispatches = DispatchSample action (first + sincePending p) : stateDispatches st' }
                        (Just p, Nothing) -> emit (pendingSample p)
                        _ -> id
                in update (\th' -> th' { threadPending = Nothing, threadDispatch = Nothing }) (closed st)
            (Entry, []) ->
                let action = (pointClass info, maybe "" id (pointMember info))
                    (before, dispatch) = case (threadPending th, threadReception th) of
                        (Just p, _) -> (emit (pendingSample p) { sampleSelf = sampleSelf (pendingSample p) + sincePending p }, threadDispatch th)
                        (Nothing, Just (r, excluded)) -> (id, Just (action, max 0 (t - r - excluded - cost)))
                        (Nothing, Nothing) -> (id, threadDispatch th)
                    (stack', st', _) = applyPoint t info [] (before st)
                in update (\th' -> th' { threadStack = stack', threadPending = Nothing, threadReception = Nothing,
                                         threadDispatch = dispatch }) st'
            -- | Nothing runs after a member that ends in a reboot: its sample waits for nothing, and its activation ends there
            (FinalExit, _) ->
                let (_, st', ended) = applyPoint t info (threadStack th) st
                in update (const emptyThread) (maybe id emit ended st')
            _ ->
                let (stack', st', ended) = applyPoint t info (threadStack th) st
                in case (ended, stack') of
                    -- | An action that ends with nothing open waits for what the thread does next
                    (Just sample, []) -> update (\th' -> th' { threadStack = [], threadPending = Just (Pending sample t 0) }) st'
                    _ -> update (\th' -> th' { threadStack = stack' }) (maybe id emit ended st')

    -- | Applies a point to a stack of activations, and gives the sample of the member it ends, if any
    applyPoint t info stack st =
        let member = (pointClass info, maybe "" id (pointMember info))
            frame kind = Frame member kind t Nothing Nothing 0 0 0 S.empty 0 0
            -- | The activation that called takes away the interval of the one that ends, and counts the call
            returnTo cycles rest = case excludeTop cycles rest of
                f' : others -> f' { frameCalls = frameCalls f' + 1 } : others
                [] -> []
            pointsOf f = (framePoints f + 1 + frameCalls f) * cost
            (operation, target) = maybe ("", "") id (pointCall info)
            discard = (stack, st { stateDiscarded = stateDiscarded st + 1 }, Nothing)
            -- | A final exit ends its member as an exit does
            applied = if pointKind info == FinalExit then Exit else pointKind info
        in case (applied, stack) of
            (Entry, _) -> (frame MemberFrame : stack, st, Nothing)
            (E0, _) -> (frame ProcedureFrame : stack, st, Nothing)
            (CallStart, _) -> (frame (CallFrame operation target) : stack, st, Nothing)
            (CallEnd, f : rest) | frameMember f == member && frameKind f == CallFrame operation target ->
                (returnTo (t - frameStart f) rest,
                 st { stateCalls = CallSample member operation target (t - frameStart f - frameExcluded f - cost) : stateCalls st },
                 Nothing)
            (E1, f : rest) | frameMember f == member && frameKind f == ProcedureFrame ->
                (f { frameBody = Just (t, frameExcluded f) } : rest, st, Nothing)
            (X1, f : rest) | frameMember f == member && frameKind f == ProcedureFrame ->
                (f { frameBodyEnd = Just (t, frameExcluded f) } : rest, st, Nothing)
            (Branch, f : rest) | frameMember f == member ->
                (f { framePoints = framePoints f + 1, frameBranches = maybe id S.insert (pointStart info) (frameBranches f) } : rest,
                 st, Nothing)
            (Exit, f : rest) | frameMember f == member && frameKind f == MemberFrame ->
                let self = (t - frameStart f) - frameExcluded f - pointsOf f
                in (returnTo (t - frameStart f) rest, st,
                    Just (Sample member self (frameBranches f) (frameStart f) (frameInterrupts f) (frameSwitches f)))
            (X0, f : rest) | frameMember f == member && frameKind f == ProcedureFrame ->
                case (frameBody f, frameBodyEnd f) of
                    -- | Each phase takes away only what was excluded during it
                    (Just (e1, beforeBody), Just (x1, beforeUnlock)) ->
                        let self = (x1 - e1) - (beforeUnlock - beforeBody) - pointsOf f
                            lock = (e1 - frameStart f) - beforeBody - cost
                            unlock = (t - x1) - (frameExcluded f - beforeUnlock) - cost
                        in (returnTo (t - frameStart f) rest,
                            st { stateSamples = Sample member self (frameBranches f) e1 (frameInterrupts f) (frameSwitches f)
                                     : stateSamples st,
                                 stateLocks = LockSample member lock unlock : stateLocks st },
                            Nothing)
                    _ -> discard
            _ -> discard

-- | The paths of a sample: the paths whose branches hold every branch seen, the fewest left unseen first,
-- which are the ifs without else that were not entered; or, when none holds them, as with the branches of
-- a loop that went different ways, every path whose branches were all seen.
pathsOf :: [(String, S.Set (Int, Int))] -> S.Set (Int, Int) -> [String]
pathsOf paths seen =
    let known = S.unions (map snd paths)
        observed = S.intersection seen known
        holding = [ (name, S.size (S.difference branches observed)) | (name, branches) <- paths, observed `S.isSubsetOf` branches ]
    in case holding of
        [] -> [ name | (name, branches) <- paths, branches `S.isSubsetOf` observed ]
        _ -> let fewest = snd (minimumBy (comparing snd) holding) in [ name | (name, missing) <- holding, missing == fewest ]

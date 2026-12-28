-- | The decoder of the trace: the times of the items, the cost of a point, the self times and the paths.
module Runner.TraceDecodeSpec (spec) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word (Word32)
import Runner.TraceDecode
import Test.Hspec

-- | The points of the example: the loop of the task of CWorker, its action work, the procedure add and the handler tick.
points :: M.Map Word32 PointInfo
points = M.fromList
    [ (1, PointInfo Reception "CWorker" Nothing Nothing Nothing)
    , (2, PointInfo Entry "CWorker" (Just "work") Nothing Nothing)
    , (3, PointInfo Branch "CWorker" (Just "work") (Just (27, 9)) Nothing)
    , (4, PointInfo E0 "CAccumulator" (Just "add") Nothing Nothing)
    , (5, PointInfo E1 "CAccumulator" (Just "add") Nothing Nothing)
    , (6, PointInfo X1 "CAccumulator" (Just "add") Nothing Nothing)
    , (7, PointInfo X0 "CAccumulator" (Just "add") Nothing Nothing)
    , (8, PointInfo Exit "CWorker" (Just "work") (Just (39, 9)) Nothing)
    , (9, PointInfo Entry "CTick" (Just "tick") Nothing Nothing)
    , (10, PointInfo Exit "CTick" (Just "tick") (Just (70, 9)) Nothing)
    , (11, PointInfo CallStart "CWorker" (Just "work") Nothing (Just ("alloc", "pool")))
    , (12, PointInfo CallEnd "CWorker" (Just "work") Nothing (Just ("alloc", "pool")))
    , (13, PointInfo NextReception "CWorker" Nothing Nothing Nothing)
    , (14, PointInfo Entry "CWorker" (Just "next") Nothing Nothing)
    , (15, PointInfo Exit "CWorker" (Just "next") (Just (50, 9)) Nothing)
    ]

point :: Integer -> Word32 -> Item
point t = Item t 0

-- | The vector of the routines of the clock.
clock :: Word32
clock = 0xFFFFFFFF

-- | An activation of work on the thread 7, with a tick that hands the processor to the thread 8 and a handler.
activation :: [Item]
activation =
    [ point 0 0, point 10 0                      -- two calibration points: a point costs 10
    , Item 100 2 7                               -- the thread 7 takes the processor
    , Item 110 1 3, point 120 1                  -- the event of the task and its reception
    , point 150 2                                -- entry of work: a dispatch of 150 - 120 - 10 = 20
    , point 160 3                                -- branch of the if
    , Item 1000 3 clock, Item 1002 5 0, Item 1010 4 clock   -- the routine of the tick that writes the UPTIME: 10 cycles
    , Item 1010 2 8                              -- the tick hands the processor to the thread 8
    , Item 1500 2 7                              -- and the thread 7 comes back after 490
    , point 2000 4, point 2020 5, point 2050 6, point 2080 7   -- add: lock 10, body 20, unlock 20, 80 in all
    , Item 2500 3 5, Item 2505 1 2               -- the interrupt 5 and the event of its handler
    , point 2510 9, point 2530 10, Item 2530 4 5 -- the activation of the handler, and the exit: 30 cycles
    , point 3000 8                               -- exit of work
    , point 3050 13                              -- the return to the loop of the task: 50 - 10 of the dispatch
    ]

bytesOf :: [(Word32, Word32)] -> BS.ByteString
bytesOf = BL.toStrict . BB.toLazyByteString . foldMap (\(s, d) -> BB.word32LE s <> BB.word32LE d)

spec :: Spec
spec = do
  describe "timeline" $ do
    it "takes the upper bits from an UPTIME and extends the next items across a turn of the 28 bits" $
      timeline (bytesOf [(0xFFFFFF05, 1), (0x00000020, 9)])
        `shouldBe` [Item (2 ^ (28 :: Int) + 0x0FFFFFF0) 5 1, Item (2 * 2 ^ (28 :: Int) + 2) 0 9]
    it "drops the items after a gap until the next UPTIME" $
      timeline (bytesOf [(0x105, 0), (0xF, 3), (0x200, 4), (0x305, 0)])
        `shouldBe` [Item 0x10 5 0, Gap, Item 0x30 5 0]

  describe "calibration" $
    it "is the shortest gap between two calibration points" $
      calibration [point 0 0, point 12 0, point 22 0, point 40 5] `shouldBe` 10

  describe "tickHeadTail" $ do
    it "takes from a gap with a tick its visible span and the shortest gap of the same pair of points" $
      -- the pair (1, 2) takes 25 with nothing between; with a tick whose routines span from 110 to 130 it takes 100
      tickHeadTail [ point 0 1, point 25 2, point 100 1, Item 110 3 clock, Item 112 5 0, Item 120 4 clock
                   , Item 122 3 clock, Item 130 4 clock, point 200 2 ]
        `shouldBe` [100 - 20 - 25]
    it "leaves out a gap with a thread switch or another interrupt" $
      tickHeadTail [ point 0 1, point 25 2, point 100 1, Item 110 3 clock, Item 130 4 clock, Item 140 2 8, point 200 2
                   , point 300 1, Item 310 3 clock, Item 330 4 clock, Item 340 3 5, Item 350 4 5, point 400 2 ]
        `shouldBe` []

  describe "isrSwitches" $ do
    it "gives the greater of the entry and the exit of an interrupt raised inside the body of a procedure" $
      -- E1 at 0, the interrupt 5 from 40 to 100 with a handler inside, X1 at 125: entry 40 - 10, exit 25 - 10
      isrSwitches points 10 [ point 0 5, Item 40 3 5, Item 45 1 2, point 50 9, point 70 10, Item 100 4 5, point 125 6 ]
        `shouldBe` [30]
    it "leaves out a body with a tick between its points and the interrupt" $
      isrSwitches points 10 [ point 0 5, Item 10 3 clock, Item 20 4 clock, Item 40 3 5, Item 100 4 5, point 125 6 ]
        `shouldBe` []

  describe "contextSwitches" $ do
    -- An activation of next whose send hands over the processor to the thread 8: entry at 10000, the switch at 10700,
    -- the reception of the receiver at 11060 and its next reception at 11370, the switch back at 11800, exit at 12050
    let handed = [ point 10000 14, Item 10700 2 8, Item 10930 1 3, point 11060 1, point 11200 2, point 11300 8, point 11370 13
                 , Item 11800 2 7, point 12050 15 ]
        -- Two activations of next whose send hands over nothing: 520 and 500 cycles from the entry to the exit
        alone = [ point 100 14, point 620 15, point 1000 14, point 1500 15 ]
    it "gives the switch in less the shortest send alone, the switch out, and what the sender runs around them" $
      -- the send alone is 500 - 10; in 1060 - 490 - 30, out 680 - 20, around (700 - 10) + (250 - 10) - 490
      contextSwitches points 10 (alone ++ handed) `shouldBe` ContextSwitches [540] [660] [] [] [440]
    it "gives only the switch out of an action with no send alone" $
      contextSwitches points 10 handed `shouldBe` ContextSwitches [] [660] [] [] []
    it "takes a send with a tick between its entry and the switch as a task that the tick wakes" $
      -- the exit of the clock at 10200 and the reception at 11060: 860 - 30
      contextSwitches points 10 (take 1 handed ++ [Item 10100 3 clock, Item 10200 4 clock] ++ drop 1 handed)
        `shouldBe` ContextSwitches [] [] [] [830] []
    it "leaves out a send whose receiver does not block right after its next reception" $
      contextSwitches points 10 (take 7 handed ++ [Item 11500 3 clock, Item 11600 4 clock] ++ drop 7 handed)
        `shouldBe` ContextSwitches [] [] [] [] []
    it "gives the switch from the exit of an interrupt to the reception of the task it wakes" $
      -- the exit of the interrupt 5 at 520, the switch, the event and the reception at 1260: 740 - 30
      contextSwitches points 10 [ point 0 5, Item 150 3 5, Item 520 4 5, Item 900 2 8, Item 1130 1 2, point 1260 1 ]
        `shouldBe` ContextSwitches [] [] [710] [] []
    it "gives apart the switch to the task that the tick wakes, from the last exit of the routines of the clock" $
      -- two routines of the clock, the second one out at 520, and the reception at 1260: 740 - 30
      contextSwitches points 10 [ Item 100 3 clock, Item 140 4 clock, Item 150 3 clock, Item 520 4 clock, Item 900 2 8
                                , Item 1130 1 2, point 1260 1 ]
        `shouldBe` ContextSwitches [] [] [] [710] []

  describe "decodeCore, a member that ends in a reboot" $ do
    let rebooting = M.insert 16 (PointInfo FinalExit "CWorker" (Just "work") (Just (45, 9)) Nothing) points
        -- the reception at 100, entry of work at 150, the branch at 160, the point before the reboot at 400 and nothing more
        decoded = decodeCore rebooting 10 0 [ Item 90 2 7, Item 95 1 3, point 100 1, point 150 2, point 160 3, point 400 16 ]
    it "gives the sample of the member up to the point before the reboot" $
      -- 400 - 150 less its two own points, the branch and the exit
      [ (sampleMember s, sampleSelf s, sampleBranches s) | s <- decodedSamples decoded ]
        `shouldBe` [(("CWorker", "work"), 230, S.fromList [(27, 9)])]
    it "leaves nothing open" $
      decodedDiscarded decoded `shouldBe` 0

  describe "interruptWindows" $ do
    let none = InterruptWindows [] [] [] [] []
    it "gives the routine of a timer and of an interrupt that only wake a task" $
      -- a window of the clock and one of the interrupt 5 with nothing inside: 300 - 10 and 200 - 10
      interruptWindows points 10 [ Item 1000 3 clock, Item 1300 4 clock, Item 5000 3 5, Item 5200 4 5 ]
        `shouldBe` none { windowsTimerToTask = [290], windowsInterruptToTask = [190] }
    it "gives what surrounds the action of a handler in the window of its timer and in that of its interrupt" $
      -- the entry of the window, the event, the action of tick from 100 to 400 and the exit at 520: 100 + 120 - 30
      interruptWindows points 10 [ Item 0 3 clock, Item 50 1 2, point 100 9, point 400 10, Item 520 4 clock
                                 , Item 2000 3 5, Item 2050 1 2, point 2100 9, point 2400 10, Item 2520 4 5 ]
        `shouldBe` none { windowsTimerHandler = [190], windowsInterruptHandler = [190] }
    it "leaves the routine that writes the UPTIME out, and gives the kernel between two routines of the clock" $
      -- the routine of the UPTIME, 70 cycles of the kernel less a point, and the routine of a timer to a task
      interruptWindows points 10 [ Item 0 3 clock, Item 5 5 0, Item 30 4 clock, Item 100 3 clock, Item 400 4 clock ]
        `shouldBe` none { windowsTimerToTask = [290], windowsBetweenTimers = [60] }
    it "leaves out the handler whose window ends without the exit of its action right before" $
      interruptWindows points 10 [ Item 0 3 5, Item 50 1 2, point 100 9, point 400 10, point 450 8, Item 520 4 5 ]
        `shouldBe` none
    it "takes the interrupts nested in the action of a handler as part of the action" $
      interruptWindows points 10 [ Item 0 3 5, Item 50 1 2, point 100 9, Item 200 3 6, Item 300 4 6, point 400 10, Item 520 4 5 ]
        `shouldBe` none { windowsInterruptHandler = [190] }

  describe "eventReceptions" $ do
    it "gives the reception of an event that the task finds in its queue" $
      -- the next reception at 1000, the event and the reception at 1200: 200 - 20
      eventReceptions points 10 [ point 900 8, point 1000 13, Item 1130 1 3, point 1200 1 ] `shouldBe` [180]
    it "leaves out a reception that blocks" $
      eventReceptions points 10 [ point 1000 13, Item 1100 2 9, Item 5000 2 7, Item 5130 1 3, point 5200 1 ] `shouldBe` []
    it "leaves out a reception with a tick between its points" $
      eventReceptions points 10 [ point 1000 13, Item 1050 3 clock, Item 1090 4 clock, Item 1130 1 3, point 1200 1 ] `shouldBe` []

  describe "decodeCore" $ do
    let decoded = decodeCore points 10 0activation
        sampleOf member = [ (sampleSelf s, sampleBranches s) | s <- decodedSamples decoded, sampleMember s == member ]
    it "takes from work its children, the window of the tick, the time away, the handler and its points" $
      -- (3000 - 150) - (10 + 490 + 80 + 30) - 3 * 10: its entry and exit, its branch and its call to add are 3 points
      sampleOf ("CWorker", "work") `shouldBe` [(2210, S.fromList [(27, 9)])]
    it "counts the interrupts and the times away from the processor of each sample" $
      -- work takes the tick and the interrupt 5, and leaves the processor once; add and tick take nothing
      [ (sampleMember s, sampleInterrupts s, sampleSwitches s) | s <- decodedSamples decoded ]
        `shouldMatchList` [ (("CWorker", "work"), 2, 1), (("CAccumulator", "add"), 0, 0), (("CTick", "tick"), 0, 0) ]
    it "gives the dispatch of the activation to the action it led to" $
      -- 20 from the reception to the entry of work and 40 from its exit back to the loop
      [ (dispatchAction d, dispatchCost d) | d <- decodedDispatches decoded ] `shouldBe` [(("CWorker", "work"), 60)]
    it "gives the body of a procedure from E1 to X1" $
      sampleOf ("CAccumulator", "add") `shouldBe` [(20, S.empty)]
    it "gives the activation of a handler inside the window of its interrupt" $
      sampleOf ("CTick", "tick") `shouldBe` [(10, S.empty)]
    it "gives the lock and the unlock of a procedure" $
      [ (lockCost l, unlockCost l) | l <- decodedLocks decoded ] `shouldBe` [(10, 20)]
    it "discards nothing when every activation closes" $
      decodedDiscarded decoded `shouldBe` 0
    it "takes the time away during the lock from the lock and not from the body" $ do
      -- E0 at 0, the thread 7 leaves the processor at 20 and comes back at 520, E1 at 540, X1 at 600, X0 at 630
      let locked = decodeCore points 10 0[Item 0 2 7, point 0 4, Item 20 2 8, Item 520 2 7, point 540 5, point 600 6, point 630 7]
      [ (lockCost l, unlockCost l) | l <- decodedLocks locked ] `shouldBe` [(540 - 500 - 10, 30 - 10)]
      [ sampleSelf s | s <- decodedSamples locked ] `shouldBe` [60 - 10]
    it "takes a call to the platform from the member that makes it and gives its cost" $ do
      -- entry at 0, alloc from 100 to 160, exit at 300 and back to the loop at 320: the alloc costs 160 - 100 - 10
      let calls = decodeCore points 10 0[point 0 2, point 100 11, point 160 12, point 300 8, point 320 13]
      [ sampleSelf s | s <- decodedSamples calls ] `shouldBe` [300 - 60 - 2 * 10]
      [ (callOperation c, callTarget c, callCost c) | c <- decodedCalls calls ] `shouldBe` [("alloc", "pool", 50)]
    it "gives the call to the action that continues, and the return to the loop to the dispatch of the first one" $ do
      -- reception at 0, work from 30 to 100, continues to next from 130 to 200, back to the loop at 230
      let chain = decodeCore points 10 0[point 0 1, point 30 2, point 100 8, point 130 14, point 200 15, point 230 13]
      [ (sampleMember s, sampleSelf s) | s <- decodedSamples chain ]
        `shouldBe` [(("CWorker", "work"), 70 - 10 + 20), (("CWorker", "next"), 70 - 10)]
      [ (dispatchAction d, dispatchCost d) | d <- decodedDispatches chain ] `shouldBe` [(("CWorker", "work"), 20 + 20)]
      decodedDiscarded chain `shouldBe` 0
    it "takes an interrupt from the dispatch between the reception and the entry of the action" $ do
      -- reception at 120, an interrupt from 130 to 230, work from 250 to 300, back to the loop at 340
      let interrupted = decodeCore points 10 0[Item 0 2 7, point 120 1, Item 130 3 0, Item 230 4 0, point 250 2, point 300 8, point 340 13]
      [ (dispatchAction d, dispatchCost d) | d <- decodedDispatches interrupted ]
        `shouldBe` [(("CWorker", "work"), (250 - 120 - 100 - 10) + (340 - 300 - 10))]
    it "takes an interrupt nested in a handler from the handler and not twice from the thread" $ do
      -- work from 0; the interrupt 5 from 100 to 200 runs tick from 110 to 190, interrupted from 130 to 160
      let nested = decodeCore points 10 0[ point 0 2, Item 100 3 5, Item 105 1 2, point 110 9
                                        , Item 130 3 6, Item 160 4 6, point 190 10, Item 200 4 5, point 300 8 ]
      [ (sampleMember s, sampleSelf s) | s <- decodedSamples nested ]
        `shouldBe` [(("CTick", "tick"), 80 - 30 - 10)]
      decodedDiscarded nested `shouldBe` 1
      -- work is still pending, so it is checked once its activation ends
      [ sampleSelf s | s <- decodedSamples (decodeCore points 10 0[ point 0 2, Item 100 3 5, Item 105 1 2, point 110 9
                                                                  , Item 130 3 6, Item 160 4 6, point 190 10, Item 200 4 5
                                                                  , point 300 8, point 320 13 ]), sampleMember s == ("CWorker", "work") ]
        `shouldBe` [300 - 100 - 10]
    it "takes from the activation that a tick interrupts the head and the tail of the tick" $ do
      -- work from 0 to 300 with a tick whose routine spans from 100 to 120, and a head and tail of 15
      let ticked = decodeCore points 10 15 [ point 0 2, Item 100 3 clock, Item 105 5 0, Item 120 4 clock, point 300 8, point 320 13 ]
      [ sampleSelf s | s <- decodedSamples ticked ] `shouldBe` [300 - 20 - 15 - 10]
    it "takes from the activation the work of the kernel between two routines of the clock of the same tick" $ do
      -- work from 0 to 300, a tick with routines from 100 to 110 and from 114 to 120, and a head and tail of 15
      let ticked = decodeCore points 10 15 [ point 0 2, Item 100 3 clock, Item 105 5 0, Item 110 4 clock
                                           , Item 114 3 clock, Item 120 4 clock, point 300 8, point 320 13 ]
      [ sampleSelf s | s <- decodedSamples ticked ] `shouldBe` [300 - 20 - 15 - 10]
    it "takes the head and the tail of a tick from the handler it interrupts" $ do
      -- the interrupt 5 from 100 to 200 runs tick from 110 to 190, and a tick falls inside it from 130 to 150
      let nested = decodeCore points 10 15 [ Item 100 3 5, Item 105 1 2, point 110 9, Item 130 3 clock, Item 140 5 0
                                           , Item 150 4 clock, point 190 10, Item 200 4 5 ]
      [ sampleSelf s | s <- decodedSamples nested ] `shouldBe` [80 - 20 - 15 - 10]
    it "discards a point inside a window with no handler open" $
      decodedDiscarded (decodeCore points 10 0[Item 0 3 clock, point 5 3, Item 10 4 clock]) `shouldBe` 1
    it "keeps an action that ended out of the samples until its activation ends" $
      decodedDiscarded (decodeCore points 10 0[point 0 2, point 100 8]) `shouldBe` 1
    it "discards the activations that a gap leaves open" $
      decodedDiscarded (decodeCore points 10 0(take 6 activation ++ [Gap])) `shouldBe` 1

  describe "pathsOf" $ do
    let ifElse = [("path0", S.fromList [(27, 9)]), ("path1", S.fromList [(33, 11)])]
        withoutElse = [("path0", S.fromList [(10, 1), (20, 1)]), ("path1", S.fromList [(10, 1), (30, 1)])]
    it "gives the path of the branches seen" $
      pathsOf ifElse (S.fromList [(27, 9)]) `shouldBe` ["path0"]
    it "ignores a branch that opens no path of its own" $
      pathsOf ifElse (S.fromList [(33, 11), (98, 15)]) `shouldBe` ["path1"]
    it "gives the path that enters an if without else that was not entered" $
      pathsOf withoutElse (S.fromList [(20, 1)]) `shouldBe` ["path0"]
    it "gives every path of a loop whose branches went different ways" $
      pathsOf withoutElse (S.fromList [(10, 1), (20, 1), (30, 1)]) `shouldBe` ["path0", "path1"]

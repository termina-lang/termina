{-# LANGUAGE OverloadedStrings #-}

-- | The times of the members by path, from samples and from a file of paths.
module Runner.TraceMembersSpec (spec) where

import Data.Aeson (Value, eitherDecode, object, (.=))
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Runner.TraceDecode (Sample(..))
import Runner.TraceMembers
import Test.Hspec

-- | The file of the paths of a module: work has a path through an if with an invoke and one with a regular block, and
-- check a single path through an if without else.
pathsFile :: Value
pathsFile = either error id $ eitherDecode
    "{ \"format\": 1, \"module\": \"tasks/worker\", \"members\": [\
    \  { \"class\": \"CWorker\", \"member\": \"work\", \"hash\": \"sha256:aa\", \"paths\": [\
    \    { \"name\": \"with_sum\", \"blocks\": [ { \"kind\": \"if\", \"start\": [27, 9], \"end\": [31, 9], \"blocks\": [\
    \        { \"kind\": \"for\", \"from\": 0, \"to\": 4, \"start\": [28, 13], \"end\": [30, 13], \"blocks\": [\
    \          { \"kind\": \"case\", \"start\": [29, 17], \"end\": [29, 40], \"blocks\": [] } ] } ] } ] },\
    \    { \"name\": \"path1\", \"blocks\": [ { \"kind\": \"block\", \"start\": [27, 9], \"end\": [33, 9] } ] } ] },\
    \  { \"class\": \"CMonitor\", \"member\": \"check\", \"hash\": \"sha256:bb\", \"paths\": [\
    \    { \"name\": \"path0\", \"blocks\": [ { \"kind\": \"if\", \"start\": [50, 9], \"end\": [52, 9], \"blocks\": [] } ] } ] } ] }"

models :: M.Map (String, String) MemberModel
models = modelsOf pathsFile

-- | A sample of a member with its self time, its branches, its interrupts and its times away from the processor.
sample :: (String, String) -> Integer -> [(Int, Int)] -> Int -> Int -> Sample
sample member self branches = Sample member self (S.fromList branches) 0

spec :: Spec
spec = do
  describe "modelsOf" $
    it "gives the hash of each member and the starts of the branches of each of its paths, at any depth" $
      models `shouldBe` M.fromList
        [ (("CWorker", "work"), MemberModel "sha256:aa" [("with_sum", S.fromList [(27, 9), (29, 17)]), ("path1", S.empty)])
        , (("CMonitor", "check"), MemberModel "sha256:bb" [("path0", S.fromList [(50, 9)])]) ]

  describe "memberTimes" $ do
    let work = ("CWorker", "work")
        check = ("CMonitor", "check")
        pathsOfMember member samples = fmap memberPaths (M.lookup member (memberTimes models samples))
    it "gives each sample to the path whose branches it went through, and counts those that were interrupted" $
      pathsOfMember work [ sample work 900 [(27, 9), (29, 17)] 0 0, sample work 950 [(27, 9), (29, 17)] 2 1, sample work 40 [] 0 0 ]
        `shouldBe` Just (M.fromList [ ("with_sum", PathTimes [950, 900] [900] 2 1 []), ("path1", PathTimes [40] [40] 0 0 []) ])
    it "does not take as measured a path whose branch the samples did not enter" $
      pathsOfMember check [ sample check 30 [] 0 0, sample check 31 [] 0 0 ]
        `shouldBe` Just (M.fromList [ ("path0", PathTimes [] [] 0 0 [31, 30]) ])
    it "gives every path of a member that was not run, with no samples" $
      pathsOfMember check [] `shouldBe` Just (M.fromList [ ("path0", PathTimes [] [] 0 0 []) ])
    it "gives the samples of a member with no file of paths to a single path, without a hash" $
      M.lookup ("CAccumulator", "add") (memberTimes models [ sample ("CAccumulator", "add") 20 [] 0 0 ])
        `shouldBe` Just (MemberTimes Nothing (M.fromList [ ("?", PathTimes [20] [20] 0 0 []) ]) 0)

  describe "membersSummary" $
    it "gives a line for each member and one for each of its paths" $
      membersSummary 1000000 (memberTimes models [ sample ("CWorker", "work") 1500 [(27, 9), (29, 17)] 1 0, sample ("CMonitor", "check") 30 [] 0 0 ])
        `shouldBe` [ "CMonitor.check", "    path0  not measured: 1 samples skipped a branch, worst 30.00 us"
                   , "CWorker.work", "    path1     not measured", "    with_sum  1 samples, worst 1.50 ms, mean 1.50 ms, 1 interrupted" ]

  describe "worstTimes" $
    it "gives the worst sample of each path measured, in seconds, and leaves out the paths with no samples" $
      worstTimes 1000 (memberTimes models [ sample ("CWorker", "work") 900 [(27, 9), (29, 17)] 0 0
                                          , sample ("CWorker", "work") 950 [(27, 9), (29, 17)] 2 1 ])
        `shouldBe` M.fromList [ (("CWorker", "work"), M.fromList [("with_sum", 0.95)]), (("CMonitor", "check"), M.empty) ]

  describe "mergeTimes" $ do
    let run = MeasuredRun "pynq" "0.8.0" "0.8.1" "run2"
        work = ("CWorker", "work")
        merged paths dispatches stored = mergeTimes run "tasks/worker" models (M.fromList paths) (M.fromList dispatches) stored
        measuredAs value hash termina osal name = object
            [ "value" .= (value :: Double), "origin" .= ("measured" :: String), "hash" .= (hash :: String)
            , "termina" .= (termina :: String), "osal" .= (osal :: String), "run" .= (name :: String) ]
        storedWith plt times = Just (object
            [ "format" .= (1 :: Int), "module" .= ("tasks/worker" :: String), plt .= object [ "CWorker" .= object times ] ])
    it "writes the time of each path measured and the dispatch of each action, with the hash of the member and the run" $
      fst (merged [(work, M.fromList [("with_sum", 0.5)])] [(work, 0.001)] Nothing) `shouldBe` object
        [ "format" .= (1 :: Int), "module" .= ("tasks/worker" :: String)
        , "pynq" .= object [ "CWorker" .= object
            [ "work" .= object [ "with_sum" .= measuredAs 0.5 "sha256:aa" "0.8.0" "0.8.1" "run2" ]
            , "$dispatch" .= object [ "work" .= measuredAs 0.001 "sha256:aa" "0.8.0" "0.8.1" "run2" ] ] ] ]
    it "keeps the greater of two times measured on the same code with the same versions, with its run" $ do
      let stored = storedWith "pynq" [ "work" .= object
            [ "with_sum" .= measuredAs 0.7 "sha256:aa" "0.8.0" "0.8.1" "run1", "path1" .= measuredAs 0.1 "sha256:aa" "0.8.0" "0.8.1" "run1" ] ]
      merged [(work, M.fromList [("with_sum", 0.5), ("path1", 0.2)])] [] stored `shouldBe`
        ( object [ "format" .= (1 :: Int), "module" .= ("tasks/worker" :: String), "pynq" .= object [ "CWorker" .= object [ "work" .= object
            [ "with_sum" .= measuredAs 0.7 "sha256:aa" "0.8.0" "0.8.1" "run1", "path1" .= measuredAs 0.2 "sha256:aa" "0.8.0" "0.8.1" "run2" ] ] ] ]
        , [] )
    it "replaces a time measured with other versions, also by a lower one, and keeps it when its path is not measured" $ do
      let stored = storedWith "pynq" [ "work" .= object
            [ "with_sum" .= measuredAs 0.7 "sha256:aa" "0.8.0" "0.8.0" "run1", "path1" .= measuredAs 0.1 "sha256:aa" "0.8.0" "0.8.0" "run1" ] ]
      merged [(work, M.fromList [("with_sum", 0.5)])] [] stored `shouldBe`
        ( object [ "format" .= (1 :: Int), "module" .= ("tasks/worker" :: String), "pynq" .= object [ "CWorker" .= object [ "work" .= object
            [ "with_sum" .= measuredAs 0.5 "sha256:aa" "0.8.0" "0.8.1" "run2", "path1" .= measuredAs 0.1 "sha256:aa" "0.8.0" "0.8.0" "run1" ] ] ] ]
        , [] )
    it "removes on every platform the times taken on other code, and gives those that the run does not measure" $ do
      let stored = Just (object
            [ "format" .= (1 :: Int), "module" .= ("tasks/worker" :: String)
            , "pynq" .= object [ "CWorker" .= object
                [ "work" .= object [ "with_sum" .= measuredAs 0.7 "sha256:old" "0.8.0" "0.8.1" "run1", "path1" .= measuredAs 0.1 "sha256:old" "0.8.0" "0.8.1" "run1" ]
                , "$dispatch" .= object [ "work" .= measuredAs 0.002 "sha256:old" "0.8.0" "0.8.1" "run1" ] ] ]
            , "nexys" .= object [ "CWorker" .= object [ "work" .= object [ "with_sum" .= measuredAs 0.9 "sha256:old" "0.8.0" "0.8.1" "run0" ] ] ] ])
      merged [(work, M.fromList [("with_sum", 0.5)])] [] stored `shouldBe`
        ( object [ "format" .= (1 :: Int), "module" .= ("tasks/worker" :: String), "pynq" .= object [ "CWorker" .= object [ "work" .= object
            [ "with_sum" .= measuredAs 0.5 "sha256:aa" "0.8.0" "0.8.1" "run2" ] ] ] ]
        , [ RemovedTime "nexys" "CWorker" "work" "with_sum" False, RemovedTime "pynq" "CWorker" "$dispatch" "work" False
          , RemovedTime "pynq" "CWorker" "work" "path1" False ] )
    it "removes the times of the paths and of the members that no longer exist" $ do
      let stored = storedWith "pynq" [ "work" .= object [ "path7" .= measuredAs 0.7 "sha256:aa" "0.8.0" "0.8.1" "run1" ]
                                     , "gone" .= object [ "path0" .= object [ "value" .= (0.3 :: Double), "origin" .= ("manual" :: String) ] ] ]
      merged [] [] stored `shouldBe`
        ( object [ "format" .= (1 :: Int), "module" .= ("tasks/worker" :: String) ]
        , [ RemovedTime "pynq" "CWorker" "gone" "path0" True, RemovedTime "pynq" "CWorker" "work" "path7" True ] )
    it "keeps a time written by hand with no hash until its path is measured" $ do
      let manual = object [ "value" .= (0.3 :: Double), "origin" .= ("manual" :: String), "note" .= ("estimate" :: String) ]
          stored = storedWith "pynq" [ "work" .= object [ "with_sum" .= manual, "path1" .= manual ] ]
      merged [(work, M.fromList [("with_sum", 0.2)])] [] stored `shouldBe`
        ( object [ "format" .= (1 :: Int), "module" .= ("tasks/worker" :: String), "pynq" .= object [ "CWorker" .= object [ "work" .= object
            [ "with_sum" .= measuredAs 0.2 "sha256:aa" "0.8.0" "0.8.1" "run2", "path1" .= manual ] ] ] ]
        , [] )

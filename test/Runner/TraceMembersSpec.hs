{-# LANGUAGE OverloadedStrings #-}

-- | The times of the members by path, from samples and from a file of paths.
module Runner.TraceMembersSpec (spec) where

import Data.Aeson (Value, eitherDecode)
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

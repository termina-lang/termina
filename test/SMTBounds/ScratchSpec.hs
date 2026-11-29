module SMTBounds.ScratchSpec (spec) where

import Pipeline.Common
import Golden
import Test.Hspec

scratch :: String
scratch =
    "function first(buf : &[u32; 4], i : usize) -> u32 {\n" ++
    " return buf[i];\n" ++
    "}\n"
spec :: Spec
spec =
    describe "Scratch" $
        it "Reports my first program" $
            goldenJSON "scratch" (runChecksReport scratch)
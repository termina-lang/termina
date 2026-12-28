-- | The hash of the code of a member, which tells whether a time measured on it still holds.
module Pipeline.Positive.MemberHashSpec (spec) where

import Pipeline.Common

import qualified Data.Map.Strict as M
import Data.Text (Text)
import Test.Hspec

-- | A module of types: a struct inside another, with some more fields in the inner one, and a function with a body.
libTypes :: String -> String -> String
libTypes headerFields twiceBody =
    "struct Header {\n" ++
    "    id : u16;\n" ++
    headerFields ++
    "    len : u16;\n" ++
    "};\n" ++
    "\n" ++
    "struct Sample {\n" ++
    "    hdr : Header;\n" ++
    "    value : u32;\n" ++
    "};\n" ++
    "\n" ++
    "function twice(v : u32) -> u32 {\n" ++
    "    return " ++ twiceBody ++ ";\n" ++
    "}"

-- | A resource class with some more fields, whose procedure put takes a Sample and runs some more statements, and whose
-- procedure count calls twice.
mainModule :: String -> String -> String -> String
mainModule header classFields putStatements =
    "import lib.types;\n" ++
    header ++
    "interface IStore {\n" ++
    "    procedure put(&mut self, s : Sample);\n" ++
    "    procedure count(&mut self, n : &mut u32);\n" ++
    "};\n" ++
    "\n" ++
    "resource class CStore provides IStore {\n" ++
    "    total : u32;\n" ++
    classFields ++
    "\n" ++
    "    procedure put(&mut self, s : Sample) {\n" ++
    "        self->total = s.value;\n" ++
    putStatements ++
    "        return;\n" ++
    "    }\n" ++
    "\n" ++
    "    procedure count(&mut self, n : &mut u32) {\n" ++
    "        *n = twice(self->total);\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};"

hashes :: String -> String -> Either Text (M.Map (String, String) String)
hashes types main = runMemberHashes [("lib/types", types), ("test", main)]

baseline :: Either Text (M.Map (String, String) String)
baseline = hashes (libTypes "" "v + v") (mainModule "\n" "" "")

-- | The members whose hash differs from the one of the baseline.
changed :: Either Text (M.Map (String, String) String) -> Either Text [(String, String)]
changed other = do
    reference <- baseline
    hashed <- other
    return [ member | (member, hash) <- M.toList hashed, M.lookup member reference /= Just hash ]

spec :: Spec
spec = do
  describe "Hash of the code of a member" $ do
    it "Gives a hash to each member with a body" $
      fmap M.keys baseline `shouldBe` Right [("CStore", "count"), ("CStore", "put")]
    it "Holds when the code moves and a comment is added" $
      changed (hashes (libTypes "" "v + v") (mainModule "\n// The store\n\n\n" "" "")) `shouldBe` Right []
    it "Changes for the members that call a function whose body changes" $
      changed (hashes (libTypes "" "v + v + v") (mainModule "\n" "" "")) `shouldBe` Right [("CStore", "count")]
    it "Changes for the members that use a struct when a struct inside it gets a field" $
      changed (hashes (libTypes "    kind : u16;\n" "v + v") (mainModule "\n" "" "")) `shouldBe` Right [("CStore", "put")]
    it "Changes for every member of a class that gets a field, also for those that do not use it" $
      changed (hashes (libTypes "" "v + v") (mainModule "\n" "    spare : u32;\n" "        self->spare = self->spare + s.value;\n"))
        `shouldBe` Right [("CStore", "count"), ("CStore", "put")]
    it "Changes for a member that does not use a struct when the struct is the type of a field of its class" $ do
      let countWith headerFields =
            fmap (M.lookup ("CStore", "count")) (hashes (libTypes headerFields "v + v")
              (mainModule "\n" "    last : Header;\n" "        self->last = s.hdr;\n        self->total = self->last.len as u32;\n"))
      fmap (/= Nothing) (countWith "") `shouldBe` Right True
      countWith "    kind : u16;\n" `shouldNotBe` countWith ""

-- | The self reference of the member functions: a member function calls only
-- those of its class that take the same self reference or a weaker one
-- (&self < &priv self < &mut self), an action takes &priv self, a method that
-- only reads self takes &self, and the read of a fixed-location field is a
-- write through self.
module Semantic.Negative.SelfReferenceSpec (spec) where

import Pipeline.Common (compileErrorCode)

import Control.Monad (forM_)
import Data.Text (pack)
import Test.Hspec

-- | A resource whose method @caller@ calls the method @callee@, each one with
-- the self reference given, and each one writing self unless it takes &self.
calls :: String -> String -> String
calls caller callee =
    "interface I {\n" ++
    "    procedure p(&mut self);\n" ++
    "};\n" ++
    "resource class R provides I {\n" ++
    "    count : u32;\n" ++
    "    method callee(" ++ callee ++ ") -> u32 {\n" ++
    writes callee ++
    "        return self->count;\n" ++
    "    }\n" ++
    "    method caller(" ++ caller ++ ") -> u32 {\n" ++
    writes caller ++
    "        return self->callee();\n" ++
    "    }\n" ++
    "    procedure p(&mut self) {\n" ++
    "        self->count = self->caller();\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

-- | A write to self, in a member function that does not take &self.
writes :: String -> String
writes "&self" = ""
writes _ = "        self->count = self->count + 1;\n"

-- | A resource whose method @m@ takes the self reference given and has the
-- body given, and whose procedure uses every field and calls it.
method :: String -> String -> String
method self body =
    "struct Regs {\n" ++
    "    status : u32;\n" ++
    "};\n" ++
    "interface IDev {\n" ++
    "    procedure write(&mut self, x : u32);\n" ++
    "};\n" ++
    "interface I {\n" ++
    "    procedure p(&mut self);\n" ++
    "};\n" ++
    "resource class R provides I {\n" ++
    "    count : u32;\n" ++
    "    regs : loc Regs;\n" ++
    "    dev : access IDev;\n" ++
    "    method m(" ++ self ++ ") -> u32 {\n" ++
    body ++
    "    }\n" ++
    "    procedure p(&mut self) {\n" ++
    "        self->dev.write(self->regs.status);\n" ++
    "        let v : u32 = self->m();\n" ++
    "        self->count = self->count + v;\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

-- | (what the method does, self reference, body, error)
methodCases :: [(String, String, String, Maybe String)]
methodCases =
  [ ("only reads a field", "&priv self", "        return self->count;\n", Just "SE-249")
  , ("only reads a field", "&mut self", "        return self->count;\n", Just "SE-249")
  , ("only reads a field", "&self", "        return self->count;\n", Nothing)
  , ("does not use self", "&priv self", "        return 0;\n", Just "VUE-004")
  , ("writes a field", "&priv self", "        self->count = 0;\n        return 0;\n", Nothing)
  , ("takes &out of a field", "&mut self", "        set(&out self->count);\n        return 0;\n", Nothing)
  , ("calls a procedure &mut self through a port", "&priv self",
      "        self->dev.write(self->count);\n        return 0;\n", Nothing)
  , ("reads a fixed-location field", "&priv self", "        return self->regs.status;\n", Nothing)
  , ("reads a fixed-location field", "&self", "        return self->regs.status;\n", Just "SE-250")
  ]

-- | (self reference of the caller, of the callee, error)
callCases :: [(String, String, Maybe String)]
callCases =
  [ ("&self", "&self", Nothing)
  , ("&self", "&priv self", Just "SE-248")
  , ("&self", "&mut self", Just "SE-248")
  , ("&priv self", "&self", Nothing)
  , ("&priv self", "&priv self", Nothing)
  , ("&priv self", "&mut self", Just "SE-248")
  , ("&mut self", "&self", Nothing)
  , ("&mut self", "&priv self", Nothing)
  , ("&mut self", "&mut self", Nothing)
  ]

-- | A task class whose viewer @get@ is called from the action, which takes the
-- self reference given.
taskAction :: String -> String
taskAction self =
    "task class T {\n" ++
    "    timer_port : sink TimeVal triggers tick;\n" ++
    "    count : u32;\n" ++
    "    viewer get(&self) -> u32 {\n" ++
    "        return self->count;\n" ++
    "    }\n" ++
    "    action tick(" ++ self ++ ", _t : TimeVal) {\n" ++
    "        let c : u32 = self->get();\n" ++
    "        self->count = c + 1;\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

-- | A function that assigns what its &out parameter points to.
setFunction :: String
setFunction =
    "function set(x : &out u32) {\n" ++
    "    *x = 0;\n" ++
    "    return;\n" ++
    "}\n"

-- | A handler class whose action takes the self reference given.
handlerAction :: String -> String
handlerAction self =
    "handler class H {\n" ++
    "    snk : sink u32 triggers act;\n" ++
    "    action act(" ++ self ++ ", _v : u32) {\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

spec :: Spec
spec = describe "Semantic: self references of the member functions" $ do

  forM_ methodCases $ \(what, self, body, code) ->
    it ("a method with " ++ self ++ " that " ++ what ++ maybe "" (\c -> " (" ++ c ++ ")") code) $
      compileErrorCode (setFunction ++ method self body) `shouldBe` fmap pack code

  forM_ callCases $ \(caller, callee, code) ->
    it ("a method with " ++ caller ++ " calling one with " ++ callee ++ maybe "" (\c -> " (" ++ c ++ ")") code) $
      compileErrorCode (calls caller callee) `shouldBe` fmap pack code

  it "rejects an action of a task class with &self (SE-206)" $
    compileErrorCode (taskAction "&self") `shouldBe` Just (pack "SE-206")

  it "rejects an action of a task class with &mut self (SE-206)" $
    compileErrorCode (taskAction "&mut self") `shouldBe` Just (pack "SE-206")

  it "accepts an action of a task class with &priv self that calls a viewer" $
    compileErrorCode (taskAction "&priv self") `shouldBe` Nothing

  it "rejects an action of a handler class with &self (SE-207)" $
    compileErrorCode (handlerAction "&self") `shouldBe` Just (pack "SE-207")

  it "rejects the read of a fixed-location field in a viewer (SE-250)" $
    compileErrorCode
      ("struct Regs {\n" ++
       "    status : u32;\n" ++
       "};\n" ++
       "task class T {\n" ++
       "    timer_port : sink TimeVal triggers tick;\n" ++
       "    regs : loc Regs;\n" ++
       "    count : u32;\n" ++
       "    viewer status(&self) -> u32 {\n" ++
       "        return self->regs.status;\n" ++
       "    }\n" ++
       "    action tick(&priv self, _t : TimeVal) {\n" ++
       "        self->count = self->status();\n" ++
       "        return;\n" ++
       "    }\n" ++
       "};\n") `shouldBe` Just (pack "SE-250")

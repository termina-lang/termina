-- | The self reference of the member functions: a member function calls only
-- those of its class that take the same self reference or a weaker one
-- (&self < &priv self < &mut self), and an action takes &priv self.
module Semantic.Negative.SelfReferenceSpec (spec) where

import Pipeline.Common (compileErrorCode)

import Control.Monad (forM_)
import Data.Text (pack)
import Test.Hspec

-- | A resource whose method @caller@ calls the method @callee@, each one with
-- the self reference given.
calls :: String -> String -> String
calls caller callee =
    "interface I {\n" ++
    "    procedure p(&mut self);\n" ++
    "};\n" ++
    "resource class R provides I {\n" ++
    "    count : u32;\n" ++
    "    method callee(" ++ callee ++ ") -> u32 {\n" ++
    "        return self->count;\n" ++
    "    }\n" ++
    "    method caller(" ++ caller ++ ") -> u32 {\n" ++
    "        return self->callee();\n" ++
    "    }\n" ++
    "    procedure p(&mut self) {\n" ++
    "        self->count = self->caller();\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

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

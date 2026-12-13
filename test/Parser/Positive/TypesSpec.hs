-- | Positive parser tests for the type-specifier grammar
-- ('typeSpecifierParser'): every primitive keyword plus the composite forms.
module Parser.Positive.TypesSpec (spec) where

import Parser.Common (parseWith, ctorName)
import Parser.Parsing (typeSpecifierParser)
import Core.AST (TypeSpecifier'(..), Ident(..))

import Data.List (isInfixOf)
import Test.Hspec

-- | The constructor a type fragment parses to.
ty :: String -> Either String String
ty s = either (Left . show) (Right . ctorName) (parseWith typeSpecifierParser s)

-- | The name of the type a fragment parses to, when it is a type written by
-- its name and without parameters.
named :: String -> Either String String
named s =
  case parseWith typeSpecifierParser s of
    Left err -> Left (show err)
    Right (TSNamedType ident []) -> Right (identName ident)
    Right other -> Left (ctorName other)

spec :: Spec
spec = describe "Parser: type specifiers" $ do

  describe "primitive types" $
    mapM_ (\src -> it ("parses " ++ src ++ " as the type named " ++ src) $ named src `shouldBe` Right src)
      [ "u8", "u16", "u32", "u64", "i8", "i16", "i32", "i64"
      , "usize", "bool", "char", "f32", "f64", "unit" ]

  describe "composite types" $ do
    it "parses a fixed-size array type" $
      ty "[u8; 4]" `shouldBe` Right "TSArray"
    it "parses an immutable reference type" $
      ty "&u32" `shouldBe` Right "TSReference"
    it "parses a mutable reference type" $
      ty "&mut u32" `shouldBe` Right "TSReference"
    it "parses a box subtype" $
      ty "box u32" `shouldBe` Right "TSBoxSubtype"
    it "parses a location subtype" $
      ty "loc u32" `shouldBe` Right "TSLocation"
    it "parses a user-defined type" $
      ty "MyStruct" `shouldBe` Right "TSNamedType"
    it "parses a generic user-defined type" $
      ty "Option<u32>" `shouldBe` Right "TSNamedType"
    it "parses a nested array type" $
      ty "[[u8; 2]; 3]" `shouldBe` Right "TSArray"
    it "parses a reference to an array" $
      ty "&[u8; 4]" `shouldBe` Right "TSReference"
    it "parses a box of a user-defined type" $
      ty "box MyStruct" `shouldBe` Right "TSBoxSubtype"
    it "parses a nested generic (Option of box)" $
      ty "Option<box u32>" `shouldBe` Right "TSNamedType"
    it "parses a two-parameter generic" $
      ty "MsgQueue<u32, 10>" `shouldBe` Right "TSNamedType"
    it "parses an array inside a two-parameter generic" $
      ty "Pool<[u8; 16], 4>" `shouldBe` Right "TSNamedType"
    it "rejects a semicolon between the parameters of a type" $
      either (\e -> "separated by commas" `isInfixOf` e) (const False) (ty "MsgQueue<u32; 10>") `shouldBe` True

  describe "port types" $ do
    it "parses a sink port type" $ ty "sink u32 triggers on_tick" `shouldBe` Right "TSSinkPort"
    it "parses an in port type" $ ty "in u32 triggers process" `shouldBe` Right "TSInPort"
    it "parses an out port type" $ ty "out u32" `shouldBe` Right "TSOutPort"
    it "parses an access port type" $ ty "access IFoo" `shouldBe` Right "TSAccessPort"

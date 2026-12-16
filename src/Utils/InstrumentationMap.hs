{-# LANGUAGE OverloadedStrings #-}

-- | The map of an instrumented module, which the build writes next to its C
-- and the runner reads: a header common to every instrumentation (the module,
-- the version of termina that built it, its source and the SHA-256 of it, and
-- the stamp of all of it) and a body of its own for each instrumentation.
module Utils.InstrumentationMap (
    ModuleMap(..),
    renderModuleMap,
    readModuleMaps
) where

import Control.Exception (IOException, try)
import Control.Monad (forM)
import Data.Aeson (FromJSON(..), eitherDecode, encode, object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Encode.Pretty (Config(..), defConfig, encodePretty', keyOrder)
import Data.Aeson.Types (Pair)
import qualified Data.ByteString.Lazy as BL
import Data.List (isSuffixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))

import Utils.Annotations (QualifiedName)
import Utils.Files (filesUnder)
import Utils.Hash (sha256Hex)

-- | The map of a module, with the body of its instrumentation
data ModuleMap a = ModuleMap {
    mapModule :: String,
    mapStamp :: String,
    -- | The version of termina that built it, none in a map of an older one
    mapTermina :: Maybe String,
    mapSource :: FilePath,
    -- | The SHA-256 of its source when it was built
    mapSourceHash :: Maybe String,
    mapBody :: a
  }

instance FromJSON a => FromJSON (ModuleMap a) where
    parseJSON v = withObject "map" (\o ->
        ModuleMap <$> o .: "module" <*> o .: "stamp" <*> o .:? "termina" <*> o .: "source"
                  <*> o .:? "source-sha256" <*> parseJSON v) v

-- | The map of a module, given the version of termina, its source, the
-- SHA-256 of it, and the fields of the body with the order of their keys.
-- The stamp is the SHA-256 of everything but the module.
renderModuleMap :: String -> FilePath -> String -> QualifiedName -> [Pair] -> [T.Text] -> T.Text
renderModuleMap terminaVersion source sourceHash mName body bodyKeys =
    let content = [ "termina" .= terminaVersion
                  , "source" .= source
                  , "source-sha256" .= sourceHash ] ++ body
        stamp = sha256Hex (encode (object content))
        keys = ["module", "stamp", "termina", "source", "source-sha256"] ++ bodyKeys
    in
    TE.decodeUtf8 . BL.toStrict $ encodePretty' defConfig { confCompare = keyOrder keys }
        (object (("module" .= mName) : ("stamp" .= ("sha256:" ++ stamp)) : content))

-- | The maps under the folder map of a build instrumented with the
-- instrumentation named, read with the body of that instrumentation.
readModuleMaps :: FromJSON a => String -> FilePath -> IO (Either String [ModuleMap a])
readModuleMaps instrumentationName folder = do
    let mapsFolder = folder </> "map"
    exists <- doesDirectoryExist mapsFolder
    if not exists
        then return (Left ("the build in " ++ folder ++ " has no " ++ instrumentationName ++ " maps"))
        else do
            files <- filter (".json" `isSuffixOf`) <$> filesUnder mapsFolder
            read' <- forM files $ \file -> do
                bytes <- try (BL.readFile (mapsFolder </> file))
                return $ case bytes of
                    Left err -> Left (file ++ ": " ++ show (err :: IOException))
                    Right b -> either (\e -> Left (file ++ ": " ++ e)) Right (eitherDecode b)
            return (sequence read')

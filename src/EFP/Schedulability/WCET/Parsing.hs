{-# LANGUAGE OverloadedStrings #-}

-- | The file of the worst-case execution times of a module, <module>.wcet.json.
module EFP.Schedulability.WCET.Parsing (
    wcetFileName,
    membersSection,
    dispatchSection,
    DispatchTime(..),
    readDispatchTimes,
    readWCETFile
) where

import Control.Monad (forM, unless)
import Data.Aeson (Object, Value(..), eitherDecodeStrict, withObject, (.:), (.:?))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.FilePath ((</>), (<.>))
import Text.Parsec.Pos (newPos)

import EFP.Schedulability.WCET.AST
import Utils.Annotations

-- | The file of the times of a module under the folder given
wcetFileName :: FilePath -> QualifiedName -> FilePath
wcetFileName folder mName = folder </> mName <.> "wcet.json"

-- | The section of a platform that holds the times of the members, by class, member and path.
membersSection :: String
membersSection = "members"

-- | The section of a platform that holds the dispatches of the task classes, by class and action.
dispatchSection :: String
dispatchSection = "dispatch"

-- | The time of the dispatch of an action of a task class on a platform, with the hash of the code it was taken on.
data DispatchTime = DispatchTime {
    dispatchPlatform :: Identifier,
    dispatchClass :: Identifier,
    dispatchAction :: Identifier,
    dispatchValue :: Double,
    dispatchHash :: Maybe String
  } deriving (Eq, Show)

-- | The dispatches of the file of the times of a module.
readDispatchTimes :: FilePath -> T.Text -> Either String [DispatchTime]
readDispatchTimes file content =
    either (\e -> Left (file ++ ": " ++ e)) Right $
        eitherDecodeStrict (TE.encodeUtf8 content) >>= parseEither top

    where

        top :: Value -> Parser [DispatchTime]
        top = withObject "times" $ \o ->
            fmap concat . forM (entries (KM.delete "format" (KM.delete "module" o))) $ \(plt, v) -> do
                sections <- objectOf v
                classes <- maybe (return KM.empty) objectOf (KM.lookup (K.fromString dispatchSection) sections)
                fmap concat . forM (entries classes) $ \(cls, cv) -> do
                    actions <- objectOf cv
                    forM (entries actions) $ \(action, av) ->
                        withObject "time" (\t -> DispatchTime plt cls action <$> t .: "value" <*> t .:? "hash") av

        objectOf :: Value -> Parser Object
        objectOf = withObject "object" return

        entries o = [ (K.toString k, v) | (k, v) <- KM.toList o ]

-- | The times of a module, each located at its key in the file.
readWCETFile :: QualifiedName -> FilePath -> T.Text -> Either String [WCETPlatformAssignment Location]
readWCETFile mName file content =
    either (\e -> Left (file ++ ": " ++ e)) Right $
        eitherDecodeStrict (TE.encodeUtf8 content) >>= parseEither top

    where

        top :: Value -> Parser [WCETPlatformAssignment Location]
        top = withObject "times" $ \o -> do
            format <- o .: "format"
            unless (format == (1 :: Int)) (fail ("unsupported format " ++ show format))
            fileModule <- o .: "module"
            unless (fileModule == mName) (fail ("the file is of module " ++ fileModule))
            forM (entries (KM.delete "format" (KM.delete "module" o))) $ \(plt, v) -> do
                sections <- objectOf v
                classes <- maybe (return KM.empty) objectOf (KM.lookup (K.fromString membersSection) sections)
                times <- forM (entries classes) $ \(cls, cv) -> do
                    members <- objectOf cv
                    fmap concat . forM (entries members) $ \(member, mv) -> do
                        paths <- objectOf mv
                        forM (entries paths) $ \(path, pv) -> do
                            (value, hash) <- withObject "time" (\t -> (,) <$> t .: "value" <*> t .:? "hash") pv
                            return (TransactionalWCET cls member path value hash (located [plt, membersSection, cls, member, path]))
                return (WCETPlatformAssignment plt (concat times) (located [plt]))

        objectOf :: Value -> Parser Object
        objectOf = withObject "object" return

        entries o = [ (K.toString k, v) | (k, v) <- KM.toList o ]

        -- | The position of the last key, each key looked up after the previous one
        located keys =
            case lineOf 0 keys of
                Just (line, column) ->
                    let pos = newPos file line column
                    in Position mName pos (newPos file line (column + length (last keys) + 2))
                Nothing -> Position mName (newPos file 1 1) (newPos file 1 1)

        fileLines = zip [1 ..] (T.lines content)

        lineOf _ [] = Nothing
        lineOf from [key] = find' from key
        lineOf from (key : rest) = find' from key >>= \(line, _) -> lineOf line rest

        find' from key =
            case [ (line, T.length before + 1) | (line, text) <- fileLines, line > from
                 , let (before, after) = T.breakOn (T.pack ("\"" ++ key ++ "\"")) text, not (T.null after) ] of
                (hit : _) -> Just hit
                [] -> Nothing

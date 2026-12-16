{-# LANGUAGE TemplateHaskell #-}

-- | The version of the transpiler, the one of its release, and the revision of
-- git it was compiled from.
module Utils.Version (terminaVersion, terminaMinorVersion, terminaRevision, terminaVersionLine) where

import Data.List (intercalate)
import Data.Version (versionBranch)
import Paths_termina (version)
import Utils.GitRevision (gitRevisionAtCompileTime)

-- | The package version is PVP (X.Y.Z.0); the public one drops the fourth
-- component.
terminaVersion :: String
terminaVersion = intercalate "." (map show (take 3 (versionBranch version)))

-- | MAJOR.MINOR, which the OSAL and the development image of the same minor
-- version are compatible with
terminaMinorVersion :: String
terminaMinorVersion = intercalate "." (map show (take 2 (versionBranch version)))

-- | The revision of the checkout the transpiler was compiled from, none when it
-- was not compiled from a git checkout
terminaRevision :: Maybe String
terminaRevision = $(gitRevisionAtCompileTime)

-- | The version, followed by the revision when there is one
terminaVersionLine :: String
terminaVersionLine = terminaVersion ++ maybe "" (\r -> " (" ++ r ++ ")") terminaRevision

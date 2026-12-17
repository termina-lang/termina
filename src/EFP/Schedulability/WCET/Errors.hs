{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

module EFP.Schedulability.WCET.Errors where
import Utils.Annotations
import EFP.Schedulability.WCET.AST
import qualified Data.Text as T
import Utils.Errors
import Modules.Utils


--------------------------------------------------
-- Transactional Path type checker error handling
--------------------------------------------------

data Error
  =
    EUnknownClass Identifier
    | EUnknownMemberFunction Identifier (Identifier, Location)
    | EClassPathMismatch Identifier (Location, Location)
    | EInvalidPlatform Identifier
    | EUnknownTransactionalPath Identifier Identifier Identifier
    deriving Show

type WCEPathErrors = AnnotatedError Error Location

instance Diagnosable Error where

    describe (EUnknownClass ident) =
        diagnostic "WTE-001" "unknown class"
            ("Unknown class " <> emph (T.pack ident) <> ".")
    describe (EUnknownMemberFunction ident (classId, clsIdPos)) =
        relatedTo clsIdPos "the class is defined here" $
            diagnostic "WTE-002" "unknown member function"
                ("Class " <> emph (T.pack classId) <>
                    " does not have a member function called " <> emph (T.pack ident) <> ".")
    describe (EClassPathMismatch classId (Position clsSource _ _, Position pathSource _ _)) =
        diagnostic "WTE-005" "class path mismatch"
            ("The transactional path is defined in a different module than the class.\nClass " <>
                emph (T.pack classId) <> " is defined in module " <>
                emph (T.pack (qualifiedToModuleName clsSource)) <>
                ", but the transactional path is defined in module " <>
                emph (T.pack (qualifiedToModuleName pathSource)) <> ".")
    describe (EClassPathMismatch _classId _locs) =
        diagnosticWithoutDetail "WTE-005" "class path mismatch"
    describe (EInvalidPlatform plt) =
        diagnostic "WTE-006" "invalid platform"
            ("Invalid platform " <> emph (T.pack plt) <>
                " specified for the worst-case execution time assignment.")
    describe (EUnknownTransactionalPath functionId classId pathName) =
        diagnostic "WTE-007" "unknown transactional path"
            ("Unknown transactional path " <> emph (T.pack pathName) <>
                " for member function " <> emph (T.pack functionId) <>
                " of class " <> emph (T.pack classId) <> ".")

instance ErrorMessage WCEPathErrors where

    errorIdent = diagCode . describe . getError
    errorTitle = diagTitle . describe . getError
    toText = errorToText
    toDiagnostics = errorToDiagnostics

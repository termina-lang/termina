{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

module ControlFlow.ValueAnalysis.Errors where

import qualified Data.Text as T
import Prettyprinter (pretty)

import Semantic.AST
import Semantic.Types
import Utils.Annotations
import Utils.Errors
import Utils.Printer

-- | Where a name got the value it holds where the finding is reported, which
-- is the place the message sends the reader to.
data Origin =
    -- | A declaration with an initializer, or an assignment of the whole
    -- variable.
    Assigned Location
    -- | The condition of a branch the report sits inside of, which fixed the
    -- variable at a value on the way in.
  | Refined Location
    -- | The same, for a condition that bounds the variable instead of fixing
    -- it, which is what an order comparison does.
  | Bounded Location
    -- | The loop that declares the variable and runs it over a range.
  | Iterated Location
    -- | The case of a @match@ the report sits inside of, which says which
    -- variant the object it discriminates on holds.
  | Matched Location
  deriving (Eq, Ord, Show)

-- | What the pass knows a name holds, in the shapes a message can say it. The
-- pass fills this in from its own lattice, which the message does not need to
-- know about.
data Holds =
    -- | A single value, which is what a condition read outright gives.
    OneValue (Const SemanticAnn)
    -- | A handful of values, none of which the paths rule out. Never empty and
    -- never of one element, which is 'OneValue'.
  | OneOf [Integer]
    -- | The variants of an enumeration, by name.
  | OneOfVariants [Identifier]
    -- | Both ends included.
  | Between Integer Integer
  deriving Show

-- | Why the pass knows what one of the names a finding reads may hold. The
-- origins are empty when the name is a constant of the module, since a
-- constant has no place in the body to point at.
data Reason = Reason
  {
    reasonName :: Identifier
  , reasonHolds :: Holds
  , reasonOrigins :: [Origin]
  }
  deriving Show

-- | Why the run-time check of an operation fails every time the operation
-- runs, with the values the pass gives the quantity the check tests, both ends
-- included.
data Failure =
    -- | The index of an array access, and the size of the array.
    IndexOutside Integer Integer Integer
    -- | The amount of a shift, and the width of the value shifted.
  | AmountOutside Integer Integer Integer
    -- | The divisor of a division or a remainder, which is zero.
  | DivisorZero
    -- | The result of a signed operation, which the type cannot hold.
  | ResultOutside Integer Integer
  deriving Show

data Error =
    -- | Condition with the same value on every evaluation, with what the pass
    -- knows of each name it reads (VAE-001)
    EInvariantCondition (Const SemanticAnn) [Reason]
    -- | Case of a match the object it discriminates on can never hold, with
    -- the name of the variant and what the pass knows of that object (VAE-002)
  | EUnreachableCase Identifier [Reason]
    -- | Operation whose run-time check fails every time it runs, with what
    -- the pass knows of each name it reads (VAE-003)
  | EFailingCheck Failure [Reason]
    -- | Loop whose range is empty, with the values of its bounds (VAE-004)
  | EEmptyLoop Integer Integer
    -- | Comparison that is not a whole condition, with the same value on
    -- every evaluation and what the pass knows of each name it reads (VAE-005)
  | EInvariantComparison (Const SemanticAnn) [Reason]
  deriving Show

type ValueAnalysisError = AnnotatedError Error Location

-- | What the pass found out about the names of a finding, said before the
-- verdict: the values are what the reader has to check to agree with it.
saysReasons :: [Reason] -> Message
saysReasons [] = ""
saysReasons reasons = "Here " <> commaSeparated (map says reasons) <> ". "

  where

    says reason =
        emph (T.pack (reasonName reason)) <> " " <> saysHolds (reasonHolds reason)

    -- | A single value is what the name holds; anything else is what it may
    -- hold and nothing besides, which is what makes the finding.
    saysHolds (OneValue value) = "holds " <> emph (bareValue value)
    saysHolds (OneOf values) =
        "may hold only " <> listed (map (emph . number) values)
    saysHolds (OneOfVariants names) =
        "may hold only " <> listed (map (emph . T.pack) names)
    saysHolds (Between lo hi) = "may hold only a value between "
        <> emph (number lo) <> " and " <> emph (number hi)

    -- | The value without the type annotation a literal carries, since the
    -- declaration the message points at already gives the type.
    bareValue (I i _) = showText i
    bareValue other = showText other

    number = T.pack . show

    -- | The last of several values is joined with "or", since what the reader
    -- has to take in is that any of them is possible.
    listed [] = ""
    listed [one] = one
    listed values = commaSeparated (init values) <> " or " <> last values

-- | Adds a pointer per place that gave one of the names what it holds.
withReasons :: [Reason] -> Diagnostic -> Diagnostic
withReasons reasons diag = foldl point diag reasons

  where

    point d reason = foldl (sends (reasonName reason)) d (reasonOrigins reason)

    sends name d (Assigned loc) =
        relatedTo loc (pretty name <> " takes that value here") d
    sends name d (Refined loc) =
        relatedTo loc (pretty name <> " is fixed at that value by this condition") d
    sends name d (Bounded loc) =
        relatedTo loc (pretty name <> " is bounded by this condition") d
    sends name d (Iterated loc) =
        relatedTo loc (pretty name <> " takes its values from this loop") d
    sends name d (Matched loc) =
        relatedTo loc (pretty name <> " holds that variant inside this case") d

instance Diagnosable Error where

    describe (EInvariantCondition value reasons) =
        withReasons reasons $
            diagnostic "VAE-001" "invariant control expression"
                (saysReasons reasons <> "This condition evaluates to "
                    <> emph (showText value)
                    <> " every time it is reached, so one of the paths it"
                    <> " guards is never taken.")

    describe (EUnreachableCase variant reasons) =
        unnecessary . withReasons reasons $
            diagnostic "VAE-002" "case that is never taken"
                (saysReasons reasons <> "The object this match discriminates on"
                    <> " never holds " <> emph (T.pack variant)
                    <> " where the match is reached, so the body of this case"
                    <> " never runs.")

    describe (EFailingCheck failure reasons) =
        withReasons reasons $
            diagnostic "VAE-003" "operation that always fails"
                (saysReasons reasons <> saysFailure failure)

      where

        saysFailure (IndexOutside lo hi size) =
            if said lo hi
                then "The index always falls outside an array of "
                    <> emph (number size) <> " elements."
                else "The index " <> isRange lo hi <> ", outside an array of "
                    <> emph (number size) <> " elements."
        saysFailure (AmountOutside lo hi width) =
            if said lo hi
                then "The shift amount is never below the width of "
                    <> emph (number width) <> " bits of the value shifted."
                else "The shift amount " <> isRange lo hi <> ", not below the width of "
                    <> emph (number width) <> " bits of the value shifted."
        saysFailure DivisorZero = "The divisor is " <> emph "0" <> "."
        saysFailure (ResultOutside lo hi) =
            "The result " <> isRange lo hi <> ", outside the range of its type."

        isRange lo hi =
            if lo == hi
                then "is " <> emph (number lo)
                else "is between " <> emph (number lo) <> " and " <> emph (number hi)

        -- | Whether one of the reasons already gives the quantity these values,
        -- which is the case when the operand is a variable read outright.
        said lo hi = any (gives lo hi . reasonHolds) reasons

        gives lo hi (Between lo' hi') = lo == lo' && hi == hi'
        gives lo hi (OneValue (I (TInteger v _) _)) = lo == hi && v == lo
        gives _ _ _ = False

        number = T.pack . show

    describe (EEmptyLoop from end) =
        unnecessary $
            diagnostic "VAE-004" "loop that never runs"
                ("The range of this loop goes from " <> emph (T.pack (show from))
                    <> " up to but not including " <> emph (T.pack (show end))
                    <> " and holds no value, so the body of this loop never runs.")

    describe (EInvariantComparison value reasons) =
        withReasons reasons $
            diagnostic "VAE-005" "invariant comparison"
                (saysReasons reasons <> "This comparison evaluates to "
                    <> emph (showText value)
                    <> " every time it is reached.")

instance ErrorMessage ValueAnalysisError where

    errorIdent = diagCode . describe . getError
    errorTitle = diagTitle . describe . getError
    toText = errorToText
    toDiagnostics = errorToDiagnostics

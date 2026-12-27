{-# LANGUAGE OverloadedStrings #-}

-- | The points of the trace in the members of the classes and in the loop of the tasks.
module Generator.CodeGen.Trace (
    memberPoint,
    exitPoint,
    finalExitPoint,
    branchPoint,
    aroundCall,
    taskPoint,
    traceEvent,
    setTraceExitKind,
    renderTraceMap
) where

import Core.AST (Identifier)
import Generator.CodeGen.Common
import Generator.CodeGen.Types (termina__event_t)
import Generator.LanguageC.AST
import Generator.LanguageC.Embedded
import Utils.Annotations
import Utils.InstrumentationMap (renderModuleMap)
import qualified Control.Monad.State as ST
import Control.Monad.Except (throwError)
import Data.Aeson (object, (.=))
import qualified Data.Text as T
import Text.Parsec.Pos (sourceLine, sourceColumn)

-- | The points of a module: 16 bits for the index after the number of the module.
pointsPerModule :: Integer
pointsPerModule = 65536

-- | The call that records a point.
pointCall :: Integer -> Location -> CCompoundBlockItem
pointCall pid loc =
    let cPoint = ("termina__trace__point" :: CIdent) @: CTFunction (CTVoid noqual) [uint32_t] :: CExpression
    in pre_cr (cPoint @@ [CIntConst (CInteger pid CHexRepr) @: uint32_t] |>> loc) |>> loc

-- | Takes the next identifier of the module, notes the point and gives its call.
newTracePoint :: TracePointKind -> Identifier -> Maybe Identifier -> Location -> Maybe Location -> CGenerator [CCompoundBlockItem]
newTracePoint kind cls member loc mapped = do
    st <- ST.gets traceState
    case st of
        Nothing -> return []
        Just trace
            | nextTracePoint trace >= pointsPerModule -> throwError $ InternalError "More points of the trace than a module can number"
            | otherwise -> do
                let pid = traceModule trace * pointsPerModule + nextTracePoint trace
                modifyTraceState (\t -> t { nextTracePoint = nextTracePoint t + 1,
                    tracePoints = TracePoint pid kind cls member mapped : tracePoints t })
                return [pointCall pid loc]

-- | A point of the member being generated, none in a function or without the trace.
memberPoint :: TracePointKind -> Location -> CGenerator [CCompoundBlockItem]
memberPoint kind loc = do
    member <- ST.gets (fmap tracedMember . traceState)
    case member of
        Just (Just (cls, name)) -> newTracePoint kind cls (Just name) loc (mapped kind)
        _ -> return []

    where

        mapped TraceBranch = Just loc
        mapped TraceExit = Just loc
        mapped TraceFinalExit = Just loc
        mapped _ = Nothing

-- | The point before the return or the continue at the given location.
exitPoint :: Location -> CGenerator [CCompoundBlockItem]
exitPoint loc = do
    kind <- ST.gets (fmap traceExitKind . traceState)
    maybe (return []) (`memberPoint` loc) kind

-- | The items of a call to an operation of the platform, between a point before it and one after it.
aroundCall :: String -> String -> Location -> CGenerator [CCompoundBlockItem] -> CGenerator [CCompoundBlockItem]
aroundCall operation target loc genCall = do
    before <- memberPoint (TraceCallStart operation target) loc
    items <- genCall
    after <- memberPoint (TraceCallEnd operation target) loc
    return (before ++ items ++ after)

-- | The point before the reboot or the call that does not return at the given location.
finalExitPoint :: Location -> CGenerator [CCompoundBlockItem]
finalExitPoint = memberPoint TraceFinalExit

-- | The point at the start of a branch, when the branches of its construct open paths.
branchPoint :: Bool -> Location -> CGenerator [CCompoundBlockItem]
branchPoint opens loc = if opens then memberPoint TraceBranch loc else return []

-- | A point of the loop of a task of the given class.
taskPoint :: Identifier -> TracePointKind -> CGenerator [CCompoundBlockItem]
taskPoint cls kind = newTracePoint kind cls Nothing Internal Nothing

-- | The record of the emitter of the event received by the loop of a task.
traceEvent :: CGenerator [CCompoundBlockItem]
traceEvent = do
    st <- ST.gets traceState
    let cEvent = ("termina__trace__event" :: CIdent) @: CTFunction (CTVoid noqual) [ptr termina__event_t] :: CExpression
        cEventObj = ("event" :: CIdent) @: termina__event_t :: CObject
    return [ pre_cr (cEvent @@ [addrOf cEventObj]) | Just _ <- [st] ]

-- | The kind of the point before a return of the member being generated.
setTraceExitKind :: TracePointKind -> CGenerator ()
setTraceExitKind kind = modifyTraceState (\st -> st { traceExitKind = kind })

-- | The map of the points of a module, given the version of termina, its source and the SHA-256 of it.
renderTraceMap :: String -> FilePath -> String -> QualifiedName -> [TracePoint] -> T.Text
renderTraceMap terminaVersion source sourceHash mName points =
    renderModuleMap terminaVersion source sourceHash mName ["points" .= map point points]
        ["points", "id", "kind", "class", "member", "operation", "target", "start", "end"]

    where

        point (TracePoint pid kind cls member loc) = object $
            [ "id" .= pid, "kind" .= kindName kind, "class" .= cls ]
            ++ maybe [] (\m -> ["member" .= m]) member
            ++ call kind
            ++ maybe [] position loc

        call kind = case kind of
            TraceCallStart operation target -> ["operation" .= operation, "target" .= target]
            TraceCallEnd operation target -> ["operation" .= operation, "target" .= target]
            _ -> []

        position (Position _ start end) =
            [ "start" .= [sourceLine start, sourceColumn start]
            , "end" .= [sourceLine end, sourceColumn end] ]
        position _ = []

        kindName :: TracePointKind -> T.Text
        kindName kind = case kind of
            TraceEntry -> "entry"
            TraceExit -> "exit"
            TraceFinalExit -> "final-exit"
            TraceBranch -> "branch"
            TraceE0 -> "E0"
            TraceE1 -> "E1"
            TraceX1 -> "X1"
            TraceX0 -> "X0"
            TraceReception -> "reception"
            TraceNextReception -> "next-reception"
            TraceCallStart _ _ -> "call-start"
            TraceCallEnd _ _ -> "call-end"

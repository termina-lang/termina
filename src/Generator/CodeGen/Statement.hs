module Generator.CodeGen.Statement where

import Elaboration.AST
import Generator.LanguageC.AST
import Generator.LanguageC.Embedded
import Semantic.Types
import Parser.Types (undocumented)
import Generator.CodeGen.Doc (statementComment)
import Control.Monad ( zipWithM )
import Control.Monad.Except
import Generator.CodeGen.Common
import Generator.CodeGen.Expression
import Generator.CodeGen.Coverage (statementPoint, newPoint, witness, casePoint, currentStatement)
import Generator.CodeGen.Trace (aroundCall, branchPoint, exitPoint, finalExitPoint)
import EFP.Schedulability.WCEPath.Generator (opensPaths)
import Utils.Annotations
import Generator.CodeGen.Types
import Core.Utils (withoutConst)
import Control.Monad.State (gets)
import Data.Maybe (isJust)

genAtomicStore :: Location -> Bool -> CObject -> Expression SemanticAnn -> CGenerator CCompoundBlockItem
genAtomicStore loc before' cObj expr = do
    cInitializationExpr <- genExpression expr
    let cObjType = getCObjType cObj
        cObjExpr = addrOf cObj
        cFuncType = CTFunction (CTVoid noqual) [cObjType]
        methodCallExpr = atomicMethodName "store" @: cFuncType @@ [cObjExpr, cInitializationExpr]
    if before' then
        return $ pre_cr methodCallExpr |>> loc
    else
        return $ no_cr methodCallExpr |>> loc

genAtomicArrayInitialization ::
    Location
    -- | Prepend a line to the initialization expression 
    -> Bool
    -- | Current array nesting level. This argument is used to
    -- generate the name of the iterator variable.
    -> Integer
    -> CObject
    -> Expression SemanticAnn
    -> CGenerator [CCompoundBlockItem]
genAtomicArrayInitialization loc before level cObj expr = do
    case expr of 
        (StructInitializer [FieldValueAssignment (Ident "values" _) assignmentExpr _] _ _ann) -> do
            case assignmentExpr of
                (ArrayInitializer expr' size _ann) -> do
                    cSize <- genExpression size
                    let iterator = terminafy $ "i" ++ show level
                        cIteratorExpr = iterator @: size_t
                        initDecl = var iterator size_t @:= dec 0 @: size_t
                        condExpr = cIteratorExpr @< cSize
                        incrExpr = iterator @: size_t @= (cIteratorExpr @+ dec 1 @: size_t) @: size_t
                        cObjType = getCObjType cObj
                    cObjArrayItemType <- getCArrayItemType cObjType
                    arrayInit <- genAtomicStore loc False (cObj @$$ cIteratorExpr @: cObjArrayItemType) expr'
                    if before then
                        return [pre_cr (_for_let initDecl condExpr incrExpr (block [arrayInit])) |>> loc]
                    else
                        return [no_cr (_for_let initDecl condExpr incrExpr (block [arrayInit])) |>> loc]
                (ArrayExprListInitializer exprs _ann) -> 
                    genAtomicArrayItemsInitialization before level 0 exprs
                _ -> throwError $ InternalError $ "Incorrect initialization expression: " ++ show expr
        _ -> throwError $ InternalError $ "Incorrect initialization expression: " ++ show expr
    
    where 

        genAtomicArrayItemsInitialization :: Bool -> Integer -> Integer -> [Expression SemanticAnn] -> CGenerator [CCompoundBlockItem]
        genAtomicArrayItemsInitialization _before _level _idx [] = return []
        genAtomicArrayItemsInitialization before' level' idx (x:xs) = do
            rest <- genAtomicArrayItemsInitialization False level' (idx + 1) xs
            let cObjType = getCObjType cObj
            cObjArrayItemType <- getCArrayItemType cObjType
            current <- genAtomicStore loc before' (cObj @$$ (CInteger idx CDecRepr @: size_t) @: cObjArrayItemType) x
            return $ current : rest

genAtomicInitialization ::
    Location
    -- | Prepend a line to the initialization expression 
    -> Bool
    -- | Current array nesting level. This argument is used to
    -- generate the name of the iterator variable.
    -> Integer
    -> CObject
    -> Expression SemanticAnn
    -> CGenerator [CCompoundBlockItem]
genAtomicInitialization loc before _level cObj expr = do
    case expr of 
        (StructInitializer [FieldValueAssignment (Ident "value" _) assignmentExpr _] _ _ann) -> do
            atomicInit <- genAtomicStore loc before cObj assignmentExpr
            return [atomicInit]
        _ -> throwError $ InternalError $ "Incorrect initialization expression: " ++ show expr 

genEnumAssign ::
    Location
    -- | Prepend a line to the initialization expression 
    -> Bool
    -> Integer ->
    -- | Enum
    CObject ->
    -- |  The initialization expression
    Expression SemanticAnn ->
    CGenerator [CCompoundBlockItem]
genEnumAssign loc before level cObj expr = do
    case expr of
        -- \| This function can only be called with a field values assignments expressions
        (EnumVariantInitializer (Ident ts _) (Ident this_variant _) params ann) -> do
            let exprCAnn = buildGenericAnn ann
            cParams <- zipWithM (\e index -> do
                cType <- getExprType e >>= genType noqual
                let cFieldObj = cObj @. this_variant @: cType
                genFieldAssign loc False level cFieldObj (variantParamField (index :: Integer)) e) params [0..]
            let variantsFieldsObj = cObj @. variant @: enumFieldType
            let variantExpr = CExprValOf (CVar (ts <::> this_variant) enumFieldType) enumFieldType exprCAnn
            if before then
                return $ pre_cr (variantsFieldsObj @= variantExpr |>> getLocation ann) |>> getLocation ann : concat cParams
            else
                return $ no_cr (variantsFieldsObj @= variantExpr |>> getLocation ann) |>> getLocation ann : concat cParams
        _ -> error "Incorrect expression"

genStringAssign ::
    Location
    -- | Prepend a line to the initialization expression 
    -> Bool
    -> Integer
    -> CObject
    -> String
    -> CGenerator [CCompoundBlockItem]
genStringAssign loc before level cObj value = do
    genStringItemsInitialization before level 0 value

    where

        cObjType = getCObjType cObj

        genStringItemsInitialization :: Bool -> Integer -> Integer -> String -> CGenerator [CCompoundBlockItem]
        genStringItemsInitialization before' level' idx [] = do
            case cObjType of
                CTArray (CTChar _) (CExprConstant (CIntConst (CInteger size _)) _ _) -> do
                    -- If the array has a fixed size, we need to fill the rest of the array with null characters
                    if size > (fromIntegral (length value) + 1) then do
                        -- We need to fill the rest of the array with null characters. We do this with a for loop.
                        let cSize = dec size @: size_t |>> loc
                            iterator = terminafy $ "i" ++ show level'
                            cIteratorExpr = iterator @: size_t |>> loc
                            initDecl = var iterator size_t @:= dec idx @: size_t
                            condExpr = cIteratorExpr @< cSize |>> loc
                            incrExpr = iterator @: size_t @= (cIteratorExpr @+ dec 1 @: size_t) @: size_t |>> loc
                        cObjArrayItemType <- getCArrayItemType cObjType
                        let expr' = Literal (C '\0') (buildExpAnn (undocumented loc) TChar)
                        arrayInit <- genArrayAssign loc False (level' + 1) (cObj @$$ cIteratorExpr @: cObjArrayItemType) expr'
                        if before' then
                            return [pre_cr (_for_let initDecl condExpr incrExpr (block arrayInit)) |>> loc]
                        else
                            return [no_cr (_for_let initDecl condExpr incrExpr (block arrayInit)) |>> loc]
                    else if size == (fromIntegral (length value) + 1) then do
                        -- If the array has a fixed size and it is exactly the
                        -- size of the string plus the null character, we just
                        -- need to add the null character at the end of the
                        -- string.
                        let index = fromIntegral (length value)
                            cIndex = dec index @: size_t |>> loc
                            cChar = '\0' @: char |>> loc
                            cAssignment = (cObj @$$ cIndex @: cObjType) @= cChar
                        if before' then
                            return [pre_cr cAssignment |>> loc]
                        else
                            return [no_cr cAssignment |>> loc]
                    else
                        return []
                CTArray (CTChar _) cArraySize -> do
                    -- | If we have an array whose size is not a literal constant, i.e., it depends on a constant parameter,
                    -- we need to fill the rest of the array with null characters. We do this with a for loop.
                    let iterator = terminafy $ "i" ++ show level'
                        cIteratorExpr = iterator @: size_t |>> loc
                        initDecl = var iterator size_t @:= dec idx @: size_t
                        condExpr = cIteratorExpr @< cArraySize |>> loc
                        incrExpr = iterator @: size_t @= (cIteratorExpr @+ dec 1 @: size_t) @: size_t |>> loc
                    cObjArrayItemType <- getCArrayItemType cObjType
                    let expr' = Literal (C '\0') (buildExpAnn (undocumented loc) TChar)
                    arrayInit <- genArrayAssign loc False (level' + 1) (cObj @$$ cIteratorExpr @: cObjArrayItemType) expr'
                    if before' then
                        return [pre_cr (_for_let initDecl condExpr incrExpr (block arrayInit)) |>> loc]
                    else
                        return [no_cr (_for_let initDecl condExpr incrExpr (block arrayInit)) |>> loc]
                _ -> throwError $ InternalError $ "Incorrect initialization expression: " ++ show value
        genStringItemsInitialization before' level' idx (x:xs) = do
            rest <- genStringItemsInitialization False level' (idx + 1) xs
            let current = cObj @$$ (dec idx @: size_t) @: char @= x @: char
            if before' then
                return $ (pre_cr current |>> loc) : rest
            else
                return $ (no_cr current |>> loc) : rest

genMonadicVariantAssign ::
    Location
    -> Bool
    -> Integer
    -> CObject
    -> Expression SemanticAnn
    -> CGenerator [CCompoundBlockItem]
genMonadicVariantAssign loc before level cObj expr =
    case expr of
        (MonadicVariantInitializer (Some e) ann) -> do
            let cSomeVariantFieldObj = cObj @. optionSomeVariant @: enumFieldType
            fieldInitalization <- genFieldAssign loc False level cSomeVariantFieldObj (variantParamField 0) e
            let variantsFieldsObj = cObj @. variant @: enumFieldType
            let someVariantExpr = optionSomeTag @: enumFieldType |>> getLocation ann
            if before then
                return $ pre_cr (variantsFieldsObj @= someVariantExpr |>> getLocation ann) |>> getLocation ann : fieldInitalization
            else
                return $ no_cr (variantsFieldsObj @= someVariantExpr |>> getLocation ann) |>> getLocation ann : fieldInitalization
        (MonadicVariantInitializer None ann) -> do
            let variantsFieldsObj = cObj @. variant @: enumFieldType
            let noneVariantExpr = optionNoneTag @: enumFieldType |>> getLocation ann
            if before then
                return [pre_cr (variantsFieldsObj @= noneVariantExpr |>> getLocation ann) |>> getLocation ann]
            else
                return [no_cr (variantsFieldsObj @= noneVariantExpr |>> getLocation ann) |>> getLocation ann]
        (MonadicVariantInitializer Success ann) -> do
            let variantsFieldsObj = cObj @. variant @: enumFieldType
            let successVariantExpr = statusSuccessTag @: enumFieldType |>> getLocation ann
            if before then
                return [pre_cr (variantsFieldsObj @= successVariantExpr |>> getLocation ann) |>> getLocation ann]
            else
                return [no_cr (variantsFieldsObj @= successVariantExpr |>> getLocation ann) |>> getLocation ann]
        (MonadicVariantInitializer (Failure e) ann) -> do
            let cFailureVariantFieldObj = cObj @. statusFailureVariant @: enumFieldType
            fieldInitalization <- genFieldAssign loc False level cFailureVariantFieldObj (variantParamField 0) e
            let variantsFieldsObj = cObj @. variant @: enumFieldType
            let failureVariantExpr = statusFailureTag @: enumFieldType |>> getLocation ann
            if before then
                return $ pre_cr (variantsFieldsObj @= failureVariantExpr |>> getLocation ann) |>> getLocation ann : fieldInitalization
            else
                return $ no_cr (variantsFieldsObj @= failureVariantExpr |>> getLocation ann) |>> getLocation ann : fieldInitalization
        (MonadicVariantInitializer (Ok e) ann) -> do
            let cOkVariantFieldObj = cObj @. resultOkVariant @: enumFieldType
            fieldInitalization <- genFieldAssign loc False level cOkVariantFieldObj (variantParamField 0) e
            let variantsFieldsObj = cObj @. variant @: enumFieldType
            let okVariantExpr = resultOkTag @: enumFieldType |>> getLocation ann
            if before then
                return $ pre_cr (variantsFieldsObj @= okVariantExpr |>> getLocation ann) |>> getLocation ann : fieldInitalization
            else
                return $ no_cr (variantsFieldsObj @= okVariantExpr |>> getLocation ann) |>> getLocation ann : fieldInitalization
        (MonadicVariantInitializer (Error e) ann) -> do
            let cErrorVariantFieldObj = cObj @. resultErrorVariant @: enumFieldType
            fieldInitalization <- genFieldAssign loc False level cErrorVariantFieldObj (variantParamField 0) e
            let variantsFieldsObj = cObj @. variant @: enumFieldType
            let errorVariantExpr = resultErrorTag @: enumFieldType |>> getLocation ann
            if before then
                return $ pre_cr (variantsFieldsObj @= errorVariantExpr |>> getLocation ann) |>> getLocation ann : fieldInitalization
            else
                return $ no_cr (variantsFieldsObj @= errorVariantExpr |>> getLocation ann) |>> getLocation ann : fieldInitalization
        _ -> throwError $ InternalError $ "Incorrect initialization expression: " ++ show expr

genArrayAssign ::
    Location
    -- | Prepend a line to the initialization expression 
    -> Bool
    -- | Current array nesting level. This argument is used to
    -- generate the name of the iterator variable.
    -> Integer
    -> CObject
    -> Expression SemanticAnn
    -> CGenerator [CCompoundBlockItem]
genArrayAssign loc before level cObj expr = do
    case expr of
        (ArrayInitializer expr' size ann) -> do
            cSize <- genExpression size
            let iterator = terminafy $ "i" ++ show level
                cIteratorExpr = iterator @: size_t |>> getLocation ann
                initDecl = var iterator size_t @:= dec 0 @: size_t
                condExpr = cIteratorExpr @< cSize |>> getLocation ann
                incrExpr = iterator @: size_t @= (cIteratorExpr @+ dec 1 @: size_t) @: size_t |>> getLocation ann
                cObjType = getCObjType cObj
            cObjArrayItemType <- getCArrayItemType cObjType
            arrayInit <- genArrayAssign loc False (level + 1) (cObj @$$ cIteratorExpr @: cObjArrayItemType) expr'
            if before then
                return [pre_cr (_for_let initDecl condExpr incrExpr (block arrayInit)) |>> loc]
            else
                return [no_cr (_for_let initDecl condExpr incrExpr (block arrayInit)) |>> loc]
        (ArrayExprListInitializer exprs _ann) ->
            genArrayItemsInitialization before level 0 exprs
        (StringInitializer value _) ->
            genStringAssign loc before level cObj value
        (StructInitializer {}) -> genStructAssign loc before level cObj expr
        (MonadicVariantInitializer {}) -> genMonadicVariantAssign loc before level cObj expr
        (EnumVariantInitializer {}) -> genEnumAssign loc before level cObj expr
        _ -> do
            cExpr <- genExpression expr
            exprType <- getExprType expr
            let ann = getAnnotation expr
            genExprAssign level cObj cExpr exprType ann
    where

        genArrayItemsInitialization :: Bool -> Integer -> Integer -> [Expression SemanticAnn] -> CGenerator [CCompoundBlockItem]
        genArrayItemsInitialization _before _level _idx [] = return []
        genArrayItemsInitialization before' level' idx (x:xs) = do
            rest <- genArrayItemsInitialization False level' (idx + 1) xs
            let cObjType = getCObjType cObj
            cObjArrayItemType <- getCArrayItemType cObjType
            current <- genArrayAssign loc before' level' (cObj @$$ (CInteger idx CDecRepr @: size_t) @: cObjArrayItemType) x
            return $ current ++ rest

        -- | Assigns an expression element-wise into cObj. The scalar base case
        -- (`lhs = rhs`) is the innermost element write used by fills and list
        -- initializers. The TArray case iterates element by element; it is only
        -- reached by (typechecker-rejected) whole-array copies, but is exercised
        -- by the codegen unit tests.
        genExprAssign :: Integer ->
            CObject ->
            CExpression ->
            TerminaType SemanticAnn ->
            SemanticAnn ->
            CGenerator [CCompoundBlockItem]
        genExprAssign lvl lhsCObj rhsCExpr ts ann = do
            case ts of
                (TArray ts' arraySize) -> do
                    cSize <- genConstExpression arraySize
                    let iterator = terminafy $ "i" ++ show lvl
                        cIteratorExpr = iterator @: size_t |>> getLocation ann
                        exprCAnn = buildGenericAnn ann
                        initExpr = var iterator size_t @:= dec 0 @: size_t
                        condExpr = cIteratorExpr @< cSize |>> getLocation ann
                        incrExpr = iterator @: size_t @= (cIteratorExpr @+ dec 1 @: size_t) @: size_t |>> getLocation ann
                    cTs' <- genType noqual ts'
                    rhsCObject <- getCObject rhsCExpr
                    arrayInit <- genExprAssign (lvl + 1) (CIndexOf lhsCObj cIteratorExpr cTs') (CExprValOf (CIndexOf rhsCObject cIteratorExpr cTs') cTs' exprCAnn) ts' ann
                    if before && lvl == 0 then
                        return [pre_cr $ _for_let initExpr condExpr incrExpr (block arrayInit)]
                    else
                        return [no_cr $ _for_let initExpr condExpr incrExpr (block arrayInit)]
                _ ->
                    if before && lvl == 0 then
                        return [pre_cr (lhsCObj @= rhsCExpr) |>> getLocation ann]
                    else
                        return [no_cr (lhsCObj @= rhsCExpr) |>> getLocation ann]


genFieldAssign ::
    Location
    -- | Prepend a line to the initialization expression 
    -> Bool
    -- | Current array nesting level. This argument is used to
    -- generate the name of the iterator variable.
    -> Integer
    -> CObject
    -> Identifier
    -> Expression SemanticAnn
    -> CGenerator [CCompoundBlockItem]
genFieldAssign loc before level cObj fid expr = do
    cExprType <- getExprType expr >>= genType noqual
    let cFieldObj = cObj @. fid @: cExprType
    case expr of
        StructInitializer {} ->
            genStructAssign loc before level cFieldObj expr
        MonadicVariantInitializer {} ->
            genMonadicVariantAssign loc before level cFieldObj expr
        ArrayInitializer {} ->
            genArrayAssign loc before level cFieldObj expr
        StringInitializer value _ ->
            genStringAssign loc before level cFieldObj value
        ArrayExprListInitializer {} ->
            genArrayAssign loc before level cFieldObj expr
        EnumVariantInitializer {} ->
            genEnumAssign loc before level cFieldObj expr
        _ -> do
            exprType <- getExprType expr
            case exprType of
                TArray _ _ -> genArrayAssign loc before level cFieldObj expr
                _ -> do
                    cExpr <- genExpression expr
                    if before then
                        return [pre_cr (cFieldObj @= cExpr) |>> loc]
                    else
                        return [no_cr (cFieldObj @= cExpr) |>> loc]

genProcedureType :: [Parameter SemanticAnn] -> CGenerator CType
genProcedureType tsParams = do
    tsParams' <- traverse (\(Parameter _ (ResolvedType ty _) _) -> genType noqual ty) tsParams
    let cEventArgType = ptr termina__event_t
        cThatArgType = _const . ptr $ void
    return $ CTFunction void (cEventArgType : cThatArgType : tsParams')

genStructAssign ::
    Location
    -- | Prepend a line to the initialization expression 
    -> Bool
    -- | Current array nesting level. This argument is used to
    -- generate the name of the iterator variable.
    -> Integer
    -> CObject
    -> Expression SemanticAnn
    -> CGenerator [CCompoundBlockItem]
genStructAssign loc before level cObj expr = do
  case expr of
    -- \| This function can only be called with a field values assignments expressions
    (StructInitializer vas _ ann) -> genFieldAssignments before vas

        where

            genProcedureAssignment :: Identifier -> TerminaType SemanticAnn -> ProcedureSeman SemanticAnn -> CGenerator CCompoundBlockItem
            genProcedureAssignment fid (TGlobal ResourceClass resource) (ProcedureSeman procid ptys _modifiers) = do
                cPortFieldType <- genType noqual (TStruct resource)
                let portFieldObj = cObj @. fid @: cPortFieldType
                clsFunctionName <- genClassFunctionName resource procid
                clsFunctionType <- genProcedureType ptys
                let clsFunctionExpr = addrOf (clsFunctionName @: clsFunctionType)
                if before then
                    return $ pre_cr (portFieldObj @. procid @: clsFunctionType @= clsFunctionExpr) |>> getLocation ann
                else
                    return $ no_cr (portFieldObj @. procid @: clsFunctionType @= clsFunctionExpr) |>> getLocation ann
            -- | The procedures of a TestPool are functions of the runtime
            genProcedureAssignment fid (TTestPool {}) (ProcedureSeman procid ptys _modifiers) = do
                clsFunctionType <- genProcedureType ptys
                let portFieldObj = cObj @. fid @: typeDef testPool
                    clsFunctionExpr = addrOf (terminafy ("test" <::> "pool" <::> procid) @: clsFunctionType)
                return $ no_cr (portFieldObj @. procid @: clsFunctionType @= clsFunctionExpr) |>> getLocation ann
            genProcedureAssignment f i p = error $ "Invalid procedure assignment: " ++ show (f, i, p)
                -- throwError $ InternalError "Unsupported procedure assignment"

            -- | An Allocator port points to the pool and to its alloc and free, named after the pool
            genAllocatorConnection :: Bool -> Identifier -> CObject -> Identifier -> [FieldAssignment SemanticAnn] -> CGenerator [CCompoundBlockItem]
            genAllocatorConnection before' fld cPool functionPrefix xs = do
                rest <- genFieldAssignments False xs
                let allocFunctionType = CTFunction void [void_ptr, ptr _Option__box]
                    freeFunctionType = CTFunction void [void_ptr, termina__box_t]
                    cPoolProcedures = [
                            no_cr $ cObj @. fld @: termina__allocator_t @. "alloc" @: ptr allocFunctionType @= addrOf ((functionPrefix <::> "alloc") @: allocFunctionType),
                            no_cr $ cObj @. fld @: termina__allocator_t @. "free" @: ptr freeFunctionType @= addrOf ((functionPrefix <::> "free") @: freeFunctionType)
                        ]
                    thatAssignment = (cObj @. fld @: termina__allocator_t) @. thatField @: void_ptr @= addrOf cPool
                if before' then
                    return $ pre_cr thatAssignment : (cPoolProcedures ++ rest)
                else
                    return $ no_cr thatAssignment : (cPoolProcedures ++ rest)

            genFieldAssignments :: Bool -> [FieldAssignment SemanticAnn] -> CGenerator [CCompoundBlockItem]
            genFieldAssignments _ [] = return []
            genFieldAssignments before' (FieldValueAssignment (Ident fld _) expr' _: xs) = do
                fieldInit <- genFieldAssign loc before' level cObj fld expr'
                rest <- genFieldAssignments False xs
                return $ fieldInit ++ rest
            genFieldAssignments before' (FieldAddressAssignment (Ident fld _) addr (SemanticAnn (ESem (SimpleType ts)) _):xs) = do
                cAddress <- genExpression addr
                cTs <- genType noqual ts
                let fieldObj = cObj @. fld @: cTs
                rest <- genFieldAssignments False xs
                if before' then
                    return $ pre_cr (fieldObj @= cast cTs cAddress) : rest
                else
                    return $ no_cr (fieldObj @= cast cTs cAddress) : rest
            genFieldAssignments before' (FieldPortConnection OutboundPortConnection (Ident fld _) (Ident channel _) (SemanticAnn (SSem (PortConnection (OutPConn _))) _) : xs) = do
                let cMsgQueue = typeDef msgQueue
                let cPtrMsgQueue = ptr cMsgQueue
                let channelExpr = addrOf (channel @: cMsgQueue)
                rest <- genFieldAssignments False xs
                if before' then
                    return $ pre_cr (cObj @. fld @: cPtrMsgQueue @= channelExpr) : rest
                else
                    return $ no_cr (cObj @. fld @: cPtrMsgQueue @= channelExpr) : rest
            genFieldAssignments before' (FieldPortConnection AccessPortConnection (Ident fid _) (Ident resource _) (SemanticAnn (SSem (PortConnection (APConn (TInterface _ iface) rts procedures))) _) : xs) = do
                cResourceType <- genType noqual rts
                let cInterfaceType = typeDef iface
                    resourceExpr = addrOf (resource @: cResourceType)
                rest <- genFieldAssignments False xs
                cProcedures <- mapM (genProcedureAssignment fid rts) procedures
                if before' then
                    return $ pre_cr (((cObj @. fid @: cInterfaceType) @. thatField @: void_ptr) @= resourceExpr) : (cProcedures ++ rest)
                else
                    return $ no_cr (((cObj @. fid @: cInterfaceType) @. thatField @: void_ptr) @= resourceExpr) : (cProcedures ++ rest)
            genFieldAssignments before' (FieldPortConnection AccessPortConnection (Ident fld _) (Ident resource _) (SemanticAnn (SSem (PortConnection (APPoolConn {}))) _) : xs) =
                genAllocatorConnection before' fld (resource @: termina__pool_t) (terminafy "pool") xs
            genFieldAssignments before' (FieldPortConnection AccessPortConnection (Ident fld _) (Ident resource _) (SemanticAnn (SSem (PortConnection (APTestPoolConn {}))) _) : xs) =
                genAllocatorConnection before' fld (resource @: typeDef testPool) (terminafy ("test" <::> "pool")) xs
            -- | The ports of a case to a TestEmitter or a TestChannel take the functions of the runtime
            genFieldAssignments before' (FieldPortConnection AccessPortConnection (Ident fld _) (Ident resource _) (SemanticAnn (SSem (PortConnection (APConn accessTy rts procedures))) _) : xs) = do
                rest <- genFieldAssignments False xs
                cPortType <- genType noqual accessTy
                cResourceType <- genType noqual rts
                component <- case accessTy of
                    TTestEmitterAccess _ -> return "emitter"
                    TTestChannelAccess _ -> return "channel"
                    _ -> throwError $ InternalError $ "invalid access port connection: " ++ show accessTy
                let portFieldObj = cObj @. fld @: cPortType
                    thatAssignment = portFieldObj @. thatField @: void_ptr @= addrOf (resource @: cResourceType)
                let assignFunction :: Identifier -> CType -> CCompoundBlockItem
                    assignFunction procid cFunctionType =
                        no_cr (portFieldObj @. procid @: cFunctionType
                            @= addrOf (terminafy ("test" <::> component <::> procid) @: cFunctionType))
                cProcedures <- case accessTy of
                    -- | The C structure has pending and take, and discard calls take
                    TTestChannelAccess _ ->
                        return [assignFunction procid (CTFunction void []) | procid <- ["pending", "take"]]
                    _ -> mapM (\(ProcedureSeman procid ptys _) ->
                            assignFunction procid <$> genProcedureType ptys) procedures
                if before' then
                    return $ pre_cr thatAssignment : (cProcedures ++ rest)
                else
                    return $ no_cr thatAssignment : (cProcedures ++ rest)
            genFieldAssignments before' (FieldPortConnection AccessPortConnection (Ident fld _) (Ident res _) (SemanticAnn (SSem (PortConnection (APAtomicArrayConn ts size _))) _) : xs) = do
                rest <- genFieldAssignments False xs
                cTs <- genType noqual (TArray ts size)
                let portFieldObj = cObj @. fld @: cTs
                if before' then
                    return $ pre_cr (portFieldObj @= (res @: cTs)) : rest
                else
                    return $ no_cr (portFieldObj @= (res @: cTs)) : rest
            genFieldAssignments before' (FieldPortConnection AccessPortConnection (Ident fld _) (Ident res _) (SemanticAnn (SSem (PortConnection (APAtomicConn ts))) _) : xs) = do
                rest <- genFieldAssignments False xs
                cTs <- genType noqual ts
                let portFieldObj = cObj @. fld @: ptr cTs
                    cResourceType = CTTypeDef res noqual
                if before' then
                    return $ pre_cr (portFieldObj @= addrOf (res @: cResourceType)) : rest
                else
                    return $ no_cr (portFieldObj @= addrOf (res @: cResourceType)) : rest
            genFieldAssignments before' (FieldPortConnection AccessPortConnection (Ident fld _) (Ident res _) (SemanticAnn (SSem (PortConnection (APDequeConn {}))) _) : xs) = do
                rest <- genFieldAssignments False xs
                let portFieldObj = cObj @. fld @: ptr termina__deque_t
                if before' then
                    return $ pre_cr (portFieldObj @= addrOf (res @: termina__deque_t)) : rest
                else
                    return $ no_cr (portFieldObj @= addrOf (res @: termina__deque_t)) : rest
            genFieldAssignments before' (_ : xs) = genFieldAssignments before' xs

    _ -> throwError $ InternalError $ "Incorrect initialization expression: " ++ show expr

-- | A call to a procedure of the deque behind a port, whose field already
-- points to the deque
genDequeCall :: Identifier -> [CType] -> Object SemanticAnn -> [Expression SemanticAnn] -> SemanticAnn
    -> CGenerator [CCompoundBlockItem]
genDequeCall procName params obj args ann = do
    cObj <- genObject obj
    cArgs <- mapM genExpression args
    let loc = getLocation ann
        cDequeExpr = cObj @: getCObjType cObj |>> loc
    return [pre_cr (termina__deque__procedure procName params @@ (cDequeExpr : cArgs) |>> loc) |>> loc]

-- | A block, with the flag of the coverage before each statement that
-- generates code, and the comment of the statement it comes from before its
-- first item.
genBlocks :: BasicBlock SemanticAnn -> CGenerator [CCompoundBlockItem]
genBlocks (RegularBlock stmts) = concat <$> traverse genCoveredStatement stmts

    where

        genCoveredStatement stmt = do
            point <- case stmt of
                DeclarationStmt _ _ _ Nothing _ -> return []
                AssignmentStmt _ _ ann -> statementPoint Nothing (getLocation ann)
                DeclarationStmt _ _ _ _ ann -> statementPoint Nothing (getLocation ann)
                SingleExpStmt _ ann -> statementPoint Nothing (getLocation ann)
                DiscardStmt _ ann -> statementPoint Nothing (getLocation ann)
            commentFirst (getAnnotation stmt) . (point ++) <$> genStatement stmt
genBlocks blk = do
    point <- maybe (return []) (statementPoint (blockConstruct blk) . getLocation) (basicBlockAnnotation blk)
    maybe id commentFirst (basicBlockAnnotation blk) . (point ++) <$> genBasicBlock blk

-- | The items of the C of a statement with its comment before the first one.
commentFirst :: SemanticAnn -> [CCompoundBlockItem] -> [CCompoundBlockItem]
commentFirst ann (item : rest) = commented (statementComment ann) item : rest
commentFirst _ [] = []

-- | The construct that a block starts, for the map of the coverage.
blockConstruct :: BasicBlock SemanticAnn -> Maybe String
blockConstruct (IfElseBlock {}) = Just "if"
blockConstruct (ForLoopBlock {}) = Just "for"
blockConstruct (MatchBlock {}) = Just "match"
blockConstruct (ReturnBlock {}) = Just "return"
blockConstruct (ContinueBlock {}) = Just "continue"
blockConstruct (RebootBlock {}) = Just "reboot"
blockConstruct (NoReturnCall {}) = Just "noreturn"
blockConstruct _ = Nothing

-- | The object that receives the value of an atomic load or the previous value
-- of an atomic addition: the referenced object of @&x@, or the object a
-- reference points to otherwise.
genAtomicDestination :: Expression SemanticAnn -> CGenerator CObject
genAtomicDestination (ReferenceExpression _ refObj _) = genObject refObj
genAtomicDestination (AccessObject obj) = deref <$> genObject obj
genAtomicDestination e = throwError $ InternalError $ "invalid destination of an atomic access: " ++ show e

-- | The C of a block, without the flag of the coverage or the comment before it.
genBasicBlock :: BasicBlock SemanticAnn -> CGenerator [CCompoundBlockItem]
genBasicBlock (RegularBlock stmts) = concat <$> traverse genStatement stmts
genBasicBlock (ProcedureInvoke obj ident args ann) = genAccessPortCall obj ident args ann

genBasicBlock (AllocBox obj arg ann) = aroundCall "alloc" (portName obj) (getLocation ann) $ do
    -- Generate the C code for the object
    cObj <- genObject obj
    -- Generate the C code for the parameters
    cArg <- genExpression arg
    methodCallExpr <- genPoolMethodCallExpr "alloc" cObj cArg (buildGenericAnn ann)
    return [pre_cr methodCallExpr |>> getLocation ann]
genBasicBlock (FreeBox obj arg ann) = aroundCall "free" (portName obj) (getLocation ann) $ do
    -- Generate the C code for the object
    cObj <- genObject obj
    -- Generate the C code for the parameters
    cArg <- genExpression arg
    methodCallExpr <- genPoolMethodCallExpr "free" cObj cArg (buildGenericAnn ann)
    return [pre_cr methodCallExpr |>> getLocation ann]
genBasicBlock (DequeTake end obj arg ann) =
    let procName = case end of { DequeFront -> "take"; DequeBack -> "take_back" } in
    genDequeCall procName [_const (ptr _Option__box)] obj [arg] ann
genBasicBlock (DequePut end obj arg ann) =
    let procName = case end of { DequeBack -> "put"; DequeFront -> "put_front" } in
    genDequeCall procName [termina__box_t] obj [arg] ann
genBasicBlock (DequeExchange kind obj arg out ann) =
    let procName = case kind of { DequeTryPut -> "try_put"; DequeReplace -> "replace" } in
    genDequeCall procName [termina__box_t, _const (ptr _Option__box)] obj [arg, out] ann
genBasicBlock (AtomicLoad obj arg ann) = do
    -- Generate the C code for the object
    cObj <- genObject obj
    let cObjExpr = cObj @: getCObjType cObj |>> getLocation ann
    cDst <- genAtomicDestination arg
    mCall <- genAtomicMethodCall "load" cObjExpr [] (buildGenericAnn ann)
    return [pre_cr (cDst @= mCall) |>> getLocation ann]
genBasicBlock (AtomicStore obj arg ann) = do
    -- Generate the C code for the object
    cObj <- genObject obj
    let cObjExpr = cObj @: getCObjType cObj |>> getLocation ann
    -- Generate the C code for the parameters
    cArg <- genExpression arg
    methodCallExpr <- genAtomicMethodCall "store" cObjExpr [cArg] (buildGenericAnn ann)
    return [pre_cr methodCallExpr |>> getLocation ann]
genBasicBlock (AtomicArrayLoad obj idx arg ann) = do
    let cAnn = buildGenericAnn ann
    -- Generate the C code for the object
    cObj <- genObject obj
    cIdx <- genExpression idx
    cIndexedObj <- genIndexOf cObj cIdx
    cRefIndexedObj <- genAddrOf cIndexedObj noqual cAnn
    cDst <- genAtomicDestination arg
    mCall <- genAtomicMethodCall "load" cRefIndexedObj [] cAnn
    return [pre_cr (cDst @= mCall) |>> getLocation ann]
genBasicBlock (AtomicArrayStore obj idx arg ann) = do
    let cAnn = buildGenericAnn ann
    -- Generate the C code for the object
    cObj <- genObject obj
    cIdx <- genExpression idx
    cArg <- genExpression arg
    cIndexedObj <- genIndexOf cObj cIdx
    cRefIndexedObj <- genAddrOf cIndexedObj noqual cAnn
    mCall <- genAtomicMethodCall "store" cRefIndexedObj [cArg] cAnn
    return [pre_cr mCall |>> getLocation ann]
genBasicBlock (AtomicFetchAdd obj value prev ann) = do
    cObj <- genObject obj
    let cObjExpr = cObj @: getCObjType cObj |>> getLocation ann
    cValue <- genExpression value
    cPrev <- genAtomicDestination prev
    mCall <- genAtomicMethodCall "fetch_add" cObjExpr [cValue] (buildGenericAnn ann)
    return [pre_cr (cPrev @= mCall) |>> getLocation ann]
genBasicBlock (AtomicArrayFetchAdd obj idx value prev ann) = do
    let cAnn = buildGenericAnn ann
    cObj <- genObject obj
    cIdx <- genExpression idx
    cValue <- genExpression value
    cIndexedObj <- genIndexOf cObj cIdx
    cRefIndexedObj <- genAddrOf cIndexedObj noqual cAnn
    cPrev <- genAtomicDestination prev
    mCall <- genAtomicMethodCall "fetch_add" cRefIndexedObj [cValue] cAnn
    return [pre_cr (cPrev @= mCall) |>> getLocation ann]
genBasicBlock (SendMessage obj arg ann) = do
    let cAnn = buildGenericAnn ann
    cObj <- genObject obj
    -- Generate the C code for the object
    case arg of
        -- | If the argument is null, we must call the send method with a null pointer
        (Literal Null _) -> do
            mCall <- genMsgQueueSendNULLExpr cObj cAnn
            return [pre_cr mCall |>> getLocation ann]
        -- | If the argument is an access object, we can use it directly
        (AccessObject {}) -> do
            cArg <- genExpression arg
            mCall <- genMsgQueueSendCall cObj cArg cAnn
            return [pre_cr mCall |>> getLocation ann]
        -- | If it is not an object, must store it in a temporary variable,
        -- initialized as a declaration is when the argument is an initializer
        _ -> do
            cArg <- genExpression arg
            cInit <- genInitializerExpr arg
            let cArgType = getCExprType cArg
                cTmp = "msg" @: cArgType
            mCall <- genMsgQueueSendCall cObj cTmp cAnn
            return [
                    no_cr $ block [
                        no_cr $ var "msg" cArgType @:= cInit |>> getLocation ann,
                        no_cr mCall
                    ]
                ]
genBasicBlock ifElse@(IfElseBlock (CondIf expr ifBlks ifAnn) elifsBlks elseBlk ann) = do
    cExpr <- genDecision (Just "if") expr
    cIfBlk <- (++) <$> branchPoint opens (getLocation ifAnn) <*> (concat <$> traverse genBlocks (blockBody ifBlks))
    cElseBlk <- mapM (\elseBlk' -> do
                    point <- branchPoint opens (getLocation (condElseAnnotation elseBlk'))
                    blks <- concat <$> traverse genBlocks (blockBody . condElseBody $ elseBlk')
                    return $ commentedStatement (statementComment (condElseAnnotation elseBlk'))
                        (trail_cr . block $ point ++ blks) |>> getLocation ann) elseBlk
    mAlts <- genAlternatives cElseBlk elifsBlks
    case mAlts of
        Nothing -> return [pre_cr $ _if cExpr (trail_cr . block $ cIfBlk) |>> getLocation ann]
        Just cAlts -> return [pre_cr $ _if_else cExpr (trail_cr . block $ cIfBlk) cAlts |>> getLocation ann]

    where

        -- | Whether the branches get the points of the trace
        opens = opensPaths ifElse

        genAlternatives :: Maybe CStatement -> [CondElseIf SemanticAnn] -> CGenerator (Maybe CStatement)
        genAlternatives prev [] = return prev
        genAlternatives prev (CondElseIf expr' blk ann' : xs) = do
            cExpr' <- genDecision (Just "if") expr'
            point <- branchPoint opens (getLocation ann')
            cBlk <- commentedStatement (statementComment ann') . trail_cr . block . (point ++) . concat
                <$> traverse genBlocks (blockBody blk)
            mPrev <- genAlternatives prev xs
            case mPrev of
                Nothing -> return . Just $ _if cExpr' cBlk |>> getLocation ann'
                Just prev' -> return . Just $ _if_else cExpr' cBlk prev' |>> getLocation ann'

genBasicBlock (ForLoopBlock (Ident iterator _) (ResolvedType iteratorTS _) initValue endValue breakCond body ann) = do
    initExpr <- genExpression initValue
    endExpr <- genExpression endValue
    cIteratorType <- genType noqual iteratorTS
    covered <- gets (isJust . coverageState)
    let loc = getLocation ann
        cIteratorExpr = iterator @: cIteratorType |>> loc
        cRange = cIteratorExpr @< endExpr |>> loc
    condExpr <-
        case breakCond of
            Nothing | covered -> do
                decision <- newPoint (DecisionPoint (Just "for")) loc
                witness decision loc cRange
            Nothing -> return cRange
            -- | The guard is a decision, with the range and the while as its conditions
            Just break' | covered -> do
                decision <- newPoint (DecisionPoint (Just "for")) loc
                rangeFlag <- newPoint (ConditionPoint decision) loc
                cRange' <- witness rangeFlag loc cRange
                cBreak <- genConditions decision break'
                witness decision loc (cRange' @&& cBreak |>> loc)
            Just break' -> do
                    cBreak <- genExpression break'
                    return $ cRange @&& cBreak |>> loc

    cBody <- concat <$> traverse genBlocks (blockBody body)
    return
        [pre_cr (_for_let
            (var iterator cIteratorType @:= initExpr)
            condExpr
            (iterator @: cIteratorType @= (cIteratorExpr @+ dec 1 @: cIteratorType) @: cIteratorType)
            (trail_cr . block $ cBody)) |>> getLocation ann]
genBasicBlock match@(MatchBlock expr matchCases mDefaultCase ann) = do
    exprType <- withoutConst <$> getExprType expr
    (casePrefix, genParamsStructName) <-
        case exprType of
            -- | If the expression is an enumeration, the case identifier must 
            -- be prefixed with the enumeration identifier.
            (TEnum enumId) ->
                return ((<::>) enumId, genEnumParameterStructName enumId)
            TReference _ (TEnum enumId) ->
                return ((<::>) enumId, genEnumParameterStructName enumId)
            (TOption ts) -> do
                pname <- genOptionParameterStructName ts
                return ((<::>) optionType, const (return pname))
            (TReference _ (TOption ts)) -> do
                pname <- genOptionParameterStructName ts
                return ((<::>) optionType, const (return pname))
            (TStatus ts) -> do
                pname <- genStatusParameterStructName ts
                return ((<::>) statusType, const (return pname))
            (TReference _ (TStatus ts)) -> do
                pname <- genStatusParameterStructName ts
                return ((<::>) statusType, const (return pname))
            (TReference _ (TResult okTy errorTy)) ->
                return ((<::>) resultType, genResultParameterStructName okTy errorTy)
            (TResult okTy errorTy) ->
                return ((<::>) resultType, genResultParameterStructName okTy errorTy)
            _ -> throwError $ InternalError $ "Unsupported match expression type: " ++ show expr
    case expr of
        (ReferenceExpression _ obj _) -> do
            cObj <- genObject obj
            case matchCases of
                -- | If there is only one case, we only need to check the variant if
                -- there is no default case
                [m@(MatchCase (Ident identifier _) _ _ ann')] -> do
                    let loc' = getLocation ann'
                    paramsStructName <- genParamsStructName identifier
                    cTy <- genType noqual (TStruct paramsStructName)
                    case mDefaultCase of
                        Just d@(DefaultCase {}) -> do
                            let cEnumVariantsFieldExpr = cObj @. variant @: uint32_t
                                cCasePrefixIdentExpr = casePrefix identifier @: uint32_t
                            (cTest, test) <- matchTest loc' (cEnumVariantsFieldExpr @== cCasePrefixIdentExpr)
                            theCase <- caseBlock m . flip CSCompound (buildCompoundAnn ann' False True) <$> genMatchCase cObj cTy m
                            cDefaultCase <- genDefaultCase test d
                            return [pre_cr (_if_else cTest theCase cDefaultCase) |>> loc']
                        Nothing -> commentFirst ann' <$> genSoleMatchCase cObj cTy m
                -- | The first one must add a preceding blank line
                m@(MatchCase (Ident identifier _) _ _ ann') : xs -> do
                    let loc' = getLocation ann'
                    paramsStructName <- genParamsStructName identifier
                    cTy <- genType noqual (TStruct paramsStructName)
                    -- | TODO: The size of the enum field has been hardcoded, it should be
                    -- platform dependent
                    let cEnumVariantsFieldExpr = cObj @. variant @: uint32_t |>> getLocation ann
                        cCasePrefixIdentExpr = casePrefix identifier @: uint32_t |>> getLocation ann
                    (cTest, test) <- matchTest loc' (cEnumVariantsFieldExpr @== cCasePrefixIdentExpr)
                    cBlk <- caseBlock m . flip CSCompound (buildCompoundAnn ann' False True) <$> genMatchCase cObj cTy m
                    rest <- genMatchCases cObj casePrefix genParamsStructName test xs
                    return [pre_cr (_if_else cTest cBlk rest) |>> loc']
                _ -> throwError $ InternalError $ "Match statement without cases: " ++ show match
        (AccessObject {}) -> do
            cObj <- genExpression expr >>= getCObject
            case matchCases of
                -- | If there is only one case, we only need to check the variant if
                -- there is no default case
                [m@(MatchCase (Ident identifier _) _ _ ann')] -> do
                    let loc' = getLocation ann'
                    paramsStructName <- genParamsStructName identifier
                    cTy <- genType noqual (TStruct paramsStructName)
                    case mDefaultCase of
                        Just d@(DefaultCase {}) -> do
                            let cEnumVariantsFieldExpr = cObj @. variant @: uint32_t
                                cCasePrefixIdentExpr = casePrefix identifier @: uint32_t
                            (cTest, test) <- matchTest loc' (cEnumVariantsFieldExpr @== cCasePrefixIdentExpr)
                            theCase <- caseBlock m . flip CSCompound (buildCompoundAnn ann' False True) <$> genMatchCase cObj cTy m
                            cDefaultCase <- genDefaultCase test d
                            return [pre_cr (_if_else cTest theCase cDefaultCase) |>> loc']
                        Nothing -> commentFirst ann' <$> genSoleMatchCase cObj cTy m
                -- | The first one must add a preceding blank line
                m@(MatchCase (Ident identifier _) _ _ ann') : xs -> do
                    let loc' = getLocation ann'
                    paramsStructName <- genParamsStructName identifier
                    cTy <- genType noqual (TStruct paramsStructName)
                    -- | TODO: The size of the enum field has been hardcoded, it should be
                    -- platform dependent
                    let cEnumVariantsFieldExpr = cObj @. variant @: uint32_t
                        cCasePrefixIdentExpr = casePrefix identifier @: uint32_t
                    (cTest, test) <- matchTest loc' (cEnumVariantsFieldExpr @== cCasePrefixIdentExpr)
                    cBlk <- caseBlock m . flip CSCompound (buildCompoundAnn ann' False True) <$> genMatchCase cObj cTy m
                    rest <- genMatchCases cObj casePrefix genParamsStructName test xs
                    return [pre_cr (_if_else cTest cBlk rest) |>> loc']
                _ -> throwError $ InternalError $ "Match statement without cases: " ++ show match
        _ -> do
            cExpr <- genExpression expr
            cType <- genType noqual exprType
            let decl = var (terminafy "match") cType @:= cExpr
                cObj' = terminafy "match" @: cType
            case matchCases of
                [m@(MatchCase (Ident identifier _) _ _ ann')] -> do
                    let loc' = getLocation ann'
                    paramsStructName <- genParamsStructName identifier
                    cTy <- genType noqual (TStruct paramsStructName)
                    case mDefaultCase of
                        Just d@(DefaultCase {}) -> do
                            let cEnumVariantsFieldExpr = cObj' @. variant @: uint32_t
                                cCasePrefixIdentExpr = casePrefix identifier @: uint32_t
                            (cTest, test) <- matchTest loc' (cEnumVariantsFieldExpr @== cCasePrefixIdentExpr)
                            cBlk <- caseBlock m . trail_cr . block <$> genMatchCase cObj' cTy m
                            cDefaultCase <- genDefaultCase test d
                            return [pre_cr $ (trail_cr . block) (pre_cr decl : [pre_cr
                                    (_if_else cTest cBlk cDefaultCase) |>> loc'])]
                        Nothing -> do
                            soleCasePoint ann'
                            cBlk <- commentFirst ann' <$> genMatchCase cObj' cTy m
                            return [no_cr $ (trail_cr . block) (pre_cr decl : cBlk)]
                m@(MatchCase (Ident identifier _) _ _ ann') : xs -> do
                    paramsStructName <- genParamsStructName identifier
                    cTy <- genType noqual (TStruct paramsStructName)
                    let cEnumVariantsFieldExpr = cObj' @. variant @: uint32_t
                        cCasePrefixIdentExpr = casePrefix identifier @: uint32_t
                    (cTest, test) <- matchTest (getLocation ann') (cEnumVariantsFieldExpr @== cCasePrefixIdentExpr)
                    cBlk <- caseBlock m . trail_cr . block <$> genMatchCase cObj' cTy m
                    rest <- genMatchCases cObj' casePrefix genParamsStructName test xs
                    return [pre_cr $ (trail_cr . block) (pre_cr decl : [pre_cr
                            (_if_else cTest cBlk rest)])]
                _ -> throwError $ InternalError $ "Match statement without cases: " ++ show match

    where

        genMatchCases ::
            -- | The expression to match
            CObject
            -- | A function to prefix the case identifier
            -> (Identifier -> Identifier)
            -- | A function to get the parameter struct name
            -> (Identifier -> CGenerator Identifier)
            -- | The test of the case before, with coverage
            -> Maybe Integer
            -- | The list of remaining match cases
            -> [MatchCase SemanticAnn]
            -> CGenerator CStatement
        -- | This should never happen
        genMatchCases _ _ _ _ [] = throwError $ InternalError "Match statement without cases"
        -- | The last one does not need to check the variant
        genMatchCases cObj casePrefix genParamsStructName previous [m@(MatchCase (Ident identifier _) _ _ ann')] = do
            paramsStructName <- genParamsStructName identifier
            cTy <- genType noqual (TStruct paramsStructName)
            case mDefaultCase of
                Just d -> do
                    let cEnumVariantsFieldExpr = cObj @. variant @: uint32_t |>> getLocation ann
                        cCasePrefixIdentExpr = casePrefix identifier @: uint32_t |>> getLocation ann
                    (cExpr', test) <- matchTest (getLocation ann') (cEnumVariantsFieldExpr @== cCasePrefixIdentExpr |>> getLocation ann')
                    cBlk <- caseBlock m . trail_cr . block <$> genMatchCase cObj cTy m
                    cDefaultCase <- genDefaultCase test d
                    return $ _if_else cExpr' (cBlk |>> getLocation ann') cDefaultCase |>> getLocation ann'
                Nothing -> do
                    mapM_ (\p -> casePoint (AfterCase p) (getLocation ann')) previous
                    cBlk <- caseBlock m . trail_cr . block <$> genMatchCase cObj cTy m
                    return $ cBlk |>> getLocation ann'
        genMatchCases cObj casePrefix genParamsStructName _ (m@(MatchCase (Ident identifier _) _ _ ann') : xs) = do
            let cEnumVariantsFieldExpr = cObj @. variant @: uint32_t |>> getLocation ann'
                cCasePrefixIdentExpr = casePrefix identifier @: uint32_t |>> getLocation ann'
            (cExpr', test) <- matchTest (getLocation ann') (cEnumVariantsFieldExpr @== cCasePrefixIdentExpr |>> getLocation ann')
            paramsStructName <- genParamsStructName identifier
            cTs <- genType noqual (TStruct paramsStructName)
            cBlk <- caseBlock m . trail_cr . block <$> genMatchCase cObj cTs m
            rest <- genMatchCases cObj casePrefix genParamsStructName test xs
            return $ _if_else cExpr' (cBlk |>> getLocation ann') rest |>> getLocation ann'

        genMatchCase ::
            CObject -> CType
            -> MatchCase SemanticAnn
            -> CGenerator [CCompoundBlockItem]
        genMatchCase cObj cParamsStructType c@(MatchCase _ _ blk' ann') = do
            point <- branchPoint opens (getLocation ann')
            decls <- genMatchCaseParams cObj cParamsStructType c
            cBlk <- concat <$> traverse genBlocks (blockBody blk')
            return $ point ++ decls ++ cBlk

        -- | The only case of a match without a default needs no check of the
        -- variant. When it binds no variable either, nothing reads the matched
        -- object, so it is discarded with a cast to void.
        genSoleMatchCase ::
            CObject -> CType
            -> MatchCase SemanticAnn
            -> CGenerator [CCompoundBlockItem]
        genSoleMatchCase cObj cParamsStructType c@(MatchCase _ _ blk' ann') = do
            soleCasePoint ann'
            point <- branchPoint opens (getLocation ann')
            decls <- genMatchCaseParams cObj cParamsStructType c
            cBlk <- concat <$> traverse genBlocks (blockBody blk')
            let cAnn = internalAnn CGenericAnn
                discard = CBlockStmt $ CSDo
                    (CExprCast (CExprValOf cObj (getCObjType cObj) cAnn) (CTVoid noqual) cAnn)
                    (internalAnn (CStatementAnn True False Nothing))
            return $ point ++ (if null decls then [discard] else decls) ++ cBlk

        -- | The block of the default case, with its comment, entered when the
        -- test of the case before it is false
        genDefaultCase :: Maybe Integer -> DefaultCase SemanticAnn -> CGenerator CStatement
        genDefaultCase previous (DefaultCase blk' ann') = do
            mapM_ (\p -> casePoint (AfterCase p) (getLocation ann')) previous
            point <- branchPoint opens (getLocation ann')
            items <- concat <$> traverse genBlocks (blockBody blk')
            return $ commentedStatement (statementComment ann') (trail_cr . block $ point ++ items) |>> getLocation ann'

        -- | Whether the cases get the points of the trace
        opens = opensPaths match

        -- | The block of a case with its comment.
        caseBlock :: MatchCase SemanticAnn -> CStatement -> CStatement
        caseBlock = commentedStatement . statementComment . matchAnnotation

        -- | The only case of a match without a default, entered when the match runs
        soleCasePoint ann' = currentStatement >>= mapM_ (\s -> casePoint (WithStatement s) (getLocation ann'))

        genMatchCaseParams :: CObject -> CType -> MatchCase SemanticAnn -> CGenerator [CCompoundBlockItem]
        genMatchCaseParams cObj cParamsStructType (MatchCase (Ident this_variant _) params _ ann'@(SemanticAnn semann _)) = do
            let loc' = getLocation ann'
            -- | The variables a case binds are immutable, as a let is, so they
            -- are const in C
            cParamTypes <- case getMatchCaseTypes semann of
                Just ts -> traverse (genType constqual) ts
                Nothing -> throwError $ InternalError "Match case without types"
            -- The parameters are numbered before the ignored ones are dropped,
            -- so that each one reads the field of its own position.
            let paramDecl param index cParamType =
                    let cField = (cObj @. this_variant @: cParamsStructType) @. variantParamField index in
                    case cParamType of
                        CTPointer {} -> var param cParamType @:= addrOf (cField @: cParamType)
                        _ -> var param cParamType @:= cField @: cParamType
                decls = [paramDecl param index cParamType
                            | (Ident param _, index, cParamType) <- zip3 params [0..] cParamTypes
                            , not (isIgnoredParameter param)]
            case decls of
                [] -> return []
                (d : ds) -> return $ (pre_cr d |>> loc') : map (\d' -> no_cr d' |>> loc') ds


genBasicBlock (ReturnBlock mExpr ann) = do
    exit <- exitPoint (getLocation ann)
    case mExpr of
        Nothing ->
            return $ exit ++ [pre_cr (_return Nothing) |>> getLocation ann]
        Just expr -> do
            cExpr <- genExpression expr
            return $ exit ++ [pre_cr (_return (Just cExpr)) |>> getLocation ann]
-- | The continued action runs in place of the rest of the current one, which
-- then returns, since actions return nothing.
genBasicBlock (ContinueBlock expr ann) = do
    exit <- exitPoint (getLocation ann)
    cExpr <- genExpression expr
    return $ exit ++ [
            pre_cr cExpr |>> getLocation ann,
            no_cr (_return Nothing) |>> getLocation ann
        ]
genBasicBlock (RebootBlock ann) = do
    exit <- finalExitPoint (getLocation ann)
    return $ exit ++ [pre_cr $ termina__exec__reboot @@ [] |>> getLocation ann]
genBasicBlock (NoReturnCall expr ann) = do
    exit <- finalExitPoint (getLocation ann)
    cExpr <- genExpression expr
    return $ exit ++ [
            pre_cr $ termina__exec__handover @@ [] |>> getLocation ann,
            no_cr cExpr |>> getLocation ann
        ]
-- | A system call is generated as any other call through an access port: the
-- block only tells the schedulability analysis that it calls the platform.
genBasicBlock (SystemCall obj ident args ann) = genAccessPortCall obj ident args ann

-- | The test of a case of a match, with its witness and its index when the module has coverage.
matchTest :: Location -> CExpression -> CGenerator (CExpression, Maybe Integer)
matchTest loc cTest = do
    covered <- gets (isJust . coverageState)
    if covered
        then do
            decision <- newPoint (DecisionPoint (Just "case")) loc
            cWitness <- witness decision loc cTest
            return (cWitness, Just decision)
        else return (cTest, Nothing)

-- | A call to a procedure through an access port, which passes the event and
-- the object the port is connected to, whatever the kind of the interface
genAccessPortCall :: Object SemanticAnn -> Identifier -> [Expression SemanticAnn] -> SemanticAnn -> CGenerator [CCompoundBlockItem]
genAccessPortCall obj ident args ann = do
    typeObj <- getObjType obj
    case typeObj of
        TAccessPort (TTestEmitterAccess _) -> genTestComponentCall obj ident args ann
        TAccessPort (TTestChannelAccess _) -> genTestComponentCall obj ident args ann
        _ -> genInterfaceCall obj ident args ann

-- | The port of an object of the form self->port, for the map of the trace.
portName :: Object SemanticAnn -> Identifier
portName obj = case obj of
    MemberAccess _ ident _ -> identName ident
    DereferenceMemberAccess _ ident _ -> identName ident
    _ -> ""

-- | A call through an access port to a TestEmitter or a TestChannel
genTestComponentCall :: Object SemanticAnn -> Identifier -> [Expression SemanticAnn] -> SemanticAnn -> CGenerator [CCompoundBlockItem]
genTestComponentCall obj ident args ann = do
    let loc = getLocation ann
    cPort <- genObject obj
    cEventArg <- genEventParamArg (internalAnn CGenericAnn)
    let cThat = cPort @. thatField @: ptr void
        call cArgs = (cPort @. ident @: CTFunction void []) @@ (cEventArg : cThat : cArgs) |>> loc
    case (ident, args) of
        -- | The value goes by address, through a temporary when it is not an object
        ("fire", [arg@(AccessObject {})]) -> do
            cArg <- genExpression arg
            cArgObj <- getCObject cArg
            return [pre_cr (call [addrOf cArgObj]) |>> loc]
        ("fire", [arg]) -> do
            cArg <- genExpression arg
            cInit <- genInitializerExpr arg
            let cArgType = _const (getCExprType cArg)
                cTmp = "value" @: cArgType
            return [
                    pre_cr $ block [
                        no_cr $ var "value" cArgType @:= cInit |>> loc,
                        no_cr (call [addrOf cTmp]) |>> loc
                    ]
                ]
        -- | The tag and the payload of the option go apart
        ("take", [ReferenceExpression _ msgObj _]) -> do
            cMsg <- genObject msgObj
            msgTy <- getObjType msgObj
            cPayloadType <- case msgTy of
                TOption ty -> genType noqual ty
                _ -> throwError $ InternalError $ "take of a non-option object: " ++ show msgObj
            let cTag = cMsg @. variant @: CTTypeDef (terminafy ("enum" <::> optionType <:> "t")) noqual
                cPayload = (cMsg @. optionSomeVariant @: CTVoid noqual) @. variantParamField 0 @: cPayloadType
            return [pre_cr (call [addrOf cTag, addrOf cPayload]) |>> loc]
        -- | discard calls take with a local variable as payload, or with NULL
        -- for a unit message
        ("discard", []) -> do
            portTy <- getObjType obj
            let tagType = CTTypeDef (terminafy ("enum" <::> optionType <:> "t")) noqual
                cTag = "variant" @: tagType
                takeCall cArgs = (cPort @. "take" @: CTFunction void []) @@ (cEventArg : cThat : cArgs) |>> loc
            case portTy of
                TAccessPort (TTestChannelAccess TUnit) ->
                    return [
                            pre_cr $ block [
                                no_cr $ var "variant" tagType,
                                no_cr (takeCall [addrOf cTag, "NULL" @: ptr void]) |>> loc
                            ]
                        ]
                TAccessPort (TTestChannelAccess ty) -> do
                    cElementType <- genType noqual ty
                    return [
                            pre_cr $ block [
                                no_cr $ var "variant" tagType,
                                no_cr $ var "element" cElementType,
                                no_cr (takeCall [addrOf cTag, addrOf ("element" @: cElementType)]) |>> loc
                            ]
                        ]
                _ -> throwError $ InternalError $ "discard on an object that is not a test channel: " ++ show obj
        ("pending", _) -> do
            cArgs <- mapM genExpression args
            return [pre_cr (call cArgs) |>> loc]
        _ -> throwError $ InternalError $ "invalid call to a test component: " ++ ident

genInterfaceCall :: Object SemanticAnn -> Identifier -> [Expression SemanticAnn] -> SemanticAnn -> CGenerator [CCompoundBlockItem]
genInterfaceCall obj ident args ann = do
    (cFuncType, _) <- case ann of
        SemanticAnn (ESem (AppType pts ts)) _ -> do
            cFuncType <- genProcedureType pts
            cRetType <- genType noqual ts
            return (cFuncType, cRetType)
        _ -> throwError $ InternalError $ "Invalid function annotation: " ++ show ann
    -- Generate the C code for the object
    typeObj <- getObjType obj
    cObj <- case (obj, typeObj) of
        (MemberAccess obj' (Ident identifier _) _ann, TAccessPort (TInterface _ iface)) -> do
            cObj' <- genObject obj'
            return $ cObj' @. identifier @: CTTypeDef iface noqual
        (DereferenceMemberAccess obj' (Ident identifier _) _ann, TAccessPort (TInterface _ iface)) -> do
            cObj' <- genObject obj'
            return $ cObj' @. identifier @: CTTypeDef iface noqual
        _ -> throwError $ InternalError $ "Invalid object in procedure call: " ++ show obj
    cEventArg <- genEventParamArg (internalAnn CGenericAnn)
    -- Generate the C code for the parameters
    cArgs <- mapM genExpression args
    return
        [pre_cr ((cObj @. ident @: cFuncType) @@
            (cEventArg : (cObj @. thatField @: ptr void) : cArgs) |>> getLocation ann) |>> getLocation ann]

genStatement :: Statement SemanticAnn -> CGenerator [CCompoundBlockItem]
genStatement (AssignmentStmt obj expr ann) = do
    let loc = getLocation ann
    typeObj <- getObjType obj
    cObj <- genObject obj
    case typeObj of
        -- | A located array is a pointer to its first element in C, indexed as the array itself
        (TFixedLocation ty@(TArray _ _)) -> genValueAssign loc ty (pointedArray cObj)
        -- | Any other fixed location is a pointer in C, so the value goes to the pointed object
        (TFixedLocation ty) -> genValueAssign loc ty (deref cObj)
        _ -> genValueAssign loc typeObj cObj

    where

        pointedArray :: CObject -> CObject
        pointedArray cObj =
            case getCObjType cObj of
                CTPointer cTy _ -> withCObjType cTy cObj
                _ -> cObj

        withCObjType :: CType -> CObject -> CObject
        withCObjType cTy (CVar ident _) = CVar ident cTy
        withCObjType cTy (CField cObj ident _) = CField cObj ident cTy
        withCObjType cTy (CDeref cObj _) = CDeref cObj cTy
        withCObjType cTy (CIndexOf cObj cIndex _) = CIndexOf cObj cIndex cTy
        withCObjType cTy (CObjCast cObj _) = CObjCast cObj cTy

        -- | Composite values are written field by field, which gives a fixed location one access per field
        genValueAssign :: Location -> TerminaType SemanticAnn -> CObject -> CGenerator [CCompoundBlockItem]
        genValueAssign loc ty cObj =
            case ty of
                TArray _ _ -> genArrayAssign loc True 0 cObj expr
                _ -> case expr of
                    (StructInitializer {}) -> genStructAssign loc True 0 cObj expr
                    (MonadicVariantInitializer {}) -> genMonadicVariantAssign loc True 0 cObj expr
                    (EnumVariantInitializer {}) -> genEnumAssign loc True 0 cObj expr
                    _ -> do
                        cExpr <- genExpression expr
                        return [pre_cr (cObj @= cExpr) |>> loc]
genStatement (DeclarationStmt (Ident identifier _) ak (ResolvedType ts _) expr ann) = do
  let loc = getLocation ann
  -- | A let is lowered as a const in C
  cType <- genType (if ak == Immutable then constqual else noqual) ts
  -- | After constant folding every array size is a literal, so a declaration is
  -- always a single C initializer "T x = <init>;". genInitializerExpr expands
  -- array fills and char-array strings into element lists. (Arrays are not
  -- copyTy, so an array-from-array copy is rejected upstream as SE-095 and
  -- never reaches codegen.)
  -- A deferred declaration has no initializer and emits just "T x;".
  case expr of
    Nothing -> return [pre_cr (var identifier cType) |>> loc]
    Just initExpr -> do
      cInit <- genInitializerExpr initExpr
      return [pre_cr (var identifier cType @:= cInit) |>> loc]
genStatement (SingleExpStmt expr ann) = do
    let loc = getLocation ann
    cExpr <- genExpression expr
    return [pre_cr cExpr |>> loc]
-- | Read cast to void, which keeps the access since the field is volatile
genStatement (DiscardStmt expr ann) = do
    let loc = getLocation ann
    cExpr <- genExpression expr
    return [pre_cr (cast (CTVoid noqual) cExpr) |>> loc]

{-# LANGUAGE FlexibleContexts #-}

module Generator.CodeGen.TypeDefinition where

import Elaboration.AST
import Generator.LanguageC.AST
import Semantic.Types
import Control.Monad.Except
import Generator.CodeGen.Common
import Generator.CodeGen.Statement
import Generator.CodeGen.Trace (memberPoint, setTraceExitKind, taskPoint, traceEvent)
import qualified Data.Map.Strict as M
import Utils.Annotations
import Generator.LanguageC.Embedded
import Control.Monad (zipWithM, foldM)
import Data.List (sortOn)
import Generator.CodeGen.Application.Utils
import Generator.CodeGen.Types
import Generator.CodeGen.Expression
import Generator.Monadic
import qualified Data.Set as S
import Control.Monad.State
import Core.Utils
import Generator.CodeGen.Doc

filterStructModifiers :: [Modifier SemanticAnn] -> [Modifier SemanticAnn]
filterStructModifiers = filter (\case
      Modifier "packed" Nothing -> True
      _ -> False)

-- | The members of a struct or a class that a field gives, with the
-- documentation comment of the field.
genFieldMembers :: FieldDefinition SemanticAnn -> CGenerator [CMember]
genFieldMembers fld@(FieldDefinition _ _ ann) = do
    decls <- genFieldDeclaration fld
    doc <- genDoc ann []
    return $ map (documentedMember doc) decls

genFieldDeclaration :: FieldDefinition SemanticAnn -> CGenerator [CDeclaration]
genFieldDeclaration (FieldDefinition (Ident identifier _) (ResolvedType ts@(TFixedLocation {}) _) _) = do
    cTs <- genType noqual ts
    return [field identifier cTs]
genFieldDeclaration (FieldDefinition (Ident identifier _) (ResolvedType (TAccessPort ts@(TAllocator {})) _) _) = do
    cTs <- genType noqual ts
    return [field identifier cTs]
genFieldDeclaration (FieldDefinition (Ident identifier _) (ResolvedType (TAccessPort ts@(TAtomicAccess {})) _) _) = do
    cTs <- genType noqual ts
    return [field identifier cTs]
genFieldDeclaration (FieldDefinition (Ident identifier _) (ResolvedType (TAccessPort ts@(TAtomicArrayAccess {})) _) _) = do
    cTs <- genType noqual ts
    return [field identifier cTs]
genFieldDeclaration (FieldDefinition (Ident identifier _) (ResolvedType (TAccessPort ts@(TDequeAccess {})) _) _) = do
    cTs <- genType noqual ts
    return [field identifier cTs]
genFieldDeclaration (FieldDefinition (Ident identifier _) (ResolvedType (TAccessPort (TInterface _ _)) _) (SemanticAnn (FSem (AccessPortField members)) _)) = do
    let cThatField = field thatField (ptr void)
    memberFields <- mapM genInterfaceProcedureField (M.elems members)
    return [
            CDecl
                (CTSStructUnion
                    (CStruct CStructTag Nothing (undocumentedMember cThatField : memberFields) []))
                (Just identifier) Nothing
        ]

    where

        -- The pointer to a procedure, with the summary of the procedure.
        genInterfaceProcedureField :: InterfaceMember' ResolvedType expr SemanticAnn -> CGenerator CMember
        genInterfaceProcedureField (InterfaceProcedure ak (Ident procedure _) params _modifiers procAnn) = do
            doc <- genBriefDoc procAnn
            cParams <- mapM genCParameter params
            -- | The pointer to the procedure takes the instance as the
            -- procedure itself does: read only when the procedure takes
            -- &self.
            let cThisType = case ak of
                    Immutable -> _const . ptr $ _const void
                    _ -> _const . ptr $ void
                cEventParam = CParameter eventParam (_const . ptr $ _const termina__event_t)
                cThisParam = CParameter thisParam cThisType
                cFuncPointerType = CTFunctionPointer (CTVoid noqual) (cEventParam : cThisParam : cParams) noqual
            return $ documentedMember doc (CDecl (CTypeSpec cFuncPointerType) (Just procedure) Nothing)
genFieldDeclaration (FieldDefinition _ (ResolvedType (TAccessPort (TInterface _ _)) _) ann) = error $ "Invalid access port annotation" ++ show ann
genFieldDeclaration (FieldDefinition (Ident identifier _) (ResolvedType ts _) _) = do
    cTs <- genType noqual ts
    return [field identifier cTs]

genOptionSomeParameterStruct :: TerminaType SemanticAnn ->  CGenerator CFileItem
genOptionSomeParameterStruct ts = do
    cTs <- genType noqual ts
    let fld = field (variantParamField 0) cTs
    identifier <- genOptionParameterStructName ts
    return $ pre_cr $ struct identifier [fld] []

genStatusFailureParameterStruct :: TerminaType SemanticAnn ->  CGenerator CFileItem
genStatusFailureParameterStruct ts = do
    cTs <- genType noqual ts
    let fld = field (variantParamField 0) cTs
    identifier <- genStatusParameterStructName ts
    return $ pre_cr $ struct identifier [fld] []

genStatusStruct :: TerminaType SemanticAnn -> CGenerator [CFileItem]
genStatusStruct ts = do
    paramsStructName <- genStatusParameterStructName ts
    enumStructName <- genEnumStructName statusType
    paramsStructType <- genType noqual (TStruct paramsStructName)
    enumStructType <- genType noqual (TStruct enumStructName)
    let failure = field statusFailureVariant paramsStructType
        this_variant = field variant enumStructType
    identifier <- genStatusStructName ts
    paramStruct <- genStatusFailureParameterStruct ts
    return [
            paramStruct,
            pre_cr $ struct identifier [failure, this_variant] []
        ]

genResultOkParameterStruct :: TerminaType SemanticAnn -> TerminaType SemanticAnn ->  CGenerator CFileItem
genResultOkParameterStruct okTy errorTy = do
    cTs <- genType noqual okTy
    let fld = field (variantParamField 0) cTs
    identifier <- genResultParameterStructName okTy errorTy resultOkVariant
    return $ pre_cr $ struct identifier [fld] []

genResultErrorParameterStruct :: TerminaType SemanticAnn -> TerminaType SemanticAnn ->  CGenerator CFileItem
genResultErrorParameterStruct okTy errorTy = do
    cTs <- genType noqual errorTy
    let fld = field (variantParamField 0) cTs
    identifier <- genResultParameterStructName okTy errorTy resultErrorVariant
    return $ pre_cr $ struct identifier [fld] []

genResultStruct :: TerminaType SemanticAnn -> TerminaType SemanticAnn -> CGenerator [CFileItem]
genResultStruct okTy errorTy = do
    okParamStructName <- genResultParameterStructName okTy errorTy resultOkVariant
    okParamsStructType <- genType noqual (TStruct okParamStructName)
    errorParamStructName <- genResultParameterStructName okTy errorTy resultErrorVariant
    errorParamsStructType <- genType noqual (TStruct errorParamStructName)
    enumStructName <- genEnumStructName resultType
    enumStructType <- genType noqual (TStruct enumStructName)
    let ok = field resultOkVariant okParamsStructType
        err = field resultErrorVariant errorParamsStructType
        this_variant = field variant enumStructType
    identifier <- genResultStructName okTy errorTy
    okParamStruct <- genResultOkParameterStruct okTy errorTy
    errorParamStruct <- genResultErrorParameterStruct okTy errorTy
    return [
            okParamStruct,
            errorParamStruct,
            pre_cr $ struct identifier [ok, err, this_variant] []
        ]

genResultStructFromTypeDef :: TerminaType SemanticAnn -> (TerminaType SemanticAnn, TerminaType SemanticAnn) -> CGenerator [CFileItem]
genResultStructFromTypeDef (TStruct identifier) (okTy@(TStruct okIdentifier), errorTy@(TStruct errorIdentifier)) = do
    genTypes <- gets (generatedTypes . monadicTypes)
    if (identifier == okIdentifier) && (identifier == errorIdentifier) then do
        genResultStruct okTy errorTy
    else if (identifier == okIdentifier) && M.member errorTy genTypes then do
        let errorTyModule = genTypes M.! errorTy
        modify $ \st -> st {
            extraImports = S.insert errorTyModule (extraImports st)
        } 
        genResultStruct okTy errorTy 
    else if (identifier == errorIdentifier) && M.member okTy genTypes then do
        let okTyModule = genTypes M.! okTy
        modify $ \st -> st {
            extraImports = S.insert okTyModule (extraImports st)
        } 
        genResultStruct okTy errorTy 
    else return []
genResultStructFromTypeDef (TStruct identifier) (TStruct okIdentifier, errorTy) =
    if identifier == okIdentifier then
        genResultStruct (TStruct okIdentifier) errorTy
    else
        throwError $ InternalError $ "Invalid result struct: " ++ show identifier ++ " " ++ show okIdentifier ++ " " ++ show errorTy
genResultStructFromTypeDef (TStruct identifier) (okTy, TStruct errorIdentifier) =
    if identifier == errorIdentifier then
        genResultStruct okTy (TStruct errorIdentifier)
    else
        throwError $ InternalError $ "Invalid result struct: " ++ show identifier ++ " " ++ show okTy ++ " " ++ show errorIdentifier
genResultStructFromTypeDef (TEnum identifier) (okTy@(TEnum okIdentifier), errorTy@(TEnum errorIdentifier)) = do
    genTypes <- gets (generatedTypes . monadicTypes)
    if (identifier == okIdentifier) && (identifier == errorIdentifier) then do
        genResultStruct okTy errorTy
    else if (identifier == okIdentifier) && M.member errorTy genTypes then do
        let errorTyModule = genTypes M.! errorTy
        modify $ \st -> st {
            extraImports = S.insert errorTyModule (extraImports st)
        } 
        genResultStruct okTy errorTy 
    else if (identifier == errorIdentifier) && M.member okTy genTypes then do
        let okTyModule = genTypes M.! okTy
        modify $ \st -> st {
            extraImports = S.insert okTyModule (extraImports st)
        } 
        genResultStruct okTy errorTy 
    else return []
genResultStructFromTypeDef (TEnum identifier) (TEnum okIdentifier, errorTy) =
    if identifier == okIdentifier then
        genResultStruct (TEnum okIdentifier) errorTy
    else
        throwError $ InternalError $ "Invalid result enum: " ++ show identifier ++ " " ++ show okIdentifier ++ " " ++ show errorTy
genResultStructFromTypeDef (TEnum identifier) (okTy, TEnum errorIdentifier) =
    if identifier == errorIdentifier then
        genResultStruct okTy (TEnum errorIdentifier)
    else
        throwError $ InternalError $ "Invalid result enum: " ++ show identifier ++ " " ++ show okTy ++ " " ++ show errorIdentifier
genResultStructFromTypeDef _ _ = throwError $ InternalError "Invalid result enum: not a struct"

genOptionStruct :: TerminaType SemanticAnn -> CGenerator [CFileItem]
genOptionStruct ts = do
    paramsStructName <- genOptionParameterStructName ts
    enumStructName <- genEnumStructName optionType
    paramsStructType <- genType noqual (TStruct paramsStructName)
    enumStructType <- genType noqual (TStruct enumStructName)
    let some = field optionSomeVariant paramsStructType
        this_variant = field variant enumStructType
    identifier <- genOptionStructName ts
    paramStruct <- genOptionSomeParameterStruct ts
    return [
            paramStruct,
            pre_cr $ struct identifier [some, this_variant] []
        ]

genAttribute :: Modifier SemanticAnn -> CGenerator CAttribute
genAttribute (Modifier name Nothing) = do
    return $ CAttr name []
genAttribute (Modifier name (Just expr)) = do
    cExpr <- genExpression expr
    return $ CAttr name [cExpr]

genEnumVariantParameterStruct :: SemanticAnn -> Identifier -> EnumVariant SemanticAnn -> CGenerator CFileItem
genEnumVariantParameterStruct ann identifier (EnumVariant (Ident this_variant _) params _) = do
    let cAnn = buildDeclarationAnn ann True
    pParams <- zipWithM genEnumVariantParameter params [0..]
    paramsStructName <- genEnumParameterStructName identifier this_variant
    -- Generated text only for an enum that the author documents
    enumDoc <- genDoc ann []
    let doc = generatedDoc [textInline "Data of ", codeInline (identifier ++ "::" ++ this_variant), textInline "."] <$ enumDoc
    return $ documented doc $ CExtDecl (CEDStructUnion (Just paramsStructName) (CStruct CStructTag Nothing (map undocumentedMember pParams) [])) cAnn
    where
        genEnumVariantParameter :: ResolvedType SemanticAnn -> Integer -> CGenerator CDeclaration
        genEnumVariantParameter (ResolvedType ts _) index = do
            cParamType <- genType noqual ts
            return $ CDecl (CTypeSpec cParamType) (Just (variantParamField index)) Nothing

classifyClassMembers :: (MonadError CGeneratorError m) => TypeDef SemanticAnn -> m ([ClassMember SemanticAnn], [ClassMember SemanticAnn])
classifyClassMembers (Class clsKind _identifier members _provides _modifiers) =
    return $ foldr (\m (fields, funcs) -> case m of
        fld@(ClassField fieldDef) -> case clsKind of
            TaskClass -> (fld : fields, funcs)
            _ -> case fieldDef of
                (FieldDefinition _ (ResolvedType (TSinkPort {}) _) _) -> (fields, funcs)
                (FieldDefinition _ (ResolvedType (TInPort {}) _) _) -> (fields, funcs)
                _ -> (fld : fields, funcs)
        func -> (fields, func : funcs)) ([], []) members
classifyClassMembers e = throwError $ InternalError $ "Not a class definition: " ++ show e

genThisParam :: (MonadError CGeneratorError m) => m CDeclaration
genThisParam = return $ field thisParam (_const . ptr $ void)

genConstThisParam :: (MonadError CGeneratorError m) => m CDeclaration
genConstThisParam = return $ field thisParam (_const . ptr $ _const void)

genThatParam :: (MonadError CGeneratorError m) => m CDeclaration
genThatParam = return $ field thatField (_const . ptr $ void)

getEventParam :: (MonadError CGeneratorError m) => m CDeclaration
getEventParam = return $ field eventParam (_const . ptr $ _const termina__event_t)

genSelfParam :: (MonadError CGeneratorError m) => AnnASTElement SemanticAnn -> m CDeclaration
genSelfParam (TypeDefinition (Class _clsKind (Ident identifier _) _members _provides _modifiers) _) =
    return $ CDecl (CTypeSpec (CTPointer (CTTypeDef identifier noqual) constqual)) (Just selfParam) Nothing
genSelfParam e = throwError $ InternalError $ "Not a class definition: " ++ show e

genConstSelfParam :: (MonadError CGeneratorError m) => AnnASTElement SemanticAnn -> m CDeclaration
genConstSelfParam (TypeDefinition (Class _clsKind (Ident identifier _) _members _provides _modifiers) _) =
    return $ CDecl (CTypeSpec (CTPointer (CTTypeDef identifier constqual) constqual)) (Just selfParam) Nothing
genConstSelfParam e = throwError $ InternalError $ "Not a class definition: " ++ show e

genSelfCastStmt :: SemanticAnn -> Identifier -> CGenerator CCompoundBlockItem
genSelfCastStmt ann identifier = do
    selfCType <- genType noqual (TStruct identifier)
    let cExpr = cast (ptr selfCType) (thisParam @: ptr void)
    return $ pre_cr (var selfParam (ptr selfCType) @:= cExpr) |>> getLocation ann

genConstSelfCastStmt :: SemanticAnn -> Identifier -> CGenerator CCompoundBlockItem
genConstSelfCastStmt ann identifier = do
    selfCType <- genType constqual (TStruct identifier)
    let cExpr = cast (ptr selfCType) (thisParam @: ptr (_const void))
    return $ pre_cr (var selfParam (ptr selfCType) @:= cExpr) |>> getLocation ann

-- | termina__resource__lock(&__ev->owner, &self->_lock_type);
genResourceLockStmt :: SemanticAnn -> Identifier -> CGenerator CCompoundBlockItem
genResourceLockStmt ann identifier = do
    selfCType <- genType noqual (TStruct identifier)
    cEventObj <- genEventParamObj
    let lock = termina__resource__lock @@ [
            addrOf (cEventObj @. "owner" @: termina__id_t),
            addrOf ("self" @: ptr selfCType @. resourceLockTypeField @: termina__resource_lock_type_t)
            ]
    return $ pre_cr lock |>> getLocation ann

genResourceUnlockStmt :: SemanticAnn -> Identifier -> CGenerator CCompoundBlockItem
genResourceUnlockStmt ann identifier = do
    selfCType <- genType noqual (TStruct identifier)
    cEventObj <- genEventParamObj
    let unlock = termina__resource__unlock @@ [
            addrOf (cEventObj @. "owner" @: termina__id_t),
            addrOf ("self" @: ptr selfCType @. resourceLockTypeField @: termina__resource_lock_type_t)
            ]
    return $ pre_cr unlock |>> getLocation ann

-- | TypeDef pretty printer.
genTypeDefinitionDecl :: AnnASTElement SemanticAnn -> CGenerator [CFileItem]
genTypeDefinitionDecl (TypeDefinition (Struct (Ident identifier _) fls modifiers) ann) = do
    let cAnn = buildDeclarationAnn ann True
    doc <- genDoc ann []
    structModifiers <- mapM genAttribute (filterStructModifiers modifiers)
    cFields <- concat <$> traverse genFieldMembers fls
    opts <- gets (optionTypes . monadicTypes)
    optsDeclExt <- if S.member (TStruct identifier) opts then
        genOptionStruct (TStruct identifier)
        else return []
    stats <- gets (statusTypes . monadicTypes)
    statusDeclExt <- if S.member (TStruct identifier) stats then
        genStatusStruct (TStruct identifier)
        else return []
    results <- gets (resultTypes . monadicTypes)
    resultsDeclExt <- concat <$> case M.lookup (TStruct identifier) results of
        Nothing -> return []
        Just resultSet -> mapM (genResultStructFromTypeDef (TStruct identifier)) (S.toList resultSet)
    currModule <- gets currentModule
    modify $ \st -> st {
            monadicTypes = (monadicTypes st) {
                generatedTypes = M.insert (TStruct identifier) currModule (generatedTypes . monadicTypes $ st)
            }
        }
    return $ documented doc (CExtDecl (CEDStructUnion (Just identifier) (CStruct CStructTag Nothing cFields structModifiers)) cAnn) : (optsDeclExt ++ statusDeclExt ++ resultsDeclExt)
genTypeDefinitionDecl (TypeDefinition (Enum (Ident identifier _) variants _) ann) = do
    let cAnn = buildDeclarationAnn ann True
        variantsWithParams = filter (not . null . assocData) variants
    enumName <- genEnumStructName identifier
    pEnumVariants <- mapM (\(EnumVariant (Ident this_variant _) _ variantAnn) -> do
        name <- genEnumVariantName identifier this_variant
        doc <- genDoc variantAnn []
        return (documentedEnumerator doc name)) variants
    pEnumParameterStructs <- mapM (genEnumVariantParameterStruct ann identifier) variantsWithParams
    doc <- genDoc ann []
    enumStruct <- documented doc <$> genEnumStruct enumName variantsWithParams
    opts <- gets (optionTypes . monadicTypes)
    optsDeclExt <- if S.member (TEnum identifier) opts then
        genOptionStruct (TStruct identifier)
        else return []
    stats <- gets (statusTypes . monadicTypes)
    statusDeclExt <- if S.member (TEnum identifier) stats then
        genStatusStruct (TStruct identifier)
        else return []
    -- Generated text only for an enum that the author documents
    let tagDoc = generatedDoc [textInline "Variants of ", codeInline identifier, textInline "."] <$ doc
    return $ documented tagDoc (CExtDecl (CEDEnum (Just enumName) (CEnum Nothing pEnumVariants [])) cAnn)
                : pEnumParameterStructs ++ (enumStruct : optsDeclExt ++ statusDeclExt)

        where

            genParameterUnionField :: EnumVariant SemanticAnn -> CGenerator CDeclaration
            genParameterUnionField (EnumVariant (Ident this_variant _) _ _) = do
                paramsStructName <- genEnumParameterStructName identifier this_variant
                paramsStructType <- genType noqual (TStruct paramsStructName)
                return $ CDecl (CTypeSpec paramsStructType) (Just this_variant) Nothing

            genParameterUnion :: [EnumVariant SemanticAnn] -> CGenerator CDeclaration
            genParameterUnion variantsWithParams = do
                pFields <- mapM genParameterUnionField variantsWithParams
                return $ CDecl (CTSStructUnion (CStruct CUnionTag Nothing (map undocumentedMember pFields) [])) Nothing Nothing

            genEnumStruct :: Identifier -> [EnumVariant SemanticAnn] -> CGenerator CFileItem
            genEnumStruct enumName variantsWithParams = do
                enumType <- genType noqual (TStruct enumName)
                let enumField = field variant enumType
                case variantsWithParams of
                    [] -> return $ pre_cr $ struct identifier [enumField] [] |>> getLocation ann
                    [v] -> do
                        unionField <- genParameterUnionField v
                        return $ pre_cr $ struct identifier [enumField, unionField] [] |>> getLocation ann
                    _ -> do
                        unionField <- genParameterUnion variantsWithParams
                        return $ pre_cr $ struct identifier [enumField, unionField] [] |>> getLocation ann
genTypeDefinitionDecl (TypeDefinition (Interface RegularInterface _identifier _extends _procs _mods) _ann) = return []

genTypeDefinitionDecl clsdef@(TypeDefinition cls@(Class clsKind (Ident identifier _) members _provides modifiers) ann) = do
    -- | Classify class members into fields and functions.
    (fields, functions) <- classifyClassMembers cls
    structModifiers <- mapM genAttribute (filterStructModifiers modifiers)
    fields' <- case clsKind of
        TaskClass -> return fields
        _ -> return $ filter (\case {
            ClassField (FieldDefinition _ (ResolvedType (TSinkPort {}) _) _) -> False;
            ClassField (FieldDefinition _ (ResolvedType (TInPort {}) _) _) -> False;
            _ -> True}) fields
    cFields <- concat <$> traverse genClassField fields'
    cFunctions <- traverse (genClassFunctionDeclaration clsdef) (filter (not . isPrivateClassMember) functions)
    doc <- genDoc ann [] >>= case ann of
        SemanticAnn (TSem (ResourceClassTypeDef ifaces)) _ -> withProvides ifaces
        _ -> return
    let generatedFields = case clsKind of
            TaskClass ->
                let cMsgQueueIDField = field taskMsgQueueIDField (typeDef terminaID)
                    cTaskIDField = field taskIDField (typeDef terminaID) in
                [cTaskIDField, cMsgQueueIDField]
            HandlerClass -> [field handlerIDField (typeDef terminaID)]
            ResourceClass -> [field resourceLockTypeField termina__resource_lock_type_t]
            _ -> []
        structFields = map undocumentedMember generatedFields ++ cFields
        cStruct = documented doc $ pre_cr (documentedStruct identifier structFields structModifiers |>> getLocation ann)
    case clsKind of
        TaskClass -> do
            cTaskFunction <- genTaskFunctionDeclaration
            cPortDefines <- genPortDefines
            return $ cPortDefines ++ [cStruct, cTaskFunction] ++ cFunctions
        _ ->
            return $ cStruct : cFunctions

    where

        -- | Index of each sink and in port of a task class, which tags the
        -- events of its queue. Sink ports first, then in ports, each group by
        -- name. They belong to the class and go in its header, so that the C
        -- of a module does not depend on the deployment.
        genPortDefines :: CGenerator [CFileItem]
        genPortDefines = do
            let ports = map fst (triggeringPorts members)
            variants <- mapM (genVariantForPort identifier) ports
            let define port v idx = documented (Just (portDoc port)) (_define v (Just [show idx]))
            return $ case zipWith3 define ports variants [0 :: Integer ..] of
                [] -> []
                (first : rest) -> pre_cr first : rest

        portDoc port = generatedDoc [textInline "Identifier of port ", codeInline port, textInline " of class ", codeInline identifier, textInline "."]

        genTaskFunctionDeclaration :: CGenerator CFileItem
        genTaskFunctionDeclaration = do
            let brief = generatedDoc [textInline "Body of the tasks of class ", codeInline identifier,
                    textInline ": it waits for the events of its ports and runs the action that each one triggers."]
                facts = [ [textInline "Port ", codeInline port, textInline " triggers ", codeInline action, textInline "."]
                        | (port, action) <- triggeringPorts members ]
            return $ documented (withFacts facts (Just brief)) $ CExtDecl (CEDFunction Nothing [] void (terminafy ("task_entry" <::> identifier)) [
                    CDecl (CTypeSpec (_const . ptr $ void)) (Just "arg") Nothing
                ]) (buildDeclarationAnn ann True)

        genClassField :: ClassMember SemanticAnn -> CGenerator [CMember]
        genClassField (ClassField fld) = genFieldMembers fld
        genClassField member = throwError $ InternalError $ "invalid class member. Not a field: " ++ show member

genTypeDefinitionDecl ts = throwError $ InternalError $ "Unsupported type definition: " ++ show ts

-- | The ports of a class that trigger its actions, each with the action it
-- triggers: the sink ports first, then the in ports, each group by name, which
-- is the order of the identifiers of the ports of a task class.
triggeringPorts :: [ClassMember SemanticAnn] -> [(Identifier, Identifier)]
triggeringPorts members =
    sortOn fst [ (port, action) | ClassField (FieldDefinition (Ident port _) (ResolvedType (TSinkPort _ action) _) _) <- members ]
    ++ sortOn fst [ (port, action) | ClassField (FieldDefinition (Ident port _) (ResolvedType (TInPort _ action) _) _) <- members ]

-- | Methods and viewers can only be called from the members of their own
-- class, which are all defined in the same source file. They have internal
-- linkage and they are not declared in the header file.
isPrivateClassMember :: ClassMember a -> Bool
isPrivateClassMember (ClassMethod {}) = True
isPrivateClassMember (ClassViewer {}) = True
isPrivateClassMember _ = False

-- | Declaration of a class member function. The declarations of the private
-- member functions carry the static storage class specifier.
genClassFunctionDeclaration :: AnnASTElement SemanticAnn -> ClassMember SemanticAnn -> CGenerator CFileItem
genClassFunctionDeclaration clsdef@(TypeDefinition (Class _ (Ident identifier _) classMembers _ _) ann) member = do
    -- The comment is the one of the member, with its own parameters; a
    -- procedure inherits from its interface what it does not write.
    doc <- case member of
        ClassProcedure _ (Ident procedure _) params _ procAnn -> do
            iface <- interfaceProcedure procedure
            genProcedureDoc procAnn params iface
        _ -> genDoc (getAnnotation member) memberParams
    documented (withFacts facts (withGeneratedParams (eventParamDoc : generatedParams) doc)) <$> declaration

  where

    memberParams = case member of
        ClassViewer _ params _ _ _ -> params
        ClassMethod _ _ params _ _ _ -> params
        ClassAction _ _ param _ _ -> maybe [] pure param
        _ -> []

    -- The procedure of the interface that a procedure implements, which the
    -- annotation of a resource class holds.
    interfaceProcedure procedure = case providedProcedure ann procedure of
        Just inherited -> return inherited
        Nothing -> throwError $ InternalError $ "procedure of no provided interface: " ++ identifier ++ "::" ++ procedure

    -- The ports that trigger an action.
    facts = case member of
        ClassAction _ (Ident action _) _ _ _ ->
            [ [textInline "Triggered by port ", codeInline port, textInline "."]
            | (port, triggered) <- triggeringPorts classMembers, triggered == action ]
        _ -> []

    -- The parameter of the instance that the generator adds after the event.
    generatedParams = case member of
        ClassViewer {} -> [instanceParamDoc selfParam CParamIn identifier "."]
        ClassMethod ak _ _ _ _ _ -> [instanceParamDoc selfParam (direction ak) identifier "."]
        ClassProcedure ak _ _ _ _ -> [instanceParamDoc thisParam (direction ak) identifier " on which the procedure runs."]
        ClassAction ak _ _ _ _ -> [instanceParamDoc thisParam (direction ak) identifier " whose port triggered the action."]
        ClassCase ak _ _ _ _ -> [instanceParamDoc thisParam (direction ak) identifier "."]
        ClassField _ -> []

    direction Immutable = CParamIn
    direction _ = CParamInOut

    declaration = case member of
        ClassViewer (Ident viewer _) params rts _ _ -> do
            retType <- maybe (return void) (\(ResolvedType ty _) -> genType noqual ty) rts
            cParamDecls <- mapM genParameterDeclaration params
            cEventParam <- getEventParam
            cSelfParam <- genConstSelfParam clsdef
            clsFuncName <- genClassFunctionName identifier viewer
            return $ CExtDecl (CEDFunction storage [] retType clsFuncName (cEventParam : cSelfParam : cParamDecls)) (buildDeclarationAnn ann True)
        ClassProcedure ak (Ident procedure _) params _ _ -> do
            cParamDecls <- mapM genParameterDeclaration params
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            clsFuncName <- genClassFunctionName identifier procedure
            return $ CExtDecl (CEDFunction storage [] void clsFuncName (cEventParam : cThisParam : cParamDecls)) (buildDeclarationAnn ann True)
        ClassMethod ak (Ident method _) params rts _ _ -> do
            cParamDecls <- mapM genParameterDeclaration params
            retType <- maybe (return (CTVoid noqual)) (\(ResolvedType ty _) -> genType noqual ty) rts
            clsFuncName <- genClassFunctionName identifier method
            cEventParam <- getEventParam
            cSelfParam <- case ak of
                Immutable -> genConstSelfParam clsdef
                _ -> genSelfParam clsdef
            return $ CExtDecl (CEDFunction storage [] retType clsFuncName ([cEventParam, cSelfParam] ++ cParamDecls)) (buildDeclarationAnn ann True)
        ClassAction ak (Ident action _) param _ _ -> do
            let retType = void
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            clsFuncName <- genClassFunctionName identifier action
            case param of
                Just p -> do
                    cParamDecl <- genParameterDeclaration p
                    return $ CExtDecl (CEDFunction storage [] retType clsFuncName [cEventParam, cThisParam, cParamDecl]) (buildDeclarationAnn ann True)
                Nothing ->
                    return $ CExtDecl (CEDFunction storage [] retType clsFuncName [cEventParam, cThisParam]) (buildDeclarationAnn ann True)
        -- | A case has the form of an action without parameter
        ClassCase ak (Ident testCase _) _ _ _ -> do
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            clsFuncName <- genClassFunctionName identifier testCase
            return $ CExtDecl (CEDFunction storage [] void clsFuncName [cEventParam, cThisParam]) (buildDeclarationAnn ann True)
        _ -> throwError $ InternalError $ "invalid class member. Not a function: " ++ show member

    storage :: Maybe CStorageSpecifier
    storage = if isPrivateClassMember member then Just CStatic else Nothing

genClassFunctionDeclaration _ member = throwError $ InternalError $ "invalid class definition for member: " ++ show member

genTaskClassCode :: AnnASTElement SemanticAnn -> CGenerator CFileItem
genTaskClassCode (TypeDefinition (Class TaskClass (Ident classId _) members _provides _) _) = do
    cBody <- genBody
    cTaskFunctionName <- taskFunctionName classId
    return $ pre_cr $ function cTaskFunctionName [
            "arg" @: (_const . ptr $ void)
        ] @-> void $ trail_cr . block $
            cBody ++ [pre_cr (_return Nothing)]

    where

        actions :: [(Identifier, TerminaType SemanticAnn, Identifier)]
        actions = foldl (\acc member ->
            case member of
                ClassField (FieldDefinition (Ident identifier _) (ResolvedType (TSinkPort dts action) _) _) -> (identifier, dts, action) : acc
                ClassField (FieldDefinition (Ident identifier _) (ResolvedType (TInPort dts action) _) _) -> (identifier, dts, action) : acc
                _ -> acc
            ) [] members

        getMsgDataVariable :: Bool -> Identifier -> TerminaType SemanticAnn -> CGenerator CCompoundBlockItem
        getMsgDataVariable before action dts = do
            cDataType <- genType noqual dts
            if before then
                return $ pre_cr $ var (action <::> "msg_data") cDataType
            else
                return $ no_cr $ var (action <::> "msg_data") cDataType

        -- | The actions that a port triggers with a datum, each once, with the type of the datum
        triggered :: [(Identifier, TerminaType SemanticAnn)]
        triggered = M.toList (M.fromList [ (action, dts) | (_, dts, action) <- actions, not (sameTy dts TUnit) ])

        getMsgDataVariables :: [(Identifier, TerminaType SemanticAnn)] -> CGenerator [CCompoundBlockItem]
        getMsgDataVariables [] = return []
        getMsgDataVariables ((action, dts) : xs) = do
            decl <- getMsgDataVariable True action dts
            rest <- mapM (uncurry (getMsgDataVariable False)) xs
            return $ decl : rest

        genCase :: (Identifier, TerminaType SemanticAnn, Identifier) -> CGenerator [CCompoundBlockItem]
        genCase (port, TUnit, action) = do
            this_variant <- genVariantForPort classId port
            classFunctionName <- genClassFunctionName classId action
            classStructType <- genType noqual (TStruct classId)

            let classFunctionType = CTFunction void
                    [_const . ptr $ classStructType]
            return
                [
                    -- case variant:
                    pre_cr $ _case (this_variant @: enumFieldType) $
                    -- classFunctionName(&event, self);
                    indent . pre_cr $
                        (classFunctionName @: classFunctionType) @@ [
                            addrOf ("event" @: termina__event_t),
                            "self" @: classStructType],
                    indent . pre_cr $ _break
                ]
        genCase (port, dts, action) = do
            this_variant <- genVariantForPort classId port
            classFunctionName <- genClassFunctionName classId action
            classStructType <- genType noqual (TStruct classId)
            cDataType <- genType noqual dts

            let classFunctionType = CTFunction void
                    [_const . ptr $ classStructType, cDataType]
            return
                [
                    -- case variant:
                    pre_cr $ _case (this_variant @: enumFieldType) $
                    indent . pre_cr $ termina__msg_queue__recv @@
                            [
                                ("self" @: ptr classStructType) @. port @: termina__id_t,
                                cast void_ptr (addrOf ((action <::> "msg_data") @: cDataType)),
                                addrOf ("status" @: termina__error_code_t)
                            ],
                    -- if (status._variant != Status__Success)
                    indent . pre_cr $ _if (
                           "status" @: termina__error_code_t @!= termina__error__none)
                        $ block [
                            -- termina__except__msg_queue_recv_error(port, status);
                            no_cr $ termina__except__msg_queue_recv_error @@ [
                                ("self" @: ptr classStructType) @. port @: termina__id_t,
                                "status" @: termina__error_code_t
                            ]
                        ],
                    -- classFunctionName(&event, self, action_msg_data);
                    indent . pre_cr $
                        (classFunctionName @: classFunctionType) @@ [
                            addrOf ("event" @: termina__event_t),
                            "self" @: classStructType, (action <::> "msg_data") @: cDataType],
                    indent . pre_cr $ _break
                ]

        genLoop :: CGenerator CStatement
        genLoop = do
            classStructType <- genType noqual (TStruct classId)
            cases <- concat <$> traverse genCase actions
            beforeReception <- taskPoint classId TraceNextReception
            event <- traceEvent
            reception <- taskPoint classId TraceReception
            return $ trail_cr . block $ beforeReception ++ [
                    -- | status = termina__msg_queue__recv(
                    -- |                self->__task.msgq_id, &next_msg);
                    pre_cr $ termina__msg_queue__recv @@
                            [
                                ("self" @: ptr classStructType) @. taskMsgQueueIDField @: termina__id_t,
                                addrOf ("event" @: termina__event_t),
                                addrOf ("status" @: termina__error_code_t)
                            ],
                    -- if (status != termina__error__none)
                    pre_cr $ _if
                            ("status" @: termina__error_code_t @!= termina__error__none)
                        $ block [
                            -- termina__except__msg_queue_recv_error(
                            --     self->_task_msg_queue_id, status);
                            no_cr $ termina__except__msg_queue_recv_error @@ [
                                ("self" @: ptr classStructType) @. taskMsgQueueIDField @: termina__id_t,
                                "status" @: termina__error_code_t
                            ]
                        ]
                ] ++ event ++ reception ++ [
                    pre_cr $ _switch ("event" @: termina__event_t @. "port_id" @: termina__id_t) $
                        trail_cr . block $ (cases ++
                            [
                                -- default: the event names a port the task
                                -- does not have, so the event is corrupted
                                pre_cr $ _default $
                                    -- termina__except__runtime_failure(
                                    --     0U, termina__runtime_operation__task_dispatch,
                                    --     termina__error__invalid_id);
                                    indent . pre_cr $ termina__except__runtime_failure @@ [
                                        dec 0 @: size_t,
                                        termina__runtime_operation__task_dispatch,
                                        termina__error__invalid_id
                                    ],
                                    indent . pre_cr $ _break
                            ])
                ]

        genBody :: CGenerator [CCompoundBlockItem]
        genBody = do
            msgDataVars <- getMsgDataVariables triggered
            loop <- genLoop
            return $ [
                    -- ClassIdentifier * self = (ClassIdentifier *)&arg;
                    pre_cr $ var "self" (ptr classId) @:= cast (ptr classId) ("arg" @: ptr void),
                    -- int32_t status = 0;
                    pre_cr $ var "status" termina__error_code_t @:= termina__error__none,
                    -- termina__event_t ev;
                    pre_cr $ var "event" termina__event_t
                ] ++ msgDataVars ++
                [
                    pre_cr $ _for Nothing Nothing Nothing loop
                ]
genTaskClassCode _ = throwError $ InternalError "Not a task class definition"

genClassDefinition :: AnnASTElement SemanticAnn -> CGenerator [CFileItem]
genClassDefinition clsdef@(TypeDefinition cls@(Class clsKind (Ident identifier _) _members _provides _) _) = do
    (_fields, functions) <- classifyClassMembers cls
    -- | The private member functions are not declared in the header file, so
    -- they are declared before the definitions of the members.
    cPrivateDecls <- traverse (genClassFunctionDeclaration clsdef) (filter isPrivateClassMember functions)
    cFunctionDefs <- traverse genClassFunctionDefinition functions
    case clsKind of
        TaskClass -> do
            cTaskClassCode <- genTaskClassCode clsdef
            return $ cPrivateDecls ++ cFunctionDefs ++ [cTaskClassCode]
        _ -> return $ cPrivateDecls ++ cFunctionDefs

    where

        genClassFunctionDefinition :: ClassMember SemanticAnn -> CGenerator CFileItem
        genClassFunctionDefinition (ClassViewer (Ident viewer _) parameters rts (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName identifier viewer
            cRetType <- maybe (return void) (\(ResolvedType ty _) -> genType noqual ty) rts
            cParamDecls <- mapM genParameterDeclaration parameters
            cEventParam <- getEventParam
            cSelfParam <- genConstSelfParam clsdef
            cBody <- genMemberBody viewer parameters $ do
                entry <- memberPoint TraceEntry (getLocation ann)
                foldM (\acc x -> do
                    cStmt <- genBlocks x
                    return $ acc ++ cStmt) entry stmts
            return $ CFunctionDef (Just CStatic) (CFunction cRetType clsFuncName (cEventParam : cSelfParam : cParamDecls)
                (CSCompound cBody (buildCompoundAnn ann False True)))
                (buildDeclarationAnn ann True)
        genClassFunctionDefinition (ClassProcedure ak (Ident procedure _) parameters (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName identifier procedure
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            cParamDecls <- mapM genParameterDeclaration parameters
            cBody <- genMemberBody procedure parameters $ do
                selfCastStmt <- case ak of
                    Immutable -> genConstSelfCastStmt ann identifier
                    _ -> genSelfCastStmt ann identifier
                resourceLockStmt <- genResourceLockStmt ann identifier
                beforeLock <- memberPoint TraceE0 (getLocation ann)
                afterLock <- memberPoint TraceE1 (getLocation ann)
                setTraceExitKind TraceX0
                foldM (\acc x -> do
                    case x of
                        ReturnBlock _ ann' -> do
                            beforeUnlock <- memberPoint TraceX1 (getLocation ann')
                            cStmt <- genBlocks x
                            resourceUnlockStmt <- genResourceUnlockStmt ann' identifier
                            return $ acc ++ beforeUnlock ++ (resourceUnlockStmt : cStmt)
                        _ -> do
                            cStmt <- genBlocks x
                            return $ acc ++ cStmt) (selfCastStmt : beforeLock ++ resourceLockStmt : afterLock) stmts
            return $ CFunctionDef Nothing (CFunction (CTVoid noqual) clsFuncName (cEventParam : cThisParam : cParamDecls)
                (CSCompound cBody (buildCompoundAnn ann False True)))
                (buildDeclarationAnn ann True)

        genClassFunctionDefinition (ClassMethod ak (Ident method _) parameters rts (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName identifier method
            cRetType <- maybe (return void) (\(ResolvedType ty _) -> genType noqual ty) rts
            cEventParam <- getEventParam
            cSelfParam <- case ak of
                Immutable -> genConstSelfParam clsdef
                _ -> genSelfParam clsdef
            cParamDecls <- mapM genParameterDeclaration parameters
            cBody <- genMemberBody method parameters $ do
                entry <- memberPoint TraceEntry (getLocation ann)
                foldM (\acc x -> do
                    cStmt <- genBlocks x
                    return $ acc ++ cStmt) entry stmts
            return $ CFunctionDef (Just CStatic) (CFunction cRetType clsFuncName (cEventParam :  cSelfParam : cParamDecls)
                (CSCompound cBody (buildCompoundAnn ann False True)))
                (buildDeclarationAnn ann True)
        genClassFunctionDefinition (ClassAction ak (Ident action _) param (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName identifier action
            let cRetType = void
            cEventParam <- getEventParam
            cThisParam <-  case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            cBody <- genMemberBody action [p | Just p <- [param]] $ do
                selfCastStmt <- case ak of
                    Immutable -> genConstSelfCastStmt ann identifier
                    _ -> genSelfCastStmt ann identifier
                entry <- memberPoint TraceEntry (getLocation ann)
                foldM (\acc x -> do
                    cStmt <- genBlocks x
                    return $ acc ++ cStmt) (selfCastStmt : entry) stmts
            case param of
                Just p -> do
                    cParam <- genParameterDeclaration p
                    return $ CFunctionDef Nothing (CFunction cRetType clsFuncName [cEventParam, cThisParam, cParam]
                        (CSCompound cBody (buildCompoundAnn ann False True)))
                        (buildDeclarationAnn ann True)
                Nothing ->
                    return $ CFunctionDef Nothing (CFunction cRetType clsFuncName [cEventParam, cThisParam]
                        (CSCompound cBody (buildCompoundAnn ann False True)))
                        (buildDeclarationAnn ann True)
        genClassFunctionDefinition (ClassCase ak (Ident testCase _) parameters (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName identifier testCase
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            cBody <- genMemberBody testCase parameters $ do
                selfCastStmt <- case ak of
                    Immutable -> genConstSelfCastStmt ann identifier
                    _ -> genSelfCastStmt ann identifier
                foldM (\acc x -> do
                    cStmt <- genBlocks x
                    return $ acc ++ cStmt) [selfCastStmt] stmts
            return $ CFunctionDef Nothing (CFunction void clsFuncName [cEventParam, cThisParam]
                (CSCompound cBody (buildCompoundAnn ann False True)))
                (buildDeclarationAnn ann True)
        genClassFunctionDefinition member = throwError $ InternalError $ "invalid class member. Not a function: " ++ show member

        -- | Generates the body of a class member, which receives the event
        -- parameter. The body starts discarding the event parameter, when the
        -- member does not use it, and every ignored parameter.
        genMemberBody :: Identifier -> [Parameter SemanticAnn] -> CGenerator [CCompoundBlockItem] -> CGenerator [CCompoundBlockItem]
        genMemberBody member memberParams genItems = do
            modify (\env -> env { eventParamUsed = False })
            enterUnit (Just identifier) member
            cItems <- genItems
            used <- gets eventParamUsed
            ignored <- mapM (\(Parameter (Ident pid _) (ResolvedType pty _) _) -> do
                cPty <- genType noqual pty
                return (genParameterIdentifier pid, cPty)) [p | p@(Parameter (Ident pid _) _ _) <- memberParams, isIgnoredParameter pid]
            let cEventParamType = _const . ptr $ _const termina__event_t
            return $ genDiscardedParameters ([(eventParam, cEventParamType) | not used] ++ ignored) ++ cItems
genClassDefinition e = throwError $ InternalError $ "AST element is not a class: " ++ show e

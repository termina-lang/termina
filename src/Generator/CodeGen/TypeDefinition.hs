{-# LANGUAGE FlexibleContexts #-}

module Generator.CodeGen.TypeDefinition where

import Elaboration.AST
import Generator.LanguageC.AST
import Semantic.Types
import Control.Monad.Except
import Generator.CodeGen.Common
import Generator.CodeGen.Statement
import Generator.CodeGen.Coverage (setCoveredFunction)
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
genFieldDeclaration (FieldDefinition identifier ts@(TFixedLocation {}) _) = do
    cTs <- genType noqual ts
    return [field (identName identifier) cTs]
genFieldDeclaration (FieldDefinition identifier (TAccessPort ts@(TAllocator {})) _) = do
    cTs <- genType noqual ts
    return [field (identName identifier) cTs]
genFieldDeclaration (FieldDefinition identifier (TAccessPort ts@(TAtomicAccess {})) _) = do
    cTs <- genType noqual ts
    return [field (identName identifier) cTs]
genFieldDeclaration (FieldDefinition identifier (TAccessPort ts@(TAtomicArrayAccess {})) _) = do
    cTs <- genType noqual ts
    return [field (identName identifier) cTs]
genFieldDeclaration (FieldDefinition identifier (TAccessPort ts@(TDequeAccess {})) _) = do
    cTs <- genType noqual ts
    return [field (identName identifier) cTs]
genFieldDeclaration (FieldDefinition identifier (TAccessPort (TInterface _ _)) (SemanticAnn (FSem (AccessPortField members)) _)) = do
    let cThatField = field thatField (ptr void)
    memberFields <- mapM genInterfaceProcedureField (M.elems members)
    return [
            CDecl
                (CTSStructUnion
                    (CStruct CStructTag Nothing (undocumentedMember cThatField : memberFields) []))
                (Just (identName identifier)) Nothing
        ]

    where

        -- The pointer to a procedure, with the summary of the procedure.
        genInterfaceProcedureField :: InterfaceMember' TerminaType expr SemanticAnn -> CGenerator CMember
        genInterfaceProcedureField (InterfaceProcedure ak procedure params _modifiers procAnn) = do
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
            return $ documentedMember doc (CDecl (CTypeSpec cFuncPointerType) (Just (identName procedure)) Nothing)
genFieldDeclaration (FieldDefinition _ (TAccessPort (TInterface _ _)) ann) = error $ "Invalid access port annotation" ++ show ann
genFieldDeclaration (FieldDefinition identifier ts _) = do
    cTs <- genType noqual ts
    return [field (identName identifier) cTs]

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
genEnumVariantParameterStruct ann identifier (EnumVariant this_variant params _) = do
    let cAnn = buildDeclarationAnn ann True
    pParams <- zipWithM genEnumVariantParameter params [0..]
    paramsStructName <- genEnumParameterStructName identifier (identName this_variant)
    -- Generated text only for an enum that the author documents
    enumDoc <- genDoc ann []
    let doc = generatedDoc [textInline "Data of ", codeInline (identifier ++ "::" ++ (identName this_variant)), textInline "."] <$ enumDoc
    return $ documented doc $ CExtDecl (CEDStructUnion (Just paramsStructName) (CStruct CStructTag Nothing (map undocumentedMember pParams) [])) cAnn
    where
        genEnumVariantParameter :: TerminaType SemanticAnn -> Integer -> CGenerator CDeclaration
        genEnumVariantParameter ts index = do
            cParamType <- genType noqual ts
            return $ CDecl (CTypeSpec cParamType) (Just (variantParamField index)) Nothing

classifyClassMembers :: (MonadError CGeneratorError m) => TypeDef SemanticAnn -> m ([ClassMember SemanticAnn], [ClassMember SemanticAnn])
classifyClassMembers (Class clsKind _identifier members _provides _modifiers) =
    return $ foldr (\m (fields, funcs) -> case m of
        fld@(ClassField fieldDef) -> case clsKind of
            TaskClass -> (fld : fields, funcs)
            _ -> case fieldDef of
                (FieldDefinition _ (TSinkPort {}) _) -> (fields, funcs)
                (FieldDefinition _ (TInPort {}) _) -> (fields, funcs)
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
genSelfParam (TypeDefinition (Class _clsKind identifier _members _provides _modifiers) _) =
    return $ CDecl (CTypeSpec (CTPointer (CTTypeDef (identName identifier) noqual) constqual)) (Just selfParam) Nothing
genSelfParam e = throwError $ InternalError $ "Not a class definition: " ++ show e

genConstSelfParam :: (MonadError CGeneratorError m) => AnnASTElement SemanticAnn -> m CDeclaration
genConstSelfParam (TypeDefinition (Class _clsKind identifier _members _provides _modifiers) _) =
    return $ CDecl (CTypeSpec (CTPointer (CTTypeDef (identName identifier) constqual) constqual)) (Just selfParam) Nothing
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
genTypeDefinitionDecl (TypeDefinition (Struct identifier fls modifiers) ann) = do
    let cAnn = buildDeclarationAnn ann True
    doc <- genDoc ann []
    structModifiers <- mapM genAttribute (filterStructModifiers modifiers)
    cFields <- concat <$> traverse genFieldMembers fls
    opts <- gets (optionTypes . monadicTypes)
    optsDeclExt <- if S.member (TStruct (identName identifier)) opts then
        genOptionStruct (TStruct (identName identifier))
        else return []
    stats <- gets (statusTypes . monadicTypes)
    statusDeclExt <- if S.member (TStruct (identName identifier)) stats then
        genStatusStruct (TStruct (identName identifier))
        else return []
    results <- gets (resultTypes . monadicTypes)
    resultsDeclExt <- concat <$> case M.lookup (TStruct (identName identifier)) results of
        Nothing -> return []
        Just resultSet -> mapM (genResultStructFromTypeDef (TStruct (identName identifier))) (S.toList resultSet)
    currModule <- gets currentModule
    modify $ \st -> st {
            monadicTypes = (monadicTypes st) {
                generatedTypes = M.insert (TStruct (identName identifier)) currModule (generatedTypes . monadicTypes $ st)
            }
        }
    return $ documented doc (CExtDecl (CEDStructUnion (Just (identName identifier)) (CStruct CStructTag Nothing cFields structModifiers)) cAnn) : (optsDeclExt ++ statusDeclExt ++ resultsDeclExt)
genTypeDefinitionDecl (TypeDefinition (Enum identifier variants _) ann) = do
    let cAnn = buildDeclarationAnn ann True
        variantsWithParams = filter (not . null . assocData) variants
    enumName <- genEnumStructName (identName identifier)
    pEnumVariants <- mapM (\(EnumVariant this_variant _ variantAnn) -> do
        name <- genEnumVariantName (identName identifier) (identName this_variant)
        doc <- genDoc variantAnn []
        return (documentedEnumerator doc name)) variants
    pEnumParameterStructs <- mapM (genEnumVariantParameterStruct ann (identName identifier)) variantsWithParams
    doc <- genDoc ann []
    enumStruct <- documented doc <$> genEnumStruct enumName variantsWithParams
    opts <- gets (optionTypes . monadicTypes)
    optsDeclExt <- if S.member (TEnum (identName identifier)) opts then
        genOptionStruct (TStruct (identName identifier))
        else return []
    stats <- gets (statusTypes . monadicTypes)
    statusDeclExt <- if S.member (TEnum (identName identifier)) stats then
        genStatusStruct (TStruct (identName identifier))
        else return []
    -- Generated text only for an enum that the author documents
    let tagDoc = generatedDoc [textInline "Variants of ", codeInline (identName identifier), textInline "."] <$ doc
    return $ documented tagDoc (CExtDecl (CEDEnum (Just enumName) (CEnum Nothing pEnumVariants [])) cAnn)
                : pEnumParameterStructs ++ (enumStruct : optsDeclExt ++ statusDeclExt)

        where

            genParameterUnionField :: EnumVariant SemanticAnn -> CGenerator CDeclaration
            genParameterUnionField (EnumVariant this_variant _ _) = do
                paramsStructName <- genEnumParameterStructName (identName identifier) (identName this_variant)
                paramsStructType <- genType noqual (TStruct paramsStructName)
                return $ CDecl (CTypeSpec paramsStructType) (Just (identName this_variant)) Nothing

            genParameterUnion :: [EnumVariant SemanticAnn] -> CGenerator CDeclaration
            genParameterUnion variantsWithParams = do
                pFields <- mapM genParameterUnionField variantsWithParams
                return $ CDecl (CTSStructUnion (CStruct CUnionTag Nothing (map undocumentedMember pFields) [])) Nothing Nothing

            genEnumStruct :: Identifier -> [EnumVariant SemanticAnn] -> CGenerator CFileItem
            genEnumStruct enumName variantsWithParams = do
                enumType <- genType noqual (TStruct enumName)
                let enumField = field variant enumType
                case variantsWithParams of
                    [] -> return $ pre_cr $ struct (identName identifier) [enumField] [] |>> getLocation ann
                    [v] -> do
                        unionField <- genParameterUnionField v
                        return $ pre_cr $ struct (identName identifier) [enumField, unionField] [] |>> getLocation ann
                    _ -> do
                        unionField <- genParameterUnion variantsWithParams
                        return $ pre_cr $ struct (identName identifier) [enumField, unionField] [] |>> getLocation ann
genTypeDefinitionDecl (TypeDefinition (Interface RegularInterface _identifier _extends _procs _mods) _ann) = return []

genTypeDefinitionDecl clsdef@(TypeDefinition cls@(Class clsKind identifier members _provides modifiers) ann) = do
    -- | Classify class members into fields and functions.
    (fields, functions) <- classifyClassMembers cls
    structModifiers <- mapM genAttribute (filterStructModifiers modifiers)
    fields' <- case clsKind of
        TaskClass -> return fields
        _ -> return $ filter (\case {
            ClassField (FieldDefinition _ (TSinkPort {}) _) -> False;
            ClassField (FieldDefinition _ (TInPort {}) _) -> False;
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
        cStruct = documented doc $ pre_cr (documentedStruct (identName identifier) structFields structModifiers |>> getLocation ann)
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
            variants <- mapM (genVariantForPort (identName identifier)) ports
            let define port v idx = documented (Just (portDoc port)) (_define v (Just [show idx]))
            return $ case zipWith3 define ports variants [0 :: Integer ..] of
                [] -> []
                (first : rest) -> pre_cr first : rest

        portDoc port = generatedDoc [textInline "Identifier of port ", codeInline port, textInline " of class ", codeInline (identName identifier), textInline "."]

        genTaskFunctionDeclaration :: CGenerator CFileItem
        genTaskFunctionDeclaration = do
            let brief = generatedDoc [textInline "Body of the tasks of class ", codeInline (identName identifier),
                    textInline ": it waits for the events of its ports and runs the action that each one triggers."]
                facts = [ [textInline "Port ", codeInline port, textInline " triggers ", codeInline action, textInline "."]
                        | (port, action) <- triggeringPorts members ]
            return $ documented (withFacts facts (Just brief)) $ CExtDecl (CEDFunction Nothing [] void (terminafy ("task_entry" <::> (identName identifier))) [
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
    sortOn fst [ ((identName port), action) | ClassField (FieldDefinition port (TSinkPort _ action) _) <- members ]
    ++ sortOn fst [ ((identName port), action) | ClassField (FieldDefinition port (TInPort _ action) _) <- members ]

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
genClassFunctionDeclaration clsdef@(TypeDefinition (Class _ identifier classMembers _ _) ann) member = do
    -- The comment is the one of the member, with its own parameters; a
    -- procedure inherits from its interface what it does not write.
    doc <- case member of
        ClassProcedure _ procedure params _ procAnn -> do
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
    interfaceProcedure procedure = case ann of
        SemanticAnn (TSem (ResourceClassTypeDef ifaces)) _ ->
            case [ (ifaceAnn, ifaceParams)
                 | TypeDefinition (Interface _ _ _ procs _) _ <- ifaces
                 , InterfaceProcedure _ name ifaceParams _ ifaceAnn <- procs, name == procedure ] of
                inherited : _ -> return inherited
                [] -> throwError $ InternalError $ "procedure of no provided interface: " ++ (identName procedure)
        _ -> throwError $ InternalError $ "resource class without its provided interfaces: " ++ (identName identifier)

    -- The ports that trigger an action.
    facts = case member of
        ClassAction _ action _ _ _ ->
            [ [textInline "Triggered by port ", codeInline port, textInline "."]
            | (port, triggered) <- triggeringPorts classMembers, triggered == (identName action) ]
        _ -> []

    -- The parameter of the instance that the generator adds after the event.
    generatedParams = case member of
        ClassViewer {} -> [instanceParamDoc selfParam CParamIn (identName identifier) "."]
        ClassMethod ak _ _ _ _ _ -> [instanceParamDoc selfParam (direction ak) (identName identifier) "."]
        ClassProcedure ak _ _ _ _ -> [instanceParamDoc thisParam (direction ak) (identName identifier) " on which the procedure runs."]
        ClassAction ak _ _ _ _ -> [instanceParamDoc thisParam (direction ak) (identName identifier) " whose port triggered the action."]
        ClassCase ak _ _ _ _ -> [instanceParamDoc thisParam (direction ak) (identName identifier) "."]
        ClassField _ -> []

    direction Immutable = CParamIn
    direction _ = CParamInOut

    declaration = case member of
        ClassViewer viewer params rts _ _ -> do
            retType <- maybe (return void) (genType noqual) rts
            cParamDecls <- mapM genParameterDeclaration params
            cEventParam <- getEventParam
            cSelfParam <- genConstSelfParam clsdef
            clsFuncName <- genClassFunctionName (identName identifier) (identName viewer)
            return $ CExtDecl (CEDFunction storage [] retType clsFuncName (cEventParam : cSelfParam : cParamDecls)) (buildDeclarationAnn ann True)
        ClassProcedure ak procedure params _ _ -> do
            cParamDecls <- mapM genParameterDeclaration params
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            clsFuncName <- genClassFunctionName (identName identifier) (identName procedure)
            return $ CExtDecl (CEDFunction storage [] void clsFuncName (cEventParam : cThisParam : cParamDecls)) (buildDeclarationAnn ann True)
        ClassMethod ak method params rts _ _ -> do
            cParamDecls <- mapM genParameterDeclaration params
            retType <- maybe (return (CTVoid noqual)) (genType noqual) rts
            clsFuncName <- genClassFunctionName (identName identifier) (identName method)
            cEventParam <- getEventParam
            cSelfParam <- case ak of
                Immutable -> genConstSelfParam clsdef
                _ -> genSelfParam clsdef
            return $ CExtDecl (CEDFunction storage [] retType clsFuncName ([cEventParam, cSelfParam] ++ cParamDecls)) (buildDeclarationAnn ann True)
        ClassAction ak action param _ _ -> do
            let retType = void
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            clsFuncName <- genClassFunctionName (identName identifier) (identName action)
            case param of
                Just p -> do
                    cParamDecl <- genParameterDeclaration p
                    return $ CExtDecl (CEDFunction storage [] retType clsFuncName [cEventParam, cThisParam, cParamDecl]) (buildDeclarationAnn ann True)
                Nothing ->
                    return $ CExtDecl (CEDFunction storage [] retType clsFuncName [cEventParam, cThisParam]) (buildDeclarationAnn ann True)
        -- | A case has the form of an action without parameter
        ClassCase ak testCase _ _ _ -> do
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            clsFuncName <- genClassFunctionName (identName identifier) (identName testCase)
            return $ CExtDecl (CEDFunction storage [] void clsFuncName [cEventParam, cThisParam]) (buildDeclarationAnn ann True)
        _ -> throwError $ InternalError $ "invalid class member. Not a function: " ++ show member

    storage :: Maybe CStorageSpecifier
    storage = if isPrivateClassMember member then Just CStatic else Nothing

genClassFunctionDeclaration _ member = throwError $ InternalError $ "invalid class definition for member: " ++ show member

genTaskClassCode :: AnnASTElement SemanticAnn -> CGenerator CFileItem
genTaskClassCode (TypeDefinition (Class TaskClass classId members _provides _) _) = do
    cBody <- genBody
    cTaskFunctionName <- taskFunctionName (identName classId)
    return $ pre_cr $ function cTaskFunctionName [
            "arg" @: (_const . ptr $ void)
        ] @-> void $ trail_cr . block $
            cBody ++ [pre_cr (_return Nothing)]

    where

        actions :: [(Identifier, TerminaType SemanticAnn, Identifier)]
        actions = foldl (\acc member ->
            case member of
                ClassField (FieldDefinition identifier (TSinkPort dts action) _) -> ((identName identifier), dts, action) : acc
                ClassField (FieldDefinition identifier (TInPort dts action) _) -> ((identName identifier), dts, action) : acc
                _ -> acc
            ) [] members

        getMsgDataVariable :: Bool -> Identifier -> TerminaType SemanticAnn -> CGenerator CCompoundBlockItem
        getMsgDataVariable before action dts = do
            cDataType <- genType noqual dts
            if before then
                return $ pre_cr $ var (action <::> "msg_data") cDataType
            else
                return $ no_cr $ var (action <::> "msg_data") cDataType

        getMsgDataVariables :: [(Identifier, TerminaType SemanticAnn, Identifier)] -> CGenerator [CCompoundBlockItem]
        getMsgDataVariables [] = return []
        getMsgDataVariables ((_identifier, dts, action) : xs) = do
            decl <- getMsgDataVariable True action dts
            rest <- mapM (uncurry (getMsgDataVariable False) . (\(_, dts', action') -> (action', dts'))) xs
            return $ decl : rest

        genCase :: (Identifier, TerminaType SemanticAnn, Identifier) -> CGenerator [CCompoundBlockItem]
        genCase (port, TUnit, action) = do
            this_variant <- genVariantForPort (identName classId) port
            classFunctionName <- genClassFunctionName (identName classId) action
            classStructType <- genType noqual (TStruct (identName classId))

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
            this_variant <- genVariantForPort (identName classId) port
            classFunctionName <- genClassFunctionName (identName classId) action
            classStructType <- genType noqual (TStruct (identName classId))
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
            classStructType <- genType noqual (TStruct (identName classId))
            cases <- concat <$> traverse genCase actions
            return $ trail_cr . block $ [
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
                        ],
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
            msgDataVars <- getMsgDataVariables [a | a@(_, dts, _) <- actions, not (sameTy dts TUnit)]
            loop <- genLoop
            return $ [
                    -- ClassIdentifier * self = (ClassIdentifier *)&arg;
                    pre_cr $ var "self" (ptr (identName classId)) @:= cast (ptr (identName classId)) ("arg" @: ptr void),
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
genClassDefinition clsdef@(TypeDefinition cls@(Class clsKind identifier _members _provides _) _) = do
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
        genClassFunctionDefinition (ClassViewer viewer parameters rts (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName (identName identifier) (identName viewer)
            cRetType <- maybe (return void) (genType noqual) rts
            cParamDecls <- mapM genParameterDeclaration parameters
            cEventParam <- getEventParam
            cSelfParam <- genConstSelfParam clsdef
            cBody <- genMemberBody (identName viewer) parameters $ foldM (\acc x -> do
                cStmt <- genBlocks x
                return $ acc ++ cStmt) [] stmts
            return $ CFunctionDef (Just CStatic) (CFunction cRetType clsFuncName (cEventParam : cSelfParam : cParamDecls)
                (CSCompound cBody (buildCompoundAnn ann False True)))
                (buildDeclarationAnn ann True)
        genClassFunctionDefinition (ClassProcedure ak procedure parameters (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName (identName identifier) (identName procedure)
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            cParamDecls <- mapM genParameterDeclaration parameters
            cBody <- genMemberBody (identName procedure) parameters $ do
                selfCastStmt <- case ak of
                    Immutable -> genConstSelfCastStmt ann (identName identifier)
                    _ -> genSelfCastStmt ann (identName identifier)
                resourceLockStmt <- genResourceLockStmt ann (identName identifier)
                foldM (\acc x -> do
                    case x of
                        ReturnBlock _ ann' -> do
                            cStmt <- genBlocks x
                            resourceUnlockStmt <- genResourceUnlockStmt ann' (identName identifier)
                            return $ acc ++ (resourceUnlockStmt : cStmt)
                        _ -> do
                            cStmt <- genBlocks x
                            return $ acc ++ cStmt) [selfCastStmt, resourceLockStmt] stmts
            return $ CFunctionDef Nothing (CFunction (CTVoid noqual) clsFuncName (cEventParam : cThisParam : cParamDecls)
                (CSCompound cBody (buildCompoundAnn ann False True)))
                (buildDeclarationAnn ann True)

        genClassFunctionDefinition (ClassMethod ak method parameters rts (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName (identName identifier) (identName method)
            cRetType <- maybe (return void) (genType noqual) rts
            cEventParam <- getEventParam
            cSelfParam <- case ak of
                Immutable -> genConstSelfParam clsdef
                _ -> genSelfParam clsdef
            cParamDecls <- mapM genParameterDeclaration parameters
            cBody <- genMemberBody (identName method) parameters $ foldM (\acc x -> do
                cStmt <- genBlocks x
                return $ acc ++ cStmt) [] stmts
            return $ CFunctionDef (Just CStatic) (CFunction cRetType clsFuncName (cEventParam :  cSelfParam : cParamDecls)
                (CSCompound cBody (buildCompoundAnn ann False True)))
                (buildDeclarationAnn ann True)
        genClassFunctionDefinition (ClassAction ak action param (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName (identName identifier) (identName action)
            let cRetType = void
            cEventParam <- getEventParam
            cThisParam <-  case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            cBody <- genMemberBody (identName action) [p | Just p <- [param]] $ do
                selfCastStmt <- case ak of
                    Immutable -> genConstSelfCastStmt ann (identName identifier)
                    _ -> genSelfCastStmt ann (identName identifier)
                foldM (\acc x -> do
                    cStmt <- genBlocks x
                    return $ acc ++ cStmt) [selfCastStmt] stmts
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
        genClassFunctionDefinition (ClassCase ak testCase parameters (Block stmts _) ann) = do
            clsFuncName <- genClassFunctionName (identName identifier) (identName testCase)
            cEventParam <- getEventParam
            cThisParam <- case ak of
                Immutable -> genConstThisParam
                _ -> genThisParam
            cBody <- genMemberBody (identName testCase) parameters $ do
                selfCastStmt <- case ak of
                    Immutable -> genConstSelfCastStmt ann (identName identifier)
                    _ -> genSelfCastStmt ann (identName identifier)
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
            setCoveredFunction (identName identifier ++ "::" ++ member)
            cItems <- genItems
            used <- gets eventParamUsed
            ignored <- mapM (\(Parameter pid pty _) -> do
                cPty <- genType noqual pty
                return (genParameterIdentifier (identName pid), cPty)) [p | p@(Parameter pid _ _) <- memberParams, isIgnoredParameter (identName pid)]
            let cEventParamType = _const . ptr $ _const termina__event_t
            return $ genDiscardedParameters ([(eventParam, cEventParamType) | not used] ++ ignored) ++ cItems
genClassDefinition e = throwError $ InternalError $ "AST element is not a class: " ++ show e

{-# LANGUAGE LambdaCase            #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings     #-}
{-# LANGUAGE Strict                #-}
{-# LANGUAGE TupleSections         #-}
module Tokstyle.Linter.TaggedUnion (descr) where

import           Control.Monad               (forM_, unless, when)
import           Control.Monad.State.Strict  (State, execState, get, modify,
                                              put)
import qualified Control.Monad.State.Strict  as State
import           Data.Fix                    (Fix (..), foldFixM, unFix)
import           Data.List                   (elemIndex, find, isPrefixOf,
                                              partition, sortBy)
import qualified Data.Map.Strict             as Map
import           Data.Maybe                  (isJust, mapMaybe)
import           Data.Ord                    (comparing)
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import qualified Data.Text                   as Text
import           Debug.Trace                 (traceM)
import qualified Debug.Trace                 as Debug
import           Language.Cimple             (BinaryOp (..), Lexeme (..),
                                              LiteralType (..), Node,
                                              NodeF (..), lexemeText)
import qualified Language.Cimple             as C
import           Language.Cimple.Diagnostics (CimplePos, Diagnostic,
                                              HasDiagnosticsRich (..))
import           Language.Cimple.TraverseAst (AstActions (..), astActions,
                                              doNode, traverseAst)
import           Prettyprinter               (pretty, (<+>))
import           Text.Read                   (readMaybe)
import qualified Tokstyle.Common             as Common
import           Tokstyle.Common             (backticks, warn, warnDoc)
import           Tokstyle.Common.TypeSystem  (StdType (..), TypeDescr (..),
                                              TypeInfo (..), TypeRef (..),
                                              TypeSystem, collect, collectTypes,
                                              getTypeRefName, lookupType)


data LinterState = LinterState
    { guards    :: [(Node (C.Lexeme Text), Text, [Text])]
    , warnings  :: [Diagnostic CimplePos]
    , varTypes  :: Map.Map Text Text
    , constPtrs :: Set.Set Text
    }

instance HasDiagnosticsRich LinterState CimplePos where
    addDiagnosticRich diag st =
        st { warnings = diag : warnings st }

debugging :: Bool
debugging = False

dtrace :: String -> a -> a
dtrace msg = if debugging then Debug.trace msg else id


isVoidPtr :: (Lexeme Text, TypeInfo) -> Bool
isVoidPtr (_, ty) = isVoid ty
  where
    isVoid (Pointer (BuiltinType VoidTy)) = True
    isVoid (Nullable t)                   = isVoid t
    isVoid (Nonnull t)                    = isVoid t
    isVoid (Owner t)                      = isVoid t
    isVoid (Const t)                      = isVoid t
    isVoid _                              = False


typeSize :: TypeSystem -> TypeInfo -> Maybe Int
typeSize ts = \case
    BuiltinType BoolTy  -> Just 1
    BuiltinType CharTy  -> Just 1
    BuiltinType U08Ty   -> Just 1
    BuiltinType S08Ty   -> Just 1
    BuiltinType U16Ty   -> Just 2
    BuiltinType S16Ty   -> Just 2
    BuiltinType U32Ty   -> Just 4
    BuiltinType S32Ty   -> Just 4
    BuiltinType U64Ty   -> Just 8
    BuiltinType S64Ty   -> Just 8
    BuiltinType SizeTy  -> Just 8
    BuiltinType F32Ty   -> Just 4
    BuiltinType F64Ty   -> Just 8
    Pointer _           -> Just 8
    Owner t             -> typeSize ts t
    Nonnull t           -> typeSize ts t
    Nullable t          -> typeSize ts t
    Const t             -> typeSize ts t
    Sized t _           -> typeSize ts t
    Array (Just t) dims -> (*) <$> typeSize ts t <*> productOfDims dims
    TypeRef _ (L _ _ n) -> lookupTypeSize n
    _                   -> Nothing
  where
    productOfDims dims = product <$> mapM getDim dims
    getDim (IntLit (L _ _ val)) = readMaybe (Text.unpack val)
    getDim _                    = Nothing

    lookupTypeSize name = case lookupType name ts of
        Just (StructDescr _ members) -> sum <$> mapM (typeSize ts . snd) members
        Just (UnionDescr _ members)  -> maximum <$> mapM (typeSize ts . snd) members
        Just (EnumDescr _ _)         -> Just 4
        Just (IntDescr _ _)          -> Just 4
        Just (AliasDescr _ target)   -> typeSize ts target
        _                            -> Nothing


isCompatible :: TypeSystem -> [(Lexeme Text, TypeInfo)] -> Bool
isCompatible ts members =
    case mapMaybe (typeSize ts . snd) members of
        sizes | length sizes == length members && not (null sizes) ->
            case sizes of
                (s:_) -> all (== s) sizes
                []    -> error "isCompatible: sizes list is empty despite check"
        _ -> False


isBuiltin :: TypeInfo -> Bool
isBuiltin (BuiltinType _)    = True
isBuiltin (Const t)          = isBuiltin t
isBuiltin (Nonnull t)        = isBuiltin t
isBuiltin (Nullable t)       = isBuiltin t
isBuiltin (Sized t _)        = isBuiltin t
isBuiltin (Array (Just t) _) = isBuiltin t
isBuiltin (Array Nothing _)  = True -- Array of self? Should not happen in this context.
isBuiltin _                  = False


needsTagging :: TypeSystem -> TypeDescr -> Bool
needsTagging ts desc@(UnionDescr (L _ _ uname) members)
    | all (isBuiltin . snd) members && isCompatible ts members = False
    | otherwise = True
needsTagging _ _ = False


-- | A member goes with the enum constant that is the member name in upper case
-- after the common prefix of the enum, e.g. `friend_message` with
-- `TOX_EVENT_FRIEND_MESSAGE`.
isCorrectTag :: Text -> Text -> Text -> Bool
isCorrectTag prefix mText tagValue =
    Text.stripPrefix prefix tagValue == Just (Text.toUpper mText)


-- | Finds all (StructName, UnionMemberName, TagMemberName, UnionTypeName, EnumTypeName, Prefix, [Errors])
findTaggedUnions :: TypeSystem -> [(Text, Text, Text, Text, Text, Text, [Text])]
findTaggedUnions ts = concatMap findInStruct (Map.elems ts)
  where
    findInStruct (StructDescr (L _ _ sname) members) =
        dtrace ("Checking struct " ++ Text.unpack sname) $
        let unions = filter (isInterestingUnion . snd) members
        in dtrace ("Found unions: " ++ show (map (lexemeText . fst) unions)) $
           concatMap (findTag sname members) unions
    findInStruct _ = []

    isInterestingUnion (TypeRef UnionRef (L _ _ uname)) =
        case Map.lookup (Text.toLower uname) ts of
            Just desc -> needsTagging ts desc
            Nothing   -> False
    isInterestingUnion _ = False

    findTag sname members (L _ _ mname, TypeRef UnionRef (L _ _ uname)) =
        let (before, _) = break ((== mname) . lexemeText . fst) members
            tags = filter (isPotentialTag . snd) before
        in dtrace ("findTag: sname=" ++ Text.unpack sname ++ " mname=" ++ Text.unpack mname ++ " uname=" ++ Text.unpack uname ++ " tags=" ++ show (map (lexemeText . fst) tags)) $
           case tags of
            ((L _ _ tname, tagTy) : _) ->
                dtrace ("  found potential tag " ++ Text.unpack tname) $
                case getEnumName tagTy of
                    Just ename ->
                        case checkOrder ename uname of
                            Just (prefix, errs) -> [(sname, mname, tname, uname, ename, prefix, errs)]
                            Nothing             -> dtrace "  checkOrder failed" []
                    Nothing -> dtrace "  not an enum type" []
            _ -> dtrace "  no potential tags found before union" []
    findTag _ _ _ = []

    getEnumName (TypeRef EnumRef (L _ _ n)) = Just n
    getEnumName _                           = Nothing

    isPotentialTag (TypeRef EnumRef _) = True
    isPotentialTag _                   = False

    -- The words all constants start with, e.g. `TOX_EVENT_`. The last word of
    -- a constant is never part of it, so each constant keeps a name.
    commonPrefix names = case map (init . Text.splitOn "_") names of
        [] -> ""
        w:ws -> case foldl commonWords w ws of
            []     -> ""
            common -> Text.intercalate "_" common <> "_"
      where
        commonWords a b = map fst $ takeWhile (uncurry (==)) $ zip a b

    checkOrder ename uname =
        case (Map.lookup (Text.toLower ename) ts, Map.lookup (Text.toLower uname) ts) of
            (Just (EnumDescr _ enumMembers), Just (UnionDescr _ unionMembers)) ->
                let enumLexemes = mapMaybe getEnumLexeme enumMembers
                    getEnumLexeme (EnumMem l) = Just $ lexemeText l
                    getEnumLexeme _           = Nothing

                    prefix = commonPrefix enumLexemes

                    findMatch n = find (isCorrectTag prefix n) enumLexemes

                    unionMatches = map (\(l@(L _ _ n), _) -> (l, findMatch n)) unionMembers
                    matched = filter (isJust . snd) unionMatches

                    -- The enum is the tag if any member goes with one of its constants.
                    isLikelyTag = not (null matched)
                in if not isLikelyTag
                   then Nothing
                   else
                       let missingMatches = [ n | (L _ _ n, Nothing) <- unionMatches ]
                           errs0 = [ "union member `" <> n <> "` does not have a matching enum member in `" <> ename <> "`" | n <- missingMatches ]

                           voidPtrs = [ lexemeText n | m@(n, _) <- unionMembers, isVoidPtr m ]
                           errs1 = [ "union `" <> uname <> "` contains a void pointer: `" <> v <> "`" | v <- voidPtrs ]

                           matchedIndices = mapMaybe (\(l, m) -> (l,) <$> (m >>= (`elemIndex` enumLexemes))) unionMatches

                           isSorted [] = True
                           isSorted [_] = True
                           isSorted ((_, i1):rest@((_, i2):_)) = i1 <= i2 && isSorted rest

                           errs2 = if isSorted matchedIndices
                                   then []
                                   else let expected = map fst $ sortBy (comparing snd) matchedIndices
                                        in [ "order of members in union `" <> uname <> "` should be changed to `" <> Text.intercalate ", " (map lexemeText expected) <> "` to match enum `" <> ename <> "`" ]
                       in Just (prefix, errs0 ++ errs1 ++ errs2)
            _ -> Nothing


-- | Finds unions with pointers that are NOT used in a tagged way in any struct.
findUntaggedUnions :: TypeSystem -> [(Text, Lexeme Text)]
findUntaggedUnions ts = mapMaybe check (Map.elems ts)
  where
    check desc@(UnionDescr name@(L _ _ uname) _)
        | needsTagging ts desc && not (isUsedAsTagged uname) = Just (uname, name)
    check _ = Nothing

    isUsedAsTagged uname = uname `elem` map (\(_, _, _, u, _, _, _) -> u) (findTaggedUnions ts)



linter :: TypeSystem -> [(Text, Text, Text, Text, Text, Text, [Text])] -> [Text] -> AstActions (State LinterState) Text
linter ts tagged untagged = actions
  where
    -- Tagged union members, each with the struct field that holds its union.
    unionMembers =
        [ (um, lexemeText m)
        | (_, um, _, uname, _, _, _) <- tagged
        , Just (UnionDescr _ members) <- [lookupType uname ts]
        , (m, _) <- members
        ]

    -- The struct and tag of each tagged union.
    owners = [ (uname, (sname, tname)) | (sname, _, tname, uname, _, _, _) <- tagged ]

    -- A tagged union outside a struct has no tag, so nothing can check which
    -- member is set.
    checkDetached :: FilePath -> Node (C.Lexeme Text) -> State LinterState ()
    checkDetached file decl@(Fix (C.VarDecl ty _ _)) =
        forM_ (getTypeRefNameFromNode ty) $ \uname ->
            forM_ (lookup uname owners) $ \(sname, tname) ->
                warnDoc file decl $ "union" <+> backticks (pretty uname)
                    <+> "must only be used inside" <+> backticks (pretty sname)
                    <+> "next to its tag" <+> backticks (pretty tname)
    checkDetached _ _ = return ()

    withBoolCtx :: State LinterState a -> State LinterState a
    withBoolCtx act = act

    getTypeRefNameFromNode n =
        let tys = State.evalState (foldFixM collectTypes n) ts
        in case tys of
            (t:_) -> getTypeRefName t
            _     -> Nothing

    getVarDecl (Fix (C.VarDecl ty (L _ _ name) _)) = (name,) <$> getTypeRefNameFromNode ty
    getVarDecl _                                   = Nothing

    -- Whether a variable of this type points to const, so that a function given
    -- it can't change the tag of its target.
    isConstPtrNode ty = case State.evalState (foldFixM collectTypes ty) ts of
        (t:_) -> pointsToConst t
        _     -> False

    pointsToConst = \case
        Pointer t  -> isConst t
        Nonnull t  -> pointsToConst t
        Nullable t -> pointsToConst t
        Owner t    -> pointsToConst t
        Const t    -> pointsToConst t
        _          -> False

    isConst = \case
        Const _    -> True
        Nonnull t  -> isConst t
        Nullable t -> isConst t
        Owner t    -> isConst t
        _          -> False

    constPtrParams params = Set.fromList [ name | Fix (C.VarDecl ty (L _ _ name) _) <- params, isConstPtrNode ty ]

    getTypeOf vt (Fix node) = case node of
        C.VarExpr (L _ _ v) -> Map.lookup v vt
        C.MemberAccess e m -> do
            tName <- getTypeOf vt e
            lookupMemberType tName (lexemeText m)
        C.PointerAccess e m -> do
            tName <- getTypeOf vt e
            lookupMemberType tName (lexemeText m)
        C.ArrayAccess e _ -> getTypeOf vt e
        C.UnaryExpr C.UopDeref e -> getTypeOf vt e
        C.ParenExpr e -> getTypeOf vt e
        C.CastExpr ty _ -> getTypeRefNameFromNode ty
        _ -> Nothing

    lookupMemberType tName mName = memberType tName mName >>= getTypeRefName

    -- Whether the member is a pointer, so that its target isn't part of the
    -- object holding it.
    memberIsPointer tName mName = maybe True isPointer (memberType tName mName)

    memberType tName mName = case lookupType tName ts of
        Just (StructDescr _ members) -> findMember members
        Just (UnionDescr _ members)  -> findMember members
        _                            -> Nothing
      where
        findMember = fmap snd . find ((== mName) . lexemeText . fst)

    isPointer = \case
        Pointer _  -> True
        Nonnull t  -> isPointer t
        Nullable t -> isPointer t
        Owner t    -> isPointer t
        Const t    -> isPointer t
        _          -> False

    actions = astActions
        { doNode = \file node act ->
            case unFix node of
                C.Struct (L _ _ sname) _ -> do
                    let matches = filter (\(sn, _, _, _, _, _, _) -> sn == sname) tagged
                    forM_ matches $ \(_, _, _, _, _, _, errs) ->
                        forM_ errs $ \err -> warnDoc file node (pretty err)
                    when (null matches) act

                C.Union (L _ _ uname) _ | uname `elem` untagged -> do
                    warnDoc file node $ "union" <+> backticks (pretty uname) <+> "must be tagged in a struct"
                    act

                C.IfStmt cond trueBody maybeFalseBody -> do
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } cond
                    newGuards <- collectGuards' cond
                    oldGuards <- guards <$> get
                    modify $ \s -> s { guards = newGuards ++ oldGuards }
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } trueBody

                    if alwaysExits trueBody
                    then do
                        negGuards <- collectNegativeGuards' cond
                        modify $ \s -> s { guards = negGuards ++ oldGuards }
                    else do
                        modify $ \s -> s { guards = oldGuards }

                    case maybeFalseBody of
                        Just falseBody -> do
                            negGuards <- collectNegativeGuards' cond
                            modify $ \s -> s { guards = negGuards ++ oldGuards }
                            withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } falseBody
                            if alwaysExits falseBody
                            then do
                                -- If false branch exits, then true branch's guards must hold for the rest of the function.
                                -- This is already handled by adding newGuards before, but we need to keep them.
                                modify $ \s -> s { guards = newGuards ++ oldGuards }
                            else do
                                modify $ \s -> s { guards = oldGuards }
                        Nothing -> return ()

                C.WhileStmt cond body -> do
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } cond
                    newGuards <- collectGuards' cond
                    oldGuards <- guards <$> get
                    modify $ \s -> s { guards = newGuards ++ oldGuards }
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } body
                    modify $ \s -> s { guards = oldGuards }

                C.DoWhileStmt body cond -> do
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } body
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } cond

                C.ForStmt init_ cond incr body -> do
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } init_
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } cond
                    newGuards <- collectGuards' cond
                    oldGuards <- guards <$> get
                    modify $ \s -> s { guards = newGuards ++ oldGuards }
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } body
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } incr
                    modify $ \s -> s { guards = oldGuards }

                C.SwitchStmt expr body -> do
                    -- For a switch, we track the expression being switched on.
                    -- Individual 'case' labels will add the specific tag value.
                    let actions' = actionsForSwitch expr
                    withBoolCtx $ traverseAst actions' { doNode = \_ -> doNode actions' file } body

                C.TernaryExpr cond trueExpr falseExpr -> do
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } cond
                    newGuards <- collectGuards' cond
                    oldGuards <- guards <$> get
                    modify $ \s -> s { guards = newGuards ++ oldGuards }
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } trueExpr
                    negGuards <- collectNegativeGuards' cond
                    modify $ \s -> s { guards = negGuards ++ oldGuards }
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } falseExpr
                    modify $ \s -> s { guards = oldGuards }

                C.BinaryExpr lhs op rhs -> do
                    withBoolCtx $ do
                        case op of
                            C.BopAnd -> do
                                traverseAst actions { doNode = \_ -> doNode actions file } lhs
                                newGuards <- collectGuards' lhs
                                oldGuards <- guards <$> get
                                modify $ \s -> s { guards = newGuards ++ oldGuards }
                                traverseAst actions { doNode = \_ -> doNode actions file } rhs
                                modify $ \s -> s { guards = oldGuards }
                            _ -> do
                                traverseAst actions { doNode = \_ -> doNode actions file } lhs
                                traverseAst actions { doNode = \_ -> doNode actions file } rhs

                C.UnaryExpr C.UopNot e -> withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } e

                C.MemberAccess expr mname -> do
                    checkAccess False file expr mname
                    act

                C.PointerAccess expr mname -> do
                    checkAccess False file expr mname
                    act

                C.FunctionDefn _ proto body -> do
                    case unFix proto of
                        C.FunctionPrototype _ _ params -> do
                            mapM_ (checkDetached file) params
                            let newVars = Map.fromList $ mapMaybe getVarDecl params
                            st <- get
                            let oldVars = varTypes st
                            put st { guards = [], varTypes = newVars `Map.union` oldVars, constPtrs = constPtrParams params }
                            traverseAst actions { doNode = \_ -> doNode actions file } body
                            modify $ \s -> s { guards = guards st, varTypes = oldVars, constPtrs = constPtrs st }
                        _ -> act

                C.VarDecl ty (L _ _ name) _ -> do
                    checkDetached file node
                    case getTypeRefNameFromNode ty of
                        Just t -> modify $ \s -> s { varTypes = Map.insert name t (varTypes s) }
                        Nothing -> return ()
                    modify $ \s -> s { constPtrs = (if isConstPtrNode ty then Set.insert else Set.delete) name (constPtrs s) }
                    act

                C.AssignExpr lhs C.AopEq rhs -> do
                    withBoolCtx $ traverseAst actions { doNode = \_ -> doNode actions file } rhs
                    case unFix lhs of
                        C.MemberAccess expr mname -> do
                            checkAccess True file expr mname
                            traverseAst actions { doNode = \_ -> doNode actions file } expr
                        C.PointerAccess expr mname -> do
                            checkAccess True file expr mname
                            traverseAst actions { doNode = \_ -> doNode actions file } expr
                        _ -> traverseAst actions { doNode = \_ -> doNode actions file } lhs
                    forget [lhs]
                    case extractGuards' lhs of
                        [(structExpr, tname)] -> do
                            let cExpr = canonical structExpr
                            modify $ \s -> s { guards = filter (\(gExpr, gTname, _) -> gTname /= tname || canonical gExpr /= cExpr) (guards s) }
                            case extractConstants rhs of
                                [tagValue] -> modify $ \s -> s { guards = (structExpr, tname, [tagValue]) : guards s }
                                _          -> return ()
                        _ -> return ()

                C.Return{} -> withBoolCtx act
                C.FunctionCall _ args -> do
                    withBoolCtx act
                    st <- get
                    let (shared, others) = partition (isConstPtrVar (constPtrs st)) args
                    forget (map stripArg others)
                    forM_ (mapMaybe varName shared) $ \v ->
                        let kept (gExpr, _, _) = not (reaches v gExpr) || inPointee (varTypes st) v gExpr
                        in modify $ \s -> s { guards = filter kept (guards s) }

                _ -> act
        }

    actionsForSwitch switchedExpr = actions
        { doNode = \file node act ->
            case unFix node of
                C.Case val body -> do
                    case unFix val of
                        C.LiteralExpr ConstId tagValue -> do
                            let newGuards = [ (expr, tname, [lexemeText tagValue]) | (expr, tname) <- extractGuards' switchedExpr ]
                            oldGuards <- guards <$> get
                            modify $ \s -> s { guards = newGuards ++ oldGuards }
                            traverseAst actions { doNode = \_ -> doNode actions file } body
                            modify $ \s -> s { guards = oldGuards }
                        _ -> act
                _ -> doNode actions file node act
        }

    collectGuards' (Fix (C.BinaryExpr lhs BopEq rhs)) = do
        let l = extractGuardsFromBin lhs rhs
        let r = extractGuardsFromBin rhs lhs
        l_nested <- collectGuards' lhs
        r_nested <- collectGuards' rhs
        return (l ++ r ++ l_nested ++ r_nested)
    collectGuards' (Fix (C.ParenExpr e)) = collectGuards' e
    collectGuards' (Fix (C.BinaryExpr lhs BopAnd rhs)) = do
        l <- collectGuards' lhs
        r <- collectGuards' rhs
        return (l ++ r)
    collectGuards' (Fix (C.BinaryExpr lhs BopOr rhs)) = do
        l <- collectGuards' lhs
        r <- collectGuards' rhs
        let r_facts = [ ((canonical e, t), v) | (e, t, v) <- r ]
        return $ mapMaybe (\(e, t, v) -> (e, t,) . (v ++) <$> lookup (canonical e, t) r_facts) l
    collectGuards' _ = return []

    collectNegativeGuards' (Fix (C.BinaryExpr lhs BopNe rhs)) = do
        let l = extractGuardsFromBin lhs rhs
        let r = extractGuardsFromBin rhs lhs
        return (l ++ r)
    collectNegativeGuards' (Fix (C.ParenExpr e)) = collectNegativeGuards' e
    collectNegativeGuards' (Fix (C.BinaryExpr lhs BopAnd rhs)) = do
        -- For AND, we only know that it's NOT true if BOTH are false? No.
        -- If !(A && B), we don't know much.
        return []
    collectNegativeGuards' (Fix (C.BinaryExpr lhs BopOr rhs)) = do
        -- For OR, if !(A || B), then !A AND !B.
        l <- collectNegativeGuards' lhs
        r <- collectNegativeGuards' rhs
        return (l ++ r)
    collectNegativeGuards' _ = return []

    -- Forget known tags of these objects and of anything reached through them,
    -- as they were written or passed to a function.
    forget :: [Node (C.Lexeme Text)] -> State LinterState ()
    forget objs =
        let changed = map canonical objs
        in modify $ \s -> s { guards = filter (\(gExpr, _, _) -> not (any (`elem` changed) (paths gExpr))) (guards s) }

    -- An object and everything it is reached through, e.g. `st->a[i]`,
    -- `st->a`, `st` and `i`.
    paths e = canonical e : case unFix e of
        C.MemberAccess inner _       -> paths inner
        C.PointerAccess inner _      -> paths inner
        C.ArrayAccess inner idx      -> paths inner ++ paths idx
        C.UnaryExpr C.UopDeref inner -> paths inner
        C.ParenExpr inner            -> paths inner
        _                            -> []

    -- A function given a pointer to const can still change what's behind
    -- another pointer stored in the object it points to.
    reaches v = any ((== Just v) . varName) . paths

    -- Whether the tag of `gExpr` lies in the object `v` points to: `v->tag` or
    -- `v->a.b.tag`, but not `v->a->tag`.
    inPointee vt v gExpr = case unFix gExpr of
        C.VarExpr (L _ _ w) -> w == v
        C.ParenExpr e       -> inPointee vt v e
        _                   -> within gExpr && not (pointerMember gExpr)
      where
        within e = case unFix e of
            C.PointerAccess inner _ -> varName inner == Just v
            C.MemberAccess inner _  -> within inner
            C.ParenExpr inner       -> within inner
            _                       -> False
        pointerMember e = case unFix e of
            C.PointerAccess inner m -> container inner m
            C.MemberAccess inner m  -> container inner m
            C.ParenExpr inner       -> pointerMember inner
            _                       -> True
        container inner m = maybe True (`memberIsPointer` lexemeText m) (getTypeOf vt inner)

    varName (Fix (C.VarExpr (L _ _ v))) = Just v
    varName (Fix (C.ParenExpr e))       = varName e
    varName _                           = Nothing

    isConstPtrVar consts = maybe False (`Set.member` consts) . varName

    stripArg (Fix (C.UnaryExpr C.UopAddress e)) = stripArg e
    stripArg (Fix (C.ParenExpr e))              = stripArg e
    stripArg (Fix (C.CastExpr _ e))             = stripArg e
    stripArg e                                  = e

    alwaysExits (Fix (C.Return _))            = True
    alwaysExits (Fix (C.Break))               = True
    alwaysExits (Fix (C.Continue))            = True
    alwaysExits (Fix (C.CompoundStmt stmts))  = any alwaysExits stmts
    alwaysExits (Fix (C.IfStmt _ t (Just f))) = alwaysExits t && alwaysExits f
    alwaysExits _                             = False

    extractGuardsFromBin lhs rhs =
        [ (expr, tname, [tagValue]) | (expr, tname) <- extractGuards' lhs, tagValue <- extractConstants rhs ]

    extractConstants (Fix (C.LiteralExpr ConstId val)) = [lexemeText val]
    extractConstants (Fix (C.ParenExpr e))             = extractConstants e
    extractConstants _                                 = []

    extractGuards' (Fix (C.MemberAccess expr tname))  = [(expr, lexemeText tname)]
    extractGuards' (Fix (C.PointerAccess expr tname)) = [(expr, lexemeText tname)]
    extractGuards' (Fix (C.ParenExpr e))              = extractGuards' e
    extractGuards' _                                  = []

    checkAccess isWrite file expr mname = do
        let mText = lexemeText mname
        forM_ (extractUnionMember expr) $ \(structExpr, uName) -> do
            st <- get
            case getTypeOf (varTypes st) structExpr >>= \tn -> tn <$ lookupType tn ts of
                Just tn ->
                    forM_ [ (tname, prefix) | (sn, um, tname, _, _, prefix, _) <- tagged, sn == tn, um == uName ] $ \(tname, prefix) ->
                        case findCheckedTags structExpr tname (guards st) of
                            [] -> unless isWrite $
                                warnDoc file mname $ "access to union member" <+> backticks (pretty mText) <+> "is not guarded by a check on" <+> backticks (pretty tname)
                            checkedTags ->
                                when (any (not . all (isCorrectTag prefix mText)) checkedTags) $
                                    warnDoc file mname $ "access to union member" <+> backticks (pretty mText) <+> "is not guarded by a check on" <+> backticks (pretty (prefix <> Text.toUpper mText))
                Nothing ->
                    when (not isWrite && (uName, mText) `elem` unionMembers) $
                        warnDoc file mname $ "access to union member" <+> backticks (pretty mText) <+> "can't be checked: the type of the object holding" <+> backticks (pretty uName) <+> "is unknown"

    extractUnionMember (Fix (C.MemberAccess expr uName))  = Just (expr, lexemeText uName)
    extractUnionMember (Fix (C.PointerAccess expr uName)) = Just (expr, lexemeText uName)
    extractUnionMember _                                  = Nothing

    findCheckedTags structExpr tname gs =
        let cExpr = canonical structExpr
        in dtrace ("findCheckedTags: structExpr=" ++ show cExpr ++ " tname=" ++ Text.unpack tname) $
           map (\(_, _, vals) -> vals) $ filter (\(gExpr, gTname, _) -> gTname == tname && canonical gExpr == cExpr) gs

    canonical :: Node (C.Lexeme Text) -> Node (C.Lexeme Text)
    canonical (Fix (C.ParenExpr e)) = canonical e
    canonical (Fix (C.VarExpr (L _ _ v))) = Fix (C.VarExpr (L (C.AlexPn 0 0 0) C.IdVar v))
    canonical (Fix (C.MemberAccess e (L _ _ m))) = Fix (C.MemberAccess (canonical e) (L (C.AlexPn 0 0 0) C.IdVar m))
    canonical (Fix (C.PointerAccess e (L _ _ m))) = Fix (C.PointerAccess (canonical e) (L (C.AlexPn 0 0 0) C.IdVar m))
    canonical (Fix n) = Fix (fmap canonical n)



analyse :: [(FilePath, [Node (C.Lexeme Text)])] -> [Diagnostic CimplePos]
analyse sources =
    let ts = collect sources
        tagged = findTaggedUnions ts
        untaggedNames = map fst $ findUntaggedUnions ts

        linterM = forM_ sources $ \tu -> traverseAst (linter ts tagged untaggedNames) (Common.skip ["third_party/cmp/cmp.h"] tu)

        finalState = execState linterM (LinterState [] [] Map.empty Set.empty)
    in reverse (warnings finalState)

descr :: ([(FilePath, [Node (C.Lexeme Text)])] -> [Diagnostic CimplePos], (Text, Text))
descr = (analyse, ("tagged-union", Text.unlines
    [ "Checks that a union with members of different types is tagged: it lives in"
    , "a struct next to an enum field that says which member is set. Each member"
    , "goes with the enum constant that is its name in upper case after the enum's"
    , "common prefix, e.g. `friend_message` with `TOX_EVENT_FRIEND_MESSAGE`."
    , ""
    , "A member can only be read where the tag is known to be its constant, from a"
    , "`switch` or `if` on the tag or an assignment to it. Writing a member is fine,"
    , "unless the tag is known to be another constant. The union can't be used away"
    , "from its struct, since nothing there would say which member is set."
    , ""
    , "**Reason:** reading a member other than the one that was written takes its"
    , "bytes as another type, e.g. a number as a pointer."
    ]))

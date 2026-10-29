{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
{-# LANGUAGE TupleSections     #-}
-- | Finds pointers to elements of a struct's dynamic array field that are
-- dereferenced after a call that may reallocate or free that array.
module Tokstyle.Linter.StaleElement (descr) where

import           Control.Monad.State.Strict         (State)
import qualified Control.Monad.State.Strict         as State
import           Data.Fix                           (Fix (..))
import           Data.Map.Strict                    (Map)
import qualified Data.Map.Strict                    as Map
import           Data.Maybe                         (listToMaybe, mapMaybe)
import           Data.Set                           (Set)
import qualified Data.Set                           as Set
import           Data.Text                          (Text)
import qualified Data.Text                          as Text
import           Language.Cimple                    (AssignOp (..),
                                                     BinaryOp (..), Lexeme (..),
                                                     NodeF (..), UnaryOp (..))
import qualified Language.Cimple                    as C
import           Language.Cimple.Diagnostics        (CimplePos, Diagnostic (..),
                                                     DiagnosticLevel (..),
                                                     DiagnosticSpan (..),
                                                     HasDiagnosticInfo (..),
                                                     warnRich)
import           Prettyprinter                      (pretty, (<+>))
import           Tokstyle.Analysis.Dataflow         (Dataflow (..), solve)
import           Tokstyle.Cimple.Analysis.CFG       (EdgeType (..), Node (..),
                                                     NodeKind (..), getFuncName)
import           Tokstyle.Cimple.Analysis.Functions (Function (..), bare,
                                                     bottomUp, calleeLexeme,
                                                     callees, definitions,
                                                     exprParamIndex, freers,
                                                     isAlwaysFalse,
                                                     isAlwaysTrue,
                                                     nodeFirstLexeme,
                                                     reallocators, universe)
import           Tokstyle.Cimple.Analysis.Types     (Structs, structName,
                                                     structs, typeIn)
import           Tokstyle.Common                    (backticks)


-- | A struct name and one of its array/pointer fields: e.g. ("GC_Chat", "peers").
type ArrayField = (Text, Text)

-- | True if a declared type is a pointer to mutable (non-const) data.
isMutablePointerType :: C.Node (Lexeme Text) -> Bool
isMutablePointerType ty = case bare ty of
    Fix (TyConst inner)    -> isMutablePointerType inner
    Fix (TyOwner inner)    -> isMutablePointerType inner
    Fix (TyNonnull inner)  -> isMutablePointerType inner
    Fix (TyNullable inner) -> isMutablePointerType inner
    Fix (TyPointer inner)  -> not (isConstPointee inner)
    _                      -> False
  where
    isConstPointee t = case bare t of
        Fix TyConst {}         -> True
        Fix (TyOwner inner)    -> isConstPointee inner
        Fix (TyNonnull inner)  -> isConstPointee inner
        Fix (TyNullable inner) -> isConstPointee inner
        _                      -> False

isMutablePointerField :: Structs -> ArrayField -> Bool
isMutablePointerField types (s, f) =
    maybe False isMutablePointerType (Map.lookup s types >>= Map.lookup f)

-- | Recognize a direct array-element address expression: `&base->field[idx]`,
-- `&base->field[idx].sub`, `base->ptr_field + idx`, or `base->ptr_field`,
-- returning @(baseExpr, (StructName, FieldName))@.
elemAddrOf :: Structs -> Function -> C.Node (Lexeme Text)
           -> Maybe (C.Node (Lexeme Text), ArrayField)
elemAddrOf types fn expr = case bare expr of
    Fix (UnaryExpr UopAddress inner) -> stripMember inner
    Fix (BinaryExpr base BopPlus _) -> do
        res@(_, af) <- fieldOf base
        if isMutablePointerField types af then Just res else Nothing
    other -> do
        res@(_, af) <- fieldOf other
        if isMutablePointerField types af then Just res else Nothing
  where
    stripMember e = case bare e of
        Fix (MemberAccess inner _) -> stripMember inner
        Fix (ArrayAccess arr _)    -> fieldOf arr
        _                          -> Nothing

    fieldOf e = case bare e of
        Fix (PointerAccess base (L _ _ f)) -> do
            s <- typeIn types fn base >>= structName
            pure (base, (s, f))
        Fix (MemberAccess base (L _ _ f)) -> do
            s <- typeIn types fn base >>= structName
            pure (base, (s, f))
        _ -> Nothing

-- | Functions that return a pointer to an element of a parameter's array field.
-- Maps function name -> (paramIndex, ArrayField).
type ElemGetters = Map Text (Int, ArrayField)

inferGetters :: Structs -> [Function] -> ElemGetters
inferGetters types fns =
    bottomUp callees addGetter (\s f -> Map.lookup (fnName f) s) fns Map.empty
  where
    addGetter acc fn =
        let locals = localBorrows acc fn
        in case mapMaybe (retElem acc locals fn) [ e | Fix (Return (Just e)) <- fnNodes fn ] of
            g : _ -> Map.insert (fnName fn) g acc
            []    -> acc

    localBorrows acc fn = Map.fromList $ mapMaybe (binding acc fn) (fnNodes fn)
      where
        binding a f = \case
            Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) (Just rhs)) ->
                (v,) <$> exprElem a f rhs
            Fix (AssignExpr (Fix (VarExpr (L _ _ v))) C.AopEq rhs) ->
                (v,) <$> exprElem a f rhs
            _ -> Nothing

    retElem acc locals fn e = case exprElem acc fn e of
        Just g -> Just g
        Nothing -> case bare e of
            Fix (VarExpr (L _ _ v)) -> Map.lookup v locals
            _                       -> Nothing

    exprElem acc fn e = case elemAddrOf types fn e of
        Just (base, af) -> (, af) <$> exprParamIndex fn base
        Nothing -> case bare e of
            Fix (FunctionCall callee args)
                | Just name <- getFuncName callee
                , Just (idx, af) <- Map.lookup name acc
                , Just arg <- listToMaybe (drop idx args)
                -> (, af) <$> exprParamIndex fn arg
            _ -> Nothing

-- | Functions taking a pointer-to-pointer parameter (`T **arr`) that they
-- reallocate or free via `*arr` (e.g. `realloc_items(&v->items, n)`).
type PtrMutators = Map Text (Set Int)

-- | Functions that may reallocate or free `(paramIndex, ArrayField)`.
type Mutators = Map Text (Set (Int, ArrayField))

-- | All known leaf reallocators and freers mapped to the pointer arg index.
leafInvalidators :: Map Text Int
leafInvalidators = Map.union reallocators freers

inferPtrMutators :: [Function] -> PtrMutators
inferPtrMutators fns =
    bottomUp callees addPtrMut (\s f -> Map.lookup (fnName f) s) fns Map.empty
  where
    addPtrMut acc fn =
        let direct = Set.fromList
                [ pIdx
                | Fix (FunctionCall callee args) <- fnNodes fn
                , Just name <- [getFuncName callee]
                , Just idx <- [Map.lookup name leafInvalidators]
                , Just arg <- [listToMaybe (drop idx args)]
                , Fix (UnaryExpr UopDeref inner) <- [bare arg]
                , Just pIdx <- [exprParamIndex fn inner]
                ]
            trans = Set.fromList
                [ pIdx
                | Fix (FunctionCall callee args) <- fnNodes fn
                , Just name <- [getFuncName callee]
                , Just idxs <- [Map.lookup name acc]
                , idx <- Set.toList idxs
                , Just arg <- [listToMaybe (drop idx args)]
                , Just pIdx <- [exprParamIndex fn arg]
                ]
            allP = Set.union direct trans
        in if Set.null allP then acc else Map.insert (fnName fn) allP acc

inferMutators :: Structs -> PtrMutators -> [Function] -> Mutators
inferMutators types ptrMuts fns =
    bottomUp callees addMut (\s f -> Map.lookup (fnName f) s) fns Map.empty
  where
    addMut acc fn =
        let direct = Set.fromList $ concatMap (directInvalidates fn) (fnNodes fn)
            trans  = Set.fromList $ concatMap (transInvalidates acc fn) (fnNodes fn)
            allM   = Set.union direct trans
        in if Set.null allM then acc else Map.insert (fnName fn) allM acc

    directInvalidates fn = \case
        Fix (FunctionCall callee args)
            | Just name <- getFuncName callee ->
                let idxs = maybe [] pure (Map.lookup name leafInvalidators)
                           ++ maybe [] Set.toList (Map.lookup name ptrMuts)
                in mapMaybe (\i -> listToMaybe (drop i args) >>= argFieldOf fn) idxs
        _ -> []

    argFieldOf fn arg = case bare arg of
        Fix (UnaryExpr UopAddress inner) -> argFieldOf fn inner
        Fix (PointerAccess base (L _ _ f)) -> do
            pIdx <- exprParamIndex fn base
            s <- typeIn types fn base >>= structName
            pure (pIdx, (s, f))
        Fix (MemberAccess base (L _ _ f)) -> do
            pIdx <- exprParamIndex fn base
            s <- typeIn types fn base >>= structName
            pure (pIdx, (s, f))
        _ -> Nothing

    transInvalidates acc fn = \case
        Fix (FunctionCall callee args)
            | Just name <- getFuncName callee
            , Just ms <- Map.lookup name acc ->
                [ (pIdx, af)
                | (argIdx, af) <- Set.toList ms
                , Just arg <- [listToMaybe (drop argIdx args)]
                , Just pIdx <- [exprParamIndex fn arg]
                ]
        _ -> []

data Borrow = Borrow
    { brOwner :: Text
    , brField :: ArrayField
    , brLex   :: Lexeme Text
    } deriving (Eq, Ord, Show)

data Stale = Stale
    { stBorrow  :: Borrow
    , stMutator :: Text
    , stMutLex  :: Lexeme Text
    } deriving (Eq, Ord, Show)

data PtrState = PtrState
    { psLive  :: Map Text Borrow
    , psStale :: Map Text Stale
    } deriving (Eq, Show)

emptyPtrState :: PtrState
emptyPtrState = PtrState Map.empty Map.empty

mergePtrState :: PtrState -> PtrState -> PtrState
mergePtrState (PtrState l1 s1) (PtrState l2 s2) =
    PtrState (Map.union l1 l2) (Map.union s1 s2)

borrowAssign :: Structs -> ElemGetters -> Function -> C.Node (Lexeme Text)
             -> Maybe (Text, Borrow)
borrowAssign types getters fn = \case
    Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) (Just rhs)) -> (v,) <$> borrowRhs rhs
    Fix (ExprStmt (Fix (AssignExpr (Fix (VarExpr (L _ _ v))) _ rhs))) -> (v,) <$> borrowRhs rhs
    Fix (AssignExpr (Fix (VarExpr (L _ _ v))) _ rhs) -> (v,) <$> borrowRhs rhs
    _ -> Nothing
  where
    borrowRhs rhs = case elemAddrOf types fn rhs of
        Just (base, af) -> do
            owner <- varNameOf base
            pure (Borrow owner af (nodeFirstLexeme rhs))
        Nothing -> case bare rhs of
            Fix (FunctionCall callee args)
                | Just name <- getFuncName callee
                , Just (idx, af) <- Map.lookup name getters
                , Just arg <- listToMaybe (drop idx args)
                , Just owner <- varNameOf arg
                -> Just (Borrow owner af (calleeLexeme callee))
            _ -> Nothing

varNameOf :: C.Node (Lexeme Text) -> Maybe Text
varNameOf e = case bare e of
    Fix (UnaryExpr UopAddress inner) -> varNameOf inner
    Fix (VarExpr (L _ _ v))          -> Just v
    _                                -> Nothing

-- | Variables overwritten by a statement (excluding `p += k` / `p -= k` which
-- keep the pointer pointing into the same underlying allocation).
reboundVars :: C.Node (Lexeme Text) -> Set Text
reboundVars stmt = Set.fromList $
    [ v | Fix (AssignExpr (Fix (VarExpr (L _ _ v))) op _) <- universe stmt
        , op `notElem` [AopPlus, AopMinus] ]
    ++ [ v | Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) _) <- universe stmt ]

mutatingCallsIn :: Structs -> PtrMutators -> Mutators -> Function -> C.Node (Lexeme Text)
                -> [(Text, ArrayField, Text, Lexeme Text)]
mutatingCallsIn types ptrMuts muts fn stmt = directMuts ++ transMuts
  where
    directMuts =
        [ (owner, af, name, calleeLexeme callee)
        | Fix (FunctionCall callee args) <- universe stmt
        , Just name <- [getFuncName callee]
        , idx <- maybe [] pure (Map.lookup name leafInvalidators)
                 ++ maybe [] Set.toList (Map.lookup name ptrMuts)
        , Just arg <- [listToMaybe (drop idx args)]
        , Just (owner, af) <- [directFieldArg arg]
        ]

    directFieldArg arg = case bare arg of
        Fix (UnaryExpr UopAddress inner) -> directFieldArg inner
        Fix (PointerAccess base (L _ _ f)) -> do
            owner <- varNameOf base
            s <- typeIn types fn base >>= structName
            pure (owner, (s, f))
        Fix (MemberAccess base (L _ _ f)) -> do
            owner <- varNameOf base
            s <- typeIn types fn base >>= structName
            pure (owner, (s, f))
        _ -> Nothing

    transMuts =
        [ (owner, af, name, calleeLexeme callee)
        | Fix (FunctionCall callee args) <- universe stmt
        , Just name <- [getFuncName callee]
        , Just ms <- [Map.lookup name muts]
        , (argIdx, af) <- Set.toList ms
        , Just arg <- [listToMaybe (drop argIdx args)]
        , Just owner <- [varNameOf arg]
        ]

checkFunction :: Structs -> PtrMutators -> ElemGetters -> Mutators -> Function -> State [Diagnostic CimplePos] ()
checkFunction types ptrMuts getters muts fn = mapM_ emitStale (Set.toList findings)
  where
    (entry, cfg) = fnCFG fn

    derivedFrom :: Map Text a -> C.Node (Lexeme Text) -> Maybe a
    derivedFrom m rhs = case bare rhs of
        Fix (UnaryExpr UopAddress (Fix (PointerAccess (Fix (VarExpr (L _ _ p))) _))) ->
            Map.lookup p m
        Fix (UnaryExpr UopAddress (Fix (ArrayAccess base _))) ->
            derivedFrom m base
        Fix (VarExpr (L _ _ p)) ->
            Map.lookup p m
        Fix (BinaryExpr base op _) | op `elem` [BopPlus, BopMinus] ->
            derivedFrom m base
        _ -> Nothing

    transferStmt stmt st0 =
        let ov = reboundVars stmt
            st1 = PtrState (Map.withoutKeys (psLive st0) ov) (Map.withoutKeys (psStale st0) ov)
            mutsInStmt = mutatingCallsIn types ptrMuts muts fn stmt
            st2 = foldl applyMut st1 mutsInStmt
            st2' = st2 { psLive = Map.filter (\br -> brOwner br `Set.notMember` ov) (psLive st2) }
            isInvalidated br = any (\(owner, af, _, _) -> brOwner br == owner && brField br == af) mutsInStmt
            propagateDerived v rhs stCur
                | Just br <- derivedFrom (psLive st0) rhs, not (isInvalidated br) =
                    stCur { psLive = Map.insert v br (psLive stCur), psStale = Map.delete v (psStale stCur) }
                | Just sl <- derivedFrom (psStale st0) rhs =
                    stCur { psStale = Map.insert v sl (psStale stCur), psLive = Map.delete v (psLive stCur) }
                | otherwise = stCur
        in case borrowAssign types getters fn stmt of
            Just (v, br) -> st2' { psLive = Map.insert v br (psLive st2')
                                 , psStale = Map.delete v (psStale st2') }
            Nothing -> case stmt of
                Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) (Just rhs)) -> propagateDerived v rhs st2'
                Fix (ExprStmt (Fix (AssignExpr (Fix (VarExpr (L _ _ v))) _ rhs))) -> propagateDerived v rhs st2'
                Fix (AssignExpr (Fix (VarExpr (L _ _ v))) _ rhs) -> propagateDerived v rhs st2'
                _ -> st2'

    applyMut st (owner, af, mutName, mutLx) =
        let (invalidated, kept) = Map.partition (\br -> brOwner br == owner && brField br == af) (psLive st)
            newlyStale = Map.map (\br -> Stale br mutName mutLx) invalidated
        in PtrState kept (Map.union newlyStale (psStale st))

    problem = Dataflow
        { transfer = \case
            Node _ (StmtNode stmt)   -> transferStmt stmt
            Node _ (BranchNode cond) -> \st -> foldl applyMut st (mutatingCallsIn types ptrMuts muts fn cond)
            _                        -> id
        , edgeTransfer = \node edge st -> case node of
            Node _ (BranchNode cond)
                | (isAlwaysFalse cond && edge == TrueBranch)
                  || (isAlwaysTrue cond && edge == FalseBranch) -> emptyPtrState
            _ -> st
        , merge = mergePtrState
        , initial = emptyPtrState
        }

    states = solve entry cfg problem

    staleUsesIn :: PtrState -> C.Node (Lexeme Text) -> (PtrState, [(Text, Lexeme Text, Stale)])
    staleUsesIn = go
      where
        lookupStale st v lx = maybe [] (\sl -> [(v, lx, sl)]) (Map.lookup v (psStale st))
        ptrBaseVar e = case bare e of
            Fix (VarExpr lx@(L _ _ v)) -> Just (v, lx)
            Fix (BinaryExpr base op _) | op `elem` [BopPlus, BopMinus] -> ptrBaseVar base
            _ -> Nothing

        go st = \case
            Fix SizeofExpr {} -> (st, [])
            Fix SizeofType {} -> (st, [])
            Fix (BinaryExpr l op r) | op `elem` [BopAnd, BopOr] ->
                let (st1, u1) = go st l
                    (st2, u2) = go st1 r
                in (mergePtrState st1 st2, u1 ++ u2)
            Fix (TernaryExpr c t f) ->
                let (stC, uC) = go st c
                    (stT, uT) = go stC t
                    (stF, uF) = go stC f
                in (mergePtrState stT stF, uC ++ uT ++ uF)
            Fix (Return (Just e)) ->
                let (st1, u1) = go st e
                    retUses = maybe [] (uncurry (lookupStale st1)) (ptrBaseVar e)
                in (st1, u1 ++ retUses)
            Fix (AssignExpr lhs _ rhs) ->
                let (st1, u1) = go st rhs
                    (st2, u2) = go st1 lhs
                in (st2, u1 ++ u2)
            Fix (PointerAccess (Fix (VarExpr lx@(L _ _ v))) _) -> (st, lookupStale st v lx)
            Fix (UnaryExpr UopDeref (Fix (VarExpr lx@(L _ _ v)))) -> (st, lookupStale st v lx)
            Fix (ArrayAccess (Fix (VarExpr lx@(L _ _ v))) idx) ->
                let (st1, u1) = go st idx in (st1, lookupStale st v lx ++ u1)
            node@(Fix (FunctionCall callee args)) ->
                let (st1, uArgs) = foldl step (st, []) args
                    argUses = concat [ lookupStale st1 v lx | Just (v, lx) <- map ptrBaseVar args ]
                    (st2, uCallee) = go st1 callee
                    st3 = foldl applyMut st2 (mutatingCallsIn types ptrMuts muts fn node)
                in (st3, uArgs ++ argUses ++ uCallee)
            Fix n -> foldl step (st, []) (foldr (:) [] n)

        step (st, acc) child =
            let (st', u) = go st child in (st', acc ++ u)

    findings = Set.fromList
        [ finding
        | (node, st) <- Map.toList states
        , not (Map.null (psStale st)) || not (Map.null (psLive st))
        , expr <- case node of
            Node _ (StmtNode s)   -> [s]
            Node _ (BranchNode c) -> [c]
            _                     -> []
        , finding <- snd (staleUsesIn st expr)
        ]

    emitStale (v, useLx, Stale (Borrow _ (sName, fName) brLx) mutName mutLx) = do
        let file = fnFile fn
            (uPos, uLen) = getDiagnosticInfo file useLx
            (bPos, bLen) = getDiagnosticInfo file brLx
            (mPos, mLen) = getDiagnosticInfo file mutLx
            fieldDoc = backticks (pretty sName <> "." <> pretty fName)
            msg = "pointer" <+> backticks (pretty v) <+> "into" <+> fieldDoc
                  <+> "may be invalidated by" <+> backticks (pretty mutName)
            spans =
                [ DiagnosticSpan bPos bLen ["borrowed from" <+> fieldDoc <+> "here"]
                , DiagnosticSpan mPos mLen [backticks (pretty mutName) <+> "may reallocate or free" <+> fieldDoc]
                , DiagnosticSpan uPos uLen ["used here after possible reallocation"]
                ]
        warnRich $ Diagnostic uPos uLen ErrorLevel msg Nothing spans []

analyse :: [(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos]
analyse tus = reverse $ State.execState (mapM_ (checkFunction types ptrMuts getters muts) fns) []
  where
    fns     = definitions tus
    types   = structs tus
    getters = inferGetters types fns
    ptrMuts = inferPtrMutators fns
    muts    = inferMutators types ptrMuts fns

descr :: ([(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos], (Text, Text))
descr = (analyse, ("stale-element", Text.unlines
    [ "Checks that pointers to elements of a struct's dynamic array field are not"
    , "used after a call that may reallocate or free that array."
    , ""
    , "**Reason:** reallocating a dynamic array moves its buffer in memory, leaving"
    , "previously obtained element pointers dangling (use-after-free)."
    ]))

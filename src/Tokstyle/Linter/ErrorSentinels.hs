{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
{-# LANGUAGE TupleSections     #-}
-- | Finds functions returning multiple distinct negative error sentinels
-- (e.g. -1 and -2) where a caller handles one sentinel specifically (e.g.
-- `ret == -1`) and lets another negative sentinel fall through unhandled.
module Tokstyle.Linter.ErrorSentinels (descr) where

import           Control.Monad.State.Strict         (State)
import qualified Control.Monad.State.Strict         as State
import           Data.Fix                           (Fix (..))
import qualified Data.List                          as List
import           Data.Map.Strict                    (Map)
import qualified Data.Map.Strict                    as Map
import           Data.Set                           (Set)
import qualified Data.Set                           as Set
import           Data.Text                          (Text)
import qualified Data.Text                          as Text
import           Language.Cimple                    (BinaryOp (..), Lexeme (..),
                                                     NodeF (..), UnaryOp (..))
import qualified Language.Cimple                    as C
import           Language.Cimple.Diagnostics        (CimplePos, Diagnostic (..),
                                                     DiagnosticLevel (..),
                                                     DiagnosticSpan (..),
                                                     HasDiagnosticInfo (..),
                                                     warnRich)
import           Prettyprinter                      (Doc, pretty, (<+>))
import           Tokstyle.Analysis.Dataflow         (Dataflow (..), solve)
import           Tokstyle.Cimple.Analysis.CFG       (CFG, EdgeType (..),
                                                     Node (..), NodeKind (..),
                                                     getFuncName)
import           Tokstyle.Cimple.Analysis.Functions (Function (..), bare,
                                                     bottomUp, calleeLexeme,
                                                     callees, definitions,
                                                     flipEdge, intLit,
                                                     isAlwaysFalse,
                                                     isAlwaysTrue, swapCmp,
                                                     universe, writtenVars)
import           Tokstyle.Common                    (backticks)


-- | Summary of a function's return values.
data ReturnSummary = ReturnSummary
    { rsNegs :: Map Integer (FilePath, Lexeme Text)
    -- ^ Distinct negative integer literals returned, with the site returning each.
    , rsZero :: Bool
    -- ^ Whether 0 can be returned.
    , rsPos  :: Bool
    -- ^ Whether a positive/value expression can be returned.
    } deriving (Eq, Show)

emptyRet :: ReturnSummary
emptyRet = ReturnSummary Map.empty False False

instance Semigroup ReturnSummary where
    ReturnSummary n1 z1 p1 <> ReturnSummary n2 z2 p2 =
        ReturnSummary (Map.union n1 n2) (z1 || z2) (p1 || p2)

instance Monoid ReturnSummary where
    mempty = emptyRet

-- | A function has multiple distinct negative error sentinels plus a non-error
-- outcome (0 or positive).
isMultiSentinel :: ReturnSummary -> Bool
isMultiSentinel s = Map.size (rsNegs s) >= 2 && (rsZero s || rsPos s)

-- | First literal (or variable) lexeme of an expression, for diagnostic spans.
exprLexeme :: C.Node (Lexeme Text) -> Lexeme Text
exprLexeme node = case [ l | Fix (LiteralExpr _ l) <- universe node ]
                    ++ [ l | Fix (VarExpr l) <- universe node ] of
    l : _ -> l
    []    -> L (C.AlexPn 0 0 0) C.IdVar ""

-- | Evaluate a relational operator on integers.
evalCmp :: BinaryOp -> Integer -> Integer -> Bool
evalCmp BopEq k x = x == k
evalCmp BopNe k x = x /= k
evalCmp BopLt k x = x < k
evalCmp BopLe k x = x <= k
evalCmp BopGt k x = x > k
evalCmp BopGe k x = x >= k
evalCmp _     _ _ = True

-- | Logical negation of a relational operator.
negCmp :: BinaryOp -> BinaryOp
negCmp BopEq = BopNe
negCmp BopNe = BopEq
negCmp BopLt = BopGe
negCmp BopGe = BopLt
negCmp BopLe = BopGt
negCmp BopGt = BopLe
negCmp op    = op

-- | True if there exists at least one integer `x >= 1` satisfying `x op k`
-- on the given branch edge.
hasPosSatisfying :: BinaryOp -> Integer -> EdgeType -> Bool
hasPosSatisfying op k edge = case effOp of
    BopEq -> k >= 1
    BopLt -> k > 1
    BopLe -> k >= 1
    _     -> True
  where
    effOp = if edge == FalseBranch then negCmp op else op

-- | Shared expression-level branch refiner used by both callee summarisation
-- and caller sentinel checking.
data BranchRefiner s = BranchRefiner
    { brMerge  :: s -> s -> s
    , brCmp    :: Text -> BinaryOp -> Integer -> EdgeType -> C.Node (Lexeme Text) -> s -> s
    , brNonNeg :: Text -> BinaryOp -> EdgeType -> s -> s
    , brCase   :: Text -> Integer -> s -> s
    , brDef    :: Text -> Set Integer -> C.Node (Lexeme Text) -> s -> s
    }

mergeMaybe :: (s -> s -> s) -> Maybe s -> Maybe s -> Maybe s
mergeMaybe _ Nothing  b        = b
mergeMaybe _ a        Nothing  = a
mergeMaybe f (Just a) (Just b) = Just (f a b)

refineExpr :: BranchRefiner s -> C.Node (Lexeme Text) -> EdgeType -> s -> Maybe s
refineExpr r cond edge st
    | isAlwaysFalse cond && edge == TrueBranch = Nothing
    | isAlwaysTrue cond && edge == FalseBranch = Nothing
    | otherwise = case (bare cond, edge) of
        (Fix (UnaryExpr UopNot e), _) ->
            refineExpr r e (flipEdge edge) st
        (Fix (VarExpr (L _ _ v)), e) | e `elem` [TrueBranch, FalseBranch] ->
            Just (brCmp r v BopNe 0 e cond st)
        (Fix (BinaryExpr a BopAnd b), TrueBranch) ->
            refineExpr r a TrueBranch st >>= refineExpr r b TrueBranch
        (Fix (BinaryExpr a BopAnd b), FalseBranch) ->
            mergeMaybe (brMerge r) (refineExpr r a FalseBranch st) (refineExpr r b FalseBranch st)
        (Fix (BinaryExpr a BopOr b), FalseBranch) ->
            refineExpr r a FalseBranch st >>= refineExpr r b FalseBranch
        (Fix (BinaryExpr a BopOr b), TrueBranch) ->
            mergeMaybe (brMerge r) (refineExpr r a TrueBranch st) (refineExpr r b TrueBranch st)
        (Fix (BinaryExpr a op b), _)
            | Just (v, k) <- varIntPair a b         -> Just (brCmp r v op k edge cond st)
            | Just (v, k) <- varIntPair b a         -> Just (brCmp r v (swapCmp op) k edge cond st)
            | Just v <- varName a, isLikelyNonNeg b -> Just (brNonNeg r v op edge st)
            | Just v <- varName b, isLikelyNonNeg a -> Just (brNonNeg r v (swapCmp op) edge st)
        _ -> Just st
  where
    varName e = case bare e of
        Fix (VarExpr (L _ _ v)) -> Just v
        _                       -> Nothing
    varIntPair a b = (,) <$> varName a <*> intLit b
    isLikelyNonNeg e = case bare e of
        Fix (SizeofExpr _) -> True
        Fix (SizeofType _) -> True
        _                  -> maybe False (>= 0) (intLit e)

refineCfgEdge :: BranchRefiner s -> CFG -> Node -> C.Node (Lexeme Text) -> EdgeType -> s -> Maybe s
refineCfgEdge r cfg node cond edge st = case (bare cond, edge) of
    (Fix (VarExpr (L _ _ v)), CaseBranch c)
        | Just k <- intLit c -> Just (brCase r v k st)
    (Fix (VarExpr (L _ _ v)), DefaultBranch) ->
        let matched = Set.fromList
                [ k
                | (CaseBranch c, _) <- Map.findWithDefault [] node cfg
                , Just k <- [intLit c]
                ]
        in Just (brDef r v matched cond st)
    _ -> refineExpr r cond edge st

-- | Compute the ReturnSummary of a function flow-sensitively over its CFG so
-- error guards inside wrapper functions (e.g. `if (ret < 0) return -1; return ret;`)
-- prune handled negative sentinels before `return ret;`.
summariseFn :: Map Text ReturnSummary -> Function -> ReturnSummary
summariseFn sums fn =
    mconcat
        [ exprSummary st e
        | (Node _ (StmtNode (Fix (Return (Just e)))), Just st) <- Map.toList states
        ]
  where
    (entry, cfg) = fnCFG fn

    sumRefiner = BranchRefiner
        { brMerge = Map.unionWith (<>)
        , brCmp = \v op k e _ -> Map.adjust (filterRs op k e) v
        , brNonNeg = \v op e s ->
            if (op `elem` [BopEq, BopGe, BopGt] && e == TrueBranch)
               || (op `elem` [BopNe, BopLt, BopLe] && e == FalseBranch)
            then Map.adjust (\rs -> rs { rsNegs = Map.empty }) v s
            else s
        , brCase = \v k -> Map.adjust (filterRs BopEq k TrueBranch) v
        , brDef = \v matched _ -> Map.adjust (\(ReturnSummary ns z p) ->
            ReturnSummary (Map.withoutKeys ns matched) (z && Set.notMember 0 matched) p) v
        }

    filterRs op k e (ReturnSummary ns z p) =
        let holds = case e of
                TrueBranch  -> evalCmp op k
                FalseBranch -> not . evalCmp op k
                _           -> const True
        in ReturnSummary
            (Map.filterWithKey (\n _ -> holds n) ns)
            (z && holds 0)
            (p && hasPosSatisfying op k e)

    exprSummary st e = case bare e of
        node | Just n <- intLit node ->
            if n < 0 then ReturnSummary (Map.singleton n (fnFile fn, exprLexeme node)) False False
            else if n == 0 then ReturnSummary Map.empty True False
            else ReturnSummary Map.empty False True
        Fix (TernaryExpr c t f) ->
            maybe emptyRet (`exprSummary` t) (refineExpr sumRefiner c TrueBranch st)
            <> maybe emptyRet (`exprSummary` f) (refineExpr sumRefiner c FalseBranch st)
        Fix (FunctionCall callee _) ->
            case getFuncName callee >>= (`Map.lookup` sums) of
                Just s  -> s
                Nothing -> ReturnSummary Map.empty False True
        Fix (VarExpr (L _ _ v)) ->
            Map.findWithDefault (ReturnSummary Map.empty False True) v st
        _ -> ReturnSummary Map.empty False True

    transferSum stmt st =
        let st1 = Map.withoutKeys st (writtenVars stmt)
        in case stmt of
            Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) (Just rhs)) ->
                Map.insert v (exprSummary st rhs) st1
            Fix (ExprStmt (Fix (AssignExpr (Fix (VarExpr (L _ _ v))) C.AopEq rhs))) ->
                Map.insert v (exprSummary st rhs) st1
            _ -> st1

    problem = Dataflow
        { transfer = \case
            Node _ (StmtNode stmt) -> fmap (transferSum stmt)
            _                      -> id
        , edgeTransfer = \node edge mst -> case (node, mst) of
            (Node _ (BranchNode cond), Just st) -> refineCfgEdge sumRefiner cfg node cond edge st
            _                                   -> mst
        , merge = mergeMaybe (Map.unionWith (<>))
        , initial = Just Map.empty
        }

    states = solve entry cfg problem

-- | Tracked return variable: callee name, call lexeme, full negative sentinel
-- set, whether a non-negative (success) value is still possible on this path,
-- the subset of negative sentinels still unhandled on this path, and the
-- lexeme of the first partial check on the variable.
data Tracked = Tracked
    { trCallee    :: Text
    , trLex       :: Lexeme Text
    , trAllNegs   :: Set Integer
    , trHasZero   :: Bool
    , trHasPos    :: Bool
    , trUnhandled :: Set Integer
    , trCheckLex  :: Maybe (Lexeme Text)
    } deriving (Eq, Show)

type SentinelState = Map Text Tracked

mergeTracked :: Tracked -> Tracked -> Tracked
mergeTracked a b
    | trCallee a == trCallee b && trLex a == trLex b =
        a { trHasZero   = trHasZero a || trHasZero b
          , trHasPos    = trHasPos a || trHasPos b
          , trUnhandled = Set.union (trUnhandled a) (trUnhandled b)
          , trCheckLex  = maybe (trCheckLex b) Just (trCheckLex a)
          }
    | otherwise = a

mergeState :: SentinelState -> SentinelState -> SentinelState
mergeState = Map.unionWith mergeTracked

callAssign :: Map Text ReturnSummary -> C.Node (Lexeme Text)
           -> Maybe (Text, Text, Lexeme Text, Set Integer, Bool, Bool)
callAssign sums = \case
    Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) (Just rhs)) ->
        callOf v rhs
    Fix (ExprStmt (Fix (AssignExpr (Fix (VarExpr (L _ _ v))) C.AopEq rhs))) ->
        callOf v rhs
    _ -> Nothing
  where
    callOf v rhs = case bare rhs of
        Fix (FunctionCall callee _)
            | Just name <- getFuncName callee
            , Just s <- Map.lookup name sums
            , isMultiSentinel s
            -> Just (v, name, calleeLexeme callee, Map.keysSet (rsNegs s), rsZero s, rsPos s)
        _ -> Nothing

sentinelRefiner :: BranchRefiner SentinelState
sentinelRefiner = BranchRefiner
    { brMerge = mergeState
    , brCmp = applyCmp
    , brNonNeg = \v op e s ->
        if (op `elem` [BopEq, BopGe, BopGt] && e == TrueBranch)
           || (op `elem` [BopNe, BopLt, BopLe] && e == FalseBranch)
        then Map.delete v s
        else s
    , brCase = \v _ -> Map.delete v
    , brDef = \v matched cond s -> case Map.lookup v s of
        Nothing -> s
        Just tr ->
            let rem' = Set.difference (trUnhandled tr) matched
                hasZero' = trHasZero tr && Set.notMember 0 matched
                chk = if Set.size rem' < Set.size (trUnhandled tr)
                      then Just (exprLexeme cond)
                      else trCheckLex tr
            in if Set.null rem' || not (hasZero' || trHasPos tr)
               then Map.delete v s
               else Map.insert v (tr { trUnhandled = rem', trHasZero = hasZero', trCheckLex = chk }) s
    }
  where
    applyCmp v op k e cond s = case Map.lookup v s of
        Nothing -> s
        Just tr
            | (op == BopEq && e == TrueBranch) || (op == BopNe && e == FalseBranch) ->
                Map.delete v s
            | otherwise ->
                let holds = case e of
                        TrueBranch  -> evalCmp op k
                        FalseBranch -> not . evalCmp op k
                        _           -> const True
                    rem' = Set.filter holds (trUnhandled tr)
                    hasZero' = trHasZero tr && holds 0
                    hasPos'  = trHasPos tr && hasPosSatisfying op k e
                    chk = if Set.size rem' < Set.size (trUnhandled tr)
                          then Just (exprLexeme cond)
                          else trCheckLex tr
                in if Set.null rem'
                   then Map.delete v s
                   else Map.insert v (tr { trUnhandled = rem', trHasZero = hasZero', trHasPos = hasPos', trCheckLex = chk }) s

renderSentinels :: Set Integer -> Doc ann
renderSentinels = mconcat . List.intersperse ", " . map pretty . Set.toList

isUnsignedType :: C.Node (Lexeme Text) -> Bool
isUnsignedType ty = case bare ty of
    Fix (TyConst inner) -> isUnsignedType inner
    Fix (TyStd (L _ _ t)) -> t `elem`
        [ "size_t", "uint8_t", "uint16_t", "uint32_t", "uint64_t"
        , "unsigned", "unsigned int", "unsigned long", "unsigned short", "unsigned char"
        ]
    _ -> False

isUnsafeCastType :: C.Node (Lexeme Text) -> Bool
isUnsafeCastType ty = case bare ty of
    Fix (TyConst inner)   -> isUnsafeCastType inner
    Fix (TyStd (L _ _ t)) -> isUnsignedType ty || t `elem` ["int8_t", "int16_t", "char", "short"]
    _                     -> False

unsignedParamIndices :: [(FilePath, [C.Node (Lexeme Text)])] -> Map Text (Set Int)
unsignedParamIndices tus =
    Map.unionWith Set.union stdlibUnsigned (Map.fromListWith Set.union protoUnsigned)
  where
    stdlibUnsigned = Map.fromList
        [ ("memcpy",  Set.singleton 2)
        , ("memmove", Set.singleton 2)
        , ("memset",  Set.singleton 2)
        , ("memcmp",  Set.singleton 2)
        , ("malloc",  Set.singleton 0)
        , ("calloc",  Set.fromList [0, 1])
        , ("realloc", Set.singleton 1)
        , ("read",    Set.singleton 2)
        , ("write",   Set.singleton 2)
        , ("send",    Set.singleton 2)
        , ("recv",    Set.singleton 2)
        ]

    protoUnsigned =
        [ (name, idxs)
        | (_, nodes) <- tus
        , node <- nodes
        , Fix (FunctionPrototype _ (L _ _ name) params) <- universe node
        , let idxs = Set.fromList [ i | (i, Fix (VarDecl ty _ _)) <- zip [0 ..] params, isUnsignedType ty ]
        , not (Set.null idxs)
        ]

checkFunction :: Map Text ReturnSummary -> Map Text (Set Int) -> Function -> State [Diagnostic CimplePos] ()
checkFunction sums unsignedArgs fn = do
    let warned = Set.fromList
            [ (trCallee tr, trLex tr, trAllNegs tr, trUnhandled tr, trCheckLex tr)
            | (node, Just st) <- Map.toList states
            , not (Map.null st)
            , expr <- case node of
                Node _ (StmtNode s)   -> [s]
                Node _ (BranchNode c) -> [c]
                _                     -> []
            , (_, tr) <- sinksInExpr st expr
            , trHasZero tr || trHasPos tr
            , not (Set.null (trUnhandled tr))
            , Set.size (trUnhandled tr) < Set.size (trAllNegs tr)
            ]
    mapM_ emitWarn (Set.toList warned)
  where
    (entry, cfg) = fnCFG fn

    refineSub c e st = maybe Map.empty id (refineExpr sentinelRefiner c e st)

    sinksInExpr :: SentinelState -> C.Node (Lexeme Text) -> [(Text, Tracked)]
    sinksInExpr st node = case node of
        Fix (BinaryExpr l BopAnd r) ->
            sinksInExpr st l ++ sinksInExpr (refineSub l TrueBranch st) r
        Fix (BinaryExpr l BopOr r) ->
            sinksInExpr st l ++ sinksInExpr (refineSub l FalseBranch st) r
        Fix (TernaryExpr c t f) ->
            sinksInExpr st c
            ++ sinksInExpr (refineSub c TrueBranch st) t
            ++ sinksInExpr (refineSub c FalseBranch st) f
        Fix (ArrayAccess arr idx) ->
            valueVarsIn st idx ++ sinksInExpr st arr ++ sinksInExpr st idx
        Fix (BinaryExpr l op r)
            | op `elem` [BopPlus, BopMinus, BopMul, BopDiv, BopMod] ->
                valueVarsIn st l ++ valueVarsIn st r ++ sinksInExpr st l ++ sinksInExpr st r
        Fix (CastExpr ty e) ->
            (if isUnsafeCastType ty then valueVarsIn st e else []) ++ sinksInExpr st e
        Fix (AssignExpr l op r)
            | op /= C.AopEq ->
                valueVarsIn st l ++ valueVarsIn st r ++ sinksInExpr st l ++ sinksInExpr st r
        Fix (FunctionCall callee args)
            | Just name <- getFuncName callee
            , Just idxs <- Map.lookup name unsignedArgs ->
                let sinkArgs = [ a | (i, a) <- zip [0 ..] args, i `Set.member` idxs ]
                in concatMap (valueVarsIn st) sinkArgs ++ concatMap (sinksInExpr st) args
        Fix n -> concatMap (sinksInExpr st) (foldr (:) [] n)

    valueVarsIn :: SentinelState -> C.Node (Lexeme Text) -> [(Text, Tracked)]
    valueVarsIn st = \case
        Fix (ParenExpr e) -> valueVarsIn st e
        Fix (CastExpr _ e) -> valueVarsIn st e
        Fix (VarExpr (L _ _ v)) -> maybe [] (\tr -> [(v, tr)]) (Map.lookup v st)
        Fix (TernaryExpr c t f) ->
            valueVarsIn (refineSub c TrueBranch st) t
            ++ valueVarsIn (refineSub c FalseBranch st) f
        Fix (BinaryExpr l op r)
            | op `elem` [BopPlus, BopMinus, BopMul, BopDiv, BopMod] ->
                valueVarsIn st l ++ valueVarsIn st r
        Fix (UnaryExpr UopMinus e) -> valueVarsIn st e
        _ -> []

    transferStmt stmt st =
        let st1 = Map.withoutKeys st (writtenVars stmt)
        in case callAssign sums stmt of
            Just (v, name, lx, negs, hasZero, hasPos) ->
                Map.insert v (Tracked name lx negs hasZero hasPos negs Nothing) st1
            Nothing -> st1

    problem = Dataflow
        { transfer = \case
            Node _ (StmtNode stmt) -> fmap (transferStmt stmt)
            _                      -> id
        , edgeTransfer = \node edge mst -> case (node, mst) of
            (Node _ (BranchNode cond), Just st) -> refineCfgEdge sentinelRefiner cfg node cond edge st
            _                                   -> mst
        , merge = mergeMaybe mergeState
        , initial = Just Map.empty
        }

    states = solve entry cfg problem

    emitWarn (callee, lx, allNegs, missed, mChk) = do
        let handled = Set.difference allNegs missed
            (pos, len) = getDiagnosticInfo (fnFile fn) lx
            msg = backticks (pretty callee) <+> "can also return"
                  <+> renderSentinels missed
                  <> ", which falls through after only checking for"
                  <+> renderSentinels handled
            span1 = DiagnosticSpan pos len ["can return" <+> renderSentinels missed]
            chkSpans = case mChk of
                Just clx ->
                    let (cpos, clen) = getDiagnosticInfo (fnFile fn) clx
                    in [DiagnosticSpan cpos clen ["only checks for" <+> renderSentinels handled]]
                Nothing -> []
            calleeSpans = case Map.lookup callee sums of
                Just s ->
                    [ DiagnosticSpan rpos rlen ["returns" <+> pretty n <+> "here"]
                    | n <- take 1 (Set.toList missed)
                    , Just (rfile, rlx) <- [Map.lookup n (rsNegs s)]
                    , let (rpos, rlen) = getDiagnosticInfo rfile rlx
                    ]
                Nothing -> []
        warnRich $ Diagnostic pos len ErrorLevel msg Nothing (calleeSpans ++ [span1] ++ chkSpans) []

analyse :: [(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos]
analyse tus = reverse $ State.execState (mapM_ (checkFunction sums unsignedArgs) fns) []
  where
    fns          = definitions tus
    unsignedArgs = unsignedParamIndices tus
    sums         = bottomUp callees addSum (\s f -> Map.lookup (fnName f) s) fns Map.empty
    addSum acc f =
        let s = summariseFn acc f
        in if Map.null (rsNegs s) then acc else Map.insert (fnName f) s acc

descr :: ([(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos], (Text, Text))
descr = (analyse, ("error-sentinels", Text.unlines
    [ "Checks that callers of functions returning multiple distinct negative error"
    , "sentinels (e.g. -1 and -2) do not handle only one sentinel and let another"
    , "fall through into value uses."
    , ""
    , "**Reason:** treating an unhandled negative error code like -2 as a valid"
    , "count or index causes out-of-bounds access or integer wraparound."
    ]))

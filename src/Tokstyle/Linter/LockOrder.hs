{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
{-# LANGUAGE TupleSections     #-}
-- | Finds lock-order cycles (AB-BA deadlocks) and locks held across exits
-- across the whole program using POSIX pthread lock calls.
module Tokstyle.Linter.LockOrder (descr) where

import           Control.Monad.State.Strict                (State)
import qualified Control.Monad.State.Strict                as State
import           Data.Char                                 (isAlphaNum)
import           Data.Fix                                  (Fix (..))
import qualified Data.Graph                                as Graph
import qualified Data.List                                 as List
import           Data.Map.Strict                           (Map)
import qualified Data.Map.Strict                           as Map
import           Data.Maybe                                (fromMaybe,
                                                            listToMaybe,
                                                            mapMaybe)
import           Data.Set                                  (Set)
import qualified Data.Set                                  as Set
import           Data.Text                                 (Text)
import qualified Data.Text                                 as Text
import           Language.Cimple                           (BinaryOp (..),
                                                            Lexeme (..),
                                                            NodeF (..),
                                                            UnaryOp (..))
import qualified Language.Cimple                           as C
import           Language.Cimple.Diagnostics               (CimplePos,
                                                            Diagnostic (..),
                                                            DiagnosticLevel (..),
                                                            DiagnosticSpan (..),
                                                            HasDiagnosticInfo (..),
                                                            warnRich)
import           Language.Cimple.Pretty                    (showNodePlain)
import           Prettyprinter                             (Doc, pretty, (<+>))
import           Tokstyle.Analysis.Dataflow                (Dataflow (..),
                                                            solve)
import           Tokstyle.Cimple.Analysis.CFG              (EdgeType (..),
                                                            Node (..),
                                                            NodeKind (..),
                                                            getFuncName,
                                                            isFatalCall)
import           Tokstyle.Cimple.Analysis.FunctionPointers (FieldTargets,
                                                            Targets (..),
                                                            callTargets,
                                                            fieldTargets)
import           Tokstyle.Cimple.Analysis.Functions        (Function (..), bare,
                                                            bottomUp,
                                                            calleeLexeme,
                                                            callees,
                                                            definitions,
                                                            flipEdge, intLit,
                                                            isAlwaysFalse,
                                                            isAlwaysTrue,
                                                            nodeFirstLexeme,
                                                            universe,
                                                            writtenVars)
import           Tokstyle.Cimple.Analysis.Types            (Structs, structName,
                                                            structs, typeIn)
import           Tokstyle.Common                           (backticks)


-- | Canonical identity of a lock: either a struct field or a global variable.
data LockKey
    = FieldLock Text Text
    | GlobalLock Text
    deriving (Eq, Ord, Show)

renderLock :: LockKey -> Doc ann
renderLock (FieldLock s f) = pretty s <> "." <> pretty f
renderLock (GlobalLock v)  = pretty v

-- | Where a lock operation or call happened.
data Site = Site
    { siteFile :: FilePath
    , siteFn   :: Text
    , siteLex  :: Lexeme Text
    } deriving (Eq, Show)

-- | Witness for an ordering edge L1 -> L2: L1 was held when L2 was acquired
-- (either directly, or transitively via a callee).
data EdgeWitness = EdgeWitness
    { ewSite :: Site
    , ewVia  :: Maybe Text
    } deriving (Eq, Show)

-- | Per-function lock summary computed bottom-up over the call graph.
data FnSummary = FnSummary
    { sumAcquires :: Map LockKey (Site, Set LockKey)
    -- ^ Locks blocking-acquired directly or transitively by this function,
    -- together with caller locks definitely released before the acquisition.
    , sumEdges    :: Map (LockKey, LockKey) EdgeWitness
    -- ^ Ordering edges L1 -> L2 observed while running this function.
    , sumNetLock  :: Set LockKey
    -- ^ Locks acquired and unconditionally left held on all exits (lock wrappers).
    , sumNetFree  :: Set LockKey
    -- ^ Locks unlocked without being acquired locally (unlock wrappers).
    } deriving (Eq, Show)

-- | Intraprocedural dataflow state: locks that may be held at a CFG node
-- (along with the pure branch guards under which the lock is held, e.g.
-- `#ifndef ESP_PLATFORM` or `if (use_lock)`), and locks definitely released
-- before being re-acquired (for unlock-around-callback helpers).
data LockState = LockState
    { lsHeld     :: Map LockKey (Map Text Bool)
    , lsReleased :: Set LockKey
    , lsGuards   :: Map Text Bool
    } deriving (Eq, Show)

emptyLockState :: LockState
emptyLockState = LockState Map.empty Set.empty Map.empty

mergeGuards :: Map Text Bool -> Map Text Bool -> Map Text Bool
mergeGuards = Map.mergeWithKey (\_ a b -> if a == b then Just a else Nothing)
                               (const Map.empty) (const Map.empty)

mergeMaybeLock :: Maybe LockState -> Maybe LockState -> Maybe LockState
mergeMaybeLock Nothing  s        = s
mergeMaybeLock s        Nothing  = s
mergeMaybeLock (Just (LockState h1 r1 g1)) (Just (LockState h2 r2 g2)) =
    Just (LockState (Map.unionWith mergeGuards h1 h2)
                    (Set.intersection r1 r2)
                    (mergeGuards g1 g2))

-- | A branch condition is pure (correlatable across repeated guards like
-- `#ifndef FOO` or `if (use_lock)`) if it contains no calls or assignments.
isPureGuard :: C.Node (Lexeme Text) -> Bool
isPureGuard e = null [ () | Fix FunctionCall {} <- universe e ]
             && null [ () | Fix AssignExpr {}   <- universe e ]

-- | Strip leading `!` negations from a guard condition.
peelNot :: C.Node (Lexeme Text) -> (Text, Bool)
peelNot = go False
  where
    go flipped e = case bare e of
        Fix (UnaryExpr UopNot inner) -> go (not flipped) inner
        other                        -> (showNodePlain other, flipped)

-- | Drop tracked guards whose variables are overwritten by `stmt`.
invalidateGuards :: C.Node (Lexeme Text) -> LockState -> LockState
invalidateGuards stmt st =
    let written = writtenVars stmt
        mentions k = any (`Set.member` written) (Text.split (\c -> not (isAlphaNum c || c == '_')) k)
        dropWritten = Map.filterWithKey (\k _ -> not (mentions k))
    in if Set.null written
       then st
       else st { lsGuards = dropWritten (lsGuards st)
               , lsHeld   = Map.map dropWritten (lsHeld st)
               }

-- | Standard POSIX lock functions.
data LockOp
    = OpLock
    | OpTryLock
    | OpUnlock
    deriving (Eq, Show)

lockOpOf :: Text -> Maybe LockOp
lockOpOf = \case
    "pthread_mutex_lock"       -> Just OpLock
    "pthread_rwlock_rdlock"    -> Just OpLock
    "pthread_rwlock_wrlock"    -> Just OpLock
    "pthread_mutex_trylock"    -> Just OpTryLock
    "pthread_rwlock_tryrdlock" -> Just OpTryLock
    "pthread_rwlock_trywrlock" -> Just OpTryLock
    "pthread_mutex_unlock"     -> Just OpUnlock
    "pthread_rwlock_unlock"    -> Just OpUnlock
    _                          -> Nothing

-- | Functions that simply return a lock field of one of their parameters,
-- e.g. `return vc->queue_mutex;`.
type LockGetters = Map Text LockKey

inferGetters :: Structs -> [Function] -> LockGetters
inferGetters types fns = Map.fromList $ mapMaybe getterOf fns
  where
    getterOf fn = case [ e | Fix (Return (Just e)) <- fnNodes fn ] of
        [e] -> case resolveDirectLock types fn Map.empty e of
            Just lk@(FieldLock _ _) -> Just (fnName fn, lk)
            _                       -> Nothing
        _   -> Nothing

-- | Strip casts, parens, address-of, and dereference wrappers around a lock expr.
stripLockExpr :: C.Node (Lexeme Text) -> C.Node (Lexeme Text)
stripLockExpr e = case bare e of
    Fix (UnaryExpr UopAddress x) -> stripLockExpr x
    Fix (UnaryExpr UopDeref x)   -> stripLockExpr x
    other                        -> other

-- | Resolve a lock expression to a canonical LockKey.
resolveDirectLock :: Structs -> Function -> Map Text LockKey -> C.Node (Lexeme Text) -> Maybe LockKey
resolveDirectLock types fn aliases expr = case stripLockExpr expr of
    Fix (PointerAccess base (L _ _ f)) -> fieldLock base f
    Fix (MemberAccess base (L _ _ f))  -> fieldLock base f
    Fix (ArrayAccess arr _)            -> resolveDirectLock types fn aliases arr
    Fix (VarExpr (L _ _ v))
        | Just lk <- Map.lookup v aliases -> Just lk
        | v `Set.notMember` localNames    -> Just (GlobalLock v)
        | otherwise                       -> Nothing
    _ -> Nothing
  where
    localNames = Set.fromList (fnParams fn ++ map (Text.pack . fst) (fnDecls fn))
    fieldLock base f = do
        ty <- typeIn types fn base
        s <- structName ty
        pure (FieldLock s f)

resolveLock :: Structs -> LockGetters -> Function -> Map Text LockKey -> C.Node (Lexeme Text) -> Maybe LockKey
resolveLock types getters fn aliases expr = case stripLockExpr expr of
    Fix (FunctionCall callee _)
        | Just name <- getFuncName callee
        , Just lk <- Map.lookup name getters -> Just lk
    other -> resolveDirectLock types fn aliases other

-- | Collect local aliases initialized from lock expressions, e.g.
-- `pthread_mutex_t *m = x->lock;`.
localLockAliases :: Structs -> LockGetters -> Function -> Map Text LockKey
localLockAliases types getters fn = foldl step Map.empty (fnNodes fn)
  where
    step acc = \case
        Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) (Just rhs))
            | Just lk <- resolveLock types getters fn acc rhs -> Map.insert v lk acc
        Fix (AssignExpr (Fix (VarExpr (L _ _ v))) _ rhs)
            | Just lk <- resolveLock types getters fn acc rhs -> Map.insert v lk acc
        _ -> acc

-- | Extract lock operations directly in an expression (in evaluation order).
callOpsIn :: Structs -> LockGetters -> Function -> Map Text LockKey -> C.Node (Lexeme Text)
          -> [(LockOp, LockKey, Lexeme Text)]
callOpsIn types getters fn aliases = go
  where
    go (Fix (FunctionCall callee args))
        | Just name <- getFuncName callee
        , Just op <- lockOpOf name
        , [arg] <- args
        , Just lk <- resolveLock types getters fn aliases arg
        = [(op, lk, calleeLexeme callee)]
    go node = concatMap go (childrenOf node)

-- | Best source lexeme for a direct or indirect callee expression.
callSiteLexeme :: C.Node (Lexeme Text) -> Lexeme Text
callSiteLexeme callee = case bare callee of
    Fix (PointerAccess _ lx) -> lx
    Fix (MemberAccess _ lx)  -> lx
    Fix (VarExpr lx)         -> lx
    _                        -> nodeFirstLexeme callee

-- | Extract all non-lock function calls (both direct and indirect) in an expression.
regularCallsIn :: C.Node (Lexeme Text) -> [(Maybe Text, Lexeme Text, C.Node (Lexeme Text))]
regularCallsIn = go
  where
    go (Fix (FunctionCall callee args)) =
        concatMap go args ++
        case getFuncName callee of
            Just name | lockOpOf name /= Nothing -> []
                      | otherwise                -> [(Just name, calleeLexeme callee, callee)]
            Nothing -> [(Nothing, callSiteLexeme callee, callee)]
    go node = concatMap go (childrenOf node)

childrenOf :: C.Node (Lexeme Text) -> [C.Node (Lexeme Text)]
childrenOf (Fix n) = case n of
    Return (Just e)        -> [e]
    ExprStmt e             -> [e]
    VarDeclStmt _ (Just e) -> [e]
    AssignExpr l _ r       -> [l, r]
    BinaryExpr l _ r       -> [l, r]
    UnaryExpr _ e          -> [e]
    ParenExpr e            -> [e]
    CastExpr _ e           -> [e]
    TernaryExpr c t e      -> [c, t, e]
    FunctionCall f args    -> f : args
    PointerAccess e _      -> [e]
    MemberAccess e _       -> [e]
    ArrayAccess a i        -> [a, i]
    _                      -> []

-- | Recognize direct pthread trylock/lock branch tests like
-- `pthread_mutex_trylock(L) == 0`, `!= 0`, or `!pthread_mutex_trylock(L)`.
-- Returns @(lock, acquiredOnTrueBranch)@.
tryLockCondition :: Structs -> LockGetters -> Function -> Map Text LockKey
                 -> C.Node (Lexeme Text) -> Maybe (LockKey, Bool)
tryLockCondition types getters fn aliases cond = case bare cond of
    Fix (UnaryExpr UopNot e) -> fmap not <$> tryLockCondition types getters fn aliases e
    Fix (BinaryExpr l BopEq r)
        | intLit r == Just 0 -> (, True) <$> lockCallOf l
        | intLit l == Just 0 -> (, True) <$> lockCallOf r
    Fix (BinaryExpr l BopNe r)
        | intLit r == Just 0 -> (, False) <$> lockCallOf l
        | intLit l == Just 0 -> (, False) <$> lockCallOf r
    e -> (, False) <$> lockCallOf e
  where
    lockCallOf e = case bare e of
        Fix (FunctionCall callee [arg])
            | Just name <- getFuncName callee
            , lockOpOf name `elem` [Just OpTryLock, Just OpLock]
            -> resolveLock types getters fn aliases arg
        _ -> Nothing

-- | Run intraprocedural CFG dataflow for a single function using already-computed
-- summaries of its callees.
analyseFunction :: Structs -> LockGetters -> FieldTargets -> Map Text FnSummary
                -> Function -> (FnSummary, [(LockKey, Site, Maybe Site)])
analyseFunction types getters ftargets summaries fn =
    (FnSummary acquires edges netLock netFree, leakedLocks)
  where
    aliases = localLockAliases types getters fn
    (entry, cfg) = fnCFG fn

    transferStmt stmt st0 =
        let st1 = invalidateGuards stmt st0
            st2 = foldl applyOp st1 (callOpsIn types getters fn aliases stmt)
        in foldl applyCallee st2 (regularCallsIn stmt)

    applyOp st (OpLock, lk, _) = st
        { lsHeld     = Map.insert lk (lsGuards st) (lsHeld st)
        , lsReleased = Set.delete lk (lsReleased st)
        }
    applyOp st (OpUnlock, lk, _) = st
        { lsHeld     = Map.delete lk (lsHeld st)
        , lsReleased = if Map.notMember lk (lsHeld st)
                       then Set.insert lk (lsReleased st)
                       else lsReleased st
        }
    applyOp st (OpTryLock, _, _) = st

    applyCallee st (Just name, _, _) = case Map.lookup name summaries of
        Nothing -> st
        Just s  ->
            let g = lsGuards st
                added = Map.fromList [ (lk, g) | lk <- Set.toList (sumNetLock s) ]
                freed = sumNetFree s
                newlyReleased = Set.filter (\lk -> Map.notMember lk (lsHeld st)) freed
            in st { lsHeld     = Map.withoutKeys (Map.unionWith mergeGuards (lsHeld st) added) freed
                  , lsReleased = Set.union (Set.difference (lsReleased st) (sumNetLock s)) newlyReleased
                  }
    applyCallee st (Nothing, _, _) = st

    applyBranchEdge cond edge st
        | isAlwaysFalse cond && edge == TrueBranch = Nothing
        | isAlwaysTrue cond && edge == FalseBranch = Nothing
        | Fix (UnaryExpr UopNot inner) <- bare cond =
            applyBranchEdge inner (flipEdge edge) st
        | otherwise =
            let (cKey, flipped) = peelNot cond
                pureCond = isPureGuard cond
                edgeBool = case edge of
                    TrueBranch  -> Just (not flipped)
                    FalseBranch -> Just flipped
                    _           -> Nothing
                heldFiltered = case (pureCond, edgeBool) of
                    (True, Just b) ->
                        Map.filter (\g -> Map.lookup cKey g /= Just (not b)) (lsHeld st)
                    _ -> lsHeld st
                stG = case (pureCond, edgeBool) of
                    (True, Just b) -> st { lsHeld = heldFiltered
                                         , lsGuards = Map.insert cKey b (lsGuards st) }
                    _              -> st { lsHeld = heldFiltered }
                st1 = case tryLockCondition types getters fn aliases cond of
                    Just (lk, acqOnTrue)
                        | (edge == TrueBranch && acqOnTrue) || (edge == FalseBranch && not acqOnTrue) ->
                            stG { lsHeld = Map.insert lk (lsGuards stG) (lsHeld stG)
                                , lsReleased = Set.delete lk (lsReleased stG) }
                        | edge `elem` [TrueBranch, FalseBranch] ->
                            stG { lsHeld = Map.delete lk (lsHeld stG) }
                    _ -> stG
            in case bare cond of
                Fix (BinaryExpr l BopAnd r) | edge == TrueBranch ->
                    applyBranchEdge l TrueBranch st1 >>= applyBranchEdge r TrueBranch
                Fix (BinaryExpr l BopOr r) | edge == FalseBranch ->
                    applyBranchEdge l FalseBranch st1 >>= applyBranchEdge r FalseBranch
                _ ->
                    let stU = foldl (\s op -> case op of (OpUnlock, _, _) -> applyOp s op; _ -> s)
                                    st1 (callOpsIn types getters fn aliases cond)
                    in Just (foldl applyCallee stU (regularCallsIn cond))

    problem = Dataflow
        { transfer = \case
            Node _ (StmtNode stmt)   -> fmap (transferStmt stmt)
            Node _ (BranchNode cond) -> fmap (invalidateGuards cond)
            _                        -> id
        , edgeTransfer = \node edge mst -> case (node, mst) of
            (Node _ (BranchNode cond), Just st) -> applyBranchEdge cond edge st
            _                                   -> mst
        , merge = mergeMaybeLock
        , initial = Just emptyLockState
        }

    states = solve entry cfg problem

    -- Collect direct & transitive acquisitions and ordering edges sequentially per node.
    nodeFacts =
        [ inspectExpr expr st
        | (node, Just st) <- Map.toList states
        , expr <- case node of
            Node _ (StmtNode s)   -> [s]
            Node _ (BranchNode c) -> [c]
            _                     -> []
        ]

    inspectExpr expr st0 =
        let (_, _, acqs, es) = walk (Map.keysSet (lsHeld st0), lsReleased st0, [], []) expr
        in (acqs, es)
      where
        walk acc (Fix (FunctionCall callee args)) =
            let acc1@(h1, r1, a1, e1) = foldl walk acc args
            in case getFuncName callee of
                Just name
                    | Just op <- lockOpOf name
                    , [arg] <- args
                    , Just lk <- resolveLock types getters fn aliases arg ->
                        case op of
                            OpLock ->
                                let site = Site (fnFile fn) (fnName fn) (calleeLexeme callee)
                                    newEdges = [ ((h, lk), EdgeWitness site Nothing) | h <- Set.toList h1, h /= lk ]
                                in (Set.insert lk h1, Set.delete lk r1, (lk, (site, r1)) : a1, newEdges ++ e1)
                            OpUnlock ->
                                let r1' = if Set.notMember lk h1 then Set.insert lk r1 else r1
                                in (Set.delete lk h1, r1', a1, e1)
                            OpTryLock -> acc1
                    | lockOpOf name /= Nothing -> acc1
                    | otherwise -> stepCall acc1 (Just name) (calleeLexeme callee) callee
                Nothing -> stepCall acc1 Nothing (callSiteLexeme callee) callee
        walk acc node = foldl walk acc (childrenOf node)

        stepCall (held, rel, acqs, es) mName lx callNode =
            let site = Site (fnFile fn) (fnName fn) lx
                targetNames = maybe [] pure mName ++ case callTargets types ftargets fn callNode of
                    Just (Only ts)     -> Set.toList ts
                    Just (Anything ts) -> Set.toList ts
                    Nothing            -> []
                calleeAcqs = Map.unionsWith (\(_, r1) (s, r2) -> (s, Set.intersection r1 r2))
                    [ sumAcquires s | t <- targetNames, Just s <- [Map.lookup t summaries] ]
                newAcqs = [ (lk, (site, Set.union rel cRel)) | (lk, (_, cRel)) <- Map.toList calleeAcqs ]
                newEdges =
                    [ ((h, lk), EdgeWitness site mName)
                    | h <- Set.toList held
                    , (lk, (_, cRel)) <- Map.toList calleeAcqs
                    , h /= lk
                    , h `Set.notMember` cRel
                    ]
                (held', rel') = case mName >>= (`Map.lookup` summaries) of
                    Nothing -> (held, rel)
                    Just s ->
                        let freed = sumNetFree s
                            newlyRel = Set.filter (`Set.notMember` held) freed
                        in ( Set.difference (Set.union held (sumNetLock s)) freed
                           , Set.union (Set.difference rel (sumNetLock s)) newlyRel
                           )
            in (held', rel', newAcqs ++ acqs, newEdges ++ es)

    acquires = Map.fromListWith (\(_, r1) (s, r2) -> (s, Set.intersection r1 r2)) (concatMap fst nodeFacts)
    edges    = Map.fromListWith (\_ old -> old) (concatMap snd nodeFacts)

    isFatalNode (Node _ (StmtNode s)) = any isFatalCall (universe s)
    isFatalNode _                     = False

    exitEdgeStates =
        [ stOut
        | (node, outEdges) <- Map.toList cfg
        , not (isFatalNode node)
        , Just (Just st) <- [Map.lookup node states]
        , (edge, Node _ ExitNode) <- outEdges
        , Just stOut <- [edgeTransfer problem node edge (transfer problem node (Just st))]
        ]

    exitHeld = Set.unions (map (Map.keysSet . lsHeld) exitEdgeStates)

    mustExitHeld = case exitEdgeStates of
        []     -> Set.empty
        s : ss -> foldl Set.intersection (Map.keysSet (lsHeld s)) (map (Map.keysSet . lsHeld) ss)

    cfgExprs =
        [ e | Node _ (StmtNode e) <- Map.keys cfg ]
        ++ [ e | Node _ (BranchNode e) <- Map.keys cfg ]
    directUnlocks = Set.fromList
        [ lk | e <- cfgExprs, (OpUnlock, lk, _) <- callOpsIn types getters fn aliases e ]
    directLocks = Set.fromList
        [ lk | e <- cfgExprs, (op, lk, _) <- callOpsIn types getters fn aliases e, op == OpLock || op == OpTryLock ]
    wrapperUnlocks = Set.fromList
        [ lk | e <- cfgExprs, (Just name, _, _) <- regularCallsIn e, Just s <- [Map.lookup name summaries], lk <- Set.toList (sumNetFree s) ]
    wrapperLocks = Set.fromList
        [ lk | e <- cfgExprs, (Just name, _, _) <- regularCallsIn e, Just s <- [Map.lookup name summaries], lk <- Set.toList (sumNetLock s) ]
    allLocks   = Set.union directLocks wrapperLocks
    allUnlocks = Set.union directUnlocks wrapperUnlocks

    -- Locks unlocked where not locally held (e.g. `unlock(L); callback(); lock(L);`).
    unheldUnlocks = Set.fromList
        [ lk
        | (node, Just st) <- Map.toList states
        , e <- case node of
            Node _ (StmtNode s)   -> [s]
            Node _ (BranchNode c) -> [c]
            _                     -> []
        , lk <- [ k | (OpUnlock, k, _) <- callOpsIn types getters fn aliases e ]
                ++ [ k | (Just name, _, _) <- regularCallsIn e
                       , Just s <- [Map.lookup name summaries]
                       , k <- Set.toList (sumNetFree s) ]
        , Map.notMember lk (lsHeld st)
        ]

    netLock = mustExitHeld `Set.difference` allUnlocks
    netFree = allUnlocks `Set.difference` allLocks

    leakedSet = Set.intersection exitHeld (Set.intersection allLocks allUnlocks)
                `Set.difference` unheldUnlocks

    returnLexemeOf lk = listToMaybe
        [ Site (fnFile fn) (fnName fn) (nodeFirstLexeme e)
        | (node@(Node _ (StmtNode (Fix (Return (Just e))))), Just st) <- Map.toList states
        , Just stPost <- [transfer problem node (Just st)]
        , Map.member lk (lsHeld stPost)
        ]
    tryAcquireSites = Map.fromList
        [ (lk, Site (fnFile fn) (fnName fn) lx)
        | e <- cfgExprs, (OpTryLock, lk, lx) <- callOpsIn types getters fn aliases e ]
    wrapperAcquireSites = Map.fromList
        [ (lk, Site (fnFile fn) (fnName fn) lx)
        | e <- cfgExprs, (Just name, lx, _) <- regularCallsIn e
        , Just s <- [Map.lookup name summaries], lk <- Set.toList (sumNetLock s) ]
    acquireSites = Map.unions [Map.map fst acquires, tryAcquireSites, wrapperAcquireSites]
    leakedLocks =
        [ ( lk
          , fromMaybe (Site (fnFile fn) (fnName fn) (L (C.AlexPn 0 0 0) C.IdVar (fnName fn)))
                      (Map.lookup lk acquireSites)
          , returnLexemeOf lk
          )
        | lk <- Set.toList leakedSet
        ]

-- | Find all lock-order cycles (SCCs of size >= 2 in the global lock graph).
findCycles :: Map (LockKey, LockKey) EdgeWitness -> [[(LockKey, LockKey, EdgeWitness)]]
findCycles globalEdges = concatMap cycleChains sccs
  where
    locks = Set.toList $ Set.fromList [ l | (a, b) <- Map.keys globalEdges, l <- [a, b] ]
    adj = Map.fromListWith (++) [ (a, [b]) | (a, b) <- Map.keys globalEdges ]
    graphInput = [ (l, l, Map.findWithDefault [] l adj) | l <- locks ]
    sccs = [ ls | Graph.CyclicSCC ls <- Graph.stronglyConnComp graphInput, length ls >= 2 ]

    cycleChains ls =
        let sccSet = Set.fromList ls
            inScc = [ ((a, b), w) | ((a, b), w) <- Map.toList globalEdges
                                  , Set.member a sccSet, Set.member b sccSet ]
            twoCycles =
                [ [(a, b, w1), (b, a, w2)]
                | ((a, b), w1) <- inScc, a < b
                , Just w2 <- [Map.lookup (b, a) globalEdges]
                ]
        in if not (null twoCycles)
           then twoCycles
           else case Set.minView sccSet of
               Just (start, _) -> maybe [] pure (shortestCycle sccSet start)
               Nothing         -> []

    shortestCycle sccSet start = bfs (Set.singleton start)
        [ (b, [(start, b, w)])
        | b <- Map.findWithDefault [] start adj
        , Set.member b sccSet
        , Just w <- [Map.lookup (start, b) globalEdges]
        ]
      where
        bfs _ [] = Nothing
        bfs seen ((cur, path) : q)
            | cur == start = Just (reverse path)
            | cur `Set.member` seen = bfs seen q
            | otherwise =
                let nexts = [ (nxt, (cur, nxt, w) : path)
                            | nxt <- Map.findWithDefault [] cur adj
                            , Set.member nxt sccSet
                            , nxt == start || nxt `Set.notMember` seen
                            , Just w <- [Map.lookup (cur, nxt) globalEdges]
                            ]
                in bfs (Set.insert cur seen) (q ++ nexts)

emitCycle :: [(LockKey, LockKey, EdgeWitness)] -> State [Diagnostic CimplePos] ()
emitCycle [] = pure ()
emitCycle chain@((l1, _, w1) : _) = do
    let s1 = ewSite w1
        (pos1, len1) = getDiagnosticInfo (siteFile s1) (siteLex s1)
        viaDoc w = maybe "" (\g -> " (via" <+> backticks (pretty g) <> ")") (ewVia w)
        msg = case chain of
            [(a1, b1, ew1), (a2, b2, ew2)] ->
                "lock-order cycle:" <+> backticks (renderLock a1) <+> "->" <+> backticks (renderLock b1)
                <+> "in" <+> backticks (pretty (siteFn (ewSite ew1))) <> viaDoc ew1
                <> ", opposite of" <+> backticks (renderLock a2) <+> "->" <+> backticks (renderLock b2)
                <+> "in" <+> backticks (pretty (siteFn (ewSite ew2))) <> viaDoc ew2
            _ ->
                "lock-order cycle:" <+> mconcat (List.intersperse " -> "
                    (map (\(a, _, _) -> backticks (renderLock a)) chain ++ [backticks (renderLock l1)]))
        spans =
            [ let s = ewSite w
                  (pos, len) = getDiagnosticInfo (siteFile s) (siteLex s)
              in DiagnosticSpan pos len
                     [backticks (renderLock a) <+> "->" <+> backticks (renderLock b) <+> "here" <> viaDoc w]
            | (a, b, w) <- chain
            ]
        notes =
            [ (NoteLevel, "through" <+> backticks (pretty (siteFn (ewSite w))) <+> "->" <+> backticks (pretty g))
            | (_, _, w) <- chain
            , Just g <- [ewVia w]
            ]
    warnRich $ Diagnostic pos1 len1 ErrorLevel msg Nothing spans notes

emitLeak :: (LockKey, Site, Maybe Site) -> State [Diagnostic CimplePos] ()
emitLeak (lk, s, mRet) = do
    let (pos, len) = getDiagnosticInfo (siteFile s) (siteLex s)
        msg = "lock" <+> backticks (renderLock lk) <+> "acquired in" <+> backticks (pretty (siteFn s))
              <+> "is not released on all exit paths"
        span1 = DiagnosticSpan pos len ["acquired here"]
        retSpans = case mRet of
            Just rs ->
                let (rpos, rlen) = getDiagnosticInfo (siteFile rs) (siteLex rs)
                in [DiagnosticSpan rpos rlen ["returns while still holding" <+> backticks (renderLock lk)]]
            Nothing -> []
    warnRich $ Diagnostic pos len ErrorLevel msg Nothing (span1 : retSpans) []

analyse :: [(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos]
analyse tus = reverse $ State.execState emit []
  where
    fns      = definitions tus
    types    = structs tus
    getters  = inferGetters types fns
    ftargets = fieldTargets tus

    calleesWithIndirect fn = callees fn ++
        [ t
        | Fix (FunctionCall callee _) <- fnNodes fn
        , Just ts <- [callTargets types ftargets fn callee]
        , t <- case ts of
            Only s     -> Set.toList s
            Anything s -> Set.toList s
        ]

    -- Compute summaries and leaks bottom-up over the call graph.
    results = bottomUp calleesWithIndirect addSummary (\m f -> fst <$> Map.lookup (fnName f) m) fns Map.empty
      where
        addSummary acc fn =
            let summaries = Map.map fst acc
            in Map.insert (fnName fn) (analyseFunction types getters ftargets summaries fn) acc

    globalEdges = Map.unions (map (sumEdges . fst) (Map.elems results))
    cycles = findCycles globalEdges
    leaks = concatMap snd (Map.elems results)

    emit = do
        mapM_ emitCycle cycles
        mapM_ emitLeak (List.nubBy (\(a, b, _) (c, d, _) -> a == c && siteFn b == siteFn d) leaks)

descr :: ([(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos], (Text, Text))
descr = (analyse, ("lock-order", Text.unlines
    [ "Checks for POSIX lock-order cycles (AB-BA deadlocks) and locks not released"
    , "on all exit paths of a function."
    , ""
    , "**Reason:** acquiring two locks in opposite orders on different threads can"
    , "deadlock, and forgetting to unlock on an error return leaves the mutex held"
    , "forever."
    ]))

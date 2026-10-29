{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
module Tokstyle.Linter.LockDiscipline (descr) where

import           Control.Monad.State.Strict                (State)
import qualified Control.Monad.State.Strict                as State
import           Data.Fix                                  (Fix (..), foldFix)
import qualified Data.List                                 as List
import           Data.Map.Strict                           (Map)
import qualified Data.Map.Strict                           as Map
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
                                                            HasDiagnosticInfo (..),
                                                            warnRich)
import           Prettyprinter                             (pretty, (<+>))
import           Tokstyle.Analysis.AccessPath              (AccessPath (..))
import           Tokstyle.Analysis.Dataflow                (Dataflow (..),
                                                            solve)
import           Tokstyle.Cimple.Analysis.CFG              (EdgeType (..),
                                                            Node (..),
                                                            NodeKind (..))
import           Tokstyle.Cimple.Analysis.FunctionPointers (fieldTargets)
import           Tokstyle.Cimple.Analysis.Functions
import           Tokstyle.Cimple.Analysis.Threads
import           Tokstyle.Cimple.Analysis.Types
import           Tokstyle.Common                           (backticks)


-- | The tags in a doc comment.
docTags :: C.Comment (Lexeme Text) -> [C.CommentF (Lexeme Text) ()]
docTags = foldFix $ \c -> (() <$ c) : concat c

-- | The field guarding each guarded field, by struct.
guards :: [(FilePath, [C.Node (Lexeme Text)])] -> Map Text (Map Text Text)
guards tus = Map.fromListWith Map.union
    [ (name, Map.fromList fields)
    | (_, nodes) <- tus, node <- nodes, Fix n <- universe node
    , (name, members) <- case n of
        Struct (L _ _ s) ms                     -> [(s, ms)]
        Typedef (Fix (Struct _ ms)) (L _ _ s) _ -> [(s, ms)]
        _                                       -> []
    , let fields =
            [ (f, g)
            | Fix (Commented (Fix (CommentInfo doc)) (Fix (MemberDecl (Fix (VarDecl _ (L _ _ f) _)) _))) <- concatMap memberNodes members
            , C.DocGuardedBy (L _ _ g) <- docTags doc ]
    , not (null fields)
    ]
  where
    memberNodes n@(Fix node) = case node of
        Group ns             -> concatMap memberNodes ns
        PreprocIf _ ns e     -> concatMap memberNodes ns ++ memberNodes e
        PreprocIfdef _ ns e  -> concatMap memberNodes ns ++ memberNodes e
        PreprocIfndef _ ns e -> concatMap memberNodes ns ++ memberNodes e
        PreprocElif _ ns e   -> concatMap memberNodes ns ++ memberNodes e
        PreprocElse ns       -> concatMap memberNodes ns
        _                    -> [n]

-- | The locks each function requires its callers to hold: a parameter, and
-- the field of what it points to that is the lock.
requirements :: [(FilePath, [C.Node (Lexeme Text)])] -> Map Text [(Text, Text)]
requirements tus = Map.fromListWith (++)
    [ (name, [(p, f)])
    | (_, nodes) <- tus, node <- nodes
    , Fix (Commented (Fix (CommentInfo doc)) target) <- universe node
    , Just name <- [declared target]
    , C.DocRequires (L _ _ p) (L _ _ f) <- docTags doc ]
  where
    declared (Fix node) = case node of
        FunctionDecl _ proto   -> protoName proto
        FunctionDefn _ proto _ -> protoName proto
        AttrPrintf _ _ inner   -> declared inner
        AttrAllocSize _ inner  -> declared inner
        NonNull _ _ inner      -> declared inner
        Commented _ inner      -> declared inner
        _                      -> Nothing
    protoName = \case
        Fix (FunctionPrototype _ (L _ _ name) _) -> Just name
        _                                        -> Nothing

paramNames :: [(FilePath, [C.Node (Lexeme Text)])] -> Map Text [Text]
paramNames tus = Map.fromList
    [ (name, [ p | Fix (VarDecl _ (L _ _ p) _) <- params ])
    | (_, nodes) <- tus, node <- nodes
    , Fix (FunctionPrototype _ (L _ _ name) params) <- universe node ]

-- | The functions that may run on any thread: the roots and everything they
-- call.
anyThreadFunctions :: [(FilePath, [C.Node (Lexeme Text)])] -> Structs -> Map Text Function -> Set Text
anyThreadFunctions tus types defined = go Set.empty (map fst (roots (anyThread tus) types targets (paramTypes tus) defined))
  where
    targets = fieldTargets tus
    go seen [] = seen
    go seen (f : rest)
        | f `Set.member` seen = go seen rest
        | otherwise = case Map.lookup f defined of
            Nothing -> go seen rest
            Just fn -> go (Set.insert f seen) (rest ++ [ g | Direct g <- callsIn types targets fn ])

pathOf :: C.Node (Lexeme Text) -> Maybe AccessPath
pathOf e = case bare e of
    Fix (UnaryExpr UopAddress x) -> accessPath x
    _                            -> accessPath e

-- | A call site: the function called, the path each argument names, and the
-- locks held there.
data Site = Site Text [Maybe AccessPath] (Set AccessPath)

-- | A path with what one path starts with replaced by another.
rebase :: AccessPath -> AccessPath -> AccessPath -> Maybe AccessPath
rebase from to p
    | p == from = Just to
    | otherwise = case p of
        PathField q f -> (`PathField` f) <$> rebase from to q
        PathIndex q i -> (`PathIndex` i) <$> rebase from to q
        PathDeref q   -> PathDeref <$> rebase from to q
        _             -> Nothing

data Finding
    = Unguarded (Lexeme Text) Bool AccessPath AccessPath
    -- ^ An access, whether it's a write, the path accessed, and the lock that
    -- guards the path.
    | Unheld (Lexeme Text) Text AccessPath
    -- ^ A call to a function without the lock it requires.
    deriving (Eq, Ord)

data Program = Program
    { progGuards   :: Map Text (Map Text Text)
    , progRequires :: Map Text [(Text, Text)]
    , progParams   :: Map Text [Text]
    , progTypes    :: Structs
    , progAny      :: Set Text
    -- ^ The functions that may run on any thread.
    , progRoots    :: Set Text
    -- ^ Those that may be called on any thread from outside the program.
    }

-- | Locks taken, locks just made, and locals just allocated. A function owns
-- locks and memory it made until stored anywhere but in a local.
data Held = Held
    { heldLocks :: Set AccessPath
    , madeLocks :: Set AccessPath
    , ownLocals :: Set String
    } deriving (Eq)

meetHeld :: Held -> Held -> Held
meetHeld (Held a b c) (Held d e f) = Held (Set.intersection a d) (Set.intersection b e) (Set.intersection c f)

-- | Find the issues and call sites in a function, given whether it runs on any
-- thread and which locks are held on entry.
analyseFunction :: Program -> Bool -> Set AccessPath -> Function -> ([Finding], [Site])
analyseFunction prog strict entryHeld fn = (concat (map fst evaluated), concat (map snd evaluated))
  where
    evaluated =
        [ (found, sites)
        | (n, held) <- Map.toList result
        , let (_, found, sites) = List.foldl' (flip go) (held, [], []) (nodeExprs n)
        ]
    (entry, cfg) = fnCFG fn
    typeOf = typeIn (progTypes prog) fn
    pathType = \case
        PathVar v     -> Map.lookup (Text.pack v) (fnTypes fn)
        PathField p m -> pathType p >>= structName >>= (`Map.lookup` progTypes prog) >>= Map.lookup (Text.pack m)
        PathDeref p   -> pathType p
        PathIndex p _ -> pathType p
        _             -> Nothing
    initialLocks = Set.union entryHeld $ Set.fromList
        [ PathField (PathDeref (PathVar (Text.unpack p))) (Text.unpack f)
        | (p, f) <- Map.findWithDefault [] (fnName fn) (progRequires prog) ]
    -- Locals that always alias one path, mapped to that path.
    aliases = Map.fromList
        [ (v, p) | (v, Just ini) <- fnDecls fn
                 , Map.notMember v (fnAssigned fn)
                 , Just p <- [pathOf ini], rootOf p /= Just v ]
    pathIn e = expand (10 :: Int) <$> pathOf e
    expand 0 p = p
    expand k p = case rootOf p of
        Just v | Just a <- Map.lookup v aliases, Just p' <- rebase (PathVar v) a p -> expand (k - 1) p'
        _ -> p
    allocates e = case bare e of
        Fix (FunctionCall callee _) | L _ _ g <- calleeLexeme callee -> g `Map.member` allocators
        _ -> False

    go (Fix node) acc@(held, found, sites) = case node of
        FunctionCall callee args ->
            let (held', found', sites') = List.foldl' (flip go) (go callee acc) args
                L _ _ g = calleeLexeme callee
                locks = Set.union (heldLocks held') (madeLocks held')
                lockArg = case args of
                    (a : _) -> pathIn a
                    []      -> Nothing
                unheld = [ Unheld (calleeLexeme callee) g lock
                         | (p, f) <- Map.findWithDefault [] g (progRequires prog)
                         , Just i <- [List.elemIndex p (Map.findWithDefault [] g (progParams prog))]
                         , (a : _) <- [drop i args], Just ap <- [pathIn a]
                         , let lock = PathField (PathDeref ap) (Text.unpack f)
                         , lock `Set.notMember` locks ]
                held'' = case lockArg of
                    Just p | g == "pthread_mutex_lock" -> held' { heldLocks = Set.insert p (heldLocks held') }
                           -- No other thread can hold a lock just made.
                           | g `elem` ["pthread_mutex_init", "create_recursive_mutex"] -> held' { madeLocks = Set.insert p (madeLocks held') }
                           | g `elem` ["pthread_mutex_unlock", "pthread_mutex_destroy"] ->
                               held' { heldLocks = Set.delete p (heldLocks held'), madeLocks = Set.delete p (madeLocks held') }
                    _ -> held'
            in (held'', found' ++ unheld, Site g (map pathIn args) locks : sites')
        AssignExpr l _ r ->
            let (held', found', sites') = go r acc
                (held'', found'', sites'') = access True l (held', found', sites')
            in (assign l r held'', found'', sites'')
        UnaryExpr op x | op `elem` [UopIncr, UopDecr] -> access True x acc
        PointerAccess{} -> access False (Fix node) acc
        MemberAccess{} -> access False (Fix node) acc
        _ -> List.foldl' (flip go) (held, found, sites) (foldr (:) [] node)

    -- An access to a field, and then the reads in its base expression.
    access isWrite e@(Fix node) acc = case node of
        PointerAccess base (L _ _ f) -> check isWrite e base f PathDeref (go base acc)
        MemberAccess base (L _ _ f)  -> check isWrite e base f id (go base acc)
        _                            -> go e acc
    check isWrite e base f through (held, found, sites) =
        case (typeOf base >>= structName, pathIn base) of
            (Just s, Just bp) | Just g <- Map.lookup s (progGuards prog) >>= Map.lookup f
                              , isWrite || strict, not (own held (through bp)) ->
                let at = case e of
                        Fix (PointerAccess _ l) -> l
                        Fix (MemberAccess _ l)  -> l
                        _                       -> L (C.AlexPn 0 0 0) C.IdVar ""
                    sFields = Map.findWithDefault Map.empty s (progTypes prog)
                    heldAll = Set.union (heldLocks held) (madeLocks held)
                    sameStruct = Map.member g sFields
                    owners =
                        [ (ofld, owner)
                        | (ofld, fty) <- Map.toList sFields
                        , Just owner <- [structName fty]
                        , Map.member g (Map.findWithDefault Map.empty owner (progTypes prog)) ]
                    (isHeld, lock) = case owners of
                        (ofld, _) : _ | not sameStruct ->
                            let ownerStructs = Set.fromList (map snd owners)
                                hasOwnerLock heldLock = case heldLock of
                                    PathField p m | m == Text.unpack g ->
                                        maybe False (`Set.member` ownerStructs) (pathType p >>= structName)
                                    _ -> False
                                l = PathField (PathDeref (PathField (through bp) (Text.unpack ofld))) (Text.unpack g)
                            in (any hasOwnerLock (Set.toList heldAll), l)
                        _ ->
                            let l = PathField (through bp) (Text.unpack g)
                            in (l `Set.member` heldAll, l)
                in if isHeld
                   then (held, found, sites)
                   else (held, found ++ [Unguarded at isWrite (PathField (through bp) (Text.unpack f)) lock], sites)
            _ -> (held, found, sites)
    own held p = derefs p <= 1 && maybe False (`Set.member` ownLocals held) (rootOf p)
    derefs :: AccessPath -> Int
    derefs = \case
        PathDeref q   -> 1 + derefs q
        PathIndex q _ -> 1 + derefs q
        PathField q _ -> derefs q
        _             -> 0

    -- A local given a new value no longer names its old lock or memory. A value
    -- stored anywhere else no longer belongs to the function.
    assign l r held = case pathOf l of
        Just (PathVar v) ->
            let held' = forgetVar v held
            in if allocates r then held' { ownLocals = Set.insert v (ownLocals held') } else held'
        _ -> maybe held (`share` held) (stored r)
    -- The local that a value is or points into: the local itself, or the
    -- address of something in it.
    stored r = case bare r of
        Fix (UnaryExpr UopAddress x)     -> pathIn x >>= rootOf
        _ | Just (PathVar v) <- pathIn r -> Just v
        _                                -> Nothing
    forgetVar v (Held a b c) = Held (dropRoot v a) (dropRoot v b) (Set.delete v c)
    share v held = held { madeLocks = dropRoot v (madeLocks held), ownLocals = Set.delete v (ownLocals held) }
    dropRoot v = Set.filter (\p -> rootOf p /= Just v)

    step n held = case n of
        Node _ (StmtNode (Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) ini))) ->
            let held' = first (List.foldl' (flip go) (forgetVar (Text.unpack v) held, [], []) (nodeExprs n))
            in if maybe False allocates ini then held' { ownLocals = Set.insert (Text.unpack v) (ownLocals held') } else held'
        _ -> first (List.foldl' (flip go) (held, [], []) (nodeExprs n))
    first (x, _, _) = x
    edge n e held = case n of
        Node _ (BranchNode cond) -> case trylock cond of
            Just (p, heldOn) | heldOn == e -> held { heldLocks = Set.insert p (heldLocks held) }
            _                              -> held
        _ -> held
    -- Find the lock a branch condition tries to take, and the edge where the
    -- lock is held.
    trylock cond = case unFix' (strip cond) of
        UnaryExpr UopNot x | Just p <- tried x -> Just (p, TrueBranch)
        BinaryExpr x op r | Just p <- tried x, intLit r == Just 0 -> case op of
            BopEq -> Just (p, TrueBranch)
            BopNe -> Just (p, FalseBranch)
            _     -> Nothing
        _ | Just p <- tried cond -> Just (p, FalseBranch)
        _ -> Nothing
    tried x = case unFix' (strip x) of
        FunctionCall callee (a : _) | L _ _ "pthread_mutex_trylock" <- calleeLexeme callee -> pathIn a
        _ -> Nothing

    result = solve entry cfg Dataflow
        { transfer     = step
        , edgeTransfer = edge
        , merge        = meetHeld
        , initial      = Held initialLocks Set.empty Set.empty
        }

-- | For each function and whether it runs on any thread, the locks held when it
-- is called. Functions others can call may get none. A static function gets the
-- locks that every call site holds, mapped to its parameters. Worked out from
-- none upwards, so cycles hold no more than shown.
entryLocks :: Program -> Map Text Function -> Map (Text, Bool) (Set AccessPath)
entryLocks prog defined = go (2 * Map.size defined + 2) outside
  where
    isStatic fn = case fnDefn fn of
        Fix (FunctionDefn C.Static _ _) -> True
        _                               -> False
    -- Functions used as values may be called from anywhere.
    valued = Set.fromList
        [ n | fn <- Map.elems defined, n <- valuesUsed (fnDefn fn), n `Map.member` defined ]
    outside = Map.fromList $
        [ ((n, False), Set.empty) | (n, fn) <- Map.toList defined, not (isStatic fn) || n `Set.member` valued ]
        ++ [ ((n, True), Set.empty)
           | (n, fn) <- Map.toList defined
           , n `Set.member` progRoots prog || (not (isStatic fn) && n `Set.member` progAny prog) ]
    go :: Int -> Map (Text, Bool) (Set AccessPath) -> Map (Text, Bool) (Set AccessPath)
    go 0 entries = entries
    go k entries =
        let sites = [ (strict, site)
                    | ((n, strict), held) <- Map.toList entries, Just fn <- [Map.lookup n defined]
                    , site <- snd (analyseFunction prog strict held fn) ]
            called = Map.fromListWith Set.intersection
                [ ((g, strict), mapped g args held)
                | (strict, Site g args held) <- sites, Just gfn <- [Map.lookup g defined], isStatic gfn ]
            next = Map.unionWith Set.intersection outside called
        in if next == entries then entries else go (k - 1) next
    mapped g args held = Set.fromList
        [ l'
        | (Just a, p) <- zip args (Map.findWithDefault [] g (progParams prog))
        , l <- Set.toList held
        , Just l' <- [rebase a (PathVar (Text.unpack p)) l] ]

analyse :: [(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos]
analyse tus
    | Map.null (progGuards prog) && Map.null (progRequires prog) = []
    | otherwise = reverse $ State.execState (mapM_ report findings) []
  where
    defined = Map.fromList [ (fnName f, f) | f <- definitions tus ]
    types = structs tus
    prog = Program (guards tus) (requirements tus) (paramNames tus) types (anyThreadFunctions tus types defined)
        (Set.fromList (map fst (roots (anyThread tus) types (fieldTargets tus) (paramTypes tus) defined)))
    findings = Set.toList . Set.fromList $
        [ (fnFile fn, fnName fn, x)
        | ((n, strict), held) <- Map.toList (entryLocks prog defined), Just fn <- [Map.lookup n defined]
        , x <- fst (analyseFunction prog strict held fn) ]

report :: (FilePath, Text, Finding) -> State [Diagnostic CimplePos] ()
report (file, name, finding) = case finding of
    Unguarded at isWrite p lock -> do
        let (pos, len) = getDiagnosticInfo file at
            how = if isWrite
                then "is written here"
                else "is read here, in" <+> backticks (pretty name) <+> "that may run on any thread,"
        warnRich $ Diagnostic pos len ErrorLevel
            (backticks (render p) <+> how <+> "without" <+> backticks (render lock) <> ", which guards it")
            Nothing [] []
    Unheld at g lock -> do
        let (pos, len) = getDiagnosticInfo file at
        warnRich $ Diagnostic pos len ErrorLevel
            (backticks (pretty g) <+> "requires" <+> backticks (render lock) <> ", which is not held here")
            Nothing [] []

descr :: ([(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos], (Text, Text))
descr = (analyse, ("lock-discipline", Text.unlines
    [ "Checks that fields tagged `@guarded_by lock` are written only with that"
    , "lock held, and read with it held where the code may run on any thread, and"
    , "that functions tagged `@requires(param, lock)` are called with the lock held."
    , ""
    , "Code that does not run on any thread runs on the thread that owns the"
    , "struct, which may read what only it writes. Memory a function has just"
    , "allocated, and what a lock it has just made guards, are its own until it"
    , "shares them."
    , ""
    , "**Reason:** another thread can change or free what an unlocked access reads"
    , "between its steps."
    ]))

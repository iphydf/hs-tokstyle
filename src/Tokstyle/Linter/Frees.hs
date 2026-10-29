{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
-- | What a function frees, followed through its body.
module Tokstyle.Linter.Frees (doubleFree) where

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
                                                     HasDiagnosticInfo (..),
                                                     IsPosition (..), warnRich)
import           Prettyprinter                      (pretty, (<+>))
import           Tokstyle.Analysis.AccessPath       (AccessPath (..),
                                                     isPathPrefixOf)
import           Tokstyle.Analysis.Dataflow         (Dataflow (..), solve)
import           Tokstyle.Cimple.Analysis.CFG       (EdgeType (..), Node (..),
                                                     NodeKind (..), isFatalCall)
import           Tokstyle.Cimple.Analysis.Functions
import           Tokstyle.Common                    (backticks)


data Summary = Summary
    { sumFrees  :: Map Text (Map Outcome (Set Int))
    -- ^ Freed arguments of each function, by reported outcome.
    , sumShapes :: Map Text Shape
    }

-- | The arguments a call frees, when it has one of these outcomes.
freedBy :: Summary -> Text -> [Outcome] -> [Int]
freedBy summary g outcomes = case Map.lookup g freers of
    Just i  -> [i]
    Nothing -> Set.toList . Set.unions $
        [ Map.findWithDefault Set.empty o byOutcome
        | Just byOutcome <- [Map.lookup g (sumFrees summary)], o <- outcomes ]

summarise :: [Function] -> Summary
summarise fns = bottomUp callees add look fns (Summary Map.empty shapes)
  where
    shapes = Map.fromList [ (fnName f, fnShape f) | f <- fns ]
    add s f = case snd (analyseFunction s f) of
        frees | Map.null frees -> s
              | otherwise      -> s { sumFrees = Map.insert (fnName f) frees (sumFrees s) }
    look s f = Map.lookup (fnName f) (sumFrees s)

-- | Facts on the paths to a point.
newtype Facts = Facts
    { freed :: Map AccessPath (Lexeme Text)
    -- ^ Paths that may be freed, with the call that freed each.
    } deriving (Eq)

joinFacts :: Facts -> Facts -> Facts
joinFacts (Facts a) (Facts b) = Facts (Map.union a b)

-- | A free, the path it frees, and an earlier free of that path.
data Finding = DoubleFree (Lexeme Text) AccessPath (Lexeme Text)
    deriving (Eq, Ord)

-- | Forget what is known about a path and everything under it, and for a
-- variable, the elements it indexes.
forget :: AccessPath -> Facts -> Facts
forget p (Facts f) = Facts (Map.filterWithKey keep f)
  where
    keep k _ = not (p `isPathPrefixOf` k) && not (indexedBy k)
    indexedBy k = case p of
        PathVar v -> any (elem (Text.pack v) . Text.split (not . isIdent) . Text.pack) (indices k)
        _         -> False
    isIdent c = c == '_' || c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` ['0'..'9']
    indices = \case
        PathIndex q i -> i : indices q
        PathField q _ -> indices q
        PathDeref q   -> indices q
        _             -> []

-- | Evaluate an expression: update the facts and add its findings, given the
-- known outcomes of some calls.
evalExpr :: Summary -> [(Lexeme Text, Outcome)] -> C.Node (Lexeme Text) -> (Facts, [Finding]) -> (Facts, [Finding])
evalExpr summary known = go
  where
    go (Fix node) acc = case node of
        AssignExpr l _ r ->
            let (facts, found) = go r acc
            in (maybe facts (`forget` facts) (accessPath l), found)
        UnaryExpr op x | op `elem` [UopIncr, UopDecr], Just p <- accessPath x ->
            let (facts, found) = go x acc in (forget p facts, found)
        -- Taking the address of a path means it may change through the pointer,
        -- so forget it.
        UnaryExpr UopAddress x | Just p <- accessPath x ->
            let (facts, found) = go x acc in (forget p facts, found)
        TernaryExpr c t f ->
            let (factsC, foundC) = go c acc
                (factsT, foundT) = go t (factsC, [])
                (factsF, foundF) = go f (factsC, [])
            in (joinFacts factsT factsF, foundC ++ foundT ++ foundF)
        FunctionCall callee args ->
            call callee args (List.foldl' (flip go) acc args)
        _ -> List.foldl' (flip go) acc (foldr (:) [] node)

    call callee args (facts, found) =
        let here@(L _ _ g) = calleeLexeme callee
            outcomes = case lookup here known of
                Just o  -> [o]
                Nothing -> [minBound .. maxBound]
            freedArgs = [ p | i <- freedBy summary g outcomes, (a : _) <- [drop i args], Just p <- [accessPath a] ]
            free (fs, found') p =
                let twice = [ DoubleFree here p at | Just at <- [Map.lookup p (freed fs)] ]
                    fs' = forget p fs
                in (fs' { freed = Map.insert p here (freed fs') }, found' ++ twice)
        in List.foldl' free (facts, found) freedArgs

-- | Find the double frees in a function, and the parameters it frees for each
-- outcome it reports.
analyseFunction :: Summary -> Function -> ([Finding], Map Outcome (Set Int))
analyseFunction summary fn = (findings, frees)
  where
    (entry, cfg) = fnCFG fn
    decls = fnDecls fn
    assigned = fnAssigned fn
    -- Locals that only hold enum constants. We follow their values.
    flagVars = Set.fromList
        [ v | (v, ini) <- decls
            , let given = maybe [] pure ini ++ Map.findWithDefault [] v assigned
            , not (null given), all (maybe False isEnumConst . constName) given ]

    -- We evaluate the condition of a branch on each edge out of it, knowing the
    -- outcomes it implies on that edge.
    run n facts = case n of
        Node _ BranchNode{} -> (facts, [])
        _ -> List.foldl' (flip (evalExpr summary [])) (declare n facts, []) (nodeExprs n)
    declare n facts = case n of
        Node _ (StmtNode (Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) _))) -> forget (PathVar (Text.unpack v)) facts
        _ -> facts
    onEdge cond e facts = evalExpr summary (knownOn cond e) cond (facts, [])

    setFlags n flags = List.foldl' setFlag flags $ case n of
        Node _ (StmtNode (Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) ini))) -> [(v, ini)]
        _ -> [ (v, Just r) | e <- nodeExprs n, Fix (AssignExpr (Fix (VarExpr (L _ _ v))) _ r) <- universe e ]
    setFlag flags (v, ini)
        | name `Set.member` flagVars, Just c <- ini >>= constName = Map.insert name c flags
        | otherwise = Map.delete name flags
      where name = Text.unpack v

    -- The facts on the paths to a point are kept by the values the flags
    -- have on them. No entries means no path gets there.
    step n st = Map.fromListWith joinFacts
        [ (setFlags n flags, fst (run n facts)) | (flags, facts) <- Map.toList st ]

    edge n e st = case n of
        Node _ (BranchNode cond) ->
            Map.map (fst . onEdge cond e) (Map.filterWithKey (\flags _ -> flagHolds flags cond e) st)
        _ -> st
    -- Outcomes of calls that a branch condition implies on one edge.
    knownOn cond e = case (unFix' (strip cond), e) of
        (BinaryExpr l BopAnd r, TrueBranch) -> knownOn l e ++ knownOn r e
        (BinaryExpr l BopOr r, FalseBranch) -> knownOn l e ++ knownOn r e
        _ -> case (branchOn (sumShapes summary) cond, e) of
            (Just (l, o), TrueBranch)  -> [(l, o)]
            (Just (l, o), FalseBranch) -> [(l, if o == Success then Failure else Success)]
            _                          -> []

    result = solve entry cfg Dataflow
        { transfer     = step
        , edgeTransfer = edge
        , merge        = Map.unionWith joinFacts
        , initial      = Map.singleton Map.empty (Facts Map.empty)
        }

    findings = Set.toList . Set.fromList $ concat
        [ found
        | (n, st) <- Map.toList result
        , (flags, facts) <- Map.toList st
        , found <- case n of
            Node _ (BranchNode cond) ->
                [ snd (onEdge cond e facts) | (e, _) <- Map.findWithDefault [] n cfg, flagHolds flags cond e ]
            _ -> [snd (run n facts)]
        ]

    frees = Map.fromListWith Set.union
        [ (o, Set.fromList [ i | PathVar v <- Map.keys (freed after), Just i <- [List.elemIndex (Text.pack v) (fnParams fn)] ])
        | (n, edges) <- Map.toList cfg
        , any (isExit . snd) edges
        , not (aborts n)
        , Just st <- [Map.lookup n result]
        , facts <- Map.elems st
        , let after = fst (run n facts)
        , o <- case n of
            Node _ (StmtNode (Fix (Return e))) -> returnOutcomes (fnShape fn) e
            _                                  -> [Success]
        ]
    isExit (Node _ ExitNode) = True
    isExit _                 = False
    aborts (Node _ (StmtNode s)) = isFatalCall s
    aborts _                     = False

analyse :: [(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos]
analyse tus = reverse $ State.execState (mapM_ report findings) []
  where
    fns = definitions tus
    summary = summarise fns
    findings = [ (fnFile f, x) | f <- fns, x <- fst (analyseFunction summary f) ]

report :: (FilePath, Finding) -> State [Diagnostic CimplePos] ()
report (file, DoubleFree here p at) = do
    let (pos, len) = getDiagnosticInfo file here
        (atPos, _) = getDiagnosticInfo file at
    warnRich $ Diagnostic pos len ErrorLevel
        (backticks (render p) <+> "is freed here, and may already be freed at line" <+> pretty (posLine atPos))
        Nothing [] []

doubleFree :: ([(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos], (Text, Text))
doubleFree = (analyse, ("double-free", Text.unlines
    [ "Checks that nothing is freed again where it may already be freed."
    , ""
    , "**Reason:** the second free corrupts the allocator's bookkeeping, or frees"
    , "memory that was allocated again in the meantime."
    ]))

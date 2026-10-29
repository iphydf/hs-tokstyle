{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.Cimple.Analysis.CFG
    ( Node (..)
    , NodeKind (..)
    , EdgeType (..)
    , Edge
    , CFG
    , fromFunction
    , fromLoopBody
    , getFuncName
    , isFatalCall
    ) where

import           Control.Monad        (foldM_, forM, unless)
import           Control.Monad.Reader
import           Control.Monad.State
import           Data.Fix             (Fix (..), unFix)
import           Data.Map.Strict      (Map)
import qualified Data.Map.Strict      as Map
import           Data.Text            (Text)
import           Language.Cimple      (Lexeme (..), NodeF (..))
import qualified Language.Cimple      as C

-- | A node in the Control Flow Graph.
data Node = Node Int NodeKind
    deriving (Show)

data NodeKind
    = EntryNode
    | ExitNode
    | StmtNode (C.Node (Lexeme Text))
    | BranchNode (C.Node (Lexeme Text))
    deriving (Show)

instance Eq Node where
    (Node a _) == (Node b _) = a == b

instance Ord Node where
    compare (Node a _) (Node b _) = compare a b

-- | The type of transition between nodes.
data EdgeType
    = Unconditional
    | TrueBranch
    | FalseBranch
    | CaseBranch (C.Node (Lexeme Text))
    | DefaultBranch
    deriving (Show)

instance Eq EdgeType where
    Unconditional == Unconditional = True
    TrueBranch == TrueBranch       = True
    FalseBranch == FalseBranch     = True
    DefaultBranch == DefaultBranch = True
    CaseBranch _ == CaseBranch _   = True
    _ == _                         = False

type Edge = (EdgeType, Node)
type CFG = Map Node [Edge]

data BuildEnv = BuildEnv
    { envBreak    :: Maybe Node
    , envContinue :: Maybe Node
    , envReturn   :: Node
    , envLabels   :: Map Text Node
    }

data BuildState = BuildState
    { stateNextId :: Int
    , stateEdges  :: CFG
    }

type BuildM = ReaderT BuildEnv (State BuildState)

newNodeState :: NodeKind -> State BuildState Node
newNodeState nk = do
    i <- gets stateNextId
    modify $ \s -> s { stateNextId = i + 1 }
    return $ Node i nk

newNode :: NodeKind -> BuildM Node
newNode = lift . newNodeState

getFuncName :: C.Node (Lexeme Text) -> Maybe Text
getFuncName (Fix (C.VarExpr (C.L _ _ name)))               = Just name
getFuncName (Fix (C.LiteralExpr C.ConstId (C.L _ _ name))) = Just name
getFuncName (Fix (C.ParenExpr e))                          = getFuncName e
getFuncName _                                              = Nothing

-- | True if a call or expression terminates the process (never returns).
isFatalCall :: C.Node (Lexeme Text) -> Bool
isFatalCall (Fix node) = case node of
    C.ExprStmt e -> isFatalCall e
    C.FunctionCall f _ -> case getFuncName f of
        Just "abort"        -> True
        Just "exit"         -> True
        Just "LOGGER_FATAL" -> True
        Just "logger_abort" -> True
        _                   -> False
    _ -> False

isTerminating :: C.Node (Lexeme Text) -> Bool
isTerminating node@(Fix n) = case n of
    C.Return _   -> True
    C.Break      -> True
    C.Continue   -> True
    C.Goto _     -> True
    C.ExprStmt e -> isTerminating e
    _            -> isFatalCall node

addEdgeM :: Node -> EdgeType -> Node -> State BuildState ()
addEdgeM from et to = modify $ \s ->
    s { stateEdges = Map.insertWith (++) from [(et, to)] (stateEdges s) }

-- | Build a CFG from a function definition.
fromFunction :: C.Node (Lexeme Text) -> (Node, CFG)
fromFunction (Fix (FunctionDefn _ _ body)) =
    let (exitNode, s0) = runState (newNodeState ExitNode) (BuildState 0 Map.empty)
        (entryNode, s1) = runState (newNodeState EntryNode) s0
        (labels, s2) = runState (execStateT (collectLabels body) Map.empty) s1
        env = BuildEnv Nothing Nothing exitNode labels
        (actualEntry, s3) = runState (runReaderT (buildStmt body exitNode) env) s2
        (_, s4) = runState (addEdgeM entryNode Unconditional actualEntry) s3
    in (entryNode, stateEdges s4)
fromFunction _ = (Node 0 ExitNode, Map.empty)

-- | Build a CFG for a loop body where normal completion and `continue` reach
-- the returned `stepNode` (with no back-edge) and `break` / `return` /
-- external `goto` exit to `ExitNode`.
fromLoopBody :: C.Node (Lexeme Text) -> (Node, Node, CFG)
fromLoopBody body =
    let (exitNode, s0) = runState (newNodeState ExitNode) (BuildState 0 Map.empty)
        (stepNode, s1) = runState (newNodeState (StmtNode (Fix (CompoundStmt [])))) s0
        (entryNode, s2) = runState (newNodeState EntryNode) s1
        (labels, s3) = runState (execStateT (collectLabels body) Map.empty) s2
        env = BuildEnv (Just exitNode) (Just stepNode) exitNode labels
        (actualEntry, s4) = runState (runReaderT (buildStmt body stepNode) env) s3
        (_, s5) = runState (addEdgeM entryNode Unconditional actualEntry) s4
    in (entryNode, stepNode, stateEdges s5)

collectLabels :: C.Node (Lexeme Text) -> StateT (Map Text Node) (State BuildState) ()
collectLabels (Fix node) = case node of
    Label (L _ _ name) body -> do
        node' <- lift $ newNodeState (StmtNode (Fix (CompoundStmt [])))
        modify $ Map.insert name node'
        collectLabels body
    CompoundStmt stmts -> mapM_ collectLabels stmts
    IfStmt _ t e -> collectLabels t >> maybe (return ()) collectLabels e
    WhileStmt _ body -> collectLabels body
    DoWhileStmt body _ -> collectLabels body
    ForStmt _ _ _ body -> collectLabels body
    SwitchStmt _ cases -> mapM_ collectLabels cases
    Case _ body -> collectLabels body
    Default body -> collectLabels body
    PreprocIf _ stmts next -> mapM_ collectLabels stmts >> collectLabels next
    PreprocIfdef _ stmts next -> mapM_ collectLabels stmts >> collectLabels next
    PreprocIfndef _ stmts next -> mapM_ collectLabels stmts >> collectLabels next
    PreprocElif _ stmts next -> mapM_ collectLabels stmts >> collectLabels next
    PreprocElse stmts -> mapM_ collectLabels stmts
    PreprocScopedDefine _ stmts _ -> mapM_ collectLabels stmts
    _ -> return ()

buildStmt :: C.Node (Lexeme Text) -> Node -> BuildM Node
buildStmt (Fix node) next = case node of
    CompoundStmt stmts -> buildStmts stmts next

    IfStmt cond thenBranch elseBranchM -> do
        node' <- newNode (BranchNode cond)
        tEntry <- buildStmt thenBranch next
        eEntry <- case elseBranchM of
            Just e  -> buildStmt e next
            Nothing -> return next
        lift $ addEdgeM node' TrueBranch tEntry
        lift $ addEdgeM node' FalseBranch eEntry
        return node'

    WhileStmt cond body -> do
        node' <- newNode (BranchNode cond)
        bEntry <- local (\env -> env { envBreak = Just next, envContinue = Just node' }) $
            buildStmt body node'
        lift $ addEdgeM node' TrueBranch bEntry
        lift $ addEdgeM node' FalseBranch next
        return node'

    DoWhileStmt body cond -> do
        condNode <- newNode (BranchNode cond)
        bEntry <- local (\env -> env { envBreak = Just next, envContinue = Just condNode }) $
            buildStmt body condNode
        lift $ addEdgeM condNode TrueBranch bEntry
        lift $ addEdgeM condNode FalseBranch next
        return bEntry

    ForStmt init' cond step body -> do
        condNode <- newNode (BranchNode cond)
        stepNode <- newNode (StmtNode step)
        lift $ addEdgeM stepNode Unconditional condNode

        bEntry <- local (\env -> env { envBreak = Just next, envContinue = Just stepNode }) $
            buildStmt body stepNode
        lift $ addEdgeM condNode TrueBranch bEntry
        lift $ addEdgeM condNode FalseBranch next

        initEntry <- buildStmt init' condNode
        return initEntry

    Break -> do
        node' <- newNode (StmtNode (Fix node))
        asks envBreak >>= \case
            Just target -> lift $ addEdgeM node' Unconditional target
            Nothing     -> return ()
        return node'

    Continue -> do
        node' <- newNode (StmtNode (Fix node))
        asks envContinue >>= \case
            Just target -> lift $ addEdgeM node' Unconditional target
            Nothing     -> return ()
        return node'

    Return _ -> do
        node' <- newNode (StmtNode (Fix node))
        retNode <- asks envReturn
        lift $ addEdgeM node' Unconditional retNode
        return node'

    Goto (L _ _ name) -> do
        node' <- newNode (StmtNode (Fix node))
        asks (Map.lookup name . envLabels) >>= \case
            Just target -> lift $ addEdgeM node' Unconditional target
            Nothing     -> return ()
        return node'

    Label (L _ _ name) body -> do
        node' <- asks (Map.findWithDefault (error "label missing") name . envLabels)
        bEntry <- buildStmt body next
        lift $ addEdgeM node' Unconditional bEntry
        return node'

    SwitchStmt expr cases -> do
        node' <- newNode (BranchNode expr)
        buildCases cases node' next
        return node'

    ExprStmt e -> do
        node' <- newNode (StmtNode (Fix node))
        if isTerminating e
            then do
                retNode <- asks envReturn
                lift $ addEdgeM node' Unconditional retNode
            else lift $ addEdgeM node' Unconditional next
        return node'

    VarDeclStmt _ _ -> do
        node' <- newNode (StmtNode (Fix node))
        lift $ addEdgeM node' Unconditional next
        return node'

    VLA {} -> do
        node' <- newNode (StmtNode (Fix node))
        lift $ addEdgeM node' Unconditional next
        return node'

    PreprocIf cond stmts nextBranch ->
        buildPreprocBranch cond stmts nextBranch next

    PreprocIfdef cond stmts nextBranch ->
        buildPreprocBranch (Fix $ VarExpr cond) stmts nextBranch next

    PreprocIfndef cond stmts nextBranch -> do
        node' <- newNode (BranchNode (Fix $ VarExpr cond))
        tEntry <- buildStmts stmts next
        eEntry <- buildStmt nextBranch next
        lift $ addEdgeM node' FalseBranch tEntry
        lift $ addEdgeM node' TrueBranch eEntry
        return node'

    PreprocElif cond stmts nextBranch ->
        buildPreprocBranch cond stmts nextBranch next

    PreprocElse stmts ->
        buildStmts stmts next

    PreprocScopedDefine _ stmts _ ->
        buildStmts stmts next

    _ -> do
        node' <- newNode (StmtNode (Fix node))
        lift $ addEdgeM node' Unconditional next
        return node'

buildStmts :: [C.Node (Lexeme Text)] -> Node -> BuildM Node
buildStmts [] next = return next
buildStmts (s:ss) next = do
    restEntry <- buildStmts ss next
    buildStmt s restEntry

buildCases :: [C.Node (Lexeme Text)] -> Node -> Node -> BuildM ()
buildCases cases switchNode next = do
    let parsed = map peelCaseHeaders cases
    caseEntries <- forM parsed $ \case
        ([], _) -> error "invalid switch case"
        (headers, body) -> do
            hNodes <- forM headers $ \edgeType -> do
                hNode <- newNode (StmtNode (Fix (CompoundStmt [])))
                lift $ addEdgeM switchNode edgeType hNode
                return hNode
            return (hNodes, body)

    let hasDefault = any (any isDefaultEdge . fst) parsed
    unless hasDefault $
        lift $ addEdgeM switchNode DefaultBranch next

    foldM_ (\nextCaseEntry (hNodes, body) -> do
        bodyEntry <- local (\env -> env { envBreak = Just next }) $
            buildStmt body nextCaseEntry
        mapM_ (\hNode -> lift $ addEdgeM hNode Unconditional bodyEntry) hNodes
        return bodyEntry
        ) next (reverse caseEntries)
  where
    isDefaultEdge DefaultBranch = True
    isDefaultEdge _             = False

    peelCaseHeaders (Fix (Case val inner)) =
        let (hs, b) = peelCaseHeaders inner
        in (CaseBranch val : hs, b)
    peelCaseHeaders (Fix (Default inner)) =
        let (hs, b) = peelCaseHeaders inner
        in (DefaultBranch : hs, b)
    peelCaseHeaders other = ([], other)

buildPreprocBranch :: C.Node (Lexeme Text) -> [C.Node (Lexeme Text)] -> C.Node (Lexeme Text) -> Node -> BuildM Node
buildPreprocBranch cond stmts nextBranch next = do
    node' <- newNode (BranchNode cond)
    tEntry <- buildStmts stmts next
    eEntry <- buildStmt nextBranch next
    lift $ addEdgeM node' TrueBranch tEntry
    lift $ addEdgeM node' FalseBranch eEntry
    return node'

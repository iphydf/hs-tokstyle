{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
{-# LANGUAGE TupleSections     #-}
-- | Finds forward loops `for (i = 0; i < s->count; ++i)` whose body removes
-- element `i` by shifting/swapping elements in `s` without decrementing `i` or
-- exiting the loop, silently skipping the next element.
module Tokstyle.Linter.LoopIndexSkip (descr) where

import           Control.Monad.State.Strict         (State)
import qualified Control.Monad.State.Strict         as State
import           Data.Fix                           (Fix (..))
import qualified Data.List                          as List
import           Data.Map.Strict                    (Map)
import qualified Data.Map.Strict                    as Map
import           Data.Maybe                         (listToMaybe)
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
                                                     NodeKind (..),
                                                     fromLoopBody, getFuncName)
import           Tokstyle.Cimple.Analysis.Functions (Function (..),
                                                     Outcome (..), Shape (..),
                                                     bare, bottomUp, branchOn,
                                                     calleeLexeme, callees,
                                                     definitions,
                                                     exprParamIndex, flipEdge,
                                                     intLit, isAlwaysFalse,
                                                     isAlwaysTrue, isNullLit,
                                                     nodeFirstLexeme, swapCmp,
                                                     universe)
import           Tokstyle.Cimple.Analysis.Types     (Structs, structName,
                                                     structs, typeIn)
import           Tokstyle.Common                    (backticks)


-- | A struct name and its element-count field, e.g. ("List", "count").
type CountField = (Text, Text)

-- | A remover function: (containerParamIdx, indexParamIdx, CountField).
type Remover = (Int, Int, CountField)
type Removers = Map Text (Set Remover)

-- | Extract `(baseExpr, (StructName, FieldName))` from `base->field` or `base.field`.
structFieldOf :: Structs -> Function -> C.Node (Lexeme Text)
              -> Maybe (C.Node (Lexeme Text), CountField)
structFieldOf types fn e = case bare e of
    Fix (PointerAccess base (L _ _ f)) -> do
        ty <- typeIn types fn base
        s <- structName ty
        pure (base, (s, f))
    Fix (MemberAccess base (L _ _ f)) -> do
        ty <- typeIn types fn base
        s <- structName ty
        pure (base, (s, f))
    _ -> Nothing

-- | Infer functions that remove an element at `idx` by shifting or swap-removing
-- elements in `s` and decrementing `s->count`.
inferRemovers :: Structs -> [Function] -> Removers
inferRemovers types fns =
    bottomUp callees addRem (\s f -> Map.lookup (fnName f) s) fns Map.empty
  where
    addRem acc fn =
        let allR = Set.union (directRemovers fn) (transRemovers acc fn)
        in if Set.null allR then acc else Map.insert (fnName fn) allR acc

    directRemovers fn =
        let nodes = fnNodes fn
            decs =
                [ (pIdx, cf)
                | node <- nodes
                , target <- case node of
                    Fix (UnaryExpr UopDecr e)                    -> [e]
                    Fix (AssignExpr e AopMinus r)
                        | intLit r == Just 1                     -> [e]
                    _                                            -> []
                , Just (base, cf) <- [structFieldOf types fn target]
                , Just pIdx <- [exprParamIndex fn base]
                ]
            shiftedIdxs = Set.fromList $ concatMap (shiftedIdxIn fn) nodes
        in Set.fromList
            [ (pIdx, iIdx, cf)
            | (pIdx, cf) <- decs
            , iIdx <- Set.toList shiftedIdxs
            , pIdx /= iIdx
            ]

    shiftedIdxIn fn = \case
        Fix (AssignExpr (Fix (ArrayAccess _ idxExpr)) AopEq rhs)
            | Just iIdx <- exprParamIndex fn idxExpr
            , not (null [ () | Fix ArrayAccess {} <- universe rhs ])
            -> [iIdx]
        Fix (FunctionCall callee (dst : _))
            | getFuncName callee == Just "memmove" ->
                [ iIdx
                | Fix (VarExpr (L _ _ v)) <- universe dst
                , Just iIdx <- [List.elemIndex v (fnParams fn)]
                ]
        _ -> []

    transRemovers acc fn = Set.fromList
        [ (pIdx, iIdx, cf)
        | Fix (FunctionCall callee args) <- fnNodes fn
        , Just name <- [getFuncName callee]
        , Just rs <- [Map.lookup name acc]
        , (cArg, iArg, cf) <- Set.toList rs
        , Just ca <- [listToMaybe (drop cArg args)]
        , Just ia <- [listToMaybe (drop iArg args)]
        , Just pIdx <- [exprParamIndex fn ca]
        , Just iIdx <- [exprParamIndex fn ia]
        ]

-- | Recognise a forward `for` loop header: `for (...; i < owner->count; ++i)`
-- returning `(idxVar, ownerVar, CountField)`.
forwardLoopInfo :: Structs -> Function -> C.Node (Lexeme Text) -> C.Node (Lexeme Text)
                -> Maybe (Text, Text, CountField)
forwardLoopInfo types fn cond step = do
    idxVar <- incrementedVar step
    (ownerVar, cf) <- upperBoundOf idxVar cond
    pure (idxVar, ownerVar, cf)
  where
    incrementedVar e = case bare e of
        Fix (UnaryExpr UopIncr (Fix (VarExpr (L _ _ v)))) -> Just v
        Fix (AssignExpr (Fix (VarExpr (L _ _ v))) AopPlus r)
            | intLit r == Just 1                          -> Just v
        _ -> Nothing

    upperBoundOf v e = case bare e of
        Fix (BinaryExpr l BopLt r) | isVar v l -> boundField r
        Fix (BinaryExpr l BopGt r) | isVar v r -> boundField l
        Fix (BinaryExpr l BopAnd r) ->
            maybe (upperBoundOf v r) Just (upperBoundOf v l)
        _ -> Nothing

    isVar v e = case bare e of
        Fix (VarExpr (L _ _ v')) -> v == v'
        _                        -> False

    boundField e = do
        (base, cf) <- structFieldOf types fn e
        case bare base of
            Fix (VarExpr (L _ _ owner)) -> Just (owner, cf)
            _                           -> Nothing

-- | Per-path loop dataflow state: remover call sites (keyed by source offset)
-- that ran without a subsequent `--i`, plus local variables holding the return
-- value of a fallible remover call.
data LoopState = LoopState
    { lsRemoved :: Map Int (Text, Lexeme Text)
    , lsVars    :: Map Text (Text, Lexeme Text)
    } deriving (Eq, Show)

emptyLoopState :: LoopState
emptyLoopState = LoopState Map.empty Map.empty

mergeLoopState :: Maybe LoopState -> Maybe LoopState -> Maybe LoopState
mergeLoopState Nothing s = s
mergeLoopState s Nothing = s
mergeLoopState (Just (LoopState r1 v1)) (Just (LoopState r2 v2)) =
    Just (LoopState (Map.union r1 r2) (Map.union v1 v2))

lexOffset :: Lexeme Text -> Int
lexOffset (L (C.AlexPn off _ _) _ _) = off

-- | Run CFG dataflow over a single forward loop body and flag any remover call
-- that can reach the loop increment (`stepNode`) without `--idxVar`.
checkLoop :: FilePath -> Removers -> Map Text Shape -> Text -> Text -> CountField
          -> Lexeme Text -> C.Node (Lexeme Text) -> State [Diagnostic CimplePos] ()
checkLoop file removers shapes idxVar ownerVar cf loopLx body =
    case Map.lookup stepNode states of
        Just (Just (LoopState rems vars)) ->
            let allSites = Map.union rems (Map.fromList [ (lexOffset lx, p) | p@(_, lx) <- Map.elems vars ])
            in mapM_ (uncurry emitRemover) (Map.elems allSites)
        _ -> pure ()
  where
    (entry, stepNode, cfg) = fromLoopBody body

    isDecrStmt stmt = any isDecr (universe stmt)
    isDecr = \case
        Fix (UnaryExpr UopDecr (Fix (VarExpr (L _ _ v)))) -> v == idxVar
        Fix (AssignExpr (Fix (VarExpr (L _ _ v))) AopMinus _) -> v == idxVar
        Fix (AssignExpr (Fix (VarExpr (L _ _ v))) AopEq
            (Fix (BinaryExpr (Fix (VarExpr (L _ _ v'))) BopMinus r)))
            | v == idxVar && v' == idxVar && intLit r == Just 1 -> True
        _ -> False

    matchingRemover node = listToMaybe
        [ (name, calleeLexeme callee)
        | Fix (FunctionCall callee args) <- universe node
        , Just name <- [getFuncName callee]
        , Just rs <- [Map.lookup name removers]
        , (cArg, iArg, cf') <- Set.toList rs
        , cf' == cf
        , Just ca <- [listToMaybe (drop cArg args)]
        , Just ia <- [listToMaybe (drop iArg args)]
        , isContainerVar ca
        , isIdxVar ia
        ]

    isContainerVar e = case bare e of
        Fix (UnaryExpr UopAddress inner) -> isContainerVar inner
        Fix (VarExpr (L _ _ v'))         -> ownerVar == v'
        _                                -> False

    isIdxVar e = case bare e of
        Fix (VarExpr (L _ _ v')) -> idxVar == v'
        _                        -> False

    removerAssign = \case
        Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) (Just rhs)) ->
            (v,) <$> directRemover rhs
        Fix (ExprStmt (Fix (AssignExpr (Fix (VarExpr (L _ _ v))) AopEq rhs))) ->
            (v,) <$> directRemover rhs
        _ -> Nothing
      where
        directRemover e = case bare e of
            call@(Fix FunctionCall {}) -> matchingRemover call
            _                          -> Nothing

    transferStmt stmt st
        | isDecrStmt stmt = emptyLoopState
        | Just (v, call) <- removerAssign stmt =
            st { lsVars = Map.insert v call (lsVars st) }
        | Just call@(_, lx) <- matchingRemover stmt =
            st { lsRemoved = Map.insert (lexOffset lx) call (lsRemoved st) }
        | otherwise = st

    -- Update `LoopState` along a branch edge `edge` of condition `cond`.
    applyCond edge cond st
        | isAlwaysFalse cond && edge == TrueBranch = Nothing
        | isAlwaysTrue cond && edge == FalseBranch = Nothing
        | otherwise = case bare cond of
            Fix (UnaryExpr UopNot inner) ->
                applyCond (flipEdge edge) inner st
            Fix (BinaryExpr l BopAnd r) -> case edge of
                TrueBranch  -> applyCond TrueBranch l st >>= applyCond TrueBranch r
                FalseBranch -> mergeLoopState
                    (applyCond FalseBranch l st)
                    (applyCond TrueBranch l st >>= applyCond FalseBranch r)
                _ -> Just st
            Fix (BinaryExpr l BopOr r) -> case edge of
                FalseBranch -> applyCond FalseBranch l st >>= applyCond FalseBranch r
                TrueBranch  -> mergeLoopState
                    (applyCond TrueBranch l st)
                    (applyCond FalseBranch l st >>= applyCond TrueBranch r)
                _ -> Just st
            _ -> Just (applyAtomic edge cond st)

    applyAtomic edge cond st = case condOutcome (lsVars st) cond of
        -- Direct fallible remover call in condition: record removal on success edge.
        Just (call@(_, lx), Nothing, succOnTrue) ->
            let succeeded = (edge == TrueBranch && succOnTrue)
                         || (edge == FalseBranch && not succOnTrue)
            in if succeeded
               then st { lsRemoved = Map.insert (lexOffset lx) call (lsRemoved st) }
               else st
        -- Pending local variable tested in condition: clear on failure edge.
        Just (_, Just v, succOnTrue) ->
            let failed = (edge == TrueBranch && not succOnTrue)
                      || (edge == FalseBranch && succOnTrue)
            in if failed
               then st { lsVars = Map.delete v (lsVars st) }
               else st
        -- Any other remover call embedded inside the condition.
        Nothing -> case matchingRemover cond of
            Just call@(_, lx) -> st { lsRemoved = Map.insert (lexOffset lx) call (lsRemoved st) }
            Nothing           -> st

    -- Recognise a fallible remover call (via `Functions.branchOn`) or a local
    -- variable bound to one, returning `(call, mVar, succeededOnTrueBranch)`.
    condOutcome vars cond = case branchOn shapes cond of
        Just (_, outcome)
            | Just call <- matchingRemover cond ->
                Just (call, Nothing, outcome == Success)
        _ -> varOutcome vars cond

    varOutcome vars e = case bare e of
        Fix (BinaryExpr l op r)
            | Just (v, call) <- varOf l, isNullLit r ->
                case op of
                    BopEq -> Just (call, Just v, False)
                    BopNe -> Just (call, Just v, True)
                    _     -> Nothing
            | Just (v, call) <- varOf r, isNullLit l ->
                case op of
                    BopEq -> Just (call, Just v, False)
                    BopNe -> Just (call, Just v, True)
                    _     -> Nothing
            | Just (v, call@(n, _)) <- varOf l, Just k <- intLit r ->
                cmpOutcome n call v op k
            | Just (v, call@(n, _)) <- varOf r, Just k <- intLit l ->
                cmpOutcome n call v (swapCmp op) k
        other -> do
            (v, call@(n, _)) <- varOf other
            let succOnTrue = case Map.lookup n shapes of
                    Just ZeroShape -> False
                    _              -> True
            pure (call, Just v, succOnTrue)
      where
        varOf x = case bare x of
            Fix (VarExpr (L _ _ v)) -> (v,) <$> Map.lookup v vars
            _                       -> Nothing
        cmpOutcome n call v op k = case (Map.findWithDefault BoolShape n shapes, op, k) of
            (ZeroShape, BopEq, 0) -> Just (call, Just v, True)
            (ZeroShape, BopNe, 0) -> Just (call, Just v, False)
            (BoolShape, BopNe, 0) -> Just (call, Just v, True)
            (BoolShape, BopEq, 0) -> Just (call, Just v, False)
            (_, BopGe, 0)         -> Just (call, Just v, True)
            (_, BopLt, 0)         -> Just (call, Just v, False)
            _                     -> Nothing

    problem = Dataflow
        { transfer = \case
            Node _ (StmtNode stmt) -> fmap (transferStmt stmt)
            _                      -> id
        , edgeTransfer = \node edge mst -> case (node, mst) of
            (Node _ (BranchNode cond), Just st) -> applyCond edge cond st
            _                                   -> mst
        , merge = mergeLoopState
        , initial = Just emptyLoopState
        }

    states = solve entry cfg problem

    emitRemover remName callLx = do
        let (cPos, cLen) = getDiagnosticInfo file callLx
            (lPos, lLen) = getDiagnosticInfo file loopLx
            msg = "removing element at" <+> backticks (pretty idxVar)
                  <+> "with" <+> backticks (pretty remName)
                  <+> "in a forward loop without decrementing"
                  <+> backticks (pretty idxVar)
                  <+> "skips the element shifted into its slot"
            spans =
                [ DiagnosticSpan lPos lLen ["forward loop increments" <+> backticks (pretty idxVar) <+> "here"]
                , DiagnosticSpan cPos cLen ["removes element at" <+> backticks (pretty idxVar) <+> "without `--" <> pretty idxVar <> "` or `break`"]
                ]
        warnRich $ Diagnostic cPos cLen ErrorLevel msg Nothing spans []

checkFunction :: Structs -> Removers -> Map Text Shape -> Function -> State [Diagnostic CimplePos] ()
checkFunction types removers shapes fn = sequence_
    [ checkLoop (fnFile fn) removers shapes idxVar ownerVar cf (nodeFirstLexeme step) body
    | Fix (ForStmt _ cond step body) <- fnNodes fn
    , Just (idxVar, ownerVar, cf) <- [forwardLoopInfo types fn cond step]
    ]

analyse :: [(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos]
analyse tus = reverse $ State.execState (mapM_ (checkFunction types removers shapes) fns) []
  where
    fns      = definitions tus
    types    = structs tus
    removers = inferRemovers types fns
    shapes   = Map.fromList [ (fnName f, fnShape f) | f <- fns ]

descr :: ([(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos], (Text, Text))
descr = (analyse, ("loop-index-skip", Text.unlines
    [ "Checks for forward loops `for (i = 0; i < s->count; ++i)` that remove"
    , "element `i` from `s` (shifting or swap-removing subsequent elements down)"
    , "without decrementing `i` or exiting the loop."
    , ""
    , "**Reason:** removing element `i` shifts another element into slot `i`;"
    , "incrementing `i` on the next iteration silently skips processing it."
    ]))

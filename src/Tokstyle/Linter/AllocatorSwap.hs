{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
module Tokstyle.Linter.AllocatorSwap (descr) where

import           Control.Applicative                ((<|>))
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
import           Language.Cimple                    (Lexeme (..), NodeF (..))
import qualified Language.Cimple                    as C
import           Language.Cimple.Diagnostics        (CimplePos, Diagnostic (..),
                                                     DiagnosticLevel (..),
                                                     HasDiagnosticInfo (..),
                                                     IsPosition (..), warnRich)
import           Prettyprinter                      (pretty, (<+>))
import           Tokstyle.Analysis.Dataflow         (Dataflow (..), solve)
import           Tokstyle.Cimple.Analysis.CFG       (Node (..), NodeKind (..))
import           Tokstyle.Cimple.Analysis.Functions
import           Tokstyle.Cimple.Analysis.Types     (Structs, structName,
                                                     structs, typeIn)
import           Tokstyle.Common                    (backticks)


-- | A @(struct, field)@ pair naming an allocator field.
type AllocField = (Text, Text)

-- | Allocator fields: pointers to a struct that freeing functions take next to
-- the pointer they free.
allocatorFields :: Structs -> [(FilePath, [C.Node (Lexeme Text)])] -> Set AllocField
allocatorFields types tus = Set.fromList
    [ (sname, fname)
    | (sname, fields) <- Map.toList types
    , (fname, ty) <- Map.toList fields
    , isPointer ty, Just s <- [structName ty], s `Set.member` allocatorTypes ]
  where
    allocatorTypes = Set.fromList
        [ s
        | (_, nodes) <- tus, node <- nodes
        , Fix (FunctionPrototype _ (L _ _ g) params) <- universe node
        , Just freed <- [Map.lookup g freers]
        , (i, Fix (VarDecl ty _ _)) <- zip [0 ..] params, i /= freed
        , Just s <- [structName ty] ]
    isPointer ty = not (null [ () | Fix (TyPointer _) <- universe ty ])

-- | Analyse one function given the allocator fields each callee sets on its
-- return value. Returns findings in the function and the allocator fields set
-- on objects it returns.
analyseFunction
    :: Structs
    -> Set AllocField
    -> Map Text (Set AllocField)
    -> Function
    -> ([(C.Node (Lexeme Text), Text, Lexeme Text)], Set AllocField)
analyseFunction types fields setting fn = (findings, returned)
  where
    (entry, cfg) = fnCFG fn

    setVar v mRhs facts = case bare <$> mRhs of
        Just (Fix (FunctionCall callee _)) ->
            let maker@(L _ _ g) = calleeLexeme callee
            in case Map.lookup g setting of
                Just fs | not (Set.null fs) ->
                    Map.insert v (Map.fromSet (const (Just maker)) fs) facts
                _ -> Map.delete v facts
        Just (Fix (VarExpr (L _ _ u))) ->
            case Map.lookup u facts of
                Just m  -> Map.insert v m facts
                Nothing -> Map.delete v facts
        _ -> Map.delete v facts

    evalExpr e@(Fix node) acc = case node of
        AssignExpr lhs _ rhs ->
            let (facts1, found1) = evalExpr rhs acc
            in case lhs of
                Fix (VarExpr (L _ _ v)) -> (setVar v (Just rhs) facts1, found1)
                Fix (PointerAccess base@(Fix (VarExpr (L _ _ v))) (L _ _ f))
                    | Just s <- typeIn types fn base >>= structName
                    , (s, f) `Set.member` fields ->
                        let found2 = case Map.lookup v facts1 >>= Map.lookup (s, f) of
                                Just (Just maker) -> found1 ++ [(e, v <> "->" <> f, maker)]
                                _                 -> found1
                            facts2 = Map.insertWith Map.union v (Map.singleton (s, f) Nothing) facts1
                        in (facts2, found2)
                _ -> evalExpr lhs (facts1, found1)
        _ -> List.foldl' (flip evalExpr) acc (foldr (:) [] node)

    evalNode n facts = case n of
        Node _ (StmtNode (Fix (VarDeclStmt (Fix (VarDecl _ (L _ _ v) _)) ini))) ->
            let (facts1, found1) = maybe (facts, []) (`evalExpr` (facts, [])) ini
            in (setVar v ini facts1, found1)
        _ -> List.foldl' (flip evalExpr) (facts, []) (nodeExprs n)

    result = solve entry cfg Dataflow
        { transfer     = \n facts -> fst (evalNode n facts)
        , edgeTransfer = \_ _ facts -> facts
        , merge        = Map.unionWith (Map.unionWith (<|>))
        , initial      = Map.empty
        }

    findings = concat [ snd (evalNode n facts) | (n, facts) <- Map.toList result ]

    returned = Set.unions
        [ case bare e of
            Fix (VarExpr (L _ _ v)) ->
                Map.keysSet (Map.findWithDefault Map.empty v facts')
            Fix (FunctionCall callee _) ->
                let L _ _ g = calleeLexeme callee
                in Map.findWithDefault Set.empty g setting
            _ -> Set.empty
        | (Node _ (StmtNode (Fix (Return (Just e)))), facts) <- Map.toList result
        , let (facts', _) = evalExpr e (facts, [])
        ]

analyse :: [(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos]
analyse tus = reverse $ State.execState (mapM_ report findings) []
  where
    types = structs tus
    fields = allocatorFields types tus
    fns = definitions tus
    setting = bottomUp callees add (\s f -> Map.lookup (fnName f) s) fns Map.empty
    add s f =
        let fs = snd (analyseFunction types fields s f)
        in if Set.null fs then s else Map.insert (fnName f) fs s
    findings =
        [ (fnFile fn, store, field, maker)
        | fn <- fns
        , (store, field, maker) <- fst (analyseFunction types fields setting fn) ]

report :: (FilePath, C.Node (Lexeme Text), Text, Lexeme Text) -> State [Diagnostic CimplePos] ()
report (file, store, field, maker@(L _ _ g)) = do
    let (pos, len) = getDiagnosticInfo file store
        (makerPos, _) = getDiagnosticInfo file maker
    warnRich $ Diagnostic pos len ErrorLevel
        (backticks (pretty field) <+> "is set here, but" <+> backticks (pretty g)
            <+> "at line" <+> pretty (posLine makerPos) <+> "already set it and may have allocated with it")
        Nothing [] []

descr :: ([(FilePath, [C.Node (Lexeme Text)])] -> [Diagnostic CimplePos], (Text, Text))
descr = (analyse, ("allocator-swap", Text.unlines
    [ "Checks that the allocator of an object is not replaced by code that got"
    , "the object from the function that set it."
    , ""
    , "**Reason:** that function may have allocated with the old allocator, and"
    , "what it allocated is then freed with the new one."
    ]))

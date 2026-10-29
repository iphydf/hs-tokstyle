{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
-- | Checks that secret buffers (variables or struct fields wiped with
-- `crypto_memzero` / `sodium_memzero`) are not compared with non-constant-time
-- `memcmp`.
module Tokstyle.C.Linter.SecretCompare (descr) where

import           Control.Monad                 (forM_)
import qualified Data.Map.Strict               as Map
import           Data.Maybe                    (mapMaybe)
import           Data.Set                      (Set)
import qualified Data.Set                      as Set
import           Data.Text                     (Text)
import qualified Data.Text                     as Text
import           Language.C.Analysis.SemRep    (CompTypeRef (..), FunDef (..),
                                                GlobalDecls (..),
                                                IdentDecl (..), Type (..),
                                                TypeDefRef (..), TypeName (..))
import           Language.C.Analysis.TravMonad (Trav)
import           Language.C.Analysis.TypeUtils (canonicalType)
import           Language.C.Data.Ident         (Ident (..), SUERef (..))
import           Language.C.Syntax.AST
import           Language.Cimple.Diagnostics   (DiagnosticSpan (..))
import           Prettyprinter                 (pretty, (<+>))
import           Tokstyle.C.Analysis.Syntax    (everyExpr, statExprs)
import           Tokstyle.C.Analysis.Types     (exprType)
import           Tokstyle.C.Analysis.Wipes     (wipers)
import           Tokstyle.C.Env                (DiagnosticLevel (..), Env,
                                                posAndLen, recordRichError)
import           Tokstyle.C.TravUtils          (backticks)


stripAddrCast :: CExpr -> CExpr
stripAddrCast = \case
    CUnary CAdrOp e _     -> stripAddrCast e
    CCast _ e _           -> stripAddrCast e
    CIndex e _ _          -> stripAddrCast e
    CBinary CAddOp l _ _  -> stripAddrCast l
    e                     -> e

structOf :: Type -> Maybe String
structOf = \case
    PtrType inner _ _ -> structOf inner
    ty@(TypeDefType (TypeDefRef (Ident s _ _) _ _) _ _) -> case canonicalType ty of
        DirectType (TyComp (CompTypeRef (NamedRef (Ident n _ _)) _ _)) _ _ -> Just n
        DirectType (TyComp (CompTypeRef (AnonymousRef _) _ _)) _ _         -> Just s
        PtrType inner _ _                                                  -> structOf inner
        _                                                                  -> Nothing
    ty -> case canonicalType ty of
        PtrType inner _ _                                                  -> structOf inner
        DirectType (TyComp (CompTypeRef (NamedRef (Ident s _ _)) _ _)) _ _ -> Just s
        DirectType (TyComp (CompTypeRef (AnonymousRef n) _ _)) _ _         -> Just ("<anon:" ++ show n ++ ">")
        _                                                                  -> Nothing

-- | Collect `(StructName, FieldName)` pairs wiped anywhere in the TU.
wipedFieldsIn :: [FunDef] -> Trav Env (Set (String, String))
wipedFieldsIn fds = do
    pairs <- mapM fieldOf [ arg | FunDef _ body _ <- fds
                                , e <- concatMap everyExpr (statExprs body)
                                , CCall (CVar (Ident f _ _) _) (arg : _) _ <- [e]
                                , f `elem` wipers ]
    pure (Set.fromList (mapMaybe id pairs))
  where
    fieldOf arg = case stripAddrCast arg of
        CMember base (Ident f _ _) _ _ -> do
            mty <- exprType base
            pure (mty >>= structOf >>= \s -> Just (s, f))
        _ -> pure Nothing

-- | Collect local variable names wiped in a single function.
wipedLocalsIn :: CStat -> Set String
wipedLocalsIn body = Set.fromList
    [ v
    | e <- concatMap everyExpr (statExprs body)
    , CCall (CVar (Ident f _ _) _) (arg : _) _ <- [e]
    , f `elem` wipers
    , CVar (Ident v _ _) _ <- [stripAddrCast arg]
    ]

-- | Check if an expression refers to a wiped local or a wiped struct field.
secretName :: Set (String, String) -> Set String -> CExpr -> Trav Env (Maybe String)
secretName secretFields secretLocals expr = case stripAddrCast expr of
    CVar (Ident v _ _) _ | v `Set.member` secretLocals -> pure (Just v)
    CMember base (Ident f _ _) _ _ -> do
        mty <- exprType base
        case mty >>= structOf of
            Just s | (s, f) `Set.member` secretFields -> pure (Just (s ++ "." ++ f))
            _                                         -> secretName secretFields secretLocals base
    _ -> pure Nothing

checkFunction :: Set (String, String) -> FunDef -> Trav Env ()
checkFunction secretFields (FunDef _ body _) = do
    let secretLocals = wipedLocalsIn body
        memcmps =
            [ (ni, a, b)
            | e <- concatMap everyExpr (statExprs body)
            , CCall (CVar (Ident "memcmp" _ _) _) (a : b : _) ni <- [e]
            ]
    forM_ memcmps $ \(ni, a, b) -> do
        sa <- secretName secretFields secretLocals a
        sb <- secretName secretFields secretLocals b
        forM_ (case (sa, sb) of (Just x, _) -> Just (x, annotation a); (_, Just y) -> Just (y, annotation b); _ -> Nothing) $
            \(name, argNi) -> do
                let (cPos, cLen) = posAndLen ni
                    (aPos, aLen) = posAndLen argNi
                recordRichError ni ErrorLevel
                    ("secret" <+> backticks (pretty name) <+> "compared with non-constant-time `memcmp`")
                    [ DiagnosticSpan cPos cLen ["use constant-time comparison instead of `memcmp`"]
                    , DiagnosticSpan aPos aLen ["wiped as secret material"]
                    ]
                    []

analyse :: GlobalDecls -> Trav Env ()
analyse (GlobalDecls objs _ _) = do
    let fds = [ fd | FunctionDef fd <- Map.elems objs ]
    secretFields <- wipedFieldsIn fds
    mapM_ (checkFunction secretFields) fds

descr :: (GlobalDecls -> Trav Env (), (Text, Text))
descr = (analyse, ("secret-compare", Text.unlines
    [ "Checks that variables and struct fields wiped with `crypto_memzero` or"
    , "`sodium_memzero` are not compared with non-constant-time `memcmp`."
    , ""
    , "**Reason:** `memcmp` short-circuits on the first differing byte, leaking"
    , "secret bytes (keys, passwords, MACs, cookies) via timing side channels."
    ]))

{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
-- | Finds the declared types of variables and fields.
module Tokstyle.Cimple.Analysis.Types
    ( Structs
    , structs
    , memberDecls
    , structName
    , callbackType
    , typeIn
    , bare
    ) where

import           Data.Fix                           (Fix (..))
import           Data.Map.Strict                    (Map)
import qualified Data.Map.Strict                    as Map
import           Data.Maybe                         (listToMaybe)
import           Data.Text                          (Text)
import           Language.Cimple                    (Lexeme (..), NodeF (..))
import qualified Language.Cimple                    as C
import           Tokstyle.Cimple.Analysis.Functions (Function (..), bare,
                                                     universe)


callbackType :: C.Node (Lexeme Text) -> Maybe Text
callbackType ty = listToMaybe [ name | Fix (TyFunc (L _ _ name)) <- universe ty ]

-- | The declared type of each field of each struct.
type Structs = Map Text (Map Text (C.Node (Lexeme Text)))

memberDecls :: [C.Node (Lexeme Text)] -> [(Text, C.Node (Lexeme Text))]
memberDecls = concatMap go
  where
    go (Fix node) = case node of
        MemberDecl (Fix (VarDecl ty (L _ _ f) _)) _ -> [(f, ty)]
        Commented _ inner                           -> go inner
        Group ns                                    -> concatMap go ns
        PreprocIf _ ns e                            -> concatMap go ns ++ go e
        PreprocIfdef _ ns e                         -> concatMap go ns ++ go e
        PreprocIfndef _ ns e                        -> concatMap go ns ++ go e
        PreprocElif _ ns e                          -> concatMap go ns ++ go e
        PreprocElse ns                              -> concatMap go ns
        _                                           -> []

structs :: [(FilePath, [C.Node (Lexeme Text)])] -> Structs
structs tus = Map.fromList
    [ (name, Map.fromList (memberDecls members))
    | (_, nodes) <- tus, node <- nodes, Fix n <- universe node
    , (name, members) <- case n of
        Struct (L _ _ s) ms                     -> [(s, ms)]
        Typedef (Fix (Struct _ ms)) (L _ _ s) _ -> [(s, ms)]
        _                                       -> []
    ]

-- | Looks through pointers and `const`, so `const Foo *` gives `Foo`.
structName :: C.Node (Lexeme Text) -> Maybe Text
structName ty = listToMaybe
    [ n | Fix t <- universe ty, Just n <- [case t of
            TyStruct (L _ _ n')      -> Just n'
            TyUserDefined (L _ _ n') -> Just n'
            _                        -> Nothing] ]

-- | The declared type of an expression in a function, where it names a
-- variable or a field.
typeIn :: Structs -> Function -> C.Node (Lexeme Text) -> Maybe (C.Node (Lexeme Text))
typeIn types fn = typeOf
  where
    typeOf e = case bare e of
        Fix (VarExpr (L _ _ v))         -> Map.lookup v (fnTypes fn)
        Fix (PointerAccess x (L _ _ f)) -> field x f
        Fix (MemberAccess x (L _ _ f))  -> field x f
        -- `T a[N]` is declared with type `T`, so `a[i]` has the type of `a`.
        Fix (ArrayAccess x _)           -> typeOf x
        _                               -> Nothing
    field x f = typeOf x >>= structName >>= (`Map.lookup` types) >>= Map.lookup f

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
module Tokstyle.C.Linter.NarrowingCast (descr, looksAt) where

import           Control.Monad                 (forM_)
import           Data.Set                      (Set)
import qualified Data.Set                      as Set
import           Data.Text                     (Text)
import qualified Data.Text                     as Text
import           Language.C.Analysis.SemRep    (FunDef, GlobalDecls)
import           Language.C.Analysis.TravMonad (Trav, getUserState)
import           Language.C.Syntax.AST         (annotation)
import           Prettyprinter                 (pretty, (<+>))
import           Tokstyle.C.Analysis.Interval  (Fact (..), Facts, IntTy (..),
                                                Program (..), Range (..),
                                                Term (..), TermKind (..), eval,
                                                subTermsWith)
import           Tokstyle.C.Env                (Env (..), recordLinterError)
import           Tokstyle.C.IntervalLinter     (analysedFunctions, exprDoc)


-- | Reports a call of a function the program defines cast to an integer type
-- of fewer bits, if what the function can return there is a value the type
-- can't hold.
checkTerm :: Set String -> Facts -> Term -> Trav Env ()
checkTerm defined facts t = case termKind t of
    TCast a | Just to <- termTy t, Just from <- termTy a, tyBits to > 1, tyBits to < tyBits from, calls a
            , Just rs <- eval facts a, r : _ <- filter (outside (tyRange to)) rs ->
        recordLinterError (annotation (termExpr t)) $
            exprDoc (termExpr a) <+> "can be" <+> pretty (if hi r > hi (tyRange to) then hi r else lo r)
            <> ", which doesn't fit in the" <+> pretty (tyBits to) <> "-bit type it is cast to"
    _ -> return ()
  where
    outside full r = lo r < lo full || hi r > hi full
    calls a = case (termKind a, termFact a) of
        (TCall{}, Just (CallFact k)) -> k `Set.member` defined
        (TCast b, _)                 -> calls b
        _                            -> False

looksAt :: FunDef -> Bool
looksAt = const True

analyse :: GlobalDecls -> Trav Env ()
analyse _ = do
    defined <- progDefined . program <$> getUserState
    functions <- analysedFunctions looksAt
    forM_ functions $ \(_, nodes) ->
        forM_ nodes $ \(_, facts, terms) ->
            mapM_ (uncurry (checkTerm defined)) (concatMap (subTermsWith facts) terms)

descr :: (GlobalDecls -> Trav Env (), (Text, Text))
descr = (analyse, ("narrowing-cast", Text.unlines
    [ "Checks that what a function the program defines returns is only cast to an"
    , "integer type of fewer bits where, given the arguments, it fits."
    , ""
    , "**Reason:** a cast silences `-Wtruncation`, so nothing else checks that it keeps"
    , "the value. `(uint16_t)min_u32(3600, x)` is at most 3600, but"
    , "`(uint16_t)min_u32(x, y)` can drop the top bits of either."
    ]))

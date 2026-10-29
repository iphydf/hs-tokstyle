{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
-- | Checks for `realloc`-like calls whose result directly overwrites the input
-- pointer (`p = realloc(p, ...)`), leaking the original allocation on failure.
module Tokstyle.Linter.ReallocLeak (descr) where

import           Control.Monad.State.Strict         (State)
import qualified Control.Monad.State.Strict         as State
import           Data.Fix                           (Fix (..))
import           Data.Text                          (Text)
import qualified Data.Text                          as Text
import           Language.Cimple                    (AssignOp (..), Lexeme (..),
                                                     NodeF (..))
import qualified Language.Cimple                    as C
import           Language.Cimple.Diagnostics        (CimplePos, Diagnostic (..),
                                                     DiagnosticLevel (..),
                                                     DiagnosticSpan (..),
                                                     HasDiagnosticInfo (..),
                                                     warnRich)
import           Prettyprinter                      (pretty, (<+>))
import           Tokstyle.Cimple.Analysis.CFG       (getFuncName)
import           Tokstyle.Cimple.Analysis.Functions (accessPath, bare,
                                                     calleeLexeme, render,
                                                     universe)
import           Tokstyle.Common                    (backticks)


isReallocLike :: Text -> Bool
isReallocLike name =
    let lower = Text.toLower name
    in lower == "realloc"
       || lower == "reallocarray"
       || any (`Text.isSuffixOf` lower)
              ["_realloc", "_vrealloc", "_brealloc", "_reallocarray"]

checkNode :: FilePath -> C.Node (Lexeme Text) -> State [Diagnostic CimplePos] ()
checkNode file = \case
    Fix (AssignExpr lhs AopEq rhs)
        | Just lhsPath <- accessPath lhs
        , Fix (FunctionCall callee args) <- bare rhs
        , Just name <- getFuncName callee
        , isReallocLike name
        , any (\a -> accessPath a == Just lhsPath) args -> do
            let lx = calleeLexeme callee
                (pos, len) = getDiagnosticInfo file lx
                msg = backticks (pretty name) <+> "result assigned directly back to"
                      <+> backticks (render lhsPath)
                      <> "; original pointer is leaked if reallocation fails"
                span1 = DiagnosticSpan pos len ["assign to a temporary and check for null first"]
            warnRich $ Diagnostic pos len ErrorLevel msg Nothing [span1] []
    _ -> pure ()

analyse :: (FilePath, [C.Node (Lexeme Text)]) -> [Diagnostic CimplePos]
analyse (file, nodes) =
    reverse $ State.execState (mapM_ (checkNode file) (concatMap universe nodes)) []

descr :: ((FilePath, [C.Node (Lexeme Text)]) -> [Diagnostic CimplePos], (Text, Text))
descr = (analyse, ("realloc-leak", Text.unlines
    [ "Checks that the return value of a `realloc`-like function is not assigned"
    , "directly back to the pointer passed into it."
    , ""
    , "**Reason:** if reallocation fails and returns `nullptr`, overwriting the"
    , "original pointer leaks the previously allocated memory."
    ]))

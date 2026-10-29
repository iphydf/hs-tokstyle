{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.Linter.ReallocLeakSpec (spec) where

import           Data.Text           (Text)
import           Test.Hspec          (Spec, it)

import           Tokstyle.LinterSpec (shouldAccept, shouldWarn, testC)


shouldWarn' :: [(FilePath, [Text])] -> [[Text]] -> IO ()
shouldWarn' = shouldWarn ["realloc-leak"]


shouldAccept' :: [(FilePath, [Text])] -> IO ()
shouldAccept' = shouldAccept ["realloc-leak"]


spec :: Spec
spec = do
    it "warns when realloc result directly overwrites its input pointer" $ do
        shouldWarn' (testC
            [ "void grow(int **buf, size_t n) {"
            , "  int *p = *buf;"
            , "  p = (int *)realloc(p, n * sizeof(int));"
            , "  *buf = p;"
            , "}"
            ])
            [[ "error: `realloc` result assigned directly back to `p`; original pointer is leaked if reallocation fails [-Wrealloc-leak]"
             , "   --> test.c:3:14"
             , "    |"
             , "   3|   p = (int *)realloc(p, n * sizeof(int));"
             , "    |              ^^^^^^^"
             , "    |              |"
             , "    |              assign to a temporary and check for null first"
             ]]

    it "warns when realloc overwrites a struct field directly" $ do
        shouldWarn' (testC
            [ "typedef struct Vec { int *items; } Vec;"
            , "void grow(Vec *v, size_t n) {"
            , "  v->items = (int *)mem_vrealloc(nullptr, v->items, n, sizeof(int));"
            , "}"
            ])
            [[ "error: `mem_vrealloc` result assigned directly back to `v->items`; original pointer is leaked if reallocation fails [-Wrealloc-leak]"
             , "   --> test.c:3:21"
             , "    |"
             , "   3|   v->items = (int *)mem_vrealloc(nullptr, v->items, n, sizeof(int));"
             , "    |                     ^^^^^^^^^^^^"
             , "    |                     |"
             , "    |                     assign to a temporary and check for null first"
             ]]

    it "accepts assigning realloc to a temporary first" $ do
        shouldAccept' (testC
            [ "typedef struct Vec { int *items; } Vec;"
            , "bool grow(Vec *v, size_t n) {"
            , "  int *tmp = (int *)realloc(v->items, n * sizeof(int));"
            , "  if (tmp == nullptr) {"
            , "    return false;"
            , "  }"
            , "  v->items = tmp;"
            , "  return true;"
            , "}"
            ])

    it "ignores non-realloc helpers whose name merely contains realloc" $ do
        shouldAccept' (testC
            [ "static size_t next_realloc_size(size_t n) {"
            , "  return n * 2;"
            , "}"
            , "size_t grow_size(size_t n) {"
            , "  n = next_realloc_size(n);"
            , "  return n;"
            , "}"
            ])

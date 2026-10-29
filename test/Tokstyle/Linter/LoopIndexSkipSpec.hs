{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.Linter.LoopIndexSkipSpec (spec) where

import           Data.Text           (Text)
import           Test.Hspec          (Spec, it)

import           Tokstyle.LinterSpec (shouldAccept, shouldWarn, testC)


shouldWarn' :: [(FilePath, [Text])] -> [[Text]] -> IO ()
shouldWarn' = shouldWarn ["loop-index-skip"]


shouldAccept' :: [(FilePath, [Text])] -> IO ()
shouldAccept' = shouldAccept ["loop-index-skip"]


listBoilerplate :: [Text]
listBoilerplate =
    [ "typedef struct List { int *items; uint32_t count; } List;"
    , "static void list_remove(List *l, uint32_t idx) {"
    , "  l->items[idx] = l->items[l->count - 1];"
    , "  --l->count;"
    , "}"
    ]


tryListBoilerplate :: [Text]
tryListBoilerplate = listBoilerplate ++
    [ "static bool list_try_remove(List *l, uint32_t idx) {"
    , "  list_remove(l, idx);"
    , "  return true;"
    , "}"
    ]


spec :: Spec
spec = do
    it "warns when a forward loop calls a swap-remover without decrementing i" $ do
        shouldWarn' (testC $ listBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0) {"
            , "      list_remove(l, i);"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:9:7"
             , "    |"
             , "   7|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "   9|       list_remove(l, i);"
             , "    |       ^^^^^^^^^^^"
             , "    |       |"
             , "    |       removes element at `i` without `--i` or `break`"
             ]]

    it "accepts decrementing i after removing" $ do
        shouldAccept' (testC $ listBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0) {"
            , "      list_remove(l, i);"
            , "      --i;"
            , "    }"
            , "  }"
            , "}"
            ])

    it "accepts breaking out of the loop after removing" $ do
        shouldAccept' (testC $ listBoilerplate ++
            [ "void remove_first(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0) {"
            , "      list_remove(l, i);"
            , "      break;"
            , "    }"
            , "  }"
            , "}"
            ])

    it "accepts decrementing i after a nested block containing the removal" $ do
        shouldAccept' (testC $ listBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0) {"
            , "      {"
            , "        list_remove(l, i);"
            , "      }"
            , "      --i;"
            , "    }"
            , "  }"
            , "}"
            ])

    it "accepts i = i - 1 after removing" $ do
        shouldAccept' (testC $ listBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0) {"
            , "      list_remove(l, i);"
            , "      i = i - 1;"
            , "    }"
            , "  }"
            , "}"
            ])

    it "warns when break after removal is only conditional" $ do
        shouldWarn' (testC $ listBoilerplate ++
            [ "void prune(List *l, bool stop_early) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0) {"
            , "      list_remove(l, i);"
            , "      if (stop_early) {"
            , "        break;"
            , "      }"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:9:7"
             , "    |"
             , "   7|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "   9|       list_remove(l, i);"
             , "    |       ^^^^^^^^^^^"
             , "    |       |"
             , "    |       removes element at `i` without `--i` or `break`"
             ]]

    it "warns when a remover is called in an if condition without decrementing i" $ do
        shouldWarn' (testC $ tryListBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (list_try_remove(l, i)) {"
            , "      l->items[0] = 1;"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_try_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:12:9"
             , "    |"
             , "  11|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  12|     if (list_try_remove(l, i)) {"
             , "    |         ^^^^^^^^^^^^^^^"
             , "    |         |"
             , "    |         removes element at `i` without `--i` or `break`"
             ]]

    it "accepts decrementing i inside a nested while loop" $ do
        shouldAccept' (testC $ listBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    while (l->items[i] == 0) {"
            , "      list_remove(l, i);"
            , "      --i;"
            , "      break;"
            , "    }"
            , "  }"
            , "}"
            ])

    it "warns when continue bypasses a later break after removal" $ do
        shouldWarn' (testC $ listBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0) {"
            , "      list_remove(l, i);"
            , "      continue;"
            , "    }"
            , "    break;"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:9:7"
             , "    |"
             , "   7|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "   9|       list_remove(l, i);"
             , "    |       ^^^^^^^^^^^"
             , "    |       |"
             , "    |       removes element at `i` without `--i` or `break`"
             ]]

    it "warns when a conditional continue skips a later --i" $ do
        shouldWarn' (testC $ listBoilerplate ++
            [ "void prune(List *l, bool skip_adjust) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    list_remove(l, i);"
            , "    if (skip_adjust) {"
            , "      continue;"
            , "    }"
            , "    --i;"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:8:5"
             , "    |"
             , "   7|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "   8|     list_remove(l, i);"
             , "    |     ^^^^^^^^^^^"
             , "    |     |"
             , "    |     removes element at `i` without `--i` or `break`"
             ]]

    it "warns when negated remover in if returns on failure without decrementing on success" $ do
        shouldWarn' (testC $ tryListBoilerplate ++
            [ "bool prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (!list_try_remove(l, i)) {"
            , "      return false;"
            , "    }"
            , "  }"
            , "  return true;"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_try_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:12:10"
             , "    |"
             , "  11|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  12|     if (!list_try_remove(l, i)) {"
             , "    |          ^^^^^^^^^^^^^^^"
             , "    |          |"
             , "    |          removes element at `i` without `--i` or `break`"
             ]]

    it "accepts positive remover in if that decrements i in the then branch" $ do
        shouldAccept' (testC $ tryListBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (list_try_remove(l, i)) {"
            , "      --i;"
            , "    } else {"
            , "      l->items[0] = 0;"
            , "    }"
            , "  }"
            , "}"
            ])

    it "warns when --i is only inside an #ifdef without an #else" $ do
        shouldWarn' (testC $ listBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    list_remove(l, i);"
            , "#ifdef FEATURE_X"
            , "    --i;"
            , "#endif /* FEATURE_X */"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:8:5"
             , "    |"
             , "   7|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "   8|     list_remove(l, i);"
             , "    |     ^^^^^^^^^^^"
             , "    |     |"
             , "    |     removes element at `i` without `--i` or `break`"
             ]]

    it "accepts returning the result of a remover directly" $ do
        shouldAccept' (testC $ tryListBoilerplate ++
            [ "bool remove_first(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0) {"
            , "      return list_try_remove(l, i);"
            , "    }"
            , "  }"
            , "  return false;"
            , "}"
            ])

    it "warns when continue inside if (remover) skips a trailing --i" $ do
        shouldWarn' (testC $ tryListBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (list_try_remove(l, i)) {"
            , "      continue;"
            , "    }"
            , "    --i;"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_try_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:12:9"
             , "    |"
             , "  11|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  12|     if (list_try_remove(l, i)) {"
             , "    |         ^^^^^^^^^^^^^^^"
             , "    |         |"
             , "    |         removes element at `i` without `--i` or `break`"
             ]]

    it "warns when negated remover inside && returns on failure without decrementing on fallthrough" $ do
        shouldWarn' (testC $ tryListBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0 && !list_try_remove(l, i)) {"
            , "      return;"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_try_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:12:30"
             , "    |"
             , "  11|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  12|     if (l->items[i] == 0 && !list_try_remove(l, i)) {"
             , "    |                              ^^^^^^^^^^^^^^^"
             , "    |                              |"
             , "    |                              removes element at `i` without `--i` or `break`"
             ]]

    it "handles ZeroShape (0 on success) removers accurately" $ do
        shouldAccept' (testC
            [ "typedef struct List { int *items; uint32_t count; } List;"
            , "static int list_remove(List *l, uint32_t idx) {"
            , "  if (idx >= l->count) {"
            , "    return -1;"
            , "  }"
            , "  l->items[idx] = l->items[l->count - 1];"
            , "  --l->count;"
            , "  return 0;"
            , "}"
            , "void prune_ok(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (list_remove(l, i) == 0) {"
            , "      --i;"
            , "    }"
            , "  }"
            , "}"
            ])
        shouldWarn' (testC
            [ "typedef struct List { int *items; uint32_t count; } List;"
            , "static int list_remove(List *l, uint32_t idx) {"
            , "  if (idx >= l->count) {"
            , "    return -1;"
            , "  }"
            , "  l->items[idx] = l->items[l->count - 1];"
            , "  --l->count;"
            , "  return 0;"
            , "}"
            , "void prune_bug(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (list_remove(l, i) != 0) {"
            , "      return;"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:12:9"
             , "    |"
             , "  11|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  12|     if (list_remove(l, i) != 0) {"
             , "    |         ^^^^^^^^^^^"
             , "    |         |"
             , "    |         removes element at `i` without `--i` or `break`"
             ]]

    it "accepts stacked switch cases that decrement i" $ do
        shouldAccept' (testC $ listBoilerplate ++
            [ "void prune_switch(List *l, int kind) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    switch (kind) {"
            , "      case 0:"
            , "      case 1: {"
            , "        list_remove(l, i);"
            , "        --i;"
            , "        break;"
            , "      }"
            , "      default: {"
            , "        break;"
            , "      }"
            , "    }"
            , "  }"
            , "}"
            ])

    it "warns when remover on LHS of && can fall through to else without --i" $ do
        shouldWarn' (testC $ tryListBoilerplate ++
            [ "void prune(List *l, bool extra_cond) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (list_try_remove(l, i) && extra_cond) {"
            , "      --i;"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_try_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:12:9"
             , "    |"
             , "  11|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  12|     if (list_try_remove(l, i) && extra_cond) {"
             , "    |         ^^^^^^^^^^^^^^^"
             , "    |         |"
             , "    |         removes element at `i` without `--i` or `break`"
             ]]

    it "warns when a stack-allocated list is passed via &l" $ do
        shouldWarn' (testC $ listBoilerplate ++
            [ "void prune(void) {"
            , "  List l = {0};"
            , "  for (uint32_t i = 0; i < l.count; ++i) {"
            , "    if (l.items[i] == 0) {"
            , "      list_remove(&l, i);"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:10:7"
             , "    |"
             , "   8|   for (uint32_t i = 0; i < l.count; ++i) {"
             , "    |                                       ^"
             , "    |                                       |"
             , "    |                                       forward loop increments `i` here"
             , "  10|       list_remove(&l, i);"
             , "    |       ^^^^^^^^^^^"
             , "    |       |"
             , "    |       removes element at `i` without `--i` or `break`"
             ]]

    it "warns when conditional break inside switch skips a later --i" $ do
        shouldWarn' (testC $ listBoilerplate ++
            [ "void prune_switch(List *l, int kind, bool flag) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    switch (kind) {"
            , "      case 0: {"
            , "        list_remove(l, i);"
            , "        if (flag) {"
            , "          break;"
            , "        }"
            , "        --i;"
            , "        break;"
            , "      }"
            , "      default: {"
            , "        break;"
            , "      }"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:10:9"
             , "    |"
             , "   7|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  10|         list_remove(l, i);"
             , "    |         ^^^^^^^^^^^"
             , "    |         |"
             , "    |         removes element at `i` without `--i` or `break`"
             ]]

    it "accepts inner-loop continue when outer loop decrements i after inner loop" $ do
        shouldAccept' (testC $ listBoilerplate ++
            [ "void prune_nested(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    for (uint32_t j = 0; j < 2; ++j) {"
            , "      if (j == 0) {"
            , "        list_remove(l, i);"
            , "        continue;"
            , "      }"
            , "    }"
            , "    --i;"
            , "  }"
            , "}"
            ])

    it "handles PtrShape nullptr comparisons accurately" $ do
        let ptrHelper = listBoilerplate ++
                [ "static int *list_take(List *l, uint32_t idx) {"
                , "  if (idx >= l->count) {"
                , "    return nullptr;"
                , "  }"
                , "  int *p = &l->items[idx];"
                , "  list_remove(l, idx);"
                , "  return p;"
                , "}"
                ]
        shouldAccept' (testC $ ptrHelper ++
            [ "void prune_ok(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (list_take(l, i) == nullptr) {"
            , "      continue;"
            , "    }"
            , "    --i;"
            , "  }"
            , "}"
            ])
        shouldWarn' (testC $ ptrHelper ++
            [ "void prune_bug(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (list_take(l, i) == nullptr) {"
            , "      return;"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_take` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:16:9"
             , "    |"
             , "  15|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  16|     if (list_take(l, i) == nullptr) {"
             , "    |         ^^^^^^^^^"
             , "    |         |"
             , "    |         removes element at `i` without `--i` or `break`"
             ]]

    it "accepts storing a fallible remover result in a local variable before testing it" $ do
        shouldAccept' (testC $ tryListBoilerplate ++
            [ "void prune(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    const bool removed = list_try_remove(l, i);"
            , "    if (removed) {"
            , "      --i;"
            , "    }"
            , "  }"
            , "}"
            ])

    it "flushes pending removers on intervening continue and threads them across #ifdef and switch" $ do
        shouldWarn' (testC $ tryListBoilerplate ++
            [ "void prune(List *l, bool flag) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    const bool removed = list_try_remove(l, i);"
            , "    if (flag) {"
            , "      continue;"
            , "    }"
            , "    if (removed) {"
            , "      --i;"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_try_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:12:26"
             , "    |"
             , "  11|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  12|     const bool removed = list_try_remove(l, i);"
             , "    |                          ^^^^^^^^^^^^^^^"
             , "    |                          |"
             , "    |                          removes element at `i` without `--i` or `break`"
             ]]
        shouldAccept' (testC $ tryListBoilerplate ++
            [ "void prune_ifdef(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    const bool removed = list_try_remove(l, i);"
            , "#ifdef FEATURE_X"
            , "    if (removed) {"
            , "      --i;"
            , "    }"
            , "#else"
            , "    if (removed) {"
            , "      --i;"
            , "    }"
            , "#endif /* FEATURE_X */"
            , "  }"
            , "}"
            , "void prune_switch(List *l, int kind) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    if (l->items[i] == 0) {"
            , "      list_remove(l, i);"
            , "      switch (kind) {"
            , "        case 0: {"
            , "          --i;"
            , "          break;"
            , "        }"
            , "        default: {"
            , "          return;"
            , "        }"
            , "      }"
            , "    }"
            , "  }"
            , "}"
            , "void prune_dead(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "#if 0"
            , "    list_remove(l, i);"
            , "#endif /* 0 */"
            , "  }"
            , "}"
            ])

    it "clears pending on break/goto/--i, respects --i before continue, and checks else-if and nested loops" $ do
        shouldAccept' (testC $ tryListBoilerplate ++
            [ "bool cond(const List *l, uint32_t i);"
            , "void prune_pending_branches(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    const bool removed = list_try_remove(l, i);"
            , "    if (cond(l, i)) {"
            , "      break;"
            , "    } else if (removed) {"
            , "      --i;"
            , "    }"
            , "  }"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    const bool removed = list_try_remove(l, i);"
            , "    if (cond(l, i)) {"
            , "      goto DONE;"
            , "    } else if (removed) {"
            , "      --i;"
            , "    }"
            , "  }"
            , "DONE:"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    const bool removed = list_try_remove(l, i);"
            , "    if (removed && cond(l, i)) {"
            , "      --i;"
            , "    } else if (removed) {"
            , "      --i;"
            , "    }"
            , "  }"
            , "}"
            , "void prune_decr_continue(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    list_remove(l, i);"
            , "    if (cond(l, i)) {"
            , "      --i;"
            , "      continue;"
            , "    }"
            , "    --i;"
            , "  }"
            , "}"
            ])
        shouldWarn' (testC $ tryListBoilerplate ++
            [ "bool keep_going(const List *l);"
            , "void prune_nested(List *l) {"
            , "  for (uint32_t i = 0; i < l->count; ++i) {"
            , "    while (keep_going(l)) {"
            , "      const bool ok = list_try_remove(l, i);"
            , "      if (ok) {"
            , "        keep_going(l);"
            , "      }"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: removing element at `i` with `list_try_remove` in a forward loop without decrementing `i` skips the element shifted into its slot [-Wloop-index-skip]"
             , "   --> test.c:14:23"
             , "    |"
             , "  12|   for (uint32_t i = 0; i < l->count; ++i) {"
             , "    |                                        ^"
             , "    |                                        |"
             , "    |                                        forward loop increments `i` here"
             , "  14|       const bool ok = list_try_remove(l, i);"
             , "    |                       ^^^^^^^^^^^^^^^"
             , "    |                       |"
             , "    |                       removes element at `i` without `--i` or `break`"
             ]]

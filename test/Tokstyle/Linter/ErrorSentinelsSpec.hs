{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.Linter.ErrorSentinelsSpec (spec) where

import           Data.Text           (Text)
import           Test.Hspec          (Spec, it)

import           Tokstyle.LinterSpec (shouldAccept, shouldWarn, testC)


shouldWarn' :: [(FilePath, [Text])] -> [[Text]] -> IO ()
shouldWarn' = shouldWarn ["error-sentinels"]


shouldAccept' :: [(FilePath, [Text])] -> IO ()
shouldAccept' = shouldAccept ["error-sentinels"]


multiSentinel :: [Text]
multiSentinel =
    [ "static int read_msg(int fd) {"
    , "  if (fd < 0) {"
    , "    return -2;"
    , "  }"
    , "  if (fd == 0) {"
    , "    return -1;"
    , "  }"
    , "  return 4;"
    , "}"
    ]


spec :: Spec
spec = do
    it "warns when a caller only checks -1 and lets -2 fall through" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "int caller(int fd) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  return ret + 1;"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:19"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   const int ret = read_msg(fd);"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   can return -2"
             , "  12|   if (ret == -1) {"
             , "    |               ^"
             , "    |               |"
             , "    |               only checks for -1"
             ]]

    it "accepts checking a specific negative sentinel when return value is not used as a value" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "int caller(int fd) {"
            , "  if (read_msg(fd) == -1) {"
            , "    return 0;"
            , "  }"
            , "  return 1;"
            , "}"
            ])

    it "warns when an unhandled negative sentinel flows into an array index" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "int caller(int fd, int *arr) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  return arr[ret];"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:19"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   const int ret = read_msg(fd);"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   can return -2"
             , "  12|   if (ret == -1) {"
             , "    |               ^"
             , "    |               |"
             , "    |               only checks for -1"
             ]]

    it "accepts checking both -1 and the expected length" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "int caller(int fd) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  if (ret != 4) {"
            , "    return -1;"
            , "  }"
            , "  return ret;"
            , "}"
            ])

    it "accepts checking < 0" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "int caller(int fd) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret < 0) {"
            , "    return -1;"
            , "  }"
            , "  return ret;"
            , "}"
            ])

    it "accepts separating 0 (success) before distinguishing -1 and -2" $ do
        shouldAccept' (testC
            [ "static int query(int x) {"
            , "  if (x < 0) {"
            , "    return -1;"
            , "  }"
            , "  if (x == 0) {"
            , "    return -2;"
            , "  }"
            , "  return 0;"
            , "}"
            , "bool caller(int x, int *err) {"
            , "  const int ret = query(x);"
            , "  if (ret == 0) {"
            , "    return true;"
            , "  }"
            , "  if (ret == -1) {"
            , "    *err = 1;"
            , "  } else {"
            , "    *err = 2;"
            , "  }"
            , "  return false;"
            , "}"
            ])

    it "warns when an unhandled negative sentinel flows into an unsigned call argument" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "void caller(int fd, void *dst, const void *src) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return;"
            , "  }"
            , "  memcpy(dst, src, ret);"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:19"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   const int ret = read_msg(fd);"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   can return -2"
             , "  12|   if (ret == -1) {"
             , "    |               ^"
             , "    |               |"
             , "    |               only checks for -1"
             ]]

    it "accepts passing a sentinel to a helper that takes a signed int" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "static int lookup(int id) {"
            , "  return id < 0 ? 0 : id;"
            , "}"
            , "int caller(int fd) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return -2;"
            , "  }"
            , "  return lookup(ret);"
            , "}"
            ])

    it "resets tracked sentinel state on a fresh declaration in a loop" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "int caller(int fd) {"
            , "  int total = 0;"
            , "  for (int i = 0; i < 3; ++i) {"
            , "    const int ret = read_msg(fd);"
            , "    if (ret < 0) {"
            , "      return -1;"
            , "    }"
            , "    total += ret;"
            , "  }"
            , "  return total;"
            , "}"
            ])

    it "warns when an unhandled sentinel is used as an index inside an if condition" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "int caller(int fd, const int *buf) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  if (buf[ret] == 0) {"
            , "    return 1;"
            , "  }"
            , "  return 2;"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:19"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   const int ret = read_msg(fd);"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   can return -2"
             , "  12|   if (ret == -1) {"
             , "    |               ^"
             , "    |               |"
             , "    |               only checks for -1"
             ]]

    it "accepts a sink guarded by short-circuiting && in the same expression" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "int caller(int fd, const int *buf) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  if (ret >= 0 && buf[ret] == 5) {"
            , "    return 1;"
            , "  }"
            , "  return -1;"
            , "}"
            ])

    it "accepts a guard inside a switch case before indexing" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "int caller(int fd, int kind, const int *arr) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  switch (kind) {"
            , "    case 0: {"
            , "      if (ret < 0) {"
            , "        return -1;"
            , "      }"
            , "      return arr[ret];"
            , "    }"
            , "    default: {"
            , "      return 0;"
            , "    }"
            , "  }"
            , "}"
            ])

    it "accepts guarded ternaries, signed helpers in arithmetic, and signed widening casts" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "static int lookup(int x) { return x < 0 ? 0 : x; }"
            , "static void log_i64(int64_t x) { if (x < 0) { return; } }"
            , "int caller(int fd, void *dst, const void *src) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  memcpy(dst, src, ret > 0 ? (size_t)ret : 0);"
            , "  log_i64((int64_t)ret);"
            , "  return (ret >= 0 ? ret : 0) + lookup(ret) + 1;"
            , "}"
            ])

    it "still warns when a positive value is special-cased and -2 falls through" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "int caller(int fd, const int *arr) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  if (ret == 4) {"
            , "    return 1;"
            , "  }"
            , "  return arr[ret];"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:19"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   const int ret = read_msg(fd);"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   can return -2"
             , "  12|   if (ret == -1) {"
             , "    |               ^"
             , "    |               |"
             , "    |               only checks for -1"
             ]]

    it "warns when an unhandled sentinel is returned via an unsigned cast" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "size_t caller(int fd) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  return (size_t)ret;"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:19"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   const int ret = read_msg(fd);"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   can return -2"
             , "  12|   if (ret == -1) {"
             , "    |               ^"
             , "    |               |"
             , "    |               only checks for -1"
             ]]

    it "prunes guarded negative sentinels inside wrapper summaries" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "static int normalized_read(int fd) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret < 0) {"
            , "    return -1;"
            , "  }"
            , "  return ret;"
            , "}"
            , "int caller(int fd, const int *arr) {"
            , "  const int r = normalized_read(fd);"
            , "  if (r == -1) {"
            , "    return 0;"
            , "  }"
            , "  return arr[r];"
            , "}"
            ])

    it "still warns after special-casing ret == 1" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "int caller(int fd, const int *arr) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  if (ret == 1) {"
            , "    return 1;"
            , "  }"
            , "  return arr[ret];"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:19"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   const int ret = read_msg(fd);"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   can return -2"
             , "  12|   if (ret == -1) {"
             , "    |               ^"
             , "    |               |"
             , "    |               only checks for -1"
             ]]

    it "accepts ordering guard against sizeof(int) before memcpy" $ do
        shouldAccept' (testC $ multiSentinel ++
            [ "int caller(int fd, void *dst, const void *src) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  if (ret < (int)sizeof(int)) {"
            , "    return -1;"
            , "  }"
            , "  memcpy(dst, src, ret);"
            , "  return 0;"
            , "}"
            ])

    it "handles bare truthiness checks if (!ret) in callers and wrapper summaries" $ do
        shouldAccept' (testC
            [ "static int query(int x) {"
            , "  if (x < 0) { return -1; }"
            , "  if (x == 0) { return -2; }"
            , "  return 0;"
            , "}"
            , "static int wrap_query(int x) {"
            , "  const int ret = query(x);"
            , "  if (!ret) { return ret; }"
            , "  return -1;"
            , "}"
            , "int caller_err_path(int x) {"
            , "  const int ret = query(x);"
            , "  if (!ret) { return 0; }"
            , "  if (ret == -1) { return 1; }"
            , "  return ret + 10;"
            , "}"
            , "int caller_wrap(int x, const int *arr) {"
            , "  const int r = wrap_query(x);"
            , "  if (r == -1) { return 0; }"
            , "  return arr[r];"
            , "}"
            ])

    it "warns when an unhandled sentinel is modified via compound assignment ret += 1" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "int caller(int fd) {"
            , "  int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  ret += 1;"
            , "  return ret;"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:13"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   int ret = read_msg(fd);"
             , "    |             ^^^^^^^^"
             , "    |             |"
             , "    |             can return -2"
             , "  12|   if (ret == -1) {"
             , "    |               ^"
             , "    |               |"
             , "    |               only checks for -1"
             ]]

    it "warns inside stacked switch cases and ignores dead #if 0 branches" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "int caller(int fd, int kind, const int *arr) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "  switch (kind) {"
            , "    case 0:"
            , "    case 1: {"
            , "      return arr[ret];"
            , "    }"
            , "    default: {"
            , "      return 0;"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:19"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   const int ret = read_msg(fd);"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   can return -2"
             , "  12|   if (ret == -1) {"
             , "    |               ^"
             , "    |               |"
             , "    |               only checks for -1"
             ]]
        shouldAccept' (testC $ multiSentinel ++
            [ "int caller(int fd, const int *arr) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == -1) {"
            , "    return 0;"
            , "  }"
            , "#if 0"
            , "  return arr[ret];"
            , "#endif /* 0 */"
            , "  return 0;"
            , "}"
            ])

    it "preserves rsPos on ret == k (k >= 3) and refines switch cases in wrapper summaries" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "static int wrap_read(int fd) {"
            , "  const int ret = read_msg(fd);"
            , "  if (ret == 4) {"
            , "    return ret;"
            , "  }"
            , "  if (ret == -1) {"
            , "    return -1;"
            , "  }"
            , "  return -2;"
            , "}"
            , "int caller(int fd, const int *arr) {"
            , "  const int r = wrap_read(fd);"
            , "  if (r == -1) {"
            , "    return 0;"
            , "  }"
            , "  return arr[r];"
            , "}"
            ])
            [[ "error: `wrap_read` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:21:17"
             , "    |"
             , "  18|   return -2;"
             , "    |           ^"
             , "    |           |"
             , "    |           returns -2 here"
             , "  21|   const int r = wrap_read(fd);"
             , "    |                 ^^^^^^^^^"
             , "    |                 |"
             , "    |                 can return -2"
             , "  22|   if (r == -1) {"
             , "    |             ^"
             , "    |             |"
             , "    |             only checks for -1"
             ]]
        shouldAccept' (testC $ multiSentinel ++
            [ "static int normalized_switch(int fd) {"
            , "  const int ret = read_msg(fd);"
            , "  switch (ret) {"
            , "    case -1: {"
            , "      return -1;"
            , "    }"
            , "    case -2: {"
            , "      return -1;"
            , "    }"
            , "    default: {"
            , "      return ret;"
            , "    }"
            , "  }"
            , "}"
            , "int caller2(int fd, const int *arr) {"
            , "  const int r = normalized_switch(fd);"
            , "  if (r == -1) {"
            , "    return 0;"
            , "  }"
            , "  return arr[r];"
            , "}"
            ])

    it "tracks unhandled sentinels across switch default/no-default, refines || and &&, and ignores dead #if 0 callee returns" $ do
        shouldWarn' (testC $ multiSentinel ++
            [ "int caller(int fd, const int *arr) {"
            , "  const int r = read_msg(fd);"
            , "  switch (r) {"
            , "    case -1: {"
            , "      return 0;"
            , "    }"
            , "    default: {"
            , "      break;"
            , "    }"
            , "  }"
            , "  return arr[r];"
            , "}"
            ])
            [[ "error: `read_msg` can also return -2, which falls through after only checking for -1 [-Werror-sentinels]"
             , "   --> test.c:11:17"
             , "    |"
             , "   3|     return -2;"
             , "    |             ^"
             , "    |             |"
             , "    |             returns -2 here"
             , "  11|   const int r = read_msg(fd);"
             , "    |                 ^^^^^^^^"
             , "    |                 |"
             , "    |                 can return -2"
             , "  12|   switch (r) {"
             , "    |           ^"
             , "    |           |"
             , "    |           only checks for -1"
             ]]
        shouldAccept' (testC $ multiSentinel ++
            [ "int caller_or_and(int fd, const int *arr) {"
            , "  const int r = read_msg(fd);"
            , "  if (r == -1) {"
            , "    return 0;"
            , "  }"
            , "  if (r == 0 || r > 0) {"
            , "    return arr[r];"
            , "  }"
            , "  return 0;"
            , "}"
            , "int caller_and_false(int fd, const int *arr) {"
            , "  const int r = read_msg(fd);"
            , "  if (r == -1) {"
            , "    return 0;"
            , "  }"
            , "  if (r != 1 && r != 2) {"
            , "    return 0;"
            , "  }"
            , "  return arr[r];"
            , "}"
            ])
        shouldAccept' (testC
            [ "static int single_err(int x) {"
            , "#if 0"
            , "  return -2;"
            , "#endif /* 0 */"
            , "  if (x == 1) {"
            , "    return -1;"
            , "  }"
            , "  return x;"
            , "}"
            , "int caller(int x, const int *arr) {"
            , "  const int r = single_err(x);"
            , "  if (r == -1) {"
            , "    return 0;"
            , "  }"
            , "  return arr[r];"
            , "}"
            ])

    it "narrows zero and positive outcomes separately for 4-way (-2/-1/0/>0) functions" $ do
        shouldAccept' (testC
            [ "static int read_msg4(int fd) {"
            , "  if (fd < 0) {"
            , "    return -2;"
            , "  }"
            , "  if (fd == 0) {"
            , "    return -1;"
            , "  }"
            , "  if (fd == 1) {"
            , "    return 0;"
            , "  }"
            , "  return 4;"
            , "}"
            , "int caller(int fd, const int *arr) {"
            , "  const int ret = read_msg4(fd);"
            , "  if (ret == 0) {"
            , "    return 0;"
            , "  }"
            , "  if (ret > 0) {"
            , "    return arr[ret];"
            , "  }"
            , "  if (ret == -1) {"
            , "    return 1;"
            , "  }"
            , "  return ret + 10;"
            , "}"
            ])

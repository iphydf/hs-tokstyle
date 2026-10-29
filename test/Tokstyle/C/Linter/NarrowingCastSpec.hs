{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.C.Linter.NarrowingCastSpec (spec) where
import           Data.Text             (Text)
import           Test.Hspec            (Spec, it)

import           Tokstyle.C.LinterSpec (shouldAccept, shouldWarn)


shouldWarn' :: [Text] -> [[Text]] -> IO ()
shouldWarn' = shouldWarn ["narrowing-cast"]


shouldAccept' :: [Text] -> IO ()
shouldAccept' = shouldAccept ["narrowing-cast"]


prelude :: [Text]
prelude =
    [ "typedef unsigned short uint16_t;"
    , "typedef unsigned int uint32_t;"
    , "uint32_t min_u32(uint32_t a, uint32_t b) { return a < b ? a : b; }"
    , "int max_s32(int a, int b) { return a > b ? a : b; }"
    , "int min_s32(int a, int b) { return a < b ? a : b; }"
    ]


spec :: Spec
spec = do
    it "accepts the smaller of a constant that fits and anything" $
        shouldAccept' (prelude ++
            [ "uint16_t interval(uint32_t x) { return (uint16_t)min_u32(3600, x); }"
            ])

    it "warns about the smaller of two values that may not fit" $
        shouldWarn' (prelude ++
            [ "uint16_t smaller(uint32_t x, uint32_t y) { return (uint16_t)min_u32(x, y); }"
            ])
            [[ "error: `min_u32(x, y)` can be 4294967295, which doesn't fit in the 16-bit type it is cast to [-Wnarrowing-cast]"
             , "   --> test.c:6:51"
             , "    |"
             , "   6| uint16_t smaller(uint32_t x, uint32_t y) { return (uint16_t)min_u32(x, y); }"
             , "    |                                                   ^^^^^^^^^^^^^^^^^^^^^^^"
             ]]

    it "accepts a call whose arguments fit where it is called" $
        shouldAccept' (prelude ++
            [ "uint16_t port(uint32_t x) {"
            , "  if (x > 1000) {"
            , "    return 0;"
            , "  }"
            , "  return (uint16_t)min_u32(x, 5000);"
            , "}"
            ])

    it "accepts a value limited both ways by one of the arguments each time" $
        shouldAccept' (prelude ++
            [ "uint16_t count(int n) { return (uint16_t)max_s32(0, min_s32(n, 65535)); }"
            ])

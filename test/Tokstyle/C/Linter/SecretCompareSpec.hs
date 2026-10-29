{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.C.Linter.SecretCompareSpec (spec) where

import           Data.Text             (Text)
import           Test.Hspec            (Spec, it)

import           Tokstyle.C.LinterSpec (shouldAccept, shouldWarn)


shouldWarn' :: [Text] -> [[Text]] -> IO ()
shouldWarn' = shouldWarn ["secret-compare"]


shouldAccept' :: [Text] -> IO ()
shouldAccept' = shouldAccept ["secret-compare"]


prelude :: [Text]
prelude =
    [ "typedef unsigned char uint8_t;"
    , "typedef unsigned long size_t;"
    , "extern int memcmp(const void *a, const void *b, size_t n);"
    , "extern int crypto_memcmp(const void *a, const void *b, size_t n);"
    , "extern void crypto_memzero(void *p, size_t n);"
    ]


spec :: Spec
spec = do
    it "warns when a wiped local buffer is compared with memcmp" $ do
        shouldWarn' (prelude ++
            [ "int check_mac(const uint8_t *got, const uint8_t *input) {"
            , "  uint8_t expected[32];"
            , "  int ok = memcmp(expected, got, 32) == 0;"
            , "  crypto_memzero(expected, sizeof(expected));"
            , "  return ok;"
            , "}"
            ])
            [[ "error: secret `expected` compared with non-constant-time `memcmp` [-Wsecret-compare]"
             , "   --> test.c:8:12"
             , "    |"
             , "   8|   int ok = memcmp(expected, got, 32) == 0;"
             , "    |            ^^^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |            |"
             , "    |            use constant-time comparison instead of `memcmp`"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   wiped as secret material"
             ]]

    it "accepts comparing a wiped buffer with crypto_memcmp" $ do
        shouldAccept' (prelude ++
            [ "int check_mac(const uint8_t *got) {"
            , "  uint8_t expected[32];"
            , "  int ok = crypto_memcmp(expected, got, 32) == 0;"
            , "  crypto_memzero(expected, sizeof(expected));"
            , "  return ok;"
            , "}"
            ])

    it "accepts memcmp on non-secret buffers" $ do
        shouldAccept' (prelude ++
            [ "int check_tag(const uint8_t *a, const uint8_t *b) {"
            , "  return memcmp(a, b, 4) == 0;"
            , "}"
            ])

    it "warns when a wiped anonymous-typedef struct field is compared with memcmp with offset" $ do
        shouldWarn' (prelude ++
            [ "typedef struct { uint8_t key[32]; } Secret;"
            , "void wipe_secret(Secret *s) {"
            , "  crypto_memzero(&s->key[0], sizeof(s->key));"
            , "}"
            , "int check_key(const Secret *s, const uint8_t *got) {"
            , "  return memcmp(s->key + 4, got, 28) == 0;"
            , "}"
            ])
            [[ "error: secret `Secret.key` compared with non-constant-time `memcmp` [-Wsecret-compare]"
             , "   --> test.c:11:10"
             , "    |"
             , "  11|   return memcmp(s->key + 4, got, 28) == 0;"
             , "    |          ^^^^^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |          |"
             , "    |          use constant-time comparison instead of `memcmp`"
             , "    |                 ^^^^^^^^^^"
             , "    |                 |"
             , "    |                 wiped as secret material"
             ]]

    it "warns when a local buffer wiped via &buf[0] is compared with memcmp" $ do
        shouldWarn' (prelude ++
            [ "int check_mac(const uint8_t *got) {"
            , "  uint8_t expected[32];"
            , "  int ok = memcmp(expected, got, 32) == 0;"
            , "  crypto_memzero(&expected[0], sizeof(expected));"
            , "  return ok;"
            , "}"
            ])
            [[ "error: secret `expected` compared with non-constant-time `memcmp` [-Wsecret-compare]"
             , "   --> test.c:8:12"
             , "    |"
             , "   8|   int ok = memcmp(expected, got, 32) == 0;"
             , "    |            ^^^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |            |"
             , "    |            use constant-time comparison instead of `memcmp`"
             , "    |                   ^^^^^^^^"
             , "    |                   |"
             , "    |                   wiped as secret material"
             ]]

    it "warns when a field of a whole-wiped local struct is compared with memcmp" $ do
        shouldWarn' (prelude ++
            [ "typedef struct { uint8_t key[32]; } Secret;"
            , "int check_key(const uint8_t *got) {"
            , "  Secret s;"
            , "  int ok = memcmp(s.key, got, 32) == 0;"
            , "  crypto_memzero(&s, sizeof(s));"
            , "  return ok;"
            , "}"
            ])
            [[ "error: secret `s` compared with non-constant-time `memcmp` [-Wsecret-compare]"
             , "   --> test.c:9:12"
             , "    |"
             , "   9|   int ok = memcmp(s.key, got, 32) == 0;"
             , "    |            ^^^^^^^^^^^^^^^^^^^^^^"
             , "    |            |"
             , "    |            use constant-time comparison instead of `memcmp`"
             , "    |                   ^^^^^"
             , "    |                   |"
             , "    |                   wiped as secret material"
             ]]

{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.Linter.StaleElementSpec (spec) where

import           Data.Text           (Text)
import           Test.Hspec          (Spec, it)

import           Tokstyle.LinterSpec (shouldAccept, shouldWarn, testC)


shouldWarn' :: [(FilePath, [Text])] -> [[Text]] -> IO ()
shouldWarn' = shouldWarn ["stale-element"]


shouldAccept' :: [(FilePath, [Text])] -> IO ()
shouldAccept' = shouldAccept ["stale-element"]


vecBoilerplate :: [Text]
vecBoilerplate =
    [ "typedef struct Item { int value; } Item;"
    , "typedef struct Vec { Item *items; uint32_t count; } Vec;"
    , "static Item *vec_get(Vec *v, uint32_t i) {"
    , "  return &v->items[i];"
    , "}"
    , "static void vec_grow(Vec *v) {"
    , "  v->items = (Item *)realloc(v->items, (v->count + 1) * sizeof(Item));"
    , "  ++v->count;"
    , "}"
    ]


spec :: Spec
spec = do
    it "warns when an element pointer is used after a reallocating call" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "int f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow(v);"
            , "  return p->value;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:13:10"
             , "    |"
             , "  11|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  12|   vec_grow(v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  13|   return p->value;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]

    it "accepts reloading the pointer after the reallocating call" $ do
        shouldAccept' (testC $ vecBoilerplate ++
            [ "int f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow(v);"
            , "  p = vec_get(v, 0);"
            , "  return p->value;"
            , "}"
            ])

    it "warns on direct realloc in the same function" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "int f(Vec *v) {"
            , "  Item *p = &v->items[0];"
            , "  v->items = (Item *)realloc(v->items, 8 * sizeof(Item));"
            , "  return p->value;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `realloc` [-Wstale-element]"
             , "   --> test.c:13:10"
             , "    |"
             , "  11|   Item *p = &v->items[0];"
             , "    |              ^"
             , "    |              |"
             , "    |              borrowed from `Vec.items` here"
             , "  12|   v->items = (Item *)realloc(v->items, 8 * sizeof(Item));"
             , "    |                      ^^^^^^^"
             , "    |                      |"
             , "    |                      `realloc` may reallocate or free `Vec.items`"
             , "  13|   return p->value;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]

    it "ignores dead #if 0 branches" $ do
        shouldAccept' (testC $ vecBoilerplate ++
            [ "int f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow(v);"
            , "#if 0"
            , "  return p->value;"
            , "#endif /* 0 */"
            , "  return 0;"
            , "}"
            ])

    it "does not treat non-additive binary expressions as element borrows" $ do
        shouldAccept' (testC $ vecBoilerplate ++
            [ "static bool use_bool(bool b) { return b; }"
            , "bool f(Vec *v) {"
            , "  bool has = v->items != nullptr;"
            , "  vec_grow(v);"
            , "  return use_bool(has);"
            , "}"
            ])

    it "accepts a fresh pointer returned by a mutating push function" $ do
        shouldAccept' (testC $ vecBoilerplate ++
            [ "static Item *vec_push(Vec *v) {"
            , "  vec_grow(v);"
            , "  return &v->items[v->count - 1];"
            , "}"
            , "int f(Vec *v) {"
            , "  Item *p = vec_push(v);"
            , "  return p->value;"
            , "}"
            ])

    it "resets stale state on a fresh declaration in a loop" $ do
        shouldAccept' (testC $ vecBoilerplate ++
            [ "int f(Vec *v, uint32_t n) {"
            , "  int sum = 0;"
            , "  for (uint32_t i = 0; i < n; ++i) {"
            , "    Item *p = vec_get(v, 0);"
            , "    sum += p->value;"
            , "    vec_grow(v);"
            , "  }"
            , "  return sum;"
            , "}"
            ])

    it "warns when a mutating call occurs inside an if condition" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "static bool vec_try_grow(Vec *v) {"
            , "  vec_grow(v);"
            , "  return true;"
            , "}"
            , "int f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  if (!vec_try_grow(v)) {"
            , "    return -1;"
            , "  }"
            , "  return p->value;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_try_grow` [-Wstale-element]"
             , "   --> test.c:19:10"
             , "    |"
             , "  15|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  16|   if (!vec_try_grow(v)) {"
             , "    |        ^^^^^^^^^^^^"
             , "    |        |"
             , "    |        `vec_try_grow` may reallocate or free `Vec.items`"
             , "  19|   return p->value;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]

    it "warns when a stale pointer is dereferenced on the RHS of its own reassignment" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "int f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow(v);"
            , "  p = vec_get(v, p->value);"
            , "  return p->value;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:13:18"
             , "    |"
             , "  11|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  12|   vec_grow(v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  13|   p = vec_get(v, p->value);"
             , "    |                  ^"
             , "    |                  |"
             , "    |                  used here after possible reallocation"
             ]]

    it "does not false-positive on a reload or conditional grow inside a switch case" $ do
        shouldAccept' (testC $ vecBoilerplate ++
            [ "int f(Vec *v, int kind, bool grow) {"
            , "  Item *p = vec_get(v, 0);"
            , "  switch (kind) {"
            , "    case 0: {"
            , "      if (grow) {"
            , "        vec_grow(v);"
            , "        return 0;"
            , "      }"
            , "      return p->value;"
            , "    }"
            , "    default: {"
            , "      return 0;"
            , "    }"
            , "  }"
            , "}"
            ])

    it "does not treat sizeof(*p) as a dereference" $ do
        shouldAccept' (testC $ vecBoilerplate ++
            [ "size_t f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow(v);"
            , "  return sizeof(*p);"
            , "}"
            ])

    it "warns when invalidation and dereference happen in the same && condition" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "static bool vec_try_grow(Vec *v) {"
            , "  vec_grow(v);"
            , "  return true;"
            , "}"
            , "int f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  if (vec_try_grow(v) && p->value > 0) {"
            , "    return 1;"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_try_grow` [-Wstale-element]"
             , "   --> test.c:16:26"
             , "    |"
             , "  15|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  16|   if (vec_try_grow(v) && p->value > 0) {"
             , "    |       ^^^^^^^^^^^^"
             , "    |       |"
             , "    |       `vec_try_grow` may reallocate or free `Vec.items`"
             , "    |                          ^"
             , "    |                          |"
             , "    |                          used here after possible reallocation"
             ]]

    it "warns when returning a stale element pointer" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "Item *f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow(v);"
            , "  return p;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:13:10"
             , "    |"
             , "  11|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  12|   vec_grow(v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  13|   return p;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]

    it "warns when a stack-allocated struct is mutated via &v" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "int f(void) {"
            , "  Vec v = {0};"
            , "  Item *p = &v.items[0];"
            , "  vec_grow(&v);"
            , "  return p->value;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:14:10"
             , "    |"
             , "  12|   Item *p = &v.items[0];"
             , "    |              ^"
             , "    |              |"
             , "    |              borrowed from `Vec.items` here"
             , "  13|   vec_grow(&v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  14|   return p->value;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]

    it "warns when a realloc wrapper takes &v->items by pointer-to-pointer" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "static int realloc_items(Item **array, uint32_t num) {"
            , "  Item *tmp = (Item *)realloc(*array, num * sizeof(Item));"
            , "  if (tmp == nullptr) {"
            , "    return -1;"
            , "  }"
            , "  *array = tmp;"
            , "  return 0;"
            , "}"
            , "static void vec_grow_via_addr(Vec *v) {"
            , "  if (realloc_items(&v->items, v->count + 1) == 0) {"
            , "    ++v->count;"
            , "  }"
            , "}"
            , "int f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow_via_addr(v);"
            , "  return p->value;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow_via_addr` [-Wstale-element]"
             , "   --> test.c:26:10"
             , "    |"
             , "  24|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  25|   vec_grow_via_addr(v);"
             , "    |   ^^^^^^^^^^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow_via_addr` may reallocate or free `Vec.items`"
             , "  26|   return p->value;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]

    it "propagates staleness through pointer copy and pointer arithmetic" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "int f(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow(v);"
            , "  Item *q = p + 1;"
            , "  return q->value;"
            , "}"
            ])
            [[ "error: pointer `q` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:14:10"
             , "    |"
             , "  11|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  12|   vec_grow(v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  14|   return q->value;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]

    it "detaches borrows when the owning struct pointer variable is reassigned" $ do
        shouldAccept' (testC $ vecBoilerplate ++
            [ "int f(Vec *vecs, uint32_t n) {"
            , "  Item *saved = nullptr;"
            , "  for (uint32_t i = 0; i < n; ++i) {"
            , "    Vec *v = &vecs[i];"
            , "    if (i == 0) {"
            , "      saved = vec_get(v, 0);"
            , "    } else {"
            , "      vec_grow(v);"
            , "    }"
            , "  }"
            , "  return saved != nullptr ? saved->value : 0;"
            , "}"
            ])

    it "does not treat integer field arithmetic with mem_vrealloc as a stale pointer" $ do
        shouldAccept' (testC
            [ "typedef struct Memory Memory;"
            , "typedef struct Item { int value; } Item;"
            , "typedef struct Vec { const Memory *mem; Item *items; uint32_t count; } Vec;"
            , "void *mem_vrealloc(const Memory *mem, void *ptr, uint32_t count, uint32_t size);"
            , "static void vec_grow(Vec *v) {"
            , "  v->items = (Item *)mem_vrealloc(v->mem, v->items, v->count, sizeof(Item));"
            , "  ++v->count;"
            , "}"
            , "uint32_t f(Vec *v) {"
            , "  const uint32_t expected = v->count + 1;"
            , "  vec_grow(v);"
            , "  return expected;"
            , "}"
            ])

    it "warns inside stacked switch cases and across p += 1 / return p + 1 / use(p + 1)" $ do
        shouldWarn' (testC $ vecBoilerplate ++
            [ "int f(Vec *v, int kind) {"
            , "  Item *p = vec_get(v, 0);"
            , "  switch (kind) {"
            , "    case 0:"
            , "    case 1: {"
            , "      vec_grow(v);"
            , "      return p->value;"
            , "    }"
            , "    default: {"
            , "      return 0;"
            , "    }"
            , "  }"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:16:14"
             , "    |"
             , "  11|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  15|       vec_grow(v);"
             , "    |       ^^^^^^^^"
             , "    |       |"
             , "    |       `vec_grow` may reallocate or free `Vec.items`"
             , "  16|       return p->value;"
             , "    |              ^"
             , "    |              |"
             , "    |              used here after possible reallocation"
             ]]
        shouldWarn' (testC $ vecBoilerplate ++
            [ "int f_before(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  p += 1;"
            , "  vec_grow(v);"
            , "  return p->value;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:14:10"
             , "    |"
             , "  11|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  13|   vec_grow(v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  14|   return p->value;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]
        shouldWarn' (testC $ vecBoilerplate ++
            [ "Item *f_ret(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow(v);"
            , "  return p + 1;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:13:10"
             , "    |"
             , "  11|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  12|   vec_grow(v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  13|   return p + 1;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]
        shouldWarn' (testC $ vecBoilerplate ++
            [ "void use_item(Item *x);"
            , "void f_arg(Vec *v) {"
            , "  Item *p = vec_get(v, 0);"
            , "  vec_grow(v);"
            , "  use_item(p + 1);"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:14:12"
             , "    |"
             , "  12|   Item *p = vec_get(v, 0);"
             , "    |             ^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  13|   vec_grow(v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  14|   use_item(p + 1);"
             , "    |            ^"
             , "    |            |"
             , "    |            used here after possible reallocation"
             ]]

    it "does not invalidate unassigned allocator fields in custom realloc and tracks v->items, local getters, and &p[1]" $ do
        shouldAccept' (testC
            [ "typedef struct Allocator { int id; } Allocator;"
            , "typedef struct Item { int value; } Item;"
            , "typedef struct Vec { Allocator *alloc; Item *items; uint32_t count; } Vec;"
            , "void *custom_realloc(Allocator *a, void *ptr, uint32_t n);"
            , "static void vec_grow(Vec *v) {"
            , "  v->items = (Item *)custom_realloc(v->alloc, v->items, v->count + 1);"
            , "  ++v->count;"
            , "}"
            , "int f(Vec *v) {"
            , "  Allocator *a = v->alloc;"
            , "  vec_grow(v);"
            , "  return a->id;"
            , "}"
            ])
        shouldWarn' (testC $ vecBoilerplate ++
            [ "static Item *vec_get_local(Vec *v, uint32_t i) {"
            , "  Item *res = &v->items[i];"
            , "  return res;"
            , "}"
            , "int f_local_and_idx(Vec *v) {"
            , "  Item *p = vec_get_local(v, 0);"
            , "  Item *q = &p[1];"
            , "  vec_grow(v);"
            , "  return q->value;"
            , "}"
            ])
            [[ "error: pointer `q` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:18:10"
             , "    |"
             , "  15|   Item *p = vec_get_local(v, 0);"
             , "    |             ^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  17|   vec_grow(v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  18|   return q->value;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]
        shouldWarn' (testC $ vecBoilerplate ++
            [ "int f_direct(Vec *v) {"
            , "  Item *p = v->items;"
            , "  vec_grow(v);"
            , "  return p->value;"
            , "}"
            ])
            [[ "error: pointer `p` into `Vec.items` may be invalidated by `vec_grow` [-Wstale-element]"
             , "   --> test.c:13:10"
             , "    |"
             , "  11|   Item *p = v->items;"
             , "    |             ^"
             , "    |             |"
             , "    |             borrowed from `Vec.items` here"
             , "  12|   vec_grow(v);"
             , "    |   ^^^^^^^^"
             , "    |   |"
             , "    |   `vec_grow` may reallocate or free `Vec.items`"
             , "  13|   return p->value;"
             , "    |          ^"
             , "    |          |"
             , "    |          used here after possible reallocation"
             ]]

{-# LANGUAGE OverloadedStrings #-}
module Tokstyle.C.Linter.ErrnoClobberSpec (spec) where

import           Data.Text             (Text)
import           Test.Hspec            (Spec, it)

import           Tokstyle.C.LinterSpec (shouldAccept, shouldWarn)


shouldWarn' :: [Text] -> [[Text]] -> IO ()
shouldWarn' = shouldWarn ["errno-clobber"]


shouldAccept' :: [Text] -> IO ()
shouldAccept' = shouldAccept ["errno-clobber"]


prelude :: [Text]
prelude =
    [ "extern int *__errno_location(void);"
    , "extern int recv(int fd, void *buf, unsigned long len, int flags);"
    , "extern void log_msg(const char *msg);"
    ]


spec :: Spec
spec = do
    it "warns when errno is read after an intervening call" $ do
        shouldWarn' (prelude ++
            [ "int read_one(int fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    log_msg(\"fail\");"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `log_msg` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:7:13"
             , "    |"
             , "   6|     log_msg(\"fail\");"
             , "    |     ^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "   7|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]

    it "accepts reading errno immediately before logging" $ do
        shouldAccept' (prelude ++
            [ "int read_one(int fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    int err = (*__errno_location());"
            , "    log_msg(\"fail\");"
            , "    return err;"
            , "  }"
            , "  return 0;"
            , "}"
            ])

    it "warns when a non-trivial function overwrites errno without restoring it" $ do
        shouldWarn' (prelude ++
            [ "void format_err(void) {"
            , "  (*__errno_location()) = 0;"
            , "  log_msg(\"formatted\");"
            , "}"
            ])
            [[ "error: function `format_err` overwrites `errno` without saving and restoring it [-Werrno-clobber]"
             , "   --> test.c:5:4"
             , "    |"
             , "   5|   (*__errno_location()) = 0;"
             , "    |    ^^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |    |"
             , "    |    `errno` modified here"
             ]]

    it "accepts error-reporting helpers that set a non-zero errno and return -1" $ do
        shouldAccept' (prelude ++
            [ "int bad_fd(void) {"
            , "  (*__errno_location()) = 9;"
            , "  return -1;"
            , "}"
            ])

    it "accepts a function that saves and restores errno" $ do
        shouldAccept' (prelude ++
            [ "void format_err(void) {"
            , "  int saved = (*__errno_location());"
            , "  (*__errno_location()) = 0;"
            , "  log_msg(\"formatted\");"
            , "  (*__errno_location()) = saved;"
            , "}"
            ])

    it "accepts saving errno via assignment before restoring it" $ do
        shouldAccept' (prelude ++
            [ "void format_err(void) {"
            , "  int saved;"
            , "  saved = (*__errno_location());"
            , "  (*__errno_location()) = 0;"
            , "  log_msg(\"formatted\");"
            , "  (*__errno_location()) = saved;"
            , "}"
            ])

    it "does not treat mutually exclusive ternary branches as sequential clobbering" $ do
        shouldAccept' (prelude ++
            [ "extern int log_ok(void);"
            , "int read_one(int fd, char *buf) {"
            , "  int r = recv(fd, buf, 1, 0);"
            , "  return (r >= 0) ? log_ok() : (*__errno_location());"
            , "}"
            ])

    it "accepts clearing errno = 0 before strtoul" $ do
        shouldAccept' (prelude ++
            [ "extern unsigned long strtoul(const char *s, char **end, int base);"
            , "int parse_u32(const char *s, unsigned long *out) {"
            , "  char *end = 0;"
            , "  (*__errno_location()) = 0;"
            , "  unsigned long v = strtoul(s, &end, 10);"
            , "  if ((*__errno_location()) != 0 || end == s) {"
            , "    return -1;"
            , "  }"
            , "  *out = v;"
            , "  return 0;"
            , "}"
            ])

    it "resets clobbered state when a subsequent POSIX setter like malloc is called" $ do
        shouldAccept' (prelude ++
            [ "extern int close(int fd);"
            , "extern void *malloc(unsigned long n);"
            , "int f(int fd, unsigned long n) {"
            , "  close(fd);"
            , "  log_msg(\"closed\");"
            , "  void *p = malloc(n);"
            , "  if (!p) {"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])

    it "clears Fresh on malloc success so a later cross-TU I/O wrapper is not blamed" $ do
        shouldAccept' (prelude ++
            [ "extern void *malloc(unsigned long n);"
            , "extern int net_recv_ext(int fd, void *buf, unsigned long n);"
            , "int f(int fd) {"
            , "  void *buf = malloc(64);"
            , "  if (!buf) {"
            , "    return -1;"
            , "  }"
            , "  if (net_recv_ext(fd, buf, 64) < 0) {"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])

    it "does not classify a void logging helper calling fwrite as an errno setter" $ do
        shouldWarn' (prelude ++
            [ "extern unsigned long fwrite(const void *p, unsigned long sz, unsigned long n, void *s);"
            , "extern void *stderr;"
            , "static void log_err(const char *msg) {"
            , "  fwrite(msg, 1, 4, stderr);"
            , "}"
            , "int f(int fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    log_err(\"fail\");"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `log_err` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:12:13"
             , "    |"
             , "  11|     log_err(\"fail\");"
             , "    |     ^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "  12|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]

    it "warns when errno is clobbered after connect() != 0 (zero-on-success syscall)" $ do
        shouldWarn' (prelude ++
            [ "extern int connect(int fd, const void *addr, unsigned long len);"
            , "int f(int fd, const void *addr, unsigned long len) {"
            , "  if (connect(fd, addr, len) != 0) {"
            , "    log_msg(\"connect failed\");"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `log_msg` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:8:13"
             , "    |"
             , "   7|     log_msg(\"connect failed\");"
             , "    |     ^^^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "   8|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]

    it "does not let an unrelated local decl hijack Fresh's tracked return variable" $ do
        shouldWarn' (prelude ++
            [ "int f(int fd, char *buf) {"
            , "  int r = recv(fd, buf, 1, 0);"
            , "  int retry = 1;"
            , "  if (r < 0) {"
            , "    if (retry) {"
            , "      log_msg(\"fail\");"
            , "      return (*__errno_location());"
            , "    }"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `log_msg` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:10:15"
             , "    |"
             , "   9|       log_msg(\"fail\");"
             , "    |       ^^^^^^^^^^^^^^^"
             , "    |       |"
             , "    |       may clobber `errno` here"
             , "  10|       return (*__errno_location());"
             , "    |               ^^^^^^^^^^^^^^^^^^^"
             , "    |               |"
             , "    |               `errno` read here"
             ]]

    it "does not blame an error-checked cross-TU wrapper after an unchecked close()" $ do
        shouldAccept' (prelude ++
            [ "extern int close(int fd);"
            , "extern int net_recv_ext(int fd, char *buf, unsigned long n);"
            , "int f(int old_fd, int fd, char *buf) {"
            , "  close(old_fd);"
            , "  if (net_recv_ext(fd, buf, 64) < 0) {"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])

    it "preserves Clobbered across a branch predicate call like is_connected()" $ do
        shouldWarn' (prelude ++
            [ "extern int is_connected(void);"
            , "int g(int fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    log_msg(\"fail\");"
            , "    if (is_connected()) {"
            , "      return (*__errno_location());"
            , "    }"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `log_msg` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:9:15"
             , "    |"
             , "   7|     log_msg(\"fail\");"
             , "    |     ^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "   9|       return (*__errno_location());"
             , "    |               ^^^^^^^^^^^^^^^^^^^"
             , "    |               |"
             , "    |               `errno` read here"
             ]]

    it "does not classify a non-void logging helper calling fwrite as an errno setter" $ do
        shouldWarn' (prelude ++
            [ "extern unsigned long fwrite(const void *p, unsigned long sz, unsigned long n, void *s);"
            , "extern void *stderr;"
            , "static int log_err_rc(const char *msg) {"
            , "  fwrite(msg, 1, 4, stderr);"
            , "  return 1;"
            , "}"
            , "int f(int fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    log_err_rc(\"fail\");"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `log_err_rc` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:13:13"
             , "    |"
             , "  12|     log_err_rc(\"fail\");"
             , "    |     ^^^^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "  13|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]

    it "clears Fresh on NULL ((void *)0) pointer check" $ do
        shouldAccept' (prelude ++
            [ "extern void *malloc(unsigned long n);"
            , "extern int net_send_ext(int fd, void *buf, unsigned long n);"
            , "int with_null(int fd) {"
            , "  void *buf = malloc(64);"
            , "  if (buf == ((void *)0)) {"
            , "    return -1;"
            , "  }"
            , "  if (net_send_ext(fd, buf, 64) != 0) {"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])

    it "warns when errno is clobbered between an initial errno check and a second read" $ do
        shouldWarn' (prelude ++
            [ "int f(int fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    if ((*__errno_location()) == 11) {"
            , "      return 0;"
            , "    }"
            , "    log_msg(\"recv failed\");"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `log_msg` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:10:13"
             , "    |"
             , "   9|     log_msg(\"recv failed\");"
             , "    |     ^^^^^^^^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "  10|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]

    it "does not blame a variable-bound cross-TU I/O wrapper after close()" $ do
        shouldAccept' (prelude ++
            [ "extern int close(int fd);"
            , "extern int net_recv_ext(int fd, char *buf, unsigned long n);"
            , "int f(int old_fd, int fd, char *buf) {"
            , "  close(old_fd);"
            , "  int r = net_recv_ext(fd, buf, 64);"
            , "  if (r < 0) {"
            , "    return (*__errno_location());"
            , "  }"
            , "  return r;"
            , "}"
            ])

    it "does not let short-circuiting && on success pollute the failure branch" $ do
        shouldAccept' (prelude ++
            [ "extern int log_ok(void);"
            , "int f(int fd, char *buf) {"
            , "  int r = recv(fd, buf, 1, 0);"
            , "  if (r >= 0 && log_ok()) {"
            , "    return r;"
            , "  }"
            , "  if (r < 0) {"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])

    it "warns on errno = 0 inside a single top-level if statement" $ do
        shouldWarn' (prelude ++
            [ "void f(int flag) {"
            , "  if (flag) {"
            , "    (*__errno_location()) = 0;"
            , "    log_msg(\"x\");"
            , "  }"
            , "}"
            ])
            [[ "error: function `f` overwrites `errno` without saving and restoring it [-Werrno-clobber]"
             , "   --> test.c:6:6"
             , "    |"
             , "   6|     (*__errno_location()) = 0;"
             , "    |      ^^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |      |"
             , "    |      `errno` modified here"
             ]]

    it "ignores unreachable back-edge of do { ... } while (0) logging macros" $ do
        shouldAccept' (prelude ++
            [ "extern const char *fmt_err(int err);"
            , "int f(int fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    if ((*__errno_location()) == 4) {"
            , "      return 0;"
            , "    }"
            , "    do {"
            , "      log_msg(fmt_err((*__errno_location())));"
            , "    } while (0);"
            , "    return -1;"
            , "  }"
            , "  return 0;"
            , "}"
            ])

    it "unwraps assignment-in-condition checks for malloc, recv, and cross-TU wrappers" $ do
        shouldAccept' (prelude ++
            [ "extern void *malloc(unsigned long n);"
            , "extern int close(int fd);"
            , "extern int net_send_ext(int fd, void *buf, unsigned long n);"
            , "extern int net_recv_ext(int fd, char *buf, unsigned long n);"
            , "int case1a(int fd) {"
            , "  void *buf;"
            , "  if ((buf = malloc(64)) == ((void *)0)) { return -1; }"
            , "  if (net_send_ext(fd, buf, 64) != 0) { return (*__errno_location()); }"
            , "  return 0;"
            , "}"
            , "int case1b(int old_fd, int fd, char *buf) {"
            , "  close(old_fd);"
            , "  int r;"
            , "  if ((r = net_recv_ext(fd, buf, 64)) < 0) { return (*__errno_location()); }"
            , "  return r;"
            , "}"
            , "int case1c(int fd, char *buf) {"
            , "  int r;"
            , "  if ((r = recv(fd, buf, 1, 0)) >= 0) { log_msg(\"ok\"); }"
            , "  if (r < 0) { return (*__errno_location()); }"
            , "  return r;"
            , "}"
            ])

    it "clears Clobbered on failure branch of a variable-bound wrapper even after an intervening call" $ do
        shouldAccept' (prelude ++
            [ "extern int close(int fd);"
            , "extern int net_recv_ext(int fd, char *buf, unsigned long n);"
            , "int f(int old_fd, int fd, char *buf) {"
            , "  close(old_fd);"
            , "  log_msg(\"closed\");"
            , "  int r = net_recv_ext(fd, buf, 64);"
            , "  if (r < 0) {"
            , "    return (*__errno_location());"
            , "  }"
            , "  return r;"
            , "}"
            ])

    it "still warns when a clobbering call like snprintf succeeds before reading errno" $ do
        shouldWarn' (prelude ++
            [ "extern int snprintf(char *buf, unsigned long n, const char *fmt);"
            , "int f(int fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    if (snprintf(buf, 64, \"err\") < 0) {"
            , "      return -1;"
            , "    }"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `snprintf` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:10:13"
             , "    |"
             , "   7|     if (snprintf(buf, 64, \"err\") < 0) {"
             , "    |         ^^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |         |"
             , "    |         may clobber `errno` here"
             , "  10|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]

    it "inherits wrapped syscall return convention and checks preservers before setters" $ do
        shouldAccept' (prelude ++
            [ "extern int net_send_ext(int fd, char *buf, unsigned long n);"
            , "static int my_recv(int fd, char *buf) { return recv(fd, buf, 1, 0); }"
            , "int f(int fd, char *buf) {"
            , "  if (my_recv(fd, buf) < 0) { return -1; }"
            , "  if (net_send_ext(fd, buf, 1) != 0) { return (*__errno_location()); }"
            , "  return 0;"
            , "}"
            ])
        shouldWarn' (prelude ++
            [ "extern int write(int fd, const void *buf, unsigned long n);"
            , "static int safe_log_write(int fd, const char *s) {"
            , "  int saved = (*__errno_location());"
            , "  int r = write(fd, s, 4);"
            , "  (*__errno_location()) = saved;"
            , "  return r;"
            , "}"
            , "int f(int fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    log_msg(\"clobbered\");"
            , "    safe_log_write(2, \"note\");"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `log_msg` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:15:13"
             , "    |"
             , "  13|     log_msg(\"clobbered\");"
             , "    |     ^^^^^^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "  15|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]

    it "classifies _Bool syscall wrappers as truthy-on-success and excludes side-effect write helpers" $ do
        shouldWarn' (prelude ++
            [ "extern int connect(int fd, const void *addr, unsigned long len);"
            , "static _Bool my_connect(int fd, const void *addr, unsigned long len) {"
            , "  return connect(fd, addr, len) == 0;"
            , "}"
            , "int f(int fd, const void *addr, unsigned long len) {"
            , "  if (!my_connect(fd, addr, len)) {"
            , "    log_msg(\"connect failed\");"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `log_msg` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:11:13"
             , "    |"
             , "  10|     log_msg(\"connect failed\");"
             , "    |     ^^^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "  11|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]
        shouldAccept' (prelude ++
            [ "extern int connect(int fd, const void *addr, unsigned long len);"
            , "extern int net_send_ext(int fd, const void *buf, unsigned long len);"
            , "static _Bool my_connect(int fd, const void *addr, unsigned long len) {"
            , "  return connect(fd, addr, len) == 0;"
            , "}"
            , "int g(int fd, const void *addr, unsigned long len, const void *buf) {"
            , "  if (!my_connect(fd, addr, len)) { return -1; }"
            , "  log_msg(\"connected\");"
            , "  if (net_send_ext(fd, buf, 4) != 0) { return (*__errno_location()); }"
            , "  return 0;"
            , "}"
            ])
        shouldWarn' (prelude ++
            [ "extern long write(int fd, const void *buf, unsigned long count);"
            , "static int write_log(int log_fd, const char *msg) { write(log_fd, msg, 4); return 0; }"
            , "int h(int fd, int log_fd, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    write_log(log_fd, \"fail\");"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `write_log` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:9:13"
             , "    |"
             , "   8|     write_log(log_fd, \"fail\");"
             , "    |     ^^^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "   9|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]

    it "refines n == 0 EOF checks, negated comparisons !(r < 0), mmap, and inet_pton" $ do
        shouldAccept' (prelude ++
            [ "extern void *mmap(void *a, unsigned long l, int p, int fl, int fd, long o);"
            , "extern int inet_pton(int af, const char *src, void *dst);"
            , "extern int net_send_ext(int fd, const void *buf, unsigned long len);"
            , "int f_eof(int fd, char *buf) {"
            , "  int n = recv(fd, buf, 64, 0);"
            , "  if (n == 0) { log_msg(\"eof\"); }"
            , "  if (n < 0) { return (*__errno_location()); }"
            , "  return n;"
            , "}"
            , "int f_neg(int fd, char *buf) {"
            , "  int r = recv(fd, buf, 1, 0);"
            , "  if (!(r < 0)) { log_msg(\"ok\"); }"
            , "  if (r < 0) { return (*__errno_location()); }"
            , "  return r;"
            , "}"
            , "int f_mmap(int fd, int sock, void *buf) {"
            , "  void *p = mmap(0, 4096, 1, 2, fd, 0);"
            , "  if (p == (void *)-1) { return -1; }"
            , "  log_msg(\"mapped\");"
            , "  if (net_send_ext(sock, buf, 4) != 0) { return (*__errno_location()); }"
            , "  return 0;"
            , "}"
            , "int f_pton(int sock, const char *src, void *dst, void *buf) {"
            , "  if (inet_pton(2, src, dst) != 1) { return -1; }"
            , "  log_msg(\"parsed\");"
            , "  if (net_send_ext(sock, buf, 4) != 0) { return (*__errno_location()); }"
            , "  return 0;"
            , "}"
            ])

    it "handles while(1) EINTR retry loops, cross-TU bool/ptr wrappers, clear helpers, and POSIX zero idioms" $ do
        shouldAccept' (prelude ++
            [ "extern int close(int fd);"
            , "extern _Bool external_recv(int fd, char *buf);"
            , "extern void *getpwnam(const char *name);"
            , "void net_clear_error(const void *ns) {"
            , "  (void)ns;"
            , "  (*__errno_location()) = 0;"
            , "}"
            , "int lookup_user(const char *name) {"
            , "  (*__errno_location()) = 0;"
            , "  void *pw = getpwnam(name);"
            , "  if (!pw && (*__errno_location()) != 0) { return -1; }"
            , "  return 0;"
            , "}"
            , "int retry_recv(int fd, char *buf) {"
            , "  int n;"
            , "  while (1) {"
            , "    n = recv(fd, buf, 64, 0);"
            , "    if (n < 0 && (*__errno_location()) == 4) {"
            , "      log_msg(\"retrying\");"
            , "      continue;"
            , "    }"
            , "    break;"
            , "  }"
            , "  if (n < 0) { return (*__errno_location()); }"
            , "  return n;"
            , "}"
            , "int after_close_bool(int old_fd, int fd, char *buf) {"
            , "  close(old_fd);"
            , "  log_msg(\"closed\");"
            , "  if (!external_recv(fd, buf)) { return (*__errno_location()); }"
            , "  return 0;"
            , "}"
            ])

    it "catches early-return partial errno restorers" $ do
        shouldWarn' (prelude ++
            [ "extern int close(int fd);"
            , "static void bad_preserver(int fd, int early) {"
            , "  int saved = (*__errno_location());"
            , "  close(fd);"
            , "  if (early) { return; }"
            , "  (*__errno_location()) = saved;"
            , "}"
            , "int f(int fd, int other, char *buf) {"
            , "  if (recv(fd, buf, 1, 0) < 0) {"
            , "    bad_preserver(other, 1);"
            , "    return (*__errno_location());"
            , "  }"
            , "  return 0;"
            , "}"
            ])
            [[ "error: `errno` read after intervening call to `bad_preserver` which may clobber it [-Werrno-clobber]"
             , "   --> test.c:14:13"
             , "    |"
             , "  13|     bad_preserver(other, 1);"
             , "    |     ^^^^^^^^^^^^^^^^^^^^^^^"
             , "    |     |"
             , "    |     may clobber `errno` here"
             , "  14|     return (*__errno_location());"
             , "    |             ^^^^^^^^^^^^^^^^^^^"
             , "    |             |"
             , "    |             `errno` read here"
             ]]

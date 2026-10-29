{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE Strict            #-}
{-# LANGUAGE TupleSections     #-}
-- | Checks for POSIX `errno` clobbering:
-- 1. Reading `errno` (or an `errno`-returning wrapper) after an intervening
--    function call that may overwrite `errno` before it is read.
-- 2. Zeroing `errno = 0` in a function without saving and restoring it
--    (except trivial clear-errno wrappers and the POSIX zero-call-check idiom).
module Tokstyle.C.Linter.ErrnoClobber (descr) where

import           Control.Monad                 (forM_, when)
import qualified Data.List                     as List
import           Data.Map.Strict               (Map)
import qualified Data.Map.Strict               as Map
import           Data.Maybe                    (mapMaybe)
import           Data.Set                      (Set)
import qualified Data.Set                      as Set
import           Data.Text                     (Text)
import qualified Data.Text                     as Text
import           Language.C.Analysis.SemRep    (FunDef (..), FunType (..),
                                                GlobalDecls (..),
                                                IdentDecl (..), IntType (..),
                                                Type (..), TypeName (..),
                                                declIdent, declType)
import           Language.C.Analysis.TravMonad (Trav)
import           Language.C.Analysis.TypeUtils (canonicalType)
import           Language.C.Data.Ident         (Ident (..), identToString)
import           Language.C.Data.Node          (NodeInfo)
import           Language.C.Syntax.AST
import           Language.C.Syntax.Constants   (getCInteger)
import           Language.Cimple.Diagnostics   (DiagnosticSpan (..))
import           Prettyprinter                 (pretty, (<+>))
import           Tokstyle.Analysis.Dataflow    (Dataflow (..), solve)
import           Tokstyle.C.Analysis.CFG       (CFG, EdgeType (..), Node (..),
                                                NodeKind (..), endsPath,
                                                fromFunDef)
import           Tokstyle.C.Analysis.Syntax    (everyExpr, exprChildren,
                                                initExprs, localDecls,
                                                statExprs, stats)
import           Tokstyle.C.Analysis.Types     (funType)
import           Tokstyle.C.Env                (DiagnosticLevel (..), Env,
                                                posAndLen, recordRichError)
import           Tokstyle.C.TravUtils          (backticks)


-- | Recognise preprocessed `errno` expressions across glibc, musl, BSD, macOS,
-- and Windows (`*__errno_location()`, `*__error()`, `*_errno()`, or `errno`).
isErrnoLocationCall :: CExpr -> Bool
isErrnoLocationCall = \case
    CCall (CVar (Ident n _ _) _) [] _ ->
        n `elem` ["__errno_location", "__error", "_errno", "__errno"]
    _ -> False

isErrnoExpr :: Set String -> CExpr -> Bool
isErrnoExpr errnoReaders = \case
    CVar (Ident "errno" _ _) _ -> True
    CUnary CIndOp inner _      -> isErrnoLocationCall inner
    CCall (CVar (Ident n _ _) _) [] _ ->
        n == "WSAGetLastError" || n `Set.member` errnoReaders
    _ -> False

-- | Return-value error convention for an `errno`-setting call.
data ErrnoRetConv
    = NullOnFail
    -- ^ Returns NULL/false/0 on failure and non-null/true on success (e.g. `malloc`, `_Bool` wrappers).
    | ZeroOnSuccess
    -- ^ Returns 0 on success and -1 / non-zero on failure (e.g. `connect`, `close`).
    | NegOnFail
    -- ^ Returns >= 0 on success and < 0 on failure (e.g. `recv`, `open`, `socket`).
    deriving (Eq, Show)

-- | Standard POSIX / C library functions that set `errno` on failure.
posixErrnoSetters :: Map String ErrnoRetConv
posixErrnoSetters = Map.fromList $
    map (, NullOnFail)
        [ "fopen", "malloc", "calloc", "realloc" ]
    ++ map (, ZeroOnSuccess)
        [ "connect", "bind", "listen", "getsockopt", "setsockopt"
        , "getsockname", "getpeername", "shutdown", "close", "fclose"
        , "fflush", "stat", "unlink", "clock_gettime"
        ]
    ++ map (, NegOnFail)
        [ "recv", "recvfrom", "send", "sendto", "accept", "socket"
        , "select", "poll", "epoll_create1", "epoll_wait", "epoll_ctl"
        , "read", "write", "open", "fcntl", "ioctl", "lseek"
        ]

-- | Core I/O / socket / file syscalls that a same-TU wrapper function can
-- plausibly wrap as an `errno`-setting helper.
wrappableIoSetters :: Set String
wrappableIoSetters = Set.fromList
    [ "recv", "recvfrom", "send", "sendto", "connect", "accept", "socket"
    , "bind", "listen", "getsockopt", "setsockopt", "getsockname", "getpeername"
    , "shutdown", "select", "poll", "epoll_create1", "epoll_wait", "epoll_ctl"
    , "read", "write", "open", "fcntl", "ioctl"
    ]

-- | Functions that never clobber `errno` (or exist only to read/clear/translate it).
errnoSafeCalls :: Set String
errnoSafeCalls = Set.fromList
    [ "__errno_location", "__error", "_errno", "__errno"
    , "WSAGetLastError", "WSASetLastError"
    , "memset", "memcpy", "memmove", "memcmp", "strlen", "strcmp", "strncmp"
    , "htons", "htonl", "ntohs", "ntohl"
    ]

-- | Infer functions in this TU that simply return `errno` (e.g. `net_error`).
inferErrnoReaders :: [FunDef] -> Set String
inferErrnoReaders fds = Set.fromList $ mapMaybe readerOf fds
  where
    readerOf (FunDef decl body _) = case [ e | CReturn (Just e) _ <- stats body ] of
        [e] | isErrnoExpr Set.empty e -> Just (identToString (declIdent decl))
        _                             -> Nothing

-- | Infer non-void functions in this TU that wrap a core POSIX I/O syscall
-- and propagate or test its result (excluding preservers and side-effect helpers).
inferErrnoSetters :: Set String -> [FunDef] -> Map String ErrnoRetConv
inferErrnoSetters preservers fds =
    Map.union posixErrnoSetters (Map.fromList $ mapMaybe inferOne fds)
  where
    inferOne (FunDef d body _) =
        let name = identToString (declIdent d)
            retExprs = [ e | CReturn (Just e) _ <- stats body ]
            ioCallsIn e =
                [ n
                | CCall (CVar (Ident n _ _) _) _ _ <- everyExpr e
                , n `Set.member` wrappableIoSetters
                ]
            ioVars = Set.fromList $
                [ identToString i
                | CDecl _ ds _ <- localDecls body
                , (Just (CDeclr (Just i) _ _ _ _), Just (CInitExpr e _), _) <- ds
                , not (null (ioCallsIn e))
                ]
                ++ [ identToString i
                   | expr <- statExprs body
                   , CAssign CAssignOp (CVar i _) e _ <- everyExpr expr
                   , not (null (ioCallsIn e))
                   ]
            mentionsIo e = not (null (ioCallsIn e))
                || any (\case CVar (Ident v _ _) _ -> v `Set.member` ioVars; _ -> False) (everyExpr e)
            allCalls = concatMap ioCallsIn (statExprs body)
            propagatesResult =
                any mentionsIo retExprs
                || (length retExprs >= 2 && any (\case CIf c _ _ _ -> mentionsIo c; _ -> False) (stats body))
            returnsBool = case funType (declType d) of
                Just (FunType retTy _ _) -> case canonicalType retTy of
                    DirectType (TyIntegral TyBool) _ _ -> True
                    _                                  -> False
                _ -> False
            convs = List.nub (mapMaybe (`Map.lookup` posixErrnoSetters) allCalls)
        in if name `Set.notMember` preservers && not (null allCalls) && propagatesResult
           then case (returnsBool, convs) of
               (True, _)   -> Just (name, NullOnFail)
               (False, [c]) -> Just (name, c)
               _           -> Nothing
           else Nothing

-- | Infer functions in this TU that save `errno` and restore it on every exit.
inferErrnoPreservers :: Set String -> [FunDef] -> Set String
inferErrnoPreservers readers fds = Set.fromList
    [ identToString (declIdent d)
    | fd@(FunDef d _ _) <- fds
    , savesAndRestoresErrno readers fd
    ]

savesAndRestoresErrno :: Set String -> FunDef -> Bool
savesAndRestoresErrno readers fd@(FunDef _ body _) =
    let allExprs = concatMap everyExpr (statExprs body)
        savedVars = Set.fromList $
            [ identToString i
            | CDecl _ ds _ <- localDecls body
            , (Just (CDeclr (Just i) _ _ _ _), Just (CInitExpr e _), _) <- ds
            , isErrnoExpr readers e
            ]
            ++ [ identToString i
               | CAssign CAssignOp (CVar i _) e _ <- allExprs
               , isErrnoExpr readers e
               ]
        isRestore (CAssign CAssignOp lhs (CVar (Ident v _ _) _) _) =
            isErrnoExpr Set.empty lhs && v `Set.member` savedVars
        isRestore _ = False
        mayClobber (CAssign CAssignOp lhs _ _) = isErrnoExpr Set.empty lhs
        mayClobber (CCall (CVar (Ident n _ _) _) _ _) =
            n `Set.notMember` errnoSafeCalls && n `Set.notMember` readers
        mayClobber (CCall _ _ _) = True
        mayClobber _ = False
        nodeExprs (Node _ kind) = case kind of
            StatNode (CExpr (Just e) _)   -> [e]
            StatNode (CReturn (Just e) _) -> [e]
            ExprNode e                    -> [e]
            BranchNode e                  -> [e]
            DeclNode (CDecl _ ds _)       -> [ e | (_, Just ini, _) <- ds, e <- initExprs ini ]
            _                             -> []
        stepN n dirty =
            let es = concatMap everyExpr (nodeExprs n)
            in if any isRestore es then False
               else if any mayClobber es then True
               else dirty
        edgeP (Node _ (BranchNode cond)) edge mst
            | isZeroConst cond && edge == TrueBranch     = Nothing
            | isNonZeroConst cond && edge == FalseBranch = Nothing
            | otherwise                                  = mst
        edgeP _ _ mst = mst
        mergeDirty Nothing b = b
        mergeDirty a Nothing = a
        mergeDirty (Just a) (Just b) = Just (a || b)
        allExitsRestored =
            let (entry, cfg) = fromFunDef fd
                prob = Dataflow
                    { transfer = \n mst -> if endsPath n then Nothing else fmap (stepN n) mst
                    , edgeTransfer = edgeP
                    , merge = mergeDirty
                    , initial = Just False
                    }
                sts = solve entry (cfg :: CFG) prob
            in not $ or
                [ d
                | (node, outEdges) <- Map.toList cfg
                , not (endsPath node)
                , Just (Just st) <- [Map.lookup node sts]
                , (edge, Node _ ExitNode) <- outEdges
                , Just d <- [edgeP node edge (transfer prob node (Just st))]
                ]
    in not (Set.null savedVars) && any isRestore allExprs && allExitsRestored

stripCast :: CExpr -> CExpr
stripCast (CCast _ inner _) = stripCast inner
stripCast e                 = e

intConst :: CExpr -> Maybe Integer
intConst e = case stripCast e of
    CConst (CIntConst c _) -> Just (getCInteger c)
    CUnary CMinOp inner _  -> negate <$> intConst inner
    _                      -> Nothing

isZeroConst :: CExpr -> Bool
isZeroConst e = intConst e == Just 0

isNonZeroConst :: CExpr -> Bool
isNonZeroConst e = maybe False (/= 0) (intConst e)

-- | Normalize a comparison between an expression and an integer constant
-- (putting the non-constant expression on the LHS and flipping `<`/`>`/`<=`/`>=`).
normalizeCmp :: CExpr -> Maybe (CExpr, CBinaryOp, Integer)
normalizeCmp e = case stripCast e of
    CBinary op l r _ | op `elem` [CEqOp, CNeqOp, CLeOp, CLeqOp, CGrOp, CGeqOp] ->
        case (intConst l, intConst r) of
            (Nothing, Just k) -> Just (l, op, k)
            (Just k, Nothing) -> Just (r, flipCmp op, k)
            _                 -> Nothing
    _ -> Nothing
  where
    flipCmp CLeOp  = CGrOp
    flipCmp CGrOp  = CLeOp
    flipCmp CLeqOp = CGeqOp
    flipCmp CGeqOp = CLeqOp
    flipCmp op     = op

errnoZeroSites :: CExpr -> [NodeInfo]
errnoZeroSites e =
    [ ni
    | CAssign CAssignOp lhs rhs ni <- everyExpr e
    , isErrnoExpr Set.empty lhs
    , isZeroConst rhs
    ]

-- | Dataflow state for `errno` freshness.
data ErrnoState
    = Unreachable
    | Unknown
    | Fresh NodeInfo ErrnoRetConv (Maybe String)
    | Clobbered NodeInfo String NodeInfo NodeInfo (Maybe String)
    deriving (Eq, Show)

mergeErrno :: ErrnoState -> ErrnoState -> ErrnoState
mergeErrno Unreachable b = b
mergeErrno a Unreachable = a
mergeErrno a b
    | a == b = a
    | Clobbered s c cn ln mv <- a = Clobbered s c cn ln mv
    | Clobbered s c cn ln mv <- b = Clobbered s c cn ln mv
    | Fresh s conv mv <- a        = Fresh s conv mv
    | Fresh s conv mv <- b        = Fresh s conv mv
    | otherwise                   = Unknown

bindResultVar :: ErrnoState -> ErrnoState -> String -> ErrnoState
bindResultVar stBefore stAfter v = case (stBefore, stAfter) of
    (Fresh ni0 _ _, Fresh ni1 conv _) | ni0 /= ni1            -> Fresh ni1 conv (Just v)
    (Fresh _ _ _,   Fresh _ _ _)                              -> stAfter
    (_,             Fresh ni1 conv _)                         -> Fresh ni1 conv (Just v)
    (Clobbered _ _ _ ln0 _, Clobbered s c cn ln1 _)
        | ln0 /= ln1                                          -> Clobbered s c cn ln1 (Just v)
    (Clobbered _ _ _ _ _,   Clobbered _ _ _ _ _)              -> stAfter
    (_,                     Clobbered s c cn ln1 _)           -> Clobbered s c cn ln1 (Just v)
    _                                                         -> stAfter

-- | Refine `ErrnoState` along a branch edge: clears `Fresh` on the setter's
-- success branch, and clears `Clobbered` on the failure branch of an unknown
-- cross-TU call.
refineExprEdge :: Set String -> Map String ErrnoRetConv -> Set String
               -> CExpr -> EdgeType -> ErrnoState -> ErrnoState
refineExprEdge _ _ _ _ _ Unreachable = Unreachable
refineExprEdge readers setters preservers cond edge st
    | isZeroConst cond && edge == TrueBranch     = Unreachable
    | isNonZeroConst cond && edge == FalseBranch = Unreachable
    | otherwise = case stripCast cond of
        CUnary CNegOp inner _ | isComparison inner ->
            refineExprEdge readers setters preservers inner (flipEdge edge) st
        CBinary CLndOp l r _ | edge == TrueBranch ->
            refineExprEdge readers setters preservers r TrueBranch
                (refineExprEdge readers setters preservers l TrueBranch st)
        CBinary CLorOp l r _ | edge == FalseBranch ->
            refineExprEdge readers setters preservers r FalseBranch
                (refineExprEdge readers setters preservers l FalseBranch st)
        _ -> case st of
            Fresh _ conv mVar
                | matchesEdge (successOnTrue conv mVar cond) -> Unknown
                | otherwise                                  -> st
            Clobbered _ _ _ _ mVar
                | matchesEdge (failOnTrue mVar cond) -> Unknown
                | otherwise                          -> st
            _ -> st
  where
    flipEdge TrueBranch  = FalseBranch
    flipEdge FalseBranch = TrueBranch
    flipEdge e           = e

    matchesEdge = \case
        Just True  -> edge == TrueBranch
        Just False -> edge == FalseBranch
        Nothing    -> False

    isComparison e = case stripCast e of
        CBinary op _ _ _  -> op `elem` [CEqOp, CNeqOp, CLeOp, CLeqOp, CGrOp, CGeqOp, CLndOp, CLorOp]
        CUnary CNegOp x _ -> isComparison x
        _                 -> False

    isUnknownCall e = case stripCast e of
        CCall (CVar (Ident n _ _) _) _ _ ->
            n `Set.notMember` readers
            && n `Map.notMember` setters
            && n `Set.notMember` errnoSafeCalls
            && n `Set.notMember` preservers
        CAssign CAssignOp _ rhs _ -> isUnknownCall rhs
        _ -> False

    matchesClobber mVar e = case stripCast e of
        CVar (Ident v' _ _) _       -> mVar == Just v'
        CAssign CAssignOp lhs rhs _ -> matchesClobber mVar lhs || isUnknownCall rhs
        other                       -> isUnknownCall other

    matchesSetter conv mVar e = case stripCast e of
        CVar (Ident v _ _) _             -> mVar == Just v
        CCall (CVar (Ident n _ _) _) _ _ -> Map.lookup n setters == Just conv
        CAssign CAssignOp lhs rhs _      -> matchesSetter conv mVar lhs || matchesSetter conv mVar rhs
        _                                -> False

    failOnTrue mVar e = case normalizeCmp e of
        Just (lhs, op, k) | matchesClobber mVar lhs -> case (op, k) of
            (CLeOp, 0)   -> Just True
            (CLeqOp, 0)  -> Just True
            (CGeqOp, 0)  -> Just False
            (CGrOp, 0)   -> Just False
            (CEqOp, -1)  -> Just True
            (CNeqOp, -1) -> Just False
            (CEqOp, 0)   -> Just True
            (CNeqOp, 0)  -> Just False
            _            -> Nothing
        _ -> case stripCast e of
            CUnary CNegOp inner _ | matchesClobber mVar inner -> Just True
            inner | matchesClobber mVar inner                 -> Just False
            _                                                 -> Nothing

    successOnTrue conv mVar e = case normalizeCmp e of
        Just (lhs, op, k) | matchesSetter conv mVar lhs -> case (conv, op, k) of
            (NullOnFail,    CEqOp,  0)  -> Just False
            (NullOnFail,    CNeqOp, 0)  -> Just True
            (ZeroOnSuccess, CEqOp,  0)  -> Just True
            (ZeroOnSuccess, CNeqOp, 0)  -> Just False
            (ZeroOnSuccess, CEqOp,  -1) -> Just False
            (ZeroOnSuccess, CNeqOp, -1) -> Just True
            (ZeroOnSuccess, CLeOp,  0)  -> Just False
            (ZeroOnSuccess, CGeqOp, 0)  -> Just True
            (NegOnFail,     CLeOp,  0)  -> Just False
            (NegOnFail,     CLeqOp, 0)  -> Just False
            (NegOnFail,     CGeqOp, 0)  -> Just True
            (NegOnFail,     CGrOp,  0)  -> Just True
            (NegOnFail,     CEqOp,  0)  -> Just True
            (NegOnFail,     CNeqOp, 0)  -> Just False
            (NegOnFail,     CEqOp,  -1) -> Just False
            (NegOnFail,     CNeqOp, -1) -> Just True
            _                           -> Nothing
        _ -> case (conv, stripCast e) of
            (NullOnFail,    CUnary CNegOp x _) | matchesSetter conv mVar x -> Just False
            (NullOnFail,    x)                 | matchesSetter conv mVar x -> Just True
            (ZeroOnSuccess, CUnary CNegOp x _) | matchesSetter conv mVar x -> Just True
            (ZeroOnSuccess, x)                 | matchesSetter conv mVar x -> Just False
            _                                                              -> Nothing

-- | Evaluate an expression, threading `ErrnoState` and collecting clobbered `errno` reads.
stepExpr :: Set String -> Map String ErrnoRetConv -> Set String
         -> ErrnoState -> CExpr -> (ErrnoState, [(NodeInfo, String, NodeInfo)])
stepExpr readers setters preservers = go
  where
    refine = refineExprEdge readers setters preservers

    go Unreachable _ = (Unreachable, [])
    go st (CSizeofExpr _ _) = (st, [])
    go st (CCond c mt e _) =
        let (stC, fC) = go st c
            (stT, fT) = maybe (refine c TrueBranch stC, []) (go (refine c TrueBranch stC)) mt
            (stE, fE) = go (refine c FalseBranch stC) e
        in (mergeErrno stT stE, fC ++ fT ++ fE)
    go st (CBinary CLndOp l r _) =
        let (stL, fL) = go st l
            (stR, fR) = go (refine l TrueBranch stL) r
        in (mergeErrno (refine l FalseBranch stL) stR, fL ++ fR)
    go st (CBinary CLorOp l r _) =
        let (stL, fL) = go st l
            (stR, fR) = go (refine l FalseBranch stL) r
        in (mergeErrno (refine l TrueBranch stL) stR, fL ++ fR)
    go st (CAssign CAssignOp lhs rhs _)
        | isErrnoExpr Set.empty lhs =
            let (_, fR) = go st rhs in (Unknown, fR)
        | CVar (Ident v _ _) _ <- lhs =
            let (st1, f1) = go st rhs in (bindResultVar st st1 v, f1)
        | otherwise =
            let (st1, f1) = go st rhs
                (st2, f2) = go st1 lhs
            in (st2, f1 ++ f2)
    go st e | isErrnoExpr readers e = case st of
        Clobbered _ cName cNi _ _ -> (Unknown, [(annotation e, cName, cNi)])
        _                         -> (st, [])
    go st (CCall fn args ni) =
        let (st1, fArgs) = stepExprs st args
            (st2, fCall) = case fn of
                CVar (Ident n _ _) _
                    | n `Set.member` readers -> case st1 of
                        Clobbered _ cName cNi _ _ -> (Unknown, [(ni, cName, cNi)])
                        _                         -> (st1, [])
                    | n `Set.member` errnoSafeCalls || n `Set.member` preservers -> (st1, [])
                    | Just conv <- Map.lookup n setters -> (Fresh ni conv Nothing, [])
                    | otherwise -> (clobber st1 n ni, [])
                _ -> (clobber st1 "<indirect>" ni, [])
        in (st2, fArgs ++ fCall)
    go st e = stepExprs st (exprChildren e)

    clobber (Fresh setNi _ _) n ni       = Clobbered setNi n ni ni Nothing
    clobber (Clobbered s c cNi _ _) _ ni = Clobbered s c cNi ni Nothing
    clobber other _ _                    = other

    stepExprs st0 = List.foldl' (\(st, fs) ex ->
        let (st', fs') = go st ex in (st', fs ++ fs')) (st0, [])

stepNode :: Set String -> Map String ErrnoRetConv -> Set String
         -> Node -> ErrnoState -> (ErrnoState, [(NodeInfo, String, NodeInfo)])
stepNode _ _ _ _ Unreachable = (Unreachable, [])
stepNode readers setters preservers (Node _ kind) st = case kind of
    StatNode (CExpr (Just e) _)   -> stepExpr readers setters preservers st e
    StatNode (CReturn (Just e) _) -> stepExpr readers setters preservers st e
    ExprNode e                    -> stepExpr readers setters preservers st e
    BranchNode e                  -> stepExpr readers setters preservers st e
    DeclNode (CDecl _ ds _)       -> List.foldl' stepDecl (st, []) ds
    _                             -> (st, [])
  where
    stepDecl (s, fs) (Just (CDeclr (Just (Ident v _ _)) _ _ _ _), Just (CInitExpr e _), _) =
        let (s', fs') = stepExpr readers setters preservers s e
        in (bindResultVar s s' v, fs ++ fs')
    stepDecl (s, fs) (_, Just ini, _) =
        List.foldl' (\(s1, fs1) ex ->
            let (s2, fs2) = stepExpr readers setters preservers s1 ex in (s2, fs1 ++ fs2))
            (s, fs) (initExprs ini)
    stepDecl acc _ = acc

checkFunction :: Set String -> Map String ErrnoRetConv -> Set String -> FunDef -> Trav Env ()
checkFunction readers setters preservers fd@(FunDef decl body _) = do
    let fnName = identToString (declIdent decl)
        -- 1. Check if a non-trivial function zeroes `errno = 0` without saving & restoring it
        -- (allowing trivial clear-errno helpers and the POSIX zero-call-check idiom).
        zeroes = concatMap errnoZeroSites (statExprs body)
        isIgnoredStmt (CBlockStmt (CExpr (Just (CCast (CDecl [CTypeSpec (CVoidType _)] _ _) _ _)) _)) = True
        isIgnoredStmt (CBlockStmt (CReturn Nothing _)) = True
        isIgnoredStmt _ = False
        isTrivialClear = case body of
            CCompound _ items _ -> case filter (not . isIgnoredStmt) items of
                [CBlockStmt (CExpr (Just (CAssign CAssignOp lhs rhs _)) _)] ->
                    isErrnoExpr Set.empty lhs && isZeroConst rhs
                _ -> False
            _ -> False
        allBodyExprs = concatMap everyExpr (statExprs body)
        -- Structural POSIX zero-before-call idiom: sets `errno = 0`, calls a function,
        -- and reads `errno` (other than the LHS of `errno = 0`).
        usesZeroCheckIdiom =
            any (\case CCall (CVar (Ident n _ _) _) _ _ -> n `Set.notMember` errnoSafeCalls && n `Set.notMember` readers; _ -> False) allBodyExprs
            && any isErrnoRead (statExprs body)
        isErrnoRead = \case
            CAssign CAssignOp lhs rhs _ | isErrnoExpr Set.empty lhs -> isErrnoRead rhs
            e | isErrnoExpr readers e -> True
            e -> any isErrnoRead (exprChildren e)
    when (not (null zeroes) && not isTrivialClear && not usesZeroCheckIdiom && fnName `Set.notMember` preservers) $
        forM_ (take 1 zeroes) $ \ni -> do
            let (p, l) = posAndLen ni
            recordRichError ni ErrorLevel
                ("function" <+> backticks (pretty fnName) <+> "overwrites `errno` without saving and restoring it")
                [DiagnosticSpan p l ["`errno` modified here"]]
                []

    -- 2. Intraprocedural CFG check for reading `errno` after an intervening call.
    let (entry, cfg) = fromFunDef fd
        problem = Dataflow
            { transfer = \n st ->
                if endsPath n then Unreachable
                else fst (stepNode readers setters preservers n st)
            , edgeTransfer = \node edge st -> case node of
                Node _ (BranchNode cond) -> refineExprEdge readers setters preservers cond edge st
                _                        -> st
            , merge = mergeErrno
            , initial = Unknown
            }
        states = solve entry (cfg :: CFG) problem
        findings = List.nubBy (\(a, _, _) (b, _, _) -> a == b)
            [ f
            | (n, st0) <- Map.toList states
            , f <- snd (stepNode readers setters preservers n st0)
            ]
    forM_ findings $ \(readNi, clobName, clobNi) -> do
        let (rPos, rLen) = posAndLen readNi
            (cPos, cLen) = posAndLen clobNi
        recordRichError readNi ErrorLevel
            ("`errno` read after intervening call to" <+> backticks (pretty clobName) <+> "which may clobber it")
            [ DiagnosticSpan cPos cLen ["may clobber `errno` here"]
            , DiagnosticSpan rPos rLen ["`errno` read here"]
            ]
            []

analyse :: GlobalDecls -> Trav Env ()
analyse (GlobalDecls objs _ _) = do
    let fds        = [ fd | FunctionDef fd <- Map.elems objs ]
        readers    = inferErrnoReaders fds
        preservers = inferErrnoPreservers readers fds
        setters    = inferErrnoSetters preservers fds
    mapM_ (checkFunction readers setters preservers) fds

descr :: (GlobalDecls -> Trav Env (), (Text, Text))
descr = (analyse, ("errno-clobber", Text.unlines
    [ "Checks that `errno` is not clobbered by an intervening function call before"
    , "being read, and that functions overwriting `errno` save and restore it."
    , ""
    , "**Reason:** helper calls such as logging or string formatting can overwrite"
    , "`errno`, causing subsequent error checks to misclassify transient vs fatal"
    , "errors."
    ]))

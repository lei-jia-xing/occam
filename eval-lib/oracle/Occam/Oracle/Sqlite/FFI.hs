{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Dynamic C FFI bindings to @libsqlite3@, pooled connections, timeouts, and authorizer configuration.
module Occam.Oracle.Sqlite.FFI (
    CDatabase,
    CStatement,
    SqliteAPI (..),
    SqliteCache,
    SqliteConn (..),
    SqliteDatabase (..),
    SqliteExecException (..),
    SqliteFootprints,
    SqliteLoadException (..),
    SqliteStatement (..),
    c_checkSql,
    c_hasNondetKeyword,
    c_occamSqliteBuildCkpts,
    c_occamSqliteCacheClearCkpts,
    c_occamSqliteNextResult,
    c_occamSqliteRunAndMatch,
    closeSqlite,
    createSqliteConn,
    destroySqliteConn,
    dirtyConnCounter,
    dirtyDml,
    dirtyNeedsFresh,
    dirtyNondet,
    dirtyPragma,
    dirtyTemp,
    execSqlite,
    getSqliteAPI,
    openSqliteMemory,
    readSqliteFootprints,
    requireSqliteAPI,
    resetSqliteConn,
    splitStatements,
    sqliteErrcode,
    sqliteErrmsg,
    sqliteInterruptibly,
    withPooledSqliteConn,
    withSqliteDeadline,
    withSqliteFootprints,
    withSqliteMemory,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (MVar, modifyMVar, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (
    Exception,
    bracket,
    bracket_,
    mask,
    onException,
    throwIO,
    uninterruptibleMask_,
 )
import Control.Exception qualified as CE
import Control.Exception.Safe (SomeException, displayException, try)
import Control.Monad (filterM, guard, unless, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Maybe (MaybeT (..), runMaybeT)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isAsciiUpper, isSpace, toLower)
import Data.Int (Int64)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sortBy)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..), comparing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Foreign (
    FunPtr,
    Ptr,
    alloca,
    castFunPtr,
    castPtr,
    free,
    malloc,
    nullFunPtr,
    nullPtr,
    peek,
    poke,
 )
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..))
import GHC.Clock (getMonotonicTimeNSec)
import Occam.Core (Ident (..), Name (..), NameRef (..), RelationFootprint (..))
import System.Directory (doesDirectoryExist, doesFileExist, findExecutable, listDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO.Unsafe (unsafePerformIO)

#if defined(mingw32_HOST_OS)
import Data.IORef (IORef, newIORef)
foreign import ccall "windows.h LoadLibraryA"
    c_LoadLibrary :: CString -> IO (Ptr ())
foreign import ccall "windows.h GetProcAddress"
    c_GetProcAddress :: Ptr () -> CString -> IO (FunPtr ())
#else
import Data.IORef (IORef, newIORef, writeIORef)
import System.Posix.DynamicLinker (
    DL,
    RTLDFlags (..),
    dlopen,
    dlsym,
 )
#endif

-- | Phantom tag for @sqlite3@ database handles.
data CDatabase

-- | Phantom tag for @sqlite3_stmt@ prepared statement handles.
data CStatement

-- | Phantom tag for @sqlite3_backup@ handles.
data CBackup

-- | Phantom tag representing an opaque C @occam_sqlite_cache@ handle.
data SqliteCache

data SqliteFootprints
data SqliteAccess

-- | Handle to an open @sqlite3@ database connection.
newtype SqliteDatabase = SqliteDatabase {unSqliteDatabase :: Ptr CDatabase}
    deriving (Eq, Show)

-- | Handle to a prepared @sqlite3_stmt@.
newtype SqliteStatement = SqliteStatement {unSqliteStatement :: Ptr CStatement}
    deriving (Eq, Show)

-- | Exception raised when SQLite returns a non-OK SQL execution or preparation status.
data SqliteExecException = SqliteExecException
    { sqliteExecCode :: !CInt
    , sqliteExecDetails :: !Text
    , sqliteExecContext :: !Text
    }
    deriving (Eq, Show)

instance Exception SqliteExecException

-- | Exception raised when @libsqlite3@ cannot be loaded or required symbols are missing.
newtype SqliteLoadException = SqliteLoadException Text
    deriving (Eq, Show)

instance Exception SqliteLoadException

type Authorizer = Ptr () -> CInt -> CString -> CString -> CString -> CString -> IO CInt
type ProgressCallback = Ptr () -> IO CInt
type ExecCallback = Ptr () -> CInt -> Ptr CString -> Ptr CString -> IO CInt

type FnOpen = CString -> Ptr (Ptr CDatabase) -> IO CInt
type FnClose = Ptr CDatabase -> IO CInt
type FnProgressHandler = Ptr CDatabase -> CInt -> FunPtr ProgressCallback -> Ptr () -> IO ()
type FnGetAutocommit = Ptr CDatabase -> IO CInt
type FnLimit = Ptr CDatabase -> CInt -> CInt -> IO CInt
type FnExec = Ptr CDatabase -> CString -> FunPtr ExecCallback -> Ptr () -> Ptr CString -> IO CInt
type FnFree = Ptr () -> IO ()
type FnBackupInit = Ptr CDatabase -> CString -> Ptr CDatabase -> CString -> IO (Ptr CBackup)
type FnBackupStep = Ptr CBackup -> CInt -> IO CInt
type FnBackupFinish = Ptr CBackup -> IO CInt
type FnPrepareV2 =
    Ptr CDatabase -> CString -> CInt -> Ptr (Ptr CStatement) -> Ptr CString -> IO CInt
type FnColumnCount = Ptr CStatement -> IO CInt
type FnColumnName = Ptr CStatement -> CInt -> IO CString
type FnColumnType = Ptr CStatement -> CInt -> IO CInt
type FnColumnInt64 = Ptr CStatement -> CInt -> IO Int64
type FnColumnDouble = Ptr CStatement -> CInt -> IO Double
type FnColumnText = Ptr CStatement -> CInt -> IO (Ptr Word8)
type FnColumnBlob = Ptr CStatement -> CInt -> IO (Ptr Word8)
type FnColumnBytes = Ptr CStatement -> CInt -> IO CInt
type FnStep = Ptr CStatement -> IO CInt
type FnFinalize = Ptr CStatement -> IO CInt
type FnErrmsg = Ptr CDatabase -> IO CString
type FnErrcode = Ptr CDatabase -> IO CInt
type FnComplete = CString -> IO CInt
type FnInterrupt = Ptr CDatabase -> IO ()
type FnSetAuthorizer = Ptr CDatabase -> FunPtr Authorizer -> Ptr () -> IO CInt

foreign import ccall safe "dynamic" mkOpen :: FunPtr FnOpen -> FnOpen
foreign import ccall safe "dynamic" mkClose :: FunPtr FnClose -> FnClose
foreign import ccall safe "dynamic" mkExec :: FunPtr FnExec -> FnExec
foreign import ccall unsafe "dynamic" mkFree :: FunPtr FnFree -> FnFree
foreign import ccall safe "dynamic" mkPrepareV2 :: FunPtr FnPrepareV2 -> FnPrepareV2
foreign import ccall unsafe "dynamic" mkColumnCount :: FunPtr FnColumnCount -> FnColumnCount
foreign import ccall unsafe "dynamic" mkColumnName :: FunPtr FnColumnName -> FnColumnName
foreign import ccall unsafe "dynamic" mkColumnType :: FunPtr FnColumnType -> FnColumnType
foreign import ccall unsafe "dynamic" mkColumnInt64 :: FunPtr FnColumnInt64 -> FnColumnInt64
foreign import ccall unsafe "dynamic" mkColumnDouble :: FunPtr FnColumnDouble -> FnColumnDouble
foreign import ccall unsafe "dynamic" mkColumnText :: FunPtr FnColumnText -> FnColumnText
foreign import ccall unsafe "dynamic" mkColumnBlob :: FunPtr FnColumnBlob -> FnColumnBlob
foreign import ccall unsafe "dynamic" mkColumnBytes :: FunPtr FnColumnBytes -> FnColumnBytes
foreign import ccall safe "dynamic" mkStep :: FunPtr FnStep -> FnStep
foreign import ccall safe "dynamic" mkFinalize :: FunPtr FnFinalize -> FnFinalize
foreign import ccall unsafe "dynamic" mkErrmsg :: FunPtr FnErrmsg -> FnErrmsg
foreign import ccall unsafe "dynamic" mkErrcode :: FunPtr FnErrcode -> FnErrcode
foreign import ccall unsafe "dynamic" mkComplete :: FunPtr FnComplete -> FnComplete
foreign import ccall unsafe "dynamic" mkInterrupt :: FunPtr FnInterrupt -> FnInterrupt
foreign import ccall unsafe "dynamic" mkSetAuthorizer :: FunPtr FnSetAuthorizer -> FnSetAuthorizer

foreign import ccall unsafe "occam_sqlite_init_api"
    c_occamSqliteInitApi ::
        FunPtr FnOpen ->
        FunPtr FnClose ->
        FunPtr FnProgressHandler ->
        FunPtr FnGetAutocommit ->
        FunPtr FnLimit ->
        FunPtr FnExec ->
        FunPtr FnBackupInit ->
        FunPtr FnBackupStep ->
        FunPtr FnBackupFinish ->
        FunPtr FnPrepareV2 ->
        FunPtr FnColumnCount ->
        FunPtr FnColumnName ->
        FunPtr FnColumnType ->
        FunPtr FnColumnInt64 ->
        FunPtr FnColumnDouble ->
        FunPtr FnColumnText ->
        FunPtr FnColumnBlob ->
        FunPtr FnColumnBytes ->
        FunPtr FnStep ->
        FunPtr FnFinalize ->
        IO ()

-- | Dynamic C function-pointer dispatch table loaded from @libsqlite3@.
data SqliteAPI = SqliteAPI
    { apiOpen :: !FnOpen
    , apiClose :: !FnClose
    , apiExec :: !FnExec
    , apiFree :: !FnFree
    , apiPrepareV2 :: !FnPrepareV2
    , apiColumnCount :: !FnColumnCount
    , apiColumnName :: !FnColumnName
    , apiColumnType :: !FnColumnType
    , apiColumnInt64 :: !FnColumnInt64
    , apiColumnDouble :: !FnColumnDouble
    , apiColumnText :: !FnColumnText
    , apiColumnBlob :: !FnColumnBlob
    , apiColumnBytes :: !FnColumnBytes
    , apiStep :: !FnStep
    , apiFinalize :: !FnFinalize
    , apiErrmsg :: !FnErrmsg
    , apiErrcode :: !FnErrcode
    , apiComplete :: !FnComplete
    , apiInterrupt :: !FnInterrupt
    , apiSetAuthorizer :: !FnSetAuthorizer
    }

-- | Reusable in-memory SQLite connection paired with its template DB, C authorizer dirty flag, and checkpoint cache.
data SqliteConn = SqliteConn
    { scApi :: !SqliteAPI
    , scDb :: !SqliteDatabase
    , scTemplate :: !SqliteDatabase
    , scDirtyPtr :: !(Ptr CInt)
    , scCachePtr :: !(Ptr SqliteCache)
    , scCheckpointContract :: !(IORef (Maybe ByteString))
    , scDmlTainted :: !(IORef Bool)
    }

dirtyPragma, dirtyTemp, dirtyDml, dirtyConnCounter, dirtyNondet, dirtyNeedsFresh :: CInt
dirtyPragma = 2
dirtyTemp = 4
dirtyDml = 8
dirtyConnCounter = 16
dirtyNondet = 32
dirtyNeedsFresh = 64

maxPooledConns :: Int
maxPooledConns = 16

{-# NOINLINE sharedSqlitePool #-}
sharedSqlitePool :: MVar [SqliteConn]
sharedSqlitePool = unsafePerformIO (newMVar [])

{-# NOINLINE sqliteApiCache #-}
sqliteApiCache :: MVar (Maybe (Either Text SqliteAPI))
sqliteApiCache = unsafePerformIO (newMVar Nothing)

#if !defined(mingw32_HOST_OS)
{-# NOINLINE sqliteProbeHandle #-}
sqliteProbeHandle :: IORef (Maybe DL)
sqliteProbeHandle = unsafePerformIO (newIORef Nothing)
#endif

lookupEnvNonEmpty :: String -> IO (Maybe FilePath)
lookupEnvNonEmpty key = do
    val <- lookupEnv key
    pure $ case val of
        Just p | not (null p) -> Just p
        _ -> Nothing

findSqliteLibPath :: IO (Maybe FilePath)
findSqliteLibPath =
    runMaybeT $
        MaybeT (lookupEnvNonEmpty "OCCAM_SQLITE_LIB")
            <|> MaybeT (lookupEnvNonEmpty "SQLITE_LIB_PATH")
            <|> MaybeT findSystemSqliteLib

findSystemSqliteLib :: IO (Maybe FilePath)
#if defined(mingw32_HOST_OS)
findSystemSqliteLib = pure (Just "sqlite3.dll")
#elif defined(darwin_HOST_OS)
findSystemSqliteLib = do
    mBare <- try (dlopen "libsqlite3.dylib" [RTLD_LAZY]) :: IO (Either SomeException DL)
    case mBare of
        Right dl -> do
            writeIORef sqliteProbeHandle (Just dl)
            pure (Just "libsqlite3.dylib")
        Left _ -> pure Nothing
#else
findSystemSqliteLib =
    runMaybeT $
        tryBareLib "libsqlite3.so.0"
            <|> tryBareLib "libsqlite3.so"
            <|> findByExecutable
            <|> findInNixStore
    where
        tryBareLib name = MaybeT do
            mBare <- try (dlopen name [RTLD_LAZY]) :: IO (Either SomeException DL)
            case mBare of
                Right dl -> writeIORef sqliteProbeHandle (Just dl) >> pure (Just name)
                Left _ -> pure Nothing
        findByExecutable = do
            exePath <- MaybeT (findExecutable "sqlite3")
            let candidate = exePath </> ".." </> ".." </> "lib" </> "libsqlite3.so"
            guard =<< liftIO (doesFileExist candidate)
            pure candidate
        findInNixStore = do
            let nixStore = "/nix/store"
            guard =<< liftIO (doesDirectoryExist nixStore)
            entries <- liftIO (listDirectory nixStore)
            let matches =
                    [ nixStore </> e </> "lib" </> "libsqlite3.so"
                    | e <- entries
                    , "sqlite" `elem` words (map (\c -> if c == '-' then ' ' else c) e)
                    ]
            existing <- liftIO (filterM doesFileExist matches)
            MaybeT . pure $ case sortBy (comparing (Down . versionSuffix)) existing of
                f : _ -> Just f
                [] -> Nothing
        versionSuffix path =
            case dropWhile (/= '-') (drop (length ("/nix/store/" :: String)) path) of
                '-' : rest -> rest
                other -> other
#endif

loadSqliteAPI :: IO (Either Text SqliteAPI)
loadSqliteAPI = do
    mLibPath <- findSqliteLibPath
    case mLibPath of
        Nothing ->
            pure (Left "Could not locate libsqlite3. Set OCCAM_SQLITE_LIB to its path.")
        Just libPath -> do
            res <- try (loadSymbols libPath) :: IO (Either SomeException SqliteAPI)
            pure $ case res of
                Left err -> Left (T.pack (displayException err))
                Right api -> Right api

loadSymbols :: FilePath -> IO SqliteAPI
#if defined(mingw32_HOST_OS)
loadSymbols libPath = withCString libPath $ \cLib -> do
    hMod <- c_LoadLibrary cLib
    if hMod == nullPtr
        then fail ("LoadLibrary failed for " <> libPath)
        else do
            let getPtr :: String -> IO (FunPtr a)
                getPtr name = withCString name $ \cName -> do
                    p <- c_GetProcAddress hMod cName
                    if p == nullFunPtr
                        then fail ("GetProcAddress failed for symbol: " <> name)
                        else pure (castFunPtr p)
            bindSymbols getPtr
#else
loadSymbols libPath = do
    dl <- dlopen libPath [RTLD_LAZY]
    let getPtr :: String -> IO (FunPtr a)
        getPtr name = castFunPtr <$> dlsym dl name
    bindSymbols getPtr
#endif

bindSymbols :: (forall a. String -> IO (FunPtr a)) -> IO SqliteAPI
bindSymbols getPtr = do
    pOpen <- getPtr "sqlite3_open"
    pClose <- getPtr "sqlite3_close"
    pProgressHandler <- getPtr "sqlite3_progress_handler"
    pGetAutocommit <- getPtr "sqlite3_get_autocommit"
    pLimit <- getPtr "sqlite3_limit"
    pExec <- getPtr "sqlite3_exec"
    pFree <- getPtr "sqlite3_free"
    pBackupInit <- getPtr "sqlite3_backup_init"
    pBackupStep <- getPtr "sqlite3_backup_step"
    pBackupFinish <- getPtr "sqlite3_backup_finish"
    pPrepareV2 <- getPtr "sqlite3_prepare_v2"
    pColumnCount <- getPtr "sqlite3_column_count"
    pColumnName <- getPtr "sqlite3_column_name"
    pColumnType <- getPtr "sqlite3_column_type"
    pColumnInt64 <- getPtr "sqlite3_column_int64"
    pColumnDouble <- getPtr "sqlite3_column_double"
    pColumnText <- getPtr "sqlite3_column_text"
    pColumnBlob <- getPtr "sqlite3_column_blob"
    pColumnBytes <- getPtr "sqlite3_column_bytes"
    pStep <- getPtr "sqlite3_step"
    pFinalize <- getPtr "sqlite3_finalize"
    pErrmsg <- getPtr "sqlite3_errmsg"
    pErrcode <- getPtr "sqlite3_errcode"
    pComplete <- getPtr "sqlite3_complete"
    pInterrupt <- getPtr "sqlite3_interrupt"
    pSetAuthorizer <- getPtr "sqlite3_set_authorizer"
    c_occamSqliteInitApi
        pOpen
        pClose
        pProgressHandler
        pGetAutocommit
        pLimit
        pExec
        pBackupInit
        pBackupStep
        pBackupFinish
        pPrepareV2
        pColumnCount
        pColumnName
        pColumnType
        pColumnInt64
        pColumnDouble
        pColumnText
        pColumnBlob
        pColumnBytes
        pStep
        pFinalize
    pure
        SqliteAPI
            { apiOpen = mkOpen pOpen
            , apiClose = mkClose pClose
            , apiExec = mkExec pExec
            , apiFree = mkFree pFree
            , apiPrepareV2 = mkPrepareV2 pPrepareV2
            , apiColumnCount = mkColumnCount pColumnCount
            , apiColumnName = mkColumnName pColumnName
            , apiColumnType = mkColumnType pColumnType
            , apiColumnInt64 = mkColumnInt64 pColumnInt64
            , apiColumnDouble = mkColumnDouble pColumnDouble
            , apiColumnText = mkColumnText pColumnText
            , apiColumnBlob = mkColumnBlob pColumnBlob
            , apiColumnBytes = mkColumnBytes pColumnBytes
            , apiStep = mkStep pStep
            , apiFinalize = mkFinalize pFinalize
            , apiErrmsg = mkErrmsg pErrmsg
            , apiErrcode = mkErrcode pErrcode
            , apiComplete = mkComplete pComplete
            , apiInterrupt = mkInterrupt pInterrupt
            , apiSetAuthorizer = mkSetAuthorizer pSetAuthorizer
            }

-- | Lazily load and cache the dynamic 'SqliteAPI' symbol table from @libsqlite3@.
getSqliteAPI :: IO (Either Text SqliteAPI)
getSqliteAPI =
    modifyMVar sqliteApiCache $ \case
        Just cached -> pure (Just cached, cached)
        Nothing -> do
            res <- loadSqliteAPI
            pure (Just res, res)

-- | Load 'SqliteAPI' or throw 'SqliteLoadException' when @libsqlite3@ is unavailable.
requireSqliteAPI :: IO SqliteAPI
requireSqliteAPI =
    getSqliteAPI >>= either (throwIO . SqliteLoadException) pure

foreign import ccall "&occam_sqlite_authorizer"
    sharedAuthorizer :: FunPtr Authorizer

foreign import ccall "&occam_sqlite_footprint_authorizer"
    footprintAuthorizer :: FunPtr Authorizer

foreign import ccall unsafe "occam_sqlite_footprints_create"
    createFootprints :: Ptr CInt -> IO (Ptr SqliteFootprints)

foreign import ccall unsafe "occam_sqlite_footprints_destroy"
    destroyFootprints :: Ptr SqliteFootprints -> IO ()

foreign import ccall unsafe "occam_sqlite_footprint_next"
    nextAccess ::
        Ptr SqliteFootprints ->
        Ptr SqliteAccess ->
        Ptr CInt ->
        Ptr CInt ->
        Ptr CString ->
        Ptr CString ->
        IO (Ptr SqliteAccess)

foreign import ccall safe "occam_sqlite_reset"
    c_occamSqliteReset :: Ptr CDatabase -> Ptr CDatabase -> Ptr CInt -> IO CInt

foreign import ccall unsafe "occam_sqlite_cache_create"
    c_occamSqliteCacheCreate :: IO (Ptr SqliteCache)

foreign import ccall unsafe "occam_sqlite_cache_destroy"
    c_occamSqliteCacheDestroy :: Ptr SqliteCache -> IO ()

foreign import ccall safe "occam_sqlite_cache_clear_ckpts"
    c_occamSqliteCacheClearCkpts :: Ptr SqliteCache -> IO ()

foreign import ccall safe "occam_sqlite_run_and_match"
    c_occamSqliteRunAndMatch ::
        Ptr CDatabase ->
        Ptr CInt ->
        Ptr SqliteCache ->
        Ptr Word8 ->
        CSize ->
        Ptr Word8 ->
        CSize ->
        Int64 ->
        CInt ->
        Ptr CInt ->
        Ptr CInt ->
        Ptr CInt ->
        Ptr CInt ->
        Ptr Word8 ->
        CInt ->
        Ptr CInt ->
        Ptr CInt ->
        IO CInt

foreign import ccall safe "occam_sqlite_build_ckpts"
    c_occamSqliteBuildCkpts ::
        Ptr CDatabase ->
        Ptr CDatabase ->
        Ptr CInt ->
        Ptr SqliteCache ->
        Ptr Word8 ->
        CSize ->
        Ptr Word8 ->
        CSize ->
        CInt ->
        Int64 ->
        IO CInt

foreign import ccall safe "occam_sqlite_next_result"
    c_occamSqliteNextResult ::
        Ptr CDatabase ->
        Ptr SqliteFootprints ->
        CString ->
        CString ->
        CString ->
        CInt ->
        Ptr CInt ->
        CInt ->
        Ptr CString ->
        Ptr (Ptr CStatement) ->
        Ptr CInt ->
        IO CInt

foreign import ccall unsafe "occam_sqlite_check_sql"
    c_checkSql :: Ptr Word8 -> CSize -> IO CInt

foreign import ccall unsafe "occam_sqlite_has_nondet_keyword"
    c_hasNondetKeyword :: Ptr Word8 -> CSize -> IO CInt

-- | Open a fresh in-memory SQLite database.
openSqliteMemory :: SqliteAPI -> IO SqliteDatabase
openSqliteMemory api =
    withCString ":memory:" $ \cPath ->
        alloca $ \dbOut -> do
            poke dbOut nullPtr
            rc <- apiOpen api cPath dbOut
            dbPtr <- peek dbOut
            if rc /= 0 || dbPtr == nullPtr
                then do
                    msg <-
                        if dbPtr /= nullPtr
                            then do
                                err <- sqliteErrmsg api (SqliteDatabase dbPtr)
                                _ <- apiClose api dbPtr
                                pure err
                            else pure "sqlite3_open failed"
                    throwIO (SqliteExecException rc msg "open")
                else pure (SqliteDatabase dbPtr)

-- | Close an open SQLite database connection.
closeSqlite :: SqliteAPI -> SqliteDatabase -> IO ()
closeSqlite api (SqliteDatabase dbPtr) = void (apiClose api dbPtr)

-- | Execute SQL via @sqlite3_exec@, throwing 'SqliteExecException' on non-zero return.
execSqlite :: SqliteAPI -> SqliteDatabase -> ByteString -> IO ()
execSqlite api (SqliteDatabase dbPtr) sql =
    BS.useAsCString sql $ \cSql ->
        alloca $ \errOut -> do
            poke errOut nullPtr
            rc <- apiExec api dbPtr cSql nullFunPtr nullPtr errOut
            errPtr <- peek errOut
            if rc == 0
                then when (errPtr /= nullPtr) (apiFree api (castPtr errPtr))
                else do
                    msg <-
                        if errPtr /= nullPtr
                            then do
                                bytes <- BSC.packCString errPtr
                                apiFree api (castPtr errPtr)
                                pure (TE.decodeUtf8Lenient bytes)
                            else sqliteErrmsg api (SqliteDatabase dbPtr)
                    throwIO (SqliteExecException rc msg "exec")

-- | Read the latest error message on a SQLite connection.
sqliteErrmsg :: SqliteAPI -> SqliteDatabase -> IO Text
sqliteErrmsg api (SqliteDatabase dbPtr) = do
    cMsg <- apiErrmsg api dbPtr
    if cMsg == nullPtr
        then pure ""
        else TE.decodeUtf8Lenient <$> BSC.packCString cMsg

-- | Read the latest error code on a SQLite connection.
sqliteErrcode :: SqliteAPI -> SqliteDatabase -> IO CInt
sqliteErrcode api (SqliteDatabase dbPtr) = apiErrcode api dbPtr

{- | Run an action on a SQLite connection so that an asynchronous exception
(such as 'System.Timeout.timeout') triggers @sqlite3_interrupt@ and waits for
the native call to unwind before the connection can be reused or closed.
-}
sqliteInterruptibly :: SqliteAPI -> SqliteDatabase -> IO a -> IO a
sqliteInterruptibly api (SqliteDatabase dbPtr) action = do
    resultVar <- newEmptyMVar
    mask $ \restore -> do
        _ <- forkIO $ do
            res <- CE.try @SomeException (restore action)
            putMVar resultVar res
        let wait =
                takeMVar resultVar `onException` do
                    apiInterrupt api dbPtr
                    uninterruptibleMask_ (void (takeMVar resultVar))
        wait >>= either throwIO pure

-- | Bracket a fresh in-memory SQLite database handle using the dynamically loaded API.
withSqliteMemory :: (SqliteAPI -> SqliteDatabase -> IO a) -> IO a
withSqliteMemory action = do
    api <- requireSqliteAPI
    bracket (openSqliteMemory api) (closeSqlite api) (action api)

-- | Install the tracing authorizer only during a preflight execution.
withSqliteFootprints :: SqliteConn -> (Ptr SqliteFootprints -> IO a) -> IO a
withSqliteFootprints conn action =
    bracket (createFootprints (scDirtyPtr conn)) destroyFootprints $ \trace ->
        if trace == nullPtr
            then action nullPtr
            else
                bracket_
                    (install footprintAuthorizer (castPtr trace))
                    (install sharedAuthorizer (castPtr (scDirtyPtr conn)))
                    (action trace)
    where
        api = scApi conn
        SqliteDatabase db = scDb conn
        install auth context = do
            status <- apiSetAuthorizer api db auth context
            unless (status == 0) (ioError (userError "Could not install SQLite authorizer"))

readSqliteFootprints :: Ptr SqliteFootprints -> IO (IntMap RelationFootprint)
readSqliteFootprints trace
    | trace == nullPtr = pure IntMap.empty
    | otherwise = alloca $ \ord -> alloca $ \kind -> alloca $ \database -> alloca $ \table ->
        let visit previous !footprints = do
                event <- nextAccess trace previous ord kind database table
                if event == nullPtr
                    then pure footprints
                    else do
                        index <- fromIntegral <$> peek ord
                        access <- peek kind
                        relation <-
                            if access == 0
                                then pure Nothing
                                else do
                                    db <- decodeName =<< peek database
                                    name <- decodeName =<< peek table
                                    pure $ do
                                        schema <- db
                                        rel <- name
                                        let temporary = schema == Ident "temp"
                                        pure (NameRef (Name [schema, rel]) temporary)
                        let update prior = case (access, relation) of
                                (1, Just ref) -> prior {footprintReads = Set.insert ref (footprintReads prior)}
                                (2, Just ref) -> prior {footprintWrites = Set.insert ref (footprintWrites prior)}
                                _ -> prior {footprintOpaque = True}
                        visit event (IntMap.alter (Just . update . fromMaybe emptyFootprint) index footprints)
         in visit nullPtr IntMap.empty
    where
        emptyFootprint = RelationFootprint Set.empty Set.empty False
        decodeName ptr = either (const Nothing) (Just . Ident . T.map lowerAscii) . TE.decodeUtf8' <$> BSC.packCString ptr
        lowerAscii c = if isAsciiUpper c then toLower c else c

isCompleteStatement :: SqliteAPI -> ByteString -> IO Bool
isCompleteStatement api bs =
    BSC.useAsCString bs $ \cStr -> do
        res <- apiComplete api cStr
        pure (res /= 0)

trimBS :: ByteString -> ByteString
trimBS = BSC.dropWhile isSpace . fst . BSC.spanEnd isSpace

-- | Split SQL into individual statements matching sqlite3_complete semantics.
splitStatements :: ByteString -> IO [ByteString]
splitStatements sql = do
    api <- requireSqliteAPI
    go api (BSC.lines sql) "" []
    where
        go _ [] buf acc
            | not (BSC.null (trimBS buf)) = pure (reverse (trimBS buf : acc))
            | otherwise = pure (reverse acc)
        go api (line : rest) buf acc = do
            let buf' = if BSC.null buf then line else buf <> "\n" <> line
            complete <- isCompleteStatement api (buf' <> "\0")
            if not complete
                then go api rest buf' acc
                else
                    let trimmed = trimBS buf'
                        acc' = if BSC.null trimmed then acc else trimmed : acc
                     in go api rest "" acc'

-- | Allocate a reusable 'SqliteConn' paired with its template database, authorizer, and checkpoint cache.
createSqliteConn :: IO SqliteConn
createSqliteConn = do
    api <- requireSqliteAPI
    db <- openSqliteMemory api
    tmpl <- openSqliteMemory api `onException` closeSqlite api db
    dirtyPtr <- malloc `onException` (closeSqlite api tmpl >> closeSqlite api db)
    cachePtr <-
        c_occamSqliteCacheCreate `onException` (free dirtyPtr >> closeSqlite api tmpl >> closeSqlite api db)
    let cleanup = do
            when (cachePtr /= nullPtr) (c_occamSqliteCacheDestroy cachePtr)
            free dirtyPtr
            closeSqlite api tmpl
            closeSqlite api db
    when (cachePtr == nullPtr) (cleanup >> fail "Could not allocate SQLite checkpoint cache")
    poke dirtyPtr 0
    -- Keep the engine baseline aligned with SQLite parser session defaults.
    execSqlite api db "PRAGMA foreign_keys = OFF;" `onException` cleanup
    dmlTainted <- newIORef False
    checkpointContract <- newIORef Nothing
    let SqliteDatabase dbPtr = db
    status <- apiSetAuthorizer api dbPtr sharedAuthorizer (castPtr dirtyPtr)
    if status /= 0
        then cleanup >> fail "Could not install SQLite authorizer"
        else
            pure
                SqliteConn
                    { scApi = api
                    , scDb = db
                    , scTemplate = tmpl
                    , scDirtyPtr = dirtyPtr
                    , scCachePtr = cachePtr
                    , scCheckpointContract = checkpointContract
                    , scDmlTainted = dmlTainted
                    }

-- | Tear down a 'SqliteConn', freeing its C caches, dirty-flag buffer, and database handles.
destroySqliteConn :: SqliteConn -> IO ()
destroySqliteConn SqliteConn {..} = do
    let SqliteDatabase dbPtr = scDb
    _ <- apiSetAuthorizer scApi dbPtr nullFunPtr nullPtr
    c_occamSqliteCacheDestroy scCachePtr
    free scDirtyPtr
    closeSqlite scApi scTemplate
    closeSqlite scApi scDb

-- | Restore a pooled 'SqliteConn' back to its clean template snapshot.
resetSqliteConn :: SqliteConn -> IO Bool
resetSqliteConn SqliteConn {..} = do
    let SqliteDatabase dbPtr = scDb
        SqliteDatabase tmplPtr = scTemplate
    (/= 0) <$> c_occamSqliteReset dbPtr tmplPtr scDirtyPtr

acquireSqliteConn :: IO SqliteConn
acquireSqliteConn = do
    mConn <- modifyMVar sharedSqlitePool $ \case
        [] -> pure ([], Nothing)
        (c : cs) -> pure (cs, Just c)
    maybe createSqliteConn pure mConn

releaseSqliteConn :: Bool -> SqliteConn -> IO ()
releaseSqliteConn False conn = destroySqliteConn conn
releaseSqliteConn True conn = do
    ok <- resetSqliteConn conn
    if not ok
        then destroySqliteConn conn
        else do
            returned <- uninterruptibleMask_ $ modifyMVar sharedSqlitePool $ \conns ->
                if length conns < maxPooledConns
                    then pure (conn : conns, True)
                    else pure (conns, False)
            unless returned (destroySqliteConn conn)

-- | Borrow a pooled 'SqliteConn', resetting and returning it when the callback yields @True@.
withPooledSqliteConn :: (SqliteConn -> IO (Bool, a)) -> IO a
withPooledSqliteConn action = mask $ \restore -> do
    conn <- acquireSqliteConn
    (keep, val) <- restore (action conn) `onException` destroySqliteConn conn
    releaseSqliteConn keep conn `onException` destroySqliteConn conn
    pure val

{- | All phases of one observation share a monotonic deadline. The remaining
time is passed to the native calls, which also check at statement boundaries.
-}
withSqliteDeadline :: Int -> a -> (IO Int -> IO a) -> IO a
withSqliteDeadline micros expired action
    | micros <= 0 = pure expired
    | otherwise = do
        start <- getMonotonicTimeNSec
        let remaining = do
                now <- getMonotonicTimeNSec
                let elapsed = (now - start) `div` 1000
                pure (if elapsed >= fromIntegral micros then 0 else micros - fromIntegral elapsed)
        result <- action remaining
        left <- remaining
        pure (if left == 0 then expired else result)

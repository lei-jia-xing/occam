{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Low-level @direct-sqlite@ connection helpers, timeouts, and authorizer configuration.
module Occam.Oracle.Sqlite.FFI (
    SqliteCache,
    SqliteConn (..),
    SqliteFootprints,
    c_checkSql,
    c_hasNondetKeyword,
    c_occamSqliteBuildCkpts,
    c_occamSqliteCacheClearCkpts,
    c_occamSqliteNextResult,
    c_occamSqliteRunAndMatch,
    createSqliteConn,
    destroySqliteConn,
    dirtyConnCounter,
    dirtyNeedsFresh,
    dirtyDml,
    dirtyNondet,
    dirtyPragma,
    dirtyTemp,
    resetSqliteConn,
    readSqliteFootprints,
    splitStatements,
    withPooledSqliteConn,
    withSqliteFootprints,
    withSqliteDeadline,
) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Control.Exception (bracket, bracket_, mask, onException, uninterruptibleMask_)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isAsciiUpper, isSpace, toLower)
import Data.IORef (IORef, newIORef)
import Data.Int (Int64)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Database.SQLite3 (close, exec, open)
import Database.SQLite3.Bindings (CDatabase, CStatement)
import Database.SQLite3.Direct qualified as Direct
import Foreign (
    FunPtr,
    Ptr,
    alloca,
    castPtr,
    free,
    malloc,
    nullFunPtr,
    nullPtr,
    peek,
    poke,
 )
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CSize (..))
import GHC.Clock (getMonotonicTimeNSec)
import Occam.Core (Ident (..), Name (..), NameRef (..), RelationFootprint (..))
import System.IO.Unsafe (unsafePerformIO)

-- | Phantom tag representing an opaque C @occam_sqlite_cache@ handle.
data SqliteCache

data SqliteFootprints
data SqliteAccess

-- | Reusable in-memory SQLite connection paired with its template DB, C authorizer dirty flag, and checkpoint cache.
data SqliteConn = SqliteConn
    { scDb :: !Direct.Database
    , scTemplate :: !Direct.Database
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

type Authorizer = Ptr () -> CInt -> CString -> CString -> CString -> CString -> IO CInt

foreign import ccall unsafe "sqlite3_complete"
    c_sqlite3_complete :: CString -> IO CInt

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

foreign import ccall unsafe "sqlite3_set_authorizer"
    setAuthorizer :: Ptr CDatabase -> FunPtr Authorizer -> Ptr () -> IO CInt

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
        Direct.Database db = scDb conn
        install auth context = do
            status <- setAuthorizer db auth context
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

foreign import ccall unsafe "occam_sqlite_check_sql"
    c_checkSql :: Ptr Word8 -> CSize -> IO CInt

foreign import ccall unsafe "occam_sqlite_has_nondet_keyword"
    c_hasNondetKeyword :: Ptr Word8 -> CSize -> IO CInt

isCompleteStatement :: ByteString -> IO Bool
isCompleteStatement bs =
    BSC.useAsCString bs $ \cStr -> do
        res <- c_sqlite3_complete cStr
        pure (res /= 0)

trimBS :: ByteString -> ByteString
trimBS = BSC.dropWhile isSpace . fst . BSC.spanEnd isSpace

-- | Split SQL into individual statements matching sqlite3_complete semantics.
splitStatements :: ByteString -> IO [ByteString]
splitStatements sql = go (BSC.lines sql) "" []
    where
        go [] buf acc
            | not (BSC.null (trimBS buf)) = pure (reverse (trimBS buf : acc))
            | otherwise = pure (reverse acc)
        go (line : rest) buf acc = do
            let buf' = if BSC.null buf then line else buf <> "\n" <> line
            complete <- isCompleteStatement (buf' <> "\0")
            if not complete
                then go rest buf' acc
                else
                    let trimmed = trimBS buf'
                        acc' = if BSC.null trimmed then acc else trimmed : acc
                     in go rest "" acc'

openFreshMemoryDb :: IO Direct.Database
openFreshMemoryDb = open ":memory:"

-- | Allocate a reusable 'SqliteConn' paired with its template database, authorizer, and checkpoint cache.
createSqliteConn :: IO SqliteConn
createSqliteConn = do
    db <- openFreshMemoryDb
    tmpl <- openFreshMemoryDb `onException` close db
    dirtyPtr <- malloc `onException` (close tmpl >> close db)
    cachePtr <- c_occamSqliteCacheCreate `onException` (free dirtyPtr >> close tmpl >> close db)
    let cleanup = do
            when (cachePtr /= nullPtr) (c_occamSqliteCacheDestroy cachePtr)
            free dirtyPtr
            close tmpl
            close db
    when (cachePtr == nullPtr) (cleanup >> fail "Could not allocate SQLite checkpoint cache")
    poke dirtyPtr 0
    -- Keep the engine baseline aligned with SQLite parser session defaults.
    exec db "PRAGMA foreign_keys = OFF;" `onException` cleanup
    dmlTainted <- newIORef False
    checkpointContract <- newIORef Nothing
    let Direct.Database dbPtr = db
    status <- setAuthorizer dbPtr sharedAuthorizer (castPtr dirtyPtr)
    if status /= 0
        then cleanup >> fail "Could not install SQLite authorizer"
        else
            pure
                SqliteConn
                    { scDb = db
                    , scTemplate = tmpl
                    , scDirtyPtr = dirtyPtr
                    , scCachePtr = cachePtr
                    , scCheckpointContract = checkpointContract
                    , scDmlTainted = dmlTainted
                    }

-- | Tear down a 'SqliteConn', freeing its C caches, dirty-flag buffer, and database handles.
destroySqliteConn :: SqliteConn -> IO ()
destroySqliteConn SqliteConn {..} = do
    let Direct.Database dbPtr = scDb
    _ <- setAuthorizer dbPtr nullFunPtr nullPtr
    c_occamSqliteCacheDestroy scCachePtr
    free scDirtyPtr
    close scTemplate
    close scDb

-- | Restore a pooled 'SqliteConn' back to its clean template snapshot.
resetSqliteConn :: SqliteConn -> IO Bool
resetSqliteConn SqliteConn {..} = do
    let Direct.Database dbPtr = scDb
        Direct.Database tmplPtr = scTemplate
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

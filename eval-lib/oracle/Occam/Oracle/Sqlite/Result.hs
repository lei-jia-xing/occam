{-# LANGUAGE OverloadedStrings #-}

-- | SQLite result-value decoding and deterministic 'ResultSet' \/ 'ResultTrace' conversion.
module Occam.Oracle.Sqlite.Result (
    SqliteError (..),
    SqliteRun (..),
    buildSqliteTrace,
    encodeSqliteExpected,
    executeSqliteRun,
    executeSqliteRunWithin,
    executeSqliteFootprintRunWithin,
) where

import Control.Exception (bracket, mask, onException)
import Control.Exception.Safe (
    SomeException,
    displayException,
    fromException,
    throwIO,
    try,
 )
import Control.Monad (forM, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Cont (ContT (..), evalContT)
import Data.Aeson (
    Result (..),
    Value (..),
    fromJSON,
    object,
    (.=),
 )
import Data.Aeson.KeyMap qualified as KM
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Unsafe qualified as BSU
import Data.IORef (readIORef, writeIORef)
import Data.Int (Int64)
import Data.IntMap.Strict (IntMap)
import Data.IntSet qualified as IntSet
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word64)
import Foreign (
    Ptr,
    alloca,
    allocaArray,
    castPtr,
    nullPtr,
    peek,
    peekArray,
    plusPtr,
    poke,
 )
import Foreign.C.String (CString)
import Foreign.C.Types (CInt)
import GHC.Float (castDoubleToWord64)
import Occam.Core (RelationFootprint, ResultTrace (..))
import Occam.Oracle.Result (ResultSet (..))
import Occam.Oracle.Sqlite.FFI (
    CStatement,
    SqliteAPI (..),
    SqliteConn (..),
    SqliteDatabase (..),
    SqliteExecException (..),
    SqliteFootprints,
    SqliteLoadException (..),
    SqliteStatement (..),
    c_checkSql,
    c_hasNondetKeyword,
    c_occamSqliteNextResult,
    createSqliteConn,
    destroySqliteConn,
    dirtyConnCounter,
    dirtyDml,
    dirtyNeedsFresh,
    dirtyNondet,
    dirtyTemp,
    getSqliteAPI,
    readSqliteFootprints,
    sqliteErrcode,
    sqliteErrmsg,
    sqliteInterruptibly,
    withPooledSqliteConn,
    withSqliteDeadline,
    withSqliteFootprints,
 )
import System.Timeout (timeout)

-- | Failure classes for in-process SQLite execution.
data SqliteError
    = SqliteTimeout
    | SqliteExecutionError !Text
    | SqliteInfrastructureError !Text
    deriving (Eq, Show)

-- | Raw result sequence, statement count, determinism flag, and end offsets from a SQLite run.
data SqliteRun = SqliteRun
    { srLastResult :: !ResultSet
    , srLastIndex :: !Int
    , srResults :: ![(Int, ResultSet)]
    , srStatementCount :: !Int
    , srAuthorizerDeterministic :: !Bool
    , srEndOffsets :: !(Maybe [Int])
    , srFootprints :: !(IntMap RelationFootprint)
    }

readColumnValue :: SqliteAPI -> Ptr CStatement -> CInt -> IO Value
readColumnValue api stmtPtr col = do
    tag <- apiColumnType api stmtPtr col
    case tag of
        1 -> Number . fromIntegral <$> apiColumnInt64 api stmtPtr col
        2 -> (\f -> object ["float64_bits" .= castDoubleToWord64 f]) <$> apiColumnDouble api stmtPtr col
        3 -> do
            ptr <- apiColumnText api stmtPtr col
            len <- fromIntegral <$> apiColumnBytes api stmtPtr col
            bytes <-
                if ptr == nullPtr || len <= 0
                    then pure BS.empty
                    else BS.packCStringLen (castPtr ptr, len)
            -- SQLite permits arbitrary bytes in TEXT. The native matcher
            -- compares them byte-for-byte, separately from BLOB values.
            pure $ case TE.decodeUtf8' bytes of
                Right value -> String value
                Left _ -> object ["text_bytes" .= BS.unpack bytes]
        4 -> do
            ptr <- apiColumnBlob api stmtPtr col
            len <- fromIntegral <$> apiColumnBytes api stmtPtr col
            bytes <-
                if ptr == nullPtr || len <= 0
                    then pure BS.empty
                    else BS.packCStringLen (castPtr ptr, len)
            pure (object ["blob" .= BS.unpack bytes])
        _ -> pure Null

stepAll :: SqliteAPI -> SqliteDatabase -> SqliteStatement -> CInt -> IO [[Value]]
stepAll api db (SqliteStatement stmtPtr) colCount = go []
    where
        go acc = do
            rc <- apiStep api stmtPtr
            case rc of
                100 -> do
                    vals <- forM [0 .. colCount - 1] (readColumnValue api stmtPtr)
                    go (vals : acc)
                101 -> pure (reverse acc)
                _ -> throwSqliteError api db "step"

classifySqliteException :: SomeException -> SqliteError
classifySqliteException err
    | Just (SqliteLoadException msg) <- fromException err = SqliteInfrastructureError msg
    | Just sqlErr <- fromException err =
        let details = sqliteExecDetails sqlErr
            context = sqliteExecContext sqlErr
            message = if T.null details then "SQLite error " <> T.pack (show (sqliteExecCode sqlErr)) else details
         in SqliteExecutionError (if T.null context then message else context <> ": " <> message)
    | otherwise = SqliteInfrastructureError (T.pack (displayException err))

-- | Convert a completed 'SqliteRun' and SQL buffer into a 'ResultTrace' summary.
buildSqliteTrace :: ByteString -> ResultSet -> SqliteRun -> IO ResultTrace
buildSqliteTrace sql expected SqliteRun {..} = do
    deterministic <-
        if srAuthorizerDeterministic
            then BSU.unsafeUseAsCStringLen sql $ \(ptr, len) ->
                (== 0) <$> c_hasNondetKeyword (castPtr ptr) (fromIntegral len)
            else pure False
    pure
        ResultTrace
            { traceStatementCount = srStatementCount
            , traceFirstResultIndex = maybe srLastIndex fst (listHead srResults)
            , traceLastResultIndex = srLastIndex
            , traceResultIndices = IntSet.fromDistinctAscList (map fst srResults)
            , tracePrefixMatchIndices = IntSet.fromDistinctAscList (prefixMatches 0 False srResults)
            , traceDeterministic = deterministic
            , traceEndByteOffsets = srEndOffsets
            , traceRelationFootprints = srFootprints
            }
    where
        listHead [] = Nothing
        listHead (x : _) = Just x
        prefixMatches !k !matches pending
            | k >= srStatementCount = []
            | otherwise =
                case pending of
                    (ord, rs) : rest | ord == k -> emit (rs == expected) rest
                    _ -> emit matches pending
            where
                emit matched results
                    | matched = k : prefixMatches (k + 1) matched results
                    | otherwise = prefixMatches (k + 1) matched results

-- | Execute SQL on a pooled/reusable 'SqliteConn' under a microsecond timeout.
runCandidateOnConn ::
    Bool ->
    Int ->
    ByteString ->
    SqliteConn ->
    IO (Bool, Bool, Either SqliteError (Maybe SqliteRun))
runCandidateOnConn collectFootprints micros sql conn = do
    poke (scDirtyPtr conn) 0
    tainted <- readIORef (scDmlTainted conn)
    let api = scApi conn
        db = scDb conn
        maxOffsets = max 64 (BS.count 59 sql + 16)
        trace action = if collectFootprints then withSqliteFootprints conn action else action nullPtr
    res <-
        try $
            timeout micros $
                sqliteInterruptibly api db $
                    trace $ \collector -> evalContT do
                        start <- ContT $ BS.useAsCString sql
                        offsetsPtr <- ContT $ allocaArray maxOffsets
                        liftIO do
                            rows <-
                                runStatements
                                    api
                                    db
                                    collector
                                    offsetsPtr
                                    maxOffsets
                                    start
                                    (start `plusPtr` BS.length sql)
                                    start
                                    0
                                    []
                            footprints <- readSqliteFootprints collector
                            pure (rows, footprints)
    dirty <- peek (scDirtyPtr conn)
    when ((dirty .&. dirtyDml) /= 0) $
        writeIORef (scDmlTainted conn) True
    let poolable = (dirty .&. dirtyTemp) == 0
        needsFresh = (tainted && (dirty .&. dirtyConnCounter) /= 0) || (dirty .&. dirtyNeedsFresh) /= 0
        authorizerDet = (dirty .&. dirtyNondet) == 0
    pure $ case res of
        Left err -> case classifySqliteException err of
            e@(SqliteExecutionError _) -> (poolable, needsFresh, Left e)
            e -> (False, False, Left e)
        Right Nothing -> (False, False, Left SqliteTimeout)
        Right (Just ((_, [], _), _)) -> (poolable, needsFresh, Right Nothing)
        Right (Just ((totalStmts, revResults@((lastIdx, lastRs) : _), offsets), footprints)) ->
            ( poolable
            , needsFresh
            , Right . Just $
                SqliteRun
                    { srLastResult = lastRs
                    , srLastIndex = lastIdx
                    , srResults = reverse revResults
                    , srStatementCount = totalStmts
                    , srAuthorizerDeterministic = authorizerDet
                    , srEndOffsets = offsets
                    , srFootprints = footprints
                    }
            )

-- | Execute SQL on a fresh/pooled in-memory SQLite instance under a microsecond timeout.
executeSqliteRun ::
    Int -> ByteString -> IO (Either SqliteError (Maybe SqliteRun))
executeSqliteRun micros sql =
    getSqliteAPI >>= \case
        Left err -> pure (Left (SqliteInfrastructureError err))
        Right _ ->
            withSqliteDeadline micros (Left SqliteTimeout) $ \remaining ->
                executeSqliteRunWithin False remaining sql

-- | Execute SQL inside an existing deadline callback, optionally forcing a fresh connection.
executeSqliteRunWithin ::
    Bool -> IO Int -> ByteString -> IO (Either SqliteError (Maybe SqliteRun))
executeSqliteRunWithin = executeSqliteRunConfigured False

-- | Native preflight with read/write observation on a fresh connection.
executeSqliteFootprintRunWithin :: IO Int -> ByteString -> IO (Either SqliteError (Maybe SqliteRun))
executeSqliteFootprintRunWithin = executeSqliteRunConfigured True True

executeSqliteRunConfigured ::
    Bool -> Bool -> IO Int -> ByteString -> IO (Either SqliteError (Maybe SqliteRun))
executeSqliteRunConfigured collectFootprints fresh remaining sql = do
    eApi <- getSqliteAPI
    case eApi of
        Left err -> pure (Left (SqliteInfrastructureError err))
        Right _ -> do
            checkStatus <- BSU.unsafeUseAsCStringLen sql $ \(ptr, len) ->
                c_checkSql (castPtr ptr) (fromIntegral len)
            case checkStatus of
                1 -> pure (Left (SqliteExecutionError "SQL contains a NUL byte"))
                2 ->
                    pure $ case TE.decodeUtf8' sql of
                        Left err -> Left (SqliteInfrastructureError (T.pack (show err)))
                        Right _ -> Left (SqliteInfrastructureError "Invalid UTF-8")
                _ | fresh -> runFresh
                _ -> do
                    (retryFresh, outcome) <- withPooledSqliteConn $ \conn -> do
                        micros <- remaining
                        (poolable, needsFresh, outcome) <- runCandidateOnConn collectFootprints micros sql conn
                        pure (poolable, (needsFresh, outcome))
                    if retryFresh
                        then runFresh
                        else pure outcome
    where
        runFresh = bracket createSqliteConn destroySqliteConn $ \conn -> do
            micros <- remaining
            (_, _, outcome) <- runCandidateOnConn collectFootprints micros sql conn
            pure outcome

-- SQLite supplies the unconsumed tail, including for trigger bodies and
-- multiple statements on one line. Zero-column statements run in C before
-- returning each result-bearing statement to Haskell.
runStatements ::
    SqliteAPI ->
    SqliteDatabase ->
    Ptr SqliteFootprints ->
    Ptr CInt ->
    Int ->
    CString ->
    CString ->
    CString ->
    Int ->
    [(Int, ResultSet)] ->
    IO (Int, [(Int, ResultSet)], Maybe [Int])
runStatements api db collector offsetsPtr maxOffsets base end start0 ordinal0 revResults0 =
    evalContT do
        outTail <- ContT alloca
        outStmt <- ContT alloca
        outOrdinal <- ContT alloca
        liftIO $
            stepSqliteStatements
                api
                db
                collector
                offsetsPtr
                maxOffsets
                base
                end
                outTail
                outStmt
                outOrdinal
                start0
                ordinal0
                revResults0

stepSqliteStatements ::
    SqliteAPI ->
    SqliteDatabase ->
    Ptr SqliteFootprints ->
    Ptr CInt ->
    Int ->
    CString ->
    CString ->
    Ptr CString ->
    Ptr (Ptr CStatement) ->
    Ptr CInt ->
    CString ->
    Int ->
    [(Int, ResultSet)] ->
    IO (Int, [(Int, ResultSet)], Maybe [Int])
stepSqliteStatements api db@(SqliteDatabase handle) collector offsetsPtr maxOffsets base end outTail outStmt outOrdinal = go
    where
        finish !total revResults = do
            offsets <-
                if total <= maxOffsets
                    then Just . map fromIntegral <$> peekArray total offsetsPtr
                    else pure Nothing
            pure (total, revResults, offsets)

        -- C may return a live statement even when stepping failed.
        -- Keep ownership transfer and finalization masked.
        go !start !ordinal revResults
            | start >= end = finish ordinal revResults
            | otherwise = mask $ \restore -> do
                rc <-
                    c_occamSqliteNextResult
                        handle
                        collector
                        base
                        start
                        end
                        (fromIntegral ordinal)
                        offsetsPtr
                        (fromIntegral maxOffsets)
                        outTail
                        outStmt
                        outOrdinal
                tailPtr <- peek outTail
                stmtPtr <- peek outStmt
                nextOrd <- fromIntegral <$> peek outOrdinal
                case rc of
                    0 -> restore (finish nextOrd revResults)
                    1 -> do
                        let stmt = SqliteStatement stmtPtr
                        rs <- restore (readSqliteResultSet api db stmt) `onException` void (apiFinalize api stmtPtr)
                        _ <- apiFinalize api stmtPtr
                        restore (go tailPtr (nextOrd + 1) ((nextOrd, rs) : revResults))
                    -1 -> throwSqliteError api db "prepare"
                    _ -> do
                        when (stmtPtr /= nullPtr) $
                            void (apiFinalize api stmtPtr)
                        throwSqliteError api db "step"

readSqliteResultSet :: SqliteAPI -> SqliteDatabase -> SqliteStatement -> IO ResultSet
readSqliteResultSet api db stmt@(SqliteStatement stmtPtr) = do
    count <- apiColumnCount api stmtPtr
    names <- forM [0 .. count - 1] $ \i -> do
        cName <- apiColumnName api stmtPtr i
        if cName == nullPtr
            then fail "SQLite omitted a result column name"
            else do
                bytes <- BSC.packCString cName
                either (const (fail "Invalid UTF-8 in SQLite result column name")) pure (TE.decodeUtf8' bytes)
    rows <- stepAll api db stmt count
    pure (ResultSet names [] rows)

throwSqliteError :: SqliteAPI -> SqliteDatabase -> Text -> IO a
throwSqliteError api db phase = do
    code <- sqliteErrcode api db
    message <- sqliteErrmsg api db
    throwIO (SqliteExecException code message phase)

-- | Encode a SQLite ResultSet into the compact binary format for C-side matching.
encodeSqliteExpected :: ResultSet -> Maybe ByteString
encodeSqliteExpected (ResultSet cols _ rows) = do
    let colCount = length cols
    rowBuilders <- mapM (encodeRow colCount) rows
    let header =
            BB.word32LE (fromIntegral colCount)
                <> BB.word32LE (fromIntegral (length rows))
                <> mconcat (map encodeColName cols)
    pure (BL.toStrict (BB.toLazyByteString (header <> mconcat rowBuilders)))
    where
        encodeColName name =
            let bs = TE.encodeUtf8 name
             in BB.word32LE (fromIntegral (BS.length bs)) <> BB.byteString bs
        encodeRow expectedCols row
            | length row /= expectedCols = Nothing
            | otherwise = mconcat <$> mapM encodeVal row
        encodeVal Null = Just (BB.word8 5)
        encodeVal (String t) = Just (encodeBytes 3 (TE.encodeUtf8 t))
        encodeVal v@(Number _) = case fromJSON v of
            Success (n :: Int64) -> Just (BB.word8 1 <> BB.int64LE n)
            Error _ -> Nothing
        encodeVal (Object o)
            | KM.size o == 1
            , Just fv <- KM.lookup "float64_bits" o = case fromJSON fv of
                Success (bits :: Word64) -> Just (BB.word8 2 <> BB.word64LE bits)
                Error _ -> Nothing
            | KM.size o == 1, Just raw <- KM.lookup "text_bytes" o = encodeRaw 3 raw
            | KM.size o == 1, Just raw <- KM.lookup "blob" o = encodeRaw 4 raw
            | otherwise = Nothing
        encodeVal _ = Nothing
        encodeRaw tag raw = case fromJSON raw of
            Success bytes -> Just (encodeBytes tag (BS.pack bytes))
            Error _ -> Nothing
        encodeBytes tag bs = BB.word8 tag <> BB.word32LE (fromIntegral (BS.length bs)) <> BB.byteString bs

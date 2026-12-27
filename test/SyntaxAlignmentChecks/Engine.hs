-- | Shared DB-backed syntax probes for corpus and generated cases.
module SyntaxAlignmentChecks.Engine (
    parseCorpusStmts,
    withDuckDBConn,
    duckdbExtractOne,
    sqliteSyntaxCheckWithSchema,
    sqlitePrepareSyntaxCheck,
) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (bracket)
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (toUpper)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8)
import Foreign.C.String (peekCString)
import Foreign.C.Types (CChar)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, minusPtr, nullPtr, plusPtr)
import Foreign.Storable (peek, peekByteOff, poke)
import FrontendCorpusChecks (CorpusCase (..))
import Occam.Frontend.Parser (ParsedScript (..), parseScript)
import Occam.Oracle.DuckDB.FFI (
    DuckDBAPI (..),
    DuckdbConnection,
    DuckdbDatabase,
    closeDatabase,
    getDuckDBAPI,
    openFreshDatabase,
 )
import Occam.Oracle.Sqlite.FFI (
    SqliteAPI (..),
    SqliteDatabase (..),
    execSqlite,
    openSqliteMemory,
    requireSqliteAPI,
    sqliteErrmsg,
 )
import Occam.Parser.Dialect (DialectProfile)
import System.IO.Unsafe (unsafePerformIO)
import Test.Tasty.HUnit (assertFailure)

-- ---------------------------------------------------------------------------
-- Engine helpers
-- ---------------------------------------------------------------------------

parseCorpusStmts :: DialectProfile -> CorpusCase -> IO Int
parseCorpusStmts profile item =
    case parseScript profile (corpusSql item) of
        Left err ->
            assertFailure (T.unpack (corpusId item) <> ": Occam parseScript failed: " <> show err)
        Right (ParsedScript stmts) -> pure (length stmts)

withDuckDBConn :: ((ByteString -> IO (Either String Int)) -> IO a) -> IO a
withDuckDBConn action = do
    api <- getDuckDBAPI >>= either (assertFailure . ("DuckDB API unavailable: " <>) . show) pure
    bracket (openFreshDatabase api) (closeDatabase api) \database ->
        alloca \connectionPtr -> do
            status <- apiConnect api database connectionPtr
            if status /= 0
                then assertFailure "DuckDB connection failed"
                else do
                    connection <- peek connectionPtr
                    bracket (pure connection) (\_ -> apiDisconnect api connectionPtr) (action . duckdbExtractOnConn api)

duckdbExtractOnConn :: DuckDBAPI -> DuckdbConnection -> ByteString -> IO (Either String Int)
duckdbExtractOnConn api conn sql =
    alloca \extractedPtr -> do
        count <- BSC.useAsCString sql \sqlPtr ->
            apiExtractStatements api conn sqlPtr extractedPtr
        extracted <- peek extractedPtr
        bracket (pure extracted) (\_ -> apiDestroyExtracted api extractedPtr) \_ -> do
            errorPtr <- apiExtractStatementsError api extracted
            if errorPtr == nullPtr
                then pure (Right (fromIntegral count))
                else Left <$> peekCString errorPtr

{-# NOINLINE sharedDuckDBLock #-}
sharedDuckDBLock :: MVar (DuckDBAPI, DuckdbDatabase, DuckdbConnection)
sharedDuckDBLock = unsafePerformIO do
    api <- getDuckDBAPI >>= either (ioError . userError . ("DuckDB unavailable: " <>) . show) pure
    db <- openFreshDatabase api
    conn <- alloca \ptr -> do
        st <- apiConnect api db ptr
        if st /= 0 then ioError (userError "DuckDB connect failed") else peek ptr
    newMVar (api, db, conn)

duckdbExtractOne :: ByteString -> IO (Either String Int)
duckdbExtractOne sql =
    withMVar sharedDuckDBLock \(api, _, conn) ->
        duckdbExtractOnConn api conn sql

{-# NOINLINE sharedSqliteLock #-}
sharedSqliteLock :: MVar (SqliteAPI, SqliteDatabase)
sharedSqliteLock = unsafePerformIO do
    api <- requireSqliteAPI
    db <- openSqliteMemory api
    execSqlite
        api
        db
        "CREATE TABLE t (a INT PRIMARY KEY, b INT); CREATE TABLE u (a INT PRIMARY KEY, b INT);"
    newMVar (api, db)

sqliteSyntaxCheckWithSchema :: ByteString -> IO (Either Text ())
sqliteSyntaxCheckWithSchema sql =
    withMVar sharedSqliteLock \(api, db@(SqliteDatabase pdb)) ->
        BS.useAsCStringLen sql \(sqlPtr, sqlLen) ->
            alloca \ppStmt ->
                alloca \ppTail -> do
                    poke ppStmt nullPtr
                    poke ppTail nullPtr
                    rc <- apiPrepareV2 api pdb sqlPtr (fromIntegral sqlLen) ppStmt ppTail
                    stmtPtr <- peek ppStmt
                    when (stmtPtr /= nullPtr) (void (apiFinalize api stmtPtr))
                    if rc == 0
                        then pure (Right ())
                        else do
                            details <- sqliteErrmsg api db
                            let lower = T.toLower details
                                isCatalogOnly =
                                    any
                                        (`T.isInfixOf` lower)
                                        [ "no such column"
                                        , "no such function"
                                        , "no such table"
                                        ]
                            pure (if isCatalogOnly then Right () else Left details)

sqlitePrepareSyntaxCheck :: SqliteAPI -> SqliteDatabase -> ByteString -> IO (Either Text ())
sqlitePrepareSyntaxCheck api db@(SqliteDatabase pdb) rawSql
    | BS.elem 0 rawSql = pure (Left "NUL byte in SQL input")
    | BS.null rawSql = pure (Right ())
    | otherwise =
        BS.useAsCStringLen rawSql \(basePtr, totalLen) ->
            alloca \ppStmt ->
                alloca \ppTail ->
                    go (basePtr `plusPtr` totalLen) ppStmt ppTail basePtr
    where
        go endPtr ppStmt ppTail curPtr
            | curPtr >= endPtr = pure (Right ())
            | otherwise = do
                poke ppStmt nullPtr
                poke ppTail nullPtr
                let remaining = fromIntegral (endPtr `minusPtr` curPtr)
                rc <- apiPrepareV2 api pdb curPtr remaining ppStmt ppTail
                stmtPtr <- peek ppStmt
                tailPtr <- peek ppTail
                ddl <- isDdlPrefix curPtr endPtr
                when (rc == 0 && stmtPtr /= nullPtr && ddl) $
                    void (apiStep api stmtPtr)
                when (stmtPtr /= nullPtr) $
                    void (apiFinalize api stmtPtr)
                case rc of
                    0 ->
                        if tailPtr == nullPtr || tailPtr <= curPtr
                            then pure (Right ())
                            else go endPtr ppStmt ppTail tailPtr
                    _ -> do
                        details <- sqliteErrmsg api db
                        let lower = T.toLower details
                            isSyntax =
                                any
                                    (`T.isInfixOf` lower)
                                    [ "syntax error"
                                    , "incomplete input"
                                    , "unrecognized token"
                                    , "natural join"
                                    , "cannot have both on and using"
                                    ]
                        if isSyntax
                            then pure (Left details)
                            else
                                if tailPtr /= nullPtr && tailPtr > curPtr
                                    then do
                                        prevByte :: Word8 <- peekByteOff tailPtr (-1)
                                        if prevByte == 59
                                            then go endPtr ppStmt ppTail tailPtr
                                            else advancePastSemicolon curPtr endPtr >>= go endPtr ppStmt ppTail
                                    else advancePastSemicolon curPtr endPtr >>= go endPtr ppStmt ppTail
        peekW :: Ptr CChar -> IO Word8
        peekW = peek . castPtr
        isDdlPrefix curPtr endPtr = do
            (word, _) <- nextWord curPtr endPtr
            pure (word `elem` ["CREATE", "ALTER", "DROP"])
        isTriggerHeader curPtr endPtr = do
            (w1, p1) <- nextWord curPtr endPtr
            if w1 /= "CREATE"
                then pure False
                else do
                    (w2, p2) <- nextWord p1 endPtr
                    if w2 `elem` ["TEMP", "TEMPORARY"]
                        then do
                            (w3, _) <- nextWord p2 endPtr
                            pure (w3 == "TRIGGER")
                        else pure (w2 == "TRIGGER")
        nextWord ptr endPtr = do
            p <- skipWsCommentsPtr ptr endPtr
            readWordRev [] p endPtr
        readWordRev acc ptr endPtr
            | ptr >= endPtr = pure (map (toUpper . toEnum . fromIntegral) (reverse acc), ptr)
            | otherwise = do
                b <- peekW ptr
                if isIdentByte b
                    then readWordRev (b : acc) (ptr `plusPtr` 1) endPtr
                    else pure (map (toUpper . toEnum . fromIntegral) (reverse acc), ptr)
        skipWsCommentsPtr ptr endPtr
            | ptr >= endPtr = pure endPtr
            | otherwise = do
                b <- peekW ptr
                if b `elem` [9, 10, 12, 13, 32]
                    then skipWsCommentsPtr (ptr `plusPtr` 1) endPtr
                    else
                        if b == 45 && (ptr `plusPtr` 1) < endPtr
                            then do
                                b1 <- peekW (ptr `plusPtr` 1)
                                if b1 == 45
                                    then skipLineComment (ptr `plusPtr` 2) endPtr >>= flip skipWsCommentsPtr endPtr
                                    else pure ptr
                            else
                                if b == 47 && (ptr `plusPtr` 1) < endPtr
                                    then do
                                        b1 <- peekW (ptr `plusPtr` 1)
                                        if b1 == 42
                                            then skipBlockCommentPtr (ptr `plusPtr` 2) endPtr >>= flip skipWsCommentsPtr endPtr
                                            else pure ptr
                                    else pure ptr
        skipLineComment ptr endPtr
            | ptr >= endPtr = pure endPtr
            | otherwise = do
                b <- peekW ptr
                if b == 10
                    then pure (ptr `plusPtr` 1)
                    else skipLineComment (ptr `plusPtr` 1) endPtr
        skipBlockCommentPtr ptr endPtr
            | ptr >= endPtr = pure endPtr
            | otherwise = do
                b <- peekW ptr
                if b == 42 && (ptr `plusPtr` 1) < endPtr
                    then do
                        b1 <- peekW (ptr `plusPtr` 1)
                        if b1 == 47
                            then pure (ptr `plusPtr` 2)
                            else skipBlockCommentPtr (ptr `plusPtr` 1) endPtr
                    else skipBlockCommentPtr (ptr `plusPtr` 1) endPtr
        skipDelimited quoteByte ptr endPtr
            | ptr >= endPtr = pure endPtr
            | otherwise = do
                b <- peekW ptr
                if b == quoteByte
                    then
                        if (ptr `plusPtr` 1) < endPtr
                            then do
                                b1 <- peekW (ptr `plusPtr` 1)
                                if b1 == quoteByte
                                    then skipDelimited quoteByte (ptr `plusPtr` 2) endPtr
                                    else pure (ptr `plusPtr` 1)
                            else pure (ptr `plusPtr` 1)
                    else skipDelimited quoteByte (ptr `plusPtr` 1) endPtr
        skipBracket ptr endPtr
            | ptr >= endPtr = pure endPtr
            | otherwise = do
                b <- peekW ptr
                if b == 93
                    then pure (ptr `plusPtr` 1)
                    else skipBracket (ptr `plusPtr` 1) endPtr
        advancePastSemicolon startPtr endPtr = do
            trig <- isTriggerHeader startPtr endPtr
            scanStmt trig False (0 :: Int) startPtr
            where
                scanStmt trig inTrigBody caseDepth ptr = do
                    p <- skipWsCommentsPtr ptr endPtr
                    if p >= endPtr
                        then pure endPtr
                        else do
                            b <- peekW p
                            case b of
                                59 ->
                                    if inTrigBody
                                        then scanStmt trig True caseDepth (p `plusPtr` 1)
                                        else pure (p `plusPtr` 1)
                                39 -> skipDelimited 39 (p `plusPtr` 1) endPtr >>= scanStmt trig inTrigBody caseDepth
                                34 -> skipDelimited 34 (p `plusPtr` 1) endPtr >>= scanStmt trig inTrigBody caseDepth
                                96 -> skipDelimited 96 (p `plusPtr` 1) endPtr >>= scanStmt trig inTrigBody caseDepth
                                91 -> skipBracket (p `plusPtr` 1) endPtr >>= scanStmt trig inTrigBody caseDepth
                                _
                                    | isIdentByte b -> do
                                        (w, nextP) <- readWordRev [] p endPtr
                                        let (inBody', depth')
                                                | not trig = (False, 0)
                                                | not inTrigBody && w == "BEGIN" = (True, 0)
                                                | inTrigBody && w == "CASE" = (True, caseDepth + 1)
                                                | inTrigBody && w == "END" && caseDepth > 0 = (True, caseDepth - 1)
                                                | inTrigBody && w == "END" = (False, 0)
                                                | otherwise = (inTrigBody, caseDepth)
                                        scanStmt trig inBody' depth' nextP
                                    | otherwise -> scanStmt trig inTrigBody caseDepth (p `plusPtr` 1)
        isIdentByte b =
            (b >= 65 && b <= 90) || (b >= 97 && b <= 122) || b == 95

-- | Shared DB-backed syntax probes for corpus and generated cases.
module SyntaxAlignmentChecks.Engine (
    parseCorpusStmts,
    withDuckDBConn,
    duckdbExtractOne,
    sqliteSyntaxCheckWithSchema,
    sqlitePrepareSyntaxCheck,
) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (bracket, try)
import Control.Monad (void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (toUpper)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import Database.SQLite3 qualified as Sqlite
import Database.SQLite3.Bindings qualified as SqliteBindings
import Database.SQLite3.Bindings.Types qualified as SqliteTypes
import Database.SQLite3.Direct qualified as SqliteDirect
import Foreign.C.String (peekCString)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (minusPtr, nullPtr, plusPtr)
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
sharedSqliteLock :: MVar Sqlite.Database
sharedSqliteLock = unsafePerformIO do
    db <- Sqlite.open ":memory:"
    Sqlite.exec
        db
        "CREATE TABLE t (a INT PRIMARY KEY, b INT); CREATE TABLE u (a INT PRIMARY KEY, b INT);"
    newMVar db

sqliteSyntaxCheckWithSchema :: ByteString -> IO (Either Text ())
sqliteSyntaxCheckWithSchema sql =
    withMVar sharedSqliteLock \db -> do
        res <-
            try
                ( bracket (Sqlite.prepare db (TE.decodeUtf8 sql)) Sqlite.finalize \_ ->
                    pure ()
                ) ::
                IO (Either Sqlite.SQLError ())
        pure $ case res of
            Right () -> Right ()
            Left err ->
                let details = Sqlite.sqlErrorDetails err
                    lower = T.toLower details
                    isCatalogOnly =
                        any
                            (`T.isInfixOf` lower)
                            [ "no such column"
                            , "no such function"
                            , "no such table"
                            ]
                 in if isCatalogOnly then Right () else Left details

sqlitePrepareSyntaxCheck :: Sqlite.Database -> ByteString -> IO (Either Text ())
sqlitePrepareSyntaxCheck (SqliteDirect.Database pdb) rawSql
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
                rc <- SqliteBindings.c_sqlite3_prepare_v2 pdb curPtr remaining ppStmt ppTail
                stmtPtr <- peek ppStmt
                tailPtr <- peek ppTail
                ddl <- isDdlPrefix curPtr endPtr
                when (rc == SqliteTypes.CError 0 && stmtPtr /= nullPtr && ddl) $
                    void (SqliteBindings.c_sqlite3_step stmtPtr)
                when (stmtPtr /= nullPtr) $
                    void (SqliteBindings.c_sqlite3_finalize stmtPtr)
                case rc of
                    SqliteTypes.CError 0 ->
                        if tailPtr == nullPtr || tailPtr <= curPtr
                            then pure (Right ())
                            else go endPtr ppStmt ppTail tailPtr
                    _ -> do
                        details <- T.pack <$> (peekCString =<< SqliteBindings.c_sqlite3_errmsg pdb)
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
                                            else pure (Right ())
                                    else pure (Right ())
        isDdlPrefix curPtr endPtr = do
            let maxLen = min 512 (endPtr `minusPtr` curPtr)
            bytes <- mapM (peekByteOff curPtr) [0 .. maxLen - 1] :: IO [Word8]
            let stripped = skipWsComments bytes
                word = map (toUpper . toEnum . fromIntegral) (takeWhile isIdentByte stripped)
            pure (word `elem` ["CREATE", "ALTER", "DROP"])
        isIdentByte b =
            (b >= 65 && b <= 90) || (b >= 97 && b <= 122) || b == 95
        skipWsComments [] = []
        skipWsComments (b : bs)
            | b `elem` [9, 10, 12, 13, 32] = skipWsComments bs
        skipWsComments (45 : 45 : bs) = skipWsComments (drop 1 (dropWhile (/= 10) bs))
        skipWsComments (47 : 42 : bs) = skipBlockComment bs
        skipWsComments bs = bs
        skipBlockComment [] = []
        skipBlockComment (42 : 47 : bs) = skipWsComments bs
        skipBlockComment (_ : bs) = skipBlockComment bs

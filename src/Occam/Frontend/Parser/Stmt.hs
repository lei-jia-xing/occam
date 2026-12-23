{- | Statement dispatch facade routing top-level SQL statements to domain parsers.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L991): https://www.postgresql.org/docs/18/sql-commands.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L2403): https://dev.mysql.com/doc/refman/8.4/en/sql-statements.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L18347): https://mariadb.com/kb/en/sql-statements/
- SQLite 3.53 (version-3.53.3, src/parse.y#L181): https://www.sqlite.org/lang.html
- DuckDB 1.5 (v1.5.5, third_party/libpg_query/grammar/grammar.y#L178): https://duckdb.org/docs/1.5/sql/statements/overview
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/ParserQueryWithOutput.cpp#L74): https://clickhouse.com/docs/sql-reference/statements
-}
module Occam.Frontend.Parser.Stmt (
    parseStatement,
) where

import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.Foldable (find)
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Occam.Frontend.AST.Query (WithClause)
import Occam.Frontend.AST.Statement
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.DDL (parseAlter, parseCreate, parseDrop)
import Occam.Frontend.Parser.Query (parseOptionalWith, parseQueryRest)
import Occam.Frontend.Parser.Stmt.DML (
    parseDeleteFrom,
    parseInsertFrom,
    parseMergeFrom,
    parseUpdateFrom,
    parseUse,
 )
import Occam.Frontend.Parser.Stmt.Session (
    parseGrant,
    parseLockTables,
    parsePragma,
    parseReset,
    parseSet,
    parseTransaction,
    parseUnlockTables,
 )
import Occam.Frontend.Parser.Stmt.Utility (
    parseAnalyze,
    parseAttach,
    parseCall,
    parseComment,
    parseCopy,
    parseCursor,
    parseDeallocate,
    parseDescribe,
    parseDetach,
    parseDo,
    parseExchange,
    parseExecute,
    parseExistsObj,
    parseExplain,
    parseInstallLoad,
    parseNotify,
    parseOptimize,
    parsePivot,
    parsePrepare,
    parseRefreshMaterializedView,
    parseReindex,
    parseRenameTable,
    parseShow,
    parseSystem,
    parseTruncate,
    parseVacuum,
 )
import Occam.Frontend.Span (ByteSpan, Located (..))
import Occam.Parser.Grammar (
    DmlGrammar (..),
    GrammarProfile (..),
    QueryGrammar (..),
    WithDml (..),
 )

-- ---------------------------------------------------------------------------
-- Statement dispatch
-- ---------------------------------------------------------------------------

-- | Parse one statement, including an optional leading WITH clause.
parseStatement :: StatementContext -> P (Located Statement)
parseStatement context = do
    start <- currentSpan
    mWith <- parseOptionalWith
    mt <- peekTok
    case mt of
        Nothing -> unexpectedHere "expected a statement"
        Just (L sp tok)
            | tok == TokLParen || maybe False (wordIn ["SELECT", "VALUES", "TABLE", "FROM"]) (headWordOf tok) ->
                rewrap StatementQuery <$> parseQueryRest RequiredQuery start mWith
            | Just w <- headWordOf tok
            , asciiEqCI "INSERT" w ->
                withDml context mWith WithInsert sp "INSERT" $
                    rewrap StatementInsert <$> parseInsertFrom False start mWith
            | Just w <- headWordOf tok
            , asciiEqCI "UPDATE" w ->
                withDml context mWith WithUpdate sp "UPDATE" $
                    rewrap StatementUpdate <$> parseUpdateFrom start mWith
            | Just w <- headWordOf tok
            , asciiEqCI "DELETE" w ->
                withDml context mWith WithDelete sp "DELETE" $
                    parseDeleteFrom start mWith
            | Just w <- headWordOf tok
            , asciiEqCI "MERGE" w ->
                withDml context mWith WithMerge sp "MERGE" $
                    rewrap StatementMerge <$> parseMergeFrom start mWith
            | Just w <- headWordOf tok
            , asciiEqCI "REPLACE" w -> do
                _ <- requireSupport (dmlReplace . gramDml) sp "REPLACE"
                withDml context mWith WithReplace sp "REPLACE" $
                    rewrap StatementInsert <$> parseInsertFrom True start mWith
            | context == InCteBody
            , Just w <- headWordOf tok
            , asciiEqCI "COPY" w ->
                withDml context mWith WithCopyTo sp "COPY" $
                    rewrap StatementCopy <$> parseCopy context
            | context == InCteBody -> unexpectedHere "expected a query or data-modifying CTE body"
            | isJust mWith ->
                throwParse
                    ParseUnsupported
                    sp
                    "WITH is only supported before a query, INSERT, REPLACE, UPDATE, DELETE, or MERGE statement"
            | otherwise -> parseNoWithStatement

-- Check both positions at the actual verb, even in AS (WITH ... DELETE ...).
-- A WITH belonging to an INSERT source query has a separate parser.
withDml ::
    StatementContext -> Maybe (Located WithClause) -> WithDml -> ByteSpan -> ByteString -> P a -> P a
withDml context mWith headKind sp keyword action = do
    when (context == InCteBody) do
        allowed <- asksGrammar (Set.member headKind . qryCteDmlBodies . gramQuery)
        unless allowed $
            throwParse ParseUnsupported sp (decodeBS keyword <> " is not supported in a CTE body")
    when (isJust mWith) do
        allowed <- asksGrammar (Set.member headKind . dmlLeadingWith . gramDml)
        unless allowed $
            throwParse
                ParseUnsupported
                sp
                ("a statement-leading WITH is not supported before " <> decodeBS keyword)
    action

parseNoWithStatement :: P (Located Statement)
parseNoWithStatement = do
    mw <- currentHeadWord
    case mw of
        Nothing -> unexpectedHere "expected a statement"
        Just w -> case find (\(kw, _) -> asciiEqCI kw w) statementDispatch of
            Just (_, action) -> action
            Nothing -> do
                mt <- peekTok
                case mt of
                    Just tok -> unexpectedUnsupported tok ("unsupported statement " <> decodeBS w)
                    Nothing -> unexpectedHere "expected a statement"
    where
        statementDispatch :: [(ByteString, P (Located Statement))]
        statementDispatch =
            [ ("CREATE", rewrap StatementCreate <$> parseCreate)
            , ("DROP", rewrap StatementDrop <$> parseDrop)
            , ("ALTER", rewrap StatementAlter <$> parseAlter)
            , ("PRAGMA", rewrap StatementPragma <$> parsePragma)
            , ("SET", rewrap StatementSet <$> parseSet)
            , ("RESET", rewrap StatementReset <$> parseReset)
            , ("LOCK", rewrap StatementLockTables <$> parseLockTables)
            , ("UNLOCK", parseUnlockTables)
            , ("GRANT", rewrap StatementGrant <$> parseGrant False)
            , ("REVOKE", rewrap StatementGrant <$> parseGrant True)
            , ("USE", rewrap StatementUse <$> parseUse)
            , ("EXPLAIN", rewrap StatementExplain <$> parseExplain)
            , ("COPY", rewrap StatementCopy <$> parseCopy GeneralStatement)
            , ("ANALYZE", rewrap StatementAnalyze <$> parseAnalyze)
            , ("VACUUM", rewrap StatementVacuum <$> parseVacuum)
            , ("ATTACH", rewrap StatementAttach <$> parseAttach)
            , ("DETACH", rewrap StatementDetach <$> parseDetach)
            , ("DECLARE", rewrap StatementCursor <$> parseCursor "DECLARE")
            , ("FETCH", rewrap StatementCursor <$> parseCursor "FETCH")
            , ("MOVE", rewrap StatementCursor <$> parseCursor "MOVE")
            , ("CLOSE", rewrap StatementCursor <$> parseCursor "CLOSE")
            , ("PREPARE", rewrap StatementPrepare <$> parsePrepare)
            , ("EXECUTE", rewrap StatementExecute <$> parseExecute)
            , ("DEALLOCATE", rewrap StatementDeallocate <$> parseDeallocate)
            , ("TRUNCATE", rewrap StatementTruncate <$> parseTruncate)
            , ("PIVOT", rewrap StatementPivot <$> parsePivot)
            , ("UNPIVOT", rewrap StatementPivot <$> parsePivot)
            , ("NOTIFY", rewrap StatementNotify <$> parseNotify)
            , ("RENAME", rewrap StatementRenameTable <$> parseRenameTable)
            , ("OPTIMIZE", rewrap StatementOptimize <$> parseOptimize)
            , ("SHOW", rewrap StatementShow <$> parseShow)
            , ("REFRESH", rewrap StatementRefreshMaterializedView <$> parseRefreshMaterializedView)
            , ("COMMENT", rewrap StatementComment <$> parseComment)
            , ("DO", rewrap StatementDo <$> parseDo)
            , ("CALL", rewrap StatementCall <$> parseCall)
            , ("REINDEX", rewrap StatementReindex <$> parseReindex)
            , ("INSTALL", rewrap StatementInstall <$> parseInstallLoad False False)
            , ("FORCE", rewrap StatementInstall <$> parseInstallLoad True False)
            , ("LOAD", rewrap StatementInstall <$> parseInstallLoad False True)
            , ("DESCRIBE", rewrap StatementDescribe <$> parseDescribe False)
            , ("DESC", rewrap StatementDescribe <$> parseDescribe False)
            , ("SUMMARIZE", rewrap StatementDescribe <$> parseDescribe True)
            , ("SYSTEM", rewrap StatementSystem <$> parseSystem)
            , ("EXCHANGE", rewrap StatementExchange <$> parseExchange)
            , ("EXISTS", rewrap StatementExists <$> parseExistsObj)
            , ("BEGIN", tx)
            , ("START", tx)
            , ("COMMIT", tx)
            , ("ROLLBACK", tx)
            , ("ABORT", tx)
            , ("SAVEPOINT", tx)
            , ("RELEASE", tx)
            , ("END", tx)
            ]
        tx = rewrap StatementTransaction <$> parseTransaction

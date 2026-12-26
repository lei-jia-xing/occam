{- | Utility and administrative statement parsers (EXPLAIN, COPY, ANALYZE, VACUUM, ATTACH, PREPARE, TRUNCATE, PIVOT, SHOW, COMMENT, DO, CALL, REINDEX, DESCRIBE, EXCHANGE).

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L1150,#L3385,#L4925,#L7126,#L7150,#L9145,#L9297,#L11908,#L11940,#L12049,#L12107,#L12137): https://www.postgresql.org/docs/18/sql-commands.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L2557,#L3820,#L12720): https://dev.mysql.com/doc/refman/8.4/en/do.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L8264): https://mariadb.com/kb/en/administrative-sql-statements/
- SQLite 3.53 (version-3.53.3, src/parse.y#L1705,#L1869): https://www.sqlite.org/lang_vacuum.html
- DuckDB 1.5 (v1.5.5, src/parser/parser.cpp#L221): https://duckdb.org/docs/1.5/sql/statements/overview
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/ParserOptimizeQuery.cpp#L26, src/Parsers/ParserSystemQuery.cpp#L268): https://clickhouse.com/docs/sql-reference/statements/system
-}
module Occam.Frontend.Parser.Stmt.Utility (
    parseRefreshMaterializedView,
    parseExplain,
    parseCopy,
    parseAnalyze,
    parseVacuum,
    parseAttach,
    parseDetach,
    parsePrepare,
    parseCursor,
    parseExecute,
    parseDeallocate,
    parseTruncate,
    parsePivot,
    parseNotify,
    parseRenameTable,
    parseOptimize,
    parseShow,
    parseComment,
    parseDo,
    parseCall,
    parseReindex,
    parseInstallLoad,
    parseDescribe,
    parseSystem,
    parseExchange,
    parseExistsObj,
) where

import Control.Monad (join, unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Statement
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.DDL (
    parseDropBehavior,
    parseIfExists,
    parseIfNotExists,
    parseOptionalOnCluster,
    parseOptionalOnClusterName,
 )
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.Query (parseLimitClause, parsePivot, parseQuery)
import Occam.Frontend.Span (ByteSpan (..), Located (..), spanEnd, spanIsEmpty, spanStart)
import Occam.Parser.Grammar (
    AttachDetachStyle (..),
    CallStyle (..),
    DoStyle (..),
    GrammarProfile (..),
    OptimizeStyle (..),
    PrepareStyle (..),
    QueryGrammar (..),
    ReindexStyle (..),
    UtilityGrammar (..),
    VacuumStyle (..),
 )

-- | Ordinary named portal forms; unsupported orientations stay unmodeled.
parseCursor :: ByteString -> P (Located CursorStmt)
parseCursor verb = withLocated do
    tok <- expectWordCI verb
    _ <- requireSupport (utilCursor . gramUtility) (locSpan tok) "cursor commands"
    case verb of
        "DECLARE" -> do
            name <- parseNamePart
            scroll <-
                matchAnyWordCI ["NO", "SCROLL"] >>= \case
                    Just (_, "NO") -> expectWordCI "SCROLL" $> CursorScrollForbidden
                    Just _ -> pure CursorScrollAllowed
                    Nothing -> pure CursorScrollDefault
            _ <- expectWordCI "CURSOR"
            hold <-
                matchAnyWordCI ["WITH", "WITHOUT"] >>= \case
                    Nothing -> pure False
                    Just (_, option) -> expectWordCI "HOLD" $> (option == "WITH")
            _ <- expectWordCI "FOR"
            DeclareCursor name scroll hold <$> parseQuery
        "CLOSE" -> do
            every <- isJust <$> matchWordCI "ALL"
            CloseCursor <$> if every then pure Nothing else Just <$> parseNamePart
        _ -> do
            direction <-
                matchAnyWordCI ["NEXT", "PRIOR", "FIRST", "LAST", "ALL", "FORWARD", "BACKWARD"] >>= \case
                    Just (_, "PRIOR") -> pure CursorPrior
                    Just (_, "FIRST") -> pure CursorFirst
                    Just (_, "LAST") -> pure CursorLast
                    Just (_, "ALL") -> pure CursorAll
                    Just (_, "FORWARD") -> CursorForward <$> count
                    Just (_, "BACKWARD") -> CursorBackward <$> count
                    _ -> pure CursorNext
            _ <- matchAnyWordCI ["FROM", "IN"]
            name <- parseNamePart
            pure (if verb == "FETCH" then FetchCursor name direction else MoveCursor name direction)
    where
        count =
            matchWordCI "ALL" >>= \case
                Just _ -> pure (Just "ALL")
                Nothing ->
                    peekTok >>= \case
                        Just (L _ (TokLiteral LitNumber bytes)) | BS.all (\b -> b >= 48 && b <= 57) bytes -> advanceTok $> Just bytes
                        _ -> pure Nothing

-- | Parse PostgreSQL @REFRESH MATERIALIZED VIEW@ and its concurrency/data flags.
parseRefreshMaterializedView :: P (Located RefreshMaterializedViewStmt)
parseRefreshMaterializedView = withLocated do
    tok <- expectWordCI "REFRESH"
    _ <- requireSupport (utilRefreshMatView . gramUtility) (locSpan tok) "REFRESH MATERIALIZED VIEW"
    expectWordsCI ["MATERIALIZED", "VIEW"]
    concurrently <- isJust <$> matchWordCI "CONCURRENTLY"
    name <- parseName
    withData <-
        fromMaybe True <$> whenWord "WITH" do
            noData <- isJust <$> matchWordCI "NO"
            _ <- expectWordCI "DATA"
            pure (not noData)
    pure (RefreshMaterializedViewStmt concurrently name withData)

-- | Parse @EXPLAIN@ options followed by the statement being explained.
parseExplain :: P (Located ExplainStmt)
parseExplain = withLocated do
    _ <- expectWordCI "EXPLAIN"
    options <- parseExplainOptions []
    _ <- currentHeadWord >>= maybe (unexpectedHere "expected a statement after EXPLAIN") pure
    ExplainStmt (reverse options) <$> parseStatementHook

parseExplainOptions :: [Located ExplainOption] -> P [Located ExplainOption]
parseExplainOptions acc =
    peekTok >>= \case
        Just (L _ TokLParen) -> do
            opts <- inParens (parseExplainParenOptions [])
            parseExplainOptions (reverse opts ++ acc)
        Just (L _ (TokWord wt))
            | Just uw <- unquotedWord wt
            , asciiEqCI "ANALYZE" (wordRaw uw) || not (isStatementStartWord (wordRaw uw)) -> do
                option <- parseExplainOption
                parseExplainOptions (option : acc)
        _ -> pure acc

parseExplainParenOptions :: [Located ExplainOption] -> P [Located ExplainOption]
parseExplainParenOptions acc =
    peekTok >>= \case
        Just (L _ TokRParen) -> pure (reverse acc)
        Just (L _ TokComma) -> advanceTok *> parseExplainParenOptions acc
        Just (L _ (TokWord _)) -> do
            option <- parseExplainOption
            parseExplainParenOptions (option : acc)
        _ -> pure (reverse acc)

parseExplainOption :: P (Located ExplainOption)
parseExplainOption = do
    nameTok <- advanceTok
    let nameRaw = tokenRaw nameTok
    value <- evalContT do
        onTok TokEq (Just <$> parseExplainOptionValue)
        lift do
            mt <- peekTok
            nextWord <- currentWord
            nextNext <- wordAt 1
            case (mt, nextWord, nextNext) of
                (Just (L _ (TokLiteral _ _)), _, _) -> Just <$> parseExplainOptionValue
                (_, Just (_, raw), Just (_, afterRaw))
                    | not (isStatementStartWord raw)
                    , isStatementStartWord afterRaw -> do
                        valueTok <- advanceTok
                        pure (Just (L (locSpan valueTok) (asciiUpperBS raw)))
                _ -> pure Nothing
    locatedSpanning (locSpan nameTok) (ExplainOption (L (locSpan nameTok) (asciiUpperBS nameRaw)) value)

parseExplainOptionValue :: P (Located ByteString)
parseExplainOptionValue = do
    tok <- advanceTok
    pure (L (locSpan tok) (optionValueRaw tok))

optionValueRaw :: SpannedToken -> ByteString
optionValueRaw tok = case locValue tok of
    TokWord WordToken {wordQuote = Nothing, wordRaw} -> asciiUpperBS wordRaw
    _ -> tokenRaw tok

-- | Parse @COPY@ source, direction, endpoint, and supported option spellings.
parseCopy :: StatementContext -> P (Located CopyStmt)
parseCopy context = withLocated do
    tok <- expectWordCI "COPY"
    _ <- requireSupport (utilCopy . gramUtility) (locSpan tok) "COPY"
    source <- evalContT do
        onTok TokLParen do
            _ <- requireSupport (utilCopyQuery . gramUtility) (locSpan tok) "COPY (query)"
            query <- parseQuery
            _ <- expectTok TokRParen
            pure (CopySourceQuery query)
        lift do
            table <- parseName
            CopySourceTable table <$> parseOptionalColumnNames
    direction <- evalContT do
        onWordTok "FROM" \from -> do
            when (context == InCteBody) $
                throwParse ParseUnsupported (locSpan from) "COPY FROM is not a CTE body"
            pure CopyFrom
        lift (expectWordCI "TO" $> CopyTo)
    when (isQueryCopy source && direction == CopyFrom) $
        throwParse
            ParseUnsupported
            (locSpan tok)
            "COPY (query) only supports TO"
    target <- peekTok >>= parseTarget
    CopyStmt source direction target <$> parseCopyOptions context
    where
        isQueryCopy = \case
            CopySourceQuery _ -> True
            CopySourceTable _ _ -> False

        parseTarget = \case
            Just (L sp (TokLiteral kind raw))
                | context == GeneralStatement || kind == LitString ->
                    advanceTok $> CopyFile (L sp (Literal kind raw))
            Just (L sp _)
                | context == InCteBody ->
                    throwParse ParseUnsupported sp "COPY TO in a CTE requires a literal file destination"
            Just (L _ (TokWord wt))
                | Just uw <- unquotedWord wt -> parseWordTarget (wordRaw uw)
            _ -> unexpectedHere "expected a COPY target"

        parseWordTarget raw
            | asciiEqCI "STDIN" raw = advanceTok $> CopyStdin
            | asciiEqCI "STDOUT" raw = advanceTok $> CopyStdout
            | asciiEqCI "PROGRAM" raw = do
                _ <- advanceTok
                litTok <- advanceTok
                case locValue litTok of
                    TokLiteral kind s -> pure (CopyProgram (L (locSpan litTok) (Literal kind s)))
                    _ -> unexpectedHere "expected a program string"
            | otherwise = unexpectedHere "expected a COPY target"

parseCopyOptions :: StatementContext -> P [Located CopyOption]
parseCopyOptions InCteBody = do
    mWith <- matchWordCI "WITH"
    peekTok >>= \case
        Just (L _ TokLParen) -> parseParenList parseCopyOption
        _ | isJust mWith -> unexpectedHere "expected parenthesized COPY options"
        _ -> pure []
parseCopyOptions GeneralStatement = do
    _ <- matchWordCI "WITH"
    peekTok >>= \case
        Just (L _ TokLParen) -> parseOptionalParenList parseCopyOption
        _ -> parseCopyOptionWords []

parseCopyOptionWords :: [Located CopyOption] -> P [Located CopyOption]
parseCopyOptionWords acc =
    currentWord >>= \case
        Just (tok, raw)
            | not (isStatementStartWord raw) -> do
                _ <- advanceTok
                mValue <- parseOptionalCopyValue
                let nameSpan = locSpan tok
                    optionSpan =
                        ByteSpan
                            (spanStart nameSpan)
                            (maybe (spanEnd nameSpan) (spanEnd . locSpan) mValue)
                parseCopyOptionWords
                    (L optionSpan (CopyOption (L nameSpan (asciiUpperBS raw)) mValue) : acc)
        _ -> pure (reverse acc)

parseCopyOption :: P (Located CopyOption)
parseCopyOption = withLocated do
    nameTok <- advanceTok
    let nameUpper = asciiUpperBS (tokenRaw nameTok)
    mValue <-
        if copyOptionTakesValue nameUpper
            then Just <$> parseExplainOptionValue
            else parseOptionalCopyValue
    pure (CopyOption (L (locSpan nameTok) nameUpper) mValue)

parseOptionalCopyValue :: P (Maybe (Located ByteString))
parseOptionalCopyValue = evalContT do
    lift currentWord >>= traverse_ \(valueTok, valueRaw) ->
        unless (isKnownCopyOption valueRaw) $
            lift (advanceTok $> Just (L (locSpan valueTok) (asciiUpperBS valueRaw))) >>= earlyExit
    lift peekTok >>= traverse_ \case
        tok@(L sp (TokLiteral _ _)) ->
            lift (advanceTok $> Just (L sp (optionValueRaw tok))) >>= earlyExit
        _ -> pure ()
    pure Nothing

copyOptionTakesValue :: ByteString -> Bool
copyOptionTakesValue = wordIn ["FORMAT", "DELIMITER", "NULL", "QUOTE", "ESCAPE", "ENCODING"]

isKnownCopyOption :: ByteString -> Bool
isKnownCopyOption =
    wordIn
        ["HEADER", "CSV", "BINARY", "FREEZE", "OIDS", "DELIMITER", "NULL", "QUOTE", "ESCAPE", "FORMAT"]

-- | Parse @ANALYZE@ with an optional table and column list.
parseAnalyze :: P (Located AnalyzeStmt)
parseAnalyze = withLocated do
    tok <- expectWordCI "ANALYZE"
    _ <- requireSupport (utilAnalyze . gramUtility) (locSpan tok) "ANALYZE"
    _ <- matchWordCI "TABLE"
    verbose <- isJust <$> matchWordCI "VERBOSE"
    AnalyzeStmt verbose <$> parseAnalyzeTables

parseAnalyzeTables :: P [Located AnalyzeTable]
parseAnalyzeTables =
    peekTok >>= \case
        Just (L _ (TokWord _)) -> parseCommaSeparated parseAnalyzeTable
        _ -> pure []

parseAnalyzeTable :: P (Located AnalyzeTable)
parseAnalyzeTable = withLocated do
    (table, _only) <-
        parseRelationExprIfSupported (qryFromOnly . gramQuery) (qryFromDescendantStar . gramQuery)
    AnalyzeTable table <$> parseOptionalColumnNames

-- | Parse SQLite @VACUUM INTO@ or PostgreSQL/DuckDB vacuum options and target.
parseVacuum :: P (Located VacuumStmt)
parseVacuum = withLocated do
    tok <- expectWordCI "VACUUM"
    style <- asksGrammar (utilVacuum . gramUtility)
    case style of
        VacuumNone -> unexpectedUnsupported tok "VACUUM is not supported by this dialect"
        VacuumSqlite -> do
            mIntoFirst <- wordIsCurrent "INTO"
            schema <-
                if mIntoFirst
                    then pure Nothing
                    else
                        peekTok >>= \case
                            Just (L _ (TokWord _)) -> Just <$> parseName
                            _ -> pure Nothing
            into <- whenWord "INTO" parseExpr
            pure (VacuumStmt False False False False schema Nothing [] into)
        VacuumPgDuck -> do
            (full, freeze, verbose, analyzeOpt) <- parseVacuumOptions
            (table, cols) <-
                peekTok >>= \case
                    Just (L _ (TokWord _)) -> do
                        mInto <- wordIsCurrent "INTO"
                        if mInto
                            then pure (Nothing, [])
                            else do
                                (tbl, _only) <-
                                    parseRelationExprIfSupported
                                        (qryFromOnly . gramQuery)
                                        (qryFromDescendantStar . gramQuery)
                                vacuumCols <- parseOptionalColumnNames
                                pure (Just tbl, vacuumCols)
                    _ -> pure (Nothing, [])
            pure (VacuumStmt full freeze verbose analyzeOpt Nothing table cols Nothing)

parseVacuumOptions :: P (Bool, Bool, Bool, Bool)
parseVacuumOptions = do
    mOpen <- peekToken
    if mOpen == Just TokLParen
        then inParens do
            opts <- parseCommaSeparated parseOneParenOpt
            pure (foldl' mergeOpt (False, False, False, False) opts)
        else go False False False False
    where
        parseOneParenOpt = do
            nameU <-
                currentHeadWord >>= \case
                    Just raw -> do
                        _ <- advanceTok
                        pure raw
                    Nothing -> unexpectedHere "expected VACUUM option"
            mVal <-
                peekTok >>= \case
                    Just (L _ TokComma) -> pure Nothing
                    Just (L _ TokRParen) -> pure Nothing
                    Just (L _ (TokWord wt)) -> do
                        _ <- advanceTok
                        pure (Just (Left (wordRaw wt)))
                    Just (L _ TokMinus) ->
                        peekTokAt 1 >>= \case
                            Just (L _ (TokLiteral LitNumber r)) -> do
                                _ <- advanceTok
                                _ <- advanceTok
                                pure (Just (Left ("-" <> r)))
                            _ -> pure Nothing
                    Just (L _ TokPlus) ->
                        peekTokAt 1 >>= \case
                            Just (L _ (TokLiteral LitNumber r)) -> do
                                _ <- advanceTok
                                _ <- advanceTok
                                pure (Just (Left r))
                            _ -> pure Nothing
                    Just lit@(L _ (TokLiteral _ _)) -> do
                        _ <- advanceTok
                        pure (Just (Right lit))
                    _ -> pure Nothing
            let valEnabled = case mVal of
                    Nothing -> True
                    Just (Left vw) -> not (isPgBoolFalse vw)
                    Just (Right (L _ (TokLiteral LitNumber r))) -> r /= "0"
                    Just (Right (L _ (TokLiteral LitString r))) ->
                        not (isPgBoolFalse (unquoteOptLiteral r))
                    Just (Right _) -> True
            pure (nameU, valEnabled)
        mergeOpt (full, freeze, verbose, analyzeOpt) (optName, enabled)
            | asciiEqCI "FULL" optName = (enabled, freeze, verbose, analyzeOpt)
            | asciiEqCI "FREEZE" optName = (full, enabled, verbose, analyzeOpt)
            | asciiEqCI "VERBOSE" optName = (full, freeze, enabled, analyzeOpt)
            | asciiEqCI "ANALYZE" optName || asciiEqCI "ANALYSE" optName = (full, freeze, verbose, enabled)
            | otherwise = (full, freeze, verbose, analyzeOpt)
        go full freeze verbose analyzeOpt =
            currentHeadWord >>= \case
                Just w
                    | asciiEqCI "FULL" w -> expectWordCI "FULL" *> go True freeze verbose analyzeOpt
                    | asciiEqCI "FREEZE" w -> expectWordCI "FREEZE" *> go full True verbose analyzeOpt
                    | asciiEqCI "VERBOSE" w -> expectWordCI "VERBOSE" *> go full freeze True analyzeOpt
                    | asciiEqCI "ANALYZE" w -> expectWordCI "ANALYZE" *> go full freeze verbose True
                _ -> pure (full, freeze, verbose, analyzeOpt)

-- | Parse SQLite/DuckDB database attachment or ClickHouse object attachment.
parseAttach :: P (Located AttachStmt)
parseAttach = withLocated do
    tok <- expectWordCI "ATTACH"
    style <- asksGrammar (utilAttachDetach . gramUtility)
    case style of
        AttachDetachNone -> unexpectedUnsupported tok "ATTACH is not supported by this dialect"
        AttachDetachClickHouse -> do
            kind <- parseAttachObjectKind
            ifNotExists <- parseIfNotExists
            name <- parseName
            parseOptionalOnCluster
            pure (AttachObject kind name ifNotExists)
        AttachDetachSqlite -> parseAttachDb False True
        AttachDetachDuckDB -> parseAttachDb True False
    where
        parseAttachDb allowIfNotExists requireAlias = do
            _ <- matchWordCI "DATABASE"
            ifNotExists <- parseIfNotExists
            when (ifNotExists && not allowIfNotExists) $
                unexpectedHere "ATTACH ... IF NOT EXISTS is not supported by this dialect"
            source <- parseExpr
            alias <-
                whenWord "AS" parseNamePart >>= \case
                    Just a -> pure (Just a)
                    Nothing ->
                        if requireAlias
                            then unexpectedHere "ATTACH requires AS alias in SQLite"
                            else pure Nothing
            access <-
                if allowIfNotExists
                    then
                        peekTok >>= \case
                            Just (L _ TokLParen) -> Just <$> inParens (withLocated (expectWordCI "READ_ONLY" $> AttachReadOnly))
                            _ -> pure Nothing
                    else pure Nothing
            pure (AttachDatabase source alias ifNotExists access)

parseAttachObjectKind :: P (Located ByteString)
parseAttachObjectKind =
    currentWord >>= \case
        Just (tok, raw)
            | wordIn ["TABLE", "DICTIONARY", "DATABASE", "VIEW"] raw ->
                advanceTok $> L (locSpan tok) (asciiUpperBS raw)
        _ -> unexpectedHere "expected TABLE, DICTIONARY, DATABASE, or VIEW"

-- | Parse database detachment or ClickHouse object detachment.
parseDetach :: P (Located DetachStmt)
parseDetach = withLocated do
    tok <- expectWordCI "DETACH"
    style <- asksGrammar (utilAttachDetach . gramUtility)
    case style of
        AttachDetachNone -> unexpectedUnsupported tok "DETACH is not supported by this dialect"
        AttachDetachClickHouse -> do
            kind <- parseAttachObjectKind
            ifExists <- parseIfExists
            name <- parseName
            parseOptionalOnCluster
            syncFlag <- isJust <$> matchWordCI "SYNC"
            pure (DetachObject kind name ifExists syncFlag)
        _ -> do
            _ <- matchWordCI "DATABASE"
            ifExists <- parseIfExists
            name <- parseName
            pure (DetachDatabase name ifExists)

-- ---------------------------------------------------------------------------
-- PREPARE / EXECUTE / DEALLOCATE / TRUNCATE / PIVOT
-- ---------------------------------------------------------------------------

-- | Parse a prepared statement using the dialect-specific source form.
parsePrepare :: P (Located PrepareStmt)
parsePrepare = withLocated do
    tok <- expectWordCI "PREPARE"
    style <- asksGrammar (utilPrepareStyle . gramUtility)
    case style of
        PrepareNone -> unexpectedUnsupported tok "PREPARE is not supported by this dialect"
        PrepareFromExprAny -> parsePrepareFrom False
        PrepareFromStringOrUserVar -> parsePrepareFrom True
        PrepareAsStatement -> do
            name <- parseName
            params <- parseOptParenList parseTypeName
            unless (null params) $
                void
                    (requireSupport (utilPrepareTypedParams . gramUtility) (locSpan tok) "typed PREPARE parameter list")
            PrepareStmt name params . PrepareStatement <$> (expectWordCI "AS" *> parseStatementHook)
    where
        parsePrepareFrom requireLitOrVar = do
            name <- parseName
            _ <- expectWordCI "FROM"
            expr <- parseExpr
            when (requireLitOrVar && not (isMySQLPrepareSource (locValue expr))) $
                throwParse
                    ParseUnsupported
                    (locSpan expr)
                    "MySQL PREPARE ... FROM requires a string literal or user variable"
            pure (PrepareStmt name [] (PrepareExpression expr))
        isMySQLPrepareSource = \case
            ExprLiteral (Literal LitNumber _) -> False
            ExprLiteral _ -> True
            ExprCharsetString {} -> True
            ExprParam ParamUser _ -> True
            _ -> False

-- | Parse execution of a prepared statement with optional expression arguments.
parseExecute :: P (Located ExecuteStmt)
parseExecute = withLocated do
    tok <- expectWordCI "EXECUTE"
    _ <- requireSupport (utilPrepareExecuteDeallocate . gramUtility) (locSpan tok) "EXECUTE"
    ExecuteStmt <$> parseName <*> parseOptParenList parseExpr

-- | Parse @DEALLOCATE ALL@ or deallocation of one prepared name.
parseDeallocate :: P (Located DeallocateStmt)
parseDeallocate = withLocated do
    tok <- expectWordCI "DEALLOCATE"
    _ <- requireSupport (utilPrepareExecuteDeallocate . gramUtility) (locSpan tok) "DEALLOCATE"
    _ <- matchWordCI "PREPARE"
    evalContT do
        onWord "ALL" (pure (DeallocateStmt True Nothing))
        lift (DeallocateStmt False . Just <$> parseName)

-- | Parse @TRUNCATE@ targets and supported identity/cascade modifiers.
parseTruncate :: P (Located TruncateStmt)
parseTruncate = withLocated do
    tok <- expectWordCI "TRUNCATE"
    _ <- requireSupport (utilTruncate . gramUtility) (locSpan tok) "TRUNCATE"
    _ <- matchWordCI "TABLE"
    _ <- whenWordTok "IF" \ifTok -> do
        _ <- requireSupport (utilTruncateIfExists . gramUtility) (locSpan ifTok) "TRUNCATE ... IF EXISTS"
        expectWordCI "EXISTS"
    targets <- parseCommaSeparated (withLocated parseTruncateTarget)
    when (length targets > 1) $
        void (requireSupport (utilTruncateMulti . gramUtility) (locSpan tok) "multi-table TRUNCATE")
    parseOptionalOnCluster
    identity <- evalContT do
        onWordTok "RESTART" \idTok -> do
            _ <-
                requireSupport (utilTruncateIdentity . gramUtility) (locSpan idTok) "TRUNCATE ... RESTART IDENTITY"
            expectWordCI "IDENTITY" $> Just True
        onWordTok "CONTINUE" \idTok -> do
            _ <-
                requireSupport (utilTruncateIdentity . gramUtility) (locSpan idTok) "TRUNCATE ... CONTINUE IDENTITY"
            expectWordCI "IDENTITY" $> Just False
        pure Nothing
    behavior <- parseDropBehavior
    when (isJust behavior) $
        void
            (requireSupport (utilTruncateCascade . gramUtility) (locSpan tok) "TRUNCATE ... CASCADE/RESTRICT")
    void $
        whenWordTok "SYNC" \sTok ->
            requireSupport (utilTruncateSync . gramUtility) (locSpan sTok) "TRUNCATE ... SYNC"
    pure (TruncateStmt targets identity behavior)
    where
        parseTruncateTarget = do
            (tblName, isOnly) <-
                parseRelationExprIfSupported (utilTruncateOnly . gramUtility) (qryFromDescendantStar . gramQuery)
            pure (TruncateTarget isOnly tblName)

-- | Parse PostgreSQL @NOTIFY@ channel and optional payload.
parseNotify :: P (Located NotifyStmt)
parseNotify = withLocated do
    tok <- expectWordCI "NOTIFY"
    _ <- requireSupport (utilNotify . gramUtility) (locSpan tok) "NOTIFY"
    channel <- parseName
    payload <- whenTok TokComma parseExpr
    pure (NotifyStmt channel payload)

-- | Parse the MySQL/MariaDB/ClickHouse pairwise @RENAME TABLE@ form.
parseRenameTable :: P (Located [(Located Name, Located Name)])
parseRenameTable = withLocated do
    tok <- expectWordCI "RENAME"
    _ <- expectWordCI "TABLE"
    _ <- requireSupport (utilRenameTable . gramUtility) (locSpan tok) "RENAME TABLE"
    pairs <- parseCommaSeparated ((,) <$> parseName <*> (expectWordCI "TO" *> parseName))
    parseOptionalOnCluster
    pure pairs

-- | Parse ClickHouse/MySQL @OPTIMIZE TABLE@ modifiers.
parseOptimize :: P (Located OptimizeStmt)
parseOptimize = withLocated do
    tok <- expectWordCI "OPTIMIZE"
    style <- asksGrammar (utilOptimizeStyle . gramUtility)
    when (style == OptimizeUnsupported) $
        throwParse ParseUnsupported (locSpan tok) "OPTIMIZE TABLE is not supported"
    _ <- expectWordCI "TABLE"
    table <- parseName
    clusterStart <- currentSpan
    cluster <- parseOptionalOnClusterName
    part <-
        whenWord "PARTITION" $
            if style == OptimizeClickHouse
                then parseClickHousePartition
                else withLocated (PartitionValue <$> parseExpr)
    finalFlag <- isJust <$> matchWordCI "FINAL"
    dedup <- whenWord "DEDUPLICATE" do
        fromMaybe OptimizeDeduplicateAll <$> whenWordTok "BY" \byTok -> do
            when (style /= OptimizeClickHouse) $
                throwParse
                    ParseUnsupported
                    (locSpan byTok)
                    "OPTIMIZE ... DEDUPLICATE BY is only supported for ClickHouse"
            traverse_
                ( \_ ->
                    throwParse
                        ParseUnsupported
                        clusterStart
                        "OPTIMIZE ... DEDUPLICATE BY with ON CLUSTER is not modeled"
                )
                cluster
            OptimizeDeduplicateBy
                <$> (parseOptimizeList parseOptimizeSelector >>= locatedSpanning (locSpan byTok))
    pure (OptimizeStmt table cluster part finalFlag (fromMaybe OptimizeNoDeduplication dedup))

-- OPTIMIZE chooses stored columns. Unlike SELECT's wildcard modifiers it
-- cannot transform their values, and a quoted or bare column named COLUMNS
-- is still a name unless the unquoted keyword starts the selector syntax.
parseOptimizeSelector :: P (Located OptimizeSelector)
parseOptimizeSelector = withLocated do
    peekToken >>= \case
        Just TokStar -> do
            _ <- advanceTok
            like <- matchAnyWordCI ["LIKE", "ILIKE"]
            traverse_
                (\(tok, _) -> throwParse ParseUnsupported (locSpan tok) "DEDUPLICATE BY * LIKE/ILIKE is not modeled")
                like
            expand OptimizeStar
        _ -> do
            columns <-
                (&&) <$> wordIsCurrent "COLUMNS" <*> ((== Just TokLParen) . fmap locValue <$> peekTokAt 1)
            if columns
                then do
                    _ <- expectWordCI "COLUMNS"
                    selection <- inParens (parseOptimizeColumnSet parseName)
                    expand (OptimizeColumns selection)
                else OptimizeColumn <$> parseNamePart
    where
        expand source =
            OptimizeExpandedColumns source <$> manyWhile (wordIsCurrent "EXCEPT") parseExclusion
        parseExclusion = do
            tok <- expectWordCI "EXCEPT"
            strict <- isJust <$> matchWordCI "STRICT"
            excluded <- singleColumnSet
            locatedSpanning (locSpan tok) (OptimizeExclusion strict excluded)

        singleColumnSet =
            peekToken >>= \case
                Just TokLParen -> inParens (parseOptimizeColumnSet singleColumn)
                _ ->
                    parseOptimizeRegex >>= \case
                        Just regex -> pure (OptimizeColumnRegex regex)
                        Nothing -> OptimizeColumnNames . (:| []) <$> singleColumn

        singleColumn = withLocated (Name . pure <$> parseNamePart)

parseOptimizeColumnSet :: P (Located Name) -> P OptimizeColumnSet
parseOptimizeColumnSet parseColumn =
    parseOptimizeRegex >>= \case
        Just regex -> pure (OptimizeColumnRegex regex)
        Nothing -> OptimizeColumnNames <$> parseOptimizeList parseColumn

parseOptimizeRegex :: P (Maybe (Located Literal))
parseOptimizeRegex =
    peekTok >>= \case
        Just (L sp (TokLiteral kind raw))
            | kind == LitString || kind == LitDollarString ->
                advanceTok $> Just (L sp (Literal kind raw))
            | kind == LitHexString || kind == LitBitString ->
                throwParse ParseUnsupported sp "prefixed byte strings as DEDUPLICATE BY patterns are not modeled"
        _ -> pure Nothing

parseOptimizeList :: P a -> P (NonEmpty a)
parseOptimizeList item = (:|) <$> item <*> manyPrefix (matchTok TokComma) item

-- | Parse a dialect-specific @SHOW@ subject, target, and filters.
parseShow :: P (Located ShowStmt)
parseShow = withLocated do
    tok <- expectWordCI "SHOW"
    _ <- requireSupport (utilShow . gramUtility) (locSpan tok) "SHOW"
    diagnostics <- allowSupport (utilShowDiagnostics . gramUtility)
    currentHeadWord >>= \case
        Just w | diagnostics && asciiEqCI "COUNT" w -> do
            _ <- advanceTok
            _ <- inParens (expectTok TokStar)
            message <- currentHeadWord
            unless (maybe False isMessage message) $
                unexpectedHere "expected WARNINGS or ERRORS after SHOW COUNT(*)"
            diagnostic . ShowMessageCount <$> parseNamePart
        Just w | diagnostics && isMessage w -> do
            noun <- parseNamePart
            limit <- whenWord "LIMIT" parseLimitClause
            pure (diagnostic (ShowMessages noun limit))
        _ -> do
            isCreate <- wordIsCurrent "CREATE"
            (subject, target) <-
                if isCreate
                    then do
                        kw <- parseNamePart
                        obj <- parseNamePart
                        target <- Just <$> parseName
                        pure ([kw, obj], target)
                    else do
                        subj <- manyWhile isSubjectWord parseNamePart
                        when (null subj) (unexpectedHere "expected subject after SHOW")
                        target <- evalContT do
                            onWords ["FROM", "IN"] \_ _ -> Just <$> parseName
                            pure Nothing
                        pure (subj, target)
            likeExpr <- whenWord "LIKE" parseExpr
            whereExpr <- whenWord "WHERE" parseExpr
            pure (ShowStmt (ShowWords subject) target likeExpr whereExpr)
    where
        isMessage = wordIn ["WARNINGS", "ERRORS"]
        diagnostic subject = ShowStmt subject Nothing Nothing Nothing
        isSubjectWord =
            maybe False (not . wordIn ["FROM", "IN", "LIKE", "WHERE"]) <$> currentHeadWord

-- | Parse PostgreSQL / DuckDB @COMMENT ON <object> ... IS 'text' | NULL@.
parseComment :: P (Located CommentStmt)
parseComment = withLocated do
    tok <- expectWordCI "COMMENT"
    _ <- requireSupport (utilCommentOn . gramUtility) (locSpan tok) "COMMENT ON"
    _ <- expectWordCI "ON"
    kind <- parseCommentTargetKind
    (mTarget, mOnTable) <- case kind of
        CommentOther -> skipUntilIs $> (Nothing, Nothing)
        CommentTrigger -> parseOnTableTarget
        CommentPolicy -> parseOnTableTarget
        CommentRule -> parseOnTableTarget
        CommentConstraint -> do
            tgt <- Just <$> parseName
            _ <- expectWordCI "ON"
            isDomain <- isJust <$> matchWordCI "DOMAIN"
            tbl <- parseName
            pure (tgt, if isDomain then Nothing else Just tbl)
        CommentFunction -> parseRoutineCommentTarget
        CommentProcedure -> parseRoutineCommentTarget
        CommentMacro -> do
            _ <- matchWordCI "TABLE"
            tgt <- Just <$> parseName
            pure (tgt, Nothing)
        _ -> do
            tgt <- Just <$> parseName
            pure (tgt, Nothing)
    _ <- expectWordCI "IS"
    txt <- evalContT do
        onWord "NULL" (pure Nothing)
        lift $
            peekTok >>= \case
                Just (L litSp (TokLiteral litKind raw))
                    | litKind /= LitNumber -> advanceTok $> Just (L litSp (Literal litKind raw))
                _ -> unexpectedHere "expected string literal or NULL after COMMENT ON ... IS"
    pure (CommentStmt kind mTarget mOnTable txt)
    where
        parseCommentTargetKind = evalContT do
            onWord "TABLE" (pure CommentTable)
            onWord "COLUMN" (pure CommentColumn)
            onWord "VIEW" (pure CommentView)
            onWord "MATERIALIZED" (expectWordCI "VIEW" $> CommentMaterializedView)
            onWord "INDEX" (pure CommentIndex)
            onWord "SEQUENCE" (pure CommentSequence)
            onWord "SCHEMA" (pure CommentSchema)
            onWord "DATABASE" (pure CommentDatabase)
            onWord "TYPE" (pure CommentType)
            onWord "DOMAIN" (pure CommentDomain)
            onWord "STATISTICS" (pure CommentStatistics)
            onWord "TRIGGER" (pure CommentTrigger)
            onWord "POLICY" (pure CommentPolicy)
            onWord "RULE" (pure CommentRule)
            onWord "CONSTRAINT" (pure CommentConstraint)
            onWord "FUNCTION" (pure CommentFunction)
            onWord "PROCEDURE" (pure CommentProcedure)
            onWord "MACRO" (pure CommentMacro)
            lift (advanceTok $> CommentOther)

        parseOnTableTarget = do
            tgt <- Just <$> parseName
            _ <- expectWordCI "ON"
            tbl <- Just <$> parseName
            pure (tgt, tbl)

        parseRoutineCommentTarget = do
            tgt <- Just <$> parseName
            void (whenTok TokLParen (consumeBalanced 1))
            pure (tgt, Nothing)

        skipUntilIs = go (0 :: Int)
            where
                go !depth =
                    peekTok >>= \case
                        Nothing -> unexpectedHere "expected IS in COMMENT ON"
                        Just (L _ (TokWord wt))
                            | depth == 0
                            , Just uw <- unquotedWord wt
                            , asciiEqCI "IS" (wordRaw uw) ->
                                pure ()
                        Just (L _ TokLParen) -> advanceTok *> go (depth + 1)
                        Just (L _ TokRParen) -> advanceTok *> go (max 0 (depth - 1))
                        Just _ -> advanceTok *> go depth

        consumeBalanced :: Int -> P ()
        consumeBalanced !depth
            | depth <= 0 = pure ()
            | otherwise =
                peekTok >>= \case
                    Nothing -> unexpectedHere "unclosed '(' in COMMENT ON"
                    Just (L _ TokLParen) -> advanceTok *> consumeBalanced (depth + 1)
                    Just (L _ TokRParen) -> advanceTok *> consumeBalanced (depth - 1)
                    Just _ -> advanceTok *> consumeBalanced depth

-- | Parse PostgreSQL @DO [LANGUAGE lang] code@ or MySQL/MariaDB @DO expr [, ...]@.
parseDo :: P (Located DoStmt)
parseDo = withLocated do
    tok <- expectWordCI "DO"
    style <- asksGrammar (utilDo . gramUtility)
    case style of
        DoNone -> unexpectedUnsupported tok "DO is not supported by this dialect"
        DoPgBlock -> do
            hasLang1 <- isJust <$> whenWord "LANGUAGE" parseNamePart
            body <-
                peekTok >>= \case
                    Just (L litSp (TokLiteral kind _))
                        | kind /= LitNumber -> advanceTok $> OpaqueBody litSp OpaqueDoBody
                    _ -> unexpectedHere "expected string or dollar-quoted literal in DO"
            unless hasLang1 $
                void (whenWord "LANGUAGE" parseNamePart)
            pure (DoBlock body)
        DoExprList -> DoExprs <$> parseCommaSeparated parseExpr

-- | Parse @CALL name ([args])@ or MySQL/MariaDB parenless @CALL name@.
parseCall :: P (Located CallStmt)
parseCall = withLocated do
    tok <- expectWordCI "CALL"
    style <- asksGrammar (utilCall . gramUtility)
    case style of
        CallNone -> unexpectedUnsupported tok "CALL is not supported by this dialect"
        CallRequireParens -> do
            target <- parseName
            args <- expectTok TokLParen *> parseOptionalCommaList parseFunctionArg <* expectTok TokRParen
            pure (CallStmt target args)
        CallOptionalParens -> do
            target <- parseName
            args <- parseOptParenList parseFunctionArg
            pure (CallStmt target args)

-- | Parse PostgreSQL or SQLite @REINDEX@.
parseReindex :: P (Located ReindexStmt)
parseReindex = withLocated do
    tok <- expectWordCI "REINDEX"
    style <- asksGrammar (utilReindex . gramUtility)
    case style of
        ReindexNone -> unexpectedUnsupported tok "REINDEX is not supported by this dialect"
        ReindexSqlite -> do
            mTarget <-
                peekTok >>= \case
                    Just (L _ (TokWord _)) -> Just <$> parseName
                    _ -> pure Nothing
            pure (ReindexStmt ReindexUnspecified False mTarget)
        ReindexPg -> do
            optConc <- join <$> whenTok TokLParen (consumeOptions 1 True Nothing)
            kind <- evalContT do
                onWord "INDEX" (pure ReindexIndex)
                onWord "TABLE" (pure ReindexTable)
                onWord "SCHEMA" (pure ReindexSchema)
                onWord "DATABASE" (pure ReindexDatabase)
                onWord "SYSTEM" (pure ReindexSystem)
                lift (unexpectedHere "expected INDEX, TABLE, SCHEMA, DATABASE, or SYSTEM after REINDEX")
            inlineConc <- isJust <$> matchWordCI "CONCURRENTLY"
            target <- Just <$> parseName
            pure (ReindexStmt kind (fromMaybe inlineConc optConc) target)
    where
        consumeOptions :: Int -> Bool -> Maybe Bool -> P (Maybe Bool)
        consumeOptions !depth !expectOptName !conc
            | depth <= 0 = pure conc
            | otherwise =
                peekTok >>= \case
                    Nothing -> unexpectedHere "unclosed '(' in REINDEX options"
                    Just (L _ TokLParen) -> advanceTok *> consumeOptions (depth + 1) False conc
                    Just (L _ TokRParen) -> advanceTok *> consumeOptions (depth - 1) False conc
                    Just (L _ TokComma) -> advanceTok *> consumeOptions depth (depth == 1) conc
                    Just (L _ (TokWord w))
                        | depth == 1
                        , expectOptName
                        , isNothing (wordQuote w)
                        , asciiEqCI "CONCURRENTLY" (wordRaw w) -> do
                            _ <- advanceTok
                            val <- parseReindexBoolArg
                            consumeOptions depth False (Just val)
                    Just _ -> advanceTok *> consumeOptions depth False conc

        parseReindexBoolArg :: P Bool
        parseReindexBoolArg =
            peekTok >>= \case
                Just (L _ TokComma) -> pure True
                Just (L _ TokRParen) -> pure True
                Just (L _ (TokWord w)) ->
                    advanceTok $> not (isPgBoolFalse (unquoteOptLiteral (wordRaw w)))
                Just (L _ (TokLiteral LitNumber n)) ->
                    advanceTok $> not (BS.all (== 48) n)
                Just (L _ (TokLiteral LitString s)) ->
                    advanceTok $> not (isPgBoolFalse (unquoteOptLiteral s))
                _ -> pure True

-- | Match PostgreSQL @defGetBoolean@ false spellings (case-insensitive, whitespace-trimmed).
isPgBoolFalse :: ByteString -> Bool
isPgBoolFalse raw =
    let isAsciiSpace b = b `elem` [32, 9, 10, 11, 12, 13]
        s = BS.dropWhileEnd isAsciiSpace (BS.dropWhile isAsciiSpace raw)
     in asciiEqCI "FALSE" s
            || asciiEqCI "FALS" s
            || asciiEqCI "FAL" s
            || asciiEqCI "FA" s
            || asciiEqCI "OFF" s
            || asciiEqCI "OF" s
            || asciiEqCI "NO" s
            || asciiEqCI "F" s
            || asciiEqCI "N" s
            || (not (BS.null s) && BS.all (== 48) s)

-- | Strip one matching pair of single or double quotes from a literal token.
unquoteOptLiteral :: ByteString -> ByteString
unquoteOptLiteral raw =
    case (BS.uncons raw, BS.unsnoc raw) of
        (Just (firstB, _), Just (_, lastB))
            | BS.length raw >= 2
            , (firstB == 39 && lastB == 39) || (firstB == 34 && lastB == 34) ->
                BS.take (BS.length raw - 2) (BS.drop 1 raw)
        _ -> raw

-- | Parse DuckDB @[FORCE] INSTALL name [FROM repo]@ or @LOAD name@.
parseInstallLoad :: Bool -> Bool -> P (Located InstallStmt)
parseInstallLoad isForce isLoad = withLocated do
    tok <-
        if isLoad
            then expectWordCI "LOAD"
            else
                if isForce
                    then expectWordCI "FORCE" *> expectWordCI "INSTALL"
                    else expectWordCI "INSTALL"
    _ <-
        requireSupport
            (utilInstallLoad . gramUtility)
            (locSpan tok)
            (if isLoad then "LOAD" else "INSTALL")
    extName <- parseNameOrLit
    mFrom <- if isLoad then pure Nothing else whenWord "FROM" parseNameOrLit
    pure (InstallStmt isLoad isForce extName mFrom)
    where
        parseNameOrLit =
            peekTok >>= \case
                Just (L sp (TokWord wt)) -> advanceTok $> L sp (wordRaw wt)
                Just (L sp (TokLiteral kind raw)) | kind /= LitNumber -> advanceTok $> L sp raw
                _ -> unexpectedHere "expected extension name or string"

-- | Parse @DESCRIBE@ / @DESC@ / DuckDB @SUMMARIZE@.
parseDescribe :: Bool -> P (Located DescribeStmt)
parseDescribe isSummarize = withLocated do
    _ <-
        if isSummarize
            then do
                t <- expectWordCI "SUMMARIZE"
                _ <- requireSupport (utilSummarize . gramUtility) (locSpan t) "SUMMARIZE"
                pure t
            else do
                (t, _) <-
                    matchAnyWordCI ["DESCRIBE", "DESC"]
                        >>= maybe (unexpectedHere "expected DESCRIBE or DESC") pure
                _ <- requireSupport (utilDescribe . gramUtility) (locSpan t) "DESCRIBE"
                pure t
    mt <- peekTok
    case mt of
        Nothing
            | isSummarize -> unexpectedHere "SUMMARIZE requires a table or query"
            | otherwise -> pure (DescribeStmt False Nothing)
        Just _ -> do
            _ <- matchWordCI "TABLE"
            isQuery <- queryStartsAt 0
            target <-
                if isQuery
                    then DescribeQuery <$> parseQuery
                    else do
                        name <- parseName
                        nextTok <- peekToken
                        if nextTok == Just TokLParen
                            then DescribeTableFunction <$> parseFunctionCallTail name
                            else do
                                doStyle <- asksGrammar (utilDo . gramUtility)
                                when (not isSummarize && doStyle == DoExprList) $
                                    void $
                                        peekTok >>= \case
                                            Just (L _ (TokWord _)) -> Just <$> advanceTok
                                            Just (L _ (TokLiteral LitString _)) -> Just <$> advanceTok
                                            _ -> pure Nothing
                                pure (DescribeRelation name)
            case target of
                DescribeQuery _ -> pure ()
                _ -> do
                    _ <- whenWordTok "SETTINGS" \sTok -> do
                        _ <- requireSupport (qrySettings . gramQuery) (locSpan sTok) "DESCRIBE ... SETTINGS"
                        parseCommaSeparated parseSettingItem
                    void $ whenWordTok "FORMAT" \fTok -> do
                        _ <- requireSupport (qryFormat . gramQuery) (locSpan fTok) "DESCRIBE ... FORMAT"
                        parseNamePart
            pure (DescribeStmt isSummarize (Just target))

-- | Parse ClickHouse @SYSTEM ...@ administrative command.
parseSystem :: P (Located OpaqueBody)
parseSystem = withLocated do
    tok <- expectWordCI "SYSTEM"
    _ <- requireSupport (utilSystemStmt . gramUtility) (locSpan tok) "SYSTEM"
    body <- parseOpaqueToEnd OpaqueSystemStmt
    when (spanIsEmpty (opaqueBodySpan body)) (unexpectedHere "expected subcommand after SYSTEM")
    pure body

-- | Parse ClickHouse @EXCHANGE TABLES|DICTIONARIES a AND b [ON CLUSTER c]@.
parseExchange :: P (Located ExchangeStmt)
parseExchange = withLocated do
    tok <- expectWordCI "EXCHANGE"
    _ <- requireSupport (utilExchange . gramUtility) (locSpan tok) "EXCHANGE"
    isDict <- evalContT do
        onWord "TABLES" (pure False)
        onWord "DICTIONARIES" (pure True)
        lift (unexpectedHere "expected TABLES or DICTIONARIES after EXCHANGE")
    firstName <- parseName
    _ <- expectWordCI "AND"
    secondName <- parseName
    parseOptionalOnCluster
    pure (ExchangeStmt isDict firstName secondName)

-- | Parse ClickHouse @EXISTS [TEMPORARY] TABLE|VIEW|DICTIONARY|DATABASE name@.
parseExistsObj :: P (Located ExistsObjStmt)
parseExistsObj = withLocated do
    tok <- expectWordCI "EXISTS"
    _ <- requireSupport (utilExistsObj . gramUtility) (locSpan tok) "EXISTS statement"
    isTemp <- isJust <$> matchWordCI "TEMPORARY"
    (kindTok, kindRaw) <-
        matchAnyWordCI ["TABLE", "VIEW", "DICTIONARY", "DATABASE"]
            >>= maybe (unexpectedHere "expected TABLE, VIEW, DICTIONARY, or DATABASE after EXISTS") pure
    ExistsObjStmt isTemp (L (locSpan kindTok) (asciiUpperBS kindRaw)) <$> parseName

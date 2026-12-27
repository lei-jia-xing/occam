{- | Session, privilege, lock, and transaction statement parsers.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L1606,#L1898,#L11096,#L12454): https://www.postgresql.org/docs/18/sql-set.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L2403,#L15780): https://dev.mysql.com/doc/refman/8.4/en/set-variable.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L16607): https://mariadb.com/kb/en/set/
- SQLite 3.53 (version-3.53.3, src/parse.y#L181): https://www.sqlite.org/lang_transaction.html
- DuckDB 1.5 (v1.5.5, src/parser/parser.cpp#L221): https://duckdb.org/docs/1.5/sql/statements/set
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/ParserSystemQuery.cpp#L268): https://clickhouse.com/docs/sql-reference/statements/misc
-}
module Occam.Frontend.Parser.Stmt.Session (
    parsePragma,
    parseSet,
    parseReset,
    parseLockTables,
    parseUnlockTables,
    parseGrant,
    parseTransaction,
) where

import Control.Monad (guard, join, unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.HashSet qualified as HashSet
import Data.Maybe (isJust, isNothing, maybeToList)
import Data.Set qualified as Set
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Statement
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.DDL (parseDropBehavior)
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Span (ByteSpan, Located (..), mergeSpan)
import Occam.Parser.Grammar (
    GrammarProfile (..),
    QueryGrammar (..),
    SessionGrammar (..),
    SetValueRule (..),
    TransactionGrammar (..),
    TxBeginStyle (..),
    TxCompletionStyle (..),
    TxModeStyle (..),
    isSupported,
 )

-- | Parse a dialect-supported @PRAGMA@ assignment with its raw or expression value.
parsePragma :: P (Located PragmaStmt)
parsePragma = withLocated do
    tok <- expectWordCI "PRAGMA"
    _ <- requireSupport (sessPragma . gramSession) (locSpan tok) "PRAGMA"
    name <- parseName
    value <- evalContT do
        onTok TokEq (Just <$> parsePragmaValueAfterEq)
        onTok TokLParen (Just <$> (parsePragmaParenthesized <* expectTok TokRParen))
        pure Nothing
    pure (PragmaStmt name value)

parsePragmaValueAfterEq :: P PragmaValue
parsePragmaValueAfterEq = do
    sess <- asksGrammar gramSession
    if sessPragmaAllowSqliteBareWords sess
        then
            currentWord >>= \case
                Just (tok, raw) -> advanceTok $> PragmaBare (L (locSpan tok) raw)
                Nothing -> do
                    expr <- parseExpr
                    unless (sessPragmaAllowBind sess || not (containsBindParam (locValue expr))) $
                        throwParse ParseUnsupported (locSpan expr) "bind parameters are not allowed in PRAGMA"
                    unless (isValidSqlitePragmaExpr False (locValue expr)) $
                        throwParse
                            ParseUnsupported
                            (locSpan expr)
                            "SQLite PRAGMA requires a literal, signed number, or bare word"
                    pure (PragmaValueExpr expr)
        else do
            when (sessPragmaRejectDuckBareOnDeleteTruncate sess) $
                currentWord >>= traverse_ \(tok, raw) ->
                    when (wordIn ["ON", "DELETE", "TRUNCATE"] raw) $
                        unexpectedUnsupported tok "SQLite bare PRAGMA keyword value is not supported in DuckDB"
            expr <- parseExpr
            unless (sessPragmaAllowBind sess || not (containsBindParam (locValue expr))) $
                throwParse ParseUnsupported (locSpan expr) "bind parameters are not allowed in PRAGMA"
            pure (PragmaValueExpr expr)

parsePragmaParenthesized :: P PragmaValue
parsePragmaParenthesized = do
    sess <- asksGrammar gramSession
    if sessPragmaAllowSqliteBareWords sess
        then
            currentWord >>= \case
                Just (tok, raw) | isBarePragmaValue raw -> advanceTok $> PragmaBare (L (locSpan tok) raw)
                _ -> do
                    expr <- parseExpr
                    unless (sessPragmaAllowBind sess || not (containsBindParam (locValue expr))) $
                        throwParse ParseUnsupported (locSpan expr) "bind parameters are not allowed in PRAGMA"
                    unless (isValidSqlitePragmaExpr True (locValue expr)) $
                        throwParse
                            ParseUnsupported
                            (locSpan expr)
                            "SQLite PRAGMA(...) argument must be a literal, signed number, or table name"
                    pure (PragmaValueExpr expr)
        else do
            expr <- parseExpr
            unless (sessPragmaAllowBind sess || not (containsBindParam (locValue expr))) $
                throwParse ParseUnsupported (locSpan expr) "bind parameters are not allowed in PRAGMA"
            pure (PragmaValueExpr expr)

containsBindParam :: Expr -> Bool
containsBindParam = \case
    ExprParam _ _ -> True
    ExprUnary _ (L _ e) -> containsBindParam e
    ExprParen (L _ e) -> containsBindParam e
    _ -> False

isValidSqlitePragmaExpr :: Bool -> Expr -> Bool
isValidSqlitePragmaExpr allowName = \case
    ExprLiteral _ -> True
    ExprUnary op (L _ (ExprLiteral (Literal LitNumber _))) -> op `elem` [UnaryPositive, UnaryNegate]
    ExprColumn (L _ (Name [_])) -> allowName
    _ -> False

isBarePragmaValue :: ByteString -> Bool
isBarePragmaValue = wordIn ["ON", "OFF", "YES", "NO", "TRUE", "FALSE", "MEMORY", "WAL", "DELETE", "TRUNCATE"]

-- | Parse SET scope, targets, values, or transaction modes.
parseSet :: P (Located SetStmt)
parseSet = withLocated do
    tok <- expectWordCI "SET"
    _ <- requireSupport (sessSet . gramSession) (locSpan tok) "SET"
    allowedScopes <- asksGrammar (sessSetScopes . gramSession)
    isSessionAuth <- (&&) <$> wordIsCurrent "SESSION" <*> wordIsAt 1 "AUTHORIZATION"
    let matchScoped w s =
            when (Set.member w allowedScopes) $ onWord w (pure s)
    scope <-
        if isSessionAuth
            then pure SetScopeNone
            else evalContT do
                matchScoped "SESSION" SetScopeSession
                matchScoped "LOCAL" SetScopeLocal
                matchScoped "GLOBAL" SetScopeGlobal
                pure SetScopeNone
    transactionModes <- evalContT do
        onWordTok "TRANSACTION" \txTok -> do
            when (scope == SetScopeGlobal) $
                void
                    (requireSupport (sessSetGlobalTransaction . gramSession) (locSpan txTok) "SET GLOBAL TRANSACTION")
            _ <- requireSupport (sessSetTransaction . gramSession) (locSpan txTok) "SET TRANSACTION"
            Just <$> parseSetTransactionModes []
        onWordTok "CHARACTERISTICS" \charTok -> do
            unless (scope == SetScopeSession) $
                throwParse ParseUnexpectedToken (locSpan charTok) "CHARACTERISTICS requires SET SESSION"
            _ <-
                requireSupport
                    (sessSetSessionCharacteristics . gramSession)
                    (locSpan charTok)
                    "SET SESSION CHARACTERISTICS"
            _ <- expectWordsCI ["AS", "TRANSACTION"]
            Just <$> parseSetTransactionModes []
        pure Nothing
    case transactionModes of
        Just modes -> do
            when (null modes) (unexpectedHere "expected a transaction mode after SET TRANSACTION")
            pure (SetStmt scope [] modes Nothing)
        Nothing -> do
            constraintsAhead <- do
                isConstraints <- wordIsCurrent "CONSTRAINTS"
                isAssign <- (||) <$> wordIsAt 1 "TO" <*> ((== Just TokEq) . fmap locValue <$> peekTokAt 1)
                pure (isConstraints && not isAssign)
            if constraintsAhead
                then do
                    cTok <- expectWordCI "CONSTRAINTS"
                    when (scope /= SetScopeNone) $
                        throwParse ParseUnexpectedToken (locSpan cTok) "SET CONSTRAINTS cannot take a scope prefix"
                    _ <- requireSupport (sessSetConstraints . gramSession) (locSpan cTok) "SET CONSTRAINTS"
                    sc <- withLocated do
                        target <- evalContT do
                            onWord "ALL" (pure SetConstraintsAll)
                            lift (SetConstraintsNames <$> parseCommaSeparated parseName)
                        mode <- evalContT do
                            onWord "DEFERRED" (pure SetConstraintsDeferred)
                            onWord "IMMEDIATE" (pure SetConstraintsImmediate)
                            lift (unexpectedHere "expected DEFERRED or IMMEDIATE in SET CONSTRAINTS")
                        pure (SetConstraintsStmt target mode)
                    pure (SetStmt SetScopeNone [] [] (Just sc))
                else do
                    variable <- variableStatementAhead
                    genericTo <- wordIsAt 1 "TO"
                    items <-
                        if variable && not genericTo
                            then do
                                when (scope /= SetScopeNone) (unexpectedHere "SET VARIABLE cannot take a scope prefix")
                                item <- withLocated do
                                    varName <- parseDuckVariableTarget
                                    isTo <- evalContT do
                                        onTok TokEq (pure False)
                                        onWord "TO" (pure True)
                                        lift (unexpectedHere "expected '=' or TO in SET VARIABLE")
                                    value <- parseSetValue
                                    pure (SetItem varName [value] isTo)
                                pure [item]
                            else parseSetItems (scope /= SetScopeNone)
                    pure (SetStmt scope items [] Nothing)

-- Upstream: https://duckdb.org/docs/stable/sql/statements/set_variable
-- Bare VARIABLE remains an ordinary setting target without a following name.
variableStatementAhead :: P Bool
variableStatementAhead = do
    allowed <- asksGrammar (isSupported . sessVariableStatements . gramSession)
    keyword <- wordIsCurrent "VARIABLE"
    next <- peekTokAt 1
    pure $
        allowed && keyword && case next of
            Just (L _ TokWord {}) -> True
            _ -> False

parseDuckVariableTarget :: P SetTarget
parseDuckVariableTarget = do
    _ <- expectWordCI "VARIABLE"
    reserved <- asksGrammar (qryPrefixAliasReserved . gramQuery)
    unquoted <- currentHeadWord
    case (reserved, unquoted) of
        (Just words', Just raw)
            | Set.member (asciiUpperBS raw) words' ->
                unexpectedHere "expected a variable name"
        _ -> SetTargetDuckVariable <$> parseNamePart

parseSetTransactionModes :: [Located ByteString] -> P [Located ByteString]
parseSetTransactionModes acc = do
    mt <- peekTok
    case mt of
        Nothing -> pure (reverse acc)
        Just (L _ TokComma) -> advanceTok *> parseSetTransactionModes acc
        Just _ -> do
            mode <- withLocated parseSetTransactionMode
            parseSetTransactionModes (mode : acc)

parseSetTransactionMode :: P ByteString
parseSetTransactionMode = do
    (_, raw) <- currentWord >>= maybe (unexpectedHere "expected a transaction mode") pure
    parseMode raw
    where
        parseMode raw
            | asciiEqCI "ISOLATION" raw = isolationLevel
            | asciiEqCI "READ" raw = readWriteMode
            | asciiEqCI "DEFERRABLE" raw = advanceTok $> "DEFERRABLE"
            | asciiEqCI "NOT" raw = do
                _ <- advanceTok
                _ <- expectWordCI "DEFERRABLE"
                pure "NOT DEFERRABLE"
            | asciiEqCI "SNAPSHOT" raw = snapshotMode
            | otherwise = unexpectedHere "expected a SET TRANSACTION mode"

        isolationLevel = do
            _ <- advanceTok
            _ <- expectWordCI "LEVEL"
            nextTransactionWord >>= isolationName

        isolationName "SERIALIZABLE" = pure "ISOLATION LEVEL SERIALIZABLE"
        isolationName "REPEATABLE" = do
            _ <- expectWordCI "READ"
            pure "ISOLATION LEVEL REPEATABLE READ"
        isolationName "READ" = nextTransactionWord >>= isolationReadLevel
        isolationName _ =
            unexpectedHere
                "expected SERIALIZABLE, REPEATABLE READ, READ COMMITTED, or READ UNCOMMITTED"

        isolationReadLevel committed
            | committed `elem` ["COMMITTED", "UNCOMMITTED"] = pure ("ISOLATION LEVEL READ " <> committed)
            | otherwise = unexpectedHere "expected COMMITTED or UNCOMMITTED"

        readWriteMode = do
            _ <- advanceTok
            mode <- nextTransactionWord
            readWriteTarget mode

        readWriteTarget mode
            | mode `elem` ["WRITE", "ONLY"] = pure ("READ " <> mode)
            | otherwise = unexpectedHere "expected WRITE or ONLY"

        snapshotMode = do
            snapTok <- advanceTok
            _ <- requireSupport (sessSetTxSnapshot . gramSession) (locSpan snapTok) "SET TRANSACTION SNAPSHOT"
            litTok <- advanceTok
            case locValue litTok of
                TokLiteral kind litRaw
                    | kind /= LitNumber -> pure ("SNAPSHOT " <> litRaw)
                _ -> unexpectedHere "expected a snapshot string literal after SNAPSHOT"

nextTransactionWord :: P ByteString
nextTransactionWord =
    currentWord >>= \case
        Just (_, raw) -> advanceTok $> asciiUpperBS raw
        Nothing -> unexpectedHere "expected a transaction mode word"

parseSetItems :: Bool -> P [Located SetItem]
parseSetItems hasExplicitScope = (:) <$> parseSetItem hasExplicitScope <*> go
    where
        go =
            matchTok TokComma >>= \case
                Nothing -> pure []
                Just _ -> do
                    multiple <- asksGrammar (sessSetMultipleItems . gramSession)
                    if multiple
                        then (:) <$> parseSetItem False <*> go
                        else
                            peekTok >>= \case
                                Nothing -> pure []
                                Just tok -> unexpectedUnsupported tok "multiple SET targets are not supported by this dialect"

parseSetItem :: Bool -> P (Located SetItem)
parseSetItem hasExplicitScope = withLocated $ evalContT do
    onWordTok "NAMES" \tok -> do
        when hasExplicitScope $
            throwParse ParseUnexpectedToken (locSpan tok) "SET NAMES cannot take a GLOBAL/SESSION scope prefix"
        _ <- requireSupport (sessSetNames . gramSession) (locSpan tok) "SET NAMES"
        cs <- parseSetValue
        coll <- whenWord "COLLATE" parseSetValue
        pure (SetItem (SetTargetSpecial (L (locSpan tok) "NAMES")) (cs : maybeToList coll) False)
    onWords ["CHARACTER", "CHARSET"] \tok hit -> do
        when hasExplicitScope $
            throwParse
                ParseUnexpectedToken
                (locSpan tok)
                "SET CHARACTER SET cannot take a GLOBAL/SESSION scope prefix"
        _ <- requireSupport (sessSetCharset . gramSession) (locSpan tok) "SET CHARACTER SET"
        when (asciiEqCI "CHARACTER" hit) (void (expectWordCI "SET"))
        cs <- parseSetValue
        pure (SetItem (SetTargetSpecial (L (locSpan tok) "CHARSET")) [cs] False)
    onWordTok "ROLE" \tok -> do
        _ <- requireSupport (sessSetRole . gramSession) (locSpan tok) "SET ROLE"
        roleVal <- parseSetValue
        pure (SetItem (SetTargetSpecial (L (locSpan tok) "ROLE")) [roleVal] False)
    isSessionAuth <- lift ((&&) <$> wordIsCurrent "SESSION" <*> wordIsAt 1 "AUTHORIZATION")
    when isSessionAuth $
        onWordTok "SESSION" \sessTok -> do
            _ <- requireSupport (sessSetSessionAuth . gramSession) (locSpan sessTok) "SET SESSION AUTHORIZATION"
            authTok <- expectWordCI "AUTHORIZATION"
            val <- parseSetValue
            let targetSpan = mergeSpan (locSpan sessTok) (locSpan authTok)
            pure (SetItem (SetTargetSpecial (L targetSpan "SESSION AUTHORIZATION")) [val] False)
    lift do
        mt <- peekTok
        target <- case mt of
            Just (L sp (TokUserVar raw)) -> do
                when hasExplicitScope $
                    throwParse ParseUnexpectedToken sp "user variable cannot follow GLOBAL/SESSION/LOCAL"
                advanceTok $> SetTargetUserVar (L sp raw)
            Just (L sp (TokSysVar raw)) -> do
                when hasExplicitScope $
                    throwParse ParseUnexpectedToken sp "@@ system variable cannot follow GLOBAL/SESSION/LOCAL"
                advanceTok $> SetTargetSysVar (L sp raw)
            _ -> SetTargetName <$> parseName
        (values, toSyntax) <- evalContT do
            onTok TokEq (liftValues False)
            onWordTok "TO" \toTok -> do
                _ <- requireSupport (sessSetAllowTo . gramSession) (locSpan toTok) "SET ... TO"
                liftValues True
            lift (unexpectedHere "expected '=' or TO in SET")
        pure (SetItem target values toSyntax)
    where
        liftValues isTo = do
            first <- parseSetValue
            more <- parseSetValueList
            pure (first : more, isTo)

parseSetValue :: P (Located Expr)
parseSetValue = do
    sess <- asksGrammar gramSession
    mt <- peekTok
    case mt of
        Just (L sp (TokWord wt))
            | Just uw <- unquotedWord wt
            , Set.member (asciiUpperBS (wordRaw uw)) (sessSetBareKeywords sess) ->
                advanceTok $> L sp (ExprBareKeyword (L sp (wordRaw uw)))
        _ -> case sessSetValueRule sess of
            SetValueExpr -> parseExpr
            SetValueExprRejectBare rejected -> case mt of
                Just (L sp (TokWord wt))
                    | Just uw <- unquotedWord wt
                    , Set.member (asciiUpperBS (wordRaw uw)) rejected ->
                        throwParse ParseUnsupported sp "unexpected reserved keyword in SET"
                _ -> parseExpr
            SetValuePgVar -> parsePgSetVar mt
            SetValueLiteralOnly -> parseLiteralSettingValue "SET"
    where
        parsePgSetVar = \case
            Just (L sp (TokLiteral kind raw))
                | isPgVarLiteralKind kind ->
                    advanceTok $> L sp (ExprLiteral (Literal kind raw))
            Just (L _ TokPlus) -> parseSignedNumberLiteral "SET" UnaryPositive
            Just (L _ TokMinus) -> parseSignedNumberLiteral "SET" UnaryNegate
            Just (L sp (TokWord wt)) -> case unquotedWord wt of
                Nothing -> parseSingleIdentSetExpr
                Just uw -> parsePgSetWord sp (wordRaw uw)
            _ -> unexpectedHere "expected a SET value"

        parsePgSetWord sp raw
            | asciiEqCI "DEFAULT" raw = advanceTok $> L sp ExprDefault
            | asciiEqCI "TRUE" raw = advanceTok $> L sp (ExprBoolean True)
            | asciiEqCI "FALSE" raw = advanceTok $> L sp (ExprBoolean False)
            | HashSet.member (asciiUpperBS raw) pgReservedKeywords =
                throwParse ParseUnexpectedToken sp "reserved keyword is not valid as a SET value"
            | otherwise = parseSingleIdentSetExpr

        parseSingleIdentSetExpr = do
            part <- parseNamePart
            pure (L (locSpan part) (ExprColumn (L (locSpan part) (Name [part]))))

        isPgVarLiteralKind = \case
            LitNumber -> True
            LitString -> True
            LitEscapeString -> True
            LitUnicodeString -> True
            LitDollarString -> True
            LitNationalString -> True
            LitHexString -> False
            LitBitString -> False

parseSetValueList :: P [Located Expr]
parseSetValueList = do
    multiple <- asksGrammar (sessSetMultipleItems . gramSession)
    if multiple
        then pure []
        else do
            startsTarget <- commaStartsSetTarget
            if startsTarget then pure [] else manyPrefix (matchTok TokComma) parseSetValue

{- | True when the upcoming comma introduces a second SET target
(@, name =@ or @, name TO@) rather than another value for the current
target.
-}
commaStartsSetTarget :: P Bool
commaStartsSetTarget = do
    mt <- peekTok
    mName <- wordAt 1
    mAfter <- peekTokAt 2
    pure $ case (mt, mName, mAfter) of
        (Just (L _ TokComma), Just _, Just (L _ TokEq)) -> True
        (Just (L _ TokComma), Just _, Just (L _ (TokWord wt))) ->
            maybe False (asciiEqCI "TO" . wordRaw) (unquotedWord wt)
        _ -> False

-- | Parse supported RESET forms, including role/session targets where available.
parseReset :: P (Located ResetStmt)
parseReset = withLocated do
    tok <- expectWordCI "RESET"
    _ <- requireSupport (sessReset . gramSession) (locSpan tok) "RESET"
    evalContT do
        onWordTok "ALL" \allTok -> do
            _ <- requireSupport (sessResetAll . gramSession) (locSpan allTok) "RESET ALL"
            pure ResetAll
        onWordTok "ROLE" \roleTok -> do
            _ <- requireSupport (sessResetRole . gramSession) (locSpan roleTok) "RESET ROLE"
            pure ResetRole
        isSessionAuth <- lift ((&&) <$> wordIsCurrent "SESSION" <*> wordIsAt 1 "AUTHORIZATION")
        when isSessionAuth $
            onWordTok "SESSION" \sessTok -> do
                _ <-
                    requireSupport (sessResetSessionAuth . gramSession) (locSpan sessTok) "RESET SESSION AUTHORIZATION"
                expectWordCI "AUTHORIZATION" $> ResetSessionAuthorization
        lift do
            variable <- variableStatementAhead
            mt <- peekTok
            target <- case mt of
                _ | variable -> parseDuckVariableTarget
                Just (L sp (TokUserVar raw)) -> advanceTok $> SetTargetUserVar (L sp raw)
                Just (L sp (TokSysVar raw)) -> advanceTok $> SetTargetSysVar (L sp raw)
                _ -> SetTargetName <$> parseName
            pure (ResetTarget target)

-- | Parse MySQL/MariaDB table-lock declarations and their lock modes.
parseLockTables :: P (Located LockTablesStmt)
parseLockTables = withLocated do
    tok <- expectWordCI "LOCK"
    _ <- requireSupport (sessLockUnlockTables . gramSession) (locSpan tok) "LOCK TABLES"
    _ <-
        matchAnyWordCI ["TABLES", "TABLE"]
            >>= maybe (unexpectedHere "expected TABLES or TABLE after LOCK") pure
    LockTablesStmt <$> parseCommaSeparated parseLockTableItem

parseLockTableItem :: P (Located LockTableItem)
parseLockTableItem = withLocated do
    table <- parseName
    alias <- evalContT do
        onWord "AS" (Just <$> parseAlias False)
        lift do
            mw <- currentWord
            case mw of
                Just (_, w) | not (wordIn ["READ", "WRITE", "LOW_PRIORITY"] w) -> Just <$> parseAlias False
                _ -> pure Nothing
    lockType <- withLocated $ evalContT do
        onWord "READ" do
            local <- isJust <$> matchWordCI "LOCAL"
            pure (if local then "READ LOCAL" else "READ")
        onWord "LOW_PRIORITY" (expectWordCI "WRITE" $> "LOW_PRIORITY WRITE")
        lift (expectWordCI "WRITE" $> "WRITE")
    pure (LockTableItem table alias lockType)

-- | Parse MySQL/MariaDB @UNLOCK TABLES@.
parseUnlockTables :: P (Located Statement)
parseUnlockTables = withLocated do
    tok <- expectWordCI "UNLOCK"
    _ <- requireSupport (sessLockUnlockTables . gramSession) (locSpan tok) "UNLOCK TABLES"
    _ <-
        matchAnyWordCI ["TABLES", "TABLE"]
            >>= maybe (unexpectedHere "expected TABLES or TABLE after UNLOCK") pure
    pure StatementUnlockTables

-- | Parse @GRANT@ or @REVOKE@ according to the supplied selector.
parseGrant :: Bool -> P (Located GrantStmt)
parseGrant isRevoke = withLocated do
    tok <- expectWordCI (if isRevoke then "REVOKE" else "GRANT")
    _ <-
        requireSupport
            (sessGrantRevoke . gramSession)
            (locSpan tok)
            (if isRevoke then "REVOKE" else "GRANT")
    privileges <- parseCommaSeparated parseGrantPrivilege
    objectName <- whenWord "ON" do
        _ <- matchAnyWordCI ["TABLE", "FUNCTION", "PROCEDURE", "DATABASE", "SCHEMA", "SEQUENCE"]
        peekToken >>= \case
            Just TokStar -> do
                _ <- advanceTok
                _ <- whenTok TokDot (expectTok TokStar)
                pure Nothing
            _ -> do
                name <- parseName
                _ <- whenTok TokDot (expectTok TokStar)
                pure (Just name)
    _ <- expectWordCI (if isRevoke then "FROM" else "TO")
    grantees <- parseCommaSeparated parseGrantTarget
    _ <- whenWord "WITH" (expectWordsCI ["GRANT", "OPTION"])
    _ <- parseDropBehavior
    pure (GrantStmt isRevoke privileges (join objectName) grantees)
    where
        parseGrantPrivilege = withLocated do
            first <- parseNamePart
            rest <- manyWhile isPrivilegeContWord parseNamePart
            _ <- parseOptParenNonEmptyList parseNamePart
            let wordsBS = map (asciiUpperBS . namePartRaw . locValue) (first : rest)
            pure (BS.intercalate " " wordsBS)
        isPrivilegeContWord =
            maybe False (not . wordIn ["ON", "TO", "FROM"]) <$> currentHeadWord
        parseGrantTarget =
            peekTok >>= \case
                Just (L sp (TokLiteral kind raw))
                    | kind /= LitNumber -> do
                        _ <- advanceTok
                        hostPart <-
                            peekTok >>= \case
                                Just (L sp2 (TokUserVar hostRaw)) -> advanceTok $> Just (L sp2 (NamePart hostRaw False))
                                _ -> pure Nothing
                        let firstPart = L sp (NamePart raw True)
                            parts = firstPart : maybeToList hostPart
                            fullSpan = maybe sp (mergeSpan sp . locSpan) hostPart
                        pure (L fullSpan (Name parts))
                _ -> parseName

-- | Parse dialect-specific transaction control, savepoints, and transaction modes.
parseTransaction :: P (Located TransactionStmt)
parseTransaction = withLocated $ evalContT do
    onWord "BEGIN" do
        beginStyle <- asksGrammar (txBeginStyle . gramTx)
        allowBeginModes <- asksGrammar (txBeginModes . gramTx)
        modeStyle <- asksGrammar (txModes . gramTx)
        modes <- parseTransactionOpener beginStyle (if allowBeginModes then modeStyle else TxModeNone)
        pure (TransactionStmt TransactionBegin Nothing modes noTransactionCompletion)
    onWordTok "START" \tok -> do
        _ <- requireSupport (txStart . gramTx) (locSpan tok) "START TRANSACTION"
        style <- asksGrammar (txStartStyle . gramTx)
        modeStyle <- asksGrammar (txModes . gramTx)
        modes <- parseTransactionOpener style modeStyle
        pure (TransactionStmt TransactionStart Nothing modes noTransactionCompletion)
    onWord "COMMIT" do
        parseCommitRollbackSuffix
        TransactionStmt TransactionCommit Nothing [] <$> parseTransactionCompletion
    onWordTok "END" \tok -> do
        _ <- requireSupport (txEnd . gramTx) (locSpan tok) "END transaction"
        parseCommitRollbackSuffix
        TransactionStmt TransactionEnd Nothing [] <$> parseTransactionCompletion
    onWordTok "ABORT" \tok -> do
        _ <- requireSupport (txAbort . gramTx) (locSpan tok) "ABORT transaction"
        parseCommitRollbackSuffix
        TransactionStmt TransactionRollback Nothing [] <$> parseTransactionCompletion
    onWord "ROLLBACK" do
        parseCommitRollbackSuffix
        evalContT do
            onWordTok "TO" \toTok -> do
                requireSavepointSupport (locSpan toTok)
                _ <- matchWordCI "SAVEPOINT"
                namePart <- parseNamePart
                pure (TransactionStmt TransactionRollbackTo (Just namePart) [] noTransactionCompletion)
            lift (TransactionStmt TransactionRollback Nothing [] <$> parseTransactionCompletion)
    onWordTok "SAVEPOINT" \tok -> do
        requireSavepointSupport (locSpan tok)
        namePart <- parseNamePart
        pure (TransactionStmt TransactionSavepoint (Just namePart) [] noTransactionCompletion)
    onWordTok "RELEASE" \tok -> do
        requireSavepointSupport (locSpan tok)
        reqSavepoint <- asksGrammar (txReleaseRequireSavepoint . gramTx)
        if reqSavepoint
            then void (expectWordCI "SAVEPOINT")
            else void (matchWordCI "SAVEPOINT")
        namePart <- parseNamePart
        pure (TransactionStmt TransactionReleaseSavepoint (Just namePart) [] noTransactionCompletion)
    lift (unexpectedHere "expected a transaction command")

-- BEGIN and START may differ in their allowed opener spellings, not
-- in how the selected dialect parses the following modes.
parseTransactionOpener :: TxBeginStyle -> TxModeStyle -> P [TransactionMode]
parseTransactionOpener style modeStyle = case style of
    TxBeginSqliteLocks -> do
        mode <- matchAnyWordCI ["DEFERRED", "IMMEDIATE", "EXCLUSIVE"]
        _ <- matchWordCI "TRANSACTION"
        pure (maybeToList (TransactionBeginLock . asciiUpperBS . snd <$> mode))
    TxBeginPgModes ->
        matchAnyWordCI ["WORK", "TRANSACTION"] *> parseTransactionModes TxModePg
    TxBeginStandard ->
        matchAnyWordCI ["WORK", "TRANSACTION"] *> parseTransactionModes modeStyle
    TxBeginWorkOnly ->
        matchWordCI "WORK" *> parseTransactionModes modeStyle
    TxBeginRequireTransaction ->
        expectWordCI "TRANSACTION" *> parseTransactionModes modeStyle

requireSavepointSupport :: ByteSpan -> P ()
requireSavepointSupport sp =
    void (requireSupport (txSavepoint . gramTx) sp "SAVEPOINT")

parseCommitRollbackSuffix :: P ()
parseCommitRollbackSuffix = do
    mWork <- whenWordTok "WORK" \tok ->
        requireSupport (txCommitRollbackWork . gramTx) (locSpan tok) "WORK"
    when (isNothing mWork) $
        void $
            whenWordTok "TRANSACTION" \tok ->
                requireSupport (txCommitRollbackTransaction . gramTx) (locSpan tok) "TRANSACTION"

parseTransactionModes :: TxModeStyle -> P [TransactionMode]
parseTransactionModes TxModeNone = pure []
parseTransactionModes TxModeReadOnlyWrite =
    peekTok >>= \case
        Nothing -> pure []
        Just _ -> (: []) <$> parseReadOnlyWriteMode
parseTransactionModes style =
    peekTok >>= \case
        Nothing -> pure []
        Just _ -> do
            modes <- (:) <$> parseMode <*> manyPrefix separator parseMode
            when
                ( not postgres
                    && TransactionReadOnly True `elem` modes
                    && TransactionReadOnly False `elem` modes
                )
                (unexpectedHere "conflicting READ ONLY and READ WRITE transaction modes")
            pure modes
    where
        postgres = style == TxModePg
        separator =
            matchTok TokComma >>= \case
                Just _ -> pure (Just ())
                Nothing
                    | postgres -> do
                        startsMode <- maybe False (wordIn ["ISOLATION", "READ", "NOT", "DEFERRABLE"]) <$> currentHeadWord
                        pure (guard startsMode)
                    | otherwise -> pure Nothing
        parseMode = evalContT do
            onWord "READ" $ do
                (_, access) <-
                    matchAnyWordCI ["ONLY", "WRITE"] >>= maybe (unexpectedHere "expected ONLY or WRITE") pure
                pure (TransactionReadOnly (asciiEqCI "ONLY" access))
            when postgres do
                onWord "ISOLATION" do
                    _ <- expectWordCI "LEVEL"
                    level <- evalContT do
                        onWord "SERIALIZABLE" (pure ["SERIALIZABLE"])
                        onWord "REPEATABLE" (expectWordCI "READ" $> ["REPEATABLE", "READ"])
                        onWord "READ" do
                            (_, kind) <-
                                matchAnyWordCI ["COMMITTED", "UNCOMMITTED"]
                                    >>= maybe
                                        (unexpectedHere "expected COMMITTED or UNCOMMITTED")
                                        pure
                            pure ["READ", kind]
                        lift (unexpectedHere "expected an isolation level")
                    pure (TransactionUnmodeledMode ("ISOLATION LEVEL " <> BS.intercalate " " (map asciiUpperBS level)))
                onWord "NOT" (expectWordCI "DEFERRABLE" $> TransactionUnmodeledMode "NOT DEFERRABLE")
                onWord "DEFERRABLE" (pure (TransactionUnmodeledMode "DEFERRABLE"))
            unless postgres $
                onWord
                    "WITH"
                    (expectWordsCI ["CONSISTENT", "SNAPSHOT"] $> TransactionUnmodeledMode "WITH CONSISTENT SNAPSHOT")
            lift (unexpectedHere "expected a transaction mode")

parseReadOnlyWriteMode :: P TransactionMode
parseReadOnlyWriteMode = do
    _ <- expectWordCI "READ"
    (_, access) <-
        matchAnyWordCI ["ONLY", "WRITE"] >>= maybe (unexpectedHere "expected ONLY or WRITE") pure
    pure (TransactionReadOnly (asciiEqCI "ONLY" access))

noTransactionCompletion :: TransactionCompletion
noTransactionCompletion = TransactionCompletion Nothing Nothing

parseTransactionCompletion :: P TransactionCompletion
parseTransactionCompletion = do
    style <- asksGrammar (txCompletionStyle . gramTx)
    chain <- whenWordTok "AND" \tok -> do
        when (style == TxCompletionPlain) $
            throwParse ParseUnsupported (locSpan tok) "AND [NO] CHAIN is not supported"
        yes <- isNothing <$> matchWordCI "NO"
        _ <- expectWordCI "CHAIN"
        locatedSpanning (locSpan tok) yes
    release <- case style of
        TxCompletionChainRelease -> parseReleaseClause
        _ -> pure Nothing
    case (chain, release) of
        (Just (L _ True), Just (L sp True)) ->
            throwParse ParseUnexpectedToken sp "AND CHAIN and RELEASE cannot be combined"
        _ -> pure (TransactionCompletion chain release)
    where
        -- The RELEASE clause, if present, always follows CHAIN.
        parseReleaseClause = evalContT do
            onWordTok "RELEASE" (pure . Just . flip L True . locSpan)
            onWordTok "NO" \tok -> do
                _ <- expectWordCI "RELEASE"
                Just <$> locatedSpanning (locSpan tok) False
            pure Nothing

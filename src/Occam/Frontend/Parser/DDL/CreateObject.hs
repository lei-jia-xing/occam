{- | CREATE dispatch and schema-object parsers.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L4707,#L5900,#L6014,#L6390,#L8195,#L8360,#L11286,#L11617): https://www.postgresql.org/docs/18/sql-commands.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L3269): https://dev.mysql.com/doc/refman/8.4/en/create-view.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L2494): https://mariadb.com/kb/en/data-definition/
- SQLite 3.53 (version-3.53.3, src/parse.y#L211): https://www.sqlite.org/lang_createindex.html
- DuckDB 1.5 (v1.5.5, src/parser/parser.cpp#L221): https://duckdb.org/docs/1.5/sql/statements/overview
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/ParserCreateQuery.cpp#L1565,#L1960): https://clickhouse.com/docs/sql-reference/statements/create/view
-}
module Occam.Frontend.Parser.DDL.CreateObject (
    parseCreate,
) where

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Control.Monad.Trans.State.Strict (StateT, execStateT, modify')
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.HashSet qualified as HashSet
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Occam.Frontend.AST.DDL
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.DDL.CreateTable (
    parseColumnDef,
    parseCreateTable,
    parseIfNotExists,
    parseOptionalOnCluster,
    parseOptionalWithData,
    parseTableOption,
    parseTableOptionList,
 )
import Occam.Frontend.Parser.Dialect.SQLite (sqliteReservedNameWords)
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.Query
import Occam.Frontend.Span (ByteSpan (..), Located (..), mergeSpan, spanIsEmpty, spanStart)
import Occam.Parser.Grammar (
    AlterGrammar (alterTableSqliteSyntax),
    CreateObjectSpec (..),
    GrammarProfile (..),
    IndexGrammar (..),
    ObjectDdlGrammar (..),
    ObjectTargetKind (..),
    QueryGrammar (..),
    RoutineSyntaxStyle (..),
    TableGrammar (..),
    TriggerBodyStyle (..),
    TypeDdlStyle (..),
    createSpecOf,
    mysqlFamilyTriggerHeader,
 )

-- ---------------------------------------------------------------------------
-- CREATE
-- ---------------------------------------------------------------------------

data CreateFlags = CreateFlags
    { cfOrReplace :: !(Maybe ByteSpan)
    , cfTemp :: !(Maybe ByteSpan)
    , cfPersistent :: !(Maybe ByteSpan)
    , cfUnlogged :: !(Maybe ByteSpan)
    , cfUnique :: !(Maybe ByteSpan)
    , cfFulltext :: !(Maybe ByteSpan)
    , cfMaterialized :: !(Maybe ByteSpan)
    , cfVirtual :: !(Maybe ByteSpan)
    , cfAlgorithm :: !(Maybe (Located ByteString))
    }

emptyCreateFlags :: CreateFlags
emptyCreateFlags = CreateFlags Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing Nothing

-- | Parse a CREATE statement and its dialect-specific object form.
parseCreate :: P (Located CreateStmt)
parseCreate = withLocated do
    _ <- expectWordCI "CREATE"
    flags <- parseCreateFlags emptyCreateFlags
    triggerStyle <- asksGrammar (objTriggerBody . gramObjects)
    definer <-
        if mysqlFamilyTriggerHeader triggerStyle
            then parseTriggerDefiner
            else pure Nothing
    (objTok, objRaw) <-
        currentWord >>= maybe (unexpectedHere "expected an object type after CREATE") pure
    let upper = asciiUpperBS objRaw
    validateCreateFlags flags upper
    obj <- parseCreateObject upper objTok flags triggerStyle definer
    pure
        CreateStmt
            { createOrReplace = isJust (cfOrReplace flags)
            , createTemp = isJust (cfTemp flags)
            , createUnlogged = isJust (cfUnlogged flags)
            , createUnique = isJust (cfUnique flags)
            , createFulltext = isJust (cfFulltext flags)
            , createAlgorithm = cfAlgorithm flags
            , createObject = obj
            }

toCreateTargetKind :: ByteString -> Bool -> Maybe ObjectTargetKind
toCreateTargetKind objRaw isMat = case objRaw of
    "TABLE" -> Just ObjTable
    "INDEX" -> Just ObjIndex
    "VIEW" -> Just (if isMat then ObjMaterializedView else ObjView)
    "SEQUENCE" -> Just ObjSequence
    "SCHEMA" -> Just ObjSchema
    "DATABASE" -> Just ObjDatabase
    "STATISTICS" -> Just ObjStatistics
    "MACRO" -> Just ObjMacro
    "POLICY" -> Just ObjPolicy
    "RULE" -> Just ObjRule
    "TRIGGER" -> Just ObjTrigger
    "FUNCTION" -> Just ObjFunction
    "PROCEDURE" -> Just ObjProcedure
    "AGGREGATE" -> Just ObjAggregate
    "EXTENSION" -> Just ObjExtension
    "DOMAIN" -> Just ObjDomain
    "TYPE" -> Just ObjType
    "DICTIONARY" -> Just ObjDictionary
    "SECRET" -> Just ObjSecret
    _ -> Nothing

parseCreateObject ::
    ByteString ->
    SpannedToken ->
    CreateFlags ->
    TriggerBodyStyle ->
    Maybe ByteSpan ->
    P (Located CreateObject)
parseCreateObject upper objTok flags triggerStyle definer =
    let sp = locSpan objTok
        start = maybe sp (mergeSpan sp) definer
        build p = advanceTok *> p >>= locatedSpanning start
        requireObj kind label p =
            build (requireSupport (cosCreate . flip createSpecOf kind) sp label *> p)
     in case upper of
            "TABLE" ->
                build $
                    if isJust (cfVirtual flags)
                        then CreateVirtualTableObject <$> parseCreateVirtualTable
                        else CreateTableObject <$> parseCreateTable
            "INDEX" -> build (CreateIndexObject <$> parseCreateIndex)
            "VIEW" -> build (CreateViewObject <$> parseCreateView (isJust (cfMaterialized flags)))
            "SEQUENCE" -> requireObj ObjSequence "CREATE SEQUENCE" (CreateSequenceObject <$> parseCreateSequence)
            "SCHEMA" -> requireObj ObjSchema "CREATE SCHEMA" (CreateSchemaObject <$> parseCreateSchema)
            "DATABASE" -> requireObj ObjDatabase "CREATE DATABASE" (CreateDatabaseObject <$> parseCreateDatabase)
            "STATISTICS" -> requireObj ObjStatistics "CREATE STATISTICS" (CreateStatisticsObject <$> parseCreateStatistics)
            "MACRO" -> requireObj ObjMacro "CREATE MACRO" (CreateMacroObject <$> parseCreateMacro)
            "POLICY" -> requireObj ObjPolicy "CREATE POLICY" (CreatePolicyObject <$> parseCreatePolicy)
            "RULE" -> requireObj ObjRule "CREATE RULE" (CreateRuleObject <$> parseCreateRule)
            "TRIGGER" ->
                requireObj ObjTrigger "CREATE TRIGGER" $
                    CreateTriggerObject
                        <$> if mysqlFamilyTriggerHeader triggerStyle
                            then parseMySQLTrigger triggerStyle flags definer
                            else parseCreateTrigger triggerStyle (cfTemp flags)
            "FUNCTION" -> requireObj ObjFunction "CREATE FUNCTION" $ do
                style <- asksGrammar (objRoutineStyle . gramObjects)
                conditional <- wordIsAt 1 "NOT"
                when (style == RoutineClickHouseLambdaStyle && isNothing (cfOrReplace flags) && conditional) $
                    void parseIfNotExists
                CreateFunctionObject <$> parseCreateRoutine False
            "PROCEDURE" -> requireObj ObjProcedure "CREATE PROCEDURE" (CreateProcedureObject <$> parseCreateRoutine True)
            "AGGREGATE" -> requireObj ObjAggregate "CREATE AGGREGATE" (CreateAggregateObject <$> parseCreateAggregate)
            "EXTENSION" -> requireObj ObjExtension "CREATE EXTENSION" (CreateExtensionObject <$> parseCreateExtension)
            "DOMAIN" -> requireObj ObjDomain "CREATE DOMAIN" (CreateDomainObject <$> parseCreateDomain)
            "TYPE" ->
                requireObj ObjType "CREATE TYPE" (CreateTypeObject <$> parseCreateType (isJust (cfOrReplace flags)))
            "DICTIONARY" -> requireObj ObjDictionary "CREATE DICTIONARY" (CreateDictionaryObject <$> parseCreateDictionary)
            "SECRET" ->
                requireObj
                    ObjSecret
                    "CREATE SECRET"
                    (CreateSecretObject <$> parseCreateSecret (isJust (cfPersistent flags)) (isJust (cfOrReplace flags)))
            _ ->
                unexpectedUnsupported
                    objTok
                    ("CREATE " <> decodeBS upper <> " is not supported")

parseCreateFlags :: CreateFlags -> P CreateFlags
parseCreateFlags flags = do
    mOr <- wordIsCurrent "OR"
    mReplace <- wordIsAt 1 "REPLACE"
    if mOr && mReplace
        then do
            orTok <- expectWordCI "OR"
            _ <- expectWordCI "REPLACE"
            parseCreateFlags flags {cfOrReplace = Just (locSpan orTok)}
        else evalContT do
            onWords ["TEMP", "TEMPORARY"] \tok hit -> do
                when (asciiEqCI "TEMP" hit) $
                    void $
                        requireSupport
                            (tblTempKeywordAllowed . gramTable)
                            (locSpan tok)
                            "TEMP spelling (use TEMPORARY in MySQL/MariaDB/ClickHouse)"
                parseCreateFlags flags {cfTemp = Just (locSpan tok)}
            onWordTok "PERSISTENT" \tok ->
                parseCreateFlags flags {cfPersistent = Just (locSpan tok)}
            onWordTok "UNLOGGED" \tok ->
                parseCreateFlags flags {cfUnlogged = Just (locSpan tok)}
            onWordTok "UNIQUE" \tok ->
                parseCreateFlags flags {cfUnique = Just (locSpan tok)}
            onWordTok "FULLTEXT" \tok ->
                parseCreateFlags flags {cfFulltext = Just (locSpan tok)}
            onWordTok "MATERIALIZED" \tok ->
                parseCreateFlags flags {cfMaterialized = Just (locSpan tok)}
            onWordTok "VIRTUAL" \tok ->
                parseCreateFlags flags {cfVirtual = Just (locSpan tok)}
            onWordTok "ALGORITHM" \tok -> do
                _ <- requireSupport (objViewAlgorithm . gramObjects) (locSpan tok) "CREATE ALGORITHM"
                _ <- matchTok TokEq
                (valTok, valRaw) <-
                    currentWord >>= maybe (unexpectedHere "expected algorithm name after ALGORITHM") pure
                _ <- advanceTok
                parseCreateFlags flags {cfAlgorithm = Just (L (locSpan valTok) valRaw)}
            lift $
                currentWord >>= \case
                    Just (_, raw)
                        | wordIn ["GLOBAL", "LOCAL"] raw -> do
                            isTemp <- (||) <$> wordIsAt 1 "TEMP" <*> wordIsAt 1 "TEMPORARY"
                            if isTemp
                                then do
                                    _ <- advanceTok
                                    tempTok <- advanceTok
                                    parseCreateFlags flags {cfTemp = Just (locSpan tempTok)}
                                else pure flags
                    _ -> pure flags

validateCreateFlags :: CreateFlags -> ByteString -> P ()
validateCreateFlags flags objRaw = do
    traverse_ checkOrReplace (cfOrReplace flags)
    traverse_ checkTemp (cfTemp flags)
    traverse_ checkPersistent (cfPersistent flags)
    traverse_ checkUnlogged (cfUnlogged flags)
    traverse_ checkMat (cfMaterialized flags)
    traverse_ checkUnique (cfUnique flags)
    traverse_ checkFulltext (cfFulltext flags)
    traverse_ checkVirtual (cfVirtual flags)
    traverse_ checkAlgorithm (cfAlgorithm flags)
    where
        mKind = toCreateTargetKind objRaw (isJust (cfMaterialized flags))
        objLabel =
            if objRaw == "VIEW" && isJust (cfMaterialized flags)
                then "MATERIALIZED VIEW"
                else decodeBS objRaw
        checkOrReplace sp = case mKind of
            Just kind ->
                void $
                    requireSupport
                        (cosOrReplace . flip createSpecOf kind)
                        sp
                        ("CREATE OR REPLACE " <> objLabel)
            Nothing ->
                throwParse ParseUnsupported sp ("CREATE OR REPLACE " <> objLabel <> " is not supported")
        checkTemp sp
            | objRaw == "VIEW" && isJust (cfMaterialized flags) =
                throwParse ParseUnsupported sp "CREATE TEMPORARY MATERIALIZED VIEW is not supported"
            | Just kind <- mKind =
                void $
                    requireSupport
                        (cosTemporary . flip createSpecOf kind)
                        sp
                        ("CREATE TEMP " <> objLabel)
            | otherwise =
                throwParse ParseUnsupported sp ("CREATE TEMP " <> objLabel <> " is not supported")
        checkPersistent sp
            | objRaw == "SECRET" =
                void $
                    requireSupport
                        (cosTemporary . flip createSpecOf ObjSecret)
                        sp
                        "CREATE PERSISTENT SECRET"
            | otherwise =
                throwParse ParseUnsupported sp "PERSISTENT is only valid for CREATE SECRET"
        checkUnlogged sp = case mKind of
            Just kind ->
                void $
                    requireSupport
                        (cosUnlogged . flip createSpecOf kind)
                        sp
                        ("CREATE UNLOGGED " <> objLabel)
            Nothing ->
                throwParse ParseUnsupported sp ("CREATE UNLOGGED " <> objLabel <> " is not supported")
        checkMat sp
            | objRaw == "VIEW" =
                void
                    (requireSupport (cosCreate . flip createSpecOf ObjMaterializedView) sp "CREATE MATERIALIZED VIEW")
            | otherwise = throwParse ParseUnsupported sp "MATERIALIZED is only valid for CREATE VIEW"
        checkUnique sp
            | objRaw == "INDEX" = pure ()
            | otherwise = throwParse ParseUnsupported sp "UNIQUE is only valid for CREATE INDEX"
        checkFulltext sp
            | objRaw == "INDEX" = void (requireSupport (idxFulltext . gramIndex) sp "CREATE FULLTEXT INDEX")
            | otherwise = throwParse ParseUnsupported sp "FULLTEXT is only valid for CREATE INDEX"
        checkVirtual sp
            | objRaw == "TABLE" =
                void (requireSupport (tblVirtualTable . gramTable) sp "CREATE VIRTUAL TABLE")
            | otherwise = throwParse ParseUnsupported sp "VIRTUAL is only valid for CREATE TABLE"
        checkAlgorithm alg
            | objRaw == "VIEW" =
                void (requireSupport (objViewAlgorithm . gramObjects) (locSpan alg) "CREATE ALGORITHM VIEW")
            | otherwise = throwParse ParseUnsupported (locSpan alg) "ALGORITHM is only valid for CREATE VIEW"

parseCreateIndex :: P CreateIndex
parseCreateIndex = do
    concSupported <- allowSupport (idxConcurrently . gramIndex)
    concurrently <- if concSupported then isJust <$> matchWordCI "CONCURRENTLY" else pure False
    conditional <- allowSupport (idxIfNotExists . gramIndex)
    sqliteSyntax <- asksGrammar (alterTableSqliteSyntax . gramAlter)
    hasIfNotExists <-
        if sqliteSyntax
            then pure True
            else and <$> sequence [wordIsCurrent "IF", wordIsAt 1 "NOT", wordIsAt 2 "EXISTS"]
    ifNotExists <- if conditional && hasIfNotExists then parseIfNotExists else pure False
    noName <- wordIsCurrent "ON"
    when noName $ do
        sp <- currentSpan
        when ifNotExists $
            throwParse ParseUnexpectedToken sp "CREATE INDEX IF NOT EXISTS requires an index name"
        _ <- requireSupport (idxUnnamed . gramIndex) sp "unnamed CREATE INDEX"
        pure ()
    name <- if noName then pure Nothing else Just <$> parseName
    forM_ name $ \label ->
        when (length (nameParts (locValue label)) > 1) $
            void
                ( requireSupport
                    (idxNameAllowSchemaQual . gramIndex)
                    (locSpan label)
                    "schema-qualified CREATE INDEX name"
                )
    let parseIndexUsing gate =
            whenWordTok "USING" \tok ->
                requireSupport (gate . gramIndex) (locSpan tok) "CREATE INDEX ... USING"
                    *> parseName
    mMethodBefore <- parseIndexUsing idxUsingOutsideOwner
    _ <- expectWordCI "ON"
    (table, _only) <-
        parseRelationExprIfSupported (qryFromOnly . gramQuery) (qryFromDescendantStar . gramQuery)
    when (length (nameParts (locValue table)) > 1) $
        void
            ( requireSupport
                (idxOwnerAllowSchemaQual . gramIndex)
                (locSpan table)
                "schema-qualified CREATE INDEX owner"
            )
    mMethod <- parseIndexUsing idxUsingMethod
    keys <- parseIndexKeyList
    forM_ keys $ \(L sp key) ->
        when (isJust (indexKeyNulls key)) $
            void (requireSupport (idxKeyNullsOrder . gramIndex) sp "NULLS FIRST/LAST on CREATE INDEX keys")
    when (ifNotExists && sqliteSyntax) (validateSqliteConditionalIndex name table keys)
    includes <-
        fromMaybe [] <$> whenWordTok "INCLUDE" \tok -> do
            _ <- requireSupport (idxInclude . gramIndex) (locSpan tok) "CREATE INDEX ... INCLUDE"
            parseParenList parseNamePart
    mMethodAfter <- parseIndexUsing idxUsingOutsideOwner
    whereExpr <- whenWordTok "WHERE" \tok -> do
        _ <- requireSupport (idxWherePredicate . gramIndex) (locSpan tok) "CREATE INDEX ... WHERE"
        parseExpr
    chGran <- allowSupport (idxClickHouseTypeGranularity . gramIndex)
    when chGran $
        void $
            whenWord "TYPE" (parseTypeName *> whenWord "GRANULARITY" parseExpr)
    pure
        CreateIndex
            { createIndexName = name
            , createIndexConcurrently = concurrently
            , createIndexIfNotExists = ifNotExists
            , createIndexTable = table
            , createIndexMethod = mMethodBefore <|> mMethod <|> mMethodAfter
            , createIndexKeys = keys
            , createIndexIncludes = includes
            , createIndexWhere = whereExpr
            }

-- SQLite still parses an IF NOT EXISTS declaration before skipping it.
-- SQLite also stores its definition without the conditional clause, so
-- a bare index named IF would start another clause when the schema is read back.
validateSqliteConditionalIndex ::
    Maybe (Located Name) -> Located Name -> [Located IndexKeyPart] -> P ()
validateSqliteConditionalIndex index table keys = do
    forM_ index $ \name -> do
        checkName name
        forM_ (nameParts (locValue name)) $ \(L sp (NamePart raw quoted)) ->
            when (not quoted && asciiEqCI "IF" raw) $
                throwParse ParseUnsupported sp "quote IF as an SQLite index name"
    checkName table
    forM_ keys (checkKey . locValue . indexKeyExpr . locValue)
    where
        checkName (L _ (Name parts)) =
            forM_ parts $ \(L sp (NamePart raw quoted)) ->
                when (not quoted && Set.member (asciiUpperBS raw) sqliteReservedNameWords) $
                    throwParse ParseUnexpectedToken sp "expected an SQLite identifier"
        checkKey (ExprParen (L _ inner)) = checkKey inner
        checkKey (ExprCollate (L _ inner) collation) = checkName collation *> checkKey inner
        checkKey (ExprColumn name) = checkName name
        checkKey _ = pure ()

data ViewOptAcc = ViewOptAcc
    { voTo :: !(Maybe (Located Name))
    , voEngine :: !(Maybe OpaqueBody)
    , voSettings :: ![Located SettingItem]
    , voPopulate :: !Bool
    }

parseCreateView :: Bool -> P CreateView
parseCreateView materialized = do
    ifNotExists <- parseIfNotExists
    name <- parseName
    parseOptionalOnCluster
    cols <- parseOptionalColumnNames
    ViewOptAcc mTo engine settings populate <-
        execStateT parseViewOptions (ViewOptAcc Nothing Nothing [] False)
    _ <- expectWordCI "AS"
    isQuery <- queryStartsAt 0
    body <-
        if isQuery
            then ViewBodyQuery <$> parseQuery
            else do
                opaque <- parseOpaqueToEnd OpaqueViewBody
                when (spanIsEmpty (opaqueBodySpan opaque)) (unexpectedHere "expected a view query body")
                pure (ViewBodyOpaque opaque)
    withData <- if materialized then parseOptionalWithData else pure Nothing
    checkOption <- if materialized then pure Nothing else parseViewCheckOption
    pure
        CreateView
            { createViewName = name
            , createViewIfNotExists = ifNotExists
            , createViewColumns = cols
            , createViewMaterialized = materialized
            , createViewTo = mTo
            , createViewEngine = engine
            , createViewSettings = reverse settings
            , createViewPopulate = populate
            , createViewBody = body
            , createViewWithData = withData
            , createViewCheckOption = checkOption
            }
    where
        parseViewOptions :: StateT ViewOptAcc P ()
        parseViewOptions =
            lift currentHeadWord >>= \case
                Just w
                    | asciiEqCI "TO" w -> do
                        target <- lift do
                            tok <- expectWordCI "TO"
                            _ <- requireSupport (objViewTo . gramObjects) (locSpan tok) "CREATE VIEW ... TO"
                            parseName
                        modify' (\s -> s {voTo = Just target})
                        parseViewOptions
                    | asciiEqCI "ENGINE" w -> do
                        body <- lift do
                            tok <- expectWordCI "ENGINE"
                            _ <- requireSupport (objViewEngine . gramObjects) (locSpan tok) "ENGINE clause"
                            _ <- matchTok TokEq
                            b <- parseOpaqueUntil OpaqueEngineExpression ["AS", "SETTINGS", "TO", "POPULATE"]
                            when (spanIsEmpty (opaqueBodySpan b)) (unexpectedHere "expected an ENGINE expression")
                            pure b
                        modify' (\s -> s {voEngine = Just body})
                        parseViewOptions
                    | asciiEqCI "SETTINGS" w -> do
                        items <- lift do
                            tok <- expectWordCI "SETTINGS"
                            _ <- requireSupport (objViewSettings . gramObjects) (locSpan tok) "SETTINGS"
                            parseCommaSeparated parseSettingItem
                        modify' (\s -> s {voSettings = reverse items ++ voSettings s})
                        parseViewOptions
                    | asciiEqCI "POPULATE" w -> do
                        lift do
                            tok <- expectWordCI "POPULATE"
                            _ <-
                                requireSupport
                                    (objMatViewPopulate . gramObjects)
                                    (locSpan tok)
                                    "CREATE MATERIALIZED VIEW ... POPULATE"
                            unless materialized $
                                throwParse ParseUnsupported (locSpan tok) "POPULATE is only valid for materialized views"
                        modify' (\s -> s {voPopulate = True})
                        parseViewOptions
                _ -> pure ()

-- CHECK OPTION constrains writes; it does not change the binding of a
-- simple view's output columns.
parseViewCheckOption :: P (Maybe ViewCheckOption)
parseViewCheckOption = whenWordTok "WITH" \tok -> do
    _ <- requireSupport (objViewCheckOption . gramObjects) (locSpan tok) "CREATE VIEW WITH CHECK OPTION"
    local <- isJust <$> matchWordCI "LOCAL"
    unless local (void (matchWordCI "CASCADED"))
    expectWordsCI ["CHECK", "OPTION"]
    pure (if local then LocalCheckOption else CascadedCheckOption)

parseCreateSequence :: P CreateSequence
parseCreateSequence = do
    ifNotExists <- parseIfNotExists
    name <- parseName
    options <- parseTableOptionList []
    pure (CreateSequence name ifNotExists (reverse options))

parseCreateSchema :: P CreateSchema
parseCreateSchema = do
    ifNotExists <- parseIfNotExists
    nextIsAuth <- wordIsCurrent "AUTHORIZATION"
    name <- if nextIsAuth then pure Nothing else Just <$> parseName
    auth <- whenWord "AUTHORIZATION" parseName
    pure (CreateSchema name ifNotExists auth)

parseCreateDatabase :: P CreateDatabase
parseCreateDatabase = do
    ifNotExists <- parseIfNotExists
    name <- parseName
    parseOptionalOnCluster
    options <- parseTableOptionList []
    pure (CreateDatabase name ifNotExists (reverse options))

parseCreateExtension :: P CreateExtension
parseCreateExtension = do
    ifNotExists <- parseIfNotExists
    name <- parseNamePart
    _ <- matchWordCI "WITH"
    skipRemainingTokens
    pure (CreateExtension name ifNotExists)
    where
        skipRemainingTokens =
            peekTok >>= \case
                Nothing -> pure ()
                Just _ -> advanceTok *> skipRemainingTokens

parseCreateType :: Bool -> P CreateType
parseCreateType isOrReplace = do
    typeStyle <- asksGrammar (objTypeStyle . gramObjects)
    mIfNotExists <- whenWordTok "IF" \ifTok -> do
        _ <- requireSupport (objTypeIfNotExists . gramObjects) (locSpan ifTok) "CREATE TYPE IF NOT EXISTS"
        _ <- expectWordsCI ["NOT", "EXISTS"]
        pure True
    let ifNotExists = fromMaybe False mIfNotExists
    when (isOrReplace && ifNotExists) $
        unexpectedHere "cannot specify both OR REPLACE and IF NOT EXISTS in CREATE TYPE"
    name <- parseName
    kind <- case typeStyle of
        TypeDdlNone ->
            unexpectedHere "CREATE TYPE is not supported by this dialect"
        TypeDdlPg ->
            peekToken >>= \case
                Nothing -> pure CreateTypeShell
                Just TokLParen -> CreateTypeOpaque <$> parseParenOpaque OpaqueTypeBody
                _ -> do
                    _ <- expectWordCI "AS"
                    evalContT do
                        onWord "ENUM" $
                            CreateTypeEnum <$> inParens (parseOptionalCommaList parsePgEnumValue)
                        onWord "RANGE" (uncurry CreateTypeRange <$> parseRangeTypeBody)
                        onTok
                            TokLParen
                            (CreateTypeComposite <$> parseOptionalCommaList parseTypeAttribute <* expectTok TokRParen)
                        lift (unexpectedHere "expected ENUM, RANGE, or '(' after CREATE TYPE ... AS")
        TypeDdlDuckDB -> do
            _ <- expectWordCI "AS"
            evalContT do
                onWord "ENUM" $
                    inParens do
                        isQuery <- startsEnumQuery
                        if isQuery
                            then CreateTypeEnumQuery <$> parseQuery
                            else CreateTypeEnum <$> parseOptionalCommaList parseExpr
                lift (CreateTypeAlias <$> parseTypeName)
    pure (CreateType name ifNotExists kind)
    where
        parsePgEnumValue = do
            mt <- peekTok
            case mt of
                Just (L _ (TokLiteral litKind _))
                    | litKind `elem` [LitString, LitEscapeString, LitUnicodeString, LitDollarString] ->
                        parseExpr
                _ -> unexpectedHere "expected string literal in CREATE TYPE ... AS ENUM"
        startsEnumQuery =
            peekToken >>= \case
                Just TokLParen -> pure True
                _ ->
                    or
                        <$> traverse wordIsCurrent ["SELECT", "WITH", "VALUES", "FROM"]
        parseTypeAttribute = withLocated (TypeAttribute <$> parseNamePart <*> parseTypeName)
        parseParenOpaque opaqueKind = do
            lp <- expectTok TokLParen
            consumeBalancedParens 1
            end <- lastConsumedEnd
            pure (OpaqueBody (ByteSpan (spanStart (locSpan lp)) end) opaqueKind)
        parseRangeTypeBody = do
            lp <- expectTok TokLParen
            mSub <- scanRangeOptions Nothing (1 :: Int)
            end <- lastConsumedEnd
            pure (mSub, OpaqueBody (ByteSpan (spanStart (locSpan lp)) end) OpaqueTypeBody)
        scanRangeOptions mSub !depth
            | depth <= 0 = pure mSub
            | otherwise = do
                isSubKey <-
                    if depth == 1
                        then (&&) <$> wordIsCurrent "SUBTYPE" <*> fmap (== Just TokEq) (fmap locValue <$> peekTokAt 1)
                        else pure False
                if isSubKey
                    then do
                        _ <- advanceTok
                        _ <- expectTok TokEq
                        subTy <- parseTypeName
                        scanRangeOptions (Just subTy) depth
                    else
                        peekTok >>= \case
                            Nothing -> unexpectedHere "unclosed '(' in CREATE TYPE ... AS RANGE"
                            Just (L _ TokLParen) -> advanceTok *> scanRangeOptions mSub (depth + 1)
                            Just (L _ TokRParen) -> advanceTok *> scanRangeOptions mSub (depth - 1)
                            Just _ -> advanceTok *> scanRangeOptions mSub depth
        consumeBalancedParens :: Int -> P ()
        consumeBalancedParens !depth
            | depth <= 0 = pure ()
            | otherwise =
                peekTok >>= \case
                    Nothing -> unexpectedHere "unclosed '(' in CREATE TYPE"
                    Just (L _ TokLParen) -> advanceTok *> consumeBalancedParens (depth + 1)
                    Just (L _ TokRParen) -> advanceTok *> consumeBalancedParens (depth - 1)
                    Just _ -> advanceTok *> consumeBalancedParens depth

parseCreateDomain :: P CreateDomain
parseCreateDomain = do
    name <- parseName
    _ <- matchWordCI "AS"
    baseType <- parseTypeName
    (mDef, checks) <- parseDomainQuals Nothing []
    pure (CreateDomain name baseType mDef (reverse checks))
    where
        parseDomainQuals mDef checks =
            currentWord >>= \case
                Just (_, raw)
                    | asciiEqCI "CONSTRAINT" raw -> do
                        _ <- advanceTok
                        _ <- parseNamePart
                        parseDomainConstraint mDef checks
                    | asciiEqCI "CHECK" raw -> do
                        chk <- advanceTok *> inParens parseExpr
                        parseDomainNoInherit
                        parseDomainQuals mDef (chk : checks)
                    | asciiEqCI "DEFAULT" raw -> do
                        def <- advanceTok *> parseExpr
                        parseDomainQuals (Just def) checks
                    | asciiEqCI "COLLATE" raw -> do
                        _ <- advanceTok
                        _ <- parseName
                        parseDomainQuals mDef checks
                    | asciiEqCI "NOT" raw -> do
                        _ <- advanceTok
                        _ <- expectWordCI "NULL"
                        parseDomainQuals mDef checks
                    | asciiEqCI "NULL" raw -> do
                        _ <- advanceTok
                        parseDomainQuals mDef checks
                _ -> pure (mDef, checks)
        parseDomainConstraint mDef checks =
            evalContT do
                onWord "CHECK" do
                    chk <- inParens parseExpr
                    parseDomainNoInherit
                    parseDomainQuals mDef (chk : checks)
                onWord "NOT" do
                    _ <- expectWordCI "NULL"
                    parseDomainQuals mDef checks
                onWord "NULL" (parseDomainQuals mDef checks)
                lift (unexpectedHere "expected CHECK, NOT NULL, or NULL after CONSTRAINT in CREATE DOMAIN")
        parseDomainNoInherit = do
            isNoInh <- (&&) <$> wordIsCurrent "NO" <*> wordIsAt 1 "INHERIT"
            when isNoInh (void (expectWordsCI ["NO", "INHERIT"]))

parseCreateDictionary :: P CreateDictionary
parseCreateDictionary = do
    ifNotExists <- parseIfNotExists
    name <- parseName
    parseOptionalOnCluster
    body <- parseOpaqueToEnd OpaqueDictionaryBody
    when (spanIsEmpty (opaqueBodySpan body)) (unexpectedHere "expected a dictionary definition")
    pure (CreateDictionary name ifNotExists body)

parseCreateSecret :: Bool -> Bool -> P CreateSecret
parseCreateSecret isPersistent isOrReplace = do
    ifNotExists <- parseIfNotExists
    when (isOrReplace && ifNotExists) $
        unexpectedHere "cannot specify both OR REPLACE and IF NOT EXISTS in CREATE SECRET"
    mName <-
        peekToken >>= \case
            Just TokLParen -> pure Nothing
            _ -> Just <$> parseNamePart
    lp <- expectTok TokLParen
    consumeBalanced 1
    end <- lastConsumedEnd
    let body = OpaqueBody (ByteSpan (spanStart (locSpan lp)) end) OpaqueSecretBody
    pure (CreateSecret mName isPersistent ifNotExists body)
    where
        consumeBalanced :: Int -> P ()
        consumeBalanced !depth
            | depth <= 0 = pure ()
            | otherwise =
                peekTok >>= \case
                    Nothing -> unexpectedHere "unclosed '(' in CREATE SECRET"
                    Just (L _ TokLParen) -> advanceTok *> consumeBalanced (depth + 1)
                    Just (L _ TokRParen) -> advanceTok *> consumeBalanced (depth - 1)
                    Just _ -> advanceTok *> consumeBalanced depth

parseCreateStatistics :: P CreateStatistics
parseCreateStatistics = do
    ifNotExists <- parseIfNotExists
    unnamed <-
        if ifNotExists
            then pure False
            else do
                isOn <- wordIsCurrent "ON"
                isLParen <- (== Just TokLParen) <$> peekToken
                pure (isOn || isLParen)
    name <- if unnamed then pure Nothing else Just <$> parseName
    kinds <- parseOptParenNonEmptyList parseNamePart
    _ <- expectWordCI "ON"
    columns <- parseCommaSeparated parseExpr
    _ <- expectWordCI "FROM"
    (fromTable, _only) <- parseRelationExpr
    pure (CreateStatistics name ifNotExists kinds columns (Just fromTable))

parseCreateMacro :: P CreateMacro
parseCreateMacro = do
    name <- parseName
    params <- parseOptParenList parseMacroParam
    _ <- expectWordCI "AS"
    isTable <- wordIsCurrent "TABLE"
    body <-
        if isTable
            then Left <$> (expectWordCI "TABLE" *> parseQuery)
            else Right <$> parseExpr
    pure (CreateMacro name params isTable body)

parseMacroParam :: P (Located MacroParam)
parseMacroParam = withLocated (MacroParam <$> parseNamePart <*> whenTok TokColonEq parseExpr)

parseCreatePolicy :: P CreatePolicy
parseCreatePolicy = do
    name <- parseName
    _ <- expectWordCI "ON"
    table <- parseName
    execStateT parseClauses (CreatePolicy name table Nothing Nothing [] Nothing Nothing)
    where
        parseClauses :: StateT CreatePolicy P ()
        parseClauses =
            lift currentHeadWord >>= \case
                Nothing -> pure ()
                Just w
                    | asciiEqCI "AS" w -> do
                        perm <-
                            lift $
                                expectWordCI "AS" *> evalContT do
                                    onWord "PERMISSIVE" (pure True)
                                    lift (expectWordCI "RESTRICTIVE" $> False)
                        modify' (\p -> p {createPolicyPermissive = Just perm})
                        parseClauses
                    | asciiEqCI "FOR" w -> do
                        cmd <- lift do
                            _ <- expectWordCI "FOR"
                            matchAnyWordCI ["ALL", "SELECT", "INSERT", "UPDATE", "DELETE"]
                                >>= maybe
                                    (unexpectedHere "expected a policy command")
                                    (\(L sp _, c) -> pure (L sp c))
                        modify' (\p -> p {createPolicyCommand = Just cmd})
                        parseClauses
                    | asciiEqCI "TO" w -> do
                        roles <- lift (expectWordCI "TO" *> parseCommaSeparated parseName)
                        modify' (\p -> p {createPolicyRoles = roles})
                        parseClauses
                    | asciiEqCI "USING" w -> do
                        expr <- lift (expectWordCI "USING" *> inParens parseExpr)
                        modify' (\p -> p {createPolicyUsing = Just expr})
                        parseClauses
                    | asciiEqCI "WITH" w -> do
                        expr <- lift (expectWordsCI ["WITH", "CHECK"] *> inParens parseExpr)
                        modify' (\p -> p {createPolicyWithCheck = Just expr})
                        parseClauses
                    | otherwise -> lift (unexpectedHere "expected a policy clause")

parseCreateRule :: P CreateRule
parseCreateRule = do
    name <- parseName
    expectWordsCI ["AS", "ON"]
    eventTok <-
        matchAnyWordCI ["SELECT", "INSERT", "UPDATE", "DELETE"]
            >>= maybe
                (unexpectedHere "expected a rule event")
                (\(L sp _, cmd) -> pure (L sp cmd))
    _ <- expectWordCI "TO"
    table <- parseName
    whereExpr <- whenWord "WHERE" parseExpr
    _ <- expectWordCI "DO"
    instead <- maybe False ((== "INSTEAD") . snd) <$> matchAnyWordCI ["ALSO", "INSTEAD"]
    action <- evalContT do
        onWord "NOTHING" (pure Nothing)
        lift do
            mt <- peekTok
            case mt of
                Just (L _ TokLParen) ->
                    unexpectedHere "multi-statement CREATE RULE actions are not supported"
                _ -> Just <$> parseStatementHook
    pure (CreateRule name eventTok table whereExpr instead action)

-- This prefix selects only CREATE TRIGGER, not the wider account grammar
-- used by other stored objects. CURRENT_USER is the implicit definer too.
parseTriggerDefiner :: P (Maybe ByteSpan)
parseTriggerDefiner = whenWordTok "DEFINER" \tok -> do
    _ <- expectTok TokEq
    current <- matchWordCI "CURRENT_USER"
    when (isNothing current) $
        peekTok >>= \case
            Just (L sp _) -> throwParse ParseUnsupported sp "only DEFINER = CURRENT_USER is modeled for CREATE TRIGGER"
            Nothing -> unexpectedHere "expected a trigger definer"
    when (isJust current) $
        void (matchTok TokLParen >>= traverse (const (expectTok TokRParen)))
    end <- lastConsumedEnd
    trigger <- wordIsCurrent "TRIGGER"
    unless trigger $
        throwParse ParseUnsupported (locSpan tok) "DEFINER is only modeled for CREATE TRIGGER"
    pure (ByteSpan (spanStart (locSpan tok)) end)

parseMySQLTrigger :: TriggerBodyStyle -> CreateFlags -> Maybe ByteSpan -> P CreateTrigger
parseMySQLTrigger style flags definer = do
    ifNotExists <- whenWordTok "IF" \tok -> do
        when (isJust (cfOrReplace flags)) $
            throwParse ParseUnexpectedToken (locSpan tok) "OR REPLACE and IF NOT EXISTS cannot be combined"
        expectWordsCI ["NOT", "EXISTS"]
    name <- parseName
    timing <- required "expected BEFORE or AFTER" ["BEFORE", "AFTER"]
    event <- parseTriggerEvent style
    rejectExtendedEvent "OR" "multiple OR"
    _ <- expectWordCI "ON"
    table <- parseName
    granularity <- withLocated (expectWordsCI ["FOR", "EACH", "ROW"] $> TriggerForEachRow)
    ordering <- evalContT do
        onWordTok "FOLLOWS" (parseOrder MySQLTriggerFollows)
        onWordTok "PRECEDES" (parseOrder MySQLTriggerPrecedes)
        pure Nothing
    forM_ ordering \_ -> do
        on <- currentHeadWord
        when (maybe False (wordIn ["FOLLOWS", "PRECEDES"]) on) $
            unexpectedHere "expected a trigger body after FOLLOWS/PRECEDES"
    rejectUnmodeled "WHEN" "CREATE TRIGGER ... WHEN is not supported"
    rejectUnmodeled "EXECUTE" "CREATE TRIGGER ... EXECUTE is not supported"
    action <- parseRawTriggerBody
    pure
        CreateTrigger
            { createTriggerName = name
            , createTriggerIfNotExists = isJust ifNotExists
            , createTriggerTiming = Just timing
            , createTriggerEvents = [event]
            , createTriggerTable = table
            , createTriggerGranularity = Just granularity
            , createTriggerWhen = Nothing
            , createTriggerAction = action
            , createTriggerMySQLOptions = Just (MySQLTriggerOptions definer ordering)
            }
    where
        required msg words' =
            matchAnyWordCI words' >>= maybe (unexpectedHere msg) (\(L sp _, raw) -> pure (L sp raw))
        rejectUnmodeled kw msg =
            void $ whenWordTok kw \tok -> throwParse ParseUnsupported (locSpan tok) msg
        rejectExtendedEvent kw form =
            void $ whenWordTok kw \tok ->
                if style == TriggerBodyMariaDB
                    then throwParse ParseUnsupported (locSpan tok) (form <> " trigger events are not modeled")
                    else throwParse ParseUnexpectedToken (locSpan tok) (form <> " is not a MySQL trigger event")
        parseOrder mk tok = do
            nameToken <- currentHeadWord
            -- These adjacent tokens are reserved on both engines. A missing
            -- anchor cannot consume one unquoted; this is not a keyword
            -- table for all identifiers or a validator for the opaque body.
            when
                ( maybe
                    False
                    (wordIn ["SET", "INSERT", "UPDATE", "DELETE", "SELECT", "CREATE", "DROP", "ALTER", "CALL"])
                    nameToken
                )
                $ unexpectedHere "expected an unqualified trigger name after FOLLOWS/PRECEDES"
            anchor <- parseNamePart
            peekTok >>= \case
                Just (L sp TokDot) -> throwParse ParseUnexpectedToken sp "trigger order requires an unqualified name"
                _ -> Just <$> locatedSpanning (locSpan tok) (mk anchor)

parseTriggerEvent :: TriggerBodyStyle -> P (Located CreateTriggerEvent)
parseTriggerEvent style = withLocated $ evalContT do
    onWord "INSERT" (pure CreateTriggerInsert)
    onWord "DELETE" (pure CreateTriggerDelete)
    onWord "UPDATE" do
        columns <- whenWordTok "OF" \tok -> case style of
            TriggerBodySqliteBeginEnd ->
                (:|) <$> sqliteEventColumn <*> manyPrefix (matchTok TokComma) sqliteEventColumn
            TriggerBodyMySQL ->
                throwParse ParseUnexpectedToken (locSpan tok) "UPDATE OF is not a MySQL trigger event"
            _ ->
                throwParse
                    ParseUnsupported
                    (locSpan tok)
                    "UPDATE OF trigger events are not modeled for this dialect"
        pure (maybe CreateTriggerUpdate CreateTriggerUpdateOf columns)
    unless (mysqlFamilyTriggerHeader style) $
        onWordTok "TRUNCATE" \tok -> do
            _ <- requireSupport (objTriggerTruncate . gramObjects) (locSpan tok) "TRUNCATE trigger event"
            pure CreateTriggerTruncate
    lift (unexpectedHere "expected a trigger event")
    where
        sqliteEventColumn =
            peekTok >>= \case
                Just (L sp (TokLiteral LitString raw)) -> advanceTok $> L sp (NamePart raw True)
                Just (L sp (TokWord wt))
                    | isNothing (wordQuote wt) && Set.member (asciiUpperBS (wordRaw wt)) sqliteReservedNameWords ->
                        throwParse ParseUnexpectedToken sp "expected a column name in SQLite UPDATE OF"
                _ -> parseNamePart

parseRawTriggerBody :: P TriggerAction
parseRawTriggerBody = do
    opaque <- parseOpaqueToEnd OpaqueTriggerBody
    when (spanIsEmpty (opaqueBodySpan opaque)) (unexpectedHere "expected a trigger body")
    pure (TriggerRawBody opaque)

parseCreateTrigger :: TriggerBodyStyle -> Maybe ByteSpan -> P CreateTrigger
parseCreateTrigger triggerBody temp = do
    ifNotExists <- if triggerBody == TriggerBodySqliteBeginEnd then parseIfNotExists else pure False
    name <- parseName
    case (triggerBody, temp, locValue name) of
        (TriggerBodySqliteBeginEnd, Just _, Name (_ : _ : _)) ->
            throwParse ParseUnexpectedToken (locSpan name) "a TEMP trigger cannot have a qualified name"
        _ -> pure ()
    timing <-
        matchAnyWordCI ["BEFORE", "AFTER", "INSTEAD"] >>= traverse \(L sp _, tw) -> do
            when (asciiEqCI "INSTEAD" tw) do
                _ <- requireSupport (objTriggerInsteadOf . gramObjects) sp "INSTEAD OF trigger"
                void (expectWordCI "OF")
            pure (L sp tw)
    events <- parseTriggerEvents []
    _ <- expectWordCI "ON"
    table <- parseName
    _ <- whenWordTok "REFERENCING" \tok -> do
        _ <-
            requireSupport (objTriggerReferencing . gramObjects) (locSpan tok) "CREATE TRIGGER ... REFERENCING"
        parseTriggerReferencing
    granularity <- whenWordTok "FOR" \tok -> do
        optionalEach <- asksGrammar (objTriggerOptionalEach . gramObjects)
        if optionalEach
            then void (matchWordCI "EACH")
            else void (expectWordCI "EACH")
        mode <- evalContT do
            onWord "ROW" (pure TriggerForEachRow)
            onWordTok "STATEMENT" \statement ->
                requireSupport (objTriggerForEachStatement . gramObjects) (locSpan statement) "FOR EACH STATEMENT"
                    $> TriggerForEachStatement
            lift (unexpectedHere "expected ROW or STATEMENT")
        locatedSpanning (locSpan tok) mode
    whenExpr <- whenWordTok "WHEN" \tok -> do
        _ <- requireSupport (objTriggerWhen . gramObjects) (locSpan tok) "CREATE TRIGGER ... WHEN"
        reqParen <- asksGrammar (objTriggerWhenRequireParen . gramObjects)
        if reqParen then inParens parseExpr else parseExpr
    mExecute <- matchWordCI "EXECUTE"
    action <- case mExecute of
        Just exTok -> do
            when (triggerBody /= TriggerBodyPgExecute) $
                throwParse ParseUnsupported (locSpan exTok) "CREATE TRIGGER ... EXECUTE is not supported"
            evalContT do
                onWord "FUNCTION" (pure ())
                lift (void (expectWordCI "PROCEDURE"))
            TriggerInvoke <$> parseName <*> parseOptParenList parseExpr
        Nothing -> case triggerBody of
            TriggerBodyPgExecute ->
                unexpectedHere "PostgreSQL triggers require EXECUTE FUNCTION or EXECUTE PROCEDURE"
            TriggerBodySqliteBeginEnd -> do
                startsBegin <- wordIsCurrent "BEGIN"
                unless startsBegin $
                    unexpectedHere "SQLite triggers require a BEGIN ... END body"
                parseRawTriggerBody
            _ -> unexpectedHere "triggers are not supported"
    pure
        CreateTrigger
            { createTriggerName = name
            , createTriggerIfNotExists = ifNotExists
            , createTriggerTiming = timing
            , createTriggerEvents = events
            , createTriggerTable = table
            , createTriggerGranularity = granularity
            , createTriggerWhen = whenExpr
            , createTriggerAction = action
            , createTriggerMySQLOptions = Nothing
            }
    where
        parseTriggerReferencing = do
            _ <-
                matchAnyWordCI ["OLD", "NEW"]
                    >>= maybe (unexpectedHere "expected OLD or NEW after REFERENCING") pure
            _ <- expectWordCI "TABLE"
            _ <- matchWordCI "AS"
            _ <- parseNamePart
            more <- (||) <$> wordIsCurrent "OLD" <*> wordIsCurrent "NEW"
            when more parseTriggerReferencing
        parseTriggerEvents acc = do
            event <- parseTriggerEvent triggerBody
            matchWordCI "OR" >>= \case
                Just orTok -> do
                    _ <-
                        requireSupport
                            (objTriggerMultiEvent . gramObjects)
                            (locSpan orTok)
                            "multiple OR trigger events"
                    parseTriggerEvents (event : acc)
                Nothing -> pure (reverse (event : acc))

data RoutineAcc = RoutineAcc
    { raReturns :: !(Maybe (Located TypeName))
    , raLanguage :: !(Maybe (Located NamePart))
    , raBody :: !(Maybe OpaqueBody)
    }

parseCreateRoutine :: Bool -> P CreateRoutine
parseCreateRoutine isProcedure = do
    name <- parseName
    objGram <- asksGrammar gramObjects
    when (objRoutineRejectReservedName objGram && hasUnquotedReservedRoutineName (locValue name)) $
        throwParse ParseUnexpectedToken (locSpan name) "reserved keyword cannot be used as routine name"
    case objRoutineStyle objGram of
        RoutineClickHouseLambdaStyle -> do
            parseOptionalOnCluster
            _ <- expectWordCI "AS"
            body <- parseOpaqueToEnd OpaqueFunctionBody
            when
                (spanIsEmpty (opaqueBodySpan body))
                (unexpectedHere "expected a ClickHouse function lambda body")
            pure
                CreateRoutine
                    { createRoutineName = name
                    , createRoutineParams = []
                    , createRoutineReturns = Nothing
                    , createRoutineLanguage = Nothing
                    , createRoutineBody = body
                    }
        style -> do
            params <- parseOptionalParenList parseRoutineParam
            RoutineAcc returnsType language mBody <-
                execStateT (parseClauses style) (RoutineAcc Nothing Nothing Nothing)
            when (style == RoutineMySQLFamilyStyle && not isProcedure && isNothing returnsType) $
                unexpectedHere "MySQL/MariaDB CREATE FUNCTION requires RETURNS"
            body <- maybe (unexpectedHere "expected a routine body") pure mBody
            when (spanIsEmpty (opaqueBodySpan body)) (unexpectedHere "expected a routine body")
            let kind = if isProcedure then OpaqueProcedureBody else OpaqueFunctionBody
            pure
                CreateRoutine
                    { createRoutineName = name
                    , createRoutineParams = params
                    , createRoutineReturns = returnsType
                    , createRoutineLanguage = language
                    , createRoutineBody = body {opaqueBodyKind = kind}
                    }
    where
        hasUnquotedReservedRoutineName (Name parts) =
            any
                ( \(L _ (NamePart raw quoted)) ->
                    not quoted && wordIn mysqlReservedRoutineNames raw
                )
                parts
        mysqlReservedRoutineNames =
            [ "VALUES"
            , "SELECT"
            , "FROM"
            , "WHERE"
            , "INSERT"
            , "UPDATE"
            , "DELETE"
            , "TABLE"
            , "ORDER"
            , "GROUP"
            , "HAVING"
            , "JOIN"
            , "UNION"
            , "EXCEPT"
            , "INTERSECT"
            , "CREATE"
            , "DROP"
            , "ALTER"
            , "SET"
            , "INTO"
            , "AS"
            , "ON"
            , "AND"
            , "OR"
            , "NOT"
            , "NULL"
            , "TRUE"
            , "FALSE"
            , "DEFAULT"
            , "CASE"
            , "WHEN"
            , "THEN"
            , "ELSE"
            , "END"
            , "RETURN"
            ]
        parseClauses :: RoutineSyntaxStyle -> StateT RoutineAcc P ()
        parseClauses style =
            lift currentHeadWord >>= \case
                Nothing -> pure ()
                Just w
                    | asciiEqCI "RETURNS" w -> do
                        ty <- lift (expectWordCI "RETURNS" *> parseTypeName)
                        modify' (\s -> s {raReturns = Just ty})
                        parseClauses style
                    | asciiEqCI "LANGUAGE" w -> do
                        lang <- lift (expectWordCI "LANGUAGE" *> parseNamePart)
                        modify' (\s -> s {raLanguage = Just lang})
                        parseClauses style
                    | asciiEqCI "AS" w -> do
                        body' <- lift do
                            asTok <- expectWordCI "AS"
                            when (style /= RoutinePgStyle) $
                                throwParse ParseUnsupported (locSpan asTok) "routine AS body is not supported"
                            parsePostgreSQLRoutineBody
                        modify' (\s -> s {raBody = Just body'})
                        parseClauses style
                    | wordIn ["BEGIN", "DECLARE", "RETURN"] w -> do
                        body <- lift (parseOpaqueToEnd OpaqueFunctionBody)
                        modify' (\s -> s {raBody = Just body})
                    | wordIn ["DETERMINISTIC", "IMMUTABLE", "STABLE", "VOLATILE", "STRICT", "LEAKPROOF", "WINDOW"] w ->
                        lift advanceTok *> parseClauses style
                    | asciiEqCI "SECURITY" w ->
                        lift (expectWordCI "SECURITY" *> matchAnyWordCI ["DEFINER", "INVOKER"]) *> parseClauses style
                    | asciiEqCI "SQL" w ->
                        lift (expectWordsCI ["SQL", "SECURITY"] *> matchAnyWordCI ["DEFINER", "INVOKER"])
                            *> parseClauses style
                    | wordIn ["COST", "ROWS"] w ->
                        lift (advanceTok *> parseExpr) *> parseClauses style
                    | asciiEqCI "PARALLEL" w ->
                        lift (expectWordCI "PARALLEL" *> matchAnyWordCI ["SAFE", "RESTRICTED", "UNSAFE"])
                            *> parseClauses style
                    | asciiEqCI "CALLED" w ->
                        lift (expectWordsCI ["CALLED", "ON", "NULL", "INPUT"]) *> parseClauses style
                    | asciiEqCI "COMMENT" w ->
                        lift (expectWordCI "COMMENT" *> parseExpr) *> parseClauses style
                    | otherwise -> lift (unexpectedHere "expected a routine clause")

        parsePostgreSQLRoutineBody =
            peekTok >>= \case
                Just (L sp (TokLiteral kind _))
                    | kind /= LitNumber -> do
                        _ <- advanceTok
                        extraEnd <- whenTok TokComma do
                            peekTok >>= \case
                                Just (L sp2 (TokLiteral kind2 _))
                                    | kind2 /= LitNumber -> advanceTok $> sp2
                                _ -> unexpectedHere "expected a link symbol literal after ',' in AS"
                        pure (OpaqueBody (maybe sp (mergeSpan sp) extraEnd) OpaqueFunctionBody)
                _ -> unexpectedHere "expected a string or dollar-quoted routine body after AS"

parseRoutineParam :: P (Located RoutineParam)
parseRoutineParam = withLocated do
    mode <- fmap (\(L sp _, w) -> L sp w) <$> matchAnyWordCI ["IN", "OUT", "INOUT", "VARIADIC"]
    allowedModes <- asksGrammar (objRoutineParamModes . gramObjects)
    traverse_
        ( \(L mSp mRaw) ->
            unless (Set.null allowedModes || Set.member (asciiUpperBS mRaw) allowedModes) $
                throwParse ParseUnsupported mSp ("routine parameter mode " <> decodeBS mRaw <> " is not supported")
        )
        mode
    mw0 <- currentWord
    mw1 <- wordAt 1
    (mName, typeName) <- case (mw0, mw1) of
        (Just (_, firstWord), Just (_, secondWord))
            | not (isKnownTypeWord firstWord)
            , not (isMultiwordTypeLead firstWord secondWord) ->
                (,) . Just <$> parseNamePart <*> parseTypeName
        _ -> (Nothing,) <$> parseTypeName
    defaultValue <- evalContT do
        onWord "DEFAULT" (Just <$> parseExpr)
        onTok TokEq (Just <$> parseExpr)
        pure Nothing
    pure
        RoutineParam
            { routineParamMode = fmap locValue mode
            , routineParamName = mName
            , routineParamType = typeName
            , routineParamDefault = defaultValue
            }

isMultiwordTypeLead :: ByteString -> ByteString -> Bool
isMultiwordTypeLead firstWord secondWord =
    (asciiEqCI "DOUBLE" firstWord && asciiEqCI "PRECISION" secondWord)
        || (asciiEqCI "CHARACTER" firstWord && asciiEqCI "VARYING" secondWord)

isKnownTypeWord :: ByteString -> Bool
isKnownTypeWord = (`HashSet.member` knownTypeWords) . asciiUpperBS

knownTypeWords :: HashSet.HashSet ByteString
knownTypeWords =
    HashSet.fromList
        [ "INT"
        , "INTEGER"
        , "BIGINT"
        , "SMALLINT"
        , "TINYINT"
        , "MEDIUMINT"
        , "TEXT"
        , "VARCHAR"
        , "NVARCHAR"
        , "CHAR"
        , "CHARACTER"
        , "BOOLEAN"
        , "BOOL"
        , "NUMERIC"
        , "DECIMAL"
        , "REAL"
        , "DOUBLE"
        , "FLOAT"
        , "DATE"
        , "TIME"
        , "TIMESTAMP"
        , "INTERVAL"
        , "JSON"
        , "JSONB"
        , "UUID"
        , "BYTEA"
        , "BLOB"
        , "BINARY"
        , "VARBINARY"
        , "SERIAL"
        , "BIGSERIAL"
        , "SMALLSERIAL"
        , "ARRAY"
        , "MAP"
        , "TUPLE"
        , "NULLABLE"
        , "LOWCARDINALITY"
        , "STRING"
        , "INT64"
        , "UINT64"
        , "FLOAT64"
        , "DATETIME"
        , "DATETIME64"
        , "DECIMAL32"
        , "DECIMAL64"
        , "DECIMAL128"
        , "ENUM8"
        , "ENUM16"
        , "FIXEDSTRING"
        , "IPV4"
        , "IPV6"
        , "VARIANT"
        , "OBJECT"
        , "GEOMETRY"
        ]

parseCreateAggregate :: P CreateAggregate
parseCreateAggregate = do
    name <- parseName
    _ <- expectTok TokLParen
    (star, params) <-
        peekToken >>= \case
            Just TokStar -> advanceTok $> (True, [])
            _ -> (False,) <$> parseOptionalCommaList parseRoutineParam
    _ <- expectTok TokRParen
    options <- parseParenList parseTableOption
    pure
        CreateAggregate
            { createAggregateName = name
            , createAggregateParams = params
            , createAggregateStar = star
            , createAggregateOptions = options
            }

parseCreateVirtualTable :: P CreateVirtualTable
parseCreateVirtualTable = do
    ifNotExists <- parseIfNotExists
    name <- parseName
    _ <- expectWordCI "USING"
    moduleName <- parseName
    args <- parseOptParenList parseVirtualTableArg
    pure (CreateVirtualTable name ifNotExists moduleName args)

parseVirtualTableArg :: P (Located VirtualTableArg)
parseVirtualTableArg = withLocated do
    mw0 <- currentWord
    mw1 <- wordAt 1
    case (mw0, mw1) of
        (Just _, Just _) -> VirtualTableColumn <$> parseColumnDef
        _ -> VirtualTableExpression <$> parseExpr

-- | Table-reference helpers: joins, sampling, index hints, and ROWS FROM.
module Occam.Frontend.Parser.Query.Table (
    nonEmptyList,
    parseArrayJoinItems,
    parseClickHouseJoinOperator,
    parseJoinConstraint,
    parseJoinKind,
    parseMySQLIndexHint,
    parseRowsFrom,
    parseRowsFromAlias,
    parseSqliteIndexHint,
    parseSystemTime,
    parseSystemTimePoint,
    parseTableOrdinality,
    parseTableSample,
    requireModifierName,
    rowsFromItems,
    startsMySQLIndexHint,
    TableSourceMode (..),
) where

import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Data.Functor (($>))
import Data.HashSet qualified as HashSet
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Parser.Query.Select (parseDuckDBSampleSpec, startsUsingSample)
import Occam.Frontend.Span (ByteSpan (..), Located (..), mergeSpan)
import Occam.Parser.Grammar (
    GrammarProfile (..),
    QueryGrammar (..),
    TableSampleStyle (..),
 )

{- | Function suffix before its alias; unrelated WITH clauses stay with
the surrounding statement (for instance CREATE TABLE AS ... WITH DATA).
-}
parseTableOrdinality :: Located TableSource -> P (Maybe ByteSpan)
parseTableOrdinality source = do
    starts <- (&&) <$> wordIsCurrent "WITH" <*> wordIsAt 1 "ORDINALITY"
    if starts
        then do
            start <- expectWordCI "WITH"
            end <- expectWordCI "ORDINALITY"
            let sp = mergeSpan (locSpan start) (locSpan end)
            _ <- requireSupport (qryTableFunctionOrdinality . gramQuery) sp "WITH ORDINALITY"
            unless (isFunction (locValue source)) $
                throwParse ParseUnexpectedToken sp "WITH ORDINALITY requires a table function"
            pure (Just sp)
        else pure Nothing
    where
        isFunction = \case
            TableSourceFunction _ -> True
            TableSourceRowsFrom _ -> True
            TableSourceLateral inner -> isFunction (locValue inner)
            _ -> False

{- | MariaDB puts the temporal selector after PARTITION and before alias
or legacy index hints. A named view or a derived SELECT may expose history.
-}
parseSystemTime :: Located TableSource -> P (Maybe (Located MariaDBSystemTime))
parseSystemTime source = do
    temporal <- (&&) <$> wordIsCurrent "FOR" <*> wordIsAt 1 "SYSTEM_TIME"
    if not temporal
        then pure Nothing
        else do
            start <- expectWordCI "FOR"
            _ <- expectWordCI "SYSTEM_TIME"
            _ <- requireSupport (qryMariaDBSystemTime . gramQuery) (locSpan start) "FOR SYSTEM_TIME"
            case locValue source of
                TableSourceName _ -> pure ()
                TableSourceSubquery _ -> pure ()
                _ ->
                    throwParse
                        ParseUnexpectedToken
                        (locSpan start)
                        "FOR SYSTEM_TIME requires a named or derived query source"
            selector <- evalContT do
                onWord "AS" (expectWordCI "OF" *> (SystemTimeAsOf <$> parseSystemTimePoint))
                onWord "ALL" (pure SystemTimeAll)
                onWord
                    "FROM"
                    (SystemTimeFromTo <$> parseSystemTimePoint <*> (expectWordCI "TO" *> parseSystemTimePoint))
                onWord
                    "BETWEEN"
                    (SystemTimeBetween <$> parseSystemTimePoint <*> (expectWordCI "AND" *> parseSystemTimePoint))
                lift (unexpectedHere "expected AS OF, ALL, FROM or BETWEEN after FOR SYSTEM_TIME")
            Just <$> locatedSpanning (locSpan start) selector

parseSystemTimePoint :: P (Located SystemTimePoint)
parseSystemTimePoint = withLocated do
    unit <- evalContT do
        onWordTok "TIMESTAMP" (\tok -> pure (Just (L (locSpan tok) SystemTimeTimestamp)))
        onWordTok "TRANSACTION" (\tok -> pure (Just (L (locSpan tok) SystemTimeTransaction)))
        pure Nothing
    SystemTimePoint unit <$> parseBitExpr

requireModifierName :: Located TableSource -> SpannedToken -> P ()
requireModifierName source tok =
    case locValue source of
        TableSourceName _ -> pure ()
        _ ->
            throwParse ParseUnexpectedToken (locSpan tok) "MySQL table modifiers require a named table factor"

startsMySQLIndexHint :: P Bool
startsMySQLIndexHint = maybe False (wordIn ["USE", "FORCE", "IGNORE"]) <$> currentHeadWord

parseMySQLIndexHint :: Located TableSource -> P (Located MySQLIndexHint)
parseMySQLIndexHint source = withLocated do
    (tok, action) <- evalContT do
        onWordTok "USE" \tok -> pure (tok, MySQLUseIndex)
        onWordTok "FORCE" \tok -> pure (tok, MySQLForceIndex)
        onWordTok "IGNORE" \tok -> pure (tok, MySQLIgnoreIndex)
        lift (unexpectedHere "expected USE, FORCE, or IGNORE")
    requireModifierName source tok
    indexWord <- matchAnyWordCI ["INDEX", "KEY"]
    when (isNothing indexWord) (unexpectedHere "expected INDEX or KEY in index hint")
    scope <- whenWordTok "FOR" \start -> do
        kind <- evalContT do
            onWord "JOIN" (pure MySQLIndexJoin)
            onWord "ORDER" (expectWordCI "BY" $> MySQLIndexOrder)
            onWord "GROUP" (expectWordCI "BY" $> MySQLIndexGroup)
            lift (unexpectedHere "expected JOIN, ORDER BY, or GROUP BY in index hint")
        locatedSpanning (locSpan start) kind
    names <-
        if action == MySQLUseIndex
            then parseOptionalParenList parseNamePart
            else parseParenList parseNamePart
    pure (MySQLIndexHint action scope names)

-- | SQLite's required access path, following the table's optional alias.
parseSqliteIndexHint :: P (Maybe (Located SqliteIndexHint))
parseSqliteIndexHint = do
    enabled <- allowSupport (qryIndexedBy . gramQuery)
    if enabled
        then evalContT do
            onWordTok "INDEXED" \tok -> do
                name <- expectWordCI "BY" *> parseNamePart
                Just <$> locatedSpanning (locSpan tok) (IndexedBy name)
            onWordTok "NOT" \tok ->
                expectWordCI "INDEXED" *> (Just <$> locatedSpanning (locSpan tok) NotIndexed)
            pure Nothing
        else pure Nothing

parseTableSample ::
    TableSampleStyle -> Located TableSource -> Maybe (Located Alias) -> P (Maybe (Located TableSample))
parseTableSample style source alias = case style of
    TableSamplePostgreSQL -> whenWordTok "TABLESAMPLE" \tok -> do
        case locValue source of
            TableSourceName _ -> pure ()
            _ -> throwParse ParseUnexpectedToken (locSpan tok) "TABLESAMPLE requires a named relation"
        method <- parseName
        args <- parseParenList parseExpr
        seed <- whenWord "REPEATABLE" (inParens parseExpr)
        locatedSpanning (locSpan tok) (PostgreSQLTableSample method args seed)
    TableSampleDuckDB -> parseDuckDBSample
    TableSampleClickHouse -> parseClickHouseSample
    TableSampleNone -> whenWordTok "TABLESAMPLE" \tok ->
        throwParse ParseUnsupported (locSpan tok) "TABLESAMPLE is not supported in this dialect"
    where
        parseDuckDBSample = whenWordTok "TABLESAMPLE" \tok -> do
            case locValue source of
                TableSourceParens _ -> invalidSource tok
                TableSourceLateral _ -> invalidSource tok
                TableSourceUnpivot {} -> invalidSource tok
                TableSourceSimplifiedPivot {} -> invalidSource tok
                TableSourceFixedPivot {} -> invalidSource tok
                TableSourceValues _ | isNothing alias -> invalidSource tok
                _ -> pure ()
            sample <- parseDuckDBSampleSpec
            locatedSpanning (locSpan tok) (DuckDBTableSample sample)
        invalidSource tok =
            throwParse
                ParseUnexpectedToken
                (locSpan tok)
                "TABLESAMPLE is not allowed on this DuckDB table source"

        parseClickHouseSample = whenWordTok "SAMPLE" \tok -> do
            amount <- parseExpr
            offset <- whenWord "OFFSET" parseExpr
            locatedSpanning
                (locSpan tok)
                (ClickHouseSample amount offset)

-- ClickHouse allows one explicit strictness before or after the direction,
-- followed by OUTER where applicable. Do not silently overwrite an earlier
-- strictness even though some native builds accept both positions at once.
parseClickHouseJoinOperator :: P (Bool, Bool, Maybe (Located JoinStrictness), JoinKind)
parseClickHouseJoinOperator = do
    void $ whenWordTok "LOCAL" \tok ->
        throwParse ParseUnsupported (locSpan tok) "ClickHouse explicit LOCAL JOIN is not modeled"
    global <- matchWordCI "GLOBAL"
    natural <- matchWordCI "NATURAL"
    before <- parseStrictness
    direction <- parseDirection
    array <- if direction `elem` [Nothing, Just JoinLeft] then matchWordCI "ARRAY" else pure Nothing
    let isNatural = isJust natural
        isGlobal = isJust global
    case array of
        Just tok -> do
            forM_ global \g -> throwParse ParseUnsupported (locSpan g) "GLOBAL ARRAY JOIN is not supported"
            forM_ natural \_ -> throwParse ParseUnexpectedToken (locSpan tok) "NATURAL ARRAY JOIN is not allowed"
            forM_ before \s ->
                throwParse ParseUnexpectedToken (locSpan s) "ARRAY JOIN does not support join strictness"
            _ <- expectWordCI "JOIN"
            pure (False, False, Nothing, JoinArray (direction == Just JoinLeft))
        Nothing -> do
            after <- if isJust direction then parseStrictness else pure Nothing
            when (isJust before) $ forM_ after \s ->
                throwParse ParseUnsupported (locSpan s) "specify ClickHouse JOIN strictness only once"
            let strictness = before <|> after
                kind = fromMaybe (implicitDirection (locValue <$> strictness)) direction
            when (kind == JoinPaste) $
                forM_ natural \tok ->
                    throwParse ParseUnexpectedToken (locSpan tok) "PASTE JOIN does not accept NATURAL"
            forM_ strictness \(L sp s) -> do
                when isNatural $
                    throwParse ParseUnexpectedToken sp "NATURAL JOIN does not support join strictness"
                when (kind == JoinCross) $
                    throwParse ParseUnexpectedToken sp "CROSS JOIN does not support join strictness"
                when (kind == JoinPaste) $
                    throwParse ParseUnexpectedToken sp "PASTE JOIN does not support join strictness"
                when (s `elem` [JoinStrictSemi, JoinStrictAnti] && kind `notElem` [JoinLeft, JoinRight]) $
                    throwParse ParseUnexpectedToken sp "ClickHouse SEMI/ANTI JOIN requires LEFT or RIGHT"
                when (s == JoinStrictAny && kind == JoinFull) $
                    throwParse ParseUnsupported sp "ClickHouse FULL ANY JOIN is not implemented"
                when (s == JoinStrictAsof && kind `notElem` [JoinInner, JoinLeft]) $
                    throwParse ParseUnsupported sp "ClickHouse ASOF JOIN supports only INNER or LEFT"
            when (direction `elem` map Just [JoinLeft, JoinRight, JoinFull]) (void (matchWordCI "OUTER"))
            _ <- expectWordCI "JOIN"
            pure (isNatural, isGlobal, strictness, kind)
    where
        implicitDirection = \case
            Just JoinStrictSemi -> JoinLeft
            Just JoinStrictAnti -> JoinLeft
            _ -> JoinInner
        parseStrictness = evalContT do
            forM_
                [ ("ALL", JoinStrictAll)
                , ("ANY", JoinStrictAny)
                , ("SEMI", JoinStrictSemi)
                , ("ANTI", JoinStrictAnti)
                , ("ASOF", JoinStrictAsof)
                ]
                \(keyword, strictness) ->
                    onWordTok keyword (\tok -> pure (Just (L (locSpan tok) strictness)))
            onWordTok "ONLY" \tok -> throwParse ParseUnsupported (locSpan tok) "ClickHouse ONLY JOIN is not modeled"
            pure Nothing
        parseDirection = evalContT do
            forM_
                [ ("INNER", JoinInner)
                , ("LEFT", JoinLeft)
                , ("RIGHT", JoinRight)
                , ("FULL", JoinFull)
                , ("CROSS", JoinCross)
                , ("PASTE", JoinPaste)
                ]
                \(keyword, kind) -> onWord keyword (pure (Just kind))
            pure Nothing

parseJoinKind :: Bool -> P JoinKind
parseJoinKind natural = evalContT do
    onWord "JOIN" (pure JoinInner)
    onWordTok "STRAIGHT_JOIN" \tok -> do
        _ <- requireSupport (qryJoinStraight . gramQuery) (locSpan tok) "STRAIGHT_JOIN"
        when natural $
            void (requireSupport (qryJoinNaturalStraight . gramQuery) (locSpan tok) "NATURAL STRAIGHT_JOIN")
        pure JoinStraight
    onWord "INNER" (expectWordCI "JOIN" $> JoinInner)
    forM_ [("SEMI", JoinSemi), ("ANTI", JoinAnti)] \(keyword, kind) ->
        onWordTok keyword \tok -> do
            _ <- requireSupport (qryJoinSemiAnti . gramQuery) (locSpan tok) "SEMI/ANTI JOIN"
            expectWordCI "JOIN" $> kind
    onWordTok "LEFT" \tok -> evalContT do
        leftRight <- lift (allowSupport (qryJoinLeftRight . gramQuery))
        when leftRight $
            onWord "RIGHT" do
                -- SQLite's documented spelling is FULL, with at most
                -- three modifiers (NATURAL and OUTER cannot both fit).
                unless natural (void (matchWordCI "OUTER"))
                expectWordCI "JOIN" $> JoinFull
        onWord "ARRAY" do
            _ <- requireSupport (qryJoinArray . gramQuery) (locSpan tok) "LEFT ARRAY JOIN"
            expectWordCI "JOIN" $> JoinArray True
        lift (matchWordCI "OUTER" *> expectWordCI "JOIN" $> JoinLeft)
    onWord "RIGHT" (matchWordCI "OUTER" *> expectWordCI "JOIN" $> JoinRight)
    onWordTok "FULL" \tok -> do
        _ <- requireSupport (qryJoinFull . gramQuery) (locSpan tok) "FULL JOIN"
        matchWordCI "OUTER" *> expectWordCI "JOIN" $> JoinFull
    onWord "CROSS" (expectWordCI "JOIN" $> JoinCross)
    onWordTok "POSITIONAL" \tok -> do
        _ <- requireSupport (qryJoinPositional . gramQuery) (locSpan tok) "POSITIONAL JOIN"
        expectWordCI "JOIN" $> JoinPositional
    onWordTok "ARRAY" \tok -> do
        _ <- requireSupport (qryJoinArray . gramQuery) (locSpan tok) "ARRAY JOIN"
        expectWordCI "JOIN" $> JoinArray False
    onWordTok "ASOF" \tok -> do
        _ <- requireSupport (qryJoinAsof . gramQuery) (locSpan tok) "ASOF JOIN"
        when natural $
            throwParse ParseUnexpectedToken (locSpan tok) "DuckDB ASOF JOIN does not accept NATURAL"
        parseDuckDBAsofKind
    lift (expectWordCI "JOIN" >>= (`unexpectedUnsupported` "expected JOIN"))

parseDuckDBAsofKind :: P JoinKind
parseDuckDBAsofKind = evalContT do
    onWord "JOIN" (pure (JoinAsof AsofInner))
    onWord "INNER" (expectWordCI "JOIN" $> JoinAsof AsofInner)
    forM_ [("LEFT", AsofLeft), ("RIGHT", AsofRight)] \(keyword, direction) ->
        onWord keyword (matchWordCI "OUTER" *> expectWordCI "JOIN" $> JoinAsof direction)
    forM_ ["FULL", "SEMI", "ANTI"] \keyword ->
        onWordTok keyword \tok ->
            throwParse ParseUnsupported (locSpan tok) "this DuckDB ASOF JOIN direction is not modeled"
    lift (unexpectedHere "expected ASOF JOIN direction or JOIN")

parseArrayJoinItems :: Bool -> P [Located ArrayJoinItem]
parseArrayJoinItems _ = parseCommaSeparated parseArrayJoinItem

parseArrayJoinItem :: P (Located ArrayJoinItem)
parseArrayJoinItem = withLocated do
    expr <- parseExpr
    alias <- evalContT do
        onWord "AS" (Just <$> parseNamePart)
        lift do
            mt <- peekTok
            startsBare <- tokenStartsBareAliasP mt
            if startsBare then Just <$> parseNamePart else pure Nothing
    pure (ArrayJoinItem expr alias)

parseJoinConstraint :: P (Maybe JoinConstraint)
parseJoinConstraint = evalContT do
    onWord "ON" (Just . JoinOn <$> parseExpr)
    sample <- lift startsUsingSample
    unless sample $
        onWord "USING" (Just . JoinUsing <$> parseParenList parseNamePart)
    pure Nothing

data TableSourceMode = OrdinaryTableSource | PrefixAliasSource | QueryOrFunctionSource
    deriving (Eq)

-- | A ROWS FROM token pair selects this production, not a table named ROWS.
parseRowsFrom :: P (Located TableSource)
parseRowsFrom = withLocated do
    rows <- expectWordCI "ROWS"
    _ <- requireSupport (qryRowsFrom . gramQuery) (locSpan rows) "ROWS FROM table source"
    _ <- expectWordCI "FROM"
    TableSourceRowsFrom <$> inParens (nonEmptyList parseItem)
    where
        parseItem = withLocated do
            name <- parseName
            case nameParts (locValue name) of
                [L sp (NamePart raw False)]
                    | wordIn ["CAST", "COLLATION", "EXTRACT", "OVERLAY", "POSITION", "SUBSTRING", "TRIM", "TREAT"] raw ->
                        throwParse ParseUnsupported sp "SQL special expressions in ROWS FROM are not modeled"
                first : _ -> rejectReservedRowsFromName first
                [] -> pure ()
            call <- parseFunctionApplication name
            definition <- whenWordTok "AS" \tok ->
                locatedSpanning (locSpan tok) =<< inParens (nonEmptyList parseRecordColumn)
            pure (RowsFromItem call definition)

rowsFromItems :: TableSource -> Maybe (NonEmpty (Located RowsFromItem))
rowsFromItems = \case
    TableSourceRowsFrom items -> Just items
    TableSourceLateral (L _ inner) -> rowsFromItems inner
    _ -> Nothing

{- | A plain output-name list and a typed RECORD list have one name in
common. A comma/close selects the name list; a type selects RECORD.
This is a committed choice, not backtracking through either grammar.
-}
parseRowsFromAlias ::
    NonEmpty (Located RowsFromItem) ->
    Maybe ByteSpan ->
    P (Maybe (Located Alias), Maybe (Located (NonEmpty (Located FunctionRecordColumn))))
parseRowsFromAlias items ordinal = do
    unnamed <- (&&) <$> wordIsCurrent "AS" <*> ((== Just TokLParen) . fmap locValue <$> peekTokAt 1)
    if unnamed
        then do
            _ <- expectWordCI "AS"
            open <- expectTok TokLParen
            definitions <- nonEmptyList parseRecordColumn
            completeDefinition open Nothing definitions
        else
            parseOptionalAlias False >>= \case
                Nothing -> pure (Nothing, Nothing)
                alias@(Just a) -> do
                    rejectReservedRowsFromName (aliasName (locValue a))
                    matchTok TokLParen >>= \case
                        Nothing -> pure (alias, Nothing)
                        Just open -> do
                            first <- parseRowsFromNamePart
                            next <- peekToken
                            if next `elem` [Just TokComma, Just TokRParen]
                                then do
                                    rest <- manyWhile atComma (advanceTok *> parseRowsFromNamePart)
                                    _ <- expectTok TokRParen
                                    amended <- locatedSpanning (locSpan a) ((locValue a) {aliasColumns = first : rest})
                                    pure (Just amended, Nothing)
                                else do
                                    headDef <- locatedSpanning (locSpan first) =<< parseRecordColumnTail first
                                    tailDefs <- manyWhile atComma (advanceTok *> parseRecordColumn)
                                    completeDefinition open alias (headDef :| tailDefs)
    where
        completeDefinition open alias definitions = do
            _ <- expectTok TokRParen
            let firstSpan = case definitions of L sp _ :| _ -> sp
                incompatible = throwParse ParseUnexpectedToken firstSpan
            case items of
                L _ child :| [] -> do
                    when (isJust (rowsFromDefinition child)) $
                        incompatible "ROWS FROM function already has a RECORD column definition"
                    when (isJust ordinal) $
                        incompatible "WITH ORDINALITY requires RECORD definitions inside ROWS FROM"
                _ -> incompatible "put each RECORD definition inside the multi-function ROWS FROM list"
            typed <- locatedSpanning (locSpan open) definitions
            pure (alias, Just typed)

parseRecordColumn :: P (Located FunctionRecordColumn)
parseRecordColumn = withLocated (parseRowsFromNamePart >>= parseRecordColumnTail)

parseRecordColumnTail :: Located NamePart -> P FunctionRecordColumn
parseRecordColumnTail name =
    FunctionRecordColumn name <$> parseTypeNameBeforeCollation <*> whenWord "COLLATE" parseName

parseRowsFromNamePart :: P (Located NamePart)
parseRowsFromNamePart = do
    name <- parseNamePart
    rejectReservedRowsFromName name
    pure name

rejectReservedRowsFromName :: Located NamePart -> P ()
rejectReservedRowsFromName (L sp (NamePart raw quoted)) =
    when (not quoted && HashSet.member (asciiUpperBS raw) pgReservedKeywords) $
        throwParse ParseUnexpectedToken sp "reserved keyword is not a bare ROWS FROM identifier"

nonEmptyList :: P a -> P (NonEmpty a)
nonEmptyList item = (:|) <$> item <*> manyWhile atComma (advanceTok *> item)

atComma :: P Bool
atComma = (== Just TokComma) <$> peekToken

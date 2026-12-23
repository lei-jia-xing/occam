-- | SELECT-list, GROUP BY, window, USING SAMPLE, and SELECT INTO parsers.
module Occam.Frontend.Parser.Query.Select (
    parseDuckDBSampleSpec,
    parsePrefixAlias,
    parseProjection,
    parseSelectCoreTail,
    parseSelectInto,
    parseSelectItem,
    startsUsingSample,
) where

import Control.Monad (unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Control.Monad.Trans.State.Strict (gets)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isDigit)
import Data.Either (partitionEithers)
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text qualified as T
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Context (clickHouseColumnMatcher, unquoteNamePart)
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.Expr
import Occam.Frontend.Span (Located (..), mergeSpan)
import Occam.Parser.Grammar (
    ExprGrammar (..),
    GrammarProfile (..),
    GroupByModifierStyle (..),
    QueryGrammar (..),
    SelectIntoMode (..),
    SelectTrailingCommaRule (..),
    StarModifierStyle (..),
    Support,
    isSupported,
 )

parseGroupByClause :: P GroupByClause
parseGroupByClause = do
    grammar <- asksGrammar gramQuery
    let style = qryGroupByModifierStyle grammar
    prefixRollup <-
        if style == GroupByMySQLRollup then groupingKeywordBeforeParen "ROLLUP" else pure False
    if prefixRollup
        then do
            tok <- expectWordCI "ROLLUP"
            items <- parseParenList (parseGroupByItem style)
            hasSuffix <- isJust <$> peekGroupByModifier
            when hasSuffix $
                unexpectedHere "ROLLUP(...) is a complete GROUP BY clause without WITH modifiers"
            pure
                ( GroupByClause
                    (GroupByExpressions Nothing items)
                    (Just (L (locSpan tok) GroupByPrefixRollup))
                    Nothing
                )
        else do
            keys <- parseGroupByKeys style (qryGroupByQuantifier grammar)
            parseGroupByModifiers style (GroupByClause keys Nothing Nothing)

parseGroupByKeys :: GroupByModifierStyle -> Support -> P GroupByKeys
parseGroupByKeys style quantifierSupport =
    if isSupported quantifierSupport
        then do
            quantifier <- evalContT do
                onWordTok "ALL" (\tok -> pure (Just (L (locSpan tok) GroupByKeepDuplicates)))
                onWordTok "DISTINCT" (\tok -> pure (Just (L (locSpan tok) GroupByDropDuplicates)))
                pure Nothing
            when (isJust quantifier) do
                word <- currentHeadWord
                when (maybe False (\w -> isSelectClauseWord w || wordIn ["ALL", "DISTINCT"] w) word) $
                    unexpectedHere "expected a grouping expression after the quantifier"
            GroupByExpressions quantifier <$> parseCommaSeparated (parseGroupByItem style)
        else evalContT do
            onWordTok "ALL" \tok -> do
                _ <- requireSupport (qryGroupByAll . gramQuery) (locSpan tok) "standalone GROUP BY ALL"
                pure GroupByAllProjection
            lift (GroupByExpressions Nothing <$> parseCommaSeparated (parseGroupByItem style))

data GroupByModifier
    = ExpandGroups !GroupByExpansion
    | IncludeTotals
    deriving (Eq)

parseGroupByModifiers :: GroupByModifierStyle -> GroupByClause -> P GroupByClause
parseGroupByModifiers style = go
    where
        go clause =
            peekGroupByModifier >>= \case
                Nothing -> pure clause
                Just modifier -> do
                    withTok <- expectWordCI "WITH"
                    let start = locSpan withTok
                    unless (supportsModifier modifier) $
                        throwParse
                            ParseUnsupported
                            start
                            ( if style == GroupByNoModifiers
                                then "GROUP BY WITH ROLLUP, CUBE, or TOTALS is not supported in this dialect"
                                else "this GROUP BY WITH modifier is not supported in this dialect"
                            )
                    end <- locSpan <$> advanceTok
                    let suffixSpan = mergeSpan start end
                        keys = case groupByKeys clause of
                            GroupByAllProjection -> []
                            GroupByExpressions _ items -> items
                    next <- case modifier of
                        IncludeTotals -> do
                            when (isJust (groupByTotals clause)) $
                                throwParse ParseUnexpectedToken start "duplicate GROUP BY WITH TOTALS"
                            when (any isGroupingSets keys) $
                                throwParse ParseUnsupported start "WITH TOTALS cannot be combined with GROUPING SETS"
                            pure clause {groupByTotals = Just suffixSpan}
                        ExpandGroups expansion -> do
                            when ((locValue <$> groupByExpansion clause) == Just expansion) $
                                throwParse ParseUnexpectedToken start "duplicate GROUP BY expansion"
                            when (isJust (groupByExpansion clause) || any isGroupingConstruct keys) $
                                throwParse
                                    ParseUnsupported
                                    start
                                    "WITH ROLLUP or CUBE cannot be combined with another grouping expansion"
                            pure clause {groupByExpansion = Just (L suffixSpan expansion)}
                    go next

        supportsModifier modifier = case style of
            GroupByNoModifiers -> False
            GroupByMySQLRollup -> modifier == ExpandGroups GroupByWithRollup
            GroupByMariaDBRollup -> modifier == ExpandGroups GroupByWithRollup
            GroupByClickHouseModifiers -> True

        isGroupingSets (L _ (GroupByGroupingSets _)) = True
        isGroupingSets _ = False
        isGroupingConstruct (L _ item) = case item of
            GroupByGroupingSets _ -> True
            GroupByRollup _ -> True
            GroupByCube _ -> True
            _ -> False

-- Only these keyword pairs belong to grouping; leave other WITHs to their
-- enclosing grammar (e.g. CREATE TABLE ... AS SELECT ... WITH NO DATA).
peekGroupByModifier :: P (Maybe GroupByModifier)
peekGroupByModifier = do
    with <- wordIsCurrent "WITH"
    next <- peekTokAt 1
    pure $ case next >>= headWordOf . locValue of
        Just word
            | with && asciiEqCI word "ROLLUP" -> Just (ExpandGroups GroupByWithRollup)
            | with && asciiEqCI word "CUBE" -> Just (ExpandGroups GroupByWithCube)
            | with && asciiEqCI word "TOTALS" -> Just IncludeTotals
        _ -> Nothing

parseGroupByItem :: GroupByModifierStyle -> P (Located GroupByItem)
parseGroupByItem style = do
    isGroupingSets <- (&&) <$> wordIsCurrent "GROUPING" <*> wordIsAt 1 "SETS"
    isRollup <- groupingKeywordBeforeParen "ROLLUP"
    isCube <- groupingKeywordBeforeParen "CUBE"
    if isGroupingSets || isRollup || isCube
        then evalContT do
            onWordTok "GROUPING" \tok -> do
                _ <- expectWordCI "SETS"
                groupingConstruct tok "GROUPING SETS" GroupByGroupingSets
            onWordTok "ROLLUP" \tok -> groupingConstruct tok "ROLLUP" GroupByRollup
            onWordTok "CUBE" \tok -> groupingConstruct tok "CUBE" GroupByCube
            lift (unexpectedHere "expected GROUPING SETS, ROLLUP, or CUBE")
        else do
            expr <- parseExpr
            case style of
                GroupByMySQLRollup -> mysqlFamilyKey expr
                GroupByMariaDBRollup -> do
                    mk <- currentSpan
                    parseSortDirection >>= \case
                        Just dir -> do
                            _ <- mysqlFamilyKey expr
                            locatedSpanning (locSpan expr) (GroupByDirected expr (L mk dir))
                        Nothing -> mysqlFamilyKey expr
                _ -> pure (groupByItemFromExpr expr)
    where
        groupingConstruct tok what ctor = do
            _ <- requireSupport (qryGroupingSetsCubeRollup . gramQuery) (locSpan tok) what
            items <- parseParenList (parseGroupByItem style)
            locatedSpanning (locSpan tok) (ctor items)

        mysqlFamilyKey expr = case groupByItemFromExpr expr of
            L sp (GroupByParens []) -> throwParse ParseUnexpectedToken sp "expected a grouping expression"
            item -> pure item

groupingKeywordBeforeParen :: ByteString -> P Bool
groupingKeywordBeforeParen keyword = do
    current <- wordIsCurrent keyword
    mnext <- peekTokAt 1
    pure (current && maybe False ((== TokLParen) . locValue) mnext)

{- | Normalise parenthesised expressions into structural grouping sets so
@()@ and @(a, b)@ survive as grouping constructs rather than expression
wrappers.
-}
groupByItemFromExpr :: Located Expr -> Located GroupByItem
groupByItemFromExpr expr =
    case locValue expr of
        ExprParen inner -> L (locSpan expr) (GroupByParens [groupByItemFromExpr inner])
        ExprTuple items -> L (locSpan expr) (GroupByParens (map groupByItemFromExpr items))
        _ -> L (locSpan expr) (GroupByExpr expr)

parseProjection :: P (SelectQuantifier, [Located MySQLSelectModifier], [Located SelectItem])
parseProjection = do
    mysqlOptions <- allowSupport (qryMySQLSelectModifiers . gramQuery)
    (quantifier, modifiers) <-
        if mysqlOptions then parseMySQLSelectModifiers else (,[]) <$> parseSelectQuantifier
    items <- parseSelectItems quantifier
    pure (quantifier, modifiers, items)

-- Both servers parse an option list, not the display order in the manuals.
-- Same-policy repetitions are legal; only ALL versus DISTINCT conflicts.
parseMySQLSelectModifiers :: P (SelectQuantifier, [Located MySQLSelectModifier])
parseMySQLSelectModifiers = go SelectDefault []
    where
        go quantifier acc =
            peekTok >>= \case
                Just (L sp tok)
                    | Just name <- headWordOf tok
                    , Just (modifier, policy) <- option name -> do
                        _ <- advanceTok
                        let next = fromMaybe quantifier policy
                        when (quantifier /= SelectDefault && quantifier /= next) $
                            throwParse ParseUnexpectedToken sp "ALL and DISTINCT cannot be combined in SELECT"
                        go next (L sp modifier : acc)
                Just (L sp tok)
                    | quantifier == SelectDistinct
                    , Just name <- headWordOf tok
                    , asciiEqCI "ON" name ->
                        throwParse ParseUnsupported sp "DISTINCT ON is not supported in MySQL-family SELECT"
                _ -> pure (quantifier, reverse acc)
        option name
            | asciiEqCI "ALL" name = Just (MySQLSelectAll, Just SelectAll)
            | asciiEqCI "DISTINCT" name = Just (MySQLSelectDistinct, Just SelectDistinct)
            | asciiEqCI "DISTINCTROW" name = Just (MySQLSelectDistinctRow, Just SelectDistinct)
            | asciiEqCI "STRAIGHT_JOIN" name = Just (MySQLSelectStraightJoin, Nothing)
            | asciiEqCI "SQL_CALC_FOUND_ROWS" name = Just (MySQLSelectCalcFoundRows, Nothing)
            | otherwise = Nothing

parseSelectCoreTail ::
    SelectQuantifier ->
    [Located MySQLSelectModifier] ->
    [Located SelectItem] ->
    Maybe (Located SelectInto) ->
    Maybe FromClause ->
    P SelectCore
parseSelectCoreTail quantifier modifiers items into fromClause = do
    prewhereExpr <- whenWordTok "PREWHERE" \tok ->
        requireSupport (qryPrewhere . gramQuery) (locSpan tok) "PREWHERE"
            *> (parseExpr >>= locatedSpanning (locSpan tok))
    whereExpr <- whenWord "WHERE" parseExpr
    groupBy <- whenWord "GROUP" (expectWordCI "BY" *> withLocated parseGroupByClause)
    havingExpr <- whenWord "HAVING" parseExpr
    windows <- fromMaybe [] <$> whenWord "WINDOW" (parseCommaSeparated parseWindowDef)
    qualifyExpr <- whenWordTok "QUALIFY" \tok ->
        requireSupport (qryQualify . gramQuery) (locSpan tok) "QUALIFY"
            *> (parseExpr >>= locatedSpanning (locSpan tok))
    sample <- parseUsingSample
    pure
        SelectCore
            { selectQuantifier = quantifier
            , selectMySQLModifiers = modifiers
            , selectItems = items
            , selectInto = into
            , selectFrom = fromClause
            , selectWhere = whereExpr
            , selectPrewhere = prewhereExpr
            , selectGrouping = groupBy
            , selectHaving = havingExpr
            , selectWindows = windows
            , selectQualify = qualifyExpr
            , selectSample = sample
            }

-- | A DuckDB SELECT suffix, distinct from a relation's TABLESAMPLE clause.
startsUsingSample :: P Bool
startsUsingSample = (&&) <$> wordIsCurrent "USING" <*> wordIsAt 1 "SAMPLE"

parseUsingSample :: P (Maybe (Located QuerySample))
parseUsingSample = do
    starts <- startsUsingSample
    if not starts
        then pure Nothing
        else whenWordTok "USING" \tok -> do
            _ <- expectWordCI "SAMPLE"
            _ <- requireSupport (qryUsingSample . gramQuery) (locSpan tok) "USING SAMPLE"
            parseDuckDBSampleSpec >>= locatedSpanning (locSpan tok)

-- | DuckDB uses the same tablesample_entry production in both sample clauses.
parseDuckDBSampleSpec :: P QuerySample
parseDuckDBSampleSpec =
    peekToken >>= \case
        Just (TokLiteral LitNumber _) -> do
            size <- withLocated parseSize
            options <- whenTok TokLParen do
                method <- parseMethod
                checkMethod size method
                seed <- whenTok TokComma parseSeed
                _ <- expectTok TokRParen
                pure (method, seed)
            pure (QuerySampleInline size options)
        Just TokLParen -> parseParenthesized Nothing
        _ -> parseMethod >>= parseParenthesized . Just
    where
        parseParenthesized method = do
            size <- inParens (withLocated parseSize)
            traverse_ (checkMethod size) method
            seed <- whenWord "REPEATABLE" (inParens parseSeed)
            pure (QuerySampleParenthesized method size seed)
        checkMethod (L _ (SampleSize _ unit)) (L sp method) =
            when (fmap locValue unit /= Just SamplePercent && method /= SampleReservoir) $
                throwParse ParseUnexpectedToken sp "only RESERVOIR sampling accepts a row count"
        parseSize = do
            amount <-
                parseNumber (\c -> isDigit c || c `elem` ("_.Ee+-" :: String)) "expected a decimal sample size"
            unit <- evalContT do
                onWordTok "PERCENT" (pure . Just . (\t -> L (locSpan t) SamplePercent))
                onWordTok "ROWS" (pure . Just . (\t -> L (locSpan t) SampleRows))
                exitIfJust (matchTok (TokOperator "%")) (pure . Just . (\t -> L (locSpan t) SamplePercent))
                pure Nothing
            pure (SampleSize amount unit)
        parseMethod = do
            L sp part <- parseNamePart
            let at = pure . L sp
            case T.toUpper (unquoteNamePart part) of
                "SYSTEM" -> at SampleSystem
                "BERNOULLI" -> at SampleBernoulli
                "RESERVOIR" -> at SampleReservoir
                _ -> throwParse ParseUnexpectedToken sp "expected SYSTEM, BERNOULLI, or RESERVOIR"
        parseSeed = parseNumber (\c -> isDigit c || c == '_') "expected an unsigned integer sample seed"
        parseNumber charOk msg =
            peekTok >>= \case
                Just (L sp (TokLiteral LitNumber raw))
                    | BSC.all charOk raw -> advanceTok $> L sp raw
                _ -> unexpectedHere msg

-- | Parse a PostgreSQL table destination or a MySQL/MariaDB variable list.
parseSelectInto :: SpannedToken -> P (Located SelectInto)
parseSelectInto tok = do
    subDepth <- gets psSubqueryDepth
    when (subDepth > 0) do
        _ <-
            requireSupport (qrySelectIntoInSubquery . gramQuery) (locSpan tok) "SELECT ... INTO in subqueries"
        pure ()
    mode <- asksGrammar (qrySelectIntoMode . gramQuery)
    destination <- case mode of
        SelectIntoNone ->
            throwParse ParseUnsupported (locSpan tok) "SELECT INTO is not supported"
        SelectIntoVariables -> do
            targets <- parseCommaSeparated parseIntoTarget
            pure $ case partitionEithers targets of
                (userVars, []) -> SelectIntoUserVars userVars
                (_, firstSpVar : _) ->
                    SelectInto (L (locSpan firstSpVar) (Name [firstSpVar])) SelectIntoPersistent False
        SelectIntoTable -> do
            scope <- evalContT do
                onWords ["TEMP", "TEMPORARY"] \_ _ -> pure SelectIntoTemporary
                onWord "UNLOGGED" (pure SelectIntoUnlogged)
                pure SelectIntoPersistent
            tableKeyword <- isJust <$> matchWordCI "TABLE"
            table <- parseName
            pure (SelectInto table scope tableKeyword)
    locatedSpanning (locSpan tok) destination
    where
        parseIntoTarget :: P (Either (Located ByteString) (Located NamePart))
        parseIntoTarget =
            peekTok >>= \case
                Just (L sp (TokUserVar raw)) -> advanceTok $> Left (L sp raw)
                Just mt@(L sp (TokWord wt)) -> do
                    bare <- tokenStartsBareAliasP (Just mt)
                    if isJust (wordQuote wt) || (bare && not (wordIn ["OUTFILE", "DUMPFILE"] (wordRaw wt)))
                        then advanceTok $> Right (L sp (NamePart (wordRaw wt) (isJust (wordQuote wt))))
                        else unexpectedHere "expected a variable in SELECT INTO"
                _ -> unexpectedHere "expected a variable in SELECT INTO"

parseSelectQuantifier :: P SelectQuantifier
parseSelectQuantifier = evalContT do
    onWord "ALL" (pure SelectAll)
    onWord "DISTINCT" $ evalContT do
        onWordTok "ON" \tok -> do
            _ <- requireSupport (qryDistinctOn . gramQuery) (locSpan tok) "DISTINCT ON"
            SelectDistinctOn <$> parseParenList parseExpr
        pure SelectDistinct
    pure SelectDefault

parseSelectItems :: SelectQuantifier -> P [Located SelectItem]
parseSelectItems quantifier = do
    allowEmpty <- allowSupport (qryEmptySelectList . gramQuery)
    mt <- peekTok
    atEnd <- maybe (pure True) isSelectListEnd mt
    atOuterTail <-
        if allowEmpty && not atEnd
            then startsEmptySelectOuterTail
            else pure False
    if atEnd || atOuterTail
        then
            -- PostgreSQL's opt_target_list is used for SELECT and SELECT ALL,
            -- but not after DISTINCT or DISTINCT ON. Never recover a bad item
            -- or a comma by taking the empty-list branch.
            if allowEmpty && (quantifier == SelectDefault || quantifier == SelectAll)
                then pure []
                else unexpectedHere "expected a projection expression"
        else do
            item <- parseSelectItem
            (item :) <$> go (isJust (selectItemAlias (locValue item)))
    where
        go lastHadAlias =
            matchTok TokComma >>= \case
                Nothing -> pure []
                Just _ -> do
                    trailingRule <- asksGrammar (qryTrailingComma . gramQuery)
                    let trailing = case trailingRule of
                            TrailingCommaNever -> False
                            TrailingCommaAlways -> True
                            TrailingCommaUnaliasedOnly -> not lastHadAlias
                    mt <- peekTok
                    listEnd <- maybe (pure False) isSelectListEnd mt
                    if listEnd
                        then
                            if trailing
                                then pure []
                                else unexpectedHere "expected a projection expression"
                        else do
                            item <- parseSelectItem
                            (item :) <$> go (isJust (selectItemAlias (locValue item)))
        isSelectListEnd (L _ TokRParen) = pure True
        isSelectListEnd (L _ tok) = maybe (pure False) isSelectClauseWordP (headWordOf tok)

{- | These PostgreSQL tokens can terminate the query inside an enclosing
CREATE ... AS or INSERT. The enclosing parser must consume and validate
the clause; a standalone SELECT followed by these tokens is still invalid.
-}
startsEmptySelectOuterTail :: P Bool
startsEmptySelectOuterTail = do
    withData <- (&&) <$> wordIsCurrent "WITH" <*> ((||) <$> wordIsAt 1 "DATA" <*> wordIsAt 1 "NO")
    onConflict <- (&&) <$> wordIsCurrent "ON" <*> wordIsAt 1 "CONFLICT"
    returning <- wordIsCurrent "RETURNING"
    pure (withData || onConflict || returning)

isSelectClauseWordP :: ByteString -> P Bool
isSelectClauseWordP w
    | isSelectClauseWord w = pure True
    | otherwise = do
        qry <- asksGrammar gramQuery
        pure $ case asciiUpperBS w of
            "PREWHERE" -> isSupported (qryPrewhere qry)
            "QUALIFY" -> isSupported (qryQualify qry)
            "SETTINGS" -> isSupported (qrySettings qry)
            _ -> False

isSelectClauseWord :: ByteString -> Bool
isSelectClauseWord =
    wordIn
        [ "FROM"
        , "WHERE"
        , "GROUP"
        , "HAVING"
        , "WINDOW"
        , "ORDER"
        , "LIMIT"
        , "OFFSET"
        , "FETCH"
        , "FOR"
        , "UNION"
        , "INTERSECT"
        , "EXCEPT"
        , "INTO"
        ]

-- | Commit only on an identifier followed by a single colon.
parsePrefixAlias :: P (Maybe (Located Alias))
parsePrefixAlias = do
    profile <- asksGrammar (qryPrefixAliasReserved . gramQuery)
    first <- peekToken
    next <- peekTokAt 1
    case (profile, first, locValue <$> next) of
        (Just denied, Just (TokWord wt), Just TokColon) ->
            Just <$> withLocated do
                name <- parseNamePart
                when
                    (wordRaw wt == "\"\"" || (isNothing (wordQuote wt) && Set.member (asciiUpperBS (wordRaw wt)) denied))
                    $ throwParse ParseUnexpectedToken (locSpan name) "invalid DuckDB prefix alias name"
                colon <- expectTok TokColon
                pure (Alias name [] (Just (locSpan colon)))
        _ -> pure Nothing

-- | Parse one projection item with a prefix, AS, or bare alias.
parseSelectItem :: P (Located SelectItem)
parseSelectItem = withLocated do
    prefix <- parsePrefixAlias
    case prefix of
        Just alias -> SelectItem <$> parseExpr <*> pure (Just alias) <*> pure False
        Nothing -> parsePostfixSelectItem

parsePostfixSelectItem :: P SelectItem
parsePostfixSelectItem = do
    expr <- parseExpr
    style <- asksGrammar (exprStarModifiers . gramExpr)
    let allowAlias = style /= StarModifierClickHouseExcept || not (matcherRoot (locValue expr))
    clickhouseFormat <- (&&) <$> allowSupport (qryFormat . gramQuery) <*> wordIsCurrent "FORMAT"
    if clickhouseFormat
        then pure (SelectItem expr Nothing False)
        else evalContT do
            onWord "AS" do
                unless allowAlias (unexpectedHere "ClickHouse column matcher cannot have an alias")
                alias <- parseAlias False
                pure (SelectItem expr (Just alias) True)
            lift do
                alias <- parseOptionalAlias False
                when
                    (not allowAlias && isJust alias)
                    (unexpectedHere "ClickHouse column matcher cannot have an alias")
                pure (SelectItem expr alias False)
    where
        matcherRoot (ExprCall (L _ fn)) = isJust (clickHouseColumnMatcher (locValue (functionName fn)))
        matcherRoot (ExprWildcardModifier (L _ e) _ _ _) = matcherRoot e
        matcherRoot (ExprWildcardApply (L _ e) _ _) = matcherRoot e
        matcherRoot (ExprParen (L _ e)) = matcherRoot e
        matcherRoot _ = False

parseWindowDef :: P (Located WindowDef)
parseWindowDef = withLocated (WindowDef <$> parseNamePart <*> (expectWordCI "AS" *> inParens parseWindowSpec))

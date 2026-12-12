-- | SQL/JSON scalar, aggregate, and @JSON_TABLE@ built-in parsers.
module Occam.Frontend.Parser.SpecialFuncs.Json (
    parseJsonArray,
    parseJsonArrayAgg,
    parseJsonExistsOrQuery,
    parseJsonObject,
    parseJsonObjectAgg,
    parseJsonScalarOrSerialize,
    parseJsonTable,
    parseJsonValue,
    parseOptionalWrapperAndQuotes,
    parsePassingClause,
) where

import Control.Monad (unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Data.Foldable (for_, traverse_)
import Data.Functor (($>))
import Data.Maybe (fromMaybe, isJust, maybeToList)
import Data.Set qualified as Set
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Lexer (Token (..))
import Occam.Frontend.Lexer qualified as Lex
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.SpecialFuncs.Common
import Occam.Frontend.Span (ByteSpan, Located (..))
import Occam.Parser.Grammar (
    BuiltinGrammar (..),
    GrammarProfile (..),
    JsonTableExistsBehaviorStyle (..),
    Support (..),
 )

data JsonBehaviorScope
    = JsonBehaviorAll
    | JsonBehaviorDefaultNullError
    deriving (Eq, Ord, Show)

data JsonBehaviorTarget
    = BehaviorOnEmpty
    | BehaviorOnError
    deriving (Eq, Show)

data JsonBehaviorOrder
    = JsonBehaviorOnlyOnError
    | JsonBehaviorEmptyThenError
    | JsonBehaviorAnyOrder
    deriving (Eq, Show)

parseJsonObject :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonObject cb name startSp = evalContT do
    sqlJsonSup <- lift (asksGrammar (builtinSqlJsonClauses . gramBuiltins))
    when (sqlJsonSup == Unsupported) (earlyExit Nothing)
    saved <- lift savePos
    _ <- lift (expectTok TokLParen)
    isClose <- lift ((== Just TokRParen) <$> peekToken)
    when isClose (lift (fallbackCommaCall cb name False True saved) >>= earlyExit)
    exitIfJust (parseOptionalReturning cb) \ty -> do
        requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_OBJECT clauses"
        _ <- expectTok TokRParen
        Just <$> mkSpecialExpr SpecialJsonObject name [] [ty] [] Nothing Nothing startSp
    lift do
        hasTailStart <- isTailKeywordAhead
        when hasTailStart $
            unexpectedHere "JSON_OBJECT clauses require at least one key-value pair"
        mKey <- matchWordCI "KEY"
        k <- ecExpr cb
        mTok <- peekToken
        hasValWord <- if mTok == Just TokColon || isJust mKey then pure False else wordIsCurrent "VALUE"
        if mTok == Just TokColon || isJust mKey || hasValWord
            then parseStrictKvObject k mTok
            else parseCommaFallbackObject saved
    where
        parseStrictKvObject firstKey mTok = do
            requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_OBJECT clauses"
            firstVal <- parseKvVal mTok
            acc <- parseStrictKvTail [firstVal, firstKey]
            (types, _) <- parseSqlJsonObjectTail cb
            _ <- expectTok TokRParen
            Just <$> mkSpecialExpr SpecialJsonObject name (reverse acc) types [] Nothing Nothing startSp

        parseCommaFallbackObject saved = do
            _ <- whenTok TokComma (parseCommaSeparated (ecExpr cb))
            mEnd <- peekToken
            case mEnd of
                Just TokRParen -> fallbackCommaCall cb name False False saved
                _ -> unexpectedHere "expected valid JSON_OBJECT arguments"

        parseKvVal mTok = case mTok of
            Just TokColon -> advanceTok *> ecExpr cb <* parseOptionalFormatJson
            _ -> expectWordCI "VALUE" *> ecExpr cb <* parseOptionalFormatJson

        parseStrictKvTail acc =
            matchTok TokComma >>= \case
                Nothing -> pure acc
                Just _ -> do
                    _ <- matchWordCI "KEY"
                    k <- ecExpr cb
                    mTok <- peekToken
                    v <- parseKvVal mTok
                    parseStrictKvTail (v : k : acc)

        isTailKeywordAhead =
            ((wordIsCurrent "NULL" ||| wordIsCurrent "ABSENT") &&& wordIsAt 1 "ON")
                ||| ((wordIsCurrent "WITH" ||| wordIsCurrent "WITHOUT") &&& wordIsAt 1 "UNIQUE")

parseSqlJsonObjectTail :: ExprCallbacks -> P ([Located TypeName], Bool)
parseSqlJsonObjectTail cb = do
    mNull <- parseOptionalOnNullClause
    mUnique <- parseOptionalUniqueKeysClause
    mRet <- parseOptionalReturning cb
    pure (maybeToList mRet, mNull || mUnique || isJust mRet)

parseOptionalOnNullClause :: P Bool
parseOptionalOnNullClause = do
    isNullOn <- (wordIsCurrent "NULL" ||| wordIsCurrent "ABSENT") &&& wordIsAt 1 "ON"
    if isNullOn
        then advanceTok *> expectWordCI "ON" *> expectWordCI "NULL" $> True
        else pure False

parseOptionalUniqueKeysClause :: P Bool
parseOptionalUniqueKeysClause = do
    isUnique <- (wordIsCurrent "WITH" ||| wordIsCurrent "WITHOUT") &&& wordIsAt 1 "UNIQUE"
    if isUnique
        then advanceTok *> expectWordCI "UNIQUE" *> matchWordCI "KEYS" $> True
        else pure False

parseOptionalFormatJson :: P Bool
parseOptionalFormatJson =
    matchWordCI "FORMAT" >>= \case
        Nothing -> pure False
        Just _ -> do
            _ <- expectWordCI "JSON"
            _ <- whenWord "ENCODING" (expectAnyWordCI ["UTF8", "UTF16", "UTF32"])
            pure True

parseOptionalReturning :: ExprCallbacks -> P (Maybe (Located TypeName))
parseOptionalReturning cb =
    whenWord "RETURNING" do
        ty <- ecTypeName cb
        _ <- parseOptionalFormatJson
        pure ty

parseJsonArray :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonArray cb name startSp = evalContT do
    sqlJsonSup <- lift (asksGrammar (builtinSqlJsonClauses . gramBuiltins))
    when (sqlJsonSup == Unsupported) (earlyExit Nothing)
    saved <- lift savePos
    _ <- lift (expectTok TokLParen)
    isClose <- lift ((== Just TokRParen) <$> peekToken)
    when isClose (lift (fallbackCommaCall cb name False True saved) >>= earlyExit)
    isQuery <- lift (queryStartsAt 0)
    when isQuery (lift parseSubqueryArray >>= earlyExit)
    exitIfJust (parseOptionalReturning cb) \ty -> do
        requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_ARRAY clauses"
        _ <- expectTok TokRParen
        Just <$> mkSpecialExpr SpecialJsonArray name [] [ty] [] Nothing Nothing startSp
    lift (parseArrayItemsWithClauses saved)
    where
        parseSubqueryArray = do
            requireBuiltinP builtinSqlJsonClauses startSp "JSON_ARRAY(SELECT ...)"
            sub <- withLocated (ExprSubquery <$> parseQueryHook RequiredQuery)
            _ <- parseOptionalFormatJson
            mRet <- parseOptionalReturning cb
            _ <- expectTok TokRParen
            Just <$> mkSpecialExpr SpecialJsonArray name [sub] (maybeToList mRet) [] Nothing Nothing startSp

        parseArrayItemsWithClauses saved = do
            hasOnNullFirst <- (wordIsCurrent "NULL" ||| wordIsCurrent "ABSENT") &&& wordIsAt 1 "ON"
            when hasOnNullFirst $
                unexpectedHere "JSON_ARRAY ON NULL requires at least one item"
            (exprs, hasFmt) <- parseArrayItems [] False
            hasOnNull <- parseOptionalOnNullClause
            mRet <- parseOptionalReturning cb
            if hasFmt || hasOnNull || isJust mRet
                then do
                    requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_ARRAY clauses"
                    _ <- expectTok TokRParen
                    Just
                        <$> mkSpecialExpr
                            SpecialJsonArray
                            name
                            (reverse exprs)
                            (maybeToList mRet)
                            []
                            Nothing
                            Nothing
                            startSp
                else do
                    mEnd <- peekToken
                    case mEnd of
                        Just TokRParen -> fallbackCommaCall cb name False True saved
                        _ -> unexpectedHere "expected valid JSON_ARRAY arguments"

        parseArrayItems acc fmtSeen = do
            done <- isEndOfArrayItems
            if done
                then pure (acc, fmtSeen)
                else do
                    e <- ecExpr cb
                    fmt <- parseOptionalFormatJson
                    matchTok TokComma >>= \case
                        Nothing -> pure (e : acc, fmtSeen || fmt)
                        Just _ -> parseArrayItems (e : acc) (fmtSeen || fmt)

        isEndOfArrayItems = do
            mt <- peekToken
            w0 <- wordIsCurrent "NULL"
            w1 <- wordIsAt 1 "ON"
            wAbs <- wordIsCurrent "ABSENT"
            wRet <- wordIsCurrent "RETURNING"
            pure $ mt == Just TokRParen || (w0 && w1) || (wAbs && w1) || wRet

parsePassingClause :: ExprCallbacks -> P [Located Expr]
parsePassingClause cb =
    fromMaybe []
        <$> whenWord "PASSING" do
            _ <- matchWordCI "BY" >>= traverse_ (const (expectAnyWordCI ["REF", "VALUE"]))
            parseCommaSeparated do
                e <- ecExpr cb
                _ <- whenWord "AS" parseNamePart
                _ <- matchWordCI "BY" >>= traverse_ (const (expectAnyWordCI ["REF", "VALUE"]))
                pure e

parseOptionalWrapperAndQuotes :: P ()
parseOptionalWrapperAndQuotes = do
    isWrap <- wordIsCurrent "WITH" ||| wordIsCurrent "WITHOUT"
    when isWrap do
        _ <- advanceTok
        _ <- matchAnyWordCI ["CONDITIONAL", "UNCONDITIONAL"]
        _ <- matchWordCI "ARRAY"
        _ <- expectWordCI "WRAPPER"
        pure ()
    isQ <- wordIsCurrent "KEEP" ||| wordIsCurrent "OMIT"
    when isQ do
        _ <- advanceTok
        _ <- expectWordCI "QUOTES"
        _ <- whenWord "ON" (expectWordCI "SCALAR" *> expectWordCI "STRING")
        pure ()

parseJsonBehaviorClause ::
    JsonBehaviorScope -> ExprCallbacks -> P (Maybe (Located Expr), Maybe JsonBehaviorTarget)
parseJsonBehaviorClause scope cb = evalContT do
    onWord "DEFAULT" do
        e <- ecExpr cb
        target <- expectOnEmptyOrError
        pure (Just e, Just target)
    when (scope == JsonBehaviorAll) $
        onWord "EMPTY" do
            _ <- matchAnyWordCI ["ARRAY", "OBJECT"]
            target <- expectOnEmptyOrError
            pure (Nothing, Just target)
    onWords simpleKeywords \_ _ -> do
        target <- expectOnEmptyOrError
        pure (Nothing, Just target)
    pure (Nothing, Nothing)
    where
        simpleKeywords = case scope of
            JsonBehaviorDefaultNullError -> ["ERROR", "NULL"]
            JsonBehaviorAll -> ["ERROR", "NULL", "TRUE", "FALSE", "UNKNOWN"]
        expectOnEmptyOrError = do
            _ <- expectWordCI "ON"
            w <- expectAnyWordCI ["EMPTY", "ERROR"]
            pure $ if Lex.asciiEqCI "EMPTY" w then BehaviorOnEmpty else BehaviorOnError

parseJsonBehaviors ::
    JsonBehaviorOrder -> JsonBehaviorScope -> ExprCallbacks -> P ([Located Expr], Bool)
parseJsonBehaviors order scope cb = go [] False False
    where
        go acc seenEmpty seenError = do
            hasBehavior <- anyWordCurrent ["DEFAULT", "EMPTY", "ERROR", "NULL", "TRUE", "FALSE", "UNKNOWN"]
            if not hasBehavior
                then pure (reverse acc, seenEmpty || seenError)
                else do
                    (mExpr, mTarget) <- parseJsonBehaviorClause scope cb
                    case mTarget of
                        Nothing -> pure (reverse acc, seenEmpty || seenError)
                        Just BehaviorOnEmpty -> do
                            validateOnEmpty seenEmpty seenError
                            go (maybe acc (: acc) mExpr) True seenError
                        Just BehaviorOnError -> do
                            when seenError $
                                unexpectedHere "duplicate ON ERROR behavior clause"
                            go (maybe acc (: acc) mExpr) seenEmpty True

        validateOnEmpty seenEmpty seenError = case order of
            JsonBehaviorOnlyOnError ->
                unexpectedHere "ON EMPTY behavior is not allowed here"
            JsonBehaviorEmptyThenError
                | seenError -> unexpectedHere "ON EMPTY must precede ON ERROR in SQL/JSON clause"
                | seenEmpty -> unexpectedHere "duplicate ON EMPTY behavior clause"
            JsonBehaviorAnyOrder
                | seenEmpty -> unexpectedHere "duplicate ON EMPTY behavior clause"
            _ -> pure ()

        anyWordCurrent ws = fmap or (traverse wordIsCurrent ws)

parseJsonValue :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonValue cb name startSp = evalContT do
    retSup <- lift (asksGrammar (builtinJsonValueReturning . gramBuiltins))
    reqTwo <- lift (asksGrammar (builtinJsonValueRequireTwoArgs . gramBuiltins))
    when (retSup == Unsupported && not reqTwo) (earlyExit Nothing)
    lift do
        disallowExtra <- asksGrammar (builtinJsonValueDisallowEmptyOrBoolBehaviors . gramBuiltins)
        let behaviorScope = if disallowExtra then JsonBehaviorDefaultNullError else JsonBehaviorAll
        _ <- expectTok TokLParen
        docExpr <- ecExpr cb
        docFmt <- parseOptionalFormatJson
        when docFmt $ requireBuiltinP builtinSqlJsonClauses startSp "JSON_VALUE FORMAT JSON"
        _ <- expectTok TokComma
        pathExpr <- ecExpr cb
        pathFmt <- parseOptionalFormatJson
        when pathFmt $ requireBuiltinP builtinSqlJsonClauses startSp "JSON_VALUE FORMAT JSON"
        passing <- parsePassingClause cb
        unless (null passing) $ requireBuiltinP builtinSqlJsonClauses startSp "JSON_VALUE PASSING"
        mRet <- parseOptionalReturning cb
        validateJsonValueReturning mRet
        (behaviors, hasBehaviors) <- parseJsonBehaviors JsonBehaviorEmptyThenError behaviorScope cb
        when (isJust mRet || hasBehaviors) $
            requireBuiltinP builtinJsonValueReturning startSp "JSON_VALUE RETURNING/ON EMPTY/ON ERROR"
        _ <- expectTok TokRParen
        Just
            <$> mkSpecialExpr
                SpecialJsonValue
                name
                ([docExpr, pathExpr] ++ passing ++ behaviors)
                (maybeToList mRet)
                []
                Nothing
                Nothing
                startSp
    where
        validateJsonValueReturning mRet = do
            mAllowed <- asksGrammar (builtinJsonValueReturningTypes . gramBuiltins)
            for_ mAllowed \allowed ->
                for_ mRet \(L tySp (TypeName parts _args suffix dims)) ->
                    let ok = case parts of
                            [L _ (NamePart raw False)]
                                | Set.member (Lex.asciiUpperBS raw) allowed && dims == 0 ->
                                    null suffix
                                        || (Lex.asciiEqCI "CHAR" raw && isValidCharSuffix suffix)
                                        || ( (Lex.asciiEqCI "SIGNED" raw || Lex.asciiEqCI "UNSIGNED" raw)
                                                && isValidSignedSuffix suffix
                                           )
                            _ -> False
                     in unless ok $
                            throwParse ParseUnsupported tySp "unsupported RETURNING type in JSON_VALUE"

        isValidCharSuffix [] = True
        isValidCharSuffix (L _ (NamePart p1 False) : L _ (NamePart p2 False) : _ : rest)
            | Lex.asciiEqCI "CHARACTER" p1 && Lex.asciiEqCI "SET" p2 = isValidCharSuffix rest
        isValidCharSuffix (L _ (NamePart p1 False) : _ : rest)
            | Lex.asciiEqCI "COLLATE" p1 = isValidCharSuffix rest
        isValidCharSuffix _ = False

        isValidSignedSuffix [L _ (NamePart p False)] = wordIn ["INT", "INTEGER"] p
        isValidSignedSuffix _ = False

parseJsonExistsOrQuery ::
    SpecialFuncKind -> ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonExistsOrQuery kind cb name startSp = evalContT do
    sqlJsonSup <- lift (asksGrammar (builtinSqlJsonClauses . gramBuiltins))
    when (sqlJsonSup == Unsupported) (earlyExit Nothing)
    lift do
        requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON query clauses"
        _ <- expectTok TokLParen
        docExpr <- ecExpr cb
        _ <- parseOptionalFormatJson
        _ <- expectTok TokComma
        pathExpr <- ecExpr cb
        _ <- parseOptionalFormatJson
        passing <- parsePassingClause cb
        (mRet, behaviorOrder) <- case kind of
            SpecialJsonQuery -> do
                r <- parseOptionalReturning cb
                parseOptionalWrapperAndQuotes
                pure (r, JsonBehaviorEmptyThenError)
            _ -> pure (Nothing, JsonBehaviorOnlyOnError)
        (behaviors, _) <- parseJsonBehaviors behaviorOrder JsonBehaviorAll cb
        _ <- expectTok TokRParen
        Just
            <$> mkSpecialExpr
                kind
                name
                ([docExpr, pathExpr] ++ passing ++ behaviors)
                (maybeToList mRet)
                []
                Nothing
                Nothing
                startSp

parseJsonObjectAgg :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonObjectAgg cb name startSp = evalContT do
    sqlJsonSup <- lift (asksGrammar (builtinSqlJsonClauses . gramBuiltins))
    reqTwoComma <- lift (asksGrammar (builtinJsonObjectAggRequireTwoCommaArgs . gramBuiltins))
    when (sqlJsonSup == Unsupported && not reqTwoComma) (earlyExit Nothing)
    when (sqlJsonSup == Unsupported) do
        call <- lift (ecCallTail cb name)
        lift $
            when (length (functionArgs (locValue call)) /= 2) $
                throwParse ParseUnexpectedToken (locSpan call) "JSON_OBJECTAGG requires exactly two arguments"
        earlyExit (Just (L (locSpan call) (ExprCall call)))
    lift do
        requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_OBJECTAGG clauses"
        _ <- expectTok TokLParen
        _ <- matchWordCI "KEY"
        k <- ecExpr cb
        v <- matchTok TokColon >>= maybe (expectWordCI "VALUE" *> ecExpr cb) (const (ecExpr cb))
        _ <- parseOptionalFormatJson
        _ <- parseOptionalOnNullClause
        _ <- parseOptionalUniqueKeysClause
        mRet <- parseOptionalReturning cb
        _ <- expectTok TokRParen
        (flt, ovr) <- parseOptionalFilterAndOver cb
        Just
            <$> mkSpecialExpr
                SpecialJsonObjectAgg
                name
                [k, v]
                (maybeToList mRet)
                []
                flt
                ovr
                startSp

parseJsonArrayAgg :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonArrayAgg cb name startSp = evalContT do
    sqlJsonSup <- lift (asksGrammar (builtinSqlJsonClauses . gramBuiltins))
    noOrderBy <- lift (asksGrammar (builtinJsonArrayAggNoOrderBy . gramBuiltins))
    commaRange <- lift (asksGrammar (builtinJsonArrayAggCommaRange . gramBuiltins))
    orderLimitSup <- lift (asksGrammar (builtinJsonArrayAggOrderLimit . gramBuiltins))
    distinctSup <- lift (asksGrammar (builtinJsonArrayAggDistinct . gramBuiltins))
    allSup <- lift (asksGrammar (builtinJsonArrayAggAll . gramBuiltins))
    when (sqlJsonSup /= Unsupported) (lift parseSqlJsonArrayAgg >>= earlyExit)
    when (orderLimitSup /= Unsupported) $
        lift (parseOrderLimitArrayAgg noOrderBy commaRange distinctSup allSup) >>= earlyExit
    when (noOrderBy || isJust commaRange) $
        lift (parseFallbackArrayAgg noOrderBy commaRange) >>= earlyExit
    pure Nothing
    where
        parseSqlJsonArrayAgg = do
            requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_ARRAYAGG clauses"
            _ <- expectTok TokLParen
            e <- ecExpr cb
            _ <- parseOptionalFormatJson
            orderBy <-
                fromMaybe [] <$> whenWord "ORDER" (expectWordCI "BY" *> parseCommaSeparated (ecOrderItem cb))
            _ <- parseOptionalOnNullClause
            mRet <- parseOptionalReturning cb
            _ <- expectTok TokRParen
            (flt, ovr) <- parseOptionalFilterAndOver cb
            Just <$> mkSpecialExpr SpecialJsonArrayAgg name [e] (maybeToList mRet) orderBy flt ovr startSp

        parseOrderLimitArrayAgg noOrderBy commaRange distinctSup allSup = do
            _ <- expectTok TokLParen
            distinct <- parseDistinctOrAll distinctSup allSup
            args <- parseCommaSeparated (withLocated (FunctionArgExpr <$> ecExpr cb))
            orderBy <-
                fromMaybe [] <$> whenWord "ORDER" (expectWordCI "BY" *> parseCommaSeparated (ecOrderItem cb))
            when (noOrderBy && not (null orderBy)) $
                throwParse
                    ParseUnexpectedToken
                    startSp
                    "ORDER BY is not supported in JSON_ARRAYAGG for this dialect"
            limExprs <- parseOptionalAggLimit
            _ <- expectTok TokRParen
            (flt, ovr) <- parseOptionalFilterAndOver cb
            checkSpecialArgCount startSp "JSON_ARRAYAGG" commaRange (length args)
            if null limExprs
                then do
                    call <-
                        locatedSpanning
                            startSp
                            FunctionCall
                                { functionName = name
                                , functionParamArgs = []
                                , functionDistinct = distinct
                                , functionArgs = args
                                , functionOrderBy = orderBy
                                , functionSeparator = Nothing
                                , functionLimit = Nothing
                                , functionWithinGroup = []
                                , functionFilter = flt
                                , functionNullTreatment = Nothing
                                , functionOver = ovr
                                }
                    pure (Just (L (locSpan call) (ExprCall call)))
                else
                    let exprs = [e | L _ (FunctionArgExpr e) <- args]
                     in Just <$> mkSpecialExpr SpecialJsonArrayAgg name (exprs ++ limExprs) [] orderBy flt ovr startSp

        parseFallbackArrayAgg noOrderBy commaRange = do
            call <- ecCallTail cb name
            let fc = locValue call
            when (noOrderBy && not (null (functionOrderBy fc))) $
                throwParse
                    ParseUnexpectedToken
                    (locSpan call)
                    "ORDER BY is not supported in JSON_ARRAYAGG for this dialect"
            checkSpecialArgCount (locSpan call) "JSON_ARRAYAGG" commaRange (length (functionArgs fc))
            pure (Just (L (locSpan call) (ExprCall call)))

        parseDistinctOrAll distinctSup allSup = evalContT do
            isDist <- lift (wordIsCurrent "DISTINCT")
            when (isDist && distinctSup /= Unsupported) (lift (advanceTok $> True) >>= earlyExit)
            lift do
                isAll <- wordIsCurrent "ALL"
                next1 <- fmap locValue <$> peekTokAt 1
                if isAll && allSup /= Unsupported && next1 `notElem` [Just TokRParen, Just TokComma]
                    then advanceTok $> False
                    else pure False

        parseOptionalAggLimit =
            fromMaybe []
                <$> whenWord "LIMIT" do
                    e1 <- ecExpr cb
                    matchTok TokComma >>= \case
                        Just _ -> (\e2 -> [e1, e2]) <$> ecExpr cb
                        Nothing -> (e1 :) . maybeToList <$> whenWord "OFFSET" (ecExpr cb)

parseJsonScalarOrSerialize ::
    SpecialFuncKind -> ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonScalarOrSerialize kind cb name startSp = evalContT do
    sqlJsonSup <- lift (asksGrammar (builtinSqlJsonClauses . gramBuiltins))
    when (sqlJsonSup == Unsupported) (earlyExit Nothing)
    lift do
        requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_SCALAR/JSON_SERIALIZE"
        _ <- expectTok TokLParen
        e <- ecExpr cb
        mRet <- case kind of
            SpecialJsonSerialize -> parseOptionalFormatJson *> parseOptionalReturning cb
            _ -> pure Nothing
        _ <- expectTok TokRParen
        Just <$> mkSpecialExpr kind name [e] (maybeToList mRet) [] Nothing Nothing startSp

parseJsonTable :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located TableSource)
parseJsonTable cb name startSp = do
    requireBuiltinP builtinJsonTable startSp "JSON_TABLE"
    optPathSup <- asksGrammar (builtinJsonTableOptionalPath . gramBuiltins)
    existsStyle <- asksGrammar (builtinJsonTableExistsBehaviors . gramBuiltins)
    anyOrderBehaviors <- asksGrammar (builtinJsonTableAnyOrderBehaviors . gramBuiltins)
    allowEmptyBehaviors <- asksGrammar (builtinJsonTableAllowEmptyBehaviors . gramBuiltins)
    topLevelOnErrorSup <- asksGrammar (builtinJsonTableTopLevelOnError . gramBuiltins)
    let behaviorOrder = if anyOrderBehaviors then JsonBehaviorAnyOrder else JsonBehaviorEmptyThenError
    _ <- expectTok TokLParen
    docExpr <- ecExpr cb
    _ <- parseOptionalFormatJson
    _ <- expectTok TokComma
    pathExpr <- ecExpr cb
    _ <- whenWord "AS" parseNamePart
    passing <- parsePassingClause cb
    _ <- expectWordCI "COLUMNS"
    colExprs <-
        inParens
            ( concat
                <$> parseCommaSeparated (parseColumn optPathSup existsStyle behaviorOrder allowEmptyBehaviors)
            )
    tailBehaviors <-
        if topLevelOnErrorSup == Unsupported
            then pure []
            else fst <$> parseJsonBehaviors JsonBehaviorOnlyOnError JsonBehaviorAll cb
    _ <- expectTok TokRParen
    locatedSpanning
        startSp
        (TableSourceSpecialFunc name ([docExpr, pathExpr] ++ passing ++ colExprs ++ tailBehaviors))
    where
        parseColumn optPathSup existsStyle behaviorOrder allowEmptyBehaviors = evalContT do
            onWord "NESTED" do
                _ <- if optPathSup == Unsupported then void (expectWordCI "PATH") else void (matchWordCI "PATH")
                pExpr <- ecExpr cb
                _ <- whenWord "AS" parseNamePart
                _ <- expectWordCI "COLUMNS"
                nestedExprs <-
                    inParens
                        ( concat
                            <$> parseCommaSeparated (parseColumn optPathSup existsStyle behaviorOrder allowEmptyBehaviors)
                        )
                pure (pExpr : nestedExprs)
            _colName <- lift parseNamePart
            onWord "FOR" (expectWordCI "ORDINALITY" $> [])
            lift (parseLeafColumn optPathSup existsStyle behaviorOrder allowEmptyBehaviors)

        parseLeafColumn optPathSup existsStyle behaviorOrder allowEmptyBehaviors = do
            _ty <- ecTypeName cb
            _ <- parseOptionalFormatJson
            isExists <- isJust <$> matchWordCI "EXISTS"
            mPathExpr <-
                if optPathSup == Unsupported
                    then Just <$> (expectWordCI "PATH" *> ecExpr cb)
                    else whenWord "PATH" (ecExpr cb)
            unless isExists parseOptionalWrapperAndQuotes
            behaviors <- parseColumnBehaviors isExists existsStyle behaviorOrder allowEmptyBehaviors
            pure (maybe behaviors (: behaviors) mPathExpr)

        parseColumnBehaviors isExists existsStyle behaviorOrder allowEmptyBehaviors
            | isExists = case existsStyle of
                JsonTableExistsNone -> pure []
                JsonTableExistsPgBoolOnly ->
                    fst <$> parseJsonBehaviors JsonBehaviorOnlyOnError JsonBehaviorAll cb
                JsonTableExistsMySQLDefaultNullError ->
                    fst <$> parseJsonBehaviors behaviorOrder JsonBehaviorDefaultNullError cb
            | otherwise =
                let colScope = if allowEmptyBehaviors then JsonBehaviorAll else JsonBehaviorDefaultNullError
                 in fst <$> parseJsonBehaviors behaviorOrder colScope cb

(&&&) :: P Bool -> P Bool -> P Bool
a &&& b = (&&) <$> a <*> b
infixr 3 &&&
{-# INLINE (&&&) #-}

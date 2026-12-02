{- | Parser combinators for keyword-argument SQL built-in functions and special table functions.

Covers SQL-standard and dialect-specific keyword forms gated via 'BuiltinGrammar':
@EXTRACT@, @SUBSTRING@, @TRIM@, @OVERLAY@, @NORMALIZE@, @TREAT@, @XML*@, @XMLTABLE@,
SQL/JSON scalar constructors/queries (@JSON_OBJECT@, @JSON_ARRAY@, @JSON_EXISTS@,
@JSON_QUERY@, @JSON_VALUE@, @JSON_OBJECTAGG@, @JSON_ARRAYAGG@, @JSON_SCALAR@,
@JSON_SERIALIZE@), and @JSON_TABLE@.
-}
module Occam.Frontend.Parser.SpecialFuncs (
    ExprCallbacks (..),
    tryParseSpecialScalarFunc,
    tryParseSpecialTableFunc,
    parseNormalizationForm,
) where

import Control.Monad (unless, void, when)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import Data.Functor (($>), (<&>))
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Lexer (Token (..), WordToken (..), asciiEqCI)
import Occam.Frontend.Lexer qualified as Lex
import Occam.Frontend.Parser.Core
import Occam.Frontend.Span (ByteSpan, Located (..), mergeSpan)
import Occam.Parser.Grammar (
    BuiltinGrammar (..),
    ExprGrammar (..),
    ExtractFieldStyle (..),
    GrammarProfile (..),
    JsonTableExistsBehaviorStyle (..),
    Support (..),
 )

-- | Expression/type/query parsing hooks passed cleanly from "Occam.Frontend.Parser.Expr".
data ExprCallbacks = ExprCallbacks
    { ecExpr :: P (Located Expr)
    , ecExprPrec :: Int -> P (Located Expr)
    , ecTypeName :: P (Located TypeName)
    , ecOrderItem :: P (Located OrderItem)
    , ecWindowRef :: P WindowRef
    , ecCallTail :: Located Name -> P (Located FunctionCall)
    , ecComparePrec :: Int
    }

savePos :: P Int
savePos = gets psPos

restorePos :: Int -> P ()
restorePos pos = modify' (\st -> st {psPos = pos})

expectAnyWordCI :: [ByteString] -> P ByteString
expectAnyWordCI ws = do
    m <- matchAnyWordCI ws
    case m of
        Just (_, w) -> pure w
        Nothing -> do
            sp <- currentSpan
            throwParse
                ParseUnexpectedToken
                sp
                ("expected one of: " <> T.intercalate ", " (map TE.decodeLatin1 ws))

-- | Parse an optional Unicode normalization form keyword (@NFC@/@NFD@/@NFKC@/@NFKD@).
parseNormalizationForm :: P (Maybe NormalizationForm)
parseNormalizationForm =
    matchAnyWordCI ["NFC", "NFD", "NFKC", "NFKD"] <&> fmap \(_, w) ->
        if asciiEqCI "NFC" w
            then NormNfc
            else
                if asciiEqCI "NFD" w
                    then NormNfd
                    else
                        if asciiEqCI "NFKC" w
                            then NormNfkc
                            else NormNfkd

{- | Try parsing a keyword-argument built-in expression when @name@ is a single unquoted word followed by @(@.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L15747,#L17058): https://www.postgresql.org/docs/18/functions.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L10529,#L10639): https://dev.mysql.com/doc/refman/8.4/en/functions.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L1168): https://mariadb.com/kb/en/built-in-functions/
- DuckDB 1.5 (v1.5.5, duckdb_functions()): https://duckdb.org/docs/1.5/sql/functions/overview
- ClickHouse 26.8 (v26.8.7.19-lts, system.functions): https://clickhouse.com/docs/sql-reference/functions
-}
tryParseSpecialScalarFunc :: ExprCallbacks -> Located Name -> P (Maybe (Located Expr))
tryParseSpecialScalarFunc cb name@(L nameSp (Name [L _ (NamePart raw False)])) = do
    mNext <- peekToken
    case mNext of
        Just TokLParen
            | asciiEqCI "EXTRACT" raw -> Just <$> parseExtract cb name nameSp
            | asciiEqCI "SUBSTRING" raw -> parseSubstring cb name nameSp
            | asciiEqCI "SUBSTR" raw -> do
                allowSubstr <- asksGrammar (builtinSubstringAliasSubstr . gramBuiltins)
                if allowSubstr then parseSubstring cb name nameSp else pure Nothing
            | asciiEqCI "TRIM" raw -> parseTrim cb name nameSp
            | asciiEqCI "OVERLAY" raw -> parseOverlay cb name nameSp
            | asciiEqCI "TREAT" raw -> parseTreat cb nameSp
            | asciiEqCI "NORMALIZE" raw -> parseNormalize cb name nameSp
            | asciiEqCI "XMLELEMENT" raw -> Just <$> parseXmlElement cb name nameSp
            | asciiEqCI "XMLFOREST" raw -> Just <$> parseXmlForest cb name nameSp
            | asciiEqCI "XMLPARSE" raw -> Just <$> parseXmlParse cb name nameSp
            | asciiEqCI "XMLPI" raw -> Just <$> parseXmlPi cb name nameSp
            | asciiEqCI "XMLROOT" raw -> Just <$> parseXmlRoot cb name nameSp
            | asciiEqCI "XMLSERIALIZE" raw -> Just <$> parseXmlSerialize cb name nameSp
            | asciiEqCI "JSON_OBJECT" raw -> parseJsonObject cb name nameSp
            | asciiEqCI "JSON_ARRAY" raw -> parseJsonArray cb name nameSp
            | asciiEqCI "JSON_VALUE" raw -> parseJsonValue cb name nameSp
            | asciiEqCI "JSON_EXISTS" raw -> parseJsonExistsOrQuery SpecialJsonExists cb name nameSp
            | asciiEqCI "JSON_QUERY" raw -> parseJsonExistsOrQuery SpecialJsonQuery cb name nameSp
            | asciiEqCI "JSON_OBJECTAGG" raw -> parseJsonObjectAgg cb name nameSp
            | asciiEqCI "JSON_ARRAYAGG" raw -> parseJsonArrayAgg cb name nameSp
            | wordIn ["JSON_SCALAR", "JSON_SERIALIZE"] raw ->
                parseJsonScalarOrSerialize
                    (if asciiEqCI "JSON_SCALAR" raw then SpecialJsonScalar else SpecialJsonSerialize)
                    cb
                    name
                    nameSp
        _ -> pure Nothing
tryParseSpecialScalarFunc _ _ = pure Nothing

-- | Try parsing @JSON_TABLE(...)@ or @XMLTABLE(...)@ as a 'TableSourceSpecialFunc'.
tryParseSpecialTableFunc :: ExprCallbacks -> Located Name -> P (Maybe (Located TableSource))
tryParseSpecialTableFunc cb name@(L nameSp (Name [L _ (NamePart raw False)])) = do
    mNext <- peekToken
    case mNext of
        Just TokLParen
            | asciiEqCI "JSON_TABLE" raw -> Just <$> parseJsonTable cb name nameSp
            | asciiEqCI "XMLTABLE" raw -> Just <$> parseXmlTable cb name nameSp
        _ -> pure Nothing
tryParseSpecialTableFunc _ _ = pure Nothing

mkSpecialExpr ::
    SpecialFuncKind ->
    Located Name ->
    [Located Expr] ->
    [Located TypeName] ->
    [Located OrderItem] ->
    Maybe (Located Expr) ->
    Maybe WindowRef ->
    ByteSpan ->
    P (Located Expr)
mkSpecialExpr kind name exprs types orderBy flt ovr startSp =
    locatedSpanning
        startSp
        ( ExprSpecialFunc
            SpecialFuncCall
                { specialFuncKind = kind
                , specialFuncName = name
                , specialFuncExprs = exprs
                , specialFuncTypes = types
                , specialFuncOrderBy = orderBy
                , specialFuncFilter = flt
                , specialFuncOver = ovr
                }
        )

requireBuiltinP :: (BuiltinGrammar -> Support) -> ByteSpan -> Text -> P ()
requireBuiltinP sel sp label =
    void (requireSupport (sel . gramBuiltins) sp label)

parseOptionalFilterAndOver :: ExprCallbacks -> P (Maybe (Located Expr), Maybe WindowRef)
parseOptionalFilterAndOver cb = do
    flt <- whenWordTok "FILTER" \tok -> do
        _ <- requireSupport (exprAggregateFilter . gramExpr) (locSpan tok) "aggregate FILTER clause"
        inParens (expectWordCI "WHERE" *> ecExpr cb)
    ovr <- whenWord "OVER" (ecWindowRef cb)
    pure (flt, ovr)

-- ---------------------------------------------------------------------------
-- EXTRACT / SUBSTRING / TRIM / OVERLAY / TREAT / NORMALIZE
-- ---------------------------------------------------------------------------

parseSpecialCommaCall ::
    ExprCallbacks ->
    Located Name ->
    Bool ->
    Bool ->
    P (Located FunctionCall)
parseSpecialCommaCall cb name allowDistinct allowEmpty = do
    _ <- expectTok TokLParen
    mClose <- peekToken
    (distinct, args) <- case mClose of
        Just TokRParen
            | allowEmpty -> pure (False, [])
            | otherwise -> unexpectedHere "expected function arguments"
        _ -> do
            distinct <-
                if allowDistinct
                    then do
                        mDist <- matchWordCI "DISTINCT"
                        case mDist of
                            Just _ -> pure True
                            Nothing -> do
                                next1 <- fmap locValue <$> peekTokAt 1
                                case next1 of
                                    Just TokRParen -> pure False
                                    Just TokComma -> pure False
                                    _ -> matchWordCI "ALL" $> False
                    else pure False
            args <- parseCommaSeparated (withLocated (FunctionArgExpr <$> ecExpr cb))
            pure (distinct, args)
    _ <- expectTok TokRParen
    locatedSpanning
        (locSpan name)
        FunctionCall
            { functionName = name
            , functionParamArgs = []
            , functionDistinct = distinct
            , functionArgs = args
            , functionOrderBy = []
            , functionSeparator = Nothing
            , functionLimit = Nothing
            , functionWithinGroup = []
            , functionFilter = Nothing
            , functionNullTreatment = Nothing
            , functionOver = Nothing
            }

startsSpecialCommaDistinctOrAll :: Bool -> P Bool
startsSpecialCommaDistinctOrAll False = pure False
startsSpecialCommaDistinctOrAll True = do
    isDist <- wordIsCurrent "DISTINCT"
    if isDist
        then pure True
        else do
            isAll <- wordIsCurrent "ALL"
            if not isAll
                then pure False
                else do
                    next1 <- fmap locValue <$> peekTokAt 1
                    pure $ case next1 of
                        Just TokRParen -> False
                        Just TokComma -> False
                        _ -> True

parseExtract :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located Expr)
parseExtract cb name startSp = do
    extSup <- asksGrammar (builtinExtract . gramBuiltins)
    if extSup == Unsupported
        then rewrap ExprCall <$> ecCallTail cb name
        else do
            fieldStyle <- asksGrammar (builtinExtractFieldStyle . gramBuiltins)
            allowEmpty <- asksGrammar (builtinExtractAllowEmpty . gramBuiltins)
            allowRegular <- asksGrammar (builtinExtractAllowRegularCall . gramBuiltins)
            saved <- savePos
            _ <- expectTok TokLParen
            mClose <- peekToken
            case mClose of
                Just TokRParen
                    | allowEmpty ->
                        restorePos saved
                            >> rewrap ExprCall <$> parseSpecialCommaCall cb name allowEmpty True
                    | otherwise -> unexpectedHere "expected EXTRACT(field FROM expr)"
                _ -> do
                    hasFromAhead <- wordIsAt 1 "FROM"
                    if hasFromAhead
                        then do
                            mField <- peekToken
                            unless (isValidExtractField fieldStyle mField) $
                                unexpectedHere "expected EXTRACT field before FROM"
                            requireBuiltinP builtinExtract startSp "EXTRACT(... FROM ...)"
                            _ <- advanceTok
                            _ <- expectWordCI "FROM"
                            srcExpr <- ecExpr cb
                            _ <- expectTok TokRParen
                            mkSpecialExpr SpecialExtract name [srcExpr] [] [] Nothing Nothing startSp
                        else
                            if allowRegular
                                then do
                                    allowDistinct <-
                                        asksGrammar (builtinSpecialCommaAllowDistinct . gramBuiltins)
                                    restorePos saved
                                    rewrap ExprCall <$> parseSpecialCommaCall cb name allowDistinct False
                                else unexpectedHere "expected EXTRACT(field FROM expr)"
    where
        isValidExtractField fieldStyle = \case
            Just (TokWord w) -> case fieldStyle of
                ExtractFieldIdentOrString ->
                    ( isNothing (wordQuote w)
                        && not (Set.member (Lex.asciiUpperBS (wordRaw w)) pgExtractReservedNonIdentWords)
                    )
                        || wordQuote w == Just Lex.QuoteDouble
                ExtractFieldAllowed allowed ->
                    isNothing (wordQuote w) && Set.member (Lex.asciiUpperBS (wordRaw w)) allowed
            Just (TokLiteral Lex.LitString _) -> fieldStyle == ExtractFieldIdentOrString
            _ -> False

pgExtractReservedNonIdentWords :: Set.Set ByteString
pgExtractReservedNonIdentWords =
    Set.fromList
        [ "ALL"
        , "AND"
        , "ANY"
        , "ARRAY"
        , "AS"
        , "ASC"
        , "ASYMMETRIC"
        , "BIGINT"
        , "BOOLEAN"
        , "BOTH"
        , "CASE"
        , "CAST"
        , "CHAR"
        , "CHECK"
        , "COALESCE"
        , "COLLATE"
        , "COLUMN"
        , "CONSTRAINT"
        , "CREATE"
        , "CROSS"
        , "CURRENT_CATALOG"
        , "CURRENT_DATE"
        , "CURRENT_ROLE"
        , "CURRENT_SCHEMA"
        , "CURRENT_TIME"
        , "CURRENT_TIMESTAMP"
        , "CURRENT_USER"
        , "DECIMAL"
        , "DEFAULT"
        , "DELETE"
        , "DESC"
        , "DISTINCT"
        , "DO"
        , "DOUBLE"
        , "DROP"
        , "ELSE"
        , "END"
        , "EXCEPT"
        , "EXISTS"
        , "EXTRACT"
        , "FALSE"
        , "FETCH"
        , "FLOAT"
        , "FOR"
        , "FOREIGN"
        , "FROM"
        , "FULL"
        , "GRANT"
        , "GREATEST"
        , "GROUP"
        , "HAVING"
        , "ILIKE"
        , "IN"
        , "INNER"
        , "INSERT"
        , "INT"
        , "INTEGER"
        , "INTERSECT"
        , "INTERVAL"
        , "INTO"
        , "IS"
        , "JOIN"
        , "JSON"
        , "JSON_ARRAY"
        , "JSON_ARRAYAGG"
        , "JSON_EXISTS"
        , "JSON_OBJECT"
        , "JSON_OBJECTAGG"
        , "JSON_QUERY"
        , "JSON_SCALAR"
        , "JSON_SERIALIZE"
        , "JSON_TABLE"
        , "JSON_VALUE"
        , "LATERAL"
        , "LEADING"
        , "LEAST"
        , "LEFT"
        , "LIKE"
        , "LIMIT"
        , "LOCALTIME"
        , "LOCALTIMESTAMP"
        , "NATURAL"
        , "NOT"
        , "NULL"
        , "NULLIF"
        , "NUMERIC"
        , "OFFSET"
        , "ON"
        , "ONLY"
        , "OR"
        , "ORDER"
        , "OUTER"
        , "OVERLAY"
        , "PLACING"
        , "POSITION"
        , "PRECISION"
        , "PRIMARY"
        , "REAL"
        , "REFERENCES"
        , "RETURNING"
        , "RIGHT"
        , "ROW"
        , "SELECT"
        , "SESSION_USER"
        , "SIMILAR"
        , "SMALLINT"
        , "SOME"
        , "SUBSTRING"
        , "SYMMETRIC"
        , "TABLE"
        , "THEN"
        , "TIME"
        , "TIMESTAMP"
        , "TO"
        , "TRAILING"
        , "TREAT"
        , "TRIM"
        , "TRUE"
        , "UNION"
        , "UNIQUE"
        , "UPDATE"
        , "USER"
        , "USING"
        , "VALUES"
        , "VARCHAR"
        , "VARIADIC"
        , "WHEN"
        , "WHERE"
        , "WINDOW"
        , "WITH"
        , "XMLCONCAT"
        , "XMLELEMENT"
        , "XMLEXISTS"
        , "XMLFOREST"
        , "XMLPARSE"
        , "XMLPI"
        , "XMLROOT"
        , "XMLSERIALIZE"
        , "XMLTABLE"
        ]

parseSubstring :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseSubstring cb name startSp = do
    subSup <- asksGrammar (builtinSubstringFrom . gramBuiltins)
    if subSup == Unsupported
        then pure Nothing
        else do
            commaRange <- asksGrammar (builtinSubstringCommaRange . gramBuiltins)
            forBeforeFromSup <- asksGrammar (builtinSubstringForBeforeFrom . gramBuiltins)
            allowDistinct <- asksGrammar (builtinSpecialCommaAllowDistinct . gramBuiltins)
            let allowEmpty = maybe True ((<= 0) . fst) commaRange
            saved <- savePos
            _ <- expectTok TokLParen
            mClose <- peekToken
            case mClose of
                Just TokRParen ->
                    if allowEmpty
                        then do
                            restorePos saved
                            Just . rewrap ExprCall <$> parseSpecialCommaCall cb name allowDistinct True
                        else unexpectedHere "SUBSTRING requires arguments"
                _ -> do
                    startsDistAll <- startsSpecialCommaDistinctOrAll allowDistinct
                    if startsDistAll
                        then parseSubstringComma commaRange allowDistinct allowEmpty saved
                        else do
                            e1 <- ecExpr cb
                            mFrom <- matchWordCI "FROM"
                            mFor <- if isJust mFrom then pure Nothing else matchWordCI "FOR"
                            mSimilar <-
                                if isJust mFrom || isJust mFor then pure Nothing else matchWordCI "SIMILAR"
                            case (mFrom, mFor, mSimilar) of
                                (Nothing, Nothing, Nothing) ->
                                    parseSubstringComma commaRange allowDistinct allowEmpty saved
                                _ -> do
                                    when (isJust mFor) $
                                        requireBuiltinP builtinSubstringForOnly startSp "SUBSTRING(... FOR ...)"
                                    when (isJust mSimilar) $
                                        requireBuiltinP builtinSubstringSimilar startSp "SUBSTRING(... SIMILAR ...)"
                                    extra <- case mSimilar of
                                        Just _ -> do
                                            pat <- ecExpr cb
                                            _ <- expectWordCI "ESCAPE"
                                            esc <- ecExpr cb
                                            pure [pat, esc]
                                        Nothing -> do
                                            posExpr <- traverse (const (ecExpr cb)) mFrom
                                            lenExpr <-
                                                if isJust mFor
                                                    then Just <$> ecExpr cb
                                                    else whenWord "FOR" (ecExpr cb)
                                            posAfterFor <-
                                                if isJust mFor
                                                    then do
                                                        hasFromAfter <- wordIsCurrent "FROM"
                                                        if hasFromAfter
                                                            then do
                                                                when (forBeforeFromSup == Unsupported) $
                                                                    throwParse
                                                                        ParseUnsupported
                                                                        startSp
                                                                        "SUBSTRING(... FOR ... FROM ...) is not supported in this dialect"
                                                                _ <- advanceTok
                                                                Just <$> ecExpr cb
                                                            else pure Nothing
                                                    else pure Nothing
                                            pure (catMaybes [posExpr, lenExpr, posAfterFor])
                                    _ <- expectTok TokRParen
                                    Just <$> mkSpecialExpr SpecialSubstring name (e1 : extra) [] [] Nothing Nothing startSp
    where
        parseSubstringComma commaRange allowDistinct allowEmpty saved = do
            restorePos saved
            call <- parseSpecialCommaCall cb name allowDistinct allowEmpty
            for_ commaRange \(minArgs, mMaxArgs) -> do
                let argCount = length (functionArgs (locValue call))
                when (argCount < minArgs || maybe False (argCount >) mMaxArgs) $
                    throwParse
                        ParseUnexpectedToken
                        (locSpan call)
                        "invalid argument count for SUBSTRING"
            pure (Just (L (locSpan call) (ExprCall call)))

parseTrim :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseTrim cb name startSp = do
    trimSup <- asksGrammar (builtinTrimFrom . gramBuiltins)
    if trimSup == Unsupported
        then pure Nothing
        else do
            reqCharsAfterMode <- asksGrammar (builtinTrimRequireCharsAfterMode . gramBuiltins)
            reqModeForChars <- asksGrammar (builtinTrimRequireModeForChars . gramBuiltins)
            maxPlainArgs <- asksGrammar (builtinTrimMaxPlainArgs . gramBuiltins)
            allowDistinct <- asksGrammar (builtinSpecialCommaAllowDistinct . gramBuiltins)
            saved <- savePos
            _ <- expectTok TokLParen
            mMode <- matchAnyWordCI ["LEADING", "TRAILING", "BOTH"]
            case mMode of
                Just _ -> do
                    requireBuiltinP builtinTrimFrom startSp "TRIM(LEADING/TRAILING/BOTH ... FROM ...)"
                    charsExpr <- do
                        isFrom <- wordIsCurrent "FROM"
                        if isFrom
                            then do
                                when reqCharsAfterMode $
                                    unexpectedHere "expected trim characters before FROM"
                                pure Nothing
                            else Just <$> ecExpr cb
                    _ <- expectWordCI "FROM"
                    srcExpr <- ecExpr cb
                    extraChars <- parseExtraFrom
                    _ <- expectTok TokRParen
                    let exprs = catMaybes [charsExpr] ++ [srcExpr] ++ extraChars
                    Just <$> mkSpecialExpr SpecialTrim name exprs [] [] Nothing Nothing startSp
                Nothing -> do
                    hasLeadingFrom <- wordIsCurrent "FROM"
                    if hasLeadingFrom
                        then do
                            requireBuiltinP builtinTrimAllowEmptyCharsFrom startSp "TRIM(FROM ...)"
                            _ <- advanceTok
                            srcExpr <- ecExpr cb
                            extraChars <- parseExtraFrom
                            _ <- expectTok TokRParen
                            Just
                                <$> mkSpecialExpr
                                    SpecialTrim
                                    name
                                    (srcExpr : extraChars)
                                    []
                                    []
                                    Nothing
                                    Nothing
                                    startSp
                        else do
                            mClose <- peekToken
                            if mClose == Just TokRParen
                                then unexpectedHere "TRIM requires arguments"
                                else do
                                    startsDistAll <- startsSpecialCommaDistinctOrAll allowDistinct
                                    if startsDistAll
                                        then parseTrimComma maxPlainArgs allowDistinct saved
                                        else do
                                            e1 <- ecExpr cb
                                            isFrom <- matchWordCI "FROM"
                                            case isFrom of
                                                Just _ -> do
                                                    when reqModeForChars $
                                                        unexpectedHere "expected LEADING, TRAILING, or BOTH in TRIM"
                                                    requireBuiltinP builtinTrimFrom startSp "TRIM(... FROM ...)"
                                                    srcExpr <- ecExpr cb
                                                    extraChars <- parseExtraFrom
                                                    _ <- expectTok TokRParen
                                                    Just
                                                        <$> mkSpecialExpr
                                                            SpecialTrim
                                                            name
                                                            ([e1, srcExpr] ++ extraChars)
                                                            []
                                                            []
                                                            Nothing
                                                            Nothing
                                                            startSp
                                                Nothing ->
                                                    parseTrimComma maxPlainArgs allowDistinct saved
    where
        parseTrimComma maxPlainArgs allowDistinct saved = do
            restorePos saved
            call <- parseSpecialCommaCall cb name allowDistinct False
            for_ maxPlainArgs \maxN ->
                when (length (functionArgs (locValue call)) > maxN) $
                    throwParse
                        ParseUnexpectedToken
                        (locSpan call)
                        "too many arguments for TRIM"
            pure (Just (L (locSpan call) (ExprCall call)))
        parseExtraFrom =
            fromMaybe []
                <$> whenTok
                    TokComma
                    ( requireBuiltinP builtinTrimMultiAfterFrom startSp "multi-argument TRIM(... FROM ...)"
                        *> parseCommaSeparated (ecExpr cb)
                    )

parseOverlay :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseOverlay cb name startSp = do
    ovSup <- asksGrammar (builtinOverlay . gramBuiltins)
    if ovSup == Unsupported
        then pure Nothing
        else do
            allowEmpty <- asksGrammar (builtinOverlayAllowEmpty . gramBuiltins)
            requirePlacing <- asksGrammar (builtinOverlayRequirePlacing . gramBuiltins)
            allowDistinct <- asksGrammar (builtinSpecialCommaAllowDistinct . gramBuiltins)
            saved <- savePos
            _ <- expectTok TokLParen
            mClose <- peekToken
            if mClose == Just TokRParen
                then
                    if allowEmpty
                        then do
                            restorePos saved
                            Just . rewrap ExprCall <$> parseSpecialCommaCall cb name allowDistinct True
                        else unexpectedHere "OVERLAY requires arguments"
                else do
                    startsDistAll <-
                        if requirePlacing
                            then pure False
                            else startsSpecialCommaDistinctOrAll allowDistinct
                    if startsDistAll
                        then do
                            restorePos saved
                            Just . rewrap ExprCall <$> parseSpecialCommaCall cb name allowDistinct allowEmpty
                        else do
                            e1 <- ecExpr cb
                            mPlacing <- matchWordCI "PLACING"
                            case mPlacing of
                                Nothing
                                    | requirePlacing -> unexpectedHere "expected PLACING in OVERLAY(...)"
                                    | otherwise -> do
                                        restorePos saved
                                        Just . rewrap ExprCall
                                            <$> parseSpecialCommaCall cb name allowDistinct allowEmpty
                                Just _ -> do
                                    requireBuiltinP builtinOverlay startSp "OVERLAY(... PLACING ...)"
                                    repExpr <- ecExpr cb
                                    _ <- expectWordCI "FROM"
                                    posExpr <- ecExpr cb
                                    lenExpr <- whenWord "FOR" (ecExpr cb)
                                    _ <- expectTok TokRParen
                                    let exprs = [e1, repExpr, posExpr] ++ catMaybes [lenExpr]
                                    Just <$> mkSpecialExpr SpecialOverlay name exprs [] [] Nothing Nothing startSp

parseTreat :: ExprCallbacks -> ByteSpan -> P (Maybe (Located Expr))
parseTreat cb startSp = do
    treatSup <- asksGrammar (builtinTreat . gramBuiltins)
    if treatSup == Unsupported
        then pure Nothing
        else do
            requireBuiltinP builtinTreat startSp "TREAT(... AS ...)"
            _ <- expectTok TokLParen
            e <- ecExpr cb
            _ <- expectWordCI "AS"
            ty <- ecTypeName cb
            endTok <- expectTok TokRParen
            pure (Just (L (mergeSpan startSp (locSpan endTok)) (ExprCast CastTreat e ty)))

parseNormalize :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseNormalize cb name startSp = do
    normSup <- asksGrammar (builtinNormalize . gramBuiltins)
    if normSup == Unsupported
        then pure Nothing
        else do
            requireBuiltinP builtinNormalize startSp "NORMALIZE(expr[, form])"
            _ <- expectTok TokLParen
            e <- ecExpr cb
            mComma <- matchTok TokComma
            when (isJust mComma) $
                parseNormalizationForm
                    >>= maybe
                        (unexpectedHere "expected Unicode normalization form NFC, NFD, NFKC, or NFKD")
                        (const (pure ()))
            _ <- expectTok TokRParen
            Just <$> mkSpecialExpr SpecialNormalize name [e] [] [] Nothing Nothing startSp

-- ---------------------------------------------------------------------------
-- PostgreSQL SQL/XML functions
-- ---------------------------------------------------------------------------

parseXmlElement :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located Expr)
parseXmlElement cb name startSp = do
    requireBuiltinP builtinXml startSp "XMLELEMENT"
    _ <- expectTok TokLParen
    _ <- expectWordCI "NAME"
    _elemName <- parseNamePart
    attrs <-
        whenTok TokComma do
            isAttrs <- wordIsCurrent "XMLATTRIBUTES"
            if isAttrs
                then expectWordCI "XMLATTRIBUTES" *> inParens (parseCommaSeparated parseAttr)
                else pure []
    -- Wait: after XMLATTRIBUTES(...), additional content items follow ", expr"
    contentFromFirstComma <- case attrs of
        Nothing -> pure []
        Just [] -> (: []) <$> ecExpr cb
        Just xs -> pure xs
    content <- manyPrefix (matchTok TokComma) (ecExpr cb)
    _ <- expectTok TokRParen
    mkSpecialExpr
        SpecialXmlElement
        name
        (contentFromFirstComma ++ content)
        []
        []
        Nothing
        Nothing
        startSp
    where
        parseAttr = do
            e <- ecExpr cb
            _ <- whenWord "AS" parseNamePart
            pure e

parseXmlForest :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located Expr)
parseXmlForest cb name startSp = do
    requireBuiltinP builtinXml startSp "XMLFOREST"
    exprs <- inParens (parseCommaSeparated parseForestItem)
    mkSpecialExpr SpecialXmlForest name exprs [] [] Nothing Nothing startSp
    where
        parseForestItem = do
            e <- ecExpr cb
            _ <- whenWord "AS" parseNamePart
            pure e

parseXmlParse :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located Expr)
parseXmlParse cb name startSp = do
    requireBuiltinP builtinXml startSp "XMLPARSE"
    _ <- expectTok TokLParen
    _ <- expectAnyWordCI ["DOCUMENT", "CONTENT"]
    e <- ecExpr cb
    _ <- matchAnyWordCI ["PRESERVE", "STRIP"] >>= traverse_ (const (expectWordCI "WHITESPACE"))
    _ <- expectTok TokRParen
    mkSpecialExpr SpecialXmlParse name [e] [] [] Nothing Nothing startSp

parseXmlPi :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located Expr)
parseXmlPi cb name startSp = do
    requireBuiltinP builtinXml startSp "XMLPI"
    _ <- expectTok TokLParen
    _ <- expectWordCI "NAME"
    _piName <- parseNamePart
    mExpr <- whenTok TokComma (ecExpr cb)
    _ <- expectTok TokRParen
    mkSpecialExpr SpecialXmlPi name (catMaybes [mExpr]) [] [] Nothing Nothing startSp

parseXmlRoot :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located Expr)
parseXmlRoot cb name startSp = do
    requireBuiltinP builtinXml startSp "XMLROOT"
    _ <- expectTok TokLParen
    docExpr <- ecExpr cb
    _ <- expectTok TokComma
    _ <- expectWordCI "VERSION"
    verExpr <- parseXmlVersionOrNoValue
    _ <- whenTok TokComma do
        _ <- expectWordCI "STANDALONE"
        isNo <- wordIsCurrent "NO"
        if isNo
            then void advanceTok >> void (whenWord "VALUE" (pure ()))
            else void (expectWordCI "YES")
    _ <- expectTok TokRParen
    mkSpecialExpr SpecialXmlRoot name (docExpr : catMaybes [verExpr]) [] [] Nothing Nothing startSp
    where
        parseXmlVersionOrNoValue = do
            isNoVal <- (&&) <$> wordIsCurrent "NO" <*> wordIsAt 1 "VALUE"
            if isNoVal
                then advanceTok *> advanceTok $> Nothing
                else Just <$> ecExpr cb

parseXmlSerialize :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located Expr)
parseXmlSerialize cb name startSp = do
    requireBuiltinP builtinXml startSp "XMLSERIALIZE"
    _ <- expectTok TokLParen
    _ <- expectAnyWordCI ["DOCUMENT", "CONTENT"]
    e <- ecExpr cb
    _ <- expectWordCI "AS"
    ty <- ecTypeName cb
    mNo <- matchWordCI "NO"
    case mNo of
        Just _ -> void (expectWordCI "INDENT")
        Nothing -> void (matchWordCI "INDENT")
    _ <- expectTok TokRParen
    mkSpecialExpr SpecialXmlSerialize name [e] [ty] [] Nothing Nothing startSp

-- ---------------------------------------------------------------------------
-- SQL/JSON scalar functions
-- ---------------------------------------------------------------------------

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
parseJsonObject cb name startSp = do
    sqlJsonSup <- asksGrammar (builtinSqlJsonClauses . gramBuiltins)
    if sqlJsonSup == Unsupported
        then pure Nothing
        else do
            saved <- savePos
            _ <- expectTok TokLParen
            mClose <- peekToken
            if mClose == Just TokRParen
                then do
                    restorePos saved
                    Just . rewrap ExprCall <$> parseSpecialCommaCall cb name False True
                else do
                    mRetOnly <- parseOptionalReturning cb
                    case mRetOnly of
                        Just ty -> do
                            requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_OBJECT clauses"
                            _ <- expectTok TokRParen
                            Just <$> mkSpecialExpr SpecialJsonObject name [] [ty] [] Nothing Nothing startSp
                        Nothing -> do
                            hasTailStart <- isTailKeywordAhead
                            if hasTailStart
                                then unexpectedHere "JSON_OBJECT clauses require at least one key-value pair"
                                else do
                                    mKey <- matchWordCI "KEY"
                                    k <- ecExpr cb
                                    mTok <- peekToken
                                    let startsKv =
                                            mTok == Just TokColon
                                                || isJust mKey
                                    hasValWord <- if startsKv then pure False else wordIsCurrent "VALUE"
                                    if startsKv || hasValWord
                                        then do
                                            requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_OBJECT clauses"
                                            v <- parseKvVal mTok
                                            acc <- parseStrictKvTail [v, k]
                                            (types, _) <- parseSqlJsonObjectTail cb
                                            _ <- expectTok TokRParen
                                            Just
                                                <$> mkSpecialExpr
                                                    SpecialJsonObject
                                                    name
                                                    (reverse acc)
                                                    types
                                                    []
                                                    Nothing
                                                    Nothing
                                                    startSp
                                        else do
                                            mComma <- matchTok TokComma
                                            when (isJust mComma) $
                                                void (parseCommaSeparated (ecExpr cb))
                                            endTok <- peekToken
                                            case endTok of
                                                Just TokRParen -> do
                                                    restorePos saved
                                                    Just . rewrap ExprCall
                                                        <$> parseSpecialCommaCall cb name False False
                                                _ -> unexpectedHere "expected valid JSON_OBJECT arguments"
    where
        parseKvVal mTok = case mTok of
            Just TokColon -> advanceTok *> ecExpr cb <* parseOptionalFormatJson
            _ -> expectWordCI "VALUE" *> ecExpr cb <* parseOptionalFormatJson
        parseStrictKvTail acc = do
            mComma <- matchTok TokComma
            case mComma of
                Nothing -> pure acc
                Just _ -> do
                    _ <- matchWordCI "KEY"
                    k <- ecExpr cb
                    mTok <- peekToken
                    v <- parseKvVal mTok
                    parseStrictKvTail (v : k : acc)
        isTailKeywordAhead =
            ((&&) <$> (wordIsCurrent "NULL" ||| wordIsCurrent "ABSENT") <*> wordIsAt 1 "ON")
                ||| ((&&) <$> (wordIsCurrent "WITH" ||| wordIsCurrent "WITHOUT") <*> wordIsAt 1 "UNIQUE")

parseSqlJsonObjectTail :: ExprCallbacks -> P ([Located TypeName], Bool)
parseSqlJsonObjectTail cb = do
    mNull <- parseOptionalOnNullClause
    mUnique <- parseOptionalUniqueKeysClause
    mRet <- parseOptionalReturning cb
    pure (maybeToList mRet, mNull || mUnique || isJust mRet)

parseOptionalOnNullClause :: P Bool
parseOptionalOnNullClause = do
    isNullOn <- (&&) <$> (wordIsCurrent "NULL" ||| wordIsCurrent "ABSENT") <*> wordIsAt 1 "ON"
    if isNullOn
        then advanceTok *> expectWordCI "ON" *> expectWordCI "NULL" $> True
        else pure False

parseOptionalUniqueKeysClause :: P Bool
parseOptionalUniqueKeysClause = do
    isUnique <- (&&) <$> (wordIsCurrent "WITH" ||| wordIsCurrent "WITHOUT") <*> wordIsAt 1 "UNIQUE"
    if isUnique
        then advanceTok *> expectWordCI "UNIQUE" *> matchWordCI "KEYS" $> True
        else pure False

parseOptionalFormatJson :: P Bool
parseOptionalFormatJson = do
    mFmt <- matchWordCI "FORMAT"
    case mFmt of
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
parseJsonArray cb name startSp = do
    sqlJsonSup <- asksGrammar (builtinSqlJsonClauses . gramBuiltins)
    if sqlJsonSup == Unsupported
        then pure Nothing
        else do
            saved <- savePos
            _ <- expectTok TokLParen
            mClose <- peekToken
            if mClose == Just TokRParen
                then do
                    restorePos saved
                    Just . rewrap ExprCall <$> parseSpecialCommaCall cb name False True
                else do
                    isQuery <- queryStartsAt 0
                    if isQuery
                        then do
                            requireBuiltinP builtinSqlJsonClauses startSp "JSON_ARRAY(SELECT ...)"
                            sub <- withLocated (ExprSubquery <$> parseQueryHook)
                            _ <- parseOptionalFormatJson
                            mRet <- parseOptionalReturning cb
                            _ <- expectTok TokRParen
                            Just
                                <$> mkSpecialExpr
                                    SpecialJsonArray
                                    name
                                    [sub]
                                    (maybeToList mRet)
                                    []
                                    Nothing
                                    Nothing
                                    startSp
                        else do
                            mRetOnly <- parseOptionalReturning cb
                            case mRetOnly of
                                Just ty -> do
                                    requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_ARRAY clauses"
                                    _ <- expectTok TokRParen
                                    Just
                                        <$> mkSpecialExpr SpecialJsonArray name [] [ty] [] Nothing Nothing startSp
                                Nothing -> do
                                    hasOnNullFirst <-
                                        (&&)
                                            <$> (wordIsCurrent "NULL" ||| wordIsCurrent "ABSENT")
                                            <*> wordIsAt 1 "ON"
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
                                                Just TokRParen -> do
                                                    restorePos saved
                                                    Just . rewrap ExprCall
                                                        <$> parseSpecialCommaCall cb name False True
                                                _ -> unexpectedHere "expected valid JSON_ARRAY arguments"
    where
        parseArrayItems acc fmtSeen = do
            done <- isEndOfArrayItems
            if done
                then pure (acc, fmtSeen)
                else do
                    e <- ecExpr cb
                    fmt <- parseOptionalFormatJson
                    mComma <- matchTok TokComma
                    case mComma of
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

parseJsonBehaviorClause ::
    JsonBehaviorScope -> ExprCallbacks -> P (Maybe (Located Expr), Maybe JsonBehaviorTarget)
parseJsonBehaviorClause scope cb = case scope of
    JsonBehaviorDefaultNullError -> do
        isDef <- matchWordCI "DEFAULT"
        case isDef of
            Just _ -> do
                e <- ecExpr cb
                target <- expectOnEmptyOrError
                pure (Just e, Just target)
            Nothing -> do
                mKw <- matchAnyWordCI ["ERROR", "NULL"]
                case mKw of
                    Just _ -> do
                        target <- expectOnEmptyOrError
                        pure (Nothing, Just target)
                    Nothing -> pure (Nothing, Nothing)
    JsonBehaviorAll -> do
        isDef <- matchWordCI "DEFAULT"
        case isDef of
            Just _ -> do
                e <- ecExpr cb
                target <- expectOnEmptyOrError
                pure (Just e, Just target)
            Nothing -> do
                isEmpty <- matchWordCI "EMPTY"
                case isEmpty of
                    Just _ -> do
                        _ <- matchAnyWordCI ["ARRAY", "OBJECT"]
                        target <- expectOnEmptyOrError
                        pure (Nothing, Just target)
                    Nothing -> do
                        mKw <- matchAnyWordCI ["ERROR", "NULL", "TRUE", "FALSE", "UNKNOWN"]
                        case mKw of
                            Just _ -> do
                                target <- expectOnEmptyOrError
                                pure (Nothing, Just target)
                            Nothing -> pure (Nothing, Nothing)
    where
        expectOnEmptyOrError = do
            _ <- expectWordCI "ON"
            w <- expectAnyWordCI ["EMPTY", "ERROR"]
            pure $ if Lex.asciiEqCI "EMPTY" w then BehaviorOnEmpty else BehaviorOnError

parseJsonBehaviors ::
    JsonBehaviorOrder -> JsonBehaviorScope -> ExprCallbacks -> P ([Located Expr], Bool)
parseJsonBehaviors order scope cb = go [] False False
    where
        go acc seenEmpty seenError = do
            hasBehavior <-
                anyWordCurrent ["DEFAULT", "EMPTY", "ERROR", "NULL", "TRUE", "FALSE", "UNKNOWN"]
            if not hasBehavior
                then pure (reverse acc, seenEmpty || seenError)
                else do
                    (mExpr, mTarget) <- parseJsonBehaviorClause scope cb
                    case mTarget of
                        Nothing -> pure (reverse acc, seenEmpty || seenError)
                        Just BehaviorOnEmpty -> do
                            case order of
                                JsonBehaviorOnlyOnError ->
                                    unexpectedHere "ON EMPTY behavior is not allowed here"
                                JsonBehaviorEmptyThenError
                                    | seenError ->
                                        unexpectedHere "ON EMPTY must precede ON ERROR in SQL/JSON clause"
                                    | seenEmpty ->
                                        unexpectedHere "duplicate ON EMPTY behavior clause"
                                JsonBehaviorAnyOrder
                                    | seenEmpty ->
                                        unexpectedHere "duplicate ON EMPTY behavior clause"
                                _ -> pure ()
                            go (maybe acc (: acc) mExpr) True seenError
                        Just BehaviorOnError -> do
                            when seenError $
                                unexpectedHere "duplicate ON ERROR behavior clause"
                            go (maybe acc (: acc) mExpr) seenEmpty True
        anyWordCurrent ws = fmap or (traverse wordIsCurrent ws)

parseJsonValue :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonValue cb name startSp = do
    retSup <- asksGrammar (builtinJsonValueReturning . gramBuiltins)
    reqTwo <- asksGrammar (builtinJsonValueRequireTwoArgs . gramBuiltins)
    if retSup == Unsupported && not reqTwo
        then pure Nothing
        else do
            disallowExtra <- asksGrammar (builtinJsonValueDisallowEmptyOrBoolBehaviors . gramBuiltins)
            let behaviorScope =
                    if disallowExtra then JsonBehaviorDefaultNullError else JsonBehaviorAll
            _ <- expectTok TokLParen
            docExpr <- ecExpr cb
            docFmt <- parseOptionalFormatJson
            when docFmt $
                requireBuiltinP builtinSqlJsonClauses startSp "JSON_VALUE FORMAT JSON"
            _ <- expectTok TokComma
            pathExpr <- ecExpr cb
            pathFmt <- parseOptionalFormatJson
            when pathFmt $
                requireBuiltinP builtinSqlJsonClauses startSp "JSON_VALUE FORMAT JSON"
            passing <- parsePassingClause cb
            unless (null passing) $
                requireBuiltinP builtinSqlJsonClauses startSp "JSON_VALUE PASSING"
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
parseJsonExistsOrQuery kind cb name startSp = do
    sqlJsonSup <- asksGrammar (builtinSqlJsonClauses . gramBuiltins)
    if sqlJsonSup == Unsupported
        then pure Nothing
        else do
            requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON query clauses"
            _ <- expectTok TokLParen
            docExpr <- ecExpr cb
            _ <- parseOptionalFormatJson
            _ <- expectTok TokComma
            pathExpr <- ecExpr cb
            _ <- parseOptionalFormatJson
            passing <- parsePassingClause cb
            (mRet, behaviorOrder, behaviorScope) <- case kind of
                SpecialJsonQuery -> do
                    r <- parseOptionalReturning cb
                    parseWrapperClause
                    parseQuotesClause
                    pure (r, JsonBehaviorEmptyThenError, JsonBehaviorAll)
                _ -> pure (Nothing, JsonBehaviorOnlyOnError, JsonBehaviorAll)
            (behaviors, _) <- parseJsonBehaviors behaviorOrder behaviorScope cb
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
    where
        parseWrapperClause = do
            isWrap <- wordIsCurrent "WITH" ||| wordIsCurrent "WITHOUT"
            when isWrap do
                _ <- advanceTok
                _ <- matchAnyWordCI ["CONDITIONAL", "UNCONDITIONAL"]
                _ <- matchWordCI "ARRAY"
                _ <- expectWordCI "WRAPPER"
                pure ()
        parseQuotesClause = do
            isQ <- wordIsCurrent "KEEP" ||| wordIsCurrent "OMIT"
            when isQ do
                _ <- advanceTok
                _ <- expectWordCI "QUOTES"
                _ <- whenWord "ON" (expectWordCI "SCALAR" *> expectWordCI "STRING")
                pure ()

parseJsonObjectAgg :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonObjectAgg cb name startSp = do
    sqlJsonSup <- asksGrammar (builtinSqlJsonClauses . gramBuiltins)
    reqTwoComma <- asksGrammar (builtinJsonObjectAggRequireTwoCommaArgs . gramBuiltins)
    if sqlJsonSup == Unsupported
        then
            if reqTwoComma
                then do
                    call <- ecCallTail cb name
                    when (length (functionArgs (locValue call)) /= 2) $
                        throwParse
                            ParseUnexpectedToken
                            (locSpan call)
                            "JSON_OBJECTAGG requires exactly two arguments"
                    pure (Just (L (locSpan call) (ExprCall call)))
                else pure Nothing
        else do
            requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_OBJECTAGG clauses"
            _ <- expectTok TokLParen
            mKey <- matchWordCI "KEY"
            k <- ecExpr cb
            mTok <- peekToken
            v <- case mTok of
                Just TokColon -> advanceTok *> ecExpr cb
                _
                    | isJust mKey -> expectWordCI "VALUE" *> ecExpr cb
                    | otherwise -> expectWordCI "VALUE" *> ecExpr cb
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
parseJsonArrayAgg cb name startSp = do
    sqlJsonSup <- asksGrammar (builtinSqlJsonClauses . gramBuiltins)
    noOrderBy <- asksGrammar (builtinJsonArrayAggNoOrderBy . gramBuiltins)
    commaRange <- asksGrammar (builtinJsonArrayAggCommaRange . gramBuiltins)
    orderLimitSup <- asksGrammar (builtinJsonArrayAggOrderLimit . gramBuiltins)
    distinctSup <- asksGrammar (builtinJsonArrayAggDistinct . gramBuiltins)
    allSup <- asksGrammar (builtinJsonArrayAggAll . gramBuiltins)
    if sqlJsonSup /= Unsupported
        then do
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
            Just
                <$> mkSpecialExpr
                    SpecialJsonArrayAgg
                    name
                    [e]
                    (maybeToList mRet)
                    orderBy
                    flt
                    ovr
                    startSp
        else
            if orderLimitSup /= Unsupported
                then do
                    _ <- expectTok TokLParen
                    distinct <- parseDistinctOrAll distinctSup allSup
                    args <- parseCommaSeparated (withLocated (FunctionArgExpr <$> ecExpr cb))
                    orderBy <-
                        fromMaybe []
                            <$> whenWord "ORDER" (expectWordCI "BY" *> parseCommaSeparated (ecOrderItem cb))
                    when (noOrderBy && not (null orderBy)) $
                        throwParse
                            ParseUnexpectedToken
                            startSp
                            "ORDER BY is not supported in JSON_ARRAYAGG for this dialect"
                    limExprs <- parseOptionalAggLimit
                    _ <- expectTok TokRParen
                    (flt, ovr) <- parseOptionalFilterAndOver cb
                    checkCommaRange startSp commaRange (length args)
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
                             in Just
                                    <$> mkSpecialExpr
                                        SpecialJsonArrayAgg
                                        name
                                        (exprs ++ limExprs)
                                        []
                                        orderBy
                                        flt
                                        ovr
                                        startSp
                else
                    if noOrderBy || isJust commaRange
                        then do
                            call <- ecCallTail cb name
                            let fc = locValue call
                            when (noOrderBy && not (null (functionOrderBy fc))) $
                                throwParse
                                    ParseUnexpectedToken
                                    (locSpan call)
                                    "ORDER BY is not supported in JSON_ARRAYAGG for this dialect"
                            checkCommaRange (locSpan call) commaRange (length (functionArgs fc))
                            pure (Just (L (locSpan call) (ExprCall call)))
                        else pure Nothing
    where
        parseDistinctOrAll distinctSup allSup = do
            isDist <- wordIsCurrent "DISTINCT"
            if isDist && distinctSup /= Unsupported
                then advanceTok $> True
                else do
                    isAll <- wordIsCurrent "ALL"
                    next1 <- fmap locValue <$> peekTokAt 1
                    if isAll
                        && allSup /= Unsupported
                        && next1 `notElem` [Just TokRParen, Just TokComma]
                        then advanceTok $> False
                        else pure False
        parseOptionalAggLimit =
            fromMaybe []
                <$> whenWord "LIMIT" do
                    e1 <- ecExpr cb
                    mComma <- matchTok TokComma
                    case mComma of
                        Just _ -> do
                            e2 <- ecExpr cb
                            pure [e1, e2]
                        Nothing -> do
                            mOff <- whenWord "OFFSET" (ecExpr cb)
                            pure (e1 : maybeToList mOff)
        checkCommaRange sp commaRange argCount =
            for_ commaRange \(minArgs, mMaxArgs) ->
                when (argCount < minArgs || maybe False (argCount >) mMaxArgs) $
                    throwParse
                        ParseUnexpectedToken
                        sp
                        "invalid argument count for JSON_ARRAYAGG"

parseJsonScalarOrSerialize ::
    SpecialFuncKind -> ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseJsonScalarOrSerialize kind cb name startSp = do
    sqlJsonSup <- asksGrammar (builtinSqlJsonClauses . gramBuiltins)
    if sqlJsonSup == Unsupported
        then pure Nothing
        else do
            requireBuiltinP builtinSqlJsonClauses startSp "SQL/JSON JSON_SCALAR/JSON_SERIALIZE"
            _ <- expectTok TokLParen
            e <- ecExpr cb
            mRet <- case kind of
                SpecialJsonSerialize -> do
                    _ <- parseOptionalFormatJson
                    parseOptionalReturning cb
                _ -> pure Nothing
            _ <- expectTok TokRParen
            Just <$> mkSpecialExpr kind name [e] (maybeToList mRet) [] Nothing Nothing startSp

-- ---------------------------------------------------------------------------
-- Table functions: JSON_TABLE / XMLTABLE
-- ---------------------------------------------------------------------------

parseJsonTable :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located TableSource)
parseJsonTable cb name startSp = do
    requireBuiltinP builtinJsonTable startSp "JSON_TABLE"
    optPathSup <- asksGrammar (builtinJsonTableOptionalPath . gramBuiltins)
    existsStyle <- asksGrammar (builtinJsonTableExistsBehaviors . gramBuiltins)
    anyOrderBehaviors <- asksGrammar (builtinJsonTableAnyOrderBehaviors . gramBuiltins)
    allowEmptyBehaviors <- asksGrammar (builtinJsonTableAllowEmptyBehaviors . gramBuiltins)
    topLevelOnErrorSup <- asksGrammar (builtinJsonTableTopLevelOnError . gramBuiltins)
    let behaviorOrder =
            if anyOrderBehaviors then JsonBehaviorAnyOrder else JsonBehaviorEmptyThenError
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
                <$> parseCommaSeparated
                    (parseJsonTableColumn optPathSup existsStyle behaviorOrder allowEmptyBehaviors)
            )
    tailBehaviors <-
        if topLevelOnErrorSup == Unsupported
            then pure []
            else fst <$> parseJsonBehaviors JsonBehaviorOnlyOnError JsonBehaviorAll cb
    _ <- expectTok TokRParen
    let allExprs = [docExpr, pathExpr] ++ passing ++ colExprs ++ tailBehaviors
    locatedSpanning startSp (TableSourceSpecialFunc name allExprs)
    where
        parseJsonTableColumn optPathSup existsStyle behaviorOrder allowEmptyBehaviors = do
            isNested <- matchWordCI "NESTED"
            case isNested of
                Just _ -> do
                    if optPathSup == Unsupported
                        then void (expectWordCI "PATH")
                        else void (matchWordCI "PATH")
                    pExpr <- ecExpr cb
                    _ <- whenWord "AS" parseNamePart
                    _ <- expectWordCI "COLUMNS"
                    nestedExprs <-
                        inParens
                            ( concat
                                <$> parseCommaSeparated
                                    (parseJsonTableColumn optPathSup existsStyle behaviorOrder allowEmptyBehaviors)
                            )
                    pure (pExpr : nestedExprs)
                Nothing -> do
                    _colName <- parseNamePart
                    isFor <- matchWordCI "FOR"
                    case isFor of
                        Just _ -> expectWordCI "ORDINALITY" $> []
                        Nothing -> do
                            _ty <- ecTypeName cb
                            _ <- parseOptionalFormatJson
                            isExists <- isJust <$> matchWordCI "EXISTS"
                            mPathExpr <-
                                if optPathSup == Unsupported
                                    then Just <$> (expectWordCI "PATH" *> ecExpr cb)
                                    else whenWord "PATH" (ecExpr cb)
                            unless isExists parseOptionalWrapperAndQuotes
                            behaviors <-
                                if isExists
                                    then case existsStyle of
                                        JsonTableExistsNone -> pure []
                                        JsonTableExistsPgBoolOnly ->
                                            fst <$> parseJsonBehaviors JsonBehaviorOnlyOnError JsonBehaviorAll cb
                                        JsonTableExistsMySQLDefaultNullError ->
                                            fst <$> parseJsonBehaviors behaviorOrder JsonBehaviorDefaultNullError cb
                                    else do
                                        let colScope =
                                                if allowEmptyBehaviors
                                                    then JsonBehaviorAll
                                                    else JsonBehaviorDefaultNullError
                                        fst <$> parseJsonBehaviors behaviorOrder colScope cb
                            pure (maybe behaviors (: behaviors) mPathExpr)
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

parseXmlTable :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located TableSource)
parseXmlTable cb name startSp = do
    requireBuiltinP builtinXmlTable startSp "XMLTABLE"
    _ <- expectTok TokLParen
    nsExprs <-
        fromMaybe []
            <$> whenWord "XMLNAMESPACES" (inParens (catMaybes <$> parseCommaSeparated parseNamespace))
    rowExpr <- ecExpr cb
    passing <- parsePassingClause cb
    _ <- expectWordCI "COLUMNS"
    colExprs <- concat <$> parseCommaSeparated parseXmlCol
    _ <- expectTok TokRParen
    locatedSpanning startSp (TableSourceSpecialFunc name (nsExprs ++ [rowExpr] ++ passing ++ colExprs))
    where
        parseNamespace = do
            isDef <- matchWordCI "DEFAULT"
            case isDef of
                Just _ -> Just <$> ecExpr cb
                Nothing -> do
                    e <- ecExpr cb
                    _ <- expectWordCI "AS"
                    _ <- parseNamePart
                    pure (Just e)
        parseXmlCol = do
            _colName <- parseNamePart
            isFor <- matchWordCI "FOR"
            case isFor of
                Just _ -> expectWordCI "ORDINALITY" $> []
                Nothing -> do
                    _ty <- ecTypeName cb
                    parseXmlColOpts False False False []
        parseXmlColOpts seenPath seenDef seenNull acc = do
            isPath <- wordIsCurrent "PATH"
            isDef <- wordIsCurrent "DEFAULT"
            isNot <- wordIsCurrent "NOT"
            isNull <- wordIsCurrent "NULL"
            if isPath
                then do
                    when seenPath $ unexpectedHere "duplicate PATH option in XMLTABLE column"
                    _ <- advanceTok
                    e <- ecExpr cb
                    parseXmlColOpts True seenDef seenNull (e : acc)
                else
                    if isDef
                        then do
                            when seenDef $ unexpectedHere "duplicate DEFAULT option in XMLTABLE column"
                            _ <- advanceTok
                            e <- ecExpr cb
                            parseXmlColOpts seenPath True seenNull (e : acc)
                        else
                            if isNot
                                then do
                                    when seenNull $ unexpectedHere "duplicate NULL/NOT NULL option in XMLTABLE column"
                                    _ <- advanceTok
                                    _ <- expectWordCI "NULL"
                                    parseXmlColOpts seenPath seenDef True acc
                                else
                                    if isNull
                                        then do
                                            when seenNull $ unexpectedHere "duplicate NULL/NOT NULL option in XMLTABLE column"
                                            _ <- advanceTok
                                            parseXmlColOpts seenPath seenDef True acc
                                        else pure (reverse acc)

(|||) :: P Bool -> P Bool -> P Bool
a ||| b = (||) <$> a <*> b
infixr 2 |||
{-# INLINE (|||) #-}

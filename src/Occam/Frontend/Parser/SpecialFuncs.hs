{- | Parser combinators for keyword-argument SQL built-in functions and special table functions.

Covers SQL-standard and dialect-specific keyword forms gated via 'BuiltinGrammar':
@EXTRACT@, @SUBSTRING@, @TRIM@, @OVERLAY@, @NORMALIZE@, @TREAT@, @XML*@, @XMLTABLE@,
and dispatches SQL/JSON forms to "Occam.Frontend.Parser.SpecialFuncs.Json".
-}
module Occam.Frontend.Parser.SpecialFuncs (
    ExprCallbacks (..),
    tryParseSpecialScalarFunc,
    tryParseSpecialTableFunc,
    parseFilterPredicate,
    parseNormalizationForm,
) where

import Control.Monad (unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import Data.Functor (($>))
import Data.Maybe (catMaybes, fromMaybe, isNothing, maybeToList)
import Data.Set qualified as Set
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Lexer (Token (..), WordToken (..), asciiEqCI)
import Occam.Frontend.Lexer qualified as Lex
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.SpecialFuncs.Common
import Occam.Frontend.Parser.SpecialFuncs.Json
import Occam.Frontend.Span (ByteSpan, Located (..), mergeSpan)
import Occam.Parser.Grammar (
    BuiltinGrammar (..),
    ExtractFieldStyle (..),
    GrammarProfile (..),
    Support (..),
 )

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

-- ---------------------------------------------------------------------------
-- EXTRACT / SUBSTRING / TRIM / OVERLAY / TREAT / NORMALIZE
-- ---------------------------------------------------------------------------

parseExtract :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located Expr)
parseExtract cb name startSp = evalContT do
    extSup <- lift (asksGrammar (builtinExtract . gramBuiltins))
    when (extSup == Unsupported) (lift (rewrap ExprCall <$> ecCallTail cb name) >>= earlyExit)
    fieldStyle <- lift (asksGrammar (builtinExtractFieldStyle . gramBuiltins))
    allowEmpty <- lift (asksGrammar (builtinExtractAllowEmpty . gramBuiltins))
    allowRegular <- lift (asksGrammar (builtinExtractAllowRegularCall . gramBuiltins))
    saved <- lift savePos
    _ <- lift (expectTok TokLParen)
    isClose <- lift ((== Just TokRParen) <$> peekToken)
    when isClose $
        lift
            ( if allowEmpty
                then restorePos saved >> rewrap ExprCall <$> parseSpecialCommaCall cb name allowEmpty True
                else unexpectedHere "expected EXTRACT(field FROM expr)"
            )
            >>= earlyExit
    hasFromAhead <- lift (wordIsAt 1 "FROM")
    when hasFromAhead $
        lift (parseExtractFrom fieldStyle) >>= earlyExit
    unless allowRegular (lift (unexpectedHere "expected EXTRACT(field FROM expr)"))
    lift do
        allowDistinct <- asksGrammar (builtinSpecialCommaAllowDistinct . gramBuiltins)
        restorePos saved
        rewrap ExprCall <$> parseSpecialCommaCall cb name allowDistinct False
    where
        parseExtractFrom fieldStyle = do
            mField <- peekToken
            unless (isValidExtractField fieldStyle mField) $
                unexpectedHere "expected EXTRACT field before FROM"
            requireBuiltinP builtinExtract startSp "EXTRACT(... FROM ...)"
            _ <- advanceTok
            _ <- expectWordCI "FROM"
            srcExpr <- ecExpr cb
            _ <- expectTok TokRParen
            mkSpecialExpr SpecialExtract name [srcExpr] [] [] Nothing Nothing startSp

        isValidExtractField fieldStyle = \case
            Just (TokWord w) -> case fieldStyle of
                ExtractFieldIdentOrString ->
                    isExtractIdentifier pgExtractReservedNonIdentWords w
                ExtractFieldIdentOrStringExcept reserved ->
                    isExtractIdentifier reserved w
                ExtractFieldAllowed allowed ->
                    isNothing (wordQuote w) && Set.member (Lex.asciiUpperBS (wordRaw w)) allowed
            Just (TokLiteral Lex.LitString _) -> case fieldStyle of
                ExtractFieldAllowed _ -> False
                _ -> True
            _ -> False

        isExtractIdentifier reserved w =
            (isNothing (wordQuote w) && not (Set.member (Lex.asciiUpperBS (wordRaw w)) reserved))
                || wordQuote w == Just Lex.QuoteDouble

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
parseSubstring cb name startSp = evalContT do
    subSup <- lift (asksGrammar (builtinSubstringFrom . gramBuiltins))
    when (subSup == Unsupported) (earlyExit Nothing)
    commaRange <- lift (asksGrammar (builtinSubstringCommaRange . gramBuiltins))
    forBeforeFromSup <- lift (asksGrammar (builtinSubstringForBeforeFrom . gramBuiltins))
    allowDistinct <- lift (asksGrammar (builtinSpecialCommaAllowDistinct . gramBuiltins))
    let allowEmpty = maybe True ((<= 0) . fst) commaRange
        parseComma saved = do
            restorePos saved
            call <- parseSpecialCommaCall cb name allowDistinct allowEmpty
            checkSpecialArgCount (locSpan call) "SUBSTRING" commaRange (length (functionArgs (locValue call)))
            pure (Just (L (locSpan call) (ExprCall call)))
    saved <- lift savePos
    _ <- lift (expectTok TokLParen)
    isClose <- lift ((== Just TokRParen) <$> peekToken)
    when isClose $
        lift
            ( if allowEmpty
                then fallbackCommaCall cb name allowDistinct True saved
                else unexpectedHere "SUBSTRING requires arguments"
            )
            >>= earlyExit
    startsDistAll <- lift (startsSpecialCommaDistinctOrAll allowDistinct)
    when startsDistAll (lift (parseComma saved) >>= earlyExit)
    lift do
        e1 <- ecExpr cb
        mExtra <- parseKeywordTail forBeforeFromSup
        case mExtra of
            Nothing -> parseComma saved
            Just extra -> do
                _ <- expectTok TokRParen
                Just <$> mkSpecialExpr SpecialSubstring name (e1 : extra) [] [] Nothing Nothing startSp
    where
        parseKeywordTail forBeforeFromSup = evalContT do
            onWord "FROM" do
                posExpr <- ecExpr cb
                lenExpr <- whenWord "FOR" (ecExpr cb)
                pure (Just (posExpr : maybeToList lenExpr))
            onWord "FOR" do
                requireBuiltinP builtinSubstringForOnly startSp "SUBSTRING(... FOR ...)"
                lenExpr <- ecExpr cb
                posAfterFor <- whenWord "FROM" do
                    when (forBeforeFromSup == Unsupported) $
                        throwParse
                            ParseUnsupported
                            startSp
                            "SUBSTRING(... FOR ... FROM ...) is not supported in this dialect"
                    ecExpr cb
                pure (Just (lenExpr : maybeToList posAfterFor))
            onWord "SIMILAR" do
                requireBuiltinP builtinSubstringSimilar startSp "SUBSTRING(... SIMILAR ...)"
                pat <- ecExpr cb
                _ <- expectWordCI "ESCAPE"
                esc <- ecExpr cb
                pure (Just [pat, esc])
            pure Nothing

parseTrim :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseTrim cb name startSp = evalContT do
    trimSup <- lift (asksGrammar (builtinTrimFrom . gramBuiltins))
    when (trimSup == Unsupported) (earlyExit Nothing)
    reqCharsAfterMode <- lift (asksGrammar (builtinTrimRequireCharsAfterMode . gramBuiltins))
    reqModeForChars <- lift (asksGrammar (builtinTrimRequireModeForChars . gramBuiltins))
    maxPlainArgs <- lift (asksGrammar (builtinTrimMaxPlainArgs . gramBuiltins))
    allowDistinct <- lift (asksGrammar (builtinSpecialCommaAllowDistinct . gramBuiltins))
    let parseExtraFrom =
            fromMaybe []
                <$> whenTok
                    TokComma
                    ( requireBuiltinP builtinTrimMultiAfterFrom startSp "multi-argument TRIM(... FROM ...)"
                        *> parseCommaSeparated (ecExpr cb)
                    )
        finishTrim exprs = do
            extraChars <- parseExtraFrom
            _ <- expectTok TokRParen
            Just <$> mkSpecialExpr SpecialTrim name (exprs ++ extraChars) [] [] Nothing Nothing startSp
        parseTrimComma saved = do
            restorePos saved
            call <- parseSpecialCommaCall cb name allowDistinct False
            for_ maxPlainArgs \maxN ->
                when (length (functionArgs (locValue call)) > maxN) $
                    throwParse ParseUnexpectedToken (locSpan call) "too many arguments for TRIM"
            pure (Just (L (locSpan call) (ExprCall call)))
    saved <- lift savePos
    _ <- lift (expectTok TokLParen)
    onWords ["LEADING", "TRAILING", "BOTH"] \_ _ -> do
        requireBuiltinP builtinTrimFrom startSp "TRIM(LEADING/TRAILING/BOTH ... FROM ...)"
        isFrom <- wordIsCurrent "FROM"
        charsExpr <-
            if isFrom
                then Nothing <$ when reqCharsAfterMode (unexpectedHere "expected trim characters before FROM")
                else Just <$> ecExpr cb
        _ <- expectWordCI "FROM"
        srcExpr <- ecExpr cb
        finishTrim (maybeToList charsExpr ++ [srcExpr])
    onWord "FROM" do
        requireBuiltinP builtinTrimAllowEmptyCharsFrom startSp "TRIM(FROM ...)"
        srcExpr <- ecExpr cb
        finishTrim [srcExpr]
    isClose <- lift ((== Just TokRParen) <$> peekToken)
    when isClose $ lift (unexpectedHere "TRIM requires arguments") >>= earlyExit
    startsDistAll <- lift (startsSpecialCommaDistinctOrAll allowDistinct)
    when startsDistAll (lift (parseTrimComma saved) >>= earlyExit)
    lift do
        e1 <- ecExpr cb
        matchWordCI "FROM" >>= \case
            Nothing -> parseTrimComma saved
            Just _ -> do
                when reqModeForChars $
                    unexpectedHere "expected LEADING, TRAILING, or BOTH in TRIM"
                requireBuiltinP builtinTrimFrom startSp "TRIM(... FROM ...)"
                srcExpr <- ecExpr cb
                finishTrim [e1, srcExpr]

parseOverlay :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseOverlay cb name startSp = evalContT do
    ovSup <- lift (asksGrammar (builtinOverlay . gramBuiltins))
    when (ovSup == Unsupported) (earlyExit Nothing)
    allowEmpty <- lift (asksGrammar (builtinOverlayAllowEmpty . gramBuiltins))
    allowDistinct <- lift (asksGrammar (builtinSpecialCommaAllowDistinct . gramBuiltins))
    saved <- lift savePos
    _ <- lift (expectTok TokLParen)
    isClose <- lift ((== Just TokRParen) <$> peekToken)
    when isClose $
        lift
            ( if allowEmpty
                then fallbackCommaCall cb name allowDistinct True saved
                else unexpectedHere "OVERLAY requires arguments"
            )
            >>= earlyExit
    startsDistAll <- lift (startsSpecialCommaDistinctOrAll allowDistinct)
    when startsDistAll (lift (fallbackCommaCall cb name allowDistinct allowEmpty saved) >>= earlyExit)
    lift do
        e1 <- ecExpr cb
        matchWordCI "PLACING" >>= \case
            Nothing -> fallbackCommaCall cb name allowDistinct allowEmpty saved
            Just _ -> do
                requireBuiltinP builtinOverlay startSp "OVERLAY(... PLACING ...)"
                repExpr <- ecExpr cb
                _ <- expectWordCI "FROM"
                posExpr <- ecExpr cb
                lenExpr <- whenWord "FOR" (ecExpr cb)
                _ <- expectTok TokRParen
                Just
                    <$> mkSpecialExpr
                        SpecialOverlay
                        name
                        ([e1, repExpr, posExpr] ++ catMaybes [lenExpr])
                        []
                        []
                        Nothing
                        Nothing
                        startSp

parseTreat :: ExprCallbacks -> ByteSpan -> P (Maybe (Located Expr))
parseTreat cb startSp = evalContT do
    rejectUnqualified <- lift (asksGrammar (builtinTreatRejectUnqualified . gramBuiltins))
    when rejectUnqualified $
        lift (throwParse ParseUnsupported startSp "unqualified TREAT(...) is not supported")
    treatSup <- lift (asksGrammar (builtinTreat . gramBuiltins))
    when (treatSup == Unsupported) (earlyExit Nothing)
    lift do
        requireBuiltinP builtinTreat startSp "TREAT(... AS ...)"
        _ <- expectTok TokLParen
        e <- ecExpr cb
        _ <- expectWordCI "AS"
        ty <- ecTypeName cb
        endTok <- expectTok TokRParen
        pure (Just (L (mergeSpan startSp (locSpan endTok)) (ExprCast CastTreat e ty)))

parseNormalize :: ExprCallbacks -> Located Name -> ByteSpan -> P (Maybe (Located Expr))
parseNormalize cb name startSp = evalContT do
    normSup <- lift (asksGrammar (builtinNormalize . gramBuiltins))
    when (normSup == Unsupported) (earlyExit Nothing)
    lift do
        requireBuiltinP builtinNormalize startSp "NORMALIZE(expr[, form])"
        _ <- expectTok TokLParen
        e <- ecExpr cb
        _ <- whenTok TokComma do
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
        parseAttr = ecExpr cb <* whenWord "AS" parseNamePart

parseXmlForest :: ExprCallbacks -> Located Name -> ByteSpan -> P (Located Expr)
parseXmlForest cb name startSp = do
    requireBuiltinP builtinXml startSp "XMLFOREST"
    exprs <- inParens (parseCommaSeparated (ecExpr cb <* whenWord "AS" parseNamePart))
    mkSpecialExpr SpecialXmlForest name exprs [] [] Nothing Nothing startSp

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
        matchWordCI "NO" >>= \case
            Just _ -> void (whenWord "VALUE" (pure ()))
            Nothing -> void (expectWordCI "YES")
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
    _ <- matchWordCI "NO" >>= maybe (void (matchWordCI "INDENT")) (const (void (expectWordCI "INDENT")))
    _ <- expectTok TokRParen
    mkSpecialExpr SpecialXmlSerialize name [e] [ty] [] Nothing Nothing startSp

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
        parseNamespace =
            matchWordCI "DEFAULT" >>= \case
                Just _ -> Just <$> ecExpr cb
                Nothing -> Just <$> (ecExpr cb <* expectWordCI "AS" <* parseNamePart)

        parseXmlCol = evalContT do
            _colName <- lift parseNamePart
            onWord "FOR" (expectWordCI "ORDINALITY" $> [])
            lift do
                _ty <- ecTypeName cb
                parseXmlColOpts False False False []

        parseXmlColOpts seenPath seenDef seenNull acc = evalContT do
            onWord "PATH" do
                when seenPath $ unexpectedHere "duplicate PATH option in XMLTABLE column"
                e <- ecExpr cb
                parseXmlColOpts True seenDef seenNull (e : acc)
            onWord "DEFAULT" do
                when seenDef $ unexpectedHere "duplicate DEFAULT option in XMLTABLE column"
                e <- ecExpr cb
                parseXmlColOpts seenPath True seenNull (e : acc)
            onWord "NOT" do
                when seenNull $ unexpectedHere "duplicate NULL/NOT NULL option in XMLTABLE column"
                _ <- expectWordCI "NULL"
                parseXmlColOpts seenPath seenDef True acc
            onWord "NULL" do
                when seenNull $ unexpectedHere "duplicate NULL/NOT NULL option in XMLTABLE column"
                parseXmlColOpts seenPath seenDef True acc
            pure (reverse acc)

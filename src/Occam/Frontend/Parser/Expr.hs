{- | Pratt expression parser plus type names, windows, ordering, and index keys.

Upstream docs & tag-pinned sources:
- PostgreSQL 18 (REL_18_0, src/backend/parser/gram.y#L14824,#L14945,#L15747): https://www.postgresql.org/docs/18/sql-expressions.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_yacc.yy#L10278,#L10467,#L10529,#L10651): https://dev.mysql.com/doc/refman/8.4/en/expressions.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_yacc.yy#L1168): https://mariadb.com/kb/en/expressions/
- SQLite 3.53 (version-3.53.3, src/parse.y): https://www.sqlite.org/lang_expr.html
- DuckDB 1.5 (v1.5.5, third_party/libpg_query/grammar/grammar.y#L160): https://duckdb.org/docs/1.5/sql/expressions/overview
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/Lexer.cpp#L454): https://clickhouse.com/docs/sql-reference/syntax#expressions
-}
module Occam.Frontend.Parser.Expr (
    precOther,
    precMul,
    parseExpr,
    parseExprPrec,
    parseExprUntil,
    parseExprBeforeClause,
    parseBitExpr,
    parseClickHousePartition,
    parseTypeName,
    parseTypeNameBeforeCollation,
    parseWindowSpec,
    parseWindowRef,
    parseOrderItem,
    parseSortDirection,
    parseNullsOrder,
    parseSettingItem,
    parseLiteralSettingValue,
    parseSignedNumberLiteral,
    parseFunctionCallTail,
    parseFunctionApplication,
    parseFunctionArg,
    parseIndexKeyList,
    parseIndexKeyPart,
    parseOptionalConstraintName,
    exprCallbacks,
) where

import Control.Applicative ((<|>))
import Control.Monad (forM_, guard, replicateM, unless, void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Control.Monad.Trans.Maybe (MaybeT (..), runMaybeT)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (find, for_, traverse_)
import Data.Functor (($>))
import Data.Int (Int64)
import Data.List (isSuffixOf)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Data.Word (Word8)
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Context (isColumnsSelectorName, unquoteNamePart)
import Occam.Frontend.Lexer hiding (LiteralKind)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.SpecialFuncs (
    ExprCallbacks (..),
    parseFilterPredicate,
    parseNormalizationForm,
    tryParseSpecialScalarFunc,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..), mergeSpan, spanEnd, spanStart)
import Occam.Parser.Dialect (dialectCanonicalName)
import Occam.Parser.Grammar (
    BraceExprStyle (..),
    BuiltinGrammar (..),
    CollationStyle (..),
    ExprGrammar (..),
    GrammarProfile (..),
    IndexGrammar (..),
    IntervalStyle (..),
    MySQLPipesMode (..),
    NamedArgStyle (..),
    NullTreatmentStyle (..),
    OverFuncRestriction (..),
    StarModifierStyle (..),
    Support (..),
    SymbolicOperatorStyle (..),
    isSupported,
 )

-- ---------------------------------------------------------------------------
-- Pratt expression parser
-- ---------------------------------------------------------------------------

-- | Binding powers for the Pratt loop; higher binds tighter.
precOr
    , precXor
    , precAnd
    , precNot
    , precCompare
    , precMySQLPredicate
    , precSqliteRelational
    , precOther
    , precConcat
    , precBitOr
    , precBitAnd
    , precShift
    , precAdd
    , precMul
    , precPow
    , precMySQLConcat
    , precUnary
    , precCast ::
        Int
precOr = 1
precXor = 2
precAnd = 3
precNot = 4
precCompare = 5
-- MySQL-family comparisons can take an entire predicate as their operand.
precMySQLPredicate = precCompare + 1
precSqliteRelational = 6
precOther = 7
precBitOr = 8
precBitAnd = 9
precShift = 10
precConcat = 11
precAdd = 12
precMul = 13
precPow = 14
precMySQLConcat = 15
precUnary = 16
precCast = 17

-- | Parse a complete expression at the lowest precedence.
parseExpr :: P (Located Expr)
parseExpr = parseExprPrec 0

-- | Parse an expression whose operators bind at least as tightly as @minPrec@.
parseExprPrec :: Int -> P (Located Expr)
parseExprPrec = parseExprPrecWithin NoExprEnd

{- | The common MySQL-family bit_expr layer: parentheses and subqueries
accept a full expression, but comparisons/boolean operators do not
extend this layer. MariaDB uses it for system-time points.
-}
parseBitExpr :: P (Located Expr)
parseBitExpr = parseExprPrec precBitOr

data ExprEnd
    = NoExprEnd
    | RootExprEnd !(P Bool)
    | ClauseExprEnd !(P Bool)

-- An operator suffix (DuckDB's percent sign) may follow the outer expression
-- but must not interrupt an operand. A clause separator belongs to neither.
operandEnd :: ExprEnd -> ExprEnd
operandEnd end = case end of
    RootExprEnd _ -> NoExprEnd
    _ -> end

atExprEnd :: ExprEnd -> P Bool
atExprEnd = \case
    NoExprEnd -> pure False
    RootExprEnd endsHere -> endsHere
    ClauseExprEnd endsHere -> endsHere

parseExprPrecWithin :: ExprEnd -> Int -> P (Located Expr)
parseExprPrecWithin boundary minPrec =
    parsePrefix (operandEnd boundary) minPrec >>= infixLoopUntil boundary minPrec

-- | Leave a suffix at the root of the expression, not within a Pratt operand.
parseExprUntil :: P Bool -> P (Located Expr)
parseExprUntil endsHere = parseExprPrecWithin (RootExprEnd endsHere) 0

{- | Leave a caller-owned clause boundary even when parsing a Pratt operand.
Explicit parentheses and argument lists still start their own expression.
-}
parseExprBeforeClause :: P Bool -> P (Located Expr)
parseExprBeforeClause endsHere = parseExprPrecWithin (ClauseExprEnd endsHere) 0

{- | Parse an expression with a caller-owned tuple production at its root.
Only that parenthesized tuple may have a final comma.
-}
parseExprWithTrailingTuple :: P (Located Expr)
parseExprWithTrailingTuple =
    peekToken >>= \case
        Just TokLParen -> parseParenExpr NoExprEnd True >>= infixLoopUntil NoExprEnd 0
        _ -> parseExpr

{- | The shared ClickHouse 26.8 storage partition production used by the
lightweight DML tails and OPTIMIZE. The enclosing command owns PARTITION.
-}
parseClickHousePartition :: P (Located PartitionSelection)
parseClickHousePartition = withLocated do
    allPartitions <- matchWordCI "ALL"
    for_ allPartitions $ \tok ->
        throwParse
            ParseUnsupported
            (locSpan tok)
            "PARTITION ALL is not supported by this ClickHouse statement"
    matchWordCI "ID" >>= \case
        Just _ ->
            peekTok >>= \case
                Just (L sp (TokLiteral LitString raw)) ->
                    advanceTok $> PartitionId (L sp (Literal LitString raw))
                Just (L sp TokLBrace) -> rejectParameter sp
                _ -> unexpectedHere "expected a string literal after PARTITION ID"
        Nothing -> do
            peekTok >>= \case
                Just (L sp TokLBrace) -> rejectParameter sp
                _ -> pure ()
            value <- parseExprWithTrailingTuple
            if partitionValue (locValue value)
                then pure (PartitionValue value)
                else
                    throwParse
                        ParseUnexpectedToken
                        (locSpan value)
                        "expected a ClickHouse partition literal, tuple, or cast of one"
    where
        rejectParameter sp = throwParse ParseUnsupported sp "ClickHouse partition query parameters are not modeled"

        -- ParserPartition accepts a restricted outer AST shape, not a generic
        -- scalar expression. Tuple elements, however, can themselves be expressions.
        partitionValue = \case
            ExprParen e -> partitionValue (locValue e)
            ExprCast CastFunction e _ -> partitionValueAtom (locValue e)
            ExprCast CastDoubleColon e _ -> partitionValueAtom (locValue e)
            ExprCastExpr e (L _ (ExprLiteral (Literal LitString _))) -> partitionValueAtom (locValue e)
            e -> partitionValueAtom e

        partitionValueAtom = \case
            ExprParen e -> partitionValueAtom (locValue e)
            ExprTuple _ -> True
            ExprCall (L _ call)
                | Name [L _ part] <- locValue (functionName call)
                , namePartRaw part == "tuple" || namePartRaw part == "`tuple`" || namePartRaw part == "\"tuple\"" ->
                    True
            e -> literalValue e

        literalValue = \case
            ExprLiteral _ -> True
            ExprBoolean _ -> True
            ExprNull -> True
            ExprArray es -> all (literalValue . locValue) es
            ExprUnary op (L _ (ExprLiteral (Literal LitNumber _))) -> op == UnaryPositive || op == UnaryNegate
            _ -> False

infixLoopUntil :: ExprEnd -> Int -> Located Expr -> P (Located Expr)
infixLoopUntil boundary minPrec lhs =
    tryPostfix minPrec lhs >>= \case
        Just next -> continue next
        Nothing -> do
            atEnd <- atExprEnd boundary
            if atEnd
                then pure lhs
                else
                    peekInfix >>= \case
                        Just desc
                            | infixDescPrecedence desc >= minPrec ->
                                parseInfix (operandEnd boundary) desc lhs >>= continue
                        _ -> pure lhs
    where
        continue = infixLoopUntil boundary minPrec

data InfixKind
    = InfixBinary !BinaryOp
    | InfixIs
    | InfixBetween !Bool
    | InfixIn !Bool !InSubqueryOrigin
    | InfixLike !Bool !LikeOp

data InfixDesc = InfixDesc
    { infixDescKind :: !InfixKind
    , infixDescPrecedence :: !Int
    , infixDescRightAssoc :: !Bool
    }

peekInfix :: P (Maybe InfixDesc)
peekInfix = peekInfixAt 0

-- | Read the same operator grammar at a relative position without consuming it.
peekInfixAt :: Int -> P (Maybe InfixDesc)
peekInfixAt offset = runMaybeT (wordInfix <|> tokInfix)
    where
        plain op prec = InfixDesc (InfixBinary op) prec False
        predDesc kind = InfixDesc kind precCompare False

        wordInfix = do
            (_, raw) <- MaybeT (wordAt offset)
            grammar <- lift (asksGrammar gramExpr)
            desc <- case find (\(w, _) -> asciiEqCI w raw) (wordTable grammar) of
                Just (_, found) -> pure found
                Nothing
                    | asciiEqCI "GLOBAL" raw
                    , exprGlobalInSubquery grammar -> do
                        negated <- lift (wordIsAt (offset + 1) "NOT")
                        guard =<< lift (wordIsAt (offset + if negated then 2 else 1) "IN")
                        pure (predDesc (InfixIn negated InSubqueryGlobalWritten))
                    | otherwise -> do
                        guard (asciiEqCI "NOT" raw)
                        (_, nextRaw) <- MaybeT (wordAt (offset + 1))
                        (_, kind) <- MaybeT . pure $ find (\(w, _) -> asciiEqCI w nextRaw) (notWordTable grammar)
                        pure (predDesc kind)
            case infixDescKind desc of
                InfixBinary OpSoundsLike -> guard =<< lift (wordIsAt (offset + 1) "LIKE")
                InfixBinary OpMemberOf ->
                    guard =<< lift do
                        ofKeyword <- wordIsAt (offset + 1) "OF"
                        next <- peekTokAt (offset + 1)
                        pure (ofKeyword || fmap locValue next == Just TokLParen)
                InfixLike negated LikeSimilar -> guard =<< lift (wordIsAt (offset + if negated then 2 else 1) "TO")
                _ -> pure ()
            pure desc

        tokInfix = do
            L sp tok <- MaybeT (peekTokAt offset)
            exprGram <- lift (asksGrammar gramExpr)
            case tok of
                TokOperator raw
                    | usesPostgreSQLOperators exprGram
                    , unmodeledQuestionOperator raw ->
                        lift
                            (throwParse ParseUnsupported sp ("unmodeled PostgreSQL question-mark operator: " <> decodeBS raw))
                _ -> pure ()
            MaybeT (pure (tokenInfix exprGram tok))

        wordTable grammar =
            [ ("OR", plain OpOr precOr)
            , ("AND", plain OpAnd precAnd)
            , ("IS", predDesc InfixIs)
            , ("BETWEEN", predDesc (InfixBetween False))
            , ("IN", predDesc (InfixIn False InSubqueryWritten))
            ]
                ++ [("XOR", plain OpXor precXor) | isSupported (exprLogicalXor grammar)]
                ++ [("SOUNDS", plain OpSoundsLike precMySQLPredicate) | isSupported (exprSoundsLike grammar)]
                ++ [("MEMBER", plain OpMemberOf precMySQLPredicate) | isSupported (exprMemberOf grammar)]
                ++ [ (word, plain op precMul)
                   | isSupported (exprWordArithmetic grammar)
                   , (word, op) <- [("DIV", OpIntDiv), ("MOD", OpMod)]
                   ]
                ++ [(word, predDesc (InfixLike False op)) | (word, op) <- patternWords grammar False]

        notWordTable grammar =
            [ ("BETWEEN", InfixBetween True)
            , ("IN", InfixIn True InSubqueryWritten)
            ]
                ++ [(word, InfixLike True op) | (word, op) <- patternWords grammar True]

        patternWords grammar negated =
            [("LIKE", LikeLike)]
                ++ [("SIMILAR", LikeSimilar) | isSupported (exprSimilarTo grammar)]
                ++ [ (word, op)
                   | (word, op) <-
                        [ ("ILIKE", LikeILike)
                        , ("GLOB", LikeGlob)
                        , ("REGEXP", LikeRegexp)
                        , ("RLIKE", LikeRegexp)
                        , ("MATCH", LikeMatch)
                        ]
                   , let keyword = if negated then "NOT " <> word else word
                   , Set.member keyword (exprPatternKeywords grammar)
                   ]

tokenInfix :: ExprGrammar -> Token -> Maybe InfixDesc
tokenInfix exprGram = \case
    TokEq -> plain OpEq precCompare
    TokPlus -> plain OpAdd precAdd
    TokMinus -> plain OpSub precAdd
    TokStar -> plain OpMul precMul
    TokSlash -> plain OpDiv precMul
    TokArrow -> plain OpJsonGet (ordinaryOperatorPrecedence exprGram precConcat)
    TokDoubleArrow -> plain OpJsonGetText (ordinaryOperatorPrecedence exprGram precConcat)
    TokQuestion | usesPostgreSQLOperators exprGram -> plain OpJsonbExists precOther
    TokColonEq -> Just (InfixDesc (InfixBinary (OpCustom ":=")) 0 True)
    TokOperator raw -> operatorInfix exprGram raw
    _ -> Nothing
    where
        plain op prec = Just (InfixDesc (InfixBinary op) prec False)

operatorInfix :: ExprGrammar -> ByteString -> Maybe InfixDesc
operatorInfix exprGram = \case
    "<" -> binary OpLt relationalPrecedence
    "<=" -> binary OpLtEq relationalPrecedence
    ">" -> binary OpGt relationalPrecedence
    ">=" -> binary OpGtEq relationalPrecedence
    "<>" -> binary OpNotEq precCompare
    "!=" -> binary OpNotEq precCompare
    "~~" -> ordinary (OpCustom "~~") precCompare
    "!~~" -> ordinary (OpCustom "!~~") precCompare
    "~~*" -> ordinary (OpCustom "~~*") precCompare
    "!~~*" -> ordinary (OpCustom "!~~*") precCompare
    "~" -> ordinary OpRegexMatch precCompare
    "~*" -> ordinary OpRegexIMatch precCompare
    "!~" -> ordinary OpRegexNotMatch precCompare
    "!~*" -> ordinary OpRegexNotIMatch precCompare
    "||" -> case exprSymbolicOperators exprGram of
        SharedSymbolicOperators -> binary OpConcat precConcat
        PostgreSQLSymbolicOperators -> binary OpConcat precOther
        MySQLSymbolicOperators PipesAsOr -> binary OpOr precOr
        MySQLSymbolicOperators PipesAsConcat -> binary OpConcat precMySQLConcat
        MySQLSymbolicOperators PipesModeUnknown -> Nothing -- Unit parser preserves it as opaque.
    "&&" -> case exprSymbolicOperators exprGram of
        SharedSymbolicOperators -> binary OpOverlap precConcat
        PostgreSQLSymbolicOperators -> binary OpOverlap precOther
        MySQLSymbolicOperators _ -> binary OpAnd precAnd
    "@>" -> ordinary OpContains precConcat
    "<@" -> ordinary OpContainedBy precConcat
    "->" -> ordinary OpJsonGet precConcat
    "->>" -> ordinary OpJsonGetText precConcat
    "#>" -> ordinary OpJsonPathGet precConcat
    "#>>" -> ordinary OpJsonPathGetText precConcat
    "%" -> binary OpMod precMul
    "//" -> binary OpIntDiv precMul
    "^"
        | not (isSupported (exprCaret exprGram)) -> Nothing
        | exprCaretIsBitXor exprGram -> binary OpBitXor precPow
        | otherwise -> binary OpPow precPow
    "**"
        | usesPostgreSQLOperators exprGram -> binary (OpCustom "**") precOther
        | otherwise -> binary OpPow precPow
    "<<" -> binary OpShiftLeft (bitwise precShift)
    ">>" -> binary OpShiftRight (bitwise precShift)
    "|" -> binary OpBitOr (bitwise precBitOr)
    "&" -> binary OpBitAnd (bitwise precBitAnd)
    "#" -> binary OpBitXor (bitwise precBitAnd)
    raw -> binary (OpCustom raw) precOther
    where
        binary op prec = Just (InfixDesc (InfixBinary op) prec (op == OpPow && exprPowerRightAssociative exprGram))
        ordinary op otherPrec = binary op (ordinaryOperatorPrecedence exprGram otherPrec)
        -- SQLite groups MATCH/LIKE/equality together, below relational operators.
        relationalPrecedence
            | isSupported (exprSqlitePredicates exprGram) = precSqliteRelational
            | otherwise = precCompare
        bitwise prec
            | exprBitwiseGenericPrec exprGram = precOther
            | otherwise = prec

-- PostgreSQL's "any other operator" band is left-associative. In that
-- dialect JSON extraction, containment, concatenation and regex operators
-- must not bind more or less tightly than the bare JSONB existence operator.
ordinaryOperatorPrecedence :: ExprGrammar -> Int -> Int
ordinaryOperatorPrecedence grammar otherPrec
    | usesPostgreSQLOperators grammar = precOther
    | otherwise = otherPrec

unmodeledQuestionOperator :: ByteString -> Bool
unmodeledQuestionOperator raw = BS.elem 63 raw && raw `notElem` ["?|", "?&"]

usesPostgreSQLOperators :: ExprGrammar -> Bool
usesPostgreSQLOperators = (== PostgreSQLSymbolicOperators) . exprSymbolicOperators

parseInfix :: ExprEnd -> InfixDesc -> Located Expr -> P (Located Expr)
parseInfix endsHere desc lhs = case infixDescKind desc of
    InfixBinary OpMemberOf -> do
        _ <- expectWordCI "MEMBER"
        _ <- matchWordCI "OF"
        -- The required delimiter encloses a simple expression. Extra
        -- parentheses can contain a full expression or a scalar subquery.
        rhs <- withLocated (inParens (ExprParen <$> parseMySQLMemberOperand))
        pure (L (mergeSpan (locSpan lhs) (locSpan rhs)) (ExprBinary OpMemberOf lhs rhs))
    InfixBinary op -> do
        tok <- advanceTok
        when (op == OpSoundsLike) (void (expectWordCI "LIKE"))
        when (op == OpJsonbExists && isExpansionOperand lhs) $
            throwParse ParseUnexpectedToken (locSpan tok) "wildcard expansion cannot be an operand of '?'"
        when (op == OpCustom ":=") do
            _ <- requireSupport (exprColonEqAssign . gramExpr) (locSpan lhs) "':=' assignment"
            case locValue lhs of
                ExprParam ParamUser _ -> pure ()
                _ -> throwParse ParseUnsupported (locSpan lhs) "':=' assignment requires a @user_variable target"
        mQuantifier <- currentHeadWord
        case mQuantifier of
            Just q
                | isComparisonOp op
                , wordIn ["ANY", "ALL", "SOME"] q -> do
                    _ <- advanceTok
                    let quant
                            | asciiEqCI "ALL" q = QuantAll
                            | asciiEqCI "SOME" q = QuantSome
                            | otherwise = QuantAny
                    rhs <- parseAnyAllOperand
                    pure (L (mergeSpan (locSpan lhs) (locSpan rhs)) (ExprQuantified quant op lhs rhs))
            _ -> do
                let nextPrec =
                        if infixDescRightAssoc desc
                            then infixDescPrecedence desc
                            else infixDescPrecedence desc + 1
                rhs <- parseExprPrecWithin endsHere nextPrec
                when (op == OpJsonbExists && isExpansionOperand rhs) $
                    throwParse ParseUnexpectedToken (locSpan rhs) "wildcard expansion cannot be an operand of '?'"
                pure (L (mergeSpan (locSpan lhs) (locSpan rhs)) (ExprBinary op lhs rhs))
    InfixIs -> do
        _ <- expectWordCI "IS"
        negated <- isJust <$> matchWordCI "NOT"
        sqlite <- allowSupport (exprSqlitePredicates . gramExpr)
        if sqlite then parseSqliteIs negated else parseStandardIs negated
        where
            parseSqliteIs negated = do
                spelledDistinct <- isJust <$> whenWord "DISTINCT" (expectWordCI "FROM")
                rhs <- parseExprPrecWithin endsHere (precCompare + 1)
                let expr = case locValue rhs of
                        ExprNull | not spelledDistinct -> ExprIsNull negated lhs
                        ExprBoolean True | not spelledDistinct -> ExprIsTrue negated lhs
                        ExprBoolean False | not spelledDistinct -> ExprIsFalse negated lhs
                        _ -> ExprIsDistinct (negated == spelledDistinct) lhs rhs
                pure (L (mergeSpan (locSpan lhs) (locSpan rhs)) expr)

            parseStandardIs negated = evalContT do
                onWord "DISTINCT" do
                    _ <- expectWordCI "FROM"
                    rhs <- parseExprPrecWithin endsHere (precCompare + 1)
                    pure (L (mergeSpan (locSpan lhs) (locSpan rhs)) (ExprIsDistinct negated lhs rhs))
                onWordTok "NULL" \tok -> pure (L (mergeSpan (locSpan lhs) (locSpan tok)) (ExprIsNull negated lhs))
                onWordTok "TRUE" \tok -> pure (L (mergeSpan (locSpan lhs) (locSpan tok)) (ExprIsTrue negated lhs))
                onWordTok "FALSE" \tok -> pure (L (mergeSpan (locSpan lhs) (locSpan tok)) (ExprIsFalse negated lhs))
                onWordTok "UNKNOWN" \tok -> pure (L (mergeSpan (locSpan lhs) (locSpan tok)) (ExprIsUnknown negated lhs))
                exitIfJust tryParseIsNormalized \(mForm, tok) -> do
                    _ <- requireSupport (builtinNormalize . gramBuiltins) (locSpan tok) "IS NORMALIZED"
                    pure (L (mergeSpan (locSpan lhs) (locSpan tok)) (ExprIsNormalized negated mForm lhs))
                lift (unexpectedHere "expected NULL, TRUE, FALSE, UNKNOWN, DISTINCT FROM, or NORMALIZED after IS")
            tryParseIsNormalized = evalContT do
                onWordTok "NORMALIZED" \tok -> pure (Just (Nothing, tok))
                isFormThenNorm <- lift (wordIsAt 1 "NORMALIZED")
                unless isFormThenNorm (earlyExit Nothing)
                lift $
                    parseNormalizationForm >>= traverse \form -> do
                        tok <- expectWordCI "NORMALIZED"
                        pure (Just form, tok)
    InfixBetween negated -> do
        when negated (void (expectWordCI "NOT"))
        _ <- expectWordCI "BETWEEN"
        low <- parseExprPrecWithin endsHere (precCompare + 1)
        _ <- expectWordCI "AND"
        high <- parseExprPrecWithin endsHere (precCompare + 1)
        pure (L (mergeSpan (locSpan lhs) (locSpan high)) (ExprBetween negated lhs low high))
    InfixIn negated origin -> do
        let global = origin == InSubqueryGlobalWritten
        when global (void (expectWordCI "GLOBAL"))
        when negated (void (expectWordCI "NOT"))
        _ <- expectWordCI "IN"
        next <- peekToken
        shorthand <- asksGrammar (exprSqliteInTable . gramExpr)
        predicate <-
            if not global && shorthand && next /= Just TokLParen
                then ExprInSubquery negated InSubqueryTableShorthand lhs <$> inSubqueryP parseSqliteInTable
                else inParens do
                    isQuery <- queryStartsAt 0
                    if isQuery
                        then ExprInSubquery negated origin lhs <$> parseQueryHook WrappedOperand
                        else do
                            when global (unexpectedHere "expected a subquery for GLOBAL IN")
                            mClose <- peekToken
                            items <- case mClose of
                                Just TokRParen -> do
                                    _ <- requireSupport (exprEmptyInList . gramExpr) (locSpan lhs) "empty IN () list"
                                    pure []
                                _ -> parseCommaSeparated parseExpr
                            pure (ExprInList negated lhs items)
        locatedSpanning (locSpan lhs) predicate
    InfixLike negated likeOp -> do
        when negated (void (expectWordCI "NOT"))
        _ <- advanceTok
        when (likeOp == LikeSimilar) (void (expectWordCI "TO"))
        rhs <- parseExprPrecWithin endsHere (precCompare + 1)
        -- Bare mixed chains differ across the MySQL family. Explicit
        -- parentheses give a separate AST node and make the grouping clear.
        when (likeOp == LikeLike) $
            forM_ [lhs, rhs] \operand -> case locValue operand of
                ExprBinary OpSoundsLike _ _ ->
                    throwParse ParseUnsupported (locSpan operand) "parenthesize SOUNDS LIKE when mixing with LIKE"
                _ -> pure ()
        escapeExpr <- whenWordTok "ESCAPE" \tok -> do
            when (likeOp == LikeSimilar) $
                void (requireSupport (exprSimilarToEscape . gramExpr) (locSpan tok) "SIMILAR TO ... ESCAPE")
            parseExprPrecWithin endsHere (precCompare + 1)
        let endLoc = maybe (locSpan rhs) locSpan escapeExpr
        pure
            (L (ByteSpan (spanStart (locSpan lhs)) (spanEnd endLoc)) (ExprLike negated likeOp lhs rhs escapeExpr))

-- MySQL's simple_expr includes column JSON extraction, even though the
-- general Pratt table groups these tokens below this operand's floor.
parseMySQLMemberOperand :: P (Located Expr)
parseMySQLMemberOperand = do
    lhs <- parseExprPrec precMySQLConcat
    next <- peekToken
    case (locValue lhs, next) of
        (ExprColumn _, Just TokArrow) -> extraction lhs OpJsonGet
        (ExprColumn _, Just TokDoubleArrow) -> extraction lhs OpJsonGetText
        _ -> pure lhs
    where
        extraction lhs op = do
            _ <- advanceTok
            peekTok >>= \case
                Just (L sp (TokLiteral LitString raw)) -> do
                    _ <- advanceTok
                    let path = L sp (ExprLiteral (Literal LitString raw))
                    pure (L (mergeSpan (locSpan lhs) sp) (ExprBinary op lhs path))
                _ -> unexpectedHere "expected a JSON path string literal"

-- A bare '*' or expression.* cannot be a binary operand. A qualified
-- relation reference t.* can be a composite value, and count(*) is a call.
isExpansionOperand :: Located Expr -> Bool
isExpansionOperand (L _ expr) = case expr of
    ExprStar -> True
    ExprFieldStar _ -> True
    ExprParen inner -> isExpansionOperand inner
    _ -> False

isComparisonOp :: BinaryOp -> Bool
isComparisonOp = (`elem` [OpEq, OpNotEq, OpLt, OpLtEq, OpGt, OpGtEq])

parseAnyAllOperand :: P (Located Expr)
parseAnyAllOperand = withLocated $ inParens do
    isQuery <- queryStartsAt 0
    if isQuery
        then ExprSubquery <$> parseQueryHook WrappedOperand
        else ExprParen <$> parseExpr

tryPostfix :: Int -> Located Expr -> P (Maybe (Located Expr))
tryPostfix minPrec lhs = runMaybeT do
    guard (precCast >= minPrec)
    L _ tok <- MaybeT peekTok
    case tok of
        TokOperator "!" -> do
            guard =<< lift (allowSupport (exprFactorialPostfix . gramExpr))
            lift (advanceTok *> locatedSpanning (locSpan lhs) (ExprUnary UnaryFactorial lhs))
        TokDoubleColon -> lift do
            t <- expectTok TokDoubleColon
            _ <- requireSupport (exprColonCast . gramExpr) (locSpan t) ":: cast"
            typeName <- parseTypeName
            pure (L (mergeSpan (locSpan lhs) (locSpan typeName)) (ExprCast CastDoubleColon lhs typeName))
        TokDotColon -> lift do
            t <- expectTok TokDotColon
            _ <- requireSupport (exprDotColonCast . gramExpr) (locSpan t) ".: typed path cast"
            typeName <- parseTypeName
            pure (L (mergeSpan (locSpan lhs) (locSpan typeName)) (ExprCast CastDotColon lhs typeName))
        TokLBracket -> lift do
            _ <- expectTok TokLBracket
            mt <- peekToken
            lower <- if mt == Just TokColon || mt == Just TokRBracket then pure Nothing else Just <$> parseExpr
            hasStep <- asksGrammar (exprSubscriptStep . gramExpr)
            slice <- whenTok TokColon do
                upperTok <- peekToken
                following <- fmap locValue <$> peekTokAt 1
                upper <-
                    if upperTok == Just TokRBracket || (hasStep && upperTok == Just TokColon)
                        then pure Nothing
                        else
                            if hasStep && upperTok == Just TokMinus && following == Just TokColon
                                then advanceTok $> Nothing
                                else Just <$> parseExpr
                step <- if hasStep then whenTok TokColon parseExpr else pure Nothing
                pure (upper, step)
            close <- expectTok TokRBracket
            let sp = ByteSpan (spanStart (locSpan lhs)) (spanEnd (locSpan close))
                (upper, step) = fromMaybe (Nothing, Nothing) slice
            pure (L sp (ExprSubscript lhs lower upper step))
        TokDot -> lift do
            _ <- expectTok TokDot
            peekTok >>= \case
                Just (L sp TokStar) -> do
                    _ <- requireSupport (exprCompositeWildcard . gramExpr) sp "composite .* expansion"
                    _ <- advanceTok
                    base <- locatedSpanning (locSpan lhs) (ExprFieldStar lhs)
                    parseOptionalWildcardModifier base
                Just (L sp (TokLiteral LitNumber raw))
                    | BS.all (\b -> b >= 48 && b <= 57) raw -> do
                        _ <- requireSupport (exprTupleFieldIndex . gramExpr) sp "tuple field index"
                        advanceTok *> locatedSpanning (locSpan lhs) (ExprFieldIndex lhs (L sp raw))
                _ -> do
                    part <- parseNamePart
                    locatedSpanning (locSpan lhs) (ExprField lhs part)
        TokWord wt
            | Just uw <- unquotedWord wt
            , asciiEqCI "COLLATE" (wordRaw uw) -> do
                guard =<< lift (asksGrammar ((== CollationExpressionName) . exprCollationStyle . gramExpr))
                next <- lift (peekTokAt 1)
                guard (fmap locValue next /= Just TokEq)
                lift do
                    _ <- advanceTok
                    collation <- parseName
                    pure (L (mergeSpan (locSpan lhs) (locSpan collation)) (ExprCollate lhs collation))
            | Just uw <- unquotedWord wt
            , precCompare >= minPrec
            , let word = asciiUpperBS (wordRaw uw)
            , word `elem` ["ISNULL", "NOTNULL", "NOT"] -> do
                guard =<< lift (allowSupport (exprSqlitePredicates . gramExpr))
                when (word == "NOT") (guard =<< lift (wordIsAt 1 "NULL"))
                lift do
                    _ <- advanceTok
                    when (word == "NOT") (void advanceTok)
                    locatedSpanning (locSpan lhs) (ExprIsNull (word /= "ISNULL") lhs)
        _ -> MaybeT (pure Nothing)

parsePrefix :: ExprEnd -> Int -> P (Located Expr)
parsePrefix endsHere minPrec = do
    mt <- peekTok
    case mt of
        Nothing -> unexpectedHere "expected an expression"
        Just (L sp tok) -> case tok of
            TokLiteral kind raw -> do
                _ <- advanceTok
                let mainLit = L sp (Literal kind raw)
                case kind of
                    LitUnicodeString -> do
                        mEsc <- whenWord "UESCAPE" parseUnicodeEscapeLiteral
                        pure $ case mEsc of
                            Just esc@(L escSp _) -> L (mergeSpan sp escSp) (ExprUnicodeEscape mainLit esc)
                            Nothing -> L sp (ExprLiteral (Literal kind raw))
                    _ -> pure (L sp (ExprLiteral (Literal kind raw)))
            TokParam raw -> patternExpr sp (ExprParam ParamPositional raw)
            TokQuestion -> do
                postgres <- asksGrammar (usesPostgreSQLOperators . gramExpr)
                when postgres $
                    throwParse
                        ParseUnexpectedToken
                        sp
                        "bare '?' is only modeled as an infix PostgreSQL operator; use $n for a parameter"
                patternExpr sp (ExprParam ParamPositional "?")
            TokUserVar raw -> patternExpr sp (ExprParam ParamUser raw)
            TokSysVar raw -> patternExpr sp (ExprParam ParamSystem raw)
            TokStar -> advanceTok *> parseOptionalWildcardModifier (L sp ExprStar)
            TokPlus -> unaryExpr UnaryPositive precUnary
            TokMinus -> unaryExpr UnaryNegate precUnary
            TokOperator "~" -> unaryExpr UnaryBitNot precUnary
            TokLParen -> parseParenExpr endsHere False
            TokLBracket -> parseBracketExpr
            TokLBrace ->
                asksGrammar (exprBraceStyle . gramExpr) >>= \case
                    BraceExprDuckStruct -> parseStructLiteral
                    BraceExprClickHouseParameter -> parseClickHouseValueParameter
                    -- Preserve the existing diagnostic for other profiles.
                    BraceExprNone -> do
                        dialect <- gets (dialectCanonicalName . psProfile)
                        throwParse ParseUnsupported sp ("struct literal is not supported by " <> dialect)
            TokWord wt -> case unquotedWord wt of
                Just uw -> parseWordExpr endsHere minPrec sp (wordRaw uw)
                Nothing -> parseName >>= nameSuffix
            _ -> unexpectedHere "expected an expression"
    where
        patternExpr sp value = advanceTok $> L sp value
        parseUnicodeEscapeLiteral = do
            mt <- peekTok
            case mt of
                Just (L escSp (TokLiteral LitString escRaw)) ->
                    advanceTok $> L escSp (Literal LitString escRaw)
                _ -> unexpectedHere "expected single-quoted string literal after UESCAPE"
        unaryExpr op prec = do
            start <- currentSpan
            _ <- advanceTok
            operand <- parseExprPrecWithin endsHere prec
            pure (L (ByteSpan (spanStart start) (spanEnd (locSpan operand))) (ExprUnary op operand))

parseWordExpr :: ExprEnd -> Int -> ByteSpan -> ByteString -> P (Located Expr)
parseWordExpr endsHere minPrec sp raw
    | asciiEqCI "NULL" raw = advanceTok $> L sp ExprNull
    | asciiEqCI "TRUE" raw = advanceTok $> L sp (ExprBoolean True)
    | asciiEqCI "FALSE" raw = advanceTok $> L sp (ExprBoolean False)
    | asciiEqCI "DEFAULT" raw = advanceTok $> L sp ExprDefault
    | asciiEqCI "NOT" raw = do
        notForbidsHigher <- asksGrammar (exprNotForbidsHigherPrec . gramExpr)
        when (notForbidsHigher && minPrec > precNot) $
            throwParse ParseUnexpectedToken sp "NOT requires parentheses in this operand"
        _ <- advanceTok
        operand <- parseExprPrecWithin endsHere precNot
        locatedSpanning sp (ExprUnary UnaryNot operand)
    | asciiEqCI "CASE" raw = withLocated (ExprCase <$> parseCaseExpr)
    | asciiEqCI "CAST" raw = withLocated parseCastExpr
    | asciiEqCI "TRY_CAST" raw = do
        mOpen <- peekTokAt 1
        case mOpen of
            Just (L _ TokLParen) -> withLocated parseTryCastExpr
            _ -> parseName >>= nameSuffix
    | asciiEqCI "POSITION" raw = do
        mOpen <- peekTokAt 1
        case mOpen of
            Just (L _ TokLParen) -> withLocated parsePositionExpr
            _ -> parseName >>= nameSuffix
    | asciiEqCI "LAMBDA" raw =
        asksGrammar (exprLambdaKeyword . gramExpr) >>= maybe parseNameOrLambda parseKeywordLambda
    | asciiEqCI "EXISTS" raw = withLocated parseExistsExpr
    | asciiEqCI "ARRAY" raw = do
        mNext <- peekTokAt 1
        case mNext of
            Just (L _ TokLBracket) -> withLocated (advanceTok *> (ExprArray <$> parseBracketArrayItems))
            Just (L _ TokLParen) -> withLocated do
                _ <- advanceTok
                postgres <- asksGrammar (usesPostgreSQLOperators . gramExpr)
                if postgres
                    then inParens (ExprArrayQuery <$> parseQueryHook WrappedOperand)
                    else ExprArray <$> parseOptionalParenList parseExpr
            _ -> parseName >>= nameSuffix
    | wordIn ["DATE", "TIME", "TIMESTAMP"] raw = do
        mNext <- peekTokAt 1
        case mNext of
            Just (L litSp (TokLiteral LitString litRaw)) -> do
                _ <- advanceTok
                _ <- advanceTok
                pure (L (mergeSpan sp litSp) (ExprTypedString raw (L litSp (Literal LitString litRaw))))
            _ -> parseName >>= nameSuffix
    | asciiEqCI "INTERVAL" raw = parseIntervalExpr
    | BS.isPrefixOf "_" raw = do
        allowCharset <- allowSupport (exprCharsetStringIntroducer . gramExpr)
        mNext <- peekTokAt 1
        case mNext of
            Just (L litSp (TokLiteral kind litRaw))
                | allowCharset && kind /= LitNumber -> do
                    _ <- advanceTok
                    _ <- advanceTok
                    pure (L (mergeSpan sp litSp) (ExprCharsetString raw (L litSp (Literal kind litRaw))))
            _ -> parseNameOrLambda
    | otherwise = parseNameOrLambda
    where
        parseNameOrLambda = do
            allowLambda <- allowSupport (exprLambdaArrow . gramExpr)
            mArrow <- peekTokAt 1
            case mArrow of
                Just (L _ TokArrow) | allowLambda -> do
                    param <- parseNamePart
                    _ <- expectTok TokArrow
                    body <- parseExprPrecWithin endsHere 0
                    pure (L (mergeSpan (locSpan param) (locSpan body)) (ExprLambda [param] body))
                _ -> parseName >>= nameSuffix

        parseKeywordLambda nonColumnIds = do
            _ <- advanceTok
            first <- parseLambdaParam
            rest <- manyPrefix commaStartsParam parseLambdaParam
            _ <- matchTok TokComma
            _ <- expectTok TokColon
            body <- parseExprPrecWithin endsHere 0
            pure (L (mergeSpan sp (locSpan body)) (ExprLambda (first : rest) body))
            where
                parseLambdaParam = do
                    mWord <- currentWord
                    for_ mWord \(tok, name) ->
                        when (Set.member (asciiUpperBS name) nonColumnIds) $
                            throwParse ParseUnexpectedToken (locSpan tok) "expected a lambda parameter"
                    parseNamePart
                commaStartsParam = do
                    comma <- (== Just TokComma) <$> peekToken
                    next <- fmap locValue <$> peekTokAt 1
                    if comma && next /= Just TokColon then matchTok TokComma else pure Nothing

        parseIntervalExpr = do
            style <- asksGrammar (exprIntervalStyle . gramExpr)
            next <- peekTokAt 1
            case style of
                IntervalNone -> asName
                IntervalPostgreSQL -> case next of
                    Just (L _ TokLParen) -> parsePgPrecisionInterval
                    Just (L litSp (TokLiteral LitString litRaw)) ->
                        parseLiteralInterval litSp LitString litRaw parseOptionalPgIntervalUnit
                    _ -> asName
                IntervalMySQL -> do
                    -- A scalar query owns its ORDER BY and other commas.
                    -- A parenthesized query followed by an argument comma
                    -- is instead an expression inside the lookup call.
                    mArgs <- case next of
                        Just (L _ TokLParen) -> do
                            scalarQuery <- queryStartsAt 2
                            if scalarQuery then pure Nothing else intervalGroupEnd 1
                        _ -> pure Nothing
                    case mArgs of
                        Just (_, True) -> asName
                        _ -> parseIntervalValue mysqlIntervalUnits
                IntervalDuckDB -> case next of
                    Just (L litSp (TokLiteral litKind litRaw))
                        | litKind `elem` [LitString, LitNumber] ->
                            parseLiteralInterval litSp litKind litRaw parseOptionalAnyIntervalUnit
                    Just (L parenSp TokLParen) -> do
                        _ <- advanceTok
                        _ <- expectTok TokLParen
                        -- This pair encloses an expression, not a query.
                        -- A further pair may form a scalar subquery expression.
                        startsParen <- (== Just TokLParen) <$> peekToken
                        unless startsParen do
                            startsQuery <- queryStartsAt 0
                            when startsQuery (unexpectedHere "expected an expression in DuckDB INTERVAL")
                        inner <- parseExpr
                        _ <- expectTok TokRParen
                        paren <- locatedSpanning parenSp (ExprParen inner)
                        finishInterval paren =<< parseOptionalAnyIntervalUnit
                    _ -> asName
                IntervalClickHouse -> case next of
                    Just (L litSp (TokLiteral LitString litRaw)) -> do
                        numeric <- clickHouseNumericString litRaw
                        if numeric
                            then parseIntervalValue clickHouseIntervalUnits
                            -- Keep the existing packed-string representation.
                            -- Its inner syntax and compound TO ranges are separate.
                            else parseLiteralInterval litSp LitString litRaw (parseSimpleUnit clickHouseIntervalUnits)
                    _ -> do
                        temporal <- clickHouseIntervalPrefix next
                        if temporal then parseIntervalValue clickHouseIntervalUnits else asName
            where
                asName = parseName >>= nameSuffix
                finishInterval inner unit =
                    locatedSpanning sp (ExprInterval inner (maybe IntervalUnqualified IntervalUnit unit))
                -- PostgreSQL: ConstInterval '(' Iconst ')' Sconst. A bare
                -- INTERVAL followed by '(' is not a function name here.
                parsePgPrecisionInterval = do
                    _ <- advanceTok
                    _ <- expectTok TokLParen
                    precision <-
                        peekTok >>= \case
                            Just (L precisionSpan (TokLiteral LitNumber numeric))
                                | Just value <- pgIntervalPrecision numeric ->
                                    advanceTok $> L precisionSpan value
                            _ -> unexpectedHere "expected an unsigned PostgreSQL integer interval precision"
                    _ <- expectTok TokRParen
                    inner <-
                        peekTok >>= \case
                            Just (L _ (TokLiteral kind _))
                                | kind `elem` [LitString, LitEscapeString, LitDollarString, LitUnicodeString] ->
                                    parsePrefix endsHere minPrec
                            _ -> unexpectedHere "expected a PostgreSQL interval string after precision"
                    -- This production has no opt_interval suffix, and these
                    -- field keywords require AS when used as output aliases.
                    unit <- wordAt 0
                    when (maybe False (wordIn pgIntervalUnits . snd) unit) $
                        unexpectedHere "interval fields cannot follow a prefixed precision"
                    locatedSpanning sp (ExprInterval inner (IntervalPrefixPrecision precision))
                parseLiteralInterval litSp kind litRaw unit = do
                    _ <- advanceTok
                    _ <- advanceTok
                    finishInterval (L litSp (ExprLiteral (Literal kind litRaw))) =<< unit
                parseIntervalValue units = do
                    _ <- advanceTok
                    inner <- parseExpr
                    unit <- parseSimpleUnit units >>= maybe (unexpectedHere "expected interval unit") pure
                    finishInterval inner (Just unit)
                parseSimpleUnit units =
                    fmap (\(tok, unit) -> L (locSpan tok) unit) <$> matchAnyWordCI units

        -- After an operand name, a unit, postfix, or operator cannot follow
        -- an implicit alias of the column INTERVAL. Commit there and let
        -- Pratt parse the operand once, including its nested expressions.
        -- A clause such as FROM still belongs to the surrounding statement.
        clickHouseIntervalPrefix = \case
            Just (L _ (TokLiteral _ _)) -> pure True
            Just (L _ TokLBrace) -> pure True
            Just wt@(L _ (TokWord _))
                | maybe False (asciiEqCI "AS") (headWordOf (locValue wt)) -> pure False
                | maybe False (asciiEqCI "CASE") (headWordOf (locValue wt)) -> pure True
                | otherwise -> do
                    allowed <-
                        if maybe False (wordIn ["CAST", "TRY_CAST", "ARRAY", "EXISTS"]) (headWordOf (locValue wt))
                            then pure True
                            else tokenStartsBareAliasP (Just wt)
                    if allowed
                        then do
                            unit <- clickHouseUnitAt 2
                            continuation <- fmap locValue <$> peekTokAt 2
                            case continuation of
                                Just tok | tok `elem` [TokLParen, TokLBracket, TokDot, TokDoubleColon, TokDotColon] -> pure True
                                Just (TokLiteral _ _) -> pure True
                                _ -> if unit then pure True else isJust <$> peekInfixAt 2
                        else pure False
            -- A sign, parentheses or brackets can also continue the column
            -- or function named INTERVAL. Keep the bounded primary/postfix
            -- discrimination for these genuinely overlapping prefixes.
            Just (L _ tok)
                | tok `elem` [TokPlus, TokMinus, TokLParen, TokLBracket] ->
                    intervalOperandEnd 1 >>= maybe (pure False) clickHouseUnitAt
            _ -> pure False

        clickHouseUnitAt offset =
            maybe False (wordIn clickHouseIntervalUnits . snd) <$> wordAt offset

        -- The engine gives a quoted number the expression form, not the
        -- packed-string form. Recognize the simple numeric payload with the
        -- existing lexer; escaped/compound payloads keep their original path.
        clickHouseNumericString rawString = do
            profile <- gets psProfile
            let lexed = lexSQL profile (BS.dropEnd 1 (BS.drop 1 rawString))
                tokens = filter (not . isTriviaToken) (map locValue (V.toList (lexTokens lexed)))
            pure $
                isNothing (lexError lexed) && case tokens of
                    [TokLiteral LitNumber _] -> True
                    [sign, TokLiteral LitNumber _] -> sign == TokPlus || sign == TokMinus
                    _ -> False

        parseOptionalPgIntervalUnit =
            matchAnyWordCI pgIntervalUnits >>= \case
                Nothing -> pure Nothing
                Just (uTok, uWord) -> do
                    void (whenTok TokLParen (parseExpr <* expectTok TokRParen))
                    void
                        ( whenWord
                            "TO"
                            ( matchAnyWordCI pgIntervalUnits
                                >>= maybe
                                    (unexpectedHere "expected interval unit after TO")
                                    (\_ -> void (whenTok TokLParen (parseExpr <* expectTok TokRParen)))
                            )
                        )
                    pure (Just (L (locSpan uTok) uWord))

        parseOptionalAnyIntervalUnit =
            matchAnyWordCI anyIntervalUnits >>= \case
                Nothing -> pure Nothing
                Just (uTok, uWord) -> do
                    void
                        ( whenWord
                            "TO"
                            (matchAnyWordCI anyIntervalUnits >>= maybe (unexpectedHere "expected interval unit after TO") pure)
                        )
                    pure (Just (L (locSpan uTok) uWord))

        pgIntervalUnits = ["YEAR", "MONTH", "DAY", "HOUR", "MINUTE", "SECOND"]
        mysqlIntervalUnits =
            [ "MICROSECOND"
            , "SECOND"
            , "MINUTE"
            , "HOUR"
            , "DAY"
            , "WEEK"
            , "MONTH"
            , "QUARTER"
            , "YEAR"
            , "SECOND_MICROSECOND"
            , "MINUTE_MICROSECOND"
            , "MINUTE_SECOND"
            , "HOUR_MICROSECOND"
            , "HOUR_SECOND"
            , "HOUR_MINUTE"
            , "DAY_MICROSECOND"
            , "DAY_SECOND"
            , "DAY_MINUTE"
            , "DAY_HOUR"
            , "YEAR_MONTH"
            ]
        anyIntervalUnits =
            [ "NANOSECOND"
            , "NANOSECONDS"
            , "MICROSECOND"
            , "MICROSECONDS"
            , "MILLISECOND"
            , "MILLISECONDS"
            , "SECOND"
            , "SECONDS"
            , "MINUTE"
            , "MINUTES"
            , "HOUR"
            , "HOURS"
            , "DAY"
            , "DAYS"
            , "WEEK"
            , "WEEKS"
            , "MONTH"
            , "MONTHS"
            , "QUARTER"
            , "QUARTERS"
            , "YEAR"
            , "YEARS"
            , "DECADE"
            , "DECADES"
            , "CENTURY"
            , "CENTURIES"
            , "MILLENNIUM"
            , "MILLENNIA"
            ]

-- PostgreSQL's lexer emits ICONST only up to signed int32 max. Larger
-- values are FCONST; typmod handling (including a warning above 6) is
-- an engine concern. Handle integer spellings already tokenized as a
-- single number by the shared lexer.
pgIntervalPrecision :: ByteString -> Maybe Int
pgIntervalPrecision raw = do
    let (base, digits)
            | asciiEqCI "0X" (BS.take 2 raw) = (16, BS.drop 2 raw)
            | asciiEqCI "0B" (BS.take 2 raw) = (2, BS.drop 2 raw)
            | otherwise = (10, raw)
    guard (not (BS.null digits))
    fromIntegral <$> BS.foldl' (step base) (Just 0) digits
    where
        step :: Int64 -> Maybe Int64 -> Word8 -> Maybe Int64
        step base acc byte = do
            value <- acc
            digit <- case byte of
                b | b >= 48 && b <= 57 -> Just (fromIntegral (b - 48))
                b | b >= 65 && b <= 70 -> Just (fromIntegral (b - 55))
                b | b >= 97 && b <= 102 -> Just (fromIntegral (b - 87))
                _ -> Nothing
            let next = value * base + digit
            guard (digit < base && next <= 2147483647)
            pure next

-- ClickHouse v26.11.11.13-stable, src/Parsers/parseIntervalKind.cpp.
-- This is not the EXTRACT field grammar, which also has DECADE and larger units.
clickHouseIntervalUnits :: [ByteString]
clickHouseIntervalUnits =
    concat
        [ ["NANOSECOND", "NANOSECONDS", "SQL_TSI_NANOSECOND", "NS"]
        , ["MICROSECOND", "MICROSECONDS", "SQL_TSI_MICROSECOND"]
        , ["MILLISECOND", "MILLISECONDS", "SQL_TSI_MILLISECOND", "MS"]
        , ["SECOND", "SECONDS", "SQL_TSI_SECOND", "SS", "S"]
        , ["MINUTE", "MINUTES", "SQL_TSI_MINUTE", "MI", "N"]
        , ["HOUR", "HOURS", "SQL_TSI_HOUR", "HH", "H"]
        , ["DAY", "DAYS", "SQL_TSI_DAY", "DD", "D"]
        , ["WEEK", "WEEKS", "SQL_TSI_WEEK", "WK", "WW"]
        , ["MONTH", "MONTHS", "SQL_TSI_MONTH", "MM", "M"]
        , ["QUARTER", "QUARTERS", "SQL_TSI_QUARTER", "QQ", "Q"]
        , ["YEAR", "YEARS", "SQL_TSI_YEAR", "YYYY", "YY"]
        ]

{- | End offset and comma shape of one delimited lookahead group. No
expressions are parsed or rolled back to classify this prefix.
-}
intervalGroupEnd :: Int -> P (Maybe (Int, Bool))
intervalGroupEnd start =
    peekTokAt start >>= \case
        Just (L _ tok) | Just close <- closing tok -> go (start + 1) [close] False
        _ -> pure Nothing
    where
        closing = \case
            TokLParen -> Just TokRParen
            TokLBracket -> Just TokRBracket
            TokLBrace -> Just TokRBrace
            _ -> Nothing
        go _ [] _ = pure Nothing
        go offset (expected : pending) comma =
            peekTokAt offset >>= \case
                Just (L _ tok)
                    | tok == expected ->
                        case pending of
                            [] -> pure (Just (offset + 1, comma))
                            _ -> go (offset + 1) pending comma
                    | tok `elem` [TokRParen, TokRBracket, TokRBrace] -> pure Nothing
                    | Just close <- closing tok -> go (offset + 1) (close : expected : pending) comma
                    | otherwise ->
                        go (offset + 1) (expected : pending) (comma || (tok == TokComma && null pending))
                _ -> pure Nothing

{- | End of one primary lexical form and its ClickHouse `::` casts.
The type head may have parenthesized arguments. Postfix lookahead does
not validate expressions or types and a cast alone does not commit.
-}
intervalOperandEnd :: Int -> P (Maybe Int)
intervalOperandEnd offset = primaryEnd offset >>= maybe (pure Nothing) castEnd
    where
        primaryEnd pos =
            peekTokAt pos >>= \case
                Just (L _ tok) -> case tok of
                    TokPlus -> primaryEnd (pos + 1)
                    TokMinus -> primaryEnd (pos + 1)
                    TokWord _ -> afterName (pos + 1)
                    TokLiteral {} -> pure (Just (pos + 1))
                    TokParam _ -> pure (Just (pos + 1))
                    _ -> fmap fst <$> intervalGroupEnd pos
                Nothing -> pure Nothing
        castEnd pos =
            peekTokAt pos >>= \case
                Just (L _ TokDoubleColon) ->
                    peekTokAt (pos + 1) >>= \case
                        Just (L _ (TokWord _)) ->
                            afterName (pos + 2) >>= maybe (pure Nothing) castEnd
                        _ -> pure Nothing
                _ -> pure (Just pos)
        afterName pos =
            peekTokAt pos >>= \case
                Just (L _ TokDot) ->
                    peekTokAt (pos + 1) >>= \case
                        Just (L _ (TokWord _)) -> afterName (pos + 2)
                        _ -> pure Nothing
                Just (L _ TokLParen) -> fmap fst <$> intervalGroupEnd pos
                _ -> pure (Just pos)

exprCallbacks :: ExprCallbacks
exprCallbacks =
    ExprCallbacks
        { ecExpr = parseExpr
        , ecExprPrec = parseExprPrec
        , ecTypeName = parseTypeName
        , ecOrderItem = parseOrderItem
        , ecWindowRef = parseWindowRef
        , ecCallTail = parseFunctionCallTail
        , ecComparePrec = precCompare
        }

nameSuffix :: Located Name -> P (Located Expr)
nameSuffix name = do
    mDot <- peekTok
    mNext <- peekTokAt 1
    case (mDot, mNext) of
        (Just (L _ TokDot), Just (L _ TokStar)) -> do
            _ <- advanceTok
            star <- advanceTok
            parseOptionalWildcardModifier (L (mergeSpan (locSpan name) (locSpan star)) (ExprQualifiedStar name))
        (Just (L _ TokLParen), _) ->
            tryParseSpecialScalarFunc exprCallbacks name
                >>= maybe (rewrap ExprCall <$> parseFunctionCallTail name) pure
        _ -> pure (L (locSpan name) (ExprColumn name))

parseOptionalWildcardModifier :: Located Expr -> P (Located Expr)
parseOptionalWildcardModifier baseExpr = do
    style <- asksGrammar (exprStarModifiers . gramExpr)
    case style of
        StarModifierNone -> pure baseExpr
        StarModifierDuckDB nonColumnIds -> do
            exclude <- wordIsCurrent "EXCLUDE"
            except <- wordIsCurrent "EXCEPT"
            setOperand <-
                if except
                    then (||) <$> queryStartsAt 1 <*> ((||) <$> wordIsAt 1 "ALL" <*> wordIsAt 1 "DISTINCT")
                    else pure False
            excluded <-
                if exclude || (except && not setOperand)
                    then advanceTok *> parseDuckStarItems (parseDuckStarSource nonColumnIds)
                    else pure []
            replaced <- fromMaybe [] <$> whenWord "REPLACE" parseReplaceItems
            renamed <-
                fromMaybe [] <$> whenWord "RENAME" (parseDuckStarItems (parseDuckRenameItem nonColumnIds))
            for_ renamed \(source, _) -> do
                let sourceParts = duckStarNameParts source
                    targetParts = (: []) . foldDuckStarName . snd
                when (any (overlappingName sourceParts . duckStarNameParts) excluded) $
                    throwParse
                        ParseUnexpectedToken
                        (locSpan source)
                        "column occurs in both DuckDB star EXCLUDE and RENAME"
                when (any (overlappingName sourceParts . targetParts) replaced) $
                    throwParse
                        ParseUnexpectedToken
                        (locSpan source)
                        "column occurs in both DuckDB star REPLACE and RENAME"
            finishWildcardMod baseExpr excluded replaced renamed
        StarModifierClickHouseExcept -> parseClickHouseWildcardMods baseExpr
    where
        finishWildcardMod base [] [] [] = pure base
        finishWildcardMod base excluded replaced renamed =
            locatedSpanning (locSpan base) (ExprWildcardModifier base excluded replaced renamed)

        parseDuckStarItems item =
            peekToken >>= \case
                Just TokLParen -> inParens do
                    first <- item
                    rest <- manyPrefix commaStartsItem item
                    _ <- matchTok TokComma
                    pure (first : rest)
                _ -> (: []) <$> item

        commaStartsItem = do
            comma <- (== Just TokComma) <$> peekToken
            next <- fmap locValue <$> peekTokAt 1
            if comma && next /= Just TokRParen then matchTok TokComma else pure Nothing

        parseDuckStarSource nonColumnIds = do
            requireDuckStarColumn nonColumnIds
            peekTok >>= \case
                Just (L sp (TokLiteral LitString raw)) ->
                    advanceTok $> L sp (Name [L sp (NamePart raw True)])
                _ -> parseName

        parseDuckRenameItem nonColumnIds = do
            source <- parseDuckStarSource nonColumnIds
            _ <- expectWordCI "AS"
            requireDuckStarColumn nonColumnIds
            target <- parseNamePart
            pure (source, target)

        requireDuckStarColumn nonColumnIds = do
            mWord <- currentWord
            for_ mWord \(tok, raw) ->
                when (Set.member (asciiUpperBS raw) nonColumnIds) $
                    throwParse ParseUnexpectedToken (locSpan tok) "expected a column name in a DuckDB star modifier"

        duckStarNameParts (L _ (Name parts)) = map foldDuckStarName parts

        foldDuckStarName = asciiUpperBS . TE.encodeUtf8 . unquoteNamePart . locValue

        -- An omitted qualifier matches the same suffix, but two different
        -- explicit qualifiers may name independent columns.
        overlappingName left right = left `isSuffixOf` right || right `isSuffixOf` left

        parseClickHouseExceptCols =
            peekToken >>= \case
                Just TokLParen -> parseParenList parseClickHouseExceptItem
                _ -> (: []) <$> parseClickHouseExceptItem

        parseClickHouseExceptItem =
            peekTok >>= \case
                Just (L sp (TokLiteral LitString raw)) ->
                    advanceTok $> L sp (Name [L sp (NamePart raw True)])
                _ -> do
                    part <- parseNamePart
                    pure (L (locSpan part) (Name [part]))

        parseReplaceItems = parseParenList parseReplaceItem
        parseReplaceItem = do
            expr <- parseExpr
            _ <- expectWordCI "AS"
            col <- parseNamePart
            pure (expr, col)

        parseClickHouseWildcardMods base = evalContT do
            isExcept <- lift ((&&) <$> wordIsCurrent "EXCEPT" <*> isClickHouseExceptStart)
            when isExcept do
                excluded <- lift (expectWordCI "EXCEPT" *> parseClickHouseExceptCols)
                modified <- lift (finishWildcardMod base excluded [] [])
                lift (parseClickHouseWildcardMods modified) >>= earlyExit
            nextParen <- lift ((== Just TokLParen) . fmap locValue <$> peekTokAt 1)
            when nextParen $ onWord "REPLACE" do
                replacements <- parseReplaceItems
                modified <- finishWildcardMod base [] replacements []
                parseClickHouseWildcardMods modified
            onWord "APPLY" do
                (func, prefix) <-
                    if nextParen
                        then inParens ((,) <$> parseApplyFunction <*> whenTok TokComma parseApplyPrefix)
                        else (,Nothing) <$> parseApplyFunction
                modified <- locatedSpanning (locSpan base) (ExprWildcardApply base func prefix)
                parseClickHouseWildcardMods modified
            pure base

        parseApplyFunction = do
            parsed@(L sp expr) <- parseExpr
            case expr of
                ExprColumn name ->
                    pure
                        (L sp (ExprCall (L sp (FunctionCall name [] False [] [] Nothing Nothing [] Nothing Nothing Nothing))))
                ExprCall _ -> pure parsed
                ExprLambda _ _ -> pure parsed
                _ -> throwParse ParseUnexpectedToken sp "expected a function or lambda in APPLY"

        parseApplyPrefix = withLocated do
            mt <- peekTok
            case mt of
                Just (L _ (TokLiteral LitString raw)) -> advanceTok $> Literal LitString raw
                _ -> unexpectedHere "expected a string prefix in APPLY"

        isClickHouseExceptStart = do
            m1 <- peekTokAt 1
            case m1 of
                Just (L _ TokLParen) -> not <$> queryStartsAt 2
                Just (L _ (TokLiteral LitString _)) -> pure True
                Just (L _ (TokWord wt)) -> case unquotedWord wt of
                    Just uw ->
                        pure (not (wordIn ["SELECT", "ALL", "DISTINCT", "VALUES", "WITH", "FROM"] (wordRaw uw)))
                    Nothing -> pure True
                _ -> pure False

parseParenExpr :: ExprEnd -> Bool -> P (Located Expr)
parseParenExpr endsHere trailingComma = do
    parenExpr <- withLocated $ inParens do
        isQuery <- queryStartsAt 0
        if isQuery
            then ExprSubquery <$> parseQueryHook WrappedOperand
            else do
                mClose <- peekToken
                case mClose of
                    Just TokRParen -> pure (ExprTuple [])
                    _ -> do
                        first <- parseExpr
                        matchTok TokComma >>= \case
                            Nothing -> pure (ExprParen first)
                            Just _ -> ExprTuple . (first :) <$> parseTupleRest
    allowLambda <- allowSupport (exprLambdaArrow . gramExpr)
    mArrow <- peekTok
    case (mArrow, extractLambdaParams (locValue parenExpr)) of
        (Just (L _ TokArrow), Just params) | allowLambda -> do
            _ <- advanceTok
            body <- parseExprPrecWithin endsHere 0
            pure (L (mergeSpan (locSpan parenExpr) (locSpan body)) (ExprLambda params body))
        _ -> pure parenExpr
    where
        parseTupleRest
            | trailingComma = go []
            | otherwise = parseCommaSeparated parseExpr
            where
                go acc =
                    peekToken >>= \case
                        Just TokRParen -> pure (reverse acc)
                        _ -> do
                            item <- parseExpr
                            matchTok TokComma >>= \case
                                Just _ -> go (item : acc)
                                Nothing -> pure (reverse (item : acc))

        extractLambdaParams = \case
            ExprTuple [] -> Just []
            ExprParen item -> (: []) <$> unwrapLambdaParam item
            ExprTuple items -> traverse unwrapLambdaParam items
            _ -> Nothing
        unwrapLambdaParam = \case
            L _ (ExprColumn (L _ (Name [part]))) -> Just part
            _ -> Nothing

parseBracketExpr :: P (Located Expr)
parseBracketExpr = withLocated do
    _ <- expectTok TokLBracket
    mClose <- peekToken
    case mClose of
        Just TokRBracket -> advanceTok $> ExprArray []
        _ -> do
            first <- parseExpr
            isFor <- wordIsCurrent "FOR"
            if isFor
                then do
                    forTok <- expectWordCI "FOR"
                    _ <- requireSupport (exprListComprehension . gramExpr) (locSpan forTok) "list comprehension"
                    varName <- parseNamePart
                    _ <- expectWordCI "IN"
                    listExpr <- parseExpr
                    cond <- whenWord "IF" parseExpr
                    _ <- expectTok TokRBracket
                    pure (ExprListComprehension first varName listExpr cond)
                else do
                    rest <- fromMaybe [] <$> whenTok TokComma (parseCommaSeparated parseExpr)
                    _ <- expectTok TokRBracket
                    pure (ExprArray (first : rest))

parseBracketArrayItems :: P [Located Expr]
parseBracketArrayItems = do
    _ <- expectTok TokLBracket
    mClose <- peekToken
    items <- case mClose of
        Just TokRBracket -> pure []
        _ -> parseCommaSeparated parseExpr
    _ <- expectTok TokRBracket
    pure items

-- | DuckDB struct literal @{ 'k': expr, ... }@.
parseStructLiteral :: P (Located Expr)
parseStructLiteral = withLocated do
    _ <- expectTok TokLBrace
    mClose <- peekToken
    fields <- case mClose of
        Just TokRBrace -> pure []
        _ -> parseCommaSeparated parseStructField
    _ <- expectTok TokRBrace
    pure (ExprStruct fields)
    where
        parseStructField = do
            key <- parseExpr
            _ <- expectTok TokColon
            val <- parseExpr
            pure (key, val)

{- | Upstream ParserSubstitution accepts a bare name and a data type, not
a general expression after the colon. Do not pass identifier substitutions
on to this production: their meaning changes name binding.
-}
parseClickHouseValueParameter :: P (Located Expr)
parseClickHouseValueParameter = withLocated do
    rejectDynamicNameAt 0
    _ <- expectTok TokLBrace
    nameToken <- peekTok
    name <- case nameToken >>= clickHouseBareParameterName of
        Just parameter -> advanceTok $> parameter
        Nothing -> unexpectedHere "expected a bare ClickHouse query parameter name"
    _ <- expectTok TokColon
    ty <- parseClickHouseParameterType
    _ <- expectTok TokRBrace
    pure (ExprTypedQueryParam name ty)

{- | The structural subset of ClickHouse ParserDataType used in value
substitutions. Use the ordinary type AST, but not the multi-dialect
suffix, array-dimension, or general SQL expression argument parsers.
-}
parseClickHouseParameterType :: P (Located TypeName)
parseClickHouseParameterType = withLocated do
    part@(L sp (NamePart raw quoted)) <- parseNamePart
    let typeWord = if quoted then BS.drop 1 (BS.take (BS.length raw - 1) raw) else raw
    unless (plainTypeWord typeWord) $
        throwParse ParseUnsupported sp "unsupported ClickHouse query parameter type spelling"
    -- ParserDataType excludes literal words and column-declaration
    -- attributes even when quoted as type names.
    when (wordIn excludedTypeWords typeWord) $
        throwParse ParseUnexpectedToken sp "expected a ClickHouse data type name"
    args <- parseOptParenList (parseClickHouseParameterTypeArg (asciiEqCI "Tuple" typeWord))
    pure (TypeName [part] args [] 0)
    where
        excludedTypeWords =
            [ "NOT"
            , "NULL"
            , "DEFAULT"
            , "MATERIALIZED"
            , "EPHEMERAL"
            , "ALIAS"
            , "AUTO"
            , "PRIMARY"
            , "TTL"
            , "COMMENT"
            , "CODEC"
            , "SETTINGS"
            , "STATISTICS"
            , "TRUE"
            , "FALSE"
            , "INF"
            , "INFINITY"
            , "NAN"
            ]
        plainTypeWord raw = case BS.uncons raw of
            Nothing -> False
            Just (firstB, _) ->
                not (isDigit firstB)
                    && BS.all (\b -> isDigit b || b == 36 || b == 95 || b >= 65 && b <= 90 || b >= 97 && b <= 122) raw
        isDigit b = b >= 48 && b <= 57

parseClickHouseParameterTypeArg :: Bool -> P (Located TypeArg)
parseClickHouseParameterTypeArg namedTuple = withLocated do
    mt <- peekTok
    next <- peekTokAt 1
    case (fmap locValue mt, fmap locValue next) of
        (Just (TokWord _), Just (TokWord _))
            | namedTuple ->
                TypeArgField <$> parseNamePart <*> parseClickHouseParameterType
        (Just (TokWord wt), _)
            | Just uw <- unquotedWord wt
            , wordIn ["NULL", "TRUE", "FALSE"] (wordRaw uw) ->
                TypeArgExpr <$> parseLiteralSettingValue "ClickHouse type argument"
            | otherwise -> TypeArgType <$> parseClickHouseParameterType
        (Just (TokLiteral kind _), _)
            | kind `elem` [LitNumber, LitString, LitDollarString] ->
                TypeArgExpr <$> parseLiteralSettingValue "ClickHouse type argument"
        (Just TokPlus, _) -> TypeArgExpr <$> parseSignedNumberLiteral "ClickHouse type argument" UnaryPositive
        (Just TokMinus, _) -> TypeArgExpr <$> parseSignedNumberLiteral "ClickHouse type argument" UnaryNegate
        _ -> unexpectedHere "expected a literal or nested ClickHouse query parameter type"

parseCaseExpr :: P CaseExpr
parseCaseExpr = do
    _ <- expectWordCI "CASE"
    mWhen <- wordIsCurrent "WHEN"
    operand <- if mWhen then pure Nothing else Just <$> parseExpr
    whens <- manyPrefix (matchWordCI "WHEN") ((,) <$> parseExpr <*> (expectWordCI "THEN" *> parseExpr))
    elseExpr <- whenWord "ELSE" parseExpr
    _ <- expectWordCI "END"
    pure (CaseExpr operand whens elseExpr)

-- | @CAST(expr AS type)@, plus ClickHouse's @CAST(expr, type)@.
parseCastExpr :: P Expr
parseCastExpr =
    expectWordCI "CAST" *> inParens do
        expr <- parseExpr
        matchTok TokComma >>= \case
            Just _ -> do
                _ <-
                    requireSupport (exprClickHouseTwoArgCast . gramExpr) (locSpan expr) "two-argument CAST(expr, type)"
                ExprCastExpr expr <$> parseExpr
            Nothing -> ExprCast CastFunction expr <$> (expectWordCI "AS" *> parseTypeName)

-- | DuckDB @TRY_CAST(expr AS type)@.
parseTryCastExpr :: P Expr
parseTryCastExpr = do
    tok <- expectWordCI "TRY_CAST"
    _ <- requireSupport (exprTryCast . gramExpr) (locSpan tok) "TRY_CAST"
    inParens do
        expr <- parseExpr
        ExprCast CastTryFunction expr <$> (expectWordCI "AS" *> parseTypeName)

parsePositionExpr :: P Expr
parsePositionExpr = do
    saved <- gets psPos
    posName <- parseName
    _ <- expectTok TokLParen
    hasInGrammar <- asksGrammar ((/= Unsupported) . exprPositionIn . gramExpr)
    minCommaArgs <- asksGrammar (exprPositionMinCommaArgs . gramExpr)
    allowCmp <- asksGrammar (exprPositionInAllowCompare . gramExpr)
    let fallbackToCall = do
            modify' (\st -> st {psPos = saved})
            ExprCall <$> (parseName >>= parseFunctionCallTail)
        mkPlainCall args =
            ExprCall
                <$> locatedSpanning
                    (locSpan posName)
                    FunctionCall
                        { functionName = posName
                        , functionParamArgs = []
                        , functionDistinct = False
                        , functionArgs = args
                        , functionOrderBy = []
                        , functionSeparator = Nothing
                        , functionLimit = Nothing
                        , functionWithinGroup = []
                        , functionFilter = Nothing
                        , functionNullTreatment = Nothing
                        , functionOver = Nothing
                        }
    if not hasInGrammar
        then parsePositionNoIn fallbackToCall
        else parsePositionWithIn posName minCommaArgs allowCmp mkPlainCall
    where
        parsePositionNoIn fallbackToCall = evalContT do
            mClose <- lift peekToken
            isDistAll <-
                lift $
                    (||)
                        <$> wordIsCurrent "DISTINCT"
                        <*> ( (&&)
                                <$> wordIsCurrent "ALL"
                                <*> (maybe False ((`notElem` [TokRParen, TokComma]) . locValue) <$> peekTokAt 1)
                            )
            when (mClose `elem` [Just TokRParen, Just TokStar] || isDistAll) (lift fallbackToCall >>= earlyExit)
            lift do
                firstExpr0 <- parseExprPrec (precCompare + 1)
                _lhsCmp <- parsePositionCompareLhs firstExpr0
                matchWordCI "IN" >>= \case
                    Nothing -> fallbackToCall
                    Just inTok -> do
                        nextTok <- peekToken
                        if nextTok == Just TokLParen
                            then fallbackToCall
                            else do
                                _ <-
                                    requireSupport
                                        (exprPositionIn . gramExpr)
                                        (locSpan inTok)
                                        "POSITION(... IN ...)"
                                pure (ExprTuple [])

        parsePositionWithIn posName minCommaArgs allowCmp mkPlainCall = evalContT do
            onTok TokRParen do
                checkFallback 0 (locSpan posName)
                mkPlainCall []
            lift do
                firstExpr0 <- parseExprPrec (precCompare + 1)
                lhsCmp <- if allowCmp then parsePositionCompareLhs firstExpr0 else pure firstExpr0
                matchWordCI "IN" >>= \case
                    Just _ -> do
                        haystack <- parseExpr
                        _ <- expectTok TokRParen
                        let toArg e = L (locSpan e) (FunctionArgExpr e)
                        mkPlainCall [toArg lhsCmp, toArg haystack]
                    Nothing -> do
                        firstExpr <- infixLoopUntil NoExprEnd 0 lhsCmp
                        let firstArg = L (locSpan firstExpr) (FunctionArgExpr firstExpr)
                        restArgs <- fromMaybe [] <$> whenTok TokComma (parseCommaSeparated parseFunctionArg)
                        checkFallback (1 + length restArgs) (locSpan posName)
                        _ <- expectTok TokRParen
                        mkPlainCall (firstArg : restArgs)
            where
                checkFallback :: Int -> ByteSpan -> P ()
                checkFallback argCount sp = case minCommaArgs of
                    Nothing ->
                        throwParse ParseUnexpectedToken sp "POSITION requires IN syntax"
                    Just minArgs
                        | argCount < minArgs ->
                            throwParse ParseUnexpectedToken sp "POSITION requires at least two arguments"
                        | otherwise -> pure ()

        parsePositionCompareLhs lhs = do
            mDesc <- peekInfix
            case mDesc of
                Just desc
                    | InfixBinary _ <- infixDescKind desc
                    , infixDescPrecedence desc == precCompare ->
                        parseInfix NoExprEnd desc lhs >>= parsePositionCompareLhs
                _ -> pure lhs

-- SQLite binds the shorthand as SELECT * FROM the given source.
parseSqliteInTable :: P (Located Query)
parseSqliteInTable = do
    name <- parseName
    when (length (nameParts (locValue name)) > 2) $
        throwParse
            ParseUnexpectedToken
            (locSpan name)
            "expected a table name with at most one schema qualifier"
    next <- peekToken
    source <- case next of
        Just TokLParen -> do
            call <- parseFunctionApplication name
            pure (L (mergeSpan (locSpan name) (locSpan call)) (TableSourceFunction call))
        _ -> pure (L (locSpan name) (TableSourceName name))
    let sp = locSpan source
        ref = TableRef False source False Nothing Nothing Nothing False Nothing Nothing Nothing Nothing [] []
        core =
            SelectCore
                SelectDefault
                []
                [L sp (SelectItem (L sp ExprStar) Nothing False)]
                Nothing
                (Just (FromClause [L sp ref]))
                Nothing
                Nothing
                Nothing
                Nothing
                []
                Nothing
                Nothing
    pure
        ( L
            sp
            ( Query
                Nothing
                (L sp (QueryBodySelect core))
                Nothing
                Nothing
                Nothing
                Nothing
                Nothing
                []
                Nothing
                Nothing
            )
        )

parseExistsExpr :: P Expr
parseExistsExpr = expectWordCI "EXISTS" *> (ExprExists <$> inParens (parseQueryHook RequiredQuery))

-- | Parse arguments, ordering, SEPARATOR, LIMIT, FILTER, NULL treatment, and OVER after the name.
parseFunctionCallTail :: Located Name -> P (Located FunctionCall)
parseFunctionCallTail = parseFunctionCallWith FunctionModifiers

{- | The PostgreSQL func_application production, without direct window or
aggregate suffixes. Expressions inside the argument list are unchanged.
-}
parseFunctionApplication :: Located Name -> P (Located FunctionCall)
parseFunctionApplication = parseFunctionCallWith ApplicationOnly

data FunctionCallEnding = FunctionModifiers | ApplicationOnly

parseFunctionCallWith :: FunctionCallEnding -> Located Name -> P (Located FunctionCall)
parseFunctionCallWith ending name = do
    _ <- expectTok TokLParen
    (distinct, args, orderBy, sep, lim) <- parseCallBody name
    _ <- expectTok TokRParen
    mSecond <- peekTok
    case (ending, mSecond) of
        (FunctionModifiers, Just (L sp TokLParen)) | not distinct && null orderBy && isNothing sep && isNothing lim -> do
            _ <- requireSupport (builtinCurriedCall . gramBuiltins) sp "curried function call"
            _ <- advanceTok
            (distinct2, args2, orderBy2, sep2, lim2) <- parseCallBody name
            _ <- expectTok TokRParen
            finish ending name args distinct2 args2 orderBy2 sep2 lim2
        _ -> finish ending name [] distinct args orderBy sep lim
    where
        finish mode fnName params distinct args orderBy sep lim = do
            case mode of
                FunctionModifiers -> pure ()
                ApplicationOnly -> do
                    suffix <- matchAnyWordCI ["WITHIN", "FILTER", "OVER", "RESPECT", "IGNORE"]
                    for_ suffix \(tok, _) ->
                        throwParse ParseUnexpectedToken (locSpan tok) "expected a windowless function application"
            finishFunctionCallWith fnName params distinct args orderBy sep lim

parseCallBody ::
    Located Name ->
    P
        ( Bool
        , [Located FunctionArg]
        , [Located OrderItem]
        , Maybe (Located Expr)
        , Maybe (Located FunctionLimit)
        )
parseCallBody name = do
    mDistinct <- matchWordCI "DISTINCT"
    for_ mDistinct \tok ->
        requireCallModifier builtinCallDistinctFuncs (locSpan tok) "DISTINCT in function call"
    mAll <-
        if isJust mDistinct
            then pure Nothing
            else do
                next1 <- peekTokAt 1
                case fmap locValue next1 of
                    Just TokRParen -> pure Nothing
                    Just TokComma -> pure Nothing
                    _ -> matchWordCI "ALL"
    for_ mAll \tok ->
        requireCallModifier builtinCallAllFuncs (locSpan tok) "ALL in function call"
    args <- parseFunctionArgList (locValue name)
    (mOrdTok, orderBy) <- do
        mTok <- matchWordCI "ORDER"
        case mTok of
            Nothing -> pure (Nothing, [])
            Just tok -> do
                _ <- expectWordCI "BY"
                items <- parseCommaSeparated parseOrderItem
                pure (Just tok, items)
    for_ mOrdTok \tok ->
        requireCallModifier builtinCallOrderByFuncs (locSpan tok) "ORDER BY in function call"
    sepExpr <- whenWordTok "SEPARATOR" \sepTok -> do
        requireCallModifier builtinCallSeparatorFuncs (locSpan sepTok) "SEPARATOR in function call"
        parseSeparatorTextLiteral
    limExpr <- whenWordTok "LIMIT" \limTok -> do
        requireCallModifier builtinCallLimitFuncs (locSpan limTok) "LIMIT in function call"
        lim <- do
            e1 <- parseExpr
            mComma <- matchTok TokComma
            case mComma of
                Just _ -> do
                    e2 <- parseExpr
                    pure (FunctionLimit e1 (Just e2) False)
                Nothing -> do
                    mOff <- whenWord "OFFSET" parseExpr
                    pure (FunctionLimit e1 mOff (isJust mOff))
        locatedSpanning (locSpan limTok) lim
    pure (isJust mDistinct, args, orderBy, sepExpr, limExpr)
    where
        requireCallModifier sel sp label = do
            mAllowed <- asksGrammar (sel . gramBuiltins)
            traverse_
                ( \allowed ->
                    unless (isAllowedNamedFunc allowed (locValue name)) $
                        throwParse ParseUnsupported sp (label <> " is not supported on this function")
                )
                mAllowed
        parseSeparatorTextLiteral =
            peekTok >>= \case
                Just (L litSp (TokLiteral kind raw))
                    | isTextStringLiteral kind raw ->
                        advanceTok $> L litSp (ExprLiteral (Literal kind raw))
                _ -> unexpectedHere "expected string literal after SEPARATOR"
        isTextStringLiteral kind raw =
            kind `elem` [LitString, LitHexString, LitBitString]
                || ( kind == LitNumber
                        && let pfx = BS.take 2 raw
                            in asciiEqCI "0x" pfx || asciiEqCI "0b" pfx
                   )

parseFunctionArgList :: Name -> P [Located FunctionArg]
parseFunctionArgList name = do
    -- DuckDB COLUMNS takes a selector expression. Parse its star through
    -- the projection grammar instead of consuming it like COUNT(*).
    style <- asksGrammar (exprStarModifiers . gramExpr)
    let arg = case style of
            StarModifierDuckDB {} | isColumnsSelectorName name -> selectorArg
            _ -> parseFunctionArg
    args <- parseOptionalCommaList arg
    case reverse args of
        _ : earlier
            | Just (L badSp _) <- find (isVariadicArg . locValue) earlier ->
                throwParse ParseUnexpectedToken badSp "VARIADIC argument must be the last argument"
        _ -> pure args
    where
        selectorArg =
            peekToken >>= \case
                Just TokStar -> rewrap FunctionArgExpr <$> parseExpr
                _ -> parseFunctionArg
        isVariadicArg (FunctionArgVariadic _) = True
        isVariadicArg _ = False

finishFunctionCallWith ::
    Located Name ->
    [Located FunctionArg] ->
    Bool ->
    [Located FunctionArg] ->
    [Located OrderItem] ->
    Maybe (Located Expr) ->
    Maybe (Located FunctionLimit) ->
    P (Located FunctionCall)
finishFunctionCallWith name paramArgs distinct args orderBy sep lim = do
    isWithinGroup <- (&&) <$> wordIsCurrent "WITHIN" <*> wordIsAt 1 "GROUP"
    (withinTok, withinGroup) <-
        if isWithinGroup
            then do
                tok <- expectWordCI "WITHIN"
                _ <- requireSupport (exprWithinGroup . gramExpr) (locSpan tok) "WITHIN GROUP"
                rejectCommonSubexprModifier tok "WITHIN GROUP"
                allowedWg <- asksGrammar (builtinWithinGroupFuncs . gramBuiltins)
                traverse_
                    ( \allowed ->
                        unless (isAllowedNamedFunc allowed (locValue name)) $
                            throwParse
                                ParseUnsupported
                                (locSpan tok)
                                "WITHIN GROUP is not supported on this function"
                    )
                    allowedWg
                _ <- expectWordCI "GROUP"
                items <- inParens (expectWordsCI ["ORDER", "BY"] *> parseCommaSeparated parseOrderItem)
                pure (Just (locSpan tok), items)
            else pure (Nothing, [])
    nullTreatment <- parseSuffixNullTreatment
    filterExpr <- whenWordTok "FILTER" \tok -> do
        _ <- requireSupport (exprAggregateFilter . gramExpr) (locSpan tok) "aggregate FILTER clause"
        rejectCommonSubexprModifier tok "FILTER"
        parseFilterPredicate parseExpr
    overRef <- whenWordTok "OVER" \tok -> do
        rejectCommonSubexprModifier tok "OVER"
        rejectDisallowedMySQLOver tok
        parseWindowRef
    traverse_
        ( \wSpan -> do
            requireOver <- asksGrammar (exprWithinGroupRequireOver . gramExpr)
            when (requireOver && isNothing overRef) $
                throwParse ParseUnsupported wSpan "WITHIN GROUP requires OVER (...)"
        )
        withinTok
    locatedSpanning
        (locSpan name)
        FunctionCall
            { functionName = name
            , functionParamArgs = paramArgs
            , functionDistinct = distinct
            , functionArgs = args
            , functionOrderBy = orderBy
            , functionSeparator = sep
            , functionLimit = lim
            , functionWithinGroup = withinGroup
            , functionFilter = filterExpr
            , functionNullTreatment = nullTreatment
            , functionOver = overRef
            }
    where
        rejectCommonSubexprModifier tok clause = do
            forbidSubexprMod <- asksGrammar (exprForbidCommonSubexprModifiers . gramExpr)
            when (forbidSubexprMod && isPgCommonSubexpr (locValue name)) $
                throwParse
                    ParseUnsupported
                    (locSpan tok)
                    (clause <> " is not allowed on SQL special value expression")
        isPgCommonSubexpr (Name [L _ (NamePart raw False)]) =
            wordIn ["COALESCE", "GREATEST", "LEAST", "NULLIF"] raw
        isPgCommonSubexpr _ = False
        rejectDisallowedMySQLOver tok = do
            restr <- asksGrammar (exprOverRestrictedFuncs . gramExpr)
            case restr of
                OverFuncUnrestricted -> pure ()
                OverFuncRestricted allowed ->
                    unless (isAllowedNamedFunc allowed (locValue name)) $
                        throwParse
                            ParseUnsupported
                            (locSpan tok)
                            "OVER is only valid on aggregate/window functions"

isAllowedNamedFunc :: Set.Set ByteString -> Name -> Bool
isAllowedNamedFunc allowed (Name [L _ (NamePart raw False)]) =
    Set.member (asciiUpperBS raw) allowed
isAllowedNamedFunc _ _ = False

parseSuffixNullTreatment :: P (Maybe NullTreatment)
parseSuffixNullTreatment =
    matchAnyWordCI ["RESPECT", "IGNORE"] >>= traverse \(tok, word) -> do
        let span' = locSpan tok
            treatment = if asciiEqCI "RESPECT" word then NullTreatmentRespect else NullTreatmentIgnore
            unsupported = do
                profile <- gets psProfile
                throwParse
                    ParseUnsupported
                    span'
                    ("RESPECT/IGNORE NULLS is not supported by " <> dialectCanonicalName profile)
        style <- asksGrammar (builtinNullTreatment . gramBuiltins)
        allowIgnore <- case style of
            NullTreatmentAbsent -> unsupported
            NullTreatmentArgumentRespectOrIgnore -> unsupported
            NullTreatmentSuffixRespectOnly -> pure False
            NullTreatmentSuffixRespectOrIgnore -> pure True
        _ <- expectWordCI "NULLS"
        when (not allowIgnore && treatment == NullTreatmentIgnore) $
            throwParse ParseUnsupported span' "IGNORE NULLS is not implemented in this dialect"
        pure treatment

parseFunctionArg :: P (Located FunctionArg)
parseFunctionArg = withLocated $ evalContT do
    onTok TokStar (pure FunctionArgStar)
    isVariadic <- lift (wordIsCurrent "VARIADIC")
    nextVal <- fmap locValue <$> lift (peekTokAt 1)
    let startsVariadicExpr =
            isVariadic
                && maybe False (`notElem` [TokComma, TokRParen, TokDot, TokColonEq, TokEqualsGreater]) nextVal
    when startsVariadicExpr do
        arg <- lift do
            vTok <- expectWordCI "VARIADIC"
            _ <- requireSupport (builtinVariadicArg . gramBuiltins) (locSpan vTok) "VARIADIC argument"
            FunctionArgVariadic <$> parseExpr
        earlyExit arg
    exitIfJust tryParseNamedArg pure
    lift do
        e <- parseExpr
        parseOptionalArgNullTreatment e
    where
        tryParseNamedArg = do
            mNamed <- currentWord
            mAssign <- fmap locValue <$> peekTokAt 1
            namedStyle <- asksGrammar (exprNamedArgStyle . gramExpr)
            let isNamedAssign = case (mAssign, namedStyle) of
                    (Just TokColonEq, s) -> s `elem` [NamedArgColonEq, NamedArgColonEqOrArrow]
                    (Just TokEqualsGreater, s) -> s `elem` [NamedArgArrow, NamedArgColonEqOrArrow]
                    _ -> False
            if isJust mNamed && isNamedAssign
                then do
                    namePart <- parseNamePart
                    _ <- advanceTok
                    Just . FunctionArgNamed namePart <$> parseExpr
                else pure Nothing

        parseOptionalArgNullTreatment e = do
            allowArgNulls <-
                asksGrammar ((== NullTreatmentArgumentRespectOrIgnore) . builtinNullTreatment . gramBuiltins)
            isNullKw <-
                if allowArgNulls
                    then (||) <$> wordIsCurrent "RESPECT" <*> wordIsCurrent "IGNORE"
                    else pure False
            isNullMod <- if isNullKw then wordIsAt 1 "NULLS" else pure False
            if not isNullMod
                then pure (FunctionArgExpr e)
                else do
                    treatment <-
                        matchWordCI "RESPECT"
                            >>= maybe (expectWordCI "IGNORE" $> NullTreatmentIgnore) (const (pure NullTreatmentRespect))
                    _ <- expectWordCI "NULLS"
                    pure (FunctionArgNulls e treatment)

-- | Parse a window name or parenthesized window specification.
parseWindowRef :: P WindowRef
parseWindowRef = evalContT do
    onTok TokLParen (WindowRefSpec <$> parseWindowSpec <* expectTok TokRParen)
    lift (WindowRefName <$> parseNamePart)

-- | Parse the body of a window specification, without surrounding parentheses.
parseWindowSpec :: P WindowSpec
parseWindowSpec = do
    mw <- currentHeadWord
    baseName <-
        if maybe False (not . wordIn ["PARTITION", "ORDER", "ROWS", "RANGE", "GROUPS"]) mw
            then Just <$> parseNamePart
            else pure Nothing
    partitionBy <-
        fromMaybe [] <$> whenWord "PARTITION" (expectWordCI "BY" *> parseCommaSeparated parseExpr)
    orderBy <-
        fromMaybe [] <$> whenWord "ORDER" (expectWordCI "BY" *> parseCommaSeparated parseOrderItem)
    frame <-
        parseWindowFrameUnit >>= traverse \unit -> do
            hasBetween <- isJust <$> matchWordCI "BETWEEN"
            startBound <- parseWindowBound
            endBound <- if hasBetween then Just <$> (expectWordCI "AND" *> parseWindowBound) else pure Nothing
            WindowFrame unit startBound endBound <$> parseWindowFrameExclusion
    pure
        WindowSpec
            { windowBaseName = baseName
            , windowPartitionBy = partitionBy
            , windowOrderBy = orderBy
            , windowFrame = frame
            }

parseWindowFrameUnit :: P (Maybe WindowFrameUnit)
parseWindowFrameUnit = evalContT do
    onWord "ROWS" (pure (Just FrameRows))
    onWord "RANGE" (pure (Just FrameRange))
    onWordTok "GROUPS" \tok ->
        requireSupport (exprWindowFrameGroups . gramExpr) (locSpan tok) "GROUPS window frame"
            $> Just FrameGroups
    pure Nothing

parseWindowFrameExclusion :: P (Maybe (Located WindowFrameExclusion))
parseWindowFrameExclusion = whenWordTok "EXCLUDE" \tok -> do
    _ <- requireSupport (exprWindowFrameExclude . gramExpr) (locSpan tok) "window frame EXCLUDE"
    exclusion <- evalContT do
        onWord "CURRENT" (expectWordCI "ROW" $> ExcludeCurrentRow)
        onWord "GROUP" (pure ExcludeGroup)
        onWord "TIES" (pure ExcludeTies)
        onWord "NO" (expectWordCI "OTHERS" $> ExcludeNoOthers)
        lift (unexpectedHere "expected CURRENT ROW, GROUP, TIES, or NO OTHERS after EXCLUDE")
    locatedSpanning (locSpan tok) exclusion

parseWindowBound :: P WindowBound
parseWindowBound = evalContT do
    onWord "UNBOUNDED" $ evalContT do
        onWord "PRECEDING" (pure BoundUnboundedPreceding)
        lift (expectWordCI "FOLLOWING" $> BoundUnboundedFollowing)
    onWord "CURRENT" (expectWordCI "ROW" $> BoundCurrentRow)
    lift do
        expr <- parseExpr
        evalContT do
            onWord "PRECEDING" (pure (BoundPreceding expr))
            lift (expectWordCI "FOLLOWING" $> BoundFollowing expr)

-- | Parse @expr [ASC|DESC] [NULLS FIRST|LAST]@.
parseOrderItem :: P (Located OrderItem)
parseOrderItem = withLocated do
    expr <- parseExpr
    OrderItem expr <$> parseSortDirection <*> parseNullsOrder

-- | Parse an optional @ASC@/@DESC@ direction.
parseSortDirection :: P (Maybe SortDirection)
parseSortDirection = evalContT do
    onWord "ASC" (pure (Just SortAscending))
    onWord "DESC" (pure (Just SortDescending))
    pure Nothing

-- | Parse an optional @NULLS FIRST@/@NULLS LAST@.
parseNullsOrder :: P (Maybe NullsOrder)
parseNullsOrder = evalContT do
    onWordTok "NULLS" \tok -> do
        _ <- requireSupport (exprNullsOrder . gramExpr) (locSpan tok) "NULLS FIRST/LAST"
        evalContT do
            onWord "FIRST" (pure (Just NullsFirst))
            lift (expectWordCI "LAST" $> Just NullsLast)
    pure Nothing

{- | Parse one @name = expr@ setting assignment.
| Parse @name = expr@ in a SETTINGS list.
-}
parseSettingItem :: P (Located SettingItem)
parseSettingItem = withLocated do
    name <- parseName
    _ <- expectTok TokEq
    SettingItem name <$> parseExpr

{- | Scalar literals accepted by literal-only SET/SETTINGS productions.
Clause-specific special forms are selected by the caller.
-}
parseLiteralSettingValue :: Text -> P (Located Expr)
parseLiteralSettingValue clause =
    peekTok >>= \case
        Just (L sp (TokLiteral kind raw))
            | kind `elem` [LitNumber, LitString, LitEscapeString, LitDollarString] ->
                advanceTok $> L sp (ExprLiteral (Literal kind raw))
        Just (L _ TokPlus) -> parseSignedNumberLiteral clause UnaryPositive
        Just (L _ TokMinus) -> parseSignedNumberLiteral clause UnaryNegate
        Just (L sp (TokWord wt))
            | Just uw <- unquotedWord wt ->
                case wordRaw uw of
                    raw
                        | asciiEqCI "DEFAULT" raw -> advanceTok $> L sp ExprDefault
                        | asciiEqCI "TRUE" raw -> advanceTok $> L sp (ExprBoolean True)
                        | asciiEqCI "FALSE" raw -> advanceTok $> L sp (ExprBoolean False)
                        | asciiEqCI "NULL" raw -> advanceTok $> L sp ExprNull
                        | otherwise ->
                            throwParse ParseUnexpectedToken sp (clause <> " value must be a literal, boolean, NULL, or DEFAULT")
        _ -> unexpectedHere ("expected a literal " <> clause <> " value")

parseSignedNumberLiteral :: Text -> UnaryOp -> P (Located Expr)
parseSignedNumberLiteral clause op = do
    sign <- advanceTok
    let sp = locSpan sign
    peekTok >>= \case
        Just (L numSp (TokLiteral LitNumber raw)) -> do
            _ <- advanceTok
            let numExpr = L numSp (ExprLiteral (Literal LitNumber raw))
            pure (L (mergeSpan sp numSp) (ExprUnary op numExpr))
        _ -> throwParse ParseUnexpectedToken sp ("expected numeric literal after sign in " <> clause)

-- ---------------------------------------------------------------------------
-- Type names
-- ---------------------------------------------------------------------------

-- | Parse a dialect type name with arguments, suffix words, and array dims.
parseTypeName :: P (Located TypeName)
parseTypeName = parseTypeNameWith TypeCollationSuffix

-- | RECORD attributes own their COLLATE clause; it is not part of the type.
parseTypeNameBeforeCollation :: P (Located TypeName)
parseTypeNameBeforeCollation = parseTypeNameWith BeforeTypeCollation

data TypeCollation = TypeCollationSuffix | BeforeTypeCollation
    deriving (Eq)

parseTypeNameWith :: TypeCollation -> P (Located TypeName)
parseTypeNameWith collation = withLocated do
    name <- parseName
    allowStruct <- allowSupport (exprStructTypeArgs . gramExpr)
    let argParser = case nameParts (locValue name) of
            [L _ (NamePart raw False)]
                | allowStruct && wordIn ["STRUCT", "UNION"] raw ->
                    parseStructTypeArg
            _ -> parseTypeArg
    argsBefore <- parseOptParenList argParser
    allowSignedIntSuffix <-
        if null argsBefore && isSignedOrUnsigned (nameParts (locValue name))
            then asksGrammar (exprSignedIntTypeSuffix . gramExpr)
            else pure False
    suffix <- parseTypeSuffix collation allowSignedIntSuffix []
    args <- if null argsBefore then parseOptParenList argParser else pure argsBefore
    dims <- parseArrayDims 0
    pure (TypeName (nameParts (locValue name)) args suffix dims)
    where
        isSignedOrUnsigned [L _ (NamePart raw False)] = wordIn ["SIGNED", "UNSIGNED"] raw
        isSignedOrUnsigned _ = False

parseStructTypeArg :: P (Located TypeArg)
parseStructTypeArg = withLocated do
    fieldName <- parseNamePart
    TypeArgField fieldName <$> parseTypeName

parseTypeArg :: P (Located TypeArg)
parseTypeArg = withLocated do
    mt <- peekTok
    mNext <- peekTokAt 1
    case (mt, mNext) of
        (Just (L _ (TokWord wt)), Just (L _ TokEq))
            | isJust (unquotedWord wt) -> TypeArgExpr <$> parseExpr
        (Just (L _ (TokWord _)), _) -> TypeArgType <$> parseTypeName
        _ -> TypeArgExpr <$> parseExpr

parseTypeSuffix :: TypeCollation -> Bool -> [Located NamePart] -> P [Located NamePart]
parseTypeSuffix collation allowSignedInt acc = do
    mw <- currentWord
    case mw of
        Just (_, raw)
            | allowSignedInt && wordIn ["INT", "INTEGER"] raw ->
                parseNamePart >>= \part -> parseTypeSuffix collation False (part : acc)
            | wordIn ["UNSIGNED", "ZEROFILL", "SIGNED", "PRECISION", "VARYING", "ARRAY"] raw ->
                parseNamePart >>= \part -> parseTypeSuffix collation False (part : acc)
            | asciiEqCI "CHARACTER" raw -> do
                isSet <- wordIsAt 1 "SET"
                if isSet
                    then do
                        characterPart <- parseNamePart
                        setPart <- parseNamePart
                        name <- parseName
                        let setParts = setPart : nameParts (locValue name)
                        parseTypeSuffix collation False (reverse setParts ++ (characterPart : acc))
                    else parseNamePart >>= \part -> parseTypeSuffix collation False (part : acc)
            | collation == TypeCollationSuffix && asciiEqCI "COLLATE" raw -> do
                collatePart <- parseNamePart
                name <- parseName
                parseTypeSuffix collation False (reverse (nameParts (locValue name)) ++ (collatePart : acc))
            | asciiEqCI "WITHOUT" raw || asciiEqCI "WITH" raw -> do
                isTime <- wordIsAt 1 "TIME"
                isZone <- wordIsAt 2 "ZONE"
                if isTime && isZone
                    then do
                        parts <- replicateM 3 parseNamePart
                        parseTypeSuffix collation False (reverse parts ++ acc)
                    else pure (reverse acc)
        _ -> pure (reverse acc)

parseArrayDims :: Int -> P Int
parseArrayDims !n =
    matchTok TokLBracket >>= \case
        Nothing -> pure n
        Just _ -> do
            mt <- peekToken
            when (matchesLitNumber mt) (void advanceTok)
            _ <- expectTok TokRBracket
            parseArrayDims (n + 1)
    where
        matchesLitNumber (Just (TokLiteral LitNumber _)) = True
        matchesLitNumber _ = False

-- ---------------------------------------------------------------------------
-- Index key parts and constraint names
-- ---------------------------------------------------------------------------

-- | Parse an optional constraint or index name when the next token is a word.
parseOptionalConstraintName :: P (Maybe (Located NamePart))
parseOptionalConstraintName =
    peekTok >>= \case
        Just (L _ (TokWord _)) -> Just <$> parseNamePart
        _ -> pure Nothing

-- | Parse a parenthesized index key list.
parseIndexKeyList :: P [Located IndexKeyPart]
parseIndexKeyList = parseParenList parseIndexKeyPart

-- | Parse one index key with optional prefix length, direction, and null order.
parseIndexKeyPart :: P (Located IndexKeyPart)
parseIndexKeyPart = withLocated do
    mt <- peekTok
    (expr, prefix) <- case mt of
        Just (L lpSp TokLParen) -> do
            allowExprKeys <- allowSupport (idxExpressionKeys . gramIndex)
            unless allowExprKeys $
                throwParse ParseUnsupported lpSp "expression index keys are not supported in this dialect"
            (,Nothing) <$> parseExpr
        Just (L _ (TokWord _)) -> do
            name <- parseName
            next <- peekToken
            open1 <- peekTokAt 1
            open2 <- peekTokAt 2
            allowPrefix <- allowSupport (idxPrefixLength . gramIndex)
            case (next, open1, open2) of
                (Just TokLParen, Just (L _ (TokLiteral LitNumber raw)), Just (L _ TokRParen))
                    | allowPrefix
                    , length (nameParts (locValue name)) == 1
                    , not (BS.null raw)
                    , BS.all (\b -> b >= 48 && b <= 57) raw -> do
                        prefixExpr <- inParens parseExpr
                        pure (L (locSpan name) (ExprColumn name), Just prefixExpr)
                (Just TokLParen, _, _) -> do
                    when allowPrefix $
                        throwParse
                            ParseUnsupported
                            (locSpan name)
                            "unparenthesized function calls are not valid index key parts in MySQL/MariaDB"
                    call <- parseFunctionCallTail name
                    pure (L (locSpan call) (ExprCall call), Nothing)
                _ -> pure (L (locSpan name) (ExprColumn name), Nothing)
        _ -> (,Nothing) <$> parseExpr
    -- The direct name/call paths above do not go through the Pratt loop.
    -- Keep COLLATE inside the indexed expression, before ASC/DESC.
    allowCollation <- allowSupport (idxKeyCollation . gramIndex)
    key <- if allowCollation then collated expr else pure expr
    IndexKeyPart key prefix <$> parseSortDirection <*> parseNullsOrder
    where
        collated lhs =
            whenWord "COLLATE" collationName >>= \case
                Nothing -> pure lhs
                Just name -> collated (L (mergeSpan (locSpan lhs) (locSpan name)) (ExprCollate lhs name))
        collationName = withLocated do
            part <-
                peekTok >>= \case
                    Just (L sp (TokLiteral LitString raw)) -> advanceTok $> L sp (NamePart raw True)
                    _ -> parseNamePart
            pure (Name [part])

-- | Dialect-dispatched parser producing 'ParsedScript' with exact spans.
module Occam.Frontend.Parser (
    ParseErrorKind (..),
    ParseError (..),
    ParsedScript (..),
    parseQualifiedName,
    parseUnit,
    parseScript,
    parseScriptUnits,
    parseSplitUnits,
    configureSqlMode,
    statementChangesGrammarContext,
    module Occam.Frontend.AST,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isAsciiUpper, isDigit)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector (Vector)
import Data.Vector qualified as V
import Occam.Frontend.AST
import Occam.Frontend.Lexer (
    Keyword (KwAtomic, KwBegin, KwEnd, KwNot),
    LexError (..),
    SpannedToken,
    Token (..),
    asciiUpperBS,
    isExecutableCommentToken,
    isKeywordToken,
    isTriviaToken,
    isWhitespaceToken,
    lexSQLStrict,
 )
import Occam.Frontend.Parser.Core
import Occam.Frontend.Parser.Query (parseQueryIn)
import Occam.Frontend.Parser.Stmt (parseStatement)
import Occam.Frontend.Span (ByteSpan (..), Located (..), spanEnd, spanStart)
import Occam.Frontend.Splitter (SplitUnit (..), splitSQL)
import Occam.Parser.Dialect (DialectProfile (..))
import Occam.Parser.Grammar (
    ExprGrammar (..),
    GrammarProfile (..),
    MySQLPipesMode (..),
    SymbolicOperatorStyle (..),
 )
import Occam.Parser.Types (SQLDialect (MariaDB), ServerConfig (..))

-- | Parse exactly one SQL name under the dialect's identifier rules.
parseQualifiedName :: DialectProfile -> ByteString -> Either ParseError (Located Name)
parseQualifiedName profile sql = do
    tokens <- either (Left . lexErrorToParseError) Right (lexSQLStrict profile sql)
    let names = V.filter (not . isWhitespaceToken . locValue) tokens
    runParser
        profile
        names
        (BS.length sql)
        parseQueryIn
        parseStatement
        (parseName <* expectStatementEnd)

{- | Parse a single split unit.  Leading/trailing trivia and a trailing
statement terminator are excluded from the returned statement span.
-}
parseUnit :: DialectProfile -> SplitUnit -> Either ParseError (Located Statement)
parseUnit profile unit = parseUnitStatement profile unit >>= requireStatement unit

requireStatement :: SplitUnit -> Maybe (Located Statement) -> Either ParseError (Located Statement)
requireStatement _ (Just statement) = Right statement
requireStatement unit Nothing =
    let s = spanStart (splitUnitSpan unit)
     in Left (ParseError ParseUnexpectedEnd (ByteSpan s s) "empty SQL statement")

parseUnitStatement :: DialectProfile -> SplitUnit -> Either ParseError (Maybe (Located Statement))
parseUnitStatement profile unit
    | Just lexErr <- splitUnitLexError unit = Left (lexErrorToParseError lexErr)
    | Just delimiter <- splitUnitDelimiterDirective unit =
        Right (Just (L (splitUnitSpan unit) (StatementDelimiter delimiter)))
    -- The splitter owns nesting. Only the complete, top-level MariaDB
    -- envelope executes here, even if its body contains opaque syntax.
    | dialectId profile == MariaDB
    , keywordAt 0 KwBegin
    , keywordAt 1 KwNot
    , keywordAt 2 KwAtomic
    , keywordAt (V.length tokens - 1) KwEnd =
        Right (Just (L (splitUnitSpan unit) StatementMariaDBAnonymousBlock))
    | V.any (isExecutableCommentToken . locValue) (splitUnitTokens unit) =
        Right (Just (L (splitUnitSpan unit) StatementOpaqueExecutableComment))
    | MySQLSymbolicOperators PipesModeUnknown <- symbolicOperators profile
    , V.any ((== TokOperator "||") . locValue) tokens =
        Right (Just (L (splitUnitSpan unit) StatementOpaqueMySQLPipes))
    | V.null tokens = Right Nothing
    | otherwise = Just <$> runUnitParser profile tokens (spanEnd (splitUnitSpan unit))
    where
        tokens = statementTokens (splitUnitTokens unit)
        keywordAt i kw = maybe False (isKeywordToken kw . locValue) (tokens V.!? i)

{- | Lex, split, and parse every SQL statement in @sql@ under @profile@.
Recognized client delimiter directives are consumed by the splitter.
-}
parseScript :: DialectProfile -> ByteString -> Either ParseError ParsedScript
parseScript profile sql = do
    units <- either (Left . lexErrorToParseError) Right (splitSQL profile sql)
    ParsedScript . catMaybes
        <$> traverse snd (parseSplitStatements profile (filter (isNothing . splitUnitDelimiterDirective) units))

{- | Keep each unit and its own parse result, including recognized client directives.
Invalid UTF-8 is a script-wide error. A trailing lexical failure belongs to its unit.
-}
parseScriptUnits ::
    DialectProfile -> ByteString -> Either LexError [(SplitUnit, Either ParseError (Located Statement))]
parseScriptUnits profile sql = parseSplitUnits profile <$> splitSQL profile sql

{- | A single lexer/splitter profile is used for the script. Only the
interpretation of the already-tokenized operator changes between units.
-}
parseSplitUnits ::
    DialectProfile -> [SplitUnit] -> [(SplitUnit, Either ParseError (Located Statement))]
parseSplitUnits profile =
    map (\(unit, result) -> (unit, result >>= requireStatement unit)) . parseSplitStatements profile

parseSplitStatements ::
    DialectProfile -> [SplitUnit] -> [(SplitUnit, Either ParseError (Maybe (Located Statement)))]
parseSplitStatements profile =
    case symbolicOperators profile of
        MySQLSymbolicOperators initial -> go initial
        SharedSymbolicOperators -> plain
        PostgreSQLSymbolicOperators -> plain
    where
        plain = map (\unit -> (unit, parseUnitStatement profile unit))
        go _ [] = []
        go !mode (unit : rest) =
            let parsed = parseUnitStatement (withPipesMode mode profile) unit
                nextMode = fromMaybe mode (pipesModeTransition profile (fmap (fmap locValue) parsed))
             in (unit, parsed) : go nextMode rest

{- | An absent configuration means the dialect default. A configured value
is the session's comma-separated mode list, not a SQL expression.
-}
configureSqlMode :: ServerConfig -> DialectProfile -> DialectProfile
configureSqlMode server profile
    | MySQLSymbolicOperators _ <- symbolicOperators profile
    , Just modes <- Map.lookup "sql_mode" (serverVariables server) =
        withPipesMode (pipesMode profile modes) profile
    | otherwise = profile

{- | Whether a parsed statement can change the grammar of following units.
Reuse the same transition as ordered parsing, even if the new mode equals
the current mode. Unknown parse/opaque transitions are not independent.
-}
statementChangesGrammarContext :: DialectProfile -> Either ParseError Statement -> Bool
statementChangesGrammarContext profile parsed = case symbolicOperators profile of
    MySQLSymbolicOperators _ -> isJust (pipesModeTransition profile (Just <$> parsed))
    SharedSymbolicOperators -> False
    PostgreSQLSymbolicOperators -> False

symbolicOperators :: DialectProfile -> SymbolicOperatorStyle
symbolicOperators = exprSymbolicOperators . gramExpr . dialectGrammar

withPipesMode :: MySQLPipesMode -> DialectProfile -> DialectProfile
withPipesMode mode profile =
    let grammar = dialectGrammar profile
        expr = (gramExpr grammar) {exprSymbolicOperators = MySQLSymbolicOperators mode}
     in profile {dialectGrammar = grammar {gramExpr = expr}}

pipesMode :: DialectProfile -> Text -> MySQLPipesMode
pipesMode profile raw
    | not (all (T.all modeChar) modes) = PipesModeUnknown
    | any (`elem` concatModes) modes = PipesAsConcat
    | otherwise = PipesAsOr
    where
        modes = map (T.toUpper . T.strip) (T.splitOn "," raw)
        modeChar c = isAsciiUpper c || isDigit c || c == '_'
        -- MariaDB's compatibility modes additionally imply PIPES_AS_CONCAT.
        concatModes =
            ["PIPES_AS_CONCAT", "ANSI"]
                ++ if dialectId profile == MariaDB then ["DB2", "MAXDB", "MSSQL", "ORACLE", "POSTGRESQL"] else []

-- Nothing preserves the preceding mode; Just records a transition, including
-- an unknown one. This is also the capability used for local reparsing.
pipesModeTransition ::
    DialectProfile -> Either ParseError (Maybe Statement) -> Maybe MySQLPipesMode
pipesModeTransition profile = \case
    Left _ -> Just PipesModeUnknown
    Right Nothing -> Nothing
    Right (Just stmt) -> case stmt of
        StatementOpaqueExecutableComment -> Just PipesModeUnknown
        StatementOpaqueMySQLPipes -> Just PipesModeUnknown
        StatementMariaDBAnonymousBlock -> Just PipesModeUnknown
        StatementCall _ -> Just PipesModeUnknown
        StatementExecute _ -> Just PipesModeUnknown
        StatementSet (L _ st) -> foldl' (afterSet profile (setScope st)) Nothing (setItems st)
        _ -> Nothing

afterSet ::
    DialectProfile -> SetScope -> Maybe MySQLPipesMode -> Located SetItem -> Maybe MySQLPipesMode
afterSet profile scope prior (L _ item)
    | setsSessionMode scope (setItemTarget item) =
        Just $ case setItemValue item of
            [L _ (ExprLiteral (Literal LitString raw))]
                | Just ('\'', rest) <- BSC.uncons raw
                , Just (value, '\'') <- BSC.unsnoc rest ->
                    pipesMode profile (TE.decodeUtf8 value)
            _ -> PipesModeUnknown
    | otherwise = prior

setsSessionMode :: SetScope -> SetTarget -> Bool
setsSessionMode scope target = case target of
    SetTargetName (L _ (Name [L _ part])) ->
        scope /= SetScopeGlobal && isModeName (namePartRaw part)
    SetTargetSysVar (L _ raw) -> case BSC.split '.' (BSC.drop 2 (asciiUpperBS raw)) of
        [name] -> scope /= SetScopeGlobal && isModeName name
        [qualifier, name] -> qualifier `elem` ["SESSION", "LOCAL"] && isModeName name
        _ -> False
    _ -> False
    where
        isModeName name = asciiUpperBS name `elem` ["SQL_MODE", "`SQL_MODE`"]

runUnitParser ::
    DialectProfile -> Vector SpannedToken -> Int -> Either ParseError (Located Statement)
runUnitParser profile tokens endOffset =
    runParser profile tokens endOffset parseQueryIn parseStatement parsedStatement

parsedStatement :: P (Located Statement)
parsedStatement = parseStatement GeneralStatement <* expectStatementEnd

statementTokens :: Vector SpannedToken -> Vector SpannedToken
statementTokens toks = V.unsafeSlice 0 (endIndex (V.length withoutTrivia)) withoutTrivia
    where
        withoutTrivia = V.filter (not . isTriviaToken . locValue) toks
        endIndex !n
            | n > 0 && locValue (V.unsafeIndex withoutTrivia (n - 1)) == TokSemicolon = endIndex (n - 1)
            | otherwise = n

lexErrorToParseError :: LexError -> ParseError
lexErrorToParseError lexErr =
    ParseError
        { parseErrorKind = ParseLexicalError
        , parseErrorSpan = ByteSpan off off
        , parseErrorMessage = lexErrorMessage lexErr
        }
    where
        off = lexErrorOffset lexErr

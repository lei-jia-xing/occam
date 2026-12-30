-- | Pure-Haskell parsing pipeline producing 'ParsedSQL' from 'ParseOptions' and SQL bytes.
module Occam.Frontend.Pipeline (
    parseFrontend,
    parseFrontendFiles,
    sessionInit,
    statementCannotProduceResult,
    isRoutineDDL,
) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Traversable (mapAccumL)
import Data.Vector (Vector)
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core
import Occam.Core.Types qualified as Core
import Occam.Facts (
    ParserEdit (..),
    StatementFacts (..),
    StatementUnit (..),
 )
import Occam.Frontend.AST.DDL qualified as AST
import Occam.Frontend.AST.DML qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Columns (
    ColumnInput (..),
    PreParsedUnit (..),
    assembleColumnsWith,
    columnEdits,
 )
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    IdentifierRules,
    clickHouseFunctionName,
    foldIdentText,
    identifierRulesFor,
    literalIdentifierPart,
    makeAnalysisContext,
    nameFromASTWith,
    unwrapExplainAnalyze,
 )
import Occam.Frontend.Edits (StatementEditPlan (..), statementEditPlan)
import Occam.Frontend.Lexer (LexError (..), SpannedToken)
import Occam.Frontend.Parser (
    ParseError,
    configureSqlMode,
    parseSplitUnits,
    statementChangesGrammarContext,
 )
import Occam.Frontend.Semantics (isRoutineDDL, statementSemantics)
import Occam.Frontend.Semantics.Nested (checkDuckDBCteOwners, checkPostgreSQLCteOwners, hasCopyCte)
import Occam.Frontend.Span (
    ByteSpan (..),
    Located (..),
    isUtf8Boundary,
    unsafeSliceSpan,
 )
import Occam.Frontend.Splitter (SplitUnit (..), splitSQL)
import Occam.Parser.Dialect (
    DialectProfile (..),
    SemanticsProfile (..),
    dialectProfile,
 )
import Occam.Parser.Types (
    ParseOptions (..),
    ParsedSQL (..),
    ParserError (..),
    ParserErrorKind (..),
    SQLDialect (..),
    ServerConfig (..),
 )
import Occam.Parser.Validate (validateColumns)

-- The budget applies to the whole statement. Do not emit syntax edits
-- or script-wide column bundles that change which rows it examines.
hasRowsExamined :: Core.SemanticFacts -> Bool
hasRowsExamined = any ((== Core.MariaDBRowsExaminedBarrier) . Core.barrierReason) . Core.factBarriers

-- | Intermediate parsed unit held until the script-wide @pureTableEnabled@ flag is known.
data PendingUnit = PendingUnit
    { pendingStart :: !Int
    , pendingEnd :: !Int
    , pendingTokens :: !(Vector SpannedToken)
    , pendingResult :: !(Either ParseError AST.Statement)
    }

{- | Parse @sql@ under @options@ using the pure-Haskell lexer, splitter, parser,
and analysis passes.

* Rejects invalid UTF-8 with 'ParserInvalidUtf8'.
* Trims each statement span to exclude leading/trailing trivia and terminators,
  preserving lexical-error suffix units and extending trailing unparsed EOF units
  to the end of the source.
* Disables @ctxPureTableEnabled@ script-wide whenever any routine DDL or parse/lex
  error appears anywhere in the script. DuckDB macro bodies may still
  classify unshadowed builtins when every routine definition is a known macro.
* Sets 'unitCannotProduceResult' via the strict allowlist
  'statementCannotProduceResult' (forced 'False' whenever any lexical or parse
  error is present).
* Sets 'unitFacts' to 'Nothing' when the unit has a parse error or
  'parseSpanOnly' is 'True'; respects 'parseSyntaxOnly' (ignored when
  @parseColumnIR || parseColumnBundles@).
* Runs 'assembleColumnsWith' only when 'parseColumnBundles' is 'True' and
  'parseSpanOnly' is 'False'.
* Validates all unit, edit, and column byte spans against UTF-8 boundaries.
-}
parseFrontend :: ParseOptions -> ByteString -> Either ParserError ParsedSQL
parseFrontend options sql = NE.head <$> first snd (parseFrontendFiles options (((), sql) :| []))

{- | Split each file with its own byte offsets and client delimiter, but parse
the resulting statements in one session and discover routines across files.
Fatal errors retain the source label supplied by the caller.
-}
parseFrontendFiles ::
    ParseOptions -> NonEmpty (source, ByteString) -> Either (source, ParserError) (NonEmpty ParsedSQL)
parseFrontendFiles options sources = do
    files <- traverse splitFile sources
    let grouped = case files of
            (source, units) :| [] -> prepare source (parseSplitUnits profile units) :| []
            _ -> snd (mapAccumL takeFile (parseSplitUnits profile (foldMap snd files)) files)
        hasLexError = any (\(_, lexError, _) -> lexError) grouped
        pending = foldMap (\(_, _, units) -> units) grouped
        pureTableEnabled =
            needsSemantics
                && not hasLexError
                && all (either (const False) (not . mayChangeRoutineDefinitions) . pendingResult) pending
        context = scriptContext options hasLexError pureTableEnabled pending
    traverse (finish context) grouped
    where
        profile = configureSqlMode (parseServerConfig options) (dialectProfile (parseDialect options))
        splitFile source@(label, sql) = case splitSQL profile sql of
            Left err -> Left (label, ParserError ParserInvalidUtf8 (lexErrorMessage err))
            Right units -> Right (source, filter (isNothing . splitUnitDelimiterDirective) units)
        takeFile remaining (source, units) =
            let (local, rest) = splitAt (length units) remaining
             in (rest, prepare source local)
        prepare source@(_, sql) parsed =
            let lexError = any (isJust . splitUnitLexError . fst) parsed
             in (source, lexError, parsePending checkBindings (BS.length sql) lexError parsed)
        checkBindings
            | needsSemantics && parseDialect options == PostgreSQL = checkPostgreSQLCteOwners
            | needsSemantics && parseDialect options == DuckDB = checkDuckDBCteOwners
            | otherwise = Right
        needsSemantics =
            not (parseSpanOnly options)
                && (not (parseSyntaxOnly options) || parseColumnIR options || parseColumnBundles options)
        finish context ((label, sql), fileLexError, filePending) = first (label,) $ do
            built <- buildUnits options profile sql fileLexError context filePending
            let units = map fst built
                rawColumns =
                    if parseColumnBundles options
                        && not (parseSpanOnly options)
                        && not (any (maybe False (hasRowsExamined . factSemantics) . unitFacts) units)
                        then assembleColumnsWith sql (map snd built)
                        else []
            columns <- validateColumns sql units rawColumns
            pure (ParsedSQL (sessionInit options) units columns)

-- | Compute initial 'Core.SessionInit' from 'ParseOptions', folding configured identifiers.
sessionInit :: ParseOptions -> Core.SessionInit
sessionInit options =
    Core.SessionInit
        { Core.sessionNamespacePrefix =
            case serverNamespacePrefix server of
                [] | dialect == ClickHouse -> [Core.Ident "default"]
                prefix -> map (sessionConfigIdent rules) prefix
        , Core.sessionSearchPath =
            map (sessionSearchPathEntry rules) (serverSearchPath server)
        , Core.sessionDefaultRelationSchema =
            case dialect of
                -- https://www.sqlite.org/lang_naming.html
                SQLite -> Just Core.SQLiteMain
                -- https://duckdb.org/docs/stable/sql/statements/create_table
                DuckDB -> Just Core.DuckDBMain
                PostgreSQL -> Just Core.PostgreSQLPublic
                _ -> Nothing
        , Core.sessionCurrentUser =
            fmap (sessionConfigIdent rules) (serverCurrentUser server)
        , Core.sessionAutocommit = serverAutocommit server
        , Core.sessionSavepointRelease = semSavepointRelease (dialectSemantics profile)
        , Core.sessionSettingsSurviveRollback = dialect `elem` [MySQL, MariaDB, DuckDB]
        , Core.sessionForeignKeyChecks =
            fromMaybe
                (semDefaultForeignKeyChecks (dialectSemantics profile))
                (serverForeignKeyChecks server)
        , Core.sessionVariables = serverVariables server
        , Core.sessionTempSchema = Core.Ident <$> semTempSchema (dialectSemantics profile)
        , Core.sessionSequenceTables = dialect == MariaDB
        , Core.sessionTempInNamespace = semTempInNamespace (dialectSemantics profile)
        , Core.sessionPermViewIgnoresTemp = semPermViewIgnoresTemp (dialectSemantics profile)
        , Core.sessionViewSourceBinding = semViewSourceBinding (dialectSemantics profile)
        , Core.sessionForeignKeyActionsFireTriggers =
            semForeignKeyActionsFireTriggers (dialectSemantics profile)
        , Core.sessionAlterColumnPhases =
            case dialect of
                MariaDB -> Core.AlterColumnPhasesMariaDB
                MySQL -> Core.AlterColumnPhasesMySQLConservative
                _ -> Core.AlterColumnPhasesNone
        }
    where
        dialect = parseDialect options
        profile = dialectProfile dialect
        server = parseServerConfig options
        rules = identifierRulesFor dialect server

sessionConfigIdent :: IdentifierRules -> Text -> Core.Ident
sessionConfigIdent rules raw =
    case literalIdentifierPart (T.strip raw) of
        Just (identText, quoted) -> foldIdentText rules IdentRelation quoted identText
        Nothing -> Core.Ident raw

sessionSearchPathEntry :: IdentifierRules -> Text -> Core.SearchPathEntry
sessionSearchPathEntry rules raw =
    let trimmed = T.strip raw
     in if trimmed == "$user" || trimmed == "\"$user\""
            then Core.SearchPathCurrentUser
            else Core.SearchPathName (Core.Name [sessionConfigIdent rules trimmed])

parsePending ::
    (AST.Statement -> Either ParseError AST.Statement) ->
    Int ->
    Bool ->
    [(SplitUnit, Either ParseError (Located AST.Statement))] ->
    [PendingUnit]
parsePending checkBindings sqlLen hasLexError = go
    where
        go [] = []
        go ((su, parsed) : rest) = parseOne su parsed (null rest) : go rest

        parseOne su parsed isLast =
            PendingUnit
                { pendingStart = start
                , pendingEnd = case parsed of
                    Left _
                        | isLast && isNothing (splitUnitDelimiterSpan su) && not hasLexError -> sqlLen
                    _ -> end
                , pendingTokens = splitUnitTokens su
                , pendingResult = parsed >>= checkBindings . locValue
                }
            where
                ByteSpan start end = splitUnitSpan su

{- | Issue #11 pilot: report raw CREATE TRIGGER bodies only. Other statements
may contain opaque syntax even when this list is empty.
-}
opaqueRegions :: AST.Statement -> [AST.OpaqueBody]
opaqueRegions (AST.StatementCreate (L _ stmt))
    | AST.CreateTriggerObject trigger <- locValue (AST.createObject stmt)
    , AST.TriggerRawBody body <- AST.createTriggerAction trigger =
        [body]
opaqueRegions _ = []

type UnitContext = ByteString -> PendingUnit -> AST.Statement -> AnalysisContext

scriptContext :: ParseOptions -> Bool -> Bool -> [PendingUnit] -> UnitContext
scriptContext options hasLexError pureTableEnabled pending = context
    where
        context sql unit stmt =
            ( makeAnalysisContext
                options
                sql
                (ByteSpan (pendingStart unit) (pendingEnd unit))
                (pendingTokens unit)
                (pureTableEnabled || (parseDialect options == DuckDB && macroDefinition stmt && macroOnly))
            )
                { ctxDuckMacroNames = macroNames
                , ctxClickHouseFunctionNames = clickHouseFunctions
                , ctxDuckOnlyMacroDDL = parseDialect options == DuckDB && macroOnly
                }
        macroNames
            | parseDialect options /= DuckDB || pureTableEnabled = Set.empty
            | otherwise =
                Set.fromList
                    [ (if AST.createMacroTable macro then Core.TableMacro else Core.ScalarMacro, ident)
                    | PendingUnit {pendingResult = Right (AST.StatementCreate (L _ create))} <- pending
                    , AST.CreateMacroObject macro <- [locValue (AST.createObject create)]
                    , Just ident <-
                        [nameFromASTWith rules IdentRelation (locValue (AST.createMacroName macro)) >>= Core.nameLast]
                    ]
        rules = identifierRulesFor DuckDB (parseServerConfig options)
        clickHouseFunctions
            | parseDialect options /= ClickHouse || pureTableEnabled = Set.empty
            | otherwise =
                Set.fromList
                    [ clickHouseFunctionName (locValue (AST.createRoutineName routine))
                    | PendingUnit {pendingResult = Right (AST.StatementCreate (L _ create))} <- pending
                    , AST.CreateFunctionObject routine <- [locValue (AST.createObject create)]
                    ]

        -- A macro body is traversed to bind reads, without executing it.
        -- Resolve possible shadowing calls separately, so an ordinary
        -- aggregate in the body need not fence the entire script.
        macroOnly = not hasLexError && all (either (const False) known . pendingResult) pending
        known stmt = macroDefinition stmt || dropMacroDefinition stmt || not (mayChangeRoutineDefinitions stmt)
        macroDefinition (AST.StatementCreate (L _ create)) = case locValue (AST.createObject create) of
            AST.CreateMacroObject _ -> True
            _ -> False
        macroDefinition _ = False
        dropMacroDefinition (AST.StatementDrop (L _ dropStmt)) =
            locValue (AST.dropObject dropStmt) `elem` [AST.DropMacro, AST.DropTableMacro]
        dropMacroDefinition _ = False

buildUnits ::
    ParseOptions ->
    DialectProfile ->
    ByteString ->
    Bool ->
    UnitContext ->
    [PendingUnit] ->
    Either ParserError [(StatementUnit, ColumnInput)]
buildUnits options profile sql hasLexError context = go 0 1 []
    where
        !sqlLen = BS.length sql

        go _ _ acc [] = Right (reverse acc)
        go !prevEnd !idx acc (unit : rest)
            | start < 0 || start >= end || end > sqlLen || start < prevEnd =
                Left (ParserError ParserInvalidSourceRange "frontend returned an invalid source byte range")
            | not (isUtf8Boundary sql start && isUtf8Boundary sql end) =
                Left (ParserError ParserInvalidSourceRange "frontend returned a source range splitting UTF-8")
            | otherwise = do
                analysis <- analyzeUnit unit
                let !statement =
                        Core.Statement
                            (Core.StatementId idx)
                            (Core.Span start end)
                            (unsafeSliceSpan (ByteSpan start end) sql)
                    !cannotProduceResult =
                        not hasLexError
                            && either (const False) statementCannotProduceResult (pendingResult unit)
                    !parseErr = either Just (const Nothing) (pendingResult unit)
                    !built =
                        StatementUnit
                            { unitStatement = statement
                            , unitFacts = fst <$> analysis
                            , unitParseError = parseErr
                            , unitOpaqueRegions = either (const []) opaqueRegions (pendingResult unit)
                            , unitCannotProduceResult = cannotProduceResult
                            , unitChangesGrammarContext = statementChangesGrammarContext profile (pendingResult unit)
                            }
                    columnInput = case analysis of
                        Nothing -> OpaqueUnit statement
                        Just (facts, parsed) -> AnalyzedUnit statement (factSemantics facts) parsed
                go end (idx + 1) ((built, columnInput) : acc) rest
            where
                !start = pendingStart unit
                !end = pendingEnd unit

        analyzeUnit unit
            | parseSpanOnly options = Right Nothing
            | Left _ <- pendingResult unit = Right Nothing
            | Right rawStmt <- pendingResult unit =
                let !start = pendingStart unit
                    !end = pendingEnd unit
                    ctx = context sql unit rawStmt
                    stmt = unwrapExplainAnalyze rawStmt
                    sem = statementSemantics ctx stmt
                    plan
                        | ctxSyntaxEdits ctx || (ctxDialect ctx == ClickHouse && parseColumnBundles options) =
                            statementEditPlan ctx stmt
                        | otherwise = StatementEditPlan [] False
                    edits
                        | hasRowsExamined sem = []
                        | ctxDialect ctx == DuckDB && (ctxSyntaxEdits ctx || ctxColumnIR ctx) && hasCopyCte stmt = []
                        | otherwise =
                            statementEditCandidates plan
                                ++ (if ctxColumnIR ctx then columnEdits ctx stmt else [])
                    parsed =
                        PreParsedUnit
                            profile
                            (ctxIdentRules ctx)
                            (pendingTokens unit)
                            (statementHasPositionalJoin plan)
                            rawStmt
                 in if all (validEdit start end) edits
                        then Right (Just (StatementFacts sem edits, parsed))
                        else Left (ParserError ParserInvalidEditRange "frontend returned an invalid edit range")

        validEdit !unitStart !unitEnd edit =
            parserEditStart edit >= unitStart
                && parserEditStart edit < parserEditEnd edit
                && parserEditEnd edit <= unitEnd
                && isUtf8Boundary sql (parserEditStart edit)
                && isUtf8Boundary sql (parserEditEnd edit)

{- | Strict allowlist of top-level SQL statements whose grammar production
cannot return a query result set in SQLite or DuckDB regardless of prior
schema, triggers, views, or session context.
-}
statementCannotProduceResult :: AST.Statement -> Bool
statementCannotProduceResult = \case
    AST.StatementCreate (L _ create) -> case locValue (AST.createObject create) of
        AST.CreateTableObject ct -> isNothing (AST.createTableAs ct)
        AST.CreateIndexObject _ -> True
        AST.CreateViewObject _ -> True
        AST.CreateTriggerObject _ -> True
        AST.CreateSchemaObject _ -> True
        _ -> False
    AST.StatementDrop (L _ dropStmt) -> case locValue (AST.dropObject dropStmt) of
        AST.DropTable -> True
        AST.DropIndex -> True
        AST.DropView -> True
        AST.DropMaterializedView -> True
        AST.DropSequence -> True
        AST.DropSchema -> True
        AST.DropDatabase -> True
        AST.DropTrigger -> True
        _ -> False
    AST.StatementAlter (L _ alterStmt) -> AST.alterObject alterStmt == AST.AlterObjectTable
    AST.StatementAttach _ -> True
    AST.StatementDetach _ -> True
    AST.StatementTransaction _ -> True
    AST.StatementInsert (L _ ins) -> isNothing (AST.insertWith ins) && null (AST.insertReturning ins)
    AST.StatementUpdate (L _ upd) -> isNothing (AST.updateWith upd) && null (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> isNothing (AST.deleteWith del) && null (AST.deleteReturning del)
    _ -> False

-- | Opaque units may also change user routines.
mayChangeRoutineDefinitions :: AST.Statement -> Bool
mayChangeRoutineDefinitions AST.StatementOpaqueExecutableComment = True
mayChangeRoutineDefinitions AST.StatementOpaqueMySQLPipes = True
mayChangeRoutineDefinitions AST.StatementMariaDBAnonymousBlock = True
mayChangeRoutineDefinitions stmt = isRoutineDDL stmt

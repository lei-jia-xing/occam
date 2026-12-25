-- | Pure static SQL slicing and migration/DDL risk analysis over the dependency graph.
module Occam.StaticAnalysis (
    SliceDirection (..),
    FindingSeverity (..),
    DestructiveKind (..),
    FindingLocation (..),
    DependentObject (..),
    StaticFinding (..),
    LintSummary (..),
    LintReport (..),
    GlobalBarrierHit (..),
    StallStatus (..),
    StallDiagnosticsInput (..),
    StallDiagnostics (..),
    selectObjectStatements,
    selectLineStatements,
    staticSliceSQL,
    analyzeStaticRisks,
    renderLintText,
    renderLintSarif,
    collectGlobalBarriers,
    buildStallDiagnostics,
) where

import Data.Aeson (ToJSON (..), Value, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (isSuffixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Occam.Core.Schema (
    AlterDomainDef (alterDomainTarget),
    AlterStatisticsDef (alterStatsTarget),
    AlterTable (alterTableChanges, alterTableTarget),
    AlterTypeDef (alterTypeTarget),
    DataWrite (dataWriteKind, dataWriteTarget),
    DomainDef (domainName),
    DropObject (..),
    DropOp (dropObjects),
    DuckMacroRef (..),
    Ident (identText),
    IndexDef (indexRef, indexTable),
    IndexRef (..),
    Name (..),
    NameRef (nameRefName),
    PartitionLink (linkChild),
    RefreshOp (refreshTarget),
    RenameOp (..),
    SchemaDef (schemaName),
    SequenceDef (sequenceName),
    SequenceWrite (sequenceWriteTarget),
    StatisticsDef (statsName, statsTable),
    TableDef (tableName),
    TriggerRef (..),
    TypeDef (typeName),
    ViewDef (viewName),
    WriteKind (TruncateWrite),
    nameText,
 )
import Occam.Core.Semantics (
    BarrierReason (
        MariaDBAnonymousBlockBarrier,
        MySQLMergeTableBarrier,
        SQLiteExecutionModeBarrier,
        SQLiteSequenceAccessBarrier,
        SyntaxErrorBarrier,
        UnknownDDLBarrier,
        UnknownStatementBarrier
    ),
    BarrierScope (GlobalScope),
    CatalogOp (..),
    ScopedBarrier (barrierReason, barrierScope),
    SemanticFacts (factBarriers, factOps),
    SessionInit,
    TriggerDef (triggerRef, triggerTable),
 )
import Occam.Core.Types (Span (..), Statement (..), StatementId (..))
import Occam.Dependency (
    BreakingAlter (..),
    DependencyGraph (..),
    DependentKind (..),
    LiveDependent (..),
    analyzeStatementsWithBarriers,
    breakingAlterChange,
 )
import Occam.Facts (StatementUnit (..))
import Occam.Frontend.Context (
    IdentifierClass (IdentRelation),
    identifierRulesFor,
    nameFromASTWith,
 )
import Occam.Frontend.Diagnostic (ParseError (..))
import Occam.Frontend.Parser (parseQualifiedName)
import Occam.Frontend.Span (ByteSpan (..), locValue, partitionPoint)
import Occam.Parser.Dialect (dialectProfile)
import Occam.Parser.Types (SQLDialect, defaultServerConfig, dialectName)
import Occam.Proposals (buildRelaxedGraph)
import Occam.Reducer.Statement (cutRemovedStatementInts)
import Occam.Slicer (backwardSliceManyFast, forwardSliceMany)
import Occam.Version (version)

-- | Direction of traversal when slicing the static dependency graph.
data SliceDirection
    = SliceBackward
    | SliceForward
    deriving (Eq, Show)

-- | Severity level emitted by static risk analysis.
data FindingSeverity
    = SeverityError
    | SeverityWarning
    | SeverityInfo
    deriving (Eq, Ord, Show)

instance ToJSON FindingSeverity where
    toJSON = \case
        SeverityError -> toJSON ("error" :: Text)
        SeverityWarning -> toJSON ("warning" :: Text)
        SeverityInfo -> toJSON ("info" :: Text)

-- | Class of potentially breaking or destructive DDL statement.
data DestructiveKind
    = DestructiveDrop
    | DestructiveTruncate
    | DestructiveRename
    | DestructiveAlter
    deriving (Eq, Show)

instance ToJSON DestructiveKind where
    toJSON = \case
        DestructiveDrop -> toJSON ("drop" :: Text)
        DestructiveTruncate -> toJSON ("truncate" :: Text)
        DestructiveRename -> toJSON ("rename" :: Text)
        DestructiveAlter -> toJSON ("alter" :: Text)

-- | Source location of a finding in 1-based line/column and UTF-8 byte offsets.
data FindingLocation = FindingLocation
    { locStatement :: !Int
    , locStartByte :: !Int
    , locEndByte :: !Int
    , locStartLine :: !Int
    , locStartCol :: !Int
    }
    deriving (Eq, Show)

instance ToJSON FindingLocation where
    toJSON FindingLocation {..} =
        object
            [ "statement" .= locStatement
            , "start_byte" .= locStartByte
            , "end_byte" .= locEndByte
            , "line" .= locStartLine
            , "column" .= locStartCol
            ]

-- | Live catalog object referencing a target modified or removed by a DDL statement.
data DependentObject = DependentObject
    { depObjKind :: !DependentKind
    , depObjName :: !Text
    }
    deriving (Eq, Ord, Show)

instance ToJSON DependentObject where
    toJSON DependentObject {..} =
        object
            [ "kind" .= dependentKindText depObjKind
            , "name" .= depObjName
            ]

dependentKindText :: DependentKind -> Text
dependentKindText = \case
    DepView -> "view"
    DepMaterializedView -> "materialized_view"
    DepForeignKey -> "foreign_key"
    DepIndex -> "index"
    DepTrigger -> "trigger"

-- | Single diagnostic produced by static migration/SQL analysis.
data StaticFinding = StaticFinding
    { findingSeverity :: !FindingSeverity
    , findingCode :: !Text
    , findingMessage :: !Text
    , findingLocation :: !FindingLocation
    , findingTargets :: ![Text]
    , findingDependents :: ![DependentObject]
    , findingRelatedStatements :: ![Int]
    }
    deriving (Eq, Show)

instance ToJSON StaticFinding where
    toJSON StaticFinding {..} =
        object
            [ "severity" .= findingSeverity
            , "code" .= findingCode
            , "message" .= findingMessage
            , "location" .= findingLocation
            , "targets" .= findingTargets
            , "dependents" .= findingDependents
            , "related_statements" .= findingRelatedStatements
            ]

-- | Aggregate finding counts across a lint report.
data LintSummary = LintSummary
    { summaryErrors :: !Int
    , summaryWarnings :: !Int
    , summaryInfo :: !Int
    }
    deriving (Eq, Show)

instance ToJSON LintSummary where
    toJSON LintSummary {..} =
        object
            [ "errors" .= summaryErrors
            , "warnings" .= summaryWarnings
            , "info" .= summaryInfo
            ]

-- | Complete static risk report for one SQL script.
data LintReport = LintReport
    { lintDialect :: !SQLDialect
    , lintStatements :: !Int
    , lintSummary :: !LintSummary
    , lintFindings :: ![StaticFinding]
    , lintUnmodeledStatements :: ![Int]
    }
    deriving (Eq, Show)

instance ToJSON LintReport where
    toJSON LintReport {..} =
        object
            [ "dialect" .= dialectName lintDialect
            , "statements" .= lintStatements
            , "summary" .= lintSummary
            , "findings" .= lintFindings
            , "unmodeled_statements" .= lintUnmodeledStatements
            ]

{- | Resolve user-supplied object names against statements that define, alter, target, or drop them.
Accepts the dialect's SQL identifiers and returns all unresolved names on 'Left'.
-}
selectObjectStatements :: SQLDialect -> [Text] -> DependencyGraph -> Either [Text] IntSet
selectObjectStatements dialect queries graph =
    case unresolved of
        (_ : _) -> Left unresolved
        [] -> Right (IntSet.fromList matched)
    where
        profile = dialectProfile dialect
        rules = identifierRulesFor dialect defaultServerConfig
        stmtTargets =
            [ (unStatementId sid, concatMap opTargetNames (factOps facts))
            | (sid, facts) <- Map.toAscList (graphFacts graph)
            ]
        resolveOne raw = case parseTarget raw of
            Nothing -> Left raw
            Just target ->
                let hits =
                        [ sid
                        | (sid, names) <- stmtTargets
                        , any (matchObjectName target) names
                        ]
                 in if null hits then Left raw else Right hits
        parseTarget =
            either (const Nothing) (nameFromASTWith rules IdentRelation . locValue)
                . parseQualifiedName profile
                . TE.encodeUtf8
        (unresolved, matchedGroups) = foldr collect ([], []) queries
        collect q (errs, hits) = case resolveOne q of
            Left err -> (err : errs, hits)
            Right found -> (errs, found : hits)
        matched = concat matchedGroups

{- | Resolve 1-based source line numbers to statements whose UTF-8 span covers each line.
Returns any line numbers that fall outside every statement on 'Left'.
-}
selectLineStatements :: ByteString -> [Int] -> [Statement] -> Either [Int] IntSet
selectLineStatements sql lineNums statements =
    case unmatched of
        (_ : _) -> Left unmatched
        [] -> Right (IntSet.fromList matched)
    where
        source = indexSource sql
        ranges =
            [ ( unStatementId (stmtId stmt)
              , lineNumber source start
              , lineNumber source (max start (end - 1))
              )
            | stmt <- statements
            , let Span start end = stmtSpan stmt
            ]
        (unmatched, matchedGroups) = foldr collect ([], []) lineNums
        collect lineNo (errs, hits) =
            let matching = [sid | (sid, sLine, eLine) <- ranges, lineNo >= sLine && lineNo <= eLine]
             in if null matching then (lineNo : errs, hits) else (errs, matching : hits)
        matched = concat matchedGroups

{- | Suffix-match normalized identifier parts so @orders@ matches @public.orders@
while @public.orders@ does not match @archive.orders@.
-}
matchObjectName :: Name -> Name -> Bool
matchObjectName (Name wanted) (Name actual) =
    not (null wanted) && wanted `isSuffixOf` actual

-- | Slice @sql@ in exact source bytes using the supplied dependency graph.
staticSliceSQL ::
    ByteString ->
    [Statement] ->
    DependencyGraph ->
    SliceDirection ->
    IntSet ->
    ([Statement], ByteString)
staticSliceSQL sql statements graph direction roots =
    let kept = case direction of
            SliceBackward -> backwardSliceManyFast roots graph
            SliceForward -> forwardSliceMany roots graph
     in ( filter (\stmt -> IntSet.member (unStatementId (stmtId stmt)) kept) statements
        , cutRemovedStatementInts sql statements kept
        )

{- | Compute actionable static migration and DDL risks: syntax errors, MySQL/MariaDB
implicit DDL commits inside active transactions, and destructive DDL annotated with
live catalog dependents (views, FKs, indexes, triggers) and downstream statements.
-}
analyzeStaticRisks ::
    SQLDialect ->
    SessionInit ->
    ByteString ->
    [StatementUnit] ->
    DependencyGraph ->
    Map StatementId (Maybe StatementId) ->
    Map StatementId [LiveDependent] ->
    LintReport
analyzeStaticRisks dialect initialSession sql units graph implicitCommits liveDependents =
    LintReport
        { lintDialect = dialect
        , lintStatements = length units
        , lintSummary = summarize findings
        , lintFindings = findings
        , lintUnmodeledStatements =
            [ unStatementId sid
            | (sid, facts) <- Map.toAscList (graphFacts graph)
            , any (isUnmodeled . barrierReason) (factBarriers facts)
            ]
        }
    where
        isUnmodeled = \case
            UnknownStatementBarrier -> True
            UnknownDDLBarrier -> True
            MariaDBAnonymousBlockBarrier -> True
            MySQLMergeTableBarrier -> True
            SQLiteExecutionModeBarrier -> True
            SQLiteSequenceAccessBarrier -> True
            _ -> False

        stmtList = map unitStatement units
        source = indexSource sql
        -- Use the barrier-free graph for downstream statement attribution so
        -- unrelated SET or procedural statements do not fabricate impact.
        relaxedGraph = buildRelaxedGraph initialSession stmtList graph
        findings = concatMap unitFindings units

        unitFindings unit =
            let stmt = unitStatement unit
                sid = stmtId stmt
                sidInt = unStatementId sid
                stmtLoc = makeLocation source sidInt (stmtSpan stmt)
                parseFindings = case unitParseError unit of
                    Nothing -> []
                    Just err ->
                        let ByteSpan s e = parseErrorSpan err
                         in [ StaticFinding
                                { findingSeverity = SeverityError
                                , findingCode = "parse-error"
                                , findingMessage = parseErrorMessage err
                                , findingLocation = makeLocation source sidInt (Span s e)
                                , findingTargets = []
                                , findingDependents = []
                                , findingRelatedStatements = []
                                }
                            ]
                implicitCommitFindings = case Map.lookup sid implicitCommits of
                    Nothing -> []
                    Just opener ->
                        let related = maybe [] (pure . unStatementId) opener
                            openerText = case opener of
                                Just (StatementId openId) ->
                                    " opened at statement #" <> T.pack (show openId)
                                Nothing ->
                                    " (active transaction or autocommit disabled)"
                         in [ StaticFinding
                                { findingSeverity = SeverityWarning
                                , findingCode = "implicit-ddl-commit"
                                , findingMessage =
                                    "DDL statement forces an implicit commit inside an active transaction"
                                        <> openerText
                                , findingLocation = stmtLoc
                                , findingTargets = []
                                , findingDependents = []
                                , findingRelatedStatements = related
                                }
                            ]
                ops = maybe [] factOps (Map.lookup sid (graphFacts graph))
                dependents =
                    IntSet.toAscList $
                        IntSet.delete sidInt (forwardSliceMany (IntSet.singleton sidInt) relaxedGraph)
                liveObjs =
                    [ DependentObject (depKind d) (nameText (depName d))
                    | d <- Map.findWithDefault [] sid liveDependents
                    ]
                destructiveFindings =
                    [ mkDestructiveFinding stmtLoc kind targets actions liveObjs dependents
                    | (kind, targets, actions) <- concatMap destructiveTargets ops
                    ]
             in parseFindings ++ implicitCommitFindings ++ destructiveFindings

        mkDestructiveFinding loc kind targets actions liveObjs dependents =
            let severity =
                    if null liveObjs && null dependents
                        then SeverityInfo
                        else SeverityWarning
                targetTexts = map nameText targets
                targetList =
                    if null targetTexts
                        then ""
                        else " on " <> T.intercalate ", " targetTexts
                actionSuffix =
                    case actions of
                        [] -> ""
                        _ -> " (actions: " <> T.intercalate "; " (map breakingActionText actions) <> ")"
                objSuffix =
                    if null liveObjs
                        then ""
                        else
                            " (breaks/references: "
                                <> T.intercalate
                                    ", "
                                    [dependentKindText (depObjKind o) <> " " <> depObjName o | o <- liveObjs]
                                <> ")"
                stmtSuffix =
                    if null dependents
                        then ""
                        else
                            " (later dependents: "
                                <> T.intercalate ", " (map (\i -> "#" <> T.pack (show i)) dependents)
                                <> ")"
             in StaticFinding
                    { findingSeverity = severity
                    , findingCode = "destructive-ddl"
                    , findingMessage =
                        destructiveVerb kind <> targetList <> actionSuffix <> objSuffix <> stmtSuffix
                    , findingLocation = loc
                    , findingTargets = targetTexts
                    , findingDependents = liveObjs
                    , findingRelatedStatements = dependents
                    }

        destructiveVerb = \case
            DestructiveDrop -> "DROP statement"
            DestructiveTruncate -> "TRUNCATE statement"
            DestructiveRename -> "RENAME statement"
            DestructiveAlter -> "Potentially breaking ALTER TABLE"

        summarize = foldl' step (LintSummary 0 0 0)
        step acc finding = case findingSeverity finding of
            SeverityError -> acc {summaryErrors = summaryErrors acc + 1}
            SeverityWarning -> acc {summaryWarnings = summaryWarnings acc + 1}
            SeverityInfo -> acc {summaryInfo = summaryInfo acc + 1}

-- | Render a 'LintReport' as concise single-line diagnostics.
renderLintText :: LintReport -> Text
renderLintText LintReport {..} =
    T.unlines (diagnostics ++ coverage)
    where
        diagnostics
            | null lintFindings && null lintUnmodeledStatements =
                ["No static risks found (" <> T.pack (show lintStatements) <> " statements)."]
            | otherwise = map formatFinding lintFindings ++ [summaryLine]
        coverage
            | null lintUnmodeledStatements = []
            | otherwise =
                [ "Static coverage is incomplete for unmodeled statements: "
                    <> T.intercalate ", " (map (("#" <>) . T.pack . show) lintUnmodeledStatements)
                    <> "."
                ]
        formatFinding StaticFinding {..} =
            let FindingLocation {..} = findingLocation
                singleLineMsg =
                    let collapsed = T.unwords (T.words findingMessage)
                        (prefix, rest) = T.splitAt 160 collapsed
                     in if T.null rest then prefix else prefix <> "…"
             in T.pack (show locStartLine)
                    <> ":"
                    <> T.pack (show locStartCol)
                    <> ": "
                    <> severityText findingSeverity
                    <> " ["
                    <> findingCode
                    <> "]: "
                    <> singleLineMsg
        severityText = \case
            SeverityError -> "error"
            SeverityWarning -> "warning"
            SeverityInfo -> "info"
        LintSummary {..} = lintSummary
        summaryLine =
            T.pack (show lintStatements)
                <> " statements: "
                <> T.pack (show summaryErrors)
                <> " error(s), "
                <> T.pack (show summaryWarnings)
                <> " warning(s), "
                <> T.pack (show summaryInfo)
                <> " info."

-- | Render a 'LintReport' as a SARIF v2.1.0 JSON document for CI code scanning.
renderLintSarif :: Text -> LintReport -> Value
renderLintSarif rawArtifactUri LintReport {..} =
    object
        [ "$schema" .= ("https://json.schemastore.org/sarif-2.1.0.json" :: Text)
        , "version" .= ("2.1.0" :: Text)
        , "runs"
            .= [ object
                    [ "tool"
                        .= object
                            [ "driver"
                                .= object
                                    [ "name" .= ("occam" :: Text)
                                    , "version" .= T.pack version
                                    , "informationUri" .= ("https://github.com/lei-jia-xing/occam" :: Text)
                                    , "rules" .= sarifRules
                                    ]
                            ]
                    , "results" .= map findingToSarif lintFindings
                    , "properties"
                        .= object
                            [ "dialect" .= dialectName lintDialect
                            , "statements" .= lintStatements
                            , "unmodeled_statements" .= lintUnmodeledStatements
                            ]
                    ]
               ]
        ]
    where
        artifactUri = normalizeSarifUri rawArtifactUri
        knownRuleIds = Set.fromList (map fst builtinSarifRules)
        extraRuleIds =
            dedupOrd
                [ findingCode f
                | f <- lintFindings
                , not (Set.member (findingCode f) knownRuleIds)
                ]
        sarifRules =
            map mkBuiltinRule builtinSarifRules
                ++ map (\rid -> mkRule rid ("Static SQL finding: " <> rid) ("warning" :: Text)) extraRuleIds
        mkBuiltinRule (rid, (desc, lvl)) = mkRule rid desc lvl
        mkRule rid desc lvl =
            object
                [ "id" .= rid
                , "shortDescription" .= object ["text" .= desc]
                , "defaultConfiguration" .= object ["level" .= lvl]
                ]
        findingToSarif StaticFinding {..} =
            let FindingLocation {..} = findingLocation
                byteLen = max 0 (locEndByte - locStartByte)
             in object
                    [ "ruleId" .= findingCode
                    , "level" .= sarifLevel findingSeverity
                    , "message" .= object ["text" .= findingMessage]
                    , "locations"
                        .= [ object
                                [ "physicalLocation"
                                    .= object
                                        [ "artifactLocation" .= object ["uri" .= artifactUri]
                                        , "region"
                                            .= object
                                                [ "startLine" .= locStartLine
                                                , "startColumn" .= locStartCol
                                                , "byteOffset" .= locStartByte
                                                , "byteLength" .= byteLen
                                                ]
                                        ]
                                ]
                           ]
                    , "properties"
                        .= object
                            [ "statement" .= locStatement
                            , "targets" .= findingTargets
                            , "dependents" .= findingDependents
                            , "related_statements" .= findingRelatedStatements
                            ]
                    ]

builtinSarifRules :: [(Text, (Text, Text))]
builtinSarifRules =
    [ ("parse-error", ("SQL syntax error under target dialect", "error"))
    , ("implicit-ddl-commit", ("DDL forces an implicit commit inside an active transaction", "warning"))
    , ("destructive-ddl", ("Destructive or breaking DDL statement", "warning"))
    ]

sarifLevel :: FindingSeverity -> Text
sarifLevel = \case
    SeverityError -> "error"
    SeverityWarning -> "warning"
    SeverityInfo -> "note"

normalizeSarifUri :: Text -> Text
normalizeSarifUri raw
    | raw == "-" || T.null raw = "stdin"
    | otherwise = stripDotSlash (T.replace "\\" "/" raw)
    where
        stripDotSlash t = maybe t stripDotSlash (T.stripPrefix "./" t)

data SourceIndex = SourceIndex !ByteString !(Vector Int)

indexSource :: ByteString -> SourceIndex
indexSource sql = SourceIndex sql (V.fromList (BS.elemIndices 0x0A sql))

lineNumber :: SourceIndex -> Int -> Int
lineNumber (SourceIndex sql newlines) offset =
    partitionPoint (< clampByteOffset sql offset) newlines + 1

clampByteOffset :: ByteString -> Int -> Int
clampByteOffset sql = max 0 . min (BS.length sql)

makeLocation :: SourceIndex -> Int -> Span -> FindingLocation
makeLocation source@(SourceIndex sql newlines) sid (Span start end) =
    let line = lineNumber source start
        lineStart = if line == 1 then 0 else newlines V.! (line - 2) + 1
        prefix = BS.take (clampByteOffset sql start - lineStart) (BS.drop lineStart sql)
        col = T.length (TE.decodeUtf8With lenientDecode prefix) + 1
     in FindingLocation
            { locStatement = sid
            , locStartByte = start
            , locEndByte = end
            , locStartLine = line
            , locStartCol = col
            }

opTargetNames :: CatalogOp -> [Name]
opTargetNames = \case
    DefineTableOp td -> [tableName td]
    DefineViewOp vd -> [viewName vd]
    RegisterInsertRouteOp {} -> []
    DefineIndexOp idx -> indexRefNames (indexRef idx) ++ [nameRefName (indexTable idx)]
    ChangeRuleOp owner _ _ -> [nameRefName owner]
    DefineTriggerOp tr -> triggerRefNames (triggerRef tr) ++ [nameRefName (triggerTable tr)]
    DefineSequenceOp sd -> [sequenceName sd]
    RenamePgSequenceOp source destination -> [nameRefName source, destination]
    DefineTypeOp td -> [typeName td]
    DefineDomainOp dd -> [domainName dd]
    DefineStatisticsOp sd -> [statsName sd, nameRefName (statsTable sd)]
    DefineSchemaOp sd -> [schemaName sd]
    ObserveOpaqueAttachOp ident -> [Name [ident]]
    ObserveDuckCatalogAlias _ _ -> []
    RecordDuckPreparedOp ident _ -> [Name [ident]]
    ExecuteDuckPreparedOp _ -> []
    ObserveDuckCatalogChoice -> []
    ReadDuckCatalogChoice -> []
    DefineDuckMacroOp (DuckMacroRef _ ref) _ _ _ -> [nameRefName ref]
    DropDuckMacroOp (DuckMacroRef _ ref) -> [nameRefName ref]
    CallDuckMacroOp _ _ -> []
    AttachSchemaOp ident -> [Name [ident]]
    DetachSchemaOp ident -> [Name [ident]]
    ReadOp _ -> []
    ReadAttachedMetadataOp _ -> []
    ReadTableCounterOp target -> [nameRefName target]
    ReadMySQLLastInsertIdOp -> []
    ReadMySQLWarningsOp -> []
    ReadMariaDBRowCountOp -> []
    ReadMariaDBFoundRowsOp -> []
    MaySetMySQLLastInsertIdOp -> []
    MayAllocateMySQLLastInsertIdOp target -> [nameRefName target]
    CursorHistoryOp -> []
    ReadPossibleCursorSequenceEffectsOp -> []
    ReadCatalogOp -> []
    RecordSqliteStorageMutationOp -> []
    RecordSqliteVacuumOp _ -> []
    RecordRoutineDDLOp -> []
    ReadPgRoutineBindingOp -> []
    ReadRoutineNamesOp -> []
    ReadSqliteHeaderOp _ _ -> []
    WriteSqliteHeaderOp _ _ -> []
    ObserveSqliteTempStoreChangeOp -> []
    ReadSqliteTempStoreOp -> []
    ReadFieldOp _ -> []
    ReadTypeOp _ -> []
    CheckCatalogWriteOp _ -> []
    WriteDataOp dw -> [nameRefName (dataWriteTarget dw)]
    PurgeMariaDBHistoryOp target _ -> [nameRefName target]
    EvaluateColumnDefaults _ _ -> []
    WriteSequenceOp sw -> [nameRefName (sequenceWriteTarget sw)]
    MayAdvancePgSequenceOp target -> [nameRefName target]
    AdvanceMariaSequenceOp target -> [nameRefName target]
    ReadMariaSequencePreviousOp target -> [nameRefName target]
    AlterTableOp at -> [nameRefName (alterTableTarget at)]
    AlterTypeOp at -> [alterTypeTarget at]
    AlterDomainOp ad -> [alterDomainTarget ad]
    AlterStatisticsOp as -> [alterStatsTarget as]
    AttachPartitionOp link -> [nameRefName (linkChild link)]
    DetachPartitionOp link -> [nameRefName (linkChild link)]
    AttachInheritOp link -> [nameRefName (linkChild link)]
    DetachInheritOp link -> [nameRefName (linkChild link)]
    DropCatalogOp dropOp -> concatMap dropObjectNames (dropObjects dropOp)
    RenameOp _ renameOp -> renameOpNames renameOp
    RefreshCatalogOp rf -> [nameRefName (refreshTarget rf)]

destructiveTargets :: CatalogOp -> [(DestructiveKind, [Name], [BreakingAlter])]
destructiveTargets = \case
    DropCatalogOp dropOp ->
        [(DestructiveDrop, concatMap dropObjectNames (dropObjects dropOp), [])]
    RenameOp _ renameOp ->
        [(DestructiveRename, renameSourceNames renameOp, [])]
    WriteDataOp dw
        | TruncateWrite _ _ <- dataWriteKind dw ->
            [(DestructiveTruncate, [nameRefName (dataWriteTarget dw)], [])]
    AlterTableOp at
        | actions@(_ : _) <- mapMaybe breakingAlterChange (alterTableChanges at) ->
            [(DestructiveAlter, [nameRefName (alterTableTarget at)], actions)]
    _ -> []

breakingActionText :: BreakingAlter -> Text
breakingActionText = \case
    DropColumnRisk column -> "DROP COLUMN " <> identText column
    DropConstraintRisk constraint -> "DROP CONSTRAINT " <> identText constraint
    DropIndexRisk index -> "DROP INDEX " <> identText index
    ChangeColumnTypeRisk column -> "ALTER COLUMN " <> identText column <> " TYPE"
    SetColumnNotNullRisk column -> "ALTER COLUMN " <> identText column <> " SET NOT NULL"
    ReplaceColumnRisk column -> "replace definition of column " <> identText column
    UnknownColumnAlterRisk column -> "unmodeled alteration of column " <> identText column

dropObjectNames :: DropObject -> [Name]
dropObjectNames = \case
    DropRelation nr _ -> [nameRefName nr]
    DropIndex ref -> indexRefNames ref
    DropTrigger ref -> triggerRefNames ref
    DropSequence nr -> [nameRefName nr]
    DropType n -> [n]
    DropDomain n -> [n]
    DropStatistics n -> [n]
    DropSchema n -> [n]

indexRefNames :: IndexRef -> [Name]
indexRefNames = \case
    NamedIndex n -> [n]
    TableIndex nr ident -> [appendIdent (nameRefName nr) ident]

triggerRefNames :: TriggerRef -> [Name]
triggerRefNames = \case
    NamedTrigger n -> [n]
    TableTrigger nr ident -> [appendIdent (nameRefName nr) ident]

renameOpNames :: RenameOp -> [Name]
renameOpNames = \case
    RenameRelation src dst _ -> [nameRefName src, dst]
    RenamePermanentRelation src dst _ -> [nameRefName src, dst]
    RenameColumnOp src _ _ _ -> [nameRefName src]

renameSourceNames :: RenameOp -> [Name]
renameSourceNames = \case
    RenameRelation src _ _ -> [nameRefName src]
    RenamePermanentRelation src _ _ -> [nameRefName src]
    RenameColumnOp src _ _ _ -> [nameRefName src]

appendIdent :: Name -> Ident -> Name
appendIdent (Name parts) ident = Name (parts ++ [ident])

-- | A statement carrying one or more conservative global barriers.
data GlobalBarrierHit = GlobalBarrierHit
    { gbhStatementId :: !Int
    , gbhLine :: !Int
    , gbhReasons :: ![BarrierReason]
    }
    deriving (Eq, Show)

-- | Terminal session outcome category relevant to stall diagnostics.
data StallStatus
    = StallCompleted
    | StallTimeout
    | StallExecutionBudget
    deriving (Eq, Show)

-- | Inputs deciding whether to emit actionable barrier and stall notes.
data StallDiagnosticsInput = StallDiagnosticsInput
    { sdiStatus :: !StallStatus
    , sdiReducedBytes :: !Int
    , sdiReducedStatements :: !Int
    , sdiReductionRatio :: !Double
    , sdiDialect :: !Text
    , sdiIntraStatement :: !Bool
    , sdiSupportsSyntaxScope :: !Bool
    , sdiUnrestricted :: !Bool
    , sdiJobs :: !Int
    , sdiGlobalBarriers :: ![GlobalBarrierHit]
    }
    deriving (Eq, Show)

-- | Rendered single-line barrier summary and next-step hint for @stderr@.
data StallDiagnostics = StallDiagnostics
    { sdBarrierNote :: !(Maybe Text)
    , sdHintNote :: !(Maybe Text)
    }
    deriving (Eq, Show)

{- | Extract 1-based statement IDs, 1-based line numbers, and deduplicated
'BarrierReason' values for statements introducing at least one 'GlobalScope'
barrier under static dependency analysis.
-}
collectGlobalBarriers :: ByteString -> SessionInit -> [StatementUnit] -> [GlobalBarrierHit]
collectGlobalBarriers sql initialSession units =
    mapMaybe hitForUnit units
    where
        sourceIdx = indexSource sql
        (_, barriers) = analyzeStatementsWithBarriers initialSession units
        hitForUnit unit =
            let stmt = unitStatement unit
                sid = stmtId stmt
                Span start _ = stmtSpan stmt
                scoped = Map.findWithDefault [] sid barriers
                reasons = dedupOrd [barrierReason b | b <- scoped, barrierScope b == GlobalScope]
             in if null reasons
                    then Nothing
                    else
                        Just
                            GlobalBarrierHit
                                { gbhStatementId = unStatementId sid
                                , gbhLine = lineNumber sourceIdx start
                                , gbhReasons = reasons
                                }

dedupOrd :: (Ord a) => [a] -> [a]
dedupOrd = go Set.empty
    where
        go _ [] = []
        go seen (x : xs)
            | Set.member x seen = go seen xs
            | otherwise = x : go (Set.insert x seen) xs

-- | Build concise, actionable barrier and next-step diagnostic notes for @stderr@.
buildStallDiagnostics :: StallDiagnosticsInput -> StallDiagnostics
buildStallDiagnostics StallDiagnosticsInput {..} =
    StallDiagnostics
        { sdBarrierNote = barrierNote
        , sdHintNote = if null suggestions then Nothing else Just (T.intercalate "; " suggestions)
        }
    where
        isBudgetStop = sdiStatus /= StallCompleted
        isLowShrink = sdiReductionRatio < 25.0
        hasGlobalBarriers = not (null sdiGlobalBarriers)
        reportBarriers = hasGlobalBarriers && (isLowShrink || isBudgetStop || sdiReducedStatements >= 3)
        allSyntaxErrors =
            sdiReducedStatements > 0
                && length sdiGlobalBarriers == sdiReducedStatements
                && all ((SyntaxErrorBarrier `elem`) . gbhReasons) sdiGlobalBarriers

        barrierNote
            | not reportBarriers = Nothing
            | otherwise =
                let shown = take 3 sdiGlobalBarriers
                    extra = length sdiGlobalBarriers - length shown
                    suffix = if extra > 0 then " (+" <> T.pack (show extra) <> " more)" else ""
                 in Just ("global fence at " <> T.intercalate "; " (map formatHit shown) <> suffix)

        formatHit GlobalBarrierHit {..} =
            "#"
                <> T.pack (show gbhStatementId)
                <> " (line "
                <> T.pack (show gbhLine)
                <> "): "
                <> T.intercalate ", " (map (T.pack . show) gbhReasons)

        syntaxErrorLine =
            case [gbhLine hit | hit <- sdiGlobalBarriers, SyntaxErrorBarrier `elem` gbhReasons hit] of
                ln : _ -> Just ln
                [] -> Nothing

        explainPair
            | sdiReducedStatements >= 2 && (reportBarriers || (isLowShrink && sdiReducedBytes >= 64)) =
                case sdiGlobalBarriers of
                    hit : _
                        | reportBarriers ->
                            let b = gbhStatementId hit
                             in Just (sdiReducedStatements, if b < sdiReducedStatements then b else 1)
                    _ -> Just (sdiReducedStatements, 1)
            | otherwise = Nothing

        budgetHint = case sdiStatus of
            StallTimeout ->
                "raise --budget" <> if sdiJobs == 1 then " or add --jobs N" else ""
            StallExecutionBudget -> "raise --max-oracle-executions"
            StallCompleted -> ""

        suggestions =
            [ "verify --dialect " <> sdiDialect <> " or SQL syntax at line " <> T.pack (show ln)
            | reportBarriers
            , Just ln <- [syntaxErrorLine]
            ]
                ++ [ "inspect retention with --explain-slice "
                        <> T.pack (show rootId)
                        <> ":"
                        <> T.pack (show targetId)
                   | Just (rootId, targetId) <- [explainPair]
                   ]
                ++ [ "try --scope syntax to shrink inside remaining statements"
                   | isLowShrink
                   , not sdiIntraStatement
                   , sdiSupportsSyntaxScope
                   , sdiReducedBytes >= 64
                   , not allSyntaxErrors
                   ]
                ++ [ "remove --no-unrestricted to allow ddmin fallback past conservative fences"
                   | reportBarriers
                   , sdiReducedStatements >= 2
                   , not sdiUnrestricted
                   ]
                ++ [budgetHint | isBudgetStop]

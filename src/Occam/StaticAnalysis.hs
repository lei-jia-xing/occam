-- | Pure static SQL slicing and migration/DDL risk analysis over the dependency graph.
module Occam.StaticAnalysis (
    SliceDirection (..),
    SliceLineRef (..),
    MigrationFile (..),
    ReplayLayout (rlGlobalUnits, rlOrigins),
    StatementOrigin (soIsTarget, soLocalUnit),
    buildReplayLayout,
    originLocation,
    originErrorLocation,
    ContextNote (..),
    originParseErrors,
    opTargetNames,
    renderReportName,
    dependentKindText,
    describeDependencyWitness,
    renderDependencyWitnesses,
    MultiSliceResult (..),
    FindingSeverity (..),
    DestructiveKind (..),
    FindingLocation (..),
    DependentObject (..),
    StaticFinding (..),
    LintSummary (..),
    LintReport (..),
    CoverageGap (..),
    CoverageReason (..),
    GlobalBarrierHit (..),
    StallStatus (..),
    StallDiagnosticsInput (..),
    StallDiagnostics (..),
    selectObjectStatements,
    selectLineStatements,
    selectLintTargets,
    sameFileKey,
    displayFileLabel,
    displayText,
    statementPreview,
    staticSliceSQL,
    staticSliceMultiSQL,
    explainStaticSliceMultiSQL,
    analyzeStaticRisks,
    analyzeStaticRisksDetailed,
    analyzeStaticRisksMulti,
    renderLintText,
    renderLintSarif,
    collectGlobalBarriers,
    buildStallDiagnostics,
) where

import Data.Aeson (ToJSON (..), Value, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (
    GeneralCategory (Format, LineSeparator, ParagraphSeparator),
    generalCategory,
    isAlpha,
    isAscii,
    isAsciiLower,
    isAsciiUpper,
    isControl,
    isDigit,
 )
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet
import Data.List (isSuffixOf, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Numeric (showHex)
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
    NameRef (..),
    PartitionLink (linkChild, linkParent),
    ReadMode (..),
    RefreshOp (refreshTarget),
    RenameOp (..),
    SchemaDef (schemaName),
    SequenceDef (sequenceName),
    SequenceWrite (sequenceWriteTarget),
    StatisticsDef (statsName, statsTable),
    TableDef (tableIfNotExists, tableName),
    TriggerRef (..),
    TypeDef (typeName),
    ViewDef (viewName),
    WriteKind (..),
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
        UnknownDMLBarrier,
        UnknownStatementBarrier
    ),
    BarrierScope (GlobalScope),
    CatalogOp (..),
    ScopedBarrier (barrierDetail, barrierReason, barrierScope),
    SemanticFacts (factBarriers, factOps),
    SessionInit,
    TriggerDef (triggerRef, triggerTable),
    possibleSqliteRollbackBarrier,
 )
import Occam.Core.Types (Span (..), Statement (..), StatementId (..))
import Occam.Dependency (
    BreakingAlter (..),
    DependencyGraph (..),
    DependencyWitness (..),
    DependentKind (..),
    DroppedObjectRef (..),
    InvalidConcurrentRefresh (..),
    InvalidConcurrentRefreshReason (..),
    LintDetails (..),
    LiveDependent (..),
    RemovalInfo (..),
    RemovalKind (..),
    TxForbiddenHit (..),
    analyzeStatementsForLintDetailed,
    analyzeStatementsWithBarriers,
    breakingAlterChange,
    buildRelaxedGraphWithTargets,
    captureRelaxedWitnesses,
    emptyLintDetails,
 )
import Occam.Dependency.Define (sqliteTableDeclarationProblem)
import Occam.Facts (StatementUnit (..))
import Occam.Frontend.Context (
    IdentifierClass (IdentRelation),
    identifierRulesFor,
    nameFromASTWith,
 )
import Occam.Frontend.Diagnostic (ParseError (..))
import Occam.Frontend.Parser (parseQualifiedName)
import Occam.Frontend.Pipeline (sessionInit)
import Occam.Frontend.Span (ByteSpan (..), locValue, partitionPoint)
import Occam.Frontend.Splitter (SplitUnit (..), splitSQL)
import Occam.Parser.Dialect (
    DialectProfile (dialectLexical),
    LexicalProfile (lexBacktickQuotes),
    dialectProfile,
 )
import Occam.Parser.Types (SQLDialect, defaultParseOptions, defaultServerConfig, dialectName)
import Occam.Proposals (buildRelaxedGraph, relaxableGlobalBarrier)
import Occam.Reducer.Statement (cutRemovedStatementInts)
import Occam.Slicer (
    backwardSliceManyFast,
    forwardSliceIndexed,
    forwardSliceMany,
    shortestDependencyPath,
    successorIndex,
 )
import Occam.Version (version)
import System.FilePath (equalFilePath, isPathSeparator, normalise, takeFileName)

-- | Direction of traversal when slicing the static dependency graph.
data SliceDirection
    = SliceBackward
    | SliceForward
    deriving (Eq, Show)

-- | Line selector for @--slice --line@: either a line number or @FILE:LINE@.
data SliceLineRef
    = SliceLineOnly !Int
    | SliceFileLine !FilePath !Int
    deriving (Eq, Show)

-- | One parsed SQL file participating in an ordered multi-file migration replay.
data MigrationFile = MigrationFile
    { mfPath :: !Text
    , mfBytes :: !ByteString
    , mfUnits :: ![StatementUnit]
    , mfIsTarget :: !Bool
    }
    deriving (Eq, Show)

-- | Output of static slicing across one or more ordered SQL migration files.
data MultiSliceResult = MultiSliceResult
    { msrKeptByFile :: ![(Text, [Statement], ByteString)]
    , msrCombinedSQL :: !ByteString
    , msrRelaxedGlobalBarriers :: !Int
    , msrSqliteRollbackNotes :: ![Text]
    }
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
    | DestructiveDetachPartition
    | DestructiveDetachInherit
    | DestructivePurgeHistory
    deriving (Eq, Show)

instance ToJSON DestructiveKind where
    toJSON = \case
        DestructiveDrop -> toJSON ("drop" :: Text)
        DestructiveTruncate -> toJSON ("truncate" :: Text)
        DestructiveRename -> toJSON ("rename" :: Text)
        DestructiveAlter -> toJSON ("alter" :: Text)
        DestructiveDetachPartition -> toJSON ("detach_partition" :: Text)
        DestructiveDetachInherit -> toJSON ("detach_inherit" :: Text)
        DestructivePurgeHistory -> toJSON ("purge_history" :: Text)

-- | Source location of a finding in 1-based line/column and UTF-8 byte offsets.
data FindingLocation = FindingLocation
    { locFile :: !(Maybe Text)
    , locStatement :: !Int
    , locStartByte :: !Int
    , locEndByte :: !Int
    , locStartLine :: !Int
    , locStartCol :: !Int
    }
    deriving (Eq, Show)

instance ToJSON FindingLocation where
    toJSON FindingLocation {..} =
        object
            ( ["file" .= path | Just path <- [locFile]]
                ++ [ "statement" .= locStatement
                   , "start_byte" .= locStartByte
                   , "end_byte" .= locEndByte
                   , "line" .= locStartLine
                   , "column" .= locStartCol
                   ]
            )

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
    DepTable -> "table"
    DepView -> "view"
    DepMaterializedView -> "materialized_view"
    DepForeignKey -> "foreign_key"
    DepIndex -> "index"
    DepTrigger -> "trigger"
    DepPartition -> "partition"
    DepInheritance -> "inherited_table"
    DepSequence -> "sequence"
    DepType -> "type"
    DepDomain -> "domain"
    DepMacro -> "macro"

-- | Single diagnostic produced by static migration/SQL analysis.
data StaticFinding = StaticFinding
    { findingSeverity :: !FindingSeverity
    , findingCode :: !Text
    , findingMessage :: !Text
    , findingLocation :: !FindingLocation
    , findingTargets :: ![Text]
    , findingDependents :: ![DependentObject]
    , findingRelatedLocations :: ![FindingLocation]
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
            , "related_locations" .= findingRelatedLocations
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

-- | An explanation of an existing coverage gap, not a new lint finding.
data CoverageReason = CoverageReason
    { coverageCode :: !Text
    , coverageMessage :: !Text
    }
    deriving (Eq, Ord, Show)

instance ToJSON CoverageReason where
    toJSON CoverageReason {..} =
        object ["code" .= coverageCode, "message" .= coverageMessage]

data CoverageGap = CoverageGap
    { coverageLocation :: !FindingLocation
    , coverageReasons :: ![CoverageReason]
    }
    deriving (Eq, Show)

instance ToJSON CoverageGap where
    toJSON CoverageGap {..} =
        object ["location" .= coverageLocation, "reasons" .= coverageReasons]

data ContextNote = ContextNote !FindingLocation !Text
    deriving (Eq, Show)

instance ToJSON ContextNote where
    toJSON (ContextNote location message) =
        object ["location" .= location, "message" .= message]

originParseErrors :: [StatementOrigin] -> [ContextNote]
originParseErrors origins =
    [ ContextNote (originErrorLocation origin err) (parseErrorMessage err)
    | origin <- origins
    , Just err <- [unitParseError (soLocalUnit origin)]
    ]

-- | Complete static risk report for one or more SQL scripts.
data LintReport = LintReport
    { lintDialect :: !SQLDialect
    , lintStatements :: !Int
    -- ^ Statements selected for reporting.
    , lintReplayedStatements :: !Int
    -- ^ All statements in the ordered inputs, including context outside @--only@.
    , lintContextParseErrors :: ![ContextNote]
    , lintContextCoverageGaps :: ![CoverageGap]
    , lintSummary :: !LintSummary
    , lintFindings :: ![StaticFinding]
    , lintUnmodeledStatements :: ![Int]
    , lintUnmodeledLocations :: ![FindingLocation]
    , lintUnmodeledDetails :: ![CoverageGap]
    }
    deriving (Eq, Show)

instance ToJSON LintReport where
    toJSON LintReport {..} =
        object
            ( [ "dialect" .= dialectName lintDialect
              , "statements" .= lintStatements
              , "replayed_statements" .= lintReplayedStatements
              , "summary" .= lintSummary
              , "findings" .= lintFindings
              ]
                ++ lintCoverageProperties
                    lintContextParseErrors
                    lintContextCoverageGaps
                    lintUnmodeledStatements
                    lintUnmodeledLocations
                    lintUnmodeledDetails
            )

lintCoverageProperties ::
    [ContextNote] -> [CoverageGap] -> [Int] -> [FindingLocation] -> [CoverageGap] -> [Pair]
lintCoverageProperties contextErrors contextGaps statements locations gaps =
    ["unmodeled_statements" .= statements]
        ++ ["context_parse_errors" .= contextErrors | not (null contextErrors)]
        ++ ["context_unmodeled_details" .= contextGaps | not (null contextGaps)]
        ++ ["unmodeled_locations" .= locations | not (null locations)]
        ++ ["unmodeled_details" .= gaps | not (null gaps)]

{- | Resolve user-supplied object names against statements that define, alter, target, or drop them.
Accepts the dialect's SQL identifiers and returns all unresolved names on 'Left'.
-}
selectObjectStatements :: SQLDialect -> [Text] -> DependencyGraph -> Either [Text] IntSet
selectObjectStatements dialect queries graph =
    selectTargets dialect queries graph resolved
    where
        (_, resolved) = buildRelaxedGraphWithTargets (sessionInit (defaultParseOptions dialect)) graph

selectTargets ::
    SQLDialect -> [Text] -> DependencyGraph -> Map StatementId (Set.Set Name) -> Either [Text] IntSet
selectTargets dialect queries graph resolved =
    case unresolved of
        (_ : _) -> Left unresolved
        [] -> Right (IntSet.fromList matched)
    where
        stmtTargets =
            [ (sid, concatMap opTargetNames (factOps facts))
            | (sid, facts) <- Map.toAscList (graphFacts graph)
            ]
        resolveOne raw = case parseObjectName dialect raw of
            Nothing -> Left raw
            Just target ->
                let hits =
                        [ unStatementId sid
                        | (sid, names) <- stmtTargets
                        , any (matchObjectName target) names
                            || (qualified target && any (matchObjectName target) (Map.findWithDefault Set.empty sid resolved))
                        ]
                 in if null hits then Left raw else Right hits
        qualified (Name (_ : _ : _)) = True
        qualified _ = False
        (unresolved, matchedGroups) = foldr collect ([], []) queries
        collect q (errs, hits) = case resolveOne q of
            Left err -> (err : errs, hits)
            Right found -> (errs, found : hits)
        matched = concat matchedGroups

-- Use the same normalization for report spellings and object selectors.
parseObjectName :: SQLDialect -> Text -> Maybe Name
parseObjectName dialect =
    either (const Nothing) (nameFromASTWith rules IdentRelation . locValue)
        . parseQualifiedName (dialectProfile dialect)
        . TE.encodeUtf8
    where
        rules = identifierRulesFor dialect defaultServerConfig

{- | Preserve canonical identifier boundaries and case in public reports.
Keep an ordinary component bare only if the existing selector reads it back unchanged.
-}
renderReportName :: SQLDialect -> Name -> Text
renderReportName dialect (Name parts) = T.intercalate "." (map renderPart parts)
    where
        quote = if lexBacktickQuotes (dialectLexical (dialectProfile dialect)) then "`" else "\""
        renderPart ident
            | parseObjectName dialect raw == Just (Name [ident]) = raw
            | otherwise = quote <> T.replace quote (quote <> quote) raw <> quote
            where
                raw = identText ident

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

data StatementOrigin = StatementOrigin
    { soFileIndex :: !Int
    , soFilePath :: !Text
    , soLocalStatementId :: !Int
    , soIsTarget :: !Bool
    , soSourceIndex :: !SourceIndex
    , soLocalUnit :: !StatementUnit
    }

data ReplayLayout = ReplayLayout
    { rlGlobalUnits :: ![StatementUnit]
    , rlOrigins :: !(IntMap.IntMap StatementOrigin)
    , rlFileEntries :: ![(Int, MigrationFile, [(Int, Statement)])]
    }

buildReplayLayout :: [MigrationFile] -> ReplayLayout
buildReplayLayout files =
    let (_, revUnits, origins, revEntries) = foldl' addFile (1 :: Int, [], IntMap.empty, []) (zip [0 :: Int ..] files)
     in ReplayLayout
            { rlGlobalUnits = reverse revUnits
            , rlOrigins = origins
            , rlFileEntries = reverse revEntries
            }
    where
        addFile (!nextGid, !unitsAcc, !originAcc, !entriesAcc) (fileIdx, mf) =
            let srcIdx = indexSource (mfBytes mf)
                (nextGid', unitsAcc', originAcc', revPairs) =
                    foldl' (addUnit fileIdx mf srcIdx) (nextGid, unitsAcc, originAcc, []) (mfUnits mf)
             in (nextGid', unitsAcc', originAcc', (fileIdx, mf, reverse revPairs) : entriesAcc)

        addUnit fileIdx mf srcIdx (!gid, !unitsAcc, !originAcc, !pairsAcc) unit =
            let localStmt = unitStatement unit
                localSid = unStatementId (stmtId localStmt)
                globalUnit = unit {unitStatement = localStmt {stmtId = StatementId gid}}
                origin =
                    StatementOrigin
                        { soFileIndex = fileIdx
                        , soFilePath = mfPath mf
                        , soLocalStatementId = localSid
                        , soIsTarget = mfIsTarget mf
                        , soSourceIndex = srcIdx
                        , soLocalUnit = unit
                        }
             in ( gid + 1
                , globalUnit : unitsAcc
                , IntMap.insert gid origin originAcc
                , (gid, localStmt) : pairsAcc
                )

-- | The original migration-file location, independent of the replay ID.
originLocation :: StatementOrigin -> FindingLocation
originLocation origin =
    makeLocationWithFile
        (Just (soFilePath origin))
        (soSourceIndex origin)
        (soLocalStatementId origin)
        (stmtSpan (unitStatement (soLocalUnit origin)))

-- | Diagnostic coordinates in the original file, not the replay buffer.
originErrorLocation :: StatementOrigin -> ParseError -> FindingLocation
originErrorLocation origin err =
    let ByteSpan start end = parseErrorSpan err
     in makeLocationWithFile
            (Just (soFilePath origin))
            (soSourceIndex origin)
            (soLocalStatementId origin)
            (Span start end)

{- | Slice across an ordered sequence of SQL migration files while preserving
each file's exact original bytes and emitting dialect-valid @-- source:@
headers whenever multiple files participate.
-}
staticSliceMultiSQL ::
    SQLDialect ->
    SessionInit ->
    [MigrationFile] ->
    SliceDirection ->
    [SliceLineRef] ->
    [Text] ->
    Either Text MultiSliceResult
staticSliceMultiSQL dialect initialSession files direction lineRefs objects = do
    SlicePlan
        { spLayout = ReplayLayout {rlFileEntries = fileEntries}
        , spKept = keptGlobal
        , spBarriers = barriers
        } <-
        planStaticSlice dialect initialSession files direction lineRefs objects
    let
        (keptByFile, combinedSQL) = case fileEntries of
            [(_, mf, pairs)] ->
                let keptEntries = maybe [] pure (sliceEntry keptGlobal (0 :: Int, mf, pairs))
                    sliced = case keptEntries of
                        [(_, _, chunk)] -> chunk
                        _ -> BS.empty
                 in (keptEntries, sliced)
            _ ->
                let entries = mapMaybe (sliceEntry keptGlobal) fileEntries
                    nonEmptyEntries = [entry | entry@(_, _, chunk) <- entries, not (BS.null chunk)]
                 in (entries, BS.concat (renderEntries nonEmptyEntries))
        globalBarrierCount =
            length
                [ ()
                | bs <- Map.elems barriers
                , any relaxableGlobalBarrier bs
                ]
        sqliteRollbackNotes =
            if direction == SliceBackward
                then
                    dedupOrd
                        [ detail
                        | (sid, actions) <- Map.toList barriers
                        , IntSet.member (unStatementId sid) keptGlobal
                        , possibleSqliteRollbackBarrier `elem` actions
                        , Just detail <- [barrierDetail possibleSqliteRollbackBarrier]
                        ]
                else []
    Right
        MultiSliceResult
            { msrKeptByFile = keptByFile
            , msrCombinedSQL = combinedSQL
            , msrRelaxedGlobalBarriers = globalBarrierCount
            , msrSqliteRollbackNotes = sqliteRollbackNotes
            }
    where
        sliceEntry keptGlobal (_, mf, pairs) =
            let keptPairs = filter (\(gid, _) -> IntSet.member gid keptGlobal) pairs
             in if null keptPairs
                    then Nothing
                    else
                        let localStmts = map snd pairs
                            keptLocalIds = IntSet.fromList [unStatementId (stmtId st) | (_, st) <- keptPairs]
                            chunk = cutRemovedStatementInts (mfBytes mf) localStmts keptLocalIds
                         in Just (mfPath mf, map snd keptPairs, chunk)

        renderEntries [] = []
        renderEntries ((path, _, chunk) : more) =
            let header = "-- source: " <> TE.encodeUtf8 (sanitizeHeaderLabel (displayFileLabel path)) <> "\n"
                rest = case more of
                    [] -> []
                    _ -> fileBoundary chunk : "\n" : renderEntries more
             in header : ensureTrailingNewline chunk : rest

        -- A file ending in a line comment needs a newline before its missing
        -- terminator. DELIMITER is client-local and starts afresh in each file.
        fileBoundary chunk = case splitSQL (dialectProfile dialect) chunk of
            Left _ -> BS.empty
            Right units ->
                let (delimiter, open) = foldl' advance (";", False) units
                    advance (active, _) unit = case splitUnitDelimiterDirective unit of
                        Just directive -> (locValue directive, False)
                        Nothing -> (active, isNothing (splitUnitDelimiterSpan unit))
                 in (if open then delimiter <> "\n" else "")
                        <> (if delimiter == ";" then "" else "DELIMITER ;\n")

        ensureTrailingNewline bs = case BS.unsnoc bs of
            Nothing -> bs
            Just (_, 0x0A) -> bs
            Just _ -> BS.snoc bs 0x0A

-- | The exact graph and root set used by static slicing, including relaxed fences.
data SlicePlan = SlicePlan
    { spLayout :: !ReplayLayout
    , spGraph :: !DependencyGraph
    , spRoots :: !IntSet
    , spKept :: !IntSet
    , spBarriers :: !(Map StatementId [ScopedBarrier])
    }

planStaticSlice ::
    SQLDialect ->
    SessionInit ->
    [MigrationFile] ->
    SliceDirection ->
    [SliceLineRef] ->
    [Text] ->
    Either Text SlicePlan
planStaticSlice dialect initialSession files direction lineRefs objects = do
    lineRoots <- fmap IntSet.unions (traverse (resolveSliceLine "--line" layout) lineRefs)
    objectRoots <- resolveObjectRoots
    let roots = IntSet.union lineRoots objectRoots
        kept = case direction of
            SliceBackward -> backwardSliceManyFast roots relaxedGraph
            SliceForward -> forwardSliceMany roots relaxedGraph
    pure (SlicePlan layout relaxedGraph roots kept barriers)
    where
        layout@ReplayLayout {rlGlobalUnits = globalUnits} = buildReplayLayout files
        globalStmts = map unitStatement globalUnits
        (graph, barriers) = analyzeStatementsWithBarriers initialSession globalUnits
        (relaxedGraph, resolved)
            | null objects = (buildRelaxedGraph initialSession globalStmts graph, Map.empty)
            | otherwise = buildRelaxedGraphWithTargets initialSession graph

        resolveObjectRoots
            | null objects = Right IntSet.empty
            | otherwise = case selectTargets dialect objects relaxedGraph resolved of
                Right found -> Right found
                Left missing ->
                    Left
                        ( "no statement defines, alters, targets, or drops object(s): "
                            <> T.intercalate ", " missing
                        )

resolveSliceLine :: Text -> ReplayLayout -> SliceLineRef -> Either Text IntSet
resolveSliceLine flag ReplayLayout {rlFileEntries = fileEntries} = resolveSliceLineInternal
    where
        resolveSliceLineInternal (SliceLineOnly lineNo) = case fileEntries of
            [(_, mf, pairs)] -> selectLinesInFile mf pairs lineNo
            [] -> Left "no input SQL file supplied"
            _ -> Left (flag <> " requires FILE:LINE when slicing multiple files")
        resolveSliceLineInternal (SliceFileLine query lineNo) = do
            (_, mf, pairs) <- matchIndexedFile flag (T.pack query) fileEntries
            selectLinesInFile mf pairs lineNo

        selectLinesInFile mf pairs lineNo =
            case selectLineStatements (mfBytes mf) [lineNo] (map snd pairs) of
                Left missing ->
                    let scopeLabel =
                            case fileEntries of
                                [_] -> ""
                                _ -> " in " <> displayFileLabel (mfPath mf)
                     in Left
                            ( "no statement covers line(s)"
                                <> scopeLabel
                                <> ": "
                                <> T.intercalate ", " (map (T.pack . show) missing)
                            )
                Right localMatched ->
                    let localToGlobal =
                            IntMap.fromList [(unStatementId (stmtId st), gid) | (gid, st) <- pairs]
                     in Right
                            ( IntSet.fromList
                                [ gid
                                | localSid <- IntSet.toList localMatched
                                , Just gid <- [IntMap.lookup localSid localToGlobal]
                                ]
                            )

{- | Explain actual static slice membership. The witness follows only real edges
of the selected relaxed graph, not the independently available conservative graph.
-}
explainStaticSliceMultiSQL ::
    SQLDialect ->
    SessionInit ->
    [MigrationFile] ->
    SliceDirection ->
    [SliceLineRef] ->
    [Text] ->
    SliceLineRef ->
    Either Text Text
explainStaticSliceMultiSQL dialect initialSession files direction lineRefs objects target = do
    SlicePlan {spLayout = layout, spGraph = graph, spRoots = roots, spKept = kept} <-
        planStaticSlice dialect initialSession files direction lineRefs objects
    targets <- resolveSliceLine "--explain-at" layout target
    let edges = case direction of
            SliceBackward -> graphFastEdges graph
            SliceForward -> successorIndex (graphFastEdges graph)
        label gid = case IntMap.lookup gid (rlOrigins layout) of
            Just origin ->
                let loc = originLocation origin
                 in maybe "" ((<> ":") . displayFileLabel) (locFile loc)
                        <> T.pack (show (locStartLine loc))
                        <> ":"
                        <> T.pack (show (locStartCol loc))
            Nothing -> "#" <> T.pack (show gid)
        paths =
            [ (gid, path)
            | gid <- IntSet.toAscList targets
            , IntSet.member gid kept
            , IntSet.notMember gid roots
            , Just path <- [shortestDependencyPath edges roots gid]
            ]
        links path = case direction of
            SliceBackward -> zip path (drop 1 path)
            SliceForward -> zip (drop 1 path) path
        requests =
            Map.fromListWith
                Set.union
                [ (StatementId from, Set.singleton (StatementId to))
                | (_, path) <- paths
                , (from, to) <- links path
                ]
        pathByTarget = IntMap.fromList paths
        arrow = case direction of
            SliceBackward -> "  -> "
            SliceForward -> "  <- "
        preview gid =
            maybe
                ""
                (("  " <>) . statementPreview . unitStatement . soLocalUnit)
                (IntMap.lookup gid (rlOrigins layout))
        captured = captureRelaxedWitnesses initialSession graph requests
        explain gid
            | IntSet.notMember gid kept = [label gid <> ": not retained in this slice" <> preview gid]
            | IntSet.member gid roots = [label gid <> ": selected root" <> preview gid]
            | otherwise = case IntMap.lookup gid pathByTarget of
                Nothing -> [label gid <> ": retained (path unavailable)" <> preview gid]
                Just path ->
                    [label gid <> ": retained in this slice"]
                        ++ zipWith (\prefix node -> prefix <> label node <> preview node) ("  " : repeat arrow) path
                        ++ case captured of
                            Left _ -> []
                            Right witnesses -> map (explainEdge witnesses) (links path)
        explainEdge witnesses (from, to) =
            "    "
                <> label from
                <> " -> "
                <> label to
                <> ": "
                <> renderDependencyWitnesses
                    (fromMaybe [] (Map.lookup (StatementId from) witnesses >>= Map.lookup (StatementId to)))
    pure $
        T.unlines $
            [ "Actual static slice (dependency arrows point to prerequisites; relaxed global barriers)."
            , "Observed edge contributions are partial, not proof of runtime necessity. No oracle was run."
            ]
                ++ either pure (const []) captured
                ++ concatMap explain (IntSet.toAscList targets)

{- | Scope @--lint@ reporting to the matching subset of files while keeping all
ordered migration files in the catalog replay. When @queries@ is empty, every
file is reported.
-}
selectLintTargets :: [Text] -> [MigrationFile] -> Either Text [MigrationFile]
selectLintTargets [] files = Right [mf {mfIsTarget = True} | mf <- files]
selectLintTargets queries files = do
    let indexed = [(idx, mf, ()) | (idx, mf) <- zip [0 :: Int ..] files]
    matchedIndices <-
        IntSet.fromList <$> traverse (fmap fst3 . flip (matchIndexedFile "--only") indexed) queries
    Right [mf {mfIsTarget = IntSet.member idx matchedIndices} | (idx, mf) <- zip [0 :: Int ..] files]
    where
        fst3 (a, _, _) = a

matchIndexedFile :: Text -> Text -> [(Int, MigrationFile, a)] -> Either Text (Int, MigrationFile, a)
matchIndexedFile flagName query entries =
    case exactMatches of
        [hit] -> Right hit
        _ : _ : _ -> Left (flagName <> " file is ambiguous across inputs: " <> query)
        []
            | pathQualified -> Left (flagName <> " file not found in inputs: " <> query)
            | otherwise -> case basenameMatches of
                [hit] -> Right hit
                [] -> Left (flagName <> " file not found in inputs: " <> query)
                _ : _ : _ ->
                    Left (flagName <> " file is ambiguous across inputs: " <> query <> " (use full path)")
    where
        -- Preserve the caller's explicit path qualification before normalization.
        rawQuery = T.unpack query
        baseQuery = takeFileName rawQuery
        pathQualified = rawQuery /= baseQuery
        exactMatches = filter (\(_, mf, _) -> sameFileKey query (mfPath mf)) entries
        basenameMatches = filter (\(_, mf, _) -> basenameMatchesQuery (mfPath mf)) entries
        basenameMatchesQuery path
            | path == "-" = query == "stdin"
            | query == "-" = False
            | otherwise = equalFilePath (takeFileName (normalise (T.unpack path))) baseQuery

-- stdin is a distinct input, not a filesystem path.
sameFileKey :: Text -> Text -> Bool
sameFileKey query path
    | query == "-" || path == "-" = query == path
    | otherwise = equalFilePath (T.unpack query) (T.unpack path)

sanitizeHeaderLabel :: Text -> Text
sanitizeHeaderLabel = T.map (\c -> if c == '\n' || c == '\r' then ' ' else c)

displayFileLabel :: Text -> Text
displayFileLabel path
    | path == "-" || T.null path = "<stdin>"
    | otherwise = path

-- | Replace terminal controls and format characters in displayed text.
displayText :: Text -> Text
displayText = T.map (\c -> if isControl c || generalCategory c == Format then '�' else c)

-- | Compact SQL preview shared by dependency graphs and explanations.
statementPreview :: Statement -> Text
statementPreview stmt =
    let preview = T.unwords (T.words (TE.decodeUtf8With lenientDecode (stmtRaw stmt)))
        (prefix, suffix) = T.splitAt 96 preview
     in displayText (prefix <> if T.null suffix then "" else "…")

{- | Compute actionable static migration and DDL risks for a single SQL script:
syntax errors, MySQL/MariaDB implicit DDL commits inside active transactions,
and destructive DDL annotated with live catalog dependents (views, FKs,
indexes, triggers) and downstream statements.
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
    analyzeStaticRisksDetailed
        dialect
        initialSession
        sql
        units
        graph
        emptyLintDetails
            { lintImplicitCommits = implicitCommits
            , lintLiveDependents = liveDependents
            }

{- | Compute actionable static migration and DDL risks for a single SQL script
using the complete 'LintDetails' produced by 'analyzeStatementsForLintDetailed'.
-}
analyzeStaticRisksDetailed ::
    SQLDialect ->
    SessionInit ->
    ByteString ->
    [StatementUnit] ->
    DependencyGraph ->
    LintDetails ->
    LintReport
analyzeStaticRisksDetailed dialect initialSession sql units graph lintDetails =
    LintReport
        { lintDialect = dialect
        , lintStatements = length units
        , lintContextParseErrors = []
        , lintContextCoverageGaps = []
        , lintReplayedStatements = length units
        , lintSummary = summarizeFindings findings
        , lintFindings = findings
        , lintUnmodeledStatements = map (locStatement . coverageLocation) gaps
        , lintUnmodeledLocations = []
        , lintUnmodeledDetails = gaps
        }
    where
        stmtList = map unitStatement units
        source = indexSource sql
        gaps =
            [ gap
            | (sid, stmt) <- Map.toAscList (Map.fromList [(stmtId stmt, stmt) | stmt <- stmtList])
            , Just gap <-
                [ coverageGap
                    (makeLocationWithFile Nothing source (unStatementId sid) (stmtSpan stmt))
                    sid
                    graph
                    lintDetails
                ]
            ]
        -- Use the barrier-free graph for downstream statement attribution so
        -- unrelated SET or procedural statements do not fabricate impact.
        relaxedGraph = buildRelaxedGraph initialSession stmtList graph
        successors = successorIndex (graphFastEdges relaxedGraph)
        singleOrigins =
            IntMap.fromList
                [ (sid, stmtSpan (unitStatement unit))
                | unit <- units
                , let sid = unStatementId (stmtId (unitStatement unit))
                ]
        singleRelated gids =
            [ makeLocationWithFile Nothing source gid span'
            | gid <- gids
            , Just span' <- [IntMap.lookup gid singleOrigins]
            ]
        formatSingleRef sidInt = "#" <> T.pack (show sidInt)
        formatSingleOpener openId = " opened at statement #" <> T.pack (show openId)
        findings =
            concatMap
                ( \unit ->
                    let sidInt = unStatementId (stmtId (unitStatement unit))
                     in buildUnitFindings
                            dialect
                            Nothing
                            source
                            sidInt
                            sidInt
                            formatSingleOpener
                            formatSingleRef
                            singleRelated
                            unit
                            graph
                            successors
                            lintDetails
                )
                units

{- | Replay an ordered list of historical prefix and target migration files,
building live catalog and transaction state across the entire sequence while
scoping reported findings and locations to target file(s).
-}
analyzeStaticRisksMulti ::
    SQLDialect ->
    SessionInit ->
    [MigrationFile] ->
    LintReport
analyzeStaticRisksMulti dialect initialSession files =
    LintReport
        { lintDialect = dialect
        , lintStatements = length targetOrigins
        , lintContextParseErrors = originParseErrors (map snd contextOrigins)
        , lintContextCoverageGaps = originGaps contextOrigins
        , lintReplayedStatements = IntMap.size origins
        , lintSummary = summarizeFindings findings
        , lintFindings = findings
        , lintUnmodeledStatements = map locStatement unmodeledLocs
        , lintUnmodeledLocations = unmodeledLocs
        , lintUnmodeledDetails = gaps
        }
    where
        ReplayLayout {rlGlobalUnits = globalUnits, rlOrigins = origins} = buildReplayLayout files
        globalStmts = map unitStatement globalUnits
        (graph, _, lintDetails) = analyzeStatementsForLintDetailed initialSession globalUnits
        relaxedGraph = buildRelaxedGraph initialSession globalStmts graph
        successors = successorIndex (graphFastEdges relaxedGraph)
        (targetOrigins, contextOrigins) = partition (soIsTarget . snd) (IntMap.toAscList origins)

        relatedOrigins gids =
            [ originLocation other
            | otherGid <- gids
            , Just other <- [IntMap.lookup otherGid origins]
            ]

        formatRef origin otherGid = case IntMap.lookup otherGid origins of
            Just other
                | soFileIndex other == soFileIndex origin ->
                    "#" <> T.pack (show (soLocalStatementId other))
                | otherwise ->
                    displayFileLabel (soFilePath other) <> ":#" <> T.pack (show (soLocalStatementId other))
            Nothing -> "#" <> T.pack (show otherGid)

        formatOpener origin openGid = case IntMap.lookup openGid origins of
            Just other
                | soFileIndex other == soFileIndex origin ->
                    " opened at statement " <> formatRef origin openGid
                | otherwise ->
                    " opened at " <> formatRef origin openGid
            Nothing -> " opened at statement " <> formatRef origin openGid

        findings =
            concatMap
                ( \(gid, origin) ->
                    buildUnitFindings
                        dialect
                        (Just (soFilePath origin))
                        (soSourceIndex origin)
                        (soLocalStatementId origin)
                        gid
                        (formatOpener origin)
                        (formatRef origin)
                        relatedOrigins
                        (soLocalUnit origin)
                        graph
                        successors
                        lintDetails
                )
                targetOrigins

        unmodeledLocs = map coverageLocation gaps
        gaps = originGaps targetOrigins
        originGaps selected =
            [ gap
            | (gid, origin) <- selected
            , Just gap <- [coverageGap (originLocation origin) (StatementId gid) graph lintDetails]
            ]

-- Report only the facts already treated as coverage gaps. Barrier details
-- are not displayed here: they may contain arbitrary input SQL.
coverageGap :: FindingLocation -> StatementId -> DependencyGraph -> LintDetails -> Maybe CoverageGap
coverageGap location sid graph details = do
    facts <- Map.lookup sid (graphFacts graph)
    let reasons =
            Set.toAscList $
                Set.fromList $
                    mapMaybe (coverageBarrierReason . barrierReason) (factBarriers facts)
                        ++ [ CoverageReason
                                "unverified-alter"
                                "alteration could not be verified; see the unverified-alter finding"
                           | Map.member sid (lintUnverifiedAlters details)
                           ]
    if null reasons then Nothing else Just (CoverageGap location reasons)

coverageBarrierReason :: BarrierReason -> Maybe CoverageReason
coverageBarrierReason = \case
    UnknownStatementBarrier -> reason "unknown-statement" "statement effects are not fully modeled"
    UnknownDDLBarrier -> reason "unknown-ddl" "schema effects are not fully modeled"
    UnknownDMLBarrier -> reason "unknown-dml" "data modification effects are not fully modeled"
    MariaDBAnonymousBlockBarrier -> reason "anonymous-block" "effects of an executable BEGIN NOT ATOMIC block are not modeled"
    MySQLMergeTableBarrier -> reason "merge-table" "effects of a MERGE table are not fully modeled"
    SQLiteExecutionModeBarrier -> reason "execution-mode" "execution mode effects are not fully modeled"
    SQLiteSequenceAccessBarrier -> reason "sequence-access" "effects of sqlite_sequence access are not fully modeled"
    _ -> Nothing
    where
        reason code message = Just (CoverageReason code message)

summarizeFindings :: [StaticFinding] -> LintSummary
summarizeFindings = foldl' step (LintSummary 0 0 0)
    where
        step acc finding = case findingSeverity finding of
            SeverityError -> acc {summaryErrors = summaryErrors acc + 1}
            SeverityWarning -> acc {summaryWarnings = summaryWarnings acc + 1}
            SeverityInfo -> acc {summaryInfo = summaryInfo acc + 1}

buildUnitFindings ::
    SQLDialect ->
    Maybe Text ->
    SourceIndex ->
    Int ->
    Int ->
    (Int -> Text) ->
    (Int -> Text) ->
    ([Int] -> [FindingLocation]) ->
    StatementUnit ->
    DependencyGraph ->
    IntMap.IntMap IntSet ->
    LintDetails ->
    [StaticFinding]
buildUnitFindings dialect mFile source localSid globalSid formatOpener formatRef mapRelated unit graph successors lintDetails =
    parseFindings
        ++ invalidTableDeclarations
        ++ unverifiedAlterFindings
        ++ txForbiddenFindings
        ++ ignoredForeignKeyPragmaFindings
        ++ implicitCommitFindings
        ++ invalidRefreshFindings
        ++ droppedRefFindings
        ++ destructiveFindings
    where
        stmt = unitStatement unit
        globalStmtId = StatementId globalSid
        stmtLoc = makeLocationWithFile mFile source localSid (stmtSpan stmt)
        parseFindings = case unitParseError unit of
            Nothing -> []
            Just err ->
                let ByteSpan s e = parseErrorSpan err
                 in [ StaticFinding
                        { findingSeverity = SeverityError
                        , findingCode = "parse-error"
                        , findingMessage = parseErrorMessage err
                        , findingLocation = makeLocationWithFile mFile source localSid (Span s e)
                        , findingTargets = []
                        , findingDependents = []
                        , findingRelatedLocations = []
                        }
                    ]
        invalidTableDeclarations =
            [ StaticFinding
                { findingSeverity = SeverityWarning
                , findingCode = "invalid-table-declaration"
                , findingMessage = detail
                , findingLocation = stmtLoc
                , findingTargets = [renderReportName dialect (tableName def)]
                , findingDependents = []
                , findingRelatedLocations = []
                }
            | DefineTableOp def <- ops
            , -- An existing table outside the replay can skip this declaration.
            not (tableIfNotExists def)
            , Just detail <- [sqliteTableDeclarationProblem def]
            ]
        unverifiedAlterFindings =
            [ StaticFinding
                { findingSeverity = SeverityInfo
                , findingCode = "unverified-alter"
                , findingMessage = message
                , findingLocation = stmtLoc
                , findingTargets = []
                , findingDependents = []
                , findingRelatedLocations = []
                }
            | Just message <- [Map.lookup globalStmtId (lintUnverifiedAlters lintDetails)]
            ]
        txForbiddenFindings = case Map.lookup globalStmtId (lintTxForbidden lintDetails) of
            Nothing -> []
            Just hit ->
                let opener = txForbiddenOpener hit
                    related = mapRelated (maybe [] (pure . unStatementId) opener)
                    openerText = case opener of
                        Just (StatementId openId) -> formatOpener openId
                        Nothing -> " (active transaction or autocommit disabled)"
                 in [ StaticFinding
                        { findingSeverity = SeverityWarning
                        , findingCode = "transaction-forbidden"
                        , findingMessage =
                            txForbiddenCommand hit
                                <> " cannot run inside an active transaction"
                                <> openerText
                        , findingLocation = stmtLoc
                        , findingTargets = []
                        , findingDependents = []
                        , findingRelatedLocations = related
                        }
                    ]
        ignoredForeignKeyPragmaFindings =
            [ StaticFinding
                { findingSeverity = SeverityWarning
                , findingCode = "ignored-foreign-key-pragma"
                , findingMessage =
                    "SQLite ignores PRAGMA foreign_keys assignments in transactions; replay shows an active transaction"
                        <> formatOpener opener
                        <> "; move the assignment outside the transaction"
                , findingLocation = stmtLoc
                , findingTargets = []
                , findingDependents = []
                , findingRelatedLocations = mapRelated [opener]
                }
            | Just (StatementId opener) <- [Map.lookup globalStmtId (lintIgnoredForeignKeyPragmas lintDetails)]
            ]
        implicitCommitFindings = case Map.lookup globalStmtId (lintImplicitCommits lintDetails) of
            Nothing -> []
            Just opener ->
                let related = mapRelated (maybe [] (pure . unStatementId) opener)
                    openerText = case opener of
                        Just (StatementId openId) -> formatOpener openId
                        Nothing -> " (active transaction or autocommit disabled)"
                 in [ StaticFinding
                        { findingSeverity = SeverityWarning
                        , findingCode = "implicit-ddl-commit"
                        , findingMessage =
                            "DDL statement forces an implicit commit inside an active transaction"
                                <> openerText
                        , findingLocation = stmtLoc
                        , findingTargets = []
                        , findingDependents = []
                        , findingRelatedLocations = related
                        }
                    ]
        invalidRefreshFindings =
            [ mkInvalidRefreshFinding hit
            | hit <- Map.findWithDefault [] globalStmtId (lintInvalidConcurrentRefreshes lintDetails)
            ]
        mkInvalidRefreshFinding hit =
            let targetText = renderReportName dialect (icrTarget hit)
                (msg, related) = case icrReason hit of
                    RefreshConcurrentlyWithNoData ->
                        ( "REFRESH MATERIALIZED VIEW CONCURRENTLY on "
                            <> targetText
                            <> " cannot be used with WITH NO DATA"
                        , []
                        )
                    RefreshConcurrentlyUnpopulated mOrigin ->
                        let suffix = case mOrigin of
                                Just (StatementId origId) -> " (unpopulated since " <> formatRef origId <> ")"
                                Nothing -> ""
                         in ( "REFRESH MATERIALIZED VIEW CONCURRENTLY on "
                                <> targetText
                                <> " requires a populated materialized view"
                                <> suffix
                            , mapRelated (maybe [] (pure . unStatementId) mOrigin)
                            )
                    RefreshConcurrentlyMissingUniqueIndex ->
                        ( "REFRESH MATERIALIZED VIEW CONCURRENTLY on "
                            <> targetText
                            <> " requires a unique non-partial column index"
                        , []
                        )
             in StaticFinding
                    { findingSeverity = SeverityWarning
                    , findingCode = "invalid-concurrent-refresh"
                    , findingMessage = msg
                    , findingLocation = stmtLoc
                    , findingTargets = [targetText]
                    , findingDependents = []
                    , findingRelatedLocations = related
                    }
        droppedRefFindings =
            [ mkDroppedRefFinding hit
            | hit <- Map.findWithDefault [] globalStmtId (lintDroppedObjectRefs lintDetails)
            ]
        mkDroppedRefFinding DroppedObjectRef {..} =
            let RemovalInfo {..} = dorRemoval
                StatementId removalSid = removalStatement
                (kindNoun, targetName) = case dorColumn of
                    Nothing -> ("relation", renderReportName dialect dorTarget)
                    Just col -> ("column", renderReportName dialect dorTarget <> "." <> renderReportName dialect (Name [col]))
                (adj, detail) = case removalKind of
                    RemovedByDrop ->
                        ("dropped", "dropped at " <> formatRef removalSid)
                    RemovedByRename ->
                        let toPart = maybe "" (\dst -> " to " <> renderReportName dialect dst) removalRenamedTo
                         in ("renamed", "renamed" <> toPart <> " at " <> formatRef removalSid)
             in StaticFinding
                    { findingSeverity = SeverityWarning
                    , findingCode = "dropped-object-reference"
                    , findingMessage =
                        "Reference to " <> adj <> " " <> kindNoun <> " " <> targetName <> " (" <> detail <> ")"
                    , findingLocation = stmtLoc
                    , findingTargets = [targetName]
                    , findingDependents = []
                    , findingRelatedLocations = mapRelated [removalSid]
                    }
        ops = maybe [] factOps (Map.lookup globalStmtId (graphFacts graph))
        dependents =
            IntSet.toAscList $
                IntSet.delete globalSid (forwardSliceIndexed successors (IntSet.singleton globalSid))
        liveObjs =
            [ DependentObject (depKind d) (renderReportName dialect (depName d))
            | d <- Map.findWithDefault [] globalStmtId (lintLiveDependents lintDetails)
            ]
        destructiveFindings =
            [ mkDestructiveFinding dialect stmtLoc formatRef mapRelated kind targets actions liveObjs dependents
            | (kind, targets, actions) <- collectDestructiveTargets ops
            ]

mkDestructiveFinding ::
    SQLDialect ->
    FindingLocation ->
    (Int -> Text) ->
    ([Int] -> [FindingLocation]) ->
    DestructiveKind ->
    [Name] ->
    [BreakingAlter] ->
    [DependentObject] ->
    [Int] ->
    StaticFinding
mkDestructiveFinding dialect loc formatRef mapRelated kind targets actions liveObjs dependents =
    StaticFinding
        { findingSeverity = severity
        , findingCode = "destructive-ddl"
        , findingMessage =
            destructiveVerb kind <> targetList <> actionSuffix <> objSuffix <> stmtSuffix
        , findingLocation = loc
        , findingTargets = targetTexts
        , findingDependents = liveObjs
        , findingRelatedLocations = mapRelated dependents
        }
    where
        severity =
            if null liveObjs && null dependents
                then SeverityInfo
                else SeverityWarning
        targetTexts = map (renderReportName dialect) targets
        targetList =
            if null targetTexts
                then ""
                else " on " <> T.intercalate ", " targetTexts
        actionSuffix = case actions of
            [] -> ""
            _ -> " (actions: " <> T.intercalate "; " (map breakingActionText actions) <> ")"
        objSuffix =
            if null liveObjs
                then ""
                else
                    " (modeled references before attempt: "
                        <> T.intercalate
                            ", "
                            [dependentKindText (depObjKind o) <> " " <> depObjName o | o <- liveObjs]
                        <> ")"
        stmtSuffix =
            if null dependents
                then ""
                else
                    " (possible later dependents: "
                        <> T.intercalate ", " (map formatRef dependents)
                        <> ")"
        destructiveVerb = \case
            DestructiveDrop -> "DROP statement"
            DestructiveTruncate -> "TRUNCATE statement"
            DestructiveRename -> "RENAME statement"
            DestructiveAlter -> "Potentially breaking ALTER TABLE"
            DestructiveDetachPartition -> "DETACH PARTITION statement"
            DestructiveDetachInherit -> "NO INHERIT statement"
            DestructivePurgeHistory -> "DELETE HISTORY statement"

{- | Stable reason code and human-readable description for one observed
static edge contribution. Shared by the explanation and impact reports.
-}
describeDependencyWitness :: DependencyWitness -> (Text, Text)
describeDependencyWitness = \case
    RelationReadWitness ref mode columns ->
        ( "relation_read"
        , "modeled relation read: "
            <> boundRelation ref
            <> " ("
            <> readLabel mode
            <> columnLabel "requested columns" columns
            <> ")"
        )
    RelationWriteWitness ref kind columns ->
        ( "relation_write"
        , "modeled relation write: "
            <> boundRelation ref
            <> " ("
            <> writeLabel kind
            <> columnLabel "written columns" columns
            <> ")"
        )
    RelationNameWitness ref ->
        ("relation_name", "modeled name binding history for " <> boundRelation ref)
    SchemaBindingWitness -> ("schema_binding", "modeled schema binding history")
    AttachmentHistoryWitness -> ("attachment_history", "modeled attachment or catalog alias history")
    TransactionWitness -> ("transaction_context", "transaction context")
    ConservativeTransactionWitness -> ("conservative_transaction", "conservative transaction history")
    BarrierHistoryWitness -> ("conservative_barrier", "conservative barrier or session history")
    ReplayHistoryWitness -> ("conservative_replay", "conservative replay history")
    where
        boundRelation ref =
            (if nameRefTemp ref then "temporary " else "") <> displayText (nameText (nameRefName ref))
        readLabel ReadSchema = "schema"
        readLabel ReadData = "data"
        readLabel ReadRowCount = "row count"
        readLabel ReadRowExistence = "row existence"
        readLabel _ = "special input"
        writeLabel (InsertWrite _) = "insert"
        writeLabel (UpdateWrite _) = "update"
        writeLabel (DeleteWrite _) = "delete"
        writeLabel MergeWrite {} = "merge"
        writeLabel TruncateWrite {} = "truncate"
        columnLabel _ [] = ""
        columnLabel label columns = "; " <> label <> ": " <> T.intercalate ", " (map (displayText . identText) columns)

-- | Display partial observed contributions without suggesting completeness.
renderDependencyWitnesses :: [DependencyWitness] -> Text
renderDependencyWitnesses [] = "unattributed static dependency"
renderDependencyWitnesses reasons = T.intercalate "; " (map (snd . describeDependencyWitness) reasons)

-- | Render a 'LintReport' as concise single-line diagnostics.
renderLintText :: LintReport -> Text
renderLintText LintReport {..} =
    T.unlines (diagnostics ++ coverage ++ context)
    where
        hasUnmodeled = not (null lintUnmodeledStatements) || not (null lintUnmodeledLocations)
        diagnostics
            | null lintFindings && not hasUnmodeled && null lintContextParseErrors && null lintContextCoverageGaps =
                ["No static risks found (" <> statementCount <> ")."]
            | otherwise = map formatFinding lintFindings ++ [summaryLine]
        coverage = map (formatGap "Static coverage is incomplete") lintUnmodeledDetails
        context =
            [ "Replay context is incomplete: "
                <> formatLocation location
                <> ": "
                <> T.unwords (T.words message)
            | ContextNote location message <- lintContextParseErrors
            ]
                ++ map (formatGap "Replay context is incomplete") lintContextCoverageGaps
        formatLocation FindingLocation {..} =
            maybe "" ((<> ":") . displayFileLabel) locFile
                <> T.pack (show locStartLine)
                <> ":"
                <> T.pack (show locStartCol)
        formatGap label CoverageGap {..} =
            formatLocation coverageLocation
                <> ": "
                <> label
                <> " for unmodeled statement #"
                <> T.pack (show (locStatement coverageLocation))
                <> " ("
                <> T.intercalate "; " (map coverageMessage coverageReasons)
                <> ")."
        formatFinding StaticFinding {..} =
            formatLocation findingLocation
                <> ": "
                <> severityText findingSeverity
                <> " ["
                <> findingCode
                <> "]: "
                <> T.map singleLineChar findingMessage
        -- Preserve ordinary spaces in quoted names; do not let literal line breaks
        -- split a diagnostic. Structured report fields retain the exact spelling.
        singleLineChar c
            | isControl c || generalCategory c `elem` [LineSeparator, ParagraphSeparator] = '�'
            | otherwise = c
        severityText = \case
            SeverityError -> "error"
            SeverityWarning -> "warning"
            SeverityInfo -> "info"
        statementCount
            | lintStatements /= lintReplayedStatements =
                T.pack (show lintStatements)
                    <> " reported / "
                    <> T.pack (show lintReplayedStatements)
                    <> " replayed"
            | otherwise =
                T.pack (show lintStatements) <> if lintStatements == 1 then " statement" else " statements"
        LintSummary {..} = lintSummary
        summaryLine =
            statementCount
                <> ": "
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
                    , "columnKind" .= ("unicodeCodePoints" :: Text)
                    , "results" .= map findingToSarif lintFindings
                    , "properties"
                        .= object
                            ( [ "dialect" .= dialectName lintDialect
                              , "statements" .= lintStatements
                              , "replayed_statements" .= lintReplayedStatements
                              ]
                                ++ lintCoverageProperties
                                    lintContextParseErrors
                                    lintContextCoverageGaps
                                    lintUnmodeledStatements
                                    lintUnmodeledLocations
                                    lintUnmodeledDetails
                            )
                    ]
               ]
        ]
    where
        artifactUri = normalizeSarifUri rawArtifactUri
        knownRuleIds = Set.fromList (map fst builtinSarifRules)
        extraRulePairs =
            Map.toAscList $
                Map.fromListWith
                    min
                    [ (findingCode f, findingSeverity f)
                    | f <- lintFindings
                    , not (Set.member (findingCode f) knownRuleIds)
                    ]
        sarifRules =
            map mkBuiltinRule builtinSarifRules
                ++ map (\(rid, sev) -> mkRule rid ("Static SQL finding: " <> rid) (sarifLevel sev)) extraRulePairs
        mkBuiltinRule (rid, (desc, lvl)) = mkRule rid desc lvl
        mkRule rid desc lvl =
            object
                [ "id" .= rid
                , "shortDescription" .= object ["text" .= desc]
                , "defaultConfiguration" .= object ["level" .= lvl]
                ]
        physicalLocation FindingLocation {..} =
            object
                [ "artifactLocation" .= object ["uri" .= maybe artifactUri normalizeSarifUri locFile]
                , "region"
                    .= object
                        [ "startLine" .= locStartLine
                        , "startColumn" .= locStartCol
                        , "byteOffset" .= locStartByte
                        , "byteLength" .= max 0 (locEndByte - locStartByte)
                        ]
                ]
        findingToSarif StaticFinding {..} =
            object
                [ "ruleId" .= findingCode
                , "level" .= sarifLevel findingSeverity
                , "message" .= object ["text" .= findingMessage]
                , "locations" .= [object ["physicalLocation" .= physicalLocation findingLocation]]
                , "relatedLocations"
                    .= [ object
                            [ "id" .= relatedId
                            , "physicalLocation" .= physicalLocation relatedLocation
                            , "properties" .= object ["statement" .= locStatement relatedLocation]
                            ]
                       | (relatedId, relatedLocation) <- zip [1 :: Int ..] findingRelatedLocations
                       ]
                , "properties"
                    .= object
                        [ "statement" .= locStatement findingLocation
                        , "targets" .= findingTargets
                        , "dependents" .= findingDependents
                        ]
                ]

builtinSarifRules :: [(Text, (Text, Text))]
builtinSarifRules =
    [ ("parse-error", ("SQL syntax error under target dialect", "error"))
    , ("invalid-table-declaration", ("Invalid SQLite table declaration", "warning"))
    ,
        ( "unverified-alter"
        ,
            ( "ALTER TABLE depends on runtime row validation or an unverified table definition"
            , "note"
            )
        )
    ,
        ( "transaction-forbidden"
        , ("Statement cannot execute inside an active transaction block", "warning")
        )
    ,
        ( "ignored-foreign-key-pragma"
        , ("SQLite ignores PRAGMA foreign_keys assignments inside a transaction", "warning")
        )
    , ("implicit-ddl-commit", ("DDL forces an implicit commit inside an active transaction", "warning"))
    ,
        ( "invalid-concurrent-refresh"
        ,
            ( "Concurrent materialized view refresh is invalid on an unpopulated view or with WITH NO DATA"
            , "warning"
            )
        )
    ,
        ( "dropped-object-reference"
        ,
            ( "Statement references a relation or column already dropped or renamed earlier in the migration"
            , "warning"
            )
        )
    , ("destructive-ddl", ("Destructive or breaking DDL statement", "warning"))
    ]

sarifLevel :: FindingSeverity -> Text
sarifLevel = \case
    SeverityError -> "error"
    SeverityWarning -> "warning"
    SeverityInfo -> "note"

normalizeSarifUri :: Text -> Text
normalizeSarifUri raw
    | raw == "-" || T.null raw = "stdin:"
    | otherwise =
        let norm = T.pack (map uriSeparator (normalise (T.unpack raw)))
         in if isWindowsDrivePath norm
                then "file:///" <> T.take 2 norm <> percentEncodeUriPath (T.drop 2 norm)
                else percentEncodeUriPath norm
    where
        uriSeparator c
            | isPathSeparator c = '/'
            | otherwise = c
        isWindowsDrivePath t =
            isPathSeparator '\\' && case T.uncons t of
                Just (c, rest) -> isAscii c && isAlpha c && T.isPrefixOf ":/" rest
                Nothing -> False
        percentEncodeUriPath = T.concatMap encodeChar
        encodeChar c
            | isUriPathSafe c = T.singleton c
            | otherwise = BS.foldl' appendPct T.empty (TE.encodeUtf8 (T.singleton c))
        appendPct acc w =
            let h = showHex w ""
                padded = if length h == 1 then '0' : h else h
             in acc <> T.pack ('%' : padded)
        isUriPathSafe c =
            (isAscii c && (isAsciiLower c || isAsciiUpper c || isDigit c))
                || c `elem` ("/-._~" :: String)

data SourceIndex = SourceIndex !ByteString !(Vector Int)

indexSource :: ByteString -> SourceIndex
indexSource sql = SourceIndex sql (V.fromList (BS.elemIndices 0x0A sql))

lineNumber :: SourceIndex -> Int -> Int
lineNumber (SourceIndex sql newlines) offset =
    partitionPoint (< clampByteOffset sql offset) newlines + 1

clampByteOffset :: ByteString -> Int -> Int
clampByteOffset sql = max 0 . min (BS.length sql)

makeLocationWithFile :: Maybe Text -> SourceIndex -> Int -> Span -> FindingLocation
makeLocationWithFile mFile source@(SourceIndex sql newlines) sid (Span start end) =
    let clampedStart = clampByteOffset sql start
        clampedEnd = max clampedStart (clampByteOffset sql end)
        line = lineNumber source clampedStart
        lineStart = if line == 1 then 0 else maybe 0 (+ 1) (newlines V.!? (line - 2))
        prefix = BS.take (clampedStart - lineStart) (BS.drop lineStart sql)
        col = T.length (TE.decodeUtf8With lenientDecode prefix) + 1
     in FindingLocation
            { locFile = mFile
            , locStatement = sid
            , locStartByte = clampedStart
            , locEndByte = clampedEnd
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
    AttachPartitionOp link -> [nameRefName (linkParent link), nameRefName (linkChild link)]
    DetachPartitionOp link -> [nameRefName (linkParent link), nameRefName (linkChild link)]
    AttachInheritOp link -> [nameRefName (linkParent link), nameRefName (linkChild link)]
    DetachInheritOp link -> [nameRefName (linkParent link), nameRefName (linkChild link)]
    DropCatalogOp dropOp -> concatMap dropObjectNames (dropObjects dropOp)
    RenameOp _ renameOp -> renameOpNames renameOp
    RefreshCatalogOp rf -> [nameRefName (refreshTarget rf)]

collectDestructiveTargets :: [CatalogOp] -> [(DestructiveKind, [Name], [BreakingAlter])]
collectDestructiveTargets ops =
    let truncTargets =
            dedupOrd
                [ nameRefName (dataWriteTarget dw)
                | WriteDataOp dw <- ops
                , TruncateWrite _ _ <- [dataWriteKind dw]
                ]
        otherTargets = concatMap nonTruncateDestructiveTargets ops
     in [(DestructiveTruncate, truncTargets, []) | not (null truncTargets)] ++ otherTargets

nonTruncateDestructiveTargets :: CatalogOp -> [(DestructiveKind, [Name], [BreakingAlter])]
nonTruncateDestructiveTargets = \case
    DropCatalogOp dropOp ->
        [(DestructiveDrop, concatMap dropObjectNames (dropObjects dropOp), [])]
    RenameOp _ renameOp ->
        [(DestructiveRename, renameSourceNames renameOp, [])]
    AlterTableOp at
        | actions@(_ : _) <- mapMaybe breakingAlterChange (alterTableChanges at) ->
            [(DestructiveAlter, [nameRefName (alterTableTarget at)], actions)]
    DetachPartitionOp link ->
        [(DestructiveDetachPartition, [nameRefName (linkParent link), nameRefName (linkChild link)], [])]
    DetachInheritOp link ->
        [(DestructiveDetachInherit, [nameRefName (linkParent link), nameRefName (linkChild link)], [])]
    PurgeMariaDBHistoryOp target _ ->
        [(DestructivePurgeHistory, [nameRefName target], [])]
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
    DropDatabase n -> [n]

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
    , sdiSupportsUnrestricted :: !Bool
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
                errStart = case unitParseError unit of
                    Just err | SyntaxErrorBarrier `elem` reasons -> let ByteSpan es _ = parseErrorSpan err in es
                    _ -> start
                scoped = Map.findWithDefault [] sid barriers
                reasons = dedupOrd [barrierReason b | b <- scoped, barrierScope b == GlobalScope]
             in if null reasons
                    then Nothing
                    else
                        Just
                            GlobalBarrierHit
                                { gbhStatementId = unStatementId sid
                                , gbhLine = lineNumber sourceIdx errStart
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
                 in Just ("global fence in reduced SQL at " <> T.intercalate "; " (map formatHit shown) <> suffix)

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
            [ "verify --dialect "
                <> sdiDialect
                <> " or SQL syntax at line "
                <> T.pack (show ln)
                <> " of the reduced SQL"
            | reportBarriers
            , Just ln <- [syntaxErrorLine]
            ]
                ++ [ "inspect the reduced SQL with --explain-slice "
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
                   , sdiSupportsUnrestricted
                   , not sdiUnrestricted
                   ]
                ++ [budgetHint | isBudgetStop]

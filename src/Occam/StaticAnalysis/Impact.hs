-- | Offline migration impact projection over the existing catalog replay.
module Occam.StaticAnalysis.Impact (
    ImpactReport (..),
    analyzeImpact,
    renderImpactText,
) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Core.Schema (
    AlterChange (..),
    AlterTable (..),
    ColumnAddition (..),
    ColumnDef (columnName),
    ColumnDrop (columnDropName),
    Name (..),
    RenameOp (..),
    ViewDef (viewMaterialized),
    identText,
 )
import Occam.Core.Semantics (
    CatalogOp (..),
    ScopedBarrier (..),
    SemanticFacts (..),
    SessionInit,
    TxEffect (..),
 )
import Occam.Core.Types (StatementId (..))
import Occam.Dependency (
    DependencyGraph (..),
    DependencyWitness,
    DroppedObjectRef (..),
    LintDetails (..),
    LiveDependent (..),
    RemovalInfo (..),
    RemovalKind (..),
    analyzeStatementsForLintDetailed,
    analyzeStatementsWithWitnesses,
 )
import Occam.Parser.Facts (barrierReasonName, barrierScopeName)
import Occam.Parser.Types (SQLDialect, dialectName)
import Occam.StaticAnalysis (
    ContextNote (..),
    DependentObject (..),
    FindingLocation (..),
    MigrationFile,
    ReplayLayout (rlGlobalUnits, rlOrigins),
    StatementOrigin (soIsTarget),
    buildReplayLayout,
    dependentKindText,
    describeDependencyWitness,
    displayFileLabel,
    opTargetNames,
    originLocation,
    originParseErrors,
    renderDependencyWitnesses,
    renderReportName,
 )

-- Each attempted operation comes from a typed CatalogOp, not parsed SQL text.
data SchemaOperation = SchemaOperation !Text ![Text] ![Text]
    deriving (Eq, Show)

instance ToJSON SchemaOperation where
    toJSON (SchemaOperation action targets details) =
        object ["action" .= action, "targets" .= targets, "details" .= details]

data ImpactChange = ImpactChange !FindingLocation ![SchemaOperation] ![DependentObject]
    deriving (Eq, Show)

instance ToJSON ImpactChange where
    toJSON (ImpactChange location operations references) =
        object
            ["location" .= location, "operations" .= operations, "references_before_attempt" .= references]

data ImpactReference = ImpactReference !FindingLocation !FindingLocation !Text !Text !(Maybe Text)
    deriving (Eq, Show)

instance ToJSON ImpactReference where
    toJSON (ImpactReference location change target kind destination) =
        object
            [ "location" .= location
            , "change" .= change
            , "target" .= target
            , "removal" .= kind
            , "renamed_to" .= destination
            ]

-- The predecessor is one actual graph edge on a path to the chosen root.
-- This is a conservative possibility, not evidence of a broken reference.
data ImpactDependency
    = ImpactDependency !FindingLocation !FindingLocation !FindingLocation ![DependencyWitness]
    deriving (Eq, Show)

instance ToJSON ImpactDependency where
    toJSON (ImpactDependency location root via witnesses) =
        object
            [ "location" .= location
            , "change" .= root
            , "via" .= via
            , "observed_reasons"
                .= [ object ["kind" .= kind, "message" .= description]
                   | witness <- witnesses
                   , let (kind, description) = describeDependencyWitness witness
                   ]
            ]

-- barrierDetail may contain a verbatim SQL statement; keep it out of both reports.
data ImpactBoundary = ImpactBoundary !FindingLocation !Text !Text
    deriving (Eq, Show)

instance ToJSON ImpactBoundary where
    toJSON (ImpactBoundary location reason scope) =
        object ["location" .= location, "reason" .= reason, "scope" .= scope]

data ImpactReport = ImpactReport
    { impactDialect :: !SQLDialect
    , impactChanges :: ![ImpactChange]
    , impactReferences :: ![ImpactReference]
    , impactDependencies :: ![ImpactDependency]
    , impactTransactions :: ![ContextNote]
    , impactBoundaries :: ![ImpactBoundary]
    , impactParseErrors :: ![ContextNote]
    }
    deriving (Eq, Show)

instance ToJSON ImpactReport where
    toJSON ImpactReport {..} =
        object
            [ "dialect" .= dialectName impactDialect
            , "changes" .= impactChanges
            , "modeled_removed_references" .= impactReferences
            , "possible_dependencies" .= impactDependencies
            , "transaction_context" .= impactTransactions
            , "conservative_boundaries" .= impactBoundaries
            , "parse_errors" .= impactParseErrors
            , "execution_verified" .= False
            ]

analyzeImpact :: SQLDialect -> SessionInit -> [MigrationFile] -> ImpactReport
analyzeImpact dialect initialSession files =
    ImpactReport dialect changes references dependencies transactions boundaries parseErrors
    where
        layout = buildReplayLayout files
        units = rlGlobalUnits layout
        origins = rlOrigins layout
        (graph, barriers, details) = analyzeStatementsForLintDetailed initialSession units
        location gid = originLocation <$> IntMap.lookup gid origins
        facts = graphFacts graph
        roots =
            IntMap.fromList
                [ (gid, operations)
                | (gid, origin) <- IntMap.toAscList origins
                , soIsTarget origin
                , Just semantics <- [Map.lookup (StatementId gid) facts]
                , operations@(_ : _) <- [mapMaybe (schemaOperation dialect) (factOps semantics)]
                ]
        changes =
            [ ImpactChange
                loc
                operations
                [ DependentObject (depKind ref) (renderReportName dialect (depName ref))
                | ref <- Map.findWithDefault [] (StatementId gid) (lintLiveDependents details)
                ]
            | (gid, operations) <- IntMap.toAscList roots
            , Just loc <- [location gid]
            ]
        references =
            [ ImpactReference loc removed target kind (renderReportName dialect <$> removalRenamedTo removal)
            | (StatementId sid, refs) <- Map.toAscList (lintDroppedObjectRefs details)
            , ref <- refs
            , let removal = dorRemoval ref
                  StatementId change = removalStatement removal
                  target =
                    renderReportName dialect (dorTarget ref)
                        <> maybe "" (("." <>) . renderReportName dialect . Name . pure) (dorColumn ref)
                  kind = case removalKind removal of
                    RemovedByDrop -> "drop"
                    RemovedByRename -> "rename"
            , IntMap.member change roots
            , Just loc <- [location sid]
            , Just removed <- [location change]
            ]
        -- The graph is topologically ordered by statement ID. In one pass
        -- keep the latest direct predecessor reachable from a selected
        -- change. This is deterministic, not a claim of stronger causality.
        -- No all-pairs closure or repeated per-root scan is needed.
        paths = IntMap.foldlWithKey' extend IntMap.empty (graphFastEdges graph)
        -- A selected change can itself depend on an earlier change. Record
        -- that witness, but keep the new change as an anchor for descendants.
        extend acc gid predecessors
            | Just (prior, _) <- IntSet.maxView (IntSet.filter (`IntMap.member` acc) predecessors)
            , Just (root, _) <- IntMap.lookup prior acc =
                let anchor = if IntMap.member gid roots then gid else root
                 in IntMap.insert gid (anchor, Just (root, prior)) acc
            | IntMap.member gid roots = IntMap.insert gid (gid, Nothing) acc
            | otherwise = acc
        -- Reuse the exact edge-emission witness capture in one optional
        -- replay for the entire selected forest, never one replay per row.
        requests =
            Map.fromList
                [ (StatementId gid, Set.singleton (StatementId prior))
                | (gid, (_, Just (_, prior))) <- IntMap.toAscList paths
                ]
        (_, witnesses) = analyzeStatementsWithWitnesses initialSession units requests
        dependencies =
            [ ImpactDependency
                loc
                change
                via
                (fromMaybe [] (Map.lookup (StatementId gid) witnesses >>= Map.lookup (StatementId prior)))
            | (gid, (_, Just (root, prior))) <- IntMap.toAscList paths
            , Just loc <- [location gid]
            , Just change <- [location root]
            , Just via <- [location prior]
            ]
        transactions =
            [ ContextNote loc label
            | (StatementId sid, semantics) <- Map.toAscList facts
            , label <- transactionLabels semantics
            , Just loc <- [location sid]
            ]
        -- The full replay, not only selected files, determines confidence.
        boundaries =
            [ ImpactBoundary
                loc
                (barrierReasonName (barrierReason b))
                (barrierScopeName (barrierScope b))
            | (StatementId sid, observed) <- Map.toAscList barriers
            , b <- observed
            , Just loc <- [location sid]
            ]
        parseErrors =
            originParseErrors (IntMap.elems origins)

schemaOperation :: SQLDialect -> CatalogOp -> Maybe SchemaOperation
schemaOperation dialect op = case op of
    DefineTableOp {} -> operation "create table" []
    DefineViewOp view -> operation (if viewMaterialized view then "create materialized view" else "create view") []
    DefineIndexOp {} -> operation "create index" []
    DefineTriggerOp {} -> operation "create trigger" []
    DefineSequenceOp {} -> operation "create sequence" []
    DefineTypeOp {} -> operation "create type" []
    DefineDomainOp {} -> operation "create domain" []
    DefineStatisticsOp {} -> operation "create statistics" []
    DefineSchemaOp {} -> operation "create schema" []
    DefineDuckMacroOp {} -> operation "create macro" []
    DropDuckMacroOp {} -> operation "drop macro" []
    DropCatalogOp {} -> operation "drop" []
    RenameOp _ (RenameColumnOp _ old new _) ->
        operation "rename column" [identText old <> " to " <> identText new]
    RenameOp {} -> operation "rename or move relation" []
    RenamePgSequenceOp {} -> operation "rename sequence" []
    AlterTableOp table -> operation "alter table" (map alterAction (alterTableChanges table))
    AlterDomainOp {} -> operation "alter domain" []
    AlterTypeOp {} -> operation "alter type" []
    AlterStatisticsOp {} -> operation "alter statistics" []
    AttachPartitionOp {} -> operation "attach partition" []
    DetachPartitionOp {} -> operation "detach partition" []
    AttachInheritOp {} -> operation "attach inheritance" []
    DetachInheritOp {} -> operation "detach inheritance" []
    ChangeRuleOp {} -> operation "change rule" []
    _ -> Nothing
    where
        operation label details = Just (SchemaOperation label (map (renderReportName dialect) (opTargetNames op)) details)
        alterAction = \case
            AddColumn addition -> "add column " <> identText (columnName (columnAdditionDefinition addition))
            DropColumn dropColumn -> "drop column " <> identText (columnDropName dropColumn)
            AddConstraint {} -> "add constraint"
            DropConstraint name _ _ -> "drop constraint " <> identText name
            RenameConstraint old new -> "rename constraint " <> identText old <> " to " <> identText new
            ValidateConstraint name -> "validate constraint " <> identText name
            DropIndexChange name -> "drop index " <> identText name
            AlterColumn name action _ _ _ -> "alter column " <> identText name <> " " <> action
            AlterStorageEngine -> "alter storage engine"
            OtherChange _ -> "other alteration (unmodeled)"

-- The frontend brackets an implicit-commit statement with two boundaries.
-- Report the pair once; a standalone COMMIT has only a post effect.
transactionLabels :: SemanticFacts -> [Text]
transactionLabels semantics = case (factPreTx semantics, factPostTx semantics) of
    ([TxCommit False], [TxCommit False]) -> ["implicit commit before and after statement"]
    (before, after) -> mapMaybe transactionLabel (before ++ after)

transactionLabel :: TxEffect -> Maybe Text
transactionLabel = \case
    TxBegin _ -> Just "begin transaction"
    TxCommit _ -> Just "commit transaction"
    TxRollbackAll -> Just "rollback transaction"
    TxRollbackTo name -> Just ("rollback to savepoint " <> identText name)
    TxSavepoint name -> Just ("savepoint " <> identText name)
    TxReleaseSavepoint name -> Just ("release savepoint " <> identText name)
    _ -> Nothing

renderImpactText :: ImpactReport -> Text
renderImpactText ImpactReport {..} =
    T.unlines $
        [ "Migration impact (" <> dialectName impactDialect <> ")"
        , "Modeled schema-change attempts (not execution or final schema):"
        ]
            ++ changeSection
            ++ ["Modeled later references to removed or renamed objects:"]
            ++ section (map renderReference impactReferences)
            ++ ["Possible later dependencies (one graph witness per statement; partial edge attribution):"]
            ++ section (map renderDependency impactDependencies)
            ++ ["Transaction context in supplied replay:"]
            ++ section (map renderNote impactTransactions)
            ++ ["Conservative boundaries in supplied replay:"]
            ++ section (map renderBoundary impactBoundaries)
            ++ ["Parse errors in supplied replay:"]
            ++ section (map renderNote impactParseErrors)
            ++ [ "Offline model of supplied scripts only; unseen objects and unmodeled effects remain unknown. No execution or committed schema is verified."
               ]
    where
        changeSection
            | null impactChanges =
                [ "  No modeled schema-change attempts in the selected input."
                , "  Use --lint text to check selected statements for static risks, including references to removed or renamed objects."
                ]
            | otherwise = concatMap renderChange impactChanges
        section [] = ["  None recorded."]
        section ls = ls
        renderChange (ImpactChange loc operations refs) =
            ("  " <> label loc)
                : map renderOperation operations
                ++ [ "    modeled reference before attempt: " <> dependentKindText kind <> " " <> name
                   | DependentObject kind name <- refs
                   ]
        renderOperation (SchemaOperation action targets details) =
            "    "
                <> action
                <> " "
                <> T.intercalate ", " targets
                <> if null details then "" else " (" <> T.intercalate "; " details <> ")"
        renderReference (ImpactReference loc change target kind destination) =
            "  "
                <> label loc
                <> ": references "
                <> target
                <> " ("
                <> kind
                <> maybe "" (" to " <>) destination
                <> " at "
                <> label change
                <> ")"
        renderDependency (ImpactDependency loc root via witness) =
            "  "
                <> label loc
                <> ": change "
                <> label root
                <> "; via "
                <> label via
                <> "; "
                <> renderDependencyWitnesses witness
        renderBoundary (ImpactBoundary loc reason scope) =
            "  " <> label loc <> ": " <> reason <> " (" <> scope <> ")"
        renderNote (ContextNote loc note) = "  " <> label loc <> ": " <> note
        label loc =
            maybe "" ((<> ":") . displayFileLabel) (locFile loc)
                <> number (locStartLine loc)
                <> ":"
                <> number (locStartCol loc)
                <> " (#"
                <> number (locStatement loc)
                <> ")"
        number = T.pack . show

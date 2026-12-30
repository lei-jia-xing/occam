{-# LANGUAGE DeriveGeneric #-}

-- | Semantic facts, session/transaction effects, triggers, and barriers.
module Occam.Core.Semantics (
    SearchPathEntry (..),
    SearchPathValue (..),
    DefaultRelationSchema (..),
    postgresHistoryColumns,
    ViewSourceBinding (..),
    SessionInit (..),
    SavepointReleasePolicy (..),
    AlterColumnPhasePolicy (..),
    SessionScope (..),
    SessionValue (..),
    SessionEffect (..),
    BeginPolicy (..),
    TxEffect (..),
    BarrierReason (..),
    ObjectRef (..),
    BarrierScope (..),
    ScopedBarrier (..),
    routineEffectsBarrier,
    possibleSqliteRollbackBarrier,
    userVariableReadBarrier,
    TriggerTiming (..),
    TriggerEvent (..),
    TriggerBody (..),
    TriggerEffect (..),
    TriggerCreateMode (..),
    TriggerColumnRef (..),
    mapTriggerColumnSource,
    RuleMutation (..),
    RuleAction (..),
    TriggerDef (..),
    mapTriggerBody,
    dmlEventTarget,
    mapDmlTarget,
    SuppliedColumns (..),
    DefaultSelection (..),
    CatalogOp (..),
    DuckAttachmentEvent (..),
    SqliteHeaderField (..),
    SqliteHeaderDatabase (..),
    sqliteHeaderField,
    SemanticFacts (..),
    StatementResult (..),
    emptySemanticFacts,
) where

import Data.Aeson (FromJSON, ToJSON)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import GHC.Generics (Generic)
import Occam.Core.Schema (
    AlterDomainDef,
    AlterStatisticsDef,
    AlterTable,
    AlterTypeDef,
    ConstraintRef,
    DataWrite,
    DmlEvent (..),
    DomainDef,
    DropOp,
    DuckMacroCall,
    DuckMacroRef,
    Ident (..),
    IndexDef,
    IndexRef,
    Name,
    NameRef,
    PartitionLink,
    ReadFact,
    ReadMode,
    RefreshOp,
    RenameOp,
    RenameSourceRequirement,
    SchemaDef,
    SequenceDef,
    SequenceWrite,
    SourceColumn,
    StatisticsDef,
    TableDef,
    TriggerRef,
    TypeDef,
    TypeRefOp,
    ViewDef,
    ViewReadEffect,
 )

-- | Single entry in a @search_path@ configuration (schema name or @$user@).
data SearchPathEntry
    = SearchPathName !Name
    | SearchPathCurrentUser
    deriving (Eq, Ord, Show)

-- | Explicit @search_path@ entry list or reset to dialect default.
data SearchPathValue
    = SearchPathExplicit ![SearchPathEntry]
    | SearchPathDefault
    deriving (Eq, Ord, Show)

{- | Default permanent relation namespace when the session supplies
no explicit path. Only DuckDB looks up temporary relations through
an explicit @main.t@ reference.
-}
data DefaultRelationSchema = SQLiteMain | DuckDBMain | PostgreSQLPublic
    deriving (Eq, Show)

{- | PostgreSQL 18 system attributes whose values can depend on other
commands, transactions or catalog allocations. Unlike ctid these are
not determined even by the complete history of the source table.
https://www.postgresql.org/docs/18/ddl-system-columns.html
-}
postgresHistoryColumns :: [Ident]
postgresHistoryColumns = map Ident ["xmin", "xmax", "cmin", "cmax", "tableoid"]

-- | How an ordinary view tracks a source across renames and replacement.
data ViewSourceBinding
    = -- | PostgreSQL binds relation identities.
      BindViewRelations
    | -- | SQLite rewrites names on rename but can rebind after a drop.
      RewriteViewNames
    | -- | The stored SQL keeps the original names.
      KeepViewNames
    deriving (Eq, Show)

-- | Column-alter planning policy for MySQL-family @ALTER TABLE@ statements.
data AlterColumnPhasePolicy
    = AlterColumnPhasesNone
    | -- | MariaDB verified phase ordering (DROP -> CHANGE\/RENAME -> ADD\/MODIFY).
      AlterColumnPhasesMariaDB
    | -- | MySQL conservative anchor checks without assuming MariaDB phase ordering.
      AlterColumnPhasesMySQLConservative
    deriving (Eq, Show)

-- | Whether releasing a savepoint also releases later savepoints.
data SavepointReleasePolicy = ReleaseNamedSavepoint | ReleaseSavepointSuffix
    deriving (Eq, Show)

-- | Initial session configuration captured before analyzing statements in a SQL seed.
data SessionInit = SessionInit
    { sessionNamespacePrefix :: ![Ident]
    , sessionSearchPath :: ![SearchPathEntry]
    , sessionDefaultRelationSchema :: !(Maybe DefaultRelationSchema)
    -- ^ Schema for otherwise unqualified permanent relations.
    , sessionCurrentUser :: !(Maybe Ident)
    , sessionAutocommit :: !Bool
    , sessionSavepointRelease :: !SavepointReleasePolicy
    , sessionSettingsSurviveRollback :: !Bool
    -- ^ A rollback restores local overrides but not connection settings.
    , sessionForeignKeyChecks :: !Bool
    , sessionVariables :: !(Map Text Text)
    , sessionTempSchema :: !(Maybe Ident)
    -- ^ Name of the temporary namespace for schema-scoped objects.
    , sessionTempInNamespace :: !Bool
    , sessionSequenceTables :: !Bool
    -- ^ A sequence occupies a table slot and accepts table DROP / RENAME.
    , sessionPermViewIgnoresTemp :: !Bool
    , sessionViewSourceBinding :: !ViewSourceBinding
    , sessionForeignKeyActionsFireTriggers :: !Bool
    , sessionAlterColumnPhases :: !AlterColumnPhasePolicy
    }
    deriving (Eq, Show)

-- | Phase when a SQL trigger fires relative to the triggering DML event.
data TriggerTiming = TriggerBefore | TriggerAfter | TriggerInsteadOf
    deriving (Eq, Ord, Show)

-- | DML event kind and optional column list that fires a trigger.
data TriggerEvent
    = TriggerInsert
    | TriggerUpdate ![Ident]
    | TriggerDelete
    | TriggerTruncate
    deriving (Eq, Ord, Show)

-- | Body of a trigger analyzed for inline effects, invoked procedure, or conservative opaque fallback.
data TriggerBody
    = TriggerInline ![TriggerEffect]
    | TriggerFunction !Name ![Text]
    | TriggerOpaque
    deriving (Eq, Show)

-- | Dependency-relevant effect extracted inside an inline trigger body.
data TriggerEffect
    = TriggerDml !DmlEvent
    | TriggerRead !ReadFact
    | TriggerWriteSequence !SequenceWrite
    | TriggerMayAllocateMySQLLastInsertId !NameRef
    | TriggerSession !SessionEffect
    | TriggerBarrier !ScopedBarrier
    deriving (Eq, Show)

-- | Use the same traversal for initial binding and subsequent renames.
mapTriggerBody ::
    (ReadFact -> ReadFact) ->
    (DmlEvent -> DmlEvent) ->
    (NameRef -> NameRef) ->
    TriggerBody ->
    TriggerBody
mapTriggerBody onRead onDml onName (TriggerInline effects) = TriggerInline (map rewrite effects)
    where
        rewrite (TriggerRead fact) = TriggerRead (onRead fact)
        rewrite (TriggerDml event) = TriggerDml (onDml event)
        rewrite (TriggerMayAllocateMySQLLastInsertId target) = TriggerMayAllocateMySQLLastInsertId (onName target)
        rewrite other = other
mapTriggerBody _ _ _ body = body

-- | Return the target relation for any supported DML event.
dmlEventTarget :: DmlEvent -> NameRef
dmlEventTarget = \case
    DmlInsert target _ _ -> target
    DmlUpdate target _ _ -> target
    DmlMerge target _ -> target
    DmlDelete target _ -> target
    DmlTruncate target _ -> target

mapDmlTarget :: (NameRef -> NameRef) -> DmlEvent -> DmlEvent
mapDmlTarget f = \case
    DmlInsert target columns action -> DmlInsert (f target) columns action
    DmlUpdate target columns scope -> DmlUpdate (f target) columns scope
    DmlMerge target columns -> DmlMerge (f target) columns
    DmlDelete target scope -> DmlDelete (f target) scope
    DmlTruncate target behavior -> DmlTruncate (f target) behavior

{- | A trigger name can be schema-scoped even when a conditional
creation is only idempotent for the original table (MySQL).
-}
data TriggerCreateMode
    = NewTrigger
    | ReplaceTrigger
    | SkipNamedTrigger
    | SkipTriggerOnSameTable
    deriving (Eq, Show)

-- | An OLD/NEW column and the local source that may shadow the row image.
data TriggerColumnRef = TriggerColumnRef !Ident !(Maybe NameRef)
    deriving (Eq, Ord, Show)

mapTriggerColumnSource :: (NameRef -> NameRef) -> TriggerColumnRef -> TriggerColumnRef
mapTriggerColumnSource f (TriggerColumnRef column source) = TriggerColumnRef column (f <$> source)

-- | Full metadata for a trigger definition extracted from @CREATE TRIGGER@.
data TriggerDef = TriggerDef
    { triggerRef :: !TriggerRef
    , triggerTable :: !NameRef
    , triggerTiming :: !TriggerTiming
    , triggerEvents :: ![TriggerEvent]
    , triggerForEachRow :: !Bool
    , triggerWhenReads :: ![ReadFact]
    , triggerBody :: !TriggerBody
    , triggerReferencedTable :: !(Maybe NameRef)
    , triggerTemporary :: !Bool
    , triggerCreateMode :: !TriggerCreateMode
    , triggerOwnerColumnRefs :: !(Maybe (Set TriggerColumnRef))
    }
    deriving (Eq, Show)

{- | A typed rule action, including the referenced OLD/NEW columns and the
column selection of each default evaluation on the destination.
An unknown replacement cannot prove that a previous route disappeared.
-}
data RuleAction
    = RuleWrite !TriggerEvent !DataWrite ![Ident] ![DefaultSelection]
    | RuleNoAction
    | RuleUnmodeled
    deriving (Eq, Show)

data RuleMutation = SetRule !RuleAction | RemoveRule
    deriving (Eq, Show)

-- | Writable SQLite database-header fields supported by the model.
data SqliteHeaderField = SqliteUserVersion | SqliteApplicationId
    deriving (Eq, Ord, Show)

data SqliteHeaderDatabase owner = SqliteMainHeader | SqliteTempHeader | SqliteAttachedHeader !owner
    deriving (Eq, Ord, Show)

sqliteHeaderField :: Text -> Maybe SqliteHeaderField
sqliteHeaderField = \case
    "user_version" -> Just SqliteUserVersion
    "application_id" -> Just SqliteApplicationId
    _ -> Nothing

{- | Source category, never the identity of the mounted database. Even a
repeated attachment attempt can fail and leave the old owner in place.
-}
data DuckAttachmentEvent = FreshMemoryMount | PossibleStoredMount | Unmount
    deriving (Eq, Show, Generic)

{- | Inputs supplied by every row. Positional inputs are zero-based and
acquire their target names only once the target is resolved.
-}
data SuppliedColumns = SuppliedNames ![Ident] | SuppliedPositions ![Int] | AllOrdinaryColumns
    deriving (Eq, Ord, Show)

{- | INSERT evaluates omitted/defaulted columns, potentially through a
view projection. UPDATE evaluates only explicitly defaulted assignments
on the written relation.
-}
data DefaultSelection = DefaultsExcept !SuppliedColumns | DefaultsAssigned ![Ident]
    deriving (Eq, Ord, Show)

-- | DDL or schema catalog operation emitted by a single SQL statement.
data CatalogOp
    = DefineTableOp !TableDef
    | DefineViewOp !ViewDef
    | RegisterInsertRouteOp !NameRef !NameRef !NameRef
    | DefineIndexOp !IndexDef
    | DefineTriggerOp !TriggerDef
    | ChangeRuleOp !NameRef !Ident !RuleMutation
    | DefineSequenceOp !SequenceDef
    | RenamePgSequenceOp !NameRef !Name
    | DefineTypeOp !TypeDef
    | DefineDomainOp !DomainDef
    | DefineStatisticsOp !StatisticsDef
    | DefineSchemaOp !SchemaDef
    | DefineDuckMacroOp !DuckMacroRef ![ReadFact] !(Set ViewReadEffect) ![SequenceWrite]
    | DropDuckMacroOp !DuckMacroRef
    | CallDuckMacroOp !ReadMode !DuckMacroCall
    | -- A file-backed SQLite ATTACH may fail or expose pre-existing objects.
      -- Record its alias provenance without declaring an empty schema.
      ObserveOpaqueAttachOp !Ident
    | {- | Evidence for an explicit DuckDB catalog alias, not proof that
      an ATTACH/DETACH succeeded or that a particular generation is live.
      -}
      ObserveDuckCatalogAlias !DuckAttachmentEvent !(Maybe Ident)
    | ObserveDuckCatalogChoice
    | -- Candidate session definitions and removal attempts; unlike a catalog
      -- object, the prepared name is not restored by a DuckDB transaction.
      RecordDuckPreparedOp !Ident !(Maybe SemanticFacts)
    | ExecuteDuckPreparedOp !Ident
    | ReadDuckCatalogChoice
    | AttachSchemaOp !Ident
    | DetachSchemaOp !Ident
    | ReadOp !ReadFact
    | ReadAttachedMetadataOp !NameRef
    | ReadTableCounterOp !NameRef
    | ReadMySQLLastInsertIdOp
    | ReadMySQLWarningsOp
    | ReadMariaDBRowCountOp
    | ReadMariaDBFoundRowsOp
    | MaySetMySQLLastInsertIdOp
    | MayAllocateMySQLLastInsertIdOp !NameRef
    | -- Portal events may consume a deferred result, change position or close a portal.
      CursorHistoryOp
    | ReadPossibleCursorSequenceEffectsOp
    | ReadCatalogOp
    | -- SQLite pager maintenance can modify physical database state without
      -- a relation write. Preserve its history even after barrier relaxation.
      RecordSqliteStorageMutationOp
    | -- In-place VACUUM may renumber implicit row identifiers.
      RecordSqliteVacuumOp !Ident
    | -- An opaque routine CREATE/DROP is a catalog mutation even when its
      -- global effect barrier is relaxed. No routine body is executed here.
      RecordRoutineDDLOp
    | ReadPgRoutineBindingOp
    | ReadRoutineNamesOp
    | ReadSqliteHeaderOp !(SqliteHeaderDatabase Ident) !SqliteHeaderField
    | WriteSqliteHeaderOp !(SqliteHeaderDatabase Ident) !SqliteHeaderField
    | ObserveSqliteTempStoreChangeOp
    | ReadSqliteTempStoreOp
    | ReadFieldOp !SourceColumn
    | ReadTypeOp !TypeRefOp
    | -- Check the write's transaction access without interpreting its
      -- metadata payload. Other facts still describe its reads and scope.
      CheckCatalogWriteOp !ObjectRef
    | WriteDataOp !DataWrite
    | EvaluateColumnDefaults !NameRef !DefaultSelection
    | PurgeMariaDBHistoryOp !NameRef ![ReadFact]
    | WriteSequenceOp !SequenceWrite
    | MayAdvancePgSequenceOp !NameRef
    | AdvanceMariaSequenceOp !NameRef
    | ReadMariaSequencePreviousOp !NameRef
    | AlterTableOp !AlterTable
    | AlterTypeOp !AlterTypeDef
    | AlterDomainOp !AlterDomainDef
    | AlterStatisticsOp !AlterStatisticsDef
    | AttachPartitionOp !PartitionLink
    | DetachPartitionOp !PartitionLink
    | AttachInheritOp !PartitionLink
    | DetachInheritOp !PartitionLink
    | DropCatalogOp !DropOp
    | RenameOp !RenameSourceRequirement !RenameOp
    | RefreshCatalogOp !RefreshOp
    deriving (Eq, Show)

-- | Persistence scope of a @SET@ \/ @RESET@ session mutation.
data SessionScope = ScopeSession | ScopeTransaction | ScopeLocal | ScopeGlobal
    deriving (Eq, Ord, Show)

-- | Normalized value assigned to a session configuration parameter.
data SessionValue
    = SessionText !Text
    | SessionBool !Bool
    | SessionInteger !Integer
    | SessionNames ![Name]
    | SessionDefault
    deriving (Eq, Show)

-- | Session-state mutation extracted from @SET@, @USE@, @PRAGMA@, or authorization statements.
data SessionEffect
    = SelectDuckSchema !(Maybe Ident)
    | SetVariable !SessionScope !Name !SessionValue
    | SetSessionConfigKey !Text !SessionValue
    | ResetSessionConfigKey !Text
    | SetSearchPath !SessionScope !SearchPathValue
    | SetNamespace !SessionScope ![Ident]
    | -- | @SET SESSION AUTHORIZATION@: changes session_user and current_user.
      SetSessionUser !SessionScope !Ident
    | -- | @RESET SESSION AUTHORIZATION@: restores both to the authenticated user.
      ResetSessionUser !SessionScope
    | -- | @SET ROLE@: changes current_user only.
      SetCurrentUser !SessionScope !Ident
    | -- | @RESET ROLE@: restores current_user from session_user.
      ResetCurrentUser !SessionScope
    | SetAutocommit !SessionScope !Bool
    | SetForeignKeyChecks !SessionScope !Bool
    | SetSqliteForeignKeys !Bool
    | -- | Nothing means the assignment's effective value is not known.
      SetSqliteRecursiveTriggers !(Maybe Bool)
    | -- | Restore foreign key checks to the session's initial setting.
      ResetForeignKeyChecks !SessionScope
    | ResetVariable !SessionScope !Name
    | ResetAll !SessionScope
    deriving (Eq, Show)

-- | Dialect policy when @BEGIN@ executes while a transaction is already active.
data BeginPolicy = BeginError | BeginWarn | BeginCommitActive | BeginIgnore
    deriving (Eq, Ord, Show)

-- | Transaction-control effect modeled during dependency analysis.
data TxEffect
    = TxBegin !BeginPolicy
    | TxCommit !Bool
    | TxRollbackAll
    | TxRollbackTo !Ident
    | TxSavepoint !Ident
    | TxReleaseSavepoint !Ident
    | TxSetReadOnly !Bool
    | -- | @Nothing@ for @ALL@, @Just names@ for named constraints; @Bool@ is @True@ for @DEFERRED@.
      TxSetConstraints !(Maybe [NameRef]) !Bool
    deriving (Eq, Show)

-- | Diagnostic reason categorizing why a statement introduced an ordering barrier.
data BarrierReason
    = SyntaxErrorBarrier
    | UnknownStatementBarrier
    | ExternalCopyToBarrier
    | UnknownRelationBarrier
    | UnknownDDLBarrier
    | UnknownDMLBarrier
    | UnknownDropBarrier
    | UnknownAlterBarrier
    | StorageMaintenanceBarrier
    | UnknownViewBarrier
    | UnknownIndexBarrier
    | UnknownTriggerBarrier
    | UnknownTruncateBarrier
    | UnmodeledSequenceOwnershipBarrier
    | UnknownSessionEffectBarrier
    | UnsupportedExpressionBarrier
    | UnsupportedConflictClauseBarrier
    | UnsupportedTriggerBodyBarrier
    | UnsupportedTransactionBarrier
    | DeferredForeignKeyBarrier
    | PostgreSQLTransactionBoundaryBarrier
    | ExecutableCommentBarrier
    | UnknownMySQLPipesModeBarrier
    | UnmodeledStorageEngineRollbackBarrier
    | UnresolvedViewSourceBarrier
    | MaterializedViewPopulationBarrier
    | WriteThroughViewBarrier
    | OpaqueTriggerBodyBarrier
    | DuckDBSampleOrderBarrier
    | PositionalInputOrderBarrier
    | PhysicalRowLocatorBarrier
    | PostgreSQLSystemColumnBarrier
    | MySQLTableAccessBarrier
    | MariaDBSystemTimeHistoryBarrier
    | MariaDBDeleteHistoryBarrier
    | MariaDBRowCountBarrier
    | MariaDBRowsExaminedBarrier
    | MariaDBAnonymousBlockBarrier
    | MySQLMergeTableBarrier
    | SQLiteRejectedAlterBarrier
    | MySQLFamilyRejectedAlterBarrier
    | SQLiteAlterValidationBarrier
    | SQLiteExecutionModeBarrier
    | SQLiteSequenceAccessBarrier
    | UnmodeledRelationSourceBarrier
    | UnmodeledMergeEngineSourcesBarrier
    deriving (Eq, Ord, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Reference to a named catalog object protected or invalidated by a 'BarrierScope'.
data ObjectRef
    = ObjectRelation !NameRef
    | ObjectIndex !IndexRef
    | ObjectTrigger !TriggerRef
    | ObjectSequence !NameRef
    | ObjectType !Name
    | ObjectDomain !Name
    | ObjectStatistics !Name
    | ObjectSchema !Name
    | ObjectConstraint !ConstraintRef
    deriving (Eq, Ord, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Granularity at which a conservative ordering barrier restricts statement deletion or reordering.
data BarrierScope
    = GlobalScope
    | RelationScope !NameRef
    | SchemaScope !Name
    | ObjectScope !ObjectRef
    | SessionStateScope
    | SessionConfigKeyScope !Text
    | TransactionStateScope
    | UserVariableScope !Ident
    | AnyUserVariableScope
    deriving (Eq, Ord, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Ordering barrier paired with its diagnostic 'BarrierReason' and optional detail message.
data ScopedBarrier = ScopedBarrier
    { barrierScope :: !BarrierScope
    , barrierReason :: !BarrierReason
    , barrierDetail :: !(Maybe Text)
    }
    deriving (Eq, Ord, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

userVariableReadBarrier :: Maybe Ident -> ScopedBarrier
userVariableReadBarrier name =
    ScopedBarrier
        (maybe AnyUserVariableScope UserVariableScope name)
        UnsupportedExpressionBarrier
        (Just (maybe "DuckDB session variable lookup" (("user variable " <>) . identText) name))

{- | An expression may have effects even when the surrounding DDL and
its storage engine are known.
-}
routineEffectsBarrier :: ScopedBarrier
routineEffectsBarrier =
    ScopedBarrier
        GlobalScope
        UnknownStatementBarrier
        (Just "unmodeled routine or deferred expression effects")

-- | The graph cannot decide whether an explicitly requested transaction rollback ran.
possibleSqliteRollbackBarrier :: ScopedBarrier
possibleSqliteRollbackBarrier =
    ScopedBarrier
        TransactionStateScope
        UnsupportedTransactionBarrier
        ( Just
            "possible implicit SQLite transaction rollback; preserving the replay prefix for later observations"
        )

{- | Top-level MySQL-family result provenance. A statement can return
rows to the client without replacing the MariaDB FOUND_ROWS producer.
-}
data StatementResult = UnknownResult | StatementStatus | SelectResult | DmlWithQuery | DiagnosticShow
    deriving (Eq, Show)

-- | Complete static dependency facts extracted for one parsed SQL statement.
data SemanticFacts = SemanticFacts
    { factOps :: ![CatalogOp]
    , factSession :: ![SessionEffect]
    , factPreTx :: ![TxEffect]
    , factPostTx :: ![TxEffect]
    , factBarriers :: ![ScopedBarrier]
    , factReadsSessionConfig :: !Bool
    , factResult :: !StatementResult
    , factTxForbidden :: !(Maybe Text)
    , factExactColumnRefs :: ![(NameRef, Ident, [SourceColumn])]
    -- ^ Exact lint reference and scope-visible possible alternative field roots.
    }
    deriving (Eq, Show, Generic)

emptySemanticFacts :: SemanticFacts
emptySemanticFacts = SemanticFacts [] [] [] [] [] False UnknownResult Nothing []

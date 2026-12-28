-- | Core SQL schema, DDL, DML, and identifier types.
module Occam.Core.Schema (
    Ident (..),
    lowerIdent,
    Name (..),
    NameRef (..),
    nameText,
    nameLast,
    namePartsText,
    ReadMode (..),
    PredicateOrderWitness (..),
    PredicateAliasBinding (..),
    scanOrderReadCandidate,
    unconditionalScanOrderRead,
    ReadFact (..),
    RelationKind (..),
    ConstraintValidity (..),
    CheckBinding (..),
    InlineIndexKind (..),
    IndexRole (..),
    IndexSchemaPlacement (..),
    Constraint (..),
    KeyColumns (..),
    keyMembers,
    equalityMembers,
    temporalKey,
    sameKeyMembers,
    temporalConstraint,
    ColumnConflictEffect (..),
    ColumnConstraintRetention (..),
    SqliteNullPolicy (..),
    usesDeclaredConflicts,
    ForeignKey (..),
    foreignKeyChildColumns,
    foreignKeyParentColumns,
    ForeignKeyParentBinding (..),
    ReferentialAction (..),
    OnCommitAction (..),
    OnCommitClause (..),
    ColumnDef (..),
    ColumnStorageFeature (..),
    ColumnDefault (..),
    ColumnReadTiming (..),
    ColumnReadInput (..),
    PgSequenceReference (..),
    TableDef (..),
    StorageReadOrigin (..),
    CheckAlterPolicy (..),
    sqliteStorageReader,
    sqliteLiveDatabasePragma,
    sqliteLiveDatabaseSource,
    SqliteRowLayout (..),
    SqliteTableStorage (..),
    SqliteVirtualModule (..),
    QueryOutputTypeRef (..),
    QueryOutputTypeBinding (..),
    TableRollbackPolicy (..),
    tableRollbackFromTransactional,
    uncertainRowRollback,
    mysqlDefaultEngineSetting,
    TableLike (..),
    TableLikePolicy (..),
    LikeSourceCheck (..),
    tableLikeReads,
    SourceColumn (..),
    ViewColumnLineage (..),
    ViewInsertProjection (..),
    ViewDef (..),
    ViewReadEffect (..),
    DuckMacroKind (..),
    DuckMacroRef (..),
    DuckMacroCall (..),
    MaterializedViewPopulation (..),
    populationReadMode,
    IndexRef (..),
    IndexDef (..),
    IndexShape (..),
    TriggerRef (..),
    ConstraintRef (..),
    SequenceDef (..),
    SequenceOwner (..),
    TypeDef (..),
    TypePeerSource (..),
    DomainDef (..),
    StatisticsDef (..),
    SchemaDef (..),
    AlterTypeAction (..),
    AlterTypeDef (..),
    AlterDomainAction (..),
    AlterDomainDef (..),
    AlterStatisticsAction (..),
    AlterStatisticsDef (..),
    TypeRefOp (..),
    ConflictAction (..),
    UpdateScope (..),
    SqliteErrorPolicy (..),
    DeleteScope (..),
    TruncateBehavior (..),
    TruncateIdentity (..),
    MergeArm (..),
    InsertColumnOrder (..),
    mergeArmColumns,
    WriteKind (..),
    DataWrite (..),
    ExplicitWriteTargetGroup (..),
    DmlOutput (..),
    SequenceWrite (..),
    ColumnAlteration (..),
    ColumnDefaultTracking (..),
    ColumnNullabilityChange (..),
    AlterChange (..),
    ColumnAddition (..),
    ColumnPosition (..),
    AlterColumnStep (..),
    ColumnDrop (..),
    DuckColumnAddTypeCheck (..),
    AlterTable (..),
    PartitionLink (..),
    DropMode (..),
    DropObject (..),
    DropOp (..),
    RenameOp (..),
    RenameSourceRequirement (..),
    RenamePlacement (..),
    RefreshOp (..),
    DmlEvent (..),
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (..))
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (unsnoc)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

-- | Unquoted or normalized SQL identifier text.
newtype Ident = Ident {identText :: Text}
    deriving (Eq, Ord, Show)

-- | Lowercase normalized 'Ident' text for case-insensitive catalog matching.
lowerIdent :: Ident -> Text
lowerIdent = T.toLower . identText

-- | Qualified SQL object name consisting of one or more schema\/object 'Ident' parts.
newtype Name = Name {nameParts :: [Ident]}
    deriving (Eq, Ord, Show)

-- | Unqualified spelling of an object name.
nameLast :: Name -> Maybe Ident
nameLast (Name parts) = snd <$> unsnoc parts

-- | Format a 'Name' as a dot-separated string (e.g. @"schema.table"@).
nameText :: Name -> Text
nameText = T.intercalate "." . namePartsText

-- | Extract the raw 'Text' segments of a 'Name'.
namePartsText :: Name -> [Text]
namePartsText (Name parts) = map identText parts

-- | Catalog object reference paired with whether temporary-object lookup applies.
data NameRef = NameRef
    { nameRefName :: !Name
    , nameRefTemp :: !Bool
    }
    deriving (Eq, Ord, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

{- | Most alias candidates require an absent source name. DuckDB
HAVING can instead use a unique aggregate output alias when the
same-named input is not grouped, outside aggregate arguments
where the input column remains visible.
-}
data PredicateAliasBinding
    = AliasRequiresNoSourceColumn
    | AliasOfDuckHavingOutsideGrouping
    deriving (Eq, Ord, Show)

-- | Which late-bound fact can make the row predicate observe source order.
data PredicateOrderWitness
    = StoredPredicateColumn !Ident
    | StoredPredicateAlias !Ident !Ident !PredicateAliasBinding
    | PredicateOrderAlias !Ident !PredicateAliasBinding
    deriving (Eq, Ord, Show)

-- | Kind of table read performed by a statement, determining whether data writes or only schema\/cardinality affect it.
data ReadMode
    = ReadData
    | ReadSchema
    | ReadRowCount
    | ReadRowExistence
    | -- | The consumer can observe the physical scan order of matching rows.
      ReadScanOrder
    | -- | A row predicate can observe the physical scan order.
      ReadScanOrderForPredicate
    | -- | Eager evaluation can fail in a different input order, even without a projected value.
      ReadScanOrderForEvaluation
    | {- | The sort compares these raw values; a bound column may have
      unequal oracle representations for values that compare equal.
      -}
      ReadScanOrderIfStoragePeers ![Ident]
    | -- | A bound stored value or output alias can make a row predicate order-sensitive.
      ReadScanOrderIfPredicateWitnesses ![PredicateOrderWitness]
    | ReadPositionalInput
    | -- | SQLite first resolves an invoked table name, then checks whether it is callable.
      ReadSqliteTableCall
    | ReadMySQLTableAccess
    | ReadMariaDBSystemTime
    | -- | All declared primary and unique keys can arbitrate a conflict.
      ReadUniqueConflictKeys
    | -- | SQLite also checks implicit rowid keys.
      ReadSQLiteConflictKeys
    | -- | Read the row inputs of explicit SET column = DEFAULT assignments.
      ReadColumnDefaults
    deriving (Eq, Ord, Show)

scanOrderReadCandidate :: ReadMode -> Bool
scanOrderReadCandidate ReadScanOrderIfStoragePeers {} = True
scanOrderReadCandidate ReadScanOrderIfPredicateWitnesses {} = True
scanOrderReadCandidate mode = unconditionalScanOrderRead mode

unconditionalScanOrderRead :: ReadMode -> Bool
unconditionalScanOrderRead ReadScanOrder = True
unconditionalScanOrderRead ReadScanOrderForPredicate = True
unconditionalScanOrderRead ReadScanOrderForEvaluation = True
unconditionalScanOrderRead _ = False

-- | Relation read observation produced during statement semantic analysis.
data ReadFact = ReadFact
    { readSource :: !NameRef
    , readMode :: !ReadMode
    , readColumns :: ![Ident]
    , readOnly :: !Bool
    -- ^ PostgreSQL @ONLY@: skip partition/inheritance children.
    }
    deriving (Eq, Ord, Show)

-- | Storage\/definition class of a catalog relation.
data RelationKind = TableRelation | ViewRelation | MaterializedViewRelation
    deriving (Eq, Ord, Show)

-- | Validation status of a table constraint (PostgreSQL @NOT VALID@ vs enforced).
data ConstraintValidity = ConstraintValid | ConstraintNotValid
    deriving (Eq, Ord, Show)

{- | Unique keys probe old rows. A nonunique index can still reject a
write while computing an expression, unlike a plain column index.
-}
data InlineIndexKind = IndexNonUnique !IndexShape | IndexUnique
    deriving (Eq, Show)

-- | Role distinguishing primary-key backing indexes from secondary indexes.
data IndexRole = SecondaryIndex | PrimaryIndex
    deriving (Eq, Ord, Show)

-- | Dialect rule governing which schema houses a newly created or renamed index.
data IndexSchemaPlacement = IndexTableSchema | IndexCurrentSchema
    deriving (Eq, Ord, Show)

{- | SQLite discards inline checks with the declaring column. DuckDB
instead uses the complete set of bound physical input columns.
-}
data CheckBinding = TableCheck | SQLiteColumnCheck !Ident | DuckDBBoundCheck
    deriving (Eq, Show)

{- | Equality members and a temporal final range member have distinct roles.
Map or inspect all members for ownership; use equalityMembers for proofs
that require an ordinary unique tuple.
-}
data KeyColumns a
    = EqualityColumns ![a]
    | TemporalColumns ![a] !a
    deriving (Eq, Ord, Show, Functor, Foldable, Traversable)

keyMembers :: KeyColumns a -> [a]
keyMembers = toList

equalityMembers :: KeyColumns a -> Maybe [a]
equalityMembers (EqualityColumns columns) = Just columns
equalityMembers TemporalColumns {} = Nothing

temporalKey :: KeyColumns a -> Bool
temporalKey TemporalColumns {} = True
temporalKey EqualityColumns {} = False

{- | Constraint support may ignore equality-member ordering, but must
preserve the distinguished range member and the kind of comparison.
-}
sameKeyMembers :: (Ord a) => KeyColumns a -> KeyColumns a -> Bool
sameKeyMembers (EqualityColumns left) (EqualityColumns right) = Set.fromList left == Set.fromList right
sameKeyMembers (TemporalColumns left period) (TemporalColumns right period') =
    period == period' && Set.fromList left == Set.fromList right
sameKeyMembers _ _ = False

-- | A table constraint definition modeled for column and foreign-key coupling.
data Constraint
    = PrimaryKeyConstraint !(Maybe Ident) !(KeyColumns Ident)
    | UniqueConstraint !(Maybe Ident) !(KeyColumns Ident)
    | ForeignKeyConstraint !ForeignKey
    | CheckConstraint !(Maybe Ident) ![Ident] !ConstraintValidity !(Set ColumnReadInput) !CheckBinding
    | IndexConstraint !(Maybe Ident) ![Ident] !InlineIndexKind
    | UsingIndexConstraint !(Maybe Ident) !Ident !IndexRole !IndexSchemaPlacement
    | ColumnConflictConstraint !(Maybe Ident) !Ident !ColumnConflictEffect
    | NamedColumnConstraint !Ident !Ident !ColumnConstraintRetention
    | OtherConstraint !(Maybe Ident)
    deriving (Eq, Show)

temporalConstraint :: Constraint -> Bool
temporalConstraint (PrimaryKeyConstraint _ columns) = temporalKey columns
temporalConstraint (UniqueConstraint _ columns) = temporalKey columns
temporalConstraint (ForeignKeyConstraint fk) = temporalKey (foreignKeyChildKey fk)
temporalConstraint _ = False

-- | Whether SQLite DROP CONSTRAINT may remove a named non-key column declaration.
data ColumnConstraintRetention = DroppableColumnConstraint | FixedColumnConstraint
    deriving (Eq, Show)

-- | NOT NULL ... REPLACE substitutes a default, never deletes a row.
data SqliteNullPolicy = SkipNull | ReplaceNull | RejectNull !SqliteErrorPolicy
    deriving (Eq, Show)

data ColumnConflictEffect = OnNull !SqliteNullPolicy | SkipDuplicate | ReplaceDuplicate
    deriving (Eq, Show)

-- | Foreign-key relationship linking child columns on a table to parent columns.
data ForeignKey = ForeignKey
    { foreignKeyName :: !(Maybe Ident)
    , foreignKeyChildKey :: !(KeyColumns Ident)
    , foreignKeyInline :: !Bool
    -- ^ A SQLite REFERENCES clause on a column disappears with that column.
    , foreignKeyParent :: !NameRef
    , foreignKeyParentBinding :: !ForeignKeyParentBinding
    , foreignKeyParentKey :: !(Maybe (KeyColumns Ident))
    , foreignKeyOnDelete :: !ReferentialAction
    , foreignKeyOnUpdate :: !ReferentialAction
    , foreignKeyNotValid :: !Bool
    , foreignKeyDeferrable :: !Bool
    , foreignKeyInitiallyDeferred :: !Bool
    }
    deriving (Eq, Show)

-- All column references participate in catalog lifetime and column reads.
foreignKeyChildColumns :: ForeignKey -> [Ident]
foreignKeyChildColumns = keyMembers . foreignKeyChildKey

foreignKeyParentColumns :: ForeignKey -> [Ident]
foreignKeyParentColumns = maybe [] keyMembers . foreignKeyParentKey

-- | Whether a parent uses name lookup or is bound when the constraint is installed.
data ForeignKeyParentBinding
    = ParentByName
    | BindParentAtDefinition
    | BoundParent !NameRef
    | UnresolvedBoundParent
    deriving (Eq, Show)

-- | Referential integrity action for @ON DELETE@ \/ @ON UPDATE@ foreign-key clauses.
data ReferentialAction = NoAction | Restrict | Cascade | SetNull | SetDefault
    deriving (Eq, Ord, Show)

-- | Temporary-table end-of-transaction lifecycle behavior (@ON COMMIT@).
data OnCommitAction = OnCommitDeleteRows | OnCommitDrop
    deriving (Eq, Ord, Show)

{- | A written clause still needs a temporary owner even when PRESERVE ROWS
requests no action. Some declarations cannot acquire that owner by lookup.
-}
data OnCommitClause = OnCommitClause
    { onCommitAction :: !(Maybe OnCommitAction)
    , onCommitAllowsTempOwner :: !Bool
    }
    deriving (Eq, Show)

{- | Unlike a value expression, a sequence-backed default can change
later allocations even when the affected rows no longer exist.
-}
data PgSequenceReference = PgRegclassReference | PgInferredReference | PgTextReference
    deriving (Eq, Show)

data ColumnReadTiming = OnInsert | OnRead deriving (Eq, Ord, Show)

data ColumnReadInput = LocalColumn !Ident | StoredObservation !ViewReadEffect
    deriving (Eq, Ord, Show)

data ColumnDefault
    = NoColumnDefault
    | ValueDefault
    | BoundSequenceDefault !NameRef
    | PgSequenceDefault !PgSequenceReference !NameRef
    | DuckMacroDefault ![DuckMacroCall]
    | StoredReadDefault !ColumnReadTiming !(Set ColumnReadInput)
    | LateMariaSequenceDefault !NameRef
    | OwnedSequenceDefault
    | AutoIncrementDefault
    deriving (Eq, Show)

{- | Directly known behavior of a stored column. No fact is inferred
for an unbound, derived, or otherwise unknown type.
-}
data ColumnStorageFeature
    = ReinsertOnColumnUpdate
    | AutoUpdateOnRowChange
    | SortPeersCanDifferInResult
    | SortPeersCanDifferInSqliteStrictTable
    deriving (Eq, Ord, Show)

-- | Normalized column metadata tracked inside the catalog.
data ColumnDef = ColumnDef
    { columnName :: !Ident
    , columnNotNull :: !Bool
    -- ^ Known non-null stored values, not necessarily a syntactic NOT NULL clause.
    , columnDefault :: !ColumnDefault
    , columnGenerated :: !Bool
    , columnValueInputs :: ![Ident]
    {- ^ Local references in a generated expression or, on a nongenerated
    column, a row-dependent DEFAULT expression.
    -}
    , columnStorageFeatures :: ![ColumnStorageFeature]
    }
    deriving (Eq, Show)

-- | Which parts of a table a transaction snapshot can restore.
data TableRollbackPolicy
    = RollbackDefinitionAndRows
    | RollbackDefinitionKeepRows
    | KeepDefinitionRollbackRows
    | KeepDefinitionAndRows
    | RollbackDefinitionMaybeRows
    | KeepDefinitionMaybeRows
    deriving (Eq, Show)

tableRollbackFromTransactional :: Bool -> TableRollbackPolicy
tableRollbackFromTransactional True = RollbackDefinitionAndRows
tableRollbackFromTransactional False = KeepDefinitionAndRows

-- A rejected conversion leaves the original engine in place.
uncertainRowRollback :: Bool -> TableRollbackPolicy
uncertainRowRollback temporary = if temporary then KeepDefinitionMaybeRows else RollbackDefinitionMaybeRows

mysqlDefaultEngineSetting :: Bool -> Text
mysqlDefaultEngineSetting temporary = if temporary then "default_tmp_storage_engine" else "default_storage_engine"

{- | A SQLite ordinary table's storage key. The alias or WITHOUT ROWID
key names come from the existing primary-key constraints.
-}
data SqliteRowLayout
    = SqliteRowidTable
    | SqliteRowidAliasTable
    | SqliteWithoutRowidTable
    deriving (Eq, Show)

-- | Known storage options of an ordinary SQLite table.
data SqliteTableStorage = SqliteTableStorage
    { sqliteStorageRowLayout :: !SqliteRowLayout
    , sqliteStorageStrict :: !Bool
    }
    deriving (Eq, Show)

-- | A module can look up another relation when reading its rows.
data SqliteVirtualModule = SqliteVirtualModule | SqliteVirtualBacking !NameRef
    deriving (Eq, Ord, Show)

-- | Normalized table creation metadata extracted from @CREATE TABLE@ or @SELECT ... INTO@.
data TableDef = TableDef
    { tableName :: !Name
    , tableTemporary :: !Bool
    , tableRollbackPolicy :: !(Maybe TableRollbackPolicy)
    -- ^ Nothing binds the MySQL-family session engine at CREATE time.
    , tableColumns :: ![ColumnDef]
    , tableConstraints :: ![Constraint]
    -- ^ Table and inline constraints in declaration order, including foreign keys.
    , tableSources :: ![ReadFact]
    , tableFromQuery :: !Bool
    -- ^ CTAS or SELECT INTO may produce rows even without a FROM clause.
    , tableQueryTypeReferences :: ![QueryOutputTypeBinding]
    -- ^ Proven inputs of materialized output types, paired with names when known.
    , tableLike :: ![TableLike]
    , tablePartitionParent :: !(Maybe NameRef)
    -- ^ PostgreSQL @PARTITION OF@ parent.
    , tableInheritParents :: ![NameRef]
    -- ^ PostgreSQL @INHERITS@ parents.
    , tableOnCommit :: !(Maybe OnCommitClause)
    , tableIfNotExists :: !Bool
    , tableOrReplace :: !Bool
    , tableSqliteStorage :: !(Maybe SqliteTableStorage)
    , tableSqliteVirtualModule :: !(Maybe SqliteVirtualModule)
    , tableStorageReadOrigin :: !(Maybe StorageReadOrigin)
    , tableCheckAlterPolicy :: !(Maybe CheckAlterPolicy)
    , tableWritesMayChangeLayout :: !Bool
    -- ^ Writes may persist physical schema metadata independently of row rollback.
    , tableKeyColumns :: !(Set Ident)
    -- ^ ClickHouse @ORDER BY@ / @PRIMARY KEY@ / @PARTITION BY@ / @SAMPLE BY@ columns.
    }
    deriving (Eq, Show)

{- | Storage dependencies are bound when the table is created. For an
inherited engine only proven isolated storage can exclude live catalog reads.
-}
data StorageReadOrigin = LocalStoredRows | CatalogStoredRows | InheritedStorage !NameRef
    deriving (Eq, Show)

-- | Engine support for changing CHECK definitions, when proven by the written engine.
data CheckAlterPolicy = CheckAlterAllowed | CheckAlterForbidden | CheckAlterUnknown
    deriving (Eq, Show)

-- | An eponymous SQLite module whose rows are backed by the live database.
sqliteStorageReader :: Ident -> Bool
sqliteStorageReader (Ident name) = name == "dbstat"

-- The table-valued database observers are eponymous-only, unlike dbstat:
-- they cannot be used in CREATE VIRTUAL TABLE ... USING.
sqliteLiveDatabasePragma :: Text -> Bool
sqliteLiveDatabasePragma name =
    name
        `elem` [ "foreign_key_check"
               , "integrity_check"
               , "quick_check"
               , "page_count"
               , "freelist_count"
               , "schema_version"
               ]

sqliteLiveDatabaseSource :: Ident -> Bool
sqliteLiveDatabaseSource ident@(Ident name) =
    sqliteStorageReader ident || maybe False sqliteLiveDatabasePragma (T.stripPrefix "pragma_" name)

-- | Storage type inputs we can identify without inferring expression types.
data QueryOutputTypeRef
    = QueryCastType !Name
    | QueryColumnType !SourceColumn
    | QueryWholeColumnTypes !NameRef
    | -- | A bare name equal to the sole table's alias may denote its row.
      QueryRowOrColumnType !SourceColumn
    deriving (Eq, Ord, Show)

{- | The output names are either known, preserved from an entire source,
or unavailable (for example, a positional alias list over a star).
-}
data QueryOutputTypeBinding
    = NamedQueryOutput !Ident ![QueryOutputTypeRef]
    | CopyQueryColumnNames !NameRef
    | UnnamedQueryOutputs ![QueryOutputTypeRef]
    deriving (Eq, Show)

-- | A schema-copy clause in declaration order. It is not a live source link.
data TableLike = TableLike
    { likeSource :: !NameRef
    , likePolicy :: !TableLikePolicy
    }
    deriving (Eq, Show)

data TableLikePolicy
    = LikeDependencyOnly
    | LikeStoredReadSnapshot
    | LikeColumnSnapshot
    | LikeKeySnapshot !LikeSourceCheck
    | LikeOpaqueSnapshot
    deriving (Eq, Show)

-- | Whether an existing IF NOT EXISTS target bypasses source validation.
data LikeSourceCheck = CheckLikeSourceFirst | CheckLikeSourceOnCreate
    deriving (Eq, Show)

tableLikeReads :: TableDef -> [ReadFact]
tableLikeReads = map (\clause -> ReadFact (likeSource clause) ReadSchema [] True) . tableLike

-- | Single qualified source column referenced in a view output expression.
data SourceColumn
    = SourceColumn
        { sourceColumnRelation :: !NameRef
        , sourceColumnName :: !Ident
        }
    | -- | A possible STRUCT root or built-in shadow, not a definite input column.
      FieldCandidate
        { sourceColumnRelation :: !NameRef
        , sourceColumnName :: !Ident
        }
    deriving (Eq, Ord, Show)

-- | Column-level lineage mapping an output view column to its upstream source columns.
data ViewColumnLineage = ViewColumnLineage
    { lineageColumn :: !Ident
    , lineageSources :: !(Maybe [SourceColumn])
    }
    deriving (Eq, Show)

-- | Whether a PostgreSQL materialized view can be scanned, regardless of row count.
data MaterializedViewPopulation = ViewPopulated | ViewUnpopulated
    deriving (Eq, Show)

populationReadMode :: MaterializedViewPopulation -> ReadMode
populationReadMode ViewPopulated = ReadData
populationReadMode ViewUnpopulated = ReadSchema

-- Scalar and table macros have separate DuckDB namespaces.
data DuckMacroKind = ScalarMacro | TableMacro
    deriving (Eq, Ord, Show)

data DuckMacroRef = DuckMacroRef !DuckMacroKind !NameRef
    deriving (Eq, Ord, Show)

{- | Known builtin inputs when no visible macro shadows the call.
Nothing leaves an unresolved call opaque.
-}
data DuckMacroCall = DuckMacroCall !DuckMacroRef !(Maybe [NameRef])
    deriving (Eq, Ord, Show)

-- | Observations replayed when binding or evaluating stored queries and macros.
data ViewReadEffect
    = SamplePhysicalOrder
    | ObserveLiveCatalog
    | ObserveStoredRelation !ReadFact
    | ExpandDuckMacro !DuckMacroCall
    | ReadDuckVariable !(Maybe Ident)
    | ReadDuckSequence !NameRef
    | WriteStoredSequence !SequenceWrite
    deriving (Eq, Ord, Show)

{- | An item of an automatically updatable PostgreSQL view.
A scalar item has an optional output name and an optional writable source column.
Expand stars at CREATE VIEW, before subsequent schema changes.
-}
data ViewInsertProjection = ProjectStar | ProjectColumn !(Maybe Ident) !(Maybe Ident)
    deriving (Eq, Show)

-- | Normalized view or materialized-view metadata including sources and output lineage.
data ViewDef = ViewDef
    { viewName :: !Name
    , viewTemporary :: !Bool
    , viewMaterialized :: !Bool
    , viewPopulation :: !(Maybe MaterializedViewPopulation)
    -- ^ Present only for PostgreSQL materialized views.
    , viewDeferredSequenceEffects :: !Bool
    -- ^ A schema-only definition binds sequence calls whose evaluation is deferred.
    , viewTypeReferences :: ![Name]
    -- ^ Names used by type references in the stored query.
    , viewOutputTypeReferences :: ![QueryOutputTypeBinding]
    -- ^ Storage type inputs, separate from the types used to bind the query.
    , viewReadEffects :: !(Set ViewReadEffect)
    , viewColumns :: ![Ident]
    , viewSources :: ![ReadFact]
    , viewFieldCandidates :: ![SourceColumn]
    -- ^ Deferred alternatives for reads that cannot use output lineage.
    , viewIfNotExists :: !Bool
    , viewOrReplace :: !Bool
    , viewCountsRows :: !Bool
    , viewHasConstantRowProjection :: !Bool
    -- ^ An unconditional row count needs the relation, not every column.
    , viewColumnLineage :: ![ViewColumnLineage]
    , viewInsertProjection :: !(Maybe [ViewInsertProjection])
    , viewConditionColumns :: ![SourceColumn]
    }
    deriving (Eq, Show)

-- | Catalog reference to a standalone named index or table-scoped index.
data IndexRef
    = NamedIndex !Name
    | TableIndex !NameRef !Ident
    deriving (Eq, Ord, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

{- | Only plain keys are directly editable. Computed keys can still have
a complete set of column inputs for statement-level dependencies.
-}
data IndexShape = PlainIndex | ComputedIndex | OpaqueIndex
    deriving (Eq, Show)

-- | Metadata extracted from @CREATE INDEX@ or inline index declarations.
data IndexDef = IndexDef
    { indexRef :: !IndexRef
    , indexTable :: !NameRef
    , indexColumns :: ![Ident]
    , indexUnique :: !Bool
    , indexShape :: !IndexShape
    , indexIfNotExists :: !Bool
    , indexPreserveOnDuplicate :: !Bool
    , indexSchemaPlacement :: !IndexSchemaPlacement
    }
    deriving (Eq, Show)

-- | Catalog reference to a standalone named trigger or table-scoped trigger.
data TriggerRef
    = NamedTrigger !Name
    | TableTrigger !NameRef !Ident
    deriving (Eq, Ord, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Target table and constraint name for @DROP CONSTRAINT@ or @ALTER TABLE@.
data ConstraintRef = ConstraintRef
    { constraintTable :: !NameRef
    , constraintRefName :: !Ident
    }
    deriving (Eq, Ord, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

{- | SQLite error handling can undo a statement, keep its successful prefix,
or undo its transaction. These distinguish requested behavior, not success.
-}
data SqliteErrorPolicy = SqliteAbort | SqliteFail | SqliteRollback
    deriving (Eq, Ord, Show)

-- | Scope and conflict behavior of an @UPDATE@ statement.
data UpdateScope
    = UpdateAllRows
    | UpdateFilteredRows
    | -- | Rows can be skipped after evaluating SQLite constraints.
      UpdateSqliteIgnoreRows
    | UpdateSqliteReplaceRows
    | UpdateSqliteErrorRows !SqliteErrorPolicy
    | -- | SQLite UPSERT's DO UPDATE arm always uses ABORT.
      UpdateSqliteUpsertRows
    deriving (Eq, Ord, Show)

-- | Scope and origin of a deletion.
data DeleteScope
    = DeleteAllRows
    | DeleteFilteredRows
    | -- | Possible implicit delete before REPLACE inserts a row.
      DeleteReplaceConflictRows
    deriving (Eq, Ord, Show)

-- | Restrict vs cascade dependency behavior on @TRUNCATE@.
data TruncateBehavior = TruncateRestrict | TruncateCascade
    deriving (Eq, Ord, Show)

-- | Sequence identity handling on @TRUNCATE@ (@CONTINUE IDENTITY@ vs @RESTART IDENTITY@).
data TruncateIdentity = ContinueIdentity | RestartIdentity
    deriving (Eq, Ord, Show)

-- | Normalized DML operation referenced inside trigger bodies and write facts.
data DmlEvent
    = DmlInsert !NameRef ![Ident] !ConflictAction
    | DmlUpdate !NameRef ![Ident] !UpdateScope
    | DmlMerge !NameRef ![MergeArm Ident]
    | DmlDelete !NameRef !DeleteScope
    | DmlTruncate !NameRef !TruncateBehavior
    deriving (Eq, Show)

-- | Explicit ownership declared by PostgreSQL @CREATE SEQUENCE ... OWNED BY@.
data SequenceOwner
    = SequenceOwnerNone
    | SequenceOwnerColumn !NameRef !Ident
    | SequenceOwnerUnknown
    deriving (Eq, Show)

-- | Metadata extracted from @CREATE [TEMP] SEQUENCE@.
data SequenceDef = SequenceDef
    { sequenceName :: !Name
    , sequenceTemporary :: !Bool
    , sequenceTransactional :: !Bool
    , sequenceIfNotExists :: !Bool
    , sequenceOrReplace :: !Bool
    , sequenceOwner :: !SequenceOwner
    }
    deriving (Eq, Show)

-- | Comparison-peer evidence from a written DuckDB storage type alias.
data TypePeerSource = BuiltinAliasPeers | BoundAliasPeers
    deriving (Eq, Show)

-- | Wrapper naming a user-defined SQL type declared by @CREATE TYPE@ \/ @CREATE DOMAIN@.
data TypeDef = TypeDef
    { typeName :: !Name
    , typeTemporary :: !Bool
    , typeOrReplace :: !Bool
    , typeIfNotExists :: !Bool
    , typeReferencedTypes :: ![Name]
    , typePeerSource :: !(Maybe TypePeerSource)
    , typeSources :: ![ReadFact]
    }
    deriving (Eq, Show)

-- | Metadata extracted from @CREATE DOMAIN@.
data DomainDef = DomainDef
    { domainName :: !Name
    , domainBaseType :: !Name
    , domainReferencedTypes :: ![Name]
    }
    deriving (Eq, Show)

-- | Metadata extracted from @CREATE STATISTICS@.
data StatisticsDef = StatisticsDef
    { statsName :: !Name
    , statsTable :: !NameRef
    , statsColumns :: ![Ident]
    , statsIfNotExists :: !Bool
    }
    deriving (Eq, Show)

-- | Metadata-altering action on a named type via @ALTER TYPE@.
data AlterTypeAction
    = AlterTypeAddValue
    | AlterTypeRenameValue
    | AlterTypeAddAttribute !Ident !(Maybe Name)
    | AlterTypeDropAttribute !Ident !DropMode
    | AlterTypeAlterAttribute !Ident !(Maybe Name)
    | AlterTypeRenameAttribute !Ident !Ident
    | AlterTypeRename !Ident
    | AlterTypeSetSchema !Name
    | AlterTypeOwnerTo
    | AlterTypeSetProperty
    deriving (Eq, Show)

-- | Catalog operation payload for @ALTER TYPE@.
data AlterTypeDef = AlterTypeDef
    { alterTypeTarget :: !Name
    , alterTypeAction :: !AlterTypeAction
    }
    deriving (Eq, Show)

-- | Metadata-altering action on a domain via @ALTER DOMAIN@.
data AlterDomainAction
    = AlterDomainSetDefault
    | AlterDomainDropDefault
    | AlterDomainSetNotNull
    | AlterDomainDropNotNull
    | AlterDomainAddConstraint
    | AlterDomainDropConstraint !Ident !DropMode !Bool
    | AlterDomainRenameConstraint !Ident !Ident
    | AlterDomainValidateConstraint
    | AlterDomainRename !Ident
    | AlterDomainSetSchema !Name
    | AlterDomainOwnerTo
    deriving (Eq, Show)

-- | Catalog operation payload for @ALTER DOMAIN@.
data AlterDomainDef = AlterDomainDef
    { alterDomainTarget :: !Name
    , alterDomainAction :: !AlterDomainAction
    }
    deriving (Eq, Show)

-- | Metadata-altering action on an extended statistics object via @ALTER STATISTICS@.
data AlterStatisticsAction
    = AlterStatisticsSetStatistics !(Maybe Int)
    | AlterStatisticsRename !Ident
    | AlterStatisticsSetSchema !Name
    | AlterStatisticsOwnerTo
    deriving (Eq, Show)

-- | Catalog operation payload for @ALTER STATISTICS@.
data AlterStatisticsDef = AlterStatisticsDef
    { alterStatsTarget :: !Name
    , alterStatsIfExists :: !Bool
    , alterStatsAction :: !AlterStatisticsAction
    }
    deriving (Eq, Show)

-- | Type or domain reference attached to a relation column or expression.
data TypeRefOp = TypeRefOp
    { typeRefName :: !Name
    , typeRefOwner :: !(Maybe NameRef)
    , typeRefColumn :: !(Maybe Ident)
    , typeRefIncludeInherited :: !Bool
    -- ^ A recursive PostgreSQL ALTER can change this type in descendants.
    }
    deriving (Eq, Ord, Show)

-- | Metadata from @CREATE SCHEMA@ or a database definition with schema scope.
data SchemaDef = SchemaDef
    { schemaName :: !Name
    , schemaIfNotExists :: !Bool
    , schemaOrReplace :: !Bool
    }
    deriving (Eq, Show)

-- | Conflict-handling policy on @INSERT@ or SQLite\/MySQL @REPLACE@ \/ @ON CONFLICT@.
data ConflictAction
    = ConflictError
    | ConflictIgnore
    | ConflictReplace
    | ConflictUpdate
    | {- | SQLite OR IGNORE inherits into trigger bodies; a targetless
      DO NOTHING also catches all duplicate keys but does not inherit.
      -}
      ConflictExplicitIgnore
    | ConflictTargetlessIgnore
    | ConflictExplicitUpdate
    | ConflictExplicitError
    | ConflictExplicitFail
    | ConflictExplicitRollback
    deriving (Eq, Ord, Show)

-- | Binding order shared by DuckDB INSERT and implicit MERGE actions.
data InsertColumnOrder = InsertByName | InsertByPosition
    deriving (Eq, Show)

{- | Possible mutations, not a guessed choice of which MERGE arm runs.
Omitted insert columns (including DEFAULT VALUES) are still an insert.
-}
data MergeArm col
    = MergeAdds ![col]
    | MergeSets ![col]
    | MergeSetsPosition !Int
    | MergeAddsPosition !Int
    | MergeAddsFrom !InsertColumnOrder !(Maybe NameRef)
    | MergeSetsFrom !InsertColumnOrder !(Maybe NameRef)
    | MergeRemoves
    deriving (Eq, Show, Functor, Foldable)

-- | Preserve the flat, first-seen column order for existing write consumers.
mergeArmColumns :: [MergeArm Ident] -> [Ident]
mergeArmColumns = nubOrd . concatMap toList

-- | Classification of a table data write (@INSERT@, @UPDATE@, @DELETE@, @MERGE@, @TRUNCATE@).
data WriteKind
    = InsertWrite !ConflictAction
    | UpdateWrite !UpdateScope
    | DeleteWrite !DeleteScope
    | MergeWrite ![MergeArm Ident]
    | TruncateWrite !TruncateBehavior !TruncateIdentity
    deriving (Eq, Show)

{- | An explicit SQLite OR action overrides the declared rule. An UPSERT
arm, by contrast, may leave a different uniqueness or NOT NULL constraint unhandled.
-}
usesDeclaredConflicts :: WriteKind -> Bool
usesDeclaredConflicts (InsertWrite action) =
    action
        `elem` [ConflictError, ConflictUpdate, ConflictIgnore, ConflictTargetlessIgnore, ConflictExplicitUpdate]
usesDeclaredConflicts (UpdateWrite scope) = scope `elem` [UpdateAllRows, UpdateFilteredRows]
usesDeclaredConflicts _ = False

-- | Whether a write requests a row result through RETURNING.
data DmlOutput = NoDmlOutput | DmlReturning
    deriving (Eq, Show)

{- | Written binding groups, not inferred columns from a possible write.
A conflict group exists even for ON CONFLICT DO NOTHING. Its named
arbiters are read bindings, not writable target columns.
-}
data ExplicitWriteTargetGroup
    = ExplicitTargetColumns ![Ident]
    | -- | Authored assignment targets, then plain named arbiter reads.
      ConflictColumns ![Ident] ![Ident]
    deriving (Eq, Show)

-- | Full DML write fact including target relation, written columns, and embedded read facts.
data DataWrite = DataWrite
    { dataWriteTarget :: !NameRef
    , dataWriteKind :: !WriteKind
    , dataWriteColumns :: ![Ident]
    , dataWriteUnqualifiedColumns :: ![Ident]
    , dataWriteExplicitTargetGroups :: ![ExplicitWriteTargetGroup]
    {- ^ Explicit target names per binding group. Do not infer them from
    input projections or synthetic write phases, or combine groups.
    -}
    , dataWriteReads :: ![ReadFact]
    , dataWriteOnly :: !Bool
    -- ^ PostgreSQL @ONLY@ on the target: skip routing into children.
    , dataWriteOutput :: !DmlOutput
    }
    deriving (Eq, Show)

-- | Sequence state mutation incurred by sequence manipulation calls or DDL.
data SequenceWrite = SequenceWrite
    { sequenceWriteTarget :: !NameRef
    , sequenceWriteTransactional :: !Bool
    }
    deriving (Eq, Ord, Show)

-- | Whether this path already models replacement of default lineage.
data ColumnDefaultTracking
    = TrackDefaultChange
    | PossiblePgDefaultChange
    | DropPgDefault
    | DropDuckDefault
    | UntrackedDefaultChange
    | BindSequenceDefault !NameRef
    | BindMacroDefault ![DuckMacroCall]
    | BindLateMariaDefault !NameRef
    | BindPgDefault !PgSequenceReference !NameRef
    deriving (Eq, Show)

data ColumnNullabilityChange = SetColumnNotNull | SetSqliteNotNull !SqliteNullPolicy | DropColumnNotNull
    deriving (Eq, Show)

-- | Which parts of the column definition an ALTER replaces.
data ColumnAlteration
    = -- | Direct features and a written DuckDB alias to bind at the mutation.
      ReplaceColumnType ![ColumnStorageFeature] !(Maybe Name)
    | ReplaceColumnDefault !ColumnDefaultTracking
    | ChangeColumnNullability !ColumnNullabilityChange
    | AddColumnIdentity
    | SetColumnStatistics !(Maybe Int)
    | ReplaceColumnDefinition !ColumnDef
    | OtherColumnAlteration
    deriving (Eq, Show)

{- | Before skipping an existing column, DuckDB first binds the declared
type. A simple built-in or a uniquely bound alias can satisfy that check.
-}
data DuckColumnAddTypeCheck = DuckAddBuiltinType | DuckAddBoundType !Name
    deriving (Eq, Show)

-- | Column placement clause on @ADD@, @MODIFY@, or @CHANGE COLUMN@.
data ColumnPosition
    = ColumnFirst
    | ColumnAfter !Ident
    deriving (Eq, Ord, Show)

{- | Ordered column-level action within an @ALTER TABLE@ statement.
Preserves statement order and @CHANGE@\/@RENAME@ target names alongside
normalized 'AlterChange' values and separate 'RenameOp' operations.
-}
data AlterColumnStep
    = AlterStepAdd !Ident !(Maybe ColumnPosition) !Bool
    | AlterStepDrop !Ident !Bool
    | AlterStepModify !Ident !(Maybe ColumnPosition)
    | AlterStepChange !Ident !Ident !(Maybe ColumnPosition)
    | AlterStepRename !Ident !Ident
    | AlterStepOther
    deriving (Eq, Show)

-- | The written declaration, constraints and conditionality of a column addition.
data ColumnAddition = ColumnAddition
    { columnAdditionDefinition :: !ColumnDef
    , columnAdditionConstraints :: ![Constraint]
    , columnAdditionAlias :: !(Maybe Name)
    -- ^ A written DuckDB alias can be bound for an unconditional addition.
    , columnAdditionIfNotExists :: !Bool
    , columnAdditionPosition :: !(Maybe ColumnPosition)
    -- ^ Optional @FIRST@ \/ @AFTER col@ placement clause.
    , columnAdditionDuckSkipCheck :: !(Maybe DuckColumnAddTypeCheck)
    -- ^ Nothing leaves DuckDB's early validation unproven.
    }
    deriving (Eq, Show)

-- | A column drop's own IF EXISTS is separate from ALTER TABLE IF EXISTS.
data ColumnDrop = ColumnDrop
    { columnDropName :: !Ident
    , columnDropMode :: !DropMode
    , columnDropIfExists :: !Bool
    }
    deriving (Eq, Show)

-- | Individual catalog mutation inside an @ALTER TABLE@ statement.
data AlterChange
    = AddColumn !ColumnAddition
    | DropColumn !ColumnDrop
    | AddConstraint !Constraint
    | -- | Name, behavior, and IF EXISTS.
      DropConstraint !Ident !DropMode !Bool
    | RenameConstraint !Ident !Ident
    | ValidateConstraint !Ident
    | DropIndexChange !Ident
    | -- | Column name, action detail, referenced columns, placement clause, catalog effect.
      AlterColumn !Ident !Text ![Ident] !(Maybe ColumnPosition) !ColumnAlteration
    | AlterStorageEngine
    | OtherChange !Text
    deriving (Eq, Show)

-- | Parsed @ALTER TABLE@ action list targeting a single relation.
data AlterTable = AlterTable
    { alterTableTarget :: !NameRef
    , alterTableRequiredKind :: !(Maybe RelationKind)
    -- ^ ALTER VIEW requires a view; ALTER TABLE may also alter a view.
    , alterTableOnly :: !Bool
    , alterTableIfExists :: !Bool
    , alterTableChanges :: ![AlterChange]
    , alterTableColumnPlan :: ![AlterColumnStep]
    -- ^ Statement-ordered column actions for MySQL-family planning.
    }
    deriving (Eq, Show)

{- | Parent/child routing link for partitions and table inheritance.
| Partition attachment edge connecting a partitioned parent and partition child table.
-}
data PartitionLink = PartitionLink
    { linkParent :: !NameRef
    , linkChild :: !NameRef
    , linkIfExists :: !Bool
    }
    deriving (Eq, Show)

-- | Dependency-drop policy (@RESTRICT@ vs @CASCADE@).
data DropMode = DropRestrict | DropCascade
    deriving (Eq, Ord, Show)

-- | Target catalog object named in a @DROP@ statement.
data DropObject
    = DropRelation !NameRef !RelationKind
    | DropIndex !IndexRef
    | DropTrigger !TriggerRef
    | DropSequence !NameRef
    | DropType !Name
    | DropDomain !Name
    | DropStatistics !Name
    | DropSchema !Name
    | DropDatabase !Name
    deriving (Eq, Ord, Show)

-- | Batch @DROP@ catalog operation pairing dropped targets with cascade\/temporary flags.
data DropOp = DropOp
    { dropObjects :: ![DropObject]
    , dropMode :: !DropMode
    , dropImplicitDelete :: !Bool
    -- ^ SQLite removes the table after applying its enabled foreign-key actions.
    , dropIfExists :: !Bool
    }
    deriving (Eq, Show)

{- | Where a bare rename destination lives. Placement of the table's
indexes is independent of how the destination database is selected.
-}
data RenamePlacement
    = RenameInSourceSchema {renameIndexPlacement :: !IndexSchemaPlacement}
    | RenameInCurrentDatabase {renameIndexPlacement :: !IndexSchemaPlacement}
    | RenamePgOwnerSchema {renameIndexPlacement :: !IndexSchemaPlacement}
    deriving (Eq, Show)

{- | The source check for a rename. IF EXISTS never suppresses an
error on an existing relation. A kind-specific path may require a
proven source before installing a move; leave unresolved paths fenced.
-}
data RenameSourceRequirement
    = RequireRenameSource
    | RenameSourceIfExists
    | RequireProvenRenameSource !RelationKind
    deriving (Eq, Show)

-- | Catalog rename operation for a relation or table column.
data RenameOp
    = RenameRelation !NameRef !Name !RenamePlacement
    | RenamePermanentRelation !NameRef !Name !RenamePlacement
    | -- | Relation, old column, new column, and ONLY.
      RenameColumnOp !NameRef !Ident !Ident !Bool
    deriving (Eq, Show)

-- | Materialized-view refresh operation targeting a view name.
data RefreshOp = RefreshOp
    { refreshTarget :: !NameRef
    , refreshPopulation :: !MaterializedViewPopulation
    , refreshConcurrently :: !Bool
    }
    deriving (Eq, Show)

instance FromJSON Ident where
    parseJSON = fmap Ident . parseJSON

instance FromJSON Name where
    parseJSON = fmap Name . parseJSON

instance ToJSON Ident where
    toJSON (Ident value) = String value

instance ToJSON Name where
    toJSON (Name parts) = toJSON parts

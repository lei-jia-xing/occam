-- | Diagnostics for the hidden @--dump-facts@ CLI.
module Occam.Parser.Facts (
    factDumpJson,
    barrierReasonName,
    barrierScopeName,
) where

import Data.Aeson (Value, object, (.=))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Core.Schema (
    AlterChange (..),
    AlterDomainDef (..),
    AlterStatisticsDef (..),
    AlterTable (..),
    AlterTypeDef (..),
    ConflictAction (..),
    ConstraintRef (..),
    DataWrite (..),
    DeleteScope (DeleteReplaceConflictRows),
    DmlEvent (..),
    DomainDef (..),
    DropMode (..),
    DropObject (..),
    DropOp (..),
    Ident (..),
    IndexDef (..),
    IndexRef (..),
    Name,
    NameRef (..),
    PartitionLink (..),
    PredicateOrderWitness (PredicateOrderAlias),
    ReadFact (..),
    ReadMode (..),
    RefreshOp (..),
    RelationKind (..),
    RenameOp (..),
    SchemaDef (..),
    SequenceDef (..),
    SequenceWrite (..),
    SqliteErrorPolicy (..),
    StatisticsDef (..),
    TableDef (..),
    TriggerRef (..),
    TypeDef (..),
    UpdateScope (UpdateSqliteErrorRows, UpdateSqliteReplaceRows),
    ViewDef (..),
    WriteKind (..),
    mergeArmColumns,
    nameText,
    tableLikeReads,
 )
import Occam.Core.Semantics (
    BarrierReason (..),
    BarrierScope (..),
    CatalogOp (..),
    ObjectRef (..),
    ScopedBarrier (..),
    SemanticFacts (..),
    SessionEffect (..),
    TriggerBody (..),
    TriggerDef (..),
    TriggerEffect (..),
    TxEffect (..),
    emptySemanticFacts,
 )
import Occam.Core.Types (Span (..), Statement (..), StatementId)
import Occam.Dependency (cascadeWrites)
import Occam.Facts (StatementFacts (..), StatementUnit (..))
import Occam.Frontend.Diagnostic (OpaqueBody (..), ParseError (..), ParseErrorKind (..))
import Occam.Frontend.Span (ByteSpan (..))
import Occam.Parser.Types (ParsedSQL (..), SQLDialect, dialectName)

factDumpJson :: SQLDialect -> ParsedSQL -> Value
factDumpJson dialect parsed =
    object
        [ "dialect" .= dialectName dialect
        , "statements" .= zipWith (statementFactsJson extras) [0 :: Int ..] (parsedUnits parsed)
        ]
    where
        extras = cascadeWrites (parsedInitialSession parsed) (parsedUnits parsed)

statementFactsJson :: Map StatementId [DataWrite] -> Int -> StatementUnit -> Value
statementFactsJson extras idx unit =
    object
        [ "index" .= idx
        , "start" .= startByte
        , "end" .= endByte
        , "parse_error" .= fmap parseErrorJson (unitParseError unit)
        , "opaque_regions" .= map opaqueRegionJson (unitOpaqueRegions unit)
        , "reads" .= readsJson
        , "writes" .= writesJson
        , "ddl" .= ddlJson
        , "barriers" .= map barrierJson (factBarriers semantics)
        , "session" .= map sessionEffectName (factSession semantics)
        , "pre_tx" .= map txEffectName (factPreTx semantics)
        , "post_tx" .= map txEffectName (factPostTx semantics)
        , "trigger_effects" .= triggerEffectsJson ops
        ]
    where
        Span startByte endByte = stmtSpan (unitStatement unit)
        semantics = maybe emptySemanticFacts factSemantics (unitFacts unit)
        ops = factOps semantics
        cascadeExtras = Map.findWithDefault [] (stmtId (unitStatement unit)) extras
        readsJson = map readFactJson (concatMap opReads ops)
        writesJson = concatMap opWrites ops ++ map dataWriteJson cascadeExtras
        ddlJson = concatMap opDdl ops

opaqueRegionJson :: OpaqueBody -> Value
opaqueRegionJson (OpaqueBody (ByteSpan start end) kind) =
    object
        [ "kind" .= show kind
        , "start" .= start
        , "end" .= end
        ]

parseErrorJson :: ParseError -> Value
parseErrorJson (ParseError kind (ByteSpan start end) message) =
    object
        [ "kind" .= kindName kind
        , "start" .= start
        , "end" .= end
        , "message" .= message
        ]
    where
        kindName :: ParseErrorKind -> T.Text
        kindName = \case
            ParseUnexpectedToken -> "unexpected_token"
            ParseUnexpectedEnd -> "unexpected_end"
            ParseUnsupported -> "unsupported"
            ParseLexicalError -> "lexical_error"

-- | Reads evaluated when the statement executes directly.
opReads :: CatalogOp -> [ReadFact]
opReads (ReadOp r) = [r]
opReads (WriteDataOp w) = dataWriteReads w
opReads (PurgeMariaDBHistoryOp _ cutoffReads) = cutoffReads
opReads (DefineTableOp t) = tableSources t ++ tableLikeReads t
opReads (DefineViewOp v) = viewSources v
opReads (DefineTypeOp t) = typeSources t
opReads _ = []

opWrites :: CatalogOp -> [Value]
opWrites (WriteDataOp w) = [dataWriteJson w]
opWrites (PurgeMariaDBHistoryOp target _) =
    [ object
        [ "target" .= nameText (nameRefName target)
        , "kind" .= ("purge-history" :: T.Text)
        , "columns" .= ([] :: [T.Text])
        , "unqualified_columns" .= ([] :: [T.Text])
        ]
    ]
opWrites (RefreshCatalogOp r) =
    [ object
        [ "target" .= nameText (nameRefName (refreshTarget r))
        , "kind" .= ("refresh" :: T.Text)
        , "columns" .= ([] :: [T.Text])
        , "unqualified_columns" .= ([] :: [T.Text])
        ]
    ]
opWrites _ = []

opDdl :: CatalogOp -> [Value]
opDdl (DefineTableOp t) = [ddlOpJson "create-table" (nameText (tableName t))]
opDdl (DefineViewOp v) =
    [ ddlOpJson
        (if viewMaterialized v then "create-materialized-view" else "create-view")
        (nameText (viewName v))
    ]
opDdl (DefineIndexOp i) =
    [ object
        [ "op" .= ("create-index" :: T.Text)
        , "target" .= nameText (nameRefName (indexTable i))
        , "name" .= indexRefName (indexRef i)
        ]
    ]
opDdl (DefineTriggerOp t) =
    [ object
        [ "op" .= ("create-trigger" :: T.Text)
        , "target" .= nameText (nameRefName (triggerTable t))
        , "name" .= triggerRefName (triggerRef t)
        ]
    ]
opDdl (RenamePgSequenceOp source _) = [ddlOpJson "rename-sequence" (nameText (nameRefName source))]
opDdl (DefineSequenceOp s) = [ddlOpJson "create-sequence" (nameText (sequenceName s))]
opDdl (DefineTypeOp t) = [ddlOpJson "create-type" (nameText (typeName t))]
opDdl (DefineDomainOp d) = [ddlOpJson "create-domain" (nameText (domainName d))]
opDdl (DefineStatisticsOp s) = [ddlOpJson "create-statistics" (nameText (statsName s))]
opDdl (DefineSchemaOp s) = [ddlOpJson "create-schema" (nameText (schemaName s))]
opDdl (AlterTypeOp a) = [ddlOpJson "alter-type" (nameText (alterTypeTarget a))]
opDdl (AlterDomainOp a) = [ddlOpJson "alter-domain" (nameText (alterDomainTarget a))]
opDdl (AlterStatisticsOp a) = [ddlOpJson "alter-statistics" (nameText (alterStatsTarget a))]
opDdl (AlterTableOp a) =
    [ object
        [ "op"
            .= (if alterTableRequiredKind a == Just ViewRelation then "alter-view" :: T.Text else "alter-table")
        , "target" .= nameText (nameRefName (alterTableTarget a))
        , "changes" .= map alterChangeName (alterTableChanges a)
        ]
    ]
opDdl (AttachPartitionOp l) = [ddlOpJson "attach-partition" (nameText (nameRefName (linkChild l)))]
opDdl (DetachPartitionOp l) = [ddlOpJson "detach-partition" (nameText (nameRefName (linkChild l)))]
opDdl (DropCatalogOp d) = map (dropObjectJson (dropMode d) (dropImplicitDelete d)) (dropObjects d)
opDdl (RenameOp _ r) = [renameJson r]
opDdl (WriteSequenceOp s) = [ddlOpJson "sequence-write" (nameText (nameRefName (sequenceWriteTarget s)))]
opDdl _ = []

ddlOpJson :: T.Text -> T.Text -> Value
ddlOpJson op target = object ["op" .= op, "target" .= target]

readFactJson :: ReadFact -> Value
readFactJson r =
    object
        [ "table" .= nameText (nameRefName (readSource r))
        , "temp" .= nameRefTemp (readSource r)
        , "columns" .= map identText (readColumns r)
        , "mode" .= case readMode r of
            ReadData -> "data" :: T.Text
            ReadSchema -> "schema"
            ReadRowCount -> "row_count"
            ReadRowExistence -> "row_existence"
            ReadScanOrder -> "scan_order"
            ReadScanOrderForPredicate -> "scan_order_for_predicate"
            ReadScanOrderForEvaluation -> "scan_order_for_evaluation"
            ReadScanOrderIfStoragePeers _ -> "scan_order_if_storage_peers"
            ReadScanOrderIfPredicateWitnesses witnesses
                | any observesAliasOrder witnesses -> "scan_order_if_predicate_peers"
                | otherwise -> "scan_order_if_storage_predicate_peers"
            ReadPositionalInput -> "positional_input"
            ReadSqliteTableCall -> "sqlite_table_call"
            ReadMySQLTableAccess -> "mysql_table_access"
            ReadMariaDBSystemTime -> "mariadb_system_time"
            ReadUniqueConflictKeys -> "unique_conflict_keys"
            ReadSQLiteConflictKeys -> "sqlite_conflict_keys"
            ReadColumnDefaults -> "column_defaults"
        ]
    where
        observesAliasOrder PredicateOrderAlias {} = True
        observesAliasOrder _ = False

dataWriteJson :: DataWrite -> Value
dataWriteJson w =
    object
        [ "target" .= nameText (nameRefName (dataWriteTarget w))
        , "kind" .= writeKindName (dataWriteKind w)
        , "columns" .= map identText (dataWriteColumns w)
        , "unqualified_columns" .= map identText (dataWriteUnqualifiedColumns w)
        ]

writeKindName :: WriteKind -> T.Text
writeKindName (InsertWrite ConflictError) = "insert"
writeKindName (InsertWrite ConflictExplicitRollback) = "insert-or-rollback"
writeKindName (InsertWrite ConflictExplicitFail) = "insert-or-fail"
writeKindName (InsertWrite ConflictExplicitError) = "insert"
writeKindName (InsertWrite ConflictExplicitIgnore) = "insert-or-ignore"
writeKindName (InsertWrite ConflictTargetlessIgnore) = "insert-or-ignore"
writeKindName (InsertWrite ConflictExplicitUpdate) = "insert-or-update"
writeKindName (InsertWrite ConflictIgnore) = "insert-or-ignore"
writeKindName (InsertWrite ConflictReplace) = "insert-or-replace"
writeKindName (InsertWrite ConflictUpdate) = "insert-or-update"
writeKindName (UpdateWrite UpdateSqliteReplaceRows) = "update-or-replace"
writeKindName (UpdateWrite (UpdateSqliteErrorRows action)) = case action of
    SqliteAbort -> "update-or-abort"
    SqliteFail -> "update-or-fail"
    SqliteRollback -> "update-or-rollback"
writeKindName (UpdateWrite _) = "update"
writeKindName (DeleteWrite DeleteReplaceConflictRows) = "delete-on-replace-conflict"
writeKindName (DeleteWrite _) = "delete"
writeKindName MergeWrite {} = "merge"
writeKindName (TruncateWrite _ _) = "truncate"

alterChangeName :: AlterChange -> T.Text
alterChangeName (AddColumn _) = "add-column"
alterChangeName (DropColumn _) = "drop-column"
alterChangeName (AddConstraint _) = "add-constraint"
alterChangeName DropConstraint {} = "drop-constraint"
alterChangeName (RenameConstraint _ _) = "rename-constraint"
alterChangeName (ValidateConstraint _) = "validate-constraint"
alterChangeName (DropIndexChange _) = "drop-index"
alterChangeName (AlterColumn {}) = "alter-column"
alterChangeName AlterStorageEngine = "storage-engine"
alterChangeName (OtherChange detail) = "other:" <> detail

dropObjectJson :: DropMode -> Bool -> DropObject -> Value
dropObjectJson mode implicitDelete obj =
    object $
        [ "op" .= opName
        , "target" .= target
        , "mode" .= (if mode == DropCascade then ("cascade" :: T.Text) else "restrict")
        ]
            ++ ["implicit_delete" .= True | implicitDelete]
    where
        (opName, target) = case obj of
            DropRelation r kind -> (relKindName kind, nameText (nameRefName r))
            DropIndex i -> ("drop-index" :: T.Text, indexRefName i)
            DropTrigger t -> ("drop-trigger", triggerRefName t)
            DropSequence s -> ("drop-sequence", nameText (nameRefName s))
            DropType t -> ("drop-type", nameText t)
            DropDomain d -> ("drop-domain", nameText d)
            DropStatistics s -> ("drop-statistics", nameText s)
            DropSchema s -> ("drop-schema", nameText s)
            DropDatabase d -> ("drop-database", nameText d)
        relKindName TableRelation = "drop-table"
        relKindName ViewRelation = "drop-view"
        relKindName MaterializedViewRelation = "drop-materialized-view"

renameJson :: RenameOp -> Value
renameJson (RenameRelation old new _) = renameRelationJson old new
renameJson (RenamePermanentRelation old new _) = renameRelationJson old new
renameJson (RenameColumnOp t old new _) =
    object
        [ "op" .= ("rename-column" :: T.Text)
        , "target" .= nameText (nameRefName t)
        , "name" .= identText new
        , "detail" .= identText old
        ]

renameRelationJson :: NameRef -> Name -> Value
renameRelationJson old new =
    object
        [ "op" .= ("rename-relation" :: T.Text)
        , "target" .= nameText (nameRefName old)
        , "name" .= nameText new
        ]

indexRefName :: IndexRef -> T.Text
indexRefName (NamedIndex n) = nameText n
indexRefName (TableIndex t i) = nameText (nameRefName t) <> "." <> identText i

triggerRefName :: TriggerRef -> T.Text
triggerRefName (NamedTrigger n) = nameText n
triggerRefName (TableTrigger t i) = nameText (nameRefName t) <> "." <> identText i

barrierJson :: ScopedBarrier -> Value
barrierJson b =
    object
        [ "scope" .= barrierScopeName (barrierScope b)
        , "reason" .= barrierReasonName (barrierReason b)
        , "detail" .= barrierDetail b
        ]

-- | Wire names for barrier reasons.
barrierReasonName :: BarrierReason -> Text
barrierReasonName reason = case reason of
    SyntaxErrorBarrier -> "SyntaxErrorBarrier"
    UnknownStatementBarrier -> "UnknownStatementBarrier"
    ExternalCopyToBarrier -> "ExternalCopyToBarrier"
    UnknownRelationBarrier -> "UnknownRelationBarrier"
    UnknownDDLBarrier -> "UnknownDDLBarrier"
    UnknownDMLBarrier -> "UnknownDMLBarrier"
    UnknownDropBarrier -> "UnknownDropBarrier"
    UnknownAlterBarrier -> "UnknownAlterBarrier"
    StorageMaintenanceBarrier -> "StorageMaintenanceBarrier"
    UnknownViewBarrier -> "UnknownViewBarrier"
    UnknownIndexBarrier -> "UnknownIndexBarrier"
    UnknownTriggerBarrier -> "UnknownTriggerBarrier"
    UnknownTruncateBarrier -> "UnknownTruncateBarrier"
    UnmodeledSequenceOwnershipBarrier -> "UnmodeledSequenceOwnershipBarrier"
    UnknownSessionEffectBarrier -> "UnknownSessionEffectBarrier"
    UnsupportedExpressionBarrier -> "UnsupportedExpressionBarrier"
    UnsupportedConflictClauseBarrier -> "UnsupportedConflictClauseBarrier"
    UnsupportedTriggerBodyBarrier -> "UnsupportedTriggerBodyBarrier"
    UnsupportedTransactionBarrier -> "UnsupportedTransactionBarrier"
    DeferredForeignKeyBarrier -> "DeferredForeignKeyBarrier"
    PostgreSQLTransactionBoundaryBarrier -> "PostgreSQLTransactionBoundaryBarrier"
    ExecutableCommentBarrier -> "ExecutableCommentBarrier"
    UnknownMySQLPipesModeBarrier -> "UnknownMySQLPipesModeBarrier"
    UnmodeledStorageEngineRollbackBarrier -> "UnmodeledStorageEngineRollbackBarrier"
    UnresolvedViewSourceBarrier -> "UnresolvedViewSourceBarrier"
    MaterializedViewPopulationBarrier -> "MaterializedViewPopulationBarrier"
    WriteThroughViewBarrier -> "WriteThroughViewBarrier"
    OpaqueTriggerBodyBarrier -> "OpaqueTriggerBodyBarrier"
    DuckDBSampleOrderBarrier -> "DuckDBSampleOrderBarrier"
    PositionalInputOrderBarrier -> "PositionalInputOrderBarrier"
    PhysicalRowLocatorBarrier -> "PhysicalRowLocatorBarrier"
    PostgreSQLSystemColumnBarrier -> "PostgreSQLSystemColumnBarrier"
    MySQLTableAccessBarrier -> "MySQLTableAccessBarrier"
    MariaDBSystemTimeHistoryBarrier -> "MariaDBSystemTimeHistoryBarrier"
    MariaDBDeleteHistoryBarrier -> "MariaDBDeleteHistoryBarrier"
    MariaDBRowCountBarrier -> "MariaDBRowCountBarrier"
    MariaDBRowsExaminedBarrier -> "MariaDBRowsExaminedBarrier"
    MariaDBAnonymousBlockBarrier -> "MariaDBAnonymousBlockBarrier"
    MySQLMergeTableBarrier -> "MySQLMergeTableBarrier"
    SQLiteRejectedAlterBarrier -> "SQLiteRejectedAlterBarrier"
    MySQLFamilyRejectedAlterBarrier -> "MySQLFamilyRejectedAlterBarrier"
    SQLiteAlterValidationBarrier -> "SQLiteAlterValidationBarrier"
    SQLiteExecutionModeBarrier -> "SQLiteExecutionModeBarrier"
    SQLiteSequenceAccessBarrier -> "SQLiteSequenceAccessBarrier"
    UnmodeledRelationSourceBarrier -> "UnmodeledRelationSourceBarrier"
    UnmodeledMergeEngineSourcesBarrier -> "UnmodeledMergeEngineSourcesBarrier"

barrierScopeName :: BarrierScope -> T.Text
barrierScopeName GlobalScope = "global"
barrierScopeName (RelationScope r) = "relation:" <> nameText (nameRefName r)
barrierScopeName (SchemaScope n) = "schema:" <> nameText n
barrierScopeName (ObjectScope o) = "object:" <> objectRefName o
barrierScopeName SessionStateScope = "session"
barrierScopeName (SessionConfigKeyScope key) = "session_config:" <> key
barrierScopeName TransactionStateScope = "transaction"
barrierScopeName (UserVariableScope ident) = "user_var:" <> identText ident
barrierScopeName AnyUserVariableScope = "user_vars"

objectRefName :: ObjectRef -> T.Text
objectRefName (ObjectRelation r) = "relation:" <> nameText (nameRefName r)
objectRefName (ObjectIndex i) = "index:" <> indexRefName i
objectRefName (ObjectTrigger t) = "trigger:" <> triggerRefName t
objectRefName (ObjectSequence s) = "sequence:" <> nameText (nameRefName s)
objectRefName (ObjectType t) = "type:" <> nameText t
objectRefName (ObjectDomain d) = "domain:" <> nameText d
objectRefName (ObjectStatistics s) = "statistics:" <> nameText s
objectRefName (ObjectSchema s) = "schema:" <> nameText s
objectRefName (ObjectConstraint (ConstraintRef t n)) = "constraint:" <> nameText (nameRefName t) <> "." <> identText n

sessionEffectName :: SessionEffect -> T.Text
sessionEffectName SetVariable {} = "SetVariable"
sessionEffectName SetSessionConfigKey {} = "SetSessionConfigKey"
sessionEffectName ResetSessionConfigKey {} = "ResetSessionConfigKey"
sessionEffectName (SetSearchPath _ _) = "SetSearchPath"
sessionEffectName (SetNamespace _ _) = "SetNamespace"
sessionEffectName (SetSessionUser _ _) = "SetSessionUser"
sessionEffectName (ResetSessionUser _) = "ResetSessionUser"
sessionEffectName (SetCurrentUser _ _) = "SetCurrentUser"
sessionEffectName (ResetCurrentUser _) = "ResetCurrentUser"
sessionEffectName (SetAutocommit _ _) = "SetAutocommit"
sessionEffectName (SetForeignKeyChecks _ _) = "SetForeignKeyChecks"
sessionEffectName (SetSqliteForeignKeys _) = "SetSqliteForeignKeys"
sessionEffectName (SelectDuckSchema _) = "SelectDuckSchema"
sessionEffectName (SetSqliteRecursiveTriggers _) = "SetSqliteRecursiveTriggers"
sessionEffectName (ResetForeignKeyChecks _) = "ResetForeignKeyChecks"
sessionEffectName (ResetVariable _ _) = "ResetVariable"
sessionEffectName (ResetAll _) = "ResetAll"

txEffectName :: TxEffect -> T.Text
txEffectName (TxBegin _) = "TxBegin"
txEffectName (TxCommit _) = "TxCommit"
txEffectName TxRollbackAll = "TxRollbackAll"
txEffectName (TxRollbackTo _) = "TxRollbackTo"
txEffectName (TxSavepoint _) = "TxSavepoint"
txEffectName (TxReleaseSavepoint _) = "TxReleaseSavepoint"
txEffectName (TxSetReadOnly _) = "TxSetReadOnly"
txEffectName (TxSetConstraints _ _) = "TxSetConstraints"

-- | Trigger body and WHEN-clause effects JSON.
triggerEffectsJson :: [CatalogOp] -> Value
triggerEffectsJson ops =
    object ["reads" .= readsJson, "writes" .= writesJson, "other" .= otherJson]
    where
        effects = concatMap triggerBodyEffects ops
        whenReads = concatMap triggerWhenOf ops
        readsJson = map readFactJson (whenReads ++ [r | TriggerRead r <- effects])
        writesJson = [dmlEventJson e | TriggerDml e <- effects]
        otherJson =
            [T.pack (show b) | TriggerBarrier b <- effects]
                ++ [sessionEffectName s | TriggerSession s <- effects]
                ++ ["sequence-write" :: T.Text | TriggerWriteSequence _ <- effects]
                ++ ["may-allocate-last-insert-id" | TriggerMayAllocateMySQLLastInsertId _ <- effects]

triggerWhenOf :: CatalogOp -> [ReadFact]
triggerWhenOf (DefineTriggerOp t) = triggerWhenReads t
triggerWhenOf _ = []

triggerBodyEffects :: CatalogOp -> [TriggerEffect]
triggerBodyEffects (DefineTriggerOp t) = case triggerBody t of
    TriggerInline effs -> effs
    TriggerFunction _ _ -> []
    TriggerOpaque -> []
triggerBodyEffects _ = []

dmlEventJson :: DmlEvent -> Value
dmlEventJson event = case event of
    DmlInsert t cols _ -> trigWrite "insert" t cols
    DmlUpdate t cols _ -> trigWrite "update" t cols
    DmlMerge t arms -> trigWrite "merge" t (mergeArmColumns arms)
    DmlDelete t scope -> trigWrite (writeKindName (DeleteWrite scope)) t []
    DmlTruncate t _ -> trigWrite "truncate" t []
    where
        trigWrite kind t cols =
            object
                ["target" .= nameText (nameRefName t), "kind" .= (kind :: T.Text), "columns" .= map identText cols]

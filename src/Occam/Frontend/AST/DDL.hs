-- | Data definition statement and object syntax nodes.
module Occam.Frontend.AST.DDL (
    CreateStmt (..),
    CreateObject (..),
    CreateExtension (..),
    CreateType (..),
    CreateTypeKind (..),
    TypeAttribute (..),
    CreateDomain (..),
    CreateDictionary (..),
    CreateSecret (..),
    CreateTable (..),
    TableValue (..),
    TableExprRole (..),
    createTableValues,
    columnValues,
    tableConstraintValues,
    TableEngineClause (..),
    PartitionBy (..),
    PartitionBound (..),
    TablePartition (..),
    TableElement (..),
    SkippingIndex (..),
    ProjectionDef (..),
    ColumnDef (..),
    ColumnConstraint (..),
    GeneratedColumnStorage (..),
    ColumnConflictAction (..),
    TableConstraint (..),
    ConstraintIndexOptions (..),
    TableLikeOption (..),
    ForeignKeyRef (..),
    foreignKeyColumns,
    ForeignKeyTiming (..),
    ForeignKeyAction (..),
    ForeignKeyActionKind (..),
    CreateIndex (..),
    CreateView (..),
    ViewCheckOption (..),
    ViewBody (..),
    OpaqueBody (..),
    OpaqueKind (..),
    CreateSequence (..),
    CreateSchema (..),
    CreateDatabase (..),
    CreateStatistics (..),
    CreateMacro (..),
    MacroParam (..),
    CreatePolicy (..),
    CreateRule (..),
    CreateTrigger (..),
    CreateTriggerEvent (..),
    MySQLTriggerOptions (..),
    MySQLTriggerOrder (..),
    TriggerAction (..),
    TriggerGranularity (..),
    CreateRoutine (..),
    RoutineParam (..),
    CreateAggregate (..),
    CreateVirtualTable (..),
    VirtualTableArg (..),
    TableOption (..),
    DropStmt (..),
    DropObject (..),
    DropBehavior (..),
    AlterStmt (..),
    AlterObject (..),
    AlterAction (..),
    StoragePartitionAction (..),
    ColumnPosition (..),
    RlsAction (..),
    AlterColumnAction (..),
    GenericOption (..),
) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (maybeToList)
import Occam.Core.Schema (KeyColumns, keyMembers)
import Occam.Frontend.AST.DML (Assignment (..))
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import {-# SOURCE #-} Occam.Frontend.AST.Statement (Statement)
import Occam.Frontend.Span (ByteSpan, Located (..))

-- ---------------------------------------------------------------------------
-- DDL
-- ---------------------------------------------------------------------------

{- | CREATE flags and concrete object definition; shared prefix modifiers
remain independent of the object-specific payload.
-}
data CreateStmt = CreateStmt
    { createOrReplace :: !Bool
    , createTemp :: !Bool
    , createUnlogged :: !Bool
    , createUnique :: !Bool
    , createFulltext :: !Bool
    , createAlgorithm :: !(Maybe (Located ByteString))
    , createObject :: !(Located CreateObject)
    }
    deriving (Eq, Show)

-- | CREATE object variant.
data CreateObject
    = CreateTableObject !CreateTable
    | CreateIndexObject !CreateIndex
    | CreateViewObject !CreateView
    | CreateSequenceObject !CreateSequence
    | CreateSchemaObject !CreateSchema
    | CreateDatabaseObject !CreateDatabase
    | CreateStatisticsObject !CreateStatistics
    | CreateMacroObject !CreateMacro
    | CreatePolicyObject !CreatePolicy
    | CreateRuleObject !CreateRule
    | CreateTriggerObject !CreateTrigger
    | CreateFunctionObject !CreateRoutine
    | CreateProcedureObject !CreateRoutine
    | CreateAggregateObject !CreateAggregate
    | CreateVirtualTableObject !CreateVirtualTable
    | CreateExtensionObject !CreateExtension
    | CreateDomainObject !CreateDomain
    | CreateTypeObject !CreateType
    | CreateDictionaryObject !CreateDictionary
    | CreateSecretObject !CreateSecret
    deriving (Eq, Show)

-- | PostgreSQL @CREATE EXTENSION [IF NOT EXISTS] name ...@.
data CreateExtension = CreateExtension
    { createExtensionName :: !(Located NamePart)
    , createExtensionIfNotExists :: !Bool
    }
    deriving (Eq, Ord, Show)

-- | PostgreSQL / DuckDB @CREATE [OR REPLACE] TYPE [IF NOT EXISTS] name ...@.
data CreateType = CreateType
    { createTypeName :: !(Located Name)
    , createTypeIfNotExists :: !Bool
    , createTypeKind :: !CreateTypeKind
    }
    deriving (Eq, Show)

-- | Structural body of a @CREATE TYPE@ definition.
data CreateTypeKind
    = CreateTypeShell
    | CreateTypeEnum ![Located Expr]
    | CreateTypeEnumQuery !(Located Query)
    | CreateTypeComposite ![Located TypeAttribute]
    | CreateTypeRange !(Maybe (Located TypeName)) !OpaqueBody
    | CreateTypeAlias !(Located TypeName)
    | CreateTypeOpaque !OpaqueBody
    deriving (Eq, Show)

-- | Name and type of a composite-type attribute.
data TypeAttribute = TypeAttribute
    { typeAttrName :: !(Located NamePart)
    , typeAttrType :: !(Located TypeName)
    }
    deriving (Eq, Show)

-- | PostgreSQL @CREATE DOMAIN name [AS] data_type [DEFAULT expr] [CHECK (expr) ...]@.
data CreateDomain = CreateDomain
    { createDomainName :: !(Located Name)
    , createDomainType :: !(Located TypeName)
    , createDomainDefault :: !(Maybe (Located Expr))
    , createDomainChecks :: ![Located Expr]
    }
    deriving (Eq, Show)

-- | ClickHouse @CREATE [OR REPLACE] DICTIONARY [IF NOT EXISTS] name ...@.
data CreateDictionary = CreateDictionary
    { createDictionaryName :: !(Located Name)
    , createDictionaryIfNotExists :: !Bool
    , createDictionaryBody :: !OpaqueBody
    }
    deriving (Eq, Ord, Show)

-- | DuckDB @CREATE [OR REPLACE] [TEMPORARY|PERSISTENT] SECRET [IF NOT EXISTS] [name] (...)@.
data CreateSecret = CreateSecret
    { createSecretName :: !(Maybe (Located NamePart))
    , createSecretPersistent :: !Bool
    , createSecretIfNotExists :: !Bool
    , createSecretBody :: !OpaqueBody
    }
    deriving (Eq, Ord, Show)

{- | ClickHouse ENGINE identifies a storage engine; only its arguments and
modifiers remain opaque. Keep the complete expression span for edit rules.
-}
data TableEngineClause = TableEngineClause
    { tableEngineName :: !(Located NamePart)
    , tableEngineExpression :: !OpaqueBody
    }
    deriving (Eq, Show)

-- | CREATE TABLE elements, options, engine, partition, and CTAS body.
data CreateTable = CreateTable
    { createTableName :: !(Located Name)
    , createTableIfNotExists :: !Bool
    , createTableElements :: ![Located TableElement]
    , createTableOptions :: ![Located TableOption]
    , createTableEngine :: !(Maybe TableEngineClause)
    , createTableSettings :: ![Located SettingItem]
    , createTablePartitionOf :: !(Maybe (Located TablePartition))
    , createTablePartitionBy :: !(Maybe (Located PartitionBy))
    , createTablePartitionSpec :: !(Maybe OpaqueBody)
    , createTablePartitionInterval :: !(Maybe (Located Expr))
    , createTableStructureSource :: !(Maybe (Located Name))
    , createTableAs :: !(Maybe (Located Query))
    , createTableWithData :: !(Maybe Bool)
    }
    deriving (Eq, Show)

-- | Partitioning strategy and key expressions following @PARTITION BY@.
data PartitionBy = PartitionBy
    { partitionByStrategy :: !(Located ByteString)
    , partitionByExprs :: ![Located Expr]
    }
    deriving (Eq, Show)

-- | PostgreSQL partition bound form, retaining list, range, hash, or DEFAULT values.
data PartitionBound
    = PartitionBoundDefault
    | PartitionBoundIn ![Located Expr]
    | PartitionBoundFromTo ![Located Expr] ![Located Expr]
    | PartitionBoundWith ![(Located NamePart, Located Expr)]
    deriving (Eq, Show)

-- | Parent relation and bound in a @PARTITION OF@ definition.
data TablePartition = TablePartition
    { tablePartitionParent :: !(Located Name)
    , tablePartitionBound :: !PartitionBound
    }
    deriving (Eq, Show)

-- | One element of a table body, including dialect-specific inline objects.
data TableElement
    = TableElementColumn !(Located ColumnDef)
    | TableElementConstraint !(Located TableConstraint)
    | TableElementProjection !(Located ProjectionDef)
    | TableElementSkippingIndex !(Located SkippingIndex)
    | TableElementPeriod !(Maybe (Located NamePart)) !(Located NamePart) !(Located NamePart)
    deriving (Eq, Show)

-- | ClickHouse inline data-skipping index definition.
data SkippingIndex = SkippingIndex
    { skippingIndexName :: !(Located NamePart)
    , skippingIndexExpr :: !(Located Expr)
    , skippingIndexType :: !(Located TypeName)
    , skippingIndexGranularity :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

-- | ClickHouse projection definition containing its defining query.
data ProjectionDef = ProjectionDef
    { projectionName :: !(Located NamePart)
    , projectionQuery :: !(Located Query)
    }
    deriving (Eq, Show)

-- | One column definition.
data ColumnDef = ColumnDef
    { columnName :: !(Located NamePart)
    , columnType :: !(Maybe (Located TypeName))
    , columnConstraints :: ![Located ColumnConstraint]
    , columnSettings :: ![Located SettingItem]
    }
    deriving (Eq, Show)

{- | Written generated-column storage. The omitted form is not a
synonym for either explicit mode across dialects.
-}
data GeneratedColumnStorage
    = GeneratedStorageOmitted
    | GeneratedStorageStored
    | GeneratedStorageVirtual
    deriving (Eq, Show)

-- | Column constraint, optionally named.
data ColumnConstraint
    = ColumnConstraintNamed !(Located NamePart) !ColumnConstraint
    | ColumnConstraintNotNull
    | ColumnConstraintNull
    | ColumnConstraintDefault !(Located Expr)
    | ColumnConstraintPrimaryKey !(Maybe SortDirection)
    | ColumnConstraintUnique
    | ColumnConstraintCheck !(Located Expr)
    | ColumnConstraintReferences !(Located ForeignKeyRef)
    | ColumnConstraintCollate !(Located ByteString)
    | ColumnConstraintKey
    | ColumnConstraintBinary
    | ColumnConstraintAutoIncrement
    | ColumnConstraintGenerated !GeneratedColumnStorage !(Located Expr)
    | ColumnConstraintGeneratedRow !Bool
    | ColumnConstraintIdentity !Bool ![Located TableOption]
    | ColumnConstraintOnConflict !ColumnConstraint !(Located ColumnConflictAction)
    | ColumnConstraintOnUpdate !(Located Expr)
    | ColumnConstraintComment !(Located Expr)
    | ColumnConstraintCharacterSet !(Located ByteString)
    | ColumnConstraintEphemeral !(Maybe (Located Expr))
    | ColumnConstraintMaterialized !(Located Expr)
    | ColumnConstraintAlias !(Located Expr)
    | ColumnConstraintCodec !OpaqueBody
    | ColumnConstraintTtl !(Located Expr)
    deriving (Eq, Show)

-- | SQLite conflict-resolution algorithm for a column constraint.
data ColumnConflictAction
    = ColumnConflictRollback
    | ColumnConflictAbort
    | ColumnConflictFail
    | ColumnConflictIgnore
    | ColumnConflictReplace
    deriving (Eq, Ord, Show)

-- | Table-level constraint or index definition.
data TableConstraint
    = TableConstraintPrimaryKey !ConstraintIndexOptions !(KeyColumns (Located IndexKeyPart))
    | TableConstraintUnique !ConstraintIndexOptions !(KeyColumns (Located IndexKeyPart))
    | TableConstraintForeignKey
        !ConstraintIndexOptions
        !(KeyColumns (Located NamePart))
        !(Located ForeignKeyRef)
    | TableConstraintCheck !(Maybe (Located NamePart)) !(Located Expr)
    | TableConstraintIndex !ConstraintIndexOptions ![Located IndexKeyPart]
    | TableConstraintUsingIndex !(Maybe (Located NamePart)) !Bool !(Located NamePart)
    | TableConstraintLike !(Located Name) ![Located TableLikeOption]
    deriving (Eq, Show)

{- | The same expression can be a stored value or physical layout metadata.
Keep its role so consumers can choose their own traversal policy.
-}
data TableExprRole
    = StoredValueExpr
    | ColumnActionExpr
    | IndexKeyExpr
    | SkippingIndexExpr
    | OptionExpr
    | SettingExpr
    | PartitionKeyExpr
    | PartitionIntervalExpr
    | PartitionBoundExpr
    | MetadataExpr
    deriving (Eq, Show)

data TableValue
    = TableExpression !TableExprRole !(Located Expr)
    | TableProjectionQuery !(Located Query)
    | TableAsQuery !(Located Query)
    deriving (Eq, Show)

-- | Parsed values only. Opaque engine and partition specifications stay opaque.
createTableValues :: CreateTable -> [TableValue]
createTableValues table =
    concatMap (element . locValue) (createTableElements table)
        ++ [ TableExpression OptionExpr e | L _ opt <- createTableOptions table, Just e <- [tableOptionValue opt]
           ]
        ++ map (TableExpression SettingExpr . settingValue . locValue) (createTableSettings table)
        ++ [ TableExpression PartitionKeyExpr e
           | L _ pb <- maybeToList (createTablePartitionBy table)
           , e <- partitionByExprs pb
           ]
        ++ map (TableExpression PartitionIntervalExpr) (maybeToList (createTablePartitionInterval table))
        ++ [ TableExpression PartitionBoundExpr e
           | L _ tp <- maybeToList (createTablePartitionOf table)
           , e <- bounds (tablePartitionBound tp)
           ]
        ++ map TableAsQuery (maybeToList (createTableAs table))
    where
        element = \case
            TableElementColumn col -> columnValues (locValue col)
            TableElementConstraint tc -> tableConstraintValues (locValue tc)
            TableElementProjection pr -> [TableProjectionQuery (projectionQuery (locValue pr))]
            TableElementSkippingIndex (L _ si) ->
                TableExpression SkippingIndexExpr (skippingIndexExpr si)
                    : map (TableExpression MetadataExpr) (maybeToList (skippingIndexGranularity si))
            TableElementPeriod {} -> []
        bounds = \case
            PartitionBoundDefault -> []
            PartitionBoundIn es -> es
            PartitionBoundFromTo lo hi -> lo ++ hi
            PartitionBoundWith pairs -> map snd pairs

columnValues :: ColumnDef -> [TableValue]
columnValues col =
    concatMap (constraint . locValue) (columnConstraints col)
        ++ map (TableExpression SettingExpr . settingValue . locValue) (columnSettings col)
    where
        constraint = \case
            ColumnConstraintNamed _ inner -> constraint inner
            ColumnConstraintOnConflict inner _ -> constraint inner
            ColumnConstraintDefault e -> [TableExpression StoredValueExpr e]
            ColumnConstraintCheck e -> [TableExpression StoredValueExpr e]
            ColumnConstraintGenerated _ e -> [TableExpression StoredValueExpr e]
            ColumnConstraintOnUpdate e -> [TableExpression ColumnActionExpr e]
            ColumnConstraintEphemeral me -> map (TableExpression ColumnActionExpr) (maybeToList me)
            ColumnConstraintMaterialized e -> [TableExpression ColumnActionExpr e]
            ColumnConstraintAlias e -> [TableExpression ColumnActionExpr e]
            ColumnConstraintTtl e -> [TableExpression ColumnActionExpr e]
            ColumnConstraintComment e -> [TableExpression MetadataExpr e]
            ColumnConstraintIdentity _ opts ->
                [TableExpression MetadataExpr e | L _ opt <- opts, Just e <- [tableOptionValue opt]]
            _ -> []

tableConstraintValues :: TableConstraint -> [TableValue]
tableConstraintValues = \case
    TableConstraintCheck _ e -> [TableExpression StoredValueExpr e]
    TableConstraintPrimaryKey _ keys -> indexValues (keyMembers keys)
    TableConstraintUnique _ keys -> indexValues (keyMembers keys)
    TableConstraintIndex _ keys -> indexValues keys
    TableConstraintForeignKey {} -> []
    TableConstraintUsingIndex {} -> []
    TableConstraintLike {} -> []
    where
        indexValues = map (TableExpression IndexKeyExpr . indexKeyExpr . locValue)

-- | Optional names and index method shared by table constraints.
data ConstraintIndexOptions = ConstraintIndexOptions
    { constraintName :: !(Maybe (Located NamePart))
    , constraintIndexName :: !(Maybe (Located NamePart))
    , constraintIndexMethod :: !(Maybe (Located NamePart))
    }
    deriving (Eq, Ord, Show)

-- | Whether a @LIKE@ option is included or excluded from the copied table.
data TableLikeOption = TableLikeOption
    { tableLikeInclude :: !Bool
    , tableLikeOptionName :: !(Located ByteString)
    }
    deriving (Eq, Ord, Show)

-- | Referenced relation, optional key columns, and foreign-key action/timing clauses.
data ForeignKeyRef = ForeignKeyRef
    { foreignKeyTable :: !(Located Name)
    , foreignKeyRefKey :: !(Maybe (KeyColumns (Located NamePart)))
    , foreignKeyOnDelete :: !(Maybe (Located ForeignKeyAction))
    , foreignKeyOnUpdate :: !(Maybe (Located ForeignKeyAction))
    , foreignKeyMatch :: !(Maybe (Located NamePart))
    , foreignKeyDeferrable :: !(Maybe Bool)
    , foreignKeyInitially :: !(Maybe ForeignKeyTiming)
    }
    deriving (Eq, Ord, Show)

foreignKeyColumns :: ForeignKeyRef -> [Located NamePart]
foreignKeyColumns = maybe [] keyMembers . foreignKeyRefKey

-- | Initial timing selected for a deferrable foreign-key constraint.
data ForeignKeyTiming = ForeignKeyInitiallyDeferred | ForeignKeyInitiallyImmediate
    deriving (Eq, Ord, Show)

-- | Referential action attached to an @ON DELETE@ or @ON UPDATE@ clause.
data ForeignKeyAction = ForeignKeyAction
    { foreignKeyActionKind :: !ForeignKeyActionKind
    }
    deriving (Eq, Ord, Show)

-- | Normalized action applied when a referenced row is changed or removed.
data ForeignKeyActionKind
    = ForeignKeyCascade
    | ForeignKeyRestrict
    | ForeignKeyNoAction
    | ForeignKeySetNull
    | ForeignKeySetDefault
    deriving (Eq, Ord, Show)

-- | CREATE INDEX definition.
data CreateIndex = CreateIndex
    { createIndexName :: !(Maybe (Located Name))
    , createIndexConcurrently :: !Bool
    , createIndexIfNotExists :: !Bool
    , createIndexTable :: !(Located Name)
    , createIndexMethod :: !(Maybe (Located Name))
    , createIndexKeys :: ![Located IndexKeyPart]
    , createIndexIncludes :: ![Located NamePart]
    , createIndexWhere :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

data ViewCheckOption = LocalCheckOption | CascadedCheckOption
    deriving (Eq, Show)

-- | CREATE [MATERIALIZED] VIEW definition.
data CreateView = CreateView
    { createViewName :: !(Located Name)
    , createViewIfNotExists :: !Bool
    , createViewColumns :: ![Located NamePart]
    , createViewMaterialized :: !Bool
    , createViewTo :: !(Maybe (Located Name))
    , createViewEngine :: !(Maybe OpaqueBody)
    , createViewSettings :: ![Located SettingItem]
    , createViewPopulate :: !Bool
    , createViewBody :: !ViewBody
    , createViewWithData :: !(Maybe Bool)
    , createViewCheckOption :: !(Maybe ViewCheckOption)
    }
    deriving (Eq, Show)

-- | Parsed view query or an intentionally unparsed body with its source span.
data ViewBody
    = ViewBodyQuery !(Located Query)
    | ViewBodyOpaque !OpaqueBody
    deriving (Eq, Show)

-- | Sequence name and options from a @CREATE SEQUENCE@ statement.
data CreateSequence = CreateSequence
    { createSequenceName :: !(Located Name)
    , createSequenceIfNotExists :: !Bool
    , createSequenceOptions :: ![Located TableOption]
    }
    deriving (Eq, Show)

-- | Schema name, optional existence guard, and optional authorization owner.
data CreateSchema = CreateSchema
    { createSchemaName :: !(Maybe (Located Name))
    , createSchemaIfNotExists :: !Bool
    , createSchemaAuthorization :: !(Maybe (Located Name))
    }
    deriving (Eq, Ord, Show)

-- | Database name, existence guard, and parsed options.
data CreateDatabase = CreateDatabase
    { createDatabaseName :: !(Located Name)
    , createDatabaseIfNotExists :: !Bool
    , createDatabaseOptions :: ![Located TableOption]
    }
    deriving (Eq, Show)

-- | Extended statistics target, requested kinds/columns, and optional source table.
data CreateStatistics = CreateStatistics
    { createStatisticsName :: !(Maybe (Located Name))
    , createStatisticsIfNotExists :: !Bool
    , createStatisticsKinds :: ![Located NamePart]
    , createStatisticsColumns :: ![Located Expr]
    , createStatisticsFrom :: !(Maybe (Located Name))
    }
    deriving (Eq, Show)

-- | Scalar or table macro definition with parameters and its parsed body.
data CreateMacro = CreateMacro
    { createMacroName :: !(Located Name)
    , createMacroParams :: ![Located MacroParam]
    , createMacroTable :: !Bool
    , createMacroBody :: !(Either (Located Query) (Located Expr))
    }
    deriving (Eq, Show)

-- | Macro parameter with an optional default expression.
data MacroParam = MacroParam
    { macroParamName :: !(Located NamePart)
    , macroParamDefault :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

-- | PostgreSQL row-security policy definition and its optional predicates.
data CreatePolicy = CreatePolicy
    { createPolicyName :: !(Located Name)
    , createPolicyTable :: !(Located Name)
    , createPolicyPermissive :: !(Maybe Bool)
    , createPolicyCommand :: !(Maybe (Located ByteString))
    , createPolicyRoles :: ![Located Name]
    , createPolicyUsing :: !(Maybe (Located Expr))
    , createPolicyWithCheck :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

-- | PostgreSQL rewrite rule, including its event, condition, and optional action.
data CreateRule = CreateRule
    { createRuleName :: !(Located Name)
    , createRuleEvent :: !(Located ByteString)
    , createRuleTable :: !(Located Name)
    , createRuleWhere :: !(Maybe (Located Expr))
    , createRuleInstead :: !Bool
    , createRuleAction :: !(Maybe (Located Statement))
    }
    deriving (Eq, Show)

-- | A trigger's written event. UPDATE OF always names at least one column.
data CreateTriggerEvent
    = CreateTriggerInsert
    | CreateTriggerUpdate
    | CreateTriggerUpdateOf !(NonEmpty (Located NamePart))
    | CreateTriggerDelete
    | CreateTriggerTruncate
    deriving (Eq, Show)

-- | Trigger header and action.
data CreateTrigger = CreateTrigger
    { createTriggerName :: !(Located Name)
    , createTriggerIfNotExists :: !Bool
    , createTriggerTiming :: !(Maybe (Located ByteString))
    , createTriggerEvents :: ![Located CreateTriggerEvent]
    , createTriggerTable :: !(Located Name)
    , createTriggerGranularity :: !(Maybe (Located TriggerGranularity))
    , createTriggerWhen :: !(Maybe (Located Expr))
    , createTriggerAction :: !TriggerAction
    , createTriggerMySQLOptions :: !(Maybe MySQLTriggerOptions)
    }
    deriving (Eq, Show)

-- | MySQL-family declaration metadata, separate from the stored-program body.
data MySQLTriggerOptions = MySQLTriggerOptions
    { mysqlTriggerCurrentUser :: !(Maybe ByteSpan)
    , mysqlTriggerOrder :: !(Maybe (Located MySQLTriggerOrder))
    }
    deriving (Eq, Show)

data MySQLTriggerOrder
    = MySQLTriggerFollows !(Located NamePart)
    | MySQLTriggerPrecedes !(Located NamePart)
    deriving (Eq, Show)

-- | A parsed invocation or a body preserved without validating its grammar.
data TriggerAction
    = TriggerInvoke !(Located Name) ![Located Expr]
    | TriggerRawBody !OpaqueBody
    deriving (Eq, Show)

-- | Whether a trigger fires once per affected row or once per statement.
data TriggerGranularity = TriggerForEachRow | TriggerForEachStatement
    deriving (Eq, Ord, Show)

-- | Function or procedure signature and its intentionally opaque body.
data CreateRoutine = CreateRoutine
    { createRoutineName :: !(Located Name)
    , createRoutineParams :: ![Located RoutineParam]
    , createRoutineReturns :: !(Maybe (Located TypeName))
    , createRoutineLanguage :: !(Maybe (Located NamePart))
    , createRoutineBody :: !OpaqueBody
    }
    deriving (Eq, Show)

-- | Routine parameter mode, optional name, type, and default expression.
data RoutineParam = RoutineParam
    { routineParamMode :: !(Maybe ByteString)
    , routineParamName :: !(Maybe (Located NamePart))
    , routineParamType :: !(Located TypeName)
    , routineParamDefault :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

-- | PostgreSQL @CREATE [OR REPLACE] AGGREGATE@ definition.
data CreateAggregate = CreateAggregate
    { createAggregateName :: !(Located Name)
    , createAggregateParams :: ![Located RoutineParam]
    , createAggregateStar :: !Bool
    , createAggregateOptions :: ![Located TableOption]
    }
    deriving (Eq, Show)

-- | Virtual-table declaration naming its module and module arguments.
data CreateVirtualTable = CreateVirtualTable
    { createVirtualTableName :: !(Located Name)
    , createVirtualTableIfNotExists :: !Bool
    , createVirtualTableModule :: !(Located Name)
    , createVirtualTableArgs :: ![Located VirtualTableArg]
    }
    deriving (Eq, Show)

-- | Virtual-table argument represented as a declared column or expression.
data VirtualTableArg
    = VirtualTableColumn !(Located ColumnDef)
    | VirtualTableExpression !(Located Expr)
    deriving (Eq, Show)

-- | Parsed name/value option used by table, sequence, and database definitions.
data TableOption = TableOption
    { tableOptionName :: ![Located NamePart]
    , tableOptionValue :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

-- | DROP object kind, names, and modifiers.
data DropStmt = DropStmt
    { dropTemp :: !Bool
    , dropObject :: !(Located DropObject)
    , dropConcurrently :: !Bool
    , dropIfExists :: !Bool
    , dropNames :: ![Located Name]
    , dropOnTable :: !(Maybe (Located Name))
    , dropBehavior :: !(Maybe DropBehavior)
    , dropSync :: !Bool
    }
    deriving (Eq, Ord, Show)

-- | Kind of object accepted by @DROP@; object names and modifiers are separate.
data DropObject
    = DropTable
    | DropIndex
    | DropView
    | DropMaterializedView
    | DropSequence
    | DropSchema
    | DropDatabase
    | DropTrigger
    | DropFunction
    | DropProcedure
    | DropAggregate
    | DropStatistics
    | DropConversion
    | DropPolicy
    | DropRule
    | DropMacro
    | DropTableMacro
    | DropDomain
    | DropType
    | DropDictionary
    | DropSecret
    deriving (Eq, Ord, Show)

-- | Dependency behavior requested when dropping an object with dependents.
data DropBehavior
    = DropCascade
    | DropRestrict
    deriving (Eq, Ord, Show)

-- | ALTER object kind, target, and action list.
data AlterStmt = AlterStmt
    { alterObject :: !AlterObject
    , alterIfExists :: !Bool
    , alterOnly :: !Bool
    , alterTable :: !(Located Name)
    , alterActions :: ![Located AlterAction]
    , alterSettings :: ![Located SettingItem]
    }
    deriving (Eq, Show)

-- | Target object kind accepted by @ALTER@.
data AlterObject
    = AlterObjectTable
    | AlterObjectView
    | AlterObjectType
    | AlterObjectDomain
    | AlterObjectSequence
    | AlterObjectStatistics
    deriving (Eq, Ord, Show)

data StoragePartitionAction
    = StoragePartitionDrop
    | StoragePartitionDetach
    | StoragePartitionAttach
    | StoragePartitionAttachFrom !(Located Name)
    | StoragePartitionReplaceFrom !(Located Name)
    | StoragePartitionMoveTo !(Located Name)
    deriving (Eq, Show)

-- | One ALTER TABLE, VIEW, TYPE, DOMAIN, or STATISTICS action.
data AlterAction
    = AlterAddColumn !Bool ![Located ColumnDef] !(Maybe (Located ColumnPosition))
    | AlterAddConstraint !Bool !(Located TableConstraint)
    | AlterAddNotValid !(Located TableConstraint)
    | AlterValidateConstraint !(Located NamePart)
    | AlterAddIndex !(Maybe (Located NamePart)) ![Located IndexKeyPart]
    | AlterDropColumn !Bool !(Located NamePart) !(Maybe DropBehavior)
    | AlterRenameColumn !(Located NamePart) !(Located NamePart)
    | AlterRenameConstraint !(Located NamePart) !(Located NamePart)
    | AlterRenameTable !(Located Name)
    | AlterModifyColumn ![Located ColumnDef] !(Maybe (Located ColumnPosition))
    | AlterChangeColumn !(Located NamePart) !(Located ColumnDef) !(Maybe (Located ColumnPosition))
    | AlterAlterColumn !(Located NamePart) !AlterColumnAction
    | AlterDropConstraint !Bool !(Located NamePart) !(Maybe DropBehavior)
    | AlterDropIndex !Bool !(Located NamePart) !(Maybe DropBehavior)
    | AlterDropPrimaryKey
    | AlterTableOption !(Located TableOption)
    | AlterMaterializeTtl
    | AlterModifySetting ![Located SettingItem]
    | AlterAttachPartition !(Located Name) !PartitionBound
    | AlterDetachPartition !(Located Name) !Bool !Bool
    | AlterStoragePartition !(Located Expr) !StoragePartitionAction
    | AlterInherit !(Located Name)
    | AlterNoInherit !(Located Name)
    | AlterSetLogged !Bool
    | AlterUpdate ![Located Assignment] ![Located Expr] !(Located Expr)
    | AlterDelete ![Located Expr] !(Located Expr)
    | AlterOwnerTo !(Located Name)
    | AlterSetSchema !(Located Name)
    | AlterViewSetOptions ![Located SettingItem]
    | AlterViewResetOptions ![Located NamePart]
    | AlterViewAsQuery !(Located Query)
    | AlterRowLevelSecurity !RlsAction
    | AlterTypeAddValue !(Located Expr) !(Maybe (Located Expr))
    | AlterTypeRenameValue !(Located Expr) !(Located Expr)
    | AlterTypeDropValue !(Located Expr)
    | AlterTypeAddAttribute !(Located TypeAttribute) !(Maybe DropBehavior)
    | AlterTypeDropAttribute !Bool !(Located NamePart) !(Maybe DropBehavior)
    | AlterTypeAlterAttribute !(Located NamePart) !(Located TypeName) !(Maybe DropBehavior)
    | AlterTypeSetOptions !OpaqueBody
    | AlterDomainSetDefault !(Located Expr)
    | AlterDomainDropDefault
    | AlterDomainSetNotNull
    | AlterDomainDropNotNull
    | AlterDomainAddConstraint !(Maybe (Located NamePart)) !(Maybe (Located Expr))
    | AlterDomainDropConstraint !Bool !(Located NamePart) !(Maybe DropBehavior)
    | AlterDomainRenameConstraint !(Located NamePart) !(Located NamePart)
    | AlterDomainValidateConstraint !(Located NamePart)
    | AlterStatsSetTarget !(Maybe (Located Expr))
    deriving (Eq, Show)

-- | MySQL/MariaDB column placement in ALTER TABLE ADD/MODIFY/CHANGE COLUMN.
data ColumnPosition
    = ColumnPositionFirst
    | ColumnPositionAfter !(Located NamePart)
    deriving (Eq, Ord, Show)

-- | Row-level-security mode change requested by @ALTER TABLE@.
data RlsAction
    = RlsEnable
    | RlsDisable
    | RlsForce
    | RlsNoForce
    deriving (Eq, Ord, Show)

-- | Column-specific default, nullability, type, identity, or option change.
data AlterColumnAction
    = AlterSetDefault !(Located Expr)
    | AlterDropDefault
    | AlterSetNotNull
    | AlterSetNotNullOnConflict !(Located ColumnConflictAction)
    | AlterSetStatistics !(Maybe Int)
    | AlterDropNotNull
    | AlterType !(Located TypeName) !(Maybe (Located Expr))
    | AlterAddIdentity !Bool ![Located TableOption]
    | AlterColumnOptions ![Located GenericOption]
    deriving (Eq, Show)

-- | One entry in PostgreSQL @ALTER COLUMN ... OPTIONS (...)@.
data GenericOption = GenericOption
    { genericOptionAction :: !(Maybe (Located ByteString))
    , genericOptionName :: !(Located NamePart)
    , genericOptionValue :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

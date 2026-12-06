-- | Data manipulation statement syntax nodes.
module Occam.Frontend.AST.DML (
    InsertStmt (..),
    InsertOrAction (..),
    InsertColumnOrder (..),
    InsertOverride (..),
    ReturningAlias (..),
    InsertSource (..),
    InsertValuesKeyword (..),
    OnConflictClause (..),
    OnConflictAction (..),
    Assignment (..),
    AssignmentTarget (..),
    assignmentTargetNames,
    UpdateStmt (..),
    DeleteStmt (..),
    DeleteTarget (..),
    DmlFilter (..),
    DmlPartition (..),
    dmlFilterWhere,
    dmlFilterExpressions,
    MergeStmt (..),
    MergeClause (..),
    MergeAction (..),
) where

import Data.Maybe (maybeToList)
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Span (Located (..))

-- | INSERT/REPLACE with optional conflict, row alias, and RETURNING clauses.
data InsertStmt = InsertStmt
    { insertWith :: !(Maybe (Located WithClause))
    , insertOrAction :: !(Maybe (Located InsertOrAction))
    , insertTable :: !(Located Name)
    , insertPartitions :: ![Located NamePart]
    , insertAlias :: !(Maybe (Located Alias))
    , insertColumns :: ![Located NamePart]
    , insertColumnOrder :: !(Maybe (Located InsertColumnOrder))
    , insertOverride :: !(Maybe (Located InsertOverride))
    , insertSettings :: ![Located SettingItem]
    , insertSource :: !InsertSource
    , insertValuesAlias :: !(Maybe (Located Alias))
    , insertOnConflict :: ![Located OnConflictClause]
    , insertOnDuplicate :: !(Maybe [Located Assignment])
    , insertReturningAliases :: ![Located ReturningAlias]
    , insertReturning :: ![Located SelectItem]
    , insertReplace :: !Bool
    }
    deriving (Eq, Show)

-- | DuckDB column binding policy when explicitly requested.
data InsertColumnOrder = InsertByName | InsertByPosition
    deriving (Eq, Show)

-- | PostgreSQL identity override policy.
data InsertOverride = InsertOverrideSystem | InsertOverrideUser
    deriving (Eq, Show)

-- | Explicit PostgreSQL aliases for the pre- and post-modification rows.
data ReturningAlias = ReturningOld !(Located NamePart) | ReturningNew !(Located NamePart)
    deriving (Eq, Show)

-- | SQLite @INSERT OR <action>@ conflict resolution modifier.
data InsertOrAction
    = InsertOrRollback
    | InsertOrAbort
    | InsertOrFail
    | InsertOrIgnore
    | InsertOrReplace
    deriving (Eq, Ord, Show)

-- | INSERT input rows, query, explicit default-values, or ClickHouse FORMAT form.
data InsertSource
    = InsertValues !(Located InsertValuesKeyword) ![[Located Expr]]
    | InsertSet ![Located Assignment]
    | InsertQuery !(Located Query)
    | InsertDefaultValues
    | InsertFormat !(Located NamePart) !(Maybe OpaqueBody)
    deriving (Eq, Show)

-- | VALUE and VALUES share row semantics, but retain their written keyword.
data InsertValuesKeyword = InsertValueSingular | InsertValuesPlural
    deriving (Eq, Show)

-- | Conflict target and optional predicate paired with its resolution action.
data OnConflictClause = OnConflictClause
    { onConflictConstraint :: !(Maybe (Located NamePart))
    , onConflictKeys :: ![Located IndexKeyPart]
    , onConflictWhere :: !(Maybe (Located Expr))
    , onConflictAction :: !OnConflictAction
    }
    deriving (Eq, Show)

-- | Conflict outcome: do nothing or update assignments under an optional predicate.
data OnConflictAction
    = OnConflictDoNothing
    | OnConflictDoUpdate
        ![Located Assignment]
        !(Maybe (Located Expr))
    deriving (Eq, Show)

data Assignment = Assignment
    { assignTarget :: !(Located AssignmentTarget)
    , assignValue :: !(Located Expr)
    }
    deriving (Eq, Show)

-- | One target column or a parenthesized list assigned as a row.
data AssignmentTarget = AssignColumn !(Located Name) | AssignRow ![Located Name]
    deriving (Eq, Show)

assignmentTargetNames :: Assignment -> [Located Name]
assignmentTargetNames assignment = case assignTarget assignment of
    L _ (AssignColumn name) -> [name]
    L _ (AssignRow names) -> names

-- | UPDATE target, assignments, FROM, WHERE, ORDER BY, LIMIT, and RETURNING.
data UpdateStmt = UpdateStmt
    { updateWith :: !(Maybe (Located WithClause))
    , updateOnly :: !Bool
    , updateTargets :: !FromClause
    , updateAssignments :: ![Located Assignment]
    , updateFrom :: !(Maybe FromClause)
    , updateFilter :: !DmlFilter
    , updateOrderBy :: ![Located OrderItem]
    , updateLimit :: !(Maybe (Located LimitClause))
    , updateReturningAliases :: ![Located ReturningAlias]
    , updateReturning :: ![Located SelectItem]
    }
    deriving (Eq, Show)

-- | DELETE target, USING, WHERE, ORDER BY, LIMIT, and RETURNING, including multi-table forms.
data DeleteStmt = DeleteStmt
    { deleteWith :: !(Maybe (Located WithClause))
    , deleteOnly :: !Bool
    , deleteIncludeDescendants :: !Bool
    , deleteTargets :: ![Located DeleteTarget]
    , deleteTable :: !(Located Name)
    , deleteAlias :: !(Maybe (Located Alias))
    , deleteIndexHint :: !(Maybe (Located SqliteIndexHint))
    , deleteFromTables :: !(Maybe FromClause)
    , deleteUsing :: !(Maybe FromClause)
    , deleteFilter :: !DmlFilter
    , deleteOrderBy :: ![Located OrderItem]
    , deleteLimit :: !(Maybe (Located LimitClause))
    , deleteReturningAliases :: ![Located ReturningAlias]
    , deleteReturning :: ![Located SelectItem]
    }
    deriving (Eq, Show)

-- | Optional ordinary WHERE versus the mandatory lightweight ClickHouse tail.
data DmlFilter
    = DmlOptionalWhere !(Maybe (Located Expr))
    | DmlLightweightFilter
        !(Maybe (Located DmlPartition))
        !(Located Expr)
        !(Maybe (Located [Located SettingItem]))
    deriving (Eq, Show)

-- | A ClickHouse partition value in key order, or a literal partition ID.
data DmlPartition = DmlPartitionValue !(Located Expr) | DmlPartitionId !(Located Literal)
    deriving (Eq, Show)

dmlFilterWhere :: DmlFilter -> Maybe (Located Expr)
dmlFilterWhere = \case
    DmlOptionalWhere predicate -> predicate
    DmlLightweightFilter _ predicate _ -> Just predicate

-- | Expressions in source order. A written partition ID is not an expression.
dmlFilterExpressions :: DmlFilter -> [Located Expr]
dmlFilterExpressions = \case
    DmlOptionalWhere predicate -> maybeToList predicate
    DmlLightweightFilter partitions predicate settings ->
        [value | L _ (DmlPartitionValue value) <- maybeToList partitions]
            ++ [predicate]
            ++ [settingValue setting | L _ items <- maybeToList settings, L _ setting <- items]

-- | One target in a MySQL/MariaDB multi-table DELETE.
data DeleteTarget = DeleteTarget
    { deleteTargetName :: !(Located Name)
    , deleteTargetHasStar :: !Bool
    }
    deriving (Eq, Ord, Show)

-- | MERGE source, ON condition, WHEN clauses, and RETURNING.
data MergeStmt = MergeStmt
    { mergeWith :: !(Maybe (Located WithClause))
    , mergeOnly :: !Bool
    , mergeTarget :: !(Located Name)
    , mergeTargetAlias :: !(Maybe (Located Alias))
    , mergeSource :: !(Located TableRef)
    , mergeOn :: !(Located Expr)
    , mergeClauses :: ![Located MergeClause]
    , mergeReturningAliases :: ![Located ReturningAlias]
    , mergeReturning :: ![Located SelectItem]
    }
    deriving (Eq, Show)

-- | One MERGE WHEN condition and action, with matched/source classification.
data MergeClause = MergeClause
    { mergeClauseMatched :: !Bool
    , mergeClauseBySource :: !Bool
    , mergeClauseCondition :: !(Maybe (Located Expr))
    , mergeClauseAction :: !MergeAction
    }
    deriving (Eq, Show)

-- | Action selected by a MERGE clause, including default-value insertion.
data MergeAction
    = MergeUpdate ![Located Assignment]
    | MergeInsert ![Located NamePart] ![Located Expr]
    | MergeInsertDefaultValues
    | MergeDelete
    | MergeDoNothing
    deriving (Eq, Show)

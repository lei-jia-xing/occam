-- | Data manipulation statement syntax nodes.
module Occam.Frontend.AST.DML (
    InsertStmt (..),
    InsertPriority (..),
    InsertModifier (..),
    InsertColumnOrder (..),
    InsertOverride (..),
    ReturningAlias (..),
    InsertSource (..),
    InsertValuesKeyword (..),
    OnConflictClause (..),
    OnConflictAction (..),
    insertConflictAssignments,
    Assignment (..),
    AssignmentTarget (..),
    AssignmentColumn (..),
    AssignmentIndirection (..),
    assignmentTargetNames,
    assignmentPartialRoots,
    assignmentTargetExpressions,
    assignmentExpressions,
    MutationModifier (..),
    UpdateStmt (..),
    UpdateOrAction (..),
    SqliteErrorPolicy (..),
    DeleteStmt (..),
    DeleteHistoryStmt (..),
    deleteHistoryCutoffExpr,
    DeleteTarget (..),
    DmlFilter (..),
    dmlFilterWhere,
    dmlFilterExpressions,
    MergeStmt (..),
    mergeShapeSource,
    MergeMatch (..),
    mergeMatchExpression,
    MergeClause (..),
    MergeAction (..),
) where

import Control.Monad (guard)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (isNothing, maybeToList)
import Occam.Core.Schema (InsertColumnOrder (..), SqliteErrorPolicy (..))
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Span (Located (..))

-- | INSERT/REPLACE with optional conflict, row alias, and RETURNING clauses.
data InsertStmt = InsertStmt
    { insertWith :: !(Maybe (Located WithClause))
    , insertPriority :: !(Maybe (Located InsertPriority))
    , insertModifier :: !(Maybe (Located InsertModifier))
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

-- | PostgreSQL identity override policy.
data InsertOverride = InsertOverrideSystem | InsertOverrideUser
    deriving (Eq, Show)

-- | Explicit PostgreSQL aliases for the pre- and post-modification rows.
data ReturningAlias = ReturningOld !(Located NamePart) | ReturningNew !(Located NamePart)
    deriving (Eq, Show)

-- | MySQL-family priority changes scheduling, not the single-session row effects.
data InsertPriority = InsertLowPriority | InsertHighPriority
    deriving (Eq, Ord, Show)

-- | Preserve @INSERT IGNORE@ separately from @INSERT OR IGNORE@.
data InsertModifier
    = InsertOrRollback
    | InsertOrAbort
    | InsertOrFail
    | InsertIgnore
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

-- | Assignments evaluated by a possible ON CONFLICT update.
insertConflictAssignments :: InsertStmt -> [Located Assignment]
insertConflictAssignments ins =
    [ assignment
    | L _ clause <- insertOnConflict ins
    , OnConflictDoUpdate assignments _ <- [onConflictAction clause]
    , assignment <- assignments
    ]

data Assignment = Assignment
    { assignTarget :: !(Located AssignmentTarget)
    , assignValue :: !(Located Expr)
    }
    deriving (Eq, Show)

-- | One target column or a parenthesized list assigned as a row.
data AssignmentTarget
    = AssignColumn !(Located AssignmentColumn)
    | AssignRow ![Located AssignmentColumn]
    deriving (Eq, Show)

{- | In a partial PostgreSQL target the root is a column, never a relation
qualifier. Other dialects may qualify a plain assignment column.
-}
data AssignmentColumn
    = AssignName !(Located Name)
    | AssignPath !(Located NamePart) !(NonEmpty (Located AssignmentIndirection))
    deriving (Eq, Show)

data AssignmentIndirection
    = AssignField !(Located NamePart)
    | AssignSubscript !(Located Expr)
    | AssignSlice !(Maybe (Located Expr)) !(Maybe (Located Expr))
    deriving (Eq, Show)

assignmentColumnsOf :: Assignment -> [Located AssignmentColumn]
assignmentColumnsOf assignment = case locValue (assignTarget assignment) of
    AssignColumn column -> [column]
    AssignRow columns -> columns

assignmentTargetNames :: Assignment -> [Located Name]
assignmentTargetNames = map (rootName . locValue) . assignmentColumnsOf
    where
        rootName (AssignName name) = name
        rootName (AssignPath root _) = L (locSpan root) (Name [root])

-- | Roots of read-modify-write targets, excluding whole-column writes.
assignmentPartialRoots :: Assignment -> [Located NamePart]
assignmentPartialRoots assignment =
    [root | L _ (AssignPath root _) <- assignmentColumnsOf assignment]

-- | Explicit executable expressions inside the target itself.
assignmentTargetExpressions :: Assignment -> [Located Expr]
assignmentTargetExpressions assignment =
    concat
        [concatMap (bounds . locValue) path | L _ (AssignPath _ path) <- assignmentColumnsOf assignment]
    where
        bounds (AssignField _) = []
        bounds (AssignSubscript index) = [index]
        bounds (AssignSlice lower upper) = maybeToList lower ++ maybeToList upper

{- | Expressions evaluated by the assignment (implicit old-column reads are
resolved separately against the write's target).
-}
assignmentExpressions :: Assignment -> [Located Expr]
assignmentExpressions assignment = assignmentTargetExpressions assignment ++ [assignValue assignment]

-- | Leading MySQL-family UPDATE and DELETE modifiers, in source order.
data MutationModifier = MutationLowPriority | DeleteQuick | MutationIgnore
    deriving (Eq, Show)

-- | UPDATE target, assignments, FROM, WHERE, ORDER BY, LIMIT, and RETURNING.
data UpdateStmt = UpdateStmt
    { updateWith :: !(Maybe (Located WithClause))
    , updateModifiers :: ![Located MutationModifier]
    , updateOrAction :: !(Maybe (Located UpdateOrAction))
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

-- | SQLite's supported statement-level UPDATE conflict action.
data UpdateOrAction = UpdateOrIgnore | UpdateOrReplace | UpdateOrError !SqliteErrorPolicy
    deriving (Eq, Show)

-- | DELETE target, USING, WHERE, ORDER BY, LIMIT, and RETURNING, including multi-table forms.
data DeleteStmt = DeleteStmt
    { deleteWith :: !(Maybe (Located WithClause))
    , deleteModifiers :: ![Located MutationModifier]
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

-- | MariaDB history pruning is not an ordinary DELETE.
data DeleteHistoryStmt = DeleteHistoryStmt
    { deleteHistoryWith :: !(Maybe (Located WithClause))
    , deleteHistoryTable :: !(Located Name)
    , deleteHistoryAlias :: !(Maybe (Located Alias))
    , deleteHistoryBefore :: !(Maybe (Located SystemTimePoint))
    }
    deriving (Eq, Show)

deleteHistoryCutoffExpr :: DeleteHistoryStmt -> Maybe (Located Expr)
deleteHistoryCutoffExpr = fmap (systemTimeExpr . locValue) . deleteHistoryBefore

-- | Optional ordinary WHERE versus the mandatory lightweight ClickHouse tail.
data DmlFilter
    = DmlOptionalWhere !(Maybe (Located Expr))
    | DmlLightweightFilter
        !(Maybe (Located PartitionSelection))
        !(Located Expr)
        !(Maybe (Located [Located SettingItem]))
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
        maybeToList (partitions >>= partitionSelectionExpr . locValue)
            ++ [predicate]
            ++ [settingValue setting | L _ items <- maybeToList settings, L _ setting <- items]

-- | One target in a MySQL/MariaDB multi-table DELETE.
data DeleteTarget = DeleteTarget
    { deleteTargetName :: !(Located Name)
    , deleteTargetHasStar :: !Bool
    }
    deriving (Eq, Ord, Show)

-- | MERGE source, match condition, WHEN clauses, and RETURNING.
data MergeStmt = MergeStmt
    { mergeWith :: !(Maybe (Located WithClause))
    , mergeOnly :: !Bool
    , mergeTarget :: !(Located Name)
    , mergeTargetAlias :: !(Maybe (Located Alias))
    , mergeSource :: !(Located TableRef)
    , mergeMatch :: !MergeMatch
    , mergeClauses :: ![Located MergeClause]
    , mergeReturningAliases :: ![Located ReturningAlias]
    , mergeReturning :: ![Located SelectItem]
    }
    deriving (Eq, Show)

-- | Match rows with a predicate or by equality on named columns of both inputs.
data MergeMatch
    = MergeOn !(Located Expr)
    | MergeUsing ![Located NamePart]
    deriving (Eq, Show)

mergeMatchExpression :: MergeMatch -> Maybe (Located Expr)
mergeMatchExpression = \case
    MergeOn expr -> Just expr
    MergeUsing _ -> Nothing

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
    | -- | Bound source output names, not synthetic assignments.
      MergeUpdateByName ![NamePart]
    | MergeInsertByName ![NamePart]
    | MergeUpdateByPosition !Int
    | MergeInsertByPosition !Int
    | MergeUpdateFrom !InsertColumnOrder
    | MergeInsertFrom !InsertColumnOrder
    | MergeInsert ![Located NamePart] ![Located Expr]
    | MergeInsertDefaultValues
    | MergeDelete
    | MergeDoNothing
    deriving (Eq, Show)

-- One physical relation supplies this shape. Its generation and writable
-- target are bound by the catalog, never guessed from the SQL spelling.
mergeShapeSource :: TableRef -> Maybe (Located Name)
mergeShapeSource ref = do
    plain ref
    case locValue (tableRefSource ref) of
        TableSourceName name -> pure name
        TableSourceSubquery (L _ query) -> do
            QueryBodySelect core <- pure (locValue (queryBody query))
            [L _ (SelectItem (L _ ExprStar) Nothing _)] <- pure (selectItems core)
            FromClause [L _ source] <- selectFrom core
            plain source
            TableSourceName name <- pure (locValue (tableRefSource source))
            pure name
        _ -> Nothing
    where
        plain source =
            guard
                ( null (tableRefJoins source)
                    && isNothing (tableRefOrdinality source)
                    && maybe True (null . aliasColumns . locValue) (tableRefAlias source)
                )

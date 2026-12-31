-- | Typed labels for intra-statement parser edits.
module Occam.Frontend.Edits.Label (
    EditLabel,
    editLabelText,
    chunkLabel,

    -- * Promotion and unwrapping
    promoteCteBody,
    unwrapDerivedQuery,

    -- * Clause and list removals
    removeColumnConstraint,
    removeAlterAction,
    removeCaseWhen,
    removeCaseElse,
    removeCte,
    removeDistinct,
    removeDistinctOnExpression,
    removeFetch,
    removeFromRelation,
    removeFunctionArgument,
    removeGroupBy,
    removeGroupByExpression,
    removeHaving,
    removeInList,
    removeJoin,
    removeLimit,
    removeOffset,
    removeOrderBy,
    removeOrderByExpression,
    removePrewhere,
    removeQualify,
    removeReturning,
    removeReturningExpression,
    removeSelectExpression,
    removeSettings,
    removeTableConstraint,
    removeTupleItem,
    removeUpdateAssignment,
    removeValuesRow,
    removeWhere,
    removeWindowFrame,
    removeWindowOrderBy,
    removeWindowOrderByExpression,
    removeWindowPartitionBy,
    removeWindowPartitionByExpression,
    removeWith,

    -- * Expression and type simplification
    simplifyBetween,
    simplifyBinaryExpression,
    simplifyCaseElse,
    simplifyCaseLiteral,
    simplifyCaseResult,
    simplifyCast,
    simplifyCastLiteral,
    simplifyDataType,
    simplifyExists,
    simplifyFunctionLiteral,
    simplifyFunctionToArgument,
    simplifyInList,
    simplifyInSubquery,
    simplifyIsNull,
    simplifyLike,
    simplifyLiteral,
    shrinkLiteral,
    simplifyParenthesizedExpression,
    simplifyScalarSubquery,
    simplifySetOperationLeft,
    simplifySetOperationRight,
    simplifyUnaryExpression,
    simplifyWindowSpecEmpty,
) where

import Data.Text (Text)

-- | A label attached to a parser edit.
newtype EditLabel = EditLabel Text
    deriving (Eq, Ord, Show)

-- | Render the label stored in parser edits and trace output.
editLabelText :: EditLabel -> Text
editLabelText (EditLabel label) = label

-- | Coarse chunk label for a comma-separated list edit.
chunkLabel :: EditLabel -> EditLabel
chunkLabel label
    | label == removeAlterAction = EditLabel "remove-alter-action-chunk"
    | label == removeCte = EditLabel "remove-cte-chunk"
    | label == removeValuesRow = EditLabel "remove-values_row-chunk"
    | label == removeSelectExpression = EditLabel "remove-select_expression-chunk"
    | label == removeFromRelation = EditLabel "remove-from-relation-chunk"
    | label == removeInList = EditLabel "remove-in_list-chunk"
    | label == removeTupleItem = EditLabel "remove-tuple_item-chunk"
    | label == removeFunctionArgument = EditLabel "remove-function_argument-chunk"
    | otherwise = EditLabel "remove-list-chunk"

-- Promotion and unwrapping

promoteCteBody :: EditLabel
promoteCteBody = EditLabel "promote-cte-body"

unwrapDerivedQuery :: EditLabel
unwrapDerivedQuery = EditLabel "unwrap-derived-query"

-- Clause and list removals

removeColumnConstraint :: EditLabel
removeColumnConstraint = EditLabel "remove-column_constraint"

removeAlterAction, removeCaseWhen, removeCaseElse :: EditLabel
removeAlterAction = EditLabel "remove-alter-action"
removeCaseWhen = EditLabel "remove-case-when"
removeCaseElse = EditLabel "remove-case-else"

removeCte :: EditLabel
removeCte = EditLabel "remove-cte"

removeDistinct :: EditLabel
removeDistinct = EditLabel "remove-distinct"

removeDistinctOnExpression :: EditLabel
removeDistinctOnExpression = EditLabel "remove-distinct_on_expression"

removeFetch :: EditLabel
removeFetch = EditLabel "remove-fetch"

removeFromRelation :: EditLabel
removeFromRelation = EditLabel "remove-from-relation"

removeFunctionArgument :: EditLabel
removeFunctionArgument = EditLabel "remove-function_argument"

removeGroupBy :: EditLabel
removeGroupBy = EditLabel "remove-group_by"

removeGroupByExpression :: EditLabel
removeGroupByExpression = EditLabel "remove-group_by_expression"

removeHaving :: EditLabel
removeHaving = EditLabel "remove-having"

removeInList :: EditLabel
removeInList = EditLabel "remove-in_list"

removeJoin :: EditLabel
removeJoin = EditLabel "remove-join"

removeLimit :: EditLabel
removeLimit = EditLabel "remove-limit"

removeOffset :: EditLabel
removeOffset = EditLabel "remove-offset"

removeOrderBy :: EditLabel
removeOrderBy = EditLabel "remove-order_by"

removeOrderByExpression :: EditLabel
removeOrderByExpression = EditLabel "remove-order_by_expression"

removePrewhere :: EditLabel
removePrewhere = EditLabel "remove-prewhere"

removeQualify :: EditLabel
removeQualify = EditLabel "remove-qualify"

removeReturning :: EditLabel
removeReturning = EditLabel "remove-returning"

removeReturningExpression :: EditLabel
removeReturningExpression = EditLabel "remove-returning_expression"

removeSelectExpression :: EditLabel
removeSelectExpression = EditLabel "remove-select_expression"

removeSettings :: EditLabel
removeSettings = EditLabel "remove-settings"

removeTableConstraint :: EditLabel
removeTableConstraint = EditLabel "remove-table_constraint"

removeTupleItem :: EditLabel
removeTupleItem = EditLabel "remove-tuple_item"

removeUpdateAssignment :: EditLabel
removeUpdateAssignment = EditLabel "remove-update_assignment"

removeValuesRow :: EditLabel
removeValuesRow = EditLabel "remove-values_row"

removeWhere :: EditLabel
removeWhere = EditLabel "remove-where"

removeWindowFrame :: EditLabel
removeWindowFrame = EditLabel "remove-window_frame"

removeWindowOrderBy :: EditLabel
removeWindowOrderBy = EditLabel "remove-window_order_by"

removeWindowOrderByExpression :: EditLabel
removeWindowOrderByExpression = EditLabel "remove-window_order_by_expression"

removeWindowPartitionBy :: EditLabel
removeWindowPartitionBy = EditLabel "remove-window_partition_by"

removeWindowPartitionByExpression :: EditLabel
removeWindowPartitionByExpression = EditLabel "remove-window_partition_by_expression"

removeWith :: EditLabel
removeWith = EditLabel "remove-with"

-- Expression and type simplification

simplifyBetween :: EditLabel
simplifyBetween = EditLabel "simplify-between"

simplifyBinaryExpression :: EditLabel
simplifyBinaryExpression = EditLabel "simplify-binary_expression"

simplifyCaseElse :: EditLabel
simplifyCaseElse = EditLabel "simplify-case_else"

simplifyCaseLiteral :: EditLabel
simplifyCaseLiteral = EditLabel "simplify-case_literal"

simplifyCaseResult :: EditLabel
simplifyCaseResult = EditLabel "simplify-case_result"

simplifyCast :: EditLabel
simplifyCast = EditLabel "simplify-cast"

simplifyCastLiteral :: EditLabel
simplifyCastLiteral = EditLabel "simplify-cast_literal"

simplifyDataType :: EditLabel
simplifyDataType = EditLabel "simplify-data_type"

simplifyExists :: EditLabel
simplifyExists = EditLabel "simplify-exists"

simplifyFunctionLiteral :: EditLabel
simplifyFunctionLiteral = EditLabel "simplify-function_literal"

simplifyFunctionToArgument :: EditLabel
simplifyFunctionToArgument = EditLabel "simplify-function_to_argument"

simplifyInList :: EditLabel
simplifyInList = EditLabel "simplify-in_list"

simplifyInSubquery :: EditLabel
simplifyInSubquery = EditLabel "simplify-in_subquery"

simplifyIsNull :: EditLabel
simplifyIsNull = EditLabel "simplify-is_null"

simplifyLike :: EditLabel
simplifyLike = EditLabel "simplify-like"

simplifyLiteral :: EditLabel
simplifyLiteral = EditLabel "simplify-literal"

shrinkLiteral :: EditLabel
shrinkLiteral = EditLabel "shrink-literal"

simplifyParenthesizedExpression :: EditLabel
simplifyParenthesizedExpression = EditLabel "simplify-parenthesized_expression"

simplifyScalarSubquery :: EditLabel
simplifyScalarSubquery = EditLabel "simplify-scalar-subquery"

simplifySetOperationLeft :: EditLabel
simplifySetOperationLeft = EditLabel "simplify-set_operation_left"

simplifySetOperationRight :: EditLabel
simplifySetOperationRight = EditLabel "simplify-set_operation_right"

simplifyUnaryExpression :: EditLabel
simplifyUnaryExpression = EditLabel "simplify-unary_expression"

simplifyWindowSpecEmpty :: EditLabel
simplifyWindowSpecEmpty = EditLabel "simplify-window_spec_empty"

-- | Query, SELECT, and FROM syntax nodes.
module Occam.Frontend.AST.Query (
    Query (..),
    QueryOrdering (..),
    QueryOrderItem (..),
    OrderFill (..),
    queryOrderItems,
    queryOrderingItems,
    queryHasOrderLocale,
    queryOrderExpressions,
    queryLimitExpressions,
    orderingHasFill,
    queryHasOrderFill,
    WithClause (..),
    WithItem (..),
    withCtes,
    Cte (..),
    CteBody (..),
    CteSearch (..),
    CteSearchOrder (..),
    CteCycle (..),
    MaterializedHint (..),
    QueryBody (..),
    queryBodyEndsInValues,
    SetOperator (..),
    SetQuantifier (..),
    SelectCore (..),
    QuerySample (..),
    SampleSize (..),
    SampleUnit (..),
    SampleMethod (..),
    SelectInto (..),
    SelectIntoScope (..),
    SelectQuantifier (..),
    MySQLSelectModifier (..),
    SelectItem (..),
    writtenOutputName,
    knownScalarOutput,
    GroupByClause (..),
    GroupByKeys (..),
    GroupByExpansion (..),
    groupByHasModifiers,
    GroupByQuantifier (..),
    GroupByItem (..),
    selectGroupBy,
    FromClause (..),
    TableRef (..),
    UnpivotSpec (..),
    FixedPivotSpec (..),
    tableRefHasMySQLModifiers,
    SqliteIndexHint (..),
    MySQLIndexHint (..),
    MySQLIndexAction (..),
    MySQLIndexHintScope (..),
    TableSample (..),
    tableSampleExpressions,
    MariaDBSystemTime (..),
    SystemTimePoint (..),
    SystemTimeUnit (..),
    tableRefSystemTimeExpressions,
    PivotStmt (..),
    pivotExpressions,
    TableSource (..),
    RowsFromItem (..),
    FunctionRecordColumn (..),
    JoinClause (..),
    JoinKind (..),
    AsofJoinDirection (..),
    JoinStrictness (..),
    JoinTarget (..),
    JoinRightInput (..),
    joinRightInput,
    tableSourceCarriesRowsFrom,
    joinRightCarriesRowsFrom,
    joinUsesSpecialMatching,
    joinContainsSpecialMatch,
    joinPairsByPosition,
    fromUsesPositionalJoin,
    ArrayJoinItem (..),
    JoinConstraint (..),
    LimitClause (..),
    LimitMode (..),
    queryHasLimitWithTies,
    LimitByClause (..),
    OffsetClause (..),
    queryHasFetchOrRowOffset,
    FetchClause (..),
    ForClause (..),
    ForStrength (..),
    LockWait (..),
    WindowDef (..),
    SettingItem (..),
) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (catMaybes, isJust, maybeToList)
import Occam.Frontend.AST.Expr
import {-# SOURCE #-} Occam.Frontend.AST.Statement (Statement)
import Occam.Frontend.Span (ByteSpan, Located (..))

-- ---------------------------------------------------------------------------
-- Queries
-- ---------------------------------------------------------------------------

-- | Query with optional WITH, query body, and trailing clauses.
data Query = Query
    { queryWith :: !(Maybe (Located WithClause))
    , queryBody :: !(Located QueryBody)
    , queryOrderBy :: !(Maybe (Located QueryOrdering))
    , queryLimit :: !(Maybe (Located LimitClause))
    , queryLimitBy :: !(Maybe (Located LimitByClause))
    , queryRowsExamined :: !(Maybe (Located Expr))
    , queryOffset :: !(Maybe (Located OffsetClause))
    , queryFetch :: !(Maybe (Located FetchClause))
    , queryFor :: ![Located ForClause]
    , querySettings :: !(Maybe (Located [Located SettingItem]))
    , queryFormat :: !(Maybe (Located NamePart))
    }
    deriving (Eq, Show)

-- | An explicit sort list or sorting by the entire query output.
data QueryOrdering
    = OrderByExpressions ![Located QueryOrderItem]
    | OrderByAll !(Maybe SortDirection) !(Maybe NullsOrder)
    | {- | The same bare syntax can sort by the lowercase column @all@ when
      ClickHouse disables projection-wide ordering.
      -}
      OrderByClickHouseAll !(Located NamePart) !(Maybe SortDirection) !(Maybe NullsOrder)
    deriving (Eq, Show)

-- | A query-level sort key. Window and aggregate ORDER BY use plain 'OrderItem'.
data QueryOrderItem = QueryOrderItem
    { queryOrderKey :: !(Located OrderItem)
    , queryOrderLocale :: !(Maybe (Located Literal))
    -- ^ ClickHouse collation locale, not a SQL expression or column reference.
    , queryOrderFill :: !(Maybe (Located OrderFill))
    }
    deriving (Eq, Show)

-- | ClickHouse row synthesis attached to one sort key, in grammar order.
data OrderFill = OrderFill
    { orderFillFrom :: !(Maybe (Located Expr))
    , orderFillTo :: !(Maybe (Located Expr))
    , orderFillStep :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

orderingItems :: QueryOrdering -> [Located QueryOrderItem]
orderingItems (OrderByExpressions items) = items
orderingItems OrderByAll {} = []
orderingItems OrderByClickHouseAll {} = []

orderingHasFill :: QueryOrdering -> Bool
orderingHasFill = any (isJust . queryOrderFill . locValue) . orderingItems

queryHasOrderFill :: Query -> Bool
queryHasOrderFill = maybe False (orderingHasFill . locValue) . queryOrderBy

-- | Sort keys alone, without the row-synthesis expressions.
queryOrderItems :: Query -> [Located OrderItem]
queryOrderItems = map (queryOrderKey . locValue) . queryOrderingItems

-- | All sort-key and row-synthesis expressions, in source order.
queryOrderExpressions :: Query -> [Located Expr]
queryOrderExpressions = concatMap (orderExpressions . locValue) . queryOrderingItems
    where
        orderExpressions item =
            orderExpr (locValue (queryOrderKey item))
                : maybe [] (fillExpressions . locValue) (queryOrderFill item)
        fillExpressions (OrderFill from to step) = catMaybes [from, to, step]

{- | Query pagination inputs in visitor order, including both comma
operands and the separate per-group limit and keys of LIMIT BY.
-}
queryLimitExpressions :: Query -> [Located Expr]
queryLimitExpressions q =
    foldMap (limitInputs . locValue) (queryLimit q)
        ++ foldMap (byInputs . locValue) (queryLimitBy q)
        ++ offsetInputs (queryOffset q)
        ++ maybeToList (queryFetch q >>= fetchCount . locValue)
        ++ maybeToList (queryRowsExamined q)
    where
        limitInputs lim = limitFirst lim : maybeToList (limitSecond lim)
        offsetInputs off = maybeToList (offsetCount . locValue <$> off)
        byInputs lb =
            limitInputs (locValue (limitByLimit lb))
                ++ offsetInputs (limitByOffset lb)
                ++ limitByExprs lb

-- | A locale is a sort modifier rather than an expression dependency.
queryHasOrderLocale :: Query -> Bool
queryHasOrderLocale = any (isJust . queryOrderLocale . locValue) . queryOrderingItems

queryOrderingItems :: Query -> [Located QueryOrderItem]
queryOrderingItems = maybe [] (orderingItems . locValue) . queryOrderBy

-- | ClickHouse @LIMIT ... [OFFSET ...] BY exprs@ per-group row-limit clause.
data LimitByClause = LimitByClause
    { limitByLimit :: !(Located LimitClause)
    , limitByOffset :: !(Maybe (Located OffsetClause))
    , limitByExprs :: ![Located Expr]
    }
    deriving (Eq, Show)

-- | One item in a @WITH@ clause: a relation CTE or a ClickHouse scalar alias.
data WithItem
    = WithCte !Cte
    | WithScalar !(Located Expr) !(Located NamePart)
    deriving (Eq, Show)

-- | WITH clause and its ordered CTE / scalar expression items.
data WithClause = WithClause
    { withRecursive :: !Bool
    , withItems :: ![Located WithItem]
    }
    deriving (Eq, Show)

-- | Relation CTEs declared by a @WITH@ clause, excluding scalar aliases.
withCtes :: WithClause -> [Located Cte]
withCtes clause = [L sp cte | L sp (WithCte cte) <- withItems clause]

-- | One common table expression.
data Cte = Cte
    { cteName :: !(Located NamePart)
    , cteColumns :: ![Located NamePart]
    , cteMaterialized :: !(Maybe MaterializedHint)
    , cteBody :: !(Located CteBody)
    , cteSearch :: !(Maybe (Located CteSearch))
    , cteCycle :: !(Maybe (Located CteCycle))
    }
    deriving (Eq, Show)

-- | CTE body that may be a query or a data-modifying statement.
data CteBody
    = CteQuery !(Located Query)
    | CteStatement !(Located Statement)
    deriving (Eq, Show)

-- | PostgreSQL recursive traversal order and its generated output column.
data CteSearch = CteSearch !CteSearchOrder ![Located NamePart] !(Located NamePart)
    deriving (Eq, Show)

data CteSearchOrder = CteSearchBreadthFirst | CteSearchDepthFirst
    deriving (Eq, Show)

{- | PostgreSQL adds a mark and path to the output; MariaDB restricts
repeated keys without adding either column.
-}
data CteCycle
    = PostgreSQLCteCycle
        ![Located NamePart]
        !(Located NamePart)
        !(Maybe (Located Expr, Located Expr))
        !(Located NamePart)
    | MariaDBCteCycleRestrict !(NonEmpty (Located NamePart))
    deriving (Eq, Show)

-- | Optional request to materialize or avoid materializing a CTE.
data MaterializedHint
    = Materialized
    | NotMaterialized
    deriving (Eq, Ord, Show)

-- | Query body form: SELECT, set operation, VALUES, TABLE, FROM-first, or parens.
data QueryBody
    = QueryBodySelect !SelectCore
    | QueryBodySet
        !SetOperator
        !SetQuantifier
        !(Located QueryBody)
        !(Located QueryBody)
    | QueryBodyValues ![[Located Expr]]
    | QueryBodyTable !(Located Name) !Bool
    | QueryBodyFrom !SelectCore
    | QueryBodyParen !(Located Query)
    deriving (Eq, Show)

-- | Set-combination operator joining two query bodies.
data SetOperator
    = SetUnion
    | SetUnionByName
    | SetIntersect
    | SetExcept
    deriving (Eq, Ord, Show)

-- | Whether the rightmost unparenthesized operand is a VALUES clause.
queryBodyEndsInValues :: QueryBody -> Bool
queryBodyEndsInValues (QueryBodyValues _) = True
queryBodyEndsInValues (QueryBodySet _ _ _ right) = queryBodyEndsInValues (locValue right)
queryBodyEndsInValues _ = False

-- | Set-operation duplicate policy, preserving whether it was omitted.
data SetQuantifier
    = SetAll
    | SetDistinct
    | SetDefault
    deriving (Eq, Ord, Show)

-- | SELECT target list and clauses before set operations and query tail.
data SelectCore = SelectCore
    { selectQuantifier :: !SelectQuantifier
    , selectMySQLModifiers :: ![Located MySQLSelectModifier]
    {- ^ Written MySQL-family modifiers, in source order. Duplicate policy
    is normalized separately: DISTINCTROW and DISTINCT both mean DISTINCT.
    -}
    , selectItems :: ![Located SelectItem]
    , selectInto :: !(Maybe (Located SelectInto))
    , selectFrom :: !(Maybe FromClause)
    , selectWhere :: !(Maybe (Located Expr))
    , selectPrewhere :: !(Maybe (Located (Located Expr)))
    , selectGrouping :: !(Maybe (Located GroupByClause))
    , selectHaving :: !(Maybe (Located Expr))
    , selectWindows :: ![Located WindowDef]
    , selectQualify :: !(Maybe (Located (Located Expr)))
    , selectSample :: !(Maybe (Located QuerySample))
    }
    deriving (Eq, Show)

-- | DuckDB sample specification shared by USING SAMPLE and TABLESAMPLE.
data QuerySample
    = QuerySampleInline !(Located SampleSize) !(Maybe (Located SampleMethod, Maybe (Located ByteString)))
    | QuerySampleParenthesized
        !(Maybe (Located SampleMethod))
        !(Located SampleSize)
        !(Maybe (Located ByteString))
    deriving (Eq, Show)

-- | Numeric size and the unit, if explicitly written.
data SampleSize = SampleSize !(Located ByteString) !(Maybe (Located SampleUnit))
    deriving (Eq, Show)

data SampleUnit = SamplePercent | SampleRows
    deriving (Eq, Show)

data SampleMethod = SampleSystem | SampleBernoulli | SampleReservoir
    deriving (Eq, Show)

-- | SELECT INTO destination: a relation with scope metadata or user variables.
data SelectInto
    = SelectInto !(Located Name) !SelectIntoScope !Bool
    | SelectIntoUserVars ![Located ByteString]
    deriving (Eq, Ord, Show)

-- | Persistence scope for a SELECT INTO relation target.
data SelectIntoScope
    = SelectIntoTemporary
    | SelectIntoUnlogged
    | SelectIntoPersistent
    deriving (Eq, Ord, Show)

-- | SELECT duplicate policy, including PostgreSQL DISTINCT ON expressions.
data SelectQuantifier
    = SelectAll
    | SelectDistinct
    | SelectDistinctOn ![Located Expr]
    | SelectDefault
    deriving (Eq, Show)

-- | SELECT prefix options (not set quantifiers or infix join operators).
data MySQLSelectModifier
    = MySQLSelectAll
    | MySQLSelectDistinct
    | MySQLSelectDistinctRow
    | MySQLSelectStraightJoin
    | MySQLSelectCalcFoundRows
    deriving (Eq, Show)

-- | One projection item, its optional alias, and whether @AS@ was written.
data SelectItem = SelectItem
    { selectItemExpr :: !(Located Expr)
    , selectItemAlias :: !(Maybe (Located Alias))
    , selectItemAsWritten :: !Bool
    }
    deriving (Eq, Show)

-- | Written alias or final column component, before any binder expansion.
writtenOutputName :: SelectItem -> Maybe (Located NamePart)
writtenOutputName item = case selectItemAlias item of
    Just al -> Just (aliasName (locValue al))
    Nothing -> case locValue (selectItemExpr item) of
        ExprColumn (L _ (Name parts)) -> case reverse parts of
            lastPart : _ -> Just lastPart
            [] -> Nothing
        _ -> Nothing

{- | COLUMNS, UNNEST, and expressions containing them can produce more
than one output, even though the prefix spells only one name.
-}
knownScalarOutput :: Expr -> Bool
knownScalarOutput = \case
    ExprColumn _ -> True
    ExprLiteral _ -> True
    ExprNull -> True
    ExprBoolean _ -> True
    ExprParam _ _ -> True
    ExprTypedQueryParam {} -> True
    ExprUnary _ e -> knownScalarOutput (locValue e)
    ExprBinary _ a b -> knownScalarOutput (locValue a) && knownScalarOutput (locValue b)
    ExprCast _ e _ -> knownScalarOutput (locValue e)
    ExprParen e -> knownScalarOutput (locValue e)
    ExprArray values -> all (knownScalarOutput . locValue) values
    _ -> False

{- | Explicit GROUP BY keys and any ClickHouse suffixes. Each suffix has its
own span, even when TOTALS is written before the expansion.
-}
data GroupByClause = GroupByClause
    { groupByKeys :: !GroupByKeys
    , groupByExpansion :: !(Maybe (Located GroupByExpansion))
    , groupByTotals :: !(Maybe ByteSpan)
    }
    deriving (Eq, Show)

{- | Keyword ALL by itself groups by projection keys; PostgreSQL's ALL or
DISTINCT instead quantifies an explicit list.
-}
data GroupByKeys
    = GroupByExpressions !(Maybe (Located GroupByQuantifier)) ![Located GroupByItem]
    | GroupByAllProjection
    deriving (Eq, Show)

-- | One grouping expansion for the entire key list, not a grouping item.
data GroupByExpansion
    = GroupByWithRollup
    | GroupByWithCube
    | GroupByPrefixRollup
    deriving (Eq, Ord, Show)

groupByHasModifiers :: GroupByClause -> Bool
groupByHasModifiers clause = isJust (groupByExpansion clause) || isJust (groupByTotals clause)

data GroupByQuantifier = GroupByKeepDuplicates | GroupByDropDuplicates
    deriving (Eq, Ord, Show)

-- | Explicit grouping expressions; projection-based grouping has no such list.
selectGroupBy :: SelectCore -> [Located GroupByItem]
selectGroupBy core = case selectGrouping core of
    Just (L _ GroupByClause {groupByKeys = GroupByExpressions _ items}) -> items
    _ -> []

{- | One element of a GROUP BY list.  Parentheses and the PostgreSQL-style
grouping constructs are kept structural instead of being folded into 'Expr':
an empty grouping set @()@ is 'GroupByParens' around an empty list, and
constructs may nest as allowed by PostgreSQL, DuckDB, and ClickHouse.
-}
data GroupByItem
    = GroupByExpr !(Located Expr)
    | GroupByDirected !(Located Expr) !(Located SortDirection)
    | GroupByParens ![Located GroupByItem]
    | GroupByGroupingSets ![Located GroupByItem]
    | GroupByRollup ![Located GroupByItem]
    | GroupByCube ![Located GroupByItem]
    deriving (Eq, Show)

-- | Comma-separated top-level FROM references.
newtype FromClause = FromClause
    { fromItems :: [Located TableRef]
    }
    deriving (Eq, Show)

-- | One FROM item: ONLY/descendant markers, source, alias, sample, FINAL, and join chain.
data TableRef = TableRef
    { tableRefOnly :: !Bool
    , tableRefSource :: !(Located TableSource)
    , tableRefIncludeDescendants :: !Bool
    , tableRefOrdinality :: !(Maybe ByteSpan)
    , tableRefRowsFromDefinition :: !(Maybe (Located (NonEmpty (Located FunctionRecordColumn))))
    , tableRefAlias :: !(Maybe (Located Alias))
    , tableRefFinal :: !Bool
    , tableRefSample :: !(Maybe (Located TableSample))
    , tableRefIndexHint :: !(Maybe (Located SqliteIndexHint))
    , tableRefSystemTime :: !(Maybe (Located MariaDBSystemTime))
    , tableRefMySQLPartitions :: !(Maybe (Located [Located NamePart]))
    , tableRefMySQLIndexHints :: ![Located MySQLIndexHint]
    , tableRefJoins :: ![Located JoinClause]
    }
    deriving (Eq, Show)

-- | Access modifiers that require the named relation's catalog and row history.
tableRefHasMySQLModifiers :: TableRef -> Bool
tableRefHasMySQLModifiers ref = isJust (tableRefMySQLPartitions ref) || not (null (tableRefMySQLIndexHints ref))

-- | SQLite plan requirement for a named table.
data SqliteIndexHint = IndexedBy !(Located NamePart) | NotIndexed
    deriving (Eq, Show)

{- | A legacy MySQL-family optimizer hint on a named table. This is not a
row filter. The list is empty only for USE and scope is optional.
-}
data MySQLIndexHint = MySQLIndexHint
    { mysqlIndexAction :: !MySQLIndexAction
    , mysqlIndexHintScope :: !(Maybe (Located MySQLIndexHintScope))
    , mysqlIndexHintNames :: ![Located NamePart]
    }
    deriving (Eq, Show)

data MySQLIndexAction = MySQLUseIndex | MySQLForceIndex | MySQLIgnoreIndex
    deriving (Eq, Show)

data MySQLIndexHintScope = MySQLIndexJoin | MySQLIndexOrder | MySQLIndexGroup
    deriving (Eq, Show)

-- | Sampling is attached to its table factor, not to the enclosing SELECT.
data TableSample
    = PostgreSQLTableSample !(Located Name) ![Located Expr] !(Maybe (Located Expr))
    | DuckDBTableSample !QuerySample
    | ClickHouseSample !(Located Expr) !(Maybe (Located Expr))
    deriving (Eq, Show)

-- | Every sampling expression, in source order. DuckDB sizes and seeds are constants.
tableSampleExpressions :: TableSample -> [Located Expr]
tableSampleExpressions (PostgreSQLTableSample _ args seed) = args ++ maybeToList seed
tableSampleExpressions (DuckDBTableSample _) = []
tableSampleExpressions (ClickHouseSample amount offset) = amount : maybeToList offset

-- | MariaDB's single snapshot, full history, and two endpoint conventions.
data MariaDBSystemTime
    = SystemTimeAsOf !(Located SystemTimePoint)
    | SystemTimeAll
    | SystemTimeFromTo !(Located SystemTimePoint) !(Located SystemTimePoint)
    | SystemTimeBetween !(Located SystemTimePoint) !(Located SystemTimePoint)
    deriving (Eq, Show)

data SystemTimePoint = SystemTimePoint
    { systemTimeUnit :: !(Maybe (Located SystemTimeUnit))
    , systemTimeExpr :: !(Located Expr)
    }
    deriving (Eq, Show)

data SystemTimeUnit = SystemTimeTimestamp | SystemTimeTransaction
    deriving (Eq, Show)

tableRefSystemTimeExpressions :: TableRef -> [Located Expr]
tableRefSystemTimeExpressions tr = case locValue <$> tableRefSystemTime tr of
    Just (SystemTimeAsOf point) -> [value point]
    Just (SystemTimeFromTo start end) -> [value start, value end]
    Just (SystemTimeBetween start end) -> [value start, value end]
    Just SystemTimeAll -> []
    Nothing -> []
    where
        value = systemTimeExpr . locValue

-- | Shared syntax for standalone and parenthesized DuckDB PIVOT/UNPIVOT.
data PivotStmt = PivotStmt
    { pivotIsUnpivot :: !Bool
    , pivotSource :: !(Located TableRef)
    , pivotOn :: ![Located Expr]
    , pivotIn :: ![Located Expr]
    , pivotUsing :: ![Located SelectItem]
    , pivotGroupBy :: ![Located Expr]
    , pivotIntoName :: !(Maybe (Located NamePart))
    , pivotIntoValue :: !(Maybe (Located NamePart))
    }
    deriving (Eq, Show)

-- | Expressions evaluated by either spelling context of a simplified transform.
pivotExpressions :: PivotStmt -> [Located Expr]
pivotExpressions p = pivotOn p ++ pivotIn p ++ map (selectItemExpr . locValue) (pivotUsing p) ++ pivotGroupBy p

-- | A relation or row-producing expression in FROM.
data TableSource
    = TableSourceName !(Located Name)
    | TableSourceSubquery !(Located Query)
    | TableSourceValues ![[Located Expr]]
    | TableSourceFunction !(Located FunctionCall)
    | TableSourceRowsFrom !(NonEmpty (Located RowsFromItem))
    | TableSourceSpecialFunc !(Located Name) ![Located Expr]
    | TableSourceParens !FromClause
    | TableSourceLateral !(Located TableSource)
    | TableSourceFixedPivot !(Located TableSource) !(Maybe (Located Alias)) !FixedPivotSpec
    | TableSourceSimplifiedPivot !(Located PivotStmt)
    | TableSourceUnpivot !(Located TableSource) !(Maybe (Located Alias)) !UnpivotSpec
    deriving (Eq, Show)

{- | The single-value, explicitly named form of standard UNPIVOT. The original
input scope is separate from the output. Names in the selection are allowed
to repeat (each occurrence emits a row); consumed columns disappear once.
-}
data UnpivotSpec = UnpivotSpec
    { unpivotIncludeNulls :: !Bool
    , unpivotValueName :: !(Located NamePart)
    , unpivotLabelName :: !(Located NamePart)
    , unpivotSelections :: ![(Located NamePart, Maybe (Located NamePart))]
    , unpivotOutputNames :: !(Maybe [NamePart])
    }
    deriving (Eq, Show)

-- | Single aggregate and fixed literal keys in standard PIVOT.
data FixedPivotSpec = FixedPivotSpec
    { fixedPivotAggregate :: !(Located Expr)
    , fixedPivotAggregateAlias :: !(Maybe (Located NamePart))
    , fixedPivotKey :: !(Located NamePart)
    , fixedPivotEntries :: ![(Located Expr, Maybe (Located NamePart))]
    , fixedPivotOutputs :: !(Maybe [NamePart])
    }
    deriving (Eq, Show)

-- | One child of PostgreSQL ROWS FROM, optionally declaring its RECORD result.
data RowsFromItem = RowsFromItem
    { rowsFromCall :: !(Located FunctionCall)
    , rowsFromDefinition :: !(Maybe (Located (NonEmpty (Located FunctionRecordColumn))))
    }
    deriving (Eq, Show)

-- | A table function RECORD attribute (not a CREATE TABLE column definition).
data FunctionRecordColumn = FunctionRecordColumn
    { functionRecordColumnName :: !(Located NamePart)
    , functionRecordColumnType :: !(Located TypeName)
    , functionRecordColumnCollation :: !(Maybe (Located Name))
    }
    deriving (Eq, Show)

-- | One JOIN clause with modifiers, kind, target, and constraint.
data JoinClause = JoinClause
    { joinNatural :: !Bool
    , joinGlobal :: !Bool
    , joinStrictness :: !(Maybe (Located JoinStrictness))
    , joinKind :: !JoinKind
    , joinTarget :: !JoinTarget
    , joinConstraint :: !(Maybe JoinConstraint)
    }
    deriving (Eq, Show)

-- | Join family. DuckDB ASOF and ClickHouse ARRAY are not ordinary joins.
data JoinKind
    = JoinInner
    | JoinStraight
    | JoinSemi
    | JoinAnti
    | JoinLeft
    | JoinRight
    | JoinFull
    | JoinCross
    | JoinPositional
    | JoinPaste
    | JoinAsof !AsofJoinDirection
    | JoinArray !Bool
    deriving (Eq, Ord, Show)

{- | DuckDB ASOF JOIN: a bare ASOF has the same direction as ASOF INNER.
ClickHouse instead uses its ordinary join direction with 'JoinStrictAsof'.
-}
data AsofJoinDirection = AsofInner | AsofLeft | AsofRight | AsofFull | AsofSemi | AsofAnti
    deriving (Eq, Ord, Show)

{- | Explicit ClickHouse matching policy, separate from the join direction.
Unlike DuckDB's filtering joins, ClickHouse SEMI/ANTI expose both inputs.
-}
data JoinStrictness
    = JoinStrictAll
    | JoinStrictAny
    | JoinStrictSemi
    | JoinStrictAnti
    | JoinStrictAsof
    deriving (Eq, Ord, Show)

-- | Table-reference join target or ClickHouse ARRAY JOIN item list.
data JoinTarget
    = JoinTargetTable !(Located TableRef)
    | JoinTargetArray ![Located ArrayJoinItem]
    deriving (Eq, Show)

{- | The left input remains exposed to the surrounding query. The right table
participates in matching in both cases, but only 'JoinOutputTable' also
exposes its bindings to the surrounding query. ARRAY JOIN has expressions
rather than a right table input.
-}
data JoinRightInput
    = JoinOutputTable !(Located TableRef)
    | JoinMatchOnlyTable !(Located TableRef)
    | JoinArrayExpressions ![Located ArrayJoinItem]
    deriving (Eq, Show)

-- | Structural exposure of a join. This does not resolve catalog names or keys.
joinRightInput :: JoinClause -> JoinRightInput
joinRightInput j = case (joinKind j, joinTarget j) of
    (JoinSemi, JoinTargetTable rhs) -> JoinMatchOnlyTable rhs
    (JoinAnti, JoinTargetTable rhs) -> JoinMatchOnlyTable rhs
    (JoinAsof AsofSemi, JoinTargetTable rhs) -> JoinMatchOnlyTable rhs
    (JoinAsof AsofAnti, JoinTargetTable rhs) -> JoinMatchOnlyTable rhs
    (_, JoinTargetTable rhs) -> JoinOutputTable rhs
    (_, JoinTargetArray exprs) -> JoinArrayExpressions exprs

{- | Whether this join input exposes a direct zipped ROWS FROM group.
A grouped join shares the input tree; a subquery has its own query block.
-}
tableSourceCarriesRowsFrom :: TableSource -> Bool
tableSourceCarriesRowsFrom = \case
    TableSourceRowsFrom _ -> True
    TableSourceLateral (L _ inner) -> tableSourceCarriesRowsFrom inner
    TableSourceUnpivot (L _ inner) _ _ -> tableSourceCarriesRowsFrom inner
    TableSourceFixedPivot (L _ inner) _ _ -> tableSourceCarriesRowsFrom inner
    TableSourceParens (FromClause refs) -> any (refCarriesRowsFrom . locValue) refs
    _ -> False

joinRightCarriesRowsFrom :: JoinClause -> Bool
joinRightCarriesRowsFrom j = case joinRightInput j of
    JoinOutputTable (L _ rhs) -> refCarriesRowsFrom rhs
    _ -> False

refCarriesRowsFrom :: TableRef -> Bool
refCarriesRowsFrom ref =
    tableSourceCarriesRowsFrom (locValue (tableRefSource ref))
        || any (joinRightCarriesRowsFrom . locValue) (tableRefJoins ref)

-- The engines pad or truncate differently, but both consume
-- rows by position rather than matching column values.
joinPairsByPosition :: JoinClause -> Bool
joinPairsByPosition j = joinKind j `elem` [JoinPaste, JoinPositional]

-- | Matching beyond a normal product of the pairs satisfying ON/USING.
joinUsesSpecialMatching :: JoinClause -> Bool
joinUsesSpecialMatching j =
    case joinKind j of
        JoinAsof _ -> True
        _ | joinPairsByPosition j -> True
        _ -> case joinRightInput j of
            JoinMatchOnlyTable _ -> True
            _ -> maybe False ((/= JoinStrictAll) . locValue) (joinStrictness j)

-- | A special match in this join tree (including grouped joins, not subqueries).
joinContainsSpecialMatch :: JoinClause -> Bool
joinContainsSpecialMatch j =
    joinUsesSpecialMatching j || case joinRightInput j of
        JoinOutputTable (L _ rhs) -> tableRefContainsSpecialMatch rhs
        _ -> False

tableRefContainsSpecialMatch :: TableRef -> Bool
tableRefContainsSpecialMatch ref =
    any (joinContainsSpecialMatch . locValue) (tableRefJoins ref)
        || sourceContainsSpecialMatch (locValue (tableRefSource ref))
    where
        sourceContainsSpecialMatch = \case
            TableSourceParens (FromClause refs) -> any (tableRefContainsSpecialMatch . locValue) refs
            TableSourceLateral (L _ inner) -> sourceContainsSpecialMatch inner
            TableSourceUnpivot (L _ inner) _ _ -> sourceContainsSpecialMatch inner
            TableSourceFixedPivot (L _ inner) _ _ -> sourceContainsSpecialMatch inner
            _ -> False

{- | A positional join changes the pairing across its FROM block, including any
parenthesized join groups. Inline subqueries get their own FROM edits.
-}
fromUsesPositionalJoin :: FromClause -> Bool
fromUsesPositionalJoin (FromClause refs) = any table refs
    where
        table (L _ ref) = source (tableRefSource ref) || any join (tableRefJoins ref)
        join (L _ j) =
            joinPairsByPosition j || case joinTarget j of
                JoinTargetTable rhs -> table rhs
                JoinTargetArray _ -> False
        source (L _ src) = case src of
            TableSourceParens fc -> fromUsesPositionalJoin fc
            TableSourceLateral inner -> source inner
            TableSourceUnpivot inner _ _ -> source inner
            TableSourceFixedPivot inner _ _ -> source inner
            _ -> False

-- | ARRAY JOIN expression and optional output name.
data ArrayJoinItem = ArrayJoinItem
    { arrayJoinExpr :: !(Located Expr)
    , arrayJoinAlias :: !(Maybe (Located NamePart))
    }
    deriving (Eq, Show)

-- | Join predicate expressed as @ON@ or a @USING@ column list.
data JoinConstraint
    = JoinOn !(Located Expr)
    | JoinUsing ![Located NamePart]
    deriving (Eq, Show)

-- | LIMIT in rows or, in DuckDB query tails, as a percentage.
data LimitClause = LimitClause
    { limitFirst :: !(Located Expr)
    , limitSecond :: !(Maybe (Located Expr))
    , limitCommaForm :: !Bool
    , limitMode :: !LimitMode
    }
    deriving (Eq, Show)

{- | A LIMIT suffix is distinct from the FETCH grammar's endings.
Keep the WITH span so an invalid tie modifier can be diagnosed at its token.
-}
data LimitMode
    = LimitRows
    | LimitPercent
    | LimitWithTies !ByteSpan
    deriving (Eq, Show)

queryHasLimitWithTies :: Query -> Bool
queryHasLimitWithTies query =
    case limitMode . locValue <$> queryLimit query of
        Just (LimitWithTies _) -> True
        _ -> False

-- | A keyword OFFSET. The containing span includes OFFSET and any ROW(S).
data OffsetClause = OffsetClause
    { offsetCount :: !(Located Expr)
    , offsetRowKeyword :: !(Maybe ByteSpan)
    }
    deriving (Eq, Show)

-- | FETCH FIRST/NEXT clause. Retain the WITH token for scope diagnostics.
data FetchClause = FetchClause
    { fetchCount :: !(Maybe (Located Expr))
    , fetchWithTies :: !(Maybe ByteSpan)
    }
    deriving (Eq, Show)

-- | Identify FETCH or a written ROW(S) offset separately from bare OFFSET.
queryHasFetchOrRowOffset :: Query -> Bool
queryHasFetchOrRowOffset q =
    isJust (queryFetch q)
        || any (isJust . offsetRowKeyword . locValue) (queryOffset q)

-- | FOR or LOCK IN SHARE MODE locking clause.
data ForClause = ForClause
    { forStrength :: !ForStrength
    , forTables :: ![Located Name]
    , forWait :: !(Maybe (Located LockWait))
    }
    deriving (Eq, Show)

-- | Row-locking form, including the separately written legacy share form.
data ForStrength
    = ForUpdate
    | ForShare
    | LockInShareMode
    | ForNoKeyUpdate
    | ForKeyShare
    deriving (Eq, Ord, Show)

-- | Mutually exclusive lock-wait suffixes; a numeric timeout keeps its spelling.
data LockWait = LockNoWait | LockSkipLocked | LockWaitSeconds !(Located ByteString)
    deriving (Eq, Show)

-- | Named window and its inline window specification.
data WindowDef = WindowDef
    { windowDefName :: !(Located NamePart)
    , windowDefSpec :: !WindowSpec
    }
    deriving (Eq, Show)

-- | Query setting assignment retained as a name and expression pair.
data SettingItem = SettingItem
    { settingName :: !(Located Name)
    , settingValue :: !(Located Expr)
    }
    deriving (Eq, Show)

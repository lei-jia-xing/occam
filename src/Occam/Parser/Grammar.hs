{- | Typed declarative per-DBMS grammar profiles.

Each DBMS module under @Occam.Frontend.Parser.Dialect.*@ populates a
'GrammarProfile' targeting the latest stable upstream grammar without a runtime
server-version axis or scattered boolean dialect checks.
-}
module Occam.Parser.Grammar (
    Support (..),
    isSupported,
    ObjectTargetKind (..),
    OnTablePolicy (..),
    CreateObjectSpec (..),
    unsupportedCreateSpec,
    DropObjectSpec (..),
    unsupportedDropSpec,
    StatsParamKind (..),
    StatisticsGrammar (..),
    EngineClauseMode (..),
    DefaultExprPolicy (..),
    TableOptionGrammar (..),
    TableGrammar (..),
    IndexGrammar (..),
    IndexCollationStyle (..),
    TriggerBodyStyle (..),
    mysqlFamilyTriggerHeader,
    RoutineSyntaxStyle (..),
    TypeDdlStyle (..),
    ObjectDdlGrammar (..),
    AlterGrammar (..),
    DropGrammar (..),
    RowLockingGrammar (..),
    SelectTrailingCommaRule (..),
    SelectIntoMode (..),
    FetchStyle (..),
    GroupByModifierStyle (..),
    ValuesRowStyle (..),
    TableValuedFuncPolicy (..),
    LateralStyle (..),
    QueryGrammar (..),
    CteTraversalStyle (..),
    QueryTailStyle (..),
    TableSampleStyle (..),
    SetOperationStyle (..),
    DmlLimitStyle (..),
    InsertModifierStyle (..),
    AssignmentTargetStyle (..),
    WithDml (..),
    UpdateDeleteStyle (..),
    DmlGrammar (..),
    NamedArgStyle (..),
    OverFuncRestriction (..),
    StarModifierStyle (..),
    IntervalStyle (..),
    BraceExprStyle (..),
    ExprGrammar (..),
    InRhsStyle (..),
    CollationStyle (..),
    SymbolicOperatorStyle (..),
    MySQLPipesMode (..),
    VacuumStyle (..),
    AttachDetachStyle (..),
    PrepareStyle (..),
    DoStyle (..),
    CallStyle (..),
    ReindexStyle (..),
    UtilityGrammar (..),
    OptimizeStyle (..),
    SetValueRule (..),
    SessionGrammar (..),
    TxBeginStyle (..),
    TxModeStyle (..),
    TxCompletionStyle (..),
    TransactionGrammar (..),
    ExtractFieldStyle (..),
    JsonTableExistsBehaviorStyle (..),
    NullTreatmentStyle (..),
    BuiltinGrammar (..),
    SplitterGrammar (..),
    GrammarProfile (..),
    defaultBaseGrammar,
    createSpecOf,
    dropSpecOf,
) where

import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set

{- | Tri-state support tier for a syntactic production or clause.

* 'Native': parsed AND modeled cleanly into semantic facts (zero global fence).
* 'ParseOnly': parsed faithfully according to upstream grammar, conservatively
  fenced with narrowest sound barrier scope in semantics.
* 'Unsupported': rejected at parse time (@ParseUnsupported@).
-}
data Support
    = Native
    | ParseOnly
    | Unsupported
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | True when a syntactic construct is accepted by the parser ('Native' or 'ParseOnly').
isSupported :: Support -> Bool
isSupported = (/= Unsupported)

-- | Object kinds handled declaratively across CREATE and DROP grammar specs.
data ObjectTargetKind
    = ObjTable
    | ObjIndex
    | ObjView
    | ObjMaterializedView
    | ObjSequence
    | ObjSchema
    | ObjDatabase
    | ObjStatistics
    | ObjMacro
    | ObjPolicy
    | ObjRule
    | ObjTrigger
    | ObjFunction
    | ObjProcedure
    | ObjAggregate
    | ObjExtension
    | ObjConversion
    | ObjEvent
    | ObjDomain
    | ObjType
    | ObjDictionary
    | ObjSecret
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Whether @DROP <obj> ... ON <table>@ is forbidden, optional, or required.
data OnTablePolicy
    = OnTableForbidden
    | OnTableOptional
    | OnTableRequired
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Declarative CREATE support matrix for one 'ObjectTargetKind'.
data CreateObjectSpec = CreateObjectSpec
    { cosCreate :: !Support
    , cosOrReplace :: !Support
    , cosTemporary :: !Support
    , cosUnlogged :: !Support
    }
    deriving (Eq, Ord, Show)

-- | Baseline unsupported CREATE spec.
unsupportedCreateSpec :: CreateObjectSpec
unsupportedCreateSpec =
    CreateObjectSpec
        { cosCreate = Unsupported
        , cosOrReplace = Unsupported
        , cosTemporary = Unsupported
        , cosUnlogged = Unsupported
        }

-- | Declarative DROP support matrix for one 'ObjectTargetKind'.
data DropObjectSpec = DropObjectSpec
    { dosDrop :: !Support
    , dosTemporary :: !Support
    , dosOnTable :: !OnTablePolicy
    }
    deriving (Eq, Ord, Show)

-- | Baseline unsupported DROP spec.
unsupportedDropSpec :: DropObjectSpec
unsupportedDropSpec =
    DropObjectSpec
        { dosDrop = Unsupported
        , dosTemporary = Unsupported
        , dosOnTable = OnTableForbidden
        }

-- | Shape of optimizer-statistics parameter lists.
data StatsParamKind
    = StatsParamNone
    | StatsParamPg
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

{- | Declarative specification for @CREATE/DROP STATISTICS@.
Upstream doc: https://www.postgresql.org/docs/18/sql-createstatistics.html
Upstream source: REL_18_0 gram.y#L4707
-}
data StatisticsGrammar = StatisticsGrammar
    { statsParamKind :: !StatsParamKind
    , statsSupportedKinds :: !(Set ByteString)
    }
    deriving (Eq, Ord, Show)

-- | Syntax form of the table/view @ENGINE@ clause.
data EngineClauseMode
    = EngineNone
    | EngineTableOption
    | EngineClickHouseExpr
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Dialect validation rule for column @DEFAULT@ expressions.
data DefaultExprPolicy
    = DefaultExprAny
    | DefaultExprMySQLValid
    | DefaultExprSqliteLiteralOrParen
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

{- | Declarative table-option rules shared by @CREATE TABLE@ and @ALTER TABLE@.
Upstream doc: https://www.postgresql.org/docs/18/sql-createtable.html
Upstream source: REL_18_0 gram.y#L3612,#L3814; mysql-8.4.11 sql_yacc.yy#L3217; mariadb-11.4.13 sql_yacc.yy#L2494,#L6101; v26.8.7.19-lts ParserCreateQuery.cpp#L750
-}
data TableOptionGrammar = TableOptionGrammar
    { tblOptAllowComma :: !Bool
    , tblOptEngineMode :: !EngineClauseMode
    , tblOptCharset :: !Support
    , tblOptAutoIncrement :: !Support
    , tblOptMySQLCommon :: !Support
    , tblOptMySQLOnly :: !Support
    , tblOptClickHouseClauses :: !Support
    , tblOptSqliteStrict :: !Support
    , tblOptSqliteRowid :: !Support
    , tblOptPgInherits :: !Support
    , tblOptPgPartitionBy :: !Support
    , tblOptSettings :: !Support
    }
    deriving (Eq, Ord, Show)

{- | Declarative @CREATE TABLE@, column definition, and constraint rules.
Upstream doc: https://www.postgresql.org/docs/18/sql-createtable.html
Upstream source: REL_18_0 gram.y#L3612,#L3814; mysql-8.4.11 sql_yacc.yy#L3217; mariadb-11.4.13 sql_yacc.yy#L2494,#L6101; version-3.53.3 parse.y#L208; v26.8.7.19-lts ParserCreateQuery.cpp#L599,#L750,#L1354
-}
data TableGrammar = TableGrammar
    { tblVirtualTable :: !Support
    , tblTempKeywordAllowed :: !Support
    , tblEmptyColumnList :: !Support
    , tblCtasWithoutAs :: !Support
    , tblStandaloneLike :: !Support
    , tblPartitionOf :: !Support
    , tblCtasColumnList :: !Support
    , tblCtasWithData :: !Support
    , tblMaxRelationParts :: !(Maybe Int)
    , tblTableCheckRequiresParens :: !Bool
    , tblColumnConstraintNamed :: !Support
    , tblColumnDefaultPolicy :: !DefaultExprPolicy
    , tblColumnSortedPrimaryKey :: !Support
    , tblColumnKeyAttr :: !Support
    , tblColumnGeneratedIdentity :: !Support
    , tblColumnOnUpdate :: !Support
    , tblColumnEphemeral :: !Support
    , tblColumnSettings :: !Support
    , tblColumnOnConflict :: !Support
    , tblForeignKeyAllowSchemaQual :: !Support
    , tblForeignKeyDeferrable :: !Support
    , tblForeignKeyTiming :: !Support
    , tblTemporalKeys :: !Support
    , tblForeignKeyForbiddenActions :: !(Set ByteString)
    , tblInlineIndexMethod :: !Support
    , tblInlineFulltextIndex :: !Support
    , tblInlineConstraintUsingIndex :: !Support
    , tblInlineSkippingIndex :: !Support
    , tblInlineProjection :: !Support
    , tblPeriodFor :: !Support
    , tblGeneratedRowStartEnd :: !Support
    , tblClickHouseColumnClauses :: !Support
    , tblPartitionSpecs :: !Support
    , tblAutoRangePartitions :: !Support
    , tblOptions :: !TableOptionGrammar
    }
    deriving (Eq, Ord, Show)

{- | Declarative @CREATE INDEX@ and index key-part grammar.
Upstream doc: https://www.postgresql.org/docs/18/sql-createindex.html
Upstream source: REL_18_0 gram.y#L4707; version-3.53.3 parse.y#L211
-}
data IndexGrammar = IndexGrammar
    { idxUnnamed :: !Support
    , idxConcurrently :: !Support
    , idxIfNotExists :: !Support
    , idxNameAllowSchemaQual :: !Support
    , idxOwnerAllowSchemaQual :: !Support
    , idxKeyNullsOrder :: !Support
    , idxFulltext :: !Support
    , idxUsingMethod :: !Support
    , idxUsingOutsideOwner :: !Support
    , idxInclude :: !Support
    , idxNullsNotDistinct :: !Support
    , idxWherePredicate :: !Support
    , idxPrefixLength :: !Support
    , idxExpressionKeys :: !Support
    , idxKeyCollation :: !IndexCollationStyle
    , idxClickHouseTypeGranularity :: !Support
    }
    deriving (Eq, Ord, Show)

-- | Syntax of an index-key collation suffix.
data IndexCollationStyle
    = IndexCollationNone
    | IndexCollationQualifiedName
    | IndexCollationSQLite
    deriving (Eq, Ord, Show)

-- | Body form of @CREATE TRIGGER@.
data TriggerBodyStyle
    = TriggerBodyUnsupported
    | TriggerBodyPgExecute
    | TriggerBodySqliteBeginEnd
    | TriggerBodyMySQL
    | TriggerBodyMariaDB
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

{- | These dialects use the same row-trigger header, apart from MariaDB's
extended event grammar (not yet modeled).
-}
mysqlFamilyTriggerHeader :: TriggerBodyStyle -> Bool
mysqlFamilyTriggerHeader style = style == TriggerBodyMySQL || style == TriggerBodyMariaDB

-- | Parameter/body syntax style of @CREATE FUNCTION / PROCEDURE@.
data RoutineSyntaxStyle
    = RoutineUnsupported
    | RoutinePgStyle
    | RoutineMySQLFamilyStyle
    | RoutineClickHouseLambdaStyle
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Syntax family for @CREATE TYPE@.
data TypeDdlStyle
    = TypeDdlNone
    | TypeDdlPg
    | TypeDdlDuckDB
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

{- | Declarative non-table @CREATE@ object rules.
Upstream doc: https://www.postgresql.org/docs/18/sql-commands.html
Upstream source: REL_18_0 gram.y#L4707,#L5900,#L6014,#L6390,#L8195,#L8360,#L11617; mysql-8.4.11 sql_yacc.yy#L3269; v26.8.7.19-lts ParserCreateQuery.cpp#L1565
-}
data ObjectDdlGrammar = ObjectDdlGrammar
    { objSpecs :: !(Map ObjectTargetKind CreateObjectSpec)
    , objViewAlgorithm :: !Support
    , objViewTo :: !Support
    , objViewEngine :: !Support
    , objViewSettings :: !Support
    , objViewCheckOption :: !Support
    , objMatViewPopulate :: !Support
    , objTriggerInsteadOf :: !Support
    , objTriggerReferencing :: !Support
    , objTriggerOptionalEach :: !Bool
    , objTriggerForEachStatement :: !Support
    , objTriggerWhen :: !Support
    , objTriggerWhenRequireParen :: !Bool
    , objTriggerTruncate :: !Support
    , objTriggerMultiEvent :: !Support
    , objTriggerBody :: !TriggerBodyStyle
    , objRoutineStyle :: !RoutineSyntaxStyle
    , objRoutineRejectReservedName :: !Bool
    , objRoutineParamModes :: !(Set ByteString)
    , objTypeStyle :: !TypeDdlStyle
    , objTypeIfNotExists :: !Support
    }
    deriving (Eq, Ord, Show)

{- | Declarative @ALTER TABLE / VIEW / TYPE / DOMAIN / STATISTICS@ rules.
Upstream doc: https://www.postgresql.org/docs/18/sql-altertable.html
Upstream source: REL_18_0 gram.y#L2094,#L3265,#L4775,#L6583,#L10381,#L11630; mysql-8.4.11 sql_yacc.yy#L7947; mariadb-11.4.13 sql_yacc.yy#L7200; v26.8.7.19-lts ParserAlterQuery.cpp#L27
-}
data AlterGrammar = AlterGrammar
    { alterView :: !Support
    , alterViewRename :: !Support
    , alterViewRenameLocalOnly :: !Bool
    , alterViewAlterColumn :: !Support
    , alterViewSet :: !Support
    , alterViewReset :: !Support
    , alterViewOwnerTo :: !Support
    , alterViewAsQuery :: !Support
    , alterType :: !Support
    , alterDomain :: !Support
    , alterSequenceRename :: !Support
    , alterStatistics :: !Support
    , alterTableModifySetting :: !Support
    , alterTableModifyColumn :: !Support
    , alterTableColumnPosition :: !Support
    , alterTableColumnSyntaxCH :: !Bool
    , alterTableChangeColumn :: !Support
    , alterTableMaterializeTtl :: !Support
    , alterTableStoragePartition :: !Support
    , alterTablePartitionInherit :: !Support
    , alterTableConstraintValidation :: !Support
    , alterTableRenameConstraint :: !Support
    , alterTableCheckIfNotExists :: !Support
    , alterTableOwnerTo :: !Support
    , alterTableSetLogged :: !Support
    , alterTableSetSchema :: !Support
    , alterTableUpdateDelete :: !Support
    , alterTableRls :: !Support
    , alterTableAddIndex :: !Support
    , alterTableSqliteSyntax :: !Bool
    , alterTableOptionWords :: !(Set ByteString)
    , alterColumnStatistics :: !Support
    , alterColumnGeneratedIdentity :: !Support
    , alterColumnOptions :: !Support
    , alterColumnTypeUsing :: !Support
    , alterTableOnly :: !Support
    , alterTableStar :: !Support
    , alterSingleActionOnly :: !Bool
    , alterForbidMultiWithRename :: !Bool
    }
    deriving (Eq, Ord, Show)

{- | Declarative @DROP@ rules.
Upstream doc: https://www.postgresql.org/docs/18/sql-droptable.html
Upstream source: REL_18_0 gram.y#L6916; mysql-8.4.11 sql_yacc.yy#L12733; mariadb-11.4.13 sql_yacc.yy#L13028; v26.8.7.19-lts ParserDropQuery.cpp#L188
-}
data DropGrammar = DropGrammar
    { dropSpecs :: !(Map ObjectTargetKind DropObjectSpec)
    , dropIndexConcurrently :: !Support
    , dropBehavior :: !Support
    , dropSync :: !Support
    , dropMultiTarget :: !Support
    , dropRoutineArgTypes :: !Support
    }
    deriving (Eq, Ord, Show)

{- | Declarative row-locking clause support (@FOR UPDATE/SHARE/...@).
Upstream doc: https://www.postgresql.org/docs/18/sql-select.html#SQL-FOR-UPDATE-SHARE
-}
data RowLockingGrammar = RowLockingGrammar
    { lockSupported :: !Support
    , lockForShare :: !Support
    , lockInShareMode :: !Support
    , lockNumericWait :: !Support
    , lockForNoKeyUpdate :: !Support
    , lockForKeyShare :: !Support
    , lockOfTables :: !Support
    }
    deriving (Eq, Ord, Show)

-- | Trailing comma allowance in @SELECT@ projection lists.
data SelectTrailingCommaRule
    = TrailingCommaNever
    | TrailingCommaAlways
    | TrailingCommaUnaliasedOnly
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Syntax of @VALUES@ row constructors.
data ValuesRowStyle
    = ValuesParenRow
    | ValuesMySQLRowKeyword
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Policy for table-valued functions in @FROM@.
data TableValuedFuncPolicy
    = TVFAny
    | TVFOnly !(Set ByteString)
    deriving (Eq, Ord, Show)

-- | Form of @SELECT ... INTO ...@ destination.
data SelectIntoMode
    = SelectIntoNone
    | SelectIntoTable
    | SelectIntoVariables
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Whether FETCH is present and which row-count terminators it allows.
data FetchStyle
    = FetchNone
    | FetchOnly
    | FetchOnlyOrWithTies
    | FetchMariaDB
    deriving (Eq, Ord, Show)

-- | Dialect rules for GROUP BY's WITH modifiers.
data GroupByModifierStyle
    = GroupByNoModifiers
    | GroupByMySQLRollup
    | GroupByMariaDBRollup
    | GroupByClickHouseModifiers
    deriving (Eq, Ord, Show)

-- | Dialect rules for the order of pagination and locking clauses.
data QueryTailStyle = TailMySQL | TailSQLite | TailPostgreSQL | TailDuckDB | TailClickHouse
    deriving (Eq, Ord, Show)

-- | Table-source sampling syntax. Query-level sampling is a separate rule.
data TableSampleStyle
    = TableSampleNone
    | TableSamplePostgreSQL
    | TableSampleDuckDB
    | TableSampleClickHouse
    deriving (Eq, Ord, Show)

-- | Dialect rules for grouping set operations and matching result columns.
data SetOperationStyle = SetOperationsStandard | SetOperationsSQLite | SetOperationsDuckDB
    deriving (Eq, Ord, Show)

-- | SEARCH and CYCLE spell different CTE output semantics across dialects.
data CteTraversalStyle
    = CteTraversalNone
    | CteTraversalPostgreSQL
    | CteTraversalMariaDB
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Which source grammar is selected after @LATERAL@.
data LateralStyle
    = LateralUnsupported
    | LateralQueryOrFunction
    | LateralOrdinarySource
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

{- | Declarative @SELECT@ / @VALUES@ / @JOIN@ / @FROM@ grammar rules.
Upstream doc: https://www.postgresql.org/docs/18/sql-select.html
Upstream source: REL_18_0 gram.y#L12823,#L13011; mysql-8.4.11 sql_yacc.yy#L9672; mariadb-11.4.13 sql_yacc.yy#L8657; version-3.53.3 parse.y#L609; v1.5.5 parser.cpp#L221; v26.8.7.19-lts ParserSelectQuery.cpp#L249,#L536,#L653
-}
data QueryGrammar = QueryGrammar
    { qryStandaloneTable :: !Support
    , qryFromFirst :: !Support
    , qryFromValues :: !Support
    , qryDistinctOn :: !Support
    , qryMySQLSelectModifiers :: !Support
    , qryGroupByAll :: !Support
    , qryGroupByQuantifier :: !Support
    , qryOrderByAll :: !Support
    , qryOrderByWithFill :: !Support
    , qryGroupingSetsCubeRollup :: !Support
    , qryPrewhere :: !Support
    , qrySettings :: !Support
    , qryFormat :: !Support
    , qryGroupByModifierStyle :: !GroupByModifierStyle
    , qryLimitBy :: !Support
    , qryQualify :: !Support
    , qrySelectIntoMode :: !SelectIntoMode
    , qrySelectIntoInSubquery :: !Support
    , qryLimitComma :: !Support
    , qryFetchStyle :: !FetchStyle
    , qryTailStyle :: !QueryTailStyle
    , qrySetOperationStyle :: !SetOperationStyle
    , qryEmptySelectList :: !Support
    , qryGroupedAfterWith :: !Support
    , qryCteDmlBodies :: !(Set WithDml)
    , qryRecursiveCteDml :: !Support
    , qryCteMaterialized :: !Support
    , qryCteNotMaterialized :: !Support
    , qryCteTraversal :: !CteTraversalStyle
    , qryScalarWith :: !Support
    , qryIndexedBy :: !Support
    , qryMySQLTableModifiers :: !Support
    , qryMariaDBSystemTime :: !Support
    , qryJoinPositional :: !Support
    , qryRowLocking :: !RowLockingGrammar
    , qryTrailingComma :: !SelectTrailingCommaRule
    , qryValuesStyle :: !ValuesRowStyle
    , qryFromOnly :: !Support
    , qryFromDescendantStar :: !Support
    , qryFromFinal :: !Support
    , qryTableSampleStyle :: !TableSampleStyle
    , qryUsingSample :: !Support
    , qryFromUnpivot :: !Support
    , qryPrefixAliasReserved :: !(Maybe (Set ByteString))
    , qryLateral :: !LateralStyle
    , qryTableFunctions :: !TableValuedFuncPolicy
    , qryRowsFrom :: !Support
    , qryTableFunctionOrdinality :: !Support
    , qryJoinFull :: !Support
    , qryJoinLeftRight :: !Support
    , qryJoinLeftAssociative :: !Bool
    -- ^ Unparenthesized JOINs bind each right factor before the next operator.
    , qryJoinSemiAnti :: !Support
    , qryJoinStraight :: !Support
    , qryJoinNaturalStraight :: !Support
    , qryJoinNaturalCross :: !Support
    , qryJoinCrossAllowsConstraint :: !Support
    , qryJoinInnerNeedsCondition :: !Bool
    , qryJoinOuterNeedsCondition :: !Bool
    , qryJoinArray :: !Support
    , qryJoinAsof :: !Support
    , qryJoinClickHouseModifiers :: !Support
    }
    deriving (Eq, Ord, Show)

-- | Leading INSERT modifiers differ in spelling and allowed conflict clauses.
data InsertModifierStyle = NoInsertModifier | SQLiteInsertOr | DuckDBInsertOr | MySQLInsertModifiers
    deriving (Eq, Ord, Show)

-- | LIMIT operand syntax, where UPDATE or DELETE permits the clause.
data DmlLimitStyle
    = DmlLimitExpression
    | DmlLimitMySQLCount
    | DmlLimitMariaDBCount
    deriving (Eq, Ord, Show)

-- | Top-level UPDATE/DELETE syntax; ClickHouse ALTER mutations are separate DDL.
data UpdateDeleteStyle = UpdateDeleteGeneral | UpdateDeleteClickHouseLightweight
    deriving (Eq, Ord, Show)

{- | A write verb can be allowed after a WITH list, inside a CTE body,
or both. The two positions have separate allowlists.
-}
data WithDml
    = WithInsert
    | WithReplace
    | WithUpdate
    | WithDelete
    | WithMerge
    | WithCopyTo
    deriving (Eq, Ord, Show)

{- | Whether a dotted assignment target names a qualified column or a
field path rooted at one PostgreSQL target column.
-}
data AssignmentTargetStyle = AssignmentNamedColumn | AssignmentPostgreSQLPath
    deriving (Eq, Ord, Show)

{- | Declarative @INSERT@ / @UPDATE@ / @DELETE@ / @MERGE@ rules.
Upstream doc: https://www.postgresql.org/docs/18/dml.html
Upstream source: REL_18_0 gram.y#L12239,#L12427,#L12497,#L12573; mysql-8.4.11 sql_yacc.yy#L13064,#L13389,#L13445; mariadb-11.4.13 sql_yacc.yy#L13194; version-3.53.3 parse.y#L1114; v26.8.7.19-lts ParserInsertQuery.cpp#L48
-}
data DmlGrammar = DmlGrammar
    { dmlReplace :: !Support
    , dmlLeadingWith :: !(Set WithDml)
    , dmlInsertModifierStyle :: !InsertModifierStyle
    , dmlInsertDefaultValues :: !Support
    , dmlInsertEmptyLists :: !Support
    , dmlInsertSet :: !Support
    , dmlInsertSingularValue :: !Support
    , dmlInsertPartition :: !Support
    , dmlInsertValuesRowAlias :: !Support
    , dmlInsertRowStyle :: !ValuesRowStyle
    , dmlOnConflict :: !Support
    , dmlMultipleOnConflict :: !Support
    , dmlInsertRequireInto :: !Bool
    , dmlInsertOverriding :: !Support
    , dmlInsertColumnOrder :: !Support
    , dmlReturningAliases :: !Support
    , dmlTupleAssignment :: !Support
    , dmlAssignmentTargetStyle :: !AssignmentTargetStyle
    , dmlOnConflictOnConstraint :: !Support
    , dmlOnDuplicateKey :: !Support
    , dmlReturning :: !Support
    , dmlUpdateReturning :: !Support
    , dmlMerge :: !Support
    , dmlMergeByName :: !Bool
    , dmlMergeUsingKeys :: !Bool
    , dmlMergeRestrictActions :: !Bool
    , dmlUpdateOrConflict :: !Support
    , dmlUpdateOnly :: !Support
    , dmlUpdateStar :: !Support
    , dmlUpdateFrom :: !Support
    , dmlUpdateOrderLimit :: !Support
    , dmlMariaDBDeleteHistory :: !Support
    , dmlDeleteOnly :: !Support
    , dmlDeleteStar :: !Support
    , dmlDeleteUsing :: !Support
    , dmlMultiTableUpdate :: !Support
    , dmlMultiTableUpdateOrderLimit :: !Support
    , dmlMultiTableDelete :: !Support
    , dmlDeleteOrderLimit :: !Support
    , dmlLimitStyle :: !DmlLimitStyle
    , dmlUpdateDeleteStyle :: !UpdateDeleteStyle
    , dmlUseNamespace :: !Support
    , dmlInsertFormat :: !Support
    }
    deriving (Eq, Ord, Show)

-- | Named argument separator syntax in function calls.
data NamedArgStyle
    = NamedArgNone
    | NamedArgColonEq
    | NamedArgArrow
    | NamedArgColonEqOrArrow
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | @OVER (...)@ function allowlist policy.
data OverFuncRestriction
    = OverFuncUnrestricted
    | OverFuncRestricted !(Set ByteString)
    deriving (Eq, Ord, Show)

-- | Dialect syntax for wildcard column exclusion/replacement modifiers.
data StarModifierStyle
    = StarModifierNone
    | StarModifierDuckDB !(Set ByteString)
    | StarModifierClickHouseExcept
    deriving (Eq, Ord, Show, Read)

-- | Syntax of SQL @INTERVAL@ expressions.
data IntervalStyle
    = IntervalNone
    | IntervalPostgreSQL
    | IntervalMySQL
    | IntervalDuckDB
    | IntervalClickHouse
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

data SymbolicOperatorStyle
    = SharedSymbolicOperators
    | PostgreSQLSymbolicOperators
    | MySQLSymbolicOperators !MySQLPipesMode
    deriving (Eq, Ord, Show)

-- | Session-sensitive meaning of MySQL-family double pipes.
data MySQLPipesMode = PipesAsOr | PipesAsConcat | PipesModeUnknown
    deriving (Eq, Ord, Show)

{- | The two collate productions are distinct: a named expression modifier
or a string locale attached to a ClickHouse query ORDER BY item.
-}
data CollationStyle = CollationExpressionName | CollationClickHouseOrderLocale
    deriving (Eq, Ord, Show)

-- | Meaning of a non-parenthesized IN operand.
data InRhsStyle = InParensOnly | InSqliteTable | InDuckExpression | InClickHouseNamed
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Mutually exclusive expressions starting with an opening brace.
data BraceExprStyle
    = BraceExprNone
    | BraceExprDuckStruct
    | BraceExprClickHouseParameter
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

{- | Declarative expression, operator, cast, and aggregate/window modifier rules.
Upstream doc: https://www.postgresql.org/docs/18/sql-expressions.html
Upstream source: REL_18_0 gram.y#L14824,#L14945,#L15747; mysql-8.4.11 sql_yacc.yy#L10278,#L10467,#L10529,#L10651; mariadb-11.4.13 sql_yacc.yy#L1168; v26.8.7.19-lts Lexer.cpp#L454
-}
data ExprGrammar = ExprGrammar
    { exprCollationStyle :: !CollationStyle
    , exprColonCast :: !Support
    , exprDotColonCast :: !Support
    , exprSubscriptStep :: !Bool
    , exprTupleFieldIndex :: !Support
    , exprCompositeWildcard :: !Support
    , exprColonEqAssign :: !Support
    , exprInRhsStyle :: !InRhsStyle
    , exprEmptyInList :: !Support
    , exprCharsetStringIntroducer :: !Support
    , exprLambdaArrow :: !Support
    , exprLambdaKeyword :: !(Maybe (Set ByteString))
    , exprFactorialPostfix :: !Support
    , exprBraceStyle :: !BraceExprStyle
    , exprClickHouseTwoArgCast :: !Support
    , exprTryCast :: !Support
    , exprPositionIn :: !Support
    , exprPositionMinCommaArgs :: !(Maybe Int)
    , exprPositionInAllowCompare :: !Bool
    , exprMariaSequenceValue :: !Bool
    , exprWithinGroup :: !Support
    , exprWithinGroupRequireOver :: !Bool
    , exprAggregateFilter :: !Support
    , exprAggregateFilterWithoutWhere :: !Bool
    , exprForbidCommonSubexprModifiers :: !Bool
    , exprOverRestrictedFuncs :: !OverFuncRestriction
    , exprNullsOrder :: !Support
    , exprWindowFrameGroups :: !Support
    , exprWindowFrameExclude :: !Support
    , exprNamedArgStyle :: !NamedArgStyle
    , exprCaret :: !Support
    , exprCaretIsBitXor :: !Bool
    , exprPowerRightAssociative :: !Bool
    , exprWordArithmetic :: !Support
    , exprLogicalXor :: !Support
    , exprSoundsLike :: !Support
    , exprMemberOf :: !Support
    , exprSymbolicOperators :: !SymbolicOperatorStyle
    , exprPatternKeywords :: !(Set ByteString)
    , exprSqlitePredicates :: !Support
    , exprSimilarTo :: !Support
    , exprSimilarToEscape :: !Support
    , exprBitwiseGenericPrec :: !Bool
    , exprNotForbidsHigherPrec :: !Bool
    , exprStarModifiers :: !StarModifierStyle
    , exprListComprehension :: !Support
    , exprIntervalStyle :: !IntervalStyle
    , exprSignedIntTypeSuffix :: !Bool
    , exprStructTypeArgs :: !Support
    }
    deriving (Eq, Ord, Show)

-- | Variant of @VACUUM@ statement syntax.
data VacuumStyle
    = VacuumNone
    | VacuumSqlite
    | VacuumPgDuck
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Variant of @ATTACH@ / @DETACH@ statement syntax.
data AttachDetachStyle
    = AttachDetachNone
    | AttachDetachSqlite
    | AttachDetachDuckDB
    | AttachDetachClickHouse
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Variant of @PREPARE@ statement syntax.
data PrepareStyle
    = PrepareNone
    | PrepareAsStatement
    | PrepareFromExprAny
    | PrepareFromStringOrUserVar
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Variant of @DO@ statement syntax.
data DoStyle
    = DoNone
    | DoPgBlock
    | DoExprList
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Variant of @CALL@ statement syntax.
data CallStyle
    = CallNone
    | CallRequireParens
    | CallOptionalParens
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Variant of @REINDEX@ statement syntax.
data ReindexStyle
    = ReindexNone
    | ReindexSqlite
    | ReindexPg
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | A ClickHouse storage OPTIMIZE is distinct from the legacy utility form.
data OptimizeStyle = OptimizeUnsupported | OptimizeGeneric | OptimizeClickHouse
    deriving (Eq, Ord, Show)

{- | Declarative utility statement rules (@COPY@, @ANALYZE@, @VACUUM@, @TRUNCATE@, etc.).
Upstream doc: https://www.postgresql.org/docs/18/sql-commands.html
Upstream source: REL_18_0 gram.y#L1150,#L3385,#L4925,#L7126,#L7150,#L9145,#L9297,#L11908,#L11940,#L12049,#L12107,#L12137; mysql-8.4.11 sql_yacc.yy#L2557,#L3820,#L12720; mariadb-11.4.13 sql_yacc.yy#L8264; version-3.53.3 parse.y#L1705,#L1869; v26.8.7.19-lts ParserOptimizeQuery.cpp#L26, ParserSystemQuery.cpp#L268
-}
data UtilityGrammar = UtilityGrammar
    { utilRefreshMatView :: !Support
    , utilCopy :: !Support
    , utilCopyQuery :: !Support
    , utilAnalyze :: !Support
    , utilVacuum :: !VacuumStyle
    , utilAttachDetach :: !AttachDetachStyle
    , utilCursor :: !Support
    , utilPrepareStyle :: !PrepareStyle
    , utilPrepareExecuteDeallocate :: !Support
    , utilPrepareTypedParams :: !Support
    , utilTruncate :: !Support
    , utilTruncateOnly :: !Support
    , utilTruncateMulti :: !Support
    , utilTruncateIdentity :: !Support
    , utilTruncateCascade :: !Support
    , utilTruncateIfExists :: !Support
    , utilTruncateSync :: !Support
    , utilPivotUnpivot :: !Support
    , utilNotify :: !Support
    , utilRenameTable :: !Support
    , utilOptimizeStyle :: !OptimizeStyle
    , utilShow :: !Support
    , utilShowDiagnostics :: !Support
    , utilClickHouseOnCluster :: !Support
    , utilCommentOn :: !Support
    , utilDo :: !DoStyle
    , utilCall :: !CallStyle
    , utilReindex :: !ReindexStyle
    , utilInstallLoad :: !Support
    , utilDescribe :: !Support
    , utilSummarize :: !Support
    , utilSystemStmt :: !Support
    , utilExchange :: !Support
    , utilExistsObj :: !Support
    }
    deriving (Eq, Ord, Show)

-- | Value syntax accepted on the RHS of @SET name = ...@.
data SetValueRule
    = SetValueExpr
    | SetValueExprRejectBare !(Set ByteString)
    | SetValuePgVar
    | SetValueLiteralOnly
    deriving (Eq, Ord, Show)

{- | Declarative session, @PRAGMA@, @SET@, @RESET@, and privilege rules.
Upstream doc: https://www.postgresql.org/docs/18/sql-set.html
Upstream source: REL_18_0 gram.y#L1606,#L1898,#L11096,#L12454; mysql-8.4.11 sql_yacc.yy#L2403,#L15780; mariadb-11.4.13 sql_yacc.yy#L16607; v1.5.5 parser.cpp#L221
-}
data SessionGrammar = SessionGrammar
    { sessPragma :: !Support
    , sessPragmaAllowSqliteBareWords :: !Bool
    , sessPragmaRejectDuckBareOnDeleteTruncate :: !Bool
    , sessPragmaAllowBind :: !Bool
    , sessGrantRevoke :: !Support
    , sessSet :: !Support
    , sessSetScopes :: !(Set ByteString)
    , sessSetAllowTo :: !Support
    , sessSetBareKeywords :: !(Set ByteString)
    , sessSetValueRule :: !SetValueRule
    , sessSetTransaction :: !Support
    , sessSetConstraints :: !Support
    , sessSetGlobalTransaction :: !Support
    , sessSetSessionCharacteristics :: !Support
    , sessSetTxSnapshot :: !Support
    , sessVariableStatements :: !Support
    , sessSetNames :: !Support
    , sessSetCharset :: !Support
    , sessSetRole :: !Support
    , sessSetSessionAuth :: !Support
    , sessReset :: !Support
    , sessResetAll :: !Support
    , sessResetRole :: !Support
    , sessResetSessionAuth :: !Support
    , sessLockUnlockTables :: !Support
    , sessSetMultipleItems :: !Bool
    }
    deriving (Eq, Ord, Show)

-- | Variant of @BEGIN@ transaction statement modes.
data TxBeginStyle
    = TxBeginStandard
    | TxBeginWorkOnly
    | TxBeginRequireTransaction
    | TxBeginSqliteLocks
    | TxBeginPgModes
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Variant of @SET TRANSACTION@ / @START TRANSACTION@ mode lists.
data TxModeStyle
    = TxModeNone
    | TxModeReadOnlyWrite
    | TxModePg
    | TxModeMySQLFamily
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | The completion tail following COMMIT or a full ROLLBACK.
data TxCompletionStyle = TxCompletionPlain | TxCompletionChain | TxCompletionChainRelease
    deriving (Eq, Ord, Show)

{- | Declarative transaction and savepoint rules.
Upstream doc: https://www.postgresql.org/docs/18/sql-begin.html
Upstream source: REL_18_0 gram.y#L991; version-3.53.3 parse.y#L181
-}
data TransactionGrammar = TransactionGrammar
    { txBeginStyle :: !TxBeginStyle
    , txModes :: !TxModeStyle
    , txBeginModes :: !Bool
    , txSavepoint :: !Support
    , txReleaseRequireSavepoint :: !Bool
    , txStart :: !Support
    , txStartStyle :: !TxBeginStyle
    , txEnd :: !Support
    , txAbort :: !Support
    , txCompletionStyle :: !TxCompletionStyle
    , txCommitRollbackWork :: !Support
    , txCommitRollbackTransaction :: !Support
    }
    deriving (Eq, Ord, Show)

-- | Accepted token form for the field argument inside @EXTRACT(field FROM expr)@.
data ExtractFieldStyle
    = ExtractFieldIdentOrString
    | ExtractFieldIdentOrStringExcept !(Set ByteString)
    | ExtractFieldAllowed !(Set ByteString)
    deriving (Eq, Ord, Show)

-- | Accepted error/empty behavior clauses for @JSON_TABLE@ @EXISTS@ columns.
data JsonTableExistsBehaviorStyle
    = JsonTableExistsNone
    | JsonTableExistsPgBoolOnly
    | JsonTableExistsMySQLDefaultNullError
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Where a function null treatment is written and which forms are supported.
data NullTreatmentStyle
    = NullTreatmentAbsent
    | NullTreatmentSuffixRespectOnly
    | NullTreatmentSuffixRespectOrIgnore
    | NullTreatmentArgumentRespectOrIgnore
    deriving (Eq, Ord, Show)

{- | Declarative keyword-syntax and modifier rules for dialect built-in functions.
Upstream doc: https://www.postgresql.org/docs/18/functions.html
Upstream source: REL_18_0 gram.y#L15747,#L17058; mysql-8.4.11 sql_yacc.yy#L10529,#L10639,#L11077,#L11483; mariadb-11.4.13 sql_yacc.yy#L1168,#L11004,#L11349,#L11377
-}
data BuiltinGrammar = BuiltinGrammar
    { builtinExtract :: !Support
    , builtinExtractFieldStyle :: !ExtractFieldStyle
    , builtinExtractAllowEmpty :: !Bool
    , builtinExtractAllowRegularCall :: !Bool
    , builtinSubstringFrom :: !Support
    , builtinSubstringAliasSubstr :: !Bool
    , builtinSubstringForOnly :: !Support
    , builtinSubstringForBeforeFrom :: !Support
    , builtinSubstringSimilar :: !Support
    , builtinSubstringCommaRange :: !(Maybe (Int, Maybe Int))
    , builtinTrimFrom :: !Support
    , builtinTrimAllowEmptyCharsFrom :: !Support
    , builtinTrimRequireCharsAfterMode :: !Bool
    , builtinTrimRequireModeForChars :: !Bool
    , builtinTrimMultiAfterFrom :: !Support
    , builtinTrimMaxPlainArgs :: !(Maybe Int)
    , builtinOverlay :: !Support
    , builtinOverlayAllowEmpty :: !Bool
    , builtinNormalize :: !Support
    , builtinTreat :: !Support
    , builtinTreatRejectUnqualified :: !Bool
    , builtinXml :: !Support
    , builtinXmlTable :: !Support
    , builtinSqlJsonClauses :: !Support
    , builtinJsonValueReturning :: !Support
    , builtinJsonValueReturningTypes :: !(Maybe (Set ByteString))
    , builtinJsonValueRequireTwoArgs :: !Bool
    , builtinJsonValueDisallowEmptyOrBoolBehaviors :: !Bool
    , builtinJsonObjectAggRequireTwoCommaArgs :: !Bool
    , builtinJsonArrayAggNoOrderBy :: !Bool
    , builtinJsonArrayAggCommaRange :: !(Maybe (Int, Maybe Int))
    , builtinJsonArrayAggDistinct :: !Support
    , builtinJsonArrayAggAll :: !Support
    , builtinJsonArrayAggOrderLimit :: !Support
    , builtinJsonTable :: !Support
    , builtinJsonTableOptionalPath :: !Support
    , builtinJsonTableExistsBehaviors :: !JsonTableExistsBehaviorStyle
    , builtinJsonTableAnyOrderBehaviors :: !Bool
    , builtinJsonTableAllowEmptyBehaviors :: !Bool
    , builtinJsonTableTopLevelOnError :: !Support
    , builtinSpecialCommaAllowDistinct :: !Bool
    , builtinCallDistinctFuncs :: !(Maybe (Set ByteString))
    , builtinCallAllFuncs :: !(Maybe (Set ByteString))
    , builtinCallOrderByFuncs :: !(Maybe (Set ByteString))
    , builtinCallSeparatorFuncs :: !(Maybe (Set ByteString))
    , builtinCallLimitFuncs :: !(Maybe (Set ByteString))
    , builtinVariadicArg :: !Support
    , builtinCurriedCall :: !Support
    , builtinNullTreatment :: !NullTreatmentStyle
    , builtinWithinGroupFuncs :: !(Maybe (Set ByteString))
    , builtinNiladicFuncs :: !(Set ByteString)
    }
    deriving (Eq, Ord, Show)

{- | Declarative unit-splitting rules consumed by @Occam.Frontend.Splitter@.
Upstream doc: https://www.postgresql.org/docs/18/sql-syntax-lexical.html#SQL-SYNTAX-DOLLAR-QUOTING
Upstream source: REL_18_0 gram.y#L6014,#L8360, scan.l#L285; mysql-8.4.11 sql_yacc.yy#L2403; mariadb-11.4.13 sql_yacc.yy#L18347; version-3.53.3 parse.y#L181; v1.5.5 grammar.y#L178; v26.8.7.19-lts Lexer.cpp#L127
-}
data SplitterGrammar = SplitterGrammar
    { splitCreateNonCompoundWords :: !(Set ByteString)
    , splitAllowBeginAtomic :: !Support
    , splitAllowAnonymousBeginBlock :: !Bool
    , splitEndLoopClosesWhileFor :: !Bool
    }
    deriving (Eq, Ord, Show)

-- | Top-level declarative grammar profile attached to a 'DialectProfile'.
data GrammarProfile = GrammarProfile
    { gramStats :: !StatisticsGrammar
    , gramTable :: !TableGrammar
    , gramIndex :: !IndexGrammar
    , gramObjects :: !ObjectDdlGrammar
    , gramAlter :: !AlterGrammar
    , gramDrop :: !DropGrammar
    , gramQuery :: !QueryGrammar
    , gramDml :: !DmlGrammar
    , gramExpr :: !ExprGrammar
    , gramUtility :: !UtilityGrammar
    , gramSession :: !SessionGrammar
    , gramTx :: !TransactionGrammar
    , gramBuiltins :: !BuiltinGrammar
    , gramSplitter :: !SplitterGrammar
    , gramDelimitedListTrailingComma :: !Support
    }
    deriving (Eq, Ord, Show)

-- | Look up CREATE policy for a target object kind, defaulting to unsupported.
createSpecOf :: GrammarProfile -> ObjectTargetKind -> CreateObjectSpec
createSpecOf gram kind =
    Map.findWithDefault unsupportedCreateSpec kind (objSpecs (gramObjects gram))

-- | Look up DROP policy for a target object kind, defaulting to unsupported.
dropSpecOf :: GrammarProfile -> ObjectTargetKind -> DropObjectSpec
dropSpecOf gram kind =
    Map.findWithDefault unsupportedDropSpec kind (dropSpecs (gramDrop gram))

-- | ANSI-core baseline with all optional/dialect extensions set to 'Unsupported'.
defaultBaseGrammar :: GrammarProfile
defaultBaseGrammar =
    GrammarProfile
        { gramDelimitedListTrailingComma = Unsupported
        , gramStats =
            StatisticsGrammar
                { statsParamKind = StatsParamNone
                , statsSupportedKinds = Set.empty
                }
        , gramTable =
            TableGrammar
                { tblVirtualTable = Unsupported
                , tblTempKeywordAllowed = Native
                , tblEmptyColumnList = Unsupported
                , tblCtasWithoutAs = Unsupported
                , tblStandaloneLike = Unsupported
                , tblPartitionOf = Unsupported
                , tblCtasColumnList = Native
                , tblCtasWithData = Unsupported
                , tblMaxRelationParts = Nothing
                , tblTableCheckRequiresParens = True
                , tblColumnConstraintNamed = Native
                , tblColumnDefaultPolicy = DefaultExprAny
                , tblColumnSortedPrimaryKey = Unsupported
                , tblColumnKeyAttr = Unsupported
                , tblColumnGeneratedIdentity = Unsupported
                , tblColumnOnUpdate = Unsupported
                , tblColumnEphemeral = Unsupported
                , tblColumnSettings = Unsupported
                , tblColumnOnConflict = Unsupported
                , tblForeignKeyAllowSchemaQual = Native
                , tblForeignKeyDeferrable = Unsupported
                , tblForeignKeyTiming = Unsupported
                , tblTemporalKeys = Unsupported
                , tblForeignKeyForbiddenActions = Set.empty
                , tblInlineIndexMethod = Unsupported
                , tblInlineFulltextIndex = Unsupported
                , tblInlineConstraintUsingIndex = Unsupported
                , tblInlineSkippingIndex = Unsupported
                , tblInlineProjection = Unsupported
                , tblPeriodFor = Unsupported
                , tblGeneratedRowStartEnd = Unsupported
                , tblClickHouseColumnClauses = Unsupported
                , tblPartitionSpecs = Unsupported
                , tblAutoRangePartitions = Unsupported
                , tblOptions =
                    TableOptionGrammar
                        { tblOptAllowComma = True
                        , tblOptEngineMode = EngineNone
                        , tblOptCharset = Unsupported
                        , tblOptAutoIncrement = Unsupported
                        , tblOptMySQLCommon = Unsupported
                        , tblOptMySQLOnly = Unsupported
                        , tblOptClickHouseClauses = Unsupported
                        , tblOptSqliteStrict = Unsupported
                        , tblOptSqliteRowid = Unsupported
                        , tblOptPgInherits = Unsupported
                        , tblOptPgPartitionBy = Unsupported
                        , tblOptSettings = Unsupported
                        }
                }
        , gramIndex =
            IndexGrammar
                { idxUnnamed = Unsupported
                , idxConcurrently = Unsupported
                , idxIfNotExists = Unsupported
                , idxNameAllowSchemaQual = Native
                , idxOwnerAllowSchemaQual = Native
                , idxKeyNullsOrder = Native
                , idxFulltext = Unsupported
                , idxUsingMethod = Unsupported
                , idxUsingOutsideOwner = Unsupported
                , idxInclude = Unsupported
                , idxNullsNotDistinct = Unsupported
                , idxWherePredicate = Unsupported
                , idxPrefixLength = Unsupported
                , idxExpressionKeys = Native
                , idxKeyCollation = IndexCollationNone
                , idxClickHouseTypeGranularity = Unsupported
                }
        , gramObjects =
            ObjectDdlGrammar
                { objSpecs =
                    Map.fromList
                        [ (ObjTable, CreateObjectSpec Native Unsupported Native Unsupported)
                        , (ObjIndex, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjView, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        ]
                , objViewAlgorithm = Unsupported
                , objViewTo = Unsupported
                , objViewEngine = Unsupported
                , objViewSettings = Unsupported
                , objViewCheckOption = Unsupported
                , objMatViewPopulate = Unsupported
                , objTriggerInsteadOf = Unsupported
                , objTriggerReferencing = Unsupported
                , objTriggerOptionalEach = False
                , objTriggerForEachStatement = Unsupported
                , objTriggerWhen = Unsupported
                , objTriggerWhenRequireParen = False
                , objTriggerTruncate = Unsupported
                , objTriggerMultiEvent = Unsupported
                , objTriggerBody = TriggerBodyUnsupported
                , objRoutineStyle = RoutineUnsupported
                , objRoutineRejectReservedName = False
                , objRoutineParamModes = Set.empty
                , objTypeStyle = TypeDdlNone
                , objTypeIfNotExists = Unsupported
                }
        , gramAlter =
            AlterGrammar
                { alterView = Unsupported
                , alterViewRename = Unsupported
                , alterViewRenameLocalOnly = False
                , alterViewAlterColumn = Unsupported
                , alterViewSet = Unsupported
                , alterViewReset = Unsupported
                , alterViewOwnerTo = Unsupported
                , alterViewAsQuery = Unsupported
                , alterType = Unsupported
                , alterDomain = Unsupported
                , alterSequenceRename = Unsupported
                , alterStatistics = Unsupported
                , alterTableModifySetting = Unsupported
                , alterTableModifyColumn = Unsupported
                , alterTableColumnPosition = Unsupported
                , alterTableColumnSyntaxCH = False
                , alterTableChangeColumn = Unsupported
                , alterTableMaterializeTtl = Unsupported
                , alterTableStoragePartition = Unsupported
                , alterTablePartitionInherit = Unsupported
                , alterTableConstraintValidation = Unsupported
                , alterTableRenameConstraint = Unsupported
                , alterTableCheckIfNotExists = Unsupported
                , alterTableOwnerTo = Unsupported
                , alterTableSetLogged = Unsupported
                , alterTableSetSchema = Unsupported
                , alterTableUpdateDelete = Unsupported
                , alterTableRls = Unsupported
                , alterTableAddIndex = Unsupported
                , alterTableSqliteSyntax = False
                , alterTableOptionWords = Set.empty
                , alterColumnStatistics = Unsupported
                , alterColumnGeneratedIdentity = Unsupported
                , alterColumnOptions = Unsupported
                , alterColumnTypeUsing = Unsupported
                , alterTableOnly = Unsupported
                , alterTableStar = Unsupported
                , alterSingleActionOnly = False
                , alterForbidMultiWithRename = False
                }
        , gramDrop =
            DropGrammar
                { dropSpecs =
                    Map.fromList
                        [ (ObjTable, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjIndex, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjView, DropObjectSpec Native Unsupported OnTableForbidden)
                        ]
                , dropIndexConcurrently = Unsupported
                , dropBehavior = ParseOnly
                , dropSync = Unsupported
                , dropMultiTarget = Native
                , dropRoutineArgTypes = Unsupported
                }
        , gramQuery =
            QueryGrammar
                { qryStandaloneTable = Unsupported
                , qryFromFirst = Unsupported
                , qryFromValues = Unsupported
                , qryDistinctOn = Unsupported
                , qryMySQLSelectModifiers = Unsupported
                , qryGroupByAll = Unsupported
                , qryGroupByQuantifier = Unsupported
                , qryOrderByAll = Unsupported
                , qryOrderByWithFill = Unsupported
                , qryGroupingSetsCubeRollup = Unsupported
                , qryPrewhere = Unsupported
                , qrySettings = Unsupported
                , qryFormat = Unsupported
                , qryGroupByModifierStyle = GroupByNoModifiers
                , qryLimitBy = Unsupported
                , qryQualify = Unsupported
                , qrySelectIntoMode = SelectIntoNone
                , qrySelectIntoInSubquery = Native
                , qryLimitComma = Unsupported
                , qryFetchStyle = FetchNone
                , qryTailStyle = TailMySQL
                , qrySetOperationStyle = SetOperationsStandard
                , qryEmptySelectList = Unsupported
                , qryGroupedAfterWith = Unsupported
                , qryCteDmlBodies = Set.empty
                , qryRecursiveCteDml = Unsupported
                , qryCteMaterialized = Unsupported
                , qryCteNotMaterialized = Unsupported
                , qryCteTraversal = CteTraversalNone
                , qryScalarWith = Unsupported
                , qryIndexedBy = Unsupported
                , qryMySQLTableModifiers = Unsupported
                , qryMariaDBSystemTime = Unsupported
                , qryJoinPositional = Unsupported
                , qryRowLocking =
                    RowLockingGrammar
                        { lockSupported = Unsupported
                        , lockForShare = Unsupported
                        , lockInShareMode = Unsupported
                        , lockNumericWait = Unsupported
                        , lockForNoKeyUpdate = Unsupported
                        , lockForKeyShare = Unsupported
                        , lockOfTables = Unsupported
                        }
                , qryTrailingComma = TrailingCommaNever
                , qryValuesStyle = ValuesParenRow
                , qryFromOnly = Unsupported
                , qryFromDescendantStar = Unsupported
                , qryFromFinal = Unsupported
                , qryTableSampleStyle = TableSampleNone
                , qryUsingSample = Unsupported
                , qryFromUnpivot = Unsupported
                , qryPrefixAliasReserved = Nothing
                , qryLateral = LateralUnsupported
                , qryTableFunctions = TVFAny
                , qryRowsFrom = Unsupported
                , qryTableFunctionOrdinality = Unsupported
                , qryJoinFull = Native
                , qryJoinLeftRight = Unsupported
                , qryJoinLeftAssociative = False
                , qryJoinSemiAnti = Unsupported
                , qryJoinStraight = Unsupported
                , qryJoinNaturalStraight = Unsupported
                , qryJoinNaturalCross = Unsupported
                , qryJoinCrossAllowsConstraint = Unsupported
                , qryJoinInnerNeedsCondition = False
                , qryJoinOuterNeedsCondition = False
                , qryJoinArray = Unsupported
                , qryJoinAsof = Unsupported
                , qryJoinClickHouseModifiers = Unsupported
                }
        , gramDml =
            DmlGrammar
                { dmlReplace = Unsupported
                , dmlLeadingWith = Set.fromList [WithInsert, WithUpdate, WithDelete]
                , dmlInsertModifierStyle = NoInsertModifier
                , dmlInsertDefaultValues = Unsupported
                , dmlInsertEmptyLists = Unsupported
                , dmlInsertSet = Unsupported
                , dmlInsertSingularValue = Unsupported
                , dmlInsertPartition = Unsupported
                , dmlInsertValuesRowAlias = Unsupported
                , dmlInsertRowStyle = ValuesParenRow
                , dmlOnConflict = Unsupported
                , dmlMultipleOnConflict = Unsupported
                , dmlInsertRequireInto = False
                , dmlInsertOverriding = Unsupported
                , dmlInsertColumnOrder = Unsupported
                , dmlReturningAliases = Unsupported
                , dmlTupleAssignment = Unsupported
                , dmlAssignmentTargetStyle = AssignmentNamedColumn
                , dmlOnConflictOnConstraint = Unsupported
                , dmlOnDuplicateKey = Unsupported
                , dmlReturning = Unsupported
                , dmlUpdateReturning = Unsupported
                , dmlMerge = Unsupported
                , dmlMergeByName = False
                , dmlMergeUsingKeys = False
                , dmlMergeRestrictActions = False
                , dmlUpdateOrConflict = Unsupported
                , dmlUpdateOnly = Unsupported
                , dmlUpdateStar = Unsupported
                , dmlUpdateFrom = Unsupported
                , dmlUpdateOrderLimit = Unsupported
                , dmlMariaDBDeleteHistory = Unsupported
                , dmlDeleteOnly = Unsupported
                , dmlDeleteStar = Unsupported
                , dmlDeleteUsing = Unsupported
                , dmlMultiTableUpdate = Unsupported
                , dmlMultiTableUpdateOrderLimit = Unsupported
                , dmlMultiTableDelete = Unsupported
                , dmlDeleteOrderLimit = Unsupported
                , dmlLimitStyle = DmlLimitExpression
                , dmlUpdateDeleteStyle = UpdateDeleteGeneral
                , dmlUseNamespace = Unsupported
                , dmlInsertFormat = Unsupported
                }
        , gramExpr =
            ExprGrammar
                { exprCollationStyle = CollationExpressionName
                , exprColonCast = Unsupported
                , exprDotColonCast = Unsupported
                , exprSubscriptStep = False
                , exprTupleFieldIndex = Unsupported
                , exprCompositeWildcard = Unsupported
                , exprColonEqAssign = Unsupported
                , exprInRhsStyle = InParensOnly
                , exprEmptyInList = Unsupported
                , exprCharsetStringIntroducer = Unsupported
                , exprLambdaArrow = Unsupported
                , exprLambdaKeyword = Nothing
                , exprFactorialPostfix = Unsupported
                , exprBraceStyle = BraceExprNone
                , exprClickHouseTwoArgCast = Unsupported
                , exprTryCast = Unsupported
                , exprPositionIn = Unsupported
                , exprPositionMinCommaArgs = Nothing
                , exprPositionInAllowCompare = False
                , exprMariaSequenceValue = False
                , exprWithinGroup = Unsupported
                , exprWithinGroupRequireOver = False
                , exprAggregateFilter = Unsupported
                , exprAggregateFilterWithoutWhere = False
                , exprForbidCommonSubexprModifiers = False
                , exprOverRestrictedFuncs = OverFuncUnrestricted
                , exprNullsOrder = Unsupported
                , exprWindowFrameGroups = Unsupported
                , exprWindowFrameExclude = Unsupported
                , exprNamedArgStyle = NamedArgNone
                , exprCaret = Native
                , exprCaretIsBitXor = False
                , exprPowerRightAssociative = True
                , exprWordArithmetic = Unsupported
                , exprLogicalXor = Unsupported
                , exprSoundsLike = Unsupported
                , exprMemberOf = Unsupported
                , exprSymbolicOperators = SharedSymbolicOperators
                , exprPatternKeywords = Set.empty
                , exprSqlitePredicates = Unsupported
                , exprSimilarTo = Unsupported
                , exprSimilarToEscape = Unsupported
                , exprBitwiseGenericPrec = False
                , exprNotForbidsHigherPrec = False
                , exprStarModifiers = StarModifierNone
                , exprListComprehension = Unsupported
                , exprIntervalStyle = IntervalNone
                , exprSignedIntTypeSuffix = False
                , exprStructTypeArgs = Unsupported
                }
        , gramUtility =
            UtilityGrammar
                { utilRefreshMatView = Unsupported
                , utilCopy = Unsupported
                , utilCopyQuery = Unsupported
                , utilAnalyze = Unsupported
                , utilVacuum = VacuumNone
                , utilAttachDetach = AttachDetachNone
                , utilCursor = Unsupported
                , utilPrepareStyle = PrepareNone
                , utilPrepareExecuteDeallocate = Unsupported
                , utilPrepareTypedParams = Unsupported
                , utilTruncate = Unsupported
                , utilTruncateOnly = Unsupported
                , utilTruncateMulti = Unsupported
                , utilTruncateIdentity = Unsupported
                , utilTruncateCascade = Unsupported
                , utilTruncateIfExists = Unsupported
                , utilTruncateSync = Unsupported
                , utilPivotUnpivot = Unsupported
                , utilNotify = Unsupported
                , utilRenameTable = Unsupported
                , utilOptimizeStyle = OptimizeUnsupported
                , utilShow = Unsupported
                , utilShowDiagnostics = Unsupported
                , utilClickHouseOnCluster = Unsupported
                , utilCommentOn = Unsupported
                , utilDo = DoNone
                , utilCall = CallNone
                , utilReindex = ReindexNone
                , utilInstallLoad = Unsupported
                , utilDescribe = Unsupported
                , utilSummarize = Unsupported
                , utilSystemStmt = Unsupported
                , utilExchange = Unsupported
                , utilExistsObj = Unsupported
                }
        , gramSession =
            SessionGrammar
                { sessPragma = Unsupported
                , sessPragmaAllowSqliteBareWords = False
                , sessPragmaRejectDuckBareOnDeleteTruncate = False
                , sessPragmaAllowBind = True
                , sessGrantRevoke = Unsupported
                , sessSet = Unsupported
                , sessSetScopes = Set.empty
                , sessSetAllowTo = Unsupported
                , sessSetBareKeywords = Set.empty
                , sessSetValueRule = SetValueExpr
                , sessSetTransaction = Unsupported
                , sessSetConstraints = Unsupported
                , sessSetGlobalTransaction = Unsupported
                , sessSetSessionCharacteristics = Unsupported
                , sessSetTxSnapshot = Unsupported
                , sessVariableStatements = Unsupported
                , sessSetNames = Unsupported
                , sessSetCharset = Unsupported
                , sessSetRole = Unsupported
                , sessSetSessionAuth = Unsupported
                , sessReset = Unsupported
                , sessResetAll = Unsupported
                , sessResetRole = Unsupported
                , sessResetSessionAuth = Unsupported
                , sessLockUnlockTables = Unsupported
                , sessSetMultipleItems = False
                }
        , gramTx =
            TransactionGrammar
                { txBeginStyle = TxBeginStandard
                , txModes = TxModeNone
                , txBeginModes = False
                , txSavepoint = Unsupported
                , txReleaseRequireSavepoint = False
                , txStart = Native
                , txStartStyle = TxBeginRequireTransaction
                , txEnd = Native
                , txAbort = Unsupported
                , txCompletionStyle = TxCompletionPlain
                , txCommitRollbackWork = Native
                , txCommitRollbackTransaction = Native
                }
        , gramBuiltins =
            BuiltinGrammar
                { builtinExtract = Unsupported
                , builtinExtractFieldStyle = ExtractFieldAllowed Set.empty
                , builtinExtractAllowEmpty = False
                , builtinExtractAllowRegularCall = False
                , builtinSubstringFrom = Unsupported
                , builtinSubstringAliasSubstr = False
                , builtinSubstringForOnly = Unsupported
                , builtinSubstringForBeforeFrom = Unsupported
                , builtinSubstringSimilar = Unsupported
                , builtinSubstringCommaRange = Nothing
                , builtinTrimFrom = Unsupported
                , builtinTrimAllowEmptyCharsFrom = Unsupported
                , builtinTrimRequireCharsAfterMode = False
                , builtinTrimRequireModeForChars = False
                , builtinTrimMultiAfterFrom = Unsupported
                , builtinTrimMaxPlainArgs = Nothing
                , builtinOverlay = Unsupported
                , builtinOverlayAllowEmpty = False
                , builtinNormalize = Unsupported
                , builtinTreat = Unsupported
                , builtinTreatRejectUnqualified = False
                , builtinXml = Unsupported
                , builtinXmlTable = Unsupported
                , builtinSqlJsonClauses = Unsupported
                , builtinJsonValueReturning = Unsupported
                , builtinJsonValueReturningTypes = Nothing
                , builtinJsonValueRequireTwoArgs = False
                , builtinJsonValueDisallowEmptyOrBoolBehaviors = False
                , builtinJsonObjectAggRequireTwoCommaArgs = False
                , builtinJsonArrayAggNoOrderBy = False
                , builtinJsonArrayAggCommaRange = Nothing
                , builtinJsonArrayAggDistinct = Unsupported
                , builtinJsonArrayAggAll = Unsupported
                , builtinJsonArrayAggOrderLimit = Unsupported
                , builtinJsonTable = Unsupported
                , builtinJsonTableOptionalPath = Unsupported
                , builtinJsonTableExistsBehaviors = JsonTableExistsNone
                , builtinJsonTableAnyOrderBehaviors = False
                , builtinJsonTableAllowEmptyBehaviors = False
                , builtinJsonTableTopLevelOnError = Unsupported
                , builtinSpecialCommaAllowDistinct = False
                , builtinCallDistinctFuncs = Nothing
                , builtinCallAllFuncs = Nothing
                , builtinCallOrderByFuncs = Nothing
                , builtinCallSeparatorFuncs = Just Set.empty
                , builtinCallLimitFuncs = Just Set.empty
                , builtinVariadicArg = Unsupported
                , builtinCurriedCall = Unsupported
                , builtinNullTreatment = NullTreatmentAbsent
                , builtinWithinGroupFuncs = Nothing
                , builtinNiladicFuncs = Set.empty
                }
        , gramSplitter =
            SplitterGrammar
                { splitCreateNonCompoundWords =
                    Set.fromList
                        [ "TABLE"
                        , "VIEW"
                        , "MATERIALIZED"
                        , "INDEX"
                        , "UNIQUE"
                        , "FULLTEXT"
                        , "SPATIAL"
                        , "SCHEMA"
                        , "DATABASE"
                        , "SEQUENCE"
                        , "MACRO"
                        , "POLICY"
                        , "RULE"
                        , "STATISTICS"
                        , "EXTENSION"
                        , "AGGREGATE"
                        , "TYPE"
                        , "DOMAIN"
                        , "SERVER"
                        , "USER"
                        , "ROLE"
                        , "CONVERSION"
                        , "OPERATOR"
                        , "CAST"
                        , "FOREIGN"
                        , "TABLESPACE"
                        , "COLLATION"
                        , "PUBLICATION"
                        , "SUBSCRIPTION"
                        , "TEXT"
                        , "DICTIONARY"
                        , "SECRET"
                        ]
                , splitAllowBeginAtomic = Unsupported
                , splitAllowAnonymousBeginBlock = False
                , splitEndLoopClosesWhileFor = False
                }
        }

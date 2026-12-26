{- | Declarative grammar profile for DuckDB.

Upstream docs: https://duckdb.org/docs/1.5/sql/statements/overview, https://duckdb.org/docs/2.0/sql/query_syntax/with
Upstream source tag: v1.5.5 (src/parser/parser.cpp#L31,#L46,#L221, third_party/libpg_query/grammar/grammar.y#L178)
-}
module Occam.Frontend.Parser.Dialect.DuckDB (
    duckdbGrammar,
) where

import Data.ByteString.Char8 qualified as BSC
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Occam.Parser.Grammar

-- | DuckDB grammar, including data-modifying CTEs from 2.0.
duckdbGrammar :: GrammarProfile
duckdbGrammar =
    defaultBaseGrammar
        { gramDelimitedListTrailingComma = Native
        , gramTable =
            (gramTable defaultBaseGrammar)
                { tblCtasWithData = Native
                , tblForeignKeyDeferrable = Native
                , tblForeignKeyTiming = Native
                , tblForeignKeyForbiddenActions = Set.fromList ["CASCADE", "SET NULL", "SET DEFAULT"]
                }
        , gramIndex =
            (gramIndex defaultBaseGrammar)
                { idxNameAllowSchemaQual = Unsupported
                , idxUsingMethod = Native
                }
        , gramObjects =
            (gramObjects defaultBaseGrammar)
                { objSpecs =
                    Map.fromList
                        [ (ObjTable, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjIndex, CreateObjectSpec Native Native Unsupported Unsupported)
                        , (ObjView, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjSequence, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjSchema, CreateObjectSpec Native Native ParseOnly Unsupported)
                        , (ObjMacro, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjType, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjSecret, CreateObjectSpec ParseOnly Native Native Unsupported)
                        ]
                , objTypeStyle = TypeDdlDuckDB
                , objTypeIfNotExists = Native
                }
        , gramAlter =
            (gramAlter defaultBaseGrammar)
                { alterView = Native
                , alterViewRename = Native
                , alterViewRenameLocalOnly = True
                , alterColumnTypeUsing = Native
                }
        , gramDrop =
            (gramDrop defaultBaseGrammar)
                { dropSpecs =
                    Map.fromList
                        [ (ObjTable, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjIndex, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjView, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjSequence, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjSchema, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjMacro, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        , (ObjFunction, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        , (ObjType, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjSecret, DropObjectSpec ParseOnly Native OnTableForbidden)
                        ]
                , dropMultiTarget = Unsupported
                }
        , gramQuery =
            (gramQuery defaultBaseGrammar)
                { qryStandaloneTable = Native
                , qryGroupedAfterWith = Native
                , qryFromFirst = Native
                , qryFromValues = Native
                , qryDistinctOn = Native
                , qryGroupByAll = Native
                , qryOrderByAll = Native
                , qryGroupingSetsCubeRollup = Native
                , qryQualify = Native
                , qryFetchStyle = FetchOnly
                , qryTailStyle = TailDuckDB
                , qrySetOperationStyle = SetOperationsDuckDB
                , qryJoinPositional = Native
                , qryTrailingComma = TrailingCommaAlways
                , qryTableSampleStyle = TableSampleDuckDB
                , qryUsingSample = Native
                , qryFromUnpivot = Native
                , qryPrefixAliasReserved = Just duckdbNonColumnIdentifiers
                , qryTableFunctionOrdinality = Native
                , qryLateral = LateralOrdinarySource
                , qryJoinSemiAnti = Native
                , qryJoinInnerNeedsCondition = True
                , qryJoinOuterNeedsCondition = True
                , qryJoinAsof = Native
                , -- DuckDB 2.0 adds writable CTEs, but not MERGE in a CTE.
                  qryCteDmlBodies = Set.fromList [WithInsert, WithUpdate, WithDelete, WithCopyTo]
                , qryCteMaterialized = Native
                , qryCteNotMaterialized = Native
                }
        , gramDml =
            (gramDml defaultBaseGrammar)
                { dmlOnConflict = Native
                , dmlInsertModifierStyle = DuckDBInsertOr
                , dmlInsertColumnOrder = Native
                , dmlTupleAssignment = Native
                , dmlReturning = Native
                , dmlUpdateReturning = Native
                , dmlLeadingWith = Set.insert WithMerge (dmlLeadingWith (gramDml defaultBaseGrammar))
                , dmlMerge = Native
                , dmlMergeByName = True
                , dmlMergeUsingKeys = True
                , dmlUpdateFrom = Native
                , dmlDeleteUsing = Native
                , dmlUseNamespace = Native
                , dmlInsertDefaultValues = Native
                }
        , gramExpr =
            (gramExpr defaultBaseGrammar)
                { exprSubscriptStep = True
                , exprColonCast = Native
                , exprInRhsStyle = InDuckExpression
                , exprEmptyInList = Native
                , exprBraceStyle = BraceExprDuckStruct
                , exprTryCast = Native
                , exprPositionIn = Native
                , exprWithinGroup = Native
                , exprAggregateFilter = Native
                , exprAggregateFilterWithoutWhere = True
                , exprForbidCommonSubexprModifiers = True
                , exprNullsOrder = Native
                , exprWindowFrameGroups = Native
                , exprWindowFrameExclude = Native
                , exprNamedArgStyle = NamedArgColonEqOrArrow
                , exprBitwiseGenericPrec = True
                , exprPowerRightAssociative = False
                , exprPatternKeywords = Set.fromList ["GLOB", "NOT GLOB", "ILIKE", "NOT ILIKE"]
                , exprSimilarTo = Native
                , exprStarModifiers = StarModifierDuckDB duckdbNonColumnIdentifiers
                , exprListComprehension = Native
                , exprLambdaKeyword = Just duckdbNonColumnIdentifiers
                , exprFactorialPostfix = Native
                , exprIntervalStyle = IntervalDuckDB
                , exprStructTypeArgs = Native
                }
        , gramUtility =
            (gramUtility defaultBaseGrammar)
                { utilCopy = Native
                , utilCopyQuery = Native
                , utilAnalyze = ParseOnly
                , utilVacuum = VacuumPgDuck
                , utilAttachDetach = AttachDetachDuckDB
                , utilPrepareStyle = PrepareAsStatement
                , utilPrepareExecuteDeallocate = Native
                , utilTruncate = Native
                , utilPivotUnpivot = Native
                , utilShow = ParseOnly
                , utilCommentOn = ParseOnly
                , utilCall = CallRequireParens
                , utilInstallLoad = ParseOnly
                , utilDescribe = Native
                , utilSummarize = Native
                }
        , gramSession =
            (gramSession defaultBaseGrammar)
                { sessPragma = Native
                , sessPragmaRejectDuckBareOnDeleteTruncate = True
                , sessSet = Native
                , sessSetScopes = Set.fromList ["SESSION", "GLOBAL"]
                , sessSetAllowTo = Native
                , sessSetBareKeywords = Set.fromList ["OFF", "YES", "NO", "MEMORY", "NONE"]
                , sessSetValueRule = SetValueExprRejectBare (Set.fromList ["ON", "ALL"])
                , sessVariableStatements = ParseOnly
                , sessReset = Native
                , sessResetAll = Native
                }
        , gramTx =
            (gramTx defaultBaseGrammar)
                { txModes = TxModeReadOnlyWrite
                , txBeginModes = True
                , txStartStyle = TxBeginStandard
                , txAbort = Native
                }
        , gramBuiltins =
            (gramBuiltins defaultBaseGrammar)
                { builtinExtract = Native
                , builtinExtractFieldStyle = ExtractFieldIdentOrStringExcept duckdbNonColumnIdentifiers
                , builtinSubstringFrom = Native
                , builtinSubstringForOnly = Native
                , builtinSubstringCommaRange = Just (1, Nothing)
                , builtinTrimFrom = Native
                , builtinTrimAllowEmptyCharsFrom = Native
                , builtinTrimMultiAfterFrom = Native
                , builtinOverlay = Native
                , builtinTreatRejectUnqualified = True
                , builtinJsonArrayAggDistinct = Native
                , builtinJsonArrayAggAll = Native
                , builtinVariadicArg = Native
                , builtinNullTreatment = NullTreatmentArgumentRespectOrIgnore
                , builtinNiladicFuncs =
                    Set.fromList
                        [ "CURRENT_TIMESTAMP"
                        , "CURRENT_DATE"
                        , "CURRENT_TIME"
                        , "LOCALTIME"
                        , "LOCALTIMESTAMP"
                        , "CURRENT_USER"
                        , "CURRENT_ROLE"
                        , "SESSION_USER"
                        , "CURRENT_CATALOG"
                        , "CURRENT_SCHEMA"
                        ]
                }
        }

{- | DuckDB 2.0.1's non-ColId keywords. Verified against all entries from
duckdb_keywords() in prefix aliases, EXTRACT fields, and star exclusions.
This is raw grammar; the binder independently validates fields and names.
-}
duckdbNonColumnIdentifiers :: Set.Set BSC.ByteString
duckdbNonColumnIdentifiers =
    Set.fromList $
        BSC.words
            "ALL ANALYSE ANALYZE AND ANTI ANY ARRAY AS ASC ASOF ASYMMETRIC AT AUTHORIZATION BINARY BOTH \
            \BY CASE CAST CHECK COLLATE COLLATION COLUMN CONCURRENTLY CONSTRAINT CREATE CROSS DEFAULT \
            \DEFERRABLE DESC DESCRIBE DISTINCT DO ELSE END EXCEPT FALSE FETCH FOR FOREIGN FREEZE FROM \
            \FULL GLOB GROUP HAVING ILIKE IN INITIALLY INNER INTERSECT INTO IS ISNULL JOIN LAMBDA LATERAL \
            \LEADING LEFT LIKE LIMIT NATURAL NOT NOTNULL NULL OFFSET ON ONLY OR ORDER OUTER OVERLAPS \
            \PIVOT PIVOT_LONGER PIVOT_WIDER PLACING POSITIONAL PRIMARY QUALIFY REFERENCES RETURNING RIGHT \
            \SELECT SEMI SHOW SIMILAR SOME SUMMARIZE SYMMETRIC TABLE TABLESAMPLE THEN TO TRAILING TRUE \
            \UNION UNIQUE UNPACK UNPIVOT USING VARIADIC VERBOSE WHEN WHERE WINDOW WITH"

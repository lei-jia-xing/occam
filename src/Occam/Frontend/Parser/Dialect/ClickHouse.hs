{- | Declarative grammar profile for ClickHouse 26.8 LTS.

Upstream doc: https://clickhouse.com/docs/reference/syntax.md
Upstream source tag: v26.8.7.19-lts (src/Parsers/ParserSelectQuery.cpp#L249,#L536,#L653, src/Parsers/ParserCreateQuery.cpp#L750, src/Parsers/ParserInsertQuery.cpp#L48, src/Parsers/ParserAlterQuery.cpp#L27, src/Parsers/ParserDropQuery.cpp#L188, src/Parsers/Lexer.cpp#L127)
-}
module Occam.Frontend.Parser.Dialect.ClickHouse (
    clickhouseGrammar,
) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Occam.Parser.Grammar

-- | Declarative grammar profile for ClickHouse 26.8 (@v26.8.7.19-lts@).
clickhouseGrammar :: GrammarProfile
clickhouseGrammar =
    defaultBaseGrammar
        { gramTable =
            (gramTable defaultBaseGrammar)
                { tblTempKeywordAllowed = Unsupported
                , tblTableCheckRequiresParens = False
                , tblColumnConstraintNamed = Unsupported
                , tblColumnEphemeral = Native
                , tblColumnSettings = Native
                , tblInlineSkippingIndex = Native
                , tblInlineProjection = Native
                , tblClickHouseColumnClauses = Native
                , tblOptions =
                    (tblOptions (gramTable defaultBaseGrammar))
                        { tblOptEngineMode = EngineClickHouseExpr
                        , tblOptClickHouseClauses = Native
                        , tblOptSettings = Native
                        }
                }
        , gramIndex =
            (gramIndex defaultBaseGrammar)
                { idxClickHouseTypeGranularity = Native
                }
        , gramObjects =
            (gramObjects defaultBaseGrammar)
                { objSpecs =
                    Map.fromList
                        [ (ObjTable, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjIndex, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjView, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjMaterializedView, CreateObjectSpec Native Native Unsupported Unsupported)
                        , (ObjDatabase, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjFunction, CreateObjectSpec ParseOnly Native Unsupported Unsupported)
                        , (ObjDictionary, CreateObjectSpec ParseOnly Native Unsupported Unsupported)
                        ]
                , objViewTo = Native
                , objViewEngine = Native
                , objViewSettings = Native
                , objMatViewPopulate = Native
                , objRoutineStyle = RoutineClickHouseLambdaStyle
                }
        , gramAlter =
            (gramAlter defaultBaseGrammar)
                { alterTableModifySetting = Native
                , alterTableModifyColumn = Native
                , alterTableColumnSyntaxCH = True
                , alterTableMaterializeTtl = Native
                , alterTableStoragePartition = Native
                , alterTableCheckIfNotExists = Native
                , alterTableUpdateDelete = Native
                }
        , gramDrop =
            (gramDrop defaultBaseGrammar)
                { dropSpecs =
                    Map.fromList
                        [ (ObjTable, DropObjectSpec Native Native OnTableForbidden)
                        , (ObjIndex, DropObjectSpec Native Unsupported OnTableRequired)
                        , (ObjView, DropObjectSpec Native Native OnTableForbidden)
                        , (ObjDatabase, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjFunction, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        , (ObjDictionary, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        ]
                , dropSync = Native
                }
        , gramQuery =
            (gramQuery defaultBaseGrammar)
                { qryFromFirst = Native
                , qryDistinctOn = Native
                , qryGroupingSetsCubeRollup = Native
                , qryPrewhere = Native
                , qrySettings = Native
                , qryFormat = Native
                , qryGroupByModifierStyle = GroupByClickHouseModifiers
                , qryOrderByWithFill = Native
                , qryLimitBy = Native
                , qryQualify = Native
                , qryLimitComma = Native
                , qryTailStyle = TailClickHouse
                , qryTrailingComma = TrailingCommaUnaliasedOnly
                , qryFromFinal = Native
                , qryTableSampleStyle = TableSampleClickHouse
                , qryJoinLeftAssociative = True
                , qryJoinInnerNeedsCondition = True
                , qryJoinOuterNeedsCondition = True
                , qryJoinArray = Native
                , qryJoinAsof = Native
                , qryJoinClickHouseModifiers = Native
                , qryCteMaterialized = Native
                , qryScalarWith = Native
                , qryGroupByAll = Native
                }
        , gramDml =
            (gramDml defaultBaseGrammar)
                { dmlUseNamespace = Native
                , dmlInsertFormat = Native
                , dmlUpdateDeleteStyle = UpdateDeleteClickHouseLightweight
                }
        , gramExpr =
            (gramExpr defaultBaseGrammar)
                { exprInRhsStyle = InClickHouseNamed
                , exprCollationStyle = CollationClickHouseOrderLocale
                , exprBraceStyle = BraceExprClickHouseParameter
                , exprColonCast = Native
                , exprWordArithmetic = Native
                , exprCaret = Unsupported
                , exprPatternKeywords = Set.fromList ["ILIKE", "NOT ILIKE", "REGEXP"]
                , exprDotColonCast = Native
                , exprTupleFieldIndex = Native
                , exprLambdaArrow = Native
                , exprClickHouseTwoArgCast = Native
                , exprPositionIn = Native
                , exprPositionMinCommaArgs = Just 2
                , exprPositionInAllowCompare = True
                , exprAggregateFilter = Native
                , exprNullsOrder = Native
                , exprWindowFrameGroups = Native
                , exprStarModifiers = StarModifierClickHouseExcept
                , exprIntervalStyle = IntervalClickHouse
                }
        , gramUtility =
            (gramUtility defaultBaseGrammar)
                { utilAttachDetach = AttachDetachClickHouse
                , utilTruncate = Native
                , utilTruncateIfExists = Native
                , utilTruncateSync = Native
                , utilRenameTable = Native
                , utilOptimizeStyle = OptimizeClickHouse
                , utilShow = ParseOnly
                , utilClickHouseOnCluster = Native
                , utilDescribe = Native
                , utilSystemStmt = ParseOnly
                , utilExchange = ParseOnly
                , utilExistsObj = Native
                }
        , gramSession =
            (gramSession defaultBaseGrammar)
                { sessGrantRevoke = ParseOnly
                , sessSet = Native
                , sessSetValueRule = SetValueLiteralOnly
                , sessSetMultipleItems = True
                }
        , gramTx =
            (gramTx defaultBaseGrammar)
                { txBeginStyle = TxBeginRequireTransaction
                , txEnd = Unsupported
                , txCommitRollbackWork = Unsupported
                , txCommitRollbackTransaction = Unsupported
                }
        , gramBuiltins =
            (gramBuiltins defaultBaseGrammar)
                { builtinExtract = Native
                , builtinExtractFieldStyle = ExtractFieldAllowed clickhouseExtractFields
                , builtinExtractAllowEmpty = True
                , builtinExtractAllowRegularCall = True
                , builtinSubstringFrom = Native
                , builtinSubstringCommaRange = Just (2, Nothing)
                , builtinTrimFrom = Native
                , builtinTrimAllowEmptyCharsFrom = Native
                , builtinTrimRequireCharsAfterMode = True
                , builtinTrimRequireModeForChars = True
                , builtinTrimMultiAfterFrom = Native
                , builtinOverlay = Native
                , builtinJsonArrayAggNoOrderBy = True
                , builtinJsonArrayAggDistinct = Native
                , builtinJsonArrayAggAll = Native
                , builtinSpecialCommaAllowDistinct = True
                , builtinCallOrderByFuncs = Just Set.empty
                , builtinCurriedCall = Native
                , builtinNullTreatment = NullTreatmentSuffixRespectOrIgnore
                , builtinNiladicFuncs =
                    Set.fromList
                        [ "CURRENT_TIMESTAMP"
                        , "CURRENT_DATE"
                        , "LOCALTIME"
                        , "LOCALTIMESTAMP"
                        , "CURRENT_USER"
                        , "SESSION_USER"
                        ]
                }
        }
    where
        clickhouseExtractFields =
            Set.fromList
                [ "YEAR"
                , "YEARS"
                , "QUARTER"
                , "QUARTERS"
                , "Q"
                , "MONTH"
                , "MONTHS"
                , "WEEK"
                , "WEEKS"
                , "DAY"
                , "DAYS"
                , "D"
                , "HOUR"
                , "HOURS"
                , "H"
                , "MINUTE"
                , "MINUTES"
                , "M"
                , "SECOND"
                , "SECONDS"
                , "S"
                , "MILLISECOND"
                , "MILLISECONDS"
                , "MS"
                , "MICROSECOND"
                , "MICROSECONDS"
                , "NANOSECOND"
                , "NANOSECONDS"
                , "NS"
                , "SQL_TSI_YEAR"
                , "SQL_TSI_QUARTER"
                , "SQL_TSI_MONTH"
                , "SQL_TSI_WEEK"
                , "SQL_TSI_DAY"
                , "SQL_TSI_HOUR"
                , "SQL_TSI_MINUTE"
                , "SQL_TSI_SECOND"
                , "SQL_TSI_MICROSECOND"
                , "SQL_TSI_MILLISECOND"
                , "SQL_TSI_NANOSECOND"
                , "EPOCH"
                , "TIMEZONE_HOUR"
                , "TIMEZONE_MINUTE"
                , "ISODOW"
                , "ISOYEAR"
                , "DOW"
                , "DOY"
                , "DECADE"
                , "CENTURY"
                , "MILLENNIUM"
                ]

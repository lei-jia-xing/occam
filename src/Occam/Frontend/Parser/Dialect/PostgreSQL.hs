{- | Declarative grammar profile for PostgreSQL 18.

Upstream doc: https://www.postgresql.org/docs/18/sql-commands.html
Upstream source tag: REL_18_0 (src/backend/parser/gram.y#L991,#L2094,#L3265,#L3612,#L4707,#L4775,#L5900,#L6390,#L6583,#L6916,#L7126,#L7150,#L8195,#L9297,#L10381,#L11617,#L11630,#L11908,#L11940,#L12021,#L12239,#L12427,#L12497,#L12573,#L12823,#L12970,#L13922,#L13936,#L13961,#L14824,#L18136, src/backend/parser/scan.l#L213,#L285,#L328)
-}
module Occam.Frontend.Parser.Dialect.PostgreSQL (
    postgresqlGrammar,
) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Occam.Parser.Grammar

-- | Declarative grammar profile for PostgreSQL 18 (@REL_18_0@).
postgresqlGrammar :: GrammarProfile
postgresqlGrammar =
    defaultBaseGrammar
        { gramStats =
            StatisticsGrammar
                { statsParamKind = StatsParamPg
                , statsSupportedKinds = Set.fromList ["NDISTINCT", "DEPENDENCIES", "MCV"]
                }
        , gramTable =
            (gramTable defaultBaseGrammar)
                { tblEmptyColumnList = Native
                , tblPartitionOf = Native
                , tblCtasWithData = Native
                , tblMaxRelationParts = Just 3
                , tblColumnGeneratedIdentity = Native
                , tblForeignKeyDeferrable = Native
                , tblForeignKeyTiming = Native
                , tblTemporalKeys = Native
                , tblInlineConstraintUsingIndex = Native
                , tblOptions =
                    (tblOptions (gramTable defaultBaseGrammar))
                        { tblOptPgInherits = Native
                        , tblOptPgPartitionBy = Native
                        }
                }
        , gramIndex =
            (gramIndex defaultBaseGrammar)
                { idxUnnamed = Native
                , idxConcurrently = Native
                , idxIfNotExists = Native
                , idxUsingMethod = Native
                , idxUsingOutsideOwner = Native
                , idxInclude = Native
                , idxNullsNotDistinct = Native
                , idxWherePredicate = Native
                , idxKeyCollation = IndexCollationQualifiedName
                }
        , gramObjects =
            (gramObjects defaultBaseGrammar)
                { objViewCheckOption = Native
                , objSpecs =
                    Map.fromList
                        [ (ObjTable, CreateObjectSpec Native Unsupported Native Native)
                        , (ObjIndex, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjView, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjMaterializedView, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjSequence, CreateObjectSpec Native Unsupported Native Native)
                        , (ObjSchema, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjDatabase, CreateObjectSpec ParseOnly Unsupported Unsupported Unsupported)
                        , (ObjStatistics, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjPolicy, CreateObjectSpec ParseOnly Unsupported Unsupported Unsupported)
                        , (ObjRule, CreateObjectSpec ParseOnly ParseOnly Unsupported Unsupported)
                        , (ObjTrigger, CreateObjectSpec Native Native Unsupported Unsupported)
                        , (ObjFunction, CreateObjectSpec ParseOnly Native Unsupported Unsupported)
                        , (ObjProcedure, CreateObjectSpec ParseOnly Native Unsupported Unsupported)
                        , (ObjAggregate, CreateObjectSpec ParseOnly ParseOnly Unsupported Unsupported)
                        , (ObjExtension, CreateObjectSpec ParseOnly Unsupported Unsupported Unsupported)
                        , (ObjDomain, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjType, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        ]
                , objTriggerInsteadOf = Native
                , objTriggerReferencing = Native
                , objTriggerOptionalEach = True
                , objTriggerForEachStatement = Native
                , objTriggerWhen = Native
                , objTriggerWhenRequireParen = True
                , objTriggerTruncate = Native
                , objTriggerMultiEvent = Native
                , objTriggerBody = TriggerBodyPgExecute
                , objRoutineStyle = RoutinePgStyle
                , objRoutineParamModes = Set.fromList ["IN", "OUT", "INOUT", "VARIADIC"]
                , objTypeStyle = TypeDdlPg
                }
        , gramAlter =
            (gramAlter defaultBaseGrammar)
                { alterView = Native
                , alterViewRename = Native
                , alterViewAlterColumn = ParseOnly
                , alterViewSet = ParseOnly
                , alterViewReset = ParseOnly
                , alterViewOwnerTo = ParseOnly
                , alterType = Native
                , alterDomain = Native
                , alterSequenceRename = Native
                , alterStatistics = Native
                , alterTablePartitionInherit = Native
                , -- https://www.postgresql.org/docs/18/sql-altertable.html
                  alterTableConstraintValidation = Native
                , alterTableRenameConstraint = Native
                , alterTableOwnerTo = ParseOnly
                , alterTableSetLogged = ParseOnly
                , alterTableSetSchema = Native
                , alterTableRls = ParseOnly
                , alterColumnStatistics = Native
                , alterColumnGeneratedIdentity = Native
                , alterColumnOptions = ParseOnly
                , alterColumnTypeUsing = Native
                , alterTableOnly = Native
                , alterTableStar = Native
                , alterForbidMultiWithRename = True
                }
        , gramDrop =
            (gramDrop defaultBaseGrammar)
                { dropSpecs =
                    Map.fromList
                        [ (ObjTable, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjIndex, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjView, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjMaterializedView, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjSequence, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjSchema, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjDatabase, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjStatistics, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjTrigger, DropObjectSpec Native Unsupported OnTableRequired)
                        , (ObjPolicy, DropObjectSpec ParseOnly Unsupported OnTableRequired)
                        , (ObjRule, DropObjectSpec ParseOnly Unsupported OnTableRequired)
                        , (ObjFunction, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        , (ObjProcedure, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        , (ObjAggregate, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        , (ObjConversion, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        , (ObjDomain, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjType, DropObjectSpec Native Unsupported OnTableForbidden)
                        ]
                , dropIndexConcurrently = Native
                , dropRoutineArgTypes = ParseOnly
                }
        , gramQuery =
            (gramQuery defaultBaseGrammar)
                { qryStandaloneTable = Native
                , qryGroupedAfterWith = Native
                , qryDistinctOn = Native
                , qryGroupingSetsCubeRollup = Native
                , qryGroupByQuantifier = Native
                , qrySelectIntoMode = SelectIntoTable
                , qryFetchStyle = FetchOnlyOrWithTies
                , qryTailStyle = TailPostgreSQL
                , qryCteTraversal = CteTraversalPostgreSQL
                , qryRowLocking =
                    RowLockingGrammar
                        { lockSupported = Native
                        , lockForShare = Native
                        , lockInShareMode = Unsupported
                        , lockNumericWait = Unsupported
                        , lockForNoKeyUpdate = Native
                        , lockForKeyShare = Native
                        , lockOfTables = Native
                        }
                , qryFromOnly = Native
                , qryFromDescendantStar = Native
                , qryTableSampleStyle = TableSamplePostgreSQL
                , qryRowsFrom = Native
                , qryTableFunctionOrdinality = Native
                , qryLateral = LateralQueryOrFunction
                , qryJoinInnerNeedsCondition = True
                , qryJoinOuterNeedsCondition = True
                , qryEmptySelectList = Native
                , qryCteDmlBodies = Set.fromList [WithInsert, WithUpdate, WithDelete, WithMerge]
                , qryRecursiveCteDml = Native
                , qryCteMaterialized = Native
                , qryCteNotMaterialized = Native
                }
        , gramDml =
            (gramDml defaultBaseGrammar)
                { dmlOnConflict = Native
                , dmlInsertRequireInto = True
                , dmlInsertOverriding = Native
                , dmlReturningAliases = Native
                , dmlTupleAssignment = Native
                , dmlAssignmentTargetStyle = AssignmentPostgreSQLPath
                , dmlOnConflictOnConstraint = Native
                , dmlReturning = Native
                , dmlUpdateReturning = Native
                , dmlLeadingWith = Set.insert WithMerge (dmlLeadingWith (gramDml defaultBaseGrammar))
                , dmlMerge = Native
                , dmlMergeRestrictActions = True
                , dmlUpdateOnly = Native
                , dmlUpdateStar = Native
                , dmlUpdateFrom = Native
                , dmlDeleteOnly = Native
                , dmlDeleteStar = Native
                , dmlDeleteUsing = Native
                , dmlInsertDefaultValues = Native
                }
        , gramExpr =
            (gramExpr defaultBaseGrammar)
                { exprColonCast = Native
                , exprSymbolicOperators = PostgreSQLSymbolicOperators
                , exprPowerRightAssociative = False
                , exprSimilarTo = Native
                , exprSimilarToEscape = Native
                , exprPatternKeywords = Set.fromList ["ILIKE", "NOT ILIKE"]
                , exprCompositeWildcard = Native
                , exprPositionIn = Native
                , exprPositionInAllowCompare = True
                , exprWithinGroup = Native
                , exprAggregateFilter = Native
                , exprForbidCommonSubexprModifiers = True
                , exprNullsOrder = Native
                , exprWindowFrameGroups = Native
                , exprWindowFrameExclude = Native
                , exprNamedArgStyle = NamedArgColonEqOrArrow
                , exprBitwiseGenericPrec = True
                , exprIntervalStyle = IntervalPostgreSQL
                }
        , gramUtility =
            (gramUtility defaultBaseGrammar)
                { utilRefreshMatView = Native
                , utilCopy = Native
                , utilCopyQuery = Native
                , utilAnalyze = ParseOnly
                , utilVacuum = VacuumPgDuck
                , utilCursor = Native
                , utilPrepareStyle = PrepareAsStatement
                , utilPrepareExecuteDeallocate = Native
                , utilPrepareTypedParams = Native
                , utilTruncate = Native
                , utilTruncateOnly = Native
                , utilTruncateMulti = Native
                , utilTruncateIdentity = Native
                , utilTruncateCascade = Native
                , utilNotify = Native
                , utilShow = ParseOnly
                , utilCommentOn = ParseOnly
                , utilDo = DoPgBlock
                , utilCall = CallRequireParens
                , utilReindex = ReindexPg
                }
        , gramSession =
            (gramSession defaultBaseGrammar)
                { sessGrantRevoke = ParseOnly
                , sessSet = Native
                , sessSetScopes = Set.fromList ["SESSION", "LOCAL"]
                , sessSetAllowTo = Native
                , sessSetBareKeywords = Set.fromList ["ON", "OFF", "YES", "NO", "MEMORY", "NONE"]
                , sessSetValueRule = SetValuePgVar
                , sessSetTransaction = Native
                , sessSetConstraints = Native
                , sessSetSessionCharacteristics = Native
                , sessSetTxSnapshot = ParseOnly
                , sessSetRole = Native
                , sessSetSessionAuth = Native
                , sessReset = Native
                , sessResetAll = Native
                , sessResetRole = Native
                , sessResetSessionAuth = Native
                }
        , gramTx =
            (gramTx defaultBaseGrammar)
                { txBeginStyle = TxBeginPgModes
                , txModes = TxModePg
                , txBeginModes = True
                , txSavepoint = Native
                , txStart = Native
                , txEnd = Native
                , txAbort = Native
                , txCompletionStyle = TxCompletionChain
                , txCommitRollbackWork = Native
                , txCommitRollbackTransaction = Native
                }
        , gramBuiltins =
            (gramBuiltins defaultBaseGrammar)
                { builtinExtract = Native
                , builtinExtractFieldStyle = ExtractFieldIdentOrString
                , builtinSubstringFrom = Native
                , builtinSubstringForOnly = Native
                , builtinSubstringForBeforeFrom = Native
                , builtinSubstringSimilar = Native
                , builtinTrimFrom = Native
                , builtinTrimAllowEmptyCharsFrom = Native
                , builtinTrimMultiAfterFrom = Native
                , builtinOverlay = Native
                , builtinOverlayAllowEmpty = True
                , builtinNormalize = Native
                , builtinTreat = Native
                , builtinXml = Native
                , builtinXmlTable = Native
                , builtinSqlJsonClauses = Native
                , builtinJsonValueReturning = Native
                , builtinJsonValueRequireTwoArgs = True
                , builtinJsonTable = Native
                , builtinJsonTableOptionalPath = Native
                , builtinJsonTableExistsBehaviors = JsonTableExistsPgBoolOnly
                , builtinJsonTableAllowEmptyBehaviors = True
                , builtinJsonTableTopLevelOnError = Native
                , builtinVariadicArg = Native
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
        , gramSplitter =
            (gramSplitter defaultBaseGrammar)
                { splitAllowBeginAtomic = Native
                , splitEndLoopClosesWhileFor = True
                }
        }

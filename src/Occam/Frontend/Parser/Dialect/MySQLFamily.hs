{- | Shared MySQL-family declarative grammar foundation (MySQL and MariaDB).

Upstream doc (MySQL 8.4): https://dev.mysql.com/doc/refman/8.4/en/sql-statements.html
Upstream doc (MariaDB): https://mariadb.com/kb/en/sql-statements/
Upstream source tags: mysql-8.4.11 (sql/sql_yacc.yy#L11077,#L11483,#L15780); mariadb-11.4.13 (sql/sql_yacc.yy#L11004,#L11349)
-}
module Occam.Frontend.Parser.Dialect.MySQLFamily (
    mysqlFamilyGrammar,
    mysqlFamilyAlterOptionWords,
    mysqlFamilyWindowAggFuncs,
    mysqlFamilyDistinctFuncs,
    mysqlFamilyAllFuncs,
) where

import Data.ByteString (ByteString)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Occam.Parser.Grammar

-- | Base MySQL-family grammar profile parameterized by 'MySQL' vs 'MariaDB' overrides.
mysqlFamilyGrammar :: GrammarProfile
mysqlFamilyGrammar =
    defaultBaseGrammar
        { gramTable =
            (gramTable defaultBaseGrammar)
                { tblTempKeywordAllowed = Unsupported
                , tblCtasWithoutAs = Native
                , tblStandaloneLike = Native
                , tblColumnKeyAttr = Native
                , tblColumnOnUpdate = Native
                , tblInlineIndexMethod = Native
                , tblInlineFulltextIndex = Native
                , tblPartitionSpecs = Native
                , tblOptions =
                    (tblOptions (gramTable defaultBaseGrammar))
                        { tblOptEngineMode = EngineTableOption
                        , tblOptCharset = Native
                        , tblOptAutoIncrement = Native
                        , tblOptMySQLCommon = Native
                        }
                }
        , gramIndex =
            (gramIndex defaultBaseGrammar)
                { idxFulltext = Native
                , idxUsingMethod = Native
                , idxUsingOutsideOwner = Native
                , idxPrefixLength = Native
                }
        , gramObjects =
            (gramObjects defaultBaseGrammar)
                { objSpecs =
                    Map.fromList
                        [ (ObjTable, CreateObjectSpec Native Unsupported Native Unsupported)
                        , (ObjIndex, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjView, CreateObjectSpec Native Native Unsupported Unsupported)
                        , (ObjSchema, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjDatabase, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjTrigger, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjFunction, CreateObjectSpec ParseOnly Unsupported Unsupported Unsupported)
                        , (ObjProcedure, CreateObjectSpec ParseOnly Unsupported Unsupported Unsupported)
                        ]
                , objViewAlgorithm = Native
                , objTriggerBody = TriggerBodyMySQL
                , objRoutineStyle = RoutineMySQLFamilyStyle
                , objRoutineRejectReservedName = True
                , objRoutineParamModes = Set.fromList ["IN", "OUT", "INOUT"]
                }
        , gramAlter =
            (gramAlter defaultBaseGrammar)
                { alterView = Native
                , alterViewAsQuery = Native
                , alterTableModifyColumn = Native
                , alterTableColumnPosition = Native
                , alterTableChangeColumn = Native
                , alterTableAddIndex = Native
                , alterTableOptionWords = mysqlFamilyAlterOptionWords
                }
        , gramDrop =
            (gramDrop defaultBaseGrammar)
                { dropSpecs =
                    Map.fromList
                        [ (ObjTable, DropObjectSpec Native Native OnTableForbidden)
                        , (ObjIndex, DropObjectSpec Native Unsupported OnTableRequired)
                        , (ObjView, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjSchema, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjDatabase, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjTrigger, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjFunction, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        , (ObjProcedure, DropObjectSpec ParseOnly Unsupported OnTableForbidden)
                        ]
                }
        , gramQuery =
            (gramQuery defaultBaseGrammar)
                { qryStandaloneTable = Native
                , qryGroupedAfterWith = Native
                , qryMySQLSelectModifiers = Native
                , qryMySQLTableModifiers = Native
                , qrySelectIntoMode = SelectIntoVariables
                , qryLimitComma = Native
                , qryRowLocking =
                    RowLockingGrammar
                        { lockSupported = Native
                        , lockForShare = Unsupported
                        , lockInShareMode = Native
                        , lockNumericWait = Unsupported
                        , lockForNoKeyUpdate = Unsupported
                        , lockForKeyShare = Unsupported
                        , lockOfTables = Unsupported
                        }
                , qryTableFunctions = TVFOnly (Set.singleton "JSON_TABLE")
                , qryJoinFull = Unsupported
                , qryJoinStraight = Native
                , qryJoinCrossAllowsConstraint = Native
                , qryJoinOuterNeedsCondition = True
                }
        , gramDml =
            (gramDml defaultBaseGrammar)
                { dmlReplace = Native
                , -- MySQL 8.4 and MariaDB 13.1.2 share this placement.
                  -- INSERT/REPLACE may instead begin their source query with WITH.
                  dmlLeadingWith = Set.fromList [WithUpdate, WithDelete]
                , dmlInsertModifierStyle = MySQLInsertModifiers
                , dmlInsertPartition = Native
                , dmlOnDuplicateKey = Native
                , dmlUpdateOrderLimit = Native
                , dmlMultiTableUpdate = Native
                , dmlMultiTableDelete = Native
                , dmlDeleteOrderLimit = Native
                , dmlLimitStyle = DmlLimitMySQLCount
                , dmlUseNamespace = Native
                , dmlInsertEmptyLists = Native
                , dmlInsertSet = Native
                , dmlInsertSingularValue = Native
                }
        , gramExpr =
            (gramExpr defaultBaseGrammar)
                { exprColonEqAssign = Native
                , exprWordArithmetic = Native
                , exprLogicalXor = Native
                , exprSoundsLike = Native
                , exprSymbolicOperators = MySQLSymbolicOperators PipesAsOr
                , exprPatternKeywords = Set.fromList ["REGEXP", "NOT REGEXP", "RLIKE", "NOT RLIKE"]
                , exprCharsetStringIntroducer = Native
                , exprPositionIn = Native
                , exprOverRestrictedFuncs = OverFuncRestricted mysqlFamilyWindowAggFuncs
                , exprCaretIsBitXor = True
                , exprNotForbidsHigherPrec = True
                , exprIntervalStyle = IntervalMySQL
                , exprSignedIntTypeSuffix = True
                }
        , gramUtility =
            (gramUtility defaultBaseGrammar)
                { utilAnalyze = ParseOnly
                , utilPrepareExecuteDeallocate = Native
                , utilTruncate = Native
                , utilRenameTable = Native
                , utilOptimizeStyle = OptimizeGeneric
                , utilShow = ParseOnly
                , utilShowDiagnostics = ParseOnly
                , utilDo = DoExprList
                , utilCall = CallOptionalParens
                , utilDescribe = Native
                }
        , gramSession =
            (gramSession defaultBaseGrammar)
                { sessGrantRevoke = ParseOnly
                , sessSet = Native
                , sessSetScopes = Set.fromList ["SESSION", "LOCAL", "GLOBAL"]
                , sessSetAllowTo = Unsupported
                , sessSetBareKeywords = Set.fromList ["ON", "OFF", "YES", "NO", "MEMORY", "ALL", "NONE"]
                , sessSetTransaction = Native
                , sessSetGlobalTransaction = Native
                , sessSetNames = Native
                , sessSetCharset = Native
                , sessLockUnlockTables = Native
                , sessSetMultipleItems = True
                }
        , gramTx =
            (gramTx defaultBaseGrammar)
                { txBeginStyle = TxBeginWorkOnly
                , txModes = TxModeMySQLFamily
                , txSavepoint = Native
                , txReleaseRequireSavepoint = True
                , txStart = Native
                , txEnd = Unsupported
                , txCompletionStyle = TxCompletionChainRelease
                , txCommitRollbackWork = Native
                , txCommitRollbackTransaction = Unsupported
                }
        , gramBuiltins =
            (gramBuiltins defaultBaseGrammar)
                { builtinExtract = Native
                , builtinExtractFieldStyle = ExtractFieldAllowed mysqlFamilyExtractFields
                , builtinSubstringFrom = Native
                , builtinSubstringAliasSubstr = True
                , builtinSubstringCommaRange = Just (2, Just 3)
                , builtinTrimFrom = Native
                , builtinTrimMaxPlainArgs = Just 1
                , builtinJsonObjectAggRequireTwoCommaArgs = True
                , builtinJsonTable = Native
                , builtinJsonTableOptionalPath = Unsupported
                , builtinJsonTableAnyOrderBehaviors = True
                , builtinJsonTableAllowEmptyBehaviors = False
                , builtinJsonTableTopLevelOnError = Unsupported
                , builtinCallDistinctFuncs = Just mysqlFamilyDistinctFuncs
                , builtinCallAllFuncs = Just mysqlFamilyAllFuncs
                , builtinCallOrderByFuncs = Just (Set.singleton "GROUP_CONCAT")
                , builtinCallSeparatorFuncs = Just (Set.singleton "GROUP_CONCAT")
                , builtinNiladicFuncs =
                    Set.fromList
                        [ "CURRENT_TIMESTAMP"
                        , "CURRENT_DATE"
                        , "CURRENT_TIME"
                        , "LOCALTIME"
                        , "LOCALTIMESTAMP"
                        , "CURRENT_USER"
                        ]
                }
        }

-- | Table-option keywords accepted directly inside @ALTER TABLE ...@ in MySQL-family SQL.
mysqlFamilyAlterOptionWords :: Set ByteString
mysqlFamilyAlterOptionWords =
    Set.fromList
        [ "ALGORITHM"
        , "LOCK"
        , "UNION"
        , "INSERT_METHOD"
        , "ENGINE"
        , "CHARSET"
        , "CHARACTER"
        , "DEFAULT"
        , "COLLATE"
        , "ROW_FORMAT"
        , "AUTO_INCREMENT"
        , "COMMENT"
        , "KEY_BLOCK_SIZE"
        , "PACK_KEYS"
        , "STATS_PERSISTENT"
        , "STATS_AUTO_RECALC"
        , "DELAY_KEY_WRITE"
        , "COMPRESSION"
        ]

-- | Built-in aggregate and window functions allowed before @OVER (...)@ in MySQL 8.4 / MariaDB 11.4.
mysqlFamilyWindowAggFuncs :: Set ByteString
mysqlFamilyWindowAggFuncs =
    Set.fromList
        [ "AVG"
        , "BIT_AND"
        , "BIT_OR"
        , "BIT_XOR"
        , "COUNT"
        , "CUME_DIST"
        , "DENSE_RANK"
        , "FIRST_VALUE"
        , "GROUP_CONCAT"
        , "JSON_ARRAYAGG"
        , "JSON_OBJECTAGG"
        , "LAG"
        , "LAST_VALUE"
        , "LEAD"
        , "MAX"
        , "MIN"
        , "NTH_VALUE"
        , "NTILE"
        , "PERCENT_RANK"
        , "RANK"
        , "ROW_NUMBER"
        , "STD"
        , "STDDEV"
        , "STDDEV_POP"
        , "STDDEV_SAMP"
        , "SUM"
        , "VAR_POP"
        , "VAR_SAMP"
        , "VARIANCE"
        ]

-- | Interval field keywords accepted by MySQL 8.4 / MariaDB 11.4 @EXTRACT(field FROM expr)@.
mysqlFamilyExtractFields :: Set ByteString
mysqlFamilyExtractFields =
    Set.fromList
        [ "YEAR"
        , "QUARTER"
        , "MONTH"
        , "WEEK"
        , "DAY"
        , "HOUR"
        , "MINUTE"
        , "SECOND"
        , "MICROSECOND"
        , "YEAR_MONTH"
        , "DAY_HOUR"
        , "DAY_MINUTE"
        , "DAY_SECOND"
        , "DAY_MICROSECOND"
        , "HOUR_MINUTE"
        , "HOUR_SECOND"
        , "HOUR_MICROSECOND"
        , "MINUTE_SECOND"
        , "MINUTE_MICROSECOND"
        , "SECOND_MICROSECOND"
        , "SQL_TSI_YEAR"
        , "SQL_TSI_QUARTER"
        , "SQL_TSI_MONTH"
        , "SQL_TSI_WEEK"
        , "SQL_TSI_DAY"
        , "SQL_TSI_HOUR"
        , "SQL_TSI_MINUTE"
        , "SQL_TSI_SECOND"
        ]

-- | Base aggregate functions accepting @DISTINCT@ in MySQL 8.4 / MariaDB 11.4.
mysqlFamilyDistinctFuncs :: Set ByteString
mysqlFamilyDistinctFuncs =
    Set.fromList ["COUNT", "SUM", "AVG", "MIN", "MAX", "GROUP_CONCAT"]

-- | Base aggregate functions accepting @ALL@ in MySQL 8.4 / MariaDB 11.4.
mysqlFamilyAllFuncs :: Set ByteString
mysqlFamilyAllFuncs =
    Set.fromList ["COUNT", "SUM", "AVG", "MIN", "MAX"]

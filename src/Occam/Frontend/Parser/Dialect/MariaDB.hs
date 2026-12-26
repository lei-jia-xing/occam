{- | Declarative grammar profile for current MariaDB GA.

Upstream doc: https://mariadb.com/kb/en/sql-statements/
Current DML WITH placement: mariadb-13.1.2 (sql/sql_yacc.yy#L14173,#L14195,#L14490,#L14585).
Earlier provenance for other productions: mariadb-11.4.13 (sql/sql_yacc.yy#L2494,#L6101,#L7200,#L8657,#L11004,#L11349,#L11377,#L13028,#L13194,#L18347, sql/sql_lex.cc#L2094,#L2397)
-}
module Occam.Frontend.Parser.Dialect.MariaDB (
    mariadbGrammar,
) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Occam.Frontend.Parser.Dialect.MySQLFamily (
    mysqlFamilyDistinctFuncs,
    mysqlFamilyGrammar,
    mysqlFamilyWindowAggFuncs,
 )
import Occam.Parser.Grammar

-- | Single declarative grammar profile for MariaDB, targeting current GA.
mariadbGrammar :: GrammarProfile
mariadbGrammar =
    mysqlFamilyGrammar
        { gramTable =
            (gramTable mysqlFamilyGrammar)
                { tblPeriodFor = Native
                , tblGeneratedRowStartEnd = Native
                , tblAutoRangePartitions = Native
                }
        , gramIndex =
            (gramIndex mysqlFamilyGrammar)
                { idxExpressionKeys = Unsupported
                }
        , gramObjects =
            (gramObjects mysqlFamilyGrammar)
                { objSpecs =
                    Map.fromList
                        [ (ObjTable, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjIndex, CreateObjectSpec Native Native Unsupported Unsupported)
                        , (ObjView, CreateObjectSpec Native Native Unsupported Unsupported)
                        , (ObjSequence, CreateObjectSpec Native Native Native Unsupported)
                        , (ObjSchema, CreateObjectSpec Native Native Unsupported Unsupported)
                        , (ObjDatabase, CreateObjectSpec Native Native Unsupported Unsupported)
                        , (ObjTrigger, CreateObjectSpec Native Native Unsupported Unsupported)
                        , (ObjFunction, CreateObjectSpec ParseOnly Native Unsupported Unsupported)
                        , (ObjProcedure, CreateObjectSpec ParseOnly Native Unsupported Unsupported)
                        ]
                , objTriggerBody = TriggerBodyMariaDB
                }
        , gramDrop =
            (gramDrop mysqlFamilyGrammar)
                { dropSpecs =
                    Map.insert
                        ObjSequence
                        (DropObjectSpec Native Native OnTableForbidden)
                        (dropSpecs (gramDrop mysqlFamilyGrammar))
                }
        , gramQuery =
            (gramQuery mysqlFamilyGrammar)
                { qryCteTraversal = CteTraversalMariaDB
                , qryFetchStyle = FetchMariaDB
                , qryMariaDBSystemTime = Native
                , qryGroupByModifierStyle = GroupByMariaDBRollup
                , qrySelectIntoInSubquery = Unsupported
                , qryJoinNaturalStraight = Native
                , qryRowLocking = (qryRowLocking (gramQuery mysqlFamilyGrammar)) {lockNumericWait = Native}
                }
        , gramDml =
            (gramDml mysqlFamilyGrammar)
                { dmlReturning = Native
                , dmlUpdateReturning = Native
                , dmlMariaDBDeleteHistory = Native
                , dmlMultiTableUpdateOrderLimit = Native
                , dmlLimitStyle = DmlLimitMariaDBCount
                }
        , gramExpr =
            (gramExpr mysqlFamilyGrammar)
                { exprMariaSequenceValue = True
                , exprWithinGroup = Native
                , exprWithinGroupRequireOver = True
                , exprOverRestrictedFuncs =
                    OverFuncRestricted
                        ( mysqlFamilyWindowAggFuncs
                            <> Set.fromList ["MEDIAN", "PERCENTILE_CONT", "PERCENTILE_DISC"]
                        )
                }
        , gramUtility =
            (gramUtility mysqlFamilyGrammar)
                { utilPrepareStyle = PrepareFromExprAny
                }
        , gramBuiltins =
            (gramBuiltins mysqlFamilyGrammar)
                { builtinWithinGroupFuncs = Just (Set.fromList ["MEDIAN", "PERCENTILE_CONT", "PERCENTILE_DISC"])
                , builtinJsonArrayAggCommaRange = Just (1, Nothing)
                , builtinJsonArrayAggDistinct = Native
                , builtinJsonArrayAggOrderLimit = Native
                , builtinJsonTableExistsBehaviors = JsonTableExistsNone
                , builtinCallDistinctFuncs = Just (Set.insert "JSON_ARRAYAGG" mysqlFamilyDistinctFuncs)
                , builtinCallOrderByFuncs = Just (Set.fromList ["GROUP_CONCAT", "JSON_ARRAYAGG"])
                , builtinCallLimitFuncs = Just (Set.fromList ["GROUP_CONCAT", "JSON_ARRAYAGG"])
                , builtinNiladicFuncs =
                    Set.insert "CURRENT_ROLE" (builtinNiladicFuncs (gramBuiltins mysqlFamilyGrammar))
                }
        , gramSplitter =
            (gramSplitter mysqlFamilyGrammar)
                { splitAllowAnonymousBeginBlock = True
                }
        }

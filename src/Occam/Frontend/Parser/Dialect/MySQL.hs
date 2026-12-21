{- | Declarative grammar profile for MySQL 8.4.

Upstream doc: https://dev.mysql.com/doc/refman/8.4/en/sql-statements.html
Upstream source tag: mysql-8.4.11 (sql/sql_yacc.yy#L2403,#L3269,#L7947,#L9672,#L10467,#L11077,#L11483,#L12720,#L12733,#L13064,#L15780, sql/sql_lex.cc#L1502,#L1912)
-}
module Occam.Frontend.Parser.Dialect.MySQL (
    mysqlGrammar,
) where

import Data.Set qualified as Set
import Occam.Frontend.Parser.Dialect.MySQLFamily (
    mysqlFamilyAllFuncs,
    mysqlFamilyGrammar,
 )
import Occam.Parser.Grammar

-- | Declarative grammar profile for MySQL 8.4.11 (@mysql-8.4.11@).
mysqlGrammar :: GrammarProfile
mysqlGrammar =
    mysqlFamilyGrammar
        { gramExpr = (gramExpr mysqlFamilyGrammar) {exprMemberOf = Native}
        , gramTable =
            (gramTable mysqlFamilyGrammar)
                { tblColumnDefaultPolicy = DefaultExprMySQLValid
                , tblOptions =
                    (tblOptions (gramTable mysqlFamilyGrammar))
                        { tblOptMySQLOnly = Native
                        }
                }
        , gramQuery =
            (gramQuery mysqlFamilyGrammar)
                { qryRowLocking =
                    (qryRowLocking (gramQuery mysqlFamilyGrammar))
                        { lockForShare = Native
                        , lockOfTables = Native
                        }
                , qryGroupByModifierStyle = GroupByMySQLRollup
                , qryValuesStyle = ValuesMySQLRowKeyword
                , qryLateral = LateralOrdinarySource
                }
        , gramDml =
            (gramDml mysqlFamilyGrammar)
                { dmlInsertValuesRowAlias = Native
                , dmlInsertRowStyle = ValuesMySQLRowKeyword
                }
        , gramUtility =
            (gramUtility mysqlFamilyGrammar)
                { utilPrepareStyle = PrepareFromStringOrUserVar
                }
        , gramBuiltins =
            (gramBuiltins mysqlFamilyGrammar)
                { builtinJsonValueReturning = Native
                , builtinJsonValueReturningTypes = Just mysqlJsonValueReturningTypes
                , builtinJsonValueRequireTwoArgs = True
                , builtinJsonValueDisallowEmptyOrBoolBehaviors = True
                , builtinJsonArrayAggNoOrderBy = True
                , builtinJsonArrayAggCommaRange = Just (1, Just 1)
                , builtinJsonArrayAggAll = Native
                , builtinJsonTableExistsBehaviors = JsonTableExistsMySQLDefaultNullError
                , builtinCallAllFuncs = Just (Set.insert "JSON_ARRAYAGG" mysqlFamilyAllFuncs)
                , builtinNullTreatment = NullTreatmentSuffixRespectOnly
                }
        }
    where
        mysqlJsonValueReturningTypes =
            Set.fromList
                [ "CHAR"
                , "DECIMAL"
                , "FLOAT"
                , "DOUBLE"
                , "SIGNED"
                , "UNSIGNED"
                , "DATE"
                , "TIME"
                , "DATETIME"
                , "YEAR"
                , "JSON"
                ]

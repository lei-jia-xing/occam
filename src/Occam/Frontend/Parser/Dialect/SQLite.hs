{- | Declarative grammar profile for SQLite 3.53.

Upstream doc: https://www.sqlite.org/lang.html
Upstream source tag: version-3.53.3 (src/parse.y#L181,#L609,#L1114,#L1705,#L1869, src/tokenize.c#L289,#L321,#L499,#L509,#L552)
-}
module Occam.Frontend.Parser.Dialect.SQLite (
    sqliteGrammar,
    sqliteReservedNameWords,
) where

import Data.ByteString (ByteString)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Occam.Parser.Grammar

-- | Declarative grammar profile for SQLite 3.53.3 (@version-3.53.3@).
sqliteGrammar :: GrammarProfile
sqliteGrammar =
    defaultBaseGrammar
        { gramTable =
            (gramTable defaultBaseGrammar)
                { tblVirtualTable = Native
                , tblCtasColumnList = Unsupported
                , tblColumnDefaultPolicy = DefaultExprSqliteLiteralOrParen
                , tblColumnSortedPrimaryKey = Native
                , tblColumnOnConflict = Native
                , tblForeignKeyAllowSchemaQual = Unsupported
                , tblForeignKeyDeferrable = Native
                , tblForeignKeyTiming = Native
                , tblOptions =
                    (tblOptions (gramTable defaultBaseGrammar))
                        { tblOptSqliteStrict = Native
                        , tblOptSqliteRowid = Native
                        }
                }
        , gramIndex =
            (gramIndex defaultBaseGrammar)
                { idxWherePredicate = Native
                , idxIfNotExists = Native
                , idxOwnerAllowSchemaQual = Unsupported
                , idxKeyNullsOrder = Unsupported
                , idxKeyCollation = IndexCollationSQLite
                }
        , gramObjects =
            (gramObjects defaultBaseGrammar)
                { objSpecs =
                    Map.fromList
                        [ (ObjTable, CreateObjectSpec Native Unsupported Native Unsupported)
                        , (ObjIndex, CreateObjectSpec Native Unsupported Unsupported Unsupported)
                        , (ObjView, CreateObjectSpec Native Unsupported Native Unsupported)
                        , (ObjTrigger, CreateObjectSpec Native Unsupported Native Unsupported)
                        ]
                , objTriggerInsteadOf = Native
                , objTriggerWhen = Native
                , objTriggerBody = TriggerBodySqliteBeginEnd
                }
        , gramAlter =
            (gramAlter defaultBaseGrammar)
                { alterTableSqliteSyntax = True
                }
        , gramDrop =
            (gramDrop defaultBaseGrammar)
                { dropSpecs =
                    Map.fromList
                        [ (ObjTable, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjIndex, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjView, DropObjectSpec Native Unsupported OnTableForbidden)
                        , (ObjTrigger, DropObjectSpec Native Unsupported OnTableForbidden)
                        ]
                , dropBehavior = Unsupported
                , dropMultiTarget = Unsupported
                }
        , gramQuery =
            (gramQuery defaultBaseGrammar)
                { qryLimitComma = Native
                , qryTailStyle = TailSQLite
                , qrySetOperationStyle = SetOperationsSQLite
                , qryIndexedBy = Native
                , qryJoinLeftRight = Native
                , qryJoinLeftAssociative = True
                , qryJoinNaturalCross = Native
                , qryJoinCrossAllowsConstraint = Native
                , qryCteMaterialized = Native
                , qryCteNotMaterialized = Native
                }
        , gramDml =
            (gramDml defaultBaseGrammar)
                { dmlReplace = Native
                , dmlLeadingWith = Set.insert WithReplace (dmlLeadingWith (gramDml defaultBaseGrammar))
                , dmlInsertModifierStyle = SQLiteInsertOr
                , dmlOnConflict = Native
                , dmlMultipleOnConflict = Native
                , dmlTupleAssignment = Native
                , dmlReturning = Native
                , dmlUpdateReturning = Native
                , dmlUpdateOrConflict = Native
                , dmlUpdateFrom = Native
                , dmlUpdateOrderLimit = Native
                , dmlDeleteOrderLimit = Native
                , dmlInsertDefaultValues = Native
                }
        , gramExpr =
            (gramExpr defaultBaseGrammar)
                { exprEmptyInList = Native
                , exprInRhsStyle = InSqliteTable
                , exprSqlitePredicates = Native
                , exprCaret = Unsupported
                , exprPatternKeywords =
                    Set.fromList ["GLOB", "NOT GLOB", "REGEXP", "NOT REGEXP", "MATCH", "NOT MATCH"]
                , exprAggregateFilter = Native
                , exprNullsOrder = Native
                , exprWindowFrameGroups = Native
                , exprWindowFrameExclude = Native
                , exprBitwiseGenericPrec = True
                , exprSignedIntTypeSuffix = True
                }
        , gramUtility =
            (gramUtility defaultBaseGrammar)
                { utilAnalyze = ParseOnly
                , utilVacuum = VacuumSqlite
                , utilAttachDetach = AttachDetachSqlite
                , utilReindex = ReindexSqlite
                }
        , gramSession =
            (gramSession defaultBaseGrammar)
                { sessPragma = Native
                , sessPragmaAllowSqliteBareWords = True
                , sessPragmaAllowBind = False
                }
        , gramTx =
            (gramTx defaultBaseGrammar)
                { txBeginStyle = TxBeginSqliteLocks
                , txModes = TxModeNone
                , txSavepoint = Native
                , txStart = Unsupported
                , txEnd = Native
                , txCompletionStyle = TxCompletionPlain
                , txCommitRollbackWork = Unsupported
                , txCommitRollbackTransaction = Native
                }
        , gramBuiltins =
            (gramBuiltins defaultBaseGrammar)
                { builtinJsonArrayAggDistinct = Native
                , builtinJsonArrayAggAll = Native
                , builtinNiladicFuncs =
                    Set.fromList
                        [ "CURRENT_TIMESTAMP"
                        , "CURRENT_DATE"
                        , "CURRENT_TIME"
                        ]
                }
        }

{- | The unquoted keyword spellings that cannot be SQLite `nm` names.
SQLite 3.54.1's parse.y uses ID, INDEXED, JOIN_KW, STRING, and the
declared ID fallback tokens here. The set below is the complement in
mkkeywordhash.c, not the list of words forbidden as bare aliases.
-}
sqliteReservedNameWords :: Set.Set ByteString
sqliteReservedNameWords =
    Set.fromList
        [ "ADD"
        , "ALL"
        , "ALTER"
        , "AND"
        , "AS"
        , "AUTOINCREMENT"
        , "BETWEEN"
        , "CASE"
        , "CHECK"
        , "COLLATE"
        , "COMMIT"
        , "CONSTRAINT"
        , "CREATE"
        , "DEFAULT"
        , "DEFERRABLE"
        , "DELETE"
        , "DISTINCT"
        , "DROP"
        , "ELSE"
        , "ESCAPE"
        , "EXCEPT"
        , "EXISTS"
        , "FOREIGN"
        , "FROM"
        , "GROUP"
        , "HAVING"
        , "IN"
        , "INDEX"
        , "INSERT"
        , "INTERSECT"
        , "INTO"
        , "IS"
        , "ISNULL"
        , "JOIN"
        , "LIMIT"
        , "NOT"
        , "NOTHING"
        , "NOTNULL"
        , "NULL"
        , "ON"
        , "OR"
        , "ORDER"
        , "PRIMARY"
        , "REFERENCES"
        , "RETURNING"
        , "SELECT"
        , "SET"
        , "TABLE"
        , "THEN"
        , "TO"
        , "TRANSACTION"
        , "UNION"
        , "UNIQUE"
        , "UPDATE"
        , "USING"
        , "VALUES"
        , "WHEN"
        , "WHERE"
        ]

module FrontendEditsChecks (tests) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.List (find, findIndex, findIndices)
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import JoinContractFixtures qualified as Join
import Occam.Core (Span (spanEndByte, spanStartByte), Statement (stmtSpan))
import Occam.Facts (
    ParserEdit (..),
    ParserEditCategory (..),
    StatementFacts (..),
    StatementUnit (..),
 )
import Occam.Frontend.Pipeline (parseFrontend)
import Occam.Frontend.Span (isUtf8Boundary)
import Occam.Parser (
    ParseOptions (..),
    ParsedSQL (..),
    SQLDialect (..),
    defaultParseOptions,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

-- | Syntax-edit unit tests and frontend contract checks for @Occam.Frontend.Edits@.
tests :: TestTree
tests =
    testGroup
        "Pure-Haskell syntax edits (Occam.Frontend.Edits)"
        [ testCase "maps same-line Unicode and CRLF to exact byte boundaries" testUnicodeAndCrlf
        , testCase "VALUES rows and data types keep exact AST boundaries" testValuesAndTypes
        , testCase "chunked list edits delete contiguous VALUES rows before singles" testChunkedValuesRows
        , testCase "chunked list edits carry comments and preserve Unicode and CRLF" testChunkedCommentsCrlf
        , testCase "clause edits use full clause boundaries" testClauseBoundaries
        , testCase "clause and scalar subquery edits cover parentheses" testParenthesesAndSubquery
        , testCase "query lifting copies the inner source and preserves surrounding syntax"
            $ forM_
                [ ("WITH c AS (SELECT 1 AS a) SELECT * FROM c;", "promote-cte-body", "SELECT 1 AS a;")
                , ("SELECT * FROM (SELECT 1 AS a) AS t;", "unwrap-derived-query", "SELECT 1 AS a;")
                , ("SELECT 10 * (SELECT 1 + 2);", "simplify-scalar-subquery", "SELECT 10 * (1 + 2);")
                ]
            $ \(sql, label, expected) -> do
                (_, edits) <- firstUnitEdits SQLite False sql
                edit <- requireEdit label edits
                candidate <- applyEdit sql edit
                assertEqual "only the wrapper is removed" expected candidate
                assertBool "strict shrink" (BS.length candidate < BS.length sql)
                assertReparses SQLite sql label candidate
        , testCase
            "expression edits cover partial AST spans without malformed candidates"
            testExpressionCandidates
        , testCase "IN-subquery expression edits keep closing parentheses" testInSubqueryParentheses
        , testCase
            "PostgreSQL projection deletion keeps cast and dollar-quote boundaries"
            testPgCastDollarProjection
        , testCase "PostgreSQL INTERVAL prefix stays whole in projection edits" $ do
            forM_ ["'1.234'", "$$1.234$$", "U&'1!002E234' UESCAPE '!'"] \literal -> do
                let body = "INTERVAL (2) " <> literal
                    sql = "SELECT " <> body <> ", 23;"
                (_, edits) <- firstUnitEdits PostgreSQL False sql
                let projections = filter ((== "remove-select_expression") . parserEditLabel) edits
                assertEqual "both items can be removed at their full boundary" 2 (length projections)
                let start = BS.length ("SELECT " :: ByteString)
                assertBool
                    "no edit inside the required precision/string production"
                    (all (\edit -> parserEditStart edit <= start || parserEditStart edit >= start + BS.length body) edits)
                forM_ edits $ \edit -> applyEdit sql edit >>= assertReparses PostgreSQL sql (parserEditLabel edit)
        , testCase "SQLite LEFT RIGHT JOIN chain deletes either complete operator span" $ do
            let sql = "SELECT a.p FROM a LEFT /* both directions */ RIGHT JOIN b LEFT JOIN c ON a.k=c.k;"
            (_, edits) <- firstUnitEdits SQLite False sql
            let joins = filter ((== "remove-join") . parserEditLabel) edits
            assertEqual "two distinct removable joins" 2 (length joins)
            candidates <- traverse (applyEdit sql) joins
            assertEqual
                "never leave half the modifier or absorb the next JOIN"
                ( Set.fromList
                    [ "SELECT a.p FROM a LEFT JOIN c ON a.k=c.k;"
                    , "SELECT a.p FROM a LEFT /* both directions */ RIGHT JOIN b;"
                    ]
                )
                (Set.fromList candidates)
            forM_ candidates (assertReparses SQLite sql "remove-join")
        , testCase "final statement edits stop before following comments" testFinalStatementCommentBoundary
        , testCase "window function candidates do not cut off OVER" testWindowFunctionOverBoundary
        , testCase
            "DDL constraint and expression edits cover constraints and operators"
            testConstraintAndExprCategories
        , testCase
            "UPDATE and DELETE emit assignment, clause, join, and returning edits"
            testUpdateAndDeleteEdits
        , testCase "ClickHouse lightweight DML keeps WHERE, partition, and settings intact as clauses"
            $ forM_
                [ "UPDATE t SET a=a+10, b=20 IN PARTITION tuple(1,(SELECT max(k) FROM p)) WHERE id>5 SETTINGS max_threads=1;"
                , "DELETE FROM t IN PARTITION ID '202611' WHERE id>5 SETTINGS lightweight_deletes_sync=2;"
                ]
            $ \sql -> do
                (_, edits) <- firstUnitEdits ClickHouse False sql
                assertBool "no removal of a required predicate" (all ((/= "remove-where") . parserEditLabel) edits)
                let beforeWhere = fst (BSC.breakSubstring "WHERE" sql)
                    (_, partition) = BSC.breakSubstring "IN PARTITION" beforeWhere
                    settingsStart = BS.length (fst (BSC.breakSubstring "SETTINGS" sql))
                    partitionStart = BS.length beforeWhere - BS.length partition
                    disjoint edit =
                        parserEditEnd edit <= partitionStart
                            || (parserEditStart edit >= BS.length beforeWhere && parserEditEnd edit <= settingsStart)
                assertBool "partition and settings are not editable fragments" (all disjoint edits)
                assertBool "safe expression candidates still exist" (not (null edits))
                forM_ edits $ \edit -> applyEdit sql edit >>= assertReparses ClickHouse sql (parserEditLabel edit)
        , testCase "PostgreSQL assignment targets retain bracket and tuple edit boundaries" $ do
            let sql = "UPDATE t SET a[(SELECT 1)]=7, (p.x,b[2:])=ROW(2,ARRAY[8]);"
            (_, edits) <- firstUnitEdits PostgreSQL False sql
            let candidates = filter ((== "remove-update_assignment") . parserEditLabel) edits
            assertEqual
                "whole assignments, not individual bounds or row targets"
                [ "UPDATE t SET (p.x,b[2:])=ROW(2,ARRAY[8]);"
                , "UPDATE t SET a[(SELECT 1)]=7;"
                ]
                =<< traverse (applyEdit sql) candidates
            liftScalar <- requireEdit "simplify-scalar-subquery" edits
            assertEqual
                "bound query edit retains the subscript"
                "UPDATE t SET a[1]=7, (p.x,b[2:])=ROW(2,ARRAY[8]);"
                =<< applyEdit sql liftScalar
            forM_ edits $ \edit -> applyEdit sql edit >>= assertReparses PostgreSQL sql (parserEditLabel edit)
        , testCase "PostgreSQL assignment targets preserve compact token boundaries"
            $ forM_
                [ ("UPDATE t SET(a[1],b)=ROW(1,2),x=3;", "UPDATE t SET x=3;")
                , ("UPDATE t SET x=b,a[1]='4'WHERE x=2;", "UPDATE t SET x=b WHERE x=2;")
                ]
            $ \(sql, expected) -> do
                (_, edits) <- firstUnitEdits PostgreSQL False sql
                let candidates = filter ((== "remove-update_assignment") . parserEditLabel) edits
                rewritten <- traverse (applyEdit sql) candidates
                assertBool "the separated candidate is offered" (expected `elem` rewritten)
                forM_ rewritten (assertReparses PostgreSQL sql "remove-update_assignment")
        , testCase "MariaDB DELETE removes a count-only LIMIT without consuming RETURNING" $ do
            let sql = "DELETE FROM t ORDER BY id LIMIT ? RETURNING id;"
            (_, edits) <- firstUnitEdits MariaDB False sql
            edit <- requireEdit "remove-limit" edits
            candidate <- applyEdit sql edit
            assertEqual "only the count clause is removed" "DELETE FROM t ORDER BY id RETURNING id;" candidate
            assertReparses MariaDB sql "remove-limit" candidate
        , testCase "set operations emit left and right simplification edits" testSetOperationEdits
        , testCase "SQLite set simplification preserves a legal terminal operand" $ do
            let sql = "SELECT 1 UNION VALUES(2) UNION SELECT 3 ORDER BY 1 LIMIT 1;"
            (_, edits) <- firstUnitEdits SQLite False sql
            let setEdits =
                    filter
                        ((`elem` ["simplify-set_operation_left", "simplify-set_operation_right"]) . parserEditLabel)
                        edits
            candidates <- traverse (applyEdit sql) setEdits
            assertBool "still simplify to the final SELECT" ("SELECT 3 ORDER BY 1 LIMIT 1;" `elem` candidates)
            assertBool
                "still simplify within the left branch"
                ("VALUES(2) UNION SELECT 3 ORDER BY 1 LIMIT 1;" `elem` candidates)
            forM_ candidates (assertReparses SQLite sql "simplify-set_operation")
        , testCase "DISTINCT, GROUP BY, and ORDER BY emit expected edits" testDistinctGroupOrderEdits
        , testCase "MySQL DISTINCTROW edit preserves the join modifier, comments, and projection" $ do
            let sql = "SELECT STRAIGHT_JOIN DISTINCTROW/*keep*/ a, b FROM t;"
            (_, edits) <- firstUnitEdits MySQL False sql
            edit <- requireEdit "remove-distinct" edits
            candidate <- applyEdit sql edit
            assertEqual
                "only DISTINCTROW is removed"
                "SELECT STRAIGHT_JOIN /*keep*/ a, b FROM t;"
                candidate
            assertReparses MySQL sql "remove-distinct" candidate
            let projections = filter ((== "remove-select_expression") . parserEditLabel) edits
            assertEqual "both projection edits" 2 (length projections)
            forM_ projections \dropItem -> do
                projectionCandidate <- applyEdit sql dropItem
                assertBool
                    "options survive a projection edit"
                    ("STRAIGHT_JOIN DISTINCTROW" `BS.isInfixOf` projectionCandidate)
                assertReparses MySQL sql "remove-select_expression" projectionCandidate
            let repeated = "SELECT DISTINCTROW STRAIGHT_JOIN DISTINCT a FROM t;"
            (_, repeatedEdits) <- firstUnitEdits MySQL False repeated
            assertBool
                "do not remove just one spelling of the same policy"
                (not (any ((== "remove-distinct") . parserEditLabel) repeatedEdits))
        , testCase "MySQL derived-table unwrap does not erase STRAIGHT_JOIN" $ do
            let sql = "SELECT STRAIGHT_JOIN * FROM (SELECT 1 AS a) q;"
            (_, edits) <- firstUnitEdits MySQL False sql
            assertBool
                "query with a modifier is not a bare wrapper"
                (not (any ((== "unwrap-derived-query") . parserEditLabel) edits))
            (_, plain) <- firstUnitEdits MySQL False "SELECT * FROM (SELECT 1 AS a) q;"
            _ <- requireEdit "unwrap-derived-query" plain
            pure ()
        , testCase "MariaDB FOR SYSTEM_TIME edit keeps the temporal factor boundary" $ do
            let query =
                    "SELECT q.v FROM a LEFT JOIN h FOR SYSTEM_TIME AS OF (SELECT '2025-01-01') q ON a.i=q.i;"
            (_, edits) <- firstUnitEdits MariaDB False query
            assertBool
                "do not cut a temporal factor before its suffix/alias"
                (not (any ((== "remove-join") . parserEditLabel) edits))
            inner <- requireEdit "simplify-scalar-subquery" edits
            candidate <- applyEdit query inner
            assertEqual
                "historical expression edits do not detach the temporal clause"
                "SELECT q.v FROM a LEFT JOIN h FOR SYSTEM_TIME AS OF '2025-01-01' q ON a.i=q.i;"
                candidate
            assertReparses MariaDB query "simplify-scalar-subquery" candidate
        , testCase "MariaDB DELETE HISTORY edits never remove the cutoff clause" $ do
            let sql = "DELETE HISTORY FROM h BEFORE SYSTEM_TIME (SELECT '2025-01-01');"
            (_, historyEdits) <- firstUnitEdits MariaDB False sql
            scalar <- requireEdit "simplify-scalar-subquery" historyEdits
            assertEqual
                "the inner expression can still be reduced"
                "DELETE HISTORY FROM h BEFORE SYSTEM_TIME '2025-01-01';"
                =<< applyEdit sql scalar
            forM_ historyEdits $ \edit -> do
                candidate <- applyEdit sql edit
                assertBool
                    "the required cutoff phrase survives expression edits"
                    ("BEFORE SYSTEM_TIME" `BSC.isInfixOf` candidate)
                assertReparses MariaDB sql (parserEditLabel edit) candidate
        , testCase "MariaDB CYCLE RESTRICT keeps the recursive body and removes a whole CTE" $ do
            let cte = "r(n,k) AS (SELECT 1,0 UNION ALL SELECT n+1,2-n FROM r WHERE n<4)"
                suffix = "CYCLE k RESTRICT"
                sql = "WITH RECURSIVE " <> cte <> " " <> suffix <> ", s AS (SELECT 1) SELECT * FROM s;"
                plain = "WITH RECURSIVE " <> cte <> ", s AS (SELECT 1) SELECT * FROM s;"
                bodyLabels = ["remove-select_expression", "simplify-set_operation_left", "simplify-set_operation_right"]
                insideBody = filter ((flip elem bodyLabels) . parserEditLabel)
            (_, edits) <- firstUnitEdits MariaDB False sql
            assertEqual "no independent projection or set arm deletion in the keyed body" [] (insideBody edits)
            (_, comparison) <- firstUnitEdits MariaDB False plain
            assertBool "ordinary recursive CTE body edits are unaffected" (not (null (insideBody comparison)))
            let removals = filter ((== "remove-cte") . parserEditLabel) edits
            candidates <- traverse (applyEdit sql) removals
            assertBool
                "remove the whole keyed CTE without dangling RESTRICT"
                (elem "WITH RECURSIVE s AS (SELECT 1) SELECT * FROM s;" candidates)
            forM_ candidates (assertReparses MariaDB sql "remove-cte")
        , testCase "PostgreSQL ROWS FROM keeps the group and both calls when editing arguments" $ do
            let group = "ROWS FROM (generate_series(1,1),generate_series(1,(SELECT 4)))"
                sql = "SELECT r.a FROM t CROSS JOIN LATERAL " <> group <> " WITH ORDINALITY AS r(a,b,n);"
            (_, edits) <- firstUnitEdits PostgreSQL False sql
            assertBool
                "the positional group is not a removable join"
                (not (any ((== "remove-join") . parserEditLabel) edits))
            let inside = filter ((== "simplify-scalar-subquery") . parserEditLabel) edits
            -- Other valid nested edits may be emitted, but none may change
            -- the number of children or split the group's output alias list.
            assertBool "normal expression/subquery editing remains reachable" (not (null inside))
            forM_ inside $ \edit -> do
                candidate <- applyEdit sql edit
                assertBool "keep both calls" ("generate_series(1,1),generate_series" `BS.isInfixOf` candidate)
                assertBool
                    "keep one ordinality/alias suffix"
                    ("WITH ORDINALITY AS r(a,b,n)" `BS.isInfixOf` candidate)
                assertReparses PostgreSQL sql "simplify-scalar-subquery" candidate
        , testCase "MySQL-family table modifiers cannot leave a partial relation edit" $
            forM_ [MySQL, MariaDB] $ \dialect ->
                do
                    let sql = "SELECT a.i,q.i FROM a LEFT JOIN p PARTITION(p0) AS q USE INDEX(ix) ON a.i=q.i;"
                    (_, edited) <- firstUnitEdits dialect False sql
                    let removals = filter ((`elem` ["remove-from", "remove-from-relation", "remove-join"]) . parserEditLabel)
                    assertEqual "decorated input has no partial factor removal" [] (removals edited)
                    let ordinary = "SELECT a.i FROM a LEFT JOIN p AS q ON a.i=q.i;"
                    (_, plain) <- firstUnitEdits dialect False ordinary
                    candidate <- applyEdit ordinary =<< requireEdit "remove-join" plain
                    assertReparses dialect ordinary "remove-join" candidate
        , testCase "MySQL remove-join ends after the STRAIGHT_JOIN constraint" $
            forM_ ["ON t.i=q.i", "USING (i)"] \condition -> do
                let sql = "SELECT t.i FROM t STRAIGHT_JOIN (SELECT i FROM u) q " <> condition <> " WHERE t.i > 1;"
                (_, edits) <- firstUnitEdits MySQL False sql
                e <- requireEdit "remove-join" edits
                candidate <- applyEdit sql e
                assertEqual
                    "drop only the joined relation and condition"
                    "SELECT t.i FROM t WHERE t.i > 1;"
                    candidate
                assertReparses MySQL sql "remove-join" candidate
        , testCase "DuckDB cannot replace a sampled scalar SELECT with its constant" $ do
            let sql = "SELECT (SELECT 1 USING SAMPLE 0 ROWS);"
            (_, edits) <- firstUnitEdits DuckDB False sql
            assertBool
                "sample can make the scalar subquery yield NULL"
                (not (any ((== "simplify-scalar-subquery") . parserEditLabel) edits))
            (_, plain) <- firstUnitEdits DuckDB False "SELECT (SELECT 1);"
            _ <- requireEdit "simplify-scalar-subquery" plain
            pure ()
        , testCase "DuckDB filtering joins are not dropped and the next edit starts after USING" $ do
            let sql = "SELECT * FROM a SEMI JOIN b USING (id) LEFT JOIN c ON a.id=c.id WHERE a.id>0;"
            (_, edits) <- firstUnitEdits DuckDB False sql
            let joins = filter ((== "remove-join") . parserEditLabel) edits
            assertEqual
                "only the following LEFT JOIN has a removal"
                ["LEFT JOIN c ON a.id=c.id"]
                (map (BSC.dropWhile (== ' ') . sliceEdit sql) joins)
            forM_ joins $ \edit -> applyEdit sql edit >>= assertReparses DuckDB sql "remove-join"
        , testCase "ClickHouse strict matching cannot be removed as an ordinary join" $
            forM_ ["LEFT SEMI", "RIGHT ANTI", "ANY LEFT"] $ \op -> do
                let sql = "SELECT a.p FROM a CROSS JOIN b " <> op <> " JOIN c USING(id);"
                (_, edits) <- firstUnitEdits ClickHouse False sql
                let removals = filter ((== "remove-join") . parserEditLabel) edits
                assertEqual
                    "only the independent CROSS is removable"
                    [" CROSS JOIN b"]
                    (map (sliceEdit sql) removals)
                forM_ removals $ \edit -> applyEdit sql edit >>= assertReparses ClickHouse sql "remove-join"
        , testCase "ClickHouse typed query parameters are atomic and keep local binding clauses" $ do
            let parameter = "{x:FixedString(3)}"
                sql = "SELECT " <> parameter <> " AS p, 7 AS n SETTINGS param_x='abc';"
            (_, edits) <- firstUnitEdits ClickHouse False sql
            assertBool
                "local bindings cannot be removed wholesale"
                (all ((/= "remove-settings") . parserEditLabel) edits)
            let byteStart = BS.length ("SELECT " :: ByteString)
                byteEnd = byteStart + BS.length parameter
                inside i = i > byteStart && i < byteEnd
            assertBool
                "no edits split the parameter/type spelling"
                (all (\e -> not (inside (parserEditStart e) || inside (parserEditEnd e))) edits)
            let projections = filter ((== "remove-select_expression") . parserEditLabel) edits
            assertEqual "both whole-projection edits remain available" 2 (length projections)
            forM_ projections $ \e ->
                applyEdit sql e >>= assertReparses ClickHouse sql "whole projection including parameter"
            (_, tuning) <- firstUnitEdits ClickHouse False "SELECT {x:UInt8} SETTINGS max_threads=1;"
            _ <- requireEdit "remove-settings" tuning
            let cte = "WITH c AS (SELECT {x:UInt8} AS n) SELECT n FROM c"
            (_, bindingCte) <- firstUnitEdits ClickHouse False (cte <> " SETTINGS param_x='7';")
            assertBool
                "promoting the CTE would drop an outer binding"
                (all ((/= "promote-cte-body") . parserEditLabel) bindingCte)
            (_, externalCte) <- firstUnitEdits ClickHouse False (cte <> ";")
            _ <- requireEdit "promote-cte-body" externalCte
            pure ()
        , testCase "ClickHouse typed query parameters keep parentheses needed before compact numeric access" $ do
            (_, edits) <- firstUnitEdits ClickHouse False "SELECT ({x:Tuple(UInt8)}).1;"
            let label = "simplify-parenthesized_expression"
            assertBool
                "must not rewrite the native .1 token boundary"
                (all ((/= label) . parserEditLabel) edits)
            (_, spaced) <- firstUnitEdits ClickHouse False "SELECT ({x:Tuple(UInt8)}). 1;"
            _ <- requireEdit label spaced
            pure ()
        , testCase "ClickHouse OFFSET FETCH deletes complete clauses without taking their neighbors" $ do
            let base = "SELECT number FROM numbers(5) ORDER BY number"
                skip = " OFFSET (2)/*skip*/ROWS"
                cap = " FETCH NEXT (1)/*cap*/ROW WITH TIES"
                settings = " SETTINGS max_threads=1;"
                sql = base <> skip <> cap <> settings
            (_, edits) <- firstUnitEdits ClickHouse False sql
            forM_ [("remove-offset", base <> cap <> settings), ("remove-fetch", base <> skip <> settings)] \(label, expected) -> do
                candidate <- requireEdit label edits >>= applyEdit sql
                assertEqual "complete clause only" expected candidate
                assertReparses ClickHouse sql label candidate
            assertBool
                "pagination uses its ordering"
                (all (\e -> parserEditLabel e `notElem` ["remove-order_by", "remove-order_by_expression"]) edits)
        , testCase "ClickHouse OFFSET FETCH does not promote away a row cap or erase scalar emptiness" $ do
            (_, capped) <-
                firstUnitEdits ClickHouse False "WITH t AS (SELECT 1) SELECT * FROM t FETCH FIRST 0 ROWS ONLY;"
            assertBool
                "CTE promotion would bypass FETCH"
                (all ((/= "promote-cte-body") . parserEditLabel) capped)
            forM_ ["OFFSET 1 ROWS", "FETCH FIRST 0 ROWS ONLY"] \tailSql -> do
                (_, scalar) <- firstUnitEdits ClickHouse False ("SELECT (SELECT 42 " <> tailSql <> ");")
                assertBool "scalar can be empty" (all ((/= "simplify-scalar-subquery") . parserEditLabel) scalar)
        , testCase "ClickHouse ORDER BY COLLATE list edits retain complete surviving sort terms" $ do
            let prefix = "SELECT id FROM t "
                first = "s DESC NULLS FIRST COLLATE 'de'"
                second = "label ASC COLLATE $$sv$$"
                lastKey = "id ASC"
                suffix = " LIMIT 2 SETTINGS max_threads=1;"
                withOrder keys = prefix <> "ORDER BY " <> BSC.intercalate ", " keys <> suffix
                sql = withOrder [first, second, lastKey]
            (_, edits) <- firstUnitEdits ClickHouse False sql
            removeOrder <- requireEdit "remove-order_by" edits >>= applyEdit sql
            assertEqual "no locale or sort suffix is left behind" ("SELECT id FROM t" <> suffix) removeOrder
            candidates <-
                traverse (applyEdit sql) (filter ((== "remove-order_by_expression") . parserEditLabel) edits)
            assertEqual
                "remove one complete term, including its own locale and direction"
                (map withOrder [[second, lastKey], [first, lastKey], [first, second]])
                candidates
            forM_ (removeOrder : candidates) (assertReparses ClickHouse sql "complete collated sort term")
        , testCase "ClickHouse ORDER BY COLLATE compact deletion never joins adjacent words" $ do
            let sql = "SELECT id FROM t ORDER BY a DESC,s COLLATE 'de'LIMIT 1;"
            (_, edits) <- firstUnitEdits ClickHouse False sql
            removed <- requireEdit "remove-order_by" edits >>= applyEdit sql
            members <-
                traverse (applyEdit sql) (filter ((== "remove-order_by_expression") . parserEditLabel) edits)
            assertEqual
                "a separating space remains after removing the clause"
                "SELECT id FROM t LIMIT 1;"
                removed
            assertEqual
                "deleting the last term separates DESC from LIMIT"
                ["SELECT id FROM t ORDER BY s COLLATE 'de'LIMIT 1;", "SELECT id FROM t ORDER BY a DESC LIMIT 1;"]
                members
            forM_ (removed : members) (assertReparses ClickHouse sql "compact collated sort term")
            forM_ ["1", "$$x$$", "X'61'", "B'01100001'"] $ \lastTerm -> do
                let compactHead = "SELECT s FROM t ORDER BY(s) COLLATE 'en'," <> lastTerm <> " LIMIT 1;"
                (_, headEdits) <- firstUnitEdits ClickHouse False compactHead
                headMembers <-
                    traverse
                        (applyEdit compactHead)
                        (filter ((== "remove-order_by_expression") . parserEditLabel) headEdits)
                assertEqual
                    "deleting the first term separates BY from the remaining sort key"
                    [ "SELECT s FROM t ORDER BY " <> lastTerm <> " LIMIT 1;"
                    , "SELECT s FROM t ORDER BY(s) COLLATE 'en' LIMIT 1;"
                    ]
                    headMembers
                forM_ headMembers (assertReparses ClickHouse compactHead "compact collated first term")
        , testCase "ClickHouse ORDER BY COLLATE does not promote a later bare ALL column" $ do
            let labels sql = snd <$> firstUnitEdits ClickHouse False sql
            forM_
                [ "SELECT id FROM t ORDER BY id, ALL COLLATE 'de';"
                , "SELECT id FROM t ORDER BY id COLLATE 'de', ALL;"
                , "SELECT id FROM t ORDER BY id, ALL;"
                , "SELECT id FROM t ORDER BY ALL DESCENDING, id;"
                ]
                $ \sql -> do
                    edits <- labels sql
                    assertBool
                        "a bare ALL must not become the leading term"
                        (all ((/= "remove-order_by_expression") . parserEditLabel) edits)
                    removed <- requireEdit "remove-order_by" edits >>= applyEdit sql
                    assertReparses ClickHouse sql "whole ORDER clause" removed
            forM_ ["\"ALL\"", "(ALL)"] $ \name -> do
                let sql = "SELECT id FROM t ORDER BY id, " <> name <> " COLLATE 'de';"
                edits <- labels sql
                candidates <-
                    traverse (applyEdit sql) (filter ((== "remove-order_by_expression") . parserEditLabel) edits)
                assertEqual "quoted/parenthesized ALL can become the first explicit term" 2 (length candidates)
                forM_ candidates (assertReparses ClickHouse sql "non-bare ALL")
        , testCase "ClickHouse ORDER BY COLLATE does not bypass TIES, FILL, or positional input guards"
            $ forM_
                [ "SELECT id FROM t ORDER BY label COLLATE 'de', id LIMIT 1 WITH TIES;"
                , "SELECT s, n FROM t ORDER BY s COLLATE 'de', n WITH FILL FROM 0 TO 3 STEP 1;"
                , "SELECT l.id,r.z FROM (SELECT id FROM t ORDER BY label COLLATE 'de') l PASTE JOIN r;"
                ]
            $ \sql -> do
                (_, edits) <- firstUnitEdits ClickHouse False sql
                assertBool "protected ordering stays intact" $
                    all
                        ( \edit ->
                            parserEditLabel edit /= "remove-order_by" && parserEditLabel edit /= "remove-order_by_expression"
                        )
                        edits
        , testCase "ClickHouse PASTE JOIN protects input order and lets the output ORDER edit stand alone" $ do
            let sql =
                    "WITH r AS (SELECT z FROM b ORDER BY rk, z LIMIT 2) "
                        <> "SELECT l.p,r.z FROM (SELECT p FROM a ORDER BY lk LIMIT 3) l "
                        <> "PASTE JOIN r ORDER BY l.p SETTINGS max_threads=1;"
            (_, edits) <- firstUnitEdits ClickHouse False sql
            let order = filter ((== "remove-order_by") . parserEditLabel) edits
            assertEqual
                "only the output order is editable"
                ["ORDER BY l.p"]
                (map (BSC.dropWhile (== ' ') . sliceEdit sql) order)
            assertBool
                "no input or input-ordering clause is removable"
                ( not
                    ( any
                        ( ( `elem`
                                ["remove-join", "remove-order_by_expression", "remove-limit", "remove-with", "remove-settings"]
                          )
                            . parserEditLabel
                        )
                        edits
                    )
                )
            forM_ order $ \edit -> applyEdit sql edit >>= assertReparses ClickHouse sql "remove-order_by"
        , testCase "ClickHouse PASTE JOIN protects the preceding comma and CROSS inputs" $ do
            let sql = "SELECT a.p FROM a, b CROSS JOIN c PASTE JOIN d;"
            (_, edits) <- firstUnitEdits ClickHouse False sql
            assertBool
                "the aligned FROM block cannot be shortened one input at a time"
                (not (any ((`elem` ["remove-join", "remove-from-relation"]) . parserEditLabel) edits))
        , testCase "a scalar PASTE JOIN protects its containing CTE and settings" $ do
            let sql =
                    "WITH l AS (SELECT p FROM a ORDER BY id DESC) "
                        <> "SELECT (SELECT l.p FROM l PASTE JOIN b LIMIT 1) SETTINGS max_threads=1;"
            (_, edits) <- firstUnitEdits ClickHouse False sql
            assertBool
                "scalar traversal protects WITH expansion, ORDER BY, and settings"
                ( not
                    ( any
                        ((`elem` ["remove-with", "remove-order_by", "remove-settings", "promote-cte-body"]) . parserEditLabel)
                        edits
                    )
                )
        , testCase "PostgreSQL JSONB existence operator edits keep complete operands" $ do
            let sql = "SELECT id FROM t WHERE doc->'outer'?key::text AND enabled ORDER BY id;"
            (_, edits) <- firstUnitEdits PostgreSQL False sql
            removed <- requireEdit "remove-where" edits >>= applyEdit sql
            assertEqual "WHERE edit stops before ORDER BY" "SELECT id FROM t ORDER BY id;" removed
            let exprEdits = filter ((== "simplify-binary_expression") . parserEditLabel) edits
            candidates <- traverse (applyEdit sql) exprEdits
            assertBool
                "AND can be reduced to the full existence predicate"
                ("SELECT id FROM t WHERE doc->'outer'?key::text ORDER BY id;" `elem` candidates)
            forM_ candidates (assertReparses PostgreSQL sql "simplify-binary_expression")
        , testCase "MySQL-family GROUP BY rollup edits remove complete expansions" $
            forM_
                [ (MySQL, "ROLLUP(a,b)", " ORDER BY c")
                , (MySQL, "a,b WITH ROLLUP", " ORDER BY c")
                , (MariaDB, "a DESC,b ASC WITH ROLLUP", "")
                ]
                \(dialect, group, ordering) -> do
                    let prefix = "SELECT COUNT(*) AS c FROM t"
                        tailSql = " HAVING c>1" <> ordering <> " LIMIT 3;"
                        sql = prefix <> " GROUP BY " <> group <> tailSql
                    (_, edits) <- firstUnitEdits dialect False sql
                    assertBool
                        "no partial removal"
                        (not (any ((== "remove-group_by_expression") . parserEditLabel) edits))
                    candidate <- requireEdit "remove-group_by" edits >>= applyEdit sql
                    assertEqual "entire rollup clause removed; tail untouched" (prefix <> tailSql) candidate
                    assertReparses dialect sql "remove-group_by" candidate
        , testCase "MariaDB directed GROUP BY key edits include each direction" $ do
            let sql = "SELECT COUNT(*) FROM t GROUP BY (a+1) DESC,b ASC LIMIT 2;"
            (_, edits) <- firstUnitEdits MariaDB False sql
            let itemEdits = filter ((== "remove-group_by_expression") . parserEditLabel) edits
            candidates <- traverse (applyEdit sql) itemEdits
            assertEqual
                "the surviving key keeps its direction"
                [ "SELECT COUNT(*) FROM t GROUP BY b ASC LIMIT 2;"
                , "SELECT COUNT(*) FROM t GROUP BY (a+1) DESC LIMIT 2;"
                ]
                candidates
            forM_ candidates (assertReparses MariaDB sql "remove-group_by_expression")
        , testCase "ClickHouse GROUP BY modifiers are removed only as a complete clause" $
            forM_
                [ "a,b WITH ROLLUP WITH TOTALS"
                , "a,b WITH TOTALS WITH CUBE"
                , "ALL WITH CUBE"
                , "ROLLUP(a,b) WITH TOTALS"
                , "a,b WITH TOTALS"
                ]
                \group -> do
                    let prefix = "SELECT count() AS n FROM t"
                        tailSql = " HAVING n > 1 ORDER BY n LIMIT 2 SETTINGS max_threads=1;"
                        sql = prefix <> " GROUP BY " <> group <> tailSql
                    (_, edits) <- firstUnitEdits ClickHouse False sql
                    assertBool
                        "do not remove individual grouping keys under a modifier"
                        (not (any ((== "remove-group_by_expression") . parserEditLabel) edits))
                    e <- requireEdit "remove-group_by" edits
                    candidate <- applyEdit sql e
                    assertEqual "remove all grouping modifiers, keep query tail" (prefix <> tailSql) candidate
                    assertReparses ClickHouse sql "remove-group_by" candidate
        , testCase "ClickHouse LIMIT WITH TIES keeps ordering and removes only the complete global LIMIT" $
            forM_
                [ ("LIMIT 2 OFFSET 1 WITH TIES", "")
                , ("LIMIT 1 BY k LIMIT 1,2 WITH TIES", " LIMIT 1 BY k")
                ]
                \(tailSql, retained) -> do
                    let prefix = "SELECT k,p FROM t ORDER BY k,p"
                        suffix = " SETTINGS max_threads=1;"
                        sql = prefix <> " " <> tailSql <> suffix
                    (_, edits) <- firstUnitEdits ClickHouse False sql
                    assertBool
                        "never remove peer-key ordering"
                        ( not
                            (any (\edit -> elem (parserEditLabel edit) ["remove-order_by", "remove-order_by_expression"]) edits)
                        )
                    removal <- requireEdit "remove-limit" edits
                    candidate <- applyEdit sql removal
                    assertEqual
                        "no dangling suffix or OFFSET, unrelated clauses survive"
                        (prefix <> retained <> suffix)
                        candidate
                    assertReparses ClickHouse sql "remove-limit" candidate
        , testCase "ClickHouse LIMIT 0 WITH TIES is not a bare scalar SELECT" $ do
            let sql = "SELECT (SELECT 1 ORDER BY 1 LIMIT 0 WITH TIES);"
            (_, edits) <- firstUnitEdits ClickHouse False sql
            assertBool
                "the subquery may return no row"
                (not (any ((== "simplify-scalar-subquery") . parserEditLabel) edits))
        , testCase "ClickHouse ORDER BY WITH FILL is not treated as removable sorting" $ do
            let sql = "SELECT n,p FROM t ORDER BY n WITH FILL FROM 0 TO 4, p LIMIT 3;"
            (_, edits) <- firstUnitEdits ClickHouse False sql
            assertBool
                "never remove FILL as a sort clause or list item"
                ( not
                    (any (\edit -> elem (parserEditLabel edit) ["remove-order_by", "remove-order_by_expression"]) edits)
                )
            limit <- requireEdit "remove-limit" edits
            candidate <- applyEdit sql limit
            assertEqual
                "LIMIT remains an independent edit"
                "SELECT n,p FROM t ORDER BY n WITH FILL FROM 0 TO 4, p;"
                candidate
            assertReparses ClickHouse sql "remove-limit" candidate
        , testCase "ClickHouse row synthesis blocks shortcuts that erase the query wrapper" $ do
            forM_
                [ ("WITH f AS (SELECT 1 AS n) SELECT n FROM f ORDER BY n WITH FILL FROM 0 TO 3;", "promote-cte-body")
                , ("SELECT (SELECT 1 ORDER BY 1 WITH FILL FROM 0 TO 3);", "simplify-scalar-subquery")
                ]
                \(sql, label) -> do
                    (_, edits) <- firstUnitEdits ClickHouse False sql
                    assertBool
                        "row synthesis is not equivalent to its input"
                        (not (any ((== label) . parserEditLabel) edits))
        , testCase "JOIN contract: CROSS removal never extends across a filtering join" $ do
            let chained = Join.chainQuery "CROSS JOIN"
            (_, edits) <- firstUnitEdits DuckDB False chained
            removal <- requireEdit "remove-join" edits
            assertEqual "left sibling can be removed alone" " CROSS JOIN b" (sliceEdit chained removal)
            applyEdit chained removal >>= assertReparses DuckDB chained "remove-join"
            let grouped = "SELECT a.i FROM a CROSS JOIN (b ANTI JOIN c ON b.i=c.i);"
            (_, groupedEdits) <- firstUnitEdits DuckDB False grouped
            assertBool
                "do not remove the containing cross join"
                (not (any ((== "remove-join") . parserEditLabel) groupedEdits))
        , testCase "JOIN contract: group alias stays attached to the filtering input" $ do
            (_, edits) <- firstUnitEdits DuckDB False Join.groupedQuery
            assertBool "no removal at this query block" (not (any ((== "remove-join") . parserEditLabel) edits))
        , testCase "DuckDB cannot unwrap a TABLESAMPLE on a derived table" $ do
            let plain = "SELECT * FROM (SELECT 1 AS a) q"
            (_, edits) <- firstUnitEdits DuckDB False (plain <> " TABLESAMPLE (0 ROWS);")
            assertBool
                "unwrap would reintroduce the discarded row"
                (not (any ((== "unwrap-derived-query") . parserEditLabel) edits))
            (_, plainEdits) <- firstUnitEdits DuckDB False (plain <> ";")
            _ <- requireEdit "unwrap-derived-query" plainEdits
            pure ()
        , testCase "DuckDB FILTER simplification stays inside the predicate" $ do
            let sql = "SELECT sum(i) FILTER(p > 0) OVER (ORDER BY i) FROM t;"
            (_, edits) <- firstUnitEdits DuckDB False sql
            let label = "simplify-binary_expression"
            candidates <- traverse (applyEdit sql) (filter ((== label) . parserEditLabel) edits)
            assertBool
                "predicate simplification is available"
                ("SELECT sum(i) FILTER(p) OVER (ORDER BY i) FROM t;" `elem` candidates)
            forM_ candidates (assertReparses DuckDB sql label)
            assertBool
                "never replace the entire filtered call"
                (all ((/= "simplify-function_literal") . parserEditLabel) edits)
        , testCase "DuckDB percentage LIMIT edits remove the unit and leave OFFSET in either order"
            $ forM_
                [ ("SELECT 1 LIMIT 20% OFFSET 1;", "SELECT 1 OFFSET 1;", "SELECT 1 LIMIT 20%;")
                , ("SELECT 1 OFFSET 1 LIMIT 20 PERCENT;", "SELECT 1 OFFSET 1;", "SELECT 1 LIMIT 20 PERCENT;")
                , ("SELECT x FROM t LIMIT 100%OFFSET 0;", "SELECT x FROM t OFFSET 0;", "SELECT x FROM t LIMIT 100%;")
                ,
                    ( "SELECT x FROM t LIMIT 100%/* gap */OFFSET 0;"
                    , "SELECT x FROM t/* gap */OFFSET 0;"
                    , "SELECT x FROM t LIMIT 100%/* gap */;"
                    )
                , ("SELECT x FROM t OFFSET 0LIMIT 100%;", "SELECT x FROM t OFFSET 0;", "SELECT x FROM t LIMIT 100%;")
                ]
            $ \(sql, withoutLimit, withoutOffset) -> do
                (_, edits) <- firstUnitEdits DuckDB False sql
                forM_ [("remove-limit", withoutLimit), ("remove-offset", withoutOffset)] $ \(label, expected) -> do
                    edit <- requireEdit label edits
                    candidate <- applyEdit sql edit
                    assertEqual "independent clause removal" expected candidate
                    assertReparses DuckDB sql label candidate
        , testCase "DuckDB list edits consume the entire prefix alias" $ do
            let sql = "SELECT a: 1, b: 2 FROM x: t, y: q;"
            (_, edits) <- firstUnitEdits DuckDB False sql
            forM_
                [ ("remove-select_expression", ["SELECT b: 2 FROM x: t, y: q;", "SELECT a: 1 FROM x: t, y: q;"])
                , ("remove-from-relation", ["SELECT a: 1, b: 2 FROM y: q;", "SELECT a: 1, b: 2 FROM x: t;"])
                ]
                $ \(label, expected) -> do
                    candidates <- traverse (applyEdit sql) (filter ((== label) . parserEditLabel) edits)
                    assertEqual "no stranded name or colon" expected candidates
                    forM_ candidates (assertReparses DuckDB sql label)
        , testCase "strict syntax edits leave executable-comment statements intact" $ do
            let sql = "SELECT 1 + 2 /*! + 3 */;"
            (_, edits) <- firstUnitEdits MySQL False sql
            assertEqual "do not derive candidates from a partial AST" [] edits
        , testCase "DuckDB ORDER BY ALL removes the entire clause, not a sort expression" $ do
            let sql = "SELECT x,y FROM t ORDER BY ALL DESC NULLS FIRST LIMIT 2;"
            (_, edits) <- firstUnitEdits DuckDB False sql
            edit <- requireEdit "remove-order_by" edits
            let start = parserEditStart edit
                removed = BS.take (parserEditEnd edit - start) (BS.drop start sql)
            assertEqual "full clause span" "ORDER BY ALL DESC NULLS FIRST" removed
            candidate <- applyEdit sql edit
            assertBool "LIMIT stays" ("LIMIT 2" `BS.isInfixOf` candidate)
            assertReparses DuckDB sql "remove-order_by" candidate
        , testCase "window specification emits empty, clause, and item edits" testWindowSpecEdits
        , testCase "CAST, ::, and TRY_CAST emit simplify-cast edits" testCastSimplificationEdits
        , testCase "window partition deletion skips nested ORDER BY" testWindowPartitionNestedOrderBy
        , testCase
            "gate, category, projection, and recursive flags uphold the contract"
            testFrontendContractFlags
        , testCase
            "ClickHouse PREWHERE/SETTINGS and DuckDB QUALIFY preserve exact clause spans"
            testDialectClauseEdits
        , testCase
            "DDL/trigger/set/dialect edge cases emit expected syntax edits"
            testDialectSpecificEdgeCases
        ]

parseOrFail :: ParseOptions -> ByteString -> IO ParsedSQL
parseOrFail opts sql = either (assertFailure . show) pure (parseFrontend opts sql)

editOpts :: SQLDialect -> Bool -> ParseOptions
editOpts dialect chunks =
    (defaultParseOptions dialect)
        { parseSyntaxOnly = True
        , parseSyntaxEdits = True
        , parseChunkEdits = chunks
        }

firstUnitEdits :: SQLDialect -> Bool -> ByteString -> IO (ParsedSQL, [ParserEdit])
firstUnitEdits dialect chunks sql = do
    parsed <- parseOrFail (editOpts dialect chunks) sql
    case parsedUnits parsed of
        unit : _ -> case unitFacts unit of
            Just facts -> do
                assertEqual "unit parse error" Nothing (unitParseError unit)
                let unitSpan = stmtSpan (unitStatement unit)
                    uStart = spanStartByte unitSpan
                    uEnd = spanEndByte unitSpan
                    edits = factEdits facts
                mapM_
                    ( \e -> do
                        assertBool
                            ("edit outside unitSpan: " <> show (e, uStart, uEnd))
                            (parserEditStart e >= uStart && parserEditStart e < parserEditEnd e && parserEditEnd e <= uEnd)
                        assertBool "edit start UTF-8 boundary" (isUtf8Boundary sql (parserEditStart e))
                        assertBool "edit end UTF-8 boundary" (isUtf8Boundary sql (parserEditEnd e))
                        assertBool "never emits EditColumn" (parserEditCategory e /= EditColumn)
                    )
                    edits
                pure (parsed, edits)
            Nothing -> assertFailure ("missing unitFacts: " <> show (unitParseError unit))
        [] -> assertFailure "expected at least one unit"

applyEdit :: ByteString -> ParserEdit -> IO ByteString
applyEdit sql edit = do
    let s = parserEditStart edit
        e = parserEditEnd edit
    assertBool ("start must be UTF-8 boundary: " <> show s) (isUtf8Boundary sql s)
    assertBool ("end must be UTF-8 boundary: " <> show e) (isUtf8Boundary sql e)
    assertBool ("start <= end: " <> show (s, e)) (s <= e && e <= BS.length sql)
    pure (BS.take s sql <> parserEditReplacement edit <> BS.drop e sql)

sliceEdit :: ByteString -> ParserEdit -> ByteString
sliceEdit sql edit = BS.take (parserEditEnd edit - parserEditStart edit) (BS.drop (parserEditStart edit) sql)

trimAscii :: ByteString -> ByteString
trimAscii = BS.dropWhile isSpaceByte . BS.reverse . BS.dropWhile isSpaceByte . BS.reverse
    where
        isSpaceByte w = w `elem` [0x20, 0x09, 0x0A, 0x0D]

requireEdit :: Text -> [ParserEdit] -> IO ParserEdit
requireEdit label edits = case find ((== label) . parserEditLabel) edits of
    Just edit -> pure edit
    Nothing -> assertFailure ("missing edit with label " <> show label)

assertReparses :: SQLDialect -> ByteString -> Text -> ByteString -> IO ()
assertReparses dialect sql label candidate = do
    reparsed <- parseOrFail (editOpts dialect False) candidate
    let errs = map unitParseError (parsedUnits reparsed)
    assertBool
        ( show label
            <> " emitted unparseable candidate:\n  sql: "
            <> BSC.unpack candidate
            <> "\n  orig: "
            <> BSC.unpack sql
            <> "\n  errs: "
            <> show errs
        )
        (all isNothing errs && not (null errs))

testUnicodeAndCrlf :: IO ()
testUnicodeAndCrlf = do
    let sql = encodeUtf8 "SELECT 'é', 1 + 2;\r\nSELECT 3;"
    (_, edits) <- firstUnitEdits SQLite False sql
    edit <- requireEdit "simplify-binary_expression" edits
    assertEqual "binary expression slice" "1 + 2" (sliceEdit sql edit)
    _ <- applyEdit sql edit
    pure ()

testValuesAndTypes :: IO ()
testValuesAndTypes = do
    let valuesSql = "INSERT INTO t(a,b) VALUES (1,2),(42,43);"
    (_, valEdits) <- firstUnitEdits SQLite False valuesSql
    edit <- requireEdit "remove-values_row" valEdits
    reduced <- applyEdit valuesSql edit
    assertEqual "VALUES first row deletion" "INSERT INTO t(a,b) VALUES (42,43);" reduced

    let typeSql = "CREATE TABLE t (id VARCHAR(255) NOT NULL); SELECT CAST(1 AS BIGINT);"
    parsed <- parseOrFail (editOpts PostgreSQL False) typeSql
    let typeSlices =
            [ sliceEdit typeSql e
            | unit <- parsedUnits parsed
            , Just facts <- [unitFacts unit]
            , e <- factEdits facts
            , parserEditCategory e == EditType
            ]
    assertBool ("expected VARCHAR(255) in " <> show typeSlices) ("VARCHAR(255)" `elem` typeSlices)
    assertBool ("expected BIGINT in " <> show typeSlices) ("BIGINT" `elem` typeSlices)

testChunkedValuesRows :: IO ()
testChunkedValuesRows = do
    let sql = "INSERT INTO t(a,b) VALUES (1,2),(3,4),(5,6),(42,43);"
    (_, edits) <- firstUnitEdits SQLite True sql
    let chunks = filter ((== "remove-values_row-chunk") . parserEditLabel) edits
    applied <- traverse (applyEdit sql) chunks
    assertEqual
        "contiguous row chunk deletions"
        [ "INSERT INTO t(a,b) VALUES (5,6),(42,43);"
        , "INSERT INTO t(a,b) VALUES (1,2),(3,4);"
        ]
        applied
    mapM_ (assertReparses SQLite sql "remove-values_row-chunk") applied
    let mFirstSingle = findIndex ((== "remove-values_row") . parserEditLabel) edits
        mLastChunk = listToMaybe (reverse (findIndices ((== "remove-values_row-chunk") . parserEditLabel) edits))
    assertBool "chunks must precede single-item deletions" $
        case (mLastChunk, mFirstSingle) of
            (Just lc, Just fs) -> lc < fs
            _ -> False
    single <- requireEdit "remove-values_row" edits
    reduced <- applyEdit sql single
    assertEqual "single row deletion" "INSERT INTO t(a,b) VALUES (3,4),(5,6),(42,43);" reduced

testChunkedCommentsCrlf :: IO ()
testChunkedCommentsCrlf = do
    let sql = encodeUtf8 "-- café\nSELECT * FROM t WHERE x IN (1, /* drop */ 2, 3);\r\n"
    (_, edits) <- firstUnitEdits SQLite True sql
    let chunks = filter ((== "remove-in_list-chunk") . parserEditLabel) edits
    applied <- traverse (applyEdit sql) chunks
    assertEqual
        "in_list chunk deletion preserves comment and CRLF"
        [encodeUtf8 "-- café\nSELECT * FROM t WHERE x IN (3);\r\n"]
        applied
    mapM_ (assertReparses SQLite sql "remove-in_list-chunk") applied

testClauseBoundaries :: IO ()
testClauseBoundaries = do
    let sql =
            "WITH c AS (SELECT x FROM t) SELECT a FROM u LEFT JOIN v ON u.id = v.id WHERE a = 1 GROUP BY a, b ORDER BY b LIMIT 5 OFFSET 2;"
    (_, edits) <- firstUnitEdits PostgreSQL False sql
    let checkTrimmed label expected = do
            e <- requireEdit label edits
            assertEqual (show label) expected (trimAscii (sliceEdit sql e))
    checkTrimmed "remove-with" "WITH c AS (SELECT x FROM t)"
    checkTrimmed "remove-join" "LEFT JOIN v ON u.id = v.id"
    checkTrimmed "remove-group_by" "GROUP BY a, b"
    checkTrimmed "remove-order_by" "ORDER BY b"
    checkTrimmed "remove-limit" "LIMIT 5"
    checkTrimmed "remove-offset" "OFFSET 2"

testParenthesesAndSubquery :: IO ()
testParenthesesAndSubquery = do
    let sql1 =
            "SELECT t_target.id, t_join.id FROM t_target JOIN t_join ON t_target.id = t_join.target_ref_id WHERE (col_timestamp_2 IS NOT NULL AND col_timestamp_1 IS NOT NULL);"
    (_, edits1) <- firstUnitEdits PostgreSQL False sql1
    e1 <- requireEdit "remove-where" edits1
    assertEqual
        "WHERE with outer parens"
        " WHERE (col_timestamp_2 IS NOT NULL AND col_timestamp_1 IS NOT NULL)"
        (sliceEdit sql1 e1)
    r1 <- applyEdit sql1 e1
    assertEqual
        "reduced WHERE"
        "SELECT t_target.id, t_join.id FROM t_target JOIN t_join ON t_target.id = t_join.target_ref_id;"
        r1

    let sql2 =
            "SELECT t_target.id, t_join.id FROM t_target JOIN t_join ON t_target.id = t_join.target_ref_id WHERE ((col_numeric_1 + 1.0) > 0.0 AND 1 = 1);"
    (_, edits2) <- firstUnitEdits PostgreSQL False sql2
    e2 <- requireEdit "remove-where" edits2
    r2 <- applyEdit sql2 e2
    assertEqual
        "reduced nested parens WHERE"
        "SELECT t_target.id, t_join.id FROM t_target JOIN t_join ON t_target.id = t_join.target_ref_id;"
        r2

    let sql3 = encodeUtf8 "-- café\nSELECT (SELECT 42);\r\n"
    (_, edits3) <- firstUnitEdits SQLite False sql3
    e3 <- requireEdit "simplify-scalar-subquery" edits3
    assertEqual "scalar subquery slice" "(SELECT 42)" (sliceEdit sql3 e3)
    r3 <- applyEdit sql3 e3
    assertEqual "simplified scalar subquery" (encodeUtf8 "-- café\nSELECT 42;\r\n") r3

testExpressionCandidates :: IO ()
testExpressionCandidates = do
    let sql =
            "SELECT id, payload FROM target_json WHERE ((((payload = '{\"trigger\": \"crash_segv\"}') OR FALSE) AND (NULLIF(1, 0) IS NOT NULL)) AND (1 = 1)) AND (1 = 1) LIMIT 9999;"
    (_, edits) <- firstUnitEdits SQLite False sql
    whereEdit <- requireEdit "remove-where" edits
    reduced <- applyEdit sql whereEdit
    assertEqual
        "WHERE deletion stops before LIMIT"
        "SELECT id, payload FROM target_json LIMIT 9999;"
        reduced
    forM_Labels ["simplify-binary_expression", "simplify-parenthesized_expression"] edits \matching label -> do
        assertBool ("missing " <> show label) (not (null matching))
        candidates <- traverse (applyEdit sql) matching
        mapM_ (assertReparses SQLite sql label) candidates
    where
        forM_Labels labels edits f = mapM_ (\lbl -> f (filter ((== lbl) . parserEditLabel) edits) lbl) labels

testInSubqueryParentheses :: IO ()
testInSubqueryParentheses = do
    let sql =
            "SELECT * FROM main_tasks WHERE ((((task_id IN (SELECT task_id FROM sub_items WHERE status = 'crashed_worker')) AND NOT FALSE) OR FALSE) AND NOT FALSE) AND NOT FALSE ORDER BY 1 LIMIT 9999;"
        subquery = "task_id IN (SELECT task_id FROM sub_items WHERE status = 'crashed_worker')"
    (_, edits) <- firstUnitEdits SQLite False sql
    let exprEdits = filter ((== EditExpression) . parserEditCategory) edits
    candidates <- traverse (applyEdit sql) exprEdits
    mapM_ (assertReparses SQLite sql "EditExpression") candidates
    assertBool
        "binary simplification preserves complete IN-subquery"
        ( any
            ( \e ->
                parserEditLabel e == "simplify-binary_expression" && BS.isInfixOf subquery (parserEditReplacement e)
            )
            exprEdits
        )

testPgCastDollarProjection :: IO ()
testPgCastDollarProjection = do
    let sql = "SELECT (1 + 2)::int AS value, $$crash;marker$$::text AS marker;"
        expected = "SELECT $$crash;marker$$::text AS marker;"
    (_, edits) <- firstUnitEdits PostgreSQL False sql
    let projEdits = filter ((== "remove-select_expression") . parserEditLabel) edits
    candidates <- traverse (applyEdit sql) projEdits
    mapM_ (assertReparses PostgreSQL sql "remove-select_expression") candidates
    assertBool "first projection deletion missing" (expected `elem` candidates)

testFinalStatementCommentBoundary :: IO ()
testFinalStatementCommentBoundary = do
    let sql =
            "SELECT sensor_id, avg(reading) FROM metric_series WHERE (((((1 = 1) AND ((1 = 1) AND ((1 = 1) AND (sensor_id = 1)))) AND NOT FALSE) AND (NULLIF(1, 0) IS NOT NULL)) AND (1 = 1)) AND (NULLIF(1, 0) IS NOT NULL) GROUP BY sensor_id ORDER BY 1;\n/* fuzz_mutation_noise */\n"
    (parsed, edits) <- firstUnitEdits SQLite False sql
    case parsedUnits parsed of
        [finalUnit] -> do
            orderEdit <- requireEdit "remove-order_by" edits
            assertEqual
                "order_by ends at semicolon"
                ";\n/* fuzz_mutation_noise */\n"
                (BS.drop (parserEditEnd orderEdit) sql)
            assertEqual
                "order_by stops at unitEnd"
                (spanEndByte (stmtSpan (unitStatement finalUnit)))
                (parserEditEnd orderEdit)
        other -> assertFailure ("expected 1 unit, got " <> show (length other))

testWindowFunctionOverBoundary :: IO ()
testWindowFunctionOverBoundary = do
    let sql = "SELECT 1 FROM t WHERE 1 < sum(x) OVER (PARTITION BY y) AND TRUE;"
    (_, edits) <- firstUnitEdits PostgreSQL False sql
    let mLit =
            find
                ( \e ->
                    parserEditCategory e == EditLiteral && sliceEdit sql e == "TRUE" && parserEditReplacement e == "0"
                )
                edits
    litEdit <- maybe (assertFailure "missing TRUE -> 0 literal edit") pure mLit
    litCand <- applyEdit sql litEdit
    assertEqual
        "literal replacement preserves OVER"
        "SELECT 1 FROM t WHERE 1 < sum(x) OVER (PARTITION BY y) AND 0;"
        litCand
    candidates <- traverse (applyEdit sql) edits
    mapM_ (assertReparses PostgreSQL sql "window_over") candidates

testConstraintAndExprCategories :: IO ()
testConstraintAndExprCategories = do
    let ddlSql =
            "CREATE TABLE t (id INT CONSTRAINT c1 NOT NULL, CONSTRAINT pk PRIMARY KEY (id), CONSTRAINT fk FOREIGN KEY (id) REFERENCES p(id), name TEXT);"
    (_, ddlEdits) <- firstUnitEdits PostgreSQL False ddlSql
    let constraintLabels = map parserEditLabel (filter ((== EditConstraint) . parserEditCategory) ddlEdits)
    assertBool "missing remove-column_constraint" ("remove-column_constraint" `elem` constraintLabels)
    let tableConstraints = [sliceEdit ddlSql e | e <- ddlEdits, parserEditLabel e == "remove-table_constraint"]
    assertEqual "two table constraints" 2 (length tableConstraints)
    assertBool
        "pk constraint slice"
        (any (BS.isInfixOf "CONSTRAINT pk PRIMARY KEY (id)") tableConstraints)
    assertBool
        "fk constraint slice"
        (any (BS.isInfixOf "CONSTRAINT fk FOREIGN KEY (id) REFERENCES p(id)") tableConstraints)

    let exprSql =
            "SELECT CASE WHEN a = 1 THEN 42 ELSE 0 END, COALESCE(x, y), z IS NOT NULL, b BETWEEN 1 AND 10 FROM t;"
    (_, exprEdits) <- firstUnitEdits PostgreSQL False exprSql
    let exprLabels = map parserEditLabel exprEdits
    assertBool "simplify-case_result" ("simplify-case_result" `elem` exprLabels)
    assertBool "simplify-function_to_argument" ("simplify-function_to_argument" `elem` exprLabels)
    assertBool "simplify-is_null" ("simplify-is_null" `elem` exprLabels)
    assertBool "simplify-between" ("simplify-between" `elem` exprLabels)

testUpdateAndDeleteEdits :: IO ()
testUpdateAndDeleteEdits = do
    let sql1 = "UPDATE t SET a = 1, b = 2, c = 3 WHERE id = 10;"
    (_, edits1) <- firstUnitEdits PostgreSQL False sql1
    assignments <-
        traverse (applyEdit sql1) (filter ((== "remove-update_assignment") . parserEditLabel) edits1)
    assertEqual
        "assignment deletions"
        [ "UPDATE t SET b = 2, c = 3 WHERE id = 10;"
        , "UPDATE t SET a = 1, c = 3 WHERE id = 10;"
        , "UPDATE t SET a = 1, b = 2 WHERE id = 10;"
        ]
        assignments
    whereEdit <- requireEdit "remove-where" edits1
    reducedWhere <- applyEdit sql1 whereEdit
    assertEqual "update where deletion" "UPDATE t SET a = 1, b = 2, c = 3;" reducedWhere

    (_, edits2) <- firstUnitEdits MySQL False "UPDATE t SET a = 1 ORDER BY id LIMIT 5;"
    assertBool "MySQL UPDATE remove-order_by" (any ((== "remove-order_by") . parserEditLabel) edits2)
    assertBool "MySQL UPDATE remove-limit" (any ((== "remove-limit") . parserEditLabel) edits2)

    (_, edits3) <- firstUnitEdits PostgreSQL False "UPDATE t SET a = 1 RETURNING a, b;"
    assertBool
        "PG UPDATE remove-returning_expression"
        (any ((== "remove-returning_expression") . parserEditLabel) edits3)
    assertBool "PG UPDATE remove-returning" (any ((== "remove-returning") . parserEditLabel) edits3)

    (_, edits4) <- firstUnitEdits MySQL False "DELETE FROM t WHERE id = 10 ORDER BY id LIMIT 5;"
    assertBool "MySQL DELETE remove-where" (any ((== "remove-where") . parserEditLabel) edits4)
    assertBool "MySQL DELETE remove-order_by" (any ((== "remove-order_by") . parserEditLabel) edits4)
    assertBool "MySQL DELETE remove-limit" (any ((== "remove-limit") . parserEditLabel) edits4)

    (_, edits5) <- firstUnitEdits PostgreSQL False "DELETE FROM t WHERE id = 10 RETURNING id;"
    assertBool "PG DELETE remove-where" (any ((== "remove-where") . parserEditLabel) edits5)
    assertBool "PG DELETE remove-returning" (any ((== "remove-returning") . parserEditLabel) edits5)

    (_, edits6) <-
        firstUnitEdits
            MySQL
            False
            "UPDATE t1 JOIN t2 ON t1.id = t2.id JOIN t3 ON t1.id = t3.id SET t1.a = 1;"
    assertEqual
        "MySQL multi-JOIN remove-join count"
        2
        (length (filter ((== "remove-join") . parserEditLabel) edits6))

testSetOperationEdits :: IO ()
testSetOperationEdits = do
    let checkSetOps dialect sql expected = do
            (_, edits) <- firstUnitEdits dialect False sql
            applied <-
                traverse
                    (applyEdit sql)
                    [ e
                    | e <- edits
                    , parserEditLabel e `elem` ["simplify-set_operation_left", "simplify-set_operation_right"]
                    ]
            assertEqual (BSC.unpack sql) expected applied
    checkSetOps PostgreSQL "SELECT 1 UNION ALL SELECT 2;" ["SELECT 1;", "SELECT 2;"]
    checkSetOps PostgreSQL "(SELECT 1) UNION ALL (SELECT 2);" ["(SELECT 1);", "(SELECT 2);"]
    checkSetOps
        PostgreSQL
        "SELECT 1 UNION ALL SELECT 2 ORDER BY 1 LIMIT 1;"
        ["SELECT 1 ORDER BY 1 LIMIT 1;", "SELECT 2 ORDER BY 1 LIMIT 1;"]
    checkSetOps
        PostgreSQL
        "SELECT 999 AS noise UNION ALL (SELECT 888 AS noise) UNION ALL SELECT 42 AS target;"
        [ "SELECT 999 AS noise UNION ALL (SELECT 888 AS noise);"
        , "SELECT 42 AS target;"
        , "SELECT 999 AS noise UNION ALL SELECT 42 AS target;"
        , "(SELECT 888 AS noise) UNION ALL SELECT 42 AS target;"
        ]
    checkSetOps
        SQLite
        "SELECT 1 UNION SELECT 2 INTERSECT SELECT 2;"
        [ "SELECT 1 UNION SELECT 2;"
        , "SELECT 2;"
        , "SELECT 1 INTERSECT SELECT 2;"
        , "SELECT 2 INTERSECT SELECT 2;"
        ]

testDistinctGroupOrderEdits :: IO ()
testDistinctGroupOrderEdits = do
    let sql = "SELECT DISTINCT a, b FROM t GROUP BY a, b ORDER BY a, b;"
    (_, edits) <- firstUnitEdits PostgreSQL False sql
    dEdit <- requireEdit "remove-distinct" edits
    dApplied <- applyEdit sql dEdit
    assertEqual "remove DISTINCT" "SELECT a, b FROM t GROUP BY a, b ORDER BY a, b;" dApplied

    grpApplied <-
        traverse (applyEdit sql) (filter ((== "remove-group_by_expression") . parserEditLabel) edits)
    assertEqual
        "GROUP BY expr edits"
        [ "SELECT DISTINCT a, b FROM t GROUP BY b ORDER BY a, b;"
        , "SELECT DISTINCT a, b FROM t GROUP BY a ORDER BY a, b;"
        ]
        grpApplied

    ordApplied <-
        traverse (applyEdit sql) (filter ((== "remove-order_by_expression") . parserEditLabel) edits)
    assertEqual
        "ORDER BY expr edits"
        [ "SELECT DISTINCT a, b FROM t GROUP BY a, b ORDER BY b;"
        , "SELECT DISTINCT a, b FROM t GROUP BY a, b ORDER BY a;"
        ]
        ordApplied

    let sqlAll = "SELECT ALL a FROM t;"
    (_, editsAll) <- firstUnitEdits PostgreSQL False sqlAll
    allApplied <- requireEdit "remove-distinct" editsAll >>= applyEdit sqlAll
    assertEqual "remove ALL" "SELECT a FROM t;" allApplied

    let sqlOn = "SELECT DISTINCT ON (a, b) c FROM t;"
    (_, editsOn) <- firstUnitEdits PostgreSQL False sqlOn
    onApplied <- requireEdit "remove-distinct" editsOn >>= applyEdit sqlOn
    assertEqual "remove DISTINCT ON" "SELECT c FROM t;" onApplied
    onExprs <-
        traverse (applyEdit sqlOn) (filter ((== "remove-distinct_on_expression") . parserEditLabel) editsOn)
    assertEqual
        "DISTINCT ON expr edits"
        [ "SELECT DISTINCT ON (b) c FROM t;"
        , "SELECT DISTINCT ON (a) c FROM t;"
        ]
        onExprs

    let sqlFn = "SELECT count(DISTINCT x) FROM t;"
    (_, editsFn) <- firstUnitEdits PostgreSQL False sqlFn
    fnApplied <- requireEdit "remove-distinct" editsFn >>= applyEdit sqlFn
    assertEqual "function DISTINCT" "SELECT count(x) FROM t;" fnApplied

testWindowSpecEdits :: IO ()
testWindowSpecEdits = do
    let sql =
            "SELECT sum(x) OVER (PARTITION BY a, b ORDER BY c, d ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t;"
    (_, edits) <- firstUnitEdits PostgreSQL False sql
    let checkSingle lbl expected = do
            applied <- requireEdit lbl edits >>= applyEdit sql
            assertEqual (show lbl) expected applied
    checkSingle "simplify-window_spec_empty" "SELECT sum(x) OVER () FROM t;"
    checkSingle
        "remove-window_partition_by"
        "SELECT sum(x) OVER (ORDER BY c, d ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t;"
    checkSingle
        "remove-window_order_by"
        "SELECT sum(x) OVER (PARTITION BY a, b ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t;"
    checkSingle "remove-window_frame" "SELECT sum(x) OVER (PARTITION BY a, b ORDER BY c, d) FROM t;"

    partExprs <-
        traverse
            (applyEdit sql)
            (filter ((== "remove-window_partition_by_expression") . parserEditLabel) edits)
    assertEqual
        "window PARTITION BY item edits"
        [ "SELECT sum(x) OVER (PARTITION BY b ORDER BY c, d ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t;"
        , "SELECT sum(x) OVER (PARTITION BY a ORDER BY c, d ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t;"
        ]
        partExprs

    orderExprs <-
        traverse (applyEdit sql) (filter ((== "remove-window_order_by_expression") . parserEditLabel) edits)
    assertEqual
        "window ORDER BY item edits"
        [ "SELECT sum(x) OVER (PARTITION BY a, b ORDER BY d ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t;"
        , "SELECT sum(x) OVER (PARTITION BY a, b ORDER BY c ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) FROM t;"
        ]
        orderExprs

testCastSimplificationEdits :: IO ()
testCastSimplificationEdits = do
    let checkCast dialect sql expected = do
            (_, edits) <- firstUnitEdits dialect False sql
            applied <- requireEdit "simplify-cast" edits >>= applyEdit sql
            assertEqual (BSC.unpack sql) expected applied
    checkCast PostgreSQL "SELECT CAST(col AS VARCHAR(255)) FROM t;" "SELECT col FROM t;"
    checkCast PostgreSQL "SELECT col::text FROM t;" "SELECT col FROM t;"
    checkCast DuckDB "SELECT TRY_CAST(col AS INT) FROM t;" "SELECT col FROM t;"

testWindowPartitionNestedOrderBy :: IO ()
testWindowPartitionNestedOrderBy = do
    let sql = "SELECT sum(a) OVER (PARTITION BY (SELECT b FROM u ORDER BY b LIMIT 1) ORDER BY c) FROM t"
    (_, edits) <- firstUnitEdits PostgreSQL False sql
    applied <- requireEdit "remove-window_partition_by" edits >>= applyEdit sql
    assertEqual "skips nested ORDER BY inside subquery" "SELECT sum(a) OVER (ORDER BY c) FROM t" applied

testFrontendContractFlags :: IO ()
testFrontendContractFlags = do
    let sql =
            "WITH RECURSIVE r(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM r WHERE x < 5) SELECT x, (SELECT y, z FROM s) FROM r;"
    (_, edits) <- firstUnitEdits PostgreSQL False sql
    assertBool
        "no EditColumn emitted by Workstream D"
        (all ((/= EditColumn) . parserEditCategory) edits)
    assertBool "top-level select_expression tagged as top projection" $
        any (\e -> parserEditLabel e == "remove-select_expression" && parserEditTopProjection e) edits
    assertBool "recursive predicate tagged as parserEditRecursivePredicate" $
        any (\e -> parserEditLabel e == "remove-where" && parserEditRecursivePredicate e) edits
    assertBool "inner select_expression not tagged as top projection" $
        isJust
            ( find
                (\e -> parserEditLabel e == "remove-select_expression" && not (parserEditTopProjection e))
                edits
            )

    gated <- parseOrFail ((defaultParseOptions PostgreSQL) {parseSyntaxEdits = False}) sql
    assertEqual
        "parseSyntaxEdits=False emits no edits"
        []
        [e | u <- parsedUnits gated, Just f <- [unitFacts u], e <- factEdits f]

    (_, noChunkEdits) <-
        firstUnitEdits SQLite False "INSERT INTO t(a,b) VALUES (1,2),(3,4),(5,6),(42,43);"
    assertBool
        "parseChunkEdits=False suppresses -chunk edits"
        (not (any (T.isSuffixOf "-chunk" . parserEditLabel) noChunkEdits))

testDialectClauseEdits :: IO ()
testDialectClauseEdits = do
    let chSql = "SELECT id FROM events PREWHERE active = 1 WHERE score > 10 SETTINGS max_threads = 2;"
    (_, chEdits) <- firstUnitEdits ClickHouse False chSql
    preEdit <- requireEdit "remove-prewhere" chEdits
    setEdit <- requireEdit "remove-settings" chEdits
    preApplied <- applyEdit chSql preEdit
    setApplied <- applyEdit chSql setEdit
    assertEqual
        "ClickHouse remove-prewhere"
        "SELECT id FROM events  WHERE score > 10 SETTINGS max_threads = 2;"
        preApplied
    assertEqual
        "ClickHouse remove-settings"
        "SELECT id FROM events PREWHERE active = 1 WHERE score > 10 ;"
        setApplied

    let duckSql = "SELECT id, row_number() OVER (ORDER BY id) AS rn FROM t QUALIFY rn = 1;"
    (_, duckEdits) <- firstUnitEdits DuckDB False duckSql
    qualEdit <- requireEdit "remove-qualify" duckEdits
    qualApplied <- applyEdit duckSql qualEdit
    assertEqual
        "DuckDB remove-qualify"
        "SELECT id, row_number() OVER (ORDER BY id) AS rn FROM t ;"
        qualApplied

testDialectSpecificEdgeCases :: IO ()
testDialectSpecificEdgeCases = do
    let trgSql =
            "CREATE TRIGGER tr AFTER INSERT ON t BEGIN UPDATE t SET x = 'a;b' WHERE id = NEW.id; END;"
    (_, trgEdits) <- firstUnitEdits SQLite False trgSql
    assertBool
        "SQLite trigger body emits remove-where"
        (any ((== "remove-where") . parserEditLabel) trgEdits)
    assertBool
        "SQLite trigger body emits literal edits"
        (any (\e -> parserEditCategory e == EditLiteral && sliceEdit trgSql e == "'a;b'") trgEdits)

    let chDdl =
            "CREATE TABLE t (k UInt64, x Nullable(UInt8)) ENGINE = MergeTree ORDER BY (k, CAST(x, 'UInt8'));"
    (_, chDdlEdits) <- firstUnitEdits ClickHouse False chDdl
    assertBool
        "ClickHouse ENGINE ORDER BY emits CAST function edits"
        ( any
            (\e -> parserEditLabel e == "simplify-function_to_argument" && parserEditReplacement e == "x")
            chDdlEdits
        )

    let pgPart = "CREATE TABLE t (d DATE) PARTITION BY RANGE (d);"
    (_, pgPartEdits) <- firstUnitEdits PostgreSQL False pgPart
    assertBool
        "PostgreSQL PARTITION BY emits function_to_argument"
        (any ((== "simplify-function_to_argument") . parserEditLabel) pgPartEdits)

    let pgSnap = "SET TRANSACTION SNAPSHOT 'snap123';"
    (_, pgSnapEdits) <- firstUnitEdits PostgreSQL False pgSnap
    assertBool
        "SET TRANSACTION SNAPSHOT emits literal edits"
        (any (\e -> parserEditCategory e == EditLiteral && sliceEdit pgSnap e == "'snap123'") pgSnapEdits)

    let duckStruct = "SELECT {'a': 1, 'b': 2};"
    (_, duckStructEdits) <- firstUnitEdits DuckDB False duckStruct
    assertEqual "DuckDB struct keys do not emit literal edits" [] duckStructEdits

    let duckCsv = "SELECT * FROM read_csv('data.csv', delim = '|', nullstr = 'NA');"
    (_, duckCsvEdits) <- firstUnitEdits DuckDB False duckCsv
    assertBool
        "DuckDB read_csv named args do not emit binary expr edits"
        (not (any ((== "simplify-binary_expression") . parserEditLabel) duckCsvEdits))

    let mysqlSet = "SET optimizer_switch=\"semijoin=off\";"
    (_, mysqlSetEdits) <- firstUnitEdits MySQL False mysqlSet
    assertBool
        "MySQL double-quoted SET value emits literal edits"
        ( any
            (\e -> parserEditCategory e == EditLiteral && sliceEdit mysqlSet e == "\"semijoin=off\"")
            mysqlSetEdits
        )

    let mariadbNames = "SET NAMES 'utf8mb4';"
    (_, mariadbNamesEdits) <- firstUnitEdits MariaDB False mariadbNames
    assertEqual "MariaDB SET NAMES emits no edits" [] mariadbNamesEdits

    let mariadbRole = "SELECT CURRENT_ROLE;"
    (_, mariadbRoleEdits) <- firstUnitEdits MariaDB False mariadbRole
    assertBool
        "MariaDB niladic CURRENT_ROLE emits simplify-function_literal edit"
        ( any
            (\e -> parserEditLabel e == "simplify-function_literal" && parserEditReplacement e == "0")
            mariadbRoleEdits
        )

    let duckCat = "SELECT CURRENT_CATALOG;"
    (_, duckCatEdits) <- firstUnitEdits DuckDB False duckCat
    assertBool
        "DuckDB niladic CURRENT_CATALOG emits simplify-function_literal edit"
        ( any
            (\e -> parserEditLabel e == "simplify-function_literal" && parserEditReplacement e == "0")
            duckCatEdits
        )

    let sqliteRole = "SELECT CURRENT_ROLE;"
    (_, sqliteRoleEdits) <- firstUnitEdits SQLite False sqliteRole
    assertBool
        "SQLite CURRENT_ROLE is not treated as a niladic built-in"
        (not (any ((== "simplify-function_literal") . parserEditLabel) sqliteRoleEdits))

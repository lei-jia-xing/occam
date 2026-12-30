module FrontendPipelineChecks (tests) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Vector qualified as V
import FrontendAstInvariants (validateStatementInvariants)
import Occam.Core (
    Ident (..),
    Name (..),
    SearchPathEntry (..),
    SemanticFacts (..),
    SessionEffect (..),
    SessionInit (..),
    Span (..),
    Statement (..),
    StatementId (..),
 )
import Occam.Core qualified as Core
import Occam.Dependency (analyzeStatements, graphHasGlobalBarrier)
import Occam.Facts (
    ColumnTarget (..),
    ParserEdit (..),
    ParserEditCategory (..),
    StatementFacts (..),
    StatementUnit (..),
 )
import Occam.Frontend.AST qualified as AST
import Occam.Frontend.Context (
    IdentifierClass (..),
    canonicalIdentWith,
    foldFor,
    identifierRulesFor,
    isUserVariableIdent,
    isVariableIdent,
    literalIdentifierPart,
    literalRelationName,
    namePartsWith,
    splitIdentifierList,
    stripTempSchema,
    unquoteNamePart,
 )
import Occam.Frontend.Parser (ParseError (..), ParseErrorKind (..), ParsedScript (..), parseScript)
import Occam.Frontend.Pipeline (isRoutineDDL, parseFrontend, sessionInit)
import Occam.Frontend.Span (ByteSpan (..), Located (..), sliceSpan, spanStart)
import Occam.Parser (
    CaseFolding (..),
    ParseOptions (..),
    ParsedSQL (..),
    ParserError (..),
    ParserErrorKind (..),
    SQLDialect (..),
    ServerConfig (..),
    defaultParseOptions,
    defaultServerConfig,
    dialectProfile,
    factDumpJson,
    spanOnlyOptions,
 )
import Occam.Slicer (backwardSlice)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

tests :: TestTree
tests =
    testGroup
        "Pure-Haskell frontend context and pipeline"
        [ identifierRulesTests
        , nameNormalizationTests
        , sessionInitTests
        , pipelineBehaviorTests
        , opaqueTriggerTests
        ]

identifierRulesTests :: TestTree
identifierRulesTests =
    testGroup
        "IdentifierRules"
        [ testCase
            "default folding matches all six dialects including MySQL/MariaDB lower_case_table_names=0"
            do
                let pg = identifierRulesFor PostgreSQL defaultServerConfig
                    my0 = identifierRulesFor MySQL defaultServerConfig
                    my1 = identifierRulesFor MySQL defaultServerConfig {serverLowerCaseTableNames = 1}
                    ma0 = identifierRulesFor MariaDB defaultServerConfig
                    sq = identifierRulesFor SQLite defaultServerConfig
                    dk = identifierRulesFor DuckDB defaultServerConfig
                    ch = identifierRulesFor ClickHouse defaultServerConfig
                assertEqual "PG unquoted relation" FoldAsciiLower (foldFor pg IdentRelation False)
                assertEqual "PG quoted relation" FoldPreserve (foldFor pg IdentRelation True)
                assertEqual "MySQL lctn=0 unquoted relation" FoldPreserve (foldFor my0 IdentRelation False)
                assertEqual "MySQL lctn=0 unquoted column" FoldLower (foldFor my0 IdentColumn False)
                assertEqual "MySQL lctn=1 unquoted relation" FoldLower (foldFor my1 IdentRelation False)
                assertEqual "MariaDB lctn=0 unquoted relation" FoldPreserve (foldFor ma0 IdentRelation False)
                assertEqual "SQLite quoted" FoldAsciiLower (foldFor sq IdentRelation True)
                assertEqual "DuckDB unquoted" FoldAsciiLower (foldFor dk IdentColumn False)
                assertEqual "ClickHouse unquoted" FoldPreserve (foldFor ch IdentRelation False)
        , testCase "explicit ServerConfig overrides take precedence over dialect defaults" do
            let cfg =
                    defaultServerConfig
                        { serverTableNamesCaseSensitive = Just False
                        , serverColumnNamesCaseSensitive = Just True
                        , serverQuotedIdentifiersCaseSensitive = Just False
                        }
                rules = identifierRulesFor PostgreSQL cfg
            assertEqual "relation forced lower" FoldLower (foldFor rules IdentRelation True)
            assertEqual "column forced preserve" FoldPreserve (foldFor rules IdentColumn False)
            assertEqual "other quoted forced lower" FoldLower (foldFor rules IdentOther True)
        ]

nameNormalizationTests :: TestTree
nameNormalizationTests =
    testGroup
        "Name normalization and literal parsing"
        [ testCase "unquotes double, backtick, and bracket identifiers" do
            assertEqual "double" "Mixed\"Name" (unquoteNamePart (AST.NamePart "\"Mixed\"\"Name\"" True))
            assertEqual "backtick" "a`b" (unquoteNamePart (AST.NamePart "`a``b`" True))
            assertEqual "bracket" "a]b" (unquoteNamePart (AST.NamePart "[a]b]" True))
            assertEqual "unquoted" "Plain" (unquoteNamePart (AST.NamePart "Plain" False))
        , testCase "PostgreSQL UTF-8 names fold ASCII but preserve non-ASCII letters" do
            let rules = identifierRulesFor PostgreSQL defaultServerConfig
            assertEqual
                "unquoted mixed-case UTF-8"
                (Ident "Äcase")
                (canonicalIdentWith rules IdentRelation (AST.NamePart (encodeUtf8 "ÄCase") False))
            assertEqual
                "quoted mixed-case UTF-8"
                (Ident "ÄCase")
                (canonicalIdentWith rules IdentColumn (AST.NamePart (encodeUtf8 "\"ÄCase\"") True))
        , testCase "PostgreSQL clips quoted and unquoted names on UTF-8 byte boundaries" do
            let pg = identifierRulesFor PostgreSQL defaultServerConfig
                dk = identifierRulesFor DuckDB defaultServerConfig
                unquoted rules name = canonicalIdentWith rules IdentRelation (AST.NamePart (encodeUtf8 name) False)
                quoted rules name = canonicalIdentWith rules IdentColumn (AST.NamePart (encodeUtf8 ("\"" <> name <> "\"")) True)
                ascii62 = T.replicate 62 "a"
                exact63 = T.replicate 61 "x" <> "Ä"
                upper63 = T.replicate 63 "B"
            assertEqual "a partial code point is excluded" (Ident ascii62) (unquoted pg (ascii62 <> "Äz"))
            assertEqual "an exact code point fits" (Ident exact63) (unquoted pg (exact63 <> "Z"))
            assertEqual "quoted ASCII case survives clipping" (Ident upper63) (quoted pg (upper63 <> "Z"))
            assertEqual "literal names share the byte boundary" (Just (Name [Ident ascii62])) $
                literalRelationName pg (ascii62 <> "Äz")
            assertEqual "no new limit for DuckDB" (Ident (ascii62 <> "Äz")) (unquoted dk (ascii62 <> "Äz"))
        , testCase "an unescaped PostgreSQL U& name uses the ordinary byte boundary" do
            let rules = identifierRulesFor PostgreSQL defaultServerConfig
                prefix = T.replicate 62 "a"
                raw = encodeUtf8 ("U&\"" <> prefix <> "Äz\"")
            assertEqual "complete UTF-8 prefix" (Ident prefix) $
                canonicalIdentWith rules IdentColumn (AST.NamePart raw True)
        , testCase "folds name parts with IdentRelation on prefixes and target class on leaf" do
            let rules = identifierRulesFor MySQL defaultServerConfig
                astName =
                    AST.Name
                        [ L (ByteSpan 0 3) (AST.NamePart "Tbl" False)
                        , L (ByteSpan 4 7) (AST.NamePart "Col" False)
                        ]
            assertEqual
                "MySQL lctn=0 keeps table case and lowers column"
                (Just [Ident "Tbl", Ident "col"])
                (namePartsWith rules IdentColumn astName)
            assertEqual
                "rejects >4 parts"
                Nothing
                ( namePartsWith
                    rules
                    IdentRelation
                    (AST.Name (replicate 5 (L (ByteSpan 0 1) (AST.NamePart "a" False))))
                )
        , testCase "strips dialect temporary schema prefixes" do
            assertEqual
                "PG pg_temp_3"
                ([Ident "t"], True)
                (stripTempSchema PostgreSQL [Ident "pg_temp_3", Ident "t"])
            assertEqual
                "SQLite temp"
                ([Ident "t"], True)
                (stripTempSchema SQLite [Ident "temp", Ident "t"])
            assertEqual
                "MySQL temp is regular schema"
                ([Ident "temp", Ident "t"], False)
                (stripTempSchema MySQL [Ident "temp", Ident "t"])
        , testCase "parses dotted literal relation names and variable identifiers" do
            let pgRules = identifierRulesFor PostgreSQL defaultServerConfig
            assertEqual
                "splitIdentifierList ignores dots in quotes"
                (Just ["tenant", "\"a.b\"", "\"Seq\""])
                (splitIdentifierList '.' "tenant.\"a.b\".\"Seq\"")
            assertEqual
                "literalIdentifierPart unescapes doubled quotes"
                (Just ("Mixed\"User", True))
                (literalIdentifierPart "\"Mixed\"\"User\"")
            assertEqual
                "literalRelationName folds unquoted and preserves quoted"
                (Just (Name [Ident "tenant", Ident "MixedCase", Ident "seq"]))
                (literalRelationName pgRules "Tenant.\"MixedCase\".\"seq\"")
            assertBool "user var" (isUserVariableIdent (AST.NamePart "@x" False))
            assertBool "sys var not user var" (not (isUserVariableIdent (AST.NamePart "@@x" False)))
            assertBool "sys var is variable" (isVariableIdent (AST.NamePart "@@x" False))
            assertEqual
                "canonicalIdentWith"
                (Ident "Mixed")
                (canonicalIdentWith pgRules IdentOther (AST.NamePart "\"Mixed\"" True))
        ]

sessionInitTests :: TestTree
sessionInitTests =
    testCase "sessionInit folds identifiers and applies dialect FK defaults" do
        let pgCfg =
                defaultServerConfig
                    { serverNamespacePrefix = ["\"Tenant\"", "App"]
                    , serverSearchPath = ["$user", "\"$user\"", "\"Mixed Case\"", "Public"]
                    , serverCurrentUser = Just "\"MixedUser\""
                    , serverAutocommit = False
                    }
            pgInit = sessionInit (defaultParseOptions PostgreSQL) {parseServerConfig = pgCfg}
            sqInit = sessionInit (defaultParseOptions SQLite)
        assertEqual "namespace_prefix" [Ident "Tenant", Ident "app"] (sessionNamespacePrefix pgInit)
        assertEqual
            "search_path"
            [ SearchPathCurrentUser
            , SearchPathCurrentUser
            , SearchPathName (Name [Ident "Mixed Case"])
            , SearchPathName (Name [Ident "public"])
            ]
            (sessionSearchPath pgInit)
        assertEqual "current_user" (Just (Ident "MixedUser")) (sessionCurrentUser pgInit)
        assertEqual "autocommit" False (sessionAutocommit pgInit)
        assertEqual "PG default FK checks" True (sessionForeignKeyChecks pgInit)
        assertEqual "SQLite default FK checks" False (sessionForeignKeyChecks sqInit)

opaqueTriggerTests :: TestTree
opaqueTriggerTests =
    testGroup
        "opaque trigger-body contract"
        [ testCase "MySQL-family reports exact UTF-8 raw regions, not body validation" do
            forM_ [MySQL, MariaDB] \dialect ->
                forM_ [encodeUtf8 "'触发'", ","] \payload -> do
                    let prefix = encodeUtf8 "SELECT '前';\nDELIMITER //\nCREATE TRIGGER tr AFTER INSERT ON t FOR EACH ROW\n"
                        body = "BEGIN\n  IF NEW.v > 0 THEN INSERT INTO log VALUES (" <> payload <> "); END IF;\nEND"
                        sql = prefix <> body <> "//\nDELIMITER ;\nSELECT 2;"
                        start = BS.length prefix
                        end = start + BS.length body
                        region = AST.OpaqueBody (ByteSpan start end) AST.OpaqueTriggerBody
                    strict <- expectRight (parseScript (dialectProfile dialect) sql)
                    case parsedScriptStatements strict of
                        [_, tr, _] -> do
                            action <- triggerAction tr
                            assertEqual "raw AST action" (AST.TriggerRawBody region) action
                            assertEqual
                                "raw body excludes terminator and preserves bytes"
                                (Just body)
                                (sliceSpan (AST.opaqueBodySpan region) sql)
                            validateStatementInvariants sql tr
                        other -> assertFailure (show other)
                    parsed <- expectRight (parseFrontend (defaultParseOptions dialect) sql)
                    assertEqual
                        "all outer statements recognized"
                        (replicate 3 Nothing)
                        (map unitParseError (parsedUnits parsed))
                    assertEqual "only body reported" [[], [region], []] (map unitOpaqueRegions (parsedUnits parsed))
                    spanOnly <- expectRight (parseFrontend (spanOnlyOptions dialect) sql)
                    assertEqual
                        "reports without semantic facts"
                        [[], [region], []]
                        (map unitOpaqueRegions (parsedUnits spanOnly))
                    dump <- dumpStatements dialect parsed
                    let jsonRegion = object ["kind" .= ("OpaqueTriggerBody" :: Text), "start" .= start, "end" .= end]
                        jsonEmpty = Array V.empty
                    assertEqual
                        "raw marker on an otherwise successful unit"
                        [Just jsonEmpty, Just (Array (V.singleton jsonRegion)), Just jsonEmpty]
                        (map (KeyMap.lookup "opaque_regions") dump)
                    assertEqual
                        "does not re-label raw text as a parse error"
                        (replicate 3 (Just Null))
                        (map (KeyMap.lookup "parse_error") dump)
        , testCase "outer invalid, incomplete, and unsupported do not yield a raw body" do
            let prefix = encodeUtf8 "SELECT '前'; CREATE TRIGGER tr BEFORE "
                control tailSql = prefix <> tailSql
                cases =
                    [
                        ( control "SELECT ON t FOR EACH ROW SET @v = 1; SELECT 2;"
                        , (ParseUnexpectedToken, ByteSpan 39 45)
                        , Just "SELECT"
                        )
                    ,
                        ( control "INSERT ON t FOR EACH ROW EXECUTE FUNCTION f(); SELECT 2;"
                        , (ParseUnsupported, ByteSpan 64 71)
                        , Just "EXECUTE"
                        )
                    , (control "INSERT ON t FOR EACH ROW;", (ParseUnexpectedEnd, ByteSpan 63 63), Nothing)
                    ]
            forM_ cases \(sql, (kind, sp@(ByteSpan start end)), token) -> do
                strictError <- case parseScript (dialectProfile MariaDB) sql of
                    Left err -> pure err
                    Right ok -> assertFailure (show ok)
                assertEqual
                    "first classified failure"
                    (kind, sp)
                    (parseErrorKind strictError, parseErrorSpan strictError)
                forM_ token \expected ->
                    assertEqual "exact diagnostic token" (Just expected) (sliceSpan sp sql)
                parsed <- expectRight (parseFrontend (defaultParseOptions MariaDB) sql)
                assertEqual
                    "only report the error from strict parse"
                    [strictError]
                    [err | u <- parsedUnits parsed, Just err <- [unitParseError u]]
                assertBool "no pilot regions on any unit" (all (null . unitOpaqueRegions) (parsedUnits parsed))
                dump <- dumpStatements MariaDB parsed
                case dump of
                    _ : bad : _ -> do
                        assertEqual
                            "invalid outer syntax has no opaque region"
                            (Just (Array V.empty))
                            (KeyMap.lookup "opaque_regions" bad)
                        case KeyMap.lookup "parse_error" bad of
                            Just (Object err) -> do
                                assertEqual "CLI diagnostic byte start" (Just (toJSON start)) (KeyMap.lookup "start" err)
                                assertEqual "CLI diagnostic byte end" (Just (toJSON end)) (KeyMap.lookup "end" err)
                            other -> assertFailure (show other)
                    other -> assertFailure (show other)
        , testCase "MySQL-family trigger order and definer precede the exact opaque bytes" do
            forM_ [MySQL, MariaDB] \dialect ->
                forM_ [("FOLLOWS", AST.MySQLTriggerFollows), ("PRECEDES", AST.MySQLTriggerPrecedes)] \(order, ctor) -> do
                    let definer = "DEFINER = CURRENT_USER()"
                        anchor = encodeUtf8 "`前序`"
                        header =
                            "CREATE " <> definer <> " TRIGGER IF NOT EXISTS tr AFTER INSERT ON t FOR EACH ROW "
                        prefix = encodeUtf8 "SELECT '前';\nDELIMITER //\n" <> header <> order <> " " <> anchor <> " /* gap */\n"
                        body = encodeUtf8 "BEGIN INSERT INTO log VALUES('后'); END"
                        sql = prefix <> body <> "//\nDELIMITER ;\nSELECT 2;"
                        start = BS.length prefix
                        end = start + BS.length body
                        region = AST.OpaqueBody (ByteSpan start end) AST.OpaqueTriggerBody
                    parsed <- expectRight (parseScript (dialectProfile dialect) sql)
                    case parsedScriptStatements parsed of
                        [_, located@(L _ (AST.StatementCreate (L _ stmt))), _]
                            | L objSpan (AST.CreateTriggerObject tr) <- AST.createObject stmt
                            , Just opts <- AST.createTriggerMySQLOptions tr
                            , Just (L orderSpan orderNode) <- AST.mysqlTriggerOrder opts
                            , Just definerSpan <- AST.mysqlTriggerCurrentUser opts -> do
                                validateStatementInvariants sql located
                                assertEqual "standalone header metadata" True (AST.createTriggerIfNotExists tr)
                                assertEqual "written definer" (Just definer) (sliceSpan definerSpan sql)
                                assertEqual "located object starts at definer" (spanStart definerSpan) (spanStart objSpan)
                                let name = case orderNode of
                                        AST.MySQLTriggerFollows target -> target
                                        AST.MySQLTriggerPrecedes target -> target
                                assertEqual "direction" (ctor name) orderNode
                                assertEqual "order clause span" (Just (order <> " " <> anchor)) (sliceSpan orderSpan sql)
                                assertEqual "quoted target bytes" (Just anchor) (sliceSpan (locSpan name) sql)
                                assertEqual "opaque action begins at BEGIN" (AST.TriggerRawBody region) (AST.createTriggerAction tr)
                        other -> assertFailure (show other)
                    units <- expectRight (parseFrontend (spanOnlyOptions dialect) sql)
                    assertEqual "raw body only" [[], [region], []] (map unitOpaqueRegions (parsedUnits units))
                    dump <- dumpStatements dialect units
                    let expected = object ["kind" .= ("OpaqueTriggerBody" :: Text), "start" .= start, "end" .= end]
                    assertEqual
                        "facts JSON retains body boundary"
                        [Just (Array V.empty), Just (Array (V.singleton expected)), Just (Array V.empty)]
                        (map (KeyMap.lookup "opaque_regions") dump)
        , testCase "MySQL-family trigger names do not open compound blocks in the splitter" do
            forM_ [MySQL, MariaDB] \dialect ->
                forM_
                    [ ("begin", "SET @x=2")
                    , ("begin", "BEGIN SET @x=2; SET @y=3; END")
                    , ("`SET`", "b: BEGIN SET @x=2; SET @y=3; END")
                    ]
                    \(anchor, body) -> do
                        let prefix =
                                "CREATE TRIGGER "
                                    <> anchor
                                    <> " AFTER INSERT ON t FOR EACH ROW SET @x=1; "
                                    <> "CREATE DEFINER=CURRENT_USER TRIGGER other AFTER INSERT ON t FOR EACH ROW FOLLOWS "
                                    <> anchor
                                    <> " "
                            sql = prefix <> body <> "; SELECT 2;"
                            start = BS.length prefix
                            end = start + BS.length body
                            region = AST.OpaqueBody (ByteSpan start end) AST.OpaqueTriggerBody
                        parsed <- expectRight (parseFrontend (spanOnlyOptions dialect) sql)
                        assertEqual
                            "both triggers and the trailing SELECT"
                            (replicate 3 Nothing)
                            (map unitParseError (parsedUnits parsed))
                        assertEqual
                            "only the intended body is opaque"
                            [region]
                            (concatMap unitOpaqueRegions (take 1 (drop 1 (parsedUnits parsed))))
        , testCase "MySQL-family trigger header errors never fabricate a raw body" do
            let prefix = encodeUtf8 "SELECT '前'; CREATE TRIGGER tr "
                complete = "AFTER INSERT ON t FOR EACH ROW "
                cases eventError =
                    [ ("INSERT ON t FOR EACH ROW SET @x=1", ParseUnexpectedToken, Just "INSERT")
                    , ("AFTER INSERT ON t FOR ROW SET @x=1", ParseUnexpectedToken, Just "ROW")
                    , (complete <> "FOLLOWS first_tr", ParseUnexpectedEnd, Nothing)
                    , (complete <> "PRECEDES first_tr /*comment only*/", ParseUnexpectedEnd, Nothing)
                    , (complete <> "FOLLOWS SET @x=1", ParseUnexpectedToken, Just "SET")
                    , (complete <> "FOLLOWS db.first_tr SET @x=1", ParseUnexpectedToken, Just ".")
                    , (complete <> "FOLLOWS first_tr PRECEDES other_tr SET @x=1", ParseUnexpectedToken, Just "PRECEDES")
                    , ("AFTER UPDATE OF v ON t FOR EACH ROW SET @x=1", eventError, Just "OF")
                    , ("AFTER INSERT OR UPDATE ON t FOR EACH ROW SET @x=1", eventError, Just "OR")
                    ]
            forM_ [(MySQL, ParseUnexpectedToken), (MariaDB, ParseUnsupported)] \(dialect, eventError) ->
                forM_ (cases eventError) \(suffix, kind, token) -> do
                    let sql = prefix <> suffix <> "; SELECT 2;"
                    parsed <- expectRight (parseFrontend (spanOnlyOptions dialect) sql)
                    case parsedUnits parsed of
                        [firstUnit, tr, lastUnit]
                            | Just err <- unitParseError tr -> do
                                assertEqual "classification at selected production" kind (parseErrorKind err)
                                case token of
                                    Just bytes -> assertEqual "error token bytes" (Just bytes) (sliceSpan (parseErrorSpan err) sql)
                                    Nothing -> do
                                        let Span _ point = stmtSpan (unitStatement tr)
                                        assertEqual "empty body span at the unit end" (ByteSpan point point) (parseErrorSpan err)
                                assertEqual "no opaque region on failure" [] (unitOpaqueRegions tr)
                                assertEqual
                                    "neighboring units recover"
                                    [Nothing, Nothing]
                                    (map unitParseError [firstUnit, lastUnit])
                        other -> assertFailure ("expected a classified trigger error: " <> show other)
        , testCase "PostgreSQL trigger is a typed invocation, not a raw body" do
            let sql = "CREATE TRIGGER tr AFTER INSERT ON t EXECUTE FUNCTION audit(1);"
            strict <- expectRight (parseScript (dialectProfile PostgreSQL) sql)
            case parsedScriptStatements strict of
                [tr] ->
                    triggerAction tr >>= \case
                        AST.TriggerInvoke (L nameSpan _) [L argSpan _] -> do
                            assertEqual "typed function name" (Just "audit") (sliceSpan nameSpan sql)
                            assertEqual "typed invocation argument" (Just "1") (sliceSpan argSpan sql)
                        other -> assertFailure (show other)
                other -> assertFailure (show other)
            parsed <- expectRight (parseFrontend (defaultParseOptions PostgreSQL) sql)
            assertEqual "no parse error" [Nothing] (map unitParseError (parsedUnits parsed))
            dump <- dumpStatements PostgreSQL parsed
            assertEqual
                "no fabricated opaque region"
                [Just (Array V.empty)]
                (map (KeyMap.lookup "opaque_regions") dump)
        , testCase "procedural trigger keeps the existing firing-time dependency barrier" do
            let prefix =
                    "CREATE TABLE t(v INT);\nCREATE TABLE log(v INT);\nDELIMITER //\n"
                        <> "CREATE TRIGGER tr AFTER INSERT ON t FOR EACH ROW "
                        <> "BEGIN IF NEW.v > 0 THEN INSERT INTO log VALUES (NEW.v); END IF; END//\nDELIMITER ;\n"
                options = defaultParseOptions MariaDB
                graph parsed = analyzeStatements (parsedInitialSession parsed) (parsedUnits parsed)
            defined <- expectRight (parseFrontend options (prefix <> "SELECT v FROM log;"))
            assertBool "definition is not execution" (not (graphHasGlobalBarrier (graph defined)))
            fired <-
                expectRight (parseFrontend options (prefix <> "INSERT INTO t VALUES (3);\nSELECT v FROM log;"))
            assertEqual "all statements parse" (replicate 5 Nothing) (map unitParseError (parsedUnits fired))
            let firedGraph = graph fired
            assertBool "firing of an unmodeled trigger still fences globally" (graphHasGlobalBarrier firedGraph)
            assertEqual
                "backward slice retains trigger, producer and observer"
                (Set.fromList (map StatementId [1 .. 5]))
                (backwardSlice (StatementId 5) firedGraph)
        ]
    where
        dumpStatements dialect parsed = case factDumpJson dialect parsed of
            Object top
                | Just (Array values) <- KeyMap.lookup "statements" top ->
                    traverse (\case Object slot -> pure slot; other -> assertFailure (show other)) (V.toList values)
            other -> assertFailure (show other)
        triggerAction (L _ (AST.StatementCreate (L _ stmt)))
            | AST.CreateTriggerObject tr <- locValue (AST.createObject stmt) =
                pure (AST.createTriggerAction tr)
        triggerAction other = assertFailure (show other)

pipelineBehaviorTests :: TestTree
pipelineBehaviorTests =
    testGroup
        "parseFrontend"
        [ testCase "rejects invalid UTF-8 with ParserInvalidUtf8" do
            case parseFrontend (defaultParseOptions SQLite) (BS.pack [0xff, 0xfe]) of
                Left (ParserError ParserInvalidUtf8 _) -> pure ()
                other -> assertFailure ("expected ParserInvalidUtf8, got " <> show other)
        , testCase "Grammar context transitions follow the ordered parser" do
            let sql =
                    "SELECT 1; SET GLOBAL sql_mode='PIPES_AS_CONCAT'; SET sql_mode=''; "
                        <> "SET sql_mode=@m; SELECT 1 || 0; CALL p(); SELECT FROM; "
                        <> "SET sql_mode='PIPES_AS_CONCAT'; SELECT 1 + 2 || 3;"
            forM_ [MySQL, MariaDB] \dialect -> do
                parsed <- expectRight (parseFrontend (defaultParseOptions dialect) sql)
                assertEqual
                    "known or unknown transitions, even when setting the default mode"
                    [False, False, True, True, True, True, True, True, False]
                    (map unitChangesGrammarContext (parsedUnits parsed))
            forM_ [PostgreSQL, SQLite, DuckDB, ClickHouse] \dialect -> do
                parsed <- expectRight (parseFrontend (defaultParseOptions dialect) "SELECT 1; SELECT FROM;")
                assertEqual
                    "no session-dependent grammar"
                    [False, False]
                    (map unitChangesGrammarContext (parsedUnits parsed))
        , testCase "isolates middle parse errors and lexical-error suffixes with exact spans" do
            let sql = "SELECT 1; SELECT FROM; SELECT 'unterminated"
            parsed <- expectRight (parseFrontend (defaultParseOptions SQLite) sql)
            let units = parsedUnits parsed
            case units of
                [u1, u2, u3] -> do
                    assertEqual
                        "unit ids"
                        [StatementId 1, StatementId 2, StatementId 3]
                        (map (stmtId . unitStatement) units)
                    assertEqual "unit 1 raw" "SELECT 1" (stmtRaw (unitStatement u1))
                    assertEqual "unit 2 raw" "SELECT FROM" (stmtRaw (unitStatement u2))
                    assertEqual "unit 3 raw" "SELECT 'unterminated" (stmtRaw (unitStatement u3))
                    assertBool "unit 1 parsed" (isNothing (unitParseError u1) && isJust (unitFacts u1))
                    assertBool "unit 2 parse error" (isJust (unitParseError u2) && isNothing (unitFacts u2))
                    assertBool "unit 3 lex error" (isJust (unitParseError u3) && isNothing (unitFacts u3))
                    assertEqual
                        "lexical error kind and opening byte"
                        (Just (ParseLexicalError, ByteSpan 30 30))
                        ((\e -> (parseErrorKind e, parseErrorSpan e)) <$> unitParseError u3)
                    -- Lexical error anywhere disables cannotProduceResult script-wide.
                    assertEqual
                        "cannotProduceResult disabled on lex error"
                        [False, False, False]
                        (map unitCannotProduceResult units)
                _ -> assertFailure ("expected 3 units, got " <> show (length units))
        , testCase "committed INTERVAL errors keep their UTF-8 byte span through recovery and dump-facts" do
            forM_
                [ ("SELECT '前'; SELECT INTERVAL '1' DAY TO 7; SELECT 3;", 41, "7")
                , ("SELECT '前'; SELECT INTERVAL(2+1) '1'; SELECT 3;", 31, "+")
                ]
                $ \(input, startByte, token) -> do
                    let sql = encodeUtf8 input
                    firstFailure <- case parseScript (dialectProfile PostgreSQL) sql of
                        Left err -> pure err
                        Right ok -> assertFailure (show ok)
                    assertEqual
                        "first production error remains at the invalid token"
                        (ParseUnexpectedToken, ByteSpan startByte (startByte + 1))
                        (parseErrorKind firstFailure, parseErrorSpan firstFailure)
                    assertEqual "exact UTF-8 source bytes" token (BS.take 1 (BS.drop startByte sql))
                    parsed <- expectRight (parseFrontend (defaultParseOptions PostgreSQL) sql)
                    let units = parsedUnits parsed
                    assertEqual
                        "other units survive"
                        [Nothing, Just firstFailure, Nothing]
                        (map unitParseError units)
                    assertEqual
                        "the error has no structural facts"
                        [True, False, True]
                        (map (isJust . unitFacts) units)
                    case factDumpJson PostgreSQL parsed of
                        Object top
                            | Just (Array xs) <- KeyMap.lookup "statements" top
                            , [Object first, Object bad, Object lastUnit] <- V.toList xs -> do
                                assertEqual
                                    "accepted units have no diagnostic"
                                    [Just Null, Just Null]
                                    (map (KeyMap.lookup "parse_error") [first, lastUnit])
                                assertEqual
                                    "CLI facts retain the same classified first failure"
                                    ( Just
                                        ( object
                                            [ "kind" .= ("unexpected_token" :: Text)
                                            , "start" .= startByte
                                            , "end" .= (startByte + 1)
                                            , "message" .= parseErrorMessage firstFailure
                                            ]
                                        )
                                    )
                                    (KeyMap.lookup "parse_error" bad)
                        other -> assertFailure (show other)
        , testCase "DuckDB INTERVAL rejects only the directly enclosed query after a UTF-8 prefix" do
            let sql = encodeUtf8 "SELECT '前'; SELECT INTERVAL (SELECT 1) DAY; SELECT INTERVAL ((SELECT 1)) DAY;"
            units <- parsedUnits <$> expectRight (parseFrontend (defaultParseOptions DuckDB) sql)
            assertEqual
                "direct SELECT keyword span; the double-parenthesized scalar query survives"
                [Nothing, Just (ParseUnexpectedToken, ByteSpan 31 37), Nothing]
                (map (fmap (\e -> (parseErrorKind e, parseErrorSpan e)) . unitParseError) units)
            assertEqual "the diagnostic covers SELECT bytes" "SELECT" (BS.take 6 (BS.drop 31 sql))
        , testCase "recovery does not collapse identified unsupported syntax into invalid syntax" do
            let sql = "SELECT * FROM t FOR SYSTEM_TIME ALL; SELECT 1;"
            units <- parsedUnits <$> expectRight (parseFrontend (defaultParseOptions PostgreSQL) sql)
            assertEqual
                "explicit unsupported followed by a valid statement"
                [Just ParseUnsupported, Nothing]
                (map (fmap parseErrorKind . unitParseError) units)
        , testCase "PostgreSQL binds writable CTEs to the command, not every nested WITH" do
            let opts = (defaultParseOptions PostgreSQL) {parseColumnBundles = True, parseSyntaxEdits = True}
                cte = "WITH moved AS (DELETE FROM t RETURNING id) "
                query = cte <> "SELECT * FROM moved"
            forM_
                [ query
                , "((" <> query <> ")) ORDER BY 1"
                , cte <> "(SELECT * FROM moved) UNION ALL SELECT 2"
                , cte <> "INSERT INTO u SELECT * FROM (SELECT * FROM moved) q"
                , cte <> "SELECT * FROM (WITH moved AS (SELECT 1) SELECT * FROM moved) q"
                , "WITH p AS (WITH r AS (SELECT 1) DELETE FROM t RETURNING id) SELECT * FROM p"
                , "CREATE TABLE v AS " <> query
                , "EXPLAIN " <> query
                , "PREPARE p AS " <> query
                ]
                \sql -> do
                    units <- parsedUnits <$> expectRight (parseFrontend opts sql)
                    assertEqual (show sql) [Nothing] (map unitParseError units)
                    assertBool "analyzed" (all (isJust . unitFacts) units)
            forM_
                [ "INSERT INTO u " <> query
                , "SELECT * FROM (" <> query <> ") q"
                , "(" <> query <> ") UNION ALL SELECT 2"
                , "SELECT 2 UNION ALL (" <> query <> ")"
                , "WITH p AS (" <> query <> ") SELECT * FROM p"
                , "WITH p AS (" <> cte <> "INSERT INTO u SELECT * FROM moved) SELECT 1"
                , "CREATE VIEW v AS " <> query
                , "CREATE MATERIALIZED VIEW v AS " <> query
                , "SELECT (WITH r AS (SELECT 1), moved AS (UPDATE t SET id=2 RETURNING id) SELECT id FROM moved)"
                ]
                \sql -> do
                    units <- parsedUnits <$> expectRight (parseFrontend opts sql)
                    case units of
                        [unit] | Just err <- unitParseError unit -> do
                            assertEqual "binding restriction" ParseUnsupported (parseErrorKind err)
                            assertEqual "offending CTE" (Just "moved") (sliceSpan (parseErrorSpan err) sql)
                            assertEqual "no invented facts or edits" Nothing (unitFacts unit)
                        other -> assertFailure (show (sql, other))
        , testCase "PostgreSQL binding is distinct from syntax and preserves UTF-8 unit spans" do
            let sql =
                    encodeUtf8
                        "SELECT '前'; SELECT (WITH \"移出\" AS (DELETE FROM t RETURNING id) SELECT * FROM \"移出\"); SELECT 1;"
                syntax = (defaultParseOptions PostgreSQL) {parseSyntaxOnly = True}
            syntaxUnits <- parsedUnits <$> expectRight (parseFrontend syntax sql)
            assertEqual "the grammar still parses" (replicate 3 Nothing) (map unitParseError syntaxUnits)
            units <- parsedUnits <$> expectRight (parseFrontend syntax {parseColumnIR = True} sql)
            assertEqual "only the invalid unit is opaque" [True, False, True] (map (isJust . unitFacts) units)
            assertEqual
                "absolute CTE name"
                [Just (encodeUtf8 "\"移出\"")]
                [sliceSpan (parseErrorSpan e) sql | u <- units, Just e <- [unitParseError u]]
        , testCase "CTAS population and execution of modifying CTEs are separate decisions" do
            let script dialect source population = do
                    let sql =
                            "CREATE TABLE u(x INT); INSERT INTO u VALUES (9); CREATE TABLE y AS "
                                <> source
                                <> population
                                <> "; SELECT sum(x) FROM u;"
                    parsed <- expectRight (parseFrontend (defaultParseOptions dialect) sql)
                    let graph = analyzeStatements (parsedInitialSession parsed) (parsedUnits parsed)
                    case parsedUnits parsed of
                        [_, _, unit, _] -> pure (unit, backwardSlice (StatementId 4) graph)
                        other -> assertFailure (show other)
            forM_ ["INSERT INTO u VALUES (7)", "UPDATE u SET x=7", "DELETE FROM u"] \verb ->
                forM_ [DuckDB, PostgreSQL] \dialect ->
                    forM_ [" WITH NO DATA", " WITH DATA"] \population -> do
                        let source = "WITH i AS (" <> verb <> " RETURNING x) SELECT 1 AS unused"
                            executes = dialect == DuckDB || population == " WITH DATA"
                        (unit, kept) <- script dialect source population
                        case unitFacts unit of
                            Nothing -> assertFailure (show (unitParseError unit))
                            Just f -> do
                                let writes = [Core.nameRefName (Core.dataWriteTarget w) | Core.WriteDataOp w <- factOps (factSemantics f)]
                                assertEqual (show (source, dialect, population)) [Name [Ident "u"] | executes] writes
                                assertEqual "keep the write for the later read" executes (Set.member (StatementId 3) kept)
            (readOnly, _) <- script DuckDB "WITH r AS (SELECT x FROM u) SELECT * FROM r" " WITH NO DATA"
            assertEqual
                "a read-only source only binds schema"
                [Core.ReadSchema]
                [ Core.readMode r
                | Just f <- [unitFacts readOnly]
                , Core.DefineTableOp def <- factOps (factSemantics f)
                , r <- Core.tableSources def
                ]
            (invalid, _) <-
                script
                    DuckDB
                    "SELECT * FROM (WITH i AS (DELETE FROM u RETURNING x) SELECT * FROM i) q"
                    " WITH NO DATA"
            assertEqual
                "a nested WITH does not own the write"
                (Just ParseUnsupported)
                (parseErrorKind <$> unitParseError invalid)
        , testCase "DuckDB COPY CTEs read their own inputs and fence file writes even without a consumer" do
            let opts = (defaultParseOptions DuckDB) {parseColumnBundles = True, parseSyntaxEdits = True}
                copy = "WITH e AS (COPY t(a) TO 'out.csv') SELECT 1"
                prefix =
                    "CREATE TABLE t(a INT,b INT); INSERT INTO t VALUES (7,42); CREATE TABLE u(x INT,y INT); INSERT INTO u VALUES (1,2);"
                readsOf sem =
                    [ (Core.nameRefName (Core.readSource r), Core.readMode r, Core.readColumns r)
                    | Core.ReadOp r <- factOps sem
                    ]
            forM_
                [ copy
                , "WITH e AS (COPY (SELECT a FROM t) TO 'out.csv' (FORMAT CSV)) SELECT * FROM e"
                , "WITH e AS (COPY (WITH q AS (SELECT a FROM t) SELECT * FROM q) TO 'out.csv') SELECT * FROM e"
                , "WITH q AS (SELECT a FROM t), e AS (COPY q TO 'out.csv') SELECT * FROM e"
                , "WITH q AS (SELECT a FROM t), e AS (COPY (SELECT * FROM q) TO 'out.csv') SELECT * FROM e"
                , "EXPLAIN ANALYZE " <> copy
                ]
                \sql -> do
                    parsed <- expectRight (parseFrontend opts sql)
                    case parsedUnits parsed of
                        [u] | Just facts <- unitFacts u -> do
                            let sem = factSemantics facts
                            assertEqual (show sql) [(Name [Ident "t"], Core.ReadData, [Ident "a"])] (readsOf sem)
                            assertEqual
                                "may write outside the catalog"
                                [Core.ScopedBarrier Core.GlobalScope Core.ExternalCopyToBarrier Nothing]
                                (factBarriers sem)
                            assertEqual "no edit drops the export" [] (factEdits facts)
                        other -> assertFailure (show (sql, other))
            forM_ [copy, "EXPLAIN " <> copy, "PREPARE s AS " <> copy] \sql -> do
                syntax <- expectRight (parseFrontend opts {parseSyntaxOnly = True, parseColumnBundles = False} sql)
                assertEqual (show sql) [Just []] (map (fmap factEdits . unitFacts) (parsedUnits syntax))
            ctas <- expectRight (parseFrontend opts ("CREATE TABLE y AS " <> copy <> " WITH NO DATA"))
            assertEqual
                "WITH NO DATA still reads for COPY"
                [Core.ReadData]
                [ Core.readMode r
                | u <- parsedUnits ctas
                , Just f <- [unitFacts u]
                , Core.DefineTableOp def <- factOps (factSemantics f)
                , r <- Core.tableSources def
                ]
            explained <- expectRight (parseFrontend opts ("EXPLAIN " <> copy))
            assertEqual
                "plain EXPLAIN does not execute"
                [([], [(Name [Ident "t"], Core.ReadSchema, [Ident "a"])])]
                [ (factBarriers sem, readsOf sem)
                | u <- parsedUnits explained
                , Just f <- [unitFacts u]
                , let sem = factSemantics f
                ]
            script <- expectRight (parseFrontend opts (prefix <> copy <> "; SELECT x FROM u;"))
            let graph = analyzeStatements (parsedInitialSession script) (parsedUnits script)
                droppable =
                    [(targetTable col, targetColumn col) | col <- parsedColumns script, isNothing (targetBlocked col)]
            assertBool "global ordering barrier" (graphHasGlobalBarrier graph)
            assertBool
                "slice retains producer and file write"
                (Set.fromList (map StatementId [1, 2, 5]) `Set.isSubsetOf` backwardSlice (StatementId 6) graph)
            assertBool "exported table fenced" (all ((/= Name [Ident "t"]) . fst) droppable)
            assertBool "unrelated column still removable" ((Name [Ident "u"], Ident "y") `elem` droppable)
        , testCase "DuckDB COPY CTEs require a top-level nonrecursive owner and literal file destination" do
            let copy = "WITH e AS (COPY t TO 'out.csv') SELECT * FROM e"
                opaque dialect sql = do
                    parsed <- expectRight (parseFrontend (defaultParseOptions dialect) sql)
                    assertEqual
                        (show (dialect, sql))
                        [(True, Nothing)]
                        [(isJust (unitParseError u), unitFacts u) | u <- parsedUnits parsed]
            forM_ [PostgreSQL, SQLite, MySQL, MariaDB, ClickHouse] (`opaque` copy)
            forM_
                [ "WITH e AS (COPY t FROM 'in.csv') SELECT * FROM e"
                , "WITH e AS (COPY t TO (getvariable('path'))) SELECT * FROM e"
                , "WITH e AS (COPY t TO STDOUT) SELECT * FROM e"
                , "WITH RECURSIVE e AS (COPY t TO 'out.csv') SELECT * FROM e"
                , "WITH e AS (COPY t TO 'out.csv'), i AS (INSERT INTO u SELECT * FROM e RETURNING x) SELECT * FROM i"
                , "WITH i AS (INSERT INTO t VALUES (7) RETURNING a), e AS (COPY i TO 'out.csv') SELECT 1"
                , "WITH e AS (COPY (WITH i AS (INSERT INTO t VALUES (7) RETURNING a) SELECT * FROM i) TO 'out.csv') SELECT 1"
                , "WITH e AS (COPY (WITH i AS (UPDATE t SET a=7 RETURNING a) SELECT * FROM i) TO 'out.csv') SELECT 1"
                , "WITH e AS (COPY (WITH i AS (DELETE FROM t RETURNING a) SELECT * FROM i) TO 'out.csv') SELECT 1"
                , "SELECT * FROM (" <> copy <> ") q"
                , "INSERT INTO u " <> copy
                , "CREATE VIEW v AS " <> copy
                ]
                (opaque DuckDB)
        , testCase "respects spanOnly, syntaxOnly, and syntaxEdits flags" do
            let sql = encodeUtf8 "PRAGMA foreign_keys = ON; BEGIN; SELECT 1;"
            spanParsed <- expectRight (parseFrontend (spanOnlyOptions SQLite) sql)
            assertEqual
                "spanOnly omits facts"
                [Nothing, Nothing, Nothing]
                (map unitFacts (parsedUnits spanParsed))
            assertEqual
                "spanOnly still computes cannotProduceResult"
                [False, True, False]
                (map unitCannotProduceResult (parsedUnits spanParsed))

            let synOpts = (defaultParseOptions SQLite) {parseSyntaxOnly = True, parseSyntaxEdits = True}
            synParsed <- expectRight (parseFrontend synOpts sql)
            let synFacts = [factSemantics f | Just f <- map unitFacts (parsedUnits synParsed)]
            assertEqual
                "syntaxOnly skips semantic extraction"
                (replicate 3 Core.emptySemanticFacts)
                synFacts

            -- When columnIR is enabled, syntaxOnly is ignored and semantics are populated.
            let colOpts = synOpts {parseColumnIR = True}
            colParsed <- expectRight (parseFrontend colOpts sql)
            let colSessions = [factSession (factSemantics f) | Just f <- map unitFacts (parsedUnits colParsed)]
                colPreTx = [factPreTx (factSemantics f) | Just f <- map unitFacts (parsedUnits colParsed)]
            assertEqual
                "columnIR overrides syntaxOnly for PRAGMA"
                [[SetSqliteForeignKeys True], [], []]
                colSessions
            case colPreTx of
                [_, beginPreTx, _] ->
                    assertBool "columnIR overrides syntaxOnly for BEGIN" (not (null beginPreTx))
                _ -> assertFailure ("expected 3 statements, got " <> show (length colPreTx))
        , testCase "emits exact absolute spans for ClickHouse PREWHERE/SETTINGS and DuckDB QUALIFY" do
            let chSql = encodeUtf8 "SELECT '前置'; SELECT x FROM t PREWHERE /* c */ x > 0 SETTINGS max_threads = 1;"
                chOpts = (defaultParseOptions ClickHouse) {parseSyntaxEdits = True, parseSyntaxOnly = True}
            chParsed <- expectRight (parseFrontend chOpts chSql)
            let chEdits = concat [factEdits f | Just f <- map unitFacts (parsedUnits chParsed)]
                sliced =
                    [ ( parserEditLabel e
                      , BS.take (parserEditEnd e - parserEditStart e) (BS.drop (parserEditStart e) chSql)
                      )
                    | e <- chEdits
                    , parserEditCategory e == EditClause
                    ]
            assertEqual
                "ClickHouse clause edit spans"
                [ ("remove-prewhere", "PREWHERE /* c */ x > 0")
                , ("remove-settings", "SETTINGS max_threads = 1")
                ]
                sliced

            -- Without parseSyntaxEdits, no edits are emitted.
            chNoEdits <- expectRight (parseFrontend (defaultParseOptions ClickHouse) chSql)
            assertEqual
                "no edits when parseSyntaxEdits=False"
                []
                (concat [factEdits f | Just f <- map unitFacts (parsedUnits chNoEdits)])
        , testCase
            "classifies cannotProduceResult strictly including WITH+DML and isRoutineDDL for AGGREGATE"
            do
                let sql =
                        "CREATE TABLE t(x INT); CREATE TABLE c AS SELECT 1; INSERT INTO t VALUES (1); "
                            <> "INSERT INTO t VALUES (2) RETURNING x; WITH c AS (SELECT 1) INSERT INTO t VALUES (3); "
                            <> "UPDATE t SET x = 3; DELETE FROM t; "
                            <> "WITH c AS (SELECT 1) DELETE FROM t; BEGIN; COMMIT; SELECT 1;"
                parsed <- expectRight (parseFrontend (defaultParseOptions PostgreSQL) sql)
                assertEqual
                    "cannotProduceResult allowlist"
                    [True, False, True, False, False, True, True, False, True, True, False]
                    (map unitCannotProduceResult (parsedUnits parsed))
                attachParsed <-
                    expectRight
                        ( parseFrontend
                            (defaultParseOptions SQLite)
                            "ATTACH ':memory:' AS aux; DETACH aux; PRAGMA aux.table_info('t');"
                        )
                assertEqual
                    "ATTACH and DETACH cannot produce result sets"
                    [True, True, False]
                    (map unitCannotProduceResult (parsedUnits attachParsed))
                case parsedUnits parsed of
                    firstUnit : _ -> assertEqual "first unit span" (Span 0 21) (stmtSpan (unitStatement firstUnit))
                    [] -> assertFailure "expected non-empty units"
                aggStmts <-
                    expectRight
                        ( parseScript
                            (dialectProfile PostgreSQL)
                            "CREATE AGGREGATE count(int) (SFUNC = int4pl, STYPE = int); DROP AGGREGATE count;"
                        )
                assertEqual
                    "isRoutineDDL for CREATE/DROP AGGREGATE"
                    [True, True]
                    (map (isRoutineDDL . locValue) (parsedScriptStatements aggStmts))
        ]

expectRight :: (Show e) => Either e a -> IO a
expectRight = either (assertFailure . show) pure

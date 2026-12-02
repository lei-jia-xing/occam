-- | Shared parser assertion and fixture helpers for parser regression suites.
module ParserChecks.Support (
    parseStatements,
    parseSingle,
    parseSelect,
    singleSelectExpr,
    expectJust,
    expectRight,
    expectSelect,
    expectSelectSingleItemExpr,
    expectCreateObject,
    expectCreateTable,
    expectSingleFromRef,
    assertSlice,
    assertColumn,
    assertNumberLiteral,
) where

import Data.ByteString (ByteString)
import Occam.Frontend.Parser
import Occam.Frontend.Span (ByteSpan (..), Located (..), sliceSpan)
import Occam.Parser.Dialect (DialectProfile (..))
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure)

parseStatements :: DialectProfile -> ByteString -> IO [Located Statement]
parseStatements profile sql =
    case parseScript profile sql of
        Left err -> assertFailure ("unexpected parse error: " <> show err)
        Right (ParsedScript stmts) -> pure stmts

parseSingle :: DialectProfile -> ByteString -> IO (Located Statement)
parseSingle profile sql = do
    stmts <- parseStatements profile sql
    case stmts of
        [stmt] -> pure stmt
        _ -> assertFailure ("expected exactly one statement, got " <> show (length stmts))

expectJust :: String -> Maybe a -> IO a
expectJust msg = maybe (assertFailure msg) pure

expectRight :: (Show e) => String -> Either e a -> IO a
expectRight label = either (\err -> assertFailure (label <> ": " <> show err)) pure

expectSelect :: Located Statement -> IO SelectCore
expectSelect stmt = case stmt of
    L _ (StatementQuery query) ->
        case locValue (queryBody (locValue query)) of
            QueryBodySelect core -> pure core
            other -> assertFailure ("expected a SELECT query body, got " <> show other)
    other -> assertFailure ("expected a query statement, got " <> show other)

expectSelectSingleItemExpr :: Located Statement -> IO (Located Expr)
expectSelectSingleItemExpr stmt = do
    core <- expectSelect stmt
    case selectItems core of
        [item] -> pure (selectItemExpr (locValue item))
        items -> assertFailure ("expected one projection item, got " <> show (length items))

expectCreateObject :: Located Statement -> IO CreateObject
expectCreateObject stmt = case locValue stmt of
    StatementCreate create -> pure (locValue (createObject (locValue create)))
    other -> assertFailure ("expected a CREATE statement, got " <> show other)

expectCreateTable :: Located Statement -> IO CreateTable
expectCreateTable stmt =
    expectCreateObject stmt >>= \case
        CreateTableObject table -> pure table
        other -> assertFailure ("expected CREATE TABLE, got " <> show other)

expectSingleFromRef :: SelectCore -> IO TableRef
expectSingleFromRef core = case selectFrom core of
    Just (FromClause [L _ tableRef]) -> pure tableRef
    other -> assertFailure ("expected one FROM item, got " <> show other)

parseSelect :: DialectProfile -> ByteString -> IO SelectCore
parseSelect profile sql = parseSingle profile sql >>= expectSelect

singleSelectExpr :: DialectProfile -> ByteString -> IO (Located Expr)
singleSelectExpr profile sql = parseSingle profile sql >>= expectSelectSingleItemExpr

assertSlice :: ByteString -> ByteSpan -> ByteString -> Assertion
assertSlice sql sp expected =
    case sliceSpan sp sql of
        Just actual -> assertEqual ("slice at " <> show sp) expected actual
        Nothing -> assertFailure ("span " <> show sp <> " is not valid for the input")

assertColumn :: ByteString -> Located Expr -> Assertion
assertColumn expected expr =
    case locValue expr of
        ExprColumn (L _ (Name [L _ part])) ->
            assertEqual "column name" expected (namePartRaw part)
        other -> assertFailure ("expected column " <> show expected <> ", got " <> show other)

assertNumberLiteral :: ByteString -> Located Expr -> Assertion
assertNumberLiteral expected expr =
    case locValue expr of
        ExprLiteral (Literal LitNumber raw) -> assertEqual "number literal" expected raw
        other -> assertFailure ("expected number literal " <> show expected <> ", got " <> show other)

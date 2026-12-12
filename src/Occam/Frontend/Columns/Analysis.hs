{- | Per-unit intermediate column geometry, whole-row star projection, and
unknown-source recovery from 'StatementUnit' and source bytes.
-}
module Occam.Frontend.Columns.Analysis (
    PreParsedUnit (..),
    CreateColumns (..),
    InsertList (..),
    InsertShape (..),
    InsertColumns (..),
    ProjectionColumns (..),
    ColumnUnit (..),
    emptyColumnUnit,
    collectReads,
    analyzeColumnUnitWith,
) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isAsciiUpper, toLower)
import Data.Foldable (toList)
import Data.List (mapAccumL)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core
import Occam.Core.Types qualified as Core
import Occam.Facts (
    ParserEdit (..),
    ParserEditCategory (..),
    StatementFacts (..),
    StatementUnit (..),
 )
import Occam.Frontend.AST.DDL qualified as AST
import Occam.Frontend.AST.DML qualified as AST
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Columns.Edits (
    TokenTable,
    buildTokenTable,
    columnDefSpans,
    commaDeleteSpans,
    insertListItemSpans,
    isInsertTainted,
    valuesItemSpans,
 )
import Occam.Frontend.Context (
    IdentifierClass (..),
    IdentifierRules,
    canonicalIdentWith,
    identifierRulesFor,
    namePartsWith,
    relationFromParts,
    unquoteNamePart,
    unwrapExplainAnalyze,
 )
import Occam.Frontend.Lexer (
    SpannedToken,
    Token (..),
    WordToken (..),
    asciiEqCI,
    isTriviaToken,
    lexSQLStrict,
 )
import Occam.Frontend.Parser (parseUnit)
import Occam.Frontend.Semantics.Expr (queryHasNestedQualifiedStar)
import Occam.Frontend.Span (ByteSpan (..), Located (..), sliceSpan)
import Occam.Frontend.Splitter (SplitUnit (..), splitSQL)
import Occam.Parser.Dialect (
    DialectProfile (..),
    ProjectionProfile (..),
    clickhouseProfile,
    duckdbProfile,
    mariadbProfile,
    mysqlProfile,
    postgresqlProfile,
    sqliteProfile,
 )
import Occam.Parser.Types (defaultServerConfig)

-- | One @CREATE TABLE@ column list in definition order with optional deletion spans.
newtype CreateColumns = CreateColumns
    { createColumns :: [(Core.Ident, Maybe (Int, Int))]
    -- ^ Definition order and optional deletion span for each column.
    }
    deriving (Eq, Show)

-- | Shape of an @INSERT@ statement's data source.
data InsertShape
    = -- | Explicit row values with recoverable positional geometry.
      ShapePlainValues
    | -- | An INSERT query source, with no direct VALUES positions.
      ShapeSelectSource
    | -- | A source that writes no explicit row values.
      ShapeNeutral
    | -- | A source or statement shape that cannot be mapped safely.
      ShapeExotic
    deriving (Eq, Show)

-- | Explicit INSERT target-column order and each resolved column's position.
data InsertList = InsertList
    { insertListWidth :: !Int
    -- ^ Number of columns in the explicit list.
    , insertListColumns :: !(Map Core.Ident (Maybe (Int, Maybe (Int, Int))))
    -- ^ Normalized names map to position and deletion span; a missing position signals duplicate ambiguity.
    }
    deriving (Eq, Show)

type ProjectionRow = Vector (Maybe (Int, Int))

-- | Equal-width output lists, optionally with a declaration of their names.
data ProjectionColumns = ProjectionColumns
    { projectionName :: !Core.Name
    , projectionAliases :: !(Maybe (Vector (Core.Ident, Maybe (Int, Int))))
    , projectionRows :: ![ProjectionRow]
    }
    deriving (Eq, Show)

-- | One @INSERT@ statement's column geometry.
data InsertColumns = InsertColumns
    { insertTarget :: !(Maybe Core.NameRef)
    -- ^ Semantically resolved target relation, when available.
    , insertExplicit :: !(Maybe InsertList)
    -- ^ Explicit target list and source spans, if written.
    , insertRows :: ![ProjectionRow]
    -- ^ Deletion spans by output position, in VALUES rows or SELECT branches.
    , insertRowWidth :: !(Maybe Int)
    -- ^ Width when every recovered row has the same arity.
    , insertShape :: !InsertShape
    -- ^ Source form used to decide whether values can be aligned.
    }
    deriving (Eq, Show)

-- | Per-unit intermediate column data consumed by 'Occam.Frontend.Columns.Assemble'.
data ColumnUnit = ColumnUnit
    { cuCreates :: ![CreateColumns]
    -- ^ Recovered CREATE TABLE definitions in statement order.
    , cuInserts :: ![InsertColumns]
    -- ^ Recovered INSERT target and row geometry.
    , cuStars :: ![Core.NameRef]
    -- ^ Resolved relations whose columns are projected by a star.
    , cuUnknownSource :: !Bool
    -- ^ Star projection contains a source that could not be resolved.
    , cuProjections :: ![ProjectionColumns]
    -- ^ Local arity-locked projection lists, in source order.
    }
    deriving (Eq, Show)

-- | Empty 'ColumnUnit'.
emptyColumnUnit :: ColumnUnit
emptyColumnUnit = ColumnUnit [] [] [] False []

-- | Every read of a base table in one unit's semantic ops.
collectReads :: Core.SemanticFacts -> [Core.ReadFact]
collectReads facts = concatMap opReads (Core.factOps facts)
    where
        opReads = \case
            Core.ReadOp r -> [r]
            Core.WriteDataOp w -> Core.dataWriteReads w
            Core.PurgeMariaDBHistoryOp _ cutoffReads -> cutoffReads
            Core.DefineTableOp t -> Core.tableSources t ++ Core.tableLikeReads t
            Core.DefineViewOp v -> Core.viewSources v
            Core.DefineTriggerOp tr ->
                Core.triggerWhenReads tr ++ case Core.triggerBody tr of
                    Core.TriggerInline effects -> [r | Core.TriggerRead r <- effects]
                    _ -> []
            _ -> []

-- | Pre-parsed AST and token stream supplied by the pipeline to avoid re-parsing.
data PreParsedUnit = PreParsedUnit
    { ppProfile :: !DialectProfile
    -- ^ Dialect profile used to parse the statement.
    , ppRules :: !IdentifierRules
    -- ^ Identifier normalization rules for that dialect.
    , ppTokens :: !(Vector SpannedToken)
    -- ^ Original token stream with exact byte spans.
    , ppHasPositionalJoin :: !Bool
    -- ^ Shared AST edit-plan marker; a positional input need not read a physical table.
    , ppAst :: !AST.Statement
    -- ^ Parsed AST reused by column recovery.
    }

-- | Reconstruct 'ColumnUnit', reusing a pre-parsed AST/token stream when available.
analyzeColumnUnitWith :: Maybe PreParsedUnit -> ByteString -> StatementUnit -> ColumnUnit
analyzeColumnUnitWith mPreParsed source unit =
    maybe emptyColumnUnit (analyzeFacts mPreParsed source unit) (unitFacts unit)

analyzeFacts :: Maybe PreParsedUnit -> ByteString -> StatementUnit -> StatementFacts -> ColumnUnit
analyzeFacts mPreParsed source unit facts =
    ColumnUnit
        { cuCreates = recoverCreates source tableDefs createDefEdits parsed
        , cuInserts = inserts
        , cuStars = stars
        , cuUnknownSource = unknownSource
        , cuProjections = case mPreParsed of
            Just pp
                | not (ppHasPositionalJoin pp) ->
                    localProjections (ppRules pp) (buildTokenTable source (ppTokens pp)) (ppAst pp)
            _ -> []
        }
    where
        sem = factSemantics facts
        edits = factEdits facts
        raw = Core.stmtRaw (unitStatement unit)
        Core.Span uStart _ = Core.stmtSpan (unitStatement unit)
        readsList = collectReads sem
        tableDefs = [td | Core.DefineTableOp td <- Core.factOps sem]
        createDefEdits =
            [ (parserEditStart e, parserEditEnd e)
            | e <- edits
            , parserEditCategory e == EditColumn
            , parserEditLabel e == "remove-column_create_def"
            ]
        hasUnknownDml = any ((== Core.UnknownDMLBarrier) . Core.barrierReason) (Core.factBarriers sem)
        needsCreateParse = any needsColumnParse tableDefs
        needsInsert = any isInsertWriteOp (Core.factOps sem) || hasUnknownDml
        needsStar =
            any (null . Core.readColumns) readsList
                && (BS.elem 42 raw || any (`hasAsciiWord` raw) ["TABLE", "NATURAL", "SEMI", "ANTI"])
        parsed
            | not (needsCreateParse || needsInsert || needsStar) = Nothing
            | Just pp <- mPreParsed = Just (ppProfile pp, ppRules pp, ppTokens pp, ppAst pp, source, 0)
            | otherwise =
                fmap
                    ( \(prof, toks, stmt) ->
                        (prof, identifierRulesFor (dialectId prof) defaultServerConfig, toks, stmt, raw, uStart)
                    )
                    (parseBestDialect raw)
        inserts
            | needsInsert = recoverInserts sem edits raw parsed
            | otherwise = []
        (stars, unknownSource)
            | needsStar = recoverStars readsList parsed
            | otherwise = ([], False)

        needsColumnParse td =
            let nCols = length (Core.tableColumns td)
             in nCols > 0 && not (null createDefEdits) && length createDefEdits /= nCols

isInsertWriteOp :: Core.CatalogOp -> Bool
isInsertWriteOp (Core.WriteDataOp dw) = case Core.dataWriteKind dw of
    Core.InsertWrite _ -> True
    _ -> False
isInsertWriteOp _ = False

-- ---------------------------------------------------------------------------
-- Multi-dialect statement parsing for unit geometry
-- ---------------------------------------------------------------------------

parseBestDialect :: ByteString -> Maybe (DialectProfile, Vector SpannedToken, AST.Statement)
parseBestDialect raw = go (candidateProfiles raw)
    where
        go [] = Nothing
        go (prof : rest) = case splitSQL prof raw of
            Right [su]
                | isNothing (splitUnitDelimiterDirective su)
                , Right (L _ stmt) <- parseUnit prof su ->
                    Just (prof, splitUnitTokens su, stmt)
            _ -> go rest

candidateProfiles :: ByteString -> [DialectProfile]
candidateProfiles raw
    | BS.elem 96 raw =
        [mysqlProfile, mariadbProfile, sqliteProfile, duckdbProfile, clickhouseProfile, postgresqlProfile]
    | BS.elem 91 raw =
        [sqliteProfile, postgresqlProfile, duckdbProfile, clickhouseProfile, mysqlProfile, mariadbProfile]
    | hasAsciiWord "ROW" raw =
        [mysqlProfile, mariadbProfile, sqliteProfile, postgresqlProfile, duckdbProfile, clickhouseProfile]
    | hasAsciiWord "RETURNING" raw =
        [postgresqlProfile, sqliteProfile, mariadbProfile, duckdbProfile, mysqlProfile, clickhouseProfile]
    | hasAsciiWord "CONFLICT" raw =
        [postgresqlProfile, sqliteProfile, duckdbProfile, mysqlProfile, mariadbProfile, clickhouseProfile]
    | otherwise =
        [sqliteProfile, postgresqlProfile, mysqlProfile, mariadbProfile, duckdbProfile, clickhouseProfile]

hasAsciiWord :: ByteString -> ByteString -> Bool
hasAsciiWord needle haystack = go 0
    where
        !nLen = BS.length needle
        !hLen = BS.length haystack
        go !i
            | i + nLen > hLen = False
            | asciiEqCI needle (BS.take nLen (BS.drop i haystack))
            , i == 0 || not (isIdentByte (BS.index haystack (i - 1)))
            , i + nLen == hLen || not (isIdentByte (BS.index haystack (i + nLen))) =
                True
            | otherwise = go (i + 1)
        isIdentByte w =
            let c = toEnum (fromIntegral w)
             in isAlphaNum c || c == '_'

-- ---------------------------------------------------------------------------
-- CREATE TABLE recovery
-- ---------------------------------------------------------------------------

type ResolvedParse =
    (DialectProfile, IdentifierRules, Vector SpannedToken, AST.Statement, ByteString, Int)

recoverCreates ::
    ByteString ->
    [Core.TableDef] ->
    [(Int, Int)] ->
    Maybe ResolvedParse ->
    [CreateColumns]
recoverCreates source tableDefs createDefEdits parsed =
    mapMaybe (buildCreate astCreateCols) tableDefs
    where
        astCreateCols = do
            (_, _, tokens, rawStmt, astSrc, spanShift) <- parsed
            createTable <- createTableObject rawStmt
            let tokTable = buildTokenTable astSrc tokens
            pure (map (fmap (shiftPair spanShift)) (columnDefSpans 0 tokTable createTable))

        buildCreate astSpans td
            | null cols = Nothing
            | length createDefEdits == length cols =
                Just (CreateColumns (zipWith (\c sp -> (Core.columnName c, Just sp)) cols createDefEdits))
            | null createDefEdits =
                Just (CreateColumns [(Core.columnName c, Nothing) | c <- cols])
            | Just spans <- astSpans
            , length spans == length cols =
                Just (CreateColumns (zipWith (\c sp -> (Core.columnName c, sp)) cols spans))
            | otherwise =
                Just (CreateColumns (matchEditsToCols source cols createDefEdits))
            where
                cols = Core.tableColumns td

createTableObject :: AST.Statement -> Maybe AST.CreateTable
createTableObject rawStmt = case unwrapExplainAnalyze rawStmt of
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject createTable -> Just createTable
        _ -> Nothing
    _ -> Nothing

matchEditsToCols ::
    ByteString -> [Core.ColumnDef] -> [(Int, Int)] -> [(Core.Ident, Maybe (Int, Int))]
matchEditsToCols source = go
    where
        go [] _ = []
        go (c : cs) [] = (Core.columnName c, Nothing) : go cs []
        go (c : cs) (sp@(s, e) : rest)
            | editMatchesCol c s e = (Core.columnName c, Just sp) : go cs rest
            | otherwise = (Core.columnName c, Nothing) : go cs (sp : rest)

        editMatchesCol col s e = case sliceSpan (ByteSpan s e) source of
            Just bs
                | Right toks <- lexSQLStrict sqliteProfile bs ->
                    columnNameMatches col (dropLeadingCommaAndTrivia (V.toList toks))
            _ -> False

        columnNameMatches col = \case
            (L _ (TokWord wt) : _) ->
                asciiEqText
                    (Core.identText (Core.columnName col))
                    (unquoteNamePart (AST.NamePart (wordRaw wt) (isJust (wordQuote wt))))
            _ -> False

        dropLeadingCommaAndTrivia = \case
            (L _ TokComma : rest) -> dropLeadingCommaAndTrivia rest
            (L _ tok : rest) | isTriviaToken tok -> dropLeadingCommaAndTrivia rest
            xs -> xs

-- ---------------------------------------------------------------------------
-- INSERT recovery
-- ---------------------------------------------------------------------------

recoverInserts ::
    Core.SemanticFacts ->
    [ParserEdit] ->
    ByteString ->
    Maybe ResolvedParse ->
    [InsertColumns]
recoverInserts sem edits raw parsed =
    case parsed of
        Just (profile, rules, tokens, rawStmt, astSrc, spanShift) ->
            [ fromAstInsert profile rules astSrc tokens spanShift ins
            | AST.StatementInsert (L _ ins) <- [unwrapExplainAnalyze rawStmt]
            ]
        Nothing
            | startsAsInsertOrReplace raw -> [fallbackExoticInsert]
            | otherwise -> []
    where
        insertWrites =
            [ dw
            | Core.WriteDataOp dw <- Core.factOps sem
            , case Core.dataWriteKind dw of
                Core.InsertWrite _ -> True
                _ -> False
            ]
        unmodeledInsertBarrier =
            any
                ( \b ->
                    Core.barrierReason b == Core.UnknownDMLBarrier
                        && Core.barrierDetail b
                            == Just "unmodeled overwrite, partition, or multi-table INSERT"
                )
                (Core.factBarriers sem)
        insertItemEdits =
            [ (parserEditStart e, parserEditEnd e)
            | e <- edits
            , parserEditCategory e == EditColumn
            , parserEditLabel e == "remove-column_insert_item"
            ]
        valuesItemEdits =
            [ (parserEditStart e, parserEditEnd e)
            | e <- edits
            , parserEditCategory e == EditColumn
            , parserEditLabel e == "remove-column_values_item"
            ]

        fromAstInsert profile rules astSrc tokens spanShift ins =
            InsertColumns
                { insertTarget = insertTargetFor profile rules ins
                , insertExplicit = explicit
                , insertRows = rows
                , insertRowWidth = commonWidth rows
                , insertShape = shape
                }
            where
                tokTable = buildTokenTable astSrc tokens
                dwCols = maybe [] Core.dataWriteColumns (listToMaybe insertWrites)
                astCols = AST.insertColumns ins
                mExplicitSpans = insertListItemSpans 0 tokTable astCols
                explicitDels = maybe [] (map (fmap (shiftPair spanShift)) . commaDeleteSpans tokTable) mExplicitSpans
                tainted =
                    isInsertTainted ins
                        || unmodeledInsertBarrier
                        || (not (null astCols) && length explicitDels /= length astCols)
                idents = resolveInsertColIdents rules dwCols tainted astCols
                delSpans
                    | length astCols == 1 = [Nothing]
                    | length insertItemEdits == length astCols = map Just insertItemEdits
                    | length explicitDels == length astCols = explicitDels
                    | otherwise = replicate (length astCols) Nothing
                positions =
                    Map.fromListWith
                        (\_ _ -> Nothing)
                        [ (name, Just (pos, geometry))
                        | (pos, name, geometry) <- zip3 [0 ..] idents delSpans
                        ]
                explicit
                    | null astCols = Nothing
                    | otherwise = Just (InsertList (length idents) positions)
                (shape, rows) = insertShapeAndRows tainted spanShift tokTable ins

                insertTargetFor prof rls insert = case insertWrites of
                    dw : _ -> Just (Core.dataWriteTarget dw)
                    []
                        | unmodeledInsertBarrier ->
                            fmap (relationFromParts (dialectId prof))
                                . namePartsWith rls IdentRelation
                                . locValue
                                $ AST.insertTable insert
                        | otherwise -> Nothing

                insertShapeAndRows isTainted sh table insert
                    | isTainted = (ShapeExotic, [])
                    | otherwise = case AST.insertSource insert of
                        AST.InsertDefaultValues -> (ShapeNeutral, [])
                        AST.InsertQuery (L _ query) ->
                            (ShapeSelectSource, fromMaybe [] (queryProjectionRows sh table query))
                        AST.InsertFormat _ _ -> (ShapeExotic, [])
                        AST.InsertSet _ -> (ShapeExotic, [])
                        AST.InsertValues _ astRows ->
                            (ShapePlainValues, map V.fromList (recoverRows sh table astRows))

        recoverRows spanShift tokTable astRows
            | not (null astRows)
                && not (any null astRows)
                && expectedFromEdits == length valuesItemEdits =
                splitRowEdits astRows valuesItemEdits
            | otherwise =
                [ maybe
                    []
                    (map (fmap (shiftPair spanShift)) . commaDeleteSpans tokTable)
                    (valuesItemSpans 0 tokTable row)
                | row <- astRows
                ]
            where
                expectedFromEdits = sum [length r | r <- astRows, length r >= 2]

        splitRowEdits [] _ = []
        splitRowEdits (r : rs) eds
            | length r == 1 = [Nothing] : splitRowEdits rs eds
            | otherwise =
                let (here, rest) = splitAt (length r) eds
                 in map Just here : splitRowEdits rs rest

        resolveInsertColIdents rules dwCols tainted astCols
            | not tainted && length dwCols == length astCols = dwCols
            | otherwise = map (foldColPart rules dwCols) astCols

        foldColPart rules dwCols (L _ part) =
            let fallback = canonicalIdentWith rules IdentColumn part
             in case filter (asciiEqText (Core.identText fallback) . Core.identText) dwCols of
                    (exact : _) -> exact
                    [] -> fallback

        fallbackExoticInsert =
            InsertColumns
                { insertTarget = fmap Core.dataWriteTarget (listToMaybe insertWrites)
                , insertExplicit = Nothing
                , insertRows = []
                , insertRowWidth = Nothing
                , insertShape = ShapeExotic
                }

queryProjectionRows :: Int -> TokenTable -> AST.Query -> Maybe [ProjectionRow]
queryProjectionRows shift table = bodyRows . locValue . AST.queryBody
    where
        bodyRows = \case
            AST.QueryBodySet AST.SetUnionByName _ _ _ -> Nothing
            AST.QueryBodySet _ _ left right -> (++) <$> bodyRows (locValue left) <*> bodyRows (locValue right)
            AST.QueryBodyParen inner -> queryProjectionRows shift table (locValue inner)
            AST.QueryBodySelect core -> selectRow core
            AST.QueryBodyFrom core -> selectRow core
            _ -> Nothing

        selectRow core = do
            let items = AST.selectItems core
            guard (isNothing (AST.selectInto core) && not (null items) && all explicitItem items)
            let spans = [(spanStart sp, spanEnd sp) | L sp _ <- items]
            pure [V.fromList (map (fmap (shiftPair shift)) (commaDeleteSpans table spans))]

        explicitItem = explicitExpr . locValue . AST.selectItemExpr . locValue
        explicitExpr = \case
            AST.ExprStar -> False
            AST.ExprQualifiedStar _ -> False
            AST.ExprFieldStar _ -> False
            AST.ExprWildcardModifier {} -> False
            AST.ExprWildcardApply {} -> False
            AST.ExprParen inner -> explicitExpr (locValue inner)
            AST.ExprCall (L _ call) ->
                all ((`notElem` ["columns", "unnest"]) . T.toLower . unquoteNamePart . locValue) $
                    AST.nameParts (locValue (AST.functionName call))
            _ -> True

localProjections :: IdentifierRules -> TokenTable -> AST.Statement -> [ProjectionColumns]
localProjections rules tokens stmt = case stmt of
    AST.StatementQuery (L _ query) -> positional query ++ ctes query
    AST.StatementInsert (L _ ins) | AST.InsertQuery (L _ query) <- AST.insertSource ins -> ctes query
    AST.StatementCreate (L _ create)
        | AST.CreateViewObject view <- locValue (AST.createObject create)
        , AST.ViewBodyQuery (L _ query) <- AST.createViewBody view ->
            let name = Core.Name <$> namePartsWith rules IdentRelation (locValue (AST.createViewName view))
             in maybe [] (\relation -> named relation (AST.createViewColumns view) query) name ++ ctes query
    _ -> []
    where
        positional query = case queryProjectionRows 0 tokens query of
            Just rows@(_ : _ : _) -> [ProjectionColumns (Core.Name []) Nothing rows]
            _ -> []

        named relation columns query = maybe [] pure do
            spans <- insertListItemSpans 0 tokens columns
            guard (length spans >= 2)
            rows <- queryProjectionRows 0 tokens query
            let names = map (canonicalIdentWith rules IdentColumn . locValue) columns
                aliases = V.fromList (zip names (commaDeleteSpans tokens spans))
            pure (ProjectionColumns relation (Just aliases) rows)

        ctes q =
            [ projection
            | L _ withClause <- maybe [] pure (AST.queryWith q)
            , L _ cte <- AST.withCtes withClause
            , let relation = Core.Name [canonicalIdentWith rules IdentRelation (locValue (AST.cteName cte))]
            , AST.CteQuery (L _ inner) <- [locValue (AST.cteBody cte)]
            , projection <-
                [ result
                | isNothing (AST.cteSearch cte) && isNothing (AST.cteCycle cte)
                , result <- named relation (AST.cteColumns cte) inner
                ]
                    ++ ctes inner
            ]

commonWidth :: [Vector a] -> Maybe Int
commonWidth [] = Nothing
commonWidth (first : rest)
    | all ((== width) . V.length) rest = Just width
    | otherwise = Nothing
    where
        width = V.length first

startsAsInsertOrReplace :: ByteString -> Bool
startsAsInsertOrReplace raw = case lexSQLStrict sqliteProfile raw of
    Left _ -> False
    Right toks -> go 0 (dropTrivia (V.toList toks))
    where
        dropTrivia = filter (not . isTriviaToken . locValue)
        go :: Int -> [SpannedToken] -> Bool
        go !depth = \case
            [] -> False
            (L _ TokLParen : rest) -> go (depth + 1) rest
            (L _ TokRParen : rest) -> go (max 0 (depth - 1)) rest
            (L _ (TokWord wt) : rest)
                | depth == 0 && isNothing (wordQuote wt) ->
                    let w = wordRaw wt
                     in asciiEqCI "INSERT" w || asciiEqCI "REPLACE" w || go depth rest
            (_ : rest) -> go depth rest

-- ---------------------------------------------------------------------------
-- Star projection and unknown-source recovery
-- ---------------------------------------------------------------------------

recoverStars ::
    [Core.ReadFact] ->
    Maybe ResolvedParse ->
    ([Core.NameRef], Bool)
recoverStars readsList = \case
    Nothing -> ([], False)
    Just (profile, rules, _tokens, rawStmt, _, _) ->
        let stmt = unwrapExplainAnalyze rawStmt
            (starredRefs, unknownSource) = collectStmtStars profile rules stmt
            matched =
                ordNub
                    [ nr
                    | nr <- emptyColReads
                    , any (starMatchesRead nr) starredRefs
                    ]
         in (matched, unknownSource)
    where
        ordNub = go Set.empty
            where
                go _ [] = []
                go seen (x : xs)
                    | Set.member x seen = go seen xs
                    | otherwise = x : go (Set.insert x seen) xs
        emptyColReads =
            [ Core.readSource r
            | r <- readsList
            , null (Core.readColumns r)
            ]
        starMatchesRead nr starRef =
            Core.nameRefTemp nr == Core.nameRefTemp starRef
                && nameAsciiEq (Core.nameRefName nr) (Core.nameRefName starRef)

data FromEntry
    = BaseFrom !Core.NameRef !(Maybe Text)
    | OpaqueAlias !Text

type StarAcc = ([Core.NameRef], Bool)

combineStar :: [StarAcc] -> StarAcc
combineStar xs = (concatMap fst xs, any snd xs)

collectStmtStars :: DialectProfile -> IdentifierRules -> AST.Statement -> StarAcc
collectStmtStars profile rules = walkStmt Set.empty
    where
        dialect = dialectId profile
        projection = dialectProjection profile
        foldRel = canonicalIdentWith rules IdentRelation

        walkStmt ctes = \case
            AST.StatementQuery (L _ q) -> walkQuery ctes q
            AST.StatementInsert (L _ ins) -> walkInsert ctes ins
            AST.StatementUpdate (L _ upd) -> walkUpdate ctes upd
            AST.StatementDelete (L _ del) -> walkDelete ctes del
            AST.StatementDeleteHistory (L _ del) ->
                let mWith = AST.deleteHistoryWith del
                    ctes' = maybe ctes ((`withCteNames` ctes) . locValue) mWith
                 in combineStar
                        [ maybe ([], False) (walkWith ctes . locValue) mWith
                        , maybe ([], False) (walkExpr ctes' . locValue) (AST.deleteHistoryCutoffExpr del)
                        ]
            AST.StatementMerge (L _ mrg) -> walkMerge ctes mrg
            AST.StatementCreate (L _ cr) -> walkCreate ctes cr
            AST.StatementAlter (L _ alt) ->
                combineStar [walkAlterAction ctes a | L _ a <- AST.alterActions alt]
            AST.StatementOptimize (L _ opt) ->
                maybe ([], False) (walkExpr ctes . locValue) (AST.optimizePartitionExpr opt)
            AST.StatementCopy (L _ cp) -> case AST.copySource cp of
                AST.CopySourceQuery (L _ q) -> walkQuery ctes q
                _ -> ([], False)
            AST.StatementExplain (L _ ex) -> walkStmt ctes (locValue (AST.explainStatement ex))
            AST.StatementDo (L _ (AST.DoExprs es)) -> combineStar [walkExpr ctes (locValue e) | e <- es]
            AST.StatementCall (L _ call) -> combineStar [walkArg (locValue a) | a <- AST.callArgs call]
            AST.StatementDescribe (L _ desc) -> case AST.describeTarget desc of
                Just (AST.DescribeQuery (L _ q)) -> walkQuery ctes q
                Just (AST.DescribeRelation (L _ name)) -> case namePartsWith rules IdentRelation name of
                    Just parts -> ([relationFromParts dialect parts], False)
                    Nothing -> ([], True)
                Just (AST.DescribeTableFunction (L _ fn)) ->
                    walkExpr ctes (AST.ExprCall (L (ByteSpan 0 0) fn))
                Nothing -> ([], False)
            _ -> ([], False)
            where
                walkArg = \case
                    AST.FunctionArgExpr (L _ e) -> walkExpr ctes e
                    AST.FunctionArgNamed _ (L _ e) -> walkExpr ctes e
                    AST.FunctionArgVariadic (L _ e) -> walkExpr ctes e
                    AST.FunctionArgNulls (L _ e) _ -> walkExpr ctes e
                    AST.FunctionArgStar -> ([], False)

        walkInsert ctes ins =
            let ctes' = maybe ctes ((`withCteNames` ctes) . locValue) (AST.insertWith ins)
                withAcc = maybe ([], False) (walkWith ctes . locValue) (AST.insertWith ins)
                settingsAcc = combineStar [walkExpr ctes' (locValue (AST.settingValue si)) | L _ si <- AST.insertSettings ins]
                srcAcc = case AST.insertSource ins of
                    AST.InsertQuery (L _ q) -> walkQuery ctes' q
                    AST.InsertValues _ rows -> combineStar (concatMap (map (walkExpr ctes' . locValue)) rows)
                    AST.InsertSet assigns -> combineStar [walkExpr ctes' (locValue (AST.assignValue a)) | L _ a <- assigns]
                    AST.InsertDefaultValues -> ([], False)
                    AST.InsertFormat _ _ -> ([], False)
                conflictTargetAcc =
                    combineStar
                        [ walkExpr ctes' (locValue e)
                        | L _ clause <- AST.insertOnConflict ins
                        , AST.OnConflictDoUpdate assigns _ <- [AST.onConflictAction clause]
                        , L _ a <- assigns
                        , e <- AST.assignmentTargetExpressions a
                        ]
                retAcc =
                    combineStar [walkExpr ctes' (locValue (AST.selectItemExpr it)) | L _ it <- AST.insertReturning ins]
             in combineStar [withAcc, settingsAcc, srcAcc, conflictTargetAcc, retAcc]

        walkUpdate ctes upd =
            let ctes' = maybe ctes ((`withCteNames` ctes) . locValue) (AST.updateWith upd)
                withAcc = maybe ([], False) (walkWith ctes . locValue) (AST.updateWith upd)
                tgtAcc = walkFromSubqueries ctes' (AST.updateTargets upd)
                fromAcc = maybe ([], False) (walkFromSubqueries ctes') (AST.updateFrom upd)
                assnAcc =
                    combineStar
                        [walkExpr ctes' (locValue e) | L _ a <- AST.updateAssignments upd, e <- AST.assignmentExpressions a]
                whereAcc = combineStar (map (walkExpr ctes' . locValue) (AST.dmlFilterExpressions (AST.updateFilter upd)))
                retAcc =
                    combineStar [walkExpr ctes' (locValue (AST.selectItemExpr it)) | L _ it <- AST.updateReturning upd]
             in combineStar [withAcc, tgtAcc, fromAcc, assnAcc, whereAcc, retAcc]

        walkDelete ctes del =
            let ctes' = maybe ctes ((`withCteNames` ctes) . locValue) (AST.deleteWith del)
                withAcc = maybe ([], False) (walkWith ctes . locValue) (AST.deleteWith del)
                fromAcc = maybe ([], False) (walkFromSubqueries ctes') (AST.deleteFromTables del)
                usingAcc = maybe ([], False) (walkFromSubqueries ctes') (AST.deleteUsing del)
                whereAcc = combineStar (map (walkExpr ctes' . locValue) (AST.dmlFilterExpressions (AST.deleteFilter del)))
                retAcc =
                    combineStar [walkExpr ctes' (locValue (AST.selectItemExpr it)) | L _ it <- AST.deleteReturning del]
             in combineStar [withAcc, fromAcc, usingAcc, whereAcc, retAcc]

        walkMerge ctes mrg =
            let ctes' = maybe ctes ((`withCteNames` ctes) . locValue) (AST.mergeWith mrg)
                withAcc = maybe ([], False) (walkWith ctes . locValue) (AST.mergeWith mrg)
                srcAcc = walkTableRefSubqueries ctes' (locValue (AST.mergeSource mrg))
                onAcc = walkExpr ctes' (locValue (AST.mergeOn mrg))
                assignmentTargetAcc =
                    combineStar
                        [ walkExpr ctes' (locValue e)
                        | L _ clause <- AST.mergeClauses mrg
                        , AST.MergeUpdate assigns <- [AST.mergeClauseAction clause]
                        , L _ a <- assigns
                        , e <- AST.assignmentTargetExpressions a
                        ]
             in combineStar [withAcc, srcAcc, onAcc, assignmentTargetAcc]

        walkCreate ctes cr = case locValue (AST.createObject cr) of
            AST.CreateTableObject ct ->
                maybe ([], False) (walkQuery ctes . locValue) (AST.createTableAs ct)
            AST.CreateViewObject cv -> case AST.createViewBody cv of
                AST.ViewBodyQuery (L _ q) -> walkQuery ctes q
                AST.ViewBodyOpaque _ -> ([], False)
            AST.CreateMacroObject cm -> case AST.createMacroBody cm of
                Left (L _ q) -> walkQuery ctes q
                Right (L _ e) -> walkExpr ctes e
            AST.CreateRuleObject rule ->
                let wAcc = maybe ([], False) (walkExpr ctes . locValue) (AST.createRuleWhere rule)
                    aAcc = maybe ([], False) (walkStmt ctes . locValue) (AST.createRuleAction rule)
                 in combineStar [wAcc, aAcc]
            AST.CreatePolicyObject pol ->
                combineStar
                    [ maybe ([], False) (walkExpr ctes . locValue) (AST.createPolicyUsing pol)
                    , maybe ([], False) (walkExpr ctes . locValue) (AST.createPolicyWithCheck pol)
                    ]
            AST.CreateTriggerObject tr ->
                maybe ([], False) (walkExpr ctes . locValue) (AST.createTriggerWhen tr)
            _ -> ([], False)

        walkAlterAction ctes = \case
            AST.AlterViewAsQuery (L _ q) -> walkQuery ctes q
            _ -> ([], False)

        cteIdent (L _ part) = asciiLowerText (Core.identText (foldRel part))

        withCteNames wc =
            Set.union (Set.fromList [cteIdent (AST.cteName cte) | L _ cte <- AST.withCtes wc])

        walkWith ctes wc
            | AST.withRecursive wc =
                let ctes' = withCteNames wc ctes
                 in combineStar [walkCteBody ctes' (locValue (AST.cteBody cte)) | L _ cte <- AST.withCtes wc]
            | otherwise = go ctes (AST.withCtes wc)
            where
                go _ [] = ([], False)
                go accCtes (L _ cte : rest) =
                    let here = walkCteBody accCtes (locValue (AST.cteBody cte))
                        accCtes' = Set.insert (cteIdent (AST.cteName cte)) accCtes
                     in combineStar [here, go accCtes' rest]

        walkCteBody ctes = \case
            AST.CteQuery (L _ q) -> walkQuery ctes q
            AST.CteStatement _ -> ([], False)

        walkQuery ctes q =
            let ctes' = maybe ctes ((`withCteNames` ctes) . locValue) (AST.queryWith q)
                withAcc = maybe ([], False) (walkWith ctes . locValue) (AST.queryWith q)
                bodyAcc = walkQueryBody ctes' (locValue (AST.queryBody q))
                orderAcc = combineStar [walkExpr ctes' e | L _ e <- AST.queryOrderExpressions q]
                limAcc = maybe ([], False) (walkLimit ctes' . locValue) (AST.queryLimit q)
                limByAcc = maybe ([], False) (walkLimitBy ctes' . locValue) (AST.queryLimitBy q)
                offAcc = maybe ([], False) (walkExpr ctes' . locValue . AST.offsetCount . locValue) (AST.queryOffset q)
                fetchAcc = maybe ([], False) (walkExpr ctes' . locValue) (AST.queryFetch q >>= AST.fetchCount . locValue)
                -- Composite values can appear in grouping, windows, or nested
                -- scopes. Do not infer a deformable column list from them.
                compositeAcc = ([], projNestedQualifiedStarComposite projection && queryHasNestedQualifiedStar q)
             in combineStar [withAcc, bodyAcc, orderAcc, limAcc, limByAcc, offAcc, fetchAcc, compositeAcc]

        walkLimit ctes lim =
            combineStar
                [ walkExpr ctes (locValue (AST.limitFirst lim))
                , maybe ([], False) (walkExpr ctes . locValue) (AST.limitSecond lim)
                ]

        walkLimitBy ctes lb =
            combineStar
                [ walkLimit ctes (locValue (AST.limitByLimit lb))
                , maybe ([], False) (walkExpr ctes . locValue . AST.offsetCount . locValue) (AST.limitByOffset lb)
                , combineStar [walkExpr ctes (locValue e) | e <- AST.limitByExprs lb]
                ]

        walkQueryBody ctes = \case
            AST.QueryBodySelect core -> walkSelect ctes core
            AST.QueryBodyFrom core -> walkSelect ctes core
            AST.QueryBodySet _ _ (L _ l) (L _ r) ->
                combineStar [walkQueryBody ctes l, walkQueryBody ctes r]
            AST.QueryBodyParen (L _ q) -> walkQuery ctes q
            AST.QueryBodyValues rows ->
                combineStar (concatMap (map (walkExpr ctes . locValue)) rows)
            AST.QueryBodyTable (L _ name) _ ->
                case AST.nameParts name of
                    [part] | Set.member (cteIdent part) ctes -> ([], False)
                    _ -> case namePartsWith rules IdentRelation name of
                        Just parts -> ([relationFromParts dialect parts], False)
                        Nothing -> ([], True)

        walkSelect ctes core =
            let (entries, subAcc) = maybe ([], ([], False)) (collectFrom ctes) (AST.selectFrom core)
                projAcc = combineStar [walkSelectItem ctes entries it | L _ it <- AST.selectItems core]
                whereAcc = maybe ([], False) (walkExpr ctes . locValue) (AST.selectWhere core)
                preAcc = maybe ([], False) (walkExpr ctes . locValue . locValue) (AST.selectPrewhere core)
                havAcc = maybe ([], False) (walkExpr ctes . locValue) (AST.selectHaving core)
             in combineStar [subAcc, projAcc, whereAcc, preAcc, havAcc]

        walkSelectItem ctes entries item = walkStar (locValue (AST.selectItemExpr item))
            where
                walkStar = \case
                    AST.ExprStar -> ([nr | BaseFrom nr _ <- entries], False)
                    AST.ExprQualifiedStar (L _ qName) -> qualifiedStar entries qName
                    AST.ExprFieldStar (L _ inner) ->
                        combineStar [([], True), walkExpr ctes inner]
                    AST.ExprWildcardModifier (L _ base) _ repls ->
                        combineStar (walkStar base : [walkExpr ctes (locValue e) | (e, _) <- repls])
                    AST.ExprWildcardApply (L _ base) (L _ fn) _ ->
                        combineStar [walkStar base, walkExpr ctes fn]
                    other -> walkExpr ctes other

        qualifiedStar entries qName = case namePartsWith rules IdentRelation qName of
            Nothing -> ([], True)
            Just [Core.Ident qTxt] ->
                let qLow = asciiLowerText qTxt
                    aliasMatches = filter (entryHasAlias qLow) entries
                 in if null aliasMatches
                        then (matchingLastPart qLow, False)
                        else ([nr | BaseFrom nr _ <- aliasMatches], False)
            Just qParts ->
                ( [ nr
                  | BaseFrom nr Nothing <- entries
                  , nameAsciiEq (Core.nameRefName nr) (Core.Name qParts)
                  ]
                , False
                )
            where
                matchingLastPart qLow =
                    [ nr
                    | BaseFrom nr Nothing <- entries
                    , Just (Core.Ident lastTxt) <- [listToMaybe (reverse (Core.nameParts (Core.nameRefName nr)))]
                    , asciiLowerText lastTxt == qLow
                    ]

        entryHasAlias qLow = \case
            BaseFrom _ (Just a) -> a == qLow
            BaseFrom _ Nothing -> False
            OpaqueAlias a -> a == qLow

        collectFrom ctes fc =
            let res = map (collectTableRef ctes . locValue) (AST.fromItems fc)
             in (concatMap fst res, combineStar (map snd res))

        collectTableRef ctes ref =
            let (srcEntries, srcAcc) = collectTableSource ctes (AST.tableRefAlias ref) (locValue (AST.tableRefSource ref))
                initialRowsFrom = AST.tableSourceCarriesRowsFrom (locValue (AST.tableRefSource ref))
                (_, joinRes) = mapAccumL joined initialRowsFrom (AST.tableRefJoins ref)
                joined leftRowsFrom (L _ j) =
                    let eitherRowsFrom = leftRowsFrom || AST.joinRightCarriesRowsFrom j
                     in (eitherRowsFrom, collectJoin ctes eitherRowsFrom j)
                timeAcc = map (walkExpr ctes . locValue) (AST.tableRefSystemTimeExpressions ref)
             in (srcEntries ++ concatMap fst joinRes, combineStar (srcAcc : timeAcc ++ map snd joinRes))

        aliasText = fmap (cteIdent . AST.aliasName . locValue)

        collectTableSource ctes mAlias = \case
            AST.TableSourceName (L _ name) ->
                let (entries, acc) = namedSource ctes mAlias name
                    renamedColumns =
                        projAliasedSourceRenamesStar projection
                            && maybe False (not . null . AST.aliasColumns . locValue) mAlias
                 in ( entries
                    , if renamedColumns then combineStar [acc, ([nr | BaseFrom nr _ <- entries], False)] else acc
                    )
            AST.TableSourceSubquery (L _ q) -> (aliasedEntries mAlias, walkQuery ctes q)
            AST.TableSourceLateral (L _ inner) -> collectTableSource ctes mAlias inner
            AST.TableSourceParens fc ->
                let (entries, acc) = collectFrom ctes fc
                 in (entries, combineStar [acc, ([], projParenAliasedSourceComposite projection && isJust mAlias)])
            AST.TableSourceValues rows ->
                (aliasedEntries mAlias, combineStar (concatMap (map (walkExpr ctes . locValue)) rows))
            AST.TableSourceFunction (L _ fc) ->
                (aliasedEntries mAlias, walkFuncArgs ctes (AST.functionParamArgs fc ++ AST.functionArgs fc))
            AST.TableSourceRowsFrom items ->
                (aliasedEntries mAlias, combineStar (map walkChild (toList items)))
                where
                    walkChild (L _ child) =
                        let fc = locValue (AST.rowsFromCall child)
                         in combineStar $
                                walkFuncArgs ctes (AST.functionParamArgs fc ++ AST.functionArgs fc)
                                    : map (walkExpr ctes . locValue . AST.orderExpr . locValue) (AST.functionOrderBy fc)
            AST.TableSourceSpecialFunc _ exprs ->
                (aliasedEntries mAlias, combineStar [walkExpr ctes (locValue e) | e <- exprs])
            where
                aliasedEntries ma = maybe [] (\a -> [OpaqueAlias a]) (aliasText ma)
                namedSource cs ma name
                    | [part] <- AST.nameParts name
                    , Set.member (cteIdent part) cs =
                        (aliasedEntries ma, ([], False))
                    | Just parts <- namePartsWith rules IdentRelation name =
                        ([BaseFrom (relationFromParts dialect parts) (aliasText ma)], ([], False))
                    | otherwise = ([], ([], True))

        collectJoin ctes rowsFrom jc = case AST.joinRightInput jc of
            AST.JoinOutputTable (L _ ref) ->
                withConstraint (rowsFrom || projJoinOutputKeepsNatural projection) (collectTableRef ctes ref)
            AST.JoinMatchOnlyTable (L _ ref) ->
                withConstraint True ([], snd (collectTableRef ctes ref))
            AST.JoinArrayExpressions items ->
                withConstraint
                    (projArrayJoinKeepsNatural projection)
                    ([], combineStar [walkExpr ctes (locValue (AST.arrayJoinExpr it)) | L _ it <- items])
            where
                withConstraint keepNatural (entries, targetAcc) =
                    (entries, combineStar [targetAcc, constraintAcc, ([], keepNatural && AST.joinNatural jc)])
                constraintAcc = case AST.joinConstraint jc of
                    Just (AST.JoinOn (L _ e)) -> walkExpr ctes e
                    _ -> ([], False)

        walkFromSubqueries ctes fc = snd (collectFrom ctes fc)
        walkTableRefSubqueries ctes ref = snd (collectTableRef ctes ref)

        walkFuncArgs ctes args = combineStar [walkArg a | L _ a <- args]
            where
                walkArg = \case
                    AST.FunctionArgExpr (L _ e) -> walkExpr ctes e
                    AST.FunctionArgNamed _ (L _ e) -> walkExpr ctes e
                    AST.FunctionArgVariadic (L _ e) -> walkExpr ctes e
                    AST.FunctionArgNulls (L _ e) _ -> walkExpr ctes e
                    AST.FunctionArgStar -> ([], False)

        walkExpr ctes = \case
            AST.ExprQualifiedStar _ | projQualifiedStarValueComposite projection -> ([], True)
            AST.ExprUnary _ (L _ e) -> walkExpr ctes e
            AST.ExprBinary _ (L _ l) (L _ r) -> combineStar [walkExpr ctes l, walkExpr ctes r]
            AST.ExprCast _ (L _ e) _ -> walkExpr ctes e
            AST.ExprCastExpr (L _ e) (L _ t) -> combineStar [walkExpr ctes e, walkExpr ctes t]
            AST.ExprLambda _ (L _ e) -> walkExpr ctes e
            AST.ExprSubscript (L _ e) a b ->
                combineStar
                    [ walkExpr ctes e
                    , maybe ([], False) (walkExpr ctes . locValue) a
                    , maybe ([], False) (walkExpr ctes . locValue) b
                    ]
            AST.ExprField (L _ e) _ -> walkExpr ctes e
            AST.ExprFieldIndex (L _ e) _ -> walkExpr ctes e
            AST.ExprFieldStar (L _ e) -> walkExpr ctes e
            AST.ExprCall (L _ fc) ->
                combineStar
                    [ walkFuncArgs ctes (AST.functionParamArgs fc ++ AST.functionArgs fc)
                    , maybe ([], False) (walkExpr ctes . locValue) (AST.functionFilter fc)
                    ]
            AST.ExprIsNormalized _ _ (L _ e) -> walkExpr ctes e
            AST.ExprSpecialFunc sc ->
                combineStar
                    ( [walkExpr ctes (locValue e) | e <- AST.specialFuncExprs sc]
                        ++ [maybe ([], False) (walkExpr ctes . locValue) (AST.specialFuncFilter sc)]
                    )
            AST.ExprCase ce ->
                combineStar $
                    maybe ([], False) (walkExpr ctes . locValue) (AST.caseOperand ce)
                        : maybe ([], False) (walkExpr ctes . locValue) (AST.caseElse ce)
                        : concat [[walkExpr ctes (locValue w), walkExpr ctes (locValue t)] | (w, t) <- AST.caseWhens ce]
            AST.ExprExists (L _ q) -> walkQuery ctes q
            AST.ExprIsNull _ (L _ e) -> walkExpr ctes e
            AST.ExprIsTrue _ (L _ e) -> walkExpr ctes e
            AST.ExprIsFalse _ (L _ e) -> walkExpr ctes e
            AST.ExprIsUnknown _ (L _ e) -> walkExpr ctes e
            AST.ExprIsDistinct _ (L _ l) (L _ r) -> combineStar [walkExpr ctes l, walkExpr ctes r]
            AST.ExprBetween _ (L _ e) (L _ l) (L _ h) ->
                combineStar [walkExpr ctes e, walkExpr ctes l, walkExpr ctes h]
            AST.ExprInList _ (L _ e) xs ->
                combineStar (walkExpr ctes e : [walkExpr ctes (locValue x) | x <- xs])
            AST.ExprInSubquery _ (L _ e) (L _ q) ->
                combineStar [walkExpr ctes e, walkQuery ctes q]
            AST.ExprLike _ _ (L _ e) (L _ p) esc ->
                combineStar
                    [ walkExpr ctes e
                    , walkExpr ctes p
                    , maybe ([], False) (walkExpr ctes . locValue) esc
                    ]
            AST.ExprQuantified _ _ (L _ l) (L _ r) -> combineStar [walkExpr ctes l, walkExpr ctes r]
            AST.ExprArray xs -> combineStar [walkExpr ctes (locValue x) | x <- xs]
            AST.ExprStruct xs ->
                combineStar (concat [[walkExpr ctes (locValue a), walkExpr ctes (locValue b)] | (a, b) <- xs])
            AST.ExprTuple xs -> combineStar [walkExpr ctes (locValue x) | x <- xs]
            AST.ExprSubquery (L _ q) -> walkQuery ctes q
            AST.ExprParen (L _ e) -> walkExpr ctes e
            AST.ExprCollate (L _ e) _ -> walkExpr ctes e
            AST.ExprInterval (L _ e) _ -> walkExpr ctes e
            AST.ExprWildcardModifier (L _ base) _ repls ->
                combineStar (walkExpr ctes base : [walkExpr ctes (locValue e) | (e, _) <- repls])
            AST.ExprWildcardApply (L _ base) (L _ fn) _ ->
                combineStar [walkExpr ctes base, walkExpr ctes fn]
            AST.ExprListComprehension (L _ body) _ (L _ listExpr) mCond ->
                combineStar
                    [ walkExpr ctes body
                    , walkExpr ctes listExpr
                    , maybe ([], False) (walkExpr ctes . locValue) mCond
                    ]
            _ -> ([], False)

-- ---------------------------------------------------------------------------
-- ASCII comparison helpers
-- ---------------------------------------------------------------------------

asciiLowerText :: Text -> Text
asciiLowerText = T.map (\c -> if isAsciiUpper c then toLower c else c)

shiftPair :: Int -> (Int, Int) -> (Int, Int)
shiftPair !offset (!s, !e) = (offset + s, offset + e)

asciiEqText :: Text -> Text -> Bool
asciiEqText a b = asciiLowerText a == asciiLowerText b

nameAsciiEq :: Core.Name -> Core.Name -> Bool
nameAsciiEq (Core.Name as) (Core.Name bs) =
    length as == length bs && and (zipWith (\(Core.Ident x) (Core.Ident y) -> asciiEqText x y) as bs)

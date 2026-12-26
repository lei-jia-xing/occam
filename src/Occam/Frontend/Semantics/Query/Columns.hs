-- | Output-column and read-mode classification for query analysis.
module Occam.Frontend.Semantics.Query.Columns (
    bareResultQueryTail,
    classifyQueryReadMode,
    provesConstantRowProjection,
    clickHouseAllColumn,
    completeExplicitBinaryOrder,
    isMySqlUserVarSelectInto,
    explicitPeerSortKeys,
    ordinaryResultQueryTail,
    isPlainTableRef,
    isBasePlainSelect,
    orderedSetInputs,
    queryBodyOutputColumns,
    queryPeerSortKeys,
    queryHasPositiveLimit,
    queryOutputColumns,
    materializedOutputPeerFeatures,
    queryOutputTypeBindings,
    queryInsertProjection,
    scalarValuesColumns,
    selectIntoDefinition,
    selectItemNonStarExpr,
    selectOutputColumns,
    simpleOrderPeerRead,
    boundSourceOrderRead,
    boundTableOrderRead,
    boundRawSourceColumn,
    PeerSourceRead (..),
    SortObservation (..),
    PeerSortKeys (..),
    simpleProjectionOrdinal,
    unwrapResultPeerOrder,
    updateVisitorReads,
) where

import Control.Monad (
    guard,
 )

import Control.Applicative ((<|>))
import Data.ByteString.Char8 qualified as BSC
import Data.List (transpose, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (
    fromMaybe,
    isJust,
    isNothing,
    mapMaybe,
    maybeToList,
 )

import Data.Set qualified as Set

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Numeric (readHex)
import Occam.Core.Schema qualified as Core

import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST

import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    definitionName,
    nameParts,
    relationRef,
 )

import Occam.Frontend.Lexer (LiteralKind (LitNumber))
import Occam.Frontend.Semantics.Expr (
    collectExprColParts,
    hasLocalAggregateExpr,
    isBinaryTextCollation,
    isExpandingProjection,
    isRowInvariantScalar,
    outerCollation,
    rawValueCollation,
    rawValueColumnName,
    sqliteBooleanInput,
 )
import Occam.Frontend.Semantics.Pure (
    dedupPreserve,
    explicitDuckPeerFeatures,
    isNonNullScalarLiteral,
    isUnconditionalCountExpr,
    outerWrittenCast,
    typeNameCoreRefs,
 )

import Occam.Frontend.Semantics.Query.Relations
import Occam.Frontend.Semantics.Query.Types
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Dialect (DialectProfile (..), SemanticsProfile (..))
import Occam.Parser.Types (SQLDialect (..))
import Text.Read (readMaybe)

-- | Convert visited physical relations into 'Core.ReadFact's for @UPDATE@ (skipping unreferenced unconditional targets).
updateVisitorReads ::
    VisitorState -> [ByteSpan] -> [ByteSpan] -> Bool -> Core.ReadMode -> [Core.ReadFact]
updateVisitorReads st excluded targetSpans isAll mode =
    mapMaybe build (visitorRelations st excluded)
    where
        wholeRows = visitorWholeRows st
        columns = visitorColumnReads st
        readModeFor = inputReadMode st mode
        build (ref, usage) =
            let isTarget = relSpan usage `elem` targetSpans
                readMode = case readModeFor usage of
                    -- A participating CTE can conservatively mark inputs
                    -- outside its own span. Keep a target order dependency
                    -- only when explicitly marked, not just through the CTE.
                    picked
                        | Core.unconditionalScanOrderRead picked
                        , isTarget
                        , all ((/= relSpan usage) . fst) (vsScanOrderInputs st) ->
                            mode
                        | otherwise -> picked
                isWholeRow = readsWholeHistory readMode || relationWholeRow ref usage wholeRows (vsAliases st)
                cols = if isWholeRow then [] else relationColumns ref usage columns wholeRows (vsAliases st)
             in if isAll && isTarget && null cols && not isWholeRow
                    then Nothing
                    else Just (Core.ReadFact ref readMode cols (relOnly usage))

-- ---------------------------------------------------------------------------
-- Query Output Columns, Read Modes, and SELECT INTO
-- ---------------------------------------------------------------------------

data SortProjection
    = FixedProjection
    | ColumnProjection !Core.Ident
    | ComputedProjection

-- Keep the written comparison separately even for fixed values:
-- a compound result can inherit a collation from a literal arm.
data SortSlot = SortSlot !SortProjection !Bool

sortSlots ::
    AnalysisContext ->
    Maybe AST.TableRef ->
    AST.SelectCore ->
    [Located AST.Expr] ->
    Maybe [(Integer, SortSlot)]
sortSlots ctx source sc keys = do
    exprs <- traverse (selectItemNonStarExpr ctx . locValue) (AST.selectItems sc)
    -- A plain aggregate without grouping is not a page of input rows.
    -- Its order-sensitive calls/bare representative are analyzed separately.
    guard
        ( isNothing (AST.selectGrouping sc)
            && not (any (hasLocalAggregateExpr ctx) (exprs ++ map locValue keys))
        )
    zip [1 ..] <$> traverse (sortProjectionSlot ctx source) exprs

sortProjectionSlot :: AnalysisContext -> Maybe AST.TableRef -> AST.Expr -> Maybe SortSlot
sortProjectionSlot ctx source projectedExpr
    | literalSlot value = slot FixedProjection
    | Just table <- source
    , Just name <- rawValueColumnName (ctxDialect ctx) value >>= sortSourceColumn ctx table =
        slot (ColumnProjection name)
    -- A source-free arm can still carry a correlated expression.
    -- SQLite TRUE/FALSE also have a possible column binding.
    | singleSlotSubquery value = slot ComputedProjection
    | Just (_ : _) <- collectExprColParts ctx value = slot ComputedProjection
    -- Constant values do not prove binary comparison. A scalar
    -- can inherit a collation from an operand inside the value.
    | isRowInvariantScalar ctx value = Just (SortSlot FixedProjection False)
    | otherwise = Nothing
    where
        (value, binary) = case rawValueCollation (ctxDialect ctx) projectedExpr of
            Just (L _ bare, collation) -> (bare, isBinaryTextCollation ctx collation)
            Nothing -> (projectedExpr, True)
        slot projected = Just (SortSlot projected binary)
        -- These are scalar projection slots even though their inputs
        -- cannot be determined by the local column collector.
        singleSlotSubquery AST.ExprSubquery {} = True
        singleSlotSubquery AST.ExprExists {} = True
        singleSlotSubquery AST.ExprInSubquery {} = True
        singleSlotSubquery (AST.ExprParen (L _ inner)) = singleSlotSubquery inner
        singleSlotSubquery (AST.ExprUnary AST.UnaryNot (L _ inner)) = singleSlotSubquery inner
        singleSlotSubquery _ = False
        literalSlot expr
            | isJust (sqliteBooleanInput ctx expr) = False
        literalSlot AST.ExprNull = True
        literalSlot (AST.ExprParen (L _ inner)) = literalSlot inner
        literalSlot (AST.ExprUnary op (L _ inner))
            | op `elem` [AST.UnaryNegate, AST.UnaryPositive] = literalSlot inner
        literalSlot expr = isNonNullScalarLiteral expr

sortSlotIsBinary :: SortSlot -> Bool
sortSlotIsBinary (SortSlot ComputedProjection _) = False
sortSlotIsBinary (SortSlot _ binary) = binary

-- VALUES has no local FROM rows to mark. It can still supply the
-- comparison of another corresponding arm. Demand binary evidence from
-- every written value at that position, not just the first tuple.
valuesComparisonSlots :: AnalysisContext -> [[Located AST.Expr]] -> Maybe [(Integer, SortSlot)]
valuesComparisonSlots ctx rows = do
    columns <- scalarValuesColumns ctx rows
    let binary value = maybe False sortSlotIsBinary (sortProjectionSlot ctx Nothing value)
    pure (zip [1 ..] [SortSlot FixedProjection (all binary column) | column <- columns])

scalarValuesColumns :: AnalysisContext -> [[Located AST.Expr]] -> Maybe [[AST.Expr]]
scalarValuesColumns ctx rows@(firstRow : restRows) = do
    guard (not (null firstRow) && all ((== length firstRow) . length) restRows)
    let columns = transpose (map (map locValue) rows)
    guard (not (any (any (isExpandingProjection (ctxDialect ctx))) columns))
    pure columns
scalarValuesColumns _ [] = Nothing

sortSourceColumn :: AnalysisContext -> AST.TableRef -> AST.Name -> Maybe Core.Ident
sortSourceColumn ctx source name = case tableFactorSource ctx source of
    Just table -> sourceColumnIdentifier ctx table name
    Nothing -> bareSortName ctx name

bareSortName :: AnalysisContext -> AST.Name -> Maybe Core.Ident
bareSortName ctx (AST.Name [L _ name]) = Just (canonicalIdent ctx IdentColumn name)
bareSortName _ _ = Nothing

writtenSortColumn :: AST.Expr -> Maybe AST.Name
writtenSortColumn (AST.ExprColumn (L _ name)) = Just name
writtenSortColumn (AST.ExprParen (L _ inner)) = writtenSortColumn inner
writtenSortColumn _ = Nothing

outputSortPosition :: AnalysisContext -> [(Core.Ident, Integer)] -> AST.Expr -> Maybe Integer
outputSortPosition ctx slots expr =
    case simpleProjectionOrdinal (ctxDialect ctx) expr of
        Just pos -> Just pos
        Nothing -> writtenSortColumn expr >>= bareSortName ctx >>= (`lookup` slots)

data SortObservation = RowSelection | ResultSequence

data PeerSortKeys
    = ExplicitPeerSortKeys ![Located AST.Expr]
    | AllPeerSortKeys

queryPeerSortKeys :: AST.Query -> PeerSortKeys
queryPeerSortKeys query = case locValue <$> AST.queryOrderBy query of
    Just AST.OrderByAll {} -> AllPeerSortKeys
    _ -> ExplicitPeerSortKeys (AST.queryOrderExpressions query)

explicitPeerSortKeys :: PeerSortKeys -> [Located AST.Expr]
explicitPeerSortKeys (ExplicitPeerSortKeys keys) = keys
explicitPeerSortKeys AllPeerSortKeys = []

-- A bare ORDER BY name may refer to an output alias. Do not add a
-- standalone sequence edge by guessing an incomplete output name list.
knownResultSortAliases :: SortObservation -> AnalysisContext -> Bool -> [Located AST.Expr] -> Bool
knownResultSortAliases RowSelection _ _ _ = True
knownResultSortAliases ResultSequence ctx named keys = named || not (any bareKey keys)
    where
        bareKey (L _ expr) =
            let key = maybe expr (locValue . fst) (outerCollation expr)
             in isJust (writtenSortColumn key >>= bareSortName ctx)

uncoveredSortPayload :: SortObservation -> Set.Set Integer -> [(Integer, SortSlot)] -> Bool
uncoveredSortPayload RowSelection used slots = any uncovered slots
    where
        uncovered (_, SortSlot FixedProjection _) = False
        uncovered (pos, _) = Set.notMember pos used
-- A visible sequence uses only known uncovered raw values as evidence.
-- A computed value without a comparison proof is not declared invariant;
-- the page case remains conservative for computed values.
uncoveredSortPayload ResultSequence used slots =
    let coveredColumns = coveredRawColumns used slots
     in or
            [ Set.notMember col coveredColumns
            | (_, SortSlot (ColumnProjection col) _) <- slots
            ]

coveredRawColumns :: Set.Set Integer -> [(Integer, SortSlot)] -> Set.Set Core.Ident
coveredRawColumns used slots =
    Set.fromList [column | (pos, SortSlot (ColumnProjection column) _) <- slots, Set.member pos used]

coverSameRawValues :: Set.Set Integer -> [(Integer, SortSlot)] -> Set.Set Integer
coverSameRawValues used slots =
    let columns = coveredRawColumns used slots
     in Set.fromList [pos | (pos, SortSlot (ColumnProjection column) _) <- slots, Set.member column columns]

{- | The row-producing input of a simple sort whose peers can differ.
Use the existing output names for aliases, and handle bare source keys
and ordinals in a single-input SELECT. Keep literal slots when numbering
outputs, and do not infer a comparison for a computed value from a
column it happens to read.
-}
data PeerSourceRead
    = ObserveSourceOrder !ScanOrderUse !ByteSpan
    | ObserveStoredPeers !ByteSpan ![Core.Ident]
    | ObservePredicateOrderWitnesss !ByteSpan ![Core.PredicateOrderWitness]

simpleOrderPeerRead ::
    AnalysisContext -> SortObservation -> AST.SelectCore -> PeerSortKeys -> Maybe PeerSourceRead
simpleOrderPeerRead ctx observation sc (ExplicitPeerSortKeys keys) = do
    (sourceSpan, observesPeers, raw) <- simpleOrderPeerEvidence ctx observation sc keys
    peerSourceRead sourceSpan observesPeers raw
simpleOrderPeerRead ctx observation sc AllPeerSortKeys = do
    (sourceSpan, source) <- simpleSortSource sc
    slots <- sortSlots ctx (Just source) sc []
    let binaryPositions = Set.fromList [pos | (pos, slot) <- slots, sortSlotIsBinary slot]
        covered = coverSameRawValues binaryPositions slots
    peerSourceRead
        sourceSpan
        (uncoveredSortPayload observation covered slots)
        (storedPeerColumns ctx source covered slots)

peerSourceRead :: ByteSpan -> Bool -> Maybe (ByteSpan, [Core.Ident]) -> Maybe PeerSourceRead
peerSourceRead span' True _ = Just (ObserveSourceOrder ScanOrderValue span')
peerSourceRead _ False stored = uncurry ObserveStoredPeers <$> stored

storedPeerColumns ::
    AnalysisContext ->
    AST.TableRef ->
    Set.Set Integer ->
    [(Integer, SortSlot)] ->
    Maybe (ByteSpan, [Core.Ident])
storedPeerColumns ctx source covered slots = do
    table <- storedPeerSource ctx source
    nonemptyStoredPeers table (Set.toList (coveredRawColumns covered slots))

storedPeerSource :: AnalysisContext -> AST.TableRef -> Maybe TableSource
storedPeerSource ctx source = do
    guard (not (hasColumnAliases source))
    tableFactorSource ctx source

nonemptyStoredPeers :: (Ord a) => TableSource -> [a] -> Maybe (ByteSpan, [a])
nonemptyStoredPeers table columns = do
    guard (not (null columns))
    pure (tsSpan table, dedupPreserve columns)

{- | Attach order evidence to a single named source. The catalog can
then check a stored comparison or whether a column shadows an alias.
-}
boundSourceOrderRead ::
    (Ord a) =>
    (ByteSpan -> [a] -> PeerSourceRead) ->
    AnalysisContext ->
    AST.SelectCore ->
    (TableSource -> [a]) ->
    Maybe PeerSourceRead
boundSourceOrderRead classify ctx sc choose = do
    (_, source) <- simpleSortSource sc
    boundTableOrderRead classify ctx source choose

-- | Other SELECT-like column consumers, such as PIVOT, share the same source proof.
boundTableOrderRead ::
    (Ord a) =>
    (ByteSpan -> [a] -> PeerSourceRead) ->
    AnalysisContext ->
    AST.TableRef ->
    (TableSource -> [a]) ->
    Maybe PeerSourceRead
boundTableOrderRead classify ctx source choose = do
    guard (null (AST.tableRefJoins source))
    table <- storedPeerSource ctx source
    uncurry classify <$> nonemptyStoredPeers table (choose table)

boundRawSourceColumn :: AnalysisContext -> TableSource -> AST.Expr -> Maybe Core.Ident
boundRawSourceColumn ctx source expr =
    rawValueColumnName (ctxDialect ctx) expr >>= sourceColumnIdentifier ctx source

-- For a stronger pre-order proof, count only written binary comparisons
-- of named values. An implicit source or projection collation is not
-- evidence that this earlier sort fixed the raw order of the arm.
completeExplicitBinaryOrder :: AnalysisContext -> AST.SelectCore -> [Located AST.Expr] -> Bool
completeExplicitBinaryOrder ctx sc keys =
    case simpleOrderPeerEvidence ctx RowSelection sc (filter binaryColumn keys) of
        Just (_, False, _) -> True
        _ -> False
    where
        binaryColumn (L _ expr) = case outerCollation expr of
            Just (L _ key, collation) -> isBinaryTextCollation ctx collation && isJust (writtenSortColumn key)
            Nothing -> False

simpleOrderPeerEvidence ::
    AnalysisContext ->
    SortObservation ->
    AST.SelectCore ->
    [Located AST.Expr] ->
    Maybe (ByteSpan, Bool, Maybe (ByteSpan, [Core.Ident]))
simpleOrderPeerEvidence ctx observation sc keys = do
    (sourceSpan, source) <- simpleSortSource sc
    guard (not (null keys))
    slots <- sortSlots ctx (Just source) sc keys
    let outputs = selectOutputColumns ctx sc
    guard (maybe True (\names -> Set.size (Set.fromList names) == length names) outputs)
    guard (knownResultSortAliases observation ctx (isJust outputs) keys)
    let outSlots = maybe [] (`zip` [1 ..]) outputs
        cover (L _ expr)
            | Just (L _ key, collation) <- outerCollation expr =
                if isBinaryTextCollation ctx collation then coverKey True key else []
            | otherwise = coverKey False expr
        coverSlot explicitBinary pos
            | Just (SortSlot (ColumnProjection _) projectedBinary) <- lookup pos slots
            , explicitBinary || projectedBinary =
                [pos]
            | otherwise = []
        coverKey explicitBinary (AST.ExprParen (L _ inner)) = coverKey explicitBinary inner
        coverKey explicitBinary expr
            | Just pos <- simpleProjectionOrdinal (ctxDialect ctx) expr =
                coverSlot explicitBinary pos
            | Just alias <- bareColumn expr
            , Just pos <- lookup alias outSlots =
                coverSlot explicitBinary pos
            -- A bare key can bind to the output. When an output
            -- name is not known, do not guess that it is a source key.
            | isNothing outputs, isJust (bareColumn expr) = []
            | Just name <- writtenSortColumn expr >>= sortSourceColumn ctx source =
                [pos | (pos, SortSlot (ColumnProjection input) _) <- slots, input == name]
            | otherwise = []
        used = Set.fromList (concatMap cover keys)
    pure
        (sourceSpan, uncoveredSortPayload observation used slots, storedPeerColumns ctx source used slots)
    where
        bareColumn expr = writtenSortColumn expr >>= bareSortName ctx

simpleSortSource :: AST.SelectCore -> Maybe (ByteSpan, AST.TableRef)
simpleSortSource sc = do
    AST.FromClause [L sourceSpan source] <- AST.selectFrom sc
    guard (null (AST.tableRefJoins source))
    pure (sourceSpan, source)

{- | A wrapper without a tail does not replace the ordering of its body.
The parser's WITH bindings still belong to the original visited scope.
-}
bareResultQueryTail :: AST.Query -> Bool
bareResultQueryTail query =
    unpagedResultQueryTail query && isNothing (AST.queryOrderBy query)

unpagedResultQueryTail :: AST.Query -> Bool
unpagedResultQueryTail query =
    ordinaryResultQueryTail query
        && isNothing (AST.queryLimit query)
        && isNothing (AST.queryOffset query)
        && isNothing (AST.queryFetch query)

ordinaryResultQueryTail :: AST.Query -> Bool
ordinaryResultQueryTail query =
    isNothing (AST.queryLimitBy query)
        && isNothing (AST.queryRowsExamined query)
        && null (AST.queryFor query)
        && isNothing (AST.querySettings query)
        && isNothing (AST.queryFormat query)

-- For DuckDB, an unpaged sort on a subset of the same projected
-- comparisons cannot split peers left by the stronger sort. Keep
-- that stronger key set when observing the source. Bare names use
-- a unique direct output list, and an inner qualified key must be
-- an explicitly projected qualified column of its own source.
unwrapResultPeerOrder ::
    AnalysisContext -> PeerSortKeys -> Located AST.QueryBody -> (Located AST.QueryBody, PeerSortKeys)
unwrapResultPeerOrder ctx rootOrder rootBody = unwrap rootOrder rootBody
    where
        positions width resolve = \case
            ExplicitPeerSortKeys keys -> do
                slots <- traverse (resolve . locValue) keys
                guard (not (null slots))
                pure (Set.fromList slots)
            AllPeerSortKeys -> do
                count <- width
                guard (count > 0)
                pure (Set.fromDistinctAscList [1 .. count])
        directSelect (L _ body) = case body of
            AST.QueryBodySelect sc -> Just sc
            AST.QueryBodyFrom sc -> Just sc
            _ -> Nothing
        -- Unlike output aliases, the width does not depend on how DuckDB
        -- names an anonymous expression. Do not count expanding slots or
        -- align a set whose positions are built by name.
        fixedWidth located@(L _ body) = case body of
            AST.QueryBodyParen (L _ nested) -> fixedWidth (AST.queryBody nested)
            AST.QueryBodySet op _ left right
                | op /= AST.SetUnionByName -> do
                    leftWidth <- fixedWidth left
                    rightWidth <- fixedWidth right
                    guard (leftWidth == rightWidth)
                    pure leftWidth
            AST.QueryBodyValues rows -> toInteger . length <$> scalarValuesColumns ctx rows
            _ -> do
                sc <- directSelect located
                toInteger . length <$> traverse (selectItemNonStarExpr ctx . locValue) (AST.selectItems sc)
        directNames queryBody = case locValue queryBody of
            AST.QueryBodyParen (L _ nested)
                | unpagedResultQueryTail nested -> directNames (AST.queryBody nested)
            _ -> directSelect queryBody >>= selectOutputColumns ctx
        namedSlots = do
            names <- directNames rootBody
            guard (Set.size (Set.fromList names) == length names)
            pure (zip names [1 ..])
        qualifiedName expr = do
            name@(AST.Name (_ : _ : _)) <- writtenSortColumn expr
            pure name
        qualifiedSlots inner = fromMaybe [] $ do
            sc <- directSelect (AST.queryBody inner)
            (_, source) <- simpleSortSource sc
            table <- tableFactorSource ctx source
            exprs <- traverse (selectItemNonStarExpr ctx . locValue) (AST.selectItems sc)
            pure
                [ (key, pos)
                | (pos, expr) <- zip [1 ..] exprs
                , Just name <- [qualifiedName expr]
                , isJust (sourceColumnIdentifier ctx table name)
                , Just key <- [nameParts ctx IdentColumn name]
                ]
        refinedPeerKeys outerOrder inner
            | AllPeerSortKeys <- outerOrder, AllPeerSortKeys <- innerOrder = Just outerOrder
            | otherwise = match [] <|> (namedSlots >>= match)
            where
                innerOrder = queryPeerSortKeys inner
                width = fixedWidth (AST.queryBody inner)
                qualified = qualifiedSlots inner
                match names =
                    let normal = outputSortPosition ctx names
                        inside expr = case normal expr of
                            Just pos -> Just pos
                            Nothing -> do
                                name <- qualifiedName expr >>= nameParts ctx IdentColumn
                                [pos] <- pure [slot | (key, slot) <- qualified, key == name]
                                pure pos
                     in do
                            outer <- positions width normal outerOrder
                            nested <- positions width inside innerOrder
                            if nested `Set.isSubsetOf` outer
                                then Just outerOrder
                                else
                                    if outer `Set.isSubsetOf` nested
                                        then Just innerOrder
                                        else Nothing
        unwrap order (L _ (AST.QueryBodyParen (L _ inner)))
            | bareResultQueryTail inner = unwrap order (AST.queryBody inner)
            | unpagedResultQueryTail inner
            , Just refined <- refinedPeerKeys order inner =
                unwrap refined (AST.queryBody inner)
        unwrap order body = (body, order)

data CompoundArmNames
    = SelectArmNames !(Maybe [Core.Ident])
    | ValuesArmNames !ValuesTupleExtent

data ValuesTupleExtent = OneTuple | ManyTuples

{- | A sorted positional compound can choose among peers inside an input
arm. Only report inputs whose projected slots can be inspected. Other arms
can still have opaque scalars or single-result aggregates; that blocks
comparison proofs, not the row-order evidence from a known sibling.
-}
orderedSetInputs ::
    AnalysisContext -> SortObservation -> Located AST.QueryBody -> PeerSortKeys -> [PeerSourceRead]
orderedSetInputs ctx observation body@(L _ AST.QueryBodySet {}) orderKeys = fromMaybe [] $ do
    arms@((_, firstNames, _) : _) <- collect True body
    let armSlots (_, _, slots) = slots
    firstKnown : remainingKnown <- pure (mapMaybe armSlots arms)
    let width = length firstKnown
        keys = explicitPeerSortKeys orderKeys
        allOutputs = case orderKeys of
            AllPeerSortKeys -> True
            ExplicitPeerSortKeys _ -> False
    guard (width > 0 && all ((== width) . length) remainingKnown && (allOutputs || not (null keys)))
    let selectNames maybeColumns = do
            cols <- maybeColumns
            guard (length cols == width && Set.size (Set.fromList cols) == width)
            pure (zip cols [1 ..])
        generated prefix start =
            zip [Core.Ident (prefix <> T.pack (show n)) | n <- [start .. start + width - 1]] [1 ..]
        names = fromMaybe [] namesProof
        namesProof = case firstNames of
            SelectArmNames columns -> selectNames columns
            -- Scoped to standalone result sequences. A page already
            -- retains unresolved peer moves; binding the name here would
            -- otherwise turn a declared, unknown collation into proof
            -- that a complete page key is binary.
            ValuesArmNames extent -> case (observation, arms) of
                (ResultSequence, [_, (_, SelectArmNames columns, _)]) -> do
                    namedRight <- selectNames columns
                    pure $ case (ctxDialect ctx, extent) of
                        -- DuckDB binds its VALUES colN names first.
                        (DuckDB, _) -> generated "col" 0 ++ namedRight
                        -- SQLite multi-tuple VALUES may bind columnN on
                        -- the left instead of the right alias. Either
                        -- interpretation must identify the same slot
                        -- before the name can prove coverage.
                        (SQLite, ManyTuples) ->
                            let possibleLeft = generated "column" 1
                             in [(name, pos) | (name, pos) <- namedRight, maybe True (== pos) (lookup name possibleLeft)]
                        _ -> namedRight
                (ResultSequence, _ : right@(_ : _ : _))
                    | flatUnionAll body -> do
                        let rightNames (_, SelectArmNames columns, Just _) = Just (selectNames columns)
                            rightNames _ = Nothing
                        namesByArm <- traverse rightNames right
                        -- An unnamed output does not prevent observing
                        -- order, but its binding cannot prove coverage.
                        pure $ case sequence namesByArm of
                            Nothing -> []
                            Just namedArms ->
                                let namedRight = concat namedArms
                                    rightLabels = Set.fromList (map fst namedRight)
                                    possibleLeft = case (ctxDialect ctx, extent) of
                                        (DuckDB, _) -> generated "col" 0
                                        (SQLite, ManyTuples) -> filter ((`Set.member` rightLabels) . fst) (generated "column" 1)
                                        _ -> []
                                    possibleSlots =
                                        Map.fromListWith Set.union [(name, Set.singleton pos) | (name, pos) <- possibleLeft ++ namedRight]
                                 in [(name, pos) | (name, slots) <- Map.toList possibleSlots, [pos] <- [Set.toList slots]]
                _ -> Nothing
        position = outputSortPosition ctx names
        sortKey (L _ expr)
            | Just (L _ key, collation) <- outerCollation expr =
                if isBinaryTextCollation ctx collation then (,True) <$> position key else Nothing
            | otherwise = (,False) <$> position expr
        binarySlot pos layout = maybe False sortSlotIsBinary (layout >>= lookup pos)
        -- A result slot can inherit a nonbinary collation from another
        -- arm, including a literal in DuckDB or an SQLite right arm
        -- when the left expression supplies no collation. Unless the
        -- sort overrides it, do not choose one arm's comparator here.
        suitable (pos, explicitBinary) = explicitBinary || all (binarySlot pos . armSlots) arms
        positions = map fst (filter suitable candidates)
        candidates
            | allOutputs = [(pos, False) | (pos, _) <- firstKnown]
            | otherwise = mapMaybe sortKey keys
        covered slots =
            let raw =
                    Set.fromList [pos | pos <- positions, Just (SortSlot (ColumnProjection _) _) <- [lookup pos slots]]
             in if allOutputs then coverSameRawValues raw slots else raw
    guard (knownResultSortAliases observation ctx (isJust namesProof) keys)
    pure
        [ readUse
        | (Just source, _, Just projection) <- arms
        , let slots = covered projection
        , Just readUse <-
            [ peerSourceRead
                (locSpan source)
                (uncoveredSortPayload observation slots projection)
                (storedPeerColumns ctx (locValue source) slots projection)
            ]
        ]
    where
        flatUnionAll (L _ (AST.QueryBodySet AST.SetUnion AST.SetAll left right)) =
            flatUnionAll left && terminalArm right
        flatUnionAll queryBody = terminalArm queryBody
        terminalArm (L _ value) = case value of
            AST.QueryBodyParen (L _ inner)
                | ctxDialect ctx == DuckDB
                , ordinaryResultQueryTail inner ->
                    terminalArm (AST.queryBody inner)
            AST.QueryBodyValues {} -> True
            AST.QueryBodySelect {} -> True
            AST.QueryBodyFrom {} -> ctxDialect ctx == DuckDB
            _ -> False

        collect observes (L _ (AST.QueryBodySet op quantifier left right))
            | Just observesRight <- rightInputOrder op quantifier =
                (++) <$> collect observes left <*> collect (observes && observesRight) right
        -- An arm's own sort/page changes its rows, not its output slots.
        -- Its page is analyzed separately by the ordinary query visitor.
        collect observes (L _ (AST.QueryBodyParen (L _ inner)))
            | ctxDialect ctx == DuckDB
            , ordinaryResultQueryTail inner =
                collect observes (AST.queryBody inner)
        collect _ (L _ (AST.QueryBodyValues rows))
            | ctxDialect ctx `elem` [SQLite, DuckDB] = do
                layout <- valuesComparisonSlots ctx rows
                let extent = case rows of
                        [_] -> OneTuple
                        _ -> ManyTuples
                pure [(Nothing, ValuesArmNames extent, Just layout)]
        collect observes (L _ (AST.QueryBodySelect sc)) = arm observes sc
        collect observes (L _ (AST.QueryBodyFrom sc))
            | ctxDialect ctx == DuckDB = arm observes sc
        collect _ _ = Nothing

        -- DuckDB's distinct INTERSECT and EXCEPT select left rows by
        -- right-side membership; the right scan is not a row supplier.
        rightInputOrder AST.SetUnion AST.SetAll = Just True
        rightInputOrder AST.SetUnion _
            | ctxDialect ctx == DuckDB = Just True
        rightInputOrder op quantifier
            | ctxDialect ctx == DuckDB
            , quantifier /= AST.SetAll
            , op `elem` [AST.SetIntersect, AST.SetExcept] =
                Just False
        rightInputOrder _ _ = Nothing
        arm observes sc = do
            source <- case AST.selectFrom sc of
                Nothing -> Just Nothing
                Just (AST.FromClause [ref@(L _ src)]) | null (AST.tableRefJoins src) -> Just (Just ref)
                _ -> Nothing
            let layout = sortSlots ctx (locValue <$> source) sc []
                names = layout >> selectOutputColumns ctx sc
            pure [(if observes then source else Nothing, SelectArmNames names, layout)]
orderedSetInputs _ _ _ _ = []

{- | A written positive projection position, not a folded constant.
SQLite binds unary plus and positive hexadecimal integer spellings as
positions; DuckDB does not treat a unary-plus expression as a position.
-}
simpleProjectionOrdinal :: SQLDialect -> AST.Expr -> Maybe Integer
simpleProjectionOrdinal dialect (AST.ExprParen (L _ inner)) =
    simpleProjectionOrdinal dialect inner
simpleProjectionOrdinal SQLite (AST.ExprUnary AST.UnaryPositive (L _ inner)) =
    simpleProjectionOrdinal SQLite inner
simpleProjectionOrdinal dialect (AST.ExprLiteral (AST.Literal LitNumber raw))
    | Just pos <- readPosition token
    , 1 <= pos =
        Just pos
    where
        token
            | dialect `elem` [SQLite, DuckDB] = BSC.filter (/= '_') raw
            | otherwise = raw
        readPosition bytes
            | dialect == SQLite
            , BSC.take 2 bytes `elem` ["0x", "0X"] =
                -- SQLite counts significant digits for its 64-bit limit.
                let digits = BSC.dropWhile (== '0') (BSC.drop 2 bytes)
                 in do
                        guard (BSC.length digits <= 16)
                        case readHex (BSC.unpack digits) of
                            [(pos, "")] | pos <= 0x7fffffffffffffff -> Just pos
                            _ -> Nothing
            | Just (pos, rest) <- BSC.readInteger bytes
            , BSC.null rest =
                Just pos
            | otherwise = Nothing
simpleProjectionOrdinal _ _ = Nothing

-- | Closed-world output columns of a single @SELECT@ projection, or 'Nothing' on wildcards/expressions without alias.
selectOutputColumns :: AnalysisContext -> AST.SelectCore -> Maybe [Core.Ident]
selectOutputColumns ctx sc = do
    cols <- traverse itemIdent items
    -- DuckDB may uniquify repeated names in a catalog definition.
    guard (not (any hasPrefix items) || Set.size (Set.fromList cols) == length cols)
    pure cols
    where
        items = AST.selectItems sc
        hasPrefix = maybe False (isJust . AST.aliasPrefixColon . locValue) . AST.selectItemAlias . locValue
        itemIdent (L sp si) = case AST.selectItemAlias si of
            Nothing
                | ctxDialect ctx == PostgreSQL
                , AST.ExprParen inner <- locValue (AST.selectItemExpr si) ->
                    itemIdent (L sp si {AST.selectItemExpr = inner})
            Just (L _ al)
                | ctxDialect ctx `elem` [DuckDB, ClickHouse]
                , isExpandingProjection (ctxDialect ctx) (locValue (AST.selectItemExpr si)) ->
                    Nothing
                | isJust (AST.aliasPrefixColon al)
                , not (AST.knownScalarOutput (locValue (AST.selectItemExpr si))) ->
                    Nothing
            _ -> canonicalIdent ctx IdentColumn . locValue <$> AST.writtenOutputName si

-- | Closed-world output columns of a 'AST.QueryBody'.
queryBodyOutputColumns :: AnalysisContext -> AST.QueryBody -> Maybe [Core.Ident]
queryBodyOutputColumns ctx = \case
    AST.QueryBodySelect sc -> selectOutputColumns ctx sc
    AST.QueryBodyParen (L _ q) -> queryOutputColumns ctx q
    AST.QueryBodySet AST.SetUnionByName _ (L _ left) (L _ right) ->
        dedupPreserve <$> ((++) <$> queryBodyOutputColumns ctx left <*> queryBodyOutputColumns ctx right)
    AST.QueryBodySet _ _ (L _ left) (L _ right) -> do
        cols <- queryBodyOutputColumns ctx left
        case queryBodyOutputColumns ctx right of
            Just rCols | length rCols /= length cols -> Nothing
            _ -> Just cols
    _ -> Nothing

-- | Closed-world output columns of a 'AST.Query'.
queryOutputColumns :: AnalysisContext -> AST.Query -> Maybe [Core.Ident]
queryOutputColumns ctx = queryBodyOutputColumns ctx . locValue . AST.queryBody

{- | A materialized DuckDB SELECT can expose the guaranteed type of an
explicit outer cast without inferring expression types. Only a closed
projection with distinct bound output names may attach storage facts.
Sets, expansions, and ordinary uncast expressions are not inferred.
-}
materializedOutputPeerFeatures ::
    AnalysisContext -> AST.Query -> [(Core.Ident, [Core.ColumnStorageFeature])]
materializedOutputPeerFeatures ctx
    | ctxDialect ctx == DuckDB = go
    | otherwise = const []
    where
        go query = case locValue (AST.queryBody query) of
            AST.QueryBodyParen (L _ q) -> go q
            AST.QueryBodySelect sc
                | Just names <- selectOutputColumns ctx sc
                , Set.size (Set.fromList names) == length names
                , let exprs = [locValue (AST.selectItemExpr item) | L _ item <- AST.selectItems sc]
                , all AST.knownScalarOutput exprs ->
                    [ (name, features)
                    | (name, expr) <- zip names exprs
                    , let features = explicitDuckPeerFeatures ctx expr
                    , not (null features)
                    ]
            _ -> []

{- | Preserve storage type candidates from explicit outer casts and
direct projections of physical inputs. With several inputs, only a unique
qualified source supplies a column type. An inner expression or a set
operation can choose a different type; a CTE name is not a catalog source.
-}
queryOutputTypeBindings ::
    AnalysisContext -> [Core.Ident] -> AST.Query -> [Core.QueryOutputTypeBinding]
queryOutputTypeBindings ctx cols query
    | null cols
    , [(True, [Core.QueryWholeColumnTypes ref])] <- slots =
        [Core.CopyQueryColumnNames ref]
    -- A scalar output list lines up with known names. Other expansions
    -- can still contribute storage type candidates, but not by position.
    | length cols == length slots
    , not (any fst slots) =
        [ Core.NamedQueryOutput col (dedupPreserve refs) | (col, (_, refs)) <- zip cols slots, not (null refs)
        ]
    | otherwise =
        [Core.UnnamedQueryOutputs refs | let refs = dedupPreserve (concatMap snd slots), not (null refs)]
    where
        slots = queryTypeProjection ctx query

-- A one-column expression can have the same read lineage as a directly
-- writable column. Require the direct reference itself, including its
-- qualifier, before mapping INSERT inputs back to the source.
queryInsertProjection :: AnalysisContext -> AST.Query -> Maybe [Core.ViewInsertProjection]
queryInsertProjection ctx query = do
    guard
        (ctxDialect ctx == PostgreSQL && isNothing (AST.queryWith query) && unpagedResultQueryTail query)
    AST.QueryBodySelect sc <- pure (locValue (AST.queryBody query))
    -- WHERE, ORDER BY and ALL do not prevent automatic updates.
    guard (AST.selectQuantifier sc `elem` [AST.SelectDefault, AST.SelectAll])
    guard (isPlainSingleFrom sc && isPlainSelectSkeleton sc)
    traverse (itemProjection sc) (zip (AST.selectItems sc) (queryTypeProjection ctx query))
    where
        itemProjection sc (item@(L _ si), (_, refs)) =
            let outputName = case selectOutputColumns ctx sc {AST.selectItems = [item]} of
                    Just [name] -> Just name
                    _ -> Nothing
                scalar source = Just (Core.ProjectColumn outputName source)
             in case refs of
                    [Core.QueryWholeColumnTypes _] -> Just Core.ProjectStar
                    [Core.QueryColumnType column] -> scalar (Just (Core.sourceColumnName column))
                    [Core.QueryRowOrColumnType column] -> scalar (Just (Core.sourceColumnName column))
                    _ | AST.knownScalarOutput (locValue (AST.selectItemExpr si)) -> scalar Nothing
                    _ -> Nothing

queryTypeProjection :: AnalysisContext -> AST.Query -> [(Bool, [Core.QueryOutputTypeRef])]
queryTypeProjection ctx
    | ctxDialect ctx == PostgreSQL = go True
    | otherwise = const []
    where
        go allowColumns query =
            let direct = allowColumns && isNothing (AST.queryWith query)
             in case locValue (AST.queryBody query) of
                    AST.QueryBodySelect sc ->
                        let outputExprs = [locValue (AST.selectItemExpr si) | L _ si <- AST.selectItems sc]
                            projectColumn = if direct then outputColumns sc else const Nothing
                         in [ (isExpandingProjection PostgreSQL expr, outputCast expr ++ maybeToList (projectColumn expr))
                            | expr <- outputExprs
                            ]
                    AST.QueryBodyParen (L _ q) -> go direct q
                    AST.QueryBodyTable (L _ name) _
                        | direct -> [(True, map Core.QueryWholeColumnTypes (maybeToList (relationRef ctx name)))]
                    _ -> []
        outputCast = maybe [] (map Core.QueryCastType . typeNameCoreRefs ctx . snd) . outerWrittenCast
        outputColumns sc =
            fromMaybe (qualifiedOutput sc) $ do
                AST.FromClause [L _ tr] <- AST.selectFrom sc
                guard (isPlainTableRef tr && null (AST.tableRefJoins tr))
                AST.TableSourceName (L _ named) <- pure (locValue (AST.tableRefSource tr))
                ref <- relationRef ctx named
                parts <- nameParts ctx IdentRelation named
                case AST.tableRefAlias tr of
                    Just (L _ a) -> do
                        guard (null (AST.aliasColumns a))
                        let alias = canonicalIdent ctx IdentRelation (locValue (AST.aliasName a))
                        pure (project ref [[alias]] alias)
                    Nothing -> do
                        (_, base) <- unsnoc parts
                        pure (project ref [parts, [base]] base)
        qualifiedOutput sc =
            let directSource tr = isPlainTableRef tr && not (hasColumnAliases tr)
                sources = maybe [] (fromSourcesMatching directSource ctx) (AST.selectFrom sc)
             in projectQualified sources
        projectQualified sources (AST.ExprParen (L _ expr)) = projectQualified sources expr
        projectQualified sources (AST.ExprColumn (L _ (AST.Name parts))) = do
            (prefix, L _ col) <- unsnoc parts
            guard (not (null prefix))
            source <- findUniqueSource ctx (AST.Name prefix) sources
            ref <- relationRef ctx (tsName source)
            pure (Core.QueryColumnType (Core.SourceColumn ref (canonicalIdent ctx IdentColumn col)))
        projectQualified _ _ = Nothing
        project ref qualifiers alias (AST.ExprParen (L _ expr)) = project ref qualifiers alias expr
        project ref _ _ AST.ExprStar = Just (Core.QueryWholeColumnTypes ref)
        project ref qualifiers _ (AST.ExprQualifiedStar (L _ named)) = do
            qualifier <- nameParts ctx IdentRelation named
            guard (qualifier `elem` qualifiers)
            pure (Core.QueryWholeColumnTypes ref)
        project ref qualifiers alias (AST.ExprColumn (L _ named)) = do
            parts <- nameParts ctx IdentColumn named
            (prefix, col) <- unsnoc parts
            guard (null prefix || prefix `elem` qualifiers)
            let source = Core.SourceColumn ref col
            pure
                ( if null prefix && col == alias
                    then Core.QueryRowOrColumnType source
                    else Core.QueryColumnType source
                )
        project _ _ _ _ = Nothing

isPlainTableRef :: AST.TableRef -> Bool
isPlainTableRef tr =
    isNothing (AST.tableRefSample tr)
        && not (AST.tableRefFinal tr)
        && isNothing (AST.tableRefSystemTime tr)
        && not (AST.tableRefHasMySQLModifiers tr)
        && case locValue (AST.tableRefSource tr) of
            AST.TableSourceName _ -> True
            _ -> False

selectItemNonStarExpr :: AnalysisContext -> AST.SelectItem -> Maybe AST.Expr
selectItemNonStarExpr ctx si = do
    let e = locValue (AST.selectItemExpr si)
    guard (not (isExpandingProjection (ctxDialect ctx) e))
    pure e

-- | Classify query inputs, excluding a view definition's target if present.
classifyQueryReadMode :: AnalysisContext -> AST.Query -> VisitorState -> [ByteSpan] -> Core.ReadMode
classifyQueryReadMode ctx query st excluded
    | complexReadContext query st excluded = Core.ReadData
    | AST.QueryBodySelect sc <- locValue (AST.queryBody query) =
        if isNothing (AST.queryLimit query)
            && isNothing (AST.queryOffset query)
            && isUnconditionalRowCountSelect sc
            then Core.ReadRowCount
            else
                if isPureExistenceSelectWithLimit sc || isPureExistenceExistsQuery sc
                    then Core.ReadRowExistence
                    else Core.ReadData
    | otherwise = Core.ReadData
    where
        isUnconditionalRowCountSelect sc =
            plainRowProjection st sc && checkItems False (AST.selectItems sc)
            where
                checkItems hasCount [] = hasCount
                checkItems hasCount (L _ item : rest) = case selectItemNonStarExpr ctx item of
                    Nothing -> False
                    Just expr
                        | isUnconditionalCountExpr ctx expr (ctxPureTableEnabled ctx) -> checkItems True rest
                        | isNonNullScalarLiteral expr -> checkItems hasCount rest
                        | otherwise -> False

        isPureExistenceSelectWithLimit sc =
            queryHasPositiveLimit query
                && plainRowProjection st sc
                && all (maybe False isNonNullScalarLiteral . selectItemNonStarExpr ctx . locValue) (AST.selectItems sc)

        isPureExistenceExistsQuery sc =
            isNothing (AST.queryLimit query)
                && isNothing (AST.queryOffset query)
                && isNothing (AST.selectFrom sc)
                && isBasePlainSelect sc
                && case AST.selectItems sc of
                    [L _ item]
                        | Just (AST.ExprExists (L _ subq)) <- selectItemNonStarExpr ctx item
                        , isNothing (AST.queryWith subq)
                        , isNothing (AST.queryOrderBy subq)
                        , isNothing (AST.queryLimit subq)
                        , isNothing (AST.queryOffset subq)
                        , isNothing (AST.queryFetch subq)
                        , null (AST.queryFor subq)
                        , isNothing (AST.querySettings subq)
                        , isNothing (AST.queryFormat subq)
                        , AST.QueryBodySelect inner <- locValue (AST.queryBody subq) ->
                            isBasePlainSelect inner && isPlainSingleFrom inner
                    _ -> False

{- | Positive evidence for column-free constant projections. This is only
consumed by SQLite view lint, not by the reducer's query read modes.
-}
provesConstantRowProjection :: AnalysisContext -> AST.Query -> VisitorState -> [ByteSpan] -> Bool
provesConstantRowProjection ctx query st excluded
    | not (complexReadContext query st excluded)
    , isNothing (AST.queryLimit query)
    , isNothing (AST.queryOffset query)
    , AST.QueryBodySelect sc <- locValue (AST.queryBody query) =
        plainRowProjection st sc
            && all (maybe False isNonNullScalarLiteral . selectItemNonStarExpr ctx . locValue) (AST.selectItems sc)
    | otherwise = False

complexReadContext :: AST.Query -> VisitorState -> [ByteSpan] -> Bool
complexReadContext query st excluded =
    vsMariaDBRowsExamined st
        || isJust (AST.queryWith query)
        || isJust (AST.queryOrderBy query)
        || isJust (AST.queryLimitBy query)
        || isJust (AST.queryFetch query)
        || not (null (AST.queryFor query))
        || isJust (AST.querySettings query)
        || isJust (AST.queryFormat query)
        || vsUnmodeledTableSource st
        || not (null (vsUnmodeledRelationSpans st))
        || not (null (vsMySQLTableAccess st))
        || not (null (vsMariaDBSystemTime st))
        || length (filter ((`notElem` excluded) . relSpan) (vsRelations st)) /= 1

isPlainSingleFrom :: AST.SelectCore -> Bool
isPlainSingleFrom sc = case AST.selectFrom sc of
    Just (AST.FromClause [L _ tr]) -> null (AST.tableRefJoins tr) && isPlainTableRef tr
    _ -> False

isBasePlainSelect :: AST.SelectCore -> Bool
isBasePlainSelect sc =
    isPlainSelectSkeleton sc
        && isNothing (AST.selectWhere sc)
        && AST.selectQuantifier sc == AST.SelectDefault

isPlainSelectSkeleton :: AST.SelectCore -> Bool
isPlainSelectSkeleton sc =
    isNothing (AST.selectInto sc)
        && isNothing (AST.selectHaving sc)
        && isNothing (AST.selectQualify sc)
        && isNothing (AST.selectSample sc)
        && isNothing (AST.selectPrewhere sc)
        && null (AST.selectWindows sc)
        && isNothing (AST.selectGrouping sc)

-- A syntactic literal can still have a column binding (e.g.
-- SQLite TRUE). Never discard a read recorded by the visitor.
plainRowProjection :: VisitorState -> AST.SelectCore -> Bool
plainRowProjection st sc =
    null (vsColumns st)
        && isBasePlainSelect sc
        && isPlainSingleFrom sc
        && not (null (AST.selectItems sc))

queryHasPositiveLimit :: AST.Query -> Bool
queryHasPositiveLimit query =
    isNothing (AST.queryOffset query)
        && case AST.queryLimit query of
            Just (L _ (AST.LimitClause (L _ (AST.ExprLiteral (AST.Literal _ raw))) Nothing False AST.LimitRows)) ->
                maybe False (> (0 :: Integer)) (readMaybe (T.unpack (TE.decodeUtf8 raw)))
            _ -> False

-- | Extract 'Core.TableDef' for PostgreSQL @SELECT ... INTO [TEMP] table@.
selectIntoDefinition :: AnalysisContext -> AST.Query -> AST.SelectCore -> Maybe Core.TableDef
selectIntoDefinition ctx query sc
    | ctxDialect ctx /= PostgreSQL = Nothing
    | Just (L _ (AST.SelectInto (L _ targetName) scope _)) <- AST.selectInto sc = do
        let declaredTemp = scope == AST.SelectIntoTemporary
        (name, temporary) <- definitionName ctx declaredTemp targetName
        let cols = fromMaybe [] (selectOutputColumns ctx sc)
            colDefs =
                [ Core.ColumnDef col False Core.NoColumnDefault False [] [] []
                | col <- cols
                ]
            transactional = semTableTransactional (dialectSemantics (ctxProfile ctx)) temporary
        pure
            Core.TableDef
                { Core.tableName = name
                , Core.tableTemporary = temporary
                , Core.tableRollbackPolicy = Just (Core.tableRollbackFromTransactional transactional)
                , Core.tableColumns = colDefs
                , Core.tableConstraints = []
                , Core.tableSources = []
                , Core.tableFromQuery = True
                , Core.tableQueryTypeReferences = queryOutputTypeBindings ctx cols query
                , Core.tableLike = []
                , Core.tablePartitionParent = Nothing
                , Core.tableInheritParents = []
                , Core.tableOnCommit = Nothing
                , Core.tableSqliteStorage = Nothing
                , Core.tableStorageReadOrigin = Nothing
                , Core.tableCheckAlterPolicy = Nothing
                , Core.tableWritesMayChangeLayout = False
                , Core.tableKeyColumns = Set.empty
                , Core.tableSqliteVirtualModule = Nothing
                , Core.tableIfNotExists = False
                , Core.tableOrReplace = False
                }
    | otherwise = Nothing

-- | True when @query@ is a MySQL/MariaDB @SELECT ... INTO \@user_var@.
isMySqlUserVarSelectInto :: AnalysisContext -> AST.Query -> Bool
isMySqlUserVarSelectInto ctx query =
    ctxDialect ctx `elem` [MySQL, MariaDB]
        && case locValue (AST.queryBody query) of
            AST.QueryBodySelect sc
                | Just (L _ (AST.SelectIntoUserVars vars)) <- AST.selectInto sc -> not (null vars)
            _ -> False

clickHouseAllColumn :: AST.NamePart
clickHouseAllColumn = AST.NamePart "all" False

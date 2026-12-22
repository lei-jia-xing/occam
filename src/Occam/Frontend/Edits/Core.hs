-- | Core edit accumulator, list/chunk helpers, clause/type emission, and recursive predicate tracking.
module Occam.Frontend.Edits.Core (
    EditEnv (..),
    EditM,
    runEditM,
    StatementEditPlan (..),
    askCtx,
    askTokens,
    askSource,
    absTuple,
    sliceAbs,
    plainSelect,

    -- * Edit emission
    addEditBytes,
    addClauseEdit,
    addExprEdit,
    addLowYieldExprEdit,
    addEditBytesWithFlags,
    markEditsTopProjection,
    mapEmittedEdits,
    separateDeletionTokens,
    addRecursivePredicateSpans,
    markLastEditRecursiveIf,
    markPositionalJoin,
    suppressStatementEdits,
    protectIfPositionalJoin,

    -- * List, chunk, clause, and type helpers
    listEdits,
    listEditRanges,
    listChunkRanges,
    clauseEditComplete,
    clauseEditRange,
    addTypeEdits,
) where

import Control.Monad (forM_, when)
import Control.Monad.Trans.State.Strict (State, execState, get, gets, modify', put)
import Data.Bits (shiftL)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Vector.Unboxed qualified as VU
import Occam.Facts (
    ClauseTier (..),
    EditTier (..),
    ExprTier (..),
    ParserEdit (..),
    ParserEditCategory (..),
 )
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.Context (AnalysisContext (..), toAbsoluteSpan)
import Occam.Frontend.Edits.Label (EditLabel)
import Occam.Frontend.Edits.Label qualified as L
import Occam.Frontend.Edits.Tokens (
    TokenIndex,
    buildTokenIndex,
    clauseEndAfter,
    findComma,
    firstWordInRange,
    keywordBefore,
    nextSignificant,
    precedingSpace,
    previousSignificant,
    tokenIndexAt,
 )
import Occam.Frontend.Lexer (Token (..))
import Occam.Frontend.Span (ByteSpan (..), Located (..), isUtf8Boundary, sliceSpan)

-- | Mutable state threaded through the edit-generation traversal.
data EditEnv = EditEnv
    { editCtx :: !AnalysisContext
    , editTokens :: !TokenIndex
    , editAcc :: ![ParserEdit]
    -- ^ Reversed accumulator of emitted edits.
    , editRecursivePreds :: ![(Int, Int)]
    -- ^ Absolute @(start, end)@ spans of predicates inside recursive CTE members.
    , editHasPositionalJoin :: !Bool
    , editSuppressStatement :: !Bool
    , editPositionalRanges :: ![(Int, Int)]
    }

-- | Strict state monad collecting intra-statement 'ParserEdit' candidates.
type EditM = State EditEnv

{- | Both outputs of the existing AST traversal. The positional join marker
also protects projection bundles, even when no base-table reads exist.
-}
data StatementEditPlan = StatementEditPlan
    { statementEditCandidates :: [ParserEdit]
    , statementHasPositionalJoin :: !Bool
    }

-- | Execute an 'EditM' traversal for a single statement unit.
runEditM :: AnalysisContext -> EditM () -> StatementEditPlan
runEditM ctx action = StatementEditPlan (reverse candidates) (editHasPositionalJoin finalEnv)
    where
        finalEnv = execState action initialEnv
        candidates
            | editSuppressStatement finalEnv = []
            | editHasPositionalJoin finalEnv = filter outside (editAcc finalEnv)
            | otherwise = editAcc finalEnv
        outside edit =
            not
                (any (\(s, e) -> parserEditStart edit < e && s < parserEditEnd edit) (editPositionalRanges finalEnv))
        !tokIdx = buildTokenIndex (ctxAstSpanShift ctx) (ctxUnitTokens ctx)
        initialEnv =
            EditEnv
                { editCtx = ctx
                , editTokens = tokIdx
                , editAcc = []
                , editRecursivePreds = []
                , editHasPositionalJoin = False
                , editSuppressStatement = False
                , editPositionalRanges = []
                }

{- | Register a positional join reached by the ordinary edit traversal, including
when it occurs in a scalar subquery.
-}
markPositionalJoin :: EditM ()
markPositionalJoin = modify' (\s -> s {editHasPositionalJoin = True})

-- | A nested workload-sensitive clause rules out edits to the whole statement.
suppressStatementEdits :: EditM ()
suppressStatementEdits = modify' (\s -> s {editSuppressStatement = True})

{- | Preserve CTE and settings spans of this statement if a positional join uses row
order. We do not guess which containing CTEs contribute to a nested input.
-}
protectIfPositionalJoin :: (Int, Int) -> EditM ()
protectIfPositionalJoin range = modify' (\s -> s {editPositionalRanges = range : editPositionalRanges s})

{-# INLINE askCtx #-}
askCtx :: EditM AnalysisContext
askCtx = gets editCtx

{-# INLINE askTokens #-}
askTokens :: EditM TokenIndex
askTokens = gets editTokens

{-# INLINE askSource #-}
askSource :: EditM ByteString
askSource = gets (ctxSource . editCtx)

-- | Convert an AST 'ByteSpan' to an absolute @(start, end)@ pair.
{-# INLINE absTuple #-}
absTuple :: AnalysisContext -> ByteSpan -> (Int, Int)
absTuple ctx sp =
    let ByteSpan s e = toAbsoluteSpan ctx sp
     in (s, e)

-- | Checked slice of 'ctxSource' at an absolute @(start, end)@ range.
sliceAbs :: ByteString -> (Int, Int) -> Maybe ByteString
sliceAbs src (s, e) = sliceSpan (ByteSpan s e) src

{- | A SELECT without query or row modifiers. Its FROM and projection still
need to be checked by the rewrite that wants to remove the wrapper.
-}
plainSelect :: AST.Query -> Maybe AST.SelectCore
plainSelect
    AST.Query
        { queryWith = Nothing
        , queryBody =
            L
                _
                ( AST.QueryBodySelect
                        core@AST.SelectCore
                            { selectQuantifier = quantifier
                            , selectMySQLModifiers = modifiers
                            , selectInto = Nothing
                            , selectWhere = Nothing
                            , selectPrewhere = Nothing
                            , selectGrouping = Nothing
                            , selectHaving = Nothing
                            , selectWindows = []
                            , selectQualify = Nothing
                            , selectSample = Nothing
                            }
                    )
        , queryOrderBy = Nothing
        , queryLimit = Nothing
        , queryLimitBy = Nothing
        , queryRowsExamined = Nothing
        , queryOffset = Nothing
        , queryFetch = Nothing
        , queryFor = []
        , querySettings = Nothing
        , queryFormat = Nothing
        }
        | quantifier `elem` [AST.SelectDefault, AST.SelectAll]
        , all ((/= AST.MySQLSelectStraightJoin) . locValue) modifiers =
            Just core
plainSelect _ = Nothing

-- ---------------------------------------------------------------------------
-- Edit emission
-- ---------------------------------------------------------------------------

-- | Emit a standard (default-tier, non-string-literal, non-low-yield) edit.
addEditBytes :: Int -> Int -> ByteString -> ParserEditCategory -> EditLabel -> EditM ()
addEditBytes start end replacement category label =
    addEditBytesWithFlags start end replacement category TierDefault label False False

-- | Emit a typed clause-removal edit.
addClauseEdit :: ClauseTier -> Int -> Int -> ByteString -> EditLabel -> EditM ()
addClauseEdit tier start end replacement label =
    addEditBytesWithFlags start end replacement EditClause (TierClause tier) label False False

-- | Emit a typed expression-simplification edit.
addExprEdit :: ExprTier -> Int -> Int -> ByteString -> EditLabel -> EditM ()
addExprEdit tier start end replacement label =
    addEditBytesWithFlags start end replacement EditExpression (TierExpr tier) label False False

-- | Emit a low-yield aggressive expression-simplification edit.
addLowYieldExprEdit :: Int -> Int -> ByteString -> EditLabel -> EditM ()
addLowYieldExprEdit start end replacement label =
    addEditBytesWithFlags
        start
        end
        replacement
        EditExpression
        (TierExpr AggressiveExpr)
        label
        False
        True

{- | Emit an edit with explicit priority tier, @stringLiteral@, and @lowYield@ flags.

Validates byte bounds against 'ctxUnitSpan' and UTF-8 char boundaries, and sets
'parserEditRecursivePredicate' when the edit span falls within any active
recursive CTE predicate span.
-}
addEditBytesWithFlags ::
    Int ->
    Int ->
    ByteString ->
    ParserEditCategory ->
    EditTier ->
    EditLabel ->
    Bool ->
    Bool ->
    EditM ()
addEditBytesWithFlags start end replacement category tier label isString lowYield = do
    env <- get
    let ctx = editCtx env
        src = ctxSource ctx
        ByteSpan unitStart unitEnd = ctxUnitSpan ctx
    when
        ( ctxSyntaxEdits ctx
            && start >= unitStart
            && start < end
            && end <= unitEnd
            && end <= BS.length src
            && isUtf8Boundary src start
            && isUtf8Boundary src end
        )
        do
            let recPreds = editRecursivePreds env
                !isRec = not (null recPreds) && any (\(s, e) -> s <= start && end <= e) recPreds
                !edit =
                    ParserEdit
                        { parserEditStart = start
                        , parserEditEnd = end
                        , parserEditReplacement = replacement
                        , parserEditCategory = category
                        , parserEditTier = tier
                        , parserEditLabel = L.editLabelText label
                        , parserEditTopProjection = False
                        , parserEditStringLiteral = isString
                        , parserEditRecursivePredicate = isRec
                        , parserEditLowYield = lowYield
                        }
            put env {editAcc = edit : editAcc env}

-- | Run @action@ and mark every edit emitted during @action@ with 'parserEditTopProjection'.
markEditsTopProjection :: EditM () -> EditM ()
markEditsTopProjection = mapEmittedEdits (\e -> e {parserEditTopProjection = True})

{- | Keep surviving tokens distinct when both abut a deletion span.
A trailing structural delimiter already preserves their boundary.
-}
separateDeletionTokens :: TokenIndex -> Int -> ParserEdit -> ParserEdit
separateDeletionTokens ti unitEnd edit
    | Just (_, left) <- previousSignificant ti start
    , spanEnd (locSpan left) == start
    , Just (_, right) <- nextSignificant ti (tokenIndexAt ti end) unitEnd
    , spanStart (locSpan right) == end
    , locValue right `notElem` [TokComma, TokRParen, TokSemicolon] =
        edit {parserEditReplacement = " "}
    | otherwise = edit
    where
        start = parserEditStart edit
        end = parserEditEnd edit

-- | Transform just the edits emitted by one action, without changing their order.
mapEmittedEdits :: (ParserEdit -> ParserEdit) -> EditM () -> EditM ()
mapEmittedEdits transform action = do
    before <- gets (length . editAcc)
    action
    modify' \env ->
        let acc = editAcc env
            !added = length acc - before
         in if added <= 0
                then env
                else
                    let (newEdits, oldEdits) = splitAt added acc
                     in env {editAcc = map transform newEdits ++ oldEdits}

-- | Append recursive-member predicate spans to the active set.
addRecursivePredicateSpans :: [(Int, Int)] -> EditM ()
addRecursivePredicateSpans spans =
    unlessNull spans $
        modify' \env -> env {editRecursivePreds = editRecursivePreds env ++ spans}
    where
        unlessNull [] _ = pure ()
        unlessNull _ m = m

{- | If @action@ emitted an edit and @cond@ holds on the recursive predicate set,
force 'parserEditRecursivePredicate' on the edit emitted by @action@ (mirrors Rust
tagging @remove-where@ when the WHERE expression span matches a recursive predicate).
-}
markLastEditRecursiveIf :: ([(Int, Int)] -> Bool) -> EditM () -> EditM ()
markLastEditRecursiveIf cond action = do
    before <- gets (length . editAcc)
    action
    env <- get
    let acc = editAcc env
        !added = length acc - before
    when (added > 0 && cond (editRecursivePreds env)) do
        case acc of
            e : rest -> put env {editAcc = e {parserEditRecursivePredicate = True} : rest}
            [] -> pure ()

-- ---------------------------------------------------------------------------
-- List & chunk edits
-- ---------------------------------------------------------------------------

-- | Emit comma-separated list item deletions (and chunks when enabled) when every item resolves to a span.
listEdits :: EditLabel -> [a] -> (a -> EditM (Maybe (Int, Int))) -> EditM ()
listEdits label items getSpan
    | length items < 2 = pure ()
    | otherwise = do
        mSpans <- sequence <$> mapM getSpan items
        forM_ mSpans (listEditRanges label)

-- | Emit hierarchical chunk deletions (if enabled) followed by single-item deletions.
listEditRanges :: EditLabel -> [(Int, Int)] -> EditM ()
listEditRanges label spans
    | length spans < 2 = pure ()
    | otherwise = do
        listChunkRanges label spans
        ti <- askTokens
        let go [] = pure ()
            go [_] = pure ()
            go (first : rest@(second : _)) = do
                -- Index 0 deletes [first.start, second.start)
                let !rStart = fst first
                    !rEnd = fst second
                case findComma ti rStart rEnd of
                    Just _ -> addEditBytes rStart rEnd "" EditList label
                    Nothing -> pure ()
                goTail first rest
            goTail _ [] = pure ()
            goTail prev (cur : more) = do
                let !rStart = snd prev
                    !rEnd = snd cur
                case findComma ti rStart rEnd of
                    Just _ -> addEditBytes rStart rEnd "" EditList label
                    Nothing -> pure ()
                goTail cur more
        go spans

{- | Emit coarse-to-fine hierarchical chunk deletions for a comma-separated list,
preserving at least one survivor. Exact port of Rust @list_chunk_ranges@.
-}
listChunkRanges :: EditLabel -> [(Int, Int)] -> EditM ()
listChunkRanges label spans = do
    ctx <- askCtx
    when (ctxChunkEdits ctx && total >= 3 && spansOrdered spans) do
        ti <- askTokens
        let !indexedSpans = VU.fromListN total spans
        loopLevels ti (L.chunkLabel label) (indexedSpans VU.!) 1
    where
        !total = length spans

        loopLevels ti clabel spanAt !level
            | groups <= 0 || groups > total = pure ()
            | otherwise = do
                loopGroup ti clabel spanAt groups base extra 0 0
                loopLevels ti clabel spanAt (level + 1)
            where
                !groups = (1 :: Int) `shiftL` level
                !base = total `div` groups
                !extra = total `mod` groups

        loopGroup ti clabel spanAt groups base extra !group !startIdx
            | group >= groups = pure ()
            | size < 2 = loopGroup ti clabel spanAt groups base extra (group + 1) endIdx
            | otherwise = do
                addChunkEdit ti clabel (chunkGaps spanAt startIdx endIdx)
                loopGroup ti clabel spanAt groups base extra (group + 1) endIdx
            where
                !size = base + if group < extra then 1 else 0
                !endIdx = startIdx + size

        chunkGaps spanAt startIdx endIdx
            | startIdx == 0 =
                ( snd (spanAt (endIdx - 1))
                , fst (spanAt endIdx)
                , fst (spanAt 0)
                , fst (spanAt endIdx)
                )
            | otherwise =
                ( snd (spanAt (startIdx - 1))
                , fst (spanAt startIdx)
                , snd (spanAt (startIdx - 1))
                , snd (spanAt (endIdx - 1))
                )

        addChunkEdit ti clabel (gapStart, gapEnd, rangeStart, rangeEnd)
            | gapStart >= gapEnd = pure ()
            | otherwise =
                case findComma ti gapStart gapEnd of
                    Just _ -> addEditBytes rangeStart rangeEnd "" EditList clabel
                    Nothing -> pure ()

spansOrdered :: [(Int, Int)] -> Bool
spansOrdered [] = True
spansOrdered [_] = True
spansOrdered ((s1, e1) : rest@((s2, e2) : _)) =
    s1 < e1 && e1 <= s2 && s2 < e2 && spansOrdered rest

-- ---------------------------------------------------------------------------
-- Clause & data-type edits
-- ---------------------------------------------------------------------------

-- | Emit a complete clause removal spanning from @precedingSpace(kw)@ through @clauseEndAfter@.
clauseEditComplete ::
    ClauseTier ->
    ByteString ->
    (Int, Int) ->
    (Int, Int) ->
    [ByteString] ->
    EditLabel ->
    EditM ()
clauseEditComplete tier kw (bodyStart, bodyEnd) (scopeStart, scopeEnd) followingClauses label = do
    src <- askSource
    ti <- askTokens
    case keywordBefore ti kw scopeStart bodyStart of
        Nothing -> pure ()
        Just kwTok ->
            case clauseEndAfter src ti bodyEnd scopeEnd followingClauses of
                Nothing -> pure ()
                Just endPos ->
                    addClauseEdit
                        tier
                        (precedingSpace src (spanStart (locSpan kwTok)))
                        endPos
                        ""
                        label

-- | Emit a clause removal from @precedingSpace(kw)@ through @bodyEnd@.
clauseEditRange :: ClauseTier -> ByteString -> (Int, Int) -> Int -> EditLabel -> EditM ()
clauseEditRange tier kw (bodyStart, bodyEnd) scopeStart label = do
    src <- askSource
    ti <- askTokens
    case keywordBefore ti kw scopeStart bodyStart of
        Nothing -> pure ()
        Just kwTok ->
            addClauseEdit
                tier
                (precedingSpace src (spanStart (locSpan kwTok)))
                bodyEnd
                ""
                label

-- | Emit data-type simplification edits strictly shrinking @(start, end)@.
addTypeEdits :: (Int, Int) -> EditM ()
addTypeEdits (start, end)
    | start >= end = pure ()
    | otherwise = do
        let !len = end - start
        forM_ ["INT", "TEXT", "REAL", "BOOLEAN"] \repl ->
            when (BS.length repl < len) $
                addEditBytes start end repl EditType L.simplifyDataType
        src <- askSource
        ti <- askTokens
        case firstWordInRange ti start end of
            Just (ByteSpan ws we) ->
                case sliceAbs src (ws, we) of
                    Just repl
                        | BS.length repl < len ->
                            addEditBytes start end repl EditType L.simplifyDataType
                    _ -> pure ()
            Nothing -> pure ()

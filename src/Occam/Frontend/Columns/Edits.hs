-- | Single-point 'EditColumn' edit extraction and list-item span geometry.
module Occam.Frontend.Columns.Edits (
    columnEdits,
    TokenEntry (..),
    TokenTable,
    buildTokenTable,
    columnDefSpans,
    insertListItemSpans,
    valuesItemSpans,
    commaDeleteSpans,
    isInsertTainted,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Control.Monad.ST (runST)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Lazy qualified as Map
import Data.Maybe (catMaybes, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Vector.Mutable qualified as MV
import Occam.Facts (EditTier (..), ParserEdit (..), ParserEditCategory (..))
import Occam.Frontend.AST.DDL qualified as AST
import Occam.Frontend.AST.DML qualified as AST
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    unwrapExplainAnalyze,
 )
import Occam.Frontend.Lexer (SpannedToken, Token (..), isTriviaToken)
import Occam.Frontend.Span (
    ByteSpan (..),
    Located (..),
    followingWhitespace,
    partitionPoint,
    precedingWhitespace,
 )

-- | Token and delimiter-navigation metadata for one lexer token.
data TokenEntry = TokenEntry
    { teSpan :: !ByteSpan
    -- ^ Byte span of this token, as supplied by the lexer.
    , teToken :: !Token
    -- ^ Lexed token at this entry.
    , teParenEnd :: !Int
    -- ^ End byte offset of its matching right parenthesis, or @-1@ if unmatched.
    , teParent :: !Int
    -- ^ Index of the innermost opening parenthesis containing this token, or @-1@ outside parentheses.
    }
    deriving (Eq, Show)

-- | Keep bytes and token offsets in the same coordinate system, including reparsed units.
data TokenTable = TokenTable !ByteString !(Vector TokenEntry)

-- | Build a 'TokenTable' from a statement's spanned token vector.
buildTokenTable :: ByteString -> Vector SpannedToken -> TokenTable
buildTokenTable source tokens = TokenTable source $ runST do
    let !n = V.length tokens
    mv <- MV.new n
    let go !i stack
            | i >= n = pure ()
            | otherwise = do
                let L sp tok = V.unsafeIndex tokens i
                    parent = case stack of
                        openIdx : _ -> openIdx
                        [] -> -1
                MV.unsafeWrite mv i (TokenEntry sp tok (-1) parent)
                case tok of
                    TokLParen -> go (i + 1) (i : stack)
                    TokRParen -> case stack of
                        (openIdx : rest) -> do
                            openEntry <- MV.unsafeRead mv openIdx
                            MV.unsafeWrite mv openIdx openEntry {teParenEnd = spanEnd sp}
                            go (i + 1) rest
                        [] -> go (i + 1) []
                    _ -> go (i + 1) stack
    go 0 []
    V.unsafeFreeze mv

{- | Emit single-point 'EditColumn' 'ParserEdit' candidates for one statement.

Returns @[]@ when 'ctxColumnIR' is 'False'.
-}
columnEdits :: AnalysisContext -> AST.Statement -> [ParserEdit]
columnEdits ctx rawStmt
    | not (ctxColumnIR ctx) = []
    | otherwise = case unwrapExplainAnalyze rawStmt of
        AST.StatementCreate (L _ createStmt) -> case locValue (AST.createObject createStmt) of
            AST.CreateTableObject ct -> createTableColumnEdits ctx tokens ct
            _ -> []
        AST.StatementInsert (L _ ins) -> insertColumnEdits ctx tokens ins
        _ -> []
    where
        tokens = buildTokenTable (ctxSource ctx) (ctxUnitTokens ctx)

createTableColumnEdits :: AnalysisContext -> TokenTable -> AST.CreateTable -> [ParserEdit]
createTableColumnEdits ctx tokens ct =
    mapMaybe (\(s, e) -> mkColumnEdit ctx s e "remove-column_create_def") $
        catMaybes (columnDefSpans (ctxAstSpanShift ctx) tokens ct)

insertColumnEdits :: AnalysisContext -> TokenTable -> AST.InsertStmt -> [ParserEdit]
insertColumnEdits ctx tokens ins =
    explicitEdits ++ valuesEdits
    where
        !shift = ctxAstSpanShift ctx
        mExplicitSpans = insertListItemSpans shift tokens (AST.insertColumns ins)
        explicitDels = case mExplicitSpans of
            Just spans -> commaDeleteSpans tokens spans
            Nothing -> []
        explicitEdits
            | null (AST.insertColumns ins) || isFormat = []
            | otherwise =
                mapMaybe
                    (\(s, e) -> mkColumnEdit ctx s e "remove-column_insert_item")
                    (catMaybes explicitDels)
        isFormat = case AST.insertSource ins of
            AST.InsertFormat {} -> True
            _ -> False
        tainted =
            isInsertTainted ins
                || (not (null (AST.insertColumns ins)) && length explicitDels /= length (AST.insertColumns ins))
        valuesEdits
            | tainted = []
            | AST.InsertValues _ rows <- AST.insertSource ins =
                concatMap rowEdits rows
            | otherwise = []
        rowEdits row = case valuesItemSpans shift tokens row of
            Nothing -> []
            Just items ->
                mapMaybe
                    (\(s, e) -> mkColumnEdit ctx s e "remove-column_values_item")
                    (catMaybes (commaDeleteSpans tokens items))

-- | Whether an 'AST.InsertStmt' has exotic clauses that forbid positional @VALUES@ binding.
isInsertTainted :: AST.InsertStmt -> Bool
isInsertTainted ins =
    AST.insertReplace ins
        || not (null (AST.insertPartitions ins))
        || not (null (AST.insertSettings ins))
        || maybe False (isTaintedModifier . locValue) (AST.insertModifier ins)
        || not (null (AST.insertOnConflict ins))
        || (locValue <$> AST.insertColumnOrder ins) == Just AST.InsertByName
        || isJust (AST.insertOnDuplicate ins)
        || not (null (AST.insertReturning ins))
        || case AST.insertSource ins of
            AST.InsertFormat {} -> True
            AST.InsertSet {} -> True
            _ -> False
    where
        isTaintedModifier = \case
            AST.InsertIgnore -> True
            AST.InsertOrIgnore -> True
            AST.InsertOrReplace -> True
            _ -> False

mkColumnEdit :: AnalysisContext -> Int -> Int -> Text -> Maybe ParserEdit
mkColumnEdit ctx start end label
    | start < unitStart || end > unitEnd || start >= end = Nothing
    | otherwise = Just (ParserEdit start end "" EditColumn TierDefault label False False False False)
    where
        ByteSpan unitStart unitEnd = ctxUnitSpan ctx

-- | Index each table body once, then resolve column names to their deletion spans.
columnDefSpans :: Int -> TokenTable -> AST.CreateTable -> [Maybe (Int, Int)]
columnDefSpans shift tokens ct =
    [ do
        bounds <- body
        spans <- Map.lookup bounds bodies
        IntMap.lookup start spans
    | (start, body) <- columns
    ]
    where
        columns =
            [ (start, enclosingParentheses tokens start (shift + spanEnd nameSpan))
            | L _ (AST.TableElementColumn (L _ col)) <- AST.createTableElements ct
            , let nameSpan = locSpan (AST.columnName col)
                  start = shift + spanStart nameSpan
            ]
        bodies =
            Map.fromList
                [ (bounds, IntMap.fromDistinctAscList (tableBodySpans tokens (open + 1) (close - 1)))
                | (_, Just bounds@(open, close)) <- columns
                ]

-- | Source spans of an @INSERT@ explicit column list, in order.
insertListItemSpans :: Int -> TokenTable -> [Located AST.NamePart] -> Maybe [(Int, Int)]
insertListItemSpans shift tokens cols = do
    let spans = [(shift + spanStart sp, shift + spanEnd sp) | L sp _ <- cols]
    case spans of
        (firstSpan : _ : _) -> do
            let lastEnd = foldl' (\_ (_, e) -> e) (snd firstSpan) spans
            (open, close) <- enclosingParentheses tokens (fst firstSpan) lastEnd
            guard (all (\(s, e) -> s > open && e < close) spans)
            pure spans
        _ -> pure spans

-- | Source spans of one @VALUES@ row's items, verifying every item sits inside the row's parentheses.
valuesItemSpans :: Int -> TokenTable -> [Located AST.Expr] -> Maybe [(Int, Int)]
valuesItemSpans _ _ [] = Just []
valuesItemSpans shift tokens items@(firstItem : _) = do
    let spans = [(shift + spanStart sp, shift + spanEnd sp) | L sp _ <- items]
        !firstStart = shift + spanStart (locSpan firstItem)
        !lastEnd = foldl' (\_ (s, e) -> max s e) firstStart spans
    (rowOpen, rowClose) <- innermostParentheses tokens firstStart lastEnd
    guard (all (\(s, e) -> s >= rowOpen && e <= rowClose) spans)
    pure spans

-- | Comma-gated deletion spans for items in a comma-separated list.
commaDeleteSpans :: TokenTable -> [(Int, Int)] -> [Maybe (Int, Int)]
commaDeleteSpans _ [] = []
commaDeleteSpans _ [_] = [Nothing]
commaDeleteSpans table@(TokenTable source _) spans@(first : second : _) =
    firstRange : zipWith3 itemRange spans (drop 1 spans) (map Just (drop 2 spans) ++ [Nothing])
    where
        firstRange = do
            (_, afterComma) <- findComma table (snd first) (fst second)
            pure (fst first, followingWhitespace source afterComma)

        -- A middle deletion keeps the comma on the right. Padding before
        -- that comma belongs to the deleted item, not its new left neighbor.
        -- Never extend through a comment or a line break.
        itemRange (_, previousEnd) (start, end) next = do
            (comma, _) <- findComma table previousEnd start
            let from = if followingWhitespace source previousEnd == comma then previousEnd else comma
                to = case next of
                    Just (nextStart, _)
                        | Just (right, _) <- findComma table end nextStart
                        , padding end right ->
                            right
                    _ -> end
            guard (from < to)
            pure (from, to)

        padding start end = BS.all (\c -> c == 32 || c == 9) (BS.take (end - start) (BS.drop start source))

-- ---------------------------------------------------------------------------
-- Token navigation helpers
-- ---------------------------------------------------------------------------

enclosingParentheses :: TokenTable -> Int -> Int -> Maybe (Int, Int)
enclosingParentheses tokens start end =
    foldl' (\_ bounds -> Just bounds) Nothing (containingParentheses tokens start end)

innermostParentheses :: TokenTable -> Int -> Int -> Maybe (Int, Int)
innermostParentheses tokens start end =
    listToMaybe (containingParentheses tokens start end)

containingParentheses :: TokenTable -> Int -> Int -> [(Int, Int)]
containingParentheses (TokenTable _ tokens) start end =
    case tokens V.!? initialIndex of
        Just entry -> go (teParent entry)
        Nothing -> []
    where
        !initialIndex = partitionPoint (\entry -> spanEnd (teSpan entry) <= start) tokens

        go !idx
            | idx < 0 = []
            | otherwise = visit (V.unsafeIndex tokens idx)

        visit entry
            | open < start && close >= end = (open, close) : go (teParent entry)
            | otherwise = go (teParent entry)
            where
                !open = spanStart (teSpan entry)
                !close = teParenEnd entry

tableBodySpans :: TokenTable -> Int -> Int -> [(Int, (Int, Int))]
tableBodySpans (TokenTable source tokens) bodyStart bodyEnd = go initialIndex bodyStart Nothing
    where
        !tokenCount = V.length tokens
        !initialIndex = partitionPoint (\entry -> spanEnd (teSpan entry) <= bodyStart) tokens

        go !idx !itemStart !first
            | idx >= tokenCount = emit itemStart bodyEnd first []
            | otherwise = visit idx itemStart first (V.unsafeIndex tokens idx)

        visit !idx !itemStart !first entry
            | tokenStart >= bodyEnd = emit itemStart bodyEnd first []
            | otherwise = case teToken entry of
                TokComma -> emit itemStart tokenStart first (go (idx + 1) tokenEnd Nothing)
                TokLParen -> skipParenthesized itemStart first entry
                tok
                    | isTriviaToken tok -> go (idx + 1) itemStart first
                    | otherwise -> go (idx + 1) itemStart (first <|> Just tokenStart)
            where
                ByteSpan tokenStart tokenEnd = teSpan entry

        skipParenthesized !itemStart !first entry
            | parenEnd < 0 || parenEnd > bodyEnd = []
            | otherwise = go (afterParenthesis parenEnd) itemStart (first <|> Just tokenStart)
            where
                parenEnd = teParenEnd entry
                ByteSpan tokenStart _ = teSpan entry

        afterParenthesis parenEnd =
            partitionPoint (\entry -> spanStart (teSpan entry) < parenEnd) tokens

        emit itemStart itemEnd first rest = case first of
            Just start
                | itemStart > bodyStart ->
                    (start, (precedingWhitespace source (itemStart - 1), itemEnd)) : rest
                -- The first item has no preceding comma: consume the one that
                -- follows it and the whitespace after it, as 'commaDeleteSpans'
                -- does for INSERT lists.
                | itemEnd < bodyEnd ->
                    (start, (itemStart, followingWhitespace source (itemEnd + 1))) : rest
            _ -> rest

findComma :: TokenTable -> Int -> Int -> Maybe (Int, Int)
findComma (TokenTable _ tokens) start end = go initialIndex
    where
        !tokenCount = V.length tokens
        !initialIndex = partitionPoint (\entry -> spanStart (teSpan entry) < start) tokens

        go !idx
            | idx >= tokenCount = Nothing
            | otherwise = visit idx (V.unsafeIndex tokens idx)

        visit !idx entry
            | tokenStart >= end = Nothing
            | otherwise = case teToken entry of
                TokLParen -> skipParenthesized entry
                TokComma | tokenEnd <= end -> Just (tokenStart, tokenEnd)
                _ -> go (idx + 1)
            where
                ByteSpan tokenStart tokenEnd = teSpan entry

        skipParenthesized entry
            | parenEnd < 0 || parenEnd > end = Nothing
            | otherwise = go (afterParenthesis parenEnd)
            where
                parenEnd = teParenEnd entry

        afterParenthesis parenEnd =
            partitionPoint (\entry -> spanEnd (teSpan entry) <= parenEnd) tokens

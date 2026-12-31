-- | Expression, window-specification, and literal edit generation.
module Occam.Frontend.Edits.Expr (
    exprSpan,
    sliceExpr,
    functionArgSpan,
    scalarLiteralSpan,
    addScalarEdit,
    visitExpr,
    visitWindowSpec,
) where

import Control.Monad (forM_, guard, when, zipWithM_)
import Data.Bits ((.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (traverse_)
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word8)
import Occam.Facts (ClauseTier (..), EditTier (..), ExprTier (..), ParserEditCategory (..))
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.Context (AnalysisContext (..))
import Occam.Frontend.Edits.Core (
    EditM,
    absTuple,
    addClauseEdit,
    addEditBytesWithFlags,
    addExprEdit,
    addLowYieldExprEdit,
    addTypeEdits,
    askCtx,
    askSource,
    askTokens,
    listEdits,
    plainSelect,
    sliceAbs,
 )
import Occam.Frontend.Edits.Label qualified as L
import Occam.Frontend.Edits.Tokens (
    TokenIndex,
    duplicateTreatmentRange,
    isWordCI,
    nextSignificant,
    parenPairAt,
    partitionPoint,
    precedingSpace,
    previousSignificant,
    tiTokens,
    topLevelKeyword,
 )
import Occam.Frontend.Lexer (LiteralKind (..), Token (..))
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Builtins (isDialectNiladicBuiltin)
import Occam.Parser.Dialect (
    DialectProfile (dialectEdit, dialectGrammar, dialectLexical),
    EditProfile (..),
    LexicalProfile (lexBackslashEscapesInSingleQuote),
 )

-- | Compute the source byte range @(start, end)@ for expressions supported by Rust's @expression_source_span@.
exprSpan :: AnalysisContext -> TokenIndex -> Located AST.Expr -> Maybe (Int, Int)
exprSpan ctx ti (L sp node) = case node of
    AST.ExprLiteral _ -> Just absSp
    AST.ExprTypedString {} -> Just absSp
    AST.ExprUnicodeEscape {} -> Just absSp
    AST.ExprNull -> Just absSp
    AST.ExprBoolean _ -> Just absSp
    AST.ExprParam AST.ParamPositional _ -> Just absSp
    AST.ExprParam AST.ParamUser _ -> Just absSp
    AST.ExprParam AST.ParamSystem _ -> Just absSp
    AST.ExprTypedQueryParam {} -> Just absSp
    AST.ExprColumn _ -> Just absSp
    AST.ExprStar -> Just absSp
    AST.ExprDefault -> Just absSp
    AST.ExprBinary _ left right -> do
        (lStart, _) <- exprSpan ctx ti left
        (_, rEnd) <- exprSpan ctx ti right
        pure (lStart, rEnd)
    AST.ExprUnary AST.UnaryNot (L _ (AST.ExprExists _)) -> Just absSp
    AST.ExprUnary _ inner -> do
        (_, innerEnd) <- exprSpan ctx ti inner
        pure (fst absSp, innerEnd)
    AST.ExprParen inner -> exprSpan ctx ti inner >> Just absSp
    AST.ExprSubquery _ -> Just absSp
    AST.ExprExists _ -> Just absSp
    AST.ExprIsNull _ inner -> exprSpan ctx ti inner >> Just absSp
    AST.ExprIsTrue _ inner -> exprSpan ctx ti inner >> Just absSp
    AST.ExprIsFalse _ inner -> exprSpan ctx ti inner >> Just absSp
    AST.ExprIsUnknown _ inner -> exprSpan ctx ti inner >> Just absSp
    AST.ExprIsDistinct _ left right -> do
        _ <- exprSpan ctx ti left
        _ <- exprSpan ctx ti right
        Just absSp
    AST.ExprBetween _ inner low high -> do
        _ <- exprSpan ctx ti inner
        _ <- exprSpan ctx ti low
        _ <- exprSpan ctx ti high
        Just absSp
    AST.ExprLike _ _ inner pat mEsc -> do
        _ <- exprSpan ctx ti inner
        _ <- exprSpan ctx ti pat
        traverse_ (exprSpan ctx ti) mEsc
        Just absSp
    AST.ExprCollate inner _ -> exprSpan ctx ti inner >> Just absSp
    AST.ExprInList _ lhs items -> do
        _ <- exprSpan ctx ti lhs
        case reverse items of
            lastItem : _ -> exprSpan ctx ti lastItem >> Just absSp
            [] -> Nothing
    AST.ExprInSubquery _ _ lhs _ -> exprSpan ctx ti lhs >> Just absSp
    AST.ExprCast style inner _
        | style == AST.CastDotColon -> Nothing
        | otherwise -> exprSpan ctx ti inner >> Just absSp
    AST.ExprCastExpr inner tyExpr -> do
        _ <- exprSpan ctx ti inner
        _ <- exprSpan ctx ti tyExpr
        Just absSp
    AST.ExprCase _ -> Just absSp
    AST.ExprTuple items -> case (items, reverse items) of
        (firstItem : _, lastItem : _) -> do
            _ <- exprSpan ctx ti firstItem
            _ <- exprSpan ctx ti lastItem
            Just absSp
        _ -> Nothing
    AST.ExprCall (L _ fc)
        | isJust (AST.functionNullTreatment fc)
            || not (null (AST.functionWithinGroup fc))
            || isJust (AST.functionFilter fc) ->
            Nothing
        | otherwise -> Just absSp
    AST.ExprIsNormalized _ _ inner -> exprSpan ctx ti inner >> Just absSp
    AST.ExprListComprehension {} -> Just absSp
    AST.ExprInterval inner _ -> exprSpan ctx ti inner >> Just absSp
    AST.ExprSpecialFunc _ -> Just absSp
    _ -> Nothing
    where
        !absSp = absTuple ctx sp

-- | Slice an expression's source bytes when 'exprSpan' resolves.
sliceExpr :: AnalysisContext -> TokenIndex -> Located AST.Expr -> Maybe ByteString
sliceExpr ctx ti expr = exprSpan ctx ti expr >>= sliceAbs (ctxSource ctx)

-- | Source byte range for a function argument (excluding bare @*@).
functionArgSpan :: AnalysisContext -> TokenIndex -> Located AST.FunctionArg -> Maybe (Int, Int)
functionArgSpan ctx ti (L argSp arg) = case arg of
    AST.FunctionArgExpr (L qSp (AST.ExprQualifiedStar _)) -> Just (absTuple ctx qSp)
    AST.FunctionArgExpr e -> exprSpan ctx ti e
    AST.FunctionArgStar -> Nothing
    AST.FunctionArgNamed namePart e -> do
        (_, eEnd) <- exprSpan ctx ti e
        let (nStart, _) = absTuple ctx (locSpan namePart)
        pure (nStart, eEnd)
    AST.FunctionArgVariadic e -> exprSpan ctx ti e >> Just (absTuple ctx argSp)
    AST.FunctionArgNulls e _ -> exprSpan ctx ti e >> Just (absTuple ctx argSp)

-- | Span of the scalar literal if @query@ is a bare @SELECT <literal>@ with no FROM or WHERE.
scalarLiteralSpan :: AST.Query -> Maybe ByteSpan
scalarLiteralSpan q = case locValue (AST.queryBody q) of
    AST.QueryBodySelect core
        | not (AST.queryHasOrderFill q || AST.queryHasLimitWithTies q)
        , isNothing (AST.selectFrom core)
        , Nothing <- AST.selectWhere core
        , Nothing <- AST.selectSample core
        , [L _ item] <- AST.selectItems core
        , Nothing <- AST.selectItemAlias item
        , not (AST.selectItemAsWritten item) ->
            let L litSp exprVal = AST.selectItemExpr item
             in case exprVal of
                    AST.ExprLiteral _ -> Just litSp
                    AST.ExprNull -> Just litSp
                    AST.ExprBoolean _ -> Just litSp
                    AST.ExprParam AST.ParamPositional _ -> Just litSp
                    _ -> Nothing
    _ -> Nothing

-- | Emit literal simplification edits strictly shorter than @sp@.
addScalarEdit :: ByteSpan -> Bool -> EditM ()
addScalarEdit sp isString = do
    ctx <- askCtx
    let (start, end) = absTuple ctx sp
        !len = end - start
        replacements
            | isString = [("''", False), ("'0'", True), ("NULL", True), ("0", True)]
            | otherwise =
                [("0", False), ("1", False), ("NULL", True), ("FALSE", True), ("TRUE", True), ("''", True)]
    forM_ replacements \(repl, lowYield) ->
        when (BS.length repl < len) $
            addEditBytesWithFlags start end repl EditLiteral TierDefault L.simplifyLiteral isString lowYield

isStringLiteral :: AST.Literal -> Bool
isStringLiteral lit =
    AST.literalKind lit `elem` [LitString, LitUnicodeString] || BS.isPrefixOf "'" (AST.literalRaw lit)

{- | Emit deferred logarithmic shrinking edits for large positive decimal integers
and long plain single-quoted string literals when direct replacement with @0@,
@1@, or @''@ fails. Every emitted candidate strictly reduces byte length and
stays syntactically valid under the active dialect's string-escaping rules.
-}
addLiteralShrinkEdits :: AST.Literal -> ByteSpan -> EditM ()
addLiteralShrinkEdits lit sp = do
    ctx <- askCtx
    let (start, end) = absTuple ctx sp
        !len = end - start
        raw = AST.literalRaw lit
        allowBackslash = lexBackslashEscapesInSingleQuote (dialectLexical (ctxProfile ctx))
        (isStr, candidates) = case AST.literalKind lit of
            LitNumber -> (False, numericShrinkCandidates raw)
            LitString -> (True, stringShrinkCandidates allowBackslash raw)
            _ -> (False, [])
    forM_ candidates \repl ->
        when (BS.length repl < len) $
            addEditBytesWithFlags start end repl EditLiteral TierDefault L.shrinkLiteral isStr True

numericShrinkCandidates :: ByteString -> [ByteString]
numericShrinkCandidates raw
    | d >= 3
    , BS.index raw 0 /= 48
    , BS.all isAsciiDigit raw =
        dedupByteList [pow10 halfLen, pow10 prevLen, BS.replicate prevLen 57]
    | otherwise = []
    where
        !d = BS.length raw
        !halfLen = max 2 (d `div` 2)
        !prevLen = d - 1
        pow10 n = BS.cons 49 (BS.replicate (n - 1) 48)
        isAsciiDigit w = w >= 48 && w <= 57

dedupByteList :: [ByteString] -> [ByteString]
dedupByteList [] = []
dedupByteList (x : xs) = x : dedupByteList (filter (/= x) xs)

stringShrinkCandidates :: Bool -> ByteString -> [ByteString]
stringShrinkCandidates allowBackslash raw
    | rawLen >= 2
    , BS.index raw 0 == 39
    , BS.index raw (rawLen - 1) == 39 =
        let inner = BS.take (rawLen - 2) (BS.drop 1 raw)
         in case stringAtomEnds allowBackslash inner of
                Just ends
                    | let !atomCount = VU.length ends
                    , atomCount >= 8 ->
                        let !mid = atomCount `div` 2
                            !q1 = atomCount `div` 4
                            !q3 = atomCount - q1
                            !midByte = VU.unsafeIndex ends (mid - 1)
                            !q1Byte = VU.unsafeIndex ends (q1 - 1)
                            !q3Byte = VU.unsafeIndex ends (q3 - 1)
                            !firstHalf = quote (BS.take midByte inner)
                            !secondHalf = quote (BS.drop midByte inner)
                            !dropLeadQuarter = quote (BS.drop q1Byte inner)
                            !dropTrailQuarter = quote (BS.take q3Byte inner)
                         in dedupByteList [firstHalf, secondHalf, dropLeadQuarter, dropTrailQuarter]
                _ -> []
    | otherwise = []
    where
        !rawLen = BS.length raw
        quote bytes = BS.cons 39 (BS.snoc bytes 39)

stringAtomEnds :: Bool -> ByteString -> Maybe (VU.Vector Int)
stringAtomEnds allowBackslash inner = VU.fromList . reverse <$> go 0 []
    where
        !len = BS.length inner
        go !i acc
            | i >= len = Just acc
            | otherwise = case BS.index inner i of
                39 ->
                    if i + 1 < len && BS.index inner (i + 1) == 39
                        then go (i + 2) (i + 2 : acc)
                        else Nothing
                92
                    | allowBackslash ->
                        if i + 1 >= len
                            then Nothing
                            else do
                                !w <- utf8CharWidth inner (i + 1)
                                let !next = i + 1 + w
                                go next (next : acc)
                _ -> do
                    !w <- utf8CharWidth inner i
                    let !next = i + w
                    go next (next : acc)

utf8CharWidth :: ByteString -> Int -> Maybe Int
utf8CharWidth bs !i
    | i >= len = Nothing
    | b0 < 0x80 = Just 1
    | b0 >= 0xC2 && b0 <= 0xDF =
        if i + 1 < len && isCont (BS.index bs (i + 1)) then Just 2 else Nothing
    | b0 >= 0xE0 && b0 <= 0xEF =
        if i + 2 < len
            && isCont (BS.index bs (i + 1))
            && isCont (BS.index bs (i + 2))
            && not (b0 == 0xE0 && BS.index bs (i + 1) < 0xA0)
            && not (b0 == 0xED && BS.index bs (i + 1) > 0x9F)
            then Just 3
            else Nothing
    | b0 >= 0xF0 && b0 <= 0xF4 =
        if i + 3 < len
            && isCont (BS.index bs (i + 1))
            && isCont (BS.index bs (i + 2))
            && isCont (BS.index bs (i + 3))
            && not (b0 == 0xF0 && BS.index bs (i + 1) < 0x90)
            && not (b0 == 0xF4 && BS.index bs (i + 1) > 0x8F)
            then Just 4
            else Nothing
    | otherwise = Nothing
    where
        !len = BS.length bs
        !b0 = BS.index bs i
        isCont :: Word8 -> Bool
        isCont b = (b .&. 0xC0) == 0x80

-- | Emit window specification clause and list edits for an inline @OVER (...)@ window.
windowSpecEdits :: AST.WindowSpec -> Int -> EditM ()
windowSpecEdits spec after = do
    ctx <- askCtx
    src <- askSource
    ti <- askTokens
    let ByteSpan _ unitEnd = ctxUnitSpan ctx
        toks = tiTokens ti
        !afterIdx = partitionPoint (\t -> spanStart (locSpan t) < after) toks
    forM_ (findOverParen ti afterIdx unitEnd) \pair -> do
        let !insideStart = spanStart pair + 1
            !insideEnd = spanEnd pair - 1
            !scope = (insideStart, insideEnd)
        when
            ( not (null (AST.windowPartitionBy spec))
                || not (null (AST.windowOrderBy spec))
                || isJust (AST.windowFrame spec)
                || isJust (AST.windowBaseName spec)
            )
            (addClauseEdit SafeClause insideStart insideEnd "" L.simplifyWindowSpecEmpty)
        let frameKw = fmap (frameUnitKw . AST.windowFrameUnit) (AST.windowFrame spec)
            rawClauses =
                [
                    ( if null (AST.windowPartitionBy spec) then Nothing else Just "PARTITION"
                    , L.removeWindowPartitionBy
                    )
                , (if null (AST.windowOrderBy spec) then Nothing else Just "ORDER", L.removeWindowOrderBy)
                , (frameKw, L.removeWindowFrame)
                ]
            resolveClause (Nothing, _) = Just Nothing
            resolveClause (Just kw, lbl) = case topLevelKeyword ti kw scope of
                Just tok -> Just (Just (spanStart (locSpan tok), lbl))
                Nothing -> Nothing
        case traverse resolveClause rawClauses of
            Nothing -> pure ()
            Just maybeClauses ->
                let clauses = catMaybes maybeClauses
                 in when (strictlyIncreasing (map fst clauses)) $
                        emitWindowClauses src insideStart insideEnd clauses
        when (length (AST.windowPartitionBy spec) > 1) $
            listEdits
                L.removeWindowPartitionByExpression
                (AST.windowPartitionBy spec)
                (pure . exprSpan ctx ti)
        when (length (AST.windowOrderBy spec) > 1) $
            listEdits
                L.removeWindowOrderByExpression
                (AST.windowOrderBy spec)
                \(L _ item) ->
                    pure $
                        if isNothing (AST.orderDirection item) && isNothing (AST.orderNulls item)
                            then exprSpan ctx ti (AST.orderExpr item)
                            else Nothing
    where
        findOverParen ti afterIdx unitEnd = do
            (overIdx, overTok) <- nextSignificant ti afterIdx unitEnd
            guard (isWordCI "OVER" overTok)
            (parenIdx, L _ TokLParen) <- nextSignificant ti (overIdx + 1) unitEnd
            parenPairAt ti parenIdx

        frameUnitKw = \case
            AST.FrameRows -> "ROWS"
            AST.FrameRange -> "RANGE"
            AST.FrameGroups -> "GROUPS"

        strictlyIncreasing [] = True
        strictlyIncreasing [_] = True
        strictlyIncreasing (x : y : xs) = x < y && strictlyIncreasing (y : xs)

        emitWindowClauses _ _ _ [] = pure ()
        emitWindowClauses src insideStart insideEnd [(s, lbl)] =
            let !s' = max insideStart (precedingSpace src s)
             in addClauseEdit SafeClause s' insideEnd "" lbl
        emitWindowClauses src insideStart insideEnd ((s, lbl) : rest@((nextS, _) : _)) = do
            addClauseEdit SafeClause s nextS "" lbl
            emitWindowClauses src insideStart insideEnd rest

-- | Emit function-call edits and visit call arguments in AST order.
visitFunctionCall ::
    (Located AST.Query -> EditM ()) -> Located AST.Expr -> ByteSpan -> AST.FunctionCall -> EditM ()
visitFunctionCall visitQuery expr callSp fc = do
    ctx <- askCtx
    ti <- askTokens
    src <- askSource
    let ByteSpan _ unitEnd = ctxUnitSpan ctx
        (_, nameEnd) = absTuple ctx (locSpan (AST.functionName fc))
        (_, callEnd) = absTuple ctx callSp
    forM_ (duplicateTreatmentRange ti nameEnd unitEnd) \(kwStart, nextStart) ->
        addClauseEdit SafeClause kwStart nextStart "" L.removeDistinct
    listEdits L.removeFunctionArgument (AST.functionArgs fc) (pure . functionArgSpan ctx ti)
    forM_ (exprSpan ctx ti expr) \(start, end) -> do
        forM_ (AST.functionArgs fc) \arg ->
            let unwrapArg = case locValue arg of
                    AST.FunctionArgVariadic inner -> exprSpan ctx ti inner
                    AST.FunctionArgNulls inner _ -> exprSpan ctx ti inner
                    _ -> functionArgSpan ctx ti arg
             in forM_ (unwrapArg >>= sliceAbs src) \repl ->
                    addExprEdit UnwrapExpr start end repl L.simplifyFunctionToArgument
        forM_ (AST.functionParamArgs fc) \arg ->
            forM_ (functionArgSpan ctx ti arg >>= sliceAbs src) \repl ->
                addExprEdit UnwrapExpr start end repl L.simplifyFunctionToArgument
    case AST.functionOver fc of
        Just (AST.WindowRefSpec spec) ->
            let !afterNameIdx = partitionPoint (\t -> spanStart (locSpan t) < nameEnd) (tiTokens ti)
                argsEnd = case nextSignificant ti afterNameIdx callEnd of
                    Just (pIdx, L _ TokLParen) -> case parenPairAt ti pIdx of
                        Just pair -> spanEnd pair
                        _ -> nameEnd
                    _ -> nameEnd
                overAnchor = case topLevelKeyword ti "OVER" (argsEnd, callEnd) of
                    Just overTok -> spanStart (locSpan overTok)
                    Nothing -> argsEnd
             in windowSpecEdits spec overAnchor
        _ -> pure ()
    forM_ (exprSpan ctx ti expr) \(start, end) ->
        forM_ ["0", "1"] \repl ->
            addExprEdit AggressiveExpr start end repl L.simplifyFunctionLiteral
    forM_ (AST.functionParamArgs fc ++ AST.functionArgs fc) \(L _ arg) -> case arg of
        AST.FunctionArgExpr e -> visitExpr visitQuery e
        AST.FunctionArgNamed _ e -> visitExpr visitQuery e
        AST.FunctionArgVariadic e -> visitExpr visitQuery e
        AST.FunctionArgNulls e _ -> visitExpr visitQuery e
        AST.FunctionArgStar -> pure ()
    forM_ (AST.functionOrderBy fc) (visitExpr visitQuery . AST.orderExpr . locValue)
    forM_ (AST.functionLimit fc) \(L _ lim) -> do
        visitExpr visitQuery (AST.funcLimitFirst lim)
        traverse_ (visitExpr visitQuery) (AST.funcLimitSecond lim)
    forM_ (AST.functionWithinGroup fc) (visitExpr visitQuery . AST.orderExpr . locValue)
    traverse_ (visitExpr visitQuery) (AST.functionFilter fc)
    forM_ (AST.functionOver fc) \case
        AST.WindowRefSpec spec -> visitWindowSpec visitQuery spec
        AST.WindowRefName _ -> pure ()

-- | Traverse an expression in Rust @sqlparser@ AST order, emitting expression and literal edits.
visitExpr :: (Located AST.Query -> EditM ()) -> Located AST.Expr -> EditM ()
visitExpr visitQuery expr@(L sp node) = do
    ctx <- askCtx
    ti <- askTokens
    let src = ctxSource ctx
        edits = dialectEdit (ctxProfile ctx)
    case node of
        AST.ExprSequenceValue {} -> pure ()
        AST.ExprUnary AST.UnaryNot (L _ (AST.ExprExists q)) -> do
            forM_ (exprSpan ctx ti expr) \(start, end) ->
                addExprEdit AggressiveExpr start end "0" L.simplifyExists
            visitQuery q
        AST.ExprBinary _ left right -> do
            forM_ (exprSpan ctx ti expr) \(start, end) -> do
                forM_ [left, right] \cand ->
                    forM_ (sliceExpr ctx ti cand) \repl ->
                        addExprEdit UnwrapExpr start end repl L.simplifyBinaryExpression
                forM_ ["0", "1", "'0'"] \repl ->
                    addLowYieldExprEdit start end repl L.simplifyBinaryExpression
            visitExpr visitQuery left
            visitExpr visitQuery right
        AST.ExprUnary _ operand -> do
            forM_ (exprSpan ctx ti expr) \(start, end) -> do
                forM_ (sliceExpr ctx ti operand) \repl ->
                    addExprEdit UnwrapExpr start end repl L.simplifyUnaryExpression
                forM_ ["0", "1", "'0'"] \repl ->
                    addLowYieldExprEdit start end repl L.simplifyUnaryExpression
            visitExpr visitQuery operand
        AST.ExprParen inner -> do
            forM_ (exprSpan ctx ti expr) \(start, end) ->
                forM_ (sliceExpr ctx ti inner) \repl ->
                    addExprEdit UnwrapExpr start end repl L.simplifyParenthesizedExpression
            visitExpr visitQuery inner
        AST.ExprExists q -> do
            forM_ (exprSpan ctx ti expr) \(start, end) ->
                addExprEdit AggressiveExpr start end "0" L.simplifyExists
            visitQuery q
        AST.ExprSubquery q -> do
            let replacement
                    | editFetchIsBarrier edits && AST.queryHasFetchOrRowOffset (locValue q) = Nothing
                    | otherwise = case scalarLiteralSpan (locValue q) of
                        Just litSp -> sliceAbs src (absTuple ctx litSp)
                        Nothing -> do
                            core <- plainSelect (locValue q)
                            guard (isNothing (AST.selectFrom core))
                            [L _ item] <- Just (AST.selectItems core)
                            bytes <- sliceExpr ctx ti (AST.selectItemExpr item)
                            pure ("(" <> bytes <> ")")
            forM_ (exprSpan ctx ti expr) \(start, end) ->
                forM_ replacement \repl ->
                    when (BS.length repl < end - start) $
                        addExprEdit UnwrapExpr start end repl L.simplifyScalarSubquery
            visitQuery q
        AST.ExprInList _ lhs items -> do
            listEdits L.removeInList items (pure . exprSpan ctx ti)
            forM_ (exprSpan ctx ti expr) \(start, end) -> do
                forM_ (sliceExpr ctx ti lhs) \repl ->
                    addExprEdit UnwrapExpr start end repl L.simplifyInList
                forM_ ["1", "0"] \repl ->
                    addLowYieldExprEdit start end repl L.simplifyInList
            visitExpr visitQuery lhs
            mapM_ (visitExpr visitQuery) items
        AST.ExprInSubquery _ origin lhs q -> do
            forM_ (exprSpan ctx ti expr) \(start, end) -> do
                forM_ (sliceExpr ctx ti lhs) \repl ->
                    addExprEdit UnwrapExpr start end repl L.simplifyInSubquery
                forM_ ["1", "0"] \repl ->
                    addLowYieldExprEdit start end repl L.simplifyInSubquery
            visitExpr visitQuery lhs
            case origin of
                AST.InSubqueryWritten -> visitQuery q
                AST.InSubqueryGlobalWritten -> visitQuery q
                AST.InSubqueryTableShorthand -> pure ()
        AST.ExprBetween _ inner low high -> do
            forM_ (exprSpan ctx ti expr) \(start, end) -> do
                forM_ [inner, low, high] \cand ->
                    forM_ (sliceExpr ctx ti cand) \repl ->
                        addExprEdit UnwrapExpr start end repl L.simplifyBetween
                forM_ ["1", "0"] \repl ->
                    addLowYieldExprEdit start end repl L.simplifyBetween
            visitExpr visitQuery inner
            visitExpr visitQuery low
            visitExpr visitQuery high
        AST.ExprLike _ likeOp inner pat mEsc -> do
            when (likeOp == AST.LikeLike || likeOp == AST.LikeILike) $
                forM_ (exprSpan ctx ti expr) \(start, end) -> do
                    forM_ (sliceExpr ctx ti inner) \repl ->
                        addExprEdit UnwrapExpr start end repl L.simplifyLike
                    forM_ ["1", "0"] \repl ->
                        addLowYieldExprEdit start end repl L.simplifyLike
            visitExpr visitQuery inner
            visitExpr visitQuery pat
            traverse_ (visitExpr visitQuery) mEsc
        AST.ExprIsNull _ inner -> do
            forM_ (exprSpan ctx ti expr) \(start, end) -> do
                forM_ (sliceExpr ctx ti inner) \repl ->
                    addExprEdit UnwrapExpr start end repl L.simplifyIsNull
                forM_ ["0", "1"] \repl ->
                    addLowYieldExprEdit start end repl L.simplifyIsNull
            visitExpr visitQuery inner
        AST.ExprCase (AST.CaseExpr mOp whens mElse) -> do
            -- Child positions identify *this* CASE's introducers, even when
            -- adjacent arms contain nested CASEs or keyword-looking comments.
            let keywordStart word offset = do
                    (_, tok) <- previousSignificant ti offset
                    guard (isWordCI word tok)
                    pure (spanStart (locSpan tok))
                beforeChild word child = keywordStart word (fst (absTuple ctx (locSpan child)))
                whenStarts = map (beforeChild "WHEN" . fst) whens
                endStart = keywordStart "END" (snd (absTuple ctx sp))
                afterWhens = maybe endStart (beforeChild "ELSE") mElse
                removeArm label (Just start) (Just end) = addExprEdit UnwrapExpr start end "" label
                removeArm _ _ _ = pure ()
            case whenStarts of
                _ : _ : _ -> zipWithM_ (removeArm L.removeCaseWhen) whenStarts (drop 1 whenStarts ++ [afterWhens])
                _ -> pure ()
            forM_ mElse \elseExpr -> removeArm L.removeCaseElse (beforeChild "ELSE" elseExpr) endStart
            forM_ (exprSpan ctx ti expr) \(start, end) -> do
                forM_ whens \(_, res) ->
                    forM_ (sliceExpr ctx ti res) \repl ->
                        addExprEdit UnwrapExpr start end repl L.simplifyCaseResult
                forM_ mElse \elseExpr ->
                    forM_ (sliceExpr ctx ti elseExpr) \repl ->
                        addExprEdit UnwrapExpr start end repl L.simplifyCaseElse
                forM_ ["0", "1"] \repl ->
                    addExprEdit AggressiveExpr start end repl L.simplifyCaseLiteral
            traverse_ (visitExpr visitQuery) mOp
            forM_ whens \(cond, res) -> do
                visitExpr visitQuery cond
                visitExpr visitQuery res
            traverse_ (visitExpr visitQuery) mElse
        AST.ExprTuple items -> do
            listEdits L.removeTupleItem items (pure . exprSpan ctx ti)
            mapM_ (visitExpr visitQuery) items
        AST.ExprCall (L callSp fc) -> visitFunctionCall visitQuery expr callSp fc
        AST.ExprIsNormalized _ _ inner -> visitExpr visitQuery inner
        AST.ExprSpecialFunc sc -> do
            forM_ (exprSpan ctx ti expr) \(start, end) -> do
                forM_ (AST.specialFuncExprs sc) \inner ->
                    forM_ (sliceExpr ctx ti inner) \repl ->
                        addExprEdit UnwrapExpr start end repl L.simplifyFunctionToArgument
                forM_ ["0", "1"] \repl ->
                    addExprEdit AggressiveExpr start end repl L.simplifyFunctionLiteral
            mapM_ (visitExpr visitQuery) (AST.specialFuncExprs sc)
            forM_ (AST.specialFuncOrderBy sc) (visitExpr visitQuery . AST.orderExpr . locValue)
            traverse_ (visitExpr visitQuery) (AST.specialFuncFilter sc)
            forM_ (AST.specialFuncOver sc) \case
                AST.WindowRefSpec spec -> visitWindowSpec visitQuery spec
                AST.WindowRefName _ -> pure ()
        AST.ExprCast style inner ty -> do
            when (style /= AST.CastDotColon) $
                forM_ (exprSpan ctx ti expr) \(start, end) -> do
                    addTypeEdits (absTuple ctx (locSpan ty))
                    forM_ (sliceExpr ctx ti inner) \repl -> do
                        addExprEdit UnwrapExpr start end repl L.simplifyCast
                        forM_ ["0", "1"] \lit ->
                            addExprEdit AggressiveExpr start end lit L.simplifyCastLiteral
            visitExpr visitQuery inner
        AST.ExprCastExpr inner tyExpr -> do
            listEdits L.removeFunctionArgument [inner, tyExpr] (pure . exprSpan ctx ti)
            forM_ (exprSpan ctx ti expr) \(start, end) -> do
                forM_ [inner, tyExpr] \arg ->
                    forM_ (sliceExpr ctx ti arg) \repl ->
                        addExprEdit UnwrapExpr start end repl L.simplifyFunctionToArgument
                forM_ ["0", "1"] \repl ->
                    addExprEdit AggressiveExpr start end repl L.simplifyFunctionLiteral
            visitExpr visitQuery inner
            visitExpr visitQuery tyExpr
        AST.ExprLiteral lit -> do
            addScalarEdit sp (isStringLiteral lit)
            addLiteralShrinkEdits lit sp
        AST.ExprNull -> addScalarEdit sp False
        AST.ExprBoolean _ -> addScalarEdit sp False
        AST.ExprParam AST.ParamPositional _ -> addScalarEdit sp False
        AST.ExprCharsetString _ (L litSp lit) -> addScalarEdit litSp (isStringLiteral lit)
        AST.ExprUnicodeEscape (L _ lit) _ -> addScalarEdit sp (isStringLiteral lit)
        AST.ExprTypedString {} -> pure ()
        AST.ExprLambda _ body -> visitExpr visitQuery body
        AST.ExprSubscript base lo hi step ->
            traverse_ (visitExpr visitQuery) (AST.subscriptExprs base lo hi step)
        AST.ExprField base _ -> visitExpr visitQuery base
        AST.ExprFieldIndex base index
            | editTypedParamFieldAccessAtomic edits
            , AST.ExprParen (L _ AST.ExprTypedQueryParam {}) <- locValue base
            , spanEnd (locSpan base) + 1 == spanStart (locSpan index) ->
                -- Unwrapping the last pair in (parameter).1 would change
                -- the numeric field index to a leading-dot number.
                pure ()
            | otherwise -> visitExpr visitQuery base
        AST.ExprFieldStar base -> visitExpr visitQuery base
        AST.ExprIsTrue _ inner -> visitExpr visitQuery inner
        AST.ExprIsFalse _ inner -> visitExpr visitQuery inner
        AST.ExprIsUnknown _ inner -> visitExpr visitQuery inner
        AST.ExprIsDistinct _ left right -> do
            visitExpr visitQuery left
            visitExpr visitQuery right
        AST.ExprQuantified _ _ left right -> do
            visitExpr visitQuery left
            visitExpr visitQuery right
        AST.ExprArray items -> mapM_ (visitExpr visitQuery) items
        AST.ExprArrayQuery q -> visitQuery q
        AST.ExprKeyValues kind fields -> forM_ fields \(key, value) -> do
            when (kind == AST.MapLiteral) (visitExpr visitQuery key)
            visitExpr visitQuery value
        AST.ExprCollate inner _ -> visitExpr visitQuery inner
        -- Like a typed string, this production requires a string token.
        -- Generic scalar edits could replace it with a number or NULL.
        AST.ExprInterval _ AST.IntervalPrefixPrecision {} -> pure ()
        AST.ExprInterval inner _ -> visitExpr visitQuery inner
        AST.ExprWildcardModifier base _ repls _ -> do
            visitExpr visitQuery base
            forM_ repls (visitExpr visitQuery . fst)
        AST.ExprWildcardApply base fn _ -> do
            visitExpr visitQuery base
            visitExpr visitQuery fn
        AST.ExprListComprehension body _ listExpr mCond -> do
            visitExpr visitQuery body
            visitExpr visitQuery listExpr
            traverse_ (visitExpr visitQuery) mCond
        AST.ExprColumn (L _ (AST.Name [L _ (AST.NamePart raw False)]))
            | isDialectNiladicBuiltin (dialectGrammar (ctxProfile ctx)) raw ->
                let (start, end) = absTuple ctx sp
                 in forM_ ["0", "1"] \repl ->
                        addExprEdit AggressiveExpr start end repl L.simplifyFunctionLiteral
        AST.ExprColumn (L _ (AST.Name [L partSp (AST.NamePart _ True)]))
            | editDoubleQuotedNameIsString edits
            , Just rawSlice <- sliceAbs src (absTuple ctx partSp)
            , BS.isPrefixOf "\"" rawSlice ->
                addScalarEdit sp False
        AST.ExprColumn _ -> pure ()
        AST.ExprStar -> pure ()
        AST.ExprQualifiedStar _ -> pure ()
        AST.ExprParam AST.ParamUser _ -> pure ()
        AST.ExprParam AST.ParamSystem _ -> pure ()
        AST.ExprTypedQueryParam {} -> pure ()
        AST.ExprDefault -> pure ()
        AST.ExprBareKeyword _ -> pure ()

-- | Traverse expressions inside a 'AST.WindowSpec'.
visitWindowSpec :: (Located AST.Query -> EditM ()) -> AST.WindowSpec -> EditM ()
visitWindowSpec visitQuery spec = do
    mapM_ (visitExpr visitQuery) (AST.windowPartitionBy spec)
    forM_ (AST.windowOrderBy spec) (visitExpr visitQuery . AST.orderExpr . locValue)
    traverse_ visitFrame (AST.windowFrame spec)
    where
        visitFrame frame = do
            visitBound (AST.windowFrameStart frame)
            traverse_ visitBound (AST.windowFrameEnd frame)
        visitBound = \case
            AST.BoundPreceding e -> visitExpr visitQuery e
            AST.BoundFollowing e -> visitExpr visitQuery e
            _ -> pure ()

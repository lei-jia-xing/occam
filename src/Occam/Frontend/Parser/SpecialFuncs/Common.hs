-- | Shared expression callbacks, comma-call fallbacks, and clause helpers for built-in special function parsers.
module Occam.Frontend.Parser.SpecialFuncs.Common (
    ExprCallbacks (..),
    checkSpecialArgCount,
    expectAnyWordCI,
    fallbackCommaCall,
    mkSpecialExpr,
    parseNormalizationForm,
    parseFilterPredicate,
    parseOptionalFilterAndOver,
    parseSpecialCommaCall,
    requireBuiltinP,
    restorePos,
    savePos,
    startsSpecialCommaDistinctOrAll,
    (|||),
) where

import Control.Monad (void, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Cont (evalContT)
import Control.Monad.Trans.State.Strict (gets, modify')
import Data.ByteString (ByteString)
import Data.Foldable (find, for_)
import Data.Functor (($>), (<&>))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Frontend.AST.Expr
import Occam.Frontend.Lexer (Token (..), asciiEqCI)
import Occam.Frontend.Parser.Core
import Occam.Frontend.Span (ByteSpan, Located (..))
import Occam.Parser.Grammar (
    BuiltinGrammar (..),
    ExprGrammar (..),
    GrammarProfile (..),
    Support (..),
 )

-- | Expression/type/query parsing hooks passed cleanly from "Occam.Frontend.Parser.Expr".
data ExprCallbacks = ExprCallbacks
    { ecExpr :: P (Located Expr)
    , ecExprPrec :: Int -> P (Located Expr)
    , ecTypeName :: P (Located TypeName)
    , ecOrderItem :: P (Located OrderItem)
    , ecWindowRef :: P WindowRef
    , ecCallTail :: Located Name -> P (Located FunctionCall)
    , ecComparePrec :: Int
    }

savePos :: P Int
savePos = gets psPos

restorePos :: Int -> P ()
restorePos pos = modify' (\st -> st {psPos = pos})

expectAnyWordCI :: [ByteString] -> P ByteString
expectAnyWordCI ws = do
    m <- matchAnyWordCI ws
    case m of
        Just (_, w) -> pure w
        Nothing -> do
            sp <- currentSpan
            throwParse
                ParseUnexpectedToken
                sp
                ("expected one of: " <> T.intercalate ", " (map TE.decodeLatin1 ws))

-- | Parse an optional Unicode normalization form keyword (@NFC@/@NFD@/@NFKC@/@NFKD@).
parseNormalizationForm :: P (Maybe NormalizationForm)
parseNormalizationForm =
    matchAnyWordCI (map fst normalizationForms)
        <&> (>>= \(_, w) -> snd <$> find ((`asciiEqCI` w) . fst) normalizationForms)
    where
        normalizationForms =
            [ ("NFC", NormNfc)
            , ("NFD", NormNfd)
            , ("NFKC", NormNfkc)
            , ("NFKD", NormNfkd)
            ]

mkSpecialExpr ::
    SpecialFuncKind ->
    Located Name ->
    [Located Expr] ->
    [Located TypeName] ->
    [Located OrderItem] ->
    Maybe (Located Expr) ->
    Maybe WindowRef ->
    ByteSpan ->
    P (Located Expr)
mkSpecialExpr kind name exprs types orderBy flt ovr startSp =
    locatedSpanning
        startSp
        ( ExprSpecialFunc
            SpecialFuncCall
                { specialFuncKind = kind
                , specialFuncName = name
                , specialFuncExprs = exprs
                , specialFuncTypes = types
                , specialFuncOrderBy = orderBy
                , specialFuncFilter = flt
                , specialFuncOver = ovr
                }
        )

requireBuiltinP :: (BuiltinGrammar -> Support) -> ByteSpan -> Text -> P ()
requireBuiltinP sel sp label =
    void (requireSupport (sel . gramBuiltins) sp label)

-- | Parse a FILTER body after the caller has checked dialect and function support.
parseFilterPredicate :: P (Located Expr) -> P (Located Expr)
parseFilterPredicate predicate = inParens do
    withoutWhere <- asksGrammar (exprAggregateFilterWithoutWhere . gramExpr)
    if withoutWhere then void (matchWordCI "WHERE") else void (expectWordCI "WHERE")
    predicate

parseOptionalFilterAndOver :: ExprCallbacks -> P (Maybe (Located Expr), Maybe WindowRef)
parseOptionalFilterAndOver cb = do
    flt <- whenWordTok "FILTER" \tok -> do
        _ <- requireSupport (exprAggregateFilter . gramExpr) (locSpan tok) "aggregate FILTER clause"
        parseFilterPredicate (ecExpr cb)
    ovr <- whenWord "OVER" (ecWindowRef cb)
    pure (flt, ovr)

parseSpecialCommaCall ::
    ExprCallbacks ->
    Located Name ->
    Bool ->
    Bool ->
    P (Located FunctionCall)
parseSpecialCommaCall cb name allowDistinct allowEmpty = do
    _ <- expectTok TokLParen
    isEmpty <- (== Just TokRParen) <$> peekToken
    (distinct, args) <-
        if isEmpty
            then
                if allowEmpty
                    then pure (False, [])
                    else unexpectedHere "expected function arguments"
            else do
                distinct <- parseOptionalDistinct
                args <- parseDelimitedCommaList TokRParen (withLocated (FunctionArgExpr <$> ecExpr cb))
                pure (distinct, args)
    _ <- expectTok TokRParen
    locatedSpanning
        (locSpan name)
        FunctionCall
            { functionName = name
            , functionParamArgs = []
            , functionDistinct = distinct
            , functionArgs = args
            , functionOrderBy = []
            , functionSeparator = Nothing
            , functionLimit = Nothing
            , functionWithinGroup = []
            , functionFilter = Nothing
            , functionNullTreatment = Nothing
            , functionOver = Nothing
            }
    where
        parseOptionalDistinct
            | not allowDistinct = pure False
            | otherwise = evalContT do
                onWord "DISTINCT" (pure True)
                lift do
                    next1 <- fmap locValue <$> peekTokAt 1
                    if next1 `elem` [Just TokRParen, Just TokComma]
                        then pure False
                        else matchWordCI "ALL" $> False

fallbackCommaCall ::
    ExprCallbacks ->
    Located Name ->
    Bool ->
    Bool ->
    Int ->
    P (Maybe (Located Expr))
fallbackCommaCall cb name allowDistinct allowEmpty saved = do
    restorePos saved
    Just . rewrap ExprCall <$> parseSpecialCommaCall cb name allowDistinct allowEmpty

startsSpecialCommaDistinctOrAll :: Bool -> P Bool
startsSpecialCommaDistinctOrAll False = pure False
startsSpecialCommaDistinctOrAll True = evalContT do
    isDist <- lift (wordIsCurrent "DISTINCT")
    when isDist (earlyExit True)
    isAll <- lift (wordIsCurrent "ALL")
    if not isAll
        then pure False
        else lift do
            next1 <- fmap locValue <$> peekTokAt 1
            pure (next1 `notElem` [Just TokRParen, Just TokComma])

checkSpecialArgCount :: ByteSpan -> Text -> Maybe (Int, Maybe Int) -> Int -> P ()
checkSpecialArgCount sp fnName range argCount =
    for_ range \(minArgs, mMaxArgs) ->
        when (argCount < minArgs || maybe False (argCount >) mMaxArgs) $
            throwParse ParseUnexpectedToken sp ("invalid argument count for " <> fnName)

(|||) :: P Bool -> P Bool -> P Bool
a ||| b = (||) <$> a <*> b
infixr 2 |||
{-# INLINE (|||) #-}

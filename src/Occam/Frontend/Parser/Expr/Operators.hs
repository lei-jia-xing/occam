-- | Recognize infix operators without consuming input and assign their binding powers.
module Occam.Frontend.Parser.Expr.Operators (
    InfixKind (..),
    InfixDesc (infixDescKind, infixDescPrecedence, infixDescRightAssoc),
    peekInfix,
    peekInfixAt,
    precBitOr,
    precCast,
    precCompare,
    precMul,
    precMySQLConcat,
    precNot,
    precOther,
    precUnary,
    usesPostgreSQLOperators,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Maybe (MaybeT (..), runMaybeT)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Foldable (find)
import Data.Set qualified as Set
import Occam.Frontend.AST.Expr
import Occam.Frontend.Lexer
import Occam.Frontend.Parser.Core
import Occam.Frontend.Span (Located (..))
import Occam.Parser.Grammar (
    ExprGrammar (..),
    GrammarProfile (..),
    InRhsStyle (..),
    MySQLPipesMode (..),
    SymbolicOperatorStyle (..),
    isSupported,
 )

-- | Binding powers for the Pratt loop; higher binds tighter.
precOr
    , precXor
    , precAnd
    , precNot
    , precCompare
    , precMySQLPredicate
    , precSqliteRelational
    , precOther
    , precConcat
    , precBitOr
    , precBitAnd
    , precShift
    , precAdd
    , precMul
    , precPow
    , precMySQLConcat
    , precUnary
    , precCast ::
        Int
precOr = 1
precXor = 2
precAnd = 3
precNot = 4
precCompare = 5
-- MySQL-family comparisons can take an entire predicate as their operand.
precMySQLPredicate = precCompare + 1
precSqliteRelational = 6
precOther = 7
precBitOr = 8
precBitAnd = 9
precShift = 10
precConcat = 11
precAdd = 12
precMul = 13
precPow = 14
precMySQLConcat = 15
precUnary = 16
precCast = 17

data InfixKind
    = InfixBinary !BinaryOp
    | InfixIs
    | InfixBetween !Bool
    | InfixIn !Bool !InSubqueryOrigin
    | InfixLike !Bool !LikeOp

data InfixDesc = InfixDesc
    { infixDescKind :: !InfixKind
    , infixDescPrecedence :: !Int
    , infixDescRightAssoc :: !Bool
    }

peekInfix :: P (Maybe InfixDesc)
peekInfix = peekInfixAt 0

-- | Read the same operator grammar at a relative position without consuming it.
peekInfixAt :: Int -> P (Maybe InfixDesc)
peekInfixAt offset = runMaybeT (wordInfix <|> tokInfix)
    where
        plain op prec = InfixDesc (InfixBinary op) prec False
        predDesc kind = InfixDesc kind precCompare False

        wordInfix = do
            (_, raw) <- MaybeT (wordAt offset)
            grammar <- lift (asksGrammar gramExpr)
            desc <- case find (\(w, _) -> asciiEqCI w raw) (wordTable grammar) of
                Just (_, found) -> pure found
                Nothing
                    | asciiEqCI "GLOBAL" raw
                    , exprInRhsStyle grammar == InClickHouseNamed -> do
                        negated <- lift (wordIsAt (offset + 1) "NOT")
                        guard =<< lift (wordIsAt (offset + if negated then 2 else 1) "IN")
                        pure (predDesc (InfixIn negated InSubqueryGlobalWritten))
                    | otherwise -> do
                        guard (asciiEqCI "NOT" raw)
                        (_, nextRaw) <- MaybeT (wordAt (offset + 1))
                        (_, kind) <- MaybeT . pure $ find (\(w, _) -> asciiEqCI w nextRaw) (notWordTable grammar)
                        pure (predDesc kind)
            case infixDescKind desc of
                InfixBinary OpSoundsLike -> guard =<< lift (wordIsAt (offset + 1) "LIKE")
                InfixBinary OpMemberOf ->
                    guard =<< lift do
                        ofKeyword <- wordIsAt (offset + 1) "OF"
                        next <- peekTokAt (offset + 1)
                        pure (ofKeyword || fmap locValue next == Just TokLParen)
                InfixLike negated LikeSimilar -> guard =<< lift (wordIsAt (offset + if negated then 2 else 1) "TO")
                _ -> pure ()
            pure desc

        tokInfix = do
            L sp tok <- MaybeT (peekTokAt offset)
            exprGram <- lift (asksGrammar gramExpr)
            case tok of
                TokOperator raw
                    | usesPostgreSQLOperators exprGram
                    , unmodeledQuestionOperator raw ->
                        lift
                            (throwParse ParseUnsupported sp ("unmodeled PostgreSQL question-mark operator: " <> decodeBS raw))
                _ -> pure ()
            MaybeT (pure (tokenInfix exprGram tok))

        wordTable grammar =
            [ ("OR", plain OpOr precOr)
            , ("AND", plain OpAnd precAnd)
            , ("IS", predDesc InfixIs)
            , ("BETWEEN", predDesc (InfixBetween False))
            , ("IN", predDesc (InfixIn False InSubqueryWritten))
            ]
                ++ [("XOR", plain OpXor precXor) | isSupported (exprLogicalXor grammar)]
                ++ [("SOUNDS", plain OpSoundsLike precMySQLPredicate) | isSupported (exprSoundsLike grammar)]
                ++ [("MEMBER", plain OpMemberOf precMySQLPredicate) | isSupported (exprMemberOf grammar)]
                ++ [ (word, plain op precMul)
                   | isSupported (exprWordArithmetic grammar)
                   , (word, op) <- [("DIV", OpIntDiv), ("MOD", OpMod)]
                   ]
                ++ [(word, predDesc (InfixLike False op)) | (word, op) <- patternWords grammar False]

        notWordTable grammar =
            [ ("BETWEEN", InfixBetween True)
            , ("IN", InfixIn True InSubqueryWritten)
            ]
                ++ [(word, InfixLike True op) | (word, op) <- patternWords grammar True]

        patternWords grammar negated =
            [("LIKE", LikeLike)]
                ++ [("SIMILAR", LikeSimilar) | isSupported (exprSimilarTo grammar)]
                ++ [ (word, op)
                   | (word, op) <-
                        [ ("ILIKE", LikeILike)
                        , ("GLOB", LikeGlob)
                        , ("REGEXP", LikeRegexp)
                        , ("RLIKE", LikeRegexp)
                        , ("MATCH", LikeMatch)
                        ]
                   , let keyword = if negated then "NOT " <> word else word
                   , Set.member keyword (exprPatternKeywords grammar)
                   ]

tokenInfix :: ExprGrammar -> Token -> Maybe InfixDesc
tokenInfix exprGram = \case
    TokEq -> plain OpEq precCompare
    TokPlus -> plain OpAdd precAdd
    TokMinus -> plain OpSub precAdd
    TokStar -> plain OpMul precMul
    TokSlash -> plain OpDiv precMul
    TokArrow -> plain OpJsonGet (ordinaryOperatorPrecedence exprGram precConcat)
    TokDoubleArrow -> plain OpJsonGetText (ordinaryOperatorPrecedence exprGram precConcat)
    TokQuestion | usesPostgreSQLOperators exprGram -> plain OpJsonbExists precOther
    TokColonEq -> Just (InfixDesc (InfixBinary (OpCustom ":=")) 0 True)
    TokOperator raw -> operatorInfix exprGram raw
    _ -> Nothing
    where
        plain op prec = Just (InfixDesc (InfixBinary op) prec False)

operatorInfix :: ExprGrammar -> ByteString -> Maybe InfixDesc
operatorInfix exprGram = \case
    "<" -> binary OpLt relationalPrecedence
    "<=" -> binary OpLtEq relationalPrecedence
    ">" -> binary OpGt relationalPrecedence
    ">=" -> binary OpGtEq relationalPrecedence
    "<>" -> binary OpNotEq precCompare
    "!=" -> binary OpNotEq precCompare
    "~~" -> ordinary (OpCustom "~~") precCompare
    "!~~" -> ordinary (OpCustom "!~~") precCompare
    "~~*" -> ordinary (OpCustom "~~*") precCompare
    "!~~*" -> ordinary (OpCustom "!~~*") precCompare
    "~" -> ordinary OpRegexMatch precCompare
    "~*" -> ordinary OpRegexIMatch precCompare
    "!~" -> ordinary OpRegexNotMatch precCompare
    "!~*" -> ordinary OpRegexNotIMatch precCompare
    "||" -> case exprSymbolicOperators exprGram of
        SharedSymbolicOperators -> binary OpConcat precConcat
        PostgreSQLSymbolicOperators -> binary OpConcat precOther
        MySQLSymbolicOperators PipesAsOr -> binary OpOr precOr
        MySQLSymbolicOperators PipesAsConcat -> binary OpConcat precMySQLConcat
        MySQLSymbolicOperators PipesModeUnknown -> Nothing -- Unit parser preserves it as opaque.
    "&&" -> case exprSymbolicOperators exprGram of
        SharedSymbolicOperators -> binary OpOverlap precConcat
        PostgreSQLSymbolicOperators -> binary OpOverlap precOther
        MySQLSymbolicOperators _ -> binary OpAnd precAnd
    "@>" -> ordinary OpContains precConcat
    "<@" -> ordinary OpContainedBy precConcat
    "->" -> ordinary OpJsonGet precConcat
    "->>" -> ordinary OpJsonGetText precConcat
    "#>" -> ordinary OpJsonPathGet precConcat
    "#>>" -> ordinary OpJsonPathGetText precConcat
    "%" -> binary OpMod precMul
    "//" -> binary OpIntDiv precMul
    "^"
        | not (isSupported (exprCaret exprGram)) -> Nothing
        | exprCaretIsBitXor exprGram -> binary OpBitXor precPow
        | otherwise -> binary OpPow precPow
    "**"
        | usesPostgreSQLOperators exprGram -> binary (OpCustom "**") precOther
        | otherwise -> binary OpPow precPow
    "<<" -> binary OpShiftLeft (bitwise precShift)
    ">>" -> binary OpShiftRight (bitwise precShift)
    "|" -> binary OpBitOr (bitwise precBitOr)
    "&" -> binary OpBitAnd (bitwise precBitAnd)
    "#" -> binary OpBitXor (bitwise precBitAnd)
    raw -> binary (OpCustom raw) precOther
    where
        binary op prec = Just (InfixDesc (InfixBinary op) prec (op == OpPow && exprPowerRightAssociative exprGram))
        ordinary op otherPrec = binary op (ordinaryOperatorPrecedence exprGram otherPrec)
        -- SQLite groups MATCH/LIKE/equality together, below relational operators.
        relationalPrecedence
            | isSupported (exprSqlitePredicates exprGram) = precSqliteRelational
            | otherwise = precCompare
        bitwise prec
            | exprBitwiseGenericPrec exprGram = precOther
            | otherwise = prec

-- PostgreSQL's "any other operator" band is left-associative. In that
-- dialect JSON extraction, containment, concatenation and regex operators
-- must not bind more or less tightly than the bare JSONB existence operator.
ordinaryOperatorPrecedence :: ExprGrammar -> Int -> Int
ordinaryOperatorPrecedence grammar otherPrec
    | usesPostgreSQLOperators grammar = precOther
    | otherwise = otherPrec

unmodeledQuestionOperator :: ByteString -> Bool
unmodeledQuestionOperator raw = BS.elem 63 raw && raw `notElem` ["?|", "?&"]

usesPostgreSQLOperators :: ExprGrammar -> Bool
usesPostgreSQLOperators = (== PostgreSQLSymbolicOperators) . exprSymbolicOperators

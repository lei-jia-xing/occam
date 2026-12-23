-- | Shared expression, literal, name, and scalar-type syntax nodes.
module Occam.Frontend.AST.Expr (
    NamePart (..),
    Name (..),
    Alias (..),
    Literal (..),
    PartitionSelection (..),
    partitionSelectionExpr,
    ParamKind (..),
    Expr (..),
    SequenceValueKind (..),
    InSubqueryOrigin (..),
    KeyValueKind (..),
    subscriptExprs,
    IntervalModifier (..),
    UnaryOp (..),
    BinaryOp (..),
    InPlacement (..),
    LikeOp (..),
    Quantifier (..),
    CastStyle (..),
    NormalizationForm (..),
    SpecialFuncKind (..),
    SpecialFuncCall (..),
    FunctionCall (..),
    FunctionLimit (..),
    NullTreatment (..),
    FunctionArg (..),
    CaseExpr (..),
    WindowRef (..),
    WindowSpec (..),
    WindowFrame (..),
    WindowFrameUnit (..),
    WindowFrameExclusion (..),
    WindowBound (..),
    OrderItem (..),
    SortDirection (..),
    NullsOrder (..),
    TypeName (..),
    TypeArg (..),
    IndexKeyPart (..),
    OpaqueBody (..),
    OpaqueKind (..),
) where

import Data.ByteString (ByteString)
import Data.Maybe (catMaybes)
import {-# SOURCE #-} Occam.Frontend.AST.Query (Query)
import Occam.Frontend.Diagnostic (OpaqueBody (..), OpaqueKind (..))
import Occam.Frontend.Lexer (LiteralKind (..))
import Occam.Frontend.Span (ByteSpan, Located)

-- ---------------------------------------------------------------------------
-- Names, literals, and parameters
-- ---------------------------------------------------------------------------

{- | One identifier component.  'namePartRaw' is the exact source spelling
(quotes included when quoted); 'namePartQuoted' distinguishes quoted
identifiers from unquoted keywords/identifiers for case folding.
-}
data NamePart = NamePart
    { namePartRaw :: !ByteString
    , namePartQuoted :: !Bool
    }
    deriving (Eq, Ord, Show)

-- | A possibly schema-qualified object or column name.
newtype Name = Name
    { nameParts :: [Located NamePart]
    }
    deriving (Eq, Ord, Show)

-- | Table / subquery alias, optionally with a column-name list.
data Alias = Alias
    { aliasName :: !(Located NamePart)
    , aliasColumns :: ![Located NamePart]
    , aliasPrefixColon :: !(Maybe ByteSpan)
    }
    deriving (Eq, Ord, Show)

-- | Literal token with its original source spelling.
data Literal = Literal
    { literalKind :: !LiteralKind
    , literalRaw :: !ByteString
    }
    deriving (Eq, Ord, Show)

-- | A storage partition value or a written ClickHouse partition ID.
data PartitionSelection = PartitionValue !(Located Expr) | PartitionId !(Located Literal)
    deriving (Eq, Show)

partitionSelectionExpr :: PartitionSelection -> Maybe (Located Expr)
partitionSelectionExpr (PartitionValue value) = Just value
partitionSelectionExpr PartitionId {} = Nothing

-- | Distinguishes positional placeholders from user and system variables.
data ParamKind
    = ParamPositional
    | ParamUser
    | ParamSystem
    deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- Expressions
-- ---------------------------------------------------------------------------

-- | The table shorthand has query semantics but no written inner clauses.
data InSubqueryOrigin
    = InSubqueryWritten
    | InSubqueryTableShorthand
    | -- | ClickHouse GLOBAL changes where the RHS executes.
      InSubqueryGlobalWritten
    deriving (Eq, Show)

data KeyValueKind = StructLiteral | MapLiteral
    deriving (Eq, Show)

data SequenceValueKind = SequenceNext | SequencePrevious
    deriving (Eq, Show)

-- | Expression tree; spans cover the full expression text.
data Expr
    = ExprLiteral !Literal
    | ExprNull
    | ExprBoolean !Bool
    | ExprColumn !(Located Name)
    | ExprSequenceValue !SequenceValueKind !(Located Name)
    | ExprStar
    | ExprQualifiedStar !(Located Name)
    | ExprParam !ParamKind !ByteString
    | ExprTypedQueryParam !(Located ByteString) !(Located TypeName)
    | ExprDefault
    | ExprUnary !UnaryOp !(Located Expr)
    | ExprBinary !BinaryOp !(Located Expr) !(Located Expr)
    | ExprCast !CastStyle !(Located Expr) !(Located TypeName)
    | ExprCastExpr !(Located Expr) !(Located Expr)
    | ExprLambda ![Located NamePart] !(Located Expr)
    | ExprCharsetString !ByteString !(Located Literal)
    | ExprTypedString !ByteString !(Located Literal)
    | ExprUnicodeEscape !(Located Literal) !(Located Literal)
    | ExprSubscript
        !(Located Expr)
        !(Maybe (Located Expr))
        !(Maybe (Located Expr))
        !(Maybe (Located Expr))
    | ExprField !(Located Expr) !(Located NamePart)
    | ExprFieldIndex !(Located Expr) !(Located ByteString)
    | ExprFieldStar !(Located Expr)
    | ExprCall !(Located FunctionCall)
    | ExprCase !CaseExpr
    | ExprExists !(Located Query)
    | ExprIsNull !Bool !(Located Expr)
    | ExprIsTrue !Bool !(Located Expr)
    | ExprIsFalse !Bool !(Located Expr)
    | ExprIsUnknown !Bool !(Located Expr)
    | ExprIsDistinct !Bool !(Located Expr) !(Located Expr)
    | ExprBetween !Bool !(Located Expr) !(Located Expr) !(Located Expr)
    | ExprInList !Bool !(Located Expr) ![Located Expr]
    | ExprInSubquery !Bool !InSubqueryOrigin !(Located Expr) !(Located Query)
    | ExprLike !Bool !LikeOp !(Located Expr) !(Located Expr) !(Maybe (Located Expr))
    | ExprQuantified
        !Quantifier
        !BinaryOp
        !(Located Expr)
        !(Located Expr)
    | ExprArray ![Located Expr]
    | ExprArrayQuery !(Located Query)
    | ExprKeyValues !KeyValueKind ![(Located Expr, Located Expr)]
    | ExprBareKeyword !(Located ByteString)
    | ExprTuple ![Located Expr]
    | ExprSubquery !(Located Query)
    | ExprParen !(Located Expr)
    | ExprCollate !(Located Expr) !(Located Name)
    | ExprIsNormalized !Bool !(Maybe NormalizationForm) !(Located Expr)
    | ExprSpecialFunc !SpecialFuncCall
    | ExprWildcardModifier
        !(Located Expr)
        ![Located Name]
        ![(Located Expr, Located NamePart)]
        ![(Located Name, Located NamePart)]
    | ExprWildcardApply !(Located Expr) !(Located Expr) !(Maybe (Located Literal))
    | ExprListComprehension !(Located Expr) !(Located NamePart) !(Located Expr) !(Maybe (Located Expr))
    | ExprInterval !(Located Expr) !IntervalModifier
    deriving (Eq, Show)

{- | A written unit, or PostgreSQL's precision before the interval string.
Existing range productions retain only their first unit.
-}
data IntervalModifier
    = IntervalUnqualified
    | IntervalUnit !(Located ByteString)
    | IntervalPrefixPrecision !(Located Int)
    deriving (Eq, Show)

-- | Prefix or postfix operator applied to one operand.
data UnaryOp
    = UnaryNot
    | UnaryNegate
    | UnaryPositive
    | UnaryBitNot
    | UnaryFactorial
    deriving (Eq, Ord, Show)

data InPlacement = InLocal | InGlobal
    deriving (Eq, Ord, Show)

-- | Binary operator; 'OpCustom' retains the original bytes of other operators.
data BinaryOp
    = OpOr
    | OpAnd
    | OpNamedIn !Bool !InPlacement
    | OpXor
    | OpEq
    | OpNotEq
    | OpLt
    | OpLtEq
    | OpGt
    | OpGtEq
    | OpAdd
    | OpSub
    | OpMul
    | OpDiv
    | OpIntDiv
    | OpSoundsLike
    | OpMemberOf
    | OpInExpression !Bool
    | OpMod
    | OpPow
    | OpConcat
    | OpBitAnd
    | OpBitOr
    | OpBitXor
    | OpShiftLeft
    | OpShiftRight
    | OpJsonGet
    | OpJsonGetText
    | OpJsonPathGet
    | OpJsonPathGetText
    | OpJsonbExists
    | OpContains
    | OpContainedBy
    | OpOverlap
    | OpRegexMatch
    | OpRegexIMatch
    | OpRegexNotMatch
    | OpRegexNotIMatch
    | OpCustom !ByteString
    deriving (Eq, Ord, Show)

-- | Base, bounds, and step in evaluation order.
subscriptExprs ::
    Located Expr ->
    Maybe (Located Expr) ->
    Maybe (Located Expr) ->
    Maybe (Located Expr) ->
    [Located Expr]
subscriptExprs base lo hi step = base : catMaybes [lo, hi, step]

-- | Pattern-matching operator used by a LIKE-style expression.
data LikeOp
    = LikeLike
    | LikeILike
    | LikeGlob
    | LikeRegexp
    | LikeMatch
    | LikeSimilar
    deriving (Eq, Ord, Show)

-- | ANY/ALL/SOME quantifier for a comparison against a query or array.
data Quantifier
    = QuantAny
    | QuantAll
    | QuantSome
    deriving (Eq, Ord, Show)

-- | Cast syntax, retained so dialect-specific forms remain distinguishable.
data CastStyle
    = CastDoubleColon
    | CastDotColon
    | CastFunction
    | CastTryFunction
    | CastTreat
    deriving (Eq, Ord, Show)

-- | Unicode normalization form keyword accepted by PostgreSQL @NORMALIZE@ / @IS NORMALIZED@.
data NormalizationForm
    = NormNfc
    | NormNfd
    | NormNfkc
    | NormNfkd
    deriving (Eq, Ord, Show)

-- | Keyword-argument SQL built-in construct modeled by 'SpecialFuncCall'.
data SpecialFuncKind
    = SpecialExtract
    | SpecialSubstring
    | SpecialTrim
    | SpecialOverlay
    | SpecialNormalize
    | SpecialXmlElement
    | SpecialXmlForest
    | SpecialXmlParse
    | SpecialXmlPi
    | SpecialXmlRoot
    | SpecialXmlSerialize
    | SpecialJsonObject
    | SpecialJsonArray
    | SpecialJsonExists
    | SpecialJsonQuery
    | SpecialJsonValue
    | SpecialJsonObjectAgg
    | SpecialJsonArrayAgg
    | SpecialJsonScalar
    | SpecialJsonSerialize
    deriving (Eq, Ord, Show)

-- | Keyword-syntax SQL built-in call retaining all inner sub-expressions, types, and aggregate modifiers.
data SpecialFuncCall = SpecialFuncCall
    { specialFuncKind :: !SpecialFuncKind
    , specialFuncName :: !(Located Name)
    , specialFuncExprs :: ![Located Expr]
    , specialFuncTypes :: ![Located TypeName]
    , specialFuncOrderBy :: ![Located OrderItem]
    , specialFuncFilter :: !(Maybe (Located Expr))
    , specialFuncOver :: !(Maybe WindowRef)
    }
    deriving (Eq, Show)

-- | Function call with optional curried parameter list and aggregate/window decorations.
data FunctionCall = FunctionCall
    { functionName :: !(Located Name)
    , functionParamArgs :: ![Located FunctionArg]
    , functionDistinct :: !Bool
    , functionArgs :: ![Located FunctionArg]
    , functionOrderBy :: ![Located OrderItem]
    , functionSeparator :: !(Maybe (Located Expr))
    , functionLimit :: !(Maybe (Located FunctionLimit))
    , functionWithinGroup :: ![Located OrderItem]
    , functionFilter :: !(Maybe (Located Expr))
    , functionNullTreatment :: !(Maybe NullTreatment)
    , functionOver :: !(Maybe WindowRef)
    }
    deriving (Eq, Show)

-- | MariaDB @LIMIT [offset,] count | LIMIT count OFFSET offset@ inside @GROUP_CONCAT(...)@.
data FunctionLimit = FunctionLimit
    { funcLimitFirst :: !(Located Expr)
    , funcLimitSecond :: !(Maybe (Located Expr))
    , funcLimitOffsetStyle :: !Bool
    }
    deriving (Eq, Show)

-- | Function-call null treatment requested by RESPECT/IGNORE NULLS.
data NullTreatment
    = NullTreatmentRespect
    | NullTreatmentIgnore
    deriving (Eq, Ord, Show)

-- | Function argument, including star, named, VARIADIC, and per-arg null treatment forms.
data FunctionArg
    = FunctionArgExpr !(Located Expr)
    | FunctionArgStar
    | FunctionArgNamed !(Located NamePart) !(Located Expr)
    | FunctionArgVariadic !(Located Expr)
    | FunctionArgNulls !(Located Expr) !NullTreatment
    deriving (Eq, Show)

-- | Simple or searched CASE expression.
data CaseExpr = CaseExpr
    { caseOperand :: !(Maybe (Located Expr))
    , caseWhens :: ![(Located Expr, Located Expr)]
    , caseElse :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

-- | Window reference: a named window or an inline specification.
data WindowRef
    = WindowRefName !(Located NamePart)
    | WindowRefSpec !WindowSpec
    deriving (Eq, Show)

-- | Window partitioning, ordering, and frame.
data WindowSpec = WindowSpec
    { windowBaseName :: !(Maybe (Located NamePart))
    , windowPartitionBy :: ![Located Expr]
    , windowOrderBy :: ![Located OrderItem]
    , windowFrame :: !(Maybe WindowFrame)
    }
    deriving (Eq, Show)

-- | Window frame unit and its start and optional end boundaries.
data WindowFrame = WindowFrame
    { windowFrameUnit :: !WindowFrameUnit
    , windowFrameStart :: !WindowBound
    , windowFrameEnd :: !(Maybe WindowBound)
    , windowFrameExclusion :: !(Maybe (Located WindowFrameExclusion))
    }
    deriving (Eq, Show)

-- | ROWS, RANGE, or GROUPS frame interpretation.
data WindowFrameUnit
    = FrameRows
    | FrameRange
    | FrameGroups
    deriving (Eq, Ord, Show)

-- | Explicit exclusion rule. Omission is distinct from EXCLUDE NO OTHERS.
data WindowFrameExclusion
    = ExcludeCurrentRow
    | ExcludeGroup
    | ExcludeTies
    | ExcludeNoOthers
    deriving (Eq, Ord, Show)

-- | Window-frame boundary relative to the current row.
data WindowBound
    = BoundUnboundedPreceding
    | BoundPreceding !(Located Expr)
    | BoundCurrentRow
    | BoundFollowing !(Located Expr)
    | BoundUnboundedFollowing
    deriving (Eq, Show)

-- | One ORDER BY item.
data OrderItem = OrderItem
    { orderExpr :: !(Located Expr)
    , orderDirection :: !(Maybe SortDirection)
    , orderNulls :: !(Maybe NullsOrder)
    }
    deriving (Eq, Show)

-- | Explicit sort direction; absence is represented by 'Nothing' in 'OrderItem'.
data SortDirection
    = SortAscending
    | SortDescending
    deriving (Eq, Ord, Show)

-- | Explicit null placement; absence is represented by 'Nothing' in 'OrderItem'.
data NullsOrder
    = NullsFirst
    | NullsLast
    deriving (Eq, Ord, Show)

-- | Type name with arguments, suffix words, and array dimensions.
data TypeName = TypeName
    { typeNameParts :: ![Located NamePart]
    , typeNameArgs :: ![Located TypeArg]
    , typeNameSuffix :: ![Located NamePart]
    , typeNameArrayDims :: !Int
    }
    deriving (Eq, Show)

-- | Type argument parsed as a nested type, named struct field, or expression.
data TypeArg
    = TypeArgType !(Located TypeName)
    | TypeArgField !(Located NamePart) !(Located TypeName)
    | TypeArgExpr !(Located Expr)
    deriving (Eq, Show)

-- | Index key expression with optional prefix length and ordering modifiers.
data IndexKeyPart = IndexKeyPart
    { indexKeyExpr :: !(Located Expr)
    , indexKeyPrefixLength :: !(Maybe (Located Expr))
    , indexKeyDirection :: !(Maybe SortDirection)
    , indexKeyNulls :: !(Maybe NullsOrder)
    }
    deriving (Eq, Show)

-- | Shared state, scope, and relation types for query semantic analysis.
module Occam.Frontend.Semantics.Query.Types (
    AliasScope (..),
    AliasTarget (..),
    CteScope (..),
    RelationBinding (..),
    RelationUse (..),
    ScanOrderUse (..),
    StoredPeerUse (..),
    TableSource (..),
    VisitM,
    VisitorState (..),
    WholeRowUse (..),
) where

import Control.Monad.Trans.State.Strict (
    State,
 )

import Data.Sequence (Seq)
import Data.Set (Set)

import Data.Text (Text)

import Occam.Core.Schema qualified as Core

import Occam.Frontend.AST.Expr qualified as AST

import Occam.Frontend.Context (
    AnalysisContext (..),
 )

import Occam.Frontend.Semantics.Sequence (
    SequenceState,
 )
import Occam.Frontend.Span (
    ByteSpan (..),
    Located (..),
 )

-- | Lexical @WITH@ scope for relation CTEs and ClickHouse scalar aliases.
data CteScope = CteScope
    { cteScopeRecursive :: !Bool
    , cteScopeSpan :: !ByteSpan
    , cteScopeBindings :: ![(Text, ByteSpan, ByteSpan)]
    -- ^ @(canonical relation name, item span, body span)@
    , cteScopeScalars :: ![(Text, ByteSpan, Located AST.Expr)]
    -- ^ @(canonical scalar alias name, item span, expression)@
    }
    deriving (Eq, Show)

{- | A named relation, a RETURNING row image tied to its target span, a
grouped FROM item, or an independently visited source (e.g. a derived query).
-}
data AliasTarget
    = AliasRelation ![Text]
    | AliasReturning !ByteSpan
    | AliasGroup !ByteSpan
    | -- | An independent source and any explicit, rename-stable output names.
      AliasLocal ![Core.Ident]
    deriving (Eq, Show)

-- | One lexical query scope for table aliases and @LATERAL@ sibling limits.
data AliasScope = AliasScope
    { asParent :: !(Maybe Int)
    , asAliases :: ![(Text, AliasTarget)]
    , asParentAliasLimit :: !(Maybe Int)
    , asParentFactorLimit :: !(Maybe Int)
    , asFactors :: !Int
    }
    deriving (Eq, Show)

{- | PostgreSQL DML targets name physical relations even when an equally
named CTE is visible to ordinary query sources.
-}
data RelationBinding = LookupRelation | CteRelation !(Maybe ByteSpan) | PostgreSQLWriteTarget
    deriving (Eq, Show)

-- | A relation reference recorded during statement traversal.
data RelationUse = RelationUse
    { relName :: !(Maybe Core.NameRef)
    , relSpan :: !ByteSpan
    , relBinding :: !RelationBinding
    , relScope :: !Int
    , relAlias :: !(Maybe Text)
    , relFactor :: !Int
    , relOnly :: !Bool
    , relJoinKeys :: ![Core.Ident]
    }
    deriving (Eq, Show)

-- | A whole-row read from a source, projection, or possible composite value.
data WholeRowUse
    = WholeRowSource !ByteSpan
    | WholeRowProjection ![Text] !Int
    | WholeRowComposite ![Text] !Int
    deriving (Eq, Show)

-- | One physical table factor named by a DML statement.
data TableSource = TableSource
    { tsName :: !AST.Name
    , tsSpan :: !ByteSpan
    , tsAlias :: !(Maybe Text)
    , tsParts :: ![Text]
    , tsOnly :: !Bool
    }
    deriving (Eq, Show)

{- | Conditional source-order evidence needs storage facts for a value,
or name and storage facts for a row predicate.
-}
data StoredPeerUse = StoredPeerValue ![Core.Ident] | BoundPredicateOrder ![Core.PredicateOrderWitness]
    deriving (Eq, Show)

-- | Why a query can observe the order of an input.
data ScanOrderUse = ScanOrderValue | ScanOrderPredicate | ScanOrderEvaluation
    deriving (Eq, Show)

-- | Accumulated traversal state mirroring Rust @AnalysisVisitor@.
data VisitorState = VisitorState
    { vsContext :: !AnalysisContext
    , vsGateNestedDml :: !Bool
    , vsStatementDepth :: !Int
    , vsNestedDmlDepth :: !Int
    , vsCteScopes :: ![CteScope]
    , vsVisitedCteBodies :: ![ByteSpan]
    , vsPendingScalars :: ![Located AST.Expr]
    , vsVisitedScalarUses :: !(Set (Int, ByteSpan))
    , vsRelations :: ![RelationUse]
    , vsUnmodeledRelationSpans :: ![ByteSpan]
    , vsReadsCatalogExpression :: !Bool
    , vsReadsLiveStorageCatalog :: !Bool
    , vsUnmodeledTableSource :: !Bool
    , vsDuckDBTableSample :: !Bool
    , vsCteCopyTo :: !Bool
    , vsPositionalInputs :: ![ByteSpan]
    , vsScanOrderInputs :: ![(ByteSpan, ScanOrderUse)]
    , vsStoredPeerInputs :: ![(ByteSpan, StoredPeerUse)]
    , vsMySQLTableAccess :: ![ByteSpan]
    , vsMariaDBSystemTime :: ![ByteSpan]
    , vsDuckMacroCalls :: ![Core.DuckMacroCall]
    , vsHasFunction :: !Bool
    , vsSqliteLike :: !Bool
    , vsObjectAliasCast :: !Bool
    , vsMariaDBRowCount :: !Bool
    , vsMariaDBFoundRows :: !Bool
    , vsMySQLWarningCount :: !Bool
    , vsMariaDBRowsExamined :: !Bool
    , vsReadsLastInsertId :: !Bool
    , vsMaySetLastInsertId :: !Bool
    , vsIgnoredFunctionRoots :: ![ByteSpan]
    , vsIgnoredRelationSpans :: ![ByteSpan]
    , vsIgnoredUserVarSpans :: ![ByteSpan]
    , vsHasQuery :: !Bool
    , vsSelectIntoCount :: !Int
    , vsColumns :: ![([Text], Int)]
    , vsSqliteBooleanColumns :: ![([Text], Int)]
    , vsExactColumns :: ![([Text], Int, Bool)]
    , vsExactSuppress :: !Bool
    , vsExactAllowSelectAliases :: !Bool
    , vsExactShadowed :: !(Set Text)
    , vsSelectAliases :: !(Set (Int, Core.Ident))
    , vsArrayJoinAliases :: !(Set (Int, Core.Ident))
    , vsOpaqueScopes :: !(Set Int)
    , vsColumnAliasedSpans :: !(Set ByteSpan)
    , vsColumnAliasedNames :: !(Set (Int, Text))
    , vsExactUsingCols :: ![(ByteSpan, Core.NameRef, Core.Ident)]
    , vsNiladicColumns :: ![(Text, Int)]
    , vsJoinInputColumnAliases :: ![ByteSpan]
    , vsInsideAssignmentTarget :: !Bool
    , vsWholeRows :: ![WholeRowUse]
    , vsAliases :: !(Seq AliasScope)
    , vsAliasScopeStack :: ![Int]
    , vsSelectScopes :: ![Maybe Int]
    , vsPendingDerivedLimits :: !(Maybe (ByteSpan, Int, Int))
    , vsSequences :: !(Maybe SequenceState)
    , vsUserVars :: ![Core.Ident]
    , vsUnknownUserVarRead :: !Bool
    , vsImplicitRelationReads :: ![Core.ReadFact]
    , vsTypeNames :: ![Core.Name]
    , vsIndexHints :: ![Core.NameRef]
    , vsUnknownIndexCollation :: !Bool
    }

type VisitM = State VisitorState

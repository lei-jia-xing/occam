-- | Configuration, search policies, stage events, and result types for the reducer.
module Occam.Reducer.Config (
    ColumnMode (..),
    columnModeName,
    syntaxPolicyName,
    StatementLane (..),
    StatementSearchPolicy (..),
    statementRanked,
    statementSearchPolicyName,
    LiteralDeferralMode (..),
    ReductionConfig (..),
    ConfigError (..),
    configErrorMessage,
    defaultReductionConfigFor,
    validateReductionConfig,
    reductionSearchPolicy,
    distributedLiteralBatchPolicy,
    deferLiteralVariantsPolicy,
    deferRecursivePredicatesPolicy,
    astBatchPolicy,
    ReductionStage (..),
    reductionStageName,
    stageLogName,
    StageEvent (..),
    StageReporter,
    nullStageReporter,
    ReductionEvidence (..),
    evidenceBytes,
    evidenceAuditMinimal,
    ExactDomain (..),
    ReductionResult (..),
) where

import Control.Exception (Exception)
import Data.ByteString (ByteString)
import Data.String (IsString (..))
import Data.Text qualified as T
import Occam.Parser.Types (SQLDialect)

-- | Column co-reduction mode: disabled or atomic multi-site bundles.
data ColumnMode = ColumnOff | ColumnAtomic
    deriving (Eq, Show)

columnModeName :: ColumnMode -> T.Text
columnModeName ColumnOff = "off"
columnModeName ColumnAtomic = "atomic"

syntaxPolicyName :: ColumnMode -> T.Text
syntaxPolicyName ColumnOff = "phase-forward-sweep-list-chunks"
syntaxPolicyName ColumnAtomic = "phase-forward-sweep-list-chunks+column-atomic"

-- | Total policy description for the given reduction configuration.
reductionSearchPolicy :: ReductionConfig -> T.Text
reductionSearchPolicy config =
    syntax
        <> statement
        <> groupProposalsPolicy (reductionGroupProposals config)
        <> earlyRejectPolicy (reductionEarlyReject config)
    where
        syntax
            | not (reductionIntraStatement config) = syntaxPolicyName ColumnOff
            | otherwise =
                syntaxPolicyName (reductionColumnMode config)
                    <> distributedLiteralBatchPolicy (reductionDistributedLiteralBatches config)
                    <> deferLiteralVariantsPolicy (reductionDeferLiteralVariants config)
                    <> deferRecursivePredicatesPolicy (reductionDeferRecursivePredicates config)
                    <> astBatchPolicy (reductionAstBatching config)
        statement = case reductionStatementSearch config of
            StatementSubsetFirst -> ""
            StatementComplementFirst -> "+complement-first"
            StatementByteWeighted -> "+complement-first-byte-weighted"
            StatementRanked -> "+ranked-pref-4-resume-mono"
            StatementBisect -> "+bisect"

groupProposalsPolicy :: Bool -> T.Text
groupProposalsPolicy False = ""
groupProposalsPolicy True = "+group-proposals"

earlyRejectPolicy :: Bool -> T.Text
earlyRejectPolicy False = ""
earlyRejectPolicy True = "+early-reject"

distributedLiteralBatchPolicy :: Bool -> T.Text
distributedLiteralBatchPolicy False = ""
distributedLiteralBatchPolicy True = "+distributed-literal-batches"

deferLiteralVariantsPolicy :: LiteralDeferralMode -> T.Text
deferLiteralVariantsPolicy DeferLiteralsOff = ""
deferLiteralVariantsPolicy DeferLiteralsZeroOne = "+defer-literal-variants-01"

deferRecursivePredicatesPolicy :: Bool -> T.Text
deferRecursivePredicatesPolicy False = ""
deferRecursivePredicatesPolicy True = "+defer-recursive-predicates"

astBatchPolicy :: Bool -> T.Text
astBatchPolicy False = ""
astBatchPolicy True = "+ast-batches"

-- | Candidate family lane inside ranked statement scheduling.
data StatementLane
    = LaneComplement
    | LaneSingleton
    | LaneSubset
    deriving (Eq, Ord, Show, Enum, Bounded)

data StatementSearchPolicy
    = StatementSubsetFirst
    | StatementComplementFirst
    | StatementByteWeighted
    | StatementRanked
    | StatementBisect
    deriving (Eq, Show)

statementRanked :: StatementSearchPolicy
statementRanked = StatementRanked

statementSearchPolicyName :: StatementSearchPolicy -> T.Text
statementSearchPolicyName StatementSubsetFirst = "subset-first"
statementSearchPolicyName StatementComplementFirst = "complement-first"
statementSearchPolicyName StatementByteWeighted = "byte-weighted"
statementSearchPolicyName StatementRanked = "ranked"
statementSearchPolicyName StatementBisect = "bisect"

-- | Which literal replacement variants run in the regular sweep before stalling.
data LiteralDeferralMode
    = DeferLiteralsOff
    | DeferLiteralsZeroOne
    deriving (Eq, Show)

-- | Typed configuration error for reducer and CLI option validation.
data ConfigError
    = ConfigMissingDialect
    | ConfigMutuallyExclusive !T.Text
    | ConfigStrategyConflict !T.Text
    | ConfigRequiresIntra !T.Text
    | ConfigColumnModeRequiresIntra
    | ConfigNumericBounds !T.Text
    | ConfigParseError !T.Text
    | ConfigOther !T.Text
    deriving (Eq, Show)

instance IsString ConfigError where
    fromString = ConfigOther . T.pack

instance Exception ConfigError

-- | Human-readable message for a 'ConfigError'.
configErrorMessage :: ConfigError -> T.Text
configErrorMessage = \case
    ConfigMissingDialect -> "Missing required --dialect (see --list-dialects)"
    ConfigMutuallyExclusive msg -> msg
    ConfigStrategyConflict msg -> msg
    ConfigRequiresIntra msg -> msg
    ConfigColumnModeRequiresIntra -> "column reduction requires syntax+columns scope"
    ConfigNumericBounds msg -> msg
    ConfigParseError msg -> msg
    ConfigOther msg -> msg

-- | Reduction pipeline configuration options.
data ReductionConfig = ReductionConfig
    { reductionSlicing :: !Bool
    , reductionGroupProposals :: !Bool
    , reductionEarlyReject :: !Bool
    , reductionClosure :: !Bool
    , reductionStatementSearch :: !StatementSearchPolicy
    , reductionIntraStatement :: !Bool
    , reductionDistributedLiteralBatches :: !Bool
    , reductionDeferLiteralVariants :: !LiteralDeferralMode
    , reductionDeferRecursivePredicates :: !Bool
    , reductionAstBatching :: !Bool
    , reductionUnrestricted :: !Bool
    , reductionAudit :: !Bool
    , reductionDialect :: !SQLDialect
    , reductionColumnMode :: !ColumnMode
    }
    deriving (Eq, Show)

-- | Default reduction pipeline configuration for a specific SQL dialect.
defaultReductionConfigFor :: SQLDialect -> ReductionConfig
defaultReductionConfigFor dialect =
    ReductionConfig
        { reductionSlicing = True
        , reductionGroupProposals = True
        , reductionEarlyReject = True
        , reductionClosure = True
        , reductionStatementSearch = StatementBisect
        , reductionIntraStatement = False
        , reductionDistributedLiteralBatches = True
        , reductionDeferLiteralVariants = DeferLiteralsZeroOne
        , reductionDeferRecursivePredicates = True
        , reductionAstBatching = False
        , reductionUnrestricted = True
        , reductionAudit = True
        , reductionDialect = dialect
        , reductionColumnMode = ColumnOff
        }

-- | Centralized validation for cross-field 'ReductionConfig' invariants.
validateReductionConfig :: ReductionConfig -> Either ConfigError ()
validateReductionConfig config
    | reductionColumnMode config /= ColumnOff && not (reductionIntraStatement config) =
        Left ConfigColumnModeRequiresIntra
    | otherwise = Right ()

-- | Typed reduction stage, emitted at exact boundaries for progress and summaries.
data ReductionStage
    = StageSlicing
    | StageClosureSearch
    | StageGraphFreeSearch
    | StageUnrestrictedFallback
    | StageStatementAudit
    | StageIntraStatementRewrites
    | StageExactSearch
    | StageAnonymize
    deriving (Eq, Ord, Show, Enum, Bounded)

reductionStageName :: ReductionStage -> T.Text
reductionStageName StageSlicing = "slicing"
reductionStageName StageClosureSearch = "closure-search"
reductionStageName StageGraphFreeSearch = "graph-free-search"
reductionStageName StageUnrestrictedFallback = "unrestricted-fallback"
reductionStageName StageStatementAudit = "statement-audit"
reductionStageName StageIntraStatementRewrites = "intra-statement-rewrites"
reductionStageName StageExactSearch = "exact-search"
reductionStageName StageAnonymize = "anonymize"

-- | Legacy log-stage labels, kept stable for user-visible logs.
stageLogName :: ReductionStage -> T.Text
stageLogName StageSlicing = "backward-slicing"
stageLogName StageClosureSearch = "closure-search"
stageLogName StageGraphFreeSearch = "graph-free-statement-search"
stageLogName StageUnrestrictedFallback = "unrestricted-fallback"
stageLogName StageStatementAudit = "statement-audit"
stageLogName StageIntraStatementRewrites = "intra-statement-rewrites"
stageLogName StageExactSearch = "exact-search"
stageLogName StageAnonymize = "anonymize"

-- | Stage boundaries and progress evidence from reduction and anonymization.
data StageEvent
    = StageStarted !ReductionStage
    | StageFinished !ReductionStage !Double !Int !Int
    | StatementDeletionLowerBound !Int
    | AcceptedReplacement !ByteString
    deriving (Eq, Show)

type StageReporter = StageEvent -> IO ()

nullStageReporter :: StageReporter
nullStageReporter _ = pure ()

-- | Edit domain certified by an exact search.
data ExactDomain = OriginalStatementDomain | RewriteDomain
    deriving (Eq, Show)

-- | Audit evidence or an optimality proof in the selected exact edit domain.
data ReductionEvidence
    = ReductionEvidence !ByteString !Bool
    | ExactReductionEvidence !ByteString !Bool !ExactDomain
    | VerifiedReplacement !ByteString
    deriving (Eq, Show)

evidenceBytes :: ReductionEvidence -> ByteString
evidenceBytes (ReductionEvidence bytes _) = bytes
evidenceBytes (ExactReductionEvidence bytes _ _) = bytes
evidenceBytes (VerifiedReplacement bytes) = bytes

evidenceAuditMinimal :: ReductionEvidence -> Bool
evidenceAuditMinimal (ReductionEvidence _ confirmed) = confirmed
evidenceAuditMinimal (ExactReductionEvidence _ confirmed _) = confirmed
evidenceAuditMinimal (VerifiedReplacement _) = False

data ReductionResult = ReductionResult
    { reductionSQL :: !ByteString
    , reductionEvidence :: !(Maybe ReductionEvidence)
    }
    deriving (Eq, Show)

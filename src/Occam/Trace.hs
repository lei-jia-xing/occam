-- | Versioned JSONL events for debugging reduction decisions and replaying exact candidate bytes.
module Occam.Trace (
    TraceSink (..),
    nullTraceSink,
    TraceEvent (..),
    TraceRecord (..),
    TraceRun (..),
    TraceRunResult (..),
    TraceSnapshot (..),
    TracePatch (..),
    TraceEdit (..),
    TraceBytes (..),
    TraceCandidate (..),
    TracePosition (..),
    TraceExecution (..),
    TraceCache (..),
    TraceSettlement (..),
    TraceExactDomain (..),
    encodeTraceLine,
    decodeTraceLine,
    applyTracePatch,
    tracePatchEdits,
) where

import Control.Applicative ((<|>))
import Control.Monad (unless, (>=>))
import Data.Aeson (
    FromJSON (..),
    ToJSON (..),
    eitherDecodeStrict',
    encode,
    object,
    withObject,
    withText,
    (.:),
    (.=),
 )
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.IntSet qualified as IntSet
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import GHC.Generics (Generic)
import Occam.Core.Oracle (OracleOutcome)
import Occam.Core.Semantics (ScopedBarrier)
import Occam.Core.Types (EarlyRejectReason, ResultStatement, Span (..), StatementId (..))
import Occam.Metrics (FamilyTag)

-- | The disabled constructor allows callers to skip building events and taking timestamps.
data TraceSink = TraceDisabled | TraceSink (TraceRecord -> IO ())

nullTraceSink :: TraceSink
nullTraceSink = TraceDisabled

newtype TraceBytes = TraceBytes {unTraceBytes :: ByteString}
    deriving stock (Eq, Show)

instance ToJSON TraceBytes where
    toJSON (TraceBytes bytes) = case decodeUtf8' bytes of
        Right text -> toJSON text
        Left _ -> object ["bytes" .= BS.unpack bytes]

instance FromJSON TraceBytes where
    parseJSON value =
        withText "UTF-8 trace bytes" (pure . TraceBytes . encodeUtf8) value
            <|> withObject "raw trace bytes" (fmap (TraceBytes . BS.pack) . (.: "bytes")) value

data TraceRun = TraceRun
    { runDialect :: !Text
    , runStrategy :: !Text
    , runSearchPolicy :: !Text
    , runJobs :: !Int
    , runInitialBytes :: !Int
    , runInitialStatements :: !Int
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TraceRunResult = TraceRunResult
    { resultStatus :: !Text
    , resultMinimality :: !Text
    , resultValidationPassed :: !Bool
    , resultBytes :: !Int
    , resultStatements :: !Int
    , resultPhysicalCalls :: !Int
    , resultCacheHits :: !Int
    , resultCacheJoins :: !Int
    , resultSpeculativeCancels :: !Int
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | Snapshot IDs name exact SQL bytes. A later event with the same ID may refine analysis.
data TraceSnapshot = TraceSnapshot
    { snapshotId :: !Int
    , snapshotSQL :: !TraceBytes
    , snapshotStatements :: ![(StatementId, Span)]
    , snapshotEdges :: ![(StatementId, [StatementId])]
    , snapshotBarriers :: ![(StatementId, [ScopedBarrier])]
    , snapshotResult :: !(Maybe ResultStatement)
    , snapshotRuntimeRefined :: !Bool
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

-- | For statement deletions, specify removed IDs. Each extent ends at the next statement or EOF.
data TracePatch
    = PatchStatementDeletions ![StatementId]
    | PatchSpanEdits ![TraceEdit]
    | PatchFullSQL !TraceBytes
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TraceEdit = TraceEdit !Span !TraceBytes
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TracePosition = TracePosition
    { windowId :: !Int
    , windowOrdinal :: !Int
    , windowSlot :: !Int
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TraceCandidate = TraceCandidate
    { candidateId :: !Int
    , candidateSnapshotId :: !Int
    , candidateFamily :: !FamilyTag
    , candidateOrigin :: !Text
    , candidatePatch :: !TracePatch
    , candidateBytes :: !Int
    , candidatePosition :: !(Maybe TracePosition)
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TraceCache = TraceCacheMiss | TraceCacheHit | TraceCacheJoin | TraceCacheUnused
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TraceExecution = TraceExecution
    { executionOutcome :: !(Maybe OracleOutcome)
    , executionCache :: !TraceCache
    , executionPhysical :: !Bool
    , executionElapsedMicros :: !Int
    , executionOracleMicros :: !(Maybe Int)
    , executionResetMicros :: !(Maybe Int)
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TraceSettlement = Canceled | CompletedUnselected | NotStarted | ExecutionFailed
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TraceExactDomain = ExactStatementDeletions | ExactReachableRewrites
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TraceEvent
    = TraceRunStarted !TraceRun
    | TraceAnalysisSnapshot !TraceSnapshot
    | TraceIncumbentChanged !Int
    | TraceStageStarted !Text
    | TraceStageFinished !Text !Int !Int !Int
    | TraceExactBound !TraceExactDomain !Int !Int
    | TraceCandidateQueued !TraceCandidate
    | TraceCandidateEarlyRejected !TraceCandidate !EarlyRejectReason !Int
    | TraceCandidateRetired !Int !TraceExecution
    | TraceSpeculationSettled !Int !TraceSettlement !TraceExecution
    | TraceExactCertificate !Int !Text ![StatementId] ![StatementId]
    | TraceSliceRetention !Int !StatementId !Text ![StatementId]
    | TraceRunFinished !TraceRunResult
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

data TraceRecord = TraceRecord
    { traceMicros :: !Int
    , traceEvent :: !TraceEvent
    }
    deriving stock (Eq, Show, Generic)
    deriving anyclass (FromJSON, ToJSON)

encodeTraceLine :: TraceRecord -> BL.ByteString
encodeTraceLine record = encode (object ["version" .= (1 :: Int), "record" .= record]) <> "\n"

decodeTraceLine :: ByteString -> Either String TraceRecord
decodeTraceLine = eitherDecodeStrict' >=> parseEnvelope
    where
        parseEnvelope = parseEither $ withObject "trace line" \value -> do
            version <- value .: "version"
            unless (version == (1 :: Int)) (fail ("unsupported trace version " ++ show version))
            value .: "record"

-- | Recover the byte edits for either kind of delta. A full replacement covers the entire source.
tracePatchEdits :: TraceSnapshot -> TracePatch -> Either String [TraceEdit]
tracePatchEdits snapshot patch = case patch of
    PatchSpanEdits edits -> validate (sortOn editStart edits)
    PatchFullSQL bytes -> pure [TraceEdit (Span 0 len) bytes]
    PatchStatementDeletions removed -> do
        let known = IntSet.fromList (map (unStatementId . fst) statements)
            deleted = IntSet.fromList (map unStatementId removed)
        unless (IntSet.isSubsetOf deleted known) (Left "statement deletion refers to an unknown ID")
        validate
            [ TraceEdit (Span start next) (TraceBytes BS.empty)
            | ((sid, Span start _), next) <- zip statements nextStarts
            , IntSet.member (unStatementId sid) deleted
            ]
    where
        statements = snapshotStatements snapshot
        len = BS.length (unTraceBytes (snapshotSQL snapshot))
        nextStarts = map (spanStartByte . snd) (drop 1 statements) ++ [len]
        editStart (TraceEdit spanValue _) = spanStartByte spanValue
        validate edits = check 0 edits >> pure edits
        check _ [] = pure ()
        check cursor (TraceEdit (Span start end) _ : rest)
            | start < cursor || end < start || end > len = Left "invalid or overlapping trace edit span"
            | otherwise = check end rest

applyTracePatch :: TraceSnapshot -> TracePatch -> Either String ByteString
applyTracePatch snapshot patch = do
    edits <- tracePatchEdits snapshot patch
    pure (BS.concat (pieces 0 edits))
    where
        source = unTraceBytes (snapshotSQL snapshot)
        pieces cursor [] = [BS.drop cursor source]
        pieces cursor (TraceEdit (Span start end) (TraceBytes bytes) : rest) =
            BS.take (start - cursor) (BS.drop cursor source) : bytes : pieces end rest

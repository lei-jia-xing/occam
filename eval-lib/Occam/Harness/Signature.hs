-- | Strongly-typed crash evidence, stack-frame normalization, and RQ3 signature classification.
module Occam.Harness.Signature (
    AssertionDetails (..),
    BaselineRef (..),
    Corroboration (..),
    CrashCategory (..),
    CrashSignature (..),
    DbmsKind (..),
    EvidenceResult (..),
    FaultEvent (..),
    FaultPayload (..),
    InternalFaultKind (..),
    SanitizerTool (..),
    SlippageMatchType (..),
    SlippageVerdict (..),
    buildCrashSignature,
    categoryName,
    crashSignals,
    dbmsKindName,
    decodeTerminationSignal,
    emptyCorroboration,
    evaluateSlippage,
    externalOrOomSignals,
    extractStackFrames,
    isServerDbmsKind,
    loadBaselineRef,
    normalizeSourcePath,
    normalizeVolatileTokens,
    parseDbmsKind,
    parseStackFrame,
) where

import Control.Applicative ((<|>))
import Control.Exception.Safe (IOException, try)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.Aeson (
    FromJSON (..),
    Object,
    ToJSON (..),
    Value (..),
    decodeStrict',
    object,
    withObject,
    (.:),
    (.:?),
    (.=),
 )
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.Char (isDigit, isSpace)
import Data.Foldable qualified as Foldable
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Occam.Harness.Signature.StackFrame
import System.Directory (doesFileExist)
import Text.Read (readMaybe)

-- | Supported target DBMS engines.
data DbmsKind
    = DbmsPostgres
    | DbmsMySql
    | DbmsMariaDb
    | DbmsClickHouse
    | DbmsSqlite
    | DbmsDuckDb
    deriving (Eq, Ord, Show, Enum, Bounded)

dbmsKindName :: DbmsKind -> Text
dbmsKindName = \case
    DbmsPostgres -> "postgres"
    DbmsMySql -> "mysql"
    DbmsMariaDb -> "mariadb"
    DbmsClickHouse -> "clickhouse"
    DbmsSqlite -> "sqlite"
    DbmsDuckDb -> "duckdb"

parseDbmsKind :: Text -> Maybe DbmsKind
parseDbmsKind raw = case T.toLower (T.strip raw) of
    "postgres" -> Just DbmsPostgres
    "postgresql" -> Just DbmsPostgres
    "pgsql" -> Just DbmsPostgres
    "mysql" -> Just DbmsMySql
    "mariadb" -> Just DbmsMariaDb
    "clickhouse" -> Just DbmsClickHouse
    "sqlite" -> Just DbmsSqlite
    "sqlite3" -> Just DbmsSqlite
    "duckdb" -> Just DbmsDuckDb
    _ -> Nothing

isServerDbmsKind :: DbmsKind -> Bool
isServerDbmsKind DbmsSqlite = False
isServerDbmsKind DbmsDuckDb = False
isServerDbmsKind _ = True

instance ToJSON DbmsKind where
    toJSON = String . dbmsKindName

instance FromJSON DbmsKind where
    parseJSON val = do
        txt <- parseJSON val
        maybe (fail ("Unknown DBMS: " <> T.unpack txt)) pure (parseDbmsKind txt)

-- | Parsed source/line/function/expression extracted from a DBMS assertion failure.
data AssertionDetails = AssertionDetails
    { assertFile :: !(Maybe Text)
    , assertLine :: !(Maybe Int)
    , assertFunction :: !(Maybe Text)
    , assertExpression :: !(Maybe Text)
    }
    deriving (Eq, Show)

data InternalFaultKind
    = KindDuckDbInternal
    | KindClickHouseLogical
    | KindDuckDbInvalidated
    deriving (Eq, Ord, Show)

data SanitizerTool = ToolAsan | ToolUbsan
    deriving (Eq, Ord, Show)

-- | Strongly-typed payload carried by a single fault event (no re-parsing via regexes).
data FaultPayload
    = PayloadAssertion !AssertionDetails
    | PayloadSignal !Int !(Maybe Text) !(Maybe Int)
    | PayloadBackendPanic !Text
    | PayloadInternal !InternalFaultKind !Text
    | PayloadSanitizer !(Maybe SanitizerTool)
    | PayloadSupervisorExit !Int !(Maybe Int)
    | PayloadChildException !Int !Text
    | PayloadChildExit !Int !Int
    | PayloadCrashRecovery
    deriving (Eq, Show)

-- | One fault indicator observed in DBMS logs or isolated process stderr.
data FaultEvent = FaultEvent
    { feDbms :: !DbmsKind
    , feKind :: !Text
    , feDetail :: !Text
    , fePayload :: !FaultPayload
    , fePid :: !(Maybe Int)
    , feChildPid :: !(Maybe Int)
    , feComponent :: !(Maybe Text)
    , feEventCode :: !(Maybe Text)
    , feSubsystem :: !(Maybe Text)
    }
    deriving (Eq, Show)

instance ToJSON FaultEvent where
    toJSON fe =
        object $
            [ "kind" .= feKind fe
            , "detail" .= feDetail fe
            ]
                <> maybeField "pid" (fePid fe)
                <> maybeField "child_pid" (feChildPid fe)
                <> maybeField "component" (feComponent fe)
                <> maybeField "event_code" (feEventCode fe)
                <> maybeField "subsystem" (feSubsystem fe)
                <> payloadFields (fePayload fe)
        where
            maybeField k = maybe [] (\v -> [k .= v])
            payloadFields = \case
                PayloadAssertion ad ->
                    maybeField "file" (assertFile ad)
                        <> maybeField "line" (assertLine ad)
                        <> maybeField "function" (assertFunction ad)
                        <> maybeField "assertion" (assertExpression ad)
                PayloadSignal sig mName mExit ->
                    ["signal" .= sig]
                        <> maybeField "signal_name" mName
                        <> maybeField "exit_status" mExit
                PayloadBackendPanic _ -> []
                PayloadInternal _ msg -> ["message" .= msg | not (T.null msg)]
                PayloadSanitizer _ -> []
                PayloadSupervisorExit st mSig ->
                    ["exit_status" .= st] <> maybeField "signal" mSig
                PayloadChildException _ exc -> ["exception" .= exc]
                PayloadChildExit _ code -> ["exit_code" .= code]
                PayloadCrashRecovery -> []

-- | Client/process corroboration flags (never standalone server crash proof).
data Corroboration = Corroboration
    { corConnectionLost :: !Bool
    , corSqlstate57p02 :: !Bool
    , corBackendPids :: ![Int]
    , corPostmasterChildPids :: ![Int]
    , corSupervisorExitCodes :: ![Int]
    , corRetcode :: !(Maybe Int)
    , corSignal :: !(Maybe Int)
    , corSqliteAbort :: !Bool
    , corDatabaseInvalidated :: !Bool
    , corOom :: !Bool
    , corOomCause :: !(Maybe Text)
    , corExternalKill :: !Bool
    }
    deriving (Eq, Show)

emptyCorroboration :: Corroboration
emptyCorroboration =
    Corroboration
        { corConnectionLost = False
        , corSqlstate57p02 = False
        , corBackendPids = []
        , corPostmasterChildPids = []
        , corSupervisorExitCodes = []
        , corRetcode = Nothing
        , corSignal = Nothing
        , corSqliteAbort = False
        , corDatabaseInvalidated = False
        , corOom = False
        , corOomCause = Nothing
        , corExternalKill = False
        }

instance ToJSON Corroboration where
    toJSON c =
        object
            [ "connection_lost" .= corConnectionLost c
            , "sqlstate_57p02" .= corSqlstate57p02 c
            , "backend_pids" .= corBackendPids c
            , "postmaster_child_pids" .= corPostmasterChildPids c
            , "supervisor_exit_codes" .= corSupervisorExitCodes c
            , "retcode" .= corRetcode c
            , "signal" .= corSignal c
            , "sqlite_abort" .= corSqliteAbort c
            , "database_invalidated" .= corDatabaseInvalidated c
            , "oom" .= corOom c
            , "oom_cause" .= corOomCause c
            , "external_kill" .= corExternalKill c
            ]

-- | Complete structured output from parsing one probe's server logs and/or stderr.
data EvidenceResult = EvidenceResult
    { erFaults :: ![FaultEvent]
    , erCandidateLines :: ![Text]
    , erCorroboration :: !Corroboration
    }
    deriving (Eq, Show)

-- | Normalized crash category for RQ3 slippage and deduplication.
data CrashCategory
    = CatAsan
    | CatUbsan
    | CatAssertion
    | CatInternalError
    | CatLogicalError
    | CatPanic
    | CatSignal
    | CatCrashRecovery
    | CatAbnormalExit
    deriving (Eq, Ord, Show)

categoryName :: CrashCategory -> Text
categoryName = \case
    CatAsan -> "asan"
    CatUbsan -> "ubsan"
    CatAssertion -> "assertion"
    CatInternalError -> "internal_error"
    CatLogicalError -> "logical_error"
    CatPanic -> "panic"
    CatSignal -> "signal"
    CatCrashRecovery -> "crash_recovery"
    CatAbnormalExit -> "abnormal_exit"

parseCategoryName :: Text -> Maybe CrashCategory
parseCategoryName = \case
    "asan" -> Just CatAsan
    "ubsan" -> Just CatUbsan
    "assertion" -> Just CatAssertion
    "internal_error" -> Just CatInternalError
    "logical_error" -> Just CatLogicalError
    "panic" -> Just CatPanic
    "signal" -> Just CatSignal
    "crash_recovery" -> Just CatCrashRecovery
    "abnormal_exit" -> Just CatAbnormalExit
    _ -> Nothing

instance ToJSON CrashCategory where
    toJSON = String . categoryName

instance FromJSON CrashCategory where
    parseJSON val = do
        txt <- parseJSON val
        maybe (fail ("Unknown crash category: " <> T.unpack txt)) pure (parseCategoryName txt)

-- | Structured RQ3 crash signature shared across Oracle, Replay, Collect, Batch, and BatchReport.
data CrashSignature = CrashSignature
    { csId :: !Text
    , csHash :: !Text
    , csCategory :: !CrashCategory
    , csSignal :: !(Maybe Text)
    , csSignalNum :: !(Maybe Int)
    , csAssertion :: !(Maybe Text)
    , csAsanError :: !(Maybe Text)
    , csFile :: !(Maybe Text)
    , csLine :: !(Maybe Int)
    , csFunction :: !(Maybe Text)
    , csExitCode :: !(Maybe Int)
    , csFrames :: ![Text]
    , csTopFrames :: !Int
    }
    deriving (Eq, Show)

instance ToJSON CrashSignature where
    toJSON cs =
        object
            [ "id" .= csId cs
            , "hash" .= csHash cs
            , "category" .= csCategory cs
            , "signal" .= csSignal cs
            , "signal_num" .= csSignalNum cs
            , "assertion" .= csAssertion cs
            , "asan_error" .= csAsanError cs
            , "file" .= csFile cs
            , "line" .= csLine cs
            , "function" .= csFunction cs
            , "exit_code" .= csExitCode cs
            , "frames" .= csFrames cs
            , "top_frames" .= csTopFrames cs
            ]

instance FromJSON CrashSignature where
    parseJSON = withObject "CrashSignature" \obj ->
        CrashSignature
            <$> obj .: "id"
            <*> obj .: "hash"
            <*> obj .: "category"
            <*> obj .:? "signal"
            <*> obj .:? "signal_num"
            <*> obj .:? "assertion"
            <*> obj .:? "asan_error"
            <*> obj .:? "file"
            <*> obj .:? "line"
            <*> obj .:? "function"
            <*> obj .:? "exit_code"
            <*> (fromMaybe [] <$> obj .:? "frames")
            <*> (fromMaybe 5 <$> obj .:? "top_frames")

data BaselineRef = BaselineRef
    { brRaw :: !Text
    , brId :: !(Maybe Text)
    , brHash :: !(Maybe Text)
    , brCategory :: !(Maybe Text)
    }
    deriving (Eq, Show)

data SlippageMatchType
    = MatchExactId
    | MatchExactHash
    | MatchMismatch
    deriving (Eq, Show)

matchTypeName :: SlippageMatchType -> Text
matchTypeName = \case
    MatchExactId -> "exact_id"
    MatchExactHash -> "exact_hash"
    MatchMismatch -> "mismatch"

data SlippageVerdict = SlippageVerdict
    { svBaseline :: !Text
    , svObservedId :: !Text
    , svObservedHash :: !Text
    , svSlipped :: !Bool
    , svMatchType :: !SlippageMatchType
    , svCategoryChanged :: !(Maybe Bool)
    }
    deriving (Eq, Show)

instance ToJSON SlippageVerdict where
    toJSON sv =
        object
            [ "baseline" .= svBaseline sv
            , "observed_id" .= svObservedId sv
            , "observed_hash" .= svObservedHash sv
            , "slipped" .= svSlipped sv
            , "match_type" .= matchTypeName (svMatchType sv)
            , "category_changed" .= svCategoryChanged sv
            ]

-- | Normalized evidence shared by the ordered crash-signature classifiers.
data SignatureEvidence = SignatureEvidence
    { seFrames :: ![Text]
    , seSignalNum :: !(Maybe Int)
    , seSignalName :: !(Maybe Text)
    , seFaultExit :: !(Maybe Int)
    , seRetcode :: !Int
    , seAsanError :: !(Maybe Text)
    , seUbsanError :: !(Maybe Text)
    , seAsanLocation :: !(Maybe Text)
    , seUbsanLocation :: !(Maybe (Maybe Text, Maybe Int))
    , seHasAssertion :: !Bool
    , seAssertion :: !AssertionDetails
    , seInternalFault :: !(Maybe (InternalFaultKind, Text))
    , sePanicFault :: !(Maybe Text)
    , seChildException :: !(Maybe Text)
    , seDatabaseInvalidated :: !Bool
    , sePostmasterCrashRecovery :: !Bool
    }

-- | Category-specific fields selected by the crash-signature classifiers.
data SignatureClassification = SignatureClassification
    { scCategory :: !CrashCategory
    , scSignalNum :: !(Maybe Int)
    , scSignalName :: !(Maybe Text)
    , scFile :: !(Maybe Text)
    , scLine :: !(Maybe Int)
    , scFunction :: !(Maybe Text)
    , scAssertion :: !(Maybe Text)
    , scId :: !Text
    }

emptyAssertionDetails :: AssertionDetails
emptyAssertionDetails = AssertionDetails Nothing Nothing Nothing Nothing

foldFaultSignals :: [FaultEvent] -> (Maybe (Int, Text), Maybe Int)
foldFaultSignals = Foldable.foldl' step (Nothing, Nothing)
    where
        step (mSig, mExit) fault = case fePayload fault of
            PayloadSignal signal _ mExitCode ->
                (mSig <|> Just (signal, signalLabel signal), mExit <|> mExitCode)
            PayloadSupervisorExit status mSignal ->
                (mSig <|> fmap (\signal -> (signal, signalLabel signal)) mSignal, mExit <|> Just status)
            PayloadChildExit _ code -> (mSig, mExit <|> Just code)
            _ -> (mSig, mExit)

terminationSignal :: Int -> [FaultEvent] -> (Maybe Int, Maybe Text)
terminationSignal retcode faults =
    case fst (foldFaultSignals faults) of
        Just (signal, name) -> (Just signal, Just name)
        Nothing -> case decodeTerminationSignal retcode of
            Just (signal, name) | Set.member signal crashSignals -> (Just signal, Just name)
            _ -> (Nothing, Nothing)

firstAssertion :: [FaultEvent] -> AssertionDetails
firstAssertion = Foldable.foldl' merge emptyAssertionDetails
    where
        merge acc fault = case fePayload fault of
            PayloadAssertion details ->
                acc
                    { assertFile = assertFile acc <|> assertFile details
                    , assertLine = assertLine acc <|> assertLine details
                    , assertFunction = assertFunction acc <|> assertFunction details
                    , assertExpression =
                        assertExpression acc <|> fmap (T.unwords . T.words) (assertExpression details)
                    }
            _ -> acc

firstInternalFault :: [FaultEvent] -> Maybe (InternalFaultKind, Text)
firstInternalFault = Foldable.foldl' merge Nothing
    where
        merge acc fault =
            acc
                <|> case fePayload fault of
                    PayloadInternal kind message | kind /= KindDuckDbInvalidated -> Just (kind, message)
                    _ -> Nothing

firstPanicFault :: [FaultEvent] -> Maybe Text
firstPanicFault = Foldable.foldl' merge Nothing
    where
        merge acc fault =
            acc
                <|> case fePayload fault of
                    PayloadBackendPanic message -> Just message
                    _ -> Nothing

firstChildException :: [FaultEvent] -> Maybe Text
firstChildException = Foldable.foldl' merge Nothing
    where
        merge acc fault =
            acc
                <|> case fePayload fault of
                    PayloadChildException _ exception -> Just exception
                    _ -> Nothing

classifyAsan :: SignatureEvidence -> Maybe SignatureClassification
classifyAsan evidence
    | Just errorKind <- seAsanError evidence
    , not (seHasAssertion evidence && (errorKind == "ABRT" || errorKind == "DEADLYSIGNAL")) =
        let location = listToMaybe (seFrames evidence) <|> seAsanLocation evidence
            identifier = T.intercalate ":" (["asan", errorKind] <> maybe [] pure location)
         in Just
                SignatureClassification
                    { scCategory = CatAsan
                    , scSignalNum = seSignalNum evidence
                    , scSignalName = seSignalName evidence
                    , scFile = Nothing
                    , scLine = Nothing
                    , scFunction = Nothing
                    , scAssertion = Nothing
                    , scId = identifier
                    }
    | otherwise = Nothing

classifyUbsan :: SignatureEvidence -> Maybe SignatureClassification
classifyUbsan evidence
    | Just errorKind <- seUbsanError evidence
    , not (seHasAssertion evidence) =
        let (file, line) = fromMaybe (Nothing, Nothing) (seUbsanLocation evidence)
            fallbackLocation = case (file, line) of
                (Just sourceFile, Just sourceLine) ->
                    Just (sourceFile <> ":" <> T.pack (show sourceLine))
                _ -> seAsanLocation evidence
            location = listToMaybe (seFrames evidence) <|> fallbackLocation
            identifier = T.intercalate ":" (["ubsan", errorKind] <> maybe [] pure location)
         in Just
                SignatureClassification
                    { scCategory = CatUbsan
                    , scSignalNum = seSignalNum evidence
                    , scSignalName = seSignalName evidence
                    , scFile = file
                    , scLine = line
                    , scFunction = Nothing
                    , scAssertion = Nothing
                    , scId = identifier
                    }
    | otherwise = Nothing

classifyAssertion :: DbmsKind -> SignatureEvidence -> Maybe SignatureClassification
classifyAssertion dbms evidence
    | seHasAssertion evidence =
        let AssertionDetails
                { assertFile = file
                , assertLine = line
                , assertFunction = function
                , assertExpression = expression
                } =
                    seAssertion evidence
            (signalNum, signalName) = case seSignalNum evidence of
                Nothing | dbms /= DbmsClickHouse -> (Just 6, Just "SIGABRT")
                _ -> (seSignalNum evidence, seSignalName evidence)
            identifier =
                T.intercalate
                    ":"
                    ( ["assertion"]
                        <> maybe [] pure file
                        <> maybe [] (pure . T.pack . show) line
                        <> maybe [] pure function
                        <> maybe [] pure expression
                    )
         in Just
                SignatureClassification
                    { scCategory = CatAssertion
                    , scSignalNum = signalNum
                    , scSignalName = signalName
                    , scFile = file
                    , scLine = line
                    , scFunction = function
                    , scAssertion = expression
                    , scId = identifier
                    }
    | otherwise = Nothing

classifyInternal :: SignatureEvidence -> Maybe SignatureClassification
classifyInternal evidence
    | Just (kind, message) <- seInternalFault evidence =
        let category = if kind == KindDuckDbInternal then CatInternalError else CatLogicalError
            expression = normalizeVolatileTokens message
            identifier =
                if T.null expression
                    then categoryName category
                    else categoryName category <> ":" <> expression
         in Just
                SignatureClassification
                    { scCategory = category
                    , scSignalNum = seSignalNum evidence
                    , scSignalName = seSignalName evidence
                    , scFile = Nothing
                    , scLine = Nothing
                    , scFunction = Nothing
                    , scAssertion = Just expression
                    , scId = identifier
                    }
    | otherwise = Nothing

classifyPanic :: SignatureEvidence -> Maybe SignatureClassification
classifyPanic evidence
    | Just message <- sePanicFault evidence =
        let body = T.strip (fromMaybe message (T.stripPrefix "PANIC:" message))
            expression = normalizeVolatileTokens body
         in Just
                SignatureClassification
                    { scCategory = CatPanic
                    , scSignalNum = seSignalNum evidence
                    , scSignalName = seSignalName evidence
                    , scFile = Nothing
                    , scLine = Nothing
                    , scFunction = Nothing
                    , scAssertion = Just expression
                    , scId = "panic:" <> expression
                    }
    | otherwise = Nothing

classifySignal :: SignatureEvidence -> Maybe SignatureClassification
classifySignal evidence
    | Just signalNum <- seSignalNum evidence
    , Just signalName <- seSignalName evidence =
        let identifier =
                if null (seFrames evidence)
                    then "signal:" <> signalName
                    else "signal:" <> signalName <> ":" <> T.intercalate "|" (seFrames evidence)
         in Just
                SignatureClassification
                    { scCategory = CatSignal
                    , scSignalNum = Just signalNum
                    , scSignalName = Just signalName
                    , scFile = Nothing
                    , scLine = Nothing
                    , scFunction = Nothing
                    , scAssertion = Nothing
                    , scId = identifier
                    }
    | otherwise = Nothing

classifyChildException :: SignatureEvidence -> Maybe SignatureClassification
classifyChildException evidence
    | Just exception <- seChildException evidence =
        let signalName = "EXC_" <> T.toUpper exception
         in Just
                SignatureClassification
                    { scCategory = CatSignal
                    , scSignalNum = Nothing
                    , scSignalName = Just signalName
                    , scFile = Nothing
                    , scLine = Nothing
                    , scFunction = Nothing
                    , scAssertion = Nothing
                    , scId = "signal:" <> signalName
                    }
    | otherwise = Nothing

classifyDatabaseInvalidated :: SignatureEvidence -> Maybe SignatureClassification
classifyDatabaseInvalidated evidence
    | seDatabaseInvalidated evidence =
        Just
            SignatureClassification
                { scCategory = CatInternalError
                , scSignalNum = Nothing
                , scSignalName = Nothing
                , scFile = Nothing
                , scLine = Nothing
                , scFunction = Nothing
                , scAssertion = Just "database invalidated"
                , scId = "internal_error:database invalidated"
                }
    | otherwise = Nothing

classifyCrashRecovery :: SignatureEvidence -> Maybe SignatureClassification
classifyCrashRecovery evidence
    | sePostmasterCrashRecovery evidence =
        Just
            SignatureClassification
                { scCategory = CatCrashRecovery
                , scSignalNum = Nothing
                , scSignalName = Nothing
                , scFile = Nothing
                , scLine = Nothing
                , scFunction = Nothing
                , scAssertion = Nothing
                , scId = "crash_recovery:postmaster"
                }
    | otherwise = Nothing

classifyAbnormalExit :: SignatureEvidence -> SignatureClassification
classifyAbnormalExit evidence =
    SignatureClassification
        { scCategory = CatAbnormalExit
        , scSignalNum = Nothing
        , scSignalName = Nothing
        , scFile = Nothing
        , scLine = Nothing
        , scFunction = Nothing
        , scAssertion = Nothing
        , scId = "abnormal_exit:" <> T.pack (show (fromMaybe (seRetcode evidence) (seFaultExit evidence)))
        }

classifyCrash :: DbmsKind -> SignatureEvidence -> SignatureClassification
classifyCrash dbms evidence =
    fromMaybe
        (classifyAbnormalExit evidence)
        ( Foldable.asum
            [ classifyAsan evidence
            , classifyUbsan evidence
            , classifyAssertion dbms evidence
            , classifyInternal evidence
            , classifyPanic evidence
            , classifySignal evidence
            , classifyChildException evidence
            , classifyDatabaseInvalidated evidence
            , classifyCrashRecovery evidence
            ]
        )

-- | Construct a canonical SHA-256 RQ3 crash signature from typed fault events and frames.
buildCrashSignature :: DbmsKind -> [FaultEvent] -> [Text] -> Int -> Int -> Maybe CrashSignature
buildCrashSignature _ [] _ _ _ = Nothing
buildCrashSignature dbms faults candLines retcode topFrames =
    let linesAll = map feDetail faults <> candLines
        frames = extractStackFrames topFrames linesAll
        (_, mFaultExit) = foldFaultSignals faults
        (signalNum, signalName) = terminationSignal retcode faults
        (asanError, ubsanError, asanLocation, ubsanLocation, ubsanFunction) =
            scanSanitizerLines linesAll
        evidence =
            SignatureEvidence
                { seFrames = frames
                , seSignalNum = signalNum
                , seSignalName = signalName
                , seFaultExit = mFaultExit
                , seRetcode = retcode
                , seAsanError = asanError
                , seUbsanError = ubsanError
                , seAsanLocation = asanLocation
                , seUbsanLocation = ubsanLocation
                , seHasAssertion = any isAssertionFault faults
                , seAssertion = firstAssertion faults
                , seInternalFault = firstInternalFault faults
                , sePanicFault = firstPanicFault faults
                , seChildException = firstChildException faults
                , seDatabaseInvalidated = any (\fault -> feKind fault == "duckdb_database_invalidated") faults
                , sePostmasterCrashRecovery = any (\fault -> feKind fault == "pg_postmaster_crash_recovery") faults
                }
        classification = classifyCrash dbms evidence
        identifier = scId classification
        signatureHash = T.take 16 (decodeUtf8 (Base16.encode (SHA256.hash (encodeUtf8 identifier))))
     in Just
            CrashSignature
                { csId = identifier
                , csHash = signatureHash
                , csCategory = scCategory classification
                , csSignal = scSignalName classification
                , csSignalNum = scSignalNum classification
                , csAssertion = scAssertion classification
                , csAsanError = asanError <|> ubsanError
                , csFile = scFile classification
                , csLine = scLine classification
                , csFunction = scFunction classification <|> ubsanFunction
                , csExitCode = mFaultExit
                , csFrames = frames
                , csTopFrames = topFrames
                }
    where
        isAssertionFault fault = case fePayload fault of
            PayloadAssertion _ -> True
            _ -> False

scanSanitizerLines ::
    [Text] -> (Maybe Text, Maybe Text, Maybe Text, Maybe (Maybe Text, Maybe Int), Maybe Text)
scanSanitizerLines = Foldable.foldl' step (Nothing, Nothing, Nothing, Nothing, Nothing)
    where
        step (aErr, uErr, aLoc, uLoc, uFunc) rawLine =
            let trimmed = T.strip rawLine
                aErr' = aErr <|> parseAsanKind rawLine
                (sAsan, sUbsan, sLoc, sUbsanFunc) = parseSummary trimmed
                (rtLoc, rtMsg) = parseUbsanRuntime trimmed
             in ( aErr' <|> sAsan
                , uErr <|> sUbsan <|> rtMsg
                , aLoc <|> sLoc
                , uLoc <|> rtLoc
                , uFunc <|> sUbsanFunc
                )

        parseAsanKind ln = case T.breakOn "AddressSanitizer:" ln of
            (_, rest)
                | not (T.null rest) ->
                    let kind = T.takeWhile (\c -> not (isSpace c) && c /= ':') (T.dropWhile isSpace (T.drop 17 rest))
                     in if T.null kind then Nothing else Just kind
            _ -> Nothing

        parseSummary s = case T.stripPrefix "SUMMARY:" s of
            Nothing -> (Nothing, Nothing, Nothing, Nothing)
            Just rest ->
                let afterWs = T.dropWhile isSpace rest
                 in case T.stripPrefix "AddressSanitizer:" afterWs of
                        Just afterTool -> extractSummary ToolAsan afterTool
                        Nothing -> case T.stripPrefix "UndefinedBehaviorSanitizer:" afterWs of
                            Just afterTool -> extractSummary ToolUbsan afterTool
                            Nothing -> (Nothing, Nothing, Nothing, Nothing)

        extractSummary tool afterTool =
            let stripped = T.dropWhile isSpace afterTool
                (kind, afterKind) = T.break isSpace stripped
                (locPart, funcPart) = case T.breakOn " in " (T.dropWhile isSpace afterKind) of
                    (l, f) | not (T.null f) -> (T.strip l, Just (T.strip (T.drop 4 f)))
                    _ -> (T.strip afterKind, Nothing)
                formattedLoc = case T.splitOn ":" locPart of
                    (p : lnTxt : _)
                        | not (T.null lnTxt) && T.all isDigit lnTxt -> do
                            nf <- normalizeSourcePath True p
                            let base = nf <> ":" <> lnTxt
                            pure (maybe base (\fn -> fn <> "@" <> base) funcPart)
                    _ -> Nothing
             in if T.null kind
                    then (Nothing, Nothing, Nothing, Nothing)
                    else case tool of
                        ToolAsan -> (Just kind, Nothing, formattedLoc, Nothing)
                        ToolUbsan -> (Nothing, Just kind, formattedLoc, funcPart)

        parseUbsanRuntime s = case T.breakOn ": runtime error: " s of
            (locPrefix, afterColon)
                | not (T.null afterColon) ->
                    let msg = T.drop 17 afterColon
                        kind = normalizeVolatileTokens (T.strip (fst (T.breakOn ":" msg)))
                        parts = T.splitOn ":" locPrefix
                     in case reverse parts of
                            (colOrLine : lineOrFile : revRest)
                                | not (T.null colOrLine) && T.all isDigit colOrLine ->
                                    if length parts >= 3 && not (T.null lineOrFile) && T.all isDigit lineOrFile
                                        then
                                            let f = normalizeSourcePath False (T.intercalate ":" (reverse revRest))
                                                l = readMaybe (T.unpack lineOrFile)
                                             in (Just (f, l), Just kind)
                                        else
                                            let f = normalizeSourcePath False (T.intercalate ":" (reverse (lineOrFile : revRest)))
                                                l = readMaybe (T.unpack colOrLine)
                                             in (Just (f, l), Just kind)
                            _ -> (Nothing, Nothing)
            _ -> (Nothing, Nothing)

-- | Load a baseline reference from inline JSON, signature ID/hash string, or a JSON/JSONL file.
loadBaselineRef :: Text -> IO (Maybe BaselineRef)
loadBaselineRef raw =
    let trimmed = T.strip raw
     in if T.null trimmed
            then pure Nothing
            else do
                isFile <- doesPathExist trimmed
                if isFile
                    then do
                        res <- try (BS.readFile (T.unpack trimmed)) :: IO (Either IOException BS.ByteString)
                        case res of
                            Right bytes -> case parseBaselineContent trimmed bytes of
                                Just br -> pure (Just br)
                                Nothing -> pure (Just (literalBaseline trimmed))
                            Left _ -> pure (Just (literalBaseline trimmed))
                    else
                        pure $
                            if "{" `T.isPrefixOf` trimmed
                                then Just (fromMaybe (literalBaseline trimmed) (decodeJsonBaseline trimmed (encodeUtf8 trimmed)))
                                else Just (literalBaseline trimmed)
    where
        doesPathExist p = doesFileExist (T.unpack p)

        literalBaseline txt =
            let cat = case T.breakOn ":" txt of
                    (c, rest) | not (T.null rest) -> Just c
                    _ -> Nothing
             in BaselineRef txt (Just txt) (Just txt) cat

        parseBaselineContent orig bytes =
            decodeJsonBaseline orig bytes
                <|> Foldable.foldl'
                    (\acc ln -> acc <|> decodeJsonBaseline orig (encodeUtf8 (T.strip ln)))
                    Nothing
                    (T.lines (decodeUtf8 bytes))

decodeJsonBaseline :: Text -> BS.ByteString -> Maybe BaselineRef
decodeJsonBaseline orig bytes = do
    val <- decodeStrict' bytes
    case val of
        Object obj -> extractSigDict orig obj
        _ -> Nothing

extractSigDict :: Text -> Object -> Maybe BaselineRef
extractSigDict raw origObj =
    let targetObj = case KM.lookup "crash_signature" origObj of
            Just (Object inner) -> inner
            _ -> origObj
        mId = kmText "id" targetObj
        mHash = kmText "hash" targetObj
        mCat = kmText "category" targetObj
     in if isJust mId || isJust mHash
            then Just (BaselineRef raw mId mHash mCat)
            else Nothing
    where
        kmText k obj = case KM.lookup k obj of
            Just (String t) -> Just t
            _ -> Nothing

-- | Compare an observed signature against a baseline reference for RQ3 slippage detection.
evaluateSlippage :: BaselineRef -> CrashSignature -> SlippageVerdict
evaluateSlippage base obs =
    let obsId = csId obs
        obsHash = csHash obs
        obsCat = categoryName (csCategory obs)
        (matchType, slipped) = case brId base of
            Just bid | not (T.null bid) && obsId == bid -> (MatchExactId, False)
            _ -> case brHash base of
                Just bhash | not (T.null bhash) && obsHash == bhash -> (MatchExactHash, False)
                _ -> (MatchMismatch, True)
        catChanged = fmap (/= obsCat) (brCategory base)
     in SlippageVerdict
            { svBaseline = brRaw base
            , svObservedId = obsId
            , svObservedHash = obsHash
            , svSlipped = slipped
            , svMatchType = matchType
            , svCategoryChanged = catChanged
            }

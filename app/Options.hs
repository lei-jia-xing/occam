-- | CLI option types, JSON configuration file loading, and semantic option validation.
module Options (
    Action (..),
    ColorMode (..),
    ConfigPatch (..),
    DependencyReport (..),
    DumpDepsMode (..),
    LintFormat (..),
    ImpactFormat (..),
    RawOptions (..),
    SliceDirection (..),
    SliceLineRef (..),
    SliceRequest (..),
    ReductionStrategy (..),
    Specified (..),
    ValidatedOptions (..),
    applyConfigPatch,
    colorModeName,
    defaultLogLevelForFormat,
    defaultRawOptions,
    getSpecified,
    isExplicit,
    logFormatName,
    parseColorMode,
    parseConfigPatch,
    parseDumpDepsMode,
    parseLintFormat,
    parseImpactFormat,
    parseLogFormat,
    parseLogLevel,
    parseSQLDialectConfig,
    parseSliceDirection,
    parseStatementOrder,
    parseStrategy,
    parseScope,
    scopeName,
    resolveColor,
    strategyName,
    validateCliOptions,
) where

import Completion (ShellType)
import Control.Applicative ((<|>))
import Control.Monad (forM_, unless, when)
import Data.Aeson (
    FromJSON (..),
    Value,
    eitherDecodeStrict',
    withObject,
    withText,
    (.:?),
 )
import Data.Aeson.Key qualified as AesonKey
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.Char (isDigit, toLower)
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Evaluation (parseSQLDialect)
import Occam.Logger (LogFormat (..), LogLevel (..))
import Occam.Parser (SQLDialect (..))
import Occam.Reducer (
    ColumnMode (..),
    ConfigError (..),
    StatementSearchPolicy (..),
    configErrorMessage,
    statementRanked,
 )
import Occam.StaticAnalysis (SliceDirection (..), SliceLineRef (..))
import System.Environment (lookupEnv)
import Text.Read (readMaybe)

-- | Tri-state distinguishing defaults from explicit CLI flags.
data Specified a
    = Default a
    | Explicit a
    deriving (Eq, Show, Functor)

-- | Return 'True' if an option value was explicitly overridden by CLI flags or config.
isExplicit :: Specified a -> Bool
isExplicit (Explicit _) = True
isExplicit (Default _) = False

-- | Unwrap the underlying value from 'Specified' regardless of source.
getSpecified :: Specified a -> a
getSpecified (Default x) = x
getSpecified (Explicit x) = x

-- ----------------------------------------------------------------------------
-- Color Mode
-- ----------------------------------------------------------------------------

-- | Terminal ANSI color policy selected via @--color@.
data ColorMode = ColorAuto | ColorAlways | ColorNever
    deriving (Eq, Show)

-- | Parse a CLI @--color@ flag string (@auto@, @always@, or @never@).
parseColorMode :: String -> Either ConfigError ColorMode
parseColorMode s = case map toLower s of
    "auto" -> Right ColorAuto
    "always" -> Right ColorAlways
    "never" -> Right ColorNever
    _ -> Left (ConfigParseError "Expected 'auto', 'always', or 'never'")

-- | Resolve whether ANSI color escapes should be emitted given 'ColorMode', TTY status, and @NO_COLOR@.
resolveColor :: ColorMode -> Bool -> IO Bool
resolveColor ColorAlways _ = pure True
resolveColor ColorNever _ = pure False
resolveColor ColorAuto isTTY = do
    noColor <- isJust <$> lookupEnv "NO_COLOR"
    pure (isTTY && not noColor)

-- | Render a 'ColorMode' as its CLI\/JSON flag string.
colorModeName :: ColorMode -> Text
colorModeName ColorAuto = "auto"
colorModeName ColorAlways = "always"
colorModeName ColorNever = "never"

-- | Render a 'LogFormat' as @"text"@ or @"json"@.
logFormatName :: LogFormat -> Text
logFormatName FormatText = "text"
logFormatName FormatJSON = "json"

-- ----------------------------------------------------------------------------
-- Actions and Options ADTs
-- ----------------------------------------------------------------------------

-- | Dispatched CLI sub-command derived from parsed arguments.
data Action
    = ActionCompletion !ShellType
    | ActionListDialects
    | ActionListStrategies
    | ActionPrintDefaults
    | ActionNormal !RawOptions

-- | Top-level reduction workflow strategy selected by @--strategy@.
data ReductionStrategy = StrategyFull | StrategyDdminOnly | StrategyAuditOnly | StrategyExact
    deriving (Eq, Show)

-- | Render a 'ReductionStrategy' as its CLI\/stats keyword.
strategyName :: ReductionStrategy -> T.Text
strategyName StrategyFull = "full"
strategyName StrategyDdminOnly = "ddmin-only"
strategyName StrategyAuditOnly = "audit-only"
strategyName StrategyExact = "exact"

-- | Parse a CLI @--log-level@ flag string.
parseLogLevel :: String -> Either ConfigError LogLevel
parseLogLevel s = case map toLower s of
    "debug" -> Right LevelDebug
    "info" -> Right LevelInfo
    "warn" -> Right LevelWarn
    "warning" -> Right LevelWarn
    "error" -> Right LevelError
    _ -> Left (ConfigParseError "Expected debug, info, warn, or error")

-- | Parse a CLI @--log-format@ flag string.
parseLogFormat :: String -> Either ConfigError LogFormat
parseLogFormat s = case map toLower s of
    "text" -> Right FormatText
    "json" -> Right FormatJSON
    _ -> Left (ConfigParseError "Expected text or json")

-- | Parse a CLI @--statement-order@ search policy string.
parseStatementOrder :: String -> Either ConfigError StatementSearchPolicy
parseStatementOrder s = case map toLower s of
    "ranked" -> Right statementRanked
    "subset-first" -> Right StatementSubsetFirst
    "complement-first" -> Right StatementComplementFirst
    "byte-weighted" -> Right StatementByteWeighted
    "bisect" -> Right StatementBisect
    _ ->
        Left (ConfigParseError "Expected ranked, byte-weighted, complement-first, subset-first, or bisect")

-- | One public cumulative scope, shared by the CLI and configuration.
parseScope :: String -> Either ConfigError (Bool, ColumnMode)
parseScope "statements" = Right (False, ColumnOff)
parseScope "syntax" = Right (True, ColumnOff)
parseScope "syntax+columns" = Right (True, ColumnAtomic)
parseScope _ = Left (ConfigParseError "Expected statements, syntax, or syntax+columns")

scopeName :: Bool -> ColumnMode -> Text
scopeName False _ = "statements"
scopeName True ColumnOff = "syntax"
scopeName True ColumnAtomic = "syntax+columns"

-- | Parse a CLI @--strategy@ string.
parseStrategy :: String -> Either ConfigError ReductionStrategy
parseStrategy s = case map toLower s of
    "full" -> Right StrategyFull
    "ddmin-only" -> Right StrategyDdminOnly
    "audit-only" -> Right StrategyAuditOnly
    "exact" -> Right StrategyExact
    _ -> Left (ConfigParseError "Expected full, ddmin-only, audit-only, or exact")

-- | Unvalidated CLI option record before applying JSON config defaults and conflict checks.
data RawOptions = RawOptions
    { rawInputFile :: !FilePath
    , rawExtraInputFiles :: ![FilePath]
    , rawOracleCmd :: !(Maybe String)
    , rawOut :: !(Maybe FilePath)
    , rawResultOracle :: !(Specified Bool)
    , rawInPlace :: !(Specified Bool)
    , rawStatsFile :: !(Maybe FilePath)
    , rawTraceFile :: !(Maybe FilePath)
    , rawResetCmd :: !(Maybe String)
    , rawConfigFile :: !(Maybe FilePath)
    , rawTimeoutSecs :: !(Specified Double)
    , rawLogLevel :: !(Specified LogLevel)
    , rawLogFormat :: !(Specified LogFormat)
    , rawVerbose :: !(Specified Bool)
    , rawQuiet :: !(Specified Bool)
    , rawColor :: !(Specified ColorMode)
    , rawBudgetSecs :: !(Maybe Double)
    , rawMaxOracleExecutions :: !(Maybe Int)
    , rawJobs :: !(Specified Int)
    , rawSlicing :: !(Specified Bool)
    , rawClosure :: !(Specified Bool)
    , rawIntraStatement :: !(Specified Bool)
    , rawStatementOrder :: !(Specified StatementSearchPolicy)
    , rawAstBatching :: !(Specified Bool)
    , rawColumnMode :: !(Specified ColumnMode)
    , rawUnrestricted :: !(Specified Bool)
    , rawCache :: !(Specified Bool)
    , rawDialect :: !(Maybe SQLDialect)
    , rawStrategy :: !(Specified ReductionStrategy)
    , rawAnonymize :: !Bool
    , rawDumpFacts :: !Bool
    , rawDumpFactsFkOn :: !Bool
    , rawExplainSlice :: !(Maybe String)
    , rawDumpDepsMode :: !(Maybe DumpDepsMode)
    , rawSliceDirection :: !(Maybe SliceDirection)
    , rawSliceLines :: ![String]
    , rawSliceObjects :: ![String]
    , rawLintFormat :: !(Maybe LintFormat)
    , rawImpactFormat :: !(Maybe ImpactFormat)
    , rawReportOnly :: ![FilePath]
    , rawWarningsAsErrors :: !Bool
    , rawGraphRoot :: !(Maybe String)
    }
    deriving (Eq, Show)

-- | Default CLI options.
defaultRawOptions :: RawOptions
defaultRawOptions =
    RawOptions
        { rawConfigFile = Nothing
        , rawInputFile = "INPUT.sql"
        , rawExtraInputFiles = []
        , rawOracleCmd = Nothing
        , rawResultOracle = Default False
        , rawOut = Nothing
        , rawInPlace = Default False
        , rawStatsFile = Nothing
        , rawTraceFile = Nothing
        , rawResetCmd = Nothing
        , rawTimeoutSecs = Default 10.0
        , rawLogLevel = Default LevelWarn
        , rawLogFormat = Default FormatText
        , rawVerbose = Default False
        , rawQuiet = Default False
        , rawColor = Default ColorAuto
        , rawBudgetSecs = Nothing
        , rawMaxOracleExecutions = Nothing
        , rawJobs = Default 1
        , rawSlicing = Default True
        , rawClosure = Default True
        , rawIntraStatement = Default False
        , rawStatementOrder = Default StatementBisect
        , rawAstBatching = Default False
        , rawColumnMode = Default ColumnOff
        , rawUnrestricted = Default True
        , rawCache = Default True
        , rawDialect = Nothing
        , rawStrategy = Default StrategyFull
        , rawAnonymize = False
        , rawDumpFacts = False
        , rawDumpFactsFkOn = False
        , rawExplainSlice = Nothing
        , rawDumpDepsMode = Nothing
        , rawSliceDirection = Nothing
        , rawSliceLines = []
        , rawSliceObjects = []
        , rawLintFormat = Nothing
        , rawImpactFormat = Nothing
        , rawReportOnly = []
        , rawWarningsAsErrors = False
        , rawGraphRoot = Nothing
        }

-- | One-based IDs in the supplied script, not IDs from a previous reduction.
data SliceRequest = SliceRequest
    { sliceRoot :: !Int
    , sliceStatement :: !Int
    }
    deriving (Eq, Show)

{- | Edge fidelity for @--dump-deps@: the transitive reduction for a readable drawing,
or every graph edge.
-}
data DumpDepsMode = DumpReduced | DumpFull
    deriving (Eq, Show)

parseDumpDepsMode :: String -> Either ConfigError DumpDepsMode
parseDumpDepsMode "reduced" = Right DumpReduced
parseDumpDepsMode "full" = Right DumpFull
parseDumpDepsMode _ = Left (ConfigOther "--dump-deps expects reduced or full")

-- | Output format for @--lint@.
data LintFormat = LintText | LintJSON | LintSARIF
    deriving (Eq, Show)

parseLintFormat :: String -> Either ConfigError LintFormat
parseLintFormat "text" = Right LintText
parseLintFormat "json" = Right LintJSON
parseLintFormat "sarif" = Right LintSARIF
parseLintFormat _ = Left (ConfigOther "--lint expects text, json, or sarif")

-- | Output format for the offline migration impact report.
data ImpactFormat = ImpactText | ImpactJSON
    deriving (Eq, Show)

parseImpactFormat :: String -> Either ConfigError ImpactFormat
parseImpactFormat "text" = Right ImpactText
parseImpactFormat "json" = Right ImpactJSON
parseImpactFormat _ = Left (ConfigOther "--impact expects text or json")

parseSliceDirection :: String -> Either ConfigError SliceDirection
parseSliceDirection "backward" = Right SliceBackward
parseSliceDirection "forward" = Right SliceForward
parseSliceDirection _ = Left (ConfigOther "--slice expects backward or forward")

-- | Read-only reports of the supplied static dependency graph.
data DependencyReport
    = ExplainSlice !SliceRequest
    | DumpDependencies !(Maybe Int) !DumpDepsMode
    | StaticSlice !SliceDirection ![SliceLineRef] ![Text]
    | LintSQL !LintFormat ![FilePath] !Bool
    | ImpactSQL !ImpactFormat ![FilePath]
    deriving (Eq, Show)

-- | Partial JSON configuration decoded from @--config@ (e.g. compiled from Dhall).
data ConfigPatch = ConfigPatch
    { cfgDialect :: !(Maybe SQLDialect)
    , cfgStrategy :: !(Maybe ReductionStrategy)
    , cfgSlicing :: !(Maybe Bool)
    , cfgClosure :: !(Maybe Bool)
    , cfgIntraStatement :: !(Maybe Bool)
    , cfgStatementOrder :: !(Maybe StatementSearchPolicy)
    , cfgAstBatching :: !(Maybe Bool)
    , cfgColumnMode :: !(Maybe ColumnMode)
    , cfgUnrestricted :: !(Maybe Bool)
    , cfgCache :: !(Maybe Bool)
    , cfgTimeout :: !(Maybe Double)
    , cfgJobs :: !(Maybe Int)
    , cfgBudget :: !(Maybe Double)
    , cfgMaxOracleExecutions :: !(Maybe Int)
    , cfgResultOracle :: !(Maybe Bool)
    , cfgOracle :: !(Maybe String)
    , cfgReset :: !(Maybe String)
    , cfgOut :: !(Maybe FilePath)
    , cfgInPlace :: !(Maybe Bool)
    , cfgStats :: !(Maybe FilePath)
    , cfgTraceOut :: !(Maybe FilePath)
    , cfgLogLevel :: !(Maybe LogLevel)
    , cfgLogLevelJson :: !(Maybe LogLevel)
    , cfgLogFormat :: !(Maybe LogFormat)
    , cfgVerbose :: !(Maybe Bool)
    , cfgQuiet :: !(Maybe Bool)
    , cfgColor :: !(Maybe ColorMode)
    }
    deriving (Eq, Show)

knownConfigKeys :: Set.Set Text
knownConfigKeys =
    Set.fromList
        [ "dialect"
        , "strategy"
        , "slicing"
        , "closure"
        , "scope"
        , "statement_order"
        , "ast_batching"
        , "unrestricted"
        , "cache"
        , "timeout"
        , "jobs"
        , "budget"
        , "max_oracle_executions"
        , "result_oracle"
        , "oracle"
        , "reset"
        , "out"
        , "in_place"
        , "stats"
        , "trace_out"
        , "log_level"
        , "log_level_json"
        , "log_format"
        , "verbose"
        , "quiet"
        , "color"
        ]

parseSQLDialectConfig :: String -> Either ConfigError SQLDialect
parseSQLDialectConfig s =
    case parseSQLDialect s of
        Left err -> Left (ConfigOther (T.pack err))
        Right dialect -> Right dialect

parseEnumField :: (String -> Either ConfigError a) -> String -> Value -> Parser a
parseEnumField reader label =
    withText label $ either (fail . T.unpack . configErrorMessage) pure . reader . T.unpack

optEnum ::
    (String -> Either ConfigError a) ->
    String ->
    KeyMap.KeyMap Value ->
    AesonKey.Key ->
    Parser (Maybe a)
optEnum reader label obj key = do
    mVal <- obj .:? key
    traverse (parseEnumField reader label) mVal

instance FromJSON ConfigPatch where
    parseJSON = withObject "OccamConfig" $ \obj -> do
        forM_ (KeyMap.keys obj) $ \k ->
            let txt = AesonKey.toText k
             in when (Set.notMember txt knownConfigKeys) $
                    fail ("Unknown --config key: " ++ T.unpack txt)
        scope <- optEnum parseScope "scope" obj "scope"
        ConfigPatch
            <$> optEnum parseSQLDialectConfig "dialect" obj "dialect"
            <*> optEnum parseStrategy "strategy" obj "strategy"
            <*> obj .:? "slicing"
            <*> obj .:? "closure"
            <*> pure (fst <$> scope)
            <*> optEnum parseStatementOrder "statement_order" obj "statement_order"
            <*> obj .:? "ast_batching"
            <*> pure (snd <$> scope)
            <*> obj .:? "unrestricted"
            <*> obj .:? "cache"
            <*> obj .:? "timeout"
            <*> obj .:? "jobs"
            <*> obj .:? "budget"
            <*> obj .:? "max_oracle_executions"
            <*> obj .:? "result_oracle"
            <*> obj .:? "oracle"
            <*> obj .:? "reset"
            <*> obj .:? "out"
            <*> obj .:? "in_place"
            <*> obj .:? "stats"
            <*> obj .:? "trace_out"
            <*> optEnum parseLogLevel "log_level" obj "log_level"
            <*> optEnum parseLogLevel "log_level_json" obj "log_level_json"
            <*> optEnum parseLogFormat "log_format" obj "log_format"
            <*> obj .:? "verbose"
            <*> obj .:? "quiet"
            <*> optEnum parseColorMode "color" obj "color"

-- | Decode a JSON config file into a partial 'ConfigPatch'.
parseConfigPatch :: ByteString -> Either ConfigError ConfigPatch
parseConfigPatch bytes =
    case eitherDecodeStrict' bytes of
        Left err -> Left (ConfigParseError (T.pack err))
        Right patch -> Right patch

-- | Merge JSON config defaults behind explicit CLI flags after validating the standalone config patch.
applyConfigPatch :: ConfigPatch -> RawOptions -> Either ConfigError RawOptions
applyConfigPatch patch cliOpts = do
    -- Validate internal consistency of options originating solely from the config file.
    let cfgAlone = mergeWith True patch defaultRawOptions
    validateStrategyConflicts cfgAlone
    pure (mergeWith (not (isExplicit (rawStrategy cliOpts))) patch cliOpts)
    where
        mergeWith markExplicit p opts =
            let pickSpec :: Maybe a -> Specified a -> Specified a
                pickSpec Nothing cur = cur
                pickSpec (Just cfgVal) (Default _)
                    | markExplicit = Explicit cfgVal
                    | otherwise = Default cfgVal
                pickSpec _ cur@(Explicit _) = cur
                pickSimple :: Maybe a -> Specified a -> Specified a
                pickSimple Nothing cur = cur
                pickSimple (Just cfgVal) (Default _) = Explicit cfgVal
                pickSimple _ cur@(Explicit _) = cur
                pickMaybe :: Maybe a -> Maybe a -> Maybe a
                pickMaybe mCfg mCli = mCli <|> mCfg
             in opts
                    { rawDialect = pickMaybe (cfgDialect p) (rawDialect opts)
                    , rawStrategy = pickSimple (cfgStrategy p) (rawStrategy opts)
                    , rawSlicing = pickSpec (cfgSlicing p) (rawSlicing opts)
                    , rawClosure = pickSpec (cfgClosure p) (rawClosure opts)
                    , rawIntraStatement = pickSpec (cfgIntraStatement p) (rawIntraStatement opts)
                    , rawStatementOrder = pickSpec (cfgStatementOrder p) (rawStatementOrder opts)
                    , rawAstBatching = pickSpec (cfgAstBatching p) (rawAstBatching opts)
                    , rawColumnMode = pickSpec (cfgColumnMode p) (rawColumnMode opts)
                    , rawUnrestricted = pickSpec (cfgUnrestricted p) (rawUnrestricted opts)
                    , rawCache = pickSpec (cfgCache p) (rawCache opts)
                    , rawTimeoutSecs = pickSimple (cfgTimeout p) (rawTimeoutSecs opts)
                    , rawJobs = pickSimple (cfgJobs p) (rawJobs opts)
                    , rawBudgetSecs = pickMaybe (cfgBudget p) (rawBudgetSecs opts)
                    , rawMaxOracleExecutions = pickMaybe (cfgMaxOracleExecutions p) (rawMaxOracleExecutions opts)
                    , rawResultOracle = pickSimple (cfgResultOracle p) (rawResultOracle opts)
                    , rawOracleCmd = pickMaybe (cfgOracle p) (rawOracleCmd opts)
                    , rawResetCmd = pickMaybe (cfgReset p) (rawResetCmd opts)
                    , rawOut = pickMaybe (cfgOut p) (rawOut opts)
                    , rawInPlace = pickSimple (cfgInPlace p) (rawInPlace opts)
                    , rawStatsFile = pickMaybe (cfgStats p) (rawStatsFile opts)
                    , rawTraceFile = pickMaybe (cfgTraceOut p) (rawTraceFile opts)
                    , rawLogLevel = pickSimple (cfgLogLevel p) (rawLogLevel opts)
                    , rawLogFormat = pickSimple (cfgLogFormat p) (rawLogFormat opts)
                    , rawVerbose = pickSimple (cfgVerbose p) (rawVerbose opts)
                    , rawQuiet = pickSimple (cfgQuiet p) (rawQuiet opts)
                    , rawColor = pickSimple (cfgColor p) (rawColor opts)
                    }

-- | Log level used when the format is not explicitly configured as JSON.
defaultLogLevelForFormat :: LogFormat -> LogLevel
defaultLogLevelForFormat FormatJSON = LevelInfo
defaultLogLevelForFormat FormatText = getSpecified (rawLogLevel defaultRawOptions)

-- | Validated, strategy-resolved CLI options.
data ValidatedOptions = ValidatedOptions
    { valInputFile :: !FilePath
    , valExtraInputFiles :: ![FilePath]
    , valOracleCmd :: !(Maybe String)
    , valResultOracle :: !Bool
    , valOut :: !(Maybe FilePath)
    , valInPlace :: !Bool
    , valStatsFile :: !(Maybe FilePath)
    , valTraceFile :: !(Maybe FilePath)
    , valResetCmd :: !(Maybe String)
    , valTimeoutSecs :: !Double
    , valLogLevel :: !(Specified LogLevel)
    , valLogFormat :: !LogFormat
    , valVerbose :: !Bool
    , valQuiet :: !Bool
    , valColor :: !ColorMode
    , valBudgetSecs :: !(Maybe Double)
    , valMaxOracleExecutions :: !(Maybe Int)
    , valJobs :: !Int
    , valSlicing :: !Bool
    , valClosure :: !Bool
    , valIntraStatement :: !Bool
    , valStatementOrder :: !StatementSearchPolicy
    , valAstBatching :: !Bool
    , valColumnMode :: !ColumnMode
    , valUnrestricted :: !Bool
    , valCache :: !Bool
    , valDialect :: !SQLDialect
    , valStrategy :: !ReductionStrategy
    , valAnonymize :: !Bool
    , valDumpFacts :: !Bool
    , valDumpFactsFkOn :: !Bool
    , valDependencyReport :: !(Maybe DependencyReport)
    }
    deriving (Eq, Show)

-- ----------------------------------------------------------------------------
-- Two-Phase Validation
-- ----------------------------------------------------------------------------

-- | Validate merged CLI and config-file options into a total 'ValidatedOptions' record.
validateCliOptions :: RawOptions -> Either ConfigError ValidatedOptions
validateCliOptions opts@RawOptions {..} = do
    dialect <- maybe (Left ConfigMissingDialect) Right rawDialect
    when (rawWarningsAsErrors && isNothing rawLintFormat) $
        Left (ConfigMutuallyExclusive "--warnings-as-errors requires --lint")
    report <- dependencyReport opts
    let verbose = getSpecified rawVerbose
        quiet = getSpecified rawQuiet
        inPlace = getSpecified rawInPlace
        resultOracle = getSpecified rawResultOracle
        timeoutSecs = getSpecified rawTimeoutSecs
        jobs = getSpecified rawJobs
        logFormat = getSpecified rawLogFormat
        color = getSpecified rawColor

    -- 1. Mutually exclusive flags
    let forbidAll mode =
            when
                ( resultOracle
                    || inPlace
                    || rawDumpFacts
                    || rawDumpFactsFkOn
                    || any isJust [rawOracleCmd, rawResetCmd, rawOut, rawStatsFile, rawTraceFile]
                )
                $ Left
                    ( ConfigMutuallyExclusive
                        (reportFlag mode <> " cannot be combined with oracle, output, or fact-dump options")
                    )
        forbidNonStatic mode =
            when
                ( resultOracle
                    || inPlace
                    || rawDumpFacts
                    || rawDumpFactsFkOn
                    || any isJust [rawOracleCmd, rawResetCmd, rawStatsFile, rawTraceFile]
                )
                $ Left
                    ( ConfigMutuallyExclusive
                        (reportFlag mode <> " cannot be combined with oracle, in-place, stats, trace, or fact-dump options")
                    )
    forM_ report \mode -> do
        when rawAnonymize $
            Left (ConfigMutuallyExclusive (reportFlag mode <> " cannot be combined with --anonymize"))
        case mode of
            ExplainSlice _ -> forbidAll mode
            DumpDependencies _ _ -> forbidAll mode
            StaticSlice {} -> forbidNonStatic mode
            LintSQL {} -> forbidNonStatic mode
            ImpactSQL {} -> forbidNonStatic mode
    when (rawDumpFacts && rawAnonymize) $
        Left (ConfigMutuallyExclusive "--anonymize requires a reduction run")
    when (rawDumpFacts && isJust rawTraceFile) $
        Left (ConfigMutuallyExclusive "--trace-out requires a reduction run")
    when (verbose && quiet) $
        Left (ConfigMutuallyExclusive "Cannot specify both --verbose and --quiet")
    when (inPlace && isJust rawOut) $
        Left (ConfigMutuallyExclusive "Cannot specify both --in-place and --out")
    when (inPlace && rawInputFile == "-") $
        Left (ConfigMutuallyExclusive "Cannot modify stdin in place (--in-place with '-' input)")
    let supportsMultiFile = case report of
            Just (StaticSlice {}) -> True
            Just (LintSQL {}) -> True
            Just (ImpactSQL {}) -> True
            _ -> False
    when (not (null rawExtraInputFiles) && not supportsMultiFile) $
        Left
            (ConfigMutuallyExclusive "Multiple input files are only supported with --lint, --impact, or --slice")
    when (length (filter (== "-") (rawInputFile : rawExtraInputFiles)) > 1) $
        Left (ConfigOther "stdin ('-') can be specified at most once")
    when resultOracle $ do
        when (isJust rawOracleCmd || isJust rawResetCmd) $
            Left (ConfigMutuallyExclusive "--result-oracle cannot be combined with --oracle or --reset")
        when (dialect /= SQLite && dialect /= DuckDB) $
            Left (ConfigNumericBounds "--result-oracle requires --dialect sqlite or duckdb")
    -- 2. Strategy conflicts
    validateStrategyConflicts opts

    -- 3. Intra-statement refinement prerequisites
    let colMode = getSpecified rawColumnMode
        intra = getSpecified rawIntraStatement
        astBatches = getSpecified rawAstBatching
    when (colMode /= ColumnOff && not intra) $
        Left
            ConfigColumnModeRequiresIntra
    requireIntraFlag intra "--ast-batching" rawAstBatching

    -- 4. Numeric bounds
    validateNumericBounds timeoutSecs jobs rawBudgetSecs rawMaxOracleExecutions

    -- 5. Effective flags according to strategy
    let strategy = getSpecified rawStrategy
        effSlicing = enabledForFull strategy rawSlicing
        effClosure = enabledForFull strategy rawClosure
        effIntra = strategy `elem` [StrategyFull, StrategyExact] && intra
        effUnrestricted = enabledForFull strategy rawUnrestricted
        effStatementOrder = case rawStatementOrder of
            Default _ | strategy /= StrategyFull -> statementRanked
            order -> getSpecified order

    pure
        ValidatedOptions
            { valInputFile = rawInputFile
            , valExtraInputFiles = rawExtraInputFiles
            , valOracleCmd = rawOracleCmd
            , valResultOracle = resultOracle
            , valOut = rawOut
            , valInPlace = inPlace
            , valStatsFile = rawStatsFile
            , valTraceFile = rawTraceFile
            , valResetCmd = rawResetCmd
            , valTimeoutSecs = timeoutSecs
            , valLogLevel = rawLogLevel
            , valLogFormat = logFormat
            , valVerbose = verbose
            , valQuiet = quiet
            , valColor = color
            , valBudgetSecs = rawBudgetSecs
            , valMaxOracleExecutions = rawMaxOracleExecutions
            , valJobs = jobs
            , valSlicing = effSlicing
            , valClosure = effClosure
            , valIntraStatement = effIntra
            , valStatementOrder = effStatementOrder
            , valAstBatching = effIntra && astBatches
            , valColumnMode = if effIntra then colMode else ColumnOff
            , valUnrestricted = effUnrestricted
            , valCache = getSpecified rawCache
            , valDialect = dialect
            , valStrategy = strategy
            , valAnonymize = rawAnonymize
            , valDumpFacts = rawDumpFacts
            , valDumpFactsFkOn = rawDumpFactsFkOn
            , valDependencyReport = report
            }

reportFlag :: DependencyReport -> Text
reportFlag = \case
    ExplainSlice _ -> "--explain-slice"
    DumpDependencies _ _ -> "--dump-deps"
    StaticSlice {} -> "--slice"
    LintSQL {} -> "--lint"
    ImpactSQL {} -> "--impact"

dependencyReport :: RawOptions -> Either ConfigError (Maybe DependencyReport)
dependencyReport RawOptions {..} =
    case activeFlags of
        (firstFlag : secondFlag : _) ->
            Left (ConfigMutuallyExclusive (firstFlag <> " cannot be combined with " <> secondFlag))
        _
            | Just mode <- rawDumpDepsMode -> do
                unless (null rawSliceObjects) $
                    Left (ConfigMutuallyExclusive "--object requires --slice")
                unless (null rawSliceLines) $
                    Left (ConfigMutuallyExclusive "--line requires --slice")
                unless (null rawReportOnly) $
                    Left (ConfigMutuallyExclusive "--only requires --lint or --impact")
                (\root -> Just (DumpDependencies root mode)) <$> traverse parseRoot rawGraphRoot
            | Just direction <- rawSliceDirection -> do
                when (isJust rawGraphRoot) $
                    Left (ConfigMutuallyExclusive "--root requires --dump-deps")
                unless (null rawReportOnly) $
                    Left (ConfigMutuallyExclusive "--only requires --lint or --impact")
                lineRefs <- traverse parseSliceLineRef rawSliceLines
                let objects = map T.pack rawSliceObjects
                when (null lineRefs && null objects) $
                    Left (ConfigMutuallyExclusive "--slice requires at least one --object or --line")
                when (not (null rawExtraInputFiles) && any isBareLine lineRefs) $
                    Left (ConfigOther "--line requires FILE:LINE when slicing multiple files")
                Right (Just (StaticSlice direction lineRefs objects))
            | Just fmt <- rawLintFormat -> do
                when (isJust rawGraphRoot) $
                    Left (ConfigMutuallyExclusive "--root requires --dump-deps")
                unless (null rawSliceObjects) $
                    Left (ConfigMutuallyExclusive "--object requires --slice")
                unless (null rawSliceLines) $
                    Left (ConfigMutuallyExclusive "--line requires --slice")
                Right (Just (LintSQL fmt rawReportOnly rawWarningsAsErrors))
            | Just fmt <- rawImpactFormat -> do
                when (isJust rawGraphRoot) $
                    Left (ConfigMutuallyExclusive "--root requires --dump-deps")
                unless (null rawSliceObjects) $
                    Left (ConfigMutuallyExclusive "--object requires --slice")
                unless (null rawSliceLines) $
                    Left (ConfigMutuallyExclusive "--line requires --slice")
                Right (Just (ImpactSQL fmt rawReportOnly))
            | isJust rawGraphRoot ->
                Left (ConfigMutuallyExclusive "--root requires --dump-deps")
            | not (null rawSliceObjects) ->
                Left (ConfigMutuallyExclusive "--object requires --slice")
            | not (null rawSliceLines) ->
                Left (ConfigMutuallyExclusive "--line requires --slice")
            | not (null rawReportOnly) ->
                Left (ConfigMutuallyExclusive "--only requires --lint or --impact")
            | otherwise ->
                traverse (fmap ExplainSlice . parseSliceRequest) rawExplainSlice
    where
        activeFlags =
            concat
                [ ["--dump-deps" | isJust rawDumpDepsMode]
                , ["--explain-slice" | isJust rawExplainSlice]
                , ["--slice" | isJust rawSliceDirection]
                , ["--lint" | isJust rawLintFormat]
                , ["--impact" | isJust rawImpactFormat]
                ]
        parseRoot raw =
            maybe
                (Left (ConfigNumericBounds "--root expects a positive one-based statement ID"))
                Right
                (positiveStatementId raw)
        isBareLine = \case
            SliceLineOnly _ -> True
            SliceFileLine {} -> False

parseSliceLineRef :: String -> Either ConfigError SliceLineRef
parseSliceLineRef raw = case positiveStatementId raw of
    Just lineNo -> Right (SliceLineOnly lineNo)
    Nothing ->
        let (prefixWithColon, suffix) = T.breakOnEnd ":" (T.pack raw)
         in case T.stripSuffix ":" prefixWithColon of
                Just pathPart
                    | not (T.null pathPart)
                    , Just lineNo <- positiveStatementId (T.unpack suffix) ->
                        Right (SliceFileLine (T.unpack pathPart) lineNo)
                _ ->
                    Left
                        ( ConfigNumericBounds
                            "--line expects a positive one-based LINE or FILE:LINE"
                        )

parseSliceRequest :: String -> Either ConfigError SliceRequest
parseSliceRequest input = case break (== ':') input of
    (root, ':' : target)
        | Just rootId <- positiveStatementId root
        , Just targetId <- positiveStatementId target ->
            Right (SliceRequest rootId targetId)
    _ ->
        Left
            ( ConfigNumericBounds
                "--explain-slice expects ROOT:STATEMENT with two positive one-based statement IDs"
            )

positiveStatementId :: String -> Maybe Int
positiveStatementId raw
    | not (null raw)
    , all isDigit raw
    , Just n <- readMaybe raw :: Maybe Integer
    , n > 0 && n <= toInteger (maxBound :: Int) =
        Just (fromInteger n)
    | otherwise = Nothing

validateStrategyConflicts :: RawOptions -> Either ConfigError ()
validateStrategyConflicts RawOptions {..} = case rawStrategy of
    Explicit StrategyDdminOnly ->
        mapM_
            (\(cond, msg) -> when cond (Left (ConfigStrategyConflict (T.pack msg))))
            [
                ( enabled rawSlicing
                , "--slicing conflicts with --strategy ddmin-only (slicing is disabled in ddmin-only mode)"
                )
            ,
                ( enabled rawClosure
                , "--closure conflicts with --strategy ddmin-only (closure search is disabled in ddmin-only mode)"
                )
            ,
                ( enabled rawIntraStatement
                , "--scope conflicts with --strategy ddmin-only (use --scope statements)"
                )
            ,
                ( enabled rawAstBatching
                , "--ast-batching conflicts with --strategy ddmin-only (intra-statement rewrites are disabled in ddmin-only mode)"
                )
            ,
                ( enabled rawUnrestricted
                , "--unrestricted conflicts with --strategy ddmin-only (unrestricted fallback is disabled in ddmin-only mode)"
                )
            ]
    Explicit strategy | strategy == StrategyAuditOnly || strategy == StrategyExact -> do
        let conflict flag =
                ConfigStrategyConflict
                    (T.pack (flag ++ " conflicts with --strategy " ++ T.unpack (strategyName strategy)))
        mapM_
            (\(flag, spec) -> when (enabled spec) $ Left (conflict flag))
            [ ("--slicing", rawSlicing)
            , ("--closure", rawClosure)
            , ("--unrestricted", rawUnrestricted)
            ]
        when (strategy == StrategyAuditOnly) $
            mapM_
                (\(flag, spec) -> when (enabled spec) $ Left (conflict flag))
                [("--scope", rawIntraStatement), ("--ast-batching", rawAstBatching)]
        when (isExplicit rawStatementOrder) $
            Left (conflict "--statement-order")
    _ -> pure ()
    where
        enabled spec = isExplicit spec && getSpecified spec

requireIntraFlag :: Bool -> String -> Specified Bool -> Either ConfigError ()
requireIntraFlag intra flag spec =
    when (isExplicit spec && getSpecified spec && not intra) $
        Left
            ( ConfigRequiresIntra
                (T.pack (flag ++ " requires --scope syntax or --scope syntax+columns"))
            )

validateNumericBounds :: Double -> Int -> Maybe Double -> Maybe Int -> Either ConfigError ()
validateNumericBounds timeoutSecs jobs budgetSecs maxOracleExecutions = do
    let maxSeconds = fromIntegral (maxBound :: Int) / 1000000 :: Double
        invalidDuration d = d <= 0 || d > maxSeconds || isNaN d || isInfinite d
    when (invalidDuration timeoutSecs) $
        Left (ConfigNumericBounds "--timeout must be a positive finite number of seconds")
    when (jobs <= 0) $
        Left (ConfigNumericBounds "--jobs must be positive")
    case budgetSecs of
        Just b
            | invalidDuration b ->
                Left (ConfigNumericBounds "--budget must be a positive finite number of seconds")
        _ -> pure ()
    case maxOracleExecutions of
        Just m | m <= 0 -> Left (ConfigNumericBounds "--max-oracle-executions must be positive")
        _ -> pure ()

enabledForFull :: ReductionStrategy -> Specified Bool -> Bool
enabledForFull StrategyFull spec = getSpecified spec
enabledForFull _ _ = False

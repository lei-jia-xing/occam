-- | @optparse-applicative@ command-line option parser and shell-completion definitions.
module Options.Parser (
    actionParser,
    optsInfo,
    rawOptionsParser,
) where

import Completion (parseShellType, supportedShells)
import Control.Applicative ((<|>))
import Data.Text qualified as T
import Occam qualified

import Occam.Parser (dialectName)
import Occam.Reducer (ColumnMode, ConfigError (..), StatementSearchPolicy, configErrorMessage)
import Options (
    Action (..),
    DumpDepsMode (..),
    RawOptions (..),
    ReductionStrategy (..),
    Specified (..),
    defaultRawOptions,
    getSpecified,
    parseColorMode,
    parseColumnMode,
    parseDumpDepsMode,
    parseLogFormat,
    parseLogLevel,
    parseSQLDialectConfig,
    parseStatementOrder,
    parseStrategy,
 )
import Options.Applicative (
    Mod,
    OptionFields,
    Parser,
    ParserInfo,
    ReadM,
    action,
    auto,
    completeWith,
    eitherReader,
    flag',
    fullDesc,
    help,
    helper,
    info,
    infoOption,
    internal,
    long,
    metavar,
    option,
    optional,
    short,
    strArgument,
    strOption,
    switch,
    (<**>),
 )

{- | Top-level parser choosing between info subcommands (@--list-*@) and normal reduction options.
| Adapt a 'ConfigError'-returning parser to optparse-applicative's 'String'-based reader.
-}
configReader :: (String -> Either ConfigError a) -> String -> Either String a
configReader f s =
    case f s of
        Left err -> Left (T.unpack (configErrorMessage err))
        Right a -> Right a

actionParser :: Parser Action
actionParser =
    (ActionNormal <$> rawOptionsParser)
        <|> flag'
            ActionListDialects
            ( long "list-dialects"
                <> help "List SQL dialects"
            )
        <|> flag'
            ActionListColumnModes
            ( long "list-column-modes"
                <> help "List column reduction modes"
            )
        <|> flag'
            ActionListStrategies
            ( long "list-strategies"
                <> help "List reduction strategies"
            )
        <|> flag'
            ActionPrintDefaults
            ( long "print-defaults"
                <> help "Print defaults as JSON"
            )
        <|> ( ActionCompletion
                <$> option
                    (eitherReader parseShellType)
                    ( long "completion"
                        <> metavar "SHELL"
                        <> help "Generate completions for bash, zsh, or fish"
                        <> completeWith (map fst supportedShells)
                    )
            )

-- | Top-level @optparse-applicative@ parser for @--completion@ or normal reduction options.
rawOptionsParser :: Parser RawOptions
rawOptionsParser =
    RawOptions
        <$> strArgument
            ( metavar "INPUT.sql"
                <> help "Input SQL file or '-' for stdin"
                <> action "file"
            )
        <*> optional
            ( strOption
                ( long "oracle"
                    <> short 'c'
                    <> metavar "COMMAND"
                    <> help "Read SQL on stdin. Exit 0 accepts."
                )
            )
        <*> optional
            ( strOption
                ( long "out"
                    <> short 'o'
                    <> metavar "PATH"
                    <> help "Write SQL to PATH, or '-' for stdout (default)"
                    <> action "file"
                )
            )
        <*> switchSpecifiedBoth
            "result-oracle"
            "no-result-oracle"
            Nothing
            "Preserve query results with SQLite or DuckDB"
            "Disable the result oracle"
            (getSpecified (rawResultOracle defaultRawOptions))
        <*> switchSpecifiedBoth
            "in-place"
            "no-in-place"
            (Just 'i')
            "Replace input after validation. Keep a .bak backup."
            "Disable in-place replacement"
            (getSpecified (rawInPlace defaultRawOptions))
        <*> optional
            ( strOption
                ( long "stats"
                    <> metavar "FILE"
                    <> help "Write JSON statistics"
                    <> action "file"
                )
            )
        <*> optional
            ( strOption
                ( long "trace-out"
                    <> metavar "PATH"
                    <> help "Write a structured JSONL reduction trace"
                    <> action "file"
                )
            )
        <*> optional
            ( strOption
                ( long "reset"
                    <> metavar "COMMAND"
                    <> help "Run before each oracle execution"
                )
            )
        <*> optional
            ( strOption
                ( long "config"
                    <> metavar "FILE"
                    <> help "Load JSON configuration (CLI flags override)"
                    <> action "file"
                )
            )
        <*> optionSpecified
            auto
            ( long "timeout"
                <> metavar "SECONDS"
                <> help "Timeout per execution (default: 10 seconds)"
            )
            (rawTimeoutSecs defaultRawOptions)
        <*> optionSpecified
            (eitherReader (configReader parseLogLevel))
            ( long "log-level"
                <> metavar "LEVEL"
                <> help "debug, info, warn (default), or error"
                <> completeWith ["debug", "info", "warn", "error"]
            )
            (rawLogLevel defaultRawOptions)
        <*> optionSpecified
            (eitherReader (configReader parseLogFormat))
            ( long "log-format"
                <> metavar "FORMAT"
                <> help "text (default) or json"
                <> completeWith ["text", "json"]
            )
            (rawLogFormat defaultRawOptions)
        <*> switchSpecifiedBoth
            "verbose"
            "no-verbose"
            Nothing
            "Show debug logs and progress (implies --log-level debug)"
            "Disable verbose logging"
            (getSpecified (rawVerbose defaultRawOptions))
        <*> switchSpecifiedBoth
            "quiet"
            "no-quiet"
            (Just 'q')
            "Show errors only (implies --log-level error)"
            "Disable quiet mode"
            (getSpecified (rawQuiet defaultRawOptions))
        <*> optionSpecified
            (eitherReader (configReader parseColorMode))
            ( long "color"
                <> metavar "WHEN"
                <> help "auto (default), always, or never. Honors NO_COLOR."
                <> completeWith ["auto", "always", "never"]
            )
            (rawColor defaultRawOptions)
        <*> optional
            ( option
                auto
                ( long "budget"
                    <> metavar "SECONDS"
                    <> help "Total time limit, including oracle checks"
                )
            )
        <*> optional
            ( option
                auto
                ( long "max-oracle-executions"
                    <> metavar "N"
                    <> help "Maximum uncached oracle attempts"
                )
            )
        <*> optionSpecified
            (eitherReader parseJobs)
            ( short 'j'
                <> long "jobs"
                <> metavar "N"
                <> help "Concurrent oracle runs (default: 1)"
            )
            (rawJobs defaultRawOptions)
        <*> toggleSpecified
            "slicing"
            "no-slicing"
            "dependency slicing (default: on; full strategy only)"
            (getSpecified (rawSlicing defaultRawOptions))
        <*> toggleSpecified
            "closure"
            "no-closure"
            "dependency closure (default: on; full strategy only)"
            (getSpecified (rawClosure defaultRawOptions))
        <*> toggleSpecified
            "intra-statement"
            "no-intra-statement"
            "intra-statement reductions (default: off)"
            (getSpecified (rawIntraStatement defaultRawOptions))
        <*> statementOrderParser
        <*> toggleSpecified
            "ast-batching"
            "no-ast-batching"
            "independent AST edit batching (default: off; requires --intra-statement)"
            (getSpecified (rawAstBatching defaultRawOptions))
        <*> columnModeParser
        <*> toggleSpecified
            "unrestricted"
            "no-unrestricted"
            "unrestricted fallback search and relaxed (barrier-ignoring) slicing (default: on; full strategy only)"
            (getSpecified (rawUnrestricted defaultRawOptions))
        <*> toggleSpecified
            "cache"
            "no-cache"
            "candidate caching (default: on)"
            (getSpecified (rawCache defaultRawOptions))
        <*> optional
            ( option
                (eitherReader (configReader parseSQLDialectConfig))
                ( long "dialect"
                    <> short 'd'
                    <> metavar "DIALECT"
                    <> help
                        "SQL dialect (required). See --list-dialects."
                    <> completeWith (map (T.unpack . dialectName) [minBound .. maxBound])
                )
            )
        <*> strategyParser
        <*> switch
            ( long "dump-facts"
                <> internal
            )
        <*> switch
            ( long "dump-facts-fk-on"
                <> internal
            )
        <*> optional
            ( strOption
                ( long "explain-slice"
                    <> metavar "ROOT:STATEMENT"
                    <> help "Explain static backward-slice retention using one-based statement IDs; run no oracle"
                )
            )
        <*> dumpDepsParser
        <*> optional
            ( strOption
                ( long "root"
                    <> metavar "STATEMENT"
                    <> help "With --dump-deps, restrict the graph to this one-based backward-slice root"
                )
            )

{- | @--dump-deps@ bare means the reduced graph; @--dump-deps=full@ or
@--dump-deps=reduced@ selects the edge fidelity explicitly.
-}
dumpDepsParser :: Parser (Maybe DumpDepsMode)
dumpDepsParser =
    (Just <$> flag' DumpReduced flagMods)
        <|> (Just <$> option (eitherReader (configReader parseDumpDepsMode)) optionMods)
        <|> pure Nothing
    where
        optionMods =
            long "dump-deps"
                <> metavar "reduced|full"
                <> help
                    "Write the static dependency graph to stdout as Graphviz DOT (reduced edges by default, full for every edge); run no oracle"
                <> completeWith ["reduced", "full"]
        flagMods =
            long "dump-deps"
                <> internal

optionSpecified :: ReadM a -> Mod OptionFields (Specified a) -> Specified a -> Parser (Specified a)
optionSpecified reader mods def = option (Explicit <$> reader) mods <|> pure def

{- | Boolean switch accepting both the positive form and its symmetric
@--no-...@ form,
so a config-file @true@ can be turned off from the CLI.
-}
switchSpecifiedBoth ::
    String -> String -> Maybe Char -> String -> String -> Bool -> Parser (Specified Bool)
switchSpecifiedBoth enableName disableName mShort desc disableDesc def =
    flag' (Explicit True) (long enableName <> maybe mempty short mShort <> help desc)
        <|> flag' (Explicit False) (long disableName <> help disableDesc)
        <|> pure (Default def)

toggleSpecified :: String -> String -> String -> Bool -> Parser (Specified Bool)
toggleSpecified enableName disableName description def =
    flag' (Explicit True) (long enableName <> help ("Enable " ++ description))
        <|> flag' (Explicit False) (long disableName <> help ("Disable " ++ description))
        <|> pure (Default def)

statementOrderParser :: Parser (Specified StatementSearchPolicy)
statementOrderParser =
    option
        (Explicit <$> eitherReader (configReader parseStatementOrder))
        ( long "statement-order"
            <> metavar "ORDER"
            <> help
                "Statement search order: bisect (default for full), ranked (default otherwise), byte-weighted, complement-first, or subset-first"
            <> completeWith
                ["ranked", "byte-weighted", "complement-first", "subset-first", "bisect"]
        )
        <|> pure (rawStatementOrder defaultRawOptions)

strategyParser :: Parser (Specified ReductionStrategy)
strategyParser =
    option
        (Explicit <$> eitherReader (configReader parseStrategy))
        ( long "strategy"
            <> metavar "STRATEGY"
            <> help "Default: full. See --list-strategies."
            <> completeWith ["full", "ddmin-only", "audit-only", "exact"]
        )
        <|> pure (rawStrategy defaultRawOptions)

columnModeParser :: Parser (Specified ColumnMode)
columnModeParser =
    option
        (Explicit <$> eitherReader (configReader parseColumnMode))
        ( long "column-mode"
            <> metavar "MODE"
            <> help "off (default). Atomic bundles need --intra-statement."
            <> completeWith ["off", "atomic"]
        )
        <|> pure (rawColumnMode defaultRawOptions)

parseJobs :: String -> Either String Int
parseJobs s = case reads s of
    [(n, "")]
        | n >= (1 :: Integer)
        , n <= toInteger (maxBound :: Int) ->
            Right (fromInteger n)
    _ -> Left "Expected a positive --jobs value"

versionOption :: Parser (a -> a)
versionOption =
    infoOption
        ("Occam v" ++ Occam.version)
        ( long "version"
            <> short 'v'
            <> help "Show version information"
        )

-- | Top-level CLI 'ParserInfo' including help banner, version flag, and action parser.
optsInfo :: ParserInfo Action
optsInfo =
    info (actionParser <**> versionOption <**> helper) fullDesc

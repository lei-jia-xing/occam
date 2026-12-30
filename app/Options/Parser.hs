-- | @optparse-applicative@ command-line option parser and shell-completion definitions.
module Options.Parser (
    actionParser,
    optsInfo,
    usage,
    quickHelp,
    rawOptionsParser,
) where

import Completion (parseShellType, supportedShells)
import Control.Applicative (many, (<|>))
import Data.Text qualified as T
import Occam qualified

import Occam.Parser (dialectName)
import Occam.Reducer (ConfigError (..), StatementSearchPolicy, configErrorMessage)
import Options (
    Action (..),
    DumpDepsMode,
    ImpactFormat,
    LintFormat,
    RawOptions (..),
    ReductionStrategy (..),
    SliceDirection,
    Specified (..),
    defaultRawOptions,
    getSpecified,
    parseColorMode,
    parseDumpDepsMode,
    parseImpactFormat,
    parseLintFormat,
    parseLogFormat,
    parseLogLevel,
    parseSQLDialectConfig,
    parseScope,
    parseSliceDirection,
    parseStatementOrder,
    parseStrategy,
 )
import Options.Applicative (
    Mod,
    OptionFields,
    ParseError (ShowHelpText),
    Parser,
    ParserInfo,
    ReadM,
    abortOption,
    action,
    auto,
    completeWith,
    eitherReader,
    failureCode,
    flag',
    fullDesc,
    help,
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

-- | Adapt a 'ConfigError'-returning parser to optparse-applicative's 'String'-based reader.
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

-- | One explicit scope overrides both JSON settings; omission leaves the profile intact.
rawOptionsParser :: Parser RawOptions
rawOptionsParser = baseOptionsParser <**> scopeParser

baseOptionsParser :: Parser RawOptions
baseOptionsParser =
    RawOptions
        <$> strArgument
            ( metavar "INPUT.sql"
                <> help "Input SQL file, directory (with --lint/--impact/--slice), or '-' for stdin"
                <> action "file"
            )
        <*> many
            ( strArgument
                ( metavar "INPUT.sql..."
                    <> help "Additional ordered SQL files or directories (with --lint, --impact or --slice)"
                    <> action "file"
                )
            )
        <*> optional
            ( strOption
                ( long "oracle"
                    <> short 'c'
                    <> metavar "COMMAND"
                    <> help "Run a non-blank command with SQL on stdin. Exit 0 accepts."
                )
            )
        <*> optional
            ( strOption
                ( long "out"
                    <> short 'o'
                    <> metavar "PATH"
                    <> help "Write SQL or a report to PATH, or '-' for stdout (default)"
                    <> action "file"
                )
            )
        <*> switchSpecifiedBoth
            "result-oracle"
            "no-result-oracle"
            Nothing
            "Keep the last result set on this input (SQLite or DuckDB)"
            "Disable the result oracle"
            (getSpecified (rawResultOracle defaultRawOptions))
        <*> switchSpecifiedBoth
            "in-place"
            "no-in-place"
            (Just 'i')
            "Replace changed input only after final validation. Keep the original in .bak."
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
                    <> help "Run a non-blank command before each oracle execution"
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
        <*> pure (rawIntraStatement defaultRawOptions)
        <*> statementOrderParser
        <*> toggleSpecified
            "ast-batching"
            "no-ast-batching"
            "independent AST edit batching (default: off; requires syntax or syntax+columns scope)"
            (getSpecified (rawAstBatching defaultRawOptions))
        <*> pure (rawColumnMode defaultRawOptions)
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
            ( long "anonymize"
                <> help
                    "Try oracle-verified renaming after reduction. Review remaining values and comments before sharing."
            )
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
        <*> sliceDirectionParser
        <*> many
            ( strOption
                ( long "line"
                    <> metavar "LINE|FILE:LINE"
                    <> help "With --slice, select the statement covering one-based LINE or FILE:LINE (repeatable)"
                )
            )
        <*> many
            ( strOption
                ( long "object"
                    <> metavar "NAME"
                    <> help
                        "With --slice, select statements that act on NAME. Bare names match across schemas. Use --line for readers. Repeatable."
                )
            )
        <*> optional
            ( strOption
                ( long "explain-at"
                    <> metavar "LINE|FILE:LINE"
                    <> help "With --slice, explain actual retention of statements at this location instead of emitting SQL"
                )
            )
        <*> lintFormatParser
        <*> impactFormatParser
        <*> many
            ( strOption
                ( long "only"
                    <> metavar "FILE"
                    <> help
                        "With --lint, select findings in FILE; with --impact, select changes in FILE. Replay all inputs in order (repeatable)"
                    <> action "file"
                )
            )
        <*> switch
            ( long "warnings-as-errors"
                <> help "With --lint, exit 1 if the emitted report contains warnings"
            )
        <*> optional
            ( strOption
                ( long "root"
                    <> metavar "STATEMENT"
                    <> help "With --dump-deps, restrict the graph to this one-based backward-slice root"
                )
            )

-- | An explicit mode keeps the next word unambiguous, including before INPUT.sql.
dumpDepsParser :: Parser (Maybe DumpDepsMode)
dumpDepsParser =
    optional $
        option
            (eitherReader (configReader parseDumpDepsMode))
            ( long "dump-deps"
                <> metavar "reduced|full"
                <> help "Write Graphviz DOT without running SQL. Use reduced for reachability or full for every edge."
                <> completeWith ["reduced", "full"]
            )

sliceDirectionParser :: Parser (Maybe SliceDirection)
sliceDirectionParser =
    optional $
        option
            (eitherReader (configReader parseSliceDirection))
            ( long "slice"
                <> metavar "backward|forward"
                <> help "Emit exact-byte static SQL slice without running SQL; requires --object or --line."
                <> completeWith ["backward", "forward"]
            )

lintFormatParser :: Parser (Maybe LintFormat)
lintFormatParser =
    optional $
        option
            (eitherReader (configReader parseLintFormat))
            ( long "lint"
                <> metavar "text|json|sarif"
                <> help "Report static migration and dependency risks without running SQL (exit 1 on parse errors)."
                <> completeWith ["text", "json", "sarif"]
            )

impactFormatParser :: Parser (Maybe ImpactFormat)
impactFormatParser =
    optional $
        option
            (eitherReader (configReader parseImpactFormat))
            ( long "impact"
                <> metavar "text|json"
                <> help "Report modeled migration changes and downstream dependencies without running SQL"
                <> completeWith ["text", "json"]
            )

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

-- | These are cumulative permissions, not separate reduction strategies.
scopeParser :: Parser (RawOptions -> RawOptions)
scopeParser =
    option
        (eitherReader readScope)
        ( long "scope"
            <> metavar "LEVEL"
            <> help
                "statements (default), syntax (also rewrite statements, including the final SELECT), syntax+columns (also drop linked columns)"
            <> completeWith ["statements", "syntax", "syntax+columns"]
        )
        <|> pure id
    where
        readScope name = do
            (syntax, columns) <- either (Left . T.unpack . configErrorMessage) Right (parseScope name)
            pure (\opts -> opts {rawIntraStatement = Explicit syntax, rawColumnMode = Explicit columns})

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

-- | Keep the same invocation on the first line of the guide and on parse errors.
usage :: String
usage = "Usage: occam INPUT.sql -d DIALECT ACTION [OPTIONS]"

-- | A first run should fit on one screen. The parser owns the full reference.
quickHelp :: String
quickHelp =
    unlines
        [ usage
        , "Use - for stdin. Reduced SQL goes to stdout unless you choose a file."
        , "Reduce (choose one):"
        , "  --result-oracle       Keep last result set, not query text (SQLite/DuckDB)"
        , "  -c, --oracle COMMAND  Feed SQL to COMMAND on stdin; exit 0 keeps it"
        , ""
        , "Inspect instead (no SQL execution):"
        , "  --slice DIR           backward|forward via --object/--line; --explain-at LINE"
        , "  --lint FORMAT         Check syntax/DDL risks (text|json|sarif)"
        , "  --impact FORMAT       Review migration impact (text|json)"
        , "  --warnings-as-errors  With --lint, fail on warnings too"
        , "  --explain-slice 7:5   Why does statement 7 depend on 5? IDs start at 1"
        , "  --dump-deps reduced   Graphviz DOT; full keeps all edges, --root ID to slice"
        , ""
        , "Common options:"
        , "  -o, --out FILE        Write output to FILE"
        , "  -j, --jobs N          Concurrent oracle runs (default: 1)"
        , "  --timeout SECONDS     Per oracle run (default: 10)"
        , "  --budget SECONDS      Total time; exit 124 keeps the last checkpoint"
        , "  --scope LEVEL         statements (default), syntax, or syntax+columns"
        , "  --anonymize           Best-effort oracle-verified renaming; values may remain"
        , "Example: occam case.sql -d sqlite --result-oracle -o small.sql"
        , "See --list-dialects for dialects or --help-all for every option."
        ]

optsInfo :: ParserInfo Action
optsInfo =
    info
        (actionParser <**> versionOption <**> guide <**> reference)
        (fullDesc <> failureCode 2)
    where
        guide = infoOption quickHelp (short 'h' <> long "help" <> help "Show the quick guide")
        reference = abortOption (ShowHelpText Nothing) (long "help-all" <> help "Show all options")

{- | Dialect profiles: lexical rules, keywords, folding, declarative grammar, and semantics.

Upstream docs & tag-pinned sources (provenance only, zero runtime version axis):
- PostgreSQL 18 (REL_18_0, src/backend/parser/scan.l#L213,#L250,#L285,#L328,#L841,#L856): https://www.postgresql.org/docs/18/sql-syntax-lexical.html
- MySQL 8.4 (mysql-8.4.11, sql/sql_lex.cc#L1502,#L1912,#L1930): https://dev.mysql.com/doc/refman/8.4/en/language-structure.html
- MariaDB 11.4 (mariadb-11.4.13, sql/sql_lex.cc#L2094,#L2397,#L2413): https://mariadb.com/kb/en/sql-language-structure/
- SQLite 3.53 (version-3.53.3, src/tokenize.c#L33,#L38,#L289,#L321,#L499,#L509,#L552): https://www.sqlite.org/lang_expr.html
- DuckDB 1.5 (v1.5.5, src/parser/parser.cpp#L31,#L46,#L221): https://duckdb.org/docs/1.5/sql/dialect/keywords_and_identifiers
- ClickHouse 26.8 (v26.8.7.19-lts, src/Parsers/Lexer.cpp#L127,#L263,#L265,#L295,#L454): https://clickhouse.com/docs/reference/syntax.md
-}
module Occam.Parser.Dialect (
    CaseFolding (..),
    applyCaseFolding,
    LexicalProfile (..),
    NumericLexing (..),
    IdentifierProfile (..),
    NamespaceRule (..),
    IndexScopeRule (..),
    TriggerScopeRule (..),
    PragmaForeignKeyPolicy (..),
    ProjectionProfile (..),
    EditProfile (..),
    SemanticsProfile (..),
    DialectProfile (..),
    allDialectProfiles,
    dialectProfile,
    lookupDialectByName,
    postgresqlProfile,
    mysqlProfile,
    mariadbProfile,
    sqliteProfile,
    duckdbProfile,
    clickhouseProfile,
) where

import Data.Char (isAsciiUpper)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Occam.Core.Semantics (BeginPolicy (..), SavepointReleasePolicy (..), ViewSourceBinding (..))
import Occam.Frontend.Parser.Dialect.ClickHouse (clickhouseGrammar)
import Occam.Frontend.Parser.Dialect.DuckDB (duckdbGrammar)
import Occam.Frontend.Parser.Dialect.MariaDB (mariadbGrammar)
import Occam.Frontend.Parser.Dialect.MySQL (mysqlGrammar)
import Occam.Frontend.Parser.Dialect.PostgreSQL (postgresqlGrammar)
import Occam.Frontend.Parser.Dialect.SQLite (sqliteGrammar)
import Occam.Parser.Grammar (GrammarProfile)
import Occam.Parser.Types (SQLDialect (..), dialectName)

-- | Identifier case-folding transformation applied per dialect and quote status.
data CaseFolding
    = FoldLower
    | FoldAsciiLower
    | FoldPreserve
    deriving (Eq, Ord, Show)

-- | Apply a dialect's identifier folding.
applyCaseFolding :: CaseFolding -> Text -> Text
applyCaseFolding FoldLower = T.toLower
applyCaseFolding FoldAsciiLower = T.map toAsciiLower
    where
        toAsciiLower c
            | isAsciiUpper c = toEnum (fromEnum c + 32)
            | otherwise = c
applyCaseFolding FoldPreserve = id

-- | Numeric token spellings; base prefixes and digit separators need not coincide.
data NumericLexing = StandardNumbers | SQLiteNumbers | DuckDBNumbers
    deriving (Eq, Show)

-- | Dialect-specific lexical rules used by the pure-Haskell lexer and splitter.
data LexicalProfile = LexicalProfile
    { lexBacktickQuotes :: !Bool
    , lexBracketQuotes :: !Bool
    , lexDollarQuoting :: !Bool
    , lexNestedBlockComments :: !Bool
    , lexHashComments :: !Bool
    , lexSlashSlashComments :: !Bool
    , lexSlashSlashDivision :: !Bool
    , lexNumericLiterals :: !NumericLexing
    , lexDashDashRequiresSpace :: !Bool
    , lexConditionalComments :: !Bool
    , lexMariaDBExecutableComments :: !Bool
    , lexEscapeStrings :: !Bool
    , lexHexStringPrefix :: !Bool
    , lexBitStringPrefix :: !Bool
    , lexNationalStringPrefix :: !Bool
    , lexUnicodeEscapes :: !Bool
    , lexBackslashEscapesInSingleQuote :: !Bool
    , lexDollarParameters :: !Bool
    , lexDollarNamedParameters :: !Bool
    , lexNamedParameters :: !Bool
    , lexNumberedQuestionParameters :: !Bool
    , lexQuestionOperators :: !Bool
    , lexUserVariables :: !Bool
    , lexDotColon :: !Bool
    , lexEqualsGreater :: !Bool
    , lexCompoundBlocks :: !Bool
    , lexDelimiterDirective :: !Bool
    }
    deriving (Eq, Show)

-- | Identifier normalization rules for unquoted and quoted spellings.
data IdentifierProfile = IdentifierProfile
    { identUnquotedFolding :: !CaseFolding
    , identQuotedFolding :: !CaseFolding
    , identSupportsLowerCaseTableNames :: !Bool
    , identMaxBytes :: !(Maybe Int)
    }
    deriving (Eq, Show)

-- | How @USE@ / @search_path@ modifies object resolution namespaces.
data NamespaceRule
    = NamespaceSearchPath
    | NamespaceOneLevel
    | NamespaceTwoPartDuckDB
    | NamespaceNone
    deriving (Eq, Ord, Show)

-- | How unqualified index names are scoped in the catalog.
data IndexScopeRule
    = IndexSchemaScoped
    | IndexTableOwned
    deriving (Eq, Ord, Show)

-- | How unqualified trigger names are scoped in the catalog.
data TriggerScopeRule
    = TriggerSchemaScoped
    | TriggerTableScoped
    deriving (Eq, Ord, Show)

-- | How @PRAGMA@ foreign-key checks map into core session state.
data PragmaForeignKeyPolicy
    = PragmaForeignKeySessionChecks
    | PragmaForeignKeySqlite
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Session and catalog semantic rules for a dialect.
data SemanticsProfile = SemanticsProfile
    { semDefaultForeignKeyChecks :: !Bool
    , semForeignKeyActionsFireTriggers :: !Bool
    , semTableTransactional :: !(Bool -> Bool)
    , semSequenceTransactional :: !Bool
    , semImplicitDdlCommit :: !Bool
    , semBeginPolicy :: !BeginPolicy
    , semSavepointRelease :: !SavepointReleasePolicy
    , semTransactionsSupported :: !Bool
    , semPragmaForeignKeyPolicy :: !PragmaForeignKeyPolicy
    , semNamespaceRule :: !NamespaceRule
    , semIndexScope :: !IndexScopeRule
    , semTriggerScope :: !TriggerScopeRule
    , semDefaultTriggerForEachRow :: !Bool
    , semTempSchema :: !(Maybe Text)
    , semTempInNamespace :: !Bool
    , semPermViewIgnoresTemp :: !Bool
    , semViewSourceBinding :: !ViewSourceBinding
    }

-- | How @*@, qualified stars, and join sources are expanded into output columns.
data ProjectionProfile = ProjectionProfile
    { projNestedQualifiedStarComposite :: !Bool
    -- ^ A qualified star nested in an expression makes the projection composite.
    , projQualifiedStarValueComposite :: !Bool
    -- ^ A qualified star used as a value is composite, not a plain projection star.
    , projAliasedSourceRenamesStar :: !Bool
    -- ^ An alias with a column list renames the star's output columns.
    , projParenAliasedSourceComposite :: !Bool
    -- ^ A parenthesized source with an alias is composite.
    , projJoinOutputKeepsNatural :: !Bool
    -- ^ A join output table keeps the natural-join constraint.
    , projArrayJoinKeepsNatural :: !Bool
    -- ^ An array join keeps the natural-join constraint.
    }
    deriving (Eq, Show)

-- | Projection behavior shared by dialects with no special star or join rules.
defaultProjectionProfile :: ProjectionProfile
defaultProjectionProfile =
    ProjectionProfile
        { projNestedQualifiedStarComposite = False
        , projQualifiedStarValueComposite = False
        , projAliasedSourceRenamesStar = False
        , projParenAliasedSourceComposite = False
        , projJoinOutputKeepsNatural = False
        , projArrayJoinKeepsNatural = False
        }

-- | Dialect-specific safeguards for intra-statement edit generation.
data EditProfile = EditProfile
    { editFetchIsBarrier :: !Bool
    -- ^ FETCH or ROW OFFSET makes this query unsafe to promote or unwrap.
    , editSettingsBindParameters :: !Bool
    -- ^ SETTINGS can supply @param_*@ bindings used by the query body.
    , editPositionalJoinProtectsAuxiliary :: !Bool
    -- ^ A positional join protects WITH and SETTINGS spans from edits.
    , editOrderAllBlocksListEdits :: !Bool
    -- ^ Keep the ORDER BY list intact when a bare @ALL@ item is present.
    , editCompoundTailNeedsSelect :: !Bool
    -- ^ The compound-query tail requires a SELECT, not VALUES, as last operand.
    , editTableFunctionEqArgIsNamed :: !Bool
    -- ^ @name = value@ arguments of table functions are named arguments.
    , editTypedParamFieldAccessAtomic :: !Bool
    -- ^ A parenthesized typed parameter must stay intact before @.N@ access.
    , editDoubleQuotedNameIsString :: !Bool
    -- ^ Double-quoted names are string literals, not identifiers.
    , editRawTriggerBody :: !Bool
    -- ^ Trigger bodies are opaque SQL reparsed by the SQLite trigger reader.
    , editUpdateAssignmentTokenBoundary :: !Bool
    -- ^ Assignment deletions need token separation at the UPDATE tail.
    }
    deriving (Eq, Show)

-- | Edit behavior shared by dialects without special edit safeguards.
defaultEditProfile :: EditProfile
defaultEditProfile =
    EditProfile
        { editFetchIsBarrier = False
        , editSettingsBindParameters = False
        , editPositionalJoinProtectsAuxiliary = False
        , editOrderAllBlocksListEdits = False
        , editCompoundTailNeedsSelect = False
        , editTableFunctionEqArgIsNamed = False
        , editTypedParamFieldAccessAtomic = False
        , editDoubleQuotedNameIsString = False
        , editRawTriggerBody = False
        , editUpdateAssignmentTokenBoundary = False
        }

-- | Complete capability specification for a concrete SQL dialect.
data DialectProfile = DialectProfile
    { dialectId :: !SQLDialect
    , dialectCanonicalName :: !Text
    , dialectCliAliases :: ![Text]
    , dialectLexical :: !LexicalProfile
    , dialectIdentifiers :: !IdentifierProfile
    , dialectKeywords :: !(Set Text)
    , dialectGrammar :: !GrammarProfile
    , dialectSemantics :: !SemanticsProfile
    , dialectProjection :: !ProjectionProfile
    , dialectEdit :: !EditProfile
    }

-- | Profiles in `--list-dialects` order.
allDialectProfiles :: [DialectProfile]
allDialectProfiles =
    [ postgresqlProfile
    , mysqlProfile
    , mariadbProfile
    , sqliteProfile
    , duckdbProfile
    , clickhouseProfile
    ]

-- | Total lookup for the six supported dialects.
dialectProfile :: SQLDialect -> DialectProfile
dialectProfile PostgreSQL = postgresqlProfile
dialectProfile MySQL = mysqlProfile
dialectProfile MariaDB = mariadbProfile
dialectProfile SQLite = sqliteProfile
dialectProfile DuckDB = duckdbProfile
dialectProfile ClickHouse = clickhouseProfile

dialectAliasMap :: Map Text SQLDialect
dialectAliasMap =
    Map.fromList
        [ (T.toLower alias, dialectId p)
        | p <- allDialectProfiles
        , alias <- dialectCanonicalName p : dialectCliAliases p
        ]

-- | Resolve a canonical name or CLI alias (case-insensitive).
lookupDialectByName :: Text -> Maybe SQLDialect
lookupDialectByName raw = Map.lookup (T.toLower raw) dialectAliasMap

{- | PostgreSQL 18 profile.
Upstream doc: https://www.postgresql.org/docs/18/sql-syntax-lexical.html
Upstream source: REL_18_0 (src/backend/parser/scan.l#L213,#L250,#L285,#L328,#L841,#L856)
-}
postgresqlProfile :: DialectProfile
postgresqlProfile =
    DialectProfile
        { dialectId = PostgreSQL
        , dialectCanonicalName = dialectName PostgreSQL
        , dialectCliAliases = ["postgres"]
        , dialectLexical =
            LexicalProfile
                { lexBacktickQuotes = False
                , lexBracketQuotes = False
                , lexDollarQuoting = True
                , lexNestedBlockComments = True
                , lexHashComments = False
                , lexSlashSlashComments = False
                , lexSlashSlashDivision = False
                , lexNumericLiterals = StandardNumbers
                , lexDashDashRequiresSpace = False
                , lexConditionalComments = False
                , lexMariaDBExecutableComments = False
                , lexEscapeStrings = True
                , lexHexStringPrefix = True
                , lexBitStringPrefix = True
                , lexNationalStringPrefix = True
                , lexUnicodeEscapes = True
                , lexBackslashEscapesInSingleQuote = False
                , lexDollarParameters = True
                , lexDollarNamedParameters = False
                , lexNamedParameters = False
                , lexNumberedQuestionParameters = False
                , lexQuestionOperators = True
                , lexUserVariables = False
                , lexDotColon = False
                , lexEqualsGreater = True
                , lexCompoundBlocks = True
                , lexDelimiterDirective = False
                }
        , dialectIdentifiers =
            IdentifierProfile
                { -- PostgreSQL downcases the high-bit bytes only in single-byte
                  -- server encodings. UTF-8 SQL folds ASCII only.
                  identUnquotedFolding = FoldAsciiLower
                , identQuotedFolding = FoldPreserve
                , identSupportsLowerCaseTableNames = False
                , identMaxBytes = Just 63
                }
        , dialectKeywords =
            Set.fromList
                [ "ANALYZE"
                , "CONVERSION"
                , "COPY"
                , "ILIKE"
                , "INHERITS"
                , "LATERAL"
                , "MATERIALIZED"
                , "MERGE"
                , "ONLY"
                , "RETURNING"
                , "RULE"
                , "STATISTICS"
                , "VARIADIC"
                ]
        , dialectGrammar = postgresqlGrammar
        , dialectSemantics =
            SemanticsProfile
                { semDefaultForeignKeyChecks = True
                , semForeignKeyActionsFireTriggers = True
                , semTableTransactional = const True
                , semSequenceTransactional = False
                , semImplicitDdlCommit = False
                , semBeginPolicy = BeginWarn
                , semSavepointRelease = ReleaseSavepointSuffix
                , semTransactionsSupported = True
                , semPragmaForeignKeyPolicy = PragmaForeignKeySessionChecks
                , semNamespaceRule = NamespaceSearchPath
                , semIndexScope = IndexSchemaScoped
                , semTriggerScope = TriggerTableScoped
                , semDefaultTriggerForEachRow = False
                , semTempSchema = Just "pg_temp"
                , semTempInNamespace = False
                , semPermViewIgnoresTemp = False
                , semViewSourceBinding = BindViewRelations
                }
        , dialectProjection =
            defaultProjectionProfile
                { projNestedQualifiedStarComposite = True
                , projQualifiedStarValueComposite = True
                }
        , dialectEdit =
            defaultEditProfile
                { editUpdateAssignmentTokenBoundary = True
                }
        }

{- | Shared MySQL 8.4 / MariaDB 11.4 lexical configuration.
Upstream doc (MySQL 8.4): https://dev.mysql.com/doc/refman/8.4/en/language-structure.html
Upstream doc (MariaDB 11.4): https://mariadb.com/kb/en/sql-language-structure/
Upstream source: mysql-8.4.11 (sql/sql_lex.cc#L1502,#L1912,#L1930), mariadb-11.4.13 (sql/sql_lex.cc#L2094,#L2397,#L2413)
-}
mysqlSharedLexical :: LexicalProfile
mysqlSharedLexical =
    LexicalProfile
        { lexBacktickQuotes = True
        , lexBracketQuotes = False
        , lexDollarQuoting = False
        , lexNestedBlockComments = False
        , lexHashComments = True
        , lexSlashSlashComments = False
        , lexSlashSlashDivision = False
        , lexNumericLiterals = StandardNumbers
        , lexDashDashRequiresSpace = True
        , lexConditionalComments = True
        , lexMariaDBExecutableComments = False
        , lexEscapeStrings = False
        , lexHexStringPrefix = True
        , lexBitStringPrefix = True
        , lexNationalStringPrefix = True
        , lexUnicodeEscapes = False
        , lexBackslashEscapesInSingleQuote = True
        , lexDollarParameters = False
        , lexDollarNamedParameters = False
        , lexNamedParameters = False
        , lexNumberedQuestionParameters = False
        , lexQuestionOperators = False
        , lexUserVariables = True
        , lexDotColon = False
        , lexEqualsGreater = False
        , lexCompoundBlocks = True
        , lexDelimiterDirective = True
        }

mysqlSharedSemantics :: SemanticsProfile
mysqlSharedSemantics =
    SemanticsProfile
        { semDefaultForeignKeyChecks = True
        , semForeignKeyActionsFireTriggers = False
        , semTableTransactional = not
        , semSequenceTransactional = False
        , semImplicitDdlCommit = True
        , semBeginPolicy = BeginCommitActive
        , -- https://dev.mysql.com/doc/refman/8.4/en/savepoint.html
          -- https://mariadb.com/docs/server/reference/sql-statements/transactions/savepoint
          semSavepointRelease = ReleaseNamedSavepoint
        , semTransactionsSupported = True
        , semPragmaForeignKeyPolicy = PragmaForeignKeySessionChecks
        , semNamespaceRule = NamespaceOneLevel
        , semIndexScope = IndexTableOwned
        , semTriggerScope = TriggerSchemaScoped
        , semDefaultTriggerForEachRow = True
        , semTempSchema = Nothing
        , semTempInNamespace = True
        , semPermViewIgnoresTemp = False
        , semViewSourceBinding = KeepViewNames
        }

{- | MySQL 8.4 profile.
Upstream doc: https://dev.mysql.com/doc/refman/8.4/en/sql-statements.html
Upstream source: mysql-8.4.11 (sql/sql_yacc.yy#L2403)
-}
mysqlProfile :: DialectProfile
mysqlProfile =
    DialectProfile
        { dialectId = MySQL
        , dialectCanonicalName = dialectName MySQL
        , dialectCliAliases = []
        , dialectLexical = mysqlSharedLexical
        , dialectIdentifiers =
            IdentifierProfile
                { identUnquotedFolding = FoldLower
                , identQuotedFolding = FoldLower
                , identSupportsLowerCaseTableNames = True
                , identMaxBytes = Nothing
                }
        , dialectKeywords =
            Set.fromList
                [ "ALGORITHM"
                , "CHANGE"
                , "DUPLICATE"
                , "ENGINE"
                , "FLUSH"
                , "FULLTEXT"
                , "LOCK"
                , "MODIFY"
                , "OPTIMIZE"
                , "PREPARE"
                , "UNLOCK"
                , "XOR"
                ]
        , dialectGrammar = mysqlGrammar
        , dialectSemantics = mysqlSharedSemantics
        , dialectProjection = defaultProjectionProfile
        , dialectEdit =
            defaultEditProfile
                { editDoubleQuotedNameIsString = True
                }
        }

{- | MariaDB 11.4 profile.
Upstream doc: https://mariadb.com/kb/en/sql-statements/
Upstream source: mariadb-11.4.13 (sql/sql_yacc.yy#L18347)
-}
mariadbProfile :: DialectProfile
mariadbProfile =
    DialectProfile
        { dialectId = MariaDB
        , dialectCanonicalName = dialectName MariaDB
        , dialectCliAliases = []
        , dialectLexical = mysqlSharedLexical {lexMariaDBExecutableComments = True}
        , dialectIdentifiers =
            IdentifierProfile
                { identUnquotedFolding = FoldLower
                , identQuotedFolding = FoldLower
                , identSupportsLowerCaseTableNames = True
                , identMaxBytes = Nothing
                }
        , dialectKeywords =
            Set.union
                (dialectKeywords mysqlProfile)
                (Set.fromList ["RETURNING", "SEQUENCE"])
        , dialectGrammar = mariadbGrammar
        , dialectSemantics = mysqlSharedSemantics
        , dialectProjection = defaultProjectionProfile
        , dialectEdit =
            defaultEditProfile
                { editDoubleQuotedNameIsString = True
                }
        }

{- | SQLite 3.53 profile.
Upstream doc: https://www.sqlite.org/lang_expr.html
Upstream source: version-3.53.3 (src/tokenize.c#L33,#L38,#L289,#L321,#L499,#L509,#L552)
-}
sqliteProfile :: DialectProfile
sqliteProfile =
    DialectProfile
        { dialectId = SQLite
        , dialectCanonicalName = dialectName SQLite
        , dialectCliAliases = []
        , dialectLexical =
            LexicalProfile
                { lexBacktickQuotes = True
                , lexBracketQuotes = True
                , lexDollarQuoting = False
                , lexNestedBlockComments = False
                , lexHashComments = False
                , lexSlashSlashComments = False
                , lexSlashSlashDivision = False
                , lexNumericLiterals = SQLiteNumbers
                , lexDashDashRequiresSpace = False
                , lexConditionalComments = False
                , lexMariaDBExecutableComments = False
                , lexEscapeStrings = False
                , lexHexStringPrefix = True
                , lexBitStringPrefix = False
                , lexNationalStringPrefix = False
                , lexUnicodeEscapes = False
                , lexBackslashEscapesInSingleQuote = False
                , lexDollarParameters = True
                , lexDollarNamedParameters = True
                , lexNamedParameters = True
                , lexNumberedQuestionParameters = True
                , lexQuestionOperators = False
                , lexUserVariables = False
                , lexDotColon = False
                , lexEqualsGreater = False
                , lexCompoundBlocks = True
                , lexDelimiterDirective = False
                }
        , dialectIdentifiers =
            IdentifierProfile
                { identUnquotedFolding = FoldAsciiLower
                , identQuotedFolding = FoldAsciiLower
                , identSupportsLowerCaseTableNames = False
                , identMaxBytes = Nothing
                }
        , dialectKeywords =
            Set.fromList
                [ "ATTACH"
                , "AUTOINCREMENT"
                , "CONFLICT"
                , "DETACH"
                , "GLOB"
                , "INDEXED"
                , "PRAGMA"
                , "REINDEX"
                , "RETURNING"
                , "VACUUM"
                , "VIRTUAL"
                ]
        , dialectGrammar = sqliteGrammar
        , dialectSemantics =
            SemanticsProfile
                { semDefaultForeignKeyChecks = False
                , semForeignKeyActionsFireTriggers = True
                , semTableTransactional = const True
                , semSequenceTransactional = False
                , semImplicitDdlCommit = False
                , semBeginPolicy = BeginError
                , semSavepointRelease = ReleaseSavepointSuffix
                , semTransactionsSupported = True
                , semPragmaForeignKeyPolicy = PragmaForeignKeySqlite
                , semNamespaceRule = NamespaceNone
                , semIndexScope = IndexSchemaScoped
                , semTriggerScope = TriggerSchemaScoped
                , semDefaultTriggerForEachRow = True
                , semTempSchema = Just "temp"
                , semTempInNamespace = False
                , semPermViewIgnoresTemp = True
                , semViewSourceBinding = RewriteViewNames
                }
        , dialectProjection = defaultProjectionProfile
        , dialectEdit =
            defaultEditProfile
                { editCompoundTailNeedsSelect = True
                , editRawTriggerBody = True
                }
        }

{- | DuckDB 1.5 profile.
Upstream doc: https://duckdb.org/docs/1.5/sql/dialect/keywords_and_identifiers
Upstream source: v1.5.5 (src/parser/parser.cpp#L31,#L46,#L221)
-}
duckdbProfile :: DialectProfile
duckdbProfile =
    DialectProfile
        { dialectId = DuckDB
        , dialectCanonicalName = dialectName DuckDB
        , dialectCliAliases = []
        , dialectLexical =
            LexicalProfile
                { lexBacktickQuotes = False
                , lexBracketQuotes = False
                , lexDollarQuoting = True
                , lexNestedBlockComments = True
                , lexHashComments = False
                , lexSlashSlashComments = False
                , lexSlashSlashDivision = True
                , lexNumericLiterals = DuckDBNumbers
                , lexDashDashRequiresSpace = False
                , lexConditionalComments = False
                , lexMariaDBExecutableComments = False
                , lexEscapeStrings = True
                , lexHexStringPrefix = True
                , lexBitStringPrefix = True
                , lexNationalStringPrefix = True
                , lexUnicodeEscapes = False
                , lexBackslashEscapesInSingleQuote = False
                , lexDollarParameters = True
                , lexDollarNamedParameters = True
                , lexNamedParameters = False
                , lexNumberedQuestionParameters = False
                , lexQuestionOperators = False
                , lexUserVariables = False
                , lexDotColon = False
                , lexEqualsGreater = True
                , lexCompoundBlocks = False
                , lexDelimiterDirective = False
                }
        , dialectIdentifiers =
            IdentifierProfile
                { identUnquotedFolding = FoldAsciiLower
                , identQuotedFolding = FoldAsciiLower
                , identSupportsLowerCaseTableNames = False
                , identMaxBytes = Nothing
                }
        , dialectKeywords =
            Set.fromList
                [ "ASOF"
                , "ATTACH"
                , "COPY"
                , "DETACH"
                , "EXCLUDE"
                , "MACRO"
                , "MERGE"
                , "PIVOT"
                , "PRAGMA"
                , "QUALIFY"
                , "RETURNING"
                , "UNPIVOT"
                ]
        , dialectGrammar = duckdbGrammar
        , dialectSemantics =
            SemanticsProfile
                { semDefaultForeignKeyChecks = True
                , semForeignKeyActionsFireTriggers = True
                , semTableTransactional = const True
                , semSequenceTransactional = False
                , semImplicitDdlCommit = False
                , semBeginPolicy = BeginError
                , semSavepointRelease = ReleaseSavepointSuffix
                , semTransactionsSupported = True
                , semPragmaForeignKeyPolicy = PragmaForeignKeySessionChecks
                , semNamespaceRule = NamespaceTwoPartDuckDB
                , semIndexScope = IndexSchemaScoped
                , semTriggerScope = TriggerSchemaScoped
                , semDefaultTriggerForEachRow = False
                , semTempSchema = Just "temp"
                , semTempInNamespace = False
                , semPermViewIgnoresTemp = False
                , semViewSourceBinding = KeepViewNames
                }
        , dialectProjection =
            defaultProjectionProfile
                { projAliasedSourceRenamesStar = True
                , projParenAliasedSourceComposite = True
                , projJoinOutputKeepsNatural = True
                , projArrayJoinKeepsNatural = True
                }
        , dialectEdit =
            defaultEditProfile
                { editTableFunctionEqArgIsNamed = True
                }
        }

{- | ClickHouse 26.8 LTS profile.
Upstream doc: https://clickhouse.com/docs/reference/syntax.md
Upstream source: v26.8.7.19-lts (src/Parsers/Lexer.cpp#L127,#L263,#L265,#L295,#L454)
-}
clickhouseProfile :: DialectProfile
clickhouseProfile =
    DialectProfile
        { dialectId = ClickHouse
        , dialectCanonicalName = dialectName ClickHouse
        , dialectCliAliases = []
        , dialectLexical =
            LexicalProfile
                { lexBacktickQuotes = True
                , lexBracketQuotes = False
                , lexDollarQuoting = True
                , lexNestedBlockComments = True
                , lexHashComments = False
                , lexSlashSlashComments = True
                , lexSlashSlashDivision = False
                , lexNumericLiterals = StandardNumbers
                , lexDashDashRequiresSpace = False
                , lexConditionalComments = False
                , lexMariaDBExecutableComments = False
                , lexEscapeStrings = False
                , lexHexStringPrefix = True
                , lexBitStringPrefix = True
                , lexNationalStringPrefix = False
                , lexUnicodeEscapes = False
                , lexBackslashEscapesInSingleQuote = True
                , lexDollarParameters = False
                , lexDollarNamedParameters = False
                , lexNamedParameters = False
                , lexNumberedQuestionParameters = False
                , lexQuestionOperators = False
                , lexUserVariables = False
                , lexDotColon = True
                , lexEqualsGreater = False
                , lexCompoundBlocks = False
                , lexDelimiterDirective = False
                }
        , dialectIdentifiers =
            IdentifierProfile
                { identUnquotedFolding = FoldPreserve
                , identQuotedFolding = FoldPreserve
                , identSupportsLowerCaseTableNames = False
                , identMaxBytes = Nothing
                }
        , dialectKeywords =
            Set.fromList
                [ "ARRAY"
                , "ATTACH"
                , "DETACH"
                , "ENGINE"
                , "FINAL"
                , "MATERIALIZED"
                , "OPTIMIZE"
                , "PREWHERE"
                , "SETTINGS"
                , "TTL"
                ]
        , dialectGrammar = clickhouseGrammar
        , dialectSemantics =
            SemanticsProfile
                { semDefaultForeignKeyChecks = True
                , semForeignKeyActionsFireTriggers = True
                , semTableTransactional = const False
                , semSequenceTransactional = False
                , semImplicitDdlCommit = False
                , semBeginPolicy = BeginWarn
                , semSavepointRelease = ReleaseSavepointSuffix
                , semTransactionsSupported = False
                , semPragmaForeignKeyPolicy = PragmaForeignKeySessionChecks
                , semNamespaceRule = NamespaceOneLevel
                , semIndexScope = IndexSchemaScoped
                , semTriggerScope = TriggerSchemaScoped
                , semDefaultTriggerForEachRow = False
                , semTempSchema = Nothing
                , semTempInNamespace = False
                , semPermViewIgnoresTemp = False
                , semViewSourceBinding = KeepViewNames
                }
        , dialectProjection =
            defaultProjectionProfile
                { projJoinOutputKeepsNatural = True
                }
        , dialectEdit =
            defaultEditProfile
                { editFetchIsBarrier = True
                , editSettingsBindParameters = True
                , editPositionalJoinProtectsAuxiliary = True
                , editOrderAllBlocksListEdits = True
                , editTypedParamFieldAccessAtomic = True
                }
        }

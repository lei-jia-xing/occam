-- | Statement sum type and session/utility statement syntax nodes.
module Occam.Frontend.AST.Statement (
    Statement (..),
    NotifyStmt (..),
    CursorStmt (..),
    CursorDirection (..),
    CursorScroll (..),
    PragmaStmt (..),
    PragmaValue (..),
    SetStmt (..),
    SetScope (..),
    SetItem (..),
    SetTarget (..),
    SetConstraintsStmt (..),
    SetConstraintsTarget (..),
    SetConstraintsMode (..),
    ResetStmt (..),
    LockTablesStmt (..),
    LockTableItem (..),
    GrantStmt (..),
    TransactionStmt (..),
    TransactionCommand (..),
    TransactionCompletion (..),
    TransactionMode (..),
    ExplainStmt (..),
    ExplainOption (..),
    CopyStmt (..),
    CopySource (..),
    CopyDirection (..),
    CopyTarget (..),
    CopyOption (..),
    AnalyzeStmt (..),
    AnalyzeTable (..),
    VacuumStmt (..),
    AttachStmt (..),
    AttachAccessMode (..),
    DetachStmt (..),
    PrepareStmt (..),
    PrepareSource (..),
    ExecuteStmt (..),
    DeallocateStmt (..),
    TruncateTarget (..),
    TruncateStmt (..),
    PivotStmt (..),
    OptimizeStmt (..),
    optimizePartitionExpr,
    OptimizeDeduplication (..),
    OptimizeSelector (..),
    OptimizeExpansion (..),
    OptimizeColumnSet (..),
    OptimizeExclusion (..),
    ShowStmt (..),
    ShowSubject (..),
    RefreshMaterializedViewStmt (..),
    CommentTargetKind (..),
    CommentStmt (..),
    DoStmt (..),
    CallStmt (..),
    ReindexKind (..),
    ReindexStmt (..),
    InstallStmt (..),
    DescribeTarget (..),
    DescribeStmt (..),
    ExchangeStmt (..),
    ExistsObjStmt (..),
) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Occam.Frontend.AST.DDL
import Occam.Frontend.AST.DML
import Occam.Frontend.AST.Expr
import Occam.Frontend.AST.Query
import Occam.Frontend.Span (Located (locValue))

-- ---------------------------------------------------------------------------
-- Statements
-- ---------------------------------------------------------------------------

-- | Parsed top-level statement, including client delimiter directives.
data Statement
    = StatementDelimiter !(Located ByteString)
    | StatementOpaqueExecutableComment
    | StatementOpaqueMySQLPipes
    | StatementMariaDBAnonymousBlock
    | StatementQuery !(Located Query)
    | StatementInsert !(Located InsertStmt)
    | StatementUpdate !(Located UpdateStmt)
    | StatementDelete !(Located DeleteStmt)
    | StatementDeleteHistory !(Located DeleteHistoryStmt)
    | StatementMerge !(Located MergeStmt)
    | StatementCreate !(Located CreateStmt)
    | StatementDrop !(Located DropStmt)
    | StatementAlter !(Located AlterStmt)
    | StatementPragma !(Located PragmaStmt)
    | StatementSet !(Located SetStmt)
    | StatementReset !(Located ResetStmt)
    | StatementLockTables !(Located LockTablesStmt)
    | StatementUnlockTables
    | StatementGrant !(Located GrantStmt)
    | StatementUse !(Located Name)
    | StatementTransaction !(Located TransactionStmt)
    | StatementExplain !(Located ExplainStmt)
    | StatementCopy !(Located CopyStmt)
    | StatementAnalyze !(Located AnalyzeStmt)
    | StatementVacuum !(Located VacuumStmt)
    | StatementAttach !(Located AttachStmt)
    | StatementDetach !(Located DetachStmt)
    | StatementCursor !(Located CursorStmt)
    | StatementPrepare !(Located PrepareStmt)
    | StatementExecute !(Located ExecuteStmt)
    | StatementDeallocate !(Located DeallocateStmt)
    | StatementTruncate !(Located TruncateStmt)
    | StatementPivot !(Located PivotStmt)
    | StatementNotify !(Located NotifyStmt)
    | StatementRenameTable !(Located [(Located Name, Located Name)])
    | StatementOptimize !(Located OptimizeStmt)
    | StatementShow !(Located ShowStmt)
    | StatementRefreshMaterializedView !(Located RefreshMaterializedViewStmt)
    | StatementComment !(Located CommentStmt)
    | StatementDo !(Located DoStmt)
    | StatementCall !(Located CallStmt)
    | StatementReindex !(Located ReindexStmt)
    | StatementInstall !(Located InstallStmt)
    | StatementDescribe !(Located DescribeStmt)
    | StatementSystem !(Located OpaqueBody)
    | StatementExchange !(Located ExchangeStmt)
    | StatementExists !(Located ExistsObjStmt)
    deriving (Eq, Show)

-- | PostgreSQL named portal operation; the query is bound at declaration.
data CursorStmt
    = DeclareCursor !(Located NamePart) !CursorScroll !Bool !(Located Query)
    | FetchCursor !(Located NamePart) !CursorDirection
    | MoveCursor !(Located NamePart) !CursorDirection
    | CloseCursor !(Maybe (Located NamePart))
    deriving (Eq, Show)

-- | Omitting the clause leaves scrollability to the query plan.
data CursorScroll = CursorScrollDefault | CursorScrollAllowed | CursorScrollForbidden
    deriving (Eq, Show)

data CursorDirection
    = CursorNext
    | CursorPrior
    | CursorFirst
    | CursorLast
    | CursorAll
    | CursorForward !(Maybe ByteString)
    | CursorBackward !(Maybe ByteString)
    deriving (Eq, Show)

-- | PostgreSQL notification channel and optional payload expression.
data NotifyStmt = NotifyStmt
    { notifyChannel :: !(Located Name)
    , notifyPayload :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Session and utility statements
-- ---------------------------------------------------------------------------

-- | PRAGMA with an optional bare or expression value.
data PragmaStmt = PragmaStmt
    { pragmaName :: !(Located Name)
    , pragmaValue :: !(Maybe PragmaValue)
    }
    deriving (Eq, Show)

-- | PRAGMA value kept as a bare spelling or parsed expression.
data PragmaValue
    = PragmaBare !(Located ByteString)
    | PragmaValueExpr !(Located Expr)
    deriving (Eq, Show)

-- | SET with scope, targets, transaction modes, or constraint timing modes.
data SetStmt = SetStmt
    { setScope :: !SetScope
    , setItems :: ![Located SetItem]
    , setTransactionModes :: ![Located ByteString]
    , setConstraints :: !(Maybe (Located SetConstraintsStmt))
    }
    deriving (Eq, Show)

-- | Target of PostgreSQL @SET CONSTRAINTS@.
data SetConstraintsTarget
    = SetConstraintsAll
    | SetConstraintsNames ![Located Name]
    deriving (Eq, Ord, Show)

-- | Mode of PostgreSQL @SET CONSTRAINTS@.
data SetConstraintsMode
    = SetConstraintsDeferred
    | SetConstraintsImmediate
    deriving (Eq, Ord, Show)

-- | PostgreSQL @SET CONSTRAINTS { ALL | name [, ...] } { DEFERRED | IMMEDIATE }@.
data SetConstraintsStmt = SetConstraintsStmt
    { setConstraintsTarget :: !SetConstraintsTarget
    , setConstraintsMode :: !SetConstraintsMode
    }
    deriving (Eq, Ord, Show)

-- | Explicit session/local/global scope, or no scope keyword.
data SetScope
    = SetScopeSession
    | SetScopeLocal
    | SetScopeGlobal
    | SetScopeNone
    deriving (Eq, Ord, Show)

-- | One SET target and its value list.
data SetItem = SetItem
    { setItemTarget :: !SetTarget
    , setItemValue :: ![Located Expr]
    , setItemToSyntax :: !Bool
    }
    deriving (Eq, Show)

-- | SET/RESET target namespace: ordinary name, user/system variable, or special target.
data SetTarget
    = SetTargetName !(Located Name)
    | SetTargetUserVar !(Located ByteString)
    | SetTargetSysVar !(Located ByteString)
    | SetTargetSpecial !(Located ByteString)
    | SetTargetDuckVariable !(Located NamePart)
    deriving (Eq, Ord, Show)

-- | RESET configuration parameter, ROLE, SESSION AUTHORIZATION, or ALL.
data ResetStmt
    = ResetAll
    | ResetRole
    | ResetSessionAuthorization
    | ResetTarget !SetTarget
    deriving (Eq, Ord, Show)

-- | MySQL/MariaDB @LOCK TABLES@ statement.
newtype LockTablesStmt = LockTablesStmt
    { lockTablesItems :: [Located LockTableItem]
    }
    deriving (Eq, Ord, Show)

-- | One table entry in @LOCK TABLES@.
data LockTableItem = LockTableItem
    { lockTableName :: !(Located Name)
    , lockTableAlias :: !(Maybe (Located Alias))
    , lockTableType :: !(Located ByteString)
    }
    deriving (Eq, Ord, Show)

-- | @GRANT@ or @REVOKE@ privilege statement.
data GrantStmt = GrantStmt
    { grantIsRevoke :: !Bool
    , grantPrivileges :: ![Located ByteString]
    , grantObject :: !(Maybe (Located Name))
    , grantGrantees :: ![Located Name]
    }
    deriving (Eq, Ord, Show)

-- | Transaction control command with optional savepoint, modes, and completion.
data TransactionStmt = TransactionStmt
    { transactionCommand :: !TransactionCommand
    , transactionName :: !(Maybe (Located NamePart))
    , transactionModes :: ![TransactionMode]
    , transactionCompletion :: !TransactionCompletion
    }
    deriving (Eq, Ord, Show)

{- | The two independent completion modifiers. Nothing means omitted, not
an explicit NO; MySQL-family execution may consult the session default.
-}
data TransactionCompletion = TransactionCompletion
    { transactionChain :: !(Maybe (Located Bool))
    , transactionRelease :: !(Maybe (Located Bool))
    }
    deriving (Eq, Ord, Show)

-- | Transaction command normalized across BEGIN/START and COMMIT/END spellings.
data TransactionCommand
    = TransactionBegin
    | TransactionStart
    | TransactionCommit
    | TransactionRollback
    | TransactionRollbackTo
    | TransactionSavepoint
    | TransactionReleaseSavepoint
    | TransactionEnd
    deriving (Eq, Ord, Show)

-- | Transaction setting; unmodeled mode spelling is retained for conservative analysis.
data TransactionMode
    = TransactionReadOnly !Bool
    | TransactionBeginLock !ByteString
    | TransactionUnmodeledMode !ByteString
    deriving (Eq, Ord, Show)

-- | EXPLAIN options and the explained statement.
data ExplainStmt = ExplainStmt
    { explainOptions :: ![Located ExplainOption]
    , explainStatement :: !(Located Statement)
    }
    deriving (Eq, Show)

-- | EXPLAIN option name and optional source spelling of its value.
data ExplainOption = ExplainOption
    { explainOptionName :: !(Located ByteString)
    , explainOptionValue :: !(Maybe (Located ByteString))
    }
    deriving (Eq, Ord, Show)

-- | COPY source, direction, target, and options.
data CopyStmt = CopyStmt
    { copySource :: !CopySource
    , copyDirection :: !CopyDirection
    , copyTarget :: !CopyTarget
    , copyOptions :: ![Located CopyOption]
    }
    deriving (Eq, Show)

-- | COPY input relation with optional columns, or a query supplying output rows.
data CopySource
    = CopySourceTable !(Located Name) ![Located NamePart]
    | CopySourceQuery !(Located Query)
    deriving (Eq, Show)

-- | Direction of data flow relative to the COPY statement.
data CopyDirection
    = CopyFrom
    | CopyTo
    deriving (Eq, Ord, Show)

-- | COPY file, standard stream, or external program endpoint.
data CopyTarget
    = CopyFile !(Located Literal)
    | CopyStdin
    | CopyStdout
    | CopyProgram !(Located Literal)
    deriving (Eq, Ord, Show)

-- | COPY option name and optional raw value.
data CopyOption = CopyOption
    { copyOptionName :: !(Located ByteString)
    , copyOptionValue :: !(Maybe (Located ByteString))
    }
    deriving (Eq, Ord, Show)

-- | ANALYZE flags and table list.
data AnalyzeStmt = AnalyzeStmt
    { analyzeVerbose :: !Bool
    , analyzeTables :: ![Located AnalyzeTable]
    }
    deriving (Eq, Ord, Show)

-- | ANALYZE target relation and optional selected columns.
data AnalyzeTable = AnalyzeTable
    { analyzeTableName :: !(Located Name)
    , analyzeTableColumns :: ![Located NamePart]
    }
    deriving (Eq, Ord, Show)

-- | VACUUM flags, target, and SQLite @INTO@ target.
data VacuumStmt = VacuumStmt
    { vacuumFull :: !Bool
    , vacuumFreeze :: !Bool
    , vacuumVerbose :: !Bool
    , vacuumAnalyze :: !Bool
    , vacuumSchema :: !(Maybe (Located Name))
    , vacuumTable :: !(Maybe (Located Name))
    , vacuumColumns :: ![Located NamePart]
    , vacuumInto :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

data AttachAccessMode = AttachReadOnly deriving (Eq, Show)

-- | SQLite/DuckDB database attachment or ClickHouse object attachment.
data AttachStmt
    = AttachDatabase
        !(Located Expr)
        !(Maybe (Located NamePart))
        !Bool
        !(Maybe (Located AttachAccessMode))
    | AttachObject
        !(Located ByteString)
        !(Located Name)
        !Bool
    deriving (Eq, Show)

-- | SQLite/DuckDB database detachment or ClickHouse object detachment.
data DetachStmt
    = DetachDatabase !(Located Name) !Bool
    | DetachObject !(Located ByteString) !(Located Name) !Bool !Bool
    deriving (Eq, Ord, Show)

-- | PREPARE name, parameter types, and source.
data PrepareStmt = PrepareStmt
    { prepareName :: !(Located Name)
    , prepareParams :: ![Located TypeName]
    , prepareSource :: !PrepareSource
    }
    deriving (Eq, Show)

-- | Prepared statement body represented as a statement or a dialect expression.
data PrepareSource
    = PrepareStatement !(Located Statement)
    | PrepareExpression !(Located Expr)
    deriving (Eq, Show)

-- | EXECUTE prepared name and arguments.
data ExecuteStmt = ExecuteStmt
    { executeName :: !(Located Name)
    , executeArgs :: ![Located Expr]
    }
    deriving (Eq, Show)

-- | DEALLOCATE ALL or a named prepared statement.
data DeallocateStmt = DeallocateStmt
    { deallocateAll :: !Bool
    , deallocateName :: !(Maybe (Located Name))
    }
    deriving (Eq, Ord, Show)

-- | One relation target inside a @TRUNCATE@ statement.
data TruncateTarget = TruncateTarget
    { truncateTargetOnly :: !Bool
    , truncateTargetName :: !(Located Name)
    }
    deriving (Eq, Ord, Show)

-- | TRUNCATE targets and identity/behavior flags.
data TruncateStmt = TruncateStmt
    { truncateTargets :: ![Located TruncateTarget]
    , truncateRestartIdentity :: !(Maybe Bool)
    , truncateBehavior :: !(Maybe DropBehavior)
    }
    deriving (Eq, Ord, Show)

-- | ClickHouse/MySQL OPTIMIZE TABLE statement.
data OptimizeStmt = OptimizeStmt
    { optimizeTable :: !(Located Name)
    , optimizeOnCluster :: !(Maybe (Located NamePart))
    , optimizePartition :: !(Maybe (Located PartitionSelection))
    , optimizeFinal :: !Bool
    , optimizeDeduplicate :: !OptimizeDeduplication
    }
    deriving (Eq, Show)

optimizePartitionExpr :: OptimizeStmt -> Maybe (Located Expr)
optimizePartitionExpr opt = optimizePartition opt >>= partitionSelectionExpr . locValue

{- | Deduplication is distinct from a plain OPTIMIZE. A written BY must
contain at least one selector, but selector expansion is engine-dependent.
-}
data OptimizeDeduplication
    = OptimizeNoDeduplication
    | OptimizeDeduplicateAll
    | OptimizeDeduplicateBy !(Located (NonEmpty (Located OptimizeSelector)))
    deriving (Eq, Show)

-- | A column name or a set of storage columns, never an arbitrary SQL expression.
data OptimizeSelector
    = OptimizeColumn !(Located NamePart)
    | OptimizeExpandedColumns !OptimizeExpansion ![Located OptimizeExclusion]
    deriving (Eq, Show)

-- | ClickHouse wildcard and COLUMNS(...) selector sources.
data OptimizeExpansion = OptimizeStar | OptimizeColumns !OptimizeColumnSet
    deriving (Eq, Show)

-- | Named or regex-matched columns. Name lists retain written qualifiers.
data OptimizeColumnSet
    = OptimizeColumnNames !(NonEmpty (Located Name))
    | OptimizeColumnRegex !(Located Literal)
    deriving (Eq, Show)

-- | A written EXCEPT [STRICT] applied in the order it appears.
data OptimizeExclusion = OptimizeExclusion
    { optimizeExceptStrict :: !Bool
    , optimizeExceptColumns :: !OptimizeColumnSet
    }
    deriving (Eq, Show)

-- | MySQL-family diagnostics have their own COUNT(*) and LIMIT syntax.
data ShowSubject
    = ShowWords ![Located NamePart]
    | ShowMessages !(Located NamePart) !(Maybe (Located LimitClause))
    | ShowMessageCount !(Located NamePart)
    deriving (Eq, Show)

-- | SHOW subject and optional target, LIKE, and WHERE.
data ShowStmt = ShowStmt
    { showSubject :: !ShowSubject
    , showTarget :: !(Maybe (Located Name))
    , showLike :: !(Maybe (Located Expr))
    , showWhere :: !(Maybe (Located Expr))
    }
    deriving (Eq, Show)

-- | PostgreSQL @REFRESH MATERIALIZED VIEW [CONCURRENTLY] name [WITH [NO] DATA]@.
data RefreshMaterializedViewStmt = RefreshMaterializedViewStmt
    { refreshConcurrently :: !Bool
    , refreshName :: !(Located Name)
    , refreshWithData :: !Bool
    }
    deriving (Eq, Ord, Show)

-- | Object kind targeted by a @COMMENT ON@ statement.
data CommentTargetKind
    = CommentTable
    | CommentColumn
    | CommentView
    | CommentMaterializedView
    | CommentIndex
    | CommentSequence
    | CommentSchema
    | CommentDatabase
    | CommentType
    | CommentDomain
    | CommentStatistics
    | CommentTrigger
    | CommentPolicy
    | CommentRule
    | CommentConstraint
    | CommentFunction
    | CommentProcedure
    | CommentMacro
    | CommentOther
    deriving (Eq, Ord, Show)

-- | PostgreSQL / DuckDB @COMMENT ON <kind> target [ON table] IS 'text' | NULL@.
data CommentStmt = CommentStmt
    { commentTargetKind :: !CommentTargetKind
    , commentTarget :: !(Maybe (Located Name))
    , commentOnTable :: !(Maybe (Located Name))
    , commentText :: !(Maybe (Located Literal))
    }
    deriving (Eq, Ord, Show)

-- | PostgreSQL @DO [LANGUAGE lang] code@ or MySQL/MariaDB @DO expr [, ...]@.
data DoStmt
    = DoBlock !OpaqueBody
    | DoExprs ![Located Expr]
    deriving (Eq, Show)

-- | @CALL name ([args])@ or MySQL/MariaDB parenless @CALL name@.
data CallStmt = CallStmt
    { callTarget :: !(Located Name)
    , callArgs :: ![Located FunctionArg]
    }
    deriving (Eq, Show)

-- | Object kind targeted by @REINDEX@.
data ReindexKind
    = ReindexIndex
    | ReindexTable
    | ReindexSchema
    | ReindexDatabase
    | ReindexSystem
    | ReindexUnspecified
    deriving (Eq, Ord, Show)

-- | PostgreSQL / SQLite @REINDEX@ statement.
data ReindexStmt = ReindexStmt
    { reindexKind :: !ReindexKind
    , reindexConcurrently :: !Bool
    , reindexTarget :: !(Maybe (Located Name))
    }
    deriving (Eq, Ord, Show)

-- | DuckDB @[FORCE] INSTALL name [FROM repo]@ or @LOAD name@.
data InstallStmt = InstallStmt
    { installIsLoad :: !Bool
    , installForce :: !Bool
    , installName :: !(Located ByteString)
    , installFrom :: !(Maybe (Located ByteString))
    }
    deriving (Eq, Ord, Show)

-- | Target parsed after @DESCRIBE@ / @DESC@ / @SUMMARIZE@.
data DescribeTarget
    = DescribeRelation !(Located Name)
    | DescribeQuery !(Located Query)
    | DescribeTableFunction !(Located FunctionCall)
    deriving (Eq, Show)

-- | @DESCRIBE@ / @DESC@ / DuckDB @SUMMARIZE@ statement.
data DescribeStmt = DescribeStmt
    { describeIsSummarize :: !Bool
    , describeTarget :: !(Maybe DescribeTarget)
    }
    deriving (Eq, Show)

-- | ClickHouse @EXCHANGE TABLES|DICTIONARIES a AND b [ON CLUSTER c]@.
data ExchangeStmt = ExchangeStmt
    { exchangeIsDictionary :: !Bool
    , exchangeFirst :: !(Located Name)
    , exchangeSecond :: !(Located Name)
    }
    deriving (Eq, Ord, Show)

-- | ClickHouse @EXISTS [TEMPORARY] TABLE|VIEW|DICTIONARY|DATABASE name@.
data ExistsObjStmt = ExistsObjStmt
    { existsIsTemporary :: !Bool
    , existsKind :: !(Located ByteString)
    , existsTarget :: !(Located Name)
    }
    deriving (Eq, Ord, Show)

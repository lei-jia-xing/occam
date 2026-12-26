{- | Pure-Haskell semantic fact extraction from the frontend AST.

Re-exports 'statementSemantics' and 'emptySemanticFacts' backed by the
modular submodules under @Occam.Frontend.Semantics.*@.
-}
module Occam.Frontend.Semantics (
    statementSemantics,
    isRoutineDDL,
    emptySemanticFacts,
) where

import Data.ByteString qualified as BS
import Data.List (unsnoc)
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as V
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics (emptySemanticFacts)
import Occam.Core.Semantics qualified as Core
import Occam.Frontend.AST.DDL qualified as AST
import Occam.Frontend.AST.DML qualified as AST
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    nameFromAST,
    relationRef,
    unitSource,
    unwrapExplainAnalyze,
 )
import Occam.Frontend.Lexer (asciiUpperBS)
import Occam.Frontend.Lexer.Token (QuoteKind (QuoteUnicodeDouble), Token (TokWord), WordToken (..))
import Occam.Frontend.Semantics.Builtin (catalogSource)
import Occam.Frontend.Semantics.DDL (
    alterFacts,
    analyzeFacts,
    createDatabaseFacts,
    createDomainFacts,
    createIndexFacts,
    createMacroFacts,
    createPolicyFacts,
    createRuleFacts,
    createSchemaFacts,
    createSequenceFacts,
    createStatisticsFacts,
    createTableFacts,
    createTriggerFacts,
    createTypeFacts,
    createViewFacts,
    createVirtualTableFacts,
    dropFacts,
    implicitCommit,
    renameTableFacts,
 )
import Occam.Frontend.Semantics.DML (
    copyFacts,
    deleteFacts,
    deleteHistoryFacts,
    insertFacts,
    mergeFacts,
    truncateFacts,
    updateFacts,
    valuesMarkerSpans,
 )
import Occam.Frontend.Semantics.Facts (appendFactBarriers, appendFactOps, replaceFactBarriers)
import Occam.Frontend.Semantics.Nested (analyzeNested, mergeNested)
import Occam.Frontend.Semantics.Pure (createViewPopulation, decodeStringLiteral, dedupPreserve)
import Occam.Frontend.Semantics.Query (
    RelationUse (..),
    VisitorState (..),
    addUnmodeledBarriers,
    classifyQueryReadMode,
    isMySqlUserVarSelectInto,
    relIsCte,
    runAnalysisVisitor,
    selectIntoDefinition,
    visitorExactColumnRefs,
    visitorFieldCandidates,
    visitorReads,
    visitorReadsCatalog,
    visitorTypeNames,
 )
import Occam.Frontend.Semantics.Sequence (
    SequenceState (..),
    initialSequenceState,
    sequenceEffectsForStatement,
    tableDefaultSequenceBindings,
 )
import Occam.Frontend.Semantics.Session (
    pgCatalogSetConfigFacts,
    pragmaFacts,
    resetFacts,
    setFacts,
    transactionFacts,
    useFacts,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Dialect (DialectProfile (..), SemanticsProfile (..))
import Occam.Parser.Grammar (
    AttachDetachStyle (..),
    DmlGrammar (..),
    GrammarProfile (..),
    OptimizeStyle (..),
    UtilityGrammar (..),
    isSupported,
 )
import Occam.Parser.Types (SQLDialect (..))

{- | Extract 'Core.SemanticFacts' for a single parsed statement under @ctx@.

Respects @ctxSyntaxOnly@ (when @not (ctxColumnIR ctx)@, returns
'emptySemanticFacts') and unwraps @EXPLAIN ANALYZE@ recursively.
-}
statementSemantics :: AnalysisContext -> AST.Statement -> Core.SemanticFacts
statementSemantics _ AST.StatementOpaqueExecutableComment =
    emptySemanticFacts
        { Core.factBarriers =
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.ExecutableCommentBarrier
                (Just "unmodeled vendor executable comment")
            ]
        }
statementSemantics _ AST.StatementOpaqueMySQLPipes =
    emptySemanticFacts
        { Core.factBarriers =
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownMySQLPipesModeBarrier
                (Just "cannot determine the SQL mode of MySQL-family '||'")
            ]
        }
statementSemantics _ AST.StatementMariaDBAnonymousBlock =
    emptySemanticFacts
        { Core.factBarriers =
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.MariaDBAnonymousBlockBarrier
                (Just "unmodeled executable BEGIN NOT ATOMIC block")
            ]
        }
statementSemantics ctx rawStmt
    | ctxSyntaxOnly ctx && not (ctxColumnIR ctx) = emptySemanticFacts
    | ctxDialect ctx == PostgreSQL
    , V.any hasUndecodedIdentifierEscape (ctxUnitTokens ctx) =
        emptySemanticFacts
            { Core.factBarriers =
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownStatementBarrier
                    (Just "unmodeled PostgreSQL Unicode identifier escape")
                ]
            }
    | otherwise = analyzeStatement ctx (unwrapExplainAnalyze rawStmt)

-- The lexer distinguishes U& identifiers from ordinary quoted names and
-- Unicode string literals. Do not record a catalog name from bytes the
-- backend must decode before it binds the identifier.
hasUndecodedIdentifierEscape :: Located Token -> Bool
hasUndecodedIdentifierEscape (L _ (TokWord word)) =
    wordQuote word == Just QuoteUnicodeDouble && BS.elem 92 (wordRaw word)
hasUndecodedIdentifierEscape _ = False

analyzeStatement :: AnalysisContext -> AST.Statement -> Core.SemanticFacts
analyzeStatement ctx stmt
    | Just setCfgFacts <- pgCatalogSetConfigFacts ctx stmt = setCfgFacts
    | otherwise =
        let grammar = dialectGrammar (ctxProfile ctx)
            isPlainExplain = case stmt of
                AST.StatementExplain _ -> True
                _ -> False
            schemaOnlyMatView = case stmt of
                AST.StatementCreate (L _ create)
                    | AST.CreateViewObject cv <- locValue (AST.createObject create) ->
                        createViewPopulation ctx cv == Just Core.ViewUnpopulated
                _ -> False
            macroDefinition = case stmt of
                AST.StatementCreate (L _ create)
                    | AST.CreateMacroObject _ <- locValue (AST.createObject create) -> ctxDialect ctx == DuckDB
                _ -> False
            macroMode = case stmt of
                AST.StatementCreate (L _ create)
                    | AST.CreateTableObject ct <- locValue (AST.createObject create)
                    , isJust (AST.createTableAs ct)
                    , AST.createTableWithData ct /= Just False ->
                        Core.ReadData
                    | AST.CreateViewObject cv <- locValue (AST.createObject create)
                    , AST.createViewMaterialized cv && not schemaOnlyMatView ->
                        Core.ReadData
                    | otherwise -> Core.ReadSchema
                -- SET DEFAULT binds the expression; ADD COLUMN may evaluate a
                -- default for old rows, so do not classify ALTER as a whole.
                AST.StatementAlter (L _ alt)
                    | [AST.AlterAlterColumn _ (AST.AlterSetDefault _)] <- map locValue (AST.alterActions alt) ->
                        Core.ReadSchema
                AST.StatementExplain _ -> Core.ReadSchema
                _ -> Core.ReadData
            mariaStoredView =
                ctxDialect ctx == MariaDB && case stmt of
                    AST.StatementCreate (L _ create)
                        | AST.CreateViewObject {} <- locValue (AST.createObject create) -> True
                    _ -> False
            duckStoredView =
                ctxDialect ctx == DuckDB && case stmt of
                    AST.StatementCreate (L _ create)
                        | AST.CreateViewObject cv <- locValue (AST.createObject create) ->
                            not (AST.createViewMaterialized cv)
                    _ -> False
            needSharedSeqs = case stmt of
                AST.StatementCreate _ -> schemaOnlyMatView || macroDefinition || mariaStoredView || duckStoredView
                AST.StatementExecute _ -> ctxDialect ctx == DuckDB
                AST.StatementQuery _ -> True
                AST.StatementPivot _ -> True
                AST.StatementInsert _ -> True
                AST.StatementUpdate _ -> True
                AST.StatementDelete _ -> True
                AST.StatementDeleteHistory _ -> True
                AST.StatementMerge _ -> True
                AST.StatementCopy _ -> True
                AST.StatementDo (L _ (AST.DoExprs _)) -> True
                AST.StatementDescribe (L _ desc) -> isJust (AST.describeTarget desc)
                AST.StatementCall _ -> True
                _ -> False
            seqIgnoredRoots = case stmt of
                AST.StatementInsert (L _ ins)
                    | ctxPureTableEnabled ctx
                    , isSupported (dmlOnDuplicateKey (gramDml grammar))
                    , Just assigns <- AST.insertOnDuplicate ins ->
                        valuesMarkerSpans assigns
                _ -> []
            mInitSeq = if needSharedSeqs then Just (initialSequenceState seqIgnoredRoots) else Nothing
            visitor = runAnalysisVisitor ctx (not isPlainExplain) [] [] mInitSeq stmt
            seqState = case vsSequences visitor of
                Just s -> s
                Nothing -> sequenceEffectsForStatement ctx stmt
            seqTransactional = semSequenceTransactional (dialectSemantics (ctxProfile ctx))
            seqOps
                | schemaOnlyMatView || macroDefinition || mariaStoredView || duckStoredView =
                    [ Core.ReadOp (Core.ReadFact s Core.ReadSchema [] False)
                    | s <-
                        dedupPreserve
                            (seqReads seqState ++ seqWrites seqState ++ seqMariaNext seqState ++ seqMariaPrevious seqState)
                    ]
                | otherwise =
                    [ Core.WriteSequenceOp (Core.SequenceWrite s seqTransactional)
                    | s <- seqWrites seqState
                    ]
                        ++ [ Core.ReadOp (Core.ReadFact s Core.ReadData [] False)
                           | s <- seqReads seqState
                           ]
                        ++ map Core.MayAdvancePgSequenceOp (dedupPreserve (seqPossiblePgAdvances seqState))
                        ++ [ Core.ReadOp (Core.ReadFact ref Core.ReadData [] False)
                           | ref <- dedupPreserve (seqPossiblePgObservers seqState)
                           ]
                        ++ map Core.AdvanceMariaSequenceOp (dedupPreserve (seqMariaNext seqState))
                        ++ map Core.ReadMariaSequencePreviousOp (dedupPreserve (seqMariaPrevious seqState))
            allowsDeferredCall = case stmt of
                AST.StatementCreate _ -> schemaOnlyMatView || macroDefinition
                AST.StatementExecute _ -> ctxDialect ctx == DuckDB
                AST.StatementQuery _ -> True
                AST.StatementPivot _ -> True
                AST.StatementInsert _ -> True
                AST.StatementUpdate _ -> True
                AST.StatementDelete _ -> True
                AST.StatementMerge _ -> True
                AST.StatementCopy _ -> True
                AST.StatementExplain _ -> True
                AST.StatementDo (L _ (AST.DoExprs _)) -> True
                AST.StatementDescribe (L _ desc) -> isJust (AST.describeTarget desc)
                _ -> False
            deferredFn = vsHasFunction visitor && not allowsDeferredCall
            fnBarriers =
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownStatementBarrier
                    (Just "unmodeled routine or deferred expression effects")
                | seqUnknown seqState
                    || deferredFn
                    || ( mariaStoredView
                            && not (null (seqWrites seqState ++ seqMariaNext seqState ++ seqMariaPrevious seqState))
                       )
                ]
            macroCalls = dedupPreserve (vsDuckMacroCalls visitor)
            objectBarriers =
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnsupportedExpressionBarrier
                    (Just "PostgreSQL object name cast")
                | vsObjectAliasCast visitor
                ]
            diagnosticsBarriers =
                [ Core.ScopedBarrier Core.GlobalScope Core.MariaDBRowCountBarrier Nothing
                | executesExpressions && vsMariaDBRowCount visitor
                ]
            selectIntoOutsideQuery =
                vsSelectIntoCount visitor > 0
                    && case stmt of
                        AST.StatementQuery _ -> False
                        AST.StatementExplain _ -> False
                        _ -> True
            selectIntoOutsideBarriers =
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownDMLBarrier
                    (Just "SELECT INTO outside a standalone query")
                | selectIntoOutsideQuery
                ]
            copyBarriers =
                [ Core.ScopedBarrier Core.GlobalScope Core.ExternalCopyToBarrier Nothing
                | vsCteCopyTo visitor && not isPlainExplain
                ]
            indexBarriers =
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownIndexBarrier
                    (Just "unmodeled SQLite index collation")
                | vsUnknownIndexCollation visitor
                ]
                    ++ [ Core.ScopedBarrier (Core.RelationScope target) Core.UnknownIndexBarrier (Just "INDEXED BY")
                       | target <- dedupPreserve (reverse (vsIndexHints visitor))
                       ]
            cteModifierBarriers =
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.MySQLTableAccessBarrier
                    (Just "modifiers on a CTE reference")
                | ctxDialect ctx == MariaDB
                , any (\r -> relIsCte r && relSpan r `elem` vsMySQLTableAccess visitor) (vsRelations visitor)
                ]
            -- Even a nested ROWS EXAMINED clause affects the statement's
            -- execution. Keep the input histories, including plan metadata.
            examineBarriers =
                [ Core.ScopedBarrier scope Core.MariaDBRowsExaminedBarrier Nothing
                | vsMariaDBRowsExamined visitor
                , not isPlainExplain
                , let refs = dedupPreserve (map Core.readSource (visitorReads visitor [] Core.ReadData))
                , scope <-
                    [Core.GlobalScope | vsUnmodeledTableSource visitor || not (null (vsUnmodeledRelationSpans visitor))]
                        ++ map Core.RelationScope refs
                ]
            txCommitEffs = [Core.TxCommit False | implicitCommit ctx stmt]
            baseFacts =
                Core.SemanticFacts
                    { Core.factOps =
                        [Core.RecordRoutineDDLOp | ctxDialect ctx `elem` [PostgreSQL, ClickHouse] && isRoutineDDL stmt]
                            ++ [ Core.ReadRoutineNamesOp
                               | ctxDialect ctx == ClickHouse && (isRoutineDDL stmt || vsHasFunction visitor)
                               ]
                            ++ map (Core.CallDuckMacroOp macroMode) macroCalls
                            ++ seqOps
                            ++ tableDefaultSequenceBindings ctx stmt
                            ++ [ Core.ReadPgRoutineBindingOp
                               | not (null (seqPossiblePgAdvances seqState) && null (seqPossiblePgObservers seqState))
                               ]
                    , Core.factSession = []
                    , Core.factPreTx = txCommitEffs
                    , Core.factPostTx = txCommitEffs
                    , Core.factBarriers =
                        fnBarriers
                            ++ objectBarriers
                            ++ diagnosticsBarriers
                            ++ selectIntoOutsideBarriers
                            ++ indexBarriers
                            ++ cteModifierBarriers
                            ++ copyBarriers
                            ++ examineBarriers
                    , Core.factReadsSessionConfig =
                        readsSessionConfig stmt || vsHasFunction visitor || vsSqliteLike visitor
                    , Core.factResult = statementResult (ctxDialect ctx) visitor stmt
                    , Core.factTxForbidden = txForbiddenCommand (ctxDialect ctx) stmt
                    , Core.factExactColumnRefs =
                        case exactColExcluded stmt of
                            Nothing -> []
                            Just excluded -> visitorExactColumnRefs visitor excluded (vsSelectAliases visitor)
                    }
            deferredSequences = schemaOnlyMatView && not (null (seqReads seqState) && null (seqWrites seqState))
            (factsWithBody, inertPragma) = dispatchStatement ctx visitor deferredSequences stmt baseFacts
            hasUnmodeledSession =
                not inertPragma
                    && any
                        ( \case
                            Core.SetVariable {} -> True
                            Core.ResetVariable {} -> True
                            Core.ResetAll {} -> True
                            _ -> False
                        )
                        (Core.factSession factsWithBody)
            sessionBarriers =
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownSessionEffectBarrier
                    (Just "unmodeled session variable effects")
                | hasUnmodeledSession
                ]
            userVarBarriers =
                [ Core.userVariableReadBarrier (Just varName)
                | varName <- vsUserVars visitor
                , not
                    (any (\b -> Core.barrierScope b == Core.UserVariableScope varName) (Core.factBarriers factsWithBody))
                ]
            unknownUserVarBarriers =
                [ Core.userVariableReadBarrier Nothing
                | vsUnknownUserVarRead visitor
                ]
            visitorTypeOps =
                [ Core.ReadTypeOp (Core.TypeRefOp nm Nothing Nothing False)
                | shouldEmitVisitorTypeOps stmt
                , nm <- visitorTypeNames visitor
                ]
            -- Views carry these candidates in their deferred source reads.
            fieldReads = case stmt of
                AST.StatementCreate (L _ create) | AST.CreateViewObject _ <- locValue (AST.createObject create) -> []
                _ -> map Core.ReadFieldOp (visitorFieldCandidates visitor [])
            -- A stored view/routine is not evaluated by CREATE; a CTAS is.
            executesExpressions = case stmt of
                AST.StatementCreate (L _ create)
                    | AST.CreateTableObject table <- locValue (AST.createObject create) ->
                        isJust (AST.createTableAs table)
                    | otherwise -> False
                AST.StatementAlter {} -> False
                _ -> not isPlainExplain
            connectionOps
                | ctxDialect ctx `notElem` [MySQL, MariaDB] || not executesExpressions = []
                | otherwise =
                    [Core.ReadMySQLWarningsOp | vsMySQLWarningCount visitor]
                        ++ [Core.ReadMariaDBRowCountOp | vsMariaDBRowCount visitor]
                        ++ [Core.ReadMariaDBFoundRowsOp | vsMariaDBFoundRows visitor]
                        ++ [Core.ReadMySQLLastInsertIdOp | vsReadsLastInsertId visitor]
                        ++ [Core.MaySetMySQLLastInsertIdOp | vsMaySetLastInsertId visitor || ctasMayAllocate]
                        ++ [ Core.MayAllocateMySQLLastInsertIdOp (Core.dataWriteTarget write)
                           | AST.StatementInsert {} <- [stmt]
                           , Core.WriteDataOp write <- Core.factOps factsWithBody
                           , Core.InsertWrite {} <- [Core.dataWriteKind write]
                           ]
            ctasMayAllocate =
                any
                    ( \case
                        Core.DefineTableOp table ->
                            Core.tableFromQuery table
                                && any ((== Core.AutoIncrementDefault) . Core.columnDefault) (Core.tableColumns table)
                        _ -> False
                    )
                    (Core.factOps factsWithBody)
            -- Unresolved (possibly shadowed) calls are only observers; they
            -- neither bind a sequence nor establish a write.
            cursorObserverOps =
                [ Core.ReadPossibleCursorSequenceEffectsOp
                | ctxDialect ctx == PostgreSQL
                , seqUnresolvedSequenceCall seqState || not (null (seqWrites seqState) && null (seqReads seqState))
                ]
            dedupedOps =
                connectionOps
                    ++ cursorObserverOps
                    ++ fieldReads
                    ++ catalogReadsAtBinding
                    ++ dedupSequenceWrites (Core.factOps factsWithBody)
                    ++ visitorTypeOps
            -- The catalog may also be observed at bind time (e.g. the output
            -- schema of a ClickHouse Merge view) or by an INSERT/CTAS source.
            catalogReadsAtBinding =
                [ Core.ReadCatalogOp
                | vsReadsLiveStorageCatalog visitor
                , Core.ReadCatalogOp `notElem` Core.factOps factsWithBody
                ]
            -- A view or trigger may read the catalog after later statements
            -- have changed it. The one-way edge for a direct query is not
            -- enough for these deferred reads.
            catalogBarriers = case stmt of
                AST.StatementQuery _ -> []
                _ ->
                    [ Core.ScopedBarrier Core.GlobalScope Core.UnknownRelationBarrier (Just "system catalog")
                    | vsReadsCatalogExpression visitor
                        || any
                            (\use -> not (relIsCte use) && maybe False (catalogSource (ctxDialect ctx)) (relName use))
                            (vsRelations visitor)
                    ]
            sqliteSequenceBarriers =
                [ Core.ScopedBarrier Core.GlobalScope Core.SQLiteSequenceAccessBarrier (Just "sqlite_sequence")
                | ctxDialect ctx == SQLite
                , any sqliteSequenceUse (vsRelations visitor) || any sqliteSequenceWrite dedupedOps
                ]
         in appendFactBarriers
                ( sessionBarriers
                    ++ userVarBarriers
                    ++ unknownUserVarBarriers
                    ++ catalogBarriers
                    ++ sqliteSequenceBarriers
                )
                factsWithBody {Core.factOps = dedupedOps}

-- RETURNING emits rows but does not by itself replace FOUND_ROWS().
-- A query inside a mutation can affect the count independently of its
-- RETURNING clause. Keep the DML status precise in either case.
statementResult :: SQLDialect -> VisitorState -> AST.Statement -> Core.StatementResult
statementResult dialect visitor stmt
    | dialect `notElem` [MySQL, MariaDB] = Core.UnknownResult
    | otherwise = case stmt of
        AST.StatementQuery _ | vsSelectIntoCount visitor == 0 -> Core.SelectResult
        AST.StatementShow (L _ s) | dialect == MySQL -> case AST.showSubject s of
            AST.ShowMessages {} -> Core.DiagnosticShow
            AST.ShowMessageCount {} -> Core.DiagnosticShow
            AST.ShowWords _ -> Core.UnknownResult
        AST.StatementInsert _ -> dml
        AST.StatementDelete _ -> dml
        AST.StatementUpdate _ -> dml
        AST.StatementDeleteHistory _ -> dml
        AST.StatementSet _ -> Core.StatementStatus
        AST.StatementDo _ -> Core.StatementStatus
        AST.StatementCreate (L _ create)
            | dialect == MySQL
            , AST.CreateTableObject {} <- locValue (AST.createObject create) ->
                Core.StatementStatus
        AST.StatementDrop (L _ dropStmt)
            | dialect == MySQL
            , AST.DropTable <- locValue (AST.dropObject dropStmt) ->
                Core.StatementStatus
        _ -> Core.UnknownResult
    where
        dml
            | dialect == MariaDB && vsHasQuery visitor = Core.DmlWithQuery
            | otherwise = Core.StatementStatus

-- SQLite maintains these rows implicitly for AUTOINCREMENT tables.
-- Explicit access can affect future table names and transaction rollback;
-- retain the replay chain instead of guessing a counter owner from predicates.
-- https://www.sqlite.org/autoinc.html
sqliteSequenceUse :: RelationUse -> Bool
sqliteSequenceUse use = not (relIsCte use) && maybe False isSqliteSequence (relName use)

sqliteSequenceWrite :: Core.CatalogOp -> Bool
sqliteSequenceWrite (Core.WriteDataOp write) = isSqliteSequence (Core.dataWriteTarget write)
sqliteSequenceWrite _ = False

isSqliteSequence :: Core.NameRef -> Bool
isSqliteSequence ref = case unsnoc (Core.nameParts (Core.nameRefName ref)) of
    Just (_, Core.Ident name) -> name == "sqlite_sequence"
    Nothing -> False

{- | Runtime tuning can affect statement execution, including the shape chosen
by a planner. Bare definitions without executed queries don't consume it.
-}
readsSessionConfig :: AST.Statement -> Bool
readsSessionConfig = \case
    AST.StatementSet _ -> False
    AST.StatementReset _ -> False
    AST.StatementUse _ -> False
    AST.StatementTransaction _ -> False
    AST.StatementDrop _ -> False
    AST.StatementPragma (L _ pragma) -> isNothing (AST.pragmaValue pragma)
    AST.StatementCreate (L _ create) -> case locValue (AST.createObject create) of
        AST.CreateTableObject table -> isJust (AST.createTableAs table)
        AST.CreateSchemaObject _ -> False
        AST.CreateDatabaseObject _ -> False
        _ -> True
    _ -> True

shouldEmitVisitorTypeOps :: AST.Statement -> Bool
shouldEmitVisitorTypeOps = \case
    AST.StatementCreate (L _ cr) -> case locValue (AST.createObject cr) of
        AST.CreateTableObject _ -> False
        AST.CreateDomainObject _ -> False
        AST.CreateTypeObject _ -> False
        AST.CreateStatisticsObject _ -> False
        _ -> True
    AST.StatementAlter (L _ al) -> AST.alterObject al == AST.AlterObjectView
    _ -> True

dedupSequenceWrites :: [Core.CatalogOp] -> [Core.CatalogOp]
dedupSequenceWrites = reverse . fst . foldl' step ([], Set.empty)
    where
        step (acc, seen) op@(Core.WriteSequenceOp sw) =
            let target = Core.sequenceWriteTarget sw
             in if Set.member target seen
                    then (acc, seen)
                    else (op : acc, Set.insert target seen)
        step (acc, seen) op = (op : acc, seen)

dispatchStatement ::
    AnalysisContext ->
    VisitorState ->
    Bool ->
    AST.Statement ->
    Core.SemanticFacts ->
    (Core.SemanticFacts, Bool)
dispatchStatement ctx visitor deferredSequences stmt baseFacts = case stmt of
    AST.StatementQuery (L _ query) ->
        (queryFacts ctx visitor query baseFacts, False)
    AST.StatementPivot (L _ piv) ->
        (pivotFacts analyzeStatement ctx visitor piv baseFacts, False)
    AST.StatementInsert (L sp ins) ->
        (insertFacts analyzeStatement ctx visitor sp ins baseFacts, False)
    AST.StatementUpdate (L sp upd) ->
        (updateFacts analyzeStatement ctx visitor sp upd baseFacts, False)
    AST.StatementDelete (L sp del) ->
        (deleteFacts analyzeStatement ctx visitor sp del baseFacts, False)
    AST.StatementDeleteHistory (L _ del) ->
        (deleteHistoryFacts ctx visitor del baseFacts, False)
    AST.StatementMerge (L sp m) ->
        (mergeFacts analyzeStatement ctx visitor sp m baseFacts, False)
    AST.StatementTruncate (L _ tr) ->
        (truncateFacts ctx tr baseFacts, False)
    AST.StatementCopy (L _ cp) ->
        (copyFacts analyzeStatement ctx visitor cp baseFacts, False)
    AST.StatementCreate (L _ cr) ->
        (createFacts ctx visitor deferredSequences cr baseFacts, False)
    AST.StatementDrop (L _ dr) ->
        (dropFacts ctx dr baseFacts, False)
    AST.StatementAlter (L _ alt) ->
        (alterFacts ctx visitor alt baseFacts, False)
    AST.StatementRenameTable (L _ renames) ->
        (renameTableFacts ctx renames baseFacts, False)
    AST.StatementAnalyze (L _ an) ->
        ( analyzeFacts
            ctx
            an
            (appendFactOps [Core.RecordSqliteStorageMutationOp | ctxDialect ctx == SQLite] baseFacts)
        , False
        )
    AST.StatementSet (L _ setStmt) ->
        ( setFacts
            analyzeStatement
            ctx
            visitor
            setStmt
            (observeChoice (any (isChoiceTarget . AST.setItemTarget . locValue) (AST.setItems setStmt)))
        , False
        )
    AST.StatementReset (L _ resetStmt) ->
        let changesChoice = case resetStmt of
                AST.ResetAll -> True
                AST.ResetTarget target -> isChoiceTarget target
                _ -> False
         in (resetFacts ctx resetStmt (observeChoice changesChoice), False)
    AST.StatementUse (L sp name) ->
        (useFacts ctx (L sp name) (observeChoice True), False)
    AST.StatementPragma (L _ pr) ->
        pragmaFacts ctx pr baseFacts
    AST.StatementCursor _ ->
        let barrier =
                Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownStatementBarrier
                    (Just "PostgreSQL deferred cursor operations")
         in (appendFactOps [Core.CursorHistoryOp] (appendFactBarriers [barrier] baseFacts), False)
    AST.StatementTransaction (L _ tx) ->
        (transactionFacts ctx tx baseFacts, False)
    AST.StatementExplain _ ->
        let readFacts = visitorReads visitor [] Core.ReadSchema
         in ( appendFactOps
                (map Core.ReadOp readFacts)
                (replaceFactBarriers (addUnmodeledBarriers visitor [] (Core.factBarriers baseFacts)) baseFacts)
            , False
            )
    AST.StatementOptimize (L _ opt)
        | let style = utilOptimizeStyle (gramUtility (dialectGrammar (ctxProfile ctx)))
        , style /= OptimizeUnsupported
        , L _ table <- AST.optimizeTable opt
        , length (AST.nameParts table) `elem` [1, 2]
        , Just target <- relationRef ctx table ->
            let inputs = Core.ReadFact target Core.ReadData [] False : visitorReads visitor [] Core.ReadData
                localDedup =
                    style == OptimizeClickHouse
                        && isNothing (AST.optimizeOnCluster opt)
                        && AST.optimizeDeduplicate opt /= AST.OptimizeNoDeduplication
                ops
                    | localDedup =
                        -- Retain the entire input (including survivor payloads)
                        -- and publish row removal to later reads through views.
                        [ Core.WriteDataOp
                            Core.DataWrite
                                { Core.dataWriteTarget = target
                                , Core.dataWriteKind = Core.DeleteWrite Core.DeleteFilteredRows
                                , Core.dataWriteColumns = []
                                , Core.dataWriteUnqualifiedColumns = []
                                , Core.dataWriteExplicitTargetGroups = []
                                , Core.dataWriteReads = inputs
                                , Core.dataWriteOnly = False
                                , Core.dataWriteOutput = Core.NoDmlOutput
                                }
                        ]
                    | otherwise = map Core.ReadOp inputs
                -- Local deduplication changes stored rows and their history,
                -- not the catalog binding or storage engine of any relation.
                reason
                    | localDedup = Core.StorageMaintenanceBarrier
                    | otherwise = Core.UnknownAlterBarrier
                barriers =
                    Core.ScopedBarrier (Core.RelationScope target) reason (Just "OPTIMIZE TABLE")
                        : addUnmodeledBarriers visitor [] (Core.factBarriers baseFacts)
             in (appendFactOps ops (replaceFactBarriers barriers baseFacts), False)
    AST.StatementAttach (L _ (AST.AttachDatabase (L _ source) alias _ _))
        | ctxDialect ctx == DuckDB ->
            let kind = case source of
                    AST.ExprLiteral lit | decodeStringLiteral lit == Just ":memory:" -> Core.FreshMemoryMount
                    _ -> Core.PossibleStoredMount
             in duckAlias kind [] (locValue <$> alias)
    AST.StatementDetach (L _ (AST.DetachDatabase (L _ (AST.Name [L _ part])) _))
        | ctxDialect ctx == DuckDB -> duckAlias Core.Unmount [Core.ReadDuckCatalogChoice] (Just part)
    AST.StatementAttach (L _ (AST.AttachDatabase (L _ sourceExpr) (Just (L _ aliasPart)) _ _))
        | ctxDialect ctx == SQLite
        , Just alias <- sqliteAttachAlias ctx sourceExpr aliasPart ->
            (appendFactOps [Core.AttachSchemaOp alias] baseFacts, False)
    AST.StatementAttach (L _ (AST.AttachDatabase _ (Just (L _ aliasPart)) _ _))
        | ctxDialect ctx == SQLite
        , let alias = canonicalIdent ctx IdentRelation aliasPart
        , alias `notElem` [Core.Ident "main", Core.Ident "temp"] ->
            let barrier =
                    Core.ScopedBarrier
                        Core.GlobalScope
                        Core.UnknownStatementBarrier
                        (Just (TE.decodeUtf8 (unitSource ctx)))
             in (appendFactOps [Core.ObserveOpaqueAttachOp alias] (appendFactBarriers [barrier] baseFacts), False)
    AST.StatementDetach (L _ (AST.DetachDatabase (L _ dbName) _))
        | ctxDialect ctx == SQLite
        , [L _ part] <- AST.nameParts dbName
        , let schema = canonicalIdent ctx IdentRelation part
        , schema `notElem` [Core.Ident "main", Core.Ident "temp"] ->
            (appendFactOps [Core.DetachSchemaOp schema] baseFacts, False)
    AST.StatementAttach (L _ (AST.AttachObject kindTok (L _ table) _))
        | utilAttachDetach (gramUtility (dialectGrammar (ctxProfile ctx))) == AttachDetachClickHouse
        , T.toUpper (TE.decodeUtf8 (locValue kindTok)) == "TABLE"
        , Just target <- relationRef ctx table ->
            ( baseFacts
                { Core.factOps =
                    Core.factOps baseFacts ++ [Core.ReadOp (Core.ReadFact target Core.ReadSchema [] False)]
                , Core.factBarriers =
                    Core.factBarriers baseFacts
                        ++ [ Core.ScopedBarrier
                                (Core.RelationScope target)
                                Core.UnknownStatementBarrier
                                (Just "ClickHouse ATTACH TABLE")
                           ]
                }
            , False
            )
    AST.StatementDetach (L _ (AST.DetachObject kindTok (L _ table) _ _))
        | utilAttachDetach (gramUtility (dialectGrammar (ctxProfile ctx))) == AttachDetachClickHouse
        , T.toUpper (TE.decodeUtf8 (locValue kindTok)) == "TABLE"
        , Just target <- relationRef ctx table ->
            ( baseFacts
                { Core.factOps =
                    Core.factOps baseFacts ++ [Core.ReadOp (Core.ReadFact target Core.ReadSchema [] False)]
                , Core.factBarriers =
                    Core.factBarriers baseFacts
                        ++ [ Core.ScopedBarrier
                                (Core.RelationScope target)
                                Core.UnknownStatementBarrier
                                (Just (TE.decodeUtf8 (unitSource ctx)))
                           ]
                }
            , False
            )
    AST.StatementRefreshMaterializedView (L _ rmv) ->
        case relationRef ctx (locValue (AST.refreshName rmv)) of
            Just target ->
                let population = if AST.refreshWithData rmv then Core.ViewPopulated else Core.ViewUnpopulated
                    refresh = Core.RefreshOp target population (AST.refreshConcurrently rmv)
                 in ( baseFacts
                        { Core.factOps =
                            Core.factOps baseFacts ++ [Core.RefreshCatalogOp refresh]
                        }
                    , False
                    )
            Nothing ->
                ( baseFacts
                    { Core.factBarriers =
                        Core.factBarriers baseFacts
                            ++ [Core.ScopedBarrier Core.GlobalScope Core.UnknownViewBarrier (Just "REFRESH MATERIALIZED VIEW")]
                    }
                , False
                )
    AST.StatementComment (L _ cmt) ->
        (commentFacts ctx cmt baseFacts, False)
    AST.StatementVacuum (L _ vac) ->
        ( vacuumFacts
            analyzeStatement
            ctx
            visitor
            vac
            ( appendFactOps
                [ Core.RecordSqliteVacuumOp schema
                | ctxDialect ctx == SQLite
                , isNothing (AST.vacuumInto vac)
                , schema <- case AST.vacuumSchema vac of
                    Nothing -> [Core.Ident "main"]
                    Just (L _ (AST.Name [L _ part])) -> [canonicalIdent ctx IdentRelation part]
                    _ -> []
                ]
                baseFacts
            )
        , False
        )
    AST.StatementReindex (L _ rdx) ->
        (reindexFacts ctx rdx baseFacts, False)
    AST.StatementDescribe (L _ desc) ->
        (describeFacts analyzeStatement ctx visitor desc baseFacts, False)
    AST.StatementShow (L _ s)
        | Core.factResult baseFacts == Core.DiagnosticShow ->
            (appendFactOps [Core.ReadMySQLWarningsOp] baseFacts, False)
        | Just ops <- showSchemaOps ctx s ->
            (appendFactOps ops baseFacts, False)
    AST.StatementExists (L _ ex) ->
        (existsFacts ctx ex baseFacts, False)
    AST.StatementExchange (L _ ex) ->
        (exchangeFacts ctx ex baseFacts, False)
    AST.StatementPrepare (L _ prep)
        | ctxDialect ctx == DuckDB
        , Just name <- preparedName (AST.prepareName prep) ->
            let bodyFacts = case AST.prepareSource prep of
                    AST.PrepareStatement (L _ body) | supportedBody body -> analyzeStatement ctx body
                    _ -> emptySemanticFacts
             in opaquePrepared
                    (concatMap bindPrepared (Core.factOps bodyFacts) ++ [Core.RecordDuckPreparedOp name (Just bodyFacts)])
    AST.StatementExecute (L _ ex)
        | ctxDialect ctx == DuckDB
        , Just name <- preparedName (AST.executeName ex) ->
            opaquePrepared [Core.ExecuteDuckPreparedOp name]
    AST.StatementDeallocate (L _ dealloc)
        | ctxDialect ctx == DuckDB
        , Just name <- AST.deallocateName dealloc >>= preparedName ->
            opaquePrepared [Core.RecordDuckPreparedOp name Nothing]
    AST.StatementDo (L _ d) ->
        (doFacts analyzeStatement ctx visitor d baseFacts, False)
    AST.StatementCall _ ->
        (callFacts ctx visitor baseFacts, False)
    _ ->
        ( appendFactBarriers
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownStatementBarrier
                (Just (TE.decodeUtf8 (unitSource ctx)))
            ]
            baseFacts
        , False
        )
    where
        -- Only ordinary query/DML bodies are replayable. Keep the existing
        -- opaque fallback for unsupported text and never interpret its SQL.
        supportedBody = \case
            AST.StatementQuery _ -> True
            AST.StatementInsert _ -> True
            AST.StatementUpdate _ -> True
            AST.StatementDelete _ -> True
            _ -> False
        bindPrepared = \case
            Core.ReadOp r -> [Core.ReadOp r {Core.readMode = Core.ReadSchema}]
            Core.CallDuckMacroOp _ call -> [Core.CallDuckMacroOp Core.ReadSchema call]
            Core.WriteSequenceOp w -> [schemaRead (Core.sequenceWriteTarget w)]
            Core.WriteDataOp w ->
                schemaRead (Core.dataWriteTarget w)
                    : [Core.ReadOp r {Core.readMode = Core.ReadSchema} | r <- Core.dataWriteReads w]
            _ -> []
        schemaRead ref = Core.ReadOp (Core.ReadFact ref Core.ReadSchema [] False)
        preparedName (L _ (AST.Name [L _ part])) = Just (canonicalIdent ctx IdentOther part)
        preparedName _ = Nothing
        opaquePrepared ops =
            ( appendFactBarriers
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownStatementBarrier
                    (Just (TE.decodeUtf8 (unitSource ctx)))
                ]
                (appendFactOps ops baseFacts)
            , False
            )
        -- Track attempts, not successful namespace switches. A failing SET
        -- leaves the previous choice in effect, so preserve the producer chain.
        observeChoice relevant = appendFactOps [Core.ObserveDuckCatalogChoice | ctxDialect ctx == DuckDB, relevant] baseFacts
        isChoiceTarget (AST.SetTargetName (L _ name)) =
            nameFromAST ctx IdentOther name
                `elem` [Just (Core.Name [Core.Ident "schema"]), Just (Core.Name [Core.Ident "search_path"])]
        isChoiceTarget _ = False
        duckAlias kind readsChoice part =
            ( appendFactBarriers
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownStatementBarrier
                    (Just (TE.decodeUtf8 (unitSource ctx)))
                ]
                ( appendFactOps
                    (readsChoice ++ [Core.ObserveDuckCatalogAlias kind (canonicalIdent ctx IdentRelation <$> part)])
                    baseFacts
                )
            , False
            )

commentFacts :: AnalysisContext -> AST.CommentStmt -> Core.SemanticFacts -> Core.SemanticFacts
commentFacts ctx cmt baseFacts = case AST.commentTargetKind cmt of
    kind
        | kind `elem` [AST.CommentTable, AST.CommentView, AST.CommentMaterializedView]
        , Just (L _ nm) <- AST.commentTarget cmt
        , Just target <- relationRef ctx nm ->
            scopedRel target [] "COMMENT ON relation"
        | kind == AST.CommentColumn
        , Just (L _ (AST.Name parts)) <- AST.commentTarget cmt
        , Just (relParts, lastPart) <- unsnoc parts
        , not (null relParts)
        , Just target <- relationRef ctx (AST.Name relParts) ->
            let colIdent = canonicalIdent ctx IdentColumn (locValue lastPart)
             in scopedRel target [colIdent] "COMMENT ON column"
        | kind `elem` [AST.CommentTrigger, AST.CommentPolicy, AST.CommentRule, AST.CommentConstraint]
        , Just (L _ tblName) <- AST.commentOnTable cmt
        , Just target <- relationRef ctx tblName ->
            scopedRel target [] "COMMENT ON table object"
        | kind == AST.CommentSchema
        , ctxDialect ctx == DuckDB ->
            appendFactBarriers
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownDDLBarrier
                    (Just "DuckDB does not implement COMMENT ON SCHEMA")
                ]
                baseFacts
        | kind == AST.CommentSchema
        , Just (L _ nm) <- AST.commentTarget cmt
        , Just sName <- nameFromAST ctx IdentRelation nm ->
            appendFactBarriers
                [ Core.ScopedBarrier
                    (Core.SchemaScope sName)
                    Core.UnknownDDLBarrier
                    (Just ("COMMENT ON SCHEMA " <> Core.nameText sName))
                ]
                baseFacts
        | kind == AST.CommentType
        , Just (L _ nm) <- AST.commentTarget cmt
        , Just tName <- nameFromAST ctx IdentRelation nm ->
            duckDBWriteCheck (Core.ObjectType tName) $
                scopedObj (Core.ObjectType tName) ("COMMENT ON TYPE " <> Core.nameText tName)
        | kind == AST.CommentDomain
        , Just (L _ nm) <- AST.commentTarget cmt
        , Just dName <- nameFromAST ctx IdentRelation nm ->
            scopedObj (Core.ObjectDomain dName) ("COMMENT ON DOMAIN " <> Core.nameText dName)
        | kind == AST.CommentStatistics
        , Just (L _ nm) <- AST.commentTarget cmt
        , Just stName <- nameFromAST ctx IdentRelation nm ->
            scopedObj (Core.ObjectStatistics stName) ("COMMENT ON STATISTICS " <> Core.nameText stName)
    _ ->
        appendFactBarriers
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownStatementBarrier
                (Just (TE.decodeUtf8 (unitSource ctx)))
            ]
            baseFacts
    where
        scopedObj objRef detail =
            appendFactBarriers
                [Core.ScopedBarrier (Core.ObjectScope objRef) Core.UnknownDDLBarrier (Just detail)]
                baseFacts
        duckDBWriteCheck target
            | ctxDialect ctx == DuckDB = appendFactOps [Core.CheckCatalogWriteOp target]
            | otherwise = id
        scopedRel target cols detail =
            duckDBWriteCheck (Core.ObjectRelation target) $
                appendFactOps
                    [Core.ReadOp (Core.ReadFact target Core.ReadSchema cols False)]
                    ( appendFactBarriers
                        [Core.ScopedBarrier (Core.RelationScope target) Core.UnknownDDLBarrier (Just detail)]
                        baseFacts
                    )

vacuumFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    AST.VacuumStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
vacuumFacts analyzeStmt ctx visitor vac baseFacts
    | isNothing (AST.vacuumInto vac)
    , Just (L _ tblName) <- AST.vacuumTable vac
    , Just target <- relationRef ctx tblName =
        let cols = map (canonicalIdent ctx IdentColumn . locValue) (AST.vacuumColumns vac)
            mode =
                if AST.vacuumAnalyze vac || not (null cols)
                    then Core.ReadData
                    else Core.ReadSchema
         in appendFactOps
                [Core.ReadOp (Core.ReadFact target mode cols False)]
                ( appendFactBarriers
                    [Core.ScopedBarrier (Core.RelationScope target) Core.UnknownDDLBarrier (Just "VACUUM on relation")]
                    baseFacts
                )
    | otherwise =
        let readFacts = visitorReads visitor [] Core.ReadData
            nested = analyzeNested analyzeStmt ctx False (AST.StatementVacuum (L (ByteSpan 0 0) vac))
            barriers' =
                addUnmodeledBarriers
                    visitor
                    []
                    ( Core.factBarriers baseFacts
                        ++ [ Core.ScopedBarrier
                                Core.GlobalScope
                                Core.UnknownStatementBarrier
                                (Just (TE.decodeUtf8 (unitSource ctx)))
                           ]
                    )
            facts1 =
                baseFacts
                    { Core.factOps = Core.factOps baseFacts ++ map Core.ReadOp readFacts
                    , Core.factBarriers = barriers'
                    }
         in mergeNested facts1 nested

reindexFacts :: AnalysisContext -> AST.ReindexStmt -> Core.SemanticFacts -> Core.SemanticFacts
reindexFacts ctx rdx baseFacts
    | AST.reindexKind rdx == AST.ReindexTable
    , Just (L _ tblName) <- AST.reindexTarget rdx
    , Just target <- relationRef ctx tblName =
        appendFactOps
            [Core.ReadOp (Core.ReadFact target Core.ReadSchema [] False)]
            ( appendFactBarriers
                [Core.ScopedBarrier (Core.RelationScope target) Core.UnknownDDLBarrier (Just "REINDEX TABLE")]
                baseFacts
            )
    | otherwise =
        appendFactBarriers
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownDDLBarrier
                (Just (TE.decodeUtf8 (unitSource ctx)))
            ]
            baseFacts

showSchemaOps :: AnalysisContext -> AST.ShowStmt -> Maybe [Core.CatalogOp]
showSchemaOps ctx s
    | isJust (AST.showLike s) || isJust (AST.showWhere s) = Nothing
    | otherwise = do
        L _ name <- AST.showTarget s
        AST.ShowWords parts <- pure (AST.showSubject s)
        subject <- traverse unquotedKeyword parts
        target <- relationRef ctx name
        let schema = Core.ReadOp (Core.ReadFact target Core.ReadSchema [] False)
        case subject of
            ["CREATE", "TABLE"]
                | ctxDialect ctx == ClickHouse -> Just [schema]
                | mysqlFamily -> Just [schema, Core.ReadTableCounterOp target]
            ["COLUMNS"] | mysqlFamily -> Just [schema]
            _ -> Nothing
    where
        mysqlFamily = ctxDialect ctx `elem` [MySQL, MariaDB]
        unquotedKeyword (L _ part)
            | AST.namePartQuoted part = Nothing
            | otherwise = Just (asciiUpperBS (AST.namePartRaw part))

describeFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    AST.DescribeStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
describeFacts analyzeStmt ctx visitor desc baseFacts =
    let mode = if AST.describeIsSummarize desc then Core.ReadData else Core.ReadSchema
     in case AST.describeTarget desc of
            Just (AST.DescribeRelation (L _ tblName)) ->
                case relationRef ctx tblName of
                    Just target ->
                        appendFactOps [Core.ReadOp (Core.ReadFact target mode [] False)] baseFacts
                    Nothing ->
                        appendFactBarriers
                            [ Core.ScopedBarrier
                                Core.GlobalScope
                                Core.UnknownStatementBarrier
                                (Just (TE.decodeUtf8 (unitSource ctx)))
                            ]
                            baseFacts
            Just (AST.DescribeQuery _) ->
                let readFacts = visitorReads visitor [] mode
                    nested = analyzeNested analyzeStmt ctx False (AST.StatementDescribe (L (ByteSpan 0 0) desc))
                    barriers' = addUnmodeledBarriers visitor [] (Core.factBarriers baseFacts)
                    facts1 =
                        baseFacts
                            { Core.factOps = Core.factOps baseFacts ++ map Core.ReadOp readFacts
                            , Core.factBarriers = barriers'
                            }
                 in mergeNested facts1 nested
            Just (AST.DescribeTableFunction _) ->
                let readFacts = visitorReads visitor [] mode
                    barriers' = addUnmodeledBarriers visitor [] (Core.factBarriers baseFacts)
                 in baseFacts
                        { Core.factOps = Core.factOps baseFacts ++ map Core.ReadOp readFacts
                        , Core.factBarriers = barriers'
                        }
            Nothing ->
                appendFactBarriers
                    [ Core.ScopedBarrier
                        Core.GlobalScope
                        Core.UnknownStatementBarrier
                        (Just (TE.decodeUtf8 (unitSource ctx)))
                    ]
                    baseFacts

existsFacts :: AnalysisContext -> AST.ExistsObjStmt -> Core.SemanticFacts -> Core.SemanticFacts
existsFacts ctx ex baseFacts
    | T.toUpper (TE.decodeUtf8 (locValue (AST.existsKind ex))) `elem` ["TABLE", "VIEW"]
    , Just target <- relationRef ctx (locValue (AST.existsTarget ex)) =
        appendFactOps [Core.ReadOp (Core.ReadFact target Core.ReadSchema [] False)] baseFacts
    | otherwise =
        appendFactBarriers
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownStatementBarrier
                (Just (TE.decodeUtf8 (unitSource ctx)))
            ]
            baseFacts

exchangeFacts :: AnalysisContext -> AST.ExchangeStmt -> Core.SemanticFacts -> Core.SemanticFacts
exchangeFacts ctx ex baseFacts
    | not (AST.exchangeIsDictionary ex)
    , Just t1 <- relationRef ctx (locValue (AST.exchangeFirst ex))
    , Just t2 <- relationRef ctx (locValue (AST.exchangeSecond ex)) =
        appendFactOps
            [ Core.ReadOp (Core.ReadFact t1 Core.ReadSchema [] False)
            , Core.ReadOp (Core.ReadFact t2 Core.ReadSchema [] False)
            ]
            ( appendFactBarriers
                [ Core.ScopedBarrier (Core.RelationScope t1) Core.UnknownDDLBarrier (Just "EXCHANGE TABLES")
                , Core.ScopedBarrier (Core.RelationScope t2) Core.UnknownDDLBarrier (Just "EXCHANGE TABLES")
                ]
                baseFacts
            )
    | otherwise =
        appendFactBarriers
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownStatementBarrier
                (Just (TE.decodeUtf8 (unitSource ctx)))
            ]
            baseFacts

doFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    AST.DoStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
doFacts analyzeStmt ctx visitor d baseFacts = case d of
    AST.DoBlock _ ->
        appendFactBarriers
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownStatementBarrier
                (Just (TE.decodeUtf8 (unitSource ctx)))
            ]
            baseFacts
    AST.DoExprs _ ->
        let readFacts = visitorReads visitor [] Core.ReadData
            nested = analyzeNested analyzeStmt ctx False (AST.StatementDo (L (ByteSpan 0 0) d))
            barriers' = addUnmodeledBarriers visitor [] (Core.factBarriers baseFacts)
            facts1 =
                baseFacts
                    { Core.factOps = Core.factOps baseFacts ++ map Core.ReadOp readFacts
                    , Core.factBarriers = barriers'
                    }
         in mergeNested facts1 nested

callFacts :: AnalysisContext -> VisitorState -> Core.SemanticFacts -> Core.SemanticFacts
callFacts ctx visitor baseFacts =
    let readFacts = visitorReads visitor [] Core.ReadData
        callBarrier =
            Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownStatementBarrier
                (Just (TE.decodeUtf8 (unitSource ctx)))
        barriers' = addUnmodeledBarriers visitor [] (Core.factBarriers baseFacts ++ [callBarrier])
     in baseFacts
            { Core.factOps = Core.factOps baseFacts ++ map Core.ReadOp readFacts
            , Core.factBarriers = barriers'
            }

-- Only fresh in-memory or private-temp empty SQLite databases are safe to model
-- without a file-IO barrier; main/temp aliases fail in SQLite.
sqliteAttachAlias :: AnalysisContext -> AST.Expr -> AST.NamePart -> Maybe Core.Ident
sqliteAttachAlias ctx sourceExpr aliasPart = case sourceExpr of
    AST.ExprLiteral lit
        | Just raw <- decodeStringLiteral lit
        , raw `elem` [":memory:", ""] ->
            let alias = canonicalIdent ctx IdentRelation aliasPart
             in if alias `elem` [Core.Ident "main", Core.Ident "temp"]
                    then Nothing
                    else Just alias
    _ -> Nothing

queryFacts ::
    AnalysisContext -> VisitorState -> AST.Query -> Core.SemanticFacts -> Core.SemanticFacts
queryFacts ctx visitor query baseFacts =
    let nested = analyzeNested analyzeStatement ctx False (AST.StatementQuery (L (ByteSpan 0 0) query))
        readMode =
            if null nested && vsSelectIntoCount visitor == 0
                then classifyQueryReadMode ctx query visitor []
                else Core.ReadData
        readFacts = visitorReads visitor [] readMode
        -- Retain ordinary binding too: a user relation may shadow a catalog name.
        catalogReads =
            [ Core.ReadCatalogOp
            | visitorReadsCatalog visitor readFacts
            ]
        mIntoTable = case locValue (AST.queryBody query) of
            AST.QueryBodySelect sc | vsSelectIntoCount visitor == 1 -> selectIntoDefinition ctx query sc
            _ -> Nothing
        (ops', intoBarriers) = case mIntoTable of
            Just tbl -> ([Core.DefineTableOp tbl {Core.tableSources = readFacts}], [])
            Nothing ->
                let badInto =
                        vsSelectIntoCount visitor > 0
                            && not (vsSelectIntoCount visitor == 1 && isMySqlUserVarSelectInto ctx query)
                    b =
                        [ Core.ScopedBarrier
                            Core.GlobalScope
                            Core.UnknownDMLBarrier
                            (Just "unmodeled SELECT INTO target, dialect, or nested context")
                        | badInto
                        ]
                 in (map Core.ReadOp readFacts, b)
        barriers' = addUnmodeledBarriers visitor [] (Core.factBarriers baseFacts ++ intoBarriers)
        facts1 =
            baseFacts
                { Core.factOps = Core.factOps baseFacts ++ catalogReads ++ ops'
                , Core.factBarriers = barriers'
                }
     in mergeNested facts1 nested

pivotFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    AST.PivotStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
pivotFacts analyzeStmt ctx visitor piv baseFacts =
    let nested = analyzeNested analyzeStmt ctx False (AST.StatementPivot (L (ByteSpan 0 0) piv))
        readFacts = visitorReads visitor [] Core.ReadData
        barriers' = addUnmodeledBarriers visitor [] (Core.factBarriers baseFacts)
        facts1 =
            baseFacts
                { Core.factOps = Core.factOps baseFacts ++ map Core.ReadOp readFacts
                , Core.factBarriers = barriers'
                }
     in mergeNested facts1 nested

createFacts ::
    AnalysisContext ->
    VisitorState ->
    Bool ->
    AST.CreateStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
createFacts ctx visitor deferredSequences cr baseFacts = case locValue (AST.createObject cr) of
    AST.CreateTableObject ct -> createTableFacts analyzeStatement ctx visitor cr ct baseFacts
    AST.CreateViewObject cv -> createViewFacts analyzeStatement ctx visitor cr cv deferredSequences baseFacts
    AST.CreateIndexObject ci -> createIndexFacts ctx visitor cr ci baseFacts
    AST.CreateTriggerObject tr -> createTriggerFacts analyzeStatement ctx cr tr baseFacts
    AST.CreateSequenceObject cs -> createSequenceFacts ctx cr cs baseFacts
    AST.CreateSchemaObject cs
        | ctxDialect ctx == DuckDB && AST.createTemp cr ->
            -- DuckDB accepts this grammar but rejects temporary schemas
            -- while binding. Do not install a catalog definition.
            appendFactBarriers
                [ Core.ScopedBarrier
                    Core.GlobalScope
                    Core.UnknownDDLBarrier
                    (Just "DuckDB temporary schemas are not supported")
                ]
                baseFacts
        | otherwise -> createSchemaFacts ctx cr cs baseFacts
    AST.CreateDatabaseObject db -> createDatabaseFacts ctx cr db baseFacts
    AST.CreateMacroObject cm -> createMacroFacts ctx visitor cr cm baseFacts
    AST.CreateVirtualTableObject cvt -> createVirtualTableFacts ctx visitor cvt baseFacts
    AST.CreateRuleObject crRule -> createRuleFacts analyzeStatement ctx visitor crRule baseFacts
    AST.CreatePolicyObject cp -> createPolicyFacts ctx visitor cp baseFacts
    AST.CreateDomainObject cd -> createDomainFacts ctx visitor cd baseFacts
    AST.CreateTypeObject ct -> createTypeFacts ctx visitor cr ct baseFacts
    AST.CreateStatisticsObject cs -> createStatisticsFacts ctx visitor cs baseFacts
    _ ->
        baseFacts
            { Core.factBarriers =
                Core.factBarriers baseFacts
                    ++ [ Core.ScopedBarrier
                            Core.GlobalScope
                            Core.UnknownStatementBarrier
                            (Just (TE.decodeUtf8 (unitSource ctx)))
                       ]
            }

exactColExcluded :: AST.Statement -> Maybe [ByteSpan]
exactColExcluded = \case
    AST.StatementQuery _ -> Just []
    AST.StatementExplain (L _ ex) -> exactColExcluded (locValue (AST.explainStatement ex))
    AST.StatementInsert (L _ ins)
        | null (AST.insertReturning ins)
        , null (AST.insertOnConflict ins)
        , isNothing (AST.insertOnDuplicate ins) ->
            Just [locSpan (AST.insertTable ins)]
        | otherwise -> Just []
    AST.StatementUpdate _ -> Just []
    AST.StatementDelete _ -> Just []
    AST.StatementMerge _ -> Just []
    AST.StatementCreate (L _ cr) -> case locValue (AST.createObject cr) of
        AST.CreateTableObject ct | isJust (AST.createTableAs ct) -> Just [locSpan (AST.createTableName ct)]
        AST.CreateViewObject cv -> Just [locSpan (AST.createViewName cv)]
        _ -> Nothing
    _ -> Nothing

{- | Return the command label when a statement cannot legally execute inside an
active transaction block under the target dialect (e.g. PostgreSQL
@PreventInTransactionBlock@ commands and SQLite @VACUUM@).
-}
txForbiddenCommand :: SQLDialect -> AST.Statement -> Maybe T.Text
txForbiddenCommand PostgreSQL = \case
    AST.StatementCreate (L _ cr) -> case locValue (AST.createObject cr) of
        AST.CreateIndexObject ci | AST.createIndexConcurrently ci -> Just "CREATE INDEX CONCURRENTLY"
        AST.CreateDatabaseObject _ -> Just "CREATE DATABASE"
        _ -> Nothing
    AST.StatementDrop (L _ dr) -> case locValue (AST.dropObject dr) of
        AST.DropIndex | AST.dropConcurrently dr -> Just "DROP INDEX CONCURRENTLY"
        AST.DropDatabase -> Just "DROP DATABASE"
        _ -> Nothing
    AST.StatementAlter (L _ alt)
        | any isDetachConcurrently (AST.alterActions alt) ->
            Just "ALTER TABLE ... DETACH PARTITION CONCURRENTLY"
        where
            isDetachConcurrently (L _ (AST.AlterDetachPartition _ concurrently _)) = concurrently
            isDetachConcurrently _ = False
    AST.StatementReindex (L _ rdx)
        | AST.reindexConcurrently rdx -> Just "REINDEX CONCURRENTLY"
        | AST.reindexKind rdx == AST.ReindexSchema -> Just "REINDEX SCHEMA"
        | AST.reindexKind rdx == AST.ReindexDatabase -> Just "REINDEX DATABASE"
        | AST.reindexKind rdx == AST.ReindexSystem -> Just "REINDEX SYSTEM"
        | otherwise -> Nothing
    AST.StatementVacuum _ -> Just "VACUUM"
    _ -> Nothing
txForbiddenCommand SQLite = \case
    AST.StatementVacuum _ -> Just "VACUUM"
    _ -> Nothing
txForbiddenCommand _ = const Nothing

{- | True when a statement defines or drops a user-defined routine (function,
procedure, or macro), disabling script-wide pure-builtin assumptions.
-}
isRoutineDDL :: AST.Statement -> Bool
isRoutineDDL = \case
    AST.StatementCreate (L _ create) -> case locValue (AST.createObject create) of
        AST.CreateFunctionObject _ -> True
        AST.CreateProcedureObject _ -> True
        AST.CreateMacroObject _ -> True
        AST.CreateAggregateObject _ -> True
        _ -> False
    AST.StatementDrop (L _ dropStmt) -> case locValue (AST.dropObject dropStmt) of
        AST.DropFunction -> True
        AST.DropProcedure -> True
        AST.DropMacro -> True
        AST.DropTableMacro -> True
        AST.DropAggregate -> True
        _ -> False
    _ -> False

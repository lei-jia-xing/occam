{-# LANGUAGE TupleSections #-}

-- | Semantic fact extraction for DML statements (INSERT, UPDATE, DELETE, MERGE, TRUNCATE, COPY).
module Occam.Frontend.Semantics.DML (
    valuesMarkerSpans,
    insertFacts,
    updateFacts,
    deleteFacts,
    deleteHistoryFacts,
    mergeFacts,
    truncateFacts,
    copyFacts,
) where

import Control.Applicative ((<|>))
import Data.List (transpose, unsnoc)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core
import Occam.Frontend.AST.DDL qualified as AST (DropBehavior (..))
import Occam.Frontend.AST.DML qualified as AST
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    canonicalIdentText,
    nameFromAST,
    nameParts,
    relationRef,
    unitSource,
    unquoteNamePart,
    unsafeSliceSource,
 )
import Occam.Frontend.Semantics.Builtin (isUnmodifiedCall)
import Occam.Frontend.Semantics.Expr (
    conflictExprColumns,
    duplicateExprColumns,
    isExpandingProjection,
 )
import Occam.Frontend.Semantics.Facts (appendFactBarriers, appendFactOps)
import Occam.Frontend.Semantics.Nested (analyzeNested, mergeNested)
import Occam.Frontend.Semantics.Pure (
    dedupPreserve,
    hasPostgreSQLPartialConflict,
    isNonNullScalarLiteral,
    isValuesMarker,
 )
import Occam.Frontend.Semantics.Query (
    RelationUse (..),
    TableSource (..),
    VisitorState (..),
    addUnmodeledBarriers,
    findSource,
    fromSources,
    queryOutputColumns,
    relIsCte,
    relationColumns,
    sourceFromName,
    tableFactorSource,
    tableWithJoinsSources,
    updateTargetItems,
    updateVisitorReads,
    visitorReads,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Dialect (DialectProfile (dialectGrammar))
import Occam.Parser.Grammar (
    DmlGrammar (dmlMultiTableUpdate),
    GrammarProfile (gramDml),
    isSupported,
 )
import Occam.Parser.Types (SQLDialect (ClickHouse, DuckDB, MariaDB, MySQL, PostgreSQL, SQLite))

-- | Collect spans of MySQL @VALUES(col)@ proposed-row markers in @ON DUPLICATE KEY UPDATE@ assignments.
valuesMarkerSpans :: [Located AST.Assignment] -> [ByteSpan]
valuesMarkerSpans = concatMap (go . AST.assignValue . locValue)
    where
        go (L sp expr) = case expr of
            AST.ExprCall (L _ fn)
                | isValuesMarker fn -> sp : concatMap argSpans (AST.functionParamArgs fn ++ AST.functionArgs fn)
                | otherwise -> concatMap argSpans (AST.functionParamArgs fn ++ AST.functionArgs fn)
            AST.ExprUnary _ e -> go e
            AST.ExprBinary _ l r -> go l ++ go r
            AST.ExprParen e -> go e
            AST.ExprCast _ e _ -> go e
            AST.ExprIsNormalized _ _ e -> go e
            AST.ExprSpecialFunc sc -> concatMap go (AST.specialFuncExprs sc)
            AST.ExprCase (AST.CaseExpr mOp whens mElse) ->
                maybe [] go mOp ++ concatMap (\(c, r) -> go c ++ go r) whens ++ maybe [] go mElse
            _ -> []
        argSpans (L _ (AST.FunctionArgExpr e)) = go e
        argSpans (L _ (AST.FunctionArgNamed _ e)) = go e
        argSpans (L _ (AST.FunctionArgVariadic e)) = go e
        argSpans (L _ (AST.FunctionArgNulls e _)) = go e
        argSpans _ = []

-- DuckDB OR REPLACE updates the proposed columns. SQLite's spelling
-- instead deletes the conflicting row before inserting.
duckdbConflictUpdate :: AnalysisContext -> AST.InsertStmt -> Bool
duckdbConflictUpdate ctx ins =
    ctxDialect ctx == DuckDB && (locValue <$> AST.insertModifier ins) == Just AST.InsertOrReplace

insertConflict :: AnalysisContext -> AST.InsertStmt -> Core.ConflictAction
insertConflict ctx ins
    | duckdbConflictUpdate ctx ins = Core.ConflictUpdate
    | AST.insertReplace ins = Core.ConflictReplace
    | isJust (AST.insertOnDuplicate ins) = Core.ConflictUpdate
    | Just (L _ act) <- AST.insertModifier ins = case act of
        AST.InsertOrReplace -> Core.ConflictReplace
        AST.InsertIgnore -> Core.ConflictIgnore
        AST.InsertOrIgnore
            | ctxDialect ctx == SQLite -> Core.ConflictExplicitIgnore
            | otherwise -> Core.ConflictIgnore
        AST.InsertOrRollback -> Core.ConflictExplicitRollback
        AST.InsertOrAbort -> Core.ConflictExplicitError
        AST.InsertOrFail -> Core.ConflictExplicitFail
    | ctxDialect ctx == SQLite && hasImplicitArbiter ins =
        if hasConflictUpdate ins then Core.ConflictExplicitUpdate else Core.ConflictTargetlessIgnore
    | hasConflictUpdate ins = Core.ConflictUpdate
    | not (null (AST.insertOnConflict ins)) = Core.ConflictIgnore
    | otherwise = Core.ConflictError

insertColumns :: AnalysisContext -> AST.InsertStmt -> [Core.Ident] -> [Core.Ident]
insertColumns ctx ins explicit =
    let namedSource = case (locValue <$> AST.insertColumnOrder ins, AST.insertSource ins) of
            (Just AST.InsertByName, AST.InsertQuery (L _ query)) -> fromMaybe [] (queryOutputColumns ctx query)
            _ -> []
     in dedupPreserve (explicit ++ namedSource)

insertInputColumns :: AnalysisContext -> AST.InsertStmt -> [Core.Ident]
insertInputColumns ctx ins = case AST.insertSource ins of
    AST.InsertSet assigns -> assignmentColumns ctx assigns
    _ -> map (canonicalIdent ctx IdentColumn . locValue) (AST.insertColumns ins)

assignmentColumns :: AnalysisContext -> [Located AST.Assignment] -> [Core.Ident]
assignmentColumns ctx = assignmentNames ctx . concatMap (AST.assignmentTargetNames . locValue)

assignmentNames :: AnalysisContext -> [Located AST.Name] -> [Core.Ident]
assignmentNames ctx names =
    [ col
    | target <- names
    , Just name <- [nameFromAST ctx IdentColumn (locValue target)]
    , Just col <- [listToMaybe (reverse (Core.nameParts name))]
    ]

-- A missing column list means that we cannot identify the conflict key
-- from expressions, even for PostgreSQL's ON CONSTRAINT name. Conservatively
-- consult all declared unique keys. SQLite also checks implicit rowids.
conflictKeyMode :: AnalysisContext -> AST.InsertStmt -> Maybe Core.ReadMode
conflictKeyMode ctx ins
    | ctxDialect ctx == SQLite && (ignore || noKeyList) = Just Core.ReadSQLiteConflictKeys
    | ignore || noKeyList || duckdbConflictUpdate ctx ins || isJust (AST.insertOnDuplicate ins) =
        Just Core.ReadUniqueConflictKeys
    | otherwise = Nothing
    where
        ignore = (locValue <$> AST.insertModifier ins) `elem` [Just AST.InsertOrIgnore, Just AST.InsertIgnore]
        noKeyList = hasImplicitArbiter ins

hasImplicitArbiter :: AST.InsertStmt -> Bool
hasImplicitArbiter = any (null . AST.onConflictKeys . locValue) . AST.insertOnConflict

hasConflictUpdate :: AST.InsertStmt -> Bool
hasConflictUpdate = any (isUpdate . AST.onConflictAction . locValue) . AST.insertOnConflict
    where
        isUpdate (AST.OnConflictDoUpdate _ _) = True
        isUpdate AST.OnConflictDoNothing = False

-- Only unquoted simple SQLite names prove a column binding. Double-quoted
-- names can instead resolve as strings, and booleans, expressions, collations,
-- and other dialects do not use this check.
sqliteNamedConflictArbiters :: AnalysisContext -> AST.OnConflictClause -> [Core.Ident]
sqliteNamedConflictArbiters ctx clause =
    [ column
    | ctxDialect ctx == SQLite
    , L _ key <- AST.onConflictKeys clause
    , Nothing <- [AST.indexKeyPrefixLength key]
    , AST.ExprColumn (L _ (AST.Name [L _ part@(AST.NamePart _ False)])) <-
        [locValue (AST.indexKeyExpr key)]
    , let column = canonicalIdent ctx IdentColumn part
    , -- Index-key grammar also puts bare literal keywords in ExprColumn.
    column
        `notElem` map Core.Ident ["true", "false", "null", "current_time", "current_date", "current_timestamp"]
    ]

conflictReadColumns :: AnalysisContext -> AST.OnConflictClause -> [Core.Ident]
conflictReadColumns ctx occ =
    let keyColumns (L _ key) = case locValue (AST.indexKeyExpr key) of
            AST.ExprColumn (L _ (AST.Name [L _ part])) -> [canonicalIdent ctx IdentColumn part]
            expr -> conflictExprColumns ctx expr
        arbiterCols = concatMap keyColumns (AST.onConflictKeys occ)
        predCols = maybe [] (conflictExprColumns ctx . locValue) (AST.onConflictWhere occ)
        updateCols = case AST.onConflictAction occ of
            AST.OnConflictDoNothing -> []
            AST.OnConflictDoUpdate assigns mSel ->
                concatMap
                    (concatMap (conflictExprColumns ctx . locValue) . AST.assignmentExpressions . locValue)
                    assigns
                    ++ maybe [] (conflictExprColumns ctx . locValue) mSel
     in dedupPreserve (arbiterCols ++ predCols ++ updateCols)

duplicateReadColumns ::
    AnalysisContext -> AST.InsertStmt -> [Located AST.Assignment] -> [Core.Ident]
duplicateReadColumns ctx ins assigns =
    let keyCols = insertInputColumns ctx ins
        rowAlias = unquoteNamePart . locValue . AST.aliasName . locValue <$> AST.insertValuesAlias ins
        exprCols =
            concatMap
                (\a -> duplicateExprColumns ctx (locValue (AST.assignValue (locValue a))) rowAlias)
                assigns
     in dedupPreserve (keyCols ++ exprCols)

mergeTargetReads :: [Core.ReadFact] -> Core.NameRef -> [Core.Ident] -> [Core.ReadFact]
mergeTargetReads reads0 target extra
    | null extra = reads0
    -- An empty ReadData list keeps the whole row in the graph. Retain that
    -- read and independently record named columns for column edit analysis.
    | any (\r -> matchesTarget r && null (Core.readColumns r)) reads0 = reads0 ++ [extraRead]
    | any matchesTarget reads0 = map extendMatching reads0
    | otherwise = reads0 ++ [extraRead]
    where
        extraRead = Core.ReadFact target Core.ReadData extra False
        matchesTarget r = Core.readMode r == Core.ReadData && Core.readSource r == target
        extendMatching r
            | matchesTarget r =
                let existing = Core.readColumns r
                    added = [c | c <- extra, c `notElem` existing]
                 in r {Core.readColumns = existing ++ added}
            | otherwise = r

appendUnmodeledBarriers :: VisitorState -> [ByteSpan] -> Core.SemanticFacts -> Core.SemanticFacts
appendUnmodeledBarriers visitor excluded =
    appendFactBarriers (addUnmodeledBarriers visitor excluded [])

unknownDmlBarrier :: AnalysisContext -> ByteSpan -> Core.ScopedBarrier
unknownDmlBarrier ctx sp =
    Core.ScopedBarrier
        Core.GlobalScope
        Core.UnknownDMLBarrier
        (Just (TE.decodeUtf8 (unsafeSliceSource ctx sp)))

{- | Partial updates preserve the parts they do not assign. Read their roots
from the actual write relation, independently of aliases and FROM inputs.
-}
readPartialAssignmentRoots ::
    AnalysisContext ->
    Core.NameRef ->
    Bool ->
    [Located AST.Assignment] ->
    [Core.ReadFact] ->
    [Core.ReadFact]
readPartialAssignmentRoots ctx target only assignments priorReads =
    case dedupPreserve
        [ canonicalIdent ctx IdentColumn (locValue root)
        | L _ a <- assignments
        , root <- AST.assignmentPartialRoots a
        ] of
        [] -> priorReads
        columns -> Core.ReadFact target Core.ReadData columns only : priorReads

-- A MySQL-family SET c = DEFAULT reads the inputs declared for c on
-- the target. A later assignment can still leave an old input visible.
defaultAssignments :: AnalysisContext -> [Located AST.Assignment] -> [Located AST.Assignment]
defaultAssignments ctx assignments
    | ctxDialect ctx `elem` [MySQL, MariaDB] =
        [a | a <- assignments, AST.ExprDefault <- [locValue (AST.assignValue (locValue a))]]
    | otherwise = []

defaultReads :: Core.NameRef -> [Core.Ident] -> [Core.ReadFact]
defaultReads target columns =
    [Core.ReadFact target Core.ReadColumnDefaults (dedupPreserve columns) False | not (null columns)]

-- Unlike an INSERT, UPDATE through a PostgreSQL view evaluates the
-- written view column's own default (or NULL), not a base-table default.
assignmentDefaultEffects ::
    AnalysisContext -> Core.NameRef -> [Located AST.Assignment] -> [Core.CatalogOp]
assignmentDefaultEffects ctx target assignments
    | ctxDialect ctx == PostgreSQL =
        assignedDefaultEffects
            target
            (assignmentNames ctx (concatMap (writtenDefaults . locValue) assignments))
    | otherwise = []
    where
        writtenDefaults asgn = case (locValue (AST.assignTarget asgn), locValue (AST.assignValue asgn)) of
            (AST.AssignColumn (L _ (AST.AssignName name)), AST.ExprDefault) -> [name]
            (AST.AssignRow names, expr)
                | Just values <- rowValues expr
                , length names == length values ->
                    [name | (L _ (AST.AssignName name), L _ AST.ExprDefault) <- zip names values]
            _ -> []
        rowValues (AST.ExprTuple values) = Just values
        rowValues (AST.ExprCall (L _ fn))
            | isUnmodifiedCall fn
            , [L _ part] <- AST.nameParts (locValue (AST.functionName fn))
            , not (AST.namePartQuoted part)
            , canonicalIdent ctx IdentOther part == Core.Ident "row" =
                traverse rowArgument (AST.functionArgs fn)
        rowValues _ = Nothing
        rowArgument (L _ (AST.FunctionArgExpr value)) = Just value
        rowArgument _ = Nothing

assignedDefaultEffects :: Core.NameRef -> [Core.Ident] -> [Core.CatalogOp]
assignedDefaultEffects target names =
    [ Core.EvaluateColumnDefaults target (Core.DefaultsAssigned columns)
    | let columns = dedupPreserve names
    , not (null columns)
    ]

-- | Merge nested facts and outer writes in their CTE-sensitive execution order.
mergeNestedWithWrites ::
    Bool -> [Core.SemanticFacts] -> [Core.CatalogOp] -> Core.SemanticFacts -> Core.SemanticFacts
mergeNestedWithWrites hasWith nested writes facts
    | hasWith = appendFactOps writes (mergeNested facts nested)
    | otherwise = mergeNested (appendFactOps writes facts) nested

-- Values supplied by every row cannot evaluate their column defaults.
-- PostgreSQL allows trailing columns to be omitted even without a
-- target list. Resolve those positions against the table or view later.
insertDefaultEffects ::
    AnalysisContext -> Core.NameRef -> AST.InsertStmt -> [Core.Ident] -> [Core.CatalogOp]
insertDefaultEffects ctx target ins named
    | ctxDialect ctx `notElem` [DuckDB, MariaDB, PostgreSQL, ClickHouse] = []
    | otherwise = case AST.insertSource ins of
        AST.InsertDefaultValues -> use []
        AST.InsertValues _ rows -> case named of
            []
                | ctxDialect ctx == PostgreSQL ->
                    positions [i | (i, values) <- zip [0 ..] (transpose rows), allSupplied rows values]
            []
                | ctxDialect ctx == ClickHouse && all (\row -> not (null row) && not (any mayUseDefault row)) rows ->
                    [Core.EvaluateColumnDefaults target (Core.DefaultsExcept Core.AllOrdinaryColumns)]
            [] ->
                [ Core.EvaluateColumnDefaults target (Core.DefaultsExcept (Core.SuppliedNames []))
                | any (\row -> null row || any mayUseDefault row) rows
                ]
            _ ->
                use [col | (col, values) <- zip named (transpose rows), allSupplied rows values]
        -- A ClickHouse query or opaque format may supply NULL or omit a column.
        AST.InsertQuery _ | ctxDialect ctx == ClickHouse -> use []
        AST.InsertFormat {} | ctxDialect ctx == ClickHouse -> use []
        AST.InsertQuery _ | not (null named) || isByName -> use named
        AST.InsertQuery (L _ query)
            | ctxDialect ctx == PostgreSQL ->
                let width = case locValue (AST.queryBody query) of
                        AST.QueryBodySelect sc
                            | not (any expands (AST.selectItems sc)) ->
                                length (AST.selectItems sc)
                        _ -> maybe 0 length (queryOutputColumns ctx query)
                 in positions [0 .. width - 1]
        _ -> []
    where
        expands = isExpandingProjection PostgreSQL . locValue . AST.selectItemExpr . locValue
        use cols = [Core.EvaluateColumnDefaults target (Core.DefaultsExcept (Core.SuppliedNames cols))]
        positions indices = [Core.EvaluateColumnDefaults target (Core.DefaultsExcept (Core.SuppliedPositions indices))]
        allSupplied rows values = length rows == length values && not (any mayUseDefault values)
        mayUseDefault value
            | ctxDialect ctx == ClickHouse = not (isNonNullScalarLiteral (locValue value))
            | otherwise = locValue value == AST.ExprDefault
        isByName = (locValue <$> AST.insertColumnOrder ins) == Just AST.InsertByName

-- | Extract INSERT write/read facts, conservative barriers, and nested DML facts.
insertFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    ByteSpan ->
    AST.InsertStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
insertFacts analyzeStmt ctx visitor stmtSpan ins baseFacts =
    let L tblSpan tblName = AST.insertTable ins
        nested = analyzeNested analyzeStmt ctx True (AST.StatementInsert (L stmtSpan ins))
        excluded = [tblSpan]
     in case relationRef ctx tblName of
            Nothing -> appendFactBarriers [unknownDmlBarrier ctx tblSpan] baseFacts
            Just target ->
                let conflictAssignments = AST.insertConflictAssignments ins
                    partialConflict = hasPostgreSQLPartialConflict ctx conflictAssignments
                    -- Omit an unreferenced write target, but retain columns
                    -- and a composite old-row reference used in SET bounds.
                    reads0 =
                        if partialConflict
                            then updateVisitorReads visitor [] [tblSpan] True Core.ReadData
                            else visitorReads visitor excluded Core.ReadData
                    conflictReads = concatMap (conflictReadColumns ctx . locValue) (AST.insertOnConflict ins)
                    duplicateReads = maybe [] (duplicateReadColumns ctx ins) (AST.insertOnDuplicate ins)
                    reads1 = mergeTargetReads reads0 target (dedupPreserve (conflictReads ++ duplicateReads))
                    keyReads = [Core.ReadFact target mode [] False | Just mode <- [conflictKeyMode ctx ins]]
                    -- RETURNING on a conflict update can expose stored fields
                    -- omitted from both the insert list and the assignments,
                    -- including via stars or OLD/NEW aliases. Keep the target
                    -- row, not just the key. A skipped insert returns no row.
                    returningReads =
                        [ Core.ReadFact target Core.ReadData [] False
                        | isJust updateColumns
                        , not (null (AST.insertReturning ins))
                        ]
                    -- RETURNING can observe tuple history even on a plain
                    -- insert. A whole-row read alone excludes system columns.
                    historyReads =
                        [ Core.ReadFact target Core.ReadData hidden False
                        | ctxDialect ctx == PostgreSQL
                        , not (null (AST.insertReturning ins))
                        , usage <- vsRelations visitor
                        , relSpan usage == tblSpan
                        , let columns = relationColumns target usage (vsColumns visitor) [] (vsAliases visitor)
                              hidden = filter (`elem` columns) (Core.Ident "ctid" : Core.postgresHistoryColumns)
                        , not (null hidden)
                        ]
                    explicitColumns = insertInputColumns ctx ins
                    -- Keep written ON CONFLICT distinct from an OR policy
                    -- even for DO NOTHING. Each possible mutation binds
                    -- the same authored input and assignment groups.
                    explicitGroups =
                        Core.ExplicitTargetColumns explicitColumns
                            : [ Core.ConflictColumns assignmentTargets (sqliteNamedConflictArbiters ctx clause)
                              | L _ clause <- AST.insertOnConflict ins
                              , let assignmentTargets = case AST.onConflictAction clause of
                                        AST.OnConflictDoUpdate assigns _ -> assignmentColumns ctx assigns
                                        AST.OnConflictDoNothing -> []
                              ]
                    insertedColumns = insertColumns ctx ins explicitColumns
                    dw =
                        Core.DataWrite
                            { Core.dataWriteTarget = target
                            , Core.dataWriteKind = Core.InsertWrite (insertConflict ctx ins)
                            , Core.dataWriteColumns = insertedColumns
                            , Core.dataWriteUnqualifiedColumns = []
                            , Core.dataWriteExplicitTargetGroups = explicitGroups
                            , Core.dataWriteReads =
                                keyReads
                                    ++ returningReads
                                    ++ historyReads
                                    ++ defaultReads target (assignmentColumns ctx (defaultAssignments ctx updateAssignments))
                                    ++ readPartialAssignmentRoots ctx target False conflictAssignments reads1
                            , Core.dataWriteOnly = False
                            , Core.dataWriteOutput = returningOutput (AST.insertReturning ins)
                            }
                    -- INSERT input columns and possible UPDATE assignments
                    -- differ. Only the assignments can drive UPDATE triggers
                    -- and ON UPDATE foreign-key actions.
                    updateAssignments = fromMaybe conflictAssignments (AST.insertOnDuplicate ins)
                    updateColumns
                        | duckdbConflictUpdate ctx ins = Just insertedColumns
                        | null updateAssignments = Nothing
                        | otherwise = Just (dedupPreserve (assignmentColumns ctx updateAssignments))
                    updateScope
                        | ctxDialect ctx == SQLite = Core.UpdateSqliteUpsertRows
                        | otherwise = Core.UpdateFilteredRows
                    -- Carry the same authored groups into this possible
                    -- write. A rejected INSERT phase must not leave a
                    -- synthetic UPDATE recorded as if it could execute.
                    updates =
                        [ Core.WriteDataOp
                            dw
                                { Core.dataWriteKind = Core.UpdateWrite updateScope
                                , Core.dataWriteColumns = columns
                                , Core.dataWriteReads = []
                                }
                        | Just columns <- [updateColumns]
                        ]
                    -- REPLACE can delete conflicting rows before inserting. Keep
                    -- source and conflict reads before either possible mutation.
                    -- Both effects retain the authored groups: a binding
                    -- rejection happens before the implicit deletion, too.
                    insertEffects =
                        writeEffects
                            ( ctxDialect ctx `elem` [SQLite, MySQL, MariaDB]
                                && Core.dataWriteKind dw == Core.InsertWrite Core.ConflictReplace
                            )
                            dw
                    partitionBarriers =
                        [ Core.ScopedBarrier
                            Core.GlobalScope
                            Core.UnknownDMLBarrier
                            (Just "INSERT PARTITION")
                        | not (null (AST.insertPartitions ins))
                        ]
                    facts1 =
                        appendFactOps
                            ( insertEffects
                                ++ insertDefaultEffects ctx target ins insertedColumns
                                ++ updates
                                ++ assignmentDefaultEffects ctx target updateAssignments
                            )
                            (appendFactBarriers partitionBarriers (appendUnmodeledBarriers visitor excluded baseFacts))
                 in mergeNested facts1 nested

-- Look up the target's actual binding, not just its spelling. DuckDB
-- requires a base table for UPDATE and DELETE, but not a CTE of that name.
isCteAt :: VisitorState -> ByteSpan -> Bool
isCteAt visitor sp = any (\use -> relSpan use == sp && relIsCte use) (vsRelations visitor)

-- Binding checks and input reads apply before either possible mutation.
writeEffects :: Bool -> Core.DataWrite -> [Core.CatalogOp]
writeEffects False dw = [Core.WriteDataOp dw]
writeEffects True dw =
    [ Core.WriteDataOp
        dw
            { Core.dataWriteKind = Core.DeleteWrite Core.DeleteReplaceConflictRows
            , Core.dataWriteColumns = []
            }
    , Core.WriteDataOp dw {Core.dataWriteReads = []}
    ]

-- | Extract UPDATE writes per resolved target and attach source/read dependencies.
updateFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    ByteSpan ->
    AST.UpdateStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
updateFacts analyzeStmt ctx visitor stmtSpan upd baseFacts =
    let sqliteIgnore = Just AST.UpdateOrIgnore == (locValue <$> AST.updateOrAction upd)
        sqliteReplace = Just AST.UpdateOrReplace == (locValue <$> AST.updateOrAction upd)
        mysqlIgnore = any ((== AST.MutationIgnore) . locValue) (AST.updateModifiers upd)
        errorPolicy = case locValue <$> AST.updateOrAction upd of
            Just (AST.UpdateOrError policy) -> Just policy
            _ -> Nothing
        maySkip = sqliteIgnore || mysqlIgnore || isJust errorPolicy
        fromList = maybe [] (fromSources ctx) (AST.updateFrom upd)
        targetItems = updateTargetItems (AST.updateTargets upd)
        mPrimary = listToMaybe targetItems >>= tableFactorSource ctx . locValue
        initialTargets :: [(TableSource, Maybe ByteSpan)]
        initialTargets = case mPrimary of
            Just p
                -- SQLite and PostgreSQL always target the written table,
                -- not a FROM source that happens to use the same alias.
                | ctxDialect ctx `notElem` [PostgreSQL, SQLite]
                , isNothing (tsAlias p)
                , length (tsParts p) == 1
                , Just src <- findSource ctx (tsName p) fromList ->
                    [(src, Just (tsSpan p))]
            _ -> [(src, Nothing) | L _ tr <- targetItems, src <- tableWithJoinsSources ctx tr]
        targetsOf = concatMap (mapMaybe (assignmentColumnTarget . locValue) . AST.assignmentTargetNames . locValue)
        assignments = targetsOf (AST.updateAssignments upd)
        defaults = targetsOf (defaultAssignments ctx (AST.updateAssignments upd))
        -- MySQL-family unqualified write footprints are deferred because
        -- joined targets can compete for SET. A proven singleton named
        -- target nevertheless establishes an exact binding for lint,
        -- even if the assigned column has since been dropped.
        exactUnqualifiedTargets =
            [ (ref, col, [])
            | not singleWritableTarget
            , [L _ tr] <- [targetItems]
            , null (AST.tableRefJoins tr)
            , isNothing (AST.updateFrom upd)
            , Just src <- [mPrimary]
            , not (isCteAt visitor (tsSpan src))
            , Just ref <- [relationRef ctx (tsName src)]
            , (Nothing, col) <- assignments
            ]
        attributed =
            [ (src, mDesig, dedupPreserve cols, dedupPreserve unqualCols, cols)
            | (src, mDesig) <- initialTargets
            , let (cols, unqualCols) = splitCols src assignments
            , not (null cols && null unqualCols)
            ]
        nested = analyzeNested analyzeStmt ctx True (AST.StatementUpdate (L stmtSpan upd))
        excluded = mapMaybe (\(_, mD, _, _, _) -> mD) attributed
     in case attributed of
            _
                | ctxDialect ctx == DuckDB
                , Just p <- mPrimary
                , isCteAt visitor (tsSpan p) ->
                    appendFactBarriers [unknownDmlBarrier ctx (tsSpan p)] baseFacts
            [] ->
                appendFactBarriers
                    [Core.ScopedBarrier Core.GlobalScope Core.UnknownDMLBarrier (Just (TE.decodeUtf8 (unitSource ctx)))]
                    baseFacts
            _ ->
                let targetSpans = [tsSpan src | (src, _, _, _, _) <- attributed]
                    isAll =
                        not (maySkip || sqliteReplace)
                            && isNothing (AST.dmlFilterWhere (AST.updateFilter upd))
                            && isNothing (AST.updateFrom upd)
                            && length targetItems == 1
                            && all (null . AST.tableRefJoins . locValue) targetItems
                            && isNothing (AST.updateLimit upd)
                    scope
                        | sqliteReplace = Core.UpdateSqliteReplaceRows
                        | sqliteIgnore = Core.UpdateSqliteIgnoreRows
                        | Just policy <- errorPolicy = Core.UpdateSqliteErrorRows policy
                        | isAll = Core.UpdateAllRows
                        | otherwise = Core.UpdateFilteredRows
                    readFacts = updateVisitorReads visitor excluded targetSpans isAll Core.ReadData
                    -- Unlike INSERT OR IGNORE, the new row includes prior
                    -- values of unassigned columns. CHECKs, generated values
                    -- and partial indexes can therefore observe non-key writes.
                    ignoreReads ref onlyFlag =
                        let targetRow = Core.ReadFact ref Core.ReadData [] onlyFlag
                         in [targetRow | maySkip, targetRow `notElem` readFacts]
                                ++ [Core.ReadFact ref Core.ReadUniqueConflictKeys [] onlyFlag | mysqlIgnore]
                    writes =
                        concat
                            [ writeEffects
                                sqliteReplace
                                ( Core.DataWrite
                                    { Core.dataWriteTarget = ref
                                    , Core.dataWriteKind = Core.UpdateWrite scope
                                    , Core.dataWriteColumns = cols
                                    , Core.dataWriteUnqualifiedColumns = unqualCols
                                    , Core.dataWriteExplicitTargetGroups = [Core.ExplicitTargetColumns explicitColumns]
                                    , Core.dataWriteReads =
                                        [ Core.ReadFact ref Core.ReadScanOrder [] onlyFlag
                                        | sqliteReplace || errorPolicy == Just Core.SqliteFail
                                        ]
                                            ++ [Core.ReadFact ref Core.ReadColumnDefaults [] onlyFlag | sqliteReplace]
                                            ++ ignoreReads ref onlyFlag
                                            ++ defaultReads ref (dedupPreserve writtenDefaults ++ dedupPreserve unqualifiedDefaults)
                                            ++ readPartialAssignmentRoots ctx ref onlyFlag (AST.updateAssignments upd) readFacts
                                    , Core.dataWriteOnly = onlyFlag
                                    , Core.dataWriteOutput = returningOutput (AST.updateReturning upd)
                                    }
                                )
                                ++ if ctxDialect ctx == MariaDB
                                    then assignedDefaultEffects ref (writtenDefaults ++ unqualifiedDefaults)
                                    else assignmentDefaultEffects ctx ref (AST.updateAssignments upd)
                            | (src, _, cols, unqualCols, explicitColumns) <- attributed
                            , let onlyFlag = tsOnly src
                                  (writtenDefaults, unqualifiedDefaults) = splitCols src defaults
                            , Just ref <- [relationRef ctx (tsName src)]
                            ]
                 in mergeNestedWithWrites
                        (isJust (AST.updateWith upd))
                        nested
                        writes
                        ( appendUnmodeledBarriers
                            visitor
                            excluded
                            baseFacts {Core.factExactColumnRefs = Core.factExactColumnRefs baseFacts ++ exactUnqualifiedTargets}
                        )
    where
        assignmentColumnTarget astName = do
            folded <- nameParts ctx IdentColumn astName
            (_, colIdent) <- unsnoc folded
            (qualParts, _) <- unsnoc (AST.nameParts astName)
            let qual = [canonicalIdentText ctx IdentRelation (locValue p) | p <- qualParts]
            pure (if null qual then Nothing else Just qual, colIdent)
        -- Resolve each written target once, retaining repeats for binder
        -- checks. The effective write/default footprints deduplicate them.
        splitCols src = foldr step ([], [])
            where
                step (Nothing, c) (cs, ucs)
                    -- With a single writable target, FROM sources do not
                    -- compete for SET. A partial column list (for example
                    -- an inherited or CTAS table) must not discard a write.
                    | singleWritableTarget = (c : cs, ucs)
                    | otherwise = (cs, c : ucs)
                step (Just qual, c) (cs, ucs)
                    | sourceMatchesQualifier src qual = (c : cs, ucs)
                    | otherwise = (cs, ucs)

        singleWritableTarget =
            not (isSupported (dmlMultiTableUpdate (gramDml (dialectGrammar (ctxProfile ctx)))))

sourceMatchesQualifier :: TableSource -> [Text] -> Bool
sourceMatchesQualifier src qual = case tsAlias src of
    Just al -> qual == [al]
    Nothing ->
        qual == tsParts src
            || (length qual == 1 && listToMaybe (reverse (tsParts src)) == listToMaybe qual)

-- | Extract DELETE target writes, reads, barriers, and nested DML facts.
deleteFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    ByteSpan ->
    AST.DeleteStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
deleteFacts analyzeStmt ctx visitor stmtSpan del baseFacts =
    let fromList = maybe [] (fromSources ctx) (AST.deleteFromTables del <|> AST.deleteUsing del)
        targets =
            if null (AST.deleteTargets del)
                then
                    [ (src {tsOnly = AST.deleteOnly del}, Nothing)
                    | Just src <- [sourceFromName ctx (locSpan (AST.deleteTable del)) (locValue (AST.deleteTable del))]
                    ]
                else
                    [ (src, Just sp)
                    | L _ dt <- AST.deleteTargets del
                    , let L sp name = AST.deleteTargetName dt
                    , Just src <- [findSource ctx name fromList <|> sourceFromName ctx sp name]
                    ]
        resolved =
            mapMaybe
                (\(src, _) -> (,tsOnly src) <$> relationRef ctx (tsName src))
                targets
        nested = analyzeNested analyzeStmt ctx True (AST.StatementDelete (L stmtSpan del))
        excluded = mapMaybe snd targets
     in case resolved of
            _
                | ctxDialect ctx == DuckDB
                , isCteAt visitor (locSpan (AST.deleteTable del)) ->
                    appendFactBarriers [unknownDmlBarrier ctx (locSpan (AST.deleteTable del))] baseFacts
            [] ->
                appendFactBarriers
                    [Core.ScopedBarrier Core.GlobalScope Core.UnknownDMLBarrier (Just (TE.decodeUtf8 (unitSource ctx)))]
                    baseFacts
            _ ->
                let readFacts = visitorReads visitor excluded Core.ReadData
                    -- Even without WHERE, a join can have unmatched rows
                    -- and DELETE IGNORE can leave protected parent rows.
                    delScope
                        | not (any ((== AST.MutationIgnore) . locValue) (AST.deleteModifiers del))
                        , isNothing (AST.deleteFromTables del)
                        , isNothing (AST.deleteUsing del)
                        , isNothing (AST.dmlFilterWhere (AST.deleteFilter del))
                        , isNothing (AST.deleteLimit del) =
                            Core.DeleteAllRows
                        | otherwise = Core.DeleteFilteredRows
                    writes =
                        [ Core.WriteDataOp
                            Core.DataWrite
                                { Core.dataWriteTarget = ref
                                , Core.dataWriteKind = Core.DeleteWrite delScope
                                , Core.dataWriteColumns = []
                                , Core.dataWriteUnqualifiedColumns = []
                                , Core.dataWriteExplicitTargetGroups = []
                                , Core.dataWriteReads = readFacts
                                , Core.dataWriteOnly = onlyFlag
                                , Core.dataWriteOutput = returningOutput (AST.deleteReturning del)
                                }
                        | (ref, onlyFlag) <- resolved
                        ]
                 in mergeNestedWithWrites
                        (isJust (AST.deleteWith del))
                        nested
                        writes
                        (appendUnmodeledBarriers visitor excluded baseFacts)

-- | Read the actual cutoff and keep the history effect separate from live DML.
deleteHistoryFacts ::
    AnalysisContext -> VisitorState -> AST.DeleteHistoryStmt -> Core.SemanticFacts -> Core.SemanticFacts
deleteHistoryFacts ctx visitor del baseFacts =
    let L tableSpan table = AST.deleteHistoryTable del
        cutoffReads = visitorReads visitor [tableSpan] Core.ReadData
        facts = appendUnmodeledBarriers visitor [tableSpan] baseFacts
     in case relationRef ctx table of
            Just target
                | not (isCteAt visitor tableSpan) ->
                    appendFactOps [Core.PurgeMariaDBHistoryOp target cutoffReads] facts
            _ ->
                appendFactBarriers
                    [ Core.ScopedBarrier
                        Core.GlobalScope
                        Core.MariaDBDeleteHistoryBarrier
                        (Just "unresolved history purge target")
                    ]
                    (appendFactOps (map Core.ReadOp cutoffReads) facts)

-- | Extract MERGE target writes and source reads, retaining nested DML effects.
mergeFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    ByteSpan ->
    AST.MergeStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
mergeFacts analyzeStmt ctx visitor stmtSpan m baseFacts =
    let L tblSpan tblName = AST.mergeTarget m
        nested = analyzeNested analyzeStmt ctx True (AST.StatementMerge (L stmtSpan m))
     in case relationRef ctx tblName of
            Nothing -> appendFactBarriers [unknownDmlBarrier ctx tblSpan] baseFacts
            Just target ->
                let readFacts = visitorReads visitor [] Core.ReadData
                    assigns =
                        concat [xs | L _ cl <- AST.mergeClauses m, AST.MergeUpdate xs <- [AST.mergeClauseAction cl]]
                    sourceRef = AST.mergeShapeSource (locValue (AST.mergeSource m)) >>= physical
                    physical (L sp name)
                        | isCteAt visitor sp = Nothing
                        | otherwise = relationRef ctx name
                    arms = mapMaybe (mergeArm ctx sourceRef . AST.mergeClauseAction . locValue) (AST.mergeClauses m)
                    -- An INSERT arm can also write omitted columns via defaults.
                    -- An update-only MERGE needs just its affected key groups.
                    insertKeys =
                        [ Core.ReadFact target Core.ReadUniqueConflictKeys [] (AST.mergeOnly m)
                        | any isInsert arms
                        ]
                    isInsert = \case
                        Core.MergeAdds {} -> True
                        Core.MergeAddsPosition {} -> True
                        Core.MergeAddsFrom {} -> True
                        _ -> False
                    sourceRows =
                        [ Core.ReadFact ref Core.ReadData [] False
                        | arm <- arms
                        , Just ref <- case arm of
                            Core.MergeSetsFrom _ input -> [input]
                            Core.MergeAddsFrom _ input -> [input]
                            _ -> []
                        ]
                    dw =
                        Core.DataWrite
                            { Core.dataWriteTarget = target
                            , Core.dataWriteKind = Core.MergeWrite arms
                            , Core.dataWriteColumns = Core.mergeArmColumns arms
                            , Core.dataWriteUnqualifiedColumns = []
                            , Core.dataWriteExplicitTargetGroups = []
                            , Core.dataWriteReads =
                                sourceRows
                                    ++ insertKeys
                                    ++ readPartialAssignmentRoots ctx target (AST.mergeOnly m) assigns readFacts
                            , Core.dataWriteOnly = AST.mergeOnly m
                            , Core.dataWriteOutput = returningOutput (AST.mergeReturning m)
                            }
                    defaultOps =
                        [ Core.EvaluateColumnDefaults target (Core.DefaultsExcept (Core.SuppliedNames supplied))
                        | ctxDialect ctx == DuckDB
                        , L _ clause <- AST.mergeClauses m
                        , supplied <- case AST.mergeClauseAction clause of
                            AST.MergeInsertByName cols -> [map (canonicalIdent ctx IdentColumn) cols]
                            AST.MergeInsertDefaultValues -> [[]]
                            AST.MergeInsert cols vals
                                | not (null cols) ->
                                    [ [ canonicalIdent ctx IdentColumn (locValue col)
                                      | (col, val) <- zip cols vals
                                      , locValue val /= AST.ExprDefault
                                      ]
                                    ]
                                | any ((== AST.ExprDefault) . locValue) vals -> [[]]
                            _ -> []
                        ]
                    facts1 =
                        appendFactOps
                            (Core.WriteDataOp dw : defaultOps ++ assignmentDefaultEffects ctx target assigns)
                            (appendUnmodeledBarriers visitor [] baseFacts)
                 in mergeNested facts1 nested

returningOutput :: [a] -> Core.DmlOutput
returningOutput [] = Core.NoDmlOutput
returningOutput _ = Core.DmlReturning

mergeArm ::
    AnalysisContext -> Maybe Core.NameRef -> AST.MergeAction -> Maybe (Core.MergeArm Core.Ident)
mergeArm ctx sourceRef = \case
    AST.MergeUpdate assigns -> Just (Core.MergeSets (assignmentColumns ctx assigns))
    AST.MergeUpdateByName cols -> Just (Core.MergeSets (map (canonicalIdent ctx IdentColumn) cols))
    AST.MergeInsertByName cols -> Just (Core.MergeAdds (map (canonicalIdent ctx IdentColumn) cols))
    AST.MergeUpdateByPosition width -> Just (Core.MergeSetsPosition width)
    AST.MergeInsertByPosition width -> Just (Core.MergeAddsPosition width)
    AST.MergeInsertFrom mode -> Just (Core.MergeAddsFrom mode sourceRef)
    AST.MergeUpdateFrom mode -> Just (Core.MergeSetsFrom mode sourceRef)
    AST.MergeInsert cols _ -> Just (Core.MergeAdds (map (canonicalIdent ctx IdentColumn . locValue) cols))
    AST.MergeInsertDefaultValues -> Just (Core.MergeAdds [])
    AST.MergeDelete -> Just Core.MergeRemoves
    AST.MergeDoNothing -> Nothing

-- | Convert each resolved TRUNCATE target into a write fact with its modifiers.
truncateFacts :: AnalysisContext -> AST.TruncateStmt -> Core.SemanticFacts -> Core.SemanticFacts
truncateFacts ctx tr baseFacts
    | null (AST.truncateTargets tr) =
        appendFactBarriers
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnknownTruncateBarrier
                (Just (TE.decodeUtf8 (unitSource ctx)))
            ]
            baseFacts
    | otherwise =
        foldl' step (appendFactBarriers restartBarriers baseFacts) (AST.truncateTargets tr)
    where
        behavior =
            if AST.truncateBehavior tr == Just AST.DropCascade
                then Core.TruncateCascade
                else Core.TruncateRestrict
        identity =
            if AST.truncateRestartIdentity tr == Just True
                then Core.RestartIdentity
                else Core.ContinueIdentity
        -- The catalog does not know which sequences the targets (including
        -- inherited and cascaded tables) own. Sequence consumers need an
        -- ordering edge even when they never touch a truncated table.
        restartBarriers =
            [ Core.ScopedBarrier
                Core.GlobalScope
                Core.UnmodeledSequenceOwnershipBarrier
                (Just "TRUNCATE RESTART IDENTITY resets owned PostgreSQL sequences")
            | ctxDialect ctx == PostgreSQL && identity == Core.RestartIdentity
            ]
        step acc (L _ targetItem) =
            let L sp tblName = AST.truncateTargetName targetItem
             in case relationRef ctx tblName of
                    Just target ->
                        appendFactOps
                            [ Core.WriteDataOp
                                Core.DataWrite
                                    { Core.dataWriteTarget = target
                                    , Core.dataWriteKind = Core.TruncateWrite behavior identity
                                    , Core.dataWriteColumns = []
                                    , Core.dataWriteUnqualifiedColumns = []
                                    , Core.dataWriteExplicitTargetGroups = []
                                    , Core.dataWriteReads = []
                                    , Core.dataWriteOnly = AST.truncateTargetOnly targetItem
                                    , Core.dataWriteOutput = Core.NoDmlOutput
                                    }
                            ]
                            acc
                    Nothing ->
                        appendFactBarriers
                            [ Core.ScopedBarrier
                                Core.GlobalScope
                                Core.UnknownTruncateBarrier
                                (Just (TE.decodeUtf8 (unsafeSliceSource ctx sp)))
                            ]
                            acc

-- | Extract COPY table/query reads or writes and fence unmodeled external effects.
copyFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    AST.CopyStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
copyFacts analyzeStmt ctx visitor cp baseFacts =
    let externalEffect = case AST.copyDirection cp of
            AST.CopyTo -> "COPY writes to an external destination"
            AST.CopyFrom -> "COPY reads from an external source"
        extBarriers =
            [ Core.ScopedBarrier Core.GlobalScope Core.UnknownStatementBarrier (Just externalEffect)
            | isExternal (AST.copyTarget cp)
            ]
        acc0 = appendFactBarriers extBarriers baseFacts
     in case (AST.copyDirection cp, AST.copySource cp) of
            (AST.CopyTo, AST.CopySourceTable tbl cols) ->
                copyTableReadFacts ctx tbl cols acc0
            (AST.CopyTo, AST.CopySourceQuery q) ->
                copyQueryReadFacts analyzeStmt ctx visitor q acc0
            (AST.CopyFrom, AST.CopySourceTable tbl cols) ->
                copyTableWriteFacts ctx tbl cols acc0
            (AST.CopyFrom, AST.CopySourceQuery (L sp _)) ->
                appendFactBarriers [unknownDmlBarrier ctx sp] acc0
    where
        isExternal (AST.CopyFile _) = True
        isExternal (AST.CopyProgram _) = True
        isExternal _ = False

copyTableReadFacts ::
    AnalysisContext ->
    Located AST.Name ->
    [Located AST.NamePart] ->
    Core.SemanticFacts ->
    Core.SemanticFacts
copyTableReadFacts ctx (L sp tblName) cols acc =
    let colIdents = map (canonicalIdent ctx IdentColumn . locValue) cols
     in case relationRef ctx tblName of
            Just target ->
                appendFactOps
                    [Core.ReadOp (Core.ReadFact target Core.ReadData colIdents False)]
                    acc
            Nothing -> appendFactBarriers [unknownDmlBarrier ctx sp] acc

copyTableWriteFacts ::
    AnalysisContext ->
    Located AST.Name ->
    [Located AST.NamePart] ->
    Core.SemanticFacts ->
    Core.SemanticFacts
copyTableWriteFacts ctx (L sp tblName) cols acc =
    let colIdents = map (canonicalIdent ctx IdentColumn . locValue) cols
     in case relationRef ctx tblName of
            Just target ->
                appendFactOps
                    [ Core.WriteDataOp
                        Core.DataWrite
                            { Core.dataWriteTarget = target
                            , Core.dataWriteKind = Core.InsertWrite Core.ConflictError
                            , Core.dataWriteColumns = colIdents
                            , Core.dataWriteUnqualifiedColumns = []
                            , Core.dataWriteExplicitTargetGroups = []
                            , Core.dataWriteReads = []
                            , Core.dataWriteOnly = False
                            , Core.dataWriteOutput = Core.NoDmlOutput
                            }
                    ]
                    acc
            Nothing -> appendFactBarriers [unknownDmlBarrier ctx sp] acc

copyQueryReadFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    Located AST.Query ->
    Core.SemanticFacts ->
    Core.SemanticFacts
copyQueryReadFacts analyzeStmt ctx visitor q acc =
    let nested = analyzeNested analyzeStmt ctx False (AST.StatementQuery q)
        readFacts = visitorReads visitor [] Core.ReadData
        acc1 = appendFactOps (map Core.ReadOp readFacts) acc
     in mergeNested (appendUnmodeledBarriers visitor [] acc1) nested

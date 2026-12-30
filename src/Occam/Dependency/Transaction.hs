{-# LANGUAGE OverloadedLabels #-}

-- | Transaction frames, savepoints, rollback/restore, and on-commit actions.
module Occam.Dependency.Transaction (
    createFrame,
    ensureFrame,
    ensureFrameForOps,
    finishStatement,
    settleAutocommit,
    applyTxEffects,
    preserveDeferredChecks,
    preserveSetConstraints,
    setConstraintsMayAbort,
    preserveTransactionBoundaries,
    applyTxEffect,
    savepoint,
    rollbackTo,
    releaseSavepoint,
    commitFrame,
    rollbackFrame,
    applyOnCommit,
    restoreCatalog,
    restoreRelationMap,
    nonTransactionalRelation,
    stripRelationRestored,
    restoreIndexMap,
    nonTransactionalIndex,
    indexTransactionalIn,
    stripIndexRestored,
    restoreTriggerMap,
    nonTransactionalTrigger,
    triggerTransactionalIn,
    stripTriggerRestored,
    restoreSequenceMap,
    stripSequenceRestored,
    restoreConstraintMap,
    nonTransactionalConstraint,
    constraintTransactionalIn,
    stripConstraintRestored,
    restoreDefinitionMap,
    stripDefinitionRestored,
    restoreTypeMap,
    stripTypeRestored,
    restoreDomainMap,
    stripDomainRestored,
    restoreStatisticsMap,
    stripStatisticsRestored,
) where

import Control.Applicative ((<|>))
import Data.Either (isLeft)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Occam.Core.Schema (
    Constraint (ForeignKeyConstraint),
    DropMode (..),
    ForeignKey (..),
    Ident,
    Name (..),
    NameRef (..),
    OnCommitAction (..),
    RelationKind (TableRelation),
    TableRollbackPolicy (..),
 )
import Occam.Core.Semantics (
    BarrierReason (
        DeferredForeignKeyBarrier,
        PostgreSQLTransactionBoundaryBarrier,
        UnsupportedTransactionBarrier
    ),
    BarrierScope (GlobalScope, TransactionStateScope),
    BeginPolicy (..),
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic, SQLiteMain),
    SavepointReleasePolicy (..),
    ScopedBarrier (..),
    SessionValue (..),
    TxEffect (..),
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Drop (removeRelationCascade)
import Occam.Dependency.Query (constraintNameIdent, relationDefinitionDeps)
import Occam.Dependency.Resolve (defaultObjectPath)
import Occam.Dependency.State (
    BarrierKey (RelationBarrierKey, SqliteFailedVacuumKey),
    Catalog (..),
    ConstraintKey,
    ConstraintState (..),
    ConstraintTimingOverrides (..),
    DefinitionState (..),
    DependencyWitness (..),
    DomainState (..),
    DuckMacroState (..),
    Eval (..),
    IndexKey,
    IndexState (..),
    RelationKey (..),
    RelationState (..),
    Savepoint (..),
    ScanState (..),
    SequenceKey,
    SequenceState (..),
    SessionState (..),
    StatisticsState (..),
    TriggerKey,
    TriggerState (..),
    TxFrame (..),
    TypeState (..),
    addBarrier,
    addDeps,
    addWitnessedDeps,
    clearTransactionSession,
    effectiveNamespacePrefix,
    lookupRelation,
    rebuildChildRelations,
    rebuildForeignKeys,
    rebuildRelationsByLast,
    relColumns,
    transactionActive,
    transactionOpener,
 )
import Occam.Dependency.State.Catalog (rebuildPgBackingNames)
import Optics.Core ((%~), (&), (.~), (?~))

-- | Snapshot catalog/session state in a fresh frame and allocate its frame ID.
createFrame :: ScanState -> Bool -> Maybe StatementId -> (TxFrame, ScanState)
createFrame state explicit begin =
    let identifier = scanNextFrameId state
        frame =
            TxFrame
                { frameId = identifier
                , frameExplicit = explicit
                , frameNesting = 1
                , frameBegin = begin
                , frameCatalog = scanCatalog state
                , frameSession = scanSession state
                , frameSavepoints = []
                , framePgSequenceWrites = Map.empty
                , frameDeferredCheck = False
                }
     in (frame, state {scanNextFrameId = identifier + 1})

-- | Return the active frame, creating one when the transaction stack is empty.
ensureFrame :: ScanState -> (ScanState, TxFrame)
ensureFrame state =
    case scanTransactions state of
        frame : _ -> (state, frame)
        [] ->
            let (frame, state') =
                    createFrame state (not (sessAutocommit (scanSession state))) Nothing
             in (state' {scanTransactions = [frame]}, frame)

-- | Ensure a transaction frame exists before applying catalog operations.
ensureFrameForOps :: ScanState -> ScanState
ensureFrameForOps = fst . ensureFrame

-- | Close an implicit autocommit frame after a statement or open one when autocommit is off.
finishStatement :: StatementId -> ScanState -> ScanState
finishStatement sid state =
    case scanTransactions state of
        frame : _
            | not (frameExplicit frame)
            , null (frameSavepoints frame)
            , sessAutocommit (scanSession state) ->
                finishStatement sid (commitFrame sid state)
        []
            | not (sessAutocommit (scanSession state)) ->
                let (frame, state') = createFrame state False Nothing
                 in state' {scanTransactions = [frame]}
        _ -> state

-- | Commit or create an implicit frame when a statement changes autocommit mode.
settleAutocommit :: StatementId -> ScanState -> ScanState -> ScanState
settleAutocommit sid prior next
    | sessAutocommit (scanSession prior) == sessAutocommit (scanSession next) = next
    | sessAutocommit (scanSession next) =
        case scanTransactions next of
            frame : _ | not (frameExplicit frame) -> commitFrame sid next
            _ -> next
    | otherwise =
        case scanTransactions next of
            [] ->
                let (frame, state') = createFrame next False Nothing
                 in state' {scanTransactions = [frame]}
            _ -> next

{- | Apply transaction controls and retain the statements that make each
control valid when replayed as part of a backward slice.
-}
applyTxEffects :: StatementId -> [TxEffect] -> ScanState -> (ScanState, Set StatementId)
applyTxEffects sid effects state = foldl' step (state, Set.empty) effects
    where
        step (current, deps) effect =
            let next = applyTxEffect sid current effect
                closed = transactionActive current && not (transactionActive next)
                closedDuckBlock
                    | closed
                    , sessDefaultRelationSchema (scanSession current) == Just DuckDBMain
                    , endsBlock effect =
                        transactionOpener current
                    | otherwise = Nothing
                tracked
                    | closed
                        || (sessDefaultRelationSchema (scanSession current) == Just PostgreSQLPublic && endsBlock effect) =
                        next
                            { scanLastTransactionExit = Just sid
                            , scanDuckDBClosedTransactions =
                                case closedDuckBlock of
                                    Just opener -> Map.insert opener sid (scanDuckDBClosedTransactions next)
                                    Nothing -> scanDuckDBClosedTransactions next
                            }
                    | otherwise = next
                required = prerequisite current effect
                -- A failed VACUUM does not change rows, but dropping the
                -- failing statement at a rollback loses its observed error.
                failureDeps = case (effect, required) of
                    (TxRollbackAll, Just opener) -> vacuumFailures opener
                    (TxRollbackTo _, Just opener) -> vacuumFailures opener
                    _ -> Set.empty
                vacuumFailures opener =
                    snd (Set.split opener (Map.findWithDefault Set.empty SqliteFailedVacuumKey (scanTouchers current)))
             in (tracked, maybe deps (`Set.insert` deps) required <> failureDeps)
        -- A selected opener must not nest inside an independently retained
        -- BEGIN. Select only the previous real close; it selects its own
        -- opener, so the chain is linear and keeps no transaction bodies.
        prerequisite current (TxBegin _)
            | sessDefaultRelationSchema (scanSession current) == Just DuckDBMain
            , not (transactionActive current) =
                snd <$> Map.lookupMax (scanDuckDBClosedTransactions current)
        prerequisite current effect = do
            frame <- listToMaybe (scanTransactions current)
            let saved name = savepointStatement <$> find ((== name) . savepointName) (frameSavepoints frame)
                opener = transactionOpener current
            case effect of
                TxCommit _ -> opener
                TxRollbackAll -> opener
                TxRollbackTo name -> saved name
                TxReleaseSavepoint name -> saved name
                TxSavepoint _ -> opener
                TxSetConstraints {} -> opener
                _ -> Nothing

-- An explicit close also splits a PostgreSQL simple-query batch
-- when the transaction immediately before it had no BEGIN.
endsBlock :: TxEffect -> Bool
endsBlock (TxCommit _) = True
endsBlock TxRollbackAll = True
endsBlock _ = False

-- | Apply one transaction effect to scan state.
applyTxEffect :: StatementId -> ScanState -> TxEffect -> ScanState
applyTxEffect sid state (TxBegin policy) = applyTxBegin sid policy state
applyTxEffect sid state (TxCommit chain) = applyTxCommit sid chain state
applyTxEffect sid state TxRollbackAll = rollbackFrame sid state
applyTxEffect sid state (TxRollbackTo name) = rollbackTo sid name state
applyTxEffect sid state (TxSavepoint name) = savepoint sid name state
applyTxEffect sid state (TxReleaseSavepoint name) = releaseSavepoint sid name state
applyTxEffect _ state (TxSetReadOnly value) =
    state {scanSession = session {sessTxVariables = txVars'}}
    where
        session = scanSession state
        txVars' = Map.insert "transaction_read_only" (SessionBool value) (sessTxVariables session)
applyTxEffect sid state (TxSetConstraints mRefs deferred)
    | not (transactionActive state) = state
    | otherwise = case mRefs of
        Nothing ->
            let session = scanSession state
                overrides =
                    ConstraintTimingOverrides
                        { ctoDefaultDeferred = Just (deferred, sid)
                        , ctoNamedOverrides = Map.empty
                        }
             in state {scanSession = session {sessTxConstraintModes = overrides}}
        Just refs ->
            let resolved = map (resolveConstraintTarget (scanSession state) (scanCatalog state)) refs
             in case sequence resolved of
                    Right keys ->
                        let session = scanSession state
                            overrides = sessTxConstraintModes session
                            named' =
                                foldl'
                                    (\acc (key, _) -> Map.insert key (deferred, sid) acc)
                                    (ctoNamedOverrides overrides)
                                    (concat keys)
                            overrides' = overrides {ctoNamedOverrides = named'}
                         in state {scanSession = session {sessTxConstraintModes = overrides'}}
                    Left _
                        | deferred ->
                            state
                                { scanTransactions = case scanTransactions state of
                                    frame : rest -> frame {frameDeferredCheck = True} : rest
                                    frames -> frames
                                }
                        | otherwise -> state

-- SET CONSTRAINTS operates on all matching constraints in the selected
-- schema, not just foreign keys. Only the explicitly named deferrable FK
-- subset is modeled. The first match across multiple search-path entries
-- would also require preserving negative name-slot history in earlier schemas.
resolveConstraintTarget ::
    SessionState -> Catalog -> NameRef -> Either Text [(ConstraintKey, ConstraintState)]
resolveConstraintTarget session catalog (NameRef (Name parts) _temp) =
    case parts of
        [cname] -> case constraintPath of
            [Name [schema]] -> pick schema cname
            _ -> Left "unresolved SET CONSTRAINTS search path"
        [schema, cname] -> pick schema cname
        _ -> Left "unresolvable SET CONSTRAINTS target"
    where
        constraintPath = case effectiveNamespacePrefix session of
            [] -> defaultObjectPath session
            prefix -> [Name prefix]
        relationSchema (RelationKey _ (Name relParts)) = case relParts of
            [schema, _] -> Just schema
            _ -> Nothing
        pick schema cname =
            let named =
                    [ (key, st)
                    | (key, st) <- Map.toList (catalogConstraints catalog)
                    , constraintNameIdent (constraintValue st) == Just cname
                    ]
             in case filter (inSchema schema) named of
                    [] -> Left "unresolved SET CONSTRAINTS target"
                    matches
                        | not completeConstraintInventory -> Left "incomplete SET CONSTRAINTS catalog inventory"
                        | any uncertainOwner named -> Left "uncertain SET CONSTRAINTS owner schema"
                        | any (unresolvedName schema) (Map.toList (catalogConstraints catalog)) ->
                            Left "unresolved generated constraint name in SET CONSTRAINTS schema"
                        | catalogNextConstraint catalog /= Map.size (catalogConstraints catalog) ->
                            Left "SET CONSTRAINTS may depend on removed constraint names"
                        | hasOtherSchemaWrites matches ->
                            Left "SET CONSTRAINTS may depend on previous constraint name changes"
                        | otherwise -> traverse validate matches
        -- The authoritative table-constraint map does not include every
        -- PostgreSQL source of constraint names. Keep this exact selector
        -- confined to ordinary explicit definitions, with no opaque catalog
        -- mutation or known domain/trigger inventory or named releases.
        completeConstraintInventory =
            isNothing (catalogOpaqueDdlHorizon catalog)
                && Map.null (catalogDomains catalog)
                && Map.null (catalogTriggers catalog)
                && Map.null (catalogOwnedReleases catalog)
                && all explicitTable (Map.elems (catalogRelations catalog))
        explicitTable rel =
            relKind rel == TableRelation
                && isJust (relDefinition rel)
                && not (relFromQuery rel || relOpaqueLike rel)
                && Set.null (relCreationFallbacks rel)
                && Set.null (relPartitionParents rel)
                && Set.null (relInheritParents rel)
        unresolvedName schema entry@(_, st) =
            (inSchema schema entry || uncertainOwner entry)
                && isNothing (constraintNameIdent (constraintValue st))
        -- The existing ordinal allocator is monotone across deletion/rollback;
        -- the inventory size mismatch above is an uncertainty test, not a new
        -- name index. Renames can retain the ordinal. We may keep known schema
        -- writes of selected owners, but cannot resolve absent names on other
        -- owners without their name-event history.
        hasOtherSchemaWrites matches =
            let owners = Set.fromList (map (constraintStateTable . snd) matches)
             in any
                    (\(key, rel) -> Set.notMember key owners && not (Set.null (relSchemaWrites rel)))
                    (Map.toList (catalogRelations catalog))
        inSchema schema = (== Just schema) . relationSchema . constraintStateTable . snd
        uncertainOwner (_, st) =
            let owner = constraintStateTable st
             in relationKeyTemp owner
                    || isNothing (relationSchema owner)
                    || case lookupRelation catalog owner of
                        Just relation -> not (Set.null (relCreationFallbacks relation))
                        Nothing -> True
        validate entry@(_, st) = case constraintValue st of
            ForeignKeyConstraint fk | foreignKeyDeferrable fk -> Right entry
            _ -> Left "SET CONSTRAINTS target is not a modeled deferrable foreign key"

applyTxBegin :: StatementId -> BeginPolicy -> ScanState -> ScanState
applyTxBegin sid policy state = case scanTransactions state of
    [] ->
        let (frame, state') = createFrame state True (Just sid)
         in state' {scanTransactions = [frame]}
    frame : rest
        | policy == BeginCommitActive ->
            -- Commit pending transaction before starting a fresh one under BeginCommitActive.
            applyTxBegin sid BeginIgnore (commitFrame sid state)
        | not (frameExplicit frame) ->
            let nesting = if policy == BeginIgnore then frameNesting frame + 1 else frameNesting frame
                frame' = frame {frameExplicit = True, frameBegin = Just sid, frameNesting = nesting}
             in state {scanTransactions = frame' : rest}
        | policy == BeginIgnore ->
            state {scanTransactions = frame {frameNesting = frameNesting frame + 1} : rest}
        | otherwise -> state

applyTxCommit :: StatementId -> Bool -> ScanState -> ScanState
applyTxCommit sid chain state = case scanTransactions state of
    frame : rest
        | frameNesting frame > 1 ->
            state {scanTransactions = frame {frameNesting = frameNesting frame - 1} : rest}
    _ ->
        let state' = commitFrame sid state
         in if chain
                then
                    let (frame, state'') = createFrame state' True (Just sid)
                     in state'' {scanTransactions = frame : scanTransactions state'}
                else state'

-- | Save catalog and session snapshots under a named savepoint.
savepoint :: StatementId -> Ident -> ScanState -> ScanState
savepoint sid name state =
    let (state1, frame) = ensureFrame state
        saved =
            Savepoint
                { savepointName = name
                , savepointCatalog = scanCatalog state1
                , savepointSession = scanSession state1
                , savepointStatement = sid
                }
        frame1 = frame {frameSavepoints = saved : frameSavepoints frame}
     in state1 {scanTransactions = frame1 : drop 1 (scanTransactions state1)}

{- | Transaction-local overrides always rewind. Connection settings
such as USE can outlive both full and savepoint rollback.
-}
restoreSettings :: SessionState -> SessionState -> SessionState
restoreSettings current saved
    -- SQLite rewinds database-header writes, not connection attachment lifetimes.
    -- In particular, a DETACH attempt may outlive rollback whether it succeeded
    -- or was blocked by a read lock; retain the evidence, not a guessed outcome.
    | sessDefaultRelationSchema current == Just SQLiteMain =
        saved
            { sessAttachedSchemas = sessAttachedSchemas current
            , sessAttachedBy = sessAttachedBy current
            , sessDetachedBy = sessDetachedBy current
            , sessOpaqueAttachBy = sessOpaqueAttachBy current
            , sessSqliteAttachmentEvent = sessSqliteAttachmentEvent current
            , sessSqliteTempStoreChange = sessSqliteTempStoreChange current
            , sessSqlitePossibleAliasedHeaders = sessSqlitePossibleAliasedHeaders current
            }
    | sessSettingsSurviveRollback current =
        current
            { sessTxNamespacePrefix = sessTxNamespacePrefix saved
            , sessTxSearchPath = sessTxSearchPath saved
            , sessTxSessionUser = sessTxSessionUser saved
            , sessTxCurrentUser = sessTxCurrentUser saved
            , sessTxVariables = sessTxVariables saved
            , sessTxConstraintModes = sessTxConstraintModes saved
            }
    | otherwise = saved

-- | Restore catalog/session state to a savepoint while retaining that savepoint.
rollbackTo :: StatementId -> Ident -> ScanState -> ScanState
rollbackTo sid name state =
    case scanTransactions state of
        [] -> state
        frame : rest ->
            case break ((== name) . savepointName) (frameSavepoints frame) of
                (_, []) -> state
                (_, saved : older) ->
                    let catalog1 =
                            restoreFrameCatalog sid frame (savepointCatalog saved) (scanCatalog state)
                        session1 = restoreSettings (scanSession state) (savepointSession saved)
                        frame1 = frame {frameSavepoints = saved : older}
                     in state
                            { scanCatalog = catalog1
                            , scanSession = session1
                            , scanTransactions = frame1 : rest
                            }

{- | Release according to the dialect: either the named savepoint alone or
the named savepoint and all newer savepoints in the frame.
-}
releaseSavepoint :: StatementId -> Ident -> ScanState -> ScanState
releaseSavepoint sid name state =
    case scanTransactions state of
        [] -> state
        frame : rest ->
            case break ((== name) . savepointName) (frameSavepoints frame) of
                (_, []) -> state
                (newer, _released : older) ->
                    let remaining = case sessSavepointRelease (scanSession state) of
                            ReleaseNamedSavepoint -> newer ++ older
                            ReleaseSavepointSuffix -> older
                        outerRelease =
                            sessSavepointRelease (scanSession state) == ReleaseSavepointSuffix
                                && not (frameExplicit frame)
                                && null remaining
                        frame1 = frame {frameSavepoints = remaining}
                        state1 = state {scanTransactions = frame1 : rest}
                     in if outerRelease
                            then commitFrame sid state1
                            else state1

-- The write may precede its repair. At the actual end of an affected
-- frame (including an outer SQLite RELEASE), keep mutations since the
-- opener. This also covers a repair routed through a trigger, a renamed
-- table or a savepoint rollback. No forward edge or global prefix fence.
preserveDeferredChecks :: ScanState -> ScanState -> Eval -> Eval
preserveDeferredChecks before after eval
    | frame : _ <- scanTransactions before
    , frameDeferredCheck frame
    , (frameId <$> listToMaybe (scanTransactions after)) /= Just (frameId frame)
    , Just opener <- transactionOpener before =
        let changes = snd (Set.split opener (scanCatalogChanges before))
            deps = Set.insert opener changes
         in addBarrier
                (ScopedBarrier TransactionStateScope DeferredForeignKeyBarrier Nothing)
                (addWitnessedDeps deps [(ConservativeTransactionWitness, deps)] eval)
    | otherwise = eval

-- A deferred write might still have a failing check when IMMEDIATE is
-- requested. The frame's evidence is deliberately monotone, not a proof of
-- a pending violation (writes can repair one, and savepoints can rewind it).
retroactiveConstraintCheckOpener :: ScanState -> [TxEffect] -> Maybe StatementId
retroactiveConstraintCheckOpener state effects
    | sessDefaultRelationSchema (scanSession state) == Just PostgreSQLPublic
    , frame : _ <- scanTransactions state
    , frameDeferredCheck frame
    , any immediate effects =
        transactionOpener state
    | otherwise = Nothing
    where
        immediate (TxSetConstraints _ False) = True
        immediate _ = False

-- Failed name selection can abort the frame as well as a retroactive
-- check. Neither outcome is known without executing the transaction.
setConstraintsMayAbort :: ScanState -> [TxEffect] -> Bool
setConstraintsMayAbort state effects =
    sessDefaultRelationSchema session == Just PostgreSQLPublic
        && transactionActive state
        && (isJust (retroactiveConstraintCheckOpener state effects) || any unresolved effects)
    where
        session = scanSession state
        unresolved (TxSetConstraints (Just refs) _) =
            any (isLeft . resolveConstraintTarget session (scanCatalog state)) refs
        unresolved _ = False

{- | Apply conservative barriers and retroactive checks for PostgreSQL
@SET CONSTRAINTS@ statements. Outside an explicit transaction, keep an
implicit-batch barrier. Inside one, fence unknown/ambiguous/non-deferrable
targets and trigger a retroactive check when switching to @IMMEDIATE@ with
pending deferred writes.
-}
preserveSetConstraints :: StatementId -> ScanState -> ScanState -> [TxEffect] -> Eval -> Eval
preserveSetConstraints _ before _ effects initial =
    foldl' step initial effects
    where
        step eval effect@(TxSetConstraints mRefs _)
            | not (transactionActive before) =
                addBarrier
                    ( ScopedBarrier
                        GlobalScope
                        DeferredForeignKeyBarrier
                        (Just "implicit SET CONSTRAINTS transaction boundary")
                    )
                    eval
            | otherwise =
                let withTargetBarriers = case mRefs of
                        Nothing -> eval
                        Just refs ->
                            foldl'
                                ( \e ref -> case resolveConstraintTarget (scanSession before) (scanCatalog before) ref of
                                    Right matches ->
                                        addDeps
                                            ( foldMap
                                                ( \(_, st) ->
                                                    relationDefinitionDeps (scanCatalog before) (constraintStateTable st)
                                                        <> Set.fromList (catMaybes [constraintDefinition st, constraintRestoredBy st])
                                                )
                                                matches
                                            )
                                            e
                                    Left reason ->
                                        addBarrier
                                            (ScopedBarrier TransactionStateScope DeferredForeignKeyBarrier (Just reason))
                                            e {evalNeedsReplayPrefix = True}
                                )
                                eval
                                refs
                 in case retroactiveConstraintCheckOpener before [effect] of
                        Just opener ->
                            let changes = snd (Set.split opener (scanCatalogChanges before))
                                deps = Set.insert opener changes
                             in addBarrier
                                    ( ScopedBarrier
                                        TransactionStateScope
                                        DeferredForeignKeyBarrier
                                        (Just "retroactive SET CONSTRAINTS IMMEDIATE check")
                                    )
                                    (addWitnessedDeps deps [(ConservativeTransactionWitness, deps)] withTargetBarriers)
                        Nothing -> withTargetBarriers
        step eval _ = eval

{- | Preserve a known DuckDB error or the boundary needed by a PostgreSQL
ON COMMIT table. Such a table must stay within its transaction even
if another statement (e.g. CTAS) only consumes its old rows.
An explicit COMMIT orders later statements, not the discarded data.
Without an explicit opener, the client may send several statements
as a single query; a dropped name can then resolve differently.
-}
preserveTransactionBoundaries :: ScanState -> ScanState -> [TxEffect] -> [TxEffect] -> Eval -> Eval
preserveTransactionBoundaries before scan preEffects effects eval
    | duckDB
    , transactionActive before
    , any beginsBlock preEffects =
        invalid "DuckDB cannot start a transaction within a transaction"
    | duckDB
    , not (evalTransactionActive eval)
    , any endsBlock effects =
        invalid "DuckDB cannot close a transaction when none is active"
    | sessDefaultRelationSchema (evalSession eval) /= Just PostgreSQLPublic = eval
    -- A later ROLLBACK can consume all statements in its batch since
    -- the last close, even ones preceding BEGIN. Keep only the two
    -- boundaries; rolled-back writes need not be retained.
    | TxRollbackAll : rest <- effects =
        let deps = rollbackPrefixDeps scan
            order = addWitnessedDeps deps [(TransactionWitness, deps)] eval
         in if not (null rest) && not (evalTransactionActive eval) then boundary order else order
    | [TxCommit True] <- effects, not (evalTransactionActive eval) = boundary eval
    | not (catalogMayHaveOnCommit catalog) = eval
    | any endsBlock effects && any (isJust . relOnCommit) (catalogRelations catalog) = boundary eval
    | not (evalTransactionActive eval)
    , OnCommitDrop `elem` touched =
        addBarrier
            ( ScopedBarrier
                GlobalScope
                PostgreSQLTransactionBoundaryBarrier
                (Just "implicit ON COMMIT DROP lifetime")
            )
            eval
    -- Inside a transaction keep its opener. Outside, keep the preceding
    -- close: a copied table may have kept an earlier BEGIN even though
    -- the source was explicitly dropped before COMMIT.
    | not (null touched)
    , Just prerequisite <- evalTransactionBoundary eval =
        let deps = Set.singleton prerequisite
         in addWitnessedDeps deps [(TransactionWitness, deps)] eval
    | otherwise = eval
    where
        duckDB = sessDefaultRelationSchema (evalSession eval) == Just DuckDBMain
        beginsBlock (TxBegin _) = True
        beginsBlock _ = False
        invalid detail = addBarrier (ScopedBarrier GlobalScope UnsupportedTransactionBarrier (Just detail)) eval
        catalog = evalCatalog eval
        boundary = addBarrier (ScopedBarrier TransactionStateScope PostgreSQLTransactionBoundaryBarrier Nothing)
        touched = mapMaybe action (Set.toList (evalTouches eval))
        action (RelationBarrierKey key) = lookupRelation catalog key >>= relOnCommit
        action _ = Nothing

-- | Commit the top frame, applying its ON COMMIT actions and clearing tx overrides.
commitFrame :: StatementId -> ScanState -> ScanState
commitFrame sid state =
    case scanTransactions state of
        [] -> state
        frame : rest ->
            let catalog1 = applyOnCommit (frameExplicit frame) (frameId frame) (scanSession state) (scanCatalog state)
                session1 = clearTransactionSession (scanSession state)
             in state
                    { scanCatalog =
                        if frameExplicit frame then markDuckAliasExit sid (frameCatalog frame) catalog1 else catalog1
                    , scanSession = session1
                    , scanTransactions = rest
                    }

{- | A PostgreSQL allocator advances even when its sequence was renamed,
dropped or replaced before rollback. Reattach only allocations published
by the snapshot object's creation origin; never copy a same-name successor.
-}
restoreFrameCatalog :: StatementId -> TxFrame -> Catalog -> Catalog -> Catalog
restoreFrameCatalog sid frame saved live
    | Map.null journal = restored
    | otherwise = restored {catalogSequences = Map.mapWithKey reconcile (catalogSequences restored)}
    where
        restored = restoreCatalog sid saved live
        journal = framePgSequenceWrites frame
        reconcile key result
            | Just before <- Map.lookup key (catalogSequences saved)
            , Just origin <- sequenceOrigin before =
                let writes = Map.findWithDefault Set.empty origin journal
                 in result
                        { sequenceWrites = sequenceWrites before <> writes
                        , sequenceNonTxWrites = sequenceNonTxWrites before <> writes
                        }
            | otherwise = result

-- | Roll back the top frame to its snapshot, preserving non-transactional effects.
rollbackFrame :: StatementId -> ScanState -> ScanState
rollbackFrame sid state =
    case scanTransactions state of
        [] -> state
        frame : rest ->
            let restored = restoreFrameCatalog sid frame (frameCatalog frame) (scanCatalog state)
                catalog1 = markImplicitRollback sid state restored
                session1 = restoreSettings (scanSession state) (frameSession frame)
             in state
                    { scanCatalog = catalog1
                    , scanSession = session1
                    , scanTransactions = rest
                    }

{- | The snapshot already contains the autocommitted prefix preceding
BEGIN. For a single PostgreSQL query message that prefix belongs to
the aborted transaction too. Keep its rollback on affected relations
only; a definition in this interval may not exist in batch mode.
-}
markImplicitRollback :: StatementId -> ScanState -> Catalog -> Catalog
markImplicitRollback sid state catalog
    | sessDefaultRelationSchema (scanSession state) /= Just PostgreSQLPublic = catalog
    | otherwise = catalog {catalogRelations = Map.map mark (catalogRelations catalog)}
    where
        inPrefix statement = statement > scanLastTransactionExit state
        mark relation
            | inPrefix (relDefinition relation) =
                relation {relRestoredBy = Just sid, relImplicitRollback = True}
            | writtenInPrefix state relation =
                relation {relRestoredBy = Just sid}
            | otherwise = relation

-- An unconditional UPDATE, DELETE or TRUNCATE can replace a write
-- frontier before BEGIN. A batch rollback brings the old values back.
-- Only recover history through the last close, on relations modified
-- in the implicit prefix. Do not pull in the rolled-back transaction.
rollbackPrefixDeps :: ScanState -> Set StatementId
rollbackPrefixDeps state = case (scanLastTransactionExit state, scanTransactions state) of
    (Just previous, frame : _) ->
        Set.insert previous $
            Set.unions
                [ Set.takeWhileAntitone (<= previous) history
                | (key, relation) <- Map.toList (catalogRelations (frameCatalog frame))
                , relDefinition relation <= Just previous
                , writtenInPrefix state relation
                , Just history <- [Map.lookup (RelationBarrierKey key) (scanTouchers state)]
                ]
    _ -> Set.empty

writtenInPrefix :: ScanState -> RelationState -> Bool
writtenInPrefix state relation =
    changed (relSchemaWrites relation)
        || changed (relDataWrites relation)
        || any changed (relColumnWrites relation)
    where
        changed ids = Set.lookupMax ids > scanLastTransactionExit state

-- | Apply matching ON COMMIT DELETE ROWS and DROP actions to catalog relations.
applyOnCommit :: Bool -> Int -> SessionState -> Catalog -> Catalog
applyOnCommit explicit transactionId session catalog
    | not (catalogMayHaveOnCommit catalog) = catalog
    | otherwise =
        foldl'
            (flip (removeRelationCascade session DropCascade))
            (catalog {catalogRelations = relations})
            dropKeys
    where
        relations = Map.map clearRowsOnCommit (catalogRelations catalog)
        dropKeys =
            [ key
            | (key, relation) <- Map.toList relations
            , relOnCommit relation == Just OnCommitDrop
            , relOnCommitFrameId relation == Just transactionId
            ]
        clearRowsOnCommit relation
            -- A statement boundary alone is not proof of a commit:
            -- PostgreSQL can run the whole input as one implicit block.
            | relOnCommit relation == Just OnCommitDeleteRows
            , explicit || sessDefaultRelationSchema session /= Just PostgreSQLPublic =
                relation
                    { relDataWrites = Set.empty
                    , relCardinalityWrites = Set.empty
                    , relScanOrderWrites = Set.empty
                    , relColumnWrites = Map.empty
                    }
            | otherwise = relation

-- ----------------------------------------------------------------------------
-- Transactional rollback
-- ----------------------------------------------------------------------------

{- | Keep the observed event across rollback without claiming the attachment
survived: alias operations can fail, and DETACH need not be undone. Only
aliases changed inside the frame depend on this closing statement.
-}
markDuckAliasExit :: StatementId -> Catalog -> Catalog -> Catalog
markDuckAliasExit sid snapshot current =
    current {catalogDuckAliases = Map.mapWithKey mark (catalogDuckAliases current)}
    where
        mark alias evidence@(event, _)
            | Just evidence == Map.lookup alias (catalogDuckAliases snapshot) = evidence
            | otherwise = (event, Just sid)

-- | Restore catalog contents from a snapshot while preserving non-transactional effects.
restoreCatalog :: StatementId -> Catalog -> Catalog -> Catalog
restoreCatalog sid snapshot current =
    let rels = restoreRelationMap sid (catalogRelations snapshot) (catalogRelations current)
        constraints = restoreConstraintMap sid snapshot current
        fks
            | Set.null (catalogForeignKeyIds snapshot) && Set.null (catalogForeignKeyIds current) = Set.empty
            | otherwise = rebuildForeignKeys constraints
        children
            | Set.null (catalogChildRelations snapshot) && Set.null (catalogChildRelations current) = Set.empty
            | otherwise = rebuildChildRelations rels
        relsByLast
            | Map.null rels = Map.empty
            | otherwise = rebuildRelationsByLast rels
     in Catalog
            { catalogRelations = rels
            , catalogMayHaveOnCommit = catalogMayHaveOnCommit snapshot || catalogMayHaveOnCommit current
            , catalogRelationsByLast = relsByLast
            , -- Routes record potential producers, not proof of delivery.
              -- Retain both histories when a transaction changes a route.
              catalogInsertRoutes =
                Map.unionWith Set.union (catalogInsertRoutes snapshot) (catalogInsertRoutes current)
            , catalogRoutePrefixThrough = catalogRoutePrefixThrough snapshot
            , -- An opaque storage change invalidates positive engine evidence.
              -- Rolling back a snapshot must not make an older proof valid again.
              catalogStorageProofHorizon = catalogStorageProofHorizon current
            , catalogCopiedDeps = catalogCopiedDeps snapshot
            , catalogNameHistory = catalogNameHistory snapshot
            , catalogRemovedRelations =
                Map.withoutKeys
                    (catalogRemovedRelations snapshot)
                    (Map.keysSet (Map.filter (isJust . relDefinition) rels))
            , catalogRemovedColumns =
                Map.mapMaybeWithKey
                    ( \k cols ->
                        let surviving = case Map.lookup k rels of
                                Just rel -> Map.withoutKeys cols (relColumns rel)
                                Nothing -> cols
                         in if Map.null surviving then Nothing else Just surviving
                    )
                    (catalogRemovedColumns snapshot)
            , catalogOpaqueDdlHorizon = catalogOpaqueDdlHorizon snapshot
            , catalogGeneratedReleases = catalogGeneratedReleases snapshot
            , catalogOwnedReleases = catalogOwnedReleases snapshot
            , catalogIndexes =
                restoreIndexMap sid snapshot current
            , catalogTriggers =
                restoreTriggerMap sid snapshot current
            , catalogSequences =
                restoreSequenceMap sid (catalogSequences snapshot) (catalogSequences current)
            , -- PG rolls back sequence ownership, not allocated values.
              catalogSequenceFallbacks = catalogSequenceFallbacks snapshot
            , -- Roll back ownership with the table, not nextval or counter allocations.
              -- Tokens for discarded definitions cannot bind a new column.
              catalogOwnedSequenceWrites = catalogOwnedSequenceWrites current
            , catalogConstraints = constraints
            , catalogPgBackingNames = rebuildPgBackingNames constraints
            , catalogForeignKeyIds = fks
            , catalogChildRelations = children
            , catalogTypes =
                restoreTypeMap sid (catalogTypes snapshot) (catalogTypes current)
            , catalogDomains =
                restoreDomainMap sid (catalogDomains snapshot) (catalogDomains current)
            , catalogStatistics =
                restoreStatisticsMap sid snapshot current
            , catalogSchemas =
                restoreDefinitionMap sid (catalogSchemas snapshot) (catalogSchemas current)
            , catalogDuckSchemaEvents =
                restoreDefinitionMap sid (catalogDuckSchemaEvents snapshot) (catalogDuckSchemaEvents current)
            , catalogDuckMacros =
                Map.mapWithKey
                    ( \kind entries ->
                        restoreMap
                            macroRestorePolicy
                            sid
                            entries
                            (Map.findWithDefault Map.empty kind (catalogDuckMacros current))
                    )
                    (catalogDuckMacros snapshot)
            , catalogDuckAliases = catalogDuckAliases (markDuckAliasExit sid snapshot current)
            , catalogSequenceDefaultReleases = catalogSequenceDefaultReleases snapshot
            , catalogSqliteHeaders =
                restoreDefinitionMap sid (catalogSqliteHeaders snapshot) (catalogSqliteHeaders current)
            , catalogNextConstraint =
                max
                    (catalogNextConstraint snapshot)
                    (catalogNextConstraint current)
            }

-- | Policy for rolling back a catalog map to a previous snapshot.
data RestorePolicy state = RestorePolicy
    { policyMark :: StatementId -> state -> state
    , policyStrip :: state -> state
    , policyKeepsBoth :: state -> state -> Bool
    , policyKeepsSnapshot :: state -> Bool
    , policyKeepsCurrent :: state -> Bool
    }

-- | Roll back a catalog map to a snapshot state according to the given policy.
restoreMap ::
    (Ord key, Eq state) =>
    RestorePolicy state ->
    StatementId ->
    Map key state ->
    Map key state ->
    Map key state
restoreMap policy sid snapshot current =
    Map.fromList
        [ entry
        | key <- Set.toList (Set.union (Map.keysSet snapshot) (Map.keysSet current))
        , entry <- restoreKey key
        ]
    where
        restoreKey key =
            case (Map.lookup key snapshot, Map.lookup key current) of
                (Just old, Just new)
                    | policyKeepsBoth policy old new -> [(key, new)]
                    | otherwise -> [(key, markRestored old (Just new))]
                (Just old, Nothing)
                    | policyKeepsSnapshot policy old -> []
                    | otherwise -> [(key, markRestored old Nothing)]
                (Nothing, Just new)
                    | policyKeepsCurrent policy new -> [(key, new)]
                    | otherwise -> []
                (Nothing, Nothing) -> []
        markRestored old currentState =
            let changed =
                    case currentState of
                        Nothing -> True
                        Just new ->
                            policyStrip policy new /= policyStrip policy old
             in if changed
                    then policyMark policy sid old
                    else old

{- | Preserve nontransactional definitions without preserving transactional
rows. A reused name is a different table if its definition ID changed.
-}
restoreRelationMap ::
    StatementId ->
    Map RelationKey RelationState ->
    Map RelationKey RelationState ->
    Map RelationKey RelationState
restoreRelationMap sid = Map.mergeWithKey restoreBoth restoreDropped restoreCreated
    where
        restoreBoth _ old new =
            let restored = restoreRelation old new
             in if isJust (relDefinition old) && relDefinition old == relDefinition new
                    then
                        fmap
                            (\rel -> rel {relPhysicalSchemaWrite = max (relPhysicalSchemaWrite old) (relPhysicalSchemaWrite new)})
                            restored
                    else restored
        restoreRelation old new
            | relRollbackPolicy new `elem` [RollbackDefinitionMaybeRows, KeepDefinitionMaybeRows] =
                Just $
                    if relDefinition old == relDefinition new
                        then possibleRows old new
                        else possibleNewRows new
            | relRollbackPolicy new == KeepDefinitionRollbackRows =
                Just $
                    if relDefinition old == relDefinition new
                        then restoreRows old new
                        else emptyNewTable new
            | relRollbackPolicy new == RollbackDefinitionKeepRows
            , relDefinition new == relDefinition old =
                Just (restoreDefinition old new)
            | nonTransactionalRelation old new = Just new
            | stripRelationRestored old /= stripRelationRestored new = Just (markRestored old)
            | otherwise = Just old
        restoreDropped =
            Map.map markRestored . Map.filter relationDefinitionTransactional
        restoreCreated =
            Map.map restoreNew . Map.filter (not . relationDefinitionTransactional)
        restoreNew new
            | relRollbackPolicy new == KeepDefinitionMaybeRows = possibleNewRows new
            | relRollbackPolicy new == KeepDefinitionRollbackRows = emptyNewTable new
            | otherwise = new
        rowsChanged old new =
            relDataWrites old /= relDataWrites new
                || relCardinalityWrites old /= relCardinalityWrites new
                || relScanOrderWrites old /= relScanOrderWrites new
                || relColumnWrites old /= relColumnWrites new
        possibleNewRows new =
            new {relCreationRowsRestoredBy = relCreationRowsRestoredBy new <|> Just sid}
        -- A rejected engine change can leave either row history observable.
        -- Keep the undo point on this table, not on unrelated transactions.
        possibleRows old new
            | rowsChanged old new =
                new
                    { relDataWrites = Set.union (relDataWrites old) (relDataWrites new)
                    , relCardinalityWrites = Set.union (relCardinalityWrites old) (relCardinalityWrites new)
                    , relScanOrderWrites = Set.union (relScanOrderWrites old) (relScanOrderWrites new)
                    , relColumnWrites = Map.unionWith Set.union (relColumnWrites old) (relColumnWrites new)
                    , relSchemaWrites = Set.insert sid (relSchemaWrites old `Set.union` relSchemaWrites new)
                    }
            | otherwise = new
        emptyNewTable new =
            -- CREATE TEMPORARY TABLE ... SELECT can write rows inside the
            -- transaction even without a separate INSERT catalog effect.
            new
                { relDataWrites = Set.empty
                , relCardinalityWrites = Set.empty
                , relScanOrderWrites = Set.empty
                , relColumnWrites = Map.empty
                , relCreationRowsRestoredBy = relCreationRowsRestoredBy new <|> Just sid
                }
        restoreRows old new
            | rowsChanged old new =
                markRestored
                    new
                        { relDataWrites = relDataWrites old
                        , relCardinalityWrites = relCardinalityWrites old
                        , relScanOrderWrites = relScanOrderWrites old
                        , relColumnWrites = relColumnWrites old
                        }
            | otherwise = new
        restoreDefinition old new =
            let restored =
                    old
                        { relDataWrites = relDataWrites new
                        , relCardinalityWrites = relCardinalityWrites new
                        , relScanOrderWrites = relScanOrderWrites new
                        , relColumnWrites = relColumnWrites new
                        }
             in if stripRelationRestored restored == stripRelationRestored new
                    then new
                    else markRestored restored
        markRestored state = state {relRestoredBy = Just sid}

relationDefinitionTransactional :: RelationState -> Bool
relationDefinitionTransactional relation = case relRollbackPolicy relation of
    RollbackDefinitionAndRows -> True
    RollbackDefinitionKeepRows -> True
    KeepDefinitionRollbackRows -> False
    KeepDefinitionAndRows -> False
    RollbackDefinitionMaybeRows -> True
    KeepDefinitionMaybeRows -> False

-- | True when either version's definition survives rollback.
nonTransactionalRelation :: RelationState -> RelationState -> Bool
nonTransactionalRelation left right =
    not (relationDefinitionTransactional left && relationDefinitionTransactional right)

-- | Clear the marker recording which statement restored a relation.
stripRelationRestored :: RelationState -> RelationState
stripRelationRestored relation = relation {relRestoredBy = Nothing}

indexRestorePolicy :: Catalog -> Catalog -> RestorePolicy IndexState
indexRestorePolicy snapshot current =
    RestorePolicy
        { policyMark = \sid state -> state {indexRestoredBy = Just sid}
        , policyStrip = stripIndexRestored
        , policyKeepsBoth = nonTransactionalIndex snapshot current
        , policyKeepsSnapshot = not . indexTransactionalIn snapshot
        , policyKeepsCurrent = not . indexTransactionalIn current
        }

-- | Restore indexes using the transactional status of their owning relations.
restoreIndexMap ::
    StatementId ->
    Catalog ->
    Catalog ->
    Map IndexKey IndexState
restoreIndexMap sid snapshot current =
    restoreMap
        (indexRestorePolicy snapshot current)
        sid
        (catalogIndexes snapshot)
        (catalogIndexes current)

-- | True when either index version belongs to a non-transactional relation.
nonTransactionalIndex :: Catalog -> Catalog -> IndexState -> IndexState -> Bool
nonTransactionalIndex snapshot current left right =
    not (indexTransactionalIn snapshot left)
        || not (indexTransactionalIn current right)

-- | Determine whether an index's owning relation is transactional.
indexTransactionalIn :: Catalog -> IndexState -> Bool
indexTransactionalIn catalog state =
    case indexStateTable state of
        Nothing -> True
        Just key -> maybe True relationDefinitionTransactional (lookupRelation catalog key)

-- | Clear the marker recording which statement restored an index.
stripIndexRestored :: IndexState -> IndexState
stripIndexRestored state = state {indexRestoredBy = Nothing}

triggerRestorePolicy :: Catalog -> Catalog -> RestorePolicy TriggerState
triggerRestorePolicy snapshot current =
    RestorePolicy
        { policyMark = \sid state -> state {triggerRestoredBy = Just sid}
        , policyStrip = stripTriggerRestored
        , policyKeepsBoth = nonTransactionalTrigger snapshot current
        , policyKeepsSnapshot = not . triggerTransactionalIn snapshot
        , policyKeepsCurrent = not . triggerTransactionalIn current
        }

-- | Restore triggers using the transactional status of their owning relations.
restoreTriggerMap ::
    StatementId ->
    Catalog ->
    Catalog ->
    Map TriggerKey TriggerState
restoreTriggerMap sid snapshot current =
    restoreMap
        (triggerRestorePolicy snapshot current)
        sid
        (catalogTriggers snapshot)
        (catalogTriggers current)

-- | True when either trigger version belongs to a non-transactional relation.
nonTransactionalTrigger :: Catalog -> Catalog -> TriggerState -> TriggerState -> Bool
nonTransactionalTrigger snapshot current left right =
    not (triggerTransactionalIn snapshot left)
        || not (triggerTransactionalIn current right)

-- | Determine whether a trigger's owning relation is transactional.
triggerTransactionalIn :: Catalog -> TriggerState -> Bool
triggerTransactionalIn catalog state =
    case triggerStateTable state of
        Nothing -> True
        Just key -> maybe True relationDefinitionTransactional (lookupRelation catalog key)

-- | Clear the marker recording which statement restored a trigger.
stripTriggerRestored :: TriggerState -> TriggerState
stripTriggerRestored state = state {triggerRestoredBy = Nothing}

-- | Restore sequence state while retaining sequence writes that survive rollback.
restoreSequenceMap ::
    StatementId ->
    Map SequenceKey SequenceState ->
    Map SequenceKey SequenceState ->
    Map SequenceKey SequenceState
restoreSequenceMap sid snapshot current =
    Map.fromList
        [ (key, state)
        | key <- Set.toList (Set.union (Map.keysSet snapshot) (Map.keysSet current))
        , Just state <- [restoreKey key]
        ]
    where
        restoreKey key = case (Map.lookup key snapshot, Map.lookup key current) of
            (Just old, Just new) -> Just (restoreExisting old new)
            (Just old, Nothing) -> restoreDeleted old
            (Nothing, Just new) -> restoreCreated new
            (Nothing, Nothing) -> Nothing
        restoreExisting old new
            | not (sequenceStateTransactional old) || not (sequenceStateTransactional new) = new
            | otherwise =
                let survived = sequenceNonTxWrites new `Set.difference` sequenceNonTxWrites old
                    withoutSurvived writes = writes `Set.difference` survived
                    withSurvived writes = writes `Set.union` survived
                    baseNew =
                        new
                            & #sequenceWrites
                            %~ withoutSurvived
                            & #sequenceNonTxWrites
                            .~ sequenceNonTxWrites old
                    changed = stripSequenceRestored baseNew /= stripSequenceRestored old
                    baseRestored
                        | changed = old & #sequenceRestoredBy ?~ sid
                        | otherwise = old
                 in baseRestored
                        & #sequenceWrites
                        %~ withSurvived
                        & #sequenceNonTxWrites
                        %~ withSurvived
        restoreDeleted old
            | not (sequenceStateTransactional old) = Nothing
            | otherwise = Just (old & #sequenceRestoredBy ?~ sid)
        restoreCreated new
            | not (sequenceStateTransactional new) = Just new
            | otherwise = Nothing

-- | Clear the marker recording which statement restored a sequence.
stripSequenceRestored :: SequenceState -> SequenceState
stripSequenceRestored = #sequenceRestoredBy .~ Nothing

constraintRestorePolicy :: Catalog -> Catalog -> RestorePolicy ConstraintState
constraintRestorePolicy snapshot current =
    RestorePolicy
        { policyMark = \sid state -> state {constraintRestoredBy = Just sid}
        , policyStrip = stripConstraintRestored
        , policyKeepsBoth = nonTransactionalConstraint snapshot current
        , policyKeepsSnapshot = not . constraintTransactionalIn snapshot
        , policyKeepsCurrent = not . constraintTransactionalIn current
        }

-- | Restore constraints using the transactional status of their owning relations.
restoreConstraintMap ::
    StatementId ->
    Catalog ->
    Catalog ->
    Map ConstraintKey ConstraintState
restoreConstraintMap sid snapshot current =
    restoreMap
        (constraintRestorePolicy snapshot current)
        sid
        (catalogConstraints snapshot)
        (catalogConstraints current)

-- | True when either constraint version belongs to a non-transactional relation.
nonTransactionalConstraint :: Catalog -> Catalog -> ConstraintState -> ConstraintState -> Bool
nonTransactionalConstraint snapshot current left right =
    not (constraintTransactionalIn snapshot left)
        || not (constraintTransactionalIn current right)

-- | Determine whether a constraint's owning relation is transactional.
constraintTransactionalIn :: Catalog -> ConstraintState -> Bool
constraintTransactionalIn catalog state =
    maybe True relationDefinitionTransactional (lookupRelation catalog (constraintStateTable state))

-- | Clear the marker recording which statement restored a constraint.
stripConstraintRestored :: ConstraintState -> ConstraintState
stripConstraintRestored state = state {constraintRestoredBy = Nothing}

macroRestorePolicy :: RestorePolicy DuckMacroState
macroRestorePolicy =
    RestorePolicy
        { policyMark = \sid macro -> macro {macroRestoredBy = Just sid}
        , policyStrip = \macro -> macro {macroRestoredBy = Nothing}
        , policyKeepsBoth = \_ _ -> False
        , policyKeepsSnapshot = const False
        , policyKeepsCurrent = const False
        }

definitionRestorePolicy :: RestorePolicy DefinitionState
definitionRestorePolicy =
    RestorePolicy
        { policyMark = \sid state -> state {definitionRestoredBy = Just sid}
        , policyStrip = stripDefinitionRestored
        , policyKeepsBoth = \_ _ -> False
        , policyKeepsSnapshot = const False
        , policyKeepsCurrent = const False
        }

-- | Restore type/schema definition states from a transaction snapshot.
restoreDefinitionMap ::
    (Ord key) =>
    StatementId ->
    Map key DefinitionState ->
    Map key DefinitionState ->
    Map key DefinitionState
restoreDefinitionMap = restoreMap definitionRestorePolicy

-- | Clear the marker recording which statement restored a definition.
stripDefinitionRestored :: DefinitionState -> DefinitionState
stripDefinitionRestored state = state {definitionRestoredBy = Nothing}

typeRestorePolicy :: RestorePolicy TypeState
typeRestorePolicy =
    RestorePolicy
        { policyMark = \sid state -> state {typeStateRestoredBy = Just sid}
        , policyStrip = stripTypeRestored
        , policyKeepsBoth = \_ _ -> False
        , policyKeepsSnapshot = const False
        , policyKeepsCurrent = const False
        }

-- | Restore user-defined type states from a transaction snapshot.
restoreTypeMap ::
    StatementId ->
    Map Name TypeState ->
    Map Name TypeState ->
    Map Name TypeState
restoreTypeMap = restoreMap typeRestorePolicy

-- | Clear the marker recording which statement restored a type.
stripTypeRestored :: TypeState -> TypeState
stripTypeRestored state = state {typeStateRestoredBy = Nothing}

domainRestorePolicy :: RestorePolicy DomainState
domainRestorePolicy =
    RestorePolicy
        { policyMark = \sid state -> state {domainStateRestoredBy = Just sid}
        , policyStrip = stripDomainRestored
        , policyKeepsBoth = \_ _ -> False
        , policyKeepsSnapshot = const False
        , policyKeepsCurrent = const False
        }

-- | Restore domain states from a transaction snapshot.
restoreDomainMap ::
    StatementId ->
    Map Name DomainState ->
    Map Name DomainState ->
    Map Name DomainState
restoreDomainMap = restoreMap domainRestorePolicy

-- | Clear the marker recording which statement restored a domain.
stripDomainRestored :: DomainState -> DomainState
stripDomainRestored state = state {domainStateRestoredBy = Nothing}

statisticsRestorePolicy :: Catalog -> Catalog -> RestorePolicy StatisticsState
statisticsRestorePolicy snapshot current =
    RestorePolicy
        { policyMark = \sid state -> state {statsStateRestoredBy = Just sid}
        , policyStrip = stripStatisticsRestored
        , policyKeepsBoth = nonTransactionalStatistics snapshot current
        , policyKeepsSnapshot = not . statisticsTransactionalIn snapshot
        , policyKeepsCurrent = not . statisticsTransactionalIn current
        }

-- | Restore extended statistics states using the transactional status of their owning relations.
restoreStatisticsMap ::
    StatementId ->
    Catalog ->
    Catalog ->
    Map Name StatisticsState
restoreStatisticsMap sid snapshot current =
    restoreMap
        (statisticsRestorePolicy snapshot current)
        sid
        (catalogStatistics snapshot)
        (catalogStatistics current)

nonTransactionalStatistics :: Catalog -> Catalog -> StatisticsState -> StatisticsState -> Bool
nonTransactionalStatistics snapshot current left right =
    not (statisticsTransactionalIn snapshot left)
        || not (statisticsTransactionalIn current right)

statisticsTransactionalIn :: Catalog -> StatisticsState -> Bool
statisticsTransactionalIn catalog state =
    maybe True relationDefinitionTransactional (lookupRelation catalog (statsStateTable state))

-- | Clear the marker recording which statement restored a statistics object.
stripStatisticsRestored :: StatisticsState -> StatisticsState
stripStatisticsRestored state = state {statsStateRestoredBy = Nothing}

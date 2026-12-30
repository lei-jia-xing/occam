{-# LANGUAGE DeriveGeneric #-}

-- | Catalog, session, transaction, scan, and evaluation state.
module Occam.Dependency.State (
    -- Canonical catalog keys
    RelationKey (..),
    RelationNameEvent (..),
    recordRelationNameEvent,
    RemovalKind (..),
    RemovalInfo (..),
    recordRemovedRelation,
    clearRemovedRelationTarget,
    recordRemovedColumn,
    clearRemovedColumn,
    moveRemovedColumns,
    clearAllRemovedObjects,
    clearRemovedForKeys,
    IndexKey (..),
    TriggerKey (..),
    OwnedKey (..),
    recordOwnedRelease,
    SequenceKey (..),
    AllocationOwner (..),
    isTableCounter,
    ConstraintKey (..),
    ObjectKey (..),
    BarrierKey (..),
    -- Catalog state
    ColumnShape (..),
    relColumns,
    hasDeclaredColumn,
    hasDeclaredColumns,
    declaredShape,
    declaredColumnOrder,
    appendShapeColumn,
    forgetShapeOrder,
    removeShapeColumns,
    renameShapeColumns,
    duckDBWritableOrder,
    duckDBOutputOrder,
    RelationState (..),
    viewInsertRoutes,
    RuleRoute (..),
    RuleRead (..),
    ruleSources,
    RuleEffect (..),
    ruleBindings,
    DuckMacroState (..),
    DefaultSequenceAccess (..),
    DefaultSequenceBinding (..),
    -- | State for one index definition, its owning relation, and key columns.
    IndexState (..),
    -- | State for a trigger definition, timing, events, and body.
    TriggerState (..),
    -- | State for sequence definition and write history, including non-transactional writes.
    SequenceState (..),
    -- | State for a relation-owned constraint and its normalized definition.
    ConstraintState (..),
    PgConstraintBacking (..),
    -- | Definition and last-rollback markers for a type or schema.
    DefinitionState (..),
    TypeState (..),
    DomainState (..),
    StatisticsState (..),
    -- | Catalog maps and derived indexes used during dependency scanning.
    Catalog (..),
    -- | Catalog with all object maps empty and derived indexes initialized.
    emptyCatalog,
    -- | Create an empty relation-state record for the supplied relation kind.
    newRelation,
    setColumnStorageFeatures,
    columnsWithStorageFeature,
    sqliteDeclaredColumns,
    duckDBDeclaredColumns,
    -- Session and transaction state
    DuckScope (..),
    ConstraintTimingOverrides (..),
    emptyConstraintTimingOverrides,
    SessionState (..),
    sessionFromInit,
    effectiveNamespacePrefix,
    effectiveCurrentUser,
    effectiveSessionUser,
    configuredSearchPath,
    effectiveSearchPath,
    clearTransactionSession,
    Savepoint (..),
    TxFrame (..),
    ScanState (..),
    initialScanState,
    transactionActive,
    transactionOpener,
    -- Evaluation accumulator
    Eval (..),
    initialEval,
    duckDBReadOnlyRelationBarrier,
    duckDBReadOnlyCatalogBarrier,
    addDeps,
    DependencyWitness (..),
    WitnessCapture (..),
    captureWitnesses,
    addWitnessedDeps,
    recordCopiedInputs,
    recordExternalInputs,
    recordWriteInputs,
    rememberInputs,
    addTouch,
    addTouches,
    addBarrier,
    ambiguousMutation,
    mutateResolved,
    evalToState,
    -- Pure catalog operations

    -- | Look up a relation by its canonical key.
    lookupRelation,
    definedRelationKind,
    -- | Insert or replace a relation while maintaining derived catalog indexes.
    insertRelation,
    -- | Delete a relation entry and update its derived name/child indexes.
    deleteRelation,
    -- | Delete an index from the catalog map.
    deleteIndex,
    -- | Delete a trigger from the catalog map.
    deleteTrigger,
    -- | Delete a sequence from the catalog map.
    deleteSequence,
    -- | Delete a constraint and remove its relation/FK references.
    deleteConstraint,
    deleteType,
    deleteDomain,
    deleteStatistics,
    -- | Delete a relation and all indexes, triggers, and constraints it owns.
    clearRelationObjects,
    -- State modification helpers

    modifyCatalog,
    modifyRelation,
    -- Write signatures and name utilities

    -- | Signature used to coalesce equivalent writes to one relation.
    WriteSignature (..),
    -- | Normalize a write kind and its target columns into a write signature.
    writeSignature,
    -- | Test whether one qualified name is a suffix of another.
    nameSuffix,
    -- | Return the final identifier component, if present.
    nameLast,
    -- | Rebuild the foreign-key index from stored constraint states.
    rebuildForeignKeys,
    -- | Rebuild the set of relations that have partition or inheritance parents.
    rebuildChildRelations,
    -- | Rebuild the non-temporary relation index keyed by final identifier.
    rebuildRelationsByLast,
) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import GHC.Generics (Generic)
import Occam.Core.Schema (
    ConflictAction,
    DataWrite,
    DuckMacroCall,
    Ident (..),
    Name (..),
    NameRef,
    ReadMode,
    WriteKind,
 )
import Occam.Core.Semantics (
    AlterColumnPhasePolicy,
    BarrierReason (..),
    BarrierScope (..),
    DefaultRelationSchema (DuckDBMain),
    SavepointReleasePolicy,
    ScopedBarrier (..),
    SearchPathEntry (..),
    SemanticFacts,
    SessionInit (..),
    SessionValue (..),
    SqliteHeaderField,
    ViewSourceBinding,
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.State.Catalog
import Occam.Dependency.State.DuckStoredHistory (DuckStoredHistory)
import Occam.Dependency.State.EventHistory (EventHistory)

-- Session and transaction state

-- | Session configuration with transaction-local overrides and runtime switches.
data DuckScope = StartupScope | OtherScope | PossibleSchemas !(Set Name)
    deriving (Eq, Show)

data SessionState = SessionState
    { sessNamespacePrefix :: ![Ident]
    , sessDuckScope :: !DuckScope
    , sessSearchPath :: ![SearchPathEntry]
    , sessDefaultRelationSchema :: !(Maybe DefaultRelationSchema)
    , sessCurrentUser :: !(Maybe Ident)
    , sessAuthenticatedUser :: !(Maybe Ident)
    -- ^ User that originally authenticated the connection.
    , sessSessionUser :: !(Maybe Ident)
    -- ^ SQL session_user, changed by SET SESSION AUTHORIZATION.
    , sessAutocommit :: !Bool
    , sessSavepointRelease :: !SavepointReleasePolicy
    , sessSettingsSurviveRollback :: !Bool
    , sessVariables :: !(Map Text SessionValue)
    , sessForeignKeyChecks :: !Bool
    , sessSqliteRecursiveTriggers :: !(Maybe Bool)
    -- ^ The engine default is not assumed.
    , sessInitialForeignKeyChecks :: !Bool
    -- ^ Configured value restored by RESET foreign_keys and RESET ALL.
    , sessTxNamespacePrefix :: !(Maybe [Ident])
    -- ^ Transaction-local override of the namespace prefix.
    , sessTxSearchPath :: !(Maybe [SearchPathEntry])
    -- ^ Transaction-local override of the search path.
    , sessTxSessionUser :: !(Maybe (Maybe Ident))
    -- ^ Outer Nothing inherits; Just Nothing explicitly clears.
    , sessTxCurrentUser :: !(Maybe (Maybe Ident))
    -- ^ Outer Nothing inherits; Just Nothing explicitly clears.
    , sessTxVariables :: !(Map Text SessionValue)
    -- ^ Transaction-local setting overrides.
    , sessTxConstraintModes :: !ConstraintTimingOverrides
    -- ^ Transaction-local PostgreSQL @SET CONSTRAINTS@ timing overrides.
    , sessTempSchema :: !(Maybe Ident)
    , sessTempInNamespace :: !Bool
    , sessSequenceTables :: !Bool
    , sessPermViewIgnoresTemp :: !Bool
    , sessViewSourceBinding :: !ViewSourceBinding
    , sessForeignKeyActionsFireTriggers :: !Bool
    , sessAlterColumnPhases :: !AlterColumnPhasePolicy
    , sessAttachedSchemas :: ![Ident]
    -- ^ SQLite attached database names in attachment order (after temp and main).
    , sessDuckPrepared :: !(Map Ident (EventHistory SemanticFacts))
    , sessDuckCatalogChoice :: !(Maybe StatementId)
    , sessSqlitePossibleAliasedHeaders :: !(Set SqliteHeaderField)
    -- ^ An opaque file-backed write might reach the same file under another alias or main.
    , sessSqliteTempStoreChange :: !(Maybe StatementId)
    -- ^ Storage-change attempts are connection history, not transactional header values.
    , sessSqliteAttachmentEvent :: !(Maybe StatementId)
    , sessOpaqueAttachBy :: !(Map Ident StatementId)
    , sessAttachedBy :: !(Map Ident StatementId)
    , sessDetachedBy :: !(Map Ident StatementId)
    }
    deriving (Eq, Show)

-- | Transaction-local constraint timing overrides from PostgreSQL @SET CONSTRAINTS@.
data ConstraintTimingOverrides = ConstraintTimingOverrides
    { ctoDefaultDeferred :: !(Maybe (Bool, StatementId))
    -- ^ Override from @SET CONSTRAINTS ALL {DEFERRED|IMMEDIATE}@ and its setter statement.
    , ctoNamedOverrides :: !(Map ConstraintKey (Bool, StatementId))
    -- ^ Override from @SET CONSTRAINTS name {DEFERRED|IMMEDIATE}@ and its setter statement.
    }
    deriving (Eq, Show)

-- | Empty constraint timing override set.
emptyConstraintTimingOverrides :: ConstraintTimingOverrides
emptyConstraintTimingOverrides =
    ConstraintTimingOverrides
        { ctoDefaultDeferred = Nothing
        , ctoNamedOverrides = Map.empty
        }

-- | Initialize session state and its authenticated/session user from initialization options.
sessionFromInit :: SessionInit -> SessionState
sessionFromInit SessionInit {..} =
    SessionState
        { sessNamespacePrefix = sessionNamespacePrefix
        , sessDuckScope =
            if sessionDefaultRelationSchema == Just DuckDBMain
                && null sessionNamespacePrefix
                && null sessionSearchPath
                then StartupScope
                else OtherScope
        , sessSearchPath = sessionSearchPath
        , sessDefaultRelationSchema = sessionDefaultRelationSchema
        , sessCurrentUser = sessionCurrentUser
        , sessAuthenticatedUser = sessionCurrentUser
        , sessSessionUser = sessionCurrentUser
        , sessAutocommit = sessionAutocommit
        , sessSavepointRelease = sessionSavepointRelease
        , sessSettingsSurviveRollback = sessionSettingsSurviveRollback
        , sessVariables = Map.map SessionText sessionVariables
        , sessForeignKeyChecks = sessionForeignKeyChecks
        , sessSqliteRecursiveTriggers = Nothing
        , sessInitialForeignKeyChecks = sessionForeignKeyChecks
        , sessTxNamespacePrefix = Nothing
        , sessTxSearchPath = Nothing
        , sessTxSessionUser = Nothing
        , sessTxCurrentUser = Nothing
        , sessTxVariables = Map.empty
        , sessTxConstraintModes = emptyConstraintTimingOverrides
        , sessTempSchema = sessionTempSchema
        , sessTempInNamespace = sessionTempInNamespace
        , sessSequenceTables = sessionSequenceTables
        , sessPermViewIgnoresTemp = sessionPermViewIgnoresTemp
        , sessViewSourceBinding = sessionViewSourceBinding
        , sessForeignKeyActionsFireTriggers = sessionForeignKeyActionsFireTriggers
        , sessAlterColumnPhases = sessionAlterColumnPhases
        , sessAttachedSchemas = []
        , sessDuckPrepared = Map.empty
        , sessDuckCatalogChoice = Nothing
        , sessSqlitePossibleAliasedHeaders = Set.empty
        , sessSqliteTempStoreChange = Nothing
        , sessSqliteAttachmentEvent = Nothing
        , sessOpaqueAttachBy = Map.empty
        , sessAttachedBy = Map.empty
        , sessDetachedBy = Map.empty
        }

-- | Current namespace prefix, preferring a transaction-local override.
effectiveNamespacePrefix :: SessionState -> [Ident]
effectiveNamespacePrefix state =
    fromMaybe (sessNamespacePrefix state) (sessTxNamespacePrefix state)

-- | Current user after applying any transaction-local override.
effectiveCurrentUser :: SessionState -> Maybe Ident
effectiveCurrentUser state =
    fromMaybe (sessCurrentUser state) (sessTxCurrentUser state)

-- | Session user after applying any transaction-local override.
effectiveSessionUser :: SessionState -> Maybe Ident
effectiveSessionUser state =
    fromMaybe (sessSessionUser state) (sessTxSessionUser state)

{- | An explicitly configured path containing an unresolved @$user@
is not the same as the default path.
-}
configuredSearchPath :: SessionState -> [SearchPathEntry]
configuredSearchPath state = fromMaybe (sessSearchPath state) (sessTxSearchPath state)

-- | Resolve symbolic search path entries against the current user.
effectiveSearchPath :: SessionState -> [Name]
effectiveSearchPath state
    | sessDefaultRelationSchema state == Just DuckDBMain
    , not (null entries) =
        let schemas = map local entries
            fallback = Name [Ident "main"]
         in schemas ++ [fallback | fallback `notElem` schemas]
    | otherwise = entries
    where
        -- Preserve catalog qualifiers in configuredSearchPath for memory.t,
        -- but use the same local keys for a.t and memory.a.t.
        local (Name [Ident "memory", schema]) = Name [schema]
        local name = name
        entries = fromMaybe [] (traverse resolveEntry (configuredSearchPath state))
        resolveEntry (SearchPathName name) = Just name
        resolveEntry SearchPathCurrentUser =
            Name . pure <$> effectiveCurrentUser state

-- | Clear all transaction-local session overrides while preserving session values.
clearTransactionSession :: SessionState -> SessionState
clearTransactionSession state =
    state
        { sessTxNamespacePrefix = Nothing
        , sessTxSearchPath = Nothing
        , sessTxSessionUser = Nothing
        , sessTxCurrentUser = Nothing
        , sessTxVariables = Map.empty
        , sessTxConstraintModes = emptyConstraintTimingOverrides
        }

-- | Catalog and session snapshots made when a savepoint is created.
data Savepoint = Savepoint
    { savepointName :: !Ident
    , savepointCatalog :: !Catalog
    , savepointSession :: !SessionState
    , savepointStatement :: !StatementId
    }
    deriving (Eq, Show)

-- | Transaction snapshot plus explicit/nested state and its savepoint stack.
data TxFrame = TxFrame
    { frameId :: !Int
    , frameExplicit :: !Bool
    , frameNesting :: !Int
    -- ^ Nested begin count; commit closes only when it reaches zero.
    , frameBegin :: !(Maybe StatementId)
    , frameCatalog :: !Catalog
    , frameSession :: !SessionState
    , frameSavepoints :: ![Savepoint]
    , framePgSequenceWrites :: !(Map StatementId (Set StatementId))
    -- ^ Nontransactional allocations keyed by creation origin, not a name registry.
    , frameDeferredCheck :: !Bool
    }
    deriving (Eq, Show)

-- | Mutable scan-wide catalog/session state and dependency-barrier ordering indexes.
data ScanState = ScanState
    { scanCatalog :: !Catalog
    , scanSession :: !SessionState
    , scanTransactions :: ![TxFrame]
    , scanNextFrameId :: !Int
    , scanLastTransactionExit :: !(Maybe StatementId)
    , scanDuckDBClosedTransactions :: !(Map StatementId StatementId)
    -- ^ Explicit DuckDB BEGIN to its actual COMMIT or ROLLBACK.
    , scanLastBarriers :: !(Map BarrierKey StatementId)
    , scanTouchers :: !(Map BarrierKey (Set StatementId))
    , scanSchemaTouchersByLast :: !(Map Ident (Map Name (Set StatementId)))
    , scanSchemaTouchersEmpty :: !(Set StatementId)
    , scanDuckStoredHistory :: !(Maybe DuckStoredHistory)
    , scanLastCursorEvent :: !(Maybe StatementId)
    , scanCatalogChanges :: !(Set StatementId)
    , scanUncertainRollbackTail :: !(Maybe StatementId)
    -- ^ Until the run ends, elapsed effects may originate from either transaction outcome.
    , scanReplayCheckpoint :: !(Maybe StatementId)
    , scanLastStatus :: !(Maybe StatementId)
    , scanFoundRowsProducer :: !(Maybe StatementId)
    , scanPriorStatements :: !(Set StatementId)
    }

-- | Start a scan with an empty catalog and session settings from initialization.
initialScanState :: SessionInit -> ScanState
initialScanState initSession =
    let session = sessionFromInit initSession
        state =
            ScanState
                { scanCatalog = emptyCatalog
                , scanSession = session
                , scanTransactions = []
                , scanNextFrameId = 1
                , scanLastTransactionExit = Nothing
                , scanDuckDBClosedTransactions = Map.empty
                , scanLastBarriers = Map.empty
                , scanTouchers = Map.empty
                , scanSchemaTouchersByLast = Map.empty
                , scanSchemaTouchersEmpty = Set.empty
                , scanDuckStoredHistory = Nothing
                , scanLastCursorEvent = Nothing
                , scanCatalogChanges = Set.empty
                , scanUncertainRollbackTail = Nothing
                , scanReplayCheckpoint = Nothing
                , scanLastStatus = Nothing
                , scanFoundRowsProducer = Nothing
                , scanPriorStatements = Set.empty
                }
     in if sessAutocommit session
            then state
            else
                state
                    { scanTransactions =
                        [ TxFrame
                            { frameId = 0
                            , frameExplicit = False
                            , frameNesting = 1
                            , frameBegin = Nothing
                            , frameCatalog = emptyCatalog
                            , frameSession = session
                            , frameSavepoints = []
                            , framePgSequenceWrites = Map.empty
                            , frameDeferredCheck = False
                            }
                        ]
                    }

-- Evaluation accumulator

-- | One observed contribution to a static edge, not a proof of runtime necessity.
data DependencyWitness
    = RelationReadWitness !NameRef !ReadMode ![Ident]
    | RelationWriteWitness !NameRef !WriteKind ![Ident]
    | RelationNameWitness !NameRef
    | SchemaBindingWitness
    | AttachmentHistoryWitness
    | TransactionWitness
    | ConservativeTransactionWitness
    | BarrierHistoryWitness
    | ReplayHistoryWitness
    deriving (Eq, Show)

-- Only requested prerequisites of this statement can acquire a witness.
data WitnessCapture = WitnessCapture
    { requestedWitnesses :: !(Set StatementId)
    , capturedWitnesses :: !(Map StatementId [DependencyWitness])
    }

-- | Per-statement dependency result and working copies of catalog/session state.
data Eval = Eval
    { evalCurrentStatement :: !StatementId
    , evalPriorCatalogChanges :: !(Set StatementId)
    -- ^ Shared scan frontier for a direct or deferred live catalog read.
    , evalWroteSequence :: !Bool
    , evalSqliteMayRollback :: !Bool
    , evalPgMayAbort :: !Bool
    , evalNeedsReplayPrefix :: !Bool
    , evalDeps :: !(Set StatementId)
    , evalWitnessCapture :: !(Maybe WitnessCapture)
    , evalTouches :: !(Set BarrierKey)
    , evalBarriers :: ![ScopedBarrier]
    , evalCatalog :: !Catalog
    , evalSession :: !SessionState
    , evalSessionTouched :: !Bool
    , evalVisitedDuckMacros :: !(Set (Maybe RelationKey, ReadMode, DuckMacroCall))
    , evalVisitedTriggers :: !(Set (TriggerKey, Maybe ConflictAction))
    , evalVisitedWrites :: !(Set (RelationKey, WriteSignature))
    , evalCapturedCascades :: !(Maybe [DataWrite])
    -- ^ Enabled only for diagnostics; writes are accumulated in reverse order.
    , evalDropForeignKeyCheck :: !(Maybe Bool)
    -- ^ During SQLite implicit deletes, whether a row-dependent FK check was reached.
    , evalFrameId :: !(Maybe Int)
    , evalPgSequenceOrigins :: !(Set StatementId)
    , evalDeferredCheck :: !Bool
    , evalTransactionActive :: !Bool
    , evalTransactionBoundary :: Maybe StatementId
    -- ^ Transaction boundary used for SQLite foreign-key PRAGMA semantics.
    , evalDuckDBClosedTransactions :: !(Map StatementId StatementId)
    }
    deriving (Generic)

-- | Initialize an empty evaluation accumulator from the current scan snapshot.
initialEval :: StatementId -> ScanState -> Eval
initialEval sid state =
    Eval
        { evalCurrentStatement = sid
        , evalPriorCatalogChanges = scanCatalogChanges state
        , evalWroteSequence = False
        , evalSqliteMayRollback = False
        , evalPgMayAbort = False
        , evalNeedsReplayPrefix = False
        , evalDeps = Set.empty
        , evalWitnessCapture = Nothing
        , evalTouches = Set.empty
        , evalBarriers = []
        , evalCatalog = scanCatalog state
        , evalSession = scanSession state
        , evalVisitedTriggers = Set.empty
        , evalVisitedWrites = Set.empty
        , evalCapturedCascades = Nothing
        , evalDropForeignKeyCheck = Nothing
        , evalFrameId = frameId <$> listToMaybe (scanTransactions state)
        , evalPgSequenceOrigins = Set.empty
        , evalDeferredCheck = False
        , evalTransactionActive = active
        , evalTransactionBoundary = if active then transactionOpener state else scanLastTransactionExit state
        , evalDuckDBClosedTransactions = scanDuckDBClosedTransactions state
        , evalSessionTouched = False
        , evalVisitedDuckMacros = Set.empty
        }
    where
        active = transactionActive state

-- | Return the statement that opened the active transaction or latest savepoint.
transactionOpener :: ScanState -> Maybe StatementId
transactionOpener state = do
    frame <- listToMaybe (scanTransactions state)
    case frameBegin frame of
        Just begin -> Just begin
        Nothing -> savepointStatement <$> listToMaybe (reverse (frameSavepoints frame))

-- | True when an explicit/savepoint frame exists or autocommit is disabled.
transactionActive :: ScanState -> Bool
transactionActive state =
    any (\frame -> frameExplicit frame || not (null (frameSavepoints frame))) (scanTransactions state)
        || not (sessAutocommit (scanSession state))

{- | Like 'duckDBReadOnlyCatalogBarrier', for a proven relation target
or declaration.
-}
duckDBReadOnlyRelationBarrier :: Eval -> RelationKey -> Maybe ScopedBarrier
duckDBReadOnlyRelationBarrier eval = duckDBReadOnlyCatalogBarrier eval . relationKeyTemp

{- | DuckDB can modify its temporary catalog in a read-only transaction,
but cannot modify a permanent catalog. The argument is the established
temporary status of a declared or bound object, not a name-spelling
guess. Apply only to operations that request modification.
-}
duckDBReadOnlyCatalogBarrier :: Eval -> Bool -> Maybe ScopedBarrier
duckDBReadOnlyCatalogBarrier eval temporary
    | not temporary
    , evalTransactionActive eval
    , Just DuckDBMain <- sessDefaultRelationSchema session
    , Just (SessionBool True) <- Map.lookup "transaction_read_only" (sessTxVariables session) =
        Just
            ( ScopedBarrier
                GlobalScope
                UnsupportedTransactionBarrier
                (Just "DuckDB permanent catalog mutation in a read-only transaction")
            )
    | otherwise = Nothing
    where
        session = evalSession eval

-- | Union statement dependencies into the evaluation accumulator.
addDeps :: Set StatementId -> Eval -> Eval
addDeps deps eval
    | Set.null deps = eval
    | Set.null (evalDeps eval) = eval {evalDeps = deps}
    | otherwise = eval {evalDeps = Set.union deps (evalDeps eval)}

{- | Preserve distinct observed contributions in deterministic emission order.
This is only a partial attribution of the requested edges.
-}
captureWitnesses ::
    [(DependencyWitness, Set StatementId)] -> Maybe WitnessCapture -> Maybe WitnessCapture
captureWitnesses _ Nothing = Nothing
captureWitnesses contributions (Just capture) =
    Just capture {capturedWitnesses = foldl' record (capturedWitnesses capture) contributions}
    where
        record acc (reason, deps) =
            Set.foldl'
                (flip (Map.alter (Just . appendReason . fromMaybe [])))
                acc
                (Set.intersection (requestedWitnesses capture) deps)
            where
                appendReason reasons
                    | reason `elem` reasons = reasons
                    | otherwise = reasons ++ [reason]

{- | Preserve the original dependency union. Witness contributions are only
evaluated in diagnostic mode, never by ordinary graph construction.
-}
addWitnessedDeps :: Set StatementId -> [(DependencyWitness, Set StatementId)] -> Eval -> Eval
addWitnessedDeps deps contributions eval
    | Just _ <- evalWitnessCapture eval =
        (addDeps deps eval) {evalWitnessCapture = captureWitnesses contributions (evalWitnessCapture eval)}
    | otherwise = addDeps deps eval

{- | A write can hold on to a source generation after the source is
dropped. Use the resolved read edges (including those through views),
not the spelling of the source or the identity of a future replacement.
A self-read alone cannot escape into another relation.
-}
recordCopiedInputs :: RelationKey -> Eval -> Eval
recordCopiedInputs target eval
    | any otherRelation (evalTouches eval) = recordExternalInputs target (evalDeps eval) eval
    | otherwise = eval
    where
        otherRelation (RelationBarrierKey key) = key /= target
        otherRelation _ = False

-- | Keep only inputs that can survive in another owner.
recordExternalInputs :: RelationKey -> Set StatementId -> Eval -> Eval
recordExternalInputs target inputs eval =
    case lookupRelation (evalCatalog eval) target >>= relDefinition of
        Just own -> rememberInputs (Set.delete own inputs) eval
        Nothing -> rememberInputs inputs eval

-- A trigger can write a constant, read another source after a write,
-- or fire a second trigger. Look at the completed statement, not just
-- the outer write's explicit reads. With multiple targets the statement
-- can survive through either one, so neither definition is a self-read.
recordWriteInputs :: Eval -> Eval
recordWriteInputs eval =
    case Set.minView (evalVisitedWrites eval) of
        Nothing -> eval
        Just ((target, _), others)
            | any ((/= target) . fst) others -> rememberInputs (evalDeps eval) eval
            | otherwise -> recordCopiedInputs target eval

rememberInputs :: Set StatementId -> Eval -> Eval
rememberInputs inputs = modifyCatalog $ \catalog ->
    catalog {catalogCopiedDeps = Set.union inputs (catalogCopiedDeps catalog)}

-- | Record one barrier key touched by the current statement.
addTouch :: BarrierKey -> Eval -> Eval
addTouch key eval = eval {evalTouches = Set.insert key (evalTouches eval)}

-- | Record several barrier keys touched by the current statement.
addTouches :: [BarrierKey] -> Eval -> Eval
addTouches keys eval =
    eval {evalTouches = foldl' (flip Set.insert) (evalTouches eval) keys}

-- | Add one scoped barrier to the evaluation result.
addBarrier :: ScopedBarrier -> Eval -> Eval
addBarrier scoped eval = eval {evalBarriers = scoped : evalBarriers eval}

modifyRelation :: RelationKey -> (RelationState -> RelationState) -> Catalog -> Catalog
modifyRelation key f catalog =
    catalog
        { catalogRelations =
            Map.adjust f key (catalogRelations catalog)
        }

-- | Modify the catalog component of an evaluation accumulator.
modifyCatalog :: (Catalog -> Catalog) -> Eval -> Eval
modifyCatalog f eval = eval {evalCatalog = f (evalCatalog eval)}

-- | Add a global unknown-mutation barrier for an ambiguous catalog target.
ambiguousMutation :: Eval -> Eval
ambiguousMutation =
    addBarrier
        (ScopedBarrier GlobalScope UnknownStatementBarrier (Just "ambiguous catalog mutation target"))

{- | Apply an update only when resolution yields at most one possible target.
Multiple candidates create a conservative barrier; callers model explicit
multi-target statements separately.
-}
mutateResolved :: (Eval -> key -> Eval) -> Eval -> [key] -> Eval
mutateResolved apply eval keys =
    case keys of
        _ : _ : _ -> ambiguousMutation eval
        _ -> foldl' apply eval keys

-- | Commit the evaluation's catalog and session values back into scan state.
evalToState :: Eval -> ScanState -> ScanState
evalToState eval state =
    state
        { scanCatalog = evalCatalog eval
        , scanSession = evalSession eval
        , scanTransactions = case scanTransactions state of
            frame : rest
                | evalDeferredCheck eval || not (Set.null (evalPgSequenceOrigins eval)) ->
                    frame
                        { frameDeferredCheck = frameDeferredCheck frame || evalDeferredCheck eval
                        , framePgSequenceWrites =
                            Set.foldr
                                (\origin -> Map.insertWith Set.union origin (Set.singleton (evalCurrentStatement eval)))
                                (framePgSequenceWrites frame)
                                (evalPgSequenceOrigins eval)
                        }
                        : rest
            frames -> frames
        }

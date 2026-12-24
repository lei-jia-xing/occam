-- | Barrier keys, scope resolution, and history-sensitive read barriers.
module Occam.Dependency.Barrier (
    relationSchemaBarrierKeys,
    possibleCatalogQualifier,
    dedupe,
    relationTouchKeys,
    indexTouchKeys,
    triggerTouchKeys,
    sequenceTouchKeys,
    typeTouchKeys,
    domainTouchKeys,
    statsTouchKeys,
    schemaTouchKeys,
    barrierKeysForScope,
    preserveCatalogWriteAccess,
    lastBarrierDeps,
    touchersForBarrier,
    historySensitiveInputBarriers,
    addDeclaredBarrier,
) where

import Control.Applicative ((<|>))
import Data.List (unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Occam.Core.Schema (
    Ident (..),
    Name (..),
    NameRef (..),
    ReadFact (..),
    ReadMode (..),
    RelationKind (TableRelation, ViewRelation),
 )
import Occam.Core.Semantics (
    BarrierReason (
        MariaDBRowsExaminedBarrier,
        MariaDBSystemTimeHistoryBarrier,
        MySQLTableAccessBarrier,
        PhysicalRowLocatorBarrier,
        PositionalInputOrderBarrier,
        PostgreSQLSystemColumnBarrier,
        StorageMaintenanceBarrier,
        UnknownAlterBarrier,
        UnknownDDLBarrier
    ),
    BarrierScope (..),
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic),
    ObjectRef,
    ScopedBarrier (..),
    postgresHistoryColumns,
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Query (
    childrenOf,
    exactReleasedObjectStillVacant,
    storedViewSourceKeysIn,
    viewSourceRequirementsIn,
 )
import Occam.Dependency.Resolve (
    duckDBTemporaryTypeKey,
    resolveObjectKeys,
    resolveRelationKeys,
    viewScope,
 )
import Occam.Dependency.State (
    BarrierKey (..),
    Catalog (catalogTypes),
    ConstraintKey (constraintKeyTable),
    Eval (..),
    IndexKey (..),
    ObjectKey (..),
    RelationKey (..),
    RelationState (relKind, relSchemaWrites, relSourceReads, relSources),
    ScanState (..),
    SequenceKey (sequenceKeyName),
    SessionState (sessDefaultRelationSchema),
    TriggerKey (..),
    addBarrier,
    definedRelationKind,
    duckDBReadOnlyCatalogBarrier,
    hasDeclaredColumn,
    lookupRelation,
    nameLast,
    nameSuffix,
 )
import Occam.Dependency.State.Catalog (storageProofCurrent)

-- Key matching and touch-key expansion

{- | Leading qualifier of a touched catalog namespace or named object. A
two-part object may name an ordinary schema, not an attached database.
This key is suitable for possible dependency evidence, not name resolution.
-}
possibleCatalogQualifier :: BarrierKey -> Maybe Ident
possibleCatalogQualifier = \case
    SchemaBarrierKey (Name [q]) -> Just q
    SchemaBarrierKey (Name [q, _]) -> Just q
    ObjectBarrierKey obj -> case obj of
        BarrierRelationKey k -> qualified (relationKeyName k)
        BarrierIndexKey (NamedIndexKey n) -> qualified n
        BarrierIndexKey (TableIndexKey k _) -> qualified (relationKeyName k)
        BarrierTriggerKey (NamedTriggerKey n) -> qualified n
        BarrierTriggerKey (TableTriggerKey k _) -> qualified (relationKeyName k)
        BarrierSequenceKey k -> qualified (sequenceKeyName k)
        BarrierTypeKey n -> qualified n
        BarrierDomainKey n -> qualified n
        BarrierStatisticsKey n -> qualified n
        BarrierSchemaKey n -> qualified n
        BarrierConstraintKey k -> qualified (relationKeyName (constraintKeyTable k))
    _ -> Nothing
    where
        qualified (Name (q : _ : _)) = Just q
        qualified _ = Nothing

-- | Schema barrier keys inferred from multi-part relation qualifiers.
relationSchemaBarrierKeys :: RelationKey -> [BarrierKey]
relationSchemaBarrierKeys (RelationKey _ name) =
    case unsnoc (nameParts name) of
        Just (prefixParts@(_ : _), _) ->
            let prefixes = [Name (take n (nameParts name)) | n <- [1 .. length prefixParts]]
                lastPrefix = [Name [lastPart] | (_, lastPart) <- maybeToList (unsnoc prefixParts)]
             in map SchemaBarrierKey (dedupe (prefixes ++ lastPrefix))
        _ -> []

-- | Deduplicate an 'Ord' list via set conversion.
dedupe :: (Ord a) => [a] -> [a]
dedupe = Set.toList . Set.fromList

-- | Expand a 'RelationKey' into all barrier keys touched by DDL\/DML on that relation.
relationTouchKeys :: RelationKey -> [BarrierKey]
relationTouchKeys key =
    RelationBarrierKey key
        : ObjectBarrierKey (BarrierRelationKey key)
        : relationSchemaBarrierKeys key

-- | Expand an index and its optional parent table into barrier touch keys.
indexTouchKeys :: IndexKey -> Maybe RelationKey -> [BarrierKey]
indexTouchKeys key table =
    ObjectBarrierKey (BarrierIndexKey key)
        : maybe [] relationTouchKeys table

-- | Expand a trigger and its optional parent table into barrier touch keys.
triggerTouchKeys :: TriggerKey -> Maybe RelationKey -> [BarrierKey]
triggerTouchKeys key table =
    ObjectBarrierKey (BarrierTriggerKey key)
        : maybe [] relationTouchKeys table

-- | Barrier touch keys affected by sequence DDL.
sequenceTouchKeys :: SequenceKey -> [BarrierKey]
sequenceTouchKeys key = [ObjectBarrierKey (BarrierSequenceKey key)]

-- | Barrier touch keys affected by custom type DDL.
typeTouchKeys :: Name -> [BarrierKey]
typeTouchKeys name = [ObjectBarrierKey (BarrierTypeKey name)]

domainTouchKeys :: Name -> [BarrierKey]
domainTouchKeys name = [ObjectBarrierKey (BarrierDomainKey name)]

statsTouchKeys :: Name -> Maybe RelationKey -> [BarrierKey]
statsTouchKeys name table =
    ObjectBarrierKey (BarrierStatisticsKey name) : maybe [] relationTouchKeys table

-- | Barrier touch keys affected by schema DDL.
schemaTouchKeys :: Name -> [BarrierKey]
schemaTouchKeys name = [ObjectBarrierKey (BarrierSchemaKey name), SchemaBarrierKey name]

-- | Resolve a 'BarrierScope' under the active session and catalog into concrete 'BarrierKey' values.
barrierKeysForScope :: SessionState -> Catalog -> BarrierScope -> [BarrierKey]
barrierKeysForScope session catalog scope =
    case scope of
        GlobalScope -> [GlobalBarrierKey]
        SessionStateScope -> [SessionBarrierKey]
        SessionConfigKeyScope key -> [SessionConfigBarrierKey key]
        TransactionStateScope -> [TransactionBarrierKey]
        RelationScope relation ->
            map RelationBarrierKey (resolveRelationKeys session catalog relation)
        SchemaScope name -> [SchemaBarrierKey name]
        ObjectScope objectRef ->
            map ObjectBarrierKey (resolveObjectKeys session catalog objectRef)
        UserVariableScope ident -> [UserVariableBarrierKey ident]
        AnyUserVariableScope -> [AnyUserVariableBarrierKey]

{- | A scoped metadata write can reject even when no later read
touches the object. Keep a DuckDB failure on a proven released target
or a write to a bound permanent owner in a read-only transaction.
-}
preserveCatalogWriteAccess :: ScanState -> StatementId -> ObjectRef -> Eval -> Eval
preserveCatalogWriteAccess scan sid target eval
    | exactReleasedObjectStillVacant scan sid session catalog target =
        addBarrier
            (ScopedBarrier GlobalScope UnknownDDLBarrier (Just "DuckDB metadata write names a released object"))
            eval
    | Just barrier <- duckDBReadOnlyCatalogBarrier eval False
    , [owner] <- resolveObjectKeys session catalog target
    , permanentOwner owner =
        addBarrier barrier eval
    | otherwise = eval
    where
        session = evalSession eval
        catalog = evalCatalog eval
        permanentOwner (BarrierRelationKey key) =
            not (relationKeyTemp key) && isJust (definedRelationKind catalog key)
        permanentOwner (BarrierTypeKey key) =
            not (duckDBTemporaryTypeKey key) && Map.member key (catalogTypes catalog)
        permanentOwner _ = False

-- | Collect the statement IDs of the most recent barriers matching any key in the supplied list.
lastBarrierDeps :: ScanState -> [BarrierKey] -> Set StatementId
lastBarrierDeps state = foldl' addLast Set.empty
    where
        barriers = scanLastBarriers state
        addLast !acc key = case Map.lookup key barriers of
            Nothing -> acc
            Just sid -> Set.insert sid acc

touchersForBarrier :: ScanState -> BarrierKey -> Set StatementId
touchersForBarrier state = \case
    AnyUserVariableBarrierKey ->
        Map.foldlWithKey' collectVariableSlot Set.empty (scanLastBarriers state)
        where
            collectVariableSlot acc (UserVariableBarrierKey _) sid = Set.insert sid acc
            collectVariableSlot acc _ _ = acc
    SchemaBarrierKey left -> case nameLast left of
        Nothing ->
            Set.unions
                ( scanSchemaTouchersEmpty state
                    : [ touchers
                      | subMap <- Map.elems (scanSchemaTouchersByLast state)
                      , touchers <- Map.elems subMap
                      ]
                )
        Just ident ->
            let !matchingByLast = case Map.lookup ident (scanSchemaTouchersByLast state) of
                    Nothing -> []
                    Just subMap ->
                        [ touchers
                        | (right, touchers) <- Map.toList subMap
                        , nameSuffix left right || nameSuffix right left
                        ]
             in Set.unions (scanSchemaTouchersEmpty state : matchingByLast)
    key -> Map.findWithDefault Set.empty key (scanTouchers state)

{- | Observations requiring statement history rather than only the latest
value/cardinality frontier.
-}
data HistoryDependency
    = PositionalHistory
    | PhysicalRowHistory
    | MySQLAccessHistory
    | MariaDBSystemTimeHistory
    | MariaDBExaminationHistory
    deriving (Eq, Ord)

{- | Some table inputs observe history beyond the latest row/value frontier.
Positional pairing observes physical order; MySQL partition and index names observe
catalog history and may narrow the physical input. MariaDB system-time
scans observe older versions. Reuse relation touchers, including reads
deferred inside an ordinary view.
-}
historySensitiveInputBarriers ::
    Maybe RelationKey -> SessionState -> Catalog -> ReadFact -> [RelationKey] -> [ScopedBarrier]
historySensitiveInputBarriers = historySensitiveInputBarriersWith Nothing

-- The execution budget also observes physical inputs hidden behind views.
addDeclaredBarrier :: ScopedBarrier -> Eval -> Eval
addDeclaredBarrier scoped eval
    | barrierReason scoped == MariaDBRowsExaminedBarrier
    , RelationScope ref <- barrierScope scoped =
        let session = evalSession eval
            catalog = evalCatalog eval
            fact = ReadFact ref ReadData [] False
            barriers =
                historySensitiveInputBarriersWith
                    (Just MariaDBExaminationHistory)
                    Nothing
                    session
                    catalog
                    fact
                    (resolveRelationKeys session catalog ref)
         in foldr addBarrier eval barriers
    | barrierReason scoped == StorageMaintenanceBarrier
    , RelationScope ref <- barrierScope scoped =
        let session = evalSession eval
            catalog = evalCatalog eval
            proven key = case lookupRelation catalog key of
                Just relation -> relKind relation == TableRelation && storageProofCurrent catalog relation
                Nothing -> False
            inputs = [key | RelationBarrierKey key <- Set.toList (evalTouches eval)]
            local = case resolveRelationKeys session catalog ref of
                [key] -> proven key && all proven inputs
                _ -> False
         in -- A physical row rewrite only preserves affirmative local-engine
            -- evidence when all its touched relations have current proof.
            addBarrier (if local then scoped else scoped {barrierReason = UnknownAlterBarrier}) eval
    | otherwise = addBarrier scoped eval

historySensitiveInputBarriersWith ::
    Maybe HistoryDependency ->
    Maybe RelationKey ->
    SessionState ->
    Catalog ->
    ReadFact ->
    [RelationKey] ->
    [ScopedBarrier]
historySensitiveInputBarriersWith requestedHistory parent session catalog fact keys
    | readMode fact == ReadSchema = []
    | null keys = maybeToList (unknownIdentity <$> startMode)
    | otherwise = go Set.empty [(parent, False, startMode, key, inputColumns fact) | key <- keys]
    where
        startMode = requestedHistory <|> historyReason (readMode fact)
        inputColumns source
            | readMode source `elem` [ReadRowCount, ReadRowExistence] = Just Set.empty
            | null (readColumns source) = Nothing
            | otherwise = Just (Set.fromList (readColumns source))
        -- A heap update can move a PostgreSQL tuple. DuckDB may also
        -- delete and reinsert rows on indexed or nested assignments.
        -- Neither row location is determined by the last value written.
        locator = case sessDefaultRelationSchema session of
            Just PostgreSQLPublic -> Just (Ident "ctid")
            Just DuckDBMain -> Just (Ident "rowid")
            _ -> Nothing
        physical rel columns
            | relKind rel /= ViewRelation
            , Just col <- locator
            , maybe False (Set.member col) columns
            , not (hasDeclaredColumn rel col) =
                Just PhysicalRowHistory
            | otherwise = Nothing

        -- A plain star does not include hidden attributes. Follow actual
        -- projection requirements through views, including predicates.
        systemHistory rel columns =
            [ ScopedBarrier GlobalScope PostgreSQLSystemColumnBarrier Nothing
            | sessDefaultRelationSchema session == Just PostgreSQLPublic
            , relKind rel /= ViewRelation
            , requested <- maybeToList columns
            , any
                (\column -> Set.member column requested && not (hasDeclaredColumn rel column))
                postgresHistoryColumns
            ]

        go _ [] = []
        go seen (entry@(enclosing, uncertain, reason, key, columns) : rest)
            | Set.member entry seen = go seen rest
            | otherwise =
                let seen' = Set.insert entry seen
                 in case lookupRelation catalog key of
                        Nothing -> maybeToList (unknownIdentity <$> reason) ++ go seen' rest
                        Just rel ->
                            let own =
                                    [ if uncertain then unknownIdentity why else barrier why key rel
                                    | why <- maybeToList (reason <|> physical rel columns)
                                    ]
                                -- A locator projected by a view need not be
                                -- observed by a caller reading another output.
                                scope = viewScope enclosing key
                                required = viewSourceRequirementsIn enclosing session catalog key rel columns
                                requested source k
                                    | isNothing locator = Nothing
                                    | Just (Just cs) <- Map.lookup k required = Just cs
                                    | otherwise = inputColumns source
                                sources =
                                    [ (historyReason (readMode source), sourceKey, requested source sourceKey)
                                    | relKind rel == ViewRelation
                                    , source <- relSourceReads rel
                                    , sourceKey <- storedViewSourceKeysIn enclosing session catalog key rel (readSource source)
                                    ]
                                -- An unqualified stored source whose binding
                                -- changed cannot prove a physical identity.
                                changedBinding =
                                    any ((== 1) . length . nameParts . nameRefName . readSource) (relSourceReads rel)
                                        && Set.fromList [k | (_, k, _) <- sources] /= relSources rel
                                present =
                                    [(scope, uncertain || changedBinding, reason <|> marked, k, cols) | (marked, k, cols) <- sources]
                                priorReason =
                                    reason <|> listToMaybe (mapMaybe (historyReason . readMode) (relSourceReads rel))
                                prior =
                                    [ (scope, True, priorReason, k, Nothing)
                                    | changedBinding
                                    , relKind rel == ViewRelation
                                    , k <- Set.toList (relSources rel)
                                    ]
                             in systemHistory rel columns ++ own ++ go seen' (present ++ prior ++ rest)

        historyReason = \case
            ReadPositionalInput -> Just PositionalHistory
            ReadMySQLTableAccess -> Just MySQLAccessHistory
            ReadMariaDBSystemTime -> Just MariaDBSystemTimeHistory
            _ -> Nothing

        -- A rename can retain catalog state but change the keys of scan
        -- touchers. A modifier applied to a view is not a known base-table
        -- access. Neither case is proof of one relation's full history.
        barrier reason key rel
            | reason == PhysicalRowHistory
            , not (null (childrenOf session catalog key))
                || resolveRelationKeys session catalog (NameRef (relationKeyName key) (relationKeyTemp key)) /= [key] =
                unknownIdentity reason
            | reason == MySQLAccessHistory && relKind rel /= TableRelation =
                unknownIdentity reason
            | not (Set.null (relSchemaWrites rel)) =
                let (barrierKind, schemaDetail, _) = historyDescription reason
                 in ScopedBarrier GlobalScope barrierKind (Just schemaDetail)
            | otherwise =
                let (barrierKind, _, _) = historyDescription reason
                 in ScopedBarrier
                        (RelationScope (NameRef (relationKeyName key) (relationKeyTemp key)))
                        barrierKind
                        Nothing
        unknownIdentity reason =
            let (barrierKind, _, unknownDetail) = historyDescription reason
             in ScopedBarrier GlobalScope barrierKind (Just unknownDetail)

        historyDescription = \case
            PhysicalRowHistory ->
                ( PhysicalRowLocatorBarrier
                , "schema changes can obscure physical row history"
                , "ambiguous physical row history"
                )
            PositionalHistory ->
                ( PositionalInputOrderBarrier
                , "schema changes can obscure positional input history"
                , "unresolved physical input to a positional join"
                )
            MySQLAccessHistory ->
                ( MySQLTableAccessBarrier
                , "schema changes can obscure modified table access history"
                , "unresolved physical input to MySQL table modifiers"
                )
            MariaDBSystemTimeHistory ->
                ( MariaDBSystemTimeHistoryBarrier
                , "schema changes can obscure system-versioned input history"
                , "unresolved system-versioned input"
                )
            MariaDBExaminationHistory ->
                ( MariaDBRowsExaminedBarrier
                , "schema changes can obscure input history under an examination budget"
                , "unresolved input under an examination budget"
                )

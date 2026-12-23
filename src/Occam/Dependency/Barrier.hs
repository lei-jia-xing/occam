-- | Barrier keys: matching, touch-key expansion, and scope lookup.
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
) where

import Data.List (unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Occam.Core.Schema (Ident, Name (..))
import Occam.Core.Semantics (
    BarrierReason (UnknownDDLBarrier),
    BarrierScope (..),
    ObjectRef,
    ScopedBarrier (..),
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Query (exactReleasedObjectStillVacant)
import Occam.Dependency.Resolve (duckDBTemporaryTypeKey, resolveObjectKeys, resolveRelationKeys)
import Occam.Dependency.State (
    BarrierKey (..),
    Catalog (catalogTypes),
    ConstraintKey (constraintKeyTable),
    Eval (..),
    IndexKey (..),
    ObjectKey (..),
    RelationKey (..),
    ScanState (..),
    SequenceKey (sequenceKeyName),
    SessionState,
    TriggerKey (..),
    addBarrier,
    definedRelationKind,
    duckDBReadOnlyCatalogBarrier,
    nameLast,
    nameSuffix,
 )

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

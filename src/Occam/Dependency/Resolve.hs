-- | Name resolution: namespace prefixes, search paths, and fallback keys.
module Occam.Dependency.Resolve (
    qualifyDefinitionName,
    qualifyRelationDefinitionName,
    canonicalSchemaName,
    possibleDuckSchemaKeys,
    duckDBTemporarySchemaKey,
    duckDBTemporaryTypeKey,
    qualifyObjectName,
    qualifyReferenceName,
    qualifyRenameName,
    relationFallbackKey,
    relationSlotJustDropped,
    exactReleasedRelationStatement,
    vacantRelationRelease,
    releasedRelationName,
    creationFallbacks,
    CreationObject (..),
    creationCollision,
    sequenceFallbackKey,
    resolveRelationKeys,
    unambiguousExternalRelation,
    resolveDuckMacroKeys,
    possibleDuckRelationOwner,
    resolvePostgresRelationAtDefinition,
    childSchemaParent,
    resolvePermanentRelationKeys,
    resolveViewSourceKeys,
    resolveViewSourceKeysIn,
    viewScope,
    duckViewOwnerNames,
    duckOwnerNamespaceNames,
    resolveSequenceKeys,
    boundDuckDBSequence,
    boundDuckDBDefaultSequence,
    boundPgSequence,
    tableSequenceOwner,
    tableSchemaIndexKey,
    indexLookupPath,
    indexOwnerFallbacks,
    uncertainIndexDrop,
    resolveIndexKeys,
    resolveTriggerKeys,
    resolveSchemaObjectName,
    resolveTypeKeys,
    resolveDuckAlterTypeKeys,
    uncertainTypeOwner,
    qualifyTypeName,
    typeLookupPath,
    viewTypeLookupPath,
    tableTypePath,
    postgresDomainTarget,
    postgresRowTypeName,
    postgresRowOwner,
    resolveDomainKeys,
    resolveStatisticsKeys,
    schemaIndexNames,
    schemaTriggerNames,
    resolveConstraintKeys,
    resolveObjectKeys,
) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.List (find, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Occam.Core.Schema (
    ConstraintRef (..),
    DuckMacroRef (..),
    ForeignKey (..),
    ForeignKeyParentBinding (..),
    Ident (..),
    IndexRef (..),
    Name (..),
    NameRef (..),
    TriggerRef (..),
 )
import Occam.Core.Semantics qualified as Core
import Occam.Core.Types (StatementId (..))
import Occam.Dependency.State (
    Catalog (..),
    ConstraintIdentity (..),
    ConstraintKey (..),
    DomainState (domainStateFallbacks),
    DuckScope (..),
    IndexKey (..),
    IndexState (indexStateTable),
    ObjectKey (..),
    RelationKey (..),
    RelationNameEvent (CoupledName, DropOnly),
    RelationState (relCreationFallbacks, relDefinition),
    SequenceKey (..),
    SequenceState (sequenceDefinition, sequenceOrigin),
    SessionState (..),
    TriggerKey (..),
    TypeState (typeStateFallbacks),
    configuredSearchPath,
    effectiveNamespacePrefix,
    effectiveSearchPath,
    nameLast,
    nameSuffix,
 )

-- An explicit but unresolved path (e.g. $user) is not the default path.
defaultObjectPath :: SessionState -> [Name]
defaultObjectPath session
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , null (configuredSearchPath session) =
        [Name [Ident "public"]]
    | otherwise = effectiveSearchPath session

-- | Qualify a newly defined object name according to session namespace prefix and @search_path@.
qualifyDefinitionName :: SessionState -> Name -> Bool -> Name
qualifyDefinitionName session name@(Name parts) temporary
    | length parts /= 1 = canonicalObjectName session name
    | temporary && not (sessTempInNamespace session) = name
    | otherwise =
        case effectiveNamespacePrefix session of
            prefix@(_ : _) -> canonicalObjectName session (Name (prefix ++ parts))
            []
                | temporary -> name
                | otherwise ->
                    case defaultObjectPath session of
                        Name searchParts : _ | not (null searchParts) -> Name (searchParts ++ parts)
                        _ -> name

-- | Qualify a permanent object name using active session schema rules.
qualifyObjectName :: SessionState -> Name -> Name
qualifyObjectName session name = qualifyDefinitionName session name False

-- | Alias for 'qualifyObjectName' when resolving object references.
qualifyReferenceName :: SessionState -> Name -> Name
qualifyReferenceName = qualifyObjectName

-- The embedded DuckDB baseline starts in memory.main. An explicit
-- catalog is not a schema alias: it bypasses the temporary catalog.
-- Leave a different configured catalog alone.
inMemoryCatalog :: SessionState -> Bool
inMemoryCatalog session =
    sessDefaultRelationSchema session == Just Core.DuckDBMain
        && case effectiveNamespacePrefix session of
            [] -> True
            [Ident "memory", _] -> True
            _ -> False

-- A schema DDL target inherits a database, not the schema component of
-- the current path. Bare local path entries refer to the memory catalog.
possibleDuckSchemaKeys :: SessionState -> Name -> Set.Set Name
possibleDuckSchemaKeys session (Name [schema])
    | PossibleSchemas paths <- sessDuckScope session =
        Set.map
            ( \case
                Name [catalog, _] | catalog /= Ident "memory" -> Name [catalog, schema]
                _ -> Name [schema]
            )
            paths
possibleDuckSchemaKeys _ _ = Set.empty

canonicalSchemaName :: SessionState -> Name -> Name
canonicalSchemaName session (Name [Ident "memory", schema])
    | sessDefaultRelationSchema session == Just Core.DuckDBMain = Name [schema]
canonicalSchemaName session (Name [schema])
    | sessDefaultRelationSchema session == Just Core.DuckDBMain
    , let owner = case effectiveNamespacePrefix session of
            [catalog, _] -> Just catalog
            _ -> case configuredSearchPath session of
                Core.SearchPathName (Name [catalog, _]) : _ -> Just catalog
                _ -> Nothing
    , Just catalog <- owner
    , catalog /= Ident "memory" =
        Name [catalog, schema]
canonicalSchemaName _ name = name

{- | DuckDB schema keys retain an explicit catalog qualifier except for
the default memory catalog. A schema named temp is not itself a catalog.
-}
duckDBTemporarySchemaKey :: Name -> Bool
duckDBTemporarySchemaKey (Name [Ident "temp", _]) = True
duckDBTemporarySchemaKey _ = False

-- Use the same key for a schema and the owner of its objects,
-- including sequences and types, not only relations.
canonicalObjectName :: SessionState -> Name -> Name
canonicalObjectName session (Name [Ident "memory", schema, part])
    | inMemoryCatalog session = Name [schema, part]
canonicalObjectName _ name = name

{- | Resolve the default permanent schema after explicit session rules.
DuckDB also accepts @CREATE TEMP TABLE main.t@ and @temp.main.t@;
both describe the same temporary relation as @temp.t@.
-}
qualifyRelationDefinitionName :: SessionState -> Name -> Bool -> Name
qualifyRelationDefinitionName session (Name [Ident "memory", part]) False
    | inMemoryCatalog session =
        case effectiveNamespacePrefix session of
            [_, schema] -> Name [schema, part]
            -- memory.t uses the first *catalog-qualified* path entry,
            -- not a bare schema that happens to be first for t.
            _ -> case [s | Core.SearchPathName (Name [Ident "memory", s]) <- configuredSearchPath session] of
                schema : _ -> Name [schema, part]
                [] -> Name [Ident "main", part]
qualifyRelationDefinitionName session name temporary =
    case qualifyDefinitionName session name temporary of
        Name [part]
            | Just Core.DuckDBMain <- sessDefaultRelationSchema session -> Name [Ident "main", part]
            | Just Core.SQLiteMain <- sessDefaultRelationSchema session
            , not temporary ->
                Name [Ident "main", part]
        qualified -> qualified

-- | Qualify the target name of a @RENAME@ operation, preserving the old schema when unqualified.
qualifyRenameName :: Name -> Name -> Name
qualifyRenameName (Name oldParts) newName@(Name newParts)
    | Just (prefixParts@(_ : _), _) <- unsnoc oldParts
    , [_] <- newParts =
        Name (prefixParts ++ newParts)
    | otherwise = newName

{- | An unqualified REFERENCES in SQLite, DuckDB and InnoDB belongs
to the child's namespace, not a temp-first lookup at a later write.
PostgreSQL instead binds the first live relation in its search path.
-}
childSchemaParent :: SessionState -> NameRef -> ForeignKey -> Maybe NameRef
childSchemaParent session (NameRef owner temporary) fk =
    case foreignKeyParentBinding fk of
        BindParentAtDefinition
            | inMemoryCatalog session
            , Name [schema, _] <- owner
            , Just resolved <- duckDBForeignKeyParent schema temporary (foreignKeyParent fk) ->
                Just resolved
            | sessDefaultRelationSchema session /= Just Core.PostgreSQLPublic -> Just parent
        ParentByName
            | Just Core.SQLiteMain <- sessDefaultRelationSchema session
            , NameRef (Name [_]) False <- foreignKeyParent fk ->
                Just parent
        _ -> Nothing
    where
        name = nameRefName (foreignKeyParent fk)
        parent = NameRef qualified temporary
        qualified = case name of
            Name [_] -> qualifyRenameName owner name
            _ -> qualifyRelationDefinitionName session name temporary

-- In the embedded DuckDB catalog, missing qualifiers inherit from the
-- child, not the current session. Preserve explicitly named catalogs, even
-- when that names the opposite persistence and will be rejected at binding.
duckDBForeignKeyParent :: Ident -> Bool -> NameRef -> Maybe NameRef
duckDBForeignKeyParent childSchema childTemp (NameRef (Name parts) explicitTemp) =
    case parts of
        [part] -> inSchema (explicitTemp || childTemp) childSchema part
        [Ident "memory", part] | not explicitTemp -> inSchema False childSchema part
        [schema, part] -> inSchema (explicitTemp || childTemp) schema part
        [Ident "memory", schema, part] | not explicitTemp -> inSchema False schema part
        _ -> Nothing
    where
        inSchema temporary schema part = Just (NameRef (Name [schema, part]) temporary)

-- | Fallback 'RelationKey' derived solely from session rules when no matching catalog entry exists.
relationFallbackKey :: SessionState -> NameRef -> RelationKey
relationFallbackKey session (NameRef name temporary) =
    qualifiedKey session temporary (qualifyRelationDefinitionName session name temporary)

{- | True when an external relation reference (absent from the local catalog)
resolves to a single unambiguous namespace slot rather than a multi-entry
search path, attached SQLite schema, or ambiguous DuckDB catalog.
-}
unambiguousExternalRelation :: SessionState -> NameRef -> Bool
unambiguousExternalRelation session ref@(NameRef (Name parts) temporary) =
    not (possibleDuckRelationOwner session ref)
        && ( length parts > 1
                || temporary
                || ( length (effectiveSearchPath session) <= 1
                        && Core.SearchPathCurrentUser `notElem` configuredSearchPath session
                        && null (sessAttachedSchemas session)
                        && Map.null (sessOpaqueAttachBy session)
                        && not (duckDBNonMainFallback session)
                        && case sessDuckScope session of
                            PossibleSchemas _ -> False
                            _ -> True
                   )
           )
    where
        duckDBNonMainFallback sess =
            inMemoryCatalog sess && case effectiveNamespacePrefix sess of
                [_, schema] -> schema /= Ident "main"
                _ -> False

-- | Fallback 'SequenceKey' derived solely from session rules when no matching sequence exists.
sequenceFallbackKey :: SessionState -> NameRef -> SequenceKey
sequenceFallbackKey session (NameRef name temporary)
    | Just Core.DuckDBMain <- sessDefaultRelationSchema session =
        SequenceKey temporary (qualifyRelationDefinitionName session name temporary)
    | temporary = SequenceKey True (qualifyDefinitionName session name True)
    | otherwise = qualifiedKey session False (qualifyReferenceName session name)

-- A bare CREATE under search_path=pg_temp,... has a temporary owner
-- even when the statement did not spell TEMP.
qualifiedKey :: (ScopedKey k) => SessionState -> Bool -> Name -> k
qualifiedKey session _ (Name [schema, part])
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , Just schema == sessTempSchema session =
        scopedKey True (Name [part])
qualifiedKey _ temporary name = scopedKey temporary name

class ScopedKey k where
    scopedKey :: Bool -> Name -> k
    scopedKeyParts :: k -> Maybe (Bool, Name)

instance ScopedKey RelationKey where
    scopedKey = RelationKey
    scopedKeyParts (RelationKey temporary name) = Just (temporary, name)

instance ScopedKey SequenceKey where
    scopedKey = SequenceKey
    scopedKeyParts (SequenceKey temporary name) = Just (temporary, name)

-- | Resolve namespaced catalog keys for relations and sequences.
resolveNamespacedKeys ::
    (Ord k, ScopedKey k) =>
    Bool ->
    (Catalog -> Map.Map k v) ->
    (Catalog -> Name -> [k]) ->
    (SessionState -> NameRef -> k) ->
    SessionState ->
    Catalog ->
    NameRef ->
    [k]
resolveNamespacedKeys allowTemp entriesOf wildcardOf fallbackKeyOf session catalog ref@(NameRef name temporary)
    | temporary && not allowTemp = []
    -- DuckDB applies the same namespace search to relations and sequences.
    -- Explicit memory.x chooses the catalog and bypasses temp.
    | inMemoryCatalog session
    , not temporary
    , Ident "memory" : _ : _ <- nameParts name =
        [permFallbackKey]
    -- main is a schema, so the temporary catalog can still shadow main.x.
    | allowTemp
    , Just Core.DuckDBMain <- sessDefaultRelationSchema session
    , let temp = fallbackKeyOf session ref {nameRefTemp = True}
    , temporary || Map.member temp entries =
        [temp]
    | PossibleSchemas alternatives <- sessDuckScope session
    , not temporary
    , Name [part] <- name =
        let may = Set.toList (Set.map (\(Name prefix) -> scopedKey False (Name (prefix ++ [part]))) alternatives)
            present = filter (`Map.member` entries) may
         in if null present then [permFallbackKey] else present
    -- The selected schema precedes main for an unqualified reference.
    | inMemoryCatalog session
    , [_, _] <- effectiveNamespacePrefix session
    , Name [part] <- name =
        let fallback = scopedKey False (Name [Ident "main", part])
         in if Map.member permFallbackKey entries || Map.notMember fallback entries
                then [permFallbackKey]
                else [fallback]
    | temporary = [qualifiedTempKey]
    | isQualified =
        if allowTemp && sessTempInNamespace session && Map.member temporaryKey entries
            then [temporaryKey]
            else [scopedKey False (canonicalObjectName session name)]
    | allowTemp
    , Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , not (null (effectiveSearchPath session)) =
        case firstExisting (postgresCandidates session name ++ [directKey]) of
            Just key -> [key]
            Nothing -> [permFallbackKey]
    | allowTemp && Map.member qualifiedTempKey entries = [qualifiedTempKey]
    | not (null prefixKeys) = prefixKeys
    | null (effectiveSearchPath session) =
        case firstExisting (directKey : permFallbackKey : attachedKeys) of
            Just key -> [key]
            Nothing -> case wildcardMatches of
                [] -> [permFallbackKey]
                matches -> matches
    | otherwise =
        case firstExisting searchKeys of
            Just key -> [key]
            Nothing -> [permFallbackKey]
    where
        entries = entriesOf catalog
        isQualified = case nameParts name of
            (_ : _ : _) -> True
            _ -> False
        temporaryKey = scopedKey True name
        qualifiedTempKey =
            if sessTempInNamespace session && not isQualified
                then case effectiveNamespacePrefix session of
                    [] -> temporaryKey
                    prefix -> scopedKey True (Name (prefix ++ nameParts name))
                else temporaryKey
        directKey = scopedKey False name
        permFallbackKey = fallbackKeyOf session (NameRef name False)
        attachedKeys =
            [ scopedKey False (Name [schema, part])
            | Just Core.SQLiteMain <- [sessDefaultRelationSchema session]
            , Name [part] <- [name]
            , schema <- sessAttachedSchemas session
            ]
        prefixKeys =
            case effectiveNamespacePrefix session of
                [] -> []
                _ -> [scopedKey False (qualifyObjectName session name)]
        searchKeys =
            prefixKeys
                ++ [ scopedKey False (Name (nameParts entry ++ nameParts name))
                   | entry <- effectiveSearchPath session
                   ]
                ++ [directKey]
        firstExisting = find (`Map.member` entries)
        wildcardMatches = wildcardOf catalog name

wildcardScan :: (ScopedKey k) => (Catalog -> Map.Map k v) -> Catalog -> Name -> [k]
wildcardScan entriesOf catalog name
    | Map.null entries = []
    | otherwise =
        Map.foldrWithKey
            ( \key _ acc ->
                case scopedKeyParts key of
                    Just (False, stored) | nameSuffix name stored -> key : acc
                    _ -> acc
            )
            []
            entries
    where
        entries = entriesOf catalog

resolveRelationWildcard :: Catalog -> Name -> [RelationKey]
resolveRelationWildcard catalog name =
    case nameLast name of
        Nothing -> wildcardScan catalogRelations catalog name
        Just ident ->
            case Map.lookup ident (catalogRelationsByLast catalog) of
                Nothing -> []
                Just keys ->
                    [ key
                    | key <- Set.toList keys
                    , nameSuffix name (relationKeyName key)
                    ]

-- PostgreSQL skips missing search_path entries. A schema absent
-- from the script may still exist on the server. Remember alternatives
-- at declaration time, stopping at the first known schema. Do not bind
-- a later qualified miss to an arbitrary same-named relation.
creationFallbacks :: SessionState -> Catalog -> NameRef -> Set.Set Name
creationFallbacks session catalog (NameRef (Name [_]) False)
    | PossibleSchemas alternatives <- sessDuckScope session = alternatives
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , null (effectiveNamespacePrefix session) =
        case effectiveSearchPath session of
            []
                | Core.SearchPathCurrentUser `elem` configuredSearchPath session ->
                    Map.keysSet (catalogSchemas catalog)
                        `Set.union` Set.fromList [name | Core.SearchPathName name <- configuredSearchPath session]
            first : rest | not (known first) -> Set.fromList (possible rest)
            _ -> Set.empty
    where
        known schema@(Name [part]) =
            part `elem` [Ident "public", Ident "pg_catalog"]
                || Just part == sessTempSchema session
                || Map.member schema (catalogSchemas catalog)
        known _ = False
        possible [] = []
        possible (schema : rest) = schema : if known schema then [] else possible rest
creationFallbacks _ _ _ = Set.empty

-- A relation owns a pg_class slot and a row type. Sequences have
-- no row type; scalar types do not compete for sequence names.
data CreationObject = RelationObject | SequenceObject | TypeObject
    deriving (Eq)

-- Reusing a provisional key can overwrite a different physical object
-- after a namespace change. Between distinct keys only conditional or
-- replacing definitions can succeed while hitting an existing object.
creationCollision :: CreationObject -> SessionState -> Catalog -> NameRef -> Bool -> Bool
creationCollision object session catalog ref canUseExisting
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , Just part <- nameLast (nameRefName ref) =
        (object /= SequenceObject && any (uncertainTypeOwner catalog) (postgresRowTypeName session key))
            || any relationOverlap (Map.findWithDefault Set.empty part (catalogRelationsByLast catalog))
            || (object /= TypeObject && any sequenceOverlap (sequenceCandidates part))
    | otherwise = False
    where
        key = relationFallbackKey session ref
        options = creationFallbacks session catalog ref
        relationOverlap other =
            any (overlap other . relCreationFallbacks) (Map.lookup other (catalogRelations catalog))
        sequenceCandidates part
            | canUseExisting && not (Set.null options && Map.null (catalogSequenceFallbacks catalog)) =
                [ other | other <- Map.keys (catalogSequences catalog), nameLast (sequenceKeyName other) == Just part
                ]
            | otherwise = [sequenceFallbackKey session ref]
        sequenceOverlap other@(SequenceKey temporary name) =
            Map.member other (catalogSequences catalog)
                && overlap
                    (RelationKey temporary name)
                    (Map.findWithDefault Set.empty other (catalogSequenceFallbacks catalog))
        overlap other old
            | key == other = old /= options
            | otherwise = canUseExisting && not (Set.disjoint (schemas key options) (schemas other old))
        schemas owner = maybe id Set.insert (ownerSchema session owner)

ownerSchema :: (ScopedKey k) => SessionState -> k -> Maybe Name
ownerSchema session key = case scopedKeyParts key of
    Just (False, Name [catalog, schema, _]) | Just Core.DuckDBMain <- sessDefaultRelationSchema session -> Just (Name [catalog, schema])
    Just (False, Name [schema, _]) -> Just (Name [schema])
    Just (True, _) -> Name . pure <$> sessTempSchema session
    _ -> Nothing

-- Unknown creation slots can match a path entry with no exact occupant.
-- Use the same candidates for immediate lookups and stored bindings.
creationCandidates :: SessionState -> Catalog -> Ident -> [RelationKey] -> [RelationKey]
creationCandidates session catalog part =
    possibleOwners
        session
        (catalogRelations catalog)
        [ (key, relCreationFallbacks rel)
        | key <- Set.toList (Map.findWithDefault Set.empty part (catalogRelationsByLast catalog))
        , Just rel <- [Map.lookup key (catalogRelations catalog)]
        ]

possibleOwners ::
    (Ord k, ScopedKey k) => SessionState -> Map.Map k a -> [(k, Set.Set Name)] -> [k] -> [k]
possibleOwners session entries candidates slots
    | Set.null missing = []
    | otherwise =
        [ candidate
        | (candidate, alternatives) <- candidates
        , not (Set.disjoint missing alternatives)
        ]
    where
        missing =
            Set.fromList
                [ schema
                | slot <- slots
                , Map.notMember slot entries
                , Just schema <- [ownerSchema session slot]
                ]

-- The first known match can be preceded by a skipped creation slot,
-- both for tables and for PostgreSQL sequences read as relations.
withCreationCandidates ::
    (Eq k, ScopedKey k) => SessionState -> NameRef -> (Ident -> [k] -> [k]) -> [k] -> [k]
withCreationCandidates session ref candidates resolved
    | Just Core.DuckDBMain <- sessDefaultRelationSchema session
    , Just part <- nameLast (nameRefName ref) =
        resolved ++ filter (`notElem` resolved) (candidates part resolved)
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , [key] <- resolved
    , Just part <- nameLast (nameRefName ref) =
        let
            -- A possible match can precede the first known match.
            path = case ref of
                NameRef name@(Name [_]) False -> takeWhile (/= key) (postgresCandidates session name)
                _ -> []
         in
            key : filter (/= key) (candidates part (key : path))
    | otherwise = resolved

resolveDuckMacroKeys :: SessionState -> Catalog -> DuckMacroRef -> [RelationKey]
resolveDuckMacroKeys session catalog (DuckMacroRef kind ref) =
    let entries = Map.findWithDefault Map.empty kind . catalogDuckMacros
     in resolveNamespacedKeys True entries (\_ _ -> []) relationFallbackKey session catalog ref

{- | A singleton filtered from existing objects is not a proof that a bare
mutation binds it: the selected catalog may have no such object at all.
-}
possibleDuckRelationOwner :: SessionState -> NameRef -> Bool
possibleDuckRelationOwner session (NameRef (Name [_]) False) =
    case sessDuckScope session of
        PossibleSchemas _ -> True
        _ -> False
possibleDuckRelationOwner _ _ = False

-- | Resolve all matching permanent and temporary relation keys in the catalog.
resolveRelationKeys :: SessionState -> Catalog -> NameRef -> [RelationKey]
resolveRelationKeys session catalog ref =
    withCreationCandidates session ref (creationCandidates session catalog) $
        resolveNamespacedKeys
            True
            catalogRelations
            resolveRelationWildcard
            relationFallbackKey
            session
            catalog
            ref

{- | Without a catalog history proof, require an immediately preceding
release of the exact relation slot.
-}
relationSlotJustDropped :: StatementId -> SessionState -> Catalog -> NameRef -> Bool
relationSlotJustDropped sid session catalog ref
    | Just released <- exactReleasedRelationStatement session catalog ref =
        unStatementId sid == unStatementId released + 1
    | otherwise = False

{- | A release for a vacant exact relation slot, not a bare spelling
that could fall through to a namesake in another namespace.
-}
exactReleasedRelationStatement :: SessionState -> Catalog -> NameRef -> Maybe StatementId
exactReleasedRelationStatement session catalog ref@(NameRef (Name parts) temporary)
    | exactNamespace
    , [key] <- resolveRelationKeys session catalog ref =
        if sessDefaultRelationSchema session `elem` [Just Core.DuckDBMain, Just Core.SQLiteMain]
            then vacantRelationRelease catalog key
            else case releasedRelationName catalog key of
                Just (DropOnly released) -> Just released
                _ -> Nothing
    | otherwise = Nothing
    where
        exactNamespace =
            case sessDefaultRelationSchema session of
                Just Core.SQLiteMain ->
                    temporary || case parts of
                        [Ident "main", _] -> True
                        _ -> False
                Just Core.DuckDBMain ->
                    temporary || case parts of
                        [Ident "memory", _, _] -> True
                        _ -> False
                Just Core.PostgreSQLPublic -> temporary || length parts == 2
                _ -> False

{- | A rename or coupled drop also releases an already resolved slot.
Both rename endpoints have an event, but 'releasedRelationName'
excludes the occupied endpoint.
-}
vacantRelationRelease :: Catalog -> RelationKey -> Maybe StatementId
vacantRelationRelease catalog key = case releasedRelationName catalog key of
    Just (DropOnly released) -> Just released
    Just (CoupledName released) -> Just released
    Nothing -> Nothing

-- | Latest release of an exact slot that is still vacant.
releasedRelationName :: Catalog -> RelationKey -> Maybe RelationNameEvent
releasedRelationName catalog key
    | Map.member key (catalogRelations catalog) = Nothing
    | otherwise = do
        part <- nameLast (relationKeyName key)
        events <- Map.lookup part (catalogNameHistory catalog)
        Map.lookup key events

{- | PostgreSQL stored definitions bind an existing relation in the active path;
suffix matches in unrelated schemas are not evidence of a binding.
-}
resolvePostgresRelationAtDefinition :: SessionState -> Catalog -> NameRef -> [RelationKey]
resolvePostgresRelationAtDefinition session catalog ref@(NameRef name temporary) =
    case name of
        Name [part]
            | not temporary ->
                let (prior, matches) = break present (postgresCandidates session name)
                    alternatives = creationCandidates session catalog part prior
                 in case matches of
                        key : _ -> key : filter (/= key) alternatives
                        [] -> alternatives
        _ -> filter present (resolveRelationKeys session catalog ref)
    where
        present = (`Map.member` catalogRelations catalog)

-- The PG temporary schema is first only when the path does not place it
-- explicitly. Share that order with bare sequence calls and view binding.
postgresCandidates :: (ScopedKey k) => SessionState -> Name -> [k]
postgresCandidates session name =
    concatMap inSchema (withTemporarySchema session path)
    where
        public = Name [Ident "public"]
        path = case effectiveNamespacePrefix session of
            prefix@(_ : _) -> [Name prefix]
            [] -> case effectiveSearchPath session of
                [] -> [public]
                entries -> entries
        inSchema (Name [part]) | Just part == sessTempSchema session = [scopedKey True name]
        -- An unresolved symbolic path can leave the owner unqualified.
        inSchema schema@(Name parts) =
            scopedKey False (Name (parts ++ nameParts name))
                : [scopedKey False name | schema == public]

withTemporarySchema :: SessionState -> [Name] -> [Name]
withTemporarySchema session path = case sessTempSchema session of
    Just schema | Name [schema] `notElem` path -> Name [schema] : path
    _ -> path

-- | Resolve only permanent (non-temporary) relation keys in the catalog.
resolvePermanentRelationKeys :: SessionState -> Catalog -> NameRef -> [RelationKey]
resolvePermanentRelationKeys = resolveNamespacedKeys False catalogRelations resolveRelationWildcard relationFallbackKey

-- | Resolve relation references inside a view definition, honoring temp-shadowing rules.
resolveViewSourceKeys :: RelationKey -> SessionState -> Catalog -> NameRef -> [RelationKey]
resolveViewSourceKeys = resolveViewSourceKeysIn Nothing

-- DuckDB temporary views retain the nearest permanent view's
-- schema. Track this independently of the recursion guard.
viewScope :: Maybe RelationKey -> RelationKey -> Maybe RelationKey
viewScope enclosing viewKey
    | relationKeyTemp viewKey = enclosing
    | otherwise = Just viewKey

{- | Possible canonical owner-local names for objects used by a stored
DuckDB view. Both macros and sequences live outside the relation map;
use the same owner prefix without reinterpreting it in the reader's
catalog. Callers also retain ordinary live lookup candidates.
-}
duckViewOwnerNames :: Maybe RelationKey -> NameRef -> [Name]
duckViewOwnerNames scope ref =
    case scope >>= unsnoc . nameParts . relationKeyName of
        Just (namespace, _) -> duckOwnerNamespaceNames namespace ref
        Nothing -> []

{- | Canonical candidates from a known DuckDB namespace, independent of the
reader's catalog. The caller still uses ordinary lookup for other candidates.
-}
duckOwnerNamespaceNames :: [Ident] -> NameRef -> [Name]
duckOwnerNamespaceNames namespace ref =
    case (namespace, ref) of
        ([schema], NameRef (Name [part]) False) ->
            [Name [schema, part], Name [Ident "main", part]]
        ([_], NameRef (Name [schema, part]) False) ->
            [Name [schema, part]]
        ([db, schema], NameRef (Name [part]) False) ->
            [Name [db, schema, part], Name [db, Ident "main", part]]
        ([db, _], NameRef (Name [schema, part]) False) ->
            [Name [db, schema, part]]
        _ -> []

-- A stored temporary view inherits a permanent caller's schema,
-- not its catalog: memory.t still bypasses the temporary namespace.
resolveViewSourceKeysIn ::
    Maybe RelationKey -> RelationKey -> SessionState -> Catalog -> NameRef -> [RelationKey]
resolveViewSourceKeysIn enclosing key session catalog ref
    | not (relationKeyTemp key) && sessPermViewIgnoresTemp session =
        case (sessDefaultRelationSchema session, key, ref) of
            (Just Core.SQLiteMain, RelationKey False (Name [viewSchema, _]), NameRef (Name [part]) False) ->
                [RelationKey False (Name [viewSchema, part])]
            _ -> resolvePermanentRelationKeys session catalog ref
    | inMemoryCatalog session =
        case (scope, localPart) of
            (Just (RelationKey False (Name [schema, _])), Just part)
                | let local = RelationKey False (Name [schema, part])
                , Map.member local (catalogRelations catalog)
                , not (any relationKeyTemp ordinary) ->
                    [local]
            _ -> ordinary
    | otherwise = resolveRelationKeys session catalog ref
    where
        scope = viewScope enclosing key
        -- DuckDB removes the view's own catalog. The frontend has
        -- already stripped a leading temp qualifier into nameRefTemp.
        source
            | relationKeyTemp key = ref {nameRefTemp = False}
            | NameRef (Name (Ident "memory" : parts@(_ : _))) False <- ref = NameRef (Name parts) False
            | otherwise = ref
        localPart = case source of
            NameRef (Name [part]) False -> Just part
            NameRef (Name [Ident "memory", part]) False | relationKeyTemp key -> Just part
            _ -> Nothing
        ordinary = resolveRelationKeys session catalog source

-- MariaDB DROP TABLE and RENAME TABLE see temporary tables and
-- temporary sequences first. DROP SEQUENCE is narrower: it can reach
-- a permanent sequence even behind an ordinary temporary table.
tableSequenceOwner :: SessionState -> Catalog -> NameRef -> Maybe SequenceKey
tableSequenceOwner session catalog ref
    | sessSequenceTables session
    , let temporary = relationFallbackKey session ref {nameRefTemp = True}
    , Map.notMember temporary (catalogRelations catalog)
    , [key] <- resolveSequenceKeys session catalog ref
    , key == sequenceFallbackKey session ref {nameRefTemp = sequenceKeyTemp key}
    , Just _ <- Map.lookup key (catalogSequences catalog) >>= sequenceDefinition =
        Just key
    | otherwise = Nothing

{- | A read can conservatively consider same-suffix catalog candidates when
the exact search path has no match. An ownership edge (especially CASCADE)
cannot. Use only the concrete DuckDB namespace path and a live generation.
-}
boundDuckDBSequence :: SessionState -> Catalog -> NameRef -> Maybe (SequenceKey, StatementId)
boundDuckDBSequence session catalog ref = do
    Just Core.DuckDBMain <- pure (sessDefaultRelationSchema session)
    [key] <-
        pure
            (resolveNamespacedKeys True catalogSequences (\_ _ -> []) sequenceFallbackKey session catalog ref)
    generation <- Map.lookup key (catalogSequences catalog) >>= sequenceDefinition
    pure (key, generation)

-- DuckDB table defaults prefer a temporary sequence, then the table's
-- owner namespace and main, before the active path. Temporary tables
-- use the active path. Use the same lookup when binding or evaluating.
boundDuckDBDefaultSequence ::
    SessionState -> Catalog -> RelationKey -> NameRef -> Maybe (SequenceKey, StatementId)
boundDuckDBDefaultSequence session catalog owner ref
    | relationKeyTemp owner = ordinary
    | PossibleSchemas {} <- sessDuckScope session = ordinary
    | Just (key, _) <- ordinary, sequenceKeyTemp key = ordinary
    | NameRef (Name [Ident "memory", _]) False <- ref
    , Name [schema, _] <- relationKeyName owner =
        boundDuckDBSequence
            session
                { sessNamespacePrefix = [Ident "memory", schema]
                , sessTxNamespacePrefix = Nothing
                , sessDuckScope = OtherScope
                }
            catalog
            ref
    | otherwise = local <|> ordinary
    where
        ordinary = boundDuckDBSequence session catalog ref
        local =
            listToMaybe
                (mapMaybe liveGeneration (duckViewOwnerNames (Just owner) ref))
        liveGeneration name = do
            let key = SequenceKey False name
            generation <- Map.lookup key (catalogSequences catalog) >>= sequenceDefinition
            pure (key, generation)

-- A PostgreSQL DEFAULT binds only a proven namespace candidate, not
-- the broad same-suffix fallback used to retain possible immediate reads.
boundPgSequence :: SessionState -> Catalog -> NameRef -> Maybe (SequenceKey, StatementId)
boundPgSequence session catalog ref = do
    Just Core.PostgreSQLPublic <- pure (sessDefaultRelationSchema session)
    [key] <-
        pure
            (resolveNamespacedKeys True catalogSequences (\_ _ -> []) sequenceFallbackKey session catalog ref)
    guard (Map.notMember key (catalogSequenceFallbacks catalog))
    origin <- Map.lookup key (catalogSequences catalog) >>= sequenceOrigin
    pure (key, origin)

-- | Resolve all matching temporary and permanent sequence keys in the catalog.
resolveSequenceKeys :: SessionState -> Catalog -> NameRef -> [SequenceKey]
resolveSequenceKeys session catalog ref =
    withCreationCandidates session ref candidates $
        resolveNamespacedKeys True catalogSequences fallback sequenceFallbackKey session catalog ref
    where
        candidates _ | Map.null (catalogSequenceFallbacks catalog) = const []
        candidates part =
            possibleOwners
                session
                (catalogSequences catalog)
                [ (key, owners)
                | (key, owners) <- Map.toList (catalogSequenceFallbacks catalog)
                , nameLast (sequenceKeyName key) == Just part
                ]
        -- A same-suffix sequence outside the default path cannot discharge
        -- the unresolved-owner check for an implicit SERIAL/identity sequence.
        fallback entries name
            | not (null (defaultObjectPath session))
            , not (Map.null (catalogOwnedSequenceWrites entries)) =
                []
            | otherwise = wildcardScan catalogSequences entries name

{- | CREATE and USING INDEX bind within the owner's namespace, not by
looking up an existing index of the same spelling on the search path.
-}
tableSchemaIndexKey :: SessionState -> RelationKey -> Ident -> IndexKey
tableSchemaIndexKey session (RelationKey temporary (Name parts)) part
    | temporary, Just schema <- sessTempSchema session = NamedIndexKey (Name [schema, part])
    | otherwise = NamedIndexKey (Name (maybe [] fst (unsnoc parts) ++ [part]))

{- | The ordered prefix of a named index lookup. PostgreSQL can put
pg_temp at an explicit position in the path; otherwise temporary names
come first. DuckDB's main.ix also searches its temporary catalog.
-}
indexLookupPath :: SessionState -> IndexRef -> [IndexKey]
indexLookupPath session (NamedIndex name) =
    case name of
        Name [part] -> [NamedIndexKey (Name (prefix ++ [part])) | Name prefix <- search]
        Name [Ident "main", part]
            | sessDefaultRelationSchema session == Just Core.DuckDBMain ->
                [NamedIndexKey (Name [Ident "temp", part])]
        _ -> []
    where
        path = case effectiveNamespacePrefix session of
            [] -> defaultObjectPath session
            prefix -> [Name prefix]
        search = withTemporarySchema session path
indexLookupPath _ _ = []

-- PostgreSQL indexes inherit their table's actual schema, not
-- necessarily the provisional key chosen for an unqualified CREATE.
indexOwnerFallbacks :: Catalog -> IndexState -> Set.Set Name
indexOwnerFallbacks catalog index =
    foldMap
        relCreationFallbacks
        (indexStateTable index >>= (\key -> Map.lookup key (catalogRelations catalog)))

-- Only inspect possible aliases up to the first exact match. Deleting
-- either a provisional key or one of its aliases could release the
-- wrong name for a later CREATE (including conditional DROP).
uncertainIndexDrop :: SessionState -> Catalog -> IndexRef -> Bool
uncertainIndexDrop session catalog ref@(NamedIndex name)
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , Just part <- nameLast name =
        any provisional (resolveIndexKeys session catalog ref)
            || (not (Set.null missing) && any (alias part) (Map.toList entries))
    where
        entries = catalogIndexes catalog
        candidates = case name of
            Name [_] -> indexLookupPath session ref
            _ -> [NamedIndexKey name]
        missing =
            Set.fromList
                [ Name [schema]
                | NamedIndexKey (Name [schema, _]) <- takeWhile (`Map.notMember` entries) candidates
                ]
        provisional key = maybe False (not . Set.null . indexOwnerFallbacks catalog) (Map.lookup key entries)
        alias part (NamedIndexKey other, index) =
            nameLast other == Just part && not (Set.disjoint missing (indexOwnerFallbacks catalog index))
        alias _ _ = False
uncertainIndexDrop _ _ _ = False

-- | Resolve index references (named or table-qualified) against catalog metadata.
resolveIndexKeys :: SessionState -> Catalog -> IndexRef -> [IndexKey]
resolveIndexKeys session catalog indexRef =
    case indexRef of
        NamedIndex _
            | Just key <- find (`Map.member` catalogIndexes catalog) (indexLookupPath session indexRef) ->
                [key]
        NamedIndex (Name [Ident "temp", Ident "main", part])
            | sessDefaultRelationSchema session == Just Core.DuckDBMain ->
                [NamedIndexKey (Name [Ident "temp", part])]
        -- USE memory.s changes memory's default schema; USE s changes
        -- only the search path. A catalog-qualified lookup never falls
        -- through to main or temp if the selected schema has no match.
        NamedIndex name@(Name [Ident "memory", _])
            | inMemoryCatalog session -> [NamedIndexKey (qualifyRelationDefinitionName session name False)]
        NamedIndex name ->
            [ NamedIndexKey resolved
            | resolved <- resolveSchemaObjectName session (schemaIndexNames catalog) name
            ]
        TableIndex table ident ->
            [ TableIndexKey relationKey ident
            | relationKey <- resolveRelationKeys session catalog table
            ]

-- | Resolve trigger references (named or table-qualified) against catalog metadata.
resolveTriggerKeys :: SessionState -> Catalog -> TriggerRef -> [TriggerKey]
resolveTriggerKeys session catalog triggerRef =
    case triggerRef of
        NamedTrigger name ->
            [ NamedTriggerKey resolved
            | resolved <- resolveSchemaObjectName session (schemaTriggerNames catalog) name
            ]
        TableTrigger table ident ->
            [ TableTriggerKey relationKey ident
            | relationKey <- resolveRelationKeys session catalog table
            ]

-- | Resolve a schema-level object name using namespace and search-path rules.
resolveSchemaObjectName :: SessionState -> [Name] -> Name -> [Name]
resolveSchemaObjectName session existing name@(Name parts)
    | length parts > 1 = [canonicalObjectName session name]
    | not (null prefixKeys) = prefixKeys
    | null (effectiveSearchPath session) =
        case wildcardMatches of
            [] -> [fallback]
            matches -> matches
    | otherwise =
        case firstExisting searchKeys of
            Just matched -> [matched]
            Nothing -> [fallback]
    where
        fallback = qualifyObjectName session name
        prefixKeys =
            case effectiveNamespacePrefix session of
                [] -> []
                _ -> [fallback]
        searchKeys =
            prefixKeys
                ++ [ Name (nameParts entry ++ parts)
                   | entry <- effectiveSearchPath session
                   ]
                ++ [name]
        existingSet = Set.fromList existing
        firstExisting = find (`Set.member` existingSet)
        wildcardMatches =
            [ stored
            | stored <- Set.toList existingSet
            , nameSuffix name stored
            ]

schemaIndexNames :: Catalog -> [Name]
schemaIndexNames catalog =
    [ name
    | NamedIndexKey name <- Map.keys (catalogIndexes catalog)
    ]

schemaTriggerNames :: Catalog -> [Name]
schemaTriggerNames catalog =
    [ name
    | NamedTriggerKey name <- Map.keys (catalogTriggers catalog)
    ]

resolveConstraintKeys :: SessionState -> Catalog -> ConstraintRef -> [ConstraintKey]
resolveConstraintKeys session catalog (ConstraintRef table name) =
    [ ConstraintKey relationKey (NamedConstraint name)
    | relationKey <- resolveRelationKeys session catalog table
    ]

resolveObjectKeys :: SessionState -> Catalog -> Core.ObjectRef -> [ObjectKey]
resolveObjectKeys session catalog objectRef =
    case objectRef of
        Core.ObjectRelation relation ->
            map BarrierRelationKey (resolveRelationKeys session catalog relation)
        Core.ObjectIndex index ->
            map BarrierIndexKey (resolveIndexKeys session catalog index)
        Core.ObjectTrigger trigger ->
            map BarrierTriggerKey (resolveTriggerKeys session catalog trigger)
        Core.ObjectSequence sequenceRef ->
            map BarrierSequenceKey (resolveSequenceKeys session catalog sequenceRef)
        Core.ObjectType name -> map BarrierTypeKey (resolveTypeKeys session catalog name)
        Core.ObjectDomain name -> map BarrierDomainKey (resolveDomainKeys session catalog name)
        Core.ObjectStatistics name -> map BarrierStatisticsKey (resolveStatisticsKeys session catalog name)
        Core.ObjectSchema name -> [BarrierSchemaKey (canonicalSchemaName session name)]
        Core.ObjectConstraint constraintRef ->
            map BarrierConstraintKey (resolveConstraintKeys session catalog constraintRef)

-- Type keys do not have a separate temporary bit. Restore PostgreSQL's
-- schema prefix; for DuckDB leave only temporary types bare.
qualifyTypeName :: SessionState -> Name -> Bool -> Name
qualifyTypeName session name temporary
    -- The frontend splits an explicit pg_temp prefix into a temporary
    -- flag. Restore it for the type catalog, which keys by name alone.
    | temporary
    , Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , Just schema <- sessTempSchema session
    , Name [part] <- name =
        Name [schema, part]
    | Just Core.DuckDBMain <- sessDefaultRelationSchema session =
        case nameParts name of
            [Ident "temp", part] -> Name [part]
            [Ident "temp", Ident "main", part] -> Name [part]
            _
                | temporary, Just part <- nameLast name -> Name [part]
                | otherwise -> qualifyRelationDefinitionName session name False
    | otherwise = qualifyDefinitionName session name temporary

{- | In DuckDB type catalogs, 'qualifyTypeName' stores a temp type
in its unqualified slot, and a persistent type in its schema slot.
-}
duckDBTemporaryTypeKey :: Name -> Bool
duckDBTemporaryTypeKey (Name [_]) = True
duckDBTemporaryTypeKey _ = False

-- PostgreSQL shares one search order between types and domains.
-- Do not claim a known path if a symbolic entry is unresolved.
-- DuckDB bypasses temporary types with an explicit memory catalog.
typeLookupPath :: SessionState -> Name -> [Name]
typeLookupPath session name
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , Name [_, _] <- name =
        [name]
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , Name [part] <- name
    , path@(_ : _) <- postgresPath =
        [Name (parts ++ [part]) | Name parts <- withTemporarySchema session path] ++ [name]
    | Just Core.DuckDBMain <- sessDefaultRelationSchema session =
        case nameParts name of
            [part]
                | null (effectiveNamespacePrefix session)
                , path@(_ : _) <- effectiveSearchPath session ->
                    name : [Name (parts ++ [part]) | Name parts <- path]
            [part] ->
                let mainKey = Name [Ident "main", part]
                 in name : current : [mainKey | inMemoryCatalog session, mainKey /= current]
            [Ident "main", part] -> [Name [part], current]
            _ -> [current]
    | otherwise = []
    where
        current = qualifyTypeName session name False
        postgresPath = case effectiveNamespacePrefix session of
            [] -> defaultObjectPath session
            prefix -> [Name prefix]

-- A table default can prefer the table's schema and main over
-- the session search path. Unlike a stored view it keeps explicit
-- catalog qualification: memory.q still bypasses temporary types.
tableTypePath :: SessionState -> Catalog -> RelationKey -> Name -> [Name]
tableTypePath session catalog owner name
    | inMemoryCatalog session =
        case name of
            Name [part] | Map.notMember name (catalogTypes catalog) -> local part
            Name [Ident "memory", part] -> local part ++ permanentFallback part
            _ -> []
    | otherwise = []
    where
        -- A catalog-only table type may still use the first permanent
        -- session match (and a DEFAULT can do so again at the write).
        permanentFallback part =
            let path = drop 1 (typeLookupPath session (Name [part]))
                (prior, matches) = break (`Map.member` catalogTypes catalog) path
             in prior ++ take 1 matches
        local part = tableOwnedDuckTypeKeys owner part ++ [Name [Ident "main", part]]

tableOwnedDuckTypeKeys :: RelationKey -> Ident -> [Name]
tableOwnedDuckTypeKeys (RelationKey False (Name [schema, _])) part = [Name [schema, part]]
tableOwnedDuckTypeKeys _ _ = []

{- | DuckDB ALTER COLUMN binds a written type in the target table's context.
A temporary type wins for a bare spelling, then the owner's schema,
then the usual path. The explicit memory catalog skips temporary types
and uses the ordinary catalog-only default when the owner is temporary.
-}
resolveDuckAlterTypeKeys :: SessionState -> Catalog -> RelationKey -> Name -> [Name]
resolveDuckAlterTypeKeys session catalog owner name
    | not (inMemoryCatalog session) = []
    | otherwise = case name of
        Name [part]
            | present name -> [name]
            | local@(_ : _) <- owned part -> local
        Name [Ident "memory", part]
            | relationKeyTemp owner ->
                [qualifyTypeName session name False]
            | local@(_ : _) <- owned part -> local
            | otherwise -> take 1 (filter present (drop 1 (typeLookupPath session (Name [part]))))
        _ -> resolveTypeKeys session catalog name
    where
        present key = Map.member key (catalogTypes catalog)
        owned = filter present . tableOwnedDuckTypeKeys owner

-- Like table sources, a stored DuckDB cast drops its own catalog
-- qualifier. A permanent view tries temp, its schema and main before
-- the caller's path. A temporary view inherits an enclosing permanent
-- view's schema even for catalog-only references to memory.
viewTypeLookupPath :: SessionState -> Maybe RelationKey -> RelationKey -> Name -> [Name]
viewTypeLookupPath session enclosing owner spelling
    | inMemoryCatalog session =
        case (scope, local) of
            (Just (RelationKey False (Name [schema, _])), Name [part]) ->
                local : Name [schema, part] : Name [Ident "main", part] : pathTail part
            (Just (RelationKey False (Name [schema, _])), Name [Ident "memory", part])
                | relationKeyTemp owner -> Name [schema, part] : pathTail part
            _ -> typeLookupPath session local
    | otherwise = typeLookupPath session spelling
    where
        scope = viewScope enclosing owner
        pathTail part = drop 1 (typeLookupPath session (Name [part]))
        ownCatalog = if relationKeyTemp owner then Ident "temp" else Ident "memory"
        local = case spelling of
            Name (db : parts@(_ : _)) | db == ownCatalog -> Name parts
            _ -> spelling

-- Relations carry a temporary bit; the type namespace spells the
-- temporary schema explicitly. Only a real PostgreSQL definition owns
-- an implicit row type, never a placeholder from an unresolved write.
postgresRowTypeName :: SessionState -> RelationKey -> Maybe Name
postgresRowTypeName session key
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session =
        case key of
            RelationKey False name -> Just name
            RelationKey True (Name [part]) | Just schema <- sessTempSchema session -> Just (Name [schema, part])
            _ -> Nothing
    | otherwise = Nothing

postgresRowOwner :: SessionState -> Catalog -> Name -> Maybe RelationKey
postgresRowOwner session catalog name
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , let key = qualifiedKey session False name
    , Just relation <- Map.lookup key (catalogRelations catalog)
    , Just _ <- relDefinition relation =
        Just key
    | otherwise = Nothing

-- A mutation or key reuse must not silently release a provisional type.
uncertainTypeOwner :: Catalog -> Name -> Bool
uncertainTypeOwner catalog key =
    maybe False (not . Set.null . typeStateFallbacks) (Map.lookup key (catalogTypes catalog))
        || maybe False (not . Set.null . domainStateFallbacks) (Map.lookup key (catalogDomains catalog))

-- PostgreSQL row types, explicitly named types and domains compete for
-- the same slot. Consider provisional owners before the first exact hit.
typeAlternatives :: SessionState -> Catalog -> Name -> [Name] -> [Name]
typeAlternatives session catalog name prior
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , Just part <- nameLast name
    , not (Set.null missing) =
        let possible :: Map.Map Name a -> (a -> Set.Set Name) -> [Name]
            possible states fallbacks =
                [ key
                | (key, state) <- Map.toList states
                , nameLast key == Just part
                , not (Set.disjoint missing (fallbacks state))
                ]
            rows =
                [ row
                | key <- creationCandidates session catalog part (map (qualifiedKey session False) prior)
                , Just row <- [postgresRowTypeName session key]
                ]
         in rows
                ++ possible (catalogTypes catalog) typeStateFallbacks
                ++ possible (catalogDomains catalog) domainStateFallbacks
    | otherwise = []
    where
        missing = Set.fromList [Name [schema] | Name [schema, _] <- prior]

resolveTypeKeys :: SessionState -> Catalog -> Name -> [Name]
resolveTypeKeys session catalog name
    | path@(_ : _) <- typeLookupPath session name =
        let present key =
                Map.member key (catalogTypes catalog)
                    || Map.member key (catalogDomains catalog)
                    || isJust (postgresRowOwner session catalog key)
            (prior, matches) = break present path
            alternatives = typeAlternatives session catalog name prior
         in case (matches, alternatives) of
                (key : _, _) -> key : filter (/= key) alternatives
                ([], []) -> [qualifyTypeName session name False]
                ([], _) -> alternatives
-- A symbolic path is unresolved, not empty. Include possible row
-- types as well as explicitly named types, respecting implicit pg_temp.
resolveTypeKeys session catalog name@(Name [part])
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session =
        let rows =
                [ row
                | -- The suffix index contains permanent owners only.
                key <- RelationKey True name : resolveRelationWildcard catalog name
                , Just row <- [postgresRowTypeName session key]
                , isJust (postgresRowOwner session catalog row)
                ]
            matches =
                resolveSchemaObjectName
                    session
                    (rows ++ Map.keys (catalogTypes catalog) ++ Map.keys (catalogDomains catalog))
                    name
         in case sessTempSchema session of
                Just tmp
                    | Core.SearchPathName (Name [tmp]) `notElem` configuredSearchPath session
                    , let key = Name [tmp, part]
                    , key `elem` matches ->
                        [key]
                _ -> matches
resolveTypeKeys session catalog name@(Name parts) =
    case parts of
        [_]
            | let tempKey = qualifyDefinitionName session name True
            , Map.member tempKey (catalogTypes catalog) ->
                [tempKey]
        _ -> resolveSchemaObjectName session (Map.keys (catalogTypes catalog)) name

resolveDomainKeys :: SessionState -> Catalog -> Name -> [Name]
resolveDomainKeys session catalog name
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session =
        resolveTypeKeys session catalog name
    | otherwise = resolveSchemaObjectName session (Map.keys (catalogDomains catalog)) name

-- PostgreSQL accepts generic DROP TYPE and ALTER TYPE name changes
-- on a domain, but a domain-specific command never targets an enum.
postgresDomainTarget :: SessionState -> Catalog -> Name -> Bool
postgresDomainTarget session catalog name
    | Just Core.PostgreSQLPublic <- sessDefaultRelationSchema session
    , [key] <- resolveTypeKeys session catalog name =
        Map.member key (catalogDomains catalog)
    | otherwise = False

resolveStatisticsKeys :: SessionState -> Catalog -> Name -> [Name]
resolveStatisticsKeys session catalog =
    resolveSchemaObjectName session (Map.keys (catalogStatistics catalog))

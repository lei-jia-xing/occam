-- | Catalog membership shared by schema definition and drop.
module Occam.Dependency.Schema (
    SchemaContents (..),
    schemaContents,
    schemaContentsEmpty,
    relationInSchema,
    sequenceInSchema,
    indexKeyInSchema,
    triggerKeyInSchema,
    schemaContains,
) where

import Data.Map.Strict qualified as Map
import Occam.Core.Schema (DuckMacroKind, Name (..))
import Occam.Dependency.State (
    Catalog (..),
    IndexKey (..),
    RelationKey (..),
    SequenceKey (..),
    TriggerKey (..),
 )

-- | Catalog objects selected by a schema drop, grouped by object kind.
data SchemaContents = SchemaContents
    { contentsRelations :: ![RelationKey]
    , contentsSequences :: ![SequenceKey]
    , contentsMacros :: ![(DuckMacroKind, RelationKey)]
    , contentsIndexes :: ![IndexKey]
    , contentsTriggers :: ![TriggerKey]
    , contentsTypes :: ![Name]
    , contentsDomains :: ![Name]
    , contentsStatistics :: ![Name]
    , contentsSchemas :: ![Name]
    }

-- | Collect tracked catalog objects whose names lie within the schema prefix.
schemaContents :: Catalog -> Name -> SchemaContents
schemaContents catalog schema =
    SchemaContents
        { contentsRelations =
            [ key
            | key <- Map.keys (catalogRelations catalog)
            , relationInSchema schema key
            ]
        , contentsMacros =
            [ (kind, key)
            | (kind, entries) <- Map.toList (catalogDuckMacros catalog)
            , key <- Map.keys entries
            , relationInSchema schema key
            ]
        , contentsSequences =
            [ key
            | key <- Map.keys (catalogSequences catalog)
            , sequenceInSchema schema key
            ]
        , contentsIndexes =
            [ key
            | key <- Map.keys (catalogIndexes catalog)
            , indexKeyInSchema schema key
            ]
        , contentsTriggers =
            [ key
            | key <- Map.keys (catalogTriggers catalog)
            , triggerKeyInSchema schema key
            ]
        , contentsTypes =
            [ name
            | name <- Map.keys (catalogTypes catalog)
            , schemaContains schema name
            ]
        , contentsDomains =
            [ name
            | name <- Map.keys (catalogDomains catalog)
            , schemaContains schema name
            ]
        , contentsStatistics =
            [ name
            | name <- Map.keys (catalogStatistics catalog)
            , schemaContains schema name
            ]
        , -- The target can be an engine-provided or external schema.
          -- Its name is released even without a CREATE in this script.
          contentsSchemas = schema : filter (schemaContains schema) (Map.keys (catalogSchemas catalog))
        }

-- | True when a schema-contents snapshot contains no tracked objects.
schemaContentsEmpty :: SchemaContents -> Bool
schemaContentsEmpty contents =
    null (contentsRelations contents)
        && null (contentsSequences contents)
        && null (contentsMacros contents)
        && null (contentsIndexes contents)
        && null (contentsTriggers contents)
        && null (contentsTypes contents)
        && null (contentsDomains contents)
        && null (contentsStatistics contents)
        && null (contentsSchemas contents)

-- In the MySQL family, even database-qualified temporary tables (with
-- their indexes) and temporary MariaDB sequences survive DROP DATABASE.
-- Namespace qualification is not ownership.
sequenceInSchema :: Name -> SequenceKey -> Bool
sequenceInSchema schema key =
    not (sequenceKeyTemp key) && schemaContains schema (sequenceKeyName key)

relationInSchema :: Name -> RelationKey -> Bool
relationInSchema schema key =
    not (relationKeyTemp key) && schemaContains schema (relationKeyName key)

-- | Test whether an index key's owning name or table belongs to a schema prefix.
indexKeyInSchema :: Name -> IndexKey -> Bool
indexKeyInSchema schema key =
    case key of
        NamedIndexKey name -> schemaContains schema name
        TableIndexKey relation _ -> relationInSchema schema relation

-- | Test whether a trigger key's owning name or table belongs to a schema prefix.
triggerKeyInSchema :: Name -> TriggerKey -> Bool
triggerKeyInSchema schema key =
    case key of
        NamedTriggerKey name -> schemaContains schema name
        TableTriggerKey relation _ -> relationInSchema schema relation

{- | A member must extend the schema prefix. A bare temporary object
with the same name is not a member of the schema.
-}
schemaContains :: Name -> Name -> Bool
schemaContains (Name schemaParts) (Name objectParts) =
    length objectParts > length schemaParts && take (length schemaParts) objectParts == schemaParts

-- | Dialect-aware semantic classification for built-in function calls and niladic built-ins.
module Occam.Frontend.Semantics.Builtin (
    catalogSource,
    isUnmodifiedCall,
    isQuerySafeCallInCtx,
    readsStorageInCtx,
    isQuerySafeBuiltinName,
    isSpecialFuncQuerySafe,
    isPureDeterministicCallInCtx,
    isSpecialFuncPureDeterministic,
    isNiladicBuiltinName,
    isUnshadowableNiladic,
    isTableGeneratorNameInCtx,
    isExternalIOTableFuncInCtx,
) where

import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text qualified as T
import Occam.Core.Schema qualified as Core
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.Context (AnalysisContext (..), unquoteNamePart)
import Occam.Frontend.Span (Located (..))
import Occam.Parser.Builtins (
    BuiltinSemanticClass (..),
    isAggregateBuiltin,
    isDialectNiladicBuiltin,
    isDialectSystemSchema,
    isExternalIOTableFunctionIn,
    isPureTableGeneratorNameIn,
    isWindowBuiltin,
    lookupBuiltinClass,
 )
import Occam.Parser.Dialect (DialectProfile (..))
import Occam.Parser.Types (SQLDialect (..))

-- | Classify a parsed AST function name under the current analysis context and @pureTableEnabled@ gate.
classifyBuiltinName :: AnalysisContext -> AST.Name -> Maybe BuiltinSemanticClass
classifyBuiltinName ctx (AST.Name parts) = case parts of
    [L _ part]
        | ctxPureTableEnabled ctx ->
            lookupBuiltinClass (ctxDialect ctx) Nothing (AST.namePartQuoted part, unquoteNamePart part)
        | otherwise -> Nothing
    [L _ schema, L _ part] ->
        let dialect = ctxDialect ctx
            sQuoted = AST.namePartQuoted schema
            sText = unquoteNamePart schema
            fQuoted = AST.namePartQuoted part
            fText = unquoteNamePart part
            res = lookupBuiltinClass dialect (Just (sQuoted, sText)) (fQuoted, fText)
         in case res of
                Just FnSequence | dialect == PostgreSQL -> res
                _ | ctxPureTableEnabled ctx -> res
                _ -> Nothing
    _ -> Nothing

-- | True when a function call is a non-sequence, non-external-IO, non-session-mutating built-in.
isQuerySafeBuiltinName :: AnalysisContext -> AST.Name -> Bool
isQuerySafeBuiltinName ctx name = case classifyBuiltinName ctx name of
    Just FnPureDeterministic -> True
    Just FnVolatileReadOnly -> True
    Just FnTableGenerator -> True
    Just FnReadsStorage -> True
    _ -> False

-- | True when a special keyword-syntax built-in call introduces no unknown barrier on its own.
isSpecialFuncQuerySafe :: AnalysisContext -> AST.SpecialFuncCall -> Bool
isSpecialFuncQuerySafe ctx sc = isQuerySafeBuiltinName ctx (locValue (AST.specialFuncName sc))

-- | Modifiers that require an aggregate, independently of any OVER clause.
hasAggregateModifiers :: AST.FunctionCall -> Bool
hasAggregateModifiers fn =
    AST.functionDistinct fn
        || not (null (AST.functionParamArgs fn))
        || not (null (AST.functionOrderBy fn))
        || isJust (AST.functionSeparator fn)
        || isJust (AST.functionLimit fn)
        || not (null (AST.functionWithinGroup fn))
        || isJust (AST.functionFilter fn)

{- | Sequence effects and special markers require a plain call, not merely a
valid aggregate or window. Their name and arity checks stay dialect-specific.
-}
isUnmodifiedCall :: AST.FunctionCall -> Bool
isUnmodifiedCall fn =
    not (hasAggregateModifiers fn)
        && isNothing (AST.functionNullTreatment fn)
        && isNothing (AST.functionOver fn)

validBuiltinModifiers :: AnalysisContext -> AST.FunctionCall -> Bool
validBuiltinModifiers ctx fn
    | not needsAggregate && not needsWindow = True
    | not (ctxPureTableEnabled ctx) = False
    | otherwise = case AST.nameParts (locValue (AST.functionName fn)) of
        [L _ name] -> supports Nothing (part name)
        [L _ schema, L _ name] -> supports (Just (part schema)) (part name)
        _ -> False
    where
        needsAggregate = hasAggregateModifiers fn
        needsWindow = isJust (AST.functionOver fn)
        part p = (AST.namePartQuoted p, unquoteNamePart p)
        supports schema name =
            (not needsAggregate || isAggregateBuiltin (ctxDialect ctx) schema name)
                && (not needsWindow || isWindowBuiltin (ctxDialect ctx) schema name)

-- | Query-safe calls may include volatile reads, unlike deterministic DDL expressions.
isQuerySafeCallInCtx :: AnalysisContext -> AST.FunctionCall -> Bool
isQuerySafeCallInCtx ctx fn =
    validBuiltinModifiers ctx fn && isQuerySafeBuiltinName ctx (locValue (AST.functionName fn))

readsStorageInCtx :: AnalysisContext -> AST.FunctionCall -> Bool
readsStorageInCtx ctx fn = classifyBuiltinName ctx (locValue (AST.functionName fn)) == Just FnReadsStorage

-- | True for a deterministic built-in with compatible aggregate and window modifiers.
isPureDeterministicCallInCtx :: AnalysisContext -> AST.FunctionCall -> Bool
isPureDeterministicCallInCtx ctx fn =
    validBuiltinModifiers ctx fn
        && classifyBuiltinName ctx (locValue (AST.functionName fn)) == Just FnPureDeterministic

-- | True when a special keyword-syntax built-in is strictly pure-deterministic.
isSpecialFuncPureDeterministic :: AnalysisContext -> AST.SpecialFuncCall -> Bool
isSpecialFuncPureDeterministic ctx sc =
    classifyBuiltinName ctx (locValue (AST.specialFuncName sc)) == Just FnPureDeterministic

-- | True when an unquoted single-part identifier is a dialect-scoped niladic SQL built-in keyword.
isNiladicBuiltinName :: AnalysisContext -> AST.NamePart -> Bool
isNiladicBuiltinName ctx part =
    not (AST.namePartQuoted part)
        && isDialectNiladicBuiltin (dialectGrammar (ctxProfile ctx)) (AST.namePartRaw part)

-- DuckDB resolves bare CURRENT_DATE and the other niladic spellings
-- as columns first. Keep their possible function effects independently:
-- an unbound spelling still falls back to the built-in.
isUnshadowableNiladic :: AnalysisContext -> AST.NamePart -> Bool
isUnshadowableNiladic ctx part = ctxDialect ctx /= DuckDB && isNiladicBuiltinName ctx part

-- | Check whether @name@ designates a pure table-generating built-in function in context.
isTableGeneratorNameInCtx :: AnalysisContext -> AST.Name -> Bool
isTableGeneratorNameInCtx ctx (AST.Name parts) = case parts of
    [L _ part]
        | ctxPureTableEnabled ctx ->
            isPureTableGeneratorNameIn (ctxDialect ctx) (unquoteNamePart part)
    [L _ schema, L _ part]
        | ctxPureTableEnabled ctx
        , isDialectSystemSchema (ctxDialect ctx) (AST.namePartQuoted schema) (unquoteNamePart schema) ->
            isPureTableGeneratorNameIn (ctxDialect ctx) (unquoteNamePart part)
    _ -> False

-- | Check whether @name@ designates an external file/IO table function in context.
isExternalIOTableFuncInCtx :: AnalysisContext -> AST.Name -> Bool
isExternalIOTableFuncInCtx ctx (AST.Name parts) = case parts of
    [L _ part] ->
        isExternalIOTableFunctionIn (ctxDialect ctx) (unquoteNamePart part)
    [L _ schema, L _ part]
        | isDialectSystemSchema (ctxDialect ctx) (AST.namePartQuoted schema) (unquoteNamePart schema) ->
            isExternalIOTableFunctionIn (ctxDialect ctx) (unquoteNamePart part)
    _ -> False

-- A catalog row can represent an unrelated definition or mutation. A
-- normal read of the spelling "sqlite_schema" has no edge to that DDL.
-- Check the source, not an alias, and only after lexical CTE resolution.
catalogSource :: SQLDialect -> Core.NameRef -> Bool
catalogSource dialect ref =
    case reverse (Core.namePartsText (Core.nameRefName ref)) of
        table : schema : _ -> case dialect of
            SQLite -> sqliteCatalog table
            PostgreSQL -> schema `elem` ["pg_catalog", "information_schema"]
            DuckDB -> schema `elem` ["pg_catalog", "information_schema"] || (schema == "main" && duckCatalog table)
            MySQL -> T.toLower schema == "information_schema"
            MariaDB -> T.toLower schema == "information_schema"
            ClickHouse -> schema `elem` ["system", "information_schema", "INFORMATION_SCHEMA"]
        [table] -> case dialect of
            SQLite -> sqliteCatalog table
            PostgreSQL -> not (Core.nameRefTemp ref) && pgCatalog table
            DuckDB -> pgCatalog table || duckCatalog table
            _ -> False
        [] -> False
    where
        sqliteNames t = t `elem` ["sqlite_master", "sqlite_schema", "sqlite_temp_master", "sqlite_temp_schema"]
        sqliteCatalog t =
            sqliteNames t
                || t
                    `elem` ["pragma_table_list", "pragma_database_list", "sqlite_stat1", "sqlite_stat4"]
        duckCatalog t = sqliteNames t || Set.member t duckViews
        pgCatalog t = Set.member t pgRelations

duckViews :: Set.Set T.Text
duckViews =
    Set.fromList $
        T.words
            "duckdb_columns duckdb_constraints duckdb_databases duckdb_indexes \
            \duckdb_logs duckdb_schemas duckdb_tables duckdb_types duckdb_views"

pgRelations :: Set.Set T.Text
pgRelations =
    Set.fromList $
        T.words
            "pg_class pg_attribute pg_attrdef pg_constraint pg_index pg_indexes \
            \pg_namespace pg_type pg_views pg_tables pg_matviews pg_sequence \
            \pg_sequences pg_proc pg_trigger pg_inherits pg_enum pg_depend pg_rewrite pg_description"

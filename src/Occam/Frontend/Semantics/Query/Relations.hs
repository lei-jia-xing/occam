-- | Relation resolution and visitor-state accessors for query analysis.
module Occam.Frontend.Semantics.Query.Relations (
    addUnmodeledBarriers,
    compositeValueRows,
    hasColumnAliases,
    hasUnmodeledRelation,
    inputReadMode,
    ordinaryJoinDialect,
    ordinaryScopedJoinKeys,
    readsWholeHistory,
    relationColumns,
    relationInGroup,
    relationQualifierMatches,
    relationVisible,
    relationWholeRow,
    resolveAlias,
    visitorColumnReads,
    visitorReads,
    visitorRelations,
    visitorTypeNames,
    visitorViewSources,
    visitorWholeRows,
    withinHistoryInputs,
) where

import Data.Foldable as Foldable (
    find,
    foldl',
 )

import Data.List (inits, isSuffixOf)

import Data.Maybe (
    isNothing,
    listToMaybe,
    maybeToList,
 )
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)

import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core

import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST

import Occam.Frontend.Context (
    AnalysisContext (..),
 )

import Occam.Frontend.Semantics.Pure (
    dedupPreserve,
 )

import Occam.Frontend.Span (ByteSpan (..), Located (..))

import Occam.Parser.Types (SQLDialect (..))

import Occam.Frontend.Semantics.Query.State (relIsCte)
import Occam.Frontend.Semantics.Query.Types

ordinaryJoinDialect :: SQLDialect -> Bool
ordinaryJoinDialect dialect = dialect `elem` [PostgreSQL, SQLite, MySQL, MariaDB]

ordinaryScopedJoinKeys :: SQLDialect -> AST.JoinClause -> Bool
ordinaryScopedJoinKeys dialect j = ordinaryJoinDialect dialect && AST.joinKind j /= AST.JoinStraight

hasColumnAliases :: AST.TableRef -> Bool
hasColumnAliases = maybe False (not . null . AST.aliasColumns . locValue) . AST.tableRefAlias

-- | True when a relation declared in @relationScope@ at @relationFactor@ is visible from @columnScope@.
relationVisible :: Int -> Int -> Int -> Seq AliasScope -> Bool
relationVisible relScopeIdx relFactorIdx colScopeIdx aliases = go (Just colScopeIdx) Nothing
    where
        go Nothing _ = False
        go (Just scope) incomingLimit
            | scope == relScopeIdx = case incomingLimit of
                Just limit -> relFactorIdx < limit
                Nothing -> True
            | otherwise = case Seq.lookup scope aliases of
                Nothing -> False
                Just entry -> go (asParent entry) (asParentFactorLimit entry)

-- | Resolve a single-part qualifier through lexical alias scopes.
resolveAlias :: Text -> Int -> Seq AliasScope -> Maybe (Int, AliasTarget)
resolveAlias qualifier fromScope aliases = go (Just fromScope) Nothing
    where
        go Nothing _ = Nothing
        go (Just scope) incomingLimit = case Seq.lookup scope aliases of
            Nothing -> Nothing
            Just entry ->
                let visibleCount = maybe (length (asAliases entry)) (min (length (asAliases entry))) incomingLimit
                    visible = take visibleCount (asAliases entry)
                 in case find (\(name, _) -> name == qualifier) (reverse visible) of
                        Just (_, target) -> Just (scope, target)
                        Nothing -> go (asParent entry) (asParentAliasLimit entry)

-- | True when a column qualifier matches @relation@ / @usage@ from @columnScope@.
relationQualifierMatches :: Core.NameRef -> RelationUse -> [Text] -> Int -> Seq AliasScope -> Bool
relationQualifierMatches relation usage qualifier colScope aliases = case qualifier of
    [] -> relationVisible (relScope usage) (relFactor usage) colScope aliases
    [single] -> case resolveAlias single colScope aliases of
        Just (aliasScope, AliasRelation target) ->
            aliasScope == relScope usage
                && target == map Core.identText (Core.nameParts (Core.nameRefName relation))
        -- A nested subquery may also introduce a physical table named
        -- old or new without an explicit alias. Keep that read too.
        Just (_, AliasReturning target) -> relSpan usage == target || unaliased single
        Just (aliasScope, AliasGroup groupSpan) -> relationInGroup aliasScope groupSpan usage
        Just (_, AliasOpaque) -> False
        Nothing -> unaliased single
    _ ->
        isNothing (relAlias usage)
            && relationVisible (relScope usage) (relFactor usage) colScope aliases
            && (qualifier == parts || writeTargetMayMatch)
    where
        parts = map Core.identText (Core.nameParts (Core.nameRefName relation))
        unaliased single =
            isNothing (relAlias usage)
                && relationVisible (relScope usage) (relFactor usage) colScope aliases
                && listToMaybe (reverse parts) == Just single
        -- A qualified column can name the physical target reached through
        -- search_path. Keep that possible read without retargeting the write.
        writeTargetMayMatch = relBinding usage == PostgreSQLWriteTarget && parts `isSuffixOf` qualifier

relationInGroup :: Int -> ByteSpan -> RelationUse -> Bool
relationInGroup scope (ByteSpan start end) usage =
    relScope usage == scope && start <= spanStart (relSpan usage) && spanEnd (relSpan usage) <= end

-- | True when @usage@ has a whole-row (@*@ or @TABLE@) read.
relationWholeRow :: Core.NameRef -> RelationUse -> [WholeRowUse] -> Seq AliasScope -> Bool
relationWholeRow relation usage wholeRows aliases = any matches wholeRows
    where
        matches = \case
            WholeRowSource sp -> sp == relSpan usage
            WholeRowProjection qualifier scope ->
                if null qualifier
                    then relScope usage == scope
                    else relationQualifierMatches relation usage qualifier scope aliases
            WholeRowComposite qualifier scope ->
                relationQualifierMatches relation usage qualifier scope aliases
                    || case qualifier of
                        [q] -> case resolveAlias q scope aliases of
                            -- Without a bound source, keep the existing
                            -- conservative composite read of this scope.
                            Just (aliasScope, AliasOpaque) -> relScope usage == aliasScope
                            _ -> False
                        _ ->
                            -- Search-path binding can resolve FROM t to
                            -- public.t, also when the reference spells public.t.*.
                            let parts = map Core.identText (Core.nameParts (Core.nameRefName relation))
                             in isNothing (relAlias usage)
                                    && relationVisible (relScope usage) (relFactor usage) scope aliases
                                    && (qualifier `isSuffixOf` parts || parts `isSuffixOf` qualifier)

{- | DuckDB can dereference a STRUCT where no input binds the entire
qualifier. In @t.s.x@, for example, @s@ can be the column of @t@.
Expand only the read candidates: adding @t@ to the visited expressions
would incorrectly make it a whole-row projection in 'compositeValueRows'.
-}
visitorColumnReads :: VisitorState -> [([Text], Int)]
visitorColumnReads st
    | ctxDialect (vsContext st) == DuckDB = concatMap expand (vsColumns st)
    | otherwise = vsColumns st
    where
        relations = visitorRelations st []
        aliases = vsAliases st
        expand entry@(parts, scope) = case reverse parts of
            _ : revQual@(_ : _)
                | let qual = reverse revQual
                , not (any (binds scope qual) relations) ->
                    [ (qualifier ++ [column], scope)
                    | (prefix, column) <- zip (inits parts) parts
                    , qualifier <- maybeToList (candidate scope prefix)
                    ]
            _ -> [entry]
        candidate scope prefix
            | null prefix || any (binds scope prefix) relations = Just prefix
            -- A catalog or schema may be omitted from FROM. Keep the
            -- possible column in scope rather than dropping that read.
            | any (composite scope prefix) relations = Just []
            | otherwise = Nothing
        binds scope qual (ref, usage) = relationQualifierMatches ref usage qual scope aliases
        composite scope qual (ref, usage) = relationWholeRow ref usage [WholeRowComposite qual scope] aliases

-- | Unshadowed column references attributed to @relation@ at @usage@.
relationColumns ::
    Core.NameRef -> RelationUse -> [([Text], Int)] -> [WholeRowUse] -> Seq AliasScope -> [Core.Ident]
relationColumns relation usage columns wholeRows aliases
    | relationWholeRow relation usage wholeRows aliases = []
    | otherwise = reverse (fst (Foldable.foldl' step initial columns))
    where
        keys = dedupPreserve (relJoinKeys usage)
        initial = (reverse keys, Set.fromList keys)
        step (acc, seen) (parts, colScope) = case reverse parts of
            col : revQual
                | relationQualifierMatches relation usage (reverse revQual) colScope aliases ->
                    let ident = Core.Ident col
                     in if Set.member ident seen then (acc, seen) else (ident : acc, Set.insert ident seen)
            _ -> (acc, seen)

-- | Deduplicated non-CTE physical relation uses from @visitor@, excluding @excluded@ spans.
visitorRelations :: VisitorState -> [ByteSpan] -> [(Core.NameRef, RelationUse)]
visitorRelations st excluded = reverse (fst (Foldable.foldl' step ([], Set.empty) (vsRelations st)))
    where
        step (acc, seen) rel
            | relIsCte rel
                || relSpan rel `elem` excluded
                || relSpan rel `elem` vsUnmodeledRelationSpans st =
                (acc, seen)
            | Just ref <- relName rel =
                let key = (ref, relScope rel, relAlias rel, relFactor rel)
                 in if Set.member key seen then (acc, seen) else ((ref, rel) : acc, Set.insert key seen)
            | otherwise = (acc, seen)

-- | True when any unmodeled table source or unmodeled relation span remains unexcluded.
hasUnmodeledRelation :: VisitorState -> [ByteSpan] -> Bool
hasUnmodeledRelation st excluded =
    vsUnmodeledTableSource st
        || any (`notElem` excluded) (vsUnmodeledRelationSpans st)
        || any
            (\rel -> not (relIsCte rel) && relSpan rel `notElem` excluded && isNothing (relName rel))
            (vsRelations st)

-- | Append 'Core.UnmodeledRelationSourceBarrier' when 'hasUnmodeledRelation' holds.
addUnmodeledBarriers :: VisitorState -> [ByteSpan] -> [Core.ScopedBarrier] -> [Core.ScopedBarrier]
addUnmodeledBarriers st excluded barriers =
    barriers
        ++ [ Core.ScopedBarrier Core.GlobalScope Core.UnmodeledRelationSourceBarrier Nothing
           | hasUnmodeledRelation st excluded
           ]
        ++ [Core.ScopedBarrier Core.GlobalScope Core.DuckDBSampleOrderBarrier Nothing | vsDuckDBTableSample st]

{- | DuckDB structs and PostgreSQL composite rows can be referenced by
relation name or alias. Keep a possible same-named column read too.
-}
compositeValueRows :: VisitorState -> [WholeRowUse]
compositeValueRows st
    | dialect `notElem` [DuckDB, PostgreSQL] = []
    | otherwise = aliasRows ++ relationRows
    where
        dialect = ctxDialect (vsContext st)
        aliasRows =
            [ WholeRowProjection [name] scope
            | ([name], scope) <- vsColumns st
            , Just (_, target) <- [resolveAlias name scope (vsAliases st)]
            , case target of
                AliasRelation _ -> True
                AliasReturning _ -> True
                _ -> False
            ]
        relationRows =
            [ WholeRowSource (relSpan usage)
            | (ref, usage) <- visitorRelations st []
            , isNothing (relAlias usage)
            , let tableName = map Core.identText (Core.nameParts (Core.nameRefName ref))
            , (parts, scope) <- vsColumns st
            , dialect == DuckDB || length parts == 1
            , lastPart parts == lastPart tableName
            , relationVisible (relScope usage) (relFactor usage) scope (vsAliases st)
            ]
        lastPart = listToMaybe . reverse

visitorWholeRows :: VisitorState -> [WholeRowUse]
visitorWholeRows st = recorded ++ compositeValueRows st ++ grouped ++ unresolved
    where
        recorded = vsWholeRows st
        relations = visitorRelations st []
        aliases = vsAliases st
        -- No output-to-input column mapping is known for a grouped join,
        -- including USING's coalesced columns or positional alias lists.
        -- Preserve that row only when its alias is read. PostgreSQL also
        -- permits a bare alias as a composite value; keep the normal column
        -- read too, since a same-named visible column can shadow the alias.
        grouped =
            [ WholeRowSource (relSpan usage)
            | (parts, scope) <- vsColumns st
            , alias <- maybeToList (groupAlias parts)
            , Just (aliasScope, AliasGroup groupSpan) <- [resolveAlias alias scope aliases]
            , (_, usage) <- relations
            , relationInGroup aliasScope groupSpan usage
            ]
        groupAlias [alias, _] = Just alias
        groupAlias [alias] | ctxDialect (vsContext st) == PostgreSQL = Just alias
        groupAlias _ = Nothing
        unresolved =
            [ WholeRowSource (relSpan usage)
            | whole@(WholeRowComposite _ scope) <- recorded
            , not (any (\(ref, u) -> relationWholeRow ref u [whole] aliases) relations)
            , -- An unresolved composite could still read any visible source;
            -- its input must not be narrowed to other projected columns.
            (_, usage) <- relations
            , relationVisible (relScope usage) (relFactor usage) scope aliases
            ]

-- | Convert visited physical relations into 'Core.ReadFact's.
visitorReads :: VisitorState -> [ByteSpan] -> Core.ReadMode -> [Core.ReadFact]
visitorReads st excluded mode =
    [ let cols =
            if mode `elem` [Core.ReadRowCount, Core.ReadRowExistence] || readsWholeHistory readMode
                then []
                else relationColumns ref usage columns wholeRows (vsAliases st)
          readMode = readModeFor usage
       in Core.ReadFact ref readMode cols (relOnly usage)
    | (ref, usage) <- visitorRelations st excluded
    ]
    where
        wholeRows = visitorWholeRows st
        columns = visitorColumnReads st
        readModeFor = inputReadMode st mode

{- | Keep history-sensitive source reads for evaluation of ordinary views.
MySQL table modifiers can also bind a partition or index during definition.
-}
visitorViewSources :: VisitorState -> [ByteSpan] -> [Core.ReadFact]
visitorViewSources st excluded =
    [ if Core.readMode r
        `elem` [Core.ReadPositionalInput, Core.ReadMySQLTableAccess, Core.ReadMariaDBSystemTime]
        then r
        else r {Core.readMode = Core.ReadSchema}
    | r <- visitorReads st excluded Core.ReadData
    ]

{- | A marked input includes reads inside its derived query. A participating
CTE can depend on other CTEs outside those spans; preserve the statement's
physical reads without guessing transitive CTE binding.
-}
withinHistoryInputs :: [ByteSpan] -> VisitorState -> RelationUse -> Bool
withinHistoryInputs spans st
    | null spans = const False
    | any (\u -> relIsCte u && inside u) (vsRelations st) = const True
    | otherwise = inside
    where
        inside usage =
            let ByteSpan start end = relSpan usage
             in relSpan usage == ByteSpan 0 0
                    || any (\(ByteSpan a b) -> a <= start && end <= b) spans

inputReadMode :: VisitorState -> Core.ReadMode -> RelationUse -> Core.ReadMode
inputReadMode st mode = pick
    where
        temporal = withinHistoryInputs (vsMariaDBSystemTime st) st
        positional = withinHistoryInputs (vsPositionalInputs st) st
        pick usage
            | mode == Core.ReadSchema = mode
            | temporal usage = Core.ReadMariaDBSystemTime
            | relSpan usage `elem` vsMySQLTableAccess st = Core.ReadMySQLTableAccess
            | positional usage = Core.ReadPositionalInput
            | otherwise = mode

readsWholeHistory :: Core.ReadMode -> Bool
readsWholeHistory mode = mode `elem` [Core.ReadMySQLTableAccess, Core.ReadMariaDBSystemTime]

-- | Deduplicated user type\/domain names collected from casts and special built-in types.
visitorTypeNames :: VisitorState -> [Core.Name]
visitorTypeNames = dedupPreserve . vsTypeNames

-- | Relation resolution and visitor-state accessors for query analysis.
module Occam.Frontend.Semantics.Query.Relations (
    addUnmodeledBarriers,
    compositeValueRows,
    duckFieldCandidates,
    findSource,
    findUniqueSource,
    fromSources,
    fromSourcesMatching,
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
    sourceColumnIdentifier,
    sourceFromName,
    tableFactorSource,
    tableWithJoinsSources,
    updateTargetItems,
    visitorColumnReads,
    visitorExactColumnRefs,
    visitorFieldCandidates,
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
    isJust,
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
    IdentifierClass (..),
    canonicalIdent,
    canonicalIdentText,
    nameParts,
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
        Just (_, AliasLocal _) -> False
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
                            Just (aliasScope, AliasLocal _) -> relScope usage == aliasScope
                            _ -> False
                        _ ->
                            -- Search-path binding can resolve FROM t to
                            -- public.t, also when the reference spells public.t.*.
                            let parts = map Core.identText (Core.nameParts (Core.nameRefName relation))
                             in isNothing (relAlias usage)
                                    && relationVisible (relScope usage) (relFactor usage) scope aliases
                                    && (qualifier `isSuffixOf` parts || parts `isSuffixOf` qualifier)

{- | A DuckDB qualifier can be a relation /or/ a STRUCT column. Even
when @s@ is a visible alias, @s.x@ may read a column named @s@ in
another input if the alias has no column @x@. Keep both possible
bindings without adding a bare @s@ to 'compositeValueRows'.
-}
duckFieldCandidates ::
    VisitorState -> [(Core.NameRef, RelationUse)] -> Int -> [Text] -> [Core.SourceColumn]
duckFieldCandidates st relations scope qualifier =
    [ Core.FieldCandidate ref column
    | (prefix, column) <- duckColumnPaths st relations scope qualifier
    , (ref, usage) <- relations
    , relationQualifierMatches ref usage prefix scope (vsAliases st)
    ]

visitorFieldCandidates :: VisitorState -> [ByteSpan] -> [Core.SourceColumn]
visitorFieldCandidates st excluded
    | ctxDialect (vsContext st) /= DuckDB = []
    | otherwise =
        dedupPreserve $
            [ candidate
            | (parts, scope) <- vsColumns st
            , Just qualifier <- [boundQualifier st relations scope parts]
            , candidate <- duckFieldCandidates st relations scope qualifier
            ]
                -- An absent niladic name falls back to a built-in, not a
                -- missing view output that would require all source columns.
                ++ [ candidate
                   | (column, scope) <- vsNiladicColumns st
                   , candidate <- duckFieldCandidates st relations scope [column]
                   ]
    where
        relations = visitorRelations st excluded

boundQualifier :: VisitorState -> [(Core.NameRef, RelationUse)] -> Int -> [Text] -> Maybe [Text]
boundQualifier st relations scope parts = case reverse parts of
    _ : rev@(_ : _)
        | let qualifier = reverse rev
        , any (\(ref, usage) -> relationQualifierMatches ref usage qualifier scope (vsAliases st)) relations ->
            Just qualifier
    _ -> Nothing

duckColumnPaths ::
    VisitorState -> [(Core.NameRef, RelationUse)] -> Int -> [Text] -> [([Text], Core.Ident)]
duckColumnPaths st relations scope parts =
    [ (qualifier, Core.Ident column)
    | (prefix, column) <- zip (inits parts) parts
    , qualifier <- maybeToList (candidate prefix)
    ]
    where
        aliases = vsAliases st
        candidate prefix
            | null prefix || any (binds prefix) relations = Just prefix
            -- A catalog or schema may be omitted from FROM. Keep the
            -- possible column in scope rather than dropping that read.
            | any (composite prefix) relations = Just []
            | otherwise = Nothing
        binds qual (ref, usage) = relationQualifierMatches ref usage qual scope aliases
        composite qual (ref, usage) = relationWholeRow ref usage [WholeRowComposite qual scope] aliases

visitorColumnReads :: VisitorState -> [([Text], Int)]
visitorColumnReads st
    | ctxDialect (vsContext st) == DuckDB = concatMap expand (vsColumns st)
    | otherwise = vsColumns st
    where
        relations = visitorRelations st []
        expand (parts@(_ : _ : _), scope)
            | isNothing (boundQualifier st relations scope parts) =
                [ (prefix ++ [column], scope)
                | (prefix, Core.Ident column) <- duckColumnPaths st relations scope parts
                ]
        expand entry = [entry]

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
        columns = vsColumns st ++ [([name], scope) | (name, scope) <- vsNiladicColumns st]
        aliasRows =
            [ WholeRowProjection [name] scope
            | ([name], scope) <- columns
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
            , (parts, scope) <- columns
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

{- | Unambiguous column references on physical relations extracted from the
query visitor. Qualified references (@t.c@ or @alias.c@) match a unique
physical source; unqualified references are emitted only when a single
physical source is visible in scope with no CTE, opaque subquery/group, or
matching @SELECT@ output alias. Explicit @JOIN ... USING (c)@ keys are also
included for each participating physical source. A DuckDB qualifier can also
be a field root in another visible input; retain those candidates and omit
exact assertions when visible opaque inputs can supply such a root.
-}
visitorExactColumnRefs ::
    VisitorState ->
    [ByteSpan] ->
    Set.Set (Int, Core.Ident) ->
    [(Core.NameRef, Core.Ident, [Core.SourceColumn])]
visitorExactColumnRefs st excluded selectAliases
    | null (vsExactColumns st) && null (vsExactUsingCols st) = []
    | otherwise =
        dedupPreserve
            ( [ (ref, Core.Ident col, fieldCandidates)
              | (parts, colScope, allowSelectAliases) <- vsExactColumns st
              , col : revQual <- [reverse parts]
              , let qualifier = reverse revQual
                    canBindField = ctxDialect (vsContext st) == DuckDB && not (null qualifier)
                    fieldCandidates =
                        [ candidate
                        | canBindField
                        , candidate <- duckFieldCandidates st allPhysRelations colScope qualifier
                        ]
              , not (canBindField && (hasOpaqueInScope colScope || hasOpaqueSourceInScope colScope))
              , ref <- matchExact colScope allowSelectAliases qualifier (Core.Ident col)
              ]
                ++ [ (ref, col, [])
                   | (sp, ref, col) <- reverse (vsExactUsingCols st)
                   , sp `notElem` excluded
                   ]
            )
    where
        aliases = vsAliases st
        opaqueScopes = vsOpaqueScopes st
        colAliasedSpans = vsColumnAliasedSpans st
        colAliasedNames = vsColumnAliasedNames st
        unmodeledSpans = Set.fromList (vsUnmodeledRelationSpans st)
        allPhysRelations = visitorRelations st excluded
        exactPhysRelations =
            filter (\(_, u) -> Set.notMember (relSpan u) colAliasedSpans) allPhysRelations
        cteUses = filter relIsCte (vsRelations st)
        opaqueUses =
            filter
                ( \u ->
                    relIsCte u
                        || isNothing (relName u)
                        || Set.member (relSpan u) unmodeledSpans
                        || Set.member (relSpan u) colAliasedSpans
                )
                (vsRelations st)

        hasOpaqueInScope scopeIdx = go (Just scopeIdx) Nothing
            where
                go Nothing _ = False
                go (Just sc) aliasLim
                    | Set.member sc opaqueScopes = True
                    | otherwise = case Seq.lookup sc aliases of
                        Nothing -> False
                        Just entry ->
                            let visibleAliases = maybe (asAliases entry) (`take` asAliases entry) aliasLim
                             in any (isOpaqueTarget . snd) visibleAliases
                                    || go (asParent entry) (asParentAliasLimit entry)

        isOpaqueTarget (AliasLocal _) = True
        isOpaqueTarget (AliasGroup _) = True
        isOpaqueTarget _ = False

        hasOpaqueSourceInScope scopeIdx =
            any (\u -> relationVisible (relScope u) (relFactor u) scopeIdx aliases) opaqueUses

        hasCteOrUnmodeledInScope scopeIdx =
            vsUnmodeledTableSource st || hasOpaqueSourceInScope scopeIdx

        cteShadowsName single colScope mAliasScope =
            any
                ( \u ->
                    isNothing (relAlias u)
                        && relationVisible (relScope u) (relFactor u) colScope aliases
                        && maybe True (scopeIsCloser colScope (relScope u)) mAliasScope
                        && maybe
                            False
                            ((== Just single) . fmap Core.identText . listToMaybe . reverse . Core.nameParts . Core.nameRefName)
                            (relName u)
                )
                cteUses

        scopeIsCloser colScope cteScope aliasScope =
            cteScope == colScope || (cteScope /= aliasScope && go (Just colScope))
            where
                go Nothing = False
                go (Just sc)
                    | sc == aliasScope = False
                    | sc == cteScope = True
                    | otherwise = case Seq.lookup sc aliases of
                        Nothing -> False
                        Just entry -> go (asParent entry)

        isWholeRowRef ref usage colScope colIdent =
            ctxDialect (vsContext st) `elem` [PostgreSQL, DuckDB]
                && ( isJust (resolveAlias (Core.identText colIdent) colScope aliases)
                        || ( isNothing (relAlias usage)
                                && (Core.identText <$> listToMaybe (reverse (Core.nameParts (Core.nameRefName ref))))
                                    == Just (Core.identText colIdent)
                           )
                   )

        matchExact colScope allowSelectAliases qualifier colIdent = case qualifier of
            []
                | Set.member (colScope, colIdent) (vsArrayJoinAliases st)
                    || (allowSelectAliases && Set.member (colScope, colIdent) selectAliases) ->
                    []
                | otherwise ->
                    case [ (ref, usage)
                         | (ref, usage) <- exactPhysRelations
                         , relationVisible (relScope usage) (relFactor usage) colScope aliases
                         ] of
                        [(ref, usage)]
                            | not (hasOpaqueInScope colScope)
                            , not (hasCteOrUnmodeledInScope colScope)
                            , not (isWholeRowRef ref usage colScope colIdent) ->
                                [ref]
                        _ -> []
            [single] ->
                case resolveAlias single colScope aliases of
                    Just (_, AliasLocal _) -> []
                    Just (_, AliasGroup _) -> []
                    Just (asc, _)
                        | Set.member (asc, single) colAliasedNames
                            || cteShadowsName single colScope (Just asc) ->
                            []
                    Nothing | cteShadowsName single colScope Nothing -> []
                    _ -> matchQualified colScope [single]
            _ -> matchQualified colScope qualifier

        matchQualified colScope qualifier =
            case dedupPreserve
                [ ref
                | (ref, usage) <- exactPhysRelations
                , relationQualifierMatches ref usage qualifier colScope aliases
                ] of
                [ref] -> [ref]
                _ -> []

-- | Convert visited physical relations into 'Core.ReadFact's.
visitorReads :: VisitorState -> [ByteSpan] -> Core.ReadMode -> [Core.ReadFact]
visitorReads st = visitorReadsKeepingNamedColumns (ctxSqliteValidationReads (vsContext st)) st

visitorReadsKeepingNamedColumns ::
    Bool -> VisitorState -> [ByteSpan] -> Core.ReadMode -> [Core.ReadFact]
visitorReadsKeepingNamedColumns keepSqliteNamedColumns st excluded mode =
    reverse (vsImplicitRelationReads st)
        ++ [ Core.ReadFact ref resolvedMode cols (relOnly usage)
           | (ref, usage) <- visitorRelations st excluded
           , let readMode = readModeFor usage
                 inputs =
                    if mode `elem` [Core.ReadRowCount, Core.ReadRowExistence] || readsWholeHistory readMode
                        then []
                        else relationColumns ref usage columns wholeRows (vsAliases st)
           , -- A star does not erase written column references. Retain these
           -- separately for SQLite stored SQL validation, and keep explicit history
           -- locators for ordinary reads. The whole-row fact still applies.
           (resolvedMode, cols) <-
            (readMode, inputs)
                : [ (predicateMode, inputs)
                  | mode == Core.ReadData
                  , readMode `notElem` [Core.ReadScanOrderForPredicate, Core.ReadScanOrderForEvaluation]
                  , let predicate = storedPeerColumnsFor st usage predicateColumns
                        predicateMode = Core.ReadScanOrderIfPredicateWitnesses predicate
                  , not (null predicate)
                  , predicateMode /= readMode
                  ]
                ++ [ extra
                   | null inputs
                   , extra <- extraReads readMode (relationColumns ref usage columns [] (vsAliases st))
                   ]
           ]
    where
        wholeRows = visitorWholeRows st
        columns = visitorColumnReads st
        readModeFor = inputReadMode st mode
        extraReads readMode explicit
            | keepSqliteNamedColumns
            , ctxDialect (vsContext st) == SQLite =
                [(Core.ReadSchema, explicit) | not (null explicit)]
            | readMode == Core.ReadData = explicitLocators
            | Core.scanOrderReadCandidate readMode
            , not (Core.unconditionalScanOrderRead readMode) =
                explicitLocators
            | otherwise = []
            where
                explicitLocators = [(readMode, [col]) | col <- locators, col `elem` explicit]
        locators = case ctxDialect (vsContext st) of
            PostgreSQL -> Core.Ident "ctid" : Core.postgresHistoryColumns
            DuckDB -> [Core.Ident "rowid"]
            _ -> []

{- | Keep history-sensitive source reads for evaluation of ordinary views.
MySQL table modifiers can also bind a partition or index during definition.
-}
visitorViewSources :: VisitorState -> [ByteSpan] -> [Core.ReadFact]
visitorViewSources st excluded =
    [ if Core.readMode r
        `elem` [Core.ReadPositionalInput, Core.ReadMySQLTableAccess, Core.ReadMariaDBSystemTime]
        || Core.scanOrderReadCandidate (Core.readMode r)
        then r
        else r {Core.readMode = Core.ReadSchema}
    | r <- visitorReadsKeepingNamedColumns True st excluded Core.ReadData
    ]

{- | Include a marked input's derived reads and the bodies of its
resolved CTE references. Revisit each body at most once, including for
recursive CTEs. If a body was not visited here (for example in a separate
CTE writer visitor), retain the existing conservative all-input fallback.
-}
withinHistoryInputs :: [ByteSpan] -> VisitorState -> RelationUse -> Bool
withinHistoryInputs [] _ = const False
withinHistoryInputs spans st = case expand Set.empty spans of
    Nothing -> const True
    Just covered ->
        let inputs = Set.toList covered
         in \usage -> any (inside usage) inputs
    where
        uses = vsRelations st
        visitedBodies = Set.fromList (vsVisitedCteBodies st)

        expand covered [] = Just covered
        expand covered (sp : rest)
            | Set.member sp covered = expand covered rest
            | otherwise = do
                bodies <-
                    traverse
                        visitedBody
                        [body | u <- uses, inside u sp, CteRelation body <- [relBinding u]]
                expand (Set.insert sp covered) (bodies ++ rest)

        visitedBody (Just body) | Set.member body visitedBodies = Just body
        visitedBody _ = Nothing

        inside usage (ByteSpan a b) =
            let ByteSpan start end = relSpan usage
             in relSpan usage == ByteSpan 0 0 || (a <= start && end <= b)

inputReadMode :: VisitorState -> Core.ReadMode -> RelationUse -> Core.ReadMode
inputReadMode st mode = pick
    where
        temporal = withinHistoryInputs (vsMariaDBSystemTime st) st
        positional = withinHistoryInputs (vsPositionalInputs st) st
        evaluationOrder = scanOrder ScanOrderEvaluation
        predicateOrder = scanOrder ScanOrderPredicate
        valueOrder = scanOrder ScanOrderValue
        scanOrder use = withinHistoryInputs [sp | (sp, use') <- vsScanOrderInputs st, use == use'] st
        pick usage
            | mode == Core.ReadSchema = mode
            | temporal usage = Core.ReadMariaDBSystemTime
            | relSpan usage `elem` vsMySQLTableAccess st = Core.ReadMySQLTableAccess
            | positional usage = Core.ReadPositionalInput
            | mode == Core.ReadData && evaluationOrder usage = Core.ReadScanOrderForEvaluation
            | mode == Core.ReadData && predicateOrder usage = Core.ReadScanOrderForPredicate
            | mode == Core.ReadData && valueOrder usage = Core.ReadScanOrder
            | mode == Core.ReadData
            , let values = storedPeerColumnsFor st usage valueColumns
                  predicates = storedPeerColumnsFor st usage predicateColumns
            , not (null values) || not (null predicates) =
                if null values
                    then Core.ReadScanOrderIfPredicateWitnesses predicates
                    else
                        Core.ReadScanOrderIfStoragePeers
                            (dedupPreserve (values ++ [column | Core.StoredPredicateColumn column <- predicates]))
            | otherwise = mode

storedPeerColumnsFor :: (Ord a) => VisitorState -> RelationUse -> (StoredPeerUse -> [a]) -> [a]
storedPeerColumnsFor st usage choose
    | LookupRelation <- relBinding usage =
        dedupPreserve [c | (sp, use) <- vsStoredPeerInputs st, sp == relSpan usage, c <- choose use]
    | otherwise = []

valueColumns :: StoredPeerUse -> [Core.Ident]
valueColumns (StoredPeerValue columns) = columns
valueColumns _ = []

predicateColumns :: StoredPeerUse -> [Core.PredicateOrderWitness]
predicateColumns (BoundPredicateOrder columns) = columns
predicateColumns _ = []

readsWholeHistory :: Core.ReadMode -> Bool
readsWholeHistory mode = mode `elem` [Core.ReadMySQLTableAccess, Core.ReadMariaDBSystemTime]

-- | Deduplicated user type\/domain names collected from casts and special built-in types.
visitorTypeNames :: VisitorState -> [Core.Name]
visitorTypeNames = dedupPreserve . vsTypeNames

{- | A singleton parenthesized named UPDATE target has the same physical
binding as its inner named reference. Leave every joined, aliased-group,
or modified wrapper unchanged; other query and DML consumers retain their
existing source-resolution rules.
-}
updateTargetItems :: AST.FromClause -> [Located AST.TableRef]
updateTargetItems (AST.FromClause refs) = case refs of
    [ref] -> maybe refs pure (singletonNamed ref)
    _ -> refs
    where
        singletonNamed ref@(L _ tr)
            | not (null (AST.tableRefJoins tr)) = Nothing
            | AST.TableSourceName _ <- locValue (AST.tableRefSource tr) = Just ref
            | AST.TableSourceParens (AST.FromClause [inner]) <- locValue (AST.tableRefSource tr)
            , transparentWrapper tr =
                singletonNamed inner
            | otherwise = Nothing
        transparentWrapper tr =
            not (AST.tableRefOnly tr || AST.tableRefIncludeDescendants tr || AST.tableRefFinal tr)
                && isNothing (AST.tableRefOrdinality tr)
                && isNothing (AST.tableRefRowsFromDefinition tr)
                && isNothing (AST.tableRefAlias tr)
                && isNothing (AST.tableRefSample tr)
                && isNothing (AST.tableRefIndexHint tr)
                && isNothing (AST.tableRefSystemTime tr)
                && not (AST.tableRefHasMySQLModifiers tr)

-- | Extract a 'TableSource' from a 'AST.TableRef' when it names a physical table.
tableFactorSource :: AnalysisContext -> AST.TableRef -> Maybe TableSource
tableFactorSource ctx tr = case locValue (AST.tableRefSource tr) of
    AST.TableSourceName (L sp name) -> do
        parts <- nameParts ctx IdentRelation name
        let aliasTxt =
                canonicalIdentText ctx IdentRelation . locValue . AST.aliasName . locValue <$> AST.tableRefAlias tr
        pure
            TableSource
                { tsName = name
                , tsSpan = sp
                , tsAlias = aliasTxt
                , tsParts = map Core.identText parts
                , tsOnly = AST.tableRefOnly tr
                }
    _ -> Nothing

-- | Collect all 'TableSource's across a 'AST.TableRef' and its join chain.
tableWithJoinsSources :: AnalysisContext -> AST.TableRef -> [TableSource]
tableWithJoinsSources = tableWithMatchingSources (const True)

tableWithMatchingSources ::
    (AST.TableRef -> Bool) -> AnalysisContext -> AST.TableRef -> [TableSource]
tableWithMatchingSources accepts ctx tr =
    here ++ concatMap joinSource (AST.tableRefJoins tr)
    where
        here
            | accepts tr = maybeToList (tableFactorSource ctx tr)
            | otherwise = []
        joinSource (L _ j) = case AST.joinTarget j of
            AST.JoinTargetTable (L _ jtr) -> tableWithMatchingSources accepts ctx jtr
            AST.JoinTargetArray _ -> []

-- | Collect all 'TableSource's in a 'AST.FromClause'.
fromSources :: AnalysisContext -> AST.FromClause -> [TableSource]
fromSources = fromSourcesMatching (const True)

-- | Collect physical factors without interpreting rejected factors' outputs.
fromSourcesMatching :: (AST.TableRef -> Bool) -> AnalysisContext -> AST.FromClause -> [TableSource]
fromSourcesMatching accepts ctx (AST.FromClause refs) =
    concatMap (tableWithMatchingSources accepts ctx . locValue) refs

-- | Build an unaliased 'TableSource' directly from an 'AST.Name'.
sourceFromName :: AnalysisContext -> ByteSpan -> AST.Name -> Maybe TableSource
sourceFromName ctx sp name = do
    parts <- nameParts ctx IdentRelation name
    pure (TableSource name sp Nothing (map Core.identText parts) False)

{- | Recognize a column of the caller's single named source. A qualifier
must match that source; unqualified output-alias lookup is the caller's
responsibility.
-}
sourceColumnIdentifier :: AnalysisContext -> TableSource -> AST.Name -> Maybe Core.Ident
sourceColumnIdentifier ctx source (AST.Name parts) = case reverse parts of
    L _ column : qualifiers
        | null qualifiers || isJust (findSource ctx (AST.Name (reverse qualifiers)) [source]) ->
            Just (canonicalIdent ctx IdentColumn column)
    _ -> Nothing

-- | Resolve a target name against physical factors, preferring aliases.
findSource :: AnalysisContext -> AST.Name -> [TableSource] -> Maybe TableSource
findSource ctx name = listToMaybe . matchingSources ctx name

-- | A stored output cannot infer its type from ambiguous source matches.
findUniqueSource :: AnalysisContext -> AST.Name -> [TableSource] -> Maybe TableSource
findUniqueSource ctx name sources = case matchingSources ctx name sources of
    [source] -> Just source
    _ -> Nothing

matchingSources :: AnalysisContext -> AST.Name -> [TableSource] -> [TableSource]
matchingSources ctx name sources = case map Core.identText <$> nameParts ctx IdentRelation name of
    Just [single]
        | matches <- filter ((== Just single) . tsAlias) sources
        , not (null matches) ->
            matches
        | otherwise ->
            filter
                (\source -> unaliased source && listToMaybe (reverse (tsParts source)) == Just single)
                sources
    Just parts -> filter (\source -> unaliased source && tsParts source == parts) sources
    Nothing -> []
    where
        unaliased = isNothing . tsAlias

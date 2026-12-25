{- | Oracle-verified, exact-byte-span SQL anonymization (alpha-renaming).

Performs SSA-style canonical renaming across six ordered phases:
1. User-defined relations and views (@t0@, @t1@, ...)
2. Common table expressions (@q0@, @q1@, ...)
3. Local table and subquery aliases (@a0@, @a1@, ...)
4. Unambiguously owned user-table columns (@c0@, @c1@, ...)
5. Plain single-quoted string literals (@'s0'@, @'s1'@, ...)
6. Multi-digit unsigned integer literals (@10@, @11@, ...)

Every phase re-parses the current accepted SQL for fresh exact 'ByteSpan's,
attempts all non-overlapping bundles as one batch first, and falls back to
per-bundle oracle verification on rejection. Never pretty-prints AST nodes,
never modifies system catalogs or keywords, and preserves dialect quote styles.
-}
module Occam.Anonymize (
    AnonymizeKind (..),
    AnonymizeStats (..),
    SpanReplacement (..),
    AnonymizeBundle (..),
    applySpanReplacements,
    planAnonymizePhase,
    anonymizeSQL,
) where

import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.State.Strict (State, execState, modify')
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isDigit)
import Data.Foldable (traverse_)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error (lenientDecode)
import Data.Vector qualified as V
import Occam.Core.Oracle (oracleAccepts)
import Occam.Core.Schema (identText)
import Occam.Frontend.AST qualified as AST
import Occam.Frontend.Context (
    IdentifierClass (..),
    IdentifierRules,
    foldIdentText,
    identifierRulesFor,
    unquoteNamePart,
 )
import Occam.Frontend.Lexer (
    LiteralKind (..),
    Token (..),
    WordToken (..),
    isTriviaToken,
    lexSQLStrict,
 )
import Occam.Frontend.Parser (parseScriptUnits)
import Occam.Frontend.Span (ByteSpan (..), Located (..), isUtf8Boundary, spanStart)
import Occam.Frontend.Splitter (SplitUnit (..))
import Occam.Parser.Builtins (isDialectNiladicBuiltin)
import Occam.Parser.Dialect (DialectProfile (dialectGrammar), dialectProfile)
import Occam.Parser.Types (SQLDialect, defaultServerConfig)
import Occam.Pool (OraclePool, poolOracle)

-- | Category of a canonical anonymization rename bundle.
data AnonymizeKind
    = AnonRelation
    | AnonCTE
    | AnonAlias
    | AnonColumn
    | AnonString
    | AnonNumber
    deriving (Eq, Ord, Show, Enum, Bounded)

-- | One exact source-byte replacement verified to stay within UTF-8 boundaries.
data SpanReplacement = SpanReplacement
    { srSpan :: !ByteSpan
    , srBytes :: !ByteString
    }
    deriving (Eq, Show)

-- | A coordinated set of replacements that must be accepted or rejected atomically.
data AnonymizeBundle = AnonymizeBundle
    { abKind :: !AnonymizeKind
    , abKey :: !Text
    , abTarget :: !ByteString
    , abReplacements :: ![SpanReplacement]
    }
    deriving (Eq, Show)

-- | Summary counts returned by 'anonymizeSQL'.
data AnonymizeStats = AnonymizeStats
    { anonBundlesAccepted :: !Int
    , anonBundlesRejected :: !Int
    , anonOracleCalls :: !Int
    }
    deriving (Eq, Show)

-- | Apply non-overlapping 'SpanReplacement's to @source@, failing on invalid or overlapping spans.
applySpanReplacements :: ByteString -> [SpanReplacement] -> Maybe ByteString
applySpanReplacements source replacements =
    case sortOn (spanStart . srSpan) replacements of
        [] -> Just source
        sorted -> go 0 sorted []
    where
        !srcLen = BS.length source
        go !cursor [] acc =
            Just (BS.concat (reverse (BS.drop cursor source : acc)))
        go cursor (SpanReplacement (ByteSpan s e) repl : rest) acc
            | s < cursor || e <= s || e > srcLen = Nothing
            | not (isUtf8Boundary source s && isUtf8Boundary source e) = Nothing
            | otherwise =
                let unchanged = BS.take (s - cursor) (BS.drop cursor source)
                 in go e rest (repl : unchanged : acc)

-- | All phases executed in SSA scope order.
allAnonymizePhases :: [AnonymizeKind]
allAnonymizePhases = [minBound .. maxBound]

{- | Run oracle-verified anonymization over @sql@.

Each phase re-parses the current accepted SQL, attempts all non-overlapping
bundles together first, and falls back to per-bundle probing on rejection.
-}
anonymizeSQL :: SQLDialect -> OraclePool -> ByteString -> IO (ByteString, AnonymizeStats)
anonymizeSQL dialect pool initialSQL =
    foldPhases (initialSQL, AnonymizeStats 0 0 0) allAnonymizePhases
    where
        foldPhases state [] = pure state
        foldPhases (!sql, !stats) (phase : rest) = do
            let bundles = planAnonymizePhase dialect phase sql
            if null bundles
                then foldPhases (sql, stats) rest
                else do
                    (sql', stats') <- applyPhaseWithOracle pool sql stats bundles
                    foldPhases (sql', stats') rest

applyPhaseWithOracle ::
    OraclePool ->
    ByteString ->
    AnonymizeStats ->
    [AnonymizeBundle] ->
    IO (ByteString, AnonymizeStats)
applyPhaseWithOracle pool sql stats bundles =
    case bundles of
        [_] -> tryIndividually [] stats bundles
        _ ->
            case applySpanReplacements sql (concatMap abReplacements bundles) of
                Just batchCandidate
                    | batchCandidate /= sql -> do
                        accepted <- oracleAccepts (poolOracle pool) batchCandidate
                        let stats1 = stats {anonOracleCalls = anonOracleCalls stats + 1}
                        if accepted
                            then
                                pure
                                    ( batchCandidate
                                    , stats1 {anonBundlesAccepted = anonBundlesAccepted stats1 + length bundles}
                                    )
                            else tryIndividually [] stats1 bundles
                _ -> tryIndividually [] stats bundles
    where
        tryIndividually acceptedReps curStats [] =
            pure (fromMaybe sql (applySpanReplacements sql acceptedReps), curStats)
        tryIndividually acceptedReps curStats (bundle : more) =
            let candidateReps = acceptedReps ++ abReplacements bundle
             in case applySpanReplacements sql candidateReps of
                    Nothing ->
                        tryIndividually acceptedReps curStats more
                    Just candidate
                        | candidate == sql ->
                            tryIndividually acceptedReps curStats more
                        | otherwise -> do
                            ok <- oracleAccepts (poolOracle pool) candidate
                            let bumped = curStats {anonOracleCalls = anonOracleCalls curStats + 1}
                            if ok
                                then
                                    tryIndividually
                                        candidateReps
                                        bumped {anonBundlesAccepted = anonBundlesAccepted bumped + 1}
                                        more
                                else
                                    tryIndividually
                                        acceptedReps
                                        bumped {anonBundlesRejected = anonBundlesRejected bumped + 1}
                                        more

-- ---------------------------------------------------------------------------
-- Phase planning
-- ---------------------------------------------------------------------------

-- | Plan non-overlapping atomic anonymization bundles for one phase from exact AST spans.
planAnonymizePhase :: SQLDialect -> AnonymizeKind -> ByteString -> [AnonymizeBundle]
planAnonymizePhase dialect kind sql =
    case parseScriptUnits profile sql of
        Left _ -> []
        Right units
            | any (isNothing . eitherToMaybe . snd) units -> []
            | hasOpaqueUnit units && kind <= AnonColumn -> []
            | otherwise ->
                let stmts = mapMaybe (fmap locValue . eitherToMaybe . snd) units
                    usedNames = collectUsedFoldedNames profile rules sql
                    usedNums = collectUsedNumbers sql
                 in case kind of
                        AnonRelation -> planRelations profile rules usedNames stmts
                        AnonCTE -> planCTEs rules usedNames stmts
                        AnonAlias -> planAliases rules usedNames stmts
                        AnonColumn -> planColumns profile rules usedNames stmts
                        AnonString -> planStrings stmts
                        AnonNumber -> planNumbers usedNums stmts
    where
        profile = dialectProfile dialect
        rules = identifierRulesFor dialect defaultServerConfig

eitherToMaybe :: Either e a -> Maybe a
eitherToMaybe = either (const Nothing) Just

hasOpaqueUnit :: [(SplitUnit, Either e (Located AST.Statement))] -> Bool
hasOpaqueUnit = any check
    where
        check (su, res) =
            isJust (splitUnitLexError su) || case res of
                Right (L _ st) -> stmtIsOpaque st
                Left _ -> True

        stmtIsOpaque = \case
            AST.StatementOpaqueExecutableComment -> True
            AST.StatementOpaqueMySQLPipes -> True
            AST.StatementMariaDBAnonymousBlock -> True
            AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
                AST.CreateTriggerObject tr -> case AST.createTriggerAction tr of
                    AST.TriggerRawBody _ -> True
                    AST.TriggerInvoke {} -> False
                AST.CreateFunctionObject _ -> True
                AST.CreateProcedureObject _ -> True
                AST.CreateViewObject cv -> case AST.createViewBody cv of
                    AST.ViewBodyOpaque _ -> True
                    AST.ViewBodyQuery _ -> False
                _ -> False
            _ -> False

collectUsedFoldedNames :: DialectProfile -> IdentifierRules -> ByteString -> Set Text
collectUsedFoldedNames profile rules sql = case lexSQLStrict profile sql of
    Left _ -> Set.empty
    Right toks ->
        V.foldl' step Set.empty toks
    where
        step acc (L _ tok)
            | isTriviaToken tok = acc
            | TokWord wt <- tok =
                let rawText = TE.decodeUtf8With lenientDecode (wordRaw wt)
                    np = AST.NamePart (wordRaw wt) (isJust (wordQuote wt))
                    folded = identText (foldIdentText rules IdentOther (isJust (wordQuote wt)) (unquoteNamePart np))
                 in Set.insert (T.toLower rawText) (Set.insert folded acc)
            | otherwise = acc

collectUsedNumbers :: ByteString -> Set ByteString
collectUsedNumbers sql =
    Set.fromList (filter isMultiDigitUnsigned (BSC.words (BSC.map keepDigit sql)))
    where
        keepDigit c = if isDigit c then c else ' '

-- ---------------------------------------------------------------------------
-- Naming & quote-preservation helpers
-- ---------------------------------------------------------------------------

systemSchemas :: Set Text
systemSchemas =
    Set.fromList
        [ "pg_catalog"
        , "pg_toast"
        , "pg_temp"
        , "information_schema"
        , "mysql"
        , "performance_schema"
        , "sys"
        , "system"
        , "main"
        , "temp"
        , "default"
        ]

systemRelations :: Set Text
systemRelations =
    Set.fromList
        [ "sqlite_master"
        , "sqlite_schema"
        , "sqlite_temp_master"
        , "sqlite_temp_schema"
        , "sqlite_sequence"
        , "dual"
        ]

isSystemSchema :: Text -> Bool
isSystemSchema t = Set.member (T.toLower t) systemSchemas

isSystemRelation :: Text -> Bool
isSystemRelation t = Set.member (T.toLower t) systemRelations

isCanonicalName :: Text -> Text -> Bool
isCanonicalName prefix t = case T.stripPrefix prefix t of
    Just rest -> not (T.null rest) && T.all isDigit rest
    Nothing -> False

isCanonicalString :: ByteString -> Bool
isCanonicalString raw = case BS.uncons raw of
    Just (39, afterOpen) -> case BS.unsnoc afterOpen of
        Just (inner, 39) -> case BS.uncons inner of
            Just (115, digits) -> not (BS.null digits) && BS.all (\w -> w >= 48 && w <= 57) digits
            _ -> False
        _ -> False
    _ -> False

isMultiDigitUnsigned :: ByteString -> Bool
isMultiDigitUnsigned raw =
    BS.length raw >= 2
        && BS.index raw 0 /= 48
        && BS.all (\w -> w >= 48 && w <= 57) raw

allocFreshName :: Text -> Set Text -> (ByteString, Set Text)
allocFreshName prefix used = go (0 :: Int)
    where
        go !n =
            let candidate = prefix <> T.pack (show n)
             in if Set.member candidate used
                    then go (n + 1)
                    else (TE.encodeUtf8 candidate, Set.insert candidate used)

allocFreshInt :: Set ByteString -> (ByteString, Set ByteString)
allocFreshInt used = go (10 :: Int)
    where
        go !n =
            let candidate = BSC.pack (show n)
             in if Set.member candidate used
                    then go (n + 1)
                    else (candidate, Set.insert candidate used)

formatNamePart :: AST.NamePart -> ByteString -> Maybe ByteString
formatNamePart np fresh
    | not (AST.namePartQuoted np) = Just fresh
    | len >= 2 = case (BS.index raw 0, BS.index raw (len - 1)) of
        (34, 34) -> Just (BS.cons 34 (BS.snoc fresh 34))
        (96, 96) -> Just (BS.cons 96 (BS.snoc fresh 96))
        (91, 93) -> Just (BS.cons 91 (BS.snoc fresh 93))
        _ -> Nothing
    | otherwise = Nothing
    where
        raw = AST.namePartRaw np
        !len = BS.length raw

foldPart :: IdentifierRules -> IdentifierClass -> AST.NamePart -> Text
foldPart rules cls np =
    foldText rules cls (AST.namePartQuoted np) (unquoteNamePart np)

foldText :: IdentifierRules -> IdentifierClass -> Bool -> Text -> Text
foldText rules cls quoted txt = identText (foldIdentText rules cls quoted txt)

targetNamePart :: AST.Name -> Maybe (Located AST.NamePart, Bool)
targetNamePart (AST.Name parts) = case reverse parts of
    [] -> Nothing
    [single] -> Just (single, False)
    (lastPart : revPrefix) ->
        let prefixHasSystem =
                any (isSystemSchema . unquoteNamePart . locValue) revPrefix
         in Just (lastPart, prefixHasSystem)

addReplacement ::
    (Ord k) =>
    k ->
    Located AST.NamePart ->
    Map k [Located AST.NamePart] ->
    Map k [Located AST.NamePart]
addReplacement key locPart = Map.insertWith (flip (++)) key [locPart]

dedupBySpan :: [SpanReplacement] -> [SpanReplacement]
dedupBySpan = go Set.empty
    where
        go _ [] = []
        go seen (sr : rest)
            | Set.member (srSpan sr) seen = go seen rest
            | otherwise = sr : go (Set.insert (srSpan sr) seen) rest

buildIdBundles ::
    AnonymizeKind ->
    Text ->
    Set Text ->
    [(Text, [Located AST.NamePart])] ->
    [AnonymizeBundle]
buildIdBundles kind prefix initialUsed entries = snd (foldl' step (initialUsed, []) entries)
    where
        step (!used, !acc) (key, sites)
            | isCanonicalName prefix key = (used, acc)
            | isSystemRelation key = (used, acc)
            | otherwise =
                let (fresh, used') = allocFreshName prefix used
                    reps =
                        dedupBySpan
                            [ SpanReplacement sp wrapped
                            | L sp np <- sites
                            , Just wrapped <- [formatNamePart np fresh]
                            ]
                 in if length reps /= length (dedupLocSpans sites) || null reps
                        then (used, acc)
                        else (used', acc ++ [AnonymizeBundle kind key fresh reps])
        dedupLocSpans = Set.toList . Set.fromList . map locSpan

-- ---------------------------------------------------------------------------
-- Phase 1: Relations (tables, views, virtual tables)
-- ---------------------------------------------------------------------------

data RelCollect = RelCollect
    { rcDefs :: ![Text]
    , rcDefSet :: !(Set Text)
    , rcCteNames :: !(Set Text)
    , rcRefs :: !(Map Text [Located AST.NamePart])
    }

planRelations ::
    DialectProfile -> IdentifierRules -> Set Text -> [AST.Statement] -> [AnonymizeBundle]
planRelations profile rules usedNames stmts =
    buildIdBundles AnonRelation "t" usedNames eligible
    where
        defState = execState (traverse_ (collectRelDef rules) stmts) (RelCollect [] Set.empty Set.empty Map.empty)
        refState = execState (traverse_ (collectRelRefs profile rules (rcDefSet defState) Set.empty) stmts) defState
        eligible =
            [ (key, sites)
            | key <- rcDefs defState
            , not (Set.member key (rcCteNames refState))
            , not (isSystemRelation key)
            , not (isDialectNiladicBuiltin (dialectGrammar profile) (TE.encodeUtf8 (T.toUpper key)))
            , Just sites <- [Map.lookup key (rcRefs refState)]
            , not (null sites)
            ]

recordRelDef :: IdentifierRules -> AST.Name -> State RelCollect ()
recordRelDef rules name = case targetNamePart name of
    Just (lp@(L _ np), False) -> do
        let key = foldPart rules IdentRelation np
        unless (isSystemRelation key) $ modify' \s ->
            if Set.member key (rcDefSet s)
                then s
                else
                    s
                        { rcDefs = rcDefs s ++ [key]
                        , rcDefSet = Set.insert key (rcDefSet s)
                        }
        recordRelRefIfDef rules (Set.singleton key) Set.empty (AST.Name [lp])
    _ -> pure ()

recordRelRefIfDef ::
    IdentifierRules -> Set Text -> Set Text -> AST.Name -> State RelCollect ()
recordRelRefIfDef rules defs shadowed name = case targetNamePart name of
    Just (lp@(L _ np), False) -> do
        let key = foldPart rules IdentRelation np
        when (Set.member key defs && not (Set.member key shadowed)) $
            modify' \s -> s {rcRefs = addReplacement key lp (rcRefs s)}
    _ -> pure ()

collectRelDef :: IdentifierRules -> AST.Statement -> State RelCollect ()
collectRelDef rules = \case
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> recordRelDef rules (locValue (AST.createTableName ct))
        AST.CreateViewObject cv -> recordRelDef rules (locValue (AST.createViewName cv))
        AST.CreateVirtualTableObject vt -> recordRelDef rules (locValue (AST.createVirtualTableName vt))
        _ -> pure ()
    _ -> pure ()

collectRelRefs ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.Statement -> State RelCollect ()
collectRelRefs profile rules defs shadowed = \case
    AST.StatementQuery q -> visitQueryRel profile rules defs shadowed (locValue q)
    AST.StatementInsert (L _ ins) -> do
        let sh1 = maybe shadowed (addCteNames rules shadowed . locValue) (AST.insertWith ins)
        traverse_ (visitWithRel profile rules defs shadowed . locValue) (AST.insertWith ins)
        recordRelRefIfDef rules defs sh1 (locValue (AST.insertTable ins))
        case AST.insertSource ins of
            AST.InsertValues _ rows -> traverse_ (traverse_ (visitExprRel profile rules defs sh1 . locValue)) rows
            AST.InsertSet assigns -> traverse_ (visitAssignRel profile rules defs sh1 . locValue) assigns
            AST.InsertQuery q -> visitQueryRel profile rules defs sh1 (locValue q)
            _ -> pure ()
        traverse_ (visitOnConflictRel profile rules defs sh1 . locValue) (AST.insertOnConflict ins)
        traverse_ (traverse_ (visitAssignRel profile rules defs sh1 . locValue)) (AST.insertOnDuplicate ins)
        traverse_ (visitSelectItemRel profile rules defs sh1 . locValue) (AST.insertReturning ins)
    AST.StatementUpdate (L _ upd) -> do
        let sh1 = maybe shadowed (addCteNames rules shadowed . locValue) (AST.updateWith upd)
        traverse_ (visitWithRel profile rules defs shadowed . locValue) (AST.updateWith upd)
        let targetAliases = collectFromAliases rules (AST.updateTargets upd)
            sh2 = Set.union sh1 targetAliases
        visitFromRel profile rules defs sh1 (AST.updateTargets upd)
        let fromAliases = maybe Set.empty (collectFromAliases rules) (AST.updateFrom upd)
            shExpr = Set.union sh2 fromAliases
        traverse_ (visitFromRel profile rules defs sh1) (AST.updateFrom upd)
        traverse_ (visitAssignRel profile rules defs shExpr . locValue) (AST.updateAssignments upd)
        traverse_
            (visitExprRel profile rules defs shExpr . locValue)
            (AST.dmlFilterExpressions (AST.updateFilter upd))
        traverse_ (visitOrderRel profile rules defs shExpr . locValue) (AST.updateOrderBy upd)
        traverse_ (visitSelectItemRel profile rules defs shExpr . locValue) (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> do
        let sh1 = maybe shadowed (addCteNames rules shadowed . locValue) (AST.deleteWith del)
        traverse_ (visitWithRel profile rules defs shadowed . locValue) (AST.deleteWith del)
        recordRelRefIfDef rules defs sh1 (locValue (AST.deleteTable del))
        let delAliases =
                maybe
                    Set.empty
                    (Set.singleton . foldPart rules IdentRelation . locValue . AST.aliasName . locValue)
                    (AST.deleteAlias del)
            usingAliases = maybe Set.empty (collectFromAliases rules) (AST.deleteUsing del)
            fromAliases = maybe Set.empty (collectFromAliases rules) (AST.deleteFromTables del)
            shExpr = Set.unions [sh1, delAliases, usingAliases, fromAliases]
        traverse_ (visitFromRel profile rules defs sh1) (AST.deleteFromTables del)
        traverse_ (visitFromRel profile rules defs sh1) (AST.deleteUsing del)
        traverse_
            (visitExprRel profile rules defs shExpr . locValue)
            (AST.dmlFilterExpressions (AST.deleteFilter del))
        traverse_ (visitOrderRel profile rules defs shExpr . locValue) (AST.deleteOrderBy del)
        traverse_ (visitSelectItemRel profile rules defs shExpr . locValue) (AST.deleteReturning del)
    AST.StatementMerge (L _ mg) -> do
        let sh1 = maybe shadowed (addCteNames rules shadowed . locValue) (AST.mergeWith mg)
        traverse_ (visitWithRel profile rules defs shadowed . locValue) (AST.mergeWith mg)
        recordRelRefIfDef rules defs sh1 (locValue (AST.mergeTarget mg))
        visitTableRefRel profile rules defs sh1 (locValue (AST.mergeSource mg))
        let tAlias =
                maybe
                    Set.empty
                    (Set.singleton . foldPart rules IdentRelation . locValue . AST.aliasName . locValue)
                    (AST.mergeTargetAlias mg)
            sAlias =
                maybe
                    Set.empty
                    (Set.singleton . foldPart rules IdentRelation . locValue . AST.aliasName . locValue)
                    (AST.tableRefAlias (locValue (AST.mergeSource mg)))
            shExpr = Set.unions [sh1, tAlias, sAlias]
        traverse_
            (visitExprRel profile rules defs shExpr . locValue)
            (AST.mergeMatchExpression (AST.mergeMatch mg))
        forM_ (AST.mergeClauses mg) \(L _ cl) -> do
            traverse_ (visitExprRel profile rules defs shExpr . locValue) (AST.mergeClauseCondition cl)
            case AST.mergeClauseAction cl of
                AST.MergeUpdate assigns -> traverse_ (visitAssignRel profile rules defs shExpr . locValue) assigns
                AST.MergeInsert _ exprs -> traverse_ (visitExprRel profile rules defs shExpr . locValue) exprs
                _ -> pure ()
        traverse_ (visitSelectItemRel profile rules defs shExpr . locValue) (AST.mergeReturning mg)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> do
            recordRelRefIfDef rules defs shadowed (locValue (AST.createTableName ct))
            traverse_
                (recordRelRefIfDef rules defs shadowed . locValue . AST.tablePartitionParent . locValue)
                (AST.createTablePartitionOf ct)
            traverse_ (recordRelRefIfDef rules defs shadowed . locValue) (AST.createTableStructureSource ct)
            traverse_ (visitTableElemRel profile rules defs shadowed . locValue) (AST.createTableElements ct)
            traverse_ (visitQueryRel profile rules defs shadowed . locValue) (AST.createTableAs ct)
        AST.CreateIndexObject ci -> do
            recordRelRefIfDef rules defs shadowed (locValue (AST.createIndexTable ci))
            traverse_
                (visitExprRel profile rules defs shadowed . locValue . AST.indexKeyExpr . locValue)
                (AST.createIndexKeys ci)
            traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.createIndexWhere ci)
        AST.CreateViewObject cv -> do
            recordRelRefIfDef rules defs shadowed (locValue (AST.createViewName cv))
            traverse_ (recordRelRefIfDef rules defs shadowed . locValue) (AST.createViewTo cv)
            case AST.createViewBody cv of
                AST.ViewBodyQuery q -> visitQueryRel profile rules defs shadowed (locValue q)
                AST.ViewBodyOpaque _ -> pure ()
        AST.CreateTriggerObject tr -> do
            recordRelRefIfDef rules defs shadowed (locValue (AST.createTriggerTable tr))
            traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.createTriggerWhen tr)
        AST.CreatePolicyObject pol -> do
            recordRelRefIfDef rules defs shadowed (locValue (AST.createPolicyTable pol))
            traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.createPolicyUsing pol)
            traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.createPolicyWithCheck pol)
        AST.CreateRuleObject rl -> do
            recordRelRefIfDef rules defs shadowed (locValue (AST.createRuleTable rl))
            traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.createRuleWhere rl)
            traverse_ (collectRelRefs profile rules defs shadowed . locValue) (AST.createRuleAction rl)
        _ -> pure ()
    AST.StatementDrop (L _ dr) ->
        case locValue (AST.dropObject dr) of
            o
                | o `elem` [AST.DropTable, AST.DropView, AST.DropMaterializedView] ->
                    traverse_ (recordRelRefIfDef rules defs shadowed . locValue) (AST.dropNames dr)
            _ -> traverse_ (recordRelRefIfDef rules defs shadowed . locValue) (AST.dropOnTable dr)
    AST.StatementAlter (L _ al) ->
        when (AST.alterObject al `elem` [AST.AlterObjectTable, AST.AlterObjectView]) $ do
            recordRelRefIfDef rules defs shadowed (locValue (AST.alterTable al))
            forM_ (AST.alterActions al) \(L _ act) -> case act of
                AST.AlterRenameTable dst -> recordRelRefIfDef rules defs shadowed (locValue dst)
                AST.AlterAttachPartition p _ -> recordRelRefIfDef rules defs shadowed (locValue p)
                AST.AlterDetachPartition p _ _ -> recordRelRefIfDef rules defs shadowed (locValue p)
                AST.AlterInherit p -> recordRelRefIfDef rules defs shadowed (locValue p)
                AST.AlterNoInherit p -> recordRelRefIfDef rules defs shadowed (locValue p)
                AST.AlterAddConstraint _ (L _ tc) -> visitTableConstraintRel profile rules defs shadowed tc
                AST.AlterAddNotValid (L _ tc) -> visitTableConstraintRel profile rules defs shadowed tc
                AST.AlterViewAsQuery q -> visitQueryRel profile rules defs shadowed (locValue q)
                _ -> pure ()
    AST.StatementTruncate (L _ tr) ->
        traverse_
            (recordRelRefIfDef rules defs shadowed . locValue . AST.truncateTargetName . locValue)
            (AST.truncateTargets tr)
    AST.StatementRenameTable (L _ pairs) ->
        forM_ pairs \(src, dst) -> do
            recordRelRefIfDef rules defs shadowed (locValue src)
            recordRelRefIfDef rules defs shadowed (locValue dst)
    AST.StatementRefreshMaterializedView (L _ rf) ->
        recordRelRefIfDef rules defs shadowed (locValue (AST.refreshName rf))
    AST.StatementAnalyze (L _ an) ->
        traverse_
            (recordRelRefIfDef rules defs shadowed . locValue . AST.analyzeTableName . locValue)
            (AST.analyzeTables an)
    AST.StatementVacuum (L _ va) ->
        traverse_ (recordRelRefIfDef rules defs shadowed . locValue) (AST.vacuumTable va)
    AST.StatementExplain (L _ ex) ->
        collectRelRefs profile rules defs shadowed (locValue (AST.explainStatement ex))
    AST.StatementPrepare (L _ pr) -> case AST.prepareSource pr of
        AST.PrepareStatement st -> collectRelRefs profile rules defs shadowed (locValue st)
        AST.PrepareExpression ex -> visitExprRel profile rules defs shadowed (locValue ex)
    _ -> pure ()

addCteNames :: IdentifierRules -> Set Text -> AST.WithClause -> Set Text
addCteNames rules shadowed wc =
    foldl'
        (\acc (L _ c) -> Set.insert (foldPart rules IdentRelation (locValue (AST.cteName c))) acc)
        shadowed
        (AST.withCtes wc)

collectFromAliases :: IdentifierRules -> AST.FromClause -> Set Text
collectFromAliases rules (AST.FromClause refs) =
    Set.unions (map (refAliases . locValue) refs)
    where
        refAliases tr =
            let mine =
                    maybe
                        Set.empty
                        (Set.singleton . foldPart rules IdentRelation . locValue . AST.aliasName . locValue)
                        (AST.tableRefAlias tr)
                joins = Set.unions [joinAliases (locValue j) | j <- AST.tableRefJoins tr]
             in Set.union mine joins
        joinAliases j = case AST.joinTarget j of
            AST.JoinTargetTable rhs -> refAliases (locValue rhs)
            AST.JoinTargetArray _ -> Set.empty

visitWithRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.WithClause -> State RelCollect ()
visitWithRel profile rules defs shadowed wc = do
    let names = [foldPart rules IdentRelation (locValue (AST.cteName c)) | L _ c <- AST.withCtes wc]
    modify' \s -> s {rcCteNames = foldl' (flip Set.insert) (rcCteNames s) names}
    let innerShadowed =
            if AST.withRecursive wc
                then foldl' (flip Set.insert) shadowed names
                else shadowed
    forM_ (AST.withCtes wc) \(L _ c) -> case locValue (AST.cteBody c) of
        AST.CteQuery q -> visitQueryRel profile rules defs innerShadowed (locValue q)
        AST.CteStatement st -> collectRelRefs profile rules defs innerShadowed (locValue st)

visitQueryRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.Query -> State RelCollect ()
visitQueryRel profile rules defs shadowed q = do
    traverse_ (visitWithRel profile rules defs shadowed . locValue) (AST.queryWith q)
    let sh = maybe shadowed (addCteNames rules shadowed . locValue) (AST.queryWith q)
    visitQueryBodyRel profile rules defs sh (locValue (AST.queryBody q))
    traverse_ (visitExprRel profile rules defs sh . locValue) (AST.queryOrderExpressions q)
    traverse_ (visitExprRel profile rules defs sh . locValue) (AST.queryLimitExpressions q)

visitQueryBodyRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.QueryBody -> State RelCollect ()
visitQueryBodyRel profile rules defs shadowed = \case
    AST.QueryBodySelect sc -> visitSelectCoreRel profile rules defs shadowed sc
    AST.QueryBodyFrom sc -> visitSelectCoreRel profile rules defs shadowed sc
    AST.QueryBodySet _ _ l r -> do
        visitQueryBodyRel profile rules defs shadowed (locValue l)
        visitQueryBodyRel profile rules defs shadowed (locValue r)
    AST.QueryBodyValues rows ->
        traverse_ (traverse_ (visitExprRel profile rules defs shadowed . locValue)) rows
    AST.QueryBodyTable name _ ->
        recordRelRefIfDef rules defs shadowed (locValue name)
    AST.QueryBodyParen q ->
        visitQueryRel profile rules defs shadowed (locValue q)

visitSelectCoreRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.SelectCore -> State RelCollect ()
visitSelectCoreRel profile rules defs shadowed sc = do
    let aliases = maybe Set.empty (collectFromAliases rules) (AST.selectFrom sc)
        sh = Set.union shadowed aliases
    traverse_ (visitFromRel profile rules defs shadowed) (AST.selectFrom sc)
    traverse_ (visitSelectItemRel profile rules defs sh . locValue) (AST.selectItems sc)
    traverse_ (visitExprRel profile rules defs sh . locValue) (AST.selectWhere sc)
    traverse_ (visitExprRel profile rules defs sh . locValue . locValue) (AST.selectPrewhere sc)
    traverse_ (visitGroupItemRel profile rules defs sh . locValue) (AST.selectGroupBy sc)
    traverse_ (visitExprRel profile rules defs sh . locValue) (AST.selectHaving sc)
    traverse_ (visitExprRel profile rules defs sh . locValue . locValue) (AST.selectQualify sc)

visitFromRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.FromClause -> State RelCollect ()
visitFromRel profile rules defs shadowed (AST.FromClause refs) =
    traverse_ (visitTableRefRel profile rules defs shadowed . locValue) refs

visitTableRefRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.TableRef -> State RelCollect ()
visitTableRefRel profile rules defs shadowed tr = do
    visitTableSourceRel profile rules defs shadowed (locValue (AST.tableRefSource tr))
    forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
        case AST.joinTarget jc of
            AST.JoinTargetTable rhs -> visitTableRefRel profile rules defs shadowed (locValue rhs)
            AST.JoinTargetArray items ->
                traverse_ (visitExprRel profile rules defs shadowed . locValue . AST.arrayJoinExpr . locValue) items
        case AST.joinConstraint jc of
            Just (AST.JoinOn e) ->
                let joinAliases = case AST.joinTarget jc of
                        AST.JoinTargetTable rhs ->
                            maybe
                                Set.empty
                                (Set.singleton . foldPart rules IdentRelation . locValue . AST.aliasName . locValue)
                                (AST.tableRefAlias (locValue rhs))
                        _ -> Set.empty
                    lhsAlias =
                        maybe
                            Set.empty
                            (Set.singleton . foldPart rules IdentRelation . locValue . AST.aliasName . locValue)
                            (AST.tableRefAlias tr)
                 in visitExprRel profile rules defs (Set.unions [shadowed, lhsAlias, joinAliases]) (locValue e)
            _ -> pure ()

visitTableSourceRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.TableSource -> State RelCollect ()
visitTableSourceRel profile rules defs shadowed = \case
    AST.TableSourceName name -> recordRelRefIfDef rules defs shadowed (locValue name)
    AST.TableSourceSubquery q -> visitQueryRel profile rules defs shadowed (locValue q)
    AST.TableSourceValues rows -> traverse_ (traverse_ (visitExprRel profile rules defs shadowed . locValue)) rows
    AST.TableSourceFunction fc -> visitFuncCallRel profile rules defs shadowed (locValue fc)
    AST.TableSourceSpecialFunc _ args -> traverse_ (visitExprRel profile rules defs shadowed . locValue) args
    AST.TableSourceParens fc -> visitFromRel profile rules defs shadowed fc
    AST.TableSourceLateral inner -> visitTableSourceRel profile rules defs shadowed (locValue inner)
    _ -> pure ()

visitTableElemRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.TableElement -> State RelCollect ()
visitTableElemRel profile rules defs shadowed = \case
    AST.TableElementColumn (L _ cd) ->
        forM_ (AST.columnConstraints cd) \(L _ cc) -> visitColConstraintRel profile rules defs shadowed cc
    AST.TableElementConstraint (L _ tc) -> visitTableConstraintRel profile rules defs shadowed tc
    AST.TableElementProjection (L _ pr) -> visitQueryRel profile rules defs shadowed (locValue (AST.projectionQuery pr))
    AST.TableElementSkippingIndex (L _ si) -> visitExprRel profile rules defs shadowed (locValue (AST.skippingIndexExpr si))
    AST.TableElementPeriod {} -> pure ()

visitColConstraintRel ::
    DialectProfile ->
    IdentifierRules ->
    Set Text ->
    Set Text ->
    AST.ColumnConstraint ->
    State RelCollect ()
visitColConstraintRel profile rules defs shadowed = \case
    AST.ColumnConstraintNamed _ inner -> visitColConstraintRel profile rules defs shadowed inner
    AST.ColumnConstraintDefault e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ColumnConstraintCheck e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ColumnConstraintReferences (L _ fk) -> recordRelRefIfDef rules defs shadowed (locValue (AST.foreignKeyTable fk))
    AST.ColumnConstraintGenerated _ e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ColumnConstraintOnConflict inner _ -> visitColConstraintRel profile rules defs shadowed inner
    _ -> pure ()

visitTableConstraintRel ::
    DialectProfile ->
    IdentifierRules ->
    Set Text ->
    Set Text ->
    AST.TableConstraint ->
    State RelCollect ()
visitTableConstraintRel profile rules defs shadowed = \case
    AST.TableConstraintForeignKey _ _ (L _ fk) ->
        recordRelRefIfDef rules defs shadowed (locValue (AST.foreignKeyTable fk))
    AST.TableConstraintCheck _ e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.TableConstraintLike src _ -> recordRelRefIfDef rules defs shadowed (locValue src)
    _ -> pure ()

visitSelectItemRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.SelectItem -> State RelCollect ()
visitSelectItemRel profile rules defs shadowed item =
    visitExprRel profile rules defs shadowed (locValue (AST.selectItemExpr item))

visitAssignRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.Assignment -> State RelCollect ()
visitAssignRel profile rules defs shadowed a = do
    traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.assignmentTargetExpressions a)
    visitExprRel profile rules defs shadowed (locValue (AST.assignValue a))

visitOnConflictRel ::
    DialectProfile ->
    IdentifierRules ->
    Set Text ->
    Set Text ->
    AST.OnConflictClause ->
    State RelCollect ()
visitOnConflictRel profile rules defs shadowed oc = do
    traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.onConflictWhere oc)
    case AST.onConflictAction oc of
        AST.OnConflictDoNothing -> pure ()
        AST.OnConflictDoUpdate assigns mWhere -> do
            traverse_ (visitAssignRel profile rules defs shadowed . locValue) assigns
            traverse_ (visitExprRel profile rules defs shadowed . locValue) mWhere

visitOrderRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.OrderItem -> State RelCollect ()
visitOrderRel profile rules defs shadowed oi =
    visitExprRel profile rules defs shadowed (locValue (AST.orderExpr oi))

visitGroupItemRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.GroupByItem -> State RelCollect ()
visitGroupItemRel profile rules defs shadowed = \case
    AST.GroupByExpr e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.GroupByDirected e _ -> visitExprRel profile rules defs shadowed (locValue e)
    AST.GroupByParens items -> traverse_ (visitGroupItemRel profile rules defs shadowed . locValue) items
    AST.GroupByGroupingSets items -> traverse_ (visitGroupItemRel profile rules defs shadowed . locValue) items
    AST.GroupByRollup items -> traverse_ (visitGroupItemRel profile rules defs shadowed . locValue) items
    AST.GroupByCube items -> traverse_ (visitGroupItemRel profile rules defs shadowed . locValue) items

visitFuncCallRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.FunctionCall -> State RelCollect ()
visitFuncCallRel profile rules defs shadowed fc = do
    traverse_ (visitFuncArgRel profile rules defs shadowed . locValue) (AST.functionParamArgs fc)
    traverse_ (visitFuncArgRel profile rules defs shadowed . locValue) (AST.functionArgs fc)
    traverse_ (visitOrderRel profile rules defs shadowed . locValue) (AST.functionOrderBy fc)
    traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.functionFilter fc)

visitFuncArgRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.FunctionArg -> State RelCollect ()
visitFuncArgRel profile rules defs shadowed = \case
    AST.FunctionArgExpr e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.FunctionArgNamed _ e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.FunctionArgVariadic e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.FunctionArgNulls e _ -> visitExprRel profile rules defs shadowed (locValue e)
    AST.FunctionArgStar -> pure ()

visitExprRel ::
    DialectProfile -> IdentifierRules -> Set Text -> Set Text -> AST.Expr -> State RelCollect ()
visitExprRel profile rules defs shadowed = \case
    AST.ExprColumn (L _ (AST.Name parts))
        | length parts >= 2 -> case reverse parts of
            (_ : qual : rest)
                | not (any (isSystemSchema . unquoteNamePart . locValue) rest) ->
                    recordRelRefIfDef rules defs shadowed (AST.Name (reverse (qual : rest)))
            _ -> pure ()
    AST.ExprQualifiedStar (L _ qName) ->
        recordRelRefIfDef rules defs shadowed qName
    AST.ExprSubquery q -> visitQueryRel profile rules defs shadowed (locValue q)
    AST.ExprExists q -> visitQueryRel profile rules defs shadowed (locValue q)
    AST.ExprInSubquery _ _ e q -> do
        visitExprRel profile rules defs shadowed (locValue e)
        visitQueryRel profile rules defs shadowed (locValue q)
    AST.ExprArrayQuery q -> visitQueryRel profile rules defs shadowed (locValue q)
    AST.ExprUnary _ e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ExprBinary _ l r -> do
        visitExprRel profile rules defs shadowed (locValue l)
        visitExprRel profile rules defs shadowed (locValue r)
    AST.ExprParen e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ExprCast _ e _ -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ExprCastExpr e t -> do
        visitExprRel profile rules defs shadowed (locValue e)
        visitExprRel profile rules defs shadowed (locValue t)
    AST.ExprCall fc -> visitFuncCallRel profile rules defs shadowed (locValue fc)
    AST.ExprCase ce -> do
        traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.caseOperand ce)
        forM_ (AST.caseWhens ce) \(w, t) -> do
            visitExprRel profile rules defs shadowed (locValue w)
            visitExprRel profile rules defs shadowed (locValue t)
        traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.caseElse ce)
    AST.ExprBetween _ e lo hi -> do
        visitExprRel profile rules defs shadowed (locValue e)
        visitExprRel profile rules defs shadowed (locValue lo)
        visitExprRel profile rules defs shadowed (locValue hi)
    AST.ExprInList _ e xs -> do
        visitExprRel profile rules defs shadowed (locValue e)
        traverse_ (visitExprRel profile rules defs shadowed . locValue) xs
    AST.ExprIsNull _ e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ExprIsTrue _ e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ExprIsFalse _ e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ExprIsUnknown _ e -> visitExprRel profile rules defs shadowed (locValue e)
    AST.ExprIsDistinct _ l r -> do
        visitExprRel profile rules defs shadowed (locValue l)
        visitExprRel profile rules defs shadowed (locValue r)
    AST.ExprLike _ _ e p mEsc -> do
        visitExprRel profile rules defs shadowed (locValue e)
        visitExprRel profile rules defs shadowed (locValue p)
        traverse_ (visitExprRel profile rules defs shadowed . locValue) mEsc
    AST.ExprTuple xs -> traverse_ (visitExprRel profile rules defs shadowed . locValue) xs
    AST.ExprArray xs -> traverse_ (visitExprRel profile rules defs shadowed . locValue) xs
    AST.ExprSpecialFunc sf -> do
        traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.specialFuncExprs sf)
        traverse_ (visitOrderRel profile rules defs shadowed . locValue) (AST.specialFuncOrderBy sf)
        traverse_ (visitExprRel profile rules defs shadowed . locValue) (AST.specialFuncFilter sf)
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- Phase 2: CTEs (q0, q1, ...)
-- ---------------------------------------------------------------------------

planCTEs :: IdentifierRules -> Set Text -> [AST.Statement] -> [AnonymizeBundle]
planCTEs rules usedNames stmts =
    buildIdBundles AnonCTE "q" usedNames entries
    where
        entries = Map.toAscList (execState (traverse_ (collectCteStmt rules Map.empty) stmts) Map.empty)

collectCteStmt ::
    IdentifierRules -> Map Text Text -> AST.Statement -> State (Map Text [Located AST.NamePart]) ()
collectCteStmt rules env = \case
    AST.StatementQuery q -> collectCteQuery rules env (locValue q)
    AST.StatementInsert (L _ ins) -> do
        env' <- maybe (pure env) (collectCteWith rules env . locValue) (AST.insertWith ins)
        case AST.insertSource ins of
            AST.InsertQuery q -> collectCteQuery rules env' (locValue q)
            _ -> pure ()
    AST.StatementUpdate (L _ upd) -> do
        env' <- maybe (pure env) (collectCteWith rules env . locValue) (AST.updateWith upd)
        traverse_ (collectCteFrom rules env') (AST.updateFrom upd)
    AST.StatementDelete (L _ del) -> do
        env' <- maybe (pure env) (collectCteWith rules env . locValue) (AST.deleteWith del)
        traverse_ (collectCteFrom rules env') (AST.deleteUsing del)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> traverse_ (collectCteQuery rules env . locValue) (AST.createTableAs ct)
        AST.CreateViewObject cv -> case AST.createViewBody cv of
            AST.ViewBodyQuery q -> collectCteQuery rules env (locValue q)
            AST.ViewBodyOpaque _ -> pure ()
        _ -> pure ()
    _ -> pure ()

collectCteWith ::
    IdentifierRules ->
    Map Text Text ->
    AST.WithClause ->
    State (Map Text [Located AST.NamePart]) (Map Text Text)
collectCteWith rules outerEnv wc = do
    let cteDefs =
            [ (foldPart rules IdentRelation np, lp)
            | L _ c <- AST.withCtes wc
            , let lp@(L _ np) = AST.cteName c
            ]
        -- Give each CTE a unique scope key so same-named CTEs in different queries stay isolated.
        addOne (!envAcc, !n) (rawKey, lp@(L sp _)) =
            let scopeKey = rawKey <> "@" <> T.pack (show (spanStart sp)) <> "#" <> T.pack (show n)
             in (Map.insert rawKey scopeKey envAcc, n + 1, (scopeKey, lp))
    let goEnv _ [] acc = acc
        goEnv !e (d : ds) (m, defs) =
            let (m', n', defInfo) = addOne (m, e) d
             in goEnv n' ds (m', defInfo : defs)
        (innerEnv, revDefs) = goEnv (0 :: Int) cteDefs (outerEnv, [])
        defsOrdered = reverse revDefs
    forM_ defsOrdered \(sk, lp) ->
        modify' (addReplacement sk lp)
    let bodyEnv = if AST.withRecursive wc then innerEnv else outerEnv
    forM_ (AST.withCtes wc) \(L _ c) -> case locValue (AST.cteBody c) of
        AST.CteQuery q -> collectCteQuery rules bodyEnv (locValue q)
        AST.CteStatement st -> collectCteStmt rules bodyEnv (locValue st)
    pure innerEnv

collectCteQuery ::
    IdentifierRules -> Map Text Text -> AST.Query -> State (Map Text [Located AST.NamePart]) ()
collectCteQuery rules env q = do
    env' <- maybe (pure env) (collectCteWith rules env . locValue) (AST.queryWith q)
    collectCteBody rules env' (locValue (AST.queryBody q))

collectCteBody ::
    IdentifierRules -> Map Text Text -> AST.QueryBody -> State (Map Text [Located AST.NamePart]) ()
collectCteBody rules env = \case
    AST.QueryBodySelect sc -> traverse_ (collectCteFrom rules env) (AST.selectFrom sc)
    AST.QueryBodyFrom sc -> traverse_ (collectCteFrom rules env) (AST.selectFrom sc)
    AST.QueryBodySet _ _ l r -> collectCteBody rules env (locValue l) >> collectCteBody rules env (locValue r)
    AST.QueryBodyTable name _ -> recordCteRef rules env (locValue name)
    AST.QueryBodyParen q -> collectCteQuery rules env (locValue q)
    _ -> pure ()

collectCteFrom ::
    IdentifierRules -> Map Text Text -> AST.FromClause -> State (Map Text [Located AST.NamePart]) ()
collectCteFrom rules env (AST.FromClause refs) = traverse_ (collectCteRef rules env . locValue) refs

collectCteRef ::
    IdentifierRules -> Map Text Text -> AST.TableRef -> State (Map Text [Located AST.NamePart]) ()
collectCteRef rules env tr = do
    case locValue (AST.tableRefSource tr) of
        AST.TableSourceName name -> recordCteRef rules env (locValue name)
        AST.TableSourceSubquery q -> collectCteQuery rules env (locValue q)
        AST.TableSourceParens fc -> collectCteFrom rules env fc
        AST.TableSourceLateral inner -> case locValue inner of
            AST.TableSourceSubquery q -> collectCteQuery rules env (locValue q)
            _ -> pure ()
        _ -> pure ()
    forM_ (AST.tableRefJoins tr) \(L _ jc) -> case AST.joinTarget jc of
        AST.JoinTargetTable rhs -> collectCteRef rules env (locValue rhs)
        AST.JoinTargetArray _ -> pure ()

recordCteRef ::
    IdentifierRules -> Map Text Text -> AST.Name -> State (Map Text [Located AST.NamePart]) ()
recordCteRef rules env (AST.Name [lp@(L _ np)]) =
    forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
        modify' (addReplacement sk lp)
recordCteRef _ _ _ = pure ()

-- ---------------------------------------------------------------------------
-- Phase 3: Local table/subquery aliases (a0, a1, ...)
-- ---------------------------------------------------------------------------

planAliases :: IdentifierRules -> Set Text -> [AST.Statement] -> [AnonymizeBundle]
planAliases rules usedNames stmts =
    buildIdBundles AnonAlias "a" usedNames entries
    where
        entries = Map.toAscList (execState (traverse_ (collectAliasStmt rules Map.empty) stmts) Map.empty)

collectAliasStmt ::
    IdentifierRules -> Map Text Text -> AST.Statement -> State (Map Text [Located AST.NamePart]) ()
collectAliasStmt rules env = \case
    AST.StatementQuery q -> collectAliasQuery rules env (locValue q)
    AST.StatementInsert (L _ ins) -> case AST.insertSource ins of
        AST.InsertQuery q -> collectAliasQuery rules env (locValue q)
        _ -> pure ()
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> traverse_ (collectAliasQuery rules env . locValue) (AST.createTableAs ct)
        AST.CreateViewObject cv -> case AST.createViewBody cv of
            AST.ViewBodyQuery q -> collectAliasQuery rules env (locValue q)
            AST.ViewBodyOpaque _ -> pure ()
        _ -> pure ()
    AST.StatementUpdate (L _ upd) -> do
        let tEnv = collectDirectFromAliasDefs rules env (AST.updateTargets upd)
            fEnv = maybe tEnv (collectDirectFromAliasDefs rules tEnv) (AST.updateFrom upd)
        registerAliasFrom rules tEnv (AST.updateTargets upd)
        traverse_ (registerAliasFrom rules fEnv) (AST.updateFrom upd)
        traverse_
            (collectAliasExpr rules fEnv . locValue . AST.assignValue . locValue)
            (AST.updateAssignments upd)
        traverse_ (collectAliasExpr rules fEnv . locValue) (AST.dmlFilterExpressions (AST.updateFilter upd))
    AST.StatementDelete (L _ del) -> do
        let dEnv = case AST.deleteAlias del of
                Just (L _ al) ->
                    let L sp np = AST.aliasName al
                        k = foldPart rules IdentRelation np
                        sk = k <> "@" <> T.pack (show (spanStart sp))
                     in Map.insert k sk env
                Nothing -> env
        forM_ (AST.deleteAlias del) \(L _ al) ->
            let lp@(L _ np) = AST.aliasName al
             in forM_ (Map.lookup (foldPart rules IdentRelation np) dEnv) \sk ->
                    modify' (addReplacement sk lp)
        let uEnv = maybe dEnv (collectDirectFromAliasDefs rules dEnv) (AST.deleteUsing del)
        traverse_ (registerAliasFrom rules uEnv) (AST.deleteUsing del)
        traverse_ (collectAliasExpr rules uEnv . locValue) (AST.dmlFilterExpressions (AST.deleteFilter del))
    _ -> pure ()

collectDirectFromAliasDefs :: IdentifierRules -> Map Text Text -> AST.FromClause -> Map Text Text
collectDirectFromAliasDefs rules env (AST.FromClause refs) =
    foldl' addRef env refs
    where
        addRef acc (L _ tr) =
            let acc1 = case AST.tableRefAlias tr of
                    Just (L _ al) ->
                        let L sp np = AST.aliasName al
                            k = foldPart rules IdentRelation np
                            sk = k <> "@" <> T.pack (show (spanStart sp))
                         in Map.insert k sk acc
                    Nothing -> acc
             in foldl' addJoin acc1 (AST.tableRefJoins tr)
        addJoin acc (L _ jc) = case AST.joinTarget jc of
            AST.JoinTargetTable rhs -> addRef acc rhs
            AST.JoinTargetArray _ -> acc

registerAliasFrom ::
    IdentifierRules -> Map Text Text -> AST.FromClause -> State (Map Text [Located AST.NamePart]) ()
registerAliasFrom rules env (AST.FromClause refs) =
    traverse_ (registerRef . locValue) refs
    where
        registerRef tr = do
            forM_ (AST.tableRefAlias tr) \(L _ al) ->
                let lp@(L _ np) = AST.aliasName al
                 in forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
                        modify' (addReplacement sk lp)
            case locValue (AST.tableRefSource tr) of
                AST.TableSourceSubquery q -> collectAliasQuery rules env (locValue q)
                AST.TableSourceParens fc -> registerAliasFrom rules env fc
                _ -> pure ()
            forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
                case AST.joinTarget jc of
                    AST.JoinTargetTable rhs -> registerRef (locValue rhs)
                    AST.JoinTargetArray _ -> pure ()
                case AST.joinConstraint jc of
                    Just (AST.JoinOn e) -> collectAliasExpr rules env (locValue e)
                    _ -> pure ()

collectAliasQuery ::
    IdentifierRules -> Map Text Text -> AST.Query -> State (Map Text [Located AST.NamePart]) ()
collectAliasQuery rules env q = do
    forM_ (AST.queryWith q) \(L _ wc) ->
        forM_ (AST.withCtes wc) (visitCte . locValue)
    let tailEnv = case locValue (AST.queryBody q) of
            AST.QueryBodySelect sc ->
                maybe env (collectDirectFromAliasDefs rules env) (AST.selectFrom sc)
            AST.QueryBodyFrom sc ->
                maybe env (collectDirectFromAliasDefs rules env) (AST.selectFrom sc)
            _ -> env
    collectAliasBody rules env (locValue (AST.queryBody q))
    traverse_ (collectAliasExpr rules tailEnv . locValue) (AST.queryOrderExpressions q)
    where
        visitCte c = case locValue (AST.cteBody c) of
            AST.CteQuery cq -> collectAliasQuery rules env (locValue cq)
            AST.CteStatement st -> collectAliasStmt rules env (locValue st)

collectAliasBody ::
    IdentifierRules -> Map Text Text -> AST.QueryBody -> State (Map Text [Located AST.NamePart]) ()
collectAliasBody rules env = \case
    AST.QueryBodySelect sc -> collectAliasSelect rules env sc
    AST.QueryBodyFrom sc -> collectAliasSelect rules env sc
    AST.QueryBodySet _ _ l r ->
        collectAliasBody rules env (locValue l) >> collectAliasBody rules env (locValue r)
    AST.QueryBodyParen q -> collectAliasQuery rules env (locValue q)
    _ -> pure ()

collectAliasSelect ::
    IdentifierRules -> Map Text Text -> AST.SelectCore -> State (Map Text [Located AST.NamePart]) ()
collectAliasSelect rules env sc = do
    let localEnv = maybe env (collectDirectFromAliasDefs rules env) (AST.selectFrom sc)
    traverse_ (registerAliasFrom rules localEnv) (AST.selectFrom sc)
    traverse_
        (collectAliasExpr rules localEnv . locValue . AST.selectItemExpr . locValue)
        (AST.selectItems sc)
    traverse_ (collectAliasExpr rules localEnv . locValue) (AST.selectWhere sc)
    traverse_ (collectAliasExpr rules localEnv . locValue . locValue) (AST.selectPrewhere sc)
    traverse_ (collectAliasGroup rules localEnv . locValue) (AST.selectGroupBy sc)
    traverse_ (collectAliasExpr rules localEnv . locValue) (AST.selectHaving sc)
    traverse_ (collectAliasExpr rules localEnv . locValue . locValue) (AST.selectQualify sc)

collectAliasGroup ::
    IdentifierRules -> Map Text Text -> AST.GroupByItem -> State (Map Text [Located AST.NamePart]) ()
collectAliasGroup rules env = \case
    AST.GroupByExpr e -> collectAliasExpr rules env (locValue e)
    AST.GroupByDirected e _ -> collectAliasExpr rules env (locValue e)
    AST.GroupByParens xs -> traverse_ (collectAliasGroup rules env . locValue) xs
    AST.GroupByGroupingSets xs -> traverse_ (collectAliasGroup rules env . locValue) xs
    AST.GroupByRollup xs -> traverse_ (collectAliasGroup rules env . locValue) xs
    AST.GroupByCube xs -> traverse_ (collectAliasGroup rules env . locValue) xs

collectAliasExpr ::
    IdentifierRules -> Map Text Text -> AST.Expr -> State (Map Text [Located AST.NamePart]) ()
collectAliasExpr rules env = \case
    AST.ExprColumn (L _ (AST.Name (lp@(L _ np) : _ : _))) ->
        forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
            modify' (addReplacement sk lp)
    AST.ExprQualifiedStar (L _ (AST.Name [lp@(L _ np)])) ->
        forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
            modify' (addReplacement sk lp)
    AST.ExprSubquery q -> collectAliasQuery rules env (locValue q)
    AST.ExprExists q -> collectAliasQuery rules env (locValue q)
    AST.ExprInSubquery _ _ e q -> do
        collectAliasExpr rules env (locValue e)
        collectAliasQuery rules env (locValue q)
    AST.ExprBinary _ l r -> collectAliasExpr rules env (locValue l) >> collectAliasExpr rules env (locValue r)
    AST.ExprUnary _ e -> collectAliasExpr rules env (locValue e)
    AST.ExprParen e -> collectAliasExpr rules env (locValue e)
    AST.ExprCall (L _ fc) -> do
        traverse_ (collectFuncArgAlias rules env . locValue) (AST.functionArgs fc)
        traverse_ (collectAliasExpr rules env . locValue) (AST.functionFilter fc)
    AST.ExprCase ce -> do
        traverse_ (collectAliasExpr rules env . locValue) (AST.caseOperand ce)
        forM_ (AST.caseWhens ce) \(w, t) ->
            collectAliasExpr rules env (locValue w) >> collectAliasExpr rules env (locValue t)
        traverse_ (collectAliasExpr rules env . locValue) (AST.caseElse ce)
    AST.ExprBetween _ e lo hi ->
        collectAliasExpr rules env (locValue e)
            >> collectAliasExpr rules env (locValue lo)
            >> collectAliasExpr rules env (locValue hi)
    AST.ExprInList _ e xs ->
        collectAliasExpr rules env (locValue e)
            >> traverse_ (collectAliasExpr rules env . locValue) xs
    AST.ExprIsNull _ e -> collectAliasExpr rules env (locValue e)
    AST.ExprIsTrue _ e -> collectAliasExpr rules env (locValue e)
    AST.ExprIsFalse _ e -> collectAliasExpr rules env (locValue e)
    AST.ExprIsUnknown _ e -> collectAliasExpr rules env (locValue e)
    AST.ExprLike _ _ e p mEsc -> do
        collectAliasExpr rules env (locValue e)
        collectAliasExpr rules env (locValue p)
        traverse_ (collectAliasExpr rules env . locValue) mEsc
    AST.ExprTuple xs -> traverse_ (collectAliasExpr rules env . locValue) xs
    AST.ExprArray xs -> traverse_ (collectAliasExpr rules env . locValue) xs
    AST.ExprCast _ e _ -> collectAliasExpr rules env (locValue e)
    _ -> pure ()

collectFuncArgAlias ::
    IdentifierRules -> Map Text Text -> AST.FunctionArg -> State (Map Text [Located AST.NamePart]) ()
collectFuncArgAlias rules env = \case
    AST.FunctionArgExpr e -> collectAliasExpr rules env (locValue e)
    AST.FunctionArgNamed _ e -> collectAliasExpr rules env (locValue e)
    AST.FunctionArgVariadic e -> collectAliasExpr rules env (locValue e)
    AST.FunctionArgNulls e _ -> collectAliasExpr rules env (locValue e)
    AST.FunctionArgStar -> pure ()

-- ---------------------------------------------------------------------------
-- Phase 4: Unambiguously owned user-table columns (c0, c1, ...)
-- ---------------------------------------------------------------------------

data ColCollect = ColCollect
    { ccDefs :: !(Map Text (Set Text))
    , ccOrder :: ![Text]
    , ccBlocked :: !(Set Text)
    , ccRefs :: !(Map Text [Located AST.NamePart])
    }

planColumns ::
    DialectProfile -> IdentifierRules -> Set Text -> [AST.Statement] -> [AnonymizeBundle]
planColumns profile rules usedNames stmts =
    buildIdBundles AnonColumn "c" usedNames eligible
    where
        initState = ColCollect Map.empty [] Set.empty Map.empty
        collected = execState (traverse_ (collectColDef rules) stmts) initState
        uniqueCols =
            Set.fromList
                [ colKey
                | (colKey, owners) <- Map.toList (ccDefs collected)
                , Set.size owners == 1
                , not (Set.member colKey (ccBlocked collected))
                , not (isDialectNiladicBuiltin (dialectGrammar profile) (TE.encodeUtf8 (T.toUpper colKey)))
                ]
        finalState = execState (traverse_ (collectColRefs rules uniqueCols) stmts) collected
        eligible =
            [ (colKey, sites)
            | colKey <- ccOrder collected
            , Set.member colKey uniqueCols
            , Just sites <- [Map.lookup colKey (ccRefs finalState)]
            , not (null sites)
            ]

collectColDef :: IdentifierRules -> AST.Statement -> State ColCollect ()
collectColDef rules = \case
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct ->
            let skip =
                    isJust (AST.createTableAs ct)
                        || isJust (AST.createTablePartitionOf ct)
                        || isJust (AST.createTableStructureSource ct)
                        || any (isLike . locValue) (AST.createTableElements ct)
                tblKey =
                    maybe
                        ""
                        (foldPart rules IdentRelation . locValue . fst)
                        (targetNamePart (locValue (AST.createTableName ct)))
             in forM_ (AST.createTableElements ct) \(L _ elemNode) -> case elemNode of
                    AST.TableElementColumn (L _ cd) ->
                        let lp@(L _ np) = AST.columnName cd
                            ck = foldPart rules IdentColumn np
                         in if skip
                                then modify' \s -> s {ccBlocked = Set.insert ck (ccBlocked s)}
                                else modify' \s ->
                                    let owners = Map.findWithDefault Set.empty ck (ccDefs s)
                                        seen = Map.member ck (ccDefs s)
                                     in s
                                            { ccDefs = Map.insert ck (Set.insert tblKey owners) (ccDefs s)
                                            , ccOrder = if seen then ccOrder s else ccOrder s ++ [ck]
                                            , ccRefs = addReplacement ck lp (ccRefs s)
                                            }
                    _ -> pure ()
        _ -> pure ()
    AST.StatementQuery q -> blockAliasesQuery rules (locValue q)
    _ -> pure ()
    where
        isLike (AST.TableElementConstraint (L _ AST.TableConstraintLike {})) = True
        isLike _ = False

blockAliasesQuery :: IdentifierRules -> AST.Query -> State ColCollect ()
blockAliasesQuery rules q = case locValue (AST.queryBody q) of
    AST.QueryBodySelect sc ->
        forM_ (AST.selectItems sc) \(L _ item) ->
            forM_ (AST.selectItemAlias item) \(L _ al) ->
                let k = foldPart rules IdentColumn (locValue (AST.aliasName al))
                 in modify' \s -> s {ccBlocked = Set.insert k (ccBlocked s)}
    AST.QueryBodySet _ _ l r -> do
        blockAliasesBody (locValue l)
        blockAliasesBody (locValue r)
    _ -> pure ()
    where
        blockAliasesBody (AST.QueryBodySelect sc) =
            forM_ (AST.selectItems sc) \(L _ item) ->
                forM_ (AST.selectItemAlias item) \(L _ al) ->
                    let k = foldPart rules IdentColumn (locValue (AST.aliasName al))
                     in modify' \s -> s {ccBlocked = Set.insert k (ccBlocked s)}
        blockAliasesBody _ = pure ()

recordColRef :: IdentifierRules -> Set Text -> Located AST.NamePart -> State ColCollect ()
recordColRef rules allowed lp@(L _ np) =
    let ck = foldPart rules IdentColumn np
     in when (Set.member ck allowed) $
            modify' \s -> s {ccRefs = addReplacement ck lp (ccRefs s)}

collectColRefs :: IdentifierRules -> Set Text -> AST.Statement -> State ColCollect ()
collectColRefs rules allowed = \case
    AST.StatementQuery q -> colQuery rules allowed (locValue q)
    AST.StatementInsert (L _ ins) -> do
        traverse_ (recordColRef rules allowed) (AST.insertColumns ins)
        case AST.insertSource ins of
            AST.InsertValues _ rows -> traverse_ (traverse_ (colExpr rules allowed . locValue)) rows
            AST.InsertSet assigns -> traverse_ (colAssign rules allowed . locValue) assigns
            AST.InsertQuery q -> colQuery rules allowed (locValue q)
            _ -> pure ()
        traverse_ (colOnConflict rules allowed . locValue) (AST.insertOnConflict ins)
        traverse_ (traverse_ (colAssign rules allowed . locValue)) (AST.insertOnDuplicate ins)
        traverse_
            (colExpr rules allowed . locValue . AST.selectItemExpr . locValue)
            (AST.insertReturning ins)
    AST.StatementUpdate (L _ upd) -> do
        traverse_ (colAssign rules allowed . locValue) (AST.updateAssignments upd)
        traverse_ (colExpr rules allowed . locValue) (AST.dmlFilterExpressions (AST.updateFilter upd))
        traverse_ (colExpr rules allowed . locValue . AST.orderExpr . locValue) (AST.updateOrderBy upd)
        traverse_
            (colExpr rules allowed . locValue . AST.selectItemExpr . locValue)
            (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> do
        traverse_ (colExpr rules allowed . locValue) (AST.dmlFilterExpressions (AST.deleteFilter del))
        traverse_ (colExpr rules allowed . locValue . AST.orderExpr . locValue) (AST.deleteOrderBy del)
        traverse_
            (colExpr rules allowed . locValue . AST.selectItemExpr . locValue)
            (AST.deleteReturning del)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> forM_ (AST.createTableElements ct) \(L _ el) -> case el of
            AST.TableElementColumn (L _ cd) ->
                forM_ (AST.columnConstraints cd) \(L _ cc) -> colConstraint rules allowed cc
            AST.TableElementConstraint (L _ tc) -> colTableConstraint rules allowed tc
            _ -> pure ()
        AST.CreateIndexObject ci -> do
            traverse_ (colExpr rules allowed . locValue . AST.indexKeyExpr . locValue) (AST.createIndexKeys ci)
            traverse_ (recordColRef rules allowed) (AST.createIndexIncludes ci)
            traverse_ (colExpr rules allowed . locValue) (AST.createIndexWhere ci)
        AST.CreateViewObject cv -> case AST.createViewBody cv of
            AST.ViewBodyQuery q -> colQuery rules allowed (locValue q)
            AST.ViewBodyOpaque _ -> pure ()
        AST.CreateTriggerObject tr -> do
            forM_ (AST.createTriggerEvents tr) \(L _ ev) -> case ev of
                AST.CreateTriggerUpdateOf cols -> traverse_ (recordColRef rules allowed) cols
                _ -> pure ()
            traverse_ (colExpr rules allowed . locValue) (AST.createTriggerWhen tr)
        _ -> pure ()
    AST.StatementAlter (L _ al) -> forM_ (AST.alterActions al) \(L _ act) -> case act of
        AST.AlterDropColumn _ col _ -> recordColRef rules allowed col
        AST.AlterRenameColumn oldCol _ -> recordColRef rules allowed oldCol
        AST.AlterAlterColumn col _ -> recordColRef rules allowed col
        AST.AlterAddConstraint _ (L _ tc) -> colTableConstraint rules allowed tc
        _ -> pure ()
    _ -> pure ()

colConstraint :: IdentifierRules -> Set Text -> AST.ColumnConstraint -> State ColCollect ()
colConstraint rules allowed = \case
    AST.ColumnConstraintNamed _ inner -> colConstraint rules allowed inner
    AST.ColumnConstraintDefault e -> colExpr rules allowed (locValue e)
    AST.ColumnConstraintCheck e -> colExpr rules allowed (locValue e)
    AST.ColumnConstraintReferences (L _ fk) -> traverse_ (recordColRef rules allowed) (AST.foreignKeyColumns fk)
    AST.ColumnConstraintGenerated _ e -> colExpr rules allowed (locValue e)
    AST.ColumnConstraintOnConflict inner _ -> colConstraint rules allowed inner
    _ -> pure ()

colTableConstraint :: IdentifierRules -> Set Text -> AST.TableConstraint -> State ColCollect ()
colTableConstraint rules allowed = \case
    AST.TableConstraintPrimaryKey _ keys ->
        traverse_ (colExpr rules allowed . locValue . AST.indexKeyExpr . locValue) keys
    AST.TableConstraintUnique _ keys ->
        traverse_ (colExpr rules allowed . locValue . AST.indexKeyExpr . locValue) keys
    AST.TableConstraintIndex _ keys ->
        traverse_ (colExpr rules allowed . locValue . AST.indexKeyExpr . locValue) keys
    AST.TableConstraintForeignKey _ cols (L _ fk) -> do
        traverse_ (recordColRef rules allowed) cols
        traverse_ (recordColRef rules allowed) (AST.foreignKeyColumns fk)
    AST.TableConstraintCheck _ e -> colExpr rules allowed (locValue e)
    _ -> pure ()

colOnConflict :: IdentifierRules -> Set Text -> AST.OnConflictClause -> State ColCollect ()
colOnConflict rules allowed oc = do
    traverse_ (colExpr rules allowed . locValue . AST.indexKeyExpr . locValue) (AST.onConflictKeys oc)
    traverse_ (colExpr rules allowed . locValue) (AST.onConflictWhere oc)
    case AST.onConflictAction oc of
        AST.OnConflictDoNothing -> pure ()
        AST.OnConflictDoUpdate assigns mWhere -> do
            traverse_ (colAssign rules allowed . locValue) assigns
            traverse_ (colExpr rules allowed . locValue) mWhere

colAssign :: IdentifierRules -> Set Text -> AST.Assignment -> State ColCollect ()
colAssign rules allowed a = do
    forM_ (AST.assignmentTargetNames a) \(L _ (AST.Name parts)) ->
        case reverse parts of
            lp : _ -> recordColRef rules allowed lp
            [] -> pure ()
    traverse_ (colExpr rules allowed . locValue) (AST.assignmentTargetExpressions a)
    colExpr rules allowed (locValue (AST.assignValue a))

colQuery :: IdentifierRules -> Set Text -> AST.Query -> State ColCollect ()
colQuery rules allowed q = do
    forM_ (AST.queryWith q) \(L _ wc) ->
        forM_ (AST.withCtes wc) \(L _ c) -> case locValue (AST.cteBody c) of
            AST.CteQuery cq -> colQuery rules allowed (locValue cq)
            AST.CteStatement st -> collectColRefs rules allowed (locValue st)
    colBody rules allowed (locValue (AST.queryBody q))
    traverse_ (colExpr rules allowed . locValue) (AST.queryOrderExpressions q)

colBody :: IdentifierRules -> Set Text -> AST.QueryBody -> State ColCollect ()
colBody rules allowed = \case
    AST.QueryBodySelect sc -> colSelect rules allowed sc
    AST.QueryBodyFrom sc -> colSelect rules allowed sc
    AST.QueryBodySet _ _ l r -> colBody rules allowed (locValue l) >> colBody rules allowed (locValue r)
    AST.QueryBodyValues rows -> traverse_ (traverse_ (colExpr rules allowed . locValue)) rows
    AST.QueryBodyParen q -> colQuery rules allowed (locValue q)
    _ -> pure ()

colSelect :: IdentifierRules -> Set Text -> AST.SelectCore -> State ColCollect ()
colSelect rules allowed sc = do
    traverse_ (colFrom rules allowed) (AST.selectFrom sc)
    traverse_ (colExpr rules allowed . locValue . AST.selectItemExpr . locValue) (AST.selectItems sc)
    traverse_ (colExpr rules allowed . locValue) (AST.selectWhere sc)
    traverse_ (colExpr rules allowed . locValue . locValue) (AST.selectPrewhere sc)
    traverse_ (colGroup rules allowed . locValue) (AST.selectGroupBy sc)
    traverse_ (colExpr rules allowed . locValue) (AST.selectHaving sc)
    traverse_ (colExpr rules allowed . locValue . locValue) (AST.selectQualify sc)

colFrom :: IdentifierRules -> Set Text -> AST.FromClause -> State ColCollect ()
colFrom rules allowed (AST.FromClause refs) = traverse_ (colRef rules allowed . locValue) refs

colRef :: IdentifierRules -> Set Text -> AST.TableRef -> State ColCollect ()
colRef rules allowed tr = do
    case locValue (AST.tableRefSource tr) of
        AST.TableSourceSubquery q -> colQuery rules allowed (locValue q)
        AST.TableSourceParens fc -> colFrom rules allowed fc
        AST.TableSourceFunction fc -> colFunc rules allowed (locValue fc)
        _ -> pure ()
    forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
        case AST.joinTarget jc of
            AST.JoinTargetTable rhs -> colRef rules allowed (locValue rhs)
            AST.JoinTargetArray _ -> pure ()
        case AST.joinConstraint jc of
            Just (AST.JoinOn e) -> colExpr rules allowed (locValue e)
            Just (AST.JoinUsing cols) -> traverse_ (recordColRef rules allowed) cols
            Nothing -> pure ()

colGroup :: IdentifierRules -> Set Text -> AST.GroupByItem -> State ColCollect ()
colGroup rules allowed = \case
    AST.GroupByExpr e -> colExpr rules allowed (locValue e)
    AST.GroupByDirected e _ -> colExpr rules allowed (locValue e)
    AST.GroupByParens items -> traverse_ (colGroup rules allowed . locValue) items
    AST.GroupByGroupingSets items -> traverse_ (colGroup rules allowed . locValue) items
    AST.GroupByRollup items -> traverse_ (colGroup rules allowed . locValue) items
    AST.GroupByCube items -> traverse_ (colGroup rules allowed . locValue) items

colFunc :: IdentifierRules -> Set Text -> AST.FunctionCall -> State ColCollect ()
colFunc rules allowed fc = do
    traverse_ (colFuncArg rules allowed . locValue) (AST.functionArgs fc)
    traverse_ (colExpr rules allowed . locValue . AST.orderExpr . locValue) (AST.functionOrderBy fc)
    traverse_ (colExpr rules allowed . locValue) (AST.functionFilter fc)

colFuncArg :: IdentifierRules -> Set Text -> AST.FunctionArg -> State ColCollect ()
colFuncArg rules allowed = \case
    AST.FunctionArgExpr e -> colExpr rules allowed (locValue e)
    AST.FunctionArgNamed _ e -> colExpr rules allowed (locValue e)
    AST.FunctionArgVariadic e -> colExpr rules allowed (locValue e)
    AST.FunctionArgNulls e _ -> colExpr rules allowed (locValue e)
    AST.FunctionArgStar -> pure ()

colExpr :: IdentifierRules -> Set Text -> AST.Expr -> State ColCollect ()
colExpr rules allowed = \case
    AST.ExprColumn (L _ (AST.Name parts)) -> case reverse parts of
        lp : _ -> recordColRef rules allowed lp
        [] -> pure ()
    AST.ExprSubquery q -> colQuery rules allowed (locValue q)
    AST.ExprExists q -> colQuery rules allowed (locValue q)
    AST.ExprInSubquery _ _ e q -> colExpr rules allowed (locValue e) >> colQuery rules allowed (locValue q)
    AST.ExprBinary _ l r -> colExpr rules allowed (locValue l) >> colExpr rules allowed (locValue r)
    AST.ExprUnary _ e -> colExpr rules allowed (locValue e)
    AST.ExprParen e -> colExpr rules allowed (locValue e)
    AST.ExprCast _ e _ -> colExpr rules allowed (locValue e)
    AST.ExprCall fc -> colFunc rules allowed (locValue fc)
    AST.ExprCase ce -> do
        traverse_ (colExpr rules allowed . locValue) (AST.caseOperand ce)
        forM_ (AST.caseWhens ce) \(w, t) -> colExpr rules allowed (locValue w) >> colExpr rules allowed (locValue t)
        traverse_ (colExpr rules allowed . locValue) (AST.caseElse ce)
    AST.ExprBetween _ e lo hi ->
        colExpr rules allowed (locValue e)
            >> colExpr rules allowed (locValue lo)
            >> colExpr rules allowed (locValue hi)
    AST.ExprInList _ e xs -> colExpr rules allowed (locValue e) >> traverse_ (colExpr rules allowed . locValue) xs
    AST.ExprIsNull _ e -> colExpr rules allowed (locValue e)
    AST.ExprIsTrue _ e -> colExpr rules allowed (locValue e)
    AST.ExprIsFalse _ e -> colExpr rules allowed (locValue e)
    AST.ExprIsUnknown _ e -> colExpr rules allowed (locValue e)
    AST.ExprIsDistinct _ l r -> colExpr rules allowed (locValue l) >> colExpr rules allowed (locValue r)
    AST.ExprLike _ _ e p mEsc -> do
        colExpr rules allowed (locValue e)
        colExpr rules allowed (locValue p)
        traverse_ (colExpr rules allowed . locValue) mEsc
    AST.ExprTuple xs -> traverse_ (colExpr rules allowed . locValue) xs
    AST.ExprArray xs -> traverse_ (colExpr rules allowed . locValue) xs
    AST.ExprSpecialFunc sf -> do
        traverse_ (colExpr rules allowed . locValue) (AST.specialFuncExprs sf)
        traverse_ (colExpr rules allowed . locValue . AST.orderExpr . locValue) (AST.specialFuncOrderBy sf)
        traverse_ (colExpr rules allowed . locValue) (AST.specialFuncFilter sf)
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- Phases 5 & 6: Plain string and multi-digit integer literals
-- ---------------------------------------------------------------------------

data LitCollect = LitCollect
    { lcOrder :: ![ByteString]
    , lcSpans :: !(Map ByteString [ByteSpan])
    }

planStrings :: [AST.Statement] -> [AnonymizeBundle]
planStrings stmts =
    buildLitBundles AnonString "s" usedStrs ordered
    where
        collected = execState (traverse_ (collectLitStmt isAnonString) stmts) (LitCollect [] Map.empty)
        ordered = [(raw, spans) | raw <- lcOrder collected, Just spans <- [Map.lookup raw (lcSpans collected)]]
        usedStrs = Set.fromList (lcOrder collected)
        isAnonString lit =
            let raw = AST.literalRaw lit
             in AST.literalKind lit == LitString
                    && BS.length raw > 2
                    && BS.index raw 0 == 39
                    && BS.index raw (BS.length raw - 1) == 39
                    && raw /= "'0'"
                    && raw /= "'1'"
                    && not (isCanonicalString raw)

        buildLitBundles kind prefix used entries = third (foldl' step (used, 0 :: Int, []) entries)
            where
                third (_, _, c) = c
                step (!u, !n, !acc) (raw, spans) =
                    let (repl, u', n') = nextStr u n
                        reps = [SpanReplacement sp repl | sp <- Set.toList (Set.fromList spans)]
                     in (u', n', acc ++ [AnonymizeBundle kind (TE.decodeUtf8With lenientDecode raw) repl reps])
                nextStr u !n =
                    let cand = "'" <> TE.encodeUtf8 (prefix <> T.pack (show n)) <> "'"
                     in if Set.member cand u
                            then nextStr u (n + 1)
                            else (cand, Set.insert cand u, n + 1)

planNumbers :: Set ByteString -> [AST.Statement] -> [AnonymizeBundle]
planNumbers usedNums stmts =
    snd (foldl' step (usedNums, []) ordered)
    where
        collected = execState (traverse_ (collectLitStmt isAnonNum) stmts) (LitCollect [] Map.empty)
        ordered = [(raw, spans) | raw <- lcOrder collected, Just spans <- [Map.lookup raw (lcSpans collected)]]
        isAnonNum lit =
            AST.literalKind lit == LitNumber && isMultiDigitUnsigned (AST.literalRaw lit)
        step (!used, !acc) (raw, spans) =
            let (fresh, used') = allocFreshInt used
                reps = [SpanReplacement sp fresh | sp <- Set.toList (Set.fromList spans)]
             in (used', acc ++ [AnonymizeBundle AnonNumber (TE.decodeUtf8With lenientDecode raw) fresh reps])

recordLit :: (AST.Literal -> Bool) -> Located AST.Literal -> State LitCollect ()
recordLit predLit (L sp lit) =
    when (predLit lit) $ modify' \s ->
        let raw = AST.literalRaw lit
            seen = Map.member raw (lcSpans s)
         in s
                { lcOrder = if seen then lcOrder s else lcOrder s ++ [raw]
                , lcSpans = Map.insertWith (flip (++)) raw [sp] (lcSpans s)
                }

collectLitStmt :: (AST.Literal -> Bool) -> AST.Statement -> State LitCollect ()
collectLitStmt p = \case
    AST.StatementQuery q -> litQuery p (locValue q)
    AST.StatementInsert (L _ ins) -> do
        forM_ (AST.insertWith ins) \(L _ wc) ->
            forM_ (AST.withCtes wc) \(L _ c) -> case locValue (AST.cteBody c) of
                AST.CteQuery q -> litQuery p (locValue q)
                AST.CteStatement st -> collectLitStmt p (locValue st)
        case AST.insertSource ins of
            AST.InsertValues _ rows -> traverse_ (traverse_ (litExpr p)) rows
            AST.InsertSet assigns -> traverse_ (litExpr p . AST.assignValue . locValue) assigns
            AST.InsertQuery q -> litQuery p (locValue q)
            _ -> pure ()
        forM_ (AST.insertOnConflict ins) \(L _ oc) -> do
            traverse_ (litExpr p) (AST.onConflictWhere oc)
            case AST.onConflictAction oc of
                AST.OnConflictDoNothing -> pure ()
                AST.OnConflictDoUpdate assigns mw -> do
                    traverse_ (litExpr p . AST.assignValue . locValue) assigns
                    traverse_ (litExpr p) mw
        traverse_ (traverse_ (litExpr p . AST.assignValue . locValue)) (AST.insertOnDuplicate ins)
        traverse_ (litExpr p . AST.selectItemExpr . locValue) (AST.insertReturning ins)
    AST.StatementUpdate (L _ upd) -> do
        traverse_ (litExpr p . AST.assignValue . locValue) (AST.updateAssignments upd)
        traverse_ (litExpr p) (AST.dmlFilterExpressions (AST.updateFilter upd))
        traverse_ (litExpr p . AST.orderExpr . locValue) (AST.updateOrderBy upd)
        traverse_ (litExpr p . AST.selectItemExpr . locValue) (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> do
        traverse_ (litExpr p) (AST.dmlFilterExpressions (AST.deleteFilter del))
        traverse_ (litExpr p . AST.orderExpr . locValue) (AST.deleteOrderBy del)
        traverse_ (litExpr p . AST.selectItemExpr . locValue) (AST.deleteReturning del)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> do
            forM_ (AST.createTableElements ct) \(L _ el) -> case el of
                AST.TableElementColumn (L _ cd) ->
                    forM_ (AST.columnConstraints cd) \(L _ cc) -> litColConstraint p cc
                AST.TableElementConstraint (L _ tc) -> case tc of
                    AST.TableConstraintCheck _ e -> litExpr p e
                    _ -> pure ()
                _ -> pure ()
            traverse_ (litQuery p . locValue) (AST.createTableAs ct)
        AST.CreateViewObject cv -> case AST.createViewBody cv of
            AST.ViewBodyQuery q -> litQuery p (locValue q)
            AST.ViewBodyOpaque _ -> pure ()
        AST.CreateIndexObject ci -> traverse_ (litExpr p) (AST.createIndexWhere ci)
        _ -> pure ()
    _ -> pure ()

litColConstraint :: (AST.Literal -> Bool) -> AST.ColumnConstraint -> State LitCollect ()
litColConstraint p = \case
    AST.ColumnConstraintNamed _ inner -> litColConstraint p inner
    AST.ColumnConstraintDefault e -> litExpr p e
    AST.ColumnConstraintCheck e -> litExpr p e
    AST.ColumnConstraintGenerated _ e -> litExpr p e
    AST.ColumnConstraintOnConflict inner _ -> litColConstraint p inner
    _ -> pure ()

litQuery :: (AST.Literal -> Bool) -> AST.Query -> State LitCollect ()
litQuery p q = do
    forM_ (AST.queryWith q) \(L _ wc) ->
        forM_ (AST.withCtes wc) \(L _ c) -> case locValue (AST.cteBody c) of
            AST.CteQuery cq -> litQuery p (locValue cq)
            AST.CteStatement st -> collectLitStmt p (locValue st)
    litBody p (locValue (AST.queryBody q))
    traverse_ (litExpr p) (AST.queryOrderExpressions q)
    traverse_ (litExpr p) (AST.queryLimitExpressions q)

litBody :: (AST.Literal -> Bool) -> AST.QueryBody -> State LitCollect ()
litBody p = \case
    AST.QueryBodySelect sc -> litSelect p sc
    AST.QueryBodyFrom sc -> litSelect p sc
    AST.QueryBodySet _ _ l r -> litBody p (locValue l) >> litBody p (locValue r)
    AST.QueryBodyValues rows -> traverse_ (traverse_ (litExpr p)) rows
    AST.QueryBodyParen q -> litQuery p (locValue q)
    _ -> pure ()

litSelect :: (AST.Literal -> Bool) -> AST.SelectCore -> State LitCollect ()
litSelect p sc = do
    traverse_ (litFrom p) (AST.selectFrom sc)
    traverse_ (litExpr p . AST.selectItemExpr . locValue) (AST.selectItems sc)
    traverse_ (litExpr p) (AST.selectWhere sc)
    traverse_ (litExpr p . locValue) (AST.selectPrewhere sc)
    traverse_ (litGroup p . locValue) (AST.selectGroupBy sc)
    traverse_ (litExpr p) (AST.selectHaving sc)
    traverse_ (litExpr p . locValue) (AST.selectQualify sc)

litFrom :: (AST.Literal -> Bool) -> AST.FromClause -> State LitCollect ()
litFrom p (AST.FromClause refs) = traverse_ (litRef p . locValue) refs

litRef :: (AST.Literal -> Bool) -> AST.TableRef -> State LitCollect ()
litRef p tr = do
    case locValue (AST.tableRefSource tr) of
        AST.TableSourceSubquery q -> litQuery p (locValue q)
        AST.TableSourceParens fc -> litFrom p fc
        AST.TableSourceValues rows -> traverse_ (traverse_ (litExpr p)) rows
        AST.TableSourceFunction fc -> litFunc p (locValue fc)
        _ -> pure ()
    forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
        case AST.joinTarget jc of
            AST.JoinTargetTable rhs -> litRef p (locValue rhs)
            AST.JoinTargetArray _ -> pure ()
        case AST.joinConstraint jc of
            Just (AST.JoinOn e) -> litExpr p e
            _ -> pure ()

litGroup :: (AST.Literal -> Bool) -> AST.GroupByItem -> State LitCollect ()
litGroup p = \case
    AST.GroupByExpr e -> litExpr p e
    AST.GroupByDirected e _ -> litExpr p e
    AST.GroupByParens xs -> traverse_ (litGroup p . locValue) xs
    AST.GroupByGroupingSets xs -> traverse_ (litGroup p . locValue) xs
    AST.GroupByRollup xs -> traverse_ (litGroup p . locValue) xs
    AST.GroupByCube xs -> traverse_ (litGroup p . locValue) xs

litFunc :: (AST.Literal -> Bool) -> AST.FunctionCall -> State LitCollect ()
litFunc p fc = do
    traverse_ (litFuncArg p . locValue) (AST.functionParamArgs fc)
    traverse_ (litFuncArg p . locValue) (AST.functionArgs fc)
    traverse_ (litExpr p . AST.orderExpr . locValue) (AST.functionOrderBy fc)
    traverse_ (litExpr p) (AST.functionFilter fc)

litFuncArg :: (AST.Literal -> Bool) -> AST.FunctionArg -> State LitCollect ()
litFuncArg p = \case
    AST.FunctionArgExpr e -> litExpr p e
    AST.FunctionArgNamed _ e -> litExpr p e
    AST.FunctionArgVariadic e -> litExpr p e
    AST.FunctionArgNulls e _ -> litExpr p e
    AST.FunctionArgStar -> pure ()

litExpr :: (AST.Literal -> Bool) -> Located AST.Expr -> State LitCollect ()
litExpr p (L sp node) = case node of
    AST.ExprLiteral lit -> recordLit p (L sp lit)
    AST.ExprSubquery q -> litQuery p (locValue q)
    AST.ExprExists q -> litQuery p (locValue q)
    AST.ExprInSubquery _ _ e q -> litExpr p e >> litQuery p (locValue q)
    AST.ExprBinary _ l r -> litExpr p l >> litExpr p r
    AST.ExprUnary _ e -> litExpr p e
    AST.ExprParen e -> litExpr p e
    AST.ExprCast _ e _ -> litExpr p e
    AST.ExprCall fc -> litFunc p (locValue fc)
    AST.ExprCase ce -> do
        traverse_ (litExpr p) (AST.caseOperand ce)
        forM_ (AST.caseWhens ce) \(w, t) -> litExpr p w >> litExpr p t
        traverse_ (litExpr p) (AST.caseElse ce)
    AST.ExprBetween _ e lo hi -> litExpr p e >> litExpr p lo >> litExpr p hi
    AST.ExprInList _ e xs -> litExpr p e >> traverse_ (litExpr p) xs
    AST.ExprIsNull _ e -> litExpr p e
    AST.ExprIsTrue _ e -> litExpr p e
    AST.ExprIsFalse _ e -> litExpr p e
    AST.ExprIsUnknown _ e -> litExpr p e
    AST.ExprIsDistinct _ l r -> litExpr p l >> litExpr p r
    AST.ExprLike _ _ e pat mEsc -> litExpr p e >> litExpr p pat >> traverse_ (litExpr p) mEsc
    AST.ExprTuple xs -> traverse_ (litExpr p) xs
    AST.ExprArray xs -> traverse_ (litExpr p) xs
    AST.ExprSpecialFunc sf -> do
        traverse_ (litExpr p) (AST.specialFuncExprs sf)
        traverse_ (litExpr p . AST.orderExpr . locValue) (AST.specialFuncOrderBy sf)
        traverse_ (litExpr p) (AST.specialFuncFilter sf)
    _ -> pure ()

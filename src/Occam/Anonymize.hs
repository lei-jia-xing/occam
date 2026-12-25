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
import Data.Maybe (fromMaybe, isJust, mapMaybe)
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
    QuoteKind (QuoteUnicodeDouble),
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
import Occam.Parser.Types (SQLDialect (..), defaultServerConfig)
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
            let candidateReps = abReplacements bundle ++ acceptedReps
             in case applySpanReplacements sql candidateReps of
                    Nothing ->
                        tryIndividually
                            acceptedReps
                            curStats {anonBundlesRejected = anonBundlesRejected curStats + 1}
                            more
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
    case (parseScriptUnits profile sql, lexSQLStrict profile sql) of
        (Right units, Right toks)
            | all (isJust . eitherToMaybe . snd) units
            , not (hasOpaqueUnit units && kind <= AnonColumn)
            , not (kind <= AnonColumn && hasUnicodeEscapeIdent toks) ->
                let stmts = mapMaybe (fmap locValue . eitherToMaybe . snd) units
                 in case kind of
                        AnonRelation -> planRelations dialect profile rules (collectUsedFoldedNames rules toks) stmts
                        AnonCTE -> planCTEs rules (collectUsedFoldedNames rules toks) stmts
                        AnonAlias -> planAliases rules (collectUsedFoldedNames rules toks) stmts
                        AnonColumn -> planColumns dialect profile rules (collectUsedFoldedNames rules toks) stmts
                        AnonString -> planStrings (collectUsedStrings toks) stmts
                        AnonNumber -> planNumbers (collectUsedNumbers toks) stmts
        _ -> []
    where
        profile = dialectProfile dialect
        rules = identifierRulesFor dialect defaultServerConfig

eitherToMaybe :: Either e a -> Maybe a
eitherToMaybe = either (const Nothing) Just

hasUnicodeEscapeIdent :: V.Vector (Located Token) -> Bool
hasUnicodeEscapeIdent = V.any check
    where
        check (L _ (TokWord wt)) =
            wordQuote wt == Just QuoteUnicodeDouble && BS.elem 92 (wordRaw wt)
        check _ = False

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
            AST.StatementDo (L _ (AST.DoBlock _)) -> True
            AST.StatementExplain (L _ ex) -> stmtIsOpaque (locValue (AST.explainStatement ex))
            AST.StatementPrepare (L _ pr) -> case AST.prepareSource pr of
                AST.PrepareStatement st -> stmtIsOpaque (locValue st)
                AST.PrepareExpression _ -> False
            AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
                AST.CreateTriggerObject tr -> case AST.createTriggerAction tr of
                    AST.TriggerRawBody _ -> True
                    AST.TriggerInvoke {} -> False
                AST.CreateFunctionObject _ -> True
                AST.CreateProcedureObject _ -> True
                AST.CreateMacroObject _ -> True
                AST.CreateDictionaryObject _ -> True
                AST.CreateViewObject cv -> case AST.createViewBody cv of
                    AST.ViewBodyOpaque _ -> True
                    AST.ViewBodyQuery _ -> False
                AST.CreateRuleObject rl -> maybe False (stmtIsOpaque . locValue) (AST.createRuleAction rl)
                _ -> False
            _ -> False

collectUsedFoldedNames :: IdentifierRules -> V.Vector (Located Token) -> Set Text
collectUsedFoldedNames rules = V.foldl' step Set.empty
    where
        step acc (L _ tok)
            | isTriviaToken tok = acc
            | TokWord wt <- tok =
                let rawText = TE.decodeUtf8With lenientDecode (wordRaw wt)
                    np = AST.NamePart (wordRaw wt) (isJust (wordQuote wt))
                    folded = identText (foldIdentText rules IdentOther (isJust (wordQuote wt)) (unquoteNamePart np))
                 in Set.insert (T.toLower rawText) (Set.insert folded acc)
            | otherwise = acc

collectUsedStrings :: V.Vector (Located Token) -> Set ByteString
collectUsedStrings = V.foldl' step Set.empty
    where
        step acc (L _ (TokLiteral LitString raw)) = Set.insert raw acc
        step acc _ = acc

collectUsedNumbers :: V.Vector (Located Token) -> Set ByteString
collectUsedNumbers = V.foldl' step Set.empty
    where
        step acc (L _ (TokLiteral LitNumber raw))
            | isMultiDigitUnsigned raw = Set.insert raw acc
        step acc _ = acc

-- ---------------------------------------------------------------------------
-- Naming & quote-preservation helpers
-- ---------------------------------------------------------------------------

systemSchemasFor :: SQLDialect -> Set Text
systemSchemasFor = \case
    PostgreSQL -> Set.fromList ["pg_catalog", "pg_toast", "information_schema"]
    MySQL -> Set.fromList ["mysql", "performance_schema", "sys", "information_schema"]
    MariaDB -> Set.fromList ["mysql", "performance_schema", "sys", "information_schema"]
    ClickHouse -> Set.fromList ["system", "information_schema"]
    DuckDB -> Set.fromList ["pg_catalog", "information_schema"]
    SQLite -> Set.empty

systemRelationsFor :: SQLDialect -> Set Text
systemRelationsFor = \case
    SQLite ->
        Set.fromList
            [ "sqlite_master"
            , "sqlite_schema"
            , "sqlite_temp_master"
            , "sqlite_temp_schema"
            , "sqlite_sequence"
            ]
    MySQL -> Set.singleton "dual"
    MariaDB -> Set.singleton "dual"
    _ -> Set.empty

isSystemSchemaFor :: SQLDialect -> Text -> Bool
isSystemSchemaFor dialect folded =
    Set.member folded (systemSchemasFor dialect)
        || (dialect == PostgreSQL && T.isPrefixOf "pg_temp_" folded)

isSystemRelationFor :: SQLDialect -> Text -> Bool
isSystemRelationFor dialect folded = Set.member folded (systemRelationsFor dialect)

stripScopeKey :: Text -> Text
stripScopeKey = T.takeWhile (/= '@')

isCanonicalName :: Text -> Text -> Bool
isCanonicalName prefix t = case T.stripPrefix prefix t of
    Just rest -> not (T.null rest) && T.all isDigit rest
    Nothing -> False

isCanonicalString :: ByteString -> Bool
isCanonicalString raw = case BS.uncons raw of
    Just (39, afterOpen) -> case BS.unsnoc afterOpen of
        Just (inner, 39) -> case BS.uncons inner of
            Just (115, digits) -> not (BS.null digits) && BS.all isAsciiDigitByte digits
            _ -> False
        _ -> False
    _ -> False

isAsciiDigitByte :: (Integral a) => a -> Bool
isAsciiDigitByte w = w >= 48 && w <= 57

isMultiDigitUnsigned :: ByteString -> Bool
isMultiDigitUnsigned raw = case BS.uncons raw of
    Just (firstByte, rest) ->
        firstByte /= 48 && isAsciiDigitByte firstByte && not (BS.null rest) && BS.all isAsciiDigitByte rest
    Nothing -> False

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
    | BS.isPrefixOf "U&\"" raw || BS.isPrefixOf "u&\"" raw =
        case BS.unsnoc raw of
            Just (_, 34) -> Just (BS.take 3 raw <> fresh <> "\"")
            _ -> Nothing
    | otherwise = case (BS.uncons raw, BS.unsnoc raw) of
        (Just (34, rest), Just (_, 34)) | not (BS.null rest) -> Just (BS.cons 34 (BS.snoc fresh 34))
        (Just (96, rest), Just (_, 96)) | not (BS.null rest) -> Just (BS.cons 96 (BS.snoc fresh 96))
        (Just (91, rest), Just (_, 93)) | not (BS.null rest) -> Just (BS.cons 91 (BS.snoc fresh 93))
        _ -> Nothing
    where
        raw = AST.namePartRaw np

foldPart :: IdentifierRules -> IdentifierClass -> AST.NamePart -> Text
foldPart rules cls np =
    foldText rules cls (AST.namePartQuoted np) (unquoteNamePart np)

foldText :: IdentifierRules -> IdentifierClass -> Bool -> Text -> Text
foldText rules cls quoted txt = identText (foldIdentText rules cls quoted txt)

aliasShadowSet :: IdentifierRules -> Maybe (Located AST.Alias) -> Set Text
aliasShadowSet rules =
    maybe Set.empty (Set.singleton . foldPart rules IdentRelation . locValue . AST.aliasName . locValue)

-- | Extract the target name part, full folded qualifier+name key, and whether a schema qualifier is system.
foldedRelKey ::
    SQLDialect -> IdentifierRules -> AST.Name -> Maybe (Located AST.NamePart, [Text], Bool)
foldedRelKey dialect rules (AST.Name parts) = case reverse parts of
    [] -> Nothing
    [single@(L _ np)] ->
        let folded = foldPart rules IdentRelation np
         in Just (single, [folded], isSystemRelationFor dialect folded)
    (lastPart@(L _ lastNp) : revPrefix) ->
        let foldedPrefix = map (foldPart rules IdentRelation . locValue) (reverse revPrefix)
            lastFolded = foldPart rules IdentRelation lastNp
            prefixHasSystem = any (isSystemSchemaFor dialect) foldedPrefix
         in Just
                (lastPart, foldedPrefix ++ [lastFolded], prefixHasSystem || isSystemRelationFor dialect lastFolded)

addReplacement ::
    (Ord k) =>
    k ->
    Located AST.NamePart ->
    Map k [Located AST.NamePart] ->
    Map k [Located AST.NamePart]
addReplacement key locPart = Map.insertWith (++) key [locPart]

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
buildIdBundles kind prefix initialUsed entries =
    reverse (snd (foldl' step (initialUsed, []) entries))
    where
        step (!used, !acc) (key, sites)
            | isCanonicalName prefix (stripScopeKey key) = (used, acc)
            | otherwise =
                let (fresh, used') = allocFreshName prefix used
                    reps =
                        dedupBySpan
                            [ SpanReplacement sp wrapped
                            | L sp np <- sites
                            , Just wrapped <- [formatNamePart np fresh]
                            ]
                    uniqueSiteCount = Set.size (Set.fromList (map locSpan sites))
                 in if length reps /= uniqueSiteCount || null reps
                        then (used, acc)
                        else (used', AnonymizeBundle kind key fresh reps : acc)

-- ---------------------------------------------------------------------------
-- Phase 1: Relations (tables, views, virtual tables)
-- ---------------------------------------------------------------------------

data RelCollect = RelCollect
    { rcDefs :: ![[Text]]
    , rcDefSet :: !(Set [Text])
    , rcCteNames :: !(Set Text)
    , rcRefs :: !(Map [Text] [Located AST.NamePart])
    }

relKeyLabel :: [Text] -> Text
relKeyLabel = T.intercalate "."

relKeyBase :: [Text] -> Text
relKeyBase parts = case reverse parts of
    (b : _) -> b
    [] -> ""

planRelations ::
    SQLDialect -> DialectProfile -> IdentifierRules -> Set Text -> [AST.Statement] -> [AnonymizeBundle]
planRelations dialect profile rules usedNames stmts =
    buildIdBundles AnonRelation "t" usedNames eligible
    where
        defState =
            execState
                (traverse_ (collectRelDef dialect rules) stmts)
                (RelCollect [] Set.empty Set.empty Map.empty)
        refState =
            execState
                (traverse_ (collectRelRefs dialect profile rules (rcDefSet defState) Set.empty) stmts)
                defState
        eligible =
            [ (relKeyLabel key, sites)
            | key <- reverse (rcDefs defState)
            , let base = relKeyBase key
            , not (Set.member base (rcCteNames refState))
            , not (isSystemRelationFor dialect base)
            , not (isDialectNiladicBuiltin (dialectGrammar profile) (TE.encodeUtf8 (T.toUpper base)))
            , Just sites <- [Map.lookup key (rcRefs refState)]
            , not (null sites)
            ]

recordRelDef :: SQLDialect -> IdentifierRules -> AST.Name -> State RelCollect ()
recordRelDef dialect rules name = case foldedRelKey dialect rules name of
    Just (_, relKey, False) -> modify' \s ->
        if Set.member relKey (rcDefSet s)
            then s
            else
                s
                    { rcDefs = relKey : rcDefs s
                    , rcDefSet = Set.insert relKey (rcDefSet s)
                    }
    _ -> pure ()

recordRelRefIfDef ::
    SQLDialect -> IdentifierRules -> Set [Text] -> Set Text -> AST.Name -> State RelCollect ()
recordRelRefIfDef dialect rules defs shadowed name = case foldedRelKey dialect rules name of
    Just (lp, relKey, False) ->
        let base = relKeyBase relKey
            isSingleShadowed = length relKey == 1 && Set.member base shadowed
         in when (Set.member relKey defs && not isSingleShadowed) $
                modify' \s -> s {rcRefs = addReplacement relKey lp (rcRefs s)}
    _ -> pure ()

collectRelDef :: SQLDialect -> IdentifierRules -> AST.Statement -> State RelCollect ()
collectRelDef dialect rules = \case
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> recordRelDef dialect rules (locValue (AST.createTableName ct))
        AST.CreateViewObject cv -> recordRelDef dialect rules (locValue (AST.createViewName cv))
        AST.CreateVirtualTableObject vt -> recordRelDef dialect rules (locValue (AST.createVirtualTableName vt))
        _ -> pure ()
    _ -> pure ()

collectRelRefs ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.Statement ->
    State RelCollect ()
collectRelRefs dialect profile rules defs shadowed = \case
    AST.StatementQuery q -> visitQueryRel dialect profile rules defs shadowed (locValue q)
    AST.StatementInsert (L _ ins) -> do
        let sh1 = maybe shadowed (addCteNames rules shadowed . locValue) (AST.insertWith ins)
            shTarget = Set.union sh1 (aliasShadowSet rules (AST.insertAlias ins))
        traverse_ (visitWithRel dialect profile rules defs shadowed . locValue) (AST.insertWith ins)
        recordRelRefIfDef dialect rules defs sh1 (locValue (AST.insertTable ins))
        case AST.insertSource ins of
            AST.InsertValues _ rows -> traverse_ (traverse_ (visitExprRel dialect profile rules defs shTarget . locValue)) rows
            AST.InsertSet assigns -> traverse_ (visitAssignRel dialect profile rules defs shTarget . locValue) assigns
            AST.InsertQuery q -> visitQueryRel dialect profile rules defs sh1 (locValue q)
            _ -> pure ()
        traverse_
            (visitOnConflictRel dialect profile rules defs shTarget . locValue)
            (AST.insertOnConflict ins)
        traverse_
            (traverse_ (visitAssignRel dialect profile rules defs shTarget . locValue))
            (AST.insertOnDuplicate ins)
        traverse_
            (visitSelectItemRel dialect profile rules defs shTarget . locValue)
            (AST.insertReturning ins)
    AST.StatementUpdate (L _ upd) -> do
        let sh1 = maybe shadowed (addCteNames rules shadowed . locValue) (AST.updateWith upd)
            targetAliases = collectFromAliases rules (AST.updateTargets upd)
            sh2 = Set.union sh1 targetAliases
            fromAliases = maybe Set.empty (collectFromAliases rules) (AST.updateFrom upd)
            shExpr = Set.union sh2 fromAliases
        traverse_ (visitWithRel dialect profile rules defs shadowed . locValue) (AST.updateWith upd)
        visitFromRel dialect profile rules defs sh1 (AST.updateTargets upd)
        traverse_ (visitFromRel dialect profile rules defs sh1) (AST.updateFrom upd)
        traverse_ (visitAssignRel dialect profile rules defs shExpr . locValue) (AST.updateAssignments upd)
        traverse_
            (visitExprRel dialect profile rules defs shExpr . locValue)
            (AST.dmlFilterExpressions (AST.updateFilter upd))
        traverse_ (visitOrderRel dialect profile rules defs shExpr . locValue) (AST.updateOrderBy upd)
        traverse_
            (visitSelectItemRel dialect profile rules defs shExpr . locValue)
            (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> do
        let sh1 = maybe shadowed (addCteNames rules shadowed . locValue) (AST.deleteWith del)
            delAliases = aliasShadowSet rules (AST.deleteAlias del)
            usingAliases = maybe Set.empty (collectFromAliases rules) (AST.deleteUsing del)
            fromAliases = maybe Set.empty (collectFromAliases rules) (AST.deleteFromTables del)
            shExpr = Set.unions [sh1, delAliases, usingAliases, fromAliases]
        traverse_ (visitWithRel dialect profile rules defs shadowed . locValue) (AST.deleteWith del)
        recordRelRefIfDef dialect rules defs sh1 (locValue (AST.deleteTable del))
        forM_ (AST.deleteTargets del) \(L _ dt) ->
            recordRelRefIfDef dialect rules defs shExpr (locValue (AST.deleteTargetName dt))
        traverse_ (visitFromRel dialect profile rules defs sh1) (AST.deleteFromTables del)
        traverse_ (visitFromRel dialect profile rules defs sh1) (AST.deleteUsing del)
        traverse_
            (visitExprRel dialect profile rules defs shExpr . locValue)
            (AST.dmlFilterExpressions (AST.deleteFilter del))
        traverse_ (visitOrderRel dialect profile rules defs shExpr . locValue) (AST.deleteOrderBy del)
        traverse_
            (visitSelectItemRel dialect profile rules defs shExpr . locValue)
            (AST.deleteReturning del)
    AST.StatementDeleteHistory (L _ dh) -> do
        let sh1 = maybe shadowed (addCteNames rules shadowed . locValue) (AST.deleteHistoryWith dh)
            shExpr = Set.union sh1 (aliasShadowSet rules (AST.deleteHistoryAlias dh))
        traverse_ (visitWithRel dialect profile rules defs shadowed . locValue) (AST.deleteHistoryWith dh)
        recordRelRefIfDef dialect rules defs sh1 (locValue (AST.deleteHistoryTable dh))
        traverse_
            (visitExprRel dialect profile rules defs shExpr . locValue)
            (AST.deleteHistoryCutoffExpr dh)
    AST.StatementMerge (L _ mg) -> do
        let sh1 = maybe shadowed (addCteNames rules shadowed . locValue) (AST.mergeWith mg)
            tAlias = aliasShadowSet rules (AST.mergeTargetAlias mg)
            sAlias = aliasShadowSet rules (AST.tableRefAlias (locValue (AST.mergeSource mg)))
            shExpr = Set.unions [sh1, tAlias, sAlias]
        traverse_ (visitWithRel dialect profile rules defs shadowed . locValue) (AST.mergeWith mg)
        recordRelRefIfDef dialect rules defs sh1 (locValue (AST.mergeTarget mg))
        visitTableRefRel dialect profile rules defs sh1 (locValue (AST.mergeSource mg))
        traverse_
            (visitExprRel dialect profile rules defs shExpr . locValue)
            (AST.mergeMatchExpression (AST.mergeMatch mg))
        forM_ (AST.mergeClauses mg) \(L _ cl) -> do
            traverse_ (visitExprRel dialect profile rules defs shExpr . locValue) (AST.mergeClauseCondition cl)
            case AST.mergeClauseAction cl of
                AST.MergeUpdate assigns -> traverse_ (visitAssignRel dialect profile rules defs shExpr . locValue) assigns
                AST.MergeInsert _ exprs -> traverse_ (visitExprRel dialect profile rules defs shExpr . locValue) exprs
                _ -> pure ()
        traverse_ (visitSelectItemRel dialect profile rules defs shExpr . locValue) (AST.mergeReturning mg)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> do
            recordRelRefIfDef dialect rules defs shadowed (locValue (AST.createTableName ct))
            traverse_
                (recordRelRefIfDef dialect rules defs shadowed . locValue . AST.tablePartitionParent . locValue)
                (AST.createTablePartitionOf ct)
            traverse_
                (recordRelRefIfDef dialect rules defs shadowed . locValue)
                (AST.createTableStructureSource ct)
            traverse_
                (visitTableElemRel dialect profile rules defs shadowed . locValue)
                (AST.createTableElements ct)
            traverse_ (visitQueryRel dialect profile rules defs shadowed . locValue) (AST.createTableAs ct)
        AST.CreateVirtualTableObject vt ->
            recordRelRefIfDef dialect rules defs shadowed (locValue (AST.createVirtualTableName vt))
        AST.CreateIndexObject ci -> do
            recordRelRefIfDef dialect rules defs shadowed (locValue (AST.createIndexTable ci))
            traverse_
                (visitExprRel dialect profile rules defs shadowed . locValue . AST.indexKeyExpr . locValue)
                (AST.createIndexKeys ci)
            traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.createIndexWhere ci)
        AST.CreateViewObject cv -> do
            recordRelRefIfDef dialect rules defs shadowed (locValue (AST.createViewName cv))
            traverse_ (recordRelRefIfDef dialect rules defs shadowed . locValue) (AST.createViewTo cv)
            case AST.createViewBody cv of
                AST.ViewBodyQuery q -> visitQueryRel dialect profile rules defs shadowed (locValue q)
                AST.ViewBodyOpaque _ -> pure ()
        AST.CreateTriggerObject tr -> do
            recordRelRefIfDef dialect rules defs shadowed (locValue (AST.createTriggerTable tr))
            let shTr =
                    Set.union
                        shadowed
                        (Set.fromList [foldText rules IdentRelation False "new", foldText rules IdentRelation False "old"])
            traverse_ (visitExprRel dialect profile rules defs shTr . locValue) (AST.createTriggerWhen tr)
        AST.CreatePolicyObject pol -> do
            recordRelRefIfDef dialect rules defs shadowed (locValue (AST.createPolicyTable pol))
            traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.createPolicyUsing pol)
            traverse_
                (visitExprRel dialect profile rules defs shadowed . locValue)
                (AST.createPolicyWithCheck pol)
        AST.CreateRuleObject rl -> do
            recordRelRefIfDef dialect rules defs shadowed (locValue (AST.createRuleTable rl))
            let shRule =
                    Set.union
                        shadowed
                        (Set.fromList [foldText rules IdentRelation False "new", foldText rules IdentRelation False "old"])
            traverse_ (visitExprRel dialect profile rules defs shRule . locValue) (AST.createRuleWhere rl)
            traverse_ (collectRelRefs dialect profile rules defs shRule . locValue) (AST.createRuleAction rl)
        _ -> pure ()
    AST.StatementDrop (L _ dr) ->
        case locValue (AST.dropObject dr) of
            o
                | o `elem` [AST.DropTable, AST.DropView, AST.DropMaterializedView] ->
                    traverse_ (recordRelRefIfDef dialect rules defs shadowed . locValue) (AST.dropNames dr)
            _ -> traverse_ (recordRelRefIfDef dialect rules defs shadowed . locValue) (AST.dropOnTable dr)
    AST.StatementAlter (L _ al) ->
        when (AST.alterObject al `elem` [AST.AlterObjectTable, AST.AlterObjectView]) $ do
            recordRelRefIfDef dialect rules defs shadowed (locValue (AST.alterTable al))
            forM_ (AST.alterActions al) \(L _ act) -> case act of
                AST.AlterRenameTable dst -> recordRelRefIfDef dialect rules defs shadowed (locValue dst)
                AST.AlterAttachPartition p _ -> recordRelRefIfDef dialect rules defs shadowed (locValue p)
                AST.AlterDetachPartition p _ _ -> recordRelRefIfDef dialect rules defs shadowed (locValue p)
                AST.AlterInherit p -> recordRelRefIfDef dialect rules defs shadowed (locValue p)
                AST.AlterNoInherit p -> recordRelRefIfDef dialect rules defs shadowed (locValue p)
                AST.AlterAddConstraint _ (L _ tc) -> visitTableConstraintRel dialect profile rules defs shadowed tc
                AST.AlterAddNotValid (L _ tc) -> visitTableConstraintRel dialect profile rules defs shadowed tc
                AST.AlterAddColumn _ cds _ ->
                    forM_ cds \(L _ cd) ->
                        forM_ (AST.columnConstraints cd) \(L _ cc) -> visitColConstraintRel dialect profile rules defs shadowed cc
                AST.AlterModifyColumn cds _ ->
                    forM_ cds \(L _ cd) ->
                        forM_ (AST.columnConstraints cd) \(L _ cc) -> visitColConstraintRel dialect profile rules defs shadowed cc
                AST.AlterChangeColumn _ (L _ cd) _ ->
                    forM_ (AST.columnConstraints cd) \(L _ cc) -> visitColConstraintRel dialect profile rules defs shadowed cc
                AST.AlterStoragePartition _ spa -> case spa of
                    AST.StoragePartitionAttachFrom p -> recordRelRefIfDef dialect rules defs shadowed (locValue p)
                    AST.StoragePartitionReplaceFrom p -> recordRelRefIfDef dialect rules defs shadowed (locValue p)
                    _ -> pure ()
                AST.AlterViewAsQuery q -> visitQueryRel dialect profile rules defs shadowed (locValue q)
                _ -> pure ()
    AST.StatementTruncate (L _ tr) ->
        traverse_
            (recordRelRefIfDef dialect rules defs shadowed . locValue . AST.truncateTargetName . locValue)
            (AST.truncateTargets tr)
    AST.StatementRenameTable (L _ pairs) ->
        forM_ pairs \(src, dst) -> do
            recordRelRefIfDef dialect rules defs shadowed (locValue src)
            recordRelRefIfDef dialect rules defs shadowed (locValue dst)
    AST.StatementRefreshMaterializedView (L _ rf) ->
        recordRelRefIfDef dialect rules defs shadowed (locValue (AST.refreshName rf))
    AST.StatementAnalyze (L _ an) ->
        traverse_
            (recordRelRefIfDef dialect rules defs shadowed . locValue . AST.analyzeTableName . locValue)
            (AST.analyzeTables an)
    AST.StatementVacuum (L _ va) ->
        traverse_ (recordRelRefIfDef dialect rules defs shadowed . locValue) (AST.vacuumTable va)
    AST.StatementExplain (L _ ex) ->
        collectRelRefs dialect profile rules defs shadowed (locValue (AST.explainStatement ex))
    AST.StatementPrepare (L _ pr) -> case AST.prepareSource pr of
        AST.PrepareStatement st -> collectRelRefs dialect profile rules defs shadowed (locValue st)
        AST.PrepareExpression ex -> visitExprRel dialect profile rules defs shadowed (locValue ex)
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
            let mine = aliasShadowSet rules (AST.tableRefAlias tr)
                nested = case locValue (AST.tableRefSource tr) of
                    AST.TableSourceParens fc -> collectFromAliases rules fc
                    AST.TableSourceLateral (L _ (AST.TableSourceParens fc)) -> collectFromAliases rules fc
                    _ -> Set.empty
                joins = Set.unions [joinAliases (locValue j) | j <- AST.tableRefJoins tr]
             in Set.unions [mine, nested, joins]
        joinAliases j = case AST.joinTarget j of
            AST.JoinTargetTable rhs -> refAliases (locValue rhs)
            AST.JoinTargetArray items ->
                Set.unions
                    [ maybe Set.empty (Set.singleton . foldPart rules IdentRelation . locValue) (AST.arrayJoinAlias it)
                    | L _ it <- items
                    ]

visitWithRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.WithClause ->
    State RelCollect ()
visitWithRel dialect profile rules defs shadowed wc = do
    let names = [foldPart rules IdentRelation (locValue (AST.cteName c)) | L _ c <- AST.withCtes wc]
    modify' \s -> s {rcCteNames = foldl' (flip Set.insert) (rcCteNames s) names}
    let innerShadowed =
            if AST.withRecursive wc
                then foldl' (flip Set.insert) shadowed names
                else shadowed
    forM_ (AST.withCtes wc) \(L _ c) -> case locValue (AST.cteBody c) of
        AST.CteQuery q -> visitQueryRel dialect profile rules defs innerShadowed (locValue q)
        AST.CteStatement st -> collectRelRefs dialect profile rules defs innerShadowed (locValue st)

visitQueryRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.Query ->
    State RelCollect ()
visitQueryRel dialect profile rules defs shadowed q = do
    traverse_ (visitWithRel dialect profile rules defs shadowed . locValue) (AST.queryWith q)
    let sh = maybe shadowed (addCteNames rules shadowed . locValue) (AST.queryWith q)
    visitQueryBodyRel dialect profile rules defs sh (locValue (AST.queryBody q))
    let orderSh = case locValue (AST.queryBody q) of
            AST.QueryBodySelect sc -> Set.union sh (maybe Set.empty (collectFromAliases rules) (AST.selectFrom sc))
            AST.QueryBodyFrom sc -> Set.union sh (maybe Set.empty (collectFromAliases rules) (AST.selectFrom sc))
            _ -> sh
    traverse_ (visitExprRel dialect profile rules defs orderSh . locValue) (AST.queryOrderExpressions q)
    traverse_ (visitExprRel dialect profile rules defs sh . locValue) (AST.queryLimitExpressions q)

visitQueryBodyRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.QueryBody ->
    State RelCollect ()
visitQueryBodyRel dialect profile rules defs shadowed = \case
    AST.QueryBodySelect sc -> visitSelectCoreRel dialect profile rules defs shadowed sc
    AST.QueryBodyFrom sc -> visitSelectCoreRel dialect profile rules defs shadowed sc
    AST.QueryBodySet _ _ l r -> do
        visitQueryBodyRel dialect profile rules defs shadowed (locValue l)
        visitQueryBodyRel dialect profile rules defs shadowed (locValue r)
    AST.QueryBodyValues rows ->
        traverse_ (traverse_ (visitExprRel dialect profile rules defs shadowed . locValue)) rows
    AST.QueryBodyTable name _ ->
        recordRelRefIfDef dialect rules defs shadowed (locValue name)
    AST.QueryBodyParen q ->
        visitQueryRel dialect profile rules defs shadowed (locValue q)

visitSelectCoreRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.SelectCore ->
    State RelCollect ()
visitSelectCoreRel dialect profile rules defs shadowed sc = do
    let aliases = maybe Set.empty (collectFromAliases rules) (AST.selectFrom sc)
        sh = Set.union shadowed aliases
    traverse_ (visitFromRel dialect profile rules defs shadowed) (AST.selectFrom sc)
    case AST.selectQuantifier sc of
        AST.SelectDistinctOn exprs ->
            traverse_ (visitExprRel dialect profile rules defs sh . locValue) exprs
        _ -> pure ()
    traverse_ (visitSelectItemRel dialect profile rules defs sh . locValue) (AST.selectItems sc)
    traverse_ (visitExprRel dialect profile rules defs sh . locValue) (AST.selectWhere sc)
    traverse_ (visitExprRel dialect profile rules defs sh . locValue . locValue) (AST.selectPrewhere sc)
    traverse_ (visitGroupItemRel dialect profile rules defs sh . locValue) (AST.selectGroupBy sc)
    traverse_ (visitExprRel dialect profile rules defs sh . locValue) (AST.selectHaving sc)
    traverse_ (visitExprRel dialect profile rules defs sh . locValue . locValue) (AST.selectQualify sc)
    forM_ (AST.selectWindows sc) \(L _ wd) ->
        visitWindowSpecRel dialect profile rules defs sh (AST.windowDefSpec wd)

visitFromRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.FromClause ->
    State RelCollect ()
visitFromRel dialect profile rules defs shadowed (AST.FromClause refs) =
    traverse_ (visitTableRefRel dialect profile rules defs shadowed . locValue) refs

visitTableRefRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.TableRef ->
    State RelCollect ()
visitTableRefRel dialect profile rules defs shadowed tr = do
    visitTableSourceRel dialect profile rules defs shadowed (locValue (AST.tableRefSource tr))
    forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
        case AST.joinTarget jc of
            AST.JoinTargetTable rhs -> visitTableRefRel dialect profile rules defs shadowed (locValue rhs)
            AST.JoinTargetArray items ->
                traverse_
                    (visitExprRel dialect profile rules defs shadowed . locValue . AST.arrayJoinExpr . locValue)
                    items
        case AST.joinConstraint jc of
            Just (AST.JoinOn e) ->
                let joinAliases = case AST.joinTarget jc of
                        AST.JoinTargetTable rhs -> aliasShadowSet rules (AST.tableRefAlias (locValue rhs))
                        _ -> Set.empty
                    lhsAlias = aliasShadowSet rules (AST.tableRefAlias tr)
                 in visitExprRel dialect profile rules defs (Set.unions [shadowed, lhsAlias, joinAliases]) (locValue e)
            _ -> pure ()

visitTableSourceRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.TableSource ->
    State RelCollect ()
visitTableSourceRel dialect profile rules defs shadowed = \case
    AST.TableSourceName name -> recordRelRefIfDef dialect rules defs shadowed (locValue name)
    AST.TableSourceSubquery q -> visitQueryRel dialect profile rules defs shadowed (locValue q)
    AST.TableSourceValues rows -> traverse_ (traverse_ (visitExprRel dialect profile rules defs shadowed . locValue)) rows
    AST.TableSourceFunction fc -> visitFuncCallRel dialect profile rules defs shadowed (locValue fc)
    AST.TableSourceSpecialFunc _ args -> traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) args
    AST.TableSourceRowsFrom items ->
        traverse_
            (visitFuncCallRel dialect profile rules defs shadowed . locValue . AST.rowsFromCall . locValue)
            items
    AST.TableSourceFixedPivot inner _ _ ->
        visitTableSourceRel dialect profile rules defs shadowed (locValue inner)
    AST.TableSourceUnpivot inner _ _ ->
        visitTableSourceRel dialect profile rules defs shadowed (locValue inner)
    AST.TableSourceSimplifiedPivot (L _ ps) -> do
        visitTableRefRel dialect profile rules defs shadowed (locValue (AST.pivotSource ps))
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.pivotExpressions ps)
    AST.TableSourceParens fc -> visitFromRel dialect profile rules defs shadowed fc
    AST.TableSourceLateral inner -> visitTableSourceRel dialect profile rules defs shadowed (locValue inner)

visitTableElemRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.TableElement ->
    State RelCollect ()
visitTableElemRel dialect profile rules defs shadowed = \case
    AST.TableElementColumn (L _ cd) ->
        forM_ (AST.columnConstraints cd) \(L _ cc) -> visitColConstraintRel dialect profile rules defs shadowed cc
    AST.TableElementConstraint (L _ tc) -> visitTableConstraintRel dialect profile rules defs shadowed tc
    AST.TableElementProjection (L _ pr) -> visitQueryRel dialect profile rules defs shadowed (locValue (AST.projectionQuery pr))
    AST.TableElementSkippingIndex (L _ si) -> visitExprRel dialect profile rules defs shadowed (locValue (AST.skippingIndexExpr si))
    AST.TableElementPeriod {} -> pure ()

visitColConstraintRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.ColumnConstraint ->
    State RelCollect ()
visitColConstraintRel dialect profile rules defs shadowed = \case
    AST.ColumnConstraintNamed _ inner -> visitColConstraintRel dialect profile rules defs shadowed inner
    AST.ColumnConstraintDefault e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ColumnConstraintCheck e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ColumnConstraintReferences (L _ fk) -> recordRelRefIfDef dialect rules defs shadowed (locValue (AST.foreignKeyTable fk))
    AST.ColumnConstraintGenerated _ e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ColumnConstraintOnConflict inner _ -> visitColConstraintRel dialect profile rules defs shadowed inner
    _ -> pure ()

visitTableConstraintRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.TableConstraint ->
    State RelCollect ()
visitTableConstraintRel dialect profile rules defs shadowed = \case
    AST.TableConstraintForeignKey _ _ (L _ fk) ->
        recordRelRefIfDef dialect rules defs shadowed (locValue (AST.foreignKeyTable fk))
    AST.TableConstraintCheck _ e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.TableConstraintLike src _ -> recordRelRefIfDef dialect rules defs shadowed (locValue src)
    _ -> pure ()

visitSelectItemRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.SelectItem ->
    State RelCollect ()
visitSelectItemRel dialect profile rules defs shadowed item =
    visitExprRel dialect profile rules defs shadowed (locValue (AST.selectItemExpr item))

visitAssignRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.Assignment ->
    State RelCollect ()
visitAssignRel dialect profile rules defs shadowed a = do
    forM_ (AST.assignmentTargetNames a) \(L _ (AST.Name parts)) -> case reverse parts of
        (_ : revQual@(_ : _)) ->
            recordRelRefIfDef dialect rules defs shadowed (AST.Name (reverse revQual))
        _ -> pure ()
    traverse_
        (visitExprRel dialect profile rules defs shadowed . locValue)
        (AST.assignmentTargetExpressions a)
    visitExprRel dialect profile rules defs shadowed (locValue (AST.assignValue a))

visitOnConflictRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.OnConflictClause ->
    State RelCollect ()
visitOnConflictRel dialect profile rules defs shadowed oc = do
    traverse_
        (visitExprRel dialect profile rules defs shadowed . locValue . AST.indexKeyExpr . locValue)
        (AST.onConflictKeys oc)
    traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.onConflictWhere oc)
    case AST.onConflictAction oc of
        AST.OnConflictDoNothing -> pure ()
        AST.OnConflictDoUpdate assigns mWhere -> do
            let shConflict = Set.insert (foldText rules IdentRelation False "excluded") shadowed
            traverse_ (visitAssignRel dialect profile rules defs shConflict . locValue) assigns
            traverse_ (visitExprRel dialect profile rules defs shConflict . locValue) mWhere

visitOrderRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.OrderItem ->
    State RelCollect ()
visitOrderRel dialect profile rules defs shadowed oi =
    visitExprRel dialect profile rules defs shadowed (locValue (AST.orderExpr oi))

visitGroupItemRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.GroupByItem ->
    State RelCollect ()
visitGroupItemRel dialect profile rules defs shadowed = \case
    AST.GroupByExpr e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.GroupByDirected e _ -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.GroupByParens items -> traverse_ (visitGroupItemRel dialect profile rules defs shadowed . locValue) items
    AST.GroupByGroupingSets items -> traverse_ (visitGroupItemRel dialect profile rules defs shadowed . locValue) items
    AST.GroupByRollup items -> traverse_ (visitGroupItemRel dialect profile rules defs shadowed . locValue) items
    AST.GroupByCube items -> traverse_ (visitGroupItemRel dialect profile rules defs shadowed . locValue) items

visitWindowRefRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.WindowRef ->
    State RelCollect ()
visitWindowRefRel dialect profile rules defs shadowed = \case
    AST.WindowRefName _ -> pure ()
    AST.WindowRefSpec spec -> visitWindowSpecRel dialect profile rules defs shadowed spec

visitWindowSpecRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.WindowSpec ->
    State RelCollect ()
visitWindowSpecRel dialect profile rules defs shadowed spec = do
    traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.windowPartitionBy spec)
    traverse_ (visitOrderRel dialect profile rules defs shadowed . locValue) (AST.windowOrderBy spec)

visitFuncCallRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.FunctionCall ->
    State RelCollect ()
visitFuncCallRel dialect profile rules defs shadowed fc = do
    traverse_
        (visitFuncArgRel dialect profile rules defs shadowed . locValue)
        (AST.functionParamArgs fc)
    traverse_ (visitFuncArgRel dialect profile rules defs shadowed . locValue) (AST.functionArgs fc)
    traverse_ (visitOrderRel dialect profile rules defs shadowed . locValue) (AST.functionOrderBy fc)
    traverse_
        (visitOrderRel dialect profile rules defs shadowed . locValue)
        (AST.functionWithinGroup fc)
    traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.functionFilter fc)
    traverse_ (visitWindowRefRel dialect profile rules defs shadowed) (AST.functionOver fc)

visitFuncArgRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.FunctionArg ->
    State RelCollect ()
visitFuncArgRel dialect profile rules defs shadowed = \case
    AST.FunctionArgExpr e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.FunctionArgNamed _ e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.FunctionArgVariadic e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.FunctionArgNulls e _ -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.FunctionArgStar -> pure ()

visitExprRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.Expr ->
    State RelCollect ()
visitExprRel dialect profile rules defs shadowed = \case
    AST.ExprColumn (L _ (AST.Name parts))
        | length parts >= 2 -> case reverse parts of
            (_ : qual : rest) ->
                recordRelRefIfDef dialect rules defs shadowed (AST.Name (reverse (qual : rest)))
            _ -> pure ()
    AST.ExprQualifiedStar (L _ qName) ->
        recordRelRefIfDef dialect rules defs shadowed qName
    AST.ExprSubquery q -> visitQueryRel dialect profile rules defs shadowed (locValue q)
    AST.ExprExists q -> visitQueryRel dialect profile rules defs shadowed (locValue q)
    AST.ExprInSubquery _ _ e q -> do
        visitExprRel dialect profile rules defs shadowed (locValue e)
        visitQueryRel dialect profile rules defs shadowed (locValue q)
    AST.ExprArrayQuery q -> visitQueryRel dialect profile rules defs shadowed (locValue q)
    AST.ExprSubscript base i1 i2 i3 -> do
        visitExprRel dialect profile rules defs shadowed (locValue base)
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) i1
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) i2
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) i3
    AST.ExprField e _ -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprFieldIndex e _ -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprFieldStar e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprCollate e _ -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprQuantified _ _ l r -> do
        visitExprRel dialect profile rules defs shadowed (locValue l)
        visitExprRel dialect profile rules defs shadowed (locValue r)
    AST.ExprUnary _ e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprBinary _ l r -> do
        visitExprRel dialect profile rules defs shadowed (locValue l)
        visitExprRel dialect profile rules defs shadowed (locValue r)
    AST.ExprParen e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprCast _ e _ -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprCastExpr e t -> do
        visitExprRel dialect profile rules defs shadowed (locValue e)
        visitExprRel dialect profile rules defs shadowed (locValue t)
    AST.ExprCall fc -> visitFuncCallRel dialect profile rules defs shadowed (locValue fc)
    AST.ExprCase ce -> do
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.caseOperand ce)
        forM_ (AST.caseWhens ce) \(w, t) -> do
            visitExprRel dialect profile rules defs shadowed (locValue w)
            visitExprRel dialect profile rules defs shadowed (locValue t)
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.caseElse ce)
    AST.ExprBetween _ e lo hi -> do
        visitExprRel dialect profile rules defs shadowed (locValue e)
        visitExprRel dialect profile rules defs shadowed (locValue lo)
        visitExprRel dialect profile rules defs shadowed (locValue hi)
    AST.ExprInList _ e xs -> do
        visitExprRel dialect profile rules defs shadowed (locValue e)
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) xs
    AST.ExprIsNull _ e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprIsTrue _ e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprIsFalse _ e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprIsUnknown _ e -> visitExprRel dialect profile rules defs shadowed (locValue e)
    AST.ExprIsDistinct _ l r -> do
        visitExprRel dialect profile rules defs shadowed (locValue l)
        visitExprRel dialect profile rules defs shadowed (locValue r)
    AST.ExprLike _ _ e p mEsc -> do
        visitExprRel dialect profile rules defs shadowed (locValue e)
        visitExprRel dialect profile rules defs shadowed (locValue p)
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) mEsc
    AST.ExprTuple xs -> traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) xs
    AST.ExprArray xs -> traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) xs
    AST.ExprSpecialFunc sf -> do
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.specialFuncExprs sf)
        traverse_ (visitOrderRel dialect profile rules defs shadowed . locValue) (AST.specialFuncOrderBy sf)
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (AST.specialFuncFilter sf)
        traverse_ (visitWindowRefRel dialect profile rules defs shadowed) (AST.specialFuncOver sf)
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
            AST.InsertValues _ rows -> traverse_ (traverse_ (collectCteExpr rules env' . locValue)) rows
            AST.InsertSet assigns -> traverse_ (collectCteExpr rules env' . locValue . AST.assignValue . locValue) assigns
            AST.InsertQuery q -> collectCteQuery rules env' (locValue q)
            _ -> pure ()
        forM_ (AST.insertOnConflict ins) \(L _ oc) -> do
            traverse_ (collectCteExpr rules env' . locValue) (AST.onConflictWhere oc)
            case AST.onConflictAction oc of
                AST.OnConflictDoNothing -> pure ()
                AST.OnConflictDoUpdate assigns mw -> do
                    traverse_ (collectCteExpr rules env' . locValue . AST.assignValue . locValue) assigns
                    traverse_ (collectCteExpr rules env' . locValue) mw
        traverse_
            (traverse_ (collectCteExpr rules env' . locValue . AST.assignValue . locValue))
            (AST.insertOnDuplicate ins)
        traverse_
            (collectCteExpr rules env' . locValue . AST.selectItemExpr . locValue)
            (AST.insertReturning ins)
    AST.StatementUpdate (L _ upd) -> do
        env' <- maybe (pure env) (collectCteWith rules env . locValue) (AST.updateWith upd)
        let localShadow =
                Set.union
                    (collectFromAliases rules (AST.updateTargets upd))
                    (maybe Set.empty (collectFromAliases rules) (AST.updateFrom upd))
            exprEnv = shadowMap localShadow env'
        collectCteFrom rules env' (AST.updateTargets upd)
        traverse_ (collectCteFrom rules env') (AST.updateFrom upd)
        traverse_
            (collectCteExpr rules exprEnv . locValue . AST.assignValue . locValue)
            (AST.updateAssignments upd)
        traverse_
            (collectCteExpr rules exprEnv . locValue)
            (AST.dmlFilterExpressions (AST.updateFilter upd))
        traverse_
            (collectCteExpr rules exprEnv . locValue . AST.orderExpr . locValue)
            (AST.updateOrderBy upd)
        traverse_
            (collectCteExpr rules exprEnv . locValue . AST.selectItemExpr . locValue)
            (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> do
        env' <- maybe (pure env) (collectCteWith rules env . locValue) (AST.deleteWith del)
        let localShadow =
                Set.unions
                    [ aliasShadowSet rules (AST.deleteAlias del)
                    , maybe Set.empty (collectFromAliases rules) (AST.deleteFromTables del)
                    , maybe Set.empty (collectFromAliases rules) (AST.deleteUsing del)
                    ]
            exprEnv = shadowMap localShadow env'
        traverse_ (collectCteFrom rules env') (AST.deleteFromTables del)
        traverse_ (collectCteFrom rules env') (AST.deleteUsing del)
        traverse_
            (collectCteExpr rules exprEnv . locValue)
            (AST.dmlFilterExpressions (AST.deleteFilter del))
        traverse_
            (collectCteExpr rules exprEnv . locValue . AST.orderExpr . locValue)
            (AST.deleteOrderBy del)
        traverse_
            (collectCteExpr rules exprEnv . locValue . AST.selectItemExpr . locValue)
            (AST.deleteReturning del)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> traverse_ (collectCteQuery rules env . locValue) (AST.createTableAs ct)
        AST.CreateViewObject cv -> case AST.createViewBody cv of
            AST.ViewBodyQuery q -> collectCteQuery rules env (locValue q)
            AST.ViewBodyOpaque _ -> pure ()
        _ -> pure ()
    _ -> pure ()

shadowMap :: Set Text -> Map Text Text -> Map Text Text
shadowMap keys m = Set.foldl' (flip Map.delete) m keys

collectCteWith ::
    IdentifierRules ->
    Map Text Text ->
    AST.WithClause ->
    State (Map Text [Located AST.NamePart]) (Map Text Text)
collectCteWith rules outerEnv wc = do
    let cteItems = AST.withCtes wc
        makeScopeKey !n (L _ c) =
            let lp@(L sp np) = AST.cteName c
                rawKey = foldPart rules IdentRelation np
                scopeKey = rawKey <> "@" <> T.pack (show (spanStart sp)) <> "#" <> T.pack (show n)
             in (rawKey, scopeKey, lp, c)
        indexed = zipWith makeScopeKey [0 :: Int ..] cteItems
    forM_ indexed \(_, sk, lp, _) -> modify' (addReplacement sk lp)
    let innerEnv = foldl' (\acc (rk, sk, _, _) -> Map.insert rk sk acc) outerEnv indexed
    if AST.withRecursive wc
        then forM_ indexed \(_, _, _, c) -> visitBody innerEnv c
        else do
            let step accEnv (rk, sk, _, c) = do
                    visitBody accEnv c
                    pure (Map.insert rk sk accEnv)
            foldM_ step outerEnv indexed
    pure innerEnv
    where
        foldM_ _ _ [] = pure ()
        foldM_ f z (x : xs) = f z x >>= \z' -> foldM_ f z' xs
        visitBody bEnv c = case locValue (AST.cteBody c) of
            AST.CteQuery q -> collectCteQuery rules bEnv (locValue q)
            AST.CteStatement st -> collectCteStmt rules bEnv (locValue st)

collectCteQuery ::
    IdentifierRules -> Map Text Text -> AST.Query -> State (Map Text [Located AST.NamePart]) ()
collectCteQuery rules env q = do
    env' <- maybe (pure env) (collectCteWith rules env . locValue) (AST.queryWith q)
    collectCteBody rules env' (locValue (AST.queryBody q))
    let orderEnv = case locValue (AST.queryBody q) of
            AST.QueryBodySelect sc -> shadowMap (maybe Set.empty (collectFromAliases rules) (AST.selectFrom sc)) env'
            AST.QueryBodyFrom sc -> shadowMap (maybe Set.empty (collectFromAliases rules) (AST.selectFrom sc)) env'
            _ -> env'
    traverse_ (collectCteExpr rules orderEnv . locValue) (AST.queryOrderExpressions q)
    traverse_ (collectCteExpr rules env' . locValue) (AST.queryLimitExpressions q)

collectCteBody ::
    IdentifierRules -> Map Text Text -> AST.QueryBody -> State (Map Text [Located AST.NamePart]) ()
collectCteBody rules env = \case
    AST.QueryBodySelect sc -> collectCteSelect rules env sc
    AST.QueryBodyFrom sc -> collectCteSelect rules env sc
    AST.QueryBodySet _ _ l r -> collectCteBody rules env (locValue l) >> collectCteBody rules env (locValue r)
    AST.QueryBodyTable name _ -> recordCteRef rules env (locValue name)
    AST.QueryBodyValues rows -> traverse_ (traverse_ (collectCteExpr rules env . locValue)) rows
    AST.QueryBodyParen q -> collectCteQuery rules env (locValue q)

collectCteSelect ::
    IdentifierRules -> Map Text Text -> AST.SelectCore -> State (Map Text [Located AST.NamePart]) ()
collectCteSelect rules env sc = do
    let aliases = maybe Set.empty (collectFromAliases rules) (AST.selectFrom sc)
        exprEnv = shadowMap aliases env
    traverse_ (collectCteFrom rules env) (AST.selectFrom sc)
    case AST.selectQuantifier sc of
        AST.SelectDistinctOn exprs -> traverse_ (collectCteExpr rules exprEnv . locValue) exprs
        _ -> pure ()
    traverse_
        (collectCteExpr rules exprEnv . locValue . AST.selectItemExpr . locValue)
        (AST.selectItems sc)
    traverse_ (collectCteExpr rules exprEnv . locValue) (AST.selectWhere sc)
    traverse_ (collectCteExpr rules exprEnv . locValue . locValue) (AST.selectPrewhere sc)
    traverse_ (collectCteGroup rules exprEnv . locValue) (AST.selectGroupBy sc)
    traverse_ (collectCteExpr rules exprEnv . locValue) (AST.selectHaving sc)
    traverse_ (collectCteExpr rules exprEnv . locValue . locValue) (AST.selectQualify sc)
    forM_ (AST.selectWindows sc) \(L _ wd) -> collectCteWindowSpec rules exprEnv (AST.windowDefSpec wd)

collectCteFrom ::
    IdentifierRules -> Map Text Text -> AST.FromClause -> State (Map Text [Located AST.NamePart]) ()
collectCteFrom rules env (AST.FromClause refs) = traverse_ (collectCteRef rules env . locValue) refs

collectCteRef ::
    IdentifierRules -> Map Text Text -> AST.TableRef -> State (Map Text [Located AST.NamePart]) ()
collectCteRef rules env tr = do
    case locValue (AST.tableRefSource tr) of
        AST.TableSourceName name -> recordCteRef rules env (locValue name)
        AST.TableSourceSubquery q -> collectCteQuery rules env (locValue q)
        AST.TableSourceValues rows -> traverse_ (traverse_ (collectCteExpr rules env . locValue)) rows
        AST.TableSourceFunction fc -> collectCteFunc rules env (locValue fc)
        AST.TableSourceParens fc -> collectCteFrom rules env fc
        AST.TableSourceLateral inner -> collectCteSource rules env (locValue inner)
        _ -> pure ()
    forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
        case AST.joinTarget jc of
            AST.JoinTargetTable rhs -> collectCteRef rules env (locValue rhs)
            AST.JoinTargetArray items -> traverse_ (collectCteExpr rules env . locValue . AST.arrayJoinExpr . locValue) items
        case AST.joinConstraint jc of
            Just (AST.JoinOn e) ->
                let joinAliases = case AST.joinTarget jc of
                        AST.JoinTargetTable rhs -> aliasShadowSet rules (AST.tableRefAlias (locValue rhs))
                        _ -> Set.empty
                    onEnv = shadowMap (Set.union (aliasShadowSet rules (AST.tableRefAlias tr)) joinAliases) env
                 in collectCteExpr rules onEnv (locValue e)
            _ -> pure ()
    where
        collectCteSource r e = \case
            AST.TableSourceName name -> recordCteRef r e (locValue name)
            AST.TableSourceSubquery q -> collectCteQuery r e (locValue q)
            AST.TableSourceParens fc -> collectCteFrom r e fc
            AST.TableSourceLateral inner -> collectCteSource r e (locValue inner)
            AST.TableSourceFunction fc -> collectCteFunc r e (locValue fc)
            _ -> pure ()

collectCteGroup ::
    IdentifierRules -> Map Text Text -> AST.GroupByItem -> State (Map Text [Located AST.NamePart]) ()
collectCteGroup rules env = \case
    AST.GroupByExpr e -> collectCteExpr rules env (locValue e)
    AST.GroupByDirected e _ -> collectCteExpr rules env (locValue e)
    AST.GroupByParens xs -> traverse_ (collectCteGroup rules env . locValue) xs
    AST.GroupByGroupingSets xs -> traverse_ (collectCteGroup rules env . locValue) xs
    AST.GroupByRollup xs -> traverse_ (collectCteGroup rules env . locValue) xs
    AST.GroupByCube xs -> traverse_ (collectCteGroup rules env . locValue) xs

collectCteWindowSpec ::
    IdentifierRules -> Map Text Text -> AST.WindowSpec -> State (Map Text [Located AST.NamePart]) ()
collectCteWindowSpec rules env spec = do
    traverse_ (collectCteExpr rules env . locValue) (AST.windowPartitionBy spec)
    traverse_ (collectCteExpr rules env . locValue . AST.orderExpr . locValue) (AST.windowOrderBy spec)

collectCteFunc ::
    IdentifierRules -> Map Text Text -> AST.FunctionCall -> State (Map Text [Located AST.NamePart]) ()
collectCteFunc rules env fc = do
    traverse_ (collectCteFuncArg rules env . locValue) (AST.functionParamArgs fc)
    traverse_ (collectCteFuncArg rules env . locValue) (AST.functionArgs fc)
    traverse_ (collectCteExpr rules env . locValue . AST.orderExpr . locValue) (AST.functionOrderBy fc)
    traverse_
        (collectCteExpr rules env . locValue . AST.orderExpr . locValue)
        (AST.functionWithinGroup fc)
    traverse_ (collectCteExpr rules env . locValue) (AST.functionFilter fc)
    forM_ (AST.functionOver fc) \case
        AST.WindowRefSpec spec -> collectCteWindowSpec rules env spec
        AST.WindowRefName _ -> pure ()

collectCteFuncArg ::
    IdentifierRules -> Map Text Text -> AST.FunctionArg -> State (Map Text [Located AST.NamePart]) ()
collectCteFuncArg rules env = \case
    AST.FunctionArgExpr e -> collectCteExpr rules env (locValue e)
    AST.FunctionArgNamed _ e -> collectCteExpr rules env (locValue e)
    AST.FunctionArgVariadic e -> collectCteExpr rules env (locValue e)
    AST.FunctionArgNulls e _ -> collectCteExpr rules env (locValue e)
    AST.FunctionArgStar -> pure ()

collectCteExpr ::
    IdentifierRules -> Map Text Text -> AST.Expr -> State (Map Text [Located AST.NamePart]) ()
collectCteExpr rules env = \case
    AST.ExprColumn (L _ (AST.Name [lp@(L _ np), _])) ->
        forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
            modify' (addReplacement sk lp)
    AST.ExprQualifiedStar (L _ (AST.Name [lp@(L _ np)])) ->
        forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
            modify' (addReplacement sk lp)
    AST.ExprSubquery q -> collectCteQuery rules env (locValue q)
    AST.ExprExists q -> collectCteQuery rules env (locValue q)
    AST.ExprArrayQuery q -> collectCteQuery rules env (locValue q)
    AST.ExprInSubquery _ _ e q -> collectCteExpr rules env (locValue e) >> collectCteQuery rules env (locValue q)
    AST.ExprSubscript b i1 i2 i3 -> do
        collectCteExpr rules env (locValue b)
        traverse_ (collectCteExpr rules env . locValue) i1
        traverse_ (collectCteExpr rules env . locValue) i2
        traverse_ (collectCteExpr rules env . locValue) i3
    AST.ExprField e _ -> collectCteExpr rules env (locValue e)
    AST.ExprFieldIndex e _ -> collectCteExpr rules env (locValue e)
    AST.ExprFieldStar e -> collectCteExpr rules env (locValue e)
    AST.ExprCollate e _ -> collectCteExpr rules env (locValue e)
    AST.ExprQuantified _ _ l r -> collectCteExpr rules env (locValue l) >> collectCteExpr rules env (locValue r)
    AST.ExprBinary _ l r -> collectCteExpr rules env (locValue l) >> collectCteExpr rules env (locValue r)
    AST.ExprUnary _ e -> collectCteExpr rules env (locValue e)
    AST.ExprParen e -> collectCteExpr rules env (locValue e)
    AST.ExprCast _ e _ -> collectCteExpr rules env (locValue e)
    AST.ExprCastExpr e t -> collectCteExpr rules env (locValue e) >> collectCteExpr rules env (locValue t)
    AST.ExprCall fc -> collectCteFunc rules env (locValue fc)
    AST.ExprCase ce -> do
        traverse_ (collectCteExpr rules env . locValue) (AST.caseOperand ce)
        forM_ (AST.caseWhens ce) \(w, t) -> collectCteExpr rules env (locValue w) >> collectCteExpr rules env (locValue t)
        traverse_ (collectCteExpr rules env . locValue) (AST.caseElse ce)
    AST.ExprBetween _ e lo hi ->
        collectCteExpr rules env (locValue e)
            >> collectCteExpr rules env (locValue lo)
            >> collectCteExpr rules env (locValue hi)
    AST.ExprInList _ e xs -> collectCteExpr rules env (locValue e) >> traverse_ (collectCteExpr rules env . locValue) xs
    AST.ExprIsNull _ e -> collectCteExpr rules env (locValue e)
    AST.ExprIsTrue _ e -> collectCteExpr rules env (locValue e)
    AST.ExprIsFalse _ e -> collectCteExpr rules env (locValue e)
    AST.ExprIsUnknown _ e -> collectCteExpr rules env (locValue e)
    AST.ExprIsDistinct _ l r -> collectCteExpr rules env (locValue l) >> collectCteExpr rules env (locValue r)
    AST.ExprLike _ _ e pat mEsc -> do
        collectCteExpr rules env (locValue e)
        collectCteExpr rules env (locValue pat)
        traverse_ (collectCteExpr rules env . locValue) mEsc
    AST.ExprTuple xs -> traverse_ (collectCteExpr rules env . locValue) xs
    AST.ExprArray xs -> traverse_ (collectCteExpr rules env . locValue) xs
    AST.ExprSpecialFunc sf -> do
        traverse_ (collectCteExpr rules env . locValue) (AST.specialFuncExprs sf)
        traverse_
            (collectCteExpr rules env . locValue . AST.orderExpr . locValue)
            (AST.specialFuncOrderBy sf)
        traverse_ (collectCteExpr rules env . locValue) (AST.specialFuncFilter sf)
        forM_ (AST.specialFuncOver sf) \case
            AST.WindowRefSpec spec -> collectCteWindowSpec rules env spec
            AST.WindowRefName _ -> pure ()
    _ -> pure ()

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
        registerAliasFrom rules env tEnv (AST.updateTargets upd)
        traverse_ (registerAliasFrom rules env fEnv) (AST.updateFrom upd)
        forM_ (AST.updateAssignments upd) \(L _ a) -> do
            forM_ (AST.assignmentTargetNames a) \(L _ (AST.Name parts)) -> case parts of
                [lp@(L _ np), _] ->
                    forM_ (Map.lookup (foldPart rules IdentRelation np) fEnv) \sk ->
                        modify' (addReplacement sk lp)
                _ -> pure ()
            collectAliasExpr rules fEnv (locValue (AST.assignValue a))
        traverse_ (collectAliasExpr rules fEnv . locValue) (AST.dmlFilterExpressions (AST.updateFilter upd))
        traverse_
            (collectAliasExpr rules fEnv . locValue . AST.orderExpr . locValue)
            (AST.updateOrderBy upd)
        traverse_
            (collectAliasExpr rules fEnv . locValue . AST.selectItemExpr . locValue)
            (AST.updateReturning upd)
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
        let fEnv = maybe dEnv (collectDirectFromAliasDefs rules dEnv) (AST.deleteFromTables del)
            uEnv = maybe fEnv (collectDirectFromAliasDefs rules fEnv) (AST.deleteUsing del)
        forM_ (AST.deleteTargets del) \(L _ dt) -> case locValue (AST.deleteTargetName dt) of
            AST.Name [lp@(L _ np)] ->
                forM_ (Map.lookup (foldPart rules IdentRelation np) uEnv) \sk ->
                    modify' (addReplacement sk lp)
            _ -> pure ()
        traverse_ (registerAliasFrom rules env fEnv) (AST.deleteFromTables del)
        traverse_ (registerAliasFrom rules env uEnv) (AST.deleteUsing del)
        traverse_ (collectAliasExpr rules uEnv . locValue) (AST.dmlFilterExpressions (AST.deleteFilter del))
        traverse_
            (collectAliasExpr rules uEnv . locValue . AST.orderExpr . locValue)
            (AST.deleteOrderBy del)
        traverse_
            (collectAliasExpr rules uEnv . locValue . AST.selectItemExpr . locValue)
            (AST.deleteReturning del)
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
                    Nothing -> case locValue (AST.tableRefSource tr) of
                        AST.TableSourceName (L _ (AST.Name parts)) -> case reverse parts of
                            (L _ np : _) -> Map.delete (foldPart rules IdentRelation np) acc
                            [] -> acc
                        AST.TableSourceParens fc -> collectDirectFromAliasDefs rules acc fc
                        _ -> acc
             in foldl' addJoin acc1 (AST.tableRefJoins tr)
        addJoin acc (L _ jc) = case AST.joinTarget jc of
            AST.JoinTargetTable rhs -> addRef acc rhs
            AST.JoinTargetArray _ -> acc

registerAliasFrom ::
    IdentifierRules ->
    Map Text Text ->
    Map Text Text ->
    AST.FromClause ->
    State (Map Text [Located AST.NamePart]) ()
registerAliasFrom rules outerEnv localEnv (AST.FromClause refs) =
    traverse_ (registerRef . locValue) refs
    where
        registerRef tr = do
            forM_ (AST.tableRefAlias tr) \(L _ al) ->
                let lp@(L _ np) = AST.aliasName al
                 in forM_ (Map.lookup (foldPart rules IdentRelation np) localEnv) \sk ->
                        modify' (addReplacement sk lp)
            case locValue (AST.tableRefSource tr) of
                AST.TableSourceSubquery q -> collectAliasQuery rules outerEnv (locValue q)
                AST.TableSourceParens fc -> registerAliasFrom rules outerEnv localEnv fc
                AST.TableSourceLateral (L _ (AST.TableSourceSubquery q)) -> collectAliasQuery rules localEnv (locValue q)
                AST.TableSourceLateral (L _ (AST.TableSourceParens fc)) -> registerAliasFrom rules outerEnv localEnv fc
                AST.TableSourceFunction fc -> collectAliasFunc rules localEnv (locValue fc)
                _ -> pure ()
            forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
                case AST.joinTarget jc of
                    AST.JoinTargetTable rhs -> registerRef (locValue rhs)
                    AST.JoinTargetArray items ->
                        traverse_ (collectAliasExpr rules localEnv . locValue . AST.arrayJoinExpr . locValue) items
                case AST.joinConstraint jc of
                    Just (AST.JoinOn e) -> collectAliasExpr rules localEnv (locValue e)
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
    traverse_ (registerAliasFrom rules env localEnv) (AST.selectFrom sc)
    case AST.selectQuantifier sc of
        AST.SelectDistinctOn exprs ->
            traverse_ (collectAliasExpr rules localEnv . locValue) exprs
        _ -> pure ()
    traverse_
        (collectAliasExpr rules localEnv . locValue . AST.selectItemExpr . locValue)
        (AST.selectItems sc)
    traverse_ (collectAliasExpr rules localEnv . locValue) (AST.selectWhere sc)
    traverse_ (collectAliasExpr rules localEnv . locValue . locValue) (AST.selectPrewhere sc)
    traverse_ (collectAliasGroup rules localEnv . locValue) (AST.selectGroupBy sc)
    traverse_ (collectAliasExpr rules localEnv . locValue) (AST.selectHaving sc)
    traverse_ (collectAliasExpr rules localEnv . locValue . locValue) (AST.selectQualify sc)
    forM_ (AST.selectWindows sc) \(L _ wd) -> collectAliasWindowSpec rules localEnv (AST.windowDefSpec wd)

collectAliasGroup ::
    IdentifierRules -> Map Text Text -> AST.GroupByItem -> State (Map Text [Located AST.NamePart]) ()
collectAliasGroup rules env = \case
    AST.GroupByExpr e -> collectAliasExpr rules env (locValue e)
    AST.GroupByDirected e _ -> collectAliasExpr rules env (locValue e)
    AST.GroupByParens xs -> traverse_ (collectAliasGroup rules env . locValue) xs
    AST.GroupByGroupingSets xs -> traverse_ (collectAliasGroup rules env . locValue) xs
    AST.GroupByRollup xs -> traverse_ (collectAliasGroup rules env . locValue) xs
    AST.GroupByCube xs -> traverse_ (collectAliasGroup rules env . locValue) xs

collectAliasWindowSpec ::
    IdentifierRules -> Map Text Text -> AST.WindowSpec -> State (Map Text [Located AST.NamePart]) ()
collectAliasWindowSpec rules env spec = do
    traverse_ (collectAliasExpr rules env . locValue) (AST.windowPartitionBy spec)
    traverse_
        (collectAliasExpr rules env . locValue . AST.orderExpr . locValue)
        (AST.windowOrderBy spec)

collectAliasFunc ::
    IdentifierRules -> Map Text Text -> AST.FunctionCall -> State (Map Text [Located AST.NamePart]) ()
collectAliasFunc rules env fc = do
    traverse_ (collectFuncArgAlias rules env . locValue) (AST.functionParamArgs fc)
    traverse_ (collectFuncArgAlias rules env . locValue) (AST.functionArgs fc)
    traverse_
        (collectAliasExpr rules env . locValue . AST.orderExpr . locValue)
        (AST.functionOrderBy fc)
    traverse_
        (collectAliasExpr rules env . locValue . AST.orderExpr . locValue)
        (AST.functionWithinGroup fc)
    traverse_ (collectAliasExpr rules env . locValue) (AST.functionFilter fc)
    forM_ (AST.functionOver fc) \case
        AST.WindowRefSpec spec -> collectAliasWindowSpec rules env spec
        AST.WindowRefName _ -> pure ()

collectAliasExpr ::
    IdentifierRules -> Map Text Text -> AST.Expr -> State (Map Text [Located AST.NamePart]) ()
collectAliasExpr rules env = \case
    AST.ExprColumn (L _ (AST.Name [lp@(L _ np), _])) ->
        forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
            modify' (addReplacement sk lp)
    AST.ExprQualifiedStar (L _ (AST.Name [lp@(L _ np)])) ->
        forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
            modify' (addReplacement sk lp)
    AST.ExprSubquery q -> collectAliasQuery rules env (locValue q)
    AST.ExprExists q -> collectAliasQuery rules env (locValue q)
    AST.ExprArrayQuery q -> collectAliasQuery rules env (locValue q)
    AST.ExprInSubquery _ _ e q -> do
        collectAliasExpr rules env (locValue e)
        collectAliasQuery rules env (locValue q)
    AST.ExprSubscript b i1 i2 i3 -> do
        collectAliasExpr rules env (locValue b)
        traverse_ (collectAliasExpr rules env . locValue) i1
        traverse_ (collectAliasExpr rules env . locValue) i2
        traverse_ (collectAliasExpr rules env . locValue) i3
    AST.ExprField e _ -> collectAliasExpr rules env (locValue e)
    AST.ExprFieldIndex e _ -> collectAliasExpr rules env (locValue e)
    AST.ExprFieldStar e -> collectAliasExpr rules env (locValue e)
    AST.ExprCollate e _ -> collectAliasExpr rules env (locValue e)
    AST.ExprQuantified _ _ l r -> collectAliasExpr rules env (locValue l) >> collectAliasExpr rules env (locValue r)
    AST.ExprBinary _ l r -> collectAliasExpr rules env (locValue l) >> collectAliasExpr rules env (locValue r)
    AST.ExprUnary _ e -> collectAliasExpr rules env (locValue e)
    AST.ExprParen e -> collectAliasExpr rules env (locValue e)
    AST.ExprCall fc -> collectAliasFunc rules env (locValue fc)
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
    AST.ExprIsDistinct _ l r -> collectAliasExpr rules env (locValue l) >> collectAliasExpr rules env (locValue r)
    AST.ExprLike _ _ e p mEsc -> do
        collectAliasExpr rules env (locValue e)
        collectAliasExpr rules env (locValue p)
        traverse_ (collectAliasExpr rules env . locValue) mEsc
    AST.ExprTuple xs -> traverse_ (collectAliasExpr rules env . locValue) xs
    AST.ExprArray xs -> traverse_ (collectAliasExpr rules env . locValue) xs
    AST.ExprCast _ e _ -> collectAliasExpr rules env (locValue e)
    AST.ExprCastExpr e t -> collectAliasExpr rules env (locValue e) >> collectAliasExpr rules env (locValue t)
    AST.ExprSpecialFunc sf -> do
        traverse_ (collectAliasExpr rules env . locValue) (AST.specialFuncExprs sf)
        traverse_
            (collectAliasExpr rules env . locValue . AST.orderExpr . locValue)
            (AST.specialFuncOrderBy sf)
        traverse_ (collectAliasExpr rules env . locValue) (AST.specialFuncFilter sf)
        forM_ (AST.specialFuncOver sf) \case
            AST.WindowRefSpec spec -> collectAliasWindowSpec rules env spec
            AST.WindowRefName _ -> pure ()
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
    SQLDialect -> DialectProfile -> IdentifierRules -> Set Text -> [AST.Statement] -> [AnonymizeBundle]
planColumns dialect profile rules usedNames stmts =
    buildIdBundles AnonColumn "c" usedNames eligible
    where
        initState = ColCollect Map.empty [] Set.empty Map.empty
        collected = execState (traverse_ (collectColDef dialect rules) stmts) initState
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
            | colKey <- reverse (ccOrder collected)
            , Set.member colKey uniqueCols
            , Just sites <- [Map.lookup colKey (ccRefs finalState)]
            , not (null sites)
            ]

collectColDef :: SQLDialect -> IdentifierRules -> AST.Statement -> State ColCollect ()
collectColDef dialect rules = \case
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> do
            let skip =
                    isJust (AST.createTableAs ct)
                        || isJust (AST.createTablePartitionOf ct)
                        || isJust (AST.createTableStructureSource ct)
                        || any (isLike . locValue) (AST.createTableElements ct)
                tblKey =
                    maybe
                        ""
                        (\(_, fullKey, _) -> relKeyLabel fullKey)
                        (foldedRelKey dialect rules (locValue (AST.createTableName ct)))
            forM_ (AST.createTableElements ct) \(L _ elemNode) -> case elemNode of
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
                                        , ccOrder = if seen then ccOrder s else ck : ccOrder s
                                        , ccRefs = addReplacement ck lp (ccRefs s)
                                        }
                _ -> pure ()
            traverse_ (blockAliasesQuery rules . locValue) (AST.createTableAs ct)
        AST.CreateViewObject cv -> do
            forM_ (AST.createViewColumns cv) \(L _ np) -> blockColName (foldPart rules IdentColumn np)
            case AST.createViewBody cv of
                AST.ViewBodyQuery q -> blockAliasesQuery rules (locValue q)
                AST.ViewBodyOpaque _ -> pure ()
        _ -> pure ()
    AST.StatementQuery q -> blockAliasesQuery rules (locValue q)
    AST.StatementInsert (L _ ins) -> do
        traverse_ (blockAliasesWith rules . locValue) (AST.insertWith ins)
        case AST.insertSource ins of
            AST.InsertQuery q -> blockAliasesQuery rules (locValue q)
            _ -> pure ()
    AST.StatementUpdate (L _ upd) -> do
        traverse_ (blockAliasesWith rules . locValue) (AST.updateWith upd)
        traverse_ (blockAliasesFrom rules) (AST.updateFrom upd)
    AST.StatementDelete (L _ del) -> do
        traverse_ (blockAliasesWith rules . locValue) (AST.deleteWith del)
        traverse_ (blockAliasesFrom rules) (AST.deleteUsing del)
    _ -> pure ()
    where
        isLike (AST.TableElementConstraint (L _ AST.TableConstraintLike {})) = True
        isLike _ = False
        blockColName k = modify' \s -> s {ccBlocked = Set.insert k (ccBlocked s)}

blockAliasesWith :: IdentifierRules -> AST.WithClause -> State ColCollect ()
blockAliasesWith rules wc =
    forM_ (AST.withCtes wc) \(L _ c) -> do
        forM_ (AST.cteColumns c) \(L _ np) ->
            modify' \s -> s {ccBlocked = Set.insert (foldPart rules IdentColumn np) (ccBlocked s)}
        case locValue (AST.cteBody c) of
            AST.CteQuery q -> blockAliasesQuery rules (locValue q)
            AST.CteStatement _ -> pure ()

blockAliasesFrom :: IdentifierRules -> AST.FromClause -> State ColCollect ()
blockAliasesFrom rules (AST.FromClause refs) = traverse_ (blockRef . locValue) refs
    where
        blockRef tr = do
            forM_ (AST.tableRefAlias tr) \(L _ al) ->
                forM_ (AST.aliasColumns al) \(L _ np) ->
                    modify' \s -> s {ccBlocked = Set.insert (foldPart rules IdentColumn np) (ccBlocked s)}
            case locValue (AST.tableRefSource tr) of
                AST.TableSourceSubquery q -> blockAliasesQuery rules (locValue q)
                AST.TableSourceParens fc -> blockAliasesFrom rules fc
                AST.TableSourceLateral (L _ (AST.TableSourceSubquery q)) -> blockAliasesQuery rules (locValue q)
                _ -> pure ()
            forM_ (AST.tableRefJoins tr) \(L _ jc) -> case AST.joinTarget jc of
                AST.JoinTargetTable rhs -> blockRef (locValue rhs)
                AST.JoinTargetArray _ -> pure ()

blockAliasesQuery :: IdentifierRules -> AST.Query -> State ColCollect ()
blockAliasesQuery rules q = do
    traverse_ (blockAliasesWith rules . locValue) (AST.queryWith q)
    blockAliasesBody (locValue (AST.queryBody q))
    where
        blockAliasesBody = \case
            AST.QueryBodySelect sc -> blockSelect sc
            AST.QueryBodyFrom sc -> blockSelect sc
            AST.QueryBodySet _ _ l r -> blockAliasesBody (locValue l) >> blockAliasesBody (locValue r)
            AST.QueryBodyParen inner -> blockAliasesQuery rules (locValue inner)
            _ -> pure ()
        blockSelect sc = do
            traverse_ (blockAliasesFrom rules) (AST.selectFrom sc)
            forM_ (AST.selectItems sc) \(L _ item) ->
                forM_ (AST.selectItemAlias item) \(L _ al) ->
                    let k = foldPart rules IdentColumn (locValue (AST.aliasName al))
                     in modify' \s -> s {ccBlocked = Set.insert k (ccBlocked s)}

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
        traverse_ (colFrom rules allowed) (AST.updateFrom upd)
        traverse_ (colAssign rules allowed . locValue) (AST.updateAssignments upd)
        traverse_ (colExpr rules allowed . locValue) (AST.dmlFilterExpressions (AST.updateFilter upd))
        traverse_ (colExpr rules allowed . locValue . AST.orderExpr . locValue) (AST.updateOrderBy upd)
        traverse_
            (colExpr rules allowed . locValue . AST.selectItemExpr . locValue)
            (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> do
        traverse_ (colFrom rules allowed) (AST.deleteFromTables del)
        traverse_ (colFrom rules allowed) (AST.deleteUsing del)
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
    case AST.selectQuantifier sc of
        AST.SelectDistinctOn exprs ->
            traverse_ (colExpr rules allowed . locValue) exprs
        _ -> pure ()
    traverse_ (colExpr rules allowed . locValue . AST.selectItemExpr . locValue) (AST.selectItems sc)
    traverse_ (colExpr rules allowed . locValue) (AST.selectWhere sc)
    traverse_ (colExpr rules allowed . locValue . locValue) (AST.selectPrewhere sc)
    traverse_ (colGroup rules allowed . locValue) (AST.selectGroupBy sc)
    traverse_ (colExpr rules allowed . locValue) (AST.selectHaving sc)
    traverse_ (colExpr rules allowed . locValue . locValue) (AST.selectQualify sc)
    forM_ (AST.selectWindows sc) \(L _ wd) -> colWindowSpec rules allowed (AST.windowDefSpec wd)

colWindowSpec :: IdentifierRules -> Set Text -> AST.WindowSpec -> State ColCollect ()
colWindowSpec rules allowed spec = do
    traverse_ (colExpr rules allowed . locValue) (AST.windowPartitionBy spec)
    traverse_ (colExpr rules allowed . locValue . AST.orderExpr . locValue) (AST.windowOrderBy spec)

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
    traverse_ (colFuncArg rules allowed . locValue) (AST.functionParamArgs fc)
    traverse_ (colFuncArg rules allowed . locValue) (AST.functionArgs fc)
    traverse_ (colExpr rules allowed . locValue . AST.orderExpr . locValue) (AST.functionOrderBy fc)
    traverse_ (colExpr rules allowed . locValue . AST.orderExpr . locValue) (AST.functionWithinGroup fc)
    traverse_ (colExpr rules allowed . locValue) (AST.functionFilter fc)
    forM_ (AST.functionOver fc) \case
        AST.WindowRefSpec spec -> colWindowSpec rules allowed spec
        AST.WindowRefName _ -> pure ()

colFuncArg :: IdentifierRules -> Set Text -> AST.FunctionArg -> State ColCollect ()
colFuncArg rules allowed = \case
    AST.FunctionArgExpr e -> colExpr rules allowed (locValue e)
    AST.FunctionArgNamed _ e -> colExpr rules allowed (locValue e)
    AST.FunctionArgVariadic e -> colExpr rules allowed (locValue e)
    AST.FunctionArgNulls e _ -> colExpr rules allowed (locValue e)
    AST.FunctionArgStar -> pure ()

colExpr :: IdentifierRules -> Set Text -> AST.Expr -> State ColCollect ()
colExpr rules allowed = \case
    AST.ExprColumn (L _ (AST.Name parts)) -> case parts of
        [lp] -> recordColRef rules allowed lp
        [_, lp] -> recordColRef rules allowed lp
        _ -> pure ()
    AST.ExprSubquery q -> colQuery rules allowed (locValue q)
    AST.ExprExists q -> colQuery rules allowed (locValue q)
    AST.ExprArrayQuery q -> colQuery rules allowed (locValue q)
    AST.ExprInSubquery _ _ e q -> colExpr rules allowed (locValue e) >> colQuery rules allowed (locValue q)
    AST.ExprSubscript b i1 i2 i3 -> do
        colExpr rules allowed (locValue b)
        traverse_ (colExpr rules allowed . locValue) i1
        traverse_ (colExpr rules allowed . locValue) i2
        traverse_ (colExpr rules allowed . locValue) i3
    AST.ExprField e _ -> colExpr rules allowed (locValue e)
    AST.ExprFieldIndex e _ -> colExpr rules allowed (locValue e)
    AST.ExprFieldStar e -> colExpr rules allowed (locValue e)
    AST.ExprCollate e _ -> colExpr rules allowed (locValue e)
    AST.ExprQuantified _ _ l r -> colExpr rules allowed (locValue l) >> colExpr rules allowed (locValue r)
    AST.ExprBinary _ l r -> colExpr rules allowed (locValue l) >> colExpr rules allowed (locValue r)
    AST.ExprUnary _ e -> colExpr rules allowed (locValue e)
    AST.ExprParen e -> colExpr rules allowed (locValue e)
    AST.ExprCast _ e _ -> colExpr rules allowed (locValue e)
    AST.ExprCastExpr e t -> colExpr rules allowed (locValue e) >> colExpr rules allowed (locValue t)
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
        forM_ (AST.specialFuncOver sf) \case
            AST.WindowRefSpec spec -> colWindowSpec rules allowed spec
            AST.WindowRefName _ -> pure ()
    _ -> pure ()

-- ---------------------------------------------------------------------------
-- Phases 5 & 6: Plain string and multi-digit integer literals
-- ---------------------------------------------------------------------------

data LitCollect = LitCollect
    { lcOrder :: ![ByteString]
    , lcSpans :: !(Map ByteString [ByteSpan])
    }

planStrings :: Set ByteString -> [AST.Statement] -> [AnonymizeBundle]
planStrings usedStrs stmts =
    buildLitBundles usedStrs ordered
    where
        collected = execState (traverse_ (collectLitStmt False isAnonString) stmts) (LitCollect [] Map.empty)
        ordered =
            [ (raw, spans)
            | raw <- reverse (lcOrder collected)
            , Just spans <- [Map.lookup raw (lcSpans collected)]
            ]
        isAnonString lit =
            let raw = AST.literalRaw lit
             in AST.literalKind lit == LitString
                    && BS.length raw > 2
                    && (case (BS.uncons raw, BS.unsnoc raw) of (Just (39, _), Just (_, 39)) -> True; _ -> False)
                    && raw /= "'0'"
                    && raw /= "'1'"
                    && not (isCanonicalString raw)

        buildLitBundles used entries = reverse (third (foldl' step (used, 0 :: Int, []) entries))
            where
                third (_, _, c) = c
                step (!u, !n, !acc) (raw, spans) =
                    let (repl, u', n') = nextStr u n
                        reps = [SpanReplacement sp repl | sp <- Set.toList (Set.fromList spans)]
                     in (u', n', AnonymizeBundle AnonString (TE.decodeUtf8With lenientDecode raw) repl reps : acc)
                nextStr u !n =
                    let cand = "'" <> TE.encodeUtf8 ("s" <> T.pack (show n)) <> "'"
                     in if Set.member cand u
                            then nextStr u (n + 1)
                            else (cand, Set.insert cand u, n + 1)

planNumbers :: Set ByteString -> [AST.Statement] -> [AnonymizeBundle]
planNumbers usedNums stmts =
    reverse (snd (foldl' step (usedNums, []) ordered))
    where
        collected = execState (traverse_ (collectLitStmt True isAnonNum) stmts) (LitCollect [] Map.empty)
        ordered =
            [ (raw, spans)
            | raw <- reverse (lcOrder collected)
            , Just spans <- [Map.lookup raw (lcSpans collected)]
            ]
        isAnonNum lit =
            AST.literalKind lit == LitNumber && isMultiDigitUnsigned (AST.literalRaw lit)
        step (!used, !acc) (raw, spans) =
            let (fresh, used') = allocFreshInt used
                reps = [SpanReplacement sp fresh | sp <- Set.toList (Set.fromList spans)]
             in (used', AnonymizeBundle AnonNumber (TE.decodeUtf8With lenientDecode raw) fresh reps : acc)

recordLit :: (AST.Literal -> Bool) -> Located AST.Literal -> State LitCollect ()
recordLit predLit (L sp lit) =
    when (predLit lit) $ modify' \s ->
        let raw = AST.literalRaw lit
            seen = Map.member raw (lcSpans s)
         in s
                { lcOrder = if seen then lcOrder s else raw : lcOrder s
                , lcSpans = Map.insertWith (++) raw [sp] (lcSpans s)
                }

isBareLiteralExpr :: Located AST.Expr -> Bool
isBareLiteralExpr (L _ (AST.ExprLiteral _)) = True
isBareLiteralExpr _ = False

collectLitStmt :: Bool -> (AST.Literal -> Bool) -> AST.Statement -> State LitCollect ()
collectLitStmt skipPositions p = \case
    AST.StatementQuery q -> litQuery skipPositions p (locValue q)
    AST.StatementInsert (L _ ins) -> do
        forM_ (AST.insertWith ins) \(L _ wc) ->
            forM_ (AST.withCtes wc) \(L _ c) -> case locValue (AST.cteBody c) of
                AST.CteQuery q -> litQuery skipPositions p (locValue q)
                AST.CteStatement st -> collectLitStmt skipPositions p (locValue st)
        case AST.insertSource ins of
            AST.InsertValues _ rows -> traverse_ (traverse_ (litExpr skipPositions p)) rows
            AST.InsertSet assigns -> traverse_ (litExpr skipPositions p . AST.assignValue . locValue) assigns
            AST.InsertQuery q -> litQuery skipPositions p (locValue q)
            _ -> pure ()
        forM_ (AST.insertOnConflict ins) \(L _ oc) -> do
            traverse_ (litExpr skipPositions p) (AST.onConflictWhere oc)
            case AST.onConflictAction oc of
                AST.OnConflictDoNothing -> pure ()
                AST.OnConflictDoUpdate assigns mw -> do
                    traverse_ (litExpr skipPositions p . AST.assignValue . locValue) assigns
                    traverse_ (litExpr skipPositions p) mw
        traverse_
            (traverse_ (litExpr skipPositions p . AST.assignValue . locValue))
            (AST.insertOnDuplicate ins)
        traverse_ (litExpr skipPositions p . AST.selectItemExpr . locValue) (AST.insertReturning ins)
    AST.StatementUpdate (L _ upd) -> do
        traverse_ (litExpr skipPositions p . AST.assignValue . locValue) (AST.updateAssignments upd)
        traverse_ (litExpr skipPositions p) (AST.dmlFilterExpressions (AST.updateFilter upd))
        forM_ (AST.updateOrderBy upd) \(L _ oi) ->
            unless (skipPositions && isBareLiteralExpr (AST.orderExpr oi)) $
                litExpr skipPositions p (AST.orderExpr oi)
        traverse_ (litExpr skipPositions p . AST.selectItemExpr . locValue) (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> do
        traverse_ (litExpr skipPositions p) (AST.dmlFilterExpressions (AST.deleteFilter del))
        forM_ (AST.deleteOrderBy del) \(L _ oi) ->
            unless (skipPositions && isBareLiteralExpr (AST.orderExpr oi)) $
                litExpr skipPositions p (AST.orderExpr oi)
        traverse_ (litExpr skipPositions p . AST.selectItemExpr . locValue) (AST.deleteReturning del)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> do
            forM_ (AST.createTableElements ct) \(L _ el) -> case el of
                AST.TableElementColumn (L _ cd) ->
                    forM_ (AST.columnConstraints cd) \(L _ cc) -> litColConstraint skipPositions p cc
                AST.TableElementConstraint (L _ tc) -> case tc of
                    AST.TableConstraintCheck _ e -> litExpr skipPositions p e
                    _ -> pure ()
                _ -> pure ()
            traverse_ (litQuery skipPositions p . locValue) (AST.createTableAs ct)
        AST.CreateViewObject cv -> case AST.createViewBody cv of
            AST.ViewBodyQuery q -> litQuery skipPositions p (locValue q)
            AST.ViewBodyOpaque _ -> pure ()
        AST.CreateIndexObject ci -> traverse_ (litExpr skipPositions p) (AST.createIndexWhere ci)
        _ -> pure ()
    _ -> pure ()

litColConstraint :: Bool -> (AST.Literal -> Bool) -> AST.ColumnConstraint -> State LitCollect ()
litColConstraint sp p = \case
    AST.ColumnConstraintNamed _ inner -> litColConstraint sp p inner
    AST.ColumnConstraintDefault e -> litExpr sp p e
    AST.ColumnConstraintCheck e -> litExpr sp p e
    AST.ColumnConstraintGenerated _ e -> litExpr sp p e
    AST.ColumnConstraintOnConflict inner _ -> litColConstraint sp p inner
    _ -> pure ()

litQuery :: Bool -> (AST.Literal -> Bool) -> AST.Query -> State LitCollect ()
litQuery sp p q = do
    forM_ (AST.queryWith q) \(L _ wc) ->
        forM_ (AST.withCtes wc) \(L _ c) -> case locValue (AST.cteBody c) of
            AST.CteQuery cq -> litQuery sp p (locValue cq)
            AST.CteStatement st -> collectLitStmt sp p (locValue st)
    litBody sp p (locValue (AST.queryBody q))
    forM_ (AST.queryOrderExpressions q) \e ->
        unless (sp && isBareLiteralExpr e) $ litExpr sp p e
    unless sp $ traverse_ (litExpr sp p) (AST.queryLimitExpressions q)

litBody :: Bool -> (AST.Literal -> Bool) -> AST.QueryBody -> State LitCollect ()
litBody sp p = \case
    AST.QueryBodySelect sc -> litSelect sp p sc
    AST.QueryBodyFrom sc -> litSelect sp p sc
    AST.QueryBodySet _ _ l r -> litBody sp p (locValue l) >> litBody sp p (locValue r)
    AST.QueryBodyValues rows -> traverse_ (traverse_ (litExpr sp p)) rows
    AST.QueryBodyParen q -> litQuery sp p (locValue q)
    _ -> pure ()

litSelect :: Bool -> (AST.Literal -> Bool) -> AST.SelectCore -> State LitCollect ()
litSelect sp p sc = do
    traverse_ (litFrom sp p) (AST.selectFrom sc)
    traverse_ (litExpr sp p . AST.selectItemExpr . locValue) (AST.selectItems sc)
    traverse_ (litExpr sp p) (AST.selectWhere sc)
    traverse_ (litExpr sp p . locValue) (AST.selectPrewhere sc)
    traverse_ (litGroup sp p . locValue) (AST.selectGroupBy sc)
    traverse_ (litExpr sp p) (AST.selectHaving sc)
    traverse_ (litExpr sp p . locValue) (AST.selectQualify sc)

litFrom :: Bool -> (AST.Literal -> Bool) -> AST.FromClause -> State LitCollect ()
litFrom sp p (AST.FromClause refs) = traverse_ (litRef sp p . locValue) refs

litRef :: Bool -> (AST.Literal -> Bool) -> AST.TableRef -> State LitCollect ()
litRef sp p tr = do
    case locValue (AST.tableRefSource tr) of
        AST.TableSourceSubquery q -> litQuery sp p (locValue q)
        AST.TableSourceParens fc -> litFrom sp p fc
        AST.TableSourceValues rows -> traverse_ (traverse_ (litExpr sp p)) rows
        AST.TableSourceFunction fc -> litFunc sp p (locValue fc)
        _ -> pure ()
    forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
        case AST.joinTarget jc of
            AST.JoinTargetTable rhs -> litRef sp p (locValue rhs)
            AST.JoinTargetArray _ -> pure ()
        case AST.joinConstraint jc of
            Just (AST.JoinOn e) -> litExpr sp p e
            _ -> pure ()

litGroup :: Bool -> (AST.Literal -> Bool) -> AST.GroupByItem -> State LitCollect ()
litGroup sp p = \case
    AST.GroupByExpr e -> unless (sp && isBareLiteralExpr e) $ litExpr sp p e
    AST.GroupByDirected e _ -> unless (sp && isBareLiteralExpr e) $ litExpr sp p e
    AST.GroupByParens xs -> traverse_ (litGroup sp p . locValue) xs
    AST.GroupByGroupingSets xs -> traverse_ (litGroup sp p . locValue) xs
    AST.GroupByRollup xs -> traverse_ (litGroup sp p . locValue) xs
    AST.GroupByCube xs -> traverse_ (litGroup sp p . locValue) xs

litFunc :: Bool -> (AST.Literal -> Bool) -> AST.FunctionCall -> State LitCollect ()
litFunc sp p fc = do
    traverse_ (litFuncArg sp p . locValue) (AST.functionParamArgs fc)
    traverse_ (litFuncArg sp p . locValue) (AST.functionArgs fc)
    traverse_ (litExpr sp p . AST.orderExpr . locValue) (AST.functionOrderBy fc)
    traverse_ (litExpr sp p) (AST.functionFilter fc)

litFuncArg :: Bool -> (AST.Literal -> Bool) -> AST.FunctionArg -> State LitCollect ()
litFuncArg sp p = \case
    AST.FunctionArgExpr e -> litExpr sp p e
    AST.FunctionArgNamed _ e -> litExpr sp p e
    AST.FunctionArgVariadic e -> litExpr sp p e
    AST.FunctionArgNulls e _ -> litExpr sp p e
    AST.FunctionArgStar -> pure ()

litExpr :: Bool -> (AST.Literal -> Bool) -> Located AST.Expr -> State LitCollect ()
litExpr sp p (L exprSpan node) = case node of
    AST.ExprLiteral lit -> recordLit p (L exprSpan lit)
    AST.ExprSubquery q -> litQuery sp p (locValue q)
    AST.ExprExists q -> litQuery sp p (locValue q)
    AST.ExprInSubquery _ _ e q -> litExpr sp p e >> litQuery sp p (locValue q)
    AST.ExprBinary _ l r -> litExpr sp p l >> litExpr sp p r
    AST.ExprUnary _ e -> litExpr sp p e
    AST.ExprParen e -> litExpr sp p e
    AST.ExprCast _ e _ -> litExpr sp p e
    AST.ExprCall fc -> litFunc sp p (locValue fc)
    AST.ExprCase ce -> do
        traverse_ (litExpr sp p) (AST.caseOperand ce)
        forM_ (AST.caseWhens ce) \(w, t) -> litExpr sp p w >> litExpr sp p t
        traverse_ (litExpr sp p) (AST.caseElse ce)
    AST.ExprBetween _ e lo hi -> litExpr sp p e >> litExpr sp p lo >> litExpr sp p hi
    AST.ExprInList _ e xs -> litExpr sp p e >> traverse_ (litExpr sp p) xs
    AST.ExprIsNull _ e -> litExpr sp p e
    AST.ExprIsTrue _ e -> litExpr sp p e
    AST.ExprIsFalse _ e -> litExpr sp p e
    AST.ExprIsUnknown _ e -> litExpr sp p e
    AST.ExprIsDistinct _ l r -> litExpr sp p l >> litExpr sp p r
    AST.ExprLike _ _ e pat mEsc -> litExpr sp p e >> litExpr sp p pat >> traverse_ (litExpr sp p) mEsc
    AST.ExprTuple xs -> traverse_ (litExpr sp p) xs
    AST.ExprArray xs -> traverse_ (litExpr sp p) xs
    AST.ExprSpecialFunc sf -> do
        traverse_ (litExpr sp p) (AST.specialFuncExprs sf)
        traverse_ (litExpr sp p . AST.orderExpr . locValue) (AST.specialFuncOrderBy sf)
        traverse_ (litExpr sp p) (AST.specialFuncFilter sf)
    _ -> pure ()

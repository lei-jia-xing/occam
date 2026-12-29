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
    anonymizeSQLWithCommit,
) where

import Control.Monad (forM_, unless, void, when)
import Control.Monad.Trans.State.Strict (State, execState, gets, modify')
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
    isCommentToken,
    isTriviaToken,
    lexSQLStrict,
 )
import Occam.Frontend.Parser (parseScriptUnits)
import Occam.Frontend.Span (ByteSpan (..), Located (..), isUtf8Boundary, spanEnd, spanStart)
import Occam.Frontend.Splitter (SplitUnit (..))
import Occam.Parser.Builtins (isDialectNiladicBuiltin)
import Occam.Parser.Dialect (DialectProfile (dialectGrammar), dialectProfile)
import Occam.Parser.Types (SQLDialect (..), defaultServerConfig)
import Occam.Pool (OraclePool, poolOracle, poolTrace)
import Occam.Trace.Runtime (recordIncumbentIfChanged)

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
    , anonSkippedStrings :: !Int
    , anonSkippedNumbers :: !Int
    , anonSkippedIdentifierPhases :: !Bool
    , anonRetainedComments :: !Bool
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
anonymizeSQL dialect pool =
    anonymizeSQLWithCommit dialect pool (recordIncumbentIfChanged (poolTrace pool))

{- | Like 'anonymizeSQL', invoking @onAccepted@ immediately after every
oracle-verified replacement so checkpoints survive mid-pass budget exhaustion.
-}
anonymizeSQLWithCommit ::
    SQLDialect ->
    OraclePool ->
    (ByteString -> IO ()) ->
    ByteString ->
    IO (ByteString, AnonymizeStats)
anonymizeSQLWithCommit dialect pool onAccepted initialSQL = do
    (finalSQL, stats) <-
        foldPhases (initialSQL, AnonymizeStats 0 0 0 0 0 False False) allAnonymizePhases
    pure (finalSQL, computeSkippedCoverage dialect finalSQL stats)
    where
        foldPhases state [] = pure state
        foldPhases (!sql, !stats) (phase : rest) = do
            let bundles = planAnonymizePhase dialect phase sql
            if null bundles
                then foldPhases (sql, stats) rest
                else do
                    (sql', stats') <- applyPhaseWithOracle pool onAccepted sql stats bundles
                    foldPhases (sql', stats') rest

applyPhaseWithOracle ::
    OraclePool ->
    (ByteString -> IO ()) ->
    ByteString ->
    AnonymizeStats ->
    [AnonymizeBundle] ->
    IO (ByteString, AnonymizeStats)
applyPhaseWithOracle pool onAccepted sql stats bundles =
    case bundles of
        [_] -> tryIndividually [] stats bundles
        _ ->
            case applySpanReplacements sql (concatMap abReplacements bundles) of
                Just batchCandidate
                    | batchCandidate /= sql -> do
                        accepted <- oracleAccepts (poolOracle pool) batchCandidate
                        let stats1 = stats {anonOracleCalls = anonOracleCalls stats + 1}
                        if accepted
                            then do
                                onAccepted batchCandidate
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
                                then do
                                    onAccepted candidate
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

isAnonStringRaw :: ByteString -> Bool
isAnonStringRaw raw =
    BS.length raw > 2
        && (case (BS.uncons raw, BS.unsnoc raw) of (Just (39, _), Just (_, 39)) -> True; _ -> False)
        && raw /= "'0'"
        && raw /= "'1'"
        && not (isCanonicalString raw)

isCanonicalInt :: Int -> ByteString -> Bool
isCanonicalInt upper raw = go 0 0
    where
        !len = BS.length raw
        go !i !acc
            | i >= len = acc >= 10 && acc <= upper
            | otherwise =
                let !d = fromIntegral (BS.index raw i) - 48
                    !next = acc * 10 + d
                 in d >= 0 && d <= 9 && next <= upper && go (i + 1) next

computeSkippedCoverage :: SQLDialect -> ByteString -> AnonymizeStats -> AnonymizeStats
computeSkippedCoverage dialect sql stats =
    case (parseScriptUnits profile sql, lexSQLStrict profile sql) of
        (Right units, Right toks) ->
            let parseOk = all (isJust . eitherToMaybe . snd) units
                skippedId = not parseOk || hasOpaqueUnit units || hasUnicodeEscapeIdent toks
                stmts = mapMaybe (fmap locValue . eitherToMaybe . snd) units
                usedNums = collectUsedNumbers toks
                canonicalUpper = 10 + Set.size usedNums - 1
                stringTokSpans =
                    Set.fromList
                        [ sp
                        | L sp (TokLiteral LitString raw) <- V.toList toks
                        , isAnonStringRaw raw
                        ]
                numTokSpans =
                    Set.fromList
                        [ sp
                        | L sp (TokLiteral LitNumber raw) <- V.toList toks
                        , isMultiDigitUnsigned raw
                        , not (isCanonicalInt canonicalUpper raw)
                        ]
                visitedStrSpans =
                    if parseOk
                        then
                            Set.fromList . concat . Map.elems . lcSpans $
                                execState
                                    ( traverse_
                                        (collectLitStmt False (\l -> AST.literalKind l == LitString && isAnonStringRaw (AST.literalRaw l)))
                                        stmts
                                    )
                                    (LitCollect [] Map.empty)
                        else Set.empty
                visitedNumSpans =
                    if parseOk
                        then
                            Set.fromList . concat . Map.elems . lcSpans $
                                execState
                                    ( traverse_
                                        ( collectLitStmt
                                            False
                                            (\l -> AST.literalKind l == LitNumber && isMultiDigitUnsigned (AST.literalRaw l))
                                        )
                                        stmts
                                    )
                                    (LitCollect [] Map.empty)
                        else Set.empty
                typeSpans = if parseOk then collectTypeNameSpans stmts else []
                inTypeSpan sp = any (\ts -> spanStart sp >= spanStart ts && spanEnd sp <= spanEnd ts) typeSpans
                skippedStrs = Set.size (Set.difference stringTokSpans visitedStrSpans)
                skippedNums =
                    Set.size $
                        Set.filter (not . inTypeSpan) (Set.difference numTokSpans visitedNumSpans)
             in stats
                    { anonSkippedStrings = skippedStrs
                    , anonSkippedNumbers = skippedNums
                    , anonSkippedIdentifierPhases = skippedId
                    , anonRetainedComments = V.any (isCommentToken . locValue) toks
                    }
        _ -> stats {anonSkippedIdentifierPhases = True}
    where
        profile = dialectProfile dialect

-- | Explicit stored values and conversion expressions in typed ALTER actions.
alterStoredValueExpressions :: AST.AlterAction -> [Located AST.Expr]
alterStoredValueExpressions = \case
    AST.AlterAlterColumn _ (AST.AlterSetDefault e) -> [e]
    AST.AlterAlterColumn _ (AST.AlterType _ mUsing) -> maybe [] pure mUsing
    AST.AlterDomainSetDefault e -> [e]
    AST.AlterDomainAddConstraint _ me -> maybe [] pure me
    _ -> []

-- | Expressions in the standard fixed PIVOT specification.
fixedPivotExpressions :: AST.FixedPivotSpec -> [Located AST.Expr]
fixedPivotExpressions spec = AST.fixedPivotAggregate spec : map fst (AST.fixedPivotEntries spec)

-- | Traverse the parsed macro defaults and body without guessing identifier bindings.
walkMacroValues ::
    (Applicative m) => (Located AST.Expr -> m ()) -> (AST.Query -> m ()) -> AST.CreateMacro -> m ()
walkMacroValues visitExpr visitQuery macro =
    traverse_ (traverse_ visitExpr . AST.macroParamDefault . locValue) (AST.createMacroParams macro)
        *> either (visitQuery . locValue) visitExpr (AST.createMacroBody macro)

collectTypeNameSpans :: [AST.Statement] -> [ByteSpan]
collectTypeNameSpans stmts = execState (traverse_ walkStmt stmts) []
    where
        record sp = modify' (sp :)
        walkStmt = \case
            AST.StatementQuery q -> walkQuery (locValue q)
            AST.StatementInsert (L _ ins) -> do
                traverse_ (walkWith . locValue) (AST.insertWith ins)
                case AST.insertSource ins of
                    AST.InsertValues _ rows -> traverse_ (traverse_ walkExprT) rows
                    AST.InsertSet assigns -> traverse_ (walkAssign . locValue) assigns
                    AST.InsertQuery q -> walkQuery (locValue q)
                    _ -> pure ()
                forM_ (AST.insertOnConflict ins) \(L _ oc) -> do
                    traverse_ (walkExprT . AST.indexKeyExpr . locValue) (AST.onConflictKeys oc)
                    traverse_ walkExprT (AST.onConflictWhere oc)
                    case AST.onConflictAction oc of
                        AST.OnConflictDoNothing -> pure ()
                        AST.OnConflictDoUpdate assigns mw ->
                            traverse_ (walkAssign . locValue) assigns >> traverse_ walkExprT mw
                traverse_ (traverse_ (walkAssign . locValue)) (AST.insertOnDuplicate ins)
                traverse_ (walkExprT . AST.selectItemExpr . locValue) (AST.insertReturning ins)
            AST.StatementUpdate (L _ upd) -> do
                traverse_ (walkWith . locValue) (AST.updateWith upd)
                walkFrom (AST.updateTargets upd)
                traverse_ walkFrom (AST.updateFrom upd)
                traverse_ (walkAssign . locValue) (AST.updateAssignments upd)
                traverse_ walkExprT (AST.dmlFilterExpressions (AST.updateFilter upd))
                traverse_ (walkExprT . AST.orderExpr . locValue) (AST.updateOrderBy upd)
                traverse_ (walkExprT . AST.selectItemExpr . locValue) (AST.updateReturning upd)
            AST.StatementDelete (L _ del) -> do
                traverse_ (walkWith . locValue) (AST.deleteWith del)
                traverse_ walkFrom (AST.deleteFromTables del)
                traverse_ walkFrom (AST.deleteUsing del)
                traverse_ walkExprT (AST.dmlFilterExpressions (AST.deleteFilter del))
                traverse_ (walkExprT . AST.orderExpr . locValue) (AST.deleteOrderBy del)
                traverse_ (walkExprT . AST.selectItemExpr . locValue) (AST.deleteReturning del)
            AST.StatementMerge (L _ mg) -> do
                traverse_ (walkWith . locValue) (AST.mergeWith mg)
                walkRef (locValue (AST.mergeSource mg))
                traverse_ walkExprT (AST.mergeMatchExpression (AST.mergeMatch mg))
                forM_ (AST.mergeClauses mg) \(L _ cl) -> do
                    traverse_ walkExprT (AST.mergeClauseCondition cl)
                    case AST.mergeClauseAction cl of
                        AST.MergeUpdate assigns -> traverse_ (walkAssign . locValue) assigns
                        AST.MergeInsert _ exprs -> traverse_ walkExprT exprs
                        _ -> pure ()
                traverse_ (walkExprT . AST.selectItemExpr . locValue) (AST.mergeReturning mg)
            AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
                AST.CreateTableObject ct -> do
                    forM_ (AST.createTableElements ct) \(L _ el) -> case el of
                        AST.TableElementColumn (L _ cd) -> forM_ (AST.columnType cd) (record . locSpan)
                        AST.TableElementSkippingIndex (L _ si) -> record (locSpan (AST.skippingIndexType si))
                        _ -> pure ()
                    forM_ (AST.createTableValues ct) \case
                        AST.TableExpression _ e -> walkExprT e
                        AST.TableProjectionQuery q -> walkQuery (locValue q)
                        AST.TableAsQuery q -> walkQuery (locValue q)
                AST.CreateViewObject cv -> case AST.createViewBody cv of
                    AST.ViewBodyQuery q -> walkQuery (locValue q)
                    AST.ViewBodyOpaque _ -> pure ()
                AST.CreateIndexObject ci -> do
                    traverse_ (walkExprT . AST.indexKeyExpr . locValue) (AST.createIndexKeys ci)
                    traverse_ walkExprT (AST.createIndexWhere ci)
                AST.CreateMacroObject macro -> walkMacroValues walkExprT walkQuery macro
                AST.CreateDomainObject dm -> do
                    record (locSpan (AST.createDomainType dm))
                    traverse_ walkExprT (AST.createDomainDefault dm)
                    traverse_ walkExprT (AST.createDomainChecks dm)
                AST.CreateTypeObject ty -> case AST.createTypeKind ty of
                    AST.CreateTypeComposite attrs ->
                        forM_ attrs \(L _ attr) -> record (locSpan (AST.typeAttrType attr))
                    AST.CreateTypeAlias tn -> record (locSpan tn)
                    AST.CreateTypeRange mtn _ -> forM_ mtn (record . locSpan)
                    _ -> pure ()
                _ -> pure ()
            AST.StatementAlter (L _ al) ->
                forM_ (AST.alterActions al) \(L _ act) -> do
                    traverse_ walkExprT (alterStoredValueExpressions act)
                    case act of
                        AST.AlterAddColumn _ cds _ ->
                            forM_ cds \(L _ cd) -> forM_ (AST.columnType cd) (record . locSpan)
                        AST.AlterModifyColumn cds _ ->
                            forM_ cds \(L _ cd) -> forM_ (AST.columnType cd) (record . locSpan)
                        AST.AlterChangeColumn _ (L _ cd) _ ->
                            forM_ (AST.columnType cd) (record . locSpan)
                        AST.AlterAlterColumn _ (AST.AlterType tn _) -> record (locSpan tn)
                        AST.AlterViewAsQuery q -> walkQuery (locValue q)
                        _ -> pure ()
            AST.StatementExplain (L _ ex) -> walkStmt (locValue (AST.explainStatement ex))
            AST.StatementPrepare (L _ pr) -> case AST.prepareSource pr of
                AST.PrepareStatement st -> walkStmt (locValue st)
                AST.PrepareExpression ex -> walkExprT ex
            AST.StatementCursor (L _ (AST.DeclareCursor _ _ _ q)) -> walkQuery (locValue q)
            _ -> pure ()
        walkAssign a = do
            traverse_ walkExprT (AST.assignmentTargetExpressions a)
            walkExprT (AST.assignValue a)
        walkWith wc = forM_ (AST.withItems wc) \(L _ item) -> case item of
            AST.WithCte c -> case locValue (AST.cteBody c) of
                AST.CteQuery q -> walkQuery (locValue q)
                AST.CteStatement st -> walkStmt (locValue st)
            AST.WithScalar ex _ -> walkExprT ex
        walkQuery q = do
            traverse_ (walkWith . locValue) (AST.queryWith q)
            walkBody (locValue (AST.queryBody q))
            traverse_ walkExprT (AST.queryOrderExpressions q)
            traverse_ walkExprT (AST.queryLimitExpressions q)
        walkBody = \case
            AST.QueryBodySelect sc -> walkSelect sc
            AST.QueryBodyFrom sc -> walkSelect sc
            AST.QueryBodySet _ _ l r -> walkBody (locValue l) >> walkBody (locValue r)
            AST.QueryBodyValues rows -> traverse_ (traverse_ walkExprT) rows
            AST.QueryBodyParen q -> walkQuery (locValue q)
            _ -> pure ()
        walkSelect sc = do
            traverse_ walkFrom (AST.selectFrom sc)
            case AST.selectQuantifier sc of
                AST.SelectDistinctOn exprs -> traverse_ walkExprT exprs
                _ -> pure ()
            traverse_ (walkExprT . AST.selectItemExpr . locValue) (AST.selectItems sc)
            traverse_ walkExprT (AST.selectWhere sc)
            traverse_ (walkExprT . locValue) (AST.selectPrewhere sc)
            traverse_ (walkGroupItem hooks . locValue) (AST.selectGroupBy sc)
            traverse_ walkExprT (AST.selectHaving sc)
            traverse_ (walkExprT . locValue) (AST.selectQualify sc)
            forM_ (AST.selectWindows sc) \(L _ wd) -> walkWindowSpec hooks (AST.windowDefSpec wd)
        walkFrom (AST.FromClause refs) = traverse_ (walkRef . locValue) refs
        walkRef tr = do
            walkSource (locValue (AST.tableRefSource tr))
            forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
                case AST.joinTarget jc of
                    AST.JoinTargetTable rhs -> walkRef (locValue rhs)
                    AST.JoinTargetArray items -> traverse_ (walkExprT . AST.arrayJoinExpr . locValue) items
                case AST.joinConstraint jc of
                    Just (AST.JoinOn e) -> walkExprT e
                    _ -> pure ()
        walkSource = \case
            AST.TableSourceSubquery q -> walkQuery (locValue q)
            AST.TableSourceParens fc -> walkFrom fc
            AST.TableSourceValues rows -> traverse_ (traverse_ walkExprT) rows
            AST.TableSourceFunction fc -> walkFuncCall hooks (locValue fc)
            AST.TableSourceSpecialFunc _ args -> traverse_ walkExprT args
            AST.TableSourceRowsFrom items -> traverse_ (walkFuncCall hooks . locValue . AST.rowsFromCall . locValue) items
            AST.TableSourceFixedPivot inner _ spec ->
                walkSource (locValue inner) >> traverse_ walkExprT (fixedPivotExpressions spec)
            AST.TableSourceUnpivot inner _ _ -> walkSource (locValue inner)
            AST.TableSourceSimplifiedPivot (L _ ps) ->
                walkRef (locValue (AST.pivotSource ps)) >> traverse_ walkExprT (AST.pivotExpressions ps)
            AST.TableSourceLateral inner -> walkSource (locValue inner)
            _ -> pure ()
        hooks =
            ExprHooks
                { ehOnExpr = \(L _ node) -> case node of
                    AST.ExprCast _ _ tn -> record (locSpan tn)
                    AST.ExprTypedQueryParam _ tn -> record (locSpan tn)
                    AST.ExprSpecialFunc sf -> forM_ (AST.specialFuncTypes sf) (record . locSpan)
                    _ -> pure ()
                , ehOnQuery = walkQuery
                , ehSkipPositional = False
                }
        walkExprT = walkExprLoc hooks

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
    [(Text, Text, [Located AST.NamePart])] ->
    [AnonymizeBundle]
buildIdBundles kind prefix initialUsed entries =
    reverse (third (foldl' step (initialUsed, 0 :: Int, []) entries))
    where
        third (_, _, c) = c
        nextName used !n =
            let candidate = prefix <> T.pack (show n)
             in if Set.member candidate used
                    then nextName used (n + 1)
                    else (TE.encodeUtf8 candidate, Set.insert candidate used, n + 1)
        step (!used, !cursor, !acc) (key, baseName, sites)
            | isCanonicalName prefix baseName = (used, cursor, acc)
            | otherwise =
                let (fresh, used', cursor') = nextName used cursor
                    reps =
                        dedupBySpan
                            [ SpanReplacement sp wrapped
                            | L sp np <- sites
                            , Just wrapped <- [formatNamePart np fresh]
                            ]
                    uniqueSiteCount = Set.size (Set.fromList (map locSpan sites))
                 in if length reps /= uniqueSiteCount || null reps
                        then (used, cursor, acc)
                        else (used', cursor', AnonymizeBundle kind key fresh reps : acc)

-- ---------------------------------------------------------------------------
-- Shared parameterized AST expression/window/group walkers
-- ---------------------------------------------------------------------------

data ExprHooks m = ExprHooks
    { ehOnExpr :: !(Located AST.Expr -> m ())
    , ehOnQuery :: !(AST.Query -> m ())
    , ehSkipPositional :: !Bool
    }

walkGroupItem :: (Monad m) => ExprHooks m -> AST.GroupByItem -> m ()
walkGroupItem h = \case
    AST.GroupByExpr e -> unless (ehSkipPositional h && isBareLiteralExpr e) $ walkExprLoc h e
    AST.GroupByDirected e _ -> unless (ehSkipPositional h && isBareLiteralExpr e) $ walkExprLoc h e
    AST.GroupByParens items -> traverse_ (walkGroupItem h . locValue) items
    AST.GroupByGroupingSets items -> traverse_ (walkGroupItem h . locValue) items
    AST.GroupByRollup items -> traverse_ (walkGroupItem h . locValue) items
    AST.GroupByCube items -> traverse_ (walkGroupItem h . locValue) items

walkWindowRef :: (Monad m) => ExprHooks m -> AST.WindowRef -> m ()
walkWindowRef h = \case
    AST.WindowRefName _ -> pure ()
    AST.WindowRefSpec spec -> walkWindowSpec h spec

walkWindowSpec :: (Monad m) => ExprHooks m -> AST.WindowSpec -> m ()
walkWindowSpec h spec = do
    traverse_ (walkExprLoc h) (AST.windowPartitionBy spec)
    traverse_ (walkExprLoc h . AST.orderExpr . locValue) (AST.windowOrderBy spec)
    forM_ (AST.windowFrame spec) \wf -> do
        walkWindowBound h (AST.windowFrameStart wf)
        traverse_ (walkWindowBound h) (AST.windowFrameEnd wf)

walkWindowBound :: (Monad m) => ExprHooks m -> AST.WindowBound -> m ()
walkWindowBound h = \case
    AST.BoundPreceding e -> walkExprLoc h e
    AST.BoundFollowing e -> walkExprLoc h e
    _ -> pure ()

walkFuncCall :: (Monad m) => ExprHooks m -> AST.FunctionCall -> m ()
walkFuncCall h fc = do
    traverse_ (walkFuncArg h . locValue) (AST.functionParamArgs fc)
    traverse_ (walkFuncArg h . locValue) (AST.functionArgs fc)
    traverse_ (walkExprLoc h . AST.orderExpr . locValue) (AST.functionOrderBy fc)
    traverse_ (walkExprLoc h) (AST.functionSeparator fc)
    unless (ehSkipPositional h) $
        forM_ (AST.functionLimit fc) \(L _ fl) -> do
            walkExprLoc h (AST.funcLimitFirst fl)
            traverse_ (walkExprLoc h) (AST.funcLimitSecond fl)
    traverse_ (walkExprLoc h . AST.orderExpr . locValue) (AST.functionWithinGroup fc)
    traverse_ (walkExprLoc h) (AST.functionFilter fc)
    traverse_ (walkWindowRef h) (AST.functionOver fc)

walkFuncArg :: (Monad m) => ExprHooks m -> AST.FunctionArg -> m ()
walkFuncArg h = \case
    AST.FunctionArgExpr e -> walkExprLoc h e
    AST.FunctionArgNamed _ e -> walkExprLoc h e
    AST.FunctionArgVariadic e -> walkExprLoc h e
    AST.FunctionArgNulls e _ -> walkExprLoc h e
    AST.FunctionArgStar -> pure ()

walkExprLoc :: (Monad m) => ExprHooks m -> Located AST.Expr -> m ()
walkExprLoc h lexpr@(L _ node) = do
    ehOnExpr h lexpr
    case node of
        AST.ExprSubquery q -> ehOnQuery h (locValue q)
        AST.ExprExists q -> ehOnQuery h (locValue q)
        AST.ExprArrayQuery q -> ehOnQuery h (locValue q)
        AST.ExprInSubquery _ _ e q -> walkExprLoc h e >> ehOnQuery h (locValue q)
        AST.ExprSubscript b i1 i2 i3 -> do
            walkExprLoc h b
            traverse_ (walkExprLoc h) i1
            traverse_ (walkExprLoc h) i2
            traverse_ (walkExprLoc h) i3
        AST.ExprField e _ -> walkExprLoc h e
        AST.ExprFieldIndex e _ -> walkExprLoc h e
        AST.ExprFieldStar e -> walkExprLoc h e
        AST.ExprCollate e _ -> walkExprLoc h e
        AST.ExprQuantified _ _ l r -> walkExprLoc h l >> walkExprLoc h r
        AST.ExprUnary _ e -> walkExprLoc h e
        AST.ExprBinary _ l r -> walkExprLoc h l >> walkExprLoc h r
        AST.ExprParen e -> walkExprLoc h e
        AST.ExprCast _ e _ -> walkExprLoc h e
        AST.ExprCastExpr e t -> walkExprLoc h e >> walkExprLoc h t
        AST.ExprCall fc -> walkFuncCall h (locValue fc)
        AST.ExprCase ce -> do
            traverse_ (walkExprLoc h) (AST.caseOperand ce)
            forM_ (AST.caseWhens ce) \(w, t) -> walkExprLoc h w >> walkExprLoc h t
            traverse_ (walkExprLoc h) (AST.caseElse ce)
        AST.ExprBetween _ e lo hi -> walkExprLoc h e >> walkExprLoc h lo >> walkExprLoc h hi
        AST.ExprInList _ e xs -> walkExprLoc h e >> traverse_ (walkExprLoc h) xs
        AST.ExprIsNull _ e -> walkExprLoc h e
        AST.ExprIsTrue _ e -> walkExprLoc h e
        AST.ExprIsFalse _ e -> walkExprLoc h e
        AST.ExprIsUnknown _ e -> walkExprLoc h e
        AST.ExprIsDistinct _ l r -> walkExprLoc h l >> walkExprLoc h r
        AST.ExprLike _ _ e p mEsc -> do
            walkExprLoc h e
            walkExprLoc h p
            traverse_ (walkExprLoc h) mEsc
        AST.ExprTuple xs -> traverse_ (walkExprLoc h) xs
        AST.ExprArray xs -> traverse_ (walkExprLoc h) xs
        AST.ExprLambda _ body -> walkExprLoc h body
        AST.ExprKeyValues _ kvs -> forM_ kvs \(k, v) -> walkExprLoc h k >> walkExprLoc h v
        AST.ExprIsNormalized _ _ e -> walkExprLoc h e
        AST.ExprWildcardModifier base _ replaces _ -> do
            walkExprLoc h base
            forM_ replaces \(e, _) -> walkExprLoc h e
        AST.ExprWildcardApply base fn _ -> walkExprLoc h base >> walkExprLoc h fn
        AST.ExprListComprehension body _ list mCond -> do
            walkExprLoc h body
            walkExprLoc h list
            traverse_ (walkExprLoc h) mCond
        AST.ExprSpecialFunc sf -> do
            traverse_ (walkExprLoc h) (AST.specialFuncExprs sf)
            traverse_ (walkExprLoc h . AST.orderExpr . locValue) (AST.specialFuncOrderBy sf)
            traverse_ (walkExprLoc h) (AST.specialFuncFilter sf)
            traverse_ (walkWindowRef h) (AST.specialFuncOver sf)
        _ -> pure ()

walkExpr :: (Monad m) => ExprHooks m -> AST.Expr -> m ()
walkExpr h expr = walkExprLoc h (L (ByteSpan 0 0) expr)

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
            [ (relKeyLabel key, base, sites)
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
    forM_ (AST.withItems wc) \(L _ item) -> case item of
        AST.WithCte c -> case locValue (AST.cteBody c) of
            AST.CteQuery q -> visitQueryRel dialect profile rules defs innerShadowed (locValue q)
            AST.CteStatement st -> collectRelRefs dialect profile rules defs innerShadowed (locValue st)
        AST.WithScalar ex _ -> visitExprRel dialect profile rules defs innerShadowed (locValue ex)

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
    AST.TableSourceFixedPivot inner _ spec -> do
        visitTableSourceRel dialect profile rules defs shadowed (locValue inner)
        traverse_ (visitExprRel dialect profile rules defs shadowed . locValue) (fixedPivotExpressions spec)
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

relHooks ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    ExprHooks (State RelCollect)
relHooks dialect profile rules defs shadowed =
    ExprHooks
        { ehOnExpr = \(L _ node) -> case node of
            AST.ExprColumn (L _ (AST.Name parts))
                | length parts >= 2 -> case reverse parts of
                    (_ : qual : rest) ->
                        recordRelRefIfDef dialect rules defs shadowed (AST.Name (reverse (qual : rest)))
                    _ -> pure ()
            AST.ExprQualifiedStar (L _ qName) ->
                recordRelRefIfDef dialect rules defs shadowed qName
            _ -> pure ()
        , ehOnQuery = visitQueryRel dialect profile rules defs shadowed
        , ehSkipPositional = False
        }

visitGroupItemRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.GroupByItem ->
    State RelCollect ()
visitGroupItemRel dialect profile rules defs shadowed =
    walkGroupItem (relHooks dialect profile rules defs shadowed)

visitWindowSpecRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.WindowSpec ->
    State RelCollect ()
visitWindowSpecRel dialect profile rules defs shadowed =
    walkWindowSpec (relHooks dialect profile rules defs shadowed)

visitFuncCallRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.FunctionCall ->
    State RelCollect ()
visitFuncCallRel dialect profile rules defs shadowed =
    walkFuncCall (relHooks dialect profile rules defs shadowed)

visitExprRel ::
    SQLDialect ->
    DialectProfile ->
    IdentifierRules ->
    Set [Text] ->
    Set Text ->
    AST.Expr ->
    State RelCollect ()
visitExprRel dialect profile rules defs shadowed =
    walkExpr (relHooks dialect profile rules defs shadowed)

-- ---------------------------------------------------------------------------
-- Phase 2: CTEs (q0, q1, ...)
-- ---------------------------------------------------------------------------

planCTEs :: IdentifierRules -> Set Text -> [AST.Statement] -> [AnonymizeBundle]
planCTEs rules usedNames stmts =
    buildIdBundles AnonCTE "q" usedNames [(sk, stripScopeKey sk, sites) | (sk, sites) <- entries]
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
    AST.StatementMerge (L _ mg) -> do
        env' <- maybe (pure env) (collectCteWith rules env . locValue) (AST.mergeWith mg)
        let localShadow =
                Set.union
                    (aliasShadowSet rules (AST.mergeTargetAlias mg))
                    (aliasShadowSet rules (AST.tableRefAlias (locValue (AST.mergeSource mg))))
            exprEnv = shadowMap localShadow env'
        collectCteRef rules env' (locValue (AST.mergeSource mg))
        traverse_ (collectCteExpr rules exprEnv . locValue) (AST.mergeMatchExpression (AST.mergeMatch mg))
        forM_ (AST.mergeClauses mg) \(L _ cl) -> do
            traverse_ (collectCteExpr rules exprEnv . locValue) (AST.mergeClauseCondition cl)
            case AST.mergeClauseAction cl of
                AST.MergeUpdate assigns -> traverse_ (collectCteExpr rules exprEnv . locValue . AST.assignValue . locValue) assigns
                AST.MergeInsert _ exprs -> traverse_ (collectCteExpr rules exprEnv . locValue) exprs
                _ -> pure ()
        traverse_
            (collectCteExpr rules exprEnv . locValue . AST.selectItemExpr . locValue)
            (AST.mergeReturning mg)
    AST.StatementExplain (L _ ex) -> collectCteStmt rules env (locValue (AST.explainStatement ex))
    AST.StatementPrepare (L _ pr) -> case AST.prepareSource pr of
        AST.PrepareStatement st -> collectCteStmt rules env (locValue st)
        AST.PrepareExpression ex -> collectCteExpr rules env (locValue ex)
    AST.StatementCursor (L _ (AST.DeclareCursor _ _ _ q)) -> collectCteQuery rules env (locValue q)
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
        then forM_ (AST.withItems wc) \(L _ item) -> case item of
            AST.WithCte c -> visitBody innerEnv c
            AST.WithScalar ex _ -> collectCteExpr rules innerEnv (locValue ex)
        else do
            let step (accEnv, !n) (L _ item) = case item of
                    AST.WithCte c -> do
                        visitBody accEnv c
                        let L sp np = AST.cteName c
                            rawKey = foldPart rules IdentRelation np
                            scopeKey = rawKey <> "@" <> T.pack (show (spanStart sp)) <> "#" <> T.pack (show n)
                        pure (Map.insert rawKey scopeKey accEnv, n + 1)
                    AST.WithScalar ex _ -> do
                        collectCteExpr rules accEnv (locValue ex)
                        pure (accEnv, n)
            foldM_ step (outerEnv, 0 :: Int) (AST.withItems wc)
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

scopedNameHooks ::
    IdentifierRules ->
    Map Text Text ->
    (AST.Query -> State (Map Text [Located AST.NamePart]) ()) ->
    ExprHooks (State (Map Text [Located AST.NamePart]))
scopedNameHooks rules env onQuery =
    ExprHooks
        { ehOnExpr = \(L _ node) -> case node of
            AST.ExprColumn (L _ (AST.Name [lp@(L _ np), _])) ->
                forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
                    modify' (addReplacement sk lp)
            AST.ExprQualifiedStar (L _ (AST.Name [lp@(L _ np)])) ->
                forM_ (Map.lookup (foldPart rules IdentRelation np) env) \sk ->
                    modify' (addReplacement sk lp)
            _ -> pure ()
        , ehOnQuery = onQuery
        , ehSkipPositional = False
        }

collectCteGroup ::
    IdentifierRules -> Map Text Text -> AST.GroupByItem -> State (Map Text [Located AST.NamePart]) ()
collectCteGroup rules env = walkGroupItem (scopedNameHooks rules env (collectCteQuery rules env))

collectCteWindowSpec ::
    IdentifierRules -> Map Text Text -> AST.WindowSpec -> State (Map Text [Located AST.NamePart]) ()
collectCteWindowSpec rules env = walkWindowSpec (scopedNameHooks rules env (collectCteQuery rules env))

collectCteFunc ::
    IdentifierRules -> Map Text Text -> AST.FunctionCall -> State (Map Text [Located AST.NamePart]) ()
collectCteFunc rules env = walkFuncCall (scopedNameHooks rules env (collectCteQuery rules env))

collectCteExpr ::
    IdentifierRules -> Map Text Text -> AST.Expr -> State (Map Text [Located AST.NamePart]) ()
collectCteExpr rules env = walkExpr (scopedNameHooks rules env (collectCteQuery rules env))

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
    buildIdBundles AnonAlias "a" usedNames [(sk, stripScopeKey sk, sites) | (sk, sites) <- entries]
    where
        entries = Map.toAscList (execState (traverse_ (collectAliasStmt rules Map.empty) stmts) Map.empty)

collectAliasWith ::
    IdentifierRules -> Map Text Text -> AST.WithClause -> State (Map Text [Located AST.NamePart]) ()
collectAliasWith rules env wc =
    forM_ (AST.withItems wc) \(L _ item) -> case item of
        AST.WithCte c -> case locValue (AST.cteBody c) of
            AST.CteQuery cq -> collectAliasQuery rules env (locValue cq)
            AST.CteStatement st -> collectAliasStmt rules env (locValue st)
        AST.WithScalar ex _ -> collectAliasExpr rules env (locValue ex)

collectAliasStmt ::
    IdentifierRules -> Map Text Text -> AST.Statement -> State (Map Text [Located AST.NamePart]) ()
collectAliasStmt rules env = \case
    AST.StatementQuery q -> collectAliasQuery rules env (locValue q)
    AST.StatementInsert (L _ ins) -> do
        traverse_ (collectAliasWith rules env . locValue) (AST.insertWith ins)
        case AST.insertSource ins of
            AST.InsertValues _ rows -> traverse_ (traverse_ (collectAliasExpr rules env . locValue)) rows
            AST.InsertSet assigns -> traverse_ (collectAliasExpr rules env . locValue . AST.assignValue . locValue) assigns
            AST.InsertQuery q -> collectAliasQuery rules env (locValue q)
            _ -> pure ()
        forM_ (AST.insertOnConflict ins) \(L _ oc) -> do
            traverse_ (collectAliasExpr rules env . locValue) (AST.onConflictWhere oc)
            case AST.onConflictAction oc of
                AST.OnConflictDoNothing -> pure ()
                AST.OnConflictDoUpdate assigns mw -> do
                    traverse_ (collectAliasExpr rules env . locValue . AST.assignValue . locValue) assigns
                    traverse_ (collectAliasExpr rules env . locValue) mw
        traverse_
            (traverse_ (collectAliasExpr rules env . locValue . AST.assignValue . locValue))
            (AST.insertOnDuplicate ins)
        traverse_
            (collectAliasExpr rules env . locValue . AST.selectItemExpr . locValue)
            (AST.insertReturning ins)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> traverse_ (collectAliasQuery rules env . locValue) (AST.createTableAs ct)
        AST.CreateViewObject cv -> case AST.createViewBody cv of
            AST.ViewBodyQuery q -> collectAliasQuery rules env (locValue q)
            AST.ViewBodyOpaque _ -> pure ()
        _ -> pure ()
    AST.StatementUpdate (L _ upd) -> do
        traverse_ (collectAliasWith rules env . locValue) (AST.updateWith upd)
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
        traverse_ (collectAliasWith rules env . locValue) (AST.deleteWith del)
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
    AST.StatementMerge (L _ mg) -> do
        traverse_ (collectAliasWith rules env . locValue) (AST.mergeWith mg)
        let tEnv = case AST.mergeTargetAlias mg of
                Just (L _ al) ->
                    let L sp np = AST.aliasName al
                        k = foldPart rules IdentRelation np
                        sk = k <> "@" <> T.pack (show (spanStart sp))
                     in Map.insert k sk env
                Nothing -> env
        forM_ (AST.mergeTargetAlias mg) \(L _ al) ->
            let lp@(L _ np) = AST.aliasName al
             in forM_ (Map.lookup (foldPart rules IdentRelation np) tEnv) \sk ->
                    modify' (addReplacement sk lp)
        let sEnv = collectDirectFromAliasDefs rules tEnv (AST.FromClause [AST.mergeSource mg])
        registerAliasFrom rules env sEnv (AST.FromClause [AST.mergeSource mg])
        traverse_ (collectAliasExpr rules sEnv . locValue) (AST.mergeMatchExpression (AST.mergeMatch mg))
        forM_ (AST.mergeClauses mg) \(L _ cl) -> do
            traverse_ (collectAliasExpr rules sEnv . locValue) (AST.mergeClauseCondition cl)
            case AST.mergeClauseAction cl of
                AST.MergeUpdate assigns -> traverse_ (collectAliasExpr rules sEnv . locValue . AST.assignValue . locValue) assigns
                AST.MergeInsert _ exprs -> traverse_ (collectAliasExpr rules sEnv . locValue) exprs
                _ -> pure ()
        traverse_
            (collectAliasExpr rules sEnv . locValue . AST.selectItemExpr . locValue)
            (AST.mergeReturning mg)
    AST.StatementExplain (L _ ex) -> collectAliasStmt rules env (locValue (AST.explainStatement ex))
    AST.StatementPrepare (L _ pr) -> case AST.prepareSource pr of
        AST.PrepareStatement st -> collectAliasStmt rules env (locValue st)
        AST.PrepareExpression ex -> collectAliasExpr rules env (locValue ex)
    AST.StatementCursor (L _ (AST.DeclareCursor _ _ _ q)) -> collectAliasQuery rules env (locValue q)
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
        forM_ (AST.withItems wc) (visitItem . locValue)
    let tailEnv = case locValue (AST.queryBody q) of
            AST.QueryBodySelect sc ->
                maybe env (collectDirectFromAliasDefs rules env) (AST.selectFrom sc)
            AST.QueryBodyFrom sc ->
                maybe env (collectDirectFromAliasDefs rules env) (AST.selectFrom sc)
            _ -> env
    collectAliasBody rules env (locValue (AST.queryBody q))
    traverse_ (collectAliasExpr rules tailEnv . locValue) (AST.queryOrderExpressions q)
    where
        visitItem = \case
            AST.WithCte c -> case locValue (AST.cteBody c) of
                AST.CteQuery cq -> collectAliasQuery rules env (locValue cq)
                AST.CteStatement st -> collectAliasStmt rules env (locValue st)
            AST.WithScalar ex _ -> collectAliasExpr rules env (locValue ex)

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
collectAliasGroup rules env = walkGroupItem (scopedNameHooks rules env (collectAliasQuery rules env))

collectAliasWindowSpec ::
    IdentifierRules -> Map Text Text -> AST.WindowSpec -> State (Map Text [Located AST.NamePart]) ()
collectAliasWindowSpec rules env = walkWindowSpec (scopedNameHooks rules env (collectAliasQuery rules env))

collectAliasFunc ::
    IdentifierRules -> Map Text Text -> AST.FunctionCall -> State (Map Text [Located AST.NamePart]) ()
collectAliasFunc rules env = walkFuncCall (scopedNameHooks rules env (collectAliasQuery rules env))

collectAliasExpr ::
    IdentifierRules -> Map Text Text -> AST.Expr -> State (Map Text [Located AST.NamePart]) ()
collectAliasExpr rules env = walkExpr (scopedNameHooks rules env (collectAliasQuery rules env))

-- ---------------------------------------------------------------------------
-- Phase 4: Unambiguously owned user-table columns (c0, c1, ...)
-- ---------------------------------------------------------------------------

data ColSource
    = ColSourceTable ![Text]
    | ColSourceDerived !(Map Text [Text])
    | ColSourceExternal
    | ColSourceAmbiguous
    deriving (Eq, Show)

data ColScope = ColScope
    { csBindings :: !(Map [Text] ColSource)
    , csSources :: ![ColSource]
    , csCtes :: !(Map Text (Map Text [Text]))
    , csOuter :: !(Maybe ColScope)
    }

emptyColScope :: ColScope
emptyColScope = ColScope Map.empty [] Map.empty Nothing

data ColCollect = ColCollect
    { ccDefs :: !(Map Text (Set [Text]))
    , ccTableCols :: !(Map [Text] (Set Text))
    , ccOrder :: ![Text]
    , ccBlocked :: !(Set Text)
    , ccViews :: !(Map [Text] (Map Text [Text]))
    , ccRefs :: !(Map ([Text], Text) [Located AST.NamePart])
    }

planColumns ::
    SQLDialect -> DialectProfile -> IdentifierRules -> Set Text -> [AST.Statement] -> [AnonymizeBundle]
planColumns dialect profile rules usedNames stmts =
    buildIdBundles AnonColumn "c" usedNames eligible
    where
        initState = ColCollect Map.empty Map.empty [] Set.empty Map.empty Map.empty
        collected = execState (traverse_ (collectColDef dialect rules) stmts) initState
        uniqueColOwners =
            Map.fromList
                [ (colKey, owner)
                | (colKey, owners) <- Map.toList (ccDefs collected)
                , not (Set.member colKey (ccBlocked collected))
                , not (isDialectNiladicBuiltin (dialectGrammar profile) (TE.encodeUtf8 (T.toUpper colKey)))
                , [owner] <- [Set.toList owners]
                ]
        finalState =
            execState
                (traverse_ (collectColRefs dialect rules (ccTableCols collected) uniqueColOwners emptyColScope) stmts)
                collected
        eligible =
            [ (colKey, colKey, sites)
            | colKey <- reverse (ccOrder collected)
            , Just owner <- [Map.lookup colKey uniqueColOwners]
            , Just sites <- [Map.lookup (owner, colKey) (ccRefs finalState)]
            , not (null sites)
            ]

collectColDef :: SQLDialect -> IdentifierRules -> AST.Statement -> State ColCollect ()
collectColDef dialect rules = \case
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> do
            let mRel = foldedRelKey dialect rules (locValue (AST.createTableName ct))
                skip =
                    isJust (AST.createTableAs ct)
                        || isJust (AST.createTablePartitionOf ct)
                        || isJust (AST.createTableStructureSource ct)
                        || any (isLike . locValue) (AST.createTableElements ct)
                        || case mRel of
                            Just (_, _, False) -> False
                            _ -> True
                tblKey = maybe [] (\(_, fullKey, _) -> fullKey) mRel
            forM_ (AST.createTableElements ct) \(L _ elemNode) -> case elemNode of
                AST.TableElementColumn (L _ cd) ->
                    let lp@(L _ np) = AST.columnName cd
                        ck = foldPart rules IdentColumn np
                     in if skip
                            then modify' \s -> s {ccBlocked = Set.insert ck (ccBlocked s)}
                            else modify' \s ->
                                let owners = Map.findWithDefault Set.empty ck (ccDefs s)
                                    seen = Map.member ck (ccDefs s)
                                    cols = Map.findWithDefault Set.empty tblKey (ccTableCols s)
                                 in s
                                        { ccDefs = Map.insert ck (Set.insert tblKey owners) (ccDefs s)
                                        , ccTableCols = Map.insert tblKey (Set.insert ck cols) (ccTableCols s)
                                        , ccOrder = if seen then ccOrder s else ck : ccOrder s
                                        , ccRefs = addReplacement (tblKey, ck) lp (ccRefs s)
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
        blockAliasesFrom rules (AST.updateTargets upd)
        traverse_ (blockAliasesFrom rules) (AST.updateFrom upd)
    AST.StatementDelete (L _ del) -> do
        traverse_ (blockAliasesWith rules . locValue) (AST.deleteWith del)
        traverse_ (blockAliasesFrom rules) (AST.deleteFromTables del)
        traverse_ (blockAliasesFrom rules) (AST.deleteUsing del)
    AST.StatementMerge (L _ mg) -> do
        traverse_ (blockAliasesWith rules . locValue) (AST.mergeWith mg)
        blockAliasesFrom rules (AST.FromClause [AST.mergeSource mg])
    AST.StatementExplain (L _ ex) -> collectColDef dialect rules (locValue (AST.explainStatement ex))
    AST.StatementPrepare (L _ pr) -> case AST.prepareSource pr of
        AST.PrepareStatement st -> collectColDef dialect rules (locValue st)
        AST.PrepareExpression _ -> pure ()
    AST.StatementCursor (L _ (AST.DeclareCursor _ _ _ q)) -> blockAliasesQuery rules (locValue q)
    _ -> pure ()
    where
        isLike (AST.TableElementConstraint (L _ AST.TableConstraintLike {})) = True
        isLike _ = False
        blockColName k = modify' \s -> s {ccBlocked = Set.insert k (ccBlocked s)}

blockAliasesWith :: IdentifierRules -> AST.WithClause -> State ColCollect ()
blockAliasesWith rules wc =
    forM_ (AST.withItems wc) \(L _ item) -> case item of
        AST.WithCte c -> do
            forM_ (AST.cteColumns c) \(L _ np) ->
                modify' \s -> s {ccBlocked = Set.insert (foldPart rules IdentColumn np) (ccBlocked s)}
            case locValue (AST.cteBody c) of
                AST.CteQuery q -> blockAliasesQuery rules (locValue q)
                AST.CteStatement _ -> pure ()
        AST.WithScalar _ (L _ np) ->
            modify' \s -> s {ccBlocked = Set.insert (foldPart rules IdentColumn np) (ccBlocked s)}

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

recordOwnedCol ::
    IdentifierRules -> Map Text [Text] -> [Text] -> Located AST.NamePart -> State ColCollect ()
recordOwnedCol rules owners targetTbl lp@(L _ np) =
    let ck = foldPart rules IdentColumn np
     in when (Map.lookup ck owners == Just targetTbl) $
            modify' \s -> s {ccRefs = addReplacement (targetTbl, ck) lp (ccRefs s)}

mergeColBinding :: ColSource -> ColSource -> ColSource
mergeColBinding a b
    | a == b = a
    | otherwise = ColSourceAmbiguous

insertColBinding :: [Text] -> ColSource -> Map [Text] ColSource -> Map [Text] ColSource
insertColBinding = Map.insertWith mergeColBinding

mergeColBindings :: Map [Text] ColSource -> Map [Text] ColSource -> Map [Text] ColSource
mergeColBindings = Map.unionWith mergeColBinding

singleTableScope ::
    IdentifierRules -> Maybe [Text] -> Maybe (Located AST.Alias) -> [Text] -> ColScope -> ColScope
singleTableScope rules mTbl mAlias extraAliases outer = case mTbl of
    Nothing -> outer
    Just tblKey ->
        let src = ColSourceTable tblKey
            baseBindings = case mAlias of
                Just (L _ al) ->
                    let effSrc = if null (AST.aliasColumns al) then src else ColSourceExternal
                     in Map.singleton [foldPart rules IdentRelation (locValue (AST.aliasName al))] effSrc
                Nothing ->
                    let b1 = Map.singleton tblKey src
                     in if length tblKey > 1
                            then insertColBinding [relKeyBase tblKey] src b1
                            else b1
            withExtras =
                foldl'
                    (\acc a -> insertColBinding [foldText rules IdentRelation False a] src acc)
                    baseBindings
                    extraAliases
         in ColScope
                { csBindings = withExtras
                , csSources = [src]
                , csCtes = csCtes outer
                , csOuter = Just outer
                }

knownUserTableKey ::
    SQLDialect -> IdentifierRules -> Map [Text] (Set Text) -> AST.Name -> Maybe [Text]
knownUserTableKey dialect rules tableCols name = case foldedRelKey dialect rules name of
    Just (_, relKey, False) | Map.member relKey tableCols -> Just relKey
    _ -> Nothing

stripDefaultSchema :: SQLDialect -> [Text] -> Maybe [Text]
stripDefaultSchema dialect = \case
    [schema, tbl]
        | dialect `elem` [SQLite, DuckDB] && schema == "main" -> Just [tbl]
        | dialect == PostgreSQL && schema == "public" -> Just [tbl]
    _ -> Nothing

lookupColQualifier :: SQLDialect -> [Text] -> ColScope -> Maybe ColSource
lookupColQualifier dialect qk sc =
    case Map.lookup qk (csBindings sc) of
        Just src -> Just src
        Nothing ->
            case stripDefaultSchema dialect qk >>= (`Map.lookup` csBindings sc) of
                Just src@(ColSourceTable tbl) | length tbl == 1 -> Just src
                _ -> csOuter sc >>= lookupColQualifier dialect qk

sourceOwnsCol :: Map Text [Text] -> Text -> ColSource -> Maybe [Text]
sourceOwnsCol owners ck = \case
    ColSourceTable tbl
        | Map.lookup ck owners == Just tbl -> Just tbl
        | otherwise -> Nothing
    ColSourceDerived derived -> Map.lookup ck derived
    ColSourceExternal -> Nothing
    ColSourceAmbiguous -> Nothing

sourceColMap :: Map [Text] (Set Text) -> Map Text [Text] -> ColSource -> Map Text [Text]
sourceColMap tableCols owners = \case
    ColSourceTable tbl ->
        Map.fromList
            [ (ck, tbl)
            | ck <- Set.toList (Map.findWithDefault Set.empty tbl tableCols)
            , Map.lookup ck owners == Just tbl
            ]
    ColSourceDerived derived -> derived
    ColSourceExternal -> Map.empty
    ColSourceAmbiguous -> Map.empty

resolveUnqualifiedCol :: Map Text [Text] -> Text -> ColScope -> Maybe [Text]
resolveUnqualifiedCol owners ck sc =
    case ownersHere of
        [tbl] -> Just tbl
        _ : _ -> Nothing
        [] -> csOuter sc >>= resolveUnqualifiedCol owners ck
    where
        ownersHere =
            Set.toList $
                Set.fromList
                    [ tbl
                    | src <- csSources sc
                    , Just tbl <- [sourceOwnsCol owners ck src]
                    ]

resolveColTarget ::
    SQLDialect ->
    IdentifierRules ->
    Map Text [Text] ->
    ColScope ->
    AST.Name ->
    Maybe ([Text], Text, Located AST.NamePart)
resolveColTarget dialect rules owners scope (AST.Name parts) = case reverse parts of
    [] -> Nothing
    [lp@(L _ np)] ->
        let ck = foldPart rules IdentColumn np
         in (,ck,lp) <$> resolveUnqualifiedCol owners ck scope
    (lp@(L _ np) : revQual) ->
        let ck = foldPart rules IdentColumn np
            qk = map (foldPart rules IdentRelation . locValue) (reverse revQual)
         in case lookupColQualifier dialect qk scope of
                Just src -> (,ck,lp) <$> sourceOwnsCol owners ck src
                Nothing -> Nothing

recordResolvedCol ::
    SQLDialect ->
    IdentifierRules ->
    Map Text [Text] ->
    ColScope ->
    AST.Name ->
    State ColCollect ()
recordResolvedCol dialect rules owners scope name =
    forM_ (resolveColTarget dialect rules owners scope name) \(tbl, _, lp) ->
        recordOwnedCol rules owners tbl lp

collectColRefs ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.Statement ->
    State ColCollect ()
collectColRefs dialect rules tableCols owners outerScope = \case
    AST.StatementQuery q -> do
        _ <- colQuery dialect rules tableCols owners outerScope (locValue q)
        pure ()
    AST.StatementInsert (L _ ins) -> do
        withScope <-
            maybe
                (pure outerScope)
                (colWith dialect rules tableCols owners outerScope . locValue)
                (AST.insertWith ins)
        let mTbl = knownUserTableKey dialect rules tableCols (locValue (AST.insertTable ins))
            targetScope = singleTableScope rules mTbl (AST.insertAlias ins) [] withScope
        forM_ mTbl \tbl -> traverse_ (recordOwnedCol rules owners tbl) (AST.insertColumns ins)
        case AST.insertSource ins of
            AST.InsertValues _ rows ->
                traverse_ (traverse_ (colExpr dialect rules tableCols owners withScope . locValue)) rows
            AST.InsertSet assigns ->
                traverse_ (colAssign dialect rules tableCols owners targetScope targetScope . locValue) assigns
            AST.InsertQuery q -> do
                _ <- colQuery dialect rules tableCols owners withScope (locValue q)
                pure ()
            _ -> pure ()
        traverse_
            (colOnConflict dialect rules tableCols owners mTbl targetScope . locValue)
            (AST.insertOnConflict ins)
        traverse_
            (traverse_ (colAssign dialect rules tableCols owners targetScope targetScope . locValue))
            (AST.insertOnDuplicate ins)
        traverse_
            (colExpr dialect rules tableCols owners targetScope . locValue . AST.selectItemExpr . locValue)
            (AST.insertReturning ins)
    AST.StatementUpdate (L _ upd) -> do
        withScope <-
            maybe
                (pure outerScope)
                (colWith dialect rules tableCols owners outerScope . locValue)
                (AST.updateWith upd)
        targetScope <- colFrom dialect rules tableCols owners withScope (AST.updateTargets upd)
        fullScope <-
            maybe
                (pure targetScope)
                (colFromExtend dialect rules tableCols owners targetScope)
                (AST.updateFrom upd)
        traverse_
            (colAssign dialect rules tableCols owners targetScope fullScope . locValue)
            (AST.updateAssignments upd)
        traverse_
            (colExpr dialect rules tableCols owners fullScope . locValue)
            (AST.dmlFilterExpressions (AST.updateFilter upd))
        traverse_
            (colExpr dialect rules tableCols owners fullScope . locValue . AST.orderExpr . locValue)
            (AST.updateOrderBy upd)
        traverse_
            (colExpr dialect rules tableCols owners fullScope . locValue . AST.selectItemExpr . locValue)
            (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> do
        withScope <-
            maybe
                (pure outerScope)
                (colWith dialect rules tableCols owners outerScope . locValue)
                (AST.deleteWith del)
        let mTbl = knownUserTableKey dialect rules tableCols (locValue (AST.deleteTable del))
            delScope = singleTableScope rules mTbl (AST.deleteAlias del) [] withScope
        scope1 <-
            maybe
                (pure delScope)
                (colFromExtend dialect rules tableCols owners delScope)
                (AST.deleteFromTables del)
        fullScope <-
            maybe
                (pure scope1)
                (colFromExtend dialect rules tableCols owners scope1)
                (AST.deleteUsing del)
        traverse_
            (colExpr dialect rules tableCols owners fullScope . locValue)
            (AST.dmlFilterExpressions (AST.deleteFilter del))
        traverse_
            (colExpr dialect rules tableCols owners fullScope . locValue . AST.orderExpr . locValue)
            (AST.deleteOrderBy del)
        traverse_
            (colExpr dialect rules tableCols owners fullScope . locValue . AST.selectItemExpr . locValue)
            (AST.deleteReturning del)
    AST.StatementMerge (L _ mg) -> do
        withScope <-
            maybe
                (pure outerScope)
                (colWith dialect rules tableCols owners outerScope . locValue)
                (AST.mergeWith mg)
        let mTbl = knownUserTableKey dialect rules tableCols (locValue (AST.mergeTarget mg))
            targetScope = singleTableScope rules mTbl (AST.mergeTargetAlias mg) [] withScope
        fullScope <-
            colFromExtend dialect rules tableCols owners targetScope (AST.FromClause [AST.mergeSource mg])
        traverse_
            (colExpr dialect rules tableCols owners fullScope . locValue)
            (AST.mergeMatchExpression (AST.mergeMatch mg))
        forM_ (AST.mergeClauses mg) \(L _ cl) -> do
            traverse_
                (colExpr dialect rules tableCols owners fullScope . locValue)
                (AST.mergeClauseCondition cl)
            case AST.mergeClauseAction cl of
                AST.MergeUpdate assigns ->
                    traverse_ (colAssign dialect rules tableCols owners targetScope fullScope . locValue) assigns
                AST.MergeInsert cols exprs -> do
                    forM_ mTbl \tbl -> traverse_ (recordOwnedCol rules owners tbl) cols
                    traverse_ (colExpr dialect rules tableCols owners fullScope . locValue) exprs
                _ -> pure ()
        traverse_
            (colExpr dialect rules tableCols owners fullScope . locValue . AST.selectItemExpr . locValue)
            (AST.mergeReturning mg)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> do
            let mTbl = knownUserTableKey dialect rules tableCols (locValue (AST.createTableName ct))
                tblScope = singleTableScope rules mTbl Nothing [] outerScope
            forM_ (AST.createTableElements ct) \(L _ el) -> case el of
                AST.TableElementColumn (L _ cd) ->
                    forM_ (AST.columnConstraints cd) \(L _ cc) ->
                        colConstraint dialect rules tableCols owners tblScope cc
                AST.TableElementConstraint (L _ tc) ->
                    colTableConstraint dialect rules tableCols owners mTbl tblScope tc
                _ -> pure ()
            forM_ (AST.createTableValues ct) \case
                AST.TableProjectionQuery q -> void (colQuery dialect rules tableCols owners tblScope (locValue q))
                AST.TableAsQuery q -> void (colQuery dialect rules tableCols owners outerScope (locValue q))
                AST.TableExpression role e
                    | role `elem` [AST.SkippingIndexExpr, AST.PartitionKeyExpr] ->
                        colExpr dialect rules tableCols owners tblScope (locValue e)
                _ -> pure ()
        AST.CreateIndexObject ci -> do
            let mTbl = knownUserTableKey dialect rules tableCols (locValue (AST.createIndexTable ci))
                idxScope = singleTableScope rules mTbl Nothing [] outerScope
            traverse_
                (colExpr dialect rules tableCols owners idxScope . locValue . AST.indexKeyExpr . locValue)
                (AST.createIndexKeys ci)
            forM_ mTbl \tbl -> traverse_ (recordOwnedCol rules owners tbl) (AST.createIndexIncludes ci)
            traverse_ (colExpr dialect rules tableCols owners idxScope . locValue) (AST.createIndexWhere ci)
        AST.CreateViewObject cv -> case AST.createViewBody cv of
            AST.ViewBodyQuery q -> do
                derived <- colQuery dialect rules tableCols owners outerScope (locValue q)
                when (null (AST.createViewColumns cv)) $
                    case foldedRelKey dialect rules (locValue (AST.createViewName cv)) of
                        Just (_, vk, False) -> modify' \s -> s {ccViews = Map.insert vk derived (ccViews s)}
                        _ -> pure ()
            AST.ViewBodyOpaque _ -> pure ()
        AST.CreateTriggerObject tr -> do
            let mTbl = knownUserTableKey dialect rules tableCols (locValue (AST.createTriggerTable tr))
                trScope = singleTableScope rules mTbl Nothing ["new", "old"] outerScope
            forM_ (AST.createTriggerEvents tr) \(L _ ev) -> case ev of
                AST.CreateTriggerUpdateOf cols ->
                    forM_ mTbl \tbl -> traverse_ (recordOwnedCol rules owners tbl) cols
                _ -> pure ()
            traverse_ (colExpr dialect rules tableCols owners trScope . locValue) (AST.createTriggerWhen tr)
        AST.CreatePolicyObject pol -> do
            let mTbl = knownUserTableKey dialect rules tableCols (locValue (AST.createPolicyTable pol))
                polScope = singleTableScope rules mTbl Nothing [] outerScope
            traverse_ (colExpr dialect rules tableCols owners polScope . locValue) (AST.createPolicyUsing pol)
            traverse_
                (colExpr dialect rules tableCols owners polScope . locValue)
                (AST.createPolicyWithCheck pol)
        AST.CreateRuleObject rl -> do
            let mTbl = knownUserTableKey dialect rules tableCols (locValue (AST.createRuleTable rl))
                rlScope = singleTableScope rules mTbl Nothing ["new", "old"] outerScope
            traverse_ (colExpr dialect rules tableCols owners rlScope . locValue) (AST.createRuleWhere rl)
            traverse_
                (collectColRefs dialect rules tableCols owners rlScope . locValue)
                (AST.createRuleAction rl)
        _ -> pure ()
    AST.StatementAlter (L _ al) -> do
        let mTbl =
                if AST.alterObject al == AST.AlterObjectTable
                    then knownUserTableKey dialect rules tableCols (locValue (AST.alterTable al))
                    else Nothing
            alScope = singleTableScope rules mTbl Nothing [] outerScope
        forM_ (AST.alterActions al) \(L _ act) -> case act of
            AST.AlterDropColumn _ col _ -> forM_ mTbl \tbl -> recordOwnedCol rules owners tbl col
            AST.AlterRenameColumn oldCol _ -> forM_ mTbl \tbl -> recordOwnedCol rules owners tbl oldCol
            AST.AlterAlterColumn col _ -> do
                forM_ mTbl \tbl -> recordOwnedCol rules owners tbl col
                traverse_
                    (colExpr dialect rules tableCols owners alScope . locValue)
                    (alterStoredValueExpressions act)
            AST.AlterAddConstraint _ (L _ tc) ->
                colTableConstraint dialect rules tableCols owners mTbl alScope tc
            AST.AlterAddNotValid (L _ tc) ->
                colTableConstraint dialect rules tableCols owners mTbl alScope tc
            AST.AlterViewAsQuery q -> do
                _ <- colQuery dialect rules tableCols owners outerScope (locValue q)
                pure ()
            _ -> pure ()
    AST.StatementExplain (L _ ex) ->
        collectColRefs dialect rules tableCols owners outerScope (locValue (AST.explainStatement ex))
    AST.StatementPrepare (L _ pr) -> case AST.prepareSource pr of
        AST.PrepareStatement st -> collectColRefs dialect rules tableCols owners outerScope (locValue st)
        AST.PrepareExpression ex -> colExpr dialect rules tableCols owners outerScope (locValue ex)
    AST.StatementCursor (L _ (AST.DeclareCursor _ _ _ q)) -> do
        _ <- colQuery dialect rules tableCols owners outerScope (locValue q)
        pure ()
    _ -> pure ()

colConstraint ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.ColumnConstraint ->
    State ColCollect ()
colConstraint dialect rules tableCols owners scope = \case
    AST.ColumnConstraintNamed _ inner -> colConstraint dialect rules tableCols owners scope inner
    AST.ColumnConstraintDefault e -> colExpr dialect rules tableCols owners scope (locValue e)
    AST.ColumnConstraintCheck e -> colExpr dialect rules tableCols owners scope (locValue e)
    AST.ColumnConstraintReferences (L _ fk) ->
        forM_ (knownUserTableKey dialect rules tableCols (locValue (AST.foreignKeyTable fk))) \refTbl ->
            traverse_ (recordOwnedCol rules owners refTbl) (AST.foreignKeyColumns fk)
    AST.ColumnConstraintGenerated _ e -> colExpr dialect rules tableCols owners scope (locValue e)
    AST.ColumnConstraintOnConflict inner _ -> colConstraint dialect rules tableCols owners scope inner
    _ -> pure ()

colTableConstraint ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    Maybe [Text] ->
    ColScope ->
    AST.TableConstraint ->
    State ColCollect ()
colTableConstraint dialect rules tableCols owners mTbl scope = \case
    AST.TableConstraintPrimaryKey _ keys ->
        traverse_
            (colExpr dialect rules tableCols owners scope . locValue . AST.indexKeyExpr . locValue)
            keys
    AST.TableConstraintUnique _ keys ->
        traverse_
            (colExpr dialect rules tableCols owners scope . locValue . AST.indexKeyExpr . locValue)
            keys
    AST.TableConstraintIndex _ keys ->
        traverse_
            (colExpr dialect rules tableCols owners scope . locValue . AST.indexKeyExpr . locValue)
            keys
    AST.TableConstraintForeignKey _ cols (L _ fk) -> do
        forM_ mTbl \tbl -> traverse_ (recordOwnedCol rules owners tbl) cols
        forM_ (knownUserTableKey dialect rules tableCols (locValue (AST.foreignKeyTable fk))) \refTbl ->
            traverse_ (recordOwnedCol rules owners refTbl) (AST.foreignKeyColumns fk)
    AST.TableConstraintCheck _ e -> colExpr dialect rules tableCols owners scope (locValue e)
    _ -> pure ()

colOnConflict ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    Maybe [Text] ->
    ColScope ->
    AST.OnConflictClause ->
    State ColCollect ()
colOnConflict dialect rules tableCols owners mTbl targetScope oc = do
    traverse_
        (colExpr dialect rules tableCols owners targetScope . locValue . AST.indexKeyExpr . locValue)
        (AST.onConflictKeys oc)
    traverse_ (colExpr dialect rules tableCols owners targetScope . locValue) (AST.onConflictWhere oc)
    case AST.onConflictAction oc of
        AST.OnConflictDoNothing -> pure ()
        AST.OnConflictDoUpdate assigns mWhere -> do
            let conflictScope = case mTbl of
                    Just tbl ->
                        targetScope
                            { csBindings =
                                insertColBinding
                                    [foldText rules IdentRelation False "excluded"]
                                    (ColSourceTable tbl)
                                    (csBindings targetScope)
                            }
                    Nothing -> targetScope
            traverse_ (colAssign dialect rules tableCols owners targetScope conflictScope . locValue) assigns
            traverse_ (colExpr dialect rules tableCols owners conflictScope . locValue) mWhere

colAssign ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    ColScope ->
    AST.Assignment ->
    State ColCollect ()
colAssign dialect rules tableCols owners targetScope exprScope a = do
    forM_ (AST.assignmentTargetNames a) \(L _ name) ->
        recordResolvedCol dialect rules owners targetScope name
    traverse_
        (colExpr dialect rules tableCols owners exprScope . locValue)
        (AST.assignmentTargetExpressions a)
    colExpr dialect rules tableCols owners exprScope (locValue (AST.assignValue a))

colWith ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.WithClause ->
    State ColCollect ColScope
colWith dialect rules tableCols owners outerScope wc =
    foldlM step outerScope (AST.withItems wc)
    where
        foldlM _ z [] = pure z
        foldlM f z (x : xs) = f z x >>= \z' -> foldlM f z' xs
        step accScope (L _ (AST.WithScalar ex _)) = do
            colExpr dialect rules tableCols owners accScope (locValue ex)
            pure accScope
        step accScope (L _ (AST.WithCte c)) = do
            let cteKey = foldPart rules IdentRelation (locValue (AST.cteName c))
                hasExplicitCols = not (null (AST.cteColumns c))
            derived <- case locValue (AST.cteBody c) of
                AST.CteQuery (L _ cq)
                    | AST.withRecursive wc
                    , AST.QueryBodySet _ _ l r <- locValue (AST.queryBody cq) -> do
                        withScope <-
                            maybe
                                (pure accScope)
                                (colWith dialect rules tableCols owners accScope . locValue)
                                (AST.queryWith cq)
                        (derivedL, _) <- colBody dialect rules tableCols owners withScope (locValue l)
                        let exposedBase = if hasExplicitCols then Map.empty else derivedL
                            recScope = withScope {csCtes = Map.insert cteKey exposedBase (csCtes withScope)}
                        _ <- colBody dialect rules tableCols owners recScope (locValue r)
                        traverse_
                            (colExpr dialect rules tableCols owners recScope . locValue)
                            (AST.queryOrderExpressions cq)
                        traverse_
                            (colExpr dialect rules tableCols owners recScope . locValue)
                            (AST.queryLimitExpressions cq)
                        pure derivedL
                AST.CteQuery cq -> colQuery dialect rules tableCols owners accScope (locValue cq)
                AST.CteStatement st -> do
                    collectColRefs dialect rules tableCols owners accScope (locValue st)
                    pure Map.empty
            let exposed = if hasExplicitCols then Map.empty else derived
            pure accScope {csCtes = Map.insert cteKey exposed (csCtes accScope)}

colQuery ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.Query ->
    State ColCollect (Map Text [Text])
colQuery dialect rules tableCols owners outerScope q = do
    withScope <-
        maybe
            (pure outerScope)
            (colWith dialect rules tableCols owners outerScope . locValue)
            (AST.queryWith q)
    (derived, orderScope) <-
        colBody dialect rules tableCols owners withScope (locValue (AST.queryBody q))
    traverse_
        (colExpr dialect rules tableCols owners orderScope . locValue)
        (AST.queryOrderExpressions q)
    traverse_
        (colExpr dialect rules tableCols owners withScope . locValue)
        (AST.queryLimitExpressions q)
    pure derived

colBody ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.QueryBody ->
    State ColCollect (Map Text [Text], ColScope)
colBody dialect rules tableCols owners scope = \case
    AST.QueryBodySelect sc -> colSelect dialect rules tableCols owners scope sc
    AST.QueryBodyFrom sc -> colSelect dialect rules tableCols owners scope sc
    AST.QueryBodySet _ _ l r -> do
        (derivedL, _) <- colBody dialect rules tableCols owners scope (locValue l)
        _ <- colBody dialect rules tableCols owners scope (locValue r)
        pure (derivedL, scope)
    AST.QueryBodyValues rows -> do
        traverse_ (traverse_ (colExpr dialect rules tableCols owners scope . locValue)) rows
        pure (Map.empty, scope)
    AST.QueryBodyTable (L _ name) _ -> do
        src <- resolveTableNameSource dialect rules tableCols scope name
        pure (sourceColMap tableCols owners src, scope)
    AST.QueryBodyParen q -> do
        derived <- colQuery dialect rules tableCols owners scope (locValue q)
        pure (derived, scope)

colSelect ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.SelectCore ->
    State ColCollect (Map Text [Text], ColScope)
colSelect dialect rules tableCols owners outerScope sc = do
    localScope <-
        maybe
            (pure outerScope)
            (colFrom dialect rules tableCols owners outerScope)
            (AST.selectFrom sc)
    case AST.selectQuantifier sc of
        AST.SelectDistinctOn exprs ->
            traverse_ (colExpr dialect rules tableCols owners localScope . locValue) exprs
        _ -> pure ()
    traverse_
        (colExpr dialect rules tableCols owners localScope . locValue . AST.selectItemExpr . locValue)
        (AST.selectItems sc)
    traverse_ (colExpr dialect rules tableCols owners localScope . locValue) (AST.selectWhere sc)
    traverse_
        (colExpr dialect rules tableCols owners localScope . locValue . locValue)
        (AST.selectPrewhere sc)
    traverse_ (colGroup dialect rules tableCols owners localScope . locValue) (AST.selectGroupBy sc)
    traverse_ (colExpr dialect rules tableCols owners localScope . locValue) (AST.selectHaving sc)
    traverse_
        (colExpr dialect rules tableCols owners localScope . locValue . locValue)
        (AST.selectQualify sc)
    forM_ (AST.selectWindows sc) \(L _ wd) ->
        colWindowSpec dialect rules tableCols owners localScope (AST.windowDefSpec wd)
    let derived =
            foldl' (collectProjected localScope) Map.empty (AST.selectItems sc)
    pure (derived, localScope)
    where
        collectProjected localScope acc (L _ item)
            | isJust (AST.selectItemAlias item) = acc
            | otherwise = case locValue (AST.selectItemExpr item) of
                AST.ExprStar ->
                    foldl'
                        (\m src -> Map.union m (sourceColMap tableCols owners src))
                        acc
                        (csSources localScope)
                AST.ExprQualifiedStar (L _ qName) ->
                    let qk = map (foldPart rules IdentRelation . locValue) (AST.nameParts qName)
                     in case lookupColQualifier dialect qk localScope of
                            Just src -> Map.union acc (sourceColMap tableCols owners src)
                            Nothing -> acc
                AST.ExprColumn (L _ name) ->
                    case resolveColTarget dialect rules owners localScope name of
                        Just (tbl, ck, _) -> Map.insert ck tbl acc
                        Nothing -> acc
                _ -> acc

colHooks ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    ExprHooks (State ColCollect)
colHooks dialect rules tableCols owners scope =
    ExprHooks
        { ehOnExpr = \(L _ node) -> case node of
            AST.ExprColumn (L _ name) -> recordResolvedCol dialect rules owners scope name
            _ -> pure ()
        , ehOnQuery = \q -> do
            _ <- colQuery dialect rules tableCols owners scope q
            pure ()
        , ehSkipPositional = False
        }

colWindowSpec ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.WindowSpec ->
    State ColCollect ()
colWindowSpec dialect rules tableCols owners scope =
    walkWindowSpec (colHooks dialect rules tableCols owners scope)

resolveTableNameSource ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    ColScope ->
    AST.Name ->
    State ColCollect ColSource
resolveTableNameSource dialect rules tableCols scope name@(AST.Name parts) =
    case parts of
        [L _ np]
            | Just cteCols <- Map.lookup (foldPart rules IdentRelation np) (csCtes scope) ->
                pure (ColSourceDerived cteCols)
        _ -> case foldedRelKey dialect rules name of
            Just (_, relKey, False)
                | Map.member relKey tableCols -> pure (ColSourceTable relKey)
                | otherwise -> do
                    views <- gets ccViews
                    pure $ maybe ColSourceExternal ColSourceDerived (Map.lookup relKey views)
            _ -> pure ColSourceExternal

colFrom ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.FromClause ->
    State ColCollect ColScope
colFrom dialect rules tableCols owners outerScope (AST.FromClause refs) = do
    (bindings, sources) <- foldRefs outerScope (Map.empty, []) refs
    pure
        ColScope
            { csBindings = bindings
            , csSources = sources
            , csCtes = csCtes outerScope
            , csOuter = Just outerScope
            }
    where
        foldRefs _ acc [] = pure acc
        foldRefs base (bAcc, sAcc) (L _ tr : more) = do
            let curScope =
                    ColScope
                        { csBindings = bAcc
                        , csSources = sAcc
                        , csCtes = csCtes base
                        , csOuter = Just base
                        }
            (bNew, sNew) <- colRef dialect rules tableCols owners base curScope tr
            foldRefs base (mergeColBindings bAcc bNew, sAcc ++ sNew) more

colFromExtend ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.FromClause ->
    State ColCollect ColScope
colFromExtend dialect rules tableCols owners baseScope (AST.FromClause refs) = do
    (bindings, sources) <- foldRefs (csBindings baseScope, csSources baseScope) refs
    pure baseScope {csBindings = bindings, csSources = sources}
    where
        foldRefs acc [] = pure acc
        foldRefs (bAcc, sAcc) (L _ tr : more) = do
            let curScope = baseScope {csBindings = bAcc, csSources = sAcc}
            (bNew, sNew) <- colRef dialect rules tableCols owners baseScope curScope tr
            foldRefs (mergeColBindings bAcc bNew, sAcc ++ sNew) more

colRef ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    ColScope ->
    AST.TableRef ->
    State ColCollect (Map [Text] ColSource, [ColSource])
colRef dialect rules tableCols owners outerScope lateralScope tr = do
    (lhsBindings, lhsSources) <-
        bindSource outerScope (AST.tableRefAlias tr) (locValue (AST.tableRefSource tr))
    foldJoins (lhsBindings, lhsSources) (AST.tableRefJoins tr)
    where
        bindSource srcScope mAlias = \case
            AST.TableSourceName (L _ name) -> do
                src <- resolveTableNameSource dialect rules tableCols srcScope name
                pure (bindingsForName name mAlias src)
            AST.TableSourceSubquery q -> do
                derived <- colQuery dialect rules tableCols owners srcScope (locValue q)
                pure (bindingsForAnon mAlias (ColSourceDerived derived))
            AST.TableSourceParens fc -> do
                sc <- colFrom dialect rules tableCols owners srcScope fc
                pure (csBindings sc, csSources sc)
            AST.TableSourceLateral (L _ inner) ->
                bindSource lateralScope mAlias inner
            AST.TableSourceValues rows -> do
                traverse_ (traverse_ (colExpr dialect rules tableCols owners srcScope . locValue)) rows
                pure (bindingsForAnon mAlias ColSourceExternal)
            AST.TableSourceFunction fc -> do
                colFunc dialect rules tableCols owners lateralScope (locValue fc)
                pure (bindingsForAnon mAlias ColSourceExternal)
            AST.TableSourceSpecialFunc _ args -> do
                traverse_ (colExpr dialect rules tableCols owners lateralScope . locValue) args
                pure (bindingsForAnon mAlias ColSourceExternal)
            AST.TableSourceRowsFrom items -> do
                traverse_
                    (colFunc dialect rules tableCols owners lateralScope . locValue . AST.rowsFromCall . locValue)
                    items
                pure (bindingsForAnon mAlias ColSourceExternal)
            AST.TableSourceFixedPivot inner _ _ -> bindSource srcScope mAlias (locValue inner)
            AST.TableSourceUnpivot inner _ _ -> bindSource srcScope mAlias (locValue inner)
            AST.TableSourceSimplifiedPivot (L _ ps) -> do
                (b, s) <-
                    colRef dialect rules tableCols owners srcScope lateralScope (locValue (AST.pivotSource ps))
                let pivotScope = outerScope {csBindings = b, csSources = s, csOuter = Just outerScope}
                traverse_ (colExpr dialect rules tableCols owners pivotScope . locValue) (AST.pivotExpressions ps)
                pure (bindingsForAnon mAlias ColSourceExternal)

        bindingsForName name mAlias src = case mAlias of
            Just (L _ al) ->
                let effSrc = if null (AST.aliasColumns al) then src else ColSourceExternal
                    ak = [foldPart rules IdentRelation (locValue (AST.aliasName al))]
                 in (Map.singleton ak effSrc, [effSrc])
            Nothing -> case foldedRelKey dialect rules name of
                Just (_, relKey, _) ->
                    let b1 = Map.singleton relKey src
                        b2 =
                            if length relKey > 1
                                then insertColBinding [relKeyBase relKey] src b1
                                else b1
                     in (b2, [src])
                Nothing -> (Map.empty, [src])

        bindingsForAnon mAlias src = case mAlias of
            Just (L _ al) ->
                let effSrc = if null (AST.aliasColumns al) then src else ColSourceExternal
                    ak = [foldPart rules IdentRelation (locValue (AST.aliasName al))]
                 in (Map.singleton ak effSrc, [effSrc])
            Nothing -> (Map.empty, [src])

        foldJoins acc [] = pure acc
        foldJoins (bAcc, sAcc) (L _ jc : more) = do
            let curScope =
                    ColScope
                        { csBindings = mergeColBindings (csBindings lateralScope) bAcc
                        , csSources = csSources lateralScope ++ sAcc
                        , csCtes = csCtes outerScope
                        , csOuter = Just outerScope
                        }
            (bNext, sNext) <- case AST.joinTarget jc of
                AST.JoinTargetTable rhs -> do
                    (rb, rs) <- colRef dialect rules tableCols owners outerScope curScope (locValue rhs)
                    pure (mergeColBindings bAcc rb, sAcc ++ rs)
                AST.JoinTargetArray items -> do
                    traverse_
                        (colExpr dialect rules tableCols owners curScope . locValue . AST.arrayJoinExpr . locValue)
                        items
                    pure (bAcc, sAcc)
            let joinScope =
                    ColScope
                        { csBindings = mergeColBindings (csBindings lateralScope) bNext
                        , csSources = csSources lateralScope ++ sNext
                        , csCtes = csCtes outerScope
                        , csOuter = Just outerScope
                        }
            case AST.joinConstraint jc of
                Just (AST.JoinOn e) -> colExpr dialect rules tableCols owners joinScope (locValue e)
                Just (AST.JoinUsing cols) ->
                    forM_ cols \lp ->
                        unless (ColSourceExternal `elem` sNext) $
                            recordResolvedCol dialect rules owners joinScope (AST.Name [lp])
                Nothing -> pure ()
            foldJoins (bNext, sNext) more

colGroup ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.GroupByItem ->
    State ColCollect ()
colGroup dialect rules tableCols owners scope =
    walkGroupItem (colHooks dialect rules tableCols owners scope)

colFunc ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.FunctionCall ->
    State ColCollect ()
colFunc dialect rules tableCols owners scope =
    walkFuncCall (colHooks dialect rules tableCols owners scope)

colExpr ::
    SQLDialect ->
    IdentifierRules ->
    Map [Text] (Set Text) ->
    Map Text [Text] ->
    ColScope ->
    AST.Expr ->
    State ColCollect ()
colExpr dialect rules tableCols owners scope =
    walkExpr (colHooks dialect rules tableCols owners scope)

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
        isAnonString lit = AST.literalKind lit == LitString && isAnonStringRaw (AST.literalRaw lit)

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
    reverse (third (foldl' step (usedNums, 10 :: Int, []) ordered))
    where
        third (_, _, c) = c
        !canonicalUpper = 10 + Set.size usedNums - 1
        collected = execState (traverse_ (collectLitStmt True isAnonNum) stmts) (LitCollect [] Map.empty)
        ordered =
            [ (raw, spans)
            | raw <- reverse (lcOrder collected)
            , Just spans <- [Map.lookup raw (lcSpans collected)]
            ]
        isAnonNum lit =
            let raw = AST.literalRaw lit
             in AST.literalKind lit == LitNumber
                    && isMultiDigitUnsigned raw
                    && not (isCanonicalInt canonicalUpper raw)
        step (!used, !cursor, !acc) (raw, spans) =
            let (fresh, used', cursor') = nextInt used cursor
                reps = [SpanReplacement sp fresh | sp <- Set.toList (Set.fromList spans)]
             in (used', cursor', AnonymizeBundle AnonNumber (TE.decodeUtf8With lenientDecode raw) fresh reps : acc)
        nextInt used !n =
            let candidate = BSC.pack (show n)
             in if Set.member candidate used
                    then nextInt used (n + 1)
                    else (candidate, Set.insert candidate used, n + 1)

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

litWith :: Bool -> (AST.Literal -> Bool) -> AST.WithClause -> State LitCollect ()
litWith skipPositions p wc =
    forM_ (AST.withItems wc) \(L _ item) -> case item of
        AST.WithCte c -> do
            case locValue (AST.cteBody c) of
                AST.CteQuery q -> litQuery skipPositions p (locValue q)
                AST.CteStatement st -> collectLitStmt skipPositions p (locValue st)
            forM_ (AST.cteCycle c) \(L _ cyc) -> case cyc of
                AST.PostgreSQLCteCycle _ _ (Just (mVal, dVal)) _ ->
                    litExpr skipPositions p mVal >> litExpr skipPositions p dVal
                _ -> pure ()
        AST.WithScalar ex _ -> litExpr skipPositions p ex

litAssign :: Bool -> (AST.Literal -> Bool) -> AST.Assignment -> State LitCollect ()
litAssign skipPositions p a = do
    traverse_ (litExpr skipPositions p) (AST.assignmentTargetExpressions a)
    litExpr skipPositions p (AST.assignValue a)

collectLitStmt :: Bool -> (AST.Literal -> Bool) -> AST.Statement -> State LitCollect ()
collectLitStmt skipPositions p = \case
    AST.StatementQuery q -> litQuery skipPositions p (locValue q)
    AST.StatementInsert (L _ ins) -> do
        traverse_ (litWith skipPositions p . locValue) (AST.insertWith ins)
        case AST.insertSource ins of
            AST.InsertValues _ rows -> traverse_ (traverse_ (litExpr skipPositions p)) rows
            AST.InsertSet assigns -> traverse_ (litAssign skipPositions p . locValue) assigns
            AST.InsertQuery q -> litQuery skipPositions p (locValue q)
            _ -> pure ()
        forM_ (AST.insertOnConflict ins) \(L _ oc) -> do
            traverse_ (litExpr skipPositions p . AST.indexKeyExpr . locValue) (AST.onConflictKeys oc)
            traverse_ (litExpr skipPositions p) (AST.onConflictWhere oc)
            case AST.onConflictAction oc of
                AST.OnConflictDoNothing -> pure ()
                AST.OnConflictDoUpdate assigns mw -> do
                    traverse_ (litAssign skipPositions p . locValue) assigns
                    traverse_ (litExpr skipPositions p) mw
        traverse_
            (traverse_ (litAssign skipPositions p . locValue))
            (AST.insertOnDuplicate ins)
        traverse_ (litExpr skipPositions p . AST.selectItemExpr . locValue) (AST.insertReturning ins)
    AST.StatementUpdate (L _ upd) -> do
        traverse_ (litWith skipPositions p . locValue) (AST.updateWith upd)
        litFrom skipPositions p (AST.updateTargets upd)
        traverse_ (litFrom skipPositions p) (AST.updateFrom upd)
        traverse_ (litAssign skipPositions p . locValue) (AST.updateAssignments upd)
        traverse_ (litExpr skipPositions p) (AST.dmlFilterExpressions (AST.updateFilter upd))
        forM_ (AST.updateOrderBy upd) \(L _ oi) ->
            unless (skipPositions && isBareLiteralExpr (AST.orderExpr oi)) $
                litExpr skipPositions p (AST.orderExpr oi)
        traverse_ (litExpr skipPositions p . AST.selectItemExpr . locValue) (AST.updateReturning upd)
    AST.StatementDelete (L _ del) -> do
        traverse_ (litWith skipPositions p . locValue) (AST.deleteWith del)
        traverse_ (litFrom skipPositions p) (AST.deleteFromTables del)
        traverse_ (litFrom skipPositions p) (AST.deleteUsing del)
        traverse_ (litExpr skipPositions p) (AST.dmlFilterExpressions (AST.deleteFilter del))
        forM_ (AST.deleteOrderBy del) \(L _ oi) ->
            unless (skipPositions && isBareLiteralExpr (AST.orderExpr oi)) $
                litExpr skipPositions p (AST.orderExpr oi)
        traverse_ (litExpr skipPositions p . AST.selectItemExpr . locValue) (AST.deleteReturning del)
    AST.StatementDeleteHistory (L _ dh) -> do
        traverse_ (litWith skipPositions p . locValue) (AST.deleteHistoryWith dh)
        traverse_ (litExpr skipPositions p) (AST.deleteHistoryCutoffExpr dh)
    AST.StatementMerge (L _ mg) -> do
        traverse_ (litWith skipPositions p . locValue) (AST.mergeWith mg)
        litRef skipPositions p (locValue (AST.mergeSource mg))
        traverse_ (litExpr skipPositions p) (AST.mergeMatchExpression (AST.mergeMatch mg))
        forM_ (AST.mergeClauses mg) \(L _ cl) -> do
            traverse_ (litExpr skipPositions p) (AST.mergeClauseCondition cl)
            case AST.mergeClauseAction cl of
                AST.MergeUpdate assigns -> traverse_ (litAssign skipPositions p . locValue) assigns
                AST.MergeInsert _ exprs -> traverse_ (litExpr skipPositions p) exprs
                _ -> pure ()
        traverse_ (litExpr skipPositions p . AST.selectItemExpr . locValue) (AST.mergeReturning mg)
    AST.StatementCreate (L _ cs) -> case locValue (AST.createObject cs) of
        AST.CreateTableObject ct -> traverse_ (litTableValue skipPositions p) (AST.createTableValues ct)
        AST.CreateViewObject cv -> case AST.createViewBody cv of
            AST.ViewBodyQuery q -> litQuery skipPositions p (locValue q)
            AST.ViewBodyOpaque _ -> pure ()
        AST.CreateIndexObject ci -> do
            traverse_ (litExpr skipPositions p . AST.indexKeyExpr . locValue) (AST.createIndexKeys ci)
            traverse_ (litExpr skipPositions p) (AST.createIndexWhere ci)
        AST.CreatePolicyObject pol -> do
            traverse_ (litExpr skipPositions p) (AST.createPolicyUsing pol)
            traverse_ (litExpr skipPositions p) (AST.createPolicyWithCheck pol)
        AST.CreateTriggerObject tr -> traverse_ (litExpr skipPositions p) (AST.createTriggerWhen tr)
        AST.CreateMacroObject macro -> walkMacroValues (litExpr skipPositions p) (litQuery skipPositions p) macro
        AST.CreateDomainObject dm -> do
            traverse_ (litExpr skipPositions p) (AST.createDomainDefault dm)
            traverse_ (litExpr skipPositions p) (AST.createDomainChecks dm)
        AST.CreateRuleObject rl -> do
            traverse_ (litExpr skipPositions p) (AST.createRuleWhere rl)
            traverse_ (collectLitStmt skipPositions p . locValue) (AST.createRuleAction rl)
        _ -> pure ()
    AST.StatementAlter (L _ al) ->
        forM_ (AST.alterActions al) \(L _ act) -> do
            traverse_ (litExpr skipPositions p) (alterStoredValueExpressions act)
            let visitValues = traverse_ (litTableValue skipPositions p)
                visitColumn = visitValues . AST.columnValues . locValue
                visitConstraint = visitValues . AST.tableConstraintValues . locValue
            case act of
                AST.AlterViewAsQuery q -> litQuery skipPositions p (locValue q)
                AST.AlterAddConstraint _ tc -> visitConstraint tc
                AST.AlterAddNotValid tc -> visitConstraint tc
                AST.AlterAddColumn _ cds _ -> traverse_ visitColumn cds
                AST.AlterModifyColumn cds _ -> traverse_ visitColumn cds
                AST.AlterChangeColumn _ cd _ -> visitColumn cd
                _ -> pure ()
    AST.StatementExplain (L _ ex) -> collectLitStmt skipPositions p (locValue (AST.explainStatement ex))
    AST.StatementPrepare (L _ pr) -> case AST.prepareSource pr of
        AST.PrepareStatement st -> collectLitStmt skipPositions p (locValue st)
        AST.PrepareExpression ex -> litExpr skipPositions p ex
    AST.StatementCursor (L _ (AST.DeclareCursor _ _ _ q)) -> litQuery skipPositions p (locValue q)
    _ -> pure ()

litTableValue :: Bool -> (AST.Literal -> Bool) -> AST.TableValue -> State LitCollect ()
litTableValue sp p = \case
    AST.TableProjectionQuery q -> litQuery sp p (locValue q)
    AST.TableAsQuery q -> litQuery sp p (locValue q)
    AST.TableExpression role e -> case role of
        AST.StoredValueExpr -> litExpr sp p e
        AST.SkippingIndexExpr -> litExpr sp p e
        -- Preserve physical layout, including automatic partition intervals.
        AST.PartitionIntervalExpr -> pure ()
        AST.PartitionKeyExpr -> pure ()
        AST.PartitionBoundExpr -> pure ()
        AST.IndexKeyExpr -> pure ()
        AST.OptionExpr -> pure ()
        AST.SettingExpr -> pure ()
        AST.ColumnActionExpr -> pure ()
        AST.MetadataExpr -> pure ()

litQuery :: Bool -> (AST.Literal -> Bool) -> AST.Query -> State LitCollect ()
litQuery sp p q = do
    traverse_ (litWith sp p . locValue) (AST.queryWith q)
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
    case AST.selectQuantifier sc of
        AST.SelectDistinctOn exprs -> traverse_ (litExpr sp p) exprs
        _ -> pure ()
    traverse_ (litExpr sp p . AST.selectItemExpr . locValue) (AST.selectItems sc)
    traverse_ (litExpr sp p) (AST.selectWhere sc)
    traverse_ (litExpr sp p . locValue) (AST.selectPrewhere sc)
    traverse_ (litGroup sp p . locValue) (AST.selectGroupBy sc)
    traverse_ (litExpr sp p) (AST.selectHaving sc)
    traverse_ (litExpr sp p . locValue) (AST.selectQualify sc)
    forM_ (AST.selectWindows sc) \(L _ wd) -> litWindowSpec sp p (AST.windowDefSpec wd)

litFrom :: Bool -> (AST.Literal -> Bool) -> AST.FromClause -> State LitCollect ()
litFrom sp p (AST.FromClause refs) = traverse_ (litRef sp p . locValue) refs

litTableSource :: Bool -> (AST.Literal -> Bool) -> AST.TableSource -> State LitCollect ()
litTableSource sp p = \case
    AST.TableSourceSubquery q -> litQuery sp p (locValue q)
    AST.TableSourceParens fc -> litFrom sp p fc
    AST.TableSourceValues rows -> traverse_ (traverse_ (litExpr sp p)) rows
    AST.TableSourceFunction fc -> litFunc sp p (locValue fc)
    AST.TableSourceSpecialFunc _ args -> traverse_ (litExpr sp p) args
    AST.TableSourceRowsFrom items ->
        traverse_ (litFunc sp p . locValue . AST.rowsFromCall . locValue) items
    AST.TableSourceFixedPivot inner _ spec -> do
        litTableSource sp p (locValue inner)
        traverse_ (litExpr sp p) (fixedPivotExpressions spec)
    AST.TableSourceUnpivot inner _ _ -> litTableSource sp p (locValue inner)
    AST.TableSourceSimplifiedPivot (L _ ps) -> do
        litRef sp p (locValue (AST.pivotSource ps))
        traverse_ (litExpr sp p) (AST.pivotExpressions ps)
    AST.TableSourceLateral inner -> litTableSource sp p (locValue inner)
    _ -> pure ()

litRef :: Bool -> (AST.Literal -> Bool) -> AST.TableRef -> State LitCollect ()
litRef sp p tr = do
    litTableSource sp p (locValue (AST.tableRefSource tr))
    forM_ (AST.tableRefJoins tr) \(L _ jc) -> do
        case AST.joinTarget jc of
            AST.JoinTargetTable rhs -> litRef sp p (locValue rhs)
            AST.JoinTargetArray items ->
                traverse_ (litExpr sp p . AST.arrayJoinExpr . locValue) items
        case AST.joinConstraint jc of
            Just (AST.JoinOn e) -> litExpr sp p e
            _ -> pure ()

litHooks :: Bool -> (AST.Literal -> Bool) -> ExprHooks (State LitCollect)
litHooks sp p =
    ExprHooks
        { ehOnExpr = \case
            L exprSpan (AST.ExprLiteral lit) -> recordLit p (L exprSpan lit)
            _ -> pure ()
        , ehOnQuery = litQuery sp p
        , ehSkipPositional = sp
        }

litGroup :: Bool -> (AST.Literal -> Bool) -> AST.GroupByItem -> State LitCollect ()
litGroup sp p = walkGroupItem (litHooks sp p)

litWindowSpec :: Bool -> (AST.Literal -> Bool) -> AST.WindowSpec -> State LitCollect ()
litWindowSpec sp p = walkWindowSpec (litHooks sp p)

litFunc :: Bool -> (AST.Literal -> Bool) -> AST.FunctionCall -> State LitCollect ()
litFunc sp p = walkFuncCall (litHooks sp p)

litExpr :: Bool -> (AST.Literal -> Bool) -> Located AST.Expr -> State LitCollect ()
litExpr sp p = walkExprLoc (litHooks sp p)

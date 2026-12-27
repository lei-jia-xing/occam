-- | Session, transaction, SET, RESET, USE, and PRAGMA semantic extraction.
module Occam.Frontend.Semantics.Session (
    transactionFacts,
    pragmaFacts,
    useFacts,
    resetFacts,
    setFacts,
    pgCatalogSetConfigFacts,
) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Char (isAlpha, isAlphaNum, isAscii)
import Data.Foldable qualified as Foldable
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    foldIdentText,
    literalIdentifierPart,
    nameFromAST,
    nameParts,
    relationFromParts,
    splitIdentifierList,
    unitSource,
    unquoteLiteral,
    unquoteNamePart,
    unsafeSliceSource,
 )
import Occam.Frontend.Lexer (LiteralKind (..))
import Occam.Frontend.Semantics.Builtin (isUnmodifiedCall)
import Occam.Frontend.Semantics.Facts (
    appendFactBarriers,
    appendFactOps,
    appendFactPostTx,
    appendFactPreTx,
    appendFactSession,
 )
import Occam.Frontend.Semantics.Nested (analyzeNested, mergeNested)
import Occam.Frontend.Semantics.Pure (
    decodeStringLiteral,
    exprBool,
    exprValue,
    mysqlLastInsertIdVariable,
    parseSysVarName,
    pragmaBool,
    pragmaSessionValue,
 )
import Occam.Frontend.Semantics.Query (
    VisitorState,
    addUnmodeledBarriers,
    visitorReads,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Dialect (
    DialectProfile (..),
    NamespaceRule (..),
    PragmaForeignKeyPolicy (..),
    SemanticsProfile (..),
 )
import Occam.Parser.Grammar (
    GrammarProfile (..),
    Support (..),
    TransactionGrammar (..),
    TxCompletionStyle (..),
 )
import Occam.Parser.Types (SQLDialect (..))

-- | Declarative transaction support check driven by 'SemanticsProfile' and 'TransactionGrammar'.
supportsTransactionStmt :: DialectProfile -> AST.TransactionStmt -> Bool
supportsTransactionStmt profile stmt
    | not (semTransactionsSupported (dialectSemantics profile)) = False
    | otherwise = case AST.transactionCommand stmt of
        AST.TransactionBegin -> True
        AST.TransactionStart -> txStart txGram /= Unsupported
        AST.TransactionEnd -> txEnd txGram /= Unsupported && completionOk
        AST.TransactionCommit -> completionOk
        AST.TransactionRollback -> completionOk
        AST.TransactionRollbackTo -> savepointOk
        AST.TransactionSavepoint -> savepointOk
        AST.TransactionReleaseSavepoint -> savepointOk
    where
        txGram = gramTx (dialectGrammar profile)
        style = txCompletionStyle txGram
        completion = AST.transactionCompletion stmt
        completionOk =
            (isNothing (AST.transactionChain completion) || style /= TxCompletionPlain)
                && (isNothing (AST.transactionRelease completion) || style == TxCompletionChainRelease)
        savepointOk = txSavepoint txGram /= Unsupported

-- | Extract transaction control effects and barriers for a 'AST.TransactionStmt'.
transactionFacts ::
    AnalysisContext -> AST.TransactionStmt -> Core.SemanticFacts -> Core.SemanticFacts
transactionFacts ctx stmt baseFacts
    | not (supportsTransactionStmt profile stmt) = baseFacts
    | otherwise = case AST.transactionCommand stmt of
        AST.TransactionBegin -> beginFacts
        AST.TransactionStart -> beginFacts
        AST.TransactionCommit -> complete [Core.TxCommit chain]
        AST.TransactionEnd -> complete [Core.TxCommit chain]
        AST.TransactionRollback -> complete (Core.TxRollbackAll : [Core.TxBegin Core.BeginIgnore | chain])
        AST.TransactionRollbackTo -> savepoint Core.TxRollbackTo
        AST.TransactionSavepoint -> savepoint Core.TxSavepoint
        AST.TransactionReleaseSavepoint -> savepoint Core.TxReleaseSavepoint
    where
        profile = ctxProfile ctx
        completion = AST.transactionCompletion stmt
        chainModifier = locValue <$> AST.transactionChain completion
        releaseModifier = locValue <$> AST.transactionRelease completion
        chain = chainModifier == Just True
        after effects = appendFactPostTx effects baseFacts
        complete effects = case (chainModifier, releaseModifier) of
            (_, Just True) -> opaque "RELEASE ends the current connection"
            (Nothing, Just False) -> opaque "NO RELEASE without an explicit CHAIN mode depends on completion_type"
            _ -> after effects
        opaque detail = appendFactBarriers [unsupportedTransactionBarrier (Just detail)] baseFacts
        savepoint mk =
            maybe
                baseFacts
                (after . pure . mk . canonicalIdent ctx IdentOther . locValue)
                (AST.transactionName stmt)
        modes = AST.transactionModes stmt
        beginFacts =
            appendFactPreTx
                [Core.TxBegin (semBeginPolicy (dialectSemantics profile))]
                $ appendFactPostTx
                    [Core.TxSetReadOnly v | AST.TransactionReadOnly v <- modes]
                $ appendFactBarriers
                    [ unsupportedTransactionBarrier (Just (TE.decodeUtf8 detail))
                    | AST.TransactionUnmodeledMode detail <- modes
                    ]
                    baseFacts

unknownSessionBarrier :: Maybe Text -> Core.ScopedBarrier
unknownSessionBarrier =
    Core.ScopedBarrier Core.GlobalScope Core.UnknownSessionEffectBarrier

sessionConfigBarrier :: Text -> Core.ScopedBarrier
sessionConfigBarrier key = Core.ScopedBarrier (Core.SessionConfigKeyScope key) Core.UnknownSessionEffectBarrier (Just key)

-- Keep name resolution, constraints, transaction semantics, and unknown or
-- server-wide settings on their existing conservative paths.
scopedRuntimeSetting :: AnalysisContext -> Text -> Bool
scopedRuntimeSetting ctx key = key `elem` keys (dialectId (ctxProfile ctx))
    where
        keys = \case
            PostgreSQL ->
                [ "enable_hashjoin"
                , "enable_mergejoin"
                , "enable_nestloop"
                , "enable_indexscan"
                , "enable_seqscan"
                , "statement_timeout"
                , "lock_timeout"
                , "idle_in_transaction_session_timeout"
                ]
            MySQL ->
                [ "optimizer_switch"
                , "optimizer_prune_level"
                , "optimizer_search_depth"
                , "optimizer_trace"
                , "sql_buffer_result"
                ]
            MariaDB ->
                [ "optimizer_switch"
                , "optimizer_prune_level"
                , "optimizer_search_depth"
                , "optimizer_trace"
                , "sql_buffer_result"
                ]
            SQLite -> ["automatic_index", "reverse_unordered_selects", "cache_size"]
            DuckDB -> ["disabled_optimizers", "threads"]
            ClickHouse -> ["max_threads", "max_block_size", "optimize_read_in_order"]

{- | Model standalone @SELECT pg_catalog.set_config(key, value, is_local)@ calls
for @search_path@ and scoped runtime settings without weakening unqualified calls.
-}
pgCatalogSetConfigFacts :: AnalysisContext -> AST.Statement -> Maybe Core.SemanticFacts
pgCatalogSetConfigFacts ctx = \case
    AST.StatementQuery (L _ q)
        | ctxDialect ctx == PostgreSQL
        , isNothing (AST.queryWith q)
        , isNothing (AST.queryOrderBy q)
        , isNothing (AST.queryLimit q)
        , isNothing (AST.queryLimitBy q)
        , isNothing (AST.queryOffset q)
        , isNothing (AST.queryFetch q)
        , null (AST.queryFor q)
        , isNothing (AST.querySettings q)
        , isNothing (AST.queryFormat q)
        , AST.QueryBodySelect sc <- locValue (AST.queryBody q)
        , AST.selectQuantifier sc `elem` [AST.SelectDefault, AST.SelectAll]
        , null (AST.selectMySQLModifiers sc)
        , isNothing (AST.selectInto sc)
        , isNothing (AST.selectFrom sc)
        , isNothing (AST.selectWhere sc)
        , isNothing (AST.selectPrewhere sc)
        , isNothing (AST.selectGrouping sc)
        , isNothing (AST.selectHaving sc)
        , null (AST.selectWindows sc)
        , isNothing (AST.selectQualify sc)
        , isNothing (AST.selectSample sc)
        , [L _ item] <- AST.selectItems sc
        , AST.ExprCall (L _ fn) <- locValue (AST.selectItemExpr item)
        , isUnmodifiedCall fn
        , [L _ schemaPart, L _ fnPart] <- AST.nameParts (locValue (AST.functionName fn))
        , pgExactIdent schemaPart "pg_catalog"
        , pgExactIdent fnPart "set_config"
        , [ L _ (AST.FunctionArgExpr (L _ keyExpr))
            , L _ (AST.FunctionArgExpr (L _ valExpr))
            , L _ (AST.FunctionArgExpr (L _ localExpr))
            ] <-
            AST.functionArgs fn
        , AST.ExprLiteral keyLit <- keyExpr
        , Just keyText <- T.toLower <$> decodeStringLiteral keyLit
        , AST.ExprLiteral valLit <- valExpr
        , Just valText <- decodeStringLiteral valLit
        , Just localFlag <- exprBool localExpr ->
            let base = Core.emptySemanticFacts
             in case keyText of
                    "search_path" -> do
                        path <- pgSetConfigSearchPath ctx valText
                        let scope = if localFlag then Core.ScopeLocal else Core.ScopeSession
                        pure base {Core.factSession = [Core.SetSearchPath scope path]}
                    key
                        | scopedRuntimeSetting ctx key && not localFlag ->
                            pure
                                base
                                    { Core.factSession = [Core.SetSessionConfigKey key (Core.SessionText valText)]
                                    , Core.factBarriers = [sessionConfigBarrier key]
                                    }
                    _ -> Nothing
    _ -> Nothing
    where
        pgExactIdent part expected
            | AST.namePartQuoted part = unquoteNamePart part == expected
            | otherwise = T.toLower (unquoteNamePart part) == expected

-- Only accept empty string or plain unquoted ASCII entries (and $user);
-- quoted, escaped, or non-ASCII lists fall back to the conservative barrier.
pgSetConfigSearchPath :: AnalysisContext -> Text -> Maybe Core.SearchPathValue
pgSetConfigSearchPath ctx raw
    | T.null (T.strip raw) = Just (Core.SearchPathExplicit [])
    | otherwise = Core.SearchPathExplicit <$> traverse parseEntry (T.splitOn "," raw)
    where
        parseEntry piece =
            let entry = T.strip piece
             in if entry == "$user"
                    then Just Core.SearchPathCurrentUser
                    else
                        if isPlainAsciiIdent entry
                            then
                                Just (Core.SearchPathName (Core.Name [foldIdentText (ctxIdentRules ctx) IdentRelation False entry]))
                            else Nothing
        isPlainAsciiIdent txt = case T.uncons txt of
            Nothing -> False
            Just (c, rest) ->
                isAscii c
                    && (isAlpha c || c == '_')
                    && T.all (\ch -> isAscii ch && (isAlphaNum ch || ch == '_' || ch == '$')) rest

unsupportedTransactionBarrier :: Maybe Text -> Core.ScopedBarrier
unsupportedTransactionBarrier =
    Core.ScopedBarrier Core.GlobalScope Core.UnsupportedTransactionBarrier

-- | Extract session effects and barriers for a @PRAGMA@ statement; returns @(facts, inertPragma)@.
pragmaFacts :: AnalysisContext -> AST.PragmaStmt -> Core.SemanticFacts -> (Core.SemanticFacts, Bool)
pragmaFacts ctx stmt baseFacts =
    case pragmaNameText stmt of
        Nothing -> pragmaBarrierResult (Just (TE.decodeUtf8 (unitSource ctx))) baseFacts
        Just name
            | name == "foreign_key_checks"
                && semPragmaForeignKeyPolicy (dialectSemantics (ctxProfile ctx)) == PragmaForeignKeySqlite ->
                pragmaInertResult baseFacts
            -- Keep explicit schema-cookie assignments as possible mutations:
            -- the engine may reject or ignore an assignment in defensive mode.
            | ctxDialect ctx == SQLite
            , name == "schema_version"
            , isJust mValue ->
                pragmaBarrierResult
                    (Just (TE.decodeUtf8 (unitSource ctx)))
                    (appendFactOps [Core.RecordSqliteStorageMutationOp] baseFacts)
            | ctxDialect ctx == SQLite
            , Core.sqliteLiveDatabasePragma name ->
                (appendFactOps [Core.ReadCatalogOp] baseFacts, False)
            | ctxDialect ctx == SQLite
            , name `elem` ["table_info", "table_xinfo", "foreign_key_list"]
            , Just (metaOp, knownScope) <- sqliteTablePragmaOp ctx stmt ->
                if knownScope
                    then (appendFactOps [metaOp] baseFacts, False)
                    else pragmaBarrierResult (Just (TE.decodeUtf8 (unitSource ctx))) (appendFactOps [metaOp] baseFacts)
            | ctxDialect ctx == SQLite
            , Just database <- headerDatabase
            , Just field <- Core.sqliteHeaderField name ->
                let op = maybe Core.ReadSqliteHeaderOp (const Core.WriteSqliteHeaderOp) mValue
                 in (appendFactOps [op database field] baseFacts, False)
            | ctxDialect ctx == SQLite
            , name == "foreign_keys"
            , isNothing (sqlitePragmaQualifier stmt) ->
                pragmaBarrierResult (Just (TE.decodeUtf8 (unitSource ctx))) baseFacts
            | name `elem` ["foreign_keys", "foreign_key_checks"] ->
                pragmaForeignKeyFacts ctx name mValue baseFacts
            | ctxDialect ctx == SQLite
            , name == "recursive_triggers"
            , Just value <- mValue
            , Just _ <- sqlitePragmaQualifier stmt ->
                -- Record what is known for REPLACE. Retain the existing fence
                -- for other recursion-dependent behavior.
                pragmaBarrierResult
                    (Just (TE.decodeUtf8 (unitSource ctx)))
                    (appendFactSession [Core.SetSqliteRecursiveTriggers (pragmaBool value)] baseFacts)
            -- These modes can change whether writes succeed and whether a
            -- transaction closes or whether a rename rewrites stored definitions.
            -- Defer also resets on implicit execution.
            -- Preserve the replay rather than guess the resulting catalog.
            | ctxDialect ctx == SQLite
            , name `elem` ["query_only", "defer_foreign_keys", "legacy_alter_table"]
            , isJust mValue ->
                ( appendFactBarriers
                    [Core.ScopedBarrier Core.GlobalScope Core.SQLiteExecutionModeBarrier (Just name)]
                    baseFacts
                , False
                )
            | ctxDialect ctx == SQLite
            , name `elem` ["query_only", "defer_foreign_keys", "legacy_alter_table"]
            , isNothing mValue ->
                (appendFactOps [Core.ReadCatalogOp | isNothing (sqlitePragmaQualifier stmt)] baseFacts, False)
            | name `elem` ["recursive_triggers", "defer_foreign_keys"] && isNothing mValue ->
                pragmaInertResult baseFacts
            -- A qualified connection flag still resolves its schema prefix.
            -- Keep possible attachment history outside main/temp.
            | ctxDialect ctx == SQLite
            , name == "read_uncommitted" ->
                ( appendFactOps [Core.ReadCatalogOp | isNothing (sqlitePragmaQualifier stmt)] $
                    appendFactBarriers [sessionConfigBarrier name | isJust mValue] baseFacts
                , False
                )
            -- LIKE's override persists across rollback and changes
            -- determinism metadata as well as case sensitivity.
            | ctxDialect ctx == SQLite
            , name == "case_sensitive_like"
            , isJust (sqlitePragmaQualifier stmt)
            , isJust mValue ->
                (appendFactBarriers [sessionConfigBarrier name] baseFacts, False)
            | dialectId (ctxProfile ctx) == SQLite
            , sqliteScopedPragma ctx stmt name -> case mValue of
                Nothing -> pragmaInertResult baseFacts
                Just value
                    | Just setting <- pragmaSessionValue value ->
                        pragmaSessionResult
                            [Core.SetSessionConfigKey name setting]
                            True
                            (appendFactBarriers [sessionConfigBarrier name] baseFacts)
                _ -> pragmaBarrierResult (Just name) baseFacts
            -- Changing temp_store destroys the connection's temporary objects.
            -- https://www.sqlite.org/pragma.html#pragma_temp_store
            | ctxDialect ctx == SQLite
            , name `elem` ["temp_store", "temp_store_directory"] ->
                case mValue of
                    Nothing -> (appendFactOps [Core.ReadSqliteTempStoreOp] baseFacts, False)
                    Just _ ->
                        pragmaBarrierResult
                            (Just (TE.decodeUtf8 (unitSource ctx)))
                            (appendFactOps [Core.ObserveSqliteTempStoreChangeOp] baseFacts)
            | ctxDialect ctx == SQLite
            , name `elem` ["incremental_vacuum", "optimize"] || (name == "auto_vacuum" && isJust mValue) ->
                pragmaBarrierResult
                    (Just (TE.decodeUtf8 (unitSource ctx)))
                    (appendFactOps [Core.RecordSqliteStorageMutationOp] baseFacts)
            | name `elem` ["journal_mode", "synchronous", "cache_size", "page_size"] ->
                pragmaStorageFacts ctx name mValue baseFacts
            | otherwise ->
                pragmaBarrierResult (Just (TE.decodeUtf8 (unitSource ctx))) baseFacts
    where
        mValue = AST.pragmaValue stmt
        headerDatabase = case AST.nameParts (locValue (AST.pragmaName stmt)) of
            [_] -> Just Core.SqliteMainHeader
            [L _ schema, _] -> Just $ case canonicalIdent ctx IdentRelation schema of
                Core.Ident "main" -> Core.SqliteMainHeader
                Core.Ident "temp" -> Core.SqliteTempHeader
                alias -> Core.SqliteAttachedHeader alias
            _ -> Nothing

-- These connection flags survive ROLLBACK even when addressed via main or temp.
sqliteScopedPragma :: AnalysisContext -> AST.PragmaStmt -> Text -> Bool
sqliteScopedPragma ctx stmt name
    | name `elem` ["ignore_check_constraints", "trusted_schema"] = isJust (sqlitePragmaQualifier stmt)
    | otherwise = case AST.nameParts (locValue (AST.pragmaName stmt)) of
        [_] -> scopedRuntimeSetting ctx name
        _ -> False

-- Upstream doc: https://www.sqlite.org/pragma.html#pragma_table_info
-- Upstream source: https://github.com/sqlite/sqlite/blob/version-3.53.3/src/pragma.c#L1144-L1168
-- The argument is one relation name. The schema, if present, prefixes PRAGMA.
-- Unqualified, main, and temp resolve immediately; other valid schema names
-- carry a fallback GlobalScope barrier until dependency analysis confirms an
-- earlier modeled ATTACH/DETACH.
sqliteTablePragmaOp :: AnalysisContext -> AST.PragmaStmt -> Maybe (Core.CatalogOp, Bool)
sqliteTablePragmaOp ctx stmt = do
    (qualifier, knownScope) <- sqliteTablePragmaQualifier ctx stmt
    ident <-
        AST.pragmaValue stmt >>= \case
            AST.PragmaBare (L _ raw) -> Just (foldName False (TE.decodeUtf8 raw))
            AST.PragmaValueExpr (L _ (AST.ExprColumn (L _ (AST.Name [L _ part])))) ->
                Just (canonicalIdent ctx IdentRelation part)
            AST.PragmaValueExpr (L _ (AST.ExprLiteral lit@(AST.Literal LitString _))) ->
                foldName True <$> decodeStringLiteral lit
            _ -> Nothing
    let Core.Ident name = ident
        target = relationFromParts SQLite (qualifier ++ [ident])
    if not (isValidSqlitePragmaIdent name)
        then Nothing
        else
            Just
                ( if knownScope
                    then Core.ReadOp (Core.ReadFact target Core.ReadSchema [] False)
                    else Core.ReadAttachedMetadataOp target
                , knownScope
                )
    where
        foldName = foldIdentText (ctxIdentRules ctx) IdentRelation

sqliteTablePragmaQualifier :: AnalysisContext -> AST.PragmaStmt -> Maybe ([Core.Ident], Bool)
sqliteTablePragmaQualifier ctx stmt = case AST.nameParts (locValue (AST.pragmaName stmt)) of
    [_] -> Just ([], True)
    [L _ part, _] ->
        let Core.Ident schema = canonicalIdent ctx IdentRelation part
         in if not (isValidSqlitePragmaIdent schema)
                then Nothing
                else Just ([Core.Ident schema], schema `elem` ["main", "temp"])
    _ -> Nothing

isValidSqlitePragmaIdent :: Text -> Bool
isValidSqlitePragmaIdent name =
    not (T.null name)
        && not (T.any (== '\0') name)
        && not ("sqlite_" `T.isPrefixOf` T.toLower name)

sqlitePragmaQualifier :: AST.PragmaStmt -> Maybe [Core.Ident]
sqlitePragmaQualifier stmt = case AST.nameParts (locValue (AST.pragmaName stmt)) of
    [_] -> Just []
    [L _ part, _]
        | let schema = T.toLower (unquoteNamePart part)
        , schema `elem` ["main", "temp"] ->
            Just [Core.Ident schema]
    _ -> Nothing

pragmaNameText :: AST.PragmaStmt -> Maybe Text
pragmaNameText stmt =
    T.toLower
        . unquoteNamePart
        . locValue
        <$> listToMaybe (reverse (AST.nameParts (locValue (AST.pragmaName stmt))))

pragmaForeignKeyFacts ::
    AnalysisContext -> Text -> Maybe AST.PragmaValue -> Core.SemanticFacts -> (Core.SemanticFacts, Bool)
pragmaForeignKeyFacts ctx name mValue baseFacts
    | Nothing <- mValue = pragmaInertResult baseFacts
    | Just value <- mValue
    , Just enabled <- pragmaBool value =
        let effect = case semPragmaForeignKeyPolicy (dialectSemantics (ctxProfile ctx)) of
                PragmaForeignKeySqlite -> Core.SetSqliteForeignKeys enabled
                PragmaForeignKeySessionChecks -> Core.SetForeignKeyChecks Core.ScopeSession enabled
         in pragmaSessionResult [effect] False baseFacts
    | otherwise = pragmaBarrierResult (Just name) baseFacts

pragmaStorageFacts ::
    AnalysisContext -> Text -> Maybe AST.PragmaValue -> Core.SemanticFacts -> (Core.SemanticFacts, Bool)
pragmaStorageFacts _ctx name mValue baseFacts
    | Nothing <- mValue = pragmaInertResult baseFacts
    | Just value <- mValue
    , Just sessionValue <- pragmaSessionValue value =
        pragmaSessionResult
            [Core.SetVariable Core.ScopeSession (Core.Name [Core.Ident name]) sessionValue]
            True
            baseFacts
    | otherwise = pragmaBarrierResult (Just name) baseFacts

pragmaInertResult :: Core.SemanticFacts -> (Core.SemanticFacts, Bool)
pragmaInertResult baseFacts = (baseFacts, False)

pragmaSessionResult ::
    [Core.SessionEffect] -> Bool -> Core.SemanticFacts -> (Core.SemanticFacts, Bool)
pragmaSessionResult effects inert baseFacts = (appendFactSession effects baseFacts, inert)

pragmaBarrierResult :: Maybe Text -> Core.SemanticFacts -> (Core.SemanticFacts, Bool)
pragmaBarrierResult detail baseFacts =
    (appendFactBarriers [unknownSessionBarrier detail] baseFacts, False)

-- | Extract session namespace effects for a @USE@ statement.
useFacts :: AnalysisContext -> Located AST.Name -> Core.SemanticFacts -> Core.SemanticFacts
useFacts ctx (L sp astName) baseFacts =
    case useNamespace ctx astName of
        Just ns ->
            appendFactSession [Core.SetNamespace Core.ScopeSession ns] baseFacts
        Nothing ->
            appendFactBarriers
                [unknownSessionBarrier (Just (TE.decodeUtf8 (unsafeSliceSource ctx sp)))]
                ( case nameParts ctx IdentRelation astName of
                    Just [part] | ctxDialect ctx == DuckDB -> appendFactSession [Core.SelectDuckSchema (Just part)] baseFacts
                    _ -> baseFacts
                )

useNamespace :: AnalysisContext -> AST.Name -> Maybe [Core.Ident]
useNamespace ctx astName = do
    parts <- nameParts ctx IdentRelation astName
    case semNamespaceRule (dialectSemantics (ctxProfile ctx)) of
        NamespaceOneLevel | length parts == 1 -> Just parts
        NamespaceTwoPartDuckDB | length parts == 2 -> Just parts
        _ -> Nothing

-- | Extract session reset effects and barriers for a @RESET@ statement.
resetFacts :: AnalysisContext -> AST.ResetStmt -> Core.SemanticFacts -> Core.SemanticFacts
resetFacts ctx stmt baseFacts = case stmt of
    AST.ResetAll ->
        appendFactSession [Core.ResetAll Core.ScopeSession] baseFacts
    AST.ResetRole ->
        appendFactSession [Core.ResetCurrentUser Core.ScopeSession] baseFacts
    AST.ResetSessionAuthorization ->
        appendFactSession [Core.ResetSessionUser Core.ScopeSession] baseFacts
    AST.ResetTarget target ->
        resetTargetFacts ctx target baseFacts

resetTargetFacts :: AnalysisContext -> AST.SetTarget -> Core.SemanticFacts -> Core.SemanticFacts
resetTargetFacts ctx target baseFacts = case target of
    AST.SetTargetUserVar _ -> unmodeledSpelling
    AST.SetTargetSysVar _ -> unmodeledSpelling
    AST.SetTargetSpecial _ -> unmodeledSpelling
    AST.SetTargetDuckVariable (L _ part) -> appendFactBarriers (duckVariableBarriers ctx part) baseFacts
    AST.SetTargetName (L sp astName) ->
        case nameFromAST ctx IdentOther astName of
            Nothing ->
                appendFactBarriers
                    [unknownSessionBarrier (Just (TE.decodeUtf8 (unsafeSliceSource ctx sp)))]
                    baseFacts
            Just name
                | any (T.isPrefixOf "@" . Core.identText) (Core.nameParts name) ->
                    unmodeledSpelling
                | [Core.Ident key] <- Core.nameParts name
                , scopedRuntimeSetting ctx key ->
                    appendFactSession
                        [Core.ResetSessionConfigKey key]
                        (appendFactBarriers [sessionConfigBarrier key] baseFacts)
                | otherwise ->
                    appendFactSession [resetNameEffect name] baseFacts
    where
        unmodeledSpelling =
            appendFactBarriers
                [unknownSessionBarrier (Just "RESET with an unmodeled variable spelling")]
                baseFacts

resetNameEffect :: Core.Name -> Core.SessionEffect
resetNameEffect name =
    case maybe "" (T.toLower . Core.identText) (listToMaybe (reverse (Core.nameParts name))) of
        "search_path" -> Core.SetSearchPath Core.ScopeSession Core.SearchPathDefault
        "foreign_keys" -> Core.ResetForeignKeyChecks Core.ScopeSession
        "foreign_key_checks" -> Core.ResetForeignKeyChecks Core.ScopeSession
        "current_user" -> Core.ResetCurrentUser Core.ScopeSession
        "role" -> Core.ResetCurrentUser Core.ScopeSession
        "session_authorization" -> Core.ResetSessionUser Core.ScopeSession
        _ -> Core.ResetVariable Core.ScopeSession name

-- | Extract session, transaction, read, and nested DML facts for a @SET@ statement.
setFacts ::
    (AnalysisContext -> AST.Statement -> Core.SemanticFacts) ->
    AnalysisContext ->
    VisitorState ->
    AST.SetStmt ->
    Core.SemanticFacts ->
    Core.SemanticFacts
setFacts analyzeStmt ctx visitor stmt baseFacts =
    let isSetter =
            ctxDialect ctx `elem` [MySQL, MariaDB]
                && AST.setScope stmt /= AST.SetScopeGlobal
                && any (isLastInsertIdTarget . AST.setItemTarget . locValue) (AST.setItems stmt)
        isLastInsertIdTarget = \case
            AST.SetTargetName (L _ name) ->
                maybe False mysqlLastInsertIdVariable (nameFromAST ctx IdentOther name)
            AST.SetTargetSysVar (L _ raw) ->
                maybe False mysqlLastInsertIdVariable (parseSysVarName ctx raw)
            _ -> False
        statementFacts =
            assembleSetFacts visitor (setStatementEffects ctx stmt) $
                appendFactOps [Core.MaySetMySQLLastInsertIdOp | isSetter] baseFacts
        nested = analyzeNested analyzeStmt ctx False (AST.StatementSet (L (ByteSpan 0 0) stmt))
     in mergeNested statementFacts nested

assembleSetFacts :: VisitorState -> SetEffectLists -> Core.SemanticFacts -> Core.SemanticFacts
assembleSetFacts visitor (effects, barriers, txs) baseFacts =
    appendFactOps (map Core.ReadOp (visitorReads visitor [] Core.ReadData)) $
        appendFactSession effects $
            appendFactPostTx txs $
                appendFactBarriers (addUnmodeledBarriers visitor [] barriers) baseFacts

type SetEffectLists = ([Core.SessionEffect], [Core.ScopedBarrier], [Core.TxEffect])

setStatementEffects :: AnalysisContext -> AST.SetStmt -> SetEffectLists
setStatementEffects ctx stmt
    | Just (L _ sc) <- AST.setConstraints stmt = setConstraintsEffects ctx sc
    | not (null modes) = Foldable.foldMap (transactionModeEffects isSession) modes
    | otherwise = Foldable.foldMap (setItemStatementEffects ctx setScope) items
    where
        modes = AST.setTransactionModes stmt
        items = AST.setItems stmt
        setScope = AST.setScope stmt
        isSession = setScope == AST.SetScopeSession

setConstraintsEffects :: AnalysisContext -> AST.SetConstraintsStmt -> SetEffectLists
setConstraintsEffects ctx sc =
    let deferred = AST.setConstraintsMode sc == AST.SetConstraintsDeferred
     in case AST.setConstraintsTarget sc of
            AST.SetConstraintsAll -> ([], [], [Core.TxSetConstraints Nothing deferred])
            AST.SetConstraintsNames names ->
                case traverse (fmap (`Core.NameRef` False) . nameFromAST ctx IdentOther . locValue) names of
                    Just refs -> ([], [], [Core.TxSetConstraints (Just refs) deferred])
                    Nothing -> ([], [unsupportedTransactionBarrier (Just "SET CONSTRAINTS")], [])

transactionModeEffects :: Bool -> Located ByteString -> SetEffectLists
transactionModeEffects isSession (L _ modeBS)
    | modeBS == "READ ONLY" = transactionReadModeEffects isSession True
    | modeBS == "READ WRITE" = transactionReadModeEffects isSession False
    | BS.isPrefixOf "SNAPSHOT " modeBS =
        ( []
        , [unsupportedTransactionBarrier (Just "SET TRANSACTION SNAPSHOT")]
        , []
        )
    | otherwise =
        ( []
        , [unsupportedTransactionBarrier (Just (TE.decodeUtf8 modeBS))]
        , []
        )

transactionReadModeEffects :: Bool -> Bool -> SetEffectLists
transactionReadModeEffects isSession readOnly
    | isSession =
        (
            [ Core.SetVariable
                Core.ScopeSession
                (Core.Name [Core.Ident "default_transaction_read_only"])
                (Core.SessionBool readOnly)
            ]
        , []
        , []
        )
    | otherwise = ([], [], [Core.TxSetReadOnly readOnly])

setItemStatementEffects :: AnalysisContext -> AST.SetScope -> Located AST.SetItem -> SetEffectLists
setItemStatementEffects ctx setScope (L _ item) =
    let (effects, barriers) = setItemEffects ctx setScope item
     in (effects, barriers, [])

contextScope :: AST.SetScope -> Core.SessionScope
contextScope = \case
    AST.SetScopeLocal -> Core.ScopeLocal
    AST.SetScopeGlobal -> Core.ScopeGlobal
    AST.SetScopeSession -> Core.ScopeSession
    AST.SetScopeNone -> Core.ScopeSession

systemVarScope :: Core.Name -> AST.SetScope -> Maybe Core.SessionScope
systemVarScope (Core.Name parts) keyword = case parts of
    [Core.Ident single] ->
        let isSys =
                (T.isPrefixOf "@@" single && not (T.isPrefixOf "@@@" single))
                    || not (T.isPrefixOf "@" single)
         in if isSys then Just (contextScope keyword) else Nothing
    Core.Ident qualifier : _
        | T.isPrefixOf "@@" qualifier ->
            case (T.toLower (T.dropWhile (== '@') qualifier), keyword) of
                ("global", AST.SetScopeNone) -> Just Core.ScopeGlobal
                ("global", AST.SetScopeGlobal) -> Just Core.ScopeGlobal
                ("session", AST.SetScopeNone) -> Just Core.ScopeSession
                ("session", AST.SetScopeSession) -> Just Core.ScopeSession
                _ -> Nothing
    _ -> Nothing

type SetEffects = ([Core.SessionEffect], [Core.ScopedBarrier])

noSetEffects :: SetEffects
noSetEffects = ([], [])

sessionEffects :: [Core.SessionEffect] -> SetEffects
sessionEffects effects = (effects, [])

barrierEffects :: [Core.ScopedBarrier] -> SetEffects
barrierEffects barriers = ([], barriers)

setItemEffects :: AnalysisContext -> AST.SetScope -> AST.SetItem -> SetEffects
setItemEffects ctx setScope item = case AST.setItemTarget item of
    AST.SetTargetSpecial (L _ raw) -> setSpecialEffects ctx setScope values raw
    AST.SetTargetDuckVariable (L _ part) -> barrierEffects (duckVariableBarriers ctx part)
    AST.SetTargetUserVar (L _ raw) -> setUserVariableEffects ctx setScope raw
    AST.SetTargetSysVar (L _ raw) -> setSystemVariableEffects ctx setScope values raw
    AST.SetTargetName (L sp astName) -> setNamedTargetEffects ctx setScope values sp astName
    where
        values = map locValue (AST.setItemValue item)

duckVariableBarriers :: AnalysisContext -> AST.NamePart -> [Core.ScopedBarrier]
duckVariableBarriers ctx part =
    let name = canonicalIdent ctx IdentOther part
     in [ unknownSessionBarrier (Just "DuckDB session variable")
        , Core.ScopedBarrier
            (Core.UserVariableScope name)
            Core.UnknownSessionEffectBarrier
            (Just "DuckDB session variable")
        ]

setUserVariableEffects :: AnalysisContext -> AST.SetScope -> ByteString -> SetEffects
setUserVariableEffects ctx setScope raw
    | setScope /= AST.SetScopeNone =
        barrierEffects
            [ unknownSessionBarrier
                (Just "SET user variable with an unmodeled scope modifier")
            ]
    | otherwise =
        let varIdent = canonicalIdent ctx IdentOther (AST.NamePart raw False)
         in barrierEffects
                [ Core.ScopedBarrier
                    (Core.UserVariableScope varIdent)
                    Core.UnknownSessionEffectBarrier
                    (Just ("user variable " <> Core.identText varIdent))
                ]

setSystemVariableEffects ::
    AnalysisContext -> AST.SetScope -> [AST.Expr] -> ByteString -> SetEffects
setSystemVariableEffects ctx setScope values raw =
    case parseSysVarName ctx raw of
        Nothing -> barrierEffects [unknownSessionBarrier (Just (TE.decodeUtf8 raw))]
        Just name -> setNamedVariableEffects ctx setScope values name

setNamedTargetEffects ::
    AnalysisContext -> AST.SetScope -> [AST.Expr] -> ByteSpan -> AST.Name -> SetEffects
setNamedTargetEffects ctx setScope values sp astName =
    case nameFromAST ctx IdentOther astName of
        Nothing ->
            barrierEffects
                [unknownSessionBarrier (Just (TE.decodeUtf8 (unsafeSliceSource ctx sp)))]
        Just name -> setNamedVariableEffects ctx setScope values name

setSpecialEffects :: AnalysisContext -> AST.SetScope -> [AST.Expr] -> ByteString -> SetEffects
setSpecialEffects ctx setScope values raw = case raw of
    "NAMES" -> setNamesEffects ctx values
    "CHARSET" -> setCharsetEffects ctx values
    "ROLE" -> setRoleEffects ctx setScope values
    "SESSION AUTHORIZATION" -> setSessionAuthorizationEffects ctx setScope values
    _ -> barrierEffects [unknownSessionBarrier (Just (TE.decodeUtf8 raw))]

setNamesEffects :: AnalysisContext -> [AST.Expr] -> SetEffects
setNamesEffects ctx = \case
    [AST.ExprDefault] ->
        sessionEffects [Core.ResetVariable Core.ScopeSession (Core.Name [Core.Ident "names"])]
    [cs] ->
        sessionEffects
            [ Core.SetVariable
                Core.ScopeSession
                (Core.Name [Core.Ident "names"])
                (Core.SessionText (sessionText ctx cs))
            ]
    [cs, coll] ->
        sessionEffects
            [ Core.SetVariable
                Core.ScopeSession
                (Core.Name [Core.Ident "names"])
                (Core.SessionText (sessionText ctx cs <> " COLLATE " <> sessionText ctx coll))
            ]
    _ -> noSetEffects

setCharsetEffects :: AnalysisContext -> [AST.Expr] -> SetEffects
setCharsetEffects ctx = \case
    [AST.ExprDefault] ->
        sessionEffects [Core.ResetVariable Core.ScopeSession (Core.Name [Core.Ident "names"])]
    [cs] ->
        sessionEffects
            [ Core.SetVariable
                Core.ScopeSession
                (Core.Name [Core.Ident "charset"])
                (Core.SessionText (sessionText ctx cs))
            ]
    _ -> noSetEffects

setRoleEffects :: AnalysisContext -> AST.SetScope -> [AST.Expr] -> SetEffects
setRoleEffects ctx setScope values =
    case values of
        [v]
            | isNoneOrDefault v ->
                sessionEffects [Core.ResetCurrentUser scope]
        [AST.ExprColumn (L _ (AST.Name [L _ p]))] ->
            sessionEffects [Core.SetCurrentUser scope (canonicalIdent ctx IdentOther p)]
        [AST.ExprLiteral lit]
            | Just txt <- decodeStringLiteral lit ->
                sessionEffects
                    [Core.SetCurrentUser scope (foldIdentText (ctxIdentRules ctx) IdentOther False txt)]
        _ ->
            barrierEffects
                [unknownSessionBarrier (Just (TE.decodeUtf8 (unitSource ctx)))]
    where
        scope = contextScope setScope

setSessionAuthorizationEffects :: AnalysisContext -> AST.SetScope -> [AST.Expr] -> SetEffects
setSessionAuthorizationEffects ctx setScope values =
    case values of
        [v]
            | isNoneOrDefault v ->
                sessionEffects [Core.ResetSessionUser scope]
        [AST.ExprColumn (L _ (AST.Name [L _ p]))] ->
            sessionEffects [Core.SetSessionUser scope (canonicalIdent ctx IdentOther p)]
        [AST.ExprLiteral lit]
            | Just txt <- decodeStringLiteral lit ->
                sessionEffects
                    [Core.SetSessionUser scope (foldIdentText (ctxIdentRules ctx) IdentOther False txt)]
        _ ->
            barrierEffects
                [unknownSessionBarrier (Just (TE.decodeUtf8 (unitSource ctx)))]
    where
        scope = contextScope setScope

isNoneOrDefault :: AST.Expr -> Bool
isNoneOrDefault = \case
    AST.ExprDefault -> True
    AST.ExprBareKeyword (L _ k) -> T.toLower (TE.decodeUtf8 k) == "none"
    AST.ExprColumn (L _ (AST.Name [L _ (AST.NamePart k False)])) -> T.toLower (TE.decodeUtf8 k) == "none"
    _ -> False

sessionText :: AnalysisContext -> AST.Expr -> Text
sessionText ctx expr = case exprValue ctx expr of
    Core.SessionText text -> text
    Core.SessionBool True -> "true"
    Core.SessionBool False -> "false"
    Core.SessionInteger value -> T.pack (show value)
    Core.SessionDefault -> "DEFAULT"
    Core.SessionNames names -> T.intercalate "." (map Core.nameText names)

setNamedVariableEffects :: AnalysisContext -> AST.SetScope -> [AST.Expr] -> Core.Name -> SetEffects
setNamedVariableEffects ctx setScope values name =
    case lastVariableName name of
        "schema"
            | ctxDialect ctx == DuckDB
            , contextScope setScope == Core.ScopeSession ->
                let selected = case searchPathValue ctx values of
                        Just (Core.SearchPathExplicit [Core.SearchPathName (Core.Name [part])]) -> Just part
                        _ -> Nothing
                 in sessionEffects
                        [ Core.SetVariable
                            Core.ScopeSession
                            name
                            (maybe Core.SessionDefault (exprValue ctx) (listToMaybe values))
                        , Core.SelectDuckSchema selected
                        ]
        "search_path" -> setSearchPathEffects ctx setScope values name
        key
            | key `elem` ["foreign_keys", "foreign_key_checks"] ->
                setBooleanVariableEffects
                    setScope
                    values
                    name
                    "foreign_keys"
                    Core.SetForeignKeyChecks
        key
            | ctxDialect ctx `elem` [MySQL, MariaDB]
            , key `elem` map Core.mysqlDefaultEngineSetting [False, True]
            , Just scope <- systemVarScope name setScope ->
                sessionEffects
                    [ Core.SetVariable
                        scope
                        (Core.Name [Core.Ident key])
                        (maybe Core.SessionDefault (exprValue ctx) (listToMaybe values))
                    ]
        "autocommit" ->
            setBooleanVariableEffects
                setScope
                values
                name
                "autocommit"
                Core.SetAutocommit
        key
            | [Core.Ident spelling] <- Core.nameParts name
            , not (T.isPrefixOf "@" spelling)
            , contextScope setScope == Core.ScopeSession
            , scopedRuntimeSetting ctx key
            , [value] <- values
            , pureSettingValue value ->
                ([Core.SetSessionConfigKey key (exprValue ctx value)], [sessionConfigBarrier key])
        _ ->
            sessionEffects
                [ Core.SetVariable
                    (contextScope setScope)
                    name
                    (maybe Core.SessionDefault (exprValue ctx) (listToMaybe values))
                ]

pureSettingValue :: AST.Expr -> Bool
pureSettingValue = \case
    AST.ExprLiteral _ -> True
    AST.ExprBoolean _ -> True
    AST.ExprDefault -> True
    AST.ExprBareKeyword _ -> True
    AST.ExprColumn (L _ (AST.Name [_])) -> True
    _ -> False

lastVariableName :: Core.Name -> Text
lastVariableName name =
    T.dropWhile (== '@') $
        maybe "" (T.toLower . Core.identText) (listToMaybe (reverse (Core.nameParts name)))

setSearchPathEffects :: AnalysisContext -> AST.SetScope -> [AST.Expr] -> Core.Name -> SetEffects
setSearchPathEffects ctx setScope values name =
    case systemVarScope name setScope of
        Nothing ->
            barrierEffects
                [ unknownSessionBarrier
                    (Just "SET search_path with an unmodeled scope or qualifier")
                ]
        Just effScope -> setSearchPathAtScope ctx values effScope

setSearchPathAtScope :: AnalysisContext -> [AST.Expr] -> Core.SessionScope -> SetEffects
setSearchPathAtScope ctx values effScope =
    case searchPathValue ctx values of
        -- A single DuckDB component can denote a schema, a catalog, or a
        -- failed switch. Use the same binder operation as USE/SET schema.
        Just (Core.SearchPathExplicit [Core.SearchPathName (Core.Name [part])])
            | ctxDialect ctx == DuckDB
            , effScope == Core.ScopeSession ->
                sessionEffects [Core.SelectDuckSchema (Just part)]
        Just path -> sessionEffects [Core.SetSearchPath effScope path]
        Nothing ->
            barrierEffects
                [unknownSessionBarrier (Just "SET search_path with a non-name value")]

setBooleanVariableEffects ::
    AST.SetScope ->
    [AST.Expr] ->
    Core.Name ->
    Text ->
    (Core.SessionScope -> Bool -> Core.SessionEffect) ->
    SetEffects
setBooleanVariableEffects setScope values name label mkEffect =
    case listToMaybe values >>= exprBool of
        Nothing ->
            barrierEffects
                [unknownSessionBarrier (Just ("SET " <> label <> " with a non-boolean value"))]
        Just enabled -> setBooleanAtScope name setScope enabled label mkEffect

setBooleanAtScope ::
    Core.Name ->
    AST.SetScope ->
    Bool ->
    Text ->
    (Core.SessionScope -> Bool -> Core.SessionEffect) ->
    SetEffects
setBooleanAtScope name setScope enabled label mkEffect =
    case systemVarScope name setScope of
        Nothing ->
            barrierEffects
                [ unknownSessionBarrier
                    (Just ("SET " <> label <> " with an unmodeled scope or qualifier"))
                ]
        Just effScope -> sessionEffects [mkEffect effScope enabled]

searchPathValue :: AnalysisContext -> [AST.Expr] -> Maybe Core.SearchPathValue
searchPathValue ctx = \case
    [AST.ExprDefault] -> Just Core.SearchPathDefault
    [AST.ExprColumn (L _ (AST.Name [L _ (AST.NamePart raw False)]))]
        | T.toLower (TE.decodeUtf8 raw) == "default" ->
            Just Core.SearchPathDefault
    values -> Core.SearchPathExplicit . concat <$> traverse (searchPathEntries ctx) values

searchPathEntries :: AnalysisContext -> AST.Expr -> Maybe [Core.SearchPathEntry]
searchPathEntries ctx expr
    | ctxDialect ctx == DuckDB = case expr of
        AST.ExprColumn (L _ (AST.Name [L _ part])) -> duckPath ctx (unquoteNamePart part)
        AST.ExprLiteral (AST.Literal LitString raw) -> unquoteLiteral (TE.decodeUtf8 raw) >>= duckPath ctx
        _ -> Nothing
searchPathEntries ctx expr = case expr of
    AST.ExprColumn (L _ (AST.Name [L _ part]))
        | AST.namePartQuoted part && T.null (unquoteNamePart part) -> Nothing
        | unquoteNamePart part == "$user" -> Just [Core.SearchPathCurrentUser]
        | otherwise ->
            Just [Core.SearchPathName (Core.Name [canonicalIdent ctx IdentRelation part])]
    AST.ExprColumn (L _ astName) ->
        (: []) . Core.SearchPathName <$> nameFromAST ctx IdentRelation astName
    AST.ExprParam AST.ParamPositional raw
        | raw == "$user" -> Just [Core.SearchPathCurrentUser]
    AST.ExprLiteral (AST.Literal LitString raw)
        -- PostgreSQL quotes each SET argument before reading the GUC list.
        -- A literal is one schema name, not a new list or identifier token.
        | ctxDialect ctx == PostgreSQL -> do
            name <- unquoteLiteral (TE.decodeUtf8 raw)
            pure $ case name of
                "" -> []
                "$user" -> [Core.SearchPathCurrentUser]
                _ -> [Core.SearchPathName (Core.Name [foldIdentText (ctxIdentRules ctx) IdentRelation True name])]
        | otherwise ->
            unquoteLiteral (TE.decodeUtf8 raw) >>= literalSearchPathEntries ctx
    _ -> Nothing

-- DuckDB parses the setting value itself, including dots and commas
-- inside double quotes. It does not trim path entries or expand $user.
-- Only the embedded memory catalog has a known identity here.
duckPath :: AnalysisContext -> Text -> Maybe [Core.SearchPathEntry]
duckPath _ "" = Just []
duckPath ctx value = splitIdentifierList ',' value >>= traverse entry
    where
        entry raw = do
            parts <- splitIdentifierList '.' raw >>= traverse ident
            case parts of
                [schema] | schema `notElem` [Core.Ident "memory", Core.Ident "temp", Core.Ident "system"] -> named parts
                [Core.Ident "memory", _] -> named parts
                _ -> Nothing
        named = Just . Core.SearchPathName . Core.Name
        ident raw = do
            guard (raw == T.strip raw)
            (word, quoted) <- literalIdentifierPart raw
            pure (foldIdentText (ctxIdentRules ctx) IdentRelation quoted word)

literalSearchPathEntries :: AnalysisContext -> Text -> Maybe [Core.SearchPathEntry]
literalSearchPathEntries ctx value = do
    parts <- splitIdentifierList ',' value
    traverse parseOne (filter (not . T.null . T.strip) parts)
    where
        parseOne part = do
            (nameText, quoted) <- literalIdentifierPart part
            if nameText == "$user"
                then Just Core.SearchPathCurrentUser
                else
                    Just
                        (Core.SearchPathName (Core.Name [foldIdentText (ctxIdentRules ctx) IdentRelation quoted nameText]))

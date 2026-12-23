-- | Pure built-in predicates, table-function classifiers, and scalar value decoders.
module Occam.Frontend.Semantics.Pure (
    TableFunctionKind (..),
    extractPathsFromFunctionArgs,
    isNonNullScalarLiteral,
    isUnconditionalCountExpr,
    isOrderInsensitiveCountExpr,
    isEmptyClickHouseTuple,
    isValuesMarker,
    indexColumnIdent,
    decodeStringLiteral,
    exprBool,
    exprValue,
    parseSysVarName,
    mysqlLastInsertIdVariable,
    mysqlSessionVariable,
    pragmaBool,
    pragmaSessionValue,
    dedupPreserve,
    collectAstTypeNames,
    typeNameCoreRefs,
    declaredColumnStorageFeatures,
    explicitDuckPeerFeatures,
    outerWrittenCast,
    sqliteDeclaredTypeName,
    createViewPopulation,
    hasPostgreSQLPartialConflict,
) where

import Control.Monad (guard, zipWithM)
import Data.ByteString qualified as BS
import Data.Char (isAsciiUpper, isDigit, toLower)
import Data.Foldable qualified as Foldable
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core
import Occam.Frontend.AST.DDL qualified as AST
import Occam.Frontend.AST.DML qualified as AST
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    canonicalIdent,
    foldIdentText,
    nameFromAST,
    splitIdentifierList,
    unquoteLiteral,
    unquoteNamePart,
    unsafeSliceSource,
 )
import Occam.Frontend.Lexer (LiteralKind (..), asciiEqCI)
import Occam.Frontend.Semantics.Builtin (isUnmodifiedCall)
import Occam.Frontend.Span (Located (..))
import Occam.Parser.Dialect (DialectProfile (dialectGrammar))
import Occam.Parser.Grammar (
    CreateObjectSpec (..),
    ObjectTargetKind (..),
    createSpecOf,
    isSupported,
 )
import Occam.Parser.Types (SQLDialect (..))
import Text.Read (readMaybe)

-- | PostgreSQL defaults to WITH DATA. Other dialects are not modeled here.
createViewPopulation :: AnalysisContext -> AST.CreateView -> Maybe Core.MaterializedViewPopulation
createViewPopulation ctx cv
    | ctxDialect ctx == PostgreSQL && AST.createViewMaterialized cv =
        Just (if AST.createViewWithData cv == Just False then Core.ViewUnpopulated else Core.ViewPopulated)
    | otherwise = Nothing

{- | True when PostgreSQL @ON CONFLICT ... DO UPDATE@ assignments use partial
row targets, which make the INSERT target relation itself unsafe to record.
-}
hasPostgreSQLPartialConflict :: AnalysisContext -> [Located AST.Assignment] -> Bool
hasPostgreSQLPartialConflict ctx assignments =
    ctxDialect ctx == PostgreSQL
        && not (all (null . AST.assignmentPartialRoots . locValue) assignments)

{- | Features from a written storage declaration, not an inferred
query output or a user-defined type. DuckDB cannot update certain
container types in place. Separately, numeric comparison can tie
distinct result representations: signed zeros and normalized intervals in
DuckDB (including known containers and dynamically typed VARIANT), and
an integer versus its real counterpart in SQLite BLOB or untyped columns.
-}
declaredColumnStorageFeatures ::
    AnalysisContext -> Maybe AST.TypeName -> [Core.ColumnStorageFeature]
declaredColumnStorageFeatures ctx mType = case ctxDialect ctx of
    DuckDB ->
        [Core.ReinsertOnColumnUpdate | maybe False needsReplacement mType]
            ++ [Core.SortPeersCanDifferInResult | maybe False duckPeerStorage mType]
    SQLite ->
        [Core.SortPeersCanDifferInResult | maybe True sqliteBlobAffinity mType]
            ++ [Core.SortPeersCanDifferInSqliteStrictTable | (mType >>= sqliteDeclaredTypeName) == Just "any"]
    _ -> []
    where
        -- SQLite checks INTEGER and TEXT affinity before BLOB. Restrict
        -- this proof to the declared type name already extracted.
        sqliteBlobAffinity ty
            | Just name <- sqliteDeclaredTypeName ty =
                "blob" `T.isInfixOf` name
                    && not (any (`T.isInfixOf` name) ["int", "char", "clob", "text"])
            | otherwise = False
        builtinTypeName ty
            | [L _ (AST.NamePart raw False)] <- AST.typeNameParts ty =
                Just (T.toLower (TE.decodeUtf8 raw))
            | otherwise = Nothing
        -- Postfix array dimensions preserve the leaf's peer behavior.
        -- A VARIANT can hold values such as signed zeros without a declared type
        -- argument. Otherwise recurse only through known containers.
        duckPeerStorage ty
            | Just name <- builtinTypeName ty =
                name
                    `elem` ["float", "float4", "float8", "real", "double", "double precision", "interval", "variant"]
                    || ( name `elem` ["array", "list", "struct", "map", "union"]
                            && any (nestedTypeHas duckPeerStorage . locValue) (AST.typeNameArgs ty)
                       )
            | otherwise = False
        needsReplacement ty
            | AST.typeNameArrayDims ty > 0 = True
            | [L _ (AST.NamePart raw False)] <- AST.typeNameParts ty =
                case T.toLower (TE.decodeUtf8 raw) of
                    "variant" -> True
                    "list" -> hasArgs ty
                    "array" -> hasArgs ty
                    "map" -> hasArgs ty
                    "union" -> hasArgs ty
                    "struct" -> any (nestedTypeHas needsReplacement . locValue) (AST.typeNameArgs ty)
                    _ -> False
            | otherwise = False
        hasArgs = not . null . AST.typeNameArgs
        nestedTypeHas test = \case
            AST.TypeArgType (L _ ty) -> test ty
            AST.TypeArgField _ (L _ ty) -> test ty
            _ -> False

{- | The written SQLite declaration represented by one base name and
recognized type suffixes. The frontend also places COLLATE/name pairs
in the suffix; those are not part of the declared type.
-}
sqliteDeclaredTypeName :: AST.TypeName -> Maybe Text
sqliteDeclaredTypeName ty
    | AST.typeNameArrayDims ty == 0
    , [part] <- AST.typeNameParts ty =
        Just (T.unwords (map normalized (part : withoutCollations (AST.typeNameSuffix ty))))
    | otherwise = Nothing
    where
        normalized (L _ part) = T.map (\c -> if isAsciiUpper c then toLower c else c) (unquoteNamePart part)
        withoutCollations (L _ (AST.NamePart word False) : _ : rest)
            | asciiEqCI word "COLLATE" = withoutCollations rest
        withoutCollations (part : rest) = part : withoutCollations rest
        withoutCollations [] = []

{- | The outer written cast, ignoring parentheses but never selecting a
cast from a subexpression.
-}
outerWrittenCast :: AST.Expr -> Maybe (AST.CastStyle, AST.TypeName)
outerWrittenCast (AST.ExprParen (L _ expr)) = outerWrittenCast expr
outerWrittenCast (AST.ExprCast style _ (L _ ty)) = Just (style, ty)
outerWrittenCast _ = Nothing

{- | A known scalar DuckDB output can use an explicit cast to prove only
its comparison-peer feature, not a storage mutation or a wider type
environment.
-}
explicitDuckPeerFeatures :: AnalysisContext -> AST.Expr -> [Core.ColumnStorageFeature]
explicitDuckPeerFeatures ctx expr =
    [ Core.SortPeersCanDifferInResult
    | ctxDialect ctx == DuckDB
    , Just (style, ty) <- [outerWrittenCast expr]
    , style `elem` [AST.CastDoubleColon, AST.CastFunction, AST.CastTryFunction]
    , Core.SortPeersCanDifferInResult `elem` declaredColumnStorageFeatures ctx (Just ty)
    ]

-- | Classification of a table-valued function in @FROM@.
data TableFunctionKind
    = PureGenerator
    | FileTable ![Text]
    | Unmodeled
    deriving (Eq, Show)

isPathParamName :: Text -> Bool
isPathParamName name = T.toLower name `elem` ["files", "filename", "path", "paths"]

-- | Extract file path literals from positional or named table-function arguments.
extractPathsFromFunctionArgs :: [AST.FunctionArg] -> [Text]
extractPathsFromFunctionArgs args = firstPositional ++ namedPaths
    where
        firstPositional = case args of
            AST.FunctionArgExpr (L _ expr) : _ -> collectStringLiterals expr
            AST.FunctionArgVariadic (L _ expr) : _ -> collectStringLiterals expr
            AST.FunctionArgNulls (L _ expr) _ : _ -> collectStringLiterals expr
            _ -> []
        namedPaths = concatMap collectNamed args
        collectNamed = \case
            AST.FunctionArgNamed (L _ part) (L _ expr)
                | isPathParamName (unquoteNamePart part) -> collectStringLiterals expr
            _ -> []

collectStringLiterals :: AST.Expr -> [Text]
collectStringLiterals = \case
    AST.ExprLiteral lit
        | Just txt <- decodeStringLiteral lit -> [txt]
    AST.ExprUnicodeEscape (L _ lit) _
        | Just txt <- decodeStringLiteral lit -> [txt]
    AST.ExprArray elems -> concatMap (collectStringLiterals . locValue) elems
    _ -> []

-- | Decode a string-like SQL literal into its unescaped text payload.
decodeStringLiteral :: AST.Literal -> Maybe Text
decodeStringLiteral (AST.Literal kind raw) = case kind of
    LitString -> unquoteSingleOrDouble (TE.decodeUtf8 raw)
    LitNationalString -> unquotePrefixed 'n' (TE.decodeUtf8 raw)
    LitEscapeString -> unquotePrefixed 'e' (TE.decodeUtf8 raw)
    LitUnicodeString -> do
        let txt = TE.decodeUtf8 raw
        (p1, rest1) <- T.uncons txt
        (p2, rest2) <- T.uncons rest1
        guard ((p1 == 'u' || p1 == 'U') && p2 == '&')
        unquoteSingleOrDouble rest2
    LitDollarString -> unquoteDollar (TE.decodeUtf8 raw)
    _ -> Nothing
    where
        unquoteSingleOrDouble txt = case unquoteLiteral txt of
            Just res -> Just res
            Nothing -> do
                (open, rest) <- T.uncons txt
                (interior, close) <- T.unsnoc rest
                guard (open == close && open `elem` ['\'', '"'])
                Just (T.replace (T.replicate 2 (T.singleton close)) (T.singleton close) interior)
        unquotePrefixed ch txt = do
            (p, rest) <- T.uncons txt
            guard (p == ch || p == toEnum (fromEnum ch - 32))
            unquoteSingleOrDouble rest
        unquoteDollar txt = do
            guard (T.isPrefixOf "$" txt)
            let afterFirst = T.drop 1 txt
                (tag, rest) = T.breakOn "$" afterFirst
            guard (not (T.null rest))
            let delim = "$" <> tag <> "$"
            T.stripPrefix delim txt >>= T.stripSuffix delim

-- | True for non-NULL scalar literals (and unary @+@/@-@ wrapped literals).
isNonNullScalarLiteral :: AST.Expr -> Bool
isNonNullScalarLiteral = \case
    AST.ExprLiteral (AST.Literal kind _) -> kind /= LitBitString
    AST.ExprTypedString {} -> True
    AST.ExprInterval (L _ inner) _ -> isNonNullScalarLiteral inner
    AST.ExprUnicodeEscape {} -> True
    AST.ExprBoolean _ -> True
    AST.ExprUnary AST.UnaryNegate (L _ inner) -> isNonNullScalarLiteral inner
    AST.ExprUnary AST.UnaryPositive (L _ inner) -> isNonNullScalarLiteral inner
    _ -> False

-- | True for an unconditional @COUNT(*)@ or @COUNT(non_null_literal)@ call when unshadowed.
isUnconditionalCountExpr :: AnalysisContext -> AST.Expr -> Bool -> Bool
isUnconditionalCountExpr ctx expr pureTableEnabled =
    maybe False countArgAlwaysNonNull (plainCountArg ctx expr pureTableEnabled)

{- | Such a count can observe the argument's nullness, but cannot distinguish
an input row permutation. This does not say that all its inputs are non-null.
-}
isOrderInsensitiveCountExpr :: AnalysisContext -> AST.Expr -> Bool
isOrderInsensitiveCountExpr ctx expr = case plainCountArg ctx expr (ctxPureTableEnabled ctx) of
    Just (AST.FunctionArgExpr (L _ AST.ExprColumn {})) -> True
    Just arg -> countArgAlwaysNonNull arg
    Nothing -> False

countArgAlwaysNonNull :: AST.FunctionArg -> Bool
countArgAlwaysNonNull = \case
    AST.FunctionArgStar -> True
    AST.FunctionArgExpr (L _ arg) -> isNonNullScalarLiteral arg
    _ -> False

plainCountArg :: AnalysisContext -> AST.Expr -> Bool -> Maybe AST.FunctionArg
plainCountArg ctx expr pureTableEnabled
    | not pureTableEnabled = Nothing
    | AST.ExprParen (L _ inner) <- expr = plainCountArg ctx inner pureTableEnabled
    | AST.ExprCall (L _ fn) <- expr
    , Just ident <- countIdent (locValue (AST.functionName fn))
    , matchesName ident "count"
    , null (AST.functionParamArgs fn)
    , null (AST.functionOrderBy fn)
    , null (AST.functionWithinGroup fn)
    , Nothing <- AST.functionFilter fn
    , Nothing <- AST.functionNullTreatment fn
    , Nothing <- AST.functionOver fn
    , not (AST.functionDistinct fn)
    , [L _ arg] <- AST.functionArgs fn =
        Just arg
    | otherwise = Nothing
    where
        dialect = ctxDialect ctx
        rules = ctxIdentRules ctx
        matchesName part expected =
            canonicalIdent ctx IdentOther part == foldIdentText rules IdentOther False expected
        countIdent (AST.Name parts) = case parts of
            [L _ ident] -> Just ident
            [L _ schema, L _ ident]
                | dialect == PostgreSQL && matchesName schema "pg_catalog" -> Just ident
            _ -> Nothing

-- | True for ClickHouse's zero-argument @tuple()@ placeholder in @ORDER BY@ / @PRIMARY KEY@.
isEmptyClickHouseTuple :: AST.Expr -> Bool
isEmptyClickHouseTuple = \case
    AST.ExprCall (L _ fn)
        | isUnmodifiedCall fn
        , null (AST.functionArgs fn)
        , AST.Name [L _ (AST.NamePart raw False)] <- locValue (AST.functionName fn) ->
            T.toLower (TE.decodeUtf8 raw) == "tuple"
    _ -> False

-- | True when @fn@ is the MySQL/MariaDB @VALUES(col)@ proposed-row marker in @ON DUPLICATE KEY UPDATE@.
isValuesMarker :: AST.FunctionCall -> Bool
isValuesMarker fn =
    isUnmodifiedCall fn
        && case locValue (AST.functionName fn) of
            AST.Name [L _ (AST.NamePart raw False)] -> T.toLower (TE.decodeUtf8 raw) == "values"
            _ -> False

-- | Extract a DDL key column, not an arbitrary expression's inputs.
indexColumnIdent :: AnalysisContext -> AST.IndexKeyPart -> Maybe Core.Ident
indexColumnIdent ctx kp = case keyExpr (locValue (AST.indexKeyExpr kp)) of
    -- SQLite accepts a single-quoted column name as the entire index
    -- term. Neither general expressions nor UPSERT targets use this rule.
    AST.ExprLiteral (AST.Literal LitString raw)
        | ctxDialect ctx == SQLite -> Just (canonicalIdent ctx IdentColumn (AST.NamePart raw True))
    AST.ExprColumn (L _ (AST.Name [L _ part])) ->
        case AST.indexKeyPrefixLength kp of
            Nothing -> Just (canonicalIdent ctx IdentColumn part)
            Just (L _ (AST.ExprLiteral (AST.Literal LitNumber raw)))
                | ctxDialect ctx `elem` [MySQL, MariaDB]
                , not (BS.null raw)
                , BS.all (\b -> b >= 48 && b <= 57) raw ->
                    Just (canonicalIdent ctx IdentColumn part)
            _ -> Nothing
    _ -> Nothing
    where
        -- SQLite still indexes a single column under parentheses and
        -- COLLATE. Other expressions, including function calls, stay opaque.
        keyExpr expr | ctxDialect ctx /= SQLite = expr
        keyExpr (AST.ExprParen (L _ inner)) = keyExpr inner
        keyExpr (AST.ExprCollate (L _ inner) _) = keyExpr inner
        keyExpr expr = expr

-- | Parse a boolean literal or keyword identifier (@ON@/@OFF@, @TRUE@/@FALSE@, @1@/@0@).
exprBool :: AST.Expr -> Maybe Bool
exprBool = \case
    AST.ExprBoolean b -> Just b
    AST.ExprLiteral (AST.Literal LitNumber raw) ->
        (/= (0 :: Integer)) <$> readMaybe (T.unpack (TE.decodeUtf8 raw))
    AST.ExprLiteral lit
        | Just txt <- decodeStringLiteral lit ->
            case T.toLower txt of
                "on" -> Just True
                "true" -> Just True
                "1" -> Just True
                "off" -> Just False
                "false" -> Just False
                "0" -> Just False
                _ -> Nothing
    AST.ExprBareKeyword (L _ raw) -> keywordBool raw
    AST.ExprColumn (L _ (AST.Name [L _ (AST.NamePart raw _)])) -> keywordBool raw
    _ -> Nothing
    where
        keywordBool raw = case T.toLower (TE.decodeUtf8 raw) of
            "on" -> Just True
            "true" -> Just True
            "off" -> Just False
            "false" -> Just False
            _ -> Nothing

-- | Evaluate a session variable assignment expression into a 'Core.SessionValue'.
exprValue :: AnalysisContext -> AST.Expr -> Core.SessionValue
exprValue ctx = \case
    AST.ExprBoolean b -> Core.SessionBool b
    AST.ExprNull -> Core.SessionText "NULL"
    AST.ExprDefault -> Core.SessionDefault
    AST.ExprLiteral (AST.Literal LitNumber raw) ->
        let txt = TE.decodeUtf8 raw
         in maybe (Core.SessionText txt) Core.SessionInteger (readMaybe (T.unpack txt))
    AST.ExprLiteral lit ->
        maybe
            (Core.SessionText (TE.decodeUtf8 (AST.literalRaw lit)))
            Core.SessionText
            (decodeStringLiteral lit)
    AST.ExprUnicodeEscape (L _ lit) _ ->
        maybe
            (Core.SessionText (TE.decodeUtf8 (AST.literalRaw lit)))
            Core.SessionText
            (decodeStringLiteral lit)
    AST.ExprUnary AST.UnaryNegate (L _ (AST.ExprLiteral (AST.Literal LitNumber raw))) ->
        let txt = "-" <> TE.decodeUtf8 raw
         in maybe (Core.SessionText txt) Core.SessionInteger (readMaybe (T.unpack txt))
    AST.ExprUnary AST.UnaryPositive (L _ (AST.ExprLiteral (AST.Literal LitNumber raw))) ->
        let txt = TE.decodeUtf8 raw
         in maybe (Core.SessionText txt) Core.SessionInteger (readMaybe (T.unpack txt))
    AST.ExprBareKeyword (L _ raw) -> identOrKeyword (TE.decodeUtf8 raw)
    AST.ExprColumn (L _ (AST.Name [L _ (AST.NamePart raw False)])) -> identOrKeyword (TE.decodeUtf8 raw)
    AST.ExprColumn (L _ (AST.Name [L _ part@(AST.NamePart raw True)]))
        | ctxDialect ctx `elem` [MySQL, MariaDB] && BS.isPrefixOf "\"" raw ->
            Core.SessionText (unquoteNamePart part)
        | otherwise -> identOrKeyword (unquoteNamePart part)
    AST.ExprColumn (L sp _) -> Core.SessionText (TE.decodeUtf8 (unsafeSliceSource ctx sp))
    AST.ExprField (L sp1 _) (L sp2 _) ->
        let sp = sp1 <> sp2
         in Core.SessionText (TE.decodeUtf8 (unsafeSliceSource ctx sp))
    other -> Core.SessionText (renderExprFallback ctx other)
    where
        identOrKeyword raw = case T.toLower raw of
            "default" -> Core.SessionDefault
            "on" -> Core.SessionBool True
            "true" -> Core.SessionBool True
            "off" -> Core.SessionBool False
            "false" -> Core.SessionBool False
            _ -> Core.SessionText raw

renderExprFallback :: AnalysisContext -> AST.Expr -> Text
renderExprFallback ctx = \case
    AST.ExprUnary AST.UnaryNegate (L _ inner) -> "-" <> exprText inner
    AST.ExprUnary AST.UnaryPositive (L _ inner) -> "+" <> exprText inner
    AST.ExprBinary op (L sp1 e1) (L sp2 e2) ->
        let s1 = TE.decodeUtf8 (unsafeSliceSource ctx sp1)
            s2 = TE.decodeUtf8 (unsafeSliceSource ctx sp2)
         in if T.null s1 || T.null s2
                then exprText e1 <> " " <> binaryOpText op <> " " <> exprText e2
                else s1 <> " " <> binaryOpText op <> " " <> s2
    AST.ExprParen (L sp _) -> "(" <> TE.decodeUtf8 (unsafeSliceSource ctx sp) <> ")"
    AST.ExprParam _ raw -> TE.decodeUtf8 raw
    AST.ExprCall (L sp _) -> TE.decodeUtf8 (unsafeSliceSource ctx sp)
    _ -> ""
    where
        exprText e = case exprValue ctx e of
            Core.SessionText t -> t
            Core.SessionBool True -> "true"
            Core.SessionBool False -> "false"
            Core.SessionInteger n -> T.pack (show n)
            Core.SessionDefault -> "DEFAULT"
            Core.SessionNames ns -> T.intercalate "." (map Core.nameText ns)
        binaryOpText = \case
            AST.OpAdd -> "+"
            AST.OpSub -> "-"
            AST.OpMul -> "*"
            AST.OpDiv -> "/"
            AST.OpEq -> "="
            _ -> ""

-- | Parse a boolean setting from a @PRAGMA@ assignment value.
pragmaBool :: AST.PragmaValue -> Maybe Bool
pragmaBool assignment = case pragmaSessionValue assignment of
    Just (Core.SessionText value) -> boolSpelling (T.toLower value)
    Just (Core.SessionBool value) -> Just value
    Just (Core.SessionInteger n) -> Just (n /= 0)
    _ -> Nothing
    where
        boolSpelling raw
            | raw `elem` ["true", "yes", "on", "1"] = Just True
            | raw `elem` ["false", "no", "off", "0"] = Just False
            | otherwise = Nothing

-- | Decode a @PRAGMA@ assignment value into a 'Core.SessionValue'.
pragmaSessionValue :: AST.PragmaValue -> Maybe Core.SessionValue
pragmaSessionValue (AST.PragmaBare (L _ raw)) =
    let txt = TE.decodeUtf8 raw
     in case T.toLower txt of
            "true" -> Just (Core.SessionBool True)
            "false" -> Just (Core.SessionBool False)
            _ -> Just (Core.SessionText txt)
pragmaSessionValue (AST.PragmaValueExpr (L _ expr)) = case expr of
    AST.ExprBoolean b -> Just (Core.SessionBool b)
    AST.ExprLiteral (AST.Literal LitNumber raw) -> sessionInteger (TE.decodeUtf8 raw)
    AST.ExprLiteral lit -> Core.SessionText <$> decodeStringLiteral lit
    AST.ExprColumn (L _ (AST.Name [L _ (AST.NamePart raw True)])) ->
        Core.SessionText <$> unquoteLiteral (TE.decodeUtf8 raw)
    AST.ExprUnary AST.UnaryNegate (L _ (AST.ExprLiteral (AST.Literal LitNumber raw))) ->
        sessionInteger ("-" <> TE.decodeUtf8 raw)
    AST.ExprUnary AST.UnaryPositive (L _ (AST.ExprLiteral (AST.Literal LitNumber raw))) ->
        sessionInteger (TE.decodeUtf8 raw)
    _ -> Nothing
    where
        sessionInteger value
            | T.all isDigit (T.dropWhile (== '-') value) = Core.SessionInteger <$> readMaybe (T.unpack value)
            | otherwise = Nothing

-- | Deduplicate a list while preserving the first-seen element order.
dedupPreserve :: (Ord a) => [a] -> [a]
dedupPreserve = reverse . fst . Foldable.foldl' step ([], Set.empty)
    where
        step (acc, seen) x
            | Set.member x seen = (acc, seen)
            | otherwise = (x : acc, Set.insert x seen)

-- | Flatten a 'AST.TypeName' together with all nested 'AST.TypeName' arguments.
collectAstTypeNames :: AST.TypeName -> [AST.TypeName]
collectAstTypeNames ty = ty : concatMap (collectArg . locValue) (AST.typeNameArgs ty)
    where
        collectArg = \case
            AST.TypeArgType (L _ inner) -> collectAstTypeNames inner
            AST.TypeArgField _ (L _ inner) -> collectAstTypeNames inner
            AST.TypeArgExpr _ -> []

dialectSupportsTypeOrDomain :: AnalysisContext -> Bool
dialectSupportsTypeOrDomain ctx =
    let g = dialectGrammar (ctxProfile ctx)
     in isSupported (cosCreate (createSpecOf g ObjType))
            || isSupported (cosCreate (createSpecOf g ObjDomain))

-- | Convert a 'AST.TypeName' and its nested type arguments into deduplicated 'Core.Name' references.
typeNameCoreRefs :: AnalysisContext -> AST.TypeName -> [Core.Name]
typeNameCoreRefs ctx tn
    | not (dialectSupportsTypeOrDomain ctx) = []
    | otherwise =
        dedupPreserve
            . mapMaybe (nameFromAST ctx IdentRelation . AST.Name . AST.typeNameParts)
            $ collectAstTypeNames tn

parseSysVarName :: AnalysisContext -> BS.ByteString -> Maybe Core.Name
parseSysVarName ctx raw = do
    parts <- splitIdentifierList '.' (TE.decodeUtf8 raw)
    let n = length parts
        foldOne idx part =
            let cls = if idx + 1 < n then IdentRelation else IdentOther
                trimmed = T.strip part
             in case T.stripPrefix "`" trimmed >>= T.stripSuffix "`" of
                    Just inner -> Just (foldIdentText (ctxIdentRules ctx) cls True inner)
                    Nothing -> Just (foldIdentText (ctxIdentRules ctx) cls False trimmed)
    Core.Name <$> zipWithM foldOne [0 ..] parts

mysqlLastInsertIdVariable :: Core.Name -> Bool
mysqlLastInsertIdVariable name =
    mysqlSessionVariable name `elem` [Just "last_insert_id", Just "identity"]

mysqlSessionVariable :: Core.Name -> Maybe Text
mysqlSessionVariable (Core.Name parts) =
    case map (T.toLower . Core.identText) parts of
        [name] -> Just (fromMaybe name (T.stripPrefix "@@" name))
        [scope, name] | scope `elem` ["@@session", "@@local"] -> Just name
        _ -> Nothing

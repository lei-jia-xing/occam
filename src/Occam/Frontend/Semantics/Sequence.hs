-- | PostgreSQL sequence-function extraction and unknown-call fencing.
module Occam.Frontend.Semantics.Sequence (
    SequenceEffect (..),
    SequenceState (..),
    initialSequenceState,
    sequenceRefFromExpr,
    sequenceFunctionEffect,
    pgDefaultSequence,
    sequenceExprEffect,
    isPostgresObjectCast,
    inIgnoredFunctionRoot,
    recordSequenceExpr,
    sequenceEffectsForStatement,
    tableDefaultSequenceBindings,
    pgDefaultBindingOps,
) where

import Data.List (unsnoc)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Occam.Core.Schema qualified as Core
import Occam.Core.Semantics qualified as Core
import Occam.Frontend.AST.DDL qualified as AST
import Occam.Frontend.AST.Expr qualified as AST
import Occam.Frontend.AST.Query qualified as AST
import Occam.Frontend.AST.Statement qualified as AST
import Occam.Frontend.Context (
    AnalysisContext (..),
    IdentifierClass (..),
    IdentifierRules,
    canonicalIdentText,
    literalRelationName,
    relationFromParts,
    relationRef,
    unquoteNamePart,
 )
import Occam.Frontend.Semantics.Builtin (
    isNiladicBuiltinName,
    isQuerySafeBuiltinName,
    isQuerySafeCallInCtx,
    isSpecialFuncQuerySafe,
    isUnmodifiedCall,
 )
import Occam.Frontend.Semantics.Pure (
    decodeStringLiteral,
    isUnconditionalCountExpr,
 )
import Occam.Frontend.Span (ByteSpan (..), Located (..))
import Occam.Parser.Types (SQLDialect (..))

-- | Effect of a PostgreSQL or DuckDB sequence-function call.
data SequenceEffect
    = SeqWrite !Core.NameRef
    | SeqRead !Core.NameRef
    | SeqMariaNext !Core.NameRef
    | SeqMariaPrevious !Core.NameRef
    | SeqUnknown
    deriving (Eq, Show)

-- | Accumulated sequence reads/writes and unknown-call flag for a statement.
data SequenceState = SequenceState
    { seqWrites :: ![Core.NameRef]
    , seqReads :: ![Core.NameRef]
    , seqPossiblePgAdvances :: ![Core.NameRef]
    , seqPossiblePgObservers :: ![Core.NameRef]
    , seqUnknown :: !Bool
    , seqUnresolvedSequenceCall :: !Bool
    , seqMariaNext :: ![Core.NameRef]
    , seqMariaPrevious :: ![Core.NameRef]
    , seqSeen :: !(Set Core.NameRef)
    , seqIgnoredRoots :: ![ByteSpan]
    }
    deriving (Eq, Show)

-- | Initial empty 'SequenceState' with optional ignored function spans.
initialSequenceState :: [ByteSpan] -> SequenceState
initialSequenceState ignoredRoots =
    SequenceState
        { seqWrites = []
        , seqReads = []
        , seqPossiblePgAdvances = []
        , seqPossiblePgObservers = []
        , seqUnknown = False
        , seqUnresolvedSequenceCall = False
        , seqMariaNext = []
        , seqMariaPrevious = []
        , seqSeen = Set.empty
        , seqIgnoredRoots = ignoredRoots
        }

-- | True when @sp@ falls inside any ignored function subtree root.
inIgnoredFunctionRoot :: [ByteSpan] -> ByteSpan -> Bool
inIgnoredFunctionRoot roots sp =
    any (\root -> spanStart root <= spanStart sp && spanEnd sp <= spanEnd root) roots

-- | Extract a sequence 'Core.NameRef' from a literal or @regclass@/@text@ cast expression.
sequenceRefFromExpr :: SQLDialect -> IdentifierRules -> AST.Expr -> Maybe Core.NameRef
sequenceRefFromExpr dialect rules = \case
    AST.ExprLiteral lit -> do
        txt <- decodeStringLiteral lit
        Core.Name parts <- literalRelationName rules txt
        pure (relationFromParts dialect parts)
    AST.ExprCast style (L _ inner) (L _ ty)
        | style `elem` [AST.CastFunction, AST.CastDoubleColon]
        , isSequenceCastType ty ->
            sequenceRefFromExpr dialect rules inner
    AST.ExprParen (L _ inner) -> sequenceRefFromExpr dialect rules inner
    _ -> Nothing
    where
        isSequenceCastType ty =
            null (AST.typeNameArgs ty)
                && null (AST.typeNameSuffix ty)
                && AST.typeNameArrayDims ty == 0
                && case AST.typeNameParts ty of
                    [L _ (AST.NamePart raw False)] ->
                        T.toLower (TE.decodeUtf8 raw) `elem` ["regclass", "text"]
                    _ -> False

-- | Classify a function call as a PostgreSQL or DuckDB sequence read, write, or unknown call.
sequenceFunctionEffect ::
    SQLDialect -> Bool -> IdentifierRules -> AST.FunctionCall -> Maybe SequenceEffect
sequenceFunctionEffect dialect pureEnabled rules fn = do
    (_, L _ identPart) <- unsnoc (AST.nameParts (locValue (AST.functionName fn)))
    let rawLower = T.toLower (unquoteNamePart identPart)
    seqOp <- case rawLower of
        "nextval" -> Just ("nextval" :: Text)
        "currval" -> Just "currval"
        "setval" | dialect == PostgreSQL -> Just "setval"
        "lastval" | dialect == PostgreSQL -> Just "lastval"
        _ -> Nothing
    let builtinIdent part expected
            | AST.namePartQuoted part = unquoteNamePart part == expected
            | otherwise = T.toLower (unquoteNamePart part) == expected
        isBuiltin = case dialect of
            PostgreSQL ->
                builtinIdent identPart seqOp
                    && case AST.nameParts (locValue (AST.functionName fn)) of
                        [L _ schema, _] -> builtinIdent schema "pg_catalog"
                        _ -> False
            DuckDB ->
                pureEnabled
                    && case AST.nameParts (locValue (AST.functionName fn)) of
                        [_] -> True
                        [L _ schema, _] ->
                            T.toLower (unquoteNamePart schema) `elem` ["main", "system"]
                        _ -> False
            _ -> False
    let args = AST.functionArgs fn
        validArity = case seqOp of
            "nextval" -> length args == 1
            "currval" -> length args == 1
            "setval" -> length args `elem` [2, 3]
            _ -> False
    if not isBuiltin || not (isUnmodifiedCall fn) || not validArity
        then Just SeqUnknown
        else case args of
            L _ (AST.FunctionArgExpr (L _ argExpr)) : _ ->
                case sequenceRefFromExpr dialect rules argExpr of
                    Just ref
                        | seqOp == "currval" -> Just (SeqRead ref)
                        | otherwise -> Just (SeqWrite ref)
                    Nothing -> Just SeqUnknown
            _ -> Just SeqUnknown

{- | Object dependency and allocation are independent: a shadowing overload
can consume a regclass argument without ever incrementing the sequence.
-}
pgDefaultSequence :: AnalysisContext -> AST.Expr -> Maybe (Core.PgSequenceReference, Core.NameRef)
pgDefaultSequence ctx (AST.ExprCall (L _ fn))
    | ctxDialect ctx == PostgreSQL
    , isUnmodifiedCall fn
    , let parts =
            map (canonicalIdentText ctx IdentOther . locValue) (AST.nameParts (locValue (AST.functionName fn)))
    , parts == ["pg_catalog", "nextval"] || parts == ["nextval"]
    , [L _ (AST.FunctionArgExpr (L _ arg))] <- AST.functionArgs fn =
        let name = sequenceRefFromExpr PostgreSQL (ctxIdentRules ctx)
            inferred = if parts == ["pg_catalog", "nextval"] then Core.PgRegclassReference else Core.PgInferredReference
         in case arg of
                lit@AST.ExprLiteral {} -> (inferred,) <$> name lit
                AST.ExprCast style (L _ lit@AST.ExprLiteral {}) (L _ ty)
                    | style `elem` [AST.CastFunction, AST.CastDoubleColon]
                    , null (AST.typeNameArgs ty)
                    , null (AST.typeNameSuffix ty)
                    , AST.typeNameArrayDims ty == 0 ->
                        case map (canonicalIdentText ctx IdentOther . locValue) (AST.typeNameParts ty) of
                            ["pg_catalog", "regclass"] -> (Core.PgRegclassReference,) <$> name lit
                            ["regclass"] -> (inferred,) <$> name lit
                            ["pg_catalog", "text"] -> (Core.PgTextReference,) <$> name lit
                            ["text"] -> (Core.PgTextReference,) <$> name lit
                            _ -> Nothing
                _ -> Nothing
pgDefaultSequence _ _ = Nothing

-- | Classify an expression as a PostgreSQL or DuckDB sequence effect if applicable.
sequenceExprEffect :: AnalysisContext -> AST.Expr -> Maybe SequenceEffect
sequenceExprEffect ctx = \case
    AST.ExprSequenceValue kind (L _ name)
        | ctxDialect ctx == MariaDB ->
            fmap
                (case kind of AST.SequenceNext -> SeqMariaNext; AST.SequencePrevious -> SeqMariaPrevious)
                (relationRef ctx name)
    AST.ExprCall (L _ fn)
        | ctxDialect ctx `elem` [PostgreSQL, DuckDB] ->
            sequenceFunctionEffect
                (ctxDialect ctx)
                (ctxPureTableEnabled ctx || unshadowed fn)
                (ctxIdentRules ctx)
                fn
        | ctxDialect ctx == MariaDB
        , isUnmodifiedCall fn
        , [L _ (AST.NamePart raw False)] <- AST.nameParts (locValue (AST.functionName fn))
        , T.toLower (TE.decodeUtf8 raw) == "setval"
        , L _ (AST.FunctionArgExpr (L _ (AST.ExprColumn (L _ name)))) : rest <- AST.functionArgs fn
        , length rest `elem` [1, 2, 3] ->
            SeqWrite <$> relationRef ctx name
    _ -> Nothing
    where
        -- An unrelated macro does not hide a named sequence builtin. Keep
        -- the existing conservative gate for unknown routine DDL and for
        -- potentially shadowed names. A two-part qualifier is ambiguous.
        unshadowed fn = case AST.nameParts (locValue (AST.functionName fn)) of
            [L _ part] ->
                ctxDuckOnlyMacroDDL ctx
                    && Set.notMember
                        (Core.ScalarMacro, Core.Ident (canonicalIdentText ctx IdentRelation part))
                        (ctxDuckMacroNames ctx)
            _ -> False

{- | PostgreSQL OID alias input functions resolve object names at bind
or evaluation time. The target need not appear anywhere in FROM.
-}
isPostgresObjectCast :: AnalysisContext -> AST.TypeName -> Bool
isPostgresObjectCast ctx ty =
    ctxDialect ctx == PostgreSQL && case map (canonicalIdentText ctx IdentOther . locValue) (AST.typeNameParts ty) of
        [name] -> objectAlias name
        ["pg_catalog", name] -> objectAlias name
        _ -> False
    where
        objectAlias name =
            name
                `elem` [ "regclass"
                       , "regcollation"
                       , "regconfig"
                       , "regdictionary"
                       , "regnamespace"
                       , "regoper"
                       , "regoperator"
                       , "regproc"
                       , "regprocedure"
                       , "regrole"
                       , "regtype"
                       ]

-- | Update 'SequenceState' when visiting an expression node.
recordSequenceExpr :: AnalysisContext -> ByteSpan -> AST.Expr -> SequenceState -> SequenceState
recordSequenceExpr ctx sp expr st = case sequenceExprEffect ctx expr of
    Just (SeqWrite ref)
        | Set.notMember ref (seqSeen st) ->
            boundSequenceName st {seqWrites = seqWrites st ++ [ref], seqSeen = Set.insert ref (seqSeen st)}
        | otherwise -> boundSequenceName st
    Just (SeqRead ref) -> boundSequenceName st {seqReads = seqReads st ++ [ref]}
    Just (SeqMariaNext ref) -> st {seqMariaNext = ref : seqMariaNext st}
    Just (SeqMariaPrevious ref) -> st {seqMariaPrevious = ref : seqMariaPrevious st}
    Just SeqUnknown ->
        let unknown = st {seqUnknown = True, seqUnresolvedSequenceCall = True}
         in case expr of
                AST.ExprCall (L _ fn)
                    | ctxDialect ctx == PostgreSQL
                    , isUnmodifiedCall fn
                    , [L _ part] <- AST.nameParts (locValue (AST.functionName fn))
                    , [L _ (AST.FunctionArgExpr (L _ arg))] <- AST.functionArgs fn
                    , Just ref <- sequenceRefFromExpr PostgreSQL (ctxIdentRules ctx) arg ->
                        -- Overloads may shadow these names. Keep the ordinary
                        -- unknown-call barrier, never publish object ownership.
                        case canonicalIdentText ctx IdentOther part of
                            "nextval" -> unknown {seqPossiblePgAdvances = ref : seqPossiblePgAdvances unknown}
                            "currval" -> unknown {seqPossiblePgObservers = ref : seqPossiblePgObservers unknown}
                            _ -> unknown
                _ -> unknown
    Nothing -> case expr of
        AST.ExprCall (L _ fn) ->
            let isCount = isUnconditionalCountExpr ctx expr (ctxPureTableEnabled ctx)
                ignored = isCount || isQuerySafeCallInCtx ctx fn || inIgnoredFunctionRoot (seqIgnoredRoots st) sp
             in if ignored then st else st {seqUnknown = True}
        AST.ExprSpecialFunc sc ->
            let ignored =
                    isSpecialFuncQuerySafe ctx sc || inIgnoredFunctionRoot (seqIgnoredRoots st) sp
             in if ignored then st else st {seqUnknown = True}
        AST.ExprColumn (L _ (AST.Name [L _ part]))
            | isNiladicBuiltinName ctx part
            , not (isQuerySafeBuiltinName ctx (AST.Name [L sp part]))
            , not (inIgnoredFunctionRoot (seqIgnoredRoots st) sp) ->
                st {seqUnknown = True}
        _ -> st
    where
        -- A resolved nextval/currval/setval already owns its literal
        -- regclass input. Only the first argument is accounted for:
        -- setval's value can contain an independent object lookup.
        boundSequenceName state = case expr of
            AST.ExprCall (L _ fn)
                | ctxDialect ctx == PostgreSQL
                , L argSpan (AST.FunctionArgExpr (L _ arg)) : _ <- AST.functionArgs fn
                , not (plainLiteral arg) ->
                    state {seqIgnoredRoots = argSpan : seqIgnoredRoots state}
            _ -> state
        plainLiteral AST.ExprLiteral {} = True
        plainLiteral _ = False

-- | Extract sequence effects for evaluated DDL statements (CTAS, matviews, ADD COLUMN DEFAULT, TYPE USING).
sequenceEffectsForStatement :: AnalysisContext -> AST.Statement -> SequenceState
sequenceEffectsForStatement ctx stmt = case stmt of
    AST.StatementCreate (L _ create) -> case locValue (AST.createObject create) of
        AST.CreateTableObject ct
            | AST.createTableWithData ct /= Just False
            , Just (L _ query) <- AST.createTableAs ct ->
                visitQuerySeq ctx query (initialSequenceState [])
        AST.CreateViewObject cv
            | AST.createViewMaterialized cv
            , AST.ViewBodyQuery (L _ query) <- AST.createViewBody cv ->
                visitQuerySeq ctx query (initialSequenceState [])
        _ -> initialSequenceState []
    AST.StatementAlter (L _ alter)
        | AST.alterObject alter == AST.AlterObjectTable ->
            foldl' visitAlterAction (initialSequenceState []) (AST.alterActions alter)
    _ -> initialSequenceState []
    where
        visitAlterAction st (L _ action) = case action of
            AST.AlterAddColumn _ cols _ -> foldl' (visitColDefaults ctx) st cols
            AST.AlterAlterColumn _ (AST.AlterType _ (Just (L sp expr)))
                | ctxDialect ctx `elem` [DuckDB, PostgreSQL] -> visitExprSeq ctx sp expr st
            _ -> st

-- Both engines require the sequence when defining a DEFAULT, without
-- advancing it until a row evaluates that expression.
tableDefaultSequenceBindings :: AnalysisContext -> AST.Statement -> [Core.CatalogOp]
tableDefaultSequenceBindings ctx (AST.StatementCreate (L _ create))
    | ctxDialect ctx == PostgreSQL
    , AST.CreateTableObject ct <- locValue (AST.createObject create) =
        concat
            [ pgDefault constraint
            | L _ (AST.TableElementColumn (L _ col)) <- AST.createTableElements ct
            , L _ constraint <- AST.columnConstraints col
            ]
    | ctxDialect ctx `elem` [DuckDB, MariaDB]
    , AST.CreateTableObject ct <- locValue (AST.createObject create) =
        let defs = [col | L _ (AST.TableElementColumn col) <- AST.createTableElements ct]
            bindings = foldl' (visitColDefaults ctx) (initialSequenceState []) defs
         in map schemaRead (seqReads bindings ++ seqWrites bindings ++ seqMariaNext bindings)
    where
        pgDefault (AST.ColumnConstraintNamed _ inner) = pgDefault inner
        pgDefault (AST.ColumnConstraintOnConflict inner _) = pgDefault inner
        pgDefault (AST.ColumnConstraintDefault (L _ expr)) = pgDefaultBindingOps ctx expr
        pgDefault _ = []
tableDefaultSequenceBindings _ _ = []

-- The type of a resolved argument and the chosen overload are separate.
-- A bare nextval may bind a prior routine even with a pg_catalog cast.
pgDefaultBindingOps :: AnalysisContext -> AST.Expr -> [Core.CatalogOp]
pgDefaultBindingOps ctx expr@(AST.ExprCall (L _ fn))
    | Just (timing, ref) <- pgDefaultSequence ctx expr =
        [Core.ReadPgRoutineBindingOp | [_] <- [AST.nameParts (locValue (AST.functionName fn))]]
            ++ [schemaRead ref | timing /= Core.PgTextReference]
pgDefaultBindingOps _ _ = []

schemaRead :: Core.NameRef -> Core.CatalogOp
schemaRead target = Core.ReadOp (Core.ReadFact target Core.ReadSchema [] False)

visitColDefaults :: AnalysisContext -> SequenceState -> Located AST.ColumnDef -> SequenceState
visitColDefaults ctx st (L _ col) =
    foldl' visitColConstraint st (AST.columnConstraints col)
    where
        visitColConstraint acc (L _ cc) = case cc of
            AST.ColumnConstraintNamed _ inner -> visitColConstraint acc (L (ByteSpan 0 0) inner)
            AST.ColumnConstraintOnConflict inner _ -> visitColConstraint acc (L (ByteSpan 0 0) inner)
            AST.ColumnConstraintDefault (L sp expr) -> visitExprSeq ctx sp expr acc
            _ -> acc

visitExprSeq :: AnalysisContext -> ByteSpan -> AST.Expr -> SequenceState -> SequenceState
visitExprSeq ctx sp expr st0 =
    let st1 = recordSequenceExpr ctx sp expr st0
     in case expr of
            AST.ExprUnary _ (L s e) -> visitExprSeq ctx s e st1
            AST.ExprBinary _ (L s1 e1) (L s2 e2) -> visitExprSeq ctx s2 e2 (visitExprSeq ctx s1 e1 st1)
            AST.ExprCast _ (L s e) _ -> visitExprSeq ctx s e st1
            AST.ExprCastExpr (L s1 e1) (L s2 e2) -> visitExprSeq ctx s2 e2 (visitExprSeq ctx s1 e1 st1)
            AST.ExprLambda _ (L s e) -> visitExprSeq ctx s e st1
            AST.ExprSubscript base lo hi step ->
                foldl
                    (\acc (L childSp child) -> visitExprSeq ctx childSp child acc)
                    st1
                    (AST.subscriptExprs base lo hi step)
            AST.ExprField (L s e) _ -> visitExprSeq ctx s e st1
            AST.ExprFieldIndex (L s e) _ -> visitExprSeq ctx s e st1
            AST.ExprFieldStar (L s e) -> visitExprSeq ctx s e st1
            AST.ExprCall (L _ fn) -> visitFunctionCallSeq ctx fn st1
            AST.ExprSpecialFunc sc -> visitSpecialFuncSeq ctx sc st1
            AST.ExprCase (AST.CaseExpr mOp whens mElse) ->
                let st2 = maybe st1 (\(L s e) -> visitExprSeq ctx s e st1) mOp
                    st3 =
                        foldl'
                            (\acc (L sw ew, L sr er) -> visitExprSeq ctx sr er (visitExprSeq ctx sw ew acc))
                            st2
                            whens
                 in maybe st3 (\(L s e) -> visitExprSeq ctx s e st3) mElse
            AST.ExprExists (L _ q) -> visitQuerySeq ctx q st1
            AST.ExprIsNull _ (L s e) -> visitExprSeq ctx s e st1
            AST.ExprIsTrue _ (L s e) -> visitExprSeq ctx s e st1
            AST.ExprIsFalse _ (L s e) -> visitExprSeq ctx s e st1
            AST.ExprIsUnknown _ (L s e) -> visitExprSeq ctx s e st1
            AST.ExprIsNormalized _ _ (L s e) -> visitExprSeq ctx s e st1
            AST.ExprIsDistinct _ (L s1 e1) (L s2 e2) -> visitExprSeq ctx s2 e2 (visitExprSeq ctx s1 e1 st1)
            AST.ExprBetween _ (L s e) (L s1 e1) (L s2 e2) ->
                visitExprSeq ctx s2 e2 (visitExprSeq ctx s1 e1 (visitExprSeq ctx s e st1))
            AST.ExprInList _ (L s e) xs ->
                foldl' (\acc (L sx ex) -> visitExprSeq ctx sx ex acc) (visitExprSeq ctx s e st1) xs
            AST.ExprInSubquery _ _ (L s e) (L _ q) -> visitQuerySeq ctx q (visitExprSeq ctx s e st1)
            AST.ExprLike _ _ (L s1 e1) (L s2 e2) mEsc ->
                let st2 = visitExprSeq ctx s2 e2 (visitExprSeq ctx s1 e1 st1)
                 in maybe st2 (\(L s3 e3) -> visitExprSeq ctx s3 e3 st2) mEsc
            AST.ExprQuantified _ _ (L s1 e1) (L s2 e2) -> visitExprSeq ctx s2 e2 (visitExprSeq ctx s1 e1 st1)
            AST.ExprArray xs -> foldl' (\acc (L sx ex) -> visitExprSeq ctx sx ex acc) st1 xs
            AST.ExprKeyValues _ pairs ->
                foldl'
                    (\acc (L sk ek, L sv ev) -> visitExprSeq ctx sv ev (visitExprSeq ctx sk ek acc))
                    st1
                    pairs
            AST.ExprTuple xs -> foldl' (\acc (L sx ex) -> visitExprSeq ctx sx ex acc) st1 xs
            AST.ExprSubquery (L _ q) -> visitQuerySeq ctx q st1
            AST.ExprArrayQuery (L _ q) -> visitQuerySeq ctx q st1
            AST.ExprParen (L s e) -> visitExprSeq ctx s e st1
            AST.ExprCollate (L s e) _ -> visitExprSeq ctx s e st1
            AST.ExprInterval (L s e) _ -> visitExprSeq ctx s e st1
            AST.ExprWildcardApply (L s1 base) (L s2 fn) _ ->
                visitExprSeq ctx s2 fn (visitExprSeq ctx s1 base st1)
            AST.ExprWildcardModifier (L s base) _ repls _ ->
                foldl'
                    (\acc (L sr er, _) -> visitExprSeq ctx sr er acc)
                    (visitExprSeq ctx s base st1)
                    repls
            AST.ExprListComprehension (L s1 body) _ (L s2 listExpr) mCond ->
                let st2 = visitExprSeq ctx s2 listExpr (visitExprSeq ctx s1 body st1)
                 in maybe st2 (\(L s3 c) -> visitExprSeq ctx s3 c st2) mCond
            _ -> st1

visitFunctionCallSeq :: AnalysisContext -> AST.FunctionCall -> SequenceState -> SequenceState
visitFunctionCallSeq ctx fn st0 =
    let st1 = foldl' visitArg st0 (AST.functionParamArgs fn ++ AST.functionArgs fn)
        st2 =
            foldl'
                (\acc (L _ oi) -> let L s e = AST.orderExpr oi in visitExprSeq ctx s e acc)
                st1
                (AST.functionOrderBy fn)
        st3 =
            foldl'
                (\acc (L _ oi) -> let L s e = AST.orderExpr oi in visitExprSeq ctx s e acc)
                st2
                (AST.functionWithinGroup fn)
        st3a = maybe st3 (\(L s e) -> visitExprSeq ctx s e st3) (AST.functionSeparator fn)
        st3b = case AST.functionLimit fn of
            Nothing -> st3a
            Just (L _ lim) ->
                let L s1 e1 = AST.funcLimitFirst lim
                    st' = visitExprSeq ctx s1 e1 st3a
                 in maybe st' (\(L s2 e2) -> visitExprSeq ctx s2 e2 st') (AST.funcLimitSecond lim)
        st4 = maybe st3b (\(L s e) -> visitExprSeq ctx s e st3b) (AST.functionFilter fn)
     in case AST.functionOver fn of
            Just (AST.WindowRefSpec spec) -> visitWindowSpecSeq ctx spec st4
            _ -> st4
    where
        visitArg acc (L _ arg) = case arg of
            AST.FunctionArgExpr (L s e) -> visitExprSeq ctx s e acc
            AST.FunctionArgNamed _ (L s e) -> visitExprSeq ctx s e acc
            AST.FunctionArgVariadic (L s e) -> visitExprSeq ctx s e acc
            AST.FunctionArgNulls (L s e) _ -> visitExprSeq ctx s e acc
            AST.FunctionArgStar -> acc

visitSpecialFuncSeq :: AnalysisContext -> AST.SpecialFuncCall -> SequenceState -> SequenceState
visitSpecialFuncSeq ctx sc st0 =
    let st1 = foldl' (\acc (L s e) -> visitExprSeq ctx s e acc) st0 (AST.specialFuncExprs sc)
        st2 =
            foldl'
                (\acc (L _ oi) -> let L s e = AST.orderExpr oi in visitExprSeq ctx s e acc)
                st1
                (AST.specialFuncOrderBy sc)
        st3 = maybe st2 (\(L s e) -> visitExprSeq ctx s e st2) (AST.specialFuncFilter sc)
     in case AST.specialFuncOver sc of
            Just (AST.WindowRefSpec spec) -> visitWindowSpecSeq ctx spec st3
            _ -> st3

visitWindowSpecSeq :: AnalysisContext -> AST.WindowSpec -> SequenceState -> SequenceState
visitWindowSpecSeq ctx spec st0 =
    let st1 = foldl' (\acc (L s e) -> visitExprSeq ctx s e acc) st0 (AST.windowPartitionBy spec)
        st2 =
            foldl'
                (\acc (L _ oi) -> let L s e = AST.orderExpr oi in visitExprSeq ctx s e acc)
                st1
                (AST.windowOrderBy spec)
     in case AST.windowFrame spec of
            Nothing -> st2
            Just frame ->
                let st3 = visitBound (AST.windowFrameStart frame) st2
                 in maybe st3 (`visitBound` st3) (AST.windowFrameEnd frame)
    where
        visitBound (AST.BoundPreceding (L s e)) acc = visitExprSeq ctx s e acc
        visitBound (AST.BoundFollowing (L s e)) acc = visitExprSeq ctx s e acc
        visitBound _ acc = acc

visitQuerySeq :: AnalysisContext -> AST.Query -> SequenceState -> SequenceState
visitQuerySeq ctx q st0 =
    let st1 = maybe st0 (visitWithSeq . locValue) (AST.queryWith q)
        st2 = visitQueryBodySeq (locValue (AST.queryBody q)) st1
        st3 =
            foldl'
                (\acc (L s e) -> visitExprSeq ctx s e acc)
                st2
                (AST.queryOrderExpressions q)
        st4 = foldl' (\acc (L s e) -> visitExprSeq ctx s e acc) st3 (AST.queryLimitExpressions q)
     in maybe
            st4
            ( foldl' (\acc (L _ si) -> let L s e = AST.settingValue si in visitExprSeq ctx s e acc) st4
                . locValue
            )
            (AST.querySettings q)
    where
        visitWithSeq w =
            foldl'
                (\acc (L _ item) -> visitWithItemSeq item acc)
                st0
                (AST.withItems w)
        visitWithItemSeq (AST.WithCte cte) acc = visitCteBodySeq (locValue (AST.cteBody cte)) acc
        visitWithItemSeq (AST.WithScalar (L s e) _) acc = visitExprSeq ctx s e acc
        visitCteBodySeq (AST.CteQuery (L _ iq)) acc = visitQuerySeq ctx iq acc
        visitCteBodySeq (AST.CteStatement _) acc = acc
        visitQueryBodySeq body acc = case body of
            AST.QueryBodySelect sc -> visitSelectCoreSeq sc acc
            AST.QueryBodyFrom sc -> visitSelectCoreSeq sc acc
            AST.QueryBodySet _ _ (L _ l) (L _ r) -> visitQueryBodySeq r (visitQueryBodySeq l acc)
            AST.QueryBodyValues rows -> foldl' (foldl' (\a (L s e) -> visitExprSeq ctx s e a)) acc rows
            AST.QueryBodyTable _ _ -> acc
            AST.QueryBodyParen (L _ iq) -> visitQuerySeq ctx iq acc
        visitSelectCoreSeq sc acc =
            let a1 = case AST.selectQuantifier sc of
                    AST.SelectDistinctOn exprs -> foldl' (\a (L s e) -> visitExprSeq ctx s e a) acc exprs
                    _ -> acc
                a2 =
                    foldl'
                        (\a (L _ si) -> let L s e = AST.selectItemExpr si in visitExprSeq ctx s e a)
                        a1
                        (AST.selectItems sc)
                a3 = maybe a2 (visitFromSeq a2) (AST.selectFrom sc)
                a4 = maybe a3 (\(L s e) -> visitExprSeq ctx s e a3) (AST.selectWhere sc)
                a5 = maybe a4 (\(L _ (L s e)) -> visitExprSeq ctx s e a4) (AST.selectPrewhere sc)
                a6 = foldl' visitGroupBy a5 (AST.selectGroupBy sc)
                a7 = maybe a6 (\(L s e) -> visitExprSeq ctx s e a6) (AST.selectHaving sc)
                a8 =
                    foldl'
                        (\a (L _ wd) -> visitWindowSpecSeq ctx (AST.windowDefSpec wd) a)
                        a7
                        (AST.selectWindows sc)
             in maybe a8 (\(L _ (L s e)) -> visitExprSeq ctx s e a8) (AST.selectQualify sc)
        visitGroupBy acc (L _ item) = case item of
            AST.GroupByExpr (L s e) -> visitExprSeq ctx s e acc
            AST.GroupByDirected (L s e) _ -> visitExprSeq ctx s e acc
            AST.GroupByParens xs -> foldl' visitGroupBy acc xs
            AST.GroupByGroupingSets xs -> foldl' visitGroupBy acc xs
            AST.GroupByRollup xs -> foldl' visitGroupBy acc xs
            AST.GroupByCube xs -> foldl' visitGroupBy acc xs
        visitFromSeq acc (AST.FromClause refs) = foldl' (\a (L _ r) -> visitTableRefSeq a r) acc refs
        visitTableRefSeq acc r =
            let a1 = visitTableSourceSeq acc (locValue (AST.tableRefSource r))
                a2 = maybe a1 (visitSampleSeq a1 . locValue) (AST.tableRefSample r)
                a3 = foldl' (\a (L s e) -> visitExprSeq ctx s e a) a2 (AST.tableRefSystemTimeExpressions r)
             in foldl' visitJoinSeq a3 (AST.tableRefJoins r)
        visitTableSourceSeq acc = \case
            AST.TableSourceName _ -> acc
            AST.TableSourceSubquery (L _ iq) -> visitQuerySeq ctx iq acc
            AST.TableSourceValues rows -> foldl' (foldl' (\a (L s e) -> visitExprSeq ctx s e a)) acc rows
            AST.TableSourceFunction (L _ fn) -> visitFunctionCallSeq ctx fn acc
            AST.TableSourceRowsFrom items ->
                foldl'
                    ( \a (L _ child) -> let call@(L sp _) = AST.rowsFromCall child in visitExprSeq ctx sp (AST.ExprCall call) a
                    )
                    acc
                    items
            AST.TableSourceSpecialFunc _ exprs -> foldl' (\a (L s e) -> visitExprSeq ctx s e a) acc exprs
            AST.TableSourceParens fc -> visitFromSeq acc fc
            AST.TableSourceLateral (L _ inner) -> visitTableSourceSeq acc inner
            AST.TableSourceSimplifiedPivot (L _ p) ->
                foldl'
                    (\a (L sp e) -> visitExprSeq ctx sp e a)
                    (visitTableRefSeq acc (locValue (AST.pivotSource p)))
                    (AST.pivotExpressions p)
            AST.TableSourceFixedPivot (L _ inner) _ spec ->
                let L sp e = AST.fixedPivotAggregate spec in visitExprSeq ctx sp e (visitTableSourceSeq acc inner)
            AST.TableSourceUnpivot (L _ inner) _ _ -> visitTableSourceSeq acc inner
        visitSampleSeq acc smp =
            foldl' (\a (L s expr) -> visitExprSeq ctx s expr a) acc (AST.tableSampleExpressions smp)
        visitJoinSeq acc (L _ j) =
            let a1 = case AST.joinTarget j of
                    AST.JoinTargetTable (L _ tr) -> visitTableRefSeq acc tr
                    AST.JoinTargetArray items ->
                        foldl'
                            (\a (L _ it) -> let L s e = AST.arrayJoinExpr it in visitExprSeq ctx s e a)
                            acc
                            items
             in case AST.joinConstraint j of
                    Just (AST.JoinOn (L s e)) -> visitExprSeq ctx s e a1
                    _ -> a1

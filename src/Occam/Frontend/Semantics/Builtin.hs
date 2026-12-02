-- | Dialect-aware semantic classification for built-in function calls and niladic built-ins.
module Occam.Frontend.Semantics.Builtin (
    classifyBuiltinCall,
    isPureQuerySafeBuiltin,
    isSpecialFuncQuerySafe,
    isPureDeterministicCallInCtx,
    isSpecialFuncPureDeterministic,
    isAggregateBuiltinInCtx,
    isWindowBuiltinInCtx,
    isNiladicBuiltinName,
    isTableGeneratorNameInCtx,
    isExternalIOTableFuncInCtx,
) where

import Data.Maybe (isJust)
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
classifyBuiltinCall :: AnalysisContext -> AST.Name -> Maybe BuiltinSemanticClass
classifyBuiltinCall ctx (AST.Name parts) = case parts of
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
isPureQuerySafeBuiltin :: AnalysisContext -> AST.Name -> Bool
isPureQuerySafeBuiltin ctx name = case classifyBuiltinCall ctx name of
    Just FnPureDeterministic -> True
    Just FnVolatileReadOnly -> True
    Just FnTableGenerator -> True
    _ -> False

-- | True when a special keyword-syntax built-in call introduces no unknown barrier on its own.
isSpecialFuncQuerySafe :: AnalysisContext -> AST.SpecialFuncCall -> Bool
isSpecialFuncQuerySafe ctx sc = isPureQuerySafeBuiltin ctx (locValue (AST.specialFuncName sc))

-- | True when a function call is strictly pure-deterministic with valid aggregate/window modifiers (safe in DDL expressions).
isPureDeterministicCallInCtx :: AnalysisContext -> AST.FunctionCall -> Bool
isPureDeterministicCallInCtx ctx fn =
    let fnName = locValue (AST.functionName fn)
        needsAgg =
            AST.functionDistinct fn
                || not (null (AST.functionParamArgs fn))
                || not (null (AST.functionOrderBy fn))
                || isJust (AST.functionSeparator fn)
                || isJust (AST.functionLimit fn)
                || not (null (AST.functionWithinGroup fn))
                || isJust (AST.functionFilter fn)
        needsWin = isJust (AST.functionOver fn)
        validMods =
            (not needsAgg || isAggregateBuiltinInCtx ctx fnName)
                && (not needsWin || isWindowBuiltinInCtx ctx fnName)
     in validMods && classifyBuiltinCall ctx fnName == Just FnPureDeterministic

-- | True when a special keyword-syntax built-in is strictly pure-deterministic.
isSpecialFuncPureDeterministic :: AnalysisContext -> AST.SpecialFuncCall -> Bool
isSpecialFuncPureDeterministic ctx sc =
    classifyBuiltinCall ctx (locValue (AST.specialFuncName sc)) == Just FnPureDeterministic

-- | True when an unquoted/system-qualified AST name is a built-in aggregate valid with @FILTER@/@WITHIN GROUP@.
isAggregateBuiltinInCtx :: AnalysisContext -> AST.Name -> Bool
isAggregateBuiltinInCtx ctx (AST.Name parts)
    | not (ctxPureTableEnabled ctx) = False
    | otherwise = case parts of
        [L _ part] ->
            isAggregateBuiltin (ctxDialect ctx) Nothing (AST.namePartQuoted part, unquoteNamePart part)
        [L _ schema, L _ part] ->
            isAggregateBuiltin
                (ctxDialect ctx)
                (Just (AST.namePartQuoted schema, unquoteNamePart schema))
                (AST.namePartQuoted part, unquoteNamePart part)
        _ -> False

-- | True when an unquoted/system-qualified AST name is an aggregate or window built-in valid with @OVER@.
isWindowBuiltinInCtx :: AnalysisContext -> AST.Name -> Bool
isWindowBuiltinInCtx ctx (AST.Name parts)
    | not (ctxPureTableEnabled ctx) = False
    | otherwise = case parts of
        [L _ part] ->
            isWindowBuiltin (ctxDialect ctx) Nothing (AST.namePartQuoted part, unquoteNamePart part)
        [L _ schema, L _ part] ->
            isWindowBuiltin
                (ctxDialect ctx)
                (Just (AST.namePartQuoted schema, unquoteNamePart schema))
                (AST.namePartQuoted part, unquoteNamePart part)
        _ -> False

-- | True when an unquoted single-part identifier is a dialect-scoped niladic SQL built-in keyword.
isNiladicBuiltinName :: AnalysisContext -> AST.NamePart -> Bool
isNiladicBuiltinName ctx part =
    not (AST.namePartQuoted part)
        && isDialectNiladicBuiltin (dialectGrammar (ctxProfile ctx)) (AST.namePartRaw part)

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

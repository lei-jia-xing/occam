-- | Session effects: SET/RESET variables, search paths, and roles.
module Occam.Dependency.Session (
    applySessionEffects,
    applySessionEffect,
    ignoresSqliteForeignKeys,
    setSearchPath,
    setSessionUser,
    setCurrentUser,
    setVariable,
) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Occam.Core.Schema (Ident (..), Name (..), nameText)
import Occam.Core.Semantics (
    BarrierReason (PostgreSQLTransactionBoundaryBarrier),
    BarrierScope (GlobalScope),
    DefaultRelationSchema (DuckDBMain, PostgreSQLPublic),
    ScopedBarrier (..),
    SearchPathEntry (..),
    SearchPathValue (..),
    SessionEffect (..),
    SessionScope (..),
    SessionValue (..),
 )
import Occam.Core.Types (StatementId)
import Occam.Dependency.Query (duckCatalogAliasDeps, namespaceDeps)
import Occam.Dependency.Resolve (canonicalSchemaName)
import Occam.Dependency.State (
    BarrierKey (..),
    Catalog (catalogSchemas),
    DefinitionState (..),
    DuckScope (..),
    Eval (..),
    SessionState (..),
    addBarrier,
    addDeps,
    clearTransactionSession,
    configuredSearchPath,
    effectiveNamespacePrefix,
    effectiveSearchPath,
    effectiveSessionUser,
 )

-- | SQLite accepts a foreign_keys assignment during a transaction but ignores it.
ignoresSqliteForeignKeys :: Eval -> SessionEffect -> Bool
ignoresSqliteForeignKeys eval (SetSqliteForeignKeys _) = evalTransactionActive eval
ignoresSqliteForeignKeys _ _ = False

-- | Apply a statement's ordered 'SessionEffect' list, recording dependencies and whether session state changed.
applySessionEffects :: StatementId -> [SessionEffect] -> Eval -> (Eval, Bool)
applySessionEffects _ effects eval =
    let eval' =
            foldl'
                applyEffect
                eval
                effects
        session = evalSession eval'
        -- SET LOCAL is meaningful only in its transaction. Without an
        -- opener the client may send PostgreSQL a single implicit batch.
        ordered
            | evalSessionTouched eval'
            , sessDefaultRelationSchema session == Just PostgreSQLPublic
            , session /= clearTransactionSession session =
                if evalTransactionActive eval'
                    then addDeps (boundaryDeps eval') eval'
                    else
                        addBarrier
                            (ScopedBarrier GlobalScope PostgreSQLTransactionBoundaryBarrier (Just "implicit SET LOCAL lifetime"))
                            eval'
            | otherwise = eval'
     in (ordered, evalSessionTouched eval')
    where
        applyEffect current effect
            | ignoresSqliteForeignKeys current effect =
                addDeps (boundaryDeps current) current
        applyEffect current (SelectDuckSchema target) =
            let session = evalSession current
                local name = case Map.lookup (Name [name]) (catalogSchemas (evalCatalog current)) of
                    Just slot -> isJust (definitionStatement slot)
                    Nothing -> False
                (next, deps) = case target of
                    Just name
                        | sessDuckScope session == StartupScope
                        , name == Ident "main" || local name ->
                            ( session {sessSearchPath = [SearchPathName (Name [name])], sessTxSearchPath = Nothing}
                            , namespaceDeps (evalCatalog current) [name]
                            )
                    _ -> (uncertainSelection session target, foldMap (duckCatalogAliasDeps (evalCatalog current)) target)
             in (addDeps deps current)
                    { evalSession = next
                    , evalTouches = Set.insert SessionBarrierKey (evalTouches current)
                    , evalSessionTouched = True
                    }
        applyEffect current effect@(SetSessionConfigKey key _) = applyKey current effect key
        applyEffect current effect@(ResetSessionConfigKey key) = applyKey current effect key
        applyEffect current effect =
            let session' = applySessionEffect effect (evalSession current)
                deps = case effect of
                    SetNamespace _ prefix ->
                        let catalog = evalCatalog current
                            possibleAlias = case prefix of
                                [owner, _]
                                    | sessDefaultRelationSchema session' == Just DuckDBMain ->
                                        duckCatalogAliasDeps catalog owner
                                _ -> Set.empty
                         in Set.union possibleAlias $
                                namespaceDeps
                                    catalog
                                    (nameParts (canonicalSchemaName session' (Name (effectiveNamespacePrefix session'))))
                    SetSearchPath _ _ -> searchPathDeps current session'
                    SetSessionUser _ _ -> searchPathDeps current session'
                    ResetSessionUser _ -> searchPathDeps current session'
                    SetCurrentUser _ _ -> searchPathDeps current session'
                    ResetCurrentUser _ -> searchPathDeps current session'
                    SetSqliteForeignKeys _ -> boundaryDeps current
                    _ -> Set.empty
             in (addDeps deps current)
                    { evalSession = session'
                    , evalTouches = Set.insert SessionBarrierKey (evalTouches current)
                    , evalSessionTouched = True
                    }
        boundaryDeps = maybe Set.empty Set.singleton . evalTransactionBoundary
        applyKey current effect key =
            current
                { evalSession = applySessionEffect effect (evalSession current)
                , evalTouches = Set.insert (SessionConfigBarrierKey key) (evalTouches current)
                }
        searchPathDeps current session =
            Set.unions [namespaceDeps (evalCatalog current) parts | Name parts <- effectiveSearchPath session]

-- A bare selector can be a local schema, an attached catalog, or a failed
-- selection preserving the old path. Preserve possible owners without
-- interpreting the request as a successful switch.
uncertainSelection :: SessionState -> Maybe Ident -> SessionState
uncertainSelection session name =
    let mainSchema = Name [Ident "main"]
        old = case sessDuckScope session of
            PossibleSchemas paths -> paths
            _ ->
                -- A rejected selector leaves the current owner intact. A
                -- qualified USE stores it as a namespace, not a search path.
                let prefix = effectiveNamespacePrefix session
                 in Set.fromList (mainSchema : [Name prefix | not (null prefix)] ++ effectiveSearchPath session)
        more = case name of
            Nothing -> Set.empty
            Just n ->
                Set.fromList (Name [n] : Name [n, Ident "main"] : [Name [c, n] | Name [c, _] <- Set.toList old])
     in session
            { sessDuckScope = PossibleSchemas (old <> more)
            , sessSearchPath = []
            , sessTxSearchPath = Nothing
            }

-- | Purely apply one 'SessionEffect' transition to 'SessionState'.
applySessionEffect :: SessionEffect -> SessionState -> SessionState
applySessionEffect effect session =
    case effect of
        SelectDuckSchema name -> uncertainSelection session name
        SetVariable scope name value ->
            setVariable scope (nameText name) value session
        SetSessionConfigKey key value -> setVariable ScopeSession key value session
        ResetSessionConfigKey key -> session {sessVariables = Map.delete key (sessVariables session)}
        SetSearchPath scope path ->
            (setSearchPath scope path session) {sessDuckScope = OtherScope}
        SetNamespace scope prefix ->
            case scope of
                ScopeSession -> session {sessNamespacePrefix = prefix, sessDuckScope = OtherScope}
                ScopeGlobal -> session
                _ -> session {sessTxNamespacePrefix = Just prefix}
        SetSessionUser scope user ->
            setSessionUser scope (Just user) session
        ResetSessionUser scope ->
            setSessionUser scope (sessAuthenticatedUser session) session
        SetCurrentUser scope user ->
            setCurrentUser scope (Just user) session
        ResetCurrentUser scope ->
            setCurrentUser scope (effectiveSessionUser session) session
        SetAutocommit scope value ->
            case scope of
                ScopeSession -> session {sessAutocommit = value}
                _ -> session
        SetForeignKeyChecks scope value ->
            case scope of
                ScopeSession -> session {sessForeignKeyChecks = value}
                _ -> session
        SetSqliteForeignKeys value -> session {sessForeignKeyChecks = value}
        SetSqliteRecursiveTriggers value -> session {sessSqliteRecursiveTriggers = value}
        ResetForeignKeyChecks scope ->
            case scope of
                ScopeSession ->
                    session
                        { sessForeignKeyChecks =
                            sessInitialForeignKeyChecks session
                        }
                _ -> session
        ResetVariable scope name ->
            let key = nameText name
             in case scope of
                    ScopeSession ->
                        session {sessVariables = Map.delete key (sessVariables session)}
                    ScopeGlobal -> session
                    _ ->
                        session {sessTxVariables = Map.delete key (sessTxVariables session)}
        ResetAll scope ->
            case scope of
                ScopeSession ->
                    session
                        { sessSearchPath = []
                        , sessVariables = Map.empty
                        , sessSqliteRecursiveTriggers = Nothing
                        , sessForeignKeyChecks =
                            sessInitialForeignKeyChecks session
                        }
                ScopeGlobal -> session
                _ ->
                    session
                        { sessTxSearchPath = Nothing
                        , sessTxNamespacePrefix = Nothing
                        , sessTxCurrentUser = Nothing
                        , sessTxVariables = Map.empty
                        }

-- | Update session-local or transaction-local schema @search_path@.
setSearchPath :: SessionScope -> SearchPathValue -> SessionState -> SessionState
setSearchPath scope path session =
    case scope of
        -- An ordinary SET also replaces an earlier SET LOCAL of the same key.
        ScopeSession
            | sessDefaultRelationSchema session == Just DuckDBMain ->
                session
                    { sessNamespacePrefix = []
                    , sessTxNamespacePrefix = Nothing
                    , sessSearchPath = duckEntries
                    , sessTxSearchPath = Nothing
                    }
        ScopeSession -> session {sessSearchPath = entries, sessTxSearchPath = Nothing}
        ScopeGlobal -> session
        _ -> session {sessTxSearchPath = Just entries}
    where
        -- SET replaces USE. An unqualified first entry inherits the
        -- catalog of the previous default entry, not its schema.
        duckEntries = case entries of
            SearchPathName (Name [schema]) : rest
                | inMemory ->
                    SearchPathName (Name [Ident "memory", schema]) : rest
            _ -> entries
        inMemory = case effectiveNamespacePrefix session of
            [Ident "memory", _] -> True
            [] | SearchPathName (Name [Ident "memory", _]) : _ <- configuredSearchPath session -> True
            _ -> False
        entries =
            case path of
                SearchPathDefault -> []
                SearchPathExplicit values -> values

-- | @SET SESSION AUTHORIZATION@ changes both session_user and current_user.
setSessionUser :: SessionScope -> Maybe Ident -> SessionState -> SessionState
setSessionUser scope user session =
    case scope of
        ScopeSession ->
            session
                { sessSessionUser = user
                , sessCurrentUser = user
                }
        ScopeGlobal -> session
        _ ->
            session
                { sessTxSessionUser = Just user
                , sessTxCurrentUser = Just user
                }

-- | Update @current_user@ (e.g. via @SET ROLE@) in the target scope.
setCurrentUser :: SessionScope -> Maybe Ident -> SessionState -> SessionState
setCurrentUser scope user session =
    case scope of
        ScopeSession -> session {sessCurrentUser = user}
        ScopeGlobal -> session
        _ -> session {sessTxCurrentUser = Just user}

-- | Bind or reset a session\/transaction configuration variable.
setVariable :: SessionScope -> Text -> SessionValue -> SessionState -> SessionState
setVariable scope key value session =
    let update current =
            case value of
                SessionDefault -> Map.delete key current
                _ -> Map.insert key value current
     in case scope of
            ScopeSession -> session {sessVariables = update (sessVariables session)}
            ScopeGlobal -> session
            _ -> session {sessTxVariables = update (sessTxVariables session)}

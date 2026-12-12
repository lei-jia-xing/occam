-- Canonical Occam CLI defaults and typed config-to-CLI rendering helpers.
let T = ./Types.dhall

let defaults
    : T.OccamDefaults
    = { timeout = 10.0
      , jobs = 1
      , strategy = T.Strategy.full
      , statement_order = T.StatementOrder.bisect
      , column_mode = T.ColumnMode.off
      , slicing = True
      , closure = True
      , intra_statement = False
      , ast_batching = False
      , unrestricted = True
      , cache = True
      , log_level = T.LogLevel.warn
      , log_level_json = T.LogLevel.info
      , log_format = T.LogFormat.text
      , color = T.ColorMode.auto
      }

let emptyConfig
    : T.OccamConfig
    = { dialect = None T.Dialect
      , strategy = None T.Strategy
      , slicing = None Bool
      , closure = None Bool
      , intra_statement = None Bool
      , statement_order = None T.StatementOrder
      , ast_batching = None Bool
      , column_mode = None T.ColumnMode
      , unrestricted = None Bool
      , cache = None Bool
      , timeout = None Double
      , jobs = None Natural
      , budget = None Double
      , max_oracle_executions = None Natural
      , result_oracle = None Bool
      , oracle = None Text
      , reset = None Text
      , out = None Text
      , in_place = None Bool
      , stats = None Text
      , trace_out = None Text
      , log_level = None T.LogLevel
      , log_format = None T.LogFormat
      , verbose = None Bool
      , quiet = None Bool
      , color = None T.ColorMode
      }

let dialectText =
      \(d : T.Dialect) ->
        merge
          { postgresql = "postgresql"
          , mysql = "mysql"
          , mariadb = "mariadb"
          , sqlite = "sqlite"
          , duckdb = "duckdb"
          , clickhouse = "clickhouse"
          }
          d

let strategyText =
      \(s : T.Strategy) ->
        merge
          { full = "full"
          , ddmin-only = "ddmin-only"
          , audit-only = "audit-only"
          , exact = "exact"
          }
          s

let statementOrderText =
      \(o : T.StatementOrder) ->
        merge
          { ranked = "ranked"
          , byte-weighted = "byte-weighted"
          , complement-first = "complement-first"
          , subset-first = "subset-first"
          , bisect = "bisect"
          }
          o

-- Project the harness profiles' paired settings onto one cumulative CLI scope.
let scopeFlags =
      \(cfg : T.OccamConfig) ->
        let syntaxScope =
              merge
                { None = "syntax"
                , Some =
                    \(m : T.ColumnMode) ->
                      merge { off = "syntax", atomic = "syntax+columns" } m
                }
                cfg.column_mode

        in  merge
              { None = [] : List Text
              , Some =
                  \(syntax : Bool) ->
                    [ "--scope", if syntax then syntaxScope else "statements" ]
              }
              cfg.intra_statement

let optTextFlag =
      \(flag : Text) ->
      \(v : Optional Text) ->
        merge { None = [] : List Text, Some = \(x : Text) -> [ flag, x ] } v

let optBoolFlag =
      \(yesFlag : Text) ->
      \(noFlag : Text) ->
      \(v : Optional Bool) ->
        merge
          { None = [] : List Text
          , Some = \(b : Bool) -> [ if b then yesFlag else noFlag ]
          }
          v

let optEnumFlag =
      \(a : Type) ->
      \(flag : Text) ->
      \(showFn : a -> Text) ->
      \(v : Optional a) ->
        merge
          { None = [] : List Text, Some = \(x : a) -> [ flag, showFn x ] }
          v

let renderFlags
    : T.OccamConfig -> List Text
    = \(cfg : T.OccamConfig) ->
          optEnumFlag T.Dialect "--dialect" dialectText cfg.dialect
        # optEnumFlag T.Strategy "--strategy" strategyText cfg.strategy
        # optBoolFlag "--slicing" "--no-slicing" cfg.slicing
        # optBoolFlag "--closure" "--no-closure" cfg.closure
        # scopeFlags cfg
        # optEnumFlag
            T.StatementOrder
            "--statement-order"
            statementOrderText
            cfg.statement_order
        # optBoolFlag "--ast-batching" "--no-ast-batching" cfg.ast_batching
        # optBoolFlag "--unrestricted" "--no-unrestricted" cfg.unrestricted
        # optBoolFlag "--cache" "--no-cache" cfg.cache
        # optTextFlag "--oracle" cfg.oracle
        # optTextFlag "--reset" cfg.reset
        # optTextFlag "--out" cfg.out
        # optTextFlag "--stats" cfg.stats
        # optTextFlag "--trace-out" cfg.trace_out

let mkProfile =
      \(name : Text) ->
      \(key : Text) ->
      \(cfg : T.OccamConfig) ->
        { name = name
        , key = key
        , config = cfg
        , cli_flags = renderFlags cfg
        }
        : T.AblationProfile

in  { defaults, emptyConfig, renderFlags, mkProfile }

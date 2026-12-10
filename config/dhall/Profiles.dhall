-- Composable RQ1-RQ4 Occam ablation configs and rendered CLI profiles.
let T = ./Types.dhall

let O = ./OccamDefaults.dhall

let auditOnlyConfig
    : T.OccamConfig
    = O.emptyConfig // { strategy = Some T.Strategy.audit-only }

let ddminOnlyConfig
    : T.OccamConfig
    = O.emptyConfig // { strategy = Some T.Strategy.ddmin-only }

-- Include the effective statement order in the flags used to resume batch jobs.
-- Pin unrestricted=True explicitly so harness ablation profiles keep their
-- historical (balanced) semantics regardless of future CLI default changes.
let fullConfig
    : T.OccamConfig
    = O.emptyConfig
        // { strategy = Some T.Strategy.full
           , statement_order = Some O.defaults.statement_order
           , unrestricted = Some True
           }

-- Balanced tier: unrestricted fallback and relaxed slicing enabled. This is
-- the CLI default; the profile makes it explicit for resumable batch jobs.
let balancedConfig
    : T.OccamConfig
    = fullConfig

-- Stable tier: no barrier-ignoring bulk proposals (unrestricted fallback
-- and relaxed slicing off); singleton audit still runs inside the reducer.
let stableConfig
    : T.OccamConfig
    = fullConfig // { unrestricted = Some False }

let oursSConfig
    : T.OccamConfig
    = fullConfig // { intra_statement = Some False }

let oursSIConfig
    : T.OccamConfig
    = fullConfig
        // { intra_statement = Some True
           , column_mode = Some T.ColumnMode.off
           }

let oursFullConfig
    : T.OccamConfig
    = fullConfig
        // { intra_statement = Some True
           , column_mode = Some T.ColumnMode.atomic
           }

let oursNoDepConfig
    : T.OccamConfig
    = fullConfig // { slicing = Some False, closure = Some False }

let profiles
    : List T.AblationProfile
    = [ O.mkProfile "audit-only" "audit-only" auditOnlyConfig
      , O.mkProfile "ddmin-only" "ddmin-only" ddminOnlyConfig
      , O.mkProfile "stable" "stable" stableConfig
      , O.mkProfile "balanced" "balanced" balancedConfig
      , O.mkProfile "Ours-S" "ours-s" oursSConfig
      , O.mkProfile "Ours-SI" "ours-si" oursSIConfig
      , O.mkProfile "Ours-Full" "ours-full" oursFullConfig
      , O.mkProfile "Ours-NoDep" "ours-nodep" oursNoDepConfig
      ]

in  { auditOnlyConfig
    , ddminOnlyConfig
    , stableConfig
    , balancedConfig
    , oursSConfig
    , oursSIConfig
    , oursFullConfig
    , oursNoDepConfig
    , profiles
    }

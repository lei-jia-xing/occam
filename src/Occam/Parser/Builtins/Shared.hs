-- | ANSI builtin name sets shared by several dialect catalogs.
module Occam.Parser.Builtins.Shared (
    sharedAnsiAggFuncs,
    sharedAnsiPureFuncs,
    sharedAnsiWindowFuncs,
) where

import Data.ByteString (ByteString)
import Data.Set (Set)
import Occam.Parser.Builtins.Core (wordsSet)

-- ---------------------------------------------------------------------------
-- Shared & PostgreSQL 18 Built-ins
-- ---------------------------------------------------------------------------

sharedAnsiPureFuncs :: Set ByteString
sharedAnsiPureFuncs =
    wordsSet
        "abs acos acosh ascii asin asinh atan atan2 atanh avg bit_and bit_length bit_or bit_xor \
        \bool_and bool_or btrim cbrt ceil ceiling char_length character_length chr coalesce \
        \concat concat_ws corr cos cosh cot count covar_pop covar_samp cume_dist dense_rank \
        \degrees div every exp extract factorial first_value floor greatest json_array \
        \json_exists json_object json_query json_value lag last_value lcm gcd lead least left \
        \length ln log log10 log2 lower lpad ltrim max median min mod nth_value ntile nullif \
        \octet_length overlay percent_rank percentile_cont percentile_disc pi position pow \
        \power radians rank regr_avgx regr_avgy regr_count regr_intercept regr_r2 regr_slope \
        \regr_sxx regr_sxy regr_syy repeat replace reverse right round row_number rpad rtrim \
        \sign sin sinh sqrt std stddev stddev_pop stddev_samp substr substring sum tan tanh \
        \translate trim trunc upper var_pop var_samp variance width_bucket"

sharedAnsiAggFuncs :: Set ByteString
sharedAnsiAggFuncs =
    wordsSet
        "any_value avg bit_and bit_or bit_xor bool_and bool_or corr count covar_pop covar_samp \
        \every group_concat json_arrayagg json_objectagg max median min percentile_cont \
        \percentile_disc regr_avgx regr_avgy regr_count regr_intercept regr_r2 regr_slope \
        \regr_sxx regr_sxy regr_syy std stddev stddev_pop stddev_samp string_agg sum var_pop \
        \var_samp variance"

sharedAnsiWindowFuncs :: Set ByteString
sharedAnsiWindowFuncs =
    wordsSet
        "cume_dist dense_rank first_value lag last_value lead nth_value ntile percent_rank rank \
        \row_number"

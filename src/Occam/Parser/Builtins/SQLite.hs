-- | SQLite 3.53 builtin catalog.
module Occam.Parser.Builtins.SQLite (sqliteBuiltins) where

import Data.Set qualified as Set
import Occam.Parser.Builtins.Core (BuiltinCatalog (..), wordsSet)
import Occam.Parser.Builtins.Shared (sharedAnsiWindowFuncs)

-- ---------------------------------------------------------------------------
-- SQLite 3.53.3 Built-ins (pragma_function_list)
-- ---------------------------------------------------------------------------

sqliteBuiltins :: BuiltinCatalog
sqliteBuiltins =
    BuiltinCatalog
        { catPureDeterministic =
            wordsSet
                "abs acos acosh asin asinh atan atan2 atanh avg base64 base85 bm25 ceil ceiling \
                \char coalesce concat concat_ws cos cosh count cume_dist date datetime decimal \
                \decimal_add decimal_cmp decimal_exp decimal_mul decimal_pow2 decimal_sub \
                \decimal_sum degrees dense_rank dtostr exp first_value floor format fts5 \
                \fts5_get_locale fts5_insttoken fts5_locale fts5_source_id glob group_concat \
                \hex highlight ieee754 ieee754_exponent ieee754_from_blob ieee754_from_int \
                \ieee754_inc ieee754_mantissa ieee754_to_blob ieee754_to_int if ifnull iif \
                \instr is_base85 json json_array json_array_insert json_array_length \
                \json_error_position json_extract json_group_array json_group_object \
                \json_insert json_object json_patch json_pretty json_quote json_remove \
                \json_replace json_set json_type json_valid jsonb jsonb_array \
                \jsonb_array_insert jsonb_extract jsonb_group_array jsonb_group_object \
                \jsonb_insert jsonb_object jsonb_patch jsonb_remove jsonb_replace jsonb_set \
                \julianday lag last_value lead length like likelihood likely ln log log10 log2 \
                \lower ltrim match matchinfo max median min mod nth_value ntile nullif \
                \octet_length offsets percent_rank percentile percentile_cont percentile_disc \
                \pi pow power printf quote radians rank regexp regexpi replace round row_number \
                \rtreecheck rtreedepth rtreenode rtrim sha1 sha1b sha3 sha3_agg sign sin sinh \
                \snippet sqrt strdup strftime string_agg strtod substr substring subtype sum tan \
                \tanh time timediff total trim trunc typeof unhex unicode unistr unistr_quote \
                \unixepoch unknown unlikely upper zeroblob"
        , catVolatileReadOnly =
            wordsSet
                "current_date current_time current_timestamp diskused random randomblob \
                \sqlite_compileoption_get sqlite_compileoption_used sqlite_offset sqlite_source_id \
                \sqlite_version stmtrand"
        , catSequence = Set.empty
        , catSequenceRequiresSystemSchema = False
        , catTableGenerator = wordsSet "generate_series json_each json_tree"
        , catExternalIO = wordsSet "edit load_extension readfile writefile"
        , catExternalIOPrefixes = ["shell_"]
        , catVolatileReadOnlyPrefixes = []
        , -- These counters observe preceding DML, not just this expression's inputs.
          -- https://www.sqlite.org/lang_corefunc.html
          catSessionEffect =
            wordsSet
                "changes fts3_tokenizer last_insert_rowid optimize sha1_query sha3_query \
                \sqlite_log total_changes usleep"
        , catAggregateFuncs =
            wordsSet
                "avg count decimal_sum group_concat json_group_array json_group_object \
                \jsonb_group_array jsonb_group_object max median min percentile percentile_cont \
                \percentile_disc sha3_agg string_agg sum total"
        , catWindowFuncs = sharedAnsiWindowFuncs
        , catAggregateCombinatorBases = Set.empty
        , catSupportsAggregateCombinators = False
        , catCaseSensitiveQuotedBuiltin = False
        }

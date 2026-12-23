-- | Builtin registry core types and ASCII helpers.
module Occam.Parser.Builtins.Core (
    BuiltinCatalog (..),
    BuiltinSemanticClass (..),
    asciiLowerBS,
    asciiLowerText,
    asciiUpperBS,
    wordsSet,
) where

import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BSC
import Data.Char (isAsciiLower, isAsciiUpper, toLower, toUpper)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

-- | Semantic effect category for a built-in SQL scalar, aggregate, window, or table function.
data BuiltinSemanticClass
    = -- | Referentially transparent function whose output depends only on explicit inputs.
      FnPureDeterministic
    | -- | Non-mutating read of runtime/clock/session/RNG state (safe from cross-statement barriers in queries).
      FnVolatileReadOnly
    | -- | Reads database storage that is not an explicit relational input.
      FnReadsStorage
    | -- | Explicit sequence state operation (@nextval@, @currval@, @setval@, @lastval@).
      FnSequence
    | -- | Pure row-generating table function (@generate_series@, @range@, @unnest@, @numbers@, etc.).
      FnTableGenerator
    | -- | External file, network, dictionary, or dynamic-eval reader/writer.
      FnExternalIO
    | -- | Server, session, lock, or side-effecting sleep/log primitive that remains conservatively fenced.
      FnSessionEffect
    deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Declarative per-DBMS sets of built-in functions indexed by lowercase ASCII spelling.
data BuiltinCatalog = BuiltinCatalog
    { catPureDeterministic :: !(Set ByteString)
    , catVolatileReadOnly :: !(Set ByteString)
    , catSequence :: !(Set ByteString)
    , catSequenceRequiresSystemSchema :: !Bool
    , catTableGenerator :: !(Set ByteString)
    , catExternalIO :: !(Set ByteString)
    , catExternalIOPrefixes :: ![ByteString]
    , catVolatileReadOnlyPrefixes :: ![ByteString]
    , catSessionEffect :: !(Set ByteString)
    , catAggregateFuncs :: !(Set ByteString)
    , catWindowFuncs :: !(Set ByteString)
    , catAggregateCombinatorBases :: !(Set ByteString)
    , catSupportsAggregateCombinators :: !Bool
    , catCaseSensitiveQuotedBuiltin :: !Bool
    }
    deriving (Eq, Show)

asciiLowerBS :: ByteString -> ByteString
asciiLowerBS = BSC.map (\c -> if isAsciiUpper c then toLower c else c)

asciiUpperBS :: ByteString -> ByteString
asciiUpperBS = BSC.map (\c -> if isAsciiLower c then toUpper c else c)

asciiLowerText :: Text -> Text
asciiLowerText = T.map (\c -> if isAsciiUpper c then toLower c else c)

wordsSet :: ByteString -> Set ByteString
wordsSet = Set.fromList . BSC.words

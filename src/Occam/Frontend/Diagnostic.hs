-- | Typed failures shared by low-level parsing, recovered units, and diagnostics.
module Occam.Frontend.Diagnostic (
    ParseErrorKind (..),
    ParseError (..),
) where

import Data.Text (Text)
import Occam.Frontend.Span (ByteSpan)

-- | Why parsing stopped.
data ParseErrorKind
    = ParseUnexpectedToken
    | ParseUnexpectedEnd
    | ParseUnsupported
    | ParseLexicalError
    deriving (Eq, Ord, Show)

-- | First parser failure, with the exact token or lexical-error span.
data ParseError = ParseError
    { parseErrorKind :: !ParseErrorKind
    , parseErrorSpan :: !ByteSpan
    , parseErrorMessage :: !Text
    }
    deriving (Eq, Ord, Show)

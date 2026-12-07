-- | Source-facing parser diagnostics: failures and intentionally unparsed regions.
module Occam.Frontend.Diagnostic (
    ParseErrorKind (..),
    ParseError (..),
    OpaqueBody (..),
    OpaqueKind (..),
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

-- | Byte range of a body that is intentionally not parsed.
data OpaqueBody = OpaqueBody
    { opaqueBodySpan :: !ByteSpan
    , opaqueBodyKind :: !OpaqueKind
    }
    deriving (Eq, Ord, Show)

-- | Role of a byte range retained without parsing its body grammar.
data OpaqueKind
    = OpaqueFunctionBody
    | OpaqueProcedureBody
    | OpaqueTriggerBody
    | OpaqueEngineExpression
    | OpaqueViewBody
    | OpaqueCodecArgs
    | OpaqueDoBody
    | OpaqueTypeBody
    | OpaqueDictionaryBody
    | OpaqueSecretBody
    | OpaqueSystemStmt
    | OpaquePartitionSpec
    | OpaqueInsertData
    deriving (Eq, Ord, Show)

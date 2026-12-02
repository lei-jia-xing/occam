-- | Partial assignments that exclude every matching completion in one edit domain.
module Occam.Certificate.Signed (
    RejectionCertificate (..),
    matchesCertificate,
) where

import Data.IntSet (IntSet)
import Data.IntSet qualified as IntSet

data RejectionCertificate = RejectionCertificate
    { certificateKeep :: !IntSet
    , certificateDelete :: !IntSet
    }
    deriving (Eq, Show)

matchesCertificate :: RejectionCertificate -> IntSet -> Bool
matchesCertificate certificate kept =
    certificateKeep certificate `IntSet.isSubsetOf` kept
        && IntSet.disjoint (certificateDelete certificate) kept

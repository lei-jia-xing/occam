-- | Byte-exact trie for deterministic SQL failing-prefix certificates.
module Occam.Certificate.PrefixCache (
    FailingPrefixCache,
    NativeFailure (..),
    MissingSymbol (..),
    newFailingPrefixCache,
    newFailingPrefixCacheFor,
    recordFailingPrefix,
    recordNativeFailingPrefix,
    checkFailingPrefix,
    matchingFailingPrefix,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Maybe (isJust)
import Data.Text (Text)
import Occam.Parser.Types (SQLDialect)

data ByteTrie
    = TrieEmpty
    | TrieEdge !ByteString !ByteTrie
    | TrieBranch !(IntMap ByteTrie)
    | TrieTerminal !(Maybe NativeFailure)

data MissingSymbol
    = MissingRelation !Text
    | MissingSavepoint !Text
    | InactiveTransaction
    | OtherMissingSymbol !Text
    deriving (Eq, Show)

-- | Engine evidence for a deterministic SQL error. Ordinals are zero-based.
data NativeFailure = NativeFailure
    { nativeFailureOrdinal :: !Int
    , nativeFailureMissingSymbol :: !(Maybe MissingSymbol)
    }
    deriving (Eq, Show)

matchTrie :: ByteTrie -> ByteString -> Maybe (Int, Maybe NativeFailure)
matchTrie = match 0
    where
        match _ TrieEmpty _ = Nothing
        match !consumed (TrieEdge edge child) candidate = do
            rest <- BS.stripPrefix edge candidate
            match (consumed + BS.length edge) child rest
        match consumed (TrieTerminal evidence) _ = Just (consumed, evidence)
        match consumed (TrieBranch children) candidate = do
            (byte, rest) <- BS.uncons candidate
            child <- IntMap.lookup (fromIntegral byte) children
            match (consumed + 1) child rest

insertTrie :: ByteString -> Maybe NativeFailure -> ByteTrie -> ByteTrie
insertTrie bs evidence trie =
    case BS.uncons bs of
        Nothing -> TrieTerminal evidence
        Just (byte, rest) -> case trie of
            TrieEmpty -> TrieEdge bs (TrieTerminal evidence)
            terminal@TrieTerminal {} -> terminal
            TrieEdge edge child -> insertEdge bs evidence edge child
            TrieBranch children ->
                TrieBranch (IntMap.alter (Just . insertChild rest) (fromIntegral byte) children)
    where
        insertChild rest Nothing = makeEdge rest (TrieTerminal evidence)
        insertChild rest (Just child) = insertTrie rest evidence child

insertEdge :: ByteString -> Maybe NativeFailure -> ByteString -> ByteTrie -> ByteTrie
insertEdge bs evidence edge child
    | commonLen == BS.length edge = TrieEdge edge (insertTrie (BS.drop commonLen bs) evidence child)
    | commonLen == 0 = branch
    | BS.null newRest = TrieEdge common (TrieTerminal evidence)
    | otherwise = TrieEdge common branch
    where
        !commonLen = commonPrefixLength bs edge
        common = BS.take commonLen edge
        newRest = BS.drop commonLen bs
        oldRest = BS.drop commonLen edge
        branch = case (BS.uncons newRest, BS.uncons oldRest) of
            (Just (newByte, newRest'), Just (oldByte, oldRest')) ->
                TrieBranch $
                    IntMap.fromList
                        [ (fromIntegral newByte, makeEdge newRest' (TrieTerminal evidence))
                        , (fromIntegral oldByte, makeEdge oldRest' child)
                        ]
            -- The guards above ensure both remainders are non-empty.
            _ -> TrieEdge common (TrieTerminal evidence)

makeEdge :: ByteString -> ByteTrie -> ByteTrie
makeEdge rest child
    | BS.null rest = child
    | otherwise = TrieEdge rest child

commonPrefixLength :: ByteString -> ByteString -> Int
commonPrefixLength s1 s2 = go 0
    where
        !maxL = min (BS.length s1) (BS.length s2)
        go !i
            | i < maxL && BS.index s1 i == BS.index s2 i = go (i + 1)
            | otherwise = i

-- | Thread-safe memo of engine-certified semicolon-terminated failing prefixes.
newtype FailingPrefixCache = FailingPrefixCache (IORef ByteTrie)

-- | Allocate an empty byte-exact cache.
newFailingPrefixCache :: IO FailingPrefixCache
newFailingPrefixCache = FailingPrefixCache <$> newIORef TrieEmpty

-- | Allocate a cache for a native dialect. SQL can observe its original spelling.
newFailingPrefixCacheFor :: SQLDialect -> IO FailingPrefixCache
newFailingPrefixCacheFor _ = newFailingPrefixCache

-- | Record an engine-certified prefix. Shorter failures subsume their descendants.
recordFailingPrefix :: FailingPrefixCache -> ByteString -> IO ()
recordFailingPrefix cache prefix = recordPrefix cache prefix Nothing

recordNativeFailingPrefix :: FailingPrefixCache -> ByteString -> NativeFailure -> IO ()
recordNativeFailingPrefix cache prefix evidence = recordPrefix cache prefix (Just evidence)

recordPrefix :: FailingPrefixCache -> ByteString -> Maybe NativeFailure -> IO ()
recordPrefix (FailingPrefixCache ref) prefix evidence
    | BS.null prefix = pure ()
    | otherwise =
        atomicModifyIORef' ref $ \trie ->
            if isJust (matchTrie trie prefix)
                then (trie, ())
                else (insertTrie (BS.copy prefix) evidence trie, ())

-- | Check whether the candidate starts with a recorded failing prefix.
checkFailingPrefix :: FailingPrefixCache -> ByteString -> IO Bool
checkFailingPrefix cache candidate = isJust <$> matchingFailingPrefix cache candidate

-- | Report the matching byte length and the native evidence from the same prefix.
matchingFailingPrefix :: FailingPrefixCache -> ByteString -> IO (Maybe (Int, Maybe NativeFailure))
matchingFailingPrefix (FailingPrefixCache ref) candidate = do
    trie <- readIORef ref
    pure (matchTrie trie candidate)

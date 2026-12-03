-- | Byte and statement-unit tries for deterministic SQL failing-prefix certificates.
module Occam.Certificate.PrefixCache (
    FailingPrefixCache,
    NativeFailure (..),
    newFailingPrefixCache,
    newFailingPrefixCacheFor,
    recordFailingPrefix,
    recordNativeFailingPrefix,
    checkFailingPrefix,
    matchingFailingPrefixLength,
    matchingNativeFailure,
) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Vector qualified as V
import Data.Word (Word8)
import Occam.Frontend.Lexer (LexResult (..), isWhitespaceToken, lexSQL)
import Occam.Frontend.Span (ByteSpan (..), Located (..), unsafeSliceSpan)
import Occam.Frontend.Splitter (SplitUnit (..), splitTokens)
import Occam.Parser.Dialect (DialectProfile, duckdbProfile, sqliteProfile)
import Occam.Parser.Types (SQLDialect (..))

data ByteTrie
    = TrieEmpty
    | TrieEdge !ByteString !ByteTrie
    | TrieBranch !Bool !(IntMap ByteTrie)
    deriving (Eq, Show)

-- | Engine evidence for a deterministic SQL error. Ordinals are zero-based.
data NativeFailure = NativeFailure
    { nativeFailureOrdinal :: !Int
    , nativeFailureMissingSymbol :: !(Maybe Text)
    }
    deriving (Eq, Show)

matchTrie :: ByteTrie -> ByteString -> Maybe Int
matchTrie = match 0
    where
        match _ TrieEmpty _ = Nothing
        match !consumed (TrieEdge edge child) candidate = do
            rest <- BS.stripPrefix edge candidate
            match (consumed + BS.length edge) child rest
        match consumed (TrieBranch isTerminal children) candidate
            | isTerminal = Just consumed
            | otherwise = do
                (byte, rest) <- BS.uncons candidate
                child <- IntMap.lookup (fromIntegral byte) children
                match (consumed + 1) child rest

insertTrie :: ByteString -> ByteTrie -> (ByteTrie, Bool)
insertTrie bs TrieEmpty
    | BS.null bs = (TrieBranch True IntMap.empty, True)
    | otherwise = (TrieEdge bs (TrieBranch True IntMap.empty), True)
insertTrie bs (TrieEdge edge child)
    | BS.null bs = (TrieBranch True IntMap.empty, True)
    | commonLen == BS.length edge =
        let (child', ins) = insertTrie (BS.drop commonLen bs) child
         in (TrieEdge edge child', ins)
    | commonLen == 0 =
        let !b1 = fromIntegral (BS.head bs)
            !b2 = fromIntegral (BS.head edge)
            !c1 = makeEdge (BS.tail bs) (TrieBranch True IntMap.empty)
            !c2 = makeEdge (BS.tail edge) child
         in (TrieBranch False (IntMap.fromList [(b1, c1), (b2, c2)]), True)
    | otherwise = splitEdgeAt commonLen bs edge child
    where
        !commonLen = commonPrefixLength bs edge
insertTrie bs (TrieBranch isTerm children)
    | isTerm = (TrieBranch True children, False)
    | BS.null bs = (TrieBranch True IntMap.empty, True)
    | otherwise =
        let !b = fromIntegral (BS.head bs)
            !rest = BS.tail bs
            (updatedChild, inserted) = case IntMap.lookup b children of
                Nothing -> (makeEdge rest (TrieBranch True IntMap.empty), True)
                Just existing -> insertTrie rest existing
         in (TrieBranch isTerm (IntMap.insert b updatedChild children), inserted)

splitEdgeAt :: Int -> ByteString -> ByteString -> ByteTrie -> (ByteTrie, Bool)
splitEdgeAt commonLen bs edge child
    | BS.null bsRest = (TrieEdge common (TrieBranch True IntMap.empty), True)
    | otherwise =
        let !b1 = fromIntegral (BS.head bsRest)
            !c1 = makeEdge (BS.tail bsRest) (TrieBranch True IntMap.empty)
            !branch = TrieBranch False (IntMap.fromList [(b1, c1), (b2, c2)])
         in (TrieEdge common branch, True)
    where
        !common = BS.take commonLen edge
        !edgeRest = BS.drop commonLen edge
        !bsRest = BS.drop commonLen bs
        !b2 = fromIntegral (BS.head edgeRest)
        !c2 = makeEdge (BS.tail edgeRest) child

makeEdge :: ByteString -> ByteTrie -> ByteTrie
makeEdge rest c
    | BS.null rest = c
    | otherwise = TrieEdge rest c

commonPrefixLength :: ByteString -> ByteString -> Int
commonPrefixLength s1 s2 = go 0
    where
        !maxL = min (BS.length s1) (BS.length s2)
        go !i
            | i < maxL && BS.index s1 i == BS.index s2 i = go (i + 1)
            | otherwise = i

data UnitTrie = UnitTerminal | UnitBranch !(Map ByteString UnitTrie)

data PrefixTries = PrefixTries !ByteTrie !UnitTrie !(Map ByteString NativeFailure)

-- | Thread-safe memo of engine-certified semicolon-terminated failing prefixes.
data FailingPrefixCache = FailingPrefixCache !(Maybe DialectProfile) !(IORef PrefixTries)

-- | Allocate an empty byte-exact cache.
newFailingPrefixCache :: IO FailingPrefixCache
newFailingPrefixCache = newCache Nothing

-- | Enable whitespace normalization for the native result-oracle dialects.
newFailingPrefixCacheFor :: SQLDialect -> IO FailingPrefixCache
newFailingPrefixCacheFor = \case
    SQLite -> newCache (Just sqliteProfile)
    DuckDB -> newCache (Just duckdbProfile)
    _ -> newFailingPrefixCache

newCache :: Maybe DialectProfile -> IO FailingPrefixCache
newCache profile = FailingPrefixCache profile <$> newIORef (PrefixTries TrieEmpty (UnitBranch Map.empty) Map.empty)

-- | Record an engine-certified prefix. Shorter failures subsume their descendants.
recordFailingPrefix :: FailingPrefixCache -> ByteString -> IO ()
recordFailingPrefix cache prefix = recordPrefix cache prefix Nothing

recordNativeFailingPrefix :: FailingPrefixCache -> ByteString -> NativeFailure -> IO ()
recordNativeFailingPrefix cache prefix evidence = recordPrefix cache prefix (Just evidence)

recordPrefix :: FailingPrefixCache -> ByteString -> Maybe NativeFailure -> IO ()
recordPrefix (FailingPrefixCache profile ref) prefix metadata
    | BS.null prefix = pure ()
    | otherwise = do
        let complete = do
                dialect <- profile
                let units = normalizedUnits dialect prefix
                (_, end) <- lastUnit units
                guard (end == BS.length prefix)
                pure (map fst units)
        atomicModifyIORef' ref $ \state@(PrefixTries raw units evidence) ->
            if isJust (matchTrie raw prefix)
                then (state, ())
                else
                    let !owned = BS.copy prefix
                        (!raw', _) = insertTrie owned raw
                        !units' = maybe units (`insertUnits` units) complete
                        !evidence' = maybe evidence (\failure -> Map.insert owned failure evidence) metadata
                     in (PrefixTries raw' units' evidence', ())
    where
        lastUnit [] = Nothing
        lastUnit (first : rest) = Just (foldl (\_ lastSeen -> lastSeen) first rest)

-- | Check for a byte-exact or normalized statement-unit match.
checkFailingPrefix :: FailingPrefixCache -> ByteString -> IO Bool
checkFailingPrefix cache candidate = isJust <$> matchingFailingPrefixLength cache candidate

-- | A matching prefix length measured in the candidate's original bytes.
matchingFailingPrefixLength :: FailingPrefixCache -> ByteString -> IO (Maybe Int)
matchingFailingPrefixLength (FailingPrefixCache profile ref) candidate = do
    PrefixTries raw units _ <- readIORef ref
    pure $ case matchTrie raw candidate of
        hit@Just {} -> hit
        Nothing -> do
            dialect <- profile
            matchUnits units (normalizedUnits dialect candidate)

-- | Report native diagnostics only where the engine's actual prefix bytes match.
matchingNativeFailure :: FailingPrefixCache -> ByteString -> IO (Maybe NativeFailure)
matchingNativeFailure (FailingPrefixCache _ ref) candidate = do
    PrefixTries raw _ evidence <- readIORef ref
    pure $ do
        end <- matchTrie raw candidate
        Map.lookup (BS.take end candidate) evidence

insertUnits :: [ByteString] -> UnitTrie -> UnitTrie
insertUnits _ UnitTerminal = UnitTerminal
insertUnits [] _ = UnitTerminal
insertUnits (key : rest) (UnitBranch children) =
    UnitBranch (Map.alter (Just . insertUnits rest . fromMaybe (UnitBranch Map.empty)) key children)

matchUnits :: UnitTrie -> [(ByteString, Int)] -> Maybe Int
matchUnits (UnitBranch children) remaining
    | not (Map.null children)
    , (key, end) : rest <- remaining = case Map.lookup key children of
        Just UnitTerminal -> Just end
        Just child -> matchUnits child rest
        Nothing -> Nothing
matchUnits _ _ = Nothing

-- Collapse only horizontal whitespace runs outside tokens. Preserve whether
-- there is a gap, every line break, and the exact bytes of literals and comments.
normalizedUnits :: DialectProfile -> ByteString -> [(ByteString, Int)]
normalizedUnits profile sql
    | BS.elem 0 sql = []
    | otherwise = case splitTokens profile sql lexed of
        Left _ -> []
        Right units -> go 0 (lexTokens lexed) units
    where
        lexed = lexSQL profile sql
        slice start end = unsafeSliceSpan (ByteSpan start end) sql
        go _ _ [] = []
        go start tokens (unit : rest)
            | Just (ByteSpan _ end) <- splitUnitDelimiterSpan unit
            , let (here, later) = V.span ((<= end) . spanEnd . locSpan) tokens
                  (cursor, builder) = V.foldl' append (start, mempty) here
                  key = BL.toStrict (Builder.toLazyByteString (builder <> Builder.byteString (slice cursor end))) =
                (key, end) : go end later rest
            | otherwise = []

        append (!cursor, builder) (L (ByteSpan start end) token) =
            let bytes = slice start end
                emit = if isWhitespaceToken token then collapseHorizontal bytes else Builder.byteString bytes
             in (end, builder <> Builder.byteString (slice cursor start) <> emit)

collapseHorizontal :: ByteString -> Builder.Builder
collapseHorizontal bytes = case BS.uncons rest of
    Nothing -> Builder.byteString exact
    Just (_, trailing) ->
        Builder.byteString exact
            <> Builder.word8 32
            <> collapseHorizontal (BS.dropWhile horizontal trailing)
    where
        (exact, rest) = BS.break horizontal bytes
        horizontal :: Word8 -> Bool
        horizontal byte = byte == 32 || byte == 9

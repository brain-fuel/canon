{-# LANGUAGE BangPatterns #-}

-- | Sets of pairs of nodes, an old node and a new one, and the counts the matcher tallies for pairs, held
-- as sorted unboxed columns: eight bytes for a pair, and four more for its count, where a map keyed by a
-- pair of boxed nodes costs about a hundred. The matcher keeps the units that stand in one place on both
-- sides, and the votes of the mapped nodes for the units that hold them. Like Canon.Match.NodeMap, it
-- writes a pair as a pair of 'NodeId' and never shows a place. ref:dec/matcher-forest
module Canon.Match.Pairs
  ( PairSet
  , setFromColumn
  , setMember
  , setSize
  , setToList
  , Tally
  , emptyTally
  , bump
  , bumpBy
  , Counts
  , finish
  , countOf
  , countedPairs
  , mergePairs
  , pairKey
  ) where

import Canon.Match.NodeId (NodeId (..), slot)
import Canon.Match.Radix (sortKeys, sortPairs)
import qualified Data.Vector.Unboxed as UV
import Data.Word (Word32, Word64)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))

-- | The place of a pair among the columns: the old node above the new, so that the order of the keys is
-- the order of the pairs.
pairKey :: NodeId -> NodeId -> Word64
pairKey o n = (fromIntegral (slot o) `shiftL` 32) .|. fromIntegral (slot n)

pairOf :: Word64 -> (NodeId, NodeId)
pairOf k = (NodeId (fromIntegral (k `shiftR` 32)), NodeId (fromIntegral (k .&. 0xFFFFFFFF)))

-- The place of a key in a sorted column, or the length of the column.
search :: UV.Vector Word64 -> Word64 -> Maybe Int
search keys k = go 0 (UV.length keys)
  where
    go !lo !hi
      | lo >= hi = Nothing
      | otherwise =
          let mid = (lo + hi) `div` 2
              km = UV.unsafeIndex keys mid
           in case compare km k of
                EQ -> Just mid
                LT -> go (mid + 1) hi
                GT -> go lo mid

-- | A set of pairs, in the order of the pairs.
newtype PairSet = PairSet (UV.Vector Word64)

-- | The set of the pairs whose keys are in a column, in any order. The column is taken over and sorted in
-- place, so it must be held by nothing else.
setFromColumn :: UV.Vector Word64 -> PairSet
setFromColumn keys = PairSet (dedupe (sortKeys keys))

-- The column with the neighbours that are equal taken out, of a column that is sorted.
dedupe :: UV.Vector Word64 -> UV.Vector Word64
dedupe sorted = UV.ifilter (\i k -> i == 0 || UV.unsafeIndex sorted (i - 1) /= k) sorted

-- | Whether a pair is in the set.
setMember :: NodeId -> NodeId -> PairSet -> Bool
setMember o n (PairSet keys) = maybe False (const True) (search keys (pairKey o n))

-- | How many pairs the set has.
setSize :: PairSet -> Int
setSize (PairSet keys) = UV.length keys

-- | The pairs, in order.
setToList :: PairSet -> [(NodeId, NodeId)]
setToList (PairSet keys) = map pairOf (UV.toList keys)

-- | A tally that is being made: the votes of pairs, one at a time. Votes for one pair that come one after
-- another are counted as a run, so that nodes of a unit that vote for the same pair, which is most of
-- them, cost one entry together.
data Tally = Tally !Word64 !Int [Word64] [Word32]

-- | A tally with no vote.
emptyTally :: Tally
emptyTally = Tally maxBound 0 [] []

-- | The tally with a vote for the pair added.
bump :: NodeId -> NodeId -> Tally -> Tally
bump o n (Tally cur count ks cs)
  | k == cur = Tally cur (count + 1) ks cs
  | cur == maxBound = Tally k 1 ks cs
  | otherwise = Tally k 1 (cur : ks) (fromIntegral count : cs)
  where
    k = pairKey o n

-- | The tally with some votes for the pair added, as many as the nodes of a collapsed subtree that the one pair stands for.
bumpBy :: Int -> NodeId -> NodeId -> Tally -> Tally
bumpBy by o n (Tally cur count ks cs)
  | k == cur = Tally cur (count + by) ks cs
  | cur == maxBound = Tally k by ks cs
  | otherwise = Tally k by (cur : ks) (fromIntegral count : cs)
  where
    k = pairKey o n

-- | The votes of every pair, in the order of the pairs.
data Counts = Counts !(UV.Vector Word64) !(UV.Vector Word32)

-- | What a tally came to.
finish :: Tally -> Counts
finish (Tally cur count ks cs) = merged
  where
    (keys, counts) = case cur of
      _ | cur == maxBound -> (ks, cs)
        | otherwise -> (cur : ks, fromIntegral count : cs)
    (sortedKeys, sortedCounts) = sortPairs (UV.fromList keys) (UV.fromList counts)
    -- The runs of one pair that were not next to each other are added.
    firsts = UV.findIndices id (UV.imap (\i k -> i == 0 || UV.unsafeIndex sortedKeys (i - 1) /= k) sortedKeys)
    ends = UV.snoc (UV.drop 1 firsts) (UV.length sortedKeys)
    merged = Counts (UV.backpermute sortedKeys firsts) (UV.zipWith (\a b -> UV.sum (UV.slice a (b - a) sortedCounts)) firsts ends)

-- | How many votes a pair had.
countOf :: NodeId -> NodeId -> Counts -> Int
countOf o n (Counts keys counts) = maybe 0 (fromIntegral . UV.unsafeIndex counts) (search keys (pairKey o n))

-- | The pairs that have a vote, in order.
countedPairs :: Counts -> [(NodeId, NodeId)]
countedPairs (Counts keys _) = map pairOf (UV.toList keys)

-- | The pairs of a counted set and of a set of places, each once, in order.
mergePairs :: Counts -> PairSet -> [(NodeId, NodeId)]
mergePairs (Counts a _) (PairSet b) = map pairOf (go 0 0)
  where
    na = UV.length a
    nb = UV.length b
    go !i !j
      | i >= na && j >= nb = []
      | j >= nb = UV.unsafeIndex a i : go (i + 1) j
      | i >= na = UV.unsafeIndex b j : go i (j + 1)
      | otherwise = case compare (UV.unsafeIndex a i) (UV.unsafeIndex b j) of
          LT -> UV.unsafeIndex a i : go (i + 1) j
          GT -> UV.unsafeIndex b j : go i (j + 1)
          EQ -> UV.unsafeIndex a i : go (i + 1) (j + 1)

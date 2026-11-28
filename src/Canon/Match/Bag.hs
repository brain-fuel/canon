{-# LANGUAGE BangPatterns #-}

-- | A multiset of hashes, held as two sorted unboxed arrays, the hashes and how many of each, twelve
-- bytes for each distinct hash where a map from hash to count costs about eighty. The matcher keeps
-- one for every unit, the semantic hashes of the nodes the unit owns, and asks how many hashes two of
-- them share, which is what its Dice coefficient counts. ref:dec/matcher-forest
module Canon.Match.Bag
  ( Bag
  , fromHashes
  , fromColumn
  , fromCounted
  , empty
  , size
  , shared
  , keys
  , hashes
  , counts
  , unions
  , lessBy
  ) where

import Canon.Match.Radix (sortOrder)
import Control.Monad.ST (runST)
import Data.List (foldl', group, sort)
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32, Word64)

-- | The hashes in ascending order, how many of each, and how many there are in all.
data Bag = Bag !(UV.Vector Word64) !(UV.Vector Word32) !Int

-- | The bag with nothing in it.
empty :: Bag
empty = Bag UV.empty UV.empty 0

-- | The bag of the hashes given, each as many times as it is given.
fromHashes :: [Word64] -> Bag
fromHashes = fromColumn . UV.fromList

-- | The bag of the hashes in a column.
fromColumn :: UV.Vector Word64 -> Bag
fromColumn column
  | UV.length column <= smallBag = fromAscending [(h, 1 + length rest) | (h : rest) <- group (sort (UV.toList column))]
  | otherwise = Bag (UV.backpermute sorted starts) (UV.zipWith (\a b -> fromIntegral (b - a)) starts ends) (UV.length sorted)
  where
    -- A bag of millions of hashes, which a unit that owns most of a huge file has, is sorted as an
    -- unboxed column; a sorted list of them costs about 150 bytes each while it is made.
    sorted = UV.backpermute column (UV.map fromIntegral (sortOrder column))
    starts = UV.findIndices id (UV.imap (\i h -> i == 0 || UV.unsafeIndex sorted (i - 1) /= h) sorted)
    ends = UV.snoc (UV.drop 1 starts) (UV.length sorted)

-- | The bag of distinct hashes in ascending order and how many of each there are, as two columns of one length.
fromCounted :: UV.Vector Word64 -> UV.Vector Word32 -> Bag
fromCounted hs cs = Bag hs cs (UV.foldl' (\a c -> a + fromIntegral c) 0 cs)

-- The most hashes a bag is sorted as a list for.
smallBag :: Int
smallBag = 4096

-- Builds a bag from distinct hashes in ascending order with their counts.
fromAscending :: [(Word64, Int)] -> Bag
fromAscending pairs = Bag (UV.fromListN n (map fst pairs)) (UV.fromListN n (map (fromIntegral . snd) pairs)) (sum (map snd pairs))
  where
    n = length pairs

-- | How many hashes it holds, counting each as often as it occurs.
size :: Bag -> Int
size (Bag _ _ total) = total

-- | How many hashes two bags share, a hash that is in both counting as often as the fewer of the two
-- has it.
shared :: Bag -> Bag -> Int
shared (Bag ha ca _) (Bag hb cb _) = go 0 0 0
  where
    na = UV.length ha
    nb = UV.length hb
    go :: Int -> Int -> Int -> Int
    go !i !j !acc
      | i >= na || j >= nb = acc
      | otherwise = case compare (UV.unsafeIndex ha i) (UV.unsafeIndex hb j) of
          LT -> go (i + 1) j acc
          GT -> go i (j + 1) acc
          EQ -> go (i + 1) (j + 1) (acc + fromIntegral (min (UV.unsafeIndex ca i) (UV.unsafeIndex cb j)))

-- | The distinct hashes, in ascending order.
keys :: Bag -> [Word64]
keys (Bag hs _ _) = UV.toList hs

-- The hashes with their counts, in ascending order.
entries :: Bag -> [(Word64, Int)]
entries (Bag hs cs _) = zip (UV.toList hs) (map fromIntegral (UV.toList cs))

-- | The distinct hashes as a column, in ascending order.
hashes :: Bag -> UV.Vector Word64
hashes (Bag hs _ _) = hs

-- | How many there are of each distinct hash, in the order of 'hashes'.
counts :: Bag -> UV.Vector Word32
counts (Bag _ cs _) = cs

-- | The bag that holds every hash of the bags as often as they hold it together.
unions :: [Bag] -> Bag
unions = foldl' mergeSum empty

-- | The hashes of the first bag that it has more often than the second, as many times as more. The two
-- bags are walked together and the answer is written into unboxed columns, so that no list of a bag of
-- millions of hashes is made. ref:dec/data-oriented-tree
lessBy :: Bag -> Bag -> Bag
lessBy (Bag ha ca _) (Bag hb cb _) = runST $ do
  let na = UV.length ha
      nb = UV.length hb
  hs <- UMV.new na
  cs <- UMV.new na
  let go !i !j !k !total
        | i >= na = pure (k, total)
        | j >= nb = keep i j k total
        | otherwise = case compare (UV.unsafeIndex ha i) (UV.unsafeIndex hb j) of
            LT -> keep i j k total
            GT -> go i (j + 1) k total
            EQ ->
              let cx = UV.unsafeIndex ca i
                  cy = UV.unsafeIndex cb j
               in if cx > cy
                    then UMV.unsafeWrite hs k (UV.unsafeIndex ha i) >> UMV.unsafeWrite cs k (cx - cy) >> go (i + 1) (j + 1) (k + 1) (total + fromIntegral (cx - cy))
                    else go (i + 1) (j + 1) k total
      keep i j k total = do
        UMV.unsafeWrite hs k (UV.unsafeIndex ha i)
        UMV.unsafeWrite cs k (UV.unsafeIndex ca i)
        go (i + 1) j (k + 1) (total + fromIntegral (UV.unsafeIndex ca i))
  (n, total) <- go 0 0 0 0
  hs' <- UV.freeze (UMV.take n hs)
  cs' <- UV.freeze (UMV.take n cs)
  pure (Bag hs' cs' total)

-- The bag that holds the hashes of two bags with the counts of a hash in both added.
mergeSum :: Bag -> Bag -> Bag
mergeSum (Bag ha ca ta) (Bag hb cb tb) = runST $ do
  let na = UV.length ha
      nb = UV.length hb
  hs <- UMV.new (na + nb)
  cs <- UMV.new (na + nb)
  let put k h c = UMV.unsafeWrite hs k h >> UMV.unsafeWrite cs k c
      go !i !j !k
        | i >= na && j >= nb = pure k
        | j >= nb = put k (UV.unsafeIndex ha i) (UV.unsafeIndex ca i) >> go (i + 1) j (k + 1)
        | i >= na = put k (UV.unsafeIndex hb j) (UV.unsafeIndex cb j) >> go i (j + 1) (k + 1)
        | otherwise = case compare (UV.unsafeIndex ha i) (UV.unsafeIndex hb j) of
            LT -> put k (UV.unsafeIndex ha i) (UV.unsafeIndex ca i) >> go (i + 1) j (k + 1)
            GT -> put k (UV.unsafeIndex hb j) (UV.unsafeIndex cb j) >> go i (j + 1) (k + 1)
            EQ -> put k (UV.unsafeIndex ha i) (UV.unsafeIndex ca i + UV.unsafeIndex cb j) >> go (i + 1) (j + 1) (k + 1)
  n <- go 0 0 0
  hs' <- UV.freeze (UMV.take n hs)
  cs' <- UV.freeze (UMV.take n cs)
  pure (Bag hs' cs' (ta + tb))

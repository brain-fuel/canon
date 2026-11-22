{-# LANGUAGE BangPatterns #-}

-- | A multiset of hashes, held as two sorted unboxed arrays, the hashes and how many of each, twelve
-- bytes for each distinct hash where a map from hash to count costs about eighty. The matcher keeps
-- one for every unit, the semantic hashes of the nodes the unit owns, and asks how many hashes two of
-- them share, which is what its Dice coefficient counts. ref:DEC-matcher-forest
module Canon.Match.Bag
  ( Bag
  , fromHashes
  , fromColumn
  , empty
  , size
  , shared
  , keys
  , unions
  , lessBy
  ) where

import Canon.Match.Radix (sortOrder)
import Data.List (group, sort)
import qualified Data.Vector.Unboxed as UV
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

-- | The bag that holds every hash of the bags as often as they hold it together.
unions :: [Bag] -> Bag
unions bags = fromAscending (foldr (\b acc -> mergeWith (+) (entries b) acc) [] bags)

-- | The hashes of the first bag that it has more often than the second, as many times as more.
lessBy :: Bag -> Bag -> Bag
lessBy a b = fromAscending (go (entries a) (entries b))
  where
    go xs [] = xs
    go [] _ = []
    go xs@((hx, cx) : xs') ys@((hy, cy) : ys') = case compare hx hy of
      LT -> (hx, cx) : go xs' ys
      GT -> go xs ys'
      EQ -> [(hx, cx - cy) | cx > cy] ++ go xs' ys'

-- Merges two lists of distinct hashes in ascending order, combining the counts of a hash in both.
mergeWith :: (Int -> Int -> Int) -> [(Word64, Int)] -> [(Word64, Int)] -> [(Word64, Int)]
mergeWith f = go
  where
    go [] ys = ys
    go xs [] = xs
    go xs@((hx, cx) : xs') ys@((hy, cy) : ys') = case compare hx hy of
      LT -> (hx, cx) : go xs' ys
      GT -> (hy, cy) : go xs ys'
      EQ -> (hx, f cx cy) : go xs' ys'

{-# LANGUAGE BangPatterns #-}

-- | A set of words, held as a sorted unboxed column of the keys of their tokens: four bytes for each
-- distinct word where a set of texts costs about forty. The matcher keeps one for every unit, the names
-- among the nodes the unit owns, and asks how many words two of them share, which is what its affinity
-- counts. Two words are the same when their tokens are, which in forests built together is when their
-- text is. ref:DEC-matcher-forest
module Canon.Match.Words
  ( Words
  , empty
  , fromColumn
  , size
  , overlap
  , union
  , mapKeys
  , toKeys
  ) where

import Data.List (group, sort)
import qualified Data.Vector.Unboxed as UV
import Data.Word (Word32)

-- | The distinct keys in ascending order.
newtype Words = Words (UV.Vector Word32)
  deriving (Eq, Show)

-- | No word.
empty :: Words
empty = Words UV.empty

-- | The words of the keys in a column, each once. A column is taken a chunk at a time, each chunk sorted as
-- a list and put together with the words so far, so that a unit that owns millions of names, which are
-- mostly the same few, costs no more than the distinct ones and a chunk. ref:DEC-data-oriented-tree
fromColumn :: UV.Vector Word32 -> Words
fromColumn column = Words (foldr1 merge (go 0 [UV.empty]))
  where
    n = UV.length column
    -- The sorted chunks are kept as a stack, each at least as many words as half the one above it, so that
    -- a word is merged a few times and not once for each chunk after it.
    go !from stack
      | from >= n = stack
      | otherwise =
          let len = min chunk (n - from)
              sorted = UV.fromList [k | (k : _) <- group (sort (UV.toList (UV.slice from len column)))]
           in go (from + len) (push sorted stack)
    push v stack = case stack of
      (w : rest) | UV.length w <= 2 * UV.length v -> push (merge w v) rest
      _ -> v : stack

-- The most keys a chunk of a column has.
chunk :: Int
chunk = 4096

-- Two sorted columns of distinct keys as one.
merge :: UV.Vector Word32 -> UV.Vector Word32 -> UV.Vector Word32
merge a b = UV.unfoldrN (na + nb) step (0, 0)
  where
    na = UV.length a
    nb = UV.length b
    step (!i, !j)
      | i >= na && j >= nb = Nothing
      | j >= nb = Just (UV.unsafeIndex a i, (i + 1, j))
      | i >= na = Just (UV.unsafeIndex b j, (i, j + 1))
      | otherwise = case compare (UV.unsafeIndex a i) (UV.unsafeIndex b j) of
          LT -> Just (UV.unsafeIndex a i, (i + 1, j))
          GT -> Just (UV.unsafeIndex b j, (i, j + 1))
          EQ -> Just (UV.unsafeIndex a i, (i + 1, j + 1))

-- | How many words there are.
size :: Words -> Int
size (Words ks) = UV.length ks

-- | How many words two sets have in common.
overlap :: Words -> Words -> Int
overlap (Words a) (Words b) = go 0 0 0
  where
    na = UV.length a
    nb = UV.length b
    go :: Int -> Int -> Int -> Int
    go !i !j !acc
      | i >= na || j >= nb = acc
      | otherwise = case compare (UV.unsafeIndex a i) (UV.unsafeIndex b j) of
          LT -> go (i + 1) j acc
          GT -> go i (j + 1) acc
          EQ -> go (i + 1) (j + 1) (acc + 1)

-- | How many words are in either of two sets.
union :: Words -> Words -> Int
union a b = size a + size b - overlap a b

-- | The words with each key changed, two that come to one key counting once.
mapKeys :: (Word32 -> Word32) -> Words -> Words
mapKeys f (Words ks) = fromColumn (UV.map f ks)

-- | The keys, in ascending order.
toKeys :: Words -> [Word32]
toKeys (Words ks) = UV.toList ks

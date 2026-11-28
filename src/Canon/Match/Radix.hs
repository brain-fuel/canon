{-# LANGUAGE BangPatterns #-}
-- | A stable sort of numbered keys, held as unboxed arrays: the order that sorts a column of 64-bit keys,
-- ties kept in their place. The matcher's indexes of nodes by hash are made with it where a map of
-- lists cost about a hundred bytes for each node. It is an LSD radix sort of sixteen-bit digits, four
-- passes over two buffers; a pass whose digit is the same in every key is skipped. A test checks it
-- against 'Data.List.sortOn'. ref:dec/matcher-forest
module Canon.Match.Radix
  ( sortOrder
  , sortPairs
  , sortKeys
  ) where

import Canon.Match.Loop (forRange_)
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, (.&.))
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32, Word64)

-- | The positions of the keys in the order of their keys, those with equal keys in their own order.
sortOrder :: UV.Vector Word64 -> UV.Vector Word32
sortOrder keys = snd (sortPairs (UV.force keys) (UV.generate (UV.length keys) fromIntegral))

-- | The keys in ascending order with the number each had beside it, those with equal keys in their own
-- order. The two columns are taken over and sorted in place, so they must be held by nothing else; the
-- sorted columns are the buffers the sort ended in, and no third column of the same size is made, which
-- is what an index of millions of nodes can afford. ref:dec/data-oriented-tree
sortPairs :: UV.Vector Word64 -> UV.Vector Word32 -> (UV.Vector Word64, UV.Vector Word32)
sortPairs keys values = runST $ do
  let n = UV.length keys
  keysA <- UV.unsafeThaw keys
  keysB <- UMV.new n
  idxA <- UV.unsafeThaw values
  idxB <- UMV.new n
  counts <- UMV.new 65536 :: ST s (UMV.MVector s Int)
  let pass (!ks, !is, !ks', !is') shift = do
        UMV.set counts 0
        forRange_ 0 n $ \i -> do
          k <- UMV.unsafeRead ks i
          bump (digit shift k)
        sole <- soleDigit n
        if sole
          then pure (ks, is, ks', is')
          else do
            offsets
            forRange_ 0 n $ \i -> do
              k <- UMV.unsafeRead ks i
              v <- UMV.unsafeRead is i
              at <- UMV.unsafeRead counts (digit shift k)
              UMV.unsafeWrite counts (digit shift k) (at + 1)
              UMV.unsafeWrite ks' at k
              UMV.unsafeWrite is' at v
            pure (ks', is', ks, is)
      bump d = UMV.unsafeRead counts d >>= UMV.unsafeWrite counts d . (+ 1)
      -- Whether every key has the one digit, in which case the pass changes nothing.
      soleDigit total = do
        found <- findM (\d -> (== total) <$> UMV.unsafeRead counts d) [0 .. 65535]
        pure (found && total > 0)
      findM f xs = case xs of
        [] -> pure False
        (x : rest) -> f x >>= \ok -> if ok then pure True else findM f rest
      -- Turns the counts into the place each digit starts at.
      offsets = go 0 0
        where
          go !d !acc = when (d < 65536) $ do
            c <- UMV.unsafeRead counts d
            UMV.unsafeWrite counts d acc
            go (d + 1) (acc + c)
      digit shift k = fromIntegral ((k `shiftR` shift) .&. 0xFFFF) :: Int
  (finalKeys, final, _, _) <- foldlM' pass (keysA, idxA, keysB, idxB) [0, 16, 32, 48]
  (,) <$> UV.unsafeFreeze finalKeys <*> UV.unsafeFreeze final
  where
    foldlM' f z xs = case xs of
      [] -> pure z
      (x : rest) -> f z x >>= \z' -> foldlM' f z' rest

-- | The keys in ascending order. The column is taken over and sorted in place, so it must be held by
-- nothing else, and no more than a second column of the same size is made. ref:dec/data-oriented-tree
sortKeys :: UV.Vector Word64 -> UV.Vector Word64
sortKeys keys = runST $ do
  let n = UV.length keys
  keysA <- UV.unsafeThaw keys
  keysB <- UMV.new n
  counts <- UMV.new 65536 :: ST s (UMV.MVector s Int)
  let pass (!ks, !ks') shift = do
        UMV.set counts 0
        forRange_ 0 n $ \i -> do
          k <- UMV.unsafeRead ks i
          bump (digit shift k)
        sole <- soleDigit
        if sole
          then pure (ks, ks')
          else do
            offsets
            forRange_ 0 n $ \i -> do
              k <- UMV.unsafeRead ks i
              at <- UMV.unsafeRead counts (digit shift k)
              UMV.unsafeWrite counts (digit shift k) (at + 1)
              UMV.unsafeWrite ks' at k
            pure (ks', ks)
      bump d = UMV.unsafeRead counts d >>= UMV.unsafeWrite counts d . (+ 1)
      soleDigit = do
        found <- anyM (\d -> (== n) <$> UMV.unsafeRead counts d) 0
        pure (found && n > 0)
      anyM f d
        | d >= 65536 = pure False
        | otherwise = f d >>= \ok -> if ok then pure True else anyM f (d + 1)
      offsets = go 0 0
        where
          go !d !acc = when (d < 65536) $ do
            c <- UMV.unsafeRead counts d
            UMV.unsafeWrite counts d acc
            go (d + 1) (acc + c)
      digit shift k = fromIntegral ((k `shiftR` shift) .&. 0xFFFF) :: Int
  (final, _) <- foldM' pass (keysA, keysB) [0, 16, 32, 48]
  UV.unsafeFreeze final
  where
    foldM' f z xs = case xs of
      [] -> pure z
      (x : rest) -> f z x >>= \z' -> foldM' f z' rest

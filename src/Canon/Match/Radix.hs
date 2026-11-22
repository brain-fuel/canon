{-# LANGUAGE BangPatterns #-}
-- | A stable sort of numbered keys, held as unboxed arrays: the order that sorts a column of 64-bit keys,
-- ties kept in their place. The matcher's indexes of nodes by hash are made with it where a map of
-- lists cost about a hundred bytes for each node. It is an LSD radix sort of sixteen-bit digits, four
-- passes over two buffers; a pass whose digit is the same in every key is skipped. A test checks it
-- against 'Data.List.sortOn'. ref:DEC-matcher-forest
module Canon.Match.Radix
  ( sortOrder
  ) where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, (.&.))
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32, Word64)

-- | The positions of the keys in the order of their keys, those with equal keys in their own order.
sortOrder :: UV.Vector Word64 -> UV.Vector Word32
sortOrder keys = runST $ do
  let n = UV.length keys
  keysA <- UV.thaw keys
  keysB <- UMV.new n
  idxA <- UV.thaw (UV.generate n fromIntegral)
  idxB <- UMV.new n
  counts <- UMV.new 65536 :: ST s (UMV.MVector s Int)
  let pass (!ks, !is, !ks', !is') shift = do
        UMV.set counts 0
        forM_ [0 .. n - 1] $ \i -> do
          k <- UMV.unsafeRead ks i
          bump (digit shift k)
        sole <- soleDigit n
        if sole
          then pure (ks, is, ks', is')
          else do
            offsets
            forM_ [0 .. n - 1] $ \i -> do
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
  (_, final, _, _) <- foldlM' pass (keysA, idxA, keysB, idxB) [0, 16, 32, 48]
  UV.unsafeFreeze final
  where
    foldlM' f z xs = case xs of
      [] -> pure z
      (x : rest) -> f z x >>= \z' -> foldlM' f z' rest

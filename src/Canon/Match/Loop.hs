{-# LANGUAGE BangPatterns #-}
-- | Counting loops over the places of an array, written as loops. A loop over a list of the numbers from
-- zero to the length of a column is, where the compiler cannot fuse it, a list of millions of boxed
-- numbers, and one that does not depend on the data it is over is floated out and shared, so that the
-- whole list is kept alive between two uses of it. These hold nothing. ref:DEC-data-oriented-tree
module Canon.Match.Loop
  ( forRange_
  , foldRange
  , foldRangeM
  , foldlRange
  ) where

-- | Runs an action on each number from the first up to, but not including, the last.
forRange_ :: Monad m => Int -> Int -> (Int -> m ()) -> m ()
forRange_ from to act = go from
  where
    go !i
      | i >= to = pure ()
      | otherwise = act i >> go (i + 1)
{-# INLINE forRange_ #-}

-- | Folds a monadic step over each number from the first up to, but not including, the last.
foldRange :: Monad m => Int -> Int -> a -> (a -> Int -> m a) -> m a
foldRange from to start step = go from start
  where
    go !i !acc
      | i >= to = pure acc
      | otherwise = step acc i >>= go (i + 1)
{-# INLINE foldRange #-}

-- | The same under the name that says the step is monadic.
foldRangeM :: Monad m => Int -> Int -> a -> (a -> Int -> m a) -> m a
foldRangeM = foldRange
{-# INLINE foldRangeM #-}

-- | Folds a pure step over each number from the first up to, but not including, the last.
foldlRange :: Int -> Int -> a -> (a -> Int -> a) -> a
foldlRange from to start step = go from start
  where
    go !i !acc
      | i >= to = acc
      | otherwise = go (i + 1) (step acc i)
{-# INLINE foldlRange #-}

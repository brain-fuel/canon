-- | The recognizer's table: what the parser keeps of each rule and loop at each token position, in a
-- few flat unboxed arrays that the collector never scans. Callers ask for an entry by position and
-- key and are given it, made on first request; they never see the storage.
--
-- The layout is data-oriented. An entry is two 32-bit words, its key and a code that holds, for the
-- common entries, everything: a failure or one end, with the furthest index as a distance from the
-- position or the end. An entry with several ends, or distances too large for the code, keeps its
-- values in a record beside it. A position's entries are a block of pairs sorted by key, in one
-- arena of fixed-size chunks addressed by a 32-bit word index; a block that fills is moved to one
-- twice the size and its old space is kept for the next block of that size. Per position the table
-- holds three 32-bit words: where its block is, how many entries it has and how large the block is,
-- and the furthest index any of them reached. So an entry costs about eight bytes, where the three
-- boxed machine integers a row of triples held cost twenty-four before the slack of their growth.
-- ref:DEC-parser-memory ref:DEC-data-oriented-tree
module Canon.Antlr4.Table
  ( Entry (..)
  , toEntry
  , entryEnds
  , entryFurthest
  , Table
  , newTable
  , seededTable
  , memoise
  ) where

import Control.Exception (evaluate)
import Control.Monad (forM_, when)
import Data.Bits (shiftL, shiftR, (.&.), (.|.))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import qualified Data.Vector.Mutable as MV
import qualified Data.Vector.Unboxed as V
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32)
import System.IO.Unsafe (unsafePerformIO)

-- | What the recognizer keeps of a rule at a position: the ends it reaches there, in preference
-- order, and the furthest index it reached. No tree is kept: the trees are built afterwards, along
-- the one parse that is returned, so a long file's table holds a few words per entry rather than
-- every tree of every rule tried at every token. Most entries reach one end or none, so those take
-- no vector. ref:DEC-parser-memory ref:DEC-one-tree-per-span
data Entry
  = Failed {-# UNPACK #-} !Int
  | Ended {-# UNPACK #-} !Int {-# UNPACK #-} !Int
  | Ends !(V.Vector Int) {-# UNPACK #-} !Int
  deriving (Show)

-- | An entry from the ends a rule reached and the furthest index it reached.
toEntry :: ([Int], Int) -> Entry
toEntry (es, f) = case es of
  [] -> Failed f
  [e] -> Ended e f
  _ -> Ends (V.fromList es) f

-- | The ends of an entry, in preference order.
entryEnds :: Entry -> [Int]
entryEnds entry = case entry of
  Failed _ -> []
  Ended e _ -> [e]
  Ends es _ -> V.toList es

-- | The furthest index an entry reached.
entryFurthest :: Entry -> Int
entryFurthest entry = case entry of
  Failed f -> f
  Ended _ f -> f
  Ends _ f -> f

-- The arena. ----------------------------------------------------------------------------------

-- | Words of 32 bits in chunks of a fixed size, so that growing never copies what was written and a
-- word is addressed by one index. The index of the first free word is kept, and a block never
-- crosses a chunk's end unless it is larger than a chunk.
data Arena = Arena
  { arenaChunks :: !(IORef (MV.IOVector (UMV.IOVector Word32)))
  , arenaUsed :: !(IORef Int)
  , arenaTop :: !(IORef Int)
  }

chunkBits :: Int
chunkBits = 14

chunkWords :: Int
chunkWords = 1 `shiftL` chunkBits

newArena :: IO Arena
newArena = do
  first <- UMV.new chunkWords
  chunks <- MV.new 16
  MV.unsafeWrite chunks 0 first
  Arena <$> newIORef chunks <*> newIORef 1 <*> newIORef 0

-- | The index of a block of the given number of words. A block that fits a chunk does not cross
-- one; a larger block starts a chunk and runs over as many as it needs, which is read by index like
-- any other.
allocate :: Arena -> Int -> IO Int
allocate arena n = do
  top <- readIORef (arenaTop arena)
  let offset = top .&. (chunkWords - 1)
      start = if offset + n > chunkWords && offset > 0 then (top `shiftR` chunkBits + 1) `shiftL` chunkBits else top
      lastChunk = (start + n - 1) `shiftR` chunkBits
  used <- readIORef (arenaUsed arena)
  when (lastChunk >= used) $ do
    chunks <- readIORef (arenaChunks arena)
    chunks' <- if lastChunk < MV.length chunks then pure chunks else MV.grow chunks (max (lastChunk + 1 - MV.length chunks) (MV.length chunks))
    forM_ [used .. lastChunk] $ \c -> UMV.new chunkWords >>= MV.unsafeWrite chunks' c
    writeIORef (arenaChunks arena) chunks'
    writeIORef (arenaUsed arena) (lastChunk + 1)
  writeIORef (arenaTop arena) (start + n)
  pure start

readWord :: Arena -> Int -> IO Word32
readWord arena i = do
  chunks <- readIORef (arenaChunks arena)
  chunk <- MV.unsafeRead chunks (i `shiftR` chunkBits)
  UMV.unsafeRead chunk (i .&. (chunkWords - 1))
{-# INLINE readWord #-}

writeWord :: Arena -> Int -> Word32 -> IO ()
writeWord arena i w = do
  chunks <- readIORef (arenaChunks arena)
  chunk <- MV.unsafeRead chunks (i `shiftR` chunkBits)
  UMV.unsafeWrite chunk (i .&. (chunkWords - 1)) w
{-# INLINE writeWord #-}

-- The table. ----------------------------------------------------------------------------------

-- | The entries of one parse, private to it.
data Table = Table
  { tableArena :: !Arena
  , tableFree :: !(UMV.IOVector Int)
  , tablePositions :: !(IORef Positions)
  , tableTaken :: !(IORef Bool)
  }

-- | Per position: where its block starts, its entry count in the low 24 bits and its block's size
-- class above them, and the furthest index its entries reached plus one, so that zero is none.
data Positions = Positions
  { posBlock :: !(UMV.IOVector Word32)
  , posMeta :: !(UMV.IOVector Word32)
  , posReach :: !(UMV.IOVector Word32)
  }

-- | A block of class c holds 2^c entries, which is 2^(c+1) words; the smallest class is 1, and the
-- count has room for a class of 2^24.
maxClass :: Int
maxClass = 23

classWords :: Int -> Int
classWords c = 1 `shiftL` (c + 1)

countOf :: Word32 -> Int
countOf m = fromIntegral (m .&. 0xFFFFFF)

classOf :: Word32 -> Int
classOf m = fromIntegral (m `shiftR` 24)

metaOf :: Int -> Int -> Word32
metaOf count c = fromIntegral count .|. (fromIntegral c `shiftL` 24)

nil :: Word32
nil = 0xFFFFFFFF

newPositions :: Int -> IO Positions
newPositions size = Positions <$> UMV.replicate size 0 <*> UMV.replicate size 0 <*> UMV.replicate size 0

-- | A table for a parse of the given number of positions.
newTable :: Int -> Table
{-# NOINLINE newTable #-}
newTable size = unsafePerformIO $ do
  arena <- newArena
  free <- UMV.replicate (maxClass + 1) (-1)
  positions <- newPositions size
  Table arena free <$> newIORef positions <*> newIORef False

-- | The table of an earlier parse taken over for a parse of the given number of positions whose
-- tokens before an index are the earlier parse's: each entry at a position before the index that
-- reached no further than the index is kept, and the rest are dropped. Only the positions that
-- reached the index are read, by the furthest index each keeps, so taking a table over costs the
-- entries around the change and one pass over the positions. A table is taken over once; a second
-- taking is a misuse and fails. ref:DEC-stray-comments
seededTable :: Table -> Int -> Int -> Table
{-# NOINLINE seededTable #-}
seededTable old cut size = unsafePerformIO $ do
  taken <- readIORef (tableTaken old)
  if taken then error "canon: a recognizer table was taken over twice" else writeIORef (tableTaken old) True
  positions0 <- readIORef (tablePositions old)
  let oldSize = UMV.length (posBlock positions0)
  positions <-
    if size <= oldSize
      then pure positions0
      else do
        let extend v = UMV.grow v (size - oldSize) >>= \v' -> forM_ [oldSize .. size - 1] (\q -> UMV.unsafeWrite v' q 0) >> pure v'
        Positions <$> extend (posBlock positions0) <*> extend (posMeta positions0) <*> extend (posReach positions0)
  let arena = tableArena old
  forM_ [0 .. UMV.length (posBlock positions) - 1] $ \q -> do
    reach <- UMV.unsafeRead (posReach positions) q
    let furthest = fromIntegral reach - 1 :: Int
    if furthest < cut
      then pure ()
      else do
        meta <- UMV.unsafeRead (posMeta positions) q
        block <- fromIntegral <$> UMV.unsafeRead (posBlock positions) q
        if classOf meta == 0
          then pure ()
          else if q >= cut
          then release old (classOf meta) block >> UMV.unsafeWrite (posMeta positions) q 0 >> UMV.unsafeWrite (posReach positions) q 0
          else do
            let count = countOf meta
                keep j i furthestKept
                  | i >= count = pure (j, furthestKept)
                  | otherwise = do
                      code <- readWord arena (block + 2 * i + 1)
                      f <- codeFurthest arena q code
                      if code /= inProgress && f < cut
                        then do
                          when (j /= i) $ forM_ [0, 1] $ \o -> readWord arena (block + 2 * i + o) >>= writeWord arena (block + 2 * j + o)
                          keep (j + 1) (i + 1) (max furthestKept f)
                        else keep j (i + 1) furthestKept
            (count', furthest') <- keep 0 0 (-1)
            UMV.unsafeWrite (posMeta positions) q (metaOf count' (classOf meta))
            UMV.unsafeWrite (posReach positions) q (fromIntegral (furthest' + 1))
  Table arena (tableFree old) <$> newIORef positions <*> newIORef False

-- | Gives a block back for the next block of its class, which keeps the link in its first word.
release :: Table -> Int -> Int -> IO ()
release table c block = do
  headBlock <- UMV.unsafeRead (tableFree table) c
  writeWord (tableArena table) block (if headBlock < 0 then nil else fromIntegral headBlock)
  UMV.unsafeWrite (tableFree table) c block

-- | A block of a class, reusing a released one where there is one.
obtain :: Table -> Int -> IO Int
obtain table c = do
  when (c > maxClass) $ error "canon: a token position has more recognizer entries than a block holds"
  headBlock <- UMV.unsafeRead (tableFree table) c
  if headBlock < 0
    then allocate (tableArena table) (classWords c)
    else do
      next <- readWord (tableArena table) headBlock
      UMV.unsafeWrite (tableFree table) c (if next == nil then -1 else fromIntegral next)
      pure headBlock

-- Codes. --------------------------------------------------------------------------------------

-- | The code of an entry being made. No entry has it, since a spilled record's index is far below.
inProgress :: Word32
inProgress = nil

-- | The code of an entry at a position. The top two bits tell its kind: 0 a failure that reached the
-- position plus the low 30 bits; 1 one end, the position plus bits 15 to 29, and the furthest
-- index, the end plus bits 0 to 14; 2 a record in the arena at the index in the low 30 bits.
encode :: Arena -> Int -> Entry -> IO Word32
encode arena p entry = case entry of
  Failed f
    | f >= p && f - p < limit30 -> pure (fromIntegral (f - p))
    | otherwise -> spill [] f
  Ended e f
    | e >= p && f >= e && e - p < limit15 && f - e < limit15 -> pure (0x40000000 .|. (fromIntegral (e - p) `shiftL` 15) .|. fromIntegral (f - e))
    | otherwise -> spill [e] f
  Ends es f -> spill (V.toList es) f
  where
    limit15 = 1 `shiftL` 15
    limit30 = 1 `shiftL` 30
    spill es f = do
      let len = length es
      at <- allocateRecord (len + 2)
      writeWord arena at (fromIntegral f)
      writeWord arena (at + 1) (fromIntegral len)
      forM_ (zip [0 ..] es) $ \(k, e) -> writeWord arena (at + 2 + k) (fromIntegral e)
      pure (0x80000000 .|. fromIntegral at)
    allocateRecord n = allocate arena n

-- | The entry a code stands for at a position.
decode :: Arena -> Int -> Word32 -> IO Entry
decode arena p code = case code `shiftR` 30 of
  0 -> pure (Failed (p + fromIntegral code))
  1 ->
    let e = p + fromIntegral ((code `shiftR` 15) .&. 0x7FFF)
     in pure (Ended e (e + fromIntegral (code .&. 0x7FFF)))
  _ -> do
    let at = fromIntegral (code .&. 0x3FFFFFFF)
    f <- fromIntegral <$> readWord arena at
    len <- fromIntegral <$> readWord arena (at + 1)
    case len :: Int of
      0 -> pure (Failed f)
      1 -> (\e -> Ended (fromIntegral e) f) <$> readWord arena (at + 2)
      _ -> do
        ends <- V.generateM len (\k -> fromIntegral <$> readWord arena (at + 2 + k))
        pure (Ends ends f)

-- | The furthest index of a code's entry at a position.
codeFurthest :: Arena -> Int -> Word32 -> IO Int
codeFurthest arena p code = case code `shiftR` 30 of
  0 -> pure (p + fromIntegral code)
  1 -> pure (p + fromIntegral ((code `shiftR` 15) .&. 0x7FFF) + fromIntegral (code .&. 0x7FFF))
  _ -> fromIntegral <$> readWord arena (fromIntegral (code .&. 0x3FFFFFFF))

-- Asking. -------------------------------------------------------------------------------------

-- | The entry of a key at a position, made on first request and kept after. The entry is evaluated
-- when made, which reads the entries below it; a request for an entry while it is being made is a
-- left recursion the parser did not find, and fails as GHC's loop detection failed it when entries
-- were stored unevaluated. The table is private to one parse, which runs on one thread, and an
-- entry is the same however often it is made.
memoise :: Table -> Int -> Int -> Entry -> Entry
memoise table p key made = unsafePerformIO $ do
  positions <- readIORef (tablePositions table)
  meta <- UMV.unsafeRead (posMeta positions) p
  block <- fromIntegral <$> UMV.unsafeRead (posBlock positions) p
  let count = countOf meta
  i <- slotOf arena block count key
  hit <- if i < count then (== key32) <$> readWord arena (block + 2 * i) else pure False
  if hit
    then do
      code <- readWord arena (block + 2 * i + 1)
      if code == inProgress
        then error "canon: a rule was asked for at a position while its entry there was being made"
        else decode arena p code
    else do
      insert positions meta block count i
      entry <- evaluate made
      code <- encode arena p entry
      meta' <- UMV.unsafeRead (posMeta positions) p
      block' <- fromIntegral <$> UMV.unsafeRead (posBlock positions) p
      j <- slotOf arena block' (countOf meta') key
      writeWord arena (block' + 2 * j + 1) code
      previous <- UMV.unsafeRead (posReach positions) p
      let furthest = fromIntegral (entryFurthest entry + 1) :: Word32
      when (furthest > previous) (UMV.unsafeWrite (posReach positions) p furthest)
      pure entry
  where
    arena = tableArena table
    key32 = fromIntegral key :: Word32
    insert positions meta block count i = do
      let c = classOf meta
      if c == 0
        then obtain table 1 >>= \fresh -> put positions fresh 1 0 0
        else
          if count < (1 `shiftL` c)
            then shift block count i >> put positions block c count i
            else do
              fresh <- obtain table (c + 1)
              forM_ [0 .. 2 * i - 1] $ \o -> readWord arena (block + o) >>= writeWord arena (fresh + o)
              forM_ [2 * i .. 2 * count - 1] $ \o -> readWord arena (block + o) >>= writeWord arena (fresh + o + 2)
              release table c block
              put positions fresh (c + 1) count i
    shift block count i = forM_ [2 * count - 1, 2 * count - 2 .. 2 * i] $ \o -> readWord arena (block + o) >>= writeWord arena (block + o + 2)
    put positions block c count i = do
      writeWord arena (block + 2 * i) key32
      writeWord arena (block + 2 * i + 1) inProgress
      UMV.unsafeWrite (posBlock positions) p (fromIntegral block)
      UMV.unsafeWrite (posMeta positions) p (metaOf (count + 1) c)

-- | The index of the first entry of a block whose key is not below the given one.
slotOf :: Arena -> Int -> Int -> Int -> IO Int
slotOf arena block count key = go 0 count
  where
    key32 = fromIntegral key :: Word32
    go lo hi
      | lo >= hi = pure lo
      | otherwise = do
          let mid = (lo + hi) `div` 2
          k <- readWord arena (block + 2 * mid)
          if k < key32 then go (mid + 1) hi else go lo mid

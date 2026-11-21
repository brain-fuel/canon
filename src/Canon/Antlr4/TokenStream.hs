{-# LANGUAGE BangPatterns #-}
-- | A file's tokens as the parser and the tree builder read them: a stream addressed by index, held
-- as a few flat unboxed arrays over the one source text, so that a token costs twelve bytes and not
-- the several words of a record, a copy of its text and a position. Callers ask for a token's type,
-- text, span, channel or position by index and are never shown the storage; the `Token` record
-- remains as a view for code that wants one whole token.
--
-- The layout is data-oriented. Per token: a word that holds its type (interned in a table of names
-- that every token of the stream shares) and its channel, and the offsets where it starts and
-- ends. Its text is a slice of the source shared with every other token, found from the offsets,
-- and its line and column are found from a table of where each line starts, when asked. A token
-- whose text is not the source between its offsets, or whose position is not the one its offset
-- gives, as a token a layout rule makes up can be, is kept whole in a side vector and its word says
-- so; no token is changed by being held here. ref:DEC-data-oriented-tree ref:DEC-parser-memory
module Canon.Antlr4.TokenStream
  ( TokenStream
  , streamOfTokens
  , streamOfVector
  , streamLength
  , tokenTypeAt
  , tokenTextAt
  , tokenStartAt
  , tokenEndAt
  , tokenSpanAt
  , tokenChannelAt
  , tokenPositionAt
  , tokenAtIndex
  , maybeTokenAt
  , (!?)
  , streamTokens
  , streamTokensFrom
  , streamVector
  , removeFromStream
  , spliceIntoStream
  , sliceStream
  , streamOnChannel
  , streamOffChannel
  , sliceSource
  , SourceSlices
  , sourceSlices
  ) where

import Canon.Antlr4.Syntax (Name (..), Position (..))
import Canon.Antlr4.Token (Token (..))
import Data.Bits (shiftL, shiftR, testBit, (.&.), (.|.))
import Control.Monad (forM_)
import Control.Monad.ST (runST)
import Data.List (foldl', sortOn)
import Data.STRef (newSTRef, readSTRef, writeSTRef)
import qualified Data.Vector.Unboxed.Mutable as UMV
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Internal as TI
import qualified Data.Text.Unsafe as TU
import qualified Data.Vector as BV
import qualified Data.Vector.Unboxed as V
import Data.Word (Word32)

-- | The source text of a file with what is needed to cut slices out of it by character offset
-- without copying: whether it is all ASCII, in which case a character offset is a byte offset, and
-- otherwise the byte offset of every sixty-fourth character, from which a slice counts forward.
data SourceSlices = SourceSlices
  { slicesText :: !Text
  , slicesAscii :: !Bool
  , slicesCheckpoints :: !(V.Vector Word32)
  }

checkpointBits :: Int
checkpointBits = 6

-- | Prepares a source text to be sliced by character offset.
sourceSlices :: Text -> SourceSlices
sourceSlices text = SourceSlices text ascii checkpoints
  where
    ascii = T.length text == TU.lengthWord8 text
    checkpoints
      | ascii = V.empty
      | otherwise = V.fromList (walk 0 0)
    walk charIndex byteIndex
      | byteIndex >= TU.lengthWord8 text = [fromIntegral byteIndex | charIndex .&. (2 ^ checkpointBits - 1) == (0 :: Int)]
      | charIndex .&. (2 ^ checkpointBits - 1) == (0 :: Int) = fromIntegral byteIndex : next
      | otherwise = next
      where
        next = walk (charIndex + 1) (byteIndex + width text byteIndex)

-- | The bytes the character at a byte index takes.
width :: Text -> Int -> Int
width text byteIndex = case TU.iter text byteIndex of
  TU.Iter _ bytes -> bytes

-- | The text between two character offsets, sharing the source's storage.
sliceSource :: SourceSlices -> Int -> Int -> Text
sliceSource (SourceSlices text ascii checkpoints) from to
  | to <= from = T.empty
  | ascii = TU.takeWord8 (to - from) (TU.dropWord8 from text)
  | otherwise =
      let checkpoint = from `shiftR` checkpointBits
          byteFrom = advance (fromIntegral (checkpoints V.! checkpoint)) (from - checkpoint `shiftL` checkpointBits)
          byteTo = advance byteFrom (to - from)
       in TU.takeWord8 (byteTo - byteFrom) (TU.dropWord8 byteFrom text)
  where
    advance byteIndex count
      | count <= 0 = byteIndex
      | byteIndex >= TU.lengthWord8 text = byteIndex
      | otherwise = advance (byteIndex + width text byteIndex) (count - 1)

-- | The tokens of a file: the arrays are the type and channel word, the start and the end of each
-- token, and the vector holds the tokens that are not their offsets' slice, which their word and
-- start point at.
data TokenStream = TokenStream
  { streamSource :: !SourceSlices
  , streamLines :: !(V.Vector Word32)
  , streamKinds :: !(V.Vector Word32)
  , streamStarts :: !(V.Vector Word32)
  , streamEnds :: !(V.Vector Word32)
  , streamWhole :: !(BV.Vector Token)
  , streamTypes :: !(BV.Vector Name)
  , streamChannels :: !(BV.Vector Name)
  , streamFixed :: !(BV.Vector (Maybe Text))
  -- ^ For each type, the one text every token of it has, where there is one, which is then shared
  -- by those tokens rather than cut again for each: the punctuation and keywords of a file.
  }

-- | A token word: bit 31 says the token is kept whole, bits 24 to 30 are its channel, the rest its
-- type.
wholeBit :: Int
wholeBit = 31

kindOf :: Int -> Int -> Word32
kindOf channel ty = fromIntegral (channel `shiftL` 24 .|. ty)

-- | The start offset of each line of a text: 0, then the offset after each line break, where a
-- carriage return and a line feed together are one break.
lineStarts :: Text -> V.Vector Word32
lineStarts text = V.fromList (0 : go 0 (T.unpack text))
  where
    go :: Int -> String -> [Word32]
    go offset s = case s of
      [] -> []
      ('\r' : '\n' : rest) -> fromIntegral (offset + 2) : go (offset + 2) rest
      ('\r' : rest) -> fromIntegral (offset + 1) : go (offset + 1) rest
      ('\n' : rest) -> fromIntegral (offset + 1) : go (offset + 1) rest
      (_ : rest) -> go (offset + 1) rest

-- | The stream of a file's tokens, read from its source: each token whose text is the source
-- between its offsets and whose position is that offset's is held in the arrays, and the others
-- whole.
streamOfTokens :: Text -> [Token] -> TokenStream
streamOfTokens source toks = TokenStream slices lines' kinds starts ends (BV.fromList [tv BV.! i | i <- [0 .. n - 1], not (derived V.! i)]) typeTable channelTable fixed
  where
    slices = sourceSlices source
    lines' = lineStarts source
    sourceLength = T.length source
    tv = BV.fromList toks
    n = BV.length tv
    (typeV, typeTable) = internAll tokenType tv
    (channelV, channelTable) = internAll tokenChannel tv
    -- A type's text is fixed when every token of the type has that text, whatever the source holds
    -- between its offsets, so the virtual tokens a layout rule makes, which spell their type, are held
    -- in the arrays too.
    fixed = BV.generate (BV.length typeTable) (\ty -> case IntMap.lookup ty texts of
      Just (Just text) -> Just text
      _ -> Nothing)
    texts = foldl' note IntMap.empty [0 .. n - 1]
    note !acc i =
      let text = tokenText (tv BV.! i)
       in IntMap.alter (\seen -> case seen of
            Nothing -> Just (Just text)
            Just (Just old) | old == text -> seen
            _ -> Just Nothing) (typeV V.! i) acc
    derived = V.generate n (\i -> derivable (tv BV.! i) (typeV V.! i))
    -- Where a token kept whole is among those kept whole, for the start word to point at.
    ordinal = V.prescanl' (\count flag -> if flag then count else count + 1) (0 :: Int) derived
    kinds = V.generate n (\i -> kindOf (channelV V.! i) (typeV V.! i) .|. (if derived V.! i then 0 else 1 `shiftL` wholeBit))
    starts = V.generate n (\i -> if derived V.! i then fromIntegral (tokenStart (tv BV.! i)) else fromIntegral (ordinal V.! i))
    ends = V.generate n (\i -> if derived V.! i then fromIntegral (tokenEnd (tv BV.! i)) else 0)
    derivable t ty =
      tokenStart t >= 0
        && tokenEnd t >= tokenStart t
        && tokenEnd t <= sourceLength
        && (fixed BV.! ty == Just (tokenText t) || tokenText t == sliceSource slices (tokenStart t) (tokenEnd t))
        && tokenPosition t == positionIn lines' (tokenStart t)

-- | The stream of tokens that have no source to be slices of: every token is kept whole.
streamOfVector :: BV.Vector Token -> TokenStream
streamOfVector toks = TokenStream (sourceSlices T.empty) (V.singleton 0) kinds starts ends toks typeTable channelTable (BV.map (const Nothing) typeTable)
  where
    n = BV.length toks
    (typeV, typeTable) = internAll tokenType toks
    (channelV, channelTable) = internAll tokenChannel toks
    kinds = V.generate n (\i -> kindOf (channelV V.! i) (typeV V.! i) .|. (1 `shiftL` wholeBit))
    starts = V.generate n fromIntegral
    ends = V.replicate n 0

-- | The ids of the names of some tokens in order of first appearance, and the names by id.
internAll :: (Token -> Name) -> BV.Vector Token -> (V.Vector Int, BV.Vector Name)
internAll nameOf toks = runST $ do
  ids <- UMV.new (BV.length toks)
  seen <- newSTRef (Map.empty :: Map.Map Name Int)
  forM_ [0 .. BV.length toks - 1] $ \i -> do
    table <- readSTRef seen
    let name = nameOf (toks BV.! i)
    case Map.lookup name table of
      Just k -> UMV.unsafeWrite ids i k
      Nothing -> do
        let k = Map.size table
        writeSTRef seen $! Map.insert name k table
        UMV.unsafeWrite ids i k
  table <- readSTRef seen
  frozen <- V.unsafeFreeze ids
  pure (frozen, BV.fromList (map fst (sortOn snd (Map.toList table))))

positionIn :: V.Vector Word32 -> Int -> Position
positionIn lines' offset = Position (line + 1) (offset - fromIntegral (lines' V.! line) + 1)
  where
    line = search 0 (V.length lines')
    -- The last line that starts at or before the offset.
    search lo hi
      | hi - lo <= 1 = lo
      | otherwise =
          let mid = (lo + hi) `div` 2
           in if fromIntegral (lines' V.! mid) <= offset then search mid hi else search lo mid

-- | How many tokens the stream has.
streamLength :: TokenStream -> Int
streamLength = V.length . streamKinds

kindAt :: TokenStream -> Int -> Word32
kindAt s i = V.unsafeIndex (streamKinds s) i
{-# INLINE kindAt #-}

wholeAt :: TokenStream -> Int -> Word32 -> Maybe Token
wholeAt s i kind
  | testBit kind wholeBit = Just (streamWhole s BV.! fromIntegral (V.unsafeIndex (streamStarts s) i))
  | otherwise = Nothing
{-# INLINE wholeAt #-}

-- | The type of the token at an index.
tokenTypeAt :: TokenStream -> Int -> Name
tokenTypeAt s i = streamTypes s BV.! fromIntegral (kindAt s i .&. 0xFFFFFF)

-- | The channel of the token at an index.
tokenChannelAt :: TokenStream -> Int -> Name
tokenChannelAt s i = streamChannels s BV.! fromIntegral ((kindAt s i `shiftR` 24) .&. 0x7F)

-- | Where the token at an index starts, as a character offset.
tokenStartAt :: TokenStream -> Int -> Int
tokenStartAt s i = case wholeAt s i (kindAt s i) of
  Just t -> tokenStart t
  Nothing -> fromIntegral (V.unsafeIndex (streamStarts s) i)

-- | Where the token at an index ends, as a character offset.
tokenEndAt :: TokenStream -> Int -> Int
tokenEndAt s i = case wholeAt s i (kindAt s i) of
  Just t -> tokenEnd t
  Nothing -> fromIntegral (V.unsafeIndex (streamEnds s) i)

-- | Where the token at an index starts and ends.
tokenSpanAt :: TokenStream -> Int -> (Int, Int)
tokenSpanAt s i = (tokenStartAt s i, tokenEndAt s i)

-- | The text of the token at an index: a slice of the source, not a copy, unless the token is one
-- whose text the source does not hold.
tokenTextAt :: TokenStream -> Int -> Text
tokenTextAt s i = case wholeAt s i (kindAt s i) of
  Just t -> tokenText t
  Nothing -> case streamFixed s BV.! fromIntegral (kindAt s i .&. 0xFFFFFF) of
    Just text -> text
    Nothing -> sliceSource (streamSource s) (fromIntegral (V.unsafeIndex (streamStarts s) i)) (fromIntegral (V.unsafeIndex (streamEnds s) i))

-- | The line and column of the token at an index, found from the table of line starts.
tokenPositionAt :: TokenStream -> Int -> Position
tokenPositionAt s i = case wholeAt s i (kindAt s i) of
  Just t -> tokenPosition t
  Nothing -> positionIn (streamLines s) (fromIntegral (V.unsafeIndex (streamStarts s) i))

-- | The whole token at an index, made from the arrays.
tokenAtIndex :: TokenStream -> Int -> Token
tokenAtIndex s i = case wholeAt s i (kindAt s i) of
  Just t -> t
  Nothing ->
    let start = fromIntegral (V.unsafeIndex (streamStarts s) i)
        end = fromIntegral (V.unsafeIndex (streamEnds s) i)
     in Token (tokenTypeAt s i) (tokenTextAt s i) start end (tokenChannelAt s i) (positionIn (streamLines s) start)

-- | The whole token at an index, or none past either end.
maybeTokenAt :: TokenStream -> Int -> Maybe Token
maybeTokenAt s i
  | i < 0 || i >= streamLength s = Nothing
  | otherwise = Just (tokenAtIndex s i)

-- | The whole token at an index, or none past either end.
(!?) :: TokenStream -> Int -> Maybe Token
(!?) = maybeTokenAt

infixl 9 !?

-- | The tokens in order.
streamTokens :: TokenStream -> [Token]
streamTokens s = [tokenAtIndex s i | i <- [0 .. streamLength s - 1]]

-- | The tokens from an index on, in order.
streamTokensFrom :: TokenStream -> Int -> [Token]
streamTokensFrom s from = [tokenAtIndex s i | i <- [max 0 from .. streamLength s - 1]]

-- | The tokens as a vector whose elements are made when read.
streamVector :: TokenStream -> BV.Vector Token
streamVector s = BV.generate (streamLength s) (tokenAtIndex s)

-- | The stream without the tokens from the first index up to the second.
removeFromStream :: Int -> Int -> TokenStream -> TokenStream
removeFromStream from to s =
  s
    { streamKinds = V.take from (streamKinds s) <> V.drop to (streamKinds s)
    , streamStarts = V.take from (streamStarts s) <> V.drop to (streamStarts s)
    , streamEnds = V.take from (streamEnds s) <> V.drop to (streamEnds s)
    }

-- | The stream with the tokens from the first index up to the second replaced by one token, kept
-- whole.
spliceIntoStream :: Int -> Int -> Token -> TokenStream -> TokenStream
spliceIntoStream from to tok s =
  s
    { streamKinds = V.take from (streamKinds s) <> V.singleton (kindOf channel ty .|. (1 `shiftL` wholeBit)) <> V.drop to (streamKinds s)
    , streamStarts = V.take from (streamStarts s) <> V.singleton (fromIntegral (BV.length (streamWhole s))) <> V.drop to (streamStarts s)
    , streamEnds = V.take from (streamEnds s) <> V.singleton 0 <> V.drop to (streamEnds s)
    , streamWhole = BV.snoc (streamWhole s) tok
    , streamTypes = types'
    , streamFixed = streamFixed s <> BV.replicate (BV.length types' - BV.length (streamFixed s)) Nothing
    , streamChannels = channels'
    }
  where
    (ty, types') = indexOf (tokenType tok) (streamTypes s)
    (channel, channels') = indexOf (tokenChannel tok) (streamChannels s)
    indexOf name table = case BV.elemIndex name table of
      Just i -> (i, table)
      Nothing -> (BV.length table, BV.snoc table name)

-- | The given number of tokens from an index.
sliceStream :: Int -> Int -> TokenStream -> TokenStream
sliceStream from len s =
  s
    { streamKinds = V.slice from len (streamKinds s)
    , streamStarts = V.slice from len (streamStarts s)
    , streamEnds = V.slice from len (streamEnds s)
    }

-- | The tokens not on a channel, in order: the hidden tokens of a file are those off its default
-- channel.
streamOffChannel :: Name -> TokenStream -> TokenStream
streamOffChannel channel s = case BV.elemIndex channel (streamChannels s) of
  Nothing -> s
  Just c ->
    let keep = V.findIndices (\kind -> fromIntegral ((kind `shiftR` 24) .&. 0x7F) /= c) (streamKinds s)
     in s
          { streamKinds = V.backpermute (streamKinds s) keep
          , streamStarts = V.backpermute (streamStarts s) keep
          , streamEnds = V.backpermute (streamEnds s) keep
          }

-- | The tokens on a channel, in order: the visible tokens of a file are those on its default
-- channel.
streamOnChannel :: Name -> TokenStream -> TokenStream
streamOnChannel channel s = case BV.elemIndex channel (streamChannels s) of
  Nothing -> s {streamKinds = V.empty, streamStarts = V.empty, streamEnds = V.empty}
  Just c ->
    let keep = V.findIndices (\kind -> fromIntegral ((kind `shiftR` 24) .&. 0x7F) == c) (streamKinds s)
     in s
          { streamKinds = V.backpermute (streamKinds s) keep
          , streamStarts = V.backpermute (streamStarts s) keep
          , streamEnds = V.backpermute (streamEnds s) keep
          }

{-# LANGUAGE BangPatterns #-}
-- | A file's tokens as the parser and the tree builder read them: a stream addressed by index, held
-- as a few flat unboxed arrays over the one source text, so that a token costs eight bytes and not
-- the several words of a record, a copy of its text and a position. Callers ask for a token's type,
-- text, span, channel or position by index and are never shown the storage; the `Token` record
-- remains as a view for code that wants one whole token.
--
-- The layout is data-oriented. Per token: a word that holds its type (interned in a table of names
-- that every token of the stream shares), its channel and its length, and the offset where it
-- starts. Its text is a slice of the source shared with every other token, found from the offsets,
-- and its line and column are found from a table of where each line starts, when asked. A token
-- whose text is not the source between its offsets, or whose position is not the one its offset
-- gives, as a token a layout rule makes up can be, is kept whole in a side vector and its word says
-- so, which is also what a token longer than sixty-five thousand characters is, or one of a stream
-- with more than four thousand types or eight channels; no token is changed by being held here.
-- ref:dec/data-oriented-tree ref:dec/parser-memory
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

-- | The tokens of a file: the arrays are the type, channel and length word and the start of each
-- token, and the vector holds the tokens that are not their offsets' slice, which their word and
-- start point at.
data TokenStream = TokenStream
  { streamSource :: !SourceSlices
  , streamLines :: !(V.Vector Word32)
  , streamKinds :: !(V.Vector Word32)
  , streamStarts :: !(V.Vector Word32)
  , streamWhole :: !(BV.Vector Token)
  , streamTypes :: !(BV.Vector Name)
  , streamChannels :: !(BV.Vector Name)
  , streamFixed :: !(BV.Vector (Maybe Text))
  -- ^ For each type, the one text every token of it has, where there is one, which is then shared
  -- by those tokens rather than cut again for each: the punctuation and keywords of a file.
  }

-- | A token word: bit 31 says the token is kept whole, bits 28 to 30 are its channel, bits 16 to 27
-- its type and bits 0 to 15 its length in characters. A token kept whole has the whole bit alone.
wholeBit :: Int
wholeBit = 31

-- | How many types, channels and characters of length a token word holds.
typeLimit, channelLimit, lengthLimit :: Int
typeLimit = 1 `shiftL` 12
channelLimit = 1 `shiftL` 3
lengthLimit = 1 `shiftL` 16

kindOf :: Int -> Int -> Int -> Word32
kindOf channel ty len = fromIntegral (channel `shiftL` 28 .|. ty `shiftL` 16 .|. len)

typeIndexOf :: Word32 -> Int
typeIndexOf kind = fromIntegral ((kind `shiftR` 16) .&. 0xFFF)

channelIndexOf :: Word32 -> Int
channelIndexOf kind = fromIntegral ((kind `shiftR` 28) .&. 7)

lengthOf :: Word32 -> Int
lengthOf kind = fromIntegral (kind .&. 0xFFFF)

wholeKind :: Word32
wholeKind = 1 `shiftL` wholeBit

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
streamOfTokens source toks = TokenStream slices lines' kinds starts (BV.fromList [tv BV.! i | i <- [0 .. n - 1], not (derived V.! i)]) typeTable channelTable fixed
  where
    slices = sourceSlices source
    lines' = lineStarts source
    sourceLength = T.length source
    tv = BV.fromList toks
    n = BV.length tv
    (typeV, typeTable) = internAll tokenType tv
    (channelV, channelTable) = internAll tokenChannel tv
    -- A stream with more types or channels than a token word holds keeps every token whole.
    fits = BV.length typeTable <= typeLimit && BV.length channelTable <= channelLimit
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
    derived = V.generate n (\i -> fits && derivable (tv BV.! i) (typeV V.! i))
    -- Where a token kept whole is among those kept whole, for the start word to point at.
    ordinal = V.prescanl' (\count flag -> if flag then count else count + 1) (0 :: Word32) derived
    kinds = V.generate n (\i -> if derived V.! i then kindOf (channelV V.! i) (typeV V.! i) (tokenEnd (tv BV.! i) - tokenStart (tv BV.! i)) else wholeKind)
    starts = V.generate n (\i -> if derived V.! i then fromIntegral (tokenStart (tv BV.! i)) else ordinal V.! i)
    derivable t ty =
      tokenStart t >= 0
        && tokenEnd t >= tokenStart t
        && tokenEnd t - tokenStart t < lengthLimit
        && tokenEnd t <= sourceLength
        && (fixed BV.! ty == Just (tokenText t) || tokenText t == sliceSource slices (tokenStart t) (tokenEnd t))
        && tokenPosition t == positionIn lines' (tokenStart t)

-- | The stream of tokens that have no source to be slices of: every token is kept whole.
streamOfVector :: BV.Vector Token -> TokenStream
streamOfVector toks = TokenStream (sourceSlices T.empty) (V.singleton 0) kinds starts toks typeTable channelTable (BV.map (const Nothing) typeTable)
  where
    n = BV.length toks
    (_, typeTable) = internAll tokenType toks
    (_, channelTable) = internAll tokenChannel toks
    kinds = V.replicate n wholeKind
    starts = V.generate n fromIntegral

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
tokenTypeAt s i = case wholeAt s i (kindAt s i) of
  Just t -> tokenType t
  Nothing -> streamTypes s BV.! typeIndexOf (kindAt s i)

-- | The channel of the token at an index.
tokenChannelAt :: TokenStream -> Int -> Name
tokenChannelAt s i = case wholeAt s i (kindAt s i) of
  Just t -> tokenChannel t
  Nothing -> streamChannels s BV.! channelIndexOf (kindAt s i)

-- | Where the token at an index starts, as a character offset.
tokenStartAt :: TokenStream -> Int -> Int
tokenStartAt s i = case wholeAt s i (kindAt s i) of
  Just t -> tokenStart t
  Nothing -> fromIntegral (V.unsafeIndex (streamStarts s) i)

-- | Where the token at an index ends, as a character offset.
tokenEndAt :: TokenStream -> Int -> Int
tokenEndAt s i = case wholeAt s i (kindAt s i) of
  Just t -> tokenEnd t
  Nothing -> fromIntegral (V.unsafeIndex (streamStarts s) i) + lengthOf (kindAt s i)

-- | Where the token at an index starts and ends.
tokenSpanAt :: TokenStream -> Int -> (Int, Int)
tokenSpanAt s i = (tokenStartAt s i, tokenEndAt s i)

-- | The text of the token at an index: a slice of the source, not a copy, unless the token is one
-- whose text the source does not hold.
tokenTextAt :: TokenStream -> Int -> Text
tokenTextAt s i = case wholeAt s i (kindAt s i) of
  Just t -> tokenText t
  Nothing -> case streamFixed s BV.! typeIndexOf (kindAt s i) of
    Just text -> text
    Nothing -> let start = fromIntegral (V.unsafeIndex (streamStarts s) i) in sliceSource (streamSource s) start (start + lengthOf (kindAt s i))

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
        end = start + lengthOf (kindAt s i)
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
    }

-- | The stream with the tokens from the first index up to the second replaced by one token, kept
-- whole.
spliceIntoStream :: Int -> Int -> Token -> TokenStream -> TokenStream
spliceIntoStream from to tok s =
  s
    { streamKinds = V.take from (streamKinds s) <> V.singleton wholeKind <> V.drop to (streamKinds s)
    , streamStarts = V.take from (streamStarts s) <> V.singleton (fromIntegral (BV.length (streamWhole s))) <> V.drop to (streamStarts s)
    , streamWhole = BV.snoc (streamWhole s) tok
    }

-- | The given number of tokens from an index.
sliceStream :: Int -> Int -> TokenStream -> TokenStream
sliceStream from len s =
  s
    { streamKinds = V.slice from len (streamKinds s)
    , streamStarts = V.slice from len (streamStarts s)
    }

-- | The tokens not on a channel, in order: the hidden tokens of a file are those off its default
-- channel.
streamOffChannel :: Name -> TokenStream -> TokenStream
streamOffChannel channel s = case BV.elemIndex channel (streamChannels s) of
  Nothing | not (anyWhole s) -> s
  _ -> keeping (\i -> not (onChannel s channel i)) s

-- | The tokens on a channel, in order: the visible tokens of a file are those on its default
-- channel.
streamOnChannel :: Name -> TokenStream -> TokenStream
streamOnChannel channel s = keeping (onChannel s channel) s

-- | Whether the token at an index is on a channel: by the channel's number for a token held in
-- the arrays and by its name for one kept whole.
onChannel :: TokenStream -> Name -> Int -> Bool
onChannel s channel i
  | testBit kind wholeBit = tokenChannel (streamWhole s BV.! fromIntegral (V.unsafeIndex (streamStarts s) i)) == channel
  | otherwise = streamChannels s BV.! channelIndexOf kind == channel
  where
    kind = kindAt s i

anyWhole :: TokenStream -> Bool
anyWhole s = not (BV.null (streamWhole s))

-- | The stream of the tokens at the indices that pass a test, in order.
keeping :: (Int -> Bool) -> TokenStream -> TokenStream
keeping test s =
  let keep = V.filter test (V.enumFromN 0 (streamLength s))
   in s
        { streamKinds = V.backpermute (streamKinds s) keep
        , streamStarts = V.backpermute (streamStarts s) keep
        }

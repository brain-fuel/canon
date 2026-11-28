{-# LANGUAGE BangPatterns #-}

-- | The storage of one file's tree, which only the IR modules import. It is representation: the
-- meaning of a tree is the full, uncollapsed lossless grammar tree that "Canon.IR.Tree" shows, and
-- nothing here is visible through that module's operations. ref:dec/data-oriented-tree
--
-- A file's tree is a few flat unboxed arrays, after Andrew Kelley's Zig compiler and Mike Acton's
-- data-oriented design. Nodes are numbered in pre-order. Two words are kept for every stored node:
-- its kind word and where its subtree ends. The first child of node i is i+1 and its next sibling
-- is the end of i, so no node holds a child or a pointer. A kind word of a rule is the id of a
-- chain, the run of single-child rules that grammars make of every expression level, kept once in a
-- table; a kind word of a token is the token's index. A token has three words in arrays of its own:
-- where its text starts in the file's bytes, how long it is, and its type with its role. The bytes
-- between one token's end and the next one's start are the next token's leading trivia, so trivia
-- are not stored. What few nodes have beside that, labels and a unit or an error message, sits in
-- sorted side tables found by node index, and a flag in the kind word says whether to look.
--
-- A tree is built in two steps that both write mutable arrays in 'ST': a flat, uncollapsed form,
-- written by the one pass over the parser's events (or over a view), and the stored form, which one
-- more pass writes from it, collapsing the chains and placing the unit tags the flat form's edits
-- name. Then the arrays are frozen.
module Canon.IR.Layout
  ( -- * Model types
    Role (..)
  , TriviaKind (..)
  , Trivia (..)
  , Unit (..)
  , splitTrivia
  , errorKindName

    -- * The stored tree
  , Layout (..)
  , Aux (..)
  , leafFlag
  , extrasFlag
  , isLeafWord
  , hasExtrasWord
  , payloadOf
  , roleOf
  , typeOf
  , packType
  , lookupExtra

    -- * Growable arrays and interning
  , Grow
  , newGrow
  , pushGrow
  , sizeGrow
  , readGrow
  , writeGrow
  , freezeGrow
  , sliceGrow
  , Interner
  , newInterner
  , intern
  , internerTable

    -- * The flat form and its stored form
  , FB (..)
  , Flat (..)
  , H (..)
  , Edits (..)
  , noEdits
  , newFB
  , openBranch
  , openError
  , closeNode
  , leafNode
  , nextLeaf
  , pushToken
  , finishFlat
  , flatKids
  , isLeafAt
  , emitFlat
  , rootKindId
  , unitKindId
  ) where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST)
import Data.Bits (complement, shiftL, shiftR, (.&.), (.|.))
import Data.Char (isSpace)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef, writeSTRef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as BV
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32)

-- | What a leaf is to the semantic form: ordinary code, a name the grammar treats as an identifier,
-- a comment, or a hidden-channel token that is not a comment, such as a pragma or a preprocessor
-- directive, which changes what the program means and so stays in the form. ref:dec/ir-hash-encoding
data Role = Code | Identifier | Comment | Directive
  deriving (Eq, Ord, Show)

-- | Whether skipped source is whitespace or something else the lexer discarded, which is a comment
-- unless the language skips other text.
data TriviaKind = Whitespace | Skipped
  deriving (Eq, Ord, Show)

-- | A run of source bytes the parser did not read. A gap is cut into its leading whitespace, its
-- core from the first to the last non-whitespace character, and its trailing whitespace, so a
-- comment that holds spaces stays one piece.
data Trivia = Trivia
  { triviaKind :: !TriviaKind
  , triviaText :: {-# UNPACK #-} !Text
  }
  deriving (Eq, Show)

-- | What the extraction labels say a node is: the unit kind, such as function, and the unit's name,
-- so that the matcher can pair units and the hash can replace the name. ref:dec/lossless-green-tree
data Unit = Unit
  { unitKind :: !Text
  , unitName :: !Text
  }
  deriving (Eq, Ord, Show)

-- | Cuts a gap into its leading whitespace, its core and its trailing whitespace.
splitTrivia :: Text -> [Trivia]
splitTrivia gap
  | T.null gap = []
  | T.null core = [Trivia Whitespace gap]
  | otherwise = [Trivia Whitespace leading | not (T.null leading)] ++ [Trivia Skipped core] ++ [Trivia Whitespace trailing | not (T.null trailing)]
  where
    (leading, afterLeading) = T.span isSpace gap
    core = T.dropWhileEnd isSpace afterLeading
    trailing = T.drop (T.length core) afterLeading

-- | The kind an error node has, which the parser's recovery names its error rule.
errorKindName :: Text
errorKindName = "<error>"

-- | Reserved kind ids: the wrapper the builder puts around a file with several top-level nodes, and
-- the wrapper of a unit that spans several siblings. An error node's kind is the one its name
-- interns to like any other, and what makes it an error is its message in the side table.
rootKindId, unitKindId :: Word32
rootKindId = 0
unitKindId = 1

-- | What a node holds beside its kind and children in the cold tables: a unit, or an error's message.
data Aux
  = AUnit !Word32 !Text
  | AMessage !Text
  deriving (Eq, Show)

-- | The arrays of one file's tree. See the module header for what each holds. Node arrays are
-- indexed by the stored node's number, token arrays by the token's number, which the kind word of
-- a token holds.
data Layout = Layout
  { lySource :: !Text
  -- ^ The file's text, which tokens are slices of.
  , lyKind :: !(U.Vector Word32)
  -- ^ A rule's chain id or a token's index, with the flags.
  , lyEnd :: !(U.Vector Word32)
  -- ^ Where the node's subtree ends: the number of the next sibling.
  , lyTokStart :: !(U.Vector Word32)
  -- ^ A token's text starts at this byte of the source.
  , lyTokLen :: !(U.Vector Word32)
  -- ^ A token's text is this many bytes.
  , lyTokTy :: !(U.Vector Word32)
  -- ^ A token's type id, shifted left by two, with its role.
  , lyExtraKey :: !(U.Vector Word32)
  -- ^ The stored nodes that have labels, a unit or a message, ascending.
  , lyExtraLabels :: !(U.Vector Word32)
  -- ^ The label set of each of those, 0 for none.
  , lyExtraAux :: !(U.Vector Word32)
  -- ^ The unit or message of each of those, 0 for none, else one more than an index into 'lyAux'.
  , lyChainOff :: !(U.Vector Word32)
  -- ^ Where each chain's kinds start in 'lyChainKinds', and one past the last.
  , lyChainKinds :: !(U.Vector Word32)
  -- ^ The kind ids of every chain, outermost first.
  , lyKindNames :: !(BV.Vector Text)
  -- ^ The text of each kind id.
  , lyTypeNames :: !(BV.Vector Text)
  -- ^ The text of each token type id.
  , lyNames :: !(BV.Vector Text)
  -- ^ The text of each label and unit-kind id.
  , lyLabelSets :: !(BV.Vector (U.Vector Word32))
  -- ^ Each distinct list of labels; the first is the empty list.
  , lyAux :: !(BV.Vector Aux)
  -- ^ The units and messages.
  , lyTriviaKey :: !(U.Vector Word32)
  -- ^ The tokens whose trivia is not what cutting the gap gives, ascending: a tree made from a view
  -- may hold any trivia, and a parsed one never does.
  , lyTriviaVal :: !(BV.Vector [Trivia])
  }

-- | The bit that marks a kind word as a token's.
leafFlag :: Word32
leafFlag = 0x80000000

-- | The bit that marks a node as having an entry in the side tables.
extrasFlag :: Word32
extrasFlag = 0x40000000

isLeafWord :: Word32 -> Bool
isLeafWord w = w .&. leafFlag /= 0
{-# INLINE isLeafWord #-}

hasExtrasWord :: Word32 -> Bool
hasExtrasWord w = w .&. extrasFlag /= 0
{-# INLINE hasExtrasWord #-}

-- | The chain id or token index a kind word holds.
payloadOf :: Word32 -> Int
payloadOf w = fromIntegral (w .&. complement (leafFlag .|. extrasFlag))
{-# INLINE payloadOf #-}

-- | The role in a token's type word.
roleOf :: Word32 -> Role
roleOf w = case w .&. 3 of
  0 -> Code
  1 -> Identifier
  2 -> Comment
  _ -> Directive
{-# INLINE roleOf #-}

-- | The type id in a token's type word.
typeOf :: Word32 -> Int
typeOf w = fromIntegral (w `shiftR` 2)
{-# INLINE typeOf #-}

-- | A token's type word from its type id and role.
packType :: Int -> Role -> Word32
packType ty role = (fromIntegral ty `shiftL` 2) .|. case role of
  Code -> 0
  Identifier -> 1
  Comment -> 2
  Directive -> 3

-- | The side-table entry of a stored node: its label set and its aux, or none.
lookupExtra :: Layout -> Int -> Maybe (Word32, Word32)
lookupExtra ly node = go 0 (U.length keys)
  where
    keys = lyExtraKey ly
    target = fromIntegral node :: Word32
    go !lo !hi
      | lo >= hi = Nothing
      | otherwise =
          let mid = (lo + hi) `div` 2
              k = U.unsafeIndex keys mid
           in if k == target
                then Just (U.unsafeIndex (lyExtraLabels ly) mid, U.unsafeIndex (lyExtraAux ly) mid)
                else if k < target then go (mid + 1) hi else go lo mid

-- A growable unboxed array: capacity doubles by a half when it is full.
data Grow s a = Grow !(STRef s (UMV.MVector s a)) !(UMV.MVector s Int)

newGrow :: UMV.Unbox a => Int -> ST s (Grow s a)
newGrow capacity = do
  v <- UMV.new (max 16 capacity)
  ref <- newSTRef v
  n <- UMV.replicate 1 0
  pure (Grow ref n)

-- | Appends and returns the index the value has.
pushGrow :: UMV.Unbox a => Grow s a -> a -> ST s Int
pushGrow (Grow ref n) x = do
  i <- UMV.unsafeRead n 0
  v <- readSTRef ref
  v' <-
    if i < UMV.length v
      then pure v
      else do
        grown <- UMV.grow v (UMV.length v `div` 2 + 16)
        writeSTRef ref grown
        pure grown
  UMV.unsafeWrite v' i x
  UMV.unsafeWrite n 0 (i + 1)
  pure i

sizeGrow :: Grow s a -> ST s Int
sizeGrow (Grow _ n) = UMV.unsafeRead n 0

readGrow :: UMV.Unbox a => Grow s a -> Int -> ST s a
readGrow (Grow ref _) i = do
  v <- readSTRef ref
  UMV.unsafeRead v i

writeGrow :: UMV.Unbox a => Grow s a -> Int -> a -> ST s ()
writeGrow (Grow ref _) i x = do
  v <- readSTRef ref
  UMV.unsafeWrite v i x

-- | The array at its exact size, copied so that the spare capacity is freed.
freezeGrow :: UMV.Unbox a => Grow s a -> ST s (U.Vector a)
freezeGrow (Grow ref n) = do
  len <- UMV.unsafeRead n 0
  v <- readSTRef ref
  U.freeze (UMV.slice 0 len v)

-- | The array as it is, without its spare capacity and without a copy, for an array that is
-- written no more. Its capacity is held with it, which is little where the size was known.
sliceGrow :: UMV.Unbox a => Grow s a -> ST s (U.Vector a)
sliceGrow (Grow ref n) = do
  len <- UMV.unsafeRead n 0
  v <- readSTRef ref
  U.unsafeFreeze (UMV.slice 0 len v)

-- An interner assigns each distinct text a number, in order of first sight.
data Interner s = Interner !(STRef s (Map.Map Text Word32)) !(STRef s [Text]) !(UMV.MVector s Int)

-- | An interner whose first ids are taken by given texts; those in the second list are found by
-- their text as well, the others are only reserved.
newInterner :: [Text] -> [Text] -> ST s (Interner s)
newInterner reserved findable = do
  m <- newSTRef (Map.fromList [(t, i) | (i, t) <- zip [0 ..] reserved, t `elem` findable])
  l <- newSTRef (reverse reserved)
  n <- UMV.replicate 1 (length reserved)
  pure (Interner m l n)

intern :: Interner s -> Text -> ST s Word32
intern (Interner m l n) text = do
  table <- readSTRef m
  case Map.lookup text table of
    Just i -> pure i
    Nothing -> do
      i <- UMV.unsafeRead n 0
      let !w = fromIntegral i
      writeSTRef m (Map.insert text w table)
      modifySTRef' l (text :)
      UMV.unsafeWrite n 0 (i + 1)
      pure w

internerTable :: Interner s -> ST s (BV.Vector Text)
internerTable (Interner _ l _) = BV.fromList . reverse <$> readSTRef l

-- | The flat form under construction: every node of the uncollapsed tree in pre-order, with the
-- tokens written as they are known. The builder holds it only while the stored form is written.
data FB s = FB
  { fbKind :: !(Grow s Word32)
  , fbEnd :: !(Grow s Word32)
  , fbLeafLo :: !(Grow s Word32)
  , fbLabels :: !(STRef s (IntMap.IntMap [Word32]))
  , fbMessages :: !(STRef s (IntMap.IntMap Text))
  , fbKinds :: !(Interner s)
  , fbTypes :: !(Interner s)
  , fbNames :: !(Interner s)
  , fbTokStart :: !(Grow s Word32)
  , fbTokLen :: !(Grow s Word32)
  , fbTokTy :: !(Grow s Word32)
  , fbTrivia :: !(STRef s [(Int, [Trivia])])
  , fbNextLeaf :: !(UMV.MVector s Int)
  }

-- | A flat builder with room for this many nodes and tokens.
newFB :: Int -> Int -> ST s (FB s)
newFB nodes tokens = do
  kind <- newGrow nodes
  end <- newGrow nodes
  lo <- newGrow (nodes + 1)
  labels <- newSTRef IntMap.empty
  messages <- newSTRef IntMap.empty
  kinds <- newInterner ["root", "unit"] ["root", "unit"]
  types <- newInterner [] []
  names <- newInterner [] []
  ts <- newGrow tokens
  tl <- newGrow tokens
  tt <- newGrow tokens
  triv <- newSTRef []
  next <- UMV.replicate 1 0
  pure (FB kind end lo labels messages kinds types names ts tl tt triv next)

-- | Opens a rule node of a kind id and labels, returning its number; 'closeNode' ends it.
openBranch :: FB s -> Word32 -> [Word32] -> ST s Int
openBranch fb kind labels = do
  i <- pushGrow (fbKind fb) kind
  _ <- pushGrow (fbEnd fb) 0
  leaf <- UMV.unsafeRead (fbNextLeaf fb) 0
  _ <- pushGrow (fbLeafLo fb) (fromIntegral leaf)
  when (not (null labels)) (modifySTRef' (fbLabels fb) (IntMap.insert i labels))
  pure i

-- | Opens an error node with its message and labels.
openError :: FB s -> Text -> [Word32] -> ST s Int
openError fb message labels = do
  kind <- intern (fbKinds fb) errorKindName
  i <- openBranch fb kind labels
  modifySTRef' (fbMessages fb) (IntMap.insert i message)
  pure i

-- | Ends a node: its subtree ends at the next node to be written.
closeNode :: FB s -> Int -> ST s ()
closeNode fb i = do
  n <- sizeGrow (fbKind fb)
  writeGrow (fbEnd fb) i (fromIntegral n)

-- | Writes a token node for the token with this index, with labels.
leafNode :: FB s -> Int -> [Word32] -> ST s ()
leafNode fb token labels = do
  i <- pushGrow (fbKind fb) (leafFlag .|. fromIntegral token)
  _ <- pushGrow (fbEnd fb) (fromIntegral (i + 1))
  leaf <- UMV.unsafeRead (fbNextLeaf fb) 0
  _ <- pushGrow (fbLeafLo fb) (fromIntegral leaf)
  UMV.unsafeWrite (fbNextLeaf fb) 0 (leaf + 1)
  when (not (null labels)) (modifySTRef' (fbLabels fb) (IntMap.insert i labels))

-- | The number of token nodes written so far, which is the index of the next one when tokens are
-- written in source order beforehand.
nextLeaf :: FB s -> ST s Int
nextLeaf fb = UMV.unsafeRead (fbNextLeaf fb) 0

-- | Appends a token: where its text starts, how long it is, its type id and its role. A token's
-- trivia is the gap before its start, cut canonically, unless an explicit list is given.
pushToken :: FB s -> Int -> Int -> Word32 -> Role -> Maybe [Trivia] -> ST s Int
pushToken fb start len ty role explicit = do
  _ <- pushGrow (fbTokStart fb) (fromIntegral start)
  _ <- pushGrow (fbTokLen fb) (fromIntegral len)
  t <- pushGrow (fbTokTy fb) (packType (fromIntegral ty) role)
  forM_ explicit (\ts -> modifySTRef' (fbTrivia fb) ((t, ts) :))
  pure t

-- | The flat form frozen: the stored form is written from it.
data Flat = Flat
  { fKind :: !(U.Vector Word32)
  , fEnd :: !(U.Vector Word32)
  , fLeafLo :: !(U.Vector Word32)
  , fLabels :: !(IntMap.IntMap [Word32])
  , fMessages :: !(IntMap.IntMap Text)
  , fKinds :: !(BV.Vector Text)
  , fTypes :: !(BV.Vector Text)
  , fNames :: !(BV.Vector Text)
  , fTokStart :: !(U.Vector Word32)
  , fTokLen :: !(U.Vector Word32)
  , fTokTy :: !(U.Vector Word32)
  , fTrivia :: ![(Int, [Trivia])]
  , fSource :: !Text
  }

-- | Freezes a flat builder over the source its tokens are slices of.
finishFlat :: FB s -> Text -> ST s Flat
finishFlat fb source = do
  n <- sizeGrow (fbKind fb)
  leaves <- UMV.unsafeRead (fbNextLeaf fb) 0
  _ <- pushGrow (fbLeafLo fb) (fromIntegral leaves)
  kind <- sliceGrow (fbKind fb)
  end <- sliceGrow (fbEnd fb)
  lo <- sliceGrow (fbLeafLo fb)
  labels <- readSTRef (fbLabels fb)
  messages <- readSTRef (fbMessages fb)
  kinds <- internerTable (fbKinds fb)
  types <- internerTable (fbTypes fb)
  names <- internerTable (fbNames fb)
  ts <- sliceGrow (fbTokStart fb)
  tl <- sliceGrow (fbTokLen fb)
  tt <- sliceGrow (fbTokTy fb)
  triv <- readSTRef (fbTrivia fb)
  n `seq` pure (Flat kind end lo labels messages kinds types names ts tl tt (reverse triv) source)

-- | A node of the flat form, or of a wrapper the tagging made.
data H = HN !Int | HW !Int
  deriving (Eq, Show)

-- | What tagging changes: units set on nodes, children lists that differ from the flat form's, and
-- wrappers, which are unit nodes over a run of siblings, by number.
data Edits = Edits
  { editTags :: !(IntMap.IntMap Aux)
  , editKids :: !(IntMap.IntMap [H])
  , editWraps :: !(IntMap.IntMap (Aux, [H]))
  }

noEdits :: Edits
noEdits = Edits IntMap.empty IntMap.empty IntMap.empty

-- | The children of a flat node, read off the ends.
flatKids :: Flat -> Int -> [H]
flatKids fl i = go (i + 1)
  where
    stop = fromIntegral (U.unsafeIndex (fEnd fl) i) :: Int
    go j
      | j >= stop = []
      | otherwise = HN j : go (fromIntegral (U.unsafeIndex (fEnd fl) j))

isLeafAt :: Flat -> Int -> Bool
isLeafAt fl i = isLeafWord (U.unsafeIndex (fKind fl) i)

-- The stored form under construction.
data Out s = Out
  { oKind :: !(Grow s Word32)
  , oEnd :: !(Grow s Word32)
  , oKey :: !(Grow s Word32)
  , oLabels :: !(Grow s Word32)
  , oAux :: !(Grow s Word32)
  , oChains :: !(STRef s (Map.Map [Word32] Word32, [[Word32]], Word32))
  , oSets :: !(STRef s (Map.Map [Word32] Word32, [[Word32]], Word32))
  , oAuxList :: !(STRef s ([Aux], Word32))
  }

-- | Writes the stored form of a flat tree with the edits and returns the layout. Single-child
-- chains of rules without labels, a unit or an error collapse into the one node that starts them;
-- the children of the last rule of a chain are the node's children.
emitFlat :: Flat -> Edits -> H -> ST s Layout
emitFlat fl edits top = do
  let nodes = U.length (fKind fl) + IntMap.size (editWraps edits)
  out <-
    Out
      <$> newGrow (nodes `div` 2)
      <*> newGrow (nodes `div` 2)
      <*> newGrow 64
      <*> newGrow 64
      <*> newGrow 64
      <*> newSTRef (Map.empty, [], 0)
      <*> newSTRef (Map.singleton [] 0, [[]], 1)
      <*> newSTRef ([], 0)
  emit out top
  kind <- freezeGrow (oKind out)
  end <- freezeGrow (oEnd out)
  keys <- freezeGrow (oKey out)
  labels <- freezeGrow (oLabels out)
  aux <- freezeGrow (oAux out)
  (_, chains, _) <- readSTRef (oChains out)
  (_, sets, _) <- readSTRef (oSets out)
  (auxes, _) <- readSTRef (oAuxList out)
  let chainList = reverse chains
      offsets = U.fromList (scanl (+) 0 (map (fromIntegral . length) chainList))
      triviaList = [(k, ts) | (k, ts) <- fTrivia fl, k >= 0]
  pure
    Layout
      { lySource = fSource fl
      , lyKind = kind
      , lyEnd = end
      , lyTokStart = fTokStart fl
      , lyTokLen = fTokLen fl
      , lyTokTy = fTokTy fl
      , lyExtraKey = keys
      , lyExtraLabels = labels
      , lyExtraAux = aux
      , lyChainOff = offsets
      , lyChainKinds = U.fromList (concat chainList)
      , lyKindNames = fKinds fl
      , lyTypeNames = fTypes fl
      , lyNames = fNames fl
      , lyLabelSets = BV.fromList (map U.fromList (reverse sets))
      , lyAux = BV.fromList (reverse auxes)
      , lyTriviaKey = U.fromList (map (fromIntegral . fst) triviaList)
      , lyTriviaVal = BV.fromList (map snd triviaList)
      }
  where
    kidsOf h = case h of
      HN i -> maybe (flatKids fl i) id (IntMap.lookup i (editKids edits))
      HW w -> maybe [] snd (IntMap.lookup w (editWraps edits))
    kindOf h = case h of
      HN i -> U.unsafeIndex (fKind fl) i
      HW _ -> unitKindId
    labelsOf h = case h of
      HN i -> IntMap.findWithDefault [] i (fLabels fl)
      HW _ -> []
    messageOf h = case h of
      HN i -> IntMap.lookup i (fMessages fl)
      HW _ -> Nothing
    isErrorH h = maybe False (const True) (messageOf h)
    auxOf h = case h of
      HN i -> case IntMap.lookup i (fMessages fl) of
        Just m -> Just (AMessage m)
        Nothing -> IntMap.lookup i (editTags edits)
      HW w -> fst <$> IntMap.lookup w (editWraps edits)
    isLeafH h = case h of
      HN i -> isLeafAt fl i
      HW _ -> False
    -- A rule may join the chain above it when nothing else is said of it.
    joins h = not (isLeafH h) && not (isErrorH h) && null (labelsOf h) && maybe True (const False) (auxOf h)
    emit out h
      | HN i <- h, isLeafAt fl i = do
          let w = U.unsafeIndex (fKind fl) i
              ls = labelsOf h
          p <- pushGrow (oKind out) (if null ls then w else w .|. extrasFlag)
          _ <- pushGrow (oEnd out) (fromIntegral (p + 1))
          when (not (null ls)) (addExtra out p ls Nothing)
      | otherwise = do
          let (ks, cur) = chainFrom h
              ls = labelsOf h
              aux = auxOf h
              extras = not (null ls) || maybe False (const True) aux
          chain <- internChain out ks
          p <- pushGrow (oKind out) (if extras then chain .|. extrasFlag else chain)
          _ <- pushGrow (oEnd out) 0
          when extras (addExtra out p ls aux)
          forM_ (kidsOf cur) (emit out)
          n <- sizeGrow (oKind out)
          writeGrow (oEnd out) p (fromIntegral n)
    chainFrom h
      | isErrorH h = ([kindOf h], h)
      | otherwise = go [kindOf h] h
      where
        go acc cur = case kidsOf cur of
          [c] | joins c -> go (kindOf c : acc) c
          _ -> (reverse acc, cur)
    addExtra out p ls aux = do
      _ <- pushGrow (oKey out) (fromIntegral p)
      set <- internSet out ls
      _ <- pushGrow (oLabels out) set
      a <- case aux of
        Nothing -> pure 0
        Just x -> do
          (xs, n) <- readSTRef (oAuxList out)
          writeSTRef (oAuxList out) (x : xs, n + 1)
          pure (n + 1)
      _ <- pushGrow (oAux out) a
      pure ()
    internChain out ks = do
      (m, l, n) <- readSTRef (oChains out)
      case Map.lookup ks m of
        Just c -> pure c
        Nothing -> do
          writeSTRef (oChains out) (Map.insert ks n m, ks : l, n + 1)
          pure n
    internSet out ls = do
      (m, l, n) <- readSTRef (oSets out)
      case Map.lookup ls m of
        Just c -> pure c
        Nothing -> do
          writeSTRef (oSets out) (Map.insert ls n m, ls : l, n + 1)
          pure n

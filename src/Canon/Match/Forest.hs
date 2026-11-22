{-# LANGUAGE BangPatterns #-}
-- | The matcher's view of the files of one side of a change, as questions about a tree. A forest is
-- every file of a revision under one root; a node is asked for its kind, its token, the unit it is, its
-- children, its parent, the unit that encloses it, its two hashes, and what lies under it. Nothing here
-- says how a forest is held: a caller never sees a position in an array, only a 'NodeId', which names a
-- node of the forest it was asked of and of no other, and a kind, a token or a unit name is an
-- identifier whose text is asked of the forest. 'fromRaws' is the one way in, so a builder that reads
-- another source can stand behind it. ref:DEC-matcher-forest
--
-- Layout. The two sides of a change are built together, so that a kind, a token and a unit name are one
-- number on both sides and two of them are equal when their numbers are. A node is a row of unboxed
-- columns, 49 bytes: its kind, its token and its unit (4 each), whether the token is a name (1), the
-- two hashes (8 each), the number of nodes under it, its height, its parent, its file and the unit
-- above it (4 each). What only a unit has, its kind, its name and the tag a caller gave it, is a row
-- of a table of units beside them (12 bytes a unit). A node's number is its place in pre-order, so its
-- children are the nodes that follow it, each next one after the last number inside the one before.
module Canon.Match.Forest
  ( Forest
  , NodeId
  , Kind
  , Token
  , UnitName
  , Piece
  , pieceOfRaw
  , pieceSize
  , pieceUnits
  , retagPiece
  , untagPiece
  , fromRaws
  , fromPieces
  , sameTable
  , root
  , nodes
  , nodesBackwards
  , size
  , bytesPerNode
  , kind
  , kindText
  , token
  , tokenText
  , emptyToken
  , leafKey
  , isName
  , unit
  , isUnit
  , unitKindText
  , unitNameText
  , plainUnitName
  , units
  , tag
  , semanticHash
  , shapeHash
  , subtreeSize
  , lastInside
  , height
  , parent
  , children
  , descendants
  , foldDescendantsM
  , ancestors
  , enclosingUnit
  , fileOf
  , isLeaf
  , foldPostOrder
  ) where

import Canon.Match.NodeId (NodeId (..), slot)
import Canon.Match.Tree (Address (..), Raw (..), hashText, mix, plainName, rawAddress, rawSize, shapeOf, tagBranch, tagLeaf, tagUnit, wordsOf)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST.Unsafe (unsafeIOToST)
import System.Mem (performMajorGC)
import Data.Bits (shiftL, (.|.))
import Control.Monad.ST (ST, runST)
import Data.Int (Int32)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef, writeSTRef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32, Word64, Word8)

-- | What sort of node it is, as a grammar names its rules. Two kinds of forests built together are
-- equal when their names are.
newtype Kind = Kind Word32
  deriving (Eq, Ord, Show)

-- | The text of a token, empty for a branch. Two tokens are equal when their text is.
newtype Token = Token Word32
  deriving (Eq, Ord, Show)

-- | The name a unit calls itself by, as it was written. Two names are equal when their text is.
newtype UnitName = UnitName Word32
  deriving (Eq, Ord, Show)

-- The texts of every kind, token and unit name of the two sides of a change, each once, and a hash of
-- them all that tells whether two forests were built together.
data Table = Table
  { tableTexts :: !(V.Vector Text)
  , tableStamp :: !Word64
  }

-- | The forest of a side's files. The columns are described in the module's header.
data Forest = Forest
  { fTable :: !Table
  , fKinds :: !(UV.Vector Word32)
  , fTokens :: !(UV.Vector Word32)
  , fUnitRows :: !(UV.Vector Word32)
  , fFlags :: !(UV.Vector Word8)
  , fSems :: !(UV.Vector Word64)
  , fShapes :: !(UV.Vector Word64)
  , fSizes :: !(UV.Vector Word32)
  , fHeights :: !(UV.Vector Word32)
  , fParents :: !(UV.Vector Word32)
  , fFiles :: !(UV.Vector Word32)
  , fEncls :: !(UV.Vector Word32)
  , fUnitKinds :: !(UV.Vector Word32)
  , fUnitNames :: !(UV.Vector Word32)
  , fUnitTags :: !(UV.Vector Int32)
  , fUnitNodes :: !(UV.Vector Word32)
  , fPaths :: !(V.Vector FilePath)
  }

-- The number that stands for no parent, no unit and no row.
none :: Word32
none = maxBound

-- | The bytes a node costs in its columns, the table of units and the shared texts apart.
bytesPerNode :: Int
bytesPerNode = 4 + 4 + 4 + 1 + 8 + 8 + 4 + 4 + 4 + 4 + 4

-- | Whether two forests were built together by 'fromRaws', which is when their kinds, tokens and
-- unit names can be compared.
sameTable :: Forest -> Forest -> Bool
sameTable a b = tableStamp (fTable a) == tableStamp (fTable b) && V.length (tableTexts (fTable a)) == V.length (tableTexts (fTable b))

-- | One file's rows, built as its tree is read, so that the raw tree is dropped at once and a commit
-- never holds the trees of its files beside their forests. The columns are those of a 'Forest' with
-- the file's nodes numbered from zero in pre-order, a table of the texts of its own, and a row for
-- each unit with the tag a caller gave it and its address; 'fromPieces' puts the pieces of a side
-- under one root in path order and shares one table of texts between the two sides, which is the
-- only place a node gets its number in a forest. ref:DEC-matcher-forest
data Piece = Piece
  { pTexts :: !(V.Vector Text)
  , pKinds :: !(UV.Vector Word32)
  , pTokens :: !(UV.Vector Word32)
  , pFlags :: !(UV.Vector Word8)
  , pSems :: !(UV.Vector Word64)
  , pShapes :: !(UV.Vector Word64)
  , pSizes :: !(UV.Vector Word32)
  , pUnitKinds :: !(UV.Vector Word32)
  , pUnitNames :: !(UV.Vector Word32)
  , pUnitTags :: !(UV.Vector Int32)
  , pUnitNodes :: !(UV.Vector Word32)
  , pUnitAddrs :: !(V.Vector Address)
  }
  deriving (Eq, Show)

-- | How many nodes a piece holds.
pieceSize :: Piece -> Int
pieceSize = UV.length . pKinds

-- | The units of a piece in pre-order: the tag a caller gave each, its kind, its name and its address.
pieceUnits :: Piece -> [(Int, Text, Text, Address)]
pieceUnits p =
  [ (fromIntegral (pUnitTags p UV.! i), pTexts p V.! toInt (pUnitKinds p UV.! i), pTexts p V.! toInt (pUnitNames p UV.! i), pUnitAddrs p V.! i)
  | i <- [0 .. UV.length (pUnitKinds p) - 1]
  ]

-- | The piece with the tags of its units replaced, one for each unit in pre-order.
retagPiece :: [Int] -> Piece -> Piece
retagPiece tags p = p {pUnitTags = UV.fromListN (UV.length (pUnitTags p)) (map fromIntegral tags)}

-- | The piece with no unit tagged.
untagPiece :: Piece -> Piece
untagPiece p = p {pUnitTags = UV.map (const (-1)) (pUnitTags p)}

-- | The forests of an old side's files and a new side's, in path order under one root each, so that
-- a match can cross files and the order the files were given in changes nothing. They share one
-- table of kinds, tokens and unit names. The hashes of every node are the hashes of the tree of
-- hashes that the raw tree makes, which a test compares node for node. ref:DEC-parser-memory
fromRaws :: [(FilePath, Raw)] -> [(FilePath, Raw)] -> (Forest, Forest)
fromRaws olds news = fromPieces [(path, pieceOfRaw False raw) | (path, raw) <- olds] [(path, pieceOfRaw False raw) | (path, raw) <- news]

-- The number of a text in a table, giving it the next number when it is new. The text is copied, so
-- that the table does not keep alive the source a slice of it was read from.
intern :: STRef s (Map.Map Text Word32) -> Text -> ST s Word32
intern table t = do
  known <- readSTRef table
  case Map.lookup t known of
    Just i -> pure i
    Nothing -> do
      let i = fromIntegral (Map.size known)
      modifySTRef' table (Map.insert (T.copy t) i)
      pure i

-- A unit's row, as it is gathered while the nodes are numbered.
data UnitRow = UnitRow !Word32 !Word32 !Int32 !Word32 !Address

-- What filling a node reports to its parent: its semantic and shape hashes and its size.
data R = R !Word64 !Word64 !Int

-- | The rows of one file's raw tree. Each text is numbered in the order the nodes first name it (a
-- node's kind, its token, then its unit's kind and name, in pre-order), so that putting pieces
-- together gives the numbers the whole forest would. A unit read from a green tree is addressed by
-- its semantic hash; one read from text has an address only when asked for, which costs a digest of
-- its text form for every unit.
pieceOfRaw :: Bool -> Raw -> Piece
pieceOfRaw withAddresses raw = runST $ do
  table <- newSTRef Map.empty
  kinds <- UMV.new total
  tokens <- UMV.new total
  flags <- UMV.new total
  sems <- UMV.new total
  shapes <- UMV.new total
  sizes <- UMV.new total
  unitList <- newSTRef []
  unitCount <- newSTRef (0 :: Int)
  let counts = Map.fromListWith (+) [(w, 1 :: Int) | w <- wordsOf raw]
      put n k t named sem shape sz = do
        UMV.write kinds n k
        UMV.write tokens n t
        UMV.write flags n (if named then 1 else 0)
        UMV.write sems n sem
        UMV.write shapes n shape
        UMV.write sizes n (fromIntegral (sz :: Int))
      fill n r = do
        let leaf = null (rawKids r)
        k <- intern table (rawKind r)
        t <- intern table (rawText r)
        case rawUnit r of
          Nothing -> pure ()
          Just (unitKind, unitName) -> do
            uk <- intern table unitKind
            un <- intern table unitName
            i <- readSTRef unitCount
            writeSTRef unitCount (i + 1)
            -- The address is evaluated and copied here, so that it holds nothing of the raw tree.
            let !address = case (T.null (rawAddr r), withAddresses) of
                  (False, _) -> let !a = T.copy (rawAddr r) in Semantic a
                  (True, True) -> case rawAddress r of
                    TextForm a -> let !a' = T.copy a in TextForm a'
                    Semantic a -> let !a' = T.copy a in Semantic a'
                  (True, False) -> TextForm T.empty
            modifySTRef' unitList (UnitRow uk un (fromIntegral (rawTag r)) (fromIntegral n) address :)
        let step (acc, m) kid = do
              R s _ sz <- fill m kid
              pure (s : acc, m + sz)
        (revSems, next) <- foldM step ([], n + 1) (rawKids r)
        let kidSems = reverse revSems
            sem
              | leaf = mix (mix tagLeaf (hashText (rawKind r))) (hashText (rawText r))
              | otherwise = foldl' mix (mix tagBranch (hashText (rawKind r))) kidSems
            semFinal = mix sem (maybe 0 (const tagUnit) (rawUnit r))
            shape = if leaf then sem else shapeOf counts r
            sz = next - n
        put n k t (rawWord r) semFinal shape sz
        pure (R semFinal shape sz)
  _ <- fill 0 raw
  collected <- reverse <$> readSTRef unitList
  count <- readSTRef unitCount
  final <- readSTRef table
  let !texts = V.fromListN (Map.size final) (map fst (sortOn snd (Map.toList final)))
      !unitKinds = UV.fromListN count [k | UnitRow k _ _ _ _ <- collected]
      !unitNames = UV.fromListN count [x | UnitRow _ x _ _ _ <- collected]
      !unitTags = UV.fromListN count [x | UnitRow _ _ x _ _ <- collected]
      !unitNodes = UV.fromListN count [x | UnitRow _ _ _ x _ <- collected]
      !unitAddrs = V.fromListN count [x | UnitRow _ _ _ _ x <- collected]
  pKinds' <- UV.unsafeFreeze kinds
  pTokens' <- UV.unsafeFreeze tokens
  pFlags' <- UV.unsafeFreeze flags
  pSems' <- UV.unsafeFreeze sems
  pShapes' <- UV.unsafeFreeze shapes
  pSizes' <- UV.unsafeFreeze sizes
  pure
    Piece
      { pTexts = texts
      , pKinds = pKinds'
      , pTokens = pTokens'
      , pFlags = pFlags'
      , pSems = pSems'
      , pShapes = pShapes'
      , pSizes = pSizes'
      , pUnitKinds = unitKinds
      , pUnitNames = unitNames
      , pUnitTags = unitTags
      , pUnitNodes = unitNodes
      , pUnitAddrs = unitAddrs
      }
  where
    total = rawSize raw

-- | The forests of an old side's pieces and a new side's, each in path order (pieces of one path in
-- the order given) under one root, sharing one table of texts. The numbers of the texts are those of
-- the first node that names them, the old side's files first.
fromPieces :: [(FilePath, Piece)] -> [(FilePath, Piece)] -> (Forest, Forest)
fromPieces olds news = runST $ do
  table <- newSTRef Map.empty
  _ <- intern table T.empty
  oldSide <- assemble table olds
  newSide <- assemble table news
  final <- readSTRef table
  let ordered = V.fromListN (Map.size final) (map fst (sortOn snd (Map.toList final)))
      !stamp = V.foldl' (\h t -> mix h (hashText t)) 0 ordered
      shared = Table ordered stamp
      !oldForest = oldSide shared
      !newForest = newSide shared
  pure (oldForest, newForest)

-- One side's columns, copied from its pieces and frozen, waiting for the table that the two sides
-- share. Each piece is read once, in order, and nothing of it is kept but its few unit rows, so a
-- caller that holds no other reference to the pieces lets each be collected as it is copied, and the
-- side never holds its pieces beside its columns.
assemble :: STRef s (Map.Map Text Word32) -> [(FilePath, Piece)] -> ST s (Table -> Forest)
assemble table files = do
  let (total, paths) = foldl' (\(!n, ps) (path, p) -> (n + pieceSize p, path : ps)) (1, []) sorted
  kinds <- UMV.new total
  tokens <- UMV.new total
  unitRows <- UMV.new total
  flags <- UMV.new total
  sems <- UMV.new total
  shapes <- UMV.new total
  sizes <- UMV.new total
  heights <- UMV.new total
  parents <- UMV.new total
  fileNos <- UMV.new total
  encls <- UMV.new total
  let copy (base, unitBase, fileNo, units, tallest) (_, piece) = do
        remap <- UV.fromListN (V.length (pTexts piece)) <$> mapM (intern table) (V.toList (pTexts piece))
        let n = pieceSize piece
        -- The pieces already copied are garbage, and their arrays are large objects that only a major
        -- collection frees, so one is asked for as often as a million nodes have been copied.
        when ((base + n) `div` 1000000 /= base `div` 1000000) (unsafeIOToST performMajorGC)
        -- What the piece does not hold, it is derived from the sizes: a node's parent is the nearest
        -- node before it whose subtree reaches it, its height one more than its tallest child's, and the
        -- unit it stands in the nearest unit it is or has above it.
        local <- UMV.new n
        high <- UMV.replicate n (1 :: Word32)
        unitAt <- UMV.replicate n none
        forM_ (zip [0 ..] (UV.toList (pUnitNodes piece))) $ \(row, node) -> UMV.write unitAt (toInt node) (row :: Word32)
        let climb stack i = case stack of
              ((_, end) : more) | end <= i -> climb more i
              _ -> stack
            walk _ i | i >= n = pure ()
            walk stack i = do
              let stack' = climb stack i
                  size' = UV.unsafeIndex (pSizes piece) i
              UMV.write local i (case stack' of ((top, _) : _) -> top; [] -> none)
              walk ((fromIntegral i, i + toInt size') : stack') (i + 1)
        walk [] 0
        forM_ [n - 1, n - 2 .. 1] $ \i -> do
          p <- UMV.read local i
          h <- UMV.read high i
          q <- UMV.read high (toInt p)
          when (h + 1 > q) (UMV.write high (toInt p) (h + 1))
        forM_ [0 .. n - 1] $ \i -> do
          let at' column = UV.unsafeIndex column i
          parentOf <- UMV.read local i
          row <- UMV.read unitAt i
          height' <- UMV.read high i
          nearest <- if row /= none then pure (fromIntegral (base + i)) else if parentOf == none then pure none else UMV.read encls (base + toInt parentOf)
          UMV.write kinds (base + i) (UV.unsafeIndex remap (toInt (at' (pKinds piece))))
          UMV.write tokens (base + i) (UV.unsafeIndex remap (toInt (at' (pTokens piece))))
          UMV.write unitRows (base + i) (if row == none then none else row + fromIntegral unitBase)
          UMV.write flags (base + i) (at' (pFlags piece))
          UMV.write sems (base + i) (at' (pSems piece))
          UMV.write shapes (base + i) (at' (pShapes piece))
          UMV.write sizes (base + i) (at' (pSizes piece))
          UMV.write heights (base + i) height'
          UMV.write parents (base + i) (if parentOf == none then 0 else parentOf + fromIntegral base)
          UMV.write fileNos (base + i) fileNo
          UMV.write encls (base + i) nearest
        top <- if n > 0 then UMV.read high 0 else pure 0
        let !rows =
              ( UV.map (UV.unsafeIndex remap . toInt) (pUnitKinds piece)
              , UV.map (UV.unsafeIndex remap . toInt) (pUnitNames piece)
              , pUnitTags piece
              , UV.map (+ fromIntegral base) (pUnitNodes piece)
              )
        pure (base + n, unitBase + UV.length (pUnitKinds piece), fileNo + 1, rows : units, max tallest top)
  (_, _, _, revUnits, tallest) <- foldM copy (1, 0, 1, [], 0) sorted
  rootKind <- intern table (T.pack "forest")
  rootToken <- intern table T.empty
  UMV.write kinds 0 rootKind
  UMV.write tokens 0 rootToken
  UMV.write unitRows 0 none
  UMV.write flags 0 0
  UMV.write sems 0 0
  UMV.write shapes 0 0
  UMV.write sizes 0 (fromIntegral total)
  UMV.write heights 0 (fromIntegral (1 + tallest))
  UMV.write parents 0 none
  UMV.write fileNos 0 0
  UMV.write encls 0 none
  let rows = reverse revUnits
      !unitKinds = UV.concat [k | (k, _, _, _) <- rows]
      !unitNames = UV.concat [x | (_, x, _, _) <- rows]
      !unitTags = UV.concat [x | (_, _, x, _) <- rows]
      !unitNodes = UV.concat [x | (_, _, _, x) <- rows]
  fKinds' <- UV.unsafeFreeze kinds
  fTokens' <- UV.unsafeFreeze tokens
  fUnitRows' <- UV.unsafeFreeze unitRows
  fFlags' <- UV.unsafeFreeze flags
  fSems' <- UV.unsafeFreeze sems
  fShapes' <- UV.unsafeFreeze shapes
  fSizes' <- UV.unsafeFreeze sizes
  fHeights' <- UV.unsafeFreeze heights
  fParents' <- UV.unsafeFreeze parents
  fFiles' <- UV.unsafeFreeze fileNos
  fEncls' <- UV.unsafeFreeze encls
  pure $ \shared ->
    Forest
      { fTable = shared
      , fKinds = fKinds'
      , fTokens = fTokens'
      , fUnitRows = fUnitRows'
      , fFlags = fFlags'
      , fSems = fSems'
      , fShapes = fShapes'
      , fSizes = fSizes'
      , fHeights = fHeights'
      , fParents = fParents'
      , fFiles = fFiles'
      , fEncls = fEncls'
      , fUnitKinds = unitKinds
      , fUnitNames = unitNames
      , fUnitTags = unitTags
      , fUnitNodes = unitNodes
      , fPaths = V.fromList (reverse paths)
      }
  where
    sorted = sortOn fst files

-- | The node above every file.
root :: NodeId
root = NodeId 0

-- | Every node, each before the nodes under it.
nodes :: Forest -> [NodeId]
nodes f = map NodeId [0 .. size f - 1]

-- | Every node but the root, the last first, read as it is asked for and never held whole.
nodesBackwards :: Forest -> [NodeId]
nodesBackwards f = map NodeId [size f - 1, size f - 2 .. 1]

-- | How many nodes the forest has.
size :: Forest -> Int
size = UV.length . fKinds

at :: UV.Unbox a => UV.Vector a -> NodeId -> a
at column n = column UV.! slot n

toInt :: Word32 -> Int
toInt = fromIntegral

optional :: Word32 -> Maybe NodeId
optional w = if w == none then Nothing else Just (NodeId (toInt w))

text :: Forest -> Word32 -> Text
text f i = tableTexts (fTable f) V.! toInt i

-- | The kind of a node.
kind :: Forest -> NodeId -> Kind
kind f = Kind . at (fKinds f)

-- | The name of a kind.
kindText :: Forest -> Kind -> Text
kindText f (Kind i) = text f i

-- | The token a node is, empty for a branch.
token :: Forest -> NodeId -> Token
token f = Token . at (fTokens f)

-- | The text of a token.
tokenText :: Forest -> Token -> Text
tokenText f (Token i) = text f i

-- | The token of no text, which every branch has.
emptyToken :: Token
emptyToken = Token 0

-- | A number that is the same for two nodes of forests built together exactly when their kinds and
-- their tokens are the same, for an index that needs a key and no more.
leafKey :: Forest -> NodeId -> Word64
leafKey f n = (fromIntegral (at (fKinds f) n) `shiftL` 32) .|. fromIntegral (at (fTokens f) n)

-- | Whether a node is a token that is a name a program may rename.
isName :: Forest -> NodeId -> Bool
isName f n = at (fFlags f) n == 1

-- The row of a node in the table of units, if it is a unit.
unitRow :: Forest -> NodeId -> Maybe Int
unitRow f n = let r = at (fUnitRows f) n in if r == none then Nothing else Just (toInt r)

-- | The unit a node is, with its kind and its name, if it is one.
unit :: Forest -> NodeId -> Maybe (Kind, UnitName)
unit f n = case unitRow f n of
  Nothing -> Nothing
  Just r -> let !k = Kind (fUnitKinds f UV.! r)
                !name = UnitName (fUnitNames f UV.! r)
             in Just (k, name)

-- | Whether a node is a unit.
isUnit :: Forest -> NodeId -> Bool
isUnit f n = at (fUnitRows f) n /= none

-- | The kind of the unit a node is, as the grammar labels it, empty for a node that is not one.
unitKindText :: Forest -> NodeId -> Text
unitKindText f n = maybe T.empty (kindText f . fst) (unit f n)

-- | The name of a unit.
unitNameText :: Forest -> UnitName -> Text
unitNameText f (UnitName i) = text f i

-- | The name a unit calls itself by as one identifier, with a qualifier, a slash arity and an ordinal
-- dropped, empty for a node that is not a unit or whose name is not one identifier.
plainUnitName :: Forest -> NodeId -> Text
plainUnitName f n = maybe T.empty (plainName . unitNameText f . snd) (unit f n)

-- | Every unit of the forest, in pre-order.
units :: Forest -> [NodeId]
units f = map (NodeId . toInt) (UV.toList (fUnitNodes f))

-- | The number a caller gave the unit when it built the forest, or minus one.
tag :: Forest -> NodeId -> Int
tag f n = maybe (-1) (\r -> fromIntegral (fUnitTags f UV.! r)) (unitRow f n)

-- | A hash of what a node is, which a rename of a unit's own name and a reformat leave alone.
semanticHash :: Forest -> NodeId -> Word64
semanticHash f = at (fSems f)

-- | A hash of the shape of a node, which also a renaming of every name that occurs only inside it leaves alone.
shapeHash :: Forest -> NodeId -> Word64
shapeHash f = at (fShapes f)

-- | How many nodes a node holds, itself included.
subtreeSize :: Forest -> NodeId -> Int
subtreeSize f n = toInt (at (fSizes f) n)

-- | The last node inside a node, which is the node itself for a leaf.
lastInside :: Forest -> NodeId -> NodeId
lastInside f n = NodeId (slot n + subtreeSize f n - 1)

-- | The longest way down from a node, counting the node.
height :: Forest -> NodeId -> Int
height f n = toInt (at (fHeights f) n)

-- | The node a node is a child of, none for the root.
parent :: Forest -> NodeId -> Maybe NodeId
parent f n = optional (at (fParents f) n)

-- | The children of a node, in order.
children :: Forest -> NodeId -> [NodeId]
children f n = go (slot n + 1)
  where
    end = slot (lastInside f n)
    go i
      | i > end = []
      | otherwise = NodeId i : go (slot (lastInside f (NodeId i)) + 1)

-- | Every node strictly under a node, each before the nodes under it.
descendants :: Forest -> NodeId -> [NodeId]
descendants f n = map NodeId [slot n + 1 .. slot (lastInside f n)]

-- | Folds the nodes strictly under a node, each before the nodes under it, in a monad, one at a time: no
-- list of them is made, which for the container of a whole file is millions of nodes.
foldDescendantsM :: Monad m => (a -> NodeId -> m a) -> a -> Forest -> NodeId -> m a
foldDescendantsM step start f n = go (slot n + 1) start
  where
    end = slot (lastInside f n)
    go !i !acc
      | i > end = pure acc
      | otherwise = step acc (NodeId i) >>= go (i + 1)

-- | The nodes above a node, nearest first.
ancestors :: Forest -> NodeId -> [NodeId]
ancestors f n = case parent f n of
  Nothing -> []
  Just p -> p : ancestors f p

-- | The unit a node stands in, the node itself if it is one, none outside every unit.
enclosingUnit :: Forest -> NodeId -> Maybe NodeId
enclosingUnit f n = optional (at (fEncls f) n)

-- | The path of the file a node is in, empty for the root.
fileOf :: Forest -> NodeId -> FilePath
fileOf f n = case at (fFiles f) n of
  0 -> ""
  k -> fPaths f V.! (toInt k - 1)

-- | Whether a node has no children.
isLeaf :: Forest -> NodeId -> Bool
isLeaf f n = subtreeSize f n == 1

-- | Folds a node and what lies under it, each node after the nodes under it, given the node and the
-- results for its children.
foldPostOrder :: Forest -> (NodeId -> [a] -> a) -> NodeId -> a
foldPostOrder f step n = step n [foldPostOrder f step c | c <- children f n]

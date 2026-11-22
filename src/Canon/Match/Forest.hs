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
  , fromRaws
  , sameTable
  , root
  , nodes
  , size
  , bytesPerNode
  , kind
  , kindText
  , token
  , tokenText
  , emptyToken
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
  , ancestors
  , enclosingUnit
  , fileOf
  , isLeaf
  , foldPostOrder
  ) where

import Canon.Match.NodeId (NodeId (..), slot)
import Canon.Match.Tree (Raw (..), hashText, mix, plainName, rawSize, shapeOf, tagBranch, tagLeaf, tagUnit, wordsOf)
import Control.Monad (foldM)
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

-- | The forests of an old side's files and a new side's, in path order under one root each, so that
-- a match can cross files and the order the files were given in changes nothing. They share one
-- table of kinds, tokens and unit names. The hashes of every node are the hashes of the tree of
-- hashes that the raw tree makes, which a test compares node for node. ref:DEC-parser-memory
fromRaws :: [(FilePath, Raw)] -> [(FilePath, Raw)] -> (Forest, Forest)
fromRaws olds news = runST $ do
  table <- newSTRef Map.empty
  _ <- intern table T.empty
  oldSide <- build table olds
  newSide <- build table news
  final <- readSTRef table
  let ordered = V.fromListN (Map.size final) (map fst (sortOn snd (Map.toList final)))
      !stamp = V.foldl' (\h t -> mix h (hashText t)) 0 ordered
      shared = Table ordered stamp
      !oldForest = oldSide shared
      !newForest = newSide shared
  pure (oldForest, newForest)

-- The number of a text in the table, giving it the next number when it is new. The text is copied, so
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
data UnitRow = UnitRow !Word32 !Word32 !Int32 !Word32

-- What filling a node reports to its parent: its semantic and shape hashes, its size and its height.
data R = R !Word64 !Word64 !Int !Int

-- One side's columns, filled and frozen, waiting for the table that the two sides share.
build :: STRef s (Map.Map Text Word32) -> [(FilePath, Raw)] -> ST s (Table -> Forest)
build table files = do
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
  unitList <- newSTRef []
  unitCount <- newSTRef (0 :: Int)
  let put n k t unitIx named sem shape sz h parentOf file encl = do
        UMV.write kinds n k
        UMV.write tokens n t
        UMV.write unitRows n unitIx
        UMV.write flags n (if named then 1 else 0)
        UMV.write sems n sem
        UMV.write shapes n shape
        UMV.write sizes n (fromIntegral (sz :: Int))
        UMV.write heights n (fromIntegral (h :: Int))
        UMV.write parents n (if parentOf < 0 then none else fromIntegral (parentOf :: Int))
        UMV.write fileNos n (fromIntegral (file :: Int))
        UMV.write encls n (if encl < 0 then none else fromIntegral (encl :: Int))
      -- Numbers each file's tree after the one before, returning the heights of the trees.
      numbered _ [] = pure []
      numbered n ((fileNo, (_, raw)) : rest) = do
        let counts = Map.fromListWith (+) [(w, 1 :: Int) | w <- wordsOf raw]
        R _ _ sz h <- fill counts 0 fileNo (-1) n raw
        more <- numbered (n + sz) rest
        pure (h : more)
      fill counts parentOf file encl n r = do
        let here = maybe encl (const n) (rawUnit r)
            leaf = null (rawKids r)
        k <- intern table (rawKind r)
        t <- intern table (rawText r)
        unitIx <- case rawUnit r of
          Nothing -> pure none
          Just (unitKind, unitName) -> do
            uk <- intern table unitKind
            un <- intern table unitName
            i <- readSTRef unitCount
            writeSTRef unitCount (i + 1)
            modifySTRef' unitList (UnitRow uk un (fromIntegral (rawTag r)) (fromIntegral n) :)
            pure (fromIntegral i)
        let step (acc, m, hs) kid = do
              R s _ sz h <- fill counts n file here m kid
              pure (s : acc, m + sz, h `max` hs)
        (revSems, next, kidHeight) <- foldM step ([], n + 1, 0) (rawKids r)
        let kidSems = reverse revSems
            sem
              | leaf = mix (mix tagLeaf (hashText (rawKind r))) (hashText (rawText r))
              | otherwise = foldl' mix (mix tagBranch (hashText (rawKind r))) kidSems
            semFinal = mix sem (maybe 0 (const tagUnit) (rawUnit r))
            shape = if leaf then sem else shapeOf counts r
            sz = next - n
        put n k t unitIx (rawWord r) semFinal shape sz (1 + kidHeight) parentOf file here
        pure (R semFinal shape sz (1 + kidHeight))
  heightsOf <- numbered 1 (zip [1 :: Int ..] sorted)
  rootKind <- intern table (T.pack "forest")
  rootToken <- intern table T.empty
  put 0 rootKind rootToken none False 0 0 total (1 + maximum (0 : heightsOf)) (-1) 0 (-1)
  collected <- reverse <$> readSTRef unitList
  count <- readSTRef unitCount
  let !unitKinds = UV.fromListN count [k | UnitRow k _ _ _ <- collected]
      !unitNames = UV.fromListN count [x | UnitRow _ x _ _ <- collected]
      !unitTags = UV.fromListN count [x | UnitRow _ _ x _ <- collected]
      !unitNodes = UV.fromListN count [x | UnitRow _ _ _ x <- collected]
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
      , fPaths = paths
      }
  where
    sorted = sortOn fst files
    total = 1 + sum [rawSize r | (_, r) <- sorted]
    paths = V.fromList [path | (path, _) <- sorted]

-- | The node above every file.
root :: NodeId
root = NodeId 0

-- | Every node, each before the nodes under it.
nodes :: Forest -> [NodeId]
nodes f = map NodeId [0 .. size f - 1]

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

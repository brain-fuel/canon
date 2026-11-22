-- | A one-to-one mapping between the nodes of an old forest and a new one, held as two dense arrays of
-- thirty-two-bit numbers, one slot for each node of each side, with a number that no node has for a node
-- that is not mapped. A pass asks 'partnerOf' and lists 'mappedPairs'; it never sees how the pairs
-- are held. A pass that makes pairs holds a 'Builder', which is a mapping that may still change, and
-- gets a 'Mapping' from it when it is done. ref:DEC-matcher-forest
module Canon.Match.Mapping
  ( Mapping
  , Revision (..)
  , partnerOf
  , mappedPairs
  , foldMappedPairs
  , mappedCount
  , emptyMapping
  , bytesPerSlot
  , Builder
  , thaw
  , emptyBuilder
  , freeze
  , snapshot
  , view
  , link
  , partnerIn
  , isMappedIn
  ) where

import Canon.Match.Forest (Forest, size)
import Canon.Match.Loop (foldlRange)
import Canon.Match.NodeId (NodeId (..), slot)
import Control.Monad.ST (ST)
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32)

-- | Which revision of a change a node is in.
data Revision = Old | New
  deriving (Eq, Show)

-- | The pairs of nodes, old node and new node, that are mapped to each other.
data Mapping = Mapping
  { mapOld :: !(UV.Vector Word32)
  , mapNew :: !(UV.Vector Word32)
  }
  deriving (Eq, Show)

-- The number that stands for no partner.
none :: Word32
none = maxBound

-- | The bytes a mapping costs for each node of each side.
bytesPerSlot :: Int
bytesPerSlot = 4

-- | The mapping of nothing, between the nodes of an old forest and a new one.
emptyMapping :: Forest -> Forest -> Mapping
emptyMapping old new = Mapping (UV.replicate (size old) none) (UV.replicate (size new) none)

-- | The node on the other side that a node is mapped to, if it is: the question a pass asks, with no
-- word of how the pairs are held. ref:DEC-matcher-forest
partnerOf :: Revision -> Mapping -> NodeId -> Maybe NodeId
partnerOf rev m n = fromWord (side rev m UV.! slot n)

-- | Every mapped pair, old node first, in the order of the old nodes.
mappedPairs :: Mapping -> [(NodeId, NodeId)]
mappedPairs m = [(NodeId i, NodeId (fromIntegral p)) | (i, p) <- zip [0 ..] (UV.toList (mapOld m)), p /= none]

-- | Folds a function over every mapped pair, old node first, in the order of the old nodes, one at a time:
-- no list of the pairs is made, which for two forests of millions of nodes is a boxed pair for each, and
-- which two uses of one list would hold whole between them. ref:DEC-data-oriented-tree
foldMappedPairs :: (a -> NodeId -> NodeId -> a) -> a -> Mapping -> a
foldMappedPairs f start m = foldlRange 0 (UV.length (mapOld m)) start step
  where
    step acc i =
      let p = UV.unsafeIndex (mapOld m) i
       in if p == none then acc else f acc (NodeId i) (NodeId (fromIntegral p))

-- | How many pairs are mapped.
mappedCount :: Mapping -> Int
mappedCount = UV.length . UV.filter (/= none) . mapOld

side :: Revision -> Mapping -> UV.Vector Word32
side Old = mapOld
side New = mapNew

fromWord :: Word32 -> Maybe NodeId
fromWord w = if w == none then Nothing else Just (NodeId (fromIntegral w))

-- | A mapping that is being made.
data Builder s = Builder !(UMV.MVector s Word32) !(UMV.MVector s Word32)

-- | A builder that starts as the mapping given.
thaw :: Mapping -> ST s (Builder s)
thaw m = Builder <$> UV.thaw (mapOld m) <*> UV.thaw (mapNew m)

-- | A builder of a mapping of nothing between an old forest and a new one, made in place and not by
-- copying a mapping of nothing.
emptyBuilder :: Forest -> Forest -> ST s (Builder s)
emptyBuilder old new = Builder <$> UMV.replicate (size old) none <*> UMV.replicate (size new) none

-- | The mapping a builder holds now. The builder may go on changing after it.
snapshot :: Builder s -> ST s Mapping
snapshot (Builder o n) = Mapping <$> UV.freeze o <*> UV.freeze n

-- | The mapping a builder holds now, read in place and not copied: it is the builder's own arrays, so it
-- is good only until the builder next changes, and a caller that asks it questions must have its answers
-- before then. It is for a pass that builds an index of the nodes not yet mapped before it maps any, where
-- a copy would be two more arrays of a slot for every node. ref:DEC-data-oriented-tree
view :: Builder s -> ST s Mapping
view (Builder o n) = Mapping <$> UV.unsafeFreeze o <*> UV.unsafeFreeze n

-- | The mapping a builder has made, which the builder must not change after.
freeze :: Builder s -> ST s Mapping
freeze (Builder o n) = Mapping <$> UV.unsafeFreeze o <*> UV.unsafeFreeze n

-- | Maps an old node and a new node to each other.
link :: Builder s -> NodeId -> NodeId -> ST s ()
link (Builder o n) a b = do
  UMV.write o (slot a) (fromIntegral (slot b))
  UMV.write n (slot b) (fromIntegral (slot a))

-- | The partner of a node in the mapping so far.
partnerIn :: Builder s -> Revision -> NodeId -> ST s (Maybe NodeId)
partnerIn (Builder o n) rev x = fromWord <$> UMV.read (case rev of Old -> o; New -> n) (slot x)

-- | Whether a node is mapped in the mapping so far.
isMappedIn :: Builder s -> Revision -> NodeId -> ST s Bool
isMappedIn b rev x = maybe False (const True) <$> partnerIn b rev x

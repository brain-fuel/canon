{-# LANGUAGE BangPatterns #-}
-- | Indexes of the nodes of two forests by a key, for a pass that pairs the nodes the two sides have a key
-- in common. An index is two unboxed columns, the keys in order and the nodes that have them, and the
-- keys the two sides share come out as groups, each the nodes of one side and the nodes of the other.
-- A map of lists of nodes costs about a hundred bytes a node, and a commit that rewrites most of its
-- files has millions of them. Like Canon.Match.NodeMap, it is a module of dense arrays that holds
-- nodes by their place; no pass sees one. ref:DEC-matcher-forest
module Canon.Match.Index
  ( Index
  , indexNodes
  , Group
  , sharedGroups
  , Groups
  , groupsBy
  , groupsInOrder
  , groupSingle
  , groupFirsts
  , groupMembers
  , Owned (..)
  , ownedByUnit
  ) where

import Canon.Match.Forest (Forest, size)
import qualified Canon.Match.Forest as F
import Canon.Match.NodeId (NodeId (..))
import Canon.Match.Radix (sortOrder)
import Control.Monad (forM_, when)
import Control.Monad.ST (runST)
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32, Word64)

-- | The nodes of a forest that a test accepts, in the order of their keys, those of one key in node order.
data Index = Index
  { indexKeys :: !(UV.Vector Word64)
  , indexNodes' :: !(UV.Vector Word32)
  }

-- | Indexes the nodes of a forest that pass a test by a key.
indexNodes :: Forest -> (NodeId -> Bool) -> (NodeId -> Word64) -> Index
indexNodes forest wanted keyOf = Index (UV.backpermute keys order) (UV.backpermute picked order)
  where
    picked = UV.filter (wanted . NodeId . fromIntegral) (UV.enumFromN 0 (size forest)) :: UV.Vector Word32
    keys = UV.map (keyOf . NodeId . fromIntegral) picked
    order = UV.map fromIntegral (sortOrder keys) :: UV.Vector Int

-- | The keys two indexes have in common, in the order of the keys: for each, where its run of nodes
-- starts and ends in the old index and in the new one.
data Groups = Groups
  { gOldNodes :: !(UV.Vector Word32)
  , gNewNodes :: !(UV.Vector Word32)
  , gOldStarts :: !(UV.Vector Int)
  , gOldEnds :: !(UV.Vector Int)
  , gNewStarts :: !(UV.Vector Int)
  , gNewEnds :: !(UV.Vector Int)
  }

-- | The nodes of one key on the old side and on the new side.
data Group = Group !(UV.Vector Word32) !(UV.Vector Word32)

-- The runs of equal keys of a sorted column, as the places they start and end at.
runsOf :: UV.Vector Word64 -> (UV.Vector Int, UV.Vector Int)
runsOf keys = (starts, ends)
  where
    starts = UV.findIndices id (UV.imap (\i k -> i == 0 || keys UV.! (i - 1) /= k) keys)
    ends = UV.snoc (UV.drop 1 starts) (UV.length keys)

-- | The keys both indexes have.
sharedGroups :: Index -> Index -> Groups
sharedGroups old new = runST $ do
  let (oStarts, oEnds) = runsOf (indexKeys old)
      (nStarts, nEnds) = runsOf (indexKeys new)
      oCount = UV.length oStarts
      nCount = UV.length nStarts
      bound = min oCount nCount
  os <- UMV.new bound
  oe <- UMV.new bound
  ns <- UMV.new bound
  ne <- UMV.new bound
  let go !i !j !k
        | i >= oCount || j >= nCount = pure k
        | otherwise = case compare (indexKeys old UV.! (oStarts UV.! i)) (indexKeys new UV.! (nStarts UV.! j)) of
            LT -> go (i + 1) j k
            GT -> go i (j + 1) k
            EQ -> do
              UMV.write os k (oStarts UV.! i)
              UMV.write oe k (oEnds UV.! i)
              UMV.write ns k (nStarts UV.! j)
              UMV.write ne k (nEnds UV.! j)
              go (i + 1) (j + 1) (k + 1)
  found <- go 0 0 0
  a <- UV.freeze (UMV.take found os)
  b <- UV.freeze (UMV.take found oe)
  c <- UV.freeze (UMV.take found ns)
  d <- UV.freeze (UMV.take found ne)
  pure (Groups (indexNodes' old) (indexNodes' new) a b c d)

groupAt :: Groups -> Int -> Group
groupAt g i = Group (UV.slice (gOldStarts g UV.! i) (gOldEnds g UV.! i - gOldStarts g UV.! i) (gOldNodes g)) (UV.slice (gNewStarts g UV.! i) (gNewEnds g UV.! i - gNewStarts g UV.! i) (gNewNodes g))

-- | Every group, in the order of the keys.
groupsInOrder :: Groups -> [Group]
groupsInOrder g = map (groupAt g) [0 .. UV.length (gOldStarts g) - 1]

-- | Every group, ordered by a number of the first old node of each, smallest first, groups of one
-- number in the order of their keys.
groupsBy :: (NodeId -> Word32) -> Groups -> [Group]
groupsBy rank g = map (groupAt g . fromIntegral) (UV.toList (sortOrder ranks))
  where
    ranks = UV.generate (UV.length (gOldStarts g)) (\i -> fromIntegral (rank (NodeId (fromIntegral (gOldNodes g UV.! (gOldStarts g UV.! i))))))

-- | Whether each side has one node of the key.
groupSingle :: Group -> Bool
groupSingle (Group o n) = UV.length o == 1 && UV.length n == 1

-- | The first node of each side.
groupFirsts :: Group -> (NodeId, NodeId)
groupFirsts (Group o n) = (NodeId (fromIntegral (UV.head o)), NodeId (fromIntegral (UV.head n)))

-- | The nodes of each side, in node order.
groupMembers :: Group -> ([NodeId], [NodeId])
groupMembers (Group o n) = (map (NodeId . fromIntegral) (UV.toList o), map (NodeId . fromIntegral) (UV.toList n))

-- | What a unit owns: the nodes that stand in it and in no unit nested in it, the unit itself first. How
-- many there are, their semantic hashes (the unit's own left out), and the nodes of them that are
-- names.
data Owned = Owned
  { ownedUnit :: !NodeId
  , ownedCount :: !Int
  , ownedHashes :: !(UV.Vector Word64)
  , ownedNames :: ![NodeId]
  }

-- | What every unit of a forest owns, in the order of 'F.units'. Each node is looked at twice, once to
-- count and once to place, and what is placed is held as two unboxed columns grouped by unit, so no
-- list of the nodes a unit owns is made, which for a unit that owns most of a huge file is millions of
-- boxed nodes. A unit nests a few deep, so a node is in one unit's share and no other's.
ownedByUnit :: Forest -> [Owned]
ownedByUnit f = runST $ do
  let unitNodes = F.units f
      count = length unitNodes
      total = size f
  ordinal <- UMV.replicate total (maxBound :: Word32)
  forM_ (zip [0 ..] unitNodes) $ \(i, NodeId u) -> UMV.write ordinal u (i :: Word32)
  owned <- UMV.replicate count (0 :: Int)
  named <- UMV.replicate count (0 :: Int)
  let ownerOf i = case F.enclosingUnit f (NodeId i) of
        Nothing -> pure Nothing
        Just (NodeId u) -> Just . fromIntegral <$> UMV.read ordinal u
      nameLeaf i = F.isLeaf f (NodeId i) && F.isName f (NodeId i)
  forM_ [0 .. total - 1] $ \i -> do
    o <- ownerOf i
    case o of
      Nothing -> pure ()
      Just k -> do
        c <- UMV.read owned k
        UMV.write owned k (c + 1)
        when (nameLeaf i) (UMV.read named k >>= UMV.write named k . (+ 1))
  ownedFrozen <- UV.freeze owned
  namedFrozen <- UV.freeze named
  let hashStarts = UV.prescanl' (+) 0 (UV.map (subtract 1) ownedFrozen)
      nameStarts = UV.prescanl' (+) 0 namedFrozen
      hashTotal = UV.sum (UV.map (subtract 1) ownedFrozen)
      nameTotal = UV.sum namedFrozen
  hashes <- UMV.new hashTotal
  names <- UMV.new nameTotal
  hashAt <- UV.thaw hashStarts
  nameAt <- UV.thaw nameStarts
  forM_ [0 .. total - 1] $ \i -> do
    o <- ownerOf i
    case o of
      Nothing -> pure ()
      Just k -> do
        let isUnit = F.isUnit f (NodeId i)
        when (not isUnit) $ do
          at <- UMV.read hashAt k
          UMV.write hashes at (F.semanticHash f (NodeId i))
          UMV.write hashAt k (at + 1)
        when (nameLeaf i) $ do
          at <- UMV.read nameAt k
          UMV.write names at (fromIntegral i :: Word32)
          UMV.write nameAt k (at + 1)
  hashColumn <- UV.unsafeFreeze hashes
  nameColumn <- UV.unsafeFreeze names
  pure
    [ Owned u (ownedFrozen UV.! k) (UV.slice (hashStarts UV.! k) (ownedFrozen UV.! k - 1) hashColumn) [NodeId (fromIntegral w) | w <- UV.toList (UV.slice (nameStarts UV.! k) (namedFrozen UV.! k) nameColumn)]
    | (k, u) <- zip [0 ..] unitNodes
    ]

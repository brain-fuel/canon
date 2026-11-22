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
  , GroupOrder
  , groupOrderBy
  , groupOrderInKeys
  , forGroups_
  , groupSingle
  , groupFirsts
  , groupMembers
  , Owned (..)
  , ownedByUnit
  , samePlaces
  , Postings
  , postingsOf
  , nearOf
  ) where

import Canon.Match.Loop (foldRangeM, foldlRange, forRange_)
import Canon.Match.Bag (Bag)
import qualified Canon.Match.Bag as Bag
import Canon.Match.Forest (Forest, size)
import qualified Canon.Match.Forest as F
import Canon.Match.NodeId (NodeId (..), slot)
import qualified Canon.Match.Pairs as Pairs
import Canon.Match.Radix (sortKeys, sortPairs)
import Control.Monad (foldM, forM_, when)
import Control.Monad.ST (runST)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Bits (shiftL, (.&.), (.|.))
import Data.Word (Word32, Word64)

-- | The nodes of a forest that a test accepts, in the order of their keys, those of one key in node order.
data Index = Index
  { indexKeys :: !(UV.Vector Word64)
  , indexNodes' :: !(UV.Vector Word32)
  }

-- | Indexes the nodes of a forest that pass a test by a key.
indexNodes :: Forest -> (NodeId -> Bool) -> (NodeId -> Word64) -> Index
indexNodes forest wanted keyOf = uncurry Index (sortPairs keys picked)
  where
    picked = UV.filter (wanted . NodeId . fromIntegral) (UV.enumFromN 0 (size forest)) :: UV.Vector Word32
    keys = UV.map (keyOf . NodeId . fromIntegral) picked

-- | The keys an index of the old side has that nodes of the new side have too, as groups: for each, the
-- old nodes of the key and the new ones. The old side is an index, sorted by key, and the new side is not
-- sorted at all: each new node that is wanted is looked up among the old keys and counted under the old
-- run it belongs to, and then put in its place among the nodes of the groups, so that the new side costs
-- the nodes that are shared and not a sorted copy of every node that is wanted. ref:DEC-data-oriented-tree
data Groups = Groups
  { gOldNodes :: !(UV.Vector Word32)
  , gOldRunStarts :: !(UV.Vector Word32)
  , gOldRun :: !(UV.Vector Word32)
  , gNewNodes :: !(UV.Vector Word32)
  , gNewStarts :: !(UV.Vector Word32)
  }

-- | The nodes of one key on the old side and on the new side.
data Group = Group !(UV.Vector Word32) !(UV.Vector Word32)

-- The places the runs of equal keys of a sorted column start at, and the length of the column as the
-- place the last run ends at.
runStartsOf :: UV.Vector Word64 -> UV.Vector Word32
runStartsOf keys = runST $ do
  let n = UV.length keys
      startsAt i = i == 0 || UV.unsafeIndex keys (i - 1) /= UV.unsafeIndex keys i
      runs = foldlRange 0 n 0 (\c i -> if startsAt i then c + 1 else c)
  starts <- UMV.new (runs + 1)
  _ <- foldRangeM 0 n 0 $ \k i -> if startsAt i then UMV.write starts k (fromIntegral i) >> pure (k + 1) else pure k
  UMV.write starts runs (fromIntegral n)
  UV.unsafeFreeze starts

-- | The keys the old index has that the new forest's wanted nodes have, in the order of the keys.
sharedGroups :: Index -> Forest -> (NodeId -> Bool) -> (NodeId -> Word64) -> Groups
sharedGroups old forest wanted keyOf = runST $ do
  let keys = indexKeys old
      starts = runStartsOf keys
      runs = UV.length starts - 1
      keyOfRun r = UV.unsafeIndex keys (fromIntegral (UV.unsafeIndex starts r))
      -- The run whose key is the one given, or minus one.
      runOf k = go 0 runs
        where
          go !lo !hi
            | lo >= hi = -1
            | otherwise =
                let mid = (lo + hi) `div` 2
                    km = keyOfRun mid
                 in case compare km k of
                      EQ -> mid
                      LT -> go (mid + 1) hi
                      GT -> go lo mid
      eachWanted act = forRange_ 0 (size forest) $ \i -> let n = NodeId i in when (wanted n) (act i (runOf (keyOf n)))
  counts <- UMV.replicate runs (0 :: Word32)
  eachWanted $ \_ r -> when (r >= 0) (UMV.unsafeModify counts (+ 1) r)
  -- The runs that have new nodes are the groups, numbered in the order of the runs; the count of a run
  -- becomes its group's number, or none.
  groupCount <- foldRangeM 0 runs 0 $ \g r -> do
    c <- UMV.unsafeRead counts r
    pure (if c > 0 then g + 1 else g)
  oldRun <- UMV.new groupCount
  newStarts <- UMV.new (groupCount + 1)
  total <- foldRangeM 0 runs (0, 0) $ \(!g, !sofar) r -> do
    c <- UMV.unsafeRead counts r
    if c > 0
      then do
        UMV.unsafeWrite oldRun g (fromIntegral r)
        UMV.unsafeWrite newStarts g sofar
        UMV.unsafeWrite counts r (fromIntegral g)
        pure (g + 1, sofar + c)
      else UMV.unsafeWrite counts r maxBound >> pure (g, sofar)
  UMV.write newStarts groupCount (snd total)
  cursor <- UMV.new groupCount
  forRange_ 0 groupCount $ \g -> UMV.unsafeRead newStarts g >>= UMV.unsafeWrite cursor g
  newNodes <- UMV.new (fromIntegral (snd total))
  eachWanted $ \i r -> when (r >= 0) $ do
    g <- UMV.unsafeRead counts r
    at <- UMV.unsafeRead cursor (fromIntegral g)
    UMV.unsafeWrite newNodes (fromIntegral at) (fromIntegral i)
    UMV.unsafeWrite cursor (fromIntegral g) (at + 1)
  oldRun' <- UV.unsafeFreeze oldRun
  newStarts' <- UV.unsafeFreeze newStarts
  newNodes' <- UV.unsafeFreeze newNodes
  pure (Groups (indexNodes' old) starts oldRun' newNodes' newStarts')

groupAt :: Groups -> Int -> Group
groupAt g i = Group (slice (gOldRunStarts g) run (gOldNodes g)) (slice (gNewStarts g) i (gNewNodes g))
  where
    run = fromIntegral (UV.unsafeIndex (gOldRun g) i)
    slice starts k column = let from = fromIntegral (UV.unsafeIndex starts k) in UV.slice from (fromIntegral (UV.unsafeIndex starts (k + 1)) - from) column

-- | How many groups there are.
groupCountOf :: Groups -> Int
groupCountOf = UV.length . gOldRun

-- | The order a walk over the groups takes: the order of the keys, or by a number of each group, one word
-- a group that holds the number above the group's place.
data GroupOrder = InKeys | Ranked !(UV.Vector Word64)

-- | The groups in the order of the keys.
groupOrderInKeys :: Groups -> GroupOrder
groupOrderInKeys _ = InKeys

-- | The groups ordered by a number of the first old node of each, smallest first, groups of one
-- number in the order of their keys.
groupOrderBy :: (NodeId -> Word32) -> Groups -> GroupOrder
groupOrderBy rank g = Ranked (sortKeys (UV.generate (groupCountOf g) place))
  where
    place i = (fromIntegral (rank (NodeId (fromIntegral (firstOld i)))) `shiftL` 32) .|. fromIntegral i
    firstOld i = UV.unsafeIndex (gOldNodes g) (fromIntegral (UV.unsafeIndex (gOldRunStarts g) (fromIntegral (UV.unsafeIndex (gOldRun g) i))))

-- | Runs an action on each group an order names that a test accepts, one at a time and holding none of
-- them, which is how a walk over millions of groups costs no list of them.
forGroups_ :: Monad m => Groups -> GroupOrder -> (Group -> Bool) -> (Group -> m ()) -> m ()
forGroups_ g order accept act = case order of
  InKeys -> forRange_ 0 (groupCountOf g) visit
  Ranked placed -> forRange_ 0 (UV.length placed) $ \k -> visit (fromIntegral (UV.unsafeIndex placed k .&. 0xFFFFFFFF))
  where
    visit i = let grp = groupAt g i in when (accept grp) (act grp)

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
-- many there are, their semantic hashes (the unit's own left out), and the keys of the tokens of those of
-- them that are names, in node order.
data Owned = Owned
  { ownedUnit :: !NodeId
  , ownedCount :: !Int
  , ownedHashes :: !(UV.Vector Word64)
  , ownedNames :: !(UV.Vector Word32)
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
  -- The units are painted over the nodes in pre-order, so that a node ends with the nearest unit it
  -- stands in, and no search for the unit above a node is made.
  ordinal <- UMV.replicate total (maxBound :: Word32)
  forM_ (zip [0 ..] unitNodes) $ \(i, u) -> forRange_ (slot u) (slot (F.lastInside f u) + 1) $ \at -> UMV.write ordinal at (i :: Word32)
  owned <- UMV.replicate count (0 :: Int)
  named <- UMV.replicate count (0 :: Int)
  let ownerOf i = do
        k <- UMV.read ordinal i
        pure (if k == maxBound then Nothing else Just (fromIntegral k))
      nameLeaf i = F.isLeaf f (NodeId i) && F.isName f (NodeId i)
  forRange_ 0 total $ \i -> do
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
  forRange_ 0 total $ \i -> do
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
          UMV.write names at (F.tokenKey (F.token f (NodeId i)))
          UMV.write nameAt k (at + 1)
  hashColumn <- UV.unsafeFreeze hashes
  nameColumn <- UV.unsafeFreeze names
  pure
    [ Owned u (ownedFrozen UV.! k) (UV.slice (hashStarts UV.! k) (ownedFrozen UV.! k - 1) hashColumn) (UV.slice (nameStarts UV.! k) (namedFrozen UV.! k) nameColumn)
    | (k, u) <- zip [0 ..] unitNodes
    ]

-- | The units that have a hash, as two sorted columns, the hashes and the unit that has each: what a map
-- from hash to the list of units costs a hundred and thirty bytes for, a pair of them costs twelve.
data Postings = Postings !(UV.Vector Word64) !(UV.Vector Word32)

-- | The postings of the bags of some units.
postingsOf :: [(NodeId, Bag)] -> Postings
postingsOf bags = runST $ do
  let total = sum [UV.length (Bag.hashes b) | (_, b) <- bags]
  keys <- UMV.new total
  units <- UMV.new total
  _ <- foldM (\at (u, b) -> do
                let column = Bag.hashes b
                forRange_ 0 (UV.length column) $ \k -> UMV.unsafeWrite keys (at + k) (UV.unsafeIndex column k) >> UMV.unsafeWrite units (at + k) (fromIntegral (slot u))
                pure (at + UV.length column)) 0 bags
  keys' <- UV.unsafeFreeze keys
  units' <- UV.unsafeFreeze units
  pure (uncurry Postings (sortPairs keys' units'))

-- | The units that share a hash with a bag, a hash that is in more than sixty-four units counting for
-- none, so that no unit is compared with every other; a unit may be named more than once.
nearOf :: Postings -> Bag -> [NodeId]
nearOf (Postings keys units) bag =
  [ NodeId (fromIntegral (UV.unsafeIndex units i))
  | h <- Bag.keys bag
  , let lo = firstAtLeast h
        hi = firstAtLeast' h
  , hi - lo <= 64
  , i <- [lo .. hi - 1]
  ]
  where
    n = UV.length keys
    -- The first place whose key is at least the hash, and the first whose key is more.
    firstAtLeast h = search (\k -> k < h) 0 n
    firstAtLeast' h = search (\k -> k <= h) 0 n
    search below lo hi
      | lo >= hi = lo
      | below (UV.unsafeIndex keys mid) = search below (mid + 1) hi
      | otherwise = search below lo mid
      where
        mid = (lo + hi) `div` 2

-- | The units, one of each forest, that stand in one place: in the same file, of the same kind and with the
-- same name, the only one of its place on its side. Each side's units are put in the order of their places
-- by three stable passes of the radix sort, the name, the kind and the file in turn, and the two sides
-- are walked together, so that no map from a place to a list of units is made. ref:DEC-data-oriented-tree
samePlaces :: Forest -> Forest -> Pairs.PairSet
samePlaces fo fn = Pairs.setFromColumn (UV.unfoldr step (0, 0))
  where
    ranks = Map.fromList (zip (Set.toAscList (Set.fromList ("" : F.filePaths fo ++ F.filePaths fn))) [0 :: Word32 ..])
    old = uniquePlaces ranks fo
    new = uniquePlaces ranks fn
    na = UV.length (fst4 old)
    nb = UV.length (fst4 new)
    step (!i, !j)
      | i >= na || j >= nb = Nothing
      | otherwise = case compare (placeAt old i) (placeAt new j) of
          LT -> step (i + 1, j)
          GT -> step (i, j + 1)
          EQ -> Just (Pairs.pairKey (NodeId (fromIntegral (UV.unsafeIndex (fst4 old) i))) (NodeId (fromIntegral (UV.unsafeIndex (fst4 new) j))), (i + 1, j + 1))
    fst4 (a, _, _, _) = a
    placeAt (_, p, k, nm) i = (UV.unsafeIndex p i, UV.unsafeIndex k i, UV.unsafeIndex nm i)

-- The units of a forest that are alone at their place, in the order of their places: the nodes, and the
-- file, kind and name of each as numbers.
uniquePlaces :: Map.Map FilePath Word32 -> Forest -> (UV.Vector Word32, UV.Vector Word32, UV.Vector Word32, UV.Vector Word32)
uniquePlaces ranks f = (pick nodesOf, pick pathOf, pick kindOf, pick nameOf)
  where
    nodesOf = UV.fromList [fromIntegral (slot u) | u <- F.units f] :: UV.Vector Word32
    fileRanks = UV.fromList [Map.findWithDefault 0 p ranks | p <- F.filePaths f] :: UV.Vector Word32
    rootRank = Map.findWithDefault 0 "" ranks
    pathOf = UV.map (\w -> let k = F.fileNumber f (NodeId (fromIntegral w)) in if k < 0 then rootRank else UV.unsafeIndex fileRanks k) nodesOf
    kindOf = UV.map (\w -> maybe 0 (F.kindKey . fst) (F.unit f (NodeId (fromIntegral w)))) nodesOf
    nameOf = UV.map (\w -> maybe 0 (F.unitNameKey . snd) (F.unit f (NodeId (fromIntegral w)))) nodesOf
    order = foldl (\perm column -> snd (sortPairs (UV.map (\i -> fromIntegral (UV.unsafeIndex column (fromIntegral i))) perm) (UV.force perm))) (UV.enumFromN 0 (UV.length nodesOf)) [nameOf, kindOf, pathOf] :: UV.Vector Word32
    placeAt i = let w = fromIntegral (UV.unsafeIndex order i) in (UV.unsafeIndex pathOf w, UV.unsafeIndex kindOf w, UV.unsafeIndex nameOf w)
    count = UV.length order
    alone = UV.filter (\i -> (i == 0 || placeAt (i - 1) /= placeAt i) && (i + 1 >= count || placeAt (i + 1) /= placeAt i)) (UV.enumFromN 0 count) :: UV.Vector Int
    pick column = UV.map (\i -> UV.unsafeIndex column (fromIntegral (UV.unsafeIndex order i))) alone

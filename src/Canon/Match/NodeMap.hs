-- | Maps and sets whose keys are the nodes of a forest, for the passes that tally something about
-- nodes: how many nodes a unit owns, which units are blocked. They are written against 'NodeId',
-- so a pass never turns a node into a number. ref:DEC-matcher-forest
module Canon.Match.NodeMap
  ( NodeMap
  , empty
  , singleton
  , insertWith
  , lookup
  , findWithDefault
  , member
  , notMember
  , fromList
  , fromListWith
  , toList
  , elems
  , keys
  , map
  , size
  , NodeSet
  , emptySet
  , setFromList
  , setMember
  , setNotMember
  , setToList
  , setUnions
  , setUnion
  , setNull
  , setInsert
  ) where

import Canon.Match.NodeId (NodeId (..), slot)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Prelude hiding (lookup, map)
import qualified Prelude

-- | A map from nodes of one forest.
newtype NodeMap a = NodeMap (IntMap.IntMap a)
  deriving (Eq, Show)

-- | The map with no node.
empty :: NodeMap a
empty = NodeMap IntMap.empty

-- | The map of one node.
singleton :: NodeId -> a -> NodeMap a
singleton n = NodeMap . IntMap.singleton (slot n)

-- | Inserts, combining a new value with the old one by the function, new first.
insertWith :: (a -> a -> a) -> NodeId -> a -> NodeMap a -> NodeMap a
insertWith f n v (NodeMap m) = NodeMap (IntMap.insertWith f (slot n) v m)

-- | The value of a node, if it has one.
lookup :: NodeId -> NodeMap a -> Maybe a
lookup n (NodeMap m) = IntMap.lookup (slot n) m

-- | The value of a node, or the default.
findWithDefault :: a -> NodeId -> NodeMap a -> a
findWithDefault d n (NodeMap m) = IntMap.findWithDefault d (slot n) m

-- | Whether the node has a value.
member :: NodeId -> NodeMap a -> Bool
member n (NodeMap m) = IntMap.member (slot n) m

-- | Whether the node has no value.
notMember :: NodeId -> NodeMap a -> Bool
notMember n = not . member n

-- | The map of the pairs, a later pair for a node replacing an earlier one.
fromList :: [(NodeId, a)] -> NodeMap a
fromList = NodeMap . IntMap.fromList . Prelude.map (\(n, v) -> (slot n, v))

-- | The map of the pairs, the values of a node combined by the function, the later one first.
fromListWith :: (a -> a -> a) -> [(NodeId, a)] -> NodeMap a
fromListWith f = NodeMap . IntMap.fromListWith f . Prelude.map (\(n, v) -> (slot n, v))

-- | The pairs, in the order of the nodes.
toList :: NodeMap a -> [(NodeId, a)]
toList (NodeMap m) = Prelude.map (\(i, v) -> (NodeId i, v)) (IntMap.toAscList m)

-- | The values, in the order of the nodes.
elems :: NodeMap a -> [a]
elems (NodeMap m) = IntMap.elems m

-- | The nodes that have a value, in order.
keys :: NodeMap a -> [NodeId]
keys (NodeMap m) = Prelude.map NodeId (IntMap.keys m)

-- | The map with each value changed.
map :: (a -> b) -> NodeMap a -> NodeMap b
map f (NodeMap m) = NodeMap (IntMap.map f m)

-- | How many nodes have a value.
size :: NodeMap a -> Int
size (NodeMap m) = IntMap.size m

-- | A set of nodes of one forest.
newtype NodeSet = NodeSet IntSet.IntSet
  deriving (Eq, Show)

-- | The set with no node.
emptySet :: NodeSet
emptySet = NodeSet IntSet.empty

-- | The set of the nodes.
setFromList :: [NodeId] -> NodeSet
setFromList = NodeSet . IntSet.fromList . Prelude.map slot

-- | Whether the node is in the set.
setMember :: NodeId -> NodeSet -> Bool
setMember n (NodeSet s) = IntSet.member (slot n) s

-- | Whether the node is not in the set.
setNotMember :: NodeId -> NodeSet -> Bool
setNotMember n = not . setMember n

-- | The nodes of the set, in order.
setToList :: NodeSet -> [NodeId]
setToList (NodeSet s) = Prelude.map NodeId (IntSet.toAscList s)

-- | The nodes in any of the sets.
setUnions :: [NodeSet] -> NodeSet
setUnions = NodeSet . IntSet.unions . Prelude.map (\(NodeSet s) -> s)

-- | The nodes in either set.
setUnion :: NodeSet -> NodeSet -> NodeSet
setUnion (NodeSet a) (NodeSet b) = NodeSet (IntSet.union a b)

-- | Whether the set has no node.
setNull :: NodeSet -> Bool
setNull (NodeSet s) = IntSet.null s

-- | The set with the node added.
setInsert :: NodeId -> NodeSet -> NodeSet
setInsert n (NodeSet s) = NodeSet (IntSet.insert (slot n) s)

-- | The name of a node of a forest, which is all a pass of the matcher holds of a node. It says
-- nothing of where the node is kept; 'slot' is for the modules that keep nodes in dense arrays
-- (Canon.Match.Forest, Canon.Match.Mapping, Canon.Match.NodeMap) and for no other. ref:DEC-matcher-forest
module Canon.Match.NodeId
  ( NodeId (..)
  , slot
  ) where

-- | A node of one forest. It is only meaningful with the forest that gave it.
newtype NodeId = NodeId Int
  deriving (Eq, Ord, Show)

-- | The place of a node in the arrays that hold the forest's nodes.
slot :: NodeId -> Int
slot (NodeId i) = i

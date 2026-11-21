-- | The matcher's view of the files of one side of a change, as questions about a tree. A forest is
-- every file of a revision under one root; a node is asked for its kind, its token, the unit it is, its
-- children, its parent, the unit that encloses it, its two hashes, and what lies under it. Nothing here
-- says how a forest is held: the questions mean the same whether nodes are records, rows of arrays or
-- something read straight from a green tree, and a caller never sees a position in an array, only a
-- 'NodeId', which names a node of the forest it was asked of and of no other. 'forestOfRaw' is the one
-- way in, so a builder that reads another source can stand behind it. ref:DEC-matcher-forest
module Canon.Match.Forest
  ( Forest
  , NodeId
  , Kind
  , Token
  , UnitName
  , fromRaw
  , root
  , nodes
  , size
  , kind
  , kindText
  , token
  , tokenText
  , isName
  , unit
  , unitKindOf
  , unitNameText
  , tag
  , semanticHash
  , shapeHash
  , subtreeSize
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

import Canon.Match.Tree (Forest, Raw, forestOfRaw)
import qualified Canon.Match.Tree as T
import Data.Text (Text)
import Data.Word (Word64)

-- | A node of one forest. It is only meaningful with the forest that gave it, and says nothing about
-- where the node is held.
newtype NodeId = NodeId Int
  deriving (Eq, Ord, Show)

-- | What sort of node it is, as a grammar names its rules. Two kinds are equal when their names are.
newtype Kind = Kind Text
  deriving (Eq, Ord, Show)

-- | The text of a token, empty for a branch. Two tokens are equal when their text is.
newtype Token = Token Text
  deriving (Eq, Ord, Show)

-- | The name a unit calls itself by, as it was written. Two names are equal when their text is.
newtype UnitName = UnitName Text
  deriving (Eq, Ord, Show)

-- | The forest of a side's files, in path order under one root, so that a match can cross files and
-- the order the files were given in changes nothing.
fromRaw :: [(FilePath, Raw)] -> Forest
fromRaw = forestOfRaw

-- | The node above every file.
root :: NodeId
root = NodeId 0

-- | Every node, each before the nodes under it.
nodes :: Forest -> [NodeId]
nodes f = map NodeId [0 .. T.forestSize f - 1]

-- | How many nodes the forest has.
size :: Forest -> Int
size = T.forestSize

at :: Forest -> NodeId -> T.Node
at f (NodeId i) = T.nodeAt f i

-- | The kind of a node.
kind :: Forest -> NodeId -> Kind
kind f = Kind . T.nodeKind . at f

-- | The name of a kind.
kindText :: Kind -> Text
kindText (Kind t) = t

-- | The token a node is, empty for a branch.
token :: Forest -> NodeId -> Token
token f = Token . T.nodeText . at f

-- | The text of a token.
tokenText :: Token -> Text
tokenText (Token t) = t

-- | Whether a node is a token that is a name a program may rename.
isName :: Forest -> NodeId -> Bool
isName f = T.nodeWord . at f

-- | The unit a node is, with its kind and its name, if it is one.
unit :: Forest -> NodeId -> Maybe (Kind, UnitName)
unit f n = fmap (\(k, name) -> (Kind k, UnitName name)) (T.nodeUnit (at f n))

-- | The kind of a unit, as the grammar labels it.
unitKindOf :: Kind -> Text
unitKindOf = kindText

-- | The name of a unit.
unitNameText :: UnitName -> Text
unitNameText (UnitName t) = t

-- | The number a caller gave the unit when it built the forest, or minus one.
tag :: Forest -> NodeId -> Int
tag f = T.nodeTag . at f

-- | A hash of what a node is, which a rename of a unit's own name and a reformat leave alone.
semanticHash :: Forest -> NodeId -> Word64
semanticHash f = T.nodeSem . at f

-- | A hash of the shape of a node, which also a renaming of every name that occurs only inside it leaves alone.
shapeHash :: Forest -> NodeId -> Word64
shapeHash f = T.nodeShape . at f

-- | How many nodes a node holds, itself included.
subtreeSize :: Forest -> NodeId -> Int
subtreeSize f = T.nodeSize . at f

-- | The longest way down from a node, counting the node.
height :: Forest -> NodeId -> Int
height f = T.nodeHeight . at f

-- | The node a node is a child of, none for the root.
parent :: Forest -> NodeId -> Maybe NodeId
parent f n = case T.nodeParent (at f n) of
  p | p < 0 -> Nothing
    | otherwise -> Just (NodeId p)

-- | The children of a node, in order.
children :: Forest -> NodeId -> [NodeId]
children f n = map NodeId (T.kidsOf f (at f n))

-- | Every node strictly under a node, each before the nodes under it.
descendants :: Forest -> NodeId -> [NodeId]
descendants f n = map NodeId (T.descendantsOf (at f n))

-- | The nodes above a node, nearest first.
ancestors :: Forest -> NodeId -> [NodeId]
ancestors f (NodeId i) = map NodeId (T.ancestors f i)

-- | The unit a node stands in, the node itself if it is one, none outside every unit.
enclosingUnit :: Forest -> NodeId -> Maybe NodeId
enclosingUnit f n = case T.nodeEncl (at f n) of
  e | e < 0 -> Nothing
    | otherwise -> Just (NodeId e)

-- | The path of the file a node is in, empty for the root.
fileOf :: Forest -> NodeId -> FilePath
fileOf f = T.filePath f . at f

-- | Whether a node has no children.
isLeaf :: Forest -> NodeId -> Bool
isLeaf f = T.isLeaf . at f

-- | Folds a node and what lies under it, each node after the nodes under it, given the node and the
-- results for its children.
foldPostOrder :: Forest -> (NodeId -> [a] -> a) -> NodeId -> a
foldPostOrder f step n = step n [foldPostOrder f step c | c <- children f n]

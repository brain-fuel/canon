-- | The lossless green tree is the repository's one representation of a file: every byte of the
-- source belongs to exactly one leaf, so a tool can print the file back unchanged, and a node
-- carries no position and no parent, so equal subtrees are equal values wherever they stand.
-- Whitespace and the comments the lexer skipped are trivia on the token that follows them, as in
-- Roslyn, and the end of the file's trivia is on the end-of-file token. ref:DEC-lossless-green-tree
--
-- A 'Green' is a node of a "Canon.IR.Tree" together with the tree: the handle a reader that wants a
-- subtree as a value keeps, so existing readers of 'greenBody' work while they move to the tree's
-- own operations. It holds no more than the file's one tree does; a body is a view made when asked
-- for, and its children are handles on the same tree. ref:DEC-data-oriented-tree
--
-- Each node has three hashes, all BLAKE3-256 (Canon.Blake3). The presentation hash is of the
-- node's exact bytes. The semantic hash and the shape hash are of a canonical serialisation of the
-- node's form, which ref:DEC-ir-hash-encoding records: it drops trivia and comments but keeps
-- pragmas, replaces a unit's own name by a marker, and for the shape hash renames the identifiers
-- that occur only inside the node, so that the matcher can tell a rename or a reformat from an edit.
module Canon.IR.Green
  ( Green (..)
  , greenLabels
  , greenBody
  , Body (..)
  , Trivia (..)
  , TriviaKind (..)
  , Unit (..)
  , Hash (..)
  , Role (..)
  , opaqueKind
  , opaqueTokenType
  , opaqueGreen
  , isOpaque
  , node
  , leaf
  , errorNode
  , greenOfView
  , greenOfTree
  , render
  , hashHex
  , presentationHash
  , semanticHash
  , semanticPrefix
  , shapeHash
  , identifierCounts
  , isComment
  , commentLabels
  , units
  , leaves
  , greenWidth
  , ownName
  ) where

import Canon.IR.Tree (Hash (..), Role (..), SomeTree (..), Tree, Trivia (..), TriviaKind (..), Unit (..), View (..), commentLabels, fromView, hashHex, nameText, root, toView)
import qualified Canon.IR.Tree as T
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Word (Word64)

-- | A green node: a node of a file's tree, with the tree.
data Green = forall s. Green !(Tree s) !(T.NodeId s)

-- | What a node is. A branch is a rule with its optional unit tag and children, a leaf is a token
-- with its type, its source text, its leading trivia and its role; an error wraps the tokens a failed parse could
-- not place, and is only a constructor until recovery builds it. ref:DEC-lossless-green-tree
--
-- This is a view of a 'Green', made when asked for.
data Body
  = Node Text (Maybe Unit) [Green]
  | Leaf Text Text [Trivia] Role
  | Error Text [Green]
  deriving (Eq, Show)

instance Eq Green where
  Green a x == Green b y = toView a x == toView b y

instance Show Green where
  showsPrec d g = showParen (d > 10) (showString "Green {greenLabels = " . shows (greenLabels g) . showString ", greenBody = " . shows (greenBody g) . showString "}")

-- | The handle on a tree's root.
greenOfTree :: SomeTree -> Green
greenOfTree (SomeTree t) = Green t (root t)

-- | The tree of plain data, as a handle on its root.
greenOfView :: View -> Green
greenOfView = greenOfTree . fromView

-- | The grammar labels a node was read under, such as why or what.
greenLabels :: Green -> [Text]
greenLabels (Green t n) = map nameText (T.labels t n)

-- | What a node is, as a view made from the tree when asked.
greenBody :: Green -> Body
greenBody (Green t n)
  | T.isToken t n = Leaf (T.tokenTypeName (T.tokenType t n)) (T.tokenText t n) (T.trivia t n) (T.tokenRole t n)
  | T.isError t n = Error (maybe "" id (T.errorMessage t n)) [Green t c | c <- T.children t n]
  | otherwise = Node (T.kindName (T.kind t n)) (T.nodeUnit t n) [Green t c | c <- T.children t n]

-- | Builds a branch from its children, which are copied into a tree of its own.
node :: [Text] -> Text -> Maybe Unit -> [Green] -> Green
node ls k u kids = greenOfView (VBranch ls k u (map viewOf kids))

-- | Builds a token leaf from its type, text, trivia and role.
leaf :: [Text] -> Text -> Text -> [Trivia] -> Role -> Green
leaf ls ty text trivia role = greenOfView (VToken ls ty text trivia role)

-- | Builds an error node, which later recovery uses to keep an unparsed file whole.
errorNode :: [Text] -> Text -> [Green] -> Green
errorNode ls message kids = greenOfView (VError ls message (map viewOf kids))

viewOf :: Green -> View
viewOf (Green t n) = toView t n

-- | The characters a node covers, trivia included.
greenWidth :: Green -> Int
greenWidth (Green t n) = let (a, b) = T.span t n in T.charOffset t b - T.charOffset t a

-- | Prints a node's source exactly, so that nothing the tree holds is ever lost.
render :: Green -> Text
render (Green t n) = T.render t n

-- | The hash of the exact bytes, which changes with any edit and so tells the presentation apart.
presentationHash :: Green -> Hash
presentationHash (Green t n) = T.presentationHash t n

-- | The Merkle hash of the node's form, made from the digests of its children, with trivia and
-- comments dropped and a unit's own name replaced, so a reformat, a comment edit and a rename of
-- the unit leave it unchanged.
semanticHash :: Green -> Hash
semanticHash (Green t n) = T.semanticHash t n

-- | The first 64 bits of the semantic hash, from the tree's column of them, 0 for a node the form
-- leaves out. Equal prefixes are candidates, to be confirmed by the full hash.
semanticPrefix :: Green -> Word64
semanticPrefix (Green t n) = T.semanticPrefix t n

-- | The hash of the semantic form with every identifier that occurs only inside the node renamed
-- to its first-occurrence index, given the identifier counts of the whole file. It lets the matcher
-- pair a unit that was alpha-renamed, as the semantic hash does not.
shapeHash :: Map.Map (Text, Text) Int -> Green -> Hash
shapeHash counts (Green t n) = T.shapeHash counts t n

-- | The identifiers of a subtree outside comments, each with its number of occurrences.
identifierCounts :: Green -> Map.Map (Text, Text) Int
identifierCounts (Green t n) = T.identifierCounts t n

-- | Whether a node is a comment: read under a comment label, or a token inside a range the
-- language's comment syntax finds as a comment.
isComment :: Green -> Bool
isComment (Green t n) = T.isComment t n

-- | Every unit node of a tree, outermost first, which is what the matcher pairs.
units :: Green -> [(Unit, Green)]
units (Green t n) = [(u, Green t m) | (u, m) <- T.units t n]

-- | Every leaf of a tree in source order.
leaves :: Green -> [Green]
leaves (Green t n) = [Green t m | m <- T.tokens t n]

-- | The token a unit calls itself by: the first identifier in the unit, outside comments, whose
-- text is the unit's name with its qualifier, arity and ordinal dropped.
ownName :: Green -> Maybe (Text, Text)
ownName (Green t n) = T.ownName t n

-- | The kind of the node that holds a file no language profile reads: the file's text as one token
-- below it, with no unit inside. ref:DEC-opaque-files
opaqueKind :: Text
opaqueKind = "#canon/opaque"

-- | The type of the one token an opaque file holds.
opaqueTokenType :: Text
opaqueTokenType = "#canon/text"

-- | The tree of an opaque file: a node of kind "#canon/opaque" with one token holding the whole text.
-- The token has the role of a directive, which the semantic form keeps whatever its text is, even
-- whitespace alone, so nothing in an opaque file is taken for trivia and its semantic hash tells
-- every pair of different texts apart; rendering gives the text back exactly. ref:DEC-opaque-files
opaqueGreen :: Text -> Green
opaqueGreen text = node [] opaqueKind Nothing [leaf [] opaqueTokenType text [] Directive]

-- | Whether a tree is an opaque file's.
isOpaque :: Green -> Bool
isOpaque g = case greenBody g of
  Node kind Nothing [_] -> kind == opaqueKind
  _ -> False

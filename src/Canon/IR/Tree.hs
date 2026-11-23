{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE EmptyDataDecls #-}

-- | The lossless tree of one file, as an abstract value with operations named for what they mean.
--
-- The tree is the full grammar tree: every rule node with the labels it was read under, every token
-- with the trivia before it, and every byte of the file in exactly one token, so a tool can print
-- the file back unchanged. A node has no position and no parent of its own; the tree answers where
-- a node stands and what is above it when asked. Whitespace and the comments the lexer skipped are
-- trivia on the token that follows them, as in Roslyn, and the end of the file's trivia is on the
-- end-of-file token. ref:DEC-lossless-green-tree
--
-- A 'NodeId' names a node of one tree, and the tree's type variable is part of it, as the state
-- token of 'Control.Monad.ST.ST' is: a node of one tree cannot be given to another, and the
-- compiler says so. Equal subtrees are equal by value ('toView'), wherever they stand and however
-- they are held. Nothing in this module's operations depends on how a tree is stored.
-- ref:DEC-data-oriented-tree
--
-- Each node has three hashes, all BLAKE3-256 (Canon.Blake3). The presentation hash is of the node's
-- exact bytes. The semantic hash and the shape hash are of a canonical serialisation of the node's
-- form, which ref:DEC-ir-hash-encoding records: it drops trivia and comments but keeps pragmas,
-- replaces a unit's own name by a marker, and for the shape hash renames the identifiers that occur
-- only inside the node, so that the matcher can tell a rename or a reformat from an edit. The
-- semantic hash is a Merkle hash, made for every node in one bottom-up pass into a column of 64-bit
-- prefixes beside the nodes, with the full digest kept for the root and the units.
module Canon.IR.Tree
  ( -- * Trees and nodes
    Tree
  , SomeTree (..)
  , NodeId
  , root
  , nodeCount
  , tokenCount

    -- * Names
  , Kind
  , TokenType
  , Name
  , kindName
  , tokenTypeName
  , nameText
  , internId

    -- * What a node is
  , kind
  , isToken
  , isError
  , errorMessage
  , labels
  , nodeUnit
  , tokenType
  , tokenText
  , tokenRole
  , trivia

    -- * Where a node stands
  , children
  , parent
  , span
  , textStart
  , position
  , positionAt
  , charOffset
  , render
  , source

    -- * Walks
  , preorder
  , descendants
  , tokens
  , foldPre
  , foldPost
  , foldUnits
  , units

    -- * Hashes
  , Hash (..)
  , hashHex
  , presentationHash
  , semanticHash
  , semanticPrefix
  , sameSemantics
  , shapeHash
  , identifierCounts
  , isComment
  , commentLabels
  , ownName

    -- * Views
  , View (..)
  , toView
  , fromView
  , fromFlat

    -- * Model types
  , Role (..)
  , TriviaKind (..)
  , Trivia (..)
  , Unit (..)
  , Encoding (..)
  , encodeText
  , splitTrivia

    -- * Diagnostics
  , storageSizes
  ) where

import Canon.Blake3 (blake3, hexOf)
import Canon.IR.Layout
import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Builder.Extra as BX
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isSpace)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.Map.Strict as Map
import Data.Bits (shiftL, (.|.))
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.STRef (modifySTRef', newSTRef, readSTRef)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Array as TA
import qualified Data.Text.Encoding as TE
import Data.Text.Internal (Text (..))
import qualified Data.Text.Unsafe as TU
import qualified Data.Vector as BV
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Word (Word32, Word64, Word8)
import Prelude hiding (span)

-- | How a file's bytes were read into the text the tree holds: UTF-8, or Latin-1 when the file is not
-- valid UTF-8, since every byte sequence is Latin-1. The tree keeps the text; the encoding is what
-- turns it back into the file's bytes, so the view stays lossless for every file.
-- ref:DEC-source-encoding
data Encoding = Utf8 | Latin1
  deriving (Eq, Show)

-- | A text as the bytes of a file in an encoding, the inverse of how the file was read. A Latin-1
-- text holds only characters up to U+00FF, because it was made from bytes.
encodeText :: Encoding -> Text -> B.ByteString
encodeText encoding text = case encoding of
  Utf8 -> TE.encodeUtf8 text
  Latin1 -> B.pack (map (fromIntegral . fromEnum) (T.unpack text))

-- | A 32-byte BLAKE3 digest, kept apart from other byte strings so a hash is never confused with
-- source bytes.
newtype Hash = Hash B.ByteString
  deriving (Eq, Ord)

instance Show Hash where
  show = hashHex

-- | A hash as lower-case hexadecimal, for printing and for fixtures.
hashHex :: Hash -> String
hashHex (Hash bytes) = hexOf bytes

-- | A text with a number a tree gave it, so that a name is held once however often it occurs. Two of
-- them are equal when their texts are, whichever trees they came from; the number is only how the
-- tree that made it finds the text.
data Sym tag = Sym {-# UNPACK #-} !Word32 {-# UNPACK #-} !Text

instance Eq (Sym tag) where
  Sym _ a == Sym _ b = a == b

instance Ord (Sym tag) where
  compare (Sym _ a) (Sym _ b) = compare a b

instance Show (Sym tag) where
  showsPrec d (Sym _ t) = showsPrec d t

data KindTag

data TypeTag

data NameTag

-- | What kind of rule a node is, by the grammar's name for it. A token's kind is its type's name.
type Kind = Sym KindTag

-- | What type of token a leaf is, by the lexer's name for it.
type TokenType = Sym TypeTag

-- | A label a node was read under or the kind of a unit, such as why or function.
type Name = Sym NameTag

kindName :: Kind -> Text
kindName (Sym _ t) = t

tokenTypeName :: TokenType -> Text
tokenTypeName (Sym _ t) = t

nameText :: Name -> Text
nameText (Sym _ t) = t

-- | The number the tree that made a name gave it: equal within one tree exactly when the texts are,
-- and meaningless between trees. The numbers of kinds, of token types and of labels are three
-- sequences, so the kind of a token, which is its type's name, is compared by its text.
internId :: Sym tag -> Word32
internId (Sym i _) = i

-- | The tree of one file. Its constructor is hidden; the type variable brands its nodes.
data Tree s = Tree
  { treeLayout :: !Layout
  , treeParents :: U.Vector Word32
  , treeLines :: U.Vector Word32
  , treeAscii :: Bool
  , treeSem :: Sem
  }

-- | The semantic hashes of every node, which one bottom-up pass makes when a hash is first asked
-- for: a parallel column of 64-bit prefixes beside the nodes, with the full 256-bit digest kept only
-- for the root and the units, which are the nodes whose digests are addresses. A node's place in the
-- column is the start of its stored node's chain plus its depth in the chain. A node the form leaves
-- out, and every node below one, has prefix 0. ref:DEC-ir-hash-encoding ref:DEC-data-oriented-tree
data Sem = Sem
  { semOff :: !(U.Vector Word32)
  , semPrefix :: !(U.Vector Word64)
  , semFull :: !(IntMap.IntMap Hash)
  }

-- | A tree of some file, for a caller that does not care which.
data SomeTree = forall s. SomeTree (Tree s)

instance Eq SomeTree where
  SomeTree a == SomeTree b = toView a (root a) == toView b (root b)

instance Show SomeTree where
  showsPrec d (SomeTree a) = showsPrec d (toView a (root a))

-- | A node of one tree: where it is stored and how deep it stands in a collapsed chain. Ids compare
-- in pre-order.
data NodeId s = NodeId {-# UNPACK #-} !Int {-# UNPACK #-} !Int
  deriving (Eq, Ord, Show)

mkTree :: Layout -> Tree s
mkTree ly = t
  where
    t = Tree ly (parentsOf ly) (linesOf (lySource ly)) (T.length (lySource ly) == TU.lengthWord8 (lySource ly)) (buildSem t)

-- | The tree of a flat form. Only the builders call it.
fromFlat :: Flat -> Edits -> H -> SomeTree
fromFlat fl edits top = SomeTree (mkTree (runST (emitFlat fl edits top)))

-- | The node every other lies below.
root :: Tree s -> NodeId s
root _ = NodeId 0 0

-- | How many nodes the tree has, as the full tree counts them.
nodeCount :: Tree s -> Int
nodeCount t = go 0 0
  where
    ly = treeLayout t
    n = U.length (lyKind ly)
    go !i !acc
      | i >= n = acc
      | otherwise = go (i + 1) (acc + chainLength ly i)

-- | How many tokens the tree has, the end-of-file token included.
tokenCount :: Tree s -> Int
tokenCount = U.length . lyTokStart . treeLayout

-- The number of nodes the stored node stands for: one, or the length of its chain.
chainLength :: Layout -> Int -> Int
chainLength ly i
  | isLeafWord w = 1
  | otherwise = let c = payloadOf w in fromIntegral (U.unsafeIndex (lyChainOff ly) (c + 1) - U.unsafeIndex (lyChainOff ly) c)
  where
    w = U.unsafeIndex (lyKind ly) i

wordAt :: Layout -> Int -> Word32
wordAt ly i = U.unsafeIndex (lyKind ly) i
{-# INLINE wordAt #-}

endAt :: Layout -> Int -> Int
endAt ly i = fromIntegral (U.unsafeIndex (lyEnd ly) i)
{-# INLINE endAt #-}

-- | The kind of a node. For a token it is the name of the token's type.
kind :: Tree s -> NodeId s -> Kind
kind t (NodeId i d)
  | isLeafWord w = let ty = typeOf (U.unsafeIndex (lyTokTy ly) (payloadOf w)) in Sym (fromIntegral ty) (lyTypeNames ly BV.! ty)
  | otherwise =
      let c = payloadOf w
          k = fromIntegral (U.unsafeIndex (lyChainKinds ly) (fromIntegral (U.unsafeIndex (lyChainOff ly) c) + d)) :: Int
       in Sym (fromIntegral k) (lyKindNames ly BV.! k)
  where
    ly = treeLayout t
    w = wordAt ly i

-- | Whether a node is a token, which has text and no children.
isToken :: Tree s -> NodeId s -> Bool
isToken t (NodeId i _) = isLeafWord (wordAt (treeLayout t) i)

-- | Whether a node is an error node, which holds the tokens a failed parse could not place.
isError :: Tree s -> NodeId s -> Bool
isError t n = errorMessage t n /= Nothing

-- The cold entry of a node: only the first node of a chain has one.
extraOf :: Tree s -> NodeId s -> Maybe (Word32, Word32)
extraOf t (NodeId i d)
  | d == 0 && hasExtrasWord w = lookupExtra ly i
  | otherwise = Nothing
  where
    ly = treeLayout t
    w = wordAt ly i

-- | An error node's message, which says what the grammar expected where the parse failed.
errorMessage :: Tree s -> NodeId s -> Maybe Text
errorMessage t n = case extraOf t n of
  Just (_, a) | a > 0, AMessage m <- lyAux (treeLayout t) BV.! (fromIntegral a - 1) -> Just m
  _ -> Nothing

-- | The labels a node was read under, such as why or what, in the order written.
labels :: Tree s -> NodeId s -> [Name]
labels t n = case extraOf t n of
  Just (set, _) | set > 0 -> [Sym k (lyNames ly BV.! fromIntegral k) | k <- U.toList (lyLabelSets ly BV.! fromIntegral set)]
  _ -> []
  where
    ly = treeLayout t

-- | The unit a node is, with its kind and name, when extraction found one.
nodeUnit :: Tree s -> NodeId s -> Maybe Unit
nodeUnit t n = case extraOf t n of
  Just (_, a) | a > 0, AUnit k name <- lyAux (treeLayout t) BV.! (fromIntegral a - 1) -> Just (Unit (lyNames (treeLayout t) BV.! fromIntegral k) name)
  _ -> Nothing

-- | The type of a token.
tokenType :: Tree s -> NodeId s -> TokenType
tokenType t n = case kind t n of
  Sym i x -> Sym i x

tokenIndex :: Tree s -> NodeId s -> Int
tokenIndex t (NodeId i _) = payloadOf (wordAt (treeLayout t) i)

-- | A token's text, a slice of the file's text and not a copy of it.
tokenText :: Tree s -> NodeId s -> Text
tokenText t n
  | isToken t n = slice (lySource ly) (fromIntegral (U.unsafeIndex (lyTokStart ly) k)) (fromIntegral (U.unsafeIndex (lyTokLen ly) k))
  | otherwise = T.empty
  where
    ly = treeLayout t
    k = tokenIndex t n

-- | What a token is to the semantic form.
tokenRole :: Tree s -> NodeId s -> Role
tokenRole t n
  | isToken t n = roleOf (U.unsafeIndex (lyTokTy (treeLayout t)) (tokenIndex t n))
  | otherwise = Code

slice :: Text -> Int -> Int -> Text
slice (Text arr off _) from len = Text arr (off + from) len
{-# INLINE slice #-}

-- Where the bytes before token k end: the end of the token before it.
tokenGapStart :: Layout -> Int -> Int
tokenGapStart ly k
  | k <= 0 = 0
  | otherwise = fromIntegral (U.unsafeIndex (lyTokStart ly) (k - 1) + U.unsafeIndex (lyTokLen ly) (k - 1))

-- | The trivia before a token: the whitespace and the comments the lexer skipped, in source order.
trivia :: Tree s -> NodeId s -> [Trivia]
trivia t n
  | not (isToken t n) = []
  | otherwise = case binarySearch (lyTriviaKey ly) (fromIntegral k) of
      Just j -> lyTriviaVal ly BV.! j
      Nothing -> splitTrivia (slice (lySource ly) from (fromIntegral (U.unsafeIndex (lyTokStart ly) k) - from))
  where
    ly = treeLayout t
    k = tokenIndex t n
    from = tokenGapStart ly k

binarySearch :: U.Vector Word32 -> Word32 -> Maybe Int
binarySearch keys target = go 0 (U.length keys)
  where
    go !lo !hi
      | lo >= hi = Nothing
      | otherwise =
          let mid = (lo + hi) `div` 2
              k = U.unsafeIndex keys mid
           in if k == target then Just mid else if k < target then go (mid + 1) hi else go lo mid

-- | The children of a node in source order, which a token has none of. A chain of single-child
-- rules is seen as its nested nodes.
children :: Tree s -> NodeId s -> [NodeId s]
children t (NodeId i d)
  | isLeafWord w = []
  | d + 1 < chainLength ly i = [NodeId i (d + 1)]
  | otherwise = go (i + 1)
  where
    ly = treeLayout t
    w = wordAt ly i
    stop = endAt ly i
    go j
      | j >= stop = []
      | otherwise = NodeId j 0 : go (endAt ly j)

-- | The node a node is a child of, which the root has none of.
parent :: Tree s -> NodeId s -> Maybe (NodeId s)
parent t (NodeId i d)
  | d > 0 = Just (NodeId i (d - 1))
  | i == 0 = Nothing
  | otherwise = let p = fromIntegral (U.unsafeIndex (treeParents t) i) in Just (NodeId p (chainLength (treeLayout t) p - 1))

parentsOf :: Layout -> U.Vector Word32
parentsOf ly = U.create $ do
  let n = U.length (lyKind ly)
  v <- UMV.replicate n 0
  stack <- newSTRef ([] :: [(Int, Int)])
  forM_ [0 .. n - 1] $ \i -> do
    let popTo st = case st of
          ((_, e) : rest) | e <= i -> popTo rest
          _ -> st
    st <- popTo <$> readSTRef stack
    case st of
      ((p, _) : _) -> UMV.unsafeWrite v i (fromIntegral p)
      [] -> pure ()
    stackWrite stack ((i, endAt ly i) : st)
  pure v
  where
    stackWrite ref st = modifySTRef' ref (const st)

-- The first and last token below a stored node.
firstToken, lastToken :: Layout -> Int -> Maybe Int
firstToken ly i = go i
  where
    stop = endAt ly i
    go j
      | j >= stop = Nothing
      | isLeafWord (wordAt ly j) = Just (payloadOf (wordAt ly j))
      | otherwise = go (j + 1)
lastToken ly i = go (endAt ly i - 1)
  where
    go j
      | j < i = Nothing
      | isLeafWord (wordAt ly j) = Just (payloadOf (wordAt ly j))
      | otherwise = go (j - 1)

-- | Where a node's bytes lie in the file, as byte offsets from the start to one past the end: its
-- first token's trivia and its last token's text. A node with no token is empty, at the end of the
-- token before it.
span :: Tree s -> NodeId s -> (Int, Int)
span t (NodeId i _) = case (firstToken ly i, lastToken ly i) of
  (Just f, Just l) -> (tokenGapStart ly f, fromIntegral (U.unsafeIndex (lyTokStart ly) l + U.unsafeIndex (lyTokLen ly) l))
  _ -> let p = before (i - 1) in (p, p)
  where
    ly = treeLayout t
    before j
      | j < 0 = 0
      | isLeafWord (wordAt ly j) = let k = payloadOf (wordAt ly j) in fromIntegral (U.unsafeIndex (lyTokStart ly) k + U.unsafeIndex (lyTokLen ly) k)
      | otherwise = before (j - 1)

-- | Where a node's first token starts, after its trivia, which is where an editor would put a
-- cursor on it, as a byte offset.
textStart :: Tree s -> NodeId s -> Int
textStart t n@(NodeId i _) = case firstToken (treeLayout t) i of
  Just f -> fromIntegral (U.unsafeIndex (lyTokStart (treeLayout t)) f)
  Nothing -> fst (span t n)

-- | The number of characters before a byte offset.
charOffset :: Tree s -> Int -> Int
charOffset t b
  | treeAscii t = b
  | otherwise = T.length (TU.takeWord8 b (lySource (treeLayout t)))

-- | The one-based line and column, counted in characters, of a node's first token.
position :: Tree s -> NodeId s -> (Int, Int)
position t n = positionAt t (textStart t n)

-- | The one-based line and column, counted in characters, of a byte offset.
positionAt :: Tree s -> Int -> (Int, Int)
positionAt t b = (line + 1, 1 + charsBetween)
  where
    starts = treeLines t
    line = upperBound 0 (U.length starts) - 1
    upperBound !lo !hi
      | lo >= hi = lo
      | otherwise = let mid = (lo + hi) `div` 2 in if fromIntegral (U.unsafeIndex starts mid) <= b then upperBound (mid + 1) hi else upperBound lo mid
    lineStart = fromIntegral (U.unsafeIndex starts (max 0 line))
    charsBetween
      | treeAscii t = b - lineStart
      | otherwise = T.length (TU.takeWord8 (b - lineStart) (TU.dropWord8 lineStart (lySource (treeLayout t))))

-- The byte offsets at which a line starts.
linesOf :: Text -> U.Vector Word32
linesOf (Text arr off len) = U.fromList (0 : [fromIntegral (i + 1) | i <- [0 .. len - 1], TA.unsafeIndex arr (off + i) == 10])

-- | A node's source text exactly, trivia included, a slice of the file's text.
render :: Tree s -> NodeId s -> Text
render t n = slice (lySource (treeLayout t)) a (b - a)
  where
    (a, b) = span t n

-- | The text of the file the tree is of.
source :: Tree s -> Text
source = lySource . treeLayout

-- | A node and every node below it, in pre-order.
preorder :: Tree s -> NodeId s -> [NodeId s]
preorder t n = n : concatMap (preorder t) (children t n)

-- | Every node below a node, in pre-order.
descendants :: Tree s -> NodeId s -> [NodeId s]
descendants t n = concatMap (preorder t) (children t n)

-- | The tokens at or below a node, in source order.
tokens :: Tree s -> NodeId s -> [NodeId s]
tokens t n
  | isToken t n = [n]
  | otherwise = concatMap (tokens t) (children t n)

-- | Folds over a node and the nodes below it in pre-order, each before its children.
foldPre :: (b -> NodeId s -> b) -> b -> Tree s -> NodeId s -> b
foldPre f z t n = foldl' f z (preorder t n)

-- | Folds a tree bottom-up: each node is given its children's results.
foldPost :: (NodeId s -> [b] -> b) -> Tree s -> NodeId s -> b
foldPost f t n = f n (map (foldPost f t) (children t n))

-- | Folds over the units at or below a node, outermost first.
foldUnits :: (b -> Unit -> NodeId s -> b) -> b -> Tree s -> NodeId s -> b
foldUnits f z t n = foldl' (\acc (u, m) -> f acc u m) z (units t n)

-- | Every unit node at or below a node, outermost first, which is what the matcher pairs.
units :: Tree s -> NodeId s -> [(Unit, NodeId s)]
units t n = [(u, n) | Just u <- [nodeUnit t n]] ++ concatMap (units t) (children t n)

-- | The grammar labels whose subtrees are canonical comments: the Why of a unit, an orphan comment
-- and the file's own comment. They are documentation that canon vets apart from the code, so the
-- semantic form leaves them out. ref:DEC-ir-hash-encoding
commentLabels :: [Text]
commentLabels = ["why", "orphan", "file"]

-- | Whether a node is a comment: read under a comment label, or a token inside a range the
-- language's comment syntax finds as a comment. The hidden channel alone does not make a comment,
-- because a pragma is on it too.
isComment :: Tree s -> NodeId s -> Bool
isComment t n = any ((`elem` commentLabels) . nameText) (labels t n) || (isToken t n && tokenRole t n == Comment)

-- | The identifiers of a subtree outside comments, each with its number of occurrences, which is
-- how the shape hash tells an identifier local to a unit from one the rest of the file uses.
identifierCounts :: Tree s -> NodeId s -> Map.Map (Text, Text) Int
identifierCounts t n = Map.fromListWith (+) [(key, 1) | key <- identifierOccurrences t n]

identifierOccurrences :: Tree s -> NodeId s -> [(Text, Text)]
identifierOccurrences t n
  | isComment t n = []
  | isToken t n = [(tokenTypeName (tokenType t n), tokenText t n) | tokenRole t n == Identifier]
  | otherwise = concatMap (identifierOccurrences t) (children t n)

firstOccurrences :: Tree s -> NodeId s -> [(Text, Text)]
firstOccurrences t n = go Map.empty (identifierOccurrences t n)
  where
    go _ [] = []
    go seen (key : rest)
      | Map.member key seen = go seen rest
      | otherwise = key : go (Map.insert key () seen) rest

-- | The token a unit calls itself by: the first identifier in the unit, outside comments, whose
-- text is the unit's name with its qualifier, arity and ordinal dropped. A unit whose name is not
-- one identifier, such as an operator or an instance head, has none, and its name stays in the
-- hash. ref:DEC-ir-hash-encoding
ownName :: Tree s -> NodeId s -> Maybe (Text, Text)
ownName t n = case nodeUnit t n of
  Just u | wanted <- plainName (unitName u), not (T.null wanted) -> listToMaybe [key | key@(_, text) <- identifierOccurrences t n, text == wanted]
  _ -> Nothing
  where
    plainName name = T.takeWhile (\c -> isAlphaNum c || c `elem` ("_'$" :: String)) (T.takeWhileEnd (/= '.') (fst (T.breakOn "/" (fst (T.breakOn "#" name)))))

-- | The hash of the exact bytes, which changes with any edit and so tells the presentation apart.
presentationHash :: Tree s -> NodeId s -> Hash
presentationHash t n = Hash (blake3 (TE.encodeUtf8 (render t n)))

-- | The Merkle hash of a node's form: BLAKE3 over a domain string, the node's tag, kind, labels and
-- unit byte, then the 32-byte digests of its children that the form keeps, then the closing tag. A
-- token's digest is of its labels, type and text in the same domain. Trivia and comments leave the
-- form, so a reformat and a comment edit leave the hash alone, and a unit's own name, wherever it
-- stands in the unit as the first identifier's text, is replaced by a marker in the hash of every
-- node of that unit, a nested unit resetting it to its own name, so a rename of the unit leaves the
-- hash of its body alone. The root's and the units' digests are held; any other node's is made
-- from its subtree when asked. ref:DEC-ir-hash-encoding
semanticHash :: Tree s -> NodeId s -> Hash
semanticHash t n@(NodeId i d) = case IntMap.lookup i (semFull (treeSem t)) of
  Just h | d == 0 -> h
  _ -> Hash (fromMaybe emptyDigest (runST (merkle t (\_ _ -> pure ()) (enclosingName t n) n)))

-- | The first 64 bits of a node's semantic digest, from the column the tree holds beside its nodes,
-- and 0 for a node the form leaves out. Two equal prefixes are only a candidate for equal forms:
-- 'sameSemantics' settles it by the full digests, and a caller that matches on the prefix alone must
-- be one whose answer a collision cannot change. A digest whose prefix is 0 has it written as 1,
-- so that 0 stays the mark of a node with no form.
semanticPrefix :: Tree s -> NodeId s -> Word64
semanticPrefix t (NodeId i d) = U.unsafeIndex (semPrefix sem) (fromIntegral (U.unsafeIndex (semOff sem) i) + d)
  where
    sem = treeSem t

-- | Whether two nodes, of any two trees, have the same semantic form: the prefixes in the column
-- first, which settle every pair of nodes with a form that differs, and the full digests for the
-- rest. A prefix of 0 says nothing, as the node is left out of the form or lies in a part that is.
sameSemantics :: Tree s -> NodeId s -> Tree r -> NodeId r -> Bool
sameSemantics a x b y
  | pa /= 0 && pb /= 0 && pa /= pb = False
  | otherwise = semanticHash a x == semanticHash b y
  where
    pa = semanticPrefix a x
    pb = semanticPrefix b y

-- The name the nearest unit above a node, the node not included, calls itself by.
enclosingName :: Tree s -> NodeId s -> Maybe (Text, Text)
enclosingName t n = case parent t n of
  Nothing -> Nothing
  Just p -> case nodeUnit t p of
    Just _ -> ownName t p
    Nothing -> enclosingName t p

semanticDomain :: Text
semanticDomain = "canon-ir-semantic-2"

-- The hash of a form with nothing in it.
emptyDigest :: B.ByteString
emptyDigest = blake3 (strictBytes (string semanticDomain))

prefixOf :: B.ByteString -> Word64
prefixOf bytes = case B.foldl' (\acc b -> (acc `shiftL` 8) .|. fromIntegral b) 0 (B.take 8 bytes) of
  0 -> 1
  p -> p

-- One bottom-up pass over the whole tree that fills the column: each node's digest is made from its
-- children's, which the recursion returns, so only the digests of the children of the nodes on the
-- path being walked are alive at a time and the column holds the prefixes. The root and every unit
-- also keep their full digests.
buildSem :: Tree s -> Sem
buildSem t = runST $ do
  let ly = treeLayout t
      stored = U.length (lyKind ly)
      off = U.scanl' (+) 0 (U.generate stored (fromIntegral . chainLength ly)) :: U.Vector Word32
  column <- UMV.replicate (fromIntegral (U.last off)) 0
  full <- newSTRef IntMap.empty
  let record n@(NodeId i d) result = case result of
        Nothing -> pure ()
        Just digest' -> do
          UMV.unsafeWrite column (fromIntegral (U.unsafeIndex off i) + d) (prefixOf digest')
          when (d == 0 && (i == 0 || nodeUnit t n /= Nothing)) (modifySTRef' full (IntMap.insert i (Hash digest')))
  _ <- merkle t record Nothing (root t)
  frozen <- U.unsafeFreeze column
  Sem off frozen <$> readSTRef full

-- The Merkle digest of a node under the name its enclosing unit calls itself by, reporting each
-- node's digest to a function as it is made. A subtree read as a comment is left out whole and is
-- not walked.
merkle :: Tree s -> (NodeId s -> Maybe B.ByteString -> ST st ()) -> Maybe (Text, Text) -> NodeId s -> ST st (Maybe B.ByteString)
merkle t record = visit
  where
    visit outer n
      | isComment t n = pure Nothing
      | otherwise = do
          let self = case nodeUnit t n of
                Just _ -> ownName t n
                Nothing -> outer
          result <-
            if isToken t n
              then pure (leafDigest self n)
              else do
                kids <- mapM (visit self) (children t n)
                pure (branchDigest n (catMaybes kids) (null kids))
          record n result
          pure result
    leafDigest self n =
      let text = tokenText t n
          role = tokenRole t n
       in if role == Code && not (T.null text) && T.all isSpace text
            then Nothing
            else Just (digestOf (labelsB t n <> selfLeaf self (tokenTypeName (tokenType t n)) text role))
    branchDigest n kept childless
      | null kept && not childless = Nothing
      | otherwise = Just (digestOf (opening n <> foldMap BB.byteString kept <> BB.word8 tagClose))
    opening n
      | isError t n = BB.word8 tagError <> labelsB t n
      | otherwise = BB.word8 tagOpen <> string (kindName (kind t n)) <> labelsB t n <> unitPart (nodeUnit t n)
    digestOf form = blake3 (strictBytes (string semanticDomain <> form))

selfLeaf :: Maybe (Text, Text) -> Text -> Text -> Role -> BB.Builder
selfLeaf self ty text role = case self of
  Just (sty, stext)
    | role == Identifier, ty == sty, text == stext -> selfMarker ty
    | role == Directive -> BB.word8 tagDirective <> string ty <> string (replaceWord stext text)
  _ -> plainLeaf ty text role

labelsB :: Tree s -> NodeId s -> BB.Builder
labelsB t n = let ls = labels t n in varint (length ls) <> foldMap (string . nameText) ls

unitPart :: Maybe Unit -> BB.Builder
unitPart unit = case unit of
  Nothing -> BB.word8 0
  Just u -> BB.word8 1 <> string (unitKind u)

-- | The hash of the semantic form with every identifier that occurs only inside the node renamed
-- to its first-occurrence index, given the identifier counts of the whole file. It lets the matcher
-- pair a unit that was alpha-renamed, as the semantic hash does not.
shapeHash :: Map.Map (Text, Text) Int -> Tree s -> NodeId s -> Hash
shapeHash fileCounts t n = digest "canon-ir-shape-1" (encode t leafOf n)
  where
    self = ownName t n
    inside = identifierCounts t n
    locals = [key | key <- firstOccurrences t n, Just key /= self, Map.lookup key fileCounts == Map.lookup key inside]
    index = Map.fromList (zip locals [0 :: Int ..])
    leafOf ty text role
      | role == Identifier, Just (ty, text) == self = selfMarker ty
      | role == Identifier, Just i <- Map.lookup (ty, text) index = BB.word8 tagRenamed <> string ty <> varint i
      | role == Directive, Just (_, stext) <- self = BB.word8 tagDirective <> string ty <> string (replaceWord stext text)
      | otherwise = plainLeaf ty text role

-- The form's tags: a node opens with one and closes with another, so the stream needs no counts.
tagOpen, tagClose, tagToken, tagSelf, tagRenamed, tagError, tagDirective :: Word8
tagOpen = 1
tagClose = 2
tagToken = 3
tagSelf = 4
tagRenamed = 5
tagError = 6
tagDirective = 7

-- | The serialisation of a node's form: the grammar labels and the node kind, with the unit's kind
-- where it is a unit, then its children between an open and a close tag, a token as its type and
-- text, and a name the caller replaces as the caller says. A token that is only whitespace, as a
-- layout token such as a newline is, is left out like trivia, and so is a branch left empty by that. A subtree read as a comment is left
-- out whole. Every string is its UTF-8 length as a LEB128 integer, then the bytes, so no two
-- different forms serialise alike. ref:DEC-ir-hash-encoding
encode :: Tree s -> (Text -> Text -> Role -> BB.Builder) -> NodeId s -> BB.Builder
encode t leafOf g = maybe mempty id (form g)
  where
    form n
      | isComment t n = Nothing
      | isToken t n =
          let text = tokenText t n
              role = tokenRole t n
           in if role == Code && not (T.null text) && T.all isSpace text then Nothing else Just (labelsB t n <> leafOf (tokenTypeName (tokenType t n)) text role)
      | isError t n = branch (children t n) (BB.word8 tagError <> labelsB t n)
      | otherwise = branch (children t n) (BB.word8 tagOpen <> string (kindName (kind t n)) <> labelsB t n <> unitPart (nodeUnit t n))
    -- A branch whose children all leave the form, as one holding only a newline does, leaves it
    -- too, so that where layout puts whitespace never changes the form.
    branch kids opening = case [k | Just k <- map form kids] of
      [] | not (null kids) -> Nothing
      parts -> Just (opening <> mconcat parts <> BB.word8 tagClose)

plainLeaf :: Text -> Text -> Role -> BB.Builder
plainLeaf ty text _ = BB.word8 tagToken <> string ty <> string text

-- | A directive's text with the unit's own name, wherever it stands as a whole word, replaced by a
-- marker character, so that a pragma naming the unit, such as INLINE, survives a rename.
replaceWord :: Text -> Text -> Text
replaceWord name = T.concat . map (\w -> if w == name then "\SOH" else w) . T.groupBy (\a b -> wordChar a == wordChar b)
  where
    wordChar c = isAlphaNum c || c `elem` ("_'$" :: String)

selfMarker :: Text -> BB.Builder
selfMarker ty = BB.word8 tagSelf <> string ty

string :: Text -> BB.Builder
string text = let bytes = TE.encodeUtf8 text in varint (B.length bytes) <> BB.byteString bytes

varint :: Int -> BB.Builder
varint n
  | n < 128 = BB.word8 (fromIntegral n)
  | otherwise = BB.word8 (fromIntegral (n `mod` 128) + 128) <> varint (n `div` 128)

-- | A domain string, then the form, so a semantic hash and a shape hash of one form differ.
digest :: Text -> BB.Builder -> Hash
digest domain form = Hash (blake3 (strictBytes (string domain <> form)))

-- | The bytes a builder writes, in a small first buffer: a node's form is a hundred bytes or so, and
-- the usual buffer of a few kilobytes would cost more than the hash of it, node after node.
strictBytes :: BB.Builder -> B.ByteString
strictBytes = BL.toStrict . BX.toLazyByteStringWith (BX.safeStrategy 192 BX.smallChunkSize) BL.empty

-- | A subtree as plain nested data: what a node is, with its children in order. It is the same
-- tree 'fromView' reads back, so a tree can be written out, compared and rebuilt without knowing how
-- it is held.
data View
  = VBranch [Text] Text (Maybe Unit) [View]
  | VToken [Text] Text Text [Trivia] Role
  | VError [Text] Text [View]
  deriving (Eq, Show)

-- | The plain data of a subtree.
toView :: Tree s -> NodeId s -> View
toView t n
  | isToken t n = VToken ls (tokenTypeName (tokenType t n)) (tokenText t n) (trivia t n) (tokenRole t n)
  | isError t n = VError ls (maybe "" id (errorMessage t n)) kids
  | otherwise = VBranch ls (kindName (kind t n)) (nodeUnit t n) kids
  where
    ls = map nameText (labels t n)
    kids = map (toView t) (children t n)

-- | The tree of plain data. Each token's trivia is kept as given: a tree read from a parse has the
-- trivia that cutting its gap gives, and any other is held in a side table.
fromView :: View -> SomeTree
fromView view = runST $ do
  fb <- newFB 64 64
  pieces <- newSTRef ([] :: [Text])
  cursor <- newSTRef (0 :: Int)
  tags <- newSTRef (IntMap.empty :: IntMap.IntMap Aux)
  let nameIds = mapM (intern (fbNames fb))
      walk v = case v of
        VBranch ls k u kids -> do
          kid <- intern (fbKinds fb) k
          lids <- nameIds ls
          i <- openBranch fb kid lids
          forM_ u $ \unit -> do
            uk <- intern (fbNames fb) (unitKind unit)
            modifySTRef' tags (IntMap.insert i (AUnit uk (unitName unit)))
          mapM_ walk kids
          closeNode fb i
        VError ls message kids -> do
          lids <- nameIds ls
          i <- openError fb message lids
          mapM_ walk kids
          closeNode fb i
        VToken ls ty text trivia' role -> do
          lids <- nameIds ls
          tid <- intern (fbTypes fb) ty
          start <- readSTRef cursor
          let gap = T.concat (map triviaText trivia')
              from = start + TU.lengthWord8 gap
              len = TU.lengthWord8 text
              explicit = if splitTrivia gap == trivia' then Nothing else Just trivia'
          modifySTRef' pieces (\ps -> text : gap : ps)
          modifySTRef' cursor (const (from + len))
          k <- pushToken fb from len tid role explicit
          leafNode fb k lids
  walk view
  src <- T.concat . reverse <$> readSTRef pieces
  fl <- finishFlat fb src
  edits <- readSTRef tags
  pure (fromFlat fl (Edits edits IntMap.empty IntMap.empty) (HN 0))

-- | The sizes in bytes of what a tree holds, array by array, and the numbers of nodes and tokens
-- they are indexed by, for measuring: how many stored nodes, how many tokens and how many bytes in
-- each array, side tables and source included.
storageSizes :: Tree s -> [(String, Int, Int)]
storageSizes t =
  [ ("kind (stored nodes)", nodes, 4 * nodes)
  , ("end (stored nodes)", nodes, 4 * nodes)
  , ("token start", toks, 4 * toks)
  , ("token length", toks, 4 * toks)
  , ("token type and role", toks, 4 * toks)
  , ("side-table keys, label sets, aux", U.length (lyExtraKey ly), 12 * U.length (lyExtraKey ly))
  , ("chain table", U.length (lyChainKinds ly), 4 * (U.length (lyChainKinds ly) + U.length (lyChainOff ly)))
  , ("source bytes", TU.lengthWord8 (lySource ly), TU.lengthWord8 (lySource ly))
  ]
  where
    ly = treeLayout t
    nodes = U.length (lyKind ly)
    toks = U.length (lyTokStart ly)

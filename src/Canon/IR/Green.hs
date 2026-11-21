-- | The lossless green tree is the repository's one representation of a file: every byte of the
-- source belongs to exactly one leaf, so a tool can print the file back unchanged, and a node
-- carries no position and no parent, so equal subtrees are equal values wherever they stand.
-- Whitespace and the comments the lexer skipped are trivia on the token that follows them, as in
-- Roslyn, and the end of the file's trivia is on the end-of-file token. ref:DEC-lossless-green-tree
--
-- Each node has three hashes, all BLAKE3-256 (Canon.Blake3). The presentation hash is of the
-- node's exact bytes. The semantic hash and the shape hash are of a canonical serialisation of the
-- node's form, which ref:DEC-ir-hash-encoding records: it drops trivia and comments but keeps
-- pragmas, replaces a unit's own name by a marker, and for the shape hash renames the identifiers
-- that occur only inside the node, so that the matcher can tell a rename or a reformat from an edit.
module Canon.IR.Green
  ( Green (..)
  , Body (..)
  , Trivia (..)
  , TriviaKind (..)
  , Unit (..)
  , Hash (..)
  , Role (..)
  , Encoding (..)
  , encodeText
  , node
  , leaf
  , errorNode
  , render
  , hashHex
  , presentationHash
  , semanticHash
  , shapeHash
  , identifierCounts
  , isComment
  , commentLabels
  , units
  , leaves
  , greenWidth
  , ownName
  ) where

import Canon.Blake3 (blake3, hexOf)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isSpace)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Word (Word8)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB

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

-- | Whether skipped source is whitespace or something else the lexer discarded, which is a comment
-- unless the language skips other text.
data TriviaKind = Whitespace | Skipped
  deriving (Eq, Ord, Show)

-- | A run of source bytes the parser did not read. A gap is cut into its leading whitespace, its
-- core from the first to the last non-whitespace character, and its trailing whitespace, so a
-- comment that holds spaces stays one piece.
data Trivia = Trivia
  { triviaKind :: TriviaKind
  , triviaText :: Text
  }
  deriving (Eq, Show)

-- | What the extraction labels say a node is: the unit kind, such as function, and the unit's name,
-- so that the matcher can pair units and the hash can replace the name. ref:DEC-lossless-green-tree
data Unit = Unit
  { unitKind :: Text
  , unitName :: Text
  }
  deriving (Eq, Ord, Show)

-- | What a leaf is to the semantic form: ordinary code, a name the grammar treats as an identifier,
-- a comment, or a hidden-channel token that is not a comment, such as a pragma or a preprocessor
-- directive, which changes what the program means and so stays in the form. ref:DEC-ir-hash-encoding
data Role = Code | Identifier | Comment | Directive
  deriving (Eq, Ord, Show)

-- | What a node is. A branch is a rule with its optional unit tag and children, a leaf is a token
-- with its type, its source text, its leading trivia and its role; an error wraps the tokens a failed parse could
-- not place, and is only a constructor until recovery builds it. ref:DEC-lossless-green-tree
data Body
  = Node Text (Maybe Unit) [Green]
  | Leaf Text Text [Trivia] Role
  | Error Text [Green]
  deriving (Eq, Show)

-- | What is worked out once per node and shared, so that asking a node for its hash again costs
-- nothing: its width in characters and its two stored hashes.
data Cached = Cached
  { cachedWidth :: Int
  , cachedPresentation :: Hash
  , cachedSemantic :: Hash
  }

instance Eq Cached where
  _ == _ = True

instance Show Cached where
  show _ = "_"

-- | A green node: the grammar labels it was read under, such as why or what, its body, and its
-- cached width and hashes. It has no position and no parent. ref:DEC-lossless-green-tree
data Green = Green
  { greenLabels :: [Text]
  , greenBody :: Body
  , greenCached :: Cached
  }
  deriving (Eq, Show)

-- | Builds a node, tying the cached values to the node so they are computed only when asked for.
make :: [Text] -> Body -> Green
make labels body = self
  where
    self = Green labels body (Cached width (presentationOf self) (semanticOf self))
    width = case body of
      Node _ _ kids -> sum (map greenWidth kids)
      Error _ kids -> sum (map greenWidth kids)
      Leaf _ text trivia _ -> T.length text + sum (map (T.length . triviaText) trivia)

-- | Builds a branch, because a hash cached in a node must be the node's own.
node :: [Text] -> Text -> Maybe Unit -> [Green] -> Green
node labels kind unit kids = make labels (Node kind unit kids)

-- | Builds a token leaf from its type, text, trivia and role.
leaf :: [Text] -> Text -> Text -> [Trivia] -> Role -> Green
leaf labels ty text trivia role = make labels (Leaf ty text trivia role)

-- | Builds an error node, which later recovery uses to keep an unparsed file whole.
errorNode :: [Text] -> Text -> [Green] -> Green
errorNode labels message kids = make labels (Error message kids)

-- | The characters a node covers, trivia included, which the red view adds up to find offsets.
greenWidth :: Green -> Int
greenWidth = cachedWidth . greenCached

-- | Prints a node's source exactly, so that nothing the tree holds is ever lost.
render :: Green -> Text
render = TL.toStrict . TB.toLazyText . renderB

renderB :: Green -> TB.Builder
renderB g = case greenBody g of
  Node _ _ kids -> foldMap renderB kids
  Error _ kids -> foldMap renderB kids
  Leaf _ text trivia _ -> foldMap (TB.fromText . triviaText) trivia <> TB.fromText text

-- | The hash of the exact bytes, which changes with any edit and so tells the presentation apart.
presentationHash :: Green -> Hash
presentationHash = cachedPresentation . greenCached

presentationOf :: Green -> Hash
presentationOf g = Hash (blake3 (TE.encodeUtf8 (render g)))

-- | The hash of the node's form with trivia and comments dropped and a unit's own name replaced, so
-- a reformat, a comment edit and a rename of the unit leave it unchanged.
semanticHash :: Green -> Hash
semanticHash = cachedSemantic . greenCached

semanticOf :: Green -> Hash
semanticOf g = digest "canon-ir-semantic-1" (encode (selfLeaf (ownName g)) g)
  where
    selfLeaf self ty text role = case self of
      Just (sty, stext)
        | role == Identifier, ty == sty, text == stext -> selfMarker ty
        | role == Directive -> BB.word8 tagDirective <> string ty <> string (replaceWord stext text)
      _ -> plainLeaf ty text role

-- | The hash of the semantic form with every identifier that occurs only inside the node renamed
-- to its first-occurrence index, given the identifier counts of the whole file. It lets the matcher
-- pair a unit that was alpha-renamed, as the semantic hash does not.
shapeHash :: Map.Map (Text, Text) Int -> Green -> Hash
shapeHash fileCounts g = digest "canon-ir-shape-1" (encode leafOf g)
  where
    self = ownName g
    inside = identifierCounts g
    locals = [key | key <- firstOccurrences g, Just key /= self, Map.lookup key fileCounts == Map.lookup key inside]
    index = Map.fromList (zip locals [0 :: Int ..])
    leafOf ty text role
      | role == Identifier, Just (ty, text) == self = selfMarker ty
      | role == Identifier, Just i <- Map.lookup (ty, text) index = BB.word8 tagRenamed <> string ty <> varint i
      | role == Directive, Just (_, stext) <- self = BB.word8 tagDirective <> string ty <> string (replaceWord stext text)
      | otherwise = plainLeaf ty text role

-- | The identifiers of a subtree outside comments, each with its number of occurrences, which is
-- how the shape hash tells an identifier local to a unit from one the rest of the file uses.
identifierCounts :: Green -> Map.Map (Text, Text) Int
identifierCounts g = Map.fromListWith (+) [(key, 1) | key <- identifierOccurrences g]

identifierOccurrences :: Green -> [(Text, Text)]
identifierOccurrences g
  | isComment g = []
  | otherwise = case greenBody g of
      Node _ _ kids -> concatMap identifierOccurrences kids
      Error _ kids -> concatMap identifierOccurrences kids
      Leaf ty text _ role -> [(ty, text) | role == Identifier]

firstOccurrences :: Green -> [(Text, Text)]
firstOccurrences g = go Map.empty (identifierOccurrences g)
  where
    go _ [] = []
    go seen (key : rest)
      | Map.member key seen = go seen rest
      | otherwise = key : go (Map.insert key () seen) rest

-- | The grammar labels whose subtrees are canonical comments: the Why of a unit, an orphan comment
-- and the file's own comment. They are documentation that canon vets apart from the code, so the
-- semantic form leaves them out. ref:DEC-ir-hash-encoding
commentLabels :: [Text]
commentLabels = ["why", "orphan", "file"]

-- | Whether a node is a comment: read under a comment label, or a token inside a range the
-- language's comment syntax finds as a comment. The hidden channel alone does not make a comment,
-- because a pragma is on it too.
isComment :: Green -> Bool
isComment g = any (`elem` commentLabels) (greenLabels g) || case greenBody g of
  Leaf _ _ _ role -> role == Comment
  _ -> False

-- | Every unit node of a tree, outermost first, which is what the matcher pairs.
units :: Green -> [(Unit, Green)]
units g = case greenBody g of
  Node _ (Just u) kids -> (u, g) : concatMap units kids
  Node _ Nothing kids -> concatMap units kids
  Error _ kids -> concatMap units kids
  Leaf {} -> []

-- | Every leaf of a tree in source order.
leaves :: Green -> [Green]
leaves g = case greenBody g of
  Node _ _ kids -> concatMap leaves kids
  Error _ kids -> concatMap leaves kids
  Leaf {} -> [g]

-- | The token a unit calls itself by: the first identifier in the unit, outside comments, whose
-- text is the unit's name with its qualifier, arity and ordinal dropped. A unit whose name is not
-- one identifier, such as an operator or an instance head, has none, and its name stays in the
-- hash. ref:DEC-ir-hash-encoding
ownName :: Green -> Maybe (Text, Text)
ownName g = case greenBody g of
  Node _ (Just u) _ | wanted <- plainName (unitName u), not (T.null wanted) -> listToMaybe [key | key@(_, text) <- identifierOccurrences g, text == wanted]
  _ -> Nothing
  where
    plainName name = T.takeWhile (\c -> isAlphaNum c || c `elem` ("_'$" :: String)) (T.takeWhileEnd (/= '.') (fst (T.breakOn "/" (fst (T.breakOn "#" name)))))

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
encode :: (Text -> Text -> Role -> BB.Builder) -> Green -> BB.Builder
encode leafOf g = maybe mempty id (form g)
  where
    form n
      | isComment n = Nothing
      | otherwise = case greenBody n of
          Node kind unit kids -> branch kids (BB.word8 tagOpen <> string kind <> labels n <> unitPart unit)
          Error _ kids -> branch kids (BB.word8 tagError <> labels n)
          Leaf ty text _ role
            | role == Code, not (T.null text), T.all isSpace text -> Nothing
            | otherwise -> Just (labels n <> leafOf ty text role)
    -- A branch whose children all leave the form, as one holding only a newline does, leaves it
    -- too, so that where layout puts whitespace never changes the form.
    branch kids opening = case [k | Just k <- map form kids] of
      [] | not (null kids) -> Nothing
      parts -> Just (opening <> mconcat parts <> BB.word8 tagClose)
    labels n = varint (length (greenLabels n)) <> foldMap string (greenLabels n)
    unitPart unit = case unit of
      Nothing -> BB.word8 0
      Just u -> BB.word8 1 <> string (unitKind u)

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
digest domain form = Hash (blake3 (BL.toStrict (BB.toLazyByteString (string domain <> form))))

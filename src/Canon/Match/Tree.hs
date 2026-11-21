-- | The matcher's view of a file: a tree of nodes that carries only what matching needs, the kind
-- of each node, its token text, the unit it is, and a semantic and a shape hash, so the same
-- matcher serves the lossless green tree (Canon.IR.Green) and a tree read from the text of a unit,
-- which is what the replay harness holds. Hashes are 64-bit mixes here, not BLAKE3, because every
-- node of every changed file is hashed and a collision costs one wrong candidate, never an
-- identity: the registry's addresses stay the green tree's. ref:DEC-matcher-node-passes
module Canon.Match.Tree
  ( Raw (..)
  , leafRaw
  , branchRaw
  , Tree (..)
  , treeOfRaw
  , rawOfGreen
  , maskOwnNames
  , rawSize
  , Address (..)
  , rawAddress
  , rawUnits
  , renderRaw
  , parseRaw
  , plainName
  , Forest (..)
  , Node (..)
  , forestOf
  , nodeAt
  , forestSize
  , isLeaf
  , contains
  , ancestors
  , filePath
  , unitNodes
  , descendantsOf
  ) where

import Canon.Blake3 (blake3Hex)
import Canon.IR.Green (Green, Role (..), Unit (..), greenBody, hashHex, isComment)
import qualified Canon.IR.Green as G
import Data.Bits (shiftR, xor)
import Data.Char (isAlphaNum, isSpace, ord)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Data.Word (Word64)

-- | A tree as a reader builds it, before hashing: a node's kind, its token text when it is a
-- token, whether that token is a name the language lets a program rename, the unit it is, a tag a
-- caller uses to find the unit again, its children, and, for a unit read from a green tree, the
-- green node's semantic hash as lower-case hexadecimal, which is the unit's address and is empty
-- for a unit read from text. A node without children is a leaf.
data Raw = Raw
  { rawKind :: Text
  , rawText :: Text
  , rawWord :: Bool
  , rawUnit :: Maybe (Text, Text)
  , rawTag :: Int
  , rawKids :: [Raw]
  , rawAddr :: Text
  }
  deriving (Eq, Show)

-- | A token: its kind, its text, and whether it is a renameable name.
leafRaw :: Text -> Text -> Bool -> Raw
leafRaw kind text isName = Raw kind text isName Nothing (-1) [] T.empty

-- | A branch of a kind with children.
branchRaw :: Text -> [Raw] -> Raw
branchRaw kind kids = Raw kind T.empty False Nothing (-1) kids T.empty

-- | A hashed tree. The semantic hash covers kind, token text and children, with each unit's own
-- name already masked, so a rename or a reformat leaves it alone. The shape hash also renames
-- every name that occurs only inside the node, given the file's counts, so an alpha-renamed
-- subtree keeps it. The shape hash is lazy, because only nodes the matcher indexes ask for it.
data Tree = Tree
  { treeKind :: !Text
  , treeText :: !Text
  , treeWord :: !Bool
  , treeUnit :: !(Maybe (Text, Text))
  , treeTag :: !Int
  , treeSem :: !Word64
  , treeShape :: Word64
  , treeSize :: !Int
  , treeHeight :: !Int
  , treeKids :: [Tree]
  }

mix :: Word64 -> Word64 -> Word64
mix h x = a `xor` (a `shiftR` 29)
  where
    a = (h `xor` x) * 0x9E3779B97F4A7C15 + 0x7F4A7C15

hashText :: Text -> Word64
hashText = T.foldl' (\h c -> mix h (fromIntegral (ord c))) 0xCBF29CE484222325

tagLeaf, tagBranch, tagLocal, tagUnit :: Word64
tagLeaf = 1
tagBranch = 2
tagLocal = 3
tagUnit = 4

-- | The name a unit calls itself by, as one identifier, with a qualifier, a slash arity and an
-- ordinal dropped, or nothing when the name is not one identifier, as for an operator or a
-- section title. It agrees with the green tree's own-name rule. ref:DEC-ir-hash-encoding
plainName :: Text -> Text
plainName name = T.takeWhile identChar (T.takeWhileEnd (/= '.') (fst (T.breakOn "/" (fst (T.breakOn "#" name)))))

identChar :: Char -> Bool
identChar c = isAlphaNum c || c `elem` ("_'$" :: String)

-- | Replaces, in every unit, the name the unit calls itself by with a marker leaf, outside any unit
-- nested in it, so that a renamed unit and its recursive calls hash as they did before the rename.
-- A file's own unit is left alone, because its name is a path.
maskOwnNames :: Raw -> Raw
maskOwnNames r = r {rawKids = map maskOwnNames' (rawKids r)}
  where
    maskOwnNames' k = case rawUnit k of
      Just (kind, name)
        | kind /= "file", wanted <- plainName name, not (T.null wanted) -> k {rawKids = map (mask wanted) (rawKids k)}
      _ -> k {rawKids = map maskOwnNames' (rawKids k)}
    mask wanted k
      | rawUnit k /= Nothing = maskOwnNames' k
      | null (rawKids k) = if rawWord k && rawText k == wanted then k {rawKind = "self", rawText = T.empty, rawWord = False} else k
      | otherwise = k {rawKids = map (mask wanted) (rawKids k)}

-- | Hashes a raw tree. The counts of names are taken over the whole raw tree, which is a file.
treeOfRaw :: Raw -> Tree
treeOfRaw root = go root
  where
    counts = Map.fromListWith (+) [(w, 1 :: Int) | w <- wordsOf root]
    go r =
      let kids = map go (rawKids r)
          sem
            | null kids = mix (mix tagLeaf (hashText (rawKind r))) (hashText (rawText r))
            | otherwise = foldl' (\h k -> mix h (treeSem k)) (mix tagBranch (hashText (rawKind r))) kids
          unitMark = maybe 0 (const tagUnit) (rawUnit r)
       in Tree
            { treeKind = rawKind r
            , treeText = rawText r
            , treeWord = rawWord r
            , treeUnit = rawUnit r
            , treeTag = rawTag r
            , treeSem = mix sem unitMark
            , treeShape = if null kids then sem else shapeOf counts r
            , treeSize = 1 + sum (map treeSize kids)
            , treeHeight = 1 + maximum (0 : map treeHeight kids)
            , treeKids = kids
            }

wordsOf :: Raw -> [Text]
wordsOf r
  | null (rawKids r) = [rawText r | rawWord r]
  | otherwise = concatMap wordsOf (rawKids r)

-- | The shape hash of a raw node: the semantic form with each name that occurs only inside the
-- node, by the file's counts, replaced by its first-occurrence index.
shapeOf :: Map.Map Text Int -> Raw -> Word64
shapeOf counts r = mix (form r) (maybe 0 (const tagUnit) (rawUnit r))
  where
    inside = Map.fromListWith (+) [(w, 1 :: Int) | w <- wordsOf r]
    order = firstSeen (wordsOf r)
    locals = Map.fromList (zip [w | w <- order, Map.lookup w counts == Map.lookup w inside] [0 :: Int ..])
    form n
      | null (rawKids n) = case Map.lookup (rawText n) locals of
          Just i | rawWord n -> mix (mix tagLocal (hashText (rawKind n))) (fromIntegral i)
          _ -> mix (mix tagLeaf (hashText (rawKind n))) (hashText (rawText n))
      | otherwise = foldl' (\h k -> mix h (form k)) (mix tagBranch (hashText (rawKind n))) (rawKids n)

firstSeen :: [Text] -> [Text]
firstSeen = go Map.empty
  where
    go _ [] = []
    go seen (w : ws)
      | Map.member w seen = go seen ws
      | otherwise = w : go (Map.insert w () seen) ws

-- | The raw tree of a green tree: comments and whitespace-only tokens are left out, as the semantic
-- hash leaves them out, units keep their kind and name, and each unit is tagged with its number in
-- source order, counting from the number given, which is returned advanced.
rawOfGreen :: Int -> Green -> (Raw, Int)
rawOfGreen start g0 = case convert start g0 of
  (Just r, next) -> (r, next)
  (Nothing, next) -> (branchRaw "empty" [], next)
  where
    convert n x
      | isComment x = (Nothing, n)
      | otherwise = case greenBody x of
          G.Leaf ty text _ role
            | role == Code, T.all isSpace text -> (Nothing, n)
            | otherwise -> (Just (leafRaw ty text (role == Identifier)), n)
          G.Node kind unit kids -> branch x (Just kind) unit kids n
          G.Error _ kids -> branch x (Just "error") Nothing kids n
    branch x kind unit kids n =
      let (tagged, n1) = case unit of
            Just _ -> (n, n + 1)
            Nothing -> (-1, n)
          (rev, n2) = foldl' (\(acc, m) k -> let (c, m') = convert m k in (maybe acc (: acc) c, m')) ([], n1) kids
          children = reverse rev
          node = Raw (maybe "node" id kind) T.empty False (fmap (\u -> (unitKind u, unitName u)) unit) tagged children (maybe T.empty (const (T.pack (hashHex (G.semanticHash x)))) unit)
       in if null children then (Nothing, n2) else (Just node, n2)

-- | One node of a forest, numbered in pre-order, with its parent, its children, the last number
-- inside it, the file it is in, the nearest unit at or above it, and the hashes and sizes of its
-- tree.
data Node = Node
  { nodeId :: !Int
  , nodeKind :: !Text
  , nodeText :: !Text
  , nodeWord :: !Bool
  , nodeUnit :: !(Maybe (Text, Text))
  , nodeTag :: !Int
  , nodeSem :: !Word64
  , nodeShape :: Word64
  , nodeSize :: !Int
  , nodeHeight :: !Int
  , nodeParent :: !Int
  , nodeKids :: [Int]
  , nodeEnd :: !Int
  , nodeFile :: !Int
  , nodeEncl :: !Int
  }

-- | Every file of one side of a change as one tree, files in path order under a root numbered zero,
-- so that a match can cross files and so that the order the files were given in changes nothing.
data Forest = Forest
  { forestNodes :: V.Vector Node
  , forestFiles :: V.Vector FilePath
  }

-- | The forest of a side's files.
forestOf :: [(FilePath, Tree)] -> Forest
forestOf files = Forest (V.fromList (nodes [])) (V.fromList (map fst sorted))
  where
    sorted = sortOn fst files
    root = Tree "forest" T.empty False Nothing (-1) 0 0 (1 + sum (map (treeSize . snd) sorted)) (1 + maximum (0 : map (treeHeight . snd) sorted)) (map snd sorted)
    (nodes, _, _) = number (-1) 0 (-1) 0 root
    -- Numbers a subtree from the number given, returning its nodes as a difference list, the next
    -- free number and the node's own number.
    number parent file encl n t = ((node :) . kidNodes, next, n)
      where
        here = maybe encl (const n) (treeUnit t)
        fileOf i
          | n == 0 = i + 1
          | otherwise = file
        (kidNodes, next, kidIds) = goKids (n + 1) (zip [0 ..] (treeKids t))
        goKids m [] = (id, m, [])
        goKids m ((i, k) : ks) =
          let (ns, m', kid) = number n (fileOf i) here m k
              (ns', m'', rest) = goKids m' ks
           in (ns . ns', m'', kid : rest)
        node =
          Node
            { nodeId = n
            , nodeKind = treeKind t
            , nodeText = treeText t
            , nodeWord = treeWord t
            , nodeUnit = treeUnit t
            , nodeTag = treeTag t
            , nodeSem = treeSem t
            , nodeShape = treeShape t
            , nodeSize = treeSize t
            , nodeHeight = treeHeight t
            , nodeParent = parent
            , nodeKids = kidIds
            , nodeEnd = next - 1
            , nodeFile = file
            , nodeEncl = here
            }

-- | The node with a number.
nodeAt :: Forest -> Int -> Node
nodeAt f = (forestNodes f V.!)

-- | How many nodes a forest has, its root included.
forestSize :: Forest -> Int
forestSize = V.length . forestNodes

-- | Whether a node has no children.
isLeaf :: Node -> Bool
isLeaf = null . nodeKids

-- | Whether the first node is the second or inside it.
contains :: Node -> Int -> Bool
contains n x = nodeId n <= x && x <= nodeEnd n

-- | The nodes above a node, nearest first, up to the root.
ancestors :: Forest -> Int -> [Int]
ancestors f n = case nodeParent (nodeAt f n) of
  p | p < 0 -> []
    | otherwise -> p : ancestors f p

-- | The path of the file a node is in, empty for the root.
filePath :: Forest -> Node -> FilePath
filePath f n = case nodeFile n of
  0 -> ""
  _ -> forestFiles f V.! (nodeFile n - 1)

-- | The unit nodes of a forest in pre-order.
unitNodes :: Forest -> [Node]
unitNodes = filter (\n -> nodeUnit n /= Nothing) . V.toList . forestNodes

-- | The numbers of the nodes strictly inside a node.
descendantsOf :: Node -> [Int]
descendantsOf n = [nodeId n + 1 .. nodeEnd n]

-- | A raw tree as text, one node per line in pre-order: its depth, its flags, kind and token text,
-- and its unit's kind and name, tab-separated with tabs, newlines and backslashes escaped. A tag is
-- not stored, because tags belong to a caller.
renderRaw :: Raw -> Text
renderRaw root = T.unlines (go 0 root)
  where
    go d r = line d r : concatMap (go (d + 1)) (rawKids r)
    line d r =
      T.intercalate "\t"
        [ T.pack (show (d :: Int))
        , T.pack [if rawWord r then 'w' else '-', if rawUnit r /= Nothing then 'u' else '-']
        , escape (rawKind r)
        , escape (rawText r)
        , maybe T.empty (escape . fst) (rawUnit r)
        , maybe T.empty (escape . snd) (rawUnit r)
        , rawAddr r
        ]

escape :: Text -> Text
escape = T.concatMap (\c -> case c of
  '\\' -> "\\\\"
  '\t' -> "\\t"
  '\n' -> "\\n"
  '\r' -> "\\r"
  _ -> T.singleton c)

unescape :: Text -> Text
unescape = T.pack . go . T.unpack
  where
    go s = case s of
      ('\\' : 't' : rest) -> '\t' : go rest
      ('\\' : 'n' : rest) -> '\n' : go rest
      ('\\' : 'r' : rest) -> '\r' : go rest
      ('\\' : '\\' : rest) -> '\\' : go rest
      (c : rest) -> c : go rest
      [] -> []

-- | Reads what 'renderRaw' wrote, or nothing if it is not that.
parseRaw :: Text -> Maybe Raw
parseRaw text = do
  rows <- mapM row (T.lines text)
  case kids 0 rows of
    ([r], []) -> Just r
    _ -> Nothing
  where
    row l = case T.splitOn "\t" l of
      [d, flags, kind, txt, uk, un, addr] -> do
        depth <- case reads (T.unpack d) of
          [(n, "")] -> Just (n :: Int)
          _ -> Nothing
        let unitOf = if T.index flags 1 == 'u' then Just (unescape uk, unescape un) else Nothing
        Just (depth, Raw (unescape kind) (unescape txt) (T.index flags 0 == 'w') unitOf (-1) [] addr)
      _ -> Nothing
    kids d rows = case rows of
      ((d', r) : rest)
        | d' == d ->
            let (inner, afterInner) = kids (d + 1) rest
                (more, afterMore) = kids d afterInner
             in (r {rawKids = inner} : more, afterMore)
      _ -> ([], rows)

-- | The number of nodes in a raw tree.
rawSize :: Raw -> Int
rawSize r = 1 + sum (map rawSize (rawKids r))

-- | The address of a unit, as the registry names it. A unit read from a green tree is named by the
-- green node's semantic hash, which is what @canon spit --view ir@ prints as its @:sem@, so a
-- reformat, a comment edit and a rename of the unit leave it alone. A unit read from text, a ledger,
-- a Folio page or a file with no green tree, has no such hash and is named by a different kind of
-- address, the BLAKE3 of its matcher form, so the two can never be confused or compared.
-- ref:DEC-lineage-assertions
data Address = Semantic Text | TextForm Text
  deriving (Eq, Ord, Show)

-- | The address of a unit node of a raw tree.
rawAddress :: Raw -> Address
rawAddress r
  | not (T.null (rawAddr r)) = Semantic (rawAddr r)
  | otherwise = TextForm (T.pack (blake3Hex (TE.encodeUtf8 (renderRaw r {rawUnit = fmap (\(kind, _) -> (kind, T.empty)) (rawUnit r)}))))

-- | Every unit of a raw tree in pre-order with the tag a caller gave it, its kind, its name and its
-- address; the address is lazy, because a digest of a text form is worth taking only of the units
-- asked about.
rawUnits :: Raw -> [(Int, Text, Text, Address)]
rawUnits r = [(rawTag r, kind, name, rawAddress r) | Just (kind, name) <- [rawUnit r], rawTag r >= 0] ++ concatMap rawUnits (rawKids r)

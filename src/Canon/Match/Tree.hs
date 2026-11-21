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
  , forestNodes
  , Node (..)
  , Info (..)
  , nodeKind
  , nodeText
  , nodeWord
  , nodeUnit
  , nodeEnd
  , forestOf
  , forestOfRaw
  , kidsOf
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
import qualified Data.Vector.Mutable as MV
import qualified Data.Vector.Unboxed as UV
import qualified Data.Vector.Unboxed.Mutable as UMV
import Data.Int (Int32)
import Control.Monad.ST (runST)
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef)
import Data.Word (Word64)

-- | A tree as a reader builds it, before hashing: a node's kind, its token text when it is a
-- token, whether that token is a name the language lets a program rename, the unit it is, a tag a
-- caller uses to find the unit again, its children, and, for a unit read from a green tree, the
-- green node's semantic hash as lower-case hexadecimal, which is the unit's address and is empty
-- for a unit read from text. A node without children is a leaf.
data Raw = Raw
  { rawKind :: !Text
  , rawText :: !Text
  , rawWord :: !Bool
  , rawUnit :: !(Maybe (Text, Text))
  , rawTag :: !Int
  , rawKids :: [Raw]
  , rawAddr :: !Text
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
-- subtree keeps it. The shape hash is strict, because the matcher indexes every branch by it and a
-- lazy one would hold the raw tree it is made from alive for as long as the tree. ref:DEC-parser-memory
data Tree = Tree
  { treeKind :: !Text
  , treeText :: !Text
  , treeWord :: !Bool
  , treeUnit :: !(Maybe (Text, Text))
  , treeTag :: !Int
  , treeSem :: !Word64
  , treeShape :: !Word64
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

-- | What a node is apart from where it stands and what is under it: its kind, its token text, whether
-- that token is a name, and the unit it is. Nodes of one kind and text, which tokens repeat endlessly,
-- share one of these, so a node holds a pointer and not four fields. ref:DEC-parser-memory
data Info = Info
  { infoKind :: !Text
  , infoText :: !Text
  , infoWord :: !Bool
  , infoUnit :: !(Maybe (Text, Text))
  }
  deriving (Eq, Ord)

-- | One node of a forest, numbered in pre-order, with its parent, its size, the file it is in, the
-- nearest unit at or above it, and the hashes and sizes of its tree. Its children are the nodes that
-- follow it in order, each next one after the last number of the one before, which 'kidsOf' walks,
-- so no node holds a list of them, and the last number inside it is its own plus its size less one.
data Node = Node
  { nodeId :: !Int
  , nodeInfo :: !Info
  , nodeTag :: !Int
  , nodeSem :: !Word64
  , nodeShape :: !Word64
  , nodeSize :: !Int
  , nodeHeight :: !Int
  , nodeParent :: !Int
  , nodeFile :: !Int
  , nodeEncl :: !Int
  }

-- | The kind of a node.
nodeKind :: Node -> Text
nodeKind = infoKind . nodeInfo

-- | The token text of a node, empty for a branch.
nodeText :: Node -> Text
nodeText = infoText . nodeInfo

-- | Whether a node is a token that is a name the language lets a program rename.
nodeWord :: Node -> Bool
nodeWord = infoWord . nodeInfo

-- | The unit a node is, with its kind and name.
nodeUnit :: Node -> Maybe (Text, Text)
nodeUnit = infoUnit . nodeInfo

-- | The number of the last node inside a node.
nodeEnd :: Node -> Int
nodeEnd n = nodeId n + nodeSize n - 1

-- | Every file of one side of a change as one tree, files in path order under a root numbered zero,
-- so that a match can cross files and so that the order the files were given in changes nothing.
data Forest = Forest
  { forestInfos :: !(V.Vector Info)
  , forestTags :: !(UV.Vector Int32)
  , forestSems :: !(UV.Vector Word64)
  , forestShapes :: !(UV.Vector Word64)
  , forestSizes :: !(UV.Vector Int32)
  , forestHeights :: !(UV.Vector Int32)
  , forestParents :: !(UV.Vector Int32)
  , forestFileNos :: !(UV.Vector Int32)
  , forestEncls :: !(UV.Vector Int32)
  , forestFiles :: !(V.Vector FilePath)
  }

-- The forest of nodes given in order, whose numbers are their places. Every field but the node
-- information is held unboxed, so a node costs a pointer and a few words, not a record; 'nodeAt' makes
-- the record when it is asked for. ref:DEC-parser-memory
forestFromNodes :: [Node] -> V.Vector FilePath -> Forest
forestFromNodes ns files =
  Forest
    (V.fromList (map nodeInfo ns))
    (UV.fromList (map (fromIntegral . nodeTag) ns))
    (UV.fromList (map nodeSem ns))
    (UV.fromList (map nodeShape ns))
    (UV.fromList (map (fromIntegral . nodeSize) ns))
    (UV.fromList (map (fromIntegral . nodeHeight) ns))
    (UV.fromList (map (fromIntegral . nodeParent) ns))
    (UV.fromList (map (fromIntegral . nodeFile) ns))
    (UV.fromList (map (fromIntegral . nodeEncl) ns))
    files

-- | The nodes of a forest, in order.
forestNodes :: Forest -> [Node]
forestNodes f = [nodeAt f i | i <- [0 .. forestSize f - 1]]

-- | The forest of a side's files.
forestOf :: [(FilePath, Tree)] -> Forest
forestOf files = forestFromNodes (nodes []) (V.fromList (map fst sorted))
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
        (kidNodes, next) = goKids (n + 1) (zip [0 ..] (treeKids t))
        goKids m [] = (id, m)
        goKids m ((i, k) : ks) =
          let (ns, m', _) = number n (fileOf i) here m k
              (ns', m'') = goKids m' ks
           in (ns . ns', m'')
        node =
          Node
            { nodeId = n
            , nodeInfo = Info (treeKind t) (treeText t) (treeWord t) (treeUnit t)
            , nodeTag = treeTag t
            , nodeSem = treeSem t
            , nodeShape = treeShape t
            , nodeSize = treeSize t
            , nodeHeight = treeHeight t
            , nodeParent = parent
            , nodeFile = file
            , nodeEncl = here
            }

-- | The forest of a side's raw trees, hashed and numbered in one pass: it gives the forest 'forestOf'
-- gives for the trees 'treeOfRaw' makes of them, but never holds a tree of hashes beside the raw
-- tree and the forest, and fills a vector of the size it counted first. The hashes are the same.
-- ref:DEC-parser-memory
forestOfRaw :: [(FilePath, Raw)] -> Forest
forestOfRaw files = runST $ do
  infos <- MV.new total
  tags <- UMV.new total
  sems <- UMV.new total
  shapes <- UMV.new total
  sizes <- UMV.new total
  heights <- UMV.new total
  parents <- UMV.new total
  fileNos <- UMV.new total
  encls <- UMV.new total
  table <- newSTRef Map.empty
  let put n info tag sem shape size height parent file encl = do
        MV.write infos n info
        UMV.write tags n (fromIntegral tag)
        UMV.write sems n sem
        UMV.write shapes n shape
        UMV.write sizes n (fromIntegral size)
        UMV.write heights n (fromIntegral height)
        UMV.write parents n (fromIntegral parent)
        UMV.write fileNos n (fromIntegral file)
        UMV.write encls n (fromIntegral encl)
      -- Numbers each file's tree after the one before, returning the heights of the trees.
      numbered _ [] = pure []
      numbered n ((fileNo, (_, raw)) : rest) = do
        let counts = Map.fromListWith (+) [(w, 1 :: Int) | w <- wordsOf raw]
        R _ _ size height <- fill put table counts 0 fileNo (-1) n raw
        more <- numbered (n + size) rest
        pure (height : more)
  heightsOf <- numbered 1 (zip [1 :: Int ..] sorted)
  put 0 (Info "forest" T.empty False Nothing) (-1) 0 0 total (1 + maximum (0 : heightsOf)) (-1) 0 (-1)
  Forest <$> V.unsafeFreeze infos <*> UV.unsafeFreeze tags <*> UV.unsafeFreeze sems <*> UV.unsafeFreeze shapes <*> UV.unsafeFreeze sizes <*> UV.unsafeFreeze heights <*> UV.unsafeFreeze parents <*> UV.unsafeFreeze fileNos <*> UV.unsafeFreeze encls <*> pure paths
  where
    sorted = sortOn fst files
    total = 1 + sum [rawSize r | (_, r) <- sorted]
    paths = V.fromList [path | (path, _) <- sorted]
    fill put table counts parent file encl n r = do
      let here = maybe encl (const n) (rawUnit r)
          leaf = null (rawKids r)
          step (acc, m, hs) k = do
            R s _ size h <- fill put table counts n file here m k
            pure ((s : acc), m + size, h `max` hs)
      (revSems, next, kidHeight) <- case rawKids r of
        [] -> pure ([], n + 1, 0)
        kids -> foldM' step ([], n + 1, 0) kids
      let sems = reverse revSems
          sem
            | leaf = mix (mix tagLeaf (hashText (rawKind r))) (hashText (rawText r))
            | otherwise = foldl' mix (mix tagBranch (hashText (rawKind r))) sems
          unitMark = maybe 0 (const tagUnit) (rawUnit r)
          semFinal = mix sem unitMark
          shape = if leaf then sem else shapeOf counts r
          size = next - n
      info <- shared table (Info (rawKind r) (rawText r) (rawWord r) (rawUnit r))
      put n info (rawTag r) semFinal shape size (1 + kidHeight) parent file here
      pure (R semFinal shape size (1 + kidHeight))
    -- The one node information of every node that is alike, so that a token that occurs a thousand
    -- times is held once.
    shared table info = do
      known <- readSTRef table
      case Map.lookup info known of
        Just found -> pure found
        Nothing -> modifySTRef' table (Map.insert info info) >> pure info
    foldM' f z xs = case xs of
      [] -> pure z
      (x : more) -> f z x >>= \z' -> foldM' f z' more

-- What filling a node reports to its parent: its semantic and shape hashes, its size and its height.
data R = R !Word64 !Word64 !Int !Int

-- | The node with a number.
{-# INLINE nodeAt #-}
nodeAt :: Forest -> Int -> Node
nodeAt f i =
  Node
    { nodeId = i
    , nodeInfo = forestInfos f `V.unsafeIndex` i
    , nodeTag = fromIntegral (forestTags f `UV.unsafeIndex` i)
    , nodeSem = forestSems f `UV.unsafeIndex` i
    , nodeShape = forestShapes f `UV.unsafeIndex` i
    , nodeSize = fromIntegral (forestSizes f `UV.unsafeIndex` i)
    , nodeHeight = fromIntegral (forestHeights f `UV.unsafeIndex` i)
    , nodeParent = fromIntegral (forestParents f `UV.unsafeIndex` i)
    , nodeFile = fromIntegral (forestFileNos f `UV.unsafeIndex` i)
    , nodeEncl = fromIntegral (forestEncls f `UV.unsafeIndex` i)
    }

-- | How many nodes a forest has, its root included.
forestSize :: Forest -> Int
forestSize = V.length . forestInfos

-- | Whether a node has no children.
isLeaf :: Node -> Bool
isLeaf n = nodeEnd n == nodeId n

-- | The numbers of a node's children, in order: the first is the node's number plus one, and each
-- next one follows the last number inside the one before.
kidsOf :: Forest -> Node -> [Int]
kidsOf f n = go (nodeId n + 1)
  where
    go i
      | i > nodeEnd n = []
      | otherwise = i : go (nodeEnd (nodeAt f i) + 1)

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
unitNodes = filter (\n -> nodeUnit n /= Nothing) . forestNodes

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
unescape t
  | T.any (== '\\') t = T.pack (go (T.unpack t))
  | otherwise = t
  where
    go s = case s of
      ('\\' : 't' : rest) -> '\t' : go rest
      ('\\' : 'n' : rest) -> '\n' : go rest
      ('\\' : 'r' : rest) -> '\r' : go rest
      ('\\' : '\\' : rest) -> '\\' : go rest
      (c : rest) -> c : go rest
      [] -> []

-- | Reads what 'renderRaw' wrote, or nothing if it is not that. Every kind, token text and unit name
-- is read once and shared by the nodes that hold it, and none is a slice of the text read, so the
-- tree does not keep that text alive. ref:DEC-parser-memory
parseRaw :: Text -> Maybe Raw
parseRaw text = do
  rows <- rowsOf Map.empty (T.lines text)
  case kids 0 rows of
    ([r], []) -> Just r
    _ -> Nothing
  where
    rowsOf _ [] = Just []
    rowsOf table (l : ls) = do
      (table', depth, r) <- row table l
      rest <- rowsOf table' ls
      Just ((depth, r) : rest)
    row table l = case T.splitOn "\t" l of
      [d, flags, kind, txt, uk, un, addr] -> do
        depth <- case reads (T.unpack d) of
          [(n, "")] -> Just (n :: Int)
          _ -> Nothing
        let (t1, kind') = intern table (unescape kind)
            (t2, txt') = intern t1 (unescape txt)
        (t3, unitOf) <- if T.index flags 1 == 'u'
          then let (ta, k) = intern t2 (unescape uk)
                   (tb, n) = intern ta (unescape un)
                in Just (tb, Just (k, n))
          else Just (t2, Nothing)
        Just (t3, depth, Raw kind' txt' (T.index flags 0 == 'w') unitOf (-1) [] (if T.null addr then T.empty else T.copy addr))
      _ -> Nothing
    kids d rows = case rows of
      ((d', r) : rest)
        | d' == d ->
            let (inner, afterInner) = kids (d + 1) rest
                (more, afterMore) = kids d afterInner
             in (r {rawKids = inner} : more, afterMore)
      _ -> ([], rows)
    intern table t = case Map.lookup t table of
      Just shared -> (table, shared)
      Nothing -> let copy = T.copy t in (Map.insert copy copy table, copy)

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

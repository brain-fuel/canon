-- | The node mapping of the matcher: a whole-file GumTree in three passes, each indexed so that no
-- pass compares every node of one side with every node of the other. The first pass maps subtrees
-- with equal semantic or shape hashes, largest first, and tokens that are unique on both sides.
-- The second maps a container to the container holding the partners of most of its mapped
-- descendants, found from the partners upwards. The third aligns what is left under each mapped
-- pair by a longest common subsequence. ref:DEC-matcher-node-passes
module Canon.Match.Gum
  ( Mapping
  , Revision (..)
  , partnerOf
  , mappedPairs
  , Thresholds (..)
  , defaultThresholds
  , emptyMapping
  , mapForests
  , exactPass
  , containerPass
  , recoveryPass
  ) where

import Canon.Match.Tree
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import qualified Data.Text as T
import qualified Data.Vector as V

-- | The similarity threshold T and the margin epsilon within which a second candidate makes a
-- match ambiguous. ref:DEC-matcher-node-passes
data Thresholds = Thresholds
  { thresholdSimilarity :: Double
  , thresholdMargin :: Double
  }
  deriving (Eq, Show)

-- | The owner's starting points: T of one half and epsilon of five hundredths.
defaultThresholds :: Thresholds
defaultThresholds = Thresholds 0.5 0.05

-- | A one-to-one mapping between the nodes of an old forest and a new one, in both directions.
data Mapping = Mapping
  { mapOld :: !(IntMap.IntMap Int)
  , mapNew :: !(IntMap.IntMap Int)
  }
  deriving (Eq, Show)

-- | Which revision of a change a node is in.
data Revision = Old | New
  deriving (Eq, Show)

-- | The node on the other side that a node is mapped to, if it is: the question a pass asks, with no
-- word of how the pairs are held. ref:DEC-matcher-forest
partnerOf :: Revision -> Mapping -> Int -> Maybe Int
partnerOf Old m = (`IntMap.lookup` mapOld m)
partnerOf New m = (`IntMap.lookup` mapNew m)

-- | Every mapped pair, old node first, in the order of the old nodes.
mappedPairs :: Mapping -> [(Int, Int)]
mappedPairs = IntMap.toAscList . mapOld

-- | The mapping of nothing.
emptyMapping :: Mapping
emptyMapping = Mapping IntMap.empty IntMap.empty

link :: Int -> Int -> Mapping -> Mapping
link o n (Mapping a b) = Mapping (IntMap.insert o n a) (IntMap.insert n o b)

-- | Runs the three passes over an old and a new forest. The roots are mapped to each other, so the
-- files of a change are one tree and a match can cross files.
mapForests :: Thresholds -> Forest -> Forest -> Mapping
mapForests t old new = recoveryPass old new (containerPass t old new (exactPass old new))

nodesOf :: Forest -> [Node]
nodesOf = forestNodes

-- A subtree is mapped together with everything under it, as far as the two have the same shape:
-- nodes of equal kind with as many children each.
mapSubtree :: Forest -> Forest -> Int -> Int -> Mapping -> Mapping
mapSubtree old new o n m
  | IntMap.member o (mapOld m) || IntMap.member n (mapNew m) = m
  | nodeKind a /= nodeKind b || length (kidsOf old a) /= length (kidsOf new b) = m
  | otherwise = foldl' (\acc (x, y) -> mapSubtree old new x y acc) (link o n m) (zip (kidsOf old a) (kidsOf new b))
  where
    a = nodeAt old o
    b = nodeAt new n

-- | The exact pass. Subtrees of height at least two, and every unit, with equal semantic hashes are
-- mapped, largest first, and then those left with equal shape hashes. Where several nodes share a
-- hash they pair by the partner of the parent, then by the file and the unit above them, then by
-- the file, and are left alone if they are still not one to one. Tokens that occur once among the
-- unmapped tokens of each side, and are words or longer than one character, are then mapped, which
-- seeds the container pass for nodes whose subtrees differ only a little.
exactPass :: Forest -> Forest -> Mapping
exactPass old new = tokens (byHash nodeShape (byHash nodeSem (link 0 0 emptyMapping)))
  where
    candidate n = nodeId n > 0 && (nodeHeight n >= 2 || nodeUnit n /= Nothing)
    index forest hashOf m side =
      Map.fromListWith (flip (++)) [(hashOf n, [nodeId n]) | n <- nodesOf forest, candidate n, IntMap.notMember (nodeId n) (side m)]
    byHash hashOf m0 =
      let oldIdx = index old hashOf m0 mapOld
          newIdx = index new hashOf m0 mapNew
          shared = [(h, os, ns) | (h, os@(_ : _)) <- Map.toList oldIdx, Just ns <- [Map.lookup h newIdx]]
          bySize = sortOn (\(h, os, _) -> (Down (sum (map (nodeSize . nodeAt old) (take 1 os))), h)) shared
          unique = [(os, ns) | (_, os@[_], ns@[_]) <- bySize]
          several = [(os, ns) | (_, os, ns) <- bySize, length os > 1 || length ns > 1]
       in foldl' pairGroup (foldl' pairGroup m0 unique) several
    pairGroup m (os, ns) =
      let os' = filter (`IntMap.notMember` mapOld m) os
          ns' = filter (`IntMap.notMember` mapNew m) ns
       in foldl' (\acc (o, n) -> mapSubtree old new o n acc) m (pairsOf m os' ns')
    -- Pairs two lists of nodes that share a hash: stage by stage, a group of equal size on both
    -- sides under one key is paired in order; whatever is left goes to the next, looser key.
    pairsOf m os ns = go stages os ns
      where
        stages =
          [ (\o -> fmap (\p -> (p, T.empty, T.empty)) (IntMap.lookup (nodeParent (nodeAt old o)) (mapOld m)), \n -> Just (nodeParent (nodeAt new n), T.empty, T.empty))
          , (\o -> namedKey old o, \n -> namedKey new n)
          , (\o -> Just (placeOf old o), \n -> Just (placeOf new n))
          , (\o -> Just (fileOf old o), \n -> Just (fileOf new n))
          , (const (Just (0, T.empty, T.empty)), const (Just (0, T.empty, T.empty)))
          ]
        go [] _ _ = []
        go ((kx, ky) : more) xs ys =
          let (ps, xs', ys') = stage kx ky xs ys
           in ps ++ go more xs' ys'
        stage kx ky xs ys =
          let gx = Map.fromListWith (flip (++)) [(k, [x]) | x <- xs, Just k <- [kx x]]
              gy = Map.fromListWith (flip (++)) [(k, [y]) | y <- ys, Just k <- [ky y]]
              ps = concat [zip as bs | (k, as) <- Map.toList gx, Just bs <- [Map.lookup k gy], length as == length bs]
              usedX = IntSet.fromList (map fst ps)
              usedY = IntSet.fromList (map snd ps)
           in (ps, [x | x <- xs, not (IntSet.member x usedX)], [y | y <- ys, not (IntSet.member y usedY)])
    -- A unit pairs first with the unit of the same file, kind and name, so a copy beside its original
    -- never takes the original's place.
    namedKey forest x =
      let n = nodeAt forest x
       in fmap (\(k, name) -> (0 :: Int, T.pack (filePath forest n), k <> "/" <> name)) (nodeUnit n)
    fileOf forest x = (0 :: Int, T.pack (filePath forest (nodeAt forest x)), T.empty)
    placeOf forest x =
      let n = nodeAt forest x
          above = if nodeEncl n < 0 then Nothing else nodeUnit (nodeAt forest (nodeEncl n))
       in (0 :: Int, T.pack (filePath forest n), maybe T.empty (\(k, name) -> k <> "/" <> name) above)
    tokens m0 =
      let leavesOf forest side = Map.fromListWith (flip (++)) [(key n, [nodeId n]) | n <- nodesOf forest, isLeaf n, wantedToken n, IntMap.notMember (nodeId n) (side m0)]
          oldLeaves = leavesOf old mapOld
          newLeaves = leavesOf new mapNew
       in foldl' (\m (o, n) -> link o n m) m0 [(o, n) | (k, [o]) <- Map.toList oldLeaves, Just [n] <- [Map.lookup k newLeaves]]
    key n = (nodeKind n, nodeText n)
    wantedToken n = nodeWord n || T.length (nodeText n) > 1

-- | The container pass. Going from the last old node to the first, each unmapped container with
-- mapped descendants is mapped to the unmapped container of the same kind that holds the partners
-- of the most of them, provided the Dice coefficient of the two reaches T. A runner-up within the
-- margin leaves the node unmapped unless one candidate shares the unit's name and file.
containerPass :: Thresholds -> Forest -> Forest -> Mapping -> Mapping
containerPass (Thresholds t margin) old new start = foldl' step start [nodeSize (nodeAt old 0) - 1, nodeSize (nodeAt old 0) - 2 .. 1]
  where
    step m o
      | IntMap.member o (mapOld m) || isLeaf a = m
      | otherwise = case scored of
          [] -> m
          ((best, c) : rest)
            | best < t -> m
            | ((s2, _) : _) <- rest, best - s2 < margin -> maybe m (\c' -> link o c' m) (tieBreak c rest best)
            | otherwise -> link o c m
      where
        a = nodeAt old o
        mappedBelow = IntMap.elems (fst (IntMap.split (nodeEnd a + 1) (snd (IntMap.split o (mapOld m)))))
        counts = IntMap.fromListWith (+) [(x, 1 :: Int) | p <- mappedBelow, x <- ancestors new p, fits m x]
        fits mm x =
          let b = nodeAt new x
           in x > 0 && IntMap.notMember x (mapNew mm) && not (isLeaf b) && (if nodeUnit a /= Nothing then nodeUnit b /= Nothing else nodeUnit b == Nothing && nodeKind b == nodeKind a)
        scored =
          sortOn (\(s, c) -> (Down s, c))
            [ (2 * fromIntegral k / fromIntegral (nodeSize a - 1 + nodeSize (nodeAt new c) - 1 :: Int), c)
            | (c, k) <- IntMap.toList counts
            ]
        tieBreak c rest best =
          case [x | (s, x) <- (best, c) : rest, best - s < margin, sameName x] of
            [x] -> Just x
            _ -> Nothing
        sameName x = fmap snd (nodeUnit (nodeAt new x)) == fmap snd (nodeUnit a) && filePath new (nodeAt new x) == filePath old a && nodeUnit a /= Nothing

-- | The recovery pass. Under each mapped pair of containers, the children still unmapped are
-- aligned by a longest common subsequence, first on kind and token text, then on kind alone. A unit
-- is aligned only to a unit of the same name, so two units never merge because they stand at the
-- same place.
recoveryPass :: Forest -> Forest -> Mapping -> Mapping
recoveryPass old new start = foldl' visit start (IntMap.toAscList (mapOld start))
  where
    visit m (o, n) = recover m o n
    recover m o n
      | isLeaf a || isLeaf b || null ko || null kn = m
      | otherwise = foldl' (\acc (x, y) -> recover acc x y) m' fresh
      where
        a = nodeAt old o
        b = nodeAt new n
        ko = [k | k <- kidsOf old a, IntMap.notMember k (mapOld m)]
        kn = [k | k <- kidsOf new b, IntMap.notMember k (mapNew m)]
        round1 = alignOn exactKey ko kn
        taken1 = IntSet.fromList (map fst round1)
        taken2 = IntSet.fromList (map snd round1)
        ko2 = [k | k <- ko, not (IntSet.member k taken1)]
        kn2 = [k | k <- kn, not (IntSet.member k taken2)]
        round2 = alignOn looseKey ko2 kn2
        fresh = round1 ++ round2
        m' = foldl' (\acc (x, y) -> link x y acc) m fresh
    exactKey forest k = let x = nodeAt forest k in (nodeKind x, nodeText x, fmap snd (nodeUnit x))
    looseKey forest k = let x = nodeAt forest k in (nodeKind x, if nodeUnit x == Nothing then T.empty else nodeText x, fmap snd (nodeUnit x))
    alignOn keyOf xs ys
      | length xs * length ys > 40000 =
          let mx = Map.fromListWith (flip (++)) [(keyOf old x, [x]) | x <- xs]
              my = Map.fromListWith (flip (++)) [(keyOf new y, [y]) | y <- ys]
           in [(x, y) | (k, [x]) <- Map.toList mx, Just [y] <- [Map.lookup k my]]
      | otherwise = lcs (map (keyOf old) xs) (map (keyOf new) ys) xs ys

-- The longest common subsequence of two keyed sequences, as the pairs of nodes it aligns, for
-- sequences small enough to tabulate.
lcs :: Eq k => [k] -> [k] -> [Int] -> [Int] -> [(Int, Int)]
lcs kxs kys xs ys = walk 0 0
  where
    n = length xs
    m = length ys
    kx = V.fromList kxs
    ky = V.fromList kys
    nx = V.fromList xs
    ny = V.fromList ys
    table :: V.Vector (V.Vector Int)
    table = V.generate (n + 1) (\i -> V.generate (m + 1) (cell i))
    at i j = table V.! i V.! j
    cell i j
      | i == n || j == m = 0
      | kx V.! i == ky V.! j = 1 + at (i + 1) (j + 1)
      | otherwise = max (at (i + 1) j) (at i (j + 1))
    walk i j
      | i == n || j == m = []
      | kx V.! i == ky V.! j = (nx V.! i, ny V.! j) : walk (i + 1) (j + 1)
      | at (i + 1) j >= at i (j + 1) = walk (i + 1) j
      | otherwise = walk i (j + 1)

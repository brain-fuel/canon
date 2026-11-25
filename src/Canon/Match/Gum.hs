-- | The node mapping of the matcher: a whole-file GumTree in three passes, each indexed so that no
-- pass compares every node of one side with every node of the other. The first pass maps subtrees
-- with equal semantic or shape hashes, largest first, and tokens that are unique on both sides.
-- The second maps a container to the container holding the partners of most of its mapped
-- descendants, found from the partners upwards. The third aligns what is left under each mapped
-- pair by a longest common subsequence. The passes ask a 'Forest' about 'NodeId's and make their
-- pairs in a 'Builder'; neither says how nodes or pairs are held. ref:DEC-matcher-node-passes
-- ref:DEC-matcher-forest
module Canon.Match.Gum
  ( Mapping
  , Revision (..)
  , partnerOf
  , mappedPairs
  , foldMappedPairs
  , Thresholds (..)
  , defaultThresholds
  , emptyMapping
  , mapForests
  , exactPass
  , containerPass
  , recoveryPass
  ) where

import Canon.Match.Forest
import Canon.Match.Mapping
import Canon.Match.Index
import qualified Canon.Match.NodeMap as NodeMap
import Control.Monad (filterM, foldM, forM_, when)
import Control.Monad.ST (ST, runST)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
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

-- | Runs the three passes over an old and a new forest built together. The roots are mapped to each
-- other, so the files of a change are one tree and a match can cross files.
mapForests :: Thresholds -> Forest -> Forest -> Mapping
mapForests t old new
  | not (sameTable old new) = error "Canon.Match.Gum.mapForests: the forests were not built together"
  | otherwise = recoveryPass old new (containerPass t old new (exactPass old new))

-- A subtree is mapped together with everything under it, as far as the two have the same shape:
-- nodes of equal kind with as many children each.
mapSubtree :: Forest -> Forest -> Builder s -> NodeId -> NodeId -> ST s ()
mapSubtree old new m o n = do
  taken <- (||) <$> isMappedIn m Old o <*> isMappedIn m New n
  let kidsOld = children old o
      kidsNew = children new n
  when (not taken && kind old o == kind new n && length kidsOld == length kidsNew) $ do
    link m o n
    forM_ (zip kidsOld kidsNew) (uncurry (mapSubtree old new m))

-- What a pair of nodes with one hash is paired by, stage by stage, each looser than the one before.
data StageKey
  = ByParent !NodeId
  | ByName !FilePath !Kind !UnitName
  | ByPlace !FilePath !(Maybe (Kind, UnitName))
  | ByFile !FilePath
  | ByAnything
  deriving (Eq, Ord)

-- | The exact pass. Subtrees of height at least two, and every unit, with equal semantic hashes are
-- mapped, largest first, and then those left with equal shape hashes. Where several nodes share a
-- hash they pair by the partner of the parent, then by the file and the unit above them, then by
-- the file, and are left alone if they are still not one to one. Tokens that occur once among the
-- unmapped tokens of each side, and are words or longer than one character, are then mapped, which
-- seeds the container pass for nodes whose subtrees differ only a little.
exactPass :: Forest -> Forest -> Mapping
exactPass old new = runST $ do
  m <- emptyBuilder old new
  link m root root
  byHash m semanticHash (\h -> ghostHash old h || ghostHash new h)
  byHash m shapeHash (const False)
  tokens m
  freeze m
  where
    candidate f n = n /= root && (height f n >= 2 || isUnit f n)
    -- A hash that a node inside a collapsed subtree has is the hash of a group that has more nodes than the forests hold, so a group of
    -- one on each side is not alone and is paired with the groups that are not, as it would be with the nodes inside left in.
    byHash m hashOf ghostOf = do
      before <- view m
      let oldIndex = indexNodes old (\n -> candidate old n && isNothing (partnerOf Old before n)) (hashOf old)
          groups = sharedGroups oldIndex new (\n -> candidate new n && isNothing (partnerOf New before n)) (hashOf new)
          -- Largest first, by the size of the first old node of the group, and by hash among equals.
          order = groupOrderBy (\o -> maxBound - fromIntegral (subtreeSize old o)) groups
      -- The groups are made whole, and so every question put to the mapping as it was is answered, before
      -- the first pair is made, which is what lets the mapping be read in place. The two walks read the
      -- groups through the order and hold none of them, because a list of every group held between the
      -- walks is a million boxed groups.
      groups `seq` order `seq` pure ()
      let alone g = groupSingle g && not (ghostOf (hashOf old (fst (groupFirsts g))))
      forGroups_ groups order alone (pairGroup m . groupMembers)
      forGroups_ groups order (not . alone) (pairGroup m . groupMembers)
    pairGroup m (os, ns) = do
      os' <- filterM (fmap not . isMappedIn m Old) os
      ns' <- filterM (fmap not . isMappedIn m New) ns
      parentPartners <- Map.fromList <$> mapM (\o -> (,) o <$> maybe (pure Nothing) (partnerIn m Old) (parent old o)) os'
      forM_ (pairsOf parentPartners os' ns') (uncurry (mapSubtree old new m))
    -- Pairs two lists of nodes that share a hash: stage by stage, a group of equal size on both
    -- sides under one key is paired in order; whatever is left goes to the next, looser key.
    pairsOf parentPartners os ns = go stages os ns
      where
        stages =
          [ (\o -> fmap ByParent (Map.findWithDefault Nothing o parentPartners), \n -> fmap ByParent (parent new n))
          , (namedKey old, namedKey new)
          , (Just . placeOf old, Just . placeOf new)
          , (Just . fileKey old, Just . fileKey new)
          , (const (Just ByAnything), const (Just ByAnything))
          ]
        go [] _ _ = []
        go ((kx, ky) : more) xs ys =
          let (ps, xs', ys') = stage kx ky xs ys
           in ps ++ go more xs' ys'
        stage kx ky xs ys =
          let gx = Map.fromListWith (flip (++)) [(k, [x]) | x <- xs, Just k <- [kx x]]
              gy = Map.fromListWith (flip (++)) [(k, [y]) | y <- ys, Just k <- [ky y]]
              ps = concat [zip as bs | (k, as) <- Map.toList gx, Just bs <- [Map.lookup k gy], length as == length bs]
              usedX = NodeMap.setFromList (map fst ps)
              usedY = NodeMap.setFromList (map snd ps)
           in (ps, [x | x <- xs, NodeMap.setNotMember x usedX], [y | y <- ys, NodeMap.setNotMember y usedY])
    -- A unit pairs first with the unit of the same file, kind and name, so a copy beside its original
    -- never takes the original's place.
    namedKey forest x = fmap (\(k, name) -> ByName (fileOf forest x) k name) (unit forest x)
    fileKey forest x = ByFile (fileOf forest x)
    placeOf forest x = ByPlace (fileOf forest x) (enclosingUnit forest x >>= unit forest)
    tokens m = do
      before <- view m
      let wanted forest rev n = isLeaf forest n && wantedToken forest n && isNothing (partnerOf rev before n)
          groups = sharedGroups (indexNodes old (wanted old Old) (leafKey old)) new (wanted new New) (leafKey new)
      groups `seq` pure ()
      forGroups_ groups (groupOrderInKeys groups) groupSingle (uncurry (link m) . groupFirsts)
    wantedToken forest n = isName forest n || T.length (tokenText forest (token forest n)) > 1

-- | The container pass. Going from the last old node to the first, each unmapped container with
-- mapped descendants is mapped to the unmapped container of the same kind that holds the partners
-- of the most of them, provided the Dice coefficient of the two reaches T. A runner-up within the
-- margin leaves the node unmapped unless one candidate shares the unit's name and file.
containerPass :: Thresholds -> Forest -> Forest -> Mapping -> Mapping
containerPass (Thresholds t margin) old new start = runST $ do
  m <- thaw start
  forM_ (nodesBackwards old) (step m)
  freeze m
  where
    step m o = do
      taken <- isMappedIn m Old o
      when (not taken && not (isLeaf old o)) $ do
        -- How many mapped nodes under the node have each container above their partner as an
        -- ancestor, counted as the nodes are met, so that no list of the ancestors of every mapped node is
        -- held: a file's container has hundreds of thousands of them, each with a chain above it.
        -- A node that stands for a collapsed subtree counts as many times as the nodes it stands for, which are all mapped
        -- to the nodes the partner stands for.
        counts <- foldDescendantsM (\acc d -> partnerIn m Old d >>= maybe (pure acc) (\p -> foldM (countFitting m o (1 + collapsedExtra old d)) acc (ancestors new p))) NodeMap.empty old o
        let scored =
              sortOn (\(s, c) -> (Down s, c))
                [ (2 * fromIntegral k / fromIntegral (subtreeSize old o - 1 + subtreeSize new c - 1 :: Int), c)
                | (c, k) <- NodeMap.toList counts
                ]
        case scored of
          [] -> pure ()
          ((best, c) : rest)
            | best < t -> pure ()
            | ((s2, _) : _) <- rest, best - s2 < margin -> maybe (pure ()) (\c' -> link m o c') (tieBreak o c rest best)
            | otherwise -> link m o c
    countFitting m o weight acc x = do
      ok <- fits m o x
      pure (if ok then NodeMap.insertWith (+) x weight acc else acc)
    fits m o x = do
      taken <- isMappedIn m New x
      pure (x /= root && not taken && not (isLeaf new x) && (if isUnit old o then isUnit new x else not (isUnit new x) && kind new x == kind old o))
    tieBreak o c rest best =
      case [x | (s, x) <- (best, c) : rest, best - s < margin, sameName o x] of
        [x] -> Just x
        _ -> Nothing
    sameName o x = fmap snd (unit new x) == fmap snd (unit old o) && fileOf new x == fileOf old o && isJust (unit old o)

-- | The recovery pass. Under each mapped pair of containers, the children still unmapped are
-- aligned by a longest common subsequence, first on kind and token text, then on kind alone. A unit
-- is aligned only to a unit of the same name, so two units never merge because they stand at the
-- same place.
recoveryPass :: Forest -> Forest -> Mapping -> Mapping
recoveryPass old new start = runST $ do
  m <- thaw start
  forM_ (mappedPairs start) (uncurry (recover m))
  freeze m
  where
    recover m o n
      | isLeaf old o || isLeaf new n = pure ()
      | otherwise = do
          ko <- filterM (fmap not . isMappedIn m Old) (children old o)
          kn <- filterM (fmap not . isMappedIn m New) (children new n)
          when (not (null ko) && not (null kn)) $ do
            let round1 = alignOn exactKey ko kn
                taken1 = NodeMap.setFromList (map fst round1)
                taken2 = NodeMap.setFromList (map snd round1)
                ko2 = [k | k <- ko, NodeMap.setNotMember k taken1]
                kn2 = [k | k <- kn, NodeMap.setNotMember k taken2]
                round2 = alignOn looseKey ko2 kn2
                fresh = round1 ++ round2
            forM_ fresh (uncurry (link m))
            forM_ fresh (uncurry (recover m))
    exactKey forest k = (kind forest k, token forest k, fmap snd (unit forest k))
    looseKey forest k = (kind forest k, if isUnit forest k then token forest k else emptyToken, fmap snd (unit forest k))
    alignOn keyOf xs ys
      | length xs * length ys > 40000 =
          let mx = Map.fromListWith (flip (++)) [(keyOf old x, [x]) | x <- xs]
              my = Map.fromListWith (flip (++)) [(keyOf new y, [y]) | y <- ys]
           in [(x, y) | (k, [x]) <- Map.toList mx, Just [y] <- [Map.lookup k my]]
      | otherwise = lcs (map (keyOf old) xs) (map (keyOf new) ys) xs ys

-- The longest common subsequence of two keyed sequences, as the pairs of nodes it aligns, for
-- sequences small enough to tabulate.
lcs :: Eq k => [k] -> [k] -> [NodeId] -> [NodeId] -> [(NodeId, NodeId)]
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

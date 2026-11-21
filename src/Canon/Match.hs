-- | The refactor matcher of canon 0.3. It maps the nodes of every changed file of an old revision to
-- those of a new one in three indexed passes (Canon.Match.Gum), derives units from the node
-- mapping, and then compares under a normal form: a helper the change introduced is inlined into
-- its caller, and a helper the change removed is inlined into its caller, before the two are
-- compared, so that extracting and inlining a function, and changing its signature, keep a unit's
-- identity. A classifier (Canon.Match.Refactor) names what happened. Everything is derived and
-- deterministic: files are taken in path order, ties break on node numbers, and a unit whose best
-- two candidates are within the margin is ambiguous and so is not continued. ref:DEC-matcher-node-passes
-- ref:DEC-matcher-normal-form
module Canon.Match
  ( Result (..)
  , Named (..)
  , Decider (..)
  , Pins (..)
  , noPins
  , Thresholds (..)
  , defaultThresholds
  , matchTrees
  , matchForests
  , matchForestsPinned
  ) where

import Canon.Match.Gum
import Canon.Match.Refactor
import Canon.Match.Tree
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word64)

-- | A match with the name the classifier gave it and the steps of the normal form it needed.
data Named = Named
  { namedFrom :: Int
  , namedTo :: Int
  , namedName :: Text
  , namedSteps :: [Step]
  }
  deriving (Eq, Show)

-- | What decided a continuation: an author's assertion, an identical semantic form, the node
-- mapping's overlap, or the node mapping widened by the normal form's steps.
data Decider = ByAssertion | ByIdentity | ByNodes | ByNormalForm [Step]
  deriving (Eq, Show)

-- | What the author asserted, in the tags the caller gave its units, taken as fixed before anything
-- is derived: pairs that continue, pairs that are never joined, old units that continue nothing,
-- new units that continue nothing, and edges that are not continuation. The rest is derived around
-- them. ref:DEC-lineage-assertions
data Pins = Pins
  { pinJoin :: [(Int, Int)]
  , pinApart :: [(Int, Int)]
  , pinEnded :: [Int]
  , pinNew :: [Int]
  , pinEdges :: [(Int, Int, Text)]
  }
  deriving (Eq, Show)

-- | No assertions.
noPins :: Pins
noPins = Pins [] [] [] [] []

-- | What the matcher derived, in the tags the caller gave its units. A continued pair is the same
-- unit before and after. An edge is a derived relation that is not continuation, such as a helper
-- extracted from a unit that lives on, labelled with the refactor. A unit that is neither
-- continued nor ended nor new is ambiguous: its best two candidates are too close to call, so the
-- matcher refuses to guess, and the candidates are listed. The named list holds the refactor name
-- of every continued pair that changed anything a name covers. The pinned edges are the ones the
-- author asserted, kept apart from the derived ones. The scores are those of every candidate pair
-- the matcher weighed, and the deciders say what settled each continued pair.
data Result = Result
  { resContinued :: [(Int, Int)]
  , resEnded :: [Int]
  , resNew :: [Int]
  , resAmbiguous :: [(Int, [Int])]
  , resEdges :: [Named]
  , resNamed :: [Named]
  , resPinnedEdges :: [Named]
  , resScores :: Map.Map (Int, Int) Double
  , resDeciders :: Map.Map (Int, Int) Decider
  }
  deriving (Eq, Show)

-- | Matches the files of an old revision with those of a new one, given each file's path and tree.
-- The author's names for refactor signatures, as the registry holds them, may be empty.
matchTrees :: Thresholds -> Map.Map Text Text -> [(FilePath, Tree)] -> [(FilePath, Tree)] -> Result
matchTrees th authored olds news = matchForests th authored fo fn
  where
    fo = forestOf olds
    fn = forestOf news

-- | The same from forests already built.
matchForests :: Thresholds -> Map.Map Text Text -> Forest -> Forest -> Result
matchForests th authored = matchForestsPinned th authored noPins

-- | The same with the author's assertions honoured first: asserted pairs are fixed, pairs asserted
-- apart are never joined, and the rest is derived around them.
matchForestsPinned :: Thresholds -> Map.Map Text Text -> Pins -> Forest -> Forest -> Result
matchForestsPinned th authored pins fo fn = derive th authored pins fo fn (mapForests th fo fn)

type Bag = Map.Map Word64 Int

bagSize :: Bag -> Int
bagSize = sum . Map.elems

shared :: Bag -> Bag -> Int
shared a b = sum (Map.elems (Map.intersectionWith min a b))

-- What the unit derivation knows about one side: its units, how many nodes each owns outside its
-- nested units, the multiset of the semantic hashes of those nodes, and the words they hold.
data Side = Side
  { sideForest :: Forest
  , sideUnits :: [Node]
  , sideOwn :: IntMap.IntMap Int
  , sideBag :: IntMap.IntMap Bag
  , sideWords :: IntMap.IntMap (Set.Set Text)
  }

sideOf :: Forest -> Side
sideOf f = Side f units own bags wordsOf
  where
    units = unitNodes f
    owned = [n | n <- foldr (:) [] (forestNodes f), nodeEncl n >= 0]
    own = IntMap.fromListWith (+) [(nodeEncl n, 1) | n <- owned]
    bags = IntMap.fromListWith (Map.unionWith (+)) [(nodeEncl n, Map.singleton (nodeSem n) 1) | n <- owned, nodeId n /= nodeEncl n]
    wordsOf = IntMap.fromListWith Set.union [(nodeEncl n, Set.singleton (nodeText n)) | n <- owned, isLeaf n, nodeWord n]

ownOf :: Side -> Int -> Int
ownOf s u = IntMap.findWithDefault 0 u (sideOwn s)

bagOf :: Side -> Int -> Bag
bagOf s u = IntMap.findWithDefault Map.empty u (sideBag s)

unitName' :: Node -> Text
unitName' n = maybe T.empty (plainName . snd) (nodeUnit n)

-- The units a side introduced or removed relative to the other: those whose name the other side
-- lacks and whose whole form is not that of a unit the other side lost, which are the only ones the
-- normal form may inline.
foreign' :: Side -> Side -> [Node]
foreign' mine theirs = [n | n <- sideUnits mine, maybe False ((/= "file") . fst) (nodeUnit n), not (T.null (unitName' n)), Set.notMember (unitName' n) names, Set.notMember (nodeSem n) forms]
  where
    names = Set.fromList (map unitName' (sideUnits theirs))
    mineNames = Set.fromList (map unitName' (sideUnits mine))
    -- A unit with the form of one the other side has is a rename or a move of it, unless that one
    -- is still there under its own name, in which case this is a copy or an extraction of it.
    forms = Set.fromList [nodeSem n | n <- sideUnits theirs, Set.notMember (unitName' n) mineNames]

-- The helpers a unit calls: the foreign units whose name occurs among the words the unit owns,
-- followed transitively and only through those the test accepts, to a small depth.
closure :: Side -> Map.Map Text [Int] -> (Int -> Bool) -> Int -> [Int]
closure side helpers accept start = go (3 :: Int) [start] IntSet.empty
  where
    callsOf u = [h | w <- Set.toList (IntMap.findWithDefault Set.empty u (sideWords side)), h <- Map.findWithDefault [] w helpers, h /= start]
    go 0 _ seen = IntSet.toList seen
    go d frontier seen =
      let found = IntSet.fromList [h | u <- frontier, h <- callsOf u, accept h, not (IntSet.member h seen)]
       in if IntSet.null found then IntSet.toList seen else go (d - 1) (IntSet.toList found) (IntSet.union seen found)

data Candidate = Candidate
  { candOld :: Int
  , candNew :: Int
  , candScore :: Double
  , candExtracted :: [Int]
  , candInlined :: [Int]
  }

derive :: Thresholds -> Map.Map Text Text -> Pins -> Forest -> Forest -> Mapping -> Result
derive (Thresholds t margin) authored pins fo fn m =
  Result
    { resContinued = continued
    , resEnded = ended
    , resNew = fresh
    , resAmbiguous = ambiguous
    , resEdges = edges
    , resNamed = named
    , resPinnedEdges = pinnedEdges
    , resScores = Map.fromList [((tagO (candOld c), tagN (candNew c)), candScore c) | c <- candidates, tagO (candOld c) >= 0, tagN (candNew c) >= 0]
    , resDeciders = deciders
    }
  where
    tagO i = nodeTag (nodeAt fo i)
    tagN i = nodeTag (nodeAt fn i)
    -- The author's assertions, from tags to the unit nodes that carry them.
    oldByTag = IntMap.fromList [(nodeTag u, nodeId u) | u <- sideUnits so, nodeTag u >= 0]
    newByTag = IntMap.fromList [(nodeTag u, nodeId u) | u <- sideUnits sn, nodeTag u >= 0]
    pinnedJoins = Map.toList (Map.fromList [(o, n) | (a, b) <- pinJoin pins, Just o <- [IntMap.lookup a oldByTag], Just n <- [IntMap.lookup b newByTag]])
    pinnedJoinOld = IntSet.fromList (map fst pinnedJoins)
    pinnedJoinNew = IntSet.fromList (map snd pinnedJoins)
    pinnedEndedOld = IntSet.fromList [o | a <- pinEnded pins, Just o <- [IntMap.lookup a oldByTag]]
    pinnedFreshNew = IntSet.fromList [n | b <- pinNew pins, Just n <- [IntMap.lookup b newByTag]]
    pinnedApart = Set.fromList [(o, n) | (a, b) <- pinApart pins, Just o <- [IntMap.lookup a oldByTag], Just n <- [IntMap.lookup b newByTag]]
    pinnedEdges = [Named a b name [] | (a, b, name) <- pinEdges pins, IntMap.member a oldByTag, IntMap.member b newByTag]
    pinnedCandidates = [Candidate o n 1 [] [] | (o, n) <- pinnedJoins]
    blockedOld = IntSet.unions [pinnedJoinOld, pinnedEndedOld]
    blockedNew = IntSet.unions [pinnedJoinNew, pinnedFreshNew]
    so = sideOf fo
    sn = sideOf fn
    votes = Map.fromListWith (+) [((eo, en), 1 :: Int) | (o, n) <- IntMap.toList (mapOld m), let eo = nodeEncl (nodeAt fo o), let en = nodeEncl (nodeAt fn n), eo >= 0, en >= 0]
    placeKey f n = (filePath f n, nodeUnit n)
    named' = Map.fromListWith (++) [(placeKey fo n, [nodeId n]) | n <- sideUnits so]
    namedN = Map.fromListWith (++) [(placeKey fn n, [nodeId n]) | n <- sideUnits sn]
    samePlace = [((o, n), ()) | (k, [o]) <- Map.toList named', Just [n] <- [Map.lookup k namedN]]
    -- Units a rename accounts for are not helpers: a removed unit with a new unit like it under another
    -- name was renamed, and what a helper's name is called in is a matter for the renamed unit.
    -- ref:DEC-matcher-renames
    helpersN0 = foreign' sn so
    helpersO0 = foreign' so sn
    -- A rename in place: a removed unit and a new unit of one kind in one file, as like each other as
    -- T asks, and the closest to each other of those either has, within the margin. A unit renamed
    -- into another file has the node mapping's votes to say so; here only the unit bags speak, and a
    -- similar unit in another file is as likely a copy of it as its continuation.
    renameOptions =
      [ c
      | c <- renameAll
      , candScore c >= IntMap.findWithDefault 0 (candOld c) bestOld - margin
      , candScore c >= IntMap.findWithDefault 0 (candNew c) bestNew - margin
      ]
    renameAll =
      [ Candidate (nodeId g) (nodeId w) d [] []
      | not (null helpersN0)
      , g <- helpersO0
      , w <- unitsOf sn (nearBy indexNew (bagOf so (nodeId g)))
      , IntSet.member (nodeId w) helperSetN0
      , kindOf w == kindOf g
      , filePath fo g == filePath fn w
      , reachable (sizeIn sizeOld (nodeId g)) (sizeIn sizeNew (nodeId w))
      , let d = dice (bagOf so (nodeId g)) (bagOf sn (nodeId w))
      , d >= t
      ]
    bestOld = IntMap.fromListWith max [(candOld c, candScore c) | c <- renameAll]
    bestNew = IntMap.fromListWith max [(candNew c, candScore c) | c <- renameAll]
    helperSetN0 = IntSet.fromList (map nodeId helpersN0)
    -- The names the renames give that the exact pass or the unambiguous options settle, read as one word before the rest are settled: two new
    -- units that are both like an old one are told apart by which of them calls what the old one
    -- called, once the names of the units that were renamed beside it are carried over.
    (renamesSure, _, _) = select margin renameOptions
    exactRenames = [(unitName' x, unitName' y) | (o, n) <- IntMap.toList (mapOld m), let x = nodeAt fo o, let y = nodeAt fn n, nodeUnit x /= Nothing, kindOf x == kindOf y, nodeSem x == nodeSem y, unitName' x /= unitName' y, not (T.null (unitName' x)), not (T.null (unitName' y))]
    nameSubstitution = Map.fromList (exactRenames ++ [(unitName' (nodeAt fo (candOld c)), unitName' (nodeAt fn (candNew c))) | c <- renamesSure] ++ [(unitName' (nodeAt fo o), unitName' (nodeAt fn n)) | (o, n) <- pinnedJoins])
    carried = Set.map (\w -> Map.findWithDefault w w nameSubstitution)
    affinity u v =
      let a = carried (IntMap.findWithDefault Set.empty u (sideWords so))
          b = IntMap.findWithDefault Set.empty v (sideWords sn)
          k = Set.size (Set.union a b)
       in if k == 0 then 0 else fromIntegral (Set.size (Set.intersection a b)) / fromIntegral k :: Double
    (renamesChosen, _, _) = select margin (settle margin placeSet affinity renameOptions)
    renamedOld = IntSet.fromList (map candOld renamesChosen)
    renamedNew = IntSet.fromList (map candNew renamesChosen)
    helpersN = [h | h <- helpersN0, not (IntSet.member (nodeId h) renamedNew)]
    helpersO = [h | h <- helpersO0, not (IntSet.member (nodeId h) renamedOld)]
    indexByName hs = Map.fromListWith (++) [(unitName' h, [nodeId h]) | h <- hs]
    helperNameN = indexByName helpersN
    helperNameO = indexByName helpersO
    -- Whether at least a share of the first bag is in the second: half of T for a helper to count as
    -- drawn from a unit, T for a helper to count as holding the whole of one.
    containedAt share inner outer = let k = bagSize inner in k > 0 && fromIntegral (shared inner outer) / fromIntegral k >= share
    contained = containedAt (t / 2)
    holds = containedAt t
    candidates = Map.elems (Map.unions [keyed scored, keyed substitutes, keyed renameOptions])
    keyed cs = Map.fromList [((candOld c, candNew c), c) | c <- cs]
    scored = mapMaybe score (Map.keys (Map.union (Map.map (const ()) votes) (Map.fromList samePlace)))
    -- The node mapping is one to one, so a unit the author asserted apart from the unit the mapping
    -- chose has no vote for any other. Such a unit is offered every free unit of its kind that
    -- reaches T by Dice of the semantic hashes of its own nodes, so that it is derived around the
    -- assertion rather than left unmatched.
    apartOld = IntSet.fromList [o | (o, _) <- Set.toList pinnedApart]
    apartNew = IntSet.fromList [n | (_, n) <- Set.toList pinnedApart]
    free blocked w = not (IntSet.member (nodeId w) blocked)
    substitutes =
      [ Candidate (nodeId u) (nodeId w) d [] []
      | u <- sideUnits so
      , IntSet.member (nodeId u) apartOld
      , free blockedOld u
      , w <- sideUnits sn
      , kindOf w == kindOf u
      , free blockedNew w
      , Set.notMember (nodeId u, nodeId w) pinnedApart
      , let d = bagDice (bagOf so (nodeId u)) (bagOf sn (nodeId w))
      , d >= t
      ]
        ++ [ Candidate (nodeId u) (nodeId w) d [] []
           | w <- sideUnits sn
           , IntSet.member (nodeId w) apartNew
           , free blockedNew w
           , u <- sideUnits so
           , kindOf w == kindOf u
           , free blockedOld u
           , Set.notMember (nodeId u, nodeId w) pinnedApart
           , let d = bagDice (bagOf so (nodeId u)) (bagOf sn (nodeId w))
           , d >= t
           ]
    score (u, v) =
      let own = 2 * fromIntegral (Map.findWithDefault 0 (u, v) votes) / fromIntegral (max 1 (ownOf so u + ownOf sn v))
          -- The node mapping is one to one, so a unit whose near twin stands in a file the same change
          -- edits may have given its nodes to the twin. A unit that stays where it is, by kind, file and
          -- name, is also scored by the nodes it holds, whatever the mapping chose for them.
          base
            | Set.member (u, v) placeSet = max own (dice (bagOf so u) (bagOf sn v))
            | otherwise = own
          -- A helper counts as drawn from the old unit when its nodes are among those the old unit
          -- has and the new unit lacks, so that a copy of a unit that stays is never an extraction.
          -- It also counts when the units nested in the old unit are the ones nested in the helper:
          -- an extraction that leaves a unit holding only a call has its body, and the local
          -- definitions of it, under the helper.
          lost = Map.differenceWith (\a b -> if a > b then Just (a - b) else Nothing) (bagOf so u) (bagOf sn v)
          gained = Map.differenceWith (\a b -> if a > b then Just (a - b) else Nothing) (bagOf sn v) (bagOf so u)
          extracted = nub (closure sn helperNameN (\h -> contained (bagOf sn h) lost || carriesKids u h) v ++ nameExtended u v)
          inlined = closure so helperNameO (\g -> contained (bagOf so g) gained || carriesKids' g v) u
          left = Map.unionsWith (+) (bagOf so u : map (bagOf so) inlined)
          right = Map.unionsWith (+) (bagOf sn v : map (bagOf sn) extracted)
          widened = 2 * fromIntegral (shared left right) / fromIntegral (max 1 (bagSize left + bagSize right))
          -- A unit continues as a unit of its own kind: a helper widens a score only between units of
          -- one kind, so that a function is never carried to the module that exports its helper.
          sameKind = kindOf (nodeAt fo u) == kindOf (nodeAt fn v)
          result
            | not sameKind || (null extracted && null inlined) = (base, [], [])
            | otherwise = (max base widened, extracted, inlined)
          (s, e, i) = result
       in if s >= t || Set.member (u, v) placeSet then Just (Candidate u v s e i) else Nothing
    -- A helper named for the unit, holding the whole of what the unit was, is drawn from it even where
    -- the call cannot be seen, as when a signature is the whole of a unit in the grammar and the
    -- equation that calls the helper is not in it.
    nameExtended u v = [nodeId h | h <- helpersN, nodeId h /= v, kindOf h == kindOf (nodeAt fo u), unitName' (nodeAt fn v) == unitName' (nodeAt fo u), unitName' h /= unitName' (nodeAt fo u), not (T.null (unitName' (nodeAt fo u))), unitName' (nodeAt fo u) `T.isPrefixOf` unitName' h, holds (bagOf so u) (bagOf sn (nodeId h))]
    -- The share of the units nested in a unit that continue as units nested in another: the nodes
    -- of the nested units that are mapped from one to the other, over the nodes of those nested in
    -- the first (or the second).
    kidFlow = Map.fromListWith (+) [((eo, en), min (nodeSize x) (nodeSize y)) | (o, n) <- IntMap.toList (mapOld m), let x = nodeAt fo o, let y = nodeAt fn n, nodeUnit x /= Nothing, nodeUnit y /= Nothing, let eo = enclosingOf fo x, let en = enclosingOf fn y, eo >= 0, en >= 0]
    enclosingOf f x = nodeEncl (nodeAt f (nodeParent x))
    kidSizeOld = IntMap.fromListWith (+) [(enclosingOf fo x, nodeSize x) | x <- sideUnits so, enclosingOf fo x >= 0]
    kidSizeNew = IntMap.fromListWith (+) [(enclosingOf fn y, nodeSize y) | y <- sideUnits sn, enclosingOf fn y >= 0]
    carriesKids u h =
      let k = IntMap.findWithDefault 0 u kidSizeOld
       in k >= kidSizeFloor && fromIntegral (Map.findWithDefault 0 (u, h) kidFlow) / fromIntegral k >= t
    carriesKids' g v =
      let k = IntMap.findWithDefault 0 v kidSizeNew
       in k >= kidSizeFloor && fromIntegral (Map.findWithDefault 0 (g, v) kidFlow) / fromIntegral k >= t
    -- A helper the change introduced and a caller that holds it explain each other's pairs: the old
    -- unit does not continue as the helper, and the old helper does not continue as the caller.
    explained = Set.fromList ([(candOld c, h) | c <- candidates, h <- candExtracted c] ++ [(g, candNew c) | c <- candidates, g <- candInlined c])
    pairs =
      [ c
      | c <- candidates
      , Set.notMember (candOld c, candNew c) explained
      , not (IntSet.member (candOld c) blockedOld)
      , not (IntSet.member (candNew c) blockedNew)
      , Set.notMember (candOld c, candNew c) pinnedApart
      ]
    (selected, ambiguousOld0, ambiguousNew0) = select margin (settle margin placeSet affinity pairs)
    -- A match between units that are not the same by name and place is checked against the units
    -- the node mapping could not see because it is one to one: a second new unit as like the old one
    -- as the matched one, as when a rule is copied, or a second old unit as like the new one. Such a
    -- match is ambiguous, whichever copy the mapping happened to choose. ref:DEC-matcher-rivals
    placeSet = Set.fromList (map fst samePlace)
    takenNew = IntSet.fromList (map candNew selected ++ IntSet.toList blockedNew)
    takenOld = IntSet.fromList (map candOld selected ++ IntSet.toList blockedOld)
    helperSet = IntSet.fromList (concatMap candExtracted selected ++ concatMap candInlined selected)
    dice = bagDice
    bagDice a b = let k = bagSize a + bagSize b in if k == 0 then 0 else 2 * fromIntegral (shared a b) / fromIntegral k :: Double
    kindOf n = fmap fst (nodeUnit n)
    -- Units that share a rare hash with a bag, which every unit that reaches T against it does unless
    -- all its hashes are common: an index from hash to units, left out for hashes in more than
    -- sixty-four units, so that no unit is compared with every other.
    indexOf side = Map.filter ((<= 64) . length) (Map.fromListWith (++) [(h, [i]) | (i, bag) <- IntMap.toList (sideBag side), h <- Map.keys bag])
    twinsOf side = Map.fromListWith (++) [(nodeSem n, [n]) | n <- sideUnits side]
    twinOld = twinsOf so
    twinNew = twinsOf sn
    indexOld = indexOf so
    indexNew = indexOf sn
    nearBy index bag = IntSet.toList (IntSet.fromList (concat [Map.findWithDefault [] h index | h <- Map.keys bag]))
    unitsOf side ids = [n | i <- ids, let n = nodeAt (sideForest side) i, isUnitNode n]
    isUnitNode n = nodeUnit n /= Nothing
    sizeOld = IntMap.map bagSize (sideBag so)
    sizeNew = IntMap.map bagSize (sideBag sn)
    -- Whether two sizes could reach T at all, since the best a pair can score is twice the smaller
    -- over the sum.
    reachable a b = let k = a + b in k > 0 && 2 * fromIntegral (min a b) / fromIntegral k >= (t :: Double)
    sizeIn sizes i = IntMap.findWithDefault 0 i sizes
    rivalsOf c =
      let u = candOld c
          v = candNew c
          here = dice (bagOf so u) (bagOf sn v)
          close x = x >= t && here - x < margin
          -- A rival the carried names tell apart from the matched unit is not a rival: it calls what
          -- the old unit called under its old names, as the matched unit does not.
          apart a b = affinity u a - affinity u b >= affinityMargin
          apartOld a b = affinity a v - affinity b v >= affinityMargin
          newRivals = [nodeId w | w <- unitsOf sn (nearBy indexNew (bagOf so u)), nodeId w /= v, not (apart v (nodeId w)), kindOf w == kindOf (nodeAt fn v), not (IntSet.member (nodeId w) takenNew), not (IntSet.member (nodeId w) helperSet), not (IntSet.member (nodeId w) blockedNew), Set.notMember (u, nodeId w) pinnedApart, reachable (sizeIn sizeOld u) (sizeIn sizeNew (nodeId w)), close (dice (bagOf so u) (bagOf sn (nodeId w)))]
          oldRivals = [nodeId w | w <- unitsOf so (nearBy indexOld (bagOf sn v)), nodeId w /= u, not (apartOld u (nodeId w)), kindOf w == kindOf (nodeAt fo u), not (IntSet.member (nodeId w) takenOld), not (IntSet.member (nodeId w) helperSet), not (IntSet.member (nodeId w) blockedOld), Set.notMember (nodeId w, v) pinnedApart, reachable (sizeIn sizeOld (nodeId w)) (sizeIn sizeNew v), close (dice (bagOf so (nodeId w)) (bagOf sn v))]
          -- A unit of exactly the matched one's form is a rival even when another unit has taken it,
          -- since which of two copies a unit continues is then a guess: a rule copied into two files
          -- and renamed in both is ambiguous for each old copy.
          twinsNew = [nodeId w | w <- Map.findWithDefault [] (nodeSem (nodeAt fn v)) twinNew, nodeId w /= v, kindOf w == kindOf (nodeAt fn v), not (IntSet.member (nodeId w) blockedNew), Set.notMember (u, nodeId w) pinnedApart]
          twinsOld = [nodeId w | w <- Map.findWithDefault [] (nodeSem (nodeAt fo u)) twinOld, nodeId w /= u, kindOf w == kindOf (nodeAt fo u), not (IntSet.member (nodeId w) blockedOld), Set.notMember (nodeId w, v) pinnedApart]
       in (c, nub (newRivals ++ twinsNew), nub (oldRivals ++ twinsOld))
    checked = [rivalsOf c | c <- selected, Set.notMember (candOld c, candNew c) placeSet]
    doubted = [(c, ns, os) | (c, ns, os) <- checked, not (null ns && null os)]
    doubtedPairs = Set.fromList [(candOld c, candNew c) | (c, _, _) <- doubted]
    accepted = pinnedCandidates ++ [c | c <- selected, Set.notMember (candOld c, candNew c) doubtedPairs]
    ambiguousOld = ambiguousOld0 ++ [(candOld c, candNew c : ns) | (c, ns, _) <- doubted, not (null ns)] ++ [(u', [candNew c]) | (c, _, os) <- doubted, u' <- os]
    ambiguousNew = ambiguousNew0 ++ [(candNew c, candOld c : os) | (c, _, os) <- doubted, not (null os)]
    deciders =
      Map.fromList
        [ ((a, b), how)
        | c <- accepted
        , let a = tagO (candOld c)
        , let b = tagN (candNew c)
        , a >= 0
        , b >= 0
        , let how
                | IntSet.member (candOld c) pinnedJoinOld = ByAssertion
                | not (null (candExtracted c) && null (candInlined c)) = ByNormalForm [Inline]
                | nodeSem (nodeAt fo (candOld c)) == nodeSem (nodeAt fn (candNew c)) = ByIdentity
                | otherwise = ByNodes
        ]
    matchedOld = IntSet.fromList [candOld c | c <- accepted]
    matchedNew = IntSet.fromList [candNew c | c <- accepted]
    tagged f ids = [nodeTag (nodeAt f i) | i <- ids, nodeTag (nodeAt f i) >= 0]
    continued = [(a, b) | c <- sortOn (\x -> (candOld x, candNew x)) accepted, let a = nodeTag (nodeAt fo (candOld c)), let b = nodeTag (nodeAt fn (candNew c)), a >= 0, b >= 0]
    ambiguousOldSet = IntSet.fromList (map fst ambiguousOld ++ concatMap snd ambiguousNew)
    ambiguousNewSet = IntSet.fromList (concatMap snd ambiguousOld ++ map fst ambiguousNew)
    ended = tagged fo [nodeId u | u <- sideUnits so, not (IntSet.member (nodeId u) matchedOld), not (IntSet.member (nodeId u) ambiguousOldSet)]
    fresh = tagged fn [nodeId u | u <- sideUnits sn, not (IntSet.member (nodeId u) matchedNew), not (IntSet.member (nodeId u) ambiguousNewSet)]
    ambiguous = [(a, tagged fn bs) | (o, bs) <- ambiguousOld, let a = nodeTag (nodeAt fo o), a >= 0]
    -- The refactor of each accepted pair, and the edges to the helpers its normal form used.
    refactors = [(c, classify c) | c <- sortOn (\x -> (candOld x, candNew x)) accepted]
    classify c =
      let uo = nodeAt fo (candOld c)
          un = nodeAt fn (candNew c)
          kind = maybe T.empty fst (nodeUnit un)
          change = Change (unitName' uo /= unitName' un) (filePath fo uo /= filePath fn un || container fo uo /= container fn un)
          rehome = fmap fst (nodeUnit uo) /= fmap fst (nodeUnit un) || container fo uo /= container fn un
          arityShift = case (arityOf so (candOld c), arityOf sn (candNew c)) of
            (Just a, Just b) -> a /= b
            _ -> False
          steps = [Inline | not (null (candExtracted c) && null (candInlined c))] ++ [Params | arityShift && null (candExtracted c) && null (candInlined c)] ++ [Rehome | rehome]
          direction
            | not (null (candExtracted c)) = Added
            | not (null (candInlined c)) = Removed
            | otherwise = Neutral
       in (refactorName authored kind direction change steps, steps)
    container f n = case [u | a <- ancestors f (nodeId n), let u = nodeAt f a, nodeUnit u /= Nothing, fmap fst (nodeUnit u) /= Just "file"] of
      (u : _) -> unitName' u
      [] -> T.empty
    named =
      [ Named a b name steps
      | (c, (name, steps)) <- refactors
      , not (T.null name)
      , let a = nodeTag (nodeAt fo (candOld c))
      , let b = nodeTag (nodeAt fn (candNew c))
      , a >= 0
      , b >= 0
      ]
    edges =
      concat
        [ [ Named a b name steps
          | h <- candExtracted c
          , let b = nodeTag (nodeAt fn h)
          , b >= 0
          , let (steps, name) = derivedFrom Added (candOld c) h
          ]
            ++ [ Named a' b' name steps
               | g <- candInlined c
               , let a' = nodeTag (nodeAt fo g)
               , let b' = nodeTag (nodeAt fn (candNew c))
               , a' >= 0
               , b' >= 0
               , let (steps, name) = derivedFrom Removed g (candNew c)
               ]
        | c <- sortOn (\x -> (candOld x, candNew x)) accepted
        , let a = nodeTag (nodeAt fo (candOld c))
        , a >= 0
        ]
    -- The steps and name of a helper: inlining it, and changing parameters when the helper holds
    -- the whole of the unit and has another arity.
    derivedFrom direction oldUnit newUnit =
      let whole = case direction of
            Added -> holds (bagOf so oldUnit) (bagOf sn newUnit)
            _ -> holds (bagOf sn newUnit) (bagOf so oldUnit)
          arityShift = case (arityOf so oldUnit, arityOf sn newUnit) of
            (Just a, Just b) -> a /= b
            _ -> False
          steps = [Inline] ++ [Params | whole && arityShift]
          kind = maybe T.empty fst (nodeUnit (nodeAt fo oldUnit))
          name = refactorName authored kind direction (Change False False) steps
       in (steps, name)

-- The number of parameters a function takes, from the structure of the tree. A grammar that groups the
-- parameters of a function, as the C family, Python, Rust, Go, Kotlin and TypeScript grammars do,
-- has a node for the list, named for its parameters, and a node for each parameter, and they are
-- counted (see 'groupedArity'). A function whose parameter list is empty has none of them, only
-- the two parentheses after its name, and takes none. Otherwise the equation is read: a function
-- defined by an equation has its parameters before the equals sign. On the lossless tree the equals
-- sign sits in the node that holds the right-hand side, and the parameters are the arguments of the
-- application that is the preceding sibling of that node: the first node under it that branches has
-- the function's name for its first child and a parameter for each of the others. On a tree read
-- from text the words before the equals sign are the siblings of the sign itself. A function that
-- puts its parameters in parentheses has them in the first group, as commas. Nothing when the unit
-- has none of these, or when its left-hand side is not a plain application.
-- ref:DEC-matcher-normal-form
arityOf :: Side -> Int -> Maybe Int
arityOf side u = case groupedArity side u of
  Just n -> Just n
  Nothing -> equationArity side u

-- The parameters of a unit whose grammar groups them. The list is the first node, no deeper than
-- four below the unit and outside any unit nested in it, whose kind has param in it and is not about
-- types, generics, lifetimes, returns or results, so that the parameters of a generic or of a result
-- are never the function's own. Its parameters are the topmost nodes under it whose kind names a
-- parameter and is not itself a list, which are counted once however deep they go; a parameter of Go
-- that declares several names counts each, and Python's, which have no node of their own named
-- param, are the tfpdef and vfpdef nodes. A function-like unit with no list and a pair of
-- parentheses after its own name takes none, and anything else has no grouped arity.
groupedArity :: Side -> Int -> Maybe Int
groupedArity side u = case listNodes (nodeAt f u) (0 :: Int) of
  (l : _) -> Just (if isItem (kindOf' l) then countItem l else length' (items l))
  [] -> if functionLike && emptyParentheses then Just 0 else Nothing
  where
    f = sideForest side
    lowerKind = T.toLower . nodeKind
    kindOf' = lowerKind
    functionLike = maybe False ((`elem` ["function", "method", "func", "fun", "def", "constructor", "init", "fn"]) . fst) (nodeUnit (nodeAt f u))
    aboutParameter k = "param" `T.isInfixOf` k && not (any (`T.isInfixOf` k) ["type", "generic", "lifetime", "template", "return", "result"])
    barred k = any (`T.isInfixOf` k) ["block", "body", "statement", "expression", "return", "result", "type", "generic", "lifetime"]
    listNodes n d
      | d >= 4 = []
      | otherwise = concat [visit x d | k <- nodeKids n, let x = nodeAt f k, nodeUnit x == Nothing, not (isLeaf x)]
    visit x d
      | aboutParameter (lowerKind x) = [x]
      | barred (lowerKind x) = []
      | otherwise = listNodes x (d + 1)
    isList k = "list" `T.isInfixOf` k || "clause" `T.isInfixOf` k || "s" `T.isSuffixOf` k
    isItem k = k `elem` ["tfpdef", "vfpdef"] || ("param" `T.isInfixOf` k && not (isList k) && not ("modifier" `T.isInfixOf` k))
    items n = concat [if isItem (lowerKind x) then [x] else if isLeaf x then [] else items x | k <- nodeKids n, let x = nodeAt f k]
    length' = sum . map countItem
    -- A parameter of Go that lists names, as in (a, b int), is one parameter for each name.
    countItem x
      | lowerKind x == "parameterdecl" = case [length [() | j <- descendantsOf n, let w = nodeAt f j, isLeaf w, nodeWord w] | k <- nodeKids x, let n = nodeAt f k, lowerKind n == "identifierlist"] of
          (c : _) -> max 1 c
          [] -> 1
      | otherwise = 1
    ownedLeaves = [n | i <- [u + 1 .. nodeEnd (nodeAt f u)], let n = nodeAt f i, nodeEncl n == u, isLeaf n]
    emptyParentheses = case dropWhile ((/= "self") . nodeKind) ownedLeaves of
      (_ : open : close : _) -> nodeText open == "(" && nodeText close == ")"
      _ -> False

equationArity :: Side -> Int -> Maybe Int
equationArity side u = case [n | n <- ownedNodes, isLeaf n, nodeText n == "="] of
  (eq : _) -> case [k | k <- takeWhile (/= nodeId eq) (nodeKids (nodeAt f (nodeParent eq)))] of
    [] -> leftHandSide (nodeAt f (nodeParent eq))
    before -> Just (length [k | k <- before, let x = nodeAt f k, if isLeaf x then nodeWord x else True])
  [] -> case [n | n <- ownedNodes, not (isLeaf n), nodeKind n == "group"] of
    (g : _) -> Just (length [k | k <- nodeKids g, let x = nodeAt f k, isLeaf x, nodeText x == ","] + (if length (nodeKids g) > 2 then 1 else 0))
    [] -> Nothing
  where
    f = sideForest side
    ownedNodes = [n | i <- [u + 1 .. nodeEnd (nodeAt f u)], let n = nodeAt f i, nodeEncl n == u]
    -- The node before the right-hand side among its siblings, followed down while it has one child.
    leftHandSide rhs = do
      let siblings = nodeKids (nodeAt f (nodeParent rhs))
      before <- case takeWhile (/= nodeId rhs) siblings of
        [] -> Nothing
        ks -> Just (last ks)
      application (nodeAt f before)
    application n = case nodeKids n of
      [only] -> application (nodeAt f only)
      kids@(_ : _ : _)
        | allSame [nodeKind (nodeAt f k) | k <- kids] -> Just (length kids - 1)
      _ -> if isLeaf n then Just 0 else Nothing
    allSame ks = case ks of
      (k : rest) -> all (== k) rest
      [] -> True

-- How far one candidate's words, with the names of the units renamed beside it carried over, must
-- stand above another's for the two not to be a tie, as a share of their union.
affinityMargin :: Double
affinityMargin = 0.15

-- The fewest nodes the units nested in a unit must hold for their continuing elsewhere to say that
-- the body of the unit went there.
kidSizeFloor :: Int
kidSizeFloor = 40

-- Resolves ties a score cannot. When the best candidates of an old unit, or of a new one, are within
-- the margin of each other, one of them that stands where the old unit stood, by kind, file and
-- name, is the continuation, and failing that one whose words are the old unit's, with the renames
-- carried over, by clearly more than any other. The winner is raised just clear of the margin, so the
-- selection that follows sees no tie. ref:DEC-matcher-renames
settle :: Double -> Set.Set (Int, Int) -> (Int -> Int -> Double) -> [Candidate] -> [Candidate]
settle margin place affinityOf pool = map raise pool
  where
    byOld = Map.fromListWith (++) [(candOld c, [c]) | c <- pool]
    byNew = Map.fromListWith (++) [(candNew c, [c]) | c <- pool]
    key c = (candOld c, candNew c)
    wins = Map.fromListWith max [(key w, top + margin) | cs <- Map.elems byOld ++ Map.elems byNew, (top, w) <- winnerOf cs]
    raise c = case Map.lookup (key c) wins of
      Just target | target > candScore c -> c {candScore = target}
      _ -> c
    winnerOf cs = case sortOn (Down . candScore) cs of
      sorted@(best : _ : _) ->
        let tied = [c | c <- sorted, candScore best - candScore c < margin]
         in case tied of
              (_ : _ : _) -> [(candScore best, w) | Just w <- [resolve tied]]
              _ -> []
      _ -> []
    resolve tied = case [c | c <- tied, Set.member (key c) place] of
      [only] -> Just only
      [] -> byAffinity tied
      _ -> Nothing
    byAffinity tied = case sortOn (Down . fst) [(affinityOf (candOld c) (candNew c), c) | c <- tied] of
      ((a, c) : (b, _) : _) | a - b >= affinityMargin -> Just c
      _ -> Nothing

-- Chooses one-to-one matches from scored candidates. A unit whose best two candidates are within
-- the margin is ambiguous, on either side, and is taken out; among the rest, a pair that is the
-- best of both is accepted. This repeats until nothing changes, so a unit whose rival was taken or
-- was ambiguous is decided in a later round.
select :: Double -> [Candidate] -> ([Candidate], [(Int, [Int])], [(Int, [Int])])
select margin = go [] [] []
  where
    go acc ambO ambN pool
      | null pool = (reverse acc, reverse ambO, reverse ambN)
      | null accepted && null newO && null newN = (reverse acc, reverse ambO, reverse ambN)
      | otherwise = go (reverse accepted ++ acc) (reverse newO ++ ambO) (reverse newN ++ ambN) rest
      where
        byOld = group candOld pool
        byNew = group candNew pool
        tiedOld = [(u, map candNew (tied cs)) | (u, cs) <- Map.toList byOld, length cs > 1, isTied cs]
        tiedNew = [(v, map candOld (tied cs)) | (v, cs) <- Map.toList byNew, length cs > 1, isTied cs]
        dropOld = IntSet.fromList (map fst tiedOld ++ concatMap snd tiedNew)
        dropNew = IntSet.fromList (map fst tiedNew ++ concatMap snd tiedOld)
        newO = tiedOld ++ [(u, [v]) | (v, us) <- tiedNew, u <- us]
        newN = tiedNew
        live = [c | c <- pool, not (IntSet.member (candOld c) dropOld), not (IntSet.member (candNew c) dropNew)]
        liveOld = group candOld live
        liveNew = group candNew live
        accepted =
          [ c
          | c <- live
          , (b : _) <- [fromMaybe [] (Map.lookup (candOld c) liveOld)]
          , (b' : _) <- [fromMaybe [] (Map.lookup (candNew c) liveNew)]
          , candNew b == candNew c
          , candOld b' == candOld c
          ]
        usedOld = IntSet.fromList (map candOld accepted)
        usedNew = IntSet.fromList (map candNew accepted)
        rest = [c | c <- live, not (IntSet.member (candOld c) usedOld), not (IntSet.member (candNew c) usedNew)]
    group key cs = Map.map (sortOn (\c -> (Down (candScore c), candOld c, candNew c))) (Map.fromListWith (++) [(key c, [c]) | c <- cs])
    isTied (a : b : _) = candScore a - candScore b < margin
    isTied _ = False
    tied cs@(a : _) = [c | c <- cs, candScore a - candScore c < margin]
    tied [] = []

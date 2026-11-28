{-# LANGUAGE BangPatterns #-}
-- | The refactor matcher of canon 0.3. It maps the nodes of every changed file of an old revision to
-- those of a new one in three indexed passes (Canon.Match.Gum), derives units from the node
-- mapping, and then compares under a normal form: a helper the change introduced is inlined into
-- its caller, and a helper the change removed is inlined into its caller, before the two are
-- compared, so that extracting and inlining a function, and changing its signature, keep a unit's
-- identity. A classifier (Canon.Match.Refactor) names what happened. Everything is derived and
-- deterministic: files are taken in path order, ties break on node numbers, and a unit whose best
-- two candidates are within the margin is ambiguous and so is not continued. ref:dec/matcher-node-passes
-- ref:dec/matcher-normal-form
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
  , matchForestsWith
  , pieceArities
  ) where

import qualified Canon.Match.Bag as Bag
import Canon.Match.Bag (Bag)
import Canon.Match.Index (Owned (..), nearOf, ownedByUnit, postingsOf, samePlaces)
import Canon.Match.Forest (Forest, NodeId)
import qualified Canon.Match.Forest as F
import Canon.Match.Gum
import Canon.Match.Refactor
import qualified Canon.Match.NodeMap as NodeMap
import qualified Canon.Match.Pairs as Pairs
import qualified Canon.Match.Words as Words
import Canon.Match.Tree (Raw)
import qualified Data.IntMap.Strict as IntMap
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Int (Int32)
import Data.Word (Word32)
import Data.Ord (Down (..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as UV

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
-- them. ref:dec/lineage-assertions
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

-- | Matches the files of an old revision with those of a new one, given each file's path and raw tree.
-- The author's names for refactor signatures, as the registry holds them, may be empty.
matchTrees :: Thresholds -> Map.Map Text Text -> [(FilePath, Raw)] -> [(FilePath, Raw)] -> Result
matchTrees th authored olds news = uncurry (matchForests th authored) (F.fromRaws olds news)

-- | The same from the forests of the two sides, built together by 'Canon.Match.Forest.fromRaws'.
matchForests :: Thresholds -> Map.Map Text Text -> Forest -> Forest -> Result
matchForests th authored = matchForestsPinned th authored noPins

-- | The same with the author's assertions honoured first: asserted pairs are fixed, pairs asserted
-- apart are never joined, and the rest is derived around them.
matchForestsPinned :: Thresholds -> Map.Map Text Text -> Pins -> Forest -> Forest -> Result
matchForestsPinned th authored pins = matchForestsWith th authored pins ([], [])

-- | The same for forests that leave out the files whose two sides are the same, as the replay's do for a file whose
-- tree did not change (ref:dec/memory-target): the plain names of the units of those files, as the old side and the new
-- side have them, are the only thing of them the derivation reads. A unit is a helper the change introduced or removed
-- only if the other side has no unit of its name, and a unit of a file that did not change is on both sides, so a name
-- one of them has is a name the other side has, whether or not the file is in the forests.
matchForestsWith :: Thresholds -> Map.Map Text Text -> Pins -> ([Text], [Text]) -> Forest -> Forest -> Result
matchForestsWith th authored pins (namesOld, namesNew) fo fn = case mapForests th fo fn of
  -- The mapping is made before anything of the derivation is, which would otherwise hold the bag of every
  -- unit of both sides while the passes build their indexes.
  !mapping -> settled (derive th authored pins (Set.fromList namesOld, Set.fromList namesNew) (F.forDerivation fo) (F.forDerivation fn) mapping)

-- A result with every field evaluated. A field that is still to be computed holds the whole of what
-- it is computed from, the forests of both sides and the bag of every unit, for as long as the result
-- is held, and a commit's result is held until it is judged; evaluated, it holds only its answer.
-- ref:dec/matcher-forest
settled :: Result -> Result
settled r = foldr seq r [pairs (resContinued r), ints (resEnded r), ints (resNew r), foldl' (\() (a, bs) -> a `seq` ints bs) () (resAmbiguous r), named (resEdges r), named (resNamed r), named (resPinnedEdges r), Map.foldl' (\() d -> d `seq` ()) () (resScores r), Map.foldl' (\() d -> decided d) () (resDeciders r)]
  where
    ints = foldl' (\() i -> i `seq` ()) ()
    pairs = foldl' (\() (a, b) -> a `seq` b `seq` ()) ()
    named = foldl' (\() n -> namedFrom n `seq` namedTo n `seq` namedName n `seq` foldl' (flip seq) () (namedSteps n)) ()
    decided d = case d of
      ByNormalForm steps -> foldl' (flip seq) () steps
      _ -> d `seq` ()

bagSize :: Bag -> Int
bagSize = Bag.size

shared :: Bag -> Bag -> Int
shared = Bag.shared

-- What the unit derivation knows about one side: its units, how many nodes each owns outside its
-- nested units, the multiset of the semantic hashes of those nodes, and the words they hold.
data Side = Side
  { sideForest :: Forest
  , sideUnits :: ![NodeId]
  , sideOwn :: !(NodeMap.NodeMap Int)
  , sideBag :: !(NodeMap.NodeMap Bag)
  , sideWords :: !(NodeMap.NodeMap Words.Words)
  }

sideOf :: Forest -> Side
sideOf f = case foldl' addOwned (Owns NodeMap.empty NodeMap.empty NodeMap.empty) (ownedByUnit f) of
  Owns own bags wordsOf -> Side f (F.units f) own bags wordsOf
  where
    -- What each unit owns is taken one unit at a time, and a unit's hashes and names are held only until its
    -- bag and its words are made, so that the hashes of every node of the forest are never held together.
    -- ref:dec/parser-memory
    addOwned (Owns own bags wordsOf) o =
      Owns (NodeMap.insertWith const (ownedUnit o) (ownedCount o) own) (NodeMap.insertWith const (ownedUnit o) (bagOfOwned o) bags) (NodeMap.insertWith const (ownedUnit o) (Words.fromColumn (ownedNames o UV.++ F.extraNames (ownedExtra o))) wordsOf)
    -- The hashes the unit's own nodes have, and the hashes of the nodes of the subtrees that were collapsed to one node, which
    -- are held as a bag already.
    bagOfOwned o
      | UV.null (F.extraHashes (ownedExtra o)) = Bag.fromColumn (ownedHashes o)
      | otherwise = Bag.unions [Bag.fromColumn (ownedHashes o), Bag.fromCounted (F.extraHashes (ownedExtra o)) (F.extraTallies (ownedExtra o))]

-- What the units of a side own, as they are tallied.
data Owns = Owns !(NodeMap.NodeMap Int) !(NodeMap.NodeMap Bag) !(NodeMap.NodeMap Words.Words)

ownOf :: Side -> NodeId -> Int
ownOf s u = NodeMap.findWithDefault 0 u (sideOwn s)

bagOf :: Side -> NodeId -> Bag
bagOf s u = NodeMap.findWithDefault Bag.empty u (sideBag s)

-- The name of a unit as one identifier, empty for a node that is not a unit.
plainOf :: Side -> NodeId -> Text
plainOf s = F.plainUnitName (sideForest s)

-- The units a side introduced or removed relative to the other: those whose name the other side
-- lacks and whose whole form is not that of a unit the other side lost, which are the only ones the
-- normal form may inline.
foreign' :: Side -> Set.Set Text -> Side -> Set.Set Text -> [NodeId]
foreign' mine extraMine theirs extraTheirs = [n | n <- sideUnits mine, F.unitKindText (sideForest mine) n /= "file", not (T.null (plainOf mine n)), Set.notMember (plainOf mine n) names, Set.notMember (F.semanticHash (sideForest mine) n) forms]
  where
    -- The names of the units of files left out of the forests count, as those of the units that are in them.
    names = Set.union extraTheirs (Set.fromList (map (plainOf theirs) (sideUnits theirs)))
    mineNames = Set.union extraMine (Set.fromList (map (plainOf mine) (sideUnits mine)))
    -- A unit with the form of one the other side has is a rename or a move of it, unless that one
    -- is still there under its own name, in which case this is a copy or an extraction of it.
    forms = Set.fromList [F.semanticHash (sideForest theirs) n | n <- sideUnits theirs, Set.notMember (plainOf theirs n) mineNames]

-- The helpers a unit calls: the foreign units whose name occurs among the words the unit owns,
-- followed transitively and only through those the test accepts, to a small depth.
closure :: Side -> IntMap.IntMap [NodeId] -> (NodeId -> Bool) -> NodeId -> [NodeId]
closure side helpers accept start = go (3 :: Int) [start] NodeMap.emptySet
  where
    callsOf u = [h | w <- Words.toKeys (NodeMap.findWithDefault Words.empty u (sideWords side)), h <- IntMap.findWithDefault [] (fromIntegral w) helpers, h /= start]
    go 0 _ seen = NodeMap.setToList seen
    go d frontier seen =
      let found = NodeMap.setFromList [h | u <- frontier, h <- callsOf u, accept h, NodeMap.setNotMember h seen]
       in if NodeMap.setNull found then NodeMap.setToList seen else go (d - 1) (NodeMap.setToList found) (NodeMap.setUnion seen found)

data Candidate = Candidate
  { candOld :: {-# UNPACK #-} !NodeId
  , candNew :: {-# UNPACK #-} !NodeId
  , candScore :: {-# UNPACK #-} !Double
  , candExtracted :: ![NodeId]
  , candInlined :: ![NodeId]
  }

derive :: Thresholds -> Map.Map Text Text -> Pins -> (Set.Set Text, Set.Set Text) -> Forest -> Forest -> Mapping -> Result
derive (Thresholds t margin) authored pins (extraOld, extraNew) fo fn m =
  -- What is asked of the mapping is asked first, and all of it, so that the mapping is garbage before the bag of
  -- every unit of both sides is built, which is when the derivation holds the most. ref:dec/matcher-forest
  votes `seq` exactRenames `seq`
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
    tagO = F.tag fo
    tagN = F.tag fn
    -- The author's assertions, from tags to the unit nodes that carry them.
    oldByTag = IntMap.fromList [(tagO u, u) | u <- sideUnits so, tagO u >= 0]
    newByTag = IntMap.fromList [(tagN u, u) | u <- sideUnits sn, tagN u >= 0]
    pinnedJoins = Map.toList (Map.fromList [(o, n) | (a, b) <- pinJoin pins, Just o <- [IntMap.lookup a oldByTag], Just n <- [IntMap.lookup b newByTag]])
    pinnedJoinOld = NodeMap.setFromList (map fst pinnedJoins)
    pinnedJoinNew = NodeMap.setFromList (map snd pinnedJoins)
    pinnedEndedOld = NodeMap.setFromList [o | a <- pinEnded pins, Just o <- [IntMap.lookup a oldByTag]]
    pinnedFreshNew = NodeMap.setFromList [n | b <- pinNew pins, Just n <- [IntMap.lookup b newByTag]]
    pinnedApart = Set.fromList [(o, n) | (a, b) <- pinApart pins, Just o <- [IntMap.lookup a oldByTag], Just n <- [IntMap.lookup b newByTag]]
    pinnedEdges = [Named a b name [] | (a, b, name) <- pinEdges pins, IntMap.member a oldByTag, IntMap.member b newByTag]
    pinnedCandidates = [Candidate o n 1 [] [] | (o, n) <- pinnedJoins]
    blockedOld = NodeMap.setUnions [pinnedJoinOld, pinnedEndedOld]
    blockedNew = NodeMap.setUnions [pinnedJoinNew, pinnedFreshNew]
    so = sideOf fo
    sn = sideOf fn
    -- The pairs are folded over one at a time and not listed, because a list of every mapped pair is held whole
    -- by whatever reads the pairs a second time. ref:dec/data-oriented-tree
    votes = Pairs.finish (foldMappedPairs (\acc o n -> case (F.enclosingUnit fo o, F.enclosingUnit fn n) of (Just eo, Just en) -> Pairs.bumpBy (1 + F.collapsedExtra fo o) eo en acc; _ -> acc) Pairs.emptyTally m)
    -- Units a rename accounts for are not helpers: a removed unit with a new unit like it under another
    -- name was renamed, and what a helper's name is called in is a matter for the renamed unit.
    -- ref:dec/matcher-renames
    helpersN0 = foreign' sn extraNew so extraOld
    helpersO0 = foreign' so extraOld sn extraNew
    -- A rename in place: a removed unit and a new unit of one kind in one file, as like each other as
    -- T asks, and the closest to each other of those either has, within the margin. A unit renamed
    -- into another file has the node mapping's votes to say so; here only the unit bags speak, and a
    -- similar unit in another file is as likely a copy of it as its continuation.
    renameOptions =
      [ c
      | c <- renameAll
      , candScore c >= NodeMap.findWithDefault 0 (candOld c) bestOld - margin
      , candScore c >= NodeMap.findWithDefault 0 (candNew c) bestNew - margin
      ]
    renameAll =
      [ Candidate g w d [] []
      | not (null helpersN0)
      , g <- helpersO0
      , w <- unitsOf sn (nearBy indexNew (bagOf so g))
      , NodeMap.setMember w helperSetN0
      , kindOf fn w == kindOf fo g
      , F.fileOf fo g == F.fileOf fn w
      , reachable (sizeIn sizeOld g) (sizeIn sizeNew w)
      , let d = dice (bagOf so g) (bagOf sn w)
      , d >= t
      ]
    bestOld = NodeMap.fromListWith max [(candOld c, candScore c) | c <- renameAll]
    bestNew = NodeMap.fromListWith max [(candNew c, candScore c) | c <- renameAll]
    helperSetN0 = NodeMap.setFromList helpersN0
    -- The names the renames give that the exact pass or the unambiguous options settle, read as one word before the rest are settled: two new
    -- units that are both like an old one are told apart by which of them calls what the old one
    -- called, once the names of the units that were renamed beside it are carried over.
    (renamesSure, _, _) = select margin renameOptions
    -- The names are put in the map one pair at a time and not listed, a later pair for a name replacing an earlier one.
    exactRenames = foldMappedPairs (\acc o n -> if F.isUnit fo o && F.isUnit fn n && kindOf fo o == kindOf fn n && F.semanticHash fo o == F.semanticHash fn n && F.plainUnitName fo o /= F.plainUnitName fn n && not (T.null (F.plainUnitName fo o)) && not (T.null (F.plainUnitName fn n)) then Map.insert (F.plainUnitName fo o) (F.plainUnitName fn n) acc else acc) Map.empty m
    nameSubstitution = foldl' (\acc (a, b) -> Map.insert a b acc) (foldl' (\acc c -> Map.insert (plainOf so (candOld c)) (plainOf sn (candNew c)) acc) exactRenames renamesSure) [(plainOf so o, plainOf sn n) | (o, n) <- pinnedJoins]
    -- The same renames as the numbers of tokens, which is what the words of a unit are.
    substitution = tokenSubstitution fo nameSubstitution
    carried ws = if IntMap.null substitution then ws else Words.mapKeys (\k -> IntMap.findWithDefault k (fromIntegral k) substitution) ws
    affinity u v =
      let a = carried (NodeMap.findWithDefault Words.empty u (sideWords so))
          b = NodeMap.findWithDefault Words.empty v (sideWords sn)
          k = Words.union a b
       in if k == 0 then 0 else fromIntegral (Words.overlap a b) / fromIntegral k :: Double
    (renamesChosen, _, _) = select margin (settle margin placeSet affinity renameOptions)
    renamedOld = NodeMap.setFromList (map candOld renamesChosen)
    renamedNew = NodeMap.setFromList (map candNew renamesChosen)
    helpersN = [h | h <- helpersN0, NodeMap.setNotMember h renamedNew]
    helpersO = [h | h <- helpersO0, NodeMap.setNotMember h renamedOld]
    indexByName side hs = tokenIndex (sideForest side) (Map.fromListWith (++) [(plainOf side h, [h]) | h <- hs])
    helperNameN = indexByName sn helpersN
    helperNameO = indexByName so helpersO
    -- Whether at least a share of the first bag is in the second: half of T for a helper to count as
    -- drawn from a unit, T for a helper to count as holding the whole of one.
    containedAt share inner outer = let k = bagSize inner in k > 0 && fromIntegral (shared inner outer) / fromIntegral k >= share
    contained = containedAt (t / 2)
    holds = containedAt t
    candidates = Map.elems (Map.unions [keyed scored, keyed substitutes, keyed renameOptions])
    keyed cs = Map.fromList [((candOld c, candNew c), c) | c <- cs]
    scored = mapMaybe score (Pairs.mergePairs votes placeSet)
    -- The node mapping is one to one, so a unit the author asserted apart from the unit the mapping
    -- chose has no vote for any other. Such a unit is offered every free unit of its kind that
    -- reaches T by Dice of the semantic hashes of its own nodes, so that it is derived around the
    -- assertion rather than left unmatched.
    apartOld = NodeMap.setFromList [o | (o, _) <- Set.toList pinnedApart]
    apartNew = NodeMap.setFromList [n | (_, n) <- Set.toList pinnedApart]
    free blocked w = NodeMap.setNotMember w blocked
    substitutes =
      [ Candidate u w d [] []
      | u <- sideUnits so
      , NodeMap.setMember u apartOld
      , free blockedOld u
      , w <- sideUnits sn
      , kindOf fn w == kindOf fo u
      , free blockedNew w
      , Set.notMember (u, w) pinnedApart
      , let d = bagDice (bagOf so u) (bagOf sn w)
      , d >= t
      ]
        ++ [ Candidate u w d [] []
           | w <- sideUnits sn
           , NodeMap.setMember w apartNew
           , free blockedNew w
           , u <- sideUnits so
           , kindOf fn w == kindOf fo u
           , free blockedOld u
           , Set.notMember (u, w) pinnedApart
           , let d = bagDice (bagOf so u) (bagOf sn w)
           , d >= t
           ]
    score (u, v) =
      let own = 2 * fromIntegral (Pairs.countOf u v votes) / fromIntegral (max 1 (ownOf so u + ownOf sn v))
          -- A unit that stays at its place, in its file with its kind and name, is as like itself as its
          -- unit bags say, whatever the node mapping gave its nodes: a sibling of the same shape may have taken them.
          base = if Pairs.setMember u v placeSet then max own (bagDice (bagOf so u) (bagOf sn v)) else own
          -- A helper counts as drawn from the old unit when its nodes are among those the old unit
          -- has and the new unit lacks, so that a copy of a unit that stays is never an extraction.
          lost = Bag.lessBy (bagOf so u) (bagOf sn v)
          gained = Bag.lessBy (bagOf sn v) (bagOf so u)
          extracted = (closure sn helperNameN (\h -> contained (bagOf sn h) lost) v)
          inlined = closure so helperNameO (\g -> contained (bagOf so g) gained) u
          left = Bag.unions (bagOf so u : map (bagOf so) inlined)
          right = Bag.unions (bagOf sn v : map (bagOf sn) extracted)
          widened = 2 * fromIntegral (shared left right) / fromIntegral (max 1 (bagSize left + bagSize right))
          result
            | null extracted && null inlined = (base, [], [])
            | otherwise = (max base widened, extracted, inlined)
          (s, e, i) = result
       in if s >= t then Just (Candidate u v s e i) else Nothing
    -- A helper the change introduced and a caller that holds it explain each other's pairs: the old
    -- unit does not continue as the helper, and the old helper does not continue as the caller.
    explained = Set.fromList ([(candOld c, h) | c <- candidates, h <- candExtracted c] ++ [(g, candNew c) | c <- candidates, g <- candInlined c])
    pairs =
      [ c
      | c <- candidates
      , Set.notMember (candOld c, candNew c) explained
      , NodeMap.setNotMember (candOld c) blockedOld
      , NodeMap.setNotMember (candNew c) blockedNew
      , Set.notMember (candOld c, candNew c) pinnedApart
      ]
    (selected, ambiguousOld0, ambiguousNew0) = select margin (settle margin placeSet affinity pairs)
    -- A match between units that are not the same by name and place is checked against the units
    -- the node mapping could not see because it is one to one: a second new unit as like the old one
    -- as the matched one, as when a rule is copied, or a second old unit as like the new one. Such a
    -- match is ambiguous, whichever copy the mapping happened to choose. ref:dec/matcher-rivals
    placeSet = samePlaces fo fn
    takenNew = NodeMap.setFromList (map candNew selected ++ NodeMap.setToList blockedNew)
    takenOld = NodeMap.setFromList (map candOld selected ++ NodeMap.setToList blockedOld)
    helperSet = NodeMap.setFromList (concatMap candExtracted selected ++ concatMap candInlined selected)
    dice = bagDice
    bagDice a b = let k = bagSize a + bagSize b in if k == 0 then 0 else 2 * fromIntegral (shared a b) / fromIntegral k :: Double
    kindOf f n = fmap fst (F.unit f n)
    -- Units that share a rare hash with a bag, which every unit that reaches T against it does unless
    -- all its hashes are common: an index from hash to units, left out for hashes in more than
    -- sixty-four units, so that no unit is compared with every other.
    indexOf side = postingsOf (NodeMap.toList (sideBag side))
    twinsOf side = Map.fromListWith (++) [(F.semanticHash (sideForest side) n, [n]) | n <- sideUnits side]
    twinOld = twinsOf so
    twinNew = twinsOf sn
    indexOld = indexOf so
    indexNew = indexOf sn
    nearBy index bag = NodeMap.setToList (NodeMap.setFromList (nearOf index bag))
    unitsOf side ids = [i | i <- ids, F.isUnit (sideForest side) i]
    sizeOld = NodeMap.map bagSize (sideBag so)
    sizeNew = NodeMap.map bagSize (sideBag sn)
    -- Whether two sizes could reach T at all, since the best a pair can score is twice the smaller
    -- over the sum.
    reachable a b = let k = a + b in k > 0 && 2 * fromIntegral (min a b) / fromIntegral k >= (t :: Double)
    sizeIn sizes i = NodeMap.findWithDefault 0 i sizes
    rivalsOf c =
      let u = candOld c
          v = candNew c
          here = dice (bagOf so u) (bagOf sn v)
          close x = x >= t && here - x < margin
          -- A rival the carried names tell apart from the matched unit is not a rival: it calls what
          -- the old unit called under its old names, as the matched unit does not.
          apart a b = affinity u a - affinity u b >= affinityMargin
          apartOld' a b = affinity a v - affinity b v >= affinityMargin
          newRivals = [w | w <- unitsOf sn (nearBy indexNew (bagOf so u)), w /= v, not (apart v w), kindOf fn w == kindOf fn v, NodeMap.setNotMember w takenNew, NodeMap.setNotMember w helperSet, NodeMap.setNotMember w blockedNew, Set.notMember (u, w) pinnedApart, reachable (sizeIn sizeOld u) (sizeIn sizeNew w), close (dice (bagOf so u) (bagOf sn w))]
          oldRivals = [w | w <- unitsOf so (nearBy indexOld (bagOf sn v)), w /= u, not (apartOld' u w), kindOf fo w == kindOf fo u, NodeMap.setNotMember w takenOld, NodeMap.setNotMember w helperSet, NodeMap.setNotMember w blockedOld, Set.notMember (w, v) pinnedApart, reachable (sizeIn sizeOld w) (sizeIn sizeNew v), close (dice (bagOf so w) (bagOf sn v))]
          -- A unit of exactly the matched one's form is a rival even when another unit has taken it,
          -- since which of two copies a unit continues is then a guess: a rule copied into two files
          -- and renamed in both is ambiguous for each old copy.
          twinsNew = [w | w <- Map.findWithDefault [] (F.semanticHash fn v) twinNew, w /= v, kindOf fn w == kindOf fn v, NodeMap.setNotMember w blockedNew, Set.notMember (u, w) pinnedApart]
          twinsOld = [w | w <- Map.findWithDefault [] (F.semanticHash fo u) twinOld, w /= u, kindOf fo w == kindOf fo u, NodeMap.setNotMember w blockedOld, Set.notMember (w, v) pinnedApart]
       in (c, nub (newRivals ++ twinsNew), nub (oldRivals ++ twinsOld))
    checked = [rivalsOf c | c <- selected, not (Pairs.setMember (candOld c) (candNew c) placeSet)]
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
                | NodeMap.setMember (candOld c) pinnedJoinOld = ByAssertion
                | not (null (candExtracted c) && null (candInlined c)) = ByNormalForm [Inline]
                | F.semanticHash fo (candOld c) == F.semanticHash fn (candNew c) = ByIdentity
                | otherwise = ByNodes
        ]
    matchedOld = NodeMap.setFromList [candOld c | c <- accepted]
    matchedNew = NodeMap.setFromList [candNew c | c <- accepted]
    tagged tagOf ids = [tagOf i | i <- ids, tagOf i >= 0]
    continued = [(a, b) | c <- sortOn (\x -> (candOld x, candNew x)) accepted, let a = tagO (candOld c), let b = tagN (candNew c), a >= 0, b >= 0]
    ambiguousOldSet = NodeMap.setFromList (map fst ambiguousOld ++ concatMap snd ambiguousNew)
    ambiguousNewSet = NodeMap.setFromList (concatMap snd ambiguousOld ++ map fst ambiguousNew)
    ended = tagged tagO [u | u <- sideUnits so, NodeMap.setNotMember u matchedOld, NodeMap.setNotMember u ambiguousOldSet]
    fresh = tagged tagN [u | u <- sideUnits sn, NodeMap.setNotMember u matchedNew, NodeMap.setNotMember u ambiguousNewSet]
    ambiguous = [(a, tagged tagN bs) | (o, bs) <- ambiguousOld, let a = tagO o, a >= 0]
    -- The refactor of each accepted pair, and the edges to the helpers its normal form used.
    refactors = [(c, classify c) | c <- sortOn (\x -> (candOld x, candNew x)) accepted]
    classify c =
      let uo = candOld c
          un = candNew c
          kind = F.unitKindText fn un
          change = Change (plainOf so uo /= plainOf sn un) (F.fileOf fo uo /= F.fileOf fn un || container so uo /= container sn un)
          rehome = fmap fst (F.unit fo uo) /= fmap fst (F.unit fn un) || container so uo /= container sn un
          arityShift = case (arityOf so uo, arityOf sn un) of
            (Just a, Just b) -> a /= b
            _ -> False
          steps = [Inline | not (null (candExtracted c) && null (candInlined c))] ++ [Params | arityShift && null (candExtracted c) && null (candInlined c)] ++ [Rehome | rehome]
          direction
            | not (null (candExtracted c)) = Added
            | not (null (candInlined c)) = Removed
            | otherwise = Neutral
       in (refactorName authored kind direction change steps, steps)
    container side n = case [a | a <- F.ancestors (sideForest side) n, F.isUnit (sideForest side) a, F.unitKindText (sideForest side) a /= "file"] of
      (u : _) -> plainOf side u
      [] -> T.empty
    named =
      [ Named a b name steps
      | (c, (name, steps)) <- refactors
      , not (T.null name)
      , let a = tagO (candOld c)
      , let b = tagN (candNew c)
      , a >= 0
      , b >= 0
      ]
    edges =
      concat
        [ [ Named a b name steps
          | h <- candExtracted c
          , let b = tagN h
          , b >= 0
          , let (steps, name) = derivedFrom Added (candOld c) h
          ]
            ++ [ Named a' b' name steps
               | g <- candInlined c
               , let a' = tagO g
               , let b' = tagN (candNew c)
               , a' >= 0
               , b' >= 0
               , let (steps, name) = derivedFrom Removed g (candNew c)
               ]
        | c <- sortOn (\x -> (candOld x, candNew x)) accepted
        , let a = tagO (candOld c)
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
          kind = F.unitKindText fo oldUnit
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
-- ref:dec/matcher-normal-form
arityOf :: Side -> NodeId -> Maybe Int
arityOf side u = case F.arityOverride (sideForest side) u of
  Just counted -> counted
  Nothing -> case groupedArity side u of
    Just n -> Just n
    Nothing -> equationArity side u

-- | The count of parameters of every unit of a piece, in the order of its units, minus one for a unit with none: what
-- 'Canon.Match.Forest.collapsePiece' is given to keep for the units whose own nodes it takes out. ref:dec/memory-target
pieceArities :: F.Piece -> UV.Vector Int32
pieceArities piece = UV.fromList [maybe (-1) fromIntegral (arityOf (Side whole [] NodeMap.empty NodeMap.empty NodeMap.empty) u) | u <- F.units whole]
  where
    (whole, _) = F.fromPieces [("", piece)] []

-- The parameters of a unit whose grammar groups them. The list is the first node, no deeper than
-- four below the unit and outside any unit nested in it, whose kind has param in it and is not about
-- types, generics, lifetimes, returns or results, so that the parameters of a generic or of a result
-- are never the function's own. Its parameters are the topmost nodes under it whose kind names a
-- parameter and is not itself a list, which are counted once however deep they go; a parameter of Go
-- that declares several names counts each, and Python's, which have no node of their own named
-- param, are the tfpdef and vfpdef nodes. A function-like unit with no list and a pair of
-- parentheses after its own name takes none, and anything else has no grouped arity.
groupedArity :: Side -> NodeId -> Maybe Int
groupedArity side u = case listNodes u (0 :: Int) of
  (l : _) -> Just (if isItem (lowerKind l) then countItem l else length' (items l))
  [] -> if functionLike && emptyParentheses then Just 0 else Nothing
  where
    f = sideForest side
    lowerKind = T.toLower . F.kindText f . F.kind f
    functionLike = maybe False ((`elem` ["function", "method", "func", "fun", "def", "constructor", "init", "fn"]) . F.kindText f . fst) (F.unit f u)
    aboutParameter k = "param" `T.isInfixOf` k && not (any (`T.isInfixOf` k) ["type", "generic", "lifetime", "template", "return", "result"])
    barred k = any (`T.isInfixOf` k) ["block", "body", "statement", "expression", "return", "result", "type", "generic", "lifetime"]
    listNodes n d
      | d >= 4 = []
      | otherwise = concat [visit x d | x <- F.children f n, not (F.isUnit f x), not (F.isLeaf f x)]
    visit x d
      | aboutParameter (lowerKind x) = [x]
      | barred (lowerKind x) = []
      | otherwise = listNodes x (d + 1)
    isList k = "list" `T.isInfixOf` k || "clause" `T.isInfixOf` k || "s" `T.isSuffixOf` k
    isItem k = k `elem` ["tfpdef", "vfpdef"] || ("param" `T.isInfixOf` k && not (isList k) && not ("modifier" `T.isInfixOf` k))
    items n = concat [if isItem (lowerKind x) then [x] else if F.isLeaf f x then [] else items x | x <- F.children f n]
    length' = sum . map countItem
    -- A parameter of Go that lists names, as in (a, b int), is one parameter for each name.
    countItem x
      | lowerKind x == "parameterdecl" = case [length [() | w <- F.descendants f n, F.isLeaf f w, F.isName f w] | n <- F.children f x, lowerKind n == "identifierlist"] of
          (c : _) -> max 1 c
          [] -> 1
      | otherwise = 1
    ownedLeaves = [n | n <- F.descendants f u, F.enclosingUnit f n == Just u, F.isLeaf f n]
    emptyParentheses = case dropWhile ((/= "self") . F.kindText f . F.kind f) ownedLeaves of
      (_ : open : close : _) -> tokenOf open == "(" && tokenOf close == ")"
      _ -> False
    tokenOf = F.tokenText f . F.token f

equationArity :: Side -> NodeId -> Maybe Int
equationArity side u = case [n | n <- ownedNodes, F.isLeaf f n, tokenOf n == "="] of
  (eq : _) -> case [k | k <- takeWhile (/= eq) (siblingsOf eq)] of
    [] -> maybe Nothing leftHandSide (F.parent f eq)
    before -> Just (length [k | k <- before, if F.isLeaf f k then F.isName f k else True])
  [] -> case [n | n <- ownedNodes, not (F.isLeaf f n), kindOf n == "group"] of
    (g : _) -> Just (length [k | k <- F.children f g, F.isLeaf f k, tokenOf k == ","] + (if length (F.children f g) > 2 then 1 else 0))
    [] -> Nothing
  where
    f = sideForest side
    ownedNodes = [n | n <- F.descendants f u, F.enclosingUnit f n == Just u]
    tokenOf = F.tokenText f . F.token f
    kindOf = F.kindText f . F.kind f
    siblingsOf n = maybe [] (F.children f) (F.parent f n)
    -- The node before the right-hand side among its siblings, followed down while it has one child.
    leftHandSide rhs = do
      before <- case takeWhile (/= rhs) (siblingsOf rhs) of
        [] -> Nothing
        ks -> Just (last ks)
      application before
    application n = case F.children f n of
      [only] -> application only
      kids@(_ : _ : _)
        | allSame [F.kind f k | k <- kids] -> Just (length kids - 1)
      _ -> if F.isLeaf f n then Just 0 else Nothing
    allSame ks = case ks of
      (k : rest) -> all (== k) rest
      [] -> True

-- How far one candidate's words, with the names of the units renamed beside it carried over, must
-- stand above another's for the two not to be a tie, as a share of their union.
affinityMargin :: Double
affinityMargin = 0.15

-- Resolves ties a score cannot. When the best candidates of an old unit, or of a new one, are within
-- the margin of each other, one of them that stands where the old unit stood, by kind, file and
-- name, is the continuation, and failing that one whose words are the old unit's, with the renames
-- carried over, by clearly more than any other. The winner is raised just clear of the margin, so the
-- selection that follows sees no tie. ref:dec/matcher-renames
settle :: Double -> Pairs.PairSet -> (NodeId -> NodeId -> Double) -> [Candidate] -> [Candidate]
settle margin place affinityOf pool = map raise pool
  where
    byOld = Map.fromListWith (++) [(candOld c, [c]) | c <- pool]
    byNew = Map.fromListWith (++) [(candNew c, [c]) | c <- pool]
    key c = (candOld c, candNew c)
    wins = Map.fromListWith max [(key w, top + margin * 1.01) | cs <- Map.elems byOld ++ Map.elems byNew, (top, w) <- winnerOf cs]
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
    resolve tied = case [c | c <- tied, Pairs.setMember (candOld c) (candNew c) place] of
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
select :: Double -> [Candidate] -> ([Candidate], [(NodeId, [NodeId])], [(NodeId, [NodeId])])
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
        dropOld = NodeMap.setFromList (map fst tiedOld ++ concatMap snd tiedNew)
        dropNew = NodeMap.setFromList (map fst tiedNew ++ concatMap snd tiedOld)
        newO = tiedOld ++ [(u, [v]) | (v, us) <- tiedNew, u <- us]
        newN = tiedNew
        live = [c | c <- pool, NodeMap.setNotMember (candOld c) dropOld, NodeMap.setNotMember (candNew c) dropNew]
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
        usedOld = NodeMap.setFromList (map candOld accepted)
        usedNew = NodeMap.setFromList (map candNew accepted)
        rest = [c | c <- live, NodeMap.setNotMember (candOld c) usedOld, NodeMap.setNotMember (candNew c) usedNew]
    group key cs = Map.map (sortOn (\c -> (Down (candScore c), candOld c, candNew c))) (Map.fromListWith (++) [(key c, [c]) | c <- cs])
    isTied (a : b : _) = candScore a - candScore b < margin
    isTied _ = False
    tied cs@(a : _) = [c | c <- cs, candScore a - candScore c < margin]
    tied [] = []

-- The numbers of the tokens a map of renames between texts is about: for each token whose text is a name
-- that is renamed, the number of the token of the name it is renamed to. A name that no token of the forests
-- has is given a number of its own that no token has, so that two of them are two words and neither is any
-- word of the other side.
tokenSubstitution :: Forest -> Map.Map Text Text -> IntMap.IntMap Word32
tokenSubstitution f renames
  | Map.null renames = IntMap.empty
  | otherwise = IntMap.fromList [(fromIntegral (F.tokenKey t), idOf (renames Map.! name)) | (t, name) <- F.tokensWhere f (`Map.member` renames)]
  where
    targets = Set.fromList (Map.elems renames)
    present = Map.fromList [(name, F.tokenKey t) | (t, name) <- F.tokensWhere f (`Set.member` targets)]
    fresh = Map.fromList (zip [name | name <- Set.toAscList targets, Map.notMember name present] [0x80000000 ..])
    idOf name = case Map.lookup name present of
      Just k -> k
      Nothing -> Map.findWithDefault 0 name fresh

-- The nodes of a map from names, indexed by the number of the token of each name, for the names that a token
-- of the forests has: a word of a unit is such a token, so a name that none has is the word of no unit.
tokenIndex :: Forest -> Map.Map Text [NodeId] -> IntMap.IntMap [NodeId]
tokenIndex f byName = IntMap.fromList [(fromIntegral (F.tokenKey t), byName Map.! name) | (t, name) <- F.tokensWhere f (`Map.member` byName)]

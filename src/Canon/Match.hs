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
  , Thresholds (..)
  , defaultThresholds
  , matchTrees
  , matchForests
  ) where

import Canon.Match.Gum
import Canon.Match.Refactor
import Canon.Match.Tree
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import Data.List (sortOn)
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

-- | What the matcher derived, in the tags the caller gave its units. A continued pair is the same
-- unit before and after. An edge is a derived relation that is not continuation, such as a helper
-- extracted from a unit that lives on, labelled with the refactor. A unit that is neither
-- continued nor ended nor new is ambiguous: its best two candidates are too close to call, so the
-- matcher refuses to guess, and the candidates are listed. The named list holds the refactor name
-- of every continued pair that changed anything a name covers.
data Result = Result
  { resContinued :: [(Int, Int)]
  , resEnded :: [Int]
  , resNew :: [Int]
  , resAmbiguous :: [(Int, [Int])]
  , resEdges :: [Named]
  , resNamed :: [Named]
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
matchForests th authored fo fn = derive th authored fo fn (mapForests th fo fn)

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

derive :: Thresholds -> Map.Map Text Text -> Forest -> Forest -> Mapping -> Result
derive (Thresholds t margin) authored fo fn m = Result continued ended fresh ambiguous edges named
  where
    so = sideOf fo
    sn = sideOf fn
    votes = Map.fromListWith (+) [((eo, en), 1 :: Int) | (o, n) <- IntMap.toList (mapOld m), let eo = nodeEncl (nodeAt fo o), let en = nodeEncl (nodeAt fn n), eo >= 0, en >= 0]
    placeKey f n = (filePath f n, nodeUnit n)
    named' = Map.fromListWith (++) [(placeKey fo n, [nodeId n]) | n <- sideUnits so]
    namedN = Map.fromListWith (++) [(placeKey fn n, [nodeId n]) | n <- sideUnits sn]
    samePlace = [((o, n), ()) | (k, [o]) <- Map.toList named', Just [n] <- [Map.lookup k namedN]]
    helpersN = foreign' sn so
    helpersO = foreign' so sn
    indexByName hs = Map.fromListWith (++) [(unitName' h, [nodeId h]) | h <- hs]
    helperNameN = indexByName helpersN
    helperNameO = indexByName helpersO
    -- Whether at least a share of the first bag is in the second: half of T for a helper to count as
    -- drawn from a unit, T for a helper to count as holding the whole of one.
    containedAt share inner outer = let k = bagSize inner in k > 0 && fromIntegral (shared inner outer) / fromIntegral k >= share
    contained = containedAt (t / 2)
    holds = containedAt t
    candidates =
      mapMaybe score (Map.keys (Map.union (Map.map (const ()) votes) (Map.fromList samePlace)))
    score (u, v) =
      let base = 2 * fromIntegral (Map.findWithDefault 0 (u, v) votes) / fromIntegral (max 1 (ownOf so u + ownOf sn v))
          -- A helper counts as drawn from the old unit when its nodes are among those the old unit
          -- has and the new unit lacks, so that a copy of a unit that stays is never an extraction.
          lost = Map.differenceWith (\a b -> if a > b then Just (a - b) else Nothing) (bagOf so u) (bagOf sn v)
          gained = Map.differenceWith (\a b -> if a > b then Just (a - b) else Nothing) (bagOf sn v) (bagOf so u)
          extracted = closure sn helperNameN (\h -> contained (bagOf sn h) lost) v
          inlined = closure so helperNameO (\g -> contained (bagOf so g) gained) u
          left = Map.unionsWith (+) (bagOf so u : map (bagOf so) inlined)
          right = Map.unionsWith (+) (bagOf sn v : map (bagOf sn) extracted)
          widened = 2 * fromIntegral (shared left right) / fromIntegral (max 1 (bagSize left + bagSize right))
          result
            | null extracted && null inlined = (base, [], [])
            | otherwise = (max base widened, extracted, inlined)
          (s, e, i) = result
       in if s >= t then Just (Candidate u v s e i) else Nothing
    -- A helper the change introduced and a caller that holds it explain each other's pairs: the old
    -- unit does not continue as the helper, and the old helper does not continue as the caller.
    explained = Set.fromList ([(candOld c, h) | c <- candidates, h <- candExtracted c] ++ [(g, candNew c) | c <- candidates, g <- candInlined c])
    pairs = [c | c <- candidates, Set.notMember (candOld c, candNew c) explained]
    (accepted, ambiguousOld, ambiguousNew) = select margin pairs
    matchedOld = IntSet.fromList [candOld c | c <- accepted]
    matchedNew = IntSet.fromList [candNew c | c <- accepted]
    tagged f ids = [nodeTag (nodeAt f i) | i <- ids, nodeTag (nodeAt f i) >= 0]
    continued = [(a, b) | c <- sortOn (\x -> (candOld x, candNew x)) accepted, let a = nodeTag (nodeAt fo (candOld c)), let b = nodeTag (nodeAt fn (candNew c)), a >= 0, b >= 0]
    ambiguousOldSet = IntSet.fromList (map fst ambiguousOld)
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

-- The number of parameters a function takes, read as the words and groups before the first equals
-- sign on the line that holds it, or the commas of the first group when the language puts the
-- parameters in parentheses. Nothing when the unit has neither.
arityOf :: Side -> Int -> Maybe Int
arityOf side u = case [n | n <- ownedNodes, isLeaf n, nodeText n == "="] of
  (eq : _) ->
    let parent = nodeAt f (nodeParent eq)
        before = takeWhile (/= nodeId eq) (nodeKids parent)
     in Just (length [k | k <- before, let x = nodeAt f k, if isLeaf x then nodeWord x else True])
  [] -> case [n | n <- ownedNodes, not (isLeaf n), nodeKind n == "group"] of
    (g : _) -> Just (length [k | k <- nodeKids g, let x = nodeAt f k, isLeaf x, nodeText x == ","] + (if length (nodeKids g) > 2 then 1 else 0))
    [] -> Nothing
  where
    f = sideForest side
    ownedNodes = [n | i <- [u + 1 .. nodeEnd (nodeAt f u)], let n = nodeAt f i, nodeEncl n == u]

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

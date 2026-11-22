-- | Lineage as a person sees and changes it. The matcher (Canon.Match) derives, for a change between
-- two revisions, which units continue, end, are new, are ambiguous or descend from another; this
-- module turns that into a list of decisions, each with a short stable id and the evidence for it,
-- reads the author's assertions from the registry (Canon.Lineage.Registry) and gives them to the
-- matcher as fixed points, and turns a person's wish to reverse a decision into the assertion that
-- does it. It is pure: the commands in Canon.Lineage.Run read the revisions and write the files.
--
-- A decision's id is a digest of the units it is about, the kind of decision and nothing else, so
-- it does not change when the decision is reversed, and an asserted decision keeps the id the
-- derived one had. A unit is named by its address: the semantic hash of its green node, the
-- one canon spit --view ir prints as its :sem, or, for a unit with no green tree, a differently
-- tagged hash of its text form, so the two are never compared. Its path and name tell copies apart. ref:DEC-lineage-assertions
module Canon.Lineage
  ( Params (..)
  , UnitInfo (..)
  , DecisionKind (..)
  , Decision (..)
  , Applied (..)
  , Analysis (..)
  , Verb (..)
  , LineageCommand (..)
  , Spec (..)
  , analyse
  , unitLabel
  , assertionFor
  , moveAssertion
  , splitAssertion
  , mergeAssertion
  , findDecision
  , resolveUnit
  , parseLineage
  , parseSpec
  , renderAnalysis
  , renderDecision
  , specLabel
  ) where

import Canon.Blake3 (blake3Hex)
import Canon.Lineage.Registry
import Canon.Match
import Canon.Match.Forest (Piece, fromPieces, pieceUnits)
import Canon.Match.Refactor (signatureOf)
import Canon.Match.Replay (greenSidesWith)
import Canon.Match.Tree
import Canon.Replay.Match (Unit (..))
import Data.Char (isHexDigit)
import qualified Data.IntMap.Strict as IntMap
import Data.List (isPrefixOf, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Text.Printf (printf)

-- | What an analysis needs besides the two sides: the thresholds, the author's refactor names, and
-- the assertions with the digests of their files.
data Params = Params
  { paramThresholds :: Thresholds
  , paramNames :: Map.Map Text Text
  , paramAssertions :: [(Text, Assertion)]
  }

-- | A unit of one side of a change: the tag the matcher knows it by, where it is, and its address.
data UnitInfo = UnitInfo
  { unitTag :: Int
  , unitPlace :: Text
  , unitKindOf :: Text
  , unitNameOf :: Text
  , unitAddress :: Address
  }
  deriving (Eq, Show)

-- | What a decision says about its units.
data DecisionKind = Continued | Gone | Fresh | Ambiguous | Descended
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | One decision about a change. A continuation has the old unit and the new one, an ended unit only
-- the old, a new unit only the new, an ambiguous unit the old one and its candidates, and a
-- descent an edge between two units that does not continue either. The evidence is what a person
-- needs to judge it, the assertions that caused it are named by their file digests, and a
-- continuation of a unit that is the same before and after is trivial, so a listing may leave it out.
data Decision = Decision
  { decisionId :: Text
  , decisionKind :: DecisionKind
  , decisionOld :: [UnitInfo]
  , decisionNew :: [UnitInfo]
  , decisionEvidence :: [Text]
  , decisionRefactor :: Text
  , decisionAsserted :: [Text]
  , decisionTrivial :: Bool
  }
  deriving (Eq, Show)

-- | An assertion and whether it applied to this change, with what was wrong when it could not.
data Applied = Applied
  { appliedId :: Text
  , appliedAssertion :: Assertion
  , appliedState :: Either Text ()
  }
  deriving (Eq, Show)

-- | The analysis of a change: its decisions, the assertions as they applied, the units on each side,
-- and the matcher's own result.
data Analysis = Analysis
  { analysisDecisions :: [Decision]
  , analysisAssertions :: [Applied]
  , analysisOld :: [UnitInfo]
  , analysisNew :: [UnitInfo]
  , analysisResult :: Result
  }

-- | A unit as a person reads it.
unitLabel :: UnitInfo -> Text
unitLabel u = unitPlace u <> ": " <> unitNameOf u

shortAddress :: UnitInfo -> Text
shortAddress = T.take 8 . addressDigest . unitAddress

addressDigest :: Address -> Text
addressDigest a = case a of
  Semantic h -> h
  TextForm h -> h

-- | Analyses a change. The trees and units are the two sides as the replay reads them, so a unit is
-- tagged by its index in its list. The assertions are resolved to tags first: one applies when every
-- unit it names is found on the side it names it for, is skipped silently when one is not there,
-- since most assertions concern other changes, and is reported when its address matches several
-- units that its path and name do not tell apart, or when it contradicts an earlier assertion,
-- earlier meaning the smaller file digest. ref:DEC-lineage-assertions
analyse :: Params -> [(FilePath, Piece)] -> [(FilePath, Piece)] -> [Unit] -> [Unit] -> Analysis
analyse params oldTrees newTrees olds news = Analysis decisions applied infosOld infosNew result
  where
    (rawsOld, rawsNew) = greenSidesWith True oldTrees newTrees olds news
    (forestOld, forestNew) = fromPieces rawsOld rawsNew
    infosOf pieces = [UnitInfo tag (T.pack path) kind name addr | (path, piece) <- pieces, (tag, kind, name, addr) <- pieceUnits piece, tag >= 0]
    infosOld = sortOn unitTag (infosOf rawsOld)
    infosNew = sortOn unitTag (infosOf rawsNew)
    oldByTag = IntMap.fromList [(unitTag u, u) | u <- infosOld]
    newByTag = IntMap.fromList [(unitTag u, u) | u <- infosNew]
    applied = resolveAll infosOld infosNew (sortOn fst (paramAssertions params))
    pins = pinsOf [(i, a) | Applied i a (Right ()) <- applied] infosOld infosNew
    result = matchForestsPinned (paramThresholds params) (paramNames params) pins forestOld forestNew
    margin = case paramThresholds params of Thresholds t _ -> t
    scoreText s = T.pack (printf "%.2f" s)
    both = Map.fromList [(i, referenced infosOld infosNew a) | Applied i a (Right ()) <- applied]
    causes oldTags newTags = [i | (i, (os, ns)) <- Map.toList both, any (`elem` os) oldTags || any (`elem` ns) newTags]
    infoO t = IntMap.lookup t oldByTag
    infoN t = IntMap.lookup t newByTag
    named = Map.fromList [((namedFrom n, namedTo n), n) | n <- resNamed result]
    decisionOf kind os ns evidence refactor trivial =
      let key = T.intercalate "\0" (T.pack (show kind) : [unitPlace u <> "\1" <> unitNameOf u <> "\1" <> T.pack (show (unitAddress u)) | u <- os ++ ns])
       in Decision
            { decisionId = T.take 8 (T.pack (blake3Hex (TE.encodeUtf8 key)))
            , decisionKind = kind
            , decisionOld = os
            , decisionNew = ns
            , decisionEvidence = evidence
            , decisionRefactor = refactor
            , decisionAsserted = causes (map unitTag os) (map unitTag ns)
            , decisionTrivial = trivial
            }
    decider pair = Map.lookup pair (resDeciders result)
    deciderText d = case d of
      ByAssertion -> "decided by an assertion"
      ByIdentity -> "identical semantic form"
      ByNodes -> "decided by the node mapping"
      ByNormalForm steps -> "decided under the normal form: " <> signatureOf steps
    continuedDecisions =
      [ decisionOf Continued [o] [n] evidence refactor trivial
      | (a, b) <- resContinued result
      , Just o <- [infoO a]
      , Just n <- [infoN b]
      , let how = decider (a, b)
      , let steps = maybe [] namedSteps (Map.lookup (a, b) named)
      , let refactor = maybe "" namedName (Map.lookup (a, b) named)
      , let same = unitPlace o == unitPlace n && unitNameOf o == unitNameOf n
      , let trivial = same && T.null refactor && (how == Just ByIdentity || unitKindOf o == "file")
      , let evidence =
              [ maybe "" deciderText how <> maybe "" (\s -> ", score " <> scoreText s) (Map.lookup (a, b) (resScores result))
              , "address " <> shortAddress o <> " -> " <> shortAddress n
              ]
                ++ [ "refactor: " <> refactor <> (if null steps then "" else " (" <> signatureOf steps <> ")") | not (T.null refactor)]
      ]
    endedDecisions = [decisionOf Gone [o] [] ["no new unit was chosen: none scored at least " <> scoreText margin <> " against it, or the best was taken or asserted away"] "" False | a <- resEnded result, Just o <- [infoO a]]
    freshDecisions = [decisionOf Fresh [] [n] ["no old unit was chosen: none scored at least " <> scoreText margin <> " against it, or the best was taken or asserted away"] "" False | b <- resNew result, Just n <- [infoN b]]
    ambiguousDecisions =
      [ decisionOf Ambiguous [o] ns ["candidates within the margin of each other, so none is chosen: " <> T.intercalate "; " [unitLabel n <> candidateScore a (unitTag n) | n <- ns]] "" False
      | (a, bs) <- resAmbiguous result
      , Just o <- [infoO a]
      , let ns = mapMaybe infoN bs
      ]
    candidateScore a b = maybe "" (\s -> " (score " <> scoreText s <> ")") (Map.lookup (a, b) (resScores result))
    edgeDecisions =
      [ decisionOf Descended [o] [n] ((if asserted then "asserted: " else "derived: ") <> label : ["address " <> shortAddress o <> " -> " <> shortAddress n]) label False
      | (asserted, e) <- [(False, e') | e' <- resEdges result] ++ [(True, e') | e' <- resPinnedEdges result]
      , Just o <- [infoO (namedFrom e)]
      , Just n <- [infoN (namedTo e)]
      , let label = namedName e
      ]
    decisions = sortOn (\d -> (decisionKind d, map unitLabel (decisionOld d ++ decisionNew d), decisionId d)) (continuedDecisions ++ endedDecisions ++ freshDecisions ++ ambiguousDecisions ++ edgeDecisions)

-- The tags an assertion names, on the old side and the new side, with those that resolve.
referenced :: [UnitInfo] -> [UnitInfo] -> Assertion -> ([Int], [Int])
referenced os ns a = (mapMaybe (single os) (assertFrom a), mapMaybe (single ns) (assertTo a))
  where
    single side r = case candidates side r of
      [u] -> Just (unitTag u)
      _ -> Nothing

-- The units of a side that a reference could mean: those with its address, narrowed by its path and
-- name when several have it.
candidates :: [UnitInfo] -> UnitRef -> [UnitInfo]
candidates side r = case [u | u <- side, unitAddress u == refAddress r] of
  [u] -> [u]
  many ->
    let narrowed = [u | u <- many, T.null (refPath r) || unitPlace u == refPath r, T.null (refName r) || unitNameOf u == refName r]
     in narrowed

-- Resolves every assertion against a change, in order, and rejects one that contradicts an earlier
-- assertion that applied.
resolveAll :: [UnitInfo] -> [UnitInfo] -> [(Text, Assertion)] -> [Applied]
resolveAll os ns = go Map.empty Map.empty Set.empty Set.empty Map.empty Map.empty
  where
    go _ _ _ _ _ _ [] = []
    go joinedOld joinedNew endedOld freshNew pairs parted ((i, a) : rest) =
      case check of
        Nothing -> Applied i a (Right ()) : go joinedOld' joinedNew' endedOld' freshNew' pairs' parted' rest
        Just Nothing -> Applied i a (Left "does not apply to this change") : go joinedOld joinedNew endedOld freshNew pairs parted rest
        Just (Just why) -> Applied i a (Left why) : go joinedOld joinedNew endedOld freshNew pairs parted rest
      where
        froms = map (candidates os) (assertFrom a)
        tos = map (candidates ns) (assertTo a)
        missing = any null froms || any null tos
        several = any ((> 1) . length) (froms ++ tos)
        fromTags = [unitTag u | [u] <- froms]
        toTags = [unitTag u | [u] <- tos]
        joinsOld = case assertKind a of
          Continues -> fromTags
          Merge -> take 1 fromTags
          _ -> []
        joinsNew = case assertKind a of
          Continues -> toTags
          Merge -> toTags
          _ -> []
        endsOld = case assertKind a of
          Ended -> fromTags
          Split -> fromTags
          Merge -> drop 1 fromTags
          _ -> []
        freshes = case assertKind a of
          New -> toTags
          Split -> toTags
          _ -> []
        joinPairs = case assertKind a of
          Continues -> zip fromTags toTags
          Merge -> zip (take 1 fromTags) toTags
          _ -> []
        apartPairs = case assertKind a of
          Distinct -> zip fromTags toTags
          _ -> []
        clash =
          [ "contradicts " <> T.take 12 other | p <- joinPairs, Just other <- [Map.lookup p parted]]
            ++ [ "contradicts " <> T.take 12 other | p <- apartPairs, Just other <- [Map.lookup p pairs]]
            ++ [ "contradicts " <> T.take 12 other
          | t <- joinsOld
          , Just other <- [Map.lookup t joinedOld]
          ]
            ++ [ "contradicts " <> T.take 12 other | t <- joinsNew, Just other <- [Map.lookup t joinedNew]]
            ++ [ "contradicts an assertion that the unit ended" | t <- joinsOld, Set.member t endedOld]
            ++ [ "contradicts an assertion that the unit is new" | t <- joinsNew, Set.member t freshNew]
            ++ [ "contradicts an assertion that the unit continues" | t <- endsOld, Map.member t joinedOld]
            ++ [ "contradicts an assertion that the unit continues" | t <- freshes, Map.member t joinedNew]
        check
          | missing = Just Nothing
          | several = Just (Just "its address matches several units that its path and name do not tell apart")
          | (why : _) <- clash = Just (Just why)
          | otherwise = Nothing
        joinedOld' = foldr (\t -> Map.insert t i) joinedOld joinsOld
        joinedNew' = foldr (\t -> Map.insert t i) joinedNew joinsNew
        endedOld' = foldr Set.insert endedOld endsOld
        freshNew' = foldr Set.insert freshNew freshes
        pairs' = foldr (\p -> Map.insert p i) pairs joinPairs
        parted' = foldr (\p -> Map.insert p i) parted apartPairs

-- The matcher's pins for the assertions that applied.
pinsOf :: [(Text, Assertion)] -> [UnitInfo] -> [UnitInfo] -> Pins
pinsOf applied os ns = foldl add noPins (map snd applied)
  where
    tagsOf side refs = [unitTag u | r <- refs, [u] <- [candidates side r]]
    add p a =
      let from = tagsOf os (assertFrom a)
          to = tagsOf ns (assertTo a)
       in case assertKind a of
            Continues -> p {pinJoin = pinJoin p ++ zip from to}
            Distinct -> p {pinApart = pinApart p ++ zip from to}
            New -> p {pinNew = pinNew p ++ to}
            Ended -> p {pinEnded = pinEnded p ++ from}
            Derives -> p {pinEdges = pinEdges p ++ [(f, t, "Derived") | f <- from, t <- to]}
            Split -> p {pinEnded = pinEnded p ++ from, pinNew = pinNew p ++ to, pinEdges = pinEdges p ++ [(f, t, "Split") | f <- from, t <- to]}
            Merge -> case from of
              (survivor : others) -> p {pinJoin = pinJoin p ++ [(survivor, t) | t <- take 1 to], pinEnded = pinEnded p ++ others, pinEdges = pinEdges p ++ [(f, t, "Merge") | f <- others, t <- to]}
              [] -> p

-- | What a person can say about a decision, to reverse or settle it: the unit continues as another
-- one, it is new, it ended, it is distinct from the unit it is paired with or from a named one, or
-- it derives from another.
data Verb
  = SayContinues Text
  | SayNew
  | SayEnded
  | SayDistinct (Maybe Text)
  | SayDerives Text
  deriving (Eq, Show)

-- | The decision with an id, which may be abbreviated to four characters when no other starts with
-- them.
findDecision :: Analysis -> Text -> Either Text Decision
findDecision analysis prefix = case [d | d <- analysisDecisions analysis, prefix `T.isPrefixOf` decisionId d] of
  [d] | T.length prefix >= 4 -> Right d
  [] -> Left ("no decision " <> prefix <> " in this change")
  _ | T.length prefix < 4 -> Left "a decision id is at least four characters"
  ds -> Left (prefix <> " starts " <> T.pack (show (length ds)) <> " decisions: " <> T.intercalate ", " (map decisionId ds))

-- | The unit a reference names on a side: an address of at least six hexadecimal digits or its
-- prefix, a name, or a path and a name joined by a colon. An error when it names none or several.
resolveUnit :: [UnitInfo] -> Text -> Either Text UnitInfo
resolveUnit side wanted = case nub (byAddress ++ byName ++ byPlace) of
  [u] -> Right u
  [] -> Left ("no unit " <> wanted <> " on that side of the change")
  us -> case nub [unitAddress u | u <- us] of
    [_] -> Left (wanted <> " names " <> T.pack (show (length us)) <> " units of one form; give path:name: " <> T.intercalate ", " (map unitLabel us))
    _ -> Left (wanted <> " names " <> T.pack (show (length us)) <> " units: " <> T.intercalate ", " [unitLabel u <> " [" <> shortAddress u <> "]" | u <- us])
  where
    byAddress = [u | T.length wanted >= 6, T.all isHexDigit wanted, u <- side, wanted `T.isPrefixOf` addressDigest (unitAddress u)]
    byName = [u | u <- side, unitNameOf u == wanted]
    byPlace = [u | u <- side, unitPlace u <> ":" <> unitNameOf u == wanted]

unitRef :: UnitInfo -> UnitRef
unitRef u = UnitRef (unitAddress u) (unitPlace u) (unitNameOf u)

-- | The assertion that does what a person said about a decision, or why it cannot. The decision
-- gives the unit the verb is about, and the reference names the other.
assertionFor :: Analysis -> Decision -> Verb -> Text -> Either Text Assertion
assertionFor analysis d verb note = case verb of
  SayContinues other -> do
    pair other >>= \(from, to) -> Right (Assertion Continues [unitRef from] [unitRef to] note)
  SayNew -> do
    n <- oneNew
    Right (Assertion New [] [unitRef n] note)
  SayEnded -> do
    o <- oneOld
    Right (Assertion Ended [unitRef o] [] note)
  SayDistinct Nothing -> do
    o <- oneOld
    n <- oneNew
    Right (Assertion Distinct [unitRef o] [unitRef n] note)
  SayDistinct (Just other) -> pair other >>= \(from, to) -> Right (Assertion Distinct [unitRef from] [unitRef to] note)
  SayDerives other -> pair other >>= \(from, to) -> Right (Assertion Derives [unitRef from] [unitRef to] note)
  where
    oneOld = case decisionOld d of
      [o] -> Right o
      [] -> Left "this decision is about a new unit, which has no old side"
      _ -> Left "this decision has several old units; name the pair with continues or distinct <unit>"
    oneNew = case decisionNew d of
      [n] -> Right n
      [] -> Left "this decision is about an ended unit, which has no new side"
      _ -> Left "this decision has several candidates; settle it with continues <unit>"
    -- The decision's unit and the one the person named, which stands on the other side.
    pair other = case (decisionOld d, decisionNew d) of
      ([o], _) | decisionKind d /= Fresh -> (\n -> (o, n)) <$> resolveUnit (analysisNew analysis) other
      ([], [n]) -> (\o -> (o, n)) <$> resolveUnit (analysisOld analysis) other
      _ -> Left "this decision has no single unit to say it about"

-- | The assertion that a unit moved, or was renamed with its body changed: the old unit continues
-- as the new one, whatever the matcher scored.
moveAssertion :: Analysis -> Text -> Text -> Text -> Either Text Assertion
moveAssertion analysis from to note = do
  o <- resolveUnit (analysisOld analysis) from
  n <- resolveUnit (analysisNew analysis) to
  Right (Assertion Continues [unitRef o] [unitRef n] note)

-- | The assertion that the old unit ended and the new units came from it.
splitAssertion :: Analysis -> Text -> [Text] -> Text -> Either Text Assertion
splitAssertion analysis from tos note = do
  o <- resolveUnit (analysisOld analysis) from
  ns <- mapM (resolveUnit (analysisNew analysis)) tos
  if null ns then Left "a split names at least one new unit" else Right (Assertion Split [unitRef o] (map unitRef ns) note)

-- | The assertion that the old units became one: the first continues as the new unit, and the rest
-- end into it.
mergeAssertion :: Analysis -> [Text] -> Text -> Text -> Either Text Assertion
mergeAssertion analysis froms to note = do
  os <- mapM (resolveUnit (analysisOld analysis)) froms
  n <- resolveUnit (analysisNew analysis) to
  if null os then Left "a merge names at least one old unit" else Right (Assertion Merge (map unitRef os) [unitRef n] note)

-- | A change as the command line names it: the working tree against the last commit, one commit
-- against its parent, or two revisions against each other.
data Spec = Worktree | Revision Text | Range Text Text
  deriving (Eq, Show)

-- | A revision argument: a range @a..b@, or a revision, or @--worktree@.
parseSpec :: String -> Maybe Spec
parseSpec s = case T.breakOn ".." (T.pack s) of
  ("--worktree", "") -> Just Worktree
  (a, rest) | not (T.null rest), not (T.null a), b <- T.drop 2 rest, not (T.null b) -> Just (Range a b)
  _ | null s || "-" `isPrefixOf` s -> Nothing
  _ -> Just (Revision (T.pack s))

-- | A spec as a person reads it.
specLabel :: Spec -> Text
specLabel s = case s of
  Worktree -> "the working tree against HEAD"
  Revision r -> r <> "^.." <> r
  Range a b -> a <> ".." <> b

-- | The lineage commands: list the decisions of a change, say something about one, withdraw an
-- assertion, and the author's own verbs for the common assertions.
data LineageCommand
  = LineageList Spec Bool
  | LineageSet Spec Text Verb Text
  | LineageUnset Spec Text
  | LineageMove Spec Text Text Text
  | LineageSplit Spec Text [Text] Text
  | LineageMerge Spec [Text] Text Text
  deriving (Eq, Show)

-- | Reads the arguments after @lineage@, @move@, @split@ or @merge@. The change is given with
-- @--in SPEC@, or as @--worktree@, and is the working tree by default; @--note TEXT@ records why.
-- The first word says which command it is.
parseLineage :: [String] -> Maybe LineageCommand
parseLineage args = case args of
  ("lineage" : "set" : rest) -> do
    (spec, note, _, positional) <- options rest
    case positional of
      [i, "continues", u] -> Just (LineageSet spec (T.pack i) (SayContinues (T.pack u)) note)
      [i, "new"] -> Just (LineageSet spec (T.pack i) SayNew note)
      [i, "ended"] -> Just (LineageSet spec (T.pack i) SayEnded note)
      [i, "distinct"] -> Just (LineageSet spec (T.pack i) (SayDistinct Nothing) note)
      [i, "distinct", u] -> Just (LineageSet spec (T.pack i) (SayDistinct (Just (T.pack u))) note)
      [i, "derives", u] -> Just (LineageSet spec (T.pack i) (SayDerives (T.pack u)) note)
      _ -> Nothing
  ("lineage" : "unset" : rest) -> do
    (spec, _, _, positional) <- options rest
    case positional of
      [i] -> Just (LineageUnset spec (T.pack i))
      _ -> Nothing
  ("lineage" : rest) -> do
    (spec, _, everything, positional) <- options rest
    case positional of
      [] -> Just (LineageList spec everything)
      [r] | Just s <- parseSpec r, spec == Worktree -> Just (LineageList s everything)
      _ -> Nothing
  ("move" : rest) -> do
    (spec, note, _, positional) <- options rest
    case positional of
      [a, b] -> Just (LineageMove spec (T.pack a) (T.pack b) note)
      _ -> Nothing
  ("split" : rest) -> do
    (spec, note, _, positional) <- options rest
    case positional of
      (a : b : bs) -> Just (LineageSplit spec (T.pack a) (map T.pack (b : bs)) note)
      _ -> Nothing
  ("merge" : rest) -> do
    (spec, note, _, positional) <- options rest
    case break (== "into") positional of
      (as@(_ : _), ["into", c]) -> Just (LineageMerge spec (map T.pack as) (T.pack c) note)
      _ -> Nothing
  _ -> Nothing
  where
    options = go Worktree "" False []
    go spec note everything acc rest = case rest of
      [] -> Just (spec, note, everything, reverse acc)
      ("--in" : v : more) -> parseSpec v >>= \s -> go s note everything acc more
      ("--worktree" : more) -> go Worktree note everything acc more
      ("--note" : v : more) -> go spec (T.pack v) everything acc more
      ("--all" : more) -> go spec note True acc more
      (x : more)
        | "--" `isPrefixOf` x -> Nothing
        | otherwise -> go spec note everything (x : acc) more

-- | Renders an analysis for a person: the decisions, each with its id and evidence, the assertions
-- in effect with the id that withdraws each, and what was ignored. A continuation of a unit that
-- did not change is counted and left out unless everything is asked for.
renderAnalysis :: Text -> Bool -> Analysis -> Text
renderAnalysis heading everything analysis =
  T.unlines
    ( [heading <> ": " <> T.pack (show (length (analysisOld analysis))) <> " old units, " <> T.pack (show (length (analysisNew analysis))) <> " new units, " <> T.pack (show (length hidden)) <> " unchanged" <> (if everything || null hidden then "" else " (listed with --all)")]
        ++ [""]
        ++ (if null shown then ["no decisions to review"] else concatMap (T.lines . renderDecision) shown)
        ++ (if null applied then [] else "" : "assertions in effect (canon lineage unset <id> withdraws one):" : concatMap renderApplied applied)
        ++ (if null skipped then [] else "" : "assertions that do not apply to this change:" : concatMap renderApplied skipped)
    )
  where
    (hidden, shown) = (if everything then ([], analysisDecisions analysis) else (filter decisionTrivial ds, filter (not . decisionTrivial) ds))
    ds = analysisDecisions analysis
    applied = [a | a <- analysisAssertions analysis, appliedState a == Right ()]
    skipped = [a | a <- analysisAssertions analysis, appliedState a /= Right (), reportable a]
    reportable a = case appliedState a of
      Left why -> why /= "does not apply to this change"
      Right () -> False
    renderApplied a =
      [ "  " <> T.take 12 (appliedId a) <> "  " <> kindWord (assertKind (appliedAssertion a)) <> "  " <> T.intercalate ", " (map refLabel (assertFrom (appliedAssertion a))) <> arrow (appliedAssertion a) <> T.intercalate ", " (map refLabel (assertTo (appliedAssertion a)))
      ]
        ++ either (\why -> ["      ignored: " <> why]) (const []) (appliedState a)
        ++ ["      note: " <> assertNote (appliedAssertion a) | not (T.null (assertNote (appliedAssertion a)))]
    arrow a = if null (assertFrom a) || null (assertTo a) then "" else " -> "
    refLabel r = if T.null (refPath r) && T.null (refName r) then T.take 8 (addressDigest (refAddress r)) else refPath r <> ": " <> refName r

-- | One decision: its id, kind and units on a line, then its evidence and its assertions.
renderDecision :: Decision -> Text
renderDecision d =
  T.unlines
    ( [decisionId d <> "  " <> kindName (decisionKind d) <> "  " <> units]
        ++ ["    " <> e | e <- decisionEvidence d, not (T.null e)]
        ++ ["    asserted by " <> T.intercalate ", " (map (T.take 12) (decisionAsserted d)) | not (null (decisionAsserted d))]
    )
  where
    kindName k = case k of
      Continued -> "continued"
      Gone -> "ended"
      Fresh -> "new"
      Ambiguous -> "ambiguous"
      Descended -> "descends"
    units = case decisionKind d of
      Continued -> one (decisionOld d) <> " -> " <> one (decisionNew d)
      Descended -> one (decisionOld d) <> " -> " <> one (decisionNew d)
      Gone -> one (decisionOld d)
      Fresh -> one (decisionNew d)
      Ambiguous -> one (decisionOld d) <> " -> ? " <> T.intercalate " | " (map unitLabel (decisionNew d))
    one = T.intercalate ", " . map unitLabel

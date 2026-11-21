-- | A person must be able to reverse any decision the matcher makes about a change, and have it
-- stay reversed: by a command, which writes an assertion file, or by editing or deleting that file.
-- The matcher honours the assertions before it derives, derives the rest around them, and stays
-- deterministic with them present. ref:DEC-lineage-assertions
module Canon.LineageTest (tests) where

import Canon.Lineage
import Canon.Lineage.Registry
import Canon.Antlr4.Interpret (readSourceFile)
import Canon.Config (Config (..))
import Canon.IR.Build (Built (..))
import Canon.IR.Edn (printIr)
import Canon.IR.Green (Encoding (..))
import Canon.IR.Load (greenOfText)
import Canon.Match.Replay (rawOfUnits)
import Canon.Match.Tree (Address (..), branchRaw, maskOwnNames, rawOfGreen, rawUnits)
import Canon.Profile (profileForPath)
import Canon.Project (Project (..), loadProject, projectInterpreters)
import Canon.Match (Decider (..), Result (..), Thresholds (..), defaultThresholds)
import Canon.Replay.Match (Unit (..))
import Control.Monad (void)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hedgehog (Property, assert, evalIO, failure, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (createDirectoryIfMissing, doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "lineage"
    [ testProperty "the matcher derives a rename, and every decision has a stable id and evidence" prop_derived
    , testProperty "asserting two units distinct reverses a continuation" prop_reverse
    , testProperty "asserting a continuation forces one the matcher refused" prop_force
    , testProperty "asserting a unit new or ended reverses a continuation from either side" prop_newEnded
    , testProperty "a distinct pair is never joined, and the rest is derived around it" prop_around
    , testProperty "a split ends the old unit and links the new ones" prop_split
    , testProperty "a merge continues the first unit and ends the rest into the new one" prop_merge
    , testProperty "an ambiguous decision is settled by naming the unit it continues as" prop_settle
    , testProperty "a decision id does not change when the decision is reversed" prop_stableIds
    , testProperty "an assertion file reads back what was written, and is named by its digest" prop_roundTrip
    , testProperty "a hand-edited file is read, and a broken one is reported without breaking the rest" prop_handEdit
    , testProperty "deleting an assertion file, or unsetting it, restores the derived answer" prop_delete
    , testProperty "the result is deterministic with assertions present, whatever order they arrive in" prop_deterministic
    , testProperty "contradictory assertions are reported and the earlier one wins" prop_conflict
    , testProperty "the author's refactor names are written, sorted and read back" prop_names
    , testProperty "a parsed unit is named by the semantic hash canon spit prints, a text unit by a differently tagged address" prop_addresses
    , testProperty "the commands parse" prop_parse
    ]

thresholds :: Thresholds
thresholds = defaultThresholds

body :: [Text] -> Text
body = T.unlines

fn :: FilePath -> Text -> [Text] -> Int -> Unit
fn path name ls from = Unit path "function" name [] (body ls) (from, from + length ls - 1)

render :: [Text]
render =
  [ "render r = header <> body"
  , "  where"
  , "    header = T.toUpper (title r) <> \"\\n\""
  , "    body = T.unlines (map line (rows r))"
  ]

other :: [Text]
other = ["other x = x + 1"]

-- A rename with the body untouched: the matcher continues render as draw.
renameOld, renameNew :: [Unit]
renameOld = [fn "a.hs" "render" render 1, fn "a.hs" "other" other 10]
renameNew = [fn "a.hs" "draw" (map (T.replace "render" "draw") render) 1, fn "a.hs" "other" other 10]

analyseWith :: [(Text, Assertion)] -> [Unit] -> [Unit] -> Analysis
analyseWith assertions = analyse (Params thresholds Map.empty assertions) [] []

derivedOnly :: [Unit] -> [Unit] -> Analysis
derivedOnly = analyseWith []

-- The continuations, the units that ended and the units that are new, by name.
view :: Analysis -> ([(Text, Text)], [Text], [Text])
view a =
  ( sort [(unitNameOf o, unitNameOf n) | d <- ds, decisionKind d == Continued, [o] <- [decisionOld d], [n] <- [decisionNew d]]
  , sort [unitNameOf o | d <- ds, decisionKind d == Gone, o <- decisionOld d]
  , sort [unitNameOf n | d <- ds, decisionKind d == Fresh, n <- decisionNew d]
  )
  where
    ds = analysisDecisions a

-- The reference an assertion uses for the unit of a name on a side of an analysis.
unitOf :: [UnitInfo] -> Text -> UnitRef
unitOf side name = case [u | u <- side, unitNameOf u == name] of
  (u : _) -> UnitRef (unitAddress u) (unitPlace u) (unitNameOf u)
  [] -> error ("no unit " ++ T.unpack name)

oldRef, newRef :: Analysis -> Text -> UnitRef
oldRef a = unitOf (analysisOld a)
newRef a = unitOf (analysisNew a)

assertion :: AssertKind -> [UnitRef] -> [UnitRef] -> Assertion
assertion kind from to = Assertion kind from to ""

edgesOf :: Analysis -> [(Text, Text, Text)]
edgesOf a = sort [(unitNameOf o, unitNameOf n, decisionRefactor d) | d <- analysisDecisions a, decisionKind d == Descended, [o] <- [decisionOld d], [n] <- [decisionNew d]]

prop_derived :: Property
prop_derived = withTests 1 $ property $ do
  let a = derivedOnly renameOld renameNew
  view a === ([("other", "other"), ("render", "draw")], [], [])
  let d = first [d' | d' <- analysisDecisions a, decisionKind d' == Continued, map unitNameOf (decisionOld d') == ["render"]]
  T.length (decisionId d) === 8
  assert (not (null (decisionEvidence d)))
  decisionRefactor d === "Rename Function"
  -- The unchanged unit is trivial and is left out of a listing; the rename is not.
  [decisionTrivial x | x <- analysisDecisions a, map unitNameOf (decisionOld x) == ["other"]] === [True]
  decisionTrivial d === False
  Map.lookup (0, 0) (resDeciders (analysisResult a)) === Just ByIdentity

prop_reverse :: Property
prop_reverse = withTests 1 $ property $ do
  let base = derivedOnly renameOld renameNew
      a = analyseWith [("aaaaaa", assertion Distinct [oldRef base "render"] [newRef base "draw"])] renameOld renameNew
  view a === ([("other", "other")], ["render"], ["draw"])
  -- The assertion is in effect, and the decisions it changed say so.
  [appliedState x | x <- analysisAssertions a] === [Right ()]
  assert (all (\d -> decisionAsserted d == ["aaaaaa"]) [d | d <- analysisDecisions a, decisionKind d `elem` [Gone, Fresh]])

prop_force :: Property
prop_force = withTests 1 $ property $ do
  let old = [fn "a.hs" "alpha" ["alpha x = x + 1 + 2 + 3"] 1]
      new = [fn "a.hs" "beta" ["beta s = concat (map show s) ++ \"unrelated\""] 1]
      base = derivedOnly old new
      a = analyseWith [("bbbbbb", assertion Continues [oldRef base "alpha"] [newRef base "beta"])] old new
  view base === ([], ["alpha"], ["beta"])
  view a === ([("alpha", "beta")], [], [])
  Map.lookup (0, 0) (resDeciders (analysisResult a)) === Just ByAssertion

prop_newEnded :: Property
prop_newEnded = withTests 1 $ property $ do
  let base = derivedOnly renameOld renameNew
      viaNew = analyseWith [("cccccc", assertion New [] [newRef base "draw"])] renameOld renameNew
      viaEnded = analyseWith [("dddddd", assertion Ended [oldRef base "render"] [])] renameOld renameNew
  view viaNew === ([("other", "other")], ["render"], ["draw"])
  view viaEnded === ([("other", "other")], ["render"], ["draw"])

prop_around :: Property
prop_around = withTests 1 $ property $ do
  -- Two copies of one body are both candidates for the old unit; forbidding the pair with the first
  -- leaves the second to continue it, derived around the assertion.
  let old = [fn "a.hs" "f" ["f x = alpha x beta gamma delta epsilon"] 1]
      new = [fn "a.hs" "g" ["g x = alpha x beta gamma delta epsilon"] 1, fn "b.hs" "h" ["h x = alpha x beta gamma delta epsilon"] 1]
      base = derivedOnly old new
  assert (not (null [d | d <- analysisDecisions base, decisionKind d == Ambiguous]))
  let a = analyseWith [("eeeeee", assertion Distinct [oldRef base "f"] [newRef base "g"])] old new
  view a === ([("f", "h")], [], ["g"])
  let b = analyseWith [("eeeeee", assertion Distinct [oldRef base "f"] [newRef base "g"]), ("ffffff", assertion Distinct [oldRef base "f"] [newRef base "h"])] old new
  view b === ([], ["f"], ["g", "h"])

prop_split :: Property
prop_split = withTests 1 $ property $ do
  let old = [fn "a.hs" "parse" ["parse s = header s ++ rest s where header = take 4 ; rest = drop 4"] 1]
      new = [fn "a.hs" "parseHeader" ["parseHeader s = take 4 s"] 1, fn "a.hs" "parseBody" ["parseBody s = drop 4 s"] 3]
      base = derivedOnly old new
      a = analyseWith [("111111", Assertion Split [oldRef base "parse"] [newRef base "parseHeader", newRef base "parseBody"] "parse split in two")] old new
  view a === ([], ["parse"], ["parseBody", "parseHeader"])
  edgesOf a === [("parse", "parseBody", "Split"), ("parse", "parseHeader", "Split")]

prop_merge :: Property
prop_merge = withTests 1 $ property $ do
  let old = [fn "a.hs" "left" ["left x = x * 2 + 1"] 1, fn "a.hs" "right" ["right y = y - 7 `div` 3"] 3]
      new = [fn "a.hs" "both" ["both z = z * 2 + 1 - 7 `div` 3"] 1]
      base = derivedOnly old new
      a = analyseWith [("222222", assertion Merge [oldRef base "left", oldRef base "right"] [newRef base "both"])] old new
  view a === ([("left", "both")], ["right"], [])
  edgesOf a === [("right", "both", "Merge")]

prop_settle :: Property
prop_settle = withTests 1 $ property $ do
  let old = [fn "a.hs" "f" ["f = alpha beta gamma delta epsilon zeta eta theta"] 1]
      new = [fn "b.hs" "g" ["g = alpha beta gamma delta"] 1, fn "c.hs" "h" ["h = epsilon zeta eta theta"] 1]
      base = analyse (Params (Thresholds 0.3 0.05) Map.empty []) [] [] old new
      ambiguous = [d | d <- analysisDecisions base, decisionKind d == Ambiguous]
  length ambiguous === 1
  -- The evidence lists the candidates with their scores.
  assert (any ("score" `T.isInfixOf`) (concatMap decisionEvidence ambiguous))
  case assertionFor base (first ambiguous) (SayContinues "h") "the header went with the footer" of
    Left err -> fail (T.unpack err)
    Right made -> do
      let a = analyse (Params (Thresholds 0.3 0.05) Map.empty [("333333", made)]) [] [] old new
      view a === ([("f", "h")], [], ["g"])
  -- Naming a unit that is not a candidate, or none, is an error rather than a guess.
  assert (either (const True) (const False) (assertionFor base (first ambiguous) (SayContinues "nowhere") ""))
  assert (either (const True) (const False) (assertionFor base (first ambiguous) SayNew ""))

prop_stableIds :: Property
prop_stableIds = withTests 1 $ property $ do
  let base = derivedOnly renameOld renameNew
      continued = first [d | d <- analysisDecisions base, decisionKind d == Continued, map unitNameOf (decisionOld d) == ["render"]]
      forced = analyseWith [("444444", assertion Continues [oldRef base "render"] [newRef base "draw"])] renameOld renameNew
      again = first [d | d <- analysisDecisions forced, decisionKind d == Continued, map unitNameOf (decisionOld d) == ["render"]]
  decisionId again === decisionId continued
  decisionAsserted again === ["444444"]
  Map.lookup (0, 0) (resDeciders (analysisResult forced)) === Just ByAssertion
  -- The verbs turn a decision into the assertion that reverses it.
  case assertionFor base continued (SayDistinct Nothing) "" of
    Right made -> made === assertion Distinct [oldRef base "render"] [newRef base "draw"]
    Left err -> fail (T.unpack err)
  case assertionFor base continued SayNew "" of
    Right made -> made === assertion New [] [newRef base "draw"]
    Left err -> fail (T.unpack err)
  case findDecision base (T.take 5 (decisionId continued)) of
    Right d -> decisionId d === decisionId continued
    Left err -> fail (T.unpack err)
  assert (either (const True) (const False) (findDecision base "ab"))

prop_roundTrip :: Property
prop_roundTrip = withTests 50 $ property $ do
  kind <- forAll (Gen.element [minBound .. maxBound])
  names <- forAll (Gen.list (Range.singleton 2) (Gen.text (Range.singleton 6) Gen.alphaNum))
  textual <- forAll Gen.bool
  let unit n = UnitRef ((if textual then TextForm else Semantic) (T.replicate 64 "a")) "src/x y.hs" n
      refs = map unit names
      made = case kind of
        New -> Assertion kind [] (take 1 refs) "a note \"quoted\""
        Ended -> Assertion kind (take 1 refs) [] ""
        Split -> Assertion kind (take 1 refs) refs ""
        Merge -> Assertion kind refs (take 1 refs) "merged"
        _ -> Assertion kind (take 1 refs) (drop 1 refs) ""
  parseAssertion (renderAssertion made) === Right made
  T.length (assertionHash made) === 64

prop_handEdit :: Property
prop_handEdit = withTests 1 $ property $ do
  let base = derivedOnly renameOld renameNew
      made = assertion Distinct [oldRef base "render"] [newRef base "draw"]
      text = renderAssertion made
  -- Changing the kind in the file, which is how a person would flip it, is a different assertion.
  parseAssertion (T.replace ":distinct" ":continues" text) === Right made {assertKind = Continues}
  -- Reflowing the file, adding a comment and dropping the hints still read.
  let digest r = case refAddress r of
        TextForm h -> h
        Semantic h -> h
      reflowed = "; reversed by hand\n{:kind :distinct :from [{:addr #canon/text-addr \"" <> digest (oldRef base "render") <> "\"}] :to [#canon/text-addr \"" <> digest (newRef base "draw") <> "\"]}"
  fmap assertKind (parseAssertion reflowed) === Right Distinct
  -- A file that is not an assertion says why.
  assert (either (T.isInfixOf "unknown kind") (const False) (parseAssertion "{:kind :explode}"))
  assert (either (T.isInfixOf "takes one") (const False) (parseAssertion "{:kind :continues}"))
  assert (either (const True) (const False) (parseAssertion "[1 2"))
  dir <- evalIO (scratch "hand-edit")
  -- Two good files and a broken one: the broken one is reported and the others read.
  void (evalIO (writeAssertion dir made))
  void (evalIO (writeAssertion dir made {assertKind = Derives}))
  evalIO (TIO.writeFile (edgesDirectory dir </> "broken.edn") "{:kind")
  (found, broken) <- evalIO (readAssertions dir)
  sort (map (assertKind . snd) found) === sort [Distinct, Derives]
  map fst broken === ["broken.edn"]
  evalIO (removeDirectoryRecursive dir)

prop_delete :: Property
prop_delete = withTests 1 $ property $ do
  let base = derivedOnly renameOld renameNew
      made = assertion Distinct [oldRef base "render"] [newRef base "draw"]
  dir <- evalIO (scratch "delete")
  hash <- evalIO (writeAssertion dir made)
  let path = edgesDirectory dir </> T.unpack hash ++ ".edn"
  (before, _) <- evalIO (readAssertions dir)
  view (analyseWith before renameOld renameNew) === ([("other", "other")], ["render"], ["draw"])
  -- Deleting the file restores the derived answer.
  evalIO (removeFile path)
  (after, _) <- evalIO (readAssertions dir)
  view (analyseWith after renameOld renameNew) === view base
  -- So does unsetting by a prefix of its name, which refuses a prefix that is too short.
  void (evalIO (writeAssertion dir made))
  short <- evalIO (removeAssertions dir (T.take 3 hash))
  assert (either (const True) (const False) short)
  gone <- evalIO (removeAssertions dir (T.take 8 hash))
  gone === Right [hash]
  present <- evalIO (doesFileExist path)
  present === False
  nothing <- evalIO (removeAssertions dir "ffffffff")
  nothing === Right []
  evalIO (removeDirectoryRecursive dir)

prop_deterministic :: Property
prop_deterministic = withTests 10 $ property $ do
  let base = derivedOnly renameOld renameNew
      given =
        [ ("aaaaaa", assertion Distinct [oldRef base "render"] [newRef base "draw"])
        , ("bbbbbb", assertion New [] [newRef base "other"])
        , ("cccccc", assertion Derives [oldRef base "other"] [newRef base "draw"])
        ]
  shuffled <- forAll (Gen.shuffle given)
  shuffledUnits <- forAll (Gen.shuffle renameNew)
  let keyed a = [(decisionId d, decisionKind d, decisionAsserted d, decisionEvidence d) | d <- analysisDecisions a]
  keyed (analyseWith shuffled renameOld renameNew) === keyed (analyseWith given renameOld renameNew)
  keyed (analyseWith given renameOld renameNew) === keyed (analyseWith given renameOld renameNew)
  -- Tags are positions in the lists, so a shuffled list is a different change; the names it holds
  -- still come out the same.
  view (analyseWith given renameOld shuffledUnits) === view (analyseWith given renameOld renameNew)

prop_conflict :: Property
prop_conflict = withTests 1 $ property $ do
  let base = derivedOnly renameOld renameNew
      forceIt = assertion Continues [oldRef base "render"] [newRef base "draw"]
      forbid = assertion Distinct [oldRef base "render"] [newRef base "draw"]
      a = analyseWith [("111111", forceIt), ("222222", forbid)] renameOld renameNew
  [(appliedId x, either (const False) (const True) (appliedState x)) | x <- analysisAssertions a] === [("111111", True), ("222222", False)]
  view a === ([("other", "other"), ("render", "draw")], [], [])
  -- An assertion about units that are not in the change does not apply and is not an error.
  let stranger = Assertion Distinct [UnitRef (Semantic "00") "z.hs" "z"] [UnitRef (Semantic "11") "z.hs" "y"] ""
      b = analyseWith [("333333", stranger)] renameOld renameNew
  view b === view base
  [appliedState x | x <- analysisAssertions b] === [Left "does not apply to this change"]

prop_names :: Property
prop_names = withTests 1 $ property $ do
  dir <- evalIO (scratch "names")
  evalIO (writeRefactorName dir "inline\x00b7params" "Introduce helper with config")
  evalIO (writeRefactorName dir "cases" "Dispatch")
  evalIO (writeRefactorName dir "cases" "Dispatch on type")
  (names, problems) <- evalIO (readRefactorNames dir)
  problems === []
  Map.toList names === [("cases", "Dispatch on type"), ("inline\x00b7params", "Introduce helper with config")]
  text <- evalIO (TIO.readFile (refactorNamesPath dir))
  length (T.lines text) === 2
  evalIO (removeDirectoryRecursive dir)

prop_parse :: Property
prop_parse = withTests 1 $ property $ do
  parseLineage ["lineage"] === Just (LineageList Worktree False)
  parseLineage ["lineage", "--all"] === Just (LineageList Worktree True)
  parseLineage ["lineage", "HEAD~2..HEAD"] === Just (LineageList (Range "HEAD~2" "HEAD") False)
  parseLineage ["lineage", "abc123"] === Just (LineageList (Revision "abc123") False)
  parseLineage ["lineage", "--worktree"] === Just (LineageList Worktree False)
  parseLineage ["lineage", "set", "ab12cd34", "continues", "draw"] === Just (LineageSet Worktree "ab12cd34" (SayContinues "draw") "")
  parseLineage ["lineage", "set", "--in", "HEAD", "ab12", "new", "--note", "why"] === Just (LineageSet (Revision "HEAD") "ab12" SayNew "why")
  parseLineage ["lineage", "set", "ab12", "distinct", "x"] === Just (LineageSet Worktree "ab12" (SayDistinct (Just "x")) "")
  parseLineage ["lineage", "set", "ab12", "derives", "x"] === Just (LineageSet Worktree "ab12" (SayDerives "x") "")
  parseLineage ["lineage", "set", "ab12", "explode"] === Nothing
  parseLineage ["lineage", "unset", "abcdef"] === Just (LineageUnset Worktree "abcdef")
  parseLineage ["move", "a", "b"] === Just (LineageMove Worktree "a" "b" "")
  parseLineage ["split", "a", "b", "c"] === Just (LineageSplit Worktree "a" ["b", "c"] "")
  parseLineage ["split", "a"] === Nothing
  parseLineage ["merge", "a", "b", "into", "c"] === Just (LineageMerge Worktree ["a", "b"] "c" "")
  parseLineage ["merge", "a", "into"] === Nothing
  parseLineage ["lineage", "--bogus"] === Nothing
  mapMaybe parseSpec ["--worktree", "x..y", "x"] === [Worktree, Range "x" "y", Revision "x"]

-- A fresh directory under the system's temporary one, for a test that writes files.
scratch :: String -> IO FilePath
scratch name = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> ("canon-lineage-test-" ++ name)
  createDirectoryIfMissing True dir
  removeDirectoryRecursive dir
  createDirectoryIfMissing True dir
  pure dir

-- The first of a list a test has just checked is not empty.
first :: [a] -> a
first xs = case xs of
  (x : _) -> x
  [] -> error "a list the test expected to hold something is empty"

-- The address an assertion names for a parsed unit is the semantic hash the EDN view prints as that
-- unit's :sem, and a unit with no green tree has an address of the other kind, which is written
-- differently and never equal to a semantic one.
prop_addresses :: Property
prop_addresses = withTests 1 $ property $ do
  loaded <- evalIO (loadProject ".")
  project <- either (const failure) pure loaded
  interpreters <- evalIO (projectInterpreters project)
  let path = "src/Canon/Span.hs"
  source <- evalIO (readSourceFile path)
  (lang, profile) <- maybe failure pure (profileForPath (configLanguages (projectConfig project)) path)
  interpreter <- case Map.lookup lang interpreters of
    Just (Right i) -> pure i
    _ -> failure
  built <- either (const failure) pure (greenOfText interpreter lang profile path path source)
  let green = builtGreen built
      (raw, _) = rawOfGreen 0 green
      printed = printIr Utf8 green
      addresses = [(name, h) | (_, _, name, Semantic h) <- rawUnits (maskOwnNames raw)]
  assert (not (null addresses))
  -- Every unit's address is a :sem of the printed view.
  assert (all (\(_, h) -> ("#blake3 \"" <> h <> "\"") `T.isInfixOf` printed) addresses)
  -- A unit written into an edge file keeps it, in the green form of address.
  let (name, h) = first addresses
      written = renderAssertion (Assertion Ended [UnitRef (Semantic h) (T.pack path) name] [] "")
  assert (("#canon/addr \"" <> h <> "\"") `T.isInfixOf` written)
  fmap assertFrom (parseAssertion written) === Right [UnitRef (Semantic h) (T.pack path) name]
  -- A unit read from text has the other kind, written #canon/text-addr, and the two never compare equal.
  let textual = rawUnits (head' (map snd (rawOfUnits [fn path "f" ["f x = x"] 1])))
      isText a = case a of
        TextForm _ -> True
        Semantic _ -> False
  assert (not (null textual) && all (\(_, _, _, a) -> isText a) textual)
  assert (Semantic "ab" /= TextForm "ab")
  where
    head' xs = case xs of
      (x : _) -> x
      [] -> branchRaw "empty" []

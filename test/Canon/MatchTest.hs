-- | The matcher must keep a unit's identity through the refactors the design page names, by
-- derivation alone, and must do so deterministically and in time that grows near-linearly:
-- a rename, a move across files and a reformat continue a unit, extracting a function and changing a
-- signature leave an edge to the helper, input order changes nothing, and a large file is matched
-- within a bound. ref:dec/matcher-node-passes ref:dec/matcher-normal-form
module Canon.MatchTest (tests) where

import Canon.Antlr4.Interpret (readSourceFile)
import Canon.Config (Config (..))
import Canon.IR.Build (Built (..))
import Canon.IR.Load (greenOfText)
import Canon.Profile (profileForPath)
import Canon.Project (Project (..), loadProject, projectInterpreters)
import Control.Monad (forM)
import Data.Maybe (catMaybes)
import System.FilePath (makeRelative)

import Canon.IR.Green (Role (..), leaf, node, units)
import qualified Canon.IR.Green as G
import Canon.Match (Named (..), Result (..), matchForests, matchTrees, pieceArities)
import Canon.Match.Gum (Revision (..), defaultThresholds, mapForests, mappedPairs, partnerOf)
import qualified Canon.Match.Forest as F
import Canon.Match.Refactor
import qualified Canon.Match.Bag as Bag
import Canon.Match.Index (nearOf, postingsOf)
import Canon.Match.NodeId (NodeId (..))
import qualified Canon.Match.Pairs as Pairs
import qualified Canon.Match.Words as Words
import qualified Data.Set as Set
import Canon.Match.Radix (sortOrder)
import Canon.Match.Replay (collapseHashes, matcher, matcherAt, rawOfUnits, tagPiece, withTextIdentity)
import qualified Data.Vector.Unboxed as UV
import Canon.Match.Tree
import Canon.Replay.Corpus (Candidate (..), Ref (..), Truth (..))
import Canon.Replay.Extract (Languages (..), extractTree, loadExtractorWith)
import Canon.Replay.Match (Edge (..), Matching (..), Unit (..))
import Canon.Replay.Report (Outcome (..), judge)
import qualified Canon.Replay.Match as R
import Data.Foldable (toList)
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Word (Word64)
import qualified Data.Text as T
import GHC.Clock (getMonotonicTime)
import Hedgehog (Gen, Property, assert, cover, evalIO, failure, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "matcher"
    [ testProperty "a renamed unit continues" prop_renamedUnitContinues
    , testProperty "a unit moved to another file continues" prop_movedUnitContinues
    , testProperty "a reformatted unit continues" prop_reformattedUnitContinues
    , testProperty "an extracted function is an edge and the caller continues" prop_extractedFunction
    , testProperty "an inlined function is an edge into the caller" prop_inlinedFunction
    , testProperty "a signature change continues the unit and names the helper" prop_signatureChange
    , testProperty "a unit split evenly between two new units is ambiguous and not continued" prop_ambiguous
    , testProperty "the result does not depend on the order of the units" prop_orderIndependent
    , testProperty "a large file is matched in bounded time" prop_noBlowup
    , testProperty "a continuation between units a truth says are distinct is linked, and none is rejected" prop_distinct
    , testProperty "refactor names follow the table and the signature" prop_names
    , testProperty "the green tree reader drops comments and tags units" prop_greenReader
    , testProperty "real files read from their green trees match themselves, and a renamed unit continues" prop_realFiles
    , testProperty "units renamed together, beside a rewrite and a twin, continue as the units that call each other" prop_renamesTogether
    , testProperty "a unit left holding a call to its extracted body continues, and the helper beside a caller is an edge" prop_extractLeavesCall
    , testProperty "units of identical text on the two sides pair whatever tree they were read into" prop_textIdentity
    , testProperty "parameters are counted from the green tree of each language that groups them" prop_parameterCounts
    , testProperty "the forest's questions agree with the tree of hashes they replace, and a mapping answers the same both ways, on real files" prop_forestQuestions
    , testProperty "the forest built from raw trees in one pass is the forest of their hashed trees, node for node" prop_forestOfRaw
    , testProperty "sixty units moved between two files and renamed in place all continue, and the mapping pairs are those listed" prop_fixedMapping
    , testProperty "a unit that stays at its file, kind and name continues on its bag when a sibling in another file took its nodes" prop_stayerKeepsItsBag
    , testProperty "the radix order is the stable order of the keys" prop_radixOrder
    , testProperty "a bag of a column of many hashes is the bag of the same hashes as a list" prop_bigBag
    , testProperty "the postings find the units that share a hash that is in sixty-four units or fewer, and leave out the others" prop_postings
    , testProperty "a set of words counts what two sets share and hold together as sets of numbers do, big and small" prop_words
    , testProperty "a tally of pair votes is the map of them, runs apart added, and the pairs merged with a set are its union" prop_pairs
    , testProperty "the forest built from pieces is the forest built from the raw trees, whatever order the pieces were made in" prop_piecesAssemble
    , testProperty "collapsing the subtrees that are the same on both sides and have no other of their hash gives the matcher the same answer, scores included" prop_collapse
    , testProperty "a collapsed forest answers every question of the forest it replaces, for the nodes it holds" prop_collapsedQuestions
    , testProperty "a green piece's units are tagged in source order by kind and name, and the units no node took are left over" prop_tagPiece
    , testProperty "a raw tree read back from its text is the tree that was written, escapes and all" prop_rawRoundTrip
    ]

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

prop_renamedUnitContinues :: Property
prop_renamedUnitContinues = withTests 1 $ property $ do
  let old = [fn "a.hs" "render" render 1, fn "a.hs" "other" ["other x = x + 1"] 10]
      new = [fn "a.hs" "draw" (map (T.replace "render" "draw") render) 1, fn "a.hs" "other" ["other x = x + 1"] 10]
      m = matcher old new
  sort (matchContinued m) === [(0, 0), (1, 1)]

prop_movedUnitContinues :: Property
prop_movedUnitContinues = withTests 1 $ property $ do
  let m = matcher [fn "a.hs" "render" render 1] [fn "b/c.hs" "render" render 7]
  matchContinued m === [(0, 0)]

prop_reformattedUnitContinues :: Property
prop_reformattedUnitContinues = withTests 1 $ property $ do
  let spaced = map (T.replace " = " "   =   ") render
      m = matcher [fn "a.hs" "render" render 1] [fn "a.hs" "render" spaced 1]
  matchContinued m === [(0, 0)]

extractedNew :: [Unit]
extractedNew =
  [ fn "a.hs" "render" ["render r = renderHeader r <> renderBody r"] 1
  , fn "a.hs" "renderHeader" ["renderHeader r = T.toUpper (title r) <> \"\\n\""] 3
  , fn "a.hs" "renderBody" ["renderBody r = T.unlines (map line (rows r))"] 5
  ]

prop_extractedFunction :: Property
prop_extractedFunction = withTests 1 $ property $ do
  let m = matcher [fn "a.hs" "render" render 1] extractedNew
  matchContinued m === [(0, 0)]
  sort [(edgeFrom e, edgeTo e, edgeLabel e) | e <- matchEdges m] === [(0, 1, "Extract Function"), (0, 2, "Extract Function")]
  sort (matchNew m) === [1, 2]

prop_inlinedFunction :: Property
prop_inlinedFunction = withTests 1 $ property $ do
  let m = matcher extractedNew [fn "a.hs" "render" render 1]
  matchContinued m === [(0, 0)]
  sort [(edgeFrom e, edgeTo e, edgeLabel e) | e <- matchEdges m] === [(1, 0, "Inline Function"), (2, 0, "Inline Function")]

prop_signatureChange :: Property
prop_signatureChange = withTests 1 $ property $ do
  let old = [fn "a.hs" "runKey" ["runKey a b = hash (concat [show a, show b, salt])", "  where salt = \"s\""] 1]
      new =
        [ fn "a.hs" "runKey" ["runKey a b = runKeyWith a b defaultSalt"] 1
        , fn "a.hs" "runKeyWith" ["runKeyWith a b c = hash (concat [show a, show b, show c])"] 3
        ]
      m = matcher old new
  matchContinued m === [(0, 0)]
  [edgeLabel e | e <- matchEdges m] === ["Change Function Declaration"]

prop_ambiguous :: Property
prop_ambiguous = withTests 1 $ property $ do
  let old = [fn "a.hs" "f" ["f = alpha beta gamma delta epsilon zeta eta theta"] 1]
      new = [fn "b.hs" "g" ["g = alpha beta gamma delta"] 1, fn "c.hs" "h" ["h = epsilon zeta eta theta"] 1]
      m = matcherAt 0.3 0.05 old new
  matchContinued m === []
  matchContinued (matcher old new) === []
  map fst (matchAmbiguous m) === [0]

prop_orderIndependent :: Property
prop_orderIndependent = withTests 20 $ property $ do
  let old = [fn "a.hs" ("f" <> T.pack (show i)) ["f" <> T.pack (show i) <> " x = x + " <> T.pack (show i) <> " * y"] (i * 3 + 1) | i <- [1 .. 6 :: Int]]
      new = [fn "b.hs" ("g" <> T.pack (show i)) ["g" <> T.pack (show i) <> " x = x + " <> T.pack (show i) <> " * y"] (i * 3 + 1) | i <- [1 .. 6]]
  shuffledOld <- forAll (Gen.shuffle old)
  shuffledNew <- forAll (Gen.shuffle new)
  let named us vs m = sort [(R.unitName (us !! o'), R.unitName (vs !! n')) | (o', n') <- matchContinued m]
      base = named old new (matcher old new)
      other = named shuffledOld shuffledNew (matcher shuffledOld shuffledNew)
  length base === 6
  other === base

prop_noBlowup :: Property
prop_noBlowup = withTests 1 $ property $ do
  let count = 1500 :: Int
      mk tag i = fn "big.hs" (tag <> T.pack (show i)) ["f x = let v = x * " <> T.pack (show (i `mod` 17)) <> " in v + " <> T.pack (show i), "  where unused = " <> T.pack (show (i * 7))] (i * 2 + 1)
      old = [mk "f" i | i <- [1 .. count]]
      new = [mk "f" i | i <- [1 .. count], i /= 3] ++ [mk "g" 9999]
  start <- evalIO getMonotonicTime
  let m = matcher old new
  evalIO (pure $! length (matchContinued m) + length (matchEnded m))
  end <- evalIO getMonotonicTime
  assert (length (matchContinued m) >= count - 5)
  assert (end - start < 60)

prop_names :: Property
prop_names = withTests 1 $ property $ do
  let none = Change False False
      name = refactorName Map.empty "function"
  name Added none [Inline] === "Extract Function"
  name Removed none [Inline] === "Inline Function"
  name Neutral none [Params] === "Change Function Declaration"
  name Neutral (Change True False) [] === "Rename Function"
  name Neutral (Change True True) [] === "Rename and Move Function"
  name Neutral none [] === ""
  name Added none [Inline, Rehome] === "extract + move"
  signatureOf [Inline, Params] === "inline\x00b7params"
  refactorName (Map.fromList [("inline\x00b7rehome", "Introduce helper in type")]) "function" Added none [Inline, Rehome] === "Introduce helper in type"

prop_greenReader :: Property
prop_greenReader = withTests 1 $ property $ do
  let tok ty text = leaf [] ty text [] Code
      ident ty text = leaf [] ty text [] Identifier
      comment = leaf ["why"] "COMMENT" "-- note" [] Comment
      f = node [] "decl" (Just (G.Unit "function" "double")) [comment, ident "ID" "double", tok "EQ" "=", ident "ID" "x"]
      file = node [] "module" Nothing [f, tok "NL" "\n"]
      (raw, next) = rawOfGreen 0 file
      tree = treeOfRaw raw
  next === 1
  map treeKind (treeKids tree) === ["decl"]
  map treeTag (treeKids tree) === [0]
  length (treeKids (head (treeKids tree))) === 3
  let renamed = fst (rawOfGreen 0 (node [] "module" Nothing [node [] "decl" (Just (G.Unit "function" "twice")) [ident "ID" "twice", tok "EQ" "=", ident "ID" "x"]]))
      r1 = maskOwnNames raw
      r2 = maskOwnNames renamed
  treeSem (treeOfRaw r1) === treeSem (treeOfRaw r2)
  let result = matchTrees defaultThresholds Map.empty [("a", r1)] [("b", r2)]
  resContinued result === [(0, 0)]

-- | The forest made of raw trees directly has the nodes, hashes, numbers and files of the model, the
-- tree of hashes numbered the plain way, and each node's children are the nodes the numbers give.
-- ref:dec/parser-memory
prop_forestOfRaw :: Property
prop_forestOfRaw = withTests 1 $ property $ do
  let tok ty text = leaf [] ty text [] Code
      ident ty text = leaf [] ty text [] Identifier
      decl name = node [] "decl" (Just (G.Unit "function" name)) [ident "ID" name, tok "EQ" "=", ident "ID" "x", tok "PLUS" "+", ident "ID" "x"]
      file = node [] "module" Nothing [decl "double", tok "NL" "\n", decl "twice", node [] "group" Nothing [tok "OPEN" "(", ident "ID" "y", tok "CLOSE" ")"]]
      green = maskOwnNames (fst (rawOfGreen 0 file))
      texts = rawOfUnits [fn "b.hs" "render" render 1, fn "b.hs" "other" ["other x = x + 1"] 10, fn "a.hs" "f" ["f x = x"] 1]
      files = ("z.hs", green) : texts
      (fast, _) = F.fromRaws files []
      slow = modelOf [(path, treeOfRaw raw) | (path, raw) <- files]
      ids = F.nodes fast
      position = Map.fromList (zip ids [0 :: Int ..])
      at' n = position Map.! n
      orNone = maybe (-1) at'
      view n =
        ( at' n, F.kindText fast (F.kind fast n), F.tokenText fast (F.token fast n), F.isName fast n
        , fmap (\(k, name) -> (F.kindText fast k, F.unitNameText fast name)) (F.unit fast n)
        , F.tag fast n, F.semanticHash fast n, F.shapeHash fast n, F.subtreeSize fast n, F.height fast n
        , orNone (F.parent fast n), at' (F.lastInside fast n), F.fileOf fast n, orNone (F.enclosingUnit fast n) )
      childCounts r = length (rawKids r) : concatMap childCounts (rawKids r)
  assert (F.size fast > 30)
  map view ids === map modelView slow
  length (F.children fast F.root) === length files
  map (length . F.children fast) (drop 1 ids) === concatMap (childCounts . snd) (sortOn fst files)
  assert (and [F.parent fast k == Just n | n <- ids, k <- F.children fast n])
  assert (and [sum [F.subtreeSize fast k | k <- F.children fast n] == F.subtreeSize fast n - 1 | n <- ids])
  -- Two sides built together share the numbers of their kinds, tokens and unit names.
  let (oldSide, newSide) = F.fromRaws files (reverse files)
  assert (F.sameTable oldSide newSide)
  F.size oldSide === F.size newSide
  assert (and [F.kind oldSide n == F.kind newSide n && F.token oldSide n == F.token newSide n | n <- F.nodes oldSide])
  assert (F.bytesPerNode <= 49)

-- | What a stored raw tree reads back as is what was written, with tokens that hold the characters the
-- text format escapes and a unit with its address. ref:dec/parser-memory
prop_rawRoundTrip :: Property
prop_rawRoundTrip = withTests 1 $ property $ do
  let raw =
        (branchRaw "unit" [leafRaw "id" "a\tb" True, leafRaw "str" "line\nbreak\\" False, branchRaw "group" [leafRaw "sym" "->" False, leafRaw "id" "a\tb" True]])
          { rawUnit = Just ("function", "f\\g")
          , rawAddr = "0123abcd"
          }
  fmap renderRaw (parseRaw (renderRaw raw)) === Just (renderRaw raw)
  fmap rawKids (parseRaw (renderRaw raw)) === Just (rawKids raw)
  fmap rawUnit (parseRaw (renderRaw raw)) === Just (rawUnit raw)
  fmap rawAddr (parseRaw (renderRaw raw)) === Just "0123abcd"

prop_distinct :: Property
prop_distinct = withTests 1 $ property $ do
  let old = [fn "a.hs" "f" ["f x = x + 1"] 1]
      new = [fn "a.hs" "f" ["f x = x + 1"] 1, fn "a.hs" "g" ["g x = x + 1"] 3]
      ref name from = Ref "a.hs" "function" name (from, from)
      truth name from = Truth (Candidate "t" "r" "c" "" "near-duplicate" "distinct" (ref "f" 1) (ref name from) []) "test" ""
      m = matcher old new
  judge m old new (truth "g" 3) === Rejected
  judge m old new (truth "f" 1) === Linked

-- | The matcher on trees read from real files of this repository : each file,
-- matched against itself, continues every unit it has and has no edge, and the same file with one
-- unit's name replaced throughout continues that unit too. ref:dec/matcher-node-passes
prop_realFiles :: Property
prop_realFiles = withTests 1 $ property $ do
  loaded <- evalIO (loadProject ".")
  project <- either (const failure) pure loaded
  interpreters <- evalIO (projectInterpreters project)
  let files = ["src/Canon/Match.hs", "src/Canon/Match/Gum.hs", "src/Canon/Match/Tree.hs", "src/Canon/Replay/Report.hs", "src/Canon/Span.hs", "src/Canon/Antlr4/Syntax.hs"]
  trees <- evalIO . fmap catMaybes . forM files $ \path -> do
    source <- readSourceFile path
    pure $ case profileForPath (configLanguages (projectConfig project)) path of
      Just (lang, profile)
        | Just (Right interpreter) <- Map.lookup lang interpreters
        , Right built <- greenOfText interpreter lang profile path path source ->
            Just (path, source, builtGreen built, lang, profile, interpreter)
      _ -> Nothing
  length trees === length files
  mapM_ check trees
  where
    check (path, source, g, lang, profile, interpreter) = do
      let (raw, count) = rawOfGreen 0 g
          tree = maskOwnNames raw
          result = matchTrees defaultThresholds Map.empty [(path, tree)] [(path, tree)]
      assert (count > 0)
      sort (resContinued result) === [(i, i) | i <- [0 .. count - 1]]
      resEdges result === []
      resEnded result === []
      resNew result === []
      -- The same file with its first unit's name replaced everywhere.
      case units g of
        ((u, _) : _) | Just old <- Just (G.unitName u), T.length old > 2, T.isInfixOf old source -> do
          let renamed = T.replace old (old <> "Renamed") source
          case greenOfText interpreter lang profile path path renamed of
            Right built -> do
              let (raw', count') = rawOfGreen 0 (builtGreen built)
                  after = matchTrees defaultThresholds Map.empty [(path, tree)] [(path, maskOwnNames raw')]
              count' === count
              assert (0 `elem` map fst (resContinued after))
            Left _ -> pure ()
        _ -> pure ()

-- | Several units renamed in one commit, beside a rewrite that adds a variant of each: the old unit
-- that calls the others continues as the new one that calls the renamed ones, not as the variant that
-- calls new units of its own, though the two are as like it. ref:dec/matcher-renames
prop_renamesTogether :: Property
prop_renamesTogether = withTests 1 $ property $ do
  let old =
        [ fn "p.hs" "altStep" ["altStep steps p = foldr tryAlt failureStep steps p"] 1
        , fn "p.hs" "manyStep" ["manyStep greedy m start = loopMany greedy m start 0"] 3
        , fn "p.hs" "suffixed" suffixedBody 5
        ]
      suffixedBody =
        [ "suffixed s m = case s of"
        , "  Optional -> altStep [m, emptyStep]"
        , "  ZeroMore -> manyStep True m"
        , "  OneMore -> seqStep m (manyStep True m)"
        , "  Lazy -> altStep [emptyStep, m]"
        ]
      variant suffix = map (T.replace "altStep" ("altStep" <> suffix) . T.replace "manyStep" ("manyStep" <> suffix) . T.replace "suffixed" ("suffixed" <> suffix))
      new =
        [ fn "p.hs" "altStepR" (variant "R" ["altStep steps p = foldr tryAlt failureStep steps p"]) 1
        , fn "p.hs" "manyStepR" (variant "R" ["manyStep greedy m start = loopMany greedy m start 0"]) 3
        , fn "p.hs" "suffixedR" (variant "R" suffixedBody) 5
        , fn "p.hs" "altStepB" ["altStepB steps p = foldr tryBuild failureBuild steps p"] 12
        , fn "p.hs" "manyStepB" ["manyStepB greedy m start = loopBuild greedy m start 0 0"] 14
        , fn "p.hs" "suffixedB" (variant "B" suffixedBody) 16
        ]
      m = matcher old new
      named = sort [(R.unitName (old !! o'), R.unitName (new !! n')) | (o', n') <- matchContinued m]
  named === [("altStep", "altStepR"), ("manyStep", "manyStepR"), ("suffixed", "suffixedR")]
  matchAmbiguous m === []

-- | A unit that is only a call to what used to be its body continues as itself; the helper that now
-- holds the body is an edge from it, and a unit that merely calls the helper beside it is not a
-- rival. ref:dec/matcher-normal-form
prop_extractLeavesCall :: Property
prop_extractLeavesCall = withTests 1 $ property $ do
  let big = "collect types = unlines $" : ["  block" <> T.pack (show i) <> " types ++ table" <> T.pack (show i) <> " (size" <> T.pack (show i) <> " types) ++" | i <- [1 .. 40 :: Int]] ++ ["  audit types"]
      old = [fn "a.hs" "collect" big 1]
      new =
        [ fn "a.hs" "collect" ["collect = unlines . concatMap snd . collectParts"] 1
        , fn "a.hs" "collectParts" (map (T.replace "collect types" "collectParts types") (init big)) 3
        , fn "a.hs" "collectOwner" ["collectOwner = audit . collectParts"] 50
        ]
      m = matcher old new
  matchContinued m === [(0, 0)]
  assert ((0, 1, "Extract Function") `elem` [(edgeFrom e, edgeTo e, edgeLabel e) | e <- matchEdges m])
  matchAmbiguous m === []

-- | Units no tree could pair, because a file was read from text on one side and from its green tree on
-- the other, pair by their text once whitespace and their own names are masked, if exactly one on
-- each side has it; two of one text are left alone. ref:dec/matcher-text-identity
prop_textIdentity :: Property
prop_textIdentity = withTests 1 $ property $ do
  let sealFrame path = fn path "sealFrame" ["sealFrame key session = do", "  nonce <- secureRandom 12", "  pure (seal key nonce)"] 1
      twin path name = fn path name ["same x = x"] 9
      olds = [sealFrame "big.hs", twin "big.hs" "a", twin "big.hs" "b"]
      news = [sealFrame "net.hs", twin "net.hs" "c", twin "net.hs" "d"]
      nothing = Matching [] [0, 1, 2] [0, 1, 2] [] [] []
      m = withTextIdentity olds news nothing
  matchContinued m === [(0, 0)]
  matchEnded m === [1, 2]
  matchNew m === [1, 2]
  [name | (0, 0, name) <- matchNames m] === ["Move Function"]

-- | The parameters of a function are counted from the groups its grammar makes, so a signature change
-- is seen in Rust, Go, Python, Java, Kotlin, TypeScript and C#, and a function with none has none.
-- ref:dec/matcher-normal-form
prop_parameterCounts :: Property
prop_parameterCounts = withTests 1 $ property $ do
  loaded <- evalIO (loadExtractorWith AllLanguages "." Nothing)
  extractor <- either (const failure) pure loaded
  let cases =
        [ ("a.rs", "fn add(a: i32) -> i32 { a }\n", "fn add(a: i32, b: i32) -> i32 { a + b }\n")
        , ("a.rs", "fn add() -> i32 { 1 }\n", "fn add(a: i32) -> i32 { a }\n")
        , ("a.go", "package p\nfunc add(a int) int { return a }\n", "package p\nfunc add(a int, b int) int { return a + b }\n")
        , ("a.go", "package p\nfunc add(a int) int { return a }\n", "package p\nfunc add(a, b int) int { return a + b }\n")
        , ("a.py", "def add(a):\n    return a\n", "def add(a, b=2):\n    return a + b\n")
        , ("A.java", "class A { int add(int a) { return a; } }\n", "class A { int add(int a, int b) { return a + b; } }\n")
        , ("A.kt", "fun add(a: Int): Int = a\n", "fun add(a: Int, b: Int): Int = a + b\n")
        , ("a.ts", "function add(a: number): number { return a; }\n", "function add(a: number, b: number): number { return a + b; }\n")
        , ("A.cs", "class A { int Add(int a) { return a; } }\n", "class A { int Add(int a, int b) { return a + b; } }\n")
        ]
      unchanged =
        [ ("a.rs", "fn add<T>(a: i32) -> i32 { a }\n", "fn add<T, U>(a: i32) -> i32 { a }\n")
        , ("a.go", "package p\nfunc add(a int) (int, error) { return a, nil }\n", "package p\nfunc add(a int) (int, int, error) { return a, a, nil }\n")
        , ("a.py", "def add(a, b):\n    return a + b\n", "def add(a: int, b: int = 2) -> int:\n    return a + b\n")
        , ("A.java", "class A { int add(int a, int b) { return a + b; } }\n", "class A { <T> long add(final int a, final int b) { return a + b; } }\n")
        , ("A.kt", "fun add(a: Int, b: Int): Int = a + b\n", "fun <T> add(a: Int, b: Int = 2): Long = a + b\n")
        , ("a.ts", "function add(a: number, b: number): number { return a + b; }\n", "function add<T>(a: number, b?: number): bigint { return a + b; }\n")
        , ("A.cs", "class A { int Add(int a, int b) { return a + b; } }\n", "class A { long Add<T>(int a, int b = 2) { return a + b; } }\n")
        ]
      raw path source = evalIO (extractTree extractor path "blob" source)
      named path before after = do
        b <- raw path before
        a <- raw path after
        case (b, a) of
          (Just rb, Just ra) -> pure (Just [name | (_, _, name, _) <- [(x, y, namedName n, ()) | n <- resNamed (matchTrees defaultThresholds Map.empty [(path, maskOwnNames rb)] [(path, maskOwnNames ra)]), let x = namedFrom n, let y = namedTo n]])
          _ -> pure Nothing
  mapM_ (\(path, before, after) -> named path before after >>= \r -> r === Just ["Change Function Declaration"]) cases
  mapM_ (\(path, before, after) -> named path before after >>= \r -> r === Just []) unchanged

-- | On real files of this repository, every question the forest answers is what the tree of hashes it
-- replaces says: kinds, tokens, names, units, tags, both hashes, sizes, heights, parents, children,
-- descendants, enclosing units and files; and a mapping of a file against a renamed copy of itself
-- answers partnerOf the same way from either side and agrees with the list of its pairs.
-- ref:dec/matcher-forest
prop_forestQuestions :: Property
prop_forestQuestions = withTests 1 $ property $ do
  loaded <- evalIO (loadProject ".")
  project <- either (const failure) pure loaded
  interpreters <- evalIO (projectInterpreters project)
  let paths = ["src/Canon/Match.hs", "src/Canon/Match/Gum.hs", "src/Canon/Replay/Report.hs", "src/Canon/Span.hs"]
  raws <- evalIO . fmap catMaybes . forM paths $ \path -> do
    source <- readSourceFile path
    pure $ case profileForPath (configLanguages (projectConfig project)) path of
      Just (lang, profile)
        | Just (Right interpreter) <- Map.lookup lang interpreters
        , Right built <- greenOfText interpreter lang profile path path source ->
            Just (path, maskOwnNames (fst (rawOfGreen 0 (builtGreen built))))
      _ -> Nothing
  length raws === length paths
  let (fast, _) = F.fromRaws raws []
      model = modelOf [(path, treeOfRaw raw) | (path, raw) <- raws]
      ids = F.nodes fast
      position = Map.fromList (zip ids [0 :: Int ..])
      at' n = position Map.! n
      nodeOf n = model !! at' n
      view n =
        ( F.kindText fast (F.kind fast n), F.tokenText fast (F.token fast n), F.isName fast n
        , fmap (\(k, name) -> (F.kindText fast k, F.unitNameText fast name)) (F.unit fast n)
        , F.tag fast n, F.semanticHash fast n, F.shapeHash fast n, F.subtreeSize fast n, F.height fast n
        , F.fileOf fast n, F.isLeaf fast n )
      expected n =
        let m = nodeOf n
         in (mKind m, mText m, mWord m, mUnit m, mTag m, mSem m, mShape m, mSize m, mHeight m, mFile m, mSize m == 1)
  F.size fast === length model
  map view (take 20000 ids) === map expected (take 20000 ids)
  let sample = take 3000 ids
      idx = map at' sample
  map (fmap at' . F.parent fast) sample === [if mParent (model !! i) < 0 then Nothing else Just (mParent (model !! i)) | i <- idx]
  map (map at' . F.children fast) sample === [modelKids model (model !! i) | i <- idx]
  map (length . F.descendants fast) sample === [mSize (model !! i) - 1 | i <- idx]
  map (fmap at' . F.enclosingUnit fast) sample === [if mEncl (model !! i) < 0 then Nothing else Just (mEncl (model !! i)) | i <- idx]
  F.parent fast F.root === Nothing
  -- a mapping of each file against itself
  let (forestA, forestB) = F.fromRaws raws raws
      mapping = mapForests defaultThresholds forestA forestB
      pairs = mappedPairs mapping
  assert (not (null pairs))
  assert (and [partnerOf Old mapping o == Just n && partnerOf New mapping n == Just o | (o, n) <- pairs])
  assert (and [o == n | (o, n) <- pairs])

-- | Sixty units over two files, the odd ones moved to the other file and the even ones renamed in
-- place, all with a number of their own, so every one of them has exactly one continuation. The
-- answer is fixed by the input: which units continue, that none ends, is new or is ambiguous, and how
-- many pairs the node mapping holds. A pure function of its input gives it however it is compiled; it
-- failed when the module of the mapping was compiled with full laziness and common-subexpression
-- elimination off, where GHC 9.10.3's float-in pass made a lookup answer with the wrong variable.
-- ref:dec/matcher-determinism
prop_fixedMapping :: Property
prop_fixedMapping = withTests 1 $ property $ do
  let unitOf i name =
        (branchRaw "unit" [leafRaw "id" name True, leafRaw "sym" "=" False, branchRaw "group" [leafRaw "open" "(" False, leafRaw "num" (T.pack (show i)) False, leafRaw "id" (T.pack ("v" ++ show i)) True, leafRaw "close" ")" False], leafRaw "num" (T.pack (show (i * 7 + 3))) False])
          { rawUnit = Just ("function", name)
          , rawTag = i
          }
      file path us = (path, maskOwnNames (branchRaw "file" us))
      nameOf i = T.pack ("f" ++ show i)
      oldFiles = [file "a.hs" [unitOf i (nameOf i) | i <- [0 .. 29]], file "b.hs" [unitOf i (nameOf i) | i <- [30 .. 59]]]
      newName i = if even i then nameOf i <> "x" else nameOf i
      home i = if odd i == (i < 30) then "b.hs" else "a.hs"
      newFiles = [file path [unitOf i (newName i) | i <- [0 .. 59], home i == path] | path <- ["a.hs", "b.hs"]]
      (oldForest, newForest) = F.fromRaws oldFiles newFiles
      result = matchForests defaultThresholds Map.empty oldForest newForest
      pairs = mappedPairs (mapForests defaultThresholds oldForest newForest)
  sort (resContinued result) === [(i, i) | i <- [0 .. 59]]
  resEnded result === []
  resNew result === []
  resAmbiguous result === []
  length pairs === length (sort pairs)
  length pairs === expectedMappedPairs
  where
    expectedMappedPairs = 543

-- | A function that stays in its file under its name while a function of a similar body is added in
-- another file, as renderVettingError stayed in Vetting.hs when renderExemptionsError was added in
-- Exemptions.hs. The node mapping is one to one and gives the old function's nodes to the sibling,
-- which holds more of them, so the function that stayed has no votes, and only its unit bag, the
-- semantic hashes of the nodes it owns, can say it is the old function. It does, and the pair is at
-- its place, so it is the continuation and the sibling is a new unit. Without the rule that scores
-- a unit that stays at its place by its bag, the function that stayed is not a candidate for the old
-- one. ref:dec/matcher-determinism
prop_stayerKeepsItsBag :: Property
prop_stayerKeepsItsBag = withTests 1 $ property $ do
  let statement :: Int -> Raw
      statement = statementOf "call"
      statementOf :: String -> Int -> Raw
      statementOf prefix k = branchRaw "stmt" [leafRaw "id" (T.pack (prefix ++ show k)) True, leafRaw "open" "(" False, leafRaw "str" (T.pack ("message " ++ prefix ++ show k)) False, leafRaw "num" (T.pack (show (k * 11))) False, leafRaw "close" ")" False]
      unitOf :: Int -> Text -> [Raw] -> Raw
      unitOf tag name statements = (branchRaw "unit" (leafRaw "id" name True : statements)) {rawUnit = Just ("function", name), rawTag = tag}
      file path us = (path, maskOwnNames (branchRaw "file" us))
      block ks = branchRaw "block" (map statement ks)
      -- The old body holds a block of six statements, which the sibling holds whole, and the nodes of
      -- the largest identical subtrees are mapped first, so the sibling gets the block. The function
      -- that stayed holds the same six statements loose, beside new ones at its end.
      oldBody = block [1 .. 6] : map statement [7 .. 10]
      siblingBody = block [1 .. 6] : map (statementOf "other") [1 .. 4]
      stayerBody = map statement [1 .. 9] ++ map statement [21 .. 22]
      oldFiles = [file "Vetting.hs" [unitOf 0 "renderVettingError" oldBody]]
      newFiles = [file "Exemptions.hs" [unitOf 1 "renderExemptionsError" siblingBody], file "Vetting.hs" [unitOf 0 "renderVettingError" stayerBody]]
      (oldForest, newForest) = F.fromRaws oldFiles newFiles
      result = matchForests defaultThresholds Map.empty oldForest newForest
  resContinued result === [(0, 0)]
  resNew result === [1]
  resEnded result === []

-- | The order that sorts keys, checked against the sort of the library, on keys that repeat and keys
-- that differ in every digit.
prop_radixOrder :: Property
prop_radixOrder = property $ do
  keys <- forAll (Gen.list (Range.linear 0 300) (Gen.choice [Gen.word64 Range.constantBounded, Gen.word64 (Range.linear 0 5), Gen.element [0x10000, 0x100000000, 0xFFFFFFFFFFFFFFFF]]))
  let order = map fromIntegral (UV.toList (sortOrder (UV.fromList keys))) :: [Int]
  order === map snd (sortOn fst (zip keys [0 ..]))

-- | A column over the size at which a bag is sorted as a list is the bag of the same hashes given as a
-- list, which is checked by the hashes it shares with itself and with a bag of part of them.
prop_bigBag :: Property
prop_bigBag = withTests 1 $ property $ do
  let hashes = [fromIntegral ((i * 7919) `mod` 1500) * 0x9E3779B97F4A7C15 | i <- [0 .. 9999 :: Int]]
      big = Bag.fromHashes hashes
      small = Bag.fromHashes (take 1000 hashes)
      model = foldr (\h -> Map.insertWith (+) h (1 :: Int)) Map.empty hashes
  Bag.size big === 10000
  Bag.keys big === Map.keys model
  Bag.shared big big === 10000
  Bag.shared big small === 1000
  Bag.shared small big === 1000

-- | The units a bag is near are, for each of its hashes in ascending order, the units that have the hash when it is in sixty-four
-- units or fewer, in the order the units were given in, which is what the index counted without leaving a hash out gave.
-- The hashes come from a small alphabet so that some are in more than sixty-four units.
prop_postings :: Property
prop_postings = withTests 20 $ property $ do
  count <- forAll (Gen.int (Range.linear 1 150))
  columns <- forAll (Gen.list (Range.singleton count) (Gen.list (Range.linear 0 12) (Gen.word64 (Range.linear 0 40))))
  query <- forAll (Gen.list (Range.linear 0 12) (Gen.word64 (Range.linear 0 45)))
  let bags = [(NodeId u, Bag.fromHashes column) | (u, column) <- zip [0 ..] columns]
      holders h = [u | (u, b) <- bags, h `elem` Bag.keys b]
      expected = [u | h <- Bag.keys (Bag.fromHashes query), length (holders h) <= 64, u <- holders h]
  nearOf (postingsOf bags) (Bag.fromHashes query) === expected

-- | A set of words, whether it is sorted as a list or as a column, holds each key once and counts what it
-- shares with another and what the two hold together as sets of numbers do.
prop_words :: Property
prop_words = withTests 1 $ property $ do
  let column n m = UV.fromList [fromIntegral ((i * 7919) `mod` m) | i <- [0 .. n - 1 :: Int]]
      check a b = do
        let wa = Words.fromColumn a
            wb = Words.fromColumn b
            sa = Set.fromList (UV.toList a)
            sb = Set.fromList (UV.toList b)
        Words.size wa === Set.size sa
        Words.toKeys wa === Set.toAscList sa
        Words.overlap wa wb === Set.size (Set.intersection sa sb)
        Words.union wa wb === Set.size (Set.union sa sb)
  check (column 300 50) (column 200 70)
  check (column 20000 1500) (column 9000 2500)
  Words.toKeys (Words.mapKeys (`div` 2) (Words.fromColumn (column 100 40))) === Set.toAscList (Set.map (`div` 2) (Set.fromList (UV.toList (column 100 40))))

-- | The votes of pairs tallied one at a time are the votes a map counts, whether the pairs of a key come
-- one after another or apart, and the pairs of a tally merged with a set of pairs are the union of the two.
prop_pairs :: Property
prop_pairs = withTests 1 $ property $ do
  let votes = [(NodeId ((i * 7) `mod` 13), NodeId ((i * 3) `mod` 5)) | i <- [0 .. 400 :: Int]] ++ replicate 30 (NodeId 2, NodeId 2)
      model = foldr (\k -> Map.insertWith (+) k (1 :: Int)) Map.empty votes
      counts = Pairs.finish (foldl (\t (o, n) -> Pairs.bump o n t) Pairs.emptyTally votes)
      places = [(NodeId 1, NodeId 1), (NodeId 40, NodeId 3), (NodeId 2, NodeId 2)]
      set = Pairs.setFromColumn (UV.fromList [Pairs.pairKey o n | (o, n) <- places ++ places])
  Pairs.countedPairs counts === Map.keys model
  [Pairs.countOf o n counts | (o, n) <- Map.keys model] === Map.elems model
  Pairs.countOf (NodeId 99) (NodeId 99) counts === 0
  Pairs.mergePairs counts set === Set.toAscList (Set.union (Map.keysSet model) (Set.fromList places))
  [Pairs.setMember o n set | (o, n) <- places] === [True, True, True]
  Pairs.setMember (NodeId 3) (NodeId 3) set === False
  Pairs.setSize set === 3

-- | Forests of pieces made file by file are the forests of the raw trees, the same hashes and numbers
-- for every node and the same table, so that what is compared across the two sides is.
prop_piecesAssemble :: Property
prop_piecesAssemble = withTests 1 $ property $ do
  let tree name words' = (branchRaw "unit" (leafRaw "id" name True : [branchRaw "stmt" [leafRaw "id" w True, leafRaw "num" "1" False] | w <- words'])) {rawUnit = Just ("function", name), rawTag = 3}
      file path us = (path, maskOwnNames (branchRaw "file" us))
      olds = [file "b.hs" [tree "g" ["x", "y"]], file "a.hs" [tree "f" ["x"], tree "h" ["z", "x", "z"]]]
      news = [file "a.hs" [tree "f" ["x", "q"]], file "c.hs" [tree "g" ["y", "x"]]]
      (fo, fn') = F.fromRaws olds news
      (po, pn) = F.fromPieces [(p, F.pieceOfRaw False r) | (p, r) <- reverse olds] [(p, F.pieceOfRaw False r) | (p, r) <- news]
      view f = [(F.kindText f (F.kind f n), F.tokenText f (F.token f n), F.semanticHash f n, F.shapeHash f n, F.subtreeSize f n, F.height f n, F.parent f n, F.enclosingUnit f n, F.fileOf f n, F.tag f n, F.isName f n) | n <- F.nodes f]
  -- The pieces of one path are given in the order of their paths either way, since the assembly orders them.
  view po === view fo
  view pn === view fn'
  F.sameTable po pn === True
  F.size po === F.size fo

-- A world of files for the collapse tests: files of units, each unit a block of statements drawn from a few, so that statements, and blocks,
-- repeat inside files and across them. The new side keeps, edits, renames, moves, drops and adds units of the old one.
data World = World [(Int, [(Int, [Int])])] [(Int, [(Int, [Int])])]
  deriving (Show)

genWorld :: Gen World
genWorld = do
  let genStatement = Gen.int (Range.linear 0 9)
      genUnit = (,) <$> Gen.int (Range.linear 0 5) <*> Gen.list (Range.linear 3 12) genStatement
      genFile k = (,) k <$> Gen.list (Range.linear 1 5) genUnit
  oldFiles <- mapM genFile [0 .. 2]
  newFiles <- mapM (\(k, us) -> (,) k . concat <$> mapM changeUnit us) oldFiles
  extra <- Gen.list (Range.linear 0 2) genUnit
  pure (World oldFiles (case newFiles of ((k, us) : rest) -> (k, us ++ extra) : rest; [] -> []))
  where
    changeUnit (name, ss) =
      Gen.frequency
        [ (6, pure [(name, ss)])
        , (3, (\i x -> [(name, take i ss ++ [x] ++ drop (i + 1) ss)]) <$> Gen.int (Range.linear 0 11) <*> Gen.int (Range.linear 0 9))
        , (1, pure [])
        , (1, (\n -> [(n, ss)]) <$> Gen.int (Range.linear 0 5))
        , (1, pure [(name, ss), (name, ss)])
        ]

rawsOfWorld :: [(Int, [(Int, [Int])])] -> Int -> [(FilePath, Raw)]
rawsOfWorld files first = snd (foldl step (first, []) files)
  where
    step (tag, acc) (k, us) =
      let (tag', units') = foldl (\(t, ur) (name, ss) -> (t + 1, ur ++ [unitRaw t name ss])) (tag, []) us
       in (tag', acc ++ [("f" ++ show k ++ ".hs", maskOwnNames (branchRaw "file" units'))])
    statement i = branchRaw "stmt" [leafRaw "id" (T.pack ("v" ++ show i)) True, leafRaw "sym" "=" False, branchRaw "call" [leafRaw "id" (T.pack ("g" ++ show (i `mod` 3))) True, leafRaw "open" "(" False, leafRaw "num" (T.pack (show i)) False, leafRaw "close" ")" False]]
    unitRaw tag name ss =
      let n = T.pack ("u" ++ show name)
       in (branchRaw "unit" [leafRaw "id" n True, branchRaw "block" (map statement ss)]) {rawUnit = Just ("function", n), rawTag = tag}

collapsedAndWhole :: World -> ((F.Forest, F.Forest), (F.Forest, F.Forest), Int)
collapsedAndWhole (World oldFiles newFiles) = ((wholeOld, wholeNew), (collapsedOld, collapsedNew), sum (map (F.pieceStubs . snd) (oldCollapsed ++ newCollapsed)))
  where
    olds = rawsOfWorld oldFiles 0
    news = rawsOfWorld newFiles 1000
    oldPieces = [(path, F.pieceOfRaw False raw) | (path, raw) <- olds]
    newPieces = [(path, F.pieceOfRaw False raw) | (path, raw) <- news]
    tagged ps = [((path, 0), piece) | (path, piece) <- sortOn fst ps]
    wanted = collapseHashes 8 [] (tagged oldPieces) (tagged newPieces)
    oldCollapsed = [(path, F.collapsePiece pieceArities wanted piece) | (path, piece) <- oldPieces]
    newCollapsed = [(path, F.collapsePiece pieceArities wanted piece) | (path, piece) <- newPieces]
    (wholeOld, wholeNew) = F.fromPieces oldPieces newPieces
    (collapsedOld, collapsedNew) = F.fromPieces oldCollapsed newCollapsed

prop_collapse :: Property
prop_collapse = withTests 400 $ property $ do
  world <- forAll genWorld
  let ((wholeOld, wholeNew), (collapsedOld, collapsedNew), stubs) = collapsedAndWhole world
  cover 30 "some subtree was collapsed" (stubs > 0)
  matchForests defaultThresholds Map.empty collapsedOld collapsedNew === matchForests defaultThresholds Map.empty wholeOld wholeNew
  assert (F.size collapsedOld <= F.size wholeOld)

-- Every node a collapsed forest holds is a node of the forest it replaces, found by walking the two together, and answers as
-- that node does: the same kind, token, hashes, size, height and unit, and the same nodes under it up to the collapsed ones.
prop_collapsedQuestions :: Property
prop_collapsedQuestions = withTests 200 $ property $ do
  world <- forAll genWorld
  let ((whole, _), (collapsed, _), stubs) = collapsedAndWhole world
  cover 30 "some subtree was collapsed" (stubs > 0)
  let walk c w =
        let same =
              F.kindText collapsed (F.kind collapsed c) == F.kindText whole (F.kind whole w)
                && F.semanticHash collapsed c == F.semanticHash whole w
                && F.shapeHash collapsed c == F.shapeHash whole w
                && F.subtreeSize collapsed c == F.subtreeSize whole w
                && F.height collapsed c == F.height whole w
                && F.isUnit collapsed c == F.isUnit whole w
                && F.tag collapsed c == F.tag whole w
            cs = F.children collapsed c
            ws = F.children whole w
         in same
              && if F.isCollapsed collapsed c
                then F.collapsedExtra collapsed c == F.subtreeSize whole w - 1 && null cs
                else
                  F.tokenText collapsed (F.token collapsed c) == F.tokenText whole (F.token whole w)
                    && F.isName collapsed c == F.isName whole w
                    && length cs == length ws
                    && and (zipWith walk cs ws)
  assert (walk F.root F.root)

-- | The units of a green piece are tagged with the units of the same kind and name in source order, and
-- the units no node took are returned.
prop_tagPiece :: Property
prop_tagPiece = withTests 1 $ property $ do
  let unitNode name = (branchRaw "unit" [leafRaw "id" name True]) {rawUnit = Just ("function", name), rawTag = 99}
      piece = F.pieceOfRaw False (branchRaw "file" [unitNode "f", unitNode "g", unitNode "f"])
      unit' name from = Unit "a.hs" "function" name [] "" (from, from)
      group = [(10, unit' "f" 7), (11, unit' "f" 1), (12, unit' "h" 4)]
      (tagged, leftover) = tagPiece piece group
  [(t, n) | (t, _, n, _) <- F.pieceUnits tagged] === [(11, "f"), (99, "g"), (10, "f")]
  map fst leftover === [12]

-- The model the forest is checked against: the tree of hashes, numbered in pre-order the plain way,
-- one record a node.
data ModelNode = ModelNode
  { mId :: Int
  , mKind :: Text
  , mText :: Text
  , mWord :: Bool
  , mUnit :: Maybe (Text, Text)
  , mTag :: Int
  , mSem :: Word64
  , mShape :: Word64
  , mSize :: Int
  , mHeight :: Int
  , mParent :: Int
  , mFile :: FilePath
  , mEncl :: Int
  }

modelView :: ModelNode -> (Int, Text, Text, Bool, Maybe (Text, Text), Int, Word64, Word64, Int, Int, Int, Int, FilePath, Int)
modelView n = (mId n, mKind n, mText n, mWord n, mUnit n, mTag n, mSem n, mShape n, mSize n, mHeight n, mParent n, mId n + mSize n - 1, mFile n, mEncl n)

-- The children of a node of the model: the nodes that follow it, each next one after the last number
-- inside the one before.
modelKids :: [ModelNode] -> ModelNode -> [Int]
modelKids model n = go (mId n + 1)
  where
    go i
      | i > mId n + mSize n - 1 = []
      | otherwise = i : go (i + mSize (model !! i))

-- The nodes of the files given, in path order under one root, numbered in pre-order.
modelOf :: [(FilePath, Tree)] -> [ModelNode]
modelOf files = nodes []
  where
    sorted = sortOn fst files
    rootTree = Tree "forest" T.empty False Nothing (-1) 0 0 (1 + sum (map (treeSize . snd) sorted)) (1 + maximum (0 : map (treeHeight . snd) sorted)) (map snd sorted)
    (nodes, _, _) = number (-1) 0 (-1) 0 rootTree
    number parent file encl n t = ((node :) . kidNodes, next, n)
      where
        here = maybe encl (const n) (treeUnit t)
        fileOfKid i
          | n == 0 = i + 1
          | otherwise = file
        (kidNodes, next) = goKids (n + 1) (zip [0 ..] (treeKids t))
        goKids m [] = (id, m)
        goKids m ((i, k) : ks) =
          let (ns, m', _) = number n (fileOfKid i) here m k
              (ns', m'') = goKids m' ks
           in (ns . ns', m'')
        node =
          ModelNode
            { mId = n
            , mKind = treeKind t
            , mText = treeText t
            , mWord = treeWord t
            , mUnit = treeUnit t
            , mTag = treeTag t
            , mSem = treeSem t
            , mShape = treeShape t
            , mSize = treeSize t
            , mHeight = treeHeight t
            , mParent = parent
            , mFile = if file == 0 then "" else fst (sorted !! (file - 1))
            , mEncl = here
            }

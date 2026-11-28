-- | The rules engine must compute the standard model, reject programs that have none, and read back
-- what it prints. ref:dec/datalog-evaluation
module Canon.DatalogTest (tests) where

import Canon.Datalog
import Control.Monad (forM)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Hedgehog (Gen, Property, annotate, assert, evalEither, evalIO, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "datalog"
    [ testProperty "semi-naive evaluation equals the naive fixpoint on random positive programs" seminaiveEqualsNaive
    , testProperty "semi-naive evaluation equals the naive fixpoint on random stratified programs" stratifiedEqualsNaive
    , testProperty "transitive closure matches a reference closure on random graphs" closureMatches
    , testProperty "the nonlinear closure rule agrees too" nonlinearClosureMatches
    , testProperty "the violation rules give the standard model" violationExamples
    , testProperty "negation, comparison, and recursion examples" miscExamples
    , testProperty "queries bind variables and honour repeated ones" queryExamples
    , testProperty "recursion through negation is rejected with the cycle" rejectsUnstratifiable
    , testProperty "unsafe rules are rejected with a position" rejectsUnsafe
    , testProperty "arity mismatches are rejected with a position" rejectsArity
    , testProperty "type errors are rejected with a position" rejectsTypes
    , testProperty "syntax errors carry a position and the expected token" rejectsSyntax
    , testProperty "printing then parsing gives the same program" printParseRoundTrip
    , testProperty "printed facts parse back to the same facts" factsRoundTrip
    , testProperty "JSON encoding of facts round-trips" jsonRoundTrip
    , testProperty "closure over a 2,000-node chain finishes" (withTests 1 chainPerformance)
    ]

parseOk :: Text -> Program
parseOk src = either (error . T.unpack . renderError) id (parseProgram src)

constSym :: Text -> Term
constSym = TConst . VSymbol

sym :: Text -> Value
sym = VSymbol

relation :: [Tuple] -> Set.Set Tuple
relation = Set.fromList

-- Generators for random programs over a fixed vocabulary.

edbPreds :: [(Text, Int)]
edbPreds = [("e", 2), ("f", 2), ("u", 1)]

idbPreds :: [(Text, Int)]
idbPreds = [("p", 2), ("q", 2), ("r", 1)]

genConst :: Gen Value
genConst = Gen.element (map sym ["a", "b", "c", "d"])

genFacts :: Gen Facts
genFacts =
  fmap Map.fromList . mapM relationFor $ edbPreds
  where
    relationFor (p, n) = do
      ts <- Gen.list (Range.linear 0 10) (Gen.list (Range.singleton n) genConst)
      pure (p, Set.fromList ts)

genTerm :: [Text] -> Gen Term
genTerm bound =
  Gen.frequency
    ( [(5, TVar <$> Gen.element bound) | not (null bound)]
        ++ [(1, TConst <$> genConst)]
    )

-- A rule for the head predicate whose positive body atoms come from one list of predicates and whose
-- negated atoms come from another, with every negated and compared variable bound by construction.
genRule :: (Text, Int) -> [(Text, Int)] -> [(Text, Int)] -> Gen Rule
genRule (hp, hn) posPreds negPreds = do
  let vars = ["X", "Y", "Z"]
  positives <- Gen.list (Range.linear 1 3) $ do
    (p, n) <- Gen.element posPreds
    args <- Gen.list (Range.singleton n) $ Gen.frequency [(6, TVar <$> Gen.element vars), (1, TConst <$> genConst), (1, pure TWild)]
    pure (Atom noPos p args)
  let bound = [v | a <- positives, v <- atomVariables a]
  negatives <-
    if null negPreds
      then pure []
      else Gen.list (Range.linear 0 1) $ do
        (p, n) <- Gen.element negPreds
        args <- Gen.list (Range.singleton n) $ Gen.frequency ([(1, pure TWild)] ++ [(4, TVar <$> Gen.element bound) | not (null bound)] ++ [(1, TConst <$> genConst)])
        pure (Atom noPos p args)
  comparisons <-
    if null bound
      then pure []
      else Gen.list (Range.linear 0 1) $ do
        op <- Gen.element [OpEq, OpNe, OpLt, OpGe]
        l <- genTerm bound
        r <- genTerm bound
        pure (LitCmp noPos op l r)
  headArgs <- Gen.list (Range.singleton hn) (genTerm bound)
  pure (Rule (Atom noPos hp headArgs) (map LitPos positives ++ map LitNeg negatives ++ comparisons))

genPositiveProgram :: Gen Program
genPositiveProgram = do
  rules <- Gen.list (Range.linear 1 6) $ do
    h <- Gen.element idbPreds
    genRule h (edbPreds ++ idbPreds) []
  pure (Program [] rules [])

genStratifiedProgram :: Gen Program
genStratifiedProgram = do
  let lower = [("p", 2), ("q", 2)]
  low <- Gen.list (Range.linear 1 4) $ do
    h <- Gen.element lower
    genRule h (edbPreds ++ lower) []
  high <- Gen.list (Range.linear 1 3) $ genRule ("r", 1) (edbPreds ++ lower ++ [("r", 1)]) (edbPreds ++ lower)
  pure (Program [] (low ++ high) [])

seminaiveEqualsNaive :: Property
seminaiveEqualsNaive = property $ do
  prog <- forAll genPositiveProgram
  facts <- forAll genFacts
  evaluate prog facts === evaluateNaive prog facts

stratifiedEqualsNaive :: Property
stratifiedEqualsNaive = property $ do
  prog <- forAll genStratifiedProgram
  facts <- forAll genFacts
  evaluate prog facts === evaluateNaive prog facts

closureOf :: Set.Set (Int, Int) -> Set.Set (Int, Int)
closureOf edges =
  let next s = Set.union s (Set.fromList [(a, d) | (a, b) <- Set.toList s, (c, d) <- Set.toList edges, b == c])
      go s = let s' = next s in if s' == s then s else go s'
   in go edges

genGraph :: Gen (Set.Set (Int, Int))
genGraph = do
  n <- Gen.int (Range.linear 1 12)
  Set.fromList <$> Gen.list (Range.linear 0 30) ((,) <$> Gen.int (Range.constant 0 (n - 1)) <*> Gen.int (Range.constant 0 (n - 1)))

graphFacts :: Set.Set (Int, Int) -> Facts
graphFacts g = Map.singleton "edge" (relation [[VNumber (toInteger a), VNumber (toInteger b)] | (a, b) <- Set.toList g])

pathPairs :: Facts -> Set.Set (Int, Int)
pathPairs facts =
  Set.fromList [(fromInteger a, fromInteger b) | [VNumber a, VNumber b] <- Set.toList (Map.findWithDefault Set.empty "path" facts)]

closureMatches :: Property
closureMatches = property $ do
  g <- forAll genGraph
  let prog = parseOk "path(X, Y) :- edge(X, Y).\npath(X, Z) :- path(X, Y), edge(Y, Z).\n"
  out <- evalEither (evaluate prog (graphFacts g))
  pathPairs out === closureOf g

nonlinearClosureMatches :: Property
nonlinearClosureMatches = property $ do
  g <- forAll genGraph
  let prog = parseOk "path(X, Y) :- edge(X, Y).\npath(X, Z) :- path(X, Y), path(Y, Z).\n"
  out <- evalEither (evaluate prog (graphFacts g))
  pathPairs out === closureOf g

-- Evaluates program text that carries its own facts and returns one relation.
relationOf :: Text -> Text -> Either DatalogError (Set.Set Tuple)
relationOf src p = Map.findWithDefault Set.empty p <$> evaluate (parseOk src) Map.empty

violationExamples :: Property
violationExamples = withTests 1 . property $ do
  let restated =
        T.unlines
          [ "literal(o1, \"v1\"). literal(o2, \"v2\"). literal(o3, \"v3\")."
          , "fact(f1, \"v1\"). fact(f2, \"v2\")."
          , "slot(o2, f2)."
          , "violation(restated, O) :- literal(O, V), fact(F, V), not slot(O, F)."
          ]
  relationOf restated "violation" === Right (relation [[sym "restated", sym "o1"]])
  let uncited =
        T.unlines
          [ "decision(d1, decided). decision(d2, decided). decision(d3, open)."
          , "cites(x, d1)."
          , "violation(uncited, D) :- decision(D, decided), not cites(_, D)."
          ]
  relationOf uncited "violation" === Right (relation [[sym "uncited", sym "d2"]])

miscExamples :: Property
miscExamples = withTests 1 . property $ do
  let reach =
        T.unlines
          [ "edge(a, b). edge(b, c). edge(d, e)."
          , "node(X) :- edge(X, _). node(X) :- edge(_, X)."
          , "reach(a)."
          , "reach(Y) :- reach(X), edge(X, Y)."
          , "unreachable(X) :- node(X), not reach(X)."
          ]
  relationOf reach "unreachable" === Right (relation [[sym "d"], [sym "e"]])
  let compare' =
        T.unlines
          [ "n(1). n(2). n(3). n(4)."
          , "big(X) :- n(X), X > 2."
          , "pair(X, Y) :- n(X), n(Y), X < Y, X != 2."
          ]
  relationOf compare' "big" === Right (relation [[VNumber 3], [VNumber 4]])
  fmap Set.size (relationOf compare' "pair") === Right 4
  -- A relation depending on a negated one that is itself recursive is evaluated in order.
  let layered =
        T.unlines
          [ "e(a, b). e(b, c). e(c, a). e(x, y)."
          , "t(X, Y) :- e(X, Y). t(X, Z) :- t(X, Y), e(Y, Z)."
          , "cyclic(X) :- t(X, X)."
          , "acyclic(X) :- e(X, _), not cyclic(X)."
          ]
  relationOf layered "acyclic" === Right (relation [[sym "x"]])

queryExamples :: Property
queryExamples = withTests 1 . property $ do
  facts <- evalEither (evaluate (parseOk "e(a, b). e(a, c). e(b, b). l(c, \"s\").") Map.empty)
  q1 <- evalEither (parseAtom "e(a, Y)")
  map renderBinding (query facts q1) === ["Y = b", "Y = c"]
  q2 <- evalEither (parseAtom "e(X, X)")
  map renderBinding (query facts q2) === ["X = b"]
  q3 <- evalEither (parseAtom "e(_, _)")
  length (query facts q3) === 1
  q4 <- evalEither (parseAtom "l(c, Y)")
  map renderBinding (query facts q4) === ["Y = \"s\""]

expectError :: ErrorKind -> Pos -> Text -> Text -> Property
expectError kind pos needle src = withTests 1 . property $ do
  case parseProgram src >>= \p -> evaluate p Map.empty of
    Right _ -> annotate "expected a rejection" >> assert False
    Left e -> do
      annotate (T.unpack (renderError e))
      errorKind e === kind
      errorPos e === Just pos
      assert (needle `T.isInfixOf` errorMessage e)

rejectsUnstratifiable :: Property
rejectsUnstratifiable =
  expectError StratificationError (Pos 1 19) "p -> not r -> p" "p(X) :- q(X), not r(X).\nr(X) :- p(X).\nq(a).\n"

rejectsUnsafe :: Property
rejectsUnsafe = withTests 1 . property $ do
  check (Pos 1 1) "variable Y in the head" "p(X, Y) :- q(X).\n"
  check (Pos 1 19) "variable Y in the negated atom r" "p(X) :- q(X), not r(Y).\n"
  check (Pos 1 15) "variable Y in a comparison" "p(X) :- q(X), X < Y.\n"
  check (Pos 1 1) "wildcard" "p(_) :- q(a).\n"
  check (Pos 2 1) "variable X in the head" "q(a).\np(X).\n"
  where
    check pos needle src = case parseProgram src >>= \p -> evaluate p Map.empty of
      Left e -> do
        errorKind e === SafetyError
        errorPos e === Just pos
        assert (needle `T.isInfixOf` errorMessage e)
      Right _ -> annotate "expected a rejection" >> assert False

rejectsArity :: Property
rejectsArity = expectError ArityError (Pos 2 9) "predicate p has 2 arguments here but 1 elsewhere" "p(a).\nq(X) :- p(X, X).\n"

rejectsTypes :: Property
rejectsTypes = withTests 1 . property $ do
  check (Pos 2 1) "expected number" ".decl p(x: number)\np(a).\n"
  check (Pos 3 1) "expected symbol" "p(a).\nq(X) :- p(X).\nq(1).\n"
  where
    check pos needle src = case parseProgram src >>= \p -> evaluate p Map.empty of
      Left e -> do
        errorKind e === TypeError
        errorPos e === Just pos
        assert (needle `T.isInfixOf` errorMessage e)
      Right _ -> annotate "expected a rejection" >> assert False

rejectsSyntax :: Property
rejectsSyntax = withTests 1 . property $ do
  check (Pos 1 5) "expected \",\" or \")\", found \":-\"" "p(X :- q.\n"
  check (Pos 2 6) "expected \":-\" or \".\"" "p(a).\nq(b) r.\n"
  check (Pos 1 12) "expected a type" ".decl p(x: int)\n"
  check (Pos 1 3) "unterminated literal" "p(\"abc\n"
  check (Pos 1 3) "unexpected character" "p(@).\n"
  check (Pos 1 16) "expected a comparison operator" "p(X) :- q(X), 3.\n"
  where
    check pos needle src = case parseProgram src of
      Left e -> do
        errorKind e === SyntaxError
        annotate (T.unpack (renderError e))
        errorPos e === Just pos
        assert (needle `T.isInfixOf` errorMessage e)
      Right _ -> annotate "expected a rejection" >> assert False

genName :: Gen Text
genName = Gen.element ["p", "q", "edge", "r_1", "violation"]

genValue :: Gen Value
genValue = Gen.enumBounded >>= genValueOf

genValueOf :: ValueType -> Gen Value
genValueOf = \case
  TypeSymbol -> VSymbol <$> Gen.element ["a", "bc", "hello world", "not", "X1", "", "it's"]
  TypeString -> VString <$> Gen.element ["", "x", "say \"hi\"", "back\\slash", "line\nbreak", "tab\t", "%not a comment", "// no"]
  TypeNumber -> VNumber <$> Gen.integral (Range.linear (-50) 50)

-- Facts whose every relation has one type per column, as a checked program requires.
genTypedFacts :: Int -> Gen Facts
genTypedFacts width = do
  names <- Gen.subsequence ["p", "q", "edge", "r_1", "violation"]
  ps <- forM names $ \p -> do
    tys <- Gen.list (Range.singleton width) Gen.enumBounded
    ts <- Gen.list (Range.linear 1 5) (mapM genValueOf tys)
    pure (p, Set.fromList ts)
  pure (Map.fromListWith Set.union ps)

genAnyTerm :: Gen Term
genAnyTerm = Gen.frequency [(3, TVar <$> Gen.element ["X", "Y", "Zed", "_u"]), (3, TConst <$> genValue), (1, pure TWild)]

genAnyAtom :: Gen Atom
genAnyAtom = Atom noPos <$> genName <*> Gen.list (Range.linear 0 3) genAnyTerm

genAnyLiteral :: Gen Literal
genAnyLiteral =
  Gen.choice
    [ LitPos <$> genAnyAtom
    , LitNeg <$> genAnyAtom
    , LitCmp noPos <$> Gen.enumBounded <*> genAnyTerm <*> genAnyTerm
    ]

genAnyProgram :: Gen Program
genAnyProgram = do
  ds <- Gen.list (Range.linear 0 3) $ do
    n <- genName
    cols <- Gen.list (Range.linear 0 3) ((,) <$> Gen.element ["a", "B", "col_1"] <*> Gen.enumBounded)
    pure (Decl noPos n cols)
  rs <- Gen.list (Range.linear 0 5) (Rule <$> genAnyAtom <*> Gen.list (Range.linear 0 4) genAnyLiteral)
  qs <- Gen.list (Range.linear 0 2) genAnyAtom
  pure (Program ds rs qs)

printParseRoundTrip :: Property
printParseRoundTrip = property $ do
  prog <- forAll genAnyProgram
  parsed <- evalEither (parseProgram (renderProgram prog))
  eraseLocations parsed === prog

factsRoundTrip :: Property
factsRoundTrip = property $ do
  width <- forAll (Gen.int (Range.linear 1 3))
  facts <- forAll (genTypedFacts width)
  prog <- evalEither (parseProgram (renderFacts facts))
  out <- evalEither (evaluate prog Map.empty)
  out === Map.filter (not . Set.null) facts
  renderFacts out === renderFacts facts

jsonRoundTrip :: Property
jsonRoundTrip = property $ do
  facts <- forAll (genTypedFacts 2)
  factsFromJson (factsToJson facts) === Right facts

chainPerformance :: Property
chainPerformance = property $ do
  let n = 2000 :: Int
      g = Set.fromList [(i, i + 1) | i <- [0 .. n - 2]]
      prog = parseOk "path(X, Y) :- edge(X, Y).\npath(X, Z) :- path(X, Y), edge(Y, Z).\n"
  start <- evalIO getCurrentTime
  let size = either (const (-1)) (Set.size . Map.findWithDefault Set.empty "path") (evaluate prog (graphFacts g))
  result <- evalIO (timeout 300000000 (size `seq` pure size))
  end <- evalIO getCurrentTime
  annotate ("chain of " ++ show n ++ " nodes took " ++ show (diffUTCTime end start))
  result === Just (n * (n - 1) `div` 2)

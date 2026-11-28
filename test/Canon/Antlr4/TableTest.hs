-- | The recognizer's table must hold what it is given, whatever the layout under it: an entry asked
-- for twice is made once, every kind of entry comes back as it went in, and a table taken over keeps
-- exactly the entries that reached no further than the cut. ref:dec/parser-memory
module Canon.Antlr4.TableTest (tests) where

import Canon.Antlr4.Table
import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import qualified Data.Vector.Unboxed as V
import Hedgehog (Gen, Property, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "recognizer table"
    [ testProperty "every entry comes back as it went in and is made once" prop_entriesComeBackOnceMade
    , testProperty "a table taken over keeps the entries that reached no further than the cut" prop_takeOverKeepsShortEntries
    ]

-- | An entry as plain data, for comparison.
shape :: Entry -> (Int, [Int], Int)
shape entry = case entry of
  Failed f -> (0, [], f)
  Ended e f -> (1, [e], f)
  Ends es f -> (2, V.toList es, f)

-- | An entry at a position: the small distances the code holds, and the large ones and long lists
-- that go beside it.
genEntry :: Int -> Gen Entry
genEntry p =
  Gen.choice
    [ Failed <$> near
    , Failed <$> far
    , (\e extra -> Ended (p + e) (p + e + extra)) <$> Gen.int (Range.linear 0 40) <*> Gen.int (Range.linear 0 3)
    , (\e extra -> Ended (p + e) (p + e + extra)) <$> Gen.int (Range.linear 0 3000000) <*> Gen.int (Range.linear 0 3000000)
    , (\es extra -> Ends (V.fromList es) (maximum es + extra)) <$> Gen.list (Range.linear 2 400) (Gen.int (Range.linear p (p + 100000))) <*> Gen.int (Range.linear 0 5)
    ]
  where
    near = (p +) <$> Gen.int (Range.linear 0 50)
    far = (p +) <$> Gen.int (Range.linear 0 2000000000)

genAsks :: Int -> Gen [(Int, Int, Entry)]
genAsks size = Gen.list (Range.linear 1 1200) $ do
  p <- Gen.int (Range.linear 0 (size - 1))
  key <- Gen.choice [Gen.int (Range.linear 0 60), Gen.int (Range.linear 0 5000000)]
  entry <- genEntry p
  pure (p, key, entry)

prop_entriesComeBackOnceMade :: Property
prop_entriesComeBackOnceMade = withTests 100 . property $ do
  size <- forAll (Gen.int (Range.linear 1 300))
  asks <- forAll (genAsks size)
  let table = newTable size
      step known (p, key, entry) =
        let got = memoise table p key entry
            expected = Map.findWithDefault entry (p, key) known
         in (shape got === shape expected) >> pure (Map.insertWith (\_ old -> old) (p, key) entry known)
      go known [] = pure known
      go known (a : more) = step known a >>= \k -> go k more
  known <- go Map.empty asks
  -- Asking again with another entry returns the first, whatever order the entries were made in.
  forM_ (Map.toList known) $ \((p, key), entry) -> shape (memoise table p key (Failed 0)) === shape entry

prop_takeOverKeepsShortEntries :: Property
prop_takeOverKeepsShortEntries = withTests 100 . property $ do
  size <- forAll (Gen.int (Range.linear 4 300))
  asks <- forAll (genAsks size)
  cut <- forAll (Gen.int (Range.linear 0 size))
  grown <- forAll (Gen.int (Range.linear 0 20))
  let table = newTable size
      made = Map.fromList [((p, key), entry) | (p, key, entry) <- reverse asks]
  forM_ asks $ \(p, key, entry) -> shape (memoise table p key entry) === shape (Map.findWithDefault entry (p, key) made)
  let taken = seededTable table cut (size + grown)
      replacement = Failed 0
  forM_ (Map.toList made) $ \((p, key), entry) -> do
    let kept = p < cut && entryFurthest entry < cut
        expected = if kept then shape entry else shape replacement
    shape (memoise taken p key replacement) === expected

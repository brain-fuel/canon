-- | BLAKE3 is the hash of every node of the lossless tree, so it must agree with the official
-- vectors and with goforge's blake3sum wherever the build runs. ref:dec/blake3-port
module Canon.Blake3Test (tests) where

import Canon.Blake3 (blake3Hex, hashMany, hexOf)
import Data.Aeson (Value, eitherDecode, withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import Hedgehog (Property, PropertyT, annotate, evalIO, failure, property, withTests, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "blake3"
    [ testProperty "BLAKE3 matches the official vectors across block, chunk and tree boundaries" prop_blake3MatchesTheOfficialVectorsAcrossBlockChunkAndTreeBoundaries
    , testProperty "BLAKE3 agrees with goforge's blake3sum, one input at a time and in a batch" prop_blake3AgreesWithGoforgesBlake3sumOneInputAtATimeAndInABatch
    ]

-- | The inputs the vectors use: the bytes 0 to 250, repeated to the given length.
input :: Int -> B.ByteString
input n = B.pack (take n (cycle [0 .. 250]))

-- | Reads a fixture of input lengths and their hashes.
readCases :: FilePath -> PropertyT IO [(Int, String)]
readCases path = do
  bytes <- evalIO (BL.readFile path)
  case eitherDecode bytes >>= parseEither cases of
    Left problem -> annotate problem >> failure
    Right found -> pure found
  where
    cases :: Value -> Parser [(Int, String)]
    cases = withObject "vectors" (\o -> o .: "cases" >>= mapM (withObject "case" (\c -> (,) <$> c .: "input_len" <*> c .: "hash")))

prop_blake3MatchesTheOfficialVectorsAcrossBlockChunkAndTreeBoundaries :: Property
prop_blake3MatchesTheOfficialVectorsAcrossBlockChunkAndTreeBoundaries = withTests 1 . property $ do
  found <- readCases "test/fixtures/blake3-256.json"
  map (blake3Hex . input . fst) found === map snd found

prop_blake3AgreesWithGoforgesBlake3sumOneInputAtATimeAndInABatch :: Property
prop_blake3AgreesWithGoforgesBlake3sumOneInputAtATimeAndInABatch = withTests 1 . property $ do
  found <- readCases "test/fixtures/blake3sum.json"
  let inputs = map (input . fst) found
  map blake3Hex inputs === map snd found
  map hexOf (hashMany inputs) === map snd found

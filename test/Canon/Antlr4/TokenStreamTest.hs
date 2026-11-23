-- | A token stream must give back every token it was made from, however it holds them: the type,
-- text, offsets, channel and position of each, those of a token the source does not account for, and
-- the same after tokens are removed, replaced or sliced out. ref:DEC-data-oriented-tree
module Canon.Antlr4.TokenStreamTest (tests) where

import Canon.Antlr4.Syntax (Name (..), Position (..))
import Canon.Antlr4.Token (Token (..))
import Canon.Antlr4.TokenStream
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as BV
import Hedgehog (Gen, Property, assert, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "token stream"
    [ testProperty "every token comes back as it went in" prop_tokensComeBack
    , testProperty "a token's text is the source between its offsets" prop_textIsTheSourceSlice
    , testProperty "removing, splicing and slicing act as they do on a list" prop_editsActAsOnLists
    , testProperty "a token too long for the stream's word, and more types and channels than it holds, come back as they went in" prop_tokensTheWordCannotHold
    ]

-- | A source with line breaks of every kind and characters of one to four bytes.
genSource :: Gen Text
genSource = Gen.text (Range.linear 0 400) (Gen.frequency [(8, Gen.alpha), (2, Gen.element ([' ', '\n', '\r', '\t'] :: String)), (1, Gen.element (['\233', '\955', '\8364', '\128512'] :: String))])

-- | Positions of the lexer's own rule: a line starts after each line feed, carriage return, or
-- pair of the two.
positionOf :: Text -> Int -> Position
positionOf source offset = Position (1 + length breaks) (offset - lineStart + 1)
  where
    before = T.unpack (T.take offset source)
    breaks = lineStartsOf before
    lineStart = if null breaks then 0 else last breaks
    lineStartsOf s = go (0 :: Int) s
      where
        go o str = case str of
          [] -> []
          ('\r' : '\n' : rest) -> (o + 2) : go (o + 2) rest
          ('\r' : rest) -> (o + 1) : go (o + 1) rest
          ('\n' : rest) -> (o + 1) : go (o + 1) rest
          (_ : rest) -> go (o + 1) rest

-- | Tokens that cut a source into pieces, some of which a layout rule might have changed: a changed
-- text, or a position that is not the offset's.
genTokens :: Text -> Gen [Token]
genTokens source = do
  cuts <- Gen.list (Range.linear 0 40) (Gen.int (Range.linear 0 (T.length source)))
  let offsets = foldr insertSorted [] cuts
      spans = zip offsets (drop 1 offsets)
  mapM make spans
  where
    insertSorted x xs = let (a, b) = span (< x) xs in a ++ [x] ++ b
    make (s, e) = do
      ty <- Gen.element (map Name ["ID", "NUM", "WS", "<error>"])
      channel <- Gen.element (map Name ["DEFAULT_TOKEN_CHANNEL", "HIDDEN"])
      kind <- Gen.frequency [(8, pure (0 :: Int)), (1, pure 1), (1, pure 2)]
      let position = positionOf source s
      pure $ case kind of
        0 -> Token ty (textAt s e) s e channel position
        1 -> Token ty (T.pack "virtual") s e channel position
        _ -> Token ty (textAt s e) s e channel (Position 99 99)
      where
        textAt a b = T.take (b - a) (T.drop a source)

prop_tokensComeBack :: Property
prop_tokensComeBack = withTests 300 . property $ do
  source <- forAll genSource
  toks <- forAll (genTokens source)
  let stream = streamOfTokens source toks
  streamLength stream === length toks
  streamTokens stream === toks
  mapM_ (\(i, t) -> do
    tokenAtIndex stream i === t
    tokenTypeAt stream i === tokenType t
    tokenTextAt stream i === tokenText t
    tokenSpanAt stream i === (tokenStart t, tokenEnd t)
    tokenChannelAt stream i === tokenChannel t
    tokenPositionAt stream i === tokenPosition t) (zip [0 ..] toks)
  assert (not (isJust (maybeTokenAt stream (length toks))))
  BV.toList (streamVector (streamOfVector (BV.fromList toks))) === toks

prop_textIsTheSourceSlice :: Property
prop_textIsTheSourceSlice = withTests 300 . property $ do
  source <- forAll genSource
  a <- forAll (Gen.int (Range.linear 0 (T.length source)))
  b <- forAll (Gen.int (Range.linear a (T.length source)))
  sliceSource (sourceSlices source) a b === T.take (b - a) (T.drop a source)

prop_editsActAsOnLists :: Property
prop_editsActAsOnLists = withTests 200 . property $ do
  source <- forAll genSource
  toks <- forAll (genTokens source)
  let n = length toks
      stream = streamOfTokens source toks
  from <- forAll (Gen.int (Range.linear 0 n))
  to <- forAll (Gen.int (Range.linear from n))
  streamTokens (removeFromStream from to stream) === take from toks ++ drop to toks
  let marker = Token (Name "<error>") (T.pack "7") 3 3 (Name "DEFAULT_TOKEN_CHANNEL") (Position 1 1)
  streamTokens (spliceIntoStream from to marker stream) === take from toks ++ [marker] ++ drop to toks
  streamTokens (sliceStream from (to - from) stream) === take (to - from) (drop from toks)

-- | The stream's word holds a length of sixty-five thousand characters, four thousand types and
-- eight channels; a token or a stream beyond them is kept whole and gives the same answers.
-- ref:DEC-data-oriented-tree
prop_tokensTheWordCannotHold :: Property
prop_tokensTheWordCannotHold = withTests 1 . property $ do
  let source = T.replicate 70000 "a" <> " b"
      long = Token (Name "ID") (T.replicate 70000 "a") 0 70000 (Name "DEFAULT_TOKEN_CHANNEL") (Position 1 1)
      short = Token (Name "ID") "b" 70001 70002 (Name "DEFAULT_TOKEN_CHANNEL") (Position 1 70002)
      justOver = Token (Name "ID") (T.replicate 65535 "a") 0 65535 (Name "DEFAULT_TOKEN_CHANNEL") (Position 1 1)
      check toks = do
        let stream = streamOfTokens source toks
        streamLength stream === length toks
        streamTokens stream === toks
        mapM_ (\(i, t) -> do
          tokenTypeAt stream i === tokenType t
          tokenTextAt stream i === tokenText t
          tokenChannelAt stream i === tokenChannel t
          tokenSpanAt stream i === (tokenStart t, tokenEnd t)) (zip [0 ..] toks)
  check [long, short]
  check [justOver, short {tokenStart = 65536, tokenEnd = 65537, tokenPosition = Position 1 65537}]
  let manyTypes = [Token (Name (T.pack ("T" ++ show i))) "a" i (i + 1) (Name "DEFAULT_TOKEN_CHANNEL") (Position 1 (i + 1)) | i <- [0 .. 4200]]
      manyChannels = [Token (Name "ID") "a" i (i + 1) (Name (T.pack ("C" ++ show (i `mod` 12)))) (Position 1 (i + 1)) | i <- [0 .. 40]]
  checkWith (T.replicate 5000 "a") manyTypes
  checkWith (T.replicate 100 "a") manyChannels
  where
    checkWith source toks = do
      let stream = streamOfTokens source toks
      streamTokens stream === toks
      streamLength (streamOnChannel (Name "C0") stream) === length [() | t <- toks, tokenChannel t == Name "C0"]

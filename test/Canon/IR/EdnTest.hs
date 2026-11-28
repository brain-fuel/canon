-- | The EDN view must lose nothing: reading what the printer wrote gives the tree back, printing a
-- tree read from canonical text gives the text back, the file's bytes come out of the read-back tree
-- unchanged, and its hashes are the ones that were printed. They are checked on random trees with
-- hostile text and on every file the corpus parses. ref:dec/ir-edn-encoding
module Canon.IR.EdnTest (tests) where

import Canon.IR.Edn
import Canon.IR.Green
import Canon.IR.Build (Built (..))
import Canon.IR.Classify (Classified (..), classifyBytes)
import Canon.IR.GreenTest (Entry (..), corpusEntry, corpusPaths, corpusProjects)
import Canon.Project (loadProject, projectInterpreters)
import Control.Monad (foldM)
import qualified Data.ByteString as B
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import Control.Exception (evaluate)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import Hedgehog (Gen, Property, annotate, failure, evalIO, forAll, property, withTests, (===), assert)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "EDN view"
    [ testProperty "reading what the printer wrote gives the tree back" prop_readingWhatThePrinterWroteGivesTheTreeBack
    , testProperty "printing a tree read from canonical text gives the text back" prop_printingATreeReadFromCanonicalTextGivesTheTextBack
    , testProperty "the file bytes and every hash survive the round trip" prop_theFileBytesAndEveryHashSurviveTheRoundTrip
    , testProperty "a tampered hash, an unknown key and a truncated document are refused" prop_aTamperedHashAnUnknownKeyAndATruncatedDocumentAreRefused
    , testProperty "an opaque file round-trips through the view and a file that is not UTF-8 has no tree" prop_anOpaqueFileRoundTripsThroughTheView
    , testProperty "every tracked file the corpus holds round-trips through EDN" prop_everyFileTheCorpusParsesRoundTripsThroughEdn
    ]

-- | Text that stresses the escaping: quotes, backslashes, control characters, separators, the byte
-- order mark, astral characters and ordinary source.
genText :: Gen Text
genText =
  Gen.text (Range.linear 0 12) $
    Gen.frequency
      [ (6, Gen.alphaNum)
      , (3, Gen.element (" \n\r\t\"\\;#:[]{}," :: String))
      , (2, Gen.element ("\0\1\31\127\128\159\x2028\x2029\xfeff\xa0\xe9\x3b1\x1f600\x10ffff" :: String))
      , (1, Gen.unicode)
      ]

genTrivia :: Gen Trivia
genTrivia = Trivia <$> Gen.element [Whitespace, Skipped] <*> genText

genGreen :: Gen Green
genGreen = Gen.recursive Gen.choice [genLeaf] [genNode, genError]
  where
    genLabels = Gen.list (Range.linear 0 2) (Gen.element ["why", "what", "orphan", "file"])
    genLeaf = leaf <$> genLabels <*> genText <*> genText <*> Gen.list (Range.linear 0 3) genTrivia <*> Gen.element [Code, Identifier, Comment, Directive]
    genNode = node <$> genLabels <*> genText <*> Gen.maybe (Unit <$> genText <*> genText) <*> Gen.list (Range.linear 0 4) genGreen
    genError = errorNode <$> genLabels <*> genText <*> Gen.list (Range.linear 0 3) genGreen

prop_readingWhatThePrinterWroteGivesTheTreeBack :: Property
prop_readingWhatThePrinterWroteGivesTheTreeBack = property $ do
  g <- forAll genGreen
  readIr (printIr g) === Right g

prop_printingATreeReadFromCanonicalTextGivesTheTextBack :: Property
prop_printingATreeReadFromCanonicalTextGivesTheTextBack = property $ do
  g <- forAll genGreen
  let text = printIr g
  fmap printIr (readIr text) === Right text
  readValue text === Right (irValue g)

prop_theFileBytesAndEveryHashSurviveTheRoundTrip :: Property
prop_theFileBytesAndEveryHashSurviveTheRoundTrip = property $ do
  g <- forAll genGreen
  case readIr (printIr g) of
    Left err -> annotate (T.unpack err) >> assert False
    Right back -> do
      render back === render g
      fmap hashes (nodes back) === fmap hashes (nodes g)
  where
    hashes n = (presentationHash n, semanticHash n)
    nodes n = n : case greenBody n of
      Node _ _ kids -> concatMap nodes kids
      Error _ kids -> concatMap nodes kids
      Leaf {} -> []

prop_aTamperedHashAnUnknownKeyAndATruncatedDocumentAreRefused :: Property
prop_aTamperedHashAnUnknownKeyAndATruncatedDocumentAreRefused = withTests 50 . property $ do
  g <- forAll (node [] "k" Nothing <$> Gen.list (Range.linear 1 3) genGreen)
  let text = printIr g
      zero = T.replicate 64 "0"
      (before, after) = T.breakOn ":sem #blake3 \"" text
      tampered = before <> ":sem #blake3 \"" <> zero <> T.drop (T.length ":sem #blake3 \"" + 64) after
  assert (isLeft (readIr tampered))
  assert (isLeft (readIr (T.replace ":kind" ":knd" text)))
  assert (isLeft (readIr (T.take (T.length text `div` 2) text)))
  assert (isLeft (readIr (text <> "42")))

prop_everyFileTheCorpusParsesRoundTripsThroughEdn :: Property
prop_everyFileTheCorpusParsesRoundTripsThroughEdn = withTests 1 . property $ do
  projects <- evalIO corpusProjects
  -- Streamed: each file is parsed, printed, read, compared and dropped, and only the failures and a
  -- count are kept across files.
  perProject <- evalIO (mapM checkProject projects)
  let failures = concatMap fst perProject
      files = sum (map snd perProject)
  evalIO (putStrLn ("EDN round trip: " ++ show files ++ " files"))
  annotate (unlines (take 10 failures))
  failures === []
  assert (files > 100)

-- | The laws on every tracked file of one project, one file at a time, as the failures found and the
-- number of files checked. The bytes compared are the file's own. A binary file has no tree and is
-- not counted; a file left out for any other reason is a failure. ref:dec/opaque-files
checkProject :: FilePath -> IO ([String], Int)
checkProject dir = do
  loaded <- loadProject dir
  case loaded of
    Left err -> pure ([dir ++ ": the project does not load: " ++ show err], 0)
    Right project -> do
      interpreters <- projectInterpreters project
      paths <- corpusPaths dir project
      let step (failures, count) path = do
            entry <- corpusEntry dir project interpreters path
            case entry of
              BinaryFile _ -> pure (failures, count)
              LeftOut p why -> pure ((p ++ ": left out: " ++ T.unpack why) : failures, count)
              Parsed p _ built -> checked p (builtGreen built)
              OpaqueFile p source -> checked p (opaqueGreen source)
            where
              checked p g = do
                bytes <- BS.readFile path
                found <- evaluate (force' (check p bytes g))
                pure (found ++ failures, count + 1)
      foldM step ([], 0) paths
  where
    force' xs = length xs `seq` xs
    check path bytes g = case readIr text of
      Left err -> [path ++ ": " ++ T.unpack err]
      Right back ->
        [path ++ ": tree differs" | back /= g]
          ++ [path ++ ": text not canonical" | printIr back /= text]
          ++ [path ++ ": bytes differ" | TE.encodeUtf8 (render back) /= bytes]
          ++ [path ++ ": hashes differ" | (presentationHash back, semanticHash back) /= (presentationHash g, semanticHash g)]
      where
        text = printIr g

-- | An opaque file is one node whose render is the text and whose view reads back to the same tree,
-- and a file that is not UTF-8, or has a NUL byte, is binary and has no tree. The EDN document
-- holds no encoding. ref:dec/opaque-files
prop_anOpaqueFileRoundTripsThroughTheView :: Property
prop_anOpaqueFileRoundTripsThroughTheView = property $ do
  text <- forAll genText
  let g = opaqueGreen text
      shown = printIr g
  assert (isOpaque g)
  render g === text
  readIr shown === Right g
  assert (not (":encoding" `T.isInfixOf` shown))
  classifyBytes (TE.encodeUtf8 text) === (if T.any (== '\0') text then Binary else Textual text)
  classifyBytes (B.pack [0x63, 0x61, 0x66, 0xe9, 0x0a]) === Binary

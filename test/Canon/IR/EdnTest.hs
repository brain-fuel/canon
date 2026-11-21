-- | The EDN view must lose nothing: reading what the printer wrote gives the tree back, printing a
-- tree read from canonical text gives the text back, the file's bytes come out of the read-back tree
-- unchanged, and its hashes are the ones that were printed. They are checked on random trees with
-- hostile text and on every file the corpus parses. ref:DEC-ir-edn-encoding
module Canon.IR.EdnTest (tests) where

import Canon.Antlr4.Interpret (readSourceFileEncoded)
import Canon.Config (Config (..))
import Canon.IR.Build (Built (..))
import Canon.IR.Edn
import Canon.IR.Green
import Canon.IR.GreenTest (corpusProjects)
import Canon.IR.Load (greenOfText)
import Canon.Profile (profileForPath)
import Canon.Project (Project (..), loadProject, projectFiles, projectInterpreters)
import Canon.Walk (Walked (..), findSupportedFiles)
import Control.Monad (foldM)
import qualified Data.ByteString as B
import qualified Data.ByteString as BS
import Data.List (nub)
import qualified Data.Map.Strict as Map
import System.Directory (getTemporaryDirectory, removeFile)
import System.FilePath (makeRelative, normalise)
import System.IO (hClose, openBinaryTempFile)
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
    , testProperty "a Latin-1 file keeps its bytes through the view" prop_aLatin1FileKeepsItsBytes
    , testProperty "every file the corpus parses round-trips through EDN" prop_everyFileTheCorpusParsesRoundTripsThroughEdn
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
  encoding <- forAll (Gen.element [Utf8])
  fmap snd (readIr (printIr encoding g)) === Right g

prop_printingATreeReadFromCanonicalTextGivesTheTextBack :: Property
prop_printingATreeReadFromCanonicalTextGivesTheTextBack = property $ do
  g <- forAll genGreen
  encoding <- forAll (Gen.element [Utf8])
  let text = printIr encoding g
  fmap (uncurry printIr) (readIr text) === Right text
  readValue text === Right (irValue encoding g)

prop_theFileBytesAndEveryHashSurviveTheRoundTrip :: Property
prop_theFileBytesAndEveryHashSurviveTheRoundTrip = property $ do
  g <- forAll genGreen
  encoding <- forAll (Gen.element [Utf8])
  case fmap snd (readIr (printIr encoding g)) of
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
  let text = printIr Utf8 g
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

-- | The laws on every file of one project that parses, one file at a time, as the failures found and
-- the number of files checked. The bytes compared are the file's own, through its encoding.
checkProject :: FilePath -> IO ([String], Int)
checkProject dir = do
  loaded <- loadProject dir
  case loaded of
    Left _ -> pure ([], 0)
    Right project -> do
      interpreters <- projectInterpreters project
      walked <- projectFiles project Nothing
      grammars <- if dir == "." then findSupportedFiles [] "grammars" else pure []
      let config = projectConfig project
          step (failures, count) path = case profileForPath (configLanguages config) path of
            Just (lang, profile) | Just (Right interpreter) <- Map.lookup lang interpreters -> do
              bytes <- BS.readFile path
              (encoding, source) <- readSourceFileEncoded path
              case greenOfText interpreter lang profile (makeRelative (normalise dir) (normalise path)) path source of
                Left _ -> pure (failures, count)
                Right built -> do
                  found <- evaluate (force' (check path bytes encoding (builtGreen built)))
                  pure (found ++ failures, count + 1)
            _ -> pure (failures, count)
      foldM step ([], 0) (nub (walkedFiles walked ++ grammars))
  where
    force' xs = length xs `seq` xs
    check path bytes encoding g = case readIr text of
      Left err -> [path ++ ": " ++ T.unpack err]
      Right (encoding', back) ->
        [path ++ ": encoding differs" | encoding' /= encoding]
          ++ [path ++ ": tree differs" | back /= g]
          ++ [path ++ ": text not canonical" | printIr encoding' back /= text]
          ++ [path ++ ": bytes differ" | encodeText encoding' (render back) /= bytes]
          ++ [path ++ ": hashes differ" | (presentationHash back, semanticHash back) /= (presentationHash g, semanticHash g)]
      where
        text = printIr encoding g

-- | A file that is not UTF-8 is read as Latin-1, the encoding is recorded in the document, and the
-- bytes come back unchanged from the read-back tree, where UTF-8 would have changed them.
prop_aLatin1FileKeepsItsBytes :: Property
prop_aLatin1FileKeepsItsBytes = withTests 1 . property $ do
  let bytes = B.pack (map (fromIntegral . fromEnum) ("-- caf" :: String) ++ [0xe9, 0x0a, 0x78, 0x20, 0x3d, 0x20, 0x31, 0x0a])
  tmp <- evalIO getTemporaryDirectory
  (path, handle) <- evalIO (openBinaryTempFile tmp "latin1.hs")
  evalIO (B.hPut handle bytes >> hClose handle)
  (encoding, source) <- evalIO (readSourceFileEncoded path)
  evalIO (removeFile path)
  encoding === Latin1
  loaded <- evalIO (loadProject ".")
  project <- either (const failure) pure loaded
  interpreters <- evalIO (projectInterpreters project)
  (lang, profile) <- maybe failure pure (profileForPath (configLanguages (projectConfig project)) "x.hs")
  interpreter <- case Map.lookup lang interpreters of
    Just (Right i) -> pure i
    _ -> failure
  g <- either (const failure) (pure . builtGreen) (greenOfText interpreter lang profile "x.hs" "x.hs" source)
  let text = printIr encoding g
  assert (":encoding :latin-1" `T.isInfixOf` text)
  fmap (\(en, back) -> (en, encodeText en (render back))) (readIr text) === Right (Latin1, bytes)
  assert (encodeText Utf8 (render g) /= bytes)

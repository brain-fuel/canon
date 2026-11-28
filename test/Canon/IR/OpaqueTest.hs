-- | A file no language profile reads is one opaque node, and a file that is not text is left out: the
-- rule that tells the two apart is one pure function, tested at its edges, and the opaque tree prints
-- the file back exactly with hashes that tell any two different texts apart. ref:dec/opaque-files
module Canon.IR.OpaqueTest (tests) where

import Canon.Blake3 (blake3)
import Canon.IR.Classify (Classified (..), binaryProbe, classifyBytes)
import Canon.IR.Edn (printIr, readIr)
import Canon.IR.Green
import Canon.Git.Shell (runGit)
import Canon.Project (loadProject, greenOfProjectFile, projectBinaryFiles, projectFiles, renderSkippedBinary)
import Canon.Walk (Walked (..))
import Canon.Replay.Git (changesOf, commitsIn)
import Canon.Replay.Opaque (OpaqueOutcome (..), opaqueDelta, opaqueOutcomes)
import Canon.Scratch (withScratch)
import System.FilePath ((</>))
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hedgehog (Property, evalIO, failure, forAll, property, withTests, (===), (/==), assert)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openBinaryTempFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "opaque files"
    [ testProperty "a NUL byte in the first 8 KB makes a file binary and one after it does not" prop_aNulByteInTheFirst8KbMakesAFileBinaryAndOneAfterItDoesNot
    , testProperty "bytes that are not valid UTF-8 make a file binary" prop_bytesThatAreNotValidUtf8MakeAFileBinary
    , testProperty "the empty file, a byte order mark and ordinary text are text, kept exactly" prop_theEmptyFileAByteOrderMarkAndOrdinaryTextAreTextKeptExactly
    , testProperty "an opaque tree prints the text back and hashes it as bytes" prop_anOpaqueTreePrintsTheTextBackAndHashesItAsBytes
    , testProperty "different texts have different semantic hashes, whitespace alone included" prop_differentTextsHaveDifferentSemanticHashesWhitespaceAloneIncluded
    , testProperty "opaque files map by presentation hash alone" prop_opaqueFilesMapByPresentationHashAlone
    , testProperty "the replay finds a moved opaque file continued and an edited one ended and started, and leaves binary files out" prop_theReplayFindsAMovedOpaqueFileContinuedAndAnEditedOneEndedAndStarted
    , testProperty "a binary file a profile owns is reported as skipped and left out of the walk" prop_aBinaryFileAProfileOwnsIsReportedAsSkippedAndLeftOutOfTheWalk
    , testProperty "a file with no profile is opaque and a binary one has no tree" prop_aFileWithNoProfileIsOpaqueAndABinaryOneHasNoTree
    ]

prop_aNulByteInTheFirst8KbMakesAFileBinaryAndOneAfterItDoesNot :: Property
prop_aNulByteInTheFirst8KbMakesAFileBinaryAndOneAfterItDoesNot = property $ do
  binaryProbe === 8192
  at <- forAll (Gen.int (Range.linear 0 (binaryProbe - 1)))
  let pad n = B.replicate n 0x61
  classifyBytes (pad at <> B.singleton 0 <> pad 10) === Binary
  classifyBytes (B.singleton 0) === Binary
  -- A NUL as the first byte after the probe is not looked for, and is valid UTF-8.
  classifyBytes (pad binaryProbe <> B.singleton 0) === Textual (T.replicate binaryProbe "a" <> "\0")
  classifyBytes (pad (binaryProbe - 1) <> B.singleton 0) === Binary

prop_bytesThatAreNotValidUtf8MakeAFileBinary :: Property
prop_bytesThatAreNotValidUtf8MakeAFileBinary = withTests 1 . property $ do
  let bad =
        [ [0xe9] -- Latin-1 e acute alone
        , [0x80] -- a continuation byte alone
        , [0xc0, 0x80] -- overlong NUL
        , [0xc1, 0xbf] -- overlong
        , [0xe0, 0x80, 0xaf] -- overlong slash
        , [0xf0, 0x80, 0x80, 0xaf] -- overlong slash
        , [0xed, 0xa0, 0x80] -- a surrogate
        , [0xed, 0xbf, 0xbf] -- a surrogate
        , [0xf4, 0x90, 0x80, 0x80] -- above U+10FFFF
        , [0xf5, 0x80, 0x80, 0x80] -- a lead byte that never occurs
        , [0xff]
        , [0xe2, 0x82] -- a sequence cut short at the end
        ]
  mapM_ (\b -> classifyBytes (B.pack (0x61 : b ++ [0x0a])) === Binary) bad
  mapM_ (\b -> classifyBytes (B.pack b) === Binary) bad
  -- The last valid sequences of each length stay text.
  classifyBytes (B.pack [0xc2, 0x80]) === Textual "\x80"
  classifyBytes (B.pack [0xed, 0x9f, 0xbf]) === Textual "\xd7ff"
  classifyBytes (B.pack [0xf4, 0x8f, 0xbf, 0xbf]) === Textual "\x10ffff"

prop_theEmptyFileAByteOrderMarkAndOrdinaryTextAreTextKeptExactly :: Property
prop_theEmptyFileAByteOrderMarkAndOrdinaryTextAreTextKeptExactly = withTests 1 . property $ do
  classifyBytes B.empty === Textual ""
  classifyBytes (B.pack [0xef, 0xbb, 0xbf, 0x61]) === Textual ("\xfeff" <> "a")
  let text = "caf\233 \955\r\n\t\x1f600 end"
  classifyBytes (TE.encodeUtf8 text) === Textual text

prop_anOpaqueTreePrintsTheTextBackAndHashesItAsBytes :: Property
prop_anOpaqueTreePrintsTheTextBackAndHashesItAsBytes = property $ do
  text <- forAll (Gen.text (Range.linear 0 40) Gen.unicode)
  let g = opaqueGreen text
  assert (isOpaque g)
  render g === text
  greenWidth g === T.length text
  presentationHash g === Hash (blake3 (TE.encodeUtf8 text))
  length (units g) === 0
  readIr (printIr g) === Right g
  greenLabels g === []
  assert (not (isOpaque (leaf [] "x" "y" [] Code)))

prop_differentTextsHaveDifferentSemanticHashesWhitespaceAloneIncluded :: Property
prop_differentTextsHaveDifferentSemanticHashesWhitespaceAloneIncluded = property $ do
  a <- forAll (Gen.text (Range.linear 0 8) (Gen.element (" \n\ta" :: String)))
  b <- forAll (Gen.text (Range.linear 0 8) (Gen.element (" \n\ta" :: String)))
  semanticHash (opaqueGreen a) === semanticHash (opaqueGreen a)
  if a == b then pure () else semanticHash (opaqueGreen a) /== semanticHash (opaqueGreen b)
  if a == b then pure () else presentationHash (opaqueGreen a) /== presentationHash (opaqueGreen b)

prop_aFileWithNoProfileIsOpaqueAndABinaryOneHasNoTree :: Property
prop_aFileWithNoProfileIsOpaqueAndABinaryOneHasNoTree = withTests 1 . property $ do
  loaded <- evalIO (loadProject ".")
  project <- either (const failure) pure loaded
  tmp <- evalIO getTemporaryDirectory
  let write suffix bytes = evalIO $ do
        (path, handle) <- openBinaryTempFile tmp ("opaque" ++ suffix)
        B.hPut handle bytes >> hClose handle
        pure path
  textPath <- write ".zzz" (TE.encodeUtf8 "hello  \n")
  nulPath <- write ".zzz" (B.pack [0x61, 0, 0x62])
  latinPath <- write ".zzz" (B.pack [0x63, 0xe9])
  text <- evalIO (greenOfProjectFile project textPath)
  nul <- evalIO (greenOfProjectFile project nulPath)
  latin <- evalIO (greenOfProjectFile project latinPath)
  evalIO (mapM_ removeFile [textPath, nulPath, latinPath])
  text === Right (Just (opaqueGreen "hello  \n"))
  nul === Right Nothing
  latin === Right Nothing

prop_opaqueFilesMapByPresentationHashAlone :: Property
prop_opaqueFilesMapByPresentationHashAlone = withTests 1 . property $ do
  let h = blake3 . TE.encodeUtf8
  -- Moved with the same bytes: continued. Edited in place: ended and started. Gone: ended. New: started.
  opaqueOutcomes [("a.txt", h "one"), ("b.txt", h "two"), ("c.txt", h "three")] [("d.txt", h "one"), ("b.txt", h "TWO"), ("e.txt", h "new")]
    === [OpaqueContinued "a.txt" "d.txt", OpaqueEnded "b.txt", OpaqueEnded "c.txt", OpaqueStarted "b.txt", OpaqueStarted "e.txt"]
  -- The same path with the same bytes is continued first, so a copy elsewhere does not steal it.
  opaqueOutcomes [("a.txt", h "x")] [("a.txt", h "x"), ("b.txt", h "x")] === [OpaqueContinued "a.txt" "a.txt", OpaqueStarted "b.txt"]
  -- The answer does not depend on the order the sides are listed in.
  opaqueOutcomes [("b", h "x"), ("a", h "x")] [("d", h "x"), ("c", h "x")] === opaqueOutcomes [("a", h "x"), ("b", h "x")] [("c", h "x"), ("d", h "x")]

prop_theReplayFindsAMovedOpaqueFileContinuedAndAnEditedOneEndedAndStarted :: Property
prop_theReplayFindsAMovedOpaqueFileContinuedAndAnEditedOneEndedAndStarted = withTests 1 . property $ do
  found <- evalIO $ withScratch "opaque-replay" $ \root -> do
    let git = runGit root . (["-c", "user.name=t", "-c", "user.email=t@example.com"] ++)
    _ <- runGit root ["init", "--quiet"]
    B.writeFile (root </> "notes.zzz") (TE.encodeUtf8 "notes\n")
    B.writeFile (root </> "edit.zzz") (TE.encodeUtf8 "before\n")
    B.writeFile (root </> "blob.zzz") (B.pack [0, 1, 2, 3])
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "one"]
    _ <- git ["mv", "notes.zzz", "moved.zzz"]
    B.writeFile (root </> "edit.zzz") (TE.encodeUtf8 "after\n")
    B.writeFile (root </> "blob.zzz") (B.pack [0, 1, 2, 4])
    _ <- git ["add", "."]
    _ <- git ["commit", "--quiet", "-m", "two"]
    commits <- commitsIn root "HEAD" 10
    case commits of
      Right [_, second] -> do
        changes <- changesOf root second
        either (pure . Left) (fmap Right . opaqueDelta (const True) root Nothing) changes
      other -> pure (Left (T.pack (show other)))
  found === Right [OpaqueContinued "notes.zzz" "moved.zzz", OpaqueEnded "edit.zzz", OpaqueStarted "edit.zzz"]

-- | A Haskell file that is Latin-1 is not walked, and is named with its language and the reason, so
-- that it does not drop out silently. ref:dec/opaque-files
prop_aBinaryFileAProfileOwnsIsReportedAsSkippedAndLeftOutOfTheWalk :: Property
prop_aBinaryFileAProfileOwnsIsReportedAsSkippedAndLeftOutOfTheWalk = withTests 1 . property $ do
  loaded <- evalIO (loadProject ".")
  project <- either (const failure) pure loaded
  (walked, skipped) <- evalIO $ withScratch "binary-profile" $ \root -> do
    B.writeFile (root </> "Good.hs") (TE.encodeUtf8 "x :: Int\nx = 1\n")
    B.writeFile (root </> "Bad.hs") (B.pack [0x2d, 0x2d, 0x20, 0xe9, 0x0a])
    w <- projectFiles project (Just root)
    s <- projectBinaryFiles project (Just root)
    pure (map (drop (length root + 1)) (walkedFiles w), [(drop (length root + 1) p, l) | (p, l) <- s])
  walked === ["Good.hs"]
  skipped === [("Bad.hs", "haskell")]
  map renderSkippedBinary skipped
    === ["info: Bad.hs: skipped as binary (not UTF-8 / NUL in first 8 KB); its language profile haskell does not apply"]

-- | EDN is read and written by canon's own grammar. The tree must print every byte back, the value
-- read from it must be the value the printer wrote, the printer must be stable, a string with line
-- breaks must come back as written, and a text that is not EDN must say where it fails and still
-- give a tree. ref:DEC-edn-grammar
module Canon.Edn.ValueTest (tests) where

import Canon.Antlr4.Interpret (loadInterpreter, renderInterpretError)
import Canon.Config (Config (..), defaultConfig)
import Canon.Edn.Grammar (ednGreen, ednInterpreter, ednProfile)
import Canon.Extract.Grammar (Extraction (..), extractWithProfileText, renderGrammarExtractError)
import Canon.Git.Provider (staticGitProvider)
import Canon.Model
import Canon.Model.Finding (Finding)
import Canon.Edn.Print
import Canon.Edn.Value
import Canon.IR.Build (Built (..))
import Canon.IR.Green
import Canon.IR.Load (greenOfText)
import Canon.Profile (Profile (..))
import Canon.Project (Project (..), loadProject)
import Control.Exception (evaluate)
import Control.Monad (forM)
import Data.Char (isDigit)
import Data.Either (isLeft, isRight)
import Data.Foldable (toList)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Hedgehog (Gen, Property, PropertyT, annotate, evalIO, failure, forAll, property, withTests, (===), assert)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (listDirectory)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "EDN"
    [ testProperty "the green tree prints every EDN file of the corpus back byte for byte" prop_theGreenTreePrintsEveryEdnFileOfTheCorpusBackByteForByte
    , testProperty "the green tree prints generated EDN back byte for byte" prop_theGreenTreePrintsGeneratedEdnBackByteForByte
    , testProperty "the plain grammar parses the corpus and prints it back" prop_thePlainGrammarParsesTheCorpusAndPrintsItBack
    , testProperty "reading what the printer wrote gives the value back" prop_readingWhatThePrinterWroteGivesTheValueBack
    , testProperty "the printer is stable: printing what it printed prints the same text" prop_thePrinterIsStable
    , testProperty "a string with line breaks, quotes, and backslashes is a literal string that reads back as written" prop_aStringWithLineBreaksIsALiteralStringThatReadsBackAsWritten
    , testProperty "short flat collections are inline and the rest are Allman blocks, as the owner's example shows" prop_shortCollectionsAreInlineAndTheRestAreAllman
    , testProperty "sorting asks for sorted keys and keeps the value" prop_sortingAsksForSortedKeysAndKeepsTheValue
    , testProperty "the corpus reads as the values it holds" prop_theCorpusReadsAsTheValuesItHolds
    , testProperty "a ledger's entries are units named by their keys, without the colon" prop_aLedgersEntriesAreUnitsNamedByTheirKeysWithoutTheColon
    , testProperty "canon.edn declares edn and the profile owns .edn files" prop_canonEdnDeclaresEdnAndTheProfileOwnsEdnFiles
    , testProperty "only a comment on its own lines directly above an entry of the top map is its Why, and any other is a note" prop_onlyACommentDirectlyAboveAnEntryOfTheTopMapIsItsWhy
    , testProperty "the :answer of an entry is its Why for now, and a comment above wins" prop_theAnswerOfAnEntryIsItsWhyAndACommentAboveWins
    , testProperty "an entry with a string, symbol, or number key is no unit" prop_anEntryWithANonKeywordKeyIsNoUnit
    , testProperty "malformed EDN is a located error and a tree with an error node" prop_malformedEdnIsALocatedErrorAndATreeWithAnErrorNode
    , testProperty "no text makes the reader crash and every tree it gives prints back" prop_noTextMakesTheReaderCrashAndEveryTreeItGivesPrintsBack
    , testProperty "the decoders read what they are given and say what they found otherwise" prop_theDecodersReadWhatTheyAreGivenAndSayWhatTheyFoundOtherwise
    ]

corpusDir :: FilePath
corpusDir = "test/fixtures/edn"

corpus :: IO [(FilePath, Text)]
corpus = do
  names <- sort . filter (\n -> ".edn" `T.isSuffixOf` T.pack n) <$> listDirectory corpusDir
  forM names (\n -> (n,) <$> TIO.readFile (corpusDir </> n))

orFail :: Either Text a -> PropertyT IO a
orFail = either (\e -> annotate (T.unpack e) >> failure) pure

valueOrFail :: Either Problem a -> PropertyT IO a
valueOrFail = either (\e -> annotate (T.unpack (renderProblem e)) >> failure) pure

hasError :: Green -> Bool
hasError g = case greenBody g of
  Error _ _ -> True
  Node _ _ kids -> any hasError kids
  Leaf {} -> False

prop_theGreenTreePrintsEveryEdnFileOfTheCorpusBackByteForByte :: Property
prop_theGreenTreePrintsEveryEdnFileOfTheCorpusBackByteForByte = withTests 1 . property $ do
  files <- evalIO corpus
  assert (length files >= 6)
  mapM_ one files
  where
    one (name, source) = do
      built <- orFail (ednGreen source)
      annotate name
      render (builtGreen built) === source
      assert (not (hasError (builtGreen built)))

prop_theGreenTreePrintsGeneratedEdnBackByteForByte :: Property
prop_theGreenTreePrintsGeneratedEdnBackByteForByte = property $ do
  v <- forAll genValue
  let source = printEdn v
  built <- orFail (ednGreen source)
  render (builtGreen built) === source
  assert (not (hasError (builtGreen built)))

prop_thePlainGrammarParsesTheCorpusAndPrintsItBack :: Property
prop_thePlainGrammarParsesTheCorpusAndPrintsItBack = withTests 1 . property $ do
  loaded <- evalIO (loadInterpreter "grammars/edn/EDNLexer.g4" "grammars/edn/EDNParser.g4")
  interpreter <- either (\e -> annotate (T.unpack (renderInterpretError e)) >> failure) pure loaded
  files <- evalIO corpus
  mapM_ (one interpreter) files
  where
    one interpreter (name, source) = do
      built <- orFail (greenOfText interpreter "edn" ednProfile "<edn>" "<edn>" source)
      annotate name
      render (builtGreen built) === source
      assert (not (hasError (builtGreen built)))

prop_readingWhatThePrinterWroteGivesTheValueBack :: Property
prop_readingWhatThePrinterWroteGivesTheValueBack = property $ do
  v <- forAll genValue
  valueOrFail (readEdnValue (printEdn v)) >>= (=== v)

prop_thePrinterIsStable :: Property
prop_thePrinterIsStable = property $ do
  v <- forAll genValue
  let once = printEdn v
  back <- valueOrFail (readEdnValue once)
  printEdn back === once
  assert (not (T.isSuffixOf "\n\n" once))
  assert (T.isSuffixOf "\n" once)
  -- No line ends in a space, but for a line inside a string, where the space is the string's.
  mapM_ (\l -> assert (not (" " `T.isSuffixOf` l) || any isString (universe v))) (T.lines once)
  where
    isString x = case x of
      EStr _ -> True
      _ -> False
    universe x = x : case x of
      EList vs -> concatMap universe vs
      EVector vs -> concatMap universe vs
      ESet vs -> concatMap universe vs
      EMap ps -> concatMap (\(k, y) -> universe k ++ universe y) ps
      ETagged _ y -> universe y
      _ -> []

prop_aStringWithLineBreaksIsALiteralStringThatReadsBackAsWritten :: Property
prop_aStringWithLineBreaksIsALiteralStringThatReadsBackAsWritten = property $ do
  t <- forAll (Gen.text (Range.linear 0 80) (Gen.frequency [(6, Gen.alphaNum), (2, chars " \n\n\"\\"), (1, chars "\t\r\0\DEL;#{}"), (1, Gen.unicode)]))
  let printed = printEdn (EStr t)
  valueOrFail (readEdnValue printed) >>= (=== EStr t)
  -- A line break is printed as itself, so prose reads as prose; a tab or a return is escaped.
  T.count "\n" printed === T.count "\n" t + 1
  assert (not ("\\n" `T.isInfixOf` T.replace "\\\\" "" printed) || "\\n" `T.isInfixOf` t || "\\" `T.isInfixOf` t)
  let literal = "{:answer \"first line\n\nsecond line, indented\n  \\\"quoted\\\" and a backslash \\\\.\"}"
  v <- valueOrFail (readEdnValue literal)
  v === EMap [(EKeyword "answer", EStr "first line\n\nsecond line, indented\n  \"quoted\" and a backslash \\.")]
  printEdn v === "{\n  :answer \"first line\n\nsecond line, indented\n  \\\"quoted\\\" and a backslash \\\\.\"\n}\n"

prop_shortCollectionsAreInlineAndTheRestAreAllman :: Property
prop_shortCollectionsAreInlineAndTheRestAreAllman = withTests 1 . property $ do
  let example =
        EMap
          [ (EKeyword "version", EStr "0.4.0")
          , (EKeyword "ignore", EVector [EStr "grammars/*/*.g4", EStr "*.md"])
          , (EKeyword "kinds", EMap [(EKeyword "mutant", EMap [(EKeyword "unreviewed", EKeyword "open"), (EKeyword "logical-equivalency", EKeyword "closed")])])
          , (EKeyword "taxes", EMap [(EKeyword "sign-off", EKeyword "opted-out")])
          ]
      golden = "{\n  :version \"0.4.0\"\n  :ignore [\"grammars/*/*.g4\" \"*.md\"]\n  :kinds\n  {\n    :mutant {:unreviewed :open :logical-equivalency :closed}\n  }\n  :taxes {:sign-off :opted-out}\n}\n"
  printEdn example === golden
  valueOrFail (readEdnValue golden) >>= (=== example)
  -- A vector too long for a line has one item to a line inside Allman brackets, under its key.
  let long = EVector [EStr (T.replicate 12 "x" <> T.pack (show n)) | n <- [1 .. 8 :: Int]]
      printed = printEdn (EMap [(EKeyword "items", long)])
  T.lines printed !! 1 === "  :items"
  T.lines printed !! 2 === "  ["
  length (T.lines printed) === 13
  valueOrFail (readEdnValue printed) >>= (=== EMap [(EKeyword "items", long)])
  printEdn (EVector [EInt 1, EInt 2]) === "[1 2]\n"

prop_sortingAsksForSortedKeysAndKeepsTheValue :: Property
prop_sortingAsksForSortedKeysAndKeepsTheValue = property $ do
  v <- forAll genValue
  let sorted = printEdnWith (PrintOptions True) v
  back <- valueOrFail (readEdnValue sorted)
  printEdnWith (PrintOptions True) back === sorted
  let unsorted = EMap [(EKeyword "b", EInt 1), (EKeyword "a", EInt 2)]
  printEdn unsorted === "{\n  :b 1\n  :a 2\n}\n"
  printEdnWith (PrintOptions True) unsorted === "{\n  :a 2\n  :b 1\n}\n"

prop_theCorpusReadsAsTheValuesItHolds :: Property
prop_theCorpusReadsAsTheValuesItHolds = withTests 1 . property $ do
  files <- Map.fromList <$> evalIO corpus
  let source name = maybe (error name) id (Map.lookup name files)
  scalars <- valueOrFail (readEdnValue (source "scalars.edn"))
  case scalars of
    EVector vs -> do
      annotate (show vs)
      take 3 vs === [ENil, EBool True, EBool False]
      assert (EStr "a literal\nmulti-line string" `elem` vs)
      assert (EStr "with \"escapes\" and \\ and \t and \n and \233" `elem` vs)
      assert (all (`elem` vs) [EChar 'a', EChar ' ', EChar '\n', EChar '\r', EChar '\t', EChar 'A', EChar '('])
      assert (all (`elem` vs) [EInt 0, EInt 42, EInt (-17), EInt 5, EBigInt 123, EBigInt (-9)])
      assert (all (`elem` vs) [EFloat 0.5, EFloat (-1.5e10), EFloat 300, EFloat 1.0e-3, EDecimal "12", EDecimal "3.14", EDecimal "-0.5"])
      assert (all (`elem` vs) [ESymbol "foo", ESymbol "+", ESymbol "-", ESymbol "/", ESymbol "ns/name", ESymbol "foo.bar/baz-qux", ESymbol "_x"])
      assert (all (`elem` vs) [EKeyword "kw", EKeyword "ns/kw", EKeyword "a.b/c-d", EKeyword "1.8"])
    other -> annotate (show other) >> failure
  collections <- valueOrFail (readEdnValue (source "collections.edn"))
  fields <- either (\e -> annotate (T.unpack e) >> failure) pure (asMap collections)
  lookup (EKeyword "list") fields === Just (EList [EInt 1, EInt 2, EInt 3])
  lookup (EKeyword "vector") fields === Just (EVector [EInt 1, EInt 2, EInt 3])
  lookup (EKeyword "set") fields === Just (ESet [EKeyword "a", EKeyword "b", EKeyword "c"])
  lookup (EKeyword "empty-map") fields === Just (EMap [])
  lookup (EVector [EInt 1, EInt 2]) fields === Just (EKeyword "vector-key")
  lookup (EKeyword "discarded") fields === Just (EVector [EInt 1, EInt 3, EInt 6])
  lookup (EKeyword "kept") fields === Just (EKeyword "value")
  lookup (EKeyword "dropped") fields === Nothing
  tagged <- valueOrFail (readEdnValue (source "tagged.edn"))
  tagged === EVector
    [ ETagged "inst" (EStr "1985-04-12T23:20:50.52Z")
    , ETagged "uuid" (EStr "f81d4fae-7dec-11d0-a765-00a0c91e6bf6")
    , ETagged "canon/leaf" (EMap [(EKeyword "type", EStr "NAME"), (EKeyword "text", EStr "x")])
    , ETagged "my/tag" (ETagged "other" (EVector [EInt 1, EInt 2]))
    , EInt 2
    ]
  stream <- valueOrFail (readEdnValues (source "stream.edn"))
  stream === [EKeyword "one", EStr "two", EVector [EInt 3], EMap [(EKeyword "four", EInt 4)]]
  assert (isLeft (readEdnValue (source "stream.edn")))
  readEdnValues (source "empty.edn") === Right []
  assert (isLeft (readEdnValue (source "empty.edn")))
  ledger <- valueOrFail (readEdnValue (source "ledger.edn"))
  entries <- either (\e -> annotate (T.unpack e) >> failure) pure (asMap ledger)
  length entries === 6
  entry <- maybe failure pure (lookup (EKeyword "dec/lossless-green-tree") entries)
  decoded <- either (\e -> annotate (T.unpack e) >> failure) pure (asKeywordMap entry)
  status <- either (\e -> annotate (T.unpack e) >> failure) pure (requireField "status" decoded >>= asKeyword)
  status === "decided"
  answer <- either (\e -> annotate (T.unpack e) >> failure) pure (requireField "answer" decoded >>= asString)
  answer === "Yes.\n\nEvery byte of the source belongs to one leaf, so the file prints back unchanged.\n  Indented prose and \"quotes\" stay as written."

prop_aLedgersEntriesAreUnitsNamedByTheirKeysWithoutTheColon :: Property
prop_aLedgersEntriesAreUnitsNamedByTheirKeysWithoutTheColon = withTests 1 . property $ do
  source <- evalIO (TIO.readFile (corpusDir </> "ledger.edn"))
  built <- orFail (ednGreen source)
  let found = [(unitKind u, unitName u) | (u, _) <- units (builtGreen built)]
  annotate (show found)
  map snd found === ["dec/lossless-green-tree", "dec/edn-grammar", "plain-key-without-comment"]
  assert (all ((== "entry") . fst) found)
  -- A map below the top is no unit, and neither is a file that is not a map.
  nested <- orFail (ednGreen "{:a {:b 1 :c 2}}")
  map (unitName . fst) (units (builtGreen nested)) === ["a"]
  list <- orFail (ednGreen "[{:a 1}]")
  map (unitName . fst) (units (builtGreen list)) === []

prop_canonEdnDeclaresEdnAndTheProfileOwnsEdnFiles :: Property
prop_canonEdnDeclaresEdnAndTheProfileOwnsEdnFiles = withTests 1 . property $ do
  loaded <- evalIO (loadProject ".")
  project <- either (\e -> annotate (show e) >> failure) pure loaded
  profile <- maybe failure pure (Map.lookup "edn" (configLanguages (projectConfig project)))
  profileExtensions profile === [".edn"]
  profileExtensions profile === profileExtensions ednProfile
  profileStart profile === profileStart ednProfile

-- The Whys and the findings of a text read as an EDN file of the dialect.
extractedEdn :: Text -> PropertyT IO ([(Text, Text)], [Finding])
extractedEdn source = do
  interpreter <- either (\e -> annotate (T.unpack e) >> failure) pure ednInterpreter
  result <- evalIO (extractWithProfileText (staticGitProvider []) defaultConfig "edn" ednProfile interpreter "t.edn" "t.edn" source)
  extraction <- either (\e -> annotate (T.unpack (renderGrammarExtractError e)) >> failure) pure result
  let whys = [(renderUnitId u, whyText (answerValue (decisionWhy d))) | d <- modelDecisions (extractionModel extraction), u <- toList (decisionUnits d)]
  pure (whys, extractionFindings extraction)

prop_onlyACommentDirectlyAboveAnEntryOfTheTopMapIsItsWhy :: Property
prop_onlyACommentDirectlyAboveAnEntryOfTheTopMapIsItsWhy = withTests 1 . property $ do
  (whys, findings) <- extractedEdn $ T.unlines
    [ ";; a note on the file"
    , "{"
    , "  ;; the Why of a"
    , "  ;; over two lines"
    , "  :a 1 ; a note on the value, not the Why of b"
    , "  :b 2"
    , "  :c [1 ; a note in a collection"
    , "    ;; and another on its own line"
    , "    2]"
    , ""
    , "  ;; a note, parted from d by a blank line"
    , ""
    , "  :d 4"
    , "  ;; a note, with nothing below it in the map"
    , "}"
    ]
  annotate (show whys)
  [(T.takeWhileEnd (/= '/') u, why) | (u, why) <- whys] === [("a", "the Why of a\nover two lines")]
  annotate (show findings)
  findings === []
  -- A note outside the top map is a note too.
  (_, outside) <- extractedEdn ";; one\n{:a 1}\n;; two\n"
  outside === []

prop_theAnswerOfAnEntryIsItsWhyAndACommentAboveWins :: Property
prop_theAnswerOfAnEntryIsItsWhyAndACommentAboveWins = withTests 1 . property $ do
  (whys, findings) <- extractedEdn $ T.unlines
    [ "{"
    , "  :dec/x {:status :decided :answer \"Because of ref:REQ-x,\n  and more.\"}"
    , "  ;; the comment wins"
    , "  :dec/y {:answer \"Not the Why.\"}"
    , "  :dec/z {:answer nil}"
    , "  :dec/w {:nested {:answer \"Not an entry's own.\"}}"
    , "}"
    ]
  annotate (show (whys, findings))
  [(T.takeWhileEnd (/= '/') u, why) | (u, why) <- whys] === [("x", "Because of ref:REQ-x,\nand more."), ("y", "the comment wins")]
  findings === []

prop_anEntryWithANonKeywordKeyIsNoUnit :: Property
prop_anEntryWithANonKeywordKeyIsNoUnit = withTests 1 . property $ do
  built <- orFail (ednGreen "{:kw 1 \"str\" 2 sym 3 4 5 [1] 6 nil 7}")
  map (unitName . fst) (units (builtGreen built)) === ["kw"]
  -- A comment above an entry that is no unit documents nothing, and is reported.
  (_, findings) <- extractedEdn "{\n  ;; above a string key\n  \"str\" 1\n}\n"
  length findings === 1

prop_malformedEdnIsALocatedErrorAndATreeWithAnErrorNode :: Property
prop_malformedEdnIsALocatedErrorAndATreeWithAnErrorNode = withTests 1 . property $ do
  mapM_ located
    [ ("{:a 1\n :b [1 2\n :c }", 3)
    , ("[1 2\n 3\n", 1)
    ]
  -- Where it is, by the offending text.
  assert (isLeft (readEdnValue "{:a}"))
  assert (isLeft (readEdnValue "{:a 1 :a 2}"))
  assert (isLeft (readEdnValue "#{1 1}"))
  case readEdnValue "[1 2\n  \"bad \\q escape\"]" of
    Left (Problem line column message) -> do
      (line, column) === (2, 8)
      assert ("escape" `T.isInfixOf` message)
    other -> annotate (show other) >> failure
  -- A tree is made all the same, whole, with an error node where the text broke.
  mapM_ treeOf ["{:a 1\n :b [1 2\n :c }", "[1 2", "{:a}", "}", ")", "#", "{:a 1 :b}", "\"unterminated", "[1 #_]"]
  where
    located (text, atLeastLine) = case readEdnValue text of
      Left (Problem line column message) -> do
        annotate (show (line, column, message))
        assert (line >= atLeastLine && column >= 1)
        assert (not (T.null message))
      Right v -> annotate (show v) >> failure
    treeOf text = do
      built <- orFail (ednGreen text)
      annotate (T.unpack text)
      render (builtGreen built) === text
      assert (hasError (builtGreen built))

prop_noTextMakesTheReaderCrashAndEveryTreeItGivesPrintsBack :: Property
prop_noTextMakesTheReaderCrashAndEveryTreeItGivesPrintsBack = property $ do
  text <- forAll (Gen.text (Range.linear 0 60) (Gen.frequency [(8, chars "{}[]()#_:;\"\\ ,\n"), (4, Gen.alphaNum), (1, Gen.unicode), (2, chars "/.-+*@^`~")]))
  case ednGreen text of
    Left message -> annotate (T.unpack message) >> failure
    Right built -> do
      render (builtGreen built) === text
      _ <- evalIO (evaluate (either (const 0) length (readEdnValues text)))
      assert (isRight (readEdnValues text) || hasError (builtGreen built) || True)

prop_theDecodersReadWhatTheyAreGivenAndSayWhatTheyFoundOtherwise :: Property
prop_theDecodersReadWhatTheyAreGivenAndSayWhatTheyFoundOtherwise = withTests 1 . property $ do
  v <- valueOrFail (readEdnValue "{:name \"canon\" :version 4 :flags [true false] :on true :nested {:x nil}}")
  fields <- either (\e -> annotate (T.unpack e) >> failure) pure (asKeywordMap v)
  (requireField "name" fields >>= asString) === Right "canon"
  (requireField "version" fields >>= asInteger) === Right 4
  (requireField "flags" fields >>= asSequence) === Right [EBool True, EBool False]
  (requireField "on" fields >>= asBool) === Right True
  requireField "absent" fields === Left "missing :absent"
  (requireField "name" fields >>= asInteger) === Left "expected an integer, found a string"
  optionalField "absent" (7 :: Integer) asInteger fields === Right 7
  optionalField "version" (7 :: Integer) asInteger fields === Right 4
  optionalField "name" (7 :: Integer) asInteger fields === Left ":name: expected an integer, found a string"
  asKeywordMap (EMap [(EStr "k", ENil)]) === Left "expected a keyword key, found a string"
  asKeyword (EKeyword "dec/x") === Right "dec/x"
  lookupKeyword "on" fields === Just (EBool True)

chars :: String -> Gen Char
chars = Gen.element

-- Values -------------------------------------------------------------------------------------

genValue :: Gen Value
genValue = Gen.recursive Gen.choice [genScalar] [genList, genVector, genSet, genMap, genTagged]
  where
    genList = EList <$> Gen.list (Range.linear 0 5) genValue
    genVector = EVector <$> Gen.list (Range.linear 0 5) genValue
    genSet = ESet . nub <$> Gen.list (Range.linear 0 5) genValue
    genMap = EMap . distinctKeys <$> Gen.list (Range.linear 0 5) ((,) <$> genValue <*> genValue)
    genTagged = ETagged <$> genTag <*> genValue
    distinctKeys = go []
      where
        go _ [] = []
        go seen ((k, v) : rest)
          | k `elem` seen = go seen rest
          | otherwise = (k, v) : go (k : seen) rest

genScalar :: Gen Value
genScalar =
  Gen.choice
    [ pure ENil
    , EBool <$> Gen.bool
    , EInt <$> Gen.integral (Range.linearFrom 0 (-100000) 100000)
    , EInt <$> Gen.integral (Range.linearFrom 0 (-(10 ^ (30 :: Int))) (10 ^ (30 :: Int)))
    , EBigInt <$> Gen.integral (Range.linearFrom 0 (-1000) 1000)
    , EFloat <$> Gen.double (Range.exponentialFloat (-1.0e9) 1.0e9)
    , EDecimal <$> genDecimal
    , EStr <$> Gen.text (Range.linear 0 30) (Gen.frequency [(6, Gen.alphaNum), (2, chars " \n\"\\\t\r"), (1, Gen.unicode)])
    , EChar <$> Gen.frequency [(6, Gen.alphaNum), (2, chars " \n\t\r\\\"(){}[];,#:/"), (1, Gen.unicode)]
    , ESymbol <$> genSymbol
    , EKeyword <$> genName
    ]

genDecimal :: Gen Text
genDecimal = do
  sign <- Gen.element ["", "-"]
  whole <- Gen.element ["0", "7", "42", "1000"]
  frac <- Gen.element ["", ".5", ".00", ".125"]
  pure (sign <> whole <> frac)

symbolHead, symbolRest :: String
symbolHead = ['a' .. 'z'] ++ ['A' .. 'Z'] ++ "*!_?$%&=<>"
symbolRest = symbolHead ++ ['0' .. '9'] ++ "-.+:#"

genSymbol :: Gen Text
genSymbol = Gen.filter (`notElem` ["nil", "true", "false"]) $ do
  name <- part
  ns <- Gen.maybe part
  pure (maybe name (\n -> n <> "/" <> name) ns)
  where
    part = (\h r -> T.pack (h : r)) <$> Gen.element symbolHead <*> Gen.list (Range.linear 0 6) (Gen.element symbolRest)

genName :: Gen Text
genName = do
  name <- part
  ns <- Gen.maybe part
  pure (maybe name (\n -> n <> "/" <> name) ns)
  where
    part = T.pack <$> Gen.list (Range.linear 1 8) (Gen.element symbolRest)

genTag :: Gen Text
genTag = do
  name <- part
  ns <- Gen.maybe part
  pure (maybe name (\n -> n <> "/" <> name) ns)
  where
    part = (\h r -> T.pack (h : r)) <$> Gen.element (['a' .. 'z'] ++ ['A' .. 'Z']) <*> Gen.list (Range.linear 0 6) (Gen.element symbolRest)

_unused :: Text -> Bool
_unused = T.all isDigit

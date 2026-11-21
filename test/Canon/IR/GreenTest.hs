-- | The lossless tree must print every file back byte for byte, and its hashes must separate what
-- a reader changes from what a reformatter does: reformatting and renaming a unit leave the semantic
-- hash alone, an alpha-rename of a local leaves the shape hash alone, and each changes the
-- presentation hash. ref:DEC-lossless-green-tree ref:DEC-ir-hash-encoding
module Canon.IR.GreenTest (tests) where

import Canon.Antlr4.Interpret (Interpreter, readSourceFile)
import Canon.Config (Config (..))
import Canon.IR.Build (Built (..), UnitSpan (..))
import Canon.IR.Green
import Canon.IR.Load (greenOfText)
import Canon.IR.Red
import Canon.Project (Project (..), loadProject, projectFiles, projectInterpreters)
import Canon.Profile (Profile, profileForPath)
import Canon.Walk (Walked (..), findSupportedFiles)
import Control.Monad (filterM, forM)
import Control.Exception (evaluate)
import Data.List (nub, sort, sortOn)
import System.CPUTime (getCPUTime)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as T
import Hedgehog (Gen, Property, PropertyT, annotate, discard, evalIO, failure, forAll, property, withTests, (===), (/==), assert)
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import System.Directory (doesFileExist, listDirectory)
import System.FilePath (makeRelative, normalise, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)
import qualified Data.Map.Strict as M

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "lossless tree"
    [ testProperty "the green tree prints every file canon parses back byte for byte" prop_theGreenTreePrintsEveryFileCanonParsesBackByteForByte
    , testProperty "reformatting keeps the semantic hash and changes the presentation hash" prop_reformattingKeepsTheSemanticHashAndChangesThePresentationHash
    , testProperty "renaming a unit keeps its semantic hash" prop_renamingAUnitKeepsItsSemanticHash
    , testProperty "alpha-renaming a unit-local identifier keeps the shape hash and changes the semantic hash" prop_alphaRenamingAUnitLocalIdentifierKeepsTheShapeHashAndChangesTheSemanticHash
    , testProperty "the hashes separate a rename and a reformat from an edit on the design page's example" prop_theHashesSeparateARenameAndAReformatFromAnEditOnTheDesignPagesExample
    , testProperty "a pragma changes the semantic hash and a comment does not" prop_aPragmaChangesTheSemanticHashAndACommentDoesNot
    , testProperty "the red view finds every leaf at its offset and every unit's parents" prop_theRedViewFindsEveryLeafAtItsOffsetAndEveryUnitsParents
    ]

-- | The projects the round trip reads: canon itself and each language sample.
corpusProjects :: IO [FilePath]
corpusProjects = do
  samples <- sort <$> listDirectory "lang_samples"
  withConfig <- filterM (\d -> doesFileExist (d </> "canon.yaml")) ["lang_samples" </> s | s <- samples]
  pure ("." : withConfig)

-- | A file the corpus read: its path, the text it was read as, and its tree or the reason it was not
-- parsed.
data Read' = Read' FilePath Text (Either Text Built) Integer Integer

-- | Picoseconds between two clock readings as milliseconds.
picos :: Integer -> Integer -> Integer
picos from to = (to - from) `div` 1000000000

-- | Every file of a project that a language profile owns, parsed. A project's walk skips its ignored
-- files, so canon's own grammars are added whole.
readProject :: FilePath -> IO [Read']
readProject dir = do
  loaded <- loadProject dir
  case loaded of
    Left _ -> pure []
    Right project -> do
      interpreters <- projectInterpreters project
      walked <- projectFiles project Nothing
      grammars <- if dir == "." then findSupportedFiles [] "grammars" else pure []
      let config = projectConfig project
      fmap concat . forM (nub (walkedFiles walked ++ grammars)) $ \path -> case profileForPath (configLanguages config) path of
        Nothing -> pure []
        Just (lang, profile) -> case Map.lookup lang interpreters of
          Just (Right interpreter) -> do
            source <- readSourceFile path
            t0 <- getCPUTime
            let built = greenOfText interpreter lang profile (makeRelative (normalise dir) (normalise path)) path source
            _ <- evaluate (either (const 0) (T.length . render . builtGreen) built)
            t1 <- getCPUTime
            _ <- evaluate (either (const 0) (length . show . semanticHash . builtGreen) built)
            _ <- evaluate (either (const 0) (length . show . presentationHash . builtGreen) built)
            t2 <- getCPUTime
            pure [Read' path source built (picos t0 t1) (picos t1 t2)]
          _ -> pure []

prop_theGreenTreePrintsEveryFileCanonParsesBackByteForByte :: Property
prop_theGreenTreePrintsEveryFileCanonParsesBackByteForByte = withTests 1 . property $ do
  projects <- evalIO corpusProjects
  results <- evalIO (concat <$> mapM readProject projects)
  let parsed = [(p, s, b) | Read' p s (Right b) _ _ <- results]
      unparsed = [p | Read' p _ (Left _) _ _ <- results]
      differ = [p | (p, s, b) <- parsed, render (builtGreen b) /= s]
      untagged = sum [length (builtUntagged b) | (_, _, b) <- parsed]
      taggedUnits = sum [length (units (builtGreen b)) | (_, _, b) <- parsed]
  let slowest = take 3 (reverse (sortOn (\(_, n, _, _, _) -> n) [(p, T.length s, ms, ms, hs) | Read' p s (Right _) ms hs <- results]))
  evalIO (putStrLn ("largest files: " ++ show [(p, n, "parse+tree ms " ++ show ms, "hash ms " ++ show hs) | (p, n, _, ms, hs) <- slowest]))
  evalIO (putStrLn ("untagged: " ++ show [(p, unitKind (unitSpanUnit u), unitName (unitSpanUnit u)) | (p, _, b) <- parsed, u <- builtUntagged b]))
  evalIO (putStrLn ("round trip: " ++ show (length parsed) ++ " parsed, " ++ show (length unparsed) ++ " not parsed, " ++ show (length differ) ++ " differ; units tagged " ++ show taggedUnits ++ ", untagged " ++ show untagged))
  annotate (unlines (take 20 differ))
  differ === []
  assert (length parsed > 100)

-- | The Haskell files the hash properties edit, small enough to parse many times.
haskellSources :: [FilePath]
haskellSources = ["src/Canon/Span.hs", "src/Canon/Ignore.hs", "src/Canon/Version.hs", "src/Canon/Model/Id.hs", "src/Canon/Attach.hs"]

-- | The Haskell profile and interpreter of canon's own project.
haskell :: PropertyT IO (Interpreter, Profile)
haskell = do
  loaded <- evalIO (loadProject ".")
  project <- either (const failure) pure loaded
  interpreters <- evalIO (projectInterpreters project)
  case (Map.lookup "haskell" interpreters, profileForPath (configLanguages (projectConfig project)) "x.hs") of
    (Just (Right interpreter), Just (_, profile)) -> pure (interpreter, profile)
    _ -> failure

-- | Builds the tree of a Haskell text, or discards the case when it does not parse.
treeOf :: (Interpreter, Profile) -> Text -> PropertyT IO Green
treeOf (interpreter, profile) source = case greenOfText interpreter "haskell" profile "x.hs" "x.hs" source of
  Right built -> pure (builtGreen built)
  Left _ -> discard

-- | An edit that changes only whitespace or comments.
data Edit
  = TrailingSpaces Int Int
  | BlankAfterBlank Int
  | CommentAfterBlank Int Text
  | DocWord Int Text
  deriving (Show)

genEdit :: Gen Edit
genEdit =
  Gen.choice
    [ TrailingSpaces <$> Gen.int (Range.linear 0 400) <*> Gen.int (Range.linear 1 4)
    , BlankAfterBlank <$> Gen.int (Range.linear 0 400)
    , CommentAfterBlank <$> Gen.int (Range.linear 0 400) <*> Gen.text (Range.linear 1 12) Gen.alpha
    , DocWord <$> Gen.int (Range.linear 0 400) <*> Gen.text (Range.linear 1 12) Gen.alpha
    ]

-- | Applies an edit to the lines of a source where it is safe: trailing spaces never go on the last
-- line, where the Haskell lexer's layout tokens change with them; a comment goes only after a blank
-- line and before a line at column zero that is no comment, and a doc word only to a one-line doc
-- comment.
applyEdit :: [Text] -> Edit -> [Text]
applyEdit ls edit = case edit of
  TrailingSpaces i n
    | i < length ls - 1 -> at i (\l -> [l <> T.replicate n " "])
    | otherwise -> ls
  BlankAfterBlank i -> at i (\l -> if T.null (T.strip l) then [l, l] else [l])
  CommentAfterBlank i txt -> case drop i ls of
    (l : next : _) | T.null (T.strip l), Just (c, _) <- T.uncons next, c /= ' ', not ("--" `T.isPrefixOf` next), not ("{-" `T.isPrefixOf` next) -> at i (\x -> [x, "-- " <> txt])
    _ -> ls
  DocWord i txt -> case drop i ls of
    (l : next : _) | "-- | " `T.isPrefixOf` l, not ("--" `T.isPrefixOf` T.strip next) -> at i (\x -> [x <> " " <> txt])
    _ -> ls
  where
    at i f = take i ls ++ concatMap f (take 1 (drop i ls)) ++ drop (i + 1) ls

prop_reformattingKeepsTheSemanticHashAndChangesThePresentationHash :: Property
prop_reformattingKeepsTheSemanticHashAndChangesThePresentationHash = withTests 40 . property $ do
  language <- haskell
  path <- forAll (Gen.element haskellSources)
  edits <- forAll (Gen.list (Range.linear 1 8) genEdit)
  source <- evalIO (readSourceFile path)
  let edited = T.intercalate "\n" (foldl applyEdit (T.splitOn "\n" source) edits)
  before <- treeOf language source
  after <- treeOf language edited
  render after === edited
  if edited == source
    then presentationHash after === presentationHash before
    else do
      presentationHash after /== presentationHash before
      semanticHash after === semanticHash before
      [semanticHash g | (_, g) <- units after] === [semanticHash g | (_, g) <- units before]

-- | A name of the same length as the given one with its first character kept, so that renaming
-- never moves a token and cannot upset layout.
genSameLength :: Text -> Gen Text
genSameLength name = case T.uncons name of
  Just (c, rest) -> (T.cons c) <$> Gen.text (Range.singleton (T.length rest)) Gen.lower
  Nothing -> pure name

-- | Replaces the leaves that spell a token with a new name, by offset, so comments and strings that
-- mention the same word are left alone. It touches only the leaves under the given node.
renameWithin :: Red -> (Text, Text) -> Text -> Text
renameWithin scope (ty, text) new = foldr replace (redSource scope) targets
  where
    targets = [(redTextStart l, T.length text) | l <- redLeaves scope, Leaf lty ltext _ Identifier <- [greenBody (redGreen l)], lty == ty, ltext == text, not (isComment (redGreen l))]
    replace (o, n) s = T.take o s <> new <> T.drop (o + n) s

-- | The identifiers a node's text already holds, so that a fresh name collides with none of them.
taken :: Text -> Text -> Bool
taken source name = name `T.isInfixOf` source

prop_renamingAUnitKeepsItsSemanticHash :: Property
prop_renamingAUnitKeepsItsSemanticHash = withTests 60 . property $ do
  language <- haskell
  path <- forAll (Gen.element haskellSources)
  index <- forAll (Gen.int (Range.linear 0 200))
  source <- evalIO (readSourceFile path)
  before <- treeOf language source
  let root = redRoot path before
      named = [(u, r, key) | (u, r) <- redUnits root, Just key <- [ownName (redGreen r)], T.length (snd key) >= 3]
  case drop (index `mod` max 1 (length named)) named of
    [] -> discard
    ((_, scope, key) : _) -> do
      new <- forAll (genSameLength (snd key))
      if taken source new then discard else pure ()
      let edited = renameWithin scope key new
      after <- treeOf language edited
      let position = length (takeWhile ((/= redOffset scope) . redOffset . snd) (redUnits root))
      annotate (T.unpack (snd key) ++ " -> " ++ T.unpack new)
      case drop position (units after) of
        ((_, g) : _) -> do
          semanticHash g === semanticHash (redGreen scope)
          presentationHash g /== presentationHash (redGreen scope)
        [] -> failure

prop_alphaRenamingAUnitLocalIdentifierKeepsTheShapeHashAndChangesTheSemanticHash :: Property
prop_alphaRenamingAUnitLocalIdentifierKeepsTheShapeHashAndChangesTheSemanticHash = withTests 60 . property $ do
  language <- haskell
  path <- forAll (Gen.element haskellSources)
  index <- forAll (Gen.int (Range.linear 0 400))
  source <- evalIO (readSourceFile path)
  before <- treeOf language source
  let root = redRoot path before
      file = identifierCounts before
      candidates =
        [ (r, key)
        | (_, r) <- redUnits root
        , let g = redGreen r
        , key@(_, text) <- M.keys (identifierCounts g)
        , T.length text >= 3
        , Just key /= ownName g
        , M.lookup key file == M.lookup key (identifierCounts g)
        ]
  case drop (index `mod` max 1 (length candidates)) candidates of
    [] -> discard
    ((scope, key) : _) -> do
      new <- forAll (genSameLength (snd key))
      if taken source new then discard else pure ()
      let edited = renameWithin scope key new
      after <- treeOf language edited
      let position = length (takeWhile ((/= redOffset scope) . redOffset . snd) (redUnits root))
      annotate (T.unpack (snd key) ++ " -> " ++ T.unpack new)
      case drop position (units after) of
        ((_, g) : _) -> do
          shapeHash (identifierCounts after) g === shapeHash file (redGreen scope)
          semanticHash g /== semanticHash (redGreen scope)
        [] -> failure

prop_theRedViewFindsEveryLeafAtItsOffsetAndEveryUnitsParents :: Property
prop_theRedViewFindsEveryLeafAtItsOffsetAndEveryUnitsParents = withTests 5 . property $ do
  language <- haskell
  path <- forAll (Gen.element haskellSources)
  source <- evalIO (readSourceFile path)
  green <- treeOf language source
  let root = redRoot path green
  [T.take (T.length (render (redGreen l))) (T.drop (redOffset l) source) | l <- redLeaves root] === [render (redGreen l) | l <- redLeaves root]
  redEnd root === T.length source
  assert (all (isJust . redParent) (drop 1 (map snd (redUnits root))))

-- | A module of one documented function, as the design page writes it, with the parts the example
-- changes given as arguments.
example :: Text -> Text -> Text -> Text
example name var number =
  T.unlines
    [ "-- | The example module."
    , "module Example where"
    , ""
    , "-- | Doubles a number."
    , name <> " :: Int -> Int"
    , name <> " " <> var <> " = " <> var <> " * " <> number
    ]

prop_theHashesSeparateARenameAndAReformatFromAnEditOnTheDesignPagesExample :: Property
prop_theHashesSeparateARenameAndAReformatFromAnEditOnTheDesignPagesExample = withTests 1 . property $ do
  language <- haskell
  let read' source = do
        g <- treeOf language source
        case [(u, h) | (u, h) <- units g, unitKind u == "function"] of
          [(u, h)] -> pure (g, u, h)
          _ -> annotate "expected one function unit" >> failure
      shapeOf (g, _, h) = shapeHash (identifierCounts g) h
      semanticOf (_, _, h) = semanticHash h
      presentationOf (_, _, h) = presentationHash h
  base@(_, u, _) <- read' (example "double" "x" "2")
  unitName u === "double"
  renamed <- read' (example "twice" "x" "2")
  semanticOf renamed === semanticOf base
  presentationOf renamed /== presentationOf base
  alpha <- read' (example "double" "n" "2")
  shapeOf alpha === shapeOf base
  semanticOf alpha /== semanticOf base
  edited <- read' (example "double" "x" "3")
  semanticOf edited /== semanticOf base
  shapeOf edited /== shapeOf base
  reformatted <- read' (T.replace " * " "   *   " (example "double" "x" "2"))
  semanticOf reformatted === semanticOf base
  presentationOf reformatted /== presentationOf base

-- | A pragma means something to the compiler, so adding, removing or changing one changes the
-- semantic hash of the unit it stands in and of the file, and a comment does neither, though every
-- one of them changes the presentation hash and none loses a byte.
prop_aPragmaChangesTheSemanticHashAndACommentDoesNot :: Property
prop_aPragmaChangesTheSemanticHashAndACommentDoesNot = withTests 1 . property $ do
  language <- haskell
  let withLines extra = T.unlines (extra ++ ["-- | The example module.", "module Example where", "", "-- | Doubles a number."] ++ inlineLine ++ ["double :: Int -> Int", "double x = x * 2"])
      inlineLine = []
      build source = do
        g <- treeOf language source
        render g === source
        case [h | (u, h) <- units g, unitKind u == "function"] of
          [h] -> pure (g, h)
          _ -> annotate "expected one function unit" >> failure
      withInline pragma = T.unlines ["-- | The example module.", "module Example where", "", "-- | Doubles a number.", pragma, "double :: Int -> Int", "double x = x * 2"]
  (plain, plainUnit) <- build (withLines [])
  (language', _) <- build (withLines ["{-# LANGUAGE Strict #-}"])
  semanticHash language' /== semanticHash plain
  (_, inlined) <- build (withInline "{-# INLINE double #-}")
  semanticHash inlined /== semanticHash plainUnit
  (_, noinline) <- build (withInline "{-# NOINLINE double #-}")
  semanticHash noinline /== semanticHash inlined
  (_, renamed) <- build (T.replace "double" "twice" (withInline "{-# INLINE double #-}"))
  semanticHash renamed === semanticHash inlined
  (commented, commentedUnit) <- build (T.replace "Doubles a number." "Doubles any number, twice over." (withLines []))
  semanticHash commented === semanticHash plain
  semanticHash commentedUnit === semanticHash plainUnit
  (_, plainComment) <- build (T.replace "double x" "-- note\ndouble x" (withLines []))
  semanticHash plainComment === semanticHash plainUnit

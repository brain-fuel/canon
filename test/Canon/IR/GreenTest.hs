-- | The lossless tree must print every file back byte for byte, and its hashes must separate what
-- a reader changes from what a reformatter does: reformatting and renaming a unit leave the semantic
-- hash alone, an alpha-rename of a local leaves the shape hash alone, and each changes the
-- presentation hash. ref:dec/lossless-green-tree ref:dec/ir-hash-encoding
module Canon.IR.GreenTest (tests, corpusProjects, Entry (..), corpusPaths, corpusEntry) where

import Canon.Antlr4.Interpret (Interpreter, InterpretError, readSourceFile, renderInterpretError)
import Canon.Config (Config (..))
import Canon.IR.Build (Built (..), UnitSpan (..))
import Canon.IR.Edn (printIr)
import Canon.IR.Green
import Canon.IR.Classify (Classified (..), classifyBytes)
import Canon.IR.Load (greenOfText)
import Canon.Git.Shell (runGit)
import qualified Data.ByteString as BS
import Canon.IR.Red
import Canon.Project (Project (..), loadProject, projectFiles, projectInterpreters)
import Canon.Profile (Profile, profileForPath)
import Canon.Walk (Walked (..), findSupportedFiles)
import Control.Monad (filterM, forM)
import Control.Exception (evaluate)
import Canon.Blake3 (blake3, hexOf)
import qualified Data.Text.Encoding as TE
import System.Environment (lookupEnv)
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
    , testProperty "a unit goes to the innermost node that holds it, not to the module above it" prop_aUnitGoesToTheInnermostNodeThatHoldsItNotToTheModuleAboveIt
    , testProperty "a unit's semantic hash and node kind do not depend on what else is in the file" prop_aUnitsSemanticHashAndNodeKindDoNotDependOnWhatElseIsInTheFile
    , testProperty "the red view finds every leaf at its offset and every unit's parents" prop_theRedViewFindsEveryLeafAtItsOffsetAndEveryUnitsParents
    , testProperty "a tree built by hand has the view, the width and the text its parts give it" prop_aTreeBuiltByHandHasTheViewTheWidthAndTheTextItsPartsGiveIt
    ]

-- | The projects the round trip reads: canon itself and each language sample.
corpusProjects :: IO [FilePath]
corpusProjects = do
  samples <- sort <$> listDirectory "lang_samples"
  withConfig <- filterM (\d -> doesFileExist (d </> "canon.edn")) ["lang_samples" </> s | s <- samples]
  pure ("." : withConfig)

-- | What the corpus makes of one tracked file: a file a language profile owns, parsed, with the text
-- it was read as and the time its tree and its hashes took; a file no profile owns, as an opaque
-- tree; a binary file, which is the only file left out on purpose; or a file that should have had a
-- tree and did not, with the reason, which the properties fail on. ref:dec/opaque-files
data Entry
  = Parsed FilePath Text Built
  | OpaqueFile FilePath Text
  | BinaryFile FilePath
  | LeftOut FilePath Text

-- | Picoseconds between two clock readings as milliseconds.
picos :: Integer -> Integer -> Integer
picos from to = (to - from) `div` 1000000000

-- | The files of a project the corpus reads: every file git tracks there, the files a profile owns
-- that the walk finds, and, for canon itself, its grammars. A tracked file the working tree no
-- longer has is not a file.
corpusPaths :: FilePath -> Project -> IO [FilePath]
corpusPaths dir project = do
  walked <- projectFiles project Nothing
  grammars <- if dir == "." then findSupportedFiles [] "grammars" else pure []
  listed <- runGit dir ["ls-files", "-z"]
  let tracked = either (const []) (\out -> [dir </> T.unpack p | p <- T.splitOn "\0" out, not (T.null p)]) listed
  present <- filterM doesFileExist tracked
  pure (nub (map normalise (walkedFiles walked ++ grammars ++ present)))

-- | One file of the corpus, through the profile that owns it, or as an opaque file, or binary. A file
-- the walk found that has no interpreter, or that does not parse, is skipped with the reason.
corpusEntry :: FilePath -> Project -> Map.Map Text (Either InterpretError Interpreter) -> FilePath -> IO Entry
corpusEntry dir project interpreters path = do
  bytes <- BS.readFile path
  pure $ case classifyBytes bytes of
    Binary -> BinaryFile path
    Textual source -> case profileForPath (configLanguages (projectConfig project)) path of
      Nothing -> OpaqueFile path source
      Just (lang, profile) -> case Map.lookup lang interpreters of
        Just (Right interpreter) -> either (LeftOut path) (Parsed path source) (greenOfText interpreter lang profile (makeRelative (normalise dir) (normalise path)) path source)
        Just (Left err) -> LeftOut path (renderInterpretError err)
        Nothing -> LeftOut path ("no interpreter for " <> lang)

-- | Every file of a project, as an entry. A project that does not load is a failure of its own.
readProject :: FilePath -> IO [(Entry, Integer, Integer)]
readProject dir = do
  loaded <- loadProject dir
  case loaded of
    Left err -> pure [(LeftOut dir ("the project does not load: " <> T.pack (show err)), 0, 0)]
    Right project -> do
      interpreters <- projectInterpreters project
      paths <- corpusPaths dir project
      forM paths $ \path -> do
        t0 <- getCPUTime
        entry <- corpusEntry dir project interpreters path
        _ <- evaluate (case entry of Parsed _ _ b -> T.length (render (builtGreen b)); _ -> 0)
        t1 <- getCPUTime
        _ <- evaluate (case entry of Parsed _ _ b -> length (show (semanticHash (builtGreen b))) + length (show (presentationHash (builtGreen b))); _ -> 0)
        t2 <- getCPUTime
        pure (entry, picos t0 t1, picos t1 t2)

-- | A file that is one function is not a module that is one function: the unit sits below the
-- module, on the innermost node holding the function's tokens, and a file of several declarations
-- has each unit over its own text only. ref:dec/lossless-green-tree
prop_aUnitGoesToTheInnermostNodeThatHoldsItNotToTheModuleAboveIt :: Property
prop_aUnitGoesToTheInnermostNodeThatHoldsItNotToTheModuleAboveIt = withTests 1 . property $ do
  env <- haskell
  one <- treeOf env "-- | Doubles a number.\ndouble :: Int -> Int\ndouble x = x * 2\n"
  assert (not (hasUnit one))
  case units one of
    [(u, g)] -> do
      unitName u === "double"
      assert (greenKind g /= Just "module")
      assert (greenKind g /= Just "body")
    other -> annotate (show (map fst other)) >> failure
  many <- treeOf env "-- | Doubles a number.\ndouble :: Int -> Int\ndouble x = x * 2\n\n-- | Adds one.\nincr :: Int -> Int\nincr x = x + 1\n"
  assert (not (hasUnit many))
  case units many of
    [(u1, g1), (u2, g2)] -> do
      (unitName u1, unitName u2) === ("double", "incr")
      assert ("double x" `T.isInfixOf` render g1 && not ("incr" `T.isInfixOf` render g1))
      assert ("incr x" `T.isInfixOf` render g2 && not ("double" `T.isInfixOf` render g2))
    other -> annotate (show (map fst other)) >> failure
  where
    hasUnit g = case greenBody g of
      Node _ (Just _) _ -> True
      _ -> False
    greenKind g = case greenBody g of
      Node kind _ _ -> Just kind
      _ -> Nothing

-- | A declaration's address must not depend on its neighbours, or moving it into a file that has
-- some changes its hash and the matcher's exact pass misses the move. Each case is one declaration
-- and the text a file needs around it; the declaration is placed alone, with neighbours before, after
-- and on both sides, and in a file with different neighbours, and its unit must have one semantic
-- hash and one node kind throughout. Haskell has a unit of several nodes, a signature and two
-- equations; Go and Python have single-node units. ref:dec/lossless-green-tree
prop_aUnitsSemanticHashAndNodeKindDoNotDependOnWhatElseIsInTheFile :: Property
prop_aUnitsSemanticHashAndNodeKindDoNotDependOnWhatElseIsInTheFile = withTests 1 . property $ do
  mapM_ placed cases
  where
    -- directory of a project with the grammar, file name, header, the declaration's unit name, the
    -- declaration, two neighbours
    cases :: [(FilePath, FilePath, Text, Text, Text, Text, Text)]
    cases =
      [ (".", "x.hs", "", "double", "double :: Int -> Int\ndouble 0 = 0\ndouble x = x * 2\n", "incr :: Int -> Int\nincr x = x + 1\n", "-- | Negates.\nneg :: Int -> Int\nneg x = negate x\n")
      , (".", "x.hs", "", "double", "-- | Doubles a number.\ndouble :: Int -> Int\ndouble x = x * 2\n", "incr :: Int -> Int\nincr x = x + 1\n", "neg :: Int -> Int\nneg x = negate x\n")
      , ("lang_samples/go-uuid", "x.go", "package p\n\n", "Add", "// Add adds two numbers.\nfunc Add(a, b int) int {\n\treturn a + b\n}\n", "func Sub(a, b int) int {\n\treturn a - b\n}\n", "func Mul(a, b int) int {\n\treturn a * b\n}\n")
      , ("lang_samples/python-itsdangerous", "x.py", "", "add", "def add(a, b):\n    return a + b\n", "def sub(a, b):\n    return a - b\n", "def mul(a, b):\n    return a * b\n")
      ]
    placed (dir, file, header, name, decl, n1, n2) = do
      loaded <- evalIO (loadProject dir)
      project <- either (const failure) pure loaded
      interpreters <- evalIO (projectInterpreters project)
      (lang, profile) <- maybe failure pure (profileForPath (configLanguages (projectConfig project)) file)
      interpreter <- case Map.lookup lang interpreters of
        Just (Right i) -> pure i
        _ -> failure
      let sep = "\n"
          files = [header <> decl, header <> n1 <> sep <> decl, header <> decl <> sep <> n1, header <> n1 <> sep <> decl <> sep <> n2, header <> n2 <> sep <> n1 <> sep <> decl]
          addressOf source = case greenOfText interpreter lang profile file file source of
            Right built -> [(unitName u, (semanticHash g, nodeKind g)) | (u, g) <- units (builtGreen built)]
            Left _ -> []
          nodeKind g = case greenBody g of
            Node kind _ _ -> kind
            _ -> ""
      let results = map addressOf files
          addresses = map (lookup name) results
      annotate (show (map (map fst) results))
      assert (all isJust addresses)
      length (nub addresses) === 1

-- | The compact tree must show what was put into it: labels, a unit, children in order, a token with its
-- trivia and role, an error with its message, a branch of one child and a branch of none, the width
-- of each node in characters, and the text back. ref:dec/parser-memory
prop_aTreeBuiltByHandHasTheViewTheWidthAndTheTextItsPartsGiveIt :: Property
prop_aTreeBuiltByHandHasTheViewTheWidthAndTheTextItsPartsGiveIt = withTests 1 . property $ do
  let name = leaf ["what"] "ID" "f" [Trivia Whitespace "  "] Identifier
      eq = leaf [] "EQ" "=" [] Code
      pragma = leaf [] "PRAGMA" "{-# INLINE f #-}" [Trivia Skipped "-- c", Trivia Whitespace "\n"] Directive
      single = node [] "chain" Nothing [eq]
      none = node [] "nothing" Nothing []
      bad = errorNode ["oops"] "expected ID" [eq, pragma]
      unit = Unit "function" "f"
      top = node ["why"] "decl" (Just unit) [name, single, none, bad]
  greenLabels top === ["why"]
  greenLabels name === ["what"]
  greenLabels single === []
  case greenBody top of
    Node kind u kids -> do
      kind === "decl"
      u === Just unit
      length kids === 4
      map greenWidth kids === [3, 1, 0, 22]
    other -> annotate (show other) >> failure
  greenBody name === Leaf "ID" "f" [Trivia Whitespace "  "] Identifier
  greenBody single === Node "chain" Nothing [eq]
  greenBody none === Node "nothing" Nothing []
  case greenBody bad of
    Error message kids -> message === "expected ID" >> length kids === 2
    other -> annotate (show other) >> failure
  greenWidth top === 26
  render top === "  f==-- c\n{-# INLINE f #-}"
  map fst (units top) === [unit]
  length (leaves top) === 4
  top === node ["why"] "decl" (Just unit) [name, single, none, bad]
  assert (top /= node ["why"] "decl" (Just unit) [name, single, none])
  assert (top /= node [] "decl" (Just unit) [name, single, none, bad])

prop_theGreenTreePrintsEveryFileCanonParsesBackByteForByte :: Property
prop_theGreenTreePrintsEveryFileCanonParsesBackByteForByte = withTests 1 . property $ do
  projects <- evalIO corpusProjects
  results <- evalIO (concat <$> mapM readProject projects)
  let parsed = [(p, s, b) | (Parsed p s b, _, _) <- results]
      opaque = [(p, s) | (OpaqueFile p s, _, _) <- results]
      binary = [p | (BinaryFile p, _, _) <- results]
      skipped = [T.unpack (T.pack p <> ": " <> why) | (LeftOut p why, _, _) <- results]
      differ = [p | (p, s, b) <- parsed, render (builtGreen b) /= s] ++ [p | (p, s) <- opaque, render (opaqueGreen s) /= s]
      untagged = sum [length (builtUntagged b) | (_, _, b) <- parsed]
      taggedUnits = sum [length (units (builtGreen b)) | (_, _, b) <- parsed]
  let slowest = take 3 (reverse (sortOn (\(_, n, _, _, _) -> n) [(p, T.length s, ms, ms, hs) | (Parsed p s _, ms, hs) <- results]))
  evalIO (putStrLn ("largest files: " ++ show [(p, n, "parse+tree ms " ++ show ms, "hash ms " ++ show hs) | (p, n, _, ms, hs) <- slowest]))
  evalIO (putStrLn ("untagged: " ++ show [(p, unitKind (unitSpanUnit u), unitName (unitSpanUnit u)) | (p, _, b) <- parsed, u <- builtUntagged b]))
  evalIO (putStrLn ("round trip: " ++ show (length parsed) ++ " parsed, " ++ show (length opaque) ++ " opaque, " ++ show (length binary) ++ " binary, " ++ show (length skipped) ++ " skipped, " ++ show (length differ) ++ " differ; units tagged " ++ show taggedUnits ++ ", untagged " ++ show untagged))
  -- A file left out for any reason but being binary is a failure, not a pass. ref:dec/opaque-files
  annotate (unlines (take 20 skipped))
  skipped === []
  annotate (unlines (take 20 differ))
  differ === []
  assert (length parsed > 100)
  assert (not (null opaque))
  -- Memory work must change no hash. With CANON_HASH_DIGESTS_OUT set the digest lines are written
  -- there; with CANON_HASH_DIGESTS_BASELINE set they must equal that file, which was written by an
  -- earlier build. ref:dec/parser-memory
  let digests = [corpusDigest p b | (p, _, b) <- parsed]
  out <- evalIO (lookupEnv "CANON_HASH_DIGESTS_OUT")
  evalIO (maybe (pure ()) (\f -> writeFile f (unlines digests)) out)
  baseline <- evalIO (lookupEnv "CANON_HASH_DIGESTS_BASELINE")
  expected <- evalIO (traverse (fmap lines . readFile) baseline)
  evalIO (putStrLn ("hash digests: " ++ show (length digests) ++ " files" ++ maybe "" (const ", compared with the baseline") baseline))
  maybe (pure ()) (\e -> e === digests) expected

-- | One line for a parsed file: its path, the root's three hashes and the BLAKE3 of the file's whole
-- EDN view, which holds every node's semantic and presentation hash and every unit's shape hash, so
-- that any change to a hash or to the tree's shape changes the line.
corpusDigest :: FilePath -> Built -> String
corpusDigest path built = unwords [path, hashHex (semanticHash g), hashHex (presentationHash g), hashHex (shapeHash (identifierCounts g) g), hexOf (blake3 (TE.encodeUtf8 (printIr g)))]
  where
    g = builtGreen built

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

-- | An edit that changes only whitespace or comments. Each names a line of the original source.
data Edit
  = TrailingSpaces Int Int
  | CommentBefore Int Bool Text
  | BlankBefore Int
  | DocWord Int Text
  deriving (Show)

genEdit :: Gen Edit
genEdit =
  Gen.choice
    [ TrailingSpaces <$> Gen.int (Range.linear 0 400) <*> Gen.int (Range.linear 1 4)
    , CommentBefore <$> Gen.int (Range.linear 0 400) <*> Gen.bool <*> Gen.text (Range.linear 1 12) Gen.alpha
    , BlankBefore <$> Gen.int (Range.linear 0 400)
    , DocWord <$> Gen.int (Range.linear 0 400) <*> Gen.text (Range.linear 1 12) Gen.alpha
    ]

-- | The offsets that lie strictly inside a token or a block comment of a tree, which no edit may
-- fall in because it would change the token or the comment rather than the space around them.
protectedOffsets :: Green -> [(Int, Int)]
protectedOffsets green = concatMap protect (redLeaves (redRoot "x.hs" green))
  where
    protect l = case greenBody (redGreen l) of
      Leaf _ text trivia _ ->
        let start = redOffset l + sum (map (T.length . triviaText) trivia)
            blocks = [(o, o + T.length (triviaText p)) | (p, o) <- zip trivia (scanl (+) (redOffset l) (map (T.length . triviaText) trivia)), triviaKind p == Skipped, "{-" `T.isInfixOf` triviaText p]
         in (start, start + T.length text) : blocks
      _ -> []

-- | Applies edits to the lines of a source, each addressed by the line's number in the original, so
-- that edits never move one another, and keeping only the edits the Haskell layout rule and the
-- dialect allow:
--
-- * Nothing is inserted or appended at an offset strictly inside a token or a block comment, which
--   would edit the token or the comment and not the space around it; the offsets come from the
--   original's tree.
-- * A comment line may go before any line, at column zero or at that line's indentation, since
--   Haskell reads a comment as whitespace for layout. It does not go directly after a comment line,
--   where it would stand inside a doc comment or between one and the declaration it documents.
-- * A blank line goes only before a line at column zero that is no comment, and not directly after
--   a comment line, for the same reason, so it falls between top-level declarations.
-- * A doc word goes only on a one-line doc comment, where it is a word of the comment.
applyEdits :: [(Int, Int)] -> [Text] -> [Edit] -> [Text]
applyEdits protected ls edits = concat [Map.findWithDefault [] i before ++ [l <> Map.findWithDefault "" i suffix] | (i, l) <- zip [0 ..] ls]
  where
    lineStarts = scanl (\o l -> o + T.length l + 1) 0 ls
    startOf i = lineStarts !! i
    endOf i = startOf i + T.length (ls !! i)
    inside o = any (\(s, e) -> s < o && o < e) protected
    line i = if i < length ls then Just (ls !! i) else Nothing
    isComment' l = "--" `T.isPrefixOf` T.stripStart l || "-}" `T.isSuffixOf` T.stripEnd l
    previous i = if i > 0 then ls !! (i - 1) else ""
    before = Map.fromListWith (flip (++)) [(i, new) | Just (i, new) <- map insertion edits]
    suffix =
      Map.fromListWith (<>) $
        [(i, T.replicate n " ") | TrailingSpaces j n <- edits, let i = j `mod` length ls, not (inside (endOf i))]
          ++ [(i, " " <> txt) | DocWord j txt <- edits, let i = j `mod` length ls, "-- | " `T.isPrefixOf` (ls !! i), not ("--" `T.isPrefixOf` T.stripStart (ls !! (min (i + 1) (length ls - 1))))]
    insertion edit = case edit of
      CommentBefore j indent txt
        | not (inside (startOf i)), not ("--" `T.isPrefixOf` T.stripStart (previous i)) ->
            Just (i, [(if indent then T.takeWhile (== ' ') (ls !! i) else "") <> "-- " <> txt])
        where
          i = j `mod` length ls
      BlankBefore j
        | Just l <- line i, Just (c, _) <- T.uncons l, c /= ' ', not (isComment' l), not (isComment' (previous i)), not (inside (startOf i)) -> Just (i, [""])
        where
          i = j `mod` length ls
      _ -> Nothing

prop_reformattingKeepsTheSemanticHashAndChangesThePresentationHash :: Property
prop_reformattingKeepsTheSemanticHashAndChangesThePresentationHash = withTests 40 . property $ do
  language <- haskell
  path <- forAll (Gen.element haskellSources)
  edits <- forAll (Gen.list (Range.linear 1 8) genEdit)
  source <- evalIO (readSourceFile path)
  before <- treeOf language source
  let edited = T.intercalate "\n" (applyEdits (protectedOffsets before) (T.splitOn "\n" source) edits)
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

-- A unit with no unit nested in it: a nested unit hashes under its own name, so an outer unit's name
-- inside it is a name and not the marker, and renaming the outer unit throughout changes the hash of
-- the unit around it (ref:dec/ir-hash-encoding, Merkle).
prop_renamingAUnitKeepsItsSemanticHash :: Property
prop_renamingAUnitKeepsItsSemanticHash = withTests 60 . property $ do
  language <- haskell
  path <- forAll (Gen.element haskellSources)
  index <- forAll (Gen.int (Range.linear 0 200))
  source <- evalIO (readSourceFile path)
  before <- treeOf language source
  let root = redRoot path before
      named = [(u, r, key) | (u, r) <- redUnits root, length (units (redGreen r)) == 1, Just key <- [ownName (redGreen r)], T.length (snd key) >= 3]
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

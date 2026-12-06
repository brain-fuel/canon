-- | The laws of the data-oriented tree. The tree's meaning is the full lossless grammar tree, so
-- every law is stated on that: a tree gives back the view it was made from, what it says of kinds,
-- children, labels and hashes is what an independent reference over plain nested data says, names
-- are equal when their texts are, the tokens and their gaps are the file's bytes, and the nodes of
-- one tree are not nodes of another. The reference here is the pointer-tree definition the stored
-- form replaced, kept as plain data and plain functions. ref:dec/data-oriented-tree
module Canon.IR.TreeTest (tests) where

import Canon.Blake3 (blake3)
import Canon.IR.Build (Built (..))
import Canon.IR.Green (Green (..))
import Canon.IR.GreenTest (corpusProjects)
import Canon.IR.Load (greenOfText)
import Canon.IR.Tree
import Canon.Antlr4.Interpret (readSourceFile)
import Canon.Config (Config (..))
import Canon.Profile (profileForPath)
import Canon.Project (Project (..), loadProject, projectFiles, projectInterpreters)
import Canon.Walk (Walked (..))
import qualified Control.Exception as E
import Control.Monad (forM)
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAlphaNum, isSpace)
import Data.List (nub)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Maybe (fromMaybe)
import Data.Word (Word64, Word8)
import Hedgehog (Gen, Property, PropertyT, annotate, assert, evalIO, forAll, property, withTests, (===))
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import Prelude hiding (span)
import System.FilePath (makeRelative, normalise)
import Canon.IR.TreeDeferred (crossingIsATypeError)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

-- | The test group this module contributes to the suite.
tests :: TestTree
tests =
  testGroup
    "Tree"
    [ testProperty "a tree gives back the view it was made from" prop_aTreeGivesBackTheViewItWasMadeFrom
    , testProperty "what a tree says of kinds, children, labels and hashes is what the reference says" prop_whatATreeSaysIsWhatTheReferenceSays
    , testProperty "names are equal when their texts are, within a tree and between trees" prop_namesAreEqualWhenTheirTextsAre
    , testProperty "the tokens and their gaps are the file's bytes" prop_theTokensAndTheirGapsAreTheFilesBytes
    , testProperty "parents, spans and positions agree with the children" prop_parentsSpansAndPositionsAgreeWithTheChildren
    , testProperty "the nodes of one tree are not nodes of another" prop_theNodesOfOneTreeAreNotNodesOfAnother
    , testProperty "the corpus trees satisfy the laws" prop_theCorpusTreesSatisfyTheLaws
    , testProperty "a reformat leaves every semantic hash unchanged" prop_aReformatLeavesTheMerkleHashUnchanged
    , testProperty "a comment edit leaves every semantic hash unchanged" prop_aCommentEditLeavesTheMerkleHashUnchanged
    , testProperty "a unit rename leaves its body's semantic hashes unchanged" prop_aUnitRenameLeavesItsBodyUnchanged
    , testProperty "a nested unit resets the name that stands for the unit" prop_aNestedUnitResetsTheSelfName
    , testProperty "different semantic forms give different hashes" prop_differentFormsGiveDifferentHashes
    , testProperty "equal prefixes are confirmed by the digest" prop_equalPrefixesAreConfirmedByTheDigest
    ]

-- | Text that stresses the storage: multi-byte characters, whitespace, and the empty text.
genText :: Gen Text
genText =
  Gen.text (Range.linear 0 8) $
    Gen.frequency
      [ (6, Gen.alphaNum)
      , (3, Gen.element (" \n\t\"" :: String))
      , (2, Gen.element ("\0\x3b1\xe9\x1f600\x10ffff\xa0" :: String))
      ]

genTrivia :: Gen Trivia
genTrivia =
  Gen.choice
    [ Trivia <$> Gen.element [Whitespace, Skipped] <*> genText
    , pure (Trivia Whitespace "  ")
    , pure (Trivia Skipped "-- c")
    ]

genView :: Gen View
genView = Gen.recursive Gen.choice [genLeaf] [genNode, genNode, genChain, genError]
  where
    genLabels = Gen.list (Range.linear 0 2) (Gen.element ["why", "what", "orphan", "file"])
    genKind = Gen.element ["a", "b", "c", "root", "unit", "<error>"]
    genLeaf = VToken <$> genLabels <*> Gen.element ["ID", "EQ", "NUM"] <*> genText <*> Gen.list (Range.linear 0 3) genTrivia <*> Gen.element [Code, Identifier, Comment, Directive]
    genNode = VBranch <$> genLabels <*> genKind <*> Gen.maybe (Unit <$> Gen.element ["function", "class"] <*> genText) <*> Gen.list (Range.linear 0 4) genView
    -- Single-child runs of plain rules, which the stored form collapses.
    genChain = do
      kinds <- Gen.list (Range.linear 1 4) genKind
      inner <- genView
      pure (foldr (\k v -> VBranch [] k Nothing [v]) inner kinds)
    genError = VError <$> genLabels <*> genText <*> Gen.list (Range.linear 0 3) genView

-- | A view's source text: every token's trivia, then its text.
viewSource :: View -> Text
viewSource v = case v of
  VBranch _ _ _ kids -> T.concat (map viewSource kids)
  VError _ _ kids -> T.concat (map viewSource kids)
  VToken _ _ text trivia' _ -> T.concat (map triviaText trivia') <> text

withView :: View -> (forall s. Tree s -> r) -> r
withView v k = case fromView v of SomeTree t -> k t

prop_aTreeGivesBackTheViewItWasMadeFrom :: Property
prop_aTreeGivesBackTheViewItWasMadeFrom = withTests 300 . property $ do
  v <- forAll genView
  case fromView v of
    SomeTree t -> do
      toView t (root t) === v
      case fromView (toView t (root t)) of
        again -> again === SomeTree t
      source t === viewSource v

-- | The semantic hash of plain data by the definition ref:dec/ir-hash-encoding gives, written
-- over nested data and nothing else: a recursive Merkle definition, in which a node's digest is
-- made from the digests of its children and the name of the nearest enclosing unit, which a nested
-- unit resets.
refSemantic :: View -> Hash
refSemantic v = Hash (fromMaybe refEmpty (refMerkle Nothing v))

refEmpty :: B.ByteString
refEmpty = blake3 (BL.toStrict (BB.toLazyByteString (refString "canon-ir-semantic-3")))

-- | The digest of a node under the name of the unit around it, none when the form leaves the node out.
refMerkle :: Maybe (Text, Text) -> View -> Maybe B.ByteString
refMerkle outer v
  | refComment v = Nothing
  | otherwise = case v of
      VToken _ ty text _ role
        | role == Code, not (T.null text), T.all isSpace text -> Nothing
        | otherwise -> Just (dig (refLabelsB v <> selfLeaf ty text role))
      VBranch _ k unit kids -> branch kids (BB.word8 1 <> refString k <> refLabelsB v <> maybe (BB.word8 0) (\u -> BB.word8 1 <> refString (unitKind u)) unit)
      VError _ _ kids -> branch kids (BB.word8 6 <> refLabelsB v)
  where
    self = refSelf outer v
    dig form = blake3 (BL.toStrict (BB.toLazyByteString (refString "canon-ir-semantic-3" <> form)))
    branch kids opening = case [d | Just d <- map (refMerkle self) kids] of
      [] | not (null kids) -> Nothing
      parts -> Just (dig (opening <> foldMap BB.byteString parts <> BB.word8 2))
    selfLeaf ty text role = case self of
      Just (sty, stext)
        | role == Identifier, ty == sty, text == stext -> BB.word8 4 <> refString ty
        | role == Directive -> BB.word8 7 <> refString ty <> refString (refReplace stext text)
      _ -> BB.word8 3 <> refString ty <> refString text

-- | The name that stands for the unit in a node's form: its own when the node is a unit, else its enclosing unit's.
refSelf :: Maybe (Text, Text) -> View -> Maybe (Text, Text)
refSelf outer v = case v of
  VBranch _ _ (Just _) _ -> refOwn v
  _ -> outer

refLabelsB :: View -> BB.Builder
refLabelsB v = let ls = refLabels v in refVarint (length ls) <> foldMap refString ls

refPrefix :: B.ByteString -> Word64
refPrefix bytes = case foldl (\acc b -> acc * 256 + fromIntegral b) 0 (B.unpack (B.take 8 bytes)) of
  0 -> 1
  p -> p

refShape :: Map.Map (Text, Text) Int -> View -> Hash
refShape file v = refDigest "canon-ir-shape-1" (refEncode leafOf v)
  where
    self = refOwn v
    inside = Map.fromListWith (+) [(k, 1 :: Int) | k <- refIdents v]
    locals = [k | k <- uniq (refIdents v), Just k /= self, Map.lookup k file == Map.lookup k inside]
    uniq = foldl (\acc k -> if k `elem` acc then acc else acc ++ [k]) []
    index = Map.fromList (zip locals [0 :: Int ..])
    leafOf ty text role
      | role == Identifier, Just (ty, text) == self = BB.word8 4 <> refString ty
      | role == Identifier, Just i <- Map.lookup (ty, text) index = BB.word8 5 <> refString ty <> refVarint i
      | role == Directive, Just (_, stext) <- self = BB.word8 7 <> refString ty <> refString (refReplace stext text)
      | otherwise = BB.word8 3 <> refString ty <> refString text

refLabels :: View -> [Text]
refLabels v = case v of
  VBranch ls _ _ _ -> ls
  VError ls _ _ -> ls
  VToken ls _ _ _ _ -> ls

refComment :: View -> Bool
refComment v = any (`elem` ["why", "orphan", "file"]) (refLabels v) || case v of
  VToken _ _ _ _ role -> role == Comment
  _ -> False

refIdents :: View -> [(Text, Text)]
refIdents v
  | refComment v = []
  | otherwise = case v of
      VToken _ ty text _ role -> [(ty, text) | role == Identifier]
      VBranch _ _ _ kids -> concatMap refIdents kids
      VError _ _ kids -> concatMap refIdents kids

refOwn :: View -> Maybe (Text, Text)
refOwn v = case v of
  VBranch _ _ (Just u) _ | wanted <- plain (unitName u), not (T.null wanted) -> case [k | k@(_, text) <- refIdents v, text == wanted] of
    k : _ -> Just k
    [] -> Nothing
  _ -> Nothing
  where
    plain name = T.takeWhile (\c -> isAlphaNum c || c `elem` ("_'$" :: String)) (T.takeWhileEnd (/= '.') (fst (T.breakOn "/" (fst (T.breakOn "#" name)))))

refEncode :: (Text -> Text -> Role -> BB.Builder) -> View -> BB.Builder
refEncode leafOf v0 = maybe mempty id (form v0)
  where
    form v
      | refComment v = Nothing
      | otherwise = case v of
          VBranch _ k unit kids -> branch kids (BB.word8 1 <> refString k <> labelsB v <> maybe (BB.word8 0) (\u -> BB.word8 1 <> refString (unitKind u)) unit)
          VError _ _ kids -> branch kids (BB.word8 6 <> labelsB v)
          VToken _ ty text _ role
            | role == Code, not (T.null text), T.all isSpace text -> Nothing
            | otherwise -> Just (labelsB v <> leafOf ty text role)
    branch kids opening = case [k | Just k <- map form kids] of
      [] | not (null kids) -> Nothing
      parts -> Just (opening <> mconcat parts <> BB.word8 2)
    labelsB v = let ls = refLabels v in refVarint (length ls) <> foldMap refString ls

refReplace :: Text -> Text -> Text
refReplace name = T.concat . map (\w -> if w == name then "\SOH" else w) . T.groupBy (\a b -> wc a == wc b)
  where
    wc c = isAlphaNum c || c `elem` ("_'$" :: String)

refString :: Text -> BB.Builder
refString text = let bytes = TE.encodeUtf8 text in refVarint (B.length bytes) <> BB.byteString bytes

refVarint :: Int -> BB.Builder
refVarint n
  | n < 128 = BB.word8 (fromIntegral n)
  | otherwise = BB.word8 (fromIntegral (n `mod` 128) + 128 :: Word8) <> refVarint (n `div` 128)

refDigest :: Text -> BB.Builder -> Hash
refDigest domain form = Hash (blake3 (BL.toStrict (BB.toLazyByteString (refString domain <> form))))

-- | The laws that compare a tree with its plain-data reference, on any tree.
referenceLaws :: Tree s -> PropertyT IO ()
referenceLaws t = do
  let v = toView t (root t)
      counts = Map.fromListWith (+) [(k, 1 :: Int) | k <- refIdents v]
  semanticHash t (root t) === refSemantic v
  shapeHash counts t (root t) === refShape counts v
  presentationHash t (root t) === Hash (blake3 (TE.encodeUtf8 (viewSource v)))
  length (preorder t (root t)) === nodeCount t
  -- Every node's kind, labels and children, node by node, against the view's.
  nodeLaws t Nothing True (root t) v

-- The laws of one node and, below it, of every node: its kind, labels and children, and its semantic
-- hash and the prefix in the column against the reference's, under the name of the unit around it.
nodeLaws :: Tree s -> Maybe (Text, Text) -> Bool -> NodeId s -> View -> PropertyT IO ()
nodeLaws t outer visible n v = hashLaws >> case v of
  VBranch ls k u kids -> do
    kindName (kind t n) === k
    map nameText (labels t n) === ls
    nodeUnit t n === u
    isToken t n === False
    isError t n === False
    sameKids kids
  VError ls message kids -> do
    isError t n === True
    map nameText (labels t n) === ls
    errorMessage t n === Just message
    sameKids kids
  VToken ls ty text trivia' role -> do
    isToken t n === True
    map nameText (labels t n) === ls
    tokenTypeName (tokenType t n) === ty
    tokenText t n === text
    trivia t n === trivia'
    tokenRole t n === role
    children t n === []
  where
    expected = refMerkle outer v
    hashLaws = do
      semanticHash t n === Hash (fromMaybe refEmpty expected)
      -- The column holds the prefix of every node the pass reaches and 0 for the rest.
      semanticPrefix t n === (if visible then maybe 0 refPrefix expected else 0)
    sameKids kids = do
      length (children t n) === length kids
      mapM_ (\(c, k) -> nodeLaws t (refSelf outer v) (visible && not (refComment v)) c k) (zip (children t n) kids)

prop_whatATreeSaysIsWhatTheReferenceSays :: Property
prop_whatATreeSaysIsWhatTheReferenceSays = withTests 200 . property $ do
  v <- forAll genView
  case fromView v of SomeTree t -> referenceLaws t

prop_namesAreEqualWhenTheirTextsAre :: Property
prop_namesAreEqualWhenTheirTextsAre = withTests 200 . property $ do
  a <- forAll genView
  b <- forAll genView
  case (fromView a, fromView b) of
    (SomeTree ta, SomeTree tb) -> do
      let kindsOf t = [kind t n | n <- preorder t (root t), not (isToken t n)]
          typesOf t = [tokenType t n | n <- tokens t (root t)]
          labelsOf t = concat [labels t n | n <- preorder t (root t)]
          laws xs ys = do
            -- Within a tree the number is the text's; between trees only the text is compared.
            mapM_ (\(x, y) -> (internId x == internId y) === (x == y)) [(x, y) | x <- xs, y <- xs]
            mapM_ (\(x, y) -> (x == y) === (nameLike x == nameLike y)) [(x, y) | x <- xs, y <- ys]
            mapM_ (\(x, y) -> compare x y === compare (nameLike x) (nameLike y)) [(x, y) | x <- xs, y <- ys]
      laws (kindsOf ta) (kindsOf tb)
      laws (typesOf ta) (typesOf tb)
      laws (labelsOf ta) (labelsOf tb)
  where
    nameLike :: Show a => a -> String
    nameLike = show

prop_theTokensAndTheirGapsAreTheFilesBytes :: Property
prop_theTokensAndTheirGapsAreTheFilesBytes = withTests 200 . property $ do
  v <- forAll genView
  case fromView v of SomeTree t -> byteLaws t

-- | The concatenation of every token's trivia and text is the file's text, so every byte belongs to
-- exactly one token, and a node's text is its tokens' in order.
byteLaws :: Tree s -> PropertyT IO ()
byteLaws t = do
  let ts = tokens t (root t)
  T.concat [T.concat (map triviaText (trivia t n)) <> tokenText t n | n <- ts] === source t
  render t (root t) === source t
  mapM_ (\n -> render t n === T.concat [T.concat (map triviaText (trivia t m)) <> tokenText t m | m <- tokens t n]) (take 200 (preorder t (root t)))
  B.length (TE.encodeUtf8 (source t)) === snd (span t (root t)) - fst (span t (root t))

prop_parentsSpansAndPositionsAgreeWithTheChildren :: Property
prop_parentsSpansAndPositionsAgreeWithTheChildren = withTests 200 . property $ do
  v <- forAll genView
  case fromView v of SomeTree t -> structureLaws t

structureLaws :: Tree s -> PropertyT IO ()
structureLaws t = do
  parent t (root t) === Nothing
  mapM_
    ( \n -> do
        mapM_ (\c -> parent t c === Just n) (children t n)
        -- A node's children lie inside it, in order, and touch.
        let (a, b) = span t n
            spans = [span t c | c <- children t n]
        assert (a <= b)
        assert (all (\(x, y) -> a <= x && y <= b) spans)
        assert (and (zipWith (\(_, y) (x, _) -> y <= x) spans (drop 1 spans)))
        -- Positions are the one-based line and column of the first token's text.
        let (line, col) = position t n
        assert (line >= 1 && col >= 1)
    )
    (take 300 (preorder t (root t)))
  -- The characters before a byte offset agree with the text.
  mapM_ (\n -> charOffset t (fst (span t n)) === T.length (T.take (charOffset t (fst (span t n))) (source t))) (take 50 (preorder t (root t)))

prop_theNodesOfOneTreeAreNotNodesOfAnother :: Property
prop_theNodesOfOneTreeAreNotNodesOfAnother = withTests 1 . property $ do
  -- By type: a node of one tree given to another is a type error, which the module checks by
  -- compiling the mix with deferred type errors and finding that evaluating it throws.
  refused <- evalIO (crossingIsATypeError (fromView (VBranch [] "a" Nothing [])) (fromView (VBranch [] "a" Nothing [])))
  refused === True

-- | The files of the corpus, as trees; each is checked against every law and dropped.
prop_theCorpusTreesSatisfyTheLaws :: Property
prop_theCorpusTreesSatisfyTheLaws = withTests 1 . property $ do
  projects <- evalIO corpusProjects
  results <- evalIO (concat <$> mapM sampleOf projects)
  annotate (show (length results) ++ " corpus files")
  assert (length results > 20)
  mapM_ (\(path, g) -> annotate path >> case g of Green t _ -> referenceLaws t >> byteLaws t >> structureLaws t) results
  where
    -- A spread of small files from each project: the reference is the slow side.
    sampleOf dir = do
      loaded <- loadProject dir
      case loaded of
        Left _ -> pure []
        Right project -> do
          interpreters <- projectInterpreters project
          walked <- projectFiles project Nothing
          let config = projectConfig project
          fmap concat . forM (take 40 (nub (walkedFiles walked))) $ \path -> case profileForPath (configLanguages config) path of
            Nothing -> pure []
            Just (lang, profile) -> case Map.lookup lang interpreters of
              Just (Right interpreter) -> do
                source' <- readSourceFile path
                if T.length source' > 6000
                  then pure []
                  else case greenOfText interpreter lang profile (makeRelative (normalise dir) (normalise path)) path source' of
                    Right built -> do
                      _ <- E.evaluate (T.length (source' <> "x"))
                      pure [(path, builtGreen built)]
                    Left _ -> pure []
              _ -> pure []

-- | Every semantic hash of a tree, node by node in pre-order.
allHashes :: View -> [Hash]
allHashes v = withView v (\t -> [semanticHash t n | n <- preorder t (root t)])

-- | A view with every token's trivia replaced and every whitespace-only token given other
-- whitespace, which is what a reformat does.
reformatted :: [Trivia] -> View -> View
reformatted fresh v = case v of
  VBranch ls k u kids -> VBranch ls k u (map (reformatted fresh) kids)
  VError ls m kids -> VError ls m (map (reformatted fresh) kids)
  VToken ls ty text _ role
    | role == Code, not (T.null text), T.all isSpace text -> VToken ls ty "\n  " fresh role
    | otherwise -> VToken ls ty text fresh role

prop_aReformatLeavesTheMerkleHashUnchanged :: Property
prop_aReformatLeavesTheMerkleHashUnchanged = withTests 300 . property $ do
  v <- forAll genView
  fresh <- forAll (Gen.list (Range.linear 0 3) genTrivia)
  allHashes (reformatted fresh v) === allHashes v

-- | A view with every comment's text changed and every canonical comment's content replaced.
recommented :: Text -> View -> View
recommented text v
  | any (`elem` ["why", "orphan", "file"]) (refLabels v) = case v of
      VBranch ls k u _ -> VBranch ls k u [VToken [] "ID" text [] Identifier]
      VError ls m _ -> VError ls m [VToken [] "ID" text [] Identifier]
      VToken ls ty _ tr role -> VToken ls ty text tr role
  | otherwise = case v of
      VBranch ls k u kids -> VBranch ls k u (map (recommented text) kids)
      VError ls m kids -> VError ls m (map (recommented text) kids)
      VToken ls ty _ tr Comment -> VToken ls ty text tr Comment
      _ -> v

prop_aCommentEditLeavesTheMerkleHashUnchanged :: Property
prop_aCommentEditLeavesTheMerkleHashUnchanged = withTests 300 . property $ do
  v <- forAll genView
  text <- forAll genText
  -- Only the hashes of the nodes the form keeps and of the nodes above comments are compared: a
  -- node inside a comment is no part of any form.
  let edited = recommented text v
  refSemantic edited === refSemantic v
  withView v (\a -> withView edited (\b -> semanticHash a (root a) === semanticHash b (root b)))

-- A unit of function kind with a name and a body of plain rules and identifiers, no unit in it.
genBody :: [Text] -> Gen View
genBody names = Gen.recursive Gen.choice [leaf] [node]
  where
    leaf = Gen.choice
      [ (\n -> VToken [] "ID" n [Trivia Whitespace " "] Identifier) <$> Gen.element names
      , (\n -> VToken [] "NUM" n [] Code) <$> Gen.element ["1", "2"]
      , VToken [] "PRAGMA" <$> Gen.element ["INLINE f", "NOINLINE x", "INLINE x"] <*> pure [] <*> pure Directive
      ]
    node = VBranch [] <$> Gen.element ["a", "b"] <*> pure Nothing <*> Gen.list (Range.linear 1 3) (genBody names)

-- Renames every identifier and directive word from one text to another.
renameIn :: Text -> Text -> View -> View
renameIn from to v = case v of
  VBranch ls k u kids -> VBranch ls k u (map (renameIn from to) kids)
  VToken ls ty text tr Identifier | text == from -> VToken ls ty to tr Identifier
  VToken ls ty text tr Directive -> VToken ls ty (T.unwords [if w == from then to else w | w <- T.words text]) tr Directive
  _ -> v

prop_aUnitRenameLeavesItsBodyUnchanged :: Property
prop_aUnitRenameLeavesItsBodyUnchanged = withTests 300 . property $ do
  body <- forAll (Gen.list (Range.linear 1 4) (genBody ["f", "x", "y"]))
  let unitOf name kids = VBranch [] "decl" (Just (Unit "function" name)) (VToken [] "ID" name [] Identifier : kids)
      before = unitOf "f" body
      after = unitOf "g" (map (renameIn "f" "g") body)
  allHashes after === allHashes before

prop_aNestedUnitResetsTheSelfName :: Property
prop_aNestedUnitResetsTheSelfName = withTests 300 . property $ do
  outerBody <- forAll (Gen.list (Range.linear 1 3) (genBody ["f", "x"]))
  innerBody <- forAll (Gen.list (Range.linear 1 3) (genBody ["f", "g", "x"]))
  let unitOf kind' name kids = VBranch [] kind' (Just (Unit "function" name)) (VToken [] "ID" name [] Identifier : kids)
      inner = unitOf "inner" "g" innerBody
      whole outerName outerKids = unitOf "outer" outerName (outerKids ++ [inner])
      hashOf = refSemantic
      innerOf w = case w of VBranch _ _ _ kids -> last kids; _ -> w
  -- The outer name is replaced in the outer unit alone: renaming it there leaves the whole alone and
  -- the nested unit, which has its own name, is untouched by the rename.
  let renamed = whole "h" (map (renameIn "f" "h") outerBody)
  hashOf renamed === hashOf (whole "f" outerBody)
  hashOf (innerOf renamed) === hashOf inner
  -- The nested unit's hash does not depend on the unit around it, whatever that unit is called.
  withView (whole "f" outerBody) (\t -> semanticHash t (last (children t (root t))) === refSemantic inner)
  -- An occurrence of the outer name inside the nested unit is a name there, so renaming it changes the whole
  -- when the nested unit holds one.
  let innerRenamed = unitOf "inner" "g" (map (renameIn "f" "h") innerBody)
  when' (any (hasIdentifier "f") innerBody) (assert (hashOf (whole "f" outerBody) /= hashOf (VBranch [] "outer" (Just (Unit "function" "f")) (VToken [] "ID" "f" [] Identifier : outerBody ++ [innerRenamed]))))
  where
    when' c a = if c then a else pure ()
    hasIdentifier name view = case view of
      VBranch _ _ _ kids -> any (hasIdentifier name) kids
      VToken _ _ text _ Identifier -> text == name
      _ -> False

-- | The first token the form keeps whose text is changed, which changes the form.
mutated :: View -> Maybe View
mutated v
  | refComment v = Nothing
  | otherwise = case v of
      VToken ls ty text tr Code | not (T.null text), not (T.all isSpace text) -> Just (VToken ls ty (text <> "!") tr Code)
      VToken {} -> Nothing
      VBranch ls k u kids -> (\ks -> VBranch ls k u ks) <$> inKids kids
      VError ls m kids -> VError ls m <$> inKids kids
  where
    inKids kids = case break (\k -> mutated k /= Nothing) kids of
      (before, k : after) | Just k' <- mutated k -> Just (before ++ k' : after)
      _ -> Nothing

prop_differentFormsGiveDifferentHashes :: Property
prop_differentFormsGiveDifferentHashes = withTests 400 . property $ do
  v <- forAll genView
  case mutated v of
    Nothing -> pure ()
    Just v' -> do
      refSemantic v' /== refSemantic v
      withView v (\a -> withView v' (\b -> assert (semanticHash a (root a) /= semanticHash b (root b))))
  where
    x /== y = assert (x /= y)

prop_equalPrefixesAreConfirmedByTheDigest :: Property
prop_equalPrefixesAreConfirmedByTheDigest = withTests 300 . property $ do
  a <- forAll genView
  b <- forAll genView
  withView a $ \ta -> withView b $ \tb -> do
    let nodesA = take 20 (preorder ta (root ta))
        nodesB = take 20 (preorder tb (root tb))
    mapM_ (\(x, y) -> sameSemantics ta x tb y === (semanticHash ta x == semanticHash tb y)) [(x, y) | x <- nodesA, y <- nodesB]
    -- The prefix is the digest's first 64 bits wherever the form keeps the node.
    mapM_ (\x -> let Hash h = semanticHash ta x; p = semanticPrefix ta x in assert (p == 0 || p == refPrefix h)) nodesA

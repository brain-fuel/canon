-- | The lineage registry holds only what the matcher cannot derive: assertions the author made
-- about how units of two revisions correspond, and the names the author gave to refactor shapes.
-- It is committed, and it refers to units by address, never by commit, so a rebase, a squash or a
-- shallow clone leaves it valid. An assertion is one small EDN file under
-- @canonical_registry/edges/@, named by the BLAKE3 digest of its own text, so two branches that
-- add assertions never conflict and an assertion is never edited: deleting the file, or removing it
-- with @canon lineage unset@, withdraws it. A file that cannot be read is reported and ignored, so
-- a hand edit that breaks one never breaks the others. ref:DEC-lineage-assertions
module Canon.Lineage.Registry
  ( AssertKind (..)
  , UnitRef (..)
  , Assertion (..)
  , kindWord
  , kindFromWord
  , renderAssertion
  , parseAssertion
  , assertionHash
  , registryDirectory
  , edgesDirectory
  , refactorNamesPath
  , writeAssertion
  , readAssertions
  , removeAssertions
  , readRefactorNames
  , writeRefactorName
  ) where

import Canon.Blake3 (blake3Hex)
import Canon.IR.Edn (Value (..), printValue, readValue)
import Canon.Match.Tree (Address (..))
import Control.Monad (forM)
import qualified Data.ByteString as BS
import Data.List (isPrefixOf, sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory, removeFile)
import System.FilePath (takeExtension, takeBaseName, (</>))

-- | What an assertion says. A continuation fixes a pair, and a distinction forbids one. A unit can
-- be asserted new, so that nothing continues into it, or ended, so that it continues into nothing.
-- A derivation is an edge that is not continuation. A split says the old unit ended and the new
-- ones descend from it, and a merge says the first of the old units continues as the new one while
-- the others end into it. ref:DEC-lineage-assertions
data AssertKind = Continues | Distinct | New | Ended | Derives | Split | Merge
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A unit as an assertion names it: its address, which is what identifies it (the green node's
-- semantic hash, written @#canon/addr@, or for a unit with no green tree a text form's hash, written
-- @#canon/text-addr@), and its path and
-- name, which tell apart two units of one form and tell a person which unit it is.
data UnitRef = UnitRef
  { refAddress :: Address
  , refPath :: Text
  , refName :: Text
  }
  deriving (Eq, Ord, Show)

-- | One assertion: its kind, the units it names on the old side and the new side, and a note.
data Assertion = Assertion
  { assertKind :: AssertKind
  , assertFrom :: [UnitRef]
  , assertTo :: [UnitRef]
  , assertNote :: Text
  }
  deriving (Eq, Ord, Show)

-- | The word an assertion's kind is written as, as an EDN keyword without its colon.
kindWord :: AssertKind -> Text
kindWord k = case k of
  Continues -> "continues"
  Distinct -> "distinct"
  New -> "new"
  Ended -> "ended"
  Derives -> "derives"
  Split -> "split"
  Merge -> "merge"

-- | The kind a word names, if it names one.
kindFromWord :: Text -> Maybe AssertKind
kindFromWord w = lookup w [(kindWord k, k) | k <- [minBound .. maxBound]]

-- | The directory under a project root that holds the registry.
registryDirectory :: FilePath
registryDirectory = "canonical_registry"

-- | The directory of assertion files, under a project root.
edgesDirectory :: FilePath -> FilePath
edgesDirectory root = root </> registryDirectory </> "edges"

-- | The file of the author's refactor names, under a project root.
refactorNamesPath :: FilePath -> FilePath
refactorNamesPath root = root </> registryDirectory </> "names" </> "refactors.edn"

inline :: Value -> Text
inline = T.stripEnd . printValue

-- | The text of an assertion, one field to a line and one unit to a line, so a person can read it,
-- delete a unit from it or change its kind. The text is a function of the assertion alone, which is
-- what makes its digest a name.
renderAssertion :: Assertion -> Text
renderAssertion a = T.unlines (closed (("{:kind :" <> kindWord (assertKind a)) : units ":from" (assertFrom a) ++ units ":to" (assertTo a) ++ note))
  where
    note = [" :note " <> inline (VStr (assertNote a)) | not (T.null (assertNote a))]
    closed ls = init ls ++ [last ls <> "}"]
    units key refs = case map unitText refs of
      [] -> []
      (first : rest) -> let ls = (" " <> key <> " [" <> first) : map (T.replicate (T.length key + 3) " " <>) rest in init ls ++ [last ls <> "]"]
    unitText r =
      "{:addr "
        <> addressText (refAddress r)
        <> (if T.null (refPath r) then "" else " :path " <> inline (VStr (refPath r)))
        <> (if T.null (refName r) then "" else " :name " <> inline (VStr (refName r)))
        <> "}"

addressText :: Address -> Text
addressText a = case a of
  Semantic h -> "#canon/addr " <> inline (VStr h)
  TextForm h -> "#canon/text-addr " <> inline (VStr h)

-- | The digest of an assertion's text, in lower-case hexadecimal: the name of its file.
assertionHash :: Assertion -> Text
assertionHash = T.pack . blake3Hex . TE.encodeUtf8 . renderAssertion

-- | Reads the text of an assertion file, or says what is wrong with it.
parseAssertion :: Text -> Either Text Assertion
parseAssertion text = do
  value <- readValue text
  fields <- case value of
    VMap pairs -> Right pairs
    _ -> Left "an assertion is a map"
  kind <- case lookup "kind" fields of
    Just (VKw k) | Just kind <- kindFromWord k -> Right kind
    Just (VKw k) -> Left ("unknown kind :" <> k <> ", expected one of " <> T.intercalate ", " [":" <> kindWord x | x <- [minBound .. maxBound]])
    _ -> Left "an assertion has a :kind"
  from <- units "from" fields
  to <- units "to" fields
  note <- case lookup "note" fields of
    Nothing -> Right ""
    Just (VStr n) -> Right n
    Just _ -> Left ":note is a string"
  let shape = case kind of
        Continues -> ok (length from == 1 && length to == 1) "continues takes one :from and one :to"
        Distinct -> ok (length from == 1 && length to == 1) "distinct takes one :from and one :to"
        New -> ok (null from && length to == 1) "new takes one :to and no :from"
        Ended -> ok (length from == 1 && null to) "ended takes one :from and no :to"
        Derives -> ok (length from == 1 && length to == 1) "derives takes one :from and one :to"
        Split -> ok (length from == 1 && not (null to)) "split takes one :from and one or more :to"
        Merge -> ok (not (null from) && length to == 1) "merge takes one or more :from and one :to"
  shape
  Right (Assertion kind from to note)
  where
    ok good message = if good then Right () else Left message
    units key fields = case lookup key fields of
      Nothing -> Right []
      Just (VVec vs) -> mapM unit vs
      Just _ -> Left (":" <> key <> " is a vector of units")
    unit v = case v of
      VMap fs -> do
        address <- case lookup "addr" fs of
          Just v | Just a <- addressOf v -> Right a
          _ -> Left "a unit has an :addr, written #canon/addr \"...\" or #canon/text-addr \"...\""
        let textOf k = case lookup k fs of
              Just (VStr s) -> s
              _ -> ""
        Right (UnitRef address (textOf "path") (textOf "name"))
      v | Just a <- addressOf v -> Right (UnitRef a "" "")
      _ -> Left "a unit is a map with an :addr"
    addressOf v = case v of
      VTag "canon/addr" (VStr a) | not (T.null a) -> Just (Semantic a)
      VTag "canon/text-addr" (VStr a) | not (T.null a) -> Just (TextForm a)
      _ -> Nothing

-- | Writes an assertion under a project root and returns the digest it is named by. An assertion
-- already there is left as it is, since the same text has the same name.
writeAssertion :: FilePath -> Assertion -> IO Text
writeAssertion root a = do
  let hash = assertionHash a
      path = edgesDirectory root </> T.unpack hash ++ ".edn"
  createDirectoryIfMissing True (edgesDirectory root)
  present <- doesFileExist path
  if present then pure () else BS.writeFile path (TE.encodeUtf8 (renderAssertion a))
  pure hash

-- | Every assertion under a project root, in the order of their file names, each with the name of
-- its file, and the files that could not be read with what was wrong. A project without a registry
-- has none.
readAssertions :: FilePath -> IO ([(Text, Assertion)], [(FilePath, Text)])
readAssertions root = do
  let dir = edgesDirectory root
  present <- doesDirectoryExist dir
  if not present
    then pure ([], [])
    else do
      names <- sort . filter ((== ".edn") . takeExtension) <$> listDirectory dir
      results <- forM names $ \name -> do
        bytes <- BS.readFile (dir </> name)
        pure $ case TE.decodeUtf8' bytes of
          Left _ -> Left (name, "not UTF-8")
          Right text -> either (\e -> Left (name, e)) (\a -> Right (T.pack (takeBaseName name), a)) (parseAssertion text)
      pure ([a | Right a <- results], [e | Left e <- results])

-- | Deletes the assertion files whose name starts with a prefix of at least six digits, and returns
-- the names of those it deleted. A prefix that names none deletes none, and one that names several
-- is an error, because a delete is not to guess.
removeAssertions :: FilePath -> Text -> IO (Either Text [Text])
removeAssertions root prefix
  | T.length prefix < 6 = pure (Left "an assertion is named by at least six characters of its file name")
  | otherwise = do
      let dir = edgesDirectory root
      present <- doesDirectoryExist dir
      names <- if present then listDirectory dir else pure []
      let hits = sort [takeBaseName n | n <- names, takeExtension n == ".edn", T.unpack prefix `isPrefixOf` n]
      case hits of
        [] -> pure (Right [])
        [one] -> removeFile (dir </> one ++ ".edn") >> pure (Right [T.pack one])
        many -> pure (Left (prefix <> " names " <> T.pack (show (length many)) <> " assertions: " <> T.intercalate ", " (map (T.pack . take 12) many)))

-- | The author's names for refactor signatures, as @names/refactors.edn@ holds them, and what was
-- wrong with the file if it could not be read.
readRefactorNames :: FilePath -> IO (Map.Map Text Text, [Text])
readRefactorNames root = do
  let path = refactorNamesPath root
  present <- doesFileExist path
  if not present
    then pure (Map.empty, [])
    else do
      bytes <- BS.readFile path
      pure $ case TE.decodeUtf8' bytes of
        Left _ -> (Map.empty, [T.pack path <> ": not UTF-8"])
        Right text -> case readValue text of
          Left e -> (Map.empty, [T.pack path <> ": " <> e])
          Right (VVec entries) -> (Map.fromList [(s, n) | VMap fs <- entries, Just (VStr s) <- [lookup "signature" fs], Just (VStr n) <- [lookup "name" fs]], [])
          Right _ -> (Map.empty, [T.pack path <> ": expected a vector of {:signature ... :name ...}"])

-- | Records the author's name for a refactor signature, replacing any earlier name for it. The
-- entries are kept in the order of their signatures, one to a line, so the file diffs cleanly.
writeRefactorName :: FilePath -> Text -> Text -> IO ()
writeRefactorName root signature name = do
  (names, _) <- readRefactorNames root
  let path = refactorNamesPath root
      entries = Map.toList (Map.insert signature name names)
      line (s, n) = "{:signature " <> inline (VStr s) <> " :name " <> inline (VStr n) <> "}"
      body = case entries of
        [] -> "[]\n"
        (e : es) -> let ls = ("[" <> line e) : map ((" " <>) . line) es in T.unlines (init ls ++ [last ls <> "]"])
  createDirectoryIfMissing True (root </> registryDirectory </> "names")
  BS.writeFile path (TE.encodeUtf8 body)

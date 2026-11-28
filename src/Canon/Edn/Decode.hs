-- | Decoders for the located values of "Canon.Edn.Value", which say where what they read is wrong:
-- every error has the line and column of the value at fault and a plain message, so a person can
-- fix a file from the message alone. A record is a map whose keys are keywords, and a key the
-- record does not have is an error with a suggestion where one is close. ref:dec/canon-edn-config
module Canon.Edn.Decode
  ( DecodeError (..)
  , renderDecodeError
  , failAt
  , describe
  , string
  , keyword
  , name
  , bool
  , int
  , sequenceOf
  , named
  , Record
  , recordLoc
  , fieldLoc
  , record
  , optional
  , required
  , isNil
  , nearestOf
  ) where

import Canon.Edn.Value (Loc (..), Shape (..), Value (..))
import Data.List (minimumBy, sort)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T

-- | Where a value is wrong and why: a line and a column, both counted from one.
data DecodeError = DecodeError
  { decodeLine :: Int
  , decodeColumn :: Int
  , decodeMessage :: Text
  }
  deriving (Eq, Show)

-- | An error as one line, the file first as a compiler prints it.
renderDecodeError :: FilePath -> DecodeError -> Text
renderDecodeError path (DecodeError line column message) = T.concat [T.pack path, ":", T.pack (show line), ":", T.pack (show column), ": ", message]

-- | An error at a value.
failAt :: Loc -> Text -> Either DecodeError a
failAt loc message = Left (DecodeError (locLine loc) (locColumn loc) message)

-- | What a value is, as a person would say it.
describe :: Loc -> Text
describe loc = case locShape loc of
  LAtom v -> case v of
    ENil -> "nil"
    EBool b -> if b then "true" else "false"
    EInt _ -> "an integer"
    EBigInt _ -> "an integer"
    EFloat _ -> "a float"
    EDecimal _ -> "a decimal"
    EStr _ -> "a string"
    EChar _ -> "a character"
    ESymbol s -> "the symbol " <> s
    EKeyword k -> ":" <> k
    _ -> "a value"
  LList _ -> "a list"
  LVector _ -> "a vector"
  LSet _ -> "a set"
  LMap _ -> "a map"
  LTagged _ _ -> "a tagged element"

expected :: Text -> Loc -> Either DecodeError a
expected what loc = failAt loc (T.concat ["expected ", what, ", found ", describe loc])

-- | Whether a value is nil, which stands for a field left out.
isNil :: Loc -> Bool
isNil loc = locShape loc == LAtom ENil

-- | A string.
string :: Loc -> Either DecodeError Text
string loc = case locShape loc of
  LAtom (EStr t) -> Right t
  _ -> expected "a string" loc

-- | A keyword, as its name without the colon.
keyword :: Loc -> Either DecodeError Text
keyword loc = case locShape loc of
  LAtom (EKeyword k) -> Right k
  _ -> expected "a keyword" loc

-- | A name a person chose, written as a keyword or as a string.
name :: Loc -> Either DecodeError Text
name loc = case locShape loc of
  LAtom (EKeyword k) -> Right k
  LAtom (EStr t) -> Right t
  _ -> expected "a keyword or a string" loc

-- | true or false.
bool :: Loc -> Either DecodeError Bool
bool loc = case locShape loc of
  LAtom (EBool b) -> Right b
  _ -> expected "true or false" loc

-- | An integer.
int :: Loc -> Either DecodeError Int
int loc = case locShape loc of
  LAtom (EInt n) -> Right (fromInteger n)
  LAtom (EBigInt n) -> Right (fromInteger n)
  _ -> expected "an integer" loc

-- | The elements of a vector, or of a list, each decoded.
sequenceOf :: (Loc -> Either DecodeError a) -> Loc -> Either DecodeError [a]
sequenceOf decode loc = case locShape loc of
  LVector vs -> mapM decode vs
  LList vs -> mapM decode vs
  _ -> expected "a vector" loc

-- | The entries of a map whose keys are names a person chose, in the order written, each value
-- decoded; the key of an entry is its keyword or its string.
named :: (Loc -> Either DecodeError a) -> Loc -> Either DecodeError [(Text, a)]
named decode loc = case locShape loc of
  LMap ps -> mapM (\(k, v) -> (,) <$> name k <*> decode v) ps
  _ -> expected "a map" loc

-- | A map whose keys are the keywords a record has: each key with where it is and the value.
data Record = Record
  { recordLoc :: Loc
  , recordFields :: Map Text (Loc, Loc)
  }

-- | Reads a map as a record of the keys given, and fails at a key that is not a keyword or is not
-- among them, naming the nearest of them where one is close. A key twice is already an error of
-- the reader.
record :: [Text] -> Loc -> Either DecodeError Record
record known loc = case locShape loc of
  LMap ps -> do
    fields <- mapM entry ps
    pure (Record loc (Map.fromList fields))
  _ -> expected "a map" loc
  where
    entry (k, v) = case locShape k of
      LAtom (EKeyword key)
        | key `elem` known -> Right (key, (k, v))
        | otherwise -> failAt k (unknown key)
      _ -> failAt k ("expected a keyword as a key, found " <> describe k)
    unknown key = T.concat (["unknown key :", key] ++ suggestion key)
    suggestion key = case nearest key of
      Just near -> ["; did you mean :", near, "?"]
      Nothing -> ["; the keys here are ", T.intercalate ", " [":" <> k | k <- sort known]]
    nearest key = nearestOf key known

-- | Where a field of a record is written, when it is.
fieldLoc :: Record -> Text -> Maybe Loc
fieldLoc r key = snd <$> Map.lookup key (recordFields r)

-- | A field the record may leave out, or write as nil.
optional :: Record -> Text -> (Loc -> Either DecodeError a) -> Either DecodeError (Maybe a)
optional r key decode = case Map.lookup key (recordFields r) of
  Nothing -> Right Nothing
  Just (_, v) | isNil v -> Right Nothing
  Just (_, v) -> Just <$> decode v

-- | A field the record must have.
required :: Record -> Text -> (Loc -> Either DecodeError a) -> Either DecodeError a
required r key decode = case Map.lookup key (recordFields r) of
  Just (_, v) | not (isNil v) -> decode v
  _ -> failAt (recordLoc r) ("missing :" <> key)

-- | The known name nearest to a name, when one is close enough that a person may have meant it.
nearestOf :: Text -> [Text] -> Maybe Text
nearestOf key known
  | null known = Nothing
  | best <= max 2 (T.length key `div` 3) = Just close
  | otherwise = Nothing
  where
    (best, close) = minimumBy (comparing fst) [(distance key k, k) | k <- known]

-- The edit distance of two texts, for suggestions.
distance :: Text -> Text -> Int
distance a b = last (foldl row [0 .. T.length a] (T.unpack b))
  where
    row previous c = scanl step (case previous of { (p : _) -> p + 1; [] -> 1 }) (zip3 (T.unpack a) previous (drop 1 previous))
      where
        step left (x, diagonal, up) = minimum [up + 1, left + 1, diagonal + (if x == c then 0 else 1)]


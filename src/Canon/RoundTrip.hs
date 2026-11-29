{-# LANGUAGE ScopedTypeVariables #-}
-- | The round-trip gate: every text file the project holds is read into the repository IR through
-- the language profile that owns it, or as one opaque node when none does, and printed back, and
-- the bytes printed must be the bytes read. A file whose tree prints differently, or that no tree
-- could be built for, is a finding that names where the first byte differs. A file that has a
-- syntax error is not a round-trip failure: resilient recovery keeps every byte of it in an error
-- node and the extraction reports the error, so it is reported once, there. ref:dec/round-trip-gate
module Canon.RoundTrip
  ( Outcome (..)
  , judge
  , firstDifference
  , outcomeFinding
  , submodulePaths
  ) where

import Canon.Model.Finding (Finding (..))
import qualified Data.ByteString as BS
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE

-- | What reading a file back came to. A cached outcome holds no path, so a file of the same bytes
-- under the same grammar shares it.
data Outcome
  = RoundTrips
  | Differs Int Int Text Text
  | NoTree Text
  deriving (Eq, Show)

instance ToJSON Outcome where
  toJSON o = case o of
    RoundTrips -> object ["outcome" .= ("ok" :: Text)]
    Differs l c e g -> object ["outcome" .= ("differs" :: Text), "line" .= l, "column" .= c, "expected" .= e, "got" .= g]
    NoTree m -> object ["outcome" .= ("no-tree" :: Text), "message" .= m]

instance FromJSON Outcome where
  parseJSON = withObject "Outcome" $ \o -> do
    kind <- o .: "outcome"
    case (kind :: Text) of
      "ok" -> pure RoundTrips
      "differs" -> Differs <$> o .: "line" <*> o .: "column" <*> o .: "expected" <*> o .: "got"
      "no-tree" -> NoTree <$> o .: "message"
      _ -> fail "outcome"

-- | The outcome of a file: its bytes and the text its tree printed, or why no tree was built.
judge :: BS.ByteString -> Either Text Text -> Outcome
judge original built = case built of
  Left message -> NoTree message
  Right printed -> case firstDifference original (TE.encodeUtf8 printed) of
    Nothing -> RoundTrips
    Just (line, column, expected, got) -> Differs line column expected got

-- | Where two byte strings first differ, as the line and byte column of that byte in the first,
-- with a short excerpt of each from there, or none when they are equal. A string that ends where
-- the other goes on differs at its end.
firstDifference :: BS.ByteString -> BS.ByteString -> Maybe (Int, Int, Text, Text)
firstDifference expected got
  | expected == got = Nothing
  | otherwise = Just (line, column, excerpt (BS.drop i expected), excerpt (BS.drop i got))
  where
    i = length (takeWhile id (BS.zipWith (==) expected got))
    before = BS.take i expected
    line = 1 + BS.count 10 before
    column = 1 + i - maybe 0 (+ 1) (BS.elemIndexEnd 10 before)
    excerpt bytes
      | BS.null bytes = "<end of file>"
      | otherwise = T.pack (show (T.unpack (TE.decodeUtf8With TE.lenientDecode (BS.take 24 bytes))))

-- | The finding for an outcome, none when the file round-trips.
outcomeFinding :: FilePath -> Outcome -> Maybe Finding
outcomeFinding path o = case o of
  RoundTrips -> Nothing
  Differs line column expected got -> Just (RoundTripDiffers path line column expected got)
  NoTree message -> Just (RoundTripNoTree path message)

-- | The paths a repository's .gitmodules names, whose contents are another repository's and so are
-- not read here.
submodulePaths :: Text -> [FilePath]
submodulePaths text = [T.unpack (T.strip (T.drop 1 value)) | l <- T.lines text, let (key, value) = T.breakOn "=" l, T.strip key == "path", not (T.null value)]

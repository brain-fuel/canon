-- | Encodes facts and query answers as JSON for @canon query --json@ and reads facts back, so other
-- tools consume results without parsing datalog text. ref:dec/datalog-json
module Canon.Datalog.Json
  ( valueToJson
  , valueFromJson
  , factsToJson
  , factsFromJson
  , bindingsToJson
  ) where

import Canon.Datalog.Syntax
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as A
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text
import qualified Data.Vector as V

-- | A value as JSON: a number is a JSON number, a symbol is a bare JSON string because symbols
-- carry the kinds and statuses a consumer branches on, and a string is the object @{"string": s}@
-- so the two never collide. ref:dec/datalog-json
valueToJson :: Value -> A.Value
valueToJson = \case
  VSymbol s -> A.String s
  VString s -> A.object ["string" A..= s]
  VNumber n -> A.Number (fromInteger n)

-- | The inverse of 'valueToJson', so facts written as JSON can be loaded.
valueFromJson :: A.Value -> A.Parser Value
valueFromJson = \case
  A.String s -> pure (VSymbol s)
  A.Number n -> case (floatingOrInteger' n) of
    Just i -> pure (VNumber i)
    Nothing -> fail "expected an integer"
  A.Object o | [(k, A.String s)] <- KM.toList o, Key.toText k == "string" -> pure (VString s)
  _ -> fail "expected a symbol, a number, or {\"string\": ...}"
  where
    floatingOrInteger' n = case (A.fromJSON (A.Number n) :: A.Result Integer) of
      A.Success i -> Just i
      A.Error _ -> Nothing

-- | Facts as an object from predicate to a sorted array of tuples, each an array of values.
factsToJson :: Facts -> A.Value
factsToJson facts =
  A.object
    [ Key.fromText p A..= [map valueToJson t | t <- Set.toAscList ts]
    | (p, ts) <- Map.toAscList facts
    ]

-- | Reads facts written in the form 'factsToJson' produces.
factsFromJson :: A.Value -> Either Text Facts
factsFromJson v = either (Left . fromString') Right (A.parseEither parse v)
  where
    fromString' = Data.Text.pack
    parse = A.withObject "facts" $ \o ->
      fmap Map.fromList . mapM entry $ KM.toList o
    entry (k, rows) = do
      ts <- A.withArray "tuples" (mapM (A.withArray "tuple" (mapM valueFromJson . V.toList)) . V.toList) rows
      pure (Key.toText k, Set.fromList ts)

-- | Query answers as an array of objects from variable to value, in the order 'Canon.Datalog.Eval.query'
-- returns them, which is sorted.
bindingsToJson :: [Binding] -> A.Value
bindingsToJson bs =
  A.toJSON [A.object [Key.fromText v A..= valueToJson x | (v, x) <- Map.toAscList b] | b <- bs]

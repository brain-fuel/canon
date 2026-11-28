-- | A language profile as canon.edn writes it: a map with keyword keys in kebab case, decoded from
-- the located values of the lossless EDN tree, so a mistake is reported at the line and column of the
-- value that is wrong. The names of languages, embeds, highlight classes and signature extensions
-- are the project's, and are written as keywords or strings. ref:DEC-canon-edn-config
module Canon.Profile.Edn
  ( decodeProfile
  , profileKeys
  , decodeFidelity
  , decodeReorderable
  , fidelityKeys
  ) where

import Canon.Antlr4.Syntax (Name (..))
import Canon.Edn.Decode
import Canon.Edn.Value (Loc (..), Shape (..), Value (..))
import Canon.Profile
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

-- | The keys of a profile.
profileKeys :: [Text]
profileKeys = ["extensions", "grammar", "lexer", "parser", "start", "units", "comments", "signatures", "embeds", "highlight", "files", "fidelity", "reorderable"]

-- | A profile.
decodeProfile :: Loc -> Either DecodeError Profile
decodeProfile loc = do
  r <- record profileKeys loc
  extensions <- optional r "extensions" (sequenceOf string)
  grammar <- optional r "grammar" string
  lexer <- optional r "lexer" string
  parser <- optional r "parser" string
  source <- case (grammar, lexer, parser) of
    (Just g, Nothing, Nothing) -> Right (CombinedGrammarFile (T.unpack g))
    (Nothing, Just l, Just p) -> Right (SplitGrammarFiles (T.unpack l) (T.unpack p))
    _ -> failAt loc "a profile names either :grammar, or both :lexer and :parser"
  start <- required r "start" string
  units <- optional r "units" (sequenceOf decodeUnitRule)
  comments <- optional r "comments" decodeComments
  signatures <- optional r "signatures" (named string)
  embeds <- optional r "embeds" (named decodeEmbedding)
  highlight <- optional r "highlight" (named (sequenceOf string))
  files <- optional r "files" (sequenceOf string)
  fidelity <- optional r "fidelity" decodeFidelity
  reorderable <- optional r "reorderable" decodeReorderable
  pure
    Profile
      { profileExtensions = fromMaybe [] extensions
      , profileGrammar = source
      , profileStart = Name start
      , profileUnits = fromMaybe [] units
      , profileComments = fromMaybe defaultCommentSyntax comments
      , profileSignatures = maybe Map.empty Map.fromList signatures
      , profileEmbeds = maybe Map.empty Map.fromList embeds
      , profileHighlight = maybe Map.empty Map.fromList highlight
      , profileFiles = fromMaybe [] files
      , profileFidelity = fromMaybe Map.empty fidelity
      , profileReorderable = fromMaybe [] reorderable
      }

decodeUnitRule :: Loc -> Either DecodeError UnitRule
decodeUnitRule loc = do
  r <- record ["rule", "kind", "name", "required", "first-token", "merge-clauses"] loc
  rule <- required r "rule" string
  kind <- required r "kind" string
  unitName <- required r "name" decodeUnitName
  isRequired <- optional r "required" bool
  firstToken <- optional r "first-token" decodeFirstToken
  merge <- optional r "merge-clauses" bool
  pure (UnitRule (Name rule) kind unitName (fromMaybe True isRequired) firstToken (fromMaybe False merge))

decodeUnitName :: Loc -> Either DecodeError UnitName
decodeUnitName loc = do
  r <- record ["token", "rule", "ordinal", "index", "direct"] loc
  token <- optional r "token" string
  rule <- optional r "rule" string
  ordinal <- optional r "ordinal" bool
  index <- optional r "index" int
  direct <- optional r "direct" bool
  case (token, rule, ordinal) of
    (Just t, Nothing, Nothing) -> Right ((if direct == Just True then NameFromDirectToken else NameFromToken) (Name t) (fromMaybe 1 index))
    (Nothing, Just n, Nothing) -> Right (NameFromRule (Name n))
    (Nothing, Nothing, Just True) -> Right NameFromOrdinal
    _ -> failAt loc "a unit name comes from exactly one of :token, :rule, or :ordinal true"

decodeFirstToken :: Loc -> Either DecodeError (Maybe Name, [Text])
decodeFirstToken loc = do
  r <- record ["token", "one-of"] loc
  token <- optional r "token" string
  oneOf <- required r "one-of" (sequenceOf string)
  pure (Name <$> token, oneOf)

decodeComments :: Loc -> Either DecodeError CommentSyntax
decodeComments loc = do
  r <- record ["line", "block-open", "block-close", "strings", "outer-doc", "inner-doc", "doc-attributes", "directives", "interpolation", "join-across-blank-lines", "hidden-tags"] loc
  line <- optional r "line" string
  open <- optional r "block-open" string
  close <- optional r "block-close" string
  strings <- optional r "strings" (sequenceOf string)
  outer <- optional r "outer-doc" (sequenceOf string)
  inner <- optional r "inner-doc" (sequenceOf string)
  attributes <- optional r "doc-attributes" (sequenceOf string)
  directives <- optional r "directives" (sequenceOf string)
  interpolation <- optional r "interpolation" pair
  joins <- optional r "join-across-blank-lines" bool
  hiddenTags <- optional r "hidden-tags" (sequenceOf string)
  pure
    CommentSyntax
      { commentLine = line
      , commentBlockOpen = open
      , commentBlockClose = close
      , commentStringDelimiters = fromMaybe ["\""] strings
      , commentOuterDoc = fromMaybe [] outer
      , commentInnerDoc = fromMaybe [] inner
      , commentDocAttributes = fromMaybe [] attributes
      , commentDirectives = fromMaybe [] directives
      , commentInterpolation = interpolation
      , commentJoinAcrossBlankLines = fromMaybe False joins
      , commentHiddenTags = fromMaybe [] hiddenTags
      }
  where
    pair l = sequenceOf string l >>= \xs -> case xs of
      [o, c] -> Right (o, c)
      _ -> failAt l "an interpolation is an opener and a closer"

decodeEmbedding :: Loc -> Either DecodeError Embedding
decodeEmbedding loc = do
  r <- record ["language", "comments", "width", "doc"] loc
  language <- required r "language" string
  comments <- optional r "comments" decodeComments
  width <- optional r "width" int
  doc <- required r "doc" decodeDocStyle
  pure (Embedding language (fromMaybe defaultCommentSyntax comments) (fromMaybe 98 width) doc)

decodeDocStyle :: Loc -> Either DecodeError DocStyle
decodeDocStyle loc = do
  r <- record ["open", "continue", "blank", "banner", "markup"] loc
  open <- required r "open" string
  continue <- required r "continue" string
  blank <- required r "blank" string
  banner <- required r "banner" string
  markup <- optional r "markup" string
  pure (DocStyle open continue blank banner (fromMaybe "plain" markup))

-- | The keys a fidelity rule written as a map has.
fidelityKeys :: [Text]
fidelityKeys = ["changed"]

-- | The fidelity table of a language, which later work gives its meaning: for each kind of value, by
-- name, whether the format keeps it as it is (:round-trip), changes it by a rule written as a string
-- ({:changed "rule"}), or refuses it (:refused). Only its shape is checked here.
decodeFidelity :: Loc -> Either DecodeError (Map Text FidelityRule)
decodeFidelity loc = Map.fromList <$> named rule loc
  where
    rule l = case locShape l of
      LAtom (EKeyword "round-trip") -> Right RoundTrip
      LAtom (EKeyword "refused") -> Right Refused
      LMap _ -> do
        r <- record fidelityKeys l
        Changed <$> required r "changed" string
      _ -> failAt l ("expected :round-trip, :refused, or {:changed \"rule\"}, found " <> describe l)

-- | The sets of siblings a language lets a formatter reorder, by name; the meaning of a name is for
-- later work, and here each is a keyword or a string.
decodeReorderable :: Loc -> Either DecodeError [Text]
decodeReorderable = sequenceOf name

{-# OPTIONS_GHC -fno-cse #-}
-- | Loading a file into the green tree reuses what canon already knows: the interpreter parses it,
-- and extraction finds its units from the grammar's own labels, so the tree is tagged with the
-- same kinds and names a check reports and no second reading of a language exists.
-- ref:dec/lossless-green-tree
module Canon.IR.Load
  ( greenOfText
  , greenAndUnits
  , UnitsRead
  , greenOfFile
  , opaqueOfFile
  , Classified (..)
  , classifyBytes
  ) where

import qualified Data.ByteString as BS
import qualified Data.Vector as BV
import Canon.Antlr4.Interpret (Interpreter (..), interpretEventsStream, treeSourceStream, renderInterpretError)
import Canon.Antlr4.Parse (Events, eventTreeOver)
import Canon.Antlr4.TokenStream (TokenStream, streamOffChannel, streamTokens)
import Canon.Antlr4.Resilient (SyntaxError, renderSyntaxError)
import Canon.Antlr4.Lexical (lineTable, positionAt)
import Canon.Antlr4.Token (Token (..), defaultChannelName, isEofToken)
import Canon.CommentScan (scanCommentsWith)
import Canon.Extract.Grammar (GrammarExtractError, alternativePlans, exportLabelsDeclared, unitsFromEventsOver)
import Canon.IR.Build
import Canon.IR.Classify (Classified (..), classifyBytes)
import Canon.IR.Green (Green, Unit (..), opaqueGreen)
import Canon.Model
import Canon.Profile (Profile (..), UnitRule (..))
import qualified Data.Text as T
import Canon.Span (Located (..), Position (..), Span (..))
import qualified Data.IntMap.Strict as IntMap
import qualified Data.IntSet as IntSet
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)

-- | Parses a source text through a language's interpreter and builds its green tree, tagged with
-- the units extraction finds. A Folio page, which embeds other languages, is left untagged because
-- its units are the blocks tangle reads, not the page grammar's. The language, the project-relative
-- path and the display path are the ones extraction takes.
greenOfText :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> Text -> Either Text Built
greenOfText interpreter language profile idPath path source = do
  (built, _, _) <- greenAndUnits interpreter language profile idPath path source
  pure built

-- | The units extraction finds in one reading of a file: the root, the decisions, the doc comments
-- that document nothing, and the hidden units.
type UnitsRead = Either GrammarExtractError (CodeUnit Evidence, [Decision Evidence], [Span], Set.Set UnitId)

-- | The same, with the units that reading found and how many syntax errors it repaired. Extraction
-- reads units from the same events the tree is built over, so a caller that has no errors to report
-- takes its units from here and parses the file once, and the units are found once for the tags of
-- the tree and for the extraction. ref:dec/round-trip-gate
greenAndUnits :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> Text -> Either Text (Built, UnitsRead, Int)
greenAndUnits interpreter language profile idPath path source = do
  (allTokens, treeSource, errors) <- either (Left . renderInterpretError) Right (interpretEventsStream Nothing interpreter (map unitRuleName (profileUnits profile)) (profileStart profile) path source)
  let identifiers = identifierTokenTypes (interpreterLexer interpreter)
      isIdentifier ty text = Set.member ty identifiers && identifierShaped text
      hidden = streamOffChannel defaultChannelName allTokens
      (events, toks) = treeSourceStream treeSource
      units = unitsFromEventsOver language profile (alternativePlans (interpreterParser interpreter)) (exportLabelsDeclared (interpreterParser interpreter)) idPath path source events toks
      built = buildGreen (BuildOptions isIdentifier (unitSpans interpreter language profile units source toks) (commentRanges profile source) hidden (errorMessage errors)) source (eventTreeOver events toks)
  pure (built, units, length errors)

-- | The message of the error a repair's error node stands for: where it is and what the grammar
-- expected there. ref:dec/resilient-recovery
errorMessage :: [SyntaxError] -> Int -> Text
errorMessage errors i = case drop i errors of
  (e : _) -> T.drop 1 (renderSyntaxError "" e)
  [] -> "syntax error"

-- | Reads a file and builds its green tree, returning the source it was read as, none for a binary
-- file, which has no tree. ref:dec/opaque-files
greenOfFile :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> IO (Either Text (Maybe (Text, Built)))
greenOfFile interpreter language profile idPath path = do
  bytes <- BS.readFile path
  pure $ case classifyBytes bytes of
    Binary -> Right Nothing
    Textual source -> fmap (\built -> Just (source, built)) (greenOfText interpreter language profile idPath path source)

-- | The tree of a file no language profile reads: one opaque node holding its text, none for a
-- binary file. ref:dec/opaque-files
opaqueOfFile :: FilePath -> IO (Maybe Green)
opaqueOfFile path = do
  bytes <- BS.readFile path
  pure $ case classifyBytes bytes of
    Binary -> Nothing
    Textual source -> Just (opaqueGreen source)

-- | The spans of a file's units, as offsets. Extraction reports a span as a line and column of a
-- token's start and of a token's end, so each is turned back into an offset through the tokens
-- the tree holds.
unitSpans :: Interpreter -> Text -> Profile -> UnitsRead -> Text -> TokenStream -> [UnitSpan]
unitSpans interpreter language profile units source toks
  | language == "folio" || not (Map.null (profileEmbeds profile)) = []
  | otherwise = case root of
      Nothing -> []
      Just r -> let us = drop 1 (allUnits r) in mapMaybe (spanOf (lookups us)) us
  where
    table = lineTable source
    -- The tokens are made from the stream each time they are read, so none is held between the two passes.
    tokens () = [t | t <- streamTokens toks, not (isEofToken t)]
    -- A position as one number, a line and a column of at most sixteen million. ref:dec/parser-memory
    key (Position line column) = line * 16777216 + column
    -- Only the positions the units name are looked up, so one pass over the tokens finds each, the
    -- first token that has it, and no map of every token's position is held.
    root = case units of
      Left _ -> Nothing
      Right (r, _, _, _) -> Just r
    spanOf (startOffsets, endOffsets) u = do
      let Span from to = whereSpan (answerValue (unitWhere u))
          What name (UnitKind kind) _ = answerValue (unitWhat u)
      s <- IntMap.lookup (key from) startOffsets
      e <- IntMap.lookup (key to) endOffsets
      pure (UnitSpan (Unit kind name) s e)
    firsts wanted keyOf offsetOf = IntMap.fromListWith (\_ old -> old) [(k, offsetOf t) | t <- tokens (), let k = keyOf t, IntSet.member k wanted]
    lookups us =
      ( firsts (IntSet.fromList [key from | u <- us, let Span from _ = whereSpan (answerValue (unitWhere u))]) (key . tokenPosition) tokenStart
      , firsts (IntSet.fromList [key to | u <- us, let Span _ to = whereSpan (answerValue (unitWhere u))]) (key . positionAt table . tokenEnd) tokenEnd
      )

-- | The character ranges of a file's comments, from the scan canon uses to find comments under the
-- profile's comment syntax. A dialect profile declares none, since its comments are tokens the
-- lexer skips or the grammar reads as canonical comments, so a hidden token there is never a
-- comment: a pragma stays in the tree. ref:dec/ir-hash-encoding
commentRanges :: Profile -> Text -> [(Int, Int)]
commentRanges profile source = [(offsetOf from, offsetOf to) | Located (Span from to) _ <- scanCommentsWith (profileComments profile) source]
  where
    starts = Map.fromList (zip [1 :: Int ..] (lineStarts 0 (T.unpack source)))
    offsetOf (Position line column) = Map.findWithDefault 0 line starts + column - 1
    lineStarts offset s = offset : case s of
      [] -> []
      ('\r' : '\n' : rest) -> lineStarts (offset + 2) rest
      ('\r' : rest) -> lineStarts (offset + 1) rest
      ('\n' : rest) -> lineStarts (offset + 1) rest
      (_ : rest) -> skip (offset + 1) rest
    skip offset s = case s of
      [] -> []
      ('\r' : '\n' : rest) -> lineStarts (offset + 2) rest
      ('\r' : rest) -> lineStarts (offset + 1) rest
      ('\n' : rest) -> lineStarts (offset + 1) rest
      (_ : rest) -> skip (offset + 1) rest

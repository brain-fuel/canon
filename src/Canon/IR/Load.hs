{-# OPTIONS_GHC -fno-cse #-}
-- | Loading a file into the green tree reuses what canon already knows: the interpreter parses it,
-- and extraction finds its units from the grammar's own labels, so the tree is tagged with the
-- same kinds and names a check reports and no second reading of a language exists.
-- ref:DEC-lossless-green-tree
module Canon.IR.Load
  ( greenOfText
  , greenOfFile
  ) where

import Canon.Antlr4.Interpret (Interpreter (..), interpretEventsResilient, treeOfSource, readSourceFileEncoded, renderInterpretError)
import Canon.Antlr4.Resilient (SyntaxError, renderSyntaxError)
import Canon.Antlr4.Lexical (lineTable, positionAt)
import Canon.Antlr4.Parse (ParseTree, treeTokens)
import Canon.Antlr4.Token (Token (..), defaultChannelName, isEofToken)
import Canon.CommentScan (scanCommentsWith)
import Canon.Extract.Grammar (alternativePlans, exportLabelsDeclared, unitsFromTree)
import Canon.IR.Build
import Canon.IR.Green (Encoding, Unit (..))
import Canon.Model
import Canon.Profile (Profile (..), UnitRule (..))
import qualified Data.Text as T
import Canon.Span (Located (..), Position (..), Span (..))
import qualified Data.IntMap.Strict as IntMap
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
  (allTokens, treeSource, errors) <- either (Left . renderInterpretError) Right (interpretEventsResilient Nothing interpreter (map unitRuleName (profileUnits profile)) (profileStart profile) path source)
  let identifiers = identifierTokenTypes (interpreterLexer interpreter)
      isIdentifier ty text = Set.member ty identifiers && identifierShaped text
      hidden = filter (\t -> tokenChannel t /= defaultChannelName) allTokens
  pure (buildGreen (BuildOptions isIdentifier (unitSpans interpreter language profile idPath path source (treeOfSource treeSource)) (commentRanges profile source) hidden (errorMessage errors)) source (treeOfSource treeSource))

-- | The message of the error a repair's error node stands for: where it is and what the grammar
-- expected there. ref:DEC-resilient-recovery
errorMessage :: [SyntaxError] -> Int -> Text
errorMessage errors i = case drop i errors of
  (e : _) -> T.drop 1 (renderSyntaxError "" e)
  [] -> "syntax error"

-- | Reads a file and builds its green tree, returning the encoding the file was read with and the
-- source it was read as, since a file that is not UTF-8 is read as Latin-1 and the tree prints that
-- text; the encoding turns the text back into the file's bytes.
greenOfFile :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> IO (Either Text (Encoding, Text, Built))
greenOfFile interpreter language profile idPath path = do
  (encoding, source) <- readSourceFileEncoded path
  pure (fmap (encoding,source,) (greenOfText interpreter language profile idPath path source))

-- | The spans of a file's units, as offsets. Extraction reports a span as a line and column of a
-- token's start and of a token's end, so each is turned back into an offset through the tokens
-- the tree holds.
unitSpans :: Interpreter -> Text -> Profile -> FilePath -> FilePath -> Text -> ParseTree -> [UnitSpan]
unitSpans interpreter language profile idPath path source tree
  | language == "folio" || not (Map.null (profileEmbeds profile)) = []
  | otherwise = case unitsFromTree language profile (alternativePlans parser) (exportLabelsDeclared parser) idPath path source tree of
      Left _ -> []
      Right (root, _, _, _) -> mapMaybe spanOf (drop 1 (allUnits root))
  where
    parser = interpreterParser interpreter
    table = lineTable source
    tokens = [t | t <- treeTokens tree, not (isEofToken t)]
    -- A position as one number, a line and a column of at most sixteen million, so the maps of every
    -- token's position are compact. ref:DEC-parser-memory
    key (Position line column) = line * 16777216 + column
    startOffsets = IntMap.fromList [(key (tokenPosition t), tokenStart t) | t <- reverse tokens]
    endOffsets = IntMap.fromList [(key (positionAt table (tokenEnd t)), tokenEnd t) | t <- reverse tokens]
    spanOf u = do
      let Span from to = whereSpan (answerValue (unitWhere u))
          What name (UnitKind kind) _ = answerValue (unitWhat u)
      s <- IntMap.lookup (key from) startOffsets
      e <- IntMap.lookup (key to) endOffsets
      pure (UnitSpan (Unit kind name) s e)

-- | The character ranges of a file's comments, from the scan canon uses to find comments under the
-- profile's comment syntax. A dialect profile declares none, since its comments are tokens the
-- lexer skips or the grammar reads as canonical comments, so a hidden token there is never a
-- comment: a pragma stays in the tree. ref:DEC-ir-hash-encoding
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

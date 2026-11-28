-- | An interpreter turns a grammar value into a running lexer and parser at run time, because a
-- Rank2 record cannot hold a rule set known only when a file is read. ref:DEC-parser-generation
module Canon.Antlr4.Interpret
  ( Interpreter (..)
  , InterpretError (..)
  , loadInterpreter
  , loadCombinedInterpreter
  , interpreterFromSources
  , interpretFile
  , readSourceFile
  , readSourceFileEncoded
  , withImportedFixities
  , interpreterDeclaresFixities
  , interpretText
  , interpretTextWith
  , interpretTextTokens
  , interpretTextResilient
  , parseWithStrayComments
  , parseWithStrayCommentsEvents
  , TreeSource (..)
  , treeOfSource
  , treeSourceEvents
  , treeSourceStream
  , interpretEventsResilient
  , interpretEventsStream
  , strayCommentRules
  , renderInterpretError
  ) where

import Canon.Antlr4.Lex
import Canon.Antlr4.Lex.Adaptor (directiveSyntax, hooksForGrammarWith, preprocesses, retokenizerFor)
import Canon.Antlr4.Parse
import qualified Canon.Antlr4.Grammar as G4
import Canon.Antlr4.Predicate (predicateHookFor)
import Canon.Antlr4.Pratt (Assoc, PrattTable (..), grammarWithFixities, prattDeclarations, prattTablesOf)
import Canon.Antlr4.Resilient (SyntaxError, parseResilient)
import Canon.Antlr4.Read (ReadError (..), readGrammar, readGrammarFile, readResultGrammar, renderReadError)
import Canon.Antlr4.Query (grammarOptions, lookupRule, tokenReferences)
import Canon.Antlr4.Syntax
import Canon.Antlr4.Token (Token (..), defaultChannelName, isEofToken)
import Canon.Antlr4.TokenStream (TokenStream, streamOfTokens, streamOfVector, streamOnChannel, streamLength, streamTokens, streamVector)
import Canon.IR.Green (Encoding (..))
import Canon.Preprocessor (Choice, DirectiveSyntax)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Lazy as Map
import qualified Data.Vector as BV
import qualified Data.Set as Set
import System.FilePath (normalise, takeDirectory, (</>))
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO

-- | Holds the compiled lexer and parser for one grammar pair, so that a language is loaded once and
-- reused across files.
data Interpreter = Interpreter
  { interpreterLexer :: Grammar Span
  , interpreterParser :: Grammar Span
  , interpreterTable :: LexerTable
  , interpreterTokenize :: Text -> Either LexError [Token]
  , interpreterTokenizeWith :: Choice -> Text -> Either LexError [Token]
  , interpreterTokenizeResilient :: Choice -> Text -> ([Token], [LexRepair])
  , interpreterPreprocesses :: Bool
  , interpreterDirectives :: DirectiveSyntax
  , interpreterFixities :: FilePath -> Map.Map Text (Assoc, Int)
  -- ^ The fixities the imports of a file bring, for a grammar whose operator tables let a program
  -- declare its own. ref:DEC-pratt-tables
  }

-- | The interpreter with the fixities each file's imports bring, by the file's normalised path. A
-- file not in the map has none. ref:DEC-pratt-tables
withImportedFixities :: Map.Map FilePath (Map.Map Text (Assoc, Int)) -> Interpreter -> Interpreter
withImportedFixities byPath interpreter =
  let normalised = Map.fromList [(normalise path, fixities) | (path, fixities) <- Map.toList byPath]
   in interpreter {interpreterFixities = \path -> Map.findWithDefault Map.empty (normalise path) normalised}

-- | Whether the parser grammar has an operator table that lets a program declare fixities, so
-- that the fixities a file imports are worth finding. ref:DEC-pratt-tables
interpreterDeclaresFixities :: Interpreter -> Bool
interpreterDeclaresFixities interpreter = any (not . null . prattDeclared) (prattTablesOf (interpreterParser interpreter))

-- | The parser grammar for a file: the interpreter's, with the fixities the file's imports bring.
grammarFor :: Interpreter -> FilePath -> Grammar Span
grammarFor interpreter path = grammarWithFixities (interpreterFixities interpreter path) (interpreterParser interpreter)

-- | Reading, lexing, and parsing can each fail, and a user needs to know which stage did.
data InterpretError
  = InterpretReadError ReadError
  | InterpretLexError FilePath LexError
  | InterpretParseError FilePath ParseError
  deriving (Eq, Show)

-- | One rendering for every stage so findings and command output agree.
renderInterpretError :: InterpretError -> Text
renderInterpretError e = case e of
  InterpretReadError err -> renderReadError err
  InterpretLexError path err -> T.concat [T.pack path, ":", renderLexError err]
  InterpretParseError path err -> T.concat [T.pack path, ":", renderParseError err]

-- | Loads a lexer and parser grammar pair, the split form grammars-v4 uses for most languages.
loadInterpreter :: FilePath -> FilePath -> IO (Either InterpretError Interpreter)
loadInterpreter lexerPath parserPath = do
  lexerResult <- readGrammarWithImports lexerPath
  parserResult <- readGrammarWithImports parserPath
  pure $ do
    lexerGrammar <- lexerResult
    parserGrammar <- parserResult
    build lexerPath lexerGrammar parserGrammar

-- | Builds an interpreter from the text of a lexer and a parser grammar, each with the path it is
-- named by in messages. A grammar built in, as canon's EDN grammar is, has no file to load and
-- imports no other.
interpreterFromSources :: (FilePath, Text) -> (FilePath, Text) -> Either InterpretError Interpreter
interpreterFromSources (lexerPath, lexerText) (parserPath, parserText) = do
  lexerGrammar <- readOne lexerPath lexerText
  parserGrammar <- readOne parserPath parserText
  build lexerPath lexerGrammar parserGrammar
  where
    readOne path source = do
      read' <- either (Left . InterpretReadError) Right (readGrammar path source)
      tables <- either (\(line, message) -> Left (InterpretReadError (ReadParseError path (G4.ParseError (Position line 1) [] message)))) Right (prattDeclarations source)
      let parsed = readResultGrammar read'
      pure parsed {grammarPrequel = grammarPrequel parsed ++ tables}

-- | Loads a combined grammar, whose lexer rules and parser rules share one file.
loadCombinedInterpreter :: FilePath -> IO (Either InterpretError Interpreter)
loadCombinedInterpreter path = do
  result <- readGrammarWithImports path
  pure $ do
    grammar <- result
    build path grammar grammar

-- | Reads a grammar and the grammars it imports, found beside it as ANTLR finds them, and appends
-- their rules and modes after its own so the importing grammar's definitions win, as ANTLR's do.
-- ref:DEC-more-languages
readGrammarWithImports :: FilePath -> IO (Either InterpretError (Grammar Span))
readGrammarWithImports path = go [] path
  where
    go seen file
      | file `elem` seen = pure (Left (InterpretReadError (ReadImportCycle file)))
      | otherwise = do
          result <- readGrammarFile file
          case result of
            Left err -> pure (Left (InterpretReadError err))
            Right read' -> do
              declared <- prattDeclarations <$> TIO.readFile file
              case declared of
                Left (line, message) -> pure (Left (InterpretReadError (ReadParseError file (G4.ParseError (Position line 1) [] message))))
                Right tables -> do
                  let parsed = readResultGrammar read'
                      grammar = parsed {grammarPrequel = grammarPrequel parsed ++ tables}
                      imported = [n | PrequelImports names <- grammarPrequel grammar, Import _ (Name n) <- toList names]
                  merged <- mapM (\n -> go (file : seen) (takeDirectory file </> (T.unpack n ++ ".g4"))) imported
                  pure (foldr (\g acc -> acc >>= \main -> fmap (merge main) g) (Right grammar) merged)
    merge main extra =
      let names = [ruleName r | r <- grammarRules main]
       in main
            { grammarRules = grammarRules main ++ [r | r <- grammarRules extra, ruleName r `notElem` names]
            , grammarModes = grammarModes main ++ grammarModes extra
            , grammarPrequel = grammarPrequel main ++ [p | p@(PrequelAction (Just (Name "canon")) _) <- grammarPrequel extra]
            }
    ruleName r = case r of
      RuleParser pr -> parserRuleName pr
      RuleLexer lr -> lexerRuleName lr

build :: FilePath -> Grammar Span -> Grammar Span -> Either InterpretError Interpreter
build lexerPath lexerGrammar parserGrammar = do
  table <- either (Left . InterpretLexError lexerPath) Right (buildLexerTable lexerGrammar)
  let tokenizer choice = case hooksForGrammarWith choice lexerGrammar of
        SomeHooks hooks -> fmap (retokenizerFor lexerGrammar) . tokenizeWith hooks table
      resilient choice = case hooksForGrammarWith choice lexerGrammar of
        SomeHooks hooks -> \source -> let (toks, repairs) = tokenizeResilientWith hooks table source in (retokenizerFor lexerGrammar toks, repairs)
  Right (Interpreter lexerGrammar parserGrammar table (tokenizer Nothing) tokenizer resilient (preprocesses lexerGrammar) (directiveSyntax lexerGrammar) (const Map.empty))

-- | Parses text with a start rule and returns the tree, taking the path only for messages.
interpretText :: Interpreter -> Name -> FilePath -> Text -> Either InterpretError ParseTree
interpretText = interpretTextWith Nothing

-- | Parses text reading the conditional branches a build selects. ref:DEC-preprocessor-builds
interpretTextWith :: Choice -> Interpreter -> Name -> FilePath -> Text -> Either InterpretError ParseTree
interpretTextWith choice interpreter start path source = snd <$> interpretTextTokens choice interpreter start path source

-- | Parses text as interpretTextWith does and returns the tokens the lexer made, on every channel,
-- with the tree, so that a caller that needs the hidden tokens does not lex the file a second time,
-- which took a fifth of the time to read a file. ref:DEC-parser-memory
interpretTextTokens :: Choice -> Interpreter -> Name -> FilePath -> Text -> Either InterpretError ([Token], ParseTree)
interpretTextTokens choice interpreter start path source = do
  toks <- either (Left . InterpretLexError path) Right (interpreterTokenizeWith interpreter choice source)
  let grammar = grammarFor interpreter path
  tree <- either (Left . InterpretParseError path) Right (parseWithStrayComments (predicateHookFor grammar) grammar start toks)
  pure (toks, tree)

-- | Parses text as interpretTextTokens does, and where the file does not parse, repairs the parse
-- (Canon.Antlr4.Resilient) rather than fail: the tree holds an error node where the grammar could
-- not read, and each error comes with where it is and what was expected. A file that parses has no
-- errors. Source the lexer cannot read is set aside as a token of its own and becomes an error
-- node too, so lexing does not fail either, and every file has a tree that prints its bytes back.
-- The named rules are the grammar's declarations, which a repair does not skip over.
-- ref:DEC-resilient-recovery
interpretTextResilient :: Choice -> Interpreter -> [Name] -> Name -> FilePath -> Text -> Either InterpretError ([Token], ParseTree, [SyntaxError])
interpretTextResilient choice interpreter declarations start path source = do
  let (toks, repairs) = interpreterTokenizeResilient interpreter choice source
      grammar = grammarFor interpreter path
      hook = predicateHookFor grammar
      reasons = Map.fromList [(lexRepairStart r, renderLexReason (lexRepairError r)) | r <- repairs]
      repaired = parseResilient hook grammar start declarations reasons toks
  if not (null repairs)
    then either (Left . InterpretParseError path) (\(tree, errors) -> Right (toks, tree, errors)) repaired
    else case parseWithStrayComments hook grammar start toks of
      Right tree -> Right (toks, tree, [])
      Left (ParseNoParse _) -> either (Left . InterpretParseError path) (\(tree, errors) -> Right (toks, tree, errors)) repaired
      Left err -> Left (InterpretParseError path err)
  where
    renderLexReason err = case err of
      LexNoMatch _ mode -> "no lexer rule of mode " <> nameText mode <> " matches"
      LexEmptyModeStack _ -> "a closing construct with nothing open"
      LexEmptyMatch _ rule -> "lexer rule " <> nameText rule <> " matched the empty string"
      other -> renderLexError other

-- | The same as interpretTextResilient, with the tree as it was made, so that a caller that reads
-- the tree more than once, or only once, derives it each time and holds none, as the green tree's
-- builder does. ref:DEC-event-parser
interpretEventsResilient :: Choice -> Interpreter -> [Name] -> Name -> FilePath -> Text -> Either InterpretError ([Token], TreeSource, [SyntaxError])
interpretEventsResilient choice interpreter declarations start path source = do
  (stream, treeSource, errors) <- interpretEventsStream choice interpreter declarations start path source
  pure (streamTokens stream, treeSource, errors)

-- | The same, with the tokens the lexer made, on every channel, as a stream held flat over the
-- source rather than as a list of records, which is what a file's parse and its tree read.
-- ref:DEC-event-parser ref:DEC-data-oriented-tree
interpretEventsStream :: Choice -> Interpreter -> [Name] -> Name -> FilePath -> Text -> Either InterpretError (TokenStream, TreeSource, [SyntaxError])
interpretEventsStream choice interpreter declarations start path source = do
  let (toks, repairs) = interpreterTokenizeResilient interpreter choice source
      grammar = grammarFor interpreter path
      hook = predicateHookFor grammar
      stream = streamOfTokens source toks
      recovered = fmap (\(toks', tree, errors) -> (streamOfTokens source toks', SourceTree tree, errors)) (interpretTextResilient choice interpreter declarations start path source)
  if not (null repairs)
    then recovered
    else case parseStreamWithStrayComments hook grammar start (streamOnChannel defaultChannelName stream) of
      Right treeSource -> Right (stream, treeSource, [])
      Left (ParseNoParse _) -> recovered
      Left err -> Left (InterpretParseError path err)

-- | The comment rules a parser grammar names in its strayComment options: rules whose matches may
-- stand anywhere in a file, as a doc comment may, though the grammar accepts them only where they
-- document something or where it labels them orphan. ref:DEC-stray-comments
strayCommentRules :: Grammar ann -> [Name]
strayCommentRules grammar = [NonEmpty.last v | Option (Name "strayComment") (OptionValueName (QualifiedName v)) <- grammarOptions grammar]

-- | How many tokens before the failure a stray comment may end and still be taken for its cause.
strayWindow :: Int
strayWindow = 3

-- | How many tokens a candidate stray comment is first read from. ref:DEC-stray-comments
strayReach :: Int
strayReach = 256

-- | Parses the tokens, and where the parse fails at a stray comment, or within strayWindow tokens
-- after one, parses again without it and adds it to the root as an orphan, for as long as no
-- round moves the failure back. A doc comment may stand between any two tokens, as inside an
-- expression, and no grammar can accept it everywhere without reading every expression
-- differently, so one the grammar does not accept where it stands documents nothing. A failure no
-- stray comment explains is reported where the parse stopped before the round that did not move
-- it, which is where the first parse stopped when no stray comment comes shortly before it. A
-- grammar that names no strayComment rule parses as before. ref:DEC-stray-comments
parseWithStrayComments :: PredicateHook -> Grammar ann -> Name -> [Token] -> Either ParseError ParseTree
parseWithStrayComments hook grammar start toks = treeOfSource <$> parseWithStrayCommentsEvents hook grammar start toks

-- | A parse as it was made: a stream of events over the visible tokens when the first parse read the
-- file, from which a tree is derived each time one is asked for, or the tree a recovery made.
-- ref:DEC-event-parser
data TreeSource = SourceEvents Events TokenStream | SourceTree ParseTree

-- | The tree of a parse, built from its events when it came as events.
treeOfSource :: TreeSource -> ParseTree
treeOfSource source = case source of
  SourceEvents events toks -> eventsTreeOver events toks
  SourceTree tree -> tree

-- | The events of a parse and the tokens they index: as made when the first parse read the file, or
-- made from the tree a recovery built. ref:DEC-event-parser
treeSourceEvents :: TreeSource -> (Events, BV.Vector Token)
treeSourceEvents source = case source of
  SourceEvents events toks -> (events, streamVector toks)
  SourceTree tree -> (treeEvents tree, BV.fromList (treeTokens tree))

-- | The same, with the tokens as a stream, which is how they are held. ref:DEC-data-oriented-tree
treeSourceStream :: TreeSource -> (Events, TokenStream)
treeSourceStream source = case source of
  SourceEvents events toks -> (events, toks)
  SourceTree tree -> (treeEvents tree, streamOfVector (BV.fromList (treeTokens tree)))

-- | The same as parseWithStrayComments, without turning the events of a first parse back into a tree.
parseWithStrayCommentsEvents :: PredicateHook -> Grammar ann -> Name -> [Token] -> Either ParseError TreeSource
parseWithStrayCommentsEvents hook grammar start toks = parseStreamWithStrayComments hook grammar start (streamOfVector (BV.fromList (filter ((== defaultChannelName) . tokenChannel) toks)))

-- | The same over the visible tokens as a stream.
parseStreamWithStrayComments :: PredicateHook -> Grammar ann -> Name -> TokenStream -> Either ParseError TreeSource
parseStreamWithStrayComments hook grammar start visible = case runPreparedEvents prepared Nothing initial of
  (Right events, _) -> Right (SourceEvents events (tokensStream initial))
  (Left (ParseNoParse failure), table) | not (null strays) -> SourceTree <$> recover (streamLength visible) initial [] failure table
  (Left other, _) -> Left other
  where
    strays = strayCommentRules grammar
    plain = fmap (const ()) grammar
    openers = Set.fromList [t | r <- strays, Just rule <- [lookupRule r plain], t <- Set.toList (tokenReferences rule)]
    -- The grammar is compiled once for the file's tokens, and each round's tokens are the file's
    -- with comments removed.
    prepared = prepareParserOver hook grammar start visible
    initial = case preparedStream prepared visible of
      Just tokens -> tokens
      Nothing -> error "canon: a token list has a token its own preparation did not classify"
    -- Each round drops one comment, so a file is parsed at most once more than it holds stray
    -- comments, and a syntax error with none at it costs one parse beyond the first. A round takes
    -- over the recognizer's table of the round before, whose entries that end short of the comment
    -- hold, since the tokens before it are unchanged, so a round costs the rules around the comment
    -- and the rest of the file rather than the whole file.
    -- A round that drops a comment must not move the failure back, or the comment was not what
    -- stopped the parse and the failure is reported where it is; it may leave the failure at the
    -- same token, as when two stray comments stand side by side before it.
    recover budget current found failure@(ParseFailure f _ _) table = case strayAt current f of
      Just (k, e, comment) | budget > 0 -> do
        let rest = removeTokens k e current
        case runPrepared prepared (Just (table, k)) rest of
          (Right tree, _) -> Right (withOrphans (comment : found) tree)
          (Left (ParseNoParse next), table')
            | reached next >= reached failure -> recover (budget - 1) rest (comment : found) next table'
            | otherwise -> Left (ParseNoParse failure)
          (Left other, _) -> Left other
      _ -> Left (ParseNoParse failure)
    reached (ParseFailure _ tok _) = maybe maxBound tokenStart tok
    withOrphans found tree = case tree of
      RuleNode name alternative children -> RuleNode name alternative (children ++ map (Labeled "orphan") (reverse found))
      other -> other
    -- The stray comment that starts at the failure or ends at most strayWindow tokens before it,
    -- nearest first: a grammar whose units take an optional comment may read one as a unit's Why and
    -- fail a token or two later, at the name of what it cannot document there.
    strayAt current f = go [k | k <- [min f (tokenCount current - 1), min f (tokenCount current - 1) - 1 .. 0], Just tok <- [tokenAt current k], Set.member (tokenType tok) openers]
      where
        go ks = case ks of
          [] -> Nothing
          (k : more) -> case [(c, length (treeTokens c)) | r <- strays, Just c <- [strayWithin r current k]] of
            ((comment, size) : _)
              | size > 0 && (k == f || (k + size <= f && k + size >= f - strayWindow)) -> Just (k, k + size, comment)
              -- Comments do not overlap, so once one ends before the window every earlier one does.
              | size > 0 && k + size < f - strayWindow -> Nothing
            _ -> go more
    -- The comment is read from the next strayReach tokens before the end of the file, which hold any
    -- comment but a long one, so a candidate costs a short parse rather than one over the rest of
    -- the file; a comment that runs to the end of that span is read again from the whole rest.
    strayWithin r current k =
      let upTo m = length (takeWhile (maybe False (not . isEofToken) . tokenAt current) [k .. k + m - 1])
          short = upTo (strayReach + 1) <= strayReach
       in case strayFrom r (sliceTokens k (upTo strayReach) current) of
            Just comment | short || length (treeTokens comment) < strayReach -> Just comment
            _ | short -> Nothing
            _ -> strayFrom r (sliceTokens k (upTo (tokenCount current)) current)
    -- The longest match of the comment rule at the start of the tokens, read by a rule that takes
    -- the comment and then any tokens, compiled once for each comment rule.
    strayFrom r slice =
      let result = case preparedStream (strayParser r) (tokensStream slice) of
            Just tokens -> fst (runPrepared (strayParser r) Nothing tokens)
            Nothing -> parseVisibleTokensWith hook (withStrayRule r) (Name "canonStrayComment") (tokensList slice)
       in case result of
            Right (RuleNode _ _ (comment : _)) -> Just comment
            _ -> Nothing
    strayParsers = Map.fromList [(r, prepareParserOver hook (withStrayRule r) (Name "canonStrayComment") visible) | r <- strays]
    strayParser r = strayParsers Map.! r
    withStrayRule r = plain {grammarRules = grammarRules plain ++ [RuleParser (strayRule r)]}
    strayRule r =
      ParserRule
        { parserRuleAnn = ()
        , parserRuleName = Name "canonStrayComment"
        , parserRuleModifiers = []
        , parserRuleArguments = Nothing
        , parserRuleReturns = Nothing
        , parserRuleThrows = []
        , parserRuleLocals = Nothing
        , parserRulePrequel = []
        , parserRuleAlternatives =
            LabeledAlternative
              (Alternative () [] [ElementAtom () Nothing (AtomRuleRef r Nothing []) Nothing, ElementAtom () Nothing (AtomWildcard []) (Just (EbnfSuffix ZeroOrMore Greedy))])
              Nothing
              :| []
        , parserRuleHandlers = []
        , parserRuleFinally = Nothing
        }

-- | Reads and parses a file, so callers do not repeat the read.
interpretFile :: Interpreter -> Name -> FilePath -> IO (Either InterpretError ParseTree)
interpretFile interpreter start path = interpretText interpreter start path <$> readSourceFile path

-- | Reads a source file as UTF-8, or as Latin-1 when it is not valid UTF-8, since a language may
-- allow Latin-1 sources, as Erlang does for a file that declares coding: latin-1, and every byte
-- sequence is Latin-1. ref:DEC-source-encoding
readSourceFile :: FilePath -> IO Text
readSourceFile path = snd <$> readSourceFileEncoded path

-- | Reads a source file as readSourceFile does and says which encoding it was read as, so that a
-- tool that prints the file back can write the same bytes. ref:DEC-source-encoding
readSourceFileEncoded :: FilePath -> IO (Encoding, Text)
readSourceFileEncoded path = do
  bytes <- BS.readFile path
  pure (either (const (Latin1, TE.decodeLatin1 bytes)) (Utf8,) (TE.decodeUtf8' bytes))

-- | The fixities a Haskell module gets from the modules it imports, resolved from the texts of the
-- project's own modules without compiling any of them.
--
-- Precedent. GHC reads an infix expression as a flat list of operands and operators and
-- re-associates it in the renamer, once the fixity of every operator is known from the
-- declarations in the module and in the interface files of the modules it imports (the Haskell
-- Report, section 10.6, gives the algorithm). canon's parser is a grammar, not a renamer, so the
-- Pratt loop of Canon.Antlr4.Pratt takes the fixities as an input: the table's base fixities, then
-- these, then the file's own declarations, which the parser reads from the file's tokens.
--
-- What is resolved. A module's name, its export list, its fixity declarations and its imports are
-- read from the module's text, after comments and strings are blanked, by looking for the lines that
-- start a declaration; the module is not parsed. An import brings the fixities its target exports,
-- through the target's export list (the operators and names it lists, those of any @T(..)@ it
-- lists, and the exports of any @module M@ it re-exports, which are resolved the same way) and
-- through the import's own list or @hiding@ list. A module that is not among the project's
-- modules, such as one of a package, brings nothing, and an operator with no fixity anywhere takes
-- the grammar's default, @infixl 9@, as the Report gives an operator with no declaration.
--
-- Where this is approximate, and where the trust boundary is. A name qualified in an expression is
-- looked up unqualified, so two modules that fix the same operator differently are told apart only
-- by the order of the imports; a module that is not unique among the project's by name is taken
-- from the directory nearest the importer; fixity declarations that are local to a class or a
-- @where@ are taken as if they stood at the top of their module; conditional compilation is not
-- evaluated. GHC's renamer is the authority, and a tree built under a wrong fixity is a different
-- tree for the same bytes, never a different file. ref:DEC-pratt-tables
module Canon.Fixity
  ( ModuleFacts (..)
  , Exports (..)
  , Import (..)
  , moduleFacts
  , importedFixities
  , importedFixitiesFrom
  ) where

import Canon.Antlr4.Pratt (Assoc (..))
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeDirectory)

-- | What an export list names, for the fixities it passes on: the operators and names, spelled as
-- the fixity table spells them, the modules it re-exports, and whether it lists a type or class with
-- all or some of its members, whose operators it then passes on.
data Exports = Exports
  { exportNames :: Set.Set Text
  , exportModules :: [Text]
  , exportMembers :: Bool
  }
  deriving (Eq, Show, Read)

-- | One import: the module, whether the list hides, and the names it lists, with whether it lists
-- members of a type or class.
data Import = Import
  { importModule :: Text
  , importHiding :: Bool
  , importList :: Maybe (Set.Set Text, Bool)
  , importQualified :: Bool
  , importAlias :: Maybe Text
  }
  deriving (Eq, Show, Read)

-- | What a module's text says about fixity.
data ModuleFacts = ModuleFacts
  { factsName :: Maybe Text
  , factsExports :: Maybe Exports
  , factsDeclared :: Map.Map Text (Assoc, Int)
  , factsImports :: [Import]
  }
  deriving (Eq, Show, Read)

-- | Reads a module's text. Comments, pragmas, strings and character literals are blanked first, so
-- what is left is read by line: a declaration starts at a line with no indentation, and a fixity
-- declaration is any line, at any depth, that starts with @infixl@, @infixr@ or @infix@.
moduleFacts :: Text -> ModuleFacts
moduleFacts source = ModuleFacts name exports declared imports
  where
    blanked = blank source
    ls = T.lines blanked
    declarations = groupDeclarations ls
    headerText = case [d | d <- declarations, "module" `T.isPrefixOf` d, startsWord "module" d] of
      (d : _) -> Just d
      [] -> Nothing
    name = headerText >>= \h -> case T.words (T.drop 6 h) of
      (n : _) -> Just (T.takeWhile (\c -> isAlphaNum c || c `elem` ("._'" :: String)) n)
      [] -> Nothing
    exports = do
      h <- headerText
      n <- name
      let afterName = T.stripStart (T.drop (T.length n) (T.stripStart (T.drop 6 h)))
      case T.uncons afterName of
        Just ('(', _) -> Just (readExports (balanced afterName))
        _ -> Nothing
    declared = Map.fromList (concatMap fixityLine ls)
    imports = mapMaybe readImport [d | d <- declarations, startsWord "import" d]

-- | The declarations of a blanked text: each line with no indentation, joined with the indented
-- lines that follow it.
groupDeclarations :: [Text] -> [Text]
groupDeclarations ls = case dropWhile blankLine ls of
  [] -> []
  (l : rest) ->
    let (continuation, remaining) = span (\x -> blankLine x || indented x) rest
     in T.unwords (l : continuation) : groupDeclarations remaining
  where
    blankLine = T.all isSpace
    indented x = maybe False (isSpace . fst) (T.uncons x)

startsWord :: Text -> Text -> Bool
startsWord word line = case T.stripPrefix word line of
  Just rest -> maybe True (\(c, _) -> not (isAlphaNum c || c == '_' || c == '\'')) (T.uncons rest)
  Nothing -> False

-- | The text inside the first parenthesis of a text, to its match.
balanced :: Text -> Text
balanced t = go 0 (T.unpack (T.drop 1 t)) []
  where
    go :: Int -> String -> String -> Text
    go depth cs acc = case cs of
      [] -> T.pack (reverse acc)
      (c : rest)
        | c == '(' -> go (depth + 1) rest (c : acc)
        | c == ')' -> if depth == 0 then T.pack (reverse acc) else go (depth - 1) rest (c : acc)
        | otherwise -> go depth rest (c : acc)

-- | The items of a list, split at its top-level commas.
items :: Text -> [Text]
items t = filter (not . T.null) (map T.strip (go 0 (T.unpack t) [] []))
  where
    go :: Int -> String -> String -> [Text] -> [Text]
    go depth cs cur acc = case cs of
      [] -> reverse (T.pack (reverse cur) : acc)
      (c : rest)
        | c == '(' -> go (depth + 1) rest (c : cur) acc
        | c == ')' -> go (depth - 1) rest (c : cur) acc
        | c == ',' && depth == 0 -> go depth rest [] (T.pack (reverse cur) : acc)
        | otherwise -> go depth rest (c : cur) acc

-- | The spellings an item of an export or import list names, as the fixity table spells them: an
-- operator in parentheses is its symbols, a name is in backquotes. The second result says whether
-- the item lists members of a type or class, with @..@ or by name.
itemNames :: Text -> (Set.Set Text, Bool)
itemNames item
  | startsWord "module" item = (Set.empty, False)
  | otherwise =
      let stripped = dropKeyword (T.strip item)
          (head', members) = case T.uncons stripped of
            Just ('(', _) -> (stripped, Nothing)
            _ -> let (n, rest) = T.break (== '(') stripped in (n, if T.null rest then Nothing else Just (balanced rest))
          own = spelled (T.strip head')
          inner = maybe [] items members
       in (Set.fromList (own ++ concatMap (spelled . T.strip) (filter (/= "..") inner)), maybe False (const True) members)
  where
    dropKeyword t
      | startsWord "type" t = T.strip (T.drop 4 t)
      | startsWord "pattern" t = T.strip (T.drop 7 t)
      | otherwise = t
    spelled t = case T.uncons t of
      Just ('(', _) -> [T.strip (balanced t)]
      Just (c, _) | isAlphaNum c || c == '_' -> ["`" <> T.takeWhile (\x -> isAlphaNum x || x == '_' || x == '\'') t <> "`"]
      _ -> []

readExports :: Text -> Exports
readExports inner =
  Exports
    (Set.unions [fst (itemNames i) | i <- is])
    [T.strip (T.takeWhile (\c -> isAlphaNum c || c `elem` ("._'" :: String)) (T.stripStart (T.drop 6 i))) | i <- is, startsWord "module" i]
    (or [snd (itemNames i) | i <- is])
  where
    is = items inner

readImport :: Text -> Maybe Import
readImport declaration = case dropQualifiers (T.words (T.drop 6 declaration)) of
  (m : rest) ->
    let listText = T.dropWhile (/= '(') (T.unwords rest)
        listed = if T.null listText then Nothing else Just (balanced listText)
        names = maybe [] (map itemNames . items) listed
        hiding = "hiding" `elem` takeWhile (not . T.isPrefixOf "(") rest
        beforeList = takeWhile (not . T.isPrefixOf "(") (T.words (T.drop 6 declaration))
        alias = case dropWhile (/= "as") beforeList of
          (_ : a : _) -> Just a
          _ -> Nothing
        qualified = "qualified" `elem` beforeList
     in Just (Import (T.takeWhile (\c -> isAlphaNum c || c `elem` ("._'" :: String)) m) hiding (fmap (const (Set.unions (map fst names), or (map snd names))) listed) qualified alias)
  [] -> Nothing
  where
    dropQualifiers ws = case ws of
      (w : rest) | w `elem` ["safe", "qualified"] || T.isPrefixOf "\"" w -> dropQualifiers rest
      _ -> ws

-- | The fixities one line declares, if it is a fixity declaration.
fixityLine :: Text -> [(Text, (Assoc, Int))]
fixityLine line = case T.words (T.strip line) of
  (keyword : _) | Just assoc <- assocOf keyword ->
    let afterKeyword = T.drop (T.length keyword) (T.stripStart line)
        (digits, rest) = T.span isDigit (T.stripStart afterKeyword)
        level = if T.null digits then 9 else read (T.unpack (T.take 5 digits))
     in [(spelling, (assoc, level)) | o <- T.splitOn "," rest, let spelling = T.strip o, not (T.null spelling), T.all (not . isSpace) spelling]
  _ -> []
  where
    assocOf keyword = case keyword of
      "infixl" -> Just LeftAssoc
      "infixr" -> Just RightAssoc
      "infix" -> Just NonAssoc
      _ -> Nothing

-- | A text with its comments, strings and character literals replaced by spaces, keeping each line
-- break, so that a line that was code keeps its place. A prime after a letter or digit is part of a
-- name, not the start of a character literal.
blank :: Text -> Text
blank = T.pack . go ' ' (0 :: Int) . T.unpack
  where
    go :: Char -> Int -> String -> String
    go previous depth cs = case cs of
      [] -> []
      ('{' : '-' : rest) -> "  " ++ go ' ' (depth + 1) rest
      ('-' : '}' : rest) | depth > 0 -> "  " ++ go ' ' (depth - 1) rest
      (c : rest) | depth > 0 -> spaceOf c : go c depth rest
      ('-' : '-' : rest)
        | not (symbolic (nextAfterDashes rest)) -> "  " ++ untilNewline (go ' ' depth) rest
      ('"' : rest) -> ' ' : stringBody depth rest
      ('\'' : rest)
        | not (nameChar previous), Just (literal, after) <- charLiteral rest -> ' ' : map spaceOf literal ++ go ' ' depth after
      (c : rest) -> c : go c depth rest
    nextAfterDashes rest = case dropWhile (== '-') rest of
      (c : _) -> c
      [] -> ' '
    untilNewline continue rest = case break (== '\n') rest of
      (comment, remaining) -> map (const ' ') comment ++ continue remaining
    stringBody depth cs = case cs of
      [] -> []
      ('\\' : c : rest) -> ' ' : spaceOf c : stringBody depth rest
      ('"' : rest) -> ' ' : go ' ' depth rest
      (c : rest) -> spaceOf c : stringBody depth rest
    -- A character literal is a character or an escape and then a closing prime.
    charLiteral cs = case cs of
      ('\\' : rest) -> case break (== '\'') rest of
        (body, '\'' : after) | length body < 12 -> Just ('\\' : body ++ "'", after)
        _ -> Nothing
      (c : '\'' : after) | c /= '\'' -> Just (c : "'", after)
      _ -> Nothing
    spaceOf c = if c == '\n' then '\n' else ' '
    nameChar c = isAlphaNum c || c == '_' || c == '\''
    symbolic c = c `elem` ("!#$%&*+./<=>?@\\^|~:" :: String)

-- | The fixities each module of a project gets from the modules it imports, given the project's
-- modules as paths and texts; a module that gets none is not in the result. A module is found by
-- its name, and where several share one the nearest to the importer in the directory tree is taken.
-- What each module passes on is found by iterating to a fixpoint, each round letting a module pass on
-- what its imports passed on in the round before, so import cycles end and a module is read once
-- per round however many modules import it.
importedFixities :: [(FilePath, Text)] -> Map.Map FilePath (Map.Map Text (Assoc, Int))
importedFixities sources = importedFixitiesFrom [(path, moduleFacts text) | (path, text) <- sources]

-- | The same from modules already read, which a caller that keeps what it read for each file, as the
-- replay does for each blob, passes instead of the text.
importedFixitiesFrom :: [(FilePath, ModuleFacts)] -> Map.Map FilePath (Map.Map Text (Assoc, Int))
importedFixitiesFrom modules = Map.filter (not . Map.null) (environmentsOf final)
  where
    facts = Map.fromList modules
    byName = Map.fromListWith (++) [(n, [path]) | (path, f) <- Map.toList facts, Just n <- [factsName f]]

    -- The file a module name names for an importer: the candidate sharing most directories with it.
    resolve importer name = case sortOn (\c -> negate (common (splitDirectories (takeDirectory importer)) (splitDirectories (takeDirectory c)))) (Map.findWithDefault [] name byName) of
      (nearest : _) -> Just nearest
      [] -> Nothing
    common a b = length (takeWhile id (zipWith (==) a b))

    -- Each module's imports resolved once, with what each import lets through.
    imports = Map.mapWithKey (\path f -> [(target, i) | i <- factsImports f, Just target <- [resolve path (importModule i)], target /= path]) facts
    reexports = Map.mapWithKey (\path f -> maybe [] (\ex -> [t | m <- exportModules ex, m /= fromMaybe "" (factsName f), Just t <- [resolve path m]]) (factsExports f)) facts

    initial = Map.map (const Map.empty) facts
    final = go (0 :: Int) initial
    go k exports
      | k >= 64 || next == exports = next
      | otherwise = go (k + 1) next
      where
        next = Map.mapWithKey (passedOn exports) facts

    environmentOf exports path =
      Map.unions [restrict (importHiding i) (importList i) (Map.findWithDefault Map.empty target exports) | (target, i) <- Map.findWithDefault [] path imports]
    -- What a module sees: the fixities of its unqualified imports by their names, and every import's by
    -- the name qualified with the import's alias, or its module name where it has none, as an
    -- expression writes them.
    environmentsOf exports = Map.mapWithKey (\path _ -> seenBy exports path) facts
    seenBy exports path =
      Map.unions
        ( [ restrict (importHiding i) (importList i) available
          | (target, i) <- Map.findWithDefault [] path imports
          , not (importQualified i)
          , let available = Map.findWithDefault Map.empty target exports
          ]
            ++ [ Map.mapKeys (qualify (fromMaybe (importModule i) (importAlias i))) (restrict (importHiding i) (importList i) (Map.findWithDefault Map.empty target exports))
               | (target, i) <- Map.findWithDefault [] path imports
               ]
        )
    qualify q k = case T.stripPrefix "`" k of
      Just name -> "`" <> q <> "." <> name
      Nothing -> q <> "." <> k

    restrict hiding list available = case list of
      Nothing -> available
      Just (names, members)
        | hiding -> Map.filterWithKey (\k _ -> not (Set.member k names)) available
        | members -> available
        | otherwise -> Map.filterWithKey (\k _ -> Set.member k names) available

    -- What a module passes on: its own declarations, as its export list lets them through, what it
    -- imports that its export list names, and what the modules it re-exports pass on.
    passedOn exports path f = case factsExports f of
      Nothing -> factsDeclared f
      Just ex ->
        let own = Map.filterWithKey (\k _ -> exportMembers ex || Set.member k (exportNames ex)) (factsDeclared f)
            viaImports = Map.filterWithKey (\k _ -> Set.member k (exportNames ex)) (environmentOf exports path)
            reexported = Map.unions ([if m == fromMaybe "" (factsName f) then factsDeclared f else Map.empty | m <- exportModules ex] ++ [Map.findWithDefault Map.empty t exports | t <- Map.findWithDefault [] path reexports])
         in Map.unions [own, viaImports, reexported]

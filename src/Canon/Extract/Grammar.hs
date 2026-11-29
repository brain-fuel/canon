-- | Extraction reads units and decisions out of a parse tree by the labels the canonically commented
-- grammar carries, so nothing about a language's comment placement is written here.
-- ref:dec/grammar-carries-extraction-rules ref:dec/marker-label ref:dec/export-rule
module Canon.Extract.Grammar
  ( GrammarExtractError (..)
  , Extraction (..)
  , AlternativePlan (..)
  , loadProfileInterpreter
  , extractWithProfile
  , extractWithProfileText
  , extractWithProfileTextFrom
  , renderGrammarExtractError
  , alternativePlans
  , exportLabelsDeclared
  , ExportEntry (..)
  , parseExportEntry
  , exportRequires
  , unitsFromTree
  , unitsFromEvents
  , unitsFromEventsOver
  ) where

import Canon.Extract.Calm (calmUnits)
import Canon.Antlr4.Comment (Comment (..))
import Canon.Antlr4.Interpret
import Canon.Antlr4.Lexical (lineTable, positionAt)
import Canon.Antlr4.Parse (EventNode, EventView (..), Events, ParseTree (..), eventNodeTree, eventRoot, eventTokenNodes, eventTokens, eventTreeOver, eventView, treeEvents, treeTokens)
import Canon.Antlr4.TokenStream (TokenStream, streamOfVector)
import Canon.Antlr4.Syntax (Alternative (..), Block (..), EbnfSuffix (..), Element (..), Grammar (..), Label (..), LabeledAlternative (..), Name (..), ParserRule (..), Quantifier (OneOrMore), Rule (..), nameText)
import Canon.Antlr4.Token (Token (..), isEofToken)
import Canon.Attach (attachPreceding, firstContentLine, topOfFileComment)
import Canon.CanonicalComment (dialectCommentBody, docStringBody, licenseTokens, parseCanonicalComment, referenceTokens, toWhy)
import Canon.CommentScan (docAttributeBody, docOpenerOf, scanCommentsWith)
import Canon.Config (Config (..))
import Canon.Git.Fill (fillGitFromBlame)
import Canon.Git.Provider
import Canon.Model
import Canon.Model.Finding (Finding (..))
import Canon.Preprocessor (buildsIn, inactiveLinesIn)
import Canon.Profile
import Canon.Span (Located (..), Position (..), Span (..))
import Canon.Testing (isTestUnit)
import Data.Char (isAlphaNum, isDigit, isSpace, isUpper)
import Data.Foldable (toList)
import Data.List (group, sort, sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as BV
import qualified Data.Vector.Unboxed as V

-- | Extraction fails when the interpreter fails or when two units share an id.
data GrammarExtractError
  = GrammarInterpretError InterpretError
  | GrammarDuplicateUnitIds [UnitId]
  | GrammarArchitectureError Text
  deriving (Eq, Show)

-- | A model with the findings produced while building it.
data Extraction = Extraction
  { extractionModel :: Model Evidence
  , extractionFindings :: [Finding]
  }
  deriving (Eq, Show)

-- | What a labeled alternative says about its units: the kind and whether the comment is mandatory.
data AlternativePlan = AlternativePlan
  { planKind :: Text
  , planWhyRequired :: Bool
  }
  deriving (Eq, Show)

-- | Renders an extraction error.
renderGrammarExtractError :: GrammarExtractError -> Text
renderGrammarExtractError e = case e of
  GrammarInterpretError err -> renderInterpretError err
  GrammarArchitectureError message -> message
  GrammarDuplicateUnitIds ids -> "duplicate unit ids: " <> T.intercalate ", " (map renderUnitId ids)

-- | Loads the interpreter a profile names.
loadProfileInterpreter :: Profile -> IO (Either InterpretError Interpreter)
loadProfileInterpreter profile = case profileGrammar profile of
  CombinedGrammarFile path -> loadCombinedInterpreter path
  SplitGrammarFiles lexer parser -> loadInterpreter lexer parser

-- | Extracts a file through a profile.
extractWithProfile :: GitProvider -> Config -> Text -> Profile -> Interpreter -> FilePath -> FilePath -> IO (Either GrammarExtractError Extraction)
extractWithProfile provider config language profile interpreter idPath path =
  readSourceFile path >>= extractWithProfileText provider config language profile interpreter idPath path

-- | Extracts text through a profile, with the id path separate from the display path so ids are
-- project-relative. A file whose lexer reads #if directives is read once per build of the few that
-- together read every branch, and the units and decisions each read finds are merged by id, the
-- first build's winning; a doc comment is an orphan only when every build that reads it leaves it
-- unbound. ref:dec/preprocessor-builds
extractWithProfileText :: GitProvider -> Config -> Text -> Profile -> Interpreter -> FilePath -> FilePath -> Text -> IO (Either GrammarExtractError Extraction)
extractWithProfileText = extractWithProfileTextFrom Nothing

-- | The same, taking the units of the one build of a file that has no conditional builds from a
-- reading a caller made of it already, which holds no syntax error, so the file is not parsed
-- again. ref:dec/round-trip-gate
extractWithProfileTextFrom :: Maybe (Either GrammarExtractError (CodeUnit Evidence, [Decision Evidence], [Span], Set.Set UnitId)) -> GitProvider -> Config -> Text -> Profile -> Interpreter -> FilePath -> FilePath -> Text -> IO (Either GrammarExtractError Extraction)
extractWithProfileTextFrom preread provider config language profile interpreter idPath path source =
  case mapM readBuild choices of
    Left err -> pure (Left err)
    Right readings -> do
      let merged = foldl1 mergeUnits [r | (_, r, _, _) <- readings]
          decisions = firstById (concat [ds | (_, _, ds, _) <- readings])
          orphaned = [sp | sp <- uniqueSpans (concat [spans | (_, _, _, spans) <- readings]), all (orphanIn sp) readings]
          tagged = Set.fromList [u | d <- decisions, hasHiddenTag (profileComments profile) (whyText (answerValue (decisionWhy d))), u <- toList (decisionUnits d)]
          root = hideTagged tagged False merged
      (unitsWithGit, gitFindings) <- fillGitFromBlame provider path root
      described <- either (const Nothing) id <$> describeVersion provider
      let model = Model language (configVersion config) described [unitsWithGit] decisions
      pure (Right (Extraction model (map (OrphanDocComment path) orphaned ++ gitFindings)))
  where
    preprocessed = interpreterPreprocesses interpreter
    choices = if preprocessed then buildsIn (interpreterDirectives interpreter) source else [Nothing]
    comments = scanCommentsWith (profileComments profile) source
    readBuild choice = do
      (root, labeled, unbound, hiddenOwn) <- case preread of
        Just units | not preprocessed -> units
        _ -> do
          tree <- either (Left . GrammarInterpretError) Right (interpretTextWith choice interpreter (profileStart profile) path source)
          unitsFromTree language profile (alternativePlans (interpreterParser interpreter)) (exportLabelsDeclared (interpreterParser interpreter)) idPath path source tree
      let unread = if preprocessed then inactiveLinesIn (interpreterDirectives interpreter) choice source else Set.empty
          (attached, orphans) = extractDecisionsFor (profileComments profile) unread path source root (Set.fromList [decisionIdFor u | d <- labeled, u <- toList (decisionUnits d)]) hiddenOwn comments
      Right (unread, root, labeled ++ attached, unbound ++ map locatedSpan orphans)
    orphanIn sp (unread, _, _, spans) = Set.member (positionLine (spanStart sp)) unread || sp `elem` spans
    uniqueSpans = foldr (\sp acc -> sp : filter (/= sp) acc) []
    firstById = go Set.empty
      where
        go _ [] = []
        go seen (d : rest)
          | Set.member (decisionId d) seen = go seen rest
          | otherwise = d : go (Set.insert (decisionId d) seen) rest

-- | Merges the units two builds of one file found: a unit both found is the first's, with the
-- children of both merged, and the children are kept in source order. ref:dec/preprocessor-builds
mergeUnits :: CodeUnit Evidence -> CodeUnit Evidence -> CodeUnit Evidence
mergeUnits a b = a {unitChildren = sortOnStart (foldl insert (unitChildren a) (unitChildren b))}
  where
    insert children child = case break ((== unitId child) . unitId) children of
      (before, found : after) -> before ++ mergeUnits found child : after
      (_, []) -> children ++ [child]
    sortOnStart = sortOn (spanStart . whereSpan . answerValue . unitWhere)

-- | Whether a comment's prose holds one of the syntax's hidden tags as a word, as EDoc's @private.
-- ref:dec/hidden-label
hasHiddenTag :: CommentSyntax -> Text -> Bool
hasHiddenTag syntax body = any (`elem` map (T.dropWhileEnd (not . isAlphaNum)) (T.words body)) (commentHiddenTags syntax)

-- | Marks hidden the units a hidden tag documents, and the units inside them, unless they are tests.
hideTagged :: Set.Set UnitId -> Bool -> CodeUnit ev -> CodeUnit ev
hideTagged tagged above u =
  let hidden = above || Set.member (unitId u) tagged
   in u
        { unitRequirement = if hidden && not (unitTest u) then Hidden else unitRequirement u
        , unitChildren = map (hideTagged tagged hidden) (unitChildren u)
        }


-- | Reads the unit alternatives out of the parser grammar: a labeled alternative with a why element.
-- A why element inside an optional or repeated block is optional, as the comment property of a
-- Terraform JSON block is. ref:dec/hcl-grammar
alternativePlans :: Grammar Span -> Map.Map Name [Maybe AlternativePlan]
alternativePlans grammar = Map.fromList [(parserRuleName r, map plan (toList (parserRuleAlternatives r))) | RuleParser r <- grammarRules grammar]
  where
    plan la = case labeledAlternativeLabel la of
      Just (Name kind) | whys@(_ : _) <- concatMap whyElements (alternativeElements (labeledAlternativeBody la)) -> Just (AlternativePlan kind (and whys))
      _ -> Nothing
    whyElements e = case e of
      ElementAtom _ (Just (Label (Name "why") _)) _ suffix -> [mandatory suffix]
      ElementBlock _ (Just (Label (Name "why") _)) _ suffix -> [mandatory suffix]
      ElementBlock _ _ block suffix -> (if mandatory suffix then id else map (const False)) (concatMap (concatMap whyElements . alternativeElements) (toList (blockAlternatives block)))
      _ -> []
    mandatory suffix = case suffix of
      Nothing -> True
      Just (EbnfSuffix OneOrMore _) -> True
      Just _ -> False

-- | Tells whether a grammar labels export entries, which opts a language into the export rule.
-- ref:dec/export-rule
exportLabelsDeclared :: Grammar Span -> Bool
exportLabelsDeclared grammar = any labeled (concatMap elementsOf [r | RuleParser r <- grammarRules grammar])
  where
    elementsOf r = concatMap (alternativeElements . labeledAlternativeBody) (toList (parserRuleAlternatives r))
    labeled e = case e of
      ElementAtom _ (Just (Label (Name "export") _)) _ _ -> True
      ElementBlock _ (Just (Label (Name "export") _)) _ _ -> True
      ElementBlock _ _ block _ -> any labeled (concatMap alternativeElements (toList (blockAlternatives block)))
      _ -> False

-- | The forms an export entry takes: a name, all members, some members, or a module.
data ExportEntry
  = ExportName Text
  | ExportAll Text
  | ExportSome Text [Text]
  | ExportModule Text
  deriving (Eq, Show)

-- | Parses an export entry from its text. A module export is the word module before a module name,
-- which starts with a capital, so a name that merely starts with module, as Prolog's module_path/1
-- does, is a name. ref:dec/prolog-dialect
parseExportEntry :: Text -> ExportEntry
parseExportEntry raw
  | Just m <- T.stripPrefix "module" compact, Just (initial, _) <- T.uncons m, isUpper initial = ExportModule m
  | Just (name, rest) <- splitParen compact = if rest == ".." then ExportAll name else ExportSome name (filter (not . T.null) (T.splitOn "," rest))
  | otherwise = ExportName compact
  where
    compact = T.concat (T.words raw)
    splitParen t = case T.breakOn "(" t of
      (name, inner) | not (T.null name), not (T.null inner), Just body <- T.stripSuffix ")" (T.drop 1 inner) -> Just (name, body)
      _ -> Nothing

-- | Decides whether the export rule requires a comment on a unit. ref:dec/export-rule
exportRequires :: Maybe [ExportEntry] -> Maybe Text -> Text -> Bool
exportRequires exports parent name = case exports of
  Nothing -> plainName name
  Just entries -> any matches entries
  where
    matches entry = case entry of
      ExportName n -> n == name
      ExportAll n -> n == name || Just n == parent
      ExportSome n members -> n == name || (Just n == parent && name `elem` members)
      ExportModule _ -> False
    plainName n = not (T.null n) && not (T.any isSpace n)

-- | Builds the unit tree, its decisions, and the orphan spans from a parse tree. A unit is required
-- when its node holds an element the grammar labels required, as the C# grammar labels public and
-- protected, or when a profile's rule says so, unless its node holds an element labeled optional,
-- as the F# grammar labels private and internal; a unit whose why element is mandatory is required
-- whatever it holds. ref:dec/csharp-grammar
-- ref:dec/fsharp-grammar A unit found under an element labeled inherited needs a comment when the
-- unit enclosing it does, unless its node holds an element labeled optional, as the items of a
-- public Rust trait and the members of a public C# interface do. ref:dec/inherited-label A unit
-- rule named by ordinal numbers its units from zero in their parent. ref:dec/rust-visibility
-- Adjacent clauses of a unit rule that merges them are one unit, unless a
-- doc comment ends on the line above a later clause, which then starts a unit of its own, as the
-- @doc of another Elixir arity does. ref:dec/elixir-grammar Adjacent units of a labeled alternative
-- named with an arity merge in the same way when they share a kind and a name, as the clauses of a
-- Prolog predicate are one predicate, and a later clause with a Why of its own starts a unit.
-- ref:dec/prolog-dialect A why element that is one string literal, as a Clojure docstring is, is
-- read without its quotes and escapes, since a string is told from a docstring only by where it
-- stands. ref:dec/clojure-dialect
-- In a dialect, a unit whose node holds an
-- element labeled merge merges so with the adjacent units of its rule, kind, and name, unless a later
-- one has a Why of its own. A later clause marked hidden starts a unit of its own too.
-- ref:dec/elixir-dialect
--
-- A unit whose node holds an element labeled hidden is hidden, as Elixir's @doc false, Erlang's
-- -doc false, and Gleam's @internal mark it, and so is every unit inside it, as @moduledoc false
-- hides a module's functions; a hidden mark outside every unit hides the file. A hidden unit
-- requires no comment, whatever its rule or a required element says, unless it is a test. The ids of
-- the units marked hidden themselves come back too, so a doc comment above one is an orphan.
-- ref:dec/hidden-label
--
-- A unit whose node holds an element labeled arity is named by its name, a slash, and the arity: the
-- number of arguments in a bracketed list, as Erlang names a function info/2, the number the element
-- holds, or the number of rules among its children, as a Prolog head's arguments are; adjacent units
-- so named merge as the clauses of a predicate do. ref:dec/erlang-grammar ref:dec/prolog-dialect
--
-- Elements labeled file, outside every unit, are the Why of the file, joined in order, as Gleam joins
-- every //// comment of a module into its documentation. ref:dec/gleam-dialect
--
-- The first why element in a unit's node, outside the units nested in it, is the unit's Why wherever
-- the grammar puts it, as the @moduledoc of an Elixir module sits among its statements; any other why
-- element binds to nothing and is reported. ref:dec/elixir-dialect
--
-- A unit alternative whose node holds elements labeled declarator, outside the units nested in it,
-- is one unit per declarator, named by the what element inside it, of the alternative's kind and
-- requirement; their Why is the alternative's, one decision that binds them all, as the Groovydoc
-- above a field declaration documents each name it declares. ref:dec/declarator-label
--
-- A name written as one string literal, as a Spock feature method's, is its contents without quotes
-- or escapes, with each slash a division slash so it stays one segment of the unit id; tests are
-- still told by the name as written. ref:dec/groovy-dialect
--
-- A unit whose own alternative holds what elements is named by their texts joined with a dot, as
-- Terraform addresses a resource by its type and name; otherwise by the first what element below it.
-- An element labeled qualifier on a node that is no unit is the first part of the name of every
-- unit below it, as the type of a resource in Terraform's JSON syntax is a key above the resource's
-- own. A why element that is neither a comment nor one string literal is documentation written as
-- data, as an HCL description or a Pulumi config description is: its prose is the string's
-- contents and its citations are also read from its text. ref:dec/hcl-grammar
-- ref:dec/pulumi-yaml-grammar
--
-- A why element that holds how elements is the Why without them, the text on each side of one a
-- paragraph of its own, and a unit with several how elements has them all as its How, as a Folio
-- section's prose around its fenced blocks is its Why and the blocks its How.
-- ref:dec/folio-dialect ref:dec/section-prose-is-why
unitsFromTree :: Text -> Profile -> Map.Map Name [Maybe AlternativePlan] -> Bool -> FilePath -> FilePath -> Text -> ParseTree -> Either GrammarExtractError (CodeUnit Evidence, [Decision Evidence], [Span], Set.Set UnitId)
unitsFromTree language profile plans exportsDeclared idPath path source tree
  | language == "calm" = calmFromTree idPath path source tree
  | otherwise = unitsFromEvents language profile plans exportsDeclared idPath path source (treeEvents tree) (BV.fromList (treeTokens tree))

-- | The same over the events a parse made and the tokens they index, read in place: no ParseTree
-- is built, and a unit's nodes are kept as positions in the events, so what is held while the units
-- are found is the events, the tokens and the units. ref:dec/event-parser
unitsFromEvents :: Text -> Profile -> Map.Map Name [Maybe AlternativePlan] -> Bool -> FilePath -> FilePath -> Text -> Events -> BV.Vector Token -> Either GrammarExtractError (CodeUnit Evidence, [Decision Evidence], [Span], Set.Set UnitId)
unitsFromEvents language profile plans exportsDeclared idPath path source events = unitsFromEventsOver language profile plans exportsDeclared idPath path source events . streamOfVector

-- | The same over the tokens as a stream held flat, which is how a parse's tokens are held.
-- ref:dec/data-oriented-tree
unitsFromEventsOver :: Text -> Profile -> Map.Map Name [Maybe AlternativePlan] -> Bool -> FilePath -> FilePath -> Text -> Events -> TokenStream -> Either GrammarExtractError (CodeUnit Evidence, [Decision Evidence], [Span], Set.Set UnitId)
unitsFromEventsOver language profile plans exportsDeclared idPath path source events toks
  | language == "calm" = calmFromTree idPath path source (eventNodeTree et tree)
  | otherwise =
  case [i | i@(_ : _ : _) <- group (sort (map unitId (allUnits root)))] of
    [] -> Right (root, fileDecisions ++ fileDecision ++ decisions, unbound, hiddenOwn)
    duplicates -> Left (GrammarDuplicateUnitIds (map NonEmpty.head (map NonEmpty.fromList duplicates)))
  where
    et = eventTreeOver events toks
    tree = eventRoot
    view = eventView et
    evidence = DerivedFromParse path
    chars = V.fromList (T.unpack source)
    table = lineTable source
    fileSegments = pathIdSegments idPath
    fileId = UnitId (language :| fileSegments)
    rulesByName = Map.fromListWith (flip (++)) [(unitRuleName r, [r]) | r <- profileUnits profile]
    syntax = profileComments profile
    docEndLines =
      Set.fromList
        [ positionLine (spanEnd (locatedSpan c))
        | c <- scanCommentsWith syntax source
        , let opener = docOpenerOf syntax (commentText (locatedValue c))
        , not (maybe False (`elem` commentInnerDoc syntax) opener)
        , null (commentOuterDoc syntax) || maybe False (`elem` commentOuterDoc syntax) opener
        ]
    mergeClauses candidates = case candidates of
      (a : b : rest)
        | Just key <- candidateMerge a
        , candidateMerge b == Just key
        , candidateName a == candidateName b
        , isNothing (candidateWhy b)
        , candidateRequirement b /= Hidden
        , not (Set.member (positionLine (spanStart (treeSpan (candidateNode b))) - 1) docEndLines) ->
            mergeClauses (a {candidateClauses = candidateClauses a ++ candidateNode b : candidateClauses b} : rest)
      (a : rest) -> a : mergeClauses rest
      [] -> []
    fileHidden = not (isUnitNode tree) && isJust (labeledSubtree "hidden" tree)
    (children, unitDecisions, hiddenOwn) = collect fileHidden fileId [] False tree
    -- A Python module's docstring is the file's Why through the profile, unless the grammar labels
    -- it a why element of the start rule, as the Python dialect does. ref:dec/python-dialect
    decisions = unitDecisions ++ case pythonDoc tree of
      Just doc | language == "python", null rootWhys ->
        let sp = treeSpan doc
         in [Decision (decisionIdFor fileId) (fileId :| []) (Answer (whyFrom doc (slice sp)) (Asserted (Assertion path sp))) (Where path sp [] Nothing) Nothing]
      _ -> []
    fileWhys = labeledSubtrees "file" tree
    fileDecision = case fileWhys of
      [] -> []
      (first : _) ->
        let whySpan = treeSpan first
            whys = [whyFrom n (slice (treeSpan n)) | n <- fileWhys]
         in [ Decision
                { decisionId = decisionIdFor fileId
                , decisionUnits = fileId :| []
                , decisionWhy = Answer (Why (T.intercalate "\n\n" (map whyText whys)) (dedupe (concatMap whyReferences whys)) (dedupe (concatMap whyLicenses whys))) (Asserted (Assertion path whySpan))
                , decisionWhere = Where path whySpan [] Nothing
                , decisionVetting = Nothing
                }
            ]
    -- An export entry that holds a what element and an arity element names name/arity, as the unit
    -- it exports is named, so a Prolog nonterminal exported as name//N is the unit name/N.
    -- ref:dec/prolog-dialect
    exportEntries = if exportsDeclared then Just (map (parseExportEntry . exportText) (exportedIn tree)) else Nothing
    exportText inner = case (labeledSubtree "what" inner, labeledSubtree "arity" inner) of
      (Just w, Just a) -> T.concat [tokensText w, "/", T.pack (show (arityOf a))]
      _ -> tokensText inner
    exportedIn node = case view node of
      ViewToken _ -> []
      ViewLabeled "export" inner -> [inner]
      ViewLabeled _ inner -> exportedIn inner
      ViewRule _ _ ns -> concatMap exportedIn ns
    fileExports = case exportEntries of
      Just entries | not (null entries) -> Just (Just entries)
      Just _ -> Just Nothing
      Nothing -> Nothing
    unbound = map treeSpan (drop 1 rootWhys ++ unboundBelowRoot ++ orphansIn tree)
    -- A why element of the start rule outside every unit is the file's Why, as Rust's //! at the top
    -- of a file is; of several, the first binds and the others are orphans. ref:dec/rust-dialect
    rootWhys = case view tree of
      ViewRule _ _ ns | not (isUnitNode tree) -> [inner | c <- ns, ViewLabeled "why" inner <- [view c]]
      _ -> []
    unboundBelowRoot = case view tree of
      ViewRule _ _ ns | not (isUnitNode tree) -> concatMap (unboundWhys (qualified [] ns)) [n | n <- ns, not (isWhy n)]
      _ -> unboundWhys [] tree
    isWhy node = case view node of
      ViewLabeled "why" _ -> True
      _ -> False
    fileDecisions = case rootWhys of
      (whyNode : _) ->
        let whySpan = treeSpan whyNode
         in [ Decision
                { decisionId = decisionIdFor fileId
                , decisionUnits = fileId :| []
                , decisionWhy = Answer (whyFrom whyNode (slice whySpan)) (Asserted (Assertion path whySpan))
                , decisionWhere = Where path whySpan [] Nothing
                , decisionVetting = Nothing
                }
            ]
      [] -> []
    orphansIn node = case view node of
      ViewToken _ -> []
      ViewLabeled "orphan" inner -> [inner]
      ViewLabeled _ inner -> orphansIn inner
      ViewRule _ _ ns -> concatMap orphansIn ns
    unboundWhys prefix node =
      let (whys, units) = whysAndUnits prefix node
       in filter isComment (if isNamedUnit prefix node then drop 1 whys else whys) ++ concatMap (\(p, u) -> unboundWhys p u) units
    whysAndUnits prefix node = case view node of
      ViewToken _ -> ([], [])
      ViewLabeled "why" inner -> ([inner], [])
      ViewLabeled _ inner | isNamedUnit prefix inner -> ([], [(prefix, inner)])
      ViewLabeled _ inner -> whysAndUnits prefix inner
      ViewRule _ _ ns ->
        let inside = if isNamedUnit prefix node then [] else qualified prefix ns
            parts = [if isNamedUnit inside c then ([], [(inside, c)]) else whysAndUnits inside c | c <- ns]
         in (concatMap fst parts, concatMap snd parts)
    isNamedUnit prefix node = isUnitNode node && isJust (planName prefix node)
    root =
      CodeUnit
        { unitId = fileId
        , unitWhat = Answer (What (T.pack path) (UnitKind "file") Nothing) evidence
        , unitHow = Answer (HowAt (treeSpan tree)) evidence
        , unitWhere = Answer (Where path (treeSpan tree) [] Nothing) evidence
        , unitWho = Nothing
        , unitWhen = Nothing
        , unitRequirement = if fileHidden then Hidden else Optional
        , unitTest = False
        , unitChildren = children
        }
    collect hiddenAbove parent chain parentRequired node = collectAll hiddenAbove parent chain parentRequired [node]
    collectAll hiddenAbove parent chain parentRequired nodes =
      let built = map (build hiddenAbove parent chain parentRequired) (uniqueNames (numberOrdinals (mergeClauses (attachBindings (concatMap (found []) nodes)))))
       in ([u | (u, _, _) <- built], shareWhys (concat [d | (_, d, _) <- built]), Set.unions [h | (_, _, h) <- built])
    -- The units the declarators of one declaration make share its Why, so the comment is one decision
    -- that binds them all. ref:dec/declarator-label
    shareWhys ds = case ds of
      [] -> []
      (d : rest) ->
        let same o = whereSpan (decisionWhere o) == whereSpan (decisionWhere d)
         in d {decisionUnits = foldl (\acc o -> acc <> decisionUnits o) (decisionUnits d) (filter same rest)} : shareWhys (filter (not . same) rest)
    -- A name written as one string literal, as Spock names a feature method def 'adds two numbers'(),
    -- is its contents, without quotes or escapes, and a slash in it is a division slash, so the name
    -- stays one segment of the unit id; a test is still told by the name as written.
    -- ref:dec/groovy-dialect
    stringName t = case [inner | q <- ["'''", "\"\"\"", "'", "\""], T.length t >= 2 * T.length q, Just a <- [T.stripPrefix q t], Just inner <- [T.stripSuffix q a]] of
      (inner : _) -> T.replace "/" "\x2215" (unescape inner)
      [] -> t
    numberOrdinals candidates = go Map.empty candidates
      where
        go _ [] = []
        go counts (c : rest)
          | candidateOrdinal c =
              let k = Map.findWithDefault (0 :: Int) (candidateKind c) counts
               in c {candidateName = T.pack (show k)} : go (Map.insert (candidateKind c) (k + 1) counts) rest
          | otherwise = c : go counts rest
    -- A labeled binding belongs to the nearest unit before it, at the same level, with its name;
    -- a binding that matches no unit is not a unit, as before. ref:dec/binding-label
    attachBindings = go []
      where
        go acc [] = reverse acc
        go acc (FoundUnit c : rest) = go (c : acc) rest
        go acc (FoundBinding b : rest) = case bindingHead b of
          Just name | (before, c : after) <- break ((== name) . candidateName) acc -> go (before ++ c {candidateBindings = candidateBindings c ++ [b]} : after) rest
          _ -> go acc rest
    -- The name a binding defines: the first word, the operator run between the first word and
    -- the equals sign (an operator lexes as adjacent single symbols), or the word in backticks. An
    -- operator that defines the binding stands outside every bracket of the left-hand side and is
    -- not one a pattern uses: the as-pattern @, the lazy pattern ~, the view pattern's arrow, the
    -- wildcard of a record's braces, or a bang written before its pattern, as in f !x. So f x@(Just _)
    -- and f Plan{..} and f !x are bindings of f, where x <+> y is one of <+>. ref:dec/binding-label
    bindingHead b = case takeWhile ((`notElem` ["=", "|"]) . tokenText) [t | t <- tokensOf b, not (isEofToken t), not (isVirtual t)] of
      [] -> Nothing
      lhs@(first : rest)
        | tokenText first == "(" -> Just (T.concat (map tokenText (takeWhile ((/= ")") . tokenText) lhs) ++ [")"]))
        | (run : _) <- operatorRuns (outsideBrackets (0 :: Int) Nothing rest) -> Just (T.concat ["(", run, ")"])
        | (name : _) <- [tokenText n | (tick, n) <- zip lhs rest, tokenText tick == "`"] -> Just name
        | otherwise -> Just (tokenText first)
    -- The tokens of a left-hand side that are at bracket depth zero and are not the operators patterns use;
    -- the rest become a break, so two operators on either side of a bracket are not one run.
    outsideBrackets depth previous ts = case ts of
      [] -> []
      (t : more)
        | tokenText t `elem` ["(", "[", "{"] -> outsideBrackets (depth + 1) (Just t) more
        | tokenText t `elem` [")", "]", "}"] -> outsideBrackets (max 0 (depth - 1)) (Just t) more
        | depth > 0 -> outsideBrackets depth (Just t) more
        | patternOperator previous t more -> outsideBrackets depth (Just t) more
        | otherwise -> t : outsideBrackets depth (Just t) more
    patternOperator previous t more = tokenText t `elem` ["@", "~", "->", "..", "::", "<-", "=>", "\\"] || (tokenText t == "!" && prefixed)
      where
        spaceBefore = maybe True (\p -> tokenEnd p /= tokenStart t) previous
        spaceAfter = case more of
          (n : _) -> tokenStart n /= tokenEnd t
          [] -> True
        prefixed = spaceBefore && not spaceAfter
    operatorRuns ts = case dropWhile (not . isOperator . tokenText) ts of
      [] -> []
      (t : more) ->
        let (adjacent, rest) = spanAdjacent t more
         in T.concat (map tokenText (t : adjacent)) : operatorRuns rest
    spanAdjacent prev ts = case ts of
      (t : more) | isOperator (tokenText t), tokenStart t == tokenEnd prev -> let (a, r) = spanAdjacent t more in (t : a, r)
      _ -> ([], ts)
    -- A layout hook's virtual token carries its own kind as its text.
    isVirtual t = tokenText t == nameText (tokenType t) && nameText (tokenType t) `elem` ["VOCURLY", "VCCURLY", "SEMI"]
    isOperator t = not (T.null t) && T.all (`elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)) t
    exported chain name = case fileExports of
      Nothing -> False
      Just entries -> exportRequires entries (parentName chain) name
    parentName chain = case reverse chain of
      (p : _) -> Just p
      [] -> Nothing
    childrenOf node = case view node of
      ViewRule _ _ ns -> ns
      ViewLabeled _ inner -> [inner]
      ViewToken _ -> []
    found prefix node = case view node of
      ViewToken _ -> []
      ViewLabeled "inherited" inner -> [inherit f | f <- found prefix inner]
      ViewLabeled "binding" inner -> [FoundBinding inner]
      ViewLabeled _ inner -> found prefix inner
      ViewRule name alternative nodeChildren -> case planFor name alternative of
        Just plan | Just (unitName, ordinal) <- planName prefix node ->
          let candidate = Candidate (planKind plan) unitName (hiddenOr node (if planWhyRequired plan || (isJust (labeledSubtree "required" node) && not optional) then Required else Optional)) optional False ordinal (labeledSubtree "why" node) (labeledSubtree "how" node) (labeledSubtree "signature" node) [] node (mergeKey name plan node) []
           in case labeledSubtrees "declarator" node of
                [] -> [FoundUnit candidate]
                declarators -> [FoundUnit candidate {candidateName = fromMaybe (nameFromTokens d) (qualifiedName prefix d), candidateHow = Just d, candidateNode = d, candidateMerge = Nothing} | d <- declarators]
        _ -> case [(rule, unitName) | rule <- Map.findWithDefault [] name rulesByName, accepts rule node, Just unitName <- [nameOf rule node]] of
          ((rule, unitName) : _) -> [FoundUnit (Candidate (unitRuleKind rule) (withArity node unitName) (hiddenOr node (if (unitRuleRequired rule || isJust (labeledSubtree "required" node)) && not optional then Required else Optional)) optional False (unitRuleNameSource rule == NameFromOrdinal) (pythonDoc node) Nothing Nothing [] node (if unitRuleMergeClauses rule then Just (nameText (unitRuleName rule)) else Nothing) [])]
          [] -> concatMap (found (qualified prefix nodeChildren)) nodeChildren
        where
          optional = isJust (labeledSubtree "optional" node)
    -- Units merge as clauses when the grammar labels an element merge, as Elixir's clauses are, or
    -- names them with an arity, as a Prolog predicate's are. ref:dec/elixir-dialect
    -- ref:dec/prolog-dialect
    mergeKey name plan node
      | isJust (labeledSubtree "merge" node) = Just (nameText name <> "/" <> planKind plan)
      | isJust (labeledSubtree "arity" node) = Just (planKind plan)
      | otherwise = Nothing
    hiddenOr node requirement = if isJust (labeledSubtree "hidden" node) then Hidden else requirement
    withArity node unitName = maybe unitName (\a -> T.concat [unitName, "/", T.pack (show (arityOf a))]) (labeledSubtree "arity" node)
    inherit f = case f of
      FoundUnit c -> FoundUnit c {candidateInherits = True}
      FoundBinding b -> FoundBinding b
    -- A docstring is a string expression in the first statement of this declaration's suite.
    pythonDoc node
      | language /= "python" = Nothing
      | otherwise = do
          block <- case view node of
            ViewRule (Name "file_input") _ _ -> Just node
            _ -> listToMaybe [b | b <- childrenOf node, ViewRule (Name "block") _ _ <- [view b]]
          statement <- firstStatement block
          case filter (\(_, t) -> nameText (tokenType t) `notElem` ["NEWLINE", "INDENT", "DEDENT"] && not (isEofToken t)) (eventTokenNodes et statement) of
            [(n, t)] | nameText (tokenType t) == "STRING", isJust (pythonString (tokenText t)) -> Just n
            _ -> Nothing
    firstStatement node = case view node of
      ViewRule (Name "simple_stmt") _ _ -> Just node
      ViewRule (Name "stmt") _ ns -> listToMaybe ns >>= firstStatement
      ViewRule (Name "simple_stmts") _ ns -> listToMaybe ns >>= firstStatement
      ViewRule (Name "block") _ ns -> listToMaybe (ruleNodes ns) >>= firstStatement
      ViewRule (Name "file_input") _ ns -> listToMaybe (ruleNodes ns) >>= firstStatement
      _ -> Nothing
    ruleNodes ns = [n | n <- ns, ViewRule {} <- [view n]]
    -- Adjacent strings are one string, as Python joins them, so a docstring written "a" "b" reads
    -- ab. ref:dec/python-dialect
    pythonStrings whyNode raw = case [t | t <- tokensOf whyNode, nameText (tokenType t) == "STRING"] of
      strings@(_ : _ : _) -> T.concat <$> mapM (pythonString . tokenText) strings
      _ -> pythonString raw
    pythonString raw =
      let plain = if "r" `T.isPrefixOf` T.toLower raw || "u" `T.isPrefixOf` T.toLower raw then T.drop 1 raw else raw
       in listToMaybe [body | delimiter <- ["\"\"\"", "'''", "\"", "'"], Just middle <- [T.stripPrefix delimiter plain], Just body <- [T.stripSuffix delimiter middle]]
    planFor name alternative = Map.lookup name plans >>= \alts -> listToMaybe (drop alternative alts) >>= id
    isUnitNode node = case view node of
      ViewRule name alternative _ -> isJust (planFor name alternative) || Map.member name rulesByName
      _ -> False
    labeledSubtree wanted node = listToMaybe (labeledSubtrees wanted node)
    labeledSubtrees wanted node = labeledIn node
      where
        -- An orphan documents nothing, so the labels inside it, such as an EDoc @private between
        -- two clauses, mark neither the unit nor the file around it. ref:dec/stray-comments
        labeledIn n = case view n of
          ViewLabeled l inner | l == wanted -> [inner]
          ViewLabeled "orphan" _ -> []
          ViewLabeled _ inner -> labeledIn inner
          ViewToken _ -> []
          ViewRule _ _ ns -> concatMap (\c -> if isUnitNode (unlabel c) then [] else labeledIn c) ns
    labeledName wanted node = nameFromTokens <$> labeledSubtree wanted node
    -- A unit alternative is named by its what element, or by its position when it has an element
    -- labeled ordinal instead, as a field of a Rust tuple struct is. ref:dec/rust-dialect
    planName prefix node = case qualifiedName prefix node of
      Just unitName -> Just (withArity node unitName, False)
      Nothing -> if isJust (labeledSubtree "ordinal" node) then Just ("", True) else Nothing
    qualified prefix ns = prefix ++ [tokensText q | c <- ns, ViewLabeled "qualifier" q <- [view c]]
    qualifiedName prefix node = case prefix ++ maybe [] pure (whatText node) of
      [] -> Nothing
      parts -> Just (T.intercalate "." parts)
    whatText node = case [inner | c <- childrenOf node, ViewLabeled "what" inner <- [view c]] of
      [] -> labeledName "what" node
      whats -> Just (T.intercalate "." (map nameFromTokens whats))
    -- A unit with an element labeled arity is named name/arity. The arity is the number of arguments
    -- when the element is a bracketed list, as Erlang's arguments are; the number the element holds,
    -- as in the Prolog declaration dynamic foo/1; or else the number of rules among its children, as
    -- the arguments of a Prolog clause's head are, a head without arguments labeling an empty rule.
    -- ref:dec/erlang-grammar ref:dec/prolog-dialect
    arityOf a = case T.unpack (tokensText a) of
      digits@(_ : _) | all isDigit digits -> read digits :: Int
      _ | Just body <- bracketed (filter (not . isEofToken) (tokensOf a)) ->
            let depthAt = scanl (\d t -> d + bracketDelta (tokenText t)) (0 :: Int) body
             in if null body then 0 else 1 + length [() | (t, d) <- zip body depthAt, d == 0, tokenText t == ","]
      _ -> length [() | c <- childrenOf a, ViewRule {} <- [view (unlabel c)]]
    -- The tokens inside a list whose opening bracket is closed by its last token and no earlier one.
    bracketed ts = case ts of
      (open : more@(_ : _))
        | bracketDelta (tokenText open) == 1
        , depths <- drop 1 (scanl (\d t -> d + bracketDelta (tokenText t)) (1 :: Int) more)
        , last depths == 0
        , all (> 0) (init depths) ->
            Just (init more)
      _ -> Nothing
    bracketDelta t
      | t `elem` ["(", "[", "{", "<<"] = 1
      | t `elem` [")", "]", "}", ">>"] = -1
      | otherwise = 0 :: Int
    unlabel n = case view n of
      ViewLabeled _ inner -> unlabel inner
      _ -> n
    tokensOf = eventTokens et
    tokensText n = T.concat (map tokenText (filter (not . isEofToken) (tokensOf n)))
    -- A name is its tokens run together, with a hyphen where the source spaces a word from what
    -- follows it, so the Rust impl Deref for Guard<T, U> is named Deref-for-Guard<T,U> and a unit id
    -- holds no space. ref:dec/rust-visibility
    nameFromTokens n = joinWords (filter (not . isEofToken) (tokensOf n))
    joinWords ts = T.concat (zipWith glue (Nothing : map Just ts) ts)
    glue previous t = case previous of
      Just p
        | tokenEnd p < tokenStart t
        , Just (_, lastChar) <- T.unsnoc (tokenText p)
        , wordChar lastChar ->
            "-" <> tokenText t
      _ -> tokenText t
    wordChar ch = isAlphaNum ch || ch == '_' || ch == '\''
    uniqueNames candidates = go Map.empty candidates
      where
        go _ [] = []
        go seen (c : rest) =
          let named = stringName (candidateName c)
              key = (candidateKind c, named)
              count = Map.findWithDefault (0 :: Int) key seen
              segment = if count == 0 then named else T.concat [named, "#", T.pack (show (count + 1))]
           in (c, segment) : go (Map.insert key (count + 1) seen) rest
    build hiddenAbove parent chain parentRequired (c, segment) =
      let uid = UnitId (NonEmpty.fromList (NonEmpty.toList (unitIdSegments parent) ++ [candidateKind c, segment]))
          node = candidateNode c
          clauses = node : candidateClauses c
          ownSpan = Span (spanStart (treeSpan node)) (spanEnd (treeSpan (last clauses)))
          -- A binding's span ends at its last real token, not at the virtual brace the layout
          -- hook places on the next line.
          bindingSpans = [Span (spanStart (treeSpan b)) (maybe (spanEnd (treeSpan b)) tokenEndPosition (lastReal b)) | b <- candidateBindings c]
          lastReal b = case reverse [t | t <- tokensOf b, not (isEofToken t), not (isVirtual t)] of
            (t : _) -> Just t
            [] -> Nothing
          sp = case bindingSpans of
            [] -> ownSpan
            _ -> Span (spanStart ownSpan) (maximum (spanEnd ownSpan : map spanEnd bindingSpans))
          -- The How is the bindings when there are any, else the labeled how, else the unit's own
          -- text after its comment, so a How never contains the Why.
          howSpan = case (bindingSpans, candidateHow c) of
            (b : bs, _) -> Span (spanStart b) (maximum (map spanEnd (b : bs)))
            ([], Just h) -> treeSpan h
            ([], Nothing) -> maybe ownSpan (\w -> Span (spanEnd (treeSpan w)) (spanEnd ownSpan)) (candidateWhy c)
          hiddenSelf = candidateRequirement c == Hidden
          hidden = hiddenSelf || hiddenAbove
          (nested, nestedDecisions, nestedHidden) = collectAll hidden uid (chain ++ [stringName (candidateName c)]) required (concatMap childrenOf clauses)
          markers = [T.concat (T.words (tokensText m)) | clause <- clauses, m <- labeledSubtrees "marker" clause]
          test = isTestUnit language (candidateKind c) (candidateName c) idPath markers
          inherits = candidateInherits c && parentRequired && not (candidateOptional c)
          required = test || candidateRequirement c == Required || inherits || exported chain (candidateName c)
          requirement
            | test = Required
            | hidden = Hidden
            | required = Required
            | otherwise = Optional
          own = case candidateWhy c of
            Nothing -> []
            Just whyNode ->
              let whySpan = treeSpan whyNode
               in [ Decision
                      { decisionId = decisionIdFor uid
                      , decisionUnits = uid :| []
                      , decisionWhy = Answer (whyFrom whyNode (whySource whyNode)) (Asserted (Assertion path whySpan))
                      , decisionWhere = Where path whySpan chain Nothing
                      , decisionVetting = Nothing
                      }
                  ]
       in ( CodeUnit
              { unitId = uid
              , unitWhat = Answer (What (stringName (candidateName c)) (UnitKind (candidateKind c)) (T.strip . slice . treeSpan <$> candidateSignature c)) evidence
              , unitHow = Answer (HowText (T.strip (case candidateWhy c of
                    Just why | language == "python" -> slice (Span (spanStart ownSpan) (spanStart (treeSpan why))) <> slice (Span (spanEnd (treeSpan why)) (spanEnd ownSpan))
                    _ | null bindingSpans, hows@(_ : _ : _) <- labeledSubtrees "how" node -> T.intercalate "\n\n" (map (T.strip . slice . treeSpan) hows)
                    _ -> slice howSpan))) evidence
              , unitWhere = Answer (Where path sp chain Nothing) evidence
              , unitWho = Nothing
              , unitWhen = Nothing
              , unitRequirement = requirement
              , unitTest = test
              , unitChildren = nested
              }
          , own ++ nestedDecisions
          , if hiddenSelf then Set.insert uid nestedHidden else nestedHidden
          )
    -- The text of a why element without the how elements inside it, as a Folio section's prose is
    -- its Why around the fenced blocks that are its How; the prose on each side of a block is a
    -- paragraph of its own. ref:dec/folio-dialect ref:dec/section-prose-is-why
    whySource whyNode =
      let sp = treeSpan whyNode
          cuts = map treeSpan (labeledSubtrees "how" whyNode)
          pieces = zipWith Span (spanStart sp : map spanEnd cuts) (map spanStart cuts ++ [spanEnd sp])
       in if null cuts then slice sp else T.intercalate "\n\n" (filter (not . T.null) (map (T.strip . slice) pieces))
    whyFrom whyNode raw | language == "python", Just body <- pythonStrings whyNode raw = toWhy (parseCanonicalComment body)
    whyFrom whyNode _ | Just body <- stringWhy whyNode = Why body (referenceTokens body) (licenseTokens body)
    whyFrom whyNode raw | not (isComment whyNode) =
      let body = docStringBody raw
       in Why
            { whyText = body
            , whyReferences = dedupe (keys "ref" "ref:" whyNode ++ referenceTokens body)
            , whyLicenses = dedupe (keys "license" "license:" whyNode ++ licenseTokens body)
            }
    whyFrom whyNode raw =
      Why
        { whyText = dialectCommentBody raw
        , whyReferences = keys "ref" "ref:" whyNode
        , whyLicenses = keys "license" "license:" whyNode
        }
    -- A why element that is one string literal, as a Clojure docstring is, is its contents without
    -- the quotes and escapes, each line trimmed, and cites what its text cites.
    stringWhy whyNode = case filter (not . isEofToken) (tokensOf whyNode) of
      [t]
        | T.length (tokenText t) >= 2
        , Just inner <- T.stripPrefix "\"" (tokenText t) >>= T.stripSuffix "\"" ->
            Just (T.strip (T.intercalate "\n" (map T.strip (T.lines (unescape inner)))))
      _ -> Nothing
    unescape t = case T.breakOn "\\" t of
      (before, rest) | Just (_, after) <- T.uncons rest -> case T.uncons after of
        Just (c, more) -> before <> T.singleton (escaped c) <> unescape more
        Nothing -> before <> "\\"
      (before, _) -> before
    escaped c = case c of
      'n' -> '\n'
      't' -> '\t'
      'r' -> '\r'
      _ -> c
    -- A why element is a comment unless the grammar reads documentation as data, which it labels
    -- with a rule of its own such as an HCL template, a YAML scalar, or an EDN ledger's answer. Documentation written as data
    -- that a comment above the unit outranks is still the unit's data, not a misplaced comment, so
    -- it is no orphan. ref:dec/hcl-grammar
    isComment n = case view n of
      ViewRule (Name r) _ _ -> r `notElem` ["templateExpr", "docScalar", "answerString"]
      ViewLabeled _ inner -> isComment inner
      _ -> True
    keys label prefix n = dedupe [ReferenceKey (normalizeKey (maybe t id (T.stripPrefix prefix t))) | t <- labeledTokens label n]
    dedupe = foldr (\k acc -> k : filter (/= k) acc) []
    labeledTokens wanted n = case view n of
      ViewLabeled l inner | l == wanted -> [tokensText inner]
      ViewLabeled _ inner -> labeledTokens wanted inner
      ViewToken _ -> []
      ViewRule _ _ ns -> concatMap (labeledTokens wanted) ns
    accepts rule node = case unitRuleFirstToken rule of
      Nothing -> True
      Just (restriction, allowed) -> case [t | t <- tokensOf node, maybe True (== tokenType t) restriction] of
        (t : _) -> tokenText t `elem` allowed
        [] -> False
    nameOf rule node = case unitRuleNameSource rule of
      NameFromToken tokenName index -> tokenText <$> listToMaybe (drop (index - 1) [t | t <- tokensOf node, tokenType t == tokenName])
      NameFromDirectToken tokenName index -> tokenText <$> listToMaybe (drop (index - 1) [t | t <- directTokens node, tokenType t == tokenName])
      NameFromRule ruleName -> listToMaybe (mapMaybe (ruleText ruleName) (directChildrenDeep node))
      NameFromOrdinal -> Just ""
    ruleText wanted node = case view node of
      ViewRule name _ _ | name == wanted -> Just (nameFromTokens node)
      _ -> Nothing
    directTokens node = case view node of
      ViewRule _ _ ns -> concatMap ownToken ns
      _ -> []
    ownToken node = case view node of
      ViewToken t -> [t]
      ViewLabeled _ inner -> ownToken inner
      ViewRule {} -> []
    directChildrenDeep node = case view node of
      ViewRule _ _ ns -> ns ++ concatMap directChildrenDeep ns
      ViewLabeled _ inner -> directChildrenDeep inner
      ViewToken _ -> []
    treeSpan node = case filter (not . isEofToken) (tokensOf node) of
      [] -> Span (Position 1 1) (Position 1 1)
      ts -> Span (tokenPosition (head' ts)) (tokenEndPosition (last ts))
    tokenEndPosition t = positionAt table (tokenEnd t)
    head' xs = case xs of
      (x : _) -> x
      [] -> error "empty token list"
    slice sp = T.pack (V.toList (V.slice (offsetOf (spanStart sp)) (offsetOf (spanEnd sp) - offsetOf (spanStart sp)) chars))
    offsetOf position = offsetFromPosition source position

-- | The units of a calm file, which is read over a tree.
calmFromTree :: FilePath -> FilePath -> Text -> ParseTree -> Either GrammarExtractError (CodeUnit Evidence, [Decision Evidence], [Span], Set.Set UnitId)
calmFromTree idPath path source tree = either (Left . GrammarArchitectureError) (\(r, ds, sps) -> Right (r, ds, sps, Set.empty)) (calmUnits idPath path source tree)

data Candidate = Candidate
  { candidateKind :: Text
  , candidateName :: Text
  , candidateRequirement :: CommentRequirement
  , candidateOptional :: Bool
  , candidateInherits :: Bool
  , candidateOrdinal :: Bool
  , candidateWhy :: Maybe EventNode
  , candidateHow :: Maybe EventNode
  , candidateSignature :: Maybe EventNode
  , candidateBindings :: [EventNode]
  , candidateNode :: EventNode
  , candidateMerge :: Maybe Text
  , candidateClauses :: [EventNode]
  }

-- | What a walk of the tree finds: a unit, or a labeled binding that belongs to one.
data Found = FoundUnit Candidate | FoundBinding EventNode

offsetFromPosition :: Text -> Position -> Int
offsetFromPosition source (Position line column) =
  let linesBefore = take (line - 1) (T.splitOn "\n" source)
   in sum (map ((+ 1) . T.length) linesBefore) + column - 1

-- | Binds comments to units. A doc comment with an inner opener belongs to the innermost unit that
-- encloses it, or to the file, and the file's first one is the file's comment ahead of a comment on
-- the first line; every other comment binds to the unit directly below it. Where the syntax names
-- outer openers, a plain comment binds to nothing and is no orphan, since it is not documentation,
-- and an outer doc comment on the first line documents the item below it rather than the file, as
-- Gleam's /// above a module's first function does. A unit is taken to start above the lines
-- directly over it that hold nothing a reader of the documentation sees: directive lines, lines of
-- an #if branch that canon does not read, and, where outer openers are named, lines held by a plain
-- comment that starts its line. So a C# #if, an F# note, or a # line between an Elixir @doc and the
-- @spec below it does not part a doc comment from its unit, as no compiler lets it. Where the
-- syntax names directives, a comment in a branch canon does not read binds to nothing and is no
-- orphan, because the code it documents is not read either. ref:dec/rust-grammar
-- ref:dec/comment-attachment ref:dec/csharp-grammar ref:dec/fsharp-grammar ref:dec/gleam-grammar
-- ref:dec/elixir-grammar
--
-- Documentation written as code binds as its compiler binds it: blank lines between a doc attribute
-- and the unit below it do not part them, as Elixir's @doc and Erlang's -doc bind to the next
-- definition across them. A doc comment directly above a unit marked hidden binds to nothing and is
-- an orphan, because the mark overrides it, as a later @doc false overrides an earlier @doc.
-- ref:dec/hidden-label
extractDecisionsFor :: CommentSyntax -> Set.Set Int -> FilePath -> Text -> CodeUnit Evidence -> Set.Set DecisionId -> Set.Set UnitId -> [Located Comment] -> ([Decision Evidence], [Located Comment])
extractDecisionsFor syntax unread path source root decided hiddenOwn scanned = (map toDecision (fileInner ++ maybe [] (\c -> [(c, rootTarget)]) header ++ pairs ++ nestedInner), orphans ++ innerOrphans)
  where
    rootTarget = Located (whereSpan (answerValue (unitWhere root))) root
    comments = [c | c <- scanned, not (Set.member (positionLine (spanStart (locatedSpan c))) unread)]
    isInner c = maybe False (`elem` commentInnerDoc syntax) (docOpenerOf syntax (commentText (locatedValue c)))
    isOuter c = null (commentOuterDoc syntax) || maybe False (`elem` commentOuterDoc syntax) (docOpenerOf syntax (commentText (locatedValue c)))
    (inner, plain) = (filter isInner comments, filter (not . isInner) comments)
    rootDecided = Set.member (decisionIdFor (unitId root)) decided
    nested = [Located (whereSpan (answerValue (unitWhere u))) u | u <- drop 1 (allUnits root)]
    enclosing c = case [t | t <- nested, spanStart (locatedSpan t) <= spanStart (locatedSpan c), spanEnd (locatedSpan c) <= spanEnd (locatedSpan t)] of
      [] -> rootTarget
      found -> last found
    innerByUnit = Map.fromListWith (flip (++)) [(unitId (locatedValue t), [(c, t)]) | (c, t) <- zip inner (map enclosing inner)]
    (fileInner, rootInnerOrphans) = case Map.lookup (unitId root) innerByUnit of
      Just ((first, t) : more) | not rootDecided -> ([(first, t)], map fst more)
      Just found -> ([], map fst found)
      Nothing -> ([], [])
    outerProper c = not (null (commentOuterDoc syntax)) && maybe False (`elem` commentOuterDoc syntax) (docOpenerOf syntax (commentText (locatedValue c)))
    (header, rest)
      | rootDecided || not (null fileInner) = (Nothing, plain)
      | otherwise =
          let (found, others) = topOfFileComment (firstContentLine source) (filter (not . outerProper) plain)
           in (found, others ++ filter outerProper plain)
    targets = [overTransparent t | t <- nested, not (Set.member (decisionIdFor (unitId (locatedValue t))) decided), not (Set.member (unitId (locatedValue t)) hiddenOwn)]
    sourceLines = BV.fromList (T.lines source)
    startsItsLine (Position line column) = maybe False (T.null . T.strip . T.take (column - 1)) (sourceLines BV.!? (line - 1))
    plainCommentLines =
      Set.fromList
        [ l
        | not (null (commentOuterDoc syntax))
        , c <- rest
        , not (outerProper c)
        , startsItsLine (spanStart (locatedSpan c))
        , l <- [positionLine (spanStart (locatedSpan c)) .. positionLine (spanEnd (locatedSpan c))]
        ]
    directiveLines = Set.fromList [n | not (null (commentDirectives syntax)), (n, line) <- zip [1 :: Int ..] (T.lines source), any (`T.isPrefixOf` T.stripStart line) (commentDirectives syntax)]
    isDocAttribute c = any (`T.isPrefixOf` T.stripStart (commentText (locatedValue c))) (commentDocAttributes syntax)
    blankLine l = maybe False (T.null . T.strip) (sourceLines BV.!? (l - 1))
    lineCount = BV.length sourceLines
    belowDocAttributes =
      Set.fromList
        [ l
        | c <- rest
        , isDocAttribute c || (commentJoinAcrossBlankLines syntax && outerProper c)
        , l <- takeWhile (\l -> l <= lineCount && (blankLine l || Set.member l baseTransparent)) [positionLine (spanEnd (locatedSpan c)) + 1 ..]
        , blankLine l
        ]
    baseTransparent = Set.unions [unread, directiveLines, plainCommentLines]
    transparentLines = Set.union baseTransparent belowDocAttributes
    overTransparent t =
      let Span start end = locatedSpan t
          firstLine = until (\l -> not (Set.member (l - 1) transparentLines)) (subtract 1) (positionLine start)
       in if firstLine == positionLine start then t else t {locatedSpan = Span (Position firstLine 1) end}
    (pairs, unattached) = attachPreceding (filter isOuter rest) targets
    orphans = unattached
    bound = Set.fromList (map (unitId . locatedValue . snd) pairs)
    (nestedInner, nestedInnerOrphans) =
      foldr
        ( \(uid, found) (keep, drop') -> case found of
            ((first, t) : more)
              | uid /= unitId root, not (Set.member uid bound), not (Set.member (decisionIdFor uid) decided) -> ((first, t) : keep, map fst more ++ drop')
            _ | uid /= unitId root -> (keep, map fst found ++ drop')
            _ -> (keep, drop')
        )
        ([], [])
        (Map.toList innerByUnit)
    innerOrphans = rootInnerOrphans ++ nestedInnerOrphans
    toDecision (comment, target) =
      let u = locatedValue target
          sp = locatedSpan comment
       in Decision
            { decisionId = decisionIdFor (unitId u)
            , decisionUnits = unitId u :| []
            , decisionWhy = Answer (toWhy (parseCanonicalComment (commentBody syntax (locatedValue comment)))) (Asserted (Assertion path sp))
            , decisionWhere = Where path sp (whereChain (answerValue (unitWhere u))) Nothing
            , decisionVetting = Nothing
            }

-- | The prose of a comment: a doc attribute's string contents, or the comment's lines without their
-- markers. ref:dec/elixir-grammar
commentBody :: CommentSyntax -> Comment -> Text
commentBody syntax c
  | isDocAttribute = docAttributeBody syntax (commentText c)
  | otherwise = T.strip (T.unlines (map stripMarker (T.lines (commentText c))))
  where
    isDocAttribute = any (`T.isPrefixOf` T.stripStart (commentText c)) (commentDocAttributes syntax)
    stripMarker line =
      let trimmed = T.stripStart line
       in T.strip (T.dropWhile (\ch -> not (isAlphaNum ch) && ch /= '(' && ch /= '[' && ch /= '\'' && ch /= '"' && ch /= '`' && ch /= '<' && ch /= '@') trimmed)

{-# OPTIONS_GHC -Wno-unused-imports #-}
-- | The extraction of units as it was when it read a ParseTree, kept as the reference the extraction
-- over events is compared with on every file of the corpus. It is a copy of unitsFromTree of
-- Canon.Extract.Grammar from before the events replaced the tree, and nothing else uses it.
-- ref:dec/event-parser
module Canon.Extract.GrammarOracle (unitsFromTree) where

import Canon.Extract.Calm (calmUnits)
import Canon.Antlr4.Comment (Comment (..))
import Canon.Antlr4.Interpret
import Canon.Antlr4.Lexical (lineTable, positionAt)
import Canon.Antlr4.Parse (ParseTree (..), treeTokens)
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
import Canon.Extract.Grammar (AlternativePlan (..), GrammarExtractError (..), exportRequires, parseExportEntry)

unitsFromTree :: Text -> Profile -> Map.Map Name [Maybe AlternativePlan] -> Bool -> FilePath -> FilePath -> Text -> ParseTree -> Either GrammarExtractError (CodeUnit Evidence, [Decision Evidence], [Span], Set.Set UnitId)
unitsFromTree language profile plans exportsDeclared idPath path source tree
  | language == "calm" = either (Left . GrammarArchitectureError) (\(r, ds, sps) -> Right (r, ds, sps, Set.empty)) (calmUnits idPath path source tree)
  | otherwise =
  case [i | i@(_ : _ : _) <- group (sort (map unitId (allUnits root)))] of
    [] -> Right (root, fileDecisions ++ fileDecision ++ decisions, unbound, hiddenOwn)
    duplicates -> Left (GrammarDuplicateUnitIds (map NonEmpty.head (map NonEmpty.fromList duplicates)))
  where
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
    exportedIn node = case node of
      TokenNode _ -> []
      Labeled "export" inner -> [inner]
      Labeled _ inner -> exportedIn inner
      RuleNode _ _ ns -> concatMap exportedIn ns
    fileExports = case exportEntries of
      Just entries | not (null entries) -> Just (Just entries)
      Just _ -> Just Nothing
      Nothing -> Nothing
    unbound = map treeSpan (drop 1 rootWhys ++ unboundBelowRoot ++ orphansIn tree)
    -- A why element of the start rule outside every unit is the file's Why, as Rust's //! at the top
    -- of a file is; of several, the first binds and the others are orphans. ref:dec/rust-dialect
    rootWhys = case tree of
      RuleNode _ _ ns | not (isUnitNode tree) -> [inner | Labeled "why" inner <- ns]
      _ -> []
    unboundBelowRoot = case tree of
      RuleNode _ _ ns | not (isUnitNode tree) -> concatMap (unboundWhys (qualified [] ns)) [n | n <- ns, not (isWhy n)]
      _ -> unboundWhys [] tree
    isWhy node = case node of
      Labeled "why" _ -> True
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
    orphansIn node = case node of
      TokenNode _ -> []
      Labeled "orphan" inner -> [inner]
      Labeled _ inner -> orphansIn inner
      RuleNode _ _ ns -> concatMap orphansIn ns
    unboundWhys prefix node =
      let (whys, units) = whysAndUnits prefix node
       in filter isComment (if isNamedUnit prefix node then drop 1 whys else whys) ++ concatMap (\(p, u) -> unboundWhys p u) units
    whysAndUnits prefix node = case node of
      TokenNode _ -> ([], [])
      Labeled "why" inner -> ([inner], [])
      Labeled _ inner | isNamedUnit prefix inner -> ([], [(prefix, inner)])
      Labeled _ inner -> whysAndUnits prefix inner
      RuleNode _ _ ns ->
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
    bindingHead b = case takeWhile ((`notElem` ["=", "|"]) . tokenText) [t | t <- treeTokens b, not (isEofToken t), not (isVirtual t)] of
      [] -> Nothing
      lhs@(first : rest)
        | tokenText first == "(" -> Just (T.concat (map tokenText (takeWhile ((/= ")") . tokenText) lhs) ++ [")"]))
        | (run : _) <- operatorRuns (outsideBrackets (0 :: Int) Nothing rest) -> Just (T.concat ["(", run, ")"])
        | (name : _) <- [tokenText n | (tick, n) <- zip lhs rest, tokenText tick == "`"] -> Just name
        | otherwise -> Just (tokenText first)
    -- The tokens of a left-hand side that are at bracket depth zero and are not the operators patterns use;
    -- the rest become a break, so two operators on either side of a bracket are not one run.
    outsideBrackets depth previous toks = case toks of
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
    operatorRuns toks = case dropWhile (not . isOperator . tokenText) toks of
      [] -> []
      (t : more) ->
        let (adjacent, rest) = spanAdjacent t more
         in T.concat (map tokenText (t : adjacent)) : operatorRuns rest
    spanAdjacent prev toks = case toks of
      (t : more) | isOperator (tokenText t), tokenStart t == tokenEnd prev -> let (a, r) = spanAdjacent t more in (t : a, r)
      _ -> ([], toks)
    -- A layout hook's virtual token carries its own kind as its text.
    isVirtual t = tokenText t == nameText (tokenType t) && nameText (tokenType t) `elem` ["VOCURLY", "VCCURLY", "SEMI"]
    isOperator t = not (T.null t) && T.all (`elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)) t
    exported chain name = case fileExports of
      Nothing -> False
      Just entries -> exportRequires entries (parentName chain) name
    parentName chain = case reverse chain of
      (p : _) -> Just p
      [] -> Nothing
    childrenOf node = case node of
      RuleNode _ _ ns -> ns
      Labeled _ inner -> [inner]
      TokenNode _ -> []
    found prefix node = case node of
      TokenNode _ -> []
      Labeled "inherited" inner -> [inherit f | f <- found prefix inner]
      Labeled "binding" inner -> [FoundBinding inner]
      Labeled _ inner -> found prefix inner
      RuleNode name alternative nodeChildren -> case planFor name alternative of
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
          block <- case node of
            RuleNode (Name "file_input") _ _ -> Just node
            _ -> listToMaybe [b | b@(RuleNode (Name "block") _ _) <- childrenOf node]
          statement <- firstStatement block
          case filter (\t -> nameText (tokenType t) `notElem` ["NEWLINE", "INDENT", "DEDENT"] && not (isEofToken t)) (treeTokens statement) of
            [t] | nameText (tokenType t) == "STRING", isJust (pythonString (tokenText t)) -> Just (TokenNode t)
            _ -> Nothing
    firstStatement node = case node of
      RuleNode (Name "simple_stmt") _ _ -> Just node
      RuleNode (Name "stmt") _ ns -> listToMaybe ns >>= firstStatement
      RuleNode (Name "simple_stmts") _ ns -> listToMaybe ns >>= firstStatement
      RuleNode (Name "block") _ ns -> listToMaybe [n | n@RuleNode {} <- ns] >>= firstStatement
      RuleNode (Name "file_input") _ ns -> listToMaybe [n | n@RuleNode {} <- ns] >>= firstStatement
      _ -> Nothing
    -- Adjacent strings are one string, as Python joins them, so a docstring written "a" "b" reads
    -- ab. ref:dec/python-dialect
    pythonStrings whyNode raw = case [t | t <- treeTokens whyNode, nameText (tokenType t) == "STRING"] of
      strings@(_ : _ : _) -> T.concat <$> mapM (pythonString . tokenText) strings
      _ -> pythonString raw
    pythonString raw =
      let plain = if "r" `T.isPrefixOf` T.toLower raw || "u" `T.isPrefixOf` T.toLower raw then T.drop 1 raw else raw
       in listToMaybe [body | delimiter <- ["\"\"\"", "'''", "\"", "'"], Just middle <- [T.stripPrefix delimiter plain], Just body <- [T.stripSuffix delimiter middle]]
    planFor name alternative = Map.lookup name plans >>= \alts -> listToMaybe (drop alternative alts) >>= id
    isUnitNode node = case node of
      RuleNode name alternative _ -> isJust (planFor name alternative) || Map.member name rulesByName
      _ -> False
    labeledSubtree wanted node = listToMaybe (labeledSubtrees wanted node)
    labeledSubtrees wanted node = labeledIn node
      where
        -- An orphan documents nothing, so the labels inside it, such as an EDoc @private between
        -- two clauses, mark neither the unit nor the file around it. ref:dec/stray-comments
        labeledIn n = case n of
          Labeled l inner | l == wanted -> [inner]
          Labeled "orphan" _ -> []
          Labeled _ inner -> labeledIn inner
          TokenNode _ -> []
          RuleNode _ _ ns -> concatMap (\c -> if isUnitNode (unlabel c) then [] else labeledIn c) ns
    labeledName wanted node = nameFromTokens <$> labeledSubtree wanted node
    -- A unit alternative is named by its what element, or by its position when it has an element
    -- labeled ordinal instead, as a field of a Rust tuple struct is. ref:dec/rust-dialect
    planName prefix node = case qualifiedName prefix node of
      Just unitName -> Just (withArity node unitName, False)
      Nothing -> if isJust (labeledSubtree "ordinal" node) then Just ("", True) else Nothing
    qualified prefix ns = prefix ++ [tokensText q | Labeled "qualifier" q <- ns]
    qualifiedName prefix node = case prefix ++ maybe [] pure (whatText node) of
      [] -> Nothing
      parts -> Just (T.intercalate "." parts)
    whatText node = case [inner | Labeled "what" inner <- childrenOf node] of
      [] -> labeledName "what" node
      whats -> Just (T.intercalate "." (map nameFromTokens whats))
    -- A unit with an element labeled arity is named name/arity. The arity is the number of arguments
    -- when the element is a bracketed list, as Erlang's arguments are; the number the element holds,
    -- as in the Prolog declaration dynamic foo/1; or else the number of rules among its children, as
    -- the arguments of a Prolog clause's head are, a head without arguments labeling an empty rule.
    -- ref:dec/erlang-grammar ref:dec/prolog-dialect
    arityOf a = case T.unpack (tokensText a) of
      digits@(_ : _) | all isDigit digits -> read digits :: Int
      _ | Just body <- bracketed (filter (not . isEofToken) (treeTokens a)) ->
            let depthAt = scanl (\d t -> d + bracketDelta (tokenText t)) (0 :: Int) body
             in if null body then 0 else 1 + length [() | (t, d) <- zip body depthAt, d == 0, tokenText t == ","]
      _ -> length [() | RuleNode {} <- map unlabel (childrenOf a)]
    -- The tokens inside a list whose opening bracket is closed by its last token and no earlier one.
    bracketed toks = case toks of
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
    unlabel n = case n of
      Labeled _ inner -> unlabel inner
      _ -> n
    tokensText n = T.concat (map tokenText (filter (not . isEofToken) (treeTokens n)))
    -- A name is its tokens run together, with a hyphen where the source spaces a word from what
    -- follows it, so the Rust impl Deref for Guard<T, U> is named Deref-for-Guard<T,U> and a unit id
    -- holds no space. ref:dec/rust-visibility
    nameFromTokens n = joinWords (filter (not . isEofToken) (treeTokens n))
    joinWords toks = T.concat (zipWith glue (Nothing : map Just toks) toks)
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
          bindingSpans = [Span (spanStart (treeSpan b)) (maybe (spanEnd (treeSpan b)) (spanEnd . treeSpan . TokenNode) (lastReal b)) | b <- candidateBindings c]
          lastReal b = case reverse [t | t <- treeTokens b, not (isEofToken t), not (isVirtual t)] of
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
    stringWhy whyNode = case filter (not . isEofToken) (treeTokens whyNode) of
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
    -- with a rule of its own such as an HCL template or a YAML scalar. Documentation written as data
    -- that a comment above the unit outranks is still the unit's data, not a misplaced comment, so
    -- it is no orphan. ref:dec/hcl-grammar
    isComment n = case n of
      RuleNode (Name r) _ _ -> r `notElem` ["templateExpr", "docScalar", "answerString"]
      Labeled _ inner -> isComment inner
      _ -> True
    keys label prefix n = dedupe [ReferenceKey (normalizeKey (maybe t id (T.stripPrefix prefix t))) | t <- labeledTokens label n]
    dedupe = foldr (\k acc -> k : filter (/= k) acc) []
    labeledTokens wanted n = case n of
      Labeled l inner | l == wanted -> [tokensText inner]
      Labeled _ inner -> labeledTokens wanted inner
      TokenNode _ -> []
      RuleNode _ _ ns -> concatMap (labeledTokens wanted) ns
    accepts rule node = case unitRuleFirstToken rule of
      Nothing -> True
      Just (restriction, allowed) -> case [t | t <- treeTokens node, maybe True (== tokenType t) restriction] of
        (t : _) -> tokenText t `elem` allowed
        [] -> False
    nameOf rule node = case unitRuleNameSource rule of
      NameFromToken tokenName index -> tokenText <$> listToMaybe (drop (index - 1) [t | t <- treeTokens node, tokenType t == tokenName])
      NameFromDirectToken tokenName index -> tokenText <$> listToMaybe (drop (index - 1) [t | t <- directTokens node, tokenType t == tokenName])
      NameFromRule ruleName -> listToMaybe (mapMaybe (ruleText ruleName) (directChildrenDeep node))
      NameFromOrdinal -> Just ""
    ruleText wanted node = case node of
      RuleNode name _ _ | name == wanted -> Just (nameFromTokens node)
      _ -> Nothing
    directTokens node = case node of
      RuleNode _ _ ns -> concatMap ownToken ns
      _ -> []
    ownToken node = case node of
      TokenNode t -> [t]
      Labeled _ inner -> ownToken inner
      RuleNode {} -> []
    directChildrenDeep node = case node of
      RuleNode _ _ ns -> ns ++ concatMap directChildrenDeep ns
      Labeled _ inner -> directChildrenDeep inner
      TokenNode _ -> []
    treeSpan node = case filter (not . isEofToken) (treeTokens node) of
      [] -> Span (Position 1 1) (Position 1 1)
      toks -> Span (tokenPosition (head' toks)) (positionAt table (tokenEnd (last toks)))
    head' xs = case xs of
      (x : _) -> x
      [] -> error "empty token list"
    slice sp = T.pack (V.toList (V.slice (offsetOf (spanStart sp)) (offsetOf (spanEnd sp) - offsetOf (spanStart sp)) chars))
    offsetOf position = offsetFromPosition source position

data Candidate = Candidate
  { candidateKind :: Text
  , candidateName :: Text
  , candidateRequirement :: CommentRequirement
  , candidateOptional :: Bool
  , candidateInherits :: Bool
  , candidateOrdinal :: Bool
  , candidateWhy :: Maybe ParseTree
  , candidateHow :: Maybe ParseTree
  , candidateSignature :: Maybe ParseTree
  , candidateBindings :: [ParseTree]
  , candidateNode :: ParseTree
  , candidateMerge :: Maybe Text
  , candidateClauses :: [ParseTree]
  }

-- | What a walk of the tree finds: a unit, or a labeled binding that belongs to one.
data Found = FoundUnit Candidate | FoundBinding ParseTree

offsetFromPosition :: Text -> Position -> Int
offsetFromPosition source (Position line column) =
  let linesBefore = take (line - 1) (T.splitOn "\n" source)
   in sum (map ((+ 1) . T.length) linesBefore) + column - 1


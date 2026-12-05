---
id: canon.repository-ir
kind: explanation
title: The repository as data, a design pass for canon 0.4
---
# The repository as data: P1 design pass

This page works through canon 0.4's open design items with examples, before any code. It covers:

- the lossless tree;
- what a semantic hash covers;
- how the matcher derives lineage across refactors;
- what the registry has to store;
- how newspaper order ranks siblings.

The plan this page refines is the owner's approved plan of 2026-11-20. Each section ends with the choices it leaves open.

## 1. The lossless tree

canon's parser today keeps one tree per rule and span (dec/one-tree-per-span). Its leaves are only the tokens the parser reads. Whitespace skipped by the lexer and comments on the hidden channel are not in the tree.

Every token still carries its start and end offsets, so the bytes between two tokens are known. The lossless tree adds them back as **trivia**: each gap becomes trivia attached to the token that follows it, as Roslyn does, and the end of the file attaches to `EOF`. No lexer change is needed, and every byte of the file belongs to exactly one leaf.

A Haskell file:

```haskell
-- | Doubles a number.
double :: Int -> Int
double x = x * 2
```

Its green tree, printed by `canon spit --view ir` (abridged; the Haskell grammar reads layout whitespace as tokens, so here the gaps are leaves rather than trivia, and the signature and equation together are one unit wrapper, placed the same whether the file holds other declarations or not, so a unit's semantic hash never depends on its neighbours):

```clojure
#canon/ir
{:version 2
 :root
 #canon/node
 {:kind "module"
  :sem #blake3 "c138…"
  :pres #blake3 "c6d8…"
  :children
  [#canon/node
   {:kind "body"
    :children
    [#canon/node
     {:kind "topdecls"
      :children
      [#canon/node
       {:kind "unit"                          ; a unit of several nodes: one wrapper, alone or among others
        :unit {:kind "function" :name "double"}
        :sem #blake3 "ab3e…"
        :pres #blake3 "fbb3…"
        :shape #blake3 "088b…"
        :children
        [#canon/node
         {:kind "topdecl"
          :children
          [#canon/node
           {:kind "canonicalComment"
            :labels ["why"]
            :children
            [#canon/leaf {:type "DOC_OPEN" :text "-- |" :role :code}
             #canon/node
             {:kind "docPart"
              :children
              [#canon/leaf {:type "DOC_WORD" :text "Doubles" :role :identifier :trivia [#canon/trivia {:kind :whitespace :text " "}]}]}
             …]}
           …]}
         …]}]}]}
   #canon/leaf {:type "NEWLINE" :text "\n" :role :code}
   #canon/leaf {:type "EOF" :text "" :role :code}]}}
```

The shape is fixed, and the encoding is `dec/ir-edn-encoding`:

- A branch is `#canon/node` with `:kind`, `:labels` (the grammar labels, when there are any), `:unit` (on a unit), the hashes and `:children`. A leaf is `#canon/leaf` with `:type`, `:text`, `:role` and its `:trivia`. Trivia is `#canon/trivia` with `:kind` (`:whitespace` or `:skipped`, the latter being a comment the lexer skipped) and `:text`. There is no separate token tag: a leaf is the token.
- The hashes are printed on the root and on every unit, not on every branch, which would make the text a hundred times the source. The reader recomputes them all and refuses a document where one differs.
- The text is canonical: fixed key order, fixed indentation, one spelling for every string. `canon slurp --view ir` reads it back and prints the file. Nothing is ever written into the repository; the view is output only.

**Files with no language and files that are not text** (dec/opaque-files). A tracked file no language profile reads is one **opaque** node, `#canon/node {:kind "#canon/opaque" …}`, holding one `#canon/leaf` of type `"#canon/text"` with the file's whole text and no unit inside. It prints back exactly, its presentation hash is the BLAKE3 of its bytes, and its semantic hash is the same equivalence under a different digest, since nothing in such a file is known to be trivia. A file is **binary**, and has no tree at all, when a NUL byte is in its first 8 KB or its bytes are not valid UTF-8, so a Latin-1 file is binary and canon never guesses an encoding; `Canon.IR.Classify.classifyBytes` is the one place that says so. The replay maps opaque files by presentation hash alone: unchanged bytes at another path are the same file continued, changed bytes end the file and begin a new one.

A green node has no position and no parent. Equal subtrees are equal values whether or not they share storage, and the semantic, shape and presentation hashes say whether two subtrees are the same, the same up to a rename, or the same bytes. The red layer (positions, parents, file path) is computed on demand.

*How a file's tree is held* (dec/data-oriented-tree). The tree above is what a reader sees: every rule node, its labels, every token with its trivia. It is held as a few flat arrays and nothing else, after the Zig compiler's token and AST storage and data-oriented design: nodes are numbered in pre-order, a node keeps a kind and where its subtree ends (8 bytes), the first child of node i is i+1 and its next sibling is where i ends, so no node holds a pointer; a token keeps where its text starts in the file, how long it is, and its type with its role (12 bytes), so its text is a slice of the file's own and its trivia is the gap before it; a run of rules with one child each (the dozens of expression levels a grammar makes of a literal) is one node whose kind is the interned run; and labels, units and error messages sit in small sorted tables. Nothing here shows through the operations of `Canon.IR.Tree`, which are named for the tree above (`root`, `kind`, `children`, `parent`, `labels`, `tokenText`, `span`, `position`, `trivia`, the hashes, and folds over the nodes and the units): a collapsed run is still its nested nodes, a node's identity is a `NodeId` branded by its tree so that it cannot be asked of another, and `Kind`, `TokenType` and `Name` are equal when their texts are. It is built from the parser's event stream in three linear passes and no pointer tree, and it holds 8.9 bytes a character for a 300 KB Haskell module, against 73 for the pointer tree it replaced. The hashes are not stored: the encoding hashes a node's whole form, so each is one pass over the node's subtree.

A file that fails to parse still becomes a tree. Recovery (matklad's resilient LL, P1 step 2, dec/resilient-recovery) wraps the unparsed tokens in `#canon/error` nodes, so the file round-trips and every error has a location and a message that says what the grammar expected there. A repair does not take a span across the start of a declaration, so a broken function is a small error node and the declarations after it are units with the hashes they have without the error. Source no lexer rule reads, or that a lexer command cannot handle (a closing parenthesis with none open), is one `<unlexable>` token for the smallest span, and the file lexes on, so lexing never fails either.

An operator chain a grammar declares a table for (dec/pratt-tables) is read as a Pratt loop, not as the rule's own alternatives: the recognizer reads an operand and then, while the next operator's left binding power is at least the loop's, the operator and the expression after it at the operator's right power, and builds the nested tree directly under the rule's own name. `a + b * c ^ d ^ e` is `(a + (b * (c ^ (d ^ e))))`. Operators of one level that disagree in associativity, and non-associative ones chained without parentheses, are a syntax error at the second operator, as in Haskell.

*Where the IR's trust boundary is for Haskell operators.* The parser is a grammar, not GHC's renamer, which re-associates a flat chain after parsing from the fixities in scope (the Haskell Report, section 10.6). Here the Pratt loop does it during parsing, from three sources in order of precedence: the `infixl`, `infixr` and `infix` declarations of the file itself, wherever they stand; the declarations of the project's modules it imports, which `Canon.Fixity` finds by reading each module's name, exports, imports and declarations as text (not compiling them), through export and import lists, `hiding` and re-exported modules; and the grammar's table, which holds the Report's and the base library's fixities. An operator nothing fixes, such as one from a package that is not in the project, takes the Report's default, `infixl 9`, as the Report gives an operator with no declaration, and is never reported as disagreeing with another operator. A tree built under the wrong fixity is a different tree for the same bytes, never a different file, and the semantic hash of a unit that holds such a chain depends on the fixities of its imports. Negation follows Haskell 2010: a prefix minus at level 6, so `- x ^ 2` is `-(x ^ 2)` and `a * - b` is an error; GHC's `LexicalNegation` is not read.

## 2. What the semantic hash covers

The **presentation hash** covers a node's exact bytes, trivia included.

The **semantic hash** covers a normalised form, built as follows:

1. Trivia is dropped: whitespace and comments.
2. A unit's own name is replaced by `#self`, as in Unison. Renaming `double` keeps its address. A node is hashed under the name of the nearest unit around it, and a nested unit starts again with its own name.
3. References to other units go through their semantic hashes where canon can resolve them, and stay as names where it cannot.
4. Local variable names are kept for now. Grammar-driven parsing does not know binders. Treating `\x -> x` and `\y -> y` as the same needs per-grammar binder declarations, which is a later step.

How each edit affects the two hashes:

| Edit | Presentation hash | Semantic hash | Matcher's verdict |
|---|---|---|---|
| Reformat or re-indent | changes | same | same lineage |
| Edit the doc comment | changes | same | same lineage; the comment is its own node with its own digest, so its vetting verdict goes stale as today |
| Rename `double` → `twice` | changes | same | same lineage, renamed |
| Move `double` to another module | changes | same | same lineage, moved |
| Rename local `x` → `n` | changes | changes | similarity match (§3) |
| Change `* 2` to `* 3` | changes | changes | similarity match (§3) |

The hash is a Merkle hash (dec/ir-hash-encoding, domain `canon-ir-semantic-2`): a node's digest is BLAKE3 over its own tag, kind, labels and unit byte and then the 32-byte digests of its children, as a git tree is the ids of its entries and as Unison hashes a definition from the hashes of what it holds. A child the form leaves out (a comment, trivia, a whitespace-only token) has no digest and contributes nothing. One bottom-up pass over a file's tree makes the digest of every node, keeps a 64-bit prefix of each in a column beside the nodes, and keeps the full 256 bits only for the root and the units, which are the addresses below. An equal prefix is only a candidate; the full digest confirms it. The shape hash (§7) is not Merkle and is unchanged, and the presentation hash is still the hash of the bytes.

Comments stay out of the semantic hash because canon vets them separately. A comment is a trivia node with its own presentation digest, which is what vetting rows already key on.

## 3. The matcher

The matcher compares the trees at two revisions, usually `HEAD` and the working tree, or a commit and its parent. It derives lineage **at unit granularity**: functions, types, sections, ledger entries and anything else the grammar labels as a unit. Edits inside a unit are "the unit changed", not lineage events.

It works in three passes, each over the units the earlier passes left unmatched:

1. **Exact.** Old and new units with the same semantic hash are paired. When several share a hash, they pair by same path, then same name, then nearest position.
2. **Name and place.** A unit with the same kind, file and name is paired.
3. **Similarity.** For each remaining pair of the same kind, the score is the Dice coefficient over their sets of subtree hashes (GumTree's bottom-up phase). A pair is matched when its score is at least the threshold *T*, greedily from the best score down.
   - Ties are broken by same file, then same name, then smaller position distance, then the lexically smaller address.
   - A candidate is **ambiguous** when its second-best score is within *ε* of its best. It is then not matched: the old unit ends, the new one is new, and canon prints an informational line suggesting `canon move`.

What is left over has ended (old side) or is new (new side).

Three rules refine these passes where a commit does several things at once (ref:dec/matcher-renames, ref:dec/matcher-text-identity). Renames are matched before extractions are looked for: an old unit with no unit of its name left and a new unit with no unit of its name before are paired by similarity first, so a renamed unit is never taken for a helper inlined into a caller. Ties are settled before they are called ambiguous: of candidates within *ε*, the one that stands where the old unit stood, by kind, file and name, wins, and failing that the one whose words are the old unit's once the names of the units renamed beside it are carried over. Units of identical text that no tree could relate (a file read from text on one side and from its green tree on the other) are paired by that text when exactly one on each side has it.

### Worked refactors

| Refactor | What the matcher derives | What the registry stores |
|---|---|---|
| Reformat a module | every unit: pass 1 | nothing |
| Rename a function | pass 1 (its own name is `#self`) | nothing |
| Move a function between modules | pass 1 | nothing |
| Rename a function *and* edit its body | pass 3 if the score is ≥ *T* | nothing; otherwise the author runs `canon move old new` and one edge is stored |
| Split `parse` into `parseHeader` + `parseBody`, `parse` still calling them | `parse` continues; the halves are `extracted-from parse` (§8) | nothing |
| Split where `parse` itself disappears | proposed (§8) | `canon split parse parseHeader parseBody`, one edge |
| Merge two near-duplicates into one | one continues; the other ends | `canon merge a b into c`, one edge |
| Copy and paste a function | the original keeps its lineage (pass 1 on same path); the copy is new, sharing a semantic hash, which is reported as a duplicate | nothing |
| Move a Haskell function into a Folio page's code block (tangle) | pass 1: same semantic hash, different file kind | nothing; a derived `tangles` relation links them |
| Delete a file | its units end | nothing |
| Generated file (git-ignored) | not in the tree; canon 0.2.5 skips it | nothing |
| Generated file committed on purpose | ordinary units, marked by a derived `generated-by` relation when a format declares the generator | nothing |

**The payoff.** Vetting rows are keyed by path and name today, so a rename or move orphans them. LawSpec's adoption this week had to move 35 rows from `component/` to `templates/component/` by hand. With lineage, a verdict follows its unit, and only a changed comment digest makes it stale.

## 4. The registry

The registry stores only what the matcher cannot derive. Entries refer to units by **semantic address**, never by commit, so a rebase, squash or shallow clone leaves them valid.

```
canonical_registry/
  edges/<blake3 of the edge>.edn   one asserted correspondence per file
  slots/<source path>.edn          slot links a format cannot carry (P1 step 6)
  names/<namespace>.edn            published names: DEC keys, page anchors
```

One edge file:

```clojure
{:kind :split
 :from [{:addr #canon/addr "e07b…" :path "src/Parse.hs" :name "parse"}]
 :to   [{:addr #canon/addr "51c2…" :path "src/Parse.hs" :name "parseHeader"}
        {:addr #canon/addr "a9f0…" :path "src/Parse.hs" :name "parseBody"}]
 :note "parse split into header and body"}
```

A unit is named by `:addr`, the semantic hash of its green node, the same hash `canon spit --view ir` prints as the node's `:sem`. `:path` and `:name` are hints, never identity. Two units of one form, such as a copied function, share an address, so the hints tell them apart, and they tell a person reading or editing the file which unit it is. A unit with no green node (a ledger entry, a Folio section, a file that does not parse or is too large) has no semantic hash, so it is named by a hash of its text form written `#canon/text-addr`, a different tag that never compares equal to a semantic address.

An edge file is named by its own hash, so two branches that add edges never conflict, and an edge is never edited. Whether an edge is still needed is checkable: an edge whose `:from` and `:to` the matcher would now derive on its own, or whose addresses appear in no revision, can be reported as stale.

`canon move`, `split` and `merge` write edges. The author asserts them; Rice's Tax plays no part.

## 5. Newspaper order

This applies only within sibling sets a format declares reorderable, such as Haskell top-level declarations and YAML map keys, and only through `canon fmt` on an adopted family.

The same module under the three candidate signals:

```haskell
module Range (normalise) where

clamp :: Int -> Int -> Int -> Int        -- helper, used once
data Range = Range Int Int               -- the exported function's type
normalise :: Range -> Int -> Int         -- exported
```

| Signal | Order |
|---|---|
| (a) Export-list order first, then fan-in, then source order | `normalise`, `Range`, `clamp` |
| (b) Top-down: callers before callees, tie-broken by source order | `normalise`, `clamp`, `Range` |
| (c) Fan-in, descending | `Range`/`clamp` tie (fan-in 1), then `normalise` (0) |

Signal (c) puts the details first, so it is the wrong shape for a newspaper. Signal (a) uses something only some formats have (an export list, `pub`, `export`), so it needs a fallback to (b) everywhere else.

**Decided (owner, 2026-11-20).** The order comes in three tiers:

1. The entry point (`main`, or the format's equivalent), followed by what it calls, in call order.
2. Then the exports, top-down in call order.
3. Then everything else, top-down in call order.

"Call order" means a depth-first walk of references in the order they occur in the body. A unit appears once, at its first visit. The final tie-break is the semantic address, so the order is deterministic and independent of the original layout. For the example: `normalise`, then `Range` (its signature mentions `Range` first), then `clamp`.

**Implemented (P1 step 7, dec/fmt-reorder).** `canon fmt` writes this order, over the units of each run of reorderable siblings, and over nothing else: a run is the consecutive siblings that move (a sibling that stays ends it); a unit is a sibling with the nodes attached to it and the comment directly above it, which is its Why, and the comment that trails it on its line. Units that nothing orders are ranked by their name, then the text of their tokens, then their semantic hash, which is the semantic address of this section made concrete: it is the same wherever the unit is written. Call order is the order the identifiers of a unit occur, matched to the names of the other units of the run. Exports are what the grammar labels `export` (Haskell, Erlang, Prolog), or else a visibility word (`pub`, `public`, `export`) before the unit's name; a language with neither has no second tier, and Go's capitalised names are not read as exports yet. The separators of a run that was reordered are written afresh (one line break between two units that fit on a line, a blank line where either is longer, with the indentation the run had), and the units are written in the places the run's units stood, so what lies outside the run does not move. A run whose units do not start in one column, a set whose clauses of a name are not written together, and a file with a preprocessor directive in a language that preprocesses are left as they are, and say so.

A ledger is ordered by the ledger order of dec/ledger-order: most cited first and then by key, or open first and then newest decided, chosen by `:ledger-order` or `canon fmt --order`.

**Enforcement, decided.** Once a family is adopted, `canon check` fails on any file of that family that is not in canonical form, and there is no opt-out: a project that doesn't want it doesn't adopt the family. `canon fmt` must make compliance one command. The failure names the file and says to run `canon fmt <file>`.

## 6. Exploring node-level lineage (open)

The owner leans towards GumTree-style node lineage. Here is what it would buy and cost.

**What needs identity below the unit.**

- **Fact slots** (P1 step 6). A slot links one *occurrence*, such as the `0.36.1` inside a docs paragraph or a version string inside a Haskell value, to the fact it restates. With unit lineage only, every edit to the surrounding unit forces the slot to be found again by its text. With node lineage, the slot follows its occurrence.
- **Comments on sub-unit nodes:** Haddock on a record field, a comment on a YAML key nested three deep, a paragraph inside a Folio section.
- **Precise `context` slices.** `canon context` can show what changed inside a unit, not just that it changed.

**A two-tier design that keeps the cost down.**

1. **Tier 1, units, across files.** Matching works as in §3. This is the only place lineage crosses files and the only tier the registry's edges refer to.
2. **Tier 2, nodes, within each matched pair.** For each pair of matched units, and for each file's non-unit material, GumTree runs inside the pair:
   - a top-down pass maps identical subtrees of height ≥ 2;
   - a bottom-up pass maps containers whose Dice score is ≥ 0.5;
   - a recovery pass maps the leftover leaves.

   Node lineage is **always derived and never asserted**. An ambiguous node mapping makes the node new, silently, because no person should be asked about expressions.

Cost: GumTree is roughly quadratic in the size of the pair, but tier 1 has already cut the problem into unit-sized pieces, so it never runs file against file across the whole repository.

What is lost: an expression moved from `f` into `g` is seen as deleted in `f` and new in `g`. Cross-unit sub-node moves are the one thing this design gives up.

A worked tier-2 example: `double x = x * 2` becomes `double n = n * 2 + 1`.

```
old: equation(var x, binop(*, var x, lit 2))
new: equation(var n, binop(+, binop(*, var n, lit 2), lit 1))

top-down:  lit 2 ↔ lit 2   (height 1, so mapped only in recovery)
bottom-up: binop(*) ↔ binop(*)   Dice({x,2},{n,2}) = 0.5 ≥ 0.5 → mapped
           equation ↔ equation   container match
recovery:  var x ↔ var n (same position under mapped parents), lit 2 ↔ lit 2
new:       binop(+), lit 1
```

A slot on `lit 2` would follow it.

**Decided (owner, round 2): whole-file node mapping, in passes that keep it near-linear.** GumTree's quadratic cost comes from comparing every container against every container. Indexing first avoids that:

1. **Exact pass, over the whole change.** Hash-index every subtree of height ≥ 2 on both sides by semantic hash, and by shape hash (§7). Map equal hashes, largest subtrees first, tie-breaking as in §3. Cost: *O(n log n)*.
2. **Container pass.** For each unmapped container on the old side, the only candidates are new containers that hold the partner of one of its mapped descendants, found through a partner → ancestor index. Score each candidate by Dice and take the best one ≥ *T*. Cost: proportional to the mapped descendants, not to *n²*.
3. **Recovery pass.** Under each mapped parent, align the leftover children by longest common subsequence of their kinds. This is local and small.

Units are then **derived from the node mapping**: a unit continues where most of its nodes map into one new unit. Cross-unit sub-expression moves are caught too, so the two-tier design above is superseded. The registry still refers only to units.

## 7. Exploring the semantic hash between "own name only" and full binders (open)

The owner leans towards binder-aware hashing, but wants something better than "trivia and own name" without requiring every grammar to declare its binders first. Three intermediate designs:

**(A) Binder labels, per adopted grammar.** Grammars gain two label kinds next to `what =`:

- `bind =` marks a binding occurrence;
- `scope =` marks the subtree a binding covers.

Hashing replaces each bound name by its de Bruijn index (the distance to its binder). A grammar without the labels falls back to "trivia and own name". Adoption is incremental: Haskell, LawSpec and Folio code blocks first. Exact and sound wherever it is declared.

**(B) Shape hash for matching only.** The address stays "trivia and own name", which is conservative and never merges two different units. A second **shape hash** renames every identifier that occurs *only inside this unit* to its first-occurrence index. Matcher pass 1 also pairs units whose shape hashes are equal.

The heuristic can be wrong. Two units that call different library functions used nowhere else (`map` vs `fmap`) share a shape hash. But a false match is only a lineage *proposal* inside one change, ranked after exact matches, never an identity, so the harm is bounded. It needs no grammar work and covers every language at once.

**Decided (owner, round 2): (C).** **(C) Both: (B) now, (A) per grammar as each is adopted.** Where a grammar declares binders, the address itself becomes alpha-invariant and the shape hash becomes exact. Elsewhere, (B) carries matching.

Worked example: `double x = x * 2` renamed to `double n = n * 2`.

| | Address | Shape hash | Matched in |
|---|---|---|---|
| own name only | differs | – | pass 3 (Dice 0.5 → matched at *T* = 0.5, but marginal) |
| (A) with Haskell binders | same | – | pass 1 |
| (B) | differs | same | pass 1 (shape) |
| (C) | same (Haskell); differs elsewhere | same | pass 1 |

## 8. Extracting and inlining (owner requirement, 2026-11-20)

A unit's identity must survive being split into sub-functions that it then calls. Before:

```haskell
render :: Report -> Text
render r = header <> body
  where
    header = T.toUpper (title r) <> "\n"
    body   = T.unlines (map line (rows r))
```

After:

```haskell
render :: Report -> Text
render r = renderHeader r <> renderBody r

renderHeader :: Report -> Text
renderHeader r = T.toUpper (title r) <> "\n"

renderBody :: Report -> Text
renderBody r = T.unlines (map line (rows r))
```

Compared plainly, old and new `render` share little: Dice is about 0.2, below *T*. The matcher would end `render` and call all three units new.

**Inline-aware matching (the precedent is RefactoringMiner's Extract Method detection).** This adds pass 2½, before the similarity pass:

1. **Extract.** For an unmatched old unit *u*, take each candidate new unit *u′* (same name, or Dice ≥ *T*/2). Build *u′* with every call to a unit that is **new in this change** replaced by that unit's body, transitively but only through new units. If old *u* and inlined *u′* clear *T*, then *u′* continues *u*'s lineage, and each inlined unit gets a **derived** `extracted-from u` edge.
2. **Inline**, the mirror image. Inline into old *u* the bodies of old units that **ended in this change**, then compare. A match continues *u*, and each ended unit gets a derived `inlined-into u` edge.

Only units new or ended in this change are inlined, so the search stays small and an existing helper is never mistaken for extracted code. Binding names (`header`, `r`) are handled by the semantic-hash choice in §7: with binder labels or the shape hash, `where header = …` and `renderHeader r = …` normalise alike.

For the example: `render` continues its lineage, and `renderHeader` and `renderBody` are new with `extracted-from render`. Their nodes map back to the `where` bindings by the tier-2 GumTree of §6, run against the inlined form. That closes the "cross-unit sub-node move" gap §6 gave up, for the extract and inline cases.

**Changes to §3's table.**

- Split `parse` into `parseHeader` + `parseBody`, with `parse` kept as the caller: **derived**; nothing stored.
- Split where the original disappears and its callers now call both halves: still asserted with `canon split`, because there is no caller left to inline into. The matcher can *propose* it whenever some ended unit's body is covered by new units at ≥ *T*.

## 9. Refactor-aware matching by normal form (decided, owner round 3)

Identity must survive these refactors by derivation alone:

- extracting and inlining functions (§8);
- signature changes;
- extracting and inlining variables;
- moving a function into a type, class or module;
- turning a conditional into dispatch, and back.

One mechanism covers all of them: **compare under a normal form**. A classifier then names what happened.

**The normal form.** Only for matching; an address never changes because of it (§7). Each step is a rewrite. A step applies only to what the change introduced or removed, so it cannot pair two long-lived units.

| Step | Rewrites | Covers |
|---|---|---|
| `inline` | Replace a call to a unit new or ended in this change by its body, then beta-reduce. | Extract and inline function |
| `subst` | Substitute a local `let`/`where` binding into its uses. | Extract and inline variable |
| `params` | Treat parameters as positions (de Bruijn). Try the parameter permutation that maximises the mapping. Treat added or removed parameters as free, and project a parameter record's fields back to parameters. | Signature changes, parameter object |
| `rehome` | Allow a match across unit kinds and containers (function ↔ method, instance member, record field; module A ↔ module B with a re-export). | Move into type, class or module |
| `cases` | Desugar multiple equations and clauses to one `case`. Gather a class's instance methods into a `case` on the type. | Conditional ↔ dispatch |

A step needs grammar labels saying what a call, binding, parameter, clause or instance is. It applies in a language only once that grammar declares them, as with binders in §7. Haskell, LawSpec and Folio code blocks come first. Elsewhere the shape hash and similarity passes carry the match.

**Naming what happened.** Each derived match records the steps it used, in order: its **normalisation signature**, such as `inline·subst·params`.

- **Known shapes** get a conventional name from a small built-in table (Fowler's catalogue). For example, `inline` means *Extract Function* when the new side gained the units and *Inline Function* when they were removed. `params` alone is *Change Function Declaration*, and `rehome` alone is *Move Function*.
- **Unnamed shapes** fall back to a **canonical name** composed from the signature, such as *inline + reorder parameters*. It is deterministic, so the same shape always gets the same name.
- **The author can name a shape.** `canon name-refactor 'inline·params' "Introduce helper with config"` records a published name in `canonical_registry/names/refactors.edn`. From then on, that signature reads by the author's name everywhere: messages, `canon context`, and the book's changelog. Naming is optional and never required (no tax).

The names appear in check output, as in `renderHeader: Extract Function from render (derived)`, and as a relation `refactored(new, old, name)` for queries.

## 10. EDN is read by the tree (decided, owner, 2026-11-27)

canon 0.4.0 moves its configuration to `canon.edn` and its ledgers to EDN maps keyed by namespaced keywords, with prose as literal multi-line strings. Their values are read from canon's own lossless tree, not by an EDN library, so a ledger is a file like any other: it has a green tree, its entries are units, and a syntax error is an error node with a line and a column (dec/edn-grammar).

`grammars/edn` is the grammar, with a plain and a canonically commented form like every language's. A keyword is a colon and its name as two adjacent tokens, so the entry `:dec/lossless-green-tree` is the unit `dec/lossless-green-tree`, and the comment above it is its Why. A comment is the entry's Why only when it stands on its own lines directly above the entry; a comment after a value, inside a collection, or parted by a blank line is a note. An entry whose key is not a keyword is no unit, and for now the `:answer` string of a ledger entry is its Why. `canon.edn` is the first file read this way: `Canon.Edn.Value` keeps where each value starts and `Canon.Edn.Decode` reports a mistake at that line and column (dec/canon-edn-config, [the file's reference](../reference/config.md)), and `canon migrate` converts a `canon.yaml`; the ledgers are read the same way, as [their reference](../reference/ledgers.md) describes (dec/edn-ledgers). `Canon.Edn.Value` folds the tree into a typed value (keeping the `N` and `M` suffixes, a map's order and tagged elements uninterpreted) and `Canon.Edn.Print` writes a value in the one layout a generator should use: one map entry to a line, two-space indentation, a string with line breaks as a literal multi-line string, a final newline. Reading what was printed gives the value back, and printing is stable. The grammar is embedded in the executable, so reading a value needs no project. [rewrite-clj](https://github.com/clj-commons/rewrite-clj) is the precedent for a lossless tree of EDN and [tools.reader](https://github.com/clojure/tools.reader) for the values.

## 10a. The ledgers are EDN (decided, owner, 2026-11-28)

The ledgers followed the configuration. A decision is `:dec/lossless-green-tree` where it was `dec/lossless-green-tree`, a requirement `:req/x`, any other registry key `:ref/x`, and a citation is the key without the colon and without `ref`, so `ref:dec/x` cites a decision and a citation of a paper is what it was. A key is a keyword with a namespace because the entry is a unit of the EDN tree named by it, and the kind of entry is its namespace, as in Datomic's idents. Prose is a literal multi-line string, which is what makes a ledger readable as a file and diffable by line. The exemptions and the verdicts are keyed by strings, since a path pattern and a unit id hold characters a keyword cannot. The entries stay in the order written, and the order by how often each is cited is the formatter's, in a later step of the plan (section 5). `canon migrate --ledgers` makes the change, rewriting the citations in every tracked file with the same count before and after, and a second run changes nothing, so a branch carries the change by rebasing and running it again. The decision record is dec/edn-ledgers and [the reference](../reference/ledgers.md) has the shapes. ref:dec/edn-ledgers

## 11. Codecs and fidelity (decided, owner, 2026-11-27)

Every file has a lossless tree and the tree prints its bytes back, in every format. That is the one claim canon makes about a file's bytes. A view or a codec that moves a value from one format to another, a link out of a Haskell comment or a map into YAML, is a second claim, and it is not the same: each format has kinds of value it carries as they are, kinds it changes, kinds canon declines to carry, and kinds that do not exist in it. A **fidelity table** states which, per format, as data, so a tool that moves a value can say what it keeps before it moves it, and refuses a value the format cannot hold instead of writing something near it. The model is the fidelity table of [Stardust](https://www.stardustdb.com/reference/formats) (ref:stardust-reference), adapted as a model only (no Stardust code is used). Stardust's table has its value kinds as rows and its formats as columns, with a note for each kind; it names four outcomes, Round trip, Changed, Refused and Not applicable (a format with no syntax for the value), and canon has the same four (below).

A table has a fixed core of kinds, text, prose, comment, code-block, link, number, list, map and unit, plus the kinds a format adds by name. Each kind has one outcome in a format:

- `:round-trip`: a value of the kind written into the format reads back the same;
- `{:changed "rule"}`: it reads back changed, in the way the rule says (a long line re-wrapped, a language tag dropped, a link written as a citation the registry resolves);
- `:refused`: the format has a place for it and canon declines to convert it, so it is not written;
- `:not-applicable`: the kind does not exist in the format (a code block in YAML, a map in a makefile), so there is nothing to convert. A tool refuses a value for the first reason and skips it for the second.

The table also names the sets of siblings a formatter may reorder, by the grammar rule of their parent. That is the declaration `canon fmt` uses for the newspaper order of section 5 (dec/fmt-reorder). Every set whose order is not a meaning is declared for each grammar: the top-level declarations of a Haskell module, the entries of an EDN map and a YAML block mapping, the top-level items of Go and Rust, the imports and top-level types of Java, the methods, constructors and nested types of the classes of Java, C#, Kotlin, Scala and Groovy, the top-level blocks of HCL, the functions of an Elixir module or an Erlang module. A set may name only the children that move: fields with initialisers stay where they are, because the initialisers run in the order they are written. A child that stays keeps its place and ends the run of movable siblings around it; that is the rule, and it is stricter than some languages need. Where a rule name cannot tell the child that stays from the ones that move, a step of the path carries a condition on the child's tokens: a Go function named `init`, a Rust module marked `#[macro_use]` and an F# `member val` stay, and a Scala end marker is attached to the definition before it and moves with it. ANTLR declares no set, since the first parser rule is the start rule and the order of lexer rules is their priority. Where the clauses of one function are separate siblings, as in Haskell, Elixir and Prolog, the clauses of one name are one unit and stay in order; a profile that names units must say which merge their clauses (`:merge-clauses true`), or the set is held and `canon describe --fidelity` and `canon check` say so. The statements of a Python module, the rules of a makefile and the items of a list are not sets, since their order is a meaning. A project may switch a default set off (`:reorderable {:topdecls false}`), replace it or add one, and `canon check` reports a set that names a rule the grammar does not have. The reasons for each set are in dec/fidelity-tables and are printed by `canon describe --fidelity`.

canon ships a default table for each grammar in `defaults/fidelity.edn`, and a project's `canon.edn` states its own beside each language profile, merged over the default (reference: [config](../reference/config.md)). `canon describe --fidelity <language>` prints the merged table. A default is a statement of what a codec for that format must meet, and a codec is not written yet; a `:round-trip` there is a claim that a property test of the codec will have to hold, and the entries that depend on a library or a convention are the ones to vet first (dec/fidelity-tables lists them). ref:dec/fidelity-tables

## 12. The round-trip gate (decided, owner, 2026-11-28)

The IR is only the repository's if every byte of it is in the tree, so that is checked in each repository and not only in canon's own tests (dec/round-trip-gate). `canon check` reads every text file of the project into the IR, through the profile that owns it or as one opaque node when none does, prints the tree back and compares the bytes with the bytes it read. The first byte that differs is reported as `file:line:column`, with a short excerpt of what was expected and what the tree printed, and the check fails. A binary file is left out and counted, and one line says how many files were read, so a gate that read nothing shows.

Three choices keep it from repeating or hiding anything:

- *A syntax error is not a round-trip failure.* Recovery keeps every byte of a file that does not parse, in an error node, so it prints back exactly and the extraction already reports its syntax error, once, with the tokens the grammar expected. The gate adds a finding only when bytes are lost, and when no tree could be built it reports that unless the extraction failed too.
- *The files are the repository's, not the check's.* The walk is git's own (git's ignores, nested projects, which have a check of their own, submodules left to their repository) and reads every name, so a file no profile owns is one the gate reads as opaque. The project's `:ignore` keeps a file out of the comment check, not out of the IR, so it does not apply.
- *Cost follows the check's scope.* A scoped check reads both sides, as it does for every finding, and keeps the round-trip findings of the files the diff touches; `canon check --all` reports all of them. Each outcome is cached under the file's bytes, its path, the grammar and fixities that read it and the canon that read it, so an unchanged file is not parsed again.

A failure is a bug in canon's grammar or printer: it is fixed there, or the file is exempted for a time with a ledger note, and the file is never reshaped to pass.

## Open choices

1. ~~Lineage granularity~~: decided, node-level and whole-file, in passes (§6).
2. ~~Semantic hash~~: decided, (C) (§7).
3. ~~Thresholds~~: decided. *T* = 0.5 and *ε* = 0.05, tuned by replaying LawSpec's and canon's git histories before 0.4 ships; thresholds per format only if the replay shows they are needed.
4. ~~Newspaper signal~~: decided, §5.
5. ~~Enforcement~~: decided, §5.
6. ~~Refactor coverage~~: decided, normal form plus a classifier with canonical and author names (§9). Inlining crosses files within one change (decided, owner round 4).

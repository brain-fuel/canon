# Changelog for `canon`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to
[Semantic Versioning 2.0.0](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- `canon.edn` is canon's configuration file, and `canon migrate [--check] [DIR]` converts a `canon.yaml` to it (DEC-canon-edn-config). Its keys are keywords in kebab case (`:block-open`, `:first-token`), the fields are the ones `canon.yaml` had, and a mistake is reported as `file:line:column: message` from the lossless EDN tree, with an unknown key an error that suggests the nearest known one (`Canon.Edn.Value.readEdnLocated`, `Canon.Edn.Decode`, `Canon.Config.Read`, `Canon.Profile.Edn`). The shapes of three placeholders are read and checked, with their meaning left to later work: `:ledger-order` (`:fan-in` or `:recency`) and, for each language, `:fidelity` and `:reorderable`. `canon migrate` keeps the entries in the YAML's order and its comments above the entries they belong to, writes `canon.edn` and deletes `canon.yaml` only after the written file reads back as the configuration `canon.yaml` held, changes nothing the second time, and with `--check` writes nothing and fails when something would change. `docs/reference/config.md` describes the file. `Canon.Edn.Print` writes the Allman layout with short collections inline (a collection of scalars within 72 characters stays on its key's line; any other has its key on its own line and its brace or bracket on the next), and canon's own configurations and the README and doc snippets are written that way.
- A comment in an EDN file is the Why of the entry below it only when it is on its own lines directly above an entry of the map at the top of the file (DEC-edn-grammar, owner decision 2026-11-28). A comment after a value on its line, inside a nested collection, parted by a blank line, or with nothing below it is a note, and `canon check` no longer reports it as a doc comment attached to no unit; `test/fixtures/edn/` is checked now. The `:answer` string of a ledger entry is its Why for now, so an entry needs no comment above it. Only an entry with a keyword key is a unit.
- EDN is a language canon knows (DEC-edn-grammar; P1 step 3, the foundation for moving the configuration and the ledgers to EDN). `grammars/edn` holds a plain lexer and parser and a `canonically_commented` dialect for the whole of the EDN specification (nil, booleans, multi-line strings, characters, integers with N, floats and decimals with M, symbols, namespaced keywords, lists, vectors, maps, sets, tagged elements, `#_` discard, comments, commas), declared in canon's own `canon.edn` as the language `edn` for `.edn` files. Each entry of a map at the top of a file with a keyword key is a unit named by it, the keyword's name without its colon, so `:dec/lossless-green-tree` is the unit `dec/lossless-green-tree`. `Canon.Edn.Value` reads a typed value by folding canon's lossless tree, with the line and column of a syntax error, and has the decoders a configuration or a ledger needs; `Canon.Edn.Print` writes a value in one stable layout, with a string written as a literal multi-line string. The grammar is embedded in the executable (`Canon.Embed`, `Canon.Antlr4.Interpret.interpreterFromSources`), so no library and no file beside the binary is in the read path. Nothing reads canon's configuration or ledgers through it yet.

### Changed

- **Migration:** canon 0.4.0 reads `canon.edn` and no longer reads `canon.yaml`. In each project, and in each nested project with its own configuration, run `canon migrate`; a directory with a `canon.yaml` and no `canon.edn` fails with that instruction. The replay still treats a directory with either file as a nested project in the history of the repositories it reads. A tool built on canon that reads `canon.yaml` itself must read `canon.edn` through `Canon.Config.Read`.
- The owner reviewed the 11 entries of `test/replay/holdout-2.yaml` where the mining agent and node-passes disagreed (DEC-replay-holdout-2, DEC-replay-negatives): 9 kept their label and 2 negatives were flipped to renames, each confirmed-by owner with the owner's reason as its note. Re-scored with the matcher untouched, node-passes on holdout-2 has precision 0.984 (0.952), recall 0.886 (0.882) and rejection 0.974 (0.925). `canon-replay fmt` now tells a truth file from a candidates file by its top-level key, so a file another YAML tool wrote with quoted keys is recognised.
- The replay's truth and candidate files have one layout, which canon writes and which reads as a list of claims (DEC-replay-tuning): each entry opens with its id, kind and relation, then the repository, commit and subject, the unit before and the unit after (each span on one line), the note and the evidence, and who confirmed it, with a blank line between entries, prose never wrapped, and a string quoted only where YAML would read it as something else. Keys were sorted alphabetically, so an entry opened with its commit, and the YAML library wrapped prose at 80 columns. `canon-replay fmt [--check] FILE...` brings a file edited by hand back to the layout, keeping the comment lines it opens with. The five files under `test/replay` are rewritten in it with the same data in the same order, Prettier's YAML printer leaves them as they are, and a test fails when a committed file is not in the layout.
- The replay's memory, step 5 of the plan (DEC-memory-target): the asymptotics were checked and the achieved numbers are now the standing target, since the aims were missed after step 4. The floors hold (every report under 2 GB resident: truth 0.56 GB, held-out 0.87 GB, held-out-2 1.95 GB measured quiet; a parse adds 39 bytes a character against the floor of 100); the aims do not (a parse 37 to 52 bytes a character against 24, a held tree 26 to 30 against 8, a forest 30 to 31 bytes a node against 24, the Haskell grammar 2.4 MB against 2). The lexer, the recognizer, the Merkle hash, the collapsing, the exact and recovery passes, the bags, the postings and the derivation are linear; the container pass is not proportional to what changed, but to the size of the containers above a change times the depth (cubic on a left-nested chain of a thousand operands, 144 s, and about 2.6 microseconds a node on real code), and building a forest piece is O(nodes times depth) because of the shape hash. Both are recorded as follow-ups and neither changes a result. No matcher or parser code changed.
- The replay's memory, step 4 of the plan (DEC-memory-target): measured, not moved. The live data of the largest commit (lawtwin 8ffb998f) is 683 of 787 MB unboxed arrays, 570 MB of them large objects that the collector never copies or traces, so pinned arenas would move nothing, and none were built; `-c1` and `-F1.2` are still what lets it complete under the 1,700 MB limit (the default compaction threshold and a growth factor of 1.5 both run out of it, the non-moving collector is five times slower), so the executable's options are unchanged. The index of units by hash (`Canon.Match.Index.postingsOf`) leaves out a hash that is in more than sixty-four units, which the search for near units already counted for none, and finds them from the hashes alone before it makes the pairs: 153 MB of postings are 77 MB there, with the same answers. `--timings` also writes how much of the live heap is large objects and how much is slop. The aims are not met: the reports peak at 0.56, 0.87 and about 2.0 GB resident.
- A parse holds less while it runs and while its events are held (DEC-parser-memory, DEC-memory-target; P1 step 3): a token takes eight bytes in the stream where it took twelve (the start, and a word of type, channel and length, with a token it cannot hold kept whole as before), a rule takes eight bytes in the events where it took sixteen, and the lexer forces the accumulator it returned its tokens through, which held a thunk for each token a layout hook emitted until the end of the file (the highest live heap while LawSpecRuntime.hs is lexed falls from 17.6 to 12.6 MB). Held, LawSpecRuntime.hs lexing is 2.9 bytes a character (4.3) and its events 10.1 (18.5); the parse peak is 43 bytes a character (69), and the floor test's slope, a character of canon's parser module repeated two and four times, is 39.3 where it was 70.3, with every green tree, Merkle digest and `canon check` output unchanged. The cut at declarations, step 2 of the plan, was tried and is not kept: its trees were identical and its table was not bounded (a Haskell declaration also ends after its first expression, so the loop over declarations reads inside every one), as DEC-parser-memory records. `canon-memory phases` prints the highest live heap while the file is lexed. The grammar's class sets are bit sets, an eighth of the bytes (step 3b; the cost of a grammar is read from a peak that moves by more than this saves, so no figure is claimed). The held tree (26 to 30 bytes a character against 8), the rest of step 3b (rules, alternatives and first sets as flat arrays, interned names) and the lexer's list of boxed tokens are not done. ref:DEC-memory-target ref:DEC-parser-memory
- The replay's memory is proportional to the change inside a file as well (DEC-memory-target, P1 step 1b): a subtree of 32 nodes or more that is the same on both sides, with no unit in it but possibly its own root, and whose hash the old side and the new side have as many of (and no file left out has any of), is collapsed to one node that keeps its kind, its hashes, its size and its height, in the green trees where they are read (`Canon.Replay.readTrees`) and in the text of the units where the matcher builds its forests (`Canon.Match.Replay.greenForests`). The container pass, the votes and what a unit owns count a collapsed node as the nodes it stands for; what a unit owns inside collapsed subtrees is kept as a bag of twelve bytes a distinct hash and merged into the unit's bag, a hash that a node inside has is a ghost that keeps a group of one on each side from being alone, and the parameter count of a unit with collapsed nodes of its own is taken from the whole piece. Every answer is the one the whole forests give, scores included (a property test on 400 random worlds, a test of every question of a collapsed forest, `--check-skipping` on the three sets, the three reports byte-identical, `tools/determinism-check.sh`). On the largest commit of the second held-out set (lawtwin 8ffb998f) the forests fall from 15.6 and 15.9 million nodes to 2.79 and 3.07 million, the live peak from 1,113 to 777 MB, the heap from 1,763 to 1,579 MB and the resident size from 2.67 to 1.90 GB; the reports' peak resident sizes are 0.56 GB for the truth (0.82), 0.87 GB for the held-out set (1.14) and 1.99 GB for the second held-out set (2.83), 2.19 GB with an empty cache (2.85), each body byte-identical to its committed one; the time is not smaller (the text of the units is made twice and the larger green trees are read twice, about half as long again for a commit that changes every file). The executable's heap options are `-M1700m -c1 -F1.2` now: with a growth factor of two the old generation grew to the limit between collections and the worker of this commit ran out of 1,700 MB with a live peak of 777 MB.
- The replay's memory is proportional to the change where it can be (DEC-memory-target, P1 step 1): a file whose tree is the same on both sides is left out of the two forests (no rows, no mapping, no pass), kept as the kind and name of each unit and the kind and hash of each, and its units continue as the units at their places; the names of its units still count among the names the two sides have, and a file with a unit that a changed file's unit is a copy of is read as a changed file is. The reports are byte-identical to their committed bodies and `canon-replay report --check-skipping` reads each commit both ways and fails on a difference (none of the 11 commits of the three sets that have such files shows one, after a first form that did not ask for a file's units to each be alone at their place changed the matching of two of them). Truth, held-out and held-out-2 have files left out in 2, 6 and 3 of their commits (62, 17 and 26 files); the largest commit has none, so its heap, live peak and resident size are what they were, and the stretch aims of the plan (512 MB and 1 GB resident) are not reached by this step. ref:DEC-memory-target
- A commit read with an empty cache holds what one with a full cache does: each commit's worker is preceded by a hidden `worker --prepare`, a process of its own that stores the units and trees of the commit's files that the cache lacks, holding nothing, and is left when it is done, so that the raw trees, the parse transients and the tables the grammars build are not in the process that judges. The largest commit of the second held-out set, lawtwin 8ffb998f, ran out of the 1,700 MB heap with an empty cache and not with a full one; the second held-out report completes under the default heap with either. Units a first read extracts no longer keep the text of their files alive through their names. ref:DEC-memory-target
- The semantic hash is a Merkle hash, in the new domain `canon-ir-semantic-2` (DEC-ir-hash-encoding): a node's digest is BLAKE3 over its tag, kind, labels and unit byte, then the 32-byte digests of the children the form keeps, then the closing tag, so every node's digest is made from its children's in one bottom-up pass and a file whose subtree is unchanged has the same digest there. Tokens, error nodes and pragmas keep their tags and forms, comments, trivia and all-dropped branches drop out as before, and a unit's own name is still replaced by the self marker, in every node of that unit; a nested unit resets it to its own name, so an outer unit's name inside a nested unit is a name there (it was the marker). The digests are a parallel column of the tree (DEC-data-oriented-tree): a 64-bit prefix for every node, the full 256 bits only for the root and the units, with `Canon.IR.Tree.semanticPrefix` and `sameSemantics` (a prefix is a candidate, the digest confirms it). The shape hash and the presentation hash are unchanged. Every address changes once, here, before anything is published: `replayExtractVersion` is 6, so caches rebuild. The matcher is untouched: it matches on its own 64-bit hashes, and the three replay reports hold no address, so their bodies are byte-identical. Hashing every unit of LawSpecRuntime.hs costs 0.47 s of CPU and 1.4 GB allocated where it cost 0.52 s and 1.5 GB (the column holds about 15 bytes a node while the tree is held); in a paired, warm run of the truth report on a loaded machine the replay took 473 CPU seconds and peaked at 841 MB where it took 446 s and 785 MB.
- The replay's memory target is stated per node and per commit (DEC-memory-target): every report completes under the default 1,700 MB heap, the live heap of the largest commit (31.5 million nodes a side) is 1.18 GB where it was 1.33, 37.6 bytes a node of one side where it was 42.1, and with `--timings` each commit's heap, live peak and resident size are written on standard error. The matcher's unit derivation holds its votes, the place of every unit and the names a unit owns as sorted unboxed columns (`Canon.Match.Pairs`, `Canon.Match.Words`) and takes what each unit owns one unit at a time; a forest keeps a token only for its leaves and is handed to the derivation without the shapes and heights of its branches. No hash, rule or threshold changed: the truth and both held-out reports are byte-identical. ref:DEC-memory-target
- `canon-replay report` judges each commit in a worker process of its own (a hidden `worker` command of the same executable), so the heap a commit fragments is not carried to the next, and puts the answers together in the order of the commits; the report is byte-identical to judging them in one process, which `--in-process` still does. A worker that fails is an error. The second held-out report takes 486 s and peaks at 2.73 GB resident (the largest commit's worker alone) where it took 508 s and 3.04 GB. `canon-replay` runs with `-T` for the per-commit lines. ref:DEC-memory-target
- The replay's memory for a commit of tens of millions of nodes is bounded: the held-out-2 report runs under the executable's default 1,700 MB heap (it needed 6 GB; its one huge commit, lawtwin 8ffb998f, has 31.5 million nodes and 102,000 units). A forest node is 12 bytes and four bits plus 24 bytes for a branch (it was 49): a leaf's hashes are those of its kind and token and are derived; the file, the unit row and the enclosing unit are found, not stored. A side is assembled in chunks per file, joined a column at a time, and nothing holds the pieces while it is (an unevaluated path thunk did). The exact pass reads the mapping in place, indexes only the old side and joins the new side to it, and walks groups by an order, not a list; counting loops are loops; mapped pairs are folded, not listed; a bag's merges and the units' hash postings are unboxed columns; a unit's text is a slice of the unit above it, and a file's cache is read and a tree is made into a piece under an allowance of bytes. No hash, rule or threshold changed: the three committed reports are byte-identical. ref:DEC-data-oriented-tree
- The replay has no node budget: every parseable file of every commit has a green tree, however many nodes the commit has (the held-out set's largest has 7.2 million; it was read partly from text past 3,500,000). Each file's tree is made into the rows of its forest as it is read and dropped (`Canon.Match.Forest.pieceOfRaw`, `fromPieces`; 29 bytes a node waiting, 49 in the forest), the exact pass's indexes and a unit's owned nodes are unboxed columns (`Canon.Match.Index`, `Canon.Match.Radix`), and `canon-replay` runs under `-M1700m -c1`. Both reports are identical to the committed ones (24 of 24 and 51 of 51 negatives for the truth, 37 of 37 and 40 of 40 for the held-out set), no entry flipped; the truth report takes 162 s and 1.50 GB and the held-out one 592 s and 1.85 GB. A green tree read from a cold cache no longer keeps the numbers the green tree gave its units. ref:DEC-matcher-determinism

### Added

- `canon-memory phases FILE` prints the cost of each phase of one file's tree (lexing, the recognizer's table, the events, the green columns, the hashes, the matcher's forest and the node mapping) in bytes, bytes a character and bytes a node, from the live heap after a major collection, with the highest live heap of each phase read from a thread that watches the collections (`Canon.Memory`, `+RTS -T -F1.05`), and the plan's aims beside the figures measured: k of 24 bytes a character, a held tree of 8, a Haskell grammar of 2 MB, a forest of 24 bytes a node. Measured today, k is about 70, a held tree 26 to 30 bytes a character, the Haskell grammar 2.5 MB and a forest 26 to 32 bytes a node, so none of the aims is met and none fails a build; a test (`Canon.MemoryTest`, run by a copy of the test executable so that the process's maximum is its own) holds the floor, that a character adds at most 100 bytes to the parse peak. The table is recorded in DEC-memory-target. ref:DEC-memory-target
- `test/replay/holdout-2.yaml` is the second held-out truth: 111 entries (68 refactors, 43 negatives) from 72 commits of lawspec, the atlas, refine, ricestax, canon and lawtwin over 14 languages, with hard negatives (deleted unit and look-alike, ambiguous ties, same name elsewhere, copy beside an original that stays). It is for measuring only and is never to be tuned against; its honest score for the matcher as it was (60 of 68 positives correct with none wrong, 37 of 40 locatable negatives rejected) is in `test/replay/holdout-2-report.txt`, with each failure and a read of why. ref:DEC-replay-holdout-2
- A test that a function that stays at its file, kind and name continues on its unit bag when a sibling in another file took its nodes (the case of renderVettingError beside renderExemptionsError), which fails without the rule, and tests of the radix order, of a bag of many hashes, of a forest assembled from pieces and of tagging a piece's units. ref:DEC-matcher-determinism
- `tools/determinism-check.sh` builds `canon-replay` at -O0, -O1 and -O2 and fails on a byte of difference between the answers on the commits of `test/replay/determinism.yaml`; a test fixes the matcher's answer on sixty moved and renamed units, and a test replays a history slowed and under load and asserts the same units, trees and matching. ref:DEC-matcher-determinism
- A file's tokens are held as a stream of flat unboxed arrays over the source (`Canon.Antlr4.TokenStream`): twelve bytes a token, its text a slice of the source and its line and column found when asked, with the `Token` record kept as a view; the parser, the events and `Canon.IR.Load` read it by index. Every tree, hash, EDN, unit list and error message is unchanged; with the tree layout and the builder reading the stream, the 300 KB Haskell module peaks at 86 bytes a character, a 106 KB TypeScript file at 98 and commons-lang's StringUtils.java at 72. ref:DEC-data-oriented-tree
- The recognizer's table is a few flat unboxed arrays behind `Canon.Antlr4.Table` (an entry is eight bytes in an arena addressed by 32-bit indexes, where it was twenty-four in a boxed row per position); every tree, hash, EDN, unit list and error message is unchanged, and the table of the 300 KB Haskell module falls from 28 MB to 11 MB (the peak of a TypeScript file from 157 to 133 bytes a character, a Python file's from 144 to 122). ref:DEC-parser-memory
- A file's tree is flat unboxed arrays indexed in pre-order (`Canon.IR.Layout`, internal), seen through an abstract `Canon.IR.Tree` (DEC-data-oriented-tree, now decided): a kind word and a subtree end for a node, a start, a length and a type for a token, the first child at i+1 and the next sibling at the end, chains of single-child rules stored once, trivia the gap before a token, labels and units in side tables, and a `NodeId` branded by its tree. `Kind`, `TokenType` and `Name` are interned and equal by their text; `root`, `kind`, `children`, `parent`, `labels`, `tokenText`, `span`, `position`, `trivia`, the three hashes, pre- and post-order folds, `descendants` and `foldUnits` are the operations, and `View`, `toView` and `fromView` give a tree as plain data. `Canon.IR.Build` writes it straight from the parser's events in linear passes, tagging units as edits to the flat form, so no Raw tree or ParseTree exists on the ingest path and the pointer representation is gone; `Green` is now a handle on a node of a tree, `greenBody` a view, and EDN, Red and the matcher's `rawOfGreen` read it unchanged. Every hash, EDN text and unit of the 1,780 corpus files the change did not edit equals what d3f69d2 gave. The arrays of a 300 KB Haskell module are 8.9 bytes a character (the pointer tree was 73); the build phase peaks at 59 to 98 bytes a character after the recognizer's table is freed, and the whole run's peak is still the end of the parse. `canon-memory` gains `parse` mode and the size of each array. Laws are in `Canon.IR.TreeTest` (a tree gives back its view, equals an independent reference on kinds, children, labels and hashes, names equal when their texts are, the tokens and gaps are the file's bytes, ids of one tree are refused in another).
- Units are found over the parser's event stream, with no ParseTree on the ingest path, and the builder holds less while it converts (`unitsFromEvents`, `EventTree`, `eventView`); a test-only copy of the previous extraction is the oracle every corpus file is compared against, and every hash, tree, EDN and unit list is unchanged. The data-oriented tree layout that goes further is recorded as DEC-data-oriented-tree. ref:DEC-event-parser ref:DEC-data-oriented-tree
- The replay reads every language canon has a grammar for, not only the ones the canon project's `canon.yaml`
  configures (the table is `tools/replay-languages.yaml`; `--languages configured|all|NAME,NAME` restricts it),
  reads every tracked file the grammars and the Folio and ledger readers can read (canon.yaml's ignore list scopes comment vetting, not identity), skipping only nested projects as the check does. Six repositories
  are known by default, so the plain `canon-replay report` scores the whole truth, and a truth entry whose
  repository was not passed is a loud warning in the report and on standard error, not a silent skip. New commands:
  `canon-replay units`, which counts the units extracted per repository and language, and `canon-replay explain`,
  which says what the matcher derived about each truth entry. ref:DEC-replay-languages
- The matcher settles ties before it calls them ambiguous (a unit that stays at its place wins, then the candidate whose
  words are the old unit's once the names of the units renamed beside it are carried over), matches renames in place
  before it inlines or extracts, and pairs units of identical text that the trees could not relate, such as
  a bulk move between a file read from text and one read from its green tree. Parameter counts are read from the
  grammar's own groups for the C family, Python, Rust, Go, Kotlin and TypeScript, so a signature change is seen in
  those languages. ref:DEC-matcher-renames ref:DEC-matcher-text-identity ref:DEC-matcher-normal-form
- Memory. The green tree, the matcher's trees and the replay are a fraction of the size they were, with
  every hash, tree and result unchanged. A green tree holds a node as a kind, a width and its
  children, a token's text as a slice of the file's, and no stored hashes; a forest is built from raw
  trees in one pass, holds no list of children, and shares what nodes have in common; the replay
  drops a commit's trees once the matchers have run and parses no more than four million characters
  at once. The live heap per character of source goes from 506 to 72 bytes for the green tree of a
  large Haskell module and from 1,069 to 100 for its forest, and the default replay report's resident
  set from 6.0 GB to 1.8 GB, with the same report. `stack bench canon:canon-memory` builds the measuring program, `canon-memory green|forest FILE` measures one file;
  the corpus test compares every file's hashes and EDN digest with a baseline when
  `CANON_HASH_DIGESTS_BASELINE` names the digests written by `CANON_HASH_DIGESTS_OUT`.
  ref:DEC-compact-trees

- A held-out evaluation set for the matcher, `test/replay/holdout.yaml`, in the format of `truth.yaml` and mined from commits
  that appear in neither `truth.yaml` nor `candidates.yaml`, with `test/replay/holdout-report.txt` comparing its scores with the
  tuning truth's. It exists to measure the matcher and must never be used for tuning it. ref:DEC-replay-holdout

- Resilient parsing. A file the grammar cannot read still has a tree: where the parse fails, the
  tokens it cannot place are wrapped in an error node, from where a rule that had started to a
  token that may follow it (FOLLOW sets), or at the failing token for a missing one, and the parse
  goes on after them, so the declarations after an error are still units and the tree prints the
  file's bytes back. Every error has its file, line and column, what was found and the terminals
  expected there. `canon spit --view ir` builds such trees, with `#canon/error` nodes carrying
  the message. ref:DEC-resilient-recovery
- `canon fmt [--check] [<file or directory>...]` reads each file and reports every syntax error in
  that form, failing if there is one. Nothing is formatted yet.
- A syntax error that `canon check` reports now says what the grammar expected at the token, as
  `file:1:20: syntax error at ";" (SEMI): expected ID`, in place of `no parse at token`.
- Operator tables. A grammar declares a table for a rule whose operators are a flat chain in a
  comment block, `// canon-pratt: infixexp` followed by indented lines naming the operands and
  operators and listing `infixl`, `infixr`, `infix`, `prefix`, `postfix` and `negation` fixities by
  level, which ANTLR ignores, and the parser runs the table as a Pratt loop: it recognizes the rule
  with binding powers and builds the nested tree directly, with no regrouping afterwards, so
  `a + b * c ^ d ^ e` nests by the fixities. Operators of one level that disagree in
  associativity, and non-associative ones chained without parentheses, are a syntax error at the
  second operator, as in Haskell. The Haskell grammar declares the fixities of the Report and the
  base library for `infixexp` and the Report's negation, a prefix minus at level 6 (so `- x ^ 2` is
  `-(x ^ 2)` and `a * - b` is an error, as in Haskell 2010); the C# grammar its single-loop
  left-associative levels. Recognition outside the rules with tables is unchanged, and the trees of
  Haskell files with no operator chain and no negation are too; the trees and semantic hashes of the
  units holding a chain or a negation change, and the replay's extraction version is 5.
  ref:DEC-pratt-tables
- Program fixities. `infixl`, `infixr` and `infix` declarations in a Haskell module, wherever they
  stand and after the use too, replace or extend the grammar's table for that file, backquoted names
  and lists of operators included; and the fixities the project's modules declare reach the modules
  that import them, found by reading each module's name, exports, imports and declarations as text
  (`Canon.Fixity`), through export and import lists, `hiding` and re-exported modules. A module that
  cannot be resolved, or an operator nothing fixes, takes the Report's default, `infixl 9`, and is
  never found to disagree with another operator. The imported fixities are part of the extraction
  cache's key. ref:DEC-pratt-tables
- The recognizer's second pass reads its tree lazily and the parse is kept as a flat stream of 32-bit
  events (a rule's start, a token, a label, a finish), after rust-analyzer's parser and rowan; every
  consumer that wants a ParseTree has one derived from the events, and the builder of the green tree
  takes the events, so no tree, hash or output changes. The 100 bytes a character of peak is not met:
  the extraction of units still reads a whole tree. A node with one child is kept without a list, a
  token holds its position unpacked, and the 300 KB Haskell module peaks at 61 MB (203 bytes a
  character) where it peaked at 66, and StringUtils.java at 90. ref:DEC-event-parser
- A splice is a `$` or `$$` tight to a name or an opening parenthesis and not tight to an operand
  before it; elsewhere `$` is the application operator, which now nests by the table (`f a $ g b $ h c`
  is `f a $ (g b $ h c)`) where it was read into the function application as a splice.
  ref:DEC-pratt-tables
- Qualified operators (`Q.<+>`, `` `Q.f` ``) take the fixity of the module their import alias names,
  and a fixity declared in a `where`, `let` or instance block holds in its declaration only (a `let` statement of a `do` block over the statements after it), where one
  in a class or at the top holds for the file. ref:DEC-pratt-tables
- The replay reads each side of a commit with the fixities of that commit's own modules, found from
  its tree with each module's facts cached by blob and part of the cache key, so a unit has one
  address through the replay and through `canon spit`. ref:DEC-pratt-tables
- An unclosed bracket in Python and an unterminated template in JavaScript and TypeScript are closed
  at the next declaration at the left margin, as an error, and the declarations after it are units
  with their normal hashes. ref:DEC-resilient-recovery
- Resilient recovery keeps the declarations apart. A repair does not take a span across the start
  of a declaration (a token that can start a unit rule, first of its line and no deeper than the
  span's start) or a brace without its partner, so a broken function is one small error node and
  the declarations after it are units with the hashes they have without the error; a span may now
  end at the failing token when it can follow. Kotlin's broken function no longer loses the
  functions after it. ref:DEC-resilient-recovery
- The lexer recovers. Source no rule reads, and a rule whose command cannot be carried out (a
  closing parenthesis in Kotlin with none open), become one token of type `<unlexable>` for the
  smallest span, lexing goes on, and the parser reads the token as an error, so every file has a
  tree that prints its bytes back. The error says `lexical error: ...; set aside N characters`.
  ref:DEC-resilient-recovery
- A pure-Haskell Datalog evaluator in `Canon.Datalog`, the rules engine for canon 0.4's checks. It
  reads Soufflé-style rules with recursion, stratified negation, comparisons and optional `.decl`
  types, rejects unsafe, ill-typed, arity-inconsistent or unstratifiable programs with a line and
  column, and evaluates semi-naively with indexed joins. Facts and query answers have a JSON form.
  Not yet reachable from the command line. ref:DEC-datalog-syntax,
  DEC-datalog-stratification, DEC-datalog-evaluation, DEC-datalog-json
- The lossless green tree. `Canon.IR.Build` builds a tree from a parse and its source in
  which every byte belongs to exactly one leaf: whitespace and skipped comments are trivia on the
  token that follows them and the end of the file is on `EOF`, so `render` gives the source back
  exactly. Units are tagged from the same extraction `canon check` runs. `Canon.IR.Red` adds
  positions, parents and the file path on demand.
- Three hashes per node, all BLAKE3-256: the presentation hash of the exact bytes, the semantic hash
  of the form without trivia, comments or the unit's own name (pragmas stay in it), and the shape hash, which also
  renames the identifiers local to a unit. The encoding is in `DEC-ir-hash-encoding`.
- Reformatting never changes a semantic hash: whitespace-only tokens and branches they leave
  empty are left out of the form, and a unit's span ignores them, so where a layout grammar places
  a trailing newline does not change a unit's tag or its hash.
- `Canon.Blake3`, a pure Haskell BLAKE3 ported from LawSpec with the official test vectors, so
  hashes agree on the native and WebAssembly builds.
- The EDN view of the lossless tree. `canon spit --view ir <file>` prints a file's tree as canonical
  EDN (`#canon/node`, `#canon/leaf`, `#canon/trivia`, `#blake3`) to standard output, and
  `canon slurp --view ir <file.edn>` reads it back, rejects a document whose hashes do not match the
  rebuilt tree, and prints the file. Nothing is written into the repository. `Canon.IR.Edn` is pure
  Haskell with no dependency, and its laws (read after print is the tree, print after read is the
  text, the bytes and the hashes survive) are tested on random trees and on the whole corpus.
  The document records the encoding the file was read in (`:encoding :utf-8` or `:latin-1`), so
  `slurp` writes the file's own bytes even for a file that is not UTF-8. ref:DEC-ir-edn-encoding
- A unit is tagged on the innermost node that holds it. A file that is one declaration used to have
  its unit on the module node, the outermost node with the same extent; the unit now goes down
  through the chain of single-child nodes to the declaration. A node that holds a sequence, with two
  children of one kind, is never tagged itself, so a unit of several nodes, such as a signature and
  its equations, is the same wrapper alone in a file and among neighbours and its semantic hash does
  not depend on the rest of the file. ref:DEC-lossless-green-tree
- `canon-replay`, a separate executable that replays a repository's git history
  to measure refactor matchers: `report` classifies every unit of each commit's
  changed files under the baselines (path, kind and name; exact text) and
  scores them against a hand-confirmed truth file, `mine` writes reviewable
  refactor candidates, and `promote` confirms them. Nothing runs in
  `stack test` beyond a synthetic repository.
- The refactor matcher, `Canon.Match`. It maps the nodes of every changed file in three indexed
  passes (exact hashes, a container pass through a partner-to-ancestor index, local longest
  common subsequence recovery), derives units from the node mapping, and compares under a normal
  form so that extracting or inlining a function and changing a signature keep a unit's identity.
  Derived relations carry a refactor name, conventional where the shape is known and otherwise
  composed from the steps. Ties within the margin are ambiguous and never guessed. Pure Haskell,
  no new dependencies. ref:DEC-matcher-node-passes, DEC-matcher-normal-form,
  DEC-matcher-refactor-names
- `canon-replay report` runs the matcher as `node-passes` on the lossless green tree of every changed
  file at both commits, cached by blob, reading the text of units the tree cannot hold. It lists the
  truths it did not resolve, the name it gave each confirmed refactor, and the refactors it named
  in each history; and it sweeps its thresholds over the truth commits only. It reads each truth commit
  and drops it, because the green trees of all of them together took ten gigabytes. A commit whose
  trees pass 400,000 nodes uses text for the rest, and a file over 150,000 characters has no green tree.
- A matcher answer now carries the names of its continued pairs (`matchNames`).
- Negative entries in the replay truth: 45 pairs of near-identical units that are different
  lineages (`relation: distinct`) and 6 old units with several equally good candidates
  (`relation: ambiguous`), mined from canon, lawspec and ricestax and confirmed by reading both
  units at both commits. A matcher that continues a distinct pair, or continues an ambiguous
  unit as anything, is wrong. The truth report now counts these in precision and reports a
  rejection rate, and the threshold sweep runs T from 0.3 to 0.9 in steps of 0.05 at the fixed
  epsilon of 0.05. ref:DEC-replay-negatives
- `canon lineage` lists the matcher's decisions for a change (the working tree against `HEAD`, a
  commit against its parent, or `a..b`): continued, ended, new, ambiguous and derived edges, each
  with a short stable id and its evidence (score, what decided it, normal-form steps, refactor name,
  candidates). `canon lineage set <id> continues <unit>|new|ended|distinct|derives <unit>` writes the
  answer as one small EDN file under `canonical_registry/edges/`, named by its own BLAKE3 digest;
  `canon lineage unset <id>` or deleting the file withdraws it; editing it is supported.
  `canon move`, `canon split` and `canon merge` write the common assertions, and
  `canon name-refactor <signature> <name>` records the author's name for a refactor shape in
  `canonical_registry/names/refactors.edn`. The matcher honours assertions before it derives: asserted
  pairs are fixed, asserted-distinct pairs are never joined, and the rest is derived around them,
  deterministically. How-to: `docs/how-to/reverse-a-matcher-decision.md`.
  A unit is named by the semantic hash of its green node (what `canon spit --view ir` prints as `:sem`),
  or `#canon/text-addr` for a unit with no green tree; `canon lineage` uses the replay's per-blob cache.
  ref:DEC-lineage-assertions
- `canon-replay report` now reads only the commits the truth names by default, so it finishes in
  minutes. `--history` (with `--range` and `--limit`) replays whole histories and `--sweep` sweeps
  the thresholds; both are opt-in. The cache key now includes a digest of every language's grammar
  files and of the parser, green tree and extraction source as they are on disk, so a grammar or
  parser change invalidates cached units and trees. How-to: `docs/how-to/replay-report.md`.
  ref:DEC-replay-report-default

### Fixed

- Built with `-fno-float-in` for every package, dependencies included
  (`stack.yaml` `$everything`, `package.yaml`). GHC 9.14.1's Float inwards
  pass can build ill-typed Core that computes wrong results at -O1; it
  miscompiled code in LawSpec. (DEC-ghc-9-14)

- The replay report's peak memory is under 2 GB for the truth and the held-out reports (it was 2.9 and 3.8 GB, 5.8 GB at worst): the green matcher no longer builds a hashed tree beside the forest, forests are columns of unboxed arrays (`Canon.Match.Forest` asks about them without saying how they are held), the executable runs under a 1,700 MB heap limit, and an extraction that timed out is no longer cached as the answer for its file. ref:DEC-matcher-forest

- A Haskell function whose equations began with an as-pattern, a record wildcard, a bang, a lazy or a view pattern lost its
  equations to the unit: the extraction read the pattern's operator as the definition of an infix operator, so the unit stopped
  at the signature, in its span and in the green tree. ref:DEC-binding-label

- The matcher no longer links a unit to one of several equally good copies. A match between units
  that differ in name or place is now checked against every free unit of the same kind, so a rule
  copied beside its twin is ambiguous whichever twin the one-to-one node mapping took (localModifier
  to modifier in the replay truth). ref:DEC-matcher-rivals
- A signature change on the lossless tree is named Change Function Declaration, not Extract
  Function: the arity is read from the structure of the left-hand side, which the green tree nests
  under the node before the right-hand side. ref:DEC-matcher-rivals

- No result of the replay, the matcher or `canon lineage` depends on time. The wall-clock limit on an extraction, which read a file as the text of its units when the machine was busy, is gone with its `--seconds` flag, and a file is bounded by its size alone. The matcher's answer no longer varied with how Canon.Match.Gum was compiled once the cause was found: GHC 9.10.3's float-in pass makes ill-typed Core of the exact pass when full laziness and common-subexpression elimination are both off (Core Lint reports it), which is not a flag the build sets. ref:DEC-matcher-determinism

### Changed

- The matcher's forest is a table of 49-byte rows with the kinds, tokens and unit names of both sides of a change interned in one table (`Canon.Match.Forest.fromRaws`), its mapping two dense arrays of 32-bit numbers behind `Mapping` and `partnerOf` (`Canon.Match.Mapping`), the bag of hashes a unit owns two sorted unboxed arrays (`Canon.Match.Bag`), and the passes of `Canon.Match.Gum` and `Canon.Match` are written against `Forest` and `NodeId`, with maps and sets of nodes in `Canon.Match.NodeMap`; the record `Node` and the raw node numbers are gone. A forest costs 50 bytes a node measured, and the answers are the same. ref:DEC-matcher-forest
- The replay uses green trees for 3,500,000 nodes of a commit together, where it used 400,000, so every parseable file of every truth commit but the largest has one (LawSpecRuntime.hs among those of the held-out set) and the sealFrame move is found by identity of form. A unit that stays at its place, in its file with its kind and name, now scores its unit bag's Dice coefficient when that is higher than its node votes, which keeps the truth report at 24 correct, 0 wrong and 51 of 51 negatives rejected with the trees. The truth report takes 191 s and 1.86 GB, the held-out report 436 s and 1.84 GB. ref:DEC-matcher-determinism
- `test/replay/holdout.yaml` is spent: the causes of its failures were fixed, and a holdout-2 mined with the full set of
  languages will replace it. Its report records the score after the fixes, which is no longer an estimate of how
  the matcher does on new history. ref:DEC-replay-holdout

## [0.3.0] - 2026-11-22

### Changed

- `canon check` reports what changed since the last release: the newest tag
  HEAD holds that matches `releases` in `canon.yaml`, `v*` by default. With no
  such tag it fails and says to pass `--base` or `--all`. `canon check --all`
  is the whole-project check `canon check` was, and `canon vet` and
  `canon vet --all` follow suit. `:release` names that side for `--base` and
  `--head`. `CommandCheck` and `CommandVet` keep their meaning for library
  callers; the command line maps bare `check` and `vet` to the scoped forms.
- A diff-scoped check keeps every finding the earlier side did not have,
  wherever it lies, and a changed `canon.yaml` no longer keeps everything: the
  findings it causes are kept and those it resolves are counted, so a
  release's version bump reports nothing by itself.
- canon is built with GHC 9.14.1. On 9.10.3 the parallel repository tests
  wedged the runtime about one run in six, a lost wakeup on a black hole
  (GHC #26324) fixed in 9.14.1; the diff tests run in parallel again.
- A decision naming a unit no file has is reported once for the project,
  rather than by each file.

### Performance

- What git knows about the whole repository is read once per run: the held
  files, the last change of every path, the tags, the commit graph, and the
  described version, eight processes in all. The release a commit first
  shipped in comes from one pass over the graph rather than a
  `git tag --contains` per commit.
- The extraction cache is keyed by what an extraction depends on alone, and
  the project's version, `git describe`, and releases are put on after it, so
  a commit, a tag, or a release no longer empties it. Entries name files from
  the project root, so the working tree, the index, and every commit share one
  cache. Blames and commit messages are cached too. Entries are JSON, written
  whole and renamed into place. Existing caches are read again once.
- Files are checked concurrently, the vetting files are read and blamed
  concurrently, the grammars are interpreted once at first use, and the two
  sides of a diff are read at once. A commit's snapshot is kept for the next
  check against it.
- On LawSpec, about 2,400 files: a warm `canon check --all` went from 137 s
  and 5,781 git processes to about 6 s and 8, with the same findings; a check
  against a base never read before from about 80 s to about 20 s.

## [0.2.6] - 2026-11-22

### Added

- `canon check --base <side> [--head <side>] [<path>]` reports only the
  findings on what changed from one side of the repository to the other. A side
  is a revision, `:index`, or `:worktree`, which is the default `--head`.
  `--staged` compares HEAD with the index and `--unstaged` the index with the
  working tree. Files added, deleted, and renamed are in scope; a finding with
  no file, such as a verdict orphaned by a deleted file, is kept when the
  earlier side did not have it; and a changed `canon.yaml` keeps everything.
  The output ends with how many findings were outside the diff and how many it
  resolved, and the exit code follows the findings it kept. `canon vet` takes
  the same flags. The index and commits are read from a snapshot in a
  temporary directory, written with `git restore`, which never touches the
  index, HEAD, or the working tree.

### Fixed

- A file git does not hold, untracked or only staged, failed the check as git
  being unavailable ("no such path in HEAD"). It is now reported, informationally,
  as not committed, and its material has no author or date.
- A line not yet committed was credited to "Not Committed Yet" as an author and
  change. It is now left out of Who and When, and the file is reported,
  informationally, with the count of uncommitted lines.
- Exemptions are matched against paths relative to the project rather than the
  current directory.
- The walk skips `.mut/` by default. A mutation run keeps a copy of the project's sources for each mutant under `.mut/runs/`, and a copy without its own `canon.yaml` was walked and extracted as project source, so a project with a few retained runs was read many times over. Rice's Tax reads a run's report through `runtime.artefacts`, which does not use the walk. A project that keeps sources under a directory named `.mut` can restore it with `!.mut/` under `ignore`

## [0.2.5] - 2026-11-20

### Changed

- The walk skips every path git ignores and does not track, as git reads its
  `.gitignore` files and excludes, so generated files need not be listed again
  under `ignore` in `canon.yaml`. A file tracked despite a pattern is still
  checked, and outside a repository only canon's own patterns apply.
- Reading a large file takes less memory and time. The Haskell layout lexer's state and every
  token had lazy fields that each kept the state they were made from alive, and the lexer built its
  token list through a recursion that held a frame per token, so a 2 MB module held every layout
  state at once; the fields are strict and the loop is a tail call. A green tree is built from one
  lexing of the file instead of two. The replay builds trees for files up to 1,000,000 characters,
  not 150,000. ref:DEC-parser-memory

## [0.2.4] - 2026-11-20

### Added

- The registry accepts the reference kinds `code` (source code cited by its
  location, such as a file or definition in another repository) and
  `documentation` (a manual or reference page). Projects already cite both.
- `taxes: {sign-off: opted-out}` in `canon.yaml` opts a project out of the
  sign-off tax: material pending sign-off is counted on one line and listed by
  `canon vet`, but no longer fails `canon check`. Other findings still fail.

### Fixed

- The Haskell grammar read a lambda whose first argument is a variable
  spelled from `case`, such as `\cases' -> length cases'`, as `\cases`, and
  failed to parse the file.
- The Haskell grammar accepts the `capi` calling convention of a foreign
  import.
- A Haskell foreign import is a function unit, so the Haddock comment before
  it documents it instead of being reported as an orphan, and an undocumented
  one is owed a comment as a signature is.

## [0.2.3] - 2026-10-21

### Fixed
- A Haddock comment before a record field documents it (`DEC-haskell-field-haddock`): the Haskell dialect binds a `-- |` or `{-|` comment after a record's opening brace, above a field's comma, as in `-- | doc` above `, f :: T`, or after that comma, as ormolu and fourmolu write `, -- | doc` above `f :: T`, on one line or several, to that field, which is then a unit of kind `field` named by its first name whose Why is the comment; canon 0.2.2 reported each as an orphan that no exemption covers, so Ironframe ignored its `Manifest/Types.hs`. Of several comments the last binds, one after the last field stays an orphan, and `-- ^` after a field stays a plain comment. An undocumented field is no unit and a field never requires a comment, so no other unit's id, digest, or requirement changes: canon 0.2.2 and 0.2.3 run over canon itself, LawSpec, Ironframe, and Rice's Tax report the same findings and models and leave every vetting file unchanged. The plain grammar skips comments and already read every placement
- `tools/corpus/haskell.sh` adds ormolu, formatted by itself and sampled to its sources, and Ironframe, and counts the files of each repository that document a record field with a Haddock comment and how many the dialect reads: all 53, and all 3,753 files outside the three exclusions parse through the plain grammar and the dialect

## [0.2.2] - 2026-10-11

### Fixed
- A Haddock comment before a constructor documents it (`DEC-haskell-constructor-haddock`): the Haskell dialect binds a `-- |` or `{-|` comment above a constructor's bar or equals sign, as in `-- | doc` above `| C`, or after it on its line, as ormolu writes `| -- | doc` above `C`, or above a GADT constructor that declares one name, to that constructor, which is then a unit of kind `constructor` named by its constructor (prefix, infix, backticked, record, existential, or strict) whose Why is the comment; canon 0.2.1 reported each as an orphan that no exemption covers. An undocumented constructor is no unit and a constructor never requires a comment, so no other unit's id, digest, or requirement changes; a record field's comment stays an orphan. The plain grammar skips comments and already read every placement; a profile that makes its `constr` rule a unit binds the comment above a constructor. Over the Haskell corpus, 1,538 constructor comments in 126 files that 0.2.1 reported as orphans bind, and every other file's model is unchanged; a file whose last stray comment was such a comment now reports its file unit's span and the git Who and When of the units after it from the parse rather than from where the stray-comment recovery left the tree, and a data type's How includes a first constructor's comment written above its equals sign, as it did the comments after its bars
- Kotlin scripts parse (`DEC-kotlin-script`): `kotlinFile` reads a file that is not a Kotlin file as a script, whose top level holds statements, as a Gradle Kotlin DSL build script's `plugins { }`, calls, assignments, and task blocks do, and imports after a statement, as Gradle reads them after a plugins block; so a profile that names `kotlinFile` for `.kt` and `.kts` files reads both, and every Kotlin file that read before reads the same tree. In the dialect a script's top-level declarations are units that require no comment, a KDoc comment above the first statement after the imports documents the script, as a precompiled Gradle script plugin's does, and one above any other statement is an orphan
- `tools/corpus/kotlin.sh` reads `.kts` files from `kotlinFile`, as a profile does, and adds the Kotlin scripts of Gradle, ktor's whole repository, and Spring Boot, checked out alone by a `*.kts` pattern that `tools/corpus/jvm-common.sh` now passes to a non-cone sparse checkout: 2,694 scripts, all of which parse but two templates Gradle's tests fill in, excluded with their reasons; `tools/corpus/haskell.sh` counts the files of each repository that document a constructor with a Haddock comment and how many the dialect reads

## [0.2.1] - 2026-10-10

### Changed
- A canon patch never changes ids, digests, or vetting files (`DEC-canon-patch-compatibility`), so the lockstep accepts any patch of the running canon's minor: `canon check` passes when `canon.yaml` names under `canon` any `0.2.x` version, earlier or later, or the line `0.2.x` itself, and fails with `canonVersionMismatch` only on another minor; `Canon.Version.patchCompatible` is exported so a tool built on canon accepts the same versions. canon 0.2.1 reads a project written with 0.2.0 unchanged

### Fixed
- The Haskell grammar and its dialect read the valid Haskell LawSpec had to reshape (`DEC-layout-bars-commas-and-of`): a `case` inside a list comprehension, a `let` in a guard followed by a comma or ended by the guard's own `=` or `->` on a later line, a `do` block as a `case`'s scrutinee, a guard following a `do` block, and a `let` with explicit braces before its `in`. The layout hook carries GHC's parse-error rule to bars, commas, equals signs and arrows after a body, to `of`, to an infix operator that starts a line after a `do` block, and to `deriving` after a GADT's constructors, while a multi-way if's guards, a binding's guard commas, a signature naming several bindings, and a guarded alternative's next guard keep the block open; explicit braces, a layout keyword's or a record's, suspend the layout around them as the Haskell report says; a line-leading `do`, `mdo`, `rec`, or `\case` starts an item; a line-leading pragma such as `SCC` sets the line's indentation. The grammars read leading semicolons in statement and declaration lists, a view pattern as a record field's pattern, and `\cases`
- `tools/corpus/haskell.sh` adds ghc's whole `compiler/`, containers, text, bytestring, megaparsec, servant, haskell-language-server's ghcide, and LawSpec at its commit before it reshaped code for canon: 3,634 files, of which all but three excluded ones parse through the plain grammar and the dialect, the new exclusion being a ghc module whose body is an `#include` of a generated file

## [0.2.0] - 2026-10-10

### Added
- Lockstep with the tools built on canon (`DEC-canon-lockstep`): canon is 0.2.0, the version of the ids, digests, and vetting files of the parser rewrite; `canon.yaml` may name the canon version a project's rows were written with under `canon`, and `canon check` fails with a `canonVersionMismatch` finding under any other; `Canon.Project.surveyProject` reads a project once and is what check, vet, and ingest report, with each finding before and after exemptions, and `findingPending` and `findingKey` are exported so a tool counts and shows exactly what the check does
- JSX in the JavaScript and TypeScript grammars and their dialects: elements, fragments, namespaced and member tag names, attributes, spread attributes and children, expression containers, and text with entities, a < opening a tag only where an expression may start as the lexer hook decides from the token before it; `.jsx` files read by the JavaScript grammar, and `.tsx` files by `TypeScriptJsxLexer.g4`, a profile language `tsx` that the test table treats as TypeScript, which reads `<T,>(x) =>` and generic function types as TypeScript does and a tag's type arguments; and Flow's types read by that `.tsx` pair, so a Flow project names it for its `.js` files. `tools/corpus/javascript.sh` now parses all 1,816 files of React's packages as Flow and the JSX of Next.js's examples and Material UI, and `tools/corpus/typescript.sh` the `.tsx` files of shadcn-ui, Next.js, and Material UI, 12,636 files in all of which one, a Babel proposal's pipeline operator, is excluded
- Unit ids for files under paths holding whitespace (`DEC-path-id-segments`): each whitespace character of a path segment is percent-encoded, `%20` for a space, so the id reads back from the vetting files; no other character changes, so every existing id and digest is unchanged
- Swift as a language: a Swift grammar written for canon under `grammars/swift/`, `SwiftLexer.g4` and `SwiftParser.g4`, under canon's MIT license (grammars-v4's Swift 5 grammar states no license, so canon does not vendor it), following the grammar summary of The Swift Programming Language production by production under its names and the Swift compiler's parser where the two differ, reading Swift 6 (strings with nested interpolations, multi-line and raw strings, bare and extended regex literals, Unicode operators, actors, macros, typed throws, value generics, and `~Copyable`), parsing every declaration with its attributes and modifiers and reading bodies as runs of tokens, with a lexer hook selected by `SwiftLexerBase` that emits `NEWLINE` where a line break ends a statement and hides the `#if` branches a build does not compile, and `tools/corpus/swift.sh`, which parses 17 of the most used Swift projects at pinned commits, 5,605 files of which none fails outside one excluded tutorial step the compiler rejects; `#if` read by build as for C# and F#, Swift's `#elseif` and compilation conditions such as `os(Linux)` and `swift(>=5.9)` read by `Canon.Preprocessor`; `public` and `open` labeled `required`, `internal`, `package`, and `override` `optional`, `private`, `fileprivate`, and `@_spi` `hidden`, attributes `marker`, and enum cases and the bodies of protocols and extensions `inherited`; a Swift profile with structs, classes, actors, enums and their cases, protocols, extensions, functions, initializers, deinitializers, subscripts, variables, constants, type aliases, associated types, macros, operators, and precedence groups as units; Swift Testing's `@Test` and `@Suite` and XCTest's `test*` methods in test targets in the test table; a canonically commented dialect in which `///` and `/**` are canonical comments as DocC reads them and one after an attribute or above a statement is an orphan; and `lang_samples/swift-argument-parser`, twelve files of Swift Argument Parser vendored with its license; Swift joins the planned languages of the parity list, and Erlang, Elixir, and Gleam its current ones
- Scala as a language: a Scala grammar written for canon under `grammars/scala/`, `ScalaLexer.g4` and `ScalaParser.g4`, under canon's MIT license (grammars-v4's Scala 3 grammar states no license, so canon does not vendor it), following the Scala 3 syntax summary production by production under its names and the Scala 3 compiler's parser where the two differ, reading Scala 3 and the Scala 2 forms the compiler still reads (procedure syntax, `_` imports, symbol literals, `implicit`, `forSome`, XML literals), parsing every definition with its annotations and modifiers and reading bodies as runs of tokens, with a lexer hook selected by `ScalaLexerBase` that inserts `INDENT`, `OUTDENT`, and `NEWLINE` where the compiler's scanner does, and `tools/corpus/scala.sh`, which parses 23 of the most used Scala projects at pinned commits; `private`, `protected`, and `override` labeled `optional`, annotations labeled `marker`, and enum cases labeled `inherited`; a Scala profile with objects, package objects, classes, case classes, traits, enums and their cases, defs, vals, vars, givens, extensions, and type aliases as units; JUnit annotations and munit, ScalaTest, and utest suite files in the test table; a canonically commented dialect in which `/**` is a canonical comment and one after an annotation or in a statement or expression is an orphan; and `lang_samples/scala-iron`, Iron 3.3.2's constraint core and two of its suites vendored with its license
- Groovy as a language: Apache Groovy's own ANTLR 4 grammar under `grammars/groovy/`, with its `AbstractLexer` members ported as a lexer hook that tells slashy strings from division and hides newlines inside brackets, its `AbstractParser` predicates answered by a parser hook, the lexer predicates that looked ahead written as characters, each kind of type and constructors as rules of their own, `private` labeled `optional` and annotations `marker`; a Groovy profile in which every declaration not private requires a comment; JUnit annotations and Spock feature methods named by strings in the test table; and `lang_samples/groovy-spock-genesis`, spock-genesis 0.6.0 vendored with its license
- A canonically commented dialect of Groovy under `grammars/groovy/canonically_commented/`: `/**` Groovydoc comments are canonical comments in a lexer mode of their own, each type, constructor, method, field, and enum constant is a labeled unit alternative that holds `publicByDefault` labeled `required`, and Groovydoc after an annotation or above a statement is an `orphan`
- Canonically commented dialects of Kotlin and Clojure: KDoc `/**` comments in a `DocBlock` lexer mode, with each top-level declaration, member, companion object, secondary constructor, enum entry, and constructor property a unit, a top-level declaration labeled `required` through the empty rule `publicByDefault`, class bodies `inherited`, and `private`, `internal`, `override`, and `actual` `optional`; and Clojure's `defn`, `defn-`, `defmacro`, `defmulti`, `defprotocol` and its methods, `defrecord`, `deftype`, `def`, and `deftest` as unit alternatives tried before the generic list, with the docstring or `:doc` metadata as the Why, the `ns` docstring as the file's, `^:private` and `^:no-doc` `optional`, and a string after a function's parameters an `orphan`
- A `why` element that is one string literal, as a Clojure docstring is, is read without its quotes and escapes, with its `ref:KEY` and `license:KEY` citations taken from its text
- Kotlin functions marked `@Test`, `@kotlin.test.Test`, `@org.junit.Test`, or `@org.junit.jupiter.api.Test` are tests wherever they live, through the `marker` label the Kotlin grammar now puts on each annotation; the Clojure sample profile makes `deftest` forms units
- A canonically commented dialect of Prolog under `grammars/prolog/canonically_commented/`: PlDoc's `%!` and `%%` line comments at the start of a line and `/**` block comments are canonical comments in lexer modes of their own, a `/** <module>` comment is the file's Why, the clauses of a predicate and a declaration of it are one unit named `name/arity`, DCG rules are nonterminals, plunit tests are units of kind `test` named by the test's name, and the module's export list requires a comment on what it exports
- The `arity` element label, which names a unit `name/arity` and merges adjacent units so named with one kind and name, unless a later one has a Why of its own
- A canonically commented dialect of the Folio under `grammars/folio/canonically_commented/`: a page's front matter is the Why of its `doc` unit, named by its id, each section with prose is a `section` unit whose Why is that prose, and front matter below the top of a page is an orphan; the root profile still reads `docs/` through the plain grammar
- The LawSpec parity list: the root `canon.yaml` pins the languages LawSpec targets now and by plan under `parity`, and the `parity` test group asserts that each has a grammar, a profile, a dialect, and a sample, that pieces another branch delivers are named under `pending` exactly, and that no grammar directory is outside the list
- Canonically commented dialects of Go and Python under `grammars/golang/canonically_commented/` and `grammars/python/canonically_commented/`. In Go a comment that starts its line where a declaration may follow is a doc comment, decided by a `GoLexerBase` hook that also hides one a blank line parts from its declaration; top-level declarations, specs of groups, fields, and interface elements are units; exported names are labeled `required` through a `GoParserBase` predicate. In Python the docstring that opens a module, class, or function body is the `why`, decorators are `marker`s, public top-level names are `required`, class bodies `inherited`, and private names, dunders other than `__init__`, and `@overload` stubs `optional`, through `Python3ParserBase` predicates
- The plain `//` and `/*` markers of a Go doc comment are stripped from a Why
- Canonically commented dialects of Rust, C#, and F# under `grammars/<lang>/canonically_commented/`: doc comments are canonical comments in lexer modes of their own, each item, type, member, field, variant, and case is a labeled unit alternative with `why` and `what`, misplaced doc comments are `orphan`s, and the plain grammars' `required`, `optional`, `inherited`, and `marker` labels are kept; the F# hook holds doc comments until the next code token's layout tokens
- Canonically commented dialects of JavaScript and TypeScript under `grammars/javascript/canonically_commented/` and `grammars/typescript/canonically_commented/`: a `/**` comment is JSDoc or TSDoc in a lexer mode of its own and documents the declaration, class member, interface or object type member, or enum member below it; a file's first one documents the file when it holds `@file`, `@module`, `@license`, or `@packageDocumentation`, or a blank line or an import follows it; one above any other statement or inside an expression is an `orphan`; `export` is labeled `required`, class, interface, and enum bodies `inherited`, and `private`, `protected`, and `#private` names `optional`
- `JavaScriptParserBase` and `TypeScriptParserBase` predicates `n` and `p` answered by a parser hook, so a getter, a setter, and `static` are told from a member so named
- The `ordinal` element label, which names a unit without a name by its position, and a `why` element of a dialect's start rule outside every unit as the file's Why, as Rust's `//!` is
- Every branch of a C# or F# `#if` that some build compiles is read: a file is read once per build of a few assignments of its symbols that together read every such branch, and what each build finds is merged by id
- The `inherited` element label: a unit under it requires a comment when the unit around it does, unless it holds an `optional` element; the bodies of Rust traits and enums and of C# interfaces and enums carry it
- Semantic predicates answered by a parser hook keyed by the parser grammar's `superClass`; `CSharpParserBase` checks that `=>`, `>>`, and `>>=` touch and that a `var` declaration has one declarator
- The holes of a C# interpolated raw string are parsed, in a lexer mode whose hook counts the dollars and quotes of the opener
- Rust variants and named fields as units, and tuple fields named by their position through `name: {ordinal: true}`
- `signatures` in a profile: where a signature file such as F#'s `.fsi` and its implementation are both checked, the comment is required on the signature and not the implementation, and what the signature omits is private
- F# local `let` bindings in a body as units, so a doc comment on one binds
- The `ErlangPreprocessor` lexer hook, which expands the macros an Erlang file defines before parsing, one definition per name and arity, so a macro that stands for part of a form parses
- The `arity` element label, which names a unit by name and arity: Erlang functions, types, and callbacks are `info/2`, and EUnit tests are the `*_test/0` functions
- `joinAcrossBlankLines` and `hiddenTags` in a profile's comment syntax: the Gleam profile joins `///` lines across blank lines as the Gleam compiler does, and the Erlang profile hides a function whose EDoc comment holds `@private` or `@hidden`
- A `@typedoc` token of its own in the Elixir dialect, so a `@typedoc` documents only a type
- Canonically commented dialects for Elixir, Gleam, and Erlang under each `grammars/<lang>/canonically_commented/`: lexer modes read `@doc` and `@moduledoc` strings, `///` and `////` lines, and `-doc` strings and EDoc comments as canonical comments, and labeled alternatives make each definition a unit; the Erlang dialect labels `-export` entries `export`
- The `hidden` element label and the `hidden` requirement: a unit its language hides from the documentation, as `@doc false`, `@moduledoc false`, `-doc false`, `-moduledoc false`, EDoc `@private`, and Gleam `@internal` do, needs no comment unless it is a test, and so do the units inside it; a doc comment directly above it is reported as attached to nothing
- The `merge` element label, the dialect form of `mergeClauses`, and the `file` element label, whose elements are joined into the Why of the file
- `interpolation` in a profile's comment syntax, so a quote inside `#{...}` does not end the string around it
- Erlang: the Erlang profile makes functions with their `-spec`, types, records, and callbacks units, binds `-doc` to the function below and `-moduledoc` to the file, and an Erlang test module; `REQ-erlang-support` in the registry
- Terraform's JSON syntax, `.tf.json` and `.tfvars.json`, read by the HCL dialect into the same units with the same names, with a `//` property as a block's Why; the HCL profile owns them by name
- The `qualifier` label: a key on a node that is no unit becomes the first part of the name of every unit below it
- HCL blocks named by what tells them apart: an aliased provider as `provider/aws.west`, `moved` and `removed` blocks by the address they move from, `import` blocks by the address they import to; only blocks that nothing tells apart are numbered
- Pulumi `template` config entries as units of kind `templateConfig`
- HCL as a language: an HCL grammar written for canon under `grammars/hcl/`, from the HCL native syntax specification, with a lexer hook that hides line breaks inside brackets and closes heredocs at their delimiter, and a canonically commented dialect in which every top-level Terraform block is a unit named by its labels joined with a dot, each `locals` entry is a unit, a comment directly above a block is its Why, and the `description` of a variable or an output is a Why too; variables and outputs require one; `run` blocks of Terraform test files in the test table; Terraform's `.terraform` directory skipped by default; and `lang_samples/hcl-terraform-aws-key-pair`, terraform-aws-key-pair vendored with its license
- Pulumi YAML as a language: a grammar of the block structure of YAML 1.2 written for canon under `grammars/yaml/`, with a lexer hook that turns indentation into layout tokens and ends block scalars, and a canonically commented dialect in which each resource, variable, output, and config key of a Pulumi program is a unit named by its key, with the comment directly above it, or a config key's `description`, as its Why; outputs and declared config keys require one; and `lang_samples/pulumi-yaml-examples`, three Pulumi examples vendored with their license
- `files` in a profile: file name patterns such as `Pulumi.*.yaml`, matched before any profile's extensions, so a profile can own some YAML files without owning all of them
- A unit whose alternative holds several `what` elements is named by their texts joined with a dot, and a `why` element that is a string rather than a `canonicalComment` is documentation written as data, read without its quotes or heredoc delimiters and with its citations taken from its text
- C# as a language: the grammars-v4 C# 7 grammar under `grammars/csharp/`, with its `CSharpLexerBase` ported as a lexer hook that tracks interpolation holes and reads one branch of each `#if`, attributes and modifiers moved into each kind of type and member so a doc comment above the attributes binds, `public` and `protected` labeled `required`, and C# 8 to 14 syntax added, from records and patterns to raw strings and extension blocks; a C# profile with namespaces, types, and members as units; xUnit, NUnit, and MSTest attributes in the test table; and `lang_samples/csharp-guardclauses`, Ardalis.GuardClauses vendored with its license
- F# as a language: an F# grammar written for canon under `grammars/fsharp/`, which parses namespaces, modules, bindings, types, members, fields, and cases and reads expressions as runs of tokens, with a lexer hook that turns the offside rule into layout tokens; an F# profile in which `private` and `internal` are labeled `optional`; xUnit, NUnit, FsCheck, and Expecto attributes in the test table; and `lang_samples/fsharp-giraffe-viewengine`, Giraffe.ViewEngine vendored with its license
- `directives` in a profile's comment syntax: a directive line, and where outer doc openers are given a plain comment line, does not part a doc comment from its unit, and a comment in an `#if` branch canon does not read binds to nothing and is no orphan
- A profile unit is required when its node holds an element labeled `required`, and not required by its rule when its node holds one labeled `optional`
- Elixir as a language: a structural Elixir grammar written for canon under `grammars/elixir/`, since the grammars-v4 Elixir grammar parsed 71 of 308 real files, reading statements, interpolating strings and heredocs, sigils, and every kind of definition with the attributes above it; an Elixir profile with modules, protocols, implementations, functions, macros, guards, delegates, callbacks, types, structs, exceptions, and ExUnit tests and describe blocks as units; ExUnit and StreamData tests in the test table; and `lang_samples/elixir-jason`, Jason 1.4.5's formatter and its tests vendored with Jason's license
- Gleam as a language: a grammar of Gleam's module level written for canon under `grammars/gleam/`, reading imports, functions, types with constructors and labelled fields, and constants with their attributes; a Gleam profile that requires a comment on public items; gleeunit's `*_test` functions in the test table; and `lang_samples/gleam-stdlib`, two stdlib modules and a test module vendored with the stdlib's licence
- `docAttributes` in a profile's comment syntax: an attribute such as Elixir's `@doc` followed by a string is scanned as a comment whose body is the string's contents, and a string delimiter of three or more characters may span lines
- `mergeClauses` on a unit rule, which makes adjacent matches with one name a single unit unless a doc comment above a later one starts a new unit, and several unit rules naming one parse rule, told apart by `firstToken`
- Rust as a language: the grammars-v4 Rust grammar under `grammars/rust/`, with its base-class predicates replaced in the grammar, attributes and visibility moved into each kind of item so a doc comment above the attributes binds, macro token trees parsed one token at a time, and seven fixes where upstream rejected stable Rust, among them a string ending in an escaped backslash; a Rust profile with functions, structs, enums, unions, traits, macros, type aliases, constants, statics, impls, and modules as units; `#[test]` and four other test attributes in the test table; and `lang_samples/rust-scopeguard`, scopeguard 1.2.0 vendored with its licenses
- `outerDoc` and `innerDoc` openers in a profile's comment syntax: with outer openers given, only a doc comment binds to the unit below and a plain comment is neither a Why nor an orphan, and an inner doc comment such as Rust's `//!` binds to the unit that encloses it or to the file; adjacent line comments merge only when they open alike
- Unicode property classes such as `\p{L}` and `\p{Zs}` in lexer character sets, matched by general category
- CALM 1.2 architecture ingestion exposes nodes, relationships and flows with stable identities and descriptions, and rejects duplicate identities and dangling references.
- Python first-statement docstrings attach to modules, classes and functions; multiline string contents no longer produce spurious comments.
- Folio supports closed Javadoc/KDoc block comments and comment-free JSON outputs.
- Extraction cache revision and sibling grammar inputs invalidate stale parser results.
- Syntax highlighting from the language's own lexer: `Canon.Highlight` classifies tokens into keyword, comment, string, number, type, meta, name, and plain from the grammar's shape and a profile's `highlight` overrides; `canon site` paints fenced blocks with GitHub's palette; `projectInterpreters` is the one loader of a project's interpreters
- The `runtime` section of `canon.yaml` may name the `command` that runs the mutation, which canon carries and does not read
- Makefiles as a language: canon's own canonically commented dialect under `grammars/make/`, with `# |` comments, rules that require them, and variables that may carry them; a `Makefile` for canon itself, and the walk matches extensions as suffixes so `Makefile` is one
- The Folio, the literate form: `grammars/folio/` reads a page, `canon tangle` writes what its blocks tangle to (ported from wavelet's tangler, byte for byte, with a comment for scaffolding that carries prose), `canon check` parses the tangled text with the embedded grammar and relocates every unit and decision into the pages, and `canon site` renders `docs/` to a static site. Rule 2 admits a `docs/` tree split by Diátaxis; a page is material of kind `doc` under `canonical_vetting/doc/`; a page may name a `video` reference; `embeds` in a profile declares the languages a page's blocks tangle
- The Haskell dialect labels a function's type `signature` and every top-level binding `binding`, and the extractor attaches each binding to the unit before it with its name, so a function's How is its equations, its span ends at its last real token, and its What carries the signature; a How never contains the Why. The kind `name`, Rice's Tax's What queue, is built into every configuration with canon's four words, so its rows are never undeclared and an exemption can cover them
- JavaScript, TypeScript, Python, Go, and Kotlin as profile languages, with their grammars-v4 grammars under `grammars/` and one sample project each: chalk, ky, itsdangerous, google/uuid, and Turbine. The interpreter reads Unicode property classes, grammar imports, and lexer semantic predicates decided in place by the hooks, allows an empty match that changes mode, and gains ports of `JavaScriptLexerBase`, `TypeScriptLexerBase`, and `Python3LexerBase`; a unit name may come from the rule's own tokens with `direct`; the test table covers the five languages; the parser memoises loops and precedence climbing by position, so TypeScript files that ran for minutes parse in seconds
- The vetting ledger is a directory, `canonical_vetting/`, with a file per kind and subject: comment verdicts mirror the source tree under `comment/`, the ledger's sit in `ledger/canonical_decisions.yaml`, and the registry's in `registry/canonical_refs.yaml`. Keys stay in full and one verdict per line, so blame is unchanged; `canon ingest` writes the directory and reports how many files it holds; a `canonical_vetting.yaml` from the single-file layout is refused with the instruction to delete it and ingest again. The `vetting` key of `canon.yaml` now names the directory
- A replaceable git runner in `Canon.Git.Shell`, so a host without processes, such as a WebAssembly runtime, can run git for canon; the Haskell dialect accepts `NOINLINE` and `INLINE` pragmas on names
- Rule 10: a subject may be exempt until a version in `canonical_exemptions.yaml`, by path pattern or key, for named kinds, with a reason; `canon check` reports covered material as exempt rather than pending and fails once the revisit version is reached. `canon.yaml` may carry a `runtime` section canon does not read, so every tool's parameters live in one file; `canonical_runs.yaml` is the default name of the runs file
- Vetting rows of kinds other tools raise: `canon.yaml` declares a kind with its verdict words and what each does, open, closed, work, or deferred; a row keyed `kind/id` under `canonical_vetting/<kind>/` counts as pending while its word is open, is signed like any other, and is reported when its kind or word is undeclared. The digest field of every row is named `digest`, and a row may carry a `run` field naming the run another tool decided it against, which canon carries and does not read
- Rule 9: every piece of canonical material is signed off by whoever did it. Ledger entries and registry entries join comments in `canonical_vetting.yaml`, keyed `ledger/KEY` and `registry/KEY`, pending until a verdict is set and stale when edited; the sign-off records the verdict line's committer and the commit's co-authors, and `canon decisions` shows it after each entry
- Haskell as a dialect language: `grammars/haskell/canonically_commented/` tokenizes Haddock `-- |` and `{-| -}` comments, labels unit alternatives and export-list entries, and the layout port holds doc tokens until the next code token; the root `canon.yaml` checks canon's own `src`, `app`, and `test` through it
- The export rule: a dialect that labels export entries requires a comment on exactly the exported units, or on every named unit when a module has no export list
- Canonical comments on every rule of the plain Haskell grammar and on every exported unit and module of canon's own source, ingested as pending for a human to vet
- Four fixes to the vendored Haskell grammar and its layout port, so all seventy-seven Haskell files in the repository parse: standard literals with escapes, contextual keywords and pragma names as identifiers, block closing on a dedented `where` or brace, and doc-comment holding
- Rule 8: the name says what and the comment says why, so a comment that restates the name is vetted bad; applied to one Gson test as the worked example, with its requirement recorded in the sample's registry
- Test recognition: the `marker` element label on annotations in the Java dialect, a built-in table per language of test markers and name patterns (JUnit 3, 4, and 5, jqwik, EUnit, plunit, and naming conventions for Clojure and Haskell), `test` on every unit in the model, a required comment on every test, and two failing checks: a commented test that cites no `requirement` and a requirement no test in the project cites
- Canonical comments on every rule of the plain Java grammar and its dialect, with the BSD header citing its license, so both are checked at the root; test sources are not exempt from canonical comments, since a test's Why is the requirement it verifies
- Java as a language: the grammars-v4 Java grammar under `grammars/java/` and its canonically commented dialect, with `required = PUBLIC` making a public member's comment required, interface members required outright, and misplaced Javadoc comments accepted as `orphan` and reported
- Three Java sample projects as submodules, Apache Commons Lang, Joda-Time, and Gson, each ingested with every Javadoc comment pending
- Rule 7 and `canonical_vetting.yaml`: `canon ingest` records every canonical comment as pending with a digest of its text, `canon vet` lists what needs a verdict with its text, a human sets `good`, `bad`, or `deferred` with a revisit version and commits, the assessor is the author of that commit from `git blame`, the model carries the verdict, assessor, time, and commit on each decision, and `canon check` fails on pending, stale, bad, and overdue comments and ends with `report invalid` while any are pending
- The `required` and `orphan` element labels in canonically commented grammars, and the rule that only a labeled alternative containing a `why` element is a unit, so upstream alternative labels stay inert
- License as the third reason for a canonical comment, cited as `license:KEY` against registry entries of kind `license`; a comment that reads like a license notice without a key is reported informationally, and a key that is not a license fails
- A doc comment on a file's first non-blank line binds to the file unit; the canonically commented meta-grammar allows one before the grammar declaration and carries its BSD notice there
- A Haskell sample project, with the Haskell grammar vendored and its layout base lexer ported to a lexer hook that injects the virtual braces and semicolons the grammar expects
- The parser keeps one tree per rule and span, chosen in preference order, so large ambiguous grammars parse in polynomial time and memory instead of enumerating every derivation
- Language profiles in `canon.yaml`: any interpretable grammar becomes a modelled language, with units taken from named parse-tree rules and comments scanned by the profile's syntax
- Nested projects: a directory with its own `canon.yaml` is checked with its own configuration, and `root` points a project at sources kept elsewhere, such as a submodule
- `lang_samples/` with Erlang, Clojure, and Prolog projects as submodules, and their grammars vendored under `grammars/`
- Precedence climbing for directly left-recursive rules, giving ANTLR's trees for expression grammars, and the `caseInsensitive` grammar option
- `canon check` with no path, or with a directory, checks every supported file under it, skipping version control, dependency, build, and editor directories by default and whatever `canon.yaml` lists under `ignore` in gitignore syntax; `canon files` lists what the walk visits
- `canonical_decisions.yaml`, the decision ledger, with rule 6; `canon decisions` to list it; and checks that fail on an open decision past its revisit version, a superseded decision without a decided successor, a key shared with the registry, or a missing named unit, and inform on an uncited decided decision or a comment citing an open one
- A lexer and parser interpreter that turns any grammar value into a running lexer and parser: longest match with non-greedy loops, modes, channels and commands, implicit literal tokens, a hook interface for target-language lexer actions, and an all-parses parser with left recursion
- `grammars/antlr4/canonically_commented/`, the canonically commented dialect of the meta-grammar, with a doc comment on every rule so it parses itself
- `canon parse` for parsing a file with an interpreted grammar, and `canonical` grammar entries in `canon.yaml` that `canon check` uses to report the first token a dialect refuses
- The canonical model: code units with stable path-based ids answering What, How, Where, Who, and When; decisions binding a Why to units; evidence on every answer; emitted as YAML with alphabetical keys and a schema version
- `canonical_refs.yaml`, the reference registry, and `canon.yaml`, the configuration file, with their readers
- A git provider that fills Who and When from `git log`, with a static implementation for tests and pure parsers for log and blame output
- The first extractor, over ANTLR grammar files, binding doc comments to the rule directly below them under a provisional `ref:KEY` citation syntax
- `canon model <grammar.g4>` and `canon check <grammar.g4>` subcommands; checks report unresolved keys, dangling decisions, missing required comments, orphan doc comments, and unavailable git
- `Canon.Antlr4` library that reads an ANTLR4 `.g4` file into a grammar value with source spans, scans its comments, prints it back to `.g4` text, and answers the questions ANTLR's Java `Grammar` object answers: rules by name, token vocabulary, literal aliases, modes, lexer commands, actions and predicates, references and undefined references, nullability, left recursion, and reachability
- `grammars/antlr4/` with the vendored ANTLR4 meta-grammar and an empty `canonically_commented/` husk
- Test suite on tasty and tasty-hedgehog, with generators for whole grammars, a round-trip property from pretty-printing to parsing, and fixture checks that both vendored meta-grammar files read with their known structure
- `grammars/` directory with the `grammars/<lang>/canonically_commented/` structure, seeded with an empty `haskell` language directory
- README section stating the six questions a codebase must answer and where each is answered

### Changed
- The canon binary and the test suite run with parallel garbage collection off (`-qg`), which multiplied CPU time several-fold on many cores: TypeScript's checker.ts through the dialect takes 5 seconds rather than 15
- The parser recognizes first, keeping only ends in a packed table, and builds the one tree returned afterwards; the lexer folds one-character elements into character tests; and a dialect's stray-comment recovery reuses the recognizer's table of the round before instead of reading the file again. The trees and failures are unchanged, and the slowest corpus files parse within 10 seconds and 1 GB: generated C# of 31,000 lines in 6 seconds instead of 46 and 950 MB instead of 10 GB, TypeScript's checker.ts through its dialect in 7 seconds instead of 26, and with 40 stray doc comments in 6 instead of 176
- `canon ingest` drops the pending rows of material that no longer exists, never a row with a verdict nor one in a file it could not read, and removes a vetting file left empty; it reports how many it dropped
- Corpus scripts `tools/corpus/java.sh`, `kotlin.sh`, and `groovy.sh` clone widely used Java, Kotlin, and Groovy projects pinned to a commit, shallow and sparse, under `/tmp/corpus`, parse every file with the plain grammar and the canonically commented dialect, and report per repository the files parsed, the deliberate exclusions with their reasons, and the slowest files; the results are in each grammar's README under Corpus
- The Kotlin lexer reads letters and digits as the Unicode categories `[\p{L...}]` and `[\p{Nd}]` instead of importing `UnicodeClasses.g4`, whose ranges were tokens tried at every character: Kotlin files lex five to ten times as fast, and `UnicodeClasses.g4` is no longer vendored
- An `export` element that holds a `what` and an `arity` element exports `name/arity`, so Prolog's `name//N` exports the nonterminal unit `name/N`
- A `why` element that holds `how` elements is the Why without them, and a unit with several `how` elements has them all as its How
- A Go directive line among `//` lines, such as `//go:generate`, `//nolint`, or `// +build`, is left out of a comment's Why
- The parser memoises each repeated element by position, so a file that does not parse fails as fast as one that does parses, instead of taking minutes
- HCL templates must pair `%{ if }` with `%{ endif }` and `%{ for }` with `%{ endfor }`
- A quoted YAML key is named without its quotes; flow collections read JSON-like pairs such as `{"a":1}` and Pulumi interpolations such as `[${a}]`
- A `why` element inside an optional or repeated block is optional
- A parser grammar may name its comment rules in `strayComment` options: where a parse fails at such a comment, or within three tokens after one, canon reads the file again without it and reports it as an orphan, for as long as each round moves the failure forward; the Rust, C#, F#, Elixir, Gleam, Erlang, and Haskell dialects name theirs, so a doc comment never fails their parse
- Erlang dialect: a module without an export list exports nothing unless it compiles with `export_all`; a header still exports everything
- Gleam dialect: `///` inside a function body or other brackets is an orphan rather than a token of the body
- HCL dialect: in Terraform JSON a variable's or an output's `//` property wins over its `description` wherever either is written
- Rust requires a comment on what a crate exports, as rustc's `missing_docs` lint does: a bare `pub` and `#[macro_export]` are labeled `required`, the items of a trait and the variants of an enum inherit their container's requirement, and private items, `pub(crate)` items, and trait impl methods need none
- A Rust trait impl is named by its trait and self type, as `Deref-for-Guard<T>`, rather than by its self type with an ordinal
- A unit's name runs its tokens together with a hyphen where the source spaces a word from what follows, so a Haskell instance head `Named Shape` is named `Named-Shape`
- The members of a C# interface or enum require a comment when it does; `private`, `internal`, and `private protected` are labeled `optional`, and `protected internal` is required
- An element labeled `optional` wins over one labeled `required` in the same node
- A doc-comment opener followed by a slash, or one ending in a star followed by another, opens a plain comment, so `////`, `/**/`, and `/***` banners are not documentation in Rust, C#, or F#; and a `ref:` key ends where markup starts, so `ref:KEY</summary>` in an XML doc comment cites `KEY`
- Where plain comment lines, directive lines, and unread `#if` branches stand between a doc comment and its unit, one rule now applies: the unit is taken to start above those lines, a plain comment line being one held by a scanned plain comment that starts its line; it replaces both the C# and F# text-prefix check and the Elixir stretching of a doc comment over the comments below it
- Where a profile gives outer doc openers, full-line plain comments directly below a doc comment no longer separate it from its unit, and an outer doc comment on a file's first line documents the item below it rather than the file
- The decree of no comments in canon's own code ends: the standard is canonical comments in Haddock form on exported units and module headers, and nothing else
- The tetris sample is checked through the Haskell dialect instead of a profile with `units`, which brought its findings from 92 to 25 missing comments and no parse failures
- `canon check` stops at nested projects instead of checking them too, so the root check reports canon's own state and each sample is checked from its own directory
- The canonically commented grammar carries the extraction rules: a `DocComment` lexer mode tokenizes canonical comments, and labeled alternatives with `why`, `what`, and `how` elements name unit kinds and locate the answers, so `canon` generates the parser that slurps the five W's and the H from the grammar instead of a hand-written extractor; the plain meta-grammar files are now the language's own grammar with canonical comments on every unit, the `canonical` entry in `canon.yaml` and the hand-written ANTLR extractor are gone, `canon model` goes through the language profile, and unit ids for grammars are file-path based like every other language
- Versions follow Semantic Versioning 2.0.0 rather than the Haskell Package Versioning Policy; the released version is 0.1.0, decision entries and `canon.yaml` use three-part versions, and pre-release labels order as the specification says
- The lexer compiles a grammar once into decoded literals, character predicates, and first-character filters, and the parser compiles a grammar once into FIRST sets that prune alternatives, vector memo tables, and difference-list children; the largest Haskell sample module went from 10.6 seconds to 1.3, and profiling shows the parser at under one percent of the remaining time
- `canon check` parses files concurrently, caches extractions under `.canon-cache/` keyed by content, grammar, profile, and git revision, and derives Who and When from one `git blame` per file; the Haskell sample check went from 26 seconds to 1.4 cold and 0.2 warm with identical findings
- JavaScript and TypeScript dialects: a doc comment that starts with `@type` or `@satisfies` is a type cast or annotation and is neither a Why nor an orphan
- JavaScript and TypeScript dialects: the properties, methods, and accessors of an object literal that an exported binding or `export default` holds directly are units that inherit the export's requirement
- TypeScript dialect: overload signatures and their implementation are one unit whose Why is the first comment, and the members of object types in a union or an intersection on the right of a type alias inherit its requirement
- The ANTLR dialect parses a rule without a canonical comment and reports the comment missing through the empty rule `documentedRule` labeled `required`, binds the last of several comments in a row and reports the others as orphans, reads `/**/` as a plain comment, and names `canonicalComment` in a `strayComment` option
- The Makefile dialect is the only Makefile grammar and reads every makefile itself; `export X = 1` is a variable unit
- Corpus scripts `tools/corpus/erlang.sh`, `elixir.sh`, and `gleam.sh` clone popular projects at pinned commits and parse every file with the plain grammar and the dialect: Erlang/OTP, RabbitMQ, ejabberd, and recon; Elixir, Phoenix, Ecto, Plug, and Jason; and the Gleam stdlib, compiler, and 23 packages, each at 100% of its files or a documented exclusion, as each grammar's README records
- canon's own vetting is deferred until 1.0 (`DEC-vetting-deferred`): `canonical_exemptions.yaml`, named in `canon.yaml`, exempts the root's comments, pages, ledger, and registry until 1.0.0, and the open decisions `DEC-cabal-file`, `DEC-comment-attachment`, `DEC-grammar-coverage-findings`, `DEC-sample-project-readme`, and `DEC-version-duplication` are revisited in 1.0.0, so `canon check` at the root passes with the debt counted; the samples keep their own state

### Fixed
- Each test takes a scratch directory of its own, created atomically, so suites of several checkouts running at once no longer delete or overwrite each other's files; sixteen suites run together now pass, where eight together failed three to six tests each
- Python: the syntax of Python 3.8 through 3.15 parses, named expressions, positional-only lambda parameters, any expression as a decorator, parenthesized context managers, starred returns, yields, for iterables, and subscripts, `*args: *Ts`, a match on a tuple and `case` as a name, a unary plus in a pattern, `except*`, `except A, B:`, type parameters and `type` aliases, `lazy` imports, digits grouped by underscores, t-strings, f-strings whose fields hold strings in the same quotes, nested fields, and comments, and a byte order mark; a docstring with many backslashes lexes in linear time rather than doubling with each, and a list, call, or subscript of n items parses in time linear in n rather than its square; in the dialect a t-string is no docstring and `isPublicTopLevel` reads back only to the block around a definition. `tools/corpus/python.sh` parses 7,114 files of CPython's `Lib/`, Django, requests, Flask, numpy, pandas, and the itsdangerous sample, all but five excluded fixtures and non-UTF-8 modules, with both grammars
- Go: `nil` is an identifier, so the builtin package's `var nil Type` parses; a method may declare type parameters and a literal value in braces may elide its type, as the Go parser accepts since 2026; a lone semicolon is an empty statement; a block, a switch or select clause, a literal value, and a call parse in time linear in their length rather than its square. In the dialect a comment inside a value that goes on over several lines is no doc comment, comments with no blank line between them are released or hidden together, so a block comment and a line comment ending a file no longer fail the parse, and a line comment ends after its last word, so a package comment of thousands of lines parses at once. `tools/corpus/go.sh` parses 19,345 files of Go's `src/`, Kubernetes, moby, hugo, terraform, and the uuid sample, all but 47 excluded invalid-code fixtures of Go's own test data, with both grammars
- A greedy lexer loop continues once from each position it reaches, so a loop whose alternatives match the same character, as an identifier part that is both a letter and a connector, lexes in linear time rather than doubling with each such character
- JavaScript: logical assignment, a trailing comma after the last parameter, a number such as `1.` with no fraction digits, private brand checks `#x in o`, and `using` and `await using` declarations parse, and an identifier with many underscores lexes in linear rather than exponential time; in the dialect a JSDoc comment above a local binding or an expression statement is an orphan the grammar reads. `tools/corpus/javascript.sh` parses every one of the 2,077 files node accepts in React's packages, node's `lib/`, lodash, express, and three.js with both grammars, and excludes the 1,112 React files written in Flow or holding JSX, which node rejects
- TypeScript: trailing commas and `const`, `in`, and `out` in type parameter lists, definite assignment, member modifiers in any order with `declare`, `abstract`, `override`, and `accessor`, generator and optional methods, bodiless accessors, `extends` any expression, named, optional, and rest tuple elements, abstract constructor types, `asserts` and `this is` predicates, `infer U extends C`, numeric, import, and template literal types, index signatures of any key type, `satisfies`, generic arrow functions, typed object literal methods, decorators with type arguments, line breaks between object type members, contextual keywords as names, and a hashbang line parse, and a template literal inside a block inside a template expression lexes; `tools/corpus/typescript.sh` parses all 3,771 files of the TypeScript compiler at 6.0.3, VS Code, Angular, Nest, and Deno's std with both grammars. The ky sample's override properties are now class members: its profile finds 129 units, not 119, and its dialect 750, not 740
- HCL: Unicode identifiers, HCL 1's quoted attribute names and block types, as Nomad's agent and volume files write them, and, in the dialect, a comment before an object `for` parse; `tools/corpus/hcl.sh` parses 2,039 files of thirty terraform-aws-modules repositories, the provider examples, Terraform's test configurations, Nomad, and Packer, all of them with both grammars
- YAML: a plain scalar continues on any line indented past its parent, whatever the line holds, and in a flow collection on the next line; `---` and `...` are document markers only at the start of a line; a bare document may follow `...` and a document may be indented after `---`; complex keys may be block nodes and may stand in flow collections; properties may stand on their own line; verbatim tags parse. `tools/corpus/yaml.sh` parses 3,532 files of the Pulumi examples, Kubernetes, the `.github` YAML of twenty-three popular repositories, CloudFormation, Ansible, and Bitnami's charts, all but two templates, with both grammars; YAML that is not a Pulumi program is read through the plain grammar under a profile with no units
- Java: a record pattern's component declared with `var` or written `_`, type annotations on the type and dimensions of an array or instance creation, `import module`, and compact source files with top-level methods and fields parse, in the grammar and the dialect; the dialect binds the Javadoc above a module declaration after the imports of `module-info.java` to the module
- Kotlin: `fun interface`, `value class`, unsigned literals, `T & Any`, `..<`, context parameters and receivers, guards in `when` entries, multi-dollar strings, destructuring by position (`[a, b]`) and by name (`(val a, val b) = ...`), companion blocks, trailing commas after `when` conditions, function type parameters, and destructuring entries, and a `${...}` expression across lines parse; a script may end without a newline
- Kotlin dialect: a `/* ... */` nested in a KDoc comment no longer closes it, and a script may declare an enum class
- Kotlin, Groovy, and Java dialects: a doc comment inside an expression, between arguments, or between brackets no longer fails the parse; each dialect names `canonicalComment` in a `strayComment` option and reports such a comment as an orphan, and a comment before a Kotlin lambda's or a Groovy closure's parameters or before a Groovy case label is an orphan in the grammar
- Kotlin: the members of a class declared inside a function body no longer take the requirement of the function around it
- Groovy: each name a field declaration declares is a field unit of its own, a destructuring `def (a, b) = ...` included, through the new `declarator` element label, and the Groovydoc above is one decision binding them all
- Groovy: a method named by a string, as a Spock feature method is, is named without its quotes, a slash in it a division slash, so its unit id has one segment for the name
- Groovy: a Groovydoc decision's span ends where the comment ends rather than at the start of the next line
- Groovy: the lexer reads `/$/`, `$/a$/$`, `$/a$//$`, `/a${b}$$/`, and a non-ASCII or supplementary character after a dollar in a slashy or dollar slashy string as Groovy 4.0.24 does
- Groovy: the grammars' superclasses are named `GroovyLexerBase` and `GroovyParserBase`, so the generic `AbstractLexer` and `AbstractParser` no longer select Groovy's hooks
- Haskell: a layout block closes at a comma of the brackets or record braces around it, at the `then` or `else` of an `if` around it, and a `let` in a function's guard at the equals sign that ends the guard, so a `case` in a tuple, a `let` in a comprehension, and a `case` between `then` and `else` on one line parse; an equals sign that is part of an operator such as `/=` closes nothing
- Rust: `async`, `try`, and `dyn` are identifiers too, so a 2015 edition crate that uses them as names parses
- Gleam: the tuple type `tuple(A, B)` of Gleam before v0.15 parses
- Elixir dialect: a `@doc`, `@typedoc`, or `@moduledoc` may be an operand, where it is an orphan
- Go dialect: a directive line inside a doc comment is no longer in its Why, a `/* */` block followed directly by a `//` comment is one doc comment instead of an orphan and a Why, and a const or var spec requires a comment when any of its names is exported, not only the first
- Python dialect: a definition is at the top level when it is nested in no `def` or `class`, counted from `INDENT` and `DEDENT`, so one inside a module-level `if`, `try`, or `with` requires a docstring; a docstring written as adjacent strings is one docstring
- Clojure dialect: any other head that starts with `def`, such as hiccup's `defelem`, is a unit of kind `def`, a `defmethod` is a unit of kind `method` named by multimethod and dispatch value, and a definition inside `(comment ...)` is no unit
- Prolog dialect: a `%!`, `%%`, or `/**` inside a clause, on any line before its full stop, is a plain comment instead of failing the parse; `name//N` in an export list exports the nonterminal of arity N; a declaration of several predicates documents the first; a module-qualified head is a unit; and a head whose one argument is a number, as `foo(2)`, has arity one
- Folio dialect: a section's Why is all of its prose, before and after its fenced blocks, and its How the blocks; a `---` line below the top of a page is a thematic break instead of misplaced front matter
- Elixir: `def unquote(name)(args)` is a unit named by its `unquote` call, `def a <~> b` is named by its operator, a `@doc` binds across blank lines and attributes, `@doc false` hides instead of leaving a unit missing its comment, an interpolation in a lowercase sigil may hold `}` and newlines, and a test may name itself in parentheses
- Gleam: the syntax removed before 1.0, `external fn`, `external type`, and `if erlang { ... }` groups, parses, so older projects check
- Erlang: recon and OTP's stdlib, kernel, and eunit parse whole, where 10 of recon's 16 files failed: macros and preprocessor directives, `X-1` as a subtraction, escript `#!` lines, OTP 25 to 28 syntax, triple-quoted strings, and sigils
- A comment body keeps a leading `@`, so an EDoc `@doc` comment reads as written
- An empty file, such as a Python package's `__init__.py`, is not blamed; git refused it and `canon check` reported git as unavailable for it
- The Clojure grammar reads a keyword as one token, as the Clojure reader does, so `:1.8` and `:div#foo.bar` parse and every file of the hiccup sample is read; a backslash in a Clojure string always starts an escape, so a string ending in an escaped backslash no longer runs on to the next quote
- The Prolog grammar reads characters outside ASCII inside quotes, so marelle's `marelle.pl` parses and every file of the Prolog sample does
- An export entry is a module export only when the word `module` is followed by a capital, so an exported name that starts with `module`, such as a Haskell `moduleName` or a Prolog `module_path/1`, is a name
- The parser's memory is linear in the input: a loop no longer builds a result for every pair of an item and a later end, the memo table holds entries only for rules tried at a token they can start with, and entries are strict, so a 13,000-line C# collection initializer is read in 10 seconds and under 1 GB instead of 10 GB
- An empty Rust `//` or `///` comment ends at its line break; it ran on through the next line and hid the code there
- F# type parameter lists spanning lines, such as statically resolved constraints, and type parameters quoted in double backticks are read
- The members after an F# union case whose fields are a multi-line anonymous record are the union's, not part of the case
- Lexing a long literal is linear rather than quadratic in its length: a 20 KB string in a Plug module took seconds, because each iteration of a loop copied the ends of the iterations after it
- The Haskell layout port no longer loops when a line is indented less than the first token of the text, as a fragment cut from the middle of a file often is; it closed no block and emitted virtual braces without end, so highlighting a fragment could take all the memory
- Extraction was exponential in expression depth on the Java grammar because every labeled expression alternative was scanned as a possible unit; the check of one 170-line test file took minutes and now takes a fraction of a second
- `canon check` bounds the number of files extracted at once to the core count instead of starting every file concurrently
- Unit ids are relative to the project directory rather than the working directory, so verdicts and ledger unit names mean the same thing wherever `canon` is run
- An uncited decided decision is reported once per project, when no file in the project cites it, instead of per file that happens not to
- JavaScript and TypeScript dialects: a doc comment inside an expression, between arguments, or in a type no longer fails the parse; both dialects name `canonicalComment` in a `strayComment` option and report such a comment as an orphan, and a comment before a property of an object literal or above a local binding is an orphan in the grammar
- JavaScript and TypeScript dialects: the first `/**` below a hashbang line can be the file's Why; the TypeScript dialect reads a hashbang line at all
- TypeScript dialect: an ambient module is named without quotes, `declare module 'foo'` as `module/foo`, and a template literal type parses
- `JavaScriptParserBase` and `TypeScriptParserBase` predicates `lineTerminatorAhead`, `notLineTerminator`, `closeBrace`, and `notOpenBraceAndNotFunction` are answered from the lines and text of the code tokens around the parse's position instead of always holding, in the plain grammars and the dialects, so a statement without a semicolon ends at a line break
- Haskell: the grammar reads GHC's base library, pandoc, aeson, lens, stack, xmonad, and canon's own `src/`, every file but two documented exclusions, with the plain grammar and the dialect (`tools/corpus/haskell.sh`, `grammars/haskell/README.md`). C preprocessor conditionals are read by build as for C# and F#, with directive and `#!` lines hidden; pragmas are hidden; operators, qualified operators, and `(#.)` are one token by maximal munch; literals take underscores, binary digits, and MagicHash; block comments nest; quasi-quotes are one token where `QuasiQuotes` is on, and `[e|` is a quotation; imports and exports take `pattern`, `type`, package names, and `qualified` after the module name; data instances take constructors, type applications stand between arguments, and record wildcards follow named fields; the layout hook closes blocks where GHC's parse-error rule does for empty modules and cases, record braces, guard bars, `where` after nested `do`, unboxed and quotation brackets, `[d|`, and `rec` as a name
- Haskell parses many times faster: the character classes are single Unicode sets, string escapes lex in linear time, the dialect ends each doc comment with a `DOC_END` token, and a Haddock comment in an export list or on a record field is an orphan read in place
- The Makefile dialect reads real makefiles: references nest with the colons, commas, spaces, and hashes inside them, backslash line breaks join every kind of line, directives are recognised only at the start of a line so `define` or `include` can be a target and `export = 1` an assignment, and it reads `override`, `private`, `undefine`, `vpath`, `load`, `?:=` and `:::=`, nested and flavoured `define`, `else ifeq` chains, grouped and static pattern rules, target-specific modifiers, recipes across conditionals, and expansion-only lines; a `# |` comment where no unit follows is an orphan. Linux's, CPython's, and git's makefiles and GNU make's test suite parse in full apart from the fixtures make rejects (`tools/corpus/make.sh`)
- The Clojure grammar and its dialect read primed symbols such as `db'`, `##Inf`, `##-Inf`, and `##NaN`, namespaced maps `#:ns{...}` and `#::{...}`, a var quote of any form such as `#'~name`, and a discarded form inside a map, so every file of clojure's `src/clj`, ring, compojure, datascript, and metabase's `src` parses (`tools/corpus/clojure.sh`)
- The Prolog grammar and its dialect read a term as a flat run of primaries and operator atoms instead of a fixed operator table, so operators a file declares with `op/3` and SWI-Prolog's own operators parse; the lexer reads the ISO end token, so a dict access `X.key` stays in its clause, and reads SWI-Prolog's escapes, digit groups, radix integers, `1.0Inf`, quasi-quotations, and `foo()`; a `\c` escape no longer makes the lexer try every split of the spaces after it. SWI-Prolog's library, Logtalk's core and adapters, and marelle parse whole (`tools/corpus/prolog.sh`)
- In the Prolog dialect, a single sided unification rule, `Head, Guard => Body`, is a clause of its predicate
- ANTLR meta-grammar: an action's comments, escapes, and quoted strings each have one reading in canon's backtracking lexer, so grammars-v4 grammars such as ECMAScript.g4 lex in a fraction of a second instead of minutes, and an apostrophe in a target comment such as Python's `#` pairs with the next one as the ANTLR tool pairs it; 1,152 of grammars-v4's 1,154 grammars parse, the other two being the meta-grammar test's negative fixtures (`tools/corpus/antlr4.sh`)
- Folio dialect: prose and front-matter values have one parse, so a long section reads in time linear in its lines rather than timing out; every page of canon's and Rice's Tax's `docs/` parses with the plain grammar and the dialect (`tools/corpus/folio.sh`)
- Erlang grammar and dialect: OTP 29 native records (`-record #name{...}`, `#mod:name{}`, `#_{}`), comprehensions of several values, calls of any expression (`F()(X)`, `?MODULE:f():g()`), `catch` as an operand, a macro naming a function, a spec's module, or a remote type's module, macro calls standing for clauses, macro arguments with guards, `- spec` with a space, nested type annotations, empty headers, and strings and sigils of up to seven quotes now parse; the `ErlangPreprocessor` hook no longer expands a macro inside its own expansion, and `??Arg` becomes a string
- Erlang dialect: an EDoc comment between two clauses is an orphan read in place, an untyped record followed by another record or a type is a unit of its own, and `-module(m, [Params])`, `?MODULE/0` export entries, and `{Name, Arity}` export-type entries parse
- An orphan's labels no longer mark the unit or file around it, so an EDoc `@private` inside a function no longer hides the whole file
- A source file that is not valid UTF-8 is read as Latin-1 instead of failing to decode, as Erlang reads a file declared `coding: latin-1`
- Elixir grammar and dialect: operator keyword keys (`[==: 2]`), structs named by an expression (`%unquote(t){}`, `%^m{}`, `%@for{}`, `%URI.t(){}`), the full range `..` alone, `(-> result)`, atoms, keys, and names in any script, the newer operator atoms (`:..//`, `:<~>`), and an uppercase sigil heredoc whose line ends in `\"""` now parse
- Rust: the grammar and its dialect parse the standard library's core, alloc, and std, tokio, serde, ripgrep, cargo, and six bevy crates wholly, but for 20 cargo fixtures rustc rejects, as `tools/corpus/rust.sh` checks: a block comment may hold a star and nests as rustc reads it, a tab is whitespace, a string of unicode escapes lexes in linear time, and the syntax stabilised since Rust 1.60 (let else, let chains, raw borrows, inline const and labeled blocks, associated type bounds, unsafe attributes, async closures, precise capturing, C strings, `f16` and `f128`, exclusive range patterns), a Cargo script's frontmatter, and the unstable syntax the standard library uses (const traits, specialization, auto traits, impl restrictions, trait aliases, `macro`, `try` blocks) are accepted; a declarative macro 2.0 is a macro unit of the dialect
- Rust dialect: a line doc comment ends at an empty `DOC_END` token a new `RustLexerBase` hook emits, so a long `//!` block parses in linear time and memory rather than quadratic (core's `pin.rs` took 2.5 GB), and a block comment nested in a block doc comment no longer ends it early
- F#: the grammar and its dialect parse FSharp.Core, Fantomas's src with its 5,846 snapshot cases, Giraffe, FAKE, and Paket wholly, as `tools/corpus/fsharp.sh` checks, and declarations in layouts the grammar read as expressions are read as declarations: a type's `when` constraints, constructors and equals signs on lines of their own, `class ... end` bodies, unions with members and no `with`, tuple bindings with an access per name, and struct tuple patterns; a byte order mark no longer shifts the offside rule, and a long `///` block no longer makes the dialect slow
- C#: the grammar and its dialect parse sampled libraries of .NET's runtime, ASP.NET Core, and Roslyn, Newtonsoft.Json, and Avalonia wholly, but for two files whose unbuilt `#if` branch the compiler would reject, as `tools/corpus/csharp.sh` checks: `>>>` and `>>>=`, bitwise constant patterns, C# 15 `union` declarations (a `union` unit of the dialect) and the `safe` modifier, `ref partial` structs, modifiers on implicitly typed lambda and conversion-operator parameters, `scoped ref` locals, ref conditionals, and pointers to pointers are read; and a long `///` block no longer makes the dialect slow, ending at a `DOC_END` token the lexer hook emits

## 0.1.0 - 2026-09-12

### Added
- `canon` executable with a `version` subcommand
- Usage text printed when no recognised subcommand is given
- Root `README.md` stating the Canon documentation rules
- `to_be_removed/` and `sample_projects/` directories

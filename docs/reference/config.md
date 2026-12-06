---
id: canon.reference.config
kind: reference
title: canon.edn, the configuration file
---
# canon.edn

`canon.edn` is the one configuration file of a project, and lives at its root. It is EDN, read with canon's own grammar, so a mistake in it is reported as `file:line:column: message`. From canon 0.4.0 canon reads no other file for this: a directory with a `canon.yaml` and no `canon.edn` fails and says to run `canon migrate`. ref:dec/canon-edn-config

## Shape

The file is one map. Its keys are keywords in kebab case, and a key the schema does not have is an error at the key, with a suggestion when a known key is close. A value of `nil` is the same as leaving the field out. ref:dec/canon-edn-config

```edn
{
  :version "0.3.0"
  :registry "canonical_refs.edn"
  :ignore ["*.md" "!docs/**/*.md"]
  :languages
  {
    :haskell
    {
      :extensions [".hs"]
      :lexer "grammars/haskell/canonically_commented/HaskellLexer.g4"
      :parser "grammars/haskell/canonically_commented/HaskellParser.g4"
      :start "module"
    }
  }
  :taxes {:sign-off :opted-out}
}
```

## Fields

Every field is optional, and the default is what a project without the field has. ref:dec/canon-edn-config

| Key | Value | Default |
| --- | --- | --- |
| `:version` | the project's version, a string | none |
| `:canon` | the canon version the vetting files were written with | none |
| `:registry` | the reference registry file ([ledgers](ledgers.md)) | `"canonical_refs.edn"` |
| `:decisions` | the decision ledger file | `"canonical_decisions.edn"` |
| `:vetting` | the vetting directory | `"canonical_vetting"` |
| `:exemptions` | the exemptions file | `"canonical_exemptions.edn"` |
| `:runs` | the file of the runs verdicts were decided against | `"canonical_runs.edn"` |
| `:ignore` | a vector of ignore patterns, gitignore style, `!` to re-include | `[]` |
| `:include` | a vector of gitignore-style patterns that opt paths back in that canon skips by default, `!` to opt out again ([below](#opting-vendored-code-in)) | `[]` |
| `:root` | where the sources are, relative to the file | `"."` |
| `:releases` | the git glob of the tags that are releases | `"v*"` |
| `:languages` | a map from a language name to a profile | `{}` |
| `:kinds` | a map from a kind of vetting row to a map from verdict word to `:open`, `:closed`, `:work` or `:deferred` | the `name` kind |
| `:taxes` | `{:sign-off :paid}` or `{:sign-off :opted-out}` | `:paid` |
| `:runtime` | `{:name .. :artefacts .. :package .. :tests .. :command ..}`, carried for the tax tools | none |
| `:parity` | a map from a name to a vector of names, the languages the root project pins | `{}` |
| `:ledger-order` | `:fan-in` or `:recency`: the order `canon fmt` writes a ledger in ([below](#the-canonical-form)) | `:fan-in` |
| `:adopt` | a vector of names of `:languages` whose canonical form `canon fmt` writes and `canon check` enforces ([below](#the-canonical-form)) | `[]` |

The names a project chooses, a language, a kind, a verdict word, are keywords or strings. ref:dec/canon-edn-config

## Opting vendored code in

canon never reads some directories: `.git`, `.canon-cache`, `.mut`, `.hg`, `.svn`, `node_modules`, `bower_components`, `vendor`, `third_party`, `.terraform`, `.stack-work`, `dist`, `dist-newstyle`, `.cabal-sandbox`, `target`, `build`, `out`, `.venv`, `venv`, `__pycache__`, `.idea`, `.vscode`, and files named `.DS_Store`. They hold what is not the project's own, or what a build made. `:include` is the opposite of a gitignore: a vector of patterns in gitignore syntax that name paths canon reads although the list above skips them. It applies to everything canon walks, the extraction and the comment check, the round-trip gate and the fixities read from a language's modules, so one setting says what the project holds. ref:dec/include-opt-in

```clojure
{:include ["vendor/acme/"                  ; a directory, with everything below it
           "!vendor/acme/generated/"       ; except this subtree
           "vendor/acme/generated/api.go"  ; but this one file of it
           "third_party/**/*.proto"        ; a glob, at any depth
           "/node_modules/left-pad"]}      ; a directory at the root, by name
```

The syntax is gitignore's, read by the same matcher as `:ignore`: a pattern with no slash matches a name at any depth; one with a slash, or a leading slash, is anchored at the project root; a trailing slash matches directories only; `*`, `?`, `[a-z]` and `**` work as they do there; `!` negates. The patterns are read in order and the last one that names a path decides it. Where two patterns name different depths of one path the deeper one decides, so `!vendor/acme/generated/` opts that subtree out of `vendor/acme/` whichever is written first, and a later pattern can opt one file of it back in. This differs from git in one way: git cannot return a file whose directory it excluded, and an opted-in directory here can have a part opted out.

`:include` only reverses canon's built-in list. It does not reach:

- a path git ignores and does not track. `.gitignore` stays in force, as it does for the rest of canon (dec/honour-gitignore); to read an ignored directory, stop ignoring it, or track the files;
- a path the project's own `:ignore` names. `:ignore` keeps files out of the comment check, and an `:include` of the same path does not return them to it;
- a directory with its own `canon.edn`, which has a check of its own, and a submodule, which is another repository.

A tracked file under `vendor` is not git ignored, so `:include` is what makes canon read it. A skipped directory is read only when a pattern could name something in it, and each file in it is then judged alone, so `["vendor/acme/lib.go"]` reads that file and none of its neighbours. A pattern with no slash, such as `"*.proto"`, could name a file in any skipped directory and so makes canon list them all.

A pattern that cannot be read is an error at its own line and column, as every error in `canon.edn` is: an empty pattern, one that is a lone `!`, one that starts with `#` (a comment in gitignore; write `\#` for a path that does), an unclosed `[`, and a trailing backslash. `:ignore` is checked by the same rules, so a bad pattern there is an error at its place too rather than dropped; a `.gitignore` file keeps git's own leniency.

## A language profile

A profile names its grammar by `:grammar`, or by `:lexer` and `:parser`, and its `:start` rule. Its other keys are `:extensions`, `:files`, `:units`, `:comments`, `:signatures`, `:embeds` and `:highlight`, each in kebab case, so the YAML `blockOpen` is `:block-open`, `firstToken` is `:first-token` and `mergeClauses` is `:merge-clauses`. The profiles of `lang_samples` are the examples. ref:dec/canon-edn-config

Two keys declare what a format does with values and which siblings a formatter may reorder. They are read and checked, `canon describe --fidelity` prints them, and `canon fmt` reorders the sets of a language the project [adopts](#the-canonical-form) (the shape of a set is that of [the reorderable sets](../explanation/repository-ir.md#11-codecs-and-fidelity-decided-owner-2026-11-27)). canon ships a default table for each grammar it ships (`defaults/fidelity.edn`), and the table of a profile in `canon.edn` is merged over the default of the grammar the profile names. ref:dec/fidelity-tables

- `:fidelity`, a map from the name of a kind of value to what the format does with a value of that kind: `:round-trip`, `:refused` (the format has a place for the value and canon declines to convert it), `:not-applicable` (the kind does not exist in the format) or `{:changed "rule"}`, the rule a sentence that says what changes. The core kinds are `:text`, `:prose`, `:comment`, `:code-block`, `:link`, `:number`, `:list`, `:map` and `:unit`, and a format may add kinds of its own by name, as `:cabal-range`. A keyword that is not a core kind but is close to one, such as `:code_block`, is an error that says which it may mean; a kind of the format's own that is spelled like a core kind is written as a string, `"prse"`. A project's outcome for a kind replaces the default's, and a kind it adds is added.
- `:reorderable`, the sets of siblings a formatter may reorder. A set names the grammar rule whose nodes' children are the set, and canon ships the sets of each grammar in the default table. It is written as a vector of sets or as a map from the name of a set to what is done with it:

  ```edn
  :reorderable ["impdecls" {:rule "classBody" :movable [["classBodyDeclaration" "methodDeclaration"]] :why "methods do not depend on their order"}]
  :reorderable {:topdecls false :imports true :members {:rule "classBody" :fixed ["block"]}}
  ```

  In the vector form an item is a rule name (every child of the rule is the set) or a map. In the map form `false` switches off the default set of that name, `true` declares every child of the rule of that name, and a map describes the set, its `:rule` the name of the key unless it says another. The keys of a map are `:rule` (the grammar rule of the parent), `:name` (vector form only; the set's name for switching it off, its rule by default), `:within` (a rule the parent must itself be a child of, for a rule used at two levels), `:movable` and `:fixed` (the children that move, and the children that stay; with only `:fixed`, every child but these move, and with both, the movable ones move except the fixed ones; each is a step or a vector of steps that goes from the child down, `["classBodyDeclaration" "memberDeclaration" "methodDeclaration"]`), `:attached` (paths of children that stay with the sibling before them and move with it, as a Scala end marker with its definition, without ending a run), `:clauses true` (children that define one name, the clauses of a function, are one unit that stays together and in order; the profile must name the unit, see below) and `:why`. A step is a rule name, or a map when the rule name cannot tell the child: `{:rule "functionDecl" :has {:rule "declaredName" :token "init"}}` is a function whose name is `init`. Its keys are `:rule`, `:token` (a token among the node's own children has this text) and `:has` (a path of steps below the node that must reach a node, each with conditions of its own). A step is checked against the grammar: each rule of a path must be a child of the one before, a `:token` must be one the rule can have (the check lists its tokens and suggests the nearest, and a rule that refers to an identifier lexer rule accepts any text), and an unknown key says which it may have meant. A child that does not move keeps its place, and the children on each side of it are reordered only among those on their own side. A set of the name of a default replaces it, a new name adds one, and `false` removes one; a name written twice and an unknown key are errors at their place. A child that stays ends the run of movable siblings around it. A set with `:clauses true` whose profile names `:units`, none of which is a rule of the set's children with `:merge-clauses true`, is held: `canon describe --fidelity` prints `held:` under it and an `info:` line, `canon check` prints the `info:` line, a set the project writes is an error at its name, and nothing may reorder it. A profile that names no units takes them from its grammar and is not asked. Every rule must be a parser rule of the profile's grammar and each rule of a path a rule the one before it refers to. `canon describe --fidelity` and `canon check` report one that is not, at its line and column in `canon.edn`, and fail, and `canon check` reads the grammars of a language only when its profile writes `:reorderable`. A default set that names a rule the project's grammar lacks, as another dialect of a grammar may, does not apply to it and `describe` says so.

`canon describe --fidelity <language>` prints the table of a language of the project, or of a grammar canon ships, with the source of each line, `default` or `project`. `--json` and `--edn` print the same table as data. It fails when a reorderable set is wrong against the grammar. ref:dec/fidelity-tables

## The canonical form

`canon fmt` writes the files of an adopted family in their canonical form, which is the order of the siblings a fidelity table declares reorderable and nothing else, and `canon check` fails on an adopted file that is not in it, naming the file and `canon fmt <file>`. A family is adopted in one of two ways. The ledgers (`:decisions`, `:registry` and `:exemptions`) and `canon.edn` are adopted for every project, with no choice, because canon writes them and reads them as data. A source language is adopted by naming it, as `:languages` does:

```clojure
:adopt ["haskell" "java"]
```

Each name must be a language of `:languages`; a name that is not is an error at its place, with the nearest name suggested. Nothing else is adopted.

`:ledger-order` chooses how a ledger is ordered (dec/ledger-order). With `:fan-in`, the default, the entries cited most come first and a tie is by key; a key is cited once for each time a comment of the project's files writes it, as `canon check` counts citations, and the prose of the ledgers does not count. With `:recency` the entries still open come first, soonest revisit first, then the decided and superseded ones, newest first by the version they were decided in. The registry has no such versions and is by key under `:recency`; the exemptions are by key under either. `canon.edn` is in the order of its schema, not by key: `:version`, `:canon`, `:root`, then `:languages`, `:adopt`, `:ignore`, `:include`, then `:registry`, `:decisions`, `:exemptions`, `:runs`, `:vetting`, then `:releases`, `:taxes`, `:ledger-order`, `:kinds`, then `:runtime`, `:parity`. A reader meets what the project is, then what canon reads of it, then where its ledgers are, then what it asks of the check, then what other tools carry. `canon fmt --order recency` overrides the setting for one run. The order a source language is written in is the newspaper order of section 5 of [the repository IR](../explanation/repository-ir.md#5-newspaper-order): the entry point and what it calls, then the exports, then the rest, each unit once, where it is first reached. Units a blank line divides are sorted in groups, as gofmt sorts the imports of each block: the grouping and the separators are the author's. ref:dec/fmt-reorder ref:dec/ledger-order

## Layout

The files canon writes use one layout, the Allman layout of the owner's brace preference with short collections inline. A collection of scalars that fits in 72 characters is on its key's line. Any other collection has its key on a line of its own, its opening brace or bracket on the next line at the key's indent, its entries two spaces in, one to a line, and its closer on a line of its own at the key's indent. The top map's braces are on their own lines, and a multi-line string stays literal. ref:dec/edn-grammar

## Moving from canon.yaml

`canon migrate [--check] [DIR]` converts the `canon.yaml` of a directory, and not of the nested projects below it. It keeps the order of the entries and the comments, which it writes above the entry they belong to, and it deletes `canon.yaml` only after the `canon.edn` it wrote has been read back as the configuration `canon.yaml` held. A second run changes nothing. With `--check` it writes nothing, says what would change, and exits with failure if anything would. ref:dec/canon-edn-config

The ledgers move separately: `canon migrate --ledgers` converts the YAML ledgers and verdict files, names the EDN files here, and rewrites the ids that cite them, and [the ledgers' reference](ledgers.md) describes what it produces. Run `canon migrate` first. ref:dec/edn-ledgers

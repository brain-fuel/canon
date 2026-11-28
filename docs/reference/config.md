---
id: canon.reference.config
kind: reference
title: canon.edn, the configuration file
---
# canon.edn

`canon.edn` is the one configuration file of a project, and lives at its root. It is EDN, read with canon's own grammar, so a mistake in it is reported as `file:line:column: message`. From canon 0.4.0 canon reads no other file for this: a directory with a `canon.yaml` and no `canon.edn` fails and says to run `canon migrate`. ref:DEC-canon-edn-config

## Shape

The file is one map. Its keys are keywords in kebab case, and a key the schema does not have is an error at the key, with a suggestion when a known key is close. A value of `nil` is the same as leaving the field out. ref:DEC-canon-edn-config

```edn
{
  :version "0.3.0"
  :registry "canonical_refs.yaml"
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

Every field is optional, and the default is what a project without the field has. ref:DEC-canon-edn-config

| Key | Value | Default |
| --- | --- | --- |
| `:version` | the project's version, a string | none |
| `:canon` | the canon version the vetting files were written with | none |
| `:registry` | the reference registry file | `"canonical_refs.yaml"` |
| `:decisions` | the decision ledger file | `"canonical_decisions.yaml"` |
| `:vetting` | the vetting directory | `"canonical_vetting"` |
| `:exemptions` | the exemptions file | `"canonical_exemptions.yaml"` |
| `:runs` | the file of the runs verdicts were decided against | `"canonical_runs.yaml"` |
| `:ignore` | a vector of ignore patterns, gitignore style, `!` to re-include | `[]` |
| `:root` | where the sources are, relative to the file | `"."` |
| `:releases` | the git glob of the tags that are releases | `"v*"` |
| `:languages` | a map from a language name to a profile | `{}` |
| `:kinds` | a map from a kind of vetting row to a map from verdict word to `:open`, `:closed`, `:work` or `:deferred` | the `name` kind |
| `:taxes` | `{:sign-off :paid}` or `{:sign-off :opted-out}` | `:paid` |
| `:runtime` | `{:name .. :artefacts .. :package .. :tests .. :command ..}`, carried for the tax tools | none |
| `:parity` | a map from a name to a vector of names, the languages the root project pins | `{}` |
| `:ledger-order` | `:fan-in` or `:recency` | `:fan-in` |

The names a project chooses, a language, a kind, a verdict word, are keywords or strings. ref:DEC-canon-edn-config

## A language profile

A profile names its grammar by `:grammar`, or by `:lexer` and `:parser`, and its `:start` rule. Its other keys are `:extensions`, `:files`, `:units`, `:comments`, `:signatures`, `:embeds` and `:highlight`, each in kebab case, so the YAML `blockOpen` is `:block-open`, `firstToken` is `:first-token` and `mergeClauses` is `:merge-clauses`. The profiles of `lang_samples` are the examples. ref:DEC-canon-edn-config

Two keys declare what a format does with values and which siblings a formatter may reorder. They are read and checked, and `canon describe --fidelity` prints them; nothing reorders yet. canon ships a default table for each grammar it ships (`defaults/fidelity.edn`), and the table of a profile in `canon.edn` is merged over the default of the grammar the profile names. ref:DEC-fidelity-tables

- `:fidelity`, a map from the name of a kind of value to what the format does with a value of that kind: `:round-trip`, `:refused`, or `{:changed "rule"}`, the rule a sentence that says what changes. The core kinds are `:text`, `:prose`, `:comment`, `:code-block`, `:link`, `:number`, `:list`, `:map` and `:unit`, and a format may add kinds of its own by name, as `:cabal-range`. A keyword that is not a core kind but is close to one, such as `:code_block`, is an error that says which it may mean; a kind of the format's own that is spelled like a core kind is written as a string, `"prse"`. A project's outcome for a kind replaces the default's, and a kind it adds is added.
- `:reorderable`, a vector of the grammar rules whose children are sets of siblings a formatter may reorder, such as `"topdecls"` for the top-level declarations of a Haskell module. Each must be a parser rule of the profile's grammar, and `canon describe --fidelity` reports one that is not, at its line and column. A project's rules are added to the default's.

```edn
:haskell
{
  :extensions [".hs"]
  :lexer "grammars/haskell/canonically_commented/HaskellLexer.g4"
  :parser "grammars/haskell/canonically_commented/HaskellParser.g4"
  :start "module"
  :fidelity
  {
    :link :refused
    :cabal-range {:changed "a range is written as text"}
  }
  :reorderable ["imports"]
}
```

`canon describe --fidelity <language>` prints the table of a language of the project, or of a grammar canon ships, with the source of each line, `default` or `project`. `--json` and `--edn` print the same table as data. It fails when a reorderable rule is not in the grammar. `:ledger-order` at the top is still a placeholder. ref:DEC-fidelity-tables

## Layout

The files canon writes use one layout, the Allman layout of the owner's brace preference with short collections inline. A collection of scalars that fits in 72 characters is on its key's line. Any other collection has its key on a line of its own, its opening brace or bracket on the next line at the key's indent, its entries two spaces in, one to a line, and its closer on a line of its own at the key's indent. The top map's braces are on their own lines, and a multi-line string stays literal. ref:DEC-edn-grammar

## Moving from canon.yaml

`canon migrate [--check] [DIR]` converts the `canon.yaml` of a directory, and not of the nested projects below it. It keeps the order of the entries and the comments, which it writes above the entry they belong to, and it deletes `canon.yaml` only after the `canon.edn` it wrote has been read back as the configuration `canon.yaml` held. A second run changes nothing. With `--check` it writes nothing, says what would change, and exits with failure if anything would. ref:DEC-canon-edn-config

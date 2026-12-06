---
id: canon.reference.ledgers
kind: reference
title: The ledgers, their keys and their citations
---
# The ledgers

A project's decisions, its registry of references, its exemptions and its verdicts are EDN files, from canon 0.4.0. canon reads them from its own lossless tree, so a mistake is reported as `file:line:column: message`, with the nearest key suggested when one is close. From canon 0.4.0 canon reads no YAML ledger in the working tree: a project with `canonical_decisions.yaml` is told to run `canon migrate --ledgers`. An earlier revision of the repository, which a check since the last release compares with, and the history the replay reads, may still hold YAML, and canon reads it as it was written. ref:dec/edn-ledgers

## The files

| File | Holds | Entries keyed by |
| --- | --- | --- |
| `canonical_decisions.edn` | the decisions | `:dec/name` |
| `canonical_refs.edn` | the references, and the requirements | `:ref/name` and `:req/name` |
| `canonical_exemptions.edn` | the subjects not owed until a version | a string, the subject |
| `canonical_vetting/<kind>/<path>.edn` | the verdicts of one subject | a string, the key of the material |

The names are the defaults of `:decisions`, `:registry` and `:exemptions` in [`canon.edn`](config.md). Each file is one map. Its entries are written in the order `canon fmt` gives them, which `canon check` enforces: most cited first and then by key, or open first and then newest decided under `:ledger-order :recency` ([config](config.md#the-canonical-form)); the exemptions are by key. A comment above an entry goes with it. ref:dec/edn-ledgers ref:dec/ledger-order

## Keys and citations

A decision or a requirement was named with a prefix, `DEC-` or `REQ-`, and is now named by the same prefix in lower case as the namespace of a keyword, with a slash. Every other key of the registry, a paper, a package, a license, is in the `ref` namespace. A comment cites an entry by its key without the colon, and without the `ref` namespace: the form `ref:` followed by `dec/name` cites a decision, followed by `req/name` a requirement, and followed by `name` any other entry. So only the ledger-prefixed citations changed; a citation of a paper is what it was. The prefixes are `DEC` and `REQ`: a key that happens to start with capitals, such as the license `BSD-3-Clause`, is a name, and is `:ref/BSD-3-Clause`. ref:dec/edn-ledgers

canon reads the old form, `DEC-name`, as the new one wherever it reads a citation or a key, so a revision from before 0.4.0 and the working tree have the same keys. `canon migrate --ledgers` rewrites the old form everywhere in a project. The digests of verdicts are taken of the text with its ids in the old form, so a verdict signed before the migration still applies after it. ref:dec/edn-ledgers

## A decision

```edn
{
  :dec/example
  {
    :status :decided
    :question "Which parsing foundation should the project use?"
    :answer "The hand-written reader.

A paragraph of the answer, as prose, with its line breaks as they are.
"
    :opened "0.1.0"
    :decided "0.1.0"
    :refs [:ref/some-paper :req/some-requirement]
  }
}
```

The fields are `:status` (`:open`, `:decided` or `:superseded`), `:by` (the key that supersedes it, as `:dec/other`), `:question`, `:answer`, `:opened`, `:revisit`, `:decided`, `:refs` (a vector of keys) and `:units` (a vector of unit ids, as strings). An open decision needs a `:revisit`, a decided one an `:answer` and `:decided`, a superseded one `:by`; versions are strings. Prose is a literal multi-line string, written by canon's printer in its one layout. The `:answer` is the entry's Why, as [the EDN grammar](../explanation/repository-ir.md) says; `canon check` leaves the comments of a project's own ledger files out of its comment checks, since an entry is signed once, as ledger material. ref:dec/edn-ledgers

## A reference

```edn
{
  :ref/some-paper
  {
    :kind :paper
    :title "A title"
    :locator "https://example.test/paper"
  }
  :req/some-requirement
  {
    :kind :requirement
    :title "What the project must do"
    :locator "docs/requirements.md"
  }
}
```

A `:kind` is `:article`, `:paper`, `:ticket`, `:requirement`, `:package`, `:discussion`, `:license`, `:video`, `:code` or `:documentation`. ref:dec/edn-ledgers

## An exemption

```edn
{
  "/src/"
  {
    :kinds [:comment]
    :reason "the owner defers vetting until 1.0"
    :revisit "1.0.0"
  }
}
```

The key is a path pattern in gitignore form, or a ledger or registry key written in full, as `ledger/dec/name`. `:kinds` may be left out for all kinds. ref:dec/edn-ledgers

## A verdict

```edn
{
  "ledger/dec/example" {:digest "sha256:0123456789abcdef" :verdict :pending}
}
```

The key is the key of the material: a decision id for a comment, `ledger/` and the key of a ledger entry, `registry/` and the key of a reference, `doc/` and a page's path, or a kind and a name for the rows other tools raise. A verdict is a keyword, `:pending`, `:good`, `:bad`, `:deferred` or a word the project's kind declares; `:note`, `:revisit` and `:run` are optional. canon prints each record on one line where it fits, so `git blame` names who wrote the verdict on that line. ref:dec/edn-ledgers

## Moving from YAML

`canon migrate --ledgers [--check] [--skip PATTERN]... [DIR]` converts the YAML ledgers and verdict files of a project, and of each project nested below it, to EDN, deletes the YAML, updates the names in `canon.edn`, and rewrites every id in the tracked text files. Run `canon migrate` first if the project still has a `canon.yaml`.

- Each ledger is written in the order the YAML had, with its comments above the entry they belong to, and is read back with the reader every command uses; if it does not read back as the ledger the YAML held, with the old ids put back, nothing is written.
- An id after `ref:` is rewritten whether or not a ledger has it. An id written without it is rewritten only when it is the key of an entry of the ledgers, so an example of a key in prose is left alone. A binary file, a symbolic link, a submodule and a file a `--skip` pattern matches are not read; a pattern is in gitignore form, relative to the directory.
- A second run changes nothing, and `--check` writes nothing, says what would change and exits with failure if anything would. A branch rebased onto a migrated one runs the command again to carry what it added.

ref:dec/edn-ledgers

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
- A second run changes nothing, and `--check` writes nothing, says what would change and exits with failure if anything would.
- Where a YAML ledger and the EDN ledger it converts to are both there, the command merges instead of refusing: see below.

### Merging into an EDN ledger

When `canonical_decisions.yaml` and `canonical_decisions.edn` both exist (and likewise the registry, the exemptions and each verdict file), `canon migrate --ledgers` converts the YAML as usual and merges the result into the EDN, by key:

- An entry only the YAML has is appended after the last entry of the EDN, written as the converter writes it, with the comments above it. The EDN's own text, its order, its comments and its layout, is not touched; `canon fmt` puts the new entries in order.
- An entry in both that is the same after conversion is already there. The order of the fields does not matter.
- An entry in both that differs is a conflict, reported once for each as `ledger.edn:LINE: :dec/x is not what ledger.yaml:LINE converts to; ...`, the line of the entry in the EDN and in the YAML. Nothing is written or removed and the exit status is 1. Edit the entry in the EDN to the one to keep, or delete it there to take the YAML's, and run the command again.
- The YAML is removed afterwards. The summary says `merged ledger.yaml into ledger.edn: N entries added, M already there; ledger.yaml removed`, with `would` forms under `--check`.

`--from REV` reads the YAML ledgers and verdict files as the repository had them at `REV`, in place of the working tree, and removes nothing. It is for a tree that has lost its YAML. A revision whose YAML adds nothing to the EDN is nothing to do, so a second run reports nothing to migrate.

### A branch made before the migration

`canon migrate --rebase <onto>`, run at the top of the repository on the branch, brings a branch that added decisions, references or citations while main moved to EDN onto `<onto>`, the branch that migrated:

```sh
canon migrate --rebase main
```

It needs no history-rewriting tool and sets no merge driver. For each commit of the branch since it left `<onto>`, oldest first, it:

- migrates the commit's tree and its parent's tree the way `canon migrate` and `canon migrate --ledgers` do, in a scratch checkout, so that the difference between them is the branch's own change written in the new notation, and the rewrite of every cited line that `<onto>` already made is in both and is not a change;
- merges three trees, the parent as the base, the commit as theirs and what the replay has built so far as ours, which starts at `<onto>`: a ledger by entry, as the [merge driver](#the-merge-driver) does, and every other file by git's own merge of text;
- makes a commit with the original author, date and message. A commit that has nothing left to change is dropped, as `git rebase` drops it.

At the end the ledgers are put in canonical order (`canon fmt`) in a scratch checkout of the new tip, in a commit of their own, `Put the ledgers in canonical order`, built with plumbing when they were not in order, so `canon check` passes. Only then does the branch move, once, by `git update-ref` guarded by the old tip, and the working tree is reset to it: a kill at any point before that leaves the branch and its working tree untouched, and one after it leaves the branch done and the tree to be reset with `git reset --hard`. `--skip PATTERN` is passed to the ledger migration of each commit as for `canon migrate --ledgers`.

- It refuses a working tree that is not clean, a branch that is not on a branch (a detached `HEAD`), a branch that has migrated already (its tip needs no migration, so use `git rebase`), a branch with a merge commit, and an `<onto>` that still has a `canon.yaml`.
- On a conflict it stops before anything has moved. It lists the commit and every conflict: a ledger entry both sides changed differently (`canonical_decisions.edn: :dec/a was changed differently on both sides`), or a file whose changes overlap. The branch, its working tree and its index are as they were, so there is no `--continue` or `--abort`: settle the conflict on the side that is wrong, in a commit on the branch or on `<onto>`, and run the command again. This is the simpler of the two ways a rebase can stop, and is deliberate (dec/migrate-rebase).
- The old tip is printed and is in `ORIG_HEAD`. The commits are new commits, so a branch that was pushed needs a forced push, as after any rebase.
- It runs at the top of the repository, and converts the `canon.yaml` and the ledgers of that directory and of the projects nested below it, as `canon migrate --ledgers` does.

## The merge driver

`canon merge-ledger <ancestor> <ours> <theirs> [<path>]` is a git merge driver for the ledgers, so that two branches that each add or change entries merge without a text conflict. It merges the three files by key, on the lossless tree:

| What one side did | The merge |
| --- | --- |
| added an entry the other lacks | the entry is added |
| deleted an entry the other left as it was | the entry is deleted |
| changed an entry the other left as it was | the change is taken |
| changed an entry the same way as the other | the change is taken |
| changed an entry differently from the other, or deleted it where the other changed it | a conflict |

An entry is its text from the comment above it to the end of its last line, so a comment above an entry and a note after a value go with it and are never dropped. A conflict is written as git writes one, `<<<<<<< ours`, the entry of our side, `=======`, the entry of theirs, `>>>>>>> theirs`, around that entry alone, with the rest of the ledger merged; the exit status is 1, so git reports the conflict, and `canon check` reports the file until the markers are gone. A file that is not in the layout canon writes (an entry to a line, the closing brace on a line of its own), is not EDN, or defines a key twice cannot be cut into entries, so the whole of both sides is the conflict, as for any text file.

The result is in the order of our side, with the entries only theirs added appended after the last. It is not in fan-in order, which needs the citation counts of the whole project, and a driver run in the middle of a merge, in a tree with conflicted files, does not compute them: run `canon fmt` after the merge, and `canon check` names the file that is not in order ([dec/ledger-merge-driver](../../canonical_decisions.edn)).

A repository cannot carry the driver's command, which git reads from configuration. It carries the `.gitattributes` lines, which `canon migrate --ledgers` and `canon migrate` add for the ledgers the configuration names, keeping every line the file had and adding a line only if it is missing:

```
canonical_decisions.edn merge=canon-ledger
canonical_refs.edn merge=canon-ledger
canonical_exemptions.edn merge=canon-ledger
canonical_vetting/**/*.edn merge=canon-ledger
```

Each clone runs `canon setup-git` once, which sets `merge.canon-ledger.driver` to `canon merge-ledger %O %A %B %P` and `merge.canon-ledger.name` in the repository's own configuration, and adds the lines above to `.gitattributes` if a project that migrated earlier lacks them. It can be run again. `canon check` prints an `info:` line when `.gitattributes` names the driver and the clone's configuration does not set it. A tool that writes a project's first `canon.edn` through `Canon.Migrate.jsonConfigToEdn` writes the same lines with `Canon.Git.Attributes.ledgerAttributeLines`.

## A key defined twice

A ledger, and any other EDN file, that writes a key twice is refused at the second, naming the key and the line and column of the first: `canonical_decisions.edn:4:3: the key :dec/a is defined twice: first at line 2, column 3 of this file, and again here; remove one of the two`. `canon migrate --ledgers` refuses a YAML ledger or verdict file that defines a top-level key twice the same way, naming both places (`canonical_refs.yaml:369: the key quickcheck-state-machine is defined twice, at canonical_refs.yaml:369 and canonical_refs.yaml:1006; remove one of the two entries and run the command again`), before it converts anything.

ref:dec/edn-ledgers ref:dec/migrate-rebase ref:dec/ledger-merge-driver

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

A branch that added decisions, references or citations while main moved to EDN is carried across with these commands, run on the branch with `main` the branch that migrated. The `filter-branch` rewrites each commit of the branch the same way main was rewritten, starting from the commit the branch left main at, so that git sees the rewrites as the changes main made already and only the branch's own changes are replayed; the EDN ledgers, which the branch and main both append to, are taken from main, and the last step puts the branch's entries back from the branch as it was.

```sh
git tag pre-migrate
base=$(git merge-base main HEAD)
n=$(git rev-list --count $base..HEAD)
git filter-branch --tree-filter 'canon migrate && canon migrate --ledgers' $base^..HEAD
printf 'canonical_*.edn merge=ours\ncanonical_vetting/** merge=ours\n' > .git/canon-attrs
git -c core.attributesFile=$PWD/.git/canon-attrs -c merge.ours.driver=true rebase --onto main HEAD~$n
rm .git/canon-attrs
canon migrate --ledgers --from pre-migrate
git add -A && git commit -m "Carry the branch's ledger entries"
```

No conflict is left to resolve by hand. If the branch changed nothing in the ledgers, the last command has nothing to commit. Notes:

- Migrating the branch's tip and then rebasing is not enough. The rebase replays the branch's commits one at a time over main, the first of them against the old base, so a line of the branch that holds a citation, or stands next to one, conflicts with main's rewrite of it.
- `git filter-branch` rewrites the branch's commits, so this is for a branch that is not shared, or whose owner will force-push it. git warns that it is deprecated and waits; set `FILTER_BRANCH_SQUELCH_WARNING=1` to skip that. It leaves the old commits under `refs/original/`, which a second run needs removed (`git update-ref -d refs/original/refs/heads/BRANCH`) or `-f`.
- `base^` must exist: the base commit needs a parent.
- `merge=ours` is git's built-in merge driver that keeps the side already there, here main's. The attribute file is passed for the one command, so no configuration is left behind. If `canon.edn` names ledgers or a vetting directory other than the defaults, change the two patterns to match.
- An entry that main edited after the branch left it, and that the branch's YAML holds in its old form, conflicts in the last step, as any two different entries do. Delete it from the EDN, or edit it, and run the command again.
- A branch with no new citations in the code and no ledger changes needs only `canon migrate && canon migrate --ledgers` after the rebase.

ref:dec/edn-ledgers ref:dec/migrate-rebase

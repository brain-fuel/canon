---
id: canon.how-to.replay-report
kind: how-to
title: Score the matcher against the truth with canon-replay
---
# Score the matcher against the truth with canon-replay

`canon-replay report` replays the commits that `test/replay/truth.yaml` names, runs every matcher on
each, and prints how each did on the confirmed refactors and the confirmed negatives. Run it from the
canon checkout:

```
stack run canon-replay -- report
```

The six repositories the truth names (canon, lawspec, ricestax, ironframe, lawtwin and the interactive atlas) are known by their paths under `~/para/projects`, so the plain command scores everything. A `--repo NAME=PATH` flag points a name at another checkout, or adds one. A truth entry that names a repository nobody passed is not skipped quietly: the report opens with a `WARNING` that counts the entries it did not score, per repository, and so does standard error, as it does for a commit git cannot read.

By default it reads only the truth's commits, through the per-blob caches in `.canon-cache`, so a
warm run of the truth takes about three minutes on a laptop and peaks near 0.6 GB of memory (the held-out set, whose commits are bigger, about eight minutes and 0.9 GB; the executable runs under a 1,700 MB heap limit), and the first run fills the caches. It prints:

- the score of each matcher on the truth, by kind of refactor;
- the name `node-passes` gave each confirmed refactor;
- the truth entries `node-passes` did not resolve.

Two flags are opt-in because each costs tens of minutes and gigabytes:

| Flag | Adds |
|---|---|
| `--history` | replays whole histories as well, per repository, with `--range REV` and `--limit N` |
| `--sweep` | sweeps the similarity threshold over the truth commits |

`--timings` adds the seconds each matcher took and `--out FILE` writes the report to a file.

## The two held-out sets

`test/replay/truth.yaml` was tuned on, and `test/replay/holdout.yaml` was used once and is spent. `test/replay/holdout-2.yaml` is the set to measure against: 111 entries from 72 commits of six repositories (add refine with `--repo refine=PATH`; the others are default), over 14 languages, with hard negatives. It is never used for tuning, and its committed score is `test/replay/holdout-2-report.txt`:

```
stack run canon-replay -- report --truth test/replay/holdout-2.yaml --repo refine=~/para/projects/refine
```

It runs under the default 1,700 MB heap in about ten minutes warm and peaks at 1.95 GB resident when the machine is quiet, which holds the floor of the memory target (every report peaks below 2 GB resident; its one commit of 31.5 million nodes, 5.9 million of them left in the forests, is what sets the peak; the next biggest is 0.6 GB), and the ricestax `examples/` entries are nested projects, so they come out unlocated. ref:dec/replay-holdout-2

## Edit a truth file

The truth and candidate files have one layout, which `canon-replay mine` and `canon-replay promote` write. After editing one by hand, for example to flip a judgement and set `confirmed-by`, bring it back to the layout:

```
stack run canon-replay -- fmt test/replay/holdout-2.yaml
```

`--check` writes nothing and fails naming each file that is not in the layout. The test suite runs the check on every file under `test/replay`. ref:dec/replay-tuning

## Judge an entry

An entry is judged by what the code does, never by its names or comments. Before writing a pair as distinct, compare the executable part with names, comments and layout set aside, and read what the commit says about it: a test renamed to describe what it really proves is the same test, however different the two names read. A layout change is not a change. ref:dec/replay-negatives

## What is read

The replay reads every language canon has a grammar for, not only the ones the canon project's
`canon.edn` configures: the table is `tools/replay-languages.yaml`, and the languages `canon.edn`
does list keep their own profiles. `--languages configured` restricts it to those, and
`--languages rust,go,python` to the ones named. Every tracked file that a grammar, the Folio reader or the ledger reader can read is replayed: `canon.edn`'s `ignore` list scopes which comments the check vets, not what a unit is, so it is not applied. Only a nested project, a directory below the root with a `canon.edn` of its own, is skipped, as the check skips it. The replay also reads the history of repositories that have not moved to `canon.edn`, so for the commits it replays a directory with a `canon.yaml` of its own is a nested project too; the check itself reads `canon.edn` alone (dec/canon-edn-config).

Two other commands help to see what was read and why a matcher answered as it did:

```
stack run canon-replay -- units --sample 20
stack run canon-replay -- explain --truth test/replay/truth.yaml
```

`units` prints, for each repository and language, how many files were tried, how many parsed and
how many units of which kinds they gave, from the head of the repository: it is how to check that a
language's units are found before replaying its history. `explain` prints, for each truth entry,
where the matcher continued the old unit, what it was ambiguous between, the edges from it and the best
scores of the candidates it weighed.

## What makes the answer the same every time

No result depends on time or on how canon was compiled. Extraction has no time limit, so a file is read as a tree or as the text of its units by its size alone (a file of more than a million characters has no tree), and nothing the replay or `canon lineage` decides reads a clock. `tools/determinism-check.sh` builds `canon-replay` at -O0, -O1 and -O2, each in a work directory of its own, replays the commits of `test/replay/determinism.yaml` and fails on a byte of difference; `--lint` builds each level under `-dcore-lint` and `--fresh` parses every file again at each level. ref:dec/matcher-determinism

## What it costs in memory

The target is stated for a commit, not for the report (dec/memory-target). Every report completes under the
executable's default heap, a limit of 1,700 MB with the old generation compacted (`-c1`) and grown by a factor of
1.2 between collections (`-F1.2`). Both options are needed: the default compaction threshold, a growth factor of 1.5 and the non-moving collector were each tried on the largest commit and each ran out of the limit or took five times as long. The commit's live data is mostly large unboxed arrays, which are not copied whatever is done with them, so no arena would hold it more cheaply. The largest commit (lawtwin 8ffb998f, 31.5 million nodes on the two sides, 5.9
million of them held after the subtrees that did not change are collapsed) holds 777 MB live at its peak, a heap
of 1.58 GB and 1.9 GB resident at exit; the whole second held-out report peaks there, because every other commit
is a separate process of at most 0.6 GB. The truth peaks at 0.56 GB and the held-out set at 0.87 GB. The floor is that every report completes under the default heap and peaks below 2 GB resident; the second held-out report is the only one near it, at 1.95 GB measured quiet and 2.07 GB beside other work, and the stretch aims (512 MB for the truth, 1 GB for the second held-out set without `-c1`) were not met, so the figures above are the standing target. The parse floor, at most 100 bytes a character, is a test (`Canon.MemoryTest`).

`report` judges each commit in a worker process of its own, a hidden `worker` command of the same executable
that is given the commit and the options (`--repo`, `--truth`, `--languages`, `--cache`, `--project`) and writes
back what it judged; the parent merges the answers in the order of the commits, so the report is the same as
when they are all judged in one process, which `--in-process` does. A worker that fails stops the report with an
error. `sweep`, `explain` and the history replay read their commits in one process.

`--timings` writes, on standard error, a line for each commit: the heap the worker reached, the most it held live
and its resident size at exit, in mebibytes, and of the live heap how much is large objects (an array of more than about 3 KB, which the collector does not copy) and how much is slop. It is how the peak resident size of each commit is read.

Each file's tree is made into the rows of its forest as it is read and the raw tree is dropped, so no commit
has a limit on its nodes (the largest held-out commit has 7.2 million and every parseable file of it has a
green tree); a file is read as a tree up to a million characters, a size and not a time. A file whose tree is
not in the cache is parsed and stored first, holding nothing but its text, no more than two million characters
at a time however many cores there are (a tree counts its characters twice), and then every tree is read from
the cache as a warm run reads it, so a commit with an empty cache holds what one with a full cache does; the
largest commit of the second held-out set ran out of heap when the cache was empty and not when it was full.
A file whose tree is the same on both sides (every node, token, unit name and Merkle digest, and the text piece
of the units the tree has no node for) and whose units are each alone at their place, in the file with their kind and
name, is left out of both forests: only the kind and name of each of its units
and the kind and hash of each are kept, its units continue as the units at their places, and the names of its
units are counted among the names the two sides have, which is all the derivation of units reads of it. A file
left out that has a unit whose hash a changed file's unit has is read again, as a changed file is, since a copy
of a unit is a rival of it. `--check-skipping` reads each commit both ways and fails if the matchings differ.
The report is the same with and without it, and the figures are in dec/memory-target.
A subtree of 32 nodes or more that is the same on both sides, has no unit in it but possibly its own root and whose hash the old and the
new side have as many of (and no file left out has any of) is collapsed to one node that keeps its kind, its hashes, its size and its
height, in the green trees as they are read (a tree of more than 20,000 nodes is read from the cache a second time, once the hashes to
collapse are known) and in the text of the units as the forests are built; what a unit owns inside such subtrees is kept as a bag, a
bag of twelve bytes a distinct hash, and the answers of the passes are the ones the whole forests give, scores included. A node of the matcher's
forest costs at most 49 bytes in its columns (a branch has no token of its own), and a file's piece waiting to
be copied into it 29. The derivation of units holds its votes, the place
of each unit and the names a unit owns in sorted unboxed columns and works out what each unit owns one unit at
a time.
`stack bench canon:canon-memory` builds `canon-memory`, which prints the live heap per character of
one file's green tree or matcher forest; `canon-memory phases [PROJECT-DIR] FILE +RTS -T -F1.05` prints the cost of each phase of the file's tree, from lexing to the node mapping, with the floor and the aims of the memory plan beside it (the table is in dec/memory-target). ref:dec/compact-trees ref:dec/memory-target

## What invalidates the caches

The key of every cached unit list and tree holds the version of canon, the version of the replay's
extraction, a digest of every language's profile and grammar files as they are on disk, and a digest
of the source of the interpreter, the green tree and the extraction as they are on disk. Change a
grammar or the parser, committed or not, and the next run reads the files again; change anything else
and nothing is read again. ref:dec/replay-report-default

`canon lineage` reads through the same cache, keyed the same way: a file in the working tree is keyed by the blob id git would give it, so it finds what a commit holding the same bytes cached.

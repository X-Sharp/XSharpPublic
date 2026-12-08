# Phase 1, Step 1: The Differential Runner as a Regression Guard

| | |
|---|---|
| **Status** | Design approved in conversation, spec awaiting review |
| **Date** | 2026-10-13 |
| **Parent spec** | `2026-10-09-roslyn-style-parser-design.md` §6 Phase 1 (Gate 1 criterion 1), §7.1 |
| **Basis** | sub-project 1 (`2026-10-11-parser-phase1-diff-runner-design.md`), first corpus report `2026-10-12-parser-phase1-diff-report-1.md` (cited as R1 below) |
| **Branch** | local `feature/parser-phase1-diff` (head `a411ea6668`, no upstream) |
| **Scope** | Core and VO dialects, the Core/VO corpus of R1 (2,358 files). No push, no PR: the branch stays local until Core/VO is fully supported. |

## 1. Goal

Turn the differential runner into a regression guard before the Core/VO grammar work of
sub-project 2 starts. Today it is not one: the ratchet is a mismatch **count** (R1 §6), so N
fixed diffs and N new ones in the same run still exit 0.

After this step:

1. Every new mismatch, every changed mismatch value and every new or growing unsupported
   construct fails the run; every fix is visible.
2. The XsParser bugs the allowlist format cannot express today (R1 §5.3, "b-nx", ruling R28,
   3,170 diffs) can be allowlisted narrowly, through conditions on the old element.
3. The per-cause numbers of R1 (cascade, attributes, `#if`, …) come out of every run, not out
   of uncommitted scratch scripts (R1 §8.3, ruling R31).
4. The new parser can be used from several threads at once (the IDE parses on several
   threads); the runner uses that and parses the new side in parallel.

### Out of scope

- Closing grammar gaps (sub-project 2).
- Narrowing the broad allowlist entries 2–5, 9–29 and 30/31 of R1 §8.1 (they stay as they are).
- The algorithmic slowness of the adapter (a fresh lexer per trivia, O(n·m)
  `ApplyFollowingEntityRule`, O(n²) `InsideOtherEntity`). Follow-up.
- Rebasing the branch on `origin/dev`. The stale mechanism (§2.3) prepares for it; the rebase
  is a separate decision.
- Other dialects.

## 2. Key-set baseline

### 2.1 File

`src/Compiler/src/Compiler/XSharpSyntax.Diff/baseline.tsv` replaces `ratchet.json`;
`Ratchet.cs` is removed. `--baseline <file>` names the file (default: the path above; a
missing file is an empty baseline).

Plain text, UTF-8 without BOM, LF line ends, one entry per line, fields separated by a tab,
lines sorted ordinally, so that `git diff` of a baseline update is readable. The first line is
`# xsharp-syntax-diff baseline v1`; other lines starting with `#` are comments. Three line
types:

```
F <tab> path <tab> sha256
M <tab> path <tab> area <tab> rule <tab> key <tab> field <tab> old <tab> new
U <tab> path <tab> construct <tab> count
```

- `F`: one line per file of the baseline's runs. `sha256` is the lower-case hex SHA-256 of the
  file's UTF-8 text with line ends normalized to LF.
- `M`: one line per Mismatch diff. `path` is repo-relative with `/`. `field` is `-` for
  `MissingInNew`/`ExtraInNew`. `old`/`new` are the values (`-` when null).
- `U`: one line per (file, unsupported construct), with the number of Unsupported diffs of that
  construct in the file.
- In every field, `\` is written `\\`, tab `\t`, CR `\r`, LF `\n`, and a value that is exactly
  `-` is written `\-`.

Expected size after migration: about 15,000 `M` lines, about 2 MB.

### 2.2 Identity

The identity of an `M` entry is `path | area | rule | key | field`. `old`/`new` are not part of
the identity; they are stored to detect a changed value. Identities are compared as a multiset:
two equal identities in one file are two entries.

The identity of a `U` entry is `path | construct`; the count is compared.

Allowlisted diffs are not in the baseline; the allowlist (with its unused-entry report) guards
them.

### 2.3 Classification

A run classifies against the baseline, only for the files of the run (a `--files` run never
reports entries of other files as fixed):

| Result | Condition | Fails the run |
|---|---|---|
| **new** | a Mismatch whose identity is not in the baseline (more occurrences than the baseline counts) | yes |
| **changed** | identity in the baseline, `old` or `new` different | yes |
| **unsupported+** | a construct new in a file, or its count higher | yes |
| **fixed** | a baseline `M` identity not in the run | no (note: the baseline can shrink) |
| **unsupported−** | a construct's count lower, or the construct gone | no (progress) |
| **stale** | the file's hash differs from its `F` line, the file is not in the baseline, or a baseline file is no longer in the corpus | no (listed) |

All diffs and entries of a stale file are reported as stale and take part in no other result.
A crash fails the run as before.

Exit code: 0 when there is no crash, no new, no changed and no unsupported+; 1 otherwise;
2 for usage or setup errors (unchanged). Self-check is unchanged (any difference: 1).

### 2.4 Updating

- `--update-baseline` rewrites the baseline: it takes over stale files completely (their `F`,
  `M` and `U` lines from this run; removed files are dropped), removes fixed entries and lowers
  `U` counts (removing a construct whose count drops to 0). It **never** adds a new or changed
  entry of an unchanged file.
- `--accept <glob>` (with `--update-baseline`) additionally takes over new, changed and
  unsupported+ entries of the matching files. Accepting a regression is therefore explicit and
  per file.
- With `--files`, the update touches only the files of the run.
- The exit code is computed against the updated baseline. Without an existing baseline,
  `--update-baseline` writes every file of the run as stale, i.e. completely.

### 2.5 Report

`report.md` gets a section "Baseline" after the totals: the counts of the six results; new,
changed and unsupported+ listed completely, with source excerpts from both sides as the
mismatch listing does today; fixed and stale counted and summarised per file. `report.json`
gets every diff's baseline result (`baseline`: `new`, `changed`, `known`, `stale`) and lists the
fixed entries and the `U` changes.

### 2.6 Migration

The first run with `--update-baseline` on `a411ea6668` (no code change in the new parser or
the adapter) creates the baseline. Its `M` lines must number 15,170, the old ratchet, and its
`U` counts must sum to 79,276. `ratchet.json` is deleted in the same commit.

## 3. `OldFacts` and allowlist conditions

### 3.1 Index

`OldFacts` (new file in the diff project) builds an index per file, once, from the old
`IdeFile` and the source text:

- the old entities in XsParser order, each with predecessor and successor;
- the parent of each entity (by `parentPath`), and the members of each type;
- which entities are pseudo-entities (Include, Define, Undefine, Command, XCommand, Translate,
  XTranslate);
- the `#if`/`#ifdef`/`#ifndef` … `#endif` regions, found by a line scan of the source text;
- per member, the Q17 line shift: the newlines in the class SourceCode plus the newlines in the
  SourceCode of the PP and attribute entities before the member (R1 §5.6).

It is built only when a run needs it (an allowlist entry with `when`, or attribution, §4),
and only from the dump; the old side (`XsParserBaseline`, `BuildOldSide`) is not changed.

### 3.2 Anchor

Every predicate is evaluated on the diff's anchor:

- Entities: the old entity of the diff's key.
- Locals: the old **owner entity** (the entity part of the key), plus the old local itself when
  there is one. This lets an entry match Locals `ExtraInNew` of Q14(a).
- Blocks: the old block of the key.

A diff without an anchor (e.g. an `ExtraInNew` entity) makes every predicate false.

### 3.3 Predicates

A closed list. Each predicate has a quirk reference, its own test (§6), and a flag
`allowlistable`:

| Predicate | True when | Quirk | Allowlistable |
|---|---|---|---|
| `oldIsLastEntity` | the anchor is the last non-pseudo entity of the file | Q3/Q12 | yes |
| `oldNextIsPseudo` | the anchor's successor is a pseudo-entity | Q14(a) | yes |
| `oldNextHasOtherParent` | the anchor has a parent type and its successor has another parent | Q4 | yes |
| `oldStopBeforeStart` | the anchor's span stop is before its start | Q13 (1) | yes |
| `oldLocalUnnamed` | the old local has an empty name | unnamed local (C837) | yes |
| `oldSetCallBlock` | the old block's keyword is `SET` and the next non-blank source character after it is `(` | `Set(` | yes |
| `oldSetCallValueLocal` | the old local is `Value` of a SET block that is an `oldSetCallBlock` | `Set(` | yes |
| `lineShiftIsPrefixNewlines` | Old − New of a line field equals the Q17 shift of the owner (§3.1) | Q17 | yes |
| `oldHasXmlDoc` | the anchor has XML doc comments (`startOfXmlComments` set) | Q19 | yes |
| `parentKeyDiffers` | the anchor's parent key is itself Missing/Extra in this file | cascade | no |
| `oldStartsWithAttribute` | the anchor's SourceCode starts with `[` | attributes | no |
| `insideIfRegion` | the anchor's (or the new element's) line lies inside an `#if` region | `#if` | no |
| `containsIfRegion` | the anchor's range contains an `#if` region | `#if` | no |
| `enumMember` | the anchor is an EnumMember | ENUM | no |

Predicates that are not allowlistable describe new-parser issues; they exist for attribution
(§4) only. The allowlist loader rejects them, so that a gap of the new parser can never be
allowlisted.

The exact definitions (e.g. which kinds count as a type for `oldNextHasOtherParent`) are fixed
by the tests and checked against the R1 classes during triage (§3.5); a predicate whose
definition has to change for that is changed in its test first.

### 3.4 Allowlist format

New optional entry field `"when": ["oldIsLastEntity", …]`: all listed predicates must be true
(AND). No negation, no expressions. An unknown predicate name, or a predicate that is not
allowlistable, is a setup error (exit 2). All other entry fields keep their meaning.

`Allowlist.Match(diff)` becomes `Allowlist.Match(diff, facts)`; the comparer passes the
file's `OldFacts`, built lazily on the first entry with `when`.

### 3.5 Triage

For each b-nx class of R1 §5.3, a narrow entry: predicate plus area, field, entity kind and
rule, and `delta` or a value pattern where one exists. Report 2 (§5) states for each new
entry "matches X diffs, Y of them confirmed by the quirk's formula", like R1 §5.6. A class
whose diffs the predicate cannot separate from other causes stays in the baseline and is
named in report 2 with the reason.

## 4. Cause attribution

`CauseAttributor` (new file) gives every Mismatch exactly one cause. It applies these rules in
order, the first match wins, using `OldFacts` and, for the cascade, the file's sets of Missing
and Extra entity keys:

1. **cascade**: a Locals Missing/Extra whose entity key is itself Missing/Extra; an Entities
   Missing whose old start offset is the start of a new entity with another key (and its Extra
   partner); `parentKeyDiffers`.
2. **if-region**: `insideIfRegion`.
3. **enum**: `enumMember`.
4. **attributes**: `oldStartsWithAttribute`.
5. **xsparser:<quirk>**: the allowlistable predicates of §3.3, in table order (Q3/Q12, Q14(a),
   Q4, Q13, `Set(`, Q17, Q19). These are the b-nx diffs not yet allowlisted.
6. **if-contains**: `containsIfRegion`.
7. **member-kind**: entity kinds without grammar (R1 §7 item 5: multi-line or indexed
   PROPERTY, EVENT, OPERATOR, DESTRUCTOR, VOSTRUCT/UNION members).
8. **unattributed**: the rest.

`IdeDiff` gets a `Cause` property (Mismatch only), written to `report.json`. `report.md` gets
a table "Mismatches by cause" (cause, count, share, the three largest classes per cause) and a
table "new since baseline by cause". The cause does not influence the exit code.

**Acceptance** on `a411ea6668`: the attribution reproduces the R1 groups — cascade 9,207,
attributes 1,167, `#if` 1,003, ENUM 111, member kinds 104, XsParser 3,170, unattributed 408.
R1's scratch scripts were not committed, so exact equality is the target, not a condition;
every difference is explained in report 2.

## 5. Green-node cache and parallel runner

### 5.1 The cache bug

Symptom: an intermittent `Debug.Fail` "IsCacheable" in `GreenNode.IsCacheEquivalent` under
parallel test runs (R1 §7 item 10; `RecoveryTests.Recovery_TruncatedCorpusFiles_NeverThrow`,
ACE.prg cut 30900).

Hypothesis: `XsSyntaxFactory.SkippedEntity(...)` puts the node into the shared, static
`SyntaxNodeCache` (`XsSyntax.Generated.cs`), and `XsLanguageParser.Recovery.cs:307` then calls
`skipped.SetFlags(XsParseDiagnostics.ErrorMark)` on the same object. `ErrorMark` is
`ContainsSkippedText`, part of `NodeFlags.InheritMask`, so a node already in the cache stops
being `IsCacheable`; the next lookup that hits it asserts. Besides the assertion, the cached
node can be handed out with flags its new parent did not ask for.

Procedure:

1. **Reproduce first.** A stress test in `XSharpSyntax.Tests` parses corpus files and the ACE.prg
   cuts of the recovery test on many threads, several rounds. It installs a `TraceListener`
   that throws on `Fail`, so that the assertion is a test failure and not a process exit, and
   requires every tree to round-trip its source and to equal the tree of a sequential parse.
   It must fail reliably **before** the fix. If it does not, the hypothesis is not taken as
   proven and the investigation continues.
2. **Fix.** Create `SkippedEntity` without the cache (an uncached constructor or factory
   variant) and set the flag before the node is shared. Check every `SetFlags` call in the X#
   syntax code: it must run in a constructor or on a node that no cache holds (the grep at
   design time found `Recovery.cs:307` as the only other site).
3. Other shared mutable state that the stress test finds (static pools, lexer tables) is fixed
   in this step.

Files under `src/Roslyn` are not changed.

### 5.2 Parallel runner

- The new side runs with `Parallel.For` over the file list. Per-file results go into an array
  by index; the diff list, `NewLines` and the files in `new\` are merged in corpus order, so the
  output does not depend on the thread count.
- `--threads n` (default: the processor count); `--threads 1` for comparisons.
- The old side stays one `XsParserBaseline dump` process.
- The allowlist is already thread-safe (`lock` around `used`); `OldFacts` are per file.
- The "sequentially" notes in `DiffRun.cs` and the README are replaced.

## 6. Testing

TDD, in `XSharpSyntax.Tests`:

- **Baseline:** read/write round trip (escaping, sorting, comments); each of the six results;
  **one fix plus one new mismatch in the same run exits 1** (the case the ratchet missed); stale
  on a hash change, on a new file and on a removed file; `--update-baseline` never takes over
  new or changed entries of unchanged files; `--accept` only for matching files; a `--files` run
  reports no fixed entries for other files.
- **OldFacts:** one small fixture per predicate (old JSON dump plus source), positive and
  negative.
- **Allowlist:** `when` is AND; an unknown or non-allowlistable predicate is a setup error; no
  anchor means no match.
- **CauseAttributor:** one case per rule, and the order (first match wins).
- **Cache and parallelism:** the stress test (red before the fix, green after), and a
  determinism test: the runner over the IDE fixtures with `--threads 1` and `--threads 8` gives
  identical diffs.
- The existing 8,695 tests stay green.

## 7. Report 2

`docs/superpowers/specs/<date of the final run>-parser-phase1-diff-report-2.md`, evidence in
`phase1-evidence/diff-run-2/` (`report.json.gz`, `report.md`, `self-check.md`, as ruling R27):

- the migration from the ratchet to the baseline on `a411ea6668` (15,170 `M` lines, 79,276
  unsupported);
- the cause table against R1, with every difference explained;
- each new b-nx entry with "matches X, Y confirmed by the formula", and the b-nx classes that
  stay in the baseline with their reasons;
- the new numbers: Allowlisted up, baseline mismatches down;
- run times with `--threads 1` and `--threads n`, and the diffs of both identical; self-check
  still 0;
- the quirk catalogue updated where triage changes it.

## 8. Done criteria

1. A corpus run against the committed baseline exits 0, with no crash.
2. The test "one fix plus one new mismatch exits 1" passes.
3. The b-nx diffs in the baseline are clearly below R1's 3,170; every remaining one has a
   stated reason in report 2.
4. Every `report.md` has the per-cause numbers.
5. The stress test passes; the runner parses in parallel; `--threads 1` and `--threads n` give
   identical diffs on the full corpus.
6. All tests pass; README and report 2 are updated.

## 9. Workflow

- Work on the local branch
  `feature/parser-phase1-diff`. The main checkout (other branch, uncommitted changes to
  `src/Runtime.sln` and `src/buildcompiler.cmd`) is not touched.
- Commits on the local branch without asking (user's grant for this step); no push, no merge,
  no PR.
- Build and test as in the runner README (always `-p:Platform=AnyCPU` and
  `"-p:SolutionDir=<worktree>\src\\"`; `XsParserBaseline` needs the installed X# and DEVPATH).
- At the end: `git bundle` of `feature/parser-phase1-diff`, `spike/parser-phase0` and
  `docs/parser-spec` (`^origin/dev`) to a local backup folder and a second, external drive (never OneDrive).

## 10. Risks

| Risk | Mitigation |
|---|---|
| Keys with offsets (`block|<start>`) and occurrence indexes churn when a corpus file changes | Per-file hash: changed files are stale, not new (§2.3) |
| A predicate is broader than its quirk and hides an adapter error | Closed list, one test per predicate, triage reports "X matched, Y confirmed by formula" per entry; new-parser predicates cannot be allowlisted |
| The stress test does not reproduce the assertion | Then the hypothesis is not proven; the investigation continues before any fix |
| Parallel parsing finds more shared state than the cache | Fixed in this step (§5.1 point 3); the determinism test guards the output |
| The attribution does not reproduce R1 exactly | Differences explained in report 2; the attribution does not affect the exit code |
| The baseline file is large (~2 MB) | Plain sorted text: updates diff per line; it shrinks as sub-project 2 closes gaps |

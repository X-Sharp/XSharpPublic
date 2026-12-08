# Phase 1, Perf Step (D4): Explaining the Per-Document Outlier, Fixing the Measurement

| | |
|---|---|
| **Status** | Design approved in conversation (2026-10-22), spec awaiting review |
| **Date** | 2026-10-22 |
| **Parent spec** | `2026-10-09-roslyn-style-parser-design.md` §6 (Gate 0, Phase 1), §7.4 |
| **Basis** | SP2 W5 report `2026-10-22-parser-phase1-sp2-w5-report.md` §10 (cost), §10.3 (measurement caveat), §16 (hand-over); user decision D4 (a) of the W5 plan (perf step after W5, before the IDE integration) |
| **Open items taken** | OI-020, OI-021, OI-022, OI-023, OI-024, OI-025, OI-026 (`docs/superpowers/open-items.md` §3) |
| **Branch** | local `feature/parser-phase1-diff` (head `90bec0706d`, rebased on `origin/dev` `177df4c598`, not pushed) |
| **Kind** | One step, one implementation plan |

## 1. Goal

Explain the rise of the net48 per-document p95 that SP2 left unanalysed, remove the measurement error behind part of it,
and take the small cost items of the W5 hand-over where an A/B shows they are not worse. The new parser's parse results do
not change.

The outlier (W5 §10.2, net48 `newkeystroke`, field `perDoc.concat-vo.withChangedText.p95`, no diagnostics):

| State | p95 (ms) |
|---|---:|
| W4 before (W3 code) | 1.16 |
| W4 after | 2.82 |
| W5 before1 / before2 (W4 code) | 2.681 / 1.027 |
| W5 after1 / after2 | 3.438 / 3.008 |

The same code measured 2.681 and 1.027 ms in one session. Two facts make this number unreliable today:

1. **The child process is not pinned.** The per-document fields come from `XsParserBaseline.exe newkeystroke`, a child of
   `XSharp.Syntax.Bench.exe`. It does not inherit the bench's P-core affinity (memory `ecore-throttling-benchmarks`,
   addendum 2026-10-22); W5 pinned it with a polling watcher script whose coverage was incomplete (W5 §10.3).
2. **The p95 sits on the knee of the distribution (hypothesis).** For concat-vo after1: p50 0.167 ms, mean 1.67 ms, 33 of
   1,000 edits over 10 ms. Across both documents 95 of 2,000 edits had a GC, and about 6% of the edits take a slower
   reparse path than `IncrementalMember` (Incremental 78, IncrementalRange 22, PreprocessorTrivia 18, NoContainingEntity 1).
   The p95 of 1,000 edits is the 50th slowest edit; if the slow group holds about 50 edits, a few edits more or less in it
   move the p95 by milliseconds without any code change.

### Success criterion (decision P1)

- **P1 (a), decided 2026-10-22:** explain and prove; no target value beyond Gate 0. The step is done when
  - the bench pins and opts out its child process itself and records that it did (§3.1);
  - OI-020 and OI-021 have a measured explanation: the noise floor of an A/A run and the breakdown of §3.2 say whether the
    outlier is the knee of the distribution, a real regression, or both (§4 says what follows from each);
  - each code item of §3.3 is either kept with an A/B that is not worse, or dropped with its numbers;
  - Gate 0 still passes (net48 incremental p95 with diagnostics < 10 ms; full parse ≤ lex + XsParser), the corpus gate run
    is unchanged and the test suite is green.

### Out of scope

- Making the slower reparse paths (Incremental, IncrementalRange, PreprocessorTrivia, full-parse fallbacks) faster. If the
  breakdown names them as the cause, they become new open items with their numbers.
- Measuring in the real editor (Gate 1 criterion 2, Phase 1 IDE integration).
- Any change to parse results, node shapes, diagnostics or the corpus baseline.

## 2. Decisions

| ID | Decision | Effect |
|---|---|---|
| P1 | (a) Explain and prove, no target value beyond Gate 0 (§1) | Code items stay only with a not-worse A/B |
| P2 | GCs stay natural in every measurement; the bench additionally reports the p95 over the edits without a GC and the GC counts | Gate 0 and all W0–W5 numbers stay comparable; the editor also collects mid-keystroke |
| P3 | An extra A/B run of the net48 keystroke child only, with 5,000 timed edits per document, seed 4711, interleaved | A steadier p95 for this step; the gate measurement keeps today's protocol (1,000 timed edits per document) |

## 3. Work

### 3.1 Bench hygiene (OI-026)

- `XSharp.Syntax.Bench.exe` opts itself out of EcoQoS at start (as `XSharpSyntax.Tests/PowerThrottling.cs` does for the
  test host; share or copy the declaration).
- `RunBaseline` (`Measurements.cs`) sets the child's `ProcessorAffinity` to the bench's own affinity mask and opts the child
  out of EcoQoS through its process handle, right after `Process.Start`. The bench does not hard-code a mask: it passes on
  what it was started with (`start /affinity FFFF` stays the way to start it).
- `XsParserBaseline.exe` opts itself out of EcoQoS first thing in `Start` (it runs before the bench can reach the handle).
- Both write their state into the JSON: affinity mask and EcoQoS opt-out of the bench process and of each child run
  (`GetProcessInformation`, `Process.ProcessorAffinity`). A run whose child was not on the bench's mask or not opted out is
  visible in its own evidence; no watcher script is needed any more.

### 3.2 Breakdown and noise floor (OI-020, OI-021)

- `newkeystroke` adds, per document and for all documents, next to today's fields (no existing field changes):
  - the distribution (p50, p95, max, mean, count over 10 ms) per reparse outcome;
  - the distribution over the edits without a GC, and the count of edits with a Gen0, Gen1 and Gen2 collection (P2).
- A bench switch `--edits <n>` sets the timed edits per document (`IncrementalEdits`, default 1,000), for P3.
- The per-edit CSV (`keystroke-new.csv`, already written) goes into the evidence of each run.
- The bench can measure another `XSharp.CodeAnalysis.dll` (netstandard2.0) than its default artifact, so the same pinned
  bench measures older code (a switch for `CodeAnalysisNetStandard`; the edit list depends only on the texts and the seed).
- Runs, all pinned and with the §3.1 bench:
  1. **A/A on the unchanged parser**: four runs of the same build (keystroke child, 1,000 and 5,000 edits per document).
     Their spread is the noise floor.
  2. **History points**: the parser at the W3 final, W4 final and current head, built in a scratch worktree (rebased
     equivalents of the old heads; the plan names the commits), measured interleaved with the same bench. This shows whether
     1.16 → 2.82 → 3.22 ms is code or measurement. A history point whose DLL lacks a member the child needs by reflection is
     skipped and named.
- Analysis: for the p95 edit of each document and run, its outcome and GC flag; the p95 without GC edits; the p95 of
  `IncrementalMember` edits alone. The report states which group decides the p95.

### 3.3 Code items (OI-022 to OI-025)

Each item gets its own measurement and is kept only when the A/B is not worse (P1). Items whose cost the random keystroke
edits rarely reach get a BenchmarkDotNet micro-benchmark in `XSharpSyntax.Bench` on a text that exercises them.

| Item | Change | Measured by |
|---|---|---|
| OI-022 | `XsTokenAdapter.LexFile`/`Convert`: build the `sources` list only when a memvar pragma exists (Ruling T9-2); affects full parses and full-parse fallbacks, not `LexSlice` | full-parse time and allocated bytes (net9 BenchmarkDotNet, net48 newparse) |
| OI-023 | `IsAtAccessorBodyEnd` (two `IsAtAccessorLine` scans plus `IsAtMemberBoundary` per statement of an accessor body) and `HasTypeClauseOnLine` (per `PRIVATE`/`PUBLIC` line of a type member body): fewer scans per statement, same answers | micro-benchmark on accessor-heavy and PRIVATE/PUBLIC-heavy texts |
| OI-024 | `XsCommandWords.HeaderEntry` keeps the length (and a hash of the text) instead of the `SourceText`; the comparison it is used for is unchanged in meaning | retained bytes after parsing files with distinct includes (memory, not time) |
| OI-025 | `XsRuleWords.Matches`: the abbreviated lookup without `Substring(0, 4)` per call | micro-benchmark on command-line-heavy text |

The existing tests cover the behaviour; each item adds a test only where its change opens a case the suite does not reach
(for OI-024: a header whose text changes with an unchanged length and timestamp).

### 3.4 Closing A/B and report

- Interleaved before/after (before = `90bec0706d` plus the §3.1/§3.2 bench, after = the step's head), two pairs:
  `XSharp.Syntax.Bench.exe --all --net48 --seed 4711`, plus the P3 child run with 5,000 edits per document.
- Corpus gate run (`--gate`, oracle) unchanged; test suite green.
- A report `docs/superpowers/specs/<date>-parser-phase1-perf-step-report.md` with the explanation of OI-020/OI-021, the
  numbers of every item, and the evidence in `docs/superpowers/specs/phase1-evidence/perf/` (bench JSONs scrubbed of user
  paths as in W5, CSVs).
- `open-items.md`: OI-020 to OI-026 marked done with their commits or dropped with the reason; new items for whatever the
  breakdown names.

## 4. What follows from the breakdown

| Finding | Consequence |
|---|---|
| The A/A spread is of the order of the W5 swing and the p95 edit falls in the slow-outcome or GC group | OI-020 closes as explained (knee of the distribution); the report recommends which robust per-document number to report from then on (e.g. the `IncrementalMember` p95 next to the overall p95) |
| The A/A spread is small and the history points show a step between W3/W4/W5 code | A real regression: the report names it with numbers, and the **user decides** the scope of the fix (it is not done silently inside this step) |
| Both | Both rows apply |

## 5. Measurement protocol

- Release builds; `cmd /c start "" /affinity FFFF /b /wait XSharp.Syntax.Bench.exe ...`; the child pinned and opted out by
  §3.1 (verified from the JSON of every run); nothing else on the P-cores.
- Seed **4711**, never the gate seed 20261009 (`Measurements.DefaultSeed`), so the edits are not the gate's.
- Before and after runs interleaved (before1, after1, before2, after2); medians of the pairs; every run's JSON kept.
- Micro-benchmarks: BenchmarkDotNet on net9 and, where the item touches the net48 path, a net48 timing in the child.

## 6. Risks

- **The fix of §3.1 changes the reference numbers.** If the W5 numbers were partly unpinned, the new pinned ones may be
  lower; the A/A run and the history points re-measure the old states with the same bench, so comparisons stay fair.
- **History points may not build or load** with today's bench (reflection on `LastReparseOutcome`, `WithChangedText`): such a
  point is skipped and named; the A/A run alone still gives the noise floor.
- **OI-023 changes recovery-adjacent code** (`IsAtAccessorBodyEnd`, `HasTypeClauseOnLine`): the corpus gate run and the
  accessor and memvar tests must stay identical; any change of an answer drops the item.
